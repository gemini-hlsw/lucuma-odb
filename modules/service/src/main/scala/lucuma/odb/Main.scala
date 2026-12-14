// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb

import cats.*
import cats.data.Kleisli
import cats.effect.*
import cats.effect.std.AtomicCell
import cats.effect.std.Console
import cats.effect.std.SecureRandom
import cats.implicits.*
import com.comcast.ip4s.Port
import com.monovore.decline.*
import com.monovore.decline.effect.CommandIOApp
import fs2.compression.Compression
import fs2.io.net.Network
import grackle.skunk.SkunkMonitor
import io.laserdisc.pure.s3.tagless.S3AsyncClientOp
import lucuma.catalog.clients.GaiaClient
import lucuma.catalog.goa.GoaClient
import lucuma.catalog.telluric.TelluricTargetsClient
import lucuma.common.config.Environment
import lucuma.core.model.User
import lucuma.horizons.HorizonsClient
import lucuma.itc.client.ItcClient
import lucuma.odb.graphql.AttachmentRoutes
import lucuma.odb.graphql.ChownRoutes
import lucuma.odb.graphql.EmailWebhookRoutes
import lucuma.odb.graphql.GraphQLRoutes
import lucuma.odb.graphql.OdbMapping
import lucuma.odb.graphql.SchedulerRoutes
import lucuma.odb.graphql.enums.Enums
import lucuma.odb.logic.TimeEstimateCalculatorImplementation
import lucuma.odb.sequence.util.CommitHash
import lucuma.odb.service.EmailWebhookService
import lucuma.odb.service.InstrumentSiteService
import lucuma.odb.service.ItcService
import lucuma.odb.service.S3FileService
import lucuma.odb.service.TimeService
import lucuma.odb.service.TwilightService
import lucuma.odb.service.UserService
import lucuma.odb.util.OdbTelemetry
import lucuma.otel.OtelServices
import lucuma.otel.OtelServices.given
import lucuma.otel.health.DbConnections
import lucuma.otel.health.HealthCheck
import lucuma.otel.health.HealthRoutes
import lucuma.sso.client.SsoClient
import org.flywaydb.core.Flyway
import org.flywaydb.core.api.output.MigrateResult
import org.http4s.*
import org.http4s.blaze.server.BlazeServerBuilder
import org.http4s.client.Client
import org.http4s.implicits.*
import org.http4s.server.*
import org.http4s.server.websocket.WebSocketBuilder2
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.otel4s.context.ContextManager
import org.typelevel.otel4s.metrics.Meter
import org.typelevel.otel4s.metrics.MeterProvider
import org.typelevel.otel4s.trace.Tracer
import org.typelevel.otel4s.trace.TracerProvider
import skunk.{Command as _, *}
import software.amazon.awssdk.services.s3.presigner.S3Presigner

import scala.concurrent.duration.*

object MainArgs {
  opaque type ResetDatabase = Boolean

  object ResetDatabase {

    val opt: Opts[ResetDatabase] =
      Opts.flag("reset", help = "Drop and recreate the database before starting.").orFalse

    extension (rd: ResetDatabase) {
      def toBoolean: Boolean =
        rd

      def isRequested: Boolean =
        toBoolean
    }
  }


  opaque type SkipMigration = Boolean

  object SkipMigration {

    val opt: Opts[SkipMigration] =
      Opts.flag("skip-migration", help = "Skip database migration on startup.").orFalse

    extension (sm: SkipMigration) {
      def toBoolean: Boolean =
        sm

      def isRequested: Boolean =
        toBoolean
    }
  }
}

sealed trait MainParams {
  val ServiceName: String =
    "lucuma-odb"

  val Header: String =
    s"""|██╗     ██╗   ██╗ ██████╗██╗   ██╗███╗   ███╗ █████╗      ██████╗ ██████╗ ██████╗
        |██║     ██║   ██║██╔════╝██║   ██║████╗ ████║██╔══██╗    ██╔═══██╗██╔══██╗██╔══██╗
        |██║     ██║   ██║██║     ██║   ██║██╔████╔██║███████║    ██║   ██║██║  ██║██████╔╝
        |██║     ██║   ██║██║     ██║   ██║██║╚██╔╝██║██╔══██║    ██║   ██║██║  ██║██╔══██╗
        |███████╗╚██████╔╝╚██████╗╚██████╔╝██║ ╚═╝ ██║██║  ██║    ╚██████╔╝██████╔╝██████╔╝
        |╚══════╝ ╚═════╝  ╚═════╝ ╚═════╝ ╚═╝     ╚═╝╚═╝  ╚═╝     ╚═════╝ ╚═════╝ ╚═════╝
        |
        |This is the Lucuma observing database.
        |""".stripMargin
}

object MainParams extends MainParams


object Main extends CommandIOApp(
  name   = MainParams.ServiceName,
  header = MainParams.Header
) {

  import MainArgs.*

  override def main: Opts[IO[ExitCode]] =
    command

  lazy val serve: Command[IO[ExitCode]] =
    Command(
      name    = "serve",
      header  = "Run the ODB service.",
    )((ResetDatabase.opt, SkipMigration.opt).mapN { (reset, skipMigration) =>
      given LF: LoggerFactory[IO] = Slf4jFactory.create[IO]
      given Logger[IO] = LF.getLoggerFromName("lucuma-odb")

      for {
        _ <- IO.whenA(reset.isRequested)(IO.println("Resetting database."))
        _ <- IO.whenA(skipMigration.isRequested)(IO.println("Skipping migration.  Ensure that your database is up-to-date."))
        e <- FMain.runF[IO](reset, skipMigration)
      } yield e
    })

  lazy val command: Opts[IO[ExitCode]] =
    Opts.subcommands(
      serve
    )
}

object FMain extends MainParams {

  import MainArgs.*

  // Time the user of an `Authorization` header is cached
  val AuthCacheTTL = 30.minutes

  /** A startup action that prints a banner. */
  def banner[F[_]: Applicative: Logger](config: Config): F[Unit] =
    val runtime    = Runtime.getRuntime
    val memorySize = java.lang.management.ManagementFactory
      .getOperatingSystemMXBean()
      .asInstanceOf[com.sun.management.OperatingSystemMXBean]
      .getTotalMemorySize()
    val banner =
        s"""|
            |$Header
            |
            | CommitHash         : ${config.commitHash.format}
            | CORS domains       : ${config.domain.mkString(", ")}
            | ITC Root           : ${config.itc.root}
            | Port               : ${config.port}
            | PID                : ${ProcessHandle.current.pid}
            | Tracing            : ${OdbTelemetry.tracingBackend(config)}
            |
            | Cores              : ${runtime.availableProcessors()}
            | Current JVM memory : ${runtime.totalMemory() / 1024 / 1024} MB
            | Maximum JVM memory : ${runtime.maxMemory() / 1024 / 1024} MB
            | Total RAM          : ${memorySize / 1024 / 1024} MB
            | Java version       : ${System.getProperty("java.version")}
            |
            |""".stripMargin
    banner.linesIterator.toList.traverse_(Logger[F].info(_))

  /** Spans the wait for a pooled session. It adds no span outside a trace, so daemons stay quiet. */
  private def tracedAllocation[F[_]: MonadCancelThrow, A](
    tracer: Tracer[F],
    rsrc:   Resource[F, A]
  ): Resource[F, A] =
    Resource.applyFull: poll =>
      tracer.currentSpanContext.flatMap:
        case Some(_) => tracer.span("pool.allocate").surround(poll(rsrc.allocatedCase))
        case None    => poll(rsrc.allocatedCase)

  /** A resource that yields a Skunk session pool. */
  def databasePoolResource[F[_]: Temporal: TracerProvider: MeterProvider: Network: Console: Logger](
    config: Config.Database
  ): Resource[F, Resource[F, Session[F]]] =
    Resource.eval((AtomicCell[F].of(config.maxConnections), TracerProvider[F].get(ServiceName)).tupled).flatMap: (cell, tracer) =>
      dbSessionBuilder(config)
        .pooled(config.maxConnections)
      .map: rsrc =>
        tracedAllocation(tracer, rsrc)
          .preAllocate(cell.updateAndGet(_ - 1).flatMap(n => Logger[F].debug(s"acquiring session (should be $n remaining)")))
          .onFinalize(cell.updateAndGet(_ + 1).flatMap(n => Logger[F].debug(s"released session (should be $n remaining)")))

  /** A resource that yields a running HTTP server. */
  def serverResource[F[_]: Async](
    port: Port,
    app:  WebSocketBuilder2[F] => HttpApp[F]
  ): Resource[F, Server] =
    BlazeServerBuilder
      .apply[F]
      .bindHttp(port.value, "0.0.0.0")
      .withHttpWebSocketApp(app)
      .resource

  /** A resource that yields our HTTP app, wrapped in accessory middleware and instrumentation. */
  def routesResource[F[_]: Compression: Async: Parallel: Tracer: Meter: TracerProvider: MeterProvider: ContextManager: Logger: LoggerFactory: Network: Console: SecureRandom](
    config: Config
  ): Resource[F, WebSocketBuilder2[F] => HttpApp[F]] =
    routesResource(
      config.database,
      config.aws,
      config.email,
      config.itcClient,
      config.gaiaClient,
      config.telluricClient,
      config.commitHash,
      config.goaUsers,
      config.ssoClient,
      config.sso.root,
      config.itc.root,
      config.environment,
      config.domain,
      S3FileService.s3AsyncClientOpsResource(config.aws),
      S3FileService.s3PresignerResource(config.aws),
      config.httpClientResource,
      config.horizonsClientResource,
      config.goaClient,
      validateMapping = true
    )

  /** A resource that yields our HTTP app, wrapped in accessory middleware and instrumentation. */
  def routesResource[F[_]: Async: Parallel: Tracer: Meter: TracerProvider: MeterProvider: ContextManager: Logger: LoggerFactory: Network: Console: SecureRandom](
    databaseConfig:       Config.Database,
    awsConfig:            Config.Aws,
    emailConfig:          Config.Email,
    itcClientResource:    Resource[F, ItcClient[F]],
    gaiaClientResource:   Resource[F, GaiaClient[F]],
    telluricCliResource:  Resource[F, TelluricTargetsClient[F]],
    commitHash:           CommitHash,
    goaUsers:             Set[User.Id],
    ssoClientResource:    Resource[F, SsoClient[F, User]],
    ssoRoot:              Uri,
    itcRoot:              Uri,
    environment:          Environment,
    domain:               List[String],
    s3OpsResource:        Resource[F, S3AsyncClientOp[F]],
    s3PresignerResource:  Resource[F, S3Presigner],
    httpClientResource:   Resource[F, Client[F]],
    horizonsClientResource: Resource[F, HorizonsClient[F]],
    goaClientResource:      Resource[F, GoaClient[F]],
    validateMapping:        Boolean
  ): Resource[F, WebSocketBuilder2[F] => HttpApp[F]] =
    for {
      pool              <- databasePoolResource[F](databaseConfig)
      itcClient         <- itcClientResource
      gaiaClient        <- gaiaClientResource
      telluricClient    <- telluricCliResource
      ssoClient         <- ssoClientResource
      httpClient        <- httpClientResource
      horizonsClient    <- horizonsClientResource
      goaClient         <- goaClientResource
      userSvc            = UserService.fromPool(pool)
      middleware        <- ServerMiddleware(environment, domain, ssoClient, userSvc)
      instrumentation   <- Resource.eval(ServerMiddleware.instrumentation[F])
      enums             <- Resource.eval(pool.use(Enums.load))
      ptc               <- Resource.eval(pool.use(TimeEstimateCalculatorImplementation.fromSession(_, enums)))
      schema            <- Resource.eval(OdbMapping.loadSchema[F])
      graphQLRoutes     <- GraphQLRoutes(gaiaClient, itcClient, commitHash, goaUsers, ssoClient, pool, SkunkMonitor.noopMonitor[F], AuthCacheTTL, userSvc, ptc, httpClient, horizonsClient, goaClient, emailConfig, schema, validateMapping)
      s3ClientOps       <- s3OpsResource
      s3Presigner       <- s3PresignerResource
      s3FileService      = S3FileService.fromS3ConfigAndClient(awsConfig, s3ClientOps, s3Presigner)
      webhookService     = EmailWebhookService.fromPool(pool)
      healthRoutes      <- Resource.eval(HealthRoutes[F](
                             commitHash.format,
                             healthChecks(singleSession(databaseConfig), httpClient, ssoRoot, itcRoot)
                           ))
    } yield { wsb =>
      val attachmentRoutes   = AttachmentRoutes.apply[F](pool, s3FileService, ssoClient, awsConfig.fileUploadMaxMb, emailConfig, commitHash, ptc, httpClient, itcClient, gaiaClient, horizonsClient)
      val schedulerRoutes    = SchedulerRoutes.apply[F](pool, ssoClient, emailConfig, commitHash, ptc, httpClient, itcClient, gaiaClient, horizonsClient)
      val emailWebhookRoutes = EmailWebhookRoutes(webhookService, emailConfig)
      val chownRoutes        = ChownRoutes(pool, s3FileService, ssoClient, emailConfig, commitHash, ptc, httpClient, itcClient, gaiaClient, horizonsClient)
      instrumentation:
        ServerMiddleware.noStore[F].apply:
          ServerMiddleware.transportSecurity[F](environment).apply:
            (healthRoutes <+> middleware(graphQLRoutes(wsb) <+> attachmentRoutes <+> GraphQLRoutes.dummyMetadata <+> emailWebhookRoutes <+> schedulerRoutes <+> chownRoutes)).orNotFound
    }

  /**
   * Postgres and SSO are required to serve; ITC only degrades features. Probes use the plain
   * HTTP client and a session of their own so polling leaves no traces and a saturated pool is
   * not reported as Postgres being down. S3 is not probed: Cloudcube grants no s3:ListBucket,
   * so no read-only request can tell "down" from "forbidden".
   */
  def healthChecks[F[_]: Concurrent](
    session:    Resource[F, Session[F]],
    httpClient: Client[F],
    ssoRoot:    Uri,
    itcRoot:    Uri
  ): List[HealthCheck[F]] =
    // Roots may carry a GraphQL path (e.g. .../itc); health lives at the server root.
    def healthOf(root: Uri, path: String*): Uri =
      root.withPath(path.foldLeft(Uri.Path.Root)(_ / _))
    List(
      HealthCheck.required("db", HealthCheck.postgres(session)),
      HealthCheck.required("sso", HealthCheck.reachable(httpClient, healthOf(ssoRoot, "health", "ready"))),
      HealthCheck.info("itc", HealthCheck.reachable(httpClient, healthOf(itcRoot, "health")))
    )

  private def flyway(config: Config.Database): Flyway =
    Flyway
      .configure()
      .loggers("slf4j")
      .dataSource(config.connection.jdbcUrl, config.connection.user, config.connection.password.value)
      .baselineOnMigrate(true)
      .load()

  /** A startup action that runs database migrations using Flyway. */
  def migrateDatabase[F[_]: Sync](config: Config.Database): F[MigrateResult] =
    Sync[F].delay(flyway(config).migrate())

  /**
   * The migrations on the classpath that haven't been applied to the database
   * yet, in order, labelled like `V1420: visit time accounting version`.
   * Repeatable migrations, which have no version, are labelled `R: ...`.
   * Migrations applied to the database that aren't on the classpath (e.g.,
   * after a rollback) are not pending.
   */
  def pendingMigrations[F[_]: Sync](config: Config.Database): F[List[String]] =
    Sync[F].blocking:
      flyway(config).info().pending().toList.map: m =>
        Option(m.getVersion).fold(s"R: ${m.getDescription}")(v => s"V$v: ${m.getDescription}")

  /**
   * Waits until `pending` finds no pending migrations, checking every
   * `pollPeriod`.  A process that doesn't migrate the database itself (e.g.,
   * obscalc) can start before the ODB service has finished migrating it, and
   * it must not run its startup diagnostics against the old schema.
   *
   * A check that fails (e.g., the database briefly refuses connections during
   * a deploy) is logged and retried on the next poll rather than failing the
   * wait.  Fails if migrations are still pending, or the check is still
   * failing, after `deadline`, as when the ODB service's migration failed or
   * was skipped, so that a process that will never start fails visibly
   * instead of waiting forever.
   */
  def awaitMigrations[F[_]: Temporal: Logger](
    pending:    F[List[String]],
    pollPeriod: FiniteDuration,
    deadline:   FiniteDuration
  ): F[Unit] =
    def loop: F[Unit] =
      pending.attempt.flatMap:
        case Right(Nil)          =>
          Logger[F].info("The database has no pending migrations.")
        case Right(next :: rest) =>
          Logger[F].info(s"Waiting for ${rest.size + 1} pending migration(s), starting with $next.") >>
            Temporal[F].sleep(pollPeriod) >>
            loop
        case Left(e)             =>
          Logger[F].warn(e)("Couldn't check for pending migrations; trying again.") >>
            Temporal[F].sleep(pollPeriod) >>
            loop

    val timedOut: F[Unit] =
      val msg = s"Migrations are still pending after $deadline.  Has the ODB service failed to migrate the database?"
      Logger[F].error(msg) >> Temporal[F].raiseError(new RuntimeException(msg))

    Temporal[F].timeoutTo(loop, deadline, timedOut)

  private def dbSessionBuilder[F[_]: Temporal: Console: Network: TracerProvider: MeterProvider](
    config:          Config.Database,
    applicationName: String = "odb-web"
  ) =
    config.connection.sessionBuilder[F](applicationName)

  def singleSession[F[_]: Temporal: Console: Network](
    config:          Config.Database,
    applicationName: String = "odb-web"
  ): Resource[F, Session[F]] =
    given TracerProvider[F] = TracerProvider.noop
    given MeterProvider[F]  = MeterProvider.noop
    dbSessionBuilder(config, applicationName).single

  def resetDatabase[F[_]: Async : Console : Network](config: Config.Database): F[Unit] = {

    import skunk.*
    import skunk.implicits.*

    val drop   = sql"""DROP DATABASE "#${config.connection.database}"""".command
    val create = sql"""CREATE DATABASE "#${config.connection.database}"""".command

    singleSession(config.copy(connection = config.connection.copy(database = "postgres"))).use { s =>
      for {
        _ <- s.execute(drop).void
        _ <- s.execute(create).void
      } yield()
    }
  }

  /**
   * A startup action that brings the twilight table up to date.  It reaches far
   * enough ahead that a failure is only logged, and left to the next start.
   */
  def refreshTwilight[F[_]: Async: Console: Network: Logger](config: Config.Database): F[Unit] =
    singleSession(config)
      .use: s =>
        s.unique(TimeService.Statements.TransactionTime).flatMap(TwilightService.refresh(s, _))
      .handleErrorWith(t => Logger[F].error(t)("Failed to update the twilight table."))

  /**
   * A startup action that brings the site of each instrument up to date.  A
   * failure stops the service from starting: nothing else would correct a site
   * left behind by an instrument that has moved.
   */
  def refreshInstrumentSites[F[_]: Async: Console: Network: Logger](config: Config.Database): F[Unit] =
    singleSession(config)
      .use: s =>
        s.unique(TimeService.Statements.TransactionTime).flatMap(InstrumentSiteService.refresh(s, _))
      .onError(t => Logger[F].error(t)("Failed to update the instrument sites."))

  def runStartupDiagnostics[F[_]: Async : Console : Network: Logger](
    config:          Config.Database,
    fatal:           Boolean,
    applicationName: String = "odb-web"
  ): F[Unit] =
    singleSession(config, applicationName = applicationName).map(StartupDiagnostics.apply(_)).use: sd =>
      sd.runAllDiagnostics(fatal)

  implicit def kleisliLogger[F[_]: Logger, A]: Logger[Kleisli[F, A, *]] =
    Logger[F].mapK(Kleisli.liftK)

  // This derivation is required to avoid a deprecation warning in the call to wsLiftR below.
  given [F[_]: Async, A]: Network[Kleisli[F, A, _]] = Network.forAsync

  /**
   * Our main server, as a resource that starts up our server on acquire and shuts it all down
   * in cleanup, yielding an `ExitCode`. Users will `use` this resource and hold it forever.
   */
  def server[F[_]: Async: Parallel: LiftIO: Logger: LoggerFactory: Console: Network: SecureRandom](
    reset:         ResetDatabase,
    skipMigration: SkipMigration,
  ): Resource[F, ExitCode] =
    for {
      c  <- Resource.eval(Config.fromCiris.load[F])
      _  <- Resource.eval(banner[F](c))
      _  <- Applicative[Resource[F, *]].whenA(reset.isRequested)(Resource.eval(resetDatabase[F](c.database)))
      _  <- Applicative[Resource[F, *]].unlessA(skipMigration.isRequested)(Resource.eval(migrateDatabase[F](c.database)))
      _  <- Resource.eval(refreshTwilight[F](c.database))
      _  <- Resource.eval(refreshInstrumentSites[F](c.database))
      _  <- Resource.eval(runStartupDiagnostics(c.database, true))
      given OtelServices[F] <- OdbTelemetry.otel(ServiceName, c)
      ap <- routesResource(c)
      _  <- Resource.eval(ItcService.pollVersionsForever(c.itcClient, singleSession(c.database), c.itc.pollPeriod))
      _  <- DbConnections.resource(singleSession(c.database, applicationName = "odb-web-monitor"), 1.minute)
      _  <- serverResource(c.port, ap)
    } yield ExitCode.Success

  /** Our logical entry point. */
  def runF[F[_]: Async: Parallel: LiftIO: Logger: LoggerFactory: Console: Network: SecureRandom](
    reset:         ResetDatabase,
    skipMigration: SkipMigration
  ): F[Nothing] =
    server(reset, skipMigration).useForever

}
