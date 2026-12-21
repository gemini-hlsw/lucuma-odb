// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.obscalc

import cats.*
import cats.effect.*
import cats.effect.kernel.syntax.spawn.*
import cats.effect.std.Console
import cats.effect.std.SecureRandom
import cats.effect.std.Supervisor
import cats.effect.std.UUIDGen
import cats.implicits.*
import com.monovore.decline.*
import com.monovore.decline.effect.CommandIOApp
import fs2.Stream
import fs2.compression.Compression
import fs2.concurrent.Topic
import fs2.io.net.Network
import grackle.Mapping
import grackle.skunk.SkunkMonitor
import lucuma.catalog.clients.GaiaClient
import lucuma.catalog.goa.GoaClient
import lucuma.catalog.telluric.TelluricTargetsClient
import lucuma.core.model.Access
import lucuma.core.model.User
import lucuma.core.util.CalculationState
import lucuma.horizons.HorizonsClient
import lucuma.itc.client.ItcClient
import lucuma.odb.Config
import lucuma.odb.FMain
import lucuma.odb.data.Obscalc
import lucuma.odb.graphql.OdbMapping
import lucuma.odb.graphql.enums.Enums
import lucuma.odb.graphql.topic.ObscalcTopic
import lucuma.odb.graphql.topic.OdbTopic
import lucuma.odb.logic.TimeEstimateCalculatorImplementation
import lucuma.odb.sequence.util.CommitHash
import lucuma.odb.service.S3FileService
import lucuma.odb.service.Services
import lucuma.odb.service.Services.Syntax.*
import lucuma.odb.service.UserService
import lucuma.odb.util.OdbTelemetry
import lucuma.otel.OtelServices
import lucuma.otel.OtelServices.given
import lucuma.otel.health.WorkerHeartbeat
import org.http4s.Credentials
import org.http4s.client.Client
import org.http4s.headers.Authorization
import org.typelevel.ci.CIString
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.otel4s.context.ContextManager
import org.typelevel.otel4s.metrics.Meter
import org.typelevel.otel4s.metrics.MeterProvider
import org.typelevel.otel4s.trace.Tracer
import org.typelevel.otel4s.trace.TracerProvider
import skunk.*

import scala.concurrent.duration.*
import scala.util.NotGiven

sealed trait MainParams:
  val ServiceName: String =
    "obscalc-service"

  val Header: String =
    s"""|
 ██████╗ ██████╗ ███████╗ ██████╗ █████╗ ██╗      ██████╗
██╔═══██╗██╔══██╗██╔════╝██╔════╝██╔══██╗██║     ██╔════╝
██║   ██║██████╔╝███████╗██║     ███████║██║     ██║
██║   ██║██╔══██╗╚════██║██║     ██╔══██║██║     ██║
╚██████╔╝██████╔╝███████║╚██████╗██║  ██║███████╗╚██████╗
 ╚═════╝ ╚═════╝ ╚══════╝ ╚═════╝╚═╝  ╚═╝╚══════╝ ╚═════╝
        |This is the Lucuma observation calculations service.
        |""".stripMargin

object MainParams extends MainParams

object ObscalcMain extends CommandIOApp(
  name   = MainParams.ServiceName,
  header = MainParams.Header
):

  // obscalc doesn't migrate the database: this only skips waiting for the ODB
  // service to finish doing so.  The startup diagnostics still run.
  val SkipMigrationWait: Opts[Boolean] =
    Opts.flag(
      "skip-migration-wait",
      help = "Don't wait for pending database migrations on startup.  Ensure that your database is up-to-date."
    ).orFalse

  override def main: Opts[IO[ExitCode]] =
    SkipMigrationWait.map(serve)

  def serve(skipMigrationWait: Boolean): IO[ExitCode] =
    given LF: LoggerFactory[IO] = Slf4jFactory.create[IO]
    given Logger[IO] = LF.getLoggerFromName("obscalc-service")

    CalcMain.runF(skipMigrationWait)

object CalcMain extends MainParams:

  /** A startup action that prints a banner. */
  def banner[F[_]: Applicative: Logger](config: Config): F[Unit] =
    val banner =
        s"""|
            |$Header
            |
            |CommitHash.....: ${config.commitHash.format}
            |Max Connections: ${config.database.maxObscalcConnections}
            |Workers........: ${config.database.obscalcWorkers}
            |Poll Period....: ${config.obscalcPoll}
            |PID............: ${ProcessHandle.current.pid}
            |Tracing........: ${OdbTelemetry.tracingBackend(config)}
            |
            |""".stripMargin
    banner.linesIterator.toList.traverse_(Logger[F].info(_))

  /**
   * Runs the ODB service's startup diagnostics, which check that the database
   * matches this code (enums, and the time accounting rules version), failing
   * startup if it doesn't.  The ODB service migrates the database, and a
   * deploy restarts both at once, so first wait for any pending migrations
   * rather than fail against the old schema.  Crashing instead would leave
   * obscalc down for a while, since Heroku waits a long time before retrying a
   * dyno that crashed twice.  Each check for pending migrations also beats the
   * worker heartbeat, so that obscalc doesn't look dead to monitoring while a
   * long migration runs.  If migrations are still pending after
   * `MigrationDeadline`, it fails, so that a wait that will never end shows as
   * a crashed dyno rather than a healthy heartbeat.
   */
  def startupDiagnostics[F[_]: Async: Console: Network: Logger](
    config:            Config.Database,
    heartbeat:         F[Unit],
    skipMigrationWait: Boolean
  ): F[Unit] =
    val awaitMigrations: F[Unit] =
      if skipMigrationWait then
        Logger[F].info("Not waiting for pending migrations.  Ensure that your database is up-to-date.")
      else
        FMain.awaitMigrations(heartbeat >> FMain.pendingMigrations[F](config), MigrationPollPeriod, MigrationDeadline)

    awaitMigrations >>
      FMain.runStartupDiagnostics[F](config, fatal = true, applicationName = "odb-obscalc")

  val MigrationPollPeriod: FiniteDuration =
    5.seconds

  // Long enough for any migration we expect.  After it, obscalc exits so that
  // a crashed dyno reveals that it can't start.
  val MigrationDeadline: FiniteDuration =
    15.minutes

  /** A resource that yields a Skunk session pool. */
  def databasePoolResource[F[_]: Temporal: TracerProvider: MeterProvider: Network: Console](
    config: Config.Database
  ): Resource[F, Resource[F, Session[F]]] =
    config.connection
      .sessionBuilder[F]("odb-obscalc")
      .pooled(config.maxObscalcConnections)

  def serviceUser[F[_]: Async: Network: Logger: TracerProvider: MeterProvider: ContextManager](c: Config): F[User] =
    c.ssoClient
     .use: sso =>
       sso.get(Authorization(Credentials.Token(CIString("Bearer"), c.serviceJwt)))
     .flatMap:
       case Right(u) if u.role.access === Access.Service =>
         u.pure[F]
       case Right(u) =>
         Logger[F].error(s"User $u is not allowed to execute this service") *>
           MonadThrow[F].raiseError(new RuntimeException(s"User $u doesn't have permission to execute"))
       case Left(msg) =>
         Logger[F].error(s"Failed to get service user: $msg") *>
           MonadThrow[F].raiseError(new RuntimeException("Failed to get service user"))

  def topic[F[_]: Temporal: Logger: Tracer](
    pool: Resource[F, Session[F]]
  ): Resource[F, Topic[F, ObscalcTopic.Element]] =
      for
        s <- Supervisor[F]
        t <- Resource.eval(ObscalcTopic.create(s))
        _ <- Resource.eval(OdbTopic.runFeeds("Obscalc", pool, s, p => List(ObscalcTopic.feed(p, 65536, t))))
      yield t

  def runObscalcDaemon[F[_]: {Async, Logger, Tracer as T}](
    connectionsLimit: Int,
    pollPeriod:       FiniteDuration,
    topic:            Topic[F, ObscalcTopic.Element],
    services:         Resource[F, Services[F]],
    heartbeat:        F[Unit]
  ): Resource[F, F[Outcome[F, Throwable, Unit]]] =

    // Stream of pending calc produced by watching for updates to t_obscalc.
    // We filter out anything but transitions to Pending.  Entries in the Retry
    // state are picked up via polling (see pollStream below).  By responding
    // only to events produced by moving to `Pending` we naturally debounce
    // multiple events that happen while 'Calculating'.  At the end of the
    // calculation we'll move back to 'Pending' if there were additional updates
    // or to 'Ready' otherwise.
    val eventStream: Stream[F, Obscalc.PendingCalc] =
      topic.subscribe(65536).evalMapFilter: e =>
        Option
          .when(
            e.oldState.forall(_ =!= CalculationState.Pending) &&
            e.newState.exists(_ === CalculationState.Pending)
          )(e.observationId)
          .flatTraverse: oid =>
            T.rootSpan("obscalc.event").surround:
              services.useTransactionally:
                requireServiceAccessOrThrow:
                  obscalcService.loadObs(oid)

    // Stream of pending calc produced by periodic polling.  This will pick up
    // up to 1024 entries including those that are in a 'Retry' state.  How many
    // are claimed per poll is deliberately independent of how many can be worked
    // at once (connectionsLimit, below); the surplus simply waits its turn.
    val pollStream: Stream[F, Obscalc.PendingCalc] =
      Stream
        .awakeEvery(pollPeriod)
        .evalMap: _ =>
          // These polls are noisy and not very useful to trace
          T.noopScope:
            services.useTransactionally:
              requireServiceAccessOrThrow:
                obscalcService.load(1024)
        .evalTap(_ => heartbeat)
        .flatMap(Stream.emits)

    // Combine the eventStream and the pollStream (after startup), process each
    // pending calc as it appears doing the calculation and storing the results.
    val calcAndUpdateStream: Stream[F, Unit] =
      eventStream
        .merge(pollStream)
        .evalTap: pc =>
          Logger[F].debug(s"Loaded PendingCalc ${pc.observationId}. Last invalidated at ${pc.lastInvalidation}.")
        .parEvalMapUnordered(connectionsLimit): pc =>
          T.span("obscalc.calculate").surround:
            for
              // Recompute time accounting for the observation's visits in its
              // own transaction, independent of the ITC/digest calculation so an
              // ITC failure can never stall or revert it.  A no-op if the
              // observation has no visits.  Best effort: a failure here must not
              // take down the daemon nor block the obscalc calculation.
              _ <- T.span("obscalc.timeAccounting").surround:
                     services
                       .useTransactionally:
                         requireServiceAccessOrThrow:
                           timeAccountingService.updateAll(pc.observationId)
                       .handleErrorWith: t =>
                         Logger[F].warn(t)(s"Time accounting update failed for ${pc.observationId}")
              r <- services.useNonTransactionally:
                     requireServiceAccessOrThrow:
                       obscalcService.calculateAndUpdate(pc)
            yield (pc, r)
        .evalTap: (pc, meta) =>
          Logger[F].debug(s"Stored obscalc result for ${pc.observationId}. Current status: $meta.")
        .void

    // Refreshes the calibration estimate of ready observations whose tellurics
    // changed, without recalculating them.  A failure is logged and retried on
    // the next poll rather than stopping the daemon.
    val refreshCalibrationsStream: Stream[F, Unit] =
      Stream
        .awakeEvery(pollPeriod)
        .evalMap: _ =>
          T.noopScope:
            services
              .useTransactionally:
                requireServiceAccessOrThrow:
                  obscalcService.refreshCalibrations(1024)
              .flatMap: n =>
                Logger[F].debug(s"Refreshed the calibration estimate of $n observations.").whenA(n > 0)
              .handleErrorWith: t =>
                Logger[F].warn(t)("Calibration estimate refresh failed")

    // Invalidates the observations marked by transactions that changed their
    // inputs without locking their obscalc rows (see V1422).  Invalidation
    // moves them to pending, which brings them back through
    // calcAndUpdateStream.  A failure is logged and retried on the next poll.
    // Each observation takes a transaction of its own; the limit keeps a
    // backlog from tying up the sweep's connection, and is worked off over the
    // following polls.
    val invalidateMarkedStream: Stream[F, Unit] =
      Stream
        .awakeEvery(pollPeriod)
        .evalMap: _ =>
          T.noopScope:
            services
              .useNonTransactionally:
                requireServiceAccessOrThrow:
                  obscalcService.invalidateMarked(64)
              .flatMap: n =>
                Logger[F].debug(s"Invalidated $n marked observations.").whenA(n > 0)
              .handleErrorWith: t =>
                Logger[F].warn(t)("Marked observation invalidation failed")

    // Visitor instrument visits are charged until the next chargeable visit at
    // the site starts (which happens in some other observation) or, once the
    // night is over, until dawn.  Rather than lock that other observation from
    // the event insert that starts the next visit, we periodically look for
    // recent visitor visits whose charge would now end differently and
    // invalidate them, which brings them back through calcAndUpdateStream.  A
    // failure is logged and retried on the next poll.  Only a few visits change
    // in a typical poll; the limit keeps the connection the sweep holds from
    // being tied up by a backlog, which is worked off over the following polls.
    val visitorTimeAccountingStream: Stream[F, Unit] =
      Stream
        .awakeEvery(pollPeriod)
        .evalMap: _ =>
          T.noopScope:
            services
              .useNonTransactionally:
                requireServiceAccessOrThrow:
                  timeAccountingService.invalidateStaleVisitorVisits(64)
              .flatMap: n =>
                Logger[F].debug(s"Invalidated the time accounting of $n visitor visits.").whenA(n > 0)
              .handleErrorWith: t =>
                Logger[F].warn(t)("Visitor visit time accounting sweep failed")

    // Marks the group trees with a consecutive group that an observation
    // outside it has interrupted.  The observation doesn't mark them itself,
    // since it may be in another program.
    val markInterruptedGroups: F[Unit] =
      services
        .useNonTransactionally:
          requireServiceAccessOrThrow:
            groupStandingService.markInterrupted
        .flatMap: n =>
          Logger[F].debug(s"Marked $n group trees with an interrupted sequence.").whenA(n > 0)
        .handleErrorWith: t =>
          Logger[F].warn(t)("Interrupted sequence sweep failed")

    // Recalculates the stored standing of group trees that edits marked
    // pending, or that time passing may have changed.
    val refreshGroupStandings: F[Unit] =
      services
        .useNonTransactionally:
          requireServiceAccessOrThrow:
            groupStandingService.refresh(1024)
        .flatMap: n =>
          Logger[F].debug(s"Recalculated the group standing of $n group trees.").whenA(n > 0)
        .handleErrorWith: t =>
          Logger[F].warn(t)("Group standing refresh failed")

    // Marks and then refreshes, so that an interrupted sequence is found within
    // one poll.  A failure of either is logged and retried on the next poll
    // rather than stopping the daemon, and a failure to mark doesn't hold up
    // the refresh.
    val refreshGroupStandingsStream: Stream[F, Unit] =
      Stream
        .awakeEvery(pollPeriod)
        .evalMap(_ => T.noopScope(markInterruptedGroups *> refreshGroupStandings))

    val WaitToRestart: FiniteDuration = 5.seconds

    // A failure that ends the stream interrupts the calculations in flight and
    // leaves them 'calculating', which `load` skips. Re-pend them on every
    // (re)start of the stream, not just at daemon startup.
    val resetCalculating: F[Unit] =
      T.rootSpan("obscalc.startup.reset").surround:
        services.useTransactionally:
          requireServiceAccessOrThrow:
            obscalcService.reset

    // Losing the database fails the whole stream. Restart it here rather than
    // exit: a new process cannot start while the database is down, and Heroku
    // waits a long time before retrying a dyno that crashed twice.
    val daemonStream: Stream[F, Unit] =
      (Stream.exec(resetCalculating) ++
        calcAndUpdateStream
          .merge(refreshCalibrationsStream)
          .merge(invalidateMarkedStream)
          .merge(visitorTimeAccountingStream)
          .merge(refreshGroupStandingsStream))
        .attempts(Stream.constant(WaitToRestart))
        .evalTap:
          case Left(e)  => Logger[F].error(e)(s"Obscalc daemon crashed, restarting in $WaitToRestart")
          case Right(_) => ().pure[F]
        .void

    for
      _ <- Resource.eval(Logger[F].info("Processing PendingCalc"))
      o <- daemonStream.compile.drain.background
    yield o

  def services[F[_]: Async: Parallel: UUIDGen: Tracer: Logger: LoggerFactory](
    user:        User,
    mapping:     Session[F] => Mapping[F],
    emailConfig: Config.Email,
    commitHash:  CommitHash,
    calculator:  TimeEstimateCalculatorImplementation.ForInstrumentMode,
    httpClient:  Client[F],
    itcClient:   ItcClient[F],
    gaiaClient:  GaiaClient[F],
    horizonsClient: HorizonsClient[F],
  )(session: Session[F]): F[Services[F]] =
    Services.forUser(
      user,
      mapping.some,
      emailConfig,
      commitHash,
      calculator,
      httpClient,
      itcClient,
      gaiaClient,
      S3FileService.noop[F],
      horizonsClient,
      TelluricTargetsClient.noop[F],
      GoaClient.noop[F]
    )(session).pure

  /**
   * Our main server, as a resource that starts up our server on acquire and shuts it all down
   * in cleanup, yielding an `ExitCode`. Users will `use` this resource and hold it forever.
   */
  def server[F[_]: Async: Compression: Parallel: Logger: LoggerFactory: Tracer: TracerProvider: Meter: MeterProvider: ContextManager: Console: Network: SecureRandom](
    skipMigrationWait: Boolean
  ): Resource[F, F[Outcome[F, Throwable, Unit]]] =
    for
      c          <- Resource.eval(Config.fromCiris.load[F])
      _          <- Resource.eval(banner[F](c))
      heartbeat  <- WorkerHeartbeat.resource[F]("obscalc")
      _          <- Resource.eval(startupDiagnostics[F](c.database, heartbeat, skipMigrationWait))
      pool       <- databasePoolResource[F](c.database)
      enums      <- Resource.eval(pool.use(Enums.load))
      http       <- c.httpClientResource
      gaiaClient <- c.gaiaClient
      itc        <- c.itcClient
      horizonsClient <- c.horizonsClientResource
      ptc        <- Resource.eval(pool.use(TimeEstimateCalculatorImplementation.fromSession(_, enums)))
      t          <- topic(pool)
      user       <- Resource.eval(serviceUser[F](c))
      _          <- Resource.eval(Services.asSuperUser(UserService.fromPool(pool).canonicalizeUser(user)))
      schema     <- Resource.eval(OdbMapping.loadSchema[F])
      mapping     = (s: Session[F]) =>
                      OdbMapping.forObscalc(
                        Resource.pure(s),
                        SkunkMonitor.noopMonitor[F],
                        c.goaUsers,
                        gaiaClient,
                        itc,
                        c.commitHash,
                        ptc,
                        http,
                        horizonsClient,
                        GoaClient.noop[F],
                        c.email,
                        schema
                      )
      o          <- runObscalcDaemon(
                      c.database.obscalcWorkers,
                      c.obscalcPoll,
                      t,
                      pool.evalMap(
                        services(
                          user,
                          mapping,
                          c.email,
                          c.commitHash,
                          ptc,
                          http,
                          itc,
                          gaiaClient,
                          horizonsClient,
                      )),
                      heartbeat
                    )
    yield o

  /** Our logical entry point. */
  def runF(skipMigrationWait: Boolean)(using Logger[IO], LoggerFactory[IO]): IO[ExitCode] =
    (for
      c                      <- Resource.eval(Config.fromCiris.load[IO])
      given OtelServices[IO] <- OdbTelemetry.otel(ServiceName, c)
      o                      <- server[IO](skipMigrationWait)
    yield o).use: o =>
      o.flatMap:
        case Outcome.Succeeded(_) => Logger[IO].info("Obscalc completed.")  >> ExitCode.Success.pure[IO]
        case Outcome.Errored(e)   => Logger[IO].error(e)("Obscalc failed.") >> ExitCode.Error.pure[IO]
        case Outcome.Canceled()   => Logger[IO].info("Obscalc cancelled.")  >> ExitCode.Success.pure[IO]
