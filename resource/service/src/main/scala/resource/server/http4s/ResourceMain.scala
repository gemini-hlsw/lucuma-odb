// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package resource.server.http4s

import buildinfo.BuildInfo
import cats.effect.*
import cats.effect.std.Console
import cats.effect.syntax.all.*
import cats.syntax.all.*
import com.comcast.ip4s.*
import fs2.*
import fs2.compression.Compression
import fs2.io.file.Files
import fs2.io.net.*
import grackle.http4s.GraphQLRoutes
import grackle.http4s.RoutesConfig
import grackle.skunk.SkunkMonitor
import lucuma.common.config.Environment
import lucuma.common.middleware.HstsMiddleware
import lucuma.common.middleware.PlaygroundRedirect
import lucuma.common.middleware.UserContext
import lucuma.core.model.User
import lucuma.odb.StartupChecks.runChecks
import lucuma.otel.OtelServices
import lucuma.otel.OtelServices.given
import lucuma.otel.OtelSetup
import lucuma.sso.client.SsoClient
import org.flywaydb.core.Flyway
import org.http4s.*
import org.http4s.client.Client
import org.http4s.ember.client.EmberClientBuilder
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.server.*
import org.http4s.server.websocket.WebSocketBuilder2
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger
import org.typelevel.otel4s.context.ContextManager
import org.typelevel.otel4s.metrics.Meter
import org.typelevel.otel4s.metrics.MeterProvider
import org.typelevel.otel4s.trace.Tracer
import org.typelevel.otel4s.trace.TracerProvider
import resource.model.config.*
import resource.server.StartupDiagnostics
import resource.server.graphql.ResourceMapping
import skunk.*

object ResourceMain extends IOApp.Simple {

  private val GraphQLConfig: RoutesConfig = RoutesConfig.Default

  override def run: IO[Unit] = webServer[IO].useForever

  def webServer[F[_]: {Async, LiftIO, Compression, Console, Files, Network}]: Resource[F, Server] =
    for
      given Logger[F] = Slf4jLogger.getLoggerFromName[F]("resource")
      conf           <- ResourceConfiguration.fromCiris.load[F].toResource
      _              <- printBanner(conf).toResource

      _ <- resetDatabase(conf.database).toResource
      _ <- migrateDatabase(conf.database).toResource
      _ <- runStartupDiagnostics(conf.database).toResource

      given OtelServices[F] <- OtelSetup.resource(
                                 "lucuma-resource",
                                 BuildInfo.gitHeadCommit.getOrElse("000000"),
                                 conf.otel
                               )
      ssoClient             <- ssoClientResource[F](conf.sso)
      r                     <- routesResource[F](conf.database, conf.environment, conf.domain, ssoClient)
      s                     <- server(conf, r)
    yield s

  def ssoClientResource[F[_]: {Async, Network, Logger}](
    config: SsoConfiguration
  ): Resource[F, SsoClient[F, User]] =
    EmberClientBuilder.default[F].build.evalMap(ssoClient[F](config, _))

  def ssoClient[F[_]: {Async, Logger}](
    config:     SsoConfiguration,
    httpClient: Client[F]
  ): F[SsoClient[F, User]] =
    SsoClient
      .initial(
        serviceJwt = config.serviceJwt,
        ssoRoot = config.root,
        jwtReader = config.jwtReader[F],
        httpClient = httpClient
      )
      .map(_.map(_.user))

  def routes[F[_]: {Async, Files}](
    graphQL:         GraphQLRoutes[F]
  )(wsb: WebSocketBuilder2[F]): HttpRoutes[F] = Router[F](
    "/"         -> new StaticRoutes().service,
    "/resource" -> (graphQL.routes(wsb) <+> PlaygroundRedirect[F](GraphQLConfig))
  )

  def routesResource[
    F[_]: {Async, Tracer, Meter, TracerProvider, MeterProvider, ContextManager, Logger, Console,
      Network, Files, Compression}
  ](
    databaseConfig: DatabaseConfiguration,
    environment:    Environment,
    domain:         Seq[String],
    ssoClient:      SsoClient[F, User]
  ): Resource[F, WebSocketBuilder2[F] => HttpApp[F]] =
    for
      pool       <- databasePool(databaseConfig)
      schema     <- GraphQlRoutes.loadSchema[F].toResource
      graphQL    <- GraphQLRoutes[F](
                      ResourceMapping(pool, SkunkMonitor.noopMonitor[F])(schema),
                      UserContext.authenticator(ssoClient),
                      GraphQLConfig
                    ).toResource
      r           = routes(graphQL)
      middleware  = ServerMiddleware(environment, domain, ssoClient)
      instrument <- ServerMiddleware.instrumentation[F].toResource
    yield wsb =>
      instrument(HstsMiddleware.hsts[F](environment).apply(middleware(r(wsb)).orNotFound))

  def server[F[_]: {Async, Network}](
    conf: ResourceConfiguration,
    app:  WebSocketBuilder2[F] => HttpApp[F]
  ): Resource[F, Server] = EmberServerBuilder
    .default[F]
    .withHost(ipv4"0.0.0.0")
    .withPort(conf.port)
    .withHttpWebSocketApp(app)
    .build

  def databasePool[F[_]: {Temporal, TracerProvider, MeterProvider, Console, Network}](
    config: DatabaseConfiguration
  ): Resource[F, Resource[F, Session[F]]] =
    sessionBuilder(config).pooled(config.maxConnections)

  private def sessionBuilder[F[_]: {Temporal, TracerProvider, MeterProvider, Console, Network}](
    config: DatabaseConfiguration
  ): Session.Builder[F] =
    config.connection.sessionBuilder[F]("lucuma-resource")

  /**
   * Compares every Resource Postgres enum with its Scala enum and fails if any differs or if a
   * Postgres enum has no check. It runs before telemetry is set up, so its session is not traced.
   */
  def runStartupDiagnostics[F[_]: {Temporal, Console, Network, Logger}](
    config: DatabaseConfiguration
  ): F[Unit] =
    given TracerProvider[F] = TracerProvider.noop
    given MeterProvider[F]  = MeterProvider.noop
    sessionBuilder(config).single.use: db =>
      given Session[F] = db
      runChecks(StartupDiagnostics.checks, fatal = true)

  private def printBanner[F[_]: {Logger as L}](conf: ResourceConfiguration): F[Unit] = {
    val runtime    = Runtime.getRuntime
    val memorySize = java.lang.management.ManagementFactory
      .getOperatingSystemMXBean()
      .asInstanceOf[com.sun.management.OperatingSystemMXBean]
      .getTotalMemorySize()

    val banner = """
▄▄▄▄▄▄▄                                             
███▀▀███▄                                           
███▄▄███▀ ▄█▀█▄ ▄█▀▀▀ ▄███▄ ██ ██ ████▄ ▄████ ▄█▀█▄ 
███▀▀██▄  ██▄█▀ ▀███▄ ██ ██ ██ ██ ██ ▀▀ ██    ██▄█▀ 
███  ▀███ ▀█▄▄▄ ▄▄▄█▀ ▀███▀ ▀██▀█ ██    ▀████ ▀█▄▄▄ 

"""

    val msg =
      s"""Starting Resource Server
          | environment          : ${conf.environment}
          | port                 : ${conf.port}
          | version (git commit) : ${BuildInfo.gitHeadCommit.getOrElse("----")}
          | tracing              : ${conf.otel.fold("No-op (silent)")(c =>
          s"OpenTelemetry (OTLP) endpoint=${c.endpoint} environment=${c.environment}"
        )}
          |
          | cores                : ${runtime.availableProcessors()}
          | current JVM memory   : ${runtime.totalMemory() / 1024 / 1024} MB
          | maximum JVM memory   : ${runtime.maxMemory() / 1024 / 1024} MB
          | total RAM            : ${memorySize / 1024 / 1024} MB
          | java version         : ${System.getProperty("java.version")}
          |""".stripMargin

    L.info(banner + msg)
  }

  /**
   * Drop every object in the application schema with Flyway clean. Flyway recreates them on
   * migrate.
   */
  def resetDatabase[F[_]: {Sync, Logger}](
    config: DatabaseConfiguration
  ): F[Unit] =
    (Logger[F].warn(s"Resetting database '${config.connection.database}'") *>
      Sync[F].delay {
        Flyway
          .configure()
          .loggers("slf4j")
          .dataSource(config.connection.jdbcUrl,
                      config.connection.user,
                      config.connection.password.value
          )
          .cleanDisabled(false)
          .load()
          .clean()
      }.void).whenA(config.resetDatabase)

  /**
   * A startup action that runs database migrations using Flyway.
   */
  def migrateDatabase[F[_]: {Sync, Logger}](
    config: DatabaseConfiguration
  ): F[Unit] =
    Sync[F]
      .delay {
        Flyway
          .configure()
          .loggers("slf4j")
          .dataSource(config.connection.jdbcUrl,
                      config.connection.user,
                      config.connection.password.value
          )
          .baselineOnMigrate(true)
          .load()
          .migrate()
      }
      .flatMap: result =>
        Logger[F].info(
          s"Database migration completed with ${result.migrationsExecuted} migrations applied"
        )
      .unlessA(config.skipMigration)

}
