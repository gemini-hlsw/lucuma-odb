// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.sso.service
package simulator

import cats.Monad
import cats.effect.*
import cats.effect.std.Console
import cats.syntax.all.*
import ciris.Secret
import com.comcast.ip4s.Host
import com.comcast.ip4s.Port
import com.dimafeng.testcontainers.GenericContainer
import com.dimafeng.testcontainers.PostgreSQLContainer
import com.dimafeng.testcontainers.munit.TestContainerForAll
import fs2.io.net.Network
import lucuma.common.config.DatabaseConnection
import lucuma.common.config.DatabaseSsl
import lucuma.common.config.Environment
import lucuma.core.model.GuestUser
import lucuma.core.model.ServiceUser
import lucuma.core.model.StandardUser
import lucuma.sso.client.SsoJwtReader
import lucuma.sso.service.config.Config
import lucuma.sso.service.config.OrcidConfig
import lucuma.sso.service.database.Database
import lucuma.sso.service.graphql.GraphQLRoutes
import lucuma.sso.service.orcid.OrcidService
import munit.Suite
import munit.diff.console.AnsiColors
import org.http4s.HttpRoutes
import org.http4s.Uri
import org.http4s.client.Client
import org.http4s.client.middleware.CookieJar
import org.http4s.client.middleware.PublicSuffixMatcher
import org.http4s.implicits.*
import org.http4s.server.Router
import org.testcontainers.containers.PostgreSQLContainer.POSTGRESQL_PORT
import org.testcontainers.containers.wait.strategy.Wait
import org.testcontainers.images.builder.ImageFromDockerfile
import org.typelevel.log4cats.Logger
import org.typelevel.otel4s.metrics.Meter.Implicits.noop
import org.typelevel.otel4s.trace.Tracer.Implicits.noop

import java.nio.file.Paths
import scala.jdk.CollectionConverters.MapHasAsJava

object SsoTestDb:
  val dbImageEnv: Map[String, String] = Map(
    "POSTGRES_USER"     -> PostgreSQLContainer.defaultUsername,
    "POSTGRES_PASSWORD" -> PostgreSQLContainer.defaultPassword,
    "POSTGRES_DB"       -> PostgreSQLContainer.defaultDatabaseName
  )

  /**
   * CI prebuilds this image with a cached docker build and points SSO_TEST_DB_IMAGE at it
   * (see githubWorkflowBuildPreamble in build.sbt).
   * When the variable is not set, build the image locally.
   *
   * When built locally, a single image instance is shared by all suites in the JVM.
   * Concurrent suites would otherwise each run `docker build` against the same
   * `lucuma-sso-test-db` tag and race on tagging it. `ImageFromDockerfile` memoizes its
   * build result (double-checked in `LazyFuture`), so with a shared instance the first
   * suite builds and the rest block on the same build.
   */
  val dbImage: GenericContainer.DockerImage =
    sys.env.get("SSO_TEST_DB_IMAGE") match
      case Some(prebuilt) =>
        prebuilt
      case None           =>
        // in CI, while running tests from sbt cli, or using vscode test explorer with bloop, the tests
        // start in the root directory of the project. In that case, the dockerfile is in the
        // modules/sso-service/src directory.
        // However, using vscode test explorer with sbt, the tests start in 'modules/sso-service'.
        // We'll handle both cases here.
        val dockerPrefix = Paths.get("modules", "sso-service")
        val dockerSuffix = Paths.get("src", "Dockerfile")
        val dockerPath = if (Paths.get(".").toAbsolutePath.normalize.endsWith(dockerPrefix))
          dockerSuffix
        else
          dockerPrefix.resolve(dockerSuffix)

        new ImageFromDockerfile("lucuma-sso-test-db")
          .withDockerfile(dockerPath)
          .withBuildArgs(dbImageEnv.asJava)

trait SsoSimulator extends TestContainerForAll { self: Suite =>

  val debug = true

  val jlogger: org.slf4j.Logger =
    org.slf4j.LoggerFactory.getLogger("lucuma-sso-test-container")

  var container: Containers = null
  override def afterContainersStart(c: GenericContainer): Unit =
    container = c

  override val containerDef: GenericContainer.Def[GenericContainer] =
    val dbContainer = GenericContainer(
      SsoTestDb.dbImage,
      env = SsoTestDb.dbImageEnv,
      exposedPorts = Seq(POSTGRESQL_PORT),
      waitStrategy = Wait
        .forLogMessage(".*database system is ready to accept connections.*", 1)
        .withStartupTimeout(java.time.Duration.ofSeconds(15))
    )
    if (debug) {
      dbContainer.container.withLogConsumer { f =>
        jlogger.debug(s"${AnsiColors.CYAN}${f.getUtf8String().trim()}${AnsiColors.Reset}")
      }: Unit
    }
    new GenericContainer.Def(dbContainer) {}


  object SsoSimulator {

    val config =
      Config.local(null, None)
        .copy(scheme = Uri.Scheme.https) // no ORCID config since we're faking ORCID
        // The ORCID callback (stage 2) goes to the public URI, which must be on the same host as
        // stage 1 (Fixture.SsoRoot), because the login nonce cookie is host-only.
        .copy(hostname = Fixture.SsoHost)
        .copy(database = DatabaseConnection(
          host     = Host.fromString(container.containerIpAddress).get,
          port     = Port.fromInt(container.mappedPort(POSTGRESQL_PORT)).get,
          database = PostgreSQLContainer.defaultDatabaseName,
          user     = PostgreSQLContainer.defaultUsername,
          password = Secret(PostgreSQLContainer.defaultPassword),
          ssl      = DatabaseSsl.Prefer
        ))

    // An OdbClient that just generates the request and returns.
    private def odbClient[F[_]: Monad](
      ssoJwtWriter: SsoJwtWriter[F],
      odbRootUri: Uri,
      serviceUser: ServiceUser
    ): OdbClient[F] =
      new OdbClient[F]:
        def transferOwnership(from: GuestUser, to: StandardUser): F[Unit] =
          chownRequest(from, to, ssoJwtWriter, odbRootUri, serviceUser).void

    // The exact same routes and database used by SSO, but a fake ORCID back end
    private def httpRoutes[F[_]: Async: Console: Logger: Network]: Resource[F, (Resource[F, Database[F]], OrcidSimulator[F], HttpRoutes[F], SsoJwtReader[F], SsoJwtWriter[F])] =
      for {
        sim     <- Resource.eval(OrcidSimulator[F])
        pool    <- FMain.databasePoolResource[F](config.database)
        dbPool   = pool.map(Database.fromSession(_))
        svcUser <- dbPool.evalMap(_.getSsoServiceUser)
        hub     <- ApiKeyRevocationHub(pool)
        service <- GraphQLRoutes.service(pool, hub)
      } yield (dbPool, sim, Routes[F](
          dbPool    = dbPool,
          orcid     = OrcidService(OrcidConfig.orcidHost(Environment.Production), "unused", "unused", sim.client),
          odb       = odbClient[F](config.ssoJwtWriter, config.odbRootUri, svcUser),
          jwtReader = config.ssoJwtReader,
          jwtWriter = config.ssoJwtWriter,
          publicUri = config.publicUri,
          cookies   = CookieService[F]("gemini.edu", true),
          cookieDomain = "gemini.edu",
          environment = Environment.Production,
        ) <+> GraphQLRoutes(
          LocalSsoClient(config.ssoJwtReader, dbPool),
          service,
          null // !!!
        ), config.ssoJwtReader, config.ssoJwtWriter)

    /**
     * An SSO server backed by a simulated ORCID server. The `F[Client[F]]` makes a new client with
     * its own empty cookie jar each time it runs, so a test can act as more than one browser
     * against the same server.
     */
    def browsers[F[_]: Async: Logger: Console: Network]: Resource[F, (Resource[F, Database[F]], OrcidSimulator[F], F[Client[F]], SsoJwtReader[F], SsoJwtWriter[F])] =
      httpRoutes[F].map { case (pool, sim, routes, reader, writer) =>
        val client = Client.fromHttpApp(Router("/" -> routes).orNotFound)
        val clientʹ = Client[F] { req =>
          for {
            _   <- Resource.eval(Logger[F].debug(s"""Request(method=${req.method}, uri=${req.uri}, headers=${req.headers})"""))
            res <- client.run(req)
            _   <- Resource.eval(Logger[F].debug(s"""Response(status=${res.status}, headers=${res.headers})"""))
          } yield res
        }
        (pool, sim, CookieJar.impl[F](PublicSuffixMatcher.default)(clientʹ), reader, writer)
      }

    /** An Http client that hits an SSO server backed by a simulated ORCID server. */
    def apply[F[_]: Async: Logger: Console: Network]: Resource[F, (Resource[F, Database[F]], OrcidSimulator[F], Client[F], SsoJwtReader[F], SsoJwtWriter[F])] =
      browsers[F].evalMap { case (pool, sim, newBrowser, reader, writer) =>
        newBrowser.map(client => (pool, sim, client, reader, writer))
      }

  }
}
