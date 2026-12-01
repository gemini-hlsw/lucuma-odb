// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

import cats.data.Ior
import cats.data.NonEmptyChain
import cats.effect.Async
import cats.effect.IO
import cats.effect.Resource
import cats.effect.std.Supervisor
import cats.effect.std.UUIDGen
import cats.effect.unsafe.IORuntime
import cats.effect.unsafe.IORuntimeConfig
import cats.implicits.*
import ciris.Secret
import clue.FetchClient
import clue.GraphQLDocument
import clue.GraphQLOperation
import clue.ResponseException
import clue.http4s.Http4sHttpBackend
import clue.http4s.Http4sHttpClient
import clue.http4s.Http4sWebSocketBackend
import clue.http4s.Http4sWebSocketClient
import clue.model.GraphQLErrors
import clue.websocket.WebSocketClient
import com.comcast.ip4s.Host
import com.comcast.ip4s.Port
import com.dimafeng.testcontainers.GenericContainer
import com.dimafeng.testcontainers.PostgreSQLContainer
import com.dimafeng.testcontainers.munit.TestContainerForAll
import eu.timepit.refined.types.numeric.PosInt
import fs2.Stream
import fs2.io.net.tls.TLSContext
import fs2.text.utf8
import grackle.Mapping
import grackle.Result
import grackle.Result.Failure
import grackle.Result.Success
import grackle.Result.Warning
import grackle.skunk.SkunkMonitor
import grackle.sql.SqlStatsMonitor.SqlStats
import io.circe.Decoder
import io.circe.Encoder
import io.circe.Json
import io.circe.JsonObject
import io.circe.syntax.*
import io.laserdisc.pure.s3.tagless.S3AsyncClientOp
import lucuma.catalog.clients.GaiaClient
import lucuma.catalog.goa.GoaClient
import lucuma.catalog.goa.GoaClientMock
import lucuma.catalog.telluric.TelluricTargetsClient
import lucuma.catalog.votable.CatalogAdapter
import lucuma.common.config.DatabaseConnection
import lucuma.common.config.DatabaseSsl
import lucuma.common.config.Environment
import lucuma.common.middleware.UserContext
import lucuma.core.data.EmailAddress
import lucuma.core.data.Zipper
import lucuma.core.enums.Band
import lucuma.core.enums.Flamingos2ReadMode
import lucuma.core.enums.GnirsReadMode
import lucuma.core.math.SignalToNoise
import lucuma.core.math.SingleSN
import lucuma.core.math.TotalSN
import lucuma.core.math.Wavelength
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.ServiceUser
import lucuma.core.model.User
import lucuma.core.syntax.timespan.*
import lucuma.core.util.RetryFlakyTests
import lucuma.core.util.TimeSpan
import lucuma.horizons.HorizonsClient
import lucuma.itc.AsterismIntegrationTimeOutcomes
import lucuma.itc.IntegrationTime
import lucuma.itc.ItcCcd
import lucuma.itc.ItcResultReadMode
import lucuma.itc.ItcVersions
import lucuma.itc.SignalToNoiseAt
import lucuma.itc.TargetIntegrationTime
import lucuma.itc.TargetIntegrationTimeOutcome
import lucuma.itc.client.ClientCalculationResult
import lucuma.itc.client.ImagingInput
import lucuma.itc.client.InstrumentMode
import lucuma.itc.client.ItcClient
import lucuma.itc.client.SpectroscopyInput
import lucuma.odb.Config
import lucuma.odb.FMain
import lucuma.odb.data.ItcPeakPixel
import lucuma.odb.data.OdbError
import lucuma.odb.data.OdbErrorClueExtensions.*
import lucuma.odb.graphql.enums.Enums
import lucuma.odb.logic.TimeEstimateCalculatorImplementation
import lucuma.odb.sequence.util.CommitHash
import lucuma.odb.service.AttachmentFileService.AttachmentException
import lucuma.odb.service.S3FileService
import lucuma.odb.service.Services
import lucuma.odb.service.Services.ServiceAccess
import lucuma.odb.service.Services.Syntax.*
import lucuma.otel.OtelServices
import lucuma.otel.OtelServices.given
import lucuma.otel.OtelSetup
import lucuma.refined.*
import munit.AnyFixture
import munit.CatsEffectSuite
import munit.Location
import munit.diff.console.AnsiColors
import org.http4s.Uri
import org.http4s.blaze.server.BlazeServerBuilder
import org.http4s.circe.jsonEncoderOf
import org.http4s.client.Client
import org.http4s.ember.client.EmberClientBuilder
import org.http4s.headers.Authorization
import org.http4s.jdkhttpclient.JdkHttpClient
import org.http4s.jdkhttpclient.JdkWSClient
import org.http4s.server.Server
import org.http4s.server.websocket.WebSocketBuilder2
import org.http4s.syntax.literals.*
import org.http4s.{Uri as Http4sUri, *}
import org.slf4j
import org.testcontainers.containers.PostgreSQLContainer.POSTGRESQL_PORT
import org.testcontainers.containers.wait.strategy.Wait
import org.testcontainers.images.builder.ImageFromDockerfile
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.log4cats.slf4j.Slf4jLogger
import org.typelevel.otel4s.context.ContextManager
import org.typelevel.otel4s.metrics.Meter
import org.typelevel.otel4s.metrics.MeterProvider
import org.typelevel.otel4s.trace.Tracer
import org.typelevel.otel4s.trace.TracerProvider
import skunk.Session
import software.amazon.awssdk.services.s3.model.S3Exception
import software.amazon.awssdk.services.s3.presigner.S3Presigner

import java.net.SocketException
import java.nio.file.Paths
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

object OdbSuite:
  def reportFailure: Throwable => Unit =
    case e: IllegalArgumentException if e.getMessage == "statusCode" => () // swallow annoying error ... not sure where it comes from though ... :-\
    case _: AttachmentException => ()
    case _: S3Exception => ()
    case e: SocketException if e.getMessage == "Connection reset" => ()
    case e => print("OdbSuite.reportFailure: "); e.printStackTrace

  // a runtime that is constructed the same as global, but lets us see unhandled errors (above)
  val runtime: IORuntime =
    val (compute, _, _) = IORuntime.createWorkStealingComputeThreadPool(reportFailure = reportFailure)
    val (blocking, _) = IORuntime.createDefaultBlockingExecutionContext()
    val (scheduler, _) = IORuntime.createDefaultScheduler()
    IORuntime(compute, blocking, scheduler, () => (), IORuntimeConfig())

  val dbImageEnv: Map[String, String] = Map(
    "POSTGRES_USER"     -> PostgreSQLContainer.defaultUsername,
    "POSTGRES_PASSWORD" -> PostgreSQLContainer.defaultPassword,
    "POSTGRES_DB"       -> PostgreSQLContainer.defaultDatabaseName
  )

  /**
   * CI prebuilds this image with a cached docker build and points ODB_TEST_DB_IMAGE at it (see githubWorkflowBuildPreamble in build.sbt).
   * When the variable is not set, build the image locally.
   *
   * When built locally, a single image instance is shared by all suites in the JVM.
   * Concurrent suites would otherwise each run `docker build` against the same
   * `lucuma-odb-test-db` tag and race on tagging it. `ImageFromDockerfile` memoizes its
   * build result (double-checked in `LazyFuture`), so with a shared instance the first
   * suite builds and the rest block on the same build.
   */
  val dbImage: GenericContainer.DockerImage =
    sys.env.get("ODB_TEST_DB_IMAGE") match
      case Some(prebuilt) =>
        prebuilt
      case None           =>
        // in CI, while running tests from sbt cli, or using vscode test explorer with bloop, the tests
        // start in the root directory of the project. In that case, the dockerfile is in the
        // modules/service/src directory.
        // However, using vscode test explorer with sbt, the tests start in 'modulues/service'.
        // We'll handle both cases here.
        val dockerPrefix = Paths.get("modules", "service")
        val dockerSuffix = Paths.get("src", "Dockerfile")
        val dockerPath = if (Paths.get(".").toAbsolutePath.normalize.endsWith(dockerPrefix))
          dockerSuffix
        else
          dockerPrefix.resolve(dockerSuffix)

        new ImageFromDockerfile("lucuma-odb-test-db")
          .withDockerfile(dockerPath)
          .withBuildArgs(dbImageEnv.asJava)

/**
 * Mixin that allows execution of GraphQL operations on a per-suite instance of the Odb, shared
 * among all tests.
 */
abstract class OdbSuite(debug: Boolean = false) extends CatsEffectSuite with TestContainerForAll with DatabaseOperations with ServiceOperations with TestSsoClient with ChronicleOperations with RetryFlakyTests {
  override implicit def munitIoRuntime: IORuntime = OdbSuite.runtime

  override def munitIOTimeout: Duration = 1.minute

  // This is generally useful so put it here
  given EntityEncoder[IO, Json] = jsonEncoderOf

  /**
    * Run an http request against the test ODB.
    * @param user an Auth header will be added for this user
    * @param mkReq allows you to get the base URI, necessary for constructing requests
    */
  def runHttpRequestAs(user: User)(mkReq: Uri => Request[IO]): Resource[IO, Response[IO]] =
    for
      svr    <- server
      auth   <- Resource.eval(authorizationHeader(user))
      req     = mkReq(svr.baseUri).putHeaders(auth)
      client <- httpClientResource
      res    <- client.run(req)
    yield res

  /** Ensure that exactly the specified errors are reported, in order. */
  def interceptGraphQL(messages: String*)(fa: IO[Any])(using Location): IO[Unit] =
    fa.attempt.flatMap {
      case Left(ResponseException(errors, _)) =>
        assertEquals(errors.toList.map(_.message), messages.toList).pure[IO]
      case Left(other) => IO.raiseError(other)
      case Right(a) => fail(s"Expected failure, got $a")
    }

  /** Intercept a single OdbError */
  def interceptOdbError(fa: IO[Any])(f: PartialFunction[OdbError, Unit])(using Location): IO[Unit] =
    fa.attempt.flatMap {
      case Left(e @ ResponseException(errors, _)) =>
        errors.toList.flatMap(OdbError.fromGraphQLError) match
          case List(odbe) =>
            IO(f.applyOrElse(odbe, e => fail(s"OdbError predicate failed on $e")))
          case _ => IO.raiseError(e)
      case Left(other) => IO.raiseError(other)
      case Right(a) => fail(s"Expected failure, got $a")
    }

  private val it = Iterator.from(1)

  /** Generate a new id, impurely. */
  def nextId: Long = it.next().toLong

  val jlogger: slf4j.Logger =
    slf4j.LoggerFactory.getLogger("lucuma-odb-test-container")

  var container: Containers = null

  override def afterContainersStart(c: GenericContainer): Unit =
    container = c

    /**
     * Build a single PostgreSQL container for test suites. Runs all migrations and database initialization in the image build.
     *
     * The shared [[OdbSuite.dbImage]] is built once per JVM, for the first suite that needs it; subsequent (and concurrent) suites reuse it. Skipping the long db initialization.
     */
  override val containerDef: GenericContainer.Def[GenericContainer] =
    val dbContainer = GenericContainer(
      OdbSuite.dbImage,
      env = OdbSuite.dbImageEnv,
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

  given LoggerFactory[IO] =
    Slf4jFactory.create[IO]

  implicit val log: Logger[IO] =
    Slf4jLogger.getLoggerFromName("lucuma-odb-test")

  val FakeItcVersions: ItcVersions =
    ItcVersions("foo", "bar".some)

  val FakeBandOrLine: Either[Band, Wavelength] =
    Band.B.asLeft

  val FakeItcResult: IntegrationTime =
    IntegrationTime(
      10.secTimeSpan,
      PosInt.unsafeFrom(6)
    )

  // Provides a hook to allow test cases to alter the dummy ITC results.
  def fakeItcImagingResult: IntegrationTime =
    FakeItcResult

  def fakeItcSpectroscopyResult: IntegrationTime =
    FakeItcResult

  // Input-dependent ITC result hooks - override these for target-specific responses
  def fakeItcImagingResultFor(input: ImagingInput): Option[IntegrationTime] =
    None

  def fakeItcSpectroscopyResultFor(input: SpectroscopyInput): Option[IntegrationTime] =
    None

  val FakeItcCcds: List[ItcCcd] =
    List(1000.0, 2500.0).map: peak =>
      ItcCcd(
        singleSNRatio                 = SingleSN(SignalToNoise.unsafeFromBigDecimalExact(6)),
        maxSingleSNRatio              = None,
        totalSNRatio                  = TotalSN(SignalToNoise.unsafeFromBigDecimalExact(7)),
        maxTotalSNRatio               = None,
        wavelengthForMaxTotalSNRatio  = None,
        wavelengthForMaxSingleSNRatio = None,
        peakPixelFlux                 = peak,
        wellDepth                     = 100000.0,
        ampGain                       = 2.0,
        warnings                      = Nil
      )

  val FakeItcPeakPixel: ItcPeakPixel =
    ItcPeakPixel(FakeItcCcds.map(_.peakPixelFlux).max, FakeItcCcds.map(_.adu).max)

  def fakeSignalToNoiseAt(w: Wavelength): SignalToNoiseAt =
    SignalToNoiseAt(
      w,
      SingleSN(SignalToNoise.unsafeFromBigDecimalExact(6)),
      TotalSN(SignalToNoise.unsafeFromBigDecimalExact(7))
    )

  // OCS echoes the requested coadds back in its result; only GNIRS requests carry any.
  private def requestedCoadds(mode: lucuma.itc.client.InstrumentMode): PosInt =
    mode match
      case lucuma.itc.client.InstrumentMode.GnirsSpectroscopy(coadds = c) => c
      case lucuma.itc.client.InstrumentMode.GnirsImaging(coadds = c)      => c
      case _                                                               => PosInt.unsafeFrom(1)

  // OCS echoes the requested read mode back in time-and-count mode and selects its own in
  // S/N mode; the fake stands in for that selection with the exposure time rule, unless the
  // test's result already carries one.
  private def fakeReadMode(mode: InstrumentMode, exposureTime: TimeSpan): Option[ItcResultReadMode] =
    mode.exposureTimeMode match
      case ExposureTimeMode.TimeAndCountMode(_, _, _) =>
        mode match
          case InstrumentMode.GnirsSpectroscopy(readMode = r)      => ItcResultReadMode.Gnirs(r).some
          case InstrumentMode.GnirsImaging(readMode = r)           => ItcResultReadMode.Gnirs(r).some
          case InstrumentMode.Flamingos2Spectroscopy(readMode = r) => ItcResultReadMode.Flamingos2(r).some
          case InstrumentMode.Flamingos2Imaging(readMode = r)      => ItcResultReadMode.Flamingos2(r).some
          case _                                                   => None
      case ExposureTimeMode.SignalToNoiseMode(_, _)   =>
        mode match
          case InstrumentMode.GnirsSpectroscopy(readMode = _) | InstrumentMode.GnirsImaging(readMode = _)           =>
            ItcResultReadMode.Gnirs(GnirsReadMode.forExposureTime(exposureTime)).some
          case InstrumentMode.Flamingos2Spectroscopy(readMode = _) | InstrumentMode.Flamingos2Imaging(readMode = _) =>
            ItcResultReadMode.Flamingos2(Flamingos2ReadMode.forExposureTime(exposureTime)).some
          case _                                                                                                    =>
            None

  protected def withFakeReadMode(mode: InstrumentMode, result: IntegrationTime): IntegrationTime =
    result.copy(readMode = result.readMode.orElse(fakeReadMode(mode, result.exposureTime)))

  protected def itcClient: ItcClient[IO] =
    new ItcClient[IO] {

      override def imaging(input: ImagingInput, useCache: Boolean): IO[ClientCalculationResult] =
        val result = withFakeReadMode(input.mode, fakeItcImagingResultFor(input).getOrElse(fakeItcImagingResult).copy(coadds = requestedCoadds(input.mode)))
        ClientCalculationResult(
          FakeItcVersions,
          AsterismIntegrationTimeOutcomes(
            NonEmptyChain.fromSeq(
              List.fill(input.asterism.length)(
                TargetIntegrationTimeOutcome(
                  TargetIntegrationTime(Zipper.one(result), FakeBandOrLine, None, FakeItcCcds).asRight
                )
              )
            ).get
          )
        ).pure[IO]

      override def spectroscopy(input: SpectroscopyInput, useCache: Boolean): IO[ClientCalculationResult] = {
        val signal = Wavelength.fromIntNanometers(666).get
        val igrins2Signal = Wavelength.fromIntNanometers(2200).get
        val wavelength = input.mode match
          case lucuma.itc.client.InstrumentMode.Flamingos2Spectroscopy(disperser = d)        => d.wavelength
          case lucuma.itc.client.InstrumentMode.GmosNorthSpectroscopy(centralWavelength = w) => w
          case lucuma.itc.client.InstrumentMode.GmosSouthSpectroscopy(centralWavelength = w) => w
          case lucuma.itc.client.InstrumentMode.Igrins2Spectroscopy(_, _)                     => igrins2Signal
          case g: lucuma.itc.client.InstrumentMode.GnirsSpectroscopy                          => g.centralWavelength
          // If we need a wavelength for GHOST tests, we'll need to figure out one.
          case _                                                                              => signal
        IO.whenA(wavelength === signal) {
          IO.raiseError(new RuntimeException("Artifical exception for test cases."))
        } *> {
          val result =
            input.mode.exposureTimeMode match
              case ExposureTimeMode.SignalToNoiseMode(_, _)   =>
                withFakeReadMode(input.mode, fakeItcSpectroscopyResultFor(input).getOrElse(fakeItcSpectroscopyResult))
              case ExposureTimeMode.TimeAndCountMode(t, c, _) =>
                withFakeReadMode(input.mode, IntegrationTime(t, PosInt.unsafeFrom(c.value), requestedCoadds(input.mode)))

          ClientCalculationResult(
            FakeItcVersions,
            AsterismIntegrationTimeOutcomes(
              NonEmptyChain.fromSeq(
                List.fill(input.asterism.length)(
                  TargetIntegrationTimeOutcome(
                    TargetIntegrationTime(Zipper.one(result), FakeBandOrLine, fakeSignalToNoiseAt(wavelength).some, FakeItcCcds).asRight
                  )
                )
              ).get
            )
          ).pure[IO]
        }
      }

      override def spectroscopyIntegrationTimeAndGraphs(
        input:    lucuma.itc.client.SpectroscopyIntegrationTimeAndGraphsInput,
        useCache: Boolean = true
      ): IO[lucuma.itc.client.SpectroscopyIntegrationTimeAndGraphsResult] =
        IO.raiseError(new java.lang.RuntimeException("spectroscopyIntegrationTimeAndGraph: not implemented"))

      override def versions: IO[ItcVersions] =
        FakeItcVersions.pure[IO]
    }

  protected val httpClientResource: Resource[IO, Client[IO]] =
    for
      tctx <- TLSContext.Builder.forAsync[IO].insecureResource
      http <- EmberClientBuilder.default[IO].withTLSContext(tctx).withTimeout(5.seconds).build
    yield http

  // Override in tests that need an non-default http client.
  // This isn't an ideal way to do it but it should be ok and it prevents a lot of rejiggering.
  protected def httpRequestHandler: Request[IO] => Resource[IO, Response[IO]] = req =>
    httpClientResource.flatMap(_.run(req))

  // tests that require successfully sending invitations can assign this to httpRequestHandler
  protected val invitationEmailRequestHandler: Request[IO] => Resource[IO, Response[IO]] =
    _ => {
      val sio = UUIDGen[IO].randomUUID.map(uuid =>
        Json.obj(
          "id"      -> s"<$uuid>".asJson,
          "message" -> "Queued".asJson
        ).toString
      )
      Resource.eval(IO.pure(Response(body = Stream.eval(sio).through(utf8.encode))))
    }

  protected def httpClient: Client[IO] = Client.apply(httpRequestHandler)

  protected def databaseConfig: Config.Database =
    Config.Database(
      connection = DatabaseConnection(
        host     = Host.fromString(container.containerIpAddress).get,
        port     = Port.fromInt(container.mappedPort(POSTGRESQL_PORT)).get,
        database = PostgreSQLContainer.defaultDatabaseName,
        user     = PostgreSQLContainer.defaultUsername,
        password = Secret(PostgreSQLContainer.defaultPassword),
        ssl      = DatabaseSsl.Prefer
      ),
      maxConnections = 10,
      maxCalibrationConnections = 10,
      maxObscalcConnections = 10,
      maxPdfSummaryConnections = 4
    )

  // overriden in OdbSuiteWithS3 for tests that need it.
  protected def awsConfig: Config.Aws =
    Config.Aws(
      accessKey       = "accessKey".refined,
      secretKey       = "secretkey".refined,
      basePath        = "basePath".refined,
      bucketName      = fs2.aws.s3.models.Models.BucketName("bucketName".refined),
      fileUploadMaxMb = 5
    )

  protected def emailConfig: Config.Email =
    Config.Email(
      apiKey            = "apiKey".refined,
      domain            = "gpp.com".refined,
      webhookSigningKey = "webhookKey".refined,
      invitationFrom    = EmailAddress.unsafeFrom("explore@gpp.com"),
      exploreUrl        = uri"https://explore.gemini.edu/",
      proposalEmails    = Config.ProposalEmails.uniform(EmailAddress.unsafeFrom("proposals@gpp.com"))
    )

  /** Override to control what telluric resolution finds. Never the real client. */
  protected def telluricClient: IO[TelluricTargetsClient[IO]] =
    TelluricMocks.client

  /** Override to control what the archive duplication search sees. */
  protected def goaClient: IO[GoaClient[IO]] =
    GoaClientMock.empty[IO].pure[IO]

  // These are overriden in OdbSuiteWithS3 for tests that need it.
  protected def s3ClientOpsResource: Resource[IO, S3AsyncClientOp[IO]] =
    S3FileService.s3AsyncClientOpsResource[IO](awsConfig)

  protected def s3PresignerResource: Resource[IO, S3Presigner] =
    S3FileService.s3PresignerResource[IO](awsConfig)

  protected def goaUsers: Set[User.Id] =
    Set.empty

  private val gaiaAdapters: NonEmptyChain[CatalogAdapter.Gaia] =
    NonEmptyChain.one(CatalogAdapter.Gaia3LiteEsa)

  private def gaiaClient: GaiaClient[IO] =
    given Tracer[IO] = Tracer.noop
    GaiaClient.build[IO](httpClient, adapters = gaiaAdapters)

  private val horizonsClient: HorizonsClient[IO] =
    HorizonsClient.forTesting(horizonsFixture)

  private def httpApp(using Tracer[IO], TracerProvider[IO], MeterProvider[IO], ContextManager[IO]): Resource[IO, WebSocketBuilder2[IO] => HttpApp[IO]] =
    given Meter[IO] = Meter.noop
    FMain.routesResource[IO](
      databaseConfig,
      awsConfig,
      emailConfig,
      itcClient.pure[Resource[IO, *]],
      gaiaClient.pure[Resource[IO, *]],
      Resource.pure(TelluricTargetsClient.noop[IO]),
      CommitHash.Zero,
      goaUsers,
      ssoClient.pure[Resource[IO, *]],
      uri"https://sso.unused",
      uri"https://itc.unused",
      Environment.Production,
      List("unused"),
      s3ClientOpsResource,
      s3PresignerResource,
      httpClient.pure[Resource[IO, *]],
      horizonsClient.pure[Resource[IO, *]],
      Resource.eval(goaClient),
      validateMapping = false // validated once, in OdbMappingValidationSuite
    )

  /** Resource yielding an instantiated OdbMapping, which we can use for some whitebox testing. */
  def mapping(using Tracer[IO], TracerProvider[IO], MeterProvider[IO]): Resource[IO, Mapping[IO]] =
    for {
      db  <- FMain.databasePoolResource[IO](databaseConfig)
      mon  = SkunkMonitor.noopMonitor[IO]
      top <- OdbMapping.Topics(db)
      itc  = itcClient
      enm <- db.evalMap(Enums.load)
      ptc <- db.evalMap(TimeEstimateCalculatorImplementation.fromSession(_, enm))
      goa <- Resource.eval(goaClient)
      schema <- Resource.eval(OdbMapping.loadSchema[IO])
      map  = OdbMapping(db, mon, top, gaiaClient, itc, CommitHash.Zero, goaUsers, ptc, httpClient, horizonsClient, goa, emailConfig, schema, shouldValidate = false)
    } yield map

  /**
   * Runs `document` as `user` against a dedicated mapping whose monitor records every SQL
   * statement issued, compiling and then resolving cone filters exactly as `GraphQLRoutes`
   * does.
   * Yields the response JSON and the statements that produced it, so a test can assert not just
   * the result but how many queries it took.
   */
  def queryWithSqlStats(user: User, document: String, variables: Option[JsonObject] = None): IO[(Json, List[SqlStats])] =
    import Tracer.Implicits.noop
    given TracerProvider[IO] = TracerProvider.noop
    given MeterProvider[IO]  = MeterProvider.noop
    given User               = user

    // The mapping reads the user of the request from the env, as the routes supply it.
    val env = UserContext.env(user)

    val res =
      for {
        db     <- FMain.databasePoolResource[IO](databaseConfig)
        mon    <- Resource.eval(SkunkMonitor.statsMonitor[IO])
        top    <- OdbMapping.Topics(db)
        enm    <- db.evalMap(Enums.load)
        ptc    <- db.evalMap(TimeEstimateCalculatorImplementation.fromSession(_, enm))
        goa    <- Resource.eval(goaClient)
        schema <- Resource.eval(OdbMapping.loadSchema[IO])
        map     = OdbMapping(db, mon, top, gaiaClient, itcClient, CommitHash.Zero, goaUsers, ptc, httpClient, horizonsClient, goa, emailConfig, schema, shouldValidate = false)
      } yield (map, mon)

    def orRaise[A](r: Result[A]): IO[A] =
      r match
        case Success(a)              => IO.pure(a)
        case Warning(_, a)           => IO.pure(a)
        case f: Failure              => IO.raiseError(new RuntimeException(f.problems.toList.mkString("; ")))
        case e: Result.InternalError => IO.raiseError(e.error)

    res.use: (map, mon) =>
      for {
        op   <- orRaise(map.compiler.compile(document, none, variables.map(_.toJson), reportUnused = false, env = env))
        qry  <- ConeFilter.resolve(op.query)(map.configurationRequestConeCandidates(_), map.observationConeCandidates(_)).flatMap(orRaise)
        _    <- mon.take
        json <- map.interpreter.run(qry, op.rootTpe, env).evalMap(map.mkResponse).compile.lastOrError
        sts  <- mon.take
      } yield (json, sts)

  /** Telemetry of the test server. `TraceSuite` overrides it to record spans. */
  protected def telemetry: Resource[IO, OtelServices[IO]] =
    Resource.eval(OtelSetup.noop[IO]("test"))

  protected def server: Resource[IO, Server] =
    for {
      given OtelServices[IO] <- telemetry
      a                      <- httpApp
      s                      <- BlazeServerBuilder[IO]
                                  .withHttpWebSocketApp(a)
                                  .bindAny()
                                  .resource
    } yield s

  protected def session: Resource[IO, Session[IO]] =
    Resource.unit.flatMap: _ => // Newer versions of munit-cats-effect just don't run the tests without this line.
      FMain.singleSession(databaseConfig)

  private def transactionalClient(user: User)(svr: Server): Resource[IO, FetchClient[IO, Nothing]] =
      val uri  = svr.baseUri / "odb"
      for {
        auth <- Resource.eval(authorizationHeader(user))
        xbe  <- JdkHttpClient.simple[IO].map(Http4sHttpBackend[IO](_))
        xc   <-
          Resource.eval(Http4sHttpClient.of[IO, Nothing](uri, headers = Headers(auth))(using Async[IO], xbe, Logger[IO]))
      } yield xc

  private def streamingClient(user: User)(svr: Server): Resource[IO, WebSocketClient[IO, Nothing]] =
      for {
        ps  <- Resource.eval(authorizationObject(user))
        sbe <- JdkWSClient.simple[IO].map(Http4sWebSocketBackend[IO](_))
        uri  = (svr.baseUri / "ws").copy(scheme = Some(Http4sUri.Scheme.unsafeFromString("ws")))
        sc  <- Resource.eval(Http4sWebSocketClient.of[IO, Nothing](uri)(using Async[IO], Logger[IO], sbe))
        _   <- Resource.make(sc.connect(ps.pure[IO]))(_ => sc.disconnect())
      } yield sc

  private def unauthenticatedClient(svr: Server): Resource[IO, FetchClient[IO, Nothing]] =
    val uri = svr.baseUri / "odb"
    for {
      xbe <- JdkHttpClient.simple[IO].map(Http4sHttpBackend[IO](_))
      xc  <- Resource.eval(Http4sHttpClient.of[IO, Nothing](uri)(using Async[IO], xbe, Logger[IO]))
    } yield xc

  // Tests supply the query as a plain runtime `String`, so it skips the `gql` interpolator's
  // compile-time checks — there is nothing to check here, no subqueries are spliced.
  case class Operation(query: String) extends GraphQLOperation.Typed[Nothing, JsonObject, Json]:
    override val document = GraphQLDocument.unsafeFromString(query)

  private lazy val serverFixture: AnyFixture[Server] =
    ResourceSuiteLocalFixture("server", server)

  protected lazy val sessionFixture: AnyFixture[Session[IO]] =
    ResourceSuiteLocalFixture("session", session)

  override def munitFixtures = List(serverFixture, sessionFixture)

  sealed trait ClientOption extends Product with Serializable {

    def prefix: String =
      this match {
        case ClientOption.Http => "http     "
        case ClientOption.Ws   => "websocket"
      }

    def connection(user: User): Server => Resource[IO, FetchClient[IO, Nothing]] =
      this match {
        case ClientOption.Http => s => transactionalClient(user)(s)
        case ClientOption.Ws   => streamingClient(user)
      }

  }

  object ClientOption {
    case object Http extends ClientOption
    case object Ws   extends ClientOption

    val All: List[ClientOption] = List(Http, Ws)

    val Default: ClientOption = Http
  }

  override def beforeAll(): Unit = {
    super.beforeAll()

    dbInitialization.foreach { init =>
      given TracerProvider[IO] = TracerProvider.noop
      given MeterProvider[IO]  = MeterProvider.noop
      FMain
        .databasePoolResource[IO](databaseConfig)
        .flatten
        .use(init)
        .unsafeRunSync()
    }

    startS3
  }

  override def afterAll(): Unit = {
    super.afterAll()
    stopS3
  }

  /**
   * Perform any database initialization required by the test suite.
   *
   * @return database initialization function wrapped in an Option; None if
   *         there is no required initialization
   */
  def dbInitialization: Option[Session[IO] => IO[Unit]] =
    None

  // Override in tests that need S3.
  // For some reason, overriding beforeAll and afterAll in OdbSuiteWithS3 didn't work.
  protected def startS3: Unit = ()
  protected def stopS3: Unit = ()

  def expect(
    user:      User,
    query:     String,
    expected:  Either[List[String], Json],
    variables: Option[JsonObject] = None,
    client:    ClientOption = ClientOption.Default
  )(using Location): IO[Unit] = {
    val op = this.query(user, query, variables, client)
    expected.fold(errors => {
      op
      .intercept[ResponseException[Any]]
        .map { e => e.errors.toList.map(_.message) }
        .assertEquals(errors)
    }, success => {
      op.map(_.spaces2)
//        .flatTap(s => IO.println(s))
        .assertEquals(success.spaces2) // by comparing strings we get more useful errors
    })
  }

  /** Expect success. */
  def expectSuccess(
    user:      User,
    query:     String,
    expected:  Json,
    variables: Option[JsonObject] = None,
    client:    ClientOption = ClientOption.Default
  )(using Location): IO[Unit] =
    this.query(user, query, variables, client)
      .map(_.spaces2)
      .assertEquals(expected.spaces2) // by comparing strings we get more useful errors

  /** Expect a single OdbError */
  def expectOdbError(
    user:      User,
    query:     String,
    expected:  PartialFunction[OdbError, Unit],
    variables: Option[JsonObject] = None,
    client:    ClientOption = ClientOption.Default
  )(using Location): IO[Unit] =
    this.query(user, query, variables, client)
      .intercept[ResponseException[Any]]
      .map: er =>
        er.errors
          .toList
          .map(OdbError.fromGraphQLError(_)) // List[Option[OdbError]]
          .foreach:
            case None    => fail("Received a non-odb error.")
            case Some(e) =>
              expected.lift(e) match
                case None => fail(s"Unexpected ODB error: $e")
                case Some(_) => () // ok

  def expectOdbErrors(
    user:      User,
    query:     String,
    expected:  Set[OdbError],
    variables: Option[JsonObject] = None,
    client:    ClientOption = ClientOption.Default
  )(using Location): IO[Unit] =
    this.query(user, query, variables, client)
      .intercept[ResponseException[Any]]
      .map: e =>
        assertEquals(e.errors.toList.flatMap(OdbError.fromGraphQLError(_).toList).toSet, expected)

  def expectSuccessOrOdbError(
    user:      User,
    query:     String,
    expected:  Either[PartialFunction[OdbError, Unit], Json],
    variables: Option[JsonObject] = None,
    client:    ClientOption = ClientOption.Default
  )(using Location): IO[Unit] =
    expected.fold(
      expectOdbError(user, query, _, variables, client),
      expectSuccess(user, query, _, variables, client)
    )

  def expectIor(
    user:      User,
    query:     String,
    expected:  Ior[List[String], Json],
    variables: Option[JsonObject] = None,
    client:    ClientOption = ClientOption.Default
  )(using Location): IO[Unit] =
    queryIor(user, query, variables, client).map: ior =>
      assertEquals(ior.leftMap(_.toList.map(_.message)), expected)

  def query(
    user:      User,
    query:     String,
    variables: Option[JsonObject] = None,
    client:    ClientOption = ClientOption.Default
  ): IO[Json] =
    Resource.eval(IO(serverFixture()))
      .flatMap(client.connection(user))
      .use { conn =>
//        println(s"[$query]")
        val req = conn.request(Operation(query))
        val op  = variables.fold(req.apply)(req.withInput).raiseGraphQLErrors
        op.onError:
          case ResponseException(es, _) =>
            es.traverse_ : e =>
              OdbError.fromGraphQLError(e) match
                case Some(_) => IO.unit
                case None => IO.println(s"🐙 Not an OdbError: $e")
          case _ => IO.unit
      }

  def queryIor(
    user:      User,
    query:     String,
    variables: Option[JsonObject] = None,
    client:    ClientOption = ClientOption.Default
  ): IO[Ior[GraphQLErrors, Json]] =
    Resource.eval(IO(serverFixture()))
      .flatMap(client.connection(user))
      .use { conn =>
        val req = conn.request(Operation(query))
        val op  = variables.fold(req.apply)(req.withInput)
        op.map(_.result)
      }

  def unauthenticatedQuery(
    query:     String,
    variables: Option[JsonObject] = None
  ): IO[Json] =
    Resource.eval(IO(serverFixture()))
      .flatMap(unauthenticatedClient)
      .use: conn =>
        val req = conn.request(Operation(query))
        val op  = variables.fold(req.apply)(req.withInput).raiseGraphQLErrors
        op.onError:
          case ResponseException(es, _) =>
            es.traverse_ : e =>
              OdbError.fromGraphQLError(e) match
                case Some(_) => IO.unit
                case None    => IO.println(s"Not an OdbError: $e")
          case _             => IO.unit

  def subscription(user: User, query: String, mutations: Either[List[(String, Option[JsonObject])], IO[Any]], variables: Option[JsonObject] = None): IO[List[Json]] =
    Supervisor[IO].use { sup =>
      Resource.eval(IO(serverFixture()))
        .flatMap(streamingClient(user))
        .use { conn =>
          val req = conn.subscribe(Operation(query))
          variables.fold(req.apply)(req.withInput)
            .logGraphQLErrors(_ => "****** Error in GraphQL Subscription")
            .allocated
            .flatMap { case (sub, cleanup) =>
              for {
                _   <- log.info("*** ----- about to start stream fiber")
                fib <- sup.supervise(sub.compile.toList)
                _   <- log.info("*** ----- pausing a bit")
                _   <- IO.sleep(1.second)
                _   <- log.info("*** ----- running mutations")
                _   <- mutations.fold(_.traverse_ { case (query, vars) =>
                  val req = conn.request(Operation(query))
                  vars.fold(req.apply)(req.withInput)
                }, identity)
                _   <- log.info("*** ----- pausing a bit")
                _   <- IO.sleep(1.second)
                _   <- log.info("*** ----- stopping subscription")
                _   <- cleanup
                _   <- log.info("*** ----- joining fiber")
                obt <- fib.joinWithNever
              } yield obt
            }
        }
    }

  def subscriptionExpect(user: User, query: String, mutations: Either[List[(String, Option[JsonObject])], IO[Any]], expected: List[Json], variables: Option[JsonObject] = None)(using Location) =
    subscription(user, query, mutations, variables).map { obt =>
      assertEquals(obt.map(_.spaces2), expected.map(_.spaces2))  // by comparing strings we get more useful errors
    }

  // Like `subscriptionExpect`, but ignores the order in which events are
  // received.  Use when a single mutation produces events for multiple
  // entities (e.g., editing a target shared by several observations), where
  // the relative notification order is unspecified (it depends on the order
  // in which row-level triggers happen to fire).
  def subscriptionExpectUnordered(user: User, query: String, mutations: Either[List[(String, Option[JsonObject])], IO[Any]], expected: List[Json], variables: Option[JsonObject] = None)(using Location) =
    subscription(user, query, mutations, variables).map { obt =>
      assertEquals(obt.map(_.spaces2).sorted, expected.map(_.spaces2).sorted)  // by comparing strings we get more useful errors
    }

  def subscriptionExpectF(user: User, query: String, mutations: Either[List[(String, Option[JsonObject])], IO[Any]], expectedF: IO[List[Json]], variables: Option[JsonObject] = None)(using Location) =
    subscription(user, query, mutations, variables).flatMap { obt =>
      expectedF.map { expected =>
        assertEquals(obt.map(_.spaces2), expected.map(_.spaces2))  // by comparing strings we get more useful errors
      }
    }

  def subscriptionExpectFT(user: User, query: String, mutations: Either[List[(String, Option[JsonObject])], IO[Any]], expectedF: IO[List[Json]], variables: Option[JsonObject] = None, transform: List[Json] => List[Json])(using Location) =
    subscription(user, query, mutations, variables).flatMap { obt =>
      expectedF.map { expected =>
        assertEquals(transform(obt).map(_.spaces2), transform(expected).map(_.spaces2))  // by comparing strings we get more useful errors
      }
    }

  def servicesFor(u: User): Resource[IO, Session[IO] => Services[IO]] =
    import Tracer.Implicits.noop
    given TracerProvider[IO] = TracerProvider.noop
    given MeterProvider[IO]  = MeterProvider.noop

    for
      db   <- FMain.databasePoolResource[IO](databaseConfig)
      enm  <- db.evalMap(Enums.load)
      ptc  <- db.evalMap(TimeEstimateCalculatorImplementation.fromSession(_, enm))
      tc   <- Resource.eval(telluricClient)
      goa  <- Resource.eval(goaClient)
    yield Services.forUser(u, None, emailConfig, CommitHash.Zero, ptc, httpClient, itcClient, gaiaClient, S3FileService.noop[IO], horizonsClient, tc, goa)

  def withSession[A](f: Session[IO] => IO[A]): IO[A] =
    Resource.eval(IO(sessionFixture())).use(f)

  // Use this when your operations may leave the session in a bad state, e.g. when a trigger fails
  def withFreshSession[A](f: Session[IO] => IO[A]): IO[A] =
    IO.defer(session.use(f))

  def withServices[A](u: User)(f: Services[IO] => IO[A]): IO[A] =
    (for {
      s <- Resource.eval(IO(sessionFixture()))
      p <- servicesFor(u)
    } yield p(s)).use(f)

  extension [A](r: Result[A]) def get: IO[A] =
    r match
      case Success(value) => value.pure
      case Warning(problems, value) => value.pure
      case Failure(problems) => IO.raiseError(new RuntimeException(problems.foldMap(_.toString))) // meh
      case grackle.Result.InternalError(error) => IO.raiseError(error)

  // RCN: We had a lot of calls in the calibrations tests that now require ServiceAcces, so
  // instead of changing all the callsites I added this overload.
  def withServices[A](u: ServiceUser)(f: ServiceAccess ?=> Services[IO] => IO[A]): IO[A] =
    (for {
      s <- Resource.eval(IO(sessionFixture()))
      p <- servicesFor(u)
    } yield p(s)).use: s =>
      given Services[IO] = s
      requireServiceAccess:
        f(s).map(Result.success)
      .flatMap(_.get)

  // Provides a `Services` instance for testing that includes enough of a GraphQL mapping
  // to perform the observation workflow calculation (which uses the configuration service
  // which in turn does a GraphQL call).
  def withServicesForObscalc[A](u: ServiceUser)(f: ServiceAccess ?=> Services[IO] => IO[A]): IO[A] =
    import Tracer.Implicits.noop
    given TracerProvider[IO] = TracerProvider.noop
    given MeterProvider[IO]  = MeterProvider.noop

    val res =
      for
        db   <- FMain.databasePoolResource[IO](databaseConfig)
        enm  <- db.evalMap(Enums.load)
        ptc  <- db.evalMap(TimeEstimateCalculatorImplementation.fromSession(_, enm))
        schema <- Resource.eval(OdbMapping.loadSchema[IO])
      yield (db, ptc, schema)

    res.use: (db, ptc, schema) =>
      val mapping = (s: Session[IO]) => OdbMapping.forObscalc(
        Resource.pure(s),
        SkunkMonitor.noopMonitor[IO],
        goaUsers,
        gaiaClient,
        itcClient,
        CommitHash.Zero,
        ptc,
        httpClient,
        horizonsClient,
        GoaClient.noop[IO],
        emailConfig,
        schema
      )
      db.use: s =>
        given services: Services[IO] = Services.forUser(u, mapping.some, emailConfig, CommitHash.Zero, ptc, httpClient, itcClient, gaiaClient, S3FileService.noop[IO], horizonsClient, TelluricTargetsClient.noop[IO], GoaClient.noop[IO])(s)
        requireServiceAccess:
          f(services).map(Result.success)
        .flatMap(_.get)

  // Like `withServicesForObscalc`, but hands the caller a Resource that builds a
  // Services on a fresh pooled session per use.
  def withServicesResourceForObscalc[A](u: ServiceUser)(f: Resource[IO, Services[IO]] => IO[A]): IO[A] =
    import Tracer.Implicits.noop
    given TracerProvider[IO] = TracerProvider.noop
    given MeterProvider[IO]  = MeterProvider.noop

    val res =
      for
        db     <- FMain.databasePoolResource[IO](databaseConfig)
        enm    <- db.evalMap(Enums.load)
        ptc    <- db.evalMap(TimeEstimateCalculatorImplementation.fromSession(_, enm))
        schema <- Resource.eval(OdbMapping.loadSchema[IO])
      yield (db, ptc, schema)

    res.use: (db, ptc, schema) =>
      val mapping = (s: Session[IO]) => OdbMapping.forObscalc(
        Resource.pure(s),
        SkunkMonitor.noopMonitor[IO],
        goaUsers,
        gaiaClient,
        itcClient,
        CommitHash.Zero,
        ptc,
        httpClient,
        horizonsClient,
        GoaClient.noop[IO],
        emailConfig,
        schema
      )
      f(db.map(s => Services.forUser(u, mapping.some, emailConfig, CommitHash.Zero, ptc, httpClient, itcClient, gaiaClient, S3FileService.noop[IO], horizonsClient, TelluricTargetsClient.noop[IO], GoaClient.noop[IO])(s)))

}
