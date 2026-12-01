// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.itc.tests

import cats.effect.IO
import fs2.io.file.Files
import fs2.io.file.Path
import lucuma.common.config.Environment
import lucuma.core.model.Attachment
import lucuma.graphql.routes.GraphQLService
import lucuma.graphql.routes.Routes
import lucuma.itc.cache.RedisEffectfulCache
import lucuma.itc.input.customSed.CustomSed
import lucuma.itc.input.customSed.CustomSedDatResolver
import lucuma.itc.service.Itc
import lucuma.itc.service.ItcMapping
import lucuma.itc.service.config.Config
import org.http4s.HttpApp
import org.http4s.HttpRoutes
import org.http4s.Uri
import org.http4s.server.websocket.WebSocketBuilder2
import org.typelevel.log4cats.Logger
import org.typelevel.otel4s.metrics.Meter
import org.typelevel.otel4s.trace.Tracer

import java.nio.file.Paths as JPaths

def app(
  itc: Itc[IO]
)(using Logger[IO], Tracer[IO]): IO[WebSocketBuilder2[IO] => HttpApp[IO]] =
  routesForWsb(itc).map { f => (wsb: WebSocketBuilder2[IO]) =>
    f(wsb).orNotFound
  }

given CustomSed.Resolver[IO] = new CustomSedDatResolver[IO] {
  val DummyId   = Attachment.Id.fromLong(1).get
  val InvalidId = Attachment.Id.fromLong(2).get

  override protected def datLines(id: Attachment.Id): IO[fs2.Stream[IO, String]] =
    IO:
      id match
        case DummyId   =>
          val fs2Path = Path.fromNioPath(JPaths.get(getClass.getResource("/sed.dat").toURI))
          Files[IO].readUtf8Lines(fs2Path)
        case InvalidId =>
          fs2.Stream.emit("someText someOtherText")
        case _         =>
          fs2.Stream.empty
}

def routesForWsb(
  itc: Itc[IO]
)(using Logger[IO], Tracer[IO]): IO[WebSocketBuilder2[IO] => HttpRoutes[IO]] =
  given Meter[IO] = Meter.noop
  val testConfig  = Config(
    environment = Environment.Local,
    port = 6060,
    redisUrl = None,
    odbBaseUrl = Uri.unsafeFromString("http://localhost"),
    odbServiceToken = "",
    otel = None,
    inHeroku = false,
    cacheTtlDays = 7,
    maxConcurrentCalculations = 4
  )

  for
    cache  <- RedisEffectfulCache[IO](new NoOpRedis[IO, Array[Byte], Array[Byte]]())
    itcMap <- ItcMapping[IO](cache, itc, testConfig)
    svc    <- GraphQLService.unvalidated(itcMap)
  yield (wsb: WebSocketBuilder2[IO]) => Routes.forOpenService(svc, wsb)

def routes(itc: Itc[IO])(using Logger[IO], Tracer[IO]): IO[HttpRoutes[IO]] =
  for
    wsb <- WebSocketBuilder2[IO]
    rts <- routesForWsb(itc)
  yield rts(wsb)
