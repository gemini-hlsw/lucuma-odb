// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.common.middleware

import cats.effect.IO
import cats.syntax.all.*
import lucuma.common.config.Environment
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.implicits.*
import org.typelevel.ci.*

final class HstsMiddlewareSuite extends CatsEffectSuite:

  private val Expected = "max-age=86400; includeSubDomains"

  private def hsts(environment: Environment, uri: Uri): IO[Option[String]] =
    val app = HstsMiddleware.hsts[IO](environment).apply:
      HttpRoutes.of[IO] {
        case req if req.pathInfo === path"/ok" => IO.pure(Response[IO](Status.Ok))
      }.orNotFound
    app.run(Request[IO](uri = uri)).map(_.headers.get(ci"Strict-Transport-Security").map(_.head.value))

  List(Environment.Dev, Environment.Staging, Environment.Production).foreach: env =>
    test(s"$env responses carry the header"):
      hsts(env, uri"/ok").assertEquals(Expected.some)

    test(s"$env not found responses carry the header"):
      hsts(env, uri"/missing").assertEquals(Expected.some)

  test("Local responses do not carry the header"):
    hsts(Environment.Local, uri"/ok").assertEquals(none) *>
      hsts(Environment.Local, uri"/missing").assertEquals(none)
