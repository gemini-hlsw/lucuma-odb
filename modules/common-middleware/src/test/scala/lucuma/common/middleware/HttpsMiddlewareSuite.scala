// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.common.middleware

import cats.Endo
import cats.effect.IO
import cats.syntax.all.*
import lucuma.common.config.Environment
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.implicits.*
import org.typelevel.ci.*

final class HttpsMiddlewareSuite extends CatsEffectSuite:

  private val Deployed = List(Environment.Dev, Environment.Staging, Environment.Production)

  private def run(middleware: Endo[HttpApp[IO]], proto: Option[String]): IO[Response[IO]] =
    val app = middleware(HttpRoutes.of[IO] { case _ => IO.pure(Response[IO](Status.Ok)) }.orNotFound)
    val req = Request[IO](uri = uri"/api/v1/thing?a=b").putHeaders(Header.Raw(ci"Host", "sso.example.org"))
    app.run(proto.fold(req)(p => req.putHeaders(Header.Raw(ci"X-Forwarded-Proto", p))))

  private def location(res: Response[IO]): Option[String] =
    res.headers.get(ci"Location").map(_.head.value)

  Deployed.foreach: env =>
    test(s"$env redirect sends plain HTTP to the same URL over HTTPS"):
      run(HttpsMiddleware.redirect[IO](env), "http".some).map: res =>
        assertEquals(res.status, Status.MovedPermanently)
        assertEquals(location(res), "https://sso.example.org/api/v1/thing?a=b".some)

    test(s"$env redirect passes HTTPS and requests with no forwarded scheme"):
      List("https".some, none).traverse_ : proto =>
        run(HttpsMiddleware.redirect[IO](env), proto).map(_.status).assertEquals(Status.Ok)

    test(s"$env require rejects plain HTTP"):
      run(HttpsMiddleware.require[IO](env), "http".some).map(_.status).assertEquals(Status.Forbidden) *>
        run(HttpsMiddleware.require[IO](env), "HTTP".some).map(_.status).assertEquals(Status.Forbidden)

    test(s"$env require passes HTTPS and requests with no forwarded scheme"):
      List("https".some, none).traverse_ : proto =>
        run(HttpsMiddleware.require[IO](env), proto).map(_.status).assertEquals(Status.Ok)

  test("Local serves plain HTTP"):
    run(HttpsMiddleware.redirect[IO](Environment.Local), "http".some).map(_.status).assertEquals(Status.Ok) *>
      run(HttpsMiddleware.require[IO](Environment.Local), "http".some).map(_.status).assertEquals(Status.Ok)
