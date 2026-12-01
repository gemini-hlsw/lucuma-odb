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

  private val redirect = HttpsMiddleware.redirect[IO](Environment.Production)
  private val require  = HttpsMiddleware.require[IO](Environment.Production)

  private def run(middleware: Endo[HttpApp[IO]], proto: Option[String]): IO[Response[IO]] =
    val app = middleware(HttpRoutes.of[IO] { case _ => IO.pure(Response[IO](Status.Ok)) }.orNotFound)
    val req = Request[IO](uri = uri"/api/v1/thing?a=b").putHeaders(Header.Raw(ci"Host", "sso.example.org"))
    app.run(proto.fold(req)(p => req.putHeaders(Header.Raw(ci"X-Forwarded-Proto", p))))

  test("redirect sends plain HTTP to the same URL over HTTPS"):
    run(redirect, "http".some).map: res =>
      assertEquals(res.status, Status.MovedPermanently)
      assertEquals(res.headers.get(ci"Location").map(_.head.value), "https://sso.example.org/api/v1/thing?a=b".some)

  test("require rejects plain HTTP in any letter case"):
    List("http", "HTTP").traverse_ : proto =>
      run(require, proto.some).map(_.status).assertEquals(Status.Forbidden)

  test("HTTPS and requests with no forwarded scheme pass"):
    (List(redirect, require), List("https".some, none)).tupled.traverse_ : (middleware, proto) =>
      run(middleware, proto).map(_.status).assertEquals(Status.Ok)

  test("Local serves plain HTTP"):
    List(HttpsMiddleware.redirect[IO](Environment.Local), HttpsMiddleware.require[IO](Environment.Local)).traverse_ : middleware =>
      run(middleware, "http".some).map(_.status).assertEquals(Status.Ok)
