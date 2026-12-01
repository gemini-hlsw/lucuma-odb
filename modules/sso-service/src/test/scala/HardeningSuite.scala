// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.sso.service

import cats.effect.IO
import cats.syntax.all.*
import lucuma.common.config.Environment
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.implicits.*
import org.typelevel.ci.*

class HardeningSuite extends CatsEffectSuite:

  private val Deployed = List(Environment.Dev, Environment.Staging, Environment.Production)

  private def hardened(environment: Environment, proto: Option[String]): IO[Response[IO]] =
    val req = Request[IO](uri = uri"/missing").putHeaders(Header.Raw(ci"Host", "sso.example.org"))
    ServerMiddleware.hardening[IO](environment)
      .apply(HttpRoutes.empty[IO].orNotFound)
      .run(proto.fold(req)(p => req.putHeaders(Header.Raw(ci"X-Forwarded-Proto", p))))

  private def header(res: Response[IO], name: CIString): Option[String] =
    res.headers.get(name).map(_.head.value)

  test("every response carries Strict-Transport-Security outside Local"):
    Deployed.traverse_ : env =>
      hardened(env, "https".some).map(header(_, ci"Strict-Transport-Security")).assertEquals("max-age=86400; includeSubDomains".some)

  test("Local responses carry no Strict-Transport-Security"):
    hardened(Environment.Local, none).map(header(_, ci"Strict-Transport-Security")).assertEquals(none)

  test("plain HTTP is redirected to HTTPS outside Local"):
    Deployed.traverse_ : env =>
      hardened(env, "http".some).map: res =>
        assertEquals(res.status, Status.MovedPermanently)
        assertEquals(header(res, ci"Location"), "https://sso.example.org/missing".some)

  test("Local serves plain HTTP"):
    hardened(Environment.Local, "http".some).map(_.status).assertEquals(Status.NotFound)
