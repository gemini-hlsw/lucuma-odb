// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb

import cats.effect.IO
import cats.syntax.all.*
import lucuma.common.config.Environment
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.headers.`Cache-Control`
import org.http4s.implicits.*
import org.typelevel.ci.*

import scala.concurrent.duration.*

class ServerMiddlewareSuite extends CatsEffectSuite:

  private val app: HttpApp[IO] =
    ServerMiddleware.noStore[IO].apply:
      HttpRoutes.of[IO] {
        case req if req.pathInfo === path"/plain"  =>
          IO.pure(Response[IO](Status.Ok))
        case req if req.pathInfo === path"/public" =>
          IO.pure(Response[IO](Status.Ok).putHeaders(`Cache-Control`(CacheDirective.public, CacheDirective.`max-age`(1.hour))))
      }.orNotFound

  private def cacheControl(uri: Uri): IO[Option[String]] =
    app.run(Request[IO](uri = uri)).map(_.headers.get(ci"Cache-Control").map(_.head.value))

  test("a response without Cache-Control gets no-store"):
    cacheControl(uri"/plain").assertEquals("no-store".some)

  test("the not found response gets no-store"):
    cacheControl(uri"/missing").assertEquals("no-store".some)

  test("a response that sets its own Cache-Control keeps it"):
    cacheControl(uri"/public").assertEquals("public, max-age=3600".some)

  private def hardened(environment: Environment, proto: Option[String]): IO[Response[IO]] =
    val req = Request[IO](uri = uri"/missing")
    ServerMiddleware.hardening[IO](environment)
      .apply(HttpRoutes.empty[IO].orNotFound)
      .run(proto.fold(req)(p => req.putHeaders(Header.Raw(ci"X-Forwarded-Proto", p))))

  private def header(res: Response[IO], name: CIString): Option[String] =
    res.headers.get(name).map(_.head.value)

  private val Deployed = List(Environment.Dev, Environment.Staging, Environment.Production)

  test("every response carries Strict-Transport-Security outside Local"):
    Deployed.traverse_ : env =>
      hardened(env, "https".some).map(header(_, ci"Strict-Transport-Security")).assertEquals("max-age=86400; includeSubDomains".some)

  test("Local responses carry no Strict-Transport-Security"):
    hardened(Environment.Local, none).map(header(_, ci"Strict-Transport-Security")).assertEquals(none)

  test("hardening keeps no-store"):
    hardened(Environment.Production, "https".some).map(header(_, ci"Cache-Control")).assertEquals("no-store".some)

  test("plain HTTP is rejected outside Local, with no-store"):
    Deployed.traverse_ : env =>
      hardened(env, "http".some).map: res =>
        assertEquals(res.status, Status.Forbidden)
        assertEquals(header(res, ci"Cache-Control"), "no-store".some)

  test("Local serves plain HTTP"):
    hardened(Environment.Local, "http".some).map(_.status).assertEquals(Status.NotFound)
