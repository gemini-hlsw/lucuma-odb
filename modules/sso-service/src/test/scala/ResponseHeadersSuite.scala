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

class ResponseHeadersSuite extends CatsEffectSuite:

  private def hsts(environment: Environment): IO[Option[String]] =
    ServerMiddleware.responseHeaders[IO](environment)
      .apply(HttpRoutes.empty[IO].orNotFound)
      .run(Request[IO](uri = uri"/missing"))
      .map(_.headers.get(ci"Strict-Transport-Security").map(_.head.value))

  test("every response carries Strict-Transport-Security outside Local"):
    List(Environment.Dev, Environment.Staging, Environment.Production).traverse_ : env =>
      hsts(env).assertEquals("max-age=86400; includeSubDomains".some)

  test("Local responses carry no Strict-Transport-Security"):
    hsts(Environment.Local).assertEquals(none)
