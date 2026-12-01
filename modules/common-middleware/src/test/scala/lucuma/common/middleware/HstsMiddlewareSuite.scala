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

  private def hsts(environment: Environment): IO[Option[String]] =
    HstsMiddleware.hsts[IO](environment)
      .apply(HttpRoutes.empty[IO].orNotFound)
      .run(Request[IO](uri = uri"/"))
      .map(_.headers.get(ci"Strict-Transport-Security").map(_.head.value))

  test("responses carry the header outside Local"):
    hsts(Environment.Production).assertEquals("max-age=86400; includeSubDomains".some)

  test("Local responses do not carry the header"):
    hsts(Environment.Local).assertEquals(none)
