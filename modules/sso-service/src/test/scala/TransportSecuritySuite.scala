// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.sso.service

import cats.effect.IO
import lucuma.common.config.Environment
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.implicits.*
import org.typelevel.ci.*

class TransportSecuritySuite extends CatsEffectSuite:

  test("plain HTTP is redirected to HTTPS, with Strict-Transport-Security"):
    ServerMiddleware.transportSecurity[IO](Environment.Production)
      .apply(HttpRoutes.empty[IO].orNotFound)
      .run(Request[IO](uri = uri"/").putHeaders(Header.Raw(ci"Host", "sso.example.org"), Header.Raw(ci"X-Forwarded-Proto", "http")))
      .map: res =>
        assertEquals(res.status, Status.MovedPermanently)
        assert(res.headers.get(ci"Strict-Transport-Security").isDefined)
