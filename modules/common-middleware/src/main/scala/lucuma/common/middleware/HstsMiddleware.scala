// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.common.middleware

import cats.*
import lucuma.common.config.Environment
import org.http4s.HttpApp
import org.http4s.headers.`Strict-Transport-Security`
import org.http4s.server.middleware.HSTS

import scala.concurrent.duration.*

object HstsMiddleware:

  // Kept short while the header is new. Raise to one year once it has run in production.
  val MaxAge: FiniteDuration = 1.day

  val Header: `Strict-Transport-Security` =
    `Strict-Transport-Security`.unsafeFromDuration(MaxAge, includeSubDomains = true, preload = false)

  /**
   * Adds `Strict-Transport-Security` to every response, except in the `Local` environment, which
   * serves plain HTTP. Apply to the final app, after `orNotFound`.
   */
  def hsts[F[_]: Functor](environment: Environment): Endo[HttpApp[F]] =
    if environment.isLocal then identity
    else HSTS(_, Header)
