// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.common.middleware

import cats.*
import cats.data.Kleisli
import cats.syntax.all.*
import lucuma.common.config.Environment
import org.http4s.HttpApp
import org.http4s.Request
import org.http4s.Response
import org.http4s.Status
import org.http4s.server.middleware.HttpsRedirect
import org.typelevel.ci.*

/**
 * Handling of requests that reached the router over plain HTTP. The router reports the original
 * scheme in `X-Forwarded-Proto`. A request without that header did not come through the router
 * and passes. The `Local` environment serves plain HTTP and is never restricted.
 */
object HttpsMiddleware:

  private def isPlainHttp[F[_]](req: Request[F]): Boolean =
    req.headers.get(ci"X-Forwarded-Proto").exists(_.head.value.equalsIgnoreCase("http"))

  /** Redirects a plain HTTP request to the same URL over HTTPS. For hosts a browser navigates to. */
  def redirect[F[_]: Applicative](environment: Environment): Endo[HttpApp[F]] =
    if environment.isLocal then identity
    else HttpsRedirect(_)

  /**
   * Rejects a plain HTTP request with `403 Forbidden`. For API hosts, where a redirect would
   * hide that the client already sent its credentials in clear text.
   */
  def require[F[_]: Applicative](environment: Environment): Endo[HttpApp[F]] =
    if environment.isLocal then identity
    else app =>
      Kleisli: req =>
        if isPlainHttp(req) then Response[F](Status.Forbidden).withEntity("HTTPS required").pure[F]
        else app(req)
