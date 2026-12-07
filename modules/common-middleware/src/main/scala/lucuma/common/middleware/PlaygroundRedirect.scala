// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.common.middleware

import cats.Monad
import cats.syntax.all.*
import grackle.http4s.RoutesConfig
import org.http4s.HttpRoutes
import org.http4s.Method
import org.http4s.Request
import org.http4s.Response
import org.http4s.Status
import org.http4s.Uri
import org.http4s.headers.Location

object PlaygroundRedirect:

  /** The path that lucuma-graphql-routes served the playground at. */
  private val PlaygroundSegments: Vector[Uri.Path.Segment] = Vector(Uri.Path.Segment("playground.html"))

  /**
   * Redirects `GET playground.html` to the path where grackle-http4s serves GraphiQL. Mount these
   * routes at the same place as the `GraphQLRoutes`, and give the same `config`.
   */
  def apply[F[_]: Monad](config: RoutesConfig): HttpRoutes[F] =
    val graphiQLSegments = Uri.Path.unsafeFromString(config.graphiQLPath.getOrElse(config.graphQLPath)).segments
    HttpRoutes.of[F]:
      case req: Request[F] if req.method === Method.GET && req.pathInfo.segments === PlaygroundSegments =>
        val prefix = req.uri.path.segments.dropRight(PlaygroundSegments.length)
        val target = req.uri.withPath(Uri.Path(prefix ++ graphiQLSegments, absolute = true))
        Response[F](Status.PermanentRedirect).putHeaders(Location(target)).pure[F]
