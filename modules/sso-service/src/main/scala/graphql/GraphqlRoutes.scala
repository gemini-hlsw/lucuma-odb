// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.sso.service
package graphql

import cats.effect.*
import cats.syntax.all.*
import grackle.http4s.Authenticator
import grackle.http4s.GraphQLRoutes as GrackleGraphQLRoutes
import grackle.http4s.RequestContext
import grackle.http4s.RoutesConfig
import grackle.skunk.SkunkMonitor
import lucuma.common.middleware.UserAttributes.given
import lucuma.common.middleware.UserContext
import lucuma.core.model.User
import lucuma.sso.client.SsoClient
import lucuma.sso.service.graphql.mapping.SsoMapping
import org.typelevel.log4cats.Logger
import org.typelevel.otel4s.Attributes
import org.typelevel.otel4s.metrics.Meter
import org.typelevel.otel4s.trace.Tracer
import skunk.Session

object GraphQLRoutes:

  /** The paths of SSO's GraphQL routes. The web socket stays at `ws`, where lucuma-graphql-routes served it. */
  val Config: RoutesConfig = RoutesConfig(wsPath = "ws".some)

  /** The GraphQL routes of SSO. One mapping serves every request. */
  def apply[F[_]: Async: Tracer: Meter: Logger](
    pool:        Resource[F, Session[F]],
    revocations: ApiKeyRevocationHub[F],
    client:      SsoClient[F, LocalSsoClient.Authenticated]
  ): Resource[F, GrackleGraphQLRoutes[F]] =
    for {
      schema  <- Resource.eval(SsoMapping.loadSchema[F])
      graphQL <- Resource.eval(GrackleGraphQLRoutes[F](SsoMapping(revocations, pool, SkunkMonitor.noopMonitor[F], schema), authenticator(client), Config))
    } yield graphQL

  /** The shared authenticator, with the env also recording whether an API key authenticated the request. */
  def authenticator[F[_]: Async](client: SsoClient[F, LocalSsoClient.Authenticated]): Authenticator[F] =
    UserContext.authenticator(
      client,
      _ => Async[F].unit,
      a => RequestContext(
        UserContext.env(a.user).add(SsoMapping.ApiKeyAuthKey -> a.viaApiKey),
        Attributes.from(a.user: User)
      )
    )
