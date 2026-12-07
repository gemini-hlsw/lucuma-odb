// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

import cats.Parallel
import cats.effect.*
import cats.effect.std.SecureRandom
import cats.implicits.*
import fs2.Stream
import grackle.Env
import grackle.Mapping
import grackle.Query
import grackle.QueryInterpreter
import grackle.Result
import grackle.Schema
import grackle.Type
import grackle.http4s.AuthCache
import grackle.http4s.AuthCacheConfig
import grackle.http4s.GraphQLRoutes as GrackleGraphQLRoutes
import grackle.http4s.RoutesConfig
import grackle.skunk.SkunkMonitor
import io.circe.Json
import lucuma.catalog.clients.GaiaClient
import lucuma.catalog.goa.GoaClient
import lucuma.common.middleware.PlaygroundRedirect
import lucuma.common.middleware.UserContext
import lucuma.core.model.User
import lucuma.horizons.HorizonsClient
import lucuma.itc.client.ItcClient
import lucuma.odb.Config
import lucuma.odb.graphql.mapping.ConeCandidatesMapping
import lucuma.odb.graphql.mapping.UserEnv
import lucuma.odb.logic.TimeEstimateCalculatorImplementation
import lucuma.odb.sequence.util.CommitHash
import lucuma.odb.service.Services
import lucuma.odb.service.UserService
import lucuma.sso.client.SsoClient
import org.http4s.HttpRoutes
import org.http4s.MediaType
import org.http4s.client.Client
import org.http4s.dsl.Http4sDsl
import org.http4s.headers.`Content-Type`
import org.http4s.server.websocket.WebSocketBuilder2
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.syntax.*
import org.typelevel.otel4s.Attribute
import org.typelevel.otel4s.metrics.Meter
import org.typelevel.otel4s.trace.Tracer
import skunk.Session
import skunk.SqlState
import skunk.exception.TooManyParametersException

import java.lang.management.ManagementFactory
import scala.concurrent.duration.*

object GraphQLRoutes {

  /**
   * Construct a source of `HttpRoutes`. One mapping serves every request; the user of a
   * request reaches the mapping through the `Env` that the authenticator supplies, and the
   * authenticator caches its results for `ttl`.
   */
  def apply[F[_]: {Async as F, Parallel, Tracer as T, Meter, Logger as L, LoggerFactory, SecureRandom}](
    gaiaClient:           GaiaClient[F],
    itcClient:            ItcClient[F],
    commitHash:           CommitHash,
    goaUsers:             Set[User.Id],
    ssoClient:            SsoClient[F, User],
    pool:                 Resource[F, Session[F]],
    monitor:              SkunkMonitor[F],
    ttl:                  FiniteDuration,
    userSvc:              UserService[F],
    ptc:                  TimeEstimateCalculatorImplementation.ForInstrumentMode,
    httpClient:           Client[F],
    horizonsClient:       HorizonsClient[F],
    goaClient:            GoaClient[F],
    emailConfig:          Config.Email,
    schema:               Schema,
    validateMapping:      Boolean
  ): Resource[F, WebSocketBuilder2[F] => HttpRoutes[F]] =
    OdbMapping.Topics(pool).flatMap { topics =>

      // Sometimes we get invalid cursors on startup; this works around the error by doing the thing again.
      extension [A](fa: F[A]) def retryOnInvalidCursorName: F[A] =
        fa.recoverWith {
          case SqlState.InvalidCursorName(_) =>
            warn"Invalid cursor; retrying (once)." >> fa
        }

      // Log a message with the user of the request.
      def label(u: User): String =
        s"${u.id}/${u.displayName}"

      def describe(env: Env): String =
        UserEnv.fromEnv(env).toOption.fold("<anonymous>")(label)

      def error(env: Env, message: String, t: Throwable): F[Unit] =
        L.error(t)(s"${describe(env)}: $message")

      def debug(env: Env, message: String): F[Unit] =
        L.debug(s"${describe(env)}: $message")

      // The kind of the operation and its root fields, for the log. For example `Mutation updatePrograms`.
      def describeOperation(query: Query, rootTpe: Type): String =
        val fields = Query.ungroup(query).flatMap(Query.rootName(_).map(_._1)).distinct
        s"${rootTpe.underlyingNamed.name} ${if fields.isEmpty then "<unknown>" else fields.mkString(", ")}"

      def interpreter(mapping: Mapping[F] & ConeCandidatesMapping[F]): QueryInterpreter[F] =
        new QueryInterpreter[F](mapping) {

          override def run(query: Query, rootTpe: Type, env: Env): Stream[F, Result[Json]] =
            if mapping.schema.subscriptionType.exists(_ =:= rootTpe) then subscription(query, rootTpe, env)
            else Stream.eval(oneShot(query, rootTpe, env))

          private def oneShot(query: Query, rootTpe: Type, env: Env): F[Result[Json]] =

            def runQuery(q: Query): F[Result[Json]] =
              super.run(q, rootTpe, env).compile.onlyOrError.retryOnInvalidCursorName

            // SC-9240: elaboration turns a `targetCoordinates` cone into a
            // placeholder predicate, because the candidate lookup it needs
            // is an F effect. Resolve those to `id IN (...)` here, where we
            // are in F, so the whole WHERE pushes down to one SQL statement.
            // Queries without a cone are returned untouched. The lookup
            // streams through the same pooled sessions as the query itself,
            // so it gets the same invalid-cursor retry.
            def resolveAndRun: F[Result[Json]] =
              UserEnv.traverse(UserEnv.fromEnv(env)):
                ConeFilter.resolve(query)(mapping.configurationRequestConeCandidates(_), mapping.observationConeCandidates(_)).retryOnInvalidCursorName.flatMap:
                  case Result.Success(q)       => runQuery(q)
                  case Result.Warning(ps, q)   => runQuery(q).map(r => Result.Warning(ps, ()).flatMap(_ => r))
                  case f: Result.Failure       => F.pure(f)
                  case e: Result.InternalError => F.pure(e)

            F.delay(ManagementFactory.getRuntimeMXBean.getUptime / 1000L)
              .flatMap(s => T.currentSpanOrNoop.flatMap(_.addAttribute(Attribute("process.uptime_s", s)))) *>
            resolveAndRun
              .handleError(Result.InternalError.apply)
              .flatTap {
                case Result.InternalError(t: TooManyParametersException) =>
                  error(env, s"Internal error: ${t.getClass.getSimpleName}: ${t.getMessage}\nCompiled query:\n${query.render.take(4096)}", t)
                case Result.InternalError(t) => error(env, s"Internal error: ${t.getClass.getSimpleName}: ${t.getMessage}", t)
                case r                       =>
                  NotAuthorizedLog.warnResult(describeOperation(query, rootTpe), r) >>
                    debug(env, s"Query (success).")
              }

          private def subscription(query: Query, rootTpe: Type, env: Env): Stream[F, Result[Json]] =
            super.run(query, rootTpe, env)
              // Log the `NotAuthorized` problems of the first result that has any, as one WARN line.
              .evalMapAccumulate(false) { (logged, result) =>
                val log = if logged then true.pure[F] else NotAuthorizedLog.warnResult(describeOperation(query, rootTpe), result)
                log.tupleRight(result)
              }
              .map(_._2)
        }

      // One mapping for the whole server. Each request supplies its user through the env.
      val odbMapping: Mapping[F] & ConeCandidatesMapping[F] =
        OdbMapping(pool, monitor, topics, gaiaClient, itcClient, commitHash, goaUsers, ptc, httpClient, horizonsClient, goaClient, emailConfig, schema, shouldValidate = false, queryInterpreter = interpreter)

      // Once per process: the mapping is built unchecked, and startup fails if it is invalid.
      val validateOnce: Resource[F, Unit] =
        Resource.eval:
          F.defer(odbMapping.validateInto[F]()).whenA(validateMapping)

      // Resolves the user of a request. If the user has never hit the ODB using http then there
      // will be no user entry in the database, so go ahead and [re]canonicalize here to be sure.
      val authenticator =
        UserContext.authenticator(
          ssoClient,
          u => Services.asSuperUser(userSvc.canonicalizeUser(u).retryOnInvalidCursorName) *> info"${label(u)}: Authenticated."
        )

      val config =
        RoutesConfig(graphQLPath = "odb", wsPath = "ws".some, slowQueryAfter = OdbMapping.slowQueryThreshold.some)

      for {
        _       <- validateOnce
        cached  <- AuthCache.cached(authenticator, AuthCacheConfig(ttl))(_.authorization)
        graphQL <- Resource.eval(GrackleGraphQLRoutes.unvalidated[F](odbMapping, cached, config))
      } yield wsb => graphQL.routes(wsb) <+> PlaygroundRedirect[F](config)

    }

  // The metadata service is gone and new versions of explore don't need it, however
  // in order for the service workers in old versions of explore to keep working until
  // the point where they can update themselves, we need to provide this endpoint...
  def dummyMetadata[F[_]: Temporal]: HttpRoutes[F] =
    val dummyEnumMetadata: String = """export const enumMetadata ='{"filterTypeMeta":[{"tag":"BROAD_BAND","shortName":"Broad-Band","longName":"Broad-Band Filter"},{"tag":"COMBINATION","shortName":"Combination","longName":"Combination Filter"},{"tag":"ENGINEERING","shortName":"Engineering","longName":"Engineering Filter"},{"tag":"NARROW_BAND","shortName":"Narrow-Band","longName":"Narrow-Band Filter"},{"tag":"SPECTROSCOPIC","shortName":"Spectroscopic","longName":"Spectroscopic Filter"}],"proposalStatusMeta":[{"tag":"NOT_SUBMITTED","name":"Not Submitted"},{"tag":"SUBMITTED","name":"Submitted"},{"tag":"ACCEPTED","name":"Accepted"},{"tag":"NOT_ACCEPTED","name":"Not Accepted"}]}'"""
    val dsl = new Http4sDsl[F]{}; import dsl._
    HttpRoutes.of[F]:
      case GET -> Root / "export" / "enumMetadata" =>
        Ok(dummyEnumMetadata)
          .map(_.withContentType(`Content-Type`(MediaType.application.javascript)))
}
