// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.sso.client

import cats.Monad
import cats.data.EitherT
import cats.data.OptionT
import cats.effect.Clock
import cats.effect.Concurrent
import cats.effect.Ref
import cats.syntax.all.*
import lucuma.core.model.User
import org.http4s.*
import org.http4s.Credentials.Token
import org.http4s.client.Client
import org.http4s.client.UnexpectedStatus
import org.http4s.dsl.Http4sDsl
import org.http4s.headers.Authorization
import org.typelevel.ci.CIString
import org.typelevel.log4cats.Logger
import pdi.jwt.exceptions.JwtException
import pdi.jwt.exceptions.JwtLengthException

import java.time.Instant
import scala.collection.immutable.TreeMap
import scala.concurrent.duration.*

/** An SSO client that extracts user information of type `A` from API keys and JWTs. */
trait SsoClient[F[_], A] {

  /**
   * Find authorization information in the specified request, if present and valid. Otherwise
   * return a message that tells why access is denied.
   */
  def find(req: Request[F]): F[Either[String, A]]

  /**
   * Get authorization information from the specified Authorization header, if valid. Otherwise
   * return a message that tells why access is denied.
   */
  def get(authorization: Authorization): F[Either[String, A]]

  /**
   * Find authorization information and pass it to the specified response handler, responding with
   * `403 Forbidden` if the information is not present. This is a common use case for `find` and is
   * provided as a convenience.
   */
  def require(req: Request[F])(f: A => F[Response[F]]): F[Response[F]]

  /** Transform the result of `find` using the specified function. */
  def map[B](f: A => B): SsoClient[F, B]

  /** Filter the result of `find` using the specified function. */
  def filter(f: A => Boolean): SsoClient[F, A]

  /**
   * Filter and transform the result of `find` using the specified partial function.
   * {{{
   *
   * // Standard initial client.
   * val client: SsoClient[F, UserInfo] = ...
   *
   * // Client that only sees `StandardUser`.
   * val std: SsoClient[F, StandardUser] =
   *   client.collect {
   *     case UserInfo(s: StandardUser, _, _) => s
   *   }
   *
   * ...
   *
   * // Match but respond with 403 Forbidden unless there's a `StandardUser`
   * case GET -> Root / "something" / "restricted" =>
   *   std.require(req) { su =>
   *     val role = su.role
   *     ...
   *   }
   * }}}
   */
  def collect[B](f: PartialFunction[A, B]): SsoClient[F, B]

}


object SsoClient {

  /** The message for a denied request, when no more specific message is available. */
  val AccessDenied: String = "Access denied"

  /** The message for a denied API key, which the SSO server refused to exchange. */
  val InvalidApiKey: String = s"$AccessDenied: invalid API key"

  /** The message for an API key in the old format, which was revoked. */
  val RevokedApiKey: String =
    s"$AccessDenied: this API key uses an old format and was revoked. Create a new API key in Explore."

  /** The message for a token with the API key prefix that is not a valid API key. */
  val MalformedApiKey: String =
    s"$AccessDenied: invalid API key format. Expected ${ApiKey.ExpectedFormat}."

  /**
   * The message for the denied API key with id `id`. The id is not secret, and the log shows it, so
   * an operator can tell which key the SSO server refused.
   */
  def invalidApiKey(id: ApiKey.Id): String =
    s"$InvalidApiKey ${ApiKey.Id.fromString.reverseGet(id)}"

  /**
   * The message of `t`, safe to send to the client and to write to the log. The message of a
   * `JwtLengthException` contains the whole token, so we replace it.
   */
  private def safeMessage(t: Throwable): String =
    t match {
      case _: JwtLengthException => "Expected token to be composed of 2 or 3 parts separated by dots."
      case _                     => Option(t.getMessage).getOrElse(t.getClass.getName)
    }

  /** The message for a denied request: the `JwtException` message with a prefix, else `AccessDenied`. */
  def denialMessage(t: Throwable): String =
    t match {
      case e: JwtException => s"$AccessDenied: ${safeMessage(e)}"
      case _               => AccessDenied
    }

  /**
   * Complete set of user information, as retrieved from an HTTP request.
   * @param user   the user, extracted from JWT
   * @param claim  the entire JWT claim
   * @param header HTTP `Authorization: Bearer <jwt>` header containing the encoded JWT, which can
   *   be included in further requests made on behalf of the user.
   */
  case class UserInfo(user: User, claim: SsoJwtClaim, header: Authorization) {
    assert(claim.getUser == Right(user)) // sanity check
  }

  /** How long an API key stays in the cache of a client, at most. */
  val DefaultMaxAge: FiniteDuration = 5.minutes

  /**
   * Construct an initial SSO client that extracts `UserInfo` from `Authorization: Bearer` headers,
   * exchanging and caching API keys as required. Transformations of this client share the same
   * underlying API key cache. An API key stays in the cache for at most `maxAge`, and never later
   * than `gracePeriod` before its JWT expires, so a revoked key works for up to `maxAge` after SSO
   * revokes it.
   */
  def initial[F[_]: Concurrent: Clock: Logger](
    httpClient:  Client[F],
    ssoRoot:     Uri,
    jwtReader:   SsoJwtReader[F],
    serviceJwt:  String,
    gracePeriod: FiniteDuration = 5.minutes,
    maxAge:      FiniteDuration = DefaultMaxAge,
  ): F[SsoClient[F, UserInfo]] =
    // Each entry carries the instant at which it expires.
    Ref[F].of(TreeMap.empty[ApiKey, (UserInfo, Instant)]).map { ref =>

      val Bearer = CIString("Bearer")

      def authorization(jwt: String): Authorization =
        Authorization(Credentials.Token(Bearer, jwt))

      def getCachedApiInfo(apiKey: ApiKey): F[Option[UserInfo]] =
        Clock[F].realTimeInstant.flatMap { now =>
          ref.get.map(_.get(apiKey).collect { case (info, expires) if now.isBefore(expires) => info })
        }

      def exchangeRequest(apiKey: ApiKey): Request[F] =
        Request(
          method  = Method.GET,
          uri     = (ssoRoot / "api" / "v1" / "exchange-api-key").withQueryParam("key", apiKey),
          headers = Headers(authorization(serviceJwt))
        )

      def fetchApiInfo(apiKey: ApiKey): F[UserInfo] =
        for {
          jwt     <- httpClient.expect[String](exchangeRequest(apiKey))(using EntityDecoder.text[F])
          claim   <- jwtReader.decodeClaim(jwt)
          user    <- claim.getUser.liftTo[F] // this really is a server error
          info     = UserInfo(user, claim, authorization(jwt))
          now     <- Clock[F].realTimeInstant
          expires  = Ordering[Instant].min(
                       claim.expiration.minusMillis(gracePeriod.toMillis),
                       now.plusMillis(maxAge.toMillis)
                     )
          // Drop the expired entries, so that the cache holds only the keys of the last `maxAge`.
          _       <- ref.update(m => m.filter((_, e) => now.isBefore(e._2)) + (apiKey -> (info, expires)))
        } yield info

      def getOrFetchApiInfo(apiKey: ApiKey): F[Either[String, UserInfo]] =
        OptionT(getCachedApiInfo(apiKey))
          .getOrElseF(fetchApiInfo(apiKey))
          .map(_.asRight[String])
          .recoverWith {
            case UnexpectedStatus(Status.Forbidden, _, _) =>
              // DEBUG: a caller can call `get` more than once per request. `require` and the GraphQL
              // routes log the refusal, with the reason that names the key.
              val reason = invalidApiKey(apiKey.id)
              Logger[F].debug(s"SSO refused to exchange API key: $reason").as(reason.asLeft[UserInfo])
            // Any other status is a server error. Remove the request URI, which contains the key.
            case UnexpectedStatus(status, method, uri) =>
              UnexpectedStatus(status, method, uri.removeQueryParam("key")).raiseError[F, Either[String, UserInfo]]
          }

      def getJwtInfo(bearerAuthorization: String): F[Either[String, UserInfo]] = {
        for {
          claim <- jwtReader.decodeClaim(bearerAuthorization)
          user  <- claim.getUser.liftTo[F]
        } yield UserInfo(user, claim, authorization(bearerAuthorization))
      } .attempt.flatMap(_.leftTraverse { ex =>
        // Log neither the token nor the exception: the message of some exceptions contains the token.
        // DEBUG: a caller can call `get` more than once per request. `require` logs the refusal.
        Logger[F].debug(s"JWT validation failed: ${safeMessage(ex)}").as(denialMessage(ex))
      })

      def getUserInfo(bearerAuthorization: String): F[Either[String, UserInfo]] =
        if ApiKey.looksLikeKey(bearerAuthorization) then
          ApiKey.parse(bearerAuthorization).fold(
            reason => Logger[F].debug(s"Refused API key: $reason").as(reason.asLeft[UserInfo]),
            getOrFetchApiInfo
          )
        else
          getJwtInfo(bearerAuthorization)

      new AbstractSsoClient[F, UserInfo] {

        def get(authorization: Authorization): F[Either[String, UserInfo]] =
          authorization.credentials match {
            case Token(Bearer, ba) => getUserInfo(ba)
            case _                 => AccessDenied.asLeft[UserInfo].pure[F]
          }

      }

    }

  /** The most characters of the operation and of the reason that go to the log. */
  val MaxLogLength: Int = 256

  abstract class AbstractSsoClient[F[_]: Monad: Logger, A] extends SsoClient[F, A] { outer =>

    object FDsl extends Http4sDsl[F]
    import FDsl._

    /** Delegates to `get` if the request has an Authorization header, else denies access. */
    def find(req: Request[F]): F[Either[String, A]] =
      req.headers.get[Authorization].fold(AccessDenied.asLeft[A].pure[F])(get)

    /**
     * Runs `f` with the value that `find` resolves, else answers `403 Forbidden` and logs the
     * refusal at WARN as "Authentication denied", the wording of the GraphQL routes. A client made
     * with `filter` or `collect` also refuses a user with valid credentials, and that refusal gets
     * the same line, without the user id.
     */
    final def require(req: Request[F])(f: A => F[Response[F]]): F[Response[F]] =
      EitherT(find(req)).foldF(reason => authenticationDenied(req, reason) >> Forbidden(reason), f)

    private def authenticationDenied(req: Request[F], reason: String): F[Unit] = {
      val credentials =
        req.headers.get[Authorization] match {
          case Some(a) => s"scheme ${a.credentials.authScheme}".some
          case None    => Option.when(req.headers.get(Header[Authorization].name).isDefined)("malformed credentials")
        }
      val operation = s"${req.method} ${req.uri.path}"
      credentials.traverse_ { c =>
        Logger[F].warn(s"Authentication denied ($c), operation ${operation.take(MaxLogLength)}: ${reason.take(MaxLogLength)}")
      }
    }

    private def transform[B](f: Either[String, A] => Either[String, B]): SsoClient[F, B] =
      new AbstractSsoClient[F, B] {
        override def find(req: Request[F]) = outer.find(req).map(f)
        def get(authorization: Authorization) = outer.get(authorization).map(f)
      }

    final def map[B](f: A => B): SsoClient[F, B] = transform(_ map f)
    final def filter(f: A => Boolean): SsoClient[F, A] = transform(_.filterOrElse(f, AccessDenied))
    final def collect[B](f: PartialFunction[A, B]): SsoClient[F, B] = transform(_.flatMap(a => f.lift(a).toRight(AccessDenied)))

  }

}
