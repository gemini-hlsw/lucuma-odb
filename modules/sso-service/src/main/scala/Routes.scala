// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.sso.service

import cats.data.Validated
import cats.effect.*
import cats.implicits.*
import lucuma.common.config.Environment
import lucuma.common.middleware.CorsMiddleware
import lucuma.core.model.StandardRole
import lucuma.core.util.Gid
import lucuma.sso.client.*
import lucuma.sso.client.SsoMiddleware.traceUser
import lucuma.sso.service.database.Database
import lucuma.sso.service.database.RoleRequest
import lucuma.sso.service.orcid.OrcidService
import org.http4s.*
import org.http4s.Uri.Scheme
import org.http4s.dsl.Http4sDsl
import org.http4s.headers.Host
import org.http4s.headers.Location
import org.typelevel.log4cats.Logger
import org.typelevel.otel4s.trace.Tracer

import scala.concurrent.duration.*

object Routes {

  implicit def gidQueryParamDecoder[A: Gid]: QueryParamDecoder[A] =
    QueryParamDecoder[String].emap { s =>
      Gid[A].fromString.getOption(s).toRight(ParseFailure("<gid>", "Invalid GID"))
    }

  // Post-auth redirects come from the caller-supplied `state` value.
  // Only an absolute URI on the cookie domain is accepted. Scheme-only forms such as
  // `http:attacker.example` have no host for http4s but browsers still resolve them, so the scheme
  // and the authority are both required.
  def validRedirect(uri: Uri, cookieDomain: String, allowHttp: Boolean): Boolean =
    val schemeOk = uri.scheme.exists(s => s === Scheme.https || (allowHttp && s === Scheme.http))
    val hostOk   = uri.authority.exists: a =>
      a.userInfo.isEmpty &&
      a.host.value.forall(c => c.isLetterOrDigit && c < 128 || c === '.' || c === '-') &&
      CorsMiddleware.isAllowed(a.host, List(cookieDomain))
    val renderOk = !uri.renderString.exists(c => c === '\\' || c.isControl)
    schemeOk && hostOk && renderOk

  // Keeps printable ASCII only, so an attacker-controlled value cannot forge or reshape log lines.
  def loggable(s: String): String =
    s.filter(c => c >= ' ' && c <= '~').take(200)

  val InvalidRole: String = "Invalid role id."

  // This is the main event. Here are the routes we're serving.
  def apply[F[_]: Async: Logger: Tracer](
    dbPool:    Resource[F, Database[F]],
    odb:       OdbClient[F],
    orcid:     OrcidService[F],
    jwtReader: SsoJwtReader[F],
    jwtWriter: SsoJwtWriter[F],
    cookies:   CookieService[F],
    publicUri: Uri,
    cookieDomain: String,
    environment: Environment,
  ): HttpRoutes[F] = {
    object FDsl extends Http4sDsl[F]
    import FDsl._

    // The auth stage 2 URL is sent to ORCID, which redirects the user back. So we need to construct
    // a URL that makes sense to the user's browser!
    val Stage2Uri: Uri =
      publicUri.copy(path = Path.unsafeFromString("/auth/v1/stage2"))

    def isValidRedirect(uri: Uri): Boolean =
      Routes.validRedirect(uri, cookieDomain, environment.isLocal)

    // A `state` that does not parse as a URI is rejected the same way as one that is not allowed.
    object ValidRedirect:
      def unapply(state: String): Option[Uri] =
        Uri.fromString(state).toOption.filter(isValidRedirect)

    def invalidRedirect(state: String): F[Response[F]] =
      Logger[F].warn(s"Rejected redirect URI: ${loggable(state)}") *>
      BadRequest("Invalid redirect URI.")

    // The login nonce cookie is host-only, so stage 1 must run on the same host as stage 2.
    val Stage2Host: String =
      Stage2Uri.host.foldMap(_.value)

    def warnIfNotStage2Host(r: Request[F]): F[Unit] =
      r.headers.get[Host].traverse_ : h =>
        Logger[F]
          .warn(s"ORCID login stage 1 is on host ${h.host}, but stage 2 is on host $Stage2Host (LUCUMA_SSO_HOSTNAME). This login will fail, because the login nonce cookie is host-only.")
          .unlessA(h.host.equalsIgnoreCase(Stage2Host))

    val NotStartedInThisBrowser = "This login was not started in this browser. Please log in again."

    def loginFailed(e: Throwable): F[Response[F]] =
      Tracer[F].currentSpanOrNoop.flatMap(_.recordException(e)) *>
      Logger[F].error(e)("ORCID login stage 2 failed.") *>
      InternalServerError("The login failed. Please log in again.")

    // Some parameter matchers. The parameter names are NOT arbitrary! They are requied by ORCID.
    object OrcidCode   extends QueryParamDecoderMatcher[String]("code")
    object RedirectUri extends QueryParamDecoderMatcher[String]("state")
    object OrcidState  extends ValidatingQueryParamDecoderMatcher[LoginState]("state")
    object Key         extends ValidatingQueryParamDecoderMatcher[ApiKey]("key")
    object Role        extends ValidatingQueryParamDecoderMatcher[StandardRole.Id]("role")

    // Complete authentication stage 2, after the login state is verified. Insert/update a standard
    // user, set a refresh token, and redirect to wherever the user asked to go in Stage 1.
    def completeLogin(r: Request[F], code: String, redir: Uri): F[Response[F]] =
      dbPool.use { db =>
        for {
          access   <- orcid.getAccessToken(Stage2Uri, code)
          person   <- orcid.getPerson(access)
          otoken   <- cookies.findSessionToken(r)
          oguest   <- otoken.flatTraverse(db.findGuestUserFromToken)
          _        <- oguest.traverse(traceUser(_))
          token    <-
            oguest match {
              case None =>
                db.canonicalizeUser(access, person, RoleRequest.Pi)
              case Some(guestUser) =>
                // We used to be a guest but we are now a standard user, so either promote the guest user or
                // chown the guest's programs, depending on whether the standard user is new or not.
                db.promoteGuestUser(access, person, guestUser.id, RoleRequest.Pi).flatMap {
                  case (None, tok) => tok.pure[F]
                  case (Some(existing), tok) =>
                    db.findStandardUserFromToken(tok).flatMap:
                      case Some(standardUser) => odb.transferOwnership(guestUser, standardUser).as(tok)
                      case None => Async[F].raiseError(RuntimeException(s"Unpossible: promoteGuestUser returned a non-standard token for $existing"))
                }
            }
          cookie    = cookies.sessionCookie(token)
          res      <- Found(Location(redir))
        } yield res.addCookie(cookie)
      } .recoverWith:
        case Database.UserDisabled(id = _) => Forbidden("Account disabled.")

    HttpRoutes.of[F] {

      // If the user has a refresh token, return a new JWT. Otherwise 403.
      case r@(POST -> Root / "api" / "v1" / "refresh-token") =>
        cookies.findSessionToken(r).flatMap {
          case None => Forbidden("Not logged in.")
          case Some(tok) =>
            dbPool.use { db =>
              db.findUserFromToken(tok).flatMap {
                case None    => Forbidden("Invalid session token.")
                case Some(u) => traceUser(u) *> jwtWriter.newJwt(u).flatMap(Ok(_))
              }
            }
        }

      // Authenticate as a guest. Response body is the new user's JWT, and a refresh token is set.
      case POST -> Root / "api" / "v1" / "auth-as-guest" =>
        dbPool.use { db =>
          db.createGuestUserAndSessionToken.flatMap { case (user, token) =>
            for {
              _   <- traceUser(user)
              jwt <- jwtWriter.newJwt(user)
              res <- Created(jwt)
              coo  = cookies.sessionCookie(token)
            } yield res.addCookie(coo)
          }
        }

      // Log out: invalidate the server-side session, then clear the cookie.
      // TODO: If it's a guest user, delete that user.
      case r@(POST -> Root / "api" / "v1" / "logout") =>
        cookies.findSessionToken(r).flatMap:
          case None      => Ok("Logged out.").map(cookies.removeCookie)
          case Some(tok) =>
            dbPool.use: db =>
              for {
                ou  <- db.findUserFromToken(tok)
                _   <- ou.traverse_(traceUser(_))
                _   <- db.deleteSessionToken(tok)
                res <- Ok("Logged out.")
              } yield cookies.removeCookie(res)

      // Start a new session with the same user, but a different role. On success we end the old
      // session, replace the session cookie and return a new JWT.
      // TODO: GET is deprecated because this changes state. Remove it once clients use POST.
      case (GET | POST) -> Root / "auth" / "v1" / "set-role" :? Role(Validated.Invalid(_)) =>
        BadRequest(InvalidRole)

      case r@((GET | POST) -> Root / "auth" / "v1" / "set-role" :? Role(Validated.Valid(rid))) =>
        cookies.findSessionToken(r).flatMap {
          case None      => Forbidden("Not logged in.")
          case Some(tok) =>
            dbPool.use { db =>
              db.findStandardUserFromToken(tok).flatMap {
                case None    => Forbidden("Standard user required.")
                case Some(u) =>
                  if (u.role.id === rid) {
                    jwtWriter.newJwt(u).flatMap(Ok(_)) // nothing to do
                  } else {
                    u.otherRoles.find(_.id === rid) match
                      case None    => Forbidden("User does not own role.")
                      case Some(r) =>
                        for {
                          newTok <- db.replaceStandardUserSessionToken(tok, r.id)
                          coo     = cookies.sessionCookie(newTok)
                          usr    <- db.getStandardUserFromToken(newTok)
                          jwt    <- jwtWriter.newJwt(usr)
                          res    <- Ok(jwt)
                        } yield res.addCookie(coo)
                  }
              }
            }
        }

      // Create an API key
      case POST -> Root / "api" / "v1" / "create-api-key" :? Role(Validated.Invalid(_)) =>
        BadRequest(InvalidRole)

      case r@(POST -> Root / "api" / "v1" / "create-api-key" :? Role(Validated.Valid(rid))) =>
        jwtReader.findStandardUser(r).flatMap {
          case None    => Forbidden("Standard user required.")
          case Some(u) =>
            traceUser(u) *> {
              if (u.role.id === rid || u.otherRoles.exists(_.id === rid))
                dbPool.use(_.createApiKey(rid)).flatMap(Created(_))
              else
                Forbidden("Role is not owned by user.")
            }
        }

      case GET -> Root / "api" / "v1" / "exchange-api-key" :? Key(Validated.Invalid(failures)) =>
        val reason = failures.head.details
        Logger[F].warn(s"Refused API key: $reason") *> BadRequest(reason)

      // Exchange an API key for a JWT
      case r@(GET -> Root / "api" / "v1" / "exchange-api-key" :? Key(Validated.Valid(apiKey))) =>
        jwtReader.findServiceUser(r).flatMap {
          case None     => Forbidden("Service user required.")
          case Some(su) =>
            traceUser(su) *> dbPool.use(_.findStandardUserFromApiKey(apiKey)).flatMap {
              case None => Forbidden("Invalid API Key")
              case Some(u) =>
                traceUser(u, "lucuma.apikey") *>
                Logger[F].info(s"API key ${apiKey.id} for ${u.displayName} (${u.id}) exchanged by ${su.displayName}.") *>
                // An API key stands for one role, so its JWT must not carry the user's other roles.
                jwtWriter.newJwt(u.copy(otherRoles = Nil), Some(3.hours)).flatMap(Ok(_))
            }
        }

      // Authentication Stage 1: Send the user to ORCID.
      case r@(GET -> Root / "auth" / "v1" / "stage1" :? RedirectUri(ValidRedirect(redirectUrl))) =>
        for {
          _      <- warnIfNotStage2Host(r)
          // The login nonce goes in a cookie and in the `state` that ORCID passes back to stage 2.
          state  <- LoginState.random[F](redirectUrl)
          uri    <- orcid.authenticationUri(Stage2Uri, Some(state.encode))
          cookie  = cookies.loginNonceCookie(state.nonce)
          res    <- Found(Location(uri))
        } yield res.addCookie(cookie)

      case GET -> Root / "auth" / "v1" / "stage1" :? RedirectUri(state) =>
        invalidRedirect(state)

      // Authentication Stage 2: The user has returned from ORCID.
      case GET -> Root / "auth" / "v1" / "stage2" :? OrcidCode(_) +& OrcidState(Validated.Invalid(failures)) =>
        BadRequest(failures.head.details)

      case GET -> Root / "auth" / "v1" / "stage2" :? OrcidCode(_) +& OrcidState(Validated.Valid(state)) if !isValidRedirect(state.redirect) =>
        invalidRedirect(state.redirect.renderString)

      case r@(GET -> Root / "auth" / "v1" / "stage2" :? OrcidCode(code) +& OrcidState(Validated.Valid(state))) =>
        cookies.findLoginNonce(r) match {
          case Some(nonce) if state.nonceMatches(nonce) =>
            completeLogin(r, code, state.redirect)
              .handleErrorWith(loginFailed)
              .map(cookies.removeLoginNonceCookie)
          case Some(_) =>
            Logger[F].warn("ORCID login refused: the login state does not match this browser's login nonce.") *>
            Forbidden(NotStartedInThisBrowser)
          case None    =>
            Logger[F].warn(s"ORCID login refused: no login nonce cookie. The login expired (${LoginNonceCookies.MaxAge}), was already used, or stage 1 was not on host $Stage2Host.") *>
            Forbidden(NotStartedInThisBrowser)
        }

    }
  }

}
