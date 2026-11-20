// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.sso.service

import cats.effect.Sync
import cats.syntax.all.*
import org.http4s.ParseFailure
import org.http4s.QueryParamDecoder
import org.http4s.Uri

import java.nio.charset.StandardCharsets.US_ASCII
import java.security.MessageDigest
import java.util.Base64

/**
 * The OAuth `state` value that we send to ORCID at login stage 1 and get back at stage 2. The
 * `nonce` is also kept in a cookie in the browser that started the login (see
 * `LoginNonceCookies`). Stage 2 accepts the callback only when the two nonces are equal, so a
 * stage 2 link that was made in one browser cannot log in a different browser (login CSRF).
 * The `redirect` is where the user goes after the login.
 */
final case class LoginState(nonce: String, redirect: Uri) {

  /** The wire format: `<nonce>.<redirect>`. The nonce is base64url, so it cannot contain a dot. */
  def encode: String =
    s"$nonce${LoginState.Separator}${redirect.renderString}"

  /** True if `other` is the same nonce. The comparison takes constant time. */
  def nonceMatches(other: String): Boolean =
    MessageDigest.isEqual(nonce.getBytes(US_ASCII), other.getBytes(US_ASCII))

}

object LoginState {

  private val Separator  = '.'
  private val NonceBytes = 32 // 256 bits

  // The wire format: a base64url nonce of NonceBytes bytes without padding, the separator, and
  // the redirect.
  private val WirePattern = s"(?s)([A-Za-z0-9_-]{${(NonceBytes * 4 + 2) / 3}})\\$Separator(.*)".r

  private val encoder      = Base64.getUrlEncoder.withoutPadding

  /** A new `LoginState` with a random nonce. */
  def random[F[_]: Sync](redirect: Uri): F[LoginState] =
    for
      random <- cats.effect.std.SecureRandom.javaSecuritySecureRandom[F]
      bytes <- random.nextBytes(NonceBytes)
    yield LoginState(encoder.encodeToString(bytes), redirect)

  /** Decode the wire format. A value without a well-formed nonce is `None`. */
  def decode(s: String): Option[LoginState] =
    s match {
      case WirePattern(nonce, redirect) => Uri.fromString(redirect).toOption.map(LoginState(nonce, _))
      case _                            => None
    }

  given QueryParamDecoder[LoginState] =
    QueryParamDecoder[String].emap(s => decode(s).toRight(ParseFailure("<state>", "Invalid login state.")))

}
