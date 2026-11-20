// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.sso.client

import cats.Order
import cats.effect.Concurrent
import cats.syntax.all.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.PosLong
import monocle.Prism
import org.http4s.DecodeResult
import org.http4s.EntityDecoder
import org.http4s.EntityEncoder
import org.http4s.MalformedMessageBodyFailure
import org.http4s.ParseFailure
import org.http4s.QueryParamDecoder
import org.http4s.QueryParamEncoder

import scala.util.matching.Regex

/**
 * An API key consists of an id (a positive Long) and a cleartext secret (a 64-char lowercase hex
 * string, which encodes 32 random bytes). API keys have a canonical string representation
 * `gpp_id_secret` where `id` is in lowercase hex, for example:
 * {{{
 * gpp_10d_3b9e2adc5bffdac72f487a2760061bcfebc44037b69f2085c9a1ba10aa5d2d
 * }}}
 * Keys in the old `id.secret` format (with a 96-char secret) were revoked. `fromString` does not
 * accept them; use `parse` to get an error message that reports one.
 */
final case class ApiKey(id: ApiKey.Id, body: String):
  def show: String = s"${ApiKey.Prefix}${id.value.toHexString}_${body}"

object ApiKey {

  type Id = PosLong
  object Id {

    /** Id from hex string. */
    val fromString: Prism[String, Id] =
      Prism[String, Id] { sid =>
        Either.catchOnly[NumberFormatException](java.lang.Long.parseLong(sid, 16)).flatMap { n =>
          PosLong.from(n)
        } .toOption
      } { id =>
        id.value.toHexString
      }

  }

  /** The prefix of every API key. */
  val Prefix: String = "gpp_"

  private val R: Regex =
    raw"^gpp_([0-9a-f]{3,})_([0-9a-f]{64})$$".r

  private val Legacy: Regex =
    raw"^[0-9a-f]{3,}\.[0-9a-f]{96}$$".r

  /** The expected format of an API key, for error messages. */
  val ExpectedFormat: String =
    s"$Prefix<id>_<secret>, where <id> is lowercase hex and <secret> is 64 lowercase hex characters"

  /**
   * True if `s` is meant as an API key: it has the API key prefix, or it is in the old `id.secret`
   * format. A token that is not meant as an API key can be a JWT.
   */
  def looksLikeKey(s: String): Boolean =
    s.startsWith(Prefix) || Legacy.matches(s)

  /**
   * Parse `s` as an API key or give an error for invalid formats or old keys.
   */
  def parse(s: String): Either[String, ApiKey] =
    if Legacy.matches(s) then Left(SsoClient.RevokedApiKey)
    else fromString.getOption(s).toRight(SsoClient.MalformedApiKey)

  val fromString: Prism[String, ApiKey] =
    Prism[String, ApiKey] {
      case R(sid, body) => Id.fromString.getOption(sid).map(ApiKey(_, body))
      case _            => None
     } { _.show }

  given OrderApiKey: Order[ApiKey] = Order.by(k => (k.id, k.body))

  given OrderingApiKey: Ordering[ApiKey] = OrderApiKey.toOrdering

  given entityEncoder[F[_]]: EntityEncoder[F, ApiKey] =
    EntityEncoder[F, String].contramap(_.show)

  given entityDecoder[F[_]: Concurrent]: EntityDecoder[F, ApiKey] =
    EntityDecoder.text[F].flatMapR(parse(_) match 
      case Right(ak) => DecodeResult.successT(ak)
      case Left(msg) => DecodeResult.failureT(MalformedMessageBodyFailure(msg))
    )

  given queryParamDecoder: QueryParamDecoder[ApiKey] =
    QueryParamDecoder[String]
      .map(parse)
      .emap(_.leftMap(ParseFailure("<redacted>", _)))

  given queryParamEncoder: QueryParamEncoder[ApiKey] =
    QueryParamEncoder[String].contramap(fromString.reverseGet)

}
