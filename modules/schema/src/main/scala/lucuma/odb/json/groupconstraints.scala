// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.json

import eu.timepit.refined.types.numeric.PosShort
import io.circe.Decoder
import io.circe.Encoder
import io.circe.Json
import io.circe.refined.*
import io.circe.syntax.*
import lucuma.core.enums.GroupConstraintsType
import lucuma.core.model.group.GroupConstraints
import lucuma.core.util.TimeSpan

/**
 * The GraphQL `GroupConstraints` interface: `type` names the implementation,
 * whose fields sit beside it.  Times are encoded with whichever
 * `Encoder[TimeSpan]` is in scope (`time.query` or `time.transport`), and
 * decoded from either.
 */
trait GroupConstraintsCodec:

  import time.decoder.given

  given Decoder_GroupConstraints: Decoder[GroupConstraints] =
    Decoder.instance: c =>
      c.downField("type").as[GroupConstraintsType].flatMap:
        case GroupConstraintsType.And =>
          for
            o  <- c.downField("ordered").as[Boolean]
            mi <- c.downField("minimumInterval").as[Option[TimeSpan]]
            ma <- c.downField("maximumInterval").as[Option[TimeSpan]]
            s  <- c.downField("strictIntervals").as[Boolean]
            sn <- c.downField("sameNight").as[Boolean]
            mn <- c.downField("minimumObservationsPerNight").as[Option[PosShort]]
            mx <- c.downField("maximumObservationsPerNight").as[Option[PosShort]]
          yield GroupConstraints.And(o, mi, ma, s, sn, mn, mx)
        case GroupConstraintsType.Or  =>
          c.downField("minimumRequired").as[PosShort].map(GroupConstraints.Or(_))

  given Encoder_GroupConstraints(using Encoder[TimeSpan]): Encoder[GroupConstraints] =
    Encoder.instance:
      case GroupConstraints.And(o, mi, ma, s, sn, mn, mx) =>
        Json.obj(
          "type"                        -> GroupConstraintsType.And.asJson,
          "ordered"                     -> o.asJson,
          "minimumInterval"             -> mi.asJson,
          "maximumInterval"             -> ma.asJson,
          "strictIntervals"             -> s.asJson,
          "sameNight"                   -> sn.asJson,
          "minimumObservationsPerNight" -> mn.asJson,
          "maximumObservationsPerNight" -> mx.asJson
        )
      case GroupConstraints.Or(n)                         =>
        Json.obj(
          "type"            -> GroupConstraintsType.Or.asJson,
          "minimumRequired" -> n.asJson
        )

object groupconstraints extends GroupConstraintsCodec
