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
import lucuma.core.enums.GroupNightsType
import lucuma.core.enums.GroupTimingType
import lucuma.core.model.group.GroupConstraints
import lucuma.core.model.group.GroupNights
import lucuma.core.model.group.GroupTiming
import lucuma.core.util.TimeSpan

/**
 * The GraphQL `GroupConstraints` interface, with the `GroupTiming` and
 * `GroupNights` interfaces inside it: in each, `type` names the implementation,
 * whose fields sit beside it.  The query and transport encoders differ only
 * in their times (see `time`); the decoder reads either.
 */
object groupconstraints:

  trait DecoderGroupConstraints:

    import time.decoder.given

    given Decoder[GroupNights] =
      Decoder.instance: c =>
        c.downField("type").as[GroupNightsType].flatMap:
          case GroupNightsType.AnyNights => Right(GroupNights.AnyNights)
          case GroupNightsType.SameNight => Right(GroupNights.SameNight)
          case GroupNightsType.PerNight  =>
            for
              mn <- c.downField("minimum").as[PosShort]
              mx <- c.downField("maximum").as[Option[PosShort]]
            yield GroupNights.PerNight(mn, mx)

    given Decoder[GroupTiming] =
      Decoder.instance: c =>
        c.downField("type").as[GroupTimingType].flatMap:
          case GroupTimingType.NoTiming    =>
            c.downField("nights").as[GroupNights].map(GroupTiming.NoTiming(_))
          case GroupTimingType.Cadence     =>
            for
              s  <- c.downField("strict").as[Boolean]
              mi <- c.downField("minimumInterval").as[TimeSpan]
              ma <- c.downField("maximumInterval").as[Option[TimeSpan]]
              n  <- c.downField("nights").as[GroupNights]
            yield GroupTiming.Cadence(s, mi, ma, n)
          case GroupTimingType.Consecutive =>
            c.downField("strict").as[Boolean].map(GroupTiming.Consecutive(_))

    given Decoder[GroupConstraints] =
      Decoder.instance: c =>
        c.downField("type").as[GroupConstraintsType].flatMap:
          case GroupConstraintsType.And =>
            for
              o <- c.downField("ordered").as[Boolean]
              t <- c.downField("timing").as[GroupTiming]
            yield GroupConstraints.And(o, t)
          case GroupConstraintsType.Or  =>
            c.downField("minimumRequired").as[PosShort].map(GroupConstraints.Or(_))

  object decoder extends DecoderGroupConstraints

  private def nightsJson(nights: GroupNights): Json =
    val tpe = "type" -> nights.nightsType.asJson
    nights match
      case GroupNights.AnyNights | GroupNights.SameNight => Json.obj(tpe)
      case GroupNights.PerNight(mn, mx)                  => Json.obj(tpe, "minimum" -> mn.asJson, "maximum" -> mx.asJson)

  private def timingJson(timing: GroupTiming)(using Encoder[TimeSpan]): Json =
    val tpe = "type" -> timing.timingType.asJson
    timing match
      case GroupTiming.NoTiming(n)          =>
        Json.obj(tpe, "nights" -> nightsJson(n))
      case GroupTiming.Cadence(s, mi, ma, n) =>
        Json.obj(
          tpe,
          "strict"          -> s.asJson,
          "minimumInterval" -> mi.asJson,
          "maximumInterval" -> ma.asJson,
          "nights"          -> nightsJson(n)
        )
      case GroupTiming.Consecutive(s)       =>
        Json.obj(tpe, "strict" -> s.asJson)

  private def encoder(using Encoder[TimeSpan]): Encoder[GroupConstraints] =
    Encoder.instance:
      case GroupConstraints.And(o, t) =>
        Json.obj(
          "type"    -> GroupConstraintsType.And.asJson,
          "ordered" -> o.asJson,
          "timing"  -> timingJson(t)
        )
      case GroupConstraints.Or(n)     =>
        Json.obj(
          "type"            -> GroupConstraintsType.Or.asJson,
          "minimumRequired" -> n.asJson
        )

  trait QueryCodec extends DecoderGroupConstraints:
    given Encoder_GroupConstraints: Encoder[GroupConstraints] =
      encoder(using time.query.Encoder_TimeSpan)

  object query extends QueryCodec

  trait TransportCodec extends DecoderGroupConstraints:
    given Encoder_GroupConstraints: Encoder[GroupConstraints] =
      encoder(using time.transport.Encoder_TimeSpan)

  object transport extends TransportCodec
