// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.json

import cats.data.NonEmptyList
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.string.NonEmptyString
import io.circe.ACursor
import io.circe.Decoder
import io.circe.DecodingFailure
import io.circe.Encoder
import io.circe.Json
import io.circe.refined.*
import io.circe.syntax.*
import lucuma.core.enums.GroupConstraintViolationCode
import lucuma.core.enums.GroupStandingStatus
import lucuma.core.enums.GroupStatus
import lucuma.core.enums.Site
import lucuma.core.model.Attribution
import lucuma.core.model.Group
import lucuma.core.model.LocalObservingNight
import lucuma.core.model.Observation
import lucuma.core.model.ObservingNight
import lucuma.core.model.User
import lucuma.core.model.group.GroupConstraintViolation
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.core.model.group.GroupProgress
import lucuma.core.model.group.GroupStanding
import lucuma.core.model.group.GroupWindow
import lucuma.core.util.Timestamp
import lucuma.core.util.TimestampInterval
import lucuma.odb.syntax.groupConstraintViolation.*

import java.time.LocalDate

trait GroupProgressCodec:

  // One of a GroupWindow's intervals: an end of Timestamp.Max is no end, and
  // so null.
  private def windowIntervalJson(i: TimestampInterval): Json =
    Json.obj(
      "start" -> i.start.asJson,
      "end"   -> Option.when(i.end =!= Timestamp.Max)(i.end).asJson
    )

  private def decodeWindowInterval(c: ACursor): Decoder.Result[TimestampInterval] =
    for
      s <- c.downField("start").as[Timestamp]
      e <- nullable(c.downField("end"))(_.as[Timestamp])
      i <- Either.cond(
             e.forall(s <= _),
             TimestampInterval.between(s, e.getOrElse(Timestamp.Max)),
             DecodingFailure(s"Group window interval ends ($e) before it starts ($s)", c.history)
           )
    yield i

  private def windowJson(w: GroupWindow): Json =
    Json.obj(
      "preferred" -> w.preferred.map(windowIntervalJson).asJson,
      "allowed"   -> windowIntervalJson(w.allowed)
    )

  private def decodeWindow(c: ACursor): Decoder.Result[GroupWindow] =
    for
      p <- nullable(c.downField("preferred"))(decodeWindowInterval)
      a <- decodeWindowInterval(c.downField("allowed"))
    yield GroupWindow(p, a)

  // A GroupElementId: exactly one of the two ids is set.
  private def elementJson(e: Either[Group.Id, Observation.Id]): Json =
    Json.obj(
      "groupId"       -> e.left.toOption.asJson,
      "observationId" -> e.toOption.asJson
    )

  private def decodeElement(c: ACursor): Decoder.Result[Either[Group.Id, Observation.Id]] =
    (c.downField("groupId").as[Option[Group.Id]], c.downField("observationId").as[Option[Observation.Id]]).tupled.flatMap:
      case (Some(g), None) => g.asLeft.asRight
      case (None, Some(o)) => o.asRight.asRight
      case _               => DecodingFailure("A group element needs exactly one of groupId and observationId", c.history).asLeft

  // An ObservingNight.
  private def nightJson(n: ObservingNight): Json =
    Json.obj(
      "site" -> n.site.asJson,
      "date" -> n.toLocalObservingNight.toLocalDate.asJson
    )

  private def decodeNight(c: ACursor): Decoder.Result[ObservingNight] =
    for
      s <- c.downField("site").as[Site]
      d <- c.downField("date").as[LocalDate]
    yield ObservingNight(s, LocalObservingNight(d))

  // A GroupConstraintViolation: the fields that don't apply to its code are
  // null.
  given Encoder_GroupConstraintViolation: Encoder[GroupConstraintViolation] =
    Encoder.instance: v =>
      val (element, night, subgroup) =
        v match
          case w: GroupConstraintViolation.Waivable                         => (w.element, w.night, none)
          case GroupConstraintViolation.Unwaivable.SubgroupUnschedulable(g) => (none, none, g.some)
          case _: GroupConstraintViolation.Unwaivable                       => (none, none, none)
      Json.obj(
        "code"       -> v.code.asJson,
        "element"    -> element.map(elementJson).asJson,
        "night"      -> night.map(nightJson).asJson,
        "subgroupId" -> subgroup.asJson
      )

  // A field that is null or absent, or else decoded.
  private def optional[A](c: ACursor)(decode: ACursor => Decoder.Result[A]): Decoder.Result[Option[A]] =
    c.focus.filterNot(_.isNull).traverse(_ => decode(c))

  // A field that must be present, though it may be null: one whose absence
  // would otherwise read as a value it doesn't have (no window, no preferred
  // interval, or no end).
  private def nullable[A](c: ACursor)(decode: ACursor => Decoder.Result[A]): Decoder.Result[Option[A]] =
    c.focus match
      case None                => DecodingFailure(DecodingFailure.Reason.MissingField, c).asLeft
      case Some(j) if j.isNull => none.asRight
      case Some(_)             => decode(c).map(_.some)

  given Decoder_GroupConstraintViolation: Decoder[GroupConstraintViolation] =
    Decoder.instance: c =>
      import GroupConstraintViolationCode as Code
      import GroupConstraintViolation.Unwaivable
      // A waivable violation, identified by its element or night.
      def waivable(code: GroupConstraintViolationCode): Decoder.Result[GroupConstraintViolation] =
        for
          e <- optional(c.downField("element"))(decodeElement)
          n <- optional(c.downField("night"))(decodeNight)
          v <- GroupConstraintViolation.Waivable.fromLocation(code, e, n).leftMap(DecodingFailure(_, c.history))
        yield v

      c.downField("code").as[GroupConstraintViolationCode].flatMap:
        case code @ (Code.Order                       |
                     Code.MinimumInterval             |
                     Code.MaximumInterval             |
                     Code.SameNight                   |
                     Code.ObservationsPerNightMinimum |
                     Code.ObservationsPerNightMaximum) => waivable(code)
        case Code.SameNightMultipleSites            => Unwaivable.SameNightMultipleSites.asRight
        case Code.ObservationsPerNightMultipleSites => Unwaivable.ObservationsPerNightMultipleSites.asRight
        case Code.InsufficientElements              => Unwaivable.InsufficientElements.asRight
        case Code.SubgroupUnschedulable             => c.downField("subgroupId").as[Group.Id].map(Unwaivable.SubgroupUnschedulable(_))

  // A violation that may be waived, or permitted.
  given Decoder_GroupConstraintViolation_Waivable: Decoder[GroupConstraintViolation.Waivable] =
    Decoder.instance: c =>
      c.as[GroupConstraintViolation].flatMap:
        case w: GroupConstraintViolation.Waivable => w.asRight
        case u                                    => DecodingFailure(s"A ${u.code} violation can't be waived", c.history).asLeft

  given Encoder_Attribution: Encoder[Attribution] =
    Encoder.instance: a =>
      Json.obj(
        "by"     -> a.by.asJson,
        "at"     -> a.at.asJson,
        "reason" -> a.reason.asJson
      )

  given Decoder_Attribution: Decoder[Attribution] =
    Decoder.instance: c =>
      for
        b <- c.downField("by").as[User.Id]
        a <- c.downField("at").as[Timestamp]
        r <- c.downField("reason").as[Option[NonEmptyString]]
      yield Attribution(b, a, r)

  given Encoder_GroupConstraintWaiver: Encoder[GroupConstraintWaiver] =
    Encoder.instance: w =>
      Json.obj(
        "id"        -> w.id.asJson,
        "groupId"   -> w.groupId.asJson,
        "violation" -> (w.violation: GroupConstraintViolation).asJson,
        "granted"   -> w.granted.asJson,
        "revoked"   -> w.revoked.asJson
      )

  given Decoder_GroupConstraintWaiver: Decoder[GroupConstraintWaiver] =
    Decoder.instance: c =>
      for
        id <- c.downField("id").as[GroupConstraintWaiver.Id]
        g  <- c.downField("groupId").as[Group.Id]
        v  <- c.downField("violation").as[GroupConstraintViolation.Waivable]
        a  <- c.downField("granted").as[Attribution]
        r  <- c.downField("revoked").as[Option[Attribution]]
      yield GroupConstraintWaiver(id, g, v, a, r)

  // The GraphQL type is flat: the fields that apply to the status are read
  // and the rest ignored.  Every status but empty requires at least one
  // element.
  given Decoder_GroupProgress: Decoder[GroupProgress] =
    Decoder.instance: c =>
      def required: Decoder.Result[PosInt] =
        c.downField("required").as[PosInt]

      // Empty when not selected.
      def waived: Decoder.Result[List[GroupConstraintWaiver]] =
        c.downField("waived").as[Option[List[GroupConstraintWaiver]]].map(_.orEmpty)

      // Empty when not selected.
      def permitted: Decoder.Result[List[GroupConstraintViolation.Waivable]] =
        c.downField("permitted").as[Option[List[GroupConstraintViolation.Waivable]]].map(_.orEmpty)

      for
        s <- c.downField("status").as[GroupStatus]
        d <- c.downField("completed").as[NonNegInt]
        p <- s match
               case GroupStatus.Empty         =>
                 GroupProgress.Empty.asRight
               case GroupStatus.Pending       =>
                 required.map(GroupProgress.Pending(_))
               case GroupStatus.Ongoing       =>
                 for
                   r  <- required
                   w  <- nullable(c.downField("nextWindow"))(decodeWindow)
                   ws <- waived
                   ps <- permitted
                 yield GroupProgress.Ongoing(d, r, w, ws, ps)
               case GroupStatus.Complete      =>
                 (required, waived, permitted).mapN(GroupProgress.Complete(d, _, _, _))
               case GroupStatus.Unschedulable =>
                 for
                   r  <- required
                   vs <- c.downField("violations").as[List[GroupConstraintViolation]]
                   ns <- NonEmptyList.fromList(vs).toRight(DecodingFailure("An unschedulable group has no violations", c.history))
                   ws <- waived
                   ps <- permitted
                 yield GroupProgress.Unschedulable(d, r, ns, ws, ps)
      yield p

  // The GraphQL type is flat: fields that don't apply to a status are zero,
  // null or empty.  The database stores this encoding (t_group_standing's
  // c_progress, V1471) and serves it as it is, so a change to it needs a
  // migration that marks every group standing tree to store it again.
  given Encoder_GroupProgress: Encoder[GroupProgress] =
    Encoder.instance: p =>
      val (required, nextWindow, violations) =
        p match
          case GroupProgress.Empty                         => (0, None, Nil)
          case GroupProgress.Pending(r)                    => (r.value, None, Nil)
          case GroupProgress.Ongoing(_, r, w, _, _)        => (r.value, w, Nil)
          case GroupProgress.Complete(_, r, _, _)          => (r.value, None, Nil)
          case GroupProgress.Unschedulable(_, r, vs, _, _) => (r.value, None, vs.toList)
      Json.obj(
        "status"     -> p.status.asJson,
        "completed"  -> p.completed.value.asJson,
        "required"   -> required.asJson,
        "nextWindow" -> nextWindow.map(windowJson).asJson,
        "violations" -> violations.asJson,
        "waived"     -> p.waived.asJson,
        "permitted"  -> (p.permitted: List[GroupConstraintViolation]).asJson
      )

  given Encoder_GroupStanding: Encoder[GroupStanding] =
    Encoder.instance: s =>
      Json.obj(
        "status"  -> s.status.asJson,
        "groupId" -> (s match
          case GroupStanding.Viable           => Option.empty[Group.Id]
          case GroupStanding.Complete(g)      => Some(g)
          case GroupStanding.Unschedulable(g) => Some(g)
        ).asJson
      )

  // The deciding group is required unless viable, and absent when viable.
  given Decoder_GroupStanding: Decoder[GroupStanding] =
    Decoder.instance: c =>
      for
        s <- c.downField("status").as[GroupStandingStatus]
        g <- c.downField("groupId").as[Option[Group.Id]]
        r <- (s, g) match
               case (GroupStandingStatus.Viable, None)           => GroupStanding.Viable.asRight
               case (GroupStandingStatus.Complete, Some(id))      => GroupStanding.Complete(id).asRight
               case (GroupStandingStatus.Unschedulable, Some(id)) => GroupStanding.Unschedulable(id).asRight
               case (GroupStandingStatus.Viable, Some(id))       =>
                 DecodingFailure(s"A viable group standing has a deciding group ($id)", c.history).asLeft
               case (_, None)                                     =>
                 DecodingFailure(s"A ${s.tag} group standing has no deciding group", c.history).asLeft
      yield r

object groupprogress extends GroupProgressCodec
