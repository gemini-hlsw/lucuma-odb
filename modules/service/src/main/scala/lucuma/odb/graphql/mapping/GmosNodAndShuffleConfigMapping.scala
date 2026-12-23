// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mapping

import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import grackle.Cursor
import grackle.Result
import io.circe.Encoder as JsonEncoder
import io.circe.Json
import io.circe.syntax.*
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.enums.UseElectronicOffsetting
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.model.mos.MosNodAndShuffle
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.core.model.sequence.gmos.GmosNodAndShuffleConfig
import lucuma.core.util.TimeSpan
import lucuma.odb.json.maskDefinition.given
import lucuma.odb.json.telescopeConfigSpec.query.given
import lucuma.odb.json.time.query.given
import lucuma.odb.sequence.gmos.NodAndShuffleContext

import table.GmosNodAndShuffleConfigTable

/**
 * The nod & shuffle option of the GMOS observing modes.  The table holds the
 * explicit values; the defaults, and so the values in effect, are computed
 * from the preset the observing mode starts with and, for the cycles and the
 * time per position, from the exposure time mode.
 */
trait GmosNodAndShuffleConfigMapping[F[_]] extends GmosNodAndShuffleConfigTable[F]:

  private val ObservingMode: String   = "observingModeType"
  private val StepTime: String        = "stepTime"
  private val TimePerPosition: String = "explicitTimePerPositionValue"
  private val MaskAttached: String    = "maskAttached"
  private val MaskDesign: String      = "maskNodAndShuffle"

  private def positionFields(position: String): List[String] =
    List("OffsetP", "OffsetQ", "GuideState", "OffsetPurpose").map(position + _)

  // What every computed field reads.
  private val Fields: List[String] =
    ObservingMode :: StepTime :: TimePerPosition :: MaskAttached :: MaskDesign :: "explicitUseElectronicOffsetting" :: "explicitShuffleOffset" :: "explicitShuffleCycles" ::
      (positionFields("a") ++ positionFields("b"))

  private def explicitPosition(c: Cursor, position: String): Result[Option[TelescopeConfigSpec]] =
    (
      c.fieldAs[Option[Angle]](s"${position}OffsetP"),
      c.fieldAs[Option[Angle]](s"${position}OffsetQ"),
      c.fieldAs[Option[StepGuideState]](s"${position}GuideState"),
      c.fieldAs[Option[OffsetPurpose]](s"${position}OffsetPurpose")
    ).parMapN: (p, q, guiding, purpose) =>
      (p, q, guiding).mapN((pʹ, qʹ, guidingʹ) => TelescopeConfigSpec(Offset(Offset.P(pʹ), Offset.Q(qʹ)), guidingʹ, purpose))

  private def explicit(c: Cursor): Result[GmosNodAndShuffleConfig] =
    (
      explicitPosition(c, "a"),
      explicitPosition(c, "b"),
      c.fieldAs[Option[Boolean]]("explicitUseElectronicOffsetting").map(_.map(UseElectronicOffsetting(_))),
      c.fieldAs[Option[PosInt]]("explicitShuffleOffset"),
      c.fieldAs[Option[TimeSpan]](TimePerPosition),
      c.fieldAs[Option[PosInt]]("explicitShuffleCycles")
    ).parMapN(GmosNodAndShuffleConfig.apply)

  // The design of the attached mask, empty before a mask is attached, which
  // is always so outside MOS.
  private def maskNodAndShuffle(c: Cursor): Result[Option[MosNodAndShuffle]] =
    (c.fieldAs[Boolean](MaskAttached), c.fieldAs[Option[Json]](MaskDesign)).parTupled.flatMap: (attached, design) =>
      if attached then
        design
          .traverse(json => Result.fromEither(json.as[MosNodAndShuffle].leftMap(_.message)))
          .map(_.getOrElse(MosNodAndShuffle.None).some)
      else Result(none)

  private def context(c: Cursor): Result[NodAndShuffleContext] =
    (c.fieldAs[ObservingModeType](ObservingMode), maskNodAndShuffle(c)).parTupled.flatMap: (mode, mask) =>
      Result.fromOption(
        NodAndShuffleContext.forMode(mode, mask),
        s"The ${mode.tag} observing mode has no nod & shuffle option."
      )

  /**
   * The option's values: for each, the default, and the explicit value or
   * that default.  A position or shuffle offset is empty where the preset has
   * none for the mode's mask, which only happens in MOS.
   *
   * @param stepTime exposure of one whole step, where a time and count
   *                 exposure time mode sets it
   */
  private case class Values(
    config:   GmosNodAndShuffleConfig,
    context:  NodAndShuffleContext,
    stepTime: Option[TimeSpan]
  ):

    // The cycles and the time per position follow from each other and from the
    // step time, which only `resolve` works out.  It has no answer without nod
    // positions or a shuffle offset.
    private def resolved(c: GmosNodAndShuffleConfig): Option[GmosNodAndShuffleConfig.Resolved] =
      c.resolve(context.preset, context.detectorShuffleOffset, context.mask, stepTime).toOption

    private val defaultPositions: Option[(TelescopeConfig, TelescopeConfig)] =
      GmosNodAndShuffleConfig.positions(context.preset, context.mask)

    val defaultTelescopeConfigA: Option[TelescopeConfigSpec] = defaultPositions.map(_._1.toTelescopeConfigSpec)
    val defaultTelescopeConfigB: Option[TelescopeConfigSpec] = defaultPositions.map(_._2.toTelescopeConfigSpec)
    val telescopeConfigA: Option[TelescopeConfigSpec]        = config.explicitTelescopeConfigA.orElse(defaultTelescopeConfigA)
    val telescopeConfigB: Option[TelescopeConfigSpec]        = config.explicitTelescopeConfigB.orElse(defaultTelescopeConfigB)

    val defaultUseElectronicOffsetting: UseElectronicOffsetting =
      (config.telescopeConfigA(context.preset, context.mask), config.telescopeConfigB(context.preset, context.mask))
        .mapN(GmosNodAndShuffleConfig.useElectronicOffsetting)
        .getOrElse(UseElectronicOffsetting(false))

    val useElectronicOffsetting: UseElectronicOffsetting =
      config.explicitUseElectronicOffsetting.getOrElse(defaultUseElectronicOffsetting)

    val defaultShuffleOffset: Option[PosInt] =
      GmosNodAndShuffleConfig.shuffleOffset(context.preset, context.detectorShuffleOffset, context.mask)

    val shuffleOffset: Option[PosInt] =
      config.explicitShuffleOffset.orElse(defaultShuffleOffset)

    val defaultTimePerPosition: TimeSpan =
      GmosNodAndShuffleConfig.DefaultTimePerPosition

    private val unresolvedTimePerPosition: TimeSpan =
      config.explicitTimePerPosition.getOrElse(defaultTimePerPosition)

    private val unresolvedShuffleCycles: PosInt =
      GmosNodAndShuffleConfig.maxCycles(unresolvedTimePerPosition, useElectronicOffsetting)

    val timePerPosition: TimeSpan =
      resolved(config).fold(unresolvedTimePerPosition)(_.timePerPosition)

    val defaultShuffleCycles: PosInt =
      resolved(GmosNodAndShuffleConfig.explicitShuffleCycles.replace(none)(config))
        .fold(unresolvedShuffleCycles)(_.nodAndShuffle.shuffleCycles)

    val shuffleCycles: PosInt =
      config.explicitShuffleCycles.getOrElse(defaultShuffleCycles)

  private def values(c: Cursor): Result[Values] =
    (explicit(c), context(c), c.fieldAs[Option[TimeSpan]](StepTime)).parMapN(Values.apply)

  private def computed[A: JsonEncoder](name: String)(value: Values => A): FieldMapping =
    CursorFieldJson(name, values(_).map(value(_).asJson), Fields)

  // A value that every preset of every mode has (see `NodAndShuffleContext`).
  private def always[A: JsonEncoder](name: String)(value: Values => Option[A]): FieldMapping =
    CursorFieldJson(
      name,
      values(_).flatMap(v => Result.fromOption(value(v), s"The nod & shuffle preset has no $name.").map(_.asJson)),
      Fields
    )

  lazy val GmosNodAndShuffleConfigMapping: ObjectMapping =
    ObjectMapping(GmosNodAndShuffleConfigType)(
      SqlField("observationId", GmosNodAndShuffleConfigTable.ObservationId, key = true, hidden = true),
      SqlField(ObservingMode,   GmosNodAndShuffleConfigTable.ObservingModeType,       hidden = true),
      SqlField(StepTime,        GmosNodAndShuffleConfigTable.StepTime,                hidden = true),
      SqlField(MaskAttached,    GmosNodAndShuffleConfigTable.MaskAttached,            hidden = true),
      SqlField(MaskDesign,      GmosNodAndShuffleConfigTable.MaskNodAndShuffle,       hidden = true),

      SqlField("aOffsetP",       GmosNodAndShuffleConfigTable.A.OffsetP,       hidden = true),
      SqlField("aOffsetQ",       GmosNodAndShuffleConfigTable.A.OffsetQ,       hidden = true),
      SqlField("aGuideState",    GmosNodAndShuffleConfigTable.A.GuideState,    hidden = true),
      SqlField("aOffsetPurpose", GmosNodAndShuffleConfigTable.A.OffsetPurpose, hidden = true),

      SqlField("bOffsetP",       GmosNodAndShuffleConfigTable.B.OffsetP,       hidden = true),
      SqlField("bOffsetQ",       GmosNodAndShuffleConfigTable.B.OffsetQ,       hidden = true),
      SqlField("bGuideState",    GmosNodAndShuffleConfigTable.B.GuideState,    hidden = true),
      SqlField("bOffsetPurpose", GmosNodAndShuffleConfigTable.B.OffsetPurpose, hidden = true),

      always("telescopeConfigA")(_.telescopeConfigA),
      computed("explicitTelescopeConfigA")(_.config.explicitTelescopeConfigA),
      always("defaultTelescopeConfigA")(_.defaultTelescopeConfigA),

      always("telescopeConfigB")(_.telescopeConfigB),
      computed("explicitTelescopeConfigB")(_.config.explicitTelescopeConfigB),
      always("defaultTelescopeConfigB")(_.defaultTelescopeConfigB),

      computed("useElectronicOffsetting")(_.useElectronicOffsetting.value),
      SqlField("explicitUseElectronicOffsetting", GmosNodAndShuffleConfigTable.UseElectronicOffsetting),
      computed("defaultUseElectronicOffsetting")(_.defaultUseElectronicOffsetting.value),

      always("shuffleOffset")(_.shuffleOffset.map(_.value)),
      SqlField("explicitShuffleOffset", GmosNodAndShuffleConfigTable.ShuffleOffset),
      always("defaultShuffleOffset")(_.defaultShuffleOffset.map(_.value)),

      computed("timePerPosition")(_.timePerPosition),
      SqlField(TimePerPosition, GmosNodAndShuffleConfigTable.TimePerPosition, hidden = true),
      computed("explicitTimePerPosition")(_.config.explicitTimePerPosition),
      computed("defaultTimePerPosition")(_.defaultTimePerPosition),

      computed("shuffleCycles")(_.shuffleCycles.value),
      SqlField("explicitShuffleCycles", GmosNodAndShuffleConfigTable.ShuffleCycles),
      computed("defaultShuffleCycles")(_.defaultShuffleCycles.value)
    )
