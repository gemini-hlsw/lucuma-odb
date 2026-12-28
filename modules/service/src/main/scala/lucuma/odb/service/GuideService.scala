// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.Eq
import cats.Order
import cats.Order.*
import cats.data.NonEmptyList
import cats.data.NonEmptySet
import cats.derived.*
import cats.effect.Async
import cats.syntax.all.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.string.NonEmptyString
import fs2.Stream
import grackle.Result
import grackle.ResultT
import grackle.syntax.*
import io.circe.Encoder
import io.circe.Json
import io.circe.generic.semiauto.*
import io.circe.refined.given
import io.circe.syntax.*
import lucuma.ags
import lucuma.ags.*
import lucuma.ags.DefaultAreaBuffer
import lucuma.ags.syntax.*
import lucuma.catalog.clients.GaiaClient
import lucuma.catalog.votable.*
import lucuma.core.enums.AltairMode
import lucuma.core.enums.Band
import lucuma.core.enums.Flamingos2LyotWheel
import lucuma.core.enums.GuideProbe
import lucuma.core.enums.GuideSpeed
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.PortDisposition
import lucuma.core.enums.ScorpioFilter
import lucuma.core.enums.Site
import lucuma.core.enums.TrackType
import lucuma.core.geom.jts.interpreter.given
import lucuma.core.math.Angle
import lucuma.core.math.BrightnessValue
import lucuma.core.math.Coordinates
import lucuma.core.math.ProperMotion
import lucuma.core.math.Wavelength
import lucuma.core.model.AirMassBound
import lucuma.core.model.CompositeTracking
import lucuma.core.model.ConstraintSet
import lucuma.core.model.ElevationRange
import lucuma.core.model.HourAngleBound
import lucuma.core.model.Observation
import lucuma.core.model.PosAngleConstraint
import lucuma.core.model.Program
import lucuma.core.model.SiderealTracking
import lucuma.core.model.SourceProfile
import lucuma.core.model.Target
import lucuma.core.model.Tracking
import lucuma.core.model.User
import lucuma.core.model.probes
import lucuma.core.model.sequence.ExecutionDigest
import lucuma.core.model.sequence.flamingos2.Flamingos2FpuMask
import lucuma.core.model.sequence.ghost.CentralWavelength as GhostCentralWavelength
import lucuma.core.model.sequence.gmos.GmosIfuFpu
import lucuma.core.model.sequence.gnirs.GnirsFpu
import lucuma.core.model.sequence.igrins2.CentralWavelength as Igrins2CentralWavelength
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp
import lucuma.core.util.TimestampInterval
import lucuma.itc.client.ItcConstraintsInput
import lucuma.itc.client.ItcConstraintsInput.*
import lucuma.odb.data.AltairConfiguration
import lucuma.odb.data.ContiguousTimestampMap
import lucuma.odb.data.Md5Hash
import lucuma.odb.data.OdbError
import lucuma.odb.data.OdbErrorExtensions.*
import lucuma.odb.data.PosAngleConstraintMode
import lucuma.odb.graphql.input.SetGuideTargetInput
import lucuma.odb.graphql.mapping.AccessControl
import lucuma.odb.json.all.query.given
import lucuma.odb.json.target
import lucuma.odb.logic.GeneratorError
import lucuma.odb.sequence.data.GeneratorParams
import lucuma.odb.sequence.daytimecal
import lucuma.odb.sequence.exchange
import lucuma.odb.sequence.flamingos2
import lucuma.odb.sequence.ghost
import lucuma.odb.sequence.gmos
import lucuma.odb.sequence.gnirs
import lucuma.odb.sequence.igrins2
import lucuma.odb.sequence.imaging.Variant
import lucuma.odb.sequence.isDayCalibration
import lucuma.odb.sequence.scorpio
import lucuma.odb.sequence.syntax.hash.*
import lucuma.odb.sequence.util.CommitHash
import lucuma.odb.sequence.util.HashBytes
import lucuma.odb.sequence.visitor
import lucuma.odb.service.Services.SuperUserAccess
import lucuma.odb.syntax.instrument.site
import lucuma.odb.syntax.result.*
import lucuma.odb.util.Codecs.*
import monocle.Focus
import monocle.Lens
import org.typelevel.otel4s.Attribute
import org.typelevel.otel4s.trace.Tracer
import skunk.*
import skunk.codec.all.bool
import skunk.implicits.*

import java.security.MessageDigest
import java.time.Duration
import java.time.Instant
import java.time.temporal.ChronoUnit
import scala.annotation.tailrec
import scala.collection.immutable.SortedMap

import Services.Syntax.*

trait GuideService[F[_]] {
  import GuideService.AvailabilityPeriod
  import GuideService.GuideEnvironment

  def getGuideEnvironment(oid: Observation.Id)(using
    NoTransaction[F], SuperUserAccess
  ): F[Result[GuideEnvironment]]

  def getGuideAvailability(pid: Program.Id, oid: Observation.Id, period: TimestampInterval)(using
    NoTransaction[F], SuperUserAccess
  ): F[Result[List[AvailabilityPeriod]]]

  def setGuideTarget(
    checked: AccessControl.CheckedWithId[SetGuideTargetInput, Observation.Id]
  )(using NoTransaction[F]): F[Result[Observation.Id]]

  /** Default, explicit, and effective guide probe for each observation. */
  def getGuideProbes(oids: List[Observation.Id])(using
    NoTransaction[F]
  ): F[Map[Observation.Id, GuideService.GuideProbeSelection]]

  /**
   * The guide star the observation will actually guide on: the one the user selected if there is
   * one, otherwise the one AGS selects. Or why there is none.
   */
  def resolveGuideStar(oid: Observation.Id)(using
    NoTransaction[F], SuperUserAccess
  ): F[Result[GuideService.GuideStarResolution]]

  /**
   * As `resolveGuideStar`, but against a sequence the caller has already generated, so that the
   * generator does not run a second time.
   */
  def resolveGuideStar(oid: Observation.Id, generatorInfo: GuideService.GeneratorInfo)(using
    NoTransaction[F], SuperUserAccess
  ): F[Result[GuideService.GuideStarResolution]]

  /**
   * As `resolveGuideStar`, but from the observation's parameters alone, before any sequence has
   * been generated. Behind Altair the sequence is sized from the star, so this is the only
   * resolution available until one has been picked.
   */
  def resolveGuideStar(oid: Observation.Id, params: GeneratorParams)(using
    NoTransaction[F], SuperUserAccess
  ): F[Result[GuideService.GuideStarResolution]]
}

object GuideService {
  // if any science target or guide star candidate moves more than this many milliarcseconds,
  // we consider it to potentially invalidate the availability.
  val invalidThreshold = Angle.milliarcseconds.reverseGet(100)

  // The longest availability period we will calculate.
  val maxAvailabilityPeriodDays = 200L
  val maxAvailabilityPeriod = TimeSpan.unsafeFromDuration(Duration.ofDays(maxAvailabilityPeriodDays))

  /**
   * The visit length the Altair guide star pick assumes for an observation that has none of its
   * own. The pick barely depends on the duration -- only through the average parallactic angle --
   * and the verification against the generated sequence corrects it.
   */
  val NominalAltairVisitDuration: TimeSpan = TimeSpan.unsafeFromDuration(Duration.ofHours(1))

  given Order[Angle] = Angle.AngleOrder


  case class GuideTarget(probe: GuideProbe, target: Target)

  object GuideTarget {
    given Encoder[GuideTarget] =
      Encoder.instance { gt =>
        Json.obj(
          "probe"         -> gt.probe.asJson,
          "name"          -> gt.target.name.asJson,
          "sourceProfile" -> gt.target.sourceProfile.asJson,
          "sidereal"      -> Json.Null, // one of these will be replaced
          "nonsidereal"   -> Json.Null, // one of these will be replaced
          target.query.siderealOrNonJson(gt.target)
        )
      }
  }

  case class GuideEnvironment(posAngle: Angle, guideTargets: List[GuideTarget])

  object GuideEnvironment {
    given Encoder[GuideEnvironment] = deriveEncoder

    val posAngle: Lens[GuideEnvironment, Angle] =
      Focus[GuideEnvironment](_.posAngle)

    val guideTargets: Lens[GuideEnvironment, List[GuideTarget]] =
      Focus[GuideEnvironment](_.guideTargets)
  }

  case class AvailabilityPeriod(
    period:    TimestampInterval,
    posAngles: List[Angle]
  )

  object AvailabilityPeriod {
    def apply(start: Timestamp, end: Timestamp, posAngles: List[Angle]): AvailabilityPeriod =
      AvailabilityPeriod(TimestampInterval.between(start, end), posAngles)

    def fromTuple(tuple: (TimestampInterval, List[Angle])): AvailabilityPeriod =
      AvailabilityPeriod(tuple._1, tuple._2)

    given Encoder[AvailabilityPeriod] =
      Encoder.instance { ap =>
        Json.obj(
          "start"     -> ap.period.start.asJson,
          "end"       -> ap.period.end.asJson,
          "posAngles" -> ap.posAngles.asJson
        )
      }
  }

  case class GuideProbeSelection(
    default:  Option[GuideProbe],
    explicit: Option[GuideProbe]
  ):
    def effective: Option[GuideProbe] = explicit.orElse(default)

  /**
   * The guide star an observation will guide on, AGS-selected or user-selected, with what Altair
   * needs from it: how far off axis it is and how bright.
   */
  case class ResolvedGuideStar(
    guideStarId: GuideStarId,
    separation:  Angle,
    rBrightness: Option[BrightnessValue]
  ) derives Eq

  /** The outcome of resolving an observation's guide star. */
  enum GuideStarResolution derives Eq:
    /** The star the observation will guide on. */
    case Resolved(guideStar: ResolvedGuideStar)
    /** The observation does not guide (a calibration role without guiding). */
    case NotGuided
    /** AGS found no usable candidate. */
    case NoUsableStar
    /** The user-selected star is not usable with the present parameters. */
    case SelectedStarUnusable(selection: GuideStarId)

    def star: Option[ResolvedGuideStar] =
      this match
        case Resolved(guideStar = s)             => s.some
        case NotGuided                           => none
        case NoUsableStar                        => none
        case SelectedStarUnusable(selection = _) => none

  /** The outcome of a guide star lookup: the environment plus the star it was built from. */
  private case class GuideStarSelection(
    environment:     GuideEnvironment,
    candidate:       GuideStarCandidate,
    baseCoordinates: Coordinates
  ):
    def resolved: ResolvedGuideStar =
      ResolvedGuideStar(
        candidate.id,
        baseCoordinates.angularDistance(candidate.tracking.baseCoordinates),
        candidate.rBrightness
      )

  /**
   * The asterism's targets as guide star candidates: the probes that guide on axis can guide on
   * them. A non-sidereal target is a fixed candidate at its position then, or none without one; an
   * opportunity target has no position and is never one.
   */
  def observationTargetCandidates(
    asterism:      List[(Target.Id, Target)],
    coordinatesOf: Target.Id => Option[Coordinates]
  ): List[(Target, GuideStarCandidate)] =
    asterism.flatMap: (targetId, target) =>
      val tracking: Option[SiderealTracking] =
        Target.sidereal
          .getOption(target)
          .map(_.tracking)
          .orElse:
            Target.nonsidereal.getOption(target).flatMap(_ => coordinatesOf(targetId).map(SiderealTracking.const))
      tracking.map: t =>
        (target, GuideStarCandidate.observationTarget(targetId, t, target.sourceProfile))

  /** The observation target candidates for a probe: only the probes that guide on axis use them. */
  private def observationTargetCandidatesFor(
    probe:         GuideProbe,
    asterism:      List[(Target.Id, Target)],
    coordinatesOf: Target.Id => Option[Coordinates]
  ): List[(Target, GuideStarCandidate)] =
    if probe.guidesOnAxis then observationTargetCandidates(asterism, coordinatesOf) else Nil

  /** Each science target's position at an instant, from a tracking snapshot. */
  private def coordinatesAt(
    asterismTracking: NonEmptyList[(Target.Id, Tracking)],
    instant:          Instant
  ): Target.Id => Option[Coordinates] =
    val trackingById: Map[Target.Id, Tracking] = asterismTracking.toList.toMap
    targetId => trackingById.get(targetId).flatMap(_.at(instant))

  /** The brightnesses an observation target has as a guide star candidate, wherever it is. */
  private def observationTargetBrightnesses(targetId: Target.Id, sourceProfile: SourceProfile): SortedMap[Band, BrightnessValue] =
    GuideStarCandidate.observationTarget(targetId, SiderealTracking.const(Coordinates.Zero), sourceProfile).brightnesses

  /**
   * The observation target candidates an observation target selection picks. An id-less selection
   * is ambiguous with more than one science target, whether or not each has a position.
   */
  private def selectObservationTargetCandidates(
    oid:            Observation.Id,
    selection:      GuideStarId,
    scienceTargets: Int,
    candidates:     List[(Target, GuideStarCandidate)]
  ): Result[List[(Target, GuideStarCandidate)]] =
    if selection.observationTargetId.isEmpty && candidates.nonEmpty && scienceTargets > 1 then
      generalError(ambiguousObservationTargetMessage(oid)).asFailure
    else candidates.filter((_, candidate) => selection.selects(candidate.id)).success

  private def generalError(error: String): OdbError =
    OdbError.GuideEnvironmentError(error.some)
  private def generatorError(error: OdbError): OdbError =
    OdbError.GuideEnvironmentError(error.message.some)
  private def gaiaError(error:String): OdbError =
    OdbError.GuideEnvironmentError(s"Error calling Gaia: $error".some)
  private def guideStarNameError(name: String): OdbError =
    OdbError.InvalidArgument(s"Invalid guide target name '$name'".some)

  /** A catalog star from its name. Gaia DR3 is the only catalog accepted for now. */
  def catalogGuideStarId(name: NonEmptyString): Result[GuideStarId] =
    GuideStarName
      .from(name.value)
      .toOption
      .flatMap(GuideStarId.fromCatalogName)
      .toResult(guideStarNameError(name.value).asProblem)

  def selectedStarUnusableMessage(selection: GuideStarId): String =
    val star: String =
      selection match
        case GuideStarId.GaiaDr3(sourceId = _)            =>
          s"The selected guide star ${selection.catalogName.foldMap(_.value.value)}"
        case GuideStarId.ObservationTarget(targetId = id) =>
          s"The observation target${id.foldMap(targetId => s" $targetId")} selected as guide star"
    s"$star is not usable; select another guide star or return to automatic selection."

  def ambiguousObservationTargetMessage(oid: Observation.Id): String =
    s"Observation $oid has more than one science target; select the one to guide on by its target id."

  /**
   * The guide star selected by hand, from its stored form: a catalog name, or the observation
   * target flag with an optional target id. None is automatic selection.
   */
  def guideStarSelection(
    catalogName:         Option[GuideStarName],
    observationTarget:   Boolean,
    observationTargetId: Option[Target.Id]
  ): Option[GuideStarId] =
    catalogName
      .flatMap(GuideStarId.fromCatalogName)
      .orElse(Option.when(observationTarget)(GuideStarId.ObservationTarget(observationTargetId)))

  case class ObservationInfo(
    id:                  Observation.Id,
    programId:           Program.Id,
    constraints:         ConstraintSet,
    posAngleConstraint:  PosAngleConstraint,
    explicitBase:        Option[Coordinates],
    optObsTime:          Option[Timestamp],
    optObsDuration:      Option[TimeSpan],
    guideStarSelection:  Option[GuideStarId],
    explicitGuideProbe:  Option[GuideProbe],
    altair:              Option[AltairConfiguration]
  ) {
    def obsTime: Result[Timestamp] =
      optObsTime.toResult(generalError(s"Observation time not set for observation $id.").asProblem)

    def obsDuration: Result[TimeSpan] =
      optObsDuration.toResult(generalError(s"Observation duration not set for observation $id.").asProblem)

    private val AllAngles =
      NonEmptyList.fromListUnsafe(
        (0 until 360 by 10).map(a => Angle.fromDoubleDegrees(a.toDouble)).toList
      )

    def isUnguided: Boolean =
      explicitGuideProbe.exists(_.isUnguided)

    val availabilityAngles: NonEmptyList[Angle] =
      posAngleConstraint match
        case PosAngleConstraint.Fixed(a)               => NonEmptyList.of(a)
        case PosAngleConstraint.AllowFlip(a)           => NonEmptyList.of(a, a.flip)
        case PosAngleConstraint.ParallacticOverride(a) => NonEmptyList.of(a)
        case PosAngleConstraint.AverageParallactic     => AllAngles
        case PosAngleConstraint.Unbounded              => AllAngles

    // Altair fixes the guide probe and changes the brightness limits, so every part of the
    // configuration can change which stars are usable.
    private def updateWithAltair(md5: MessageDigest): Unit = {
      md5.update(altair.map(_.mode.tag).hashBytes)
      md5.update(altair.flatMap(_.explicitFieldLens).map(_.tag).hashBytes)
      md5.update(altair.map(_.cassRotator.tag).hashBytes)
      md5.update(altair.map(_.ndFilter.tag).hashBytes)
    }

    // Behind Altair the science targets are guide star candidates, so their brightnesses matter.
    private def updateWithObservationTargetBrightnesses(md5: MessageDigest, targets: SearchTargets): Unit =
      targets.asterism
        .map: (targetId, target) =>
          observationTargetBrightnesses(targetId, target.sourceProfile).toList
            .map((band, value) => s"${band.tag}=${value.value.value.bigDecimal.stripTrailingZeros.toPlainString}")
            .sorted
            .mkString(",")
        .sorted
        .foreach(brightnesses => md5.update(brightnesses.hashBytes))

    /**
     * Settings only: never the generated sequence, which shrinks as steps execute, nor the ITC.
     * No time or duration, as availability spans a period; the code version, as it caches results.
     */
    def availabilityHash(settings: Md5Hash, targets: SearchTargets, commitHash: CommitHash): Md5Hash = {
      val md5 = MessageDigest.getInstance("MD5")

      md5.update(settings.toByteArray)
      md5.update(explicitGuideProbe.map(_.tag).hashBytes)
      updateWithAltair(md5)
      if altair.isDefined then updateWithObservationTargetBrightnesses(md5, targets)
      targets.update(md5)

      given HashBytes[ItcConstraintsInput] = HashBytes.forJsonEncoder
      md5.update(constraints.toInput.hashBytes)

      given Encoder[Coordinates] = deriveEncoder
      md5.update(HashBytes.forJsonEncoder[Option[Coordinates]].hashBytes(explicitBase))

      // For our purposes, we don't care about the actual PosAngleConstraint, just what
      // angles we need to check.
      given HashBytes[NonEmptyList[Angle]] = HashBytes.forJsonEncoder
      md5.update(availabilityAngles.hashBytes)

      md5.update(commitHash.hashBytes)

      Md5Hash.unsafeFromByteArray(md5.digest())
    }
  }

  /** The targets the guide star search places the field around, as they are defined. */
  case class SearchTargets(
    asterism:    List[(Target.Id, Target)],
    blindOffset: Option[SiderealTracking]
  ) {
    def trackType: TrackType =
      trackTypeOf(asterism.exists((_, target) => Target.nonsidereal.getOption(target).isDefined))

    def blindOffsetAt(instant: Instant): Option[Coordinates] =
      blindOffset.flatMap(_.at(instant))

    // Positions only, in a fixed order: neither the target that holds them nor its catalog link
    // moves the field.
    def update(md5: MessageDigest): Unit = {
      asterism.map((_, target) => position(target).noSpaces).sorted.foreach(json => md5.update(json.hashBytes))
      md5.update(blindOffset.map(target.transport.siderealTrackingEncoder(_).noSpaces).hashBytes)
    }

    private def position(t: Target): Json =
      import lucuma.odb.json.region.transport.given
      t match
        case s: Target.Sidereal    => target.transport.siderealTrackingEncoder(s.tracking)
        case n: Target.Nonsidereal => target.transport.nonsiderealDefinitionEncoder(n)
        case o: Target.Opportunity => o.region.asJson
  }

  def trackTypeOf(hasNonsidereal: Boolean): TrackType =
    if hasNonsidereal then TrackType.Nonsidereal else TrackType.Sidereal

  // Field by field, so the stored hash depends on this encoding alone and not on how lucuma-ags
  // renders its case classes. A new AgsParams field must be added here.
  private given HashBytes[AgsParams] with
    def hashBytes(a: AgsParams): Array[Byte] =
      def tag(s: String): Array[Byte] = s.hashBytes
      def either[A: HashBytes, B: HashBytes](e: Either[A, B]): Array[Byte] =
        e.fold(l => Array.concat(tag("L"), l.hashBytes), r => Array.concat(tag("R"), r.hashBytes))
      def f2Mask(m: Flamingos2FpuMask): Array[Byte] =
        m match
          case Flamingos2FpuMask.Imaging       => tag("imaging")
          case Flamingos2FpuMask.Builtin(fpu)  => Array.concat(tag("builtin"), fpu.hashBytes)
          case Flamingos2FpuMask.Custom(md, w) =>
            val mask = md match
              case lucuma.core.model.ToBeDefined => tag("tbd")
              case lucuma.core.model.Defined(id) => id.hashBytes
            Array.concat(tag("custom"), mask, w.hashBytes)
      val common = Array.concat(a.probe.hashBytes, a.altair.hashBytes)
      val fields = a match
        case AgsParams.GmosImaging(port, _)                          => Array.concat(tag("gmosImaging"), port.hashBytes)
        case AgsParams.GmosIfu(fpu, port, _)                         => Array.concat(tag("gmosIfu"), either(fpu.fold(_.asLeft, _.asRight)), port.hashBytes)
        case AgsParams.GmosLongSlit(fpu, port, _)                    => Array.concat(tag("gmosLongSlit"), either(fpu), port.hashBytes)
        case AgsParams.GmosMos(site, port, _)                        => Array.concat(tag("gmosMos"), site.hashBytes, port.hashBytes)
        case AgsParams.Flamingos2LongSlit(lyot, fpu, port, _)        => Array.concat(tag("f2LongSlit"), lyot.hashBytes, f2Mask(fpu), port.hashBytes)
        case AgsParams.Flamingos2Imaging(lyot, port, _)              => Array.concat(tag("f2Imaging"), lyot.hashBytes, port.hashBytes)
        case AgsParams.Flamingos2Mos(lyot, port, _)                  => Array.concat(tag("f2Mos"), lyot.hashBytes, port.hashBytes)
        case AgsParams.Igrins2LongSlit(port, _)                      => Array.concat(tag("igrins2LongSlit"), port.hashBytes)
        case AgsParams.ScorpioLongSlit(fpu, port, _)                 => Array.concat(tag("scorpioLongSlit"), fpu.hashBytes, port.hashBytes)
        case AgsParams.ScorpioImaging(port, _)                       => Array.concat(tag("scorpioImaging"), port.hashBytes)
        case AgsParams.GnirsLongSlit(fpu, camera, prism, port, _, _) => Array.concat(tag("gnirsLongSlit"), fpu.hashBytes, camera.hashBytes, prism.hashBytes, port.hashBytes)
        case AgsParams.GnirsImaging(camera, filter, port, _, _)      => Array.concat(tag("gnirsImaging"), camera.hashBytes, filter.hashBytes, port.hashBytes)
        case AgsParams.GnirsIfu(ifu, port, _, _)                     => Array.concat(tag("gnirsIfu"), ifu.hashBytes, port.hashBytes)
        case AgsParams.GhostIfu(port, _)                             => Array.concat(tag("ghostIfu"), port.hashBytes)
        case AgsParams.Visitor(ags, fov, port, _)                    => Array.concat(tag("visitor"), ags.hashBytes, fov.hashBytes, port.hashBytes)
      Array.concat(fields, common)

  /** What the guide star search reads of the observing mode, so what guide availability is keyed on. */
  case class SearchSettings(params: GeneratorParams) {
    val (site: Site, observingModeType: ObservingModeType, agsWavelength: Wavelength) =
      params.observingMode match
        case c: daytimecal.Config                             =>
          // Daytime calibrations are taken with the dome closed, AGS is skipped
          (c.instrument.site, ObservingModeType.DaytimeCalibration, Wavelength.Min)
        case c: exchange.Config                               =>
          // Exchange observations are not supported by AGS.  No guide probe is
          // defined for exchange modes, so `agsParamsFor` is always empty and
          // these placeholder values are never used for catalog queries.
          (Site.GN, c.mode, Wavelength.Min)
        case mode: flamingos2.longslit.Config                 =>
          (Site.GS, ObservingModeType.Flamingos2LongSlit, mode.filter.wavelength)
        case mode: flamingos2.mos.Config                      =>
          (Site.GS, ObservingModeType.Flamingos2Mos, mode.filter.wavelength)
        case flamingos2.imaging.Config(filters = filters) =>
          (Site.GS, ObservingModeType.Flamingos2Imaging, filters.map(_.filter.wavelength).maximum)
        case mode: ghost.ifu.Config                           =>
          (Site.GS, ObservingModeType.GhostIfu, GhostCentralWavelength)
        case gmos.imaging.Config.GmosNorth(filters = filters) =>
          (Site.GN, ObservingModeType.GmosNorthImaging, filters.map(_.filter.wavelength).maximum)
        case mode: gmos.longslit.Config.GmosNorth             =>
          (Site.GN, ObservingModeType.GmosNorthLongSlit, mode.centralWavelength)
        case gmos.imaging.Config.GmosSouth(filters = filters) =>
          (Site.GS, ObservingModeType.GmosSouthImaging, filters.map(_.filter.wavelength).maximum)
        case mode: gmos.longslit.Config.GmosSouth             =>
          (Site.GS, ObservingModeType.GmosSouthLongSlit, mode.centralWavelength)
        case mode: gmos.mos.Config.GmosNorth                  =>
          (Site.GN, ObservingModeType.GmosNorthMos, mode.centralWavelength)
        case mode: gmos.mos.Config.GmosSouth                  =>
          (Site.GS, ObservingModeType.GmosSouthMos, mode.centralWavelength)
        case mode: gmos.ifu.Config.GmosNorth                  =>
          (Site.GN, ObservingModeType.GmosNorthIfu, mode.centralWavelength)
        case mode: gmos.ifu.Config.GmosSouth                  =>
          (Site.GS, ObservingModeType.GmosSouthIfu, mode.centralWavelength)
        case gnirs.imaging.Config(filters = filters)          =>
          (Site.GN, ObservingModeType.GnirsImaging, filters.map(_.filter.centralWavelength).maximum)
        case mode: gnirs.spectroscopy.Config                  =>
          val tpe = mode.fpu match
            case _: GnirsFpu.Spectroscopy.Slit => ObservingModeType.GnirsLongSlit
            case _: GnirsFpu.Spectroscopy.Ifu  => ObservingModeType.GnirsIfu
          (Site.GN, tpe, mode.filter.centralWavelength)
        case _: igrins2.longslit.Config                       =>
          (Site.GN, ObservingModeType.Igrins2LongSlit, Igrins2CentralWavelength)
        case _: scorpio.longslit.Config                       =>
          (Site.GS, ObservingModeType.ScorpioLongSlit, ScorpioFilter.R.wavelength)
        case _: scorpio.imaging.Config                        =>
          (Site.GS, ObservingModeType.ScorpioImaging, ScorpioFilter.R.wavelength)
        case visitor.Config(mode, wavelength, _, _, _, _)        =>
          (mode.instrument.site, mode, wavelength)

    def hash(obsInfo: ObservationInfo, targets: SearchTargets): Md5Hash = {
      val md5 = MessageDigest.getInstance("MD5")
      md5.update(agsParamsFor(targets.trackType, obsInfo.explicitGuideProbe, obsInfo.altair).hashBytes)
      md5.update(agsWavelength.hashBytes)
      md5.update(offsetDefinition)
      Md5Hash.unsafeFromByteArray(md5.digest())
    }

    // The offsets as defined, not as generated: imaging positions follow the exposure count.
    // Exposures per offset only regroups the exposures over those same defined positions,
    // so like the exposure count it is left out.  Changing it should not discard the cached
    // guide availability.
    private def imagingOffsetDefinition(variant: Variant): Array[Byte] =
      Variant.exposuresPerOffset.replace(PosInt.MinValue)(variant)
        .fold[Variant](
          g => g.copy(pattern = g.pattern.withoutExposuresPerOffset),
          i => i.copy(pattern = i.pattern.withoutExposuresPerOffset),
          identity
        )
        .hashBytes

    private def offsetDefinition: Array[Byte] =
      params.observingMode match
        case _: daytimecal.Config              => Array.emptyByteArray
        case _: exchange.Config                => Array.emptyByteArray
        case c: flamingos2.imaging.Config      => imagingOffsetDefinition(c.variant)
        case c: flamingos2.longslit.Config     => c.telescopeConfigs.hashBytes
        case c: flamingos2.mos.Config          => c.telescopeConfigs.hashBytes
        case c: ghost.ifu.Config               => c.skyPosition.hashBytes
        case c: gmos.imaging.Config.GmosNorth  => imagingOffsetDefinition(c.variant)
        case c: gmos.imaging.Config.GmosSouth  => imagingOffsetDefinition(c.variant)
        case c: gmos.longslit.Config.GmosNorth => c.telescopeConfigs.hashBytes
        case c: gmos.longslit.Config.GmosSouth => c.telescopeConfigs.hashBytes
        case c: gmos.mos.Config.GmosNorth      => c.telescopeConfigs.hashBytes
        case c: gmos.mos.Config.GmosSouth      => c.telescopeConfigs.hashBytes
        case c: gmos.ifu.Config.GmosNorth      => c.telescopeConfigs.hashBytes
        case c: gmos.ifu.Config.GmosSouth      => c.telescopeConfigs.hashBytes
        case c: gnirs.imaging.Config           => imagingOffsetDefinition(c.variant)
        case c: gnirs.spectroscopy.Config      => c.telescopeConfigs.hashBytes
        case c: igrins2.longslit.Config        => c.steps.hashBytes
        case c: scorpio.longslit.Config        => c.steps.hashBytes
        case c: scorpio.imaging.Config         => c.offsetHashBytes
        case _: visitor.Config                 => Array.emptyByteArray

    // The AOWFS guides only behind Altair; every other probe and mode combination is decided by
    // core's `guidedBy`, shared with Explore.
    private def gnirsGuidedBy[A <: AgsParams & PwfsSupport[A] & AgsParams.AltairSupport[A]](
      gnirsParams: A,
      probe:       GuideProbe,
      altairMode:  Option[AltairMode]
    ): Option[AgsParams] =
      Option.unless(probe === GuideProbe.AltairAOWFS && altairMode.isEmpty):
        gnirsParams.guidedBy(probe.some, altairMode)

    // Nod & shuffle guides with the GMOS OIWFS only.
    private val nodAndShuffle: Boolean =
      params.observingMode match
        case gmos.longslit.Config.GmosNorth(nodAndShuffle = option) => option.isDefined
        case gmos.longslit.Config.GmosSouth(nodAndShuffle = option) => option.isDefined
        case gmos.ifu.Config.GmosSouth(nodAndShuffle = option)      => option.isDefined
        case gmos.mos.Config.GmosNorth(nodAndShuffle = option)      => option.isDefined
        case gmos.mos.Config.GmosSouth(nodAndShuffle = option)      => option.isDefined
        case _                                                      => false

    def agsParamsFor(
      trackType:     TrackType,
      explicitProbe: Option[GuideProbe],
      altair:        Option[AltairConfiguration]
    ): Option[AgsParams] =
      val altairMode: Option[AltairMode] = altair.map(_.mode)
      explicitProbe
        .orElse(probes.defaultGuideProbe(observingModeType, trackType, altairMode, nodAndShuffle))
        // An explicit probe may predate turning nod & shuffle on.
        .filter(probe => !nodAndShuffle || probes.isProbeAllowed(observingModeType, probe, altairMode, nodAndShuffle))
        .flatMap: probe =>
          (params.observingMode, probe, altairMode) match
            case (gnirs.spectroscopy.Config(fpu = GnirsFpu.Spectroscopy.Slit(fpu), prism = prism, camera = camera), _, _) =>
              gnirsGuidedBy(AgsParams.GnirsLongSlit(fpu, camera, prism, PortDisposition.Bottom), probe, altairMode)
            case (gnirs.spectroscopy.Config(fpu = GnirsFpu.Spectroscopy.Ifu(ifu)), _, _)                              =>
              gnirsGuidedBy(AgsParams.GnirsIfu(ifu, PortDisposition.Bottom), probe, altairMode)
            case (gnirs.imaging.Config(camera = camera, filters = filters), _, _)                                    =>
              gnirsGuidedBy(AgsParams.GnirsImaging(camera, AgsParams.GnirsImaging.representativeFilter(filters.map(_.filter)), PortDisposition.Bottom), probe, altairMode)
            case (gmos.longslit.Config.GmosNorth(fpu = fpu), GuideProbe.GmosOIWFS, _)                           =>
              AgsParams.GmosLongSlit(fpu.asLeft, PortDisposition.Side).some
            case (gmos.longslit.Config.GmosNorth(fpu = fpu), GuideProbe.PWFS1, _)                               =>
              AgsParams.GmosLongSlit(fpu.asLeft, PortDisposition.Side).withPWFS1.some
            case (gmos.longslit.Config.GmosNorth(fpu = fpu), GuideProbe.PWFS2, _)                               =>
              AgsParams.GmosLongSlit(fpu.asLeft, PortDisposition.Side).withPWFS2.some
            case (gmos.longslit.Config.GmosSouth(fpu = fpu), GuideProbe.GmosOIWFS, _)                           =>
              AgsParams.GmosLongSlit(fpu.asRight, PortDisposition.Side).some
            case (gmos.longslit.Config.GmosSouth(fpu = fpu), GuideProbe.PWFS1, _)                               =>
              AgsParams.GmosLongSlit(fpu.asRight, PortDisposition.Side).withPWFS1.some
            case (gmos.longslit.Config.GmosSouth(fpu = fpu), GuideProbe.PWFS2, _)                               =>
              AgsParams.GmosLongSlit(fpu.asRight, PortDisposition.Side).withPWFS2.some
            case (_: flamingos2.imaging.Config, GuideProbe.Flamingos2OIWFS, _)                                  =>
              AgsParams.Flamingos2Imaging(Flamingos2LyotWheel.F16, PortDisposition.Side).some
            case (_: flamingos2.imaging.Config, GuideProbe.PWFS1, _)                                            =>
              AgsParams.Flamingos2Imaging(Flamingos2LyotWheel.F16, PortDisposition.Side).withPWFS1.some
            case (_: flamingos2.imaging.Config, GuideProbe.PWFS2, _)                                            =>
              AgsParams.Flamingos2Imaging(Flamingos2LyotWheel.F16, PortDisposition.Side).withPWFS2.some
            case (flamingos2.longslit.Config(fpu = fpu), GuideProbe.Flamingos2OIWFS, _)                         =>
              AgsParams.Flamingos2LongSlit(Flamingos2LyotWheel.F16, Flamingos2FpuMask.Builtin(fpu), PortDisposition.Side).some
            case (flamingos2.longslit.Config(fpu = fpu), GuideProbe.PWFS1, _)                                   =>
              AgsParams.Flamingos2LongSlit(Flamingos2LyotWheel.F16, Flamingos2FpuMask.Builtin(fpu), PortDisposition.Side).withPWFS1.some
            case (flamingos2.longslit.Config(fpu = fpu), GuideProbe.PWFS2, _)                                   =>
              AgsParams.Flamingos2LongSlit(Flamingos2LyotWheel.F16, Flamingos2FpuMask.Builtin(fpu), PortDisposition.Side).withPWFS2.some
            case (_: flamingos2.mos.Config, GuideProbe.Flamingos2OIWFS, _)                                      =>
              AgsParams.Flamingos2Mos(Flamingos2LyotWheel.F16, PortDisposition.Side).some
            case (_: flamingos2.mos.Config, GuideProbe.PWFS1, _)                                                =>
              AgsParams.Flamingos2Mos(Flamingos2LyotWheel.F16, PortDisposition.Side).withPWFS1.some
            case (_: flamingos2.mos.Config, GuideProbe.PWFS2, _)                                                =>
              AgsParams.Flamingos2Mos(Flamingos2LyotWheel.F16, PortDisposition.Side).withPWFS2.some
            case (_: gmos.imaging.Config.GmosNorth | _: gmos.imaging.Config.GmosSouth, GuideProbe.GmosOIWFS, _) =>
              AgsParams.GmosImaging(PortDisposition.Side).some
            case (_: gmos.imaging.Config.GmosNorth | _: gmos.imaging.Config.GmosSouth, GuideProbe.PWFS1, _)     =>
              AgsParams.GmosImaging(PortDisposition.Side).withPWFS1.some
            case (_: gmos.imaging.Config.GmosNorth | _: gmos.imaging.Config.GmosSouth, GuideProbe.PWFS2, _)     =>
              AgsParams.GmosImaging(PortDisposition.Side).withPWFS2.some
            case (_: gmos.mos.Config.GmosNorth, GuideProbe.GmosOIWFS, _)                                        =>
              AgsParams.GmosMos(Site.GN, PortDisposition.Side).some
            case (_: gmos.mos.Config.GmosNorth, GuideProbe.PWFS1, _)                                            =>
              AgsParams.GmosMos(Site.GN, PortDisposition.Side).withPWFS1.some
            case (_: gmos.mos.Config.GmosNorth, GuideProbe.PWFS2, _)                                            =>
              AgsParams.GmosMos(Site.GN, PortDisposition.Side).withPWFS2.some
            case (_: gmos.mos.Config.GmosSouth, GuideProbe.GmosOIWFS, _)                                        =>
              AgsParams.GmosMos(Site.GS, PortDisposition.Side).some
            case (_: gmos.mos.Config.GmosSouth, GuideProbe.PWFS1, _)                                            =>
              AgsParams.GmosMos(Site.GS, PortDisposition.Side).withPWFS1.some
            case (_: gmos.mos.Config.GmosSouth, GuideProbe.PWFS2, _)                                            =>
              AgsParams.GmosMos(Site.GS, PortDisposition.Side).withPWFS2.some
            case (gmos.ifu.Config.GmosNorth(fpu = fpu), GuideProbe.GmosOIWFS, _)                                =>
              AgsParams.GmosIfu(GmosIfuFpu.North(fpu), PortDisposition.Side).some
            case (gmos.ifu.Config.GmosNorth(fpu = fpu), GuideProbe.PWFS1, _)                                    =>
              AgsParams.GmosIfu(GmosIfuFpu.North(fpu), PortDisposition.Side).withPWFS1.some
            case (gmos.ifu.Config.GmosNorth(fpu = fpu), GuideProbe.PWFS2, _)                                    =>
              AgsParams.GmosIfu(GmosIfuFpu.North(fpu), PortDisposition.Side).withPWFS2.some
            case (gmos.ifu.Config.GmosSouth(fpu = fpu), GuideProbe.GmosOIWFS, _)                                =>
              AgsParams.GmosIfu(GmosIfuFpu.South(fpu), PortDisposition.Side).some
            case (gmos.ifu.Config.GmosSouth(fpu = fpu), GuideProbe.PWFS1, _)                                    =>
              AgsParams.GmosIfu(GmosIfuFpu.South(fpu), PortDisposition.Side).withPWFS1.some
            case (gmos.ifu.Config.GmosSouth(fpu = fpu), GuideProbe.PWFS2, _)                                    =>
              AgsParams.GmosIfu(GmosIfuFpu.South(fpu), PortDisposition.Side).withPWFS2.some
            case (_: igrins2.longslit.Config, GuideProbe.PWFS2, _)                                              =>
              AgsParams.Igrins2LongSlit(PortDisposition.Bottom).withPWFS2.some
            case (_: igrins2.longslit.Config, GuideProbe.PWFS1, _)                                              =>
              AgsParams.Igrins2LongSlit(PortDisposition.Bottom).withPWFS1.some
            case (_: ghost.ifu.Config, GuideProbe.PWFS2, _)                                                     =>
              AgsParams.GhostIfu(PortDisposition.Bottom).withPWFS2.some
            case (_: ghost.ifu.Config, GuideProbe.PWFS1, _)                                                     =>
              AgsParams.GhostIfu(PortDisposition.Bottom).withPWFS1.some
            case (scorpio.longslit.Config(fpu = fpu), GuideProbe.PWFS2, _)                                     =>
              AgsParams.ScorpioLongSlit(fpu, PortDisposition.Side).withPWFS2.some
            case (scorpio.longslit.Config(fpu = fpu), GuideProbe.PWFS1, _)                                     =>
              AgsParams.ScorpioLongSlit(fpu, PortDisposition.Side).withPWFS1.some
            case (_: scorpio.imaging.Config, GuideProbe.PWFS2, _)                                               =>
              AgsParams.ScorpioImaging(PortDisposition.Side).withPWFS2.some
            case (_: scorpio.imaging.Config, GuideProbe.PWFS1, _)                                               =>
              AgsParams.ScorpioImaging(PortDisposition.Side).withPWFS1.some
            case (c: visitor.Config, GuideProbe.PWFS2, _)                                                       =>
              AgsParams.Visitor(c.agsDiameter, c.scienceFovDiameter, PortDisposition.Bottom).withPWFS2.some
            case (c: visitor.Config, GuideProbe.PWFS1, _)                                                       =>
              AgsParams.Visitor(c.agsDiameter, c.scienceFovDiameter, PortDisposition.Bottom).withPWFS1.some
            case _                                                                                              =>
              none
  }

  /**
   * What the guide star calculations need of an observation: its parameters and whatever a
   * generated sequence adds. Behind Altair the star is picked before any sequence exists, so the
   * sequence-derived parts have neutral values there; see `fromParams`.
   */
  case class GeneratorInfo(
    params:                GeneratorParams,
    setupTime:             TimeSpan,
    defaultObsDuration:    TimeSpan,
    acqOffsets:            Option[AcquisitionOffsets],
    sciOffsets:            Option[ScienceOffsets],
    extraSciencePositions: List[Coordinates]
  ) {
    val search: SearchSettings = SearchSettings(params)
    export search.{site, observingModeType, agsWavelength, agsParamsFor}

    def getScienceStartTime(obsTime: Timestamp): Timestamp = obsTime +| setupTime
    def getScienceDuration(obsDuration: TimeSpan, obsId: Observation.Id): Result[TimeSpan] =
      // Temporarily(?) disable check for too long of a duration for sc-5322
      // if (obsDuration > timeEstimate)
      //   generalError(s"Observation duration of ${obsDuration.format} exceeds the remaining time of ${timeEstimate.format} for observation $obsId.").asFailure
      // else
      obsDuration.subtract(setupTime)
          .filter(_.nonZero)
          .toResult(generalError(s"Observation duration of ${obsDuration.format} is less than the setup time of ${setupTime.format} for observation $obsId.").asProblem)
  }

  object GeneratorInfo {

    // Extra static coordinates AGS should treat like science positions.
    // only GHOST supplies an optional one for the sky fiber position
    private def extraSciencePositions(params: GeneratorParams): List[Coordinates] =
      params.observingMode match
        case g: ghost.ifu.Config => g.skyPosition.toList
        case _                   => Nil

    /** Of an observation whose sequence the caller has generated. */
    def fromDigest(digest: ExecutionDigest, params: GeneratorParams): GeneratorInfo =
      GeneratorInfo(
        params                = params,
        setupTime             = digest.setup.full,
        defaultObsDuration    = digest.fullTimeEstimate.sum,
        acqOffsets            = NonEmptySet.fromSet(digest.acquisition.telescopeConfigs).flatMap(_.asAcqOffsets),
        sciOffsets            = NonEmptySet.fromSet(digest.science.telescopeConfigs).flatMap(_.asSciOffsets),
        extraSciencePositions = extraSciencePositions(params)
      )

    /**
     * Of an observation with no sequence yet, which is how the Altair guide star is picked: the
     * sequence it feeds cannot be generated until the star is known.
     */
    def fromParams(params: GeneratorParams): GeneratorInfo =
      GeneratorInfo(
        params                = params,
        setupTime             = TimeSpan.Zero,
        defaultObsDuration    = NominalAltairVisitDuration,
        acqOffsets            = none,
        sciOffsets            = none,
        extraSciencePositions = Nil
      )
  }

  def instantiate[F[_]: {Async, Services, Tracer as T}](
    gaiaClient:             GaiaClient[F],
    commitHash:             CommitHash
  ): GuideService[F] =
    new GuideService[F] {

      def getObservationInfo(oid: Observation.Id)(using
        NoTransaction[F]
      ): F[Result[ObservationInfo]] = {
        val af = Statements.getObservationInfo(oid)
        session
          .prepareR(
            af.fragment.query(Decoders.obsInfoDecoder)
          )
          .use(
            _.option(af.argument).map(_.toResult(OdbError.InvalidObservation(oid, Some(s"Could not compute observation info for $oid.")).asProblem))
          )
      }

      def getGuideProbes(oids: List[Observation.Id])(using
        NoTransaction[F]
      ): F[Map[Observation.Id, GuideService.GuideProbeSelection]] =
        NonEmptyList.fromList(oids).fold(Map.empty.pure[F]): nel =>
          val af = Statements.getGuideProbeInfo(nel)
          session
            .prepareR(af.fragment.query(observation_id *: observing_mode_type.opt *: guide_probe.opt *: altair_mode.opt *: calibration_role.opt *: bool *: bool *: bool))
            .use(_.stream(af.argument, chunkSize = 1024).compile.toList)
            .map: rows =>
              rows.map: (oid, mode, explicit, altair, calibrationRole, nodAndShuffle, hasTargets, hasNonsidereal) =>
                val trackType: TrackType        = trackTypeOf(hasNonsidereal)
                // Day calibrations are not guided.
                val default: Option[GuideProbe] =
                  mode
                    .filter(_ => hasTargets && !calibrationRole.isDayCalibration)
                    .flatMap(probes.defaultGuideProbe(_, trackType, altair, nodAndShuffle))
                oid -> GuideService.GuideProbeSelection(default, explicit)
              .toMap

      def getAvailabilityHash(pid: Program.Id, oid: Observation.Id)(using
        NoTransaction[F]
      ): F[Option[Md5Hash]] = {
        val af = Statements.getGuideAvailabilityHash(user, pid, oid)
        session
          .prepareR(af.fragment.query(md5_hash))
          .use(_.option(af.argument))
      }

      @annotation.nowarn("msg=unused implicit parameter")
      def insertOrUpdateAvailabilityHash(pid: Program.Id, oid: Observation.Id, hash: Md5Hash)(using
        Transaction[F]
      ): F[Unit] = {
        val af = Statements.insertOrUpdateGuideAvailabilityHash(user, pid, oid, hash)
        session
          .prepareR(af.fragment.command)
          .use(_.execute(af.argument).void)
      }

      def getAvailabilityPeriods(pid: Program.Id, oid: Observation.Id)(using
        NoTransaction[F]
      ): F[List[AvailabilityPeriod]] = {
        val af = Statements.getAvailabilityPeriods(user, pid, oid)
        session
          .prepareR(af.fragment.query(Decoders.availability_period))
          .use(_.stream(af.argument, chunkSize = 1024).compile.toList)
      }

      @annotation.nowarn("msg=unused implicit parameter")
      def insertAvailabilityPeriods(pid: Program.Id, oid: Observation.Id, aps: List[AvailabilityPeriod])(using
        Transaction[F]
      ): F[Unit] = {
        val af = Statements.insertManyAvailabilityPeriods(pid, oid, aps)
        session
          .prepareR(af.fragment.command)
          .use(_.execute(af.argument).void)
      }

      @annotation.nowarn("msg=unused implicit parameter")
      def deleteAvailabilityPeriods(pid: Program.Id, oid: Observation.Id)(using Transaction[F]): F[Unit] = {
        val af = Statements.deleteAvailabilityPeriods(user, pid, oid)
        session
          .prepareR(af.fragment.command)
          .use(_.execute(af.argument).void)
      }

      def updateGuideStarSelection(
        pid:       Program.Id,
        oid:       Observation.Id,
        selection: Option[GuideStarId]
      ): F[Result[Observation.Id]] =
        val af = Statements.updateGuideStarSelection(user, pid, oid, selection)
        session
          .prepareR(af.fragment.query(observation_id))
          .use(_.option(af.argument))
          .map(_.fold(OdbError.InvalidObservation(oid, Some(s"Failed to update guide target name for $oid.")).asFailure)(_.success))
          .recover:
            // The foreign key on the target id: the target is not in the program.
            case SqlState.ForeignKeyViolation(_) =>
              selection
                .flatMap(_.observationTargetId)
                .fold(OdbError.InvalidObservation(oid).asFailure): targetId =>
                  OdbError.InvalidTarget(targetId).asFailure

      def getFromCacheOrEmpty(pid: Program.Id, oid: Observation.Id, newHash: Md5Hash)(
        using NoTransaction[F]
      ): F[ContiguousTimestampMap[List[Angle]]] =
        getAvailabilityHash(pid, oid).flatMap(oldHash =>
          if (oldHash.exists(_ === newHash))
            getAvailabilityPeriods(pid, oid)
              .map(l =>
                // If for some reason the cache is invalid, we'll just ignore it
                ContiguousTimestampMap.fromList(l.map(ap => (ap.period, ap.posAngles)))
                  .getOrElse(ContiguousTimestampMap.empty[List[Angle]])
              )
          else ContiguousTimestampMap.empty[List[Angle]].pure[F]
        )

      def cacheAvailability(
        pid:          Program.Id,
        oid:          Observation.Id,
        hash:         Md5Hash,
        availability: ContiguousTimestampMap[List[Angle]]
      ): F[Unit] =
        services.transactionally {
          deleteAvailabilityPeriods(pid, oid) >>
          insertOrUpdateAvailabilityHash(pid, oid, hash) >>
          insertAvailabilityPeriods(pid, oid, availability.intervals.toList.map(AvailabilityPeriod.fromTuple))
        }

      def getGaiaQuery(
        oid:             Observation.Id,
        start:           Timestamp,
        end:             Timestamp,
        explicitBase:    Option[Coordinates],
        tracking:        Tracking,
        probe:           GuideProbe,
        wavelength:      Wavelength,
        constraints:     ConstraintSet,
        altair:          Option[AltairConfiguration]
      ): Result[ADQLQuery] =
        val coordsAtStartO = explicitBase.orElse(tracking.at(start.toInstant))
        val coordsAtEndO   = explicitBase.orElse(tracking.at(end.toInstant))
        (coordsAtStartO, coordsAtEndO)
          .mapN { (a, b) =>
            // If caching is implemented for the guide star results, `ags.widestConstraints` should be
            // used for the brightness constraints.
            val brightnessConstraints = guideStarBrightnessConstraints(constraints, probe, altair.map(_.mode), GuideSpeed.Slow, wavelength)
            // Make a query based on two coordinates of the base of an asterism over a year
            CoordinatesRangeQueryByADQL(
              NonEmptyList.of(a, b),
              probe.candidatesArea,
              brightnessConstraints.some,
              areaBuffer = DefaultAreaBuffer
            )
          }
          .toResult(
            generalError(s"Unable to get tracking information for asterism for observation $oid.").asProblem
          )

      def callGaia(
        query: ADQLQuery
      ): F[Result[List[(Target.Sidereal, GuideStarCandidate)]]] =
        T.span("callGaia").surround:

          val MaxTargets = 1000

          given ADQLInterpreter = ADQLInterpreter.nTarget(MaxTargets)

          gaiaClient
            .queryGuideStarResults(query)
            .map:
              _.collect { case Right(r) => (r.target, GuideStarCandidate.fromCatalogResult(r)) }
                .success
              // Should we have access to a logger in Services so we can log this instead of passing details on to the user?
            .handleError(e => gaiaError(e.getMessage()).asFailure)

      def getAllCandidates(
        oid:          Observation.Id,
        start:        Timestamp,
        end:          Timestamp,
        explicitBase: Option[Coordinates],
        tracking:     Tracking,
        wavelength:   Wavelength,
        probe:        GuideProbe,
        constraints:  ConstraintSet,
        altair:       Option[AltairConfiguration]
      ): F[Result[List[(Target.Sidereal, GuideStarCandidate)]]] =
        (for {
          query      <- ResultT.fromResult(
                          getGaiaQuery(oid, start, end, explicitBase, tracking, probe, wavelength, constraints, altair)
                        )
          candidates <- ResultT(callGaia(query))
        } yield candidates).value

      // The Gaia candidates plus, behind Altair, the science targets; empty is a failure.
      def getAllCandidatesNonEmpty(
        oid:          Observation.Id,
        start:        Timestamp,
        end:          Timestamp,
        explicitBase: Option[Coordinates],
        tracking:     Tracking,
        wavelength:   Wavelength,
        probe:        GuideProbe,
        constraints:  ConstraintSet,
        altair:       Option[AltairConfiguration],
        science:      List[(Target, GuideStarCandidate)]
      ): F[Result[List[(Target, GuideStarCandidate)]]] =
        (for {
          gaia <- ResultT(getAllCandidates(oid, start, end, explicitBase, tracking, wavelength, probe, constraints, altair))
          all: List[(Target, GuideStarCandidate)] = gaia ++ science
          _    <- ResultT.fromResult(
                    if all.nonEmpty then Result.unit
                    else generalError("No potential guidestars found.").asFailure
                  )
        } yield all).value

      // Gaia DR3 is the only catalog there is; its source id is the number in the name.
      def getGuideStarFromGaia(id: Long): F[Result[(Target.Sidereal, GuideStarCandidate)]] =
        gaiaClient.queryById(id)
          .map:
            _.toOption
              .map(s => (s.target, GuideStarCandidate.fromCatalog(s.target)))
              .toResult(gaiaError(s"Star with id $id not found on Gaia.").asProblem)
          // Should we have access to a logger in Services so we can log this instead of passing details on to the user?
          .handleError(e => gaiaError(e.getMessage()).asFailure)


      extension (ts: Timestamp) def plusDaysTruncatedAndBounded(n: Int): Timestamp =
        Timestamp.fromInstantTruncatedAndBounded(ts.toInstant.plus(n, ChronoUnit.DAYS))

      /**
       * Find the first timestamp in `interval` for which the coordinates stray more than `invalidThreshold`
       * from the origin (i.e., coordinates at `interval.start`), or `Timestamp.Max` if the target never
       * exits the valid region. We only check once per day.
       */
      def findInvalidDate(tracking: Tracking, interval: TimestampInterval): Either[OdbError, Timestamp] = {

        // Get the coords and handle failure in the expected form
        def coordsAt(ts: Timestamp): Either[OdbError, Coordinates] =
          tracking.at(ts.toInstant)
            .toRight(generalError(s"Coordinates unavailable at ${interval.start.toInstant}."))

        // Get the origin, if we can
        coordsAt(interval.start).flatMap: origin =>

          def withinBoundsAt(ts: Timestamp): Either[OdbError, Boolean] =
            coordsAt(ts).map: coords =>
              origin.angularDistance(coords) > invalidThreshold

          // Start at `ts` and see how far the target has moved, looping back if we need to keep checking.
          @tailrec def go(ts: Timestamp): Either[OdbError, Timestamp] =
            if ts >= interval.end then
              // one last check at the endpoint
              withinBoundsAt(interval.end).map:
                case true  => Timestamp.Max // never exits
                case false => interval.end  // exits during the last day of the interval
            else
              // N.B. patten-match here to retain tailrec
              withinBoundsAt(ts) match
                case Left(err)    => Left(err)
                case Right(true)  => Right(ts)
                case Right(false) => go(ts.plusDaysTruncatedAndBounded(1))

          // Start at the beginning
          go(interval.start)

      }

      extension (sidereal: SiderealTracking)
        def masy: Double =
          sidereal.properMotion
            .map(pm => (pm.ra.masy.value.pow(2) + pm.dec.masy.value.pow(2)).toReal.sqrt.toDouble)
            .getOrElse(0.0)
        /** Optimized version of `findInvalidDate` for sidereal tracking, which always succeeds. */
        def invalidDate(startDate: Timestamp): Timestamp = {
          val speed = masy
          if (speed === 0.0) Timestamp.Max
          else {
            // This is approximate, but so is the invalidThreshold...
            // These should always be big values (until nonsidereal), but if it is 0, we'd go infinite loop.
            val daysTilInvalid = scala.math.max((Angle.milliarcseconds.get(invalidThreshold).toDouble / speed * 365).intValue, 1)
            startDate.plusDaysTruncatedAndBounded(daysTilInvalid)
          }
        }

      extension (usable: AgsAnalysis.Usable)
        def toGuideEnvironment(originals: List[(Target, GuideStarCandidate)]): Option[GuideEnvironment] =
          originals.collectFirst:
            case (target, candidate) if candidate.id === usable.target.id =>
              GuideEnvironment(usable.posAngle, List(GuideTarget(usable.guideProbe, target)))

      def getGeneratorInfo(
        oid: Observation.Id
      ): F[Result[GeneratorInfo]] =
        Services.asSuperUser:
          generator
            .digestWithParams(oid)
            .map:
              case Right((d, p)) => GeneratorInfo.fromDigest(d, p).success
              case Left(ge)      => generatorError(ge).asFailure

      def getParams(obsInfo: ObservationInfo): F[Result[GeneratorParams]] =
        services
          .transactionally(generatorParamsService.selectOne(obsInfo.programId, obsInfo.id))
          .map(_.fold(e => generatorError(GeneratorError.sequenceUnavailable(obsInfo.id, e.format)).asFailure, _.success))

      def nonEmpty(oid: Observation.Id, targets: SearchTargets): Result[SearchTargets] =
        if targets.asterism.nonEmpty then targets.success
        else generalError(s"No targets have been defined for observation $oid.").asFailure

      // One transaction, so the asterism and the blind offset are read as of the same moment.
      def getSearchTargets(oid: Observation.Id)(using SuperUserAccess): F[SearchTargets] =
        val blindOffset = Statements.getBlindOffsetTracking(oid)
        services.transactionally:
          (
            asterismService.getAsterism(oid),
            session.prepareR(blindOffset.fragment.query(siderealTrackingDecoder)).use(_.option(blindOffset.argument))
          ).mapN(SearchTargets.apply)

      def chooseBestGuideStar(
        obsInfo:       ObservationInfo,
        wavelength:    Wavelength,
        genInfo:       GeneratorInfo,
        baseCoords:    Coordinates,
        scienceCoords: List[Coordinates],
        blindOffset:   Option[Coordinates],
        angles:        NonEmptyList[Angle],
        candidates:    NonEmptyList[GuideStarCandidate],
        trackType:     TrackType
      ): F[Option[AgsAnalysis.Usable]] =
        genInfo.agsParamsFor(trackType, obsInfo.explicitGuideProbe, obsInfo.altair).flatTraverse: params =>
          val result =
            Ags.agsAnalysis(obsInfo.constraints,
                            wavelength,
                            baseCoords,
                            scienceCoords,
                            blindOffset,
                            angles,
                            genInfo.acqOffsets,
                            genInfo.sciOffsets,
                            params,
                            candidates.toList
            )
          T.currentSpanOrNoop
            .flatMap: span =>
              span.addAttributes(Attribute("ags.mode", params.mode)) *>
                span.addAttributes(result.stats.toSpanAttributes*)
            .as(result.sortUsablePositions.headOption)

      def buildAvailabilityAndCache(
        pid:             Program.Id,
        neededPeriods:   NonEmptyList[TimestampInterval],
        obsInfo:         ObservationInfo,
        genInfo:         GeneratorInfo,
        targets:         SearchTargets,
        currentAvail:    ContiguousTimestampMap[List[Angle]],
        blindOffset:     Option[Coordinates],
        newHash:         Md5Hash
      )(using SuperUserAccess): F[Result[ContiguousTimestampMap[List[Angle]]]] =
        val interval = TimestampInterval.between(neededPeriods.minimumBy(_.start).start, neededPeriods.maximumBy(_.end).end)
        (for {
          tracking     <- ResultT(trackingService.getTrackingSnapshot(obsInfo.id, interval, false).map(_.redeemFailure)) // treat failure as None
          candPeriod    = neededPeriods.tail.fold(neededPeriods.head)((a, b) => a.span(b))
          probe: Option[GuideProbe] = tracking.flatMap: t =>
                            val trackType: TrackType = CompositeTracking(t.asterism.map(_._2)).trackType
                            genInfo.agsParamsFor(trackType, obsInfo.explicitGuideProbe, obsInfo.altair).map(_.probe)
          candidates   <- ResultT:
                           (tracking, probe).tupled match
                              case None              => Result.success(Nil).pure[F]
                              case Some((t, gProbe)) =>
                                getAllCandidates(
                                  obsInfo.id,
                                  candPeriod.start,
                                  candPeriod.end, obsInfo.explicitBase, t.base,
                                  genInfo.agsWavelength,
                                  gProbe,
                                  obsInfo.constraints,
                                  obsInfo.altair
                                )
          neededLists  <- ResultT.fromResult:
                            neededPeriods.traverse: p =>
                              tracking match
                                case None => Result.success(ContiguousTimestampMap.empty[List[Angle]])
                                case Some(t) =>
                                  // A non-sidereal science target moves with the base, so it is placed anew at each period start.
                                  val observationTargetsAt: Timestamp => List[GuideStarCandidate] =
                                    start =>
                                      probe.foldMap: gProbe =>
                                        observationTargetCandidatesFor(gProbe, targets.asterism, coordinatesAt(t.asterism, start.toInstant)).map(_._2)
                                  buildAvailabilityList(
                                    p,
                                    obsInfo,
                                    genInfo,
                                    genInfo.agsWavelength,
                                    t.asterism.map(_._2),
                                    t.base,
                                    blindOffset,
                                    candidates.map(_._2),
                                    observationTargetsAt
                                  )
          availability <- ResultT.fromResult(
                            neededLists.foldLeft(currentAvail.some)((acc, ele) => acc.flatMap(_.union(ele)))
                              .toResult(generalError("Error creating guide availability").asProblem)
                          )
          _            <- ResultT.liftF(cacheAvailability(pid, obsInfo.id, newHash, availability))
        } yield availability).value

      def buildAvailabilityList(
        period:           TimestampInterval,
        obsInfo:          ObservationInfo,
        genInfo:          GeneratorInfo,
        wavelength:       Wavelength,
        asterismTracking: NonEmptyList[Tracking],
        baseTracking:     Tracking,
        blindOffset:      Option[Coordinates],
        candidates:       List[GuideStarCandidate],
        observationTargetsAt:        Timestamp => List[GuideStarCandidate]
      ): Result[ContiguousTimestampMap[List[Angle]]] = {
        @scala.annotation.tailrec
        def go(startTime: Timestamp, accum: ContiguousTimestampMap[List[Angle]]): Either[OdbError, ContiguousTimestampMap[List[Angle]]] = {
          val eap =
            buildAvailabilityPeriod(
              startTime,
              period.end,
              obsInfo,
              genInfo,
              wavelength,
              asterismTracking,
              baseTracking,
              blindOffset,
              candidates,
              observationTargetsAt
            )
          eap match
                      case Left(error)                      => error.asLeft
                      case Right(ap) if ap.period.end < period.end => go(ap.period.end, accum.unsafeAdd(ap.period, ap.posAngles))
                      case Right(ap)                        =>
                        val newPeriod = TimestampInterval.between(ap.period.start, period.end)
                        accum.unsafeAdd(newPeriod, ap.posAngles).asRight
        }
        if candidates.isEmpty && observationTargetsAt(period.start).isEmpty then ContiguousTimestampMap.single(period, List.empty).success
        else go(period.start, ContiguousTimestampMap.empty[List[Angle]]).fold(_.asFailure, _.success)
      }

      def buildAvailabilityPeriod(
        start:            Timestamp,
        end:              Timestamp,
        obsInfo:          ObservationInfo,
        genInfo:          GeneratorInfo,
        wavelength:       Wavelength,
        asterismTracking: NonEmptyList[Tracking],
        baseTracking:     Tracking,
        blindOffset:      Option[Coordinates],
        candidates:       List[GuideStarCandidate],
        observationTargetsAt:        Timestamp => List[GuideStarCandidate]
      ): Either[OdbError, AvailabilityPeriod] =
        for {
          baseCoords      <- obsInfo.explicitBase
                               .orElse(baseTracking.at(start.toInstant))
                               .toRight(
                                 generalError(s"Unable to get coordinates for asterism in observation ${obsInfo.id}")
                               )
          scienceCoords   <- asterismTracking
                               .traverse(_.at(start.toInstant))
                               .toRight(
                                 generalError(s"Unable to get coordinates for all science targets in observation ${obsInfo.id}")
                               )

          scienceCutoff   <- asterismTracking
                              .traverse(findInvalidDate(_, TimestampInterval.between(start, end)))
                              .map(_.minimum)

          // we can stop testing candidates when all angles being tested have invalid dates that are farther
          // in the future than either the end time passed in, or a science candidate will be invalid
          endCutoff        = scienceCutoff.min(end)
          candidatesAt     = (candidates ++ observationTargetsAt(start)).map(_.at(start.toInstant))
          trackType        = CompositeTracking(asterismTracking).trackType
          agsParams       <- genInfo.agsParamsFor(trackType, obsInfo.explicitGuideProbe, obsInfo.altair).toRight(generalError(s"Unable to get AGS params for observation ${obsInfo.id}"))
          angleMap         = getAvailabilityMap(
                               candidatesAt,
                               start,
                               endCutoff,
                               obsInfo.constraints,
                               wavelength,
                               baseCoords,
                               scienceCoords.toList ++ genInfo.extraSciencePositions,
                               blindOffset,
                               obsInfo.availabilityAngles,
                               genInfo.acqOffsets,
                               genInfo.sciOffsets,
                               agsParams
                             )
          candidateCutoff  = angleMap.values.minOption.getOrElse(Timestamp.Max)
          finalEnd         = endCutoff.min(candidateCutoff)
        } yield AvailabilityPeriod(start, finalEnd, angleMap.keys.toList)

      def getAvailabilityMap(
        candidates:    List[GuideStarCandidate],
        start:         Timestamp,
        endCutoff:     Timestamp, // The oldest time we need to satisfy to allow short cutting
        constraints:   ConstraintSet,
        wavelength:    Wavelength,
        baseCoords:    Coordinates,
        scienceCoords: List[Coordinates],
        blindOffset:   Option[Coordinates],
        angles:        NonEmptyList[Angle],
        acqOffsets:    Option[AcquisitionOffsets],
        sciOffsets:    Option[ScienceOffsets],
        params:        AgsParams
      ): SortedMap[Angle, Timestamp] = {
        Stream.emits(candidates)
          .through(
            Ags.agsAnalysisStream(
              constraints,
              wavelength,
              baseCoords,
              scienceCoords,
              blindOffset,
              angles,
              acqOffsets,
              sciOffsets,
              params
            )
          )
          .collect { case u: AgsAnalysis.Usable => u }
          .scan(SortedMap.empty[Angle, Timestamp]){ (map, usable) =>
            val invalidDate = usable.target.tracking.invalidDate(start)
            val angle       = usable.posAngle
            // Always keep the oldest invalidation date for each angle
            map.updatedWith(angle)(_.fold(invalidDate)(_.max(invalidDate)).some)
          }
          // stop if/when we have all the angles and they all have expirations beyond the cutoff
          .takeThrough(map => map.size < angles.length || map.exists((_, t) => t <= endCutoff))
          .last
          .toList
          .headOption
          .flatten
          .getOrElse(SortedMap.empty)
      }

      def trackingSnapshotAt(oid: Observation.Id, time: Timestamp): F[Result[TrackingService.Snapshot[Tracking]]] =
        trackingService.getTrackingSnapshot(oid, TimestampInterval.empty(time), false)

      // The next transit is less than a sidereal day away, but a nonsidereal ephemeris has to cover
      // it, and a snapshot at an instant only spans that UTC day.
      def nextBaseTransit(oid: Observation.Id, site: Site, now: Timestamp): F[Result[Timestamp]] =
        val transitSearchWindow: TimestampInterval =
          TimestampInterval.between(now, now +| TimeSpan.unsafeFromDuration(2, ChronoUnit.DAYS))
        ResultT(trackingService.getTrackingSnapshot(oid, transitSearchWindow, false))
          .flatMap: snapshot =>
            ResultT.fromResult:
              snapshot.base
                .nextTransit(site, now.toInstant)
                .map(Timestamp.fromInstantTruncatedAndBounded)
                .toResult(
                  generalError(
                    s"Unable to determine coordinates for observation $oid to default the observation time."
                  ).asProblem
                )
          .value

      def lookupGuideStar(
        oid:                    Observation.Id,
        selection:              Option[GuideStarId],
        obsInfo:                ObservationInfo,
        genInfo:                GeneratorInfo,
        targets:                SearchTargets,
        obsTime:                Timestamp,
        obsDuration:            TimeSpan,
        scienceTime:            Timestamp,
        scienceDuration:        TimeSpan
      )(using SuperUserAccess): F[Result[Option[GuideStarSelection]]] =
        // A stored selection is looked up and checked; otherwise all the candidates are searched and
        // the best selected. None means the stored star, or every candidate, is unusable.
        (for {

          visitEnd      <- ResultT.fromResult(
                             obsTime
                               .plusMicrosOption(obsDuration.toMicroseconds)
                               .toResult(generalError("Visit end time out of range").asProblem)
                           )

          tracking      <- ResultT(trackingSnapshotAt(oid, obsTime))
          baseTracking     = tracking.base
          asterismTracking = tracking.asterism.map(_._2) // discard the target ids

          trackType      = CompositeTracking(asterismTracking).trackType
          agsParams     <- ResultT.fromResult(
                             genInfo.agsParamsFor(trackType, obsInfo.explicitGuideProbe, obsInfo.altair)
                               .toResult(generalError("No guide probe available for this observing mode.").asProblem)
                           )
          science: List[(Target, GuideStarCandidate)] =
                           observationTargetCandidatesFor(agsParams.probe, targets.asterism, coordinatesAt(tracking.asterism, obsTime.toInstant))
          // A science target needs no catalog. Only a probe that guides on axis has any.
          original      <- ResultT(
                             selection match
                               case None                                                                 => getAllCandidatesNonEmpty(oid, obsTime, visitEnd, obsInfo.explicitBase, baseTracking, genInfo.agsWavelength, agsParams.probe, obsInfo.constraints, obsInfo.altair, science)
                               case Some(GuideStarId.GaiaDr3(sourceId = sourceId))                       => getGuideStarFromGaia(sourceId).map(_.map(List(_)))
                               case Some(observationSelection @ GuideStarId.ObservationTarget(targetId = _)) => selectObservationTargetCandidates(oid, observationSelection, targets.asterism.size, science).pure[F]
                           )
          corrected: List[(Target, GuideStarCandidate)] =
                           original.map((target, candidate) => (target, candidate.at(obsTime.toInstant))) // PM corrected
          baseCoords    <- ResultT.fromResult(
                             obsInfo.explicitBase
                               .orElse(baseTracking.at(obsTime.toInstant))
                               .toResult(
                                 generalError(
                                   s"Unable to get coordinates for asterism in observation $oid"
                                 ).asProblem
                               )
                           )
          scienceCoords <- ResultT.fromResult:
                             asterismTracking.toList
                               .traverse(_.at(obsTime.toInstant))
                               .map(_ ++ genInfo.extraSciencePositions)
                               .toResult(
                                 generalError(
                                   s"Unable to get coordinates for science targets in observation $oid"
                                 ).asProblem
                               )

          angles        <- ResultT.fromResult(
                             obsInfo.posAngleConstraint
                              .anglesToTestAt(genInfo.site, baseTracking, scienceTime.toInstant, scienceDuration.toDuration)
                              .toResult(generalError(s"Cannot compute the average parallactic angle for observation $oid: the target is not observable at the observation time, or its position is unknown then.").asProblem)
                           )
          blindOffsetOpt  = targets.blindOffsetAt(obsTime.toInstant)
          optUsable      <- ResultT.liftF(
                             NonEmptyList.fromList(corrected.map(_._2)).flatTraverse: candidates =>
                               chooseBestGuideStar(obsInfo, genInfo.agsWavelength, genInfo, baseCoords, scienceCoords, blindOffsetOpt, angles, candidates, trackType)
                           )
          selection      = optUsable.flatMap: usable =>
                             usable
                               .toGuideEnvironment(corrected)
                               .map(GuideStarSelection(_, usable.target, baseCoords))
        } yield selection).value

      override def getGuideEnvironment(oid: Observation.Id)(
        using NoTransaction[F], SuperUserAccess
      ): F[Result[GuideEnvironment]] =
        T.span("getGuideEnvironment").surround:
          (for {
            obsInfo         <- ResultT(getObservationInfo(oid))
            // An unguided observation has no guide stars whatever else is set.
            result          <- if obsInfo.isUnguided then ResultT(unguidedEnvironment(oid, obsInfo))
                               else ResultT(guidedEnvironment(oid, obsInfo))
          } yield result).value

      // Only the average parallactic angle depends on when the observation is taken.
      private def unguidedEnvironment(oid: Observation.Id, obsInfo: ObservationInfo)(
        using NoTransaction[F], SuperUserAccess
      ): F[Result[GuideEnvironment]] =
        obsInfo.posAngleConstraint match
          case PosAngleConstraint.AverageParallactic =>
            (for {
              obsTime         <- ResultT.fromResult(obsInfo.obsTime)
              obsDuration     <- ResultT.fromResult(obsInfo.obsDuration)
              genInfo         <- ResultT(getGeneratorInfo(oid))
              scienceDuration <- ResultT.fromResult(genInfo.getScienceDuration(obsDuration, oid))
              scienceStart     = genInfo.getScienceStartTime(obsTime)
              tracking        <- ResultT(trackingSnapshotAt(oid, obsTime))
              angles          <- ResultT.fromResult(
                                   obsInfo.posAngleConstraint
                                     .anglesToTestAt(genInfo.site, tracking.base, scienceStart.toInstant, scienceDuration.toDuration)
                                     .toResult(generalError(s"Cannot compute the average parallactic angle for observation $oid: the target is not observable at the observation time, or its position is unknown then.").asProblem)
                                 )
            } yield GuideEnvironment(angles.head, Nil)).value
          case _                                     =>
            Result(GuideEnvironment(obsInfo.availabilityAngles.head, Nil)).pure[F]

      private def guidedEnvironment(oid: Observation.Id, obsInfo: ObservationInfo)(
        using NoTransaction[F], SuperUserAccess
      ): F[Result[GuideEnvironment]] =
          (for {
            obsTime         <- ResultT.fromResult(obsInfo.obsTime)
            obsDuration     <- ResultT.fromResult(obsInfo.obsDuration)
            targets         <- ResultT(getSearchTargets(oid).map(nonEmpty(oid, _)))
            genInfo         <- ResultT(getGeneratorInfo(oid))
            scienceDuration <- ResultT.fromResult(genInfo.getScienceDuration(obsDuration, oid))
            scienceStart     = genInfo.getScienceStartTime(obsTime)
            // Day calibrations have no guide stars, so skip AGS
            // entirely and return an empty guide environment.
            result          <- if (genInfo.params.calibrationRole.isDayCalibration)
                                  ResultT.pure(GuideEnvironment(obsInfo.availabilityAngles.head, Nil))
                                else
                                  ResultT(lookupGuideStar(oid, obsInfo.guideStarSelection, obsInfo, genInfo, targets, obsTime, obsDuration, scienceStart, scienceDuration))
                                    .flatMap: selection =>
                                      ResultT.fromResult:
                                        selection.map(_.environment).toResult(
                                          generalError(
                                            obsInfo.guideStarSelection.fold("No usable guidestars are available.")(selectedStarUnusableMessage)
                                          ).asProblem
                                        )
          } yield result).value

      override def resolveGuideStar(oid: Observation.Id)(
        using NoTransaction[F], SuperUserAccess
      ): F[Result[GuideStarResolution]] =
        ResultT(getGeneratorInfo(oid))
          .flatMap(genInfo => ResultT(resolveGuideStar(oid, genInfo)))
          .value

      override def resolveGuideStar(oid: Observation.Id, generatorInfo: GeneratorInfo)(
        using NoTransaction[F], SuperUserAccess
      ): F[Result[GuideStarResolution]] =
        T.span("resolveGuideStar").surround:
          (for {
            obsInfo         <- ResultT(getObservationInfo(oid))
            // An unset observation time defaults to the next transit, the shared rule in core's
            // Tracking.timeOrNextTransit, so a target below the horizon does not make the average
            // parallactic angle uncomputable. An unset duration defaults to the sequence's full
            // time estimate, or to a nominal visit when there is no sequence yet.
            now             <- ResultT.liftF(Timestamp.timestampNow[F])
            obsTime         <- ResultT(obsInfo.optObsTime.fold(nextBaseTransit(oid, generatorInfo.site, now))(_.success.pure[F]))
            obsDuration      = obsInfo.optObsDuration.getOrElse(generatorInfo.defaultObsDuration)
            scienceDuration <- ResultT.fromResult(generatorInfo.getScienceDuration(obsDuration, oid))
            scienceStart     = generatorInfo.getScienceStartTime(obsTime)
            targets         <- ResultT.liftF(getSearchTargets(oid))
            // An observation that does not guide never has a star; that is not an error.
            resolution      <- if (generatorInfo.params.calibrationRole.isDayCalibration || obsInfo.isUnguided)
                                 ResultT.pure(GuideStarResolution.NotGuided)
                               else
                                 ResultT(lookupGuideStar(oid, obsInfo.guideStarSelection, obsInfo, generatorInfo, targets, obsTime, obsDuration, scienceStart, scienceDuration))
                                   .map: selection =>
                                     // A stored selection is looked up by id, so no selection means
                                     // that star itself is not usable.
                                     selection.fold(
                                       obsInfo.guideStarSelection.fold(GuideStarResolution.NoUsableStar)(GuideStarResolution.SelectedStarUnusable.apply)
                                     )(sel => GuideStarResolution.Resolved(sel.resolved))
          } yield resolution).value

      override def resolveGuideStar(oid: Observation.Id, params: GeneratorParams)(
        using NoTransaction[F], SuperUserAccess
      ): F[Result[GuideStarResolution]] =
        resolveGuideStar(oid, GeneratorInfo.fromParams(params))

      override def getGuideAvailability(pid: Program.Id, oid: Observation.Id, period: TimestampInterval)(
        using NoTransaction[F], SuperUserAccess
      ): F[Result[List[AvailabilityPeriod]]] =
        T.span("getGuideAvailability").surround:
          (for {
            _             <- ResultT.fromResult(
                              if (period.timeSpan <= maxAvailabilityPeriod) ().success
                              else generalError(
                                s"Period for guide availability cannot be greater than $maxAvailabilityPeriodDays days."
                              ).asFailure
                            )
            obsInfo       <- ResultT(getObservationInfo(oid))
            availability  <- if obsInfo.isUnguided then ResultT.pure[F, List[AvailabilityPeriod]](Nil)
                             else ResultT(guidedAvailability(pid, oid, period, obsInfo))
          } yield availability).value

      private def guidedAvailability(
        pid:     Program.Id,
        oid:     Observation.Id,
        period:  TimestampInterval,
        obsInfo: ObservationInfo
      )(using NoTransaction[F], SuperUserAccess): F[Result[List[AvailabilityPeriod]]] =
          (for {
            genInfo       <- ResultT(getGeneratorInfo(oid))
            targets       <- ResultT.liftF(getSearchTargets(oid))
            blindOffset    = targets.blindOffsetAt(period.start.toInstant)
            newHash        = obsInfo.availabilityHash(genInfo.search.hash(obsInfo, targets), targets, commitHash)
            currentAvail  <- ResultT.liftF(getFromCacheOrEmpty(pid, oid, newHash))
            missingPeriods = currentAvail.findMissingIntervals(period)
            // only happens if we have disjoint periods too far apart. If so, we'll just replace the existing
            (neededPeriods, startAvail) = if (missingPeriods.exists(_.timeSpan > maxAvailabilityPeriod))
                              (NonEmptyList.of(period).some, ContiguousTimestampMap.empty[List[Angle]])
                            else (NonEmptyList.fromList(missingPeriods), currentAvail)
            // if we don't need anything, then we already have what we need
            fullAvail     <- neededPeriods.fold(ResultT.pure(startAvail))(nel =>
                              ResultT(buildAvailabilityAndCache(pid, nel, obsInfo, genInfo, targets, startAvail, blindOffset, newHash))
                            )
            availability   = fullAvail.slice(period).intervals.toList.map(AvailabilityPeriod.fromTuple)
          } yield availability).value

      /**
       * Behind Altair, generating is what rejects an unusable star. Generating calls Gaia and the
       * ITC, so it runs outside the write's transaction and the previous override is restored by
       * hand.
       */
      def setGuideStarSelectionImpl(obsInfo: ObservationInfo, selection: Option[GuideStarId]): F[Result[Observation.Id]] =
        selection.fold(
          updateGuideStarSelection(obsInfo.programId, obsInfo.id, none)
        ){ guideStarId =>
          val restore: F[Unit] =
            updateGuideStarSelection(obsInfo.programId, obsInfo.id, obsInfo.guideStarSelection).void

          // `digest`, not `digestWithParams`: only the former reports the LGS+P1 problem.
          def checkAltair(params: GeneratorParams): F[Result[Unit]] =
            if params.altair.isEmpty then Result.unit.pure[F]
            else
              Services.asSuperUser(generator.digest(obsInfo.id))
                .map(_.fold(ge => generatorError(ge).asFailure, _ => Result.unit))
                .onError(_ => restore)
                .flatMap(r => if r.hasValue then r.pure[F] else restore.as(r))

          // Only a present science or calibration target is ever a candidate, and selecting a blind
          // offset target would block its cleanup through the foreign key.
          val checkObservationTarget: F[Result[Unit]] =
            guideStarId.observationTargetId.fold(Result.unit.pure[F]): targetId =>
              val af: AppliedFragment = Statements.isAsterismTarget(targetId)
              session
                .prepareR(af.fragment.query(bool))
                .use(_.option(af.argument))
                .map: isAsterismTarget =>
                  // A missing target is left to the foreign key.
                  if isAsterismTarget.contains(false) then OdbError.InvalidTarget(targetId).asFailure
                  else Result.unit

          (for {
            _      <- ResultT(checkObservationTarget)
            params <- ResultT(getParams(obsInfo))
            result <- ResultT(updateGuideStarSelection(obsInfo.programId, obsInfo.id, guideStarId.some))
            _      <- ResultT(checkAltair(params))
          } yield result).value
        }

      override def setGuideTarget(checked: AccessControl.CheckedWithId[SetGuideTargetInput, Observation.Id])(
        using NoTransaction[F]): F[Result[Observation.Id]] =
        T.span("setGuideTarget").surround:
          checked.foldWithId(
            OdbError.InvalidArgument().asFailureF
          ): (input, obsId) =>
            (for {
              obsInfo <- ResultT(getObservationInfo(obsId))
              result  <- ResultT(setGuideStarSelectionImpl(obsInfo, input.guideTarget))
            } yield result).value

    }

  object Statements {
    import ProgramUserService.Statements.andWhereUserReadAccess
    import ProgramUserService.Statements.andWhereUserWriteAccess
    import ProgramUserService.Statements.whereUserWriteAccess

    def getObservationInfo(oid: Observation.Id): AppliedFragment =
      sql"""
        select
          c_observation_id,
          c_program_id,
          c_cloud_extinction,
          c_image_quality,
          c_sky_background,
          c_water_vapor,
          c_air_mass_min,
          c_air_mass_max,
          c_hour_angle_min,
          c_hour_angle_max,
          c_pac_mode,
          c_pac_angle,
          c_explicit_ra,
          c_explicit_dec,
          c_observation_time,
          c_observation_duration,
          c_guide_target_name,
          c_guide_observation_target,
          c_guide_observation_target_id,
          c_explicit_guide_probe,
          c_altair_mode,
          c_altair_field_lens,
          c_altair_cass_rotator,
          c_altair_nd_filter
        from t_observation
        where c_observation_id = $observation_id
      """.apply(oid)

    def getGuideProbeInfo(oids: NonEmptyList[Observation.Id]): AppliedFragment =
      void"""
        SELECT
          o.c_observation_id,
          o.c_observing_mode_type,
          o.c_explicit_guide_probe,
          o.c_altair_mode,
          o.c_calibration_role,
          EXISTS (SELECT 1 FROM t_gmos_nod_and_shuffle_config ns WHERE ns.c_observation_id = o.c_observation_id),
          count(t.c_target_id) > 0,
          coalesce(bool_or(t.c_type = 'nonsidereal'), false)
        FROM t_observation o
        LEFT JOIN t_asterism_target a ON a.c_observation_id = o.c_observation_id
        LEFT JOIN t_target t ON t.c_target_id = a.c_target_id AND t.c_existence = 'present'
        WHERE o.c_observation_id IN (
      """ |+| oids.map(sql"$observation_id").intercalate(void", ") |+| void""")
        GROUP BY o.c_observation_id, o.c_observing_mode_type, o.c_explicit_guide_probe, o.c_altair_mode, o.c_calibration_role
      """

    def getBlindOffsetTracking(oid: Observation.Id): AppliedFragment =
      sql"""
        SELECT t.c_sid_ra, t.c_sid_dec, t.c_sid_epoch, t.c_sid_pm_ra, t.c_sid_pm_dec, t.c_sid_rv, t.c_sid_parallax
        FROM t_observation o
        INNER JOIN t_target t ON o.c_blind_offset_target_id = t.c_target_id
        WHERE o.c_observation_id = $observation_id
          AND t.c_existence = 'present'
          AND t.c_target_disposition = 'blind_offset'
      """.apply(oid)

    // Whether a target is of a kind an asterism holds, the targets automatic selection considers.
    def isAsterismTarget(tid: Target.Id): AppliedFragment =
      sql"""
        SELECT c_target_disposition IN ('science', 'calibration') AND c_existence = 'present'
        FROM t_target
        WHERE c_target_id = $target_id
      """.apply(tid)

    def getGuideAvailabilityHash(user: User, pid: Program.Id, oid: Observation.Id): AppliedFragment =
      sql"""
        select c_hash
        from t_guide_availability
        where c_program_id     = $program_id
          and c_observation_id = $observation_id
      """.apply(pid, oid) |+| andWhereUserReadAccess(user, pid)

    def insertOrUpdateGuideAvailabilityHash(
      user: User,
      pid: Program.Id,
      oid: Observation.Id,
      hash: Md5Hash
    ): AppliedFragment =
      sql"""
        insert into t_guide_availability (
          c_program_id,
          c_observation_id,
          c_hash
        )
        select
          $program_id,
          $observation_id,
          $md5_hash
      """.apply(pid, oid, hash) |+|
      whereUserWriteAccess(user, pid) |+|
      sql"""
        on conflict on constraint t_guide_availability_pkey do update
          set c_hash = $md5_hash
      """.apply(hash)

    def getAvailabilityPeriods(user: User, pid: Program.Id, oid: Observation.Id): AppliedFragment =
      sql"""
        select
          c_start,
          c_end,
          c_angles
        from t_guide_availability_period
        where c_program_id     = $program_id
          and c_observation_id = $observation_id
      """.apply(pid, oid) |+| andWhereUserReadAccess(user, pid)

    def insertManyAvailabilityPeriods(
      pid: Program.Id,
      oid: Observation.Id,
      periods: List[AvailabilityPeriod]): AppliedFragment =
      sql"""
        insert into t_guide_availability_period (
          c_program_id,
          c_observation_id,
          c_start,
          c_end,
          c_angles
        ) values ${(
          program_id *:
          observation_id *:
          core_timestamp *:
          core_timestamp *:
          angle_µas_list
        ).values.list(periods.length)}
      """
      .apply(
        periods.map { ap =>
          (pid, oid, ap.period.start, ap.period.end, ap.posAngles)
        }
      )

    def deleteAvailabilityPeriods(user: User, pid: Program.Id, oid: Observation.Id): AppliedFragment =
      sql"""
        delete from t_guide_availability_period
        where c_program_id     = $program_id
          and c_observation_id = $observation_id
      """.apply(pid, oid) |+| andWhereUserWriteAccess(user, pid)

    def updateGuideStarSelection(
      user:      User,
      pid:       Program.Id,
      oid:       Observation.Id,
      selection: Option[GuideStarId]
    ): AppliedFragment =
      sql"""
        update t_observation
        set
          (c_guide_target_name, c_guide_observation_target, c_guide_observation_target_id) = (${Decoders.guide_star_selection})
        where c_program_id     = $program_id
          and c_observation_id = $observation_id
      """.apply(selection, pid, oid) |+| andWhereUserWriteAccess(user, pid) |+|
      void"""  returning c_observation_id"""
  }

  private object Decoders {

    // The three columns that store the selection, read and written only through this codec.
    val guide_star_selection: Codec[Option[GuideStarId]] =
      (guide_target_name.opt *: bool *: target_id.opt).imap(
        (catalogName, observationTarget, observationTargetId) =>
          guideStarSelection(catalogName, observationTarget, observationTargetId)
      ):
        case None                                               => (none, false, none)
        case Some(star @ GuideStarId.GaiaDr3(sourceId = _))     => (star.catalogName, false, none)
        case Some(GuideStarId.ObservationTarget(targetId = id)) => (none, true, id)

    val obsInfoDecoder: Decoder[ObservationInfo] =
      (observation_id              *:
        program_id                 *:
        cloud_extinction_preset    *:
        image_quality_preset       *:
        sky_background             *:
        water_vapor                *:
        air_mass_range_value.opt   *:
        air_mass_range_value.opt   *:
        hour_angle_range_value.opt *:
        hour_angle_range_value.opt *:
        pac_mode                   *:
        angle_µas                  *:
        right_ascension.opt        *:
        declination.opt            *:
        core_timestamp.opt         *:
        time_span.opt              *:
        guide_star_selection       *:
        guide_probe.opt            *:
        altair_mode.opt            *:
        field_lens.opt             *:
        cass_rotator.opt           *:
        altair_nd_filter.opt).emap {
        case (id, pid, cloud, image, sky, water, amMin, amMax, haMin, haMax, mode, angle, ra, dec, time, duration, guideStarSelection, explicitGuideProbe, altairMode, altairFieldLens, altairCassRotator, altairNdFilter) =>
          val paConstraint: PosAngleConstraint = mode match
            case PosAngleConstraintMode.Unbounded           => PosAngleConstraint.Unbounded
            case PosAngleConstraintMode.Fixed               => PosAngleConstraint.Fixed(angle)
            case PosAngleConstraintMode.AllowFlip           => PosAngleConstraint.AllowFlip(angle)
            case PosAngleConstraintMode.AverageParallactic  => PosAngleConstraint.AverageParallactic
            case PosAngleConstraintMode.ParallacticOverride =>
              PosAngleConstraint.ParallacticOverride(angle)

          val elevRange =
            (for {
              min  <- amMin
              max  <- amMax
              aMin <- AirMassBound.fromBigDecimal(min.value).toOption
              aMax <- AirMassBound.fromBigDecimal(max.value).toOption
              am   <- ElevationRange.ByAirMass.FromOrderedBounds.getOption((aMin, aMax))
            } yield am)
              .orElse(
                for {
                  min  <- haMin
                  max  <- haMax
                  hMin <- HourAngleBound.from(min).toOption
                  hMax <- HourAngleBound.from(max).toOption
                  ha   <- ElevationRange.ByHourAngle.FromOrderedBounds.getOption((hMin, hMax))
                } yield ha
              )
              .toRight(s"Invalid elevation range in observation $id.")

          val explicitBase: Option[Coordinates] =
            (ra, dec).mapN(Coordinates(_, _))

          // The columns are all-or-nothing apart from the field lens, which is null for AUTO.
          val altair: Option[AltairConfiguration] =
            (altairMode, altairCassRotator, altairNdFilter).mapN: (mode, cassRotator, ndFilter) =>
              AltairConfiguration(mode, altairFieldLens, cassRotator, ndFilter)

          elevRange.map(elev =>
            ObservationInfo(id, pid, ConstraintSet(image, cloud, sky, water, elev), paConstraint, explicitBase, time, duration, guideStarSelection, explicitGuideProbe, altair)
          )
      }

    val availability_period: Codec[AvailabilityPeriod] =
      (timestamp_interval *: angle_µas_list).imap((period, angles) =>
        AvailabilityPeriod(period, angles)
      )(ap => (ap.period, ap.posAngles))

  }
}
