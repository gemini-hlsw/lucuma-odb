// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.logic

import cats.syntax.all.*
import eu.timepit.refined.types.string.NonEmptyString
import lucuma.catalog.goa.GoaParams
import lucuma.catalog.goa.syntax.*
import lucuma.core.enums.Flamingos2LyotWheel
import lucuma.core.enums.Instrument
import lucuma.core.enums.ScienceMode
import lucuma.core.enums.VisitorObservingModeType
import lucuma.core.geom.ShapeExpression
import lucuma.core.geom.flamingos2.scienceArea as flamingos2ScienceArea
import lucuma.core.geom.ghost.scienceArea as ghostScienceArea
import lucuma.core.geom.gmos.scienceArea as gmosScienceArea
import lucuma.core.geom.gnirs.scienceArea as gnirsScienceArea
import lucuma.core.geom.igrins2.scienceArea as igrins2ScienceArea
import lucuma.core.geom.jts.interpreter.given
import lucuma.core.geom.scorpio.scienceArea as scorpioScienceArea
import lucuma.core.geom.visitors.visitorScienceArea
import lucuma.core.math.Angle
import lucuma.core.math.Coordinates
import lucuma.core.math.Offset
import lucuma.core.model.Target
import lucuma.core.model.sequence.flamingos2.Flamingos2FpuMask
import lucuma.odb.data.ArchiveSearchPointing
import lucuma.odb.sequence.ObservingMode
import lucuma.odb.sequence.ObservingMode.Syntax.*
import lucuma.odb.sequence.daytimecal.Config as DaytimeCalibration
import lucuma.odb.sequence.exchange.Config as Exchange
import lucuma.odb.sequence.flamingos2.imaging.Config as Flamingos2Imaging
import lucuma.odb.sequence.flamingos2.longslit.Config as Flamingos2LongSlit
import lucuma.odb.sequence.flamingos2.mos.Config as Flamingos2Mos
import lucuma.odb.sequence.ghost.ifu.Config as GhostIfu
import lucuma.odb.sequence.gmos.ifu.Config.GmosNorth as GmosNorthIfu
import lucuma.odb.sequence.gmos.ifu.Config.GmosSouth as GmosSouthIfu
import lucuma.odb.sequence.gmos.imaging.Config.GmosNorth as GmosNorthImaging
import lucuma.odb.sequence.gmos.imaging.Config.GmosSouth as GmosSouthImaging
import lucuma.odb.sequence.gmos.longslit.Config.GmosNorth as GmosNorthLongSlit
import lucuma.odb.sequence.gmos.longslit.Config.GmosSouth as GmosSouthLongSlit
import lucuma.odb.sequence.gmos.mos.Config.GmosNorth as GmosNorthMos
import lucuma.odb.sequence.gmos.mos.Config.GmosSouth as GmosSouthMos
import lucuma.odb.sequence.gnirs.imaging.Config as GnirsImaging
import lucuma.odb.sequence.gnirs.spectroscopy.Config as GnirsSpectroscopy
import lucuma.odb.sequence.igrins2.longslit.Config as Igrins2LongSlit
import lucuma.odb.sequence.scorpio.imaging.Config as ScorpioImaging
import lucuma.odb.sequence.scorpio.longslit.Config as ScorpioLongSlit
import lucuma.odb.sequence.visitor.Config as Visitor

/**
 * The science policy that turns an observation into the set of GOA queries an
 * Archive Duplication Search runs: which instruments to search against, where
 * to search, and how wide.
 *
 * Everything here is pure — loading the observation is the caller's job.  These
 * are the decisions expected to change as science policy evolves, so they are
 * deliberately kept apart from the service that runs the queries.
 */
object GoaQueryPolicy:

  /** One asterism member, reduced to what the search center depends on. */
  enum TargetPointing:
    case Sidereal
    case NonSidereal(name: NonEmptyString)
    case Unresolvable

  object TargetPointing:

    def fromTarget(target: Target): TargetPointing =
      target match
        case Target.Sidereal(_, _, _, _)   => Sidereal
        case Target.Nonsidereal(name, _, _) => NonSidereal(name)
        case Target.Opportunity(_, _, _)    => Unresolvable

  /**
   * every instrument an observation taken with `instrument` is searched against, itself included.
   *
   * GOA offers a single `GMOS` umbrella covering both sites, but `GoaParams`
   * carries an `Instrument` and the client derives the archive name from
   * `goaName`, so the umbrella is expressed here as one query per site.
   */
  def equivalenceGroup(instrument: Instrument): List[Instrument] =
    val group = instrument match
      case Instrument.GmosNorth | Instrument.GmosSouth  =>
        List(Instrument.GmosNorth, Instrument.GmosSouth)
      case Instrument.Alopeke | Instrument.Zorro        =>
        List(Instrument.Alopeke, Instrument.Zorro)
      case Instrument.Flamingos2 | Instrument.Gnirs     =>
        List(Instrument.Flamingos2, Instrument.Gnirs)
      case i                                            =>
        List(i)
    group.filter(_.goaName.isDefined)

  /**
   * Where to search.  An explicit base wins; otherwise a wholly non-sidereal
   * asterism is searched by target name and a wholly sidereal one by the
   * asterism center at the reference time.  A mixed asterism is not searched:
   * a cone around the composite center would miss the moving member and read
   * back as a false all-clear.
   *
   * `None` means the observation has no resolvable pointing and no usable name.
   */
  def searchPointing(
    explicitBase:   Option[Coordinates],
    asterismCenter: Option[Coordinates],
    asterism:       List[TargetPointing]
  ): Option[ArchiveSearchPointing] =
    val movingTargetName =
      asterism.toNel.flatMap:
        _.traverse:
          case TargetPointing.NonSidereal(n) => n.some
          case _                             => none
        .map(_.head)

    explicitBase.map(ArchiveSearchPointing.Sidereal(_))
      .orElse(movingTargetName.map(ArchiveSearchPointing.NonSidereal(_)))
      .orElse(asterismCenter.filterNot(_ => hasMovingTarget(asterism)).map(ArchiveSearchPointing.Sidereal(_)))

  /**
   * Whether resolving the asterism center could change `searchPointing`'s
   * answer, letting callers skip the tracking lookup otherwise.
   */
  def centerRequired(
    explicitBase: Option[Coordinates],
    asterism:     List[TargetPointing]
  ): Boolean =
    searchPointing(explicitBase, none, asterism).isEmpty && !hasMovingTarget(asterism)

  private def hasMovingTarget(asterism: List[TargetPointing]): Boolean =
    asterism.exists:
      case TargetPointing.NonSidereal(_) => true
      case _                             => false

  private def scienceAreas(mode: ObservingMode): List[ShapeExpression] =
    val pa  = Angle.Angle0
    val off = Offset.Zero
    mode match
      case _: DaytimeCalibration =>
        Nil
      case _: Exchange           =>
        Nil
      case _: Flamingos2Imaging  =>
        List(flamingos2ScienceArea.shapeAt(pa, off, Flamingos2LyotWheel.F16, Flamingos2FpuMask.Imaging))
      case c: Flamingos2LongSlit =>
        List(flamingos2ScienceArea.shapeAt(pa, off, Flamingos2LyotWheel.F16, Flamingos2FpuMask.Builtin(c.fpu)))
      case c: Flamingos2Mos      =>
        List(flamingos2ScienceArea.shapeAt(pa, off, Flamingos2LyotWheel.F16, c.customMask))
      case _: GhostIfu           =>
        List(ghostScienceArea.fov)
      case _: GmosNorthImaging   =>
        List(gmosScienceArea.imaging)
      case _: GmosSouthImaging   =>
        List(gmosScienceArea.imaging)
      case c: GmosNorthIfu       =>
        List(gmosScienceArea.ifuMode.shapeAt(pa, off, c.fpu.fieldWidth))
      case c: GmosSouthIfu       =>
        List(gmosScienceArea.ifuMode.shapeAt(pa, off, c.fpu.fieldWidth))
      case c: GmosNorthLongSlit  =>
        List(gmosScienceArea.longSlitMode.shapeAt(pa, off, c.fpu.asLeft))
      case c: GmosSouthLongSlit  =>
        List(gmosScienceArea.longSlitMode.shapeAt(pa, off, c.fpu.asRight))
      // A MOS mask spreads its slits over the whole GMOS field, so the
      // science area is the imaging field rather than a single slit.
      // This is debatable of course but we don't have a precise location of the slits yet.
      case _: GmosNorthMos       =>
        List(gmosScienceArea.imaging)
      case _: GmosSouthMos       =>
        List(gmosScienceArea.imaging)
      case c: GnirsImaging       =>
        c.filters.toList.map(f => gnirsScienceArea.imagingShapeAt(pa, off, c.camera, f.filter))
      case c: GnirsSpectroscopy  =>
        gnirsScienceArea.shapeAt(pa, off, c.fpu, c.camera, c.prism).toList
      case _: Igrins2LongSlit    =>
        List(igrins2ScienceArea.scienceSlitFOV)
      case _: ScorpioImaging     =>
        List(scorpioScienceArea.imagingMode.shapeAt(pa, off))
      case c: ScorpioLongSlit    =>
        List(scorpioScienceArea.longSlitMode.shapeAt(pa, off, c.fpu))
      case c: Visitor            =>
        List(visitorScienceArea.fov(c.scienceFovDiameter))

  /**
   * Whether to search imaging or spectroscopy.
   *
   * `None` leaves the search unrestricted, which is the honest answer for a
   * visitor instrument whose mode does not say which it takes.
   */
  def scienceMode(mode: ObservingMode): Option[ScienceMode] =
    mode match
      case _: DaytimeCalibration => none
      case _: Exchange           => none
      case _: Flamingos2Imaging  => ScienceMode.Imaging.some
      case _: Flamingos2LongSlit => ScienceMode.Spectroscopy.some
      case _: Flamingos2Mos      => ScienceMode.Spectroscopy.some
      case _: GhostIfu           => ScienceMode.Spectroscopy.some
      case _: GmosNorthImaging   => ScienceMode.Imaging.some
      case _: GmosSouthImaging   => ScienceMode.Imaging.some
      case _: GmosNorthLongSlit  => ScienceMode.Spectroscopy.some
      case _: GmosSouthLongSlit  => ScienceMode.Spectroscopy.some
      case _: GmosNorthMos       => ScienceMode.Spectroscopy.some
      case _: GmosSouthMos       => ScienceMode.Spectroscopy.some
      case _: GmosNorthIfu       => ScienceMode.Spectroscopy.some
      case _: GmosSouthIfu       => ScienceMode.Spectroscopy.some
      case _: GnirsImaging       => ScienceMode.Imaging.some
      case _: GnirsSpectroscopy  => ScienceMode.Spectroscopy.some
      case _: Igrins2LongSlit    => ScienceMode.Spectroscopy.some
      case _: ScorpioImaging     => ScienceMode.Imaging.some
      case _: ScorpioLongSlit    => ScienceMode.Spectroscopy.some
      case v: Visitor            =>
        v.mode match
          case VisitorObservingModeType.AlopekeSpeckle
             | VisitorObservingModeType.AlopekeWideField
             | VisitorObservingModeType.ZorroSpeckle
             | VisitorObservingModeType.ZorroWideField   => ScienceMode.Imaging.some
          case VisitorObservingModeType.MaroonX          => ScienceMode.Spectroscopy.some
          case VisitorObservingModeType.VisitorNorth
             | VisitorObservingModeType.VisitorSouth     => none

  /**
   * How wide to search: half the observation's field of view, taken as the
   * angular distance from the science area's origin to its most distant vertex.
   * There is deliberately no minimum, so small-aperture modes search narrowly.
   *
   * `None` when the mode has no Gemini science area to measure.
   */
  def searchRadius(mode: ObservingMode): Option[Angle] =
    scienceAreas(mode)
      .map(_.eval.radius)
      .maximumOption(using Angle.AngleOrder)
      .filter(_.toMicroarcseconds > 0L)

  /**
   * The queries to run for an observation, empty when it cannot be checked at
   * all.
   */
  def queries(
    mode:           ObservingMode,
    explicitBase:   Option[Coordinates],
    asterismCenter: Option[Coordinates],
    asterism:       List[TargetPointing]
  ): List[GoaParams] =
    val params =
      for
        instrument <- mode.instrument
        center     <- searchPointing(explicitBase, asterismCenter, asterism)
        radius     <- searchRadius(mode)
      yield
        val sm = scienceMode(mode)
        equivalenceGroup(instrument).map: i =>
          center match
            case ArchiveSearchPointing.Sidereal(c)    => GoaParams.Sidereal(c, i, radius, sm)
            case ArchiveSearchPointing.NonSidereal(n) => GoaParams.NonSidereal(n.value, i, radius, sm)
    params.orEmpty
