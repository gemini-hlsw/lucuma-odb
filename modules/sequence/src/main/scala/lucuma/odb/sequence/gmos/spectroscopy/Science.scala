// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence
package gmos
package spectroscopy

import cats.Comparison.*
import cats.Monad
import cats.data.EitherT
import cats.data.NonEmptyList
import cats.data.NonEmptyVector
import cats.data.State
import cats.syntax.applicative.*
import cats.syntax.either.*
import cats.syntax.flatMap.*
import cats.syntax.foldable.*
import cats.syntax.functor.*
import cats.syntax.option.*
import cats.syntax.order.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.numeric.PosLong
import eu.timepit.refined.types.string.NonEmptyString
import fs2.Pure
import fs2.Stream
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.GmosAmpGain
import lucuma.core.enums.GmosAmpReadMode
import lucuma.core.enums.GmosGratingOrder
import lucuma.core.enums.GmosNorthFilter
import lucuma.core.enums.GmosNorthFpu
import lucuma.core.enums.GmosNorthGrating
import lucuma.core.enums.GmosRoi
import lucuma.core.enums.GmosSouthFilter
import lucuma.core.enums.GmosSouthFpu
import lucuma.core.enums.GmosSouthGrating
import lucuma.core.enums.GmosXBinning
import lucuma.core.enums.GmosYBinning
import lucuma.core.enums.ObserveClass
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.SequenceType
import lucuma.core.enums.StepGuideState
import lucuma.core.math.Offset
import lucuma.core.math.Wavelength
import lucuma.core.math.WavelengthDither
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.Observation
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.StepViolation
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.gmos.DynamicConfig.GmosNorth
import lucuma.core.model.sequence.gmos.DynamicConfig.GmosSouth
import lucuma.core.model.sequence.gmos.GmosFpuMask
import lucuma.core.model.sequence.gmos.GmosNodAndShuffle
import lucuma.core.model.sequence.gmos.GmosNodAndShuffleConfig
import lucuma.core.model.sequence.gmos.StaticConfig
import lucuma.core.optics.syntax.lens.*
import lucuma.core.optics.syntax.optional.*
import lucuma.core.syntax.timespan.*
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp
import lucuma.itc.GmosNodAndShuffleParameters
import lucuma.itc.IntegrationTime
import lucuma.odb.data.OdbError
import lucuma.odb.sequence.SmartGcalExpander.Calibration
import lucuma.odb.sequence.data.ProtoStep
import lucuma.odb.sequence.daytimecal.DaytimeCalibration
import lucuma.odb.sequence.util.AtomBuilder
import lucuma.odb.sequence.util.DaytimeSmartGcal
import monocle.Lens

import java.util.UUID


/**
 * GMOS slit-spectroscopy science sequence generation, shared by long slit and
 * MOS.  The two modes differ only in their aperture: MOS steps carry a custom
 * mask where long slit steps carry a builtin FPU.
 *
 * The time is divided up in nominal one hour blocks where each block is
 * associated with a wavelength dither.  Each block is given a nighttime arc and
 * a flat for that configuration followed by as many science datasets as we can
 * fit in an hour of exposure time, distributed across as many selected offset
 * positions as possible.  Calibrations are considered still valid within a
 * block if they are no longer than 1.5 hours old, so there is extra time to
 * complete the hour of science if necessary.
 *
 * Each block is placed in its own atom, but of course that doesn't preclude
 * stopping early.  All science steps for which there are valid calibrations in
 * the block are counted toward completion, regardless of the order that the
 * calibrations and science steps appear in the execution sequence or whether
 * unrelated steps are executed in the atom.
 */
object Science:

  /**
   * Defines how long a calibration remains valid.  After this amount of time,
   * the calibration must be taken again.
   */
  val CalValidityPeriod: TimeSpan =
    90.minuteTimeSpan

  /**
   * The nominal amount of time to spend at one wavelength dither. This will
   * help determine how many exposures we hope to obtain while processing a
   * single "wavelength block".
   */
  val SciencePeriod: TimeSpan =
    1.hourTimeSpan

  /**
   * Exposure time for a twilight flat observation.
   */
  val TwilightExposureTime: TimeSpan =
    30.secondTimeSpan

  extension (t: Timestamp)
    def plusCalValidityPeriod: Timestamp =
      t +| CalValidityPeriod

    def minusCalValidityPeriod: Timestamp =
      t -| CalValidityPeriod

  /** How many darks a nod & shuffle dark observation takes, as in the OT template. */
  val NodAndShuffleDarkCount: Int = 15

  /**
   * The nod & shuffle a sequence is generated with, if its defaults can be
   * worked out.  The science observation nods and shuffles, and its darks
   * shuffle as it does without nodding.  Its other calibrations are taken
   * without it.
   */
  def nodAndShuffle[G, L, U](
    config:  Config[G, L, U],
    calRole: Option[CalibrationRole]
  ): Option[Either[String, GmosNodAndShuffleConfig.Resolved]] =
    calRole match
      case None                              =>
        config.resolvedNodAndShuffle
      case Some(CalibrationRole.DaytimeDark) =>
        config.resolvedNodAndShuffle.map(_.map(r => r.copy(nodAndShuffle = r.nodAndShuffle.forDark)))
      case Some(_)                           =>
        None

  /**
   * The times of a science step.
   *
   * @param exposureμs what the step's detector config carries.  With nod &
   *                   shuffle that is the exposure at each nod position of
   *                   each cycle
   * @param durationμs how long the step takes from start to end, used to
   *                   fill the science period
   */
  final case class StepTime(
    exposureμs: PosLong,
    durationμs: PosLong
  )

  object StepTime:

    def plain(μs: PosLong): StepTime =
      StepTime(μs, μs)

    def nodAndShuffle(resolved: GmosNodAndShuffleConfig.Resolved): Either[String, StepTime] =
      for
        e <- PosLong
               .from(resolved.timePerPosition.toMicroseconds)
               .leftMap(_ => "The nod & shuffle time per position must be positive.")
        d <- PosLong
               .from(resolved.elapsedTime.toMicroseconds)
               .leftMap(_ => "The nod & shuffle step is too long.")
      yield StepTime(e, d)

  private def positionsOnObject(nodAndShuffle: GmosNodAndShuffle): Int =
    List(nodAndShuffle.telescopeConfigA, nodAndShuffle.telescopeConfigB).count(_.purpose === OffsetPurpose.Object)

  /**
   * Nod & shuffle as the ITC needs it.  A step is read out once, so it is the
   * exposure of the calculation, and a sky position leaves the target in the
   * aperture for half of it.
   */
  def nodAndShuffleItcParameters(resolved: GmosNodAndShuffleConfig.Resolved): GmosNodAndShuffleParameters =
    GmosNodAndShuffleParameters(resolved.stepTime, nodToSky = positionsOnObject(resolved.nodAndShuffle) < 2)

  /**
   * How many nod & shuffle steps to take: the count the ITC gives.  It works
   * with whole steps (see `nodAndShuffleItcParameters`), so that is the steps
   * that reach a signal to noise, or the count of a time and count mode.
   *
   * An ITC result frozen before the ITC counted steps is told apart by its
   * exposure time, which is not that of a step.  Its `μs` x `count` is the
   * time on the object, which only a nod position on the object delivers.
   */
  def nodAndShuffleStepCount(
    resolved:     GmosNodAndShuffleConfig.Resolved,
    timeAndCount: Boolean,
    μs:           PosLong,
    count:        PosInt
  ): Either[String, PosInt] =
    val onObject: Int     = positionsOnObject(resolved.nodAndShuffle)
    val inSteps: Boolean  = timeAndCount || μs.value === resolved.stepTime.toMicroseconds
    val perStep: BigInt   = BigInt(onObject) * resolved.timePerPosition.toMicroseconds * resolved.nodAndShuffle.shuffleCycles.value
    val requested: BigInt = BigInt(μs.value) * count.value
    for
      _ <- Either.cond(onObject > 0, (), "At least one nod position must be on the object.")
      _ <- Either.cond(perStep > 0, (), "The nod & shuffle time per position must be positive.")
      n <- if inSteps then count.asRight
           else PosInt.from(((requested + perStep - 1) / perStep).min(Int.MaxValue).toInt).leftMap(_ => "The nod & shuffle step count must be positive.")
    yield n

  // Lens from the step to its telescope offset.
  private def protoStepOffset[D]: Lens[ProtoStep[D], Offset] =
    ProtoStep.telescopeConfig andThen TelescopeConfig.offset

  extension [D](p: ProtoStep[D])
    def withZeroOffset: ProtoStep[D] =
      protoStepOffset.replace(Offset.Zero)(p)

    /**
     * Moves the step to a spatial position.  A step built without guiding stays
     * unguided: that covers the arcs and flats, which are never guided, and the
     * science steps of a calibration whose role forbids it.  Everything else
     * takes the guide state the position asks for.
     */
    def at(tc: TelescopeConfig): ProtoStep[D] =
      val guiding =
        if p.telescopeConfig.guiding === StepGuideState.Disabled then StepGuideState.Disabled
        else tc.guiding
      (ProtoStep.telescopeConfig[D]).replace(tc.copy(guiding = guiding))(p)

  /**
   * Science exposure count goals for a given wavelength dither.
   *
   * @param Δλ          the wavelength dither itself
   * @param index       order in which this wavelength block is executed
   * @param requirement number of science steps per spatial position at this
   *                    wavelength dither
   */
  case class Goal(
    Δλ:          WavelengthDither,
    index:       NonNegInt,
    requirement: Remaining[TelescopeConfig]
  ):
    def description: NonEmptyString =
      NonEmptyString.unsafeFrom(s"${Δλ.toNanometers.value} nm")

  object Goal:

    def compute(
      dithers:    List[WavelengthDither],
      positions:  List[TelescopeConfig],
      expTimeμs:  PosLong,
      frameCount: PosInt
    ): NonEmptyList[Goal] =

      def nel[A](as: List[A], default: A): NonEmptyList[A] =
        NonEmptyList.fromList(as).getOrElse(NonEmptyList.one(default))

      val Δλs     = nel(dithers, WavelengthDither.Zero)
      val ΔλCount = Δλs.size

      val sci            = SciencePeriod.toMicroseconds
      val time           = sci min expTimeμs.value
      val maxExpPerBlock = (sci / time).toInt

      // First figure out how many steps per wavelength dither to assign.

      val frameCountPerDither =
        NonEmptyList.fromListUnsafe:
          if frameCount.value <= (ΔλCount * maxExpPerBlock) then
            // Spread the exposures we have as much as possible over the dithers.
            val base  = frameCount.value / ΔλCount
            val extra = frameCount.value % ΔλCount
            List.tabulate(ΔλCount): Δλidx =>
              base + (if Δλidx < extra then 1 else 0)
          else
            // Try to fill as many blocks as possible
            val fullBlocks = frameCount.value / maxExpPerBlock
            val base       = fullBlocks / ΔλCount * maxExpPerBlock
            List.tabulate(ΔλCount): Δλidx =>
              val extra = Δλidx.comparison(fullBlocks % ΔλCount) match
                case LessThan    => maxExpPerBlock
                case EqualTo     => frameCount.value % maxExpPerBlock
                case GreaterThan => 0
              base + extra

      // Now spread the positions around as well as possible across the dithers.

      val qs      = nel(positions, TelescopeConfig(Offset.Zero, StepGuideState.Enabled, OffsetPurpose.Object))
      val qCount  = qs.size

      val runningSums =
        NonEmptyList.fromListUnsafe:
          frameCountPerDither.toList.scanLeft(0)(_ + _).init

      Δλs
        .zip(frameCountPerDither)
        .zip(runningSums)
        .zipWithIndex
        .map { case (((dither, n), sum), idx) =>
          val base   = n / qCount
          val extra  = n % qCount

          // Start with 'base' steps (i.e., exposures) for every offset
          val counts = Array.fill(qCount)(base)

          // Figure out where to put the extras.  We'd like to spread them
          // across dithers as evenly as we can.
          (0 until extra).foreach: j =>
            counts((j + sum) % qCount) += 1

          Goal(dither, NonNegInt.unsafeFrom(idx), Remaining.from(qs.toList.zip(counts)))
        }

  end Goal

  /**
   * A description of the steps (arcs, flats, and science) that are associated
   * with a wavelength goal.  The collections of steps is executed together in
   * a block, or "atom".  Nominally, each block will contain an arc, a flat,
   * and as many science datasets as we can fit in a single hour.
   *
   * @param goal wavelength dither and count of science datasets we seek for
   *             the observation as a whole
   * @param arcs typically a single arc calibration, but smart gcal sometimes
   *             prescribes multiple concrete arcs per smart arc
   * @param flats typically a single flat calibration, but smart gcal sometimes
   *              prescribes multiple concrete flats per smart flat
   * @param science an instance of the science step that should be repeated
   */
  final case class StepDefinition[D](
    goal:    Goal,
    arcs:    List[ProtoStep[D]], // all with offset 0
    flats:   List[ProtoStep[D]], // all with offset 0
    science: ProtoStep[D]        // all with offset 0
  ):
    val arcCounts:  Map[ProtoStep[D], NonNegInt] = StepDefinition.calCounts(arcs)
    val flatCounts: Map[ProtoStep[D], NonNegInt] = StepDefinition.calCounts(flats)
    val allCals: List[ProtoStep[D]] = arcs ++ flats
    val allCalsCounts: Map[ProtoStep[D], NonNegInt]  = arcCounts ++ flatCounts

  object StepDefinition:

    private def calCounts[D](cal: List[ProtoStep[D]]): Map[ProtoStep[D], NonNegInt] =
      cal.groupMapReduce(identity)(_ => 1)(_ + _)
        .view
        .mapValues(NonNegInt.unsafeFrom)
        .toMap

    sealed trait Computer[D, G, L, U] extends GmosSequenceState[D, G, L, U]:

      def setup(config: Config[G, L, U], time: TimeSpan): State[D, Unit] =
        for {
          _ <- optics.exposure    := time
          _ <- optics.grating     := (config.grating, GmosGratingOrder.One, config.centralWavelength).some
          _ <- optics.filter      := config.filter
          _ <- optics.fpu         := config.fpuMask.some

          _ <- optics.xBin        := config.xBin
          _ <- optics.yBin        := config.yBin
          _ <- optics.ampReadMode := config.ampReadMode
          _ <- optics.ampGain     := config.ampGain

          _ <- optics.roi         := config.roi
        } yield ()

      /**
       * Creates the step definitions.  A calibration without a smart gcal
       * definition matching the `config` is left out and reported.
       *
       * @param expander  smart gcal expander for GMOS (north or south as
       *                  appropriate)
       * @param config    observation configuration
       * @param stepTime  exposure time of a science step and how long it
       *                  takes
       * @param frameCount total frame (step) count prescribed by the ITC
       * @param calRole   calibration role, which determines whether arcs and/or
       *                  flats are needed
       */
      def compute[F[_]: Monad, S](
        static:     S,
        expander:   SmartGcalExpander[F, S, D],
        config:     Config[G, L, U],
        stepTime:   StepTime,
        frameCount: PosInt,
        calRole:    Option[CalibrationRole]
      ): F[(List[StepViolation], NonEmptyList[StepDefinition[D]])] =

        val λ            = config.centralWavelength
        val isTwilight   = calRole.contains(CalibrationRole.Twilight)
        val includeFlats = !isTwilight
        val includeArcs  = calRole.isEmpty
        val goals        = Goal.compute(config.wavelengthDithers, config.telescopeConfigs.toList, stepTime.durationμs, frameCount)
        val gcalClass    = calRole.gcalClass
        val sciClass     = calRole.sciClass
        val sciGuiding   = calRole.sciGuiding

        def define(g: Goal): F[(List[StepViolation], StepDefinition[D])] =
          val (smartArc, smartFlat, science) =
            eval:
              for
                _ <- setup(config, TimeSpan.unsafeFromMicroseconds(stepTime.exposureμs.value))
                _ <- optics.wavelength := λ.offset(g.Δλ).getOrElse(λ)
                a <- arcStep(TelescopeConfig(Offset.Zero, StepGuideState.Disabled, OffsetPurpose.Object), gcalClass)
                f <- flatStep(TelescopeConfig(Offset.Zero, StepGuideState.Disabled, OffsetPurpose.Object), gcalClass)
                s <- scienceStep(TelescopeConfig(Offset.Zero, sciGuiding, OffsetPurpose.Object), sciClass)
              yield (a, f, s)

          def expand(include: Boolean, step: ProtoStep[D], calibration: Calibration): F[(List[StepViolation], List[ProtoStep[D]])] =
            if include then expander.expandOrReport(static, step, calibration)
            else Monad[F].pure((Nil, Nil))

          for
            (fv, fs) <- expand(includeFlats, smartFlat, Calibration.SpectroscopicFlat)
            (av, as) <- expand(includeArcs, smartArc, Calibration.Arc)
          yield (fv ++ av, StepDefinition(g, as, fs, science))

        goals.traverse(define).map(ds => (ds.foldMap(_._1), ds.map(_._2)))

      /**
       * The arcs of a daytime arc calibration: one smart GCAL arc per wavelength
       * dither, at that dither's wavelength.
       */
      def daytimeArcs(config: Config[G, L, U]): NonEmptyList[ProtoStep[D]] =
        val λ       = config.centralWavelength
        val dithers = NonEmptyList.fromList(config.wavelengthDithers).getOrElse(NonEmptyList.one(WavelengthDither.Zero))

        dithers.map: Δλ =>
          eval:
            for
              _ <- setup(config, TimeSpan.Zero)
              _ <- optics.wavelength := λ.offset(Δλ).getOrElse(λ)
              a <- arcStep(TelescopeConfig(Offset.Zero, StepGuideState.Disabled, OffsetPurpose.Object), ObserveClass.DayCal)
            yield a

      /**
       * The darks of a nod & shuffle dark calibration.  They read out as the
       * science does and expose for its time per position.  The rest is as
       * in the OT template: through the mirror and r, with no focal plane unit.
       */
      def nodAndShuffleDarks(config: Config[G, L, U], timePerPosition: TimeSpan): NonEmptyList[ProtoStep[D]] =
        val dark = eval:
          for
            _ <- setup(config, timePerPosition)
            _ <- optics.grating := none[(G, GmosGratingOrder, Wavelength)]
            _ <- optics.filter  := rFilter.some
            _ <- optics.fpu     := none[GmosFpuMask[U]]
            d <- step(ProtoStep(_, StepConfig.Dark, TelescopeConfig(Offset.Zero, StepGuideState.Disabled, OffsetPurpose.Object), ObserveClass.DayCal))
          yield d
        NonEmptyList(dark, List.fill(NodAndShuffleDarkCount - 1)(dark))

      def rFilter: L

      /**
       * The flat of a MOS mask flat: the mask imaged through the mirror and r,
       * full frame, unbinned, fast read and low gain.
       */
      def mosMaskFlat(config: Config[G, L, U]): NonEmptyList[ProtoStep[D]] =
        val flat = eval:
          for
            _ <- optics.exposure    := TimeSpan.Zero
            _ <- optics.grating     := none[(G, GmosGratingOrder, Wavelength)]
            _ <- optics.filter      := rFilter.some
            _ <- optics.fpu         := config.fpuMask.some
            _ <- optics.xBin        := GmosXBinning.One
            _ <- optics.yBin        := GmosYBinning.One
            _ <- optics.ampReadMode := GmosAmpReadMode.Fast
            _ <- optics.ampGain     := GmosAmpGain.Low
            _ <- optics.roi         := GmosRoi.FullFrame
            f <- flatStep(TelescopeConfig(Offset.Zero, StepGuideState.Disabled, OffsetPurpose.Object), ObserveClass.DayCal)
          yield f
        NonEmptyList.one(flat)

    end Computer

    object North extends GmosNorthSequenceState
                    with Computer[GmosNorth, GmosNorthGrating, GmosNorthFilter, GmosNorthFpu]:
      val rFilter: GmosNorthFilter = GmosNorthFilter.RPrime

    object South extends GmosSouthSequenceState
                    with Computer[GmosSouth, GmosSouthGrating, GmosSouthFilter, GmosSouthFpu]:
      val rFilter: GmosSouthFilter = GmosSouthFilter.RPrime
  end StepDefinition

  /**
   * Dither collects information associated with generation of steps for a
   * single wavelength dither.
   */
  case class Dither[D](
    definition: StepDefinition[D],
    remaining:  Remaining[TelescopeConfig]
  ):
    /** The description of this block (as taken from the goal / adjustment). */
    def desc: NonEmptyString =
      definition.goal.description

    /** Decreases the remaining count for each position in the map. */
    def complete(m: Map[TelescopeConfig, Int]): Dither[D] =
      copy(remaining = remaining.decrementAll(m))

    /**
     * Generates a full wavelength block.
     */
    def generateFullBlock(blockSize: PosInt): (Dither[D], List[ProtoStep[D]]) =
      // When we generate a step, it is for a particular position which must be
      // set.  In the step definition, cals and science datasets are stored
      // with zero offsets.
      def setTc(steps: List[(ProtoStep[D], TelescopeConfig)]): List[ProtoStep[D]] =
        steps.map((step, tc) => step.at(tc))

      val (qs, remainingʹ) = remaining.take(blockSize.value)
      (
        copy(remaining = remainingʹ),
         qs.headOption match
           case None    => List.empty[ProtoStep[D]]
           case Some(q) => setTc(definition.allCals.tupleRight(q) ++ List.fill(qs.size)(definition.science).zip(qs))
      )

  end Dither

  object Dither:
    def init[D](definition: StepDefinition[D]): Dither[D] =
      Dither(definition, definition.goal.requirement)

  /**
   * The science generator keeps up with an ordered list of block records, and
   * works to compute the number of valid science steps have been obtained for
   * each block as step records are added.  When all step records are accounted
   * for, we ask for the remaining steps to fill out the block and follow it up
   * with all remaining steps.
   */
  private case class ScienceGenerator[S, D](
    estimator:   StepTimeEstimateCalculator[S, D],
    static:      S,
    atomBuilder: AtomBuilder[D],
    expMicroSec: PosLong,
    dithers:     NonEmptyVector[Dither[D]]
  ) extends SequenceGenerator[D]:

    val sci            = SciencePeriod.toMicroseconds
    val time           = sci min expMicroSec.value
    val maxExpPerBlock = PosInt.unsafeFrom((sci / time).toInt)
    val length: Int    = dithers.length

    override def generate: Stream[Pure, Atom[D]] =
      Stream
        .iterate(0)(pos => (pos + 1) % length)
        .mapAccumulate((dithers, 0, StepTimeEstimateCalculator.Last.empty[D])) { case ((ds, aix, cs), pos) =>
          val dither      = ds.getUnsafe(pos)
          val (dʹ, steps) = dither.generateFullBlock(maxExpPerBlock)
          val (csʹ, atom) = atomBuilder.buildOption(dither.desc.some, aix, 0, steps).run(cs).value
          val dsʹ         = ds.updatedUnsafe(pos, dʹ)
          ((dsʹ, aix + 1, csʹ), atom)
        }
        .takeThrough { case ((ds, _, _), _) => ds.foldMap(_.remaining.total.value) > 0 }
        .collect { case (_, Some(atom)) => atom}

  end ScienceGenerator

  private object ScienceGenerator:

    // A spectrophotometric standard, and the daytime arc that copies its mode,
    // takes the steps SpecPhotDithers picks from its dithers.  The calibration
    // sync stores those steps on the standard, so this normally leaves them as
    // they are.
    //
    // A twilight deliberately keeps its older rule, which sc-10795 did not
    // change: a single step unless one of its own dithers is over a tenth of
    // the coverage, and then all of them.  Its dithers are always the
    // grating's defaults (the calibration sync never sets them), so in
    // practice it takes one step, even when the standard for the same
    // configuration takes three.
    private def calibrationObservationConfig[G, L, U](
      c:       Config[G, L, U],
      calRole: CalibrationRole
    ): Config[G, L, U] =
      val dithers = calRole match
        case CalibrationRole.SpectroPhotometric | CalibrationRole.DaytimeArc =>
          SpecPhotDithers(c.wavelengthDithers, c.coverage)
        case _                                                               =>
          val limit = c.coverage.toPicometers.value.value / 10.0
          if c.wavelengthDithers.exists(_.toPicometers.value.abs > limit) then c.wavelengthDithers
          else List(WavelengthDither.Zero)
      c.withWavelengthDithers(dithers.some)
       .withTelescopeConfigs(NonEmptyList.one(TelescopeConfig(Offset.Zero, StepGuideState.Enabled, OffsetPurpose.Object)))

    def instantiate[F[_]: Monad, S, D, G, L, U](
      oid:       Observation.Id,
      estimator: StepTimeEstimateCalculator[S, D],
      static:    S,
      namespace: UUID,
      expander:  SmartGcalExpander[F, S, D],
      stepDef:   StepDefinition.Computer[D, G, L, U],
      modeName:  String,
      config:    Config[G, L, U],
      time:      Either[OdbError, IntegrationTime],
      calRole:   Option[CalibrationRole]
    ): F[Either[OdbError, SequenceGenerator[D]]] =
      // A daytime arc has no ITC: its exposures come from SmartGcal.
      if calRole.contains(CalibrationRole.DaytimeArc) then
        DaytimeSmartGcal.sequence(oid, estimator, static, namespace, expander, Calibration.Arc, stepDef.daytimeArcs(calibrationObservationConfig(config, CalibrationRole.DaytimeArc)))
      else if calRole.contains(CalibrationRole.DaytimeMaskImage) then
        DaytimeSmartGcal.sequence(oid, estimator, static, namespace, expander, Calibration.ImagingFlat, stepDef.mosMaskFlat(config))
      // Nod & shuffle darks have no ITC either: they expose for the time per
      // position of the science they calibrate.
      else if calRole.contains(CalibrationRole.DaytimeDark) then
        config.resolvedNodAndShuffle
          .toRight("A nod & shuffle dark needs the nod & shuffle option.")
          .flatten
          .bimap(
            m => OdbError.SequenceUnavailable(oid, s"Could not generate a sequence for $oid: $m".some),
            resolved =>
              DaytimeCalibration.generator(
                estimator,
                static,
                namespace,
                DaytimeCalibration.singleAtom(stepDef.nodAndShuffleDarks(config, resolved.timePerPosition).toList)
              )
          )
          .pure[F]
      else
        def sequenceUnavailable(m: String): OdbError =
          OdbError.SequenceUnavailable(oid, s"Could not generate a sequence for $oid: $m".some)

        def extractTime: Either[OdbError, (PosLong, PosInt)] =
          time.flatMap: t =>
            PosLong
              .from(t.exposureTime.toNonNegMicroseconds.value)
              .bimap(
                _  => sequenceUnavailable(s"$modeName science requires a positive exposure time."),
                μs => (μs, t.frameCount)
              )

        // Adjust the config and integration time according to the calibration role.
        val configAndTime = calRole match
          case None                                     =>
            extractTime.tupleLeft(config)

          case Some(CalibrationRole.SpectroPhotometric) =>
            val configʹ = calibrationObservationConfig(config, CalibrationRole.SpectroPhotometric)
            extractTime.map: (μs, _) =>
              (configʹ, (μs, PosInt.unsafeFrom(configʹ.wavelengthDithers.length.max(1))))

          case Some(CalibrationRole.Twilight)           =>
            val configʹ = calibrationObservationConfig(config, CalibrationRole.Twilight)
            val μs      = PosLong.unsafeFrom(TwilightExposureTime.toMicroseconds)
            val n       = PosInt.unsafeFrom(configʹ.wavelengthDithers.length.max(1))
            (configʹ, (μs, n)).asRight[OdbError]

          case Some(c)                                  =>
            sequenceUnavailable(s"$modeName ${c.tag} not implemented").asLeft

        // With nod & shuffle one step holds every cycle at a single telescope
        // position: the nod positions are in the static config.
        val configAndStepTime: Either[OdbError, (Config[G, L, U], StepTime, PosInt)] =
          configAndTime.flatMap:
            case (configʹ, (μs, n)) =>
              nodAndShuffle(config, calRole) match
                case None     =>
                  (configʹ, StepTime.plain(μs), n).asRight
                case Some(ns) =>
                  val timeAndCount: Boolean = ExposureTimeMode.timeAndCount.getOption(config.exposureTimeMode).isDefined
                  (for
                    resolved <- ns
                    stepTime <- StepTime.nodAndShuffle(resolved)
                    steps    <- nodAndShuffleStepCount(resolved, timeAndCount, μs, n)
                  yield (configʹ.withTelescopeConfigs(NonEmptyList.one(TelescopeConfig.Default)), stepTime, steps))
                    .leftMap(sequenceUnavailable)

        // If a step is longer than the science period, there will never be
        // time enough to do any science steps.
        val tooLong: String =
          nodAndShuffle(config, calRole).fold(s"Exposure times over ${SciencePeriod.toMinutes} minutes are not supported."): _ =>
            s"Nod & shuffle steps over ${SciencePeriod.toMinutes} minutes, cycles and their overheads included, are not supported."

        val configAndStepTimeʹ = configAndStepTime.filterOrElse(
          _._2.durationμs.value <= SciencePeriod.toMicroseconds,
          sequenceUnavailable(tooLong)
        )

        // Compute the generator
        val result = for
          (configʹ, stepTime, n) <- EitherT.fromEither[F](configAndStepTimeʹ)
          (missing, defs)        <- EitherT.liftF(stepDef.compute(static, expander, configʹ, stepTime, n, calRole))
        yield ScienceGenerator(
          estimator,
          static,
          AtomBuilder.instantiate(estimator, static, namespace, SequenceType.Science),
          stepTime.durationμs,
          defs.map(Dither.init).toNev
        ).reporting(missing)

        result.value
    end instantiate

  end ScienceGenerator

  def gmosNorth[F[_]: Monad](
    observationId: Observation.Id,
    estimator:     StepTimeEstimateCalculator[StaticConfig.GmosNorth, GmosNorth],
    static:        StaticConfig.GmosNorth,
    namespace:     UUID,
    expander:      SmartGcalExpander[F, StaticConfig.GmosNorth, GmosNorth],
    modeName:      String,
    config:        Config[GmosNorthGrating, GmosNorthFilter, GmosNorthFpu],
    time:          Either[OdbError, IntegrationTime],
    calRole:       Option[CalibrationRole]
  ): F[Either[OdbError, SequenceGenerator[GmosNorth]]] =
    ScienceGenerator.instantiate(observationId, estimator, static, namespace, expander, StepDefinition.North, modeName, config, time, calRole)

  def gmosSouth[F[_]: Monad](
    observationId: Observation.Id,
    estimator:     StepTimeEstimateCalculator[StaticConfig.GmosSouth, GmosSouth],
    static:        StaticConfig.GmosSouth,
    namespace:     UUID,
    expander:      SmartGcalExpander[F, StaticConfig.GmosSouth, GmosSouth],
    modeName:      String,
    config:        Config[GmosSouthGrating, GmosSouthFilter, GmosSouthFpu],
    time:          Either[OdbError, IntegrationTime],
    calRole:       Option[CalibrationRole]
  ): F[Either[OdbError, SequenceGenerator[GmosSouth]]] =
    ScienceGenerator.instantiate(observationId, estimator, static, namespace, expander, StepDefinition.South, modeName, config, time, calRole)
