// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.data.NonEmptyList
import cats.syntax.all.*
import grackle.Result
import lucuma.core.enums.ScorpioFilter
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.Observation
import lucuma.odb.data.OdbError
import lucuma.odb.data.OdbErrorExtensions.*
import lucuma.odb.syntax.exposureTimeMode.*
import lucuma.odb.util.Codecs.*
import skunk.*
import skunk.implicits.*

/** Exposure time mode rules shared by the SCORPIO observing modes. */
object ScorpioExposureTimeModes:

  type ChannelModes = List[(ScorpioFilter, ExposureTimeMode)]

  // Channels read out by one detector controller cannot be exposed differently.
  val SharedControllers: List[(ScorpioFilter, ScorpioFilter)] =
    List(ScorpioFilter.G -> ScorpioFilter.R, ScorpioFilter.I -> ScorpioFilter.Z)

  def controllerPartner(channel: ScorpioFilter): Option[ScorpioFilter] =
    SharedControllers.collectFirst:
      case (`channel`, b) => b
      case (a, `channel`) => a

  /** A channel edited alone takes its controller partner along. */
  def partners(modes: ChannelModes): ChannelModes =
    modes.flatMap: (channel, etm) =>
      controllerPartner(channel)
        .filterNot(p => modes.exists(_._1 === p))
        .tupleRight(etm)

  private def failure(msg: String): Result[Unit] =
    OdbError.InvalidArgument(msg.some).asFailure

  private def timeAndCount(modeName: String, modes: ChannelModes): Result[Unit] =
    failure(s"$modeName requires time and count exposure time modes.")
      .unlessA(modes.forall((_, etm) => ExposureTimeMode.timeAndCount.getOption(etm).isDefined))

  private def sharedController(modes: ChannelModes, a: ScorpioFilter, b: ScorpioFilter): Result[Unit] =
    def exposure(f: ScorpioFilter) =
      modes
        .collectFirst { case (`f`, etm) => etm }
        .flatMap(ExposureTimeMode.timeAndCount.getOption)
        .map(tc => (tc.time, tc.count.value))

    failure(s"The SCORPIO ${a.shortName} and ${b.shortName} channels share a detector controller and must have the same exposure time and count.")
      .unlessA((exposure(a), exposure(b)).mapN(_ === _).getOrElse(true))

  /** A channel missing from `modes` is not compared with its partner. */
  def validate(modeName: String, modes: ChannelModes): Result[Unit] =
    timeAndCount(modeName, modes) *>
      SharedControllers.traverse_((a, b) => sharedController(modes, a, b))

  def etmIdColumn(channel: ScorpioFilter): String =
    s"c_${channel.tag.toLowerCase}_exposure_time_mode_id"

  def updateEtm(
    modeTable: String,
    which:     NonEmptyList[Observation.Id],
    channel:   ScorpioFilter,
    update:    ExposureTimeMode
  ): AppliedFragment =
    sql"""
      UPDATE t_exposure_time_mode e
      SET c_exposure_time_mode = $exposure_time_mode_type,
          c_signal_to_noise    = ${signal_to_noise.opt},
          c_signal_to_noise_at = $wavelength_pm,
          c_exposure_time      = ${time_span.opt},
          c_exposure_count     = ${int4_pos.opt}
      FROM #$modeTable s
      WHERE s.c_observation_id         = e.c_observation_id
        AND s.#${etmIdColumn(channel)} = e.c_exposure_time_mode_id
        AND """.apply(
      update.modeType,
      update.signalToNoise,
      update.at,
      update.exposureTime,
      update.frameCount
    ) |+| observationIdIn(which, "e".some)

  // Copies the exposure time and count, leaving the channel's own wavelength.
  def updateExposure(
    modeTable: String,
    which:     NonEmptyList[Observation.Id],
    channel:   ScorpioFilter,
    update:    ExposureTimeMode
  ): AppliedFragment =
    sql"""
      UPDATE t_exposure_time_mode e
      SET c_exposure_time  = ${time_span.opt},
          c_exposure_count = ${int4_pos.opt}
      FROM #$modeTable s
      WHERE s.c_observation_id         = e.c_observation_id
        AND s.#${etmIdColumn(channel)} = e.c_exposure_time_mode_id
        AND """.apply(
      update.exposureTime,
      update.frameCount
    ) |+| observationIdIn(which, "e".some)
