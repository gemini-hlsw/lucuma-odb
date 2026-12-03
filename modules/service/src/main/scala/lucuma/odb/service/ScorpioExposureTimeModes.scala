// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.syntax.all.*
import grackle.Result
import lucuma.core.enums.ScorpioFilter
import lucuma.core.model.ExposureTimeMode
import lucuma.odb.data.OdbError
import lucuma.odb.data.OdbErrorExtensions.*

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
