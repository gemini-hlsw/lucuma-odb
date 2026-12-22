// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package input

import cats.data.NonEmptyList
import cats.syntax.parallel.*
import eu.timepit.refined.types.numeric.PosInt
import grackle.Result
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.ScorpioChannelSelection
import lucuma.core.enums.ScorpioFilter
import lucuma.core.model.ExposureTimeMode
import lucuma.odb.graphql.binding.*

object ScorpioImagingInput:

  private val ModeName: String =
    "SCORPIO Imaging"

  private def checkChannelSelection(channelSelection: Option[ScorpioChannelSelection]): Result[Unit] =
    ScorpioChannelInput.checkChannelSelection(ModeName, channelSelection)

  case class Create(
    stepCount:  PosInt,
    g:          Option[ExposureTimeMode],
    r:          Option[ExposureTimeMode],
    i:          Option[ExposureTimeMode],
    z:          Option[ExposureTimeMode],
    pattern:    ImagingPatternInput = ImagingPatternInput.Default,
    roundUp:    Boolean             = false
  ):
    def observingModeType: ObservingModeType =
      ObservingModeType.ScorpioImaging

    def exposureTimeModes: NonEmptyList[(ScorpioFilter, Option[ExposureTimeMode])] =
      ScorpioChannelInput.createExposureTimeModes(g, r, i, z)

  object Create:

    val Binding: Matcher[Create] =
      ObjectFieldsBinding.rmap:
        case List(
          ScorpioChannelSelectionBinding.NonNullable("channelSelection", rChannelSelection),
          PosIntBinding.NonNullable("stepCount", rStepCount),
          ExposureTimeModeInput.Binding.NonNullable("g", rG),
          ExposureTimeModeInput.Binding.NonNullable("r", rR),
          ExposureTimeModeInput.Binding.NonNullable("i", rI),
          ExposureTimeModeInput.Binding.NonNullable("z", rZ),
          ImagingPatternInput.Binding.NonNullable("pattern", rPattern),
          BooleanBinding.NonNullable("roundUp", rRoundUp)
        ) =>
          val rChannelSelectionʹ = rChannelSelection.flatMap(checkChannelSelection)
          (rChannelSelectionʹ, rStepCount, rG, rR, rI, rZ, rPattern, rRoundUp).parMapN: (_, c, g, r, i, z, p, u) =>
            Create(
              c.getOrElse(PosInt.MinValue),
              g, r, i, z,
              p.getOrElse(ImagingPatternInput.Default),
              u.getOrElse(false)
            )

  case class Edit(
    stepCount:  Option[PosInt],
    g:          Option[ExposureTimeMode],
    r:          Option[ExposureTimeMode],
    i:          Option[ExposureTimeMode],
    z:          Option[ExposureTimeMode],
    pattern:    Option[ImagingPatternInput],
    roundUp:    Option[Boolean]
  ):
    def observingModeType: ObservingModeType =
      ObservingModeType.ScorpioImaging

    def exposureTimeModes: List[(ScorpioFilter, ExposureTimeMode)] =
      ScorpioChannelInput.editExposureTimeModes(g, r, i, z)

    def toCreate: Result[Create] =
      Result(
        Create(
          stepCount.getOrElse(PosInt.MinValue),
          g, r, i, z,
          pattern.getOrElse(ImagingPatternInput.Default),
          roundUp.getOrElse(false)
        )
      )

  object Edit:

    val Binding: Matcher[Edit] =
      ObjectFieldsBinding.rmap:
        case List(
          ScorpioChannelSelectionBinding.NonNullable("channelSelection", rChannelSelection),
          PosIntBinding.NonNullable("stepCount", rStepCount),
          ExposureTimeModeInput.Binding.NonNullable("g", rG),
          ExposureTimeModeInput.Binding.NonNullable("r", rR),
          ExposureTimeModeInput.Binding.NonNullable("i", rI),
          ExposureTimeModeInput.Binding.NonNullable("z", rZ),
          ImagingPatternInput.Binding.NonNullable("pattern", rPattern),
          BooleanBinding.NonNullable("roundUp", rRoundUp)
        ) =>
          val rChannelSelectionʹ = rChannelSelection.flatMap(checkChannelSelection)
          (rChannelSelectionʹ, rStepCount, rG, rR, rI, rZ, rPattern, rRoundUp).parMapN: (_, c, g, r, i, z, p, u) =>
            Edit(c, g, r, i, z, p, u)
