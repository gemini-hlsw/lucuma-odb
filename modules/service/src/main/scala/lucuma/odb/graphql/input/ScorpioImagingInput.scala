// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package input

import cats.data.NonEmptyList
import cats.syntax.parallel.*
import eu.timepit.refined.types.numeric.NonNegInt
import grackle.Result
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.ScorpioChannelSelection
import lucuma.core.enums.ScorpioFilter
import lucuma.core.model.ExposureTimeMode
import lucuma.odb.data.Nullable
import lucuma.odb.graphql.binding.*

object ScorpioImagingInput:

  private val ModeName: String =
    "SCORPIO Imaging"

  private def checkChannelSelection(channelSelection: Option[ScorpioChannelSelection]): Result[Unit] =
    ScorpioChannelInput.checkChannelSelection(ModeName, channelSelection)

  private def createOffsets(offsets: Nullable[TelescopeConfigGeneratorInput]): TelescopeConfigGeneratorInput =
    offsets.toOption.getOrElse(TelescopeConfigGeneratorInput.NoGeneratorInput)

  case class Create(
    g:          Option[ExposureTimeMode],
    r:          Option[ExposureTimeMode],
    i:          Option[ExposureTimeMode],
    z:          Option[ExposureTimeMode],
    offsets:    TelescopeConfigGeneratorInput = TelescopeConfigGeneratorInput.NoGeneratorInput,
    skyCount:   NonNegInt                     = NonNegInt.MinValue,
    skyOffsets: TelescopeConfigGeneratorInput = TelescopeConfigGeneratorInput.NoGeneratorInput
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
          ExposureTimeModeInput.Binding.NonNullable("g", rG),
          ExposureTimeModeInput.Binding.NonNullable("r", rR),
          ExposureTimeModeInput.Binding.NonNullable("i", rI),
          ExposureTimeModeInput.Binding.NonNullable("z", rZ),
          TelescopeConfigGeneratorInput.Binding.Nullable("offsets", rOffsets),
          NonNegIntBinding.NonNullable("skyCount", rSkyCount),
          TelescopeConfigGeneratorInput.Binding.Nullable("skyOffsets", rSkyOffsets)
        ) =>
          val rChannelSelectionʹ = rChannelSelection.flatMap(checkChannelSelection)
          (rChannelSelectionʹ, rG, rR, rI, rZ, rOffsets, rSkyCount, rSkyOffsets).parMapN: (_, g, r, i, z, o, n, s) =>
            Create(
              g, r, i, z,
              createOffsets(o),
              n.getOrElse(NonNegInt.MinValue),
              s.toOption.getOrElse(TelescopeConfigGeneratorInput.NoGeneratorInput)
            )

  case class Edit(
    g:          Option[ExposureTimeMode],
    r:          Option[ExposureTimeMode],
    i:          Option[ExposureTimeMode],
    z:          Option[ExposureTimeMode],
    offsets:    Nullable[TelescopeConfigGeneratorInput],
    skyCount:   Option[NonNegInt],
    skyOffsets: Nullable[TelescopeConfigGeneratorInput]
  ):
    def observingModeType: ObservingModeType =
      ObservingModeType.ScorpioImaging

    def exposureTimeModes: List[(ScorpioFilter, ExposureTimeMode)] =
      ScorpioChannelInput.editExposureTimeModes(g, r, i, z)

    def toCreate: Result[Create] =
      Result(
        Create(
          g, r, i, z,
          createOffsets(offsets),
          skyCount.getOrElse(NonNegInt.MinValue),
          skyOffsets.toOption.getOrElse(TelescopeConfigGeneratorInput.NoGeneratorInput)
        )
      )

  object Edit:

    val Binding: Matcher[Edit] =
      ObjectFieldsBinding.rmap:
        case List(
          ScorpioChannelSelectionBinding.NonNullable("channelSelection", rChannelSelection),
          ExposureTimeModeInput.Binding.NonNullable("g", rG),
          ExposureTimeModeInput.Binding.NonNullable("r", rR),
          ExposureTimeModeInput.Binding.NonNullable("i", rI),
          ExposureTimeModeInput.Binding.NonNullable("z", rZ),
          TelescopeConfigGeneratorInput.Binding.Nullable("offsets", rOffsets),
          NonNegIntBinding.NonNullable("skyCount", rSkyCount),
          TelescopeConfigGeneratorInput.Binding.Nullable("skyOffsets", rSkyOffsets)
        ) =>
          val rChannelSelectionʹ = rChannelSelection.flatMap(checkChannelSelection)
          (rChannelSelectionʹ, rG, rR, rI, rZ, rOffsets, rSkyCount, rSkyOffsets).parMapN: (_, g, r, i, z, o, n, s) =>
            Edit(g, r, i, z, o, n, s)
