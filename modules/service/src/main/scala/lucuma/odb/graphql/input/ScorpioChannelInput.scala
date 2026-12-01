// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package input

import cats.data.NonEmptyList
import cats.syntax.eq.*
import cats.syntax.functor.*
import grackle.Result
import lucuma.core.enums.ScorpioChannelSelection
import lucuma.core.enums.ScorpioFilter
import lucuma.core.model.ExposureTimeMode

/** Channel inputs shared by the SCORPIO observing modes. */
object ScorpioChannelInput:

  def checkChannelSelection(
    modeName:         String,
    channelSelection: Option[ScorpioChannelSelection]
  ): Result[Unit] =
    channelSelection.filterNot(_ === ScorpioChannelSelection.VisOnly).fold(Result.unit): a =>
      Result.failure(s"$modeName only supports the VIS_ONLY channel selection, not ${a.tag.toUpperCase}")

  // A channel left out takes its controller partner's mode before the requirements'.
  def createExposureTimeModes(
    g: Option[ExposureTimeMode],
    r: Option[ExposureTimeMode],
    i: Option[ExposureTimeMode],
    z: Option[ExposureTimeMode]
  ): NonEmptyList[(ScorpioFilter, Option[ExposureTimeMode])] =
    NonEmptyList.of(
      ScorpioFilter.G -> g.orElse(r),
      ScorpioFilter.R -> r.orElse(g),
      ScorpioFilter.I -> i.orElse(z),
      ScorpioFilter.Z -> z.orElse(i)
    )

  def editExposureTimeModes(
    g: Option[ExposureTimeMode],
    r: Option[ExposureTimeMode],
    i: Option[ExposureTimeMode],
    z: Option[ExposureTimeMode]
  ): List[(ScorpioFilter, ExposureTimeMode)] =
    List(
      g.tupleLeft(ScorpioFilter.G),
      r.tupleLeft(ScorpioFilter.R),
      i.tupleLeft(ScorpioFilter.I),
      z.tupleLeft(ScorpioFilter.Z)
    ).flatten
