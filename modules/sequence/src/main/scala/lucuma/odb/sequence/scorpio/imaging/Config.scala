// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence.scorpio.imaging

import cats.Eq
import cats.data.NonEmptyList
import cats.derived.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.ScorpioFilter
import lucuma.core.model.ExposureTimeMode
import lucuma.odb.sequence.data.TelescopeConfigGenerator
import lucuma.odb.sequence.syntax.all.*

import java.io.ByteArrayOutputStream
import java.io.DataOutputStream

/**
 * Only the visible arm is configured, one exposure time mode per channel.  All
 * channels are exposed at once, so the offsets apply to every channel.  There
 * are `stepCount` object steps, one per offset.
 */
case class Config(
  stepCount:  PosInt,
  g:          ExposureTimeMode,
  r:          ExposureTimeMode,
  i:          ExposureTimeMode,
  z:          ExposureTimeMode,
  offsets:    TelescopeConfigGenerator,
  skyCount:   NonNegInt,
  skyOffsets: TelescopeConfigGenerator
) derives Eq:

  def exposureTimeModes: NonEmptyList[(ScorpioFilter, ExposureTimeMode)] =
    NonEmptyList.of(
      ScorpioFilter.G -> g,
      ScorpioFilter.R -> r,
      ScorpioFilter.I -> i,
      ScorpioFilter.Z -> z
    )

  /** The positions alone, without the exposure time modes. */
  def offsetHashBytes: Array[Byte] =
    Array.concat(stepCount.hashBytes, offsets.hashBytes, skyCount.hashBytes, skyOffsets.hashBytes)

  def hashBytes: Array[Byte] =
    val bao = new ByteArrayOutputStream(256)
    val out = new DataOutputStream(bao)

    exposureTimeModes.toList.foreach: (_, etm) =>
      out.write(etm.hashBytes)
    out.write(offsetHashBytes)

    out.close()
    bao.toByteArray
