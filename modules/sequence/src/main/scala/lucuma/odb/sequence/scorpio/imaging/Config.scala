// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence.scorpio.imaging

import cats.Eq
import cats.data.NonEmptyList
import cats.derived.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.ScorpioFilter
import lucuma.core.model.ExposureTimeMode
import lucuma.odb.sequence.imaging.OffsetPattern
import lucuma.odb.sequence.syntax.all.*

import java.io.ByteArrayOutputStream
import java.io.DataOutputStream

/**
 * Only the visible arm is configured, one exposure time mode per channel.  All
 * channels are exposed at once, so the pattern applies to every channel.  There
 * are `stepCount` object steps, one per object position.
 */
case class Config(
  stepCount:  PosInt,
  g:          ExposureTimeMode,
  r:          ExposureTimeMode,
  i:          ExposureTimeMode,
  z:          ExposureTimeMode,
  pattern:    OffsetPattern,
  roundUp:    Boolean
) derives Eq:

  def exposureTimeModes: NonEmptyList[(ScorpioFilter, ExposureTimeMode)] =
    NonEmptyList.of(
      ScorpioFilter.G -> g,
      ScorpioFilter.R -> r,
      ScorpioFilter.I -> i,
      ScorpioFilter.Z -> z
    )

  // Rounding up is hashed only when set, so that the hash of every
  // configuration that existed before it is unchanged.
  private def offsetHashBytes(p: OffsetPattern): Array[Byte] =
    Array.concat(stepCount.hashBytes, p.hashBytes, if roundUp then Array(1.toByte) else Array.emptyByteArray)

  /** The positions alone, without the exposure time modes or a segment's exposures per offset. */
  def offsetHashBytes: Array[Byte] =
    offsetHashBytes(pattern.withoutExposuresPerOffset)

  def hashBytes: Array[Byte] =
    val bao = new ByteArrayOutputStream(256)
    val out = new DataOutputStream(bao)

    exposureTimeModes.toList.foreach: (_, etm) =>
      out.write(etm.hashBytes)
    out.write(offsetHashBytes(pattern))

    out.close()
    bao.toByteArray
