// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence.gnirs.imaging

import cats.Eq
import cats.Order
import cats.data.NonEmptyList
import cats.derived.*
import cats.syntax.eq.*
import lucuma.core.enums.GnirsCamera
import lucuma.core.enums.GnirsFilter
import lucuma.core.enums.GnirsWellDepth
import lucuma.core.model.sequence.gnirs.GnirsStaticConfig
import lucuma.odb.sequence.gnirs.AcquisitionConfig
import lucuma.odb.sequence.imaging.ImagingSequence
import lucuma.odb.sequence.imaging.Variant
import lucuma.odb.sequence.syntax.all.*

import java.io.ByteArrayOutputStream
import java.io.DataOutputStream

/**
 * Configuration for the GNIRS imaging science mode. Imaging fixes the
 * FPU (acquisition), the decker (acquisition) and the acquisition
 * mirror (in), so none of them appears here.
 */
case class Config(
  variant:           Variant,
  filters:           NonEmptyList[Filter],
  camera:            GnirsCamera,
  defaultWellDepth:  GnirsWellDepth,
  explicitWellDepth: Option[GnirsWellDepth],
  acquisition:       AcquisitionConfig
) derives Eq:

  def wellDepth: GnirsWellDepth =
    explicitWellDepth.getOrElse(defaultWellDepth)

  /**
   * The acquisition filter when none is chosen explicitly (and the target is not Very
   * Bright, which images in H2): the first science filter under the variant's ordering.
   * PAH is never automatic.  Its bright sky limits the exposures so much that a faint
   * target would need thousands of them, so K stands in for it (sc-11430).
   */
  def automaticAcquisitionFilter: GnirsFilter =
    given Order[GnirsFilter] = ImagingSequence.wavelengthOrder(variant)(_.centralWavelength)
    val first: GnirsFilter = filters.map(_.filter).sorted.head
    if first === GnirsFilter.PAH then GnirsFilter.K else first

  def staticConfig: GnirsStaticConfig =
    GnirsStaticConfig(wellDepth)

  def hashBytes: Array[Byte] =
    val bao: ByteArrayOutputStream = new ByteArrayOutputStream(256)
    val out: DataOutputStream      = new DataOutputStream(bao)

    out.write(variant.hashBytes)
    // Length-prefixed: the element count is user-controlled, so without it two
    // different filter lists could hash to the same bytes.
    out.writeInt(filters.length)
    filters.toList.foreach: f =>
      out.write(f.hashBytes)

    out.writeChars(camera.tag)
    out.writeChars(wellDepth.tag)

    out.write(acquisition.hashBytes)

    out.close()
    bao.toByteArray
