// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence.gnirs.spectroscopy

import cats.Eq
import cats.data.NonEmptyList
import cats.derived.*
import lucuma.core.enums.GnirsCamera
import lucuma.core.enums.GnirsDecker
import lucuma.core.enums.GnirsFilter
import lucuma.core.enums.GnirsGrating
import lucuma.core.enums.GnirsPrism
import lucuma.core.enums.GnirsWellDepth
import lucuma.core.math.Wavelength
import lucuma.core.model.TelluricType
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.gnirs.GnirsFocus
import lucuma.core.model.sequence.gnirs.GnirsFpu
import lucuma.odb.sequence.gnirs.AcquisitionConfig
import lucuma.odb.sequence.syntax.all.*
import lucuma.odb.sequence.util.HashBytes

import java.io.ByteArrayOutputStream
import java.io.DataOutputStream

case class Config(
  filter:                  GnirsFilter,
  decker:                  GnirsDecker,
  fpu:                     GnirsFpu.Spectroscopy,
  prism:                   GnirsPrism,
  grating:                 GnirsGrating,
  wavelengths:             NonEmptyList[CentralWavelengthConfig],
  camera:                  GnirsCamera,
  focus:                   GnirsFocus,
  wellDepth:               GnirsWellDepth,
  telescopeConfigs:        NonEmptyList[TelescopeConfig],
  acquisition:             AcquisitionConfig,
  telluricType:            TelluricType
) derives Eq:

  /**
   * The configuration the sequence starts with: the first entry in the list, in
   * the order the user specified.  Used where a single representative setting is
   * required -- the acquisition filter and camera (both when generating the
   * acquisition sequence and when sizing it via the ITC) and the HR-IFU alignment
   * flat.  Reordering the list therefore changes what acquisition is sized for,
   * which is deliberate: the observer controls it by choosing which wavelength
   * comes first.
   */
  def primaryWavelength: CentralWavelengthConfig =
    wavelengths.head

  def primaryCentralWavelength: Wavelength =
    primaryWavelength.centralWavelength

  /**
   * The camera the acquisition images are taken with.  The pixel scale is always that of
   * the science camera, since short and long are never mixed within an observation, but
   * the color depends on the acquisition filter.  Normally it is blue, for red-camera
   * (thermal-IR) science too, because the automatic acquisition filters are all short of
   * the blue/red boundary.  PAH (3.3µm) is not, so acquisitions in PAH use the red camera,
   * as the GNIRS instrument scientists confirmed (sc-11430).  PAH is never selected
   * automatically, so only an explicit filter needs checking.
   */
  def acquisitionCamera: GnirsCamera =
    if acquisition.explicitFilter.contains(GnirsFilter.PAH) then camera.red else camera.blue

  def hashBytes: Array[Byte] =
    val bao = new ByteArrayOutputStream(512)
    val out = new DataOutputStream(bao)

    out.writeChars(filter.tag)
    out.writeChars(decker.tag)
    // FPU: discriminator byte + leaf tag, so slit and IFU tag namespaces can't collide.
    fpu match
      case GnirsFpu.Spectroscopy.Slit(s) =>
        out.writeByte(0)
        out.writeChars(s.tag)
      case GnirsFpu.Spectroscopy.Ifu(i)  =>
        out.writeByte(1)
        out.writeChars(i.tag)
    out.writeChars(prism.tag)
    out.writeChars(grating.tag)
    // Length-prefixed: the element count is user-controlled, so without it two
    // different wavelength lists could hash to the same bytes.
    out.writeInt(wavelengths.length)
    wavelengths.toList.foreach: w =>
      out.write(w.hashBytes)
    out.writeChars(camera.tag)
    focus match
      case GnirsFocus.Best          => out.writeByte(0)
      case GnirsFocus.Custom(qty)   =>
        out.writeByte(1)
        out.writeInt(qty.value.value.value)
    out.writeChars(wellDepth.tag)

    telescopeConfigs.toList.foreach: tc =>
      out.write(tc.hashBytes)

    out.write(HashBytes.purposeHashBytes(telescopeConfigs.toList))

    out.write(acquisition.hashBytes)
    out.write(telluricType.hashBytes)

    out.close()
    bao.toByteArray
