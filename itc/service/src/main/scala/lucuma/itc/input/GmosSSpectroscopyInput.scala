// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.itc.input

import cats.syntax.parallel.*
import lucuma.core.enums.GmosRoi
import lucuma.core.enums.GmosSouthFilter
import lucuma.core.enums.GmosSouthFpu
import lucuma.core.enums.GmosSouthGrating
import lucuma.core.enums.PortDisposition
import lucuma.core.math.Wavelength
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.GmosIfuAnalysis
import lucuma.core.model.sequence.gmos.GmosCcdMode
import lucuma.core.model.sequence.gmos.GmosFpuMask
import lucuma.itc.GmosNodAndShuffleParameters
import lucuma.itc.binding.*
import lucuma.odb.graphql.binding.*
import lucuma.odb.graphql.input.*
import lucuma.odb.graphql.input.ExposureTimeModeInput

case class GmosSSpectroscopyInput(
  exposureTimeMode:  ExposureTimeMode,
  centralWavelength: Wavelength,
  grating:           GmosSouthGrating,
  fpu:               GmosFpuMask[GmosSouthFpu],
  filter:            Option[GmosSouthFilter],
  ccdMode:           Option[GmosCcdMode],
  roi:               Option[GmosRoi],
  port:              PortDisposition,
  ifuAnalysis:       Option[GmosIfuAnalysis],
  nodAndShuffle:     Option[GmosNodAndShuffleParameters]
) extends InstrumentModesInput

object GmosSSpectroscopyInput {

  def binding: Matcher[GmosSSpectroscopyInput] =
    ObjectFieldsBinding.rmap {
      case List(
            ExposureTimeModeInput.Binding("exposureTimeMode", exposureTimeMode),
            WavelengthInput.Binding("centralWavelength", centralWavelength),
            GmosSouthGratingBinding("grating", grating),
            GmosSouthFpuInput.Binding("fpu", fpu),
            GmosSouthFilterBinding.Option("filter", filter),
            GmosCcdModeInput.Binding.Option("ccdMode", ccdMode),
            GmosRoiBinding.Option("roi", roi),
            PortDispositionBinding("port", portDisposition),
            GmosIfuAnalysisInput.Binding.Option("ifuAnalysis", ifuAnalysis),
            GmosNodAndShuffleParametersInput.Binding.Option("nodAndShuffle", nodAndShuffle)
          ) =>
        (exposureTimeMode,
         centralWavelength,
         grating,
         fpu,
         filter,
         ccdMode,
         roi,
         portDisposition,
         ifuAnalysis,
         nodAndShuffle
        ).parMapN(apply)
    }

}
