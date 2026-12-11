// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service.workflow.validator

import cats.syntax.all.*
import lucuma.core.enums.GnirsFilter
import lucuma.core.enums.ObserveClass
import lucuma.core.math.Wavelength
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.ObservationValidation
import lucuma.core.model.sequence.StepViolation
import lucuma.core.model.sequence.exposure.ExposureRule
import lucuma.core.model.sequence.exposure.ExposureRules
import lucuma.core.util.Display
import lucuma.core.util.TimeSpan
import lucuma.odb.data.ObservationValidationMap
import lucuma.odb.sequence.ObservingMode
import lucuma.odb.sequence.ObservingMode.Syntax.*
import lucuma.odb.sequence.gnirs.wavelengthOccurrences
import lucuma.odb.sequence.gnirs.withOccurrence
import lucuma.odb.service.workflow.ObservationValidationInfo
import lucuma.odb.service.workflow.ObservationValidator

/**
 * Checks each configuration whose read mode the user set explicitly (a GNIRS
 * spectroscopy central wavelength, a GNIRS imaging filter or a Flamingos 2
 * imaging filter, in time-and-count mode) against the minimum exposure time of
 * that read mode.  Each error names the configuration, which the step check
 * cannot do, so `StepViolationValidator` leaves out the science sequence
 * violations reported here.  Only the read mode's own limits are checked, and
 * only the errors: Auto never picks a read mode that the exposure time rules
 * out, and a rule that doesn't depend on the read mode (Flamingos 2 whole
 * seconds) is left to the step check.  Otherwise its violation would be named
 * after this configuration and, being identical, suppressed for every other.
 */
object ExplicitReadModeValidator extends ObservationValidator:

  /**
   * A configuration with an explicit read mode: its name in a message, its
   * exposure time and the rules for that instrument and read mode.
   */
  private case class Explicit(
    label: String,
    time:  TimeSpan,
    rules: List[ExposureRule]
  ):
    def violations: List[StepViolation] =
      val limits = rules.collect:
        case r: ExposureRule.Limits if r.isError => r
      ExposureRules.check(limits, time, ObserveClass.Science)

  def message(label: String, v: StepViolation): String =
    s"$label: ${v.message}"

  private def time(etm: ExposureTimeMode): Option[TimeSpan] =
    ExposureTimeMode.timeAndCount.getOption(etm).map(_.time)

  private def wavelengthLabel(w: Wavelength, occurrence: Option[Int]): String =
    withOccurrence(f"Central wavelength ${Wavelength.decimalMicrometers.reverseGet(w)}%.3f µm", occurrence)

  private def explicits(m: ObservingMode): List[Explicit] =
    val gnirsSpectroscopy: List[Explicit] =
      m.asGnirsSpectroscopy.toList.flatMap: c =>
        val ws = c.wavelengths.toList
        ws.zip(wavelengthOccurrences(ws.map(_.centralWavelength))).flatMap: (w, occ) =>
          (w.explicitReadMode, time(w.exposureTimeMode)).mapN: (rm, t) =>
            Explicit(wavelengthLabel(w.centralWavelength, occ), t, ExposureRules.gnirs(rm))

    val gnirsImaging: List[Explicit] =
      m.asGnirsImaging.toList.flatMap: c =>
        c.filters.toList.flatMap: f =>
          (f.explicitReadMode, time(f.exposureTimeMode)).mapN: (rm, t) =>
            Explicit(s"Filter ${Display[GnirsFilter].shortName(f.filter)}", t, ExposureRules.gnirs(rm))

    val flamingos2Imaging: List[Explicit] =
      m.asFlamingos2Imaging.toList.flatMap: c =>
        c.filters.toList.flatMap: f =>
          (f.explicitReadMode, time(f.exposureTimeMode)).mapN: (rm, t) =>
            Explicit(s"Filter ${f.filter.shortName}", t, ExposureRules.flamingos2(rm))

    gnirsSpectroscopy ++ gnirsImaging ++ flamingos2Imaging

  private def explicits(info: ObservationValidationInfo): List[Explicit] =
    info.generatorParams.flatMap(_.toOption).foldMap(p => explicits(p.observingMode))

  /**
   * The violations reported here, which `StepViolationValidator` leaves out of
   * the science sequence's.
   */
  def violations(info: ObservationValidationInfo): Set[StepViolation] =
    explicits(info).flatMap(_.violations).toSet

  override def apply(info: ObservationValidationInfo): ObservationValidationMap =
    explicits(info).foldMap: e =>
      e.violations.foldMap: v =>
        ObservationValidationMap.singleton(ObservationValidation.configuration(message(e.label, v)))
