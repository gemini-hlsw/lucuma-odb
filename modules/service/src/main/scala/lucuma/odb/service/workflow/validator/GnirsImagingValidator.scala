// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service.workflow.validator

import cats.syntax.all.*
import lucuma.core.enums.GnirsCamera
import lucuma.core.enums.GnirsFilter
import lucuma.core.model.ObservationValidation
import lucuma.odb.data.ObservationValidationMap
import lucuma.odb.sequence.ObservingMode.Syntax.*
import lucuma.odb.sequence.gnirs.imaging.Config
import lucuma.odb.service.workflow.ObservationValidationInfo
import lucuma.odb.service.workflow.ObservationValidator

/**
 * GNIRS imaging configuration checks.  One camera images every filter of the
 * observation, acquisition included, and the blue cameras do not take the
 * thermal-IR PAH filter (as in spectroscopy, where acquisitions in PAH are taken
 * with the red camera).  The automatic acquisition filter is PAH only when PAH is
 * a science filter, so checking the science filters and an explicit acquisition
 * filter covers every way PAH can reach a blue camera.
 */
object GnirsImagingValidator:

  val BlueCameraPah: String =
    "The blue cameras cannot be used with the PAH filter."

  val BlueCameras: Set[GnirsCamera] =
    Set(GnirsCamera.ShortBlue, GnirsCamera.LongBlue)

  private def config(info: ObservationValidationInfo): Option[Config] =
    info.generatorParams.flatMap(_.toOption).flatMap(_.observingMode.asGnirsImaging)

  private def usesPah(c: Config): Boolean =
    c.filters.exists(_.filter === GnirsFilter.PAH) ||
    c.acquisition.explicitFilter.contains(GnirsFilter.PAH)

  val configuration: ObservationValidator = info =>
    config(info).foldMap: c =>
      Option
        .when(BlueCameras(c.camera) && usesPah(c))(
          ObservationValidationMap.singleton(ObservationValidation.configuration(BlueCameraPah))
        )
        .orEmpty
