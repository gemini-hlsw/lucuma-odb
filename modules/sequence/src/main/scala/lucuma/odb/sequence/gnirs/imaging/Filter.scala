// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence.gnirs.imaging

import cats.Eq
import cats.derived.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.GnirsFilter
import lucuma.core.enums.GnirsReadMode
import lucuma.core.model.ExposureTimeMode
import lucuma.odb.sequence.syntax.all.*
import lucuma.odb.sequence.util.HashBytes

/**
 * One GNIRS imaging science configuration: a filter together with the exposure
 * time mode, coadds and read mode that apply to it.  Each is a separate ITC
 * calculation.  The coadds only feed the ITC request: the science steps take the
 * coadds the ITC reports, which in time-and-count mode are these same values.  The
 * explicit read mode, if any, applies in time-and-count mode only; it overrides the
 * read mode otherwise derived from the exposure time.
 */
case class Filter(
  filter:           GnirsFilter,
  exposureTimeMode: ExposureTimeMode,
  coadds:           PosInt,
  explicitReadMode: Option[GnirsReadMode]
) derives Eq

object Filter:

  given HashBytes[Filter] with
    def hashBytes(a: Filter): Array[Byte] =
      Array.concat(
        a.filter.hashBytes,
        a.exposureTimeMode.hashBytes,
        a.coadds.value.hashBytes,
        HashBytes.optionalTag(a.explicitReadMode.map(_.tag))
      )
