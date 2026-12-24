// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence.flamingos2.imaging

import cats.Eq
import cats.derived.*
import lucuma.core.enums.Flamingos2Filter
import lucuma.core.enums.Flamingos2ReadMode
import lucuma.core.enums.Flamingos2Reads
import lucuma.core.model.ExposureTimeMode
import lucuma.odb.sequence.syntax.all.*
import lucuma.odb.sequence.util.HashBytes

/**
 * One Flamingos 2 imaging science configuration: a filter together with the
 * exposure time mode, read mode and reads that apply to it.  Each is a separate
 * ITC calculation.  The explicit read mode and reads, if any, apply in
 * time-and-count mode only.  Without an explicit read mode, time-and-count uses
 * `Flamingos2ReadMode.auto`; without explicit reads, the reads follow the read mode.
 */
case class Filter(
  filter:           Flamingos2Filter,
  exposureTimeMode: ExposureTimeMode,
  explicitReadMode: Option[Flamingos2ReadMode],
  explicitReads:    Option[Flamingos2Reads]
) derives Eq

object Filter:

  given HashBytes[Filter] with
    def hashBytes(a: Filter): Array[Byte] =
      Array.concat(
        a.filter.hashBytes,
        a.exposureTimeMode.hashBytes,
        HashBytes.optionalTag(a.explicitReadMode.map(_.tag)),
        HashBytes.optionalTag(a.explicitReads.map(_.tag))
      )
