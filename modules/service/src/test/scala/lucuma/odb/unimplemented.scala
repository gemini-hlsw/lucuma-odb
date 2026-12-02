// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb

import lucuma.core.enums.ObservingModeType

// Modes that the generic, mode-iterating test harnesses (clone, configuration
// requests, ...) do not exercise.  The exchange modes are excluded because they
// require a matching exchange proposal and do not participate in configuration
// requests; they are covered by their own dedicated suites instead.  Daytime
// calibrations are staff-only and have no target, so no configuration
// requests either; they too have dedicated suites.  SCORPIO long slit has
// no configuration requests yet; its clone has a dedicated suite.  SCORPIO
// imaging can be neither cloned nor requested yet.
val UnImplementedModes: Set[ObservingModeType] =
  Set(
    ObservingModeType.DaytimeCalibration,
    ObservingModeType.ExchangeKeck,
    ObservingModeType.ExchangeSubaru,
    ObservingModeType.Flamingos2Imaging,
    ObservingModeType.GnirsImaging,
    ObservingModeType.GnirsLongSlit,
    ObservingModeType.GnirsIfu,
    ObservingModeType.ScorpioImaging,
    ObservingModeType.ScorpioLongSlit
  )

extension (mode: ObservingModeType)
  def isImplemented: Boolean =
    !UnImplementedModes.contains(mode)
