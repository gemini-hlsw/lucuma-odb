// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence.gmos.spectroscopy

import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.numeric.PosLong
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.enums.UseElectronicOffsetting
import lucuma.core.math.Offset
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.gmos.GmosNodAndShuffle
import lucuma.core.model.sequence.gmos.GmosNodAndShuffleConfig
import lucuma.core.util.TimeSpan

class NodAndShuffleStepCountSuite extends munit.FunSuite:

  private val OnObject: TelescopeConfig =
    TelescopeConfig(Offset.Zero, StepGuideState.Enabled, OffsetPurpose.Object)

  private val OnSky: TelescopeConfig =
    TelescopeConfig(Offset.Zero, StepGuideState.Disabled, OffsetPurpose.Sky)

  // 5 cycles of 60 s at each position: a 600 s step.
  private def resolved(b: TelescopeConfig): GmosNodAndShuffleConfig.Resolved =
    GmosNodAndShuffleConfig.Resolved(
      GmosNodAndShuffle(OnObject, b, UseElectronicOffsetting(false), PosInt.unsafeFrom(1392), PosInt.unsafeFrom(5)),
      TimeSpan.fromSeconds(60).get
    )

  private def seconds(s: Long): PosLong =
    PosLong.unsafeFrom(s * 1_000_000L)

  private def count(n: Int): PosInt =
    PosInt.unsafeFrom(n)

  test("the ITC counts steps, so its count is taken as it comes"):
    assertEquals(Science.nodAndShuffleStepCount(resolved(OnObject), false, seconds(600), count(4)), count(4).asRight)
    assertEquals(Science.nodAndShuffleStepCount(resolved(OnSky), false, seconds(600), count(8)), count(8).asRight)

  test("a time and count mode asks for its count of steps"):
    assertEquals(Science.nodAndShuffleStepCount(resolved(OnObject), true, seconds(599), count(3)), count(3).asRight)

  test("a result frozen before the ITC counted steps is a time on the object"):
    // 900 s x 2 on the object / (2 positions x 60 s x 5 cycles)
    assertEquals(Science.nodAndShuffleStepCount(resolved(OnObject), false, seconds(900), count(2)), count(3).asRight)
    // 900 s x 2 on the object / (1 position x 60 s x 5 cycles)
    assertEquals(Science.nodAndShuffleStepCount(resolved(OnSky), false, seconds(900), count(2)), count(6).asRight)

  test("some nod position has to be on the object"):
    val bothOnSky: GmosNodAndShuffleConfig.Resolved =
      GmosNodAndShuffleConfig.Resolved(
        GmosNodAndShuffle(OnSky, OnSky, UseElectronicOffsetting(false), PosInt.unsafeFrom(1392), PosInt.unsafeFrom(5)),
        TimeSpan.fromSeconds(60).get
      )
    assert(Science.nodAndShuffleStepCount(bothOnSky, false, seconds(600), count(1)).isLeft)
