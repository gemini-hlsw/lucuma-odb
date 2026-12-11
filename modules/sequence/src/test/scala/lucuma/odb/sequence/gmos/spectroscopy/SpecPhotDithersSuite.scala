// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence.gmos.spectroscopy

import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.math.WavelengthDelta
import lucuma.core.math.WavelengthDither
import munit.FunSuite

class SpecPhotDithersSuite extends FunSuite:

  // 235 nm coverage, so a dither range of 23.5 nm or more is large
  val coverage: WavelengthDelta =
    WavelengthDelta(PosInt.unsafeFrom(235_000))

  def nm(d: BigDecimal): WavelengthDither =
    WavelengthDither.intPicometers.get((d * 1000).toIntExact)

  def dithers(ds: BigDecimal*): List[WavelengthDither] =
    ds.toList.map(nm)

  def check(in: List[WavelengthDither], expected: List[WavelengthDither])(using munit.Location): Unit =
    assertEquals(SpecPhotDithers(in, coverage), expected)

  test("no dithers"):
    check(Nil, dithers(0))

  test("small range"):
    check(dithers(-5, 0, 5), dithers(0))

  test("just under the threshold"):
    check(dithers(-10, 13.499), dithers(0))

  test("at the threshold"):
    check(dithers(-10, 13.5), dithers(13.5, 0, -10))

  test("large range, both signs"):
    check(dithers(-50, 5, 50, 0), dithers(50, 0, -50))

  test("all positive"):
    check(dithers(20, 60), dithers(60, 0))

  test("all negative"):
    check(dithers(-20, -60), dithers(0, -60))

  test("0 counts in the range"):
    // 20..30 spans only 10 nm, but 0..30 spans 30 nm
    check(dithers(20, 30), dithers(30, 0))
