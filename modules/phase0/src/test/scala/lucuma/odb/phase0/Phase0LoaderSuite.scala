// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

import cats.effect.IO
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.Flamingos2CustomSlitWidth
import lucuma.core.enums.GnirsCamera
import lucuma.core.enums.GnirsFilter
import lucuma.odb.phase0.FileReader
import lucuma.odb.phase0.FpuOption
import lucuma.odb.phase0.ImagingRow
import munit.CatsEffectSuite

class Phase0LoaderSuite extends CatsEffectSuite:
  val fileName = "/phase0/Phase0_Instrument_Matrix - Spectroscopy.tsv"
  val imgFileName = "/phase0/Phase0_Instrument_Matrix - Imaging.tsv"

  test("loadAll gmosNorth spectroscopy configurations"):
    val rdr = FileReader[IO](fileName)
    val stream = fs2.io.readClassResource[IO, Phase0LoaderSuite](fileName)

    stream
      .through(rdr.gmosNorthSpectroscopy)
      .compile
      .toList
      .map: rows =>
        assertEquals(rows.length, 314)
        assertEquals(rows.count(_._1.spec.fpuOption == FpuOption.Multislit), 140)
        assertEquals(rows.count(_._1.spec.fpuOption == FpuOption.Singleslit), 140)
        assertEquals(rows.count(_._1.spec.fpuOption == FpuOption.Ifu), 34)
        assertEquals(rows.count(_._1.customSlitWidth.isDefined), 140)
        assert(rows.forall(r => r._1.fpu.isDefined != r._1.customSlitWidth.isDefined))

  test("loadAll gmosSouth spectroscopy configurations"):
    val rdr = FileReader[IO](fileName)
    val stream = fs2.io.readClassResource[IO, Phase0LoaderSuite](fileName)

    stream
      .through(rdr.gmosSouthSpectroscopy)
      .compile
      .toList
      .map: rows =>
        assertEquals(rows.length, 359)
        assertEquals(rows.count(_._1.spec.fpuOption == FpuOption.Multislit), 161)
        assertEquals(rows.count(_._1.spec.fpuOption == FpuOption.Singleslit), 161)
        assertEquals(rows.count(_._1.spec.fpuOption == FpuOption.Ifu), 37)
        assertEquals(rows.count(_._1.customSlitWidth.isDefined), 161)
        assert(rows.forall(r => r._1.fpu.isDefined != r._1.customSlitWidth.isDefined))

  test("loadAll flamingos2 spectroscopy configurations"):
    val rdr = FileReader[IO](fileName)
    val stream = fs2.io.readClassResource[IO, Phase0LoaderSuite](fileName)

    stream
      .through(rdr.flamingos2Spectroscopy)
      .compile
      .toList
      .map: rows =>
        assertEquals(rows.length, 84)
        assertEquals(rows.count(_._1.spec.fpuOption == FpuOption.Multislit), 42)
        assertEquals(rows.count(_._1.spec.fpuOption == FpuOption.Singleslit), 42)
        assertEquals(rows.count(_._1.fpu.isEmpty), 42)
        // Exactly one of fpu / customSlitWidth is populated on every row.
        assertEquals(rows.count(_._1.customSlitWidth.isDefined), 42)
        assert(rows.forall(r => r._1.fpu.isDefined != r._1.customSlitWidth.isDefined))
        assertEquals(
          rows.flatMap(_._1.customSlitWidth).distinct.sortBy(_.tag),
          List(
            Flamingos2CustomSlitWidth.CustomWidth_1_pix,
            Flamingos2CustomSlitWidth.CustomWidth_2_pix,
            Flamingos2CustomSlitWidth.CustomWidth_3_pix,
            Flamingos2CustomSlitWidth.CustomWidth_4_pix,
            Flamingos2CustomSlitWidth.CustomWidth_6_pix,
            Flamingos2CustomSlitWidth.CustomWidth_8_pix
          )
        )

  test("loadAll GHOST IFU configurations"):
    val rdr = FileReader[IO](fileName)
    val stream = fs2.io.readClassResource[IO, Phase0LoaderSuite](fileName)

    stream
      .through(rdr.ghostIfu)
      .compile
      .toList
      .map: rows =>
        assertEquals(rows.length, 2)

  test("loadAll igrins2 spectroscopy configurations"):
    val rdr = FileReader[IO](fileName)
    val stream = fs2.io.readClassResource[IO, Phase0LoaderSuite](fileName)

    stream
      .through(rdr.igrins2Spectroscopy)
      .compile
      .toList
      .map: rows =>
        assertEquals(rows.length, 1)

  test("loadAll gnirs spectroscopy configurations"):
    val rdr = FileReader[IO](fileName)
    val stream = fs2.io.readClassResource[IO, Phase0LoaderSuite](fileName)

    stream
      .through(rdr.gnirsSpectroscopy)
      .compile
      .toList
      .map: rows =>
        assertEquals(rows.length, 229)

  test("loadAll scorpio spectroscopy configurations"):
    val rdr = FileReader[IO](fileName)
    val stream = fs2.io.readClassResource[IO, Phase0LoaderSuite](fileName)

    stream
      .through(rdr.scorpioSpectroscopy)
      .compile
      .toList
      .map: rows =>
        assertEquals(rows.length, 7)

  test("loadAll scorpio imaging configurations"):
    val rdr = FileReader[IO](imgFileName)
    val stream = fs2.io.readClassResource[IO, Phase0LoaderSuite](imgFileName)

    stream
      .through(rdr.scorpioImaging)
      .compile
      .toList
      .map: rows =>
        assertEquals(rows.map(_._1.filter), List("g,r,i,z"))

  test("loadAll gmosNorth imaging configurations"):
    val rdr = FileReader[IO](imgFileName)
    val stream = fs2.io.readClassResource[IO, Phase0LoaderSuite](imgFileName)

    stream
      .through(rdr.gmosNorthImaging)
      .compile
      .toList
      .map: rows =>
        assertEquals(rows.length, 23)

  test("loadAll gmosSouth imaging configurations"):
    val rdr = FileReader[IO](imgFileName)
    val stream = fs2.io.readClassResource[IO, Phase0LoaderSuite](imgFileName)

    stream
      .through(rdr.gmosSouthImaging)
      .compile
      .toList
      .map: rows =>
        assertEquals(rows.length, 22)

  test("loadAll flamingos2 imaging configurations"):
    val rdr = FileReader[IO](imgFileName)
    val stream = fs2.io.readClassResource[IO, Phase0LoaderSuite](imgFileName)

    stream
      .through(rdr.flamingos2Imaging)
      .compile
      .toList
      .map: rows =>
        assertEquals(rows.length, 5)

  test("loadAll gnirs imaging configurations"):
    val rdr = FileReader[IO](imgFileName)
    val stream = fs2.io.readClassResource[IO, Phase0LoaderSuite](imgFileName)

    stream
      .through(rdr.gnirsImaging)
      .compile
      .toList
      .map: rows =>
        assertEquals(rows.length, 14)
        // H2 and PAH give the full keyhole field on either camera; PAH (3.3µm) takes the red ones.
        val narrowBand =
          rows
            .map(_._1)
            .filter(r => r.filter == GnirsFilter.H2 || r.filter == GnirsFilter.PAH)
            .map(r => (r.filter, r.camera, r.img.fov.toMicroarcseconds))
            .toSet
        assertEquals(narrowBand, Set(
          (GnirsFilter.H2,  GnirsCamera.ShortBlue, 20_000_000L),
          (GnirsFilter.H2,  GnirsCamera.LongBlue,  20_000_000L),
          (GnirsFilter.PAH, GnirsCamera.ShortRed,  20_000_000L),
          (GnirsFilter.PAH, GnirsCamera.LongRed,   20_000_000L)
        ))

  test("load alopeke configurations"):
    val rdr = FileReader[IO](imgFileName)
    val stream = fs2.io.readClassResource[IO, Phase0LoaderSuite](imgFileName)

    stream
      .through(rdr.alopekeImaging)
      .compile
      .toList
      .map: rows =>
        assertEquals(rows.length, 2)

  test("load zorro configurations"):
    val rdr = FileReader[IO](imgFileName)
    val stream = fs2.io.readClassResource[IO, Phase0LoaderSuite](imgFileName)

    stream
      .through(rdr.zorroImaging)
      .compile
      .toList
      .map: rows =>
        assertEquals(rows.length, 2)

  test("alopeke and zorro load the same 10 filters"):
    def filters(pipe: fs2.Pipe[IO, Byte, (ImagingRow, PosInt)]): IO[List[List[String]]] =
      fs2.io
        .readClassResource[IO, Phase0LoaderSuite](imgFileName)
        .through(pipe)
        .map(_._1.filter.split(',').toList)
        .compile
        .toList

    val rdr = FileReader[IO](imgFileName)
    (filters(rdr.alopekeImaging), filters(rdr.zorroImaging)).mapN: (alopeke, zorro) =>
      assertEquals(alopeke.map(_.length), List(10, 10))
      assert(alopeke.forall(_.contains("Halpha")))
      assertEquals(alopeke, zorro)
