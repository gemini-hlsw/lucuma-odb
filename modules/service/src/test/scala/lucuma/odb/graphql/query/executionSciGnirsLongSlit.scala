// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql.query

import cats.effect.IO
import cats.syntax.either.*
import cats.syntax.option.*
import eu.timepit.refined.types.numeric.PosInt
import io.circe.Json
import io.circe.syntax.*
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.GnirsReadMode
import lucuma.core.enums.StepGuideState.Disabled
import lucuma.core.enums.StepGuideState.Enabled
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.syntax.string.*
import lucuma.core.syntax.timespan.*
import lucuma.core.util.TimeSpan
import lucuma.itc.IntegrationTime
import lucuma.itc.ItcResultReadMode
import lucuma.itc.client.SpectroscopyInput
import lucuma.odb.graphql.ACursorOps

/**
 * Tests GNIRS LongSlit science sequence generation.  The default GNIRS
 * observation is created with timeAndCount(time = 30s, count = 3) and uses
 * the default offsets for camera=ShortBlue, prism=Mirror, filter=Order3,
 * which is the "short camera long slit" pattern: [+2, -4, -4, +2] in Q.
 */
class executionSciGnirsLongSlit extends ExecutionTestSupportForGnirs:

  val ExposureTime: TimeSpan = 30.secondTimeSpan

  // In S/N mode the ITC picks the coadds and the read mode; 2 coadds and Very Faint
  // here, so the science steps can be told apart from the configured single coadd and
  // from the Faint that 30s would derive.  Time-and-count keeps the shared fake.
  val SignalToNoiseCoadds: PosInt           = PosInt.unsafeFrom(2)
  val SignalToNoiseReadMode: GnirsReadMode = GnirsReadMode.VeryFaint

  override def fakeItcSpectroscopyResultFor(input: SpectroscopyInput): Option[IntegrationTime] =
    input.mode.exposureTimeMode match
      case ExposureTimeMode.SignalToNoiseMode(_, _)   =>
        Some(IntegrationTime(ExposureTime, PosInt.unsafeFrom(3), SignalToNoiseCoadds, ItcResultReadMode.Gnirs(SignalToNoiseReadMode).some))
      case ExposureTimeMode.TimeAndCountMode(_, _, _) => None

  // Default GNIRS observation:
  //   grating=D111, prism=MIRROR, camera=SHORT_BLUE, fpu=LONG_SLIT_0_30,
  //   filter=ORDER3, timeAndCount(time=30s, count=3, at=2200nm)
  // Defaults computed from this for our science step:
  //   decker=SHORT_CAM_LONG_SLIT, readMode resolved per exposure time,
  //   coadds=1, well depth = SHALLOW.
  // Offset list for camera=ShortBlue (non-XD), filter=ORDER3 is the
  // "short camera long slit" pattern: q=[+2, -4, -4, +2].
  val DynamicSnapshot: GnirsDynamicSnapshot =
    GnirsDynamicSnapshot(
      exposureTime        = ExposureTime,
      coadds              = 1,
      centralWavelengthNm = BigDecimal("2200.000"),
      filter              = "ORDER3",
      decker              = "SHORT_CAM_LONG_SLIT",
      fpuSlit             = Some("LONG_SLIT_0_30"),
      fpuOther            = None,
      fpuIfu              = None,
      prism               = Some("MIRROR"),
      grating             = Some("D111"),
      mirrorWavelengthNm  = Some(BigDecimal("2200.000")),
      camera              = "SHORT_BLUE",
      focus               = None,
      readMode            = "FAINT"
    )

  // Inline "Nighttime Calibrations" for the default config (2200 nm, SHALLOW,
  // D111, MIRROR, 0.15"/pix, 0.30" slit): one flat (20s, 2 coadds) then one arc
  // (10s, 3 coadds), taken unguided at the last science offset.  The coadds come
  // from the smart gcal fixture, not the science config (1 coadd).  See the
  // smart gcal fixture in ExecutionTestSupportForGnirs.
  private def calAtom(p: BigDecimal, q: BigDecimal): Json =
    gnirsExpectedCalAtom(DynamicSnapshot, p, q, 20.secondTimeSpan, 2, 1, 10.secondTimeSpan, 3, 1)

  // Default offset pattern's last position is q = +2.
  val DefaultCalAtom: Json = calAtom(0, 2)

  private def gnirsObs: IO[Observation.Id] =
    for
      p <- createProgram
      t <- createTargetWithProfileAs(pi, p)
      o <- createGnirsLongSlitObservationAs(pi, p, t)
    yield o

  test("[gnirs] short camera default offsets, frameCount=3 -> 1 cycle of 4"):
    gnirsObs.flatMap: oid =>
      expect(
        user     = pi,
        query    = gnirsScienceQuery(oid),
        expected =
          Json.obj(
            "executionConfig" -> Json.obj(
              "gnirs" -> Json.obj(
                "science" -> Json.obj(
                  "nextAtom" -> gnirsExpectedScienceAtom(DynamicSnapshot,
                    (0, 2, Enabled), (0, -4, Enabled), (0, -4, Enabled), (0, 2, Enabled)
                  ),
                  "possibleFuture" -> List(DefaultCalAtom).asJson,
                  "hasMore"        -> false.asJson
                )
              )
            )
          ).asRight
      )

  // thermal-IR (L/M-band) long-camera config
  // 0.05"/pix (LONG_BLUE), D10, MIRROR, 0.20" slit, 3.3 µm.
  // This config has a flat but no arc in the smart gcal tables.
  val ThermalIrSnapshot: GnirsDynamicSnapshot =
    GnirsDynamicSnapshot(
      exposureTime        = ExposureTime,
      coadds              = 1,
      centralWavelengthNm = BigDecimal("3300.000"),
      filter              = "ORDER3",
      decker              = "LONG_CAM_LONG_SLIT",
      fpuSlit             = Some("LONG_SLIT_0_20"),
      fpuOther            = None,
      fpuIfu              = None,
      prism               = Some("MIRROR"),
      grating             = Some("D10"),
      mirrorWavelengthNm  = Some(BigDecimal("3300.000")),
      camera              = "LONG_BLUE",
      focus               = None,
      readMode            = "FAINT"
    )

  test("[gnirs] thermal-IR config yields flat-only calibrations, no arc"):
    // Thermal-IR (L/M-band) configs have a flat but no arc in the smart gcal tables.
    // The sequence must still generate, the arc is optional
    val setup: IO[Observation.Id] =
      for
        oid <- gnirsObs
        _   <- configureGnirsThermalIr(oid)
      yield oid

    // The flat, with no trailing arc, taken at the last (long-camera) offset.
    val flatOnlyCalAtom: Json =
      gnirsExpectedCalAtom(ThermalIrSnapshot, 0, -1, 20.secondTimeSpan, 2, 1, 10.secondTimeSpan, 3, 0)

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = gnirsScienceQuery(oid),
        expected =
          Json.obj(
            "executionConfig" -> Json.obj(
              "gnirs" -> Json.obj(
                "science" -> Json.obj(
                  "nextAtom" -> gnirsExpectedScienceAtom(ThermalIrSnapshot,
                    (0, -1, Enabled), (0, 5, Enabled), (0, 5, Enabled), (0, -1, Enabled)
                  ),
                  "possibleFuture" -> List(flatOnlyCalAtom).asJson,
                  "hasMore"        -> false.asJson
                )
              )
            )
          ).asRight
      )

  test("[gnirs] shallow-well thermal-IR 0.30\" slit config (flat, no arc) generates"):
    // The real GNIRS_FLAT table has a shallow-well 0.05"/pix D10 MIRROR 2.8-4.2 µm
    // 0.30" slit row (10 x 0.3s, 2 coadds) with no matching GNIRS_ARC row.  The
    // sequence must still generate, with flats only.
    val setup: IO[Observation.Id] =
      for
        oid <- gnirsObs
        _   <- configureGnirsThermalIr(oid, fpu = "LONG_SLIT_0_30", wellDepth = "SHALLOW")
      yield oid

    val snapshot: GnirsDynamicSnapshot =
      ThermalIrSnapshot.copy(fpuSlit = Some("LONG_SLIT_0_30"))

    // Ten flats, no trailing arc, taken at the last (long-camera) offset.
    val flatOnlyCalAtom: Json =
      gnirsExpectedCalAtom(snapshot, 0, -1, TimeSpan.unsafeFromMicroseconds(300_000L), 2, 10, 10.secondTimeSpan, 3, 0)

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = gnirsScienceQuery(oid),
        expected =
          Json.obj(
            "executionConfig" -> Json.obj(
              "gnirs" -> Json.obj(
                "science" -> Json.obj(
                  "nextAtom" -> gnirsExpectedScienceAtom(snapshot,
                    (0, -1, Enabled), (0, 5, Enabled), (0, 5, Enabled), (0, -1, Enabled)
                  ),
                  "possibleFuture" -> List(flatOnlyCalAtom).asJson,
                  "hasMore"        -> false.asJson
                )
              )
            )
          ).asRight
      )

  test("[gnirs] 111/LXD long camera yields arc-only calibrations, no flat"):
    // 0.05"/pix + 111/LXD + 0.675" has arcs but no slit flat (the 111/LXD flat
    // block only covers 0.10" + pinhole), which science confirmed is correct.
    val calLampQuery =
      """
        description
        steps {
          stepConfig {
            ... on Gcal {
              continuum
              arcs
            }
          }
        }
      """

    val setup: IO[Observation.Id] =
      for
        oid <- gnirsObs
        _   <- configureGnirsCrossDispersed(oid, "LONG_BLUE")
      yield oid

    setup.flatMap: oid =>
      query(pi, executionConfigQuery(oid, "gnirs", "science", calLampQuery, None)).map: js =>
        val continua = js.findAllByKey("continuum")
        val arcs     = js.findAllByKey("arcs")
        assert(continua.nonEmpty, "expected at least one Gcal step, found none")
        assert(continua.forall(_.isNull), s"expected no flat steps, got continua=$continua")
        assert(arcs.exists(a => a.asArray.exists(_.nonEmpty)), s"expected an arc step, got arcs=$arcs")

  // (gcal sets, arc count, arc seconds, flat count, flat seconds, observing seconds, total seconds)
  private def gcalBreakdown(pid: Program.Id, oid: Observation.Id): IO[(Int, Int, BigDecimal, Int, BigDecimal, BigDecimal, BigDecimal)] =
    runObscalcUpdate(pid, oid) *>
    query(
      pi,
      s"""
        query {
          observation(observationId: "$oid") {
            execution {
              digest {
                value {
                  science {
                    gcalSets
                    steps {
                      arc     { count time { total { seconds } } }
                      flat    { count time { total { seconds } } }
                      science { time { total { seconds } } }
                    }
                    timeEstimate { total { seconds } }
                  }
                }
              }
            }
          }
        }
      """
    ).map: js =>
      val sci = js.hcursor.downFields("observation", "execution", "digest", "value", "science")
      (
        sci.downField("gcalSets").require[Int],
        sci.downFields("steps", "arc", "count").require[Int],
        sci.downFields("steps", "arc", "time", "total", "seconds").require[BigDecimal],
        sci.downFields("steps", "flat", "count").require[Int],
        sci.downFields("steps", "flat", "time", "total", "seconds").require[BigDecimal],
        sci.downFields("steps", "science", "time", "total", "seconds").require[BigDecimal],
        sci.downFields("timeEstimate", "total", "seconds").require[BigDecimal]
      )

  test("[gnirs] flat-only config: digest has flats, no arcs, and the parts sum to the estimate"):
    val setup: IO[(Program.Id, Observation.Id)] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createGnirsLongSlitObservationAs(pi, p, t)
        _ <- configureGnirsThermalIr(o)
      yield (p, o)

    setup.flatMap: (pid, oid) =>
      gcalBreakdown(pid, oid).map: (sets, arcN, arcT, flatN, flatT, obsT, total) =>
        assertEquals(sets, 1)
        assertEquals(arcN, 0)
        assertEquals(arcT, BigDecimal(0))
        assertEquals(flatN, 1)
        assert(flatT > 0, s"expected flat time, got $flatT")
        assertEquals(obsT + arcT + flatT, total)

  test("[gnirs] arc-only config: digest has arcs, no flats, and the parts sum to the estimate"):
    val setup: IO[(Program.Id, Observation.Id)] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createGnirsLongSlitObservationAs(pi, p, t)
        _ <- configureGnirsCrossDispersed(o, "LONG_BLUE")
      yield (p, o)

    setup.flatMap: (pid, oid) =>
      gcalBreakdown(pid, oid).map: (sets, arcN, arcT, flatN, flatT, obsT, total) =>
        assertEquals(sets, 1)
        assert(arcN > 0, s"expected arc steps, got $arcN")
        assert(arcT > 0, s"expected arc time, got $arcT")
        assertEquals(flatN, 0)
        assertEquals(flatT, BigDecimal(0))
        assertEquals(obsT + arcT + flatT, total)

  test("[gnirs] 111/LXD short camera has neither flat nor arc -> science alone"):
    // The 111/LXD rows exist only for the long camera (0.05"/pix), so the same
    // config on the short camera resolves to neither flat nor arc.
    val setup: IO[Observation.Id] =
      for
        oid <- gnirsObs
        _   <- configureGnirsCrossDispersed(oid, "SHORT_BLUE")
      yield oid

    setup.flatMap: oid =>
      query(pi, gnirsScienceQuery(oid)).map: js =>
        val science = js.hcursor.downFields("executionConfig", "gnirs", "science")
        val atoms   = science.downField("nextAtom").focus.toList ++ science.downField("possibleFuture").values.toList.flatten
        val types   = atoms.flatMap(_.hcursor.downField("steps").values.toList.flatten).flatMap(_.hcursor.downFields("stepConfig", "stepType").as[String].toOption)
        assertEquals(types.distinct, List("SCIENCE"), js.spaces2)

  test("[gnirs] short camera default offsets, frameCount=3 -> 1 cycle of 4, unsplittable"):
    for
      o <- gnirsObs
      _ <- setIsSplittableAs(pi, o, isSplittable = false)
      _ <- expect(
        user     = pi,
        query    = gnirsScienceQuery(o),
        expected = expectedUnsplittableExecutionConfig(
          "gnirs",
          gnirsExpectedScienceAtom(
            DynamicSnapshot,
            (0,  2, Enabled),
            (0, -4, Enabled),
            (0, -4, Enabled),
            (0,  2, Enabled)
          ),
          DefaultCalAtom
        ).asRight
      )
    yield ()

  test("[gnirs] materialized sequence round-trips through t_gnirs_dynamic"):
    // Recording a visit materializes the science sequence into the DB.  The
    // subsequent query must then read it back (via SelectGnirsSequence) and
    // produce exactly the same dynamic config as the freshly generated one.
    val setup: IO[Observation.Id] =
      for
        oid <- gnirsObs
        _   <- recordVisitAs(serviceUser, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = gnirsScienceQuery(oid),
        expected =
          Json.obj(
            "executionConfig" -> Json.obj(
              "gnirs" -> Json.obj(
                "science" -> Json.obj(
                  "nextAtom" -> gnirsExpectedScienceAtom(DynamicSnapshot,
                    (0, 2, Enabled), (0, -4, Enabled), (0, -4, Enabled), (0, 2, Enabled)
                  ),
                  "possibleFuture" -> List(DefaultCalAtom).asJson,
                  "hasMore"        -> false.asJson
                )
              )
            )
          ).asRight
      )

  test("[gnirs] frameCount=8 with 4 offsets -> 2 identical cycles"):
    val setup: IO[Observation.Id] =
      for
        oid <- gnirsObs
        _   <- setScienceTimeAndCount(oid, BigDecimal(30), 8, BigDecimal(2200))
      yield oid

    setup.flatMap: oid =>
      val expectedAtom = gnirsExpectedScienceAtom(DynamicSnapshot,
        (0, 2, Enabled), (0, -4, Enabled), (0, -4, Enabled), (0, 2, Enabled)
      )
      expect(
        user     = pi,
        query    = gnirsScienceQuery(oid),
        expected =
          Json.obj(
            "executionConfig" -> Json.obj(
              "gnirs" -> Json.obj(
                "science" -> Json.obj(
                  "nextAtom"       -> expectedAtom,
                  "possibleFuture" -> List(expectedAtom, DefaultCalAtom).asJson,
                  "hasMore"        -> false.asJson
                )
              )
            )
          ).asRight
      )

  test("[gnirs] explicit along-slit offsets (2 entries) — frameCount=3 rounds up to 2 cycles"):
    val setup: IO[Observation.Id] =
      for
        oid <- gnirsObs
        _   <- setAlongSlitTelescopeConfigs(oid,
                 """[
                   { q: { arcseconds: -2 }, guiding: ENABLED },
                   { q: { arcseconds:  2 }, guiding: ENABLED }
                 ]"""
               )
      yield oid

    setup.flatMap: oid =>
      val expectedAtom = gnirsExpectedScienceAtom(DynamicSnapshot,
        (0, -2, Enabled), (0, 2, Enabled)
      )
      expect(
        user     = pi,
        query    = gnirsScienceQuery(oid),
        expected =
          Json.obj(
            "executionConfig" -> Json.obj(
              "gnirs" -> Json.obj(
                "science" -> Json.obj(
                  "nextAtom"       -> expectedAtom,
                  "possibleFuture" -> List(expectedAtom, calAtom(0, 2)).asJson,
                  "hasMore"        -> false.asJson
                )
              )
            )
          ).asRight
      )

  test("[gnirs] off-slit offsets don't contribute to S/N (extra cycles)"):
    // The SHORT_BLUE + MIRROR slit is 99" long, so |q| > 49.5" falls off slit.
    // Here q=+2 is on slit but q=+60 is off, so only 1 of the 2 steps per cycle
    // is on source. frameCount=3 therefore needs 3 cycles (not 2).
    val setup: IO[Observation.Id] =
      for
        oid <- gnirsObs
        _   <- setAlongSlitTelescopeConfigs(oid,
                 """[
                   { q: { arcseconds:  2 }, guiding: ENABLED  },
                   { q: { arcseconds: 60 }, guiding: DISABLED }
                 ]"""
               )
      yield oid

    setup.flatMap: oid =>
      val expectedAtom = gnirsExpectedScienceAtom(DynamicSnapshot,
        (0, 2, Enabled), (0, 60, Disabled)
      )
      expect(
        user     = pi,
        query    = gnirsScienceQuery(oid),
        expected =
          Json.obj(
            "executionConfig" -> Json.obj(
              "gnirs" -> Json.obj(
                "science" -> Json.obj(
                  "nextAtom"       -> expectedAtom,
                  "possibleFuture" -> List(expectedAtom, expectedAtom, calAtom(0, 60)).asJson,
                  "hasMore"        -> false.asJson
                )
              )
            )
          ).asRight
      )

  test("[gnirs] all along-slit offsets off slit -> error"):
    // When no science step lands on the slit there are no on-source exposures,
    // so the sequence cannot be generated.
    val setup: IO[Observation.Id] =
      for
        oid <- gnirsObs
        _   <- setAlongSlitTelescopeConfigs(oid,
                 """[
                   { q: { arcseconds: 60 }, guiding: DISABLED },
                   { q: { arcseconds: 60 }, guiding: DISABLED }
                 ]"""
               )
      yield oid

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = gnirsScienceQuery(oid),
        expected =
          List(
            s"Could not generate a sequence for $oid: At least one position must be on the object (inside the slit or IFU field)."
          ).asLeft
      )

  test("[gnirs] telluric sequences omit the inline flats & arcs"):
    // A GNIRS telluric is a standard-star observation; its flats & arcs come
    // with the associated science, so its sequence must contain only science
    // cycles (no "Nighttime Calibrations" atoms).  The science steps are
    // charged as NIGHT_CAL because of the telluric calibration role.
    val setup: IO[Observation.Id] =
      for
        oid <- gnirsObs
        _   <- setObservationCalibrationRole(List(oid), CalibrationRole.Telluric)
      yield oid

    // Compact projection: enough to assert the *shape* of the sequence and, in
    // particular, that no calibration atom is present.
    val atomShapeQuery: String =
      """
        description
        observeClass
        steps {
          stepConfig { stepType }
          observeClass
        }
      """

    setup.flatMap: oid =>
      val sciStep: Json =
        Json.obj(
          "stepConfig"   -> Json.obj("stepType" -> "SCIENCE".asJson),
          "observeClass" -> "NIGHT_CAL".asJson
        )
      val scienceAtom: Json =
        Json.obj(
          "description"  -> "Science Cycle".asJson,
          "observeClass" -> "NIGHT_CAL".asJson,
          "steps"        -> List.fill(4)(sciStep).asJson
        )
      expect(
        user     = pi,
        query    = executionConfigQuery(oid, "gnirs", "science", atomShapeQuery, None),
        expected =
          Json.obj(
            "executionConfig" -> Json.obj(
              "gnirs" -> Json.obj(
                "science" -> Json.obj(
                  "nextAtom"       -> scienceAtom,
                  "possibleFuture" -> Json.arr(),  // no "Nighttime Calibrations" atom
                  "hasMore"        -> false.asJson
                )
              )
            )
          ).asRight
      )

  test("[gnirs] nod-to-sky offsets carry full P/Q + per-entry guiding"):
    // The sky position (p=60) is off target, so only the on-axis (p=0) step
    // contributes to the S/N: frameCount=3 requires 3 cycles.
    val setup: IO[Observation.Id] =
      for
        oid <- gnirsObs
        _   <- setToSkyTelescopeConfigs(oid,
                 """[
                   { offset: { p: { arcseconds: 0 },  q: { arcseconds: 0 }  }, guiding: ENABLED  },
                   { offset: { p: { arcseconds: 60 }, q: { arcseconds: 60 } }, guiding: DISABLED }
                 ]"""
               )
      yield oid

    setup.flatMap: oid =>
      val expectedAtom = gnirsExpectedScienceAtom(DynamicSnapshot,
        (0, 0, Enabled), (60, 60, Disabled)
      )
      expect(
        user     = pi,
        query    = gnirsScienceQuery(oid),
        expected =
          Json.obj(
            "executionConfig" -> Json.obj(
              "gnirs" -> Json.obj(
                "science" -> Json.obj(
                  "nextAtom"       -> expectedAtom,
                  "possibleFuture" -> List(expectedAtom, expectedAtom, calAtom(60, 60)).asJson,
                  "hasMore"        -> false.asJson
                )
              )
            )
          ).asRight
      )

  test("[gnirs] nod-to-sky sky position off the slit end (p=0, q>slit) counts as sky"):
    // A sky nod along the slit direction (p=0) that runs past the slit end is
    // off slit and so doesn't contribute to the S/N — the q check matters, not
    // just p. The SHORT_BLUE + MIRROR slit is 99", so slit/2 = 49.5"; q = 49.6"
    // is just one deci-arcsecond past the edge and therefore off slit. Only the
    // on-axis step is on source, so frameCount=3 needs 3 cycles.
    val setup: IO[Observation.Id] =
      for
        oid <- gnirsObs
        _   <- setToSkyTelescopeConfigs(oid,
                 """[
                   { offset: { p: { arcseconds: 0 }, q: { arcseconds:  0   } }, guiding: ENABLED  },
                   { offset: { p: { arcseconds: 0 }, q: { arcseconds: 49.6 } }, guiding: DISABLED }
                 ]"""
               )
      yield oid

    setup.flatMap: oid =>
      val expectedAtom = gnirsExpectedScienceAtom(DynamicSnapshot,
        (0, 0, Enabled), (0, 49.6, Disabled)
      )
      expect(
        user     = pi,
        query    = gnirsScienceQuery(oid),
        expected =
          Json.obj(
            "executionConfig" -> Json.obj(
              "gnirs" -> Json.obj(
                "science" -> Json.obj(
                  "nextAtom"       -> expectedAtom,
                  "possibleFuture" -> List(expectedAtom, expectedAtom, calAtom(0, BigDecimal("49.6"))).asJson,
                  "hasMore"        -> false.asJson
                )
              )
            )
          ).asRight
      )

  test("[gnirs] two central wavelengths -> round-robined segments, each with its own calibrations"):
    // Each central wavelength is its own configuration, so it runs as a
    // contiguous segment closed by its own flat + arc, and the segments are
    // round-robined.  With one cycle needed at each, the whole sequence is
    // sci(2200), cal(2200), sci(2300), cal(2300).
    val setup: IO[Observation.Id] =
      for
        oid <- gnirsObs
        _   <- query(
                 pi,
                 s"""
                   mutation {
                     updateObservations(input: {
                       SET: {
                         observingMode: {
                           gnirsSpectroscopy: {
                             centralWavelengths: [
                               {
                                 centralWavelength: { nanometers: 2200 }
                                 exposureTimeMode: { timeAndCount: { time: { seconds: 30.0 } count: 3 at: { nanometers: 2200 } } }
                               }
                               {
                                 centralWavelength: { nanometers: 2300 }
                                 exposureTimeMode: { timeAndCount: { time: { seconds: 30.0 } count: 3 at: { nanometers: 2300 } } }
                               }
                             ]
                           }
                         }
                       }
                       WHERE: { id: { EQ: "$oid" } }
                     }) {
                       observations { id }
                     }
                   }
                 """
               ).void
      yield oid

    // With more than one wavelength the atom titles carry it, so the observer
    // can tell the segments apart.
    def titled(atom: Json, description: String): Json =
      atom.deepMerge(Json.obj("description" -> description.asJson))

    val snapshot2300: GnirsDynamicSnapshot =
      DynamicSnapshot.copy(
        centralWavelengthNm = BigDecimal("2300.000"),
        mirrorWavelengthNm  = Some(BigDecimal("2300.000"))
      )

    setup.flatMap: oid =>
      val sci2200 = titled(
        gnirsExpectedScienceAtom(DynamicSnapshot, (0, 2, Enabled), (0, -4, Enabled), (0, -4, Enabled), (0, 2, Enabled)),
        "Science Cycle (2200 nm)"
      )
      val cal2200 = titled(calAtom(0, 2), "Nighttime Calibrations (2200 nm)")
      val sci2300 = titled(
        gnirsExpectedScienceAtom(snapshot2300, (0, 2, Enabled), (0, -4, Enabled), (0, -4, Enabled), (0, 2, Enabled)),
        "Science Cycle (2300 nm)"
      )
      val cal2300 = titled(
        gnirsExpectedCalAtom(snapshot2300, 0, 2, 20.secondTimeSpan, 2, 1, 10.secondTimeSpan, 3, 1),
        "Nighttime Calibrations (2300 nm)"
      )

      expect(
        user     = pi,
        query    = gnirsScienceQuery(oid),
        expected =
          Json.obj(
            "executionConfig" -> Json.obj(
              "gnirs" -> Json.obj(
                "science" -> Json.obj(
                  "nextAtom"       -> sci2200,
                  "possibleFuture" -> List(cal2200, sci2300, cal2300).asJson,
                  "hasMore"        -> false.asJson
                )
              )
            )
          ).asRight
      )

  test("[gnirs] a central wavelength change costs the configured overhead"):
    // The sequence is sci(2200), cal(2200), sci(2300), cal(2300).  The grating
    // turret moves exactly once, entering the 2300 nm segment, so that segment's
    // first step should carry a GNIRS Wavelength config change and no other step
    // should.
    val setup: IO[Observation.Id] =
      for
        oid <- gnirsObs
        _   <- query(
                 pi,
                 s"""
                   mutation {
                     updateObservations(input: {
                       SET: {
                         observingMode: {
                           gnirsSpectroscopy: {
                             centralWavelengths: [
                               {
                                 centralWavelength: { nanometers: 2200 }
                                 exposureTimeMode: { timeAndCount: { time: { seconds: 30.0 } count: 3 at: { nanometers: 2200 } } }
                               }
                               {
                                 centralWavelength: { nanometers: 2300 }
                                 exposureTimeMode: { timeAndCount: { time: { seconds: 30.0 } count: 3 at: { nanometers: 2300 } } }
                               }
                             ]
                           }
                         }
                       }
                       WHERE: { id: { EQ: "$oid" } }
                     }) { observations { id } }
                   }
                 """
               ).void
      yield oid

    setup.flatMap: oid =>
      query(
        pi,
        s"""
          query {
            executionConfig(observationId: "$oid") {
              gnirs {
                science {
                  nextAtom { steps { estimate { configChange { all { name estimate { seconds } } } } } }
                  possibleFuture { steps { estimate { configChange { all { name estimate { seconds } } } } } }
                }
              }
            }
          }
        """
      ).map: json =>
        val changes: List[(String, BigDecimal)] =
          json.hcursor
            .downField("executionConfig").downField("gnirs").downField("science")
            .focus
            .toList
            .flatMap: sci =>
              val atoms = sci.hcursor.downField("nextAtom").focus.toList ++
                          sci.hcursor.downField("possibleFuture").values.toList.flatten
              atoms.flatMap: atom =>
                atom.hcursor.downField("steps").values.toList.flatten.flatMap: step =>
                  step.hcursor
                    .downField("estimate").downField("configChange").downField("all")
                    .values.toList.flatten
                    .flatMap: c =>
                      (for
                        n <- c.hcursor.downField("name").as[String].toOption
                        v <- c.hcursor.downField("estimate").downField("seconds").as[BigDecimal].toOption
                      yield (n, v)).toList

        val wavelengthChanges = changes.filter(_._1 == "GNIRS Wavelength")
        assertEquals(wavelengthChanges.map(_._2), List(BigDecimal("10.000000")))

  test("[gnirs] a repeated central wavelength runs as two segments, titled apart, with no turret move"):
    // The same wavelength listed twice is two independent configurations, so it runs as
    // two segments each closed by its own calibrations -- exactly as two distinct
    // wavelengths would.  Because the wavelength is the same in both, the titles carry a
    // 1-based occurrence ordinal so the observer can tell the segments apart, and the
    // grating turret never moves, so no GNIRS Wavelength overhead is charged.
    val setup: IO[Observation.Id] =
      for
        oid <- gnirsObs
        _   <- query(
                 pi,
                 s"""
                   mutation {
                     updateObservations(input: {
                       SET: {
                         observingMode: {
                           gnirsSpectroscopy: {
                             centralWavelengths: [
                               {
                                 centralWavelength: { nanometers: 2200 }
                                 exposureTimeMode: { timeAndCount: { time: { seconds: 30.0 } count: 3 at: { nanometers: 2200 } } }
                               }
                               {
                                 centralWavelength: { nanometers: 2200 }
                                 exposureTimeMode: { timeAndCount: { time: { seconds: 30.0 } count: 3 at: { nanometers: 2200 } } }
                               }
                             ]
                           }
                         }
                       }
                       WHERE: { id: { EQ: "$oid" } }
                     }) { observations { id } }
                   }
                 """
               ).void
      yield oid

    def titled(atom: Json, description: String): Json =
      atom.deepMerge(Json.obj("description" -> description.asJson))

    setup.flatMap: oid =>
      val sci1 = titled(
        gnirsExpectedScienceAtom(DynamicSnapshot, (0, 2, Enabled), (0, -4, Enabled), (0, -4, Enabled), (0, 2, Enabled)),
        "Science Cycle (2200 nm #1)"
      )
      val cal1 = titled(calAtom(0, 2), "Nighttime Calibrations (2200 nm #1)")
      val sci2 = titled(
        gnirsExpectedScienceAtom(DynamicSnapshot, (0, 2, Enabled), (0, -4, Enabled), (0, -4, Enabled), (0, 2, Enabled)),
        "Science Cycle (2200 nm #2)"
      )
      val cal2 = titled(calAtom(0, 2), "Nighttime Calibrations (2200 nm #2)")

      expect(
        user     = pi,
        query    = gnirsScienceQuery(oid),
        expected =
          Json.obj(
            "executionConfig" -> Json.obj(
              "gnirs" -> Json.obj(
                "science" -> Json.obj(
                  "nextAtom"       -> sci1,
                  "possibleFuture" -> List(cal1, sci2, cal2).asJson,
                  "hasMore"        -> false.asJson
                )
              )
            )
          ).asRight
      )

  test("[gnirs] an explicit read mode applies to its own central wavelength only (sc-11587)"):
    // Two otherwise identical time-and-count configurations: the second sets Very
    // Bright, the first leaves it Auto, which picks Faint for 30 s.
    val setup: IO[Observation.Id] =
      for
        oid <- gnirsObs
        _   <- query(
                 pi,
                 s"""
                   mutation {
                     updateObservations(input: {
                       SET: {
                         observingMode: {
                           gnirsSpectroscopy: {
                             centralWavelengths: [
                               {
                                 centralWavelength: { nanometers: 2200 }
                                 exposureTimeMode: { timeAndCount: { time: { seconds: 30.0 } count: 3 at: { nanometers: 2200 } } }
                               }
                               {
                                 centralWavelength: { nanometers: 2200 }
                                 exposureTimeMode: { timeAndCount: { time: { seconds: 30.0 } count: 3 at: { nanometers: 2200 } } }
                                 explicitReadMode: VERY_BRIGHT
                               }
                             ]
                           }
                         }
                       }
                       WHERE: { id: { EQ: "$oid" } }
                     }) { observations { id } }
                   }
                 """
               ).void
      yield oid

    def titled(atom: Json, description: String): Json =
      atom.deepMerge(Json.obj("description" -> description.asJson))

    setup.flatMap: oid =>
      val sci1 = titled(
        gnirsExpectedScienceAtom(DynamicSnapshot, (0, 2, Enabled), (0, -4, Enabled), (0, -4, Enabled), (0, 2, Enabled)),
        "Science Cycle (2200 nm #1)"
      )
      val cal1 = titled(calAtom(0, 2), "Nighttime Calibrations (2200 nm #1)")
      val sci2 = titled(
        gnirsExpectedScienceAtom(DynamicSnapshot.copy(readMode = "VERY_BRIGHT"), (0, 2, Enabled), (0, -4, Enabled), (0, -4, Enabled), (0, 2, Enabled)),
        "Science Cycle (2200 nm #2)"
      )
      val cal2 = titled(calAtom(0, 2), "Nighttime Calibrations (2200 nm #2)")

      expect(
        user     = pi,
        query    = gnirsScienceQuery(oid),
        expected =
          Json.obj(
            "executionConfig" -> Json.obj(
              "gnirs" -> Json.obj(
                "science" -> Json.obj(
                  "nextAtom"       -> sci1,
                  "possibleFuture" -> List(cal1, sci2, cal2).asJson,
                  "hasMore"        -> false.asJson
                )
              )
            )
          ).asRight
      )

  test("[gnirs] S/N mode: science steps take the coadds and read mode the ITC chose"):
    val setup: IO[Observation.Id] =
      for
        oid <- gnirsObs
        _   <- setScienceSignalToNoise(oid, 100, 2200)
      yield oid

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = gnirsScienceQuery(oid),
        expected =
          Json.obj(
            "executionConfig" -> Json.obj(
              "gnirs" -> Json.obj(
                "science" -> Json.obj(
                  "nextAtom" -> gnirsExpectedScienceAtom(DynamicSnapshot.copy(coadds = SignalToNoiseCoadds.value, readMode = SignalToNoiseReadMode.tag.toScreamingSnakeCase),
                    (0, 2, Enabled), (0, -4, Enabled), (0, -4, Enabled), (0, 2, Enabled)
                  ),
                  "possibleFuture" -> List(DefaultCalAtom).asJson,
                  "hasMore"        -> false.asJson
                )
              )
            )
          ).asRight
      )
