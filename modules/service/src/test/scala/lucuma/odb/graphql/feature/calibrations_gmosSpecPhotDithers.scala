// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package feature

import cats.effect.IO
import cats.syntax.all.*
import io.circe.Json
import lucuma.core.enums.CalibrationRole
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.odb.graphql.query.ExecutionTestSupportForGmos

import java.time.Instant
import java.time.LocalDateTime
import java.time.ZoneOffset

// The default GMOS North long slit is R831 at 500 nm, whose 235 nm coverage
// makes a dither range of 23.5 nm or more large.  Its default dithers are ±5 nm.
class calibrations_gmosSpecPhotDithers
  extends ExecutionTestSupportForGmos
  with TelluricCalibrationsTestSupport:

  val when: Instant = LocalDateTime.of(2024, 1, 1, 12, 0, 0).toInstant(ZoneOffset.UTC)

  private def dithersInput(ds: Option[List[Int]]): String =
    ds.fold("null")(_.map(d => s"{ nanometers: $d }").mkString("[", ", ", "]"))

  private def setScienceDithers(oid: Observation.Id, mode: String, ds: Option[List[Int]]): IO[Unit] =
    query(
      pi,
      s"""mutation {
            updateObservations(input: {
              WHERE: { id: { EQ: "$oid" } }
              SET: {
                observingMode: {
                  $mode: {
                    explicitWavelengthDithers: ${dithersInput(ds)}
                  }
                }
              }
            }) {
              observations { id }
            }
          }"""
    ).void

  private def explicitDithers(oid: Observation.Id, mode: String): IO[Option[List[BigDecimal]]] =
    query(
      serviceUser,
      s"""query {
            observation(observationId: "$oid") {
              observingMode {
                $mode {
                  explicitWavelengthDithers { nanometers }
                }
              }
            }
          }"""
    ).flatMap: c =>
      c.hcursor
        .downFields("observation", "observingMode", mode, "explicitWavelengthDithers")
        .as[Option[List[Json]]]
        .flatMap(_.traverse(_.traverse(_.hcursor.downField("nanometers").as[BigDecimal])))
        .leftMap(f => new RuntimeException(f.message))
        .liftTo[IO]

  private def specPhots(pid: Program.Id): IO[List[Observation.Id]] =
    queryCalibrationsWithRole(pid, CalibrationRole.SpectroPhotometric)

  private def arcStepCount(arc: Observation.Id): IO[Int] =
    query(pi, executionConfigQuery(arc, "gmosNorth", "science", "steps { stepConfig { stepType } }", 100.some)).flatMap: c =>
      val sci = c.hcursor.downFields("executionConfig", "gmosNorth", "science")
      (for
        next   <- sci.downFields("nextAtom", "steps").as[List[Json]]
        future <- sci.downField("possibleFuture").as[List[Json]]
        rest   <- future.traverse(_.hcursor.downField("steps").as[List[Json]])
      yield next.size + rest.map(_.size).sum).leftMap(f => new RuntimeException(f.message)).liftTo[IO]

  // Two GMOS North long slit science observations sharing a configuration,
  // the second with the given dithers, after a calibration pass.
  private def setup(ds: Option[List[Int]]): IO[(Program.Id, Observation.Id, Observation.Id)] =
    for
      pid <- createProgramAs(pi)
      tid <- createTargetWithProfileAs(pi, pid)
      o1  <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
      o2  <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
      _   <- setScienceDithers(o2, "gmosNorthLongSlit", ds)
      _   <- runObscalcUpdate(pid, o1)
      _   <- runObscalcUpdate(pid, o2)
      _   <- recalculateCalibrations(pid, when, o1)
    yield (pid, o1, o2)

  val nm: List[Int] => Option[List[BigDecimal]] =
    ds => ds.map(BigDecimal(_)).some

  test("small dithers leave the standard's dithers unset"):
    for
      (pid, _, _) <- setup(List(-10, 0, 10).some)
      specs       <- specPhots(pid)
      ds          <- specs.traverse(explicitDithers(_, "gmosNorthLongSlit"))
    yield
      assertEquals(specs.size, 1)
      assertEquals(ds, List(none))

  test("large dithers on one sharing observation give the one standard both ends and 0 nm"):
    for
      (pid, _, _) <- setup(List(-50, 0, 50).some)
      specs       <- specPhots(pid)
      ds          <- specs.traverse(explicitDithers(_, "gmosNorthLongSlit"))
    yield
      assertEquals(specs.size, 1)
      assertEquals(ds, List(nm(List(50, 0, -50))))

  test("dithers on one side of 0 nm give that end and 0 nm"):
    for
      (pid, o1, _) <- setup(List(20, 60).some)
      _            <- setScienceDithers(o1, "gmosNorthLongSlit", List(30).some)
      _            <- recalculateCalibrations(pid, when, o1)
      specs        <- specPhots(pid)
      ds           <- specs.traverse(explicitDithers(_, "gmosNorthLongSlit"))
    yield assertEquals(ds, List(nm(List(60, 0))))

  test("the daytime arc copies the standard's dithers and takes an arc at each"):
    for
      (pid, _, _) <- setup(List(-50, 0, 50).some)
      spec        <- specPhots(pid).map(_.head)
      arc         <- calibrationObservationFor(spec, CalibrationRole.DaytimeArc).map(_.get)
      ds          <- explicitDithers(arc, "gmosNorthLongSlit")
      steps       <- arcStepCount(arc)
    yield
      assertEquals(ds, nm(List(50, 0, -50)))
      assertEquals(steps, 3)

  test("the standard follows edits to the science dithers"):
    for
      (pid, o1, o2) <- setup(none)
      spec          <- specPhots(pid).map(_.head)
      before        <- explicitDithers(spec, "gmosNorthLongSlit")
      _             <- setScienceDithers(o2, "gmosNorthLongSlit", List(-40, 0, 40).some)
      _             <- recalculateCalibrations(pid, when, o1)
      large         <- explicitDithers(spec, "gmosNorthLongSlit")
      _             <- setScienceDithers(o2, "gmosNorthLongSlit", none)
      _             <- recalculateCalibrations(pid, when, o1)
      after         <- explicitDithers(spec, "gmosNorthLongSlit")
      specs         <- specPhots(pid)
    yield
      assertEquals(before, none)
      assertEquals(large, nm(List(40, 0, -40)))
      assertEquals(after, none)
      assertEquals(specs, List(spec), "the standard is kept, not replaced")

  test("an executed standard keeps its dithers"):
    for
      (pid, o1, o2) <- setup(none)
      spec          <- specPhots(pid).map(_.head)
      sid           <- firstScienceStepId(serviceUser, spec)
      vid           <- recordVisitAs(serviceUser, spec)
      _             <- addEndStepEvent(sid, vid)
      _             <- setScienceDithers(o2, "gmosNorthLongSlit", List(-50, 0, 50).some)
      _             <- recalculateCalibrations(pid, when, o1)
      ds            <- explicitDithers(spec, "gmosNorthLongSlit")
    yield assertEquals(ds, none)

  test("an IFU standard gets the dithers of its science"):
    for
      pid   <- createProgramAs(pi)
      tid   <- createTargetWithProfileAs(pi, pid)
      oid   <- createGmosNorthIfuObservationAs(pi, pid, List(tid))
      _     <- setScienceDithers(oid, "gmosNorthIfu", List(-50, 0, 50).some)
      _     <- runObscalcUpdate(pid, oid)
      _     <- recalculateCalibrations(pid, when, oid)
      specs <- specPhots(pid)
      ds    <- specs.traverse(explicitDithers(_, "gmosNorthIfu"))
    yield
      assertEquals(specs.size, 1)
      assertEquals(ds, List(nm(List(50, 0, -50))))

  test("MOS science adds its dithers to the long slit standard it shares"):
    for
      pid   <- createProgramAs(pi)
      tid   <- createTargetWithProfileAs(pi, pid)
      ls    <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
      mos   <- createGmosNorthMosObservationAs(pi, pid, List(tid))
      _     <- setScienceDithers(mos, "gmosNorthMos", List(-50, 0, 50).some)
      _     <- runObscalcUpdate(pid, ls)
      _     <- runObscalcUpdate(pid, mos)
      _     <- recalculateCalibrations(pid, when, ls)
      specs <- specPhots(pid)
      ds    <- specs.traverse(explicitDithers(_, "gmosNorthLongSlit"))
    yield
      assertEquals(specs.size, 1, "the MOS and long slit science share one standard")
      assertEquals(ds, List(nm(List(50, 0, -50))))

  test("a GMOS South long slit standard gets the dithers of its science and follows edits"):
    for
      pid    <- createProgramAs(pi)
      tid    <- createTargetWithProfileAs(pi, pid)
      oid    <- createGmosSouthLongSlitObservationAs(pi, pid, List(tid))
      _      <- setScienceDithers(oid, "gmosSouthLongSlit", List(-60, 0, 60).some)
      _      <- runObscalcUpdate(pid, oid)
      _      <- recalculateCalibrations(pid, when, oid)
      specs  <- specPhots(pid)
      large  <- specs.traverse(explicitDithers(_, "gmosSouthLongSlit"))
      _      <- setScienceDithers(oid, "gmosSouthLongSlit", none)
      _      <- recalculateCalibrations(pid, when, oid)
      after  <- specs.traverse(explicitDithers(_, "gmosSouthLongSlit"))
    yield
      assertEquals(specs.size, 1)
      assertEquals(large, List(nm(List(60, 0, -60))))
      assertEquals(after, List(none))

  test("a GMOS South IFU standard gets the dithers of its science"):
    for
      pid   <- createProgramAs(pi)
      tid   <- createTargetWithProfileAs(pi, pid)
      oid   <- createGmosSouthIfuObservationAs(pi, pid, List(tid))
      _     <- setScienceDithers(oid, "gmosSouthIfu", List(-60, 0, 60).some)
      _     <- runObscalcUpdate(pid, oid)
      _     <- recalculateCalibrations(pid, when, oid)
      specs <- specPhots(pid)
      ds    <- specs.traverse(explicitDithers(_, "gmosSouthIfu"))
    yield
      assertEquals(specs.size, 1)
      assertEquals(ds, List(nm(List(60, 0, -60))))

  // Standards are only created in long slit or IFU modes, but the role can be
  // set directly on any observation.  One in another mode must not abort the
  // program's calibration pass.
  test("a standard in a mode with no dither edit is skipped"):
    for
      (pid, o1, _) <- setup(List(-50, 0, 50).some)
      tid          <- createTargetWithProfileAs(pi, pid)
      mos          <- createGmosNorthMosObservationAs(pi, pid, List(tid))
      _            <- setObservationCalibrationRole(List(mos), CalibrationRole.SpectroPhotometric)
      _            <- recalculateCalibrations(pid, when, o1)
      ds           <- explicitDithers(mos, "gmosNorthMos")
    yield assertEquals(ds, none)
