// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package feature

import cats.effect.IO
import cats.syntax.all.*
import io.circe.Json
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.enums.ScienceBand
import lucuma.core.enums.TimeAccountingCategory
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.Target
import lucuma.core.syntax.timespan.*
import lucuma.odb.graphql.input.AllocationInput
import lucuma.odb.graphql.query.ExecutionTestSupportForGmos
import lucuma.odb.service.PerProgramPerConfigCalibrationsService

import java.time.Instant
import java.time.LocalDateTime
import java.time.ZoneOffset

class calibrations_gmosNodAndShuffleDark
  extends ExecutionTestSupportForGmos
  with TelluricCalibrationsTestSupport:

  val when: Instant = LocalDateTime.of(2024, 1, 1, 12, 0, 0).toInstant(ZoneOffset.UTC)

  private def longSlit(nodAndShuffle: String, fpu: String = "NS_LONG_SLIT_0_50"): String =
    s"""
      gmosNorthLongSlit: {
        grating: R831_G5302
        filter: R_PRIME
        fpu: $fpu
        centralWavelength: { nanometers: 500 }
        nodAndShuffle: $nodAndShuffle
      }
    """

  private def ifu(nodAndShuffle: String): String =
    s"""
      gmosSouthIfu: {
        grating: R600_G5324
        filter: R_PRIME
        fpu: NS_TWO_SLITS
        centralWavelength: { nanometers: 500 }
        nodAndShuffle: $nodAndShuffle
      }
    """

  private def setNodAndShuffle(oid: Observation.Id, nodAndShuffle: String): IO[Unit] =
    query(
      pi,
      s"""mutation {
            updateObservations(input: {
              WHERE: { id: { EQ: "$oid" } }
              SET: { observingMode: { gmosNorthLongSlit: { nodAndShuffle: $nodAndShuffle } } }
            }) {
              observations { id }
            }
          }"""
    ).void

  private def darksOf(pid: Program.Id): IO[List[Observation.Id]] =
    queryCalibrationsWithRole(pid, CalibrationRole.DaytimeDark)

  private def cyclesOf(oid: Observation.Id): IO[Option[Int]] =
    query(
      serviceUser,
      s"""query {
            observation(observationId: "$oid") {
              observingMode { gmosNorthLongSlit { nodAndShuffle { shuffleCycles } } }
            }
          }"""
    ).map(_.hcursor.downFields("observation", "observingMode", "gmosNorthLongSlit", "nodAndShuffle", "shuffleCycles").as[Int].toOption)

  private def recalc(pid: Program.Id, oid: Observation.Id): IO[(List[Observation.Id], List[Observation.Id])] =
    runObscalcUpdate(pid, oid) *> recalculateCalibrations(pid, when, oid)

  private def withObservation(mode: String): IO[(Program.Id, Target.Id, Observation.Id)] =
    for
      pid <- createProgramAs(pi)
      tid <- createTargetWithProfileAs(pi, pid)
      oid <- createObservationWithModeAs(pi, pid, List(tid), mode)
    yield (pid, tid, oid)

  test("a nod & shuffle observation gets one dark in the Calibrations group"):
    for
      (pid, _, oid) <- withObservation(longSlit("{ explicitShuffleCycles: 5 }"))
      _             <- recalc(pid, oid)
      darks         <- darksOf(pid)
      gid           <- queryObservation(darks.head).map(_.groupId)
      group         <- gid.traverse(queryGroupNameAndRoles)
      cycles        <- cyclesOf(darks.head)
    yield
      assertEquals(darks.size, 1)
      assertEquals(group.map(_.name), PerProgramPerConfigCalibrationsService.CalibrationsGroupName.value.some)
      assertEquals(cycles, 5.some)

  test("no dark without nod & shuffle"):
    for
      (pid, _, oid) <- withObservation(longSlit("null"))
      _             <- recalc(pid, oid)
      darks         <- darksOf(pid)
    yield assertEquals(darks, Nil)

  test("observations with the same nod & shuffle share one dark; other cycles get their own"):
    for
      (pid, tid, oid) <- withObservation(longSlit("{ explicitShuffleCycles: 5 }"))
      same            <- createObservationWithModeAs(pi, pid, List(tid), longSlit("{ explicitShuffleCycles: 5 }"))
      other           <- createObservationWithModeAs(pi, pid, List(tid), longSlit("{ explicitShuffleCycles: 3 }"))
      _               <- List(same, other).traverse_(runObscalcUpdate(pid, _))
      _               <- recalc(pid, oid)
      darks           <- darksOf(pid)
      cycles          <- darks.traverse(cyclesOf)
    yield assertEquals(cycles.flatten.toSet, Set(5, 3))

  test("a second calibration pass keeps the one dark"):
    for
      (pid, _, oid)    <- withObservation(longSlit("{}"))
      _                <- recalc(pid, oid)
      before           <- darksOf(pid)
      (added, removed) <- recalculateCalibrations(pid, when, oid)
      after            <- darksOf(pid)
    yield
      assertEquals(before.size, 1)
      assertEquals(after, before)
      assertEquals(added.filter(before.contains), Nil)
      assertEquals(removed, Nil)

  test("turning nod & shuffle off removes the untaken dark"):
    for
      (pid, _, oid) <- withObservation(longSlit("{}"))
      _             <- recalc(pid, oid)
      before        <- darksOf(pid)
      _             <- setNodAndShuffle(oid, "null")
      _             <- recalc(pid, oid)
      after         <- darksOf(pid)
    yield
      assertEquals(before.size, 1)
      assertEquals(after, Nil)

  test("a changed nod & shuffle replaces the untaken dark"):
    for
      (pid, _, oid) <- withObservation(longSlit("{ explicitShuffleCycles: 5 }"))
      _             <- recalc(pid, oid)
      before        <- darksOf(pid)
      _             <- setNodAndShuffle(oid, "{ explicitShuffleCycles: 3 }")
      _             <- recalc(pid, oid)
      after         <- darksOf(pid)
      cycles        <- after.traverse(cyclesOf)
    yield
      assertEquals(after.size, 1)
      assertNotEquals(after, before)
      assertEquals(cycles.flatten, List(3))

  // The mode is not usable until its problems are fixed, so nothing is
  // calibrated yet.
  test("no dark for an observation that is not defined"):
    for
      (pid, _, oid) <- withObservation(longSlit("{}", fpu = "LONG_SLIT_0_50"))
      _             <- recalc(pid, oid)
      darks         <- darksOf(pid)
    yield assertEquals(darks, Nil)

  test("an inactive observation loses its untaken dark"):
    for
      (pid, _, oid) <- withObservation(longSlit("{}"))
      _             <- recalc(pid, oid)
      before        <- darksOf(pid)
      _             <- setObservationWorkflowState(pi, oid, ObservationWorkflowState.Inactive)
      _             <- recalculateCalibrations(pid, when, oid)
      after         <- darksOf(pid)
    yield
      assertEquals(before.size, 1)
      assertEquals(after, Nil)

  // A dark is a daytime calibration, often taken after its science.
  test("a completed observation keeps its untaken dark"):
    for
      (pid, _, oid) <- withObservation(longSlit("{}"))
      _             <- recalc(pid, oid)
      before        <- darksOf(pid)
      _             <- declareExecutionComplete(oid)
      _             <- recalc(pid, oid)
      after         <- darksOf(pid)
    yield
      assertEquals(before.size, 1)
      assertEquals(after, before)

  test("an untaken dark follows the best band of the observations it serves"):
    for
      (pid, tid, oid) <- withObservation(longSlit("{}"))
      other           <- createObservationWithModeAs(pi, pid, List(tid), longSlit("{}"))
      _               <- runObscalcUpdate(pid, other)
      _               <- recalc(pid, oid)
      dark            <- darksOf(pid).map(_.head)
      none0           <- queryScienceBand(dark)
      _               <- setAllocationsAs(staff, pid, List(
                           AllocationInput(TimeAccountingCategory.US, ScienceBand.Band2, 1.hourTimeSpan),
                           AllocationInput(TimeAccountingCategory.US, ScienceBand.Band3, 1.hourTimeSpan)
                         ))
      _               <- setScienceBandAs(pi, oid, ScienceBand.Band3.some)
      _               <- setScienceBandAs(pi, other, ScienceBand.Band2.some)
      _               <- runObscalcUpdate(pid, other)
      _               <- recalc(pid, oid)
      darks           <- darksOf(pid)
      band            <- queryScienceBand(dark)
    yield
      assertEquals(none0, none)
      assertEquals(darks, List(dark))
      assertEquals(band, ScienceBand.Band2.some)

  test("the dark is 15 day-cal darks of the time per position, shuffled without nodding"):
    for
      (pid, _, oid) <- withObservation(longSlit("{ explicitShuffleCycles: 5 }"))
      _             <- recalc(pid, oid)
      dark          <- darksOf(pid).map(_.head)
      _             <- runObscalcUpdate(pid, dark)
      c             <- query(
                         pi,
                         s"""query {
                               executionConfig(observationId: "$dark") {
                                 gmosNorth {
                                   static {
                                     nodAndShuffle {
                                       telescopeConfigA { offset { q { arcseconds } } guiding }
                                       telescopeConfigB { offset { q { arcseconds } } guiding }
                                       shuffleOffset
                                       shuffleCycles
                                       useElectronicOffsetting
                                     }
                                   }
                                   acquisition { nextAtom { observeClass } }
                                   science {
                                     nextAtom {
                                       steps {
                                         observeClass
                                         stepConfig { stepType }
                                         telescopeConfig { guiding }
                                         instrumentConfig {
                                           exposure { seconds }
                                           gratingConfig { grating }
                                           filter
                                           fpu { builtin }
                                         }
                                       }
                                     }
                                     possibleFuture { observeClass }
                                   }
                                 }
                               }
                             }"""
                       )
    yield
      val gmos  = c.hcursor.downFields("executionConfig", "gmosNorth")
      val ns    = gmos.downFields("static", "nodAndShuffle")
      val steps = gmos.downFields("science", "nextAtom", "steps").as[List[Json]].toOption.orEmpty
      assertEquals(ns.downField("shuffleCycles").as[Int].toOption, 5.some)
      assertEquals(ns.downField("shuffleOffset").as[Int].toOption, 1392.some)
      assertEquals(ns.downField("useElectronicOffsetting").as[Boolean].toOption, false.some)
      List("telescopeConfigA", "telescopeConfigB").foreach: position =>
        assertEquals(ns.downFields(position, "guiding").as[String].toOption, "DISABLED".some)
        assert(ns.downFields(position, "offset", "q", "arcseconds").as[BigDecimal].toOption.exists(_.compare(BigDecimal(0)) === 0))
      assertEquals(steps.size, 15)
      steps.foreach: step =>
        val s    = step.hcursor
        val inst = s.downField("instrumentConfig")
        assertEquals(s.downField("observeClass").as[String].toOption, "DAY_CAL".some)
        assertEquals(s.downFields("stepConfig", "stepType").as[String].toOption, "DARK".some)
        assertEquals(s.downFields("telescopeConfig", "guiding").as[String].toOption, "DISABLED".some)
        assert(inst.downFields("exposure", "seconds").as[BigDecimal].toOption.exists(_.compare(BigDecimal(60)) === 0))
        assert(inst.downField("gratingConfig").focus.exists(_.isNull))
        assertEquals(inst.downField("filter").as[String].toOption, "R_PRIME".some)
        assert(inst.downField("fpu").focus.exists(_.isNull))
      assertEquals(gmos.downFields("science", "possibleFuture").as[List[Json]].toOption, List.empty[Json].some)
      assert(gmos.downFields("acquisition", "nextAtom").focus.forall(_.isNull))

  test("a GMOS South IFU nod & shuffle observation gets a dark"):
    for
      (pid, _, oid) <- withObservation(ifu("{}"))
      _             <- recalc(pid, oid)
      darks         <- darksOf(pid)
    yield assertEquals(darks.size, 1)

  // Without a mask, as that is enough for the option to resolve: the dark
  // takes the mode, and so the mask, of the observation it calibrates.
  test("a GMOS North MOS nod & shuffle observation gets a dark, kept by a second pass"):
    val mos: String =
      """
        gmosNorthMos: {
          grating: R831_G5302
          filter: R_PRIME
          customMask: { slitWidth: CUSTOM_WIDTH_0_50 }
          centralWavelength: { nanometers: 500 }
          nodAndShuffle: { explicitShuffleCycles: 5 }
        }
      """
    for
      (pid, _, oid) <- withObservation(mos)
      _             <- recalc(pid, oid)
      first         <- darksOf(pid)
      _             <- recalc(pid, oid)
      second        <- darksOf(pid)
    yield
      assertEquals(first.size, 1)
      assertEquals(second, first)
