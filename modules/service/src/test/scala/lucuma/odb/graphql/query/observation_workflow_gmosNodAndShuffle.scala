// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package query

import cats.effect.IO
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import io.circe.Json
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.enums.GmosBinning
import lucuma.core.enums.GmosYBinning
import lucuma.core.enums.Instrument
import lucuma.core.enums.ObservationValidationCode
import lucuma.core.model.Attachment
import lucuma.core.model.Program
import lucuma.core.model.Target
import lucuma.odb.service.workflow.validator.GmosNodAndShuffleValidator
import lucuma.odb.util.Codecs.attachment_id
import skunk.circe.codec.json.jsonb
import skunk.syntax.all.*

class observation_workflow_gmosNodAndShuffle extends ExecutionTestSupportForGmos with MosMaskSupport:

  private val NsSlit: String    = "NS_LONG_SLIT_0_50"
  private val PlainSlit: String = "LONG_SLIT_0_50"

  private def longSlit(
    nodAndShuffle: String,
    fpu:           String         = NsSlit,
    explicitYBin:  Option[String] = None
  ): String =
    s"""
      gmosNorthLongSlit: {
        grating: R831_G5302
        filter: R_PRIME
        fpu: $fpu
        centralWavelength: { nanometers: 500 }
        nodAndShuffle: $nodAndShuffle
        ${explicitYBin.foldMap(b => s"explicitYBin: $b")}
      }
    """

  private def ifu(nodAndShuffle: String, fpu: String): String =
    s"""
      gmosSouthIfu: {
        grating: R600_G5324
        filter: R_PRIME
        fpu: $fpu
        centralWavelength: { nanometers: 500 }
        nodAndShuffle: $nodAndShuffle
      }
    """

  private def configurationValidations(
    mode:   String,
    target: Program.Id => IO[Target.Id]
  ): IO[List[(ObservationValidationCode, List[String])]] =
    for
      pid <- createProgram
      tid <- target(pid)
      oid <- createObservationWithModeAs(pi, pid, List(tid), mode)
      _   <- runObscalcUpdate(pid, oid)
      vs  <- queryObservationValidationsAs(pi, oid)
    yield vs.filter: (code, _) =>
      code === ObservationValidationCode.ConfigurationError ||
      code === ObservationValidationCode.ConfigurationWarning

  private def expectValidations(mode: String, expected: (ObservationValidationCode, List[String])*): IO[Unit] =
    configurationValidations(mode, createTargetWithProfileAs(pi, _)).map(assertEquals(_, expected.toList))

  private def error(msgs: String*): (ObservationValidationCode, List[String]) =
    (ObservationValidationCode.ConfigurationError, msgs.toList)

  private def warning(msgs: String*): (ObservationValidationCode, List[String]) =
    (ObservationValidationCode.ConfigurationWarning, msgs.toList)

  private def position(q: Int): String =
    s"{ offset: { p: { arcseconds: 0 }, q: { arcseconds: $q } } }"

  test("the defaults on a nod & shuffle slit have no configuration validations"):
    expectValidations(longSlit("{}"))

  test("no nod & shuffle on a plain slit has no configuration validations"):
    expectValidations(longSlit("null", fpu = PlainSlit))

  test("a shuffle distance that is not a multiple of the Y binning is an error"):
    expectValidations(
      longSlit("{ explicitShuffleOffset: 1391 }", explicitYBin = "TWO".some),
      error(GmosNodAndShuffleValidator.shuffleOffsetNotBinned(PosInt.unsafeFrom(1391), GmosYBinning(GmosBinning.Two))),
      warning(GmosNodAndShuffleValidator.longSlitShuffleOffset(PosInt.unsafeFrom(1392)))
    )

  test("a long slit shuffle distance other than the detector's is a warning"):
    expectValidations(
      longSlit("{ explicitShuffleOffset: 696 }", explicitYBin = "TWO".some),
      warning(GmosNodAndShuffleValidator.longSlitShuffleOffset(PosInt.unsafeFrom(1392)))
    )

  test("electronic offsetting with a nod it cannot follow is an error"):
    expectValidations(
      longSlit("{ explicitUseElectronicOffsetting: true }"),
      error(GmosNodAndShuffleValidator.ElectronicOffsettingNodTooLong)
    )

  test("a time per position of an odd number of seconds is an error"):
    expectValidations(
      longSlit("{ explicitTimePerPosition: { seconds: 61 } }"),
      error(GmosNodAndShuffleValidator.TimePerPositionNotEven)
    )

  test("equal nod positions are an error"):
    expectValidations(
      longSlit(s"{ explicitTelescopeConfigA: ${position(3)}, explicitTelescopeConfigB: ${position(3)} }"),
      error(GmosNodAndShuffleValidator.SamePositions)
    )

  test("nod & shuffle on a plain slit is an error"):
    expectValidations(
      longSlit("{}", fpu = PlainSlit),
      error(GmosNodAndShuffleValidator.SlitMissing)
    )

  test("a nod & shuffle slit without nod & shuffle is an error"):
    expectValidations(
      longSlit("null"),
      error(GmosNodAndShuffleValidator.SlitWithoutNodAndShuffle)
    )

  test("nod & shuffle on a nonsidereal target is an error"):
    configurationValidations(longSlit("{}"), createNonsiderealTargetAs(pi, _))
      .map: validations =>
        assert(
          validations.exists((code, msgs) =>
            code === ObservationValidationCode.ConfigurationError && msgs.contains(GmosNodAndShuffleValidator.Nonsidereal)
          ),
          validations.toString
        )

  // Reported by the `StepViolationValidator`, from the exposure rules.
  test("a step longer than the cosmic ray limit is an exposure time warning"):
    for
      pid <- createProgram
      tid <- createTargetWithProfileAs(pi, pid)
      oid <- createObservationWithModeAs(pi, pid, List(tid), longSlit("{ explicitShuffleCycles: 20 }"))
      _   <- runObscalcUpdate(pid, oid)
      vs  <- queryObservationValidationsAs(pi, oid)
    yield assert(vs.exists((code, _) => code === ObservationValidationCode.ExposureTimeWarning), vs.toString)

  test("IFU: the defaults on a nod & shuffle unit have no configuration validations"):
    expectValidations(ifu("{}", fpu = "NS_TWO_SLITS"))

  test("IFU: nod & shuffle on a plain unit is an error"):
    expectValidations(
      ifu("{}", fpu = "TWO_SLITS"),
      error(GmosNodAndShuffleValidator.IfuUnitMissing)
    )

  test("IFU: a nod & shuffle unit without nod & shuffle has no configuration validations"):
    expectValidations(ifu("null", fpu = "NS_TWO_SLITS"))

  test("several problems are all reported"):
    expectValidations(
      longSlit(
        s"{ explicitTelescopeConfigA: ${position(3)}, explicitTelescopeConfigB: ${position(3)}, explicitTimePerPosition: { seconds: 61 } }",
        fpu = PlainSlit
      ),
      error(
        GmosNodAndShuffleValidator.SlitMissing,
        GmosNodAndShuffleValidator.TimePerPositionNotEven,
        GmosNodAndShuffleValidator.SamePositions
      )
    )

  // A micro shuffle mask designed for a shuffle of 80 rows, binned by 2.
  private val MicroShuffleMask: Json =
    json"""
      {
        "shuffleDistance": 80,
        "binning": 2,
        "slitLength": { "microarcseconds": 4000000 },
        "bandSize": null,
        "bandOffset": null
      }
    """

  private def mos(nodAndShuffle: String, mask: Option[Attachment.Id]): String =
    s"""
      gmosNorthMos: {
        grating: R831_G5302
        filter: R_PRIME
        customMask: { slitWidth: CUSTOM_WIDTH_0_50${mask.foldMap(a => s", attachmentId: ${a.asJson}")} }
        centralWavelength: { nanometers: 500 }
        nodAndShuffle: $nodAndShuffle
      }
    """

  // The configuration errors of a MOS observation, whose mask has `design`
  // for its nod & shuffle design: null for a mask not designed for it, None
  // for no mask at all.
  private def mosErrors(nodAndShuffle: String, design: Option[Json]): IO[List[String]] =
    for
      pid <- createProgram
      tid <- createTargetWithProfileAs(pi, pid)
      aid <- design.traverse: d =>
               insertMosMaskAttachment(pid, "GN2025AQ001-01_ODF.fits", Instrument.GmosNorth).flatTap: a =>
                 withSession:
                   _.execute(
                     sql"""
                       UPDATE t_attachment
                          SET c_mask_definition = jsonb_set(c_mask_definition, '{nodAndShuffle}', $jsonb)
                        WHERE c_attachment_id = $attachment_id
                     """.command
                   )(d, a)
      oid <- createObservationWithModeAs(pi, pid, List(tid), mos(nodAndShuffle, aid))
      _   <- runObscalcUpdate(pid, oid)
      vs  <- queryObservationValidationsAs(pi, oid)
    yield vs.collect { case (ObservationValidationCode.ConfigurationError, msgs) => msgs }.flatten

  private val MosMessages: List[String] =
    List(
      GmosNodAndShuffleValidator.MaskNotForNodAndShuffle,
      GmosNodAndShuffleValidator.MaskWithoutNodAndShuffle,
      GmosNodAndShuffleValidator.maskMismatch(80, 2)
    )

  private def expectMosErrors(nodAndShuffle: String, design: Option[Json], expected: String*): IO[Unit] =
    mosErrors(nodAndShuffle, design).map(msgs => assertEquals(msgs.filter(MosMessages.contains), expected.toList, msgs.toString))

  test("MOS: the defaults of the mask have no nod & shuffle errors"):
    expectMosErrors("{}", MicroShuffleMask.some)

  test("MOS: before a mask is attached there are no nod & shuffle errors"):
    expectMosErrors("{}", none)

  test("MOS: a shuffle distance other than the mask's is an error"):
    expectMosErrors("{ explicitShuffleOffset: 96 }", MicroShuffleMask.some, GmosNodAndShuffleValidator.maskMismatch(80, 2))

  test("MOS: nod & shuffle with a mask not designed for it is an error"):
    expectMosErrors("{}", Json.Null.some, GmosNodAndShuffleValidator.MaskNotForNodAndShuffle)

  test("MOS: a nod & shuffle mask without nod & shuffle is an error"):
    expectMosErrors("null", MicroShuffleMask.some, GmosNodAndShuffleValidator.MaskWithoutNodAndShuffle)

  test("MOS: a mask not designed for nod & shuffle without it has no nod & shuffle errors"):
    expectMosErrors("null", Json.Null.some)
