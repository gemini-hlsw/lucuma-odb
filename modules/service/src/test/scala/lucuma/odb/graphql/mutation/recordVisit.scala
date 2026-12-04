// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.data.NonEmptySet
import cats.effect.IO
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.numeric.PosLong
import io.circe.Json
import io.circe.literal.*
import lucuma.core.enums.Flamingos2Disperser
import lucuma.core.enums.Flamingos2Filter
import lucuma.core.enums.Flamingos2Fpu
import lucuma.core.enums.GcalArc
import lucuma.core.enums.GcalBaselineType
import lucuma.core.enums.GcalContinuum
import lucuma.core.enums.GcalDiffuser
import lucuma.core.enums.GcalFilter
import lucuma.core.enums.GcalShutter
import lucuma.core.enums.GmosAmpGain
import lucuma.core.enums.GmosGratingOrder
import lucuma.core.enums.GmosNorthFilter
import lucuma.core.enums.GmosNorthFpu
import lucuma.core.enums.GmosNorthGrating
import lucuma.core.enums.GmosSouthFilter
import lucuma.core.enums.GmosSouthFpu
import lucuma.core.enums.GmosSouthGrating
import lucuma.core.enums.GmosXBinning
import lucuma.core.enums.GmosYBinning
import lucuma.core.enums.GnirsFpuSlit
import lucuma.core.enums.GnirsGrating
import lucuma.core.enums.GnirsPixelScale
import lucuma.core.enums.GnirsPrism
import lucuma.core.enums.GnirsWellDepth
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.enums.StepStage
import lucuma.core.enums.UseElectronicOffsetting
import lucuma.core.math.Angle
import lucuma.core.math.BoundedInterval
import lucuma.core.math.Offset
import lucuma.core.math.Wavelength
import lucuma.core.model.Observation
import lucuma.core.model.ServiceUser
import lucuma.core.model.User
import lucuma.core.model.Visit
import lucuma.core.model.sequence.StepConfig.Gcal
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.gmos.GmosNodAndShuffle
import lucuma.core.model.sequence.gnirs.GnirsFpu
import lucuma.core.util.CalculationState
import lucuma.core.util.IdempotencyKey
import lucuma.core.util.TimeSpan
import lucuma.odb.data.OdbError
import lucuma.odb.data.StepExecutionState
import lucuma.odb.sequence.gmos.InitialConfigs
import lucuma.odb.service.Services
import lucuma.odb.smartgcal.data.Flamingos2
import lucuma.odb.smartgcal.data.Gmos
import lucuma.odb.smartgcal.data.Gnirs
import lucuma.odb.smartgcal.data.Igrins2
import lucuma.odb.smartgcal.data.SmartGcalValue
import lucuma.odb.smartgcal.data.SmartGcalValue.LegacyInstrumentConfig
import lucuma.odb.util.Codecs.observation_id
import skunk.Session
import skunk.codec.numeric.int8
import skunk.implicits.*

class recordVisit extends OdbSuite with query.GenerationTestSupport with ExecutionState:

  val service: ServiceUser = TestUsers.service(nextId)

  override lazy val validUsers: List[User] = List(service)

  val gn_key_0_50: Gmos.TableKey[GmosNorthGrating, GmosNorthFilter, GmosNorthFpu] =
    Gmos.TableKey(
      Gmos.GratingConfigKey(
        GmosNorthGrating.R831_G5302,
        GmosGratingOrder.One,
        BoundedInterval.unsafeOpenUpper(Wavelength.Min, Wavelength.Max)
      ).some,
      GmosNorthFilter.RPrime.some,
      GmosNorthFpu.LongSlit_0_50.some,
      GmosXBinning.One,
      GmosYBinning.Two,
      GmosAmpGain.Low
    )

  val gs_key_0_50: Gmos.TableKey[GmosSouthGrating, GmosSouthFilter, GmosSouthFpu] =
    Gmos.TableKey(
      Gmos.GratingConfigKey(
        GmosSouthGrating.B1200_G5321,
        GmosGratingOrder.One,
        BoundedInterval.unsafeOpenUpper(Wavelength.Min, Wavelength.Max)
      ).some,
      GmosSouthFilter.RPrime.some,
      GmosSouthFpu.LongSlit_0_50.some,
      GmosXBinning.One,
      GmosYBinning.Two,
      GmosAmpGain.Low
    )

  val f2_key_HK: Flamingos2.TableKey =
    Flamingos2.TableKey(
      Flamingos2Disperser.R1200HK.some,
      Flamingos2Filter.JLow,
      Flamingos2Fpu.LongSlit2.some
    )

  private def gnirs_key(pixelScale: GnirsPixelScale): Gnirs.TableKey =
    Gnirs.TableKey(
      pixelScale,
      GnirsGrating.D111.some,
      GnirsPrism.Mirror.some,
      BoundedInterval.unsafeOpenUpper(Wavelength.Min, Wavelength.Max),
      GnirsFpu.Spectroscopy.Slit(GnirsFpuSlit.LongSlit_0_30),
      GnirsWellDepth.Shallow
    )

  val flat =
    SmartGcalValue(
      Gcal(
        Gcal.Lamp.fromContinuum(GcalContinuum.QuartzHalogen5W),
        GcalFilter.Gmos,
        GcalDiffuser.Ir,
        GcalShutter.Open
      ),
      GcalBaselineType.Night,
      NonNegInt.unsafeFrom(1),
      LegacyInstrumentConfig(
        TimeSpan.unsafeFromMicroseconds(1_000_000L)
      )
    )

  val arc =
    SmartGcalValue(
      Gcal(
        Gcal.Lamp.fromArcs(NonEmptySet.one(GcalArc.CuArArc)),
        GcalFilter.None,
        GcalDiffuser.Visible,
        GcalShutter.Closed
      ),
      GcalBaselineType.Day,
      NonNegInt.unsafeFrom(1),
      LegacyInstrumentConfig(
        TimeSpan.unsafeFromMicroseconds(1_000_000L)
      )
    )

  private val Line1: PosLong =
    PosLong.unsafeFrom(1)

  override def dbInitialization: Option[Session[IO] => IO[Unit]] = Some: s =>
    val gn_rows: List[Gmos.TableRow.North] =
      List(
        Gmos.TableRow(Line1, gn_key_0_50, flat),
        Gmos.TableRow(Line1, gn_key_0_50, arc),
      )

    val gs_rows: List[Gmos.TableRow.South] =
      List(
        Gmos.TableRow(Line1, gs_key_0_50, flat),
        Gmos.TableRow(Line1, gs_key_0_50, arc)
      )

    val f2_rows: List[Flamingos2.TableRow] =
      List(
        Flamingos2.TableRow(Line1, f2_key_HK, flat),
        Flamingos2.TableRow(Line1, f2_key_HK, arc)
      )

    val ig2_rows: List[Igrins2.TableRow] =
      List(
        Igrins2.TableRow(Line1, Igrins2.TableKey, flat),
        Igrins2.TableRow(Line1, Igrins2.TableKey, arc)
      )

    val gnirs_rows: List[Gnirs.TableRow] =
      List(GnirsPixelScale.PixelScale_0_05, GnirsPixelScale.PixelScale_0_15).flatMap: ps =>
        List(
          Gnirs.TableRow(Line1, gnirs_key(ps), flat),
          Gnirs.TableRow(Line1, gnirs_key(ps), arc)
        )

    servicesFor(service /* doesn't matter*/).map(_(s)).use: services =>
      services.transactionally:

        val f2 = f2_rows.zipWithIndex.traverse_ : (r, i) =>
          Services.asSuperUser:
            services.smartGcalService.insertFlamingos2(i, r)

        val ig2 = ig2_rows.zipWithIndex.traverse_ : (r, i) =>
          Services.asSuperUser:
            services.smartGcalService.insertIgrins2(i, r)

        val north = gn_rows.zipWithIndex.traverse_ : (r, i) =>
          Services.asSuperUser:
            services.smartGcalService.insertGmosNorth(i, r)

        val south = gs_rows.zipWithIndex.traverse_ : (r, i) =>
          Services.asSuperUser:
            services.smartGcalService.insertGmosSouth(i, r)

        val gnirs = gnirs_rows.zipWithIndex.traverse_ : (r, i) =>
          Services.asSuperUser:
            services.smartGcalService.insertGnirs(i, r)

        f2 *> ig2 *> north *> south *> gnirs

  private def recordVisitTest(
    mode:     ObservingModeType,
    user:     User,
    query:    Observation.Id => String,
    expected: Either[Observation.Id => String, Json]
  ): IO[Unit] =
    for
      pid <- createProgramAs(user)
      tid <- createTargetWithProfileAs(user, pid)
      oid <- createObservationAs(user, pid, mode.some, tid)
      _   <- expectSuccessOrOdbError(user, query(oid), expected.leftMap: f =>
        case OdbError.InvalidObservation(_, Some(d)) if d === f(oid) => ()
      )
    yield ()

  test("recordVisit - GMOS North"):

    recordVisitTest(
      ObservingModeType.GmosNorthLongSlit,
      service,
      oid => s"""
        mutation {
          recordVisit(input: {
            observationId: "$oid",
          }) {
            visit {
              gmosNorth {
                stageMode
                detector
                mosPreImaging
                nodAndShuffle {
                  shuffleCycles
                }
              }
              gmosSouth {
                stageMode
              }
            }
          }
        }
      """,
      json"""
      {
        "recordVisit": {
          "visit": {
            "gmosNorth": {
              "stageMode": "FOLLOW_XY",
              "detector": "HAMAMATSU",
              "mosPreImaging": "IS_NOT_MOS_PRE_IMAGING",
              "nodAndShuffle": null
            },
            "gmosSouth": null
          }
        }
      }
      """.asRight
    )

  private val nodAndShuffleCount: IO[Long] =
    withSession(_.unique(sql"SELECT count(*) FROM t_gmos_nod_and_shuffle".query(int8)))

  test("recordVisit - GMOS North nod & shuffle"):
    val nodAndShuffle: GmosNodAndShuffle =
      GmosNodAndShuffle(
        TelescopeConfig(Offset.Zero, StepGuideState.Enabled, OffsetPurpose.Object),
        TelescopeConfig(Offset(Offset.P.Zero, Offset.Q(Angle.fromMicroarcseconds(15_000_000L))), StepGuideState.Disabled, OffsetPurpose.Sky),
        UseElectronicOffsetting.True,
        PosInt.unsafeFrom(1392),
        PosInt.unsafeFrom(10)
      )

    val expected: Json =
      json"""
        {
          "stageMode": "FOLLOW_XY",
          "nodAndShuffle": {
            "telescopeConfigA": {
              "offset": { "p": { "arcseconds": 0.000000 }, "q": { "arcseconds": 0.000000 } },
              "guiding": "ENABLED",
              "purpose": "OBJECT"
            },
            "telescopeConfigB": {
              "offset": { "p": { "arcseconds": 0.000000 }, "q": { "arcseconds": 15.000000 } },
              "guiding": "DISABLED",
              "purpose": "SKY"
            },
            "useElectronicOffsetting": true,
            "shuffleOffset": 1392,
            "shuffleCycles": 10
          }
        }
      """

    val static: String =
      """
        stageMode
        nodAndShuffle {
          telescopeConfigA { offset { p { arcseconds } q { arcseconds } } guiding purpose }
          telescopeConfigB { offset { p { arcseconds } q { arcseconds } } guiding purpose }
          useElectronicOffsetting
          shuffleOffset
          shuffleCycles
        }
      """

    for
      pid <- createProgramAs(service)
      tid <- createTargetWithProfileAs(service, pid)
      oid <- createObservationAs(service, pid, ObservingModeType.GmosNorthLongSlit.some, tid)
      n   <- nodAndShuffleCount
      _   <- withServices(service): services =>
               services.transactionally:
                 services.gmosSequenceService.insertGmosNorthStatic(oid, InitialConfigs.GmosNorthStatic.copy(nodAndShuffle = nodAndShuffle.some))
      _   <- expect(
               service,
               s"""mutation { recordVisit(input: { observationId: "$oid" }) { visit { gmosNorth { $static } } } }""",
               json"""{ "recordVisit": { "visit": { "gmosNorth": $expected } } }""".asRight
             )
      n0  <- nodAndShuffleCount
      _   <- withSession(_.execute(sql"DELETE FROM t_gmos_north_static WHERE c_observation_id = $observation_id".command)(oid))
      n1  <- nodAndShuffleCount
    yield assertEquals((n0 - n, n1 - n), (1L, 0L))

  test("recordVisit - idempotencyKey"):
    val idm   = IdempotencyKey.FromString.getOption("7304956b-45ab-45b6-8db1-ae6f743b519c").get
    val setup =
      for
        pid <- createProgramAs(service)
        tid <- createTargetWithProfileAs(service, pid)
        oid <- createObservationAs(service, pid, ObservingModeType.GmosNorthLongSlit.some, tid)
      yield oid

    def recordVisit(oid: Observation.Id): IO[(Visit.Id, IdempotencyKey)] =
      query(
        user  = service,
        query = s"""
          mutation {
            recordVisit(input: {
              observationId: "$oid"
              idempotencyKey: "${IdempotencyKey.FromString.reverseGet(idm)}"
            }) {
              visit {
                id
                idempotencyKey
              }
            }
          }
        """
      ).map: js =>
        val v = js.hcursor.downFields("recordVisit", "visit")
        (
          v.downField("id").require[Visit.Id],
          v.downField("idempotencyKey").require[IdempotencyKey]
        )

    assertIOBoolean:
      for
        o        <- setup
        (v0, k0) <- recordVisit(o)
        (v1, k1) <- recordVisit(o)
      yield (v0 === v1) && (k0 === idm) && (k1 === idm)

  test("recordVisit - idempotencyKey (slew)"):
    val idm0  = IdempotencyKey.FromString.getOption("100fbce7-73eb-4c82-8a1e-e987a087b89d").get
    val idm1  = IdempotencyKey.FromString.getOption("c7adcb5c-b0c4-404b-a01a-89b7658ebfac").get

    val setup =
      for
        pid <- createProgramAs(service)
        tid <- createTargetWithProfileAs(service, pid)
        oid <- createObservationAs(service, pid, ObservingModeType.GmosNorthLongSlit.some, tid)
      yield oid

    def recordSlew(oid: Observation.Id): IO[Visit.Id] =
      query(
        user  = service,
        query = s"""
          mutation {
            addSlewEvent(input: {
              observationId: "$oid"
              slewStage: START_SLEW
              idempotencyKey: "${IdempotencyKey.FromString.reverseGet(idm0)}"
            }) {
              event {
                visit { id }
              }
            }
          }
        """
      ).map: js =>
        js.hcursor
          .downFields("addSlewEvent", "event", "visit", "id")
          .require[Visit.Id]

    def recordVisit(oid: Observation.Id): IO[Visit.Id] =
      query(
        user  = service,
        query = s"""
          mutation {
            recordVisit(input: {
              observationId: "$oid"
              idempotencyKey: "${IdempotencyKey.FromString.reverseGet(idm1)}"
            }) {
              visit { id }
            }
          }
        """
      ).map: js =>
        js.hcursor
          .downFields("recordVisit", "visit", "id")
          .require[Visit.Id]

    assertIOBoolean:
      for
        o  <- setup
        v0 <- recordSlew(o)
        v1 <- recordVisit(o)
      yield v0 === v1

  test("recordVisit - GMOS South"):

    recordVisitTest(
      ObservingModeType.GmosSouthLongSlit,
      service,
      oid => s"""
        mutation {
          recordVisit(input: {
            observationId: "$oid",
          }) {
            visit {
              gmosSouth {
                stageMode
                detector
                mosPreImaging
                nodAndShuffle {
                  shuffleCycles
                }
              }
            }
          }
        }
      """,
      json"""
      {
        "recordVisit": {
          "visit": {
            "gmosSouth": {
              "stageMode": "FOLLOW_XYZ",
              "detector": "HAMAMATSU",
              "mosPreImaging": "IS_NOT_MOS_PRE_IMAGING",
              "nodAndShuffle": null
            }
          }
        }
      }
      """.asRight
    )

  test("recordVisit - F2"):

    recordVisitTest(
      ObservingModeType.Flamingos2LongSlit,
      service,
      oid => s"""
        mutation {
          recordVisit(input: {
            observationId: "$oid",
          }) {
            visit {
              flamingos2 {
                mosPreImaging
                useElectronicOffsetting
              }
              gmosNorth {
                stageMode
              }
              gmosSouth {
                stageMode
              }
            }
          }
        }
      """,
      json"""
      {
        "recordVisit": {
          "visit": {
            "flamingos2": {
              "mosPreImaging": "IS_NOT_MOS_PRE_IMAGING",
              "useElectronicOffsetting": false
            },
            "gmosNorth": null,
            "gmosSouth": null
          }
        }
      }
      """.asRight
    )

  test("recordVisit - IGRINS2"):

    recordVisitTest(
      ObservingModeType.Igrins2LongSlit,
      service,
      oid => s"""
        mutation {
          recordVisit(input: {
            observationId: "$oid",
          }) {
            visit {
              igrins2 {
                saveSVCImages
                offsetMode
              }
              flamingos2 {
                mosPreImaging
              }
              gmosNorth {
                stageMode
              }
            }
          }
        }
      """,
      json"""
      {
        "recordVisit": {
          "visit": {
            "igrins2": {
              "saveSVCImages": false,
              "offsetMode": "NOD_ALONG_SLIT"
            },
            "flamingos2": null,
            "gmosNorth": null
          }
        }
      }
      """.asRight
    )

  test("recordVisit - GNIRS"):

    recordVisitTest(
      ObservingModeType.GnirsLongSlit,
      service,
      oid => s"""
        mutation {
          recordVisit(input: {
            observationId: "$oid",
          }) {
            visit {
              gnirs {
                wellDepth
              }
              igrins2 {
                saveSVCImages
              }
              gmosNorth {
                stageMode
              }
            }
          }
        }
      """,
      json"""
      {
        "recordVisit": {
          "visit": {
            "gnirs": {
              "wellDepth": "SHALLOW"
            },
            "igrins2": null,
            "gmosNorth": null
          }
        }
      }
      """.asRight
    )

  test("recordVisit - abandon steps"):
    assertIOBoolean:
      for
        pid <- createProgramAs(service)
        tid <- createTargetWithProfileAs(service, pid)
        oid <- createObservationAs(service, pid, ObservingModeType.GmosNorthLongSlit.some, tid)
        o2  <- createObservationAs(service, pid, ObservingModeType.GmosNorthLongSlit.some, tid)
        sa  <- firstAcquisitionAtomStepIds(service, oid)
        ss  <- firstScienceAtomStepIds(service, oid)
        v0  <- recordVisitAs(service, oid)
        _   <- addStepEventAs(service, sa(0), v0, StepStage.StartStep)
        _   <- addStepEventAs(service, ss(0), v0, StepStage.StartStep)
        e0  <- stepExecutionState(service, oid)
        // A visit for another observation on the same instrument ends ours.
        _   <- recordVisitAs(service, o2)
        e1  <- stepExecutionState(service, oid)
      yield (e0 === List(StepExecutionState.Abandoned, StepExecutionState.Ongoing)) &&
            e1.forall(_ === StepExecutionState.Abandoned)

  // The number of steps of every type in the observation's remaining science
  // sequence, according to its stored execution digest.
  def remainingSteps(oid: Observation.Id): IO[Int] =
    query(
      user  = service,
      query = s"""
        query {
          observation(observationId: "$oid") {
            execution {
              digest {
                value {
                  science {
                    steps {
                      bias { count }
                      dark { count }
                      arc { count }
                      flat { count }
                      science { count }
                    }
                  }
                }
              }
            }
          }
        }
      """
    ).flatMap: js =>
      val steps = js.hcursor.downFields("observation", "execution", "digest", "value", "science", "steps")
      List("bias", "dark", "arc", "flat", "science")
        .traverse(k => steps.downFields(k, "count").as[Int])
        .map(_.sum)
        .leftMap(f => new RuntimeException(f.message))
        .liftTo[IO]

  test("recordVisit - abandoning another observation's step invalidates its obscalc"):
    for
      pid <- createProgramAs(service)
      tid <- createTargetWithProfileAs(service, pid)
      oid <- createObservationAs(service, pid, ObservingModeType.GmosNorthLongSlit.some, tid)
      o2  <- createObservationAs(service, pid, ObservingModeType.GmosNorthLongSlit.some, tid)
      ss  <- firstScienceAtomStepIds(service, oid)
      v0  <- recordVisitAs(service, oid)
      _   <- addStepEventAs(service, ss(0), v0, StepStage.StartStep)
      _   <- runObscalcUpdateAs(service, pid, oid)
      r0  <- remainingSteps(oid)        // includes the ongoing step
      _   <- recordVisitAs(service, o2)
      c0  <- obscalcRow(oid).map(_._1)  // marked, not yet invalidated
      _   <- invalidateMarkedAs(service)
      c1  <- obscalcRow(oid).map(_._1)
      n   <- invalidateMarkedAs(service) // the mark is gone
      _   <- runObscalcUpdateAs(service, pid, oid)
      r1  <- remainingSteps(oid)
    yield
      assertEquals(c0, CalculationState.Ready)
      assertEquals(c1, CalculationState.Pending)
      assertEquals(n, 0)
      assertEquals(r1, r0 - 1)

  // The stored workflow state of the observation.
  def workflowState(oid: Observation.Id): IO[ObservationWorkflowState] =
    query(
      user  = service,
      query = s"""
        query {
          observation(observationId: "$oid") {
            workflow { value { state } }
          }
        }
      """
    ).flatMap: js =>
      js.hcursor
        .downFields("observation", "workflow", "value", "state")
        .as[ObservationWorkflowState]
        .leftMap(f => new RuntimeException(f.message))
        .liftTo[IO]

  test("recordVisit - abandoning another observation's last step completes its workflow"):
    for
      pid <- createProgramAs(service)
      tid <- createTargetWithProfileAs(service, pid)
      oid <- createObservationAs(service, pid, ObservingModeType.GmosNorthLongSlit.some, tid)
      o2  <- createObservationAs(service, pid, ObservingModeType.GmosNorthLongSlit.some, tid)
      ss  <- scienceSequenceIds(service, oid).map(_.values.toList.flatten)
      _   <- runObscalcUpdateAs(service, pid, oid)
      n   <- remainingSteps(oid)
      _    = assertEquals(ss.length, n, "expected the whole science sequence")
      v0  <- recordVisitAs(service, oid)
      _   <- ss.init.traverse_ : sid =>
               addStepEventAs(service, sid, v0, StepStage.StartStep) *>
               addStepEventAs(service, sid, v0, StepStage.EndStep)
      _   <- addStepEventAs(service, ss.last, v0, StepStage.StartStep)
      _   <- runObscalcUpdateAs(service, pid, oid)
      w0  <- workflowState(oid)
      _   <- recordVisitAs(service, o2)
      w1  <- workflowState(oid)  // marked, not yet recalculated
      _   <- invalidateMarkedAs(service)
      c   <- obscalcRow(oid).map(_._1)  // so the daemon recalculates it
      _   <- runObscalcUpdateAs(service, pid, oid)
      w2  <- workflowState(oid)
      r2  <- remainingSteps(oid)
    yield
      assertEquals(w0, ObservationWorkflowState.Ongoing)
      assertEquals(w1, ObservationWorkflowState.Ongoing)
      assertEquals(c, CalculationState.Pending)
      assertEquals(w2, ObservationWorkflowState.Completed)
      assertEquals(r2, 0)

  test("recordVisit - a calculation in flight when a visit abandons its step is redone"):
    for
      pid <- createProgramAs(service)
      tid <- createTargetWithProfileAs(service, pid)
      oid <- createObservationAs(service, pid, ObservingModeType.GmosNorthLongSlit.some, tid)
      o2  <- createObservationAs(service, pid, ObservingModeType.GmosNorthLongSlit.some, tid)
      ss  <- firstScienceAtomStepIds(service, oid)
      v0  <- recordVisitAs(service, oid)
      _   <- addStepEventAs(service, ss(0), v0, StepStage.StartStep)
      pc  <- claimObscalcAs(service, oid)
      _   <- recordVisitAs(service, o2)
      _   <- invalidateMarkedAs(service)
      c0  <- obscalcRow(oid).map(_._1)
      c1  <- finishObscalcAs(service, pc)
    yield
      assertEquals(c0, CalculationState.Calculating) // invalidation leaves it calculating
      assertEquals(c1, CalculationState.Pending.some) // but the result is stored as pending

  test("recordVisit - a visit that abandons nothing leaves other observations' obscalc alone"):
    for
      pid <- createProgramAs(service)
      tid <- createTargetWithProfileAs(service, pid)
      oid <- createObservationAs(service, pid, ObservingModeType.GmosNorthLongSlit.some, tid)
      o2  <- createObservationAs(service, pid, ObservingModeType.GmosNorthLongSlit.some, tid)
      ss  <- firstScienceAtomStepIds(service, oid)
      v0  <- recordVisitAs(service, oid)
      _   <- addStepEventAs(service, ss(0), v0, StepStage.StartStep)
      _   <- addStepEventAs(service, ss(0), v0, StepStage.EndStep)
      _   <- runObscalcUpdateAs(service, pid, oid)
      _   <- recordVisitAs(service, o2)
      _   <- invalidateMarkedAs(service)
      c   <- obscalcRow(oid).map(_._1)
    yield assertEquals(c, CalculationState.Ready)

  test("recordVisit - a visit on another instrument does not abandon steps"):
    assertIOBoolean:
      for
        pid <- createProgramAs(service)
        tid <- createTargetWithProfileAs(service, pid)
        oid <- createObservationAs(service, pid, ObservingModeType.GmosNorthLongSlit.some, tid)
        og  <- createObservationAs(service, pid, ObservingModeType.GnirsLongSlit.some, tid)
        os  <- createObservationAs(service, pid, ObservingModeType.GmosSouthLongSlit.some, tid)
        ss  <- firstScienceAtomStepIds(service, oid)
        v0  <- recordVisitAs(service, oid)
        _   <- addStepEventAs(service, ss(0), v0, StepStage.StartStep)
        _   <- recordVisitAs(service, og) // same site, other instrument
        e0  <- stepExecutionState(service, oid)
        _   <- recordVisitAs(service, os) // other site
        e1  <- stepExecutionState(service, oid)
      yield e0 === List(StepExecutionState.Ongoing) &&
            e1 === List(StepExecutionState.Ongoing)
