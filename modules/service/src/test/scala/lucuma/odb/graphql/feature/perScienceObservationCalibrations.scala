// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package feature

import cats.data.Ior
import cats.data.NonEmptyList
import cats.effect.IO
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.numeric.PosLong
import io.circe.Decoder
import io.circe.Json
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.Flamingos2Fpu
import lucuma.core.enums.GeminiCallForProposalsType.DemoScience
import lucuma.core.enums.GnirsFpuOther
import lucuma.core.enums.GnirsFpuSlit
import lucuma.core.enums.GnirsGrating
import lucuma.core.enums.GnirsPixelScale
import lucuma.core.enums.GnirsPrism
import lucuma.core.enums.GnirsWellDepth
import lucuma.core.enums.GroupTimingType
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.ProposalStatus
import lucuma.core.enums.ScienceBand
import lucuma.core.enums.SequenceCommand
import lucuma.core.enums.TelluricSlot
import lucuma.core.enums.TimeAccountingCategory
import lucuma.core.math.BoundedInterval
import lucuma.core.math.Coordinates
import lucuma.core.math.SignalToNoise
import lucuma.core.math.SingleSN
import lucuma.core.math.TotalSN
import lucuma.core.math.Wavelength
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.Semester
import lucuma.core.model.Target
import lucuma.core.model.User
import lucuma.core.model.sequence.gnirs.GnirsFpu
import lucuma.core.syntax.timespan.*
import lucuma.core.util.CalculationState
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp
import lucuma.itc.IntegrationTime
import lucuma.itc.SignalToNoiseAt
import lucuma.itc.client.SpectroscopyInput
import lucuma.odb.data.OdbError
import lucuma.odb.graphql.input.AllocationInput
import lucuma.odb.graphql.query.ExecutionTestSupportForFlamingos2
import lucuma.odb.graphql.query.ExecutionTestSupportForGnirs
import lucuma.odb.graphql.query.ExecutionTestSupportForIgrins2
import lucuma.odb.graphql.query.ObservingModeSetupOperations
import lucuma.odb.graphql.subscription.SubscriptionUtils
import lucuma.odb.json.wavelength.decoder.given
import lucuma.odb.service.ObsExtract
import lucuma.odb.service.Services
import lucuma.odb.service.TelluricTargetsServiceSuiteSupport
import lucuma.odb.service.UserService
import lucuma.odb.smartgcal.data.Gnirs
import lucuma.odb.smartgcal.data.SmartGcalValue.LegacyInstrumentConfig
import lucuma.odb.util.Codecs.observation_id
import lucuma.odb.util.Codecs.user_state
import org.typelevel.otel4s.trace.Tracer
import skunk.syntax.all.*

import java.time.LocalDateTime
import java.time.ZoneOffset

class perScienceObservationCalibrations
  extends OdbSuite
  with SubscriptionUtils
  with ExecutionTestSupportForFlamingos2
  with ExecutionTestSupportForGnirs
  with ExecutionTestSupportForIgrins2
  with ObservingModeSetupOperations
  with TelluricCalibrationsTestSupport
  with TelluricTargetsServiceSuiteSupport:

  val DefaultSnAt: Wavelength = Wavelength.fromIntNanometers(510).get

  val when = LocalDateTime.of(2024, 1, 1, 12, 0, 0).toInstant(ZoneOffset.UTC)

  // The fake ITC measures the ticket's S/N of 116, so a telluric sized from it lands at 232.
  override def fakeSignalToNoiseAt(w: Wavelength): SignalToNoiseAt =
    // 116 everywhere but 1650nm, which measures 50, so per-wavelength sizing is visible,
    // 1550nm, which measures 30, so the telluric minimum is used, and 2200nm, which
    // measures 0, as the ITC reports for a target too faint to detect.
    val total =
      if w === Wavelength.fromIntNanometers(1650).get then 50
      else if w === Wavelength.fromIntNanometers(1550).get then 30
      else if w === Wavelength.fromIntNanometers(2200).get then 0
      else 116
    SignalToNoiseAt(
      w,
      SingleSN(SignalToNoise.unsafeFromBigDecimalExact(58)),
      TotalSN(SignalToNoise.unsafeFromBigDecimalExact(total))
    )

  // Override fake ITC to vary duration based on exposure time mode
  override def fakeItcSpectroscopyResultFor(input: SpectroscopyInput): Option[IntegrationTime] =
    input.parameters.mode.exposureTimeMode match
      case ExposureTimeMode.TimeAndCountMode(time, count, _) =>
        Some(IntegrationTime(time, count))
      case ExposureTimeMode.SignalToNoiseMode(sn, _) =>
        Some(IntegrationTime(5.minuteTimeSpan, PosInt.unsafeFrom(4)))

  case class GroupInfo(
    id:               Group.Id,
    system:           Boolean,
    name:             String,
    ordered:          Boolean,
    minimumRequired:  Option[Int],
    timing:           Option[GroupTimingType],
    calibrationRoles: List[CalibrationRole],
    parentId:         Option[Group.Id],
    parentIndex:      Int
  ) derives Decoder

  case class ObsWithTarget(
    id:         Observation.Id,
    targetId:   Option[lucuma.core.model.Target.Id],
    targetName: Option[String],
    targetRa:   Option[String],
    targetDec:  Option[String]
  ) derives Decoder

  case class ExposureTimeModeInfo(
    snValue:  Option[SignalToNoise],
    snWAt:    Option[Wavelength],
    txcValue: Option[BigDecimal],
    txcCount: Option[Int],
    txcWvAt:  Option[Wavelength]
  )

  case class AllEtmInfo(
    requirement: ExposureTimeModeInfo,
    acquisition: ExposureTimeModeInfo,
    science:     ExposureTimeModeInfo
  )

  private def queryExposureTimeMode(oid: Observation.Id): IO[ExposureTimeModeInfo] =
    query(
      serviceUser,
      s"""query {
            observation(observationId: "$oid") {
              scienceRequirements {
                exposureTimeMode {
                  signalToNoise {
                    value
                    at { picometers }
                  }
                  timeAndCount {
                    time { minutes }
                    count
                    at { picometers }
                  }
                }
              }
            }
          }"""
    ).map { c =>
      val etm = c.hcursor
        .downField("observation")
        .downField("scienceRequirements")
        .downField("exposureTimeMode")
      val snValue = etm.downField("signalToNoise").downField("value").as[BigDecimal].toOption
        .flatMap(v => SignalToNoise.FromBigDecimalExact.getOption(v))
      val snWAt = etm.downField("signalToNoise").downField("at").as[Wavelength].toOption
      val txcValue = etm.downField("timeAndCount").downField("time").downField("minutes").as[BigDecimal].toOption
      val txcCount = etm.downField("timeAndCount").downField("count").as[Int].toOption
      val txcWvAt = etm.downField("timeAndCount").downField("at").as[Wavelength].toOption
      ExposureTimeModeInfo(snValue, snWAt, txcValue, txcCount, txcWvAt)
    }

  private def queryAllEtms(oid: Observation.Id): IO[AllEtmInfo] =
    query(
      serviceUser,
      s"""query {
            observation(observationId: "$oid") {
              scienceRequirements {
                exposureTimeMode {
                  signalToNoise {
                    value
                    at { picometers }
                  }
                }
              }
              observingMode {
                flamingos2LongSlit {
                  acquisition {
                    exposureTimeMode {
                      signalToNoise {
                        value
                        at { picometers }
                      }
                    }
                  }
                  exposureTimeMode {
                    signalToNoise {
                      value
                      at { picometers }
                    }
                  }
                }
              }
            }
          }"""
    ).map { c =>
      val obs = c.hcursor.downField("observation")
      val reqEtm = obs.downField("scienceRequirements").downField("exposureTimeMode")
      val f2 = obs.downField("observingMode").downField("flamingos2LongSlit")
      val acqEtm = f2.downField("acquisition").downField("exposureTimeMode")
      val sciEtm = f2.downField("exposureTimeMode")

      def parseEtm(cursor: io.circe.ACursor): ExposureTimeModeInfo =
        ExposureTimeModeInfo(
          cursor.downField("signalToNoise").downField("value").as[BigDecimal].toOption
            .flatMap(v => SignalToNoise.FromBigDecimalExact.getOption(v)),
          cursor.downField("signalToNoise").downField("at").as[Wavelength].toOption,
          None, None, None
        )

      AllEtmInfo(parseEtm(reqEtm), parseEtm(acqEtm), parseEtm(sciEtm))
    }

  private def scienceEtmIsExplicit(oid: Observation.Id): IO[Boolean] =
    import skunk.codec.boolean.bool
    withSession: s =>
      s.unique(
        sql"""SELECT c_is_explicit
                FROM t_exposure_time_mode
               WHERE c_observation_id = $observation_id
                 AND c_role = 'science'::e_exposure_time_mode_role""".query(bool)
      )(oid)

  private def scienceEtmSignalToNoise(oid: Observation.Id): IO[List[Option[SignalToNoise]]] =
    withSession: s =>
      s.execute(
        sql"""SELECT c_signal_to_noise
                FROM t_exposure_time_mode
               WHERE c_observation_id = $observation_id
                 AND c_role = 'science'::e_exposure_time_mode_role"""
          .query(lucuma.odb.util.Codecs.signal_to_noise.opt)
      )(oid)

  // Keeps the stored ITC result but breaks its input hash, as GNIRS does after caching.
  private def staleItcHash(oid: Observation.Id): IO[Unit] =
    withSession: s =>
      s.execute(
        sql"""UPDATE t_itc_result
                 SET c_hash = decode(md5('stale'), 'hex')
               WHERE c_observation_id = $observation_id""".command
      )(oid).void

  // Makes the superseded 'initial' science etm a deep S/N request.
  private def deepenInitialScienceEtm(oid: Observation.Id): IO[Unit] =
    withSession: s =>
      s.execute(
        sql"""UPDATE t_exposure_time_mode e
                 SET c_exposure_time_mode = 'signal_to_noise'::e_exp_time_mode,
                     c_signal_to_noise    = 500,
                     c_exposure_time      = NULL,
                     c_exposure_count     = NULL
               WHERE e.c_observation_id = $observation_id
                 AND e.c_role = 'science'::e_exposure_time_mode_role
                 AND EXISTS (
                       SELECT 1
                         FROM t_gnirs_central_wavelength_config g
                        WHERE g.c_exposure_time_mode_id = e.c_exposure_time_mode_id
                          AND g.c_version = 'initial'::e_observing_mode_row_version
                     )""".command
      )(oid).void

  private def queryObservationWithTarget(oid: Observation.Id): IO[ObsWithTarget] =
    query(
      serviceUser,
      s"""query {
            observation(observationId: "$oid") {
              id
              targetEnvironment {
                asterism {
                  id
                  name
                  sidereal {
                    ra { hms }
                    dec { dms }
                  }
                }
              }
            }
          }"""
    ).flatMap { c =>
      val cursor = c.hcursor.downField("observation")
      val asterismCursor = cursor
        .downField("targetEnvironment")
        .downField("asterism")
        .downArray

      val result = for
        id <- cursor.downField("id").as[Observation.Id]
        targetId <- asterismCursor.downField("id").as[Option[lucuma.core.model.Target.Id]]
        targetName <- asterismCursor.downField("name").as[Option[String]]
        targetRa <- asterismCursor.downField("sidereal").downField("ra").downField("hms").as[Option[String]]
        targetDec <- asterismCursor.downField("sidereal").downField("dec").downField("dms").as[Option[String]]
      yield ObsWithTarget(id, targetId, targetName, targetRa, targetDec)

      result.leftMap(f => new RuntimeException(f.message)).liftTo[IO]
    }

  private def queryTargetExists(tid: lucuma.core.model.Target.Id): IO[Boolean] =
    query(
      serviceUser,
      s"""query {
            target(targetId: "$tid") {
              id
            }
          }"""
    ).map { c =>
      c.hcursor.downField("target").focus.exists(!_.isNull)
    }

  private def queryTargetSed(tid: lucuma.core.model.Target.Id): IO[Option[String]] =
    query(
      serviceUser,
      s"""query {
            target(targetId: "$tid") {
              sourceProfile {
                point {
                  bandNormalized {
                    sed { stellarLibrary }
                  }
                }
              }
            }
          }"""
    ).map { c =>
      c.hcursor
        .downField("target")
        .downField("sourceProfile")
        .downField("point")
        .downField("bandNormalized")
        .downField("sed")
        .downField("stellarLibrary")
        .as[String]
        .toOption
    }

  private def queryGroup(gid: Group.Id): IO[GroupInfo] =
    query(
      serviceUser,
      s"""query {
            group(groupId: "$gid") {
              id
              system
              name
              constraints {
                ... on AndGroupConstraints {
                  ordered
                  timing {
                    type
                  }
                }
                ... on OrGroupConstraints {
                  minimumRequired
                }
              }
              calibrationRoles
              parentId
              parentIndex
            }
          }"""
    ).flatMap { c =>
      // GroupInfo reads the constraints' fields alongside the group's own, and
      // of an AND group's timing only its type.
      val g = c.hcursor.downField("group")
      val t = Json.obj("timing" -> g.downFields("constraints", "timing", "type").focus.asJson)
      g.focus.flatMap(j => g.downField("constraints").focus.map(j.deepMerge)).map(_.deepMerge(t)).getOrElse(Json.Null).as[GroupInfo]
        .leftMap(f => new RuntimeException(f.message))
        .liftTo[IO]
    }

  private def updateFlamingos2Fpu(oid: Observation.Id, fpu: Flamingos2Fpu): IO[Unit] =
    val fpuTag = fpu match
      case Flamingos2Fpu.LongSlit1 => "LONG_SLIT_1"
      case Flamingos2Fpu.LongSlit2 => "LONG_SLIT_2"
      case Flamingos2Fpu.LongSlit3 => "LONG_SLIT_3"
      case Flamingos2Fpu.LongSlit4 => "LONG_SLIT_4"
      case Flamingos2Fpu.LongSlit6 => "LONG_SLIT_6"
      case Flamingos2Fpu.LongSlit8 => "LONG_SLIT_8"
      case _                       => fpu.tag.toUpperCase.replace("LONGSLIT", "LONG_SLIT")
    query(
      pi,
      s"""mutation {
        updateObservations(input: {
          WHERE: { id: { EQ: "$oid" } }
          SET: {
            observingMode: {
              flamingos2LongSlit: {
                fpu: $fpuTag
              }
            }
          }
        }) {
          observations {
            id
          }
        }
      }"""
    ).void

  private def setScienceRequirements(oid: Observation.Id, snWAt: Wavelength = DefaultSnAt, snValue: Double = 75.0): IO[Unit] =
    query(
      pi,
      s"""mutation {
        updateObservations(input: {
          SET: {
            scienceRequirements: {
              exposureTimeMode: {
                signalToNoise: {
                  value: $snValue,
                  at: { nanometers: ${snWAt.toNanometers} }
                }
              },
              spectroscopy: {
                wavelength: { nanometers: 1390.000 },
                resolution: 10,
                wavelengthCoverage: { nanometers: 0.010 },
                focalPlane: SINGLE_SLIT,
                focalPlaneAngle: { arcseconds: 5 }
              }
            },
            observingMode: {
              flamingos2LongSlit: {
                exposureTimeMode: {
                  signalToNoise: {
                    value: $snValue,
                    at: { nanometers: ${snWAt.toNanometers} }
                  }
                }
              }
            }
          }
          WHERE: { id: { EQ: "$oid" } }
        }) {
          observations { id }
        }
      }"""
    ).void

  private def setScienceRequirementsTimeAndCount(
    oid: Observation.Id,
    atNm: BigDecimal = BigDecimal(1390),
    timeMinutes: Int = 10,
    count: Int = 6
  ): IO[Unit] =
    query(
      pi,
      s"""mutation {
        updateObservations(input: {
          SET: {
            scienceRequirements: {
              exposureTimeMode: {
                timeAndCount: {
                  time: { minutes: $timeMinutes },
                  count: $count,
                  at: { nanometers: $atNm }
                }
              },
              spectroscopy: {
                wavelength: { nanometers: 1390.000 },
                resolution: 10,
                wavelengthCoverage: { nanometers: 0.010 },
                focalPlane: SINGLE_SLIT,
                focalPlaneAngle: { arcseconds: 5 }
              }
            },
            observingMode: {
              flamingos2LongSlit: {
                exposureTimeMode: {
                  timeAndCount: {
                    time: { minutes: $timeMinutes },
                    count: $count,
                    at: { nanometers: $atNm }
                  }
                }
              }
            }
          }
          WHERE: { id: { EQ: "$oid" } }
        }) {
          observations { id }
        }
      }"""
    ).void

  private def queryObservationFpu(oid: Observation.Id): IO[Option[Flamingos2Fpu]] =
    query(
      serviceUser,
      s"""query {
            observation(observationId: "$oid") {
              id
              observingMode {
                flamingos2LongSlit {
                  fpu
                }
              }
            }
          }"""
    ).map: c =>
      c.hcursor
        .downField("observation")
        .downField("observingMode")
        .downField("flamingos2LongSlit")
        .downField("fpu")
        .as[Flamingos2Fpu]
        .toOption

  private def queryAllGroups(pid: Program.Id): IO[List[Group.Id]] =
    case class GroupWrapper(id: Group.Id) derives Decoder
    case class GroupElementWrapper(group: Option[GroupWrapper]) derives Decoder
    query(
      serviceUser,
      s"""query {
            program(programId: "$pid") {
              allGroupElements {
                group {
                  id
                }
              }
            }
          }"""
    ).flatMap { c =>
      c.hcursor
        .downField("program")
        .downField("allGroupElements")
        .as[List[GroupElementWrapper]]
        .map(_.flatMap(_.group.map(_.id)))
        .leftMap(f => new RuntimeException(f.message))
        .liftTo[IO]
    }

  private def updateObservationMode(oid: Observation.Id, mode: String): IO[Unit] =
    query(
      pi,
      s"""mutation {
        updateObservations(input: {
          WHERE: { id: { EQ: "$oid" } }
          SET: {
            observingMode: {
              $mode: {
                grating: R831_G5302
                filter: R_PRIME
                fpu: LONG_SLIT_0_50
                centralWavelength: {
                  nanometers: 500
                }
                explicitYBin: TWO
                acquisition: {
                  exposureTimeMode: {
                    signalToNoise: {
                      value: 100
                      at: { nanometers: 500 }
                    }
                  }
                }
                exposureTimeMode: {
                  signalToNoise: {
                    value: 100
                    at: { nanometers: 500 }
                  }
                }
              }
            }
          }
        }) {
          observations {
            id
          }
        }
      }"""
    ).void

  private def setObservationInactive(oid: Observation.Id): IO[Unit] =
    query(
      pi,
      s"""mutation {
        updateObservations(input: {
          WHERE: { id: { EQ: "$oid" } }
          SET: {
            existence: DELETED
          }
        }) {
          observations {
            id
          }
        }
      }"""
    ).void

  test("F2 observation is automatically placed in a group with telluric role"):
    for {
      pid  <- createProgramAs(pi)
      tid  <- createTargetWithProfileAs(pi, pid)
      oid  <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _    <- runObscalcUpdate(pid, oid)
      _    <- recalculateCalibrations(pid, when, oid)
      obs  <- queryObservation(oid)
      grp  <- obs.groupId.traverse(queryGroup)
    } yield {
      assert(obs.groupId.isDefined)
      assert(grp.exists(_.system))
      assert(grp.exists(_.calibrationRoles.contains(CalibrationRole.Telluric)))
    }

  private def editSequence(oid: Observation.Id): IO[Unit] =
    query(
      user  = serviceUser,
      query = s"""
        mutation {
          replaceFlamingos2Sequence(input: {
            observationId: "$oid"
            sequenceType: SCIENCE
            sequence: [
              {
                description: "Manually Edited Atom"
                steps: [
                  {
                    instrumentConfig: {
                      exposure: {
                        seconds: 20
                      }
                      filter: J_LOW
                      readMode: BRIGHT
                      lyotWheel: F16
                      decker: LONG_SLIT
                      readoutMode: SCIENCE
                      reads: READS_1
                    }
                    stepConfig: {
                      science: true
                    }
                    observeClass: SCIENCE
                  }
                ]
              }
            ]
          }) {
            sequence {
              id
            }
          }
        }
      """
    ).void

  def nextAtomDescription(oid: Observation.Id): IO[Option[String]] =
    query(
      user  = pi,
      query = s"""
        query {
          executionConfig(observationId: "$oid") {
            flamingos2 {
              science {
                nextAtom {
                  description
                }
              }
            }
          }
        }
      """
    ).map: json =>
      json
        .hcursor
        .downFields("executionConfig", "flamingos2", "science", "nextAtom", "description")
        .require[Option[String]]

  test("F2 telluric sequence may be edited and the changes are stored"):
    for
      pid  <- createProgramWithNonPartnerPi(pi)
      tid  <- createTargetWithProfileAs(pi, pid)
      oid  <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _    <- runObscalcUpdate(pid, oid)

      _    <- recalculateCalibrations(pid, when, oid)
      toid <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      _    <- runObscalcUpdate(pid, toid)

      _    <- editSequence(toid)
      _    <- sleep >> resolveTelluricTargets
      d    <- nextAtomDescription(toid)
    yield assertEquals(d, "Manually Edited Atom".some)

  test("Deleting the science observation of an edited F2 telluric sequence observation doesn't prevent its deletion"):
    for
      pid  <- createProgramWithNonPartnerPi(pi)
      tid  <- createTargetWithProfileAs(pi, pid)
      oid  <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _    <- runObscalcUpdate(pid, oid)

      _    <- recalculateCalibrations(pid, when, oid)
      toid <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      _    <- runObscalcUpdate(pid, toid)

      _    <- editSequence(toid)
      _    <- sleep >> resolveTelluricTargets
      d    <- nextAtomDescription(toid)

      _    <- deleteObservation(pi, oid)
      _    <- recalculateCalibrations(pid, when, oid)
      xist <- queryObservationExists(toid)
    yield
      assertEquals(d, "Manually Edited Atom".some)
      assert(!xist)

  test("Once partially executed, you cannot delete a telluric with manually edited steps"):
    for
      pid  <- createProgramWithNonPartnerPi(pi)
      tid  <- createTargetWithProfileAs(pi, pid)
      oid  <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _    <- runObscalcUpdate(pid, oid)

      _    <- recalculateCalibrations(pid, when, oid)
      toid <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      _    <- runObscalcUpdate(pid, toid)

      _    <- editSequence(toid)
      _    <- sleep >> resolveTelluricTargets
      d    <- nextAtomDescription(toid)

      sid  <- firstScienceStepId(serviceUser, toid)
      vid  <- recordVisitAs(serviceUser, toid)
      _    <- addEndStepEvent(sid, vid)

      _    <- deleteObservation(pi, oid)
      _    <- recalculateCalibrations(pid, when, oid)
      xist <- queryObservationExists(toid)
    yield
      assertEquals(d, "Manually Edited Atom".some)
      assert(xist)

  test("each F2 observations gets its own group"):
    for {
      pid   <- createProgramAs(pi)
      tid1  <- createTargetWithProfileAs(pi, pid)
      tid2  <- createTargetWithProfileAs(pi, pid)
      oid1  <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid1))
      _     <- runObscalcUpdate(pid, oid1)
      oid2  <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid2))
      _     <- runObscalcUpdate(pid, oid2)
      _     <- recalculateCalibrations(pid, when, oid1)
      _     <- recalculateCalibrations(pid, when, oid2)
      obs1  <- queryObservation(oid1)
      obs2  <- queryObservation(oid2)
    } yield {
      assert(obs1.groupId.isDefined)
      assert(obs2.groupId.isDefined)
      assert(obs1.groupId =!= obs2.groupId)
    }

  test("Changing F2 to GMOS removes the group"):
    for {
      pid         <- createProgramAs(pi)
      tid         <- createTargetWithProfileAs(pi, pid)
      oid         <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _           <- runObscalcUpdate(pid, oid)
      _           <- recalculateCalibrations(pid, when, oid)
      obsBefore   <- queryObservation(oid)
      groupId     =  obsBefore.groupId.get
      // Change observation to GMOS
      _           <- updateObservationMode(oid, "gmosNorthLongSlit")
      _           <- recalculateCalibrations(pid, when, oid)
      obsAfter    <- queryObservation(oid)
      // Group should be deleted
      groupExists <- queryGroupExists(groupId)
    } yield {
      assert(obsBefore.groupId.isDefined)
      assert(obsAfter.groupId.isEmpty)
      assert(!groupExists)
    }

  test("Deleting F2 removes group"):
    for {
      pid         <- createProgramAs(pi)
      tid         <- createTargetWithProfileAs(pi, pid)
      oid         <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _           <- runObscalcUpdate(pid, oid)
      _           <- recalculateCalibrations(pid, when, oid)
      obsBefore   <- queryObservation(oid)
      groupId     =  obsBefore.groupId.get
      // Set observation to inactive (deleted)
      _           <- setObservationInactive(oid)
      _           <- recalculateCalibrations(pid, when, oid)
      // Group should be deleted
      groupExists <- queryGroupExists(groupId)
    } yield {
      assert(obsBefore.groupId.isDefined)
      assert(!groupExists)
    }

  test("obs calibration group is consecutive"):
    for {
      pid       <- createProgramAs(pi)
      tid       <- createTargetWithProfileAs(pi, pid)
      oid       <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _         <- runObscalcUpdate(pid, oid)
      _         <- recalculateCalibrations(pid, when, oid)
      obs       <- queryObservation(oid)
      groupId   =  obs.groupId.get
      groupInfo <- queryGroup(groupId)
    } yield {
      assertEquals(groupInfo.ordered, false)
      assertEquals(groupInfo.minimumRequired, None) // all observations
      assertEquals(groupInfo.timing, GroupTimingType.Consecutive.some)
    }

  test("Multiple recalculations are idempotent, no duplicate groups"):
    for {
      pid         <- createProgramAs(pi)
      tid         <- createTargetWithProfileAs(pi, pid)
      oid         <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _           <- runObscalcUpdate(pid, oid)
      _           <- recalculateCalibrations(pid, when, oid)
      obsAfter1   <- queryObservation(oid)
      groupId1    =  obsAfter1.groupId.get
      allGroups1  <- queryAllGroups(pid)
      _           <- recalculateCalibrations(pid, when, oid)
      obsAfter2   <- queryObservation(oid)
      groupId2    =  obsAfter2.groupId.get
      allGroups2  <- queryAllGroups(pid)
      _           <- recalculateCalibrations(pid, when, oid)
      obsAfter3   <- queryObservation(oid)
      groupId3    =  obsAfter3.groupId.get
      allGroups3  <- queryAllGroups(pid)
    } yield {
      assertEquals(groupId1, groupId2)
      assertEquals(groupId2, groupId3)
      assertEquals(allGroups3.length, 1)
      assertEquals(allGroups1.toSet, allGroups2.toSet)
      assertEquals(allGroups2.toSet, allGroups3.toSet)
    }

  test("a science observation cannot leave its obs calibration group while it holds tellurics"):
    for
      pid   <- createProgramAs(pi)
      tid   <- createTargetWithProfileAs(pi, pid)
      oid   <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _     <- runObscalcUpdate(pid, oid)
      _     <- recalculateCalibrations(pid, when, oid)
      gid   <- queryObservation(oid).map(_.groupId.get)
      _     <- expectOdbError(
                 user  = serviceUser,
                 query = s"""
                   mutation {
                     updateObservations(input: {
                       SET: { groupId: null }
                       WHERE: { id: { EQ: ${oid.asJson} } }
                     }) {
                       observations { id }
                     }
                   }
                 """,
                 expected = {
                   case OdbError.UpdateFailed(Some(msg)) if msg.contains("cannot leave its calibration group") => ()
                 }
               )
      after <- queryObservation(oid)
    yield assertEquals(after.groupId, gid.some)

  test("Mixed add/delete in single recalculation"):
    for {
      pid         <- createProgramAs(pi)
      tid1        <- createTargetWithProfileAs(pi, pid)
      tid2        <- createTargetWithProfileAs(pi, pid)
      tid3        <- createTargetWithProfileAs(pi, pid)
      oid1        <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid1))
      _           <- runObscalcUpdate(pid, oid1)
      oid2        <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid2))
      _           <- runObscalcUpdate(pid, oid2)
      _           <- recalculateCalibrations(pid, when, oid1)
      _           <- recalculateCalibrations(pid, when, oid2)
      obs1Before  <- queryObservation(oid1)
      obs2Before  <- queryObservation(oid2)
      group1Id    =  obs1Before.groupId.get
      // Delete obs1, keep obs2, add obs3
      _           <- setObservationInactive(oid1)
      oid3        <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid3))
      _           <- runObscalcUpdate(pid, oid3)
      _           <- recalculateCalibrations(pid, when, oid1)
      _           <- recalculateCalibrations(pid, when, oid2)
      _           <- recalculateCalibrations(pid, when, oid3)
      group1Exists <- queryGroupExists(group1Id)
      obs2After   <- queryObservation(oid2)
      obs3After   <- queryObservation(oid3)
    } yield {
      assert(!group1Exists)
      assert(obs2After.groupId.isDefined)
      assert(obs3After.groupId.isDefined)
    }

  test("New F2 observation creates group even with inactive F2 observation present"):
    for {
      pid         <- createProgramAs(pi)
      tid1        <- createTargetWithProfileAs(pi, pid)
      tid2        <- createTargetWithProfileAs(pi, pid)
      oid1        <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid1))
      _           <- runObscalcUpdate(pid, oid1)
      _           <- recalculateCalibrations(pid, when, oid1)
      obs1Before  <- queryObservation(oid1)
      group1Id    =  obs1Before.groupId.get
      // Set observation1 inactive
      _           <- setObservationInactive(oid1)
      // Create new F2 observation
      oid2        <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid2))
      _           <- runObscalcUpdate(pid, oid2)
      _           <- recalculateCalibrations(pid, when, oid1)
      _           <- recalculateCalibrations(pid, when, oid2)
      group1Exists <- queryGroupExists(group1Id)
      obs2After   <- queryObservation(oid2)
    } yield {
      assert(!group1Exists)
      assert(obs1Before.groupId =!= obs2After.groupId)
      assert(obs2After.groupId != Some(group1Id))
    }

  test("Recalculation handles GMOS observation correctly"):
    for {
      pid         <- createProgramAs(pi)
      tid         <- createTargetWithProfileAs(pi, pid)
      oid         <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
      _           <- recalculateCalibrations(pid, when, oid)
      obs         <- queryObservation(oid)
    } yield {
      assertEquals(obs.groupId, None)
    }

  test("Observation takes obs calibration group's position when group is deleted"):
    for {
      pid  <- createProgramAs(pi)
      tid  <- createTargetWithProfileAs(pi, pid)
      oid  <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _    <- runObscalcUpdate(pid, oid)
      _    <- recalculateCalibrations(pid, when, oid)
      obs  <- queryObservation(oid)
      obsCalibrationGroupId = obs.groupId.get
      obsCalibrationGroup <- queryGroup(obsCalibrationGroupId)
      // Change to GMOS
      _    <- updateObservationMode(oid, "gmosNorthLongSlit")
      _    <- recalculateCalibrations(pid, when, oid)
      obsAfter <- queryObservation(oid)
    } yield {
      assertEquals(obsAfter.groupId, obsCalibrationGroup.parentId)
      assertEquals(obsAfter.groupIndex, Some(obsCalibrationGroup.parentIndex))
    }

  test("Observation preserves parent group position when nested obs calibration group is deleted"):
    for {
      pid              <- createProgramAs(pi)
      parentGroupId    <- createGroupAs(pi, pid, name = "parent".some)
      tid              <- createTargetWithProfileAs(pi, pid)
      // Create F2 observation directly in the parent group
      oid              <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                <- moveObservationAs(pi, oid, parentGroupId.some)  // Move to parent group
      _                <- runObscalcUpdate(pid, oid)
      _                <- recalculateCalibrations(pid, when, oid)
      obs              <- queryObservation(oid)
      obsCalibrationGroupId  =  obs.groupId.get
      obsCalibrationGroup    <- queryGroup(obsCalibrationGroupId)
      _                <- updateObservationMode(oid, "gmosNorthLongSlit")
      _                <- recalculateCalibrations(pid, when, oid)
      obsAfter         <- queryObservation(oid)
      groupAfter       <- queryGroupExists(obsCalibrationGroupId)
    } yield {
      assertEquals(obsCalibrationGroup.parentId, Some(parentGroupId))
      assert(obsCalibrationGroup.system)
      assert(obsCalibrationGroup.calibrationRoles.contains(CalibrationRole.Telluric))
      // Verify observation moved back to parent group at obs calibration group's position
      assertEquals(obsAfter.groupId, Some(parentGroupId))
      assertEquals(obsAfter.groupIndex, Some(obsCalibrationGroup.parentIndex))
      assert(!groupAfter)
    }

  test("Obs calibration group uses obs position in the group"):
    for {
      pid              <- createProgramAs(pi)
      parentGroupId    <- createGroupAs(pi, pid, name = "parent".some)
      tid1             <- createTargetWithProfileAs(pi, pid)
      tid2             <- createTargetWithProfileAs(pi, pid)
      f2Oid            <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid1))
      _                <- moveObservationAs(pi, f2Oid, parentGroupId.some)
      // Add gmos after f2
      gmosOid          <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid2))
      _                <- moveObservationAs(pi, gmosOid, parentGroupId.some)
      f2Before         <- queryObservation(f2Oid)
      gmosBefore       <- queryObservation(gmosOid)
      originalGroupId  =  f2Before.groupId
      originalIndex    =  f2Before.groupIndex
      _                <- runObscalcUpdate(pid, f2Oid)
      _                <- recalculateCalibrations(pid, when, f2Oid)
      // check it is idempotent
      _                <- recalculateCalibrations(pid, when, f2Oid)
      f2After          <- queryObservation(f2Oid)
      gmosAfter        <- queryObservation(gmosOid)
      obsCalibrationGroupId  =  f2After.groupId.get
      obsCalibrationGroup    <- queryGroup(obsCalibrationGroupId)
    } yield {
      // F2 was originally at index 0, GMOS at index 1
      assertEquals(f2Before.groupIndex, 0.some)
      assertEquals(gmosBefore.groupIndex, 1.some)
      // Verify obs calibration group took the F2 observation's original position
      assertEquals(obsCalibrationGroup.parentId, originalGroupId)
      assertEquals(obsCalibrationGroup.parentIndex.some, originalIndex)
      // GMOS observation stays at index 1
      assertEquals(gmosAfter.groupId, parentGroupId.some)
      assertEquals(gmosAfter.groupIndex, 1.some)
    }

  test("F2 observation gets a telluric calibration observation"):
    for {
      pid                <- createProgramAs(pi)
      tid                <- createTargetWithProfileAs(pi, pid)
      oid                <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                  <- runObscalcUpdate(pid, oid)
      (added, removed)   <- recalculateCalibrations(pid, when, oid)
      obs                <- queryObservation(oid)
      groupId            =  obs.groupId.get
      obsInGroup         <- queryObservationsInGroup(groupId)
      telluricObs        =  obsInGroup.filter(_.calibrationRole.contains(CalibrationRole.Telluric))
    } yield {
      assertEquals(telluricObs.size, 1)
      assertEquals(obsInGroup.size, 2)
      assertEquals(added.size, 1)
      assertEquals(added.headOption, telluricObs.headOption.map(_.id))
      assertEquals(removed.size, 0)
    }

  test("telluric observation can get a real target"):
    for {
      pid         <- createProgramAs(pi)
      tid         <- createTargetWithProfileAs(pi, pid)
      oid         <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _           <- setScienceRequirements(oid)
      _           <- runObscalcUpdate(pid, oid)
      _           <- recalculateCalibrations(pid, when, oid)
      _           <- sleep >> resolveTelluricTargets
      obs         <- queryObservation(oid)
      groupId     =  obs.groupId.get
      obsInGroup  <- queryObservationsInGroup(groupId)
      telluricOid =  obsInGroup.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
      telluricObs <- queryObservationWithTarget(telluricOid)
    } yield {
      assertEquals(telluricObs.targetName, Some("HIP 12345"))
      assertEquals(telluricObs.targetRa, Some("08:13:49.440000"))
      assertEquals(telluricObs.targetDec, Some("+45:40:40.800000"))
    }

  test("telluric observation targets are not shared"):
    for {
      pid                <- createProgramAs(pi)
      tid1               <- createTargetWithProfileAs(pi, pid)
      tid2               <- createTargetWithProfileAs(pi, pid)
      oid1               <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid1))
      _                  <- runObscalcUpdate(pid, oid1)
      oid2               <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid2))
      _                  <- runObscalcUpdate(pid, oid2)
      (added1, removed1) <- recalculateCalibrations(pid, when, oid1)
      (added2, removed2) <- recalculateCalibrations(pid, when, oid2)
      added              =  added1 ++ added2
      removed            =  removed1 ++ removed2
      _                  <- sleep >> resolveTelluricTargets
      obs1               <- queryObservation(oid1)
      obs2               <- queryObservation(oid2)
      obsInGroup1        <- queryObservationsInGroup(obs1.groupId.get)
      obsInGroup2        <- queryObservationsInGroup(obs2.groupId.get)
      telluric1Oid       =  obsInGroup1.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
      telluric2Oid       =  obsInGroup2.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
      telluric1          <- queryObservationWithTarget(telluric1Oid)
      telluric2          <- queryObservationWithTarget(telluric2Oid)
    } yield {
      assertNotEquals(telluric1Oid, telluric2Oid)
      assertNotEquals(telluric1.targetId, telluric2.targetId)
      assertEquals(added.size, 2)
      assert(added.contains(telluric1Oid))
      assert(added.contains(telluric2Oid))
      assertEquals(removed.size, 0)
    }

  test("calling recalculateCalibrations multiple times is idempotent"):
    for {
      pid                  <- createProgramAs(pi)
      tid                  <- createTargetWithProfileAs(pi, pid)
      oid                  <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                    <- runObscalcUpdate(pid, oid)
      (added1, removed1)   <- recalculateCalibrations(pid, when, oid)
      obs                  <- queryObservation(oid)
      groupId              =  obs.groupId.get
      obsInGroup1          <- queryObservationsInGroup(groupId)
      telluric1Oid         =  obsInGroup1.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
      (added2, removed2)   <- recalculateCalibrations(pid, when, oid)
      obsInGroup2          <- queryObservationsInGroup(groupId)
      telluric2Oid         =  obsInGroup2.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
    } yield {
      assertEquals(obsInGroup2.size, 2)
      assertEquals(telluric1Oid, telluric2Oid)
      assertEquals(added1.size, 1)
      assertEquals(removed1.size, 0)
      assertEquals(added2.size, 0)
      assertEquals(removed2.size, 0)
    }

  test("recalculation syncs telluric observation configuration"):
    for {
      pid          <- createProgramAs(pi)
      tid          <- createTargetWithProfileAs(pi, pid)
      oid          <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _            <- runObscalcUpdate(pid, oid)
      _            <- recalculateCalibrations(pid, when, oid)
      obs1         <- queryObservation(oid)
      groupId      =  obs1.groupId.get
      obsInGroup1  <- queryObservationsInGroup(groupId)
      telluric1Oid =  obsInGroup1.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
      scienceConds <- queryObservationConstraints(oid)
      conds1       <- queryObservationConstraints(telluric1Oid)
      _            <- recalculateCalibrations(pid, when, oid)
      obsInGroup2  <- queryObservationsInGroup(groupId)
      telluric2Oid =  obsInGroup2.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
      conds2       <- queryObservationConstraints(telluric2Oid)
    } yield {
      assertEquals(obsInGroup2.size, 2)
      assertEquals(telluric1Oid, telluric2Oid)
      // Verify conditions
      assertEquals(conds1, scienceConds)
      assertEquals(conds2, scienceConds)
    }

  test("changing F2 to GMOS deletes telluric observation"):
    for {
      pid                  <- createProgramAs(pi)
      tid                  <- createTargetWithProfileAs(pi, pid)
      oid                  <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                    <- runObscalcUpdate(pid, oid)
      (added1, removed1)   <- recalculateCalibrations(pid, when, oid)
      obs1                 <- queryObservation(oid)
      groupId              =  obs1.groupId.get
      obsInGroup1          <- queryObservationsInGroup(groupId)
      telluricOid          =  obsInGroup1.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
      _                    <- updateObservationMode(oid, "gmosNorthLongSlit")
      (added2, removed2)   <- recalculateCalibrations(pid, when, oid)
      obsExists            <- queryObservationExists(telluricOid)
      groupExists          <- queryGroupExists(groupId)
    } yield {
      assert(!obsExists)
      assert(!groupExists)
      assertEquals(added1.size, 1)
      assertEquals(removed1.size, 0)
      assertEquals(removed2.size, 1)
      assertEquals(removed2.headOption, telluricOid.some)
    }

  test("deleting F2 science observation deletes telluric observation"):
    for {
      pid                  <- createProgramAs(pi)
      tid                  <- createTargetWithProfileAs(pi, pid)
      oid                  <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                    <- runObscalcUpdate(pid, oid)
      (added1, removed1)   <- recalculateCalibrations(pid, when, oid)
      _                    <- sleep >> resolveTelluricTargets
      obs1                 <- queryObservation(oid)
      groupId              =  obs1.groupId.get
      obsInGroup1          <- queryObservationsInGroup(groupId)
      telluricOid          =  obsInGroup1.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
      telluricTgt          <- queryObservationWithTarget(telluricOid)
      telluricTid          =  telluricTgt.targetId.get
      _                    <- setObservationInactive(oid)
      (added2, removed2)   <- recalculateCalibrations(pid, when, oid)
      tellExists           <- queryObservationExists(telluricOid)
      groupExists          <- queryGroupExists(groupId)
      targetExists         <- queryTargetExists(telluricTid)
    } yield {
      assert(!tellExists)
      assert(!groupExists)
      assert(!targetExists)
      assertEquals(added1.size, 1)
      assertEquals(removed1.size, 0)
      assertEquals(added2.size, 0)
      assertEquals(removed2.size, 1)
      assertEquals(removed2.headOption, telluricOid.some)
    }

  test("recalculateCalibrations returns correct added and removed observation IDs"):
    for {
      pid                <- createProgramAs(pi)
      tid                <- createTargetWithProfileAs(pi, pid)
      oid                <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                  <- runObscalcUpdate(pid, oid)
      // add 1 telluric
      (added1, removed1) <- recalculateCalibrations(pid, when, oid)
      obs1               <- queryObservation(oid)
      groupId            =  obs1.groupId.get
      obsInGroup1        <- queryObservationsInGroup(groupId)
      telluricOid        =  obsInGroup1.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
      // re-sync the same observation (idempotent)
      (added2, removed2) <- recalculateCalibrations(pid, when, oid)
      // removed F2 observation should remove the telluric
      _                  <- setObservationInactive(oid)
      (added3, removed3) <- recalculateCalibrations(pid, when, oid)
    } yield {
      // First recalculation added the telluric observation
      assertEquals(added1.size, 1)
      assertEquals(added1.headOption, telluricOid.some)
      assertEquals(removed1.size, 0)
      // Second recalculation is truly idempotent (re-syncs existing, returns nothing new)
      assertEquals(added2.size, 0)
      assertEquals(removed2.size, 0)
      // Third recalculation removed the telluric observation after deleting science obs
      assertEquals(added3.size, 0)
      assertEquals(removed3.size, 1)
      assertEquals(removed3.headOption, telluricOid.some)
    }

  test("changing F2 FPU syncs to telluric observation"):
    for {
      pid          <- createProgramAs(pi)
      tid          <- createTargetWithProfileAs(pi, pid)
      oid          <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _            <- runObscalcUpdate(pid, oid)
      _            <- recalculateCalibrations(pid, when, oid)
      obs1         <- queryObservation(oid)
      groupId      =  obs1.groupId.get
      obsInGroup1  <- queryObservationsInGroup(groupId)
      telluricOid  =  obsInGroup1.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
      scienceFpu1  <- queryObservationFpu(oid)
      telluricFpu1 <- queryObservationFpu(telluricOid)
      _            <- updateFlamingos2Fpu(oid, Flamingos2Fpu.LongSlit2)
      _            <- runObscalcUpdate(pid, oid)
      _            <- sleep >> recalculateCalibrations(pid, when, oid)
      scienceFpu2  <- queryObservationFpu(oid)
      telluricFpu2 <- queryObservationFpu(telluricOid)
    } yield {
      assertEquals(scienceFpu1, Flamingos2Fpu.LongSlit1.some)
      assertEquals(telluricFpu1, Flamingos2Fpu.LongSlit1.some)
      assertEquals(scienceFpu2, Flamingos2Fpu.LongSlit2.some)
      assertEquals(telluricFpu2, Flamingos2Fpu.LongSlit2.some)
    }

  test("telluric observation takes the science band of its science observation"):
    // With a single allocated band, setAllocations back-fills it onto every
    // observation with no band, which would hide the case under test.  More
    // than one band skips that back-fill, so the bands here are only the ones
    // set explicitly below.
    val allocations = List(
      AllocationInput(TimeAccountingCategory.US, ScienceBand.Band1, 1.hourTimeSpan),
      AllocationInput(TimeAccountingCategory.US, ScienceBand.Band2, 4.hourTimeSpan)
    )
    for {
      pid         <- createProgramAs(pi)
      _           <- setAllocationsAs(staff, pid, allocations)
      tid         <- createTargetWithProfileAs(pi, pid)
      oid         <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _           <- setScienceBandAs(pi, oid, ScienceBand.Band2.some)
      _           <- runObscalcUpdate(pid, oid)
      _           <- recalculateCalibrations(pid, when, oid)
      obs         <- queryObservation(oid)
      obsInGroup  <- queryObservationsInGroup(obs.groupId.get)
      telluricOid =  obsInGroup.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
      band1       <- queryScienceBand(telluricOid)
      _           <- setScienceBandAs(pi, oid, ScienceBand.Band1.some)
      _           <- runObscalcUpdate(pid, oid)
      _           <- sleep >> recalculateCalibrations(pid, when, oid)
      band2       <- queryScienceBand(telluricOid)
    } yield {
      assertEquals(band1, ScienceBand.Band2.some)
      assertEquals(band2, ScienceBand.Band1.some)
    }

  test("Don't generate for inactive"):
    for {
      pid  <- createProgramAs(pi)
      tid1 <- createTargetWithProfileAs(pi, pid)
      tid2 <- createTargetWithProfileAs(pi, pid)
      oid1 <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid1))
      oid2 <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid2))
      // Explicitly set both observations to Inactive workflow state
      _    <- setObservationWorkflowState(pi, oid1, ObservationWorkflowState.Inactive)
      _    <- setObservationWorkflowState(pi, oid2, ObservationWorkflowState.Inactive)
      _    <- recalculateCalibrations(pid, when, oid1)
      _    <- recalculateCalibrations(pid, when, oid2)
      obs1 <- queryObservation(oid1)
      obs2 <- queryObservation(oid2)
    } yield {
      // No obs calibration groups created
      assertEquals(obs1.groupId, None)
      assertEquals(obs2.groupId, None)
    }

  test("no obs calibration group is created while the science has no duration"):
    for {
      pid   <- createProgramAs(pi)
      tid   <- createTargetWithProfileAs(pi, pid)
      oid   <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      // Defined, but obscalc has not produced a digest yet: 0 tellurics required.
      _     <- setCalculatedWorkflowState(oid, ObservationWorkflowState.Defined)
      (a, r) <- recalculateCalibrations(pid, when, oid)
      obs   <- queryObservation(oid)
    } yield {
      assertEquals(obs.groupId, None)
      assertEquals(a, Nil)
      assertEquals(r, Nil)
    }

  test("Generate for mixed observation ready and inactive"):
    for {
      pid         <- createProgramAs(pi)
      tid1        <- createTargetWithProfileAs(pi, pid)
      tid2        <- createTargetWithProfileAs(pi, pid)
      oid1        <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid1))
      _           <- runObscalcUpdate(pid, oid1)
      oid2        <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid2))
      _           <- setObservationWorkflowState(pi, oid2, ObservationWorkflowState.Inactive)
      _           <- recalculateCalibrations(pid, when, oid1)
      _           <- recalculateCalibrations(pid, when, oid2)
      obs1        <- queryObservation(oid1)
      obs2        <- queryObservation(oid2)
      obsInGroup1 <- obs1.groupId.traverse(queryObservationsInGroup)
    } yield {
      // oid1 should have obs calibration group
      assert(obs1.groupId.isDefined)
      assertEquals(obsInGroup1.map(_.size), Some(2))
      // oid2 should not have obs calibration group
      assertEquals(obs2.groupId, None)
    }

  test("Remove telluric when observation becomes inactive or deleted"):
    List(
      (oid: Observation.Id) => setObservationWorkflowState(pi, oid, ObservationWorkflowState.Inactive),
      (oid: Observation.Id) => setObservationInactive(oid)
    ).traverse_ : set =>
      for {
        pid          <- createProgramAs(pi)
        tid          <- createTargetWithProfileAs(pi, pid)
        oid          <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
        _            <- runObscalcUpdate(pid, oid)
        _            <- recalculateCalibrations(pid, when, oid)
        _            <- sleep >> resolveTelluricTargets
        obsBefore    <- queryObservation(oid)
        groupId      =  obsBefore.groupId.get
        obsInGroup1  <- queryObservationsInGroup(groupId)
        telluricOid  =  obsInGroup1.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
        telluricTgt  <- queryObservationWithTarget(telluricOid)
        telluricTid  =  telluricTgt.targetId.get
        _            <- set(oid)
        _            <- recalculateCalibrations(pid, when, oid)
        groupExists  <- queryGroupExists(groupId)
        tellExists   <- queryObservationExists(telluricOid)
        targetExists <- queryTargetExists(telluricTid)
      } yield {
        assertEquals(obsInGroup1.size, 2)
        assert(!groupExists)
        assert(!tellExists)
        assert(!targetExists)
      }

  test("Generate for defined and ready observations"):
    List(ObservationWorkflowState.Defined, ObservationWorkflowState.Ready).traverse_ : state =>
      for {
        pid         <- createProgramAs(pi)
        tid         <- createTargetWithProfileAs(pi, pid)
        oid         <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
        _           <- setCalculatedWorkflowState(oid, state)
        _           <- runObscalcUpdate(pid, oid)
        _           <- recalculateCalibrations(pid, when, oid)
        obs         <- queryObservation(oid)
        obsInGroup  <- obs.groupId.traverse(queryObservationsInGroup)
      } yield {
        // Defined and Ready observations should generate telluric calibrations
        assert(obs.groupId.isDefined)
        assertEquals(obsInGroup.map(_.size), Some(2))
      }

  test("don't delete ongoing and completed calibrations"):
    List(ObservationWorkflowState.Ongoing, ObservationWorkflowState.Completed).traverse_ : state =>
      for {
        pid                  <- createProgramAs(pi)
        tid                  <- createTargetWithProfileAs(pi, pid)
        oid                  <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
        _                    <- runObscalcUpdate(pid, oid)
        (added1, removed1)   <- recalculateCalibrations(pid, when, oid)
        obs1                 <- queryObservation(oid)
        groupId              =  obs1.groupId.get
        obsInGroup1          <- queryObservationsInGroup(groupId)
        telluricOid          =  obsInGroup1.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
        _                    <- setCalculatedWorkflowState(telluricOid, state)
        _                    <- updateFlamingos2Fpu(oid, Flamingos2Fpu.LongSlit2)
        (added2, removed2)   <- recalculateCalibrations(pid, when, oid)
        obsInGroup2          <- queryObservationsInGroup(groupId)
        telluricExists       <- queryObservationExists(telluricOid)
      } yield {
        // Telluric calibration in Ongoing or Completed state should be preserved
        assertEquals(obsInGroup2.size, 2)
        assert(telluricExists)
        assert(obsInGroup2.exists(_.id === telluricOid))
        assertEquals(added1.size, 1)
        assertEquals(removed1.size, 0)
        assertEquals(added2.size, 0)
        assertEquals(removed2.size, 0)
      }

  test("don't delete ongoing tellurics when recreating multiple tellurics"):
    List(ObservationWorkflowState.Ongoing, ObservationWorkflowState.Completed).traverse_ : state =>
      for {
        pid                  <- createProgramAs(pi)
        tid                  <- createTargetWithProfileAs(pi, pid)
        oid                  <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
        _                    <- setExposureTime(oid, 120)
        _                    <- runObscalcUpdate(pid, oid)
        (added1, removed1)   <- recalculateCalibrations(pid, when, oid)
        obs1                 <- queryObservation(oid)
        groupId              =  obs1.groupId.get
        obsInGroup1          <- queryObservationsInGroup(groupId)
        telluricOids         =  obsInGroup1.filter(_.calibrationRole.contains(CalibrationRole.Telluric)).map(_.id)
        firstTelluricOid     =  telluricOids.head
        _                    <- setCalculatedWorkflowState(firstTelluricOid, state)
        _                    <- updateFlamingos2Fpu(oid, Flamingos2Fpu.LongSlit2)
        _                    <- runObscalcUpdate(pid, oid)
        (added2, removed2)   <- recalculateCalibrations(pid, when, oid)
        obsInGroup2          <- queryObservationsInGroup(groupId)
        telluricExists       <- queryObservationExists(firstTelluricOid)
      } yield {
        // First telluric in Ongoing/Completed state should be preserved
        assertEquals(telluricOids.size, 2)
        assert(telluricExists)
        assert(obsInGroup2.exists(_.id === firstTelluricOid))
        // Count unchanged (2), config synced on deletable telluric
        assertEquals(obsInGroup2.filter(_.calibrationRole.contains(CalibrationRole.Telluric)).size, 2)
        assertEquals(obsInGroup2.size, 3) // 2 tellurics + 1 science
        assertEquals(added1.size, 2)
        assertEquals(removed1.size, 0)
        assertEquals(added2.size, 0) // No count change, just config sync
        assertEquals(removed2.size, 0)
      }

  test("obs calibration group rejects second science observation"):
    for {
      pid   <- createProgramAs(pi)
      tid   <- createTargetWithProfileAs(pi, pid)
      oid1  <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _     <- runObscalcUpdate(pid, oid1)
      _     <- recalculateCalibrations(pid, when, oid1)
      obs1  <- queryObservation(oid1)
      gid   =  obs1.groupId.get
      oid2  <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _     <- interceptOdbError(moveObservationAs(serviceUser, oid2, Some(gid))):
                 case OdbError.InconsistentGroupError(Some(msg)) =>
                   assert(msg.contains("at most one science observation"))
    } yield ()

  test("obs calibration group rejects creating child groups"):
    for
      pid  <- createProgramAs(pi)
      tid  <- createTargetWithProfileAs(pi, pid)
      oid  <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _    <- runObscalcUpdate(pid, oid)
      _    <- recalculateCalibrations(pid, when, oid)
      obs  <- queryObservation(oid)
      gid  =  obs.groupId.get
      _    <- interceptOdbError(createGroupAs(pi, pid, parentGroupId = Some(gid))):
                case OdbError.InconsistentGroupError(Some(msg)) =>
                  assert(msg.contains("Cannot create group inside per-observation calibration group"))
    yield ()

  test("telluric target gets SED from telluric type when not set"):
    for {
      pid         <- createProgramAs(pi)
      tid         <- createTargetWithProfileAs(pi, pid)
      oid         <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _           <- setScienceRequirements(oid)
      _           <- runObscalcUpdate(pid, oid)
      _           <- recalculateCalibrations(pid, when, oid)
      _           <- sleep >> resolveTelluricTargets
      obs         <- queryObservation(oid)
      groupId     =  obs.groupId.get
      obsInGroup  <- queryObservationsInGroup(groupId)
      telluricOid =  obsInGroup.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
      telluricObs <- queryObservationWithTarget(telluricOid)
      targetSed   <- telluricObs.targetId.flatTraverse(queryTargetSed)
    } yield {
      // Mock star has TelluricType.A0V => SED should A0V
      assertEquals(targetSed, Some("A0_V"))
    }

  test("telluric resolution uses science observation duration"):
    for {
      pid          <- createProgramAs(pi)
      tid          <- createTargetWithProfileAs(pi, pid)
      oid          <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _            <- runObscalcUpdate(pid, oid)
      _            <- recalculateCalibrations(pid, when, oid)
      obs1         <- queryObservation(oid)
      groupId      =  obs1.groupId.get
      obsInGroup1  <- queryObservationsInGroup(groupId)
      telluricOid  =  obsInGroup1.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
      _            <- setScienceRequirements(oid)
      _            <- runObscalcUpdate(pid, oid)
      _            <- recalculateCalibrations(pid, when, oid)
      _            <- sleep >> resolveTelluricTargets
      obs          <- queryObservationWithTarget(telluricOid)
      obscalcDur   <- withServicesForObscalc(serviceUser): services =>
                        services.transactionally:
                          services.obscalcService.selectOne(oid).map:
                            _.flatMap(_.result)
                              .flatMap(_.digest)
                              .map(_.science.timeEstimate.sum)
      storedDur    <- selectMeta(telluricOid).map(_.map(_.scienceDuration))
    } yield {
      assert(obs.targetName.isDefined)
      assertEquals(storedDur, obscalcDur)
    }

  test("a telluric for an unresolved ToO is charged a fixed placeholder time"):
    for
      pid  <- createProgramAs(pi)
      tid  <- createOpportunityTargetAs(pi, pid)
      oid  <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _    <- runObscalcUpdate(pid, oid)
      _    <- recalculateCalibrations(pid, when, oid)
      toid <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      _    <- sleep >> resolveTelluricTargets
      meta <- selectMeta(toid)
      _    <- runObscalcUpdate(pid, toid)
      dig  <- withServicesForObscalc(serviceUser): services =>
                services.transactionally:
                  services.obscalcService.selectOne(toid).map:
                    _.flatMap(_.result).flatMap(_.digest)
    yield
      assertEquals(meta.flatMap(_.resolvedTargetId), None)
      assertEquals(dig.map(_.fullTimeEstimate.sum), ObsExtract.TelluricPlaceholderTime.some)
      assertEquals(dig.map(_.science.steps.time), dig.map(_.science.timeEstimate), "the step digests must sum to the estimate")

  test("coordinate change triggers re-resolution with new hash"):
    val obsTime = Timestamp.fromInstantTruncated(when).get

    for {
      pid          <- createProgramAs(pi)
      tid          <- createTargetWithProfileAs(pi, pid)
      oid          <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _            <- setScienceRequirements(oid)
      _            <- setObservationTimeAndDuration(pi, oid, obsTime.some, none)
      _            <- runObscalcUpdate(pid, oid)
      _            <- recalculateCalibrations(pid, when, oid)
      _            <- sleep >> resolveTelluricTargets
      obs1         <- queryObservation(oid)
      groupId      =  obs1.groupId.get
      obsInGroup   <- queryObservationsInGroup(groupId)
      telluricOid  =  obsInGroup.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
      hash1        <- selectParamsHash(telluricOid)
      meta1        <- selectMeta(telluricOid)
      _            <- updateTargetPropertiesAs(pi, tid, Coordinates.Zero)
      _            <- runObscalcUpdate(pid, oid)
      _            <- sleep >> resolveTelluricTargets
      hash2        <- selectParamsHash(telluricOid)
      meta2        <- selectMeta(telluricOid)
    } yield {
      assert(hash1.isDefined)
      assert(meta1.exists(_.resolvedTargetId.isDefined))
      assertNotEquals(hash1, hash2)
      // The should have different ids but our mock service returns always the same
      assert(meta2.exists(_.resolvedTargetId.isDefined))
    }

  private def queryObservationDuration(oid: Observation.Id): IO[Option[TimeSpan]] =
    withServicesForObscalc(serviceUser): services =>
      services.transactionally:
        services.obscalcService.selectExecutionDigest(oid).map:
          _.flatMap(_.value.toOption)
            .map(_.science.timeEstimate.sum)

  test("create two tellurics for long science"):
    for {
      pid                <- createProgramAs(pi)
      tid                <- createTargetWithProfileAs(pi, pid)
      oid                <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                  <- setExposureTime(oid, 120)
      _                  <- runObscalcUpdate(pid, oid)
      duration           <- queryObservationDuration(oid)
      (added, removed)   <- recalculateCalibrations(pid, when, oid)
      obs                <- queryObservation(oid)
      groupId            =  obs.groupId.get
      obsInGroup         <- queryObservationsInGroup(groupId)
      telluricObs        =  obsInGroup.filter(_.calibrationRole.contains(CalibrationRole.Telluric))
      scienceObs         =  obsInGroup.filter(_.calibrationRole.isEmpty).head
      metas              <- added.traverse(selectMeta)
      slots             =  metas.flatten.map(_.slot)
    } yield {
      assertEquals(telluricObs.size, 2)
      assertEquals(obsInGroup.size, 3)
      assertEquals(added.size, 2)
      assertEquals(removed.size, 0)
      // Verify tellurics positions in the group
      assertEquals(telluricObs.head.groupIndex.get, scienceObs.groupIndex.get - 1)
      assertEquals(telluricObs.last.groupIndex.get, scienceObs.groupIndex.get + 1)
      assert(slots.contains(TelluricSlot.Before))
      assert(slots.contains(TelluricSlot.After))
    }

  test("create one telluric for short duration science observation"):
    for {
      pid                <- createProgramAs(pi)
      tid                <- createTargetWithProfileAs(pi, pid)
      oid                <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                  <- setExposureTime(oid, 60)
      _                  <- runObscalcUpdate(pid, oid)
      (added, removed)   <- recalculateCalibrations(pid, when, oid)
      obs                <- queryObservation(oid)
      groupId            =  obs.groupId.get
      obsInGroup         <- queryObservationsInGroup(groupId)
      telluricObs        =  obsInGroup.filter(_.calibrationRole.contains(CalibrationRole.Telluric))
      scienceObs         =  obsInGroup.filter(_.calibrationRole.isEmpty).head
      meta               <- selectMeta(added.head)
    } yield {
      assertEquals(telluricObs.size, 1)
      assertEquals(obsInGroup.size, 2)
      assertEquals(added.size, 1)
      assertEquals(removed.size, 0)
      // Verify tellurics positions in the group
      assertEquals(telluricObs.head.groupIndex.get, scienceObs.groupIndex.get + 1)
      assertEquals(meta.get.slot, TelluricSlot.After)
    }

  test("update from two to one telluric when duration decreases"):
    for {
      pid                  <- createProgramAs(pi)
      tid                  <- createTargetWithProfileAs(pi, pid)
      oid                  <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                    <- setExposureTime(oid, 120)
      _                    <- runObscalcUpdate(pid, oid)
      (added1, removed1)   <- recalculateCalibrations(pid, when, oid)
      obs1                 <- queryObservation(oid)
      groupId              =  obs1.groupId.get
      obsInGroup1          <- queryObservationsInGroup(groupId)
      telluricObs1         =  obsInGroup1.filter(_.calibrationRole.contains(CalibrationRole.Telluric))
      // Change to short duration
      _                    <- setExposureTime(oid, 60)
      _                    <- runObscalcUpdate(pid, oid)
      (added2, removed2)   <- recalculateCalibrations(pid, when, oid)
      obsInGroup2          <- queryObservationsInGroup(groupId)
      telluricObs2         =  obsInGroup2.filter(_.calibrationRole.contains(CalibrationRole.Telluric))
    } yield {
      // first we have 2 tellurics
      assertEquals(telluricObs1.size, 2)
      assertEquals(added1.size, 2)
      assertEquals(removed1.size, 0)
      // As duration is shorter we only need one
      assertEquals(telluricObs2.size, 1)
      assertEquals(added2.size, 1)
      assertEquals(removed2.size, 2)
    }

  test("obsDuration decides the telluric count, science time is the fallback"):
    def tellurics(gid: Group.Id): IO[Int] =
      queryObservationsInGroup(gid).map(_.count(_.calibrationRole.contains(CalibrationRole.Telluric)))
    for {
      pid  <- createProgramAs(pi)
      tid  <- createTargetWithProfileAs(pi, pid)
      oid  <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _    <- setExposureTime(oid, 120)
      _    <- runObscalcUpdate(pid, oid)
      _    <- setObservationTimeAndDuration(pi, oid, none, 60.minTimeSpan.some)
      _    <- recalculateCalibrations(pid, when, oid)
      gid  <- queryObservation(oid).map(_.groupId.get)
      n1   <- tellurics(gid)
      _    <- setObservationTimeAndDuration(pi, oid, none, 120.minTimeSpan.some)
      _    <- recalculateCalibrations(pid, when, oid)
      n2   <- tellurics(gid)
      _    <- setObservationTimeAndDuration(pi, oid, none, none)
      _    <- recalculateCalibrations(pid, when, oid)
      n3   <- tellurics(gid)
    } yield {
      // A one-hour visit of a two-hour science observation needs one telluric.
      assertEquals(n1, 1)
      assertEquals(n2, 2)
      // Without a duration the two hours of science time decide.
      assertEquals(n3, 2)
    }

  test("a new obsDuration keeping the same tellurics requeues their search with it"):
    for {
      pid                <- createProgramAs(pi)
      tid                <- createTargetWithProfileAs(pi, pid)
      oid                <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                  <- setExposureTime(oid, 120)
      _                  <- runObscalcUpdate(pid, oid)
      _                  <- setObservationTimeAndDuration(pi, oid, none, 100.minTimeSpan.some)
      (added1, _)        <- recalculateCalibrations(pid, when, oid)
      _                  <- sleep >> resolveTelluricTargets
      before             <- added1.traverse(selectMeta)
      _                  <- setObservationTimeAndDuration(pi, oid, none, 150.minTimeSpan.some)
      (added2, removed2) <- recalculateCalibrations(pid, when, oid)
      after              <- added1.traverse(selectMeta)
    } yield {
      assertEquals(added1.size, 2)
      assertEquals(added2, Nil)
      assertEquals(removed2, Nil)
      assertEquals(before.flatten.map(_.state), List(CalculationState.Ready, CalculationState.Ready))
      assertEquals(after.flatten.map(_.scienceDuration), List(150.minTimeSpan, 150.minTimeSpan))
      assertEquals(after.flatten.map(_.state), List(CalculationState.Pending, CalculationState.Pending))
    }

  test("an ongoing science replaces its unobserved tellurics when obsDuration drops"):
    for {
      pid                <- createProgramAs(pi)
      tid                <- createTargetWithProfileAs(pi, pid)
      oid                <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                  <- setExposureTime(oid, 120)
      _                  <- runObscalcUpdate(pid, oid)
      (added1, _)        <- recalculateCalibrations(pid, when, oid)
      vid                <- recordVisitAs(serviceUser, oid)
      _                  <- addSequenceEventAs(serviceUser, vid, SequenceCommand.Start)
      _                  <- setObservationTimeAndDuration(pi, oid, none, 60.minTimeSpan.some)
      (added2, removed2) <- recalculateCalibrations(pid, when, oid)
      gid                <- queryObservation(oid).map(_.groupId.get)
      obsInGroup         <- queryObservationsInGroup(gid)
      tellurics          =  obsInGroup.filter(_.calibrationRole.contains(CalibrationRole.Telluric))
      metas              <- tellurics.traverse(t => selectMeta(t.id))
    } yield {
      assertEquals(added1.size, 2)
      assertEquals(added2.size, 1)
      assertEquals(removed2.toSet, added1.toSet)
      assertEquals(tellurics.map(_.id), added2)
      assertEquals(metas.flatten.map(_.slot), List(TelluricSlot.After))
      assertEquals(metas.flatten.map(_.scienceDuration), List(60.minTimeSpan))
    }

  test("observed tellurics are spent, the next visit gets a fresh pair"):
    for {
      pid                <- createProgramAs(pi)
      tid                <- createTargetWithProfileAs(pi, pid)
      oid                <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                  <- setExposureTime(oid, 120)
      _                  <- runObscalcUpdate(pid, oid)
      (added1, _)        <- recalculateCalibrations(pid, when, oid)
      _                  <- sleep >> resolveTelluricTargets
      _                  <- added1.traverse_(recordVisitAs(serviceUser, _))
      _                  <- added1.traverse_(declareExecutionComplete)
      (added2, removed2) <- recalculateCalibrations(pid, when, oid)
      gid                <- queryObservation(oid).map(_.groupId.get)
      obsInGroup         <- queryObservationsInGroup(gid)
      metas              <- added2.traverse(selectMeta)
      slots             =  metas.flatten.map(_.slot)
    } yield {
      assertEquals(added1.size, 2)
      assertEquals(added2.size, 2)
      assertEquals(removed2.size, 0)
      assertEquals(obsInGroup.count(_.calibrationRole.contains(CalibrationRole.Telluric)), 4)
      assert(slots.contains(TelluricSlot.Before))
      assert(slots.contains(TelluricSlot.After))
    }

  test("a started Before telluric still covers the visit in progress"):
    for {
      pid                <- createProgramAs(pi)
      tid                <- createTargetWithProfileAs(pi, pid)
      oid                <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                  <- setExposureTime(oid, 120)
      _                  <- runObscalcUpdate(pid, oid)
      (added1, _)        <- recalculateCalibrations(pid, when, oid)
      _                  <- sleep >> resolveTelluricTargets
      metas              <- added1.traverse(selectMeta)
      before             =  added1.zip(metas).collectFirst { case (t, Some(m)) if m.slot === TelluricSlot.Before => t }.get
      _                  <- recordVisitAs(serviceUser, before)
      (added2, removed2) <- recalculateCalibrations(pid, when, oid)
      // The science starts: still nothing to replace.
      vid                <- recordVisitAs(serviceUser, oid)
      _                  <- addSequenceEventAs(serviceUser, vid, SequenceCommand.Start)
      _                  <- runObscalcUpdate(pid, oid)
      (added3, removed3) <- recalculateCalibrations(pid, when, oid)
      gid                <- queryObservation(oid).map(_.groupId.get)
      obsInGroup         <- queryObservationsInGroup(gid)
    } yield {
      assertEquals(added1.size, 2)
      assertEquals((added2, removed2), (Nil, Nil))
      assertEquals((added3, removed3), (Nil, Nil))
      assertEquals(obsInGroup.filter(_.calibrationRole.contains(CalibrationRole.Telluric)).map(_.id).toSet, added1.toSet)
    }

  test("a started After telluric is replaced only once it completes"):
    for {
      pid                <- createProgramAs(pi)
      tid                <- createTargetWithProfileAs(pi, pid)
      oid                <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                  <- runObscalcUpdate(pid, oid)
      (added1, _)        <- recalculateCalibrations(pid, when, oid)
      _                  <- sleep >> resolveTelluricTargets
      after              =  added1.head
      _                  <- recordVisitAs(serviceUser, after)
      (added2, removed2) <- recalculateCalibrations(pid, when, oid)
      _                  <- declareExecutionComplete(after)
      (added3, removed3) <- recalculateCalibrations(pid, when, oid)
      metas              <- added3.traverse(selectMeta)
    } yield {
      assertEquals(added1.size, 1)
      assertEquals((added2, removed2), (Nil, Nil))
      assertEquals(added3.size, 1)
      assertEquals(removed3, Nil)
      assertEquals(metas.flatten.map(_.slot), List(TelluricSlot.After))
    }

  test("an After executed to completion ends the visit"):
    for {
      pid                <- createProgramAs(pi)
      tid                <- createTargetWithProfileAs(pi, pid)
      oid                <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                  <- runObscalcUpdate(pid, oid)
      (added1, _)        <- recalculateCalibrations(pid, when, oid)
      _                  <- sleep >> resolveTelluricTargets
      after              =  added1.head
      steps              <- scienceStepIds(serviceUser, after)
      vid                <- recordVisitAs(serviceUser, after)
      _                  <- steps.traverse_(addEndStepEvent(_, vid))
      (added2, removed2) <- recalculateCalibrations(pid, when, oid)
    } yield {
      assertEquals(added1.size, 1)
      assert(steps.nonEmpty)
      assertEquals(added2.size, 1)
      assertEquals(removed2, Nil)
    }

  test("raising the duration while the After is started adds no Before"):
    for {
      pid                <- createProgramAs(pi)
      tid                <- createTargetWithProfileAs(pi, pid)
      oid                <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                  <- runObscalcUpdate(pid, oid)
      (added1, _)        <- recalculateCalibrations(pid, when, oid)
      _                  <- sleep >> resolveTelluricTargets
      _                  <- recordVisitAs(serviceUser, added1.head)
      _                  <- setObservationTimeAndDuration(pi, oid, none, 120.minTimeSpan.some)
      (added2, removed2) <- recalculateCalibrations(pid, when, oid)
      _                  <- declareExecutionComplete(added1.head)
      (added3, _)        <- recalculateCalibrations(pid, when, oid)
      slots             <- added3.traverse(selectMeta).map(_.flatten.map(_.slot))
    } yield {
      assertEquals(added1.size, 1)
      assertEquals((added2, removed2), (Nil, Nil))
      assertEquals(slots.toSet, Set(TelluricSlot.Before, TelluricSlot.After))
    }

  test("a later visit on a completed After does not move the visit boundary"):
    for {
      pid                <- createProgramAs(pi)
      tid                <- createTargetWithProfileAs(pi, pid)
      oid                <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                  <- runObscalcUpdate(pid, oid)
      (added1, _)        <- recalculateCalibrations(pid, when, oid)
      _                  <- sleep >> resolveTelluricTargets
      spentAfter         =  added1.head
      _                  <- recordVisitAs(serviceUser, spentAfter)
      _                  <- declareExecutionComplete(spentAfter)
      _                  <- setObservationTimeAndDuration(pi, oid, none, 120.minTimeSpan.some)
      (added2, _)        <- recalculateCalibrations(pid, when, oid)
      _                  <- sleep >> resolveTelluricTargets
      metas              <- added2.traverse(selectMeta)
      before             =  added2.zip(metas).collectFirst { case (t, Some(m)) if m.slot === TelluricSlot.Before => t }.get
      _                  <- recordVisitAs(serviceUser, before)
      _                  <- recordVisitAs(serviceUser, spentAfter)
      (added3, removed3) <- recalculateCalibrations(pid, when, oid)
    } yield {
      assertEquals(added1.size, 1)
      assertEquals(added2.size, 2)
      assertEquals((added3, removed3), (Nil, Nil))
    }

  test("a long visit gets a fresh pair only once its After telluric completes"):
    for {
      pid                <- createProgramAs(pi)
      tid                <- createTargetWithProfileAs(pi, pid)
      oid                <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                  <- setExposureTime(oid, 120)
      _                  <- runObscalcUpdate(pid, oid)
      (added1, _)        <- recalculateCalibrations(pid, when, oid)
      _                  <- sleep >> resolveTelluricTargets
      metas              <- added1.traverse(selectMeta)
      byOrder            =  added1.zip(metas).collect { case (t, Some(m)) => m.slot -> t }.toMap
      _                  <- recordVisitAs(serviceUser, byOrder(TelluricSlot.Before))
      _                  <- recordVisitAs(serviceUser, byOrder(TelluricSlot.After))
      (added2, removed2) <- recalculateCalibrations(pid, when, oid)
      _                  <- declareExecutionComplete(byOrder(TelluricSlot.After))
      (added3, removed3) <- recalculateCalibrations(pid, when, oid)
      slots             <- added3.traverse(selectMeta).map(_.flatten.map(_.slot))
    } yield {
      assertEquals(added1.size, 2)
      assertEquals((added2, removed2), (Nil, Nil))
      assertEquals(added3.size, 2)
      assertEquals(removed3, Nil)
      assertEquals(slots.toSet, Set(TelluricSlot.Before, TelluricSlot.After))
    }

  test("Obs calibration group and obs preserved when science becomes ongoing"):
    for {
      pid                <- createProgramAs(pi)
      tid                <- createTargetWithProfileAs(pi, pid)
      oid                <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                  <- runObscalcUpdate(pid, oid)
      (added1, removed1) <- recalculateCalibrations(pid, when, oid)
      _                  <- sleep >> resolveTelluricTargets
      obsBefore          <- queryObservation(oid)
      groupId            =  obsBefore.groupId.get
      obsInGroup1        <- queryObservationsInGroup(groupId)
      telluricOid        =  obsInGroup1.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
      vid                <- recordVisitAs(serviceUser, oid)
      _                  <- addSequenceEventAs(serviceUser, vid, SequenceCommand.Start)
      (added2, removed2) <- recalculateCalibrations(pid, when, oid)
      groupExists        <- queryGroupExists(groupId)
      tellExists         <- queryObservationExists(telluricOid)
      obsInGroup2        <- queryObservationsInGroup(groupId)
    } yield {
      assertEquals(obsInGroup1.size, 2)
      assertEquals(added1.size, 1)
      assertEquals(removed1.size, 0)
      // After science becomes Ongoing the group remains as well
      // as the exisiting telluric
      // This was broken and the telluric obs and group would be deleted
      assert(groupExists)
      assert(tellExists)
      assertEquals(obsInGroup2.size, 2)
    }

  test("Obs calibration group and obs preserved when science becomes observed"):
    for {
      pid                <- createProgramAs(pi)
      tid                <- createTargetWithProfileAs(pi, pid)
      oid                <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                  <- runObscalcUpdate(pid, oid)
      (added1, removed1) <- recalculateCalibrations(pid, when, oid)
      _                  <- sleep >> resolveTelluricTargets
      obsBefore          <- queryObservation(oid)
      groupId            =  obsBefore.groupId.get
      obsInGroup1        <- queryObservationsInGroup(groupId)
      telluricOid        =  obsInGroup1.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
      vid                <- recordVisitAs(serviceUser, oid)
      _                  <- addSequenceEventAs(serviceUser, vid, SequenceCommand.Start)
      (added2, removed2) <- recalculateCalibrations(pid, when, oid)
      groupExists        <- queryGroupExists(groupId)
      tellExists         <- queryObservationExists(telluricOid)
      obsInGroup2        <- queryObservationsInGroup(groupId)
    } yield {
      assertEquals(obsInGroup1.size, 2)
      assertEquals(added1.size, 1)
      assertEquals(removed1.size, 0)
      // After science becomes Completed the group and telluric obs remain
      assert(groupExists)
      assert(tellExists)
      assertEquals(obsInGroup2.size, 2)
    }

  test("Telluric with visit is preserved when science becomes inactive"):
    for {
      pid                <- createProgramAs(pi)
      tid                <- createTargetWithProfileAs(pi, pid)
      oid                <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                  <- runObscalcUpdate(pid, oid)
      (added1, removed1) <- recalculateCalibrations(pid, when, oid)
      _                  <- sleep >> resolveTelluricTargets
      obsBefore          <- queryObservation(oid)
      groupId            =  obsBefore.groupId.get
      obsInGroup1        <- queryObservationsInGroup(groupId)
      telluricOid        =  obsInGroup1.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
      // Record a visit
      _                  <- recordVisitAs(serviceUser, telluricOid)
      // science observation becomes Inactive, should not delete the telluric
      _                  <- setObservationWorkflowState(pi, oid, ObservationWorkflowState.Inactive)
      (added2, removed2) <- recalculateCalibrations(pid, when, oid)
      groupExists        <- queryGroupExists(groupId)
      tellExists         <- queryObservationExists(telluricOid)
    } yield {
      assertEquals(added1.size, 1)
      assert(tellExists)
      assert(groupExists)
      assertEquals(removed2.size, 0)
    }

  // Staff may suspend an executing science (Ongoing -> Suspended).  Its group must
  // survive even when empty, or resuming it would find no group to sync into and
  // its tellurics would never be generated again.
  test("Empty obs calibration group survives suspending an executing science"):
    for {
      pid                <- createProgramAs(pi)
      tid                <- createTargetWithProfileAs(pi, pid)
      oid                <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                  <- runObscalcUpdate(pid, oid)
      (added1, _)        <- recalculateCalibrations(pid, when, oid)
      _                  <- sleep >> resolveTelluricTargets
      groupId            <- queryObservation(oid).map(_.groupId.get)
      telluricOid        <- queryObservationsInGroup(groupId).map(_.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id)
      vid                <- recordVisitAs(serviceUser, oid)
      _                  <- addSequenceEventAs(serviceUser, vid, SequenceCommand.Start)
      // Empty the group: the unobserved telluric goes.
      _                  <- withServices(serviceUser): services =>
                              services.transactionally:
                                services.observationService.deleteCalibrationObservations(NonEmptyList.one(telluricOid))
      _                  <- runObscalcUpdate(pid, oid)
      _                  <- setObservationWorkflowState(staff, oid, ObservationWorkflowState.Suspended)
      _                  <- runObscalcUpdate(pid, oid)
      (_, removed2)      <- recalculateCalibrations(pid, when, oid)
      groupExists2       <- queryGroupExists(groupId)
      groupOfSci2        <- queryObservation(oid).map(_.groupId)
      _                  <- setObservationWorkflowState(staff, oid, ObservationWorkflowState.Ongoing)
      _                  <- runObscalcUpdate(pid, oid)
      (added3, _)        <- recalculateCalibrations(pid, when, oid)
      obsInGroup3        <- queryObservationsInGroup(groupId)
    } yield {
      assertEquals(added1.size, 1)
      assertEquals(removed2, Nil)
      assert(groupExists2)
      assertEquals(groupOfSci2, groupId.some)
      // Resumed, it is synced again: a new telluric is generated.
      assertEquals(added3.size, 1)
      assertEquals(obsInGroup3.count(_.calibrationRole.contains(CalibrationRole.Telluric)), 1)
    }

  // The check that keeps a suspended science's group must not trip over an
  // asterism of several targets, which some views fan out into a row each.
  test("A suspended science with two targets keeps its calibrations"):
    for {
      pid          <- createProgramAs(pi)
      tid1         <- createTargetWithProfileAs(pi, pid)
      tid2         <- createTargetWithProfileAs(pi, pid)
      oid          <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid1, tid2))
      _            <- runObscalcUpdate(pid, oid)
      (added1, _)  <- recalculateCalibrations(pid, when, oid)
      _            <- sleep >> resolveTelluricTargets
      groupId      <- queryObservation(oid).map(_.groupId.get)
      vid          <- recordVisitAs(serviceUser, oid)
      _            <- addSequenceEventAs(serviceUser, vid, SequenceCommand.Start)
      _            <- runObscalcUpdate(pid, oid)
      _            <- setObservationWorkflowState(staff, oid, ObservationWorkflowState.Suspended)
      _            <- runObscalcUpdate(pid, oid)
      (_, removed) <- recalculateCalibrations(pid, when, oid)
      groupExists  <- queryGroupExists(groupId)
      obsInGroup   <- queryObservationsInGroup(groupId)
    } yield {
      assertEquals(added1.size, 1)
      assertEquals(removed, Nil)
      assert(groupExists)
      assertEquals(obsInGroup.count(_.calibrationRole.contains(CalibrationRole.Telluric)), 1)
    }

  private def workflowStateOf(oid: Observation.Id): IO[ObservationWorkflowState] =
    query(staff, s"""query { observation(observationId: "$oid") { workflow { value { state } } } }""")
      .map(_.hcursor.downFields("observation", "workflow", "value", "state").require[ObservationWorkflowState])

  private def obscalcStateOf(oid: Observation.Id): IO[String] =
    session.use(
      _.unique(sql"""
        SELECT c_obscalc_state::text FROM t_obscalc WHERE c_observation_id = ${observation_id}
      """.query(skunk.codec.all.text))(oid)
    )

  // A calibration not yet taken follows its science observation's suspension
  // only until the science observation completes.  The calibration service then
  // queues it for recalculation, or its stored workflow would stay Suspended.
  test("A telluric's inherited suspension ends when its science completes"):
    for {
      pid         <- createProgramAs(pi)
      tid         <- createTargetWithProfileAs(pi, pid)
      oid         <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _           <- runObscalcUpdate(pid, oid)
      _           <- recalculateCalibrations(pid, when, oid)
      _           <- sleep >> resolveTelluricTargets
      telluricOid <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      steps       <- scienceStepIds(serviceUser, oid)
      vid         <- recordVisitAs(serviceUser, oid)
      _           <- addEndStepEvent(steps.head, vid)
      _           <- runObscalcUpdate(pid, oid)
      _           <- setObservationWorkflowState(staff, oid, ObservationWorkflowState.Suspended)
      _           <- runObscalcUpdate(pid, oid)
      _           <- runObscalcUpdate(pid, telluricOid)
      tel1        <- workflowStateOf(telluricOid)
      _           <- steps.tail.traverse_(addEndStepEvent(_, vid))
      _           <- runObscalcUpdate(pid, oid)
      sci         <- workflowStateOf(oid)
      _           <- recalculateCalibrations(pid, when, oid)
      queued      <- obscalcStateOf(telluricOid)
      _           <- runObscalcUpdate(pid, telluricOid)
      tel2        <- workflowStateOf(telluricOid)
    } yield {
      assert(steps.size > 1, s"expected more than one science step, got ${steps.size}")
      assertEquals(tel1, ObservationWorkflowState.Suspended)
      assertEquals(sci, ObservationWorkflowState.Completed)
      assertEquals(queued, "pending")
      assertNotEquals(tel2, ObservationWorkflowState.Suspended)
    }

  // The calibrations of a suspended science observation drop out of the time
  // estimate with it, as they follow it into the suspension.
  test("A suspended science's calibrations leave the program time estimate"):
    def maxSeconds(pid: Program.Id): IO[BigDecimal] =
      query(
        user  = pi,
        query = s"""
          query {
            program(programId: "$pid") {
              timeEstimateRange { value { maximum { total { seconds } } } }
            }
          }
        """
      ).map:
        _.hcursor
         .downFields("program", "timeEstimateRange", "value", "maximum", "total", "seconds")
         .require[BigDecimal]

    def recalculate(pid: Program.Id, oids: Observation.Id*): IO[Unit] =
      oids.toList.traverse_(runObscalcUpdate(pid, _))

    for {
      pid         <- createProgramAs(pi)
      tid         <- createTargetWithProfileAs(pi, pid)
      oid         <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _           <- runObscalcUpdate(pid, oid)
      _           <- recalculateCalibrations(pid, when, oid)
      _           <- sleep >> resolveTelluricTargets
      telluricOid <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      vid         <- recordVisitAs(serviceUser, oid)
      _           <- addSequenceEventAs(serviceUser, vid, SequenceCommand.Start)
      _           <- recalculate(pid, oid, telluricOid)
      executing   <- maxSeconds(pid)
      _           <- setObservationWorkflowState(staff, oid, ObservationWorkflowState.Suspended)
      _           <- recalculate(pid, oid, telluricOid)
      suspended   <- maxSeconds(pid)
      _           <- setObservationWorkflowState(staff, oid, ObservationWorkflowState.Ongoing)
      _           <- recalculate(pid, oid, telluricOid)
      resumed     <- maxSeconds(pid)
    } yield {
      assert(executing > 0, s"expected a time estimate, got $executing")
      assertEquals(suspended.signum, 0)
      assertEquals(resumed, executing)
    }

  private def workflowAndTransitionsOf(oid: Observation.Id): IO[(ObservationWorkflowState, List[ObservationWorkflowState])] =
    query(staff, s"""query { observation(observationId: "$oid") { workflow { value { state validTransitions } } } }""")
      .map: json =>
        val c = json.hcursor.downFields("observation", "workflow", "value")
        (c.downField("state").require[ObservationWorkflowState], c.downField("validTransitions").require[List[ObservationWorkflowState]])

  // A daytime pinhole follows its science observation into a suspension, and is
  // queued for recalculation with it, just as a telluric is.
  test("A daytime pinhole follows a suspended science"):
    for {
      pid     <- createProgramAs(pi)
      tid     <- createTargetWithProfileAs(pi, pid)
      _       <- seedGnirsXdSmartGcal
      oid     <- createGnirsXdObservationAs(pi, pid, tid)
      _       <- runObscalcUpdate(pid, oid)
      _       <- recalculateCalibrations(pid, when, oid)
      pinOid  <- calibrationObservationFor(oid, CalibrationRole.DaytimePinhole).map(_.get)
      vid     <- recordVisitAs(serviceUser, oid)
      _       <- addSequenceEventAs(serviceUser, vid, SequenceCommand.Start)
      _       <- runObscalcUpdate(pid, oid)
      _       <- runObscalcUpdate(pid, pinOid)
      before  <- workflowAndTransitionsOf(pinOid)
      _       <- setObservationWorkflowState(staff, oid, ObservationWorkflowState.Suspended)
      queued1 <- obscalcStateOf(pinOid)
      _       <- runObscalcUpdate(pid, pinOid)
      during  <- workflowAndTransitionsOf(pinOid)
      _       <- setObservationWorkflowState(staff, oid, ObservationWorkflowState.Ongoing)
      queued2 <- obscalcStateOf(pinOid)
      _       <- runObscalcUpdate(pid, pinOid)
      after   <- workflowAndTransitionsOf(pinOid)
    } yield {
      assertNotEquals(before._1, ObservationWorkflowState.Suspended)
      assertEquals(queued1, "pending")
      assertEquals(during, (ObservationWorkflowState.Suspended, Nil))
      assertEquals(queued2, "pending")
      assertEquals(after, before)
    }

  // A telluric the PI declined follows its science observation into a
  // suspension too, with no transitions of its own, and is declined again once
  // the science observation resumes: the suspension never touches its override.
  test("A declined telluric is Suspended with its science, and declined again on resuming"):
    for {
      pid         <- createProgramAs(pi)
      tid         <- createTargetWithProfileAs(pi, pid)
      oid         <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _           <- runObscalcUpdate(pid, oid)
      _           <- recalculateCalibrations(pid, when, oid)
      _           <- sleep >> resolveTelluricTargets
      telluricOid <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      _           <- setObservationWorkflowState(pi, telluricOid, ObservationWorkflowState.Inactive)
      vid         <- recordVisitAs(serviceUser, oid)
      _           <- addSequenceEventAs(serviceUser, vid, SequenceCommand.Start)
      _           <- runObscalcUpdate(pid, oid)
      _           <- runObscalcUpdate(pid, telluricOid)
      before      <- workflowAndTransitionsOf(telluricOid)
      _           <- setObservationWorkflowState(staff, oid, ObservationWorkflowState.Suspended)
      _           <- runObscalcUpdate(pid, telluricOid)
      during      <- workflowAndTransitionsOf(telluricOid)
      _           <- setObservationWorkflowState(staff, oid, ObservationWorkflowState.Ongoing)
      _           <- runObscalcUpdate(pid, telluricOid)
      after       <- workflowAndTransitionsOf(telluricOid)
      own         <- obsUserStateTag(telluricOid)
    } yield {
      assertEquals(before._1, ObservationWorkflowState.Inactive)
      assertEquals(during, (ObservationWorkflowState.Suspended, Nil))
      assertEquals(after, before)
      assertEquals(own, Some("inactive"))
    }

  // Once executing, a per-observation calibration still has no Ongoing <-> Suspended
  // edges of its own, even for staff.  It follows its science observation instead,
  // into a staff suspension and back out of it.
  test("An executing telluric is never offered Suspended, but follows a suspended science"):
    def workflow(oid: Observation.Id): IO[(ObservationWorkflowState, List[ObservationWorkflowState])] =
      query(staff, s"""query { observation(observationId: "$oid") { workflow { value { state validTransitions } } } }""")
        .map: json =>
          val c = json.hcursor.downFields("observation", "workflow", "value")
          (c.downField("state").require[ObservationWorkflowState], c.downField("validTransitions").require[List[ObservationWorkflowState]])
    for {
      pid         <- createProgramAs(pi)
      tid         <- createTargetWithProfileAs(pi, pid)
      oid         <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _           <- runObscalcUpdate(pid, oid)
      _           <- recalculateCalibrations(pid, when, oid)
      _           <- sleep >> resolveTelluricTargets
      groupId     <- queryObservation(oid).map(_.groupId.get)
      telluricOid <- queryObservationsInGroup(groupId).map(_.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id)
      v           <- recordVisitAs(serviceUser, oid)
      _           <- addSequenceEventAs(serviceUser, v, SequenceCommand.Start)
      w           <- recordVisitAs(serviceUser, telluricOid)
      _           <- addSequenceEventAs(serviceUser, w, SequenceCommand.Start)
      _           <- runObscalcUpdate(pid, telluricOid)
      wf1         <- workflow(telluricOid)
      _           <- interceptOdbError(setObservationWorkflowState(staff, telluricOid, ObservationWorkflowState.Suspended)):
                       case OdbError.InvalidWorkflowTransition(_, ObservationWorkflowState.Suspended, _) => ()
      _           <- setObservationWorkflowState(staff, oid, ObservationWorkflowState.Suspended)
      _           <- runObscalcUpdate(pid, telluricOid)
      wf2         <- workflow(telluricOid)
      _           <- setObservationWorkflowState(staff, oid, ObservationWorkflowState.Ongoing)
      _           <- runObscalcUpdate(pid, telluricOid)
      wf3         <- workflow(telluricOid)
    } yield {
      assertEquals(wf1, (ObservationWorkflowState.Ongoing,  List(ObservationWorkflowState.Completed)))
      assertEquals(wf2, (ObservationWorkflowState.Suspended, Nil))
      assertEquals(wf3, (ObservationWorkflowState.Ongoing,  List(ObservationWorkflowState.Completed)))
    }

  // A telluric not yet taken follows its science observation into a suspension
  // too, although it isn't executing itself, and comes back Ready on resuming:
  // the suspension never touches the science observation's Ready, which the
  // telluric inherits.  Suspending and resuming queue the telluric for
  // recalculation along with the science, or its stored workflow would stay as
  // it was.
  test("An unexecuted telluric follows a suspended science, and is Ready again on resuming"):
    def workflow(oid: Observation.Id): IO[(ObservationWorkflowState, List[ObservationWorkflowState])] =
      query(staff, s"""query { observation(observationId: "$oid") { workflow { value { state validTransitions } } } }""")
        .map: json =>
          val c = json.hcursor.downFields("observation", "workflow", "value")
          (c.downField("state").require[ObservationWorkflowState], c.downField("validTransitions").require[List[ObservationWorkflowState]])
    for {
      pid         <- createProgramAs(pi)
      tid         <- createTargetWithProfileAs(pi, pid)
      oid         <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _           <- runObscalcUpdate(pid, oid)
      _           <- recalculateCalibrations(pid, when, oid)
      _           <- sleep >> resolveTelluricTargets
      telluricOid <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      _           <- forceObsUserState(oid, Some(ObservationWorkflowState.Ready))
      v           <- recordVisitAs(serviceUser, oid)
      _           <- addSequenceEventAs(serviceUser, v, SequenceCommand.Start)
      _           <- runObscalcUpdate(pid, telluricOid)
      wf1         <- workflow(telluricOid)
      q1          <- obscalcStateOf(telluricOid)
      _           <- setObservationWorkflowState(staff, oid, ObservationWorkflowState.Suspended)
      q2          <- obscalcStateOf(telluricOid)
      _           <- runObscalcUpdate(pid, telluricOid)
      wf2         <- workflow(telluricOid)
      _           <- setObservationWorkflowState(staff, oid, ObservationWorkflowState.Ongoing)
      q3          <- obscalcStateOf(telluricOid)
      _           <- runObscalcUpdate(pid, telluricOid)
      wf3         <- workflow(telluricOid)
      sci         <- obsUserStateTag(oid)
    } yield {
      assertEquals(q1, "ready")
      assertEquals(q2, "pending") // queued by the suspension
      assertEquals(q3, "pending") // and by the resumption
      assertEquals(wf1, (ObservationWorkflowState.Ready,    List(ObservationWorkflowState.Inactive)))
      assertEquals(wf2, (ObservationWorkflowState.Suspended, Nil))
      assertEquals(wf3, (ObservationWorkflowState.Ready,    List(ObservationWorkflowState.Inactive)))
      assertEquals(sci, Some("ready"))
    }

  test("Telluric with visit is preserved when science changes to GMOS"):
    for {
      pid                <- createProgramAs(pi)
      tid                <- createTargetWithProfileAs(pi, pid)
      oid                <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                  <- runObscalcUpdate(pid, oid)
      (added1, removed1) <- recalculateCalibrations(pid, when, oid)
      _                  <- sleep >> resolveTelluricTargets
      obs1               <- queryObservation(oid)
      groupId            =  obs1.groupId.get
      obsInGroup1        <- queryObservationsInGroup(groupId)
      telluricOid        =  obsInGroup1.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
      // Record a visit on the telluric
      _                  <- recordVisitAs(serviceUser, telluricOid)
      // Change to GMOS
      _                  <- updateObservationMode(oid, "gmosNorthLongSlit")
      (added2, removed2) <- recalculateCalibrations(pid, when, oid)
      groupExists        <- queryGroupExists(groupId)
      tellExists         <- queryObservationExists(telluricOid)
    } yield {
      assertEquals(added1.size, 1)
      assert(tellExists)
      assert(groupExists)
      assertEquals(removed2.size, 0)
    }

  test("Telluric with visit is preserved when duration decreases"):
    for {
      pid                  <- createProgramAs(pi)
      tid                  <- createTargetWithProfileAs(pi, pid)
      oid                  <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                    <- setExposureTime(oid, 120)
      _                    <- runObscalcUpdate(pid, oid)
      (added1, removed1)   <- recalculateCalibrations(pid, when, oid)
      _                    <- sleep >> resolveTelluricTargets
      obs1                 <- queryObservation(oid)
      groupId              =  obs1.groupId.get
      obsInGroup1          <- queryObservationsInGroup(groupId)
      telluricObs1         =  obsInGroup1.filter(_.calibrationRole.contains(CalibrationRole.Telluric))
      telluricOids1        =  telluricObs1.map(_.id).toSet
      // Record visits on both tellurics
      _                    <- telluricObs1.traverse_(t => recordVisitAs(serviceUser, t.id))
      // Change to short duration
      _                    <- setExposureTime(oid, 60)
      _                    <- runObscalcUpdate(pid, oid)
      (added2, removed2)   <- recalculateCalibrations(pid, when, oid)
      obsInGroup2          <- queryObservationsInGroup(groupId)
      telluricObs2         =  obsInGroup2.filter(_.calibrationRole.contains(CalibrationRole.Telluric))
      telluricOids2        =  telluricObs2.map(_.id).toSet
    } yield {
      // Initially have 2 tellurics
      assertEquals(telluricObs1.size, 2)
      assertEquals(added1.size, 2)
      assertEquals(removed1.size, 0)
      // Original tellurics should be preserved (not deleted)
      assert(telluricOids1.subsetOf(telluricOids2))
      assertEquals(removed2.size, 0)
    }

  test("telluric sv is 2x science"):
    for {
      pid          <- createProgramAs(pi)
      tid          <- createTargetWithProfileAs(pi, pid)
      oid          <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _            <- setScienceRequirements(oid, DefaultSnAt, 75.0)
      _            <- runObscalcUpdate(pid, oid)
      _            <- recalculateCalibrations(pid, when, oid)
      scienceEtm   <- queryExposureTimeMode(oid)
      obs          <- queryObservation(oid)
      groupId      =  obs.groupId.get
      obsInGroup   <- queryObservationsInGroup(groupId)
      telluricOid  =  obsInGroup.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
      telluricEtms <- queryAllEtms(telluricOid)
    } yield {
      assertEquals(scienceEtm.snValue, SignalToNoise.unsafeFromBigDecimalExact(75.0).some)
      assertEquals(scienceEtm.snWAt, Wavelength.fromIntNanometers(510))
      // Science has sn = 75, telluric is 150: twice the science, not capped at 100.
      assertEquals(telluricEtms.science.snValue, SignalToNoise.unsafeFromBigDecimalExact(150).some)
      assertEquals(telluricEtms.science.snWAt, scienceEtm.snWAt)
    }

  test("telluric sn is 2x the ITC's measured sn when science is txc"):
    for {
      pid          <- createProgramAs(pi)
      tid          <- createTargetWithProfileAs(pi, pid)
      oid          <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _            <- setScienceRequirementsTimeAndCount(oid)
      _            <- runObscalcUpdate(pid, oid)
      _            <- recalculateCalibrations(pid, when, oid)
      scienceEtm   <- queryExposureTimeMode(oid)
      obs          <- queryObservation(oid)
      groupId      =  obs.groupId.get
      obsInGroup   <- queryObservationsInGroup(groupId)
      telluricOid  =  obsInGroup.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
      telluricEtms <- queryAllEtms(telluricOid)
      isExplicit   <- scienceEtmIsExplicit(telluricOid)
    } yield {
      assertEquals(scienceEtm.snValue, None)
      assert(scienceEtm.txcValue.isDefined)
      assertEquals(scienceEtm.txcWvAt, Wavelength.fromIntNanometers(1390))
      // No requested S/N, so the telluric doubles the measured one.
      assertEquals(telluricEtms.science.snValue, SignalToNoise.unsafeFromBigDecimalExact(232).some)
      assertEquals(telluricEtms.science.snWAt, scienceEtm.txcWvAt)
      // System-set, so the PI never sees it reported as their own choice.
      assertEquals(isExplicit, false)
    }

  // Regression: reading only a hash-current ITC result left GNIRS tellurics on the fallback.
  test("telluric sn survives an ITC input hash that has moved on"):
    for {
      pid    <- createProgramAs(pi)
      tid    <- createTargetWithProfileAs(pi, pid)
      _      <- seedGnirsXdSmartGcal
      oid    <- createGnirsXdObservationAs(pi, pid, tid, wavelengthsNm = List(1600))
      _      <- runObscalcUpdate(pid, oid)
      _      <- staleItcHash(oid)
      _      <- recalculateCalibrations(pid, when, oid)
      telOpt <- calibrationObservationFor(oid, CalibrationRole.Telluric)
      sns    <- telOpt.traverse(scienceEtmSignalToNoise)
    } yield
      assertEquals(sns.map(_.distinct), List(SignalToNoise.unsafeFromBigDecimalExact(232).some).some)

  // Each science wavelength sizes its own telluric configuration, requested or measured.
  test("telluric configurations follow science configurations expressed differently"):
    for {
      pid    <- createProgramAs(pi)
      tid    <- createTargetWithProfileAs(pi, pid)
      _      <- seedGnirsXdSmartGcal
      oid    <- createGnirsMixedEtmObservationAs(pi, pid, tid)
      _      <- runObscalcUpdate(pid, oid)
      _      <- recalculateCalibrations(pid, when, oid)
      telOpt <- calibrationObservationFor(oid, CalibrationRole.Telluric)
      sns    <- telOpt.traverse(scienceEtmSignalToNoise)
    } yield
      // The requested leg asks for 200 (2 x 100), the measured leg for 232 (2 x 116).
      assertEquals(
        sns.map(_.flatten.map(_.toBigDecimal).distinct.sorted),
        List(BigDecimal(200), BigDecimal(232)).some
      )

  // Regression: a superseded 'initial' GNIRS row must not size the telluric.
  test("telluric sn ignores a superseded initial science etm"):
    for {
      pid    <- createProgramAs(pi)
      tid    <- createTargetWithProfileAs(pi, pid)
      _      <- seedGnirsXdSmartGcal
      oid    <- createGnirsShallowSnObservationAs(pi, pid, tid)
      _      <- deepenInitialScienceEtm(oid)
      _      <- runObscalcUpdate(pid, oid)
      _      <- recalculateCalibrations(pid, when, oid)
      telOpt <- calibrationObservationFor(oid, CalibrationRole.Telluric)
      sns    <- telOpt.traverse(scienceEtmSignalToNoise)
    } yield
      // 2 x the live S/N 10 raised to the floor, not 2 x the superseded 500.
      assertEquals(sns.map(_.distinct), List(SignalToNoise.unsafeFromBigDecimalExact(100).some).some)

  // Regression: a telluric 'initial' row at a wavelength the science has since changed must
  // follow its own 'current' row, not the deepest science leg.
  test("telluric initial rows follow the current rows after a science wavelength changes"):
    for {
      pid    <- createProgramAs(pi)
      tid    <- createTargetWithProfileAs(pi, pid)
      _      <- seedGnirsXdSmartGcal
      oid    <- createGnirsXdObservationAs(pi, pid, tid, wavelengthsNm = List(1600, 1650))
      _      <- runObscalcUpdate(pid, oid)
      _      <- recalculateCalibrations(pid, when, oid)
      // The 1650 leg becomes a shallow 1700 request; the science 'initial' list keeps 1650.
      _      <- setGnirsCentralWavelengths(oid,
                  """{ centralWavelength: { nanometers: 1600 }
                       exposureTimeMode: { timeAndCount: { time: { seconds: 30.0 } count: 3 at: { nanometers: 1600 } } } }
                     { centralWavelength: { nanometers: 1700 }
                       exposureTimeMode: { signalToNoise: { value: 10 at: { nanometers: 1700 } } } }""")
      _      <- runObscalcUpdate(pid, oid)
      _      <- recalculateCalibrations(pid, when, oid)
      telOpt <- calibrationObservationFor(oid, CalibrationRole.Telluric)
      rows   <- telOpt.traverse(gnirsWavelengthRows)
    } yield
      // The cloned initial 1650 row carries the current 1700 row's floored 100, not the
      // deepest 232.
      val expected = List(
        ("current", 0, 1600, 1, 232, 1600),
        ("current", 1, 1700, 1, 100, 1700),
        ("initial", 0, 1600, 1, 232, 1600),
        ("initial", 1, 1650, 1, 100, 1700)
      )
      assertEquals(rows.map(_.sortBy(_._1)), expected.some)

  // sc-10381: the telluric's S/N wavelength follows the science's even when the central
  // wavelength itself does not move.
  test("telluric sn wavelength follows the science sn wavelength at an unchanged central wavelength"):
    for {
      pid    <- createProgramAs(pi)
      tid    <- createTargetWithProfileAs(pi, pid)
      _      <- seedGnirsXdSmartGcal
      oid    <- createGnirsXdObservationAs(pi, pid, tid, wavelengthsNm = List(1100))
      _      <- runObscalcUpdate(pid, oid)
      _      <- recalculateCalibrations(pid, when, oid)
      telOpt <- calibrationObservationFor(oid, CalibrationRole.Telluric)
      before <- telOpt.traverse(gnirsWavelengthRows)
      _      <- setGnirsCentralWavelengths(oid,
                  """{ centralWavelength: { nanometers: 1100 }
                       exposureTimeMode: { timeAndCount: { time: { seconds: 300.0 } count: 12 at: { nanometers: 2400 } } } }""")
      _      <- runObscalcUpdate(pid, oid)
      _      <- recalculateCalibrations(pid, when, oid)
      after  <- telOpt.traverse(gnirsWavelengthRows)
      _      <- setGnirsCentralWavelengths(oid,
                  """{ centralWavelength: { nanometers: 1100 }
                       exposureTimeMode: { signalToNoise: { value: 50 at: { nanometers: 2300 } } } }""")
      _      <- runObscalcUpdate(pid, oid)
      _      <- recalculateCalibrations(pid, when, oid)
      sn     <- telOpt.traverse(gnirsWavelengthRows)
    } yield
      assertEquals(before.map(_.map(_._6).distinct), List(1100).some)
      assertEquals(after.map(_.sortBy(_._1)),
        List(("current", 0, 1100, 1, 232, 2400), ("initial", 0, 1100, 1, 232, 2400)).some)
      assertEquals(sn.map(_.sortBy(_._1)),
        List(("current", 0, 1100, 1, 100, 2300), ("initial", 0, 1100, 1, 100, 2300)).some)

  test("science configurations sharing a wavelength collapse to one telluric configuration"):
    for {
      pid    <- createProgramAs(pi)
      tid    <- createTargetWithProfileAs(pi, pid)
      _      <- seedGnirsXdSmartGcal
      oid    <- createGnirsRepeatedWavelengthObservationAs(pi, pid, tid)
      _      <- runObscalcUpdate(pid, oid)
      _      <- recalculateCalibrations(pid, when, oid)
      telOpt <- calibrationObservationFor(oid, CalibrationRole.Telluric)
      rows   <- telOpt.traverse(gnirsWavelengthRows)
    } yield
      // One 1650 row per version, renumbered: 2 x the deeper leg (measured 50 over
      // requested 40), the average of 1640 and 1660, the larger coadds.
      val expected = List(
        ("current", 0, 1650, 4, 100, 1650),
        ("current", 1, 1600, 1, 232, 1600),
        ("initial", 0, 1650, 4, 100, 1650),
        ("initial", 1, 1600, 1, 232, 1600)
      )
      assertEquals(rows.map(_.sortBy(_._1)), expected.some)

  test("telluric sn is at least 100 when science requests less"):
    for {
      pid          <- createProgramAs(pi)
      tid          <- createTargetWithProfileAs(pi, pid)
      oid          <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _            <- setScienceRequirements(oid, DefaultSnAt, 30.0)
      _            <- runObscalcUpdate(pid, oid)
      _            <- recalculateCalibrations(pid, when, oid)
      telluricOid  <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      telluricEtms <- queryAllEtms(telluricOid)
    } yield
      // 2 x 30 is 60, raised to the floor.
      assertEquals(telluricEtms.science.snValue, SignalToNoise.unsafeFromBigDecimalExact(100).some)

  test("telluric sn is at least 100 when the ITC measures less for txc science"):
    for {
      pid    <- createProgramAs(pi)
      tid    <- createTargetWithProfileAs(pi, pid)
      _      <- seedGnirsXdSmartGcal
      oid    <- createGnirsXdObservationAs(pi, pid, tid, wavelengthsNm = List(1550))
      _      <- runObscalcUpdate(pid, oid)
      _      <- recalculateCalibrations(pid, when, oid)
      telOpt <- calibrationObservationFor(oid, CalibrationRole.Telluric)
      sns    <- telOpt.traverse(scienceEtmSignalToNoise)
    } yield
      // The ITC measures 30 at 1550nm; 2 x 30 is 60, raised to the floor.
      assertEquals(sns.map(_.distinct), List(SignalToNoise.unsafeFromBigDecimalExact(100).some).some)

  test("telluric sn floor applies to a collapsed wavelength group"):
    for {
      pid    <- createProgramAs(pi)
      tid    <- createTargetWithProfileAs(pi, pid)
      _      <- seedGnirsXdSmartGcal
      oid    <- createGnirsShallowSnObservationAs(pi, pid, tid)
      _      <- setGnirsCentralWavelengths(oid,
                  """{ centralWavelength: { nanometers: 1650 }
                       exposureTimeMode: { signalToNoise: { value: 10 at: { nanometers: 1650 } } } }
                     { centralWavelength: { nanometers: 1650 }
                       exposureTimeMode: { signalToNoise: { value: 20 at: { nanometers: 1650 } } } }
                     { centralWavelength: { nanometers: 1600 }
                       exposureTimeMode: { timeAndCount: { time: { seconds: 30.0 } count: 3 at: { nanometers: 1600 } } } }""")
      _      <- runObscalcUpdate(pid, oid)
      _      <- recalculateCalibrations(pid, when, oid)
      telOpt <- calibrationObservationFor(oid, CalibrationRole.Telluric)
      rows   <- telOpt.traverse(gnirsWavelengthRows)
    } yield
      // The deepest 1650 leg asks for 20; 2 x 20 is 40, raised to the floor.
      assertEquals(
        rows.map(_.filter(_._1 === "current").map(r => (r._3, r._5))),
        List((1650, 100), (1600, 232)).some
      )

  test("daytime pinhole sn is fixed"):
    for {
      pid    <- createProgramAs(pi)
      tid    <- createTargetWithProfileAs(pi, pid)
      _      <- seedGnirsXdSmartGcal
      oid    <- createGnirsShallowSnObservationAs(pi, pid, tid)
      _      <- runObscalcUpdate(pid, oid)
      _      <- recalculateCalibrations(pid, when, oid)
      pinOpt <- calibrationObservationFor(oid, CalibrationRole.DaytimePinhole)
      sns    <- pinOpt.traverse(scienceEtmSignalToNoise)
    } yield
      // Not 2 x the requested 10: a pinhole's exposure comes from SmartGcal.
      assertEquals(sns.map(_.distinct), List(SignalToNoise.unsafeFromBigDecimalExact(100).some).some)

  test("calibrations of a txc science the ITC measures at 0 s/n get a positive s/n"):
    for {
      pid    <- createProgramAs(pi)
      tid    <- createTargetWithProfileAs(pi, pid)
      _      <- seedGnirsXdSmartGcal
      oid    <- createGnirsXdObservationAs(pi, pid, tid, wavelengthsNm = List(2200))
      _      <- runObscalcUpdate(pid, oid)
      _      <- recalculateCalibrations(pid, when, oid)
      telOpt <- calibrationObservationFor(oid, CalibrationRole.Telluric)
      tSns   <- telOpt.traverse(scienceEtmSignalToNoise)
      pinOpt <- calibrationObservationFor(oid, CalibrationRole.DaytimePinhole)
      pSns   <- pinOpt.traverse(scienceEtmSignalToNoise)
    } yield
      val hundred = List(SignalToNoise.unsafeFromBigDecimalExact(100).some).some
      assertEquals(tSns.map(_.distinct), hundred)
      assertEquals(pSns.map(_.distinct), hundred)

  test("telluric etm is updated when science etm changes"):
    val wavelength1 = Wavelength.fromIntNanometers(500).get
    val wavelength2 = Wavelength.fromIntNanometers(600).get

    for {
      pid          <- createProgramAs(pi)
      tid          <- createTargetWithProfileAs(pi, pid)
      oid          <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _            <- setScienceRequirements(oid, wavelength1, 60.0)
      _            <- runObscalcUpdate(pid, oid)
      _            <- recalculateCalibrations(pid, when, oid)
      obs          <- queryObservation(oid)
      groupId      =  obs.groupId.get
      obsInGroup1  <- queryObservationsInGroup(groupId)
      telluricOid  =  obsInGroup1.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
      telluricEtms1 <- queryAllEtms(telluricOid)
      // Update science to higher sn
      _            <- setScienceRequirements(oid, wavelength2, 80.0)
      _            <- runObscalcUpdate(pid, oid)
      _            <- recalculateCalibrations(pid, when, oid)
      telluricEtms2 <- queryAllEtms(telluricOid)
    } yield {
      assertEquals(telluricEtms1.science.snValue, SignalToNoise.unsafeFromBigDecimalExact(120).some)
      assertEquals(telluricEtms1.science.snWAt, wavelength1.some)
      assertEquals(telluricEtms2.science.snValue, SignalToNoise.unsafeFromBigDecimalExact(160).some)
      assertEquals(telluricEtms2.science.snWAt, wavelength2.some)
    }

  test("telluric etm is updated when science changes from sn to txc"):
    for {
      pid          <- createProgramAs(pi)
      tid          <- createTargetWithProfileAs(pi, pid)
      oid          <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _            <- setScienceRequirements(oid, DefaultSnAt, 60.0)
      _            <- runObscalcUpdate(pid, oid)
      _            <- recalculateCalibrations(pid, when, oid)
      obs          <- queryObservation(oid)
      groupId      =  obs.groupId.get
      obsInGroup1  <- queryObservationsInGroup(groupId)
      telluricOid  =  obsInGroup1.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
      telluricEtms1 <- queryAllEtms(telluricOid)
      // science etm from sn to txc
      _            <- setScienceRequirementsTimeAndCount(oid, atNm = BigDecimal(1500))
      _            <- runObscalcUpdate(pid, oid)
      _            <- recalculateCalibrations(pid, when, oid)
      telluricEtms2 <- queryAllEtms(telluricOid)
    } yield {
      assertEquals(telluricEtms1.science.snValue, SignalToNoise.unsafeFromBigDecimalExact(120).some)
      assertEquals(telluricEtms1.science.snWAt, Wavelength.fromIntNanometers(510))
      // Switching to time and count moves the telluric from the requested to the measured S/N.
      assertEquals(telluricEtms2.science.snValue, SignalToNoise.unsafeFromBigDecimalExact(232).some)
      assertEquals(telluricEtms2.science.snWAt, Wavelength.fromIntNanometers(1500))
    }

  test("telluric acquisition ETM is independent from science"):
    for {
      pid          <- createProgramAs(pi)
      tid          <- createTargetWithProfileAs(pi, pid)
      oid          <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _            <- setScienceRequirements(oid, DefaultSnAt, 75.0)
      // Set a non-default acquisition etm
      _            <- query(pi, s"""mutation {
                        updateObservations(input: {
                          SET: {
                            observingMode: {
                              flamingos2LongSlit: {
                                acquisition: {
                                  exposureTimeMode: {
                                    signalToNoise: {
                                      value: 50,
                                      at: { nanometers: 500 }
                                    }
                                  }
                                }
                              }
                            }
                          }
                          WHERE: { id: { EQ: "$oid" } }
                        }) {
                          observations { id }
                        }
                      }""")
      _            <- runObscalcUpdate(pid, oid)
      _            <- recalculateCalibrations(pid, when, oid)
      obs          <- queryObservation(oid)
      groupId      =  obs.groupId.get
      obsInGroup   <- queryObservationsInGroup(groupId)
      telluricOid  =  obsInGroup.find(_.calibrationRole.contains(CalibrationRole.Telluric)).get.id
      telluricEtms <- queryAllEtms(telluricOid)
    } yield {
      // Telluric acquisition ETM should be the default SN=
      assertEquals(telluricEtms.acquisition.snValue, SignalToNoise.unsafeFromBigDecimalExact(10).some)
      // Wavelength at taken from science
      assertEquals(telluricEtms.acquisition.snWAt, Wavelength.fromIntNanometers(500))
    }

  test("igrins2 observation is placed in a obs calibration system group"):
    for {
      pid  <- createProgramAs(pi)
      tid  <- createTargetWithProfileAs(pi, pid)
      oid  <- createIgrins2LongSlitObservationAs(pi, pid, List(tid)*)
      _    <- runObscalcUpdate(pid, oid)
      _    <- recalculateCalibrations(pid, when, oid)
      obs  <- queryObservation(oid)
      grp  <- obs.groupId.traverse(queryGroup)
    } yield {
      assert(obs.groupId.isDefined)
      assert(grp.exists(_.system))
      assert(grp.exists(_.calibrationRoles.contains(CalibrationRole.Telluric)))
    }

  test("igrins2 telluric observation is created in the same group as science"):
    for {
      pid     <- createProgramAs(pi)
      tid     <- createTargetWithProfileAs(pi, pid)
      oid     <- createIgrins2LongSlitObservationAs(pi, pid, List(tid)*)
      _       <- runObscalcUpdate(pid, oid)
      _       <- recalculateCalibrations(pid, when, oid)
      toidOpt <- calibrationObservationFor(oid, CalibrationRole.Telluric)
      toid    =  toidOpt.get
      _       <- runObscalcUpdate(pid, toid)
      _       <- sleep >> resolveTelluricTargets
      twt     <- queryObservationWithTarget(toid)
    } yield {
      assert(twt.targetId.isDefined)
      assert(twt.targetName.isDefined)
    }

  test("Changing igrins2 to GMOS removes the group"):
    for {
      pid         <- createProgramAs(pi)
      tid         <- createTargetWithProfileAs(pi, pid)
      oid         <- createIgrins2LongSlitObservationAs(pi, pid, List(tid)*)
      _           <- runObscalcUpdate(pid, oid)
      _           <- recalculateCalibrations(pid, when, oid)
      obsBefore   <- queryObservation(oid)
      groupId     =  obsBefore.groupId.get
      // Change observation to GMOS
      _           <- updateObservationMode(oid, "gmosNorthLongSlit")
      _           <- recalculateCalibrations(pid, when, oid)
      obsAfter    <- queryObservation(oid)
      // Group should be deleted
      groupExists <- queryGroupExists(groupId)
    } yield {
      assert(obsBefore.groupId.isDefined)
      assert(obsAfter.groupId.isEmpty)
      assert(!groupExists)
    }

  test("Deleting igrins2 removes group"):
    for {
      pid         <- createProgramAs(pi)
      tid         <- createTargetWithProfileAs(pi, pid)
      oid         <- createIgrins2LongSlitObservationAs(pi, pid, List(tid)*)
      _           <- runObscalcUpdate(pid, oid)
      _           <- recalculateCalibrations(pid, when, oid)
      obsBefore   <- queryObservation(oid)
      groupId     =  obsBefore.groupId.get
      // Set observation to inactive (deleted)
      _           <- setObservationInactive(oid)
      _           <- recalculateCalibrations(pid, when, oid)
      // Group should be deleted
      groupExists <- queryGroupExists(groupId)
    } yield {
      assert(obsBefore.groupId.isDefined)
      assert(!groupExists)
    }

  private val CustomScienceOffsets = """[
    { q: { arcseconds: -2.0 }, guiding: ENABLED },
    { q: { arcseconds:  2.0 }, guiding: ENABLED },
    { q: { arcseconds:  2.0 }, guiding: ENABLED },
    { q: { arcseconds: -2.0 }, guiding: ENABLED }
  ]"""

  // (effective offset mode, effective along-slit q offsets in arcseconds) for an
  // IGRINS-2 long slit observation.
  private def queryIgrins2OffsetSettings(oid: Observation.Id): IO[(String, List[BigDecimal])] =
    query(
      serviceUser,
      s"""query {
            observation(observationId: "$oid") {
              observingMode {
                igrins2LongSlit {
                  telescopeConfigs {
                    offsetMode
                    alongSlit { q { arcseconds } }
                  }
                }
              }
            }
          }"""
    ).map: c =>
      val tc = c.hcursor.downField("observation").downField("observingMode")
        .downField("igrins2LongSlit").downField("telescopeConfigs")
      val mode = tc.downField("offsetMode").as[String].toOption.get
      val qs = tc.downField("alongSlit").as[List[Json]].toOption.orEmpty
        .flatMap(_.hcursor.downField("q").downField("arcseconds").as[BigDecimal].toOption)
      (mode, qs)

  // Whether an IGRINS-2 long slit observation has an explicit telescope configs override.
  private def queryIgrins2ExplicitTelescopeConfigs(oid: Observation.Id): IO[Boolean] =
    query(
      serviceUser,
      s"""query {
            observation(observationId: "$oid") {
              observingMode {
                igrins2LongSlit {
                  explicitTelescopeConfigs { offsetMode }
                }
              }
            }
          }"""
    ).map: c =>
      c.hcursor.downField("observation").downField("observingMode")
        .downField("igrins2LongSlit").downField("explicitTelescopeConfigs").focus.exists(!_.isNull)

  // The nod-along-slit ABBA default (lucuma-core NodAlongSlitDefaultTelescopeConfigs).
  private val Igrins2DefaultQs: List[BigDecimal] =
    List(-1.25, 1.25, 1.25, -1.25).map(BigDecimal(_))

  test("igrins2 telluric overrides custom science offsets with the NodAlongSlit defaults"):
    val customScience = List(-2.0, 2.0, 2.0, -2.0).map(BigDecimal(_))
    for {
      pid         <- createProgramAs(pi)
      tid         <- createTargetWithProfileAs(pi, pid)
      // Science has some custom offsets
      oid         <- createIgrins2LongSlitObservationAs(pi, pid, Some(CustomScienceOffsets), tid)
      _           <- runObscalcUpdate(pid, oid)
      _           <- recalculateCalibrations(pid, when, oid)
      sciSet      <- queryIgrins2OffsetSettings(oid)
      toidOpt     <- calibrationObservationFor(oid, CalibrationRole.Telluric)
      toid        =  toidOpt.get
      telSet      <- queryIgrins2OffsetSettings(toid)
      telExplicit <- queryIgrins2ExplicitTelescopeConfigs(toid)
    } yield {
      // Science keeps its custom offsets
      assertEquals(sciSet._1, "NOD_ALONG_SLIT")
      assertEquals(sciSet._2, customScience)
      // Telluric gets the default NodAlongSlit offsets, with no explicit override --
      // reverting it just falls back to this default, rather than to the science
      // pattern.
      assertEquals(telSet._1, "NOD_ALONG_SLIT")
      assertEquals(telSet._2, Igrins2DefaultQs)
      assert(!telExplicit)
    }

  private def updateIgrins2ScienceOffsets(oid: Observation.Id): IO[Unit] =
    query(
      pi,
      s"""mutation {
        updateObservations(input: {
          WHERE: { id: { EQ: "$oid" } }
          SET: {
            observingMode: {
              igrins2LongSlit: {
                explicitTelescopeConfigs: {
                  alongSlit: [
                    { q: { arcseconds: -1.0 }, guiding: ENABLED },
                    { q: { arcseconds:  1.0 }, guiding: ENABLED },
                    { q: { arcseconds:  1.0 }, guiding: ENABLED },
                    { q: { arcseconds: -1.0 }, guiding: ENABLED }
                  ]
                }
              }
            }
          }
        }) {
          observations { id }
        }
      }"""
    ).void

  test("igrins2 telluric offsets stay at defaults on sync"):
    for {
      pid     <- createProgramAs(pi)
      tid     <- createTargetWithProfileAs(pi, pid)
      oid     <- createIgrins2LongSlitObservationAs(pi, pid, Some(CustomScienceOffsets), tid)
      _       <- runObscalcUpdate(pid, oid)
      _       <- recalculateCalibrations(pid, when, oid)
      toid    <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      tel1    <- queryIgrins2OffsetSettings(toid)
      // Change the science offsets.
      _       <- updateIgrins2ScienceOffsets(oid)
      _       <- runObscalcUpdate(pid, oid)
      // This re-syncs the changes to science but offsets are ignored.
      _       <- recalculateCalibrations(pid, when, oid)
      tel2    <- queryIgrins2OffsetSettings(toid)
    } yield {
      assertEquals(tel2._1, "NOD_ALONG_SLIT")
      assertEquals(tel2._2, Igrins2DefaultQs)
    }

  test("igrins2 telluric derived from an SVC-enabled science observation reports a null svc configuration"):
    for {
      pid     <- createProgramAs(pi)
      tid     <- createTargetWithProfileAs(pi, pid)
      oid     <- createIgrins2LongSlitObservationAs(pi, pid, tid)
      _       <- enableIgrins2Svc(oid)
      _       <- runObscalcUpdate(pid, oid)
      _       <- recalculateCalibrations(pid, when, oid)
      sciNull <- queryIgrins2SvcIsNull(oid)
      toid    <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      telNull <- queryIgrins2SvcIsNull(toid)
    } yield {
      // Science keeps its SVC configuration.
      assert(!sciNull)
      // Telluric never carries one.
      assert(telNull)
    }

  test("igrins2 telluric's svc configuration stays null across repeated synchronisation"):
    for {
      pid     <- createProgramAs(pi)
      tid     <- createTargetWithProfileAs(pi, pid)
      oid     <- createIgrins2LongSlitObservationAs(pi, pid, tid)
      _       <- enableIgrins2Svc(oid)
      _       <- runObscalcUpdate(pid, oid)
      _       <- recalculateCalibrations(pid, when, oid)
      toid    <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      tel1    <- queryIgrins2SvcIsNull(toid)
      // Edit the science SVC configuration.
      _       <- enableIgrins2Svc(oid, explicitExposureSeconds = Some(BigDecimal(10)))
      _       <- runObscalcUpdate(pid, oid)
      _       <- recalculateCalibrations(pid, when, oid)
      tel2    <- queryIgrins2SvcIsNull(toid)
    } yield {
      assert(tel1)
      assert(tel2)
    }

  // (has explicit override?, effective alongSlit q offsets in arcseconds) for a
  // Flamingos2 long slit observation.
  private def queryF2TelescopeConfigs(oid: Observation.Id): IO[(Boolean, List[Double])] =
    query(
      serviceUser,
      s"""query {
            observation(observationId: "$oid") {
              observingMode {
                flamingos2LongSlit {
                  explicitTelescopeConfigs { offsetMode }
                  telescopeConfigs {
                    alongSlit { q { arcseconds } }
                  }
                }
              }
            }
          }"""
    ).map: c =>
      val ls = c.hcursor.downField("observation").downField("observingMode").downField("flamingos2LongSlit")
      val hasExplicit = ls.downField("explicitTelescopeConfigs").focus.exists(j => !j.isNull)
      val qs = ls.downField("telescopeConfigs").downField("alongSlit").as[List[Json]].toOption.getOrElse(Nil)
        .flatMap(_.hcursor.downField("q").downField("arcseconds").as[Double].toOption)
      (hasExplicit, qs)

  test("f2 science resolves to NodAlongSlit and its telluric to the Telluric offsets"):
    for {
      pid     <- createProgramAs(pi)
      tid     <- createTargetWithProfileAs(pi, pid)
      oid     <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _       <- runObscalcUpdate(pid, oid)
      _       <- recalculateCalibrations(pid, when, oid)
      sci     <- queryF2TelescopeConfigs(oid)
      toidOpt <- calibrationObservationFor(oid, CalibrationRole.Telluric)
      toid    = toidOpt.get
      tel     <- queryF2TelescopeConfigs(toid)
    } yield {
      val nodAlongSlitQs = List(10.0, -10.0, -10.0, 10.0)
      val telluricQs     = List(15.0, -15.0, -15.0, 15.0)
      // Science has no explicit override, resolving to the default NodAlongSlit pattern.
      assertEquals(sci, (false, nodAlongSlitQs))
      // The telluric calibration also resolves to the Telluric pattern (override cleared).
      assertEquals(tel, (false, telluricQs))
    }

  // GNIRS along-slit q offsets (arcseconds) for the effective, default and explicit
  // telescope configs (explicit is None when there is no override).
  private def queryGnirsSlitTelescopeConfigs(
    oid: Observation.Id
  ): IO[(List[BigDecimal], List[BigDecimal], Option[List[BigDecimal]])] =
    query(
      user  = pi,
      query = s"""
        query {
          observation(observationId: "$oid") {
            observingMode {
              gnirsSpectroscopy {
                slit {
                  telescopeConfigs { alongSlit { q { arcseconds } } }
                  defaultTelescopeConfigs { alongSlit { q { arcseconds } } }
                  explicitTelescopeConfigs { alongSlit { q { arcseconds } } }
                }
              }
            }
          }
        }"""
    ).map: c =>
      val slit =
        c.hcursor
          .downField("observation").downField("observingMode").downField("gnirsSpectroscopy")
          .downField("slit")

      def alongSlitQs(field: String): List[BigDecimal] =
        slit.downField(field).downField("alongSlit").as[List[Json]].toOption.orEmpty
          .flatMap(_.hcursor.downField("q").downField("arcseconds").as[BigDecimal].toOption)

      val explicit =
        if slit.downField("explicitTelescopeConfigs").focus.exists(_.isNull) then None
        else Some(alongSlitQs("explicitTelescopeConfigs"))

      (alongSlitQs("telescopeConfigs"), alongSlitQs("defaultTelescopeConfigs"), explicit)

  test("gnirs observation is placed in a obs calibration system group"):
    for {
      pid  <- createProgramAs(pi)
      tid  <- createTargetWithProfileAs(pi, pid)
      oid  <- createGnirsLongSlitObservationAs(pi, pid, tid)
      _    <- runObscalcUpdate(pid, oid)
      _    <- recalculateCalibrations(pid, when, oid)
      obs  <- queryObservation(oid)
      grp  <- obs.groupId.traverse(queryGroup)
    } yield {
      assert(obs.groupId.isDefined)
      assert(grp.exists(_.system))
      assert(grp.exists(_.calibrationRoles.contains(CalibrationRole.Telluric)))
    }

  test("gnirs telluric observation is created and gets a real target"):
    for {
      pid     <- createProgramAs(pi)
      tid     <- createTargetWithProfileAs(pi, pid)
      oid     <- createGnirsLongSlitObservationAs(pi, pid, tid)
      _       <- runObscalcUpdate(pid, oid)
      _       <- recalculateCalibrations(pid, when, oid)
      toidOpt <- calibrationObservationFor(oid, CalibrationRole.Telluric)
      toid    =  toidOpt.get
      _       <- runObscalcUpdate(pid, toid)
      _       <- sleep >> resolveTelluricTargets
      twt     <- queryObservationWithTarget(toid)
    } yield {
      assert(twt.targetId.isDefined)
      assert(twt.targetName.isDefined)
    }

  test("gnirs telluric is created with config-dependent telluric offsets"):
    for {
      pid                      <- createProgramAs(pi)
      tid                      <- createTargetWithProfileAs(pi, pid)
      // Short camera (SHORT_BLUE), long slit (MIRROR), ORDER3 (< 2.5 µm).
      oid                      <- createGnirsLongSlitObservationAs(pi, pid, tid)
      _                        <- runObscalcUpdate(pid, oid)
      _                        <- recalculateCalibrations(pid, when, oid)
      (sciEff, sciDef, sciExp) <- queryGnirsSlitTelescopeConfigs(oid)
      toidOpt                  <- calibrationObservationFor(oid, CalibrationRole.Telluric)
      toid                     =  toidOpt.get
      (telEff, telDef, telExp) <- queryGnirsSlitTelescopeConfigs(toid)
    } yield {
      // Science uses the standard short-camera offsets, with no explicit override...
      assertEquals(sciEff, List[BigDecimal](2, -4, -4, 2))
      assertEquals(sciDef, List[BigDecimal](2, -4, -4, 2))
      assertEquals(sciExp, None)
      // ...and the telluric's default is the corresponding telluric offsets, also
      // with no explicit override -- reverting it just falls back to this default,
      // rather than to the science pattern.
      assertEquals(telEff, List[BigDecimal](-2, 4, 4, -2))
      assertEquals(telDef, List[BigDecimal](-2, 4, 4, -2))
      assertEquals(telExp, None)
    }

  // Seed the SmartGcal flat & arc for the SXD science config used by the
  // cross-dispersed test (the shared support only seeds the D111/Mirror key).
  private def seedGnirsXdSmartGcal: IO[Unit] =
    val key = Gnirs.TableKey(
      GnirsPixelScale.PixelScale_0_15,
      GnirsGrating.D32.some,
      GnirsPrism.Sxd.some,
      BoundedInterval.unsafeOpenUpper(
        Wavelength.fromIntNanometers(900).get,
        Wavelength.fromIntNanometers(2560).get
      ),
      GnirsFpu.Spectroscopy.Slit(GnirsFpuSlit.LongSlit_0_30),
      GnirsWellDepth.Shallow
    )
    // The daytime pinhole flat looks up the same config but with the pinhole
    // FPU (Pinhole3 for the 0.15"/pix short camera).
    val pinholeKey = key.copy(fpu = GnirsFpu.Other(GnirsFpuOther.Pinhole3))
    // A short pinhole exposure, like most of the real ones: below the minimum
    // of the faint read modes, so it is only valid in Bright (or Very bright).
    val pinholeFlat = gnirsSmartFlat.copy(
      instrumentConfig = LegacyInstrumentConfig(TimeSpan.unsafeFromMicroseconds(5_000_000L), PosInt.unsafeFrom(2))
    )
    val rows = List(
      Gnirs.TableRow(PosLong.unsafeFrom(1), key, gnirsSmartFlat),
      Gnirs.TableRow(PosLong.unsafeFrom(1), key, gnirsSmartArc),
      Gnirs.TableRow(PosLong.unsafeFrom(1), pinholeKey, pinholeFlat)
    )
    // The test DB is shared across the suite, so seed only once (multiple XD
    // tests call this; the gcal ids would otherwise collide).
    val alreadySeeded: IO[Boolean] =
      import skunk.syntax.all.*
      import skunk.codec.boolean.bool
      withSession: s =>
        s.unique(
          sql"SELECT count(*) > 0 FROM t_smart_gnirs WHERE c_cross_dispersed = 'Sxd' AND c_disperser = 'D32' AND c_fpu_slit = 'LongSlit_0_30'".query(bool)
        )
    alreadySeeded.flatMap: seeded =>
      if seeded then IO.unit
      else
        withServices(pi): services =>
          services.transactionally:
            rows.zipWithIndex.traverse_ : (r, i) =>
              Services.asSuperUser:
                services.smartGcalService.insertGnirs(100 + i, r)

  // A cross-dispersed GNIRS observation (SXD prism).
  private val atomShapeQuery: String =
    """
      description
      observeClass
      steps {
        stepConfig { stepType }
        observeClass
      }
    """

  private def createGnirsXdObservationAs(
    user: User,
    pid:  Program.Id,
    tid:  Target.Id,
    // Repeat an entry to exercise the multi-wavelength titles; one flat is still
    // generated per *distinct* wavelength.
    wavelengthsNm: List[Int] = List(1650),
    explicitReadMode: Option[String] = None
  ): IO[Observation.Id] =
    query(
      user = user,
      query = s"""
        mutation {
          createObservation(input: {
            programId: ${pid.asJson},
            SET: {
              targetEnvironment: { asterism: ${List(tid).asJson} }
              scienceRequirements: ${scienceRequirementsObject(ObservingModeType.GnirsLongSlit)}
              observingMode: {
                gnirsSpectroscopy: {
                  grating: D32
                  prism: SXD
                  camera: SHORT_BLUE
                  slit: { fpu: LONG_SLIT_0_30 }
                  filter: ORDER3
                  centralWavelengths: [
                    ${wavelengthsNm
                        .map(nm => s"{ centralWavelength: { nanometers: $nm } exposureTimeMode: { timeAndCount: { time: { seconds: 30.0 } count: 3 at: { nanometers: $nm } } } ${explicitReadMode.fold("")(m => s"explicitReadMode: $m")} }")
                        .mkString("\n")}
                  ]
                }
              }
              constraintSet: { imageQuality: POINT_EIGHT }
            }
          }) { observation { id } }
        }
      """
    ).map(_.hcursor.downFields("createObservation", "observation", "id").require[Observation.Id])

  // One wavelength on a requested S/N, the other on time and count.
  private def createGnirsMixedEtmObservationAs(
    user: User,
    pid:  Program.Id,
    tid:  Target.Id
  ): IO[Observation.Id] =
    query(
      user = user,
      query = s"""
        mutation {
          createObservation(input: {
            programId: ${pid.asJson},
            SET: {
              targetEnvironment: { asterism: ${List(tid).asJson} }
              scienceRequirements: ${scienceRequirementsObject(ObservingModeType.GnirsLongSlit)}
              observingMode: {
                gnirsSpectroscopy: {
                  grating: D32
                  prism: SXD
                  camera: SHORT_BLUE
                  slit: { fpu: LONG_SLIT_0_30 }
                  filter: ORDER3
                  centralWavelengths: [
                    { centralWavelength: { nanometers: 1600 }
                      exposureTimeMode: { timeAndCount: { time: { seconds: 60.0 } count: 8 at: { nanometers: 1600 } } } }
                    { centralWavelength: { nanometers: 1650 }
                      exposureTimeMode: { signalToNoise: { value: 100 at: { nanometers: 1650 } } } }
                  ]
                }
              }
              constraintSet: { imageQuality: POINT_EIGHT }
            }
          }) { observation { id } }
        }
      """
    ).map(_.hcursor.downFields("createObservation", "observation", "id").require[Observation.Id])

  private def createGnirsShallowSnObservationAs(
    user: User,
    pid:  Program.Id,
    tid:  Target.Id
  ): IO[Observation.Id] =
    query(
      user = user,
      query = s"""
        mutation {
          createObservation(input: {
            programId: ${pid.asJson},
            SET: {
              targetEnvironment: { asterism: ${List(tid).asJson} }
              scienceRequirements: ${scienceRequirementsObject(ObservingModeType.GnirsLongSlit)}
              observingMode: {
                gnirsSpectroscopy: {
                  grating: D32
                  prism: SXD
                  camera: SHORT_BLUE
                  slit: { fpu: LONG_SLIT_0_30 }
                  filter: ORDER3
                  centralWavelengths: [
                    { centralWavelength: { nanometers: 1650 }
                      exposureTimeMode: { signalToNoise: { value: 10 at: { nanometers: 1650 } } } }
                  ]
                }
              }
              constraintSet: { imageQuality: POINT_EIGHT }
            }
          }) { observation { id } }
        }
      """
    ).map(_.hcursor.downFields("createObservation", "observation", "id").require[Observation.Id])

  // 1650 twice, expressed differently, then 1600: collapsing leaves an index gap.
  private def createGnirsRepeatedWavelengthObservationAs(
    user: User,
    pid:  Program.Id,
    tid:  Target.Id
  ): IO[Observation.Id] =
    query(
      user = user,
      query = s"""
        mutation {
          createObservation(input: {
            programId: ${pid.asJson},
            SET: {
              targetEnvironment: { asterism: ${List(tid).asJson} }
              scienceRequirements: ${scienceRequirementsObject(ObservingModeType.GnirsLongSlit)}
              observingMode: {
                gnirsSpectroscopy: {
                  grating: D32
                  prism: SXD
                  camera: SHORT_BLUE
                  slit: { fpu: LONG_SLIT_0_30 }
                  filter: ORDER3
                  centralWavelengths: [
                    { centralWavelength: { nanometers: 1650 }
                      exposureTimeMode: { signalToNoise: { value: 40 at: { nanometers: 1640 } } } }
                    { centralWavelength: { nanometers: 1650 }
                      coadds: 4
                      exposureTimeMode: { timeAndCount: { time: { seconds: 30.0 } count: 3 at: { nanometers: 1660 } } } }
                    { centralWavelength: { nanometers: 1600 }
                      exposureTimeMode: { timeAndCount: { time: { seconds: 30.0 } count: 3 at: { nanometers: 1600 } } } }
                  ]
                }
              }
              constraintSet: { imageQuality: POINT_EIGHT }
            }
          }) { observation { id } }
        }
      """
    ).map(_.hcursor.downFields("createObservation", "observation", "id").require[Observation.Id])

  private def setGnirsCentralWavelengths(oid: Observation.Id, entries: String): IO[Unit] =
    query(
      pi,
      s"""mutation {
        updateObservations(input: {
          SET: {
            observingMode: {
              gnirsSpectroscopy: {
                centralWavelengths: [ $entries ]
              }
            }
          }
          WHERE: { id: { EQ: "$oid" } }
        }) {
          observations { id }
        }
      }"""
    ).void

  // (version, index, central wavelength nm, coadds, science S/N, S/N at nm) per row.
  private def gnirsWavelengthRows(oid: Observation.Id): IO[List[(String, Int, Int, Int, Int, Int)]] =
    import skunk.codec.all.{int4, text}
    withSession: s =>
      s.execute(
        sql"""SELECT g.c_version::text,
                     g.c_index::int4,
                     (g.c_central_wavelength / 1000)::int4,
                     g.c_coadds,
                     e.c_signal_to_noise,
                     (e.c_signal_to_noise_at / 1000)::int4
                FROM t_gnirs_central_wavelength_config g
                JOIN t_exposure_time_mode e ON e.c_exposure_time_mode_id = g.c_exposure_time_mode_id
               WHERE g.c_observation_id = $observation_id
               ORDER BY g.c_version, g.c_index"""
          .query(text *: int4 *: int4 *: int4 *: lucuma.odb.util.Codecs.signal_to_noise *: int4)
      )(oid).map(_.map((v, i, w, c, sn, at) => (v, i, w, c, sn.toBigDecimal.toInt, at)))

  test("gnirs cross-dispersed observation gets a daytime pinhole flat in the obs calibration group"):
    for {
      pid    <- createProgramAs(pi)
      tid    <- createTargetWithProfileAs(pi, pid)
      _      <- seedGnirsXdSmartGcal
      oid    <- createGnirsXdObservationAs(pi, pid, tid)
      _      <- runObscalcUpdate(pid, oid)
      _      <- recalculateCalibrations(pid, when, oid)
      pinOpt <- calibrationObservationFor(oid, CalibrationRole.DaytimePinhole)
      telOpt <- calibrationObservationFor(oid, CalibrationRole.Telluric)
      sciObs <- queryObservation(oid)
      pinObs <- pinOpt.traverse(queryObservation)
      grp    <- sciObs.groupId.traverse(queryGroup)
    } yield {
      assert(telOpt.isDefined, "expected a telluric calibration")
      assert(pinOpt.isDefined, "expected a daytime pinhole calibration")
      // Both calibrations live in the science observation's per-observation
      // calibration system group, whose roles reflect what it holds.
      assert(grp.exists(_.system))
      assert(grp.exists(g => g.calibrationRoles.contains(CalibrationRole.Telluric) &&
                             g.calibrationRoles.contains(CalibrationRole.DaytimePinhole)))
      assertEquals(pinObs.flatMap(_.groupId), sciObs.groupId)
    }

  test("daytime pinhole flat generates a sequence without a target or ITC"):
    // The pinhole calibration has no asterism; generation must not require a
    // target or call the ITC.  Its sequence is a single smart day flat.
    for {
      pid    <- createProgramAs(pi)
      tid    <- createTargetWithProfileAs(pi, pid)
      _      <- seedGnirsXdSmartGcal
      oid    <- createGnirsXdObservationAs(pi, pid, tid)
      _      <- runObscalcUpdate(pid, oid)
      _      <- recalculateCalibrations(pid, when, oid)
      pinOid <- calibrationObservationFor(oid, CalibrationRole.DaytimePinhole).map(_.get)
      _      <- expect(
                  user     = pi,
                  query    = executionConfigQuery(pinOid, "gnirs", "science", atomShapeQuery, None),
                  expected =
                    Json.obj(
                      "executionConfig" -> Json.obj(
                        "gnirs" -> Json.obj(
                          "science" -> Json.obj(
                            "nextAtom" -> Json.obj(
                              "description"  -> "Daytime Calibration".asJson,
                              "observeClass" -> "DAY_CAL".asJson,
                              "steps"        -> Json.arr(
                                Json.obj(
                                  "stepConfig"   -> Json.obj("stepType" -> "GCAL".asJson),
                                  "observeClass" -> "DAY_CAL".asJson
                                )
                              )
                            ),
                            "possibleFuture" -> Json.arr(),
                            "hasMore"        -> false.asJson
                          )
                        )
                      )
                    ).asRight
                )
    } yield ()

  test("daytime pinhole flat takes its read mode from its exposure, not the science read mode"):
    // The pinhole calibration inherits the science observation's explicit read
    // mode, but like the other GNIRS calibrations its flat picks the read mode
    // from its SmartGcal exposure (5 s, so Bright).  Inheriting Very faint would
    // put the flat below that read mode's 18 s minimum, an exposure the
    // instrument can't take.
    for {
      pid    <- createProgramAs(pi)
      tid    <- createTargetWithProfileAs(pi, pid)
      _      <- seedGnirsXdSmartGcal
      oid    <- createGnirsXdObservationAs(pi, pid, tid, explicitReadMode = "VERY_FAINT".some)
      _      <- runObscalcUpdate(pid, oid)
      _      <- recalculateCalibrations(pid, when, oid)
      pinOid <- calibrationObservationFor(oid, CalibrationRole.DaytimePinhole).map(_.get)
      _      <- runObscalcUpdate(pid, pinOid)
      _      <- expect(
                  user     = pi,
                  query    = executionConfigQuery(
                               pinOid,
                               "gnirs",
                               "science",
                               "steps { instrumentConfig { readMode exposure { seconds } } }",
                               None
                             ),
                  expected =
                    Json.obj(
                      "executionConfig" -> Json.obj(
                        "gnirs" -> Json.obj(
                          "science" -> Json.obj(
                            "nextAtom" -> Json.obj(
                              "steps" -> Json.arr(
                                Json.obj(
                                  "instrumentConfig" -> Json.obj(
                                    "readMode" -> "BRIGHT".asJson,
                                    "exposure" -> Json.obj("seconds" -> BigDecimal("5.000000").asJson)
                                  )
                                )
                              )
                            ),
                            "possibleFuture" -> Json.arr(),
                            "hasMore"        -> false.asJson
                          )
                        )
                      )
                    ).asRight
                )
      // So the pinhole's digest reports no exposure time violations.
      _      <- expect(
                  user     = pi,
                  query    = s"""
                    query {
                      observation(observationId: ${pinOid.asJson}) {
                        execution {
                          digest {
                            value {
                              science { stepViolations { code message } }
                            }
                          }
                        }
                      }
                    }
                  """,
                  expected =
                    Json.obj(
                      "observation" -> Json.obj(
                        "execution" -> Json.obj(
                          "digest" -> Json.obj(
                            "value" -> Json.obj(
                              "science" -> Json.obj("stepViolations" -> Json.arr())
                            )
                          )
                        )
                      )
                    ).asRight
                )
    } yield ()

  test("gnirs XD daytime pinhole flats one distinct wavelength once when the science list repeats it"):
    // One pinhole flat per distinct wavelength: [1650, 1650] gives a single flat in the single atom.
    for {
      pid    <- createProgramAs(pi)
      tid    <- createTargetWithProfileAs(pi, pid)
      _      <- seedGnirsXdSmartGcal
      oid    <- createGnirsXdObservationAs(pi, pid, tid, wavelengthsNm = List(1650, 1650))
      _      <- runObscalcUpdate(pid, oid)
      _      <- recalculateCalibrations(pid, when, oid)
      pinOid <- calibrationObservationFor(oid, CalibrationRole.DaytimePinhole).map(_.get)
      _      <- expect(
                  user     = pi,
                  query    = executionConfigQuery(pinOid, "gnirs", "science", atomShapeQuery, None),
                  expected =
                    Json.obj(
                      "executionConfig" -> Json.obj(
                        "gnirs" -> Json.obj(
                          "science" -> Json.obj(
                            "nextAtom" -> Json.obj(
                              "description"  -> "Daytime Calibration".asJson,
                              "observeClass" -> "DAY_CAL".asJson,
                              "steps"        -> Json.arr(
                                Json.obj(
                                  "stepConfig"   -> Json.obj("stepType" -> "GCAL".asJson),
                                  "observeClass" -> "DAY_CAL".asJson
                                )
                              )
                            ),
                            "possibleFuture" -> Json.arr(),
                            "hasMore"        -> false.asJson
                          )
                        )
                      )
                    ).asRight
                )
    } yield ()

  test("non-cross-dispersed gnirs observation gets no daytime pinhole flat"):
    for {
      pid    <- createProgramAs(pi)
      tid    <- createTargetWithProfileAs(pi, pid)
      oid    <- createGnirsLongSlitObservationAs(pi, pid, tid) // MIRROR prism
      _      <- runObscalcUpdate(pid, oid)
      _      <- recalculateCalibrations(pid, when, oid)
      pinOpt <- calibrationObservationFor(oid, CalibrationRole.DaytimePinhole)
    } yield assert(pinOpt.isEmpty, "expected no daytime pinhole for a non-cross-dispersed config")

  // The daytime pinhole flat reacts like the telluric: when the science obs is
  // deleted, the pinhole (and the calibration group) are removed too.
  test("gnirs cross-dispersed calibrations and group are removed when the science observation is deleted"):
    for {
      pid         <- createProgramAs(pi)
      tid         <- createTargetWithProfileAs(pi, pid)
      _           <- seedGnirsXdSmartGcal
      oid         <- createGnirsXdObservationAs(pi, pid, tid)
      _           <- runObscalcUpdate(pid, oid)
      _           <- recalculateCalibrations(pid, when, oid)
      pinOid      <- calibrationObservationFor(oid, CalibrationRole.DaytimePinhole).map(_.get)
      telOid      <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      groupId     <- queryObservation(oid).map(_.groupId.get)
      _           <- setObservationInactive(oid)
      _           <- recalculateCalibrations(pid, when, oid)
      groupExists <- queryGroupExists(groupId)
      pinExists   <- queryObservationExists(pinOid)
      telExists   <- queryObservationExists(telOid)
    } yield {
      assert(!groupExists, "obs calibration group should be deleted")
      assert(!pinExists,   "daytime pinhole should be deleted")
      assert(!telExists,   "telluric should be deleted")
    }

  // --- Telluric decline / reinstate ---

  // Reads c_workflow_user_state directly
  private def obsUserStateTag(oid: Observation.Id): IO[Option[String]] =
    session.use(
      _.option(sql"""
        SELECT c_workflow_user_state::text
        FROM t_observation
        WHERE c_observation_id = ${observation_id}
      """.query(skunk.codec.all.text.opt))(oid)
    ).map(_.flatten)

  private def attemptSetObservationWorkflowState(
    user: User, oid: Observation.Id, state: ObservationWorkflowState
  ): IO[Either[Throwable, ObservationWorkflowState]] =
    setObservationWorkflowState(user, oid, state).attempt

  // Bypasses workflow validation to place an observation in a given user state;
  // used to put a science observation in `Ready` so its telluric inherits it.
  private def forceObsUserState(oid: Observation.Id, us: Option[lucuma.odb.service.ObservationWorkflowService.UserState]): IO[Unit] =
    session.use(_.execute(sql"""
      UPDATE t_observation
      SET c_workflow_user_state = ${user_state.opt}
      WHERE c_observation_id = ${observation_id}
    """.command)(us, oid)).void

  test("A telluric can be declined and reinstated while its science obs is Defined"):
    for
      pid      <- createProgramAs(pi)
      tid      <- createTargetWithProfileAs(pi, pid)
      oid      <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _        <- runObscalcUpdate(pid, oid)
      _        <- recalculateCalibrations(pid, when, oid)
      telluric <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      before   <- obsUserStateTag(telluric)
      s1       <- setObservationWorkflowState(pi, telluric, ObservationWorkflowState.Inactive)
      u1       <- obsUserStateTag(telluric)
      sci      <- obsUserStateTag(oid)
      s2       <- setObservationWorkflowState(pi, telluric, ObservationWorkflowState.Defined)
      u2       <- obsUserStateTag(telluric)
    yield
      assertEquals(before, None)
      assertEquals(s1, ObservationWorkflowState.Inactive)
      assertEquals(u1, Some("inactive"))
      assertEquals(sci, None)             // declining the telluric leaves its science obs untouched
      assertEquals(s2, ObservationWorkflowState.Defined)
      assertEquals(u2, None)              // reinstate clears the override

  test("Reinstating a declined telluric to Ready clears the override rather than pinning it"):
    for
      pid      <- createProgramAs(pi)
      tid      <- createTargetWithProfileAs(pi, pid)
      oid      <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _        <- runObscalcUpdate(pid, oid)
      _        <- recalculateCalibrations(pid, when, oid)
      telluric <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      // Put the science obs in Ready so the telluric inherits it.
      _        <- forceObsUserState(oid, Some(ObservationWorkflowState.Ready))
      s1       <- setObservationWorkflowState(pi, telluric, ObservationWorkflowState.Inactive)
      u1       <- obsUserStateTag(telluric)
      s2       <- setObservationWorkflowState(pi, telluric, ObservationWorkflowState.Ready)
      u2       <- obsUserStateTag(telluric)
    yield
      assertEquals(s1, ObservationWorkflowState.Inactive)
      assertEquals(u1, Some("inactive"))
      assertEquals(s2, ObservationWorkflowState.Ready)
      assertEquals(u2, None)

  test("Only tellurics can be declined, not daytime pinholes"):
    for
      pid    <- createProgramAs(pi)
      tid    <- createTargetWithProfileAs(pi, pid)
      _      <- seedGnirsXdSmartGcal
      oid    <- createGnirsXdObservationAs(pi, pid, tid)
      _      <- runObscalcUpdate(pid, oid)
      _      <- recalculateCalibrations(pid, when, oid)
      pinOid <- calibrationObservationFor(oid, CalibrationRole.DaytimePinhole).map(_.get)
      result <- attemptSetObservationWorkflowState(pi, pinOid, ObservationWorkflowState.Inactive)
    yield
      assert(result.isLeft, "a daytime pinhole must not be declinable")

  // (mode, fpu, effective, default, explicit) for a Flamingos 2 long slit
  // observation's along-slit q offsets (microarcseconds); explicit is None when
  // there is no override.
  private def longSlitTelluric(
    oid: Observation.Id
  ): IO[(String, Flamingos2Fpu, List[Long], List[Long], Option[List[Long]])] =
    query(
      user = pi,
      query = s"""
        query {
          observation(observationId: "$oid") {
            observingMode {
              mode
              flamingos2LongSlit {
                fpu
                telescopeConfigs { alongSlit { q { microarcseconds } } }
                defaultTelescopeConfigs { alongSlit { q { microarcseconds } } }
                explicitTelescopeConfigs { alongSlit { q { microarcseconds } } }
              }
            }
          }
        }
      """
    ).map: json =>
      val mode = json.hcursor.downFields("observation", "observingMode").downField("mode").as[String].toOption.get
      val ls   = json.hcursor.downFields("observation", "observingMode", "flamingos2LongSlit")
      val fpu  = ls.downField("fpu").as[Flamingos2Fpu].toOption.get

      def qs(field: String): List[Long] =
        ls.downFields(field, "alongSlit").as[List[Json]].toOption.orEmpty
          .flatMap(_.hcursor.downFields("q", "microarcseconds").as[Long].toOption)

      val explicit =
        if ls.downField("explicitTelescopeConfigs").focus.exists(_.isNull) then None
        else Some(qs("explicitTelescopeConfigs"))

      (mode, fpu, qs("telescopeConfigs"), qs("defaultTelescopeConfigs"), explicit)

  test("the F2 MOS telluric is a long slit observation on the equivalent FPU"):
    for
      pid      <- createProgramAs(pi)
      tid      <- createTargetWithProfileAs(pi, pid)
      oid      <- createFlamingos2MosObservationAs(pi, pid, List(tid))
      _        <- runObscalcUpdate(pid, oid)
      _        <- recalculateCalibrations(pid, when, oid)
      telluric <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      result   <- longSlitTelluric(telluric)
    yield
      val (mode, fpu, qs, defaultQs, explicitQs) = result
      // CUSTOM_WIDTH_2_PIX maps 1:1 onto LONG_SLIT_2.
      assertEquals(mode, "FLAMINGOS_2_LONG_SLIT")
      assertEquals(fpu, Flamingos2Fpu.LongSlit2)
      val mosTelluricQs = List(60L, 40L, 20L, -20L, -40L, -60L).map(_ * 1_000_000L)
      assertEquals(qs, mosTelluricQs)
      // The MOS telluric nod pattern is the default, so there is no explicit
      // override to revert -- reverting it just falls back to this same default.
      assertEquals(defaultQs, mosTelluricQs)
      assertEquals(explicitQs, None)

  private def updateFlamingos2MosSlitWidth(oid: Observation.Id, slitWidth: String): IO[Unit] =
    query(
      pi,
      s"""mutation {
        updateObservations(input: {
          WHERE: { id: { EQ: "$oid" } }
          SET: { observingMode: { flamingos2Mos: { customMask: { slitWidth: $slitWidth } } } }
        }) {
          observations { id }
        }
      }"""
    ).void

  private def switchToFlamingos2LongSlit(oid: Observation.Id): IO[Unit] =
    query(
      pi,
      s"""mutation {
        updateObservations(input: {
          WHERE: { id: { EQ: "$oid" } }
          SET: {
            observingMode: {
              flamingos2LongSlit: { disperser: R1200_JH, filter: JH, fpu: LONG_SLIT_1 }
            }
          }
        }) {
          observations { id }
        }
      }"""
    ).void

  test("changing the MOS slit width syncs the telluric's equivalent FPU"):
    for
      pid  <- createProgramAs(pi)
      tid  <- createTargetWithProfileAs(pi, pid)
      oid  <- createFlamingos2MosObservationAs(pi, pid, List(tid))
      _    <- runObscalcUpdate(pid, oid)
      _    <- recalculateCalibrations(pid, when, oid)
      toid <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      fpu1 <- queryObservationFpu(toid)
      // 1 pix, not 4: the suite only seeds smart gcal for LongSlit1 and LongSlit2,
      // and without a mapping the science sequence -- and so the telluric -- is gone.
      _    <- updateFlamingos2MosSlitWidth(oid, "CUSTOM_WIDTH_1_PIX")
      _    <- runObscalcUpdate(pid, oid)
      _    <- sleep >> recalculateCalibrations(pid, when, oid)
      toid2 <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      fpu2 <- queryObservationFpu(toid2)
    yield
      assertEquals(fpu1, Flamingos2Fpu.LongSlit2.some)
      assertEquals(fpu2, Flamingos2Fpu.LongSlit1.some)

  test("switching the science off MOS drops the MOS telluric nod pattern"):
    for
      pid  <- createProgramAs(pi)
      tid  <- createTargetWithProfileAs(pi, pid)
      oid  <- createFlamingos2MosObservationAs(pi, pid, List(tid))
      _    <- runObscalcUpdate(pid, oid)
      _    <- recalculateCalibrations(pid, when, oid)
      toid <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      mos  <- longSlitTelluric(toid)
      _    <- switchToFlamingos2LongSlit(oid)
      _    <- runObscalcUpdate(pid, oid)
      _    <- sleep >> recalculateCalibrations(pid, when, oid)
      toid2 <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      ls   <- longSlitTelluric(toid2)
    yield
      val mosTelluricQs = List(60L, 40L, 20L, -20L, -40L, -60L).map(_ * 1_000_000L)
      val longSlitQs    = List(15L, -15L, -15L, 15L).map(_ * 1_000_000L)
      // Neither row ever gets an explicit override: both fall back to the row's
      // own default, MOS-derived or plain long slit.
      assertEquals(mos._3, mosTelluricQs)
      assertEquals(mos._4, mosTelluricQs)
      assertEquals(mos._5, None)
      // No stale MOS marker: the telluric falls back to the long slit nod pattern.
      assertEquals(ls._3, longSlitQs)
      assertEquals(ls._4, longSlitQs)
      assertEquals(ls._5, None)

  private def setTelluricType(oid: Observation.Id, modeField: String, tag: String): IO[Unit] =
    query(
      pi,
      s"""mutation {
        updateObservations(input: {
          WHERE: { id: { EQ: "$oid" } }
          SET: { observingMode: { $modeField: { telluricType: { tag: $tag } } } }
        }) {
          observations { id }
        }
      }"""
    ).void

  test("telluricType NO_TELLURIC prevents telluric generation"):
    for
      pid <- createProgramAs(pi)
      tid <- createTargetWithProfileAs(pi, pid)
      oid <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _   <- setTelluricType(oid, "flamingos2LongSlit", "NO_TELLURIC")
      _   <- runObscalcUpdate(pid, oid)
      _   <- recalculateCalibrations(pid, when, oid)
      obs <- queryObservation(oid)
    yield assertEquals(obs.groupId, None)

  test("setting telluricType NO_TELLURIC removes the telluric obs and group"):
    for
      pid          <- createProgramAs(pi)
      tid          <- createTargetWithProfileAs(pi, pid)
      oid          <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _            <- runObscalcUpdate(pid, oid)
      _            <- recalculateCalibrations(pid, when, oid)
      groupId      <- queryObservation(oid).map(_.groupId.get)
      telluricOid  <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      _            <- setTelluricType(oid, "flamingos2LongSlit", "NO_TELLURIC")
      _            <- recalculateCalibrations(pid, when, oid)
      groupExists  <- queryGroupExists(groupId)
      telExists    <- queryObservationExists(telluricOid)
      obsOff       <- queryObservation(oid)
      _            <- setTelluricType(oid, "flamingos2LongSlit", "HOT")
      _            <- recalculateCalibrations(pid, when, oid)
      obsOn        <- queryObservation(oid)
      telluricOid2 <- calibrationObservationFor(oid, CalibrationRole.Telluric)
    yield
      assert(!groupExists, "obs calibration group should be deleted")
      assert(!telExists,   "telluric should be deleted")
      assertEquals(obsOff.groupId, None)
      assert(obsOn.groupId.isDefined, "obs calibration group should be recreated")
      assert(telluricOid2.isDefined,  "telluric should be recreated")

  private def queryF2TelluricTag(oid: Observation.Id): IO[String] =
    query(
      pi,
      s"""query {
        observation(observationId: "$oid") {
          observingMode { flamingos2LongSlit { telluricType { tag } } }
        }
      }"""
    ).map: json =>
      json.hcursor
        .downFields("observation", "observingMode", "flamingos2LongSlit", "telluricType", "tag")
        .require[String]

  test("a spent telluric keeps the telluric type it was observed with"):
    for
      pid        <- createProgramAs(pi)
      tid        <- createTargetWithProfileAs(pi, pid)
      oid        <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _          <- runObscalcUpdate(pid, oid)
      _          <- recalculateCalibrations(pid, when, oid)
      _          <- sleep >> resolveTelluricTargets
      spent      <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      _          <- recordVisitAs(serviceUser, spent)
      _          <- declareExecutionComplete(spent)
      _          <- setTelluricType(oid, "flamingos2LongSlit", "A0V")
      (added, _) <- recalculateCalibrations(pid, when, oid)
      spentTag   <- queryF2TelluricTag(spent)
      freshTags  <- added.traverse(queryF2TelluricTag)
    yield
      assertEquals(spentTag, "HOT")
      assertEquals(added.size, 1)
      assertEquals(freshTags, List("A0V"))

  test("telluric with a visit is preserved when telluricType becomes NO_TELLURIC"):
    for
      pid         <- createProgramAs(pi)
      tid         <- createTargetWithProfileAs(pi, pid)
      oid         <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _           <- runObscalcUpdate(pid, oid)
      _           <- recalculateCalibrations(pid, when, oid)
      _           <- sleep >> resolveTelluricTargets
      groupId     <- queryObservation(oid).map(_.groupId.get)
      telluricOid <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      _           <- recordVisitAs(serviceUser, telluricOid)
      _           <- setTelluricType(oid, "flamingos2LongSlit", "NO_TELLURIC")
      _           <- recalculateCalibrations(pid, when, oid)
      groupExists <- queryGroupExists(groupId)
      telExists   <- queryObservationExists(telluricOid)
    yield
      assert(telExists,   "an executing telluric must survive telluricType NO_TELLURIC")
      assert(groupExists, "a group holding a preserved telluric must survive")

  test("gnirs cross-dispersed with telluricType NO_TELLURIC keeps the daytime pinhole"):
    for
      pid         <- createProgramAs(pi)
      tid         <- createTargetWithProfileAs(pi, pid)
      _           <- seedGnirsXdSmartGcal
      oid         <- createGnirsXdObservationAs(pi, pid, tid)
      _           <- runObscalcUpdate(pid, oid)
      _           <- recalculateCalibrations(pid, when, oid)
      groupId     <- queryObservation(oid).map(_.groupId.get)
      telluricOid <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      pinholeOid  <- calibrationObservationFor(oid, CalibrationRole.DaytimePinhole).map(_.get)
      _           <- setTelluricType(oid, "gnirsSpectroscopy", "NO_TELLURIC")
      _           <- recalculateCalibrations(pid, when, oid)
      groupExists <- queryGroupExists(groupId)
      telExists   <- queryObservationExists(telluricOid)
      telAfter    <- calibrationObservationFor(oid, CalibrationRole.Telluric)
      pinExists   <- queryObservationExists(pinholeOid)
    yield
      assert(!telExists,  "telluric should be deleted")
      assert(telAfter.isEmpty, "no telluric may be recreated while telluricType is NO_TELLURIC")
      assert(pinExists,   "daytime pinhole must survive telluricType NO_TELLURIC")
      assert(groupExists, "the group still holds the daytime pinhole")

  test("a calibration group is consecutive only while it has tellurics"):
    for
      pid     <- createProgramAs(pi)
      tid     <- createTargetWithProfileAs(pi, pid)
      _       <- seedGnirsXdSmartGcal
      oid     <- createGnirsXdObservationAs(pi, pid, tid)
      _       <- runObscalcUpdate(pid, oid)
      _       <- recalculateCalibrations(pid, when, oid)
      groupId <- queryObservation(oid).map(_.groupId.get)
      timing   = (tag: String) =>
                   setTelluricType(oid, "gnirsSpectroscopy", tag) *>
                     recalculateCalibrations(pid, when, oid) *>
                     queryGroupTiming(groupId)
      before  <- queryGroupTiming(groupId)
      off     <- timing("NO_TELLURIC")
      on      <- timing("HOT")
    yield assertEquals((before, off, on), (GroupTimingType.Consecutive, GroupTimingType.NoTiming, GroupTimingType.Consecutive))

  test("a calibration group with an observed telluric stays consecutive when the science asks for no more"):
    for
      pid      <- createProgramAs(pi)
      tid      <- createTargetWithProfileAs(pi, pid)
      _        <- seedGnirsXdSmartGcal
      oid      <- createGnirsXdObservationAs(pi, pid, tid)
      _        <- runObscalcUpdate(pid, oid)
      _        <- recalculateCalibrations(pid, when, oid)
      _        <- sleep >> resolveTelluricTargets
      groupId  <- queryObservation(oid).map(_.groupId.get)
      telluric <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      _        <- recordVisitAs(serviceUser, telluric)
      _        <- setTelluricType(oid, "gnirsSpectroscopy", "NO_TELLURIC")
      _        <- recalculateCalibrations(pid, when, oid)
      exists   <- queryObservationExists(telluric)
      timing   <- queryGroupTiming(groupId)
    yield
      assert(exists, "the observed telluric stays")
      assertEquals(timing, GroupTimingType.Consecutive)

  // An invalidation that lands while a worker is resolving bumps
  // c_last_invalidation but leaves the row 'calculating' (V1072), The row must go
  // back to 'pending'
  test("a resolution invalidated while calculating is requeued instead of left stuck"):
    for
      pid     <- createProgramAs(pi)
      tid     <- createTargetWithProfileAs(pi, pid)
      oid     <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _       <- runObscalcUpdate(pid, oid)
      _       <- recalculateCalibrations(pid, when, oid)
      toid    <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      // Claim the row the way a daemon worker does (pending -> calculating)
      pending <- sleep >> loadObs(toid).map(_.get)
      // A concurrent obscalc write for the science observation re-invalidates
      // the claimed row
      _       <- touchObscalc(oid, ObservationWorkflowState.Ready)
      // The worker completes against the now-stale invalidation
      _       <- withServices(serviceUser): services =>
                   Services.asSuperUser(services.telluricTargetsService.resolveTargets(pending))
      state   <- calculationState(toid)
      // The requeued row resolves normally on the next pass
      _       <- resolveTelluricTargets
      meta    <- selectMeta(toid)
    yield
      assertEquals(state, CalculationState.Pending)
      assertEquals(meta.map(_.state), Some(CalculationState.Ready))
      assert(meta.flatMap(_.resolvedTargetId).isDefined, "the rerun must record the resolved target")

  test("a preserved telluric under NO_TELLURIC resolves without calling the backend"):
    for
      pid    <- createProgramAs(pi)
      tid    <- createTargetWithProfileAs(pi, pid)
      oid    <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _      <- runObscalcUpdate(pid, oid)
      _      <- recalculateCalibrations(pid, when, oid)
      toid   <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      _      <- sleep >> resolveTelluricTargets
      before <- selectMeta(toid).map(_.get)
      _      <- recordVisitAs(serviceUser, toid)
      _      <- setTelluricType(oid, "flamingos2LongSlit", "NO_TELLURIC")
      _      <- recalculateCalibrations(pid, when, oid)
      _      <- touchObscalc(oid, ObservationWorkflowState.Ready)
      _      <- resolveTelluricTargets
      after  <- selectMeta(toid).map(_.get)
    yield
      assert(before.resolvedTargetId.isDefined, "the initial resolution must find a target")
      assertEquals(after.state, CalculationState.Ready)
      assertEquals(after.resolvedTargetId, before.resolvedTargetId)

  // ---------------------------------------------------------------------------
  // Telluric science exposure time mode override
  // ---------------------------------------------------------------------------

  private def setTelluricScienceEtm(oid: Observation.Id, etm: String): IO[List[Observation.Id]] =
    query(
      pi,
      s"""mutation {
        updateObservations(input: {
          SET: { observingMode: { flamingos2LongSlit: { exposureTimeMode: $etm } } }
          WHERE: { id: { EQ: "$oid" } }
        }) {
          observations { id }
        }
      }"""
    ).map(_.hcursor.downFields("updateObservations", "observations").require[List[ObsInfo]].map(_.id))

  // A PI edit to the telluric's observing mode that it refuses with a warning.
  private def expectTelluricSkipped(oid: Observation.Id, observingMode: String): IO[Unit] =
    expectIor(
      pi,
      s"""mutation {
        updateObservations(input: {
          SET: { observingMode: { $observingMode } }
          WHERE: { id: { EQ: "$oid" } }
        }) {
          observations { id }
        }
      }""",
      Ior.both(
        List(s"Calibration observation $oid is read-only: it accepts only a staff QA state override or an edit to its science exposure time mode alone."),
        json"""{ "updateObservations": { "observations": [] } }"""
      )
    )

  private def snEtm(value: Int, atNm: Int = 500): String =
    s"{ signalToNoise: { value: $value at: { nanometers: $atNm } } }"

  // (effective S/N, explicit flag) of a Flamingos 2 long slit science exposure time mode.
  private def queryF2ScienceEtm(oid: Observation.Id): IO[(Option[Int], Boolean)] =
    val sn = query(
      serviceUser,
      s"""query {
            observation(observationId: "$oid") {
              observingMode { flamingos2LongSlit { exposureTimeMode { signalToNoise { value } } } }
            }
          }"""
    ).map: c =>
      c.hcursor
        .downFields("observation", "observingMode", "flamingos2LongSlit", "exposureTimeMode", "signalToNoise", "value")
        .as[BigDecimal].toOption.map(_.toInt)
    (sn, scienceEtmIsExplicit(oid)).tupled

  private def createF2WithTelluric(pid: Program.Id): IO[(Observation.Id, Observation.Id)] =
    for
      tid <- createTargetWithProfileAs(pi, pid)
      oid <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _   <- setScienceRequirements(oid, DefaultSnAt, 60.0)
      _   <- runObscalcUpdate(pid, oid)
      _   <- recalculateCalibrations(pid, when, oid)
      tel <- calibrationObservationFor(oid, CalibrationRole.Telluric)
    yield (oid, tel.get)

  private def calibrationCalcState(oid: Observation.Id): IO[Option[String]] =
    import skunk.codec.all.text
    withSession: s =>
      s.option(
        sql"""SELECT c_state::text
                FROM t_calibration_calc
               WHERE c_observation_id = $observation_id""".query(text)
      )(oid)

  test("telluric etm override: a PI sets it, it is explicit, and it survives a resync"):
    for
      pid        <- createProgramAs(pi)
      (oid, tel) <- createF2WithTelluric(pid)
      before     <- queryF2ScienceEtm(tel)
      updated    <- setTelluricScienceEtm(tel, snEtm(250))
      after      <- queryF2ScienceEtm(tel)
      // A deeper science changes the derived value, but the override holds.
      _          <- setScienceRequirements(oid, DefaultSnAt, 80.0)
      _          <- runObscalcUpdate(pid, oid)
      _          <- recalculateCalibrations(pid, when, oid)
      resynced   <- queryF2ScienceEtm(tel)
    yield
      assertEquals(before, (Some(120), false))
      assertEquals(updated, List(tel))
      assertEquals(after, (Some(250), true))
      assertEquals(resynced, (Some(250), true))

  test("telluric etm override: null queues the recalculation and restores the derived value"):
    for
      pid        <- createProgramAs(pi)
      (oid, tel) <- createF2WithTelluric(pid)
      _          <- setTelluricScienceEtm(tel, snEtm(250))
      _          <- setTelluricScienceEtm(tel, "null")
      cleared    <- queryF2ScienceEtm(tel)
      queued     <- calibrationCalcState(oid)
      // Run the queued recalculation as the daemon would.
      _          <- recalculateCalibrations(pid, when, oid)
      after      <- queryF2ScienceEtm(tel)
    yield
      assertEquals(cleared._2, false)
      assertEquals(queued, Some("pending"))
      assertEquals(after, (Some(120), false))

  test("telluric etm override: a time and count mode is accepted"):
    for
      pid        <- createProgramAs(pi)
      (_, tel)   <- createF2WithTelluric(pid)
      _          <- setTelluricScienceEtm(tel, "{ timeAndCount: { time: { seconds: 30 } count: 4 at: { nanometers: 500 } } }")
      etm        <- queryF2ScienceEtm(tel)
    yield assertEquals(etm, (None, true))

  test("telluric etm override: an edit touching anything else leaves the telluric alone"):
    for
      pid        <- createProgramAs(pi)
      (_, tel)   <- createF2WithTelluric(pid)
      _          <- expectTelluricSkipped(tel, s"flamingos2LongSlit: { exposureTimeMode: ${snEtm(250)} explicitReadMode: FAINT }")
      after      <- queryF2ScienceEtm(tel)
    yield assertEquals(after, (Some(120), false))

  test("telluric etm override: an ETM-only edit for another mode leaves the telluric alone"):
    for
      pid        <- createProgramAs(pi)
      (_, tel)   <- createF2WithTelluric(pid)
      _          <- expectTelluricSkipped(tel, s"igrins2LongSlit: { exposureTimeMode: ${snEtm(250)} }")
      after      <- queryF2ScienceEtm(tel)
    yield assertEquals(after, (Some(120), false))

  test("telluric etm override: null on a science observation is rejected"):
    for
      pid <- createProgramAs(pi)
      tid <- createTargetWithProfileAs(pi, pid)
      oid <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _   <- expectOdbError(
               user  = pi,
               query = s"""mutation {
                 updateObservations(input: {
                   SET: { observingMode: { flamingos2LongSlit: { exposureTimeMode: null } } }
                   WHERE: { id: { EQ: "$oid" } }
                 }) {
                   observations { id }
                 }
               }""",
               expected = {
                 case OdbError.InvalidArgument(Some(msg)) if msg.contains("only valid when editing a telluric") => ()
               }
             )
    yield ()

  test("telluric etm override: null is rejected when an update creates the mode"):
    for
      pid <- createProgramAs(pi)
      tid <- createTargetWithProfileAs(pi, pid)
      oid <- createObservationWithNoModeAs(pi, pid, tid)
      _   <- expectOdbError(
               user  = pi,
               query = s"""mutation {
                 updateObservations(input: {
                   SET: { observingMode: { flamingos2LongSlit: {
                     disperser: R1200_JH filter: JH fpu: LONG_SLIT_1 exposureTimeMode: null
                   } } }
                   WHERE: { id: { EQ: "$oid" } }
                 }) {
                   observations { id }
                 }
               }""",
               expected = {
                 case OdbError.InvalidArgument(Some(msg)) if msg.contains("only valid when editing a telluric") => ()
               }
             )
    yield ()

  test("telluric etm override: GNIRS null is rejected on create"):
    for
      pid <- createProgramAs(pi)
      tid <- createTargetWithProfileAs(pi, pid)
      _   <- expectOdbError(
               user  = pi,
               query = s"""mutation {
                 createObservation(input: {
                   programId: "$pid"
                   SET: {
                     targetEnvironment: { asterism: ["$tid"] }
                     observingMode: { gnirsLongSlit: {
                       filter: ORDER3 fpu: LONG_SLIT_0_30 camera: SHORT_BLUE grating: D32 prism: SXD
                       centralWavelengths: [{ centralWavelength: { nanometers: 1600 } exposureTimeMode: null }]
                     } }
                   }
                 }) {
                   observation { id }
                 }
               }""",
               expected = {
                 case OdbError.InvalidArgument(Some(msg)) if msg.contains("only valid when editing a telluric") => ()
               }
             )
    yield ()

  // (wavelength nm, S/N, explicit) per current row.
  private def gnirsCurrentRows(oid: Observation.Id): IO[List[(Int, Int, Boolean)]] =
    import skunk.codec.all.{bool, int4}
    withSession: s =>
      s.execute(
        sql"""SELECT (g.c_central_wavelength / 1000)::int4,
                     e.c_signal_to_noise,
                     e.c_is_explicit
                FROM t_gnirs_central_wavelength_config g
                JOIN t_exposure_time_mode e ON e.c_exposure_time_mode_id = g.c_exposure_time_mode_id
               WHERE g.c_observation_id = $observation_id
                 AND g.c_version = 'current'
               ORDER BY g.c_index"""
          .query(int4 *: lucuma.odb.util.Codecs.signal_to_noise *: bool)
      )(oid).map(_.map((w, sn, x) => (w, sn.toBigDecimal.toInt, x)))

  private def createGnirsWithTelluric(pid: Program.Id): IO[(Observation.Id, Observation.Id)] =
    for
      tid <- createTargetWithProfileAs(pi, pid)
      _   <- seedGnirsXdSmartGcal
      oid <- createGnirsXdObservationAs(pi, pid, tid, wavelengthsNm = List(1600, 1650))
      _   <- runObscalcUpdate(pid, oid)
      _   <- recalculateCalibrations(pid, when, oid)
      tel <- calibrationObservationFor(oid, CalibrationRole.Telluric)
    yield (oid, tel.get)

  test("telluric etm override: GNIRS overrides one wavelength row and keeps the rest derived"):
    for
      pid        <- createProgramAs(pi)
      (oid, tel) <- createGnirsWithTelluric(pid)
      before     <- gnirsCurrentRows(tel)
      _          <- setGnirsCentralWavelengths(tel,
                      """{ centralWavelength: { nanometers: 1600 } }
                         { centralWavelength: { nanometers: 1650 }
                           exposureTimeMode: { signalToNoise: { value: 300 at: { nanometers: 1650 } } } }""")
      set        <- gnirsCurrentRows(tel)
      _          <- recalculateCalibrations(pid, when, oid)
      kept       <- gnirsCurrentRows(tel)
      // The science drops the overridden wavelength: the override goes with it.
      _          <- setGnirsCentralWavelengths(oid,
                      """{ centralWavelength: { nanometers: 1600 }
                           exposureTimeMode: { timeAndCount: { time: { seconds: 30.0 } count: 3 at: { nanometers: 1600 } } } }
                         { centralWavelength: { nanometers: 1700 }
                           exposureTimeMode: { timeAndCount: { time: { seconds: 30.0 } count: 3 at: { nanometers: 1700 } } } }""")
      _          <- runObscalcUpdate(pid, oid)
      _          <- recalculateCalibrations(pid, when, oid)
      moved      <- gnirsCurrentRows(tel)
    yield
      // Only the first leg has a measured S/N; the second starts at the derived floor.
      assertEquals(before, List((1600, 232, false), (1650, 100, false)))
      assertEquals(set,    List((1600, 232, false), (1650, 300, true)))
      assertEquals(kept,   List((1600, 232, false), (1650, 300, true)))
      assertEquals(moved,  List((1600, 232, false), (1700, 232, false)))

  test("telluric etm override: GNIRS sets one row and reverts another in one edit"):
    for
      pid        <- createProgramAs(pi)
      (oid, tel) <- createGnirsWithTelluric(pid)
      _          <- setGnirsCentralWavelengths(tel,
                      """{ centralWavelength: { nanometers: 1600 }
                           exposureTimeMode: { signalToNoise: { value: 400 at: { nanometers: 1600 } } } }
                         { centralWavelength: { nanometers: 1650 }
                           exposureTimeMode: { signalToNoise: { value: 300 at: { nanometers: 1650 } } } }""")
      _          <- setGnirsCentralWavelengths(tel,
                      """{ centralWavelength: { nanometers: 1600 } exposureTimeMode: null }
                         { centralWavelength: { nanometers: 1650 }
                           exposureTimeMode: { signalToNoise: { value: 350 at: { nanometers: 1650 } } } }""")
      rows       <- gnirsCurrentRows(tel)
      state      <- calibrationCalcState(oid)
    yield
      assertEquals(rows, List((1600, 400, false), (1650, 350, true)))
      assertEquals(state, Some("pending"))

  test("telluric etm override: GNIRS rejects a wavelength list that differs from the telluric's"):
    for
      pid      <- createProgramAs(pi)
      (_, tel) <- createGnirsWithTelluric(pid)
      _        <- expectOdbError(
                    user  = pi,
                    query = s"""mutation {
                      updateObservations(input: {
                        SET: { observingMode: { gnirsSpectroscopy: { centralWavelengths: [
                          { centralWavelength: { nanometers: 1650 }
                            exposureTimeMode: { signalToNoise: { value: 300 at: { nanometers: 1650 } } } }
                          { centralWavelength: { nanometers: 1600 } }
                        ] } } }
                        WHERE: { id: { EQ: "$tel" } }
                      }) {
                        observations { id }
                      }
                    }""",
                    expected = {
                      case OdbError.InvalidArgument(Some(msg)) if msg.contains("cannot be edited") => ()
                    }
                  )
    yield ()

  test("telluric etm override: GNIRS rejects coadds on a telluric"):
    for
      pid      <- createProgramAs(pi)
      (_, tel) <- createGnirsWithTelluric(pid)
      _        <- expectOdbError(
                    user  = pi,
                    query = s"""mutation {
                      updateObservations(input: {
                        SET: { observingMode: { gnirsSpectroscopy: { centralWavelengths: [
                          { centralWavelength: { nanometers: 1600 }
                            exposureTimeMode: { timeAndCount: { time: { seconds: 30 } count: 2 at: { nanometers: 1600 } } }
                            coadds: 4 }
                          { centralWavelength: { nanometers: 1650 } }
                        ] } } }
                        WHERE: { id: { EQ: "$tel" } }
                      }) {
                        observations { id }
                      }
                    }""",
                    expected = {
                      case OdbError.InvalidArgument(Some(msg)) if msg.contains("coadds of telluric") => ()
                    }
                  )
    yield ()

  test("telluric etm override: GNIRS rejects a read mode on a telluric (sc-11587)"):
    for
      pid      <- createProgramAs(pi)
      (_, tel) <- createGnirsWithTelluric(pid)
      _        <- expectOdbError(
                    user  = pi,
                    query = s"""mutation {
                      updateObservations(input: {
                        SET: { observingMode: { gnirsSpectroscopy: { centralWavelengths: [
                          { centralWavelength: { nanometers: 1600 }
                            exposureTimeMode: { timeAndCount: { time: { seconds: 30 } count: 2 at: { nanometers: 1600 } } }
                            explicitReadMode: FAINT }
                          { centralWavelength: { nanometers: 1650 } }
                        ] } } }
                        WHERE: { id: { EQ: "$tel" } }
                      }) {
                        observations { id }
                      }
                    }""",
                    expected = {
                      case OdbError.InvalidArgument(Some(msg)) if msg.contains("read mode of telluric") => ()
                    }
                  )
    yield ()

  test("telluric etm override: GNIRS ignores a read mode on a signal-to-noise entry (sc-11587)"):
    // As for a science observation, where a signal-to-noise entry drops its read mode.
    for
      pid      <- createProgramAs(pi)
      (_, tel) <- createGnirsWithTelluric(pid)
      _        <- setGnirsCentralWavelengths(
                    tel,
                    """{ centralWavelength: { nanometers: 1600 }
                         exposureTimeMode: { signalToNoise: { value: 50 at: { nanometers: 1600 } } }
                         explicitReadMode: FAINT }
                       { centralWavelength: { nanometers: 1650 } }"""
                  )
      _        <- expect(
                    user     = pi,
                    query    = s"""query {
                      observation(observationId: "$tel") {
                        observingMode { gnirsSpectroscopy { centralWavelengths { explicitReadMode } } }
                      }
                    }""",
                    expected = json"""{
                      "observation": {
                        "observingMode": { "gnirsSpectroscopy": { "centralWavelengths": [
                          { "explicitReadMode": null },
                          { "explicitReadMode": null }
                        ] } }
                      }
                    }""".asRight
                  )
    yield ()

  test("telluric etm override: a user-defined GNIRS telluric takes its own wavelengths, modes and coadds"):
    // Three wavelengths where the science has two: the PI owns the list as well.
    val entries: String =
      List(1500, 1600, 1700).map: nm =>
        s"""{ centralWavelength: { nanometers: $nm }
              exposureTimeMode: { timeAndCount: { time: { seconds: 30 } count: 2 at: { nanometers: $nm } } }
              coadds: 4 }"""
      .mkString("\n")
    for
      pid      <- createProgramAs(pi)
      (oid, _) <- createGnirsWithTelluric(pid)
      _        <- setUserDefinedGnirsTellurics(oid, 1)
      _        <- recalculateCalibrations(pid, when, oid)
      tel      <- groupTellurics(oid).map(_.head)
      _        <- setGnirsCentralWavelengths(tel, entries)
      set      <- queryGnirsCentralWavelengths(tel)
      _        <- recalculateCalibrations(pid, when, oid)
      kept     <- queryGnirsCentralWavelengths(tel)
    yield
      assertEquals(set, List((1500, 2, 4), (1600, 2, 4), (1700, 2, 4)))
      assertEquals(kept, set)

  test("telluric etm override: GNIRS null on a science observation is rejected"):
    for
      pid      <- createProgramAs(pi)
      (oid, _) <- createGnirsWithTelluric(pid)
      _        <- expectOdbError(
                    user  = pi,
                    query = s"""mutation {
                      updateObservations(input: {
                        SET: { observingMode: { gnirsSpectroscopy: { centralWavelengths: [
                          { centralWavelength: { nanometers: 1600 } exposureTimeMode: null }
                          { centralWavelength: { nanometers: 1650 } }
                        ] } } }
                        WHERE: { id: { EQ: "$oid" } }
                      }) {
                        observations { id }
                      }
                    }""",
                    expected = {
                      case OdbError.InvalidArgument(Some(msg)) if msg.contains("only valid when editing a telluric") => ()
                    }
                  )
    yield ()

  test("telluric etm override: a change of observing mode drops it"):
    for
      pid        <- createProgramAs(pi)
      (oid, tel) <- createF2WithTelluric(pid)
      _          <- setTelluricScienceEtm(tel, snEtm(250))
      _          <- query(
                      pi,
                      s"""mutation {
                        updateObservations(input: {
                          SET: { observingMode: { igrins2LongSlit: {
                            exposureTimeMode: { signalToNoise: { value: 60 at: { nanometers: 1500 } } }
                          } } }
                          WHERE: { id: { EQ: "$oid" } }
                        }) {
                          observations { id }
                        }
                      }"""
                    )
      _          <- runObscalcUpdate(pid, oid)
      _          <- recalculateCalibrations(pid, when, oid)
      telAfter   <- calibrationObservationFor(oid, CalibrationRole.Telluric)
      explicit   <- telAfter.traverse(scienceEtmIsExplicit)
    yield
      assertEquals(telAfter, Some(tel))
      assertEquals(explicit, Some(false))

  test("telluric etm override: a rebuilt telluric set starts derived"):
    for
      pid        <- createProgramAs(pi)
      (oid, tel) <- createF2WithTelluric(pid)
      _          <- setTelluricScienceEtm(tel, snEtm(250))
      // Crossing the multi-telluric threshold replaces the unobserved set.
      _          <- setExposureTime(oid, 120)
      _          <- runObscalcUpdate(pid, oid)
      _          <- recalculateCalibrations(pid, when, oid)
      obs        <- queryObservation(oid)
      group      <- queryObservationsInGroup(obs.groupId.get)
      tellurics   = group.filter(_.calibrationRole.contains(CalibrationRole.Telluric)).map(_.id)
      explicit   <- tellurics.traverse(scienceEtmIsExplicit)
    yield
      assertEquals(tellurics.size, 2)
      assert(!tellurics.contains(tel))
      assertEquals(explicit, List(false, false))

  // ---- User-defined tellurics ----

  private def setUserDefinedTellurics(oid: Observation.Id, count: Int): IO[Unit] =
    query(
      pi,
      s"""mutation {
        updateObservations(input: {
          WHERE: { id: { EQ: "$oid" } }
          SET: { observingMode: { flamingos2LongSlit: { telluricType: { tag: USER_DEFINED, count: $count } } } }
        }) {
          observations { id }
        }
      }"""
    ).void

  private def queryF2TelluricType(oid: Observation.Id): IO[Json] =
    query(
      pi,
      s"""query {
        observation(observationId: "$oid") {
          observingMode { flamingos2LongSlit { telluricType { tag count } } }
        }
      }"""
    ).map(_.hcursor.downFields("observation", "observingMode", "flamingos2LongSlit", "telluricType").require[Json])

  private def queryF2TelluricCount(oid: Observation.Id): IO[Option[Int]] =
    query(
      pi,
      s"""query {
        observation(observationId: "$oid") {
          observingMode { flamingos2LongSlit { telluricType { tag count } } }
        }
      }"""
    ).map: json =>
      json.hcursor
        .downFields("observation", "observingMode", "flamingos2LongSlit", "telluricType", "count")
        .require[Option[Int]]

  private def setUserDefinedGnirsTellurics(oid: Observation.Id, count: Int): IO[Unit] =
    query(
      pi,
      s"""mutation {
        updateObservations(input: {
          WHERE: { id: { EQ: "$oid" } }
          SET: { observingMode: { gnirsSpectroscopy: { telluricType: { tag: USER_DEFINED, count: $count } } } }
        }) {
          observations { id }
        }
      }"""
    ).void

  // (nanometers, exposure count, coadds) per current central wavelength row.
  private def queryGnirsCentralWavelengths(oid: Observation.Id): IO[List[(Int, Int, Int)]] =
    query(
      pi,
      s"""query {
        observation(observationId: "$oid") {
          observingMode {
            gnirsSpectroscopy {
              centralWavelengths {
                centralWavelength { nanometers }
                exposureTimeMode { timeAndCount { count } }
                coadds
              }
            }
          }
        }
      }"""
    ).map: json =>
      json.hcursor
        .downFields("observation", "observingMode", "gnirsSpectroscopy", "centralWavelengths")
        .values.toList.flatten.map: row =>
          (
            row.hcursor.downFields("centralWavelength", "nanometers").require[BigDecimal].toInt,
            row.hcursor.downFields("exposureTimeMode", "timeAndCount", "count").require[Int],
            row.hcursor.downField("coadds").require[Int]
          )

  private def queryUserDefinedTelluric(oid: Observation.Id): IO[Boolean] =
    query(
      pi,
      s"""query {
        observation(observationId: "$oid") { isUserDefinedTelluric }
      }"""
    ).map(_.hcursor.downFields("observation", "isUserDefinedTelluric").require[Boolean])

  private def queryValidationMessages(oid: Observation.Id): IO[List[String]] =
    query(
      pi,
      s"""query {
        observation(observationId: "$oid") {
          workflow { value { validationErrors { messages } } }
        }
      }"""
    ).map: json =>
      json.hcursor
        .downFields("observation", "workflow", "value", "validationErrors")
        .values.toList.flatten
        .flatMap(_.hcursor.downField("messages").as[List[String]].toOption.toList.flatten)

  private def groupTellurics(oid: Observation.Id): IO[List[Observation.Id]] =
    queryObservation(oid).flatMap: obs =>
      obs.groupId.foldMapM: gid =>
        queryObservationsInGroup(gid).map(_.filter(_.calibrationRole.contains(CalibrationRole.Telluric)).map(_.id))

  test("USER_DEFINED generates an empty telluric the PI can edit"):
    for
      pid       <- createProgramAs(pi)
      tid       <- createTargetWithProfileAs(pi, pid)
      oid       <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _         <- setUserDefinedTellurics(oid, 1)
      _         <- runObscalcUpdate(pid, oid)
      _         <- recalculateCalibrations(pid, when, oid)
      tellurics <- groupTellurics(oid)
      tel        = tellurics.head
      flagged   <- queryUserDefinedTelluric(tel)
      state     <- calculationState(tel)
      empty     <- queryObservationWithTarget(tel)
      standard  <- createTargetWithProfileAs(pi, pid)
      _         <- editAsterismAs(pi, tel, List(standard), Nil)
      edited    <- queryObservationWithTarget(tel)
    yield
      assertEquals(tellurics.size, 1)
      assert(flagged)
      assertEquals(state, CalculationState.Ready)
      assertEquals(empty.targetId, None)
      assertEquals(edited.targetId, Some(standard))

  test("USER_DEFINED count decides the telluric count, not the science duration"):
    for
      pid  <- createProgramAs(pi)
      tid  <- createTargetWithProfileAs(pi, pid)
      oid  <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _    <- setUserDefinedTellurics(oid, 2)
      cnt  <- queryF2TelluricCount(oid)
      _    <- runObscalcUpdate(pid, oid)
      _    <- recalculateCalibrations(pid, when, oid)
      two  <- groupTellurics(oid)
      _    <- setUserDefinedTellurics(oid, 1)
      _    <- recalculateCalibrations(pid, when, oid)
      one  <- groupTellurics(oid)
      _    <- setTelluricType(oid, "flamingos2LongSlit", "HOT")
      _    <- recalculateCalibrations(pid, when, oid)
      hot  <- groupTellurics(oid)
      flag <- hot.traverse(queryUserDefinedTelluric)
    yield
      assertEquals(cnt, Some(2))
      assertEquals(two.size, 2)
      assertEquals(one.size, 1)
      // Only the After telluric survives the count change.
      assert(two.contains(one.head))
      // Back to a generated type the user-defined telluric is rebuilt.
      assertEquals(hot.size, 1)
      assert(!hot.contains(one.head))
      assertEquals(flag, List(false))

  test("switching to USER_DEFINED starts fresh: the generated telluric and its star go"):
    for
      pid              <- createProgramAs(pi)
      tid              <- createTargetWithProfileAs(pi, pid)
      oid              <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                <- setScienceRequirements(oid)
      _                <- runObscalcUpdate(pid, oid)
      _                <- recalculateCalibrations(pid, when, oid)
      _                <- sleep >> resolveTelluricTargets
      tel              <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      before           <- queryObservationWithTarget(tel)
      star              = before.targetId.get
      _                <- setUserDefinedTellurics(oid, 1)
      (added, removed) <- recalculateCalibrations(pid, when, oid)
      after            <- groupTellurics(oid)
      fresh             = after.head
      flagged          <- queryUserDefinedTelluric(fresh)
      state            <- calculationState(fresh)
      empty            <- queryObservationWithTarget(fresh)
      starLeft         <- queryTargetExists(star)
      telType          <- queryF2TelluricType(fresh)
    yield
      assertEquals(before.targetName, Some("HIP 12345"))
      assertEquals(removed, List(tel))
      assertEquals(added, List(fresh))
      assertEquals(after, List(fresh))
      assert(flagged)
      assertEquals(state, CalculationState.Ready)
      assertEquals(empty.targetId, None)
      assert(!starLeft)
      assertEquals(telType, json"""{ "tag": "USER_DEFINED", "count": 1 }""")

  test("a spent generated telluric stays when switching to USER_DEFINED"):
    for
      pid              <- createProgramAs(pi)
      tid              <- createTargetWithProfileAs(pi, pid)
      oid              <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                <- setScienceRequirements(oid)
      _                <- runObscalcUpdate(pid, oid)
      _                <- recalculateCalibrations(pid, when, oid)
      _                <- sleep >> resolveTelluricTargets
      tel              <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      star             <- queryObservationWithTarget(tel).map(_.targetId.get)
      _                <- recordVisitAs(serviceUser, tel)
      _                <- declareExecutionComplete(tel)
      _                <- setUserDefinedTellurics(oid, 1)
      (added, removed) <- recalculateCalibrations(pid, when, oid)
      tellurics        <- groupTellurics(oid)
      spent            <- queryObservationWithTarget(tel)
      spentFlag        <- queryUserDefinedTelluric(tel)
      freshFlag        <- added.traverse(queryUserDefinedTelluric)
      fresh            <- added.traverse(queryObservationWithTarget)
    yield
      assertEquals(removed, Nil)
      assertEquals(added.size, 1)
      assertEquals(tellurics.toSet, (tel :: added).toSet)
      assertEquals(spent.targetId, Some(star))
      assert(!spentFlag)
      assertEquals(freshFlag, List(true))
      assertEquals(fresh.map(_.targetId), List(None))

  test("a generated telluric still rejects PI edits"):
    for
      pid      <- createProgramAs(pi)
      tid      <- createTargetWithProfileAs(pi, pid)
      oid      <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _        <- runObscalcUpdate(pid, oid)
      _        <- recalculateCalibrations(pid, when, oid)
      tel      <- calibrationObservationFor(oid, CalibrationRole.Telluric).map(_.get)
      standard <- createTargetWithProfileAs(pi, pid)
      _        <- editAsterismAs(pi, tel, List(standard), Nil)
      obs      <- queryObservationWithTarget(tel)
    yield assertEquals(obs.targetId, None)

  test("an empty user-defined telluric is validated like science"):
    for
      pid      <- createProgramAs(pi)
      tid      <- createTargetWithProfileAs(pi, pid)
      oid      <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _        <- setUserDefinedTellurics(oid, 1)
      _        <- runObscalcUpdate(pid, oid)
      _        <- recalculateCalibrations(pid, when, oid)
      tel      <- groupTellurics(oid).map(_.head)
      _        <- runObscalcUpdate(pid, tel)
      missing  <- queryValidationMessages(tel)
      standard <- createTargetWithProfileAs(pi, pid)
      _        <- editAsterismAs(pi, tel, List(standard), Nil)
      _        <- runObscalcUpdate(pid, tel)
      complete <- queryValidationMessages(tel)
    yield
      assert(missing.exists(_.contains("target")), missing.toString)
      assertEquals(complete, Nil)

  test("a user-defined telluric needs no configuration request"):
    for
      pid      <- createProgramWithUsPi(pi)
      cid      <- createGeminiCallForProposalsAs(staff, DemoScience, Semester.unsafeFromString("2025A"))
      _        <- addDemoScienceProposal(pi, pid, cid)
      tid      <- createTargetWithProfileAs(pi, pid)
      oid      <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _        <- setUserDefinedTellurics(oid, 1)
      _        <- runObscalcUpdate(pid, oid)
      _        <- recalculateCalibrations(pid, when, oid)
      tel      <- groupTellurics(oid).map(_.head)
      standard <- createTargetWithProfileAs(pi, pid)
      _        <- editAsterismAs(pi, tel, List(standard), Nil)
      _        <- setProposalStatusDirectly(pid, ProposalStatus.Submitted)
      _        <- setProposalStatusDirectly(pid, ProposalStatus.Accepted)
      _        <- runObscalcUpdate(pid, oid)
      _        <- runObscalcUpdate(pid, tel)
      science  <- queryValidationMessages(oid)
      telluric <- queryValidationMessages(tel)
      state    <- queryObservationWorkflowState(pi, tel)
    yield
      assert(science.exists(_.toLowerCase.contains("configuration")), science.toString)
      assertEquals(telluric, Nil)
      assertEquals(state, ObservationWorkflowState.Defined)

  test("a user-defined telluric becomes Ready with its science observation"):
    for
      pid      <- createProgramWithUsPi(pi)
      cid      <- createGeminiCallForProposalsAs(staff, DemoScience, Semester.unsafeFromString("2025A"))
      _        <- addDemoScienceProposal(pi, pid, cid)
      tid      <- createTargetWithProfileAs(pi, pid)
      oid      <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _        <- setUserDefinedTellurics(oid, 1)
      _        <- runObscalcUpdate(pid, oid)
      _        <- recalculateCalibrations(pid, when, oid)
      tel      <- groupTellurics(oid).map(_.head)
      standard <- createTargetWithProfileAs(pi, pid)
      _        <- editAsterismAs(pi, tel, List(standard), Nil)
      _        <- setProposalStatusDirectly(pid, ProposalStatus.Submitted)
      _        <- setProposalStatusDirectly(pid, ProposalStatus.Accepted)
      _        <- runObscalcUpdate(pid, oid)
      _        <- runObscalcUpdate(pid, tel)
      before   <- queryObservationWorkflowState(pi, tel)
      _        <- forceObsUserState(oid, Some(ObservationWorkflowState.Ready))
      // Only what the state change itself queued is recalculated.
      _        <- runProgramObscalc(pid)
      messages <- queryValidationMessages(tel)
      after    <- queryObservationWorkflowState(pi, tel)
    yield
      assertEquals(before, ObservationWorkflowState.Defined)
      assertEquals(messages, Nil)
      assertEquals(after, ObservationWorkflowState.Ready)

  test("a user-defined telluric accepts PI edits"):
    for
      pid      <- createProgramAs(pi)
      tid      <- createTargetWithProfileAs(pi, pid)
      oid      <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _        <- setUserDefinedTellurics(oid, 1)
      _        <- runObscalcUpdate(pid, oid)
      _        <- recalculateCalibrations(pid, when, oid)
      tel      <- groupTellurics(oid).map(_.head)
      star     <- createTargetWithProfileAs(pi, pid)
      _        <- editAsterismAs(pi, tel, List(star), Nil)
      standard <- createTargetWithProfileAs(pi, pid)
      _        <- editAsterismAs(pi, tel, List(standard), List(star))
      swapped  <- queryObservationWithTarget(tel)
      _        <- updateFlamingos2Fpu(tel, Flamingos2Fpu.LongSlit4)
      fpu      <- queryObservationFpu(tel)
    yield
      assertEquals(swapped.targetId, Some(standard))
      assertEquals(fpu, Flamingos2Fpu.LongSlit4.some)

  test("the next visit gets a clone of the spent user-defined telluric"):
    for
      pid                    <- createProgramAs(pi)
      tid                    <- createTargetWithProfileAs(pi, pid)
      oid                    <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _                      <- setScienceRequirements(oid)
      _                      <- setUserDefinedTellurics(oid, 1)
      _                      <- runObscalcUpdate(pid, oid)
      _                      <- recalculateCalibrations(pid, when, oid)
      tel                    <- groupTellurics(oid).map(_.head)
      standard               <- createTargetWithProfileAs(pi, pid)
      _                      <- editAsterismAs(pi, tel, List(standard), Nil)
      _                      <- updateFlamingos2Fpu(tel, Flamingos2Fpu.LongSlit2)
      _                      <- recordVisitAs(serviceUser, tel)
      (addedWhileStarted, _) <- recalculateCalibrations(pid, when, oid)
      _                      <- declareExecutionComplete(tel)
      (added, removed) <- recalculateCalibrations(pid, when, oid)
      clone                   = added.head
      cloned                 <- queryObservationWithTarget(clone)
      fpu                    <- queryObservationFpu(clone)
      flagged                <- queryUserDefinedTelluric(clone)
      state                  <- calculationState(clone)
      slot                  <- selectMeta(clone).map(_.map(_.slot))
      tellurics              <- groupTellurics(oid)
    yield
      assertEquals(addedWhileStarted, Nil)
      assertEquals(added.size, 1)
      assertEquals(removed, Nil)
      assertEquals(cloned.targetId, Some(standard))
      assertEquals(fpu, Flamingos2Fpu.LongSlit2.some)
      assert(flagged)
      assertEquals(state, CalculationState.Ready)
      assertEquals(slot, Some(TelluricSlot.After))
      assertEquals(tellurics.toSet, Set(tel, clone))

  test("each spent user-defined slot is cloned from its own telluric"):
    def telluricOfSlot(oid: Observation.Id, slot: TelluricSlot): IO[Observation.Id] =
      groupTellurics(oid).flatMap: tels =>
        tels.findM(t => selectMeta(t).map(_.exists(_.slot === slot))).map(_.get)

    for
      pid        <- createProgramAs(pi)
      tid        <- createTargetWithProfileAs(pi, pid)
      oid        <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _          <- setScienceRequirements(oid)
      _          <- setUserDefinedTellurics(oid, 2)
      _          <- runObscalcUpdate(pid, oid)
      _          <- recalculateCalibrations(pid, when, oid)
      before     <- telluricOfSlot(oid, TelluricSlot.Before)
      after      <- telluricOfSlot(oid, TelluricSlot.After)
      starB      <- createTargetWithProfileAs(pi, pid)
      starA      <- createTargetWithProfileAs(pi, pid)
      _          <- editAsterismAs(pi, before, List(starB), Nil)
      _          <- editAsterismAs(pi, after, List(starA), Nil)
      _          <- recordVisitAs(serviceUser, before)
      _          <- recordVisitAs(serviceUser, after)
      _          <- declareExecutionComplete(after)
      (added, _) <- recalculateCalibrations(pid, when, oid)
      slots     <- added.traverse(t => selectMeta(t).map(_.map(_.slot)))
      targets    <- added.traverse(queryObservationWithTarget).map(_.map(_.targetId))
    yield
      assertEquals(added.size, 2)
      val expected: Set[(Option[TelluricSlot], Option[Target.Id])] =
        Set((TelluricSlot.Before.some, starB.some), (TelluricSlot.After.some, starA.some))
      assertEquals(slots.zip(targets).toSet, expected)

  // A recalculation without settling obscalc first, as the daemon runs when an
  // edit queues it while the science calculation is still pending.
  private def recalculateCalibrationsWithPendingObscalc(pid: Program.Id, oid: Observation.Id): IO[(List[Observation.Id], List[Observation.Id])] =
    import Tracer.Implicits.noop
    withServices(serviceUser): services =>
      for
        _ <- Services.asSuperUser(UserService.fromSession(services.session).canonicalizeUser(serviceUser))
        r <- services.transactionally:
               Services.asSuperUser:
                 services.calibrationsService.recalculateCalibrations(pid, when, NonEmptyList.one(oid))
      yield r

  // A science observation with one user-defined telluric holding the PI's star.
  private def userDefinedTelluricWithStar(pid: Program.Id): IO[(Observation.Id, Observation.Id, Target.Id)] =
    for
      tid      <- createTargetWithProfileAs(pi, pid)
      oid      <- createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
      _        <- setUserDefinedTellurics(oid, 1)
      _        <- runObscalcUpdate(pid, oid)
      _        <- recalculateCalibrations(pid, when, oid)
      tel      <- groupTellurics(oid).map(_.head)
      standard <- createTargetWithProfileAs(pi, pid)
      _        <- editAsterismAs(pi, tel, List(standard), Nil)
    yield (oid, tel, standard)

  test("a user-defined telluric survives the science becoming unapproved"):
    for
      pid                  <- createProgramWithUsPi(pi)
      cid                  <- createGeminiCallForProposalsAs(staff, DemoScience, Semester.unsafeFromString("2025A"))
      _                    <- addDemoScienceProposal(pi, pid, cid)
      (oid, tel, standard) <- userDefinedTelluricWithStar(pid)
      _                    <- setProposalStatusDirectly(pid, ProposalStatus.Submitted)
      _                    <- setProposalStatusDirectly(pid, ProposalStatus.Accepted)
      _                    <- runObscalcUpdate(pid, oid)
      state                <- queryObservationWorkflowState(pi, oid)
      (added, removed)     <- recalculateCalibrations(pid, when, oid)
      tellurics            <- groupTellurics(oid)
      exists               <- queryObservationExists(tel)
      target               <- if exists then queryObservationWithTarget(tel).map(_.targetId) else none[Target.Id].pure[IO]
    yield
      assertEquals(state, ObservationWorkflowState.Unapproved)
      assertEquals((added, removed), (Nil, Nil))
      assert(exists, s"user-defined telluric $tel was deleted")
      assertEquals(tellurics, List(tel))
      assertEquals(target, Some(standard))

  test("a user-defined telluric survives a recalculation while the science obscalc is pending"):
    for
      pid                  <- createProgramAs(pi)
      (oid, tel, standard) <- userDefinedTelluricWithStar(pid)
      _                    <- setObservationTimeAndDuration(pi, oid, Timestamp.FromString.getOption("2024-01-01T12:00:00Z"), 2.hourTimeSpan.some)
      pending              <- obscalcRow(oid).map(_._1)
      (added, removed)     <- recalculateCalibrationsWithPendingObscalc(pid, oid)
      tellurics            <- groupTellurics(oid)
      exists               <- queryObservationExists(tel)
      target               <- if exists then queryObservationWithTarget(tel).map(_.targetId) else none[Target.Id].pure[IO]
    yield
      assertEquals(pending, CalculationState.Pending)
      assertEquals((added, removed), (Nil, Nil))
      assert(exists, s"user-defined telluric $tel was deleted")
      assertEquals(tellurics, List(tel))
      assertEquals(target, Some(standard))

  test("a user-defined telluric survives the science being inactive"):
    for
      pid                  <- createProgramAs(pi)
      (oid, tel, standard) <- userDefinedTelluricWithStar(pid)
      _                    <- setObservationWorkflowState(pi, oid, ObservationWorkflowState.Inactive)
      (_, removed)         <- recalculateCalibrations(pid, when, oid)
      _                    <- setObservationWorkflowState(pi, oid, ObservationWorkflowState.Defined)
      (added, _)           <- recalculateCalibrations(pid, when, oid)
      tellurics            <- groupTellurics(oid)
      exists               <- queryObservationExists(tel)
      target               <- if exists then queryObservationWithTarget(tel).map(_.targetId) else none[Target.Id].pure[IO]
    yield
      assertEquals(removed, Nil)
      assertEquals(added, Nil)
      assert(exists, s"user-defined telluric $tel was deleted")
      assertEquals(tellurics, List(tel))
      assertEquals(target, Some(standard))

  test("a user-defined telluric goes with its deleted science observation"):
    for
      pid            <- createProgramAs(pi)
      (oid, tel, _)  <- userDefinedTelluricWithStar(pid)
      gid            <- queryObservation(oid).map(_.groupId.get)
      _              <- deleteObservation(pi, oid)
      (_, removed)   <- recalculateCalibrations(pid, when, oid)
      exists         <- queryObservationExists(tel)
      groupExists    <- queryGroupExists(gid)
    yield
      assertEquals(removed, List(tel))
      assert(!exists)
      assert(!groupExists)

  test("a user-defined telluric goes when the science asks for no telluric"):
    for
      pid            <- createProgramAs(pi)
      (oid, tel, _)  <- userDefinedTelluricWithStar(pid)
      _              <- setTelluricType(oid, "flamingos2LongSlit", "NO_TELLURIC")
      _              <- runObscalcUpdate(pid, oid)
      (_, removed)   <- recalculateCalibrations(pid, when, oid)
      exists         <- queryObservationExists(tel)
    yield
      assertEquals(removed, List(tel))
      assert(!exists)

  test("a user-defined telluric goes when an inactive science asks for no telluric"):
    for
      pid            <- createProgramAs(pi)
      (oid, tel, _)  <- userDefinedTelluricWithStar(pid)
      _              <- setObservationWorkflowState(pi, oid, ObservationWorkflowState.Inactive)
      _              <- setTelluricType(oid, "flamingos2LongSlit", "NO_TELLURIC")
      (_, removed)   <- recalculateCalibrations(pid, when, oid)
      exists         <- queryObservationExists(tel)
    yield
      assertEquals(removed, List(tel))
      assert(!exists)
