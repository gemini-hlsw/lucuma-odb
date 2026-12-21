// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

import cats.data.Ior
import cats.effect.IO
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.NonNegShort
import eu.timepit.refined.types.string.NonEmptyString
import io.circe.Decoder
import io.circe.Json
import io.circe.literal.*
import io.circe.refined.*
import io.circe.syntax.*
import lucuma.core.data.EmailAddress
import lucuma.core.data.PerSite
import lucuma.core.enums.AttachmentType
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.ConfigurationRequestStatus
import lucuma.core.enums.DatasetQaState
import lucuma.core.enums.DatasetStage
import lucuma.core.enums.DaytimeCalibrationObservingModeType
import lucuma.core.enums.EducationalStatus
import lucuma.core.enums.EmailStatus
import lucuma.core.enums.ExchangeObservingModeType
import lucuma.core.enums.GeminiCallForProposalsType
import lucuma.core.enums.Gender
import lucuma.core.enums.Instrument
import lucuma.core.enums.KeckInstrument
import lucuma.core.enums.ObservationValidationCode
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.enums.Observatory
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.Partner
import lucuma.core.enums.ProgramUserRole
import lucuma.core.enums.ProposalStatus
import lucuma.core.enums.ScienceBand
import lucuma.core.enums.SequenceCommand
import lucuma.core.enums.SlewStage
import lucuma.core.enums.StepStage
import lucuma.core.enums.SubaruCallForProposalsType
import lucuma.core.enums.SubaruInstrument
import lucuma.core.enums.TimeAccountingCategory
import lucuma.core.enums.VisitorObservingModeType
import lucuma.core.math.Angle
import lucuma.core.math.Coordinates
import lucuma.core.math.Declination
import lucuma.core.math.RightAscension
import lucuma.core.model.Attachment
import lucuma.core.model.CallForProposals
import lucuma.core.model.ConfigurationRequest
import lucuma.core.model.Ephemeris
import lucuma.core.model.ExecutionEvent
import lucuma.core.model.ExecutionEvent.DatasetEvent
import lucuma.core.model.ExecutionEvent.SequenceEvent
import lucuma.core.model.ExecutionEvent.SlewEvent
import lucuma.core.model.ExecutionEvent.StepEvent
import lucuma.core.model.Group
import lucuma.core.model.ImageQuality
import lucuma.core.model.Observation
import lucuma.core.model.ObservationReference
import lucuma.core.model.PartnerLink
import lucuma.core.model.Program
import lucuma.core.model.ProgramNote
import lucuma.core.model.ProgramReference
import lucuma.core.model.ProgramUser
import lucuma.core.model.ProposalReference
import lucuma.core.model.Semester
import lucuma.core.model.ServiceUser
import lucuma.core.model.Target
import lucuma.core.model.User
import lucuma.core.model.UserInvitation
import lucuma.core.model.UserProfile
import lucuma.core.model.Visit
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.Dataset
import lucuma.core.model.sequence.Step
import lucuma.core.syntax.string.*
import lucuma.core.util.CalculationState
import lucuma.core.util.DateInterval
import lucuma.core.util.IdempotencyKey
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp
import lucuma.horizons.HorizonsClient
import lucuma.odb.FMain
import lucuma.odb.data.EmailId
import lucuma.odb.data.Existence
import lucuma.odb.data.Obscalc
import lucuma.odb.data.OdbError
import lucuma.odb.graphql.input.AllocationInput
import lucuma.odb.graphql.input.TacFeedbackInput
import lucuma.odb.graphql.input.TimeChargeCorrectionInput
import lucuma.odb.service.EmailService
import lucuma.odb.service.GroupStandingService
import lucuma.odb.service.ObscalcService
import lucuma.odb.service.Services
import lucuma.odb.service.Services.Syntax.*
import lucuma.odb.syntax.instrument.*
import lucuma.odb.util.Codecs.*
import lucuma.refined.*
import org.typelevel.log4cats.Logger
import org.typelevel.otel4s.metrics.MeterProvider
import org.typelevel.otel4s.trace.TracerProvider
import skunk.*
import skunk.codec.boolean.*
import skunk.codec.text.text
import skunk.syntax.all.*

import java.time.Instant
import java.time.LocalDate
import java.time.format.DateTimeFormatter

trait DatabaseOperations { this: OdbSuite =>

  given TracerProvider[IO] = TracerProvider.noop
  given MeterProvider[IO]  = MeterProvider.noop

  // Executes the obscalc update for an observation on demand.  In production,
  // this is handled by a background worker but for testing it is useful to
  // trigger an update on demand.
  def runObscalcUpdateAs(user: ServiceUser, pid: Program.Id, oid: Observation.Id): IO[Unit] =
    withServicesForObscalc(user): services =>
      given Services[IO] = services
      requireServiceAccessOrThrow:
        val srv  = ObscalcService.instantiate[IO]
        val when =
          services.transactionally:
            srv
              .selectOne(oid)
              .map(_.map(_.meta.lastInvalidation).getOrElse(Timestamp.Min))

        when.flatMap: t =>
          // Mirror the obscalc daemon: recompute time accounting first (clearing
          // its dirty marker) so the calculation can settle to 'ready'.
          services.transactionally(timeAccountingService.updateAll(oid)) *>
          srv.calculateAndUpdate(Obscalc.PendingCalc(pid, oid, t))
    .void

  // Claims a pending obscalc entry, moving it to calculating, as the daemon
  // does before it calculates.
  def claimObscalcAs(user: ServiceUser, oid: Observation.Id): IO[Obscalc.PendingCalc] =
    withServicesForObscalc(user): services =>
      given Services[IO] = services
      requireServiceAccessOrThrow:
        services
          .transactionally(ObscalcService.instantiate[IO].loadObs(oid))
          .flatMap(_.liftTo[IO](new RuntimeException(s"No pending obscalc entry for $oid")))

  // Calculates and stores an entry claimed with `claimObscalcAs`, as the daemon
  // does, returning the calculation state it was left in.
  def finishObscalcAs(user: ServiceUser, pending: Obscalc.PendingCalc): IO[Option[CalculationState]] =
    withServicesForObscalc(user): services =>
      given Services[IO] = services
      requireServiceAccessOrThrow:
        services.transactionally(timeAccountingService.updateAll(pending.observationId)) *>
        ObscalcService.instantiate[IO].calculateAndUpdate(pending).map(_.map(_.state))

  // Runs the obscalc daemon's invalidation of marked observations on demand.
  def invalidateMarkedAs(user: ServiceUser): IO[Int] =
    withServicesForObscalc(user): services =>
      given Services[IO] = services
      requireServiceAccessOrThrow:
        ObscalcService.instantiate[IO].invalidateMarked(1024)

  // Runs the obscalc daemon's calibration estimate refresh on demand.
  def refreshCalibrationsAs(user: ServiceUser): IO[Int] =
    withServicesForObscalc(user): services =>
      given Services[IO] = services
      requireServiceAccessOrThrow:
        services.transactionally(ObscalcService.instantiate[IO].refreshCalibrations(1024))

  // Runs the obscalc daemon's group standing refresh on demand, logging to
  // `logger` if given.
  def refreshGroupStandingsAs(user: ServiceUser, logger: Option[Logger[IO]] = None): IO[Int] =
    withServicesForObscalc(user): services =>
      given Services[IO] = services
      val service = logger.fold(services.groupStandingService): l =>
        given Logger[IO] = l
        GroupStandingService.instantiate[IO]
      requireServiceAccessOrThrow:
        service.refresh(1024)

  // Runs the obscalc daemon's sweep for interrupted sequences on demand.
  def markInterruptedGroupsAs(user: ServiceUser): IO[Int] =
    withServicesForObscalc(user): services =>
      given Services[IO] = services
      requireServiceAccessOrThrow:
        services.groupStandingService.markInterrupted

  // Obscalc state and last invalidation, for tests that check whether an edit
  // invalidated the calculation.
  def obscalcRow(oid: Observation.Id): IO[(CalculationState, Timestamp)] =
    withSession(_.unique(sql"""
      SELECT c_obscalc_state, c_last_invalidation
        FROM t_obscalc
       WHERE c_observation_id = $observation_id
    """.query(calculation_state *: core_timestamp))(oid))

  // As `obscalcRow`, for every observation in the program, ordered by id.
  def programObscalcRows(pid: Program.Id): IO[List[(Observation.Id, CalculationState, Timestamp)]] =
    withSession(_.execute(sql"""
      SELECT c_observation_id, c_obscalc_state, c_last_invalidation
        FROM t_obscalc
       WHERE c_program_id = $program_id
       ORDER BY c_observation_id
    """.query(observation_id *: calculation_state *: core_timestamp))(pid))

  // Sets the obscalc state, moving the last invalidation into the past so that
  // a new invalidation is detectable within the same test.
  def setObscalcState(oid: Observation.Id, state: CalculationState): IO[Unit] =
    withSession(_.execute(sql"""
      UPDATE t_obscalc
         SET c_obscalc_state     = $calculation_state,
             c_last_invalidation = now() - interval '1 day'
       WHERE c_observation_id = $observation_id
    """.command)(state, oid).void)

  // As `setObscalcState`, for every observation in the program.
  def setProgramObscalcState(pid: Program.Id, state: CalculationState): IO[Unit] =
    withSession(_.execute(sql"""
      UPDATE t_obscalc
         SET c_obscalc_state     = $calculation_state,
             c_last_invalidation = now() - interval '1 day'
       WHERE c_program_id = $program_id
    """.command)(state, pid).void)

  def selectCalculationStates: IO[Map[Observation.Id, CalculationState]] =
    withSession: session =>
      val states: Query[Void, (Observation.Id, CalculationState)] = sql"""
        SELECT
          c_observation_id,
          c_obscalc_state
        FROM
          t_obscalc
      """.query(lucuma.odb.util.Codecs.observation_id *: lucuma.odb.util.Codecs.calculation_state)

      session.execute(states).map(_.toMap)

  private def deadlineString(deadline: Option[Timestamp]): String =
    deadline
      .foldMap(ts => s"submissionDeadlineDefault: \"${ts.isoFormat}\"")

  private def geminiPartnerListInput(
    partners: List[(Partner, Option[Timestamp])]
  ): String =
    partners.map((p, d) =>
      s"""
        {
          geminiPartner: ${p.tag.toScreamingSnakeCase}
          ${d.foldMap(ts => s"submissionDeadlineOverride: \"${ts.isoFormat}\"")}
        }
      """
    ).mkString("[", ", ", "]")

  def createGeminiCallForProposalsAs(
     user:        User,
     callType:    GeminiCallForProposalsType = GeminiCallForProposalsType.RegularSemester,
     semester:    Semester             = Semester.unsafeFromString("2025A"),
     activeStart: LocalDate            = LocalDate.parse("2025-02-01"),
     activeEnd:   LocalDate            = LocalDate.parse("2025-07-31"),
     deadline:    Option[Timestamp]    = Timestamp.Max.some,
     partners:    List[(Partner, Option[Timestamp])] = List((Partner.US, none)),
     otherGemini: Option[String]       = None
  ): IO[CallForProposals.Id] =
    query(user, s"""
      mutation {
        createCallForProposals(
          input: {
            SET: {
              semester:    "${semester.format}"
              activeStart: "${activeStart.format(DateTimeFormatter.ISO_DATE)}"
              activeEnd:   "${activeEnd.format(DateTimeFormatter.ISO_DATE)}"
              ${deadlineString(deadline)}
              partners: ${geminiPartnerListInput(partners)}
              gemini: {
                type: ${callType.tag.toScreamingSnakeCase}
                ${otherGemini.getOrElse("")}
              }
            }
          }
        ) {
          callForProposals {
            id
          }
        }
      }
    """
    ).flatMap { js =>
      js.hcursor
        .downFields("createCallForProposals", "callForProposals", "id")
        .as[CallForProposals.Id]
        .leftMap(f => new RuntimeException(f.message))
        .liftTo[IO]
    }

  def createSubaruCallForProposalsAs(
     user:        User,
     semester:    Semester               = Semester.unsafeFromString("2025A"),
     activeStart: LocalDate              = LocalDate.parse("2025-02-01"),
     activeEnd:   LocalDate              = LocalDate.parse("2025-07-31"),
     deadline:    Option[Timestamp]      = Timestamp.Max.some,
     partners:    List[(Partner, Option[Timestamp])] = List((Partner.US, none)),
     subaruType:  SubaruCallForProposalsType     = SubaruCallForProposalsType.Normal,
     instruments: List[SubaruInstrument] = Nil,
     otherGemini: Option[String]         = None
  ): IO[CallForProposals.Id] =
    query(user, s"""
      mutation {
        createCallForProposals(
          input: {
            SET: {
              semester:    "${semester.format}"
              activeStart: "${activeStart.format(DateTimeFormatter.ISO_DATE)}"
              activeEnd:   "${activeEnd.format(DateTimeFormatter.ISO_DATE)}"
              ${deadlineString(deadline)}
              partners: ${geminiPartnerListInput(partners)}
              subaru: {
                type: ${subaruType.tag.toScreamingSnakeCase}
                ${if instruments.isEmpty then "" else instruments.map(_.tag.toScreamingSnakeCase).mkString("instruments: [ ", ", ", "]")}
              }
            }
          }
        ) {
          callForProposals {
            id
          }
        }
      }
    """
    ).map:
      _.hcursor
       .downFields("createCallForProposals", "callForProposals", "id")
       .require[CallForProposals.Id]

  def createKeckCallForProposalsAs(
     user:        User,
     semester:    Semester               = Semester.unsafeFromString("2025A"),
     activeStart: LocalDate              = LocalDate.parse("2025-02-01"),
     activeEnd:   LocalDate              = LocalDate.parse("2025-07-31"),
     deadline:    Option[Timestamp]      = Timestamp.Max.some,
     partners:    List[(Partner, Option[Timestamp])] = List((Partner.US, none)),
     instruments: List[KeckInstrument]   = Nil
  ): IO[CallForProposals.Id] =
    query(user, s"""
      mutation {
        createCallForProposals(
          input: {
            SET: {
              semester:    "${semester.format}"
              activeStart: "${activeStart.format(DateTimeFormatter.ISO_DATE)}"
              activeEnd:   "${activeEnd.format(DateTimeFormatter.ISO_DATE)}"
              ${deadlineString(deadline)}
              partners: ${geminiPartnerListInput(partners)}
              keck: {
                ${if instruments.isEmpty then "" else instruments.map(_.tag.toScreamingSnakeCase).mkString("instruments: [ ", ", ", "]")}
              }
            }
          }
        ) {
          callForProposals {
            id
          }
        }
      }
    """
    ).map:
      _.hcursor
       .downFields("createCallForProposals", "callForProposals", "id")
       .require[CallForProposals.Id]

  def updateCallForProposalsAs(
    user: User,
    id: CallForProposals.Id,
    set: String
  ): IO[Unit] =
    query(user, s"""
      mutation {
        updateCallsForProposals(
          input: {
            WHERE: {
              id: { EQ: "$id" }
            }
            SET: $set
          }
        ) {
          callsForProposals {
            id
          }
        }
      }
    """).void

  def createProgramAs(user: User, name: String = null, clientOption: ClientOption = ClientOption.Default): IO[Program.Id] =
    query(user, s"mutation { createProgram(input: { SET: { name: ${Option(name).asJson} } }) { program { id } } }", client = clientOption).flatMap { js =>
      js.hcursor
        .downFields("createProgram", "program", "id")
        .as[Program.Id]
        .leftMap(f => new RuntimeException(f.message))
        .liftTo[IO]
    }

  def setConfigurationRequestStatusAs(user: User, rid: ConfigurationRequest.Id, status: ConfigurationRequestStatus): IO[Unit] =
    query(
      user,
      s"""
        mutation {
          updateConfigurationRequests(
            input: {
              SET: { status: ${status.tag.toUpperCase} }
              WHERE: { id: { EQ: ${rid.asJson} } }
            }
          ) {
            requests { id }
          }
        }
      """
    ).void

  def setProgramActiveAs(user: User, pid: Program.Id, activeStart: LocalDate, activeEnd: LocalDate): IO[Unit] =
    query(
      user,
      s"""
        mutation {
          updatePrograms(
            input: {
              SET: {
                activeStart: "${activeStart.toString}"
                activeEnd:   "${activeEnd.toString}"
              }
              WHERE: { id: { EQ: ${pid.asJson} } }
            }
          ) {
            programs { id }
          }
        }
      """
    ).void

  def createProgramWithPiAffiliation(
    pi: User,
    piPartnerLink: PartnerLink,
    programName: String = null
  ): IO[Program.Id] =
    for
      pid    <- createProgramAs(pi, programName)
      piPuid <- piProgramUserIdAs(pi, pid)
      _      <- updateProgramUserAs(pi, piPuid, piPartnerLink)
    yield pid

  def createProgramWithNonPartnerPi(pi: User, programName: String = null): IO[Program.Id] =
    createProgramWithPiAffiliation(pi, PartnerLink.HasNonPartner, programName)

  def createProgramWithUsPi(pi: User, programName: String = null): IO[Program.Id] =
    createProgramWithPiAffiliation(pi, PartnerLink.HasGeminiPartner(Partner.US), programName)

  def createProgramWithCaPi(pi: User, programName: String = null): IO[Program.Id] =
    createProgramWithPiAffiliation(pi, PartnerLink.HasGeminiPartner(Partner.CA), programName)

  def createProgramNoteAs(
    user:      User,
    pid:       Program.Id,
    title:     String,
    text:      Option[String]    = none,
    isPrivate: Option[Boolean]   = none,
    existence: Option[Existence] = none
  ): IO[ProgramNote.Id] =
    val props = List(
      s"""title: "$title"""".some,
      text.map(t => s"""text: "$t""""),
      isPrivate.map(b => s"isPrivate: $b"),
      existence.map(e => s"""existence: ${e.tag.toUpperCase}""")
    ).flatten.mkString("{\n", "\n", "}\n")

    query(
      user  = user,
      query = s"""
        mutation {
          createProgramNote(
            input: {
              programId: "$pid"
              SET: $props
            }
          ) {
            programNote {
              id
              title
              text
              isPrivate
              existence
            }
          }
        }
      """
    ).flatMap: json =>
      val c = json.hcursor.downFields("createProgramNote", "programNote")
      (
        for
          i <- c.downField("id").as[ProgramNote.Id]
          t <- c.downField("title").as[String]
          x <- c.downField("text").as[String]
          p <- c.downField("isPrivate").as[Boolean]
          e <- c.downField("existence").as[Existence]
        yield (i, (t, x, p, e))
      )
        .leftMap(f => new RuntimeException(f.message))
        .liftTo[IO]
        .flatTap: (_, res) =>
          assertEquals(
            res,
            (title, text.orNull, isPrivate.getOrElse(false), existence.getOrElse(Existence.Present))
          ).pure
        .map(_._1)

  def createTargetWithProfileAs(
    user:     User,
    pid:      Program.Id,
    profile:  String = PointBandNormalizedProfile
  ): IO[Target.Id] =
    query(
      user  = user,
      query =
      s"""
        mutation {
          createTarget(input: {
            programId: ${pid.asJson},
            SET: {
              name: "V1647 Orionis"
              sidereal: {
                ra: { hms: "05:46:13.137" },
                dec: { dms: "-00:06:04.89" },
                epoch: "J2000.0",
                properMotion: {
                  ra: {
                    milliarcsecondsPerYear: 0.918
                  },
                  dec: {
                    milliarcsecondsPerYear: -1.057
                  },
                },
                radialVelocity: {
                  kilometersPerSecond: 27.58
                },
                parallax: {
                  milliarcseconds: 2.422
                }
              },
              $profile
            }
          }) {
            target {
              id
            }
          }
        }
      """
    ).map(
      _.hcursor.downFields("createTarget", "target", "id").require[Target.Id]
    )

  val PointBandNormalizedProfile: String = """
    sourceProfile: {
      point: {
        bandNormalized: {
          sed: {
            stellarLibrary: O5_V
          },
          brightnesses: [
            {
              band: J,
              value: 14.74,
              units: VEGA_MAGNITUDE
            },
            {
              band: V,
              value: 18.1,
              units: VEGA_MAGNITUDE
            }
          ]
        }
      }
    }
  """

  val PointEmissionLinesProfile: String = """
    sourceProfile: {
      point: {
        emissionLines: {
          lines: [
            {
              wavelength: {micrometers: 0.5 },
              lineWidth: 801,
              lineFlux: {
                value: 1e-12,
                units: ERG_PER_S_PER_CM_SQUARED
              }
            },
            {
              wavelength: {micrometers: 0.65 },
              lineWidth: 850,
              lineFlux: {
                value: 1e-13,
                units: ERG_PER_S_PER_CM_SQUARED
              }
            }
          ],
          fluxDensityContinuum: {
            value: 1e-15,
            units: ERG_PER_S_PER_CM_SQUARED_PER_A
          }
        }
      }
    }
  """

  val PointEmissionLinesProfileNoLines: String = """
    sourceProfile: {
      point: {
        emissionLines: {
          lines: [
          ],
          fluxDensityContinuum: {
            value: 1e-15,
            units: ERG_PER_S_PER_CM_SQUARED_PER_A
          }
        }
      }
    }
  """

  val UniformEmissionLinesProfile: String = """
    sourceProfile: {
      uniform: {
        emissionLines: {
          lines: [
            {
              wavelength: {micrometers: 0.5 },
              lineWidth: 801,
              lineFlux: {
                value: 1e-12,
                units: ERG_PER_S_PER_CM_SQUARED_PER_ARCSEC_SQUARED
              }
            },
            {
              wavelength: {micrometers: 0.65 },
              lineWidth: 850,
              lineFlux: {
                value: 1e-13,
                units:ERG_PER_S_PER_CM_SQUARED_PER_ARCSEC_SQUARED
              }
            }
          ],
          fluxDensityContinuum: {
            value: 1e-15,
            units: ERG_PER_S_PER_CM_SQUARED_PER_A_PER_ARCSEC_SQUARED
          }
        }
      }
    }
  """

  val UniformEmissionLinesProfileNoLines: String = """
    sourceProfile: {
      uniform: {
        emissionLines: {
          lines: [
          ],
          fluxDensityContinuum: {
            value: 1e-15,
            units: ERG_PER_S_PER_CM_SQUARED_PER_A_PER_ARCSEC_SQUARED
          }
        }
      }
    }
  """

  def gaussianBandNormalizedProfile(fwhm: Angle): String = s"""
    sourceProfile: {
      gaussian: {
        fwhm: {
          microarcseconds: ${fwhm.toMicroarcseconds}
        },
        spectralDefinition: {
          bandNormalized: {
            sed: {
              stellarLibrary: O5_V
            },
            brightnesses: [
              {
                band: J,
                value: 14.74,
                units: VEGA_MAGNITUDE
              },
              {
                band: V,
                value: 18.1,
                units: VEGA_MAGNITUDE
              }
            ]
          }
        }
      }
    }
  """

  def fetchPid(user: User, pro: ProposalReference): IO[Program.Id] =
    query(user, s"""
      query { program(proposalReference: "${pro.label}") { id } }
    """).flatMap { js =>
      js.hcursor
        .downFields("program", "id")
        .as[Program.Id]
        .leftMap(f => new RuntimeException(f.message))
        .liftTo[IO]
    }

  def fetchPid(user: User, prg: ProgramReference): IO[Program.Id] =
    query(user, s"""
      query { program(programReference: "${prg.label}") { id } }
    """).flatMap { js =>
      js.hcursor
        .downFields("program", "id")
        .as[Program.Id]
        .leftMap(f => new RuntimeException(f.message))
        .liftTo[IO]
    }

  def fetchProposalReference(user: User, pid: Program.Id): IO[Option[ProposalReference]] =
    query(user, s"""
      query {
        program(programId: "$pid") {
          proposal {
            reference { label }
          }
        }
      }
    """).flatMap { js =>
      js.hcursor
        .downFields("program", "proposal", "reference", "label")
        .as[Option[ProposalReference]]
        .leftMap(f => new RuntimeException(f.message))
        .liftTo[IO]
    }

  def fetchProgramReference(user: User, pid: Program.Id): IO[Option[ProgramReference]] =
    query(user, s"""
      query { program(programId: "$pid") { reference { label } } }
    """).flatMap { js =>
      js.hcursor
        .downFields("program", "reference", "label")
        .success
        .traverse(_.as[ProgramReference])
        .leftMap(f => new RuntimeException(f.message))
        .liftTo[IO]
    }

  def fetchOid(user: User, obs: ObservationReference): IO[Observation.Id] =
    query(user, s"""
      query { observation(observationReference: "${obs.label}") { id } }
    """).flatMap { js =>
      js.hcursor
        .downFields("observation", "id")
        .as[Observation.Id]
        .leftMap(f => new RuntimeException(f.message))
        .liftTo[IO]
    }

  def setProgramReference(user: User, pid: Program.Id, set: String): IO[Option[ProgramReference]] =
    query(
      user,
      s"""
        mutation {
          setProgramReference(input: {
            programId: "$pid"
            SET: { $set }
          }) {
            reference { label }
          }
        }
      """
    ).flatMap {
      _.hcursor
       .downFields("setProgramReference", "reference", "label")
       .success
       .traverse(_.as[ProgramReference])
       .leftMap(f => new RuntimeException(f.message))
       .liftTo[IO]
    }

  def addQueueProposal(user: User, pid: Program.Id, cid: CallForProposals.Id): IO[Unit] =
    addProposal(
      user,
      pid,
      cid.some,
      s"""
        queue: {
          minPercentTime: 0
          considerForBand3: DO_NOT_CONSIDER
        }
      """.some
    )

  def addDemoScienceProposal(user: User, pid: Program.Id, cid: CallForProposals.Id): IO[Unit] =
    addProposal(
      user,
      pid,
      cid.some,
      s"""
        demoScience: {
          minPercentTime: 0
        }
      """.some
    )

  def addProposal(
    user: User,
    pid: Program.Id,
    callId: Option[CallForProposals.Id] = None,
    callProps: Option[String] = None
  ): IO[Unit] =
    val props = callProps.getOrElse("queue: { considerForBand3: DO_NOT_CONSIDER }")
    expect(
      user = user,
      query = s"""
        mutation {
          createProposal(
            input: {
              programId: "$pid"
              SET: {
                category: GALACTIC_OTHER
                ${callId.fold("")(c => s"callId: \"$c\"")}
                gemini: {
                  $props
                }
              }
            }
          ) {
            proposal {
              category
            }
          }
        }
      """,
      expected =
        Json.obj(
          "createProposal" -> Json.obj(
            "proposal" -> Json.obj(
              "category" -> "GALACTIC_OTHER".asJson
            )
          )
        ).asRight
    )

  def setCallId(user: User, pid: Program.Id, cid: CallForProposals.Id): IO[Unit] =
    query(
      user,
      s"""
        mutation {
          updateProposal(
            input: {
              programId: "$pid",
              SET: {
                callId: "$cid"
              }
            }
          ) {
            proposal { category }
          }
        }
      """
    ).void

  def getProprietaryMonths(
    user: User,
    pid:  Program.Id
  ): IO[Option[NonNegInt]] =
    query(user, s"""
      query {
        program(programId: "$pid") {
          goa { proprietaryMonths }
        }
      }
    """).flatMap: js =>
      js.hcursor
        .downFields("program", "goa", "proprietaryMonths")
        .success
        .traverse(_.as[Int].map(NonNegInt.unsafeFrom))
        .leftMap(f => new RuntimeException(f.message))
        .liftTo[IO]

  def getActivePeriod(
    user: User,
    pid:  Program.Id
  ): IO[DateInterval] =
    query(
      user  = user,
      query = s"""
        query {
          program(programId: "$pid") {
            active {
              start
              end
            }
          }
        }
      """
    ).flatMap: js =>
      val interval = js.hcursor.downFields("program", "active")
      (for
        s <- interval.downField("start").as[LocalDate]
        e <- interval.downField("end").as[LocalDate]
      yield DateInterval.between(s, e)).leftMap(f => new RuntimeException(f.message)).liftTo[IO]

  /**
   * Gives the program the title and abstract that proposal submission requires.
   */
  def setProgramTitleAndAbstractAs(
    user:     User,
    pid:      Program.Id,
    title:    Option[String] = "Test Proposal Title".some,
    abstrakt: Option[String] = "Test proposal abstract.".some
  ): IO[Unit] =
    val fields = List(
      title.map(t => s"""name: "$t""""),
      abstrakt.map(a => s"""description: "$a"""")
    ).flattenOption.mkString("\n                ")
    query(
      user,
      s"""
        mutation {
          updatePrograms(
            input: {
              SET: {
                $fields
              }
              WHERE: { id: { EQ: ${pid.asJson} } }
            }
          ) {
            programs { id }
          }
        }
      """
    ).void

  /**
   * Inserts a proposal attachment row directly.  The upload route is an HTTP
   * endpoint backed by S3, which these tests do not stand up; submission only
   * cares that a row of the type exists.
   */
  def addProposalAttachmentAs(pid: Program.Id, attachmentType: AttachmentType): IO[Unit] =
    val fileName = s"${attachmentType.tag}.pdf"
    withSession: s =>
      s.execute(
        sql"""
          INSERT INTO t_attachment (c_program_id, c_attachment_type, c_file_name, c_file_size, c_remote_path)
          SELECT $program_id, $attachment_type, $text, 0, $text
          WHERE NOT EXISTS (
            SELECT 1 FROM t_attachment
            WHERE c_program_id = $program_id AND c_attachment_type = $attachment_type
          )
        """.command
      )((pid, attachmentType, fileName, s"remote/$fileName", pid, attachmentType)).void

  /**
   * The program-level prerequisites for submission: title, abstract, and the
   * science and team attachments.
   */
  def addProposalPrerequisitesAs(
    user:                  User,
    pid:                   Program.Id,
    includeTitle:          Boolean = true,
    includeAbstract:       Boolean = true,
    includeScienceAttachment: Boolean = true,
    includeTeamAttachment:    Boolean = true
  ): IO[Unit] =
    for
      js       <- query(user, s"""query { program(programId: "$pid") { name description } }""")
      cursor    = js.hcursor.downField("program")
      // Fill in only what is missing: a test that set its own title or abstract
      // is usually saying something about them.
      needTitle = includeTitle && cursor.downField("name").as[Option[String]].toOption.flatten.isEmpty
      needAbs   = includeAbstract && cursor.downField("description").as[Option[String]].toOption.flatten.isEmpty
      _        <- setProgramTitleAndAbstractAs(
                    user,
                    pid,
                    title    = Option.when(needTitle)("Test Proposal Title"),
                    abstrakt = Option.when(needAbs)("Test proposal abstract.")
                  ).whenA(needTitle || needAbs)
      _        <- addProposalAttachmentAs(pid, AttachmentType.Science).whenA(includeScienceAttachment)
      _        <- addProposalAttachmentAs(pid, AttachmentType.Team).whenA(includeTeamAttachment)
    yield ()

  def addPartnerSplits(
    user: User,
    pid: Program.Id,
    proposalType: String = "queue",
    partnerSplits: List[(Partner, Int)] = List((Partner.US, 70), (Partner.CA, 30))
  ): IO[Unit] =
    val splitsList = partnerSplits.map((p, v) =>
      s"""
        {
          partner: ${p.tag.toScreamingSnakeCase}
          percent: $v
        }
      """
    ).mkString("[", ",", "]")
    query(user, s"""
      mutation {
        updateProposal(
          input: {
            programId: "$pid"
            SET: {
              gemini: {
                $proposalType: {
                  partnerSplits: $splitsList
                }
              }
            }
          }
        ) {
          proposal { category }
        }
      }
    """).void

  /**
   * Moves the proposal to `status`, first supplying the program-level pieces
   * submission requires -- a title, an abstract and the proposal attachments --
   * so that suites concerned with something else need not set them up.
   * Observations and investigators are left to the caller, since those are
   * usually what such suites are arranging themselves.
   */
  def setProposalStatus(user: User, pid: Program.Id, status: String): IO[(Option[ProgramReference], Option[ProposalReference])] =
    addProposalPrerequisitesAs(user, pid) *>
    queryIor(user,  s"""
        mutation {
          setProposalStatus(
            input: {
              programId: "$pid"
              status: $status
            }
          ) {
            program {
              reference { label }
              proposal { reference { label } }
            }
          }
        }
      """
    ).flatMap {  ior =>

      def handle(js: Json) =
        val programCursor = js.hcursor.downFields("setProposalStatus", "program")
        (for {
          prog <- programCursor.downFields("reference", "label").success.traverse(_.as[ProgramReference])
          prop <- programCursor.downFields("proposal", "reference", "label").success.traverse(_.as[ProposalReference])
        } yield (prog, prop)).leftMap(f => new RuntimeException(f.message)).liftTo[IO]

      ior match
        case Ior.Left(a) => IO.raiseError(new RuntimeException(a.toList.mkString))
        case Ior.Right(b) => handle(b)
        case Ior.Both(a, b) => handle(b)

    }

  def submitProposal(user: User, pid: Program.Id): IO[ProposalReference] =
    setProposalStatus(user, pid, "SUBMITTED").map(_._2.get) // should have a proposal reference now.

  def unsubmitProposal(user: User, pid: Program.Id): IO[Option[ProposalReference]] =
    setProposalStatus(user, pid, "NOT_SUBMITTED").map(_._2)

  def acceptProposal(user: User, pid: Program.Id): IO[Option[ProgramReference]] =
    setProposalStatus(user, pid, "ACCEPTED").map(_._1)

  def deleteProposal(user: User, pid: Program.Id): IO[Boolean] =
    query(user, s"""
      mutation {
        deleteProposal(
          input: {
            programId: "$pid"
          }
        ) {
          result
        }
      }
    """).flatMap { js =>
      js.hcursor.downFields("deleteProposal", "result").as[Boolean].leftMap(f => new RuntimeException(f.message)).liftTo[IO]
    }

  def createObservationAs(user: User, pid: Program.Id, tids: Target.Id*): IO[Observation.Id] =
    createObservationAs(user, pid, None, tids*)

  def createGmosNorthImagingObservationAs(user: User, pid: Program.Id, tids: Target.Id*): IO[Observation.Id] =
    createGmosNorthImagingObservationAs(user, pid, ImageQuality.Preset.PointEight, tids*)

  def createGmosNorthImagingObservationAs(
    user:    User,
    pid:     Program.Id,
    iq:      ImageQuality.Preset = ImageQuality.Preset.PointEight,
    tids:    Target.Id*
  ): IO[Observation.Id] =
    createObservationWithSpatialOffsets(user, pid, ObservingModeType.GmosNorthImaging, iq, None, tids*)

  def createGmosSouthImagingObservationAs(user: User, pid: Program.Id, tids: Target.Id*): IO[Observation.Id] =
    createGmosSouthImagingObservationAs(user, pid, ImageQuality.Preset.PointEight, tids*)

  def createGmosSouthImagingObservationAs(
    user:    User,
    pid:     Program.Id,
    iq:      ImageQuality.Preset = ImageQuality.Preset.PointEight,
    tids:    Target.Id*
  ): IO[Observation.Id] =
    createObservationWithSpatialOffsets(user, pid, ObservingModeType.GmosSouthImaging, iq, None, tids*)

  def createFlamingos2LongSlitObservationAs(user: User, pid: Program.Id, tids: Target.Id*): IO[Observation.Id] =
    createFlamingos2LongSlitObservationAs(user, pid, ImageQuality.Preset.PointEight, None, tids*)

  def createFlamingos2LongSlitObservationAs(
    user:    User,
    pid:     Program.Id,
    iq:      ImageQuality.Preset = ImageQuality.Preset.PointEight,
    offsets: Option[String] = None,
    tids:    Target.Id*
    ): IO[Observation.Id] =
    createObservationWithSpatialOffsets(user, pid, ObservingModeType.Flamingos2LongSlit, iq, offsets, tids*)

  def createFlamingos2ImagingObservationAs(user: User, pid: Program.Id, tids: Target.Id*): IO[Observation.Id] =
    createObservationWithSpatialOffsets(user, pid, ObservingModeType.Flamingos2Imaging, ImageQuality.Preset.PointEight, None, tids*)

  def createGnirsImagingObservationAs(user: User, pid: Program.Id, tids: Target.Id*): IO[Observation.Id] =
    createGnirsImagingObservationAs(user, pid, None, tids*)

  // The spiral dither generator's seed is always pinned so the generated science
  // offsets — and hence AGS guide-star/pos-angle selection — are deterministic. An
  // explicit `seed` overrides the DefaultImagingDitherSeed; `None` uses the default.
  def createGnirsImagingObservationAs(user: User, pid: Program.Id, seed: Option[Long], tids: Target.Id*): IO[Observation.Id] =
    createObservationWithSpatialOffsets(user, pid, ObservingModeType.GnirsImaging, ImageQuality.Preset.PointEight, seed.map(_.toString), tids*)

  def createGnirsLongSlitObservationAs(user: User, pid: Program.Id, tids: Target.Id*): IO[Observation.Id] =
    createObservationWithSpatialOffsets(user, pid, ObservingModeType.GnirsLongSlit, ImageQuality.Preset.PointEight, None, tids*)

  def createGnirsIfuObservationAs(user: User, pid: Program.Id, tids: Target.Id*): IO[Observation.Id] =
    createObservationWithSpatialOffsets(user, pid, ObservingModeType.GnirsIfu, ImageQuality.Preset.PointEight, None, tids*)

  def createIgrins2LongSlitObservationAs(user: User, pid: Program.Id, tids: Target.Id*): IO[Observation.Id] =
    createObservationWithSpatialOffsets(user, pid, ObservingModeType.Igrins2LongSlit, ImageQuality.Preset.PointEight, None, tids*)

  def createIgrins2LongSlitObservationAs(user: User, pid: Program.Id, offsets: Option[String], tids: Target.Id*): IO[Observation.Id] =
    createObservationWithSpatialOffsets(user, pid, ObservingModeType.Igrins2LongSlit, ImageQuality.Preset.PointEight, offsets, tids*)

  def createGhostIfuObservationAs(user: User, pid: Program.Id, offsets: Option[String], tids: Target.Id*): IO[Observation.Id] =
    createObservationWithSpatialOffsets(user, pid, ObservingModeType.GhostIfu, ImageQuality.Preset.PointEight, offsets, tids*)

  def createVisitorModeObservationAs(user: User, pid: Program.Id, mode: VisitorObservingModeType, tids: Target.Id*): IO[Observation.Id] =
    createObservationWithSpatialOffsets(user, pid, mode, ImageQuality.Preset.PointEight, None, tids*)

  def createExchangeModeObservationAs(user: User, pid: Program.Id, mode: ExchangeObservingModeType, tids: Target.Id*): IO[Observation.Id] =
    createObservationAs(user, pid, mode.some, tids*)

  private def createObservationWithSpatialOffsets(
    user:          User,
    pid:           Program.Id,
    observingMode: ObservingModeType,
    iq:            ImageQuality.Preset,
    offsets:       Option[String],
    tids:          Target.Id*
  ): IO[Observation.Id] =
    query(
      user = user,
      query =
        s"""
          mutation {
            createObservation(input: {
            programId: ${pid.asJson},
              SET: {
                targetEnvironment: {
                  asterism: ${tids.asJson}
                }
                scienceRequirements: ${scienceRequirementsObject(observingMode)}
                observingMode: ${observingModeWithSpatialOffsets(observingMode, offsets)}
                constraintSet: {
                  imageQuality: ${iq.tag.toScreamingSnakeCase}
                }
              }
            }) {
              observation {
                id
              }
            }
          }
        """
    ).map(_.hcursor.downFields("createObservation", "observation", "id").require[Observation.Id])

  private def idsWhere[A: Decoder](user: User, field: String, where: String): IO[List[A]] =
    query(
      user,
      s"""
         query {
          $field(WHERE: { $where }) {
            matches {
              id
            }
          }
        }
      """
    ).flatMap { json =>
      json.hcursor.downFields(field, "matches").values.toList.flatten.traverse { json =>
        json.hcursor.downField("id").as[A]
      }
      .leftMap(f => new RuntimeException(f.message))
      .liftTo[IO]
    }

  def observationsWhere(user: User, where: String): IO[List[Observation.Id]] =
    idsWhere[Observation.Id](user, "observations", where)

  def configurationRequestsWhere(user: User, where: String): IO[List[ConfigurationRequest.Id]] =
    idsWhere[ConfigurationRequest.Id](user, "configurationRequests", where)

  def programsWhere(user: User, where: String): IO[List[Program.Id]] =
    idsWhere[Program.Id](user, "programs", where)

  def setObservationExistence(
    user: User,
    oid:  Observation.Id,
    existence: Existence
  ): IO[Unit] =
    expect(
      user = user,
      query = s"""
        mutation {
          updateObservations(
            input: {
              WHERE: {
                id: {
                  EQ: ${oid.asJson}
                }
              }
              SET: {
                existence: ${existence.tag.toUpperCase}
              }
              includeDeleted: true
            }
          ) {
            observations {
              id
              existence
            }
          }
        }
      """,
      expected = json"""
        {
          "updateObservations": {
            "observations": [
              { "id": $oid, "existence": ${existence.tag.toUpperCase} }
            ]
          }
        }
      """.asRight
    )

  def deleteObservation(
    user: User,
    oid:  Observation.Id
  ): IO[Unit] =
    setObservationExistence(user, oid, Existence.Deleted)

  def restoreObservation(
    user: User,
    oid:  Observation.Id
  ): IO[Unit] =
    setObservationExistence(user, oid, Existence.Present)

  def setScienceBandAs(user: User, oid: Observation.Id, band: Option[ScienceBand]): IO[Unit] =
    query(
      user,
      s"""
        mutation {
          updateObservations(
            input: {
              SET: {
                scienceBand: ${band.map(_.tag.toScreamingSnakeCase).getOrElse("null")}
              }
              WHERE: {
                id: { EQ: "$oid" }
              }
            }
          ) {
            observations {
              id
            }
          }
        }
      """
    ).void

  protected def scienceRequirementsObject(observingMode: ObservingModeType): String =
    observingMode match
      case ObservingModeType.Flamingos2LongSlit =>
        """{
          exposureTimeMode: {
            signalToNoise: {
              value: 100.0
              at: { nanometers: 1210 }
            }
          }
          spectroscopy: {
            wavelength: { nanometers: 1200 }
            resolution: 100
            wavelengthCoverage: { nanometers: 20 }
            focalPlane: SINGLE_SLIT
            focalPlaneAngle: { microarcseconds: 0 }
          }
        }"""
      case ObservingModeType.Flamingos2Mos =>
        """{
          exposureTimeMode: {
            signalToNoise: {
              value: 100.0
              at: { nanometers: 1210 }
            }
          }
          spectroscopy: {
            wavelength: { nanometers: 1200 }
            resolution: 100
            wavelengthCoverage: { nanometers: 20 }
            focalPlane: MULTIPLE_SLIT
            focalPlaneAngle: { microarcseconds: 0 }
          }
        }"""
      case ObservingModeType.GhostIfu         =>
        """{
          exposureTimeMode: {
            timeAndCount: {
              time: { seconds: 1.0 }
              count: 5
              at: { nanometers: 500 }
            }
          }
          spectroscopy: {
            wavelength: { nanometers: 500 }
            resolution: 100
            wavelengthCoverage: { nanometers: 20 }
            focalPlane: IFU
            focalPlaneAngle: { microarcseconds: 0 }
          }
        }"""
      case ObservingModeType.Flamingos2Imaging =>
        """{
          exposureTimeMode: {
            signalToNoise: {
              value: 100.0
              at: { nanometers: 1210 }
            }
          }
          imaging: {
            minimumFov: {
              arcseconds: 100
            },
            narrowFilters: false
            broadFilters: false
            combinedFilters: true
          }
        }"""
      case ObservingModeType.GmosNorthImaging =>
        """{
          exposureTimeMode: {
            signalToNoise: {
              value: 100.0
              at: { nanometers: 1210 }
            }
          }
          imaging: {
            minimumFov: {
              arcseconds: 100
            },
            narrowFilters: false
            broadFilters: false
            combinedFilters: true
          }
        }"""
      case ObservingModeType.GmosSouthImaging =>
        """{
          exposureTimeMode: {
            signalToNoise: {
              value: 100.0
              at: { nanometers: 1210 }
            }
          }
          imaging: {
            minimumFov: {
              arcseconds: 100
            },
            narrowFilters: false
            broadFilters: false
            combinedFilters: true
          }
        }"""
      case ObservingModeType.GmosNorthLongSlit |
           ObservingModeType.GmosSouthLongSlit |
           ObservingModeType.GmosNorthMos      |
           ObservingModeType.GmosSouthMos      |
           ObservingModeType.GmosNorthIfu      |
           ObservingModeType.GmosSouthIfu      =>
        val focalPlane = observingMode match
          case ObservingModeType.GmosNorthMos | ObservingModeType.GmosSouthMos => "MULTIPLE_SLIT"
          case _                                                              => "SINGLE_SLIT"
        s"""{
            exposureTimeMode: {
              signalToNoise: {
                value: 100.0
                at: { nanometers: 510 }
              }
            }
            spectroscopy: {
              wavelength: { nanometers: 500 }
              resolution: 100
              wavelengthCoverage: { nanometers: 20 }
              focalPlane: $focalPlane
              focalPlaneAngle: { microarcseconds: 0 }
            }
          }"""
      case ObservingModeType.GnirsImaging =>
        """{
          exposureTimeMode: {
            signalToNoise: {
              value: 100.0
              at: { nanometers: 1250 }
            }
          }
          imaging: {
            minimumFov: {
              arcseconds: 100
            },
            narrowFilters: false
            broadFilters: false
            combinedFilters: true
          }
        }"""
      case ObservingModeType.GnirsLongSlit =>
        """{
          spectroscopy: {
            wavelength: { nanometers: 2200 }
            resolution: 1000
            wavelengthCoverage: { nanometers: 200 }
            focalPlane: SINGLE_SLIT
            focalPlaneAngle: { microarcseconds: 0 }
          }
        }"""
      case ObservingModeType.GnirsIfu =>
        """{
          spectroscopy: {
            wavelength: { nanometers: 2200 }
            resolution: 1000
            wavelengthCoverage: { nanometers: 200 }
            focalPlane: IFU
            focalPlaneAngle: { microarcseconds: 0 }
          }
        }"""
      case ObservingModeType.Igrins2LongSlit =>
        """{
          spectroscopy: {
            wavelength: { nanometers: 1700 }
            resolution: 45000
            wavelengthCoverage: { nanometers: 900 }
            focalPlane: SINGLE_SLIT
            focalPlaneAngle: { microarcseconds: 0 }
          }
        }"""
      case VisitorObservingModeType.AlopekeSpeckle    |
           VisitorObservingModeType.AlopekeWideField  |
           VisitorObservingModeType.ZorroSpeckle      |
           VisitorObservingModeType.ZorroWideField    =>
        """{
          exposureTimeMode: {
            timeAndCount: {
              time: { seconds: 30.0 }
              count: 4
              at: { nanometers: 700 }
            }
          }
          imaging: {
            minimumFov: { arcseconds: 1 }
            narrowFilters: false
            broadFilters: false
            combinedFilters: true
          }
        }"""
      case VisitorObservingModeType.MaroonX =>
        """{
          exposureTimeMode: {
            timeAndCount: {
              time: { seconds: 30.0 }
              count: 4
              at: { nanometers: 700 }
            }
          }
          spectroscopy: {
            wavelength: { nanometers: 700 }
            resolution: 80000
            wavelengthCoverage: { nanometers: 200 }
            focalPlane: SINGLE_SLIT
            focalPlaneAngle: { microarcseconds: 0 }
          }
        }"""
      case _ => // TODO: FIX THIS!!!
        """{
          spectroscopy: {
            wavelength: { nanometers: 1700 }
            resolution: 45000
            wavelengthCoverage: { nanometers: 900 }
            focalPlane: SINGLE_SLIT
            focalPlaneAngle: { microarcseconds: 0 }
          }
        }"""


  // Test-support default seed for imaging spatial-dither offset generators. Some
  // imaging modes (GNIRS, Flamingos-2) default to a *randomly*-seeded spiral when
  // no variant is specified, which makes the generated science offsets — and hence
  // AGS pos-angle selection — non-deterministic across runs. We pin the seed here
  // so every imaging observation these helpers create is reproducible.
  val DefaultImagingDitherSeed: Long = 0L

  // A grouped variant with a fixed-seed spiral offset generator of the given size,
  // reproducing each imaging mode's default variant but with a deterministic seed.
  private def pinnedSpiralVariant(sizeArcsec: Int, seed: String = DefaultImagingDitherSeed.toString): String =
    s"""variant: {
              grouped: {
                pattern: { generators: [ {
                  spiral: {
                    size: { arcseconds: $sizeArcsec }
                    seed: $seed
                  }
                } ], segments: [ { generator: 0, purpose: OBJECT } ] }
              }
            }"""

  private def observingModeObject(observingMode: ObservingModeType): String =
    observingMode match
      case ObservingModeType.ScorpioImaging =>
        """{
          scorpioImaging: {
            g: { timeAndCount: { time: { seconds: 10.0 }, count: 2, at: { nanometers: 469 } } }
            r: { timeAndCount: { time: { seconds: 10.0 }, count: 2, at: { nanometers: 622 } } }
            i: { timeAndCount: { time: { seconds: 20.0 }, count: 1, at: { nanometers: 755 } } }
            z: { timeAndCount: { time: { seconds: 20.0 }, count: 1, at: { nanometers: 889 } } }
          }
        }"""

      case ObservingModeType.ScorpioLongSlit =>
        """{
          scorpioLongSlit: {
            fpu: LONG_SLIT_0_54
            g: { timeAndCount: { time: { seconds: 10.0 }, count: 2, at: { nanometers: 469 } } }
            r: { timeAndCount: { time: { seconds: 10.0 }, count: 2, at: { nanometers: 622 } } }
            i: { timeAndCount: { time: { seconds: 20.0 }, count: 1, at: { nanometers: 755 } } }
            z: { timeAndCount: { time: { seconds: 20.0 }, count: 1, at: { nanometers: 889 } } }
          }
        }"""

      case _: DaytimeCalibrationObservingModeType =>
        """{
          daytimeCalibration: {
            instrument: GMOS_NORTH
          }
        }"""

      case e: ExchangeObservingModeType =>
        s"""{
          exchange: {
            keckInstrument: ${if e.observatory === Observatory.Keck then "HIRES" else "null"}
            subaruInstrument: ${if e.observatory === Observatory.Subaru then "FOCAS" else "null"}
            totalRequestTime: { hours: 1 }
          }
        }"""

      case ObservingModeType.Flamingos2Imaging =>
        s"""{
          flamingos2Imaging: {
            filters: [
              { filter: J_LOW },
              { filter: J }
            ]
            ${pinnedSpiralVariant(30)}
          }
        }"""
      case ObservingModeType.Flamingos2LongSlit =>
        """{
          flamingos2LongSlit: {
            disperser: R1200_HK
            filter: J_LOW
            fpu: LONG_SLIT_2
          }
        }"""
      case ObservingModeType.Flamingos2Mos =>
        """{
          flamingos2Mos: {
            disperser: R1200_HK
            filter: J_LOW
            customMask: {
              slitWidth: CUSTOM_WIDTH_2_PIX
            }
          }
        }"""
      case ObservingModeType.GmosNorthImaging =>
        """{
          gmosNorthImaging: {
            filters: [
              { filter: R_PRIME },
              { filter: G_PRIME }
            ]
            variant: {
              grouped: {
              }
            }
          }
        }"""
      case ObservingModeType.GmosNorthMos =>
        """{
          gmosNorthMos: {
            grating: R831_G5302
            filter: R_PRIME
            customMask: {
              slitWidth: CUSTOM_WIDTH_0_50
            }
            centralWavelength: { nanometers: 500 }
          }
        }"""
      case ObservingModeType.GmosSouthImaging =>
        """{
          gmosSouthImaging: {
            filters: [
              { filter: R_PRIME },
              { filter: G_PRIME }
            ]
            variant: {
              grouped: {
              }
            }
          }
        }"""
      case ObservingModeType.GmosNorthLongSlit =>
        """{
          gmosNorthLongSlit: {
            grating: R831_G5302
            filter: R_PRIME
            fpu: LONG_SLIT_0_50
            centralWavelength: { nanometers: 500 }
          }
        }"""
      case ObservingModeType.GmosSouthLongSlit =>
        """{
          gmosSouthLongSlit: {
            grating: B1200_G5321
            filter: R_PRIME
            fpu: LONG_SLIT_0_50
            centralWavelength: { nanometers: 500 }
          }
        }"""
      case ObservingModeType.GmosSouthMos =>
        """{
          gmosSouthMos: {
            grating: B1200_G5321
            filter: R_PRIME
            customMask: {
              slitWidth: CUSTOM_WIDTH_0_50
            }
            centralWavelength: { nanometers: 500 }
          }
        }"""
      // GMOS IFU support will be implemented in a future PR.
      case ObservingModeType.GmosNorthIfu =>
        """{
          gmosNorthIfu: {
            grating: R831_G5302
            filter: R_PRIME
            fpu: TWO_SLITS
            centralWavelength: { nanometers: 500 }
          }
        }"""
      case ObservingModeType.GmosSouthIfu =>
        """{
          gmosSouthIfu: {
            grating: R600_G5324
            filter: R_PRIME
            fpu: TWO_SLITS
            centralWavelength: { nanometers: 500 }
          }
        }"""
      case ObservingModeType.GnirsImaging =>
        s"""{
          gnirsImaging: {
            camera: SHORT_BLUE
            filters: [
              { filter: J },
              { filter: ORDER4 }
            ]
            ${pinnedSpiralVariant(10)}
          }
        }"""
      case ObservingModeType.GnirsLongSlit =>
        """{
          gnirsSpectroscopy: {
            grating: D111
            prism: MIRROR
            camera: SHORT_BLUE
            slit: { fpu: LONG_SLIT_0_30 }
            filter: ORDER3
            centralWavelengths: [
              {
                centralWavelength: { nanometers: 2200 }
                exposureTimeMode: {
                  timeAndCount: {
                    time: { seconds: 30.0 }
                    count: 3
                    at: { nanometers: 2200 }
                  }
                }
              }
            ]
          }
        }"""
      case ObservingModeType.GnirsIfu =>
        """{
          gnirsSpectroscopy: {
            grating: D111
            prism: MIRROR
            camera: SHORT_BLUE
            ifu: { fpu: LOW_RESOLUTION }
            filter: ORDER3
            centralWavelengths: [
              {
                centralWavelength: { nanometers: 2200 }
                exposureTimeMode: {
                  timeAndCount: {
                    time: { seconds: 30.0 }
                    count: 3
                    at: { nanometers: 2200 }
                  }
                }
              }
            ]
          }
        }"""
      case ObservingModeType.Igrins2LongSlit =>
        """{
          igrins2LongSlit: {
            exposureTimeMode: {
              signalToNoise: {
                value: 50.0
                at: { nanometers: 2200 }
              }
            }
          }
        }"""
      case ObservingModeType.GhostIfu =>
        """{
          ghostIfu: {
            resolutionMode: STANDARD
            red: {
              exposureTimeMode: {
                timeAndCount: {
                  time: { seconds: 1.0 }
                  count: 1
                  at: { nanometers: 500 }
                }
              }
            }
            blue: {
              exposureTimeMode: {
                timeAndCount: {
                  time: { seconds: 2.0 }
                  count: 2
                  at: { nanometers: 500 }
                }
              }
            }
          }
        }"""

      case v: VisitorObservingModeType =>
        val extras = v match
          case VisitorObservingModeType.VisitorNorth | VisitorObservingModeType.VisitorSouth =>
            """
            name: "test visitor"
            totalRequestTime: { hours: 1 }"""
          case _ => ""
        s"""{
          visitor: {
            mode: ${v.tag.toScreamingSnakeCase}
            centralWavelength: { nanometers: 2200 }
            agsDiameter: { arcseconds: 1 }
            scienceFovDiameter: { arcseconds: 1 }$extras
          }
        }"""

  private def observingModeWithSpatialOffsets(observingMode: ObservingModeType, offsets: Option[String]): String =
    observingMode match
      case ObservingModeType.GmosNorthImaging =>
        s"""{
          gmosNorthImaging: {
            variant: {
              interleaved: {
                roundUp: true
              }
            }
            filters: [
              { filter: R_PRIME },
              { filter: G_PRIME }
            ]
          }
        }"""
      case ObservingModeType.GmosSouthImaging =>
        s"""{
          gmosSouthImaging: {
            variant: {
              interleaved: {
                roundUp: true
              }
            }
            filters: [
              { filter: R_PRIME },
              { filter: G_PRIME }
            ]
          }
        }"""
      case ObservingModeType.Flamingos2Imaging =>
        s"""{
          flamingos2Imaging: {
            filters: [
              { filter: J_LOW },
              { filter: J }
            ]
            explicitDecker: IMAGING
            explicitReadoutMode: SCIENCE
            variant: {
              grouped: {
                pattern: { generators: [ {
                  enumerated: {
                    values: [
                      { offset: { p: { microarcseconds: 10000000 }, q: { microarcseconds:         0 } } },
                      { offset: { p: { microarcseconds:        0 }, q: { microarcseconds: -10000000 } } }
                    ]
                  }
                } ], segments: [ { generator: 0, purpose: OBJECT } ] }
              }
            }
          }
        }"""
      case ObservingModeType.Flamingos2LongSlit =>
        val offsetsField = offsets.fold("")(offsets => s", explicitTelescopeConfigs: { toSky: $offsets }")
        s"""{
          flamingos2LongSlit: {
            disperser: R1200_HK
            filter: J_LOW
            fpu: LONG_SLIT_2
            $offsetsField
          }
        }"""
      case ObservingModeType.Igrins2LongSlit =>
        val offsetsField = offsets.fold("")(offsets => s", explicitTelescopeConfigs: { alongSlit: $offsets }")
        s"""{
          igrins2LongSlit: {
            exposureTimeMode: {
              signalToNoise: {
                value: 50.0
                at: { nanometers: 2200 }
              }
            }
            $offsetsField
          }
        }"""
      case ObservingModeType.GhostIfu =>
        s"""{
          ghostIfu: {
            resolutionMode: STANDARD
            stepCount: 3
            red: {
              exposureTimeMode: {
                timeAndCount: {
                  time: { seconds: 1.0 }
                  count: 1
                  at: { nanometers: 500 }
                }
              }
            }
            blue: {
              exposureTimeMode: {
                timeAndCount: {
                  time: { seconds: 2.0 }
                  count: 2
                  at: { nanometers: 500 }
                }
              }
            }
          }
        }"""
      case ObservingModeType.GnirsImaging =>
        // For imaging, `offsets` (when present) carries an explicit spiral dither
        // seed; otherwise we fall back to the pinned default. Either way the seed is
        // fixed so the generated science offsets — and hence AGS pos-angle selection
        // — are deterministic (the server-side default seed is random).
        val seed = offsets.getOrElse(DefaultImagingDitherSeed.toString)
        s"""{
          gnirsImaging: {
            camera: SHORT_BLUE
            filters: [
              { filter: J },
              { filter: ORDER4 }
            ]
            ${pinnedSpiralVariant(10, seed)}
          }
        }"""
      case ObservingModeType.GnirsLongSlit =>
        """{
          gnirsSpectroscopy: {
            grating: D111
            prism: MIRROR
            camera: SHORT_BLUE
            slit: { fpu: LONG_SLIT_0_30 }
            filter: ORDER3
            centralWavelengths: [
              {
                centralWavelength: { nanometers: 2200 }
                exposureTimeMode: {
                  timeAndCount: {
                    time: { seconds: 30.0 }
                    count: 3
                    at: { nanometers: 2200 }
                  }
                }
              }
            ]
          }
        }"""
      case ObservingModeType.GnirsIfu =>
        """{
          gnirsSpectroscopy: {
            grating: D111
            prism: MIRROR
            camera: SHORT_BLUE
            ifu: { fpu: LOW_RESOLUTION }
            filter: ORDER3
            centralWavelengths: [
              {
                centralWavelength: { nanometers: 2200 }
                exposureTimeMode: {
                  timeAndCount: {
                    time: { seconds: 30.0 }
                    count: 3
                    at: { nanometers: 2200 }
                  }
                }
              }
            ]
          }
        }"""
      case v: VisitorObservingModeType =>
        val extras = v match
          case VisitorObservingModeType.VisitorNorth | VisitorObservingModeType.VisitorSouth =>
            """
            name: "test visitor"
            totalRequestTime: { hours: 1 }"""
          case _ => ""
        val (agsDiameter, scienceFovDiameter) = v match
          case VisitorObservingModeType.MaroonX => ("{ arcseconds: 60 }", "{ arcseconds: 0.77 }")
          case _                                => ("{ arcseconds: 1 }",  "{ arcseconds: 1 }")
        s"""{
          visitor: {
            mode: ${v.tag.toScreamingSnakeCase}
            centralWavelength: { nanometers: 2200 }
            agsDiameter: $agsDiameter
            scienceFovDiameter: $scienceFovDiameter$extras
          }
        }"""
      case _ => ???

  def createObservationAs(user: User, pid: Program.Id, observingMode: Option[ObservingModeType] = None, tids: Target.Id*): IO[Observation.Id] =
    query(
      user = user,
      query =
        s"""
          mutation {
            createObservation(input: {
            programId: ${pid.asJson},
              SET: {
                targetEnvironment: {
                  asterism: ${tids.asJson}
                }
                ${observingMode.foldMap { m =>
                  s"""
                    scienceRequirements: ${scienceRequirementsObject(m)}
                    observingMode: ${observingModeObject(m)}
                  """
                }}
              }
            }) {
              observation {
                id
              }
            }
          }
        """
    ).map { json =>
      json.hcursor.downFields("createObservation", "observation", "id").require[Observation.Id]
    }

  def createObservationWithBlindOffsetAs(user: User, pid: Program.Id, blindOffsetName: String, tids: Target.Id*): IO[(Observation.Id, Target.Id)] =
    query(
      user = user,
      query =
        s"""
          mutation {
            createObservation(input: {
            programId: ${pid.asJson},
              SET: {
                targetEnvironment: {
                  asterism: ${tids.asJson}
                  blindOffsetTarget: {
                    name: ${blindOffsetName.asJson}
                    sidereal: {
                      ra: { degrees: "12.345" }
                      dec: { degrees: "45.678" }
                      epoch: "J2000.000"
                    }
                    sourceProfile: {
                      point: {
                        bandNormalized: {
                          sed: {
                            stellarLibrary: B5_III
                          }
                          brightnesses: []
                        }
                      }
                    }
                  }
                }
              }
            }) {
              observation {
                id
                targetEnvironment {
                  blindOffsetTarget {
                    id
                  }
                }
              }
            }
          }
        """
    ).map { json =>
      val obs = json.hcursor.downFields("createObservation", "observation")
      val obsId = obs.downField("id").require[Observation.Id]
      val targetId = obs.downField("targetEnvironment").downField("blindOffsetTarget").downField("id").require[Target.Id]
      (obsId, targetId)

    }

  def resetAcquisitionAs(user: User, oid: Observation.Id): IO[Unit] =
    query(
      user  = user,
      query = s"""
        mutation {
          resetAcquisition(input: {
            observationId: "$oid"
          }) {
            observation { id }
          }
        }
      """
    ).void

  def createObservationInGroupAs(user: User, pid: Program.Id, groupId: Option[Group.Id] = None, groupIndex: Option[NonNegShort] = None): IO[Observation.Id] =
    query(
      user = user,
      query =
        s"""
          mutation {
            createObservation(input: {
            programId: ${pid.asJson},
              SET: {
                groupId: ${groupId.asJson}
                groupIndex: ${groupIndex.map(_.value).asJson}
              }
            }) {
              observation {
                id
              }
            }
          }
        """
    ).map { json =>
      json.hcursor.downFields("createObservation", "observation", "id").require[Observation.Id]
    }

  val DefaultSourceProfile: String =
    """
      sourceProfile: {
        point: {
          bandNormalized: {
            sed: {
              stellarLibrary: B5_III
            }
            brightnesses: [
              {
                band: R
                value: 15.0
                units: VEGA_MAGNITUDE
              }
            ]
          }
        }
      }
    """

  def createAllTargetTypesAs(
    user: User,
    pid:  Program.Id,
    sourceProfile: String = DefaultSourceProfile
  ): IO[List[Target.Id]] =
    createUserDefinedEphemerisFor(Ephemeris.Key.Comet("1P")).flatMap: eph =>
      (createSiderealTargetAs(user, pid, sourceProfile = sourceProfile),
      createNonsiderealTargetAs(user, pid, sourceProfile = sourceProfile),
      createNonsiderealTargetWithUserSuppliedEphemerisAs(user, pid, eph, sourceProfile = sourceProfile),
      createOpportunityTargetAs(user, pid, sourceProfile = sourceProfile),
      ).mapN(List(_, _, _, _))

  /** Adds or removes asterism members. */
  def editAsterismAs(user: User, oid: Observation.Id, add: List[Target.Id], del: List[Target.Id]): IO[Unit] =
    query(
      user,
      s"""
        mutation {
          updateAsterisms(input: {
            SET: {
              ${if add.isEmpty then "" else s"ADD: [ ${add.map(t => s"\"$t\"").mkString(",")} ]"}
              ${if del.isEmpty then "" else s"DELETE: [ ${del.map(t => s"\"$t\"").mkString(",")} ]"}
            }
            WHERE: { id: { EQ: ${oid.asJson} } }
          }) {
            observations { id }
          }
        }
      """
    ).void

  def createTargetAs(
    user: User,
    pid:  Program.Id,
    name: String = "No Name",
    sourceProfile: String = DefaultSourceProfile
  ): IO[Target.Id] =
    createSiderealTargetAs(user, pid, name, sourceProfile)

  /** GraphQL input text for a pair of coordinates fields: `ra: { hms: ... }, dec: { dms: ... }`. */
  def coordinatesInput(c: Coordinates): String =
    s"""ra: { hms: "${RightAscension.fromStringHMS.reverseGet(c.ra)}" }, dec: { dms: "${Declination.fromStringSignedDMS.reverseGet(c.dec)}" }"""

  def createSiderealTargetAtAs(
    user:   User,
    pid:    Program.Id,
    coords: Coordinates,
    name:   String = "T"
  ): IO[Target.Id] =
    query(
      user,
      s"""
        mutation {
          createTarget(
            input: {
              programId: ${pid.asJson}
              SET: {
                name: "$name"
                sidereal: {
                  ${coordinatesInput(coords)}
                  epoch: "J2000.000"
                  radialVelocity: { kilometersPerSecond: 0.0 }
                }
                $DefaultSourceProfile
              }
            }
          ) {
            target { id }
          }
        }
      """
    ).flatMap { js =>
      js.hcursor.downField("createTarget").downField("target").downField("id").as[Target.Id]
        .leftMap(f => new RuntimeException(f.message))
        .liftTo[IO]
    }

  def createSiderealTargetAs(
    user: User,
    pid:  Program.Id,
    name: String = "No Name",
    sourceProfile: String = DefaultSourceProfile
  ): IO[Target.Id] =
    query(
      user,
      s"""
        mutation {
          createTarget(
            input: {
              programId: ${pid.asJson}
              SET: {
                name: "$name"
                sidereal: {
                  ra: { hours: "0.0" }
                  dec: { degrees: "0.0" }
                  epoch: "J2000.000"
                  radialVelocity: {
                    kilometersPerSecond: 0.0
                  }
                }
                $sourceProfile
              }
            }
          ) {
            target { id }
          }
        }
      """
    ).flatMap { js =>
      js.hcursor
        .downField("createTarget")
        .downField("target")
        .downField("id")
        .as[Target.Id]
        .leftMap(f => new RuntimeException(f.message))
        .liftTo[IO]
    }

  /**
   * The region `createOpportunityTargetAs` draws: the whole of right ascension,
   * declination from 10 to 70 degrees.  Tests that resolve or swap in a real
   * target have to land inside it, or the approval stops covering the
   * observation.  This is the body of a `region: { ... }` input.
   */
  val DefaultOpportunityRegion: String =
    """
      rightAscensionArc: { type: FULL }
      declinationArc: {
        type: PARTIAL
        start: { degrees: 10 }
        end: { degrees: 70 }
      }
    """

  /** A declination-bounded region over the whole of right ascension, as GraphQL input. */
  def decRegion(startDegrees: Int, endDegrees: Int): String =
    s"""
      rightAscensionArc: { type: FULL }
      declinationArc: {
        type: PARTIAL
        start: { degrees: $startDegrees }
        end: { degrees: $endDegrees }
      }
    """

  def createOpportunityTargetAs(
    user: User,
    pid:  Program.Id,
    name: String = "No Name",
    sourceProfile: String = DefaultSourceProfile
  ): IO[Target.Id] =
    createOpportunityTargetWithRegionAs(user, pid, DefaultOpportunityRegion, name, sourceProfile)

  /** As `createOpportunityTargetAs`, but with an explicit region (the body of `region: { ... }`). */
  def createOpportunityTargetWithRegionAs(
    user:   User,
    pid:    Program.Id,
    region: String,
    name:   String = "No Name",
    sourceProfile: String = DefaultSourceProfile
  ): IO[Target.Id] =
    query(
      user,
      s"""
        mutation {
          createTarget(
            input: {
              programId: ${pid.asJson}
              SET: {
                name: "$name"
                opportunity: {
                  region: {
                    $region
                  }
                }
                $sourceProfile
              }
            }
          ) {
            target { id }
          }
        }
      """
    ).flatMap { js =>
      js.hcursor
        .downField("createTarget")
        .downField("target")
        .downField("id")
        .as[Target.Id]
        .leftMap(f => new RuntimeException(f.message))
        .liftTo[IO]
    }

  def createNonsiderealTargetAs(
    user: User,
    pid:  Program.Id,
    name: String = "No Name",
    sourceProfile: String = DefaultSourceProfile
  ): IO[Target.Id] =
    query(
      user,
      s"""
        mutation {
          createTarget(
            input: {
              programId: ${pid.asJson}
              SET: {
                name: "$name"
                nonsidereal: {
                  keyType: COMET
                  des: "1P"
                }
                $sourceProfile
              }
            }
          ) {
            target { id }
          }
        }
      """
    ).flatMap { js =>
      js.hcursor
        .downField("createTarget")
        .downField("target")
        .downField("id")
        .as[Target.Id]
        .leftMap(f => new RuntimeException(f.message))
        .liftTo[IO]
    }

  /** Fetch a Horizons ephemeris and turn it into a user-defined one. */
  def createUserDefinedEphemerisFor(key: Ephemeris.Key.Horizons): IO[PerSite[List[Ephemeris.UserSupplied.Element]]] =
    val start = Instant.ofEpochMilli(1762965822812L) // arbitrary date in Nov 2025
    HorizonsClient
      .forTesting[IO](horizonsFixture)
      .ephemeris(key, start, start.plusSeconds(10000), 50)
      .map(_.toOption.get)
      .map: eph =>
        eph.elements.map: es =>
          es.map: e =>
            Ephemeris.UserSupplied.Element(e.when, e.coordinates, e.velocity)

  def createNonsiderealTargetWithUserSuppliedEphemerisAs(
    user: User,
    pid:  Program.Id,
    ephemeris: PerSite[List[Ephemeris.UserSupplied.Element]],
    name: String = "No Name",
    sourceProfile: String = DefaultSourceProfile
  ): IO[Target.Id] =
    query(
      user,
      s"""
        mutation {
          createTarget(
            input: {
              programId: ${pid.asJson}
              SET: {
                name: "$name"
                nonsidereal: {
                  ephemeris: ${ephemeris.asGraphQL}
                }
                $sourceProfile
              }
            }
          ) {
            target {
              id
              nonsidereal {
                key
              }
            }
          }
        }
      """
    ).flatMap { js =>
      val ac = js.hcursor.downFields("createTarget", "target")
      val e = for
        id  <- ac.downFields("id").as[Target.Id]
        key <- ac.downFields("nonsidereal", "key").as[Ephemeris.Key]
        _    = assert(key.isInstanceOf[Ephemeris.Key.UserSupplied])
      yield id
      e.fold(f => throw new RuntimeException(f.toString), _.pure[IO])
    }

  def createIncompleteTargetAs(user: User, pid: Program.Id, name: String = "No Name"): IO[Target.Id] =
    query(
      user,
      s"""
        mutation {
          createTarget(
            input: {
              programId: ${pid.asJson}
              SET: {
                name: "$name"
                sidereal: {
                  ra: { hours: "0.0" }
                  dec: { degrees: "0.0" }
                  epoch: "J2000.000"
                }
                sourceProfile: {
                  point: {
                    bandNormalized: {
                      sed: {
                        stellarLibrary: B5_III
                      }
                      brightnesses: []
                    }
                  }
                }
              }
            }
          ) {
            target { id }
          }
        }
      """
    ).flatMap: js =>
      js.hcursor
        .downField("createTarget")
        .downField("target")
        .downField("id")
        .as[Target.Id]
        .leftMap(f => new RuntimeException(f.message))
        .liftTo[IO]

  def readAllocations(
    topLevelField: String,
    json:          Json
  ): IO[Set[(TimeAccountingCategory, ScienceBand, BigDecimal)]] =
    json.hcursor.downFields(topLevelField, "allocations").values.toList.flatten.traverse { obj =>
      val c = obj.hcursor
      (for {
        p <- c.downField("category").as[TimeAccountingCategory]
        b <- c.downField("scienceBand").as[ScienceBand]
        d <- c.downFields("duration", "hours").as[BigDecimal]
      } yield (p, b, d))
       .leftMap(f => new RuntimeException(f.getMessage))
       .liftTo[IO]
    }.map(_.toSet)

  def setAllocationsAs(
    user:        User,
    pid:         Program.Id,
    allocations: List[AllocationInput]
  ): IO[Json] =
    query(
      user = user,
      query = s"""
        mutation {
          setAllocations(input: {
            programId:   ${pid.asJson}
            allocations: ${allocations.map { a =>
              s"""
                {
                  category: ${a.category.tag.toScreamingSnakeCase}
                  scienceBand: ${a.scienceBand.tag.toScreamingSnakeCase}
                  duration: {
                    hours: "${a.duration.toHours}"
                  }
                }
              """
            }.mkString("[\n", ",\n", "]")}
          }) {
            allocations {
              category
              scienceBand
              duration { hours }
            }
          }
        }
      """
    )

  /** GraphQL input object text for a `TacFeedbackInput`, omitting unspecified fields. */
  def tacFeedbackInputString(f: TacFeedbackInput): String =
    List(
      s"timeAccountingCategory: ${f.timeAccountingCategory.tag.toScreamingSnakeCase}".some,
      f.decision.map(d => s"decision: ${d.tag.toScreamingSnakeCase}"),
      f.ranking.map(r => s"ranking: \"${r.value}\""),
      f.recommendedTimes.map: ts =>
        ts.map(t => s"{ band: ${t.band.tag.toScreamingSnakeCase}, time: { hours: \"${t.time.toHours}\" } }")
          .mkString("recommendedTimes: [", ", ", "]"),
      f.comments.fold("comments: null".some, none, c => s"comments: ${c.value.asJson}".some)
    ).flatten.mkString("{\n", "\n", "\n}")

  def setTacFeedbackAs(
    user:     User,
    pid:      Program.Id,
    feedback: TacFeedbackInput
  ): IO[Json] =
    query(
      user = user,
      query = s"""
        mutation {
          setTacFeedback(input: {
            programId:   ${pid.asJson}
            tacFeedback: ${tacFeedbackInputString(feedback)}
          }) {
            tacFeedback {
              timeAccountingCategory
              decision
              ranking
              recommendedTimes { band time { hours } }
              comments
            }
          }
        }
      """
    )

  def deleteTacFeedbackAs(
    user:     User,
    pid:      Program.Id,
    category: TimeAccountingCategory
  ): IO[Boolean] =
    query(
      user = user,
      query = s"""
        mutation {
          deleteTacFeedback(input: {
            programId:              ${pid.asJson}
            timeAccountingCategory: ${category.tag.toScreamingSnakeCase}
          }) {
            result
          }
        }
      """
    ).flatMap: js =>
      js.hcursor.downFields("deleteTacFeedback", "result").as[Boolean].leftMap(f => new RuntimeException(f.message)).liftTo[IO]

  def setOneAllocationAs(
    user: User,
    pid: Program.Id,
    category: TimeAccountingCategory,
    scienceBand: ScienceBand,
    duration: TimeSpan,
  ): IO[Json] =
    setAllocationsAs(user, pid, List(AllocationInput(category, scienceBand, duration)))

  def linkUserAs(
    user: User,
    mid: ProgramUser.Id,
    uid:  User.Id
  ): IO[Unit] =
    expect(
      user = user,
      query = s"""
        mutation {
          linkUser(input: {
            programUserId: ${mid.asJson}
            userId: ${uid.asJson}
          }) {
            user { id }
          }
        }
      """,
      expected = json"""
        {
          "linkUser" : {
            "user": { "id": $mid }
          }
        }
      """.asRight
    )

  def createUsers(users: User*): IO[Unit] =
    users.toList.traverse_(createProgramAs(_)) // TODO: something cheaper

  def piProgramUserIdAs(
    user: User,
    pid:  Program.Id
  ): IO[ProgramUser.Id] =
    query(
      user,
      s"""
        query {
          program(programId: "$pid") {
            pi { id }
          }
        }
      """
    ).map: js =>
      js.hcursor
        .downFields("program", "pi", "id").require[ProgramUser.Id]

  def updateAsterisms(
    user: User,
    oids: List[Observation.Id],
    add:  List[Target.Id],
    del:  List[Target.Id],
    exp:  List[(Observation.Id, List[Target.Id])]
  ): IO[Unit] =
    expect(
      user = user,
      query =
        s"""
        mutation {
          updateAsterisms(input: {
            SET: {
              ${
                 add match {
                   case Nil => ""
                   case ts  => s"ADD: [ ${ts.map(_.show).mkString("\"", "\",\"", "\"")} ]"
                 }
              }
              ${
                del match {
                  case Nil => ""
                  case ts  => s"DELETE: [ ${ts.map(_.show).mkString("\"", "\",\"", "\"")} ]"
                }
              }
            }
            WHERE: {
              id: { IN: [ ${oids.map(_.show).mkString("\"", "\",\"", "\"")} ] }
            }
          }) {
            observations {
              id
              targetEnvironment {
                asterism {
                  id
                }
              }
            }
          }
        }
      """,
      expected =
        json"""
        {
          "updateAsterisms": {
            "observations":
              ${exp.map { case (oid, ts) =>
                json"""
                  {
                    "id": ${oid.asJson},
                    "targetEnvironment": {
                      "asterism":
                        ${ts.map { tid =>
                          json"""
                            {
                              "id": ${tid.asJson}
                            }
                          """
                        }}
                    }
                  }
                """
            }}
          }
        }
      """.asRight
    )

  // Writes the row only: no file is stored.
  def insertAttachmentRow(
    pid:            Program.Id,
    tpe:            String,
    fileName:       String,
    maskName:       Option[String] = None,
    maskInstrument: String         = "GMOS_SOUTH"
  ): IO[Attachment.Id] =
    withSession:
      _.unique(
        sql"""
          insert into t_attachment (
            c_program_id, c_attachment_type, c_file_name, c_description, c_checked,
            c_file_size, c_remote_path, c_mask_name, c_mask_definition
          )
          select $program_id, $text::e_attachment_type, $text, 'described', true,
            10, $text, ${text.opt}::d_mask_name,
            case when ${text.opt} is not null then jsonb_build_object('instrument', $text) end
          returning c_attachment_id
        """.query(attachment_id)
      )(pid, tpe, fileName, s"$pid/${java.util.UUID.randomUUID}/$fileName", maskName, maskName, maskInstrument)

  def cloneObservationAs(user: User, oid: Observation.Id): IO[Observation.Id] =
    query(
      user = user,
      query = s"""
        mutation {
          cloneObservation(input: {
            observationId: "$oid"
          }) {
            newObservation { id }
          }
        }
      """
    ).map(_.hcursor.downFields("cloneObservation", "newObservation", "id").require[Observation.Id])

  def updateTargetExistencetAs(user: User, tid: Target.Id, existence: Existence): IO[Unit] =
    query(
      user = user,
      query = s"""
        mutation {
          updateTargets(input: {
            SET: {
              existence: ${existence.tag.toUpperCase()}
            }
            WHERE: {
              id: { EQ: "$tid"}
            }
            includeDeleted: true
          }) {
            targets {
              id
              name
            }
          }
        }
      """
    ).void

  def updateTargetPropertiesAs(user: User, tid: Target.Id, coords: Coordinates, rv: Double = 0.0): IO[Unit] =
    query(
      user = user,
      query = s"""
        mutation {
          updateTargets(input: {
            SET: {
              sidereal: {
                ra: { degrees: ${coords.ra.toAngle.toDoubleDegrees} }
                dec: { degrees: ${coords.dec.toAngle.toDoubleDegrees} }
                radialVelocity: { metersPerSecond: $rv }
                epoch: "J2000.000"
              },
              sourceProfile: {
                point: {
                  bandNormalized: {
                    sed: { stellarLibrary: B5_III },
                    brightnesses: [{ band: R, value: 15.0, units: VEGA_MAGNITUDE }]
                  }
                }
              }
            }
            WHERE: { id: { EQ: "$tid" } }
          }) {
            targets { id }
          }
        }
      """
    ).void

  def deleteTargetAs(user: User, tid: Target.Id): IO[Unit] =
    updateTargetExistencetAs(user, tid, Existence.Deleted)

  def undeleteTargetAs(user: User, tid: Target.Id): IO[Unit] =
    updateTargetExistencetAs(user, tid, Existence.Present)

  def expectTargetExistenceAs(user: User, tid: Target.Id, shouldBePresent: Boolean): IO[Unit] =
    val existence = if (shouldBePresent) Existence.Present else Existence.Deleted
    expect(
      user = user,
      query = s"""
        query {
          target(targetId: "$tid") {
            existence
          }
        }
      """,
      expected = json"""
        {
          "target": {
            "existence": ${existence.tag.toUpperCase().asJson}
          }
        }
      """.asRight
    )

  def expectTargetNotFoundAs(user: User, tid: Target.Id): IO[Unit] =
    expect(
      user = user,
      query = s"""
        query {
          target(targetId: "$tid") {
            id
          }
        }
      """,
      expected = json"""
        {
          "target": null
        }
      """.asRight
    )

  // The `constraints` of a group's properties: an OR group with a minimum,
  // otherwise an AND group, with a cadence if any of the rest are given.
  def groupConstraintsInput(
    minRequired:     Option[NonNegShort],
    minimumInterval: Option[TimeSpan] = None,
    maximumInterval: Option[TimeSpan] = None,
    strict:          Option[Boolean]  = None
  ): String =
    minRequired match
      case Some(n) =>
        require(minimumInterval.isEmpty && maximumInterval.isEmpty && strict.isEmpty, "An OR group can have no other constraints.")
        s"constraints: { or: { minimumRequired: ${n.value} } }"
      case None    =>
        val cadence = List(
          minimumInterval.map(ts => s"minimumInterval: { microseconds: \"${ts.toMicroseconds}\" }"),
          maximumInterval.map(ts => s"maximumInterval: { microseconds: \"${ts.toMicroseconds}\" }"),
          strict.map(b => s"strict: $b")
        ).flatten
        if cadence.isEmpty then "" else cadence.mkString("constraints: { and: { timing: { cadence: { ", " ", " } } } }")

  def createGroupAs(
    user: User,
    pid: Program.Id,
    parentGroupId: Option[Group.Id] = None,
    parentIndex: Option[NonNegShort] = None,
    minRequired: Option[NonNegShort] = None,
    minimumInterval: Option[TimeSpan] = None,
    maximumInterval: Option[TimeSpan] = None,
    initialContents: Option[List[Either[Group.Id, Observation.Id]]] = None,
    name: Option[String] = None,
    strict: Option[Boolean] = None
  ): IO[Group.Id] =
    query(
      user = user,
      query = s"""
        mutation {
          createGroup(
            input: {
              programId: "$pid"
              SET: {
                parentGroup: ${parentGroupId.asJson.spaces2}
                parentGroupIndex: ${parentIndex.map(_.value).asJson.spaces2}
                ${groupConstraintsInput(minRequired, minimumInterval, maximumInterval, strict)}
                ${name.foldMap(n => s"name: ${n.asJson.spaces2}")}
              }
              ${
                initialContents.foldMap: es =>
                  es.map {
                    case Left(gid)  => s"{ groupId: ${gid.asJson.noSpaces} }\n"
                    case Right(oid) => s"{ observationId: ${oid.asJson.noSpaces} }\n"
                  }.mkString("initialContents: [", " ", "]")
              }
            }
          ) {
            group {
              id
            }
          }
        }
        """
    ).map { json =>
      json.hcursor.downFields("createGroup", "group", "id").require[Group.Id]
    }

  def groupElementsAs(user: User, pid: Program.Id, gid: Option[Group.Id], includeDeleted: Boolean = false): IO[List[Either[Group.Id, Observation.Id]]] =
    query(user, s"""query { program(programId: "$pid") { allGroupElements(includeDeleted: $includeDeleted) { existence parentGroupId group { id } observation { id } } } }""")
      .map(_
        .hcursor
        .downFields("program", "allGroupElements")
        .require[List[Json]]
        .flatMap { json =>
          val parentId = json.hcursor.downField("parentGroupId").require[Option[Group.Id]]
          if (parentId === gid) then
            val id = json.hcursor.downFields("group", "id").as[Group.Id].toOption.toLeft(json.hcursor.downFields("observation", "id").require[Observation.Id])
            List(id)
          else Nil
        }
      )

  def setGroupExistence(
    user:      User,
    gid:       Group.Id,
    existence: Existence
  ): IO[Unit] =
    expect(
      user = user,
      query = s"""
        mutation {
          updateGroups(
            input: {
              WHERE: {
                id: {
                  EQ: ${gid.asJson}
                }
              }
              SET: {
                existence: ${existence.tag.toUpperCase}
              }
            }
          ) {
            groups {
              id
              existence
            }
          }
        }
      """,
      expected = json"""
        {
          "updateGroups": {
            "groups": [
              { "id": $gid, "existence": ${existence.tag.toScreamingSnakeCase} }
            ]
          }
        }
      """.asRight
    )

  def deleteGroup(
    user: User,
    gid:  Group.Id
  ): IO[Unit] =
    setGroupExistence(user, gid, Existence.Deleted)

  def restoreGroup(
    user: User,
    gid:  Group.Id
  ): IO[Unit] =
    setGroupExistence(user, gid, Existence.Present)

  protected def dynamicConfigGmos(instrument: Instrument): String =
    s"""
      ${instrument.fieldName}: {
        exposure: {
          seconds: 1200
        },
        readout: {
          xBin: ONE,
          yBin: ONE,
          ampCount: TWELVE,
          ampGain: LOW,
          ampReadMode: SLOW
        },
        dtax: TWO,
        roi: FULL_FRAME,
        gratingConfig: {
          grating: ${instrument match {
            case Instrument.GmosNorth => "B1200_G5301"
            case Instrument.GmosSouth => "B1200_G5321"
            case _                    => "EXPECTING_GMOS"
          }},
          order: ONE,
          wavelength: {
            nanometers: 600
          }
        },
        fpu: {
          builtin: LONG_SLIT_0_50
        }
      }
    """

  protected def dynamicConfigFlamingos2(instrument: Instrument): String =
    s"""
      ${instrument.fieldName}: {
        exposure: {
          seconds: 1200,
        },
        disperser: R1200_JH,
        filter: J_LOW,
        readMode: MEDIUM,
        lyotWheel: F16,
        fpu: {
          builtin: LONG_SLIT_1
        },
        decker: LONG_SLIT,
        readoutMode: SCIENCE,
        reads: READS_4
      }
    """

  protected def dynamicConfig(instrument: Instrument): String =
    instrument match
      case Instrument.Flamingos2 => dynamicConfigFlamingos2(instrument)
      case Instrument.GmosNorth  => dynamicConfigGmos(instrument)
      case Instrument.GmosSouth  => dynamicConfigGmos(instrument)
      case _                     => "Unexpected instrument"

  val stepConfigScienceInput: String =
    """
      stepConfig: {
        science: true
      }
    """

  val telescopeConfigInput: String =
    """
      telescopeConfig: {
        offset: {
           p: {
             arcseconds: 0
           },
           q: {
             arcseconds: 10
           }
        },
        guiding: ENABLED
      }
    """

  def addTimeChargeCorrection(user: User, vid: Visit.Id, correction: TimeChargeCorrectionInput): IO[Unit] =
    query(
      user  = user,
      query =
        s"""
          mutation {
            addTimeChargeCorrection(input: {
              visitId: "$vid",
              correction: {
                chargeClass: ${correction.chargeClass.tag.toScreamingSnakeCase},
                op: ${correction.op.tag.toScreamingSnakeCase},
                amount: {
                  seconds: "${correction.amount.toSeconds}"
                }
                ${correction.comment.fold("")(c => s", comment: \"${c.value}\"")}
              }
            }) {
              timeChargeInvoice {
                corrections {
                  created
                }
              }
            }
          }
        """
      ).void

  def recordVisitAs(user: User, oid: Observation.Id): IO[Visit.Id] =
    query(
      user = user,
      query =
        s"""
          mutation {
            recordVisit(input: {
              observationId: ${oid.asJson}
            }) {
              visit {
                id
              }
            }
          }
        """
    ).map: json =>
      json.hcursor.downFields("recordVisit", "visit", "id").require[Visit.Id]


  def addSequenceEventAs(
    user: User,
    vid:  Visit.Id,
    cmd:  SequenceCommand
  ): IO[SequenceEvent] = {
    val q = s"""
      mutation {
        addSequenceEvent(input: {
          visitId: "$vid",
          command: ${cmd.tag.toUpperCase}
        }) {
          event {
            id
            received
            observation { id }
          }
        }
      }
    """

    query(user = user, query = q).map: json =>
      val c = json.hcursor.downFields("addSequenceEvent", "event")
      val e = for
        i <- c.downField("id").as[ExecutionEvent.Id]
        r <- c.downField("received").as[Timestamp]
        o <- c.downFields("observation", "id").as[Observation.Id]
        n <- c.downField("idempotencyKey").as[Option[IdempotencyKey]]
      yield SequenceEvent(i, r, o, vid, n, cmd)
      e.fold(f => throw new RuntimeException(f.message), identity)
  }

  def addSlewEventAs(
    user: User,
    oid:  Observation.Id,
    stg:  SlewStage
  ): IO[SlewEvent] = {
    val q = s"""
      mutation {
        addSlewEvent(input: {
          observationId: "$oid",
          slewStage: ${stg.tag.toUpperCase}
        }) {
          event {
            id
            received
            visit { id }
          }
        }
      }
    """

    query(user = user, query = q).map: json =>
      val c = json.hcursor.downFields("addSlewEvent", "event")
      val e = for
        i <- c.downField("id").as[ExecutionEvent.Id]
        r <- c.downField("received").as[Timestamp]
        v <- c.downFields("visit", "id").as[Visit.Id]
        n <- c.downField("idempotencyKey").as[Option[IdempotencyKey]]
      yield SlewEvent(i, r, oid, v, n, stg)
      e.fold(f => throw new RuntimeException(f.message), identity)
  }

  def addStepEventAs(
    user:  User,
    sid:   Step.Id,
    vid:   Visit.Id,
    stage: StepStage
  ): IO[StepEvent] = {
    val q = s"""
      mutation {
        addStepEvent(input: {
          stepId:    "$sid",
          visitId:   "$vid",
          stepStage: ${stage.tag.toUpperCase}
        }) {
          event {
            id
            received
            observation { id }
            visit { id }
            atom { id }
          }
        }
      }
    """

    query(user = user, query = q).map: json =>
      val c = json.hcursor.downFields("addStepEvent", "event")
      val e = for
        i <- c.downField("id").as[ExecutionEvent.Id]
        r <- c.downField("received").as[Timestamp]
        o <- c.downFields("observation", "id").as[Observation.Id]
        v <- c.downFields("visit", "id").as[Visit.Id]
        n <- c.downField("idempotencyKey").as[Option[IdempotencyKey]]
        a <- c.downFields("atom", "id").as[Atom.Id]
      yield StepEvent(i, r, o, v, n, a, sid, stage)
      e.fold(f => throw new RuntimeException(f.message), identity)
  }

  def recordDatasetAs(
    user:     User,
    sid:      Step.Id,
    vid:      Visit.Id,
    filename: String
  ): IO[Dataset.Id] =
    val q = s"""
      mutation {
        recordDataset(input: {
          stepId: ${sid.asJson}
          visitId: ${vid.asJson}
          filename: "$filename"
        }) {
          dataset {
            id
          }
        }
      }
    """

    query(user = user, query = q).map: json =>
      json.hcursor.downFields("recordDataset", "dataset", "id").require[Dataset.Id]

  def addDatasetEventAs(
    user:  User,
    did:   Dataset.Id,
    stage: DatasetStage
  ): IO[DatasetEvent] = {
    val q = s"""
      mutation {
        addDatasetEvent(input: {
          datasetId: "$did",
          datasetStage: ${stage.tag.toUpperCase}
        }) {
          event {
            id
            received
            observation { id }
            visit { id }
            atom { id }
            step { id }
          }
        }
      }
    """

    query(user = user, query = q).map { json =>
      val c = json.hcursor.downFields("addDatasetEvent", "event")
      val e = for {
        i <- c.downField("id").as[ExecutionEvent.Id]
        r <- c.downField("received").as[Timestamp]
        o <- c.downFields("observation", "id").as[Observation.Id]
        v <- c.downFields("visit", "id").as[Visit.Id]
        n <- c.downField("idempotencyKey").as[Option[IdempotencyKey]]
        a <- c.downFields("atom", "id").as[Atom.Id]
        s <- c.downFields("step", "id").as[Step.Id]
      } yield DatasetEvent(i, r, o, v, n, a, s, did, stage)
      e.fold(f => throw new RuntimeException(f.message), identity)
    }
  }

  def updateDatasets(
    user: User,
    qa:   DatasetQaState,
    dids: List[Dataset.Id]
  ): IO[Unit] = {
    val q = s"""
      mutation {
        updateDatasets(input: {
          SET: {
            qaState: ${qa.tag.toScreamingSnakeCase}
          },
          WHERE: {
            id: { IN: [ ${dids.map(_.show).mkString("\"", "\",\"", "\"")} ] }
          }
        }) {
          datasets {
            id
          }
        }
      }
    """

    query(user = user, query = q).void
  }

  def getCalibrationRoleFromDb(tid: Target.Id): IO[Option[CalibrationRole]] = {
    val query = sql"select c_calibration_role from t_target where c_target_id = $target_id".query(calibration_role.opt)
    FMain.databasePoolResource[IO](databaseConfig).flatten
      .use(_.prepareR(query).use(_.unique(tid)))
  }

  def moveObservationAs(user: User, oid: Observation.Id, gid: Option[Group.Id]): IO[Unit] =
    expect(
      user = user,
      query = s"""
        mutation {
          updateObservations(input: {
            SET: {
              groupId: ${gid.asJson}
            }
            WHERE: {
              id: {
                EQ: ${oid.asJson}
              }
            }
          }) {
            observations {
              id
              groupId
            }
          }
        }
      """,
      expected = Right(
        json"""
          {
            "updateObservations": {
              "observations": [
                {
                  "id": $oid,
                  "groupId": $gid
                }
              ]
            }
          }
        """
      )
    )

  def moveGroupAs(user: User, groupToMove: Group.Id, newParent: Option[Group.Id]): IO[Unit] =
    expect(
      user = user,
      query = s"""
        mutation {
          updateGroups(input: {
            SET: {
              parentGroup: ${newParent.asJson}
            }
            WHERE: {
              id: {
                EQ: ${groupToMove.asJson}
              }
            }
          }) {
            groups {
              id
              parentId
            }
          }
        }
      """,
      expected = Right(
        json"""
          {
            "updateGroups": {
              "groups": [
                {
                  "id": $groupToMove,
                  "parentId": $newParent
                }
              ]
            }
          }
        """
      )
    )

  def addProgramUserAs(
    user:        User,
    pid:         Program.Id,
    role:        ProgramUserRole   = ProgramUserRole.Coi,
    partnerLink: PartnerLink       = PartnerLink.HasGeminiPartner(Partner.US),
    preferred:   UserProfile       = UserProfile.Empty,
    education:   EducationalStatus = EducationalStatus.PhD,
    thesis:      Boolean           = false,
    gender:      Gender            = Gender.NotSpecified,
    affiliation: Option[String]    = none
  ): IO[ProgramUser.Id] =
    extension (o: Option[String]) def strOrNull: String = o.fold("null")(s => s""""$s"""")

    query(
      user  = user,
      query = s"""
        mutation {
          addProgramUser(
            input: {
              programId: "$pid"
              role: ${role.tag.toScreamingSnakeCase}
              SET: {
                partnerLink: {
                  ${
                    partnerLink match
                      case PartnerLink.HasGeminiPartner(gp)   => s"geminiPartner: ${gp.tag.toScreamingSnakeCase}"
                      case PartnerLink.HasExchangePartner(xp) => s"exchangePartner: ${xp.tag.toScreamingSnakeCase}"
                      case _                                  => s"linkType: ${partnerLink.linkType.tag.toScreamingSnakeCase}"
                  }
                }
                preferredProfile: {
                  givenName: ${preferred.givenName.strOrNull}
                  familyName: ${preferred.familyName.strOrNull}
                  creditName: ${preferred.creditName.strOrNull}
                  email: ${preferred.email.strOrNull}
                }
                educationalStatus: ${education.tag.toScreamingSnakeCase}
                thesis: $thesis
                gender: ${gender.tag.toScreamingSnakeCase}
                ${affiliation.foldMap(a => s"""affiliation: "$a"""")}
              }
            }
          ) { programUser { id } }
        }
        """
    ).map: j =>
      j.hcursor.downFields("addProgramUser", "programUser", "id").require[ProgramUser.Id]

  val defaultPiEmail: NonEmptyString = "pi@someprestigiousplace.com".refined

  /**
   * What every investigator must have before a proposal may be submitted: a
   * name, an email address, an educational status and an affiliation.  The
   * helpers below fill these in by default so that a test which submits says
   * nothing about them, and a test about one of the rules can take the one
   * field away.
   */
  val defaultInvestigatorProfile: UserProfile =
    UserProfile("Test".some, "Investigator".some, none, "investigator@someprestigiousplace.com".some)

  val defaultAffiliation: String = "Test University"

  /**
   * Adds a fully specified investigator and, unless told otherwise, invites
   * them -- which submission also requires.
   */
  def addInvestigatorAs(
    user:        User,
    pid:         Program.Id,
    role:        ProgramUserRole = ProgramUserRole.Coi,
    partnerLink: PartnerLink     = PartnerLink.HasGeminiPartner(Partner.US),
    invite:      Boolean         = true
  ): IO[ProgramUser.Id] =
    addProgramUserAs(
      user,
      pid,
      role,
      partnerLink,
      preferred   = defaultInvestigatorProfile,
      affiliation = defaultAffiliation.some
    ).flatTap(puid => inviteProgramUserDirectly(user, pid, puid).whenA(invite))

  def updateProgramUserAs(
    user:        User,
    puid:        ProgramUser.Id,
    partnerLink: PartnerLink,
    email:       Option[NonEmptyString]    = defaultPiEmail.some,
    creditName:  Option[String]            = "Test Investigator".some,
    education:   Option[EducationalStatus] = EducationalStatus.PhD.some,
    affiliation: Option[String]            = defaultAffiliation.some
  ): IO[Unit] =
    def field(name: String, value: String): String = s"$name: \"$value\""
    val profileFields = List(
      email.map(e => field("email", e.value)),
      creditName.map(n => field("creditName", n))
    ).flattenOption
    val preferred =
      if profileFields.isEmpty then ""
      else s"preferredProfile: { ${profileFields.mkString(", ")} }"
    val extras = List(
      education.map(e => s"educationalStatus: ${e.tag.toScreamingSnakeCase}"),
      affiliation.map(a => field("affiliation", a))
    ).flattenOption.mkString("\n              ")
    query(
      user = user,
      query = s"""
        mutation {
          updateProgramUsers(input: {
            WHERE: {
              id: {
                EQ: "$puid"
              }
            }
            SET: {
              partnerLink: {
                ${
                  partnerLink match
                    case PartnerLink.HasGeminiPartner(gp)   => s"geminiPartner: ${gp.tag.toScreamingSnakeCase}"
                    case PartnerLink.HasExchangePartner(xp) => s"exchangePartner: ${xp.tag.toScreamingSnakeCase}"
                    case _                                  => s"linkType: ${partnerLink.linkType.tag.toScreamingSnakeCase}"
                }
              }
              $preferred
              $extras
            }
          }) {
            programUsers { id }
          }
        }
      """
    ).void

  /**
   * Records a pending invitation for a program user without going through the
   * mutation, and so without sending any email.  Submission requires every
   * investigator to have been invited; a pending invitation whose email has not
   * been posted yet is in flight, which is what that rule asks for.
   */
  def inviteProgramUserDirectly(u: User, pid: Program.Id, puid: ProgramUser.Id): IO[Unit] =
    withSession: s =>
      s.execute(
        sql"""
          SELECT insert_invitation($program_user_id, $user_id, $program_id, $email_address, NULL)
        """.query(text)
      )((puid, u.id, pid, EmailAddress.unsafeFrom("coi@dobbs.com"))).void

  /**
   * Marks the proposal submitted directly, bypassing the API's submit rules,
   * after giving the program a semester (2025A) if it has none, as a submitted
   * program requires.
   */
  def setProposalSubmittedDirectly(pid: Program.Id): IO[Unit] =
    withFreshSession: s =>
      s.execute(
        sql"""
          update t_program
             set c_semester        = coalesce(c_semester, '2025A'),
                 c_proposal_status = 'submitted'
           where c_program_id = $program_id
        """.command
      )(pid).void

  /**
   * Sets the proposal status directly, bypassing the API's submit rules.  Runs
   * on a fresh session so it can stand in for a concurrent submission.
   */
  def setProposalStatusDirectly(pid: Program.Id, status: ProposalStatus): IO[Unit] =
    withFreshSession: s =>
      s.execute(
        sql"update t_program set c_proposal_status = $proposal_status where c_program_id = $program_id".command
      )(status, pid).void

  /** Completes the observation as a PI declaring it does, with no executed sequence. */
  def declareCompleteDirectly(oid: Observation.Id): IO[Unit] =
    withFreshSession: s =>
      s.execute(
        sql"update t_observation set c_declared_state = 'declared_complete' where c_observation_id = $observation_id".command
      )(oid).void

  /** Reopens the observation as staff declaring a completed visitor observation ongoing does. */
  def declareOngoingDirectly(oid: Observation.Id): IO[Unit] =
    withFreshSession: s =>
      s.execute(
        sql"update t_observation set c_declared_state = 'declared_ongoing' where c_observation_id = $observation_id".command
      )(oid).void

  /** Adds co-investigators and invites each one, as submission requires. */
  def addCoisAs(u: User, pid: Program.Id, ps: List[Partner] = List(Partner.CA, Partner.US)): IO[Unit] =
    ps.traverse_ : p =>
      addInvestigatorAs(u, pid, partnerLink = PartnerLink.HasGeminiPartner(p)).void

  /**
   * Records the PI's educational status, which decides whether a Fast Turnaround
   * proposal needs a mentor.
   */
  def setPiEducationalStatusAs(
    user:      User,
    pid:       Program.Id,
    education: EducationalStatus
  ): IO[Unit] =
    piProgramUserIdAs(user, pid).flatMap: puid =>
      query(
        user,
        s"""
          mutation {
            updateProgramUsers(
              input: {
                SET: { educationalStatus: ${education.tag.toScreamingSnakeCase} }
                WHERE: { id: { EQ: "$puid" } }
              }
            ) {
              programUsers { id }
            }
          }
        """
      ).void

  def deleteProgramUserAs(
    user: User,
    mid:  ProgramUser.Id
  ): IO[Boolean] =
    query(
      user = user,
      query = s"""
        mutation {
          deleteProgramUser(input: {
            programUserId: "$mid"
          }) {
            result
          }
        }
      """
    ).map: js =>
      js.hcursor.downFields("deleteProgramUser", "result").require[Boolean]

  def listProgramUsersAs(
    user: User,
    pid:  Program.Id
  ): IO[List[(ProgramUser.Id, ProgramUserRole, Option[User.Id])]] =
    query(
      user  = user,
      query = s"""
        query {
          program(programId: "$pid") {
            users {
              id
              role
              user { id }
            }
          }
        }
      """
    ).map: js =>

      def userId(c: io.circe.HCursor): io.circe.Decoder.Result[Option[User.Id]] =
        c.downField("user").focus match
          case Some(v) if v.isNull => Right(None)
          case _                   => c.downFields("user", "id").as[Option[User.Id]]

      val cs = js.hcursor.downFields("program", "users").values.get.toList.map(_.hcursor)
      cs.map: c =>
        (for
          i <- c.get[ProgramUser.Id]("id")
          r <- c.get[ProgramUserRole]("role")
          u <- userId(c)
        yield (i, r, u)).fold(f => sys.error(f.message), identity)

  def createUserInvitationAs(
    user: User,
    mid:  ProgramUser.Id,
    recipientEmail: EmailAddress = EmailAddress.From.getOption("bob@dobbs.com").get,
  ): IO[UserInvitation] =
    query(
      user = user,
      query = s"""
      mutation {
        createUserInvitation(
          input: {
            programUserId: "$mid"
            recipientEmail: "$recipientEmail"
          }
        ) { key }
      }
      """
    ).map: js =>
      js.hcursor.downFields("createUserInvitation", "key").require[UserInvitation]

  def redeemUserInvitationAs(u: User, inv: UserInvitation, accept: Boolean = true): IO[UserInvitation.Id] =
    query(
      user = u,
      query = s"""
        mutation {
          redeemUserInvitation(input: {
            key: "${inv.show}"
            accept: $accept
          }) {
            invitation { id }
          }
        }
      """
    ).map: j =>
      j.hcursor.downFields("redeemUserInvitation", "invitation", "id").require[UserInvitation.Id]

  def revokeUserInvitationAs(u: User, id: UserInvitation.Id): IO[UserInvitation.Id] =
    query(
      user = u,
      query = s"""
        mutation {
          revokeUserInvitation(input: { id: "${UserInvitation.Id.fromString.reverseGet(id)}" }) {
            invitation { id }
          }
        }
      """
    ).map: j =>
      j.hcursor.downFields("revokeUserInvitation", "invitation", "id").require[UserInvitation.Id]

  def getEmailIdForInvitation(id: UserInvitation.Id): IO[Option[EmailId]] =
    val query = sql"select c_email_id from t_invitation where c_invitation_id = $user_invitation_id".query(email_id)
    FMain.databasePoolResource[IO](databaseConfig).flatten
      .use(_.prepareR(query).use(_.option(id)))

  // email will be inserted with a status of Queued
  def insertEmail(
    emailId: EmailId,
    programId: Program.Id,
    from: EmailAddress = EmailAddress.unsafeFrom("me@us.com"),
    to: EmailAddress = EmailAddress.unsafeFrom("bob@dobbs.com"),
    subject: NonEmptyString = "A subject of interest".refined,
    textMessage: NonEmptyString = "And the message is...".refined,
    htmlMessage: Option[NonEmptyString] = None,
  ): IO[Unit] = {
    val af = EmailService.Statements.insertEmail(emailId, programId, from, to, subject, textMessage, htmlMessage)
    FMain.databasePoolResource[IO](databaseConfig).flatten
      .use(_.prepareR(af.fragment.command).use(_.execute(af.argument).void))
  }

  def getEmailStatus(id: EmailId): IO[EmailStatus] = {
    val query = sql"select c_status from t_email where c_email_id = $email_id".query(email_status)
    FMain.databasePoolResource[IO](databaseConfig).flatten
      .use(_.prepareR(query).use(_.unique(id)))
  }

  // The recipients of all the emails sent for a program, in address order.
  def getEmailRecipients(pid: Program.Id): IO[List[EmailAddress]] = {
    val query =
      sql"select c_recipient_email from t_email where c_program_id = $program_id order by c_recipient_email"
        .query(email_address)
    FMain.databasePoolResource[IO](databaseConfig).flatten
      .use(_.prepareR(query).use(_.stream(pid, chunkSize = 1024).compile.toList))
  }

  // The subject, text and html of the emails sent to a recipient for a program.
  def getEmailMessages(pid: Program.Id, recipient: EmailAddress): IO[List[(String, String, Option[String])]] = {
    val query =
      sql"""
        select c_subject, c_text_message, c_html_message
        from t_email
        where c_program_id = $program_id and c_recipient_email = $email_address
        order by c_original_time
      """.query(text_nonempty *: text_nonempty *: text_nonempty.opt)
    FMain.databasePoolResource[IO](databaseConfig).flatten
      .use(_.prepareR(query).use(_.stream((pid, recipient), chunkSize = 1024).compile.toList))
      .map(_.map((s, t, h) => (s.value, t.value, h.map(_.value))))
  }

  def getEmailStatusesByAddress(address: NonEmptyString): IO[List[EmailStatus]] = {
    val query = sql"select c_status from t_email where c_recipient_email = $text_nonempty".query(email_status)
    FMain.databasePoolResource[IO](databaseConfig).flatten
      .use(_.prepareR(query).use(_.stream(address, chunkSize = 1024).compile.toList))
  }

  def ensureNoEmailsForAddress(address: NonEmptyString): IO[Unit] =
    getEmailStatusesByAddress(address).flatMap: es =>
      es match
        case Nil => IO.unit
        case _   => IO.raiseError(new Exception(s"Emails found for address $address"))

  def ensureSomeQueuedEmailsForAddress(address: NonEmptyString, count: Int): IO[Unit] =
    getEmailStatusesByAddress(address).flatMap: es =>
      val queued = es.count(_ == EmailStatus.Queued)
      if queued =!= count then
        IO.raiseError(new Exception(s"Expected $count queued emails for address $address, found $queued"))
      else IO.unit

  def updateEmailStatus(id: EmailId, status: EmailStatus): IO[Unit] = {
    val command = sql"update t_email set c_status = $email_status where c_email_id = $email_id".command
    FMain.databasePoolResource[IO](databaseConfig).flatten
      .use(_.prepareR(command).use(_.execute(status, id).void))
  }

  def updateGroupSystem(id: Group.Id, system: Boolean): IO[Unit] = {
    val command = sql"update t_group set c_system = $bool where c_group_id = $group_id".command
    FMain.databasePoolResource[IO](databaseConfig).flatten
      .use(_.prepareR(command).use(_.execute(system, id).void))
  }

  def setGroupCalibrationRoles(id: Group.Id, roles: List[CalibrationRole]): IO[Unit] =
    val command = sql"update t_group set c_calibration_roles = ${ _calibration_role } where c_group_id = $group_id".command
    FMain.databasePoolResource[IO](databaseConfig).flatten
      .use(_.prepareR(command).use(_.execute(roles, id).void))

  def setObservationCalibrationRole(oids: List[Observation.Id], role: CalibrationRole): IO[Unit] =
    val af = void"UPDATE t_observation " |+|
      sql"SET c_calibration_role = $calibration_role "(role) |+|
      void"WHERE c_observation_id IN (" |+|
        oids.map(sql"$observation_id").intercalate(void", ") |+| void")"

    FMain.databasePoolResource[IO](databaseConfig).flatten
      .use(_.prepareR(af.fragment.command).use(_.execute(af.argument).void))

  def cloneGroupAs(user: User, gid: Group.Id): IO[Group.Id] =
    query(
      user = user,
      query = s"""
        mutation {
          cloneGroup(input: {
            groupId: "$gid"
          }) {
            newGroup {
              id
            }
          }
        }
        """
    ).map: j =>
      j.hcursor.downFields("cloneGroup", "newGroup", "id").require[Group.Id]

  def setObservationTimeAndDuration(
    user:  User,
    oid:   Observation.Id,
    obsTime: Option[Timestamp],
    obsDuration: Option[TimeSpan]
  ): IO[Unit] = {
    val time = obsTime.fold("null")(ts => s"\"${ts.isoFormat}\"")
    // microseconds can be bigger than max int. The schema is a Long but values outside of
    // the Int range must be a string.
    val duration = obsDuration.fold("null")(ts => s"{ microseconds: \"${ts.toMicroseconds}\" }")
    val q = s"""
      mutation {
        updateObservationsTimes(input: {
          SET: {
            observationTime: $time
            observationDuration: $duration
          }
          WHERE: {
            id: {EQ: ${oid.asJson}}}
        }) {
          observations {
            observationTime
            observationDuration { microseconds }
          }
        }
      }
    """

    val expectDur: Json = obsDuration.fold(Json.Null)(ts => Json.obj("microseconds" -> ts.toMicroseconds.asJson))
    val expected = json"""
      {
        "updateObservationsTimes": {
          "observations": [
            {
              "observationTime": ${obsTime.map(_.isoFormat)},
              "observationDuration": $expectDur
            }
          ]
        }
      }
    """.asRight
    expect(user = user, query = q, expected = expected)
  }

  /** Sets the guide target selection; `guideTarget` is a GraphQL `GuideTargetSelectionInput` literal. */
  def setGuideTarget(
    user:        User,
    oid:         Observation.Id,
    guideTarget: Option[String]
  ): IO[Unit] =
    val q: String = s"""
      mutation {
        setGuideTarget(
          input: {
            observationId: ${oid.asJson}
            guideTarget: ${guideTarget.getOrElse("null")}
          }
        ) {
          observation {
            id
          }
        }
      }
    """
    query(user = user, query = q).void

  /** Selects a catalog star by its name, or returns to automatic selection. */
  def setCatalogGuideTarget(
    user:        User,
    oid:         Observation.Id,
    catalogName: Option[String]
  ): IO[Unit] =
    setGuideTarget(user, oid, catalogName.map(name => s"{ catalogName: ${name.asJson} }"))

  def createConfigurationRequestAs(user: User, oid: Observation.Id, justification: Option[NonEmptyString] = None): IO[ConfigurationRequest.Id] =
    query(
      user = user,
      query = s"""
        mutation {
          createConfigurationRequest(input: {
            observationId: "$oid",
            SET: {
              justification: ${justification.asJson}
            }
          }) {
            id
          }
        }
      """
    ).map: json =>
      json
        .hcursor
        .downFields("createConfigurationRequest", "id")
        .require[ConfigurationRequest.Id]

  def setObservationWorkflowState(user: User, oid: Observation.Id, wfs: ObservationWorkflowState): IO[ObservationWorkflowState] =
    query(
      user,
      s"""
        mutation {
          setObservationWorkflowState(input: {
            observationId: "$oid"
            state: ${wfs.tag.toUpperCase}
          }) {
            state
          }
        }
        """
    ).map: json =>
      json.hcursor.downFields("setObservationWorkflowState", "state").require[ObservationWorkflowState]

  // write workflow state directly without going through obscalc
  def setCalculatedWorkflowState(oid: Observation.Id, state: ObservationWorkflowState): IO[Unit] =
    session.use(_.execute(sql"""
      UPDATE t_obscalc
      SET c_workflow_state = ${observation_workflow_state},
          c_obscalc_state = 'ready'
      WHERE c_observation_id = ${observation_id}
    """.command)(state, oid)).void

  // declare execution complete directly, as setObservationWorkflowState would
  def declareExecutionComplete(oid: Observation.Id): IO[Unit] =
    session.use(_.execute(sql"""
      UPDATE t_observation
      SET c_declared_state = 'declared_complete'
      WHERE c_observation_id = ${observation_id}
    """.command)(oid)).void

  def queryObservationWorkflowState(user: User, oid: Observation.Id): IO[ObservationWorkflowState] =
    query(
      user,
      s"""
        query {
          observation(observationId: ${oid.asJson}) {
            workflow { value { state } }
          }
        }
      """
    ).map(_.hcursor.downFields("observation", "workflow", "value", "state").require[ObservationWorkflowState])

  /** Reads the observation's cached workflow state together with the transitions it is offered. */
  def queryObservationWorkflowStateAndTransitionsAs(user: User, oid: Observation.Id): IO[(ObservationWorkflowState, List[ObservationWorkflowState])] =
    query(
      user,
      s"""
        query {
          observation(observationId: ${oid.asJson}) {
            workflow { value { state validTransitions } }
          }
        }
      """
    ).map: js =>
      val c = js.hcursor.downFields("observation", "workflow", "value")
      (
        c.downField("state").require[ObservationWorkflowState],
        c.downField("validTransitions").require[List[ObservationWorkflowState]]
      )

  /** Reads the observation's cached validation errors and warnings, as (code, messages) pairs. */
  def queryObservationValidationsAs(user: User, oid: Observation.Id): IO[List[(ObservationValidationCode, List[String])]] =
    query(
      user,
      s"""
        query {
          observation(observationId: ${oid.asJson}) {
            workflow {
              value {
                validationErrors {
                  code
                  messages
                }
              }
            }
          }
        }
      """
    ).map: json =>
      json
        .hcursor
        .downFields("observation", "workflow", "value", "validationErrors")
        .values
        .toList
        .flatten
        .map: v =>
          (
            v.hcursor.downField("code").require[ObservationValidationCode],
            v.hcursor.downField("messages").require[List[String]]
          )

  private def itcQuery(oids: Observation.Id*) =
    s"""
      query {
        observations(
          WHERE: {
            id: { IN: ${oids.asJson} }
          }
        ) {
          matches {
            itc {
              ... on ItcGmosNorthImaging {
                gmosNorthImagingScience {
                  results {
                    selected {
                      targetId
                    }
                  }
                }
              }
              ... on ItcGmosSouthImaging {
                gmosSouthImagingScience {
                  results {
                    selected {
                      targetId
                    }
                  }
                }
              }
              ... on ItcSpectroscopy {
                spectroscopyScience {
                  selected {
                    targetId
                  }
                }
              }
            }
          }
        }
      }
    """

  def computeItcResultAs(user: User, oid: Observation.Id): IO[Unit] =
    query(user, itcQuery(oid)).void

  def createFastTurnaroundProposal(
    user: User,
    pid: Program.Id,
    reviewerId: Option[String] = None,
    mentorId: Option[String] = None
  ): IO[Unit] = {
    val reviewerField = reviewerId.foldMap(id => s"""reviewerId: "$id"""")
    val mentorField = mentorId.foldMap(id => s"""mentorId: "$id"""")
    val additionalFields = List(reviewerField, mentorField).filter(_.nonEmpty).mkString("\n")

    val query = s"""
      mutation {
        createProposal(
          input: {
            programId: "$pid"
            SET: {
              category: COSMOLOGY
              gemini: {
                fastTurnaround: {
                  minPercentTime: 50
                  $additionalFields
                }
              }
            }
          }
        ) {
          proposal {
            category
            gemini {
              scienceSubtype
              ... on FastTurnaround {
                minPercentTime
                reviewer {
                  id
                  role
                }
                mentor {
                  id
                  role
                }
              }
            }
          }
        }
      }
    """

    val expectedReviewer: Json = reviewerId.map(id => json"""{"id": $id, "role": "COI"}""").getOrElse(Json.Null)
    val expectedMentor: Json = mentorId.map(id => json"""{"id": $id, "role": "COI"}""").getOrElse(Json.Null)

    expect(
      user = user,
      query = query,
      expected = json"""
        {
          "createProposal": {
            "proposal": {
              "category": "COSMOLOGY",
              "gemini": {
                "scienceSubtype": "FAST_TURNAROUND",
                "minPercentTime": 50,
                "reviewer": $expectedReviewer,
                "mentor": $expectedMentor
              }
            }
          }
        }
      """.asRight
    )
  }

  def createFastTurnaroundProposalError(
    user: User,
    pid: Program.Id,
    userId: String
  ): IO[Unit] = {
    val query = s"""
      mutation {
        createProposal(
          input: {
            programId: "$pid"
            SET: {
              category: COSMOLOGY
              gemini: {
                fastTurnaround: {
                  minPercentTime: 50
                  reviewerId: "$userId"
                  mentorId: "$userId"
                }
              }
            }
          }
        ) {
          proposal {
            category
          }
        }
      }
    """

    expectOdbError(
      user = user,
      query = query,
      expected = {
        case OdbError.InvalidArgument(Some("The same user cannot be both reviewer and mentor on a proposal")) => // expected
      }
    )
  }

  def createFastTurnaroundProposalForUpdate(
    user: User,
    pid: Program.Id,
    reviewerId: Option[String] = None,
    mentorId: Option[String] = None
  ): IO[Unit] = {
    val reviewerField = reviewerId.foldMap(id => s"""reviewerId: "$id"""")
    val mentorField = mentorId.foldMap(id => s"""mentorId: "$id"""")
    val additionalFields = List(reviewerField, mentorField).filter(_.nonEmpty).mkString("\n")

    query(
      user = user,
      query = s"""
        mutation {
          createProposal(
            input: {
              programId: "$pid"
              SET: {
                category: COSMOLOGY
                gemini: {
                  fastTurnaround: {
                    minPercentTime: 50
                    $additionalFields
                  }
                }
              }
            }
          ) {
            proposal {
              category
            }
          }
        }
      """
    ).void
  }

  def updateFastTurnaroundProposal(
    user: User,
    pid: Program.Id,
    reviewerId: Option[String] = None,
    mentorId: Option[String] = None
  ): IO[Unit] = {
    val reviewerField = reviewerId match {
      case Some(id) => s"""reviewerId: "$id""""
      case None => "reviewerId: null"
    }
    val mentorField = mentorId match {
      case Some(id) => s"""mentorId: "$id""""
      case None => "mentorId: null"
    }

    val query = s"""
      mutation {
        updateProposal(
          input: {
            programId: "$pid"
            SET: {
              gemini: {
                fastTurnaround: {
                  $reviewerField
                  $mentorField
                }
              }
            }
          }
        ) {
          proposal {
            gemini {
              scienceSubtype
              ... on FastTurnaround {
                minPercentTime
                reviewer {
                  id
                  role
                }
                mentor {
                  id
                  role
                }
              }
            }
          }
        }
      }
    """

    val expectedReviewer: Json = reviewerId.map(id => json"""{"id": $id, "role": "COI"}""").getOrElse(Json.Null)
    val expectedMentor: Json = mentorId.map(id => json"""{"id": $id, "role": "COI"}""").getOrElse(Json.Null)

    expect(
      user = user,
      query = query,
      expected = json"""
        {
          "updateProposal": {
            "proposal": {
              "gemini": {
                "scienceSubtype": "FAST_TURNAROUND",
                "minPercentTime": 50,
                "reviewer": $expectedReviewer,
                "mentor": $expectedMentor
              }
            }
          }
        }
      """.asRight
    )
  }

  def updateFastTurnaroundProposalError(
    user: User,
    pid: Program.Id,
    userId: String
  ): IO[Unit] = {
    val query = s"""
      mutation {
        updateProposal(
          input: {
            programId: "$pid"
            SET: {
              gemini: {
                fastTurnaround: {
                  reviewerId: "$userId"
                  mentorId: "$userId"
                }
              }
            }
          }
        ) {
          proposal {
            gemini {
              scienceSubtype
            }
          }
        }
      }
    """

    expectOdbError(
      user = user,
      query = query,
      expected = {
        case OdbError.InvalidArgument(Some("The same user cannot be both reviewer and mentor on a proposal")) => // expected
      }
    )
  }

  /** Subclasses can override to add more handlers. */
  def horizonsFixture: Map[Set[(String, String)], String] = Map(
  Set(("format", "text"), ("MAKE_EPHEM", "YES"), ("CENTER", "I11"), ("COMMAND", "'NAME=1P;CAP'"), ("START_TIME", "'2025-May-02 00:00:00.000'"), ("STOP_TIME", "'2025-May-03 00:00:00.000'"), ("STEP_SIZE", "60m"), ("extra_prec", "YES"), ("time_digits", "FRACSEC"), ("QUANTITIES", "'1,3,8,9'")) ->
  """|API VERSION: 1.2
  |API SOURCE: NASA/JPL Horizons API
  |
  |*******************************************************************************
  |JPL/HORIZONS                      1P/Halley                2025-Dec-22 13:42:18
  |Rec #:90000030        Soln.date: 2025-Nov-21_15:57:34   # obs: 8518 (1835-1994)
  |
  |IAU76/J2000 helio. ecliptic osc. elements (au, days, deg., period=Julian yrs):
  |
  |  EPOCH=  2439875.5 ! 1968-Jan-20.0000000 (TDB)    RMSW= n.a.
  |   EC= .9679359956953212   QR= .5748638313743413   TP= 2446469.9736161465
  |   OM= 59.09894720612437   W= 112.2414314637764    IN= 162.1905300439129
  |   A= 17.92863504856929    MA= 274.3823371364693   ADIST= 35.28240626576424
  |   PER= 75.915252807404    N= .012983244           ANGMOM= .018296559
  |   DAN= 1.78543            DDN= .82795             L= 305.8544912
  |   B= 16.4450919           MOID= .0745097          TP= 1986-Feb-08.4736161465
  |
  |Comet physical (GM= km^3/s^2; RAD= km):
  |   GM= n.a.                RAD= 5.5
  |   M1=  5.5      M2=  13.6     k1=  8.     k2=  5.      PHCOF=  .030
  |Comet non-gravitational force model (AMRAT=m^2/kg;A1-A3=au/d^2;DT=days;R0=au):
  |   AMRAT=  0.                                      DT=  0.
  |   A1= 4.887055233121E-10  A2= 1.554720290005E-10  A3= 0.
  | Standard model:
  |   ALN=  .1112620426   NK=  4.6142   NM=  2.15     NN=  5.093    R0=  2.808
  |
  |COMET comments
  |1: soln ref.= JPL#75, data arc: 1835-08-21 to 1994-01-11
  |2: k1=8.0, k2=5.0, phase coef.=0.03;
  |*******************************************************************************
  |
  |
  |*******************************************************************************
  |Ephemeris / API_USER Mon Dec 22 13:42:18 2025 Pasadena, USA      / Horizons
  |*******************************************************************************
  |Target body name: 1P/Halley                       {source: JPL#75}
  |Center body name: Earth (399)                     {source: DE441}
  |Center-site name: Gemini South Obs., Cerro Pachon
  |*******************************************************************************
  |Start time      : A.D. 2025-May-02 00:00:00.0000 UT
  |Stop  time      : A.D. 2025-May-03 00:00:00.0000 UT
  |Step-size       : 60 minutes
  |*******************************************************************************
  |Target pole/equ : undefined
  |Target radii    : 5.5 km
  |Center geodetic : 289.2634, -30.2406227, 2.71233  {E-lon(deg),Lat(deg),Alt(km)}
  |Center cylindric: 289.2634,5517.21435,-3194.81213 {E-lon(deg),Dxy(km),Dz(km)}
  |Center pole/equ : ITRF93                          {East-longitude positive}
  |Center radii    : 6378.137, 6378.137, 6356.752 km {Equator_a, b, pole_c}
  |Target primary  : Sun
  |Vis. interferer : MOON (R_eq= 1737.400) km        {source: DE441}
  |Rel. light bend : Sun                             {source: DE441}
  |Rel. lght bnd GM: 1.3271E+11 km^3/s^2
  |Small-body perts: Yes                             {source: SB441-N16}
  |Atmos refraction: NO (AIRLESS)
  |RA format       : HMS
  |Time format     : CAL
  |Calendar mode   : Mixed Julian/Gregorian
  |EOP file        : eop.251219.p260317
  |EOP coverage    : DATA-BASED 1962-JAN-20 TO 2025-DEC-19. PREDICTS-> 2026-MAR-16
  |Units conversion: 1 au= 149597870.700 km, c= 299792.458 km/s, 1 day= 86400.0 s
  |Table cut-offs 1: Elevation (-90.0deg=NO ),Airmass (>38.000=NO), Daylight (NO )
  |Table cut-offs 2: Solar elongation (  0.0,180.0=NO ),Local Hour Angle( 0.0=NO )
  |Table cut-offs 3: RA/DEC angular rate (     0.0=NO )
  |*******************************************************************************
  |Initial IAU76/J2000 heliocentric ecliptic osculating elements (au, days, deg.):
  |  EPOCH=  2439875.5 ! 1968-Jan-20.0000000 (TDB)    RMSW= n.a.
  |   EC= .9679359956953212   QR= .5748638313743413   TP= 2446469.9736161465
  |   OM= 59.09894720612437   W= 112.2414314637764    IN= 162.1905300439129
  |  Equivalent ICRF heliocentric cartesian coordinates (au, au/d):
  |   X=-1.331029360169393E+01  Y= 2.541249958785733E+01  Z= 2.637549316318327E+00
  |  VX= 1.418949944126011E-03 VY=-1.422475975617656E-03 VZ= 4.131321199969281E-05
  |Comet physical (GM= km^3/s^2; RAD= km):
  |   GM= n.a.                RAD= 5.5
  |   M1=  5.5      M2=  13.6     k1=  8.     k2=  5.      PHCOF=  .030
  |Comet non-gravitational force model (AMRAT=m^2/kg;A1-A3=au/d^2;DT=days;R0=au):
  |   AMRAT=  0.                                      DT=  0.
  |   A1= 4.887055233121E-10  A2= 1.554720290005E-10  A3= 0.
  | Standard model:
  |   ALN=  .1112620426   NK=  4.6142   NM=  2.15     NN=  5.093    R0=  2.808
  |*****************************************************************************************************************
  | Date__(UT)__HR:MN:SC.fff     R.A._________(ICRF)_________DEC  dRA*cosD d(DEC)/dt  a-mass mag_ex    T-mag   N-mag
  |*****************************************************************************************************************
  |$$SOE
  | 2025-May-02 00:00:00.000  m  08 09 46.777840 +03 21 19.75464  0.567941  1.067972   1.346  0.187   25.598  29.111
  | 2025-May-02 01:00:00.000  m  08 09 46.815969 +03 21 20.82295  0.579097  1.066455   1.622  0.225   25.598  29.111
  | 2025-May-02 02:00:00.000     08 09 46.854944 +03 21 21.88983  0.593153  1.065084   2.240  0.311   25.598  29.111
  | 2025-May-02 03:00:00.000     08 09 46.894933 +03 21 22.95546  0.609338  1.063899   4.069  0.566   25.598  29.111
  | 2025-May-02 04:00:00.000     08 09 46.936049 +03 21 24.02005  0.626736  1.062925  22.801  3.170   25.598  29.111
  | 2025-May-02 05:00:00.000     08 09 46.978340 +03 21 25.08381  0.644349  1.062172    n.a.   n.a.   25.598  29.111
  | 2025-May-02 06:00:00.000     08 09 47.021786 +03 21 26.14697  0.661161  1.061637    n.a.   n.a.   25.598  29.111
  | 2025-May-02 07:00:00.000     08 09 47.066301 +03 21 27.20972  0.676215  1.061300    n.a.   n.a.   25.598  29.111
  | 2025-May-02 08:00:00.000     08 09 47.111739 +03 21 28.27226  0.688672  1.061127    n.a.   n.a.   25.598  29.111
  | 2025-May-02 09:00:00.000     08 09 47.157903 +03 21 29.33471  0.697871  1.061076    n.a.   n.a.   25.598  29.111
  | 2025-May-02 10:00:00.000 A   08 09 47.204559 +03 21 30.39716  0.703375  1.061093    n.a.   n.a.   25.598  29.111
  | 2025-May-02 11:00:00.000 C   08 09 47.251454 +03 21 31.45964  0.704999  1.061121    n.a.   n.a.   25.599  29.111
  | 2025-May-02 12:00:00.000 *   08 09 47.298329 +03 21 32.52214  0.702824  1.061102    n.a.   n.a.   25.599  29.111
  | 2025-May-02 13:00:00.000 *   08 09 47.344942 +03 21 33.58456  0.697194  1.060982    n.a.   n.a.   25.599  29.111
  | 2025-May-02 14:00:00.000 *   08 09 47.391078 +03 21 34.64678  0.688685  1.060712    n.a.   n.a.   25.599  29.111
  | 2025-May-02 15:00:00.000 *   08 09 47.436571 +03 21 35.70862  0.678074  1.060255    n.a.   n.a.   25.599  29.111
  | 2025-May-02 16:00:00.000 *   08 09 47.481311 +03 21 36.76987  0.666279  1.059585    n.a.   n.a.   25.599  29.111
  | 2025-May-02 17:00:00.000 *m  08 09 47.525252 +03 21 37.83031  0.654302  1.058693   6.127  0.852   25.599  29.111
  | 2025-May-02 18:00:00.000 *m  08 09 47.568415 +03 21 38.88973  0.643156  1.057583   2.697  0.375   25.599  29.111
  | 2025-May-02 19:00:00.000 *m  08 09 47.610889 +03 21 39.94791  0.633796  1.056274   1.803  0.251   25.599  29.111
  | 2025-May-02 20:00:00.000 *m  08 09 47.652821 +03 21 41.00469  0.627055  1.054801   1.430  0.199   25.599  29.111
  | 2025-May-02 21:00:00.000 *m  08 09 47.694410 +03 21 42.05991  0.623588  1.053208   1.259  0.175   25.599  29.111
  | 2025-May-02 22:00:00.000 *m  08 09 47.735889 +03 21 43.11350  0.623824  1.051547   1.200  0.167   25.599  29.111
  | 2025-May-02 23:00:00.000 Am  08 09 47.777513 +03 21 44.16543  0.627938  1.049877   1.229  0.171   25.599  29.111
  | 2025-May-03 00:00:00.000  m  08 09 47.819540 +03 21 45.21571  0.635841  1.048254   1.358  0.189   25.599  29.111
  |$$EOE
  |*****************************************************************************************************************
  |Column meaning:
  |
  |TIME
  |
  |  Times PRIOR to 1962 are UT1, a mean-solar time closely related to the
  |prior but now-deprecated GMT. Times AFTER 1962 are in UTC, the current
  |civil or "wall-clock" time-scale. UTC is kept within 0.9 seconds of UT1
  |using integer leap-seconds for 1972 and later years.
  |
  |  Conversion from the internal Barycentric Dynamical Time (TDB) of solar
  |system dynamics to the non-uniform civil UT time-scale requested for output
  |has not been determined for UTC times after the next July or January 1st.
  |Therefore, the last known leap-second is used as a constant over future
  |intervals.
  |
  |  Time tags refer to the UT time-scale conversion from TDB on Earth
  |regardless of observer location within the solar system, although clock
  |rates may differ due to the local gravity field and no analog to "UT"
  |may be defined for that location.
  |
  |  Any 'b' symbol in the 1st-column denotes a B.C. date. First-column blank
  |(" ") denotes an A.D. date.
  |
  |CALENDAR SYSTEM
  |
  |  Mixed calendar mode was active such that calendar dates after AD 1582-Oct-15
  |(if any) are in the modern Gregorian system. Dates prior to 1582-Oct-5 (if any)
  |are in the Julian calendar system, which is automatically extended for dates
  |prior to its adoption on 45-Jan-1 BC.  The Julian calendar is useful for
  |matching historical dates. The Gregorian calendar more accurately corresponds
  |to the Earth's orbital motion and seasons. A "Gregorian-only" calendar mode is
  |available if such physical events are the primary interest.
  |
  |  NOTE: "n.a." in output means quantity "not available" at the print-time.
  |
  |SOLAR PRESENCE (OBSERVING SITE)
  |  Time tag is followed by a blank, then a solar-presence symbol:
  |
  |       '*'  Daylight (refracted solar upper-limb on or above apparent horizon)
  |       'C'  Civil twilight/dawn
  |       'N'  Nautical twilight/dawn
  |       'A'  Astronomical twilight/dawn
  |       ' '  Night OR geocentric ephemeris
  |
  |LUNAR PRESENCE (OBSERVING SITE)
  |  The solar-presence symbol is immediately followed by a lunar-presence symbol:
  |
  |       'm'  Refracted upper-limb of Moon on or above apparent horizon
  |       ' '  Refracted upper-limb of Moon below apparent horizon OR geocentric
  |            ephemeris
  |
  | 'R.A._________(ICRF)_________DEC' =
  |  Astrometric right ascension and declination of the target center with
  |respect to the observing site (coordinate origin) in the reference frame of
  |the planetary ephemeris (ICRF). Compensated for down-leg light-time delay
  |aberration.
  |
  |  Units: RA  in hours-minutes-seconds of time,    HH MM SS.ff{ffff}
  |         DEC in degrees-minutes-seconds of arc,  sDD MN SC.f{ffff}
  |
  | 'dRA*cosD d(DEC)/dt' =
  |  The angular rate of change in apparent RA and DEC of the target. This is
  |with respect to the non-inertial IAU76/80 Earth true equator and equinox
  |of-date reference frame.  d(RA)/dt is multiplied by the cosine of declination
  |to provide a linear rate in the plane-of-sky. Units: ARCSECONDS PER HOUR
  |
  | 'a-mass mag_ex' =
  |    RELATIVE optical airmass and visual magnitude extinction. Airmass is the
  |ratio between the absolute optical airmass for the targets' refracted CENTER
  |point to the absolute optical airmass at zenith. Also output is the estimated
  |visual magnitude extinction due to the atmosphere, as seen by the observer.
  |AVAILABLE ONLY FOR TOPOCENTRIC EARTH SITES WHEN THE TARGET IS ABOVE THE
  |HORIZON.  Units: none (airmass) and magnitudes (extinction).
  |
  | 'T-mag   N-mag' =
  |   Comets' apparent visual total magnitude ("T-mag") and nuclear magnitude
  |("N-mag") using the standard IAU model:
  |
  |   T-mag= M1 + 5*log10(delta) + k1*log10(r)
  |   N-mag= M2 + 5*log10(delta) + k2*log10(r) + phcof*beta
  |
  |   Units: MAGNITUDES
  |
  |Computations by ...
  |
  |    Solar System Dynamics Group, Horizons On-Line Ephemeris System
  |    4800 Oak Grove Drive, Jet Propulsion Laboratory
  |    Pasadena, CA  91109   USA
  |
  |    General site: https://ssd.jpl.nasa.gov/
  |    Mailing list: https://ssd.jpl.nasa.gov/email_list.html
  |    System news : https://ssd.jpl.nasa.gov/horizons/news.html
  |    User Guide  : https://ssd.jpl.nasa.gov/horizons/manual.html
  |    Connect     : browser        https://ssd.jpl.nasa.gov/horizons/app.html#/x
  |                  API            https://ssd-api.jpl.nasa.gov/doc/horizons.html
  |                  command-line   telnet ssd.jpl.nasa.gov 6775
  |                  e-mail/batch   https://ssd.jpl.nasa.gov/ftp/ssd/horizons_batch.txt
  |                  scripts        https://ssd.jpl.nasa.gov/ftp/ssd/SCRIPTS
  |    Author      : Jon.D.Giorgini@jpl.nasa.gov
  |
  |*****************************************************************************************************************
  """.stripMargin,
  Set(("format", "text"), ("MAKE_EPHEM", "YES"), ("CENTER", "T15"), ("COMMAND", "'NAME=1P;CAP'"), ("START_TIME", "'2025-May-02 00:00:00.000'"), ("STOP_TIME", "'2025-May-03 00:00:00.000'"), ("STEP_SIZE", "60m"), ("extra_prec", "YES"), ("time_digits", "FRACSEC"), ("QUANTITIES", "'1,3,8,9'")) ->
  """|API VERSION: 1.2
  |API SOURCE: NASA/JPL Horizons API
  |
  |*******************************************************************************
  |JPL/HORIZONS                      1P/Halley                2025-Dec-22 13:43:45
  |Rec #:90000030        Soln.date: 2025-Nov-21_15:57:34   # obs: 8518 (1835-1994)
  |
  |IAU76/J2000 helio. ecliptic osc. elements (au, days, deg., period=Julian yrs):
  |
  |  EPOCH=  2439875.5 ! 1968-Jan-20.0000000 (TDB)    RMSW= n.a.
  |   EC= .9679359956953212   QR= .5748638313743413   TP= 2446469.9736161465
  |   OM= 59.09894720612437   W= 112.2414314637764    IN= 162.1905300439129
  |   A= 17.92863504856929    MA= 274.3823371364693   ADIST= 35.28240626576424
  |   PER= 75.915252807404    N= .012983244           ANGMOM= .018296559
  |   DAN= 1.78543            DDN= .82795             L= 305.8544912
  |   B= 16.4450919           MOID= .0745097          TP= 1986-Feb-08.4736161465
  |
  |Comet physical (GM= km^3/s^2; RAD= km):
  |   GM= n.a.                RAD= 5.5
  |   M1=  5.5      M2=  13.6     k1=  8.     k2=  5.      PHCOF=  .030
  |Comet non-gravitational force model (AMRAT=m^2/kg;A1-A3=au/d^2;DT=days;R0=au):
  |   AMRAT=  0.                                      DT=  0.
  |   A1= 4.887055233121E-10  A2= 1.554720290005E-10  A3= 0.
  | Standard model:
  |   ALN=  .1112620426   NK=  4.6142   NM=  2.15     NN=  5.093    R0=  2.808
  |
  |COMET comments
  |1: soln ref.= JPL#75, data arc: 1835-08-21 to 1994-01-11
  |2: k1=8.0, k2=5.0, phase coef.=0.03;
  |*******************************************************************************
  |
  |
  |*******************************************************************************
  |Ephemeris / API_USER Mon Dec 22 13:43:46 2025 Pasadena, USA      / Horizons
  |*******************************************************************************
  |Target body name: 1P/Halley                       {source: JPL#75}
  |Center body name: Earth (399)                     {source: DE441}
  |Center-site name: Gemini North Observatory, Maunakea
  |*******************************************************************************
  |Start time      : A.D. 2025-May-02 00:00:00.0000 UT
  |Stop  time      : A.D. 2025-May-03 00:00:00.0000 UT
  |Step-size       : 60 minutes
  |*******************************************************************************
  |Target pole/equ : undefined
  |Target radii    : 5.5 km
  |Center geodetic : 204.5309, 19.8238126, 4.24672   {E-lon(deg),Lat(deg),Alt(km)}
  |Center cylindric: 204.5309,6006.47419,2150.79851  {E-lon(deg),Dxy(km),Dz(km)}
  |Center pole/equ : ITRF93                          {East-longitude positive}
  |Center radii    : 6378.137, 6378.137, 6356.752 km {Equator_a, b, pole_c}
  |Target primary  : Sun
  |Vis. interferer : MOON (R_eq= 1737.400) km        {source: DE441}
  |Rel. light bend : Sun                             {source: DE441}
  |Rel. lght bnd GM: 1.3271E+11 km^3/s^2
  |Small-body perts: Yes                             {source: SB441-N16}
  |Atmos refraction: NO (AIRLESS)
  |RA format       : HMS
  |Time format     : CAL
  |Calendar mode   : Mixed Julian/Gregorian
  |EOP file        : eop.251219.p260317
  |EOP coverage    : DATA-BASED 1962-JAN-20 TO 2025-DEC-19. PREDICTS-> 2026-MAR-16
  |Units conversion: 1 au= 149597870.700 km, c= 299792.458 km/s, 1 day= 86400.0 s
  |Table cut-offs 1: Elevation (-90.0deg=NO ),Airmass (>38.000=NO), Daylight (NO )
  |Table cut-offs 2: Solar elongation (  0.0,180.0=NO ),Local Hour Angle( 0.0=NO )
  |Table cut-offs 3: RA/DEC angular rate (     0.0=NO )
  |*******************************************************************************
  |Initial IAU76/J2000 heliocentric ecliptic osculating elements (au, days, deg.):
  |  EPOCH=  2439875.5 ! 1968-Jan-20.0000000 (TDB)    RMSW= n.a.
  |   EC= .9679359956953212   QR= .5748638313743413   TP= 2446469.9736161465
  |   OM= 59.09894720612437   W= 112.2414314637764    IN= 162.1905300439129
  |  Equivalent ICRF heliocentric cartesian coordinates (au, au/d):
  |   X=-1.331029360169393E+01  Y= 2.541249958785733E+01  Z= 2.637549316318327E+00
  |  VX= 1.418949944126011E-03 VY=-1.422475975617656E-03 VZ= 4.131321199969281E-05
  |Comet physical (GM= km^3/s^2; RAD= km):
  |   GM= n.a.                RAD= 5.5
  |   M1=  5.5      M2=  13.6     k1=  8.     k2=  5.      PHCOF=  .030
  |Comet non-gravitational force model (AMRAT=m^2/kg;A1-A3=au/d^2;DT=days;R0=au):
  |   AMRAT=  0.                                      DT=  0.
  |   A1= 4.887055233121E-10  A2= 1.554720290005E-10  A3= 0.
  | Standard model:
  |   ALN=  .1112620426   NK=  4.6142   NM=  2.15     NN=  5.093    R0=  2.808
  |*****************************************************************************************************************
  | Date__(UT)__HR:MN:SC.fff     R.A._________(ICRF)_________DEC  dRA*cosD d(DEC)/dt  a-mass mag_ex    T-mag   N-mag
  |*****************************************************************************************************************
  |$$SOE
  | 2025-May-02 00:00:00.000 *m  08 09 46.797665 +03 21 19.54244  0.585974  1.072429   1.931  0.209   25.598  29.111
  | 2025-May-02 01:00:00.000 *m  08 09 46.836306 +03 21 20.61530  0.576317  1.071027   1.415  0.153   25.598  29.111
  | 2025-May-02 02:00:00.000 *m  08 09 46.874401 +03 21 21.68666  0.569750  1.069460   1.177  0.128   25.598  29.111
  | 2025-May-02 03:00:00.000 *m  08 09 46.912179 +03 21 22.75638  0.566917  1.067778   1.069  0.116   25.598  29.111
  | 2025-May-02 04:00:00.000 *m  08 09 46.949905 +03 21 23.82438  0.568205  1.066042   1.043  0.113   25.598  29.111
  | 2025-May-02 05:00:00.000 Cm  08 09 46.987858 +03 21 24.89065  0.573718  1.064313   1.090  0.118   25.598  29.111
  | 2025-May-02 06:00:00.000 Am  08 09 47.026316 +03 21 25.95524  0.583271  1.062656   1.227  0.133   25.598  29.111
  | 2025-May-02 07:00:00.000  m  08 09 47.065535 +03 21 27.01825  0.596403  1.061126   1.518  0.165   25.598  29.111
  | 2025-May-02 08:00:00.000  m  08 09 47.105732 +03 21 28.07985  0.612406  1.059774   2.179  0.236   25.598  29.111
  | 2025-May-02 09:00:00.000  m  08 09 47.147068 +03 21 29.14024  0.630376  1.058636   4.323  0.469   25.598  29.111
  | 2025-May-02 10:00:00.000     08 09 47.189642 +03 21 30.19964  0.649275  1.057733    n.a.   n.a.   25.598  29.111
  | 2025-May-02 11:00:00.000     08 09 47.233478 +03 21 31.25831  0.668001  1.057072    n.a.   n.a.   25.598  29.111
  | 2025-May-02 12:00:00.000     08 09 47.278529 +03 21 32.31647  0.685463  1.056641    n.a.   n.a.   25.599  29.111
  | 2025-May-02 13:00:00.000     08 09 47.324675 +03 21 33.37433  0.700657  1.056415    n.a.   n.a.   25.599  29.111
  | 2025-May-02 14:00:00.000     08 09 47.371736 +03 21 34.43209  0.712736  1.056353    n.a.   n.a.   25.599  29.111
  | 2025-May-02 15:00:00.000 A   08 09 47.419481 +03 21 35.48986  0.721062  1.056402    n.a.   n.a.   25.599  29.111
  | 2025-May-02 16:00:00.000 *   08 09 47.467645 +03 21 36.54773  0.725260  1.056503    n.a.   n.a.   25.599  29.111
  | 2025-May-02 17:00:00.000 *   08 09 47.515949 +03 21 37.60571  0.725233  1.056593    n.a.   n.a.   25.599  29.111
  | 2025-May-02 18:00:00.000 *   08 09 47.564114 +03 21 38.66374  0.721177  1.056609    n.a.   n.a.   25.599  29.111
  | 2025-May-02 19:00:00.000 *   08 09 47.611887 +03 21 39.72171  0.713560  1.056495    n.a.   n.a.   25.599  29.111
  | 2025-May-02 20:00:00.000 *   08 09 47.659051 +03 21 40.77946  0.703098  1.056201    n.a.   n.a.   25.599  29.111
  | 2025-May-02 21:00:00.000 *m  08 09 47.705446 +03 21 41.83679  0.690700  1.055691    n.a.   n.a.   25.599  29.111
  | 2025-May-02 22:00:00.000 *m  08 09 47.750978 +03 21 42.89347  0.677406  1.054945  12.398  1.344   25.599  29.111
  | 2025-May-02 23:00:00.000 *m  08 09 47.795623 +03 21 43.94925  0.664320  1.053955   3.214  0.348   25.599  29.111
  | 2025-May-03 00:00:00.000 *m  08 09 47.839432 +03 21 45.00389  0.652531  1.052735   1.882  0.204   25.599  29.111
  |$$EOE
  |*****************************************************************************************************************
  |Column meaning:
  |
  |TIME
  |
  |  Times PRIOR to 1962 are UT1, a mean-solar time closely related to the
  |prior but now-deprecated GMT. Times AFTER 1962 are in UTC, the current
  |civil or "wall-clock" time-scale. UTC is kept within 0.9 seconds of UT1
  |using integer leap-seconds for 1972 and later years.
  |
  |  Conversion from the internal Barycentric Dynamical Time (TDB) of solar
  |system dynamics to the non-uniform civil UT time-scale requested for output
  |has not been determined for UTC times after the next July or January 1st.
  |Therefore, the last known leap-second is used as a constant over future
  |intervals.
  |
  |  Time tags refer to the UT time-scale conversion from TDB on Earth
  |regardless of observer location within the solar system, although clock
  |rates may differ due to the local gravity field and no analog to "UT"
  |may be defined for that location.
  |
  |  Any 'b' symbol in the 1st-column denotes a B.C. date. First-column blank
  |(" ") denotes an A.D. date.
  |
  |CALENDAR SYSTEM
  |
  |  Mixed calendar mode was active such that calendar dates after AD 1582-Oct-15
  |(if any) are in the modern Gregorian system. Dates prior to 1582-Oct-5 (if any)
  |are in the Julian calendar system, which is automatically extended for dates
  |prior to its adoption on 45-Jan-1 BC.  The Julian calendar is useful for
  |matching historical dates. The Gregorian calendar more accurately corresponds
  |to the Earth's orbital motion and seasons. A "Gregorian-only" calendar mode is
  |available if such physical events are the primary interest.
  |
  |  NOTE: "n.a." in output means quantity "not available" at the print-time.
  |
  |SOLAR PRESENCE (OBSERVING SITE)
  |  Time tag is followed by a blank, then a solar-presence symbol:
  |
  |       '*'  Daylight (refracted solar upper-limb on or above apparent horizon)
  |       'C'  Civil twilight/dawn
  |       'N'  Nautical twilight/dawn
  |       'A'  Astronomical twilight/dawn
  |       ' '  Night OR geocentric ephemeris
  |
  |LUNAR PRESENCE (OBSERVING SITE)
  |  The solar-presence symbol is immediately followed by a lunar-presence symbol:
  |
  |       'm'  Refracted upper-limb of Moon on or above apparent horizon
  |       ' '  Refracted upper-limb of Moon below apparent horizon OR geocentric
  |            ephemeris
  |
  | 'R.A._________(ICRF)_________DEC' =
  |  Astrometric right ascension and declination of the target center with
  |respect to the observing site (coordinate origin) in the reference frame of
  |the planetary ephemeris (ICRF). Compensated for down-leg light-time delay
  |aberration.
  |
  |  Units: RA  in hours-minutes-seconds of time,    HH MM SS.ff{ffff}
  |         DEC in degrees-minutes-seconds of arc,  sDD MN SC.f{ffff}
  |
  | 'dRA*cosD d(DEC)/dt' =
  |  The angular rate of change in apparent RA and DEC of the target. This is
  |with respect to the non-inertial IAU76/80 Earth true equator and equinox
  |of-date reference frame.  d(RA)/dt is multiplied by the cosine of declination
  |to provide a linear rate in the plane-of-sky. Units: ARCSECONDS PER HOUR
  |
  | 'a-mass mag_ex' =
  |    RELATIVE optical airmass and visual magnitude extinction. Airmass is the
  |ratio between the absolute optical airmass for the targets' refracted CENTER
  |point to the absolute optical airmass at zenith. Also output is the estimated
  |visual magnitude extinction due to the atmosphere, as seen by the observer.
  |AVAILABLE ONLY FOR TOPOCENTRIC EARTH SITES WHEN THE TARGET IS ABOVE THE
  |HORIZON.  Units: none (airmass) and magnitudes (extinction).
  |
  | 'T-mag   N-mag' =
  |   Comets' apparent visual total magnitude ("T-mag") and nuclear magnitude
  |("N-mag") using the standard IAU model:
  |
  |   T-mag= M1 + 5*log10(delta) + k1*log10(r)
  |   N-mag= M2 + 5*log10(delta) + k2*log10(r) + phcof*beta
  |
  |   Units: MAGNITUDES
  |
  |Computations by ...
  |
  |    Solar System Dynamics Group, Horizons On-Line Ephemeris System
  |    4800 Oak Grove Drive, Jet Propulsion Laboratory
  |    Pasadena, CA  91109   USA
  |
  |    General site: https://ssd.jpl.nasa.gov/
  |    Mailing list: https://ssd.jpl.nasa.gov/email_list.html
  |    System news : https://ssd.jpl.nasa.gov/horizons/news.html
  |    User Guide  : https://ssd.jpl.nasa.gov/horizons/manual.html
  |    Connect     : browser        https://ssd.jpl.nasa.gov/horizons/app.html#/x
  |                  API            https://ssd-api.jpl.nasa.gov/doc/horizons.html
  |                  command-line   telnet ssd.jpl.nasa.gov 6775
  |                  e-mail/batch   https://ssd.jpl.nasa.gov/ftp/ssd/horizons_batch.txt
  |                  scripts        https://ssd.jpl.nasa.gov/ftp/ssd/SCRIPTS
  |    Author      : Jon.D.Giorgini@jpl.nasa.gov
  |
  |*****************************************************************************************************************
  """.stripMargin,
  Set(("format", "text"), ("MAKE_EPHEM", "YES"), ("CENTER", "T15"), ("COMMAND", "'NAME=1P;CAP'"), ("START_TIME", "'2025-Nov-12 16:43:42.812'"), ("STOP_TIME", "'2025-Nov-12 19:30:22.812'"), ("STEP_SIZE", "3m"), ("extra_prec", "YES"), ("time_digits", "FRACSEC"), ("QUANTITIES", "'1,3,8,9'")) ->
  """
  |API VERSION: 1.2
  |API SOURCE: NASA/JPL Horizons API
  |
  |*******************************************************************************
  |JPL/HORIZONS                      1P/Halley                2026-Jan-12 12:18:50
  |Rec #:90000030        Soln.date: 2025-Nov-21_15:57:34   # obs: 8518 (1835-1994)
  |
  |IAU76/J2000 helio. ecliptic osc. elements (au, days, deg., period=Julian yrs):
  |
  |  EPOCH=  2439875.5 ! 1968-Jan-20.0000000 (TDB)    RMSW= n.a.
  |   EC= .9679359956953212   QR= .5748638313743413   TP= 2446469.9736161465
  |   OM= 59.09894720612437   W= 112.2414314637764    IN= 162.1905300439129
  |   A= 17.92863504856929    MA= 274.3823371364693   ADIST= 35.28240626576424
  |   PER= 75.915252807404    N= .012983244           ANGMOM= .018296559
  |   DAN= 1.78543            DDN= .82795             L= 305.8544912
  |   B= 16.4450919           MOID= .0745097          TP= 1986-Feb-08.4736161465
  |
  |Comet physical (GM= km^3/s^2; RAD= km):
  |   GM= n.a.                RAD= 5.5
  |   M1=  5.5      M2=  13.6     k1=  8.     k2=  5.      PHCOF=  .030
  |Comet non-gravitational force model (AMRAT=m^2/kg;A1-A3=au/d^2;DT=days;R0=au):
  |   AMRAT=  0.                                      DT=  0.
  |   A1= 4.887055233121E-10  A2= 1.554720290005E-10  A3= 0.
  | Standard model:
  |   ALN=  .1112620426   NK=  4.6142   NM=  2.15     NN=  5.093    R0=  2.808
  |
  |COMET comments
  |1: soln ref.= JPL#75, data arc: 1835-08-21 to 1994-01-11
  |2: k1=8.0, k2=5.0, phase coef.=0.03;
  |*******************************************************************************
  |
  |
  |*******************************************************************************
  |Ephemeris / API_USER Mon Jan 12 12:18:50 2026 Pasadena, USA      / Horizons
  |*******************************************************************************
  |Target body name: 1P/Halley                       {source: JPL#75}
  |Center body name: Earth (399)                     {source: DE441}
  |Center-site name: Gemini North Observatory, Maunakea
  |*******************************************************************************
  |Start time      : A.D. 2025-Nov-12 16:43:42.8120 UT
  |Stop  time      : A.D. 2025-Nov-12 19:30:22.8120 UT
  |Step-size       : 3 minutes
  |*******************************************************************************
  |Target pole/equ : undefined
  |Target radii    : 5.5 km
  |Center geodetic : 204.5309, 19.8238126, 4.24672   {E-lon(deg),Lat(deg),Alt(km)}
  |Center cylindric: 204.5309,6006.47419,2150.79851  {E-lon(deg),Dxy(km),Dz(km)}
  |Center pole/equ : ITRF93                          {East-longitude positive}
  |Center radii    : 6378.137, 6378.137, 6356.752 km {Equator_a, b, pole_c}
  |Target primary  : Sun
  |Vis. interferer : MOON (R_eq= 1737.400) km        {source: DE441}
  |Rel. light bend : Sun                             {source: DE441}
  |Rel. lght bnd GM: 1.3271E+11 km^3/s^2
  |Small-body perts: Yes                             {source: SB441-N16}
  |Atmos refraction: NO (AIRLESS)
  |RA format       : HMS
  |Time format     : CAL
  |Calendar mode   : Mixed Julian/Gregorian
  |RTS-only print  : NO
  |EOP file        : eop.260109.p260407
  |EOP coverage    : DATA-BASED 1962-JAN-20 TO 2026-JAN-09. PREDICTS-> 2026-APR-06
  |Units conversion: 1 au= 149597870.700 km, c= 299792.458 km/s, 1 day= 86400.0 s
  |Table cut-offs 1: Elevation (-90.0deg=NO ),Airmass (>38.000=NO), Daylight (NO )
  |Table cut-offs 2: Solar elongation (  0.0,180.0=NO ),Local Hour Angle( 0.0=NO )
  |Table cut-offs 3: RA/DEC angular rate (     0.0=NO )
  |*******************************************************************************
  |Initial IAU76/J2000 heliocentric ecliptic osculating elements (au, days, deg.):
  |  EPOCH=  2439875.5 ! 1968-Jan-20.0000000 (TDB)    RMSW= n.a.
  |   EC= .9679359956953212   QR= .5748638313743413   TP= 2446469.9736161465
  |   OM= 59.09894720612437   W= 112.2414314637764    IN= 162.1905300439129
  |  Equivalent ICRF heliocentric cartesian coordinates (au, au/d):
  |   X=-1.331029360169393E+01  Y= 2.541249958785733E+01  Z= 2.637549316318327E+00
  |  VX= 1.418949944126011E-03 VY=-1.422475975617656E-03 VZ= 4.131321199969281E-05
  |Comet physical (GM= km^3/s^2; RAD= km):
  |   GM= n.a.                RAD= 5.5
  |   M1=  5.5      M2=  13.6     k1=  8.     k2=  5.      PHCOF=  .030
  |Comet non-gravitational force model (AMRAT=m^2/kg;A1-A3=au/d^2;DT=days;R0=au):
  |   AMRAT=  0.                                      DT=  0.
  |   A1= 4.887055233121E-10  A2= 1.554720290005E-10  A3= 0.
  | Standard model:
  |   ALN=  .1112620426   NK=  4.6142   NM=  2.15     NN=  5.093    R0=  2.808
  |*****************************************************************************************************************
  | Date__(UT)__HR:MN:SC.fff     R.A._________(ICRF)_________DEC  dRA*cosD d(DEC)/dt  a-mass mag_ex    T-mag   N-mag
  |*****************************************************************************************************************
  |$$SOE
  | 2025-Nov-12 16:43:42.812 *m  08 21 29.556113 +02 30 44.29204  -1.45667  -0.85351   1.127  0.122   25.572  29.084
  | 2025-Nov-12 16:46:42.812 *m  08 21 29.551258 +02 30 44.24921  -1.45650  -0.85350   1.133  0.123   25.572  29.084
  | 2025-Nov-12 16:49:42.812 *m  08 21 29.546404 +02 30 44.20638  -1.45633  -0.85349   1.139  0.123   25.572  29.084
  | 2025-Nov-12 16:52:42.812 *m  08 21 29.541551 +02 30 44.16355  -1.45615  -0.85347   1.145  0.124   25.572  29.084
  | 2025-Nov-12 16:55:42.812 *m  08 21 29.536698 +02 30 44.12072  -1.45596  -0.85346   1.152  0.125   25.572  29.084
  | 2025-Nov-12 16:58:42.812 *m  08 21 29.531846 +02 30 44.07789  -1.45576  -0.85345   1.159  0.126   25.572  29.084
  | 2025-Nov-12 17:01:42.812 *m  08 21 29.526995 +02 30 44.03506  -1.45555  -0.85344   1.166  0.126   25.572  29.084
  | 2025-Nov-12 17:04:42.812 *m  08 21 29.522144 +02 30 43.99224  -1.45533  -0.85342   1.174  0.127   25.572  29.084
  | 2025-Nov-12 17:07:42.812 *m  08 21 29.517294 +02 30 43.94941  -1.45510  -0.85341   1.182  0.128   25.572  29.084
  | 2025-Nov-12 17:10:42.812 *m  08 21 29.512445 +02 30 43.90658  -1.45486  -0.85339   1.190  0.129   25.572  29.084
  | 2025-Nov-12 17:13:42.812 *m  08 21 29.507597 +02 30 43.86376  -1.45461  -0.85338   1.198  0.130   25.572  29.084
  | 2025-Nov-12 17:16:42.812 *m  08 21 29.502749 +02 30 43.82094  -1.45435  -0.85337   1.207  0.131   25.572  29.084
  | 2025-Nov-12 17:19:42.812 *m  08 21 29.497903 +02 30 43.77811  -1.45408  -0.85335   1.216  0.132   25.572  29.084
  | 2025-Nov-12 17:22:42.812 *m  08 21 29.493057 +02 30 43.73529  -1.45381  -0.85334   1.226  0.133   25.572  29.084
  | 2025-Nov-12 17:25:42.812 *m  08 21 29.488212 +02 30 43.69247  -1.45352  -0.85332   1.236  0.134   25.572  29.084
  | 2025-Nov-12 17:28:42.812 *m  08 21 29.483369 +02 30 43.64965  -1.45322  -0.85331   1.246  0.135   25.572  29.084
  | 2025-Nov-12 17:31:42.812 *m  08 21 29.478526 +02 30 43.60683  -1.45292  -0.85329   1.257  0.136   25.572  29.084
  | 2025-Nov-12 17:34:42.812 *m  08 21 29.473684 +02 30 43.56401  -1.45261  -0.85328   1.268  0.137   25.572  29.084
  | 2025-Nov-12 17:37:42.812 *m  08 21 29.468843 +02 30 43.52119  -1.45228  -0.85326   1.279  0.139   25.572  29.084
  | 2025-Nov-12 17:40:42.812 *m  08 21 29.464004 +02 30 43.47837  -1.45195  -0.85324   1.291  0.140   25.572  29.084
  | 2025-Nov-12 17:43:42.812 *m  08 21 29.459165 +02 30 43.43556  -1.45161  -0.85323   1.303  0.141   25.572  29.084
  | 2025-Nov-12 17:46:42.812 *m  08 21 29.454328 +02 30 43.39274  -1.45127  -0.85321   1.316  0.143   25.572  29.084
  | 2025-Nov-12 17:49:42.812 *m  08 21 29.449492 +02 30 43.34993  -1.45091  -0.85319   1.329  0.144   25.572  29.084
  | 2025-Nov-12 17:52:42.812 *m  08 21 29.444657 +02 30 43.30711  -1.45055  -0.85318   1.343  0.146   25.572  29.084
  | 2025-Nov-12 17:55:42.812 *m  08 21 29.439823 +02 30 43.26430  -1.45017  -0.85316   1.357  0.147   25.572  29.084
  | 2025-Nov-12 17:58:42.812 *m  08 21 29.434991 +02 30 43.22149  -1.44979  -0.85314   1.372  0.149   25.572  29.084
  | 2025-Nov-12 18:01:42.812 *m  08 21 29.430160 +02 30 43.17868  -1.44940  -0.85312   1.387  0.150   25.572  29.084
  | 2025-Nov-12 18:04:42.812 *m  08 21 29.425330 +02 30 43.13587  -1.44900  -0.85310   1.403  0.152   25.572  29.084
  | 2025-Nov-12 18:07:42.812 *m  08 21 29.420501 +02 30 43.09306  -1.44860  -0.85308   1.420  0.154   25.572  29.084
  | 2025-Nov-12 18:10:42.812 *m  08 21 29.415674 +02 30 43.05025  -1.44818  -0.85307   1.437  0.156   25.572  29.084
  | 2025-Nov-12 18:13:42.812 *m  08 21 29.410848 +02 30 43.00744  -1.44776  -0.85305   1.455  0.158   25.572  29.084
  | 2025-Nov-12 18:16:42.812 *m  08 21 29.406024 +02 30 42.96464  -1.44733  -0.85303   1.474  0.160   25.572  29.084
  | 2025-Nov-12 18:19:42.812 *m  08 21 29.401201 +02 30 42.92183  -1.44690  -0.85301   1.493  0.162   25.572  29.084
  | 2025-Nov-12 18:22:42.812 *m  08 21 29.396380 +02 30 42.87903  -1.44645  -0.85299   1.513  0.164   25.572  29.084
  | 2025-Nov-12 18:25:42.812 *m  08 21 29.391560 +02 30 42.83623  -1.44600  -0.85296   1.534  0.166   25.572  29.084
  | 2025-Nov-12 18:28:42.812 *m  08 21 29.386742 +02 30 42.79342  -1.44554  -0.85294   1.556  0.169   25.572  29.084
  | 2025-Nov-12 18:31:42.812 *m  08 21 29.381925 +02 30 42.75062  -1.44508  -0.85292   1.578  0.171   25.572  29.084
  | 2025-Nov-12 18:34:42.812 *m  08 21 29.377109 +02 30 42.70782  -1.44460  -0.85290   1.602  0.174   25.572  29.084
  | 2025-Nov-12 18:37:42.812 *m  08 21 29.372296 +02 30 42.66502  -1.44412  -0.85288   1.626  0.176   25.572  29.084
  | 2025-Nov-12 18:40:42.812 *m  08 21 29.367484 +02 30 42.62223  -1.44364  -0.85286   1.652  0.179   25.572  29.084
  | 2025-Nov-12 18:43:42.812 *m  08 21 29.362673 +02 30 42.57943  -1.44314  -0.85283   1.678  0.182   25.572  29.084
  | 2025-Nov-12 18:46:42.812 *m  08 21 29.357864 +02 30 42.53664  -1.44264  -0.85281   1.706  0.185   25.572  29.084
  | 2025-Nov-12 18:49:42.812 *m  08 21 29.353057 +02 30 42.49384  -1.44214  -0.85279   1.735  0.188   25.572  29.084
  | 2025-Nov-12 18:52:42.812 *m  08 21 29.348252 +02 30 42.45105  -1.44162  -0.85276   1.766  0.191   25.572  29.084
  | 2025-Nov-12 18:55:42.812 *m  08 21 29.343448 +02 30 42.40826  -1.44110  -0.85274   1.797  0.195   25.572  29.084
  | 2025-Nov-12 18:58:42.812 *m  08 21 29.338646 +02 30 42.36547  -1.44058  -0.85271   1.831  0.198   25.572  29.084
  | 2025-Nov-12 19:01:42.812 *m  08 21 29.333846 +02 30 42.32268  -1.44005  -0.85269   1.865  0.202   25.572  29.084
  | 2025-Nov-12 19:04:42.812 *m  08 21 29.329048 +02 30 42.27989  -1.43951  -0.85266   1.902  0.206   25.572  29.084
  | 2025-Nov-12 19:07:42.812 *m  08 21 29.324251 +02 30 42.23711  -1.43896  -0.85264   1.940  0.210   25.572  29.084
  | 2025-Nov-12 19:10:42.812 *m  08 21 29.319456 +02 30 42.19432  -1.43842  -0.85261   1.980  0.215   25.572  29.084
  | 2025-Nov-12 19:13:42.812 *m  08 21 29.314663 +02 30 42.15154  -1.43786  -0.85258   2.022  0.219   25.572  29.084
  | 2025-Nov-12 19:16:42.812 *m  08 21 29.309872 +02 30 42.10876  -1.43730  -0.85256   2.067  0.224   25.572  29.084
  | 2025-Nov-12 19:19:42.812 *m  08 21 29.305083 +02 30 42.06598  -1.43673  -0.85253   2.113  0.229   25.572  29.084
  | 2025-Nov-12 19:22:42.812 *m  08 21 29.300296 +02 30 42.02320  -1.43616  -0.85250   2.162  0.234   25.572  29.084
  | 2025-Nov-12 19:25:42.812 *m  08 21 29.295510 +02 30 41.98042  -1.43559  -0.85247   2.214  0.240   25.572  29.084
  | 2025-Nov-12 19:28:42.812 *m  08 21 29.290727 +02 30 41.93765  -1.43501  -0.85244   2.269  0.246   25.572  29.084
  |$$EOE
  |*****************************************************************************************************************
  |Column meaning:
  |
  |TIME
  |
  |  Times PRIOR to 1962 are UT1, a mean-solar time closely related to the
  |prior but now-deprecated GMT. Times AFTER 1962 are in UTC, the current
  |civil or "wall-clock" time-scale. UTC is kept within 0.9 seconds of UT1
  |using integer leap-seconds for 1972 and later years.
  |
  |  Conversion from the internal Barycentric Dynamical Time (TDB) of solar
  |system dynamics to the non-uniform civil UT time-scale requested for output
  |has not been determined for UTC times after the next July or January 1st.
  |Therefore, the last known leap-second is used as a constant over future
  |intervals.
  |
  |  Time tags refer to the UT time-scale conversion from TDB on Earth
  |regardless of observer location within the solar system, although clock
  |rates may differ due to the local gravity field and no analog to "UT"
  |may be defined for that location.
  |
  |  Any 'b' symbol in the 1st-column denotes a B.C. date. First-column blank
  |(" ") denotes an A.D. date.
  |
  |CALENDAR SYSTEM
  |
  |  Mixed calendar mode was active such that calendar dates after AD 1582-Oct-15
  |(if any) are in the modern Gregorian system. Dates prior to 1582-Oct-5 (if any)
  |are in the Julian calendar system, which is automatically extended for dates
  |prior to its adoption on 45-Jan-1 BC.  The Julian calendar is useful for
  |matching historical dates. The Gregorian calendar more accurately corresponds
  |to the Earth's orbital motion and seasons. A "Gregorian-only" calendar mode is
  |available if such physical events are the primary interest.
  |
  |  NOTE: "n.a." in output means quantity "not available" at the print-time.
  |
  |SOLAR PRESENCE (OBSERVING SITE)
  |  Time tag is followed by a blank, then a solar-presence condition code:
  |
  |       '*'  Daylight (refracted solar upper-limb on or above apparent horizon)
  |       'C'  Civil twilight/dawn
  |       'N'  Nautical twilight/dawn
  |       'A'  Astronomical twilight/dawn
  |       ' '  Night OR geocentric ephemeris
  |
  |LUNAR PRESENCE WITH TARGET RISE/TRANSIT/SET EVENT MARKER (OBSERVING SITE)
  |  The solar-presence code column is immediately followed by another marker:
  |
  |       'm'  Refracted upper-limb of Moon on or above apparent horizon
  |       ' '  Refracted upper-limb of Moon below apparent horizon OR geocentric
  |
  |  The lunar presence marker (an ongoing state) can be over-ridden by a target
  |  event marker if an event has occurred since the last output step:
  |
  |       'r'  Rise          (target body on or went above cut-off RTS elevation)
  |       'e'  Elevation max (target body maximum elevation angle has occurred)
  |       't'  Transit       (target body at or passed through observer meridian)
  |       's'  Set           (target body on or went below cut-off RTS elevation)
  |
  |RTS MARKERS (TVH)
  |  Rise and set are with respect to the reference ellipsoid true visual horizon
  |defined by the elevation cut-off angle. Horizon dip and yellow-light refraction
  |(Earth only) are considered. Accuracy is < or = to twice the requested search
  |step-size.
  |
  | 'R.A._________(ICRF)_________DEC' =
  |  Astrometric right ascension and declination of the target center with
  |respect to the observing site (coordinate origin) in the reference frame of
  |the planetary ephemeris (ICRF). Compensated for down-leg light-time delay
  |aberration.
  |
  |  Units: RA  in hours-minutes-seconds of time,    HH MM SS.ff{ffff}
  |         DEC in degrees-minutes-seconds of arc,  sDD MN SC.f{ffff}
  |
  | 'dRA*cosD d(DEC)/dt' =
  |  The angular rate of change in apparent RA and DEC of the target. This is
  |with respect to the non-inertial IAU76/80 Earth true equator and equinox
  |of-date reference frame.  d(RA)/dt is multiplied by the cosine of declination
  |to provide a linear rate in the plane-of-sky. Units: ARCSECONDS PER HOUR
  |
  | 'a-mass mag_ex' =
  |    RELATIVE optical airmass and visual magnitude extinction. Airmass is the
  |ratio between the absolute optical airmass for the targets' refracted CENTER
  |point to the absolute optical airmass at zenith. Also output is the estimated
  |visual magnitude extinction due to the atmosphere, as seen by the observer.
  |AVAILABLE ONLY FOR TOPOCENTRIC EARTH SITES WHEN THE TARGET IS ABOVE THE
  |HORIZON.  Units: none (airmass) and magnitudes (extinction).
  |
  | 'T-mag   N-mag' =
  |   Comets' apparent visual total magnitude ("T-mag") and nuclear magnitude
  |("N-mag") using the standard IAU model:
  |
  |   T-mag= M1 + 5*log10(delta) + k1*log10(r)
  |   N-mag= M2 + 5*log10(delta) + k2*log10(r) + phcof*beta
  |
  |   Units: MAGNITUDES
  |
  |Computations by ...
  |
  |    Solar System Dynamics Group, Horizons On-Line Ephemeris System
  |    4800 Oak Grove Drive, Jet Propulsion Laboratory
  |    Pasadena, CA  91109   USA
  |
  |    General site: https://ssd.jpl.nasa.gov/
  |    Mailing list: https://ssd.jpl.nasa.gov/email_list.html
  |    System news : https://ssd.jpl.nasa.gov/horizons/news.html
  |    User Guide  : https://ssd.jpl.nasa.gov/horizons/manual.html
  |    Connect     : browser        https://ssd.jpl.nasa.gov/horizons/app.html#/x
  |                  API            https://ssd-api.jpl.nasa.gov/doc/horizons.html
  |                  command-line   telnet ssd.jpl.nasa.gov 6775
  |                  e-mail/batch   https://ssd.jpl.nasa.gov/ftp/ssd/horizons_batch.txt
  |                  scripts        https://ssd.jpl.nasa.gov/ftp/ssd/SCRIPTS
  |    Author      : Jon.D.Giorgini@jpl.nasa.gov
  |
  |*****************************************************************************************************************
  """.stripMargin,
  Set(("format", "text"), ("MAKE_EPHEM", "YES"), ("CENTER", "I11"), ("COMMAND", "'NAME=1P;CAP'"), ("START_TIME", "'2025-Nov-12 16:43:42.812'"), ("STOP_TIME", "'2025-Nov-12 19:30:22.812'"), ("STEP_SIZE", "3m"), ("extra_prec", "YES"), ("time_digits", "FRACSEC"), ("QUANTITIES", "'1,3,8,9'")) ->
  """
  |API VERSION: 1.2
  |API SOURCE: NASA/JPL Horizons API
  |
  |*******************************************************************************
  |JPL/HORIZONS                      1P/Halley                2026-Jan-12 12:19:38
  |Rec #:90000030        Soln.date: 2025-Nov-21_15:57:34   # obs: 8518 (1835-1994)
  |
  |IAU76/J2000 helio. ecliptic osc. elements (au, days, deg., period=Julian yrs):
  |
  |  EPOCH=  2439875.5 ! 1968-Jan-20.0000000 (TDB)    RMSW= n.a.
  |   EC= .9679359956953212   QR= .5748638313743413   TP= 2446469.9736161465
  |   OM= 59.09894720612437   W= 112.2414314637764    IN= 162.1905300439129
  |   A= 17.92863504856929    MA= 274.3823371364693   ADIST= 35.28240626576424
  |   PER= 75.915252807404    N= .012983244           ANGMOM= .018296559
  |   DAN= 1.78543            DDN= .82795             L= 305.8544912
  |   B= 16.4450919           MOID= .0745097          TP= 1986-Feb-08.4736161465
  |
  |Comet physical (GM= km^3/s^2; RAD= km):
  |   GM= n.a.                RAD= 5.5
  |   M1=  5.5      M2=  13.6     k1=  8.     k2=  5.      PHCOF=  .030
  |Comet non-gravitational force model (AMRAT=m^2/kg;A1-A3=au/d^2;DT=days;R0=au):
  |   AMRAT=  0.                                      DT=  0.
  |   A1= 4.887055233121E-10  A2= 1.554720290005E-10  A3= 0.
  | Standard model:
  |   ALN=  .1112620426   NK=  4.6142   NM=  2.15     NN=  5.093    R0=  2.808
  |
  |COMET comments
  |1: soln ref.= JPL#75, data arc: 1835-08-21 to 1994-01-11
  |2: k1=8.0, k2=5.0, phase coef.=0.03;
  |*******************************************************************************
  |
  |
  |*******************************************************************************
  |Ephemeris / API_USER Mon Jan 12 12:19:38 2026 Pasadena, USA      / Horizons
  |*******************************************************************************
  |Target body name: 1P/Halley                       {source: JPL#75}
  |Center body name: Earth (399)                     {source: DE441}
  |Center-site name: Gemini South Obs., Cerro Pachon
  |*******************************************************************************
  |Start time      : A.D. 2025-Nov-12 16:43:42.8120 UT
  |Stop  time      : A.D. 2025-Nov-12 19:30:22.8120 UT
  |Step-size       : 3 minutes
  |*******************************************************************************
  |Target pole/equ : undefined
  |Target radii    : 5.5 km
  |Center geodetic : 289.2634, -30.2406227, 2.71233  {E-lon(deg),Lat(deg),Alt(km)}
  |Center cylindric: 289.2634,5517.21435,-3194.81213 {E-lon(deg),Dxy(km),Dz(km)}
  |Center pole/equ : ITRF93                          {East-longitude positive}
  |Center radii    : 6378.137, 6378.137, 6356.752 km {Equator_a, b, pole_c}
  |Target primary  : Sun
  |Vis. interferer : MOON (R_eq= 1737.400) km        {source: DE441}
  |Rel. light bend : Sun                             {source: DE441}
  |Rel. lght bnd GM: 1.3271E+11 km^3/s^2
  |Small-body perts: Yes                             {source: SB441-N16}
  |Atmos refraction: NO (AIRLESS)
  |RA format       : HMS
  |Time format     : CAL
  |Calendar mode   : Mixed Julian/Gregorian
  |RTS-only print  : NO
  |EOP file        : eop.260109.p260407
  |EOP coverage    : DATA-BASED 1962-JAN-20 TO 2026-JAN-09. PREDICTS-> 2026-APR-06
  |Units conversion: 1 au= 149597870.700 km, c= 299792.458 km/s, 1 day= 86400.0 s
  |Table cut-offs 1: Elevation (-90.0deg=NO ),Airmass (>38.000=NO), Daylight (NO )
  |Table cut-offs 2: Solar elongation (  0.0,180.0=NO ),Local Hour Angle( 0.0=NO )
  |Table cut-offs 3: RA/DEC angular rate (     0.0=NO )
  |*******************************************************************************
  |Initial IAU76/J2000 heliocentric ecliptic osculating elements (au, days, deg.):
  |  EPOCH=  2439875.5 ! 1968-Jan-20.0000000 (TDB)    RMSW= n.a.
  |   EC= .9679359956953212   QR= .5748638313743413   TP= 2446469.9736161465
  |   OM= 59.09894720612437   W= 112.2414314637764    IN= 162.1905300439129
  |  Equivalent ICRF heliocentric cartesian coordinates (au, au/d):
  |   X=-1.331029360169393E+01  Y= 2.541249958785733E+01  Z= 2.637549316318327E+00
  |  VX= 1.418949944126011E-03 VY=-1.422475975617656E-03 VZ= 4.131321199969281E-05
  |Comet physical (GM= km^3/s^2; RAD= km):
  |   GM= n.a.                RAD= 5.5
  |   M1=  5.5      M2=  13.6     k1=  8.     k2=  5.      PHCOF=  .030
  |Comet non-gravitational force model (AMRAT=m^2/kg;A1-A3=au/d^2;DT=days;R0=au):
  |   AMRAT=  0.                                      DT=  0.
  |   A1= 4.887055233121E-10  A2= 1.554720290005E-10  A3= 0.
  | Standard model:
  |   ALN=  .1112620426   NK=  4.6142   NM=  2.15     NN=  5.093    R0=  2.808
  |*****************************************************************************************************************
  | Date__(UT)__HR:MN:SC.fff     R.A._________(ICRF)_________DEC  dRA*cosD d(DEC)/dt  a-mass mag_ex    T-mag   N-mag
  |*****************************************************************************************************************
  |$$SOE
  | 2025-Nov-12 16:43:42.812 *m  08 21 29.548017 +02 30 44.49106  -1.38245  -0.85485    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 16:46:42.812 *   08 21 29.543411 +02 30 44.44817  -1.38188  -0.85480    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 16:49:42.812 *   08 21 29.538806 +02 30 44.40528  -1.38131  -0.85475    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 16:52:42.812 *   08 21 29.534204 +02 30 44.36240  -1.38074  -0.85469    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 16:55:42.812 *   08 21 29.529604 +02 30 44.31952  -1.38018  -0.85464    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 16:58:42.812 *   08 21 29.525005 +02 30 44.27664  -1.37962  -0.85458    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 17:01:42.812 *   08 21 29.520408 +02 30 44.23377  -1.37906  -0.85453    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 17:04:42.812 *   08 21 29.515814 +02 30 44.19089  -1.37851  -0.85447    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 17:07:42.812 *   08 21 29.511220 +02 30 44.14803  -1.37796  -0.85441    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 17:10:42.812 *   08 21 29.506629 +02 30 44.10516  -1.37742  -0.85436    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 17:13:42.812 *   08 21 29.502040 +02 30 44.06230  -1.37688  -0.85430    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 17:16:42.812 *   08 21 29.497452 +02 30 44.01944  -1.37634  -0.85424    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 17:19:42.812 *   08 21 29.492866 +02 30 43.97658  -1.37580  -0.85418    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 17:22:42.812 *   08 21 29.488282 +02 30 43.93372  -1.37528  -0.85412    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 17:25:42.812 *   08 21 29.483700 +02 30 43.89087  -1.37475  -0.85407    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 17:28:42.812 *   08 21 29.479120 +02 30 43.84802  -1.37423  -0.85401    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 17:31:42.812 *   08 21 29.474541 +02 30 43.80518  -1.37372  -0.85395    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 17:34:42.812 *   08 21 29.469964 +02 30 43.76234  -1.37320  -0.85389    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 17:37:42.812 *   08 21 29.465388 +02 30 43.71950  -1.37270  -0.85383    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 17:40:42.812 *   08 21 29.460815 +02 30 43.67666  -1.37220  -0.85377    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 17:43:42.812 *   08 21 29.456243 +02 30 43.63383  -1.37170  -0.85371    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 17:46:42.812 *   08 21 29.451672 +02 30 43.59100  -1.37121  -0.85364    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 17:49:42.812 *   08 21 29.447103 +02 30 43.54817  -1.37073  -0.85358    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 17:52:42.812 *   08 21 29.442536 +02 30 43.50535  -1.37025  -0.85352    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 17:55:42.812 *   08 21 29.437971 +02 30 43.46252  -1.36977  -0.85346    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 17:58:42.812 *   08 21 29.433407 +02 30 43.41971  -1.36930  -0.85340    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 18:01:42.812 *   08 21 29.428844 +02 30 43.37689  -1.36884  -0.85333    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 18:04:42.812 *   08 21 29.424283 +02 30 43.33408  -1.36838  -0.85327    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 18:07:42.812 *   08 21 29.419724 +02 30 43.29127  -1.36793  -0.85320    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 18:10:42.812 *   08 21 29.415166 +02 30 43.24847  -1.36748  -0.85314    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 18:13:42.812 *   08 21 29.410609 +02 30 43.20567  -1.36704  -0.85308    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 18:16:42.812 *   08 21 29.406054 +02 30 43.16287  -1.36661  -0.85301    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 18:19:42.812 *   08 21 29.401501 +02 30 43.12008  -1.36618  -0.85295    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 18:22:42.812 *   08 21 29.396949 +02 30 43.07728  -1.36576  -0.85288    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 18:25:42.812 *   08 21 29.392398 +02 30 43.03450  -1.36535  -0.85282    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 18:28:42.812 *   08 21 29.387849 +02 30 42.99171  -1.36494  -0.85275    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 18:31:42.812 *   08 21 29.383301 +02 30 42.94893  -1.36454  -0.85268    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 18:34:42.812 *   08 21 29.378754 +02 30 42.90615  -1.36415  -0.85262    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 18:37:42.812 *   08 21 29.374209 +02 30 42.86338  -1.36376  -0.85255    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 18:40:42.812 *   08 21 29.369665 +02 30 42.82060  -1.36338  -0.85248    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 18:43:42.812 *   08 21 29.365122 +02 30 42.77784  -1.36301  -0.85241    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 18:46:42.812 *   08 21 29.360580 +02 30 42.73507  -1.36264  -0.85235    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 18:49:42.812 *   08 21 29.356040 +02 30 42.69231  -1.36228  -0.85228    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 18:52:42.812 *   08 21 29.351500 +02 30 42.64955  -1.36193  -0.85221    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 18:55:42.812 *   08 21 29.346962 +02 30 42.60680  -1.36159  -0.85214    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 18:58:42.812 *   08 21 29.342425 +02 30 42.56405  -1.36125  -0.85207    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 19:01:42.812 *   08 21 29.337890 +02 30 42.52130  -1.36092  -0.85200    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 19:04:42.812 *   08 21 29.333355 +02 30 42.47856  -1.36060  -0.85193    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 19:07:42.812 *   08 21 29.328821 +02 30 42.43582  -1.36029  -0.85186    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 19:10:42.812 *   08 21 29.324288 +02 30 42.39308  -1.35999  -0.85179    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 19:13:42.812 *   08 21 29.319757 +02 30 42.35035  -1.35969  -0.85172    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 19:16:42.812 *   08 21 29.315226 +02 30 42.30762  -1.35940  -0.85165    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 19:19:42.812 *   08 21 29.310696 +02 30 42.26489  -1.35912  -0.85158    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 19:22:42.812 *   08 21 29.306168 +02 30 42.22217  -1.35884  -0.85151    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 19:25:42.812 *   08 21 29.301640 +02 30 42.17945  -1.35858  -0.85144    n.a.   n.a.   25.572  29.084
  | 2025-Nov-12 19:28:42.812 *   08 21 29.297113 +02 30 42.13673  -1.35832  -0.85137    n.a.   n.a.   25.572  29.084
  |$$EOE
  |*****************************************************************************************************************
  |Column meaning:
  |
  |TIME
  |
  |  Times PRIOR to 1962 are UT1, a mean-solar time closely related to the
  |prior but now-deprecated GMT. Times AFTER 1962 are in UTC, the current
  |civil or "wall-clock" time-scale. UTC is kept within 0.9 seconds of UT1
  |using integer leap-seconds for 1972 and later years.
  |
  |  Conversion from the internal Barycentric Dynamical Time (TDB) of solar
  |system dynamics to the non-uniform civil UT time-scale requested for output
  |has not been determined for UTC times after the next July or January 1st.
  |Therefore, the last known leap-second is used as a constant over future
  |intervals.
  |
  |  Time tags refer to the UT time-scale conversion from TDB on Earth
  |regardless of observer location within the solar system, although clock
  |rates may differ due to the local gravity field and no analog to "UT"
  |may be defined for that location.
  |
  |  Any 'b' symbol in the 1st-column denotes a B.C. date. First-column blank
  |(" ") denotes an A.D. date.
  |
  |CALENDAR SYSTEM
  |
  |  Mixed calendar mode was active such that calendar dates after AD 1582-Oct-15
  |(if any) are in the modern Gregorian system. Dates prior to 1582-Oct-5 (if any)
  |are in the Julian calendar system, which is automatically extended for dates
  |prior to its adoption on 45-Jan-1 BC.  The Julian calendar is useful for
  |matching historical dates. The Gregorian calendar more accurately corresponds
  |to the Earth's orbital motion and seasons. A "Gregorian-only" calendar mode is
  |available if such physical events are the primary interest.
  |
  |  NOTE: "n.a." in output means quantity "not available" at the print-time.
  |
  |SOLAR PRESENCE (OBSERVING SITE)
  |  Time tag is followed by a blank, then a solar-presence condition code:
  |
  |       '*'  Daylight (refracted solar upper-limb on or above apparent horizon)
  |       'C'  Civil twilight/dawn
  |       'N'  Nautical twilight/dawn
  |       'A'  Astronomical twilight/dawn
  |       ' '  Night OR geocentric ephemeris
  |
  |LUNAR PRESENCE WITH TARGET RISE/TRANSIT/SET EVENT MARKER (OBSERVING SITE)
  |  The solar-presence code column is immediately followed by another marker:
  |
  |       'm'  Refracted upper-limb of Moon on or above apparent horizon
  |       ' '  Refracted upper-limb of Moon below apparent horizon OR geocentric
  |
  |  The lunar presence marker (an ongoing state) can be over-ridden by a target
  |  event marker if an event has occurred since the last output step:
  |
  |       'r'  Rise          (target body on or went above cut-off RTS elevation)
  |       'e'  Elevation max (target body maximum elevation angle has occurred)
  |       't'  Transit       (target body at or passed through observer meridian)
  |       's'  Set           (target body on or went below cut-off RTS elevation)
  |
  |RTS MARKERS (TVH)
  |  Rise and set are with respect to the reference ellipsoid true visual horizon
  |defined by the elevation cut-off angle. Horizon dip and yellow-light refraction
  |(Earth only) are considered. Accuracy is < or = to twice the requested search
  |step-size.
  |
  | 'R.A._________(ICRF)_________DEC' =
  |  Astrometric right ascension and declination of the target center with
  |respect to the observing site (coordinate origin) in the reference frame of
  |the planetary ephemeris (ICRF). Compensated for down-leg light-time delay
  |aberration.
  |
  |  Units: RA  in hours-minutes-seconds of time,    HH MM SS.ff{ffff}
  |         DEC in degrees-minutes-seconds of arc,  sDD MN SC.f{ffff}
  |
  | 'dRA*cosD d(DEC)/dt' =
  |  The angular rate of change in apparent RA and DEC of the target. This is
  |with respect to the non-inertial IAU76/80 Earth true equator and equinox
  |of-date reference frame.  d(RA)/dt is multiplied by the cosine of declination
  |to provide a linear rate in the plane-of-sky. Units: ARCSECONDS PER HOUR
  |
  | 'a-mass mag_ex' =
  |    RELATIVE optical airmass and visual magnitude extinction. Airmass is the
  |ratio between the absolute optical airmass for the targets' refracted CENTER
  |point to the absolute optical airmass at zenith. Also output is the estimated
  |visual magnitude extinction due to the atmosphere, as seen by the observer.
  |AVAILABLE ONLY FOR TOPOCENTRIC EARTH SITES WHEN THE TARGET IS ABOVE THE
  |HORIZON.  Units: none (airmass) and magnitudes (extinction).
  |
  | 'T-mag   N-mag' =
  |   Comets' apparent visual total magnitude ("T-mag") and nuclear magnitude
  |("N-mag") using the standard IAU model:
  |
  |   T-mag= M1 + 5*log10(delta) + k1*log10(r)
  |   N-mag= M2 + 5*log10(delta) + k2*log10(r) + phcof*beta
  |
  |   Units: MAGNITUDES
  |
  |Computations by ...
  |
  |    Solar System Dynamics Group, Horizons On-Line Ephemeris System
  |    4800 Oak Grove Drive, Jet Propulsion Laboratory
  |    Pasadena, CA  91109   USA
  |
  |    General site: https://ssd.jpl.nasa.gov/
  |    Mailing list: https://ssd.jpl.nasa.gov/email_list.html
  |    System news : https://ssd.jpl.nasa.gov/horizons/news.html
  |    User Guide  : https://ssd.jpl.nasa.gov/horizons/manual.html
  |    Connect     : browser        https://ssd.jpl.nasa.gov/horizons/app.html#/x
  |                  API            https://ssd-api.jpl.nasa.gov/doc/horizons.html
  |                  command-line   telnet ssd.jpl.nasa.gov 6775
  |                  e-mail/batch   https://ssd.jpl.nasa.gov/ftp/ssd/horizons_batch.txt
  |                  scripts        https://ssd.jpl.nasa.gov/ftp/ssd/SCRIPTS
  |    Author      : Jon.D.Giorgini@jpl.nasa.gov
  |
  |*****************************************************************************************************************
  """.stripMargin,
  Set(("format", "text"), ("MAKE_EPHEM", "YES"), ("CENTER", "T15"), ("COMMAND", "'NAME=1P;CAP'"), ("START_TIME", "'2025-May-02 00:00:00.000'"), ("STOP_TIME", "'2025-May-03 00:00:00.000'"), ("STEP_SIZE", "60m"), ("extra_prec", "YES"), ("time_digits", "FRACSEC"), ("QUANTITIES", "'1,3,8,9'")) ->
  """
  |API VERSION: 1.2
  |API SOURCE: NASA/JPL Horizons API
  |
  |*******************************************************************************
  |JPL/HORIZONS                      1P/Halley                2025-Nov-24 11:37:17
  |Rec #:90000030        Soln.date: 2025-Nov-21_15:57:34   # obs: 8518 (1835-1994)
  |
  |IAU76/J2000 helio. ecliptic osc. elements (au, days, deg., period=Julian yrs):
  |
  |  EPOCH=  2439875.5 ! 1968-Jan-20.0000000 (TDB)    RMSW= n.a.
  |  EC= .9679359956953212   QR= .5748638313743413   TP= 2446469.9736161465
  |  OM= 59.09894720612437   W= 112.2414314637764    IN= 162.1905300439129
  |  A= 17.92863504856929    MA= 274.3823371364693   ADIST= 35.28240626576424
  |  PER= 75.915252807404    N= .012983244           ANGMOM= .018296559
  |  DAN= 1.78543            DDN= .82795             L= 305.8544912
  |  B= 16.4450919           MOID= .0745097          TP= 1986-Feb-08.4736161465
  |
  |Comet physical (GM= km^3/s^2; RAD= km):
  |  GM= n.a.                RAD= 5.5
  |  M1=  5.5      M2=  13.6     k1=  8.     k2=  5.      PHCOF=  .030
  |Comet non-gravitational force model (AMRAT=m^2/kg;A1-A3=au/d^2;DT=days;R0=au):
  |  AMRAT=  0.                                      DT=  0.
  |  A1= 4.887055233121E-10  A2= 1.554720290005E-10  A3= 0.
  |Standard model:
  |  ALN=  .1112620426   NK=  4.6142   NM=  2.15     NN=  5.093    R0=  2.808
  |
  |COMET comments
  |1: soln ref.= JPL#75, data arc: 1835-08-21 to 1994-01-11
  |2: k1=8.0, k2=5.0, phase coef.=0.03;
  |*******************************************************************************
  |
  |
  |*******************************************************************************
  |Ephemeris / API_USER Mon Nov 24 11:37:17 2025 Pasadena, USA      / Horizons
  |*******************************************************************************
  |Target body name: 1P/Halley                       {source: JPL#75}
  |Center body name: Earth (399)                     {source: DE441}
  |Center-site name: Gemini North Observatory, Maunakea
  |*******************************************************************************
  |Start time      : A.D. 2025-May-02 00:00:00.0000 UT
  |Stop  time      : A.D. 2025-May-03 00:00:00.0000 UT
  |Step-size       : 60 minutes
  |*******************************************************************************
  |Target pole/equ : undefined
  |Target radii    : 5.5 km
  |Center geodetic : 204.5309, 19.8238126, 4.24672   {E-lon(deg),Lat(deg),Alt(km)}
  |Center cylindric: 204.5309,6006.47419,2150.79851  {E-lon(deg),Dxy(km),Dz(km)}
  |Center pole/equ : ITRF93                          {East-longitude positive}
  |Center radii    : 6378.137, 6378.137, 6356.752 km {Equator_a, b, pole_c}
  |Target primary  : Sun
  |Vis. interferer : MOON (R_eq= 1737.400) km        {source: DE441}
  |Rel. light bend : Sun                             {source: DE441}
  |Rel. lght bnd GM: 1.3271E+11 km^3/s^2
  |Small-body perts: Yes                             {source: SB441-N16}
  |Atmos refraction: NO (AIRLESS)
  |RA format       : HMS
  |Time format     : CAL
  |Calendar mode   : Mixed Julian/Gregorian
  |EOP file        : eop.251121.p260217
  |EOP coverage    : DATA-BASED 1962-JAN-20 TO 2025-NOV-21. PREDICTS-> 2026-FEB-16
  |Units conversion: 1 au= 149597870.700 km, c= 299792.458 km/s, 1 day= 86400.0 s
  |Table cut-offs 1: Elevation (-90.0deg=NO ),Airmass (>38.000=NO), Daylight (NO )
  |Table cut-offs 2: Solar elongation (  0.0,180.0=NO ),Local Hour Angle( 0.0=NO )
  |Table cut-offs 3: RA/DEC angular rate (     0.0=NO )
  |*******************************************************************************
  |Initial IAU76/J2000 heliocentric ecliptic osculating elements (au, days, deg.):
  |  EPOCH=  2439875.5 ! 1968-Jan-20.0000000 (TDB)    RMSW= n.a.
  |  EC= .9679359956953212   QR= .5748638313743413   TP= 2446469.9736161465
  |  OM= 59.09894720612437   W= 112.2414314637764    IN= 162.1905300439129
  |  Equivalent ICRF heliocentric cartesian coordinates (au, au/d):
  |  X=-1.331029360169393E+01  Y= 2.541249958785733E+01  Z= 2.637549316318327E+00
  |  VX= 1.418949944126011E-03 VY=-1.422475975617656E-03 VZ= 4.131321199969281E-05
  |Comet physical (GM= km^3/s^2; RAD= km):
  |  GM= n.a.                RAD= 5.5
  |  M1=  5.5      M2=  13.6     k1=  8.     k2=  5.      PHCOF=  .030
  |Comet non-gravitational force model (AMRAT=m^2/kg;A1-A3=au/d^2;DT=days;R0=au):
  |  AMRAT=  0.                                      DT=  0.
  |  A1= 4.887055233121E-10  A2= 1.554720290005E-10  A3= 0.
  |Standard model:
  |  ALN=  .1112620426   NK=  4.6142   NM=  2.15     NN=  5.093    R0=  2.808
  |*****************************************************************************************************************
  |Date__(UT)__HR:MN:SC.fff     R.A._________(ICRF)_________DEC  dRA*cosD d(DEC)/dt  a-mass mag_ex    T-mag   N-mag
  |*****************************************************************************************************************
  |$$SOE
  |2025-May-02 00:00:00.000 *m  08 09 46.797665 +03 21 19.54244  0.585974  1.072429   1.931  0.210   25.598  29.111
  |2025-May-02 01:00:00.000 *m  08 09 46.836306 +03 21 20.61530  0.576317  1.071027   1.415  0.154   25.598  29.111
  |2025-May-02 02:00:00.000 *m  08 09 46.874400 +03 21 21.68666  0.569751  1.069460   1.177  0.128   25.598  29.111
  |2025-May-02 03:00:00.000 *m  08 09 46.912179 +03 21 22.75638  0.566918  1.067778   1.069  0.116   25.598  29.111
  |2025-May-02 04:00:00.000 *m  08 09 46.949905 +03 21 23.82438  0.568205  1.066042   1.043  0.114   25.598  29.111
  |2025-May-02 05:00:00.000 Cm  08 09 46.987858 +03 21 24.89065  0.573718  1.064313   1.090  0.119   25.598  29.111
  |2025-May-02 06:00:00.000 Am  08 09 47.026316 +03 21 25.95524  0.583271  1.062656   1.227  0.134   25.598  29.111
  |2025-May-02 07:00:00.000  m  08 09 47.065535 +03 21 27.01825  0.596403  1.061126   1.518  0.165   25.598  29.111
  |2025-May-02 08:00:00.000  m  08 09 47.105732 +03 21 28.07985  0.612406  1.059774   2.179  0.237   25.598  29.111
  |2025-May-02 09:00:00.000  m  08 09 47.147069 +03 21 29.14024  0.630376  1.058636   4.323  0.471   25.598  29.111
  |2025-May-02 10:00:00.000     08 09 47.189642 +03 21 30.19964  0.649275  1.057733    n.a.   n.a.   25.598  29.111
  |2025-May-02 11:00:00.000     08 09 47.233479 +03 21 31.25831  0.668001  1.057072    n.a.   n.a.   25.598  29.111
  |2025-May-02 12:00:00.000     08 09 47.278529 +03 21 32.31647  0.685463  1.056642    n.a.   n.a.   25.599  29.111
  |2025-May-02 13:00:00.000     08 09 47.324675 +03 21 33.37433  0.700657  1.056415    n.a.   n.a.   25.599  29.111
  |2025-May-02 14:00:00.000     08 09 47.371736 +03 21 34.43209  0.712735  1.056353    n.a.   n.a.   25.599  29.111
  |2025-May-02 15:00:00.000 A   08 09 47.419481 +03 21 35.48986  0.721062  1.056402    n.a.   n.a.   25.599  29.111
  |2025-May-02 16:00:00.000 *   08 09 47.467645 +03 21 36.54773  0.725260  1.056503    n.a.   n.a.   25.599  29.111
  |2025-May-02 17:00:00.000 *   08 09 47.515949 +03 21 37.60571  0.725233  1.056593    n.a.   n.a.   25.599  29.111
  |2025-May-02 18:00:00.000 *   08 09 47.564114 +03 21 38.66374  0.721176  1.056609    n.a.   n.a.   25.599  29.111
  |2025-May-02 19:00:00.000 *   08 09 47.611887 +03 21 39.72171  0.713560  1.056495    n.a.   n.a.   25.599  29.111
  |2025-May-02 20:00:00.000 *   08 09 47.659051 +03 21 40.77946  0.703098  1.056201    n.a.   n.a.   25.599  29.111
  |2025-May-02 21:00:00.000 *m  08 09 47.705446 +03 21 41.83679  0.690699  1.055691    n.a.   n.a.   25.599  29.111
  |2025-May-02 22:00:00.000 *m  08 09 47.750978 +03 21 42.89347  0.677406  1.054945  12.398  1.350   25.599  29.111
  |2025-May-02 23:00:00.000 *m  08 09 47.795623 +03 21 43.94925  0.664320  1.053955   3.214  0.350   25.599  29.111
  |2025-May-03 00:00:00.000 *m  08 09 47.839432 +03 21 45.00389  0.652531  1.052735   1.882  0.205   25.599  29.111
  |$$EOE
  |*****************************************************************************************************************
  |Column meaning:
  |
  |TIME
  |
  |  Times PRIOR to 1962 are UT1, a mean-solar time closely related to the
  |prior but now-deprecated GMT. Times AFTER 1962 are in UTC, the current
  |civil or "wall-clock" time-scale. UTC is kept within 0.9 seconds of UT1
  |using integer leap-seconds for 1972 and later years.
  |
  |  Conversion from the internal Barycentric Dynamical Time (TDB) of solar
  |system dynamics to the non-uniform civil UT time-scale requested for output
  |has not been determined for UTC times after the next July or January 1st.
  |Therefore, the last known leap-second is used as a constant over future
  |intervals.
  |
  |  Time tags refer to the UT time-scale conversion from TDB on Earth
  |regardless of observer location within the solar system, although clock
  |rates may differ due to the local gravity field and no analog to "UT"
  |may be defined for that location.
  |
  |  Any 'b' symbol in the 1st-column denotes a B.C. date. First-column blank
  |(" ") denotes an A.D. date.
  |
  |CALENDAR SYSTEM
  |
  |  Mixed calendar mode was active such that calendar dates after AD 1582-Oct-15
  |(if any) are in the modern Gregorian system. Dates prior to 1582-Oct-5 (if any)
  |are in the Julian calendar system, which is automatically extended for dates
  |prior to its adoption on 45-Jan-1 BC.  The Julian calendar is useful for
  |matching historical dates. The Gregorian calendar more accurately corresponds
  |to the Earth's orbital motion and seasons. A "Gregorian-only" calendar mode is
  |available if such physical events are the primary interest.
  |
  |  NOTE: "n.a." in output means quantity "not available" at the print-time.
  |
  |SOLAR PRESENCE (OBSERVING SITE)
  |  Time tag is followed by a blank, then a solar-presence symbol:
  |
  |      '*'  Daylight (refracted solar upper-limb on or above apparent horizon)
  |      'C'  Civil twilight/dawn
  |      'N'  Nautical twilight/dawn
  |      'A'  Astronomical twilight/dawn
  |      ' '  Night OR geocentric ephemeris
  |
  |LUNAR PRESENCE (OBSERVING SITE)
  |  The solar-presence symbol is immediately followed by a lunar-presence symbol:
  |
  |      'm'  Refracted upper-limb of Moon on or above apparent horizon
  |      ' '  Refracted upper-limb of Moon below apparent horizon OR geocentric
  |            ephemeris
  |
  |'R.A._________(ICRF)_________DEC' =
  |  Astrometric right ascension and declination of the target center with
  |respect to the observing site (coordinate origin) in the reference frame of
  |the planetary ephemeris (ICRF). Compensated for down-leg light-time delay
  |aberration.
  |
  |  Units: RA  in hours-minutes-seconds of time,    HH MM SS.ff{ffff}
  |        DEC in degrees-minutes-seconds of arc,  sDD MN SC.f{ffff}
  |
  |'dRA*cosD d(DEC)/dt' =
  |  The angular rate of change in apparent RA and DEC of the target. This is
  |with respect to the non-inertial IAU76/80 Earth true equator and equinox
  |of-date reference frame.  d(RA)/dt is multiplied by the cosine of declination
  |to provide a linear rate in the plane-of-sky. Units: ARCSECONDS PER HOUR
  |
  |'a-mass mag_ex' =
  |    RELATIVE optical airmass and visual magnitude extinction. Airmass is the
  |ratio between the absolute optical airmass for the targets' refracted CENTER
  |point to the absolute optical airmass at zenith. Also output is the estimated
  |visual magnitude extinction due to the atmosphere, as seen by the observer.
  |AVAILABLE ONLY FOR TOPOCENTRIC EARTH SITES WHEN THE TARGET IS ABOVE THE
  |HORIZON.  Units: none (airmass) and magnitudes (extinction).
  |
  |'T-mag   N-mag' =
  |  Comets' apparent visual total magnitude ("T-mag") and nuclear magnitude
  |("N-mag") using the standard IAU model:
  |
  |  T-mag= M1 + 5*log10(delta) + k1*log10(r)
  |  N-mag= M2 + 5*log10(delta) + k2*log10(r) + phcof*beta
  |
  |  Units: MAGNITUDES
  |
  |Computations by ...
  |
  |    Solar System Dynamics Group, Horizons On-Line Ephemeris System
  |    4800 Oak Grove Drive, Jet Propulsion Laboratory
  |    Pasadena, CA  91109   USA
  |
  |    General site: https://ssd.jpl.nasa.gov/
  |    Mailing list: https://ssd.jpl.nasa.gov/email_list.html
  |    System news : https://ssd.jpl.nasa.gov/horizons/news.html
  |    User Guide  : https://ssd.jpl.nasa.gov/horizons/manual.html
  |    Connect     : browser        https://ssd.jpl.nasa.gov/horizons/app.html#/x
  |                  API            https://ssd-api.jpl.nasa.gov/doc/horizons.html
  |                  command-line   telnet ssd.jpl.nasa.gov 6775
  |                  e-mail/batch   https://ssd.jpl.nasa.gov/ftp/ssd/horizons_batch.txt
  |                  scripts        https://ssd.jpl.nasa.gov/ftp/ssd/SCRIPTS
  |    Author      : Jon.D.Giorgini@jpl.nasa.gov
  |
  |*****************************************************************************************************************
  |""".stripMargin
  )

  /**
   * Re-runs the Archive Duplication Search, returning the resulting
   * `archiveDuplication` payload with the requested fields selected.
   */
  def refreshArchiveDuplicationAs(
    user:   User,
    oid:    Observation.Id,
    fields: String = "state matchCount saturated error"
  ): IO[Json] =
    query(
      user  = user,
      query = s"""
        mutation {
          refreshArchiveDuplication(input: { observationId: ${oid.asJson} }) {
            archiveDuplication { $fields }
          }
        }
      """
    ).map(_.hcursor.downFields("refreshArchiveDuplication", "archiveDuplication").focus.get)

  def setIsSplittableAs(
    user:         User,
    oid:          Observation.Id,
    isSplittable: Boolean
  ): IO[Unit] =
    query(
      user  = user,
      query = s"""
        mutation {
          updateObservations(input: {
            SET: {
              schedulingConstraints: {
                schedulingMode: ${if isSplittable then "UNCONSTRAINED" else "NO_SPLITTING"}
              }
            }
            WHERE: {
              id: { EQ: "$oid" }
            }
          }) {
            observations {
              id
            }
          }
        }
      """
    ).void

}
