// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package query

import cats.effect.IO
import cats.syntax.all.*
import eu.timepit.refined.types.string.NonEmptyString
import io.circe.Json
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.enums.DaytimeCalibrationObservingModeType
import lucuma.core.enums.ExchangeObservingModeType
import lucuma.core.enums.Flamingos2Disperser
import lucuma.core.enums.GhostResolutionMode
import lucuma.core.enums.GmosNorthFilter
import lucuma.core.enums.GmosNorthGrating
import lucuma.core.enums.GmosSouthFilter
import lucuma.core.enums.GmosSouthGrating
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.SlitOffsetMode
import lucuma.core.enums.VisitorObservingModeType
import lucuma.core.model.CloudExtinction
import lucuma.core.model.ConfigurationRequest
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.Target
import lucuma.core.model.User
import lucuma.core.syntax.string.*
import lucuma.core.util.Enumerated
import lucuma.odb.graphql.mutation.UpdateObservationsOps
import lucuma.odb.isImplemented

class observation_configurationRequests
  extends OdbSuite
     with ObservingModeSetupOperations
     with UpdateObservationsOps {

  val pi       = TestUsers.Standard.pi(1, 30)
  val admin    = TestUsers.Standard.admin(2, 31)
  val validUsers = List(pi, admin)

  /** Mutations that are relevant to configuration requests. */
  object Mutation {

    def forFlamingos2LongSlit(user: User, oid: Observation.Id, disperser: Flamingos2Disperser): IO[Unit] =
      updateObservationAs(user, oid):
        s"""
          observingMode: {
            flamingos2LongSlit: {
              disperser: ${disperser.tag.toScreamingSnakeCase}
            }
          }
        """

    def forGhostIfu(user: User, oid: Observation.Id, resolutionMode: GhostResolutionMode): IO[Unit] =
      updateObservationAs(user, oid):
        s"""
          observingMode: {
            ghostIfu: {
              resolutionMode: ${resolutionMode.tag.toScreamingSnakeCase}
            }
          }
        """

    private def gmosImagingObservingMode[L: Enumerated](
      site:    String,
      filters: List[L]
    ): String =
      val fs = filters.map: f =>
        s"{ filter: ${Enumerated[L].tag(f).toScreamingSnakeCase} }"

      s"""
        observingMode: {
          gmos${site}Imaging: {
            variant: {
              interleaved: {
              }
            }
            filters: ${fs.mkString("[", ",\n", "]")}
          }
        }
      """

    def forGmosNorthImaging(user: User, oid: Observation.Id, filters: List[GmosNorthFilter]): IO[Unit] =
      updateObservationAs(user, oid):
        gmosImagingObservingMode("North", filters)

    def forGmosSouthImaging(user: User, oid: Observation.Id, filters: List[GmosSouthFilter]): IO[Unit] =
      updateObservationAs(user, oid):
        gmosImagingObservingMode("South", filters)

    def forGmosNorthIfu(user: User, oid: Observation.Id, grating: GmosNorthGrating): IO[Unit] =
      updateObservationAs(user, oid):
        s"""
          observingMode: {
            gmosNorthIfu: {
              grating: ${grating.tag.toScreamingSnakeCase}
            }
          }
        """

    def forGmosSouthIfu(user: User, oid: Observation.Id, grating: GmosSouthGrating): IO[Unit] =
      updateObservationAs(user, oid):
        s"""
          observingMode: {
            gmosSouthIfu: {
              grating: ${grating.tag.toScreamingSnakeCase}
            }
          }
        """

    def forGmosNorthLongSlit(user: User, oid: Observation.Id, grating: GmosNorthGrating): IO[Unit] =
      updateObservationAs(user, oid):
        s"""
          observingMode: {
            gmosNorthLongSlit: {
              grating: ${grating.tag.toScreamingSnakeCase}
            }
          }
        """

    def forGmosSouthLongSlit(user: User, oid: Observation.Id, grating: GmosSouthGrating): IO[Unit] =
      updateObservationAs(user, oid):
        s"""
          observingMode: {
            gmosSouthLongSlit: {
              grating: ${grating.tag.toScreamingSnakeCase}
            }
          }
        """

    def forIgrins2LongSlit(user: User, oid: Observation.Id, offsetMode: SlitOffsetMode): IO[Unit] =
      val configs = offsetMode match
        case SlitOffsetMode.NodAlongSlit =>
          "alongSlit: [ { q: { arcseconds: -1.5 }, guiding: ENABLED } ]"
        case SlitOffsetMode.NodToSky     =>
          "toSky: [ { offset: { p: { arcseconds: 10 }, q: { arcseconds: 10 } }, guiding: DISABLED } ]"
      updateObservationAs(user, oid):
        s"""
          observingMode: {
            igrins2LongSlit: {
              explicitTelescopeConfigs: { $configs }
            }
          }
        """

  }

  def baseMutation(user: User, oid: Observation.Id, mode: ObservingModeType): IO[Unit] =
    mode match
      case _: ExchangeObservingModeType         => IO.unit
      case _: DaytimeCalibrationObservingModeType           => IO.unit
      case ObservingModeType.Flamingos2Imaging  => IO.unit
      case ObservingModeType.Flamingos2LongSlit => Mutation.forFlamingos2LongSlit(user, oid, Flamingos2Disperser.R1200HK)
      case ObservingModeType.Flamingos2Mos      => IO.unit
      case ObservingModeType.GhostIfu           => Mutation.forGhostIfu(user, oid, GhostResolutionMode.Standard)
      case ObservingModeType.GmosNorthLongSlit  => Mutation.forGmosNorthLongSlit(user, oid, GmosNorthGrating.B480_G5309)
      case ObservingModeType.GmosNorthImaging   => Mutation.forGmosNorthImaging(user, oid, List(GmosNorthFilter.CaT, GmosNorthFilter.DS920))
      case ObservingModeType.GmosNorthMos       => IO.unit
      case ObservingModeType.GmosSouthLongSlit  => Mutation.forGmosSouthLongSlit(user, oid, GmosSouthGrating.B480_G5327)
      case ObservingModeType.GmosSouthImaging   => Mutation.forGmosSouthImaging(user, oid, List(GmosSouthFilter.CaT, GmosSouthFilter.GG455))
      case ObservingModeType.GmosSouthMos       => IO.unit
      case ObservingModeType.GmosNorthIfu       => Mutation.forGmosNorthIfu(user, oid, GmosNorthGrating.B480_G5309)
      case ObservingModeType.GmosSouthIfu       => Mutation.forGmosSouthIfu(user, oid, GmosSouthGrating.B480_G5327)
      case ObservingModeType.GnirsImaging       => IO.unit
      case ObservingModeType.GnirsLongSlit | ObservingModeType.GnirsIfu => IO.unit // TODO implement Gnirs
      case ObservingModeType.Igrins2LongSlit    => Mutation.forIgrins2LongSlit(user, oid, SlitOffsetMode.NodAlongSlit)
      case ObservingModeType.ScorpioImaging     => IO.unit
      case ObservingModeType.ScorpioLongSlit    => IO.unit
      case _: VisitorObservingModeType          => IO.unit

  def compatibleMutation(user: User, oid: Observation.Id, mode: ObservingModeType): IO[Unit] =
    mode match
      case _: ExchangeObservingModeType         => IO.unit
      case _: DaytimeCalibrationObservingModeType           => IO.unit
      case ObservingModeType.Flamingos2Imaging  => IO.unit
      case ObservingModeType.Flamingos2LongSlit => IO.unit // no changes are compatible
      case ObservingModeType.Flamingos2Mos      => IO.unit
      case ObservingModeType.GhostIfu           => IO.unit
      case ObservingModeType.GmosNorthLongSlit  => IO.unit // no changes are compatible
      case ObservingModeType.GmosNorthImaging   => Mutation.forGmosNorthImaging(user, oid, List(GmosNorthFilter.DS920)) // subset of original, ok
      case ObservingModeType.GmosNorthMos       => IO.unit
      case ObservingModeType.GmosSouthLongSlit  => IO.unit // no changes are compatible
      case ObservingModeType.GmosSouthImaging   => Mutation.forGmosSouthImaging(user, oid, List(GmosSouthFilter.GG455)) // subset of original, ok
      case ObservingModeType.GmosSouthMos       => IO.unit
      // GMOS IFU support will be implemented in a future PR.
      case ObservingModeType.GmosNorthIfu | ObservingModeType.GmosSouthIfu => IO.unit // no changes are compatible
      case ObservingModeType.GnirsImaging       => IO.unit
      case ObservingModeType.GnirsLongSlit | ObservingModeType.GnirsIfu => IO.unit // TODO implement Gnirs
      case ObservingModeType.Igrins2LongSlit    => IO.unit // no changes are compatible
      case ObservingModeType.ScorpioImaging     => IO.unit
      case ObservingModeType.ScorpioLongSlit    => IO.unit
      case _: VisitorObservingModeType          => IO.unit

  def incompatibleMutation(user: User, oid: Observation.Id, mode: ObservingModeType): Option[IO[Unit]] =
    mode match
      case _: ExchangeObservingModeType         => None
      case _: DaytimeCalibrationObservingModeType           => None
      case ObservingModeType.Flamingos2Imaging  => None
      case ObservingModeType.Flamingos2LongSlit => Some(Mutation.forFlamingos2LongSlit(user, oid, Flamingos2Disperser.R1200JH))
      case ObservingModeType.Flamingos2Mos      => None
      case ObservingModeType.GhostIfu           => Some(Mutation.forGhostIfu(user, oid, GhostResolutionMode.High))
      case ObservingModeType.GmosNorthLongSlit  => Some(Mutation.forGmosNorthLongSlit(user, oid, GmosNorthGrating.B1200_G5301))
      case ObservingModeType.GmosNorthImaging   => Some(Mutation.forGmosNorthImaging(user, oid, List(GmosNorthFilter.GG455, GmosNorthFilter.GPrime_GG455))) // adds filters
      case ObservingModeType.GmosNorthMos       => None
      case ObservingModeType.GmosSouthLongSlit  => Some(Mutation.forGmosSouthLongSlit(user, oid, GmosSouthGrating.R600_G5324))
      case ObservingModeType.GmosSouthImaging   => Some(Mutation.forGmosSouthImaging(user, oid, List(GmosSouthFilter.GG455, GmosSouthFilter.GPrime_GG455))) // adds filters
      case ObservingModeType.GmosSouthMos       => None
      case ObservingModeType.GmosNorthIfu       =>
        Some(Mutation.forGmosNorthIfu(user, oid, GmosNorthGrating.R831_G5302))
      case ObservingModeType.GmosSouthIfu       =>
        Some(Mutation.forGmosSouthIfu(user, oid, GmosSouthGrating.R600_G5324))
      case ObservingModeType.GnirsImaging       => None
      case ObservingModeType.GnirsLongSlit | ObservingModeType.GnirsIfu => Some(IO.unit) // TODO implement Gnirs
      case ObservingModeType.Igrins2LongSlit    => None // Mutation.forIgrins2LongSlit(user, oid, SlitOffsetMode.NodToSky)
      case ObservingModeType.ScorpioImaging     => None
      case ObservingModeType.ScorpioLongSlit    => None
      case _: VisitorObservingModeType          => None

  private def updateObservationAs(user: User, oid: Observation.Id)(update: String): IO[Unit] =
    updateObservation(user, oid, update,
      query = """
        observations {
          id
        }
      """,
      expected = Right(json"""
        {
          "updateObservations": {
            "observations": [
              {
                "id": $oid
              }
            ]
          }
        }
      """)
    )

  private def setExplicitBaseAs(user: User, oid: Observation.Id, hms: String, dms: String): IO[Unit] =
    updateObservationAs(user, oid):
      s"""
        targetEnvironment: {
          explicitBase: {
            ra: { hms: "$hms"},
            dec: { dms: "$dms"}
          }
        }
      """

  private def updateCloudExtinction(user: User, oid: Observation.Id, cloudExtinction: CloudExtinction.Preset): IO[Unit] =
    updateObservationAs(user, oid):
      s"""
        constraintSet: {
          cloudExtinction: ${cloudExtinction.tag.toUpperCase()}
        }
      """

  private def expectRequests(user: User, oid: Observation.Id, ids: List[ConfigurationRequest.Id]): IO[Unit] =
    expect(
      user = user,
      query = s"""
        query {
          observation(observationId: "$oid") {
            configurationRequests {
              id
            }
          }
        }
      """,
      expected = Right(json"""
        {
          "observation" : {
            "configurationRequests" : ${ids.map(id => Json.obj("id" -> id.asJson))}
          }
        }
      """)
    )

  // set up cfp, program, and fullt configured observation
  private def setup(too: Boolean, mode: ObservingModeType): IO[Observation.Id] =
    for
      cfpid <- createGeminiCallForProposalsAs(admin)
      pid   <- createProgramAs(pi, "Foo")
      _     <- addProposal(pi, pid, Some(cfpid), None)
      tid   <- if !too then createTargetWithProfileAs(pi, pid) else createOpportunityTargetAs(pi, pid)
      oid   <-
        mode match
          case e: ExchangeObservingModeType         => createExchangeModeObservationAs(pi, pid, e, tid)
          case _: DaytimeCalibrationObservingModeType           => IO.raiseError(new RuntimeException("Daytime calibrations have no configuration requests"))
          case ObservingModeType.Flamingos2Imaging  => IO.raiseError(new RuntimeException("Flamingos2 imaging not supported yet"))
          case ObservingModeType.Flamingos2LongSlit => createFlamingos2LongSlitObservationAs(pi, pid, List(tid))
          case ObservingModeType.Flamingos2Mos      => createObservationAs(pi, pid, ObservingModeType.Flamingos2Mos.some, tid)
          case ObservingModeType.GhostIfu           => createGhostIfuObservationAs(pi, pid, List(tid))
          case ObservingModeType.GmosNorthLongSlit  => createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
          case ObservingModeType.GmosNorthImaging   => createGmosNorthImagingObservationAs(pi, pid, tid)
          case ObservingModeType.GmosNorthMos       => createObservationAs(pi, pid, ObservingModeType.GmosNorthMos.some, tid)
          case ObservingModeType.GmosSouthLongSlit  => createGmosSouthLongSlitObservationAs(pi, pid, List(tid))
          case ObservingModeType.GmosSouthImaging   => createGmosSouthImagingObservationAs(pi, pid, tid)
          case ObservingModeType.GmosSouthMos       => createObservationAs(pi, pid, ObservingModeType.GmosSouthMos.some, tid)
          case ObservingModeType.GmosNorthIfu       => createGmosNorthIfuObservationAs(pi, pid, List(tid))
          case ObservingModeType.GmosSouthIfu       => createGmosSouthIfuObservationAs(pi, pid, List(tid))
          case ObservingModeType.GnirsImaging       => IO.raiseError(new RuntimeException("GNIRS imaging not supported yet"))
          case ObservingModeType.GnirsLongSlit | ObservingModeType.GnirsIfu => IO.raiseError(new RuntimeException("GNIRS not supported yet"))
          case ObservingModeType.Igrins2LongSlit    => createIgrins2LongSlitObservationAs(pi, pid, tid)
          case ObservingModeType.ScorpioImaging     => IO.raiseError(new RuntimeException("SCORPIO not supported yet"))
          case ObservingModeType.ScorpioLongSlit    => IO.raiseError(new RuntimeException("SCORPIO not supported yet"))
          case v: VisitorObservingModeType          => createVisitorModeObservationAs(pi, pid, v, tid)
    yield oid

  Enumerated[ObservingModeType].all.filter(_.isImplemented).foreach { mode =>
    List(false, true).foreach { too =>

      val prefix = s"[$mode, ${if too then "opportunity" else "sidereal"}]"

      test(s"$prefix create and select some configuration requests, expect deduplication"):
        for
          oid   <- setup(too, mode)
          ids   <- createConfigurationRequestAs(pi, oid).replicateA(2)
          _     <- expectRequests(pi, oid, ids.distinct)
        yield ()

      test(s"$prefix request should apply to identical obs"):
        for
          oid   <- setup(too, mode)
          oid2  <- cloneObservationAs(pi, oid)
          mid   <- createConfigurationRequestAs(pi, oid)
          _     <- expectRequests(pi, oid2, List(mid))
        yield ()

      test(s"$prefix request should apply for nearby base position"):
        for
          oid  <- setup(too, mode)
          _    <- setExplicitBaseAs(pi, oid, "1:00:00", "2:00:00")
          mid  <- createConfigurationRequestAs(pi, oid)
          _    <- setExplicitBaseAs(pi, oid, "1:00:00.01", "2:00:00.01")
          _    <- expectRequests(pi, oid, List(mid))
        yield ()

      test(s"$prefix request should not apply for faraway base position"):
        for
          oid  <- setup(too, mode)
          _    <- setExplicitBaseAs(pi, oid, "1:00:00", "2:00:00")
          mid  <- createConfigurationRequestAs(pi, oid)
          _    <- setExplicitBaseAs(pi, oid, "3:00:00", "4:00:00")
          _    <- expectRequests(pi, oid, Nil)
        yield ()

      test(s"$prefix request should apply when base position is moved back"):
        for
          oid  <- setup(too, mode)
          _    <- setExplicitBaseAs(pi, oid, "1:00:00", "2:00:00")
          mid  <- createConfigurationRequestAs(pi, oid)
          _    <- setExplicitBaseAs(pi, oid, "3:00:00", "4:00:00")
          _    <- expectRequests(pi, oid, Nil) // sanity check
          _    <- setExplicitBaseAs(pi, oid, "1:00:00", "2:00:00")
          _    <- expectRequests(pi, oid, List(mid))
        yield ()

      test(s"$prefix request should apply after compatible mutation"):
        for
          oid  <- setup(too, mode)
          _    <- baseMutation(pi, oid, mode)
          mid  <- createConfigurationRequestAs(pi, oid)
          _    <- compatibleMutation(pi, oid, mode)
          _    <- expectRequests(pi, oid, List(mid))
        yield ()

      test(s"$prefix request should not apply after incompatible mutation"):
        for
          oid  <- setup(too, mode)
          _    <- baseMutation(pi, oid, mode)
          mid  <- createConfigurationRequestAs(pi, oid)
          _    <- incompatibleMutation(pi, oid, mode).traverse: mut =>
            mut >> expectRequests(pi, oid, Nil)
        yield ()

      test(s"$prefix request should not apply for narrower conditions"):
        for
          oid  <- setup(too, mode)
          _    <- updateCloudExtinction(pi, oid, CloudExtinction.Preset.PointFive)
          mid  <- createConfigurationRequestAs(pi, oid)
          _    <- updateCloudExtinction(pi, oid, CloudExtinction.Preset.PointThree) // can't ask for better conditions
          _    <- expectRequests(pi, oid, Nil)
        yield ()

      test(s"$prefix request should apply for wider conditions"):
        for
          oid  <- setup(too, mode)
          _    <- updateCloudExtinction(pi, oid, CloudExtinction.Preset.PointThree)
          mid  <- createConfigurationRequestAs(pi, oid)
          _    <- updateCloudExtinction(pi, oid, CloudExtinction.Preset.PointFive) // ok to ask for worse conditions
          _    <- expectRequests(pi, oid, List(mid))
        yield ()

    }
  }

  // Flamingos-2 and GNIRS imaging sit outside the generic loop above (see `UnImplementedModes`),
  // so their approval rule is pinned here: an approved request covers any subset of its filters,
  // adding a filter needs a new request, and the GNIRS camera must match (sc-9766).
  private def imagingObservation(create: (Program.Id, Target.Id) => IO[Observation.Id]): IO[Observation.Id] =
    for
      cfpid <- createGeminiCallForProposalsAs(admin)
      pid   <- createProgramAs(pi, "Foo")
      _     <- addProposal(pi, pid, Some(cfpid), None)
      tid   <- createTargetWithProfileAs(pi, pid)
      oid   <- create(pid, tid)
    yield oid

  private def assertCoverageAfter(
    create:  (Program.Id, Target.Id) => IO[Observation.Id],
    update:  String,
    covered: Boolean
  ): IO[Unit] =
    for
      oid <- imagingObservation(create)
      rid <- createConfigurationRequestAs(pi, oid)
      _   <- expectRequests(pi, oid, List(rid)) // sanity check
      _   <- updateObservationAs(pi, oid)(s"observingMode: { $update }")
      _   <- expectRequests(pi, oid, if covered then List(rid) else Nil)
    yield ()

  private def filterList(filters: String*): String =
    filters.map(f => s"{ filter: $f }").mkString("[", ", ", "]")

  // createFlamingos2ImagingObservationAs uses filters J_LOW and J.
  private val flamingos2Imaging: (Program.Id, Target.Id) => IO[Observation.Id] =
    (pid, tid) => createFlamingos2ImagingObservationAs(pi, pid, tid)

  test("[Flamingos2Imaging] request should apply after dropping a filter"):
    assertCoverageAfter(flamingos2Imaging, s"flamingos2Imaging: { filters: ${filterList("J_LOW")} }", covered = true)

  test("[Flamingos2Imaging] request should not apply after adding a filter"):
    assertCoverageAfter(flamingos2Imaging, s"flamingos2Imaging: { filters: ${filterList("J_LOW", "J", "H")} }", covered = false)

  // createGnirsImagingObservationAs uses the SHORT_BLUE camera with filters J and ORDER4.
  private val gnirsImaging: (Program.Id, Target.Id) => IO[Observation.Id] =
    (pid, tid) => createGnirsImagingObservationAs(pi, pid, tid)

  test("[GnirsImaging] request should apply after dropping a filter"):
    assertCoverageAfter(gnirsImaging, s"gnirsImaging: { filters: ${filterList("J")} }", covered = true)

  test("[GnirsImaging] request should not apply after adding a filter"):
    assertCoverageAfter(gnirsImaging, s"gnirsImaging: { filters: ${filterList("J", "ORDER4", "K")} }", covered = false)

  test("[GnirsImaging] request should not apply after changing the camera"):
    assertCoverageAfter(gnirsImaging, "gnirsImaging: { camera: LONG_BLUE }", covered = false)

  // `Observation.configurationRequests` used to serve its requests from a `CirceCursor` built by
  // `Encoder[ConfigurationRequest]`, so anything the schema declares but the encoder omitted failed
  // only on this path: first `instrument` and `mode`, later `feedback`, `createdAt`, `updatedAt`,
  // `program` and `applicableObservations`. The handler now fetches the requests through SQL; these
  // tests keep it that way.
  test("every field of the observing mode is selectable through an observation's requests"):
    for
      oid <- setup(too = false, ObservingModeType.GmosNorthLongSlit)
      rid <- createConfigurationRequestAs(pi, oid)
      _   <- expect(
               user = pi,
               query = s"""
                 query {
                   observation(observationId: "$oid") {
                     configurationRequests {
                       id
                       configuration {
                         observingMode {
                           instrument
                           mode
                           gmosNorthLongSlit { grating }
                         }
                       }
                     }
                   }
                 }
               """,
               expected = Right(json"""
                 {
                   "observation" : {
                     "configurationRequests" : [
                       {
                         "id" : $rid,
                         "configuration" : {
                           "observingMode" : {
                             "instrument" : "GMOS_NORTH",
                             "mode" : "GMOS_NORTH_LONG_SLIT",
                             "gmosNorthLongSlit" : { "grating" : "R831_G5302" }
                           }
                         }
                       }
                     ]
                   }
                 }
               """)
             )
    yield ()


  private def setFeedbackAs(user: User, rid: ConfigurationRequest.Id, feedback: String): IO[Unit] =
    query(
      user  = user,
      query = s"""
        mutation {
          updateConfigurationRequests(input: {
            SET: { feedback: ${feedback.asJson} }
            WHERE: { id: { EQ: ${rid.asJson} } }
          }) {
            requests { id }
          }
        }
      """
    ).void

  test("fields outside the configuration are selectable through an observation's requests"):
    for
      oid  <- setup(too = false, ObservingModeType.GmosNorthLongSlit)
      pid  <- query(pi, s"""query { observation(observationId: "$oid") { program { id } } }""").map:
                _.hcursor.downFields("observation", "program", "id").require[Program.Id]
      rid  <- createConfigurationRequestAs(pi, oid, NonEmptyString.unsafeFrom("Please").some)
      _    <- setFeedbackAs(admin, rid, "Looks fine")
      json <- query(
                user  = pi,
                query = s"""
                  query {
                    observation(observationId: "$oid") {
                      configurationRequests {
                        id
                        status
                        justification
                        feedback
                        createdAt
                        updatedAt
                        program { id }
                        applicableObservations
                      }
                    }
                  }
                """
              )
    yield
      val req = json.hcursor.downFields("observation", "configurationRequests").downN(0)
      assertEquals(req.downField("id").as[ConfigurationRequest.Id], Right(rid))
      assertEquals(req.downField("status").as[String], Right("REQUESTED"))
      assertEquals(req.downField("justification").as[String], Right("Please"))
      assertEquals(req.downField("feedback").as[String], Right("Looks fine"))
      assert(req.downField("createdAt").as[String].isRight, "createdAt")
      assert(req.downField("updatedAt").as[String].isRight, "updatedAt")
      assertEquals(req.downFields("program", "id").as[Program.Id], Right(pid))
      assertEquals(req.downField("applicableObservations").as[List[Observation.Id]], Right(List(oid)))

  test("requests are split correctly across several observations and aliases"):
    for
      oid1 <- setup(too = false, ObservingModeType.GmosNorthLongSlit)
      oid2 <- cloneObservationAs(pi, oid1)
      _    <- Mutation.forGmosNorthLongSlit(pi, oid2, GmosNorthGrating.B1200_G5301)
      oid3 <- cloneObservationAs(pi, oid1)
      _    <- Mutation.forGmosNorthLongSlit(pi, oid3, GmosNorthGrating.B480_G5309)
      rid1 <- createConfigurationRequestAs(pi, oid1)
      rid2 <- createConfigurationRequestAs(pi, oid2)
      _    <- setFeedbackAs(admin, rid2, "Second")
      _    <- expect(
                user  = pi,
                query = s"""
                  query {
                    observations(WHERE: { id: { IN: ${List(oid1, oid2, oid3).asJson} } }) {
                      matches {
                        id
                        a: configurationRequests { id applicableObservations }
                        b: configurationRequests { feedback }
                        c: configurationRequests { id applicableObservations }
                      }
                    }
                  }
                """,
                expected = Right(json"""
                  {
                    "observations" : {
                      "matches" : [
                        {
                          "id" : $oid1,
                          "a"  : [ { "id" : $rid1, "applicableObservations" : [ $oid1 ] } ],
                          "b"  : [ { "feedback" : null } ],
                          "c"  : [ { "id" : $rid1, "applicableObservations" : [ $oid1 ] } ]
                        },
                        {
                          "id" : $oid2,
                          "a"  : [ { "id" : $rid2, "applicableObservations" : [ $oid2 ] } ],
                          "b"  : [ { "feedback" : "Second" } ],
                          "c"  : [ { "id" : $rid2, "applicableObservations" : [ $oid2 ] } ]
                        },
                        {
                          "id" : $oid3,
                          "a"  : [],
                          "b"  : [],
                          "c"  : []
                        }
                      ]
                    }
                  }
                """)
              )
    yield ()

}
