// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.effect.IO
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import io.circe.Json
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.enums.AttachmentType
import lucuma.core.enums.Flamingos2Filter
import lucuma.core.enums.GmosNorthFilter
import lucuma.core.enums.Instrument
import lucuma.core.enums.ObservingModeType
import lucuma.core.model.Attachment
import lucuma.core.model.ImageQuality
import lucuma.core.model.Observation
import lucuma.core.model.ObservationReference
import lucuma.core.model.Program
import lucuma.core.model.Target
import lucuma.core.syntax.string.*
import lucuma.core.util.Enumerated
import lucuma.core.util.Gid
import lucuma.odb.graphql.query.ObservingModeSetupOperations
import lucuma.odb.isImplemented
import lucuma.odb.util.Codecs.attachment_id
import lucuma.odb.util.Codecs.attachment_type
import lucuma.odb.util.Codecs.observation_id
import skunk.Query
import skunk.syntax.all.*

class cloneObservation extends OdbSuite with ObservingModeSetupOperations with MosMaskSupport {
  val pi, pi2 = TestUsers.Standard.pi(nextId, nextId)
  val staff   = TestUsers.Standard.staff(nextId, nextId)
  lazy val validUsers = List(pi, pi2, staff)

  val ObservationGraph = s"""
    {
      title
      subtitle
      program { id }
      observerNotes
      constraintSet {
        cloudExtinction
        imageQuality
        skyBackground
      }
      schedulingConstraints {
        tooActivation
        schedulingMode
        $TimingWindowsGraph
      }
      scienceRequirements {
        mode
        exposureTimeMode {
          signalToNoise {
            value
            at { nanometers }
          }
          timeAndCount {
            time { seconds }
            count
            at { nanometers }
          }
        }
        spectroscopy {
          wavelength { nanometers }
          resolution
          wavelengthCoverage { nanometers }
          focalPlane
          focalPlaneAngle { microarcseconds }
        }
        imaging {
          minimumFov { microarcseconds }
          narrowFilters
          broadFilters
          combinedFilters
        }
      }
      observingMode {
        gmosNorthLongSlit {
          grating
          filter
          fpu
          centralWavelength { nanometers }
          exposureTimeMode {
            signalToNoise {
              value
              at { nanometers }
            }
            timeAndCount {
              time { seconds }
              count
              at { nanometers }
            }
          }
          telescopeConfigs { offsetMode alongSlit { q { arcseconds } guiding } toSky { offset { p { arcseconds } q { arcseconds } } guiding } }
          explicitTelescopeConfigs { offsetMode alongSlit { q { arcseconds } guiding } toSky { offset { p { arcseconds } q { arcseconds } } guiding } }
          defaultTelescopeConfigs { offsetMode alongSlit { q { arcseconds } guiding } toSky { offset { p { arcseconds } q { arcseconds } } guiding } }
          acquisition {
            filter
            defaultFilter
            explicitFilter
            roi
            defaultRoi
            explicitRoi
            exposureTimeMode {
              signalToNoise {
                value
                at { nanometers }
              }
              timeAndCount {
                time { seconds }
                count
                at { nanometers }
              }
            }
          }
        }
        gmosNorthMos {
          grating
          filter
          customMask {
            slitWidth
            attachmentId
          }
          acquisitionType
          centralWavelength { nanometers }
          exposureTimeMode {
            signalToNoise {
              value
              at { nanometers }
            }
            timeAndCount {
              time { seconds }
              count
              at { nanometers }
            }
          }
          telescopeConfigs { offset { p { arcseconds } q { arcseconds } } guiding }
          explicitTelescopeConfigs { offset { p { arcseconds } q { arcseconds } } guiding }
          defaultTelescopeConfigs { offset { p { arcseconds } q { arcseconds } } guiding }
        }
        gmosSouthLongSlit {
          grating
          filter
          fpu
          centralWavelength { nanometers }
          exposureTimeMode {
            signalToNoise {
              value
              at { nanometers }
            }
            timeAndCount {
              time { seconds }
              count
              at { nanometers }
            }
          }
          telescopeConfigs { offsetMode alongSlit { q { arcseconds } guiding } toSky { offset { p { arcseconds } q { arcseconds } } guiding } }
          explicitTelescopeConfigs { offsetMode alongSlit { q { arcseconds } guiding } toSky { offset { p { arcseconds } q { arcseconds } } guiding } }
          defaultTelescopeConfigs { offsetMode alongSlit { q { arcseconds } guiding } toSky { offset { p { arcseconds } q { arcseconds } } guiding } }
          acquisition {
            filter
            defaultFilter
            explicitFilter
            roi
            defaultRoi
            explicitRoi
            exposureTimeMode {
              signalToNoise {
                value
                at { nanometers }
              }
              timeAndCount {
                time { seconds }
                count
                at { nanometers }
              }
            }
          }
        }
        gmosSouthMos {
          grating
          filter
          customMask {
            slitWidth
            attachmentId
          }
          acquisitionType
          centralWavelength { nanometers }
          exposureTimeMode {
            signalToNoise {
              value
              at { nanometers }
            }
            timeAndCount {
              time { seconds }
              count
              at { nanometers }
            }
          }
          telescopeConfigs { offset { p { arcseconds } q { arcseconds } } guiding }
          explicitTelescopeConfigs { offset { p { arcseconds } q { arcseconds } } guiding }
          defaultTelescopeConfigs { offset { p { arcseconds } q { arcseconds } } guiding }
        }
        gmosNorthImaging {
          filters { filter }
          variant {
            grouped {
              order
              skyCount
            }
            interleaved {
              skyCount
            }
            preImaging {
              offset1 {
                p { arcseconds }
                q { arcseconds }
              }
              offset2 {
                p { arcseconds }
                q { arcseconds }
              }
              offset3 {
                p { arcseconds }
                q { arcseconds }
              }
              offset4 {
                p { arcseconds }
                q { arcseconds }
              }
            }
          }
          initialFilters { filter }
          bin
          ampReadMode
          ampGain
          roi
        }
        gmosSouthImaging {
          filters { filter }
          variant {
            grouped {
              order
              skyCount
            }
            interleaved {
              skyCount
            }
            preImaging {
              offset1 {
                p { arcseconds }
                q { arcseconds }
              }
              offset2 {
                p { arcseconds }
                q { arcseconds }
              }
              offset3 {
                p { arcseconds }
                q { arcseconds }
              }
              offset4 {
                p { arcseconds }
                q { arcseconds }
              }
            }
          }
          initialFilters { filter }
          bin
          ampReadMode
          ampGain
          roi
        }
        flamingos2LongSlit {
          disperser
          filter
          fpu
          exposureTimeMode {
            signalToNoise {
              value
              at { nanometers }
            }
            timeAndCount {
              time { seconds }
              count
              at { nanometers }
            }
          }
          telluricType {
            tag
            starTypes
          }
          acquisition {
            exposureTimeMode {
              signalToNoise {
                value
                at { nanometers }
              }
              timeAndCount {
                time { seconds }
                count
                at { nanometers }
              }
            }
          }
        }
        flamingos2Mos {
          disperser
          filter
          customMask {
            slitWidth
            attachmentId
          }
          exposureTimeMode {
            signalToNoise {
              value
              at { nanometers }
            }
            timeAndCount {
              time { seconds }
              count
              at { nanometers }
            }
          }
          explicitReadMode
          explicitReads
          decker
          defaultDecker
          explicitDecker
          readoutMode
          defaultReadoutMode
          explicitReadoutMode
          telescopeConfigs {
            offsetMode
            alongSlit { q { arcseconds } guiding }
            toSky { offset { p { arcseconds } q { arcseconds } } guiding }
          }
          defaultTelescopeConfigs {
            offsetMode
            alongSlit { q { arcseconds } guiding }
            toSky { offset { p { arcseconds } q { arcseconds } } guiding }
          }
          explicitTelescopeConfigs {
            offsetMode
            alongSlit { q { arcseconds } guiding }
            toSky { offset { p { arcseconds } q { arcseconds } } guiding }
          }
          telluricType {
            tag
            starTypes
          }
          initialDisperser
          initialFilter
          initialSlitWidth
        }
        igrins2LongSlit {
          telescopeConfigs {
            offsetMode
            alongSlit { q { arcseconds } guiding }
            toSky { offset { p { arcseconds } q { arcseconds } } guiding }
          }
          svc {
            exposure { microseconds }
          }
          exposureTimeMode {
            signalToNoise {
              value
              at { nanometers }
            }
            timeAndCount {
              time { seconds }
              count
              at { nanometers }
            }
          }
        }
      }
      targetEnvironment {
        useBlindOffset
        asterism {
          id
        }
        blindOffsetTarget {
          id
        }
        blindOffsetType
      }
    }
    """

  def load(oid: Observation.Id, graph: String = ObservationGraph): IO[Json] =
    query(user = pi, query = s"""query{observation(observationId: "$oid")$graph}""")

  test("clones should have the same properties, for all observing modes") {
    ObservingModeType.values.toList.filter(_.isImplemented).traverse { obsMode =>
      createProgramAs(pi).flatMap { pid =>
        val t = createTargetAs(pi, pid)
        (t, t).flatMapN { (tid1, tid2) =>
          createObservationAs(pi, pid, Some(obsMode), tid1, tid2).flatMap { oid =>
            load(oid).flatMap { orig =>
              query(
                user = pi,
                query = s"""
                  mutation {
                    cloneObservation(input: {
                      observationId: "$oid"
                    }) {
                      newObservation $ObservationGraph
                    }
                  }
                """
              ).map { json =>
                val a = orig.hcursor.downFields("observation").require[Json]
                val b = json.hcursor.downFields("cloneObservation", "newObservation").require[Json]
                assertEquals(a, b)
              }
            }
          }
        }
      }
    }
  }

  // The scheduling constraints are plain columns on t_observation, copied by the
  // INSERT ... SELECT in Statements.cloneObservation.  The "same properties" test
  // above compares them too, but only at their defaults -- these set values that
  // differ from the defaults so a failure to copy would actually show up.
  private val SchedulingGraph = """
    {
      schedulingConstraints {
        tooActivation
        schedulingMode
      }
    }
  """

  private def setScheduling(oid: Observation.Id, set: String): IO[Unit] =
    query(
      user = pi,
      query = s"""
        mutation {
          updateObservations(input: {
            SET: { schedulingConstraints: { $set } }
            WHERE: { id: { EQ: "$oid" } }
          }) {
            observations { id }
          }
        }
      """
    ).void

  private def cloneWith(oid: Observation.Id, set: Option[String] = None): IO[Json] =
    query(
      user = pi,
      query = s"""
        mutation {
          cloneObservation(input: {
            observationId: "$oid"
            ${set.fold("")(s => s"SET: { schedulingConstraints: { $s } }")}
          }) {
            newObservation $SchedulingGraph
          }
        }
      """
    ).map(_.hcursor.downFields("cloneObservation", "newObservation", "schedulingConstraints").require[Json])

  test("clone copies the scheduling mode") {
    createProgramAs(pi).flatMap { pid =>
      createObservationAs(pi, pid).flatMap { oid =>
        for
          // The mode differs from its default, so a clone that recomputed it
          // rather than copying could not produce this result.
          _ <- setScheduling(oid, "schedulingMode: UNINTERRUPTIBLE")
          c <- cloneWith(oid)
        yield assertEquals(
          c,
          json"""
            {
              "tooActivation": "NONE",
              "schedulingMode": "UNINTERRUPTIBLE"
            }
          """
        )
      }
    }
  }

  test("clone copies a scheduling mode left at its default") {
    createProgramAs(pi).flatMap { pid =>
      createObservationAs(pi, pid).flatMap { oid =>
        for
          _ <- setScheduling(oid, "schedulingMode: UNCONSTRAINED")
          c <- cloneWith(oid)
        yield assertEquals(
          c,
          json"""
            {
              "tooActivation": "NONE",
              "schedulingMode": "UNCONSTRAINED"
            }
          """
        )
      }
    }
  }

  test("clone copies the ToO activation") {
    createProgramAs(pi).flatMap { pid =>
      createObservationAs(pi, pid).flatMap { oid =>
        for
          // Both differ from their defaults: a clone that fell back to the
          // column default would lose the activation and stop being a ToO.
          _ <- setScheduling(oid, "tooActivation: INTERRUPTING, schedulingMode: UNINTERRUPTIBLE")
          c <- cloneWith(oid)
        yield assertEquals(
          c,
          json"""
            {
              "tooActivation": "INTERRUPTING",
              "schedulingMode": "UNINTERRUPTIBLE"
            }
          """
        )
      }
    }
  }

  test("clone SET overrides the copied ToO activation") {
    createProgramAs(pi).flatMap { pid =>
      createObservationAs(pi, pid).flatMap { oid =>
        for
          _ <- setScheduling(oid, "tooActivation: INTERRUPTING, schedulingMode: UNINTERRUPTIBLE")
          c <- cloneWith(oid, "tooActivation: RAPID".some)
        yield assertEquals(
          c,
          json"""
            {
              "tooActivation": "RAPID",
              "schedulingMode": "UNINTERRUPTIBLE"
            }
          """
        )
      }
    }
  }

  test("clone SET overrides the copied scheduling constraints") {
    createProgramAs(pi).flatMap { pid =>
      createObservationAs(pi, pid).flatMap { oid =>
        for
          _ <- setScheduling(oid, "schedulingMode: UNINTERRUPTIBLE")
          c <- cloneWith(oid, "schedulingMode: NO_SPLITTING".some)
        yield assertEquals(
          c,
          json"""
            {
              "tooActivation": "NONE",
              "schedulingMode": "NO_SPLITTING"
            }
          """
        )
      }
    }
  }


  test("clones should have different ids") {
    createProgramAs(pi).flatMap { pid =>
      val t = createTargetAs(pi, pid)
      (t, t).flatMapN { (tid1, tid2) =>
        createObservationAs(pi, pid, tid1, tid2).flatMap { oid =>
          query(
            user = pi,
            query = s"""
              mutation {
                cloneObservation(input: {
                  observationId: "$oid"
                }) {
                  newObservation { id }
                }
              }
            """
          ).map { json =>
            assertNotEquals(
              oid,
              json.hcursor.downFields("cloneObservation", "newObservation", "id").require[Observation.Id]
            )
          }
        }
      }
    }
  }

  test("cloned observation should have the same asterism") {

    val setup =
      for
        pid  <- createProgramAs(pi)
        tid1 <- createTargetAs(pi, pid)
        tid2 <- createTargetAs(pi, pid)
        oid1 <- createObservationAs(pi, pid, tid1, tid2)
        oid2 <- cloneObservationAs(pi, oid1)
      yield (tid1, tid2, oid2)

    setup.flatMap { (tid1, tid2, oid) =>
      expect(
        user = pi,
        query =
          s"""
          query {
          observation(observationId: ${oid.asJson}) {
              id
              targetEnvironment {
                asterism {
                  id
                }
              }
            }
          }
        """,
        expected = Right(
          json"""
            {
              "observation" : {
                "id" : $oid,
                "targetEnvironment" : {
                  "asterism" : [
                    {
                      "id" : $tid1
                    },
                    {
                      "id" : $tid2
                    }
                  ]
                }
              }
            }
          """
        )
      )
    }

  }

  test("cloned asterism should not include deleted targets") {

    val setup =
      for
        pid  <- createProgramAs(pi)
        tid1 <- createTargetAs(pi, pid)
        tid2 <- createTargetAs(pi, pid)
        oid1 <- createObservationAs(pi, pid, tid1, tid2)
        _    <- deleteTargetAs(pi, tid1)
        oid2 <- cloneObservationAs(pi, oid1)
        _    <- undeleteTargetAs(pi, tid1)
      yield (tid2, oid2)

    setup.flatMap { (tid, oid) =>
      expect(
        user = pi,
        query =
          s"""
          query {
          observation(observationId: ${oid.asJson}) {
              id
              targetEnvironment {
                asterism {
                  id
                }
              }
            }
          }
        """,
        expected = Right(
          json"""
            {
              "observation" : {
                "id" : $oid,
                "targetEnvironment" : {
                  "asterism" : [
                    {
                      "id" : $tid
                    }
                  ]
                }
              }
            }
          """
        )
      )
    }

  }

  test("cloned observation should appear next to its source (top level)") {
    for
      pid  <- createProgramAs(pi)
      oids <- createObservationAs(pi, pid).replicateA(3)
      coid <- cloneObservationAs(pi, oids(1))
      es   <- groupElementsAs(pi, pid, None)
    yield assertEquals(es, List(oids(0), oids(1), coid, oids(2)).map(_.asRight))
  }

  test("cloned observation should appear next to its source (in a group)") {
    for
      pid  <- createProgramAs(pi)
      gid  <- createGroupAs(pi, pid, None, None)
      oids <- createObservationInGroupAs(pi, pid, Some(gid)).replicateA(3)
      coid <- cloneObservationAs(pi, oids(1))
      es   <- groupElementsAs(pi, pid, Some(gid))
    yield assertEquals(es, List(oids(0), oids(1), coid, oids(2)).map(_.asRight))
  }

  test("https://github.com/gemini-hlsw/lucuma-odb/issues/388") {
    createProgramAs(pi).flatMap { pid =>
      createObservationAs(pi, pid).flatMap { oid =>
        query(
          user = pi,
          query = s"""
            mutation {
              cloneObservation(input: {observationId: ${oid.asJson}}) {
                newObservation {
                  id
                  timingWindows {
                    startUtc
                  }
                }
              }
            }
          """
        )
      }
    }
  }

  private def referenceTest(f: (Observation.Id, ObservationReference) => String): IO[Unit] =
    for {
      pid <- createProgramAs(pi)
      ref <- setProgramReference(staff, pid, """calibration: { semester: "2025B", instrument: GMOS_SOUTH }""")
      oref = ObservationReference(ref.get, PosInt.unsafeFrom(1))
      oid <- createObservationAs(pi, pid)
      jsn <- query(
          user = staff,
          query = s"""
            mutation {
              cloneObservation(input: {
                ${f(oid, oref)}
              }) {
                newObservation { id }
              }
            }
          """
        )
    } yield {
      assertNotEquals(
        jsn.hcursor.downFields("cloneObservation", "newObservation", "id").require[Observation.Id],
        oid
      )
    }

  test("can specify the observation to clone using its reference") {
    referenceTest { (_, ref) =>
      s"""
         observationReference: ${ref.asJson}
      """
    }
  }

  test("can specify the observation to clone using both its id and reference") {
    referenceTest { (oid, ref) =>
      s"""
         observationId: ${oid.asJson},
         observationReference: ${ref.asJson}
      """
    }
  }

  test("fail if no ids are provided") {
    for {
      pid <- createProgramAs(pi)
      ref <- setProgramReference(staff, pid, """calibration: { semester: "2025B", instrument: GMOS_SOUTH }""")
      oref = ObservationReference(ref.get, PosInt.unsafeFrom(1))
      oid <- createObservationAs(pi, pid)
      _   <- expect(
          user = pi,
          query = s"""
            mutation {
              cloneObservation(input: {}) {
                newObservation { id }
              }
            }
          """,
          expected = List("One of observationId or observationReference must be provided.").asLeft
        )
    } yield ()
  }

  test("fail if the id and reference do not correspond") {
    for {
      pid <- createProgramAs(pi)
      ref <- setProgramReference(staff, pid, """calibration: { semester: "2025B", instrument: GMOS_SOUTH }""")
      oref = ObservationReference(ref.get, PosInt.unsafeFrom(1))
      oid <- createObservationAs(pi, pid)
      oidx = Observation.Id.fromLong(oid.value.value - 1).get
      _   <- expect(
          user = pi,
          query = s"""
            mutation {
              cloneObservation(input: {
                observationId: ${oidx.asJson},
                observationReference: ${oref.asJson}
              }) {
                newObservation { id }
              }
            }
          """,
          expected = List(s"Observation '${oref.label}' (id $oid) does not correspond to observation id $oidx.").asLeft
        )
    } yield ()
  }

  def filtersQuery(n: String): String =
    s"""$n {
      filter
      exposureTimeMode {
        signalToNoise {
          value
          at { nanometers }
        }
      }
    }
    """

  def filterJson[L: Enumerated](filter: L, value: Int, nm: Int): Json =
    json"""
      {
        "filter": ${Enumerated[L].tag(filter).toScreamingSnakeCase.asJson},
        "exposureTimeMode": {
          "signalToNoise": {
            "value": ${BigDecimal((value * 1000).toLong, 3).asJson},
            "at": { "nanometers": ${BigDecimal((nm * 1000).toLong, 3).asJson} }
          }
        }
      }
    """

  test("clone GMOS North imaging observation preserves filters and configuration"):
    createProgramAs(pi).flatMap: pid =>
      createTargetAs(pi, pid).flatMap: tid =>
        createGmosNorthImagingObservationAs(pi, pid, tid).flatMap: oid =>
          cloneObservationAs(pi, oid).flatMap: oid2 =>
            val graph =
              s"""
              {
                observingMode {
                  gmosNorthImaging {
                    ${filtersQuery("filters")}
                    variant {
                      interleaved {
                        skyCount
                      }
                    }
                    ${filtersQuery("initialFilters")}
                    bin
                    ampReadMode
                    ampGain
                    roi
                  }
                }
              }
              """
            expect(
              user = pi,
              query = s"""
                query {
                  originalObservation: observation(observationId: "$oid") $graph
                  newObservation: observation(observationId: "$oid2") $graph
                }
              """,
              expected = Right(
                json"""
                  {
                    "originalObservation": {
                      "observingMode": {
                        "gmosNorthImaging": {
                          "filters": [
                            ${filterJson(GmosNorthFilter.GPrime, 100, 1210)},
                            ${filterJson(GmosNorthFilter.RPrime, 100, 1210)}
                          ],
                          "variant": {
                            "interleaved": {
                              "skyCount": 1
                            }
                          },
                          "initialFilters": [
                            ${filterJson(GmosNorthFilter.GPrime, 100, 1210)},
                            ${filterJson(GmosNorthFilter.RPrime, 100, 1210)}
                          ],
                          "bin": "TWO",
                          "ampReadMode": "SLOW",
                          "ampGain": "LOW",
                          "roi": "FULL_FRAME"
                        }
                      }
                    },
                    "newObservation": {
                      "observingMode": {
                        "gmosNorthImaging": {
                          "filters": [
                            ${filterJson(GmosNorthFilter.GPrime, 100, 1210)},
                            ${filterJson(GmosNorthFilter.RPrime, 100, 1210)}
                          ],
                          "variant": {
                            "interleaved": {
                              "skyCount": 1
                            }
                          },
                          "initialFilters": [
                            ${filterJson(GmosNorthFilter.GPrime, 100, 1210)},
                            ${filterJson(GmosNorthFilter.RPrime, 100, 1210)}
                          ],
                          "bin": "TWO",
                          "ampReadMode": "SLOW",
                          "ampGain": "LOW",
                          "roi": "FULL_FRAME"
                        }
                      }
                    }
                  }
                """
              )
            )

  test("clone GMOS North imaging observation makes independent filters"):
    createProgramAs(pi).flatMap: pid =>
      createTargetAs(pi, pid).flatMap: tid =>
        createGmosNorthImagingObservationAs(pi, pid, tid).flatMap: oid =>
          expect( // provide filters with distinct ETMs
            user     = pi,
            query    = s"""
              mutation {
                updateObservations(input: {
                  SET: {
                    observingMode: {
                      gmosNorthImaging: {
                        filters: [
                          {
                            filter: G_PRIME,
                            exposureTimeMode: {
                              signalToNoise: {
                                value: 101.0
                                at: { nanometers: 501.0 }
                              }
                            }
                          },
                          {
                            filter: R_PRIME,
                            exposureTimeMode: {
                              signalToNoise: {
                                value: 102.0
                                at: { nanometers: 502.0 }
                              }
                            }
                          },
                          {
                            filter: I_PRIME,
                            exposureTimeMode: {
                              signalToNoise: {
                                value: 103.0
                                at: { nanometers: 503.0 }
                              }
                            }
                          },
                          {
                            filter: Z_PRIME,
                            exposureTimeMode: {
                              signalToNoise: {
                                value: 104.0
                                at: { nanometers: 504.0 }
                              }
                            }
                          }
                        ]
                      }
                    }
                  }
                  WHERE: {
                    id: { EQ: ${oid.asJson} }
                  }
                }) {
                  observations {
                    observingMode {
                      gmosNorthImaging {
                        ${filtersQuery("filters")}
                        ${filtersQuery("initialFilters")}
                      }
                    }
                  }
                }
              }
            """,
            expected = json"""
              {
                "updateObservations": {
                  "observations": [
                    {
                      "observingMode": {
                        "gmosNorthImaging": {
                          "filters": [
                            ${filterJson(GmosNorthFilter.GPrime, 101, 501)},
                            ${filterJson(GmosNorthFilter.RPrime, 102, 502)},
                            ${filterJson(GmosNorthFilter.IPrime, 103, 503)},
                            ${filterJson(GmosNorthFilter.ZPrime, 104, 504)}
                          ],
                          "initialFilters": [
                            ${filterJson(GmosNorthFilter.GPrime, 100, 1210)},
                            ${filterJson(GmosNorthFilter.RPrime, 100, 1210)}
                          ]
                        }
                      }
                    }
                  ]
                }
              }
            """.asRight
          ) *> expect(   // Clone
            user = pi,
            query = s"""
              mutation {
                cloneObservation(input: {
                  observationId: "$oid"
                }) {
                  newObservation {
                    observingMode {
                      gmosNorthImaging {
                        ${filtersQuery("filters")}
                        ${filtersQuery("initialFilters")}
                      }
                    }
                  }
                }
              }
            """,
            expected = json"""
              {
                "cloneObservation": {
                  "newObservation": {
                    "observingMode": {
                      "gmosNorthImaging": {
                        "filters": [
                          ${filterJson(GmosNorthFilter.GPrime, 101, 501)},
                          ${filterJson(GmosNorthFilter.RPrime, 102, 502)},
                          ${filterJson(GmosNorthFilter.IPrime, 103, 503)},
                          ${filterJson(GmosNorthFilter.ZPrime, 104, 504)}
                        ],
                        "initialFilters": [
                          ${filterJson(GmosNorthFilter.GPrime, 100, 1210)},
                          ${filterJson(GmosNorthFilter.RPrime, 100, 1210)}
                        ]
                      }
                    }
                  }
                }
              }
            """.asRight
          ) *> expect(  // mutate cloned observation
            user     = pi,
            query    = s"""
              mutation {
                updateObservations(input: {
                  SET: {
                    observingMode: {
                      gmosNorthImaging: {
                        filters: [
                          {
                            filter: G_PRIME,
                            exposureTimeMode: {
                              signalToNoise: {
                                value: 105.0
                                at: { nanometers: 505.0 }
                              }
                            }
                          },
                          {
                            filter: R_PRIME,
                            exposureTimeMode: {
                              signalToNoise: {
                                value: 106.0
                                at: { nanometers: 506.0 }
                              }
                            }
                          },
                          {
                            filter: I_PRIME,
                            exposureTimeMode: {
                              signalToNoise: {
                                value: 107.0
                                at: { nanometers: 507.0 }
                              }
                            }
                          },
                          {
                            filter: Z_PRIME,
                            exposureTimeMode: {
                              signalToNoise: {
                                value: 108.0
                                at: { nanometers: 508.0 }
                              }
                            }
                          }
                        ]
                      }
                    }
                  }
                  WHERE: {
                    id: { EQ: ${Gid[Observation.Id].partialNext(oid).get.asJson} }
                  }
                }) {
                  observations {
                    observingMode {
                      gmosNorthImaging {
                        ${filtersQuery("filters")}
                        ${filtersQuery("initialFilters")}
                      }
                    }
                  }
                }
              }
            """,
            expected = json"""
              {
                "updateObservations": {
                  "observations": [
                    {
                      "observingMode": {
                        "gmosNorthImaging": {
                          "filters": [
                            ${filterJson(GmosNorthFilter.GPrime, 105, 505)},
                            ${filterJson(GmosNorthFilter.RPrime, 106, 506)},
                            ${filterJson(GmosNorthFilter.IPrime, 107, 507)},
                            ${filterJson(GmosNorthFilter.ZPrime, 108, 508)}
                          ],
                          "initialFilters": [
                            ${filterJson(GmosNorthFilter.GPrime, 100, 1210)},
                            ${filterJson(GmosNorthFilter.RPrime, 100, 1210)}
                          ]
                        }
                      }
                    }
                  ]
                }
              }
            """.asRight
          ) *> expect(  // original observation unmodified
            user     = pi,
            query    = s"""
              query {
                observation(observationId: "$oid") {
                  observingMode {
                    gmosNorthImaging {
                      ${filtersQuery("filters")}
                      ${filtersQuery("initialFilters")}
                    }
                  }
                }
              }
            """,
            expected = json"""
              {
                "observation": {
                  "observingMode": {
                    "gmosNorthImaging": {
                      "filters": [
                        ${filterJson(GmosNorthFilter.GPrime, 101, 501)},
                        ${filterJson(GmosNorthFilter.RPrime, 102, 502)},
                        ${filterJson(GmosNorthFilter.IPrime, 103, 503)},
                        ${filterJson(GmosNorthFilter.ZPrime, 104, 504)}
                      ],
                      "initialFilters": [
                        ${filterJson(GmosNorthFilter.GPrime, 100, 1210)},
                        ${filterJson(GmosNorthFilter.RPrime, 100, 1210)}
                      ]
                    }
                  }
                }
              }
            """.asRight
          )

  test("clone GMOS South imaging observation preserves filters and configuration") {
    createProgramAs(pi).flatMap { pid =>
      createTargetAs(pi, pid).flatMap { tid =>
        createGmosSouthImagingObservationAs(pi, pid, tid).flatMap { oid =>
          cloneObservationAs(pi, oid).flatMap { oid2 =>
            val graph =
              """
              {
                observingMode {
                  gmosSouthImaging {
                    filters { filter }
                    bin
                    ampReadMode
                    ampGain
                    roi
                  }
                }
              }
              """
            expect(
              user = pi,
              query = s"""
                query {
                  originalObservation: observation(observationId: "$oid") $graph
                  newObservation: observation(observationId: "$oid2") $graph
                }
              """,
              expected = Right(
                json"""
                  {
                    "originalObservation": {
                      "observingMode": {
                        "gmosSouthImaging": {
                          "filters": [
                            { "filter": "G_PRIME" },
                            { "filter": "R_PRIME" }
                          ],
                          "bin": "TWO",
                          "ampReadMode": "SLOW",
                          "ampGain": "LOW",
                          "roi": "FULL_FRAME"
                        }
                      }
                    },
                    "newObservation": {
                      "observingMode": {
                        "gmosSouthImaging": {
                          "filters": [
                            { "filter": "G_PRIME" },
                            { "filter": "R_PRIME" }
                          ],
                          "bin": "TWO",
                          "ampReadMode": "SLOW",
                          "ampGain": "LOW",
                          "roi": "FULL_FRAME"
                        }
                      }
                    }
                  }
                """
              )
            )
          }
        }
      }
    }
  }

  test("clone GMOS imaging observation preserves offset generator"):
    val inputsAndResults = List(
      s"""
        {
          enumerated: {
            values: [
              {
                offset: {
                  p: { arcseconds: 10.0 }
                  q: { arcseconds: 11.0 }
                }
                guiding: ENABLED
              },
              {
                offset: {
                  p: { arcseconds: 12.0 }
                  q: { arcseconds: 13.0 }
                }
                guiding: ENABLED
              }
            ]
          }
        }
      """ -> json"""
        {
          "enumerated": {
            "values": [
              {
                "offset": {
                  "p": { "arcseconds": 10 },
                  "q": { "arcseconds": 11 }
                },
                "guiding": "ENABLED"
              },
              {
                "offset": {
                  "p": { "arcseconds": 12 },
                  "q": { "arcseconds": 13 }
                },
                "guiding": "ENABLED"
              }
            ]
          },
          "uniform": null,
          "random": null,
          "spiral": null,
          "fixedGrid": null
        }
      """,
      s"""
        {
          uniform: {
            cornerA: {
              p: { arcseconds: 14.0 }
              q: { arcseconds: 15.0 }
            }
            cornerB: {
              p: { arcseconds: 16.0 }
              q: { arcseconds: 17.0 }
            }
          }
        }
      """ -> json"""
        {
          "enumerated": null,
          "uniform": {
            "cornerA": {
              "p": { "arcseconds":  14 },
              "q": { "arcseconds":  15 }
            },
            "cornerB": {
              "p": { "arcseconds":  16 },
              "q": { "arcseconds":  17 }
            }
          },
          "random": null,
          "spiral": null,
          "fixedGrid": null
        }
      """,
      s"""
        {
          random: {
            size: { arcseconds: 18.0 }
            center: {
              p: { arcseconds: 19.0 }
              q: { arcseconds: 20.0 }
            }
          }
        }
      """ -> json"""
        {
          "enumerated": null,
          "uniform": null,
          "random": {
            "size": { "arcseconds": 18 },
            "center": {
              "p": { "arcseconds": 19 },
              "q": { "arcseconds": 20 }
            }
          },
          "spiral": null,
          "fixedGrid": null
        }
      """,
      s"""
        {
          fixedGrid: {
            shape: THREE_BY_THREE
            stepP: { arcseconds: 3.0 }
            stepQ: { arcseconds: 4.0 }
            center: {
              p: { arcseconds: 24.0 }
              q: { arcseconds: 25.0 }
            }
            includeCenter: true
          }
        }
      """ -> json"""
        {
          "enumerated": null,
          "uniform": null,
          "random": null,
          "spiral": null,
          "fixedGrid": {
            "shape": "THREE_BY_THREE",
            "stepP": { "arcseconds": 3 },
            "stepQ": { "arcseconds": 4 },
            "center": {
              "p": { "arcseconds": 24 },
              "q": { "arcseconds": 25 }
            },
            "includeCenter": true
          }
        }
      """,
      s"""
        {
          spiral: {
            size: { arcseconds: 21.0 }
            center: {
              p: { arcseconds: 22.0 }
              q: { arcseconds: 23.0 }
            }
          }
        }
      """ -> json"""
        {
          "enumerated": null,
          "uniform": null,
          "random": null,
          "spiral": {
            "size": { "arcseconds": 21 },
            "center": {
              "p": { "arcseconds": 22 },
              "q": { "arcseconds": 23 }
            }
          },
          "fixedGrid": null
        }
      """
    )

    def createObservation(
      pid: Program.Id,
      tid: Target.Id,
      obj: String,
      sky: String
    ): IO[Observation.Id] =
      query(
        user  = pi,
        query =
          s"""
            mutation {
              createObservation(input: {
              programId: "$pid",
                SET: {
                  targetEnvironment: {
                    asterism: ["$tid"]
                  }
                  scienceRequirements: ${scienceRequirementsObject(ObservingModeType.GmosNorthImaging)}
                  observingMode: {
                    gmosNorthImaging: {
                      filters: [
                        { filter: R_PRIME },
                        { filter: G_PRIME }
                      ]
                      variant: {
                        grouped: {
                          offsets: $obj
                          skyOffsets: $sky
                        }
                      }
                    }
                  }
                  constraintSet: {
                    imageQuality: ${ImageQuality.Preset.PointEight.tag.toScreamingSnakeCase}
                  }
                }
              }) {
                observation { id }
              }
            }
          """
        ).map: json =>
          json.hcursor.downFields("createObservation", "observation", "id").require[Observation.Id]

    inputsAndResults.zip(inputsAndResults.tail).traverse:
      case ((objIn, objRes), (skyIn, skyRes)) =>
        createProgramAs(pi).flatMap: pid =>
          createTargetAs(pi, pid).flatMap: tid =>
            createObservation(pid, tid, objIn, skyIn).flatMap: oid =>
              expect(
                user  = pi,
                query = s"""
                  mutation {
                    cloneObservation(input: {
                      observationId: "$oid"
                    }) {
                      newObservation {
                        observingMode {
                          gmosNorthImaging {
                            variant {
                              grouped {
                                offsets {
                                  enumerated {
                                    values {
                                      offset {
                                        p { arcseconds }
                                        q { arcseconds }
                                      }
                                      guiding
                                    }
                                  }
                                  uniform {
                                    cornerA {
                                      p { arcseconds }
                                      q { arcseconds }
                                    }
                                    cornerB {
                                      p { arcseconds }
                                      q { arcseconds }
                                    }
                                  }
                                  random {
                                    size { arcseconds }
                                    center {
                                      p { arcseconds }
                                      q { arcseconds }
                                    }
                                  }
                                  spiral {
                                    size { arcseconds }
                                    center {
                                      p { arcseconds }
                                      q { arcseconds }
                                    }
                                  }
                                  fixedGrid {
                                    shape
                                    stepP { arcseconds }
                                    stepQ { arcseconds }
                                    center {
                                      p { arcseconds }
                                      q { arcseconds }
                                    }
                                    includeCenter
                                  }
                                }
                                skyOffsets {
                                  enumerated {
                                    values {
                                      offset {
                                        p { arcseconds }
                                        q { arcseconds }
                                      }
                                      guiding
                                    }
                                  }
                                  uniform {
                                    cornerA {
                                      p { arcseconds }
                                      q { arcseconds }
                                    }
                                    cornerB {
                                      p { arcseconds }
                                      q { arcseconds }
                                    }
                                  }
                                  random {
                                    size { arcseconds }
                                    center {
                                      p { arcseconds }
                                      q { arcseconds }
                                    }
                                  }
                                  spiral {
                                    size { arcseconds }
                                    center {
                                      p { arcseconds }
                                      q { arcseconds }
                                    }
                                  }
                                  fixedGrid {
                                    shape
                                    stepP { arcseconds }
                                    stepQ { arcseconds }
                                    center {
                                      p { arcseconds }
                                      q { arcseconds }
                                    }
                                    includeCenter
                                  }
                                }
                              }
                            }
                          }
                        }
                      }
                    }
                  }
                """,
                expected = json"""
                  {
                    "cloneObservation": {
                      "newObservation": {
                        "observingMode": {
                          "gmosNorthImaging": {
                            "variant": {
                              "grouped": {
                                "offsets": $objRes,
                                "skyOffsets": $skyRes
                              }
                            }
                          }
                        }
                      }
                    }
                  }
                """.asRight
              )


  test("clone Flamingos2 long slit observation preserves spatial offsets"):
    for {
      pid <- createProgramAs(pi)
      tid <- createTargetAs(pi, pid)
      // Create a Flamingos2 long slit observation with spatial offsets
      oid <- createFlamingos2LongSlitObservationAs(pi, pid, ImageQuality.Preset.PointEight, Some("""[
                { offset: { p: { arcseconds: 0.0 }, q: { arcseconds: 1.5 } }, guiding: ENABLED },
                { offset: { p: { arcseconds: 0.0 }, q: { arcseconds: 0.5 } }, guiding: ENABLED },
                { offset: { p: { arcseconds: 0.0 }, q: { arcseconds: 2.25 } }, guiding: ENABLED },
                { offset: { p: { arcseconds: 0.0 }, q: { arcseconds: -1.0 } }, guiding: ENABLED }
              ]"""), tid)
      // Update observation to set telluric type with star types
      _   <- query(
                user = pi,
                query = s"""
                          mutation {
                            updateObservations(input: {
                              SET: {
                                observingMode: {
                                  flamingos2LongSlit: {
                                    telluricType: {
                                      tag: EXPLICIT_SPECTRAL_TYPES
                                      starTypes: ["A1", "A2"]
                                    }
                                  }
                                }
                              }
                              WHERE: {
                                id: { EQ: ${oid.asJson} }
                              }
                            }) {
                              observations {
                                id
                              }
                            }
                          }
                        """)
      oid2 <- cloneObservationAs(pi, oid)
      graph =
        """
        {
          observingMode {
            flamingos2LongSlit {
              telescopeConfigs {
                offsetMode
                alongSlit { q { arcseconds } guiding }
                toSky {
                  offset {
                    p {
                      arcseconds
                    }
                    q {
                      arcseconds
                    }
                  }
                  guiding
                }
              }
              telluricType {
                tag
                starTypes
              }
            }
          }
        }
        """
      _   <- expect(
              user = pi,
              query = s"""
                query {
                  originalObservation: observation(observationId: "$oid") $graph
                  newObservation: observation(observationId: "$oid2") $graph
                }
              """,
              expected = Right(
                json"""
                  {
                    "originalObservation": {
                      "observingMode": {
                        "flamingos2LongSlit": {
                          "telescopeConfigs": {
                            "offsetMode": "NOD_TO_SKY",
                            "alongSlit": null,
                            "toSky": [
                              { "offset": { "p": { "arcseconds": 0.000000 }, "q": { "arcseconds": 1.500000 } }, "guiding": "ENABLED" },
                              { "offset": { "p": { "arcseconds": 0.000000 }, "q": { "arcseconds": 0.500000 } }, "guiding": "ENABLED" },
                              { "offset": { "p": { "arcseconds": 0.000000 }, "q": { "arcseconds": 2.250000 } }, "guiding": "ENABLED" },
                              { "offset": { "p": { "arcseconds": 0.000000 }, "q": { "arcseconds": -1.000000 } }, "guiding": "ENABLED" }
                            ]
                          },
                          "telluricType": {
                            "tag": "EXPLICIT_SPECTRAL_TYPES",
                            "starTypes": ["A1", "A2"]
                          }
                        }
                      }
                    },
                    "newObservation": {
                      "observingMode": {
                        "flamingos2LongSlit": {
                          "telescopeConfigs": {
                            "offsetMode": "NOD_TO_SKY",
                            "alongSlit": null,
                            "toSky": [
                              { "offset": { "p": { "arcseconds": 0.000000 }, "q": { "arcseconds": 1.500000 } }, "guiding": "ENABLED" },
                              { "offset": { "p": { "arcseconds": 0.000000 }, "q": { "arcseconds": 0.500000 } }, "guiding": "ENABLED" },
                              { "offset": { "p": { "arcseconds": 0.000000 }, "q": { "arcseconds": 2.250000 } }, "guiding": "ENABLED" },
                              { "offset": { "p": { "arcseconds": 0.000000 }, "q": { "arcseconds": -1.000000 } }, "guiding": "ENABLED" }
                            ]
                          },
                          "telluricType": {
                            "tag": "EXPLICIT_SPECTRAL_TYPES",
                            "starTypes": ["A1", "A2"]
                          }
                        }
                      }
                    }
                  }
                """
              )
            )
      } yield ()

  test("clone Flamingos2 imaging observation preserves filters and configuration"):
    createProgramAs(pi).flatMap: pid =>
      createTargetAs(pi, pid).flatMap: tid =>
        createFlamingos2ImagingObservationAs(pi, pid, tid).flatMap: oid =>
          cloneObservationAs(pi, oid).flatMap: oid2 =>
            val graph =
              s"""
              {
                observingMode {
                  flamingos2Imaging {
                    ${filtersQuery("filters")}
                    ${filtersQuery("initialFilters")}
                    decker
                    defaultDecker
                    explicitDecker
                    readoutMode
                    defaultReadoutMode
                    explicitReadoutMode
                    variant {
                      variantType
                      grouped {
                        order
                        skyCount
                        offsets {
                          generatorType
                          enumerated {
                            values {
                              offset {
                                p { microarcseconds }
                                q { microarcseconds }
                              }
                            }
                          }
                        }
                        skyOffsets {
                          generatorType
                        }
                      }
                    }
                  }
                }
              }
              """
            val expectedMode =
              json"""
                {
                  "observingMode": {
                    "flamingos2Imaging": {
                      "filters": [
                        ${filterJson(Flamingos2Filter.J, 100, 1210)},
                        ${filterJson(Flamingos2Filter.JLow, 100, 1210)}
                      ],
                      "initialFilters": [
                        ${filterJson(Flamingos2Filter.J, 100, 1210)},
                        ${filterJson(Flamingos2Filter.JLow, 100, 1210)}
                      ],
                      "decker": "IMAGING",
                      "defaultDecker": "IMAGING",
                      "explicitDecker": "IMAGING",
                      "readoutMode": "SCIENCE",
                      "defaultReadoutMode": "SCIENCE",
                      "explicitReadoutMode": "SCIENCE",
                      "variant": {
                        "variantType": "GROUPED",
                        "grouped": {
                          "order": "INCREASING",
                          "skyCount": 0,
                          "offsets": {
                            "generatorType": "ENUMERATED",
                            "enumerated": {
                              "values": [
                                { "offset": { "p": { "microarcseconds": 10000000 }, "q": { "microarcseconds": 0 } } },
                                { "offset": { "p": { "microarcseconds": 0 }, "q": { "microarcseconds": -10000000 } } }
                              ]
                            }
                          },
                          "skyOffsets": {
                            "generatorType": "NONE"
                          }
                        }
                      }
                    }
                  }
                }
              """
            expect(
              user = pi,
              query = s"""
                query {
                  originalObservation: observation(observationId: "$oid") $graph
                  newObservation: observation(observationId: "$oid2") $graph
                }
              """,
              expected = Right(
                json"""
                  {
                    "originalObservation": $expectedMode,
                    "newObservation": $expectedMode
                  }
                """
              )
            )

  test("clone carries each configuration's read mode (sc-11587)"):
    val timeAndCount: String =
      "exposureTimeMode: { timeAndCount: { time: { seconds: 30.0 }, count: 2, at: { nanometers: 1250.0 } } }"

    val f2Imaging: String =
      s"""
        flamingos2Imaging: {
          filters: [ { filter: J, $timeAndCount, explicitReadMode: FAINT, explicitReads: READS_8 } ]
        }
      """

    val gnirsImaging: String =
      s"""
        gnirsImaging: {
          camera: SHORT_BLUE
          filters: [ { filter: J, $timeAndCount, explicitReadMode: FAINT } ]
        }
      """

    val gnirsWavelengths: String =
      """
        observingMode: {
          gnirsSpectroscopy: {
            centralWavelengths: [
              {
                centralWavelength: { nanometers: 2200 }
                exposureTimeMode: { timeAndCount: { time: { seconds: 30.0 }, count: 3, at: { nanometers: 2200 } } }
                explicitReadMode: VERY_FAINT
              }
            ]
          }
        }
      """

    def readModes(oid: Observation.Id): IO[Json] =
      query(
        pi,
        s"""
          query {
            observation(observationId: "$oid") {
              observingMode {
                flamingos2Imaging { filters { explicitReadMode explicitReads } initialFilters { explicitReadMode explicitReads } }
                gnirsImaging { filters { explicitReadMode } initialFilters { explicitReadMode } }
                gnirsSpectroscopy { centralWavelengths { explicitReadMode } initialCentralWavelengths { explicitReadMode } }
              }
            }
          }
        """
      ).map(_.hcursor.downFields("observation", "observingMode").focus.get)

    for
      pid  <- createProgramAs(pi)
      tid  <- createTargetAs(pi, pid)
      f2   <- createObservationWithModeAs(pi, pid, List(tid), f2Imaging)
      gi   <- createObservationWithModeAs(pi, pid, List(tid), gnirsImaging)
      gs   <- createGnirsLongSlitObservationAs(pi, pid, tid)
      _    <- query(pi, s"""mutation { updateObservations(input: { SET: { $gnirsWavelengths } WHERE: { id: { EQ: "$gs" } } }) { observations { id } } }""")
      obs   = List(f2, gi, gs)
      orig <- obs.traverse(readModes)
      cln  <- obs.traverse(cloneObservationAs(pi, _)).flatMap(_.traverse(readModes))
    yield
      assertEquals(cln, orig)
      assertEquals(
        orig.map(_.deepDropNullValues),
        List(
          json"""{ "flamingos2Imaging": { "filters": [ { "explicitReadMode": "FAINT", "explicitReads": "READS_8" } ], "initialFilters": [ { "explicitReadMode": "FAINT", "explicitReads": "READS_8" } ] } }""",
          json"""{ "gnirsImaging": { "filters": [ { "explicitReadMode": "FAINT" } ], "initialFilters": [ { "explicitReadMode": "FAINT" } ] } }""",
          json"""{ "gnirsSpectroscopy": { "centralWavelengths": [ { "explicitReadMode": "VERY_FAINT" } ], "initialCentralWavelengths": [ { } ] } }"""
        )
      )

  test("clone Flamingos2 imaging observation has independent filters and ETMs"):
    createProgramAs(pi).flatMap: pid =>
      createTargetAs(pi, pid).flatMap: tid =>
        createFlamingos2ImagingObservationAs(pi, pid, tid).flatMap: oid =>
          cloneObservationAs(pi, oid).flatMap: oid2 =>
            expect(  // mutate the clone's filters with distinct ETMs
              user  = pi,
              query = s"""
                mutation {
                  updateObservations(input: {
                    SET: {
                      observingMode: {
                        flamingos2Imaging: {
                          filters: [
                            {
                              filter: J_LOW,
                              exposureTimeMode: {
                                signalToNoise: {
                                  value: 101.0
                                  at: { nanometers: 501.0 }
                                }
                              }
                            },
                            {
                              filter: J,
                              exposureTimeMode: {
                                signalToNoise: {
                                  value: 102.0
                                  at: { nanometers: 502.0 }
                                }
                              }
                            }
                          ]
                        }
                      }
                    }
                    WHERE: { id: { EQ: ${oid2.asJson} } }
                  }) {
                    observations {
                      observingMode {
                        flamingos2Imaging {
                          ${filtersQuery("filters")}
                          ${filtersQuery("initialFilters")}
                        }
                      }
                    }
                  }
                }
              """,
              expected = json"""
                {
                  "updateObservations": {
                    "observations": [
                      {
                        "observingMode": {
                          "flamingos2Imaging": {
                            "filters": [
                              ${filterJson(Flamingos2Filter.J, 102, 502)},
                              ${filterJson(Flamingos2Filter.JLow, 101, 501)}
                            ],
                            "initialFilters": [
                              ${filterJson(Flamingos2Filter.J, 100, 1210)},
                              ${filterJson(Flamingos2Filter.JLow, 100, 1210)}
                            ]
                          }
                        }
                      }
                    ]
                  }
                }
              """.asRight
            ) *> expect(  // original observation unaffected
              user  = pi,
              query = s"""
                query {
                  observation(observationId: "$oid") {
                    observingMode {
                      flamingos2Imaging {
                        ${filtersQuery("filters")}
                        ${filtersQuery("initialFilters")}
                      }
                    }
                  }
                }
              """,
              expected = json"""
                {
                  "observation": {
                    "observingMode": {
                      "flamingos2Imaging": {
                        "filters": [
                          ${filterJson(Flamingos2Filter.J, 100, 1210)},
                          ${filterJson(Flamingos2Filter.JLow, 100, 1210)}
                        ],
                        "initialFilters": [
                          ${filterJson(Flamingos2Filter.J, 100, 1210)},
                          ${filterJson(Flamingos2Filter.JLow, 100, 1210)}
                        ]
                      }
                    }
                  }
                }
              """.asRight
            )

  test("clone Flamingos2 imaging observation preserves offset generator"):
    val inputsAndResults = List(
      s"""
        {
          enumerated: {
            values: [
              {
                offset: {
                  p: { arcseconds: 10.0 }
                  q: { arcseconds: 11.0 }
                }
                guiding: ENABLED
              },
              {
                offset: {
                  p: { arcseconds: 12.0 }
                  q: { arcseconds: 13.0 }
                }
                guiding: ENABLED
              }
            ]
          }
        }
      """ -> json"""
        {
          "enumerated": {
            "values": [
              {
                "offset": {
                  "p": { "arcseconds": 10 },
                  "q": { "arcseconds": 11 }
                },
                "guiding": "ENABLED"
              },
              {
                "offset": {
                  "p": { "arcseconds": 12 },
                  "q": { "arcseconds": 13 }
                },
                "guiding": "ENABLED"
              }
            ]
          },
          "uniform": null,
          "random": null,
          "spiral": null
        }
      """,
      s"""
        {
          uniform: {
            cornerA: {
              p: { arcseconds: 14.0 }
              q: { arcseconds: 15.0 }
            }
            cornerB: {
              p: { arcseconds: 16.0 }
              q: { arcseconds: 17.0 }
            }
          }
        }
      """ -> json"""
        {
          "enumerated": null,
          "uniform": {
            "cornerA": {
              "p": { "arcseconds":  14 },
              "q": { "arcseconds":  15 }
            },
            "cornerB": {
              "p": { "arcseconds":  16 },
              "q": { "arcseconds":  17 }
            }
          },
          "random": null,
          "spiral": null
        }
      """,
      s"""
        {
          random: {
            size: { arcseconds: 18.0 }
            center: {
              p: { arcseconds: 19.0 }
              q: { arcseconds: 20.0 }
            }
          }
        }
      """ -> json"""
        {
          "enumerated": null,
          "uniform": null,
          "random": {
            "size": { "arcseconds": 18 },
            "center": {
              "p": { "arcseconds": 19 },
              "q": { "arcseconds": 20 }
            }
          },
          "spiral": null
        }
      """,
      s"""
        {
          spiral: {
            size: { arcseconds: 21.0 }
            center: {
              p: { arcseconds: 22.0 }
              q: { arcseconds: 23.0 }
            }
          }
        }
      """ -> json"""
        {
          "enumerated": null,
          "uniform": null,
          "random": null,
          "spiral": {
            "size": { "arcseconds": 21 },
            "center": {
              "p": { "arcseconds": 22 },
              "q": { "arcseconds": 23 }
            }
          }
        }
      """
    )

    def createObservation(
      pid: Program.Id,
      tid: Target.Id,
      obj: String,
      sky: String
    ): IO[Observation.Id] =
      query(
        user  = pi,
        query =
          s"""
            mutation {
              createObservation(input: {
              programId: "$pid",
                SET: {
                  targetEnvironment: {
                    asterism: ["$tid"]
                  }
                  scienceRequirements: ${scienceRequirementsObject(ObservingModeType.Flamingos2Imaging)}
                  observingMode: {
                    flamingos2Imaging: {
                      filters: [
                        { filter: J_LOW },
                        { filter: J }
                      ]
                      variant: {
                        grouped: {
                          offsets: $obj
                          skyOffsets: $sky
                        }
                      }
                    }
                  }
                  constraintSet: {
                    imageQuality: ${ImageQuality.Preset.PointEight.tag.toScreamingSnakeCase}
                  }
                }
              }) {
                observation { id }
              }
            }
          """
        ).map: json =>
          json.hcursor.downFields("createObservation", "observation", "id").require[Observation.Id]

    inputsAndResults.zip(inputsAndResults.tail).traverse:
      case ((objIn, objRes), (skyIn, skyRes)) =>
        createProgramAs(pi).flatMap: pid =>
          createTargetAs(pi, pid).flatMap: tid =>
            createObservation(pid, tid, objIn, skyIn).flatMap: oid =>
              expect(
                user  = pi,
                query = s"""
                  mutation {
                    cloneObservation(input: {
                      observationId: "$oid"
                    }) {
                      newObservation {
                        observingMode {
                          flamingos2Imaging {
                            variant {
                              grouped {
                                offsets {
                                  enumerated {
                                    values {
                                      offset {
                                        p { arcseconds }
                                        q { arcseconds }
                                      }
                                      guiding
                                    }
                                  }
                                  uniform {
                                    cornerA {
                                      p { arcseconds }
                                      q { arcseconds }
                                    }
                                    cornerB {
                                      p { arcseconds }
                                      q { arcseconds }
                                    }
                                  }
                                  random {
                                    size { arcseconds }
                                    center {
                                      p { arcseconds }
                                      q { arcseconds }
                                    }
                                  }
                                  spiral {
                                    size { arcseconds }
                                    center {
                                      p { arcseconds }
                                      q { arcseconds }
                                    }
                                  }
                                }
                                skyOffsets {
                                  enumerated {
                                    values {
                                      offset {
                                        p { arcseconds }
                                        q { arcseconds }
                                      }
                                      guiding
                                    }
                                  }
                                  uniform {
                                    cornerA {
                                      p { arcseconds }
                                      q { arcseconds }
                                    }
                                    cornerB {
                                      p { arcseconds }
                                      q { arcseconds }
                                    }
                                  }
                                  random {
                                    size { arcseconds }
                                    center {
                                      p { arcseconds }
                                      q { arcseconds }
                                    }
                                  }
                                  spiral {
                                    size { arcseconds }
                                    center {
                                      p { arcseconds }
                                      q { arcseconds }
                                    }
                                  }
                                }
                              }
                            }
                          }
                        }
                      }
                    }
                  }
                """,
                expected = json"""
                  {
                    "cloneObservation": {
                      "newObservation": {
                        "observingMode": {
                          "flamingos2Imaging": {
                            "variant": {
                              "grouped": {
                                "offsets": $objRes,
                                "skyOffsets": $skyRes
                              }
                            }
                          }
                        }
                      }
                    }
                  }
                """.asRight
              )

  test("clone IGRINS-2 long slit observation preserves spatial offsets"):
    for {
      pid <- createProgramAs(pi)
      tid <- createTargetAs(pi, pid)
      oid <- createIgrins2LongSlitObservationAs(pi, pid, Some("""[
                { q: { arcseconds: -1.5 }, guiding: ENABLED },
                { q: { arcseconds:  1.5 }, guiding: ENABLED },
                { q: { arcseconds:  1.5 }, guiding: ENABLED },
                { q: { arcseconds: -1.5 }, guiding: ENABLED }
              ]"""), tid)
      oid2 <- cloneObservationAs(pi, oid)
      graph =
        """
        {
          observingMode {
            igrins2LongSlit {
              telescopeConfigs {
                offsetMode
                alongSlit { q { arcseconds } guiding }
              }
            }
          }
        }
        """
      _   <- expect(
              user = pi,
              query = s"""
                query {
                  originalObservation: observation(observationId: "$oid") $graph
                  newObservation: observation(observationId: "$oid2") $graph
                }
              """,
              expected = Right(
                json"""
                  {
                    "originalObservation": {
                      "observingMode": {
                        "igrins2LongSlit": {
                          "telescopeConfigs": {
                            "offsetMode": "NOD_ALONG_SLIT",
                            "alongSlit": [
                              { "q": { "arcseconds": -1.500000 }, "guiding": "ENABLED" },
                              { "q": { "arcseconds":  1.500000 }, "guiding": "ENABLED" },
                              { "q": { "arcseconds":  1.500000 }, "guiding": "ENABLED" },
                              { "q": { "arcseconds": -1.500000 }, "guiding": "ENABLED" }
                            ]
                          }
                        }
                      }
                    },
                    "newObservation": {
                      "observingMode": {
                        "igrins2LongSlit": {
                          "telescopeConfigs": {
                            "offsetMode": "NOD_ALONG_SLIT",
                            "alongSlit": [
                              { "q": { "arcseconds": -1.500000 }, "guiding": "ENABLED" },
                              { "q": { "arcseconds":  1.500000 }, "guiding": "ENABLED" },
                              { "q": { "arcseconds":  1.500000 }, "guiding": "ENABLED" },
                              { "q": { "arcseconds": -1.500000 }, "guiding": "ENABLED" }
                            ]
                          }
                        }
                      }
                    }
                  }
                """
              )
            )
    } yield ()

  test("clone IGRINS-2 long slit observation preserves telluricType"):
    for {
      pid <- createProgramAs(pi)
      tid <- createTargetAs(pi, pid)
      oid <- createIgrins2LongSlitObservationAs(pi, pid, tid)
      _   <- query(
                user = pi,
                query = s"""
                          mutation {
                            updateObservations(input: {
                              SET: {
                                observingMode: {
                                  igrins2LongSlit: {
                                    telluricType: {
                                      tag: EXPLICIT_SPECTRAL_TYPES
                                      starTypes: ["A1", "A2"]
                                    }
                                  }
                                }
                              }
                              WHERE: {
                                id: { EQ: ${oid.asJson} }
                              }
                            }) {
                              observations {
                                id
                              }
                            }
                          }
                        """)
      oid2 <- cloneObservationAs(pi, oid)
      graph =
        """
        {
          observingMode {
            igrins2LongSlit {
              telluricType {
                tag
                starTypes
              }
            }
          }
        }
        """
      _   <- expect(
              user = pi,
              query = s"""
                query {
                  originalObservation: observation(observationId: "$oid") $graph
                  newObservation: observation(observationId: "$oid2") $graph
                }
              """,
              expected = Right(
                json"""
                  {
                    "originalObservation": {
                      "observingMode": {
                        "igrins2LongSlit": {
                          "telluricType": {
                            "tag": "EXPLICIT_SPECTRAL_TYPES",
                            "starTypes": ["A1", "A2"]
                          }
                        }
                      }
                    },
                    "newObservation": {
                      "observingMode": {
                        "igrins2LongSlit": {
                          "telluricType": {
                            "tag": "EXPLICIT_SPECTRAL_TYPES",
                            "starTypes": ["A1", "A2"]
                          }
                        }
                      }
                    }
                  }
                """
              )
            )
    } yield ()

  test("clone observation should preserve observer notes"):
    for {
      pid    <- createProgramAs(pi)
      idjson <- query(
                  user = pi,
                  query = s"""
                    mutation {
                      createObservation(input: {
                        programId: "$pid"
                        SET: {
                          observerNotes: "Observation notes"
                          targetEnvironment: {
                            useBlindOffset: true
                          }
                        }
                      }) {
                        observation {
                          id
                        }
                      }
                    }
                  """
                )
      oid   = idjson.hcursor.downFields("createObservation", "observation", "id").require[Observation.Id]
      oid2  <- cloneObservationAs(pi, oid)
      graph  =
        """
        {
          observerNotes
          targetEnvironment {
            useBlindOffset
          }
        }
        """
      _     <- expect(
                user = pi,
                query = s"""
                  query {
                    originalObservation: observation(observationId: ${oid.asJson}) $graph
                    newObservation: observation(observationId: ${oid2.asJson}) $graph
                  }
                """,
                expected = Right(
                  json"""
                    {
                      "originalObservation": {
                        "observerNotes": "Observation notes",
                        "targetEnvironment": {
                          "useBlindOffset": true
                        }
                      },
                      "newObservation": {
                        "observerNotes": "Observation notes",
                        "targetEnvironment": {
                          "useBlindOffset": true
                        }
                      }
                    }
                  """
                )
              )
    } yield ()

  test("clone preserves exposure time modes"):
    createProgramAs(pi).flatMap: pid =>
      val t = createTargetAs(pi, pid)
      (t, t).flatMapN: (tid1, tid2) =>
        createObservationWithModeAs(
          pi,
          pid,
          List(tid1, tid2),
          s"""
            gmosNorthLongSlit: {
              grating: R831_G5302
              filter: R_PRIME
              fpu: LONG_SLIT_0_50
              centralWavelength: {
                nanometers: 500
              }
              exposureTimeMode: {
                signalToNoise: {
                  value: 100.0
                  at: { nanometers: 543.21 }
                }
              }
              explicitYBin: TWO
              acquisition: {
                exposureTimeMode: {
                  signalToNoise: {
                    value: 99.9
                    at: { nanometers: 123.45 }
                  }
                }
              }
            }
          """
        ).flatMap: oid =>
          load(oid).flatMap: orig =>
            query(
              user = pi,
              query = s"""
                mutation {
                  cloneObservation(input: {
                    observationId: "$oid"
                  }) {
                    newObservation $ObservationGraph
                  }
                }
              """
            ).map: json =>
              val a = orig.hcursor.downFields("observation").require[Json]
              val b = json.hcursor.downFields("cloneObservation", "newObservation").require[Json]
              assertEquals(a, b)


  val GhostIfuInput: String = s"""
    ghostIfu: {
      stepCount: 57
      resolutionMode: STANDARD
      red: {
        exposureTimeMode: {
          timeAndCount: {
            time: { seconds: 10.0 }
            count: 10
            at: { nanometers: 500 }
          }
        }
        explicitBinning: ONE_BY_TWO
      }
      blue: {
        exposureTimeMode: {
          timeAndCount: {
            time: { seconds: 20.0 }
            count: 20
            at: { nanometers: 500 }
          }
        }
        explicitReadMode: FAST
      }
      slitViewingCameraExposureTime: { seconds: 43.0 }
      explicitIfu1Agitator: ENABLED
    }
  """

  test("clone GHOST preserves ETMs"):
    val setup = for
      p  <- createProgramAs(pi)
      t  <- createTargetWithProfileAs(pi, p)
      o0 <- createObservationWithModeAs(pi, p, List(t), GhostIfuInput)
      o1 <- cloneObservationAs(pi, o0)
    yield o1

    setup.flatMap: o =>
      expect(
        user  = pi,
        query = s"""
          query {
            observation(observationId: "$o") {
              observingMode {
                ghostIfu {
                  stepCount
                  resolutionMode
                  red {
                    exposureTimeMode {
                      timeAndCount {
                        time { seconds }
                        count
                        at { nanometers }
                      }
                    }
                    binning
                    defaultBinning
                    explicitBinning
                    readMode
                    defaultReadMode
                    explicitReadMode
                  }
                  blue {
                    exposureTimeMode {
                      timeAndCount {
                        time { seconds }
                        count
                        at { nanometers }
                      }
                    }
                    binning
                    defaultBinning
                    explicitBinning
                    readMode
                    defaultReadMode
                    explicitReadMode
                  }
                  slitViewingCameraExposureTime { seconds }
                  ifu1Agitator
                  defaultIfu1Agitator
                  explicitIfu1Agitator
                  ifu2Agitator
                  defaultIfu2Agitator
                  explicitIfu2Agitator
                }
              }
            }
          }
        """,
        expected = json"""
          {
            "observation": {
              "observingMode": {
                "ghostIfu": {
                  "stepCount": 57,
                  "resolutionMode": "STANDARD",
                  "red": {
                    "exposureTimeMode": {
                      "timeAndCount": {
                        "time": { "seconds":  10.000000 },
                        "count": 10,
                        "at": { "nanometers": 500.000 }
                      }
                    },
                    "binning": "ONE_BY_TWO",
                    "defaultBinning": "ONE_BY_ONE",
                    "explicitBinning" : "ONE_BY_TWO",
                    "readMode": "MEDIUM",
                    "defaultReadMode": "MEDIUM",
                    "explicitReadMode": null
                  },
                  "blue": {
                    "exposureTimeMode": {
                      "timeAndCount": {
                        "time": { "seconds":  20.000000 },
                        "count": 20,
                        "at": { "nanometers": 500.000 }
                      }
                    },
                    "binning": "ONE_BY_ONE",
                    "defaultBinning": "ONE_BY_ONE",
                    "explicitBinning": null,
                    "readMode": "FAST",
                    "defaultReadMode": "SLOW",
                    "explicitReadMode": "FAST"
                  },
                  "slitViewingCameraExposureTime": { "seconds": 43.000000 },
                  "ifu1Agitator": "ENABLED",
                  "defaultIfu1Agitator": "DISABLED",
                  "explicitIfu1Agitator": "ENABLED",
                  "ifu2Agitator": "DISABLED",
                  "defaultIfu2Agitator": "DISABLED",
                  "explicitIfu2Agitator": null
                }
              }
            }
          }
        """.asRight
      )

  private def createIgrins2Observation(pid: Program.Id, tid: Target.Id): IO[Observation.Id] =
    query(
      user = pi,
      query = s"""
        mutation {
          createObservation(input: {
            programId: ${pid.asJson}
            SET: {
              targetEnvironment: {
                asterism: [${tid.asJson}]
              }
              scienceRequirements: {
                spectroscopy: {
                  wavelength: { nanometers: 1700 }
                  resolution: 45000
                  wavelengthCoverage: { nanometers: 900 }
                  focalPlane: SINGLE_SLIT
                  focalPlaneAngle: { microarcseconds: 0 }
                }
                exposureTimeMode: {
                  signalToNoise: {
                    value: 100.0
                    at: { nanometers: 2200 }
                  }
                }
              }
              observingMode: {
                igrins2LongSlit: {
                  exposureTimeMode: {
                    signalToNoise: {
                      value: 50.0
                      at: { nanometers: 2200 }
                    }
                  }
                }
              }
            }
          }) {
            observation { id }
          }
        }
      """
    ).map(_.hcursor.downFields("createObservation", "observation", "id").require[Observation.Id])

  test("clone IGRINS2 long slit observation preserves defaults"):
    for {
      pid <- createProgramAs(pi)
      tid <- createTargetAs(pi, pid)
      oid <- createIgrins2Observation(pid, tid)
      oid2 <- cloneObservationAs(pi, oid)
      graph =
        """
        {
          observingMode {
            igrins2LongSlit {
              svc {
                exposure { microseconds }
              }
            }
          }
        }
        """
      _   <- expect(
              user = pi,
              query = s"""
                query {
                  originalObservation: observation(observationId: "$oid") $graph
                  newObservation: observation(observationId: "$oid2") $graph
                }
              """,
              expected = Right(
                json"""
                  {
                    "originalObservation": {
                      "observingMode": {
                        "igrins2LongSlit": {
                          "svc": null
                        }
                      }
                    },
                    "newObservation": {
                      "observingMode": {
                        "igrins2LongSlit": {
                          "svc": null
                        }
                      }
                    }
                  }
                """
              )
            )
    } yield ()

  test("clone IGRINS2 long slit observation preserves explicit overrides"):
    for {
      pid <- createProgramAs(pi)
      tid <- createTargetAs(pi, pid)
      oid <- createIgrins2Observation(pid, tid)
      _   <- query(
                user = pi,
                query = s"""
                  mutation {
                    updateObservations(input: {
                      SET: {
                        observingMode: {
                          igrins2LongSlit: {
                            svc: {}
                          }
                        }
                      }
                      WHERE: {
                        id: { EQ: ${oid.asJson} }
                      }
                    }) {
                      observations { id }
                    }
                  }
                """)
      oid2 <- cloneObservationAs(pi, oid)
      graph =
        """
        {
          observingMode {
            igrins2LongSlit {
              svc {
                exposure { microseconds }
              }
            }
          }
        }
        """
      _   <- expect(
              user = pi,
              query = s"""
                query {
                  originalObservation: observation(observationId: "$oid") $graph
                  newObservation: observation(observationId: "$oid2") $graph
                }
              """,
              expected = Right(
                json"""
                  {
                    "originalObservation": {
                      "observingMode": {
                        "igrins2LongSlit": {
                          "svc": {
                            "exposure": { "microseconds": 1630000 }
                          }
                        }
                      }
                    },
                    "newObservation": {
                      "observingMode": {
                        "igrins2LongSlit": {
                          "svc": {
                            "exposure": { "microseconds": 1630000 }
                          }
                        }
                      }
                    }
                  }
                """
              )
            )
    } yield ()

  private def readMaskColumns(
    table: String,
    oid:   Observation.Id
  ): IO[(Option[Attachment.Id], Option[AttachmentType])] =
    val q: Query[Observation.Id, (Option[Attachment.Id], Option[AttachmentType])] =
      sql"""
        SELECT c_mask_attachment_id, c_mask_attachment_type
        FROM #$table
        WHERE c_observation_id = $observation_id
      """.query((attachment_id.opt *: attachment_type.opt).map((aid, tpe) => (aid, tpe)))
    withSession(_.unique(q)(oid))

  test("clone GN MOS observation preserves the custom mask and acquisition type"):
    for
      pid  <- createProgramAs(pi)
      tid  <- createTargetAs(pi, pid)
      aid  <- insertMosMaskAttachment(pid, "GN2025AQ001-01_ODF.fits", Instrument.GmosNorth)
      mode  = s"""
        gmosNorthMos: {
          grating: R831_G5302
          filter: R_PRIME
          customMask: { slitWidth: CUSTOM_WIDTH_1_00, attachmentId: "$aid" }
          centralWavelength: { nanometers: 500 }
          acquisitionType: MASK_OUT
        }
      """
      oid  <- createObservationWithModeAs(pi, pid, List(tid), mode)
      coid <- cloneObservationAs(pi, oid)
      _    <- expect(
               user  = pi,
               query = s"""
                 query {
                   clone: observation(observationId: "$coid") {
                     observingMode {
                       gmosNorthMos {
                         customMask { slitWidth attachmentId }
                         acquisitionType
                       }
                     }
                   }
                 }
               """,
               expected = json"""
                 {
                   "clone": {
                     "observingMode": {
                       "gmosNorthMos": {
                         "customMask": {
                           "slitWidth": "CUSTOM_WIDTH_1_00",
                           "attachmentId": ${aid.asJson}
                         },
                         "acquisitionType": "MASK_OUT"
                       }
                     }
                   }
                 }
               """.asRight
             )
      _    <- readMaskColumns("t_gmos_north_mos", coid).assertEquals((aid.some, AttachmentType.MosMask.some))
    yield ()

  test("clone GMOS South MOS observation with no mask defined keeps the empty mask"):
    for
      pid  <- createProgramAs(pi)
      tid  <- createTargetAs(pi, pid)
      mode  = s"""
        gmosSouthMos: {
          grating: B1200_G5321
          filter: R_PRIME
          customMask: { slitWidth: CUSTOM_WIDTH_1_00 }
          centralWavelength: { nanometers: 500 }
        }
      """
      oid  <- createObservationWithModeAs(pi, pid, List(tid), mode)
      coid <- cloneObservationAs(pi, oid)
      _    <- expect(
               user  = pi,
               query = s"""
                 query {
                   clone: observation(observationId: "$coid") {
                     observingMode {
                       gmosSouthMos {
                         customMask { slitWidth attachmentId }
                         acquisitionType
                       }
                     }
                   }
                 }
               """,
               expected = json"""
                 {
                   "clone": {
                     "observingMode": {
                       "gmosSouthMos": {
                         "customMask": {
                           "slitWidth": "CUSTOM_WIDTH_1_00",
                           "attachmentId": null
                         },
                         "acquisitionType": "MASK_IN"
                       }
                     }
                   }
                 }
               """.asRight
             )
      _    <- readMaskColumns("t_gmos_south_mos", coid).assertEquals((Option.empty[Attachment.Id], Option.empty[AttachmentType]))
    yield ()

  test("clone F2 MOS observation preserves the mask and overrides"):
    for
      pid  <- createProgramAs(pi)
      tid  <- createTargetAs(pi, pid)
      aid  <- insertMosMaskAttachment(pid, "GS2025AQ001-01_ODF.fits", Instrument.Flamingos2)
      mode  = s"""
        flamingos2Mos: {
          disperser: R1200_HK
          filter: J_LOW
          customMask: { slitWidth: CUSTOM_WIDTH_2_PIX, attachmentId: "$aid" }
          explicitReadMode: MEDIUM
          explicitReads: READS_4
          explicitDecker: LONG_SLIT
          explicitReadoutMode: ENGINEERING
          explicitTelescopeConfigs: {
            toSky: [
              { offset: { p: { arcseconds: 0.0 }, q: { arcseconds:  0.0 } }, guiding: ENABLED },
              { offset: { p: { arcseconds: 0.0 }, q: { arcseconds: 60.0 } }, guiding: DISABLED },
              { offset: { p: { arcseconds: 0.0 }, q: { arcseconds: 70.0 } }, guiding: DISABLED },
              { offset: { p: { arcseconds: 0.0 }, q: { arcseconds:  0.0 } }, guiding: ENABLED }
            ]
          }
        }
      """
      oid  <- createObservationWithModeAs(pi, pid, List(tid), mode)
      coid <- cloneObservationAs(pi, oid)
      _    <- expect(
               user  = pi,
               query = s"""
                 query {
                   clone: observation(observationId: "$coid") {
                     observingMode {
                       flamingos2Mos {
                         disperser
                         filter
                         customMask { slitWidth attachmentId }
                         explicitReadMode
                         explicitReads
                         decker
                         readoutMode
                         explicitTelescopeConfigs {
                           offsetMode
                           toSky { offset { q { arcseconds } } guiding }
                         }
                       }
                     }
                   }
                 }
               """,
               expected = json"""
                 {
                   "clone": {
                     "observingMode": {
                       "flamingos2Mos": {
                         "disperser": "R1200_HK",
                         "filter": "J_LOW",
                         "customMask": {
                           "slitWidth": "CUSTOM_WIDTH_2_PIX",
                           "attachmentId": ${aid.asJson}
                         },
                         "explicitReadMode": "MEDIUM",
                         "explicitReads": "READS_4",
                         "decker": "LONG_SLIT",
                         "readoutMode": "ENGINEERING",
                         "explicitTelescopeConfigs": {
                           "offsetMode": "NOD_TO_SKY",
                           "toSky": [
                             { "offset": { "q": { "arcseconds": 0.000000 } }, "guiding": "ENABLED" },
                             { "offset": { "q": { "arcseconds": 60.000000 } }, "guiding": "DISABLED" },
                             { "offset": { "q": { "arcseconds": 70.000000 } }, "guiding": "DISABLED" },
                             { "offset": { "q": { "arcseconds": 0.000000 } }, "guiding": "ENABLED" }
                           ]
                         }
                       }
                     }
                   }
                 }
               """.asRight
             )
      _    <- readMaskColumns("t_flamingos_2_mos", coid).assertEquals((aid.some, AttachmentType.MosMask.some))
    yield ()

  test("clone F2 MOS observation with no mask defined keeps the empty mask"):
    for
      pid  <- createProgramAs(pi)
      tid  <- createTargetAs(pi, pid)
      mode  = s"""
        flamingos2Mos: {
          disperser: R1200_HK
          filter: J_LOW
          customMask: { slitWidth: CUSTOM_WIDTH_2_PIX }
        }
      """
      oid  <- createObservationWithModeAs(pi, pid, List(tid), mode)
      coid <- cloneObservationAs(pi, oid)
      _    <- expect(
               user  = pi,
               query = s"""
                 query {
                   clone: observation(observationId: "$coid") {
                     observingMode {
                       flamingos2Mos {
                         customMask { slitWidth attachmentId }
                         defaultDecker
                       }
                     }
                   }
                 }
               """,
               expected = json"""
                 {
                   "clone": {
                     "observingMode": {
                       "flamingos2Mos": {
                         "customMask": {
                           "slitWidth": "CUSTOM_WIDTH_2_PIX",
                           "attachmentId": null
                         },
                         "defaultDecker": "MOS"
                       }
                     }
                   }
                 }
               """.asRight
             )
      _    <- readMaskColumns("t_flamingos_2_mos", coid).assertEquals((Option.empty[Attachment.Id], Option.empty[AttachmentType]))
    yield ()

  test("clone copies the priority") {
    createProgramAs(pi).flatMap { pid =>
      createObservationAs(pi, pid).flatMap { oid =>
        for
          _ <- query(
                 user  = pi,
                 query = s"""
                   mutation {
                     updateObservations(input: {
                       SET: { priority: HIGH }
                       WHERE: { id: { EQ: "$oid" } }
                     }) {
                       observations { id }
                     }
                   }
                 """
               )
          c <- query(
                 user  = pi,
                 query = s"""
                   mutation {
                     cloneObservation(input: { observationId: "$oid" }) {
                       newObservation { priority }
                     }
                   }
                 """
               ).map(_.hcursor.downFields("cloneObservation", "newObservation", "priority").require[Json])
        yield assertEquals(c, json""" "HIGH" """)
      }
    }
  }

}
