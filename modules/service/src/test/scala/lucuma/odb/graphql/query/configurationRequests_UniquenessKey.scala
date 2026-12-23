// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package query

import cats.effect.IO
import cats.syntax.all.*
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.model.ConfigurationRequest
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.Target
import lucuma.core.model.User
import lucuma.odb.graphql.mutation.UpdateObservationsOps
import lucuma.odb.graphql.query.ObservingModeSetupOperations.ConstraintSet

/**
 * The configuration request uniqueness key must carry exactly the columns that `SelectRequest`
 * matches exactly.  Where it does not, two genuinely distinct requests collide, the insert's
 * `ON CONFLICT DO NOTHING` yields no row, and the fallback lookup cannot find the colliding row
 * either -- so the caller gets "likely due to an incorrect unique index" rather than a request.
 *
 * Since sc-9766 the imaging filters are in the key as well: they constrain approval again.
 */
class configurationRequests_UniquenessKey
  extends OdbSuite
     with ObservingModeSetupOperations
     with UpdateObservationsOps:

  val admin: User = TestUsers.Standard.admin(3, 32)
  val pi: User    = TestUsers.Standard.pi(1, 30)

  val validUsers: List[User] = List(pi, admin)

  private def gnirsLongSlit(grating: String, camera: String): String =
    s"""
      gnirsSpectroscopy: {
        grating: $grating
        prism: MIRROR
        camera: $camera
        slit: { fpu: LONG_SLIT_0_30 }
        filter: ORDER3
        centralWavelengths: [
          {
            centralWavelength: { nanometers: 2200 }
            exposureTimeMode: {
              timeAndCount: { time: { seconds: 30.0 } count: 3 at: { nanometers: 2200 } }
            }
          }
        ]
      }
    """

  private def gnirsIfu(grating: String): String =
    s"""
      gnirsSpectroscopy: {
        grating: $grating
        prism: MIRROR
        camera: SHORT_BLUE
        ifu: { fpu: LOW_RESOLUTION }
        filter: ORDER3
        centralWavelengths: [
          {
            centralWavelength: { nanometers: 2200 }
            exposureTimeMode: {
              timeAndCount: { time: { seconds: 30.0 } count: 3 at: { nanometers: 2200 } }
            }
          }
        ]
      }
    """

  // The configuration's visitor radius is the AGS diameter (AngleMapping), not the science FoV.
  private def visitor(agsArcsec: Int): String =
    s"""
      visitor: {
        mode: ALOPEKE_SPECKLE
        centralWavelength: { nanometers: 700 }
        agsDiameter: { arcseconds: $agsArcsec }
        scienceFovDiameter: { arcseconds: 1 }
      }
    """

  private val visitorRequirements: String =
    """
      exposureTimeMode: {
        timeAndCount: { time: { seconds: 30.0 } count: 4 at: { nanometers: 700 } }
      }
      imaging: {
        minimumFov: { arcseconds: 1 }
        narrowFilters: false
        broadFilters: false
        combinedFilters: true
      }
    """

  private def programWithProposal: IO[Program.Id] =
    for
      cfpid <- createGeminiCallForProposalsAs(admin)
      pid   <- createProgramAs(pi, "Uniqueness key")
      _     <- addProposal(pi, pid, Some(cfpid), None)
    yield pid

  // One program, one target, one set of conditions: the observing mode is all that can tell the
  // two requests apart.
  private def setup: IO[(Program.Id, Target.Id)] =
    for
      pid <- programWithProposal
      tid <- createTargetWithProfileAs(pi, pid)
    yield (pid, tid)

  private def requestFor(pid: Program.Id, tid: Target.Id, mode: String): IO[ConfigurationRequest.Id] =
    createObservationWithModeAs(pi, pid, List(tid), mode).flatMap(createConfigurationRequestAs(pi, _))

  private def assertDistinct(a: String, b: String): IO[Unit] =
    setup.flatMap: (pid, tid) =>
      for
        r1 <- requestFor(pid, tid, a)
        r2 <- requestFor(pid, tid, b)
        _  <- IO(assertNotEquals(r1, r2, s"Expected distinct configuration requests, got $r1 twice."))
      yield ()

  test("GNIRS long slit - differing only in grating"):
    assertDistinct(gnirsLongSlit("D111", "SHORT_BLUE"), gnirsLongSlit("D32", "SHORT_BLUE"))

  test("GNIRS long slit - differing only in camera"):
    assertDistinct(gnirsLongSlit("D111", "SHORT_BLUE"), gnirsLongSlit("D111", "LONG_BLUE"))

  test("GNIRS IFU - differing only in grating"):
    assertDistinct(gnirsIfu("D111"), gnirsIfu("D32"))

  // `createObservationWithModeAs` hardwires spectroscopy requirements, which a visitor imaging
  // mode will not accept.
  private def createVisitorObservation(pid: Program.Id, tid: Target.Id, mode: String): IO[Observation.Id] =
    query(
      pi,
      s"""
        mutation {
          createObservation(input: {
            programId: ${pid.asJson}
            SET: {
              $ConstraintSet,
              targetEnvironment: { asterism: ${List(tid).asJson} }
              scienceRequirements: { $visitorRequirements }
              observingMode: { $mode }
            }
          }) {
            observation { id }
          }
        }
      """
    ).map(_.hcursor.downFields("createObservation", "observation", "id").require[Observation.Id])

  test("visitor - differing only in AGS diameter"):
    setup.flatMap: (pid, tid) =>
      for
        o1 <- createVisitorObservation(pid, tid, visitor(1))
        o2 <- createVisitorObservation(pid, tid, visitor(4))
        r1 <- createConfigurationRequestAs(pi, o1)
        r2 <- createConfigurationRequestAs(pi, o2)
        _  <- IO(assertNotEquals(r1, r2, s"Expected distinct configuration requests, got $r1 twice."))
      yield ()

  // Opportunity targets carry null reference coordinates, so the region columns are the whole
  // discriminant.
  private def createOpportunityTargetWithRegion(pid: Program.Id, decStart: Int, decEnd: Int): IO[Target.Id] =
    query(
      pi,
      s"""
        mutation {
          createTarget(input: {
            programId: ${pid.asJson}
            SET: {
              name: "Opportunity $decStart-$decEnd"
              opportunity: {
                region: {
                  rightAscensionArc: { type: FULL }
                  declinationArc: { type: PARTIAL, start: { degrees: $decStart }, end: { degrees: $decEnd } }
                }
              }
              $DefaultSourceProfile
            }
          }) {
            target { id }
          }
        }
      """
    ).map(_.hcursor.downFields("createTarget", "target", "id").require[Target.Id])

  test("opportunity targets - differing only in region"):
    for
      pid <- programWithProposal
      t1  <- createOpportunityTargetWithRegion(pid, 10, 70)
      t2  <- createOpportunityTargetWithRegion(pid, 20, 60)
      r1  <- requestFor(pid, t1, gnirsLongSlit("D111", "SHORT_BLUE"))
      r2  <- requestFor(pid, t2, gnirsLongSlit("D111", "SHORT_BLUE"))
      _   <- IO(assertNotEquals(r1, r2, s"Expected distinct configuration requests, got $r1 twice."))
    yield ()

  private def gmosNorthIfu(grating: String, fpu: String): String =
    s"""
      gmosNorthIfu: {
        grating: $grating
        filter: R_PRIME
        fpu: $fpu
        centralWavelength: { nanometers: 500 }
      }
    """

  test("GMOS IFU - differing only in grating"):
    assertDistinct(gmosNorthIfu("B1200_G5301", "TWO_SLITS"), gmosNorthIfu("R831_G5302", "TWO_SLITS"))

  // The aperture decides the field and, with two slits, how much spectrum the blocking filter
  // leaves, so it is part of the configuration just as much as the grating.
  test("GMOS IFU - differing only in aperture"):
    assertDistinct(gmosNorthIfu("R831_G5302", "TWO_SLITS"), gmosNorthIfu("R831_G5302", "ONE_SLIT_RED"))

  private def gmosNorthLongSlit(nodAndShuffle: String): String =
    s"""
      gmosNorthLongSlit: {
        grating: R831_G5302
        filter: R_PRIME
        fpu: LONG_SLIT_0_50
        centralWavelength: { nanometers: 500 }
        nodAndShuffle: $nodAndShuffle
      }
    """

  // Staff approve whether an observation nods and shuffles, so it is part of the configuration.
  test("GMOS long slit - differing only in whether it nods and shuffles"):
    assertDistinct(gmosNorthLongSlit("null"), gmosNorthLongSlit("{}"))

  // None of the nod & shuffle settings are, though.
  test("GMOS long slit - the nod & shuffle settings reuse the request"):
    setup.flatMap: (pid, tid) =>
      for
        r1 <- requestFor(pid, tid, gmosNorthLongSlit("{ explicitShuffleCycles: 5 }"))
        r2 <- requestFor(pid, tid, gmosNorthLongSlit("{ explicitShuffleCycles: 9 }"))
        _  <- IO(assertEquals(r1, r2))
      yield ()

  test("GMOS long slit - the observation and its request say whether it nods and shuffles"):
    def flags(oid: Observation.Id): IO[(Boolean, List[Boolean])] =
      val mode: String = "configuration { observingMode { gmosNorthLongSlit { isNodAndShuffle } } }"
      query(pi, s"""query { observation(observationId: ${oid.asJson}) { $mode configurationRequests { $mode } } }""").map: json =>
        val obs = json.hcursor.downField("observation")
        def flag(c: io.circe.ACursor): Boolean =
          c.downFields("configuration", "observingMode", "gmosNorthLongSlit", "isNodAndShuffle").require[Boolean]
        (flag(obs), obs.downField("configurationRequests").values.toList.flatten.map(j => flag(j.hcursor)))

    setup.flatMap: (pid, tid) =>
      for
        on  <- createObservationWithModeAs(pi, pid, List(tid), gmosNorthLongSlit("{}"))
        off <- createObservationWithModeAs(pi, pid, List(tid), gmosNorthLongSlit("null"))
        _   <- createConfigurationRequestAs(pi, on)
        a   <- flags(on)
        b   <- flags(off)
      yield
        assertEquals(a, (true, List(true)))
        // The request made for the nodding observation does not cover the one that does not nod.
        assertEquals(b, (false, Nil))

  private val imagingRequirements: String =
    """
      exposureTimeMode: {
        signalToNoise: { value: 100.0, at: { nanometers: 1210 } }
      }
      imaging: {
        minimumFov: { arcseconds: 100 }
        narrowFilters: false
        broadFilters: false
        combinedFilters: true
      }
    """

  private def imagingAt(site: String, filters: Seq[String]): String =
    s"""
      gmos${site}Imaging: {
        variant: { interleaved: {} }
        filters: ${filters.map(f => s"{ filter: $f }").mkString("[", ", ", "]")}
      }
    """

  private def imaging(filters: String*): String      = imagingAt("North", filters)
  private def southImaging(filters: String*): String = imagingAt("South", filters)

  private def createImagingObservation(pid: Program.Id, tid: Target.Id, mode: String): IO[Observation.Id] =
    query(
      pi,
      s"""
        mutation {
          createObservation(input: {
            programId: ${pid.asJson}
            SET: {
              $ConstraintSet,
              targetEnvironment: { asterism: ${List(tid).asJson} }
              scienceRequirements: { $imagingRequirements }
              observingMode: { $mode }
            }
          }) {
            observation { id }
          }
        }
      """
    ).map(_.hcursor.downFields("createObservation", "observation", "id").require[Observation.Id])

  // Imaging filters constrain approval again (sc-9766), so each filter set identifies its own
  // request.  The same set in another order, or with a repeat, is still the same set.
  private def requestsForImaging(first: String, second: String): IO[(ConfigurationRequest.Id, ConfigurationRequest.Id)] =
    setup.flatMap: (pid, tid) =>
      for
        o1 <- createImagingObservation(pid, tid, first)
        o2 <- createImagingObservation(pid, tid, second)
        r1 <- createConfigurationRequestAs(pi, o1)
        r2 <- createConfigurationRequestAs(pi, o2)
      yield (r1, r2)

  private def assertImagingDistinct(first: String, second: String): IO[Unit] =
    requestsForImaging(first, second).flatMap((r1, r2) => IO(assertNotEquals(r1, r2)))

  private def assertImagingCollapses(first: String, second: String): IO[Unit] =
    requestsForImaging(first, second).flatMap((r1, r2) => IO(assertEquals(r1, r2)))

  test("GMOS imaging - adding a filter makes a new request"):
    assertImagingDistinct(imaging("R_PRIME"), imaging("R_PRIME", "G_PRIME"))

  test("GMOS imaging - removing a filter makes a new request"):
    assertImagingDistinct(imaging("R_PRIME", "G_PRIME"), imaging("R_PRIME"))

  test("GMOS imaging - a disjoint filter set makes a new request"):
    assertImagingDistinct(imaging("R_PRIME"), imaging("G_PRIME"))

  test("GMOS imaging - the same filters in another order reuse the request"):
    assertImagingCollapses(imaging("R_PRIME", "G_PRIME"), imaging("G_PRIME", "R_PRIME"))

  test("GMOS South imaging - adding a filter makes a new request"):
    assertImagingDistinct(southImaging("R_PRIME"), southImaging("R_PRIME", "G_PRIME"))

  test("GMOS South imaging - the same filters in another order reuse the request"):
    assertImagingCollapses(southImaging("R_PRIME", "G_PRIME"), southImaging("G_PRIME", "R_PRIME"))

  private def gnirsImaging(filters: String*): String =
    gnirsImagingWith("SHORT_BLUE", filters*)

  private def gnirsImagingWith(camera: String, filters: String*): String =
    s"""
      gnirsImaging: {
        camera: $camera
        filters: ${filters.map(f => s"{ filter: $f }").mkString("[", ", ", "]")}
        variant: { interleaved: {} }
      }
    """

  private def flamingos2Imaging(filters: String*): String =
    s"""
      flamingos2Imaging: {
        filters: ${filters.map(f => s"{ filter: $f }").mkString("[", ", ", "]")}
        variant: { interleaved: {} }
      }
    """

  test("GNIRS imaging - a different filter set makes a new request"):
    assertImagingDistinct(gnirsImaging("J"), gnirsImaging("J", "K"))

  test("GNIRS imaging - the same filters in another order reuse the request"):
    assertImagingCollapses(gnirsImaging("J", "K"), gnirsImaging("K", "J"))

  test("GNIRS imaging - differing only in camera"):
    assertImagingDistinct(gnirsImagingWith("SHORT_BLUE", "J"), gnirsImagingWith("LONG_BLUE", "J"))

  test("Flamingos-2 imaging - a different filter set makes a new request"):
    assertImagingDistinct(flamingos2Imaging("J_LOW"), flamingos2Imaging("J_LOW", "J"))

  test("Flamingos-2 imaging - the same filters in another order reuse the request"):
    assertImagingCollapses(flamingos2Imaging("J_LOW", "J"), flamingos2Imaging("J", "J_LOW"))

  // Requests for different modes are told apart by the observing mode type, which is part of
  // the key alongside each mode's own parameters (for imaging, the filters and the GNIRS camera).
  // These check that the mode type really does distinguish them.
  test("GNIRS imaging is distinct from GNIRS long slit"):
    setup.flatMap: (pid, tid) =>
      for
        o1 <- createImagingObservation(pid, tid, gnirsImaging("J"))
        r1 <- createConfigurationRequestAs(pi, o1)
        r2 <- requestFor(pid, tid, gnirsLongSlit("D111", "SHORT_BLUE"))
        _  <- IO(assertNotEquals(r1, r2))
      yield ()

  test("GNIRS imaging is distinct from Flamingos-2 imaging"):
    setup.flatMap: (pid, tid) =>
      for
        o1 <- createImagingObservation(pid, tid, gnirsImaging("J"))
        o2 <- createImagingObservation(pid, tid, flamingos2Imaging("J_LOW"))
        r1 <- createConfigurationRequestAs(pi, o1)
        r2 <- createConfigurationRequestAs(pi, o2)
        _  <- IO(assertNotEquals(r1, r2))
      yield ()

  test("GHOST IFU - differing only in resolution mode"):
    setup.flatMap: (pid, tid) =>
      for
        o1 <- createGhostIfuObservationAs(pi, pid, List(tid), "STANDARD")
        o2 <- createGhostIfuObservationAs(pi, pid, List(tid), "HIGH")
        r1 <- createConfigurationRequestAs(pi, o1)
        r2 <- createConfigurationRequestAs(pi, o2)
        _  <- IO(assertNotEquals(r1, r2))
      yield ()

  test("GHOST IFU - the same resolution mode reuses the request"):
    setup.flatMap: (pid, tid) =>
      for
        o1 <- createGhostIfuObservationAs(pi, pid, List(tid), "HIGH")
        o2 <- createGhostIfuObservationAs(pi, pid, List(tid), "HIGH")
        r1 <- createConfigurationRequestAs(pi, o1)
        r2 <- createConfigurationRequestAs(pi, o2)
        _  <- IO(assertEquals(r1, r2))
      yield ()

  // Altair is Gemini North AO, so only a GNIRS observation can carry it.
  private def requestWithAltair(pid: Program.Id, tid: Target.Id, altair: Option[String]): IO[ConfigurationRequest.Id] =
    for
      oid <- createObservationWithModeAs(pi, pid, List(tid), gnirsLongSlit("D111", "SHORT_BLUE"))
      _   <- altair.traverse_ : mode =>
               updateObservation(
                 pi, oid, s"targetEnvironment: { altair: { mode: $mode } }", "observations { id }",
                 json"""{ "updateObservations": { "observations": [ { "id": $oid } ] } }""".asRight
               )
      rid <- createConfigurationRequestAs(pi, oid)
    yield rid

  private def assertDistinctAltair(a: Option[String], b: Option[String]): IO[Unit] =
    setup.flatMap: (pid, tid) =>
      for
        r1 <- requestWithAltair(pid, tid, a)
        r2 <- requestWithAltair(pid, tid, b)
        _  <- IO(assertNotEquals(r1, r2, s"Expected distinct configuration requests, got $r1 twice."))
      yield ()

  test("Altair - differing only in mode"):
    assertDistinctAltair("NGS".some, "LGS".some)

  test("Altair - differing only in whether Altair is used at all"):
    assertDistinctAltair("NGS".some, none)

  private def setSchedulingAs(oid: Observation.Id, constraints: String): IO[Unit] =
    query(
      pi,
      s"""
        mutation {
          updateObservations(input: {
            SET: { schedulingConstraints: { $constraints } }
            WHERE: { id: { EQ: "$oid" } }
          }) { observations { id } }
        }
      """
    ).void

  // Same observing mode throughout: only the scheduling constraints differ.
  private def assertDistinctScheduling(a: String, b: String): IO[Unit] =
    setup.flatMap: (pid, tid) =>
      val mode = gnirsLongSlit("D111", "SHORT_BLUE")
      for
        o1 <- createObservationWithModeAs(pi, pid, List(tid), mode)
        o2 <- createObservationWithModeAs(pi, pid, List(tid), mode)
        _  <- setSchedulingAs(o1, a)
        _  <- setSchedulingAs(o2, b)
        r1 <- createConfigurationRequestAs(pi, o1)
        r2 <- createConfigurationRequestAs(pi, o2)
        _  <- IO(assertNotEquals(r1, r2, s"Expected distinct configuration requests, got $r1 twice."))
      yield ()

  test("differing only in scheduling mode"):
    assertDistinctScheduling("schedulingMode: UNCONSTRAINED", "schedulingMode: NO_SPLITTING")

  // RAPID brings UNINTERRUPTIBLE with it, so the other side names that mode
  // explicitly: the activation is then the only difference, and it is no part of
  // a request.
  test("differing only in ToO activation reuses the request"):
    setup.flatMap: (pid, tid) =>
      val mode = gnirsLongSlit("D111", "SHORT_BLUE")
      for
        o1 <- createObservationWithModeAs(pi, pid, List(tid), mode)
        o2 <- createObservationWithModeAs(pi, pid, List(tid), mode)
        _  <- setSchedulingAs(o1, "schedulingMode: UNINTERRUPTIBLE")
        _  <- setSchedulingAs(o2, "tooActivation: RAPID")
        r1 <- createConfigurationRequestAs(pi, o1)
        r2 <- createConfigurationRequestAs(pi, o2)
        _  <- IO(assertEquals(r1, r2))
      yield ()

  // Widening the key must not stop genuinely identical requests collapsing onto one.
  test("identical requests still collapse onto one"):
    setup.flatMap: (pid, tid) =>
      for
        r1 <- requestFor(pid, tid, gnirsLongSlit("D111", "SHORT_BLUE"))
        r2 <- requestFor(pid, tid, gnirsLongSlit("D111", "SHORT_BLUE"))
        _  <- IO(assertEquals(r1, r2))
      yield ()

  test("GMOS MOS - the observation and its request say whether it nods and shuffles"):
    def mos(nodAndShuffle: String): String =
      s"""
        gmosNorthMos: {
          grating: R831_G5302
          filter: R_PRIME
          customMask: { slitWidth: CUSTOM_WIDTH_0_50 }
          centralWavelength: { nanometers: 500 }
          nodAndShuffle: $nodAndShuffle
        }
      """

    def flags(oid: Observation.Id): IO[(Boolean, List[Boolean])] =
      val mode: String = "configuration { observingMode { gmosNorthMos { isNodAndShuffle } } }"
      query(pi, s"""query { observation(observationId: ${oid.asJson}) { $mode configurationRequests { $mode } } }""").map: json =>
        val obs = json.hcursor.downField("observation")
        def flag(c: io.circe.ACursor): Boolean =
          c.downFields("configuration", "observingMode", "gmosNorthMos", "isNodAndShuffle").require[Boolean]
        (flag(obs), obs.downField("configurationRequests").values.toList.flatten.map(j => flag(j.hcursor)))

    setup.flatMap: (pid, tid) =>
      for
        on  <- createObservationWithModeAs(pi, pid, List(tid), mos("{}"))
        off <- createObservationWithModeAs(pi, pid, List(tid), mos("null"))
        _   <- createConfigurationRequestAs(pi, on)
        a   <- flags(on)
        b   <- flags(off)
      yield
        assertEquals(a, (true, List(true)))
        // The request made for the nodding observation does not cover the one that does not nod.
        assertEquals(b, (false, Nil))
