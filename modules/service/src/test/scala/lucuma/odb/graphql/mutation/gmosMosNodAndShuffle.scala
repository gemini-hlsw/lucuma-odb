// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.effect.IO
import cats.syntax.all.*
import io.circe.Json
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.enums.Instrument
import lucuma.core.model.Attachment
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.StandardUser
import lucuma.core.model.User
import lucuma.odb.util.Codecs.attachment_id
import lucuma.odb.util.Codecs.observation_id
import skunk.circe.codec.json.jsonb
import skunk.codec.numeric.int8
import skunk.syntax.all.*

class gmosMosNodAndShuffle extends OdbSuite with MosMaskSupport:

  val pi: StandardUser = TestUsers.Standard.pi(nextId, nextId)

  lazy val validUsers: List[User] = List(pi)

  private val Mode: String = "gmosNorthMos"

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

  private val BandShuffleMask: Json =
    json"""
      {
        "shuffleDistance": 1392,
        "binning": 1,
        "slitLength": null,
        "bandSize": 1392,
        "bandOffset": 0
      }
    """

  private def mode(aid: Option[Attachment.Id]): String =
    s"""
      gmosNorthMos: {
        grating: R831_G5302
        filter: R_PRIME
        customMask: { slitWidth: CUSTOM_WIDTH_0_50${aid.foldMap(a => s", attachmentId: ${a.asJson}")} }
        centralWavelength: { nanometers: 500 }
        exposureTimeMode: { signalToNoise: { value: 100, at: { nanometers: 500 } } }
      }
    """

  private def create(pid: Program.Id, aid: Option[Attachment.Id]): IO[Observation.Id] =
    createTargetAs(pi, pid).flatMap: tid =>
      query(
        pi,
        s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
              SET: {
                targetEnvironment: { asterism: [ ${tid.asJson} ] }
                observingMode: { ${mode(aid)} }
              }
            }) {
              observation { id }
            }
          }
        """
      ).map(_.hcursor.downFields("createObservation", "observation", "id").require[Observation.Id])

  // The stub definition records no nod & shuffle design: null is a mask that
  // was not designed for it.
  private def withMask(design: Json): IO[Observation.Id] =
    for
      pid <- createProgramAs(pi)
      aid <- insertMosMaskAttachment(pid, "GN2025AQ001-01_ODF.fits", Instrument.GmosNorth)
      _   <- withSession:
               _.execute(
                 sql"""
                   UPDATE t_attachment
                      SET c_mask_definition = jsonb_set(c_mask_definition, '{nodAndShuffle}', $jsonb)
                    WHERE c_attachment_id = $attachment_id
                 """.command
               )(design, aid)
      oid <- create(pid, aid.some)
    yield oid

  private def withoutMask: IO[Observation.Id] =
    createProgramAs(pi).flatMap(create(_, none))

  private def set(oid: Observation.Id, nodAndShuffle: String): IO[Unit] =
    query(
      pi,
      s"""
        mutation {
          updateObservations(input: {
            WHERE: { id: { EQ: ${oid.asJson} } }
            SET: { observingMode: { $Mode: { nodAndShuffle: $nodAndShuffle } } }
          }) {
            observations { id }
          }
        }
      """
    ).void

  private val Position: String =
    "{ offset { p { arcseconds } q { arcseconds } } guiding explicitPurpose }"

  private val Selection: String =
    s"""
      nodAndShuffle {
        telescopeConfigA $Position
        defaultTelescopeConfigA $Position
        telescopeConfigB $Position
        defaultTelescopeConfigB $Position
        useElectronicOffsetting
        shuffleOffset
        explicitShuffleOffset
        defaultShuffleOffset
      }
    """

  private def nodAndShuffle(oid: Observation.Id): IO[Json] =
    query(pi, s"""query { observation(observationId: ${oid.asJson}) { observingMode { $Mode { $Selection } } } }""")
      .map(_.hcursor.downFields("observation", "observingMode", Mode, "nodAndShuffle").require[Json])

  private def rowCount(oid: Observation.Id): IO[Long] =
    withSession(_.unique(sql"SELECT count(*) FROM t_gmos_nod_and_shuffle_config WHERE c_observation_id = $observation_id".query(int8))(oid))

  private def position(p: String, q: String, guiding: String, purpose: String): Json =
    json"""
      {
        "offset": { "p": { "arcseconds": ${BigDecimal(p).setScale(6)} }, "q": { "arcseconds": ${BigDecimal(q).setScale(6)} } },
        "guiding": $guiding,
        "explicitPurpose": $purpose
      }
    """

  private def onObject(q: String): Json =
    position("0", q, "ENABLED", "OBJECT")

  private def expected(
    a:              Json,
    b:              Json,
    electronic:     Boolean,
    shuffleOffset:  Option[Int],
    explicitOffset: Option[Int] = none
  ): Json =
    json"""
      {
        "telescopeConfigA": $a,
        "defaultTelescopeConfigA": $a,
        "telescopeConfigB": $b,
        "defaultTelescopeConfigB": $b,
        "useElectronicOffsetting": $electronic,
        "shuffleOffset": ${explicitOffset.orElse(shuffleOffset)},
        "explicitShuffleOffset": $explicitOffset,
        "defaultShuffleOffset": $shuffleOffset
      }
    """

  test("off when the mode is created without it"):
    withoutMask.flatMap(nodAndShuffle).assertEquals(Json.Null)

  // Micro shuffle before a mask is attached: 64 rows, nodding 0.75" either
  // side of the target, close enough for electronic offsetting.
  test("before a mask is attached the defaults are those of micro shuffle"):
    for
      oid <- withoutMask
      _   <- set(oid, "{}")
      _   <- assertIO(nodAndShuffle(oid), expected(onObject("-0.75"), onObject("0.75"), electronic = true, 64.some))
    yield ()

  // The nod is a quarter of the 4" slits.
  test("a micro shuffle mask gives its shuffle distance and nod"):
    for
      oid <- withMask(MicroShuffleMask)
      _   <- set(oid, "{}")
      _   <- assertIO(nodAndShuffle(oid), expected(onObject("-1"), onObject("1"), electronic = true, 80.some))
    yield ()

  test("a band shuffle mask nods to sky with its shuffle distance"):
    for
      oid <- withMask(BandShuffleMask)
      _   <- set(oid, "{}")
      _   <- assertIO(
               nodAndShuffle(oid),
               expected(onObject("0"), position("60", "60", "DISABLED", "SKY"), electronic = false, 1392.some)
             )
    yield ()

  test("the shuffle distance can be set over the mask's"):
    for
      oid <- withMask(MicroShuffleMask)
      _   <- set(oid, "{ explicitShuffleOffset: 96 }")
      _   <- assertIO(
               nodAndShuffle(oid),
               expected(onObject("-1"), onObject("1"), electronic = true, 80.some, explicitOffset = 96.some)
             )
    yield ()

  // Such a mask is a validation error, and gives nothing to default to.
  test("a mask that was not designed for nod & shuffle has the defaults of no mask"):
    for
      oid <- withMask(Json.Null)
      _   <- set(oid, "{}")
      _   <- assertIO(nodAndShuffle(oid), expected(onObject("-0.75"), onObject("0.75"), electronic = true, 64.some))
    yield ()

  test("turning the option off removes it"):
    for
      oid <- withoutMask
      _   <- set(oid, "{ explicitShuffleOffset: 96 }")
      _   <- assertIO(rowCount(oid), 1L)
      _   <- set(oid, "null")
      _   <- assertIO(nodAndShuffle(oid), Json.Null)
      _   <- assertIO(rowCount(oid), 0L)
    yield ()

  test("a clone keeps the option"):
    for
      oid <- withMask(MicroShuffleMask)
      _   <- set(oid, "{ explicitShuffleOffset: 96 }")
      cid <- cloneObservationAs(pi, oid)
      _   <- assertIO(
               nodAndShuffle(cid),
               expected(onObject("-1"), onObject("1"), electronic = true, 80.some, explicitOffset = 96.some)
             )
    yield ()

  private def defaultYBin(oid: Observation.Id): IO[String] =
    query(pi, s"""query { observation(observationId: ${oid.asJson}) { observingMode { $Mode { defaultYBin } } } }""")
      .map(_.hcursor.downFields("observation", "observingMode", Mode, "defaultYBin").require[String])

  // The band shuffle mask was designed unbinned.  Without nod & shuffle the
  // default is the one of the target and the conditions, 2 here.
  test("under nod & shuffle the default Y binning is the mask's"):
    for
      oid    <- withMask(BandShuffleMask)
      before <- defaultYBin(oid)
      _      <- set(oid, "{}")
      on     <- defaultYBin(oid)
      _      <- set(oid, "null")
      off    <- defaultYBin(oid)
    yield
      assertEquals(before, "TWO")
      assertEquals(on, "ONE")
      assertEquals(off, "TWO")

  // What an upload of a new file for the mask does to its attachment.
  private def replaceMaskFile(oid: Observation.Id, design: Json): IO[Unit] =
    withSession:
      _.execute(
        sql"""
          UPDATE t_attachment
             SET c_remote_path     = c_remote_path || '-replaced',
                 c_mask_definition = jsonb_set(c_mask_definition, '{nodAndShuffle}', $jsonb)
           WHERE c_attachment_id = (SELECT c_mask_attachment_id FROM t_gmos_north_mos WHERE c_observation_id = $observation_id)
        """.command
      )(design, oid).void

  // A mask stored before the design was recorded gets it from a new upload of its file.
  test("a new file for the mask brings its design: defaults, binning and a new calculation"):
    for
      oid    <- withMask(Json.Null)
      _      <- set(oid, "{}")
      before <- defaultYBin(oid)
      t0     <- obscalcRow(oid).map(_._2)
      _      <- replaceMaskFile(oid, BandShuffleMask)
      after  <- defaultYBin(oid)
      t1     <- obscalcRow(oid).map(_._2)
      _      <- assertIO(
                  nodAndShuffle(oid),
                  expected(onObject("0"), position("60", "60", "DISABLED", "SKY"), electronic = false, 1392.some)
                )
    yield
      assertEquals(before, "TWO")
      assertEquals(after, "ONE")
      assert(t1 > t0, s"the calculation was not invalidated: $t0, $t1")
