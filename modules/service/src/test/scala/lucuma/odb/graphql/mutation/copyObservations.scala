// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.effect.IO
import cats.syntax.all.*
import io.circe.syntax.*
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.Partner
import lucuma.core.enums.ScienceBand
import lucuma.core.enums.TimeAccountingCategory
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.Target
import lucuma.core.model.User
import lucuma.core.syntax.timespan.*
import lucuma.odb.data.OdbError
import lucuma.odb.service.ObservationCopyService
import lucuma.odb.util.Codecs.*
import skunk.codec.all.*
import skunk.syntax.all.*

class copyObservations extends OdbSuite:

  val pi    = TestUsers.Standard.pi(nextId, nextId)
  val pi2   = TestUsers.Standard.pi(nextId, nextId)
  val staff = TestUsers.Standard.staff(nextId, nextId)
  val ngo   = TestUsers.Standard.ngo(nextId, nextId, Partner.US)

  lazy val validUsers = List(pi, pi2, staff, ngo)

  def mutation(oids: List[Observation.Id], pid: Program.Id, extra: String = ""): String =
    s"""
      mutation {
        copyObservations(input: {
          observationIds: ${oids.asJson.noSpaces}
          destinationProgramId: ${pid.asJson}
          $extra
        }) {
          hasMore
          copies {
            originalObservationId
            newObservation { id program { id } }
          }
        }
      }
    """

  // Each source with its copy, in the order returned.
  def copyAs(user: User, oids: List[Observation.Id], pid: Program.Id, extra: String = ""): IO[List[(Observation.Id, Observation.Id)]] =
    query(user, mutation(oids, pid, extra)).map: json =>
      val copies = json.hcursor.downField("copyObservations").downField("copies").values.toList.flatten
      copies.map: c =>
        assertEquals(c.hcursor.downField("newObservation").downField("program").get[Program.Id]("id").toOption, pid.some)
        (
          c.hcursor.get[Observation.Id]("originalObservationId").toOption.get,
          c.hcursor.downField("newObservation").get[Observation.Id]("id").toOption.get
        )

  def expectFailure(user: User, oids: List[Observation.Id], pid: Program.Id, message: String, extra: String = ""): IO[Unit] =
    expect(user, mutation(oids, pid, extra), expected = Left(List(message)))

  def asterism(oid: Observation.Id): IO[List[Target.Id]] =
    withSession(_.execute(sql"select c_target_id from t_asterism_target where c_observation_id = $observation_id order by 1".query(target_id))(oid))

  def observationCount(pid: Program.Id): IO[Long] =
    withSession(_.unique(sql"select count(*) from t_observation where c_program_id = $program_id".query(int8))(pid))

  def targetCount(pid: Program.Id): IO[Long] =
    withSession(_.unique(sql"select count(*) from t_target where c_program_id = $program_id".query(int8))(pid))

  // Group and index of an observation.
  def location(oid: Observation.Id): IO[(Option[Group.Id], Short)] =
    withSession(_.unique(sql"select c_group_id, c_group_index from t_observation where c_observation_id = $observation_id".query(group_id.opt *: int2))(oid))

  test("a science observation is copied with its mode and target"):
    for
      a    <- createProgramAs(pi)
      b    <- createProgramAs(pi)
      t    <- createTargetAs(pi, a, "Vega")
      o    <- createObservationAs(pi, a, ObservingModeType.GmosNorthLongSlit.some, t)
      r    <- copyAs(pi, List(o), b)
      copy  = r.head._2
      ts   <- asterism(copy)
      mode <- withSession(_.unique(sql"select c_program_id from t_gmos_north_long_slit where c_observation_id = $observation_id".query(program_id))(copy))
      tPid <- withSession(_.unique(sql"select c_program_id from t_target where c_target_id = $target_id".query(program_id))(ts.head))
    yield
      assertEquals(r.map(_._1), List(o))
      assertEquals(ts.length, 1)
      assertNotEquals(ts.head, t)
      assertEquals(mode, b)
      assertEquals(tPid, b)

  test("a mode that is cloned with its source's program is pointed at the destination"):
    for
      a    <- createProgramAs(pi)
      b    <- createProgramAs(pi)
      t    <- createTargetAs(pi, a, "Vega")
      o    <- createObservationAs(pi, a, ObservingModeType.ScorpioLongSlit.some, t)
      r    <- copyAs(pi, List(o), b)
      mode <- withSession(_.unique(sql"select c_program_id from t_scorpio_long_slit where c_observation_id = $observation_id".query(program_id))(r.head._2))
    yield assertEquals(mode, b)

  test("a failure midway leaves nothing in the destination"):
    val file = "GN2015AQ023-09_ODF.fits"
    for
      a  <- createProgramAs(pi)
      b  <- createProgramAs(pi)
      t  <- createTargetAs(pi, a, "Vega")
      o1 <- createObservationAs(pi, a, t)
      o2 <- createObservationAs(pi, a, ObservingModeType.GmosNorthMos.some, t)
      m  <- insertAttachmentRow(a, "mos_mask", file, "GN2015AQ023-09".some, "GMOS_NORTH")
      _  <- withSession(_.execute(sql"update t_gmos_north_mos set c_mask_attachment_id = $attachment_id, c_mask_attachment_type = 'mos_mask' where c_observation_id = $observation_id".command)(m, o2))
      _  <- insertAttachmentRow(b, "pre_imaging", file)
      _  <- expectOdbError(pi, mutation(List(o1, o2), b, "copyMosMasks: true"), { case OdbError.InvalidArgument(_) => })
      n  <- observationCount(b)
      ts <- targetCount(b)
      as <- withSession(_.unique(sql"select count(*) from t_attachment where c_program_id = $program_id".query(int8))(b))
    yield assertEquals((n, ts, as), (0L, 0L, 1L))

  test("the copy can be read back with its mode"):
    for
      a <- createProgramAs(pi)
      b <- createProgramAs(pi)
      t <- createTargetAs(pi, a, "Vega")
      o <- createObservationAs(pi, a, ObservingModeType.GmosNorthLongSlit.some, t)
      r <- copyAs(pi, List(o), b)
      j <- query(pi, s"""query { observation(observationId: "${r.head._2}") { observingMode { mode } targetEnvironment { asterism { name } } workflow { value { state } } } }""")
    yield
      val obs = j.hcursor.downField("observation")
      assertEquals(obs.downField("observingMode").get[String]("mode").toOption, "GMOS_NORTH_LONG_SLIT".some)
      assertEquals(obs.downField("targetEnvironment").downField("asterism").values.map(_.size), 1.some)

  test("identical targets are shared, in one operation and across operations"):
    for
      a  <- createProgramAs(pi)
      b  <- createProgramAs(pi)
      t1 <- createTargetAs(pi, a, "Vega")
      t2 <- createTargetAs(pi, a, "Vega")
      o1 <- createObservationAs(pi, a, t1)
      o2 <- createObservationAs(pi, a, t2)
      r1 <- copyAs(pi, List(o1, o2), b)
      r2 <- copyAs(pi, List(o1), b)
      ts <- (r1 ++ r2).traverse(c => asterism(c._2))
      n  <- targetCount(b)
    yield
      assertEquals(ts.flatten.distinct.length, 1)
      assertEquals(n, 1L)

  test("copies keep the source program's order and are placed as one block"):
    for
      a   <- createProgramAs(pi)
      b   <- createProgramAs(pi)
      o1  <- createObservationAs(pi, a)
      g   <- createGroupAs(pi, a)
      o2  <- createObservationInGroupAs(pi, a, g.some)
      o3  <- createObservationAs(pi, a)
      x   <- createObservationAs(pi, b)
      y   <- createObservationAs(pi, b)
      r   <- copyAs(pi, List(o3, o2, o1), b, s"""afterObservationId: "$x"""")
      ls  <- (x :: r.map(_._2) ::: List(y)).traverse(location)
    yield
      assertEquals(r.map(_._1), List(o1, o2, o3))
      assertEquals(ls.map(_._1).distinct, List(none))
      assertEquals(ls.map(_._2), ls.map(_._2).sorted)
      assertEquals(ls.map(_._2).distinct.length, 5)
      assertEquals(ls(1)._2 - ls(0)._2, 1)

  test("copies go to the given group, or to the end of the top level"):
    for
      a   <- createProgramAs(pi)
      b   <- createProgramAs(pi)
      o   <- createObservationAs(pi, a)
      g   <- createGroupAs(pi, b)
      x   <- createObservationAs(pi, b)
      inG <- copyAs(pi, List(o), b, s"""groupId: "$g"""")
      top <- copyAs(pi, List(o), b)
      lG  <- location(inG.head._2)
      lT  <- location(top.head._2)
      lX  <- location(x)
    yield
      assertEquals(lG._1, g.some)
      assertEquals(lT._1, none)
      assert(lT._2 > lX._2)

  test("a system group cannot be the destination, and an observation in one is followed by its parent"):
    for
      a  <- createProgramAs(pi)
      b  <- createProgramAs(pi)
      o  <- createObservationAs(pi, a)
      g  <- createGroupAs(pi, b)
      x  <- createObservationInGroupAs(pi, b, g.some)
      _  <- withSession(_.execute(sql"update t_group set c_system = true where c_group_id = $group_id".command)(g))
      _  <- expectFailure(pi, List(o), b, ObservationCopyService.invalidGroupMsg(g), s"""groupId: "$g"""")
      r  <- copyAs(pi, List(o), b, s"""afterObservationId: "$x"""")
      l  <- location(r.head._2)
    yield assertEquals(l._1, none)

  test("the group and the observation to place after must belong to the destination"):
    for
      a <- createProgramAs(pi)
      b <- createProgramAs(pi)
      o <- createObservationAs(pi, a)
      g <- createGroupAs(pi, a)
      _ <- expectFailure(pi, List(o), b, ObservationCopyService.invalidGroupMsg(g), s"""groupId: "$g"""")
      _ <- expectFailure(pi, List(o), b, ObservationCopyService.invalidAfterMsg(o), s"""afterObservationId: "$o"""")
      _ <- expectFailure(pi, List(o), b, "Argument 'input' is invalid: Only one of groupId and afterObservationId may be given.", s"""groupId: "$g", afterObservationId: "$o"""")
    yield ()

  test("read access to the source and edit access to the destination are required"):
    for
      mine   <- createProgramAs(pi)
      theirs <- createProgramAs(pi2)
      o      <- createObservationAs(pi, mine)
      o2     <- createObservationAs(pi2, theirs)
      _      <- expectFailure(pi, List(o2), mine, ObservationCopyService.notCopyableMsg(o2))
      _      <- expectFailure(pi, List(o, o2), mine, ObservationCopyService.notCopyableMsg(o2))
      _      <- expectOdbError(pi, mutation(List(o), theirs), { case OdbError.NotAuthorized(_, _) => })
      n      <- observationCount(theirs)
    yield assertEquals(n, 1L)

  test("sources must be present, in one program, and not the destination program"):
    for
      a  <- createProgramAs(pi)
      b  <- createProgramAs(pi)
      c  <- createProgramAs(pi)
      o  <- createObservationAs(pi, a)
      d  <- createObservationAs(pi, a)
      _  <- deleteObservation(pi, d)
      oc <- createObservationAs(pi, c)
      _  <- expectFailure(pi, List(o, d), b, ObservationCopyService.notCopyableMsg(d))
      _  <- expectFailure(pi, List(o, oc), b, ObservationCopyService.MixedProgramsMsg)
      _  <- expectFailure(pi, List(o), a, ObservationCopyService.SameProgramMsg)
      n  <- observationCount(b)
    yield assertEquals(n, 0L)

  test("more than the cap is refused"):
    val oids = (1 to ObservationCopyService.MaxObservations + 1).toList.map(i => Observation.Id.fromLong(1000000L + i).get)
    createProgramAs(pi).flatMap(b => expectFailure(pi, oids, b, ObservationCopyService.TooManyMsg))

  test("a calibration cannot be copied, and nothing is copied with it"):
    for
      a <- createProgramAs(pi)
      b <- createProgramAs(pi)
      o <- createObservationAs(pi, a)
      t <- createTargetAs(pi, a, "Vega")
      c <- createObservationAs(pi, a, t)
      _ <- setObservationCalibrationRole(List(c), CalibrationRole.Twilight)
      _ <- expectFailure(pi, List(o, c), b, ObservationCopyService.calibrationMsg(c))
      n <- observationCount(b)
    yield assertEquals(n, 0L)

  test("a daytime calibration is copied by staff only, and keeps its role and sets"):
    val sets = (oid: Observation.Id) =>
      withSession(_.unique(sql"""
        select (select count(*) from t_daytime_calibration_set where c_observation_id = $observation_id),
               (select count(*) from t_igrins_2_daytime_calibration_setup where c_observation_id = $observation_id)
      """.query(int8 *: int8))(oid, oid))
    for
      a  <- createProgramAs(staff)
      b  <- createProgramAs(staff)
      j  <- query(staff, s"""mutation { createObservation(input: { programId: ${a.asJson}, SET: { observingMode: { daytimeCalibration: { instrument: IGRINS2, calibrationSets: [{ kind: DARK, explicitCount: 10, igrins2: { exposure: { seconds: 60 } } }] } } } }) { observation { id } } }""")
      o   = j.hcursor.downField("createObservation").downField("observation").get[Observation.Id]("id").toOption.get
      p  <- createProgramAs(pi)
      _  <- addProgramUserAs(staff, a).flatMap(linkUserAs(staff, _, pi.id))
      _  <- expectFailure(pi, List(o), p, ObservationCopyService.daytimeCalibrationMsg(o))
      r  <- copyAs(staff, List(o), b)
      q  <- query(staff, s"""query { observation(observationId: "${r.head._2}") { calibrationRole observingMode { mode instrument } } }""")
      s0 <- sets(o)
      s1 <- sets(r.head._2)
    yield
      val obs = q.hcursor.downField("observation")
      assertEquals(obs.get[String]("calibrationRole").toOption, "DAYTIME_CALIBRATION".some)
      assertEquals(obs.downField("observingMode").get[String]("instrument").toOption, "IGRINS2".some)
      assertEquals(s0, (1L, 1L))
      assertEquals(s1, s0)

  test("a destination program that does not exist is refused"):
    for
      a <- createProgramAs(staff)
      o <- createObservationAs(staff, a)
      _ <- expectOdbError(staff, mutation(List(o), Program.Id.fromLong(999999999L).get), { case OdbError.InvalidProgram(_, _) => })
    yield ()

  test("a deleted destination program is refused"):
    for
      a <- createProgramAs(pi)
      b <- createProgramAs(pi)
      o <- createObservationAs(pi, a)
      _ <- withSession(_.execute(sql"update t_program set c_existence = 'deleted' where c_program_id = $program_id".command)(b))
      _ <- expectOdbError(pi, mutation(List(o), b), { case OdbError.InvalidProgram(_, _) => })
      n <- observationCount(b)
    yield assertEquals(n, 0L)

  test("an NGO user cannot copy into a program of their partner"):
    for
      a <- createProgramAs(pi)
      b <- createProgramAs(pi)
      _ <- setOneAllocationAs(staff, a, TimeAccountingCategory.US, ScienceBand.Band1, 1.hourTimeSpan)
      _ <- setOneAllocationAs(staff, b, TimeAccountingCategory.US, ScienceBand.Band1, 1.hourTimeSpan)
      o <- createObservationAs(pi, a)
      _ <- expectOdbError(ngo, mutation(List(o), b), { case OdbError.NotAuthorized(_, _) => })
      n <- observationCount(b)
    yield assertEquals(n, 0L)

  test("the user's workflow choice is copied"):
    for
      a <- createProgramAs(pi)
      b <- createProgramAs(pi)
      o <- createObservationAs(pi, a)
      _ <- setObservationWorkflowState(pi, o, ObservationWorkflowState.Inactive)
      r <- copyAs(pi, List(o), b)
      s <- withSession(_.unique(sql"select c_workflow_user_state::text from t_observation where c_observation_id = $observation_id".query(text.opt))(r.head._2))
    yield assertEquals(s, "inactive".some)

  test("ready is kept only where the destination permits it"):
    val state = (oid: Observation.Id) =>
      withSession(_.unique(sql"select c_workflow_user_state::text from t_observation where c_observation_id = $observation_id".query(text.opt))(oid))
    for
      a   <- createProgramAs(pi)
      b   <- createProgramAs(pi)
      c   <- createProgramAs(pi)
      d   <- createProgramAs(pi)
      _   <- withSession(_.execute(sql"update t_program set c_semester = '2025A', c_science_subtype = 'queue', c_proposal_status = 'accepted' where c_program_id = $program_id".command)(c))
      _   <- setProgramReference(staff, d, """calibration: { semester: "2025B", instrument: GMOS_SOUTH }""")
      o   <- createObservationAs(pi, a)
      _   <- withSession(_.execute(sql"update t_observation set c_workflow_user_state = 'ready' where c_observation_id = $observation_id".command)(o))
      inB <- copyAs(pi, List(o), b)
      inC <- copyAs(pi, List(o), c)
      inD <- copyAs(pi, List(o), d)
      sB  <- state(inB.head._2)
      sC  <- state(inC.head._2)
      sD  <- state(inD.head._2)
    yield
      assertEquals(sB, none)
      assertEquals(sC, "ready".some)
      assertEquals(sD, "ready".some)

  test("the science band is kept only where the destination has time in it"):
    for
      a    <- createProgramAs(pi)
      b    <- createProgramAs(pi)
      c    <- createProgramAs(pi)
      _    <- setOneAllocationAs(staff, a, TimeAccountingCategory.US, ScienceBand.Band1, 1.hourTimeSpan)
      _    <- setOneAllocationAs(staff, c, TimeAccountingCategory.US, ScienceBand.Band1, 1.hourTimeSpan)
      d    <- createProgramAs(pi)
      _    <- setOneAllocationAs(staff, d, TimeAccountingCategory.US, ScienceBand.Band2, 1.hourTimeSpan)
      o    <- createObservationAs(pi, a)
      _    <- setScienceBandAs(pi, o, ScienceBand.Band1.some)
      inB  <- copyAs(pi, List(o), b)
      inC  <- copyAs(pi, List(o), c)
      inD  <- copyAs(pi, List(o), d)
      band  = (oid: Observation.Id) => withSession(_.unique(sql"select c_science_band from t_observation where c_observation_id = $observation_id".query(science_band.opt))(oid))
      bB   <- band(inB.head._2)
      bC   <- band(inC.head._2)
      bD   <- band(inD.head._2)
    yield
      assertEquals(bB, none)
      assertEquals(bC, ScienceBand.Band1.some)
      // The only band of the destination, as a new observation there gets.
      assertEquals(bD, ScienceBand.Band2.some)

  test("a guide star override follows its target, and a catalog star keeps its name"):
    val guide = (oid: Observation.Id) =>
      withSession(_.unique(sql"select c_guide_target_name::text, c_guide_observation_target, c_guide_observation_target_id from t_observation where c_observation_id = $observation_id".query(text.opt *: bool *: target_id.opt))(oid))
    for
      a  <- createProgramAs(pi)
      b  <- createProgramAs(pi)
      t  <- createTargetAs(pi, a, "Vega")
      o1 <- createObservationAs(pi, a, t)
      o2 <- createObservationAs(pi, a, t)
      _  <- withSession(_.execute(sql"update t_observation set c_guide_observation_target = true, c_guide_observation_target_id = $target_id where c_observation_id = $observation_id".command)(t, o1))
      _  <- withSession(_.execute(sql"update t_observation set c_guide_target_name = 'Gaia DR3 1234' where c_observation_id = $observation_id".command)(o2))
      r  <- copyAs(pi, List(o1, o2), b)
      ts <- asterism(r.head._2)
      g1 <- guide(r(0)._2)
      g2 <- guide(r(1)._2)
    yield
      assertEquals(g1, (none, true, ts.headOption))
      assertEquals(g2, ("Gaia DR3 1234".some, false, none))

  test("a guide star override on a deleted target is dropped"):
    for
      a <- createProgramAs(pi)
      b <- createProgramAs(pi)
      t <- createTargetAs(pi, a, "Vega")
      o <- createObservationAs(pi, a, t)
      _ <- withSession(_.execute(sql"update t_observation set c_guide_observation_target = true, c_guide_observation_target_id = $target_id where c_observation_id = $observation_id".command)(t, o))
      _ <- withSession(_.execute(sql"update t_target set c_existence = 'deleted' where c_target_id = $target_id".command)(t))
      r <- copyAs(pi, List(o), b)
      g <- withSession(_.unique(sql"select c_guide_observation_target, c_guide_observation_target_id from t_observation where c_observation_id = $observation_id".query(bool *: target_id.opt))(r.head._2))
    yield assertEquals(g, (false, none))

  test("a blind offset target is always copied as a new one"):
    val blind = (oid: Observation.Id) =>
      withSession(_.unique(sql"select t.c_target_id, t.c_program_id, t.c_target_disposition::text from t_observation o join t_target t on t.c_target_id = o.c_blind_offset_target_id where o.c_observation_id = $observation_id".query(target_id *: program_id *: text))(oid))
    for
      a  <- createProgramAs(pi)
      b  <- createProgramAs(pi)
      o  <- createObservationAs(pi, a)
      _  <- query(pi, s"""
              mutation {
                updateObservations(input: {
                  SET: { targetEnvironment: { blindOffsetTarget: {
                    name: "Offset"
                    sidereal: { ra: { degrees: "12.345" }, dec: { degrees: "45.678" }, epoch: "J2000.000" }
                    sourceProfile: { point: { bandNormalized: { sed: { stellarLibrary: B5_III }, brightnesses: [] } } }
                  } } }
                  WHERE: { id: { EQ: "$o" } }
                }) { observations { id } }
              }
            """)
      b0 <- blind(o)
      r1 <- copyAs(pi, List(o), b)
      r2 <- copyAs(pi, List(o), b)
      b1 <- blind(r1.head._2)
      b2 <- blind(r2.head._2)
    yield
      assertEquals((b1._2, b1._3), (b, "blind_offset"))
      assertEquals(b0._2, a)
      assertNotEquals(b1._1, b0._1)
      assertNotEquals(b2._1, b1._1)

  test("finder charts are copied only when asked for"):
    val charts = (oid: Observation.Id) =>
      withSession(_.execute(sql"select a.c_program_id from t_obs_attachment_assignment x join t_attachment a using (c_attachment_id) where x.c_observation_id = $observation_id".query(program_id))(oid))
    for
      a    <- createProgramAs(pi)
      b    <- createProgramAs(pi)
      o    <- createObservationAs(pi, a)
      f    <- insertAttachmentRow(a, "finder", "chart.png")
      _    <- withSession(_.execute(sql"insert into t_obs_attachment_assignment (c_program_id, c_observation_id, c_attachment_id, c_attachment_type) values ($program_id, $observation_id, $attachment_id, 'finder')".command)(a, o, f))
      no   <- copyAs(pi, List(o), b)
      yes  <- copyAs(pi, List(o), b, "copyFinderCharts: true")
      cNo  <- charts(no.head._2)
      cYes <- charts(yes.head._2)
    yield
      assertEquals(cNo, Nil)
      assertEquals(cYes, List(b))

  test("a MOS mask is copied when asked for, and left unselected otherwise"):
    val mask = (oid: Observation.Id) =>
      withSession(_.unique(sql"select m.c_program_id, m.c_mask_attachment_id, a.c_program_id from t_gmos_north_mos m left join t_attachment a on a.c_attachment_id = m.c_mask_attachment_id where m.c_observation_id = $observation_id".query(program_id *: attachment_id.opt *: program_id.opt))(oid))
    for
      a   <- createProgramAs(pi)
      b   <- createProgramAs(pi)
      t   <- createTargetAs(pi, a, "Vega")
      o   <- createObservationAs(pi, a, ObservingModeType.GmosNorthMos.some, t)
      m   <- insertAttachmentRow(a, "mos_mask", "GN2015AQ023-01_ODF.fits", "GN2015AQ023-01".some, "GMOS_NORTH")
      _   <- withSession(_.execute(sql"update t_gmos_north_mos set c_mask_attachment_id = $attachment_id, c_mask_attachment_type = 'mos_mask' where c_observation_id = $observation_id".command)(m, o))
      no  <- copyAs(pi, List(o), b)
      yes <- copyAs(pi, List(o), b, "copyMosMasks: true")
      cl  <- cloneObservationAs(pi, o)
      mNo <- mask(no.head._2)
      mYs <- mask(yes.head._2)
      mCl <- mask(cl)
    yield
      // A clone stays in the program and keeps the mask.
      assertEquals(mCl, (a, m.some, a.some))
      assertEquals(mNo, (b, none, none))
      assertEquals((mYs._1, mYs._3), (b, b.some))
      assertNotEquals(mYs._2, m.some)
