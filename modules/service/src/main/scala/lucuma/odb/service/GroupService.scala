// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.Applicative
import cats.Monad
import cats.data.NonEmptyList
import cats.effect.Concurrent
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegShort
import eu.timepit.refined.types.numeric.PosShort
import grackle.Result
import grackle.ResultT
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.CloneSequenceMode
import lucuma.core.enums.GroupConstraintsType
import lucuma.core.enums.GroupTimingType
import lucuma.core.model.Access
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.User
import lucuma.core.model.group.GroupConstraints
import lucuma.core.model.group.GroupNights
import lucuma.core.model.group.GroupTiming
import lucuma.odb.data.Existence
import lucuma.odb.data.GroupTree
import lucuma.odb.data.GroupTree.Branch
import lucuma.odb.data.GroupTree.Leaf
import lucuma.odb.data.GroupTree.Root
import lucuma.odb.data.Nullable
import lucuma.odb.data.OdbError
import lucuma.odb.data.OdbErrorExtensions.*
import lucuma.odb.graphql.input.CloneGroupInput
import lucuma.odb.graphql.input.CreateGroupInput
import lucuma.odb.graphql.input.GroupConstraintsInput
import lucuma.odb.graphql.input.GroupPropertiesInput
import lucuma.odb.graphql.input.ObservationPropertiesInput
import lucuma.odb.graphql.mapping.AccessControl
import lucuma.odb.service.Services.ServiceAccess
import lucuma.odb.util.Codecs.*
import org.typelevel.otel4s.trace.Tracer
import skunk.*
import skunk.codec.all.*
import skunk.implicits.*

import Services.Syntax.*

trait GroupService[F[_]] {
  def createGroup(input: AccessControl.CheckedWithId[GroupService.NewGroup, Program.Id], system: Boolean = false, calibrationRoles: List[CalibrationRole] = Nil)(using Transaction[F]): F[Result[Group.Id]]
  def updateGroups(SET: GroupPropertiesInput.Edit, which: AppliedFragment)(using Transaction[F]): F[Result[List[Group.Id]]]
  /** The science observations at any depth under the groups `which` selects, whose existence is not `existence`. */
  def selectCascadeObservations(which: AppliedFragment, target: Existence): F[List[Observation.Id]]

  /**
   * Set `target` existence on everything under the groups `which` selects: the checked science
   * observations and the non-system groups. Calibration groups are left to the Calibrations process.
   */
  def cascadeExistence(
    target:       Existence,
    which:        AppliedFragment,
    observations: AccessControl.Checked[ObservationPropertiesInput.Edit]
  )(using Transaction[F]): F[Result[Unit]]
  /** The present calibrations under the groups `which` selects that the Calibrations cleanup would keep. */
  def selectProtectedCalibrations(which: AppliedFragment): F[List[Observation.Id]]
  def selectGroups(
    programId: Program.Id,
    groupFilter: AppliedFragment = sql"c_existence = $existence"(Existence.Present),
    obsFilter: AppliedFragment = sql"c_existence = $existence"(Existence.Present)
  )(using Transaction[F]): F[GroupTree]
  def selectPid(groupId: Group.Id)(using Transaction[F]): F[Option[Program.Id]]
  def selectPids(groupIds: NonEmptyList[Group.Id])(using Transaction[F]): F[Map[Group.Id, Program.Id]]

  /**
   * The programs containing the given groups, each with its group tree loaded
   * once, for callers that compute several things over the same groups.
   */
  def selectProgramTrees(groupIds: List[Group.Id])(using Transaction[F]): F[List[GroupService.ProgramTree]]
  def checkGroupInProgram(pid: Program.Id, gid: Group.Id)(using Transaction[F]): F[Result[Unit]]
  def cloneGroup(input: AccessControl.CheckedWithId[CloneGroupInput, Program.Id])(using Transaction[F]): F[Result[Group.Id]]
  def selectAllObservations(groupId: Group.Id)(using Transaction[F]): F[List[Observation.Id]]
  def deleteSystemGroup(pid: Program.Id, groupId: Group.Id)(using Transaction[F], ServiceAccess): F[Result[Unit]]
}

object GroupService {

  /**
   * Whether the user may edit a system group as any other.  Only the service
   * may: others may only move a per-observation calibration group.
   */
  def mayEditSystemGroups(user: User): Boolean =
    user.role.access === Access.Service

  object GroupElement:
    type Id = Either[Group.Id, Observation.Id]

  /** A program's group tree, with the groups of interest in it. */
  case class ProgramTree(
    programId: Program.Id,
    tree:      GroupTree,
    groupIds:  List[Group.Id]
  )

  /** A group to create */
  case class NewGroup(SET: GroupPropertiesInput.Create, initialContents: List[GroupElement.Id])

  def instantiate[F[_]: {Concurrent, Tracer}](using Services[F]): GroupService[F] =
    new GroupService[F] {

      private val calibrationQueries: WorkflowStateQueries[F] = new WorkflowStateQueries[F] {}

      private def createGroupImpl(pid: Program.Id, SET: GroupPropertiesInput.Create, initialContents: List[Either[Group.Id, Observation.Id]], system: Boolean, calibrationRoles: List[CalibrationRole])(using Transaction[F]): F[Group.Id] =
        for {
          _ <- session.execute(sql"SET CONSTRAINTS ALL DEFERRED".command)
          i <- openHole(pid, SET.parentGroupId, SET.parentGroupIndex)
          g <- session.prepareR(Statements.InsertGroup).use(_.unique((((pid, SET), i), system), calibrationRoles))
          _ <- initialContents.traverse:
            case Left(c)  => moveGroupToEnd(c, g)
            case Right(o) => moveObservationToEnd(o, g)
        } yield g

      private def moveGroupToEnd(child: Group.Id, parent: Group.Id): F[Unit] =
        moveGroups(Nullable.NonNull(parent), None, sql"$group_id"(child), AppliedFragment.empty).void

      private def moveObservationToEnd(child: Observation.Id, parent: Group.Id)(using Transaction[F]): F[Unit] =
        observationService.updateObservations(
          Services.asSuperUser:
            AccessControl.unchecked(
              ObservationPropertiesInput.Edit.Empty.copy(group = Nullable.NonNull(parent)),
              List(child),
              observation_id
            )
        ).void

      // An OR group cannot require more elements than it has. Empty groups are exempt: a group is
      // always created before its contents are moved in (see `cloneGroupImpl`), so at that point
      // the count says nothing about the final size. Values that go stale as elements leave are
      // clamped down by the database (see the `*_clamp_min_required` triggers).
      private def checkMinimumRequired(minimumRequired: Option[PosShort], elementCount: Long, gid: Option[Group.Id]): Result[Unit] =
        minimumRequired.filter(m => elementCount > 0 && m.value > elementCount).fold(Result.unit): m =>
          val where: String = gid.fold("the group")(g => s"group $g")
          OdbError.InvalidArgument(s"Minimum required (${m.value}) cannot exceed the number of elements in $where ($elementCount).".some).asFailure

      private def checkMinimumRequiredOf(minimumRequired: PosShort, which: AppliedFragment, accessPredicate: AppliedFragment): F[Result[Unit]] =
        val af: AppliedFragment = Statements.selectElementCounts(which, accessPredicate)
        session.prepareR(af.fragment.query(group_id *: int8)).use: pq =>
          pq.stream(af.argument, 512).compile.toList.map: counts =>
            counts.traverse_((gid, n) => checkMinimumRequired(minimumRequired.some, n, gid.some))

      private def minimumRequiredOf(constraints: GroupConstraints): Option[PosShort] =
        constraints.fold(_ => none, _.minimumRequired.some)

      override def createGroup(input: AccessControl.CheckedWithId[NewGroup, Program.Id], system: Boolean, calibrationRoles: List[CalibrationRole])(using Transaction[F]): F[Result[Group.Id]] =
        input.foldWithId(
          OdbError.InvalidArgument().asFailureF
        ): (group, pid) =>
          createGroupIn(pid, group.SET, group.initialContents, system, calibrationRoles)

      private def createGroupIn(pid: Program.Id, SET: GroupPropertiesInput.Create, initialContents: List[Either[Group.Id, Observation.Id]], system: Boolean, calibrationRoles: List[CalibrationRole])(using Transaction[F]): F[Result[Group.Id]] =
        (for
          _ <- ResultT.fromResult(checkMinimumRequired(minimumRequiredOf(SET.constraints), initialContents.size.toLong, none))
          _ <- SET.parentGroupId.traverse_(gid => ResultT(checkGroupInProgram(pid, gid)))
          _ <- ResultT(checkContentsIn(pid, initialContents))
          g <- ResultT.liftF(createGroupImpl(pid, SET, initialContents, system, calibrationRoles))
        yield g).value

      // A group can only hold elements of its own program. The database enforces this too, but
      // only at commit and resulting in a generic error to clients otherwise.
      override def checkGroupInProgram(pid: Program.Id, gid: Group.Id)(using Transaction[F]): F[Result[Unit]] =
        selectPid(gid).map:
          case Some(`pid`) => Result.unit
          case _           => OdbError.InvalidArgument(s"Group $gid is not in program $pid.".some).asFailure

      // Parent group must be in the same program.
      private def checkSameProgram(which: AppliedFragment, dest: Group.Id)(using Transaction[F]): F[Result[Unit]] =
        val af: AppliedFragment = Statements.selectProgramsOf(which)
        session.execute(af.fragment.query(program_id))(af.argument).flatMap:
          case Nil        => Result.unit.pure[F]
          case pid :: Nil => checkGroupInProgram(pid, dest)
          case _          => OdbError.InvalidArgument("Cannot move groups from different programs into one group.".some).asFailureF

      // Elements can only be grouped within their own program. The database enforces this too.
      private def checkContentsIn(pid: Program.Id, contents: List[Either[Group.Id, Observation.Id]]): F[Result[Unit]] =
        val (gids, oids) = contents.separate
        val found: F[Set[Either[Group.Id, Observation.Id]]] =
          (
            NonEmptyList.fromList(gids).foldMapM(nel => session.execute(Statements.selectGroupsInProgram(nel.size))((pid, nel.toList)).map(_.map(_.asLeft[Observation.Id]).toSet)),
            NonEmptyList.fromList(oids).foldMapM(nel => session.execute(Statements.selectObservationsInProgram(nel.size))((pid, nel.toList)).map(_.map(_.asRight[Group.Id]).toSet))
          ).mapN(_ ++ _)
        found.map: found =>
          contents.filterNot(found) match
            case Nil     => Result.unit
            case missing => OdbError.InvalidArgument(s"Initial contents must belong to program $pid: ${missing.map(_.fold(_.show, _.show)).mkString(", ")}.".some).asFailure

      // This saves a bit of annoyance below
      extension [A](self: List[A]) private def traverseNel_[F[_]: Applicative, B](f: NonEmptyList[A] => F[B]): F[Unit] =
        NonEmptyList.fromList(self).traverse(f).void

      // I don't know why this isn't defined already
      extension [F[_]: Monad, A](self: ResultT[F,A]) def >>[B](fb: ResultT[F, B]): ResultT[F, B] =
        self.flatMap(_ => fb)

      override def deleteSystemGroup(pid: Program.Id, groupId: Group.Id)(using Transaction[F], ServiceAccess): F[Result[Unit]] =
        session.execute(sql"set constraints all deferred".command) *>
        selectGroups(pid, groupFilter = void"").flatMap: root => // also finds a group under a deleted one
          root.findGroup(groupId) match
            case None    => OdbError.InvalidArgument(s"No such group $groupId in $pid.".some).asFailureF
            case Some(g) =>
              ResultT.fromResult(toDelete(g))
                .flatMap: (gs, os) =>
                  os.traverseNel_(nel => ResultT(observationService.deleteCalibrationObservations(nel))) >>
                  gs.traverseNel_(nel => deleteEmptySystemGroups(nel))
                .value
                .flatTap: r =>
                  transaction.rollback.whenA(r.isFailure)

      private def deleteEmptySystemGroups(gs: NonEmptyList[Group.Id]): ResultT[F, Unit] =
        ResultT:
          val enc: Encoder[gs.type] = group_id.nel(gs)
          moveGroups(Nullable.Null, None, sql"$enc"(gs), AppliedFragment.empty) *>
          session.prepareR(Statements.deleteSystemGroups(enc)).use: pq =>
            pq.stream(gs, 1024)
              .compile
              .toList
              .flatMap: deleted =>
                if deleted.toSet == gs.toList.toSet then Result.unit.pure[F]
                else OdbError.InvalidArgument(s"Cannot delete non-system groups.".some).asFailureF

      private def toDelete(tree: GroupTree): Result[(List[Group.Id], List[Observation.Id])] =
        tree match
          case Root(programId, _) =>
            OdbError.InvalidArgument(s"Cannot delete root group of $programId.".some).asFailure
          case Branch(groupId = groupId, system = false) =>
              OdbError.InvalidArgument(s"Cannot delete non-sytem group $groupId.".some).asFailure
          case Leaf(observationId)                                      =>
            Result((Nil, List(observationId))) // calibration-ness is checked by the obs service
          case Branch(groupId = groupId, children = children, system = true)  =>
              children
                .traverse(toDelete)
                .map(_.combineAll)
                .map: (gs, os) =>
                  (groupId :: gs, os)

      // Clone `oid` into `dest`, at the end.
      private def cloneObservationInto(oid: Observation.Id, dest: Option[Group.Id], sequence: CloneSequenceMode)(using Transaction[F]): ResultT[F, Observation.Id] =
        ResultT(
          observationService.cloneObservation(
            Services.asSuperUser(
              AccessControl.unchecked(
                Some(
                  ObservationPropertiesInput.Edit.Empty.copy(
                    group = Nullable.orNull(dest)
                  )
                ),
                oid,
                observation_id
              )
            ),
            sequence
          )
        ).map(_.cloneId)

      // Clone `gid` into `dest`, at the end, as an empty group.
      private def cloneAsEmptyGroupInto(pid: Program.Id, gid: Group.Id, dest: Option[Group.Id])(using Transaction[F]): ResultT[F, Group.Id] =
        selectGroupAsInput(gid).flatMap: (input, roles) =>
          ResultT(createGroupIn(pid, input.SET.copy(parentGroupId = dest, parentGroupIndex = None), Nil, false, roles))

      // Clone `gid` into `dest`, at the end, and clone its contents too.
      private def cloneGroupInto(pid: Program.Id, gid: Group.Id, dest: Option[Group.Id], sequence: CloneSequenceMode)(using Transaction[F]): ResultT[F, Group.Id] =
        for
          gid0 <- cloneAsEmptyGroupInto(pid, gid, dest)
          es   <- selectGroupElements(gid) // find the children of the source group
          _    <- es.traverse(cloneGroupElementInto(pid, _, Some(gid0), sequence)) // clone the children, recursively, into the new group
        yield gid0

      // Clone the `elem` into `dest`, at the end. A per-observation calibration group contributes
      // only its science observations, since the Calibrations process builds the copy's own group.
      private def cloneGroupElementInto(pid: Program.Id, elem: GroupElement.Id, dest: Option[Group.Id], sequence: CloneSequenceMode)(using Transaction[F]): ResultT[F, Unit] =
        elem match
          case Left(gid)  =>
            ResultT.liftF(session.unique(Statements.SelectIsObsCalibrationGroup)((gid, ObsExtract.PerObservationCalibrationRoles))).flatMap:
              case true  =>
                ResultT.liftF(session.prepareR(Statements.SelectCalibrationGroupScience).use(_.stream(gid, 64).compile.toList)).flatMap: oids =>
                  oids.traverse(cloneObservationInto(_, dest, sequence)).void
              case false => cloneGroupInto(pid, gid, dest, sequence).void
          case Right(oid) => cloneObservationInto(oid, dest, sequence).void

      /** Construct a CreateGroupInput that would clone `gid`. */
      private def selectGroupAsInput(gid: Group.Id): ResultT[F, (CreateGroupInput, List[CalibrationRole])] =
        ResultT:
          session.prepareR(Statements.SelectGroupAsInput).use: pq =>
            pq.unique(gid).map:
              case (cgi, false, roles) => Result.success((cgi, roles))
              case (_, true, _)        => OdbError.UpdateFailed(Some("System groups cannot be cloned.")).asFailure

      // Select the elements of `gid`, in order.
      private def selectGroupElements(gid: Group.Id): ResultT[F, List[GroupElement.Id]] =
        ResultT:
          session.prepareR(Statements.SelectGroupElements).use: pq =>
            pq.stream(gid, 1024).compile.toList.map(Result.success)

      // Clone `gid` as a sibling.
      private def cloneGroupImpl(input: CloneGroupInput, pid: Program.Id)(using Transaction[F]): ResultT[F, Group.Id] =
        for
          (cgi, roles) <- selectGroupAsInput(input.groupId)
          setʹ          = input.SET.foldLeft(cgi.SET)(_.withEdit(_))
          _            <- ResultT.fromResult(GroupConstraintsInput.check(setʹ.constraints))
          clone        <- ResultT(createGroupIn(pid, setʹ, Nil, false, roles))
          elems        <- selectGroupElements(input.groupId)
          _            <- elems.traverse(cloneGroupElementInto(pid, _, Some(clone), input.sequence))
        yield clone

      def cloneGroup(input: AccessControl.CheckedWithId[CloneGroupInput, Program.Id])(using Transaction[F]): F[Result[Group.Id]] =
        input.foldWithId(
          OdbError.InvalidArgument().asFailureF // typically handled by caller
        ): (cgi, pid) =>
          cloneGroupImpl(cgi, pid).value

      // Applying the same move to a list of groups will put them all together in the
      // destination group (or at the top level) in no particular order. Returns the ids of
      // directly affected groups, but not those who were shuffled as a side-effect.
      def moveGroups(
        groupId: Nullable[Group.Id],
        groupIndex: Option[NonNegShort],
        which: AppliedFragment,
        accessPredicate: AppliedFragment
      ): F[List[Group.Id]] =
        (groupId, groupIndex) match
          case (Nullable.Absent, None) => Nil.pure[F] // do nothing if neither is specified
          case (gid, index) =>
            val af = Statements.moveGroups(gid.toOption, index, which, accessPredicate)
            session.prepareR(af.fragment.query(group_id *: void)).use(pq => pq.stream(af.argument, 512).map(_._1).compile.toList)

      def updateGroups(SET: GroupPropertiesInput.Edit, which: AppliedFragment)(using Transaction[F]): F[Result[List[Group.Id]]] =
        // Only per-observation calibration system groups can move, and not
        // those nested in a system group, such as a standard's daytime arc group
        val movePredicate =
          if mayEditSystemGroups(user) then AppliedFragment.empty
          else
            sql""" AND (c_system = FALSE OR (
                    c_calibration_roles && $_calibration_role
                    AND (c_parent_id IS NULL OR c_parent_id <> ALL (SELECT p.c_group_id FROM t_group p WHERE p.c_system))
                  ))"""(ObsExtract.PerObservationCalibrationRoles)
        val accessPredicate =
          if mayEditSystemGroups(user) then void""
          else void" AND c_system = FALSE"

        val update: F[Result[List[Group.Id]]] =
          session.execute(sql"SET CONSTRAINTS ALL DEFERRED".command) >>
          moveGroups(SET.parentGroupId, SET.parentGroupIndex, which, movePredicate).flatMap: ids =>
            Statements.updateGroups(SET, which, accessPredicate).traverse: af =>
              session.prepareR(af.fragment.query(group_id)).use { pq => pq.stream(af.argument, 512).compile.toList }
            .map(moreIds => Result(moreIds.foldLeft(ids)((a, b) => (a ++ b).distinct)))
            .recoverWith { case SqlState.CheckViolation(ex) =>
              Result.failure(ex.constraintName.flatMap(Statements.CheckViolationMessages.get).getOrElse(ex.message)).pure
            }

        // Validate against the groups' current contents before touching anything.
        (for
          _   <- ResultT(SET.parentGroupId.toOption.fold(Result.unit.pure[F])(checkSameProgram(which, _)))
          _   <- ResultT(SET.constraints.collect { case GroupConstraintsInput.Edit.Or(n) => n }.fold(Result.unit.pure[F])(checkMinimumRequiredOf(_, which, accessPredicate)))
          ids <- ResultT(update)
        yield ids).value

      // The groups `which` selects that the user may edit.
      private def editableGroups(which: AppliedFragment): AppliedFragment =
        val access: AppliedFragment =
          if mayEditSystemGroups(user) then void"" else void" AND c_system = FALSE"
        void"SELECT c_group_id FROM t_group WHERE c_group_id IN (" |+| which |+| void")" |+| access

      // Names `d` the groups `which` selects that the user may edit, plus every group below them.
      private def withDescendants(which: AppliedFragment): AppliedFragment =
        void"WITH RECURSIVE d(c_group_id) AS (" |+| editableGroups(which) |+|
          void" UNION SELECT g.c_group_id FROM d JOIN t_group g ON g.c_parent_id = d.c_group_id) "

      override def selectCascadeObservations(which: AppliedFragment, target: Existence): F[List[Observation.Id]] =
        val af: AppliedFragment =
          withDescendants(which) |+|
            void"""
              SELECT o.c_observation_id
              FROM   d
              JOIN   t_observation o ON o.c_group_id = d.c_group_id
              WHERE  o.c_calibration_role IS NULL
              AND    o.c_existence <> """ |+| sql"$existence"(target)
        session.prepareR(af.fragment.query(observation_id)).use(_.stream(af.argument, 1024).compile.toList)

      // The calibrations under the groups `which` selects that the Calibrations cleanup would keep.
      override def selectProtectedCalibrations(which: AppliedFragment): F[List[Observation.Id]] =
        val af: AppliedFragment =
          withDescendants(which) |+|
            void"""
              SELECT o.c_observation_id
              FROM   d
              JOIN   t_observation o ON o.c_group_id = d.c_group_id
              WHERE  o.c_calibration_role IS NOT NULL
              AND    o.c_existence = 'present'
            """
        for
          all       <- session.prepareR(af.fragment.query(observation_id)).use(_.stream(af.argument, 1024).compile.toList)
          deletable <- calibrationQueries.excludeObsCalibrationsFromDeletion(all, identity[Observation.Id])
        yield all.filterNot(deletable.toSet)

      override def cascadeExistence(
        target:       Existence,
        which:        AppliedFragment,
        observations: AccessControl.Checked[ObservationPropertiesInput.Edit]
      )(using Transaction[F]): F[Result[Unit]] =
        // Names `b` every group below the groups `which` selects.
        val below: AppliedFragment =
          void"WITH RECURSIVE b(c_group_id) AS (SELECT g.c_group_id FROM t_group g WHERE g.c_parent_id IN (" |+|
            editableGroups(which) |+|
            void") UNION SELECT g.c_group_id FROM b JOIN t_group g ON g.c_parent_id = b.c_group_id) "
        val setGroups: AppliedFragment =
          below |+|
            sql"""
              UPDATE t_group SET c_existence = $existence
              WHERE  c_system = FALSE
              AND    c_group_id IN (SELECT c_group_id FROM b)
            """(target)
        for
          _ <- session.execute(sql"SET CONSTRAINTS ALL DEFERRED".command)
          r <- observationService.updateObservations(observations)
          _ <- session.prepareR(setGroups.fragment.command).use(_.execute(setGroups.argument))
        yield r.void

      def openHole(pid: Program.Id, gid: Option[Group.Id], index: Option[NonNegShort]): F[NonNegShort] =
        session.prepareR(Statements.OpenHole).use(_.unique(pid, gid, index))

      def selectGroups(
        programId: Program.Id,
        groupFilter: AppliedFragment = sql"c_existence = $existence"(Existence.Present),
        obsFilter: AppliedFragment = sql"c_existence = $existence"(Existence.Present)
      )(using Transaction[F]): F[GroupTree] = {

        def mkTree(m: Map[Option[Group.Id], List[GroupTree.Child]]): GroupTree = {

          def mapChildren(children: List[GroupTree.Child]): List[GroupTree.Child] =
            children.map {
              case l@GroupTree.Leaf(_)                                 => l
              case b: GroupTree.Branch => mapBranch(b)
            }

          def mapBranch(p: GroupTree.Branch): GroupTree.Branch =
            p.copy(children = mapChildren(m.get(p.groupId.some).toList.flatten))

          GroupTree.Root(programId, mapChildren(m.get(none[Group.Id]).toList.flatten))
        }

        val groupsQuery = Statements.SelectGroups(programId, groupFilter)
        val obsQuery = Statements.SelectObservations(programId, obsFilter)

        val groupDecoder = (group_id.opt *: int2_nonneg *: Statements.branch).map {
          case (gid, index, branch) => (gid, index, branch)
        }
        val obsDecoder = (group_id.opt *: int2_nonneg *: observation_id)
          .map { case (gid, index, oid) => (gid, index, GroupTree.Leaf(oid)) }

        for {
          gs <- session.prepareR(groupsQuery.fragment.query(groupDecoder)).use { ps =>
                  ps.stream(groupsQuery.argument, 1024).compile.toList
                }
          os <- session.prepareR(obsQuery.fragment.query(obsDecoder)).use { ps =>
                  ps.stream(obsQuery.argument, 1024).compile.toList
                }
        } yield mkTree((gs ++ os).groupBy(_._1).view.mapValues(_.sortBy(_._2.value).map(_._3)).toMap)

      }

      def selectPid(groupId: Group.Id)(using Transaction[F]): F[Option[Program.Id]] =
        session.option(Statements.SelectPid)(groupId)

      def selectPids(groupIds: NonEmptyList[Group.Id])(using Transaction[F]): F[Map[Group.Id, Program.Id]] =
        session.execute(Statements.SelectPids)(groupIds.toList).map(_.toMap)

      def selectProgramTrees(groupIds: List[Group.Id])(using Transaction[F]): F[List[ProgramTree]] =
        NonEmptyList
          .fromList(groupIds.distinct)
          .fold(List.empty[ProgramTree].pure[F]): nel =>
            selectPids(nel).flatMap:
              _.toList.groupMap(_._2)(_._1).toList.traverse: (pid, gids) =>
                selectGroups(pid).map(ProgramTree(pid, _, gids))

      def selectAllObservations(groupId: Group.Id)(using Transaction[F]): F[List[Observation.Id]] =
        session.execute(Statements.SelectAllObservationsInGroup)(groupId)

    }

  object Statements {

    // The columns of a group's constraints, as `group_constraints` reads and
    // writes them.
    val ConstraintsColumns: String =
      "c_constraints_type, c_min_required, c_ordered, c_timing_type, c_strict_timing, c_min_interval, c_max_interval, c_same_night, c_min_obs_per_night, c_max_obs_per_night"

    private val group_nights: Codec[GroupNights] =
      (bool *: int2_pos.opt *: int2_pos.opt).imap {
        case (true, _, _)           => GroupNights.SameNight
        case (false, Some(min), max) => GroupNights.PerNight(min, max)
        case (false, None, _)       => GroupNights.AnyNights
      } {
        case GroupNights.AnyNights          => (false, none, none)
        case GroupNights.SameNight          => (true, none, none)
        case GroupNights.PerNight(min, max) => (false, min.some, max)
      }

    // The table's checks keep the columns that a type of timing doesn't use at
    // their defaults, which are written for it.
    private val group_timing: Codec[GroupTiming] =
      (group_timing_type *: bool *: time_span.opt *: time_span.opt *: group_nights).eimap {
        case (GroupTimingType.NoTiming, _, _, _, nights)              =>
          GroupTiming.NoTiming(nights).asRight
        case (GroupTimingType.Cadence, strict, Some(min), max, nights) =>
          GroupTiming.Cadence(strict, min, max, nights).asRight
        case (GroupTimingType.Cadence, _, None, _, _)                 =>
          "A cadence without a minimum interval.".asLeft
        case (GroupTimingType.Consecutive, strict, _, _, _)           =>
          GroupTiming.Consecutive(strict).asRight
      } {
        case GroupTiming.NoTiming(nights)                  => (GroupTimingType.NoTiming, false, none, none, nights)
        case GroupTiming.Cadence(strict, min, max, nights) => (GroupTimingType.Cadence, strict, min.some, max, nights)
        case GroupTiming.Consecutive(strict)               => (GroupTimingType.Consecutive, strict, none, none, GroupNights.AnyNights)
      }

    // Likewise, an OR group has only its minimum.
    val group_constraints: Codec[GroupConstraints] =
      (group_constraints_type *: int2_pos.opt *: bool *: group_timing).eimap {
        case (GroupConstraintsType.And, _, ordered, timing)    =>
          GroupConstraints.And(ordered, timing).asRight
        case (GroupConstraintsType.Or, Some(minRequired), _, _) =>
          GroupConstraints.Or(minRequired).asRight
        case (GroupConstraintsType.Or, None, _, _)             =>
          "An OR group without a minimum required.".asLeft
      } {
        case GroupConstraints.And(ordered, timing) =>
          (GroupConstraintsType.And, none, ordered, timing)
        case GroupConstraints.Or(minRequired)      =>
          (GroupConstraintsType.Or, minRequired.some, false, GroupTiming.Default)
      }

    val InsertGroup: Query[Program.Id ~ GroupPropertiesInput.Create ~ NonNegShort ~ Boolean ~ List[CalibrationRole], Group.Id] =
      sql"""
      insert into t_group (
        c_program_id,
        c_parent_id,
        c_parent_index,
        c_name,
        c_description,
        #$ConstraintsColumns,
        c_existence,
        c_system,
        c_calibration_roles
      ) values (
        $program_id,
        ${group_id.opt},
        ${int2_nonneg},
        ${text_nonempty.opt},
        ${text_nonempty.opt},
        $group_constraints,
        $existence,
        $bool,
        ${_calibration_role}
      ) returning c_group_id
      """.query(group_id)
         .contramap[Program.Id ~ GroupPropertiesInput.Create ~ NonNegShort ~ Boolean ~ List[CalibrationRole]] { case ((((pid, c), index), system), calibrationRoles) => (
          pid,
          c.parentGroupId,
          index,
          c.name,
          c.description,
          c.constraints,
          c.existence,
          system,
          calibrationRoles
        )}

    val OpenHole: Query[(Program.Id, Option[Group.Id], Option[NonNegShort]), NonNegShort] =
      sql"select group_open_hole($program_id, ${group_id.opt}, ${int2_nonneg.opt})".query(int2_nonneg)

    def updateGroups(SET: GroupPropertiesInput.Edit, which: AppliedFragment, accessPredicate: AppliedFragment): Option[AppliedFragment] = {

      val fieldUpdates: List[AppliedFragment] =
        List(
          SET.name.toOptionOption.map(sql"c_name = ${text_nonempty.opt}"),
          SET.description.toOptionOption.map(sql"c_description = ${text_nonempty.opt}"),
          SET.existence.map(sql"c_existence = $existence"),
        ).flatten ++ SET.constraints.toList.flatMap(constraintsUpdates)

      val idPredicate: AppliedFragment =
        void" c_group_id IN (" |+| which |+| void")";

      val coda: AppliedFragment =
        void" WHERE" |+| idPredicate |+| accessPredicate |+| void" RETURNING c_group_id"

      NonEmptyList.fromList(fieldUpdates).map { updates =>
        updates.foldSmash(
          void"UPDATE t_group SET ",
          void", ",
          coda
        )
      }

    }

    /**
     * The assignments that apply a constraints edit to each group.  An OR
     * edit replaces whatever the group had.  An AND edit sets the fields it
     * gives and keeps the others.  For an OR group becoming an AND group those
     * are the defaults, since the table's checks keep it to them.
     */
    def constraintsUpdates(edit: GroupConstraintsInput.Edit): List[AppliedFragment] =
      edit match
        case GroupConstraintsInput.Edit.Or(n) =>
          List(
            void"c_constraints_type = 'or'",
            sql"c_min_required = $int2_pos"(n),
            void"c_ordered = false",
            void"c_timing_type = 'no_timing'",
            void"c_strict_timing = false",
            void"c_min_interval = NULL",
            void"c_max_interval = NULL"
          ) ++ AnyNightsUpdates

        case GroupConstraintsInput.Edit.And(ordered, timing) =>
          List(
            void"c_constraints_type = 'and'",
            void"c_min_required = NULL"
          ) ++ ordered.map(sql"c_ordered = $bool").toList ++ timing.toList.flatMap(timingUpdates)

    /**
     * The assignments that apply a timing edit.  One of the group's current
     * type sets the fields it gives and keeps the others.  One of another type
     * resets the others to their defaults.  (Every expression reads the row as
     * it was, so `c_timing_type` in them is the old type.)
     */
    private def timingUpdates(timing: GroupConstraintsInput.Timing): List[AppliedFragment] =

      def strictUpdate(tpe: GroupTimingType, strict: Option[Boolean]): AppliedFragment =
        strict.fold(
          sql"c_strict_timing = CASE WHEN c_timing_type = $group_timing_type THEN c_strict_timing ELSE false END"(tpe)
        )(sql"c_strict_timing = $bool")

      timing match
        case GroupConstraintsInput.Timing.NoTiming(nights) =>
          List(
            void"c_timing_type = 'no_timing'",
            void"c_strict_timing = false",
            void"c_min_interval = NULL",
            void"c_max_interval = NULL"
          ) ++ nightsUpdates(GroupTimingType.NoTiming, nights)

        // Only a cadence has intervals, so a group of another type has none to
        // keep: its minimum becomes zero, and its maximum stays unset.
        case GroupConstraintsInput.Timing.Cadence(strict, min, max, nights) =>
          List(
            void"c_timing_type = 'cadence'",
            strictUpdate(GroupTimingType.Cadence, strict),
            min.fold(void"c_min_interval = COALESCE(c_min_interval, interval '0')")(sql"c_min_interval = $time_span")
          ) ++
          max.toOptionOption.map(sql"c_max_interval = ${time_span.opt}").toList ++
          nightsUpdates(GroupTimingType.Cadence, nights)

        case GroupConstraintsInput.Timing.Consecutive(strict) =>
          List(
            void"c_timing_type = 'consecutive'",
            strictUpdate(GroupTimingType.Consecutive, strict),
            void"c_min_interval = NULL",
            void"c_max_interval = NULL"
          ) ++ AnyNightsUpdates

    private val AnyNightsUpdates: List[AppliedFragment] =
      List(
        void"c_same_night = false",
        void"c_min_obs_per_night = NULL",
        void"c_max_obs_per_night = NULL"
      )

    /**
     * The assignments that apply an edit of the nights, if there is one, to a
     * group whose timing becomes `tpe`.  A group already of that type keeps
     * what the edit doesn't give, and any other starts from any nights.
     */
    private def nightsUpdates(tpe: GroupTimingType, nights: Option[GroupConstraintsInput.Nights]): List[AppliedFragment] =
      nights match
        case None =>
          List(
            sql"c_same_night = (c_same_night AND c_timing_type = $group_timing_type)"(tpe),
            sql"c_min_obs_per_night = CASE WHEN c_timing_type = $group_timing_type THEN c_min_obs_per_night END"(tpe),
            sql"c_max_obs_per_night = CASE WHEN c_timing_type = $group_timing_type THEN c_max_obs_per_night END"(tpe)
          )

        case Some(GroupConstraintsInput.Nights.AnyNights) =>
          AnyNightsUpdates

        case Some(GroupConstraintsInput.Nights.SameNight) =>
          List(
            void"c_same_night = true",
            void"c_min_obs_per_night = NULL",
            void"c_max_obs_per_night = NULL"
          )

        case Some(GroupConstraintsInput.Nights.PerNight(min, max)) =>
          List(
            void"c_same_night = false",
            min.fold(
              sql"c_min_obs_per_night = COALESCE(CASE WHEN c_timing_type = $group_timing_type THEN c_min_obs_per_night END, 1)"(tpe)
            )(sql"c_min_obs_per_night = $int2_pos"),
            max.toOptionOption.fold(
              sql"c_max_obs_per_night = CASE WHEN c_timing_type = $group_timing_type THEN c_max_obs_per_night END"(tpe)
            )(sql"c_max_obs_per_night = ${int2_pos.opt}")
          )

    /** Count the present elements of each group selected by `which`, per `group_element_count`. */
    def selectElementCounts(which: AppliedFragment, accessPredicate: AppliedFragment): AppliedFragment =
      void"""
        SELECT c_group_id, group_element_count(c_group_id)
        FROM t_group
        WHERE c_group_id IN (
      """ |+| which |+| void")" |+| accessPredicate

    /**
     * Messages for the row checks on t_group that an edit can violate.  Any
     * other check (which input validation should prevent) is reported in
     * Postgres's own words.
     */
    val CheckViolationMessages: Map[String, String] =
      Map(
        "t_group_check"                    -> GroupConstraintsInput.IntervalsOutOfOrder,
        "group_cadence_maximum_check"      -> GroupConstraintsInput.MaximumIntervalZero,
        "group_cadence_limits_check"       -> GroupConstraintsInput.CadenceWithoutIntervals,
        "group_same_night_check"           -> GroupConstraintsInput.SameNightMaximumInterval,
        "group_obs_per_night_order_check"  -> GroupConstraintsInput.PerNightOutOfOrder,
        "group_obs_per_night_limits_check" -> GroupConstraintsInput.PerNightWithoutLimits
      )

    def selectProgramsOf(which: AppliedFragment): AppliedFragment =
      void"""
        SELECT DISTINCT c_program_id
        FROM t_group
        WHERE c_group_id IN (
      """ |+| which |+| void")"

    def moveGroups(gid: Option[Group.Id], index: Option[NonNegShort], which: AppliedFragment, access: AppliedFragment): AppliedFragment =
      sql"""
        SELECT c_group_id, group_move_group(c_group_id, ${group_id.opt}, ${int2_nonneg.opt})
        FROM t_group
        WHERE c_group_id IN (
      """.apply(gid, index) |+| which |+| access |+| void")"

    val branch: Decoder[GroupTree.Branch] =
      (group_id *: text_nonempty.opt *: text_nonempty.opt *: group_constraints *: bool *: _calibration_role).map {
        case (gid, name, description, constraints, system, calibrationRoles) =>
          GroupTree.Branch(gid, constraints, Nil, name, description, system, calibrationRoles)
      }

    def SelectGroups(pid: Program.Id, filter: AppliedFragment): AppliedFragment =
      sql"""
        SELECT
          c_parent_id,
          c_parent_index,
          c_group_id,
          c_name,
          c_description,
          #$ConstraintsColumns,
          c_system,
          c_calibration_roles
        FROM
          t_group
        WHERE
          c_program_id = $program_id
      """.apply(pid) |+|
      (if filter.fragment.sql.isEmpty then void"" else void" AND " |+| filter)

    def SelectObservations(pid: Program.Id, filter: AppliedFragment): AppliedFragment =
      sql"""
        SELECT
          c_group_id,
          c_group_index,
          c_observation_id
        FROM
          t_observation
        WHERE
          c_program_id = $program_id
      """.apply(pid) |+|
      (if filter.fragment.sql.isEmpty then void"" else void" AND " |+| filter)

    def selectGroupsInProgram(n: Int): Query[(Program.Id, List[Group.Id]), Group.Id] =
      sql"""
        SELECT c_group_id
        FROM t_group
        WHERE c_program_id = $program_id AND c_group_id IN (${group_id.list(n)})
      """.query(group_id)

    def selectObservationsInProgram(n: Int): Query[(Program.Id, List[Observation.Id]), Observation.Id] =
      sql"""
        SELECT c_observation_id
        FROM t_observation
        WHERE c_program_id = $program_id AND c_observation_id IN (${observation_id.list(n)})
      """.query(observation_id)

    val SelectPid: Query[Group.Id, Program.Id] =
      sql"""
        SELECT
          c_program_id
        FROM
          t_group
        WHERE
          c_group_id = $group_id
      """.query(program_id)

    // A single array parameter, so that any number of groups binds as one
    // prepared statement.
    val SelectPids: Query[List[Group.Id], (Group.Id, Program.Id)] =
      sql"""
        SELECT
          c_group_id,
          c_program_id
        FROM
          t_group
        WHERE
          c_group_id = ANY(${_gid[Group.Id]})
      """.query(group_id *: program_id)

    val SelectAllObservationsInGroup: Query[Group.Id, Observation.Id] =
      sql"""
        SELECT c_observation_id
        FROM t_observation
        WHERE c_group_id = $group_id
      """.query(observation_id)

    /** Select group elements in a group, in order. */
    val SelectGroupElements: Query[Group.Id, GroupElement.Id] =
      sql"""
        SELECT c_group_id, c_observation_id
        FROM (
          SELECT null c_group_id, c_observation_id, c_group_index
          FROM t_observation WHERE c_group_id = $group_id AND c_existence = 'present'
          UNION ALL
          SELECT c_group_id, null, c_parent_index
          FROM t_group WHERE c_parent_id = $group_id AND c_existence = 'present'
        ) sub ORDER BY c_group_index, c_group_id, c_observation_id
      """
        .contramap[Group.Id](a => (a, a))
        .query(
          (group_id.opt ~ observation_id.opt).emap:
            case (None, Some(oid)) => Right(Right(oid))
            case (Some(gid), None) => Right(Left(gid))
            case (a, b)            => Left("SelectGroupElements: unpossible row: $a, $b")
        )

    /** Whether the group is a per-observation calibration group. */
    val SelectIsObsCalibrationGroup: Query[(Group.Id, List[CalibrationRole]), Boolean] =
      sql"""
        SELECT c_system AND c_calibration_roles && $_calibration_role
        FROM   t_group
        WHERE  c_group_id = $group_id
      """.query(bool).contramap(_.swap)

    /** Select the present science observations of a calibration group, in order. */
    val SelectCalibrationGroupScience: Query[Group.Id, Observation.Id] =
      sql"""
        SELECT c_observation_id
        FROM t_observation
        WHERE c_group_id = $group_id AND c_calibration_role IS NULL AND c_existence = 'present'
        ORDER BY c_group_index, c_observation_id
      """.query(observation_id)

    /** Select a `CreateGroupInput` for a given `Group.Id` that can be used to create an empty clone. */
    val SelectGroupAsInput: Query[Group.Id, (CreateGroupInput, Boolean, List[CalibrationRole])] =
      sql"""
        SELECT
          c_program_id,
          c_parent_id,
          c_parent_index,
          c_name,
          c_description,
          #$ConstraintsColumns,
          c_existence,
          c_system,
          c_calibration_roles
        FROM
          t_group
        WHERE
          c_group_id = $group_id
      """.query(
          program_id ~
          group_id.opt ~
          int2_nonneg ~
          text_nonempty.opt ~
          text_nonempty.opt ~
          group_constraints ~
          existence ~
          bool ~
          _calibration_role
        ).map:
          case pid ~ gid ~ gix ~ nam ~ des ~ con ~ exi ~ sys ~ roles =>
            (CreateGroupInput(
              programId = Some(pid),
              proposalReference = None,
              programReference = None,
              SET = GroupPropertiesInput.Create(
                name = nam,
                description = des,
                constraints = con,
                parentGroupId = gid,
                parentGroupIndex = Some(gix),
                existence = exi,
              ),
              initialContents = Nil
            ), sys, roles)

    def deleteSystemGroups[A <: NonEmptyList[Group.Id]](enc: Encoder[A]): Query[A, Group.Id] =
      sql"""
        DELETE FROM t_group
        WHERE c_group_id in ($enc)
        AND c_system = true
        RETURNING c_group_id
      """.query(group_id)

  }

}
