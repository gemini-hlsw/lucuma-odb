// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.data.NonEmptyList
import cats.effect.Concurrent
import cats.syntax.applicative.*
import cats.syntax.flatMap.*
import cats.syntax.foldable.*
import cats.syntax.functor.*
import cats.syntax.option.*
import cats.syntax.traverse.*
import grackle.Problem
import grackle.Result
import grackle.ResultT
import lucuma.core.math.SignalToNoise
import lucuma.core.math.Wavelength
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.Observation
import lucuma.odb.data.ExposureTimeModeId
import lucuma.odb.data.ExposureTimeModeRole
import lucuma.odb.data.ExposureTimeModeType
import lucuma.odb.data.OdbError
import lucuma.odb.data.OdbErrorExtensions.*
import lucuma.odb.service.Services.Syntax.*
import lucuma.odb.syntax.exposureTimeMode.*
import lucuma.odb.util.Codecs.*
import skunk.*
import skunk.codec.all.*
import skunk.implicits.*

/**
 * A service that facilitates working with the t_exposure_time_mode table.
 */
sealed trait ExposureTimeModeService[F[_]]:

  def select(
    oids:  List[Observation.Id],
    roles: ExposureTimeModeRole*
  )(using Transaction[F]): F[Map[Observation.Id, Map[ExposureTimeModeRole, NonEmptyList[ExposureTimeMode]]]]

  def selectRequirement(
    oids: List[Observation.Id]
  )(using Transaction[F]): F[Map[Observation.Id, ExposureTimeMode]]

  def insertOne(
    oid:  Observation.Id,
    role: ExposureTimeModeRole,
    etm:  ExposureTimeMode
  )(using Transaction[F]): F[ExposureTimeModeId]

  def insertMany(
    oids:       List[Observation.Id],
    role:       ExposureTimeModeRole,
    etm:        ExposureTimeMode,
    isExplicit: Boolean = true
  )(using Transaction[F]): F[List[(Observation.Id, ExposureTimeModeId)]]

  def deleteMany(
    oids: List[Observation.Id],
    role: ExposureTimeModeRole*
  )(using Transaction[F]): F[Unit]

  def updateOne(
    eid:    ExposureTimeModeId,
    update: ExposureTimeMode
  )(using Transaction[F]): F[Unit]

  def updateMany(
    oids:       List[Observation.Id],
    role:       ExposureTimeModeRole,
    update:     ExposureTimeMode,
    isExplicit: Boolean = true
  )(using Transaction[F]): F[Unit]

  /**
   * Updates the rows that `modeTable` refers to through its `idColumn`, for
   * modes with several rows of the same role.
   */
  def updateReferenced(
    modeTable: String,
    idColumn:  String,
    oids:      List[Observation.Id],
    update:    ExposureTimeMode
  )(using Transaction[F]): F[Unit]

  /** Like `updateReferenced`, but only the exposure time and count change. */
  def updateReferencedExposure(
    modeTable: String,
    idColumn:  String,
    oids:      List[Observation.Id],
    update:    ExposureTimeMode
  )(using Transaction[F]): F[Unit]

  /** Rewrites one row with a user-set mode and marks it explicit. */
  def setExplicit(
    eid:    ExposureTimeModeId,
    update: ExposureTimeMode
  )(using Transaction[F]): F[Unit]

  /** `setDerived` for a single row. */
  def setDerivedOne(
    eid:                  ExposureTimeModeId,
    defaultSignalToNoise: SignalToNoise
  )(using Transaction[F]): F[Unit]

  /**
   * Rewrites the signal-to-noise of *derived* exposure time modes only, leaving explicit
   * ones untouched.  This is the interlock that keeps an automatic update -- the GNIRS
   * acquisition S/N following the ITC brightness classification -- from ever overwriting a
   * value the user set.  A no-op write is skipped so it does not fire the
   * observation-edit and obscalc-invalidation triggers.
   */
  def updateDerivedSignalToNoise(
    oids: List[Observation.Id],
    role: ExposureTimeModeRole,
    sn:   SignalToNoise
  )(using Transaction[F]): F[Unit]

  /**
   * Marks the given observations' exposure time mode of the given role as derived.
   *
   * A derived mode is always signal-to-noise, so a time-and-count mode is converted, its
   * time and count dropped and `defaultSignalToNoise` supplied.  An existing
   * signal-to-noise value is kept as a prior until the next ITC pass rewrites it, which
   * avoids a visible jump in the mode editor.  The wavelength is never touched.
   */
  def setDerived(
    oids:                 List[Observation.Id],
    role:                 ExposureTimeModeRole,
    defaultSignalToNoise: SignalToNoise
  )(using Transaction[F]): F[Unit]

  /**
   * Clones all the exposure time modes associated with the 'originalId'
   * observation, returning the old exposure time mode id to new exposure time
   * mode id mapping.
   */
  def clone(
    originalId: Observation.Id,
    newId:      Observation.Id
  )(using Transaction[F]): F[List[(ExposureTimeModeId, ExposureTimeModeId)]]


  /**
   * Resolves the exposure time mode to use for acquisition and science given
   * any explicit values and the new science requirement value (if any).  This
   * method will look up the existing requirements exposure time mode for use
   * when explicit values are not provided.  If an exposure time mode cannot
   * be determined, an error result is returned.
   *
   * Note that multiple science ETMs can be resolved, each associated with an
   * arbitrary object.  This is used, for example, in GMOS imaging to associate
   * ETMs with filters.
   *
   * @return a map from observation to a tuple of (acquisition) exposure time
   *         mode and a NonEmptyList of science exposure time mdoes
   */
  def resolve[A](
    observingModeName:   String,
    explicitAcquisition: Option[ExposureTimeMode],
    explicitScience:     NonEmptyList[(A, Option[ExposureTimeMode])],
    newRequirement:      Option[ExposureTimeMode],
    which:               List[Observation.Id],
    acquisitionDefault:  Wavelength => ExposureTimeMode = ExposureTimeMode.forAcquisition
  )(using Transaction[F]): F[Result[Map[Observation.Id, (ExposureTimeMode, NonEmptyList[(A, ExposureTimeMode)])]]]

  /**
   * Inserts science exposure time modes and returns their ids.
   */
  def insertResolvedScienceOnly[A](
    resolved: Map[Observation.Id, NonEmptyList[(A, ExposureTimeMode)]]
  )(using Transaction[F]): F[Map[Observation.Id, NonEmptyList[(A, ExposureTimeModeId)]]]

  /**
   * Inserts acquisition and science exposure time modes and returns their ids.
   */
  def insertResolvedAcquisitionAndScience[A](
    resolved:                Map[Observation.Id, (ExposureTimeMode, NonEmptyList[(A, ExposureTimeMode)])],
    acquisitionIsExplicit:   Boolean = true
  )(using Transaction[F]): F[Map[Observation.Id, (ExposureTimeModeId, NonEmptyList[(A, ExposureTimeModeId)])]]

  /**
   * Computes and inserts the acquisition and science exposure time mode entries
   * for modes which have a single science exposure time mode.  Explicit values
   * may be provided.  If not, then if a new requirement ETM is being added or
   * updated, we base the science / acquisition ETMs on that.  If not, then we
   * base them on the existing requirement ETM (if any).  Otherwise, an error
   * result.
   *
   * This is a convenience for modes (like GMOS and F2 long slit) that have a
   * single exposure time mode for all of their science steps.
   *
   * @return map of (acquisition exposure time mode, science exposure time mode)
   */
  def insertOneWithDefaults(
    observingModeName:   String,
    explicitAcquisition: Option[ExposureTimeMode],
    explicitScience:     Option[ExposureTimeMode],
    newRequirement:      Option[ExposureTimeMode],
    which:               List[Observation.Id],
    acquisitionDefault:  Wavelength => ExposureTimeMode = ExposureTimeMode.forAcquisition
  )(using Transaction[F]): F[Result[Map[Observation.Id, (ExposureTimeModeId, ExposureTimeModeId)]]]

  /**
   * Computes and inserts the science exposure time mode entry for modes which have
   * a single science exposure time mode and no acquisition exposure time mode.
   *
   * Explicit values may be provided. If not, then if a new requirement ETM is
   * being added or updated, we base the science ETMs on that.
   * If not, then we base them on the existing requirement ETM (if any).
   * Otherwise, an error result.
   *
   * This is a convenience for modes (like IGRINS2 long slit) that have a
   * single exposure time mode for all of their science steps.
   *
   * @return map of science exposure time mode
   */
  def insertScienceOnlyWithDefaults(
    observingModeName: String,
    explicitScience:   Option[ExposureTimeMode],
    newRequirement:    Option[ExposureTimeMode],
    which:             List[Observation.Id]
  )(using Transaction[F]): F[Result[Map[Observation.Id, ExposureTimeModeId]]]

object ExposureTimeModeService:

  def instantiate[F[_]: Concurrent](using Services[F]): ExposureTimeModeService[F] =
    new ExposureTimeModeService[F]:

      override def select(
        oids:  List[Observation.Id],
        roles: ExposureTimeModeRole*
      )(using Transaction[F]): F[Map[Observation.Id, Map[ExposureTimeModeRole, NonEmptyList[ExposureTimeMode]]]] =
        val af = Statements.select(oids, roles.toList)

        session.prepareR(af.fragment.query(observation_id *: exposure_time_mode_role *: exposure_time_mode)).use: pq =>
          pq.stream(af.argument, chunkSize = 1024)
            .compile
            .toList
            .map: lst =>
              lst.groupMap(_._1)(t => (t._2, t._3))
                 .view
                 .mapValues: entries =>
                   entries.groupMap(_._1)(_._2)
                     .view
                     .mapValues(NonEmptyList.fromList)
                     .collect:
                        case (a, Some(b)) => (a, b)
                     .toMap
                 .toMap

      override def selectRequirement(
        oids: List[Observation.Id]
      )(using Transaction[F]): F[Map[Observation.Id, ExposureTimeMode]] =
        select(oids, ExposureTimeModeRole.Requirement)
          .map:
            _.collect:
              case (oid, roles) if roles.contains(ExposureTimeModeRole.Requirement) =>
                oid -> roles(ExposureTimeModeRole.Requirement).head

      override def insertOne(
        oid:  Observation.Id,
        role: ExposureTimeModeRole,
        etm:  ExposureTimeMode
      )(using Transaction[F]): F[ExposureTimeModeId] =
        session.unique(Statements.Insert)(oid, role, etm)

      override def insertMany(
        oids:       List[Observation.Id],
        role:       ExposureTimeModeRole,
        etm:        ExposureTimeMode,
        isExplicit: Boolean
      )(using Transaction[F]): F[List[(Observation.Id, ExposureTimeModeId)]] =
        val af = Statements.InsertMany(oids, role, etm, isExplicit)
        session.prepareR(af.fragment.query(observation_id *: exposure_time_mode_id)).use: pq =>
          pq.stream(af.argument, chunkSize = 1024)
            .compile
            .toList

      override def deleteMany(
        oids:  List[Observation.Id],
        roles: ExposureTimeModeRole*
      )(using Transaction[F]): F[Unit] =
        session.exec(Statements.delete(oids, roles.toList))

      override def updateOne(
        eid:    ExposureTimeModeId,
        update: ExposureTimeMode
      )(using Transaction[F]): F[Unit] =
        session.execute(Statements.UpdateExposureTimeMode)(eid, update).void

      override def updateMany(
        oids:       List[Observation.Id],
        role:       ExposureTimeModeRole,
        update:     ExposureTimeMode,
        isExplicit: Boolean
      )(using Transaction[F]): F[Unit] =
        for
          _ <- session.exec(Statements.updateWherePresent(oids, role, update, isExplicit))
          _ <- session.exec(Statements.insertWhereNotPresent(oids, role, update, isExplicit))
        yield ()

      override def updateReferenced(
        modeTable: String,
        idColumn:  String,
        oids:      List[Observation.Id],
        update:    ExposureTimeMode
      )(using Transaction[F]): F[Unit] =
        NonEmptyList.fromList(oids).traverse_ : nel =>
          session.exec(Statements.updateReferenced(modeTable, idColumn, nel, update))

      override def updateReferencedExposure(
        modeTable: String,
        idColumn:  String,
        oids:      List[Observation.Id],
        update:    ExposureTimeMode
      )(using Transaction[F]): F[Unit] =
        NonEmptyList.fromList(oids).traverse_ : nel =>
          session.exec(Statements.updateReferencedExposure(modeTable, idColumn, nel, update))

      override def setExplicit(
        eid:    ExposureTimeModeId,
        update: ExposureTimeMode
      )(using Transaction[F]): F[Unit] =
        session.exec(Statements.setExplicit(eid, update))

      override def setDerivedOne(
        eid:                  ExposureTimeModeId,
        defaultSignalToNoise: SignalToNoise
      )(using Transaction[F]): F[Unit] =
        session.exec(Statements.setDerivedOne(eid, defaultSignalToNoise))

      override def updateDerivedSignalToNoise(
        oids: List[Observation.Id],
        role: ExposureTimeModeRole,
        sn:   SignalToNoise
      )(using Transaction[F]): F[Unit] =
        if oids.isEmpty then ().pure[F]
        else session.exec(Statements.updateDerivedSignalToNoise(oids, role, sn))

      override def setDerived(
        oids:                 List[Observation.Id],
        role:                 ExposureTimeModeRole,
        defaultSignalToNoise: SignalToNoise
      )(using Transaction[F]): F[Unit] =
        if oids.isEmpty then ().pure[F]
        else session.exec(Statements.setDerived(oids, role, defaultSignalToNoise))

      override def clone(
        originalOid: Observation.Id,
        newOid:      Observation.Id
      )(using Transaction[F]): F[List[(ExposureTimeModeId, ExposureTimeModeId)]] =
        session.execute(Statements.Clone)(originalOid, newOid)

      override def insertOneWithDefaults(
        observingModeName:   String,
        explicitAcquisition: Option[ExposureTimeMode],
        explicitScience:     Option[ExposureTimeMode],
        newRequirement:      Option[ExposureTimeMode],
        which:               List[Observation.Id],
        acquisitionDefault:  Wavelength => ExposureTimeMode
      )(using Transaction[F]): F[Result[Map[Observation.Id, (ExposureTimeModeId, ExposureTimeModeId)]]] =
        (for
          r <- ResultT(resolve[Unit](observingModeName, explicitAcquisition, NonEmptyList.one(((), explicitScience)), newRequirement, which, acquisitionDefault))
          m <- ResultT.liftF(insertResolvedAcquisitionAndScience(r))
        yield m.view.mapValues((acq, sci) => (acq, sci.head._2)).toMap).value

      override def insertScienceOnlyWithDefaults(
        observingModeName: String,
        explicitScience:   Option[ExposureTimeMode],
        newRequirement:    Option[ExposureTimeMode],
        which:             List[Observation.Id]
      )(using Transaction[F]): F[Result[Map[Observation.Id, ExposureTimeModeId]]] =
        (for {
          r <- ResultT(resolve(observingModeName, None, NonEmptyList.one(((), explicitScience)), newRequirement, which))
          m <- ResultT.liftF(insertResolvedScienceOnly(r.collect:
                  case (oid, (_, sci)) => oid -> sci
               ))
        } yield m.view.mapValues(_.head._2).toMap).value

      override def resolve[A](
        observingModeName:   String,
        explicitAcquisition: Option[ExposureTimeMode],
        explicitScience:     NonEmptyList[(A, Option[ExposureTimeMode])],
        newRequirement:      Option[ExposureTimeMode],
        which:               List[Observation.Id],
        acquisitionDefault:  Wavelength => ExposureTimeMode
      )(using Transaction[F]): F[Result[Map[Observation.Id, (ExposureTimeMode, NonEmptyList[(A, ExposureTimeMode)])]]] =

        val science: F[Result[Map[Observation.Id, NonEmptyList[(A, ExposureTimeMode)]]]] =
          selectRequirement(which).map: curRequirements =>
            val sci =
              which
                .fproduct: oid =>
                  explicitScience.traverse: tup =>
                    tup.traverse: otm =>
                      otm orElse newRequirement orElse curRequirements.get(oid)
                .collect:
                  case (oid, Some(lst)) => oid -> lst
                .toMap

            val missing = which.toSet -- sci.keySet

            def error: Problem =
              val msg  = s"${observingModeName} requires a science exposure time mode."
              OdbError.InvalidArgument(msg.some).asProblem

            Result.fromOption(Option.when(missing.isEmpty)(sci), error)

        ResultT(science)
          .map: m =>
           // Add acquisition ETM.  When there are multiple science ETMs we
           // just pick the first for the `at`.
            m.fproductLeft: sci =>
              explicitAcquisition.getOrElse(acquisitionDefault(sci.head._2.at))
          .value

      override def insertResolvedScienceOnly[A](
        resolved: Map[Observation.Id, NonEmptyList[(A, ExposureTimeMode)]]
      )(using Transaction[F]): F[Map[Observation.Id, NonEmptyList[(A, ExposureTimeModeId)]]] =

        val groupedByMode: List[(ExposureTimeMode, List[(Observation.Id, A)])] =
          resolved
            .toList
            .flatMap: (oid, nel) =>
              nel.toList.map((a, mode) => (mode, (oid, a)))
            .groupMap(_._1)(_._2)  // Map[ExposureTimeMode, List[(Observation.Id, A)]]
            .toList

        groupedByMode
          .flatTraverse: (etm, lst) =>
            val (os, as) = lst.toList.unzip
            services
              .exposureTimeModeService
              .insertMany(os, ExposureTimeModeRole.Science, etm)
              .map: lst =>
                lst  // List[(Observation.Id, ExposureTimeModeId)]
                  .zip(as)
                  .map:
                    case ((o, eid), a) => (o, (a, eid))
                  .groupMap(_._1)(_._2)
                  .view
                  .mapValues(NonEmptyList.fromListUnsafe)
                  .toList
          .map(_.foldMap { case (oid, nel) => Map(oid -> nel) })

      override def insertResolvedAcquisitionAndScience[A](
        resolved:              Map[Observation.Id, (ExposureTimeMode, NonEmptyList[(A, ExposureTimeMode)])],
        acquisitionIsExplicit: Boolean
      )(using Transaction[F]): F[Map[Observation.Id, (ExposureTimeModeId, NonEmptyList[(A, ExposureTimeModeId)])]] =

        def insertAcquisition(
          etms: List[(Observation.Id, ExposureTimeMode)]
        ): F[Map[Observation.Id, ExposureTimeModeId]] =
          etms
            .groupMap(_._2)(_._1)
            .toList
            .flatTraverse: (etm, oids) =>
              services
                .exposureTimeModeService
                .insertMany(oids, ExposureTimeModeRole.Acquisition, etm, acquisitionIsExplicit)
                .map(_.toList)
            .map(_.toMap)

        val a = resolved.toList.map { case (oid, (acq, _)) => oid -> acq }
        val s = resolved.view.mapValues { case (_, sci) => sci }.toMap

        for
          aʹ <- insertAcquisition(a)
          sʹ <- insertResolvedScienceOnly(s)
        yield aʹ.map((oid, acqEtm) => oid -> (acqEtm, sʹ(oid)))

  object Statements:

    def select(
      oids:  List[Observation.Id],
      roles: List[ExposureTimeModeRole],
    ): AppliedFragment =
      sql"""
        SELECT
          c_observation_id,
          c_role,
          c_exposure_time_mode,
          c_signal_to_noise_at,
          c_signal_to_noise,
          c_exposure_time,
          c_exposure_count
        FROM t_exposure_time_mode
        WHERE c_observation_id IN ${observation_id.list(oids.length).values}
        AND c_role IN ${exposure_time_mode_role.list(roles.length).values}
      """.apply(oids.toList, roles)

    val Insert: Query[(Observation.Id, ExposureTimeModeRole, ExposureTimeMode), ExposureTimeModeId] =
      sql"""
        INSERT INTO t_exposure_time_mode (
          c_observation_id,
          c_role,
          c_exposure_time_mode,
          c_signal_to_noise,
          c_signal_to_noise_at,
          c_exposure_time,
          c_exposure_count
        )
        SELECT
          $observation_id,
          $exposure_time_mode_role,
          $exposure_time_mode_type,
          ${signal_to_noise.opt},
          $wavelength_pm,
          ${time_span.opt},
          ${int4_pos.opt}
        RETURNING
          c_exposure_time_mode_id
      """.query(exposure_time_mode_id)
         .contramap: (oid, role, etm) =>
           (
             oid,
             role,
             etm.modeType,
             etm.signalToNoise,
             etm.at,
             etm.exposureTime,
             etm.frameCount
           )

    def InsertMany(
      oids:       List[Observation.Id],
      role:       ExposureTimeModeRole,
      etm:        ExposureTimeMode,
      isExplicit: Boolean
    ): AppliedFragment =
      sql"""
        INSERT INTO t_exposure_time_mode (
          c_observation_id,
          c_role,
          c_exposure_time_mode,
          c_signal_to_noise,
          c_signal_to_noise_at,
          c_exposure_time,
          c_exposure_count,
          c_is_explicit
        )
        SELECT
          c_observation_id,
          $exposure_time_mode_role,
          $exposure_time_mode_type,
          ${signal_to_noise.opt},
          $wavelength_pm,
          ${time_span.opt},
          ${int4_pos.opt},
          $bool
        FROM unnest(ARRAY[${observation_id.list(oids.length)}]) AS c_observation_id
        RETURNING
          c_observation_id,
          c_exposure_time_mode_id
      """.apply(
            role,
            etm.modeType,
            etm.signalToNoise,
            etm.at,
            etm.exposureTime,
            etm.frameCount,
            isExplicit,
            oids
          )

    def delete(
      oids:  List[Observation.Id],
      roles: List[ExposureTimeModeRole]
    ): AppliedFragment =
      sql"""
        DELETE FROM t_exposure_time_mode
              WHERE c_observation_id IN ${observation_id.list(oids.length).values}
      """.apply(oids.toList) |+| (
        if roles.isEmpty then void""
        else sql"AND c_role IN ${exposure_time_mode_role.list(roles.length).values}".apply(roles)
      )

    val UpdateExposureTimeMode: Command[(ExposureTimeModeId, ExposureTimeMode)] =
      sql"""
        UPDATE t_exposure_time_mode
        SET c_exposure_time_mode = $exposure_time_mode_type,
            c_signal_to_noise    = ${signal_to_noise.opt},
            c_signal_to_noise_at = $wavelength_pm,
            c_exposure_time      = ${time_span.opt},
            c_exposure_count     = ${int4_pos.opt}
        WHERE
            c_exposure_time_mode_id = $exposure_time_mode_id
      """
        .command
        .contramap: (id, etm) =>
          (
            etm.modeType,
            etm.signalToNoise,
            etm.at,
            etm.exposureTime,
            etm.frameCount,
            id
          )

    private def whereRowsOf(oids: List[Observation.Id], role: ExposureTimeModeRole): AppliedFragment =
      sql"""
        c_observation_id IN ${observation_id.list(oids.length).values}
        AND c_role = $exposure_time_mode_role
      """.apply(oids, role)

    private def whereRow(eid: ExposureTimeModeId): AppliedFragment =
      sql"c_exposure_time_mode_id = $exposure_time_mode_id".apply(eid)

    private def setMode(update: ExposureTimeMode): AppliedFragment =
      sql"""
        c_exposure_time_mode = $exposure_time_mode_type,
        c_signal_to_noise    = ${signal_to_noise.opt},
        c_signal_to_noise_at = $wavelength_pm,
        c_exposure_time      = ${time_span.opt},
        c_exposure_count     = ${int4_pos.opt}
      """.apply(
        update.modeType,
        update.signalToNoise,
        update.at,
        update.exposureTime,
        update.frameCount
      )

    private def setExposure(update: ExposureTimeMode): AppliedFragment =
      sql"""
        c_exposure_time  = ${time_span.opt},
        c_exposure_count = ${int4_pos.opt}
      """.apply(update.exposureTime, update.frameCount)

    private def updateWhere(
      update:     ExposureTimeMode,
      isExplicit: Boolean,
      where:      AppliedFragment
    ): AppliedFragment =
      void"UPDATE t_exposure_time_mode SET " |+|
        setMode(update)                      |+|
        sql", c_is_explicit = $bool WHERE "(isExplicit) |+|
        where

    private def updateReferencedRows(
      set:       AppliedFragment,
      modeTable: String,
      idColumn:  String,
      oids:      NonEmptyList[Observation.Id]
    ): AppliedFragment =
      void"UPDATE t_exposure_time_mode e SET " |+|
        set                                    |+|
        sql"""
          FROM #$modeTable m
          WHERE m.c_observation_id = e.c_observation_id
            AND m.#$idColumn       = e.c_exposure_time_mode_id
            AND """(Void)                      |+|
        observationIdIn(oids, "e".some)

    def updateReferenced(
      modeTable: String,
      idColumn:  String,
      oids:      NonEmptyList[Observation.Id],
      update:    ExposureTimeMode
    ): AppliedFragment =
      updateReferencedRows(setMode(update), modeTable, idColumn, oids)

    def updateReferencedExposure(
      modeTable: String,
      idColumn:  String,
      oids:      NonEmptyList[Observation.Id],
      update:    ExposureTimeMode
    ): AppliedFragment =
      updateReferencedRows(setExposure(update), modeTable, idColumn, oids)

    def updateWherePresent(
      oids:       List[Observation.Id],
      role:       ExposureTimeModeRole,
      update:     ExposureTimeMode,
      isExplicit: Boolean
    ): AppliedFragment =
      updateWhere(update, isExplicit, whereRowsOf(oids, role))

    def setExplicit(eid: ExposureTimeModeId, update: ExposureTimeMode): AppliedFragment =
      updateWhere(update, true, whereRow(eid))

    def updateDerivedSignalToNoise(
      oids: List[Observation.Id],
      role: ExposureTimeModeRole,
      sn:   SignalToNoise
    ): AppliedFragment =
      sql"""
        UPDATE t_exposure_time_mode
           SET c_signal_to_noise = $signal_to_noise
         WHERE c_observation_id IN ${observation_id.list(oids.length).values}
           AND c_role = $exposure_time_mode_role
           AND NOT c_is_explicit
           AND c_signal_to_noise IS DISTINCT FROM $signal_to_noise
      """.apply(sn, oids, role, sn)

    // Flips a row to "derived".  A derived mode is always signal-to-noise (the
    // t_exposure_time_mode_derived_is_sn CHECK enforces it), so a time-and-count row is
    // converted and picks up the supplied default; a signal-to-noise row keeps its value
    // as a prior until the next ITC pass rewrites it, which avoids a visible jump.  The
    // wavelength is left alone in both cases.
    private def setDerivedWhere(
      defaultSignalToNoise: SignalToNoise,
      where:                AppliedFragment
    ): AppliedFragment =
      sql"""
        UPDATE t_exposure_time_mode
           SET c_is_explicit        = false,
               c_exposure_time_mode = 'signal_to_noise',
               c_signal_to_noise    = COALESCE(c_signal_to_noise, $signal_to_noise),
               c_exposure_time      = NULL,
               c_exposure_count     = NULL
         WHERE c_is_explicit AND
      """.apply(defaultSignalToNoise) |+| where

    def setDerived(
      oids:                 List[Observation.Id],
      role:                 ExposureTimeModeRole,
      defaultSignalToNoise: SignalToNoise
    ): AppliedFragment =
      setDerivedWhere(defaultSignalToNoise, whereRowsOf(oids, role))

    def setDerivedOne(
      eid:                  ExposureTimeModeId,
      defaultSignalToNoise: SignalToNoise
    ): AppliedFragment =
      setDerivedWhere(defaultSignalToNoise, whereRow(eid))

    def insertWhereNotPresent(
      oids:       List[Observation.Id],
      role:       ExposureTimeModeRole,
      update:     ExposureTimeMode,
      isExplicit: Boolean
    ): AppliedFragment =
      sql"""
        WITH obs_ids AS (
          SELECT
            c_observation_id
          FROM unnest(ARRAY[${observation_id.list(oids.length)}]) AS t(c_observation_id)
          WHERE NOT EXISTS (
            SELECT 1
            FROM t_exposure_time_mode e
            WHERE e.c_observation_id = t.c_observation_id
              AND e.c_role = $exposure_time_mode_role
          )
        )
        INSERT INTO t_exposure_time_mode (
          c_observation_id,
          c_role,
          c_exposure_time_mode,
          c_signal_to_noise,
          c_signal_to_noise_at,
          c_exposure_time,
          c_exposure_count,
          c_is_explicit
        )
        SELECT
          c_observation_id,
          $exposure_time_mode_role,
          $exposure_time_mode_type,
          ${signal_to_noise.opt},
          $wavelength_pm,
          ${time_span.opt},
          ${int4_pos.opt},
          $bool
        FROM
          obs_ids
      """.apply(
        oids,
        role,
        role,
        update.modeType,
        update.signalToNoise,
        update.at,
        update.exposureTime,
        update.frameCount,
        isExplicit
      )

    // (Original, New)
    val Clone: Query[(Observation.Id, Observation.Id), (ExposureTimeModeId, ExposureTimeModeId)] =
      sql"""
        SELECT
          e.old_exposure_time_mode_id,
          e.new_exposure_time_mode_id
        FROM clone_exposure_time_modes($observation_id, $observation_id) AS e
      """.query(exposure_time_mode_id *: exposure_time_mode_id)
