// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.data.NonEmptyList
import cats.effect.Concurrent
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import grackle.Result
import grackle.ResultT
import grackle.syntax.*
import lucuma.core.enums.Flamingos2Decker
import lucuma.core.enums.Flamingos2ReadoutMode
import lucuma.core.enums.ImagingVariantType
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.WavelengthOrder
import lucuma.core.math.Offset
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.Observation
import lucuma.odb.data.ExposureTimeModeId
import lucuma.odb.data.Nullable
import lucuma.odb.data.ObservingModeRowVersion
import lucuma.odb.graphql.input.Flamingos2ImagingFilterInput
import lucuma.odb.graphql.input.Flamingos2ImagingInput
import lucuma.odb.graphql.input.ImagingVariantInput
import lucuma.odb.graphql.input.TelescopeConfigGeneratorInput
import lucuma.odb.sequence.data.TelescopeConfigGenerator
import lucuma.odb.sequence.flamingos2.imaging.Config
import lucuma.odb.sequence.flamingos2.imaging.Filter
import lucuma.odb.sequence.imaging.Variant
import lucuma.odb.util.Codecs.*
import lucuma.odb.util.Flamingos2Codecs.*
import monocle.Optional
import skunk.*
import skunk.implicits.*

import Services.Syntax.*

sealed trait Flamingos2ImagingService[F[_]]:

  def select(
    which: List[Observation.Id]
  ): F[Map[Observation.Id, Config]]

  def insert(
    input:  Flamingos2ImagingInput.Create,
    reqEtm: Option[ExposureTimeMode],
    which:  List[Observation.Id]
  )(using Transaction[F]): F[Result[Unit]]

  def update(
    SET:   Flamingos2ImagingInput.Edit,
    which: List[Observation.Id]
  )(using Transaction[F]): F[Result[Unit]]

  def delete(
    which: List[Observation.Id]
  )(using Transaction[F]): F[Unit]

  def clone(
    observationId:    Observation.Id,
    newObservationId: Observation.Id,
    etms:             List[(ExposureTimeModeId, ExposureTimeModeId)]
  )(using Transaction[F]): F[Unit]

object Flamingos2ImagingService:

  private val ModeTableName   = "t_flamingos_2_imaging"
  private val FilterTableName = "t_flamingos_2_imaging_filter"

  def instantiate[F[_]: Concurrent](using Services[F]): Flamingos2ImagingService[F] =
    new Flamingos2ImagingService[F]:

      override def select(
        which: List[Observation.Id]
      ): F[Map[Observation.Id, Config]] =
        NonEmptyList
          .fromList(which)
          .fold(Map.empty[Observation.Id, Config].pure[F]): oids =>

            val precursorMap: F[Map[Observation.Id, (NonEmptyList[Filter], Variant.Fields, Statements.ReadFields)]] =
              val af = Statements.select(oids)
              session
                .prepareR(af.fragment.query(observation_id *: Statements.configFields))
                .use: pq =>
                  pq.stream(af.argument, chunkSize = 1024)
                    .compile
                    .toList
                    .map: rows =>
                      // One row per filter, ordered by filter.  `groupBy` preserves
                      // that order within each group.
                      rows
                        .groupBy(_._1)
                        .flatMap: (oid, group) =>
                          NonEmptyList.fromList(group.map(_._2)).map: fs =>
                            oid -> (fs, group.head._3, group.head._4)
                        .toMap

            for
              c <- precursorMap
              o <- services.telescopeConfigGeneratorService.select(oids, OffsetPurpose.Object)
              s <- services.telescopeConfigGeneratorService.select(oids, OffsetPurpose.Sky)
            yield c.view.map { case (oid, (fs, vf, rf)) =>
              val og = o.getOrElse(oid, TelescopeConfigGenerator.NoGenerator)
              val sg = s.getOrElse(oid, TelescopeConfigGenerator.NoGenerator)
              oid -> Config(
                vf.toVariant(og, sg),
                fs,
                rf.defaultDecker,
                rf.explicitDecker,
                rf.defaultReadoutMode,
                rf.explicitReadoutMode
              )
            }.toMap

      private def stripAcquisition[E](
        m: Map[Observation.Id, (E, NonEmptyList[(Flamingos2ImagingFilterInput, E)])]
      ): Map[Observation.Id, NonEmptyList[(Flamingos2ImagingFilterInput, E)]] =
        m.view.mapValues(_._2).toMap

      // Drops the explicit read mode and reads of any filter whose resolved
      // exposure time mode is signal-to-noise, where neither applies.
      private def forResolvedExposureTimeModes(
        r: Map[Observation.Id, (ExposureTimeMode, NonEmptyList[(Flamingos2ImagingFilterInput, ExposureTimeMode)])]
      ): Map[Observation.Id, (ExposureTimeMode, NonEmptyList[(Flamingos2ImagingFilterInput, ExposureTimeMode)])] =
        r.view.mapValues: (acq, sci) =>
          (acq, sci.map((f, etm) => (f.forResolvedExposureTimeMode(etm), etm)))
        .toMap

      private def insertFilters(
        etms:    Map[Observation.Id, NonEmptyList[(Flamingos2ImagingFilterInput, ExposureTimeModeId)]],
        version: ObservingModeRowVersion
      ): F[Unit] =
        NonEmptyList
          .fromList:
            etms.toList.flatMap: (oid, fs) =>
              fs.toList.map: (filter, eid) =>
                (oid, filter, eid)
          .traverse_ : rs =>
            session.exec(Statements.insertFilters(rs, version))

      override def insert(
        input:  Flamingos2ImagingInput.Create,
        reqEtm: Option[ExposureTimeMode],
        which:  List[Observation.Id]
      )(using Transaction[F]): F[Result[Unit]] =

        def offsetInput(
          in: Optional[ImagingVariantInput, Nullable[TelescopeConfigGeneratorInput]]
        ): TelescopeConfigGeneratorInput =
          in.getOption(input.variant).flatMap(_.toOption).getOrElse(TelescopeConfigGeneratorInput.NoGeneratorInput)

        val offsets    = offsetInput(ImagingVariantInput.offsets)
        val skyOffsets = offsetInput(ImagingVariantInput.skyOffsets)

        NonEmptyList
          .fromList(which)
          .fold(ResultT.unit[F]): oids =>
            for
              _   <- ResultT.liftF(session.exec(Statements.insert(input, oids)))

              // Resolve the etms for acquisition and science
              r   <- ResultT(services.exposureTimeModeService.resolve("Flamingos2 Imaging", none, input.filters.map(f => (f, f.exposureTimeMode)), reqEtm, which)).map(forResolvedExposureTimeModes)

              ids <- ResultT.liftF(services.exposureTimeModeService.insertResolvedAcquisitionAndScience(r))
              ini  = stripAcquisition(ids)
              _   <- ResultT.liftF(insertFilters(ini, ObservingModeRowVersion.Initial))

              // Insert the science filters
              cur <- ResultT.liftF(services.exposureTimeModeService.insertResolvedScienceOnly(stripAcquisition(r)))
              _   <- ResultT.liftF(insertFilters(cur, ObservingModeRowVersion.Current))

              // Insert the offset generators
              _   <- ResultT.liftF(services.telescopeConfigGeneratorService.insert(oids, offsets, OffsetPurpose.Object))
              _   <- ResultT.liftF(services.telescopeConfigGeneratorService.insert(oids, skyOffsets, OffsetPurpose.Sky))
              _   <- ResultT.liftF(services.telescopeConfigGeneratorService.syncSkyBracket(oids))
            yield ()
          .value

      override def delete(
        which: List[Observation.Id]
      )(using Transaction[F]): F[Unit] =
        session.exec(Statements.delete(which))

      override def update(
        SET:   Flamingos2ImagingInput.Edit,
        which: List[Observation.Id]
      )(using Transaction[F]): F[Result[Unit]] =
        NonEmptyList.fromList(which).fold(().success.pure): oids =>

          val modeUpdates =
            NonEmptyList
              .fromList(
                Statements.commonUpdates(SET) ++
                SET.variant.toList.flatMap(ImagingStatements.variantUpdates)
              )
              .traverse_ : us =>
                session.exec:
                  sql"UPDATE #${Flamingos2ImagingService.ModeTableName} SET "(Void) |+|
                    us.intercalate(void", ")                                       |+|
                    void" WHERE "                                                  |+|
                    observationIdIn(oids)

          // Replace the current filters and their ETMs
          val filterUpdates =
            SET.filters.fold(ResultT.unit): fs =>
              for
                _   <- ResultT.liftF(session.exec(ImagingStatements.deleteCurrentFiltersAndEtms(Flamingos2ImagingService.FilterTableName, oids)))
                // Insert the acquisition and science filters (current / mutable version)
                r   <- ResultT(services.exposureTimeModeService.resolve("Flamingos2 Imaging", none, fs.map(f => (f, f.exposureTimeMode)), none, which)).map(forResolvedExposureTimeModes)
                ids <- ResultT.liftF(services.exposureTimeModeService.insertResolvedAcquisitionAndScience(r))
                cur  = stripAcquisition(ids)
                _   <- ResultT.liftF(insertFilters(cur, ObservingModeRowVersion.Current))
              yield ()

          def updateOffsetForRole(
            input:   Nullable[TelescopeConfigGeneratorInput],
            variant: ImagingVariantType,
            role:    OffsetPurpose
          ): F[Unit] =
            input.toOptionOption.fold(
              // the offset generator field was Absent, which means we should
              // default it to no generator when switching variants.
              services.telescopeConfigGeneratorService.resetWhenVariantNotMatching(
                oids,
                Flamingos2ImagingService.ModeTableName,
                variant,
                role
              )
            ): in =>
              services.telescopeConfigGeneratorService.replace(oids, in, role)

          val offsetUpdates =
            SET.variant.fold(().pure[F]): v =>
              val (o, s) = v match
                case ImagingVariantInput.Grouped(_, offsets, _, skyOffsets, _)  => (offsets, skyOffsets)
                case ImagingVariantInput.Interleaved(offsets, _, skyOffsets, _) => (offsets, skyOffsets)
                case _                                                       => (Nullable.Null, Nullable.Null)
              updateOffsetForRole(o, v.variantType, OffsetPurpose.Object) *>
              updateOffsetForRole(s, v.variantType, OffsetPurpose.Sky)

          (for
            _ <- ResultT.liftF(offsetUpdates)
            _ <- ResultT.liftF(modeUpdates)
            _ <- ResultT.liftF(services.telescopeConfigGeneratorService.syncSkyBracket(oids))
            _ <- filterUpdates
          yield ()).value

      override def clone(
        observationId:    Observation.Id,
        newObservationId: Observation.Id,
        etms:             List[(ExposureTimeModeId, ExposureTimeModeId)]
      )(using Transaction[F]): F[Unit] =
        session.exec(Statements.clone(observationId, newObservationId))                                                             *>
          session.exec(
            Statements.cloneFiltersAndEtms(observationId, newObservationId, etms))                                             *>
          services.telescopeConfigGeneratorService.clone(observationId, newObservationId)

  object Statements:

    // F2 imaging properties including overrides
    case class ReadFields(
      defaultDecker:       Flamingos2Decker,
      explicitDecker:      Option[Flamingos2Decker],
      defaultReadoutMode:  Flamingos2ReadoutMode,
      explicitReadoutMode: Option[Flamingos2ReadoutMode]
    )

    val readFields: Decoder[ReadFields] =
      (flamingos_2_decker           *:
       flamingos_2_decker.opt       *:
       flamingos_2_readout_mode     *:
       flamingos_2_readout_mode.opt
      ).to[ReadFields]

    /**
     * Decodes one (observation, filter) row.  `select` groups the rows per
     * observation to recover the full filter list.
     */
    val configFields: Decoder[(Filter, Variant.Fields, ReadFields)] =
      (flamingos_2_filter                           *: // c_filter
       exposure_time_mode                           *: // the filter's science ETM
       flamingos_2_read_mode.opt                    *: // c_read_mode
       flamingos_2_reads.opt                        *: // c_reads
       GmosImagingService.Statements.variant_fields *:
       readFields
      ).map: (filter, etm, readMode, reads, variantFields, rf) =>
        (Filter(filter, etm, readMode, reads), variantFields, rf)

    def select(
      oids: NonEmptyList[Observation.Id]
    ): AppliedFragment =
      sql"""
        SELECT
          v.c_observation_id,
          f.c_filter,
          e.c_exposure_time_mode,
          e.c_signal_to_noise_at,
          e.c_signal_to_noise,
          e.c_exposure_time,
          e.c_exposure_count,
          f.c_read_mode,
          f.c_reads,
          #${ImagingStatements.variantColumns("v.")},
          v.c_decker_default,
          v.c_decker,
          v.c_readout_mode_default,
          v.c_readout_mode
        FROM v_flamingos_2_imaging v
        JOIN #${Flamingos2ImagingService.FilterTableName} f
          ON f.c_observation_id = v.c_observation_id AND f.c_version = 'current'
        JOIN t_exposure_time_mode e
          ON e.c_exposure_time_mode_id = f.c_exposure_time_mode_id
        WHERE """(Void) |+| observationIdIn(oids, "v".some) |+|
      void" ORDER BY v.c_observation_id, f.c_filter"

    def insert(
      input: Flamingos2ImagingInput.Create,
      which: NonEmptyList[Observation.Id]
    ): AppliedFragment =
      val modeEntries =
        which.map: oid =>
          sql"""(
            $observation_id,
            (SELECT c_program_id FROM t_observation WHERE c_observation_id = $observation_id),
            ${flamingos_2_decker.opt},
            ${flamingos_2_readout_mode.opt},
            $imaging_variant,
            $wavelength_order,
            $int4_nonneg,
            $int4_pos,
            $offset,
            $offset,
            $offset,
            $offset
          )"""(
            oid,
            oid,
            input.explicitDecker,
            input.explicitReadoutMode,
            input.variant.variantType,
            ImagingVariantInput.order.getOption(input.variant).flatten.getOrElse(WavelengthOrder.Increasing),
            ImagingVariantInput.skyCount.getOption(input.variant).flatten.getOrElse(NonNegInt.MinValue),
            ImagingVariantInput.exposuresPerOffset.getOption(input.variant).flatten.getOrElse(PosInt.MinValue),
            ImagingVariantInput.preImaging.getOption(input.variant).flatMap(_.offset1).getOrElse(Offset.Zero),
            ImagingVariantInput.preImaging.getOption(input.variant).flatMap(_.offset2).getOrElse(Offset.Zero),
            ImagingVariantInput.preImaging.getOption(input.variant).flatMap(_.offset3).getOrElse(Offset.Zero),
            ImagingVariantInput.preImaging.getOption(input.variant).flatMap(_.offset4).getOrElse(Offset.Zero)
          )

      sql"""
        INSERT INTO #${Flamingos2ImagingService.ModeTableName} (
          c_observation_id,
          c_program_id,
          c_decker,
          c_readout_mode,
          #${ImagingStatements.variantColumns()}
        ) VALUES
      """(Void) |+| modeEntries.intercalate(void", ")

    def delete(
      which: List[Observation.Id]
    ): AppliedFragment =
      sql"""
        DELETE FROM #${Flamingos2ImagingService.ModeTableName}
        WHERE c_observation_id IN (
      """(Void) |+| which.map(sql"$observation_id").intercalate(void",") |+|
      void""")"""

    def commonUpdates(
      input: Flamingos2ImagingInput.Edit
    ): List[AppliedFragment] =
      val upDecker      = sql"c_decker       = ${flamingos_2_decker.opt}"
      val upReadoutMode = sql"c_readout_mode = ${flamingos_2_readout_mode.opt}"
      List(
        input.explicitDecker.toOptionOption.map(upDecker),
        input.explicitReadoutMode.toOptionOption.map(upReadoutMode)
      ).flatten

    def clone(
      originalId: Observation.Id,
      newId:      Observation.Id
    ): AppliedFragment =
      sql"""
        INSERT INTO #${Flamingos2ImagingService.ModeTableName} (
          c_observation_id,
          c_program_id,
          c_decker,
          c_readout_mode,
          #${ImagingStatements.variantColumns()}
        )
        SELECT
          $observation_id,
          (SELECT c_program_id FROM t_observation WHERE c_observation_id = $observation_id),
          c_decker,
          c_readout_mode,
          #${ImagingStatements.variantColumns()}
        FROM #${Flamingos2ImagingService.ModeTableName}
        WHERE c_observation_id = $observation_id
      """.apply(newId, newId, originalId)

    /**
     * Inserts the filter rows for one row version.  Unlike the other imaging
     * modes, Flamingos 2 carries a read mode and reads per filter, so this
     * doesn't use the shared `ImagingStatements.insertFilters`.
     */
    def insertFilters(
      rows:    NonEmptyList[(Observation.Id, Flamingos2ImagingFilterInput, ExposureTimeModeId)],
      version: ObservingModeRowVersion
    ): AppliedFragment =
      val insertInto: AppliedFragment =
        void"""
          INSERT INTO t_flamingos_2_imaging_filter (
            c_observation_id,
            c_filter,
            c_version,
            c_read_mode,
            c_reads,
            c_exposure_time_mode_id
          ) VALUES
        """

      val values =
        rows.map: (oid, f, eid) =>
          sql"($observation_id, $flamingos_2_filter, $observing_mode_row_version, ${flamingos_2_read_mode.opt}, ${flamingos_2_reads.opt}, $exposure_time_mode_id)"(
            oid, f.filter, version, f.explicitReadMode, f.explicitReads, eid
          )

      insertInto |+| values.intercalate(void", ")

    /**
     * Copies the filter rows to a cloned observation, remapping each to its
     * cloned exposure time mode row.  Carries the read mode and reads that the
     * shared `ImagingStatements.cloneFiltersAndEtms` doesn't know about.
     */
    def cloneFiltersAndEtms(
      originalId: Observation.Id,
      newId:      Observation.Id,
      etms:       List[(ExposureTimeModeId, ExposureTimeModeId)]
    ): AppliedFragment =
      sql"""
        WITH etm_map AS (
          SELECT
            old_exposure_time_mode_id,
            new_exposure_time_mode_id
          FROM
            unnest(
              ARRAY[${exposure_time_mode_id.list(etms.length)}],
              ARRAY[${exposure_time_mode_id.list(etms.length)}]
            ) AS map(old_exposure_time_mode_id, new_exposure_time_mode_id)
        )
        INSERT INTO t_flamingos_2_imaging_filter (
          c_observation_id,
          c_exposure_time_mode_id,
          c_filter,
          c_version,
          c_read_mode,
          c_reads,
          c_role
        )
        SELECT
          $observation_id,
          e.new_exposure_time_mode_id,
          f.c_filter,
          f.c_version,
          f.c_read_mode,
          f.c_reads,
          f.c_role
        FROM t_flamingos_2_imaging_filter f
        JOIN etm_map e ON f.c_exposure_time_mode_id = e.old_exposure_time_mode_id
        WHERE f.c_observation_id = $observation_id
      """.apply(etms.map(_._1), etms.map(_._2), newId, originalId)
