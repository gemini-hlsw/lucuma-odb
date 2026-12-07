// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

// Copyright (c) 2016-2023 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.effect.Concurrent
import cats.syntax.applicative.*
import cats.syntax.eq.*
import cats.syntax.flatMap.*
import cats.syntax.foldable.*
import cats.syntax.functor.*
import cats.syntax.option.*
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.ImagingVariantType
import lucuma.core.enums.MosPreImaging
import lucuma.core.enums.ObservingModeType
import lucuma.core.model.Observation
import lucuma.core.model.sequence.Step
import lucuma.core.model.sequence.gmos.DynamicConfig
import lucuma.core.model.sequence.gmos.GmosNodAndShuffle
import lucuma.core.model.sequence.gmos.StaticConfig
import lucuma.odb.sequence.gmos.InitialConfigs
import lucuma.odb.sequence.gmos.longslit.LongSlit
import lucuma.odb.util.Codecs.*
import lucuma.odb.util.GmosCodecs.*
import skunk.*
import skunk.codec.numeric.int8
import skunk.implicits.*

import Services.Syntax.*

trait GmosSequenceService[F[_]]:

  def insertGmosNorthDynamic(
    stepId:  Step.Id,
    dynamic: DynamicConfig.GmosNorth
  )(using Transaction[F], Services.ServiceAccess): F[Unit]

  def selectGmosNorthStatic(
    observationId: Observation.Id
  )(using Transaction[F]): F[Option[StaticConfig.GmosNorth]]

  def selectGmosNorthStaticOrDefault(
    observationId: Observation.Id
  )(using Transaction[F]): F[Option[StaticConfig.GmosNorth]]

  /**
   * Selects the dynamic configuration corresponding to the given step.
   */
  def selectGmosNorthDynamicForStep(
    stepId: Step.Id
  )(using Transaction[F]): F[Option[DynamicConfig.GmosNorth]]

  def insertGmosNorthStatic(
    observationId: Observation.Id,
    static:        StaticConfig.GmosNorth
  )(using Transaction[F], Services.ServiceAccess): F[Option[Long]]

  def insertGmosSouthDynamic(
    stepId:  Step.Id,
    dynamic: DynamicConfig.GmosSouth
  )(using Transaction[F], Services.ServiceAccess): F[Unit]

  def selectGmosSouthStatic(
    observationId: Observation.Id
  )(using Transaction[F]): F[Option[StaticConfig.GmosSouth]]

  def selectGmosSouthStaticOrDefault(
    observationId: Observation.Id
  )(using Transaction[F]): F[Option[StaticConfig.GmosSouth]]

  /**
   * Selects the dynamic configuration corresponding to the given step.
   */
  def selectGmosSouthDynamicForStep(
    stepId: Step.Id
  )(using Transaction[F]): F[Option[DynamicConfig.GmosSouth]]

  def insertGmosSouthStatic(
    observationId: Observation.Id,
    static:        StaticConfig.GmosSouth
  )(using Transaction[F], Services.ServiceAccess): F[Option[Long]]

object GmosSequenceService:

  // Extract the mos-preimaging setting from the imaging variant
  private def mosPreImaging(v: Option[ImagingVariantType]): MosPreImaging =
    v.filter(_ === ImagingVariantType.PreImaging)
     .as(MosPreImaging.IsMosPreImaging)
     .getOrElse(MosPreImaging.IsNotMosPreImaging)

  def instantiate[F[_]: Concurrent](using Services[F]): GmosSequenceService[F] =

    new GmosSequenceService[F]:

      // The nod & shuffle row is stored only when the static config is: an
      // existing static config is left as it is.
      private def insertStatic[A](
        site:          String,
        insert:        Query[(Observation.Id, A), Long],
        observationId: Observation.Id,
        static:        A,
        nodAndShuffle: Option[GmosNodAndShuffle]
      ): F[Option[Long]] =
        session
          .option(insert)(observationId, static)
          .flatTap:
            _.traverse_ : staticId =>
              nodAndShuffle.traverse_ : ns =>
                session.execute(Statements.insertNodAndShuffle(site))(ns, staticId)

      override def insertGmosNorthDynamic(
        stepId:  Step.Id,
        dynamic: DynamicConfig.GmosNorth
      )(using Transaction[F], Services.ServiceAccess): F[Unit] =
        session.execute(Statements.InsertGmosNorthDynamic)(stepId, dynamic).void

      override def selectGmosNorthStatic(
        observationId: Observation.Id
      )(using Transaction[F]): F[Option[StaticConfig.GmosNorth]] =
        session.option(Statements.SelectGmosNorthStatic)(observationId)

      private def defaultGmosNorthStatic(
        observationId: Observation.Id
      ): F[Option[StaticConfig.GmosNorth]] =
        // Only the long slit sequence nods and shuffles so far.
        def toStatic(
          mode:          ObservingModeType,
          variant:       Option[ImagingVariantType],
          nodAndShuffle: Option[GmosNodAndShuffle]
        ): Option[StaticConfig.GmosNorth] =
          mode match
            case ObservingModeType.GmosNorthLongSlit =>
              InitialConfigs.GmosNorthStatic.copy(nodAndShuffle = nodAndShuffle).some
            case ObservingModeType.GmosNorthImaging  =>
              InitialConfigs.GmosNorthStatic.copy(mosPreImaging = mosPreImaging(variant)).some
            case ObservingModeType.GmosNorthMos      |
                 ObservingModeType.GmosNorthIfu      =>
              InitialConfigs.GmosNorthStatic.some
            case _                                   =>
              none

        // The option's defaults depend on the rest of the mode's configuration.
        // Long slit values always resolve; a mode whose values may not has no
        // default static config until they do.
        def nodAndShuffle(role: Option[CalibrationRole]): F[Option[GmosNodAndShuffle]] =
          gmosLongSlitService.selectNorth(List(observationId)).map:
            _.get(observationId)
             .flatMap(LongSlit.gmosNorthStatic(_, role).toOption)
             .flatMap(_.nodAndShuffle)

        for
          params <- session.option(Statements.selectStaticParams("north"))(observationId)
          ns     <- params.fold(none[GmosNodAndShuffle].pure[F]): (mode, _, role) =>
                      if mode === ObservingModeType.GmosNorthLongSlit then nodAndShuffle(role) else none[GmosNodAndShuffle].pure[F]
        yield params.flatMap((mode, variant, _) => toStatic(mode, variant, ns))

      override def selectGmosNorthStaticOrDefault(
        observationId: Observation.Id
      )(using Transaction[F]): F[Option[StaticConfig.GmosNorth]] =
        for
          s0 <- selectGmosNorthStatic(observationId)
          s1 <- s0.fold(defaultGmosNorthStatic(observationId))(_.some.pure[F])
        yield s1

      override def selectGmosNorthDynamicForStep(
        stepId: Step.Id
      )(using Transaction[F]): F[Option[DynamicConfig.GmosNorth]] =
        session.option(Statements.SelectGmosNorthDynamicForStep)(stepId)

      override def insertGmosNorthStatic(
        observationId: Observation.Id,
        static:        StaticConfig.GmosNorth
      )(using Transaction[F], Services.ServiceAccess): F[Option[Long]] =
        insertStatic("north", Statements.InsertGmosNorthStatic, observationId, static, static.nodAndShuffle)

      override def insertGmosSouthDynamic(
        stepId:  Step.Id,
        dynamic: DynamicConfig.GmosSouth
      )(using Transaction[F], Services.ServiceAccess): F[Unit] =
        session.execute(Statements.InsertGmosSouthDynamic)(stepId, dynamic).void

      override def selectGmosSouthStatic(
        observationId: Observation.Id
      )(using Transaction[F]): F[Option[StaticConfig.GmosSouth]] =
        session.option(Statements.SelectGmosSouthStatic)(observationId)

      private def defaultGmosSouthStatic(
        observationId: Observation.Id
      ): F[Option[StaticConfig.GmosSouth]] =
        // Only the long slit sequence nods and shuffles so far.
        def toStatic(
          mode:          ObservingModeType,
          variant:       Option[ImagingVariantType],
          nodAndShuffle: Option[GmosNodAndShuffle]
        ): Option[StaticConfig.GmosSouth] =
          mode match
            case ObservingModeType.GmosSouthLongSlit =>
              InitialConfigs.GmosSouthStatic.copy(nodAndShuffle = nodAndShuffle).some
            case ObservingModeType.GmosSouthImaging  =>
              InitialConfigs.GmosSouthStatic.copy(mosPreImaging = mosPreImaging(variant)).some
            case ObservingModeType.GmosSouthMos      |
                 ObservingModeType.GmosSouthIfu      =>
              InitialConfigs.GmosSouthStatic.some
            case _                                   =>
              none

        // The option's defaults depend on the rest of the mode's configuration.
        // Long slit values always resolve; a mode whose values may not has no
        // default static config until they do.
        def nodAndShuffle(role: Option[CalibrationRole]): F[Option[GmosNodAndShuffle]] =
          gmosLongSlitService.selectSouth(List(observationId)).map:
            _.get(observationId)
             .flatMap(LongSlit.gmosSouthStatic(_, role).toOption)
             .flatMap(_.nodAndShuffle)

        for
          params <- session.option(Statements.selectStaticParams("south"))(observationId)
          ns     <- params.fold(none[GmosNodAndShuffle].pure[F]): (mode, _, role) =>
                      if mode === ObservingModeType.GmosSouthLongSlit then nodAndShuffle(role) else none[GmosNodAndShuffle].pure[F]
        yield params.flatMap((mode, variant, _) => toStatic(mode, variant, ns))

      override def selectGmosSouthStaticOrDefault(
        observationId: Observation.Id
      )(using Transaction[F]): F[Option[StaticConfig.GmosSouth]] =
        for
          s0 <- selectGmosSouthStatic(observationId)
          s1 <- s0.fold(defaultGmosSouthStatic(observationId))(_.some.pure[F])
        yield s1

      override def selectGmosSouthDynamicForStep(
        stepId: Step.Id
      )(using Transaction[F]): F[Option[DynamicConfig.GmosSouth]] =
        session.option(Statements.SelectGmosSouthDynamicForStep)(stepId)

      override def insertGmosSouthStatic(
        observationId: Observation.Id,
        static:        StaticConfig.GmosSouth
      )(using Transaction[F], Services.ServiceAccess): F[Option[Long]] =
        insertStatic("south", Statements.InsertGmosSouthStatic, observationId, static, static.nodAndShuffle)

  object Statements:

    val GmosDynamicColumns: List[String] =
      List(
        "c_exposure_time",
        "c_xbin",
        "c_ybin",
        "c_amp_count",
        "c_amp_gain",
        "c_amp_read_mode",
        "c_dtax",
        "c_roi",
        "c_grating_disperser",
        "c_grating_order",
        "c_grating_wavelength",
        "c_filter",
        "c_fpu_custom_mask_attachment_id",
        "c_fpu_custom_mask_slit_width",
        "c_fpu_builtin"
      )

    private def insertGmosDynamic(site: String): Fragment[Void]  =
      sql"""
        INSERT INTO t_gmos_#${site}_dynamic (
          c_step_id,
          #${encodeColumns(none, GmosDynamicColumns)}
        )
      """

    val InsertGmosNorthDynamic: Command[(Step.Id, DynamicConfig.GmosNorth)] =
      (insertGmosDynamic("north") ~> sql"SELECT $step_id, $gmos_north_dynamic").command

    val InsertGmosSouthDynamic: Command[(Step.Id, DynamicConfig.GmosSouth)] =
      (insertGmosDynamic("south") ~> sql"SELECT $step_id, $gmos_south_dynamic").command

    def insertNorthDynamics(rows: List[(Step.Id, DynamicConfig.GmosNorth)]): Command[rows.type] =
      val enc = (step_id *: gmos_north_dynamic).values.list(rows)
      (insertGmosDynamic("north") ~> sql"VALUES $enc").command

    def insertSouthDynamics(rows: List[(Step.Id, DynamicConfig.GmosSouth)]): Command[rows.type] =
      val enc = (step_id *: gmos_south_dynamic).values.list(rows)
      (insertGmosDynamic("south") ~> sql"VALUES $enc").command

    private def selectGmosDynamicStep[A](site: String, decoderA: Decoder[A]): Query[Step.Id, A] =
      sql"""
        SELECT
          #${encodeColumns(none, GmosDynamicColumns)}
        FROM t_gmos_#${site}_dynamic
        WHERE c_step_id = $step_id
      """.query(decoderA)

    val SelectGmosNorthDynamicForStep: Query[Step.Id, DynamicConfig.GmosNorth] =
      selectGmosDynamicStep("north", gmos_north_dynamic)

    val SelectGmosSouthDynamicForStep: Query[Step.Id, DynamicConfig.GmosSouth] =
      selectGmosDynamicStep("south", gmos_south_dynamic)

    private val GmosStaticColumns: List[String] =
      List(
        "c_detector",
        "c_mos_pre_imaging",
        "c_stage_mode"
      )

    private val GmosNodAndShuffleColumns: List[String] =
      List(
        "c_a_offset_p",
        "c_a_offset_q",
        "c_a_guide_state",
        "c_a_offset_purpose",
        "c_b_offset_p",
        "c_b_offset_q",
        "c_b_guide_state",
        "c_b_offset_purpose",
        "c_use_electronic_offsetting",
        "c_shuffle_offset",
        "c_shuffle_cycles"
      )

    def selectStatic[A](site: String, decoderA: Decoder[A]): Query[Observation.Id, A] =
      sql"""
        SELECT
          #${encodeColumns("s".some, GmosStaticColumns)},
          #${encodeColumns("n".some, GmosNodAndShuffleColumns)}
        FROM t_gmos_#${site}_static s
        LEFT JOIN t_gmos_nod_and_shuffle n ON n.c_gmos_nod_and_shuffle_id = s.c_nod_and_shuffle
        WHERE s.c_observation_id = $observation_id
      """.query(decoderA)

    val SelectGmosNorthStatic: Query[Observation.Id, StaticConfig.GmosNorth] =
      selectStatic("north", gmos_north_static)

    val SelectGmosSouthStatic: Query[Observation.Id, StaticConfig.GmosSouth] =
      selectStatic("south", gmos_south_static)

    def selectStaticParams(site: String): Query[Observation.Id, (ObservingModeType, Option[ImagingVariantType], Option[CalibrationRole])] =
      sql"""
        SELECT o.c_observing_mode_type,
               i.c_variant,
               o.c_calibration_role
          FROM t_observation o
          LEFT JOIN t_gmos_#${site}_imaging i ON i.c_observation_id = o.c_observation_id
         WHERE o.c_observation_id = $observation_id
           AND o.c_observing_mode_type IS NOT NULL
      """.query(observing_mode_type *: imaging_variant.opt *: calibration_role.opt)

    def insertStatic[A](site: String, encoderA: Encoder[A]): Query[(Observation.Id, A), Long] =
      sql"""
        INSERT INTO t_gmos_#${site}_static (
          c_observation_id,
          #${encodeColumns(none, GmosStaticColumns)}
        ) SELECT
          $observation_id,
          $encoderA
        ON CONFLICT DO NOTHING
        RETURNING c_static_id
      """.query(int8)

    val InsertGmosNorthStatic: Query[(Observation.Id, StaticConfig.GmosNorth), Long] =
      insertStatic("north", gmos_north_static_columns)

    val InsertGmosSouthStatic: Query[(Observation.Id, StaticConfig.GmosSouth), Long] =
      insertStatic("south", gmos_south_static_columns)

    def insertNodAndShuffle(site: String): Command[(GmosNodAndShuffle, Long)] =
      sql"""
        WITH n AS (
          INSERT INTO t_gmos_nod_and_shuffle (
            #${encodeColumns(none, GmosNodAndShuffleColumns)}
          ) VALUES (
            $gmos_nod_and_shuffle
          )
          RETURNING c_gmos_nod_and_shuffle_id
        )
        UPDATE t_gmos_#${site}_static
           SET c_nod_and_shuffle = (SELECT c_gmos_nod_and_shuffle_id FROM n)
         WHERE c_static_id = $int8
      """.command
