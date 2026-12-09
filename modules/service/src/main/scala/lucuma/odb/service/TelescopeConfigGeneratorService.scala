// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.data.NonEmptyList
import cats.effect.Concurrent
import cats.syntax.apply.*
import cats.syntax.either.*
import cats.syntax.flatMap.*
import cats.syntax.foldable.*
import cats.syntax.functor.*
import lucuma.core.enums.FixedGridShape
import lucuma.core.enums.ImagingVariantType
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.enums.TelescopeConfigGeneratorType
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.model.Observation
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.odb.graphql.input.TelescopeConfigGeneratorInput
import lucuma.odb.sequence.data.TelescopeConfigGenerator
import lucuma.odb.util.Codecs.angle_µas
import lucuma.odb.util.Codecs.fixed_grid_shape
import lucuma.odb.util.Codecs.guide_state
import lucuma.odb.util.Codecs.imaging_variant
import lucuma.odb.util.Codecs.observation_id
import lucuma.odb.util.Codecs.offset
import lucuma.odb.util.Codecs.offset_purpose
import lucuma.odb.util.Codecs.telescope_config
import lucuma.odb.util.Codecs.telescope_config_generator_type
import skunk.*
import skunk.codec.numeric.int4
import skunk.codec.numeric.int8
import skunk.implicits.*

import Services.Syntax.*

sealed trait TelescopeConfigGeneratorService[F[_]]:

  def select(
    oids: NonEmptyList[Observation.Id],
    role: OffsetPurpose
  ): F[Map[Observation.Id, TelescopeConfigGenerator]]

  def insert(
    oids:  NonEmptyList[Observation.Id],
    input: TelescopeConfigGeneratorInput,
    role:  OffsetPurpose,
  ): F[Unit]

  def delete(
    oids: NonEmptyList[Observation.Id],
    role: OffsetPurpose
  ): F[Unit]

  def resetWhenVariantNotMatching(
    oids:          NonEmptyList[Observation.Id],
    modeTableName: String,
    newVariant:    ImagingVariantType,
    role:          OffsetPurpose
  ): F[Unit]

  def replace(
    oids:  NonEmptyList[Observation.Id],
    input: Option[TelescopeConfigGeneratorInput],
    role:  OffsetPurpose
  ): F[Unit]

  def clone(
    originalId: Observation.Id,
    newId:      Observation.Id
  ): F[Unit]

  /** Rewrites the segments of each observation from its sky count. */
  def syncSkyBracket(
    oids: NonEmptyList[Observation.Id]
  ): F[Unit]

object TelescopeConfigGeneratorService:

  def instantiate[F[_]: Concurrent](using Services[F]): TelescopeConfigGeneratorService[F] =
    new TelescopeConfigGeneratorService[F]:

      override def select(
        oids: NonEmptyList[Observation.Id],
        role: OffsetPurpose
      ): F[Map[Observation.Id, TelescopeConfigGenerator]] =

        val generatorData: F[Map[Observation.Id, Either[Unit, TelescopeConfigGenerator]]] =
          val af = Statements.select(oids, role)
          session.prepareR(af.fragment.query(observation_id *: Statements.offset_generator)).use: pq =>
            pq.stream(af.argument, chunkSize = 1024)
              .compile
              .toList
              .map(_.toMap)

        val enumeratedOffsets: F[Map[Observation.Id, List[TelescopeConfig]]] =
          val af = Statements.selectEnumeratedOffsets(oids, role)
          session.prepareR(af.fragment.query(observation_id *: telescope_config)).use: pq =>
            pq.stream(af.argument, chunkSize = 1024)
              .groupAdjacentBy(_._1)
              .map: (oid, chunk) =>
                oid -> chunk.toList.map(_._2)
              .compile
              .toList
              .map(_.toMap)

        for
          g <- generatorData
          e <- enumeratedOffsets
        yield
          g.view
           .map:
             case (oid, Left(()))   =>
               val os = e.get(oid).flatMap(NonEmptyList.fromList)
               oid -> os.fold(TelescopeConfigGenerator.NoGenerator)(TelescopeConfigGenerator.Enumerated.apply)
             case (oid, Right(gen)) =>
               oid -> gen
           .toMap

      override def insert(
        oids:  NonEmptyList[Observation.Id],
        input: TelescopeConfigGeneratorInput,
        role:  OffsetPurpose,
      ): F[Unit] =
        val unit = Concurrent[F].unit

        val insertOffsetsIfEnumerated: F[Unit] =
          input match
            case TelescopeConfigGeneratorInput.EnumeratedInput(offs) =>
              session.exec(Statements.insertEnumeratedOffsets(oids, offs, role))
            case _                                     =>
              unit

        session.exec(Statements.insert(oids, input, role)) *> insertOffsetsIfEnumerated

      override def delete(
        oids: NonEmptyList[Observation.Id],
        role: OffsetPurpose
      ): F[Unit] =
        session.exec(Statements.deleteOffsetGenerator(oids, role)) // cascades to enumerated offsets

      def resetWhenVariantNotMatching(
        oids:          NonEmptyList[Observation.Id],
        modeTableName: String,
        newVariant:    ImagingVariantType,
        role:          OffsetPurpose
      ): F[Unit] =
        session.exec:
          Statements.resetWhenVariantNotMatching(
            oids,
            modeTableName,
            newVariant,
            role
          )

      override def replace(
        oids:  NonEmptyList[Observation.Id],
        input: Option[TelescopeConfigGeneratorInput],
        role:  OffsetPurpose
      ): F[Unit] =
        delete(oids, role) *>
        insert(oids, input.getOrElse(TelescopeConfigGeneratorInput.NoGeneratorInput), role)

      override def clone(
        originalId: Observation.Id,
        newId:      Observation.Id
      ): F[Unit] =
        session.execute(Statements.CloneOffsetGenerator)(newId, originalId) *>
        session.execute(Statements.CloneEnumeratedOffsets)(newId, originalId) *>
        syncSkyBracket(NonEmptyList.one(newId))

      override def syncSkyBracket(
        oids: NonEmptyList[Observation.Id]
      ): F[Unit] =
        val af = Statements.syncSkyBracket(oids)
        session.prepareR(af.fragment.query(skunk.codec.text.text)).use(_.stream(af.argument, 64).compile.drain)

  object Statements:

    // The object generator is the first in an observation's list, sky the second.
    private def generatorIndex(role: OffsetPurpose): Int =
      role match
        case OffsetPurpose.Object => 0
        case OffsetPurpose.Sky    => 1

    val offset_generator: Codec[Either[Unit, TelescopeConfigGenerator]] =
      (
        telescope_config_generator_type *:
        angle_µas             *:  // size
        offset                *:  // center
        offset                *:  // cornerA
        offset                *:  // cornerB
        int8                  *:  // seed
        fixed_grid_shape      *:
        angle_µas             *:  // stepP
        angle_µas                 // stepQ
      ).imap[Either[Unit, TelescopeConfigGenerator]] { (genType, z, c, a, b, s, sh, sp, sq) =>
          genType match
            case TelescopeConfigGeneratorType.NoGenerator => TelescopeConfigGenerator.NoGenerator.asRight
            case TelescopeConfigGeneratorType.Enumerated  => ().asLeft
            case TelescopeConfigGeneratorType.Random      => TelescopeConfigGenerator.Random(OffsetGenerator.Random(z, c), s).asRight
            case TelescopeConfigGeneratorType.Spiral      => TelescopeConfigGenerator.Spiral(OffsetGenerator.Spiral(z, c), s).asRight
            case TelescopeConfigGeneratorType.Uniform     => TelescopeConfigGenerator.Uniform(OffsetGenerator.Uniform(a, b)).asRight
            case TelescopeConfigGeneratorType.FixedGrid   => TelescopeConfigGenerator.FixedGrid(OffsetGenerator.FixedGrid(sh, sp, sq, c)).asRight
      } {
        case Right(TelescopeConfigGenerator.NoGenerator)                                             =>
          row(TelescopeConfigGeneratorType.NoGenerator)
        case Right(TelescopeConfigGenerator.Random(OffsetGenerator.Random(z, c), s))                 =>
          row(TelescopeConfigGeneratorType.Random, size = z, center = c, seed = s)
        case Right(TelescopeConfigGenerator.Spiral(OffsetGenerator.Spiral(z, c), s))                 =>
          row(TelescopeConfigGeneratorType.Spiral, size = z, center = c, seed = s)
        case Right(TelescopeConfigGenerator.Uniform(OffsetGenerator.Uniform(a, b)))                  =>
          row(TelescopeConfigGeneratorType.Uniform, cornerA = a, cornerB = b)
        case Right(TelescopeConfigGenerator.FixedGrid(OffsetGenerator.FixedGrid(sh, sp, sq, c)))     =>
          row(TelescopeConfigGeneratorType.FixedGrid, center = c, shape = sh, stepP = sp, stepQ = sq)
        case Left(()) | Right(TelescopeConfigGenerator.Enumerated(_))                                =>
          row(TelescopeConfigGeneratorType.Enumerated)
      }

    private def row(
      generatorType: TelescopeConfigGeneratorType,
      size:          Angle          = Angle.Angle0,
      center:        Offset         = Offset.Zero,
      cornerA:       Offset         = Offset.Zero,
      cornerB:       Offset         = Offset.Zero,
      seed:          Long           = 0L,
      shape:         FixedGridShape = FixedGridShape.ThreeByThree,
      stepP:         Angle          = Angle.Angle0,
      stepQ:         Angle          = Angle.Angle0
    ): (TelescopeConfigGeneratorType, Angle, Offset, Offset, Offset, Long, FixedGridShape, Angle, Angle) =
      (generatorType, size, center, cornerA, cornerB, seed, shape, stepP, stepQ)

    def select(
      oids: NonEmptyList[Observation.Id],
      role: OffsetPurpose
    ): AppliedFragment =
      void"""
        SELECT
          c_observation_id,
          c_type,
          c_size,
          c_center_offset_p,
          c_center_offset_q,
          c_uniform_corner_a_p,
          c_uniform_corner_a_q,
          c_uniform_corner_b_p,
          c_uniform_corner_b_q,
          c_seed,
          c_fixed_grid_shape,
          c_fixed_grid_step_p,
          c_fixed_grid_step_q
        FROM t_offset_generator
        WHERE
      """ |+| observationIdIn(oids) |+| sql" AND c_generator_index = $int4"(generatorIndex(role))

    def selectEnumeratedOffsets(
      oids: NonEmptyList[Observation.Id],
      role: OffsetPurpose
    ): AppliedFragment =
      sql"""
        SELECT
          c_observation_id,
          c_offset_p,
          c_offset_q,
          c_guide_state,
          $offset_purpose
        FROM t_enumerated_offset
        WHERE
         c_generator_index = $int4 AND
       """.apply(role, generatorIndex(role)) |+| observationIdIn(oids) |+| void" ORDER BY c_observation_id, c_index"

    def insert(
      which: NonEmptyList[Observation.Id],
      ogi:   TelescopeConfigGeneratorInput,
      role:  OffsetPurpose
    ): AppliedFragment =
      val values =
        which.map: oid =>
          sql"""(
            $observation_id,
            $int4,
            $telescope_config_generator_type,
            $angle_µas,
            $angle_µas,
            $angle_µas,
            $angle_µas,
            $angle_µas,
            $angle_µas,
            $angle_µas,
            $fixed_grid_shape,
            $angle_µas,
            $angle_µas,
          """(
            oid,
            generatorIndex(role),
            ogi.generatorType,
            ogi._cornerA.p.toAngle,
            ogi._cornerA.q.toAngle,
            ogi._cornerB.p.toAngle,
            ogi._cornerB.q.toAngle,
            ogi._size,
            ogi._center.p.toAngle,
            ogi._center.q.toAngle,
            ogi._shape,
            ogi._stepP,
            ogi._stepQ
          ) |+| ogi._seed.fold(void"DEFAULT")(s => sql"$int8"(s)) |+| void")"

      void"""
        INSERT INTO t_offset_generator (
          c_observation_id,
          c_generator_index,
          c_type,
          c_uniform_corner_a_p,
          c_uniform_corner_a_q,
          c_uniform_corner_b_p,
          c_uniform_corner_b_q,
          c_size,
          c_center_offset_p,
          c_center_offset_q,
          c_fixed_grid_shape,
          c_fixed_grid_step_p,
          c_fixed_grid_step_q,
          c_seed
        ) VALUES
      """ |+| values.intercalate(void", ")

    def resetWhenVariantNotMatching(
      which:        NonEmptyList[Observation.Id],
      imgTableName: String,
      newVariant:   ImagingVariantType,
      role:         OffsetPurpose
    ): AppliedFragment =
      val input = TelescopeConfigGeneratorInput.NoGeneratorInput

      sql"""
        UPDATE t_offset_generator og
        SET
          c_type                      = $telescope_config_generator_type,
          c_uniform_corner_a_p        = $angle_µas,
          c_uniform_corner_a_q        = $angle_µas,
          c_uniform_corner_b_p        = $angle_µas,
          c_uniform_corner_b_q        = $angle_µas,
          c_size                      = $angle_µas,
          c_center_offset_p           = $angle_µas,
          c_center_offset_q           = $angle_µas,
          c_fixed_grid_shape          = $fixed_grid_shape,
          c_fixed_grid_step_p         = $angle_µas,
          c_fixed_grid_step_q         = $angle_µas
        WHERE og.c_generator_index = $int4
          AND og.c_observation_id IN ${observation_id.list(which.length).values}
          AND EXISTS (
            SELECT 1
            FROM #$imgTableName im
            WHERE im.c_observation_id = og.c_observation_id
              AND im.c_variant IS DISTINCT FROM $imaging_variant
          )
      """(
        input.generatorType,
        input._cornerA.p.toAngle,
        input._cornerA.q.toAngle,
        input._cornerB.p.toAngle,
        input._cornerB.q.toAngle,
        input._size,
        input._center.p.toAngle,
        input._center.q.toAngle,
        input._shape,
        input._stepP,
        input._stepQ,
        generatorIndex(role),
        which.toList,
        newVariant
      )

    def insertEnumeratedOffsets(
      which: NonEmptyList[Observation.Id],
      offs:  NonEmptyList[TelescopeConfigSpec],
      role:  OffsetPurpose
    ): AppliedFragment =
      val values =
        which.flatMap: oid =>
          offs.zipWithIndex.map: (off, idx) =>
            sql"""(
              $observation_id,
              $int4,
              $int4,
              $angle_µas,
              $angle_µas,
              $guide_state
            )"""(
              oid,
              generatorIndex(role),
              idx,
              off.offset.p.toAngle,
              off.offset.q.toAngle,
              off.guiding
            )

      void"""
        INSERT INTO t_enumerated_offset (
          c_observation_id,
          c_generator_index,
          c_index,
          c_offset_p,
          c_offset_q,
          c_guide_state
        ) VALUES
      """ |+| values.intercalate(void", ")

    def syncSkyBracket(which: NonEmptyList[Observation.Id]): AppliedFragment =
      sql"""
        SELECT imaging_sync_sky_bracket(o)::text
          FROM unnest(ARRAY[${observation_id.list(which.length)}]) AS o
      """.apply(which.toList)

    def deleteOffsetGenerator(
      which: NonEmptyList[Observation.Id],
      role:  OffsetPurpose
    ): AppliedFragment =
      sql"""
        DELETE FROM t_offset_generator
        WHERE
          c_generator_index = $int4 AND
          c_observation_id IN ${observation_id.list(which.length).values}
      """.apply(generatorIndex(role), which.toList)

    // TODO: The random generator seed, is not cloned.  Should it be?
    // If so, the cloned observation would have the same "random" offsets.
    val CloneOffsetGenerator: Command[(Observation.Id, Observation.Id)] =
      sql"""
        INSERT INTO t_offset_generator (
          c_observation_id,
          c_generator_index,
          c_type,
          c_uniform_corner_a_p,
          c_uniform_corner_a_q,
          c_uniform_corner_b_p,
          c_uniform_corner_b_q,
          c_size,
          c_center_offset_p,
          c_center_offset_q,
          c_fixed_grid_shape,
          c_fixed_grid_step_p,
          c_fixed_grid_step_q
        )
        SELECT
          $observation_id,
          c_generator_index,
          c_type,
          c_uniform_corner_a_p,
          c_uniform_corner_a_q,
          c_uniform_corner_b_p,
          c_uniform_corner_b_q,
          c_size,
          c_center_offset_p,
          c_center_offset_q,
          c_fixed_grid_shape,
          c_fixed_grid_step_p,
          c_fixed_grid_step_q
        FROM t_offset_generator
        WHERE c_observation_id = $observation_id
      """.command

    // New, Old
    val CloneEnumeratedOffsets: Command[(Observation.Id, Observation.Id)] =
      sql"""
        INSERT INTO t_enumerated_offset (
          c_observation_id,
          c_generator_index,
          c_index,
          c_offset_p,
          c_offset_q,
          c_guide_state
        )
        SELECT
          $observation_id,
          c_generator_index,
          c_index,
          c_offset_p,
          c_offset_q,
          c_guide_state
        FROM t_enumerated_offset
        WHERE c_observation_id = $observation_id
      """.command
