// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.data.NonEmptyList
import cats.effect.Concurrent
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.FixedGridOrder
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.RandomOffsetShape
import lucuma.core.enums.StepGuideState
import lucuma.core.enums.TelescopeConfigGeneratorType
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.model.Observation
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.core.model.sequence.imaging.Segment
import lucuma.odb.graphql.input.ImagingPatternInput
import lucuma.odb.graphql.input.ImagingVariantInput
import lucuma.odb.graphql.input.TelescopeConfigGeneratorInput
import lucuma.odb.sequence.data.TelescopeConfigGenerator
import lucuma.odb.sequence.imaging.OffsetPattern
import lucuma.odb.util.Codecs.angle_µas
import lucuma.odb.util.Codecs.fixed_grid_order
import lucuma.odb.util.Codecs.fixed_grid_size
import lucuma.odb.util.Codecs.guide_state
import lucuma.odb.util.Codecs.int4_pos
import lucuma.odb.util.Codecs.observation_id
import lucuma.odb.util.Codecs.offset
import lucuma.odb.util.Codecs.offset_purpose
import lucuma.odb.util.Codecs.random_offset_shape
import lucuma.odb.util.Codecs.telescope_config
import lucuma.odb.util.Codecs.telescope_config_generator_type
import skunk.*
import skunk.codec.boolean.bool
import skunk.codec.numeric.int4
import skunk.codec.numeric.int8
import skunk.implicits.*

import Services.Syntax.*

sealed trait TelescopeConfigGeneratorService[F[_]]:

  /** The pattern of each observation that has one. */
  def selectPatterns(
    oids: NonEmptyList[Observation.Id]
  ): F[Map[Observation.Id, OffsetPattern]]

  /** Replaces the generators and segments as a whole. */
  def replacePattern(
    oids:  NonEmptyList[Observation.Id],
    input: ImagingPatternInput
  ): F[Unit]

  /** Gives the default pattern to the observations that have no segments. */
  def insertDefaultPatternWhereMissing(
    oids: NonEmptyList[Observation.Id]
  ): F[Unit]

  def deletePattern(
    oids: NonEmptyList[Observation.Id]
  ): F[Unit]

  /** The pattern of a new observation: the given one or the default. */
  def createPattern(
    oids:    NonEmptyList[Observation.Id],
    variant: ImagingVariantInput
  ): F[Unit] =
    ImagingVariantInput.pattern.getOption(variant).fold(deletePattern(oids)): p =>
      replacePattern(oids, p.getOrElse(ImagingPatternInput.Default))

  /**
   * Replaces the pattern when one is given, otherwise keeps the current one.
   * Pre-imaging has no pattern.
   */
  def updatePattern(
    oids:    NonEmptyList[Observation.Id],
    variant: ImagingVariantInput
  ): F[Unit] =
    ImagingVariantInput.pattern.getOption(variant).fold(deletePattern(oids)): p =>
      p.fold(insertDefaultPatternWhereMissing(oids))(replacePattern(oids, _))

  def clone(
    originalId: Observation.Id,
    newId:      Observation.Id
  ): F[Unit]

object TelescopeConfigGeneratorService:

  def instantiate[F[_]: Concurrent](using Services[F]): TelescopeConfigGeneratorService[F] =
    new TelescopeConfigGeneratorService[F]:

      // Generators by observation and index.
      private def selectGenerators(
        af:  AppliedFragment,
        eaf: AppliedFragment
      ): F[Map[Observation.Id, Map[Int, TelescopeConfigGenerator]]] =
        val generatorData: F[List[(Observation.Id, Int, Either[Unit, TelescopeConfigGenerator])]] =
          session.prepareR(af.fragment.query(observation_id *: int4 *: Statements.offset_generator)).use: pq =>
            pq.stream(af.argument, chunkSize = 1024).compile.toList

        val enumeratedOffsets: F[Map[(Observation.Id, Int), List[TelescopeConfig]]] =
          session.prepareR(eaf.fragment.query(observation_id *: int4 *: telescope_config)).use: pq =>
            pq.stream(eaf.argument, chunkSize = 1024)
              .compile
              .toList
              .map(_.groupMap((oid, idx, _) => (oid, idx))(_._3))

        for
          g <- generatorData
          e <- enumeratedOffsets
        yield
          g.map:
            case (oid, idx, Left(()))   =>
              val os = e.get((oid, idx)).flatMap(NonEmptyList.fromList)
              (oid, idx, os.fold(TelescopeConfigGenerator.NoGenerator)(TelescopeConfigGenerator.Enumerated.apply))
            case (oid, idx, Right(gen)) =>
              (oid, idx, gen)
          .groupMap(_._1)(t => t._2 -> t._3)
          .view
          .mapValues(_.toMap)
          .toMap

      override def selectPatterns(
        oids: NonEmptyList[Observation.Id]
      ): F[Map[Observation.Id, OffsetPattern]] =
        val segments: F[Map[Observation.Id, List[Segment]]] =
          val af = Statements.selectSegments(oids)
          session.prepareR(af.fragment.query(observation_id *: Statements.segment)).use: pq =>
            pq.stream(af.argument, chunkSize = 1024).compile.toList.map(_.groupMap(_._1)(_._2))

        for
          g <- selectGenerators(Statements.select(oids), Statements.selectEnumeratedOffsets(oids, OffsetPurpose.Object))
          s <- segments
        yield
          s.flatMap: (oid, segs) =>
            val gens = g.getOrElse(oid, Map.empty)
            // Generators are numbered from 0 without gaps.
            val list = List.unfold(0)(i => gens.get(i).tupleRight(i + 1))
            NonEmptyList.fromList(segs).map(nel => oid -> OffsetPattern(list, nel))

      override def replacePattern(
        oids:  NonEmptyList[Observation.Id],
        input: ImagingPatternInput
      ): F[Unit] =
        deletePattern(oids)                                                     *>
        input.generators.zipWithIndex.traverse_((g, i) => insertAt(oids, g, i)) *>
        session.exec(Statements.insertSegments(oids, input.segments))

      override def insertDefaultPatternWhereMissing(
        oids: NonEmptyList[Observation.Id]
      ): F[Unit] =
        session.exec(Statements.insertDefaultGeneratorWhereMissing(oids)) *>
        session.exec(Statements.insertDefaultSegmentWhereMissing(oids))

      override def deletePattern(
        oids: NonEmptyList[Observation.Id]
      ): F[Unit] =
        session.exec(Statements.deleteGeneratorsFrom(oids, 0))

      private def insertAt(
        oids:  NonEmptyList[Observation.Id],
        input: TelescopeConfigGeneratorInput,
        index: Int
      ): F[Unit] =
        val insertOffsetsIfEnumerated: F[Unit] =
          input match
            case TelescopeConfigGeneratorInput.EnumeratedInput(offs) =>
              session.exec(Statements.insertEnumeratedOffsets(oids, offs, index))
            case _                                                   =>
              Concurrent[F].unit

        session.exec(Statements.insert(oids, input, index)) *> insertOffsetsIfEnumerated

      override def clone(
        originalId: Observation.Id,
        newId:      Observation.Id
      ): F[Unit] =
        session.execute(Statements.CloneOffsetGenerator)(newId, originalId, originalId) *>
        session.execute(Statements.CloneEnumeratedOffsets)(newId, originalId) *>
        session.execute(Statements.CloneSegments)(newId, originalId).void

  object Statements:

    val offset_generator: Codec[Either[Unit, TelescopeConfigGenerator]] =
      (
        telescope_config_generator_type *:
        angle_µas             *:  // size
        offset                *:  // center
        offset                *:  // cornerA
        offset                *:  // cornerB
        int8                  *:  // seed
        fixed_grid_size       *:  // rows
        fixed_grid_size       *:  // columns
        bool                  *:  // addCenter
        fixed_grid_order      *:
        angle_µas             *:  // stepP
        angle_µas             *:  // stepQ
        int4_pos.opt          *:  // count
        random_offset_shape
      ).imap[Either[Unit, TelescopeConfigGenerator]] { (genType, z, c, a, b, s, gr, gc, ac, go, sp, sq, n, rs) =>
          genType match
            case TelescopeConfigGeneratorType.NoGenerator => TelescopeConfigGenerator.NoGenerator.asRight
            case TelescopeConfigGeneratorType.Enumerated  => ().asLeft
            case TelescopeConfigGeneratorType.Random      => TelescopeConfigGenerator.Random(OffsetGenerator.Random(z, c, rs), s, n).asRight
            case TelescopeConfigGeneratorType.Spiral      => TelescopeConfigGenerator.Spiral(OffsetGenerator.Spiral(z, c), s, n).asRight
            case TelescopeConfigGeneratorType.Uniform     => TelescopeConfigGenerator.Uniform(OffsetGenerator.Uniform(a, b), n).asRight
            case TelescopeConfigGeneratorType.FixedGrid   => TelescopeConfigGenerator.FixedGrid(OffsetGenerator.FixedGrid(gr, gc, sp, sq, c, ac, go)).asRight
      } {
        case Right(TelescopeConfigGenerator.NoGenerator)                                             =>
          row(TelescopeConfigGeneratorType.NoGenerator)
        case Right(TelescopeConfigGenerator.Random(OffsetGenerator.Random(z, c, rs), s, n))          =>
          row(TelescopeConfigGeneratorType.Random, size = z, center = c, seed = s, count = n, randomShape = rs)
        case Right(TelescopeConfigGenerator.Spiral(OffsetGenerator.Spiral(z, c), s, n))              =>
          row(TelescopeConfigGeneratorType.Spiral, size = z, center = c, seed = s, count = n)
        case Right(TelescopeConfigGenerator.Uniform(OffsetGenerator.Uniform(a, b), n))               =>
          row(TelescopeConfigGeneratorType.Uniform, cornerA = a, cornerB = b, count = n)
        case Right(TelescopeConfigGenerator.FixedGrid(g))                                            =>
          row(TelescopeConfigGeneratorType.FixedGrid, center = g.center, rows = g.rows, columns = g.columns, addCenter = g.addCenter, order = g.order, stepP = g.stepP, stepQ = g.stepQ)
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
      rows:          OffsetGenerator.FixedGrid.Size = OffsetGenerator.FixedGrid.Size.unsafeFrom(3),
      columns:       OffsetGenerator.FixedGrid.Size = OffsetGenerator.FixedGrid.Size.unsafeFrom(3),
      addCenter:     Boolean        = false,
      order:         FixedGridOrder = FixedGridOrder.Rings,
      stepP:         Angle          = Angle.Angle0,
      stepQ:         Angle          = Angle.Angle0,
      count:         Option[PosInt] = None,
      randomShape:   RandomOffsetShape = RandomOffsetShape.Square
    ): (TelescopeConfigGeneratorType, Angle, Offset, Offset, Offset, Long, OffsetGenerator.FixedGrid.Size, OffsetGenerator.FixedGrid.Size, Boolean, FixedGridOrder, Angle, Angle, Option[PosInt], RandomOffsetShape) =
      (generatorType, size, center, cornerA, cornerB, seed, rows, columns, addCenter, order, stepP, stepQ, count, randomShape)

    val segment: Codec[Segment] =
      (int4 *: offset_purpose *: guide_state.opt *: int4_pos.opt *: int4_pos.opt).to[Segment]

    def select(
      oids: NonEmptyList[Observation.Id]
    ): AppliedFragment =
      void"""
        SELECT
          c_observation_id,
          c_generator_index,
          c_type,
          c_size,
          c_center_offset_p,
          c_center_offset_q,
          c_uniform_corner_a_p,
          c_uniform_corner_a_q,
          c_uniform_corner_b_p,
          c_uniform_corner_b_q,
          c_seed,
          c_fixed_grid_rows,
          c_fixed_grid_columns,
          c_fixed_grid_add_center,
          c_fixed_grid_order,
          c_fixed_grid_step_p,
          c_fixed_grid_step_q,
          c_count,
          c_random_shape
        FROM t_offset_generator
        WHERE
      """ |+| observationIdIn(oids)

    // The positions take the given purpose.
    def selectEnumeratedOffsets(
      oids:    NonEmptyList[Observation.Id],
      purpose: OffsetPurpose
    ): AppliedFragment =
      sql"""
        SELECT
          c_observation_id,
          c_generator_index,
          c_offset_p,
          c_offset_q,
          c_guide_state,
          $offset_purpose
        FROM t_enumerated_offset
        WHERE
       """.apply(purpose) |+| observationIdIn(oids) |+|
       void" ORDER BY c_observation_id, c_generator_index, c_index"

    def selectSegments(
      oids: NonEmptyList[Observation.Id]
    ): AppliedFragment =
      void"""
        SELECT
          c_observation_id,
          c_generator_index,
          c_purpose,
          c_guide_state,
          c_count,
          c_exposures_per_offset
        FROM t_imaging_segment
        WHERE
      """ |+| observationIdIn(oids) |+| void" ORDER BY c_observation_id, c_segment_index"

    def insertSegments(
      which:    NonEmptyList[Observation.Id],
      segments: NonEmptyList[Segment]
    ): AppliedFragment =
      val values =
        which.flatMap: oid =>
          segments.zipWithIndex.map: (seg, idx) =>
            sql"($observation_id, $int4, $segment)"(oid, idx, seg)

      void"""
        INSERT INTO t_imaging_segment (
          c_observation_id,
          c_segment_index,
          c_generator_index,
          c_purpose,
          c_guide_state,
          c_count,
          c_exposures_per_offset
        ) VALUES
      """ |+| values.intercalate(void", ")

    // Segments and listed positions go with their generator.
    def deleteGeneratorsFrom(
      which: NonEmptyList[Observation.Id],
      index: Int
    ): AppliedFragment =
      sql"DELETE FROM t_offset_generator WHERE c_generator_index >= $int4 AND "(index) |+| observationIdIn(which)

    def insertDefaultGeneratorWhereMissing(
      which: NonEmptyList[Observation.Id]
    ): AppliedFragment =
      sql"""
        INSERT INTO t_offset_generator (c_observation_id, c_generator_index, c_type)
        SELECT o, 0, $telescope_config_generator_type
          FROM unnest(ARRAY[${observation_id.list(which.length)}]) AS o
         WHERE NOT EXISTS (SELECT 1 FROM t_imaging_segment s WHERE s.c_observation_id = o)
        ON CONFLICT DO NOTHING
      """.apply(TelescopeConfigGeneratorType.NoGenerator, which.toList)

    def insertDefaultSegmentWhereMissing(
      which: NonEmptyList[Observation.Id]
    ): AppliedFragment =
      sql"""
        INSERT INTO t_imaging_segment (c_observation_id, c_segment_index, c_generator_index, c_purpose, c_guide_state)
        SELECT o, 0, 0, $offset_purpose, $guide_state
          FROM unnest(ARRAY[${observation_id.list(which.length)}]) AS o
         WHERE NOT EXISTS (SELECT 1 FROM t_imaging_segment s WHERE s.c_observation_id = o)
      """.apply(OffsetPurpose.Object, StepGuideState.Enabled, which.toList)

    def insert(
      which: NonEmptyList[Observation.Id],
      ogi:   TelescopeConfigGeneratorInput,
      index: Int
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
            $fixed_grid_size,
            $fixed_grid_size,
            $bool,
            $fixed_grid_order,
            $angle_µas,
            $angle_µas,
            ${int4_pos.opt},
            $random_offset_shape,
          """(
            oid,
            index,
            ogi.generatorType,
            ogi._cornerA.p.toAngle,
            ogi._cornerA.q.toAngle,
            ogi._cornerB.p.toAngle,
            ogi._cornerB.q.toAngle,
            ogi._size,
            ogi._center.p.toAngle,
            ogi._center.q.toAngle,
            ogi._rows,
            ogi._columns,
            ogi._addCenter,
            ogi._order,
            ogi._stepP,
            ogi._stepQ,
            ogi._count,
            ogi._randomShape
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
          c_fixed_grid_rows,
          c_fixed_grid_columns,
          c_fixed_grid_add_center,
          c_fixed_grid_order,
          c_fixed_grid_step_p,
          c_fixed_grid_step_q,
          c_count,
          c_random_shape,
          c_seed
        ) VALUES
      """ |+| values.intercalate(void", ")

    def insertEnumeratedOffsets(
      which: NonEmptyList[Observation.Id],
      offs:  NonEmptyList[TelescopeConfigSpec],
      index: Int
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
              index,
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

    // New, Old, Old.  The clone draws new seeds; generators that share a seed still share one.
    val CloneOffsetGenerator: Command[(Observation.Id, Observation.Id, Observation.Id)] =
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
          c_fixed_grid_rows,
          c_fixed_grid_columns,
          c_fixed_grid_add_center,
          c_fixed_grid_order,
          c_fixed_grid_step_p,
          c_fixed_grid_step_q,
          c_count,
          c_random_shape,
          c_seed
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
          c_fixed_grid_rows,
          c_fixed_grid_columns,
          c_fixed_grid_add_center,
          c_fixed_grid_order,
          c_fixed_grid_step_p,
          c_fixed_grid_step_q,
          c_count,
          c_random_shape,
          s.c_new_seed
        FROM t_offset_generator
        JOIN (
          SELECT d.c_seed, floor(random() * 281474976710656)::bigint AS c_new_seed
            FROM (SELECT DISTINCT c_seed FROM t_offset_generator WHERE c_observation_id = $observation_id) d
        ) s USING (c_seed)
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

    // New, Old
    val CloneSegments: Command[(Observation.Id, Observation.Id)] =
      sql"""
        INSERT INTO t_imaging_segment (
          c_observation_id,
          c_segment_index,
          c_generator_index,
          c_purpose,
          c_guide_state,
          c_count,
          c_exposures_per_offset
        )
        SELECT
          $observation_id,
          c_segment_index,
          c_generator_index,
          c_purpose,
          c_guide_state,
          c_count,
          c_exposures_per_offset
        FROM t_imaging_segment
        WHERE c_observation_id = $observation_id
      """.command
