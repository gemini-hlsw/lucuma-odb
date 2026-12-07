// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.data.NonEmptyList
import cats.syntax.all.*
import lucuma.core.model.Observation
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.core.model.sequence.gmos.GmosNodAndShuffleConfig
import lucuma.odb.data.Nullable
import lucuma.odb.graphql.input.GmosNodAndShuffleConfigInput
import lucuma.odb.util.Codecs.*
import skunk.*
import skunk.implicits.*

/** The nod & shuffle option of the GMOS observing modes, shared by their services. */
object GmosNodAndShuffleConfigStatements:

  private val Columns: List[String] =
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
      "c_time_per_position",
      "c_shuffle_cycles"
    )

  // Nothing for a value that is not given; a null one clears its column.
  private def value[A](column: String, codec: Codec[A], input: Nullable[A]): List[(String, AppliedFragment)] =
    input.fold(
      List(column -> sql"${codec.opt}"(none)),
      Nil,
      a => List(column -> sql"$codec"(a))
    )

  // A position is written as a whole, purpose included.
  private def position(name: String, input: Nullable[TelescopeConfigSpec]): List[(String, AppliedFragment)] =
    value(s"c_${name}_offset_p",    angle_µas,   input.map(_.offset.p.toAngle)) ++
    value(s"c_${name}_offset_q",    angle_µas,   input.map(_.offset.q.toAngle)) ++
    value(s"c_${name}_guide_state", guide_state, input.map(_.guiding))          ++
    input.fold(
      List(s"c_${name}_offset_purpose" -> sql"${offset_purpose.opt}"(none)),
      Nil,
      config => List(s"c_${name}_offset_purpose" -> sql"${offset_purpose.opt}"(config.explicitPurpose))
    )

  private def givenValues(input: GmosNodAndShuffleConfigInput): List[(String, AppliedFragment)] =
    position("a", input.explicitTelescopeConfigA) ++
    position("b", input.explicitTelescopeConfigB) ++
    value("c_use_electronic_offsetting", use_electronic_offsetting, input.explicitUseElectronicOffsetting) ++
    value("c_shuffle_offset",            int4_pos,                  input.explicitShuffleOffset)           ++
    value("c_time_per_position",         time_span,                 input.explicitTimePerPosition)         ++
    value("c_shuffle_cycles",            int4_pos,                  input.explicitShuffleCycles)

  // A value that is not given is unset in a new row and left as it is in an
  // existing one.
  private def upsert(
    modeTable: String,
    input:     GmosNodAndShuffleConfigInput,
    which:     NonEmptyList[Observation.Id]
  ): AppliedFragment =
    val values: List[(String, AppliedFragment)] =
      givenValues(input)

    val onConflict: AppliedFragment =
      NonEmptyList
        .fromList(values.map(_._1))
        .fold(void"DO NOTHING"): columns =>
          sql"DO UPDATE SET #${columns.map(c => s"$c = EXCLUDED.$c").intercalate(", ")}"(Void)

    sql"INSERT INTO t_gmos_nod_and_shuffle_config (#${("c_observation_id" :: values.map(_._1)).intercalate(", ")}) SELECT "(Void) |+|
      (void"c_observation_id" :: values.map(_._2)).intercalate(void", ") |+|
      sql" FROM #$modeTable WHERE "(Void) |+| observationIdIn(which) |+|
      void" ON CONFLICT (c_observation_id) " |+| onConflict

  private def delete(which: NonEmptyList[Observation.Id]): AppliedFragment =
    void"DELETE FROM t_gmos_nod_and_shuffle_config WHERE " |+| observationIdIn(which)

  /**
   * Turns the option on or off, or edits it, for observations in the mode
   * stored in `modeTable`.
   */
  def update(
    modeTable: String,
    input:     Nullable[GmosNodAndShuffleConfigInput],
    which:     List[Observation.Id]
  ): Option[AppliedFragment] =
    NonEmptyList.fromList(which).flatMap: oids =>
      input.fold(
        delete(oids).some,
        none,
        upsert(modeTable, _, oids).some
      )

  private val nod_position: Decoder[Option[TelescopeConfigSpec]] =
    ((offset *: guide_state).opt *: offset_purpose.opt).map: (position, purpose) =>
      position.map((o, g) => TelescopeConfigSpec(o, g, purpose))

  /**
   * The option as configured, read from `selectColumns`.  None where the
   * option is off: the observation has no row.
   */
  val nod_and_shuffle_config: Decoder[Option[GmosNodAndShuffleConfig]] =
    (
      observation_id.opt             *:
      nod_position                   *:
      nod_position                   *:
      use_electronic_offsetting.opt  *:
      int4_pos.opt                   *:
      time_span.opt                  *:
      int4_pos.opt
    ).map: (row, a, b, electronic, offset, time, cycles) =>
      row.as(GmosNodAndShuffleConfig(a, b, electronic, offset, time, cycles))

  /**
   * The columns `nod_and_shuffle_config` reads, from the table under `alias`,
   * which is left joined so that they are all null where the option is off.
   */
  def selectColumns(alias: String): String =
    ("c_observation_id" :: Columns).map(c => s"$alias.$c").intercalate(", ")

  def clone(originalId: Observation.Id, newId: Observation.Id): AppliedFragment =
    sql"""
      INSERT INTO t_gmos_nod_and_shuffle_config (c_observation_id, #${Columns.intercalate(", ")})
      SELECT $observation_id, #${Columns.intercalate(", ")}
        FROM t_gmos_nod_and_shuffle_config
       WHERE c_observation_id = $observation_id
    """.apply(newId, originalId)
