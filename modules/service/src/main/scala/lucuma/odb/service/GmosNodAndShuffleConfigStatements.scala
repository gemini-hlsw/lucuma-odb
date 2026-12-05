// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.data.NonEmptyList
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.model.Observation
import lucuma.core.model.sequence.TelescopeConfigSpec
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
      "c_shuffle_cycles"
    )

  private val ShuffleOffset: String =
    "c_shuffle_offset"

  // A position is written as a whole, purpose included.
  private def position(name: String, spec: Option[TelescopeConfigSpec]): List[(String, AppliedFragment)] =
    spec.toList.flatMap: config =>
      List(
        s"c_${name}_offset_p"       -> sql"$angle_µas"(config.offset.p.toAngle),
        s"c_${name}_offset_q"       -> sql"$angle_µas"(config.offset.q.toAngle),
        s"c_${name}_guide_state"    -> sql"$guide_state"(config.guiding),
        s"c_${name}_offset_purpose" -> sql"${offset_purpose.opt}"(config.explicitPurpose)
      )

  private def givenValues(input: GmosNodAndShuffleConfigInput): List[(String, AppliedFragment)] =
    position("a", input.telescopeConfigA) ++
    position("b", input.telescopeConfigB) ++
    List(
      input.useElectronicOffsetting.map(e => "c_use_electronic_offsetting" -> sql"$use_electronic_offsetting"(e)),
      input.shuffleOffset.map(o => ShuffleOffset -> sql"$int4_pos"(o)),
      input.shuffleCycles.map(c => "c_shuffle_cycles" -> sql"$int4_pos"(c))
    ).flatten

  // A value that is not given takes its default in a new row and is left as
  // it is in an existing one.  The shuffle offset has no default in the table,
  // since it depends on the detector.
  private def upsert(
    modeTable:            String,
    input:                GmosNodAndShuffleConfigInput,
    defaultShuffleOffset: PosInt,
    which:                NonEmptyList[Observation.Id]
  ): AppliedFragment =
    val updates: List[(String, AppliedFragment)] =
      givenValues(input)

    val inserts: List[(String, AppliedFragment)] =
      updates ++ Option.when(input.shuffleOffset.isEmpty)(ShuffleOffset -> sql"$int4_pos"(defaultShuffleOffset)).toList

    val onConflict: AppliedFragment =
      NonEmptyList
        .fromList(updates.map(_._1))
        .fold(void"DO NOTHING"): columns =>
          sql"DO UPDATE SET #${columns.map(c => s"$c = EXCLUDED.$c").intercalate(", ")}"(Void)

    sql"INSERT INTO t_gmos_nod_and_shuffle_config (c_observation_id, #${inserts.map(_._1).intercalate(", ")}) SELECT c_observation_id, "(Void) |+|
      inserts.map(_._2).intercalate(void", ") |+|
      sql" FROM #$modeTable WHERE "(Void) |+| observationIdIn(which) |+|
      void" ON CONFLICT (c_observation_id) " |+| onConflict

  private def delete(which: NonEmptyList[Observation.Id]): AppliedFragment =
    void"DELETE FROM t_gmos_nod_and_shuffle_config WHERE " |+| observationIdIn(which)

  /**
   * Turns the option on or off, or edits it, for observations in the mode
   * stored in `modeTable`.
   */
  def update(
    modeTable:            String,
    input:                Nullable[GmosNodAndShuffleConfigInput],
    defaultShuffleOffset: PosInt,
    which:                List[Observation.Id]
  ): Option[AppliedFragment] =
    NonEmptyList.fromList(which).flatMap: oids =>
      input.fold(
        delete(oids).some,
        none,
        upsert(modeTable, _, defaultShuffleOffset, oids).some
      )

  def clone(originalId: Observation.Id, newId: Observation.Id): AppliedFragment =
    sql"""
      INSERT INTO t_gmos_nod_and_shuffle_config (c_observation_id, #${Columns.intercalate(", ")})
      SELECT $observation_id, #${Columns.intercalate(", ")}
        FROM t_gmos_nod_and_shuffle_config
       WHERE c_observation_id = $observation_id
    """.apply(newId, originalId)
