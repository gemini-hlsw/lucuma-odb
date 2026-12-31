// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.data.NonEmptyList
import cats.effect.Concurrent
import cats.syntax.applicative.*
import cats.syntax.applicativeError.*
import cats.syntax.eq.*
import cats.syntax.functor.*
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.sequence.CalibrationDigest
import lucuma.core.model.sequence.ExecutionDigest
import lucuma.odb.data.Md5Hash
import lucuma.odb.service.Services.Syntax.*
import lucuma.odb.util.Codecs.*
import org.typelevel.log4cats.Logger
import skunk.*
import skunk.implicits.*

sealed trait ExecutionDigestService[F[_]]:

  def selectOne(
    observationId: Observation.Id,
    hash:          Md5Hash
  )(using Transaction[F]): F[Option[ExecutionDigest]]

  def selectMany(
    input: List[(Observation.Id, Md5Hash)],
  )(using Transaction[F]): F[Map[Observation.Id, ExecutionDigest]]

  def selectAll(
    programId: Program.Id
  )(using Transaction[F]): F[Map[Observation.Id, (Md5Hash, ExecutionDigest)]]

  def insertOrUpdate(
    observationId: Observation.Id,
    hash:          Md5Hash,
    digest:        ExecutionDigest
  )(using Transaction[F]): F[Unit]


object ExecutionDigestService:

  def instantiate[F[_]: Concurrent: Logger](using Services[F]): ExecutionDigestService[F] =
    new ExecutionDigestService[F]:

      override def selectOne(
        oid:  Observation.Id,
        hash: Md5Hash
      )(using Transaction[F]): F[Option[ExecutionDigest]] =
        session
          .option(Statements.SelectOneExecutionDigest)(oid)
          .map(_.collect { case (h, d) if h === hash => d })

      override def selectMany(
        input: List[(Observation.Id, Md5Hash)],
      )(using Transaction[F]): F[Map[Observation.Id, ExecutionDigest]] =
        NonEmptyList.fromList(input.map(_._1)) match
          case None => Map.empty.pure
          case Some(nel) =>
            val enc = observation_id.nel(nel)
            session
              .stream(Statements.selectManyExecutionDigest(enc))(nel, 1024)
              .compile
              .toList
              .map: list => // turn this into a lookup table
                list
                  .map:
                    case (oid, hash, digest) => oid -> (hash, digest)
                  .toMap
              .map: cached =>
                input
                  .flatMap:
                    case (oid, hash) =>
                      cached
                        .get(oid)
                        .filter(_._1 === hash)
                        .map(p => oid -> p._2)
                  .toMap

      override def selectAll(
        pid: Program.Id
      )(using Transaction[F]): F[Map[Observation.Id, (Md5Hash, ExecutionDigest)]] =
        session
          .execute(Statements.SelectAllExecutionDigest)(pid)
          .map(_.map { case (oid, hash, digest) => oid -> (hash, digest) }.toMap)

      override def insertOrUpdate(
        oid:    Observation.Id,
        hash:   Md5Hash,
        digest: ExecutionDigest
      )(using Transaction[F]): F[Unit] =
        session.execute(Statements.InsertOrUpdateExecutionDigest)(oid, hash, digest)
          .void
          .recoverWith:
            case SqlState.ForeignKeyViolation(ex) =>
              Logger[F].info(ex)(s"Failed to insert or update execution digest for observation $oid. Probably due to a deleted calibration observation.")

  object Statements:

    // The calibration estimate is not cached; the generator adds it on read.
    private val cached_execution_digest: Codec[ExecutionDigest] =
      (setup_time *: int4_nonneg *: int4_nonneg *: sequence_digest *: sequence_digest).imap {
        case (setup, setupCount, reacqCount, acq, sci) =>
          ExecutionDigest(setup, setupCount, reacqCount, CalibrationDigest.Zero, acq, sci)
      } { d => (d.setup, d.setupCount, d.reacquisitionCount, d.acquisition, d.science) }

    private val DigestColumns: List[String] =
      List(
        "c_full_setup_time",
        "c_reacq_setup_time",
        "c_setup_count",
        "c_reacquisition_count",
        "c_acq_obs_class",
        "c_acq_non_charged_time",
        "c_acq_program_time",
        "c_acq_offsets",
        "c_acq_offset_guide_states",
        "c_acq_offset_purposes",
        "c_acq_atom_count",
        "c_acq_gcal_set_count",
        "c_acq_bias_count",
        "c_acq_bias_non_charged_time",
        "c_acq_bias_program_time",
        "c_acq_dark_count",
        "c_acq_dark_non_charged_time",
        "c_acq_dark_program_time",
        "c_acq_arc_count",
        "c_acq_arc_non_charged_time",
        "c_acq_arc_program_time",
        "c_acq_flat_count",
        "c_acq_flat_non_charged_time",
        "c_acq_flat_program_time",
        "c_acq_science_count",
        "c_acq_science_non_charged_time",
        "c_acq_science_program_time",
        "c_acq_execution_state",
        "c_acq_step_violations",
        "c_sci_obs_class",
        "c_sci_non_charged_time",
        "c_sci_program_time",
        "c_sci_offsets",
        "c_sci_offset_guide_states",
        "c_sci_offset_purposes",
        "c_sci_atom_count",
        "c_sci_gcal_set_count",
        "c_sci_bias_count",
        "c_sci_bias_non_charged_time",
        "c_sci_bias_program_time",
        "c_sci_dark_count",
        "c_sci_dark_non_charged_time",
        "c_sci_dark_program_time",
        "c_sci_arc_count",
        "c_sci_arc_non_charged_time",
        "c_sci_arc_program_time",
        "c_sci_flat_count",
        "c_sci_flat_non_charged_time",
        "c_sci_flat_program_time",
        "c_sci_science_count",
        "c_sci_science_non_charged_time",
        "c_sci_science_program_time",
        "c_sci_execution_state",
        "c_sci_step_violations"
      )

    val SelectOneExecutionDigest: Query[Observation.Id, (Md5Hash, ExecutionDigest)] =
      sql"""
        SELECT
          c_hash,
          #${DigestColumns.mkString(",\n")}
        FROM t_execution_digest
        WHERE c_observation_id = $observation_id
      """.query(md5_hash *: cached_execution_digest)

    val SelectAllExecutionDigest: Query[Program.Id, (Observation.Id, Md5Hash, ExecutionDigest)] =
      sql"""
        SELECT
          e.c_observation_id,
          e.c_hash,
          #${DigestColumns.map(c => s"e.$c").mkString(",\n")}
        FROM t_execution_digest e
        JOIN t_observation o ON o.c_observation_id = e.c_observation_id
        WHERE
          o.c_program_id = $program_id
      """.query(observation_id *: md5_hash *: cached_execution_digest)

    def selectManyExecutionDigest[A <: NonEmptyList[Observation.Id]](enc: Encoder[A]): Query[A, (Observation.Id, Md5Hash, ExecutionDigest)] =
      sql"""
        SELECT
          c_observation_id,
          c_hash,
          #${DigestColumns.mkString(",\n")}
        FROM t_execution_digest
        WHERE
          c_observation_id in ($enc)
      """.query(observation_id *: md5_hash *: cached_execution_digest)

    val InsertOrUpdateExecutionDigest: Command[(Observation.Id, Md5Hash, ExecutionDigest)] =
      sql"""
        INSERT INTO t_execution_digest (
          c_program_id,
          c_observation_id,
          c_hash,
          #${DigestColumns.mkString(",\n")}
        ) SELECT
          o.c_program_id,
          $observation_id,
          $md5_hash,
          $cached_execution_digest
        FROM t_observation o
        WHERE o.c_observation_id = $observation_id
        ON CONFLICT ON CONSTRAINT t_execution_digest_pkey DO UPDATE
          SET c_hash = EXCLUDED.c_hash,
              #${DigestColumns.map(c => s"$c = EXCLUDED.$c").mkString(",\n")}
      """.command.contramap((oid, hash, digest) => (oid, hash, digest, oid))
