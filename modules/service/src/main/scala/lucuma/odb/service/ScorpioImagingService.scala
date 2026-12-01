// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.data.NonEmptyList
import cats.effect.Concurrent
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegInt
import grackle.Result
import grackle.ResultT
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.ScorpioFilter
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.Observation
import lucuma.odb.data.ExposureTimeModeId
import lucuma.odb.graphql.input.ScorpioImagingInput
import lucuma.odb.sequence.ObservingMode
import lucuma.odb.sequence.data.TelescopeConfigGenerator
import lucuma.odb.sequence.scorpio.imaging.Config
import lucuma.odb.util.Codecs.*
import skunk.*
import skunk.implicits.*

import Services.Syntax.*

trait ScorpioImagingService[F[_]]:
  def select(
    which: List[Observation.Id]
  ): F[Map[Observation.Id, Config]]

  def insert(
    input:  ScorpioImagingInput.Create,
    reqEtm: Option[ExposureTimeMode],
    which:  List[Observation.Id]
  )(using Transaction[F]): F[Result[Unit]]

  def delete(
    which: List[Observation.Id]
  )(using Transaction[F]): F[Unit]

object ScorpioImagingService:

  private def validateEtms(modes: ScorpioExposureTimeModes.ChannelModes): Result[Unit] =
    ScorpioExposureTimeModes.validate(ObservingMode.ScorpioImagingName, modes)

  def instantiate[F[_]: {Concurrent, Services}]: ScorpioImagingService[F] =

    new ScorpioImagingService[F]:

      override def select(
        which: List[Observation.Id]
      ): F[Map[Observation.Id, Config]] =
        NonEmptyList
          .fromList(which)
          .fold(Map.empty[Observation.Id, Config].pure[F]): oids =>
            val af = Statements.select(oids)
            for
              rows <- session.prepareR(af.fragment.query(observation_id *: Statements.scorpio_imaging)).use: pq =>
                        pq.stream(af.argument, chunkSize = 1024).compile.toList
              o    <- services.telescopeConfigGeneratorService.select(oids, OffsetPurpose.Object)
              s    <- services.telescopeConfigGeneratorService.select(oids, OffsetPurpose.Sky)
            yield rows.map { case (oid, g, r, i, z, skyCount) =>
              oid -> Config(
                g, r, i, z,
                o.getOrElse(oid, TelescopeConfigGenerator.NoGenerator),
                skyCount,
                s.getOrElse(oid, TelescopeConfigGenerator.NoGenerator)
              )
            }.toMap

      override def insert(
        input:  ScorpioImagingInput.Create,
        reqEtm: Option[ExposureTimeMode],
        which:  List[Observation.Id]
      )(using Transaction[F]): F[Result[Unit]] =
        NonEmptyList
          .fromList(which)
          .fold(ResultT.unit[F]): oids =>
            for
              r   <- ResultT(exposureTimeModeService.resolve(ObservingMode.ScorpioImagingName, none, input.exposureTimeModes, reqEtm, which))
              sci  = r.view.mapValues(_._2).toMap
              _   <- ResultT.fromResult(sci.values.toList.traverse_(m => validateEtms(m.toList)))
              ids <- ResultT.liftF(exposureTimeModeService.insertResolvedScienceOnly(sci))
              _   <- ResultT.liftF:
                       oids.traverse_ : oid =>
                         session.exec(Statements.insert(oid, input.skyCount, ids(oid).toList.toMap))
              _   <- ResultT.liftF(services.telescopeConfigGeneratorService.insert(oids, input.offsets, OffsetPurpose.Object))
              _   <- ResultT.liftF(services.telescopeConfigGeneratorService.insert(oids, input.skyOffsets, OffsetPurpose.Sky))
            yield ()
          .value

      override def delete(
        which: List[Observation.Id]
      )(using Transaction[F]): F[Unit] =
        Statements.delete(which).traverse_(session.exec)

  object Statements:

    val scorpio_imaging: Decoder[(ExposureTimeMode, ExposureTimeMode, ExposureTimeMode, ExposureTimeMode, NonNegInt)] =
      exposure_time_mode *:
      exposure_time_mode *:
      exposure_time_mode *:
      exposure_time_mode *:
      int4_nonneg

    private def etmIdColumn(channel: ScorpioFilter): String =
      s"c_${channel.tag.toLowerCase}_exposure_time_mode_id"

    private def etmColumns(channel: ScorpioFilter): String =
      val alias = channel.tag.toLowerCase
      List(
        "c_exposure_time_mode",
        "c_signal_to_noise_at",
        "c_signal_to_noise",
        "c_exposure_time",
        "c_exposure_count"
      ).map(c => s"$alias.$c").mkString(",\n")

    private def etmJoin(channel: ScorpioFilter): String =
      val alias = channel.tag.toLowerCase
      s"JOIN t_exposure_time_mode $alias ON $alias.c_exposure_time_mode_id = im.${etmIdColumn(channel)}"

    def select(
      which: NonEmptyList[Observation.Id]
    ): AppliedFragment =
      sql"""
        SELECT
          im.c_observation_id,
          #${ScorpioFilter.visible.toList.map(etmColumns).mkString(",\n")},
          im.c_sky_count
        FROM
          t_scorpio_imaging im
        #${ScorpioFilter.visible.toList.map(etmJoin).mkString("\n")}
        WHERE
          im.c_observation_id IN ("""(Void)                  |+|
            which.map(sql"$observation_id").intercalate(void",") |+|
          void")"

    private val Insert: Fragment[(
      Observation.Id,
      ExposureTimeModeId,
      ExposureTimeModeId,
      ExposureTimeModeId,
      ExposureTimeModeId,
      NonNegInt
    )] =
      sql"""
        INSERT INTO t_scorpio_imaging (
          c_observation_id,
          c_program_id,
          c_g_exposure_time_mode_id,
          c_r_exposure_time_mode_id,
          c_i_exposure_time_mode_id,
          c_z_exposure_time_mode_id,
          c_sky_count
        )
        SELECT
          $observation_id,
          c_program_id,
          $exposure_time_mode_id,
          $exposure_time_mode_id,
          $exposure_time_mode_id,
          $exposure_time_mode_id,
          $int4_nonneg
        FROM t_observation
        WHERE c_observation_id = $observation_id
      """.contramap { (o, g, r, i, z, n) => (o, g, r, i, z, n, o) }

    def insert(
      observationId: Observation.Id,
      skyCount:      NonNegInt,
      etms:          Map[ScorpioFilter, ExposureTimeModeId]
    ): AppliedFragment =
      Insert(
        observationId,
        etms(ScorpioFilter.G),
        etms(ScorpioFilter.R),
        etms(ScorpioFilter.I),
        etms(ScorpioFilter.Z),
        skyCount
      )

    def delete(
      which: List[Observation.Id]
    ): Option[AppliedFragment] =
      NonEmptyList.fromList(which).map: oids =>
        void"DELETE FROM ONLY t_scorpio_imaging WHERE " |+| observationIdIn(oids)
