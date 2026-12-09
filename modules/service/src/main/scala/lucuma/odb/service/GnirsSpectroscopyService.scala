// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.data.NonEmptyList
import cats.effect.Concurrent
import cats.syntax.all.*
import coulomb.syntax.*
import eu.timepit.refined.types.numeric.NonNegShort
import eu.timepit.refined.types.numeric.PosInt
import grackle.Result
import grackle.ResultT
import lucuma.core.enums.GnirsAcquisitionType
import lucuma.core.enums.GnirsCamera
import lucuma.core.enums.GnirsDecker
import lucuma.core.enums.GnirsFilter
import lucuma.core.enums.GnirsFpuIfu
import lucuma.core.enums.GnirsGrating
import lucuma.core.enums.GnirsPrism
import lucuma.core.enums.GnirsReadMode
import lucuma.core.enums.GnirsWellDepth
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.SlitOffsetMode
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.math.Wavelength
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.Observation
import lucuma.core.model.TelluricType
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.core.model.sequence.gnirs.GnirsAcquisitionMode
import lucuma.core.model.sequence.gnirs.GnirsFocus
import lucuma.core.model.sequence.gnirs.GnirsFocusMotorStep
import lucuma.core.model.sequence.gnirs.GnirsFocusMotorStepsValue
import lucuma.core.model.sequence.gnirs.GnirsFpu
import lucuma.core.model.sequence.gnirs.defaultIfuTelescopeConfigs
import lucuma.core.model.sequence.gnirs.gnirsIfuTelescopeConfigPresets
import lucuma.odb.data.ExposureTimeModeId
import lucuma.odb.data.ExposureTimeModeRole
import lucuma.odb.data.Nullable
import lucuma.odb.data.ObservingModeRowVersion
import lucuma.odb.data.OdbError
import lucuma.odb.data.OdbErrorExtensions.*
import lucuma.odb.format.telescopeConfigs.*
import lucuma.odb.graphql.input.GnirsCentralWavelengthConfigInput
import lucuma.odb.graphql.input.GnirsSpectroscopyInput
import lucuma.odb.sequence.OffsetPurposeDefaults
import lucuma.odb.sequence.gnirs as gnirs
import lucuma.odb.sequence.gnirs.AcquisitionConfig
import lucuma.odb.sequence.gnirs.spectroscopy.Acquisition
import lucuma.odb.sequence.gnirs.spectroscopy.CentralWavelengthConfig
import lucuma.odb.sequence.gnirs.spectroscopy.Config
import lucuma.odb.util.Codecs.*
import lucuma.odb.util.GnirsCodecs.*
import skunk.*
import skunk.codec.all.*
import skunk.data.Completion
import skunk.implicits.*

import Services.Syntax.*

trait GnirsSpectroscopyService[F[_]]:
  def select(
    which: List[Observation.Id]
  ): F[Map[Observation.Id, Config]]

  def insert(
    input:  GnirsSpectroscopyInput.Create,
    reqEtm: Option[ExposureTimeMode],
    which:  List[Observation.Id]
  )(using Transaction[F]): F[Result[Unit]]

  def delete(which: List[Observation.Id])(using Transaction[F]): F[Unit]

  def update(
    SET:   GnirsSpectroscopyInput.Edit,
    which: List[Observation.Id]
  )(using Transaction[F]): F[Result[Unit]]

  def clone(
    originalId: Observation.Id,
    newId:      Observation.Id,
    etms:       List[(ExposureTimeModeId, ExposureTimeModeId)]
  )(using Transaction[F]): F[Unit]

  /**
   * Reset `oid`'s configuration by clearing, for a telluric, the explicit read
   * mode and, for long slit, any explicit slit offset override.  The read mode
   * then follows the telluric's own exposure time rather than the science's.
   * The long slit telluric offsets come from v_gnirs_spectroscopy's role-aware
   * default. The HR IFU takes core's "Telluric" preset; the LR IFU has no
   * telluric preset, so its offsets are kept.
   */
  def resetTelluricConfig(oid: Observation.Id)(using Transaction[F]): F[Unit]

  /**
   * Collapses `oid`'s central wavelength list to one row per distinct wavelength in each
   * row version: the lowest-index row survives with the group's largest coadds, the rest
   * go with their exposure time modes, and indices are renumbered contiguously.
   */
  def collapseTelluricWavelengths(oid: Observation.Id)(using Transaction[F]): F[Unit]

object GnirsSpectroscopyService:

  private val DefaultCoadds: PosInt = PosInt.unsafeFrom(1)

  val CentralWavelengthConfigTableName: String = "t_gnirs_central_wavelength_config"

  // Core keys the IFU presets by display name; only the HR IFU has a telluric one.
  private val HighResolutionIfuTelluricConfigs: Option[NonEmptyList[TelescopeConfigSpec]] =
    gnirsIfuTelescopeConfigPresets(GnirsFpuIfu.HighResolution).collectFirst:
      case ("Telluric", configs) => configs

  /**
   * One central wavelength entry together with its position in the list, used as the
   * key when resolving exposure time modes.  See `resolveKeys`.
   */
  private case class WavelengthKey(index: NonNegShort, config: GnirsCentralWavelengthConfigInput)

  def instantiate[F[_]: {Concurrent as F, Services}]: GnirsSpectroscopyService[F] =

    new GnirsSpectroscopyService[F]:

      /**
       * Decodes one (observation, central wavelength) row.  The `Config` it
       * yields carries only that row's wavelength; `select` groups the rows per
       * observation and replaces `wavelengths` with the full list.
       */
      val gnirsLS: Decoder[(CentralWavelengthConfig, Config)] = (
        // The row's central wavelength, its science ETM (joined via the row's FK),
        // its coadds and its explicit read mode (None => Auto).
        wavelength_pm                    *: // c_central_wavelength
        exposure_time_mode               *:
        int4                             *: // c_coadds
        gnirs_read_mode.opt              *: // c_read_mode (explicit)
        // Effective grating/prism for the acquisition configuration
        gnirs_grating                    *: // c_grating_effective
        gnirs_prism                      *: // c_prism_effective
        // Camera
        gnirs_camera                     *:
        // FPU (exactly one of slit / ifu)
        gnirs_fpu_spectroscopy           *:
        // Filter
        gnirs_filter                     *:
        // Decker effective (DB-computed COALESCE)
        gnirs_decker                     *: // c_decker_effective
        // Well depth effective (DB-computed COALESCE)
        gnirs_well_depth                 *: // c_well_depth_effective
        // Focus motor steps (nullable = Best)
        int4.opt                         *:
        // Telescope configs effective: slit offset mode (NULL for IFU) + JSON
        slit_offset_mode.opt             *: // c_slit_offset_mode_effective
        text                             *: // c_telescope_configs_effective
        // Acquisition fields (inline cols + acq ETM joined from t_exposure_time_mode via FK)
        gnirs_acquisition_type.opt       *: // c_acq_type (None => AUTO mode)
        int4                             *: // c_acq_coadds
        gnirs_filter.opt                 *: // c_acq_filter (explicit override; None => mode default)
        angle_µas.opt                    *: // c_acq_sky_offset_p
        angle_µas.opt                    *: // c_acq_sky_offset_q
        exposure_time_mode               *: // acquisition ETM (effective)
        bool                             *: // c_is_explicit
        telluric_type                       // c_telluric_type
      ).emap:
        case (centralWav *: sciEtm *: coadds *: readModeExp *:
              gratingEff *: prismEff *:
              camera *: fpu *: filter *:
              deckerEff *:
              wellDepthEff *:
              focusMotorSteps *:
              slitOffsetModeEff *: tcEff *:
              acqType *: acqCoadds *: acqFilterExp *: acqSkyOffP *: acqSkyOffQ *:
              acqEtm *: acqEtmExplicit *: telluricType *: EmptyTuple) =>
          // IFU (slit offset mode NULL) carries a plain [TelescopeConfigSpec]; long slit
          // carries SlitTelescopeConfigs.  Both resolve to [TelescopeConfig].
          // Purposes left unspecified are resolved against the slit or IFU field.
          val defaultPurpose = OffsetPurposeDefaults.gnirsSpectroscopy(fpu, camera, prismEff)
          val telescopeConfigs: Either[String, NonEmptyList[TelescopeConfig]] =
            slitOffsetModeEff match
              case Some(mode) =>
                SlitTelescopeConfigsFormat.getOption((mode, tcEff)).map(_.telescopeConfigs(defaultPurpose))
                  .toRight(s"Could not parse telescope configs from '$tcEff'")
              case None       =>
                ToSkyFormat.getOption(tcEff).map(_.map(_.toTelescopeConfig(defaultPurpose)))
                  .toRight(s"Could not parse IFU telescope configs from '$tcEff'")
          telescopeConfigs.flatMap { resolvedTC =>
                PosInt.from(coadds)
                  .leftMap(e => s"Invalid coadds $coadds: $e")
                  .flatMap: coaddsP =>
                    PosInt.from(acqCoadds)
                      .leftMap(e => s"Invalid acq coadds $acqCoadds: $e")
                      .map: acqCoaddsP =>
                        // Explicit acquisition mode (None => AUTO); the sky offset is
                        // present only for an explicit FAINT type (DB CHECK enforced) and
                        // is carried inside the Faint mode. The filter override is separate.
                        val acqSkyOffset: Offset =
                          (acqSkyOffP, acqSkyOffQ)
                            .mapN((p, q) => Offset(Offset.P(p), Offset.Q(q)))
                            .getOrElse(Acquisition.defaultFaintSkyOffset(fpu))
                        val explicitAcqMode: Option[GnirsAcquisitionMode] =
                          acqType.map(GnirsAcquisitionMode.forTypeAndOffset(_, acqSkyOffset))
                        val acq = AcquisitionConfig(explicitAcqMode, acqFilterExp, acqEtm, acqEtmExplicit, acqCoaddsP)
                        val focus = focusMotorSteps.fold(GnirsFocus.Best): n =>
                          GnirsFocus.Custom(GnirsFocusMotorStepsValue.unsafeFrom(n).withUnit[GnirsFocusMotorStep])
                        val sw = CentralWavelengthConfig(centralWav, sciEtm, coaddsP, readModeExp)
                        (sw,
                         Config(
                          filter,
                          deckerEff,
                          fpu,
                          prismEff,
                          gratingEff,
                          NonEmptyList.one(sw),
                          camera,
                          focus,
                          wellDepthEff,
                          resolvedTC,
                          acq,
                          telluricType
                          )
                        )
              }

      override def select(
        which: List[Observation.Id]
      ): F[Map[Observation.Id, Config]] =
        NonEmptyList
          .fromList(which)
          .fold(Map.empty.pure[F]): oids =>
            val af = Statements.selectGnirsSpectroscopy(oids)
            session.prepareR(af.fragment.query(observation_id *: gnirsLS)).use: pq =>
              pq.stream(af.argument, chunkSize = 1024).compile.toList.map: rows =>
                // One row per central wavelength, in the user-specified order.
                // `groupBy` preserves that order within each group.
                rows
                  .groupBy(_._1)
                  .flatMap: (oid, group) =>
                    NonEmptyList.fromList(group.map(_._2)).map: ws =>
                      oid -> group.head._3.copy(wavelengths = ws)
                  .toMap

      /**
       * Pairs each central wavelength with the exposure time mode to resolve for it.
       *
       * The key is the whole entry together with its position, and both halves matter.
       * `ExposureTimeModeService` inserts the resolved modes grouped by distinct
       * exposure time mode, so the position cannot be recovered from the order it hands
       * back; and two entries may now be identical, so nothing else distinguishes them.
       * Coadds and the read mode ride along too, so the child rows can be written from
       * the result alone.  The explicit read mode is dropped from any entry whose
       * resolved exposure time mode is signal-to-noise (see `forResolvedExposureTimeModes`).
       */
      private def resolveKeys(
        ws: NonEmptyList[GnirsCentralWavelengthConfigInput]
      ): NonEmptyList[(WavelengthKey, Option[ExposureTimeMode])] =
        ws.zipWithIndex.map: (w, i) =>
          (WavelengthKey(NonNegShort.unsafeFrom(i.toShort), w), w.exposureTimeMode.toOption)

      private def forResolvedExposureTimeModes(
        r: Map[Observation.Id, (ExposureTimeMode, NonEmptyList[(WavelengthKey, ExposureTimeMode)])]
      ): Map[Observation.Id, (ExposureTimeMode, NonEmptyList[(WavelengthKey, ExposureTimeMode)])] =
        r.view.mapValues: (acq, sci) =>
          (acq, sci.map((k, etm) => (k.copy(config = k.config.forResolvedExposureTimeMode(etm)), etm)))
        .toMap

      private def stripAcquisition[K, E](
        m: Map[Observation.Id, (E, NonEmptyList[(K, E)])]
      ): Map[Observation.Id, NonEmptyList[(K, E)]] =
        m.view.mapValues(_._2).toMap

      private def insertWavelengths(
        etms:    Map[Observation.Id, NonEmptyList[(WavelengthKey, ExposureTimeModeId)]],
        version: ObservingModeRowVersion
      ): F[Unit] =
        NonEmptyList
          .fromList:
            etms.toList.flatMap: (oid, ws) =>
              ws.toList.map: (k, eid) =>
                (oid, k.index, k.config.centralWavelength, k.config.coadds.getOrElse(DefaultCoadds), k.config.explicitReadMode, eid)
          .traverse_ : rs =>
            session.exec(Statements.insertWavelengths(rs, version))

      override def insert(
        input:  GnirsSpectroscopyInput.Create,
        req:    Option[ExposureTimeMode],
        which:  List[Observation.Id]
      )(using Transaction[F]): F[Result[Unit]] =
        val acqEtm: Option[ExposureTimeMode] = input.acquisition.flatMap(_.explicitExposureTimeMode.toOption)
        (for
          _   <- ResultT.liftF:
                   which.traverse: oid =>
                     session.exec(Statements.insertGnirsSpectroscopy(oid, input))
                   .void

          // Resolve the ETMs for acquisition and each central wavelength.  An explicit
          // acquisition ETM wins; otherwise it is derived from the brightness
          // classification, at the first science ETM's wavelength, and the ITC maintains it
          // from there.
          r   <- ResultT(exposureTimeModeService.resolve(
                   "GNIRS Spectroscopy",
                   acqEtm,
                   resolveKeys(input.centralWavelengths),
                   req,
                   which,
                   gnirs.derivedAcquisitionExposureTimeMode(input.acquisition.flatMap(_.explicitAcqType.toOption), _)
                 )).map(forResolvedExposureTimeModes)

          ids <- ResultT.liftF(exposureTimeModeService.insertResolvedAcquisitionAndScience(r, acquisitionIsExplicit = acqEtm.isDefined))
          _   <- ResultT.liftF(insertWavelengths(stripAcquisition(ids), ObservingModeRowVersion.Initial))

          // The 'current' rows need their own ETM rows (each wavelength row backs
          // exactly one ETM), so resolve the science side a second time.
          cur <- ResultT.liftF(exposureTimeModeService.insertResolvedScienceOnly(stripAcquisition(r)))
          _   <- ResultT.liftF(insertWavelengths(cur, ObservingModeRowVersion.Current))
        yield ()).value

      override def delete(which: List[Observation.Id])(using Transaction[F]): F[Unit] =
        Statements.deleteGnirs(which).fold(F.unit)(session.exec)

      /**
       * Replaces the current central wavelength rows and their science ETMs.  The
       * acquisition ETM is user-editable here, so it is left in place and changed
       * only when the input asks for it.
       */
      private def updateWavelengths(
        SET:   GnirsSpectroscopyInput.Edit,
        oids:  NonEmptyList[Observation.Id],
        which: List[Observation.Id]
      )(using Transaction[F]): ResultT[F, Unit] =
        SET.centralWavelengths.fold(ResultT.unit): ws =>
          for
            _   <- ResultT.liftF(session.exec(ImagingStatements.deleteCurrentScienceFiltersAndEtms(CentralWavelengthConfigTableName, oids)))
            r   <- ResultT(exposureTimeModeService.resolve("GNIRS Spectroscopy", none, resolveKeys(ws), none, which)).map(forResolvedExposureTimeModes)
            cur <- ResultT.liftF(exposureTimeModeService.insertResolvedScienceOnly(stripAcquisition(r)))
            _   <- ResultT.liftF(insertWavelengths(cur, ObservingModeRowVersion.Current))
          yield ()

      // Absent leaves the acquisition ETM alone, an explicit mode replaces it, and null
      // reverts it to derived (keeping the current value as a prior until the next ITC
      // pass).  When the acquisition *type* is set explicitly the S/N follows from it with
      // no ITC involvement, so apply that immediately -- but only to a derived row.
      private def updateAcquisitionExposureTimeMode(
        input: GnirsSpectroscopyInput.Edit,
        which: List[Observation.Id]
      )(using Transaction[F]): F[Unit] =
        val etmUpdate =
          input.acquisition.map(_.explicitExposureTimeMode) match
            case Some(Nullable.NonNull(e)) => services.exposureTimeModeService.updateMany(which, ExposureTimeModeRole.Acquisition, e, isExplicit = true)
            case Some(Nullable.Null)       => services.exposureTimeModeService.setDerived(which, ExposureTimeModeRole.Acquisition, gnirs.acquisitionSignalToNoise(GnirsAcquisitionType.Faint))
            case _                         => ().pure[F]

        val snUpdate =
          input.acquisition.flatMap(_.explicitAcqType.toOption).fold(().pure[F]): t =>
            services.exposureTimeModeService.updateDerivedSignalToNoise(which, ExposureTimeModeRole.Acquisition, gnirs.acquisitionSignalToNoise(t))

        etmUpdate *> snUpdate

      // A NonNull telescope-config override of a specific kind must match the persisted FPU.
      // The input validates this against an edited FPU; when the FPU is unchanged we check the
      // persisted observing-mode type here (the DB CHECK is the final backstop).
      private def validateTelescopeConfigKind(
        SET:   GnirsSpectroscopyInput.Edit,
        which: List[Observation.Id]
      ): F[Result[Unit]] =
        val slitOverride = SET.explicitTelescopeConfigsSlit.isPresent
        val ifuOverride  = SET.telescopeConfigsIfu.isDefined
        if SET.fpu.isDefined || !(slitOverride || ifuOverride) then Result.unit.pure[F]
        else
          NonEmptyList.fromList(which).fold(Result.unit.pure[F]): oids =>
            val af = Statements.selectObservingModeTypes(oids)
            session.prepareR(af.fragment.query(observing_mode_type)).use: pq =>
              pq.stream(af.argument, chunkSize = 1024).compile.toList
            .map: types =>
              if slitOverride && types.exists(_ =!= ObservingModeType.GnirsLongSlit) then
                OdbError.InvalidArgument("'slit.explicitTelescopeConfigs' is only valid with a long-slit FPU.".some).asFailure
              else if ifuOverride && types.exists(_ =!= ObservingModeType.GnirsIfu) then
                OdbError.InvalidArgument("'ifu.telescopeConfigs' is only valid with an IFU FPU.".some).asFailure
              else Result.unit

      /**
       * A telluric calibration's science exposure time modes are edited in place, one per
       * current central wavelength row, so the rows keep their ids and a null entry can
       * revert to the derived value.
       */
      private def updateTelluricWavelengths(
        ws:  NonEmptyList[GnirsCentralWavelengthConfigInput],
        oid: Observation.Id
      )(using Transaction[F]): ResultT[F, Unit] =
        // Whether an entry sets `field`.  Only a time-and-count entry can: under a
        // signal-to-noise mode the binding forces coadds to 1, and a science
        // observation drops the read mode, so the value is ignored there.
        def userSet(field: GnirsCentralWavelengthConfigInput => Boolean): Boolean =
          ws.exists: w =>
            field(w) && !w.exposureTimeMode.toOption.exists:
              case ExposureTimeMode.SignalToNoiseMode(_, _) => true
              case _                                        => false

        for
          _    <- ResultT.fromResult:
                    if userSet(_.coadds.isDefined) then
                      OdbError.InvalidArgument(
                        s"The coadds of telluric calibration $oid cannot be edited.".some
                      ).asFailure
                    else Result.unit
          _    <- ResultT.fromResult:
                    if userSet(_.explicitReadMode.isDefined) then
                      OdbError.InvalidArgument(
                        s"The read mode of telluric calibration $oid cannot be edited.".some
                      ).asFailure
                    else Result.unit
          rows <- ResultT.liftF(session.execute(Statements.SelectCurrentWavelengthRows)(oid))
          _    <- ResultT.fromResult:
                    if rows.map(_._1) === ws.toList.map(_.centralWavelength) then Result.unit
                    else OdbError.InvalidArgument(
                      (s"The central wavelengths of telluric calibration $oid cannot be edited; " +
                        "submit its current wavelengths in order.").some
                    ).asFailure
          _    <- ResultT.liftF:
                    rows.zip(ws.toList).traverse_ : (row, w) =>
                      val (_, eid) = row
                      w.exposureTimeMode.fold(
                        exposureTimeModeService
                          .setDerivedOne(eid, TelluricETMHelpers.DerivedSignalToNoise),
                        ().pure[F],
                        exposureTimeModeService.setExplicit(eid, _)
                      )
          _    <- ResultT.liftF(TelluricETMHelpers.requeueScienceCalc(List(oid)))
                    .whenA(ws.exists(_.exposureTimeMode.isNull))
        yield ()

      override def update(
        SET:   GnirsSpectroscopyInput.Edit,
        which: List[Observation.Id]
      )(using Transaction[F]): F[Result[Unit]] =
        NonEmptyList.fromList(which).fold(Result.unit.pure[F]): _ =>
          (for
            // Only an ETM-only edit admits tellurics, so no lookup is needed otherwise.
            inPlace   <- ResultT.liftF:
                           if SET.isScienceExposureTimeModeOnly then
                             calibrationCalcService
                               .telluricScience(which)
                               .map(t => which.filter(t.contains))
                           else Nil.pure[F]
            others: List[Observation.Id] =
                         which.filterNot(inPlace.contains)
            reverts: Boolean =
                         SET.centralWavelengths.exists(_.exists(_.exposureTimeMode.isNull))
            _         <- ResultT.fromResult:
                           if reverts && others.nonEmpty then
                             TelluricETMHelpers.notATelluric(others).asFailure
                           else Result.unit
            _         <- (SET.centralWavelengths, NonEmptyList.fromList(inPlace)).tupled.traverse_ : (ws, oids) =>
                           oids.traverse_(updateTelluricWavelengths(ws, _))
            _         <- NonEmptyList.fromList(others).traverse_ : oids =>
                           for
                             _ <- ResultT(validateTelescopeConfigKind(SET, others))
                             _ <- ResultT.liftF(updateAcquisitionExposureTimeMode(SET, others))
                             _ <- updateWavelengths(SET, oids, others)
                             _ <- ResultT.liftF(Statements.updateGnirsSpectroscopy(SET, others).fold(F.unit)(session.exec))
                           yield ()
          yield ()).value

      override def clone(
        originalId: Observation.Id,
        newId:      Observation.Id,
        etms:       List[(ExposureTimeModeId, ExposureTimeModeId)]
      )(using Transaction[F]): F[Unit] =
        session.exec(Statements.cloneGnirs(originalId, newId)) *>
          session.exec(Statements.cloneWavelengths(originalId, newId, etms)).unlessA(etms.isEmpty)

      override def resetTelluricConfig(oid: Observation.Id)(using Transaction[F]): F[Unit] =
        session.exec(Statements.applyGnirsTelluricDefaults(oid, HighResolutionIfuTelluricConfigs))

      override def collapseTelluricWavelengths(oid: Observation.Id)(using Transaction[F]): F[Unit] =
        session.execute(Statements.RaiseWavelengthCoaddsToGroupMax)(oid) *>
          session.execute(Statements.DeleteSurplusWavelengthEtms)(oid).flatMap:
            case Completion.Delete(0) => F.unit
            // Two steps: the primary key is checked per row, so a direct renumber can collide.
            case _                    =>
              session.execute(Statements.ShiftWavelengthIndices)(oid) *>
                session.execute(Statements.RenumberWavelengthIndices)(oid).void

  object Statements:

    def selectGnirsSpectroscopy(observationIds: NonEmptyList[Observation.Id]): AppliedFragment =
      sql"""
        SELECT
          ls.c_observation_id,
          w.c_central_wavelength,
          sci.c_exposure_time_mode,
          sci.c_signal_to_noise_at,
          sci.c_signal_to_noise,
          sci.c_exposure_time,
          sci.c_exposure_count,
          w.c_coadds,
          w.c_read_mode,
          ls.c_grating_effective,
          ls.c_prism_effective,
          ls.c_camera,
          ls.c_fpu_slit,
          ls.c_fpu_ifu,
          ls.c_filter,
          ls.c_decker_effective,
          ls.c_well_depth_effective,
          ls.c_focus_motor_steps,
          ls.c_slit_offset_mode_effective,
          ls.c_telescope_configs_effective,
          ls.c_acq_type,
          ls.c_acq_coadds,
          ls.c_acq_filter,
          ls.c_acq_sky_offset_p,
          ls.c_acq_sky_offset_q,
          acq.c_exposure_time_mode,
          acq.c_signal_to_noise_at,
          acq.c_signal_to_noise,
          acq.c_exposure_time,
          acq.c_exposure_count,
          acq.c_is_explicit,
          ls.c_telluric_type
        FROM v_gnirs_spectroscopy ls
        JOIN t_gnirs_central_wavelength_config w
           ON w.c_observation_id = ls.c_observation_id
          AND w.c_version = 'current'
        JOIN t_exposure_time_mode sci
           ON sci.c_exposure_time_mode_id = w.c_exposure_time_mode_id
        LEFT JOIN t_exposure_time_mode acq
           ON acq.c_observation_id = ls.c_observation_id
          AND acq.c_role = 'acquisition'
      """(Void) |+|
      void"WHERE ls.c_observation_id IN (" |+|
        observationIds.map(sql"$observation_id").intercalate(void",") |+|
      void") ORDER BY ls.c_observation_id, w.c_index"

    // None => no explicit acquisition type; resolved from the exposure time at
    // sequence-generation time (mirrors read mode handling).
    private def explicitAcqType(input: GnirsSpectroscopyInput.Create): Option[GnirsAcquisitionType] =
      input.acquisition.flatMap(_.explicitAcqType.toOption)

    val InsertGnirsSpectroscopy: Fragment[(
      Observation.Id,
      // observing mode type (gnirs_long_slit for slit, gnirs_ifu for ifu)
      ObservingModeType,
      // initial mirror
      GnirsGrating,
      GnirsPrism,
      // camera/fpu/filter
      GnirsCamera,
      GnirsFpu.Spectroscopy,
      GnirsFilter,
      // explicit overrides (all nullable)
      Option[GnirsDecker],
      Option[GnirsGrating],   // explicit grating
      Option[GnirsPrism],     // explicit prism
      Option[Int],            // focus_motor_steps
      Option[GnirsWellDepth],
      // telescope configs (nullable = use default)
      Option[SlitOffsetMode],
      Option[String],
      // acquisition inline columns
      Option[GnirsAcquisitionType], // None => automatic
      Int,
      Option[GnirsFilter],    // explicit acq filter (None => computed default)
      Option[Long],           // acq_sky_offset_p in µas
      Option[Long],           // acq_sky_offset_q in µas
      TelluricType            // telluric type
    )] =
      sql"""
        INSERT INTO t_gnirs_spectroscopy (
          c_observation_id,
          c_program_id,
          c_observing_mode_type,
          c_initial_grating,
          c_initial_prism,
          c_camera,
          c_initial_camera,
          c_fpu_slit,
          c_fpu_ifu,
          c_initial_fpu_slit,
          c_initial_fpu_ifu,
          c_filter,
          c_initial_filter,
          c_decker,
          c_grating,
          c_prism,
          c_focus_motor_steps,
          c_well_depth,
          c_slit_offset_mode,
          c_telescope_configs,
          c_acq_type,
          c_acq_coadds,
          c_acq_filter,
          c_acq_sky_offset_p,
          c_acq_sky_offset_q,
          c_telluric_type
        )
        SELECT
          $observation_id,
          c_program_id,
          $observing_mode_type,
          $gnirs_grating,
          $gnirs_prism,
          $gnirs_camera,
          $gnirs_camera,
          $gnirs_fpu_spectroscopy,
          $gnirs_fpu_spectroscopy,
          $gnirs_filter,
          $gnirs_filter,
          ${gnirs_decker.opt},
          ${gnirs_grating.opt},
          ${gnirs_prism.opt},
          ${int4.opt},
          ${gnirs_well_depth.opt},
          ${slit_offset_mode.opt},
          ${text.opt},
          ${gnirs_acquisition_type.opt},
          $int4,
          ${gnirs_filter.opt},
          ${int8.opt},
          ${int8.opt},
          $telluric_type
        FROM t_observation
        WHERE c_observation_id = $observation_id
      """.contramap {
        (oid, obsModeType, initGrating, initPrism, camera, fpu, filter,
         decker, explGrating, explPrism, focus,
         wellDepth, slitMode, offsets,
         acqType, acqCoadds, acqFilter, acqSkyOffP, acqSkyOffQ, telluricType) =>
          // fpu appears twice (current + initial); the spectroscopy codec expands each
          // into the (c_fpu_slit, c_fpu_ifu) column pair.
          (oid, obsModeType, initGrating, initPrism, camera, camera, fpu, fpu,
           filter, filter, decker,
           explGrating, explPrism, focus, wellDepth,
           slitMode, offsets,
           acqType, acqCoadds, acqFilter, acqSkyOffP, acqSkyOffQ, telluricType, oid)
      }

    def insertGnirsSpectroscopy(
      observationId: Observation.Id,
      input:         GnirsSpectroscopyInput.Create
    ): AppliedFragment =
      // Slit configs persist (offset mode, JSON); IFU configs persist as JSON with a NULL mode.
      // IFU configs are always seeded: the provided value, or the FPU's default preset.
      val explicitSlitTC = input.explicitTelescopeConfigsSlit.map(SlitTelescopeConfigsFormat.reverseGet)
      val explicitSlitMode = explicitSlitTC.map(_._1)
      val ifuTcJson: Option[String] =
        input.fpu match
          case GnirsFpu.Spectroscopy.Ifu(ifu) =>
            ToSkyFormat.reverseGet(input.telescopeConfigsIfu.getOrElse(defaultIfuTelescopeConfigs(ifu))).some
          case GnirsFpu.Spectroscopy.Slit(_)  => none
      val explicitTcJson   = explicitSlitTC.map(_._2).orElse(ifuTcJson)
      val acqSkyOffP = input.acquisition.flatMap(_.skyOffset).map(o => Angle.microarcseconds.get(o.p.toAngle))
      val acqSkyOffQ = input.acquisition.flatMap(_.skyOffset).map(o => Angle.microarcseconds.get(o.q.toAngle))
      InsertGnirsSpectroscopy.apply(
        observationId,
        input.observingModeType,
        input.grating,
        input.prism,
        input.camera,
        input.fpu,
        input.filter,
        input.explicitDecker,
        input.explicitGrating,
        input.explicitPrism,
        input.explicitFocusMotorSteps,
        input.explicitWellDepth,
        explicitSlitMode,
        explicitTcJson,
        explicitAcqType(input),
        input.acquisition.flatMap(_.coadds).map(_.value).getOrElse(1),
        input.acquisition.flatMap(_.explicitFilter.toOption),
        acqSkyOffP,
        acqSkyOffQ,
        input.telluricType
      )

    def selectObservingModeTypes(oids: NonEmptyList[Observation.Id]): AppliedFragment =
      void"SELECT DISTINCT c_observing_mode_type FROM t_gnirs_spectroscopy WHERE " |+| observationIdIn(oids)

    def deleteGnirs(which: List[Observation.Id]): Option[AppliedFragment] =
      NonEmptyList.fromList(which).map: oids =>
        void"DELETE FROM ONLY t_gnirs_spectroscopy " |+|
          void"WHERE " |+| observationIdIn(oids)

    private def gnirsUpdates(SET: GnirsSpectroscopyInput.Edit): Option[NonEmptyList[AppliedFragment]] =
      val upFilter       = sql"c_filter             = ${gnirs_filter.opt}"
      // FPU edits set the matching column only. Switching kind (slit<->ifu) would also
      // require changing the observation's mode type, so it is not supported here: a
      // cross-kind edit leaves both columns populated and fails the exactly-one CHECK.
      def fpuUpdates(fpu: GnirsFpu.Spectroscopy): AppliedFragment =
        fpu match
          case GnirsFpu.Spectroscopy.Slit(s) => sql"c_fpu_slit = $gnirs_fpu_slit".apply(s)
          case GnirsFpu.Spectroscopy.Ifu(i)  => sql"c_fpu_ifu  = $gnirs_fpu_ifu".apply(i)
      val upCamera       = sql"c_camera             = ${gnirs_camera.opt}"
      val upDecker       = sql"c_decker             = ${gnirs_decker.opt}"
      val upFocus        = sql"c_focus_motor_steps  = ${int4.opt}"
      val upWellDepth    = sql"c_well_depth         = ${gnirs_well_depth.opt}"
      val upGrating      = sql"c_grating            = ${gnirs_grating.opt}"
      val upPrism        = sql"c_prism              = ${gnirs_prism.opt}"
      val upSlitMode     = sql"c_slit_offset_mode   = ${slit_offset_mode.opt}"
      val upOffsets      = sql"c_telescope_configs  = ${text.opt}"
      val upTelluricType = sql"c_telluric_type      = $telluric_type"

      // Acquisition inline (non-ETM) column updates
      val upAcqType      = sql"c_acq_type = ${gnirs_acquisition_type.opt}"
      val upAcqCoadds    = sql"c_acq_coadds    = $int4_pos"
      val upAcqFilter    = sql"c_acq_filter    = ${gnirs_filter.opt}"
      val upAcqSkyOffP   = sql"c_acq_sky_offset_p  = ${int8.opt}"
      val upAcqSkyOffQ   = sql"c_acq_sky_offset_q  = ${int8.opt}"

      // Slit and IFU configs are mutually exclusive (input-validated) and share the
      // (c_slit_offset_mode, c_telescope_configs) columns. Slit explicit is clearable
      // (Nullable); IFU is a plain value with a NULL mode (Option: set or leave unedited).
      val upTelescope: Option[List[AppliedFragment]] =
        SET.explicitTelescopeConfigsSlit.toOptionOption.map:
          case Some(tc) =>
            val (mode, off) = SlitTelescopeConfigsFormat.reverseGet(tc)
            List(upSlitMode(Some(mode)), upOffsets(Some(off)))
          case None =>
            List(upSlitMode(None), upOffsets(None))
        .orElse:
          SET.telescopeConfigsIfu.map: cs =>
            List(upOffsets(Some(ToSkyFormat.reverseGet(cs))))

      // Acquisition sub-field updates (exposureTimeMode is handled separately via
      // updateExposureTimeModes). The acquisition type and sky offset are coupled:
      // input validation guarantees a sky offset is present iff the explicit type is
      // FAINT, so whenever the type is (re)set we rewrite the offset columns too —
      // the provided offset for FAINT, NULL otherwise. When the type is left
      // unchanged we touch neither (and no orphan offset can be supplied).
      val acqUpdates: List[AppliedFragment] =
        SET.acquisition.toList.flatMap: acq =>
          val typeAndOffset: List[AppliedFragment] =
            acq.explicitAcqType.toOptionOption match
              case Some(tOpt) =>
                List(
                  upAcqType(tOpt),
                  upAcqSkyOffP(acq.skyOffset.map(o => Angle.microarcseconds.get(o.p.toAngle))),
                  upAcqSkyOffQ(acq.skyOffset.map(o => Angle.microarcseconds.get(o.q.toAngle)))
                )
              case None       =>
                Nil
          List(
            acq.coadds.map(upAcqCoadds),
            acq.explicitFilter.toOptionOption.map(upAcqFilter)
          ).flatten ++ typeAndOffset

      val ups: List[AppliedFragment] = List(
        SET.filter.map(f => upFilter(Some(f))),
        SET.fpu.map(fpuUpdates),
        SET.camera.map(c => upCamera(Some(c))),
        SET.explicitDecker.toOptionOption.map(upDecker),
        SET.explicitFocusMotorSteps.toOptionOption.map(upFocus),
        SET.explicitWellDepth.toOptionOption.map(upWellDepth),
        SET.explicitGrating.toOptionOption.orElse(SET.grating.toOptionOption).map(upGrating),
        SET.explicitPrism.toOptionOption.orElse(SET.prism.toOptionOption).map(upPrism),
        SET.telluricType.map(upTelluricType)
      ).flatten ++ upTelescope.toList.flatten ++ acqUpdates

      NonEmptyList.fromList(ups)

    def updateGnirsSpectroscopy(
      SET: GnirsSpectroscopyInput.Edit,
      which: List[Observation.Id]
    ): Option[AppliedFragment] =
      for
        us   <- gnirsUpdates(SET)
        oids <- NonEmptyList.fromList(which)
      yield
        void"UPDATE t_gnirs_spectroscopy " |+|
          void"SET " |+| us.intercalate(void", ") |+| void" " |+|
          void"WHERE " |+| observationIdIn(oids)

    // Reset `oid` to calibration defaults by clearing, for a telluric, the
    // explicit read mode of each central wavelength and, for long slit, any
    // explicit offset override.  v_gnirs_spectroscopy computes the long slit
    // telluric pattern itself, role-aware; IFU offsets have no derived default,
    // so they stay.
    def applyGnirsTelluricDefaults(
      oid:                 Observation.Id,
      ifuTelluricConfigs:  Option[NonEmptyList[TelescopeConfigSpec]]
    ): AppliedFragment =
      sql"""
        WITH read_mode_reset AS (
          UPDATE t_gnirs_central_wavelength_config
          SET    c_read_mode = NULL
          WHERE  c_observation_id = $observation_id
            AND  c_read_mode IS NOT NULL
            AND  is_telluric_calibration(c_observation_id)
        )
        UPDATE t_gnirs_spectroscopy
        SET
          c_slit_offset_mode  = CASE WHEN c_observing_mode_type = 'gnirs_ifu' THEN c_slit_offset_mode  END,
          c_telescope_configs = CASE
                                  WHEN c_observing_mode_type <> 'gnirs_ifu' THEN NULL
                                  WHEN c_fpu_ifu = 'HighResolution'         THEN COALESCE(${text.opt}, c_telescope_configs)
                                  ELSE c_telescope_configs
                                END
        WHERE c_observation_id = $observation_id
      """.apply(oid, ifuTelluricConfigs.map(ToSkyFormat.reverseGet), oid)

    val RaiseWavelengthCoaddsToGroupMax: Command[Observation.Id] =
      sql"""
        UPDATE t_gnirs_central_wavelength_config w
           SET c_coadds = m.c_coadds
          FROM (
            SELECT c_version, c_central_wavelength, MAX(c_coadds) AS c_coadds
              FROM t_gnirs_central_wavelength_config
             WHERE c_observation_id = $observation_id
             GROUP BY c_version, c_central_wavelength
          ) m
         WHERE w.c_observation_id     = $observation_id
           AND w.c_version            = m.c_version
           AND w.c_central_wavelength = m.c_central_wavelength
           AND w.c_coadds            <> m.c_coadds
      """.command.contramap(oid => (oid, oid))

    // Wavelength rows cascade from their exposure time modes.
    val DeleteSurplusWavelengthEtms: Command[Observation.Id] =
      sql"""
        DELETE FROM t_exposure_time_mode e
         USING t_gnirs_central_wavelength_config w
         WHERE e.c_exposure_time_mode_id = w.c_exposure_time_mode_id
           AND w.c_observation_id = $observation_id
           AND EXISTS (
             SELECT 1
               FROM t_gnirs_central_wavelength_config k
              WHERE k.c_observation_id     = w.c_observation_id
                AND k.c_version            = w.c_version
                AND k.c_central_wavelength = w.c_central_wavelength
                AND k.c_index              < w.c_index
           )
      """.command

    val ShiftWavelengthIndices: Command[Observation.Id] =
      sql"""
        UPDATE t_gnirs_central_wavelength_config
           SET c_index = c_index + 16384
         WHERE c_observation_id = $observation_id
      """.command

    val RenumberWavelengthIndices: Command[Observation.Id] =
      sql"""
        UPDATE t_gnirs_central_wavelength_config w
           SET c_index = n.c_new_index
          FROM (
            SELECT c_version,
                   c_index,
                   (ROW_NUMBER() OVER (PARTITION BY c_version ORDER BY c_index) - 1)::smallint AS c_new_index
              FROM t_gnirs_central_wavelength_config
             WHERE c_observation_id = $observation_id
          ) n
         WHERE w.c_observation_id = $observation_id
           AND w.c_version        = n.c_version
           AND w.c_index          = n.c_index
      """.command.contramap(oid => (oid, oid))

    def cloneGnirs(originalId: Observation.Id, newId: Observation.Id): AppliedFragment =
      sql"""
        INSERT INTO t_gnirs_spectroscopy (
          c_observation_id, c_program_id, c_observing_mode_type,
          c_grating, c_prism,
          c_initial_grating, c_initial_prism,
          c_camera, c_initial_camera,
          c_fpu_slit, c_fpu_ifu, c_initial_fpu_slit, c_initial_fpu_ifu,
          c_filter, c_initial_filter,
          c_decker, c_focus_motor_steps, c_well_depth,
          c_slit_offset_mode, c_telescope_configs,
          c_acq_type, c_acq_coadds, c_acq_filter,
          c_acq_sky_offset_p, c_acq_sky_offset_q,
          c_telluric_type
        )
        SELECT
          $observation_id,
          (SELECT c_program_id FROM t_observation WHERE c_observation_id = $observation_id),
          c_observing_mode_type,
          c_grating, c_prism,
          c_initial_grating, c_initial_prism,
          c_camera, c_initial_camera,
          c_fpu_slit, c_fpu_ifu, c_initial_fpu_slit, c_initial_fpu_ifu,
          c_filter, c_initial_filter,
          c_decker, c_focus_motor_steps, c_well_depth,
          c_slit_offset_mode, c_telescope_configs,
          c_acq_type, c_acq_coadds, c_acq_filter,
          c_acq_sky_offset_p, c_acq_sky_offset_q,
          c_telluric_type
        FROM t_gnirs_spectroscopy
        WHERE c_observation_id = $observation_id
      """.apply(newId, newId, originalId)

    /** Inserts the central wavelength rows for one row version. */
    def insertWavelengths(
      rows:    NonEmptyList[(Observation.Id, NonNegShort, Wavelength, PosInt, Option[GnirsReadMode], ExposureTimeModeId)],
      version: ObservingModeRowVersion
    ): AppliedFragment =
      val insertInto: AppliedFragment =
        void"""
          INSERT INTO t_gnirs_central_wavelength_config (
            c_observation_id,
            c_index,
            c_central_wavelength,
            c_version,
            c_coadds,
            c_read_mode,
            c_exposure_time_mode_id
          ) VALUES
        """

      val values =
        rows.map: (oid, idx, wav, coadds, readMode, eid) =>
          sql"($observation_id, $int2_nonneg, $wavelength_pm, $observing_mode_row_version, $int4_pos, ${gnirs_read_mode.opt}, $exposure_time_mode_id)"(
            oid, idx, wav, version, coadds, readMode, eid
          )

      insertInto |+| values.intercalate(void", ")

    val SelectCurrentWavelengthRows: Query[Observation.Id, (Wavelength, ExposureTimeModeId)] =
      sql"""
        SELECT c_central_wavelength, c_exposure_time_mode_id
        FROM   t_gnirs_central_wavelength_config
        WHERE  c_observation_id = $observation_id
          AND  c_version = 'current'::e_observing_mode_row_version
        ORDER BY c_index
      """.query(wavelength_pm *: exposure_time_mode_id)

    /**
     * Copies the central wavelength rows to a cloned observation, remapping each
     * to its cloned exposure time mode row.
     */
    def cloneWavelengths(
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
        INSERT INTO t_gnirs_central_wavelength_config (
          c_observation_id,
          c_index,
          c_central_wavelength,
          c_version,
          c_coadds,
          c_read_mode,
          c_exposure_time_mode_id,
          c_role
        )
        SELECT
          $observation_id,
          w.c_index,
          w.c_central_wavelength,
          w.c_version,
          w.c_coadds,
          w.c_read_mode,
          e.new_exposure_time_mode_id,
          w.c_role
        FROM t_gnirs_central_wavelength_config w
        JOIN etm_map e ON e.old_exposure_time_mode_id = w.c_exposure_time_mode_id
        WHERE w.c_observation_id = $observation_id
      """.apply(etms.map(_._1), etms.map(_._2), newId, originalId)
