// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.util

import cats.data.NonEmptyList
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegBigDecimal
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.NonNegLong
import eu.timepit.refined.types.numeric.NonNegShort
import eu.timepit.refined.types.numeric.PosBigDecimal
import eu.timepit.refined.types.numeric.PosLong
import eu.timepit.refined.types.numeric.PosShort
import eu.timepit.refined.types.string.NonEmptyString
import io.circe.syntax.*
import lucuma.ags.GuideStarName
import lucuma.core.data.EmailAddress
import lucuma.core.enums.*
import lucuma.core.enums.GroupConstraintsType
import lucuma.core.enums.ImagingCapability
import lucuma.core.enums.ImagingVariantType
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.ProposalSummaryGenerationState
import lucuma.core.math.Angle
import lucuma.core.math.BoundedInterval
import lucuma.core.math.Coordinates
import lucuma.core.math.Declination
import lucuma.core.math.Epoch
import lucuma.core.math.Offset
import lucuma.core.math.Parallax
import lucuma.core.math.ProperMotion
import lucuma.core.math.RadialVelocity
import lucuma.core.math.RightAscension
import lucuma.core.math.SignalToNoise
import lucuma.core.math.Wavelength
import lucuma.core.model.*
import lucuma.core.model.IsUserDefinedTelluric
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.core.model.group.GroupProgress
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.CalibrationDigest
import lucuma.core.model.sequence.CalibrationEstimate
import lucuma.core.model.sequence.CategorizedTime
import lucuma.core.model.sequence.Dataset
import lucuma.core.model.sequence.DatasetReference
import lucuma.core.model.sequence.ExecutionDigest
import lucuma.core.model.sequence.SequenceDigest
import lucuma.core.model.sequence.SetupTime
import lucuma.core.model.sequence.Step
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.StepDigest
import lucuma.core.model.sequence.StepDigests
import lucuma.core.model.sequence.StepViolation
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.TimeChargeCorrection
import lucuma.core.optics.Format
import lucuma.core.util.CalculationState
import lucuma.core.util.DateInterval
import lucuma.core.util.Enumerated
import lucuma.core.util.Gid
import lucuma.core.util.IdempotencyKey
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp
import lucuma.core.util.TimestampInterval
import lucuma.core.util.Uid
import lucuma.odb.data.ArchiveDuplication
import lucuma.odb.data.AtomExecutionState
import lucuma.odb.data.BlindOffsetType
import lucuma.odb.data.CalibrationWorkType
import lucuma.odb.data.DatabaseOperation
import lucuma.odb.data.EmailId
import lucuma.odb.data.ExecutionEventType
import lucuma.odb.data.ExposureTimeModeId
import lucuma.odb.data.ExposureTimeModeRole
import lucuma.odb.data.ExposureTimeModeType
import lucuma.odb.data.Extinction
import lucuma.odb.data.Md5Hash
import lucuma.odb.data.ObservingModeRowVersion
import lucuma.odb.data.OdbError
import lucuma.odb.data.PosAngleConstraintMode
import lucuma.odb.data.StepExecutionState
import lucuma.odb.data.SummaryStyle
import lucuma.odb.data.Tag
import lucuma.odb.data.TimeCharge.DiscountDiscriminator
import lucuma.odb.data.TimingWindowEndTypeEnum
import lucuma.odb.data.TooTrigger
import lucuma.odb.data.TooTriggerStatus
import lucuma.odb.data.UnattributedTimeReason
import lucuma.odb.data.UnchargedTimeCategory
import lucuma.odb.data.UserType
import lucuma.odb.json.all.query.given
import lucuma.odb.sequence.data.VisitOrigin
import lucuma.odb.service.ObservationWorkflowService
import lucuma.odb.syntax.exposureTimeMode.*
import monocle.Prism
import skunk.*
import skunk.circe.codec.json.*
import skunk.codec.all.*
import skunk.data.Arr
import skunk.data.Type
import spire.math.interval.Closed
import spire.math.interval.Open
import spire.math.interval.ValueBound

import scala.collection.immutable.SortedSet
import scala.util.control.Exception
import scala.util.matching.Regex


// Codecs for some atomic types.
trait Codecs extends CoreCodecs {

  /** Codec for an array of an enumerated type. */
  def _enumerated[A](tpe: Type)(implicit ev: Enumerated[A]): Codec[List[A]] =
    Codec
      .array[A](ev.tag, s => ev.fromTag(s).toRight(s"${tpe.name}: no such element '$s'"), tpe)
      .imap[List[A]](_.flattenTo(List))(Arr.fromFoldable)

  private def codecFromFormat[A](format: Format[String, A], tpe: Type): Codec[A] =
    codecFromPrism[A](Prism[String, A](format.getOption)(format.reverseGet), tpe)

  private def codecFromPrism[A](prism: Prism[String, A], tpe: Type): Codec[A] =
    Codec.simple(
      prism.reverseGet,
      s => prism.getOption(s).toRight(s"Invalid: $s"),
      tpe
    )

  def gid[A](implicit ev: Gid[A]): Codec[A] =
    GidCodec(codecFromPrism(ev.fromString, Type.varchar))

  /** Marks a column as holding ids, which sort as the numbers they encode and not as text. */
  final case class GidCodec[A](codec: Codec[A]) extends Codec[A]:
    export codec.*
    override def opt: Codec[Option[A]] = GidCodec(codec.opt)

  /** Codec for an array of ids, so that a list of any length binds as one parameter. */
  def _gid[A](implicit ev: Gid[A]): Codec[List[A]] =
    Codec
      .array[A](ev.fromString.reverseGet, s => ev.fromString.getOption(s).toRight(s"Invalid id: $s"), Type("_varchar", List(Type.varchar)))
      .imap[List[A]](_.flattenTo(List))(Arr.fromFoldable)

  def uid[A](implicit ev: Uid[A]): Codec[A] =
    codecFromPrism(ev.fromString, Type.varchar)

  final case class DomainCodec[A](domainName: String, codec: Codec[A]) extends Codec[A]:
    export codec.* // delegate everything!

  extension [A](c: Codec[A]) def withDomain(name: String): Codec[A] =
    DomainCodec(name, c)

  val int4range: Codec[BoundedInterval[Int]] = {
    val intPair             = raw"([+-]?\d+),([+-]?\d+)"
    val OpenOpen: Regex     = raw"\($intPair\)".r
    val OpenClosed: Regex   = raw"\($intPair\]".r
    val ClosedOpen: Regex   = raw"\[$intPair\)".r
    val ClosedClosed: Regex = raw"\[$intPair\]".r

    Codec.simple(
      { bi =>
        val lower = bi.lowerBound match {
          case Open(low)   => s"($low"
          case Closed(low) => s"[$low"
        }
        val upper = bi.upperBound match {
          case Open(hi)   => s"$hi)"
          case Closed(hi) => s"$hi]"
        }
        s"$lower,$upper"
      },
      { s =>
        def parseInt(s: String): Option[Int] =
          Exception.nonFatalCatch.opt(s.toInt)

        def mk(l: String, h: String, f: (Int, Int) => Option[BoundedInterval[Int]]): Option[BoundedInterval[Int]] =
          (parseInt(l), parseInt(h)).flatMapN(f)

        val bi = s match {
          case OpenOpen(l, h)     => mk(l, h, BoundedInterval.open)
          case OpenClosed(l, h)   => mk(l, h, BoundedInterval.openLower)
          case ClosedOpen(l, h)   => mk(l, h, BoundedInterval.openUpper)
          case ClosedClosed(l, h) => mk(l, h, BoundedInterval.closed)
          case _                  => none
        }
        bi.toRight(s"Invalid BoundedInterval: $s")
      },
      Type.int4range
    )
  }

  val air_mass_range_value: Codec[PosBigDecimal] =
    numeric(3, 2).eimap(PosBigDecimal.from)(_.value)

  val air_mass_range: Codec[ElevationRange.ByAirMass] =
    (air_mass_range_value ~ air_mass_range_value).eimap { case (min, max) =>
      for {
        n <- AirMassBound.fromBigDecimal(min.value)
        x <- AirMassBound.fromBigDecimal(max.value)
        a <- ElevationRange.ByAirMass.FromOrderedBounds.getOption((n, x)).toRight(s"air mass min and max out of order: ($min, $max)")
      } yield a
    } { a =>
      (PosBigDecimal.unsafeFrom(a.min.toBigDecimal), PosBigDecimal.unsafeFrom(a.max.toBigDecimal))
    }

  val air_mass: Codec[AirMass] =
    numeric(3, 2).eimap(AirMass.from)(AirMass.From.reverseGet)

  val angle_µas: Codec[Angle] =
    int8.imap(Angle.microarcseconds.reverseGet)(Angle.microarcseconds.get)

  val _angle_µas: Codec[Arr[Angle]] =
    Codec.array(
      a => Angle.microarcseconds.get(a).toString,
      safe(s => Angle.microarcseconds.reverseGet(s.toLong)),
      Type("_d_angle_µas", List(Type("d_angle_µas")))
    )

  val angle_µas_list: Codec[List[Angle]] =
    _angle_µas.imap(_.toList)(l => Arr.fromFoldable(l))

  val arc_type: Codec[ArcType] =
    enumerated[ArcType](Type("e_arc_type"))


  val atom_execution_state: Codec[AtomExecutionState] =
    enumerated[AtomExecutionState](Type.varchar)

  val atom_id: Codec[Atom.Id] =
    uid[Atom.Id]

  val atom_stage: Codec[AtomStage] =
    enumerated(Type("e_atom_stage"))

  val attachment_id: Codec[Attachment.Id] =
    gid[Attachment.Id]

  val attachment_type: Codec[AttachmentType] =
    enumerated(Type("e_attachment_type"))

  val blind_offset_type: Codec[BlindOffsetType] =
    enumerated(Type("e_blind_offset_type"))

  val breakpoint: Codec[Breakpoint] =
    enumerated(Type("e_breakpoint"))

  val catalog_name: Codec[CatalogName] =
    enumerated(Type("e_catalog_name"))

  val cfp_id: Codec[CallForProposals.Id] =
    gid[CallForProposals.Id]

  val gemini_proposal_type: Codec[GeminiCallForProposalsType] =
    enumerated(Type("e_gemini_proposal_type"))

  val charge_class: Codec[ChargeClass] =
    enumerated(Type("e_charge_class"))

  val cloud_extinction_preset: Codec[CloudExtinction.Preset] =
    enumerated[CloudExtinction.Preset](Type.varchar)

  val conditions_expectation_type: Codec[ConditionsExpectationType] =
    enumerated[ConditionsExpectationType](Type.varchar)

  val conditions_measurement_source: Codec[ConditionsMeasurementSource] =
    enumerated[ConditionsMeasurementSource](Type.varchar)

  val dataset_id: Codec[Dataset.Id] =
    gid[Dataset.Id]

  val dataset_qa_state: Codec[DatasetQaState] =
    enumerated(Type("e_dataset_qa_state"))

  val dataset_reference: Codec[DatasetReference] =
    text.eimap(
      s => DatasetReference.fromString.getOption(s).toRight(s"Invalid dataset reference: $s"))(
      DatasetReference.fromString.reverseGet
    )

  val dataset_stage: Codec[DatasetStage] =
    enumerated(Type("e_dataset_stage"))

  val date_interval: Codec[DateInterval] =
    (date *: date).imap { case (min, max) =>
      DateInterval.between(min, max)
    } { interval => (interval.start, interval.end) }

  val declination: Codec[Declination] =
    angle_µas.eimap(
      a => Declination.fromAngle.getOption(a).toRight(s"Invalid declination: $a"))(
      Declination.fromAngle.reverseGet
    )

  val educational_status: Codec[EducationalStatus] =
    enumerated(Type("e_educational_status"))

  val email_address: Codec[EmailAddress] =
    codecFromPrism(EmailAddress.From, Type("citext"))

  val altair_mode: Codec[AltairMode] =
    enumerated[AltairMode](Type("e_altair_mode"))

  val altair_nd_filter: Codec[AltairNdFilter] =
    enumerated[AltairNdFilter](Type("e_altair_nd_filter"))

  val cass_rotator: Codec[CassRotator] =
    enumerated[CassRotator](Type("e_cass_rotator"))

  val field_lens: Codec[FieldLens] =
    enumerated[FieldLens](Type("e_field_lens"))

  val guide_probe: Codec[GuideProbe] =
    enumerated[GuideProbe](Type.varchar)

  val guide_target_name: Codec[GuideStarName] =
    codecFromPrism(GuideStarName.From, Type("text"))

  val email_id: Codec[EmailId] =
    text.eimap(EmailId.fromString)(_.value.value)

  val email_status: Codec[EmailStatus] =
    enumerated(Type("e_email_status"))

  val ephemeris_key_type: Codec[EphemerisKeyType] =
    enumerated(Type("e_ephemeris_key_type"))

  val epoch: Codec[Epoch] =
    varchar.eimap(
      s => Epoch.fromString.getOption(s).toRight(s"Invalid epoch: $s"))(
      Epoch.fromString.reverseGet
    )

  val daytime_calibration_observing_mode_type: Codec[DaytimeCalibrationObservingModeType] =
    enumerated(Type("e_observing_mode_type"))

  val exchange_observing_mode_type: Codec[ExchangeObservingModeType] =
    enumerated(Type("e_observing_mode_type"))

  val _exchange_partner: Codec[List[ExchangePartner]] =
    _enumerated[ExchangePartner](Type("_e_exchange_partner", List(Type("e_exchange_partner"))))

  val exchange_partner: Codec[ExchangePartner] =
    enumerated(Type("e_exchange_partner"))

  val execution_event_id: Codec[ExecutionEvent.Id] =
    gid[ExecutionEvent.Id]

  val execution_event_type: Codec[ExecutionEventType] =
    enumerated(Type("e_execution_event_type"))

  val execution_state: Codec[ExecutionState] =
    enumerated(Type("e_execution_state"))

  val declared_execution_state: Codec[DeclaredExecutionState] =
    execution_state.eimap {
        case a: DeclaredExecutionState => a.asRight
        case other => s"Invalid DeclaredExecutionState: $other".asLeft
      } {
        a => a
      }

  val exposure_time_mode_id: Codec[ExposureTimeModeId] =
    int4.imap(ExposureTimeModeId.apply)(_.value)

  val exposure_time_mode_role: Codec[ExposureTimeModeRole] =
    enumerated(Type("e_exposure_time_mode_role"))

  val exposure_time_mode_type: Codec[ExposureTimeModeType] =
    enumerated(Type("e_exp_time_mode"))

  val filterType: Codec[FilterType] =
    enumerated(Type.varchar)

  val focal_plane: Codec[FocalPlane] =
    enumerated[FocalPlane](Type.varchar)

  val gcal_baseline: Codec[GcalBaselineType] =
    enumerated(Type("e_gcal_baseline_type"))

  val gcal_continuum: Codec[GcalContinuum] =
    enumerated[GcalContinuum](Type.varchar)

  val gcal_diffuser: Codec[GcalDiffuser] =
    enumerated[GcalDiffuser](Type.varchar)

  val gcal_filter: Codec[GcalFilter] =
    enumerated[GcalFilter](Type.varchar)

  val gcal_lamp_type: Codec[GcalLampType] =
    enumerated(Type("e_gcal_lamp_type"))

  val _gcal_lamp_type: Codec[List[GcalLampType]] =
    _enumerated[GcalLampType](Type("_e_gcal_lamp_type", List(Type("e_gcal_lamp_type"))))

  val gcal_shutter: Codec[GcalShutter] =
    enumerated[GcalShutter](Type.varchar)

  val gender: Codec[Gender] =
    enumerated(Type("e_gender"))

  val archive_duplication_state: Codec[ArchiveDuplication.State] =
    enumerated(Type("e_archive_duplication_state"))

  val guide_state: Codec[StepGuideState] =
    enumerated(Type("e_guide_state"))

  val hour_angle_range_value: Codec[BigDecimal] =
    numeric(3, 2)

  val hour_angle_range: Codec[ElevationRange.ByHourAngle] =
    (hour_angle_range_value ~ hour_angle_range_value).eimap { case (min, max) =>
      for {
        n <- HourAngleBound.from(min)
        x <- HourAngleBound.from(max)
        h <- ElevationRange.ByHourAngle.FromOrderedBounds.getOption((n, x)).toRight(s"hour angle min and max out of order: ($min, $max)")
      } yield h
    } { h =>
      (h.minHours.toBigDecimal, h.maxHours.toBigDecimal)
    }

  val idempotency_key: Codec[IdempotencyKey] =
    codecFromFormat(IdempotencyKey.FromString, Type.uuid)

  val image_quality_preset: Codec[ImageQuality.Preset] =
    enumerated[ImageQuality.Preset](Type.varchar)

  val _instrument: Codec[Arr[Instrument]] =
    Codec.array(_.tag, s => Enumerated[Instrument].fromTag(s).toRight(s"Invalid Instrument tag: $s"), Type("_d_tag", List(Type("d_tag"))))

  val instrument: Codec[Instrument] =
    enumerated[Instrument](Type.varchar)

  val int_percent: Codec[IntPercent] =
    int2.eimap(n => IntPercent.from(n))(_.value.toShort)

  val _keck_instrument: Codec[List[KeckInstrument]] =
    _enumerated[KeckInstrument](Type("_e_keck_instrument", List(Type("e_keck_instrument"))))

  val keck_instrument: Codec[KeckInstrument] =
    enumerated(Type("e_keck_instrument"))

  val is_user_defined_telluric: Codec[IsUserDefinedTelluric] =
    bool.imap(IsUserDefinedTelluric(_))(_.value)

  val md5_hash: Codec[Md5Hash] =
    bytea.eimap(b => Md5Hash.fromByteArray(b).toRight(s"Expected an MD5 hash value but found ${b.size} bytes"))(_.toByteArray)

  val mos_pre_imaging: Codec[MosPreImaging] =
    bool.imap(
      b => if (b) MosPreImaging.IsMosPreImaging else MosPreImaging.IsNotMosPreImaging
    )(_.toBoolean)

  val multiple_filters_mode: Codec[MultipleFiltersMode] =
    enumerated(Type("e_multiple_filters_mode"))

  val odb_error: Codec[OdbError] =
    jsonb.eimap(
      json => if json.isNull then s"Could not decode OdbError: unexpected NULL value.".asLeft
              else json.as[OdbError].leftMap(f => s"Could not decode OdbError: ${f.message}.")
    )(_.asJson)

  val obs_class: Codec[ObserveClass] =
    enumerated(Type("e_obs_class"))

  val observatory: Codec[Observatory] =
    enumerated(Type("e_observatory"))

  val observation_validation: Codec[ObservationValidation] =
    jsonb.eimap(
      json => if json.isNull then s"Could not decode ObservationValidation: unexpected NULL value".asLeft
              else json.as[ObservationValidation].leftMap(f => s"Could not decode ObservationValidation: ${f.message}.")
    )(_.asJson)

  val _observation_validation: Codec[List[ObservationValidation]] =
    jsonb.eimap(
      _.as[List[ObservationValidation]].leftMap(f => s"Could not decode ObservationValidation array: ${f.message}.")
    )(_.asJson)

  val _step_violation: Codec[SortedSet[StepViolation]] =
    import lucuma.odb.json.sequence.given
    jsonb.eimap(
      _.as[List[StepViolation]].bimap(f => s"Could not decode StepViolation array: ${f.message}.", SortedSet.from)
    )(_.toList.asJson)

  val calculation_state: Codec[CalculationState] =
    enumerated(Type("e_calculation_state"))

  val calibration_work_type: Codec[CalibrationWorkType] =
    enumerated(Type("e_calibration_work_type"))

  val summary_style: Codec[SummaryStyle] =
    enumerated(Type("e_summary_style"))

  val summary_generation_state: Codec[ProposalSummaryGenerationState] =
    enumerated(Type("e_summary_generation_state"))

  val observation_id: Codec[Observation.Id] =
    gid[Observation.Id]

  val observation_priority: Codec[ObservationPriority] =
    enumerated(Type("e_observation_priority"))

  val observation_qa_state: Codec[ObservationQaState] =
    enumerated(Type("e_observation_qa_state"))

  val offset_purpose: Codec[OffsetPurpose] =
    enumerated(Type("e_offset_purpose"))

  val telescope_config_generator_type: Codec[TelescopeConfigGeneratorType] =
    enumerated(Type("e_offset_generator_type"))

  val fixed_grid_shape: Codec[FixedGridShape] =
    enumerated(Type("e_fixed_grid_shape"))

  val configuration_request_id: Codec[ConfigurationRequest.Id] =
    gid[ConfigurationRequest.Id]

  val configuration_request_status: Codec[ConfigurationRequestStatus] =
    enumerated(Type("e_configuration_request_status"))

  val observing_mode_type: Codec[ObservingModeType] =
    enumerated(Type("e_observing_mode_type"))

  val visitor_observing_mode_type: Codec[VisitorObservingModeType] =
    enumerated(Type("e_observing_mode_type"))

  val observing_mode_row_version: Codec[ObservingModeRowVersion] =
    enumerated(Type("e_observing_mode_row_version"))

  val orcid_id: Codec[OrcidId] =
    Codec.simple[OrcidId](
      _.value.toString(),
      OrcidId.fromValue(_),
      Type.varchar
    )

  val pac_mode: Codec[PosAngleConstraintMode] =
    enumerated(Type("e_pac_mode"))

  val parallax: Codec[Parallax] =
    angle_µas.imap(
      a => Parallax.fromMicroarcseconds(a.toMicroarcseconds))(
      p => Angle.fromMicroarcseconds(p.μas.value.value)
    )

  val proper_motion_ra: Codec[ProperMotion.RA] =
    int8.imap(ProperMotion.μasyRA)(_.μasy.value)

  val proper_motion_dec: Codec[ProperMotion.Dec] =
    int8.imap(ProperMotion.μasyDec)(_.μasy.value)

  val partner: Codec[Partner] =
    enumerated(Type.varchar)

  val _partner: Codec[Arr[Partner]] =
    Codec.array(_.tag, s => Enumerated[Partner].fromTag(s).toRight(s"Invalid Partner tag: $s"), Type("_d_tag", List(Type("d_tag"))))

  val numeric_nonneg: Codec[NonNegBigDecimal] =
    numeric.eimap(NonNegBigDecimal.from)(_.value)

  val numeric_pos: Codec[PosBigDecimal] =
    numeric.eimap(PosBigDecimal.from)(_.value)

  val int2_nonneg: Codec[NonNegShort] =
    int2.eimap(NonNegShort.from)(_.value)

  val int2_pos: Codec[PosShort] =
    int2.eimap(PosShort.from)(_.value)

  val int4_nonneg: Codec[NonNegInt] =
    int4.eimap(NonNegInt.from)(_.value)

  val int8_nonneg: Codec[NonNegLong] =
    int8.eimap(NonNegLong.from)(_.value)

  val int8_pos: Codec[PosLong] =
    int8.eimap(PosLong.from)(_.value)

  val program_id: Codec[Program.Id] =
    gid[Program.Id]

  val program_note_id: Codec[ProgramNote.Id] =
    gid[ProgramNote.Id]

  val group_id: Codec[Group.Id] =
    gid[Group.Id]

  val group_constraint_violation_code: Codec[GroupConstraintViolationCode] =
    enumerated(Type("e_group_constraint_violation_code"))

  val group_constraint_waiver_id: Codec[GroupConstraintWaiver.Id] =
    gid[GroupConstraintWaiver.Id]

  val group_constraints_type: Codec[GroupConstraintsType] =
    enumerated(Type("e_group_constraints_type"))

  val group_timing_type: Codec[GroupTimingType] =
    enumerated(Type("e_group_timing_type"))

  val group_nights_type: Codec[GroupNightsType] =
    enumerated(Type("e_group_nights_type"))

  val group_standing_status: Codec[GroupStandingStatus] =
    enumerated(Type("e_group_standing"))

  // The JSON shape of the GraphQL type, which is stored and served as it is.
  val group_progress: Codec[GroupProgress] =
    import lucuma.odb.json.groupprogress.given
    jsonb.eimap(
      _.as[GroupProgress].leftMap(f => s"Could not decode GroupProgress: ${f.message}.")
    )(_.asJson)

  val observation_reference: Codec[ObservationReference] =
    text.eimap(
      s => ObservationReference.fromString.getOption(s).toRight(s"Invalid observation reference: $s"))(
      ObservationReference.fromString.reverseGet
    )

  val partner_link_type: Codec[PartnerLinkType] =
    enumerated(Type("e_partner_link"))

  val proposal_reference: Codec[ProposalReference] =
    text.eimap(
      s => ProposalReference.fromString.getOption(s).toRight(s"Invalid proposal reference: $s"))(
      ProposalReference.fromString.reverseGet
    )

  val program_status: Codec[ProgramStatus] =
    enumerated(Type.varchar)

  val proposal_status: Codec[ProposalStatus] =
    enumerated(Type.varchar)

  val program_reference: Codec[ProgramReference] =
    text.eimap(
      s => ProgramReference.fromString.getOption(s).toRight(s"Invalid program reference: $s"))(
      ProgramReference.fromString.reverseGet
    )

  val program_type: Codec[ProgramType] =
    enumerated(Type("e_program_type"))

  val program_user_id: Codec[ProgramUser.Id] =
    gid[ProgramUser.Id]

  val program_user_role: Codec[ProgramUserRole] =
    enumerated(Type("e_program_user_role"))

  val radial_velocity: Codec[RadialVelocity] =
    numeric.eimap(
      bd => RadialVelocity.kilometerspersecond.getOption(bd).toRight(s"Invalid radial velocity: $bd"))(
      RadialVelocity.kilometerspersecond.reverseGet
    )

  val right_ascension: Codec[RightAscension] =
    angle_µas.eimap(
      a => RightAscension.fromAngleExact.getOption(a).toRight(s"Invalid right ascension: $a"))(
      RightAscension.fromAngleExact.reverseGet
    )

  val coordinates: Codec[Coordinates] =
    (right_ascension *: declination).to[Coordinates]

  val siderealTrackingDecoder: Decoder[SiderealTracking] =
    (right_ascension *: declination *: epoch *: proper_motion_ra.opt *: proper_motion_dec.opt *: radial_velocity.opt *: parallax.opt).emap {
      case (ra, dec, ep, pmRa, pmDec, rv, par) =>
        val coords = Coordinates(ra, dec)
        val pm = (pmRa, pmDec).mapN(ProperMotion.apply)
        val tracking = SiderealTracking(coords, ep, pm, rv, par)
        Right(tracking)
    }

  val scheduling_mode: Codec[SchedulingMode] =
    enumerated(Type("e_scheduling_mode"))

  val science_band: Codec[ScienceBand] =
    enumerated(Type("e_science_band"))

  val science_mode: Codec[ScienceMode] =
    enumerated[ScienceMode](Type.varchar)

  val science_subtype: Codec[ScienceSubtype] =
    enumerated(Type("e_science_subtype"))

  val seeing_trend: Codec[SeeingTrend] =
    enumerated[SeeingTrend](Type.varchar)

  val sequence_command: Codec[SequenceCommand] =
    enumerated[SequenceCommand](Type("e_sequence_command"))

  val sequence_type: Codec[SequenceType] =
    enumerated[SequenceType](Type("e_sequence_type"))

  val _core_timestamp: Codec[List[Timestamp]] =
    Codec
      .array[Timestamp](
        core_timestamp.encode(_).head.get.value,
        s => core_timestamp.decode(0, List(s.some)).leftMap(_.message),
        Type._timestamp
      )
      .imap[List[Timestamp]](_.flattenTo(List))(Arr.fromFoldable)

  val _site: Codec[Arr[Site]] =
    Codec.array(_.tag.toLowerCase, s => Enumerated[Site].fromTag(s.toUpperCase).toRight(s"Invalid tag: $s"), Type("_e_site", List(Type("e_site"))))

  val sky_background: Codec[SkyBackground] =
    enumerated[SkyBackground](Type.varchar)

  val slit_offset_mode: Codec[SlitOffsetMode] =
    enumerated[SlitOffsetMode](Type.varchar)

  val igrins2_slit_offset_preset: Codec[Igrins2SlitOffsetPreset] =
    enumerated[Igrins2SlitOffsetPreset](Type.varchar)

  val slew_stage: Codec[SlewStage] =
    enumerated(Type("e_slew_stage"))

  val smart_gcal_type: Codec[SmartGcalType] =
    enumerated(Type("e_smart_gcal_type"))

  val spectroscopy_capability: Codec[SpectroscopyCapability] =
    enumerated[SpectroscopyCapability](Type.varchar)

  val imaging_capability: Codec[ImagingCapability] =
    enumerated[ImagingCapability](Type.varchar)

  val signal_to_noise: Codec[SignalToNoise] =
    numeric(11,3).eimap(
     bd => SignalToNoise.FromBigDecimalExact.getOption(bd).toRight(s"Invalid signal-to-noise value: $bd")
    )(_.toBigDecimal)

  val step_execution_state: Codec[StepExecutionState] =
    enumerated[StepExecutionState](Type.varchar)

  val step_id: Codec[Step.Id] =
    uid[Step.Id]

  val step_stage: Codec[StepStage] =
    enumerated(Type("e_step_stage"))

  val _step_type: Codec[List[StepType]] =
    _enumerated[StepType](Type("_e_step_type", List(Type("e_step_type"))))

  val _guide_state: Codec[List[StepGuideState]] =
    _enumerated[StepGuideState](Type("_e_guide_state", List(Type("e_guide_state"))))

  val _offset_purpose: Codec[List[OffsetPurpose]] =
    _enumerated[OffsetPurpose](Type("_e_offset_purpose", List(Type("e_offset_purpose"))))

  lazy val setup_time: Codec[SetupTime] =
    (time_span *: time_span).to[SetupTime]

  lazy val _offset_array: Codec[List[Offset]] =
    _int8.eimap { arr =>
      val len = arr.size / 2
      if (arr.size % 2 =!= 0) "Expected an even number of offset coordinates".asLeft
      else arr.reshape(len, 2).fold("Quite unexpectedly, cannot reshape offsets to an Nx2 array".asLeft[List[Offset]]) { arr =>
        Either.fromOption(
          (0 until len).toList.traverse { index =>
            (arr.get(index, 0), arr.get(index, 1)).mapN { (p, q) =>
              Offset.signedMicroarcseconds.reverseGet((p, q))
            }
          },
          "Invalid offset array"
        )
      }
    } { offsets =>
      Arr
        .fromFoldable(offsets.flatMap(o => Offset.signedMicroarcseconds.get(o).toList))
        .reshape(offsets.size, 2)
        .get
    }

  lazy val step_digest: Codec[StepDigest] =
    (int4_nonneg *: categorized_time).to[StepDigest]

  lazy val step_digests: Codec[StepDigests] =
    (step_digest *: step_digest *: step_digest *: step_digest *: step_digest).to[StepDigests]

  lazy val sequence_digest: Codec[SequenceDigest] =
    (obs_class *: categorized_time *: _offset_array.opt *: _guide_state.opt *: _offset_purpose.opt *: int4_nonneg *: int4_nonneg *: step_digests *: execution_state *: _step_violation).imap {
      case (oClass, pTime, offsets, guideStates, purposes, aCount, gcalSets, steps, execState, violations) =>
        val os     = offsets.getOrElse(Nil)
        val ps     = purposes.getOrElse(List.fill(os.length)(OffsetPurpose.Object))
        val config = os.lazyZip(guideStates.getOrElse(Nil)).lazyZip(ps).map(TelescopeConfig.apply)
        SequenceDigest(oClass, pTime, SortedSet.from(config), aCount, gcalSets, steps, execState, violations)
    } { sd =>
      // Don't inline to get a consistent sort
      val telescopeConfigs = sd.telescopeConfigs.toList
      (
        sd.observeClass,
        sd.timeEstimate,
        Some(telescopeConfigs.map(_.offset)),
        Some(telescopeConfigs.map(_.guiding)),
        Some(telescopeConfigs.map(_.purpose)),
        sd.atomCount,
        sd.gcalSets,
        sd.steps,
        sd.executionState,
        sd.stepViolations
      )
    }

  lazy val calibration_estimate: Codec[CalibrationEstimate] =
    (int4_nonneg *: categorized_time).to[CalibrationEstimate]

  lazy val calibration_digest: Codec[CalibrationDigest] =
    (calibration_estimate *: calibration_estimate).to[CalibrationDigest]

  lazy val execution_digest: Codec[ExecutionDigest] =
    (setup_time *: int4_nonneg *: int4_nonneg *: calibration_digest *: sequence_digest *: sequence_digest)
      .to[ExecutionDigest]

  val step_type: Codec[StepType] =
    enumerated(Type("e_step_type"))

  val _subaru_instrument: Codec[List[SubaruInstrument]] =
    _enumerated[SubaruInstrument](Type("_e_subaru_instrument", List(Type("e_subaru_instrument"))))

  val subaru_instrument: Codec[SubaruInstrument] =
    enumerated(Type("e_subaru_instrument"))

  val subaru_proposal_type: Codec[SubaruCallForProposalsType] =
    enumerated(Type("e_subaru_proposal_type"))

  val tag: Codec[Tag] =
    varchar.imap(Tag(_))(_.value)

  val _tag: Codec[Arr[Tag]] =
    Codec.array[Tag](
      _.value,
      s => Tag(s).asRight,
      Type("_d_tag", List(Type("d_tag")))
    )

  // RCN: the set of codes here is likely to change a lot, so I'm storing them as 
  // raw `tag` values to avoid having to maintain a enum in the database (it is very
  // inconvenient to remove elements from an enum). Any invalid elements are
  // filtered out.
  val _observation_validation_warning: Codec[List[ObservationValidationCode.Warning]] =
    _tag.imap[List[ObservationValidationCode.Warning]](
      arr => 
        arr.toList.flatMap: tag =>
          Enumerated[ObservationValidationCode.Warning].fromTag(tag.value)
    )(
      vcs => 
        Arr.fromFoldable:
          vcs.map: vc =>
            Tag(vc.tag)
    )

  val target_id: Codec[Target.Id] =
    gid[Target.Id]

  val calibration_role: Codec[CalibrationRole] =
    enumerated(Type("e_calibration_role"))

  val calibration_set_type: Codec[CalibrationSetType] =
    enumerated(Type("e_calibration_set_type"))

  val _calibration_role: Codec[List[CalibrationRole]] =
    _enumerated[CalibrationRole](Type("_e_calibration_role", List(Type("e_calibration_role"))))

  val telluric_slot: Codec[TelluricSlot] =
    enumerated(Type("e_telluric_slot"))

  // TelluricType is an ADT and we store it as jsonb in the db.
  val telluric_type: Codec[TelluricType] =
    jsonb.eimap(_.as[TelluricType].leftMap(f => s"Could not decode TelluricType: ${f.message}."))(_.asJson)

  val target_disposition: Codec[TargetDisposition] =
    enumerated(Type("e_target_disposition"))

  val tac_partner_decision: Codec[TacPartnerDecision] =
    enumerated(Type("e_tac_partner_decision"))

  /** A `text[]` column read as `List[String]`, for array-valued provenance such as GOA query URLs. */
  val text_list: Codec[List[String]] =
    _text.imap(_.toList)(Arr(_*))

  val varchar_nonempty: Codec[NonEmptyString] =
    varchar.eimap(NonEmptyString.from)(_.value)

  val tg_op: Codec[DatabaseOperation] =
    enumerated(Type("e_tg_op"))

  val time_accounting_category: Codec[TimeAccountingCategory] =
    enumerated(Type.varchar)

  val time_charge_correction_op: Codec[TimeChargeCorrection.Op] =
    enumerated(Type("e_time_charge_correction_op"))

  val time_charge_discount_type: Codec[DiscountDiscriminator] =
    enumerated(Type("e_time_charge_discount_type"))

  val time_span: Codec[TimeSpan] =
    interval.eimap(
      µs => TimeSpan.FromDuration.getOption(µs).toRight(s"Invalid TimeSpan, must be non-negative µs <  9,223,372,036,854,775,807 µs: $µs"))(
      TimeSpan.FromDuration.reverseGet
    )

  val too_trigger_id: Codec[TooTrigger.Id] =
    gid[TooTrigger.Id]

  val too_trigger_status: Codec[TooTriggerStatus] =
    enumerated(Type("e_too_trigger_status"))

  val timing_window_end_type: Codec[TimingWindowEndTypeEnum] =
    enumerated(Type("e_timing_window_end_type"))

  val timing_window_inclusion: Codec[TimingWindowInclusion] =
    enumerated(Type("e_timing_window_inclusion"))

  val too_activation: Codec[TooActivation] =
    enumerated(Type("e_too_activation"))

  val consider_for_band_3: Codec[ConsiderForBand3] =
    enumerated(Type("e_consider_for_band_3"))

  val unattributed_time_reason: Codec[UnattributedTimeReason] =
    enumerated[UnattributedTimeReason](Type.varchar)

  val uncharged_time_category: Codec[UnchargedTimeCategory] =
    enumerated[UnchargedTimeCategory](Type.varchar)

  val user_id: Codec[User.Id] =
    gid[User.Id]

  val user_type: Codec[UserType] =
    enumerated(Type("e_user_type"))

  val visit_id: Codec[Visit.Id] =
    gid[Visit.Id]

  val visit_origin: Codec[VisitOrigin] =
    enumerated(Type("e_visit_origin"))

  val water_vapor: Codec[WaterVapor] =
    enumerated[WaterVapor](Type.varchar)

  val wavelength_order: Codec[WavelengthOrder] =
    enumerated[WavelengthOrder](Type("e_wavelength_order"))

  val imaging_variant: Codec[ImagingVariantType] =
    enumerated[ImagingVariantType](Type("e_imaging_variant"))

  val wavelength_pm: Codec[Wavelength] =
    int4.eimap(
      pm => Wavelength.intPicometers.getOption(pm).toRight(s"Invalid wavelength, must be positive pm: $pm"))(
      Wavelength.intPicometers.reverseGet
    )

  val wavelength_pm_range: Codec[BoundedInterval[Wavelength]] = {

    def to: ValueBound[Int] => Option[ValueBound[Wavelength]] = {
      case Open(a)   => Wavelength.intPicometers.getOption(a).map(Open(_))
      case Closed(a) => Wavelength.intPicometers.getOption(a).map(Closed(_))
    }

    def from: ValueBound[Wavelength] => ValueBound[Int] = {
      case Open(a)   => Open(Wavelength.intPicometers.reverseGet(a))
      case Closed(a) => Closed(Wavelength.intPicometers.reverseGet(a))
    }

    int4range.eimap[BoundedInterval[Wavelength]](bi =>
      (to(bi.lowerBound), to(bi.upperBound)).flatMapN { case (l, h) =>
        BoundedInterval.fromBounds(l, h)
      }.toRight(s"Invalid wavelength bounds: $bi")
    )(bw =>
      BoundedInterval.unsafeFromBounds(from(bw.lowerBound), from(bw.upperBound))
    )
  }

  // Not so atomic ...

  val elevation_range: Codec[ElevationRange] =
    (air_mass_range.opt ~ hour_angle_range.opt).eimap { case (am, ha) =>
      am.orElse(ha).toRight("Undefined elevation range")
    } { e =>
      (ElevationRange.airMass.getOption(e), ElevationRange.hourAngle.getOption(e))
    }

  val categorized_time: Codec[CategorizedTime] =
    (time_span *: time_span).imap {
      case (non_charged, program_time) =>
        CategorizedTime(
          ChargeClass.NonCharged -> non_charged,
          ChargeClass.Program    -> program_time
        )
    } { ct =>
      (ct(ChargeClass.NonCharged), ct(ChargeClass.Program))
    }

  val constraint_set: Codec[ConstraintSet] =
    (image_quality_preset    *:
     cloud_extinction_preset *:
     sky_background          *:
     water_vapor             *:
     elevation_range
    ).to[ConstraintSet]

  val dataset_filename: Codec[Dataset.Filename] =
    (site *: date *: int4_pos *: int4_pos.opt).eimap { case (s, d, p, x) =>
      Dataset.Filename.from(s, d, p, x).toRight(s"Unsupported date: $d")
    } { f =>
      (f.site, f.localDate, f.index, f.suffix)
    }

  val offset: Codec[Offset] =
    (angle_µas *: angle_µas).imap { (p, q) =>
      Offset(Offset.P(p), Offset.Q(q))
    }(o => (o.p.toAngle, o.q.toAngle))

  val partner_link: Codec[PartnerLink] =
    (partner_link_type *: partner.opt *: exchange_partner.opt).eimap { (l, p, e) =>
      PartnerLink.fromLinkType(l, p, e)
    } { pl => (pl.linkType, pl.geminiPartnerOption, pl.exchangePartnerOption) }

  val pos_angle_constraint: Codec[PosAngleConstraint] =
    (pac_mode *: angle_µas).imap { (m, a) =>
      m match
        case PosAngleConstraintMode.Unbounded           => PosAngleConstraint.Unbounded
        case PosAngleConstraintMode.Fixed               => PosAngleConstraint.Fixed(a)
        case PosAngleConstraintMode.AllowFlip           => PosAngleConstraint.AllowFlip(a)
        case PosAngleConstraintMode.AverageParallactic  => PosAngleConstraint.AverageParallactic
        case PosAngleConstraintMode.ParallacticOverride => PosAngleConstraint.ParallacticOverride(a)
    } {
      case PosAngleConstraint.Unbounded              => (PosAngleConstraintMode.Unbounded,           Angle.Angle0)
      case PosAngleConstraint.Fixed(a)               => (PosAngleConstraintMode.Fixed,               a)
      case PosAngleConstraint.AllowFlip(a)           => (PosAngleConstraintMode.AllowFlip,           a)
      case PosAngleConstraint.AverageParallactic     => (PosAngleConstraintMode.AverageParallactic,  Angle.Angle0)
      case PosAngleConstraint.ParallacticOverride(a) => (PosAngleConstraintMode.ParallacticOverride, a)
    }

  val proper_motion: Codec[ProperMotion] =
    (
      proper_motion_ra *:
      proper_motion_dec
    ).to[ProperMotion]

  val sidereal_tracking: Codec[SiderealTracking] =
    (
      coordinates         *:
      epoch               *:
      proper_motion.opt   *:
      radial_velocity.opt *:
      parallax.opt
    ).to[SiderealTracking]

  val step_config_gcal: Codec[StepConfig.Gcal] =
    (gcal_continuum.opt *:
     bool               *:
     bool               *:
     bool               *:
     bool               *:
     gcal_filter        *:
     gcal_diffuser      *:
     gcal_shutter
    ).eimap { case (c, ar, cuar, thar, xe, f, d, s) =>

      val arcs = List(
        GcalArc.ArArc   -> ar,
        GcalArc.CuArArc -> cuar,
        GcalArc.ThArArc -> thar,
        GcalArc.XeArc   -> xe
      ).collect { case (arc, true) => arc}

      StepConfig.Gcal.Lamp
        .fromContinuumOrArcs(c, arcs)
        .map(StepConfig.Gcal(_, f, d, s))

    } { (gcal: StepConfig.Gcal) =>
      val arcs = gcal.lamp.toArcsSortedSet
      (
        gcal.lamp.continuum   ,
        arcs(GcalArc.ArArc)   ,
        arcs(GcalArc.CuArArc) ,
        arcs(GcalArc.ThArArc) ,
        arcs(GcalArc.XeArc)   ,
        gcal.filter           ,
        gcal.diffuser         ,
        gcal.shutter
      )
    }

  val step_config_smart_gcal: Codec[StepConfig.SmartGcal] =
    smart_gcal_type.to[StepConfig.SmartGcal]

  val use_electronic_offsetting: Codec[UseElectronicOffsetting] =
    bool.imap(UseElectronicOffsetting(_))(_.value)

  val telescope_config: Codec[TelescopeConfig] =
    (offset *: guide_state *: offset_purpose).to[TelescopeConfig]

  val timestamp_interval_tsrange: Codec[TimestampInterval] = {
    Codec.simple(
      { ti =>
        val start = core_timestamp.encode(ti.start).head.get
        val end   = core_timestamp.encode(ti.end).head.get
        s"[$start,$end)"
      },
      { s =>
        def parseTimestamp(s: String): Option[Timestamp] =
          core_timestamp.decode(0, List(s.some)).toOption

        val StartEnd = raw"\[\"([^,]+)\",\"([^,]+)\"\)".r
        val ti = s match {
          case StartEnd(s, e) =>
            for {
              start <- parseTimestamp(s)
              end   <- parseTimestamp(e)
            } yield TimestampInterval.between(start, end)
          case _              =>
            none
        }
        ti.toRight(s"Invalid TimestampInterval: $s")
      },
      Type.tsrange
    )
  }

  val void: Codec[Unit] =
    val rightUnit = Right(())
    Codec.simple(_ => "", _ => rightUnit, Type.void)

  val extinction: Codec[Extinction] =
    int2_nonneg.imap(Extinction.apply)(_.underlying)

  val core_extinction: Codec[lucuma.core.model.Extinction] =
    int2_nonneg.imap(lucuma.core.model.Extinction.FromRefined.get)(lucuma.core.model.Extinction.FromRefined.reverseGet)

  val user_invitation: Codec[UserInvitation] =
    text.eimap(UserInvitation.parse)(_.show)

  val user_invitation_id: Codec[UserInvitation.Id] =
    import UserInvitation.Id.fromString
    varchar.eimap(
      s => fromString.getOption(s).toRight("Invalid invitation id: $s"))(
      fromString.reverseGet
    )

  val user_invitation_status: Codec[InvitationStatus] =
    enumerated(Type("e_invitation_status"))

  val exposure_time_mode: Codec[ExposureTimeMode] =
      (
        exposure_time_mode_type  *:
        wavelength_pm            *:
        signal_to_noise.opt      *:
        time_span.opt            *:
        int4_pos.opt
      ).eimap((tpe, at, s2n, time, count) =>
        tpe match
          case ExposureTimeModeType.SignalToNoiseMode =>
            s2n
              .map(s => ExposureTimeMode.SignalToNoiseMode(s, at))
              .toRight("Both signal-to-noise value must be defined for the SignalToNoise exposure time mode.")

          case ExposureTimeModeType.TimeAndCountMode  =>
            (time, count)
              .mapN((t, c) => ExposureTimeMode.TimeAndCountMode(t, c, at))
              .toRight("Both exposure time and count must be defined for the TimeAndCount exposure time mode.")
      )(
        etm => (
          etm.modeType,
          etm.at,
          etm.signalToNoise,
          etm.exposureTime,
          etm.frameCount
        )
      )

  val observation_workflow_state: Codec[ObservationWorkflowState] =
    enumerated(Type("e_workflow_state"))

  val user_state: Codec[ObservationWorkflowService.UserState] =
    import ObservationWorkflowService.UserState
    import ObservationWorkflowState.*
    val observation_workflow_user_state: Codec[ObservationWorkflowState] =
      enumerated(Type("e_workflow_user_state"))
    observation_workflow_user_state.eimap[UserState] {
      case Inactive   => Right(Inactive)
      case Ready      => Right(Ready)
      case s          => Left(s"Invalid user state: $s")
    } (a => a: ObservationWorkflowState)

  extension [A](enc: Encoder[A]) def nel(as: NonEmptyList[A]): Encoder[as.type] =
    val lst = as.toList
    enc.list(lst).contramap(_ => lst)

  val _observation_workflow_state: Codec[List[ObservationWorkflowState]] =
    _enumerated(Type("_e_workflow_state", List(Type("e_workflow_state"))))

  val _science_band: Codec[List[ScienceBand]] =
    _enumerated(Type("_e_science_band", List(Type("e_science_band"))))

}

object Codecs extends Codecs
