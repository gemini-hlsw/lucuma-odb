// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package table

import lucuma.odb.util.Codecs.*
import lucuma.odb.util.Flamingos2Codecs.*
import lucuma.odb.util.GhostCodecs.*
import lucuma.odb.util.GmosCodecs.*
import lucuma.odb.util.GnirsCodecs.*
import skunk.codec.boolean.bool

trait ConfigurationRequestView[F[_]] extends BaseMapping[F]:

  object ConfigurationRequestView extends TableDef("v_configuration_request"):

    val Id = col("c_configuration_request_id", configuration_request_id)
    val ProgramId = col("c_program_id", program_id)
    val Status = col("c_status", configuration_request_status)
    val Justification = col("c_justification", text_nonempty.opt)
    val Feedback = col("c_feedback", text_nonempty.opt)
    val CreatedAt = col("c_created_at", core_timestamp)
    val UpdatedAt = col("c_updated_at", core_timestamp)
    val SchedulingMode = col("c_scheduling_mode", scheduling_mode)

    object Conditions:
      val CloudExtinction = col("c_cloud_extinction", cloud_extinction_preset)
      val ImageQuality = col("c_image_quality", image_quality_preset)
      val SkyBackground = col("c_sky_background", sky_background)
      val WaterVapor = col("c_water_vapor", water_vapor)

    object Target:
      val Id = col("c_configuration_request_id", configuration_request_id.embedded)
      object ReferenceCoordinates:
        val SyntheticId = col("c_reference_id", configuration_request_id.embedded)
        val Ra = col("c_reference_ra", right_ascension.embedded)
        val Dec = col("c_reference_dec", declination.embedded)

      object Region:
        val SyntheticId = col("c_region_id", configuration_request_id.embedded)
        object RightAscensionArc:
          val PartialSyntheticId = col("c_partial_ra_region_id", configuration_request_id.embedded)
          val Type  = col("c_region_ra_arc_type", arc_type.embedded)
          val Start = col("c_region_ra_arc_start", right_ascension.embedded)
          val End   = col("c_region_ra_arc_end", right_ascension.embedded)
        object DeclinationArc:
          val PartialSyntheticId = col("c_partial_dec_region_id", configuration_request_id.embedded)
          val Type  = col("c_region_dec_arc_type", arc_type.embedded)
          val Start = col("c_region_dec_arc_start", declination.embedded)
          val End   = col("c_region_dec_arc_end", declination.embedded)

    val ObservingModeType = col("c_observing_mode_type", observing_mode_type)

    val AltairMode: ColumnRef = col("c_altair_mode", altair_mode.opt)

    object Flamingos2Imaging:
      val Id = col("c_flamingos_2_imaging_id", configuration_request_id.embedded)
      val Filters = col("c_flamingos_2_imaging_filters", _flamingos_2_filter.embedded)

    object Flamingos2LongSlit:
      val Id = col("c_flamingos_2_longslit_id", configuration_request_id.embedded)
      val Disperser = col("c_flamingos_2_longslit_disperser", flamingos_2_disperser.embedded)

    // MOS reuses the long slit disperser column; only the discriminating id
    // column is distinct (see V1262, following V1235).
    object Flamingos2Mos:
      val Id = col("c_flamingos_2_mos_id", configuration_request_id.embedded)
      val Disperser = col("c_flamingos_2_longslit_disperser", flamingos_2_disperser.embedded)

    object GhostIfu:
      val Id = col("c_ghost_ifu_id", configuration_request_id.embedded)
      val ResolutionMode = col("c_ghost_ifu_resolution_mode", ghost_resolution_mode.embedded)

    object GmosNorthLongSlit:
      val Id = col("c_gmos_north_longslit_id", configuration_request_id.embedded)
      val Grating = col("c_gmos_north_longslit_grating", gmos_north_grating.embedded)
      val IsNodAndShuffle = col("c_gmos_nod_and_shuffle", bool.embedded)

    object GmosSouthLongSlit:
      val Id = col("c_gmos_south_longslit_id", configuration_request_id.embedded)
      val Grating = col("c_gmos_south_longslit_grating", gmos_south_grating.embedded)
      val IsNodAndShuffle = col("c_gmos_nod_and_shuffle", bool.embedded)

    // MOS reuses the long slit grating column; only the discriminating id
    // column is distinct (see V1235).
    object GmosNorthMos:
      val Id = col("c_gmos_north_mos_id", configuration_request_id.embedded)
      val Grating = col("c_gmos_north_longslit_grating", gmos_north_grating.embedded)
      val IsNodAndShuffle = col("c_gmos_nod_and_shuffle", bool.embedded)

    object GmosSouthMos:
      val Id = col("c_gmos_south_mos_id", configuration_request_id.embedded)
      val Grating = col("c_gmos_south_longslit_grating", gmos_south_grating.embedded)
      val IsNodAndShuffle = col("c_gmos_nod_and_shuffle", bool.embedded)

    object GmosNorthImaging:
      val Id = col("c_gmos_north_imaging_id", configuration_request_id.embedded)
      val Filters = col("c_gmos_north_imaging_filters", _gmos_north_filter.embedded)

    object GmosSouthImaging:
      val Id = col("c_gmos_south_imaging_id", configuration_request_id.embedded)
      val Filters = col("c_gmos_south_imaging_filters", _gmos_south_filter.embedded)

    object GnirsLongSlit:
      val Id      = col("c_gnirs_longslit_id", configuration_request_id.embedded)
      val Grating = col("c_gnirs_longslit_grating", gnirs_grating.embedded)
      val Camera  = col("c_gnirs_longslit_camera", gnirs_camera.embedded)
      val Prism   = col("c_gnirs_longslit_prism", gnirs_prism.embedded)

    // GNIRS IFU is keyed by (grating, ifu); no camera/prism in the configuration.
    object GmosNorthIfu:
      val Id      = col("c_gmos_north_ifu_id", configuration_request_id.embedded)
      val Grating = col("c_gmos_north_ifu_grating", gmos_north_grating.embedded)
      val Fpu     = col("c_gmos_north_ifu_fpu", gmos_north_ifu_fpu.embedded)

    object GmosSouthIfu:
      val Id      = col("c_gmos_south_ifu_id", configuration_request_id.embedded)
      val Grating = col("c_gmos_south_ifu_grating", gmos_south_grating.embedded)
      val Fpu     = col("c_gmos_south_ifu_fpu", gmos_south_ifu_fpu.embedded)

    object GnirsIfu:
      val Id      = col("c_gnirs_ifu_id", configuration_request_id.embedded)
      val Grating = col("c_gnirs_ifu_grating", gnirs_grating.embedded)
      val Fpu     = col("c_gnirs_ifu_fpu", gnirs_fpu_ifu.embedded)

    object GnirsImaging:
      val Id = col("c_gnirs_imaging_id", configuration_request_id.embedded)
      val Camera = col("c_gnirs_imaging_camera", gnirs_camera.embedded)
      val Filters = col("c_gnirs_imaging_filters", _gnirs_filter.embedded)

    object Igrins2LongSlit:
      val Id = col("c_igrins_2_longslit_id", configuration_request_id.embedded)

    object Visitor:
      val Id = col("c_visitor_id", configuration_request_id.embedded)
      val Mode = col("c_visitor_mode", visitor_observing_mode_type.embedded)
      val Radius = col("c_visitor_radius", angle_µas.embedded)