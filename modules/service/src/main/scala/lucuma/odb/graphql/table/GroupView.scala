// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

package table

import grackle.skunk.SkunkMapping
import lucuma.odb.util.Codecs.*
import skunk.codec.all.*

trait GroupView[F[_]] extends BaseMapping[F]:

  object GroupView extends TableDef("v_group"):
    val Id            = col("c_group_id", group_id)
    val ProgramId     = col("c_program_id", program_id)
    val ParentId      = col("c_parent_id", group_id.opt)
    val ParentIndex   = col("c_parent_index", int2_nonneg)
    val Name          = col("c_name", text_nonempty.opt)
    val Description   = col("c_description", text_nonempty.opt)
    val ConstraintsType = col("c_constraints_type", group_constraints_type)
    // Set only for an OR group, whose constraints alone read it, and so
    // embedded: null only where there is no OrGroupConstraints.
    val MinRequired   = col("c_min_required", int2_pos.embedded)
    val Ordered       = col("c_ordered", bool)
    val MinInterval   = col("c_min_interval", time_span.embedded)
    val MaxInterval   = col("c_max_interval", time_span.embedded)
    val MinIntervalId = col("c_min_interval_id", group_id.embedded)
    val MaxIntervalId = col("c_max_interval_id", group_id.embedded)
    val StrictTiming  = col("c_strict_timing", bool)
    // An AND group's timing, and its night limit, which consecutive timing
    // doesn't have.  The ids and the type are null where there is none.
    val TimingId      = col("c_timing_id", group_id.embedded)
    val TimingType    = col("c_timing_type", group_timing_type)
    val NightsId      = col("c_nights_id", group_id.embedded)
    val NightsType    = col("c_nights_type", group_nights_type.embedded)
    // Set for any per-night limits.
    val MinObsPerNight   = col("c_min_obs_per_night", int2_pos.embedded)
    val MaxObsPerNight   = col("c_max_obs_per_night", int2_pos.opt)
    val Existence        = col("c_existence", existence)
    val System           = col("c_system", bool)
    val CalibrationRoles = col("c_calibration_roles", _calibration_role)
    val HasWaiver        = col("c_has_waiver", bool)
    val HasActiveWaiver  = col("c_has_active_waiver", bool)
    val MinIntervalValue = col("c_min_interval_value", time_span.opt)
    val MaxIntervalValue = col("c_max_interval_value", time_span.opt)
    // For filtering, where null means that the group has no such field.
    val StrictValue         = col("c_strict_value", bool.embedded)
    val MinObsPerNightValue = col("c_min_obs_per_night_value", int2_pos.opt)
