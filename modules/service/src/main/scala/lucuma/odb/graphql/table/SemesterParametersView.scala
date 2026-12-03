// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

package table

import lucuma.odb.util.Codecs.*

trait SemesterParametersView[F[_]] extends BaseMapping[F]:

  object SemesterParametersView extends TableDef("v_semester_parameters"):
    val Semester          = col("c_semester",           semester)
    val InterruptOverhead = col("c_interrupt_overhead", time_span)
