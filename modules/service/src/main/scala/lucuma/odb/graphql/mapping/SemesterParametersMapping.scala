// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

package mapping

import table.SemesterParametersView

trait SemesterParametersMapping[F[_]] extends SemesterParametersView[F]:

  lazy val SemesterParametersMappings: List[TypeMapping] =
    List(
      ObjectMapping(SemesterParametersType)(
        SqlField("semester", SemesterParametersView.Semester, key = true),
        SqlObject("interruptOverhead")
      ),
      ObjectMapping(SetSemesterParametersResultType)(
        SqlField("semester", SemesterParametersView.Semester, key = true, hidden = true),
        SqlObject("semesterParameters")
      )
    )
