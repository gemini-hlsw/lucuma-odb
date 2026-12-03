// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql.input

import cats.syntax.all.*
import lucuma.core.model.Semester
import lucuma.core.util.TimeSpan
import lucuma.odb.data.Nullable
import lucuma.odb.graphql.binding.*

case class SetSemesterParametersInput(
  semester:          Semester,
  interruptOverhead: Nullable[TimeSpan]
)

object SetSemesterParametersInput:
  val Binding: Matcher[SetSemesterParametersInput] =
    ObjectFieldsBinding.rmap:
      case List(
        SemesterBinding("semester", rSemester),
        TimeSpanInput.Binding.Nullable("interruptOverhead", rOverhead)
      ) => (rSemester, rOverhead).parMapN(apply)
