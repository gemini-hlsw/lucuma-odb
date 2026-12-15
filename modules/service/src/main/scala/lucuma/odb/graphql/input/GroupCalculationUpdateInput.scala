// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package input

import cats.syntax.parallel.*
import lucuma.core.model.Group
import lucuma.core.model.Program
import lucuma.odb.graphql.binding.*

final case class GroupCalculationUpdateInput(
  programId: Option[Program.Id],
  groupId:   Option[Group.Id]
)

object GroupCalculationUpdateInput:

  val Binding = ObjectFieldsBinding.rmap:
    case List(
      ProgramIdBinding.Option("programId", rProgramId),
      GroupIdBinding.Option("groupId", rGroupId)
    ) =>
      (rProgramId, rGroupId).parMapN(apply)
