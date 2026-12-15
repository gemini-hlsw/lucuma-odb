// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mapping

import lucuma.core.model.Group
import lucuma.odb.graphql.table.GroupView
import lucuma.odb.graphql.table.ProgramView

trait GroupCalculationUpdateMapping[F[_]] extends GroupView[F] with ProgramView[F]:

  // N.B. env is populated by the subscription elaborator
  lazy val GroupCalculationUpdateMapping: ObjectMapping =
    ObjectMapping(GroupCalculationUpdateType)(
      SqlField("synthetic-id", ProgramView.Id, key = true, hidden = true),
      CursorField("groupId", _.envR[Group.Id]("groupId"), List("synthetic-id")),
      SqlObject("value", Join(ProgramView.Id, GroupView.ProgramId))
    )
