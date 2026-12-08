// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mapping

import table.VisitTable

trait RecordVisitResultMapping[F[_]] extends VisitTable[F]:

  lazy val RecordVisitResultMapping: ObjectMapping =
    ObjectMapping(RecordVisitResultType)(
      SqlField("id", VisitTable.Id, key = true, hidden = true),
      SqlObject("visit")
    )
