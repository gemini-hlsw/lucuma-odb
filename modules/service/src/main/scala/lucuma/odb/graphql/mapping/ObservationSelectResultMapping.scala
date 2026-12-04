// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql.mapping

import lucuma.odb.graphql.table.*

trait ObservationSelectResultMapping[F[_]]
  extends ObservationView[F]
     with ProgramView[F]
     with ResultMapping[F] {

  lazy val ObservationSelectResultMappings: List[TypeMapping] =
    List(
      topLevelSelectResultMappingAtPath(QueryType / "observations"),
      nestedSelectResultMappingAtPath(ProgramType / "observations", ProgramView.Id, Join(ProgramView.Id, ObservationView.ProgramId)),
    )

}
