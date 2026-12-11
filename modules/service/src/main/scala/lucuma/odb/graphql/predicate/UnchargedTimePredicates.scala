// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql.predicate

import grackle.Path
import lucuma.core.enums.Site
import lucuma.core.util.Timestamp

import java.time.LocalDate

class UnchargedTimePredicates(path: Path):
  lazy val site  = LeafPredicates[Site](path / "site")
  lazy val date  = LeafPredicates[LocalDate](path / "date")
  lazy val start = LeafPredicates[Timestamp](path / "start")
