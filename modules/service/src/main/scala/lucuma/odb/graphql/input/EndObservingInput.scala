// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql.input

import cats.syntax.parallel.*
import lucuma.core.enums.Site
import lucuma.core.util.IdempotencyKey
import lucuma.core.util.Timestamp
import lucuma.odb.graphql.binding.*

case class EndObservingInput(
  site:           Site,
  clientTime:     Option[Timestamp],
  idempotencyKey: Option[IdempotencyKey]
)

object EndObservingInput:

  val Binding: Matcher[EndObservingInput] =
    ObjectFieldsBinding.rmap:
      case List(
        SiteBinding("site", rSite),
        TimestampBinding.Option("clientTime", rClientTime),
        IdempotencyKeyBinding.Option("idempotencyKey", rIdm)
      ) =>
        (rSite, rClientTime, rIdm).parMapN(EndObservingInput.apply)
