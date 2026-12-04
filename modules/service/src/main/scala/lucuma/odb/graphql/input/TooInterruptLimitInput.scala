// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql.input

import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegInt
import lucuma.odb.data.Nullable
import lucuma.odb.graphql.binding.*

/** How many times staff let a program interrupt at each site. */
case class TooInterruptLimitInput(
  gn: Option[TooInterruptLimitInput.Site],
  gs: Option[TooInterruptLimitInput.Site]
)

object TooInterruptLimitInput:

  /** How many times staff let a program interrupt at one site; null for the default. */
  case class Site(
    explicitLimit: Nullable[NonNegInt]
  )

  object Site:
    val Binding: Matcher[Site] =
      ObjectFieldsBinding.rmap:
        case List(
          NonNegIntBinding.Nullable("explicitLimit", rExplicitLimit)
        ) => rExplicitLimit.map(apply)

  val Binding: Matcher[TooInterruptLimitInput] =
    ObjectFieldsBinding.rmap:
      case List(
        Site.Binding.NonNullable("gn", rGn),
        Site.Binding.NonNullable("gs", rGs)
      ) => (rGn, rGs).parMapN(apply)
