// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package input

import cats.syntax.parallel.*
import grackle.Path
import grackle.Predicate
import grackle.Predicate.*
import lucuma.core.util.TimeSpan
import lucuma.odb.data.UnchargedTimeCategory
import lucuma.odb.graphql.binding.*

object WhereUnchargedTime:

  def binding(path: Path): Matcher[Predicate] =
    val WhereCategoryBinding = WhereEq.binding(path / "category", enumeratedBinding[UnchargedTimeCategory])
    val WhereDurationBinding = WhereOrder.binding[TimeSpan](path / "duration", TimeSpanInput.Binding)

    ObjectFieldsBinding.rmap:
      case List(
        WhereCategoryBinding.Option("category", rCategory),
        WhereDurationBinding.Option("duration", rDuration)
      ) =>
        (rCategory, rDuration).parMapN: (category, duration) =>
          and(List(category, duration).flatten)
