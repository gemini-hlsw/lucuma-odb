// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql.binding

import grackle.Value.FloatValue
import grackle.Value.IntValue
import grackle.Value.StringValue

val LongBinding: Matcher[Long] =
  primitiveBinding("Long") {
    case IntValue(i)                => i.toLong
    case FloatValue(WholeLong(l))   => l
    case StringValue(LongString(l)) => l
  }

/** A `Double` with no fractional part that fits in a `Long`. */
private object WholeLong:
  def unapply(d: Double): Option[Long] =
    val l = d.toLong
    Option.when(d.isWhole && l.toDouble == d)(l)

private object LongString:
  def unapply(s: String): Option[Long] = s.toLongOption
