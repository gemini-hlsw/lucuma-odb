// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql.binding

import grackle.Value.FloatValue
import grackle.Value.IntValue
import grackle.Value.StringValue

import scala.util.Try

val BigDecimalBinding: Matcher[BigDecimal] =
  primitiveBinding("BigDecimal") {
    case IntValue(i)                      => BigDecimal(i)
    case FloatValue(d)                    => BigDecimal(d)
    case StringValue(BigDecimalString(d)) => d
  }

private object BigDecimalString:
  def unapply(s: String): Option[BigDecimal] = Try(BigDecimal(s)).toOption
