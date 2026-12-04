// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql.binding

import lucuma.core.enums.GmosNorthIfuFpu
import lucuma.core.enums.GmosSouthIfuFpu

val GmosNorthIfuFpuBinding: Matcher[GmosNorthIfuFpu] =
  enumeratedBinding

// Nothing generates a nod & shuffle sequence yet.
val GmosSouthIfuFpuBinding: Matcher[GmosSouthIfuFpu] =
  enumeratedBinding[GmosSouthIfuFpu].emap: fpu =>
    Either.cond(!fpu.isNodAndShuffle, fpu, s"The nod & shuffle IFU unit ${fpu.shortName} is not supported yet.")
