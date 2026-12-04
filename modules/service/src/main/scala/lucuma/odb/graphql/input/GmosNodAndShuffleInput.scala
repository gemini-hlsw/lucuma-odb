// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package input

import cats.syntax.parallel.*
import lucuma.core.enums.UseElectronicOffsetting
import lucuma.core.math.Offset
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.gmos.GmosNodAndShuffle
import lucuma.odb.graphql.binding.*

object GmosNodAndShuffleInput {

  val Binding: Matcher[GmosNodAndShuffle] =
    ObjectFieldsBinding.rmap {
      case List(
        OffsetInput.Binding("posA", rPosA),
        OffsetInput.Binding("posB", rPosB),
        BooleanBinding("useElectronicOffsetting", rUseElectronicOffsetting),
        PosIntBinding("shuffleOffset", rShuffleOffset),
        PosIntBinding("shuffleCycles", rShuffleCycles)
      ) =>
        // The input has only the offset of each nod position so far.
        def position(offset: Offset): TelescopeConfig =
          TelescopeConfig.offset.replace(offset)(TelescopeConfig.Default)
        (rPosA.map(position), rPosB.map(position), rUseElectronicOffsetting.map(UseElectronicOffsetting(_)), rShuffleOffset, rShuffleCycles).parMapN(GmosNodAndShuffle(_, _, _, _, _))
    }
}
