// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence
package gmos
package longslit

import cats.Eq
import cats.syntax.eq.*
import cats.syntax.option.*
import eu.timepit.refined.cats.*
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.gmos.GmosNodAndShuffle
import lucuma.core.model.sequence.gmos.arb.ArbGmosNodAndShuffle.given
import lucuma.odb.sequence.gmos.longslit.arb.ArbGmosLongSlitConfig.given
import monocle.Lens
import munit.ScalaCheckSuite
import org.scalacheck.Prop.*

class ConfigSuite extends ScalaCheckSuite:

  private def hash(config: Config.GmosNorth, nodAndShuffle: Option[GmosNodAndShuffle]): List[Byte] =
    config.copy(nodAndShuffle = nodAndShuffle).hashBytes.toList

  // Obscalc serves a cached result while the hash stays the same, so no part
  // of the option may be left out of it.
  property("every part of the nod & shuffle option changes the hash"):
    forAll { (config: Config.GmosNorth, ns: GmosNodAndShuffle, other: GmosNodAndShuffle) =>
      def assertChanges[A: Eq](part: Lens[GmosNodAndShuffle, A]): Unit =
        if part.get(ns) =!= part.get(other) then
          assertNotEquals(hash(config, part.replace(part.get(other))(ns).some), hash(config, ns.some))

      assertNotEquals(hash(config, ns.some), hash(config, none))

      List(GmosNodAndShuffle.posA, GmosNodAndShuffle.posB).foreach: position =>
        assertChanges(position.andThen(TelescopeConfig.offset))
        assertChanges(position.andThen(TelescopeConfig.guiding))
        assertChanges(position.andThen(TelescopeConfig.purpose))

      assertChanges(GmosNodAndShuffle.useElectronicOffsetting)
      assertChanges(GmosNodAndShuffle.shuffleOffset)
      assertChanges(GmosNodAndShuffle.shuffleCycles)
    }
