// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence
package gmos
package longslit

import cats.Eq
import cats.syntax.eq.*
import cats.syntax.option.*
import eu.timepit.refined.cats.*
import lucuma.core.enums.OffsetPurpose
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.core.model.sequence.arb.ArbTelescopeConfigSpec.given
import lucuma.core.model.sequence.gmos.GmosNodAndShuffleConfig
import lucuma.core.model.sequence.gmos.arb.ArbGmosNodAndShuffleConfig.given
import lucuma.odb.sequence.gmos.longslit.arb.ArbGmosLongSlitConfig.given
import monocle.Lens
import munit.ScalaCheckSuite
import org.scalacheck.Prop.*

class ConfigSuite extends ScalaCheckSuite:

  private def hash(config: Config.GmosNorth, nodAndShuffle: Option[GmosNodAndShuffleConfig]): List[Byte] =
    config.copy(nodAndShuffle = nodAndShuffle).hashBytes.toList

  private val Positions: List[Lens[GmosNodAndShuffleConfig, Option[TelescopeConfigSpec]]] =
    List(GmosNodAndShuffleConfig.explicitTelescopeConfigA, GmosNodAndShuffleConfig.explicitTelescopeConfigB)

  // Obscalc serves a cached result while the hash stays the same, so no part
  // of the option may be left out of it.
  property("every part of the nod & shuffle option changes the hash"):
    forAll { (config: Config.GmosNorth, ns: GmosNodAndShuffleConfig, other: GmosNodAndShuffleConfig) =>
      def assertChanges[A: Eq](part: Lens[GmosNodAndShuffleConfig, A]): Unit =
        if part.get(ns) =!= part.get(other) then
          assertNotEquals(hash(config, part.replace(part.get(other))(ns).some), hash(config, ns.some))

      // On with every default is not the same as off.
      assertNotEquals(hash(config, GmosNodAndShuffleConfig.Default.some), hash(config, none))

      Positions.foreach(assertChanges(_))
      assertChanges(GmosNodAndShuffleConfig.explicitUseElectronicOffsetting)
      assertChanges(GmosNodAndShuffleConfig.explicitShuffleOffset)
      assertChanges(GmosNodAndShuffleConfig.explicitTimePerPosition)
      assertChanges(GmosNodAndShuffleConfig.explicitShuffleCycles)
    }

  property("the purpose of a nod position changes the hash"):
    forAll { (config: Config.GmosNorth, spec: TelescopeConfigSpec) =>
      Positions.foreach: position =>
        def withPurpose(purpose: Option[OffsetPurpose]): List[Byte] =
          hash(config, position.replace(TelescopeConfigSpec.explicitPurpose.replace(purpose)(spec).some)(GmosNodAndShuffleConfig.Default).some)

        assertNotEquals(withPurpose(none), withPurpose(OffsetPurpose.Sky.some))
        assertNotEquals(withPurpose(OffsetPurpose.Object.some), withPurpose(OffsetPurpose.Sky.some))
    }
