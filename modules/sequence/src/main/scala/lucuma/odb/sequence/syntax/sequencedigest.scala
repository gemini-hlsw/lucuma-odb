// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence.syntax

import cats.syntax.monoid.*
import eu.timepit.refined.types.numeric.NonNegInt
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.SequenceDigest
import lucuma.core.model.sequence.Step
import lucuma.core.model.sequence.StepCheck
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.exposure.PendingExposureRules
import lucuma.core.model.sequence.gmos.GmosNodAndShuffle

trait ToSequenceDigestOps:

  // Where the telescope points during a step.  A step that nods and shuffles
  // is never at its own position: it nods between two positions relative to
  // it, each with its own guiding, which is where a guide star is needed.
  private def telescopeConfigs[D](
    step:          Step[D],
    nodAndShuffle: Option[GmosNodAndShuffle]
  ): List[TelescopeConfig] =
    nodAndShuffle
      .filter(_ => GmosNodAndShuffle.appliesTo(step.stepConfig, step.observeClass))
      .fold(List(step.telescopeConfig)): ns =>
        List(ns.telescopeConfigA, ns.telescopeConfigB).map(TelescopeConfig.offset.modify(_ + step.telescopeConfig.offset))

  extension (self: SequenceDigest)

    /**
     * Adds an atom to the digest, checking its steps (see `StepCheck`) as it
     * goes.
     */
    def add[D: StepCheck](a: Atom[D], ctx: PendingExposureRules.Context): SequenceDigest =
      SequenceDigest(
        observeClass           = self.observeClass |+| a.observeClass,
        timeEstimate           = self.timeEstimate |+| a.timeEstimate,
        telescopeConfigs       = self.telescopeConfigs ++ a.steps.toList.flatMap(telescopeConfigs(_, ctx.gmosNodAndShuffle)),
        atomCount              = NonNegInt.unsafeFrom(self.atomCount.value + 1),
        gcalSets               =
          if a.steps.exists(_.stepConfig.usesGcalUnit) then NonNegInt.unsafeFrom(self.gcalSets.value + 1)
          else self.gcalSets,
        steps                  = a.steps.toList.foldLeft(self.steps)(_.add(_)),
        executionState         = self.executionState,
        stepViolations         =
          self.stepViolations ++ a.steps.toList.flatMap(StepCheck[D].violations(_, ctx))
      )

object sequencedigest extends ToSequenceDigestOps
