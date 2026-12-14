// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

package input

import cats.syntax.all.*
import grackle.Result
import lucuma.core.enums.CloneSequenceMode
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.odb.graphql.binding.*

final case class CopyObservationsInput(
  observationIds:       List[Observation.Id],
  destinationProgramId: Program.Id,
  groupId:              Option[Group.Id],
  afterObservationId:   Option[Observation.Id],
  copyFinderCharts:     Boolean,
  copyMosMasks:         Boolean,
  sequence:             CloneSequenceMode
)

object CopyObservationsInput:

  val Binding: Matcher[CopyObservationsInput] =
    ObjectFieldsBinding.rmap:
      case List(
        ObservationIdBinding.List("observationIds", rObservationIds),
        ProgramIdBinding("destinationProgramId", rProgramId),
        GroupIdBinding.Option("groupId", rGroupId),
        ObservationIdBinding.Option("afterObservationId", rAfter),
        BooleanBinding.Option("copyFinderCharts", rFinderCharts),
        BooleanBinding.Option("copyMosMasks", rMosMasks),
        CloneSequenceModeBinding.Option("sequence", rSequence)
      ) =>
        (rObservationIds, rProgramId, rGroupId, rAfter, rFinderCharts, rMosMasks, rSequence).parFlatMapN: (oids, pid, gid, after, finder, masks, seq) =>
          if gid.isDefined && after.isDefined then Result.failure("Only one of groupId and afterObservationId may be given.")
          else Result(CopyObservationsInput(oids, pid, gid, after, finder.getOrElse(false), masks.getOrElse(false), seq.getOrElse(CloneSequenceMode.None)))
