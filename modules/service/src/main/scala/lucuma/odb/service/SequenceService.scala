// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.Applicative
import cats.Order.catsKernelOrderingForOrder
import cats.data.NonEmptyList
import cats.effect.Concurrent
import cats.effect.std.UUIDGen
import cats.syntax.applicative.*
import cats.syntax.apply.*
import cats.syntax.either.*
import cats.syntax.eq.*
import cats.syntax.flatMap.*
import cats.syntax.foldable.*
import cats.syntax.functor.*
import cats.syntax.option.*
import cats.syntax.traverse.*
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.string.NonEmptyString
import fs2.Pipe
import fs2.Pure
import fs2.Stream
import grackle.Result
import grackle.ResultT
import lucuma.core.enums.Breakpoint
import lucuma.core.enums.ChargeClass
import lucuma.core.enums.CloneSequenceMode
import lucuma.core.enums.GhostResolutionMode
import lucuma.core.enums.GnirsWellDepth
import lucuma.core.enums.Instrument
import lucuma.core.enums.ObserveClass
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.SequenceType
import lucuma.core.enums.SmartGcalType
import lucuma.core.enums.StepGuideState
import lucuma.core.enums.StepType
import lucuma.core.model.Attachment
import lucuma.core.model.Defined
import lucuma.core.model.MaskDefinition
import lucuma.core.model.Observation
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.AtomDigest
import lucuma.core.model.sequence.CategorizedTime
import lucuma.core.model.sequence.Step
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.StepEstimate
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.flamingos2.Flamingos2DynamicConfig
import lucuma.core.model.sequence.flamingos2.Flamingos2StaticConfig
import lucuma.core.model.sequence.ghost.GhostDynamicConfig
import lucuma.core.model.sequence.ghost.GhostStaticConfig
import lucuma.core.model.sequence.gmos.DynamicConfig.GmosNorth
import lucuma.core.model.sequence.gmos.DynamicConfig.GmosSouth
import lucuma.core.model.sequence.gmos.GmosFpuMask
import lucuma.core.model.sequence.gmos.StaticConfig.GmosNorth as GmosNorthStatic
import lucuma.core.model.sequence.gmos.StaticConfig.GmosSouth as GmosSouthStatic
import lucuma.core.model.sequence.gnirs.GnirsDynamicConfig
import lucuma.core.model.sequence.gnirs.GnirsStaticConfig
import lucuma.core.model.sequence.igrins2.Igrins2DynamicConfig
import lucuma.core.model.sequence.igrins2.Igrins2StaticConfig
import lucuma.core.model.sequence.scorpio.ScorpioDynamicConfig
import lucuma.core.model.sequence.scorpio.ScorpioStaticConfig
import lucuma.core.util.Enumerated
import lucuma.core.util.TimeSpan
import lucuma.core.util.Uid
import lucuma.odb.data.OdbError
import lucuma.odb.data.OdbErrorExtensions.*
import lucuma.odb.graphql.input.StepInput
import lucuma.odb.graphql.mapping.AccessControl.CheckedWithId
import lucuma.odb.logic.Generator.SequenceAtomLimit
import lucuma.odb.logic.SmartGcalImplementation
import lucuma.odb.logic.TimeEstimateCalculatorImplementation
import lucuma.odb.sequence.ObservingMode
import lucuma.odb.sequence.OffsetPurposeDefaults
import lucuma.odb.sequence.SmartGcalExpander
import lucuma.odb.sequence.StepTimeEstimateCalculator
import lucuma.odb.sequence.data.ProtoAtom
import lucuma.odb.sequence.data.ProtoStep
import lucuma.odb.sequence.data.StreamingExecutionConfig
import lucuma.odb.sequence.data.UnsplittableAtom
import lucuma.odb.sequence.daytimecal.Config as DaytimeConfig
import lucuma.odb.sequence.daytimecal.InstrumentSetup
import lucuma.odb.sequence.daytimecal.StaticConfigs as DaytimeStatics
import lucuma.odb.sequence.gcalClass
import lucuma.odb.sequence.scorpio.longslit.LongSlit as ScorpioLongSlit
import lucuma.odb.sequence.util.AtomBuilder
import lucuma.odb.sequence.util.StepInsertion
import lucuma.odb.util.Codecs.*
import lucuma.odb.util.Flamingos2Codecs.*
import lucuma.odb.util.GhostCodecs.*
import lucuma.odb.util.GmosCodecs.*
import lucuma.odb.util.GnirsCodecs.*
import lucuma.odb.util.Igrins2Codecs.*
import lucuma.odb.util.ScorpioCodecs.*
import skunk.*
import skunk.codec.boolean.bool
import skunk.codec.numeric.int2
import skunk.codec.numeric.int4
import skunk.codec.text.text
import skunk.implicits.*

import java.util.UUID
import scala.annotation.unused

import Services.Syntax.*

/**
 * Which batch (`t_atom.c_batch`) newly inserted atoms join. A batch is one
 * run of a sequence: materialization and the acquisition resets open the next
 * one, while a replacement continues the current one so that the run reads as
 * its executed steps followed by the replacement. Resetting a customized
 * acquisition copies the current batch.
 */
enum AtomBatch:
  case Next, Current

trait SequenceService[F[_]]:

  def insertAtomDigests(
    observationId: Observation.Id,
    digests:       Stream[F, AtomDigest]
  )(using Transaction[F], Services.ServiceAccess): F[Unit]

  /**
   * Selects up to `limit` atom digests of the given observations, ordered by
   * observation (as `Observation.Id` orders them) and atom index, starting with
   * the first observation after `after` (or from the beginning if `None`).  The
   * result is fully materialized so that it cannot outlive the transaction;
   * callers read a large result one page per transaction, and pass many
   * observations in batches to stay within the bind-parameter limit.  The last
   * observation of a full page may be cut short by the limit.
   */
  def selectAtomDigests(
    which: List[Observation.Id],
    after: Option[Observation.Id],
    limit: PosInt
  )(using Transaction[F], Services.ServiceAccess): F[List[(Observation.Id, Short, AtomDigest)]]

  def isMaterialized(
    observationId: Observation.Id,
    sequenceType:  SequenceType
  )(using Transaction[F]): F[Boolean]

  def replaceFlamingos2Sequence(
    observationId:      Observation.Id,
    sequenceType:       SequenceType,
    sequence:           List[ProtoAtom[ProtoStep[Flamingos2DynamicConfig]]],
    batch:              AtomBatch,
    abandonOngoingStep: Boolean,
    customized:         Boolean      = true,
    namespace:          Option[UUID] = None
  )(using Transaction[F]): F[Result[Stream[Pure, Atom[Flamingos2DynamicConfig]]]]

  def replaceFlamingos2Sequence(
    checked: CheckedWithId[(SequenceType, List[ProtoAtom[StepInput.Spec[Flamingos2DynamicConfig]]]), Observation.Id],
    abandonOngoingStep: Boolean
  )(using Transaction[F]): F[Result[Stream[Pure, Atom[Flamingos2DynamicConfig]]]]

  def selectOrComputeGhostStatic(
    observationId: Observation.Id
  )(using Transaction[F]): F[Either[OdbError, GhostStaticConfig]]

  def replaceGhostSequence(
    observationId:      Observation.Id,
    sequenceType:       SequenceType,
    sequence:           List[ProtoAtom[ProtoStep[GhostDynamicConfig]]],
    batch:              AtomBatch,
    abandonOngoingStep: Boolean,
    customized:         Boolean      = true,
    namespace:          Option[UUID] = None
  )(using Transaction[F]): F[Result[Stream[Pure, Atom[GhostDynamicConfig]]]]

  def replaceGhostSequence(
    checked: CheckedWithId[(SequenceType, List[ProtoAtom[StepInput.Spec[GhostDynamicConfig]]]), Observation.Id],
    abandonOngoingStep: Boolean
  )(using Transaction[F]): F[Result[Stream[Pure, Atom[GhostDynamicConfig]]]]

  def replaceGmosNorthSequence(
    observationId:      Observation.Id,
    sequenceType:       SequenceType,
    sequence:           List[ProtoAtom[ProtoStep[GmosNorth]]],
    batch:              AtomBatch,
    abandonOngoingStep: Boolean,
    customized:         Boolean      = true,
    namespace:          Option[UUID] = None
  )(using Transaction[F]): F[Result[Stream[Pure, Atom[GmosNorth]]]]

  def replaceGmosNorthSequence(
    checked: CheckedWithId[(SequenceType, List[ProtoAtom[StepInput.Spec[GmosNorth]]]), Observation.Id],
    abandonOngoingStep: Boolean
  )(using Transaction[F]): F[Result[Stream[Pure, Atom[GmosNorth]]]]

  def replaceGmosSouthSequence(
    observationId:      Observation.Id,
    sequenceType:       SequenceType,
    sequence:           List[ProtoAtom[ProtoStep[GmosSouth]]],
    batch:              AtomBatch,
    abandonOngoingStep: Boolean,
    customized:         Boolean      = true,
    namespace:          Option[UUID] = None
  )(using Transaction[F]): F[Result[Stream[Pure, Atom[GmosSouth]]]]

  def replaceGmosSouthSequence(
    checked: CheckedWithId[(SequenceType, List[ProtoAtom[StepInput.Spec[GmosSouth]]]), Observation.Id],
    abandonOngoingStep: Boolean
  )(using Transaction[F]): F[Result[Stream[Pure, Atom[GmosSouth]]]]

  /**
   * Fails if a step of the sequence is executing, since an edit of the
   * sequence would modify that step.
   */
  def requireNoOngoingStep(
    observationId: Observation.Id,
    sequenceType:  SequenceType
  )(using Transaction[F]): F[Either[OdbError, Unit]]

  def resetFlamingos2Acquisition(
    observationId:      Observation.Id,
    sequence:           Stream[F, Atom[Flamingos2DynamicConfig]],
    abandonOngoingStep: Boolean
  )(using Transaction[F], Services.ServiceAccess): F[Either[OdbError, Unit]]

  def resetGmosNorthAcquisition(
    observationId:      Observation.Id,
    sequence:           Stream[F, Atom[GmosNorth]],
    abandonOngoingStep: Boolean
  )(using Transaction[F], Services.ServiceAccess): F[Either[OdbError, Unit]]

  def resetGmosSouthAcquisition(
    observationId:      Observation.Id,
    sequence:           Stream[F, Atom[GmosSouth]],
    abandonOngoingStep: Boolean
  )(using Transaction[F], Services.ServiceAccess): F[Either[OdbError, Unit]]

  def resetGnirsAcquisition(
    observationId:      Observation.Id,
    sequence:           Stream[F, Atom[GnirsDynamicConfig]],
    abandonOngoingStep: Boolean
  )(using Transaction[F], Services.ServiceAccess): F[Either[OdbError, Unit]]

  def insertFlamingos2Sequence(
    observationId: Observation.Id,
    sequenceType:  SequenceType,
    sequence:      Stream[F, Atom[Flamingos2DynamicConfig]]
  )(using Transaction[F], Services.ServiceAccess): F[Unit]

  def insertGhostSequence(
    observationId:  Observation.Id,
    sequenceType:   SequenceType,
    sequence:       Stream[F, Atom[GhostDynamicConfig]]
  )(using Transaction[F], Services.ServiceAccess): F[Unit]

  def insertGmosNorthSequence(
    observationId: Observation.Id,
    sequenceType:  SequenceType,
    sequence:      Stream[F, Atom[GmosNorth]]
  )(using Transaction[F], Services.ServiceAccess): F[Unit]

  def insertGmosSouthSequence(
    observationId: Observation.Id,
    sequenceType:  SequenceType,
    sequence:      Stream[F, Atom[GmosSouth]]
  )(using Transaction[F], Services.ServiceAccess): F[Unit]

  def materializeFlamingos2ExecutionConfig(
    observationId: Observation.Id,
    stream:        StreamingExecutionConfig[F, Flamingos2StaticConfig, Flamingos2DynamicConfig],
    sequenceTypes: Set[SequenceType] = Enumerated[SequenceType].all.toSet
  )(using Transaction[F], Services.ServiceAccess): F[Unit]

  def materializeGhostExecutionConfig(
    observationId: Observation.Id,
    stream:        StreamingExecutionConfig[F, GhostStaticConfig, GhostDynamicConfig],
    sequenceTypes: Set[SequenceType] = Enumerated[SequenceType].all.toSet
  )(using Transaction[F], Services.ServiceAccess): F[Unit]

  def materializeGmosNorthExecutionConfig(
    observationId: Observation.Id,
    stream:        StreamingExecutionConfig[F, GmosNorthStatic, GmosNorth],
    sequenceTypes: Set[SequenceType] = Enumerated[SequenceType].all.toSet
  )(using Transaction[F], Services.ServiceAccess): F[Unit]

  def materializeGmosSouthExecutionConfig(
    observationId: Observation.Id,
    stream:        StreamingExecutionConfig[F, GmosSouthStatic, GmosSouth],
    sequenceTypes: Set[SequenceType] = Enumerated[SequenceType].all.toSet
  )(using Transaction[F], Services.ServiceAccess): F[Unit]

  def selectFlamingos2Sequence(
    observationId: Observation.Id,
    sequenceType:  SequenceType,
    staticConfig:  Flamingos2StaticConfig
  )(using Transaction[F]): F[Option[Stream[F, Atom[Flamingos2DynamicConfig]]]]

  def selectGhostSequence(
    observationId: Observation.Id,
    sequenceType:  SequenceType,
    staticConfig:  GhostStaticConfig
  )(using Transaction[F]): F[Option[Stream[F, Atom[GhostDynamicConfig]]]]

  def selectGmosNorthSequence(
    observationId: Observation.Id,
    sequenceType:  SequenceType,
    staticConfig:  GmosNorthStatic
  )(using Transaction[F]): F[Option[Stream[F, Atom[GmosNorth]]]]

  def selectGmosSouthSequence(
    observationId: Observation.Id,
    sequenceType:  SequenceType,
    staticConfig:  GmosSouthStatic
  )(using Transaction[F]): F[Option[Stream[F, Atom[GmosSouth]]]]

  def replaceIgrins2Sequence(
    observationId:      Observation.Id,
    sequenceType:       SequenceType,
    sequence:           List[ProtoAtom[ProtoStep[Igrins2DynamicConfig]]],
    batch:              AtomBatch,
    abandonOngoingStep: Boolean,
    customized:         Boolean      = true,
    namespace:          Option[UUID] = None
  )(using Transaction[F]): F[Result[Stream[Pure, Atom[Igrins2DynamicConfig]]]]

  def replaceIgrins2Sequence(
    checked: CheckedWithId[(SequenceType, List[ProtoAtom[StepInput.Spec[Igrins2DynamicConfig]]]), Observation.Id],
    abandonOngoingStep: Boolean
  )(using Transaction[F]): F[Result[Stream[Pure, Atom[Igrins2DynamicConfig]]]]

  def insertIgrins2Sequence(
    observationId: Observation.Id,
    sequenceType:  SequenceType,
    sequence:      Stream[F, Atom[Igrins2DynamicConfig]]
  )(using Transaction[F], Services.ServiceAccess): F[Unit]

  def materializeIgrins2ExecutionConfig(
    observationId: Observation.Id,
    stream:        StreamingExecutionConfig[F, Igrins2StaticConfig, Igrins2DynamicConfig],
    sequenceTypes: Set[SequenceType] = Enumerated[SequenceType].all.toSet
  )(using Transaction[F], Services.ServiceAccess): F[Unit]

  def selectIgrins2Sequence(
    observationId: Observation.Id,
    sequenceType:  SequenceType,
    staticConfig:  Igrins2StaticConfig
  )(using Transaction[F]): F[Option[Stream[F, Atom[Igrins2DynamicConfig]]]]

  def selectOrComputeScorpioStatic(
    observationId: Observation.Id
  )(using Transaction[F]): F[ScorpioStaticConfig]

  def replaceScorpioSequence(
    observationId:      Observation.Id,
    sequenceType:       SequenceType,
    sequence:           List[ProtoAtom[ProtoStep[ScorpioDynamicConfig]]],
    batch:              AtomBatch,
    abandonOngoingStep: Boolean,
    customized:         Boolean      = true,
    namespace:          Option[UUID] = None
  )(using Transaction[F]): F[Result[Stream[Pure, Atom[ScorpioDynamicConfig]]]]

  def insertScorpioSequence(
    observationId:  Observation.Id,
    sequenceType:   SequenceType,
    sequence:       Stream[F, Atom[ScorpioDynamicConfig]]
  )(using Transaction[F], Services.ServiceAccess): F[Unit]

  def materializeScorpioExecutionConfig(
    observationId: Observation.Id,
    stream:        StreamingExecutionConfig[F, ScorpioStaticConfig, ScorpioDynamicConfig],
    sequenceTypes: Set[SequenceType] = Enumerated[SequenceType].all.toSet
  )(using Transaction[F], Services.ServiceAccess): F[Unit]

  def selectScorpioSequence(
    observationId: Observation.Id,
    sequenceType:  SequenceType,
    staticConfig:  ScorpioStaticConfig
  )(using Transaction[F]): F[Option[Stream[F, Atom[ScorpioDynamicConfig]]]]

  def replaceGnirsSequence(
    observationId:      Observation.Id,
    sequenceType:       SequenceType,
    sequence:           List[ProtoAtom[ProtoStep[GnirsDynamicConfig]]],
    batch:              AtomBatch,
    abandonOngoingStep: Boolean,
    customized:         Boolean      = true,
    namespace:          Option[UUID] = None
  )(using Transaction[F]): F[Result[Stream[Pure, Atom[GnirsDynamicConfig]]]]

  def replaceGnirsSequence(
    checked: CheckedWithId[(SequenceType, List[ProtoAtom[StepInput.Spec[GnirsDynamicConfig]]]), Observation.Id],
    abandonOngoingStep: Boolean
  )(using Transaction[F]): F[Result[Stream[Pure, Atom[GnirsDynamicConfig]]]]

  def insertGnirsSequence(
    observationId: Observation.Id,
    sequenceType:  SequenceType,
    sequence:      Stream[F, Atom[GnirsDynamicConfig]]
  )(using Transaction[F], Services.ServiceAccess): F[Unit]

  def materializeGnirsExecutionConfig(
    observationId: Observation.Id,
    stream:        StreamingExecutionConfig[F, GnirsStaticConfig, GnirsDynamicConfig],
    sequenceTypes: Set[SequenceType] = Enumerated[SequenceType].all.toSet
  )(using Transaction[F], Services.ServiceAccess): F[Unit]

  def selectGnirsSequence(
    observationId: Observation.Id,
    sequenceType:  SequenceType,
    staticConfig:  GnirsStaticConfig
  )(using Transaction[F]): F[Option[Stream[F, Atom[GnirsDynamicConfig]]]]

  def deleteSequence(
    observationId: Observation.Id
  )(using Transaction[F]): F[Result[Unit]]

  /**
   * Restarts a customized acquisition from a fresh copy of its edited steps:
   * pending steps are deleted and the latest batch of atoms re-inserted as
   * pending steps.  Executed steps remain as history.  Fails while a step is
   * executing.
   *
   * @return `true` if the acquisition was customized and reset, `false` if it
   *         is not customized (nothing is changed)
   */
  def resetCustomizedAcquisition(
    observationId:      Observation.Id,
    abandonOngoingStep: Boolean
  )(using Transaction[F], Services.ServiceAccess): F[Result[Boolean]]

  /**
   * Copies the materialized `sequenceTypes` sequences of `source` into `clone`,
   * as pending steps, according to `mode`.  A sequence type that is not
   * materialized, or that has nothing to copy, is left to be generated.  For a
   * clone in another program, `mask` gives the mask that takes the place of
   * each mask the copied steps use.
   */
  def cloneSequence(
    source:        Observation.Id,
    clone:         Observation.Id,
    mode:          CloneSequenceMode,
    sequenceTypes: List[SequenceType],
    mask:          Option[Attachment.Id => F[Result[Attachment.Id]]] = None
  )(using Transaction[F]): F[Result[Unit]]

  /**
   * Inserts the GCAL steps that the given smart GCAL types expand to into a
   * materialized sequence, immediately after `afterStepId` or, if not
   * specified, as the next steps to execute.  The smart GCAL lookup is based
   * on the instrument configuration of `referenceStepId`, which defaults to
   * the most recently executed step (or the first step if nothing has been
   * executed).  The types are expanded in the order given, and a repeated type
   * is expanded again for each occurrence.  See `StepInsertion` for the atom
   * in which they are placed.  The sequence is marked as customized.
   *
   * @return ids of the inserted steps, in sequence order
   */
  def insertSmartGcal(
    observationId:   Observation.Id,
    sequenceType:    SequenceType,
    smartGcalTypes:  NonEmptyList[SmartGcalType],
    referenceStepId: Option[Step.Id],
    afterStepId:     Option[Step.Id]
  )(using Transaction[F]): F[Result[NonEmptyList[Step.Id]]]

object SequenceService:

  private val BatchSize = 256

  def instantiate[F[_]: Concurrent: UUIDGen](
    estimator: TimeEstimateCalculatorImplementation.ForInstrumentMode
  )(using Services[F]): SequenceService[F] =
    new SequenceService[F]:

      override def insertAtomDigests(
        observationId: Observation.Id,
        digests:       Stream[F, AtomDigest]
      )(using Transaction[F], Services.ServiceAccess): F[Unit] =
        val insert =
          digests
            .zipWithIndex
            .map: (d, i) =>
              (observationId, i.toShort, d)
            .chunkN(256)
            .evalTap: c =>
              val lst = c.toList
              session.execute(Statements.insertAtomDigest(lst))(lst)

        for
          _ <- session.execute(Statements.DeleteAtomDigests)(observationId)
          _ <- insert.compile.drain
        yield ()

      override def selectAtomDigests(
        which: List[Observation.Id],
        after: Option[Observation.Id],
        limit: PosInt
      )(using Transaction[F], Services.ServiceAccess): F[List[(Observation.Id, Short, AtomDigest)]] =
        if which.isEmpty then List.empty.pure[F]
        else
          val af = Statements.selectAtomDigests(which, after, limit)
          session.execute(af.fragment.query(Statements.atom_digest_row))(af.argument)

      /**
       * Marks ongoing steps as abandoned and deletes any steps that are
       * `not_started`.
       */
      private def abandonAndDeleteUnexecuted(
        observationId: Observation.Id,
        sequenceType:  SequenceType
      ): F[Unit] =
        session.execute(Statements.AbandonAndDeleteUnexecuted)(observationId, sequenceType).void

      override def insertFlamingos2Sequence(
        observationId:  Observation.Id,
        sequenceType:   SequenceType,
        sequence:       Stream[F, Atom[Flamingos2DynamicConfig]]
      )(using Transaction[F], Services.ServiceAccess): F[Unit] =
        insertSequence(
          Instrument.Flamingos2,
          observationId,
          sequenceType,
          sequence,
          AtomBatch.Next,
          Flamingos2SequenceService.Statements.insertDynamics
        )

      override def insertGhostSequence(
        observationId:  Observation.Id,
        sequenceType:   SequenceType,
        sequence:       Stream[F, Atom[GhostDynamicConfig]]
      )(using Transaction[F], Services.ServiceAccess): F[Unit] =
        insertSequence(
          Instrument.Ghost,
          observationId,
          sequenceType,
          sequence,
          AtomBatch.Next,
          GhostSequenceService.Statements.insertDynamics
        )

      override def insertGmosNorthSequence(
        observationId:  Observation.Id,
        sequenceType:   SequenceType,
        sequence:       Stream[F, Atom[GmosNorth]]
      )(using Transaction[F], Services.ServiceAccess): F[Unit] =
        insertSequence(
          Instrument.GmosNorth,
          observationId,
          sequenceType,
          sequence,
          AtomBatch.Next,
          GmosSequenceService.Statements.insertNorthDynamics
        )

      override def insertGmosSouthSequence(
        observationId:  Observation.Id,
        sequenceType:   SequenceType,
        sequence:       Stream[F, Atom[GmosSouth]]
      )(using Transaction[F], Services.ServiceAccess): F[Unit] =
        insertSequence(
          Instrument.GmosSouth,
          observationId,
          sequenceType,
          sequence,
          AtomBatch.Next,
          GmosSequenceService.Statements.insertSouthDynamics
        )

      override def insertIgrins2Sequence(
        observationId:  Observation.Id,
        sequenceType:   SequenceType,
        sequence:       Stream[F, Atom[Igrins2DynamicConfig]]
      )(using Transaction[F], Services.ServiceAccess): F[Unit] =
        insertSequence(
          Instrument.Igrins2,
          observationId,
          sequenceType,
          sequence,
          AtomBatch.Next,
          Igrins2SequenceService.Statements.insertDynamics
        )

      override def insertGnirsSequence(
        observationId:  Observation.Id,
        sequenceType:   SequenceType,
        sequence:       Stream[F, Atom[GnirsDynamicConfig]]
      )(using Transaction[F], Services.ServiceAccess): F[Unit] =
        insertSequence(
          Instrument.Gnirs,
          observationId,
          sequenceType,
          sequence,
          AtomBatch.Next,
          GnirsSequenceService.Statements.insertDynamics
        )

      /**
       * Resolves `batch` to a batch number.  Every caller has already locked
       * the t_sequence_materialization row (markMaterializedOrUpdate /
       * markMaterializedOrDoNothing), so this sees the batches of any
       * concurrent writer that committed.
       */
      private def selectAtomBatch(
        observationId: Observation.Id,
        sequenceType:  SequenceType,
        batch:         AtomBatch
      ): F[Int] =
        val query: Query[(Observation.Id, SequenceType), Int] =
          batch match
            case AtomBatch.Next    => Statements.SelectNextAtomBatch
            case AtomBatch.Current => Statements.SelectCurrentAtomBatch
        session.unique(query)(observationId, sequenceType)

      private def insertSequence[D](
        instrument:       Instrument,
        observationId:    Observation.Id,
        sequenceType:     SequenceType,
        sequence:         Stream[F, Atom[D]],
        batch:            AtomBatch,
        insertInstConfig: (rows: List[(Step.Id, D)]) => Command[rows.type]
      ): F[Unit] =
        selectAtomBatch(observationId, sequenceType, batch).flatMap: b =>
          insertSequenceInBatch(instrument, observationId, sequenceType, sequence, b, insertInstConfig)

      private def insertSequenceInBatch[D](
        instrument:       Instrument,
        observationId:    Observation.Id,
        sequenceType:     SequenceType,
        sequence:         Stream[F, Atom[D]],
        batch:            Int,
        insertInstConfig: (rows: List[(Step.Id, D)]) => Command[rows.type]
      ): F[Unit] =

        def atom(batch: Int): Pipe[F, Atom[D], Nothing] = atomStream =>
          atomStream
            .zipWithIndex
            .map { case (atom, idx) =>
              (atom.id, observationId, sequenceType, instrument, idx.toInt, atom.description.map(_.value), batch)
            }
            .chunkN(BatchSize)
            .evalMap { c =>
              val rows = c.toList
              session.execute(Statements.insertAtoms(rows))(rows)
            }
            .drain

        val step: Pipe[F, Atom[D], Nothing] = atomStream =>
          atomStream
            .flatMap: atom =>
              Stream.emits(
                atom.steps.toList.zipWithIndex.tupleLeft(atom.id).map { case (aid, (step, idx)) =>
                  (step.id, aid, instrument, step.stepConfig.stepType, idx, step.observeClass,
                   step.estimate.total, step.telescopeConfig, step.breakpoint)
                }
              )
            .chunkN(BatchSize)
            .evalMap { c =>
              val rows = c.toList
              session.execute(Statements.insertSteps(rows))(rows)
            }
            .drain

        val gcal: Pipe[F, Atom[D], Nothing] = atomStream =>
          atomStream
            .flatMap: atom =>
              Stream.emits(
                atom.steps.toList.flatMap: step =>
                  StepConfig.gcal.getOption(step.stepConfig).tupleLeft(step.id)
              )
            .chunkN(BatchSize)
            .evalMap { c =>
              val rows = c.toList
              session.execute(Statements.insertGcalConfigs(rows))(rows)
            }
            .drain

        val instrumentConfig: Pipe[F, Atom[D], Nothing] = atomStream =>
          atomStream
            .flatMap: atom =>
              Stream.emits(
                atom.steps.toList.map: step =>
                  (step.id, step.instrumentConfig)
              )
            .chunkN(BatchSize)
            .evalMap { c =>
              val rows = c.toList
              session.execute(insertInstConfig(rows))(rows)
            }
            .drain

        sequence
          .broadcastThrough(atom(batch), step, gcal, instrumentConfig)
          .compile
          .drain

      extension [D](p: ProtoStep[D])
        def toStep(sid: Step.Id, estimate: StepEstimate): Step[D] =
          Step(sid, p.value, p.stepConfig, p.telescopeConfig, estimate, p.observeClass, p.breakpoint)

      // Groups adjacent rows that share an atom id.
      private def groupByAtom[A, B](
        f: (Atom.Id, Option[NonEmptyString], NonEmptyList[A]) => B
      ): Pipe[F, (Atom.Id, Option[String], A), B] =
        _.groupAdjacentBy(_._1)
         .map: (aid, chunk) =>
           f(
             aid,
             chunk.head.flatMap(_._2).flatMap(NonEmptyString.from(_).toOption),
             NonEmptyList.fromListUnsafe(chunk.map(_._3).toList)
           )

      // Turns a stream of ProtoStep into an atom by running the time estimation
      // and grouping the steps by atom id.
      private def atomPipe[S, D](
        static:    S,
        estimator: StepTimeEstimateCalculator[S, D]
      ): Pipe[F, (Atom.Id, Option[String], Step.Id, ProtoStep[D]), Atom[D]] =
        _.mapAccumulate(StepTimeEstimateCalculator.Last.empty[D]) {
          case (last, (aid, desc, sid, protoStep)) =>
            val (lastʹ, estimate) = estimator.estimateOne(static, protoStep).run(last).value
            (lastʹ, (aid, desc, protoStep.toStep(sid, estimate)))
        }
        .map(_._2)
        .through(groupByAtom(Atom(_, _, _)))

      override def isMaterialized(
        observationId: Observation.Id,
        sequenceType:  SequenceType
      )(using Transaction[F]): F[Boolean] =
        session.unique(Statements.IsMaterialized)(observationId, sequenceType)

      /**
       * Marks the sequence as materialized, or if already materialized does
       * nothing.
       *
       * @return `true` if a new row was inserted, `false` if nothing changed
       */
      private def markMaterializedOrDoNothing(
        observationId: Observation.Id,
        sequenceType:  SequenceType
      ): F[Boolean] =
        session.unique(Statements.MarkMaterializedOrDoNothing)(observationId, sequenceType)

      /**
       * Locks the sequence's t_sequence_materialization row, if there is one.
       *
       * @return `true` if the sequence is materialized (and now locked)
       */
      private def lockMaterialization(
        observationId: Observation.Id,
        sequenceType:  SequenceType
      )(using @unused t: Transaction[F]): F[Boolean] =
        session.option(Statements.LockMaterialization)(observationId, sequenceType).map(_.isDefined)

      /**
       * Takes the observation's execution lock, the one that step events take
       * before their triggers invalidate the obscalc result and delete the
       * execution digest.  Sequence writers take it after the materialization
       * row lock but before the first write to t_sequence_materialization,
       * whose triggers lock the same t_obscalc and t_execution_digest rows.
       * Taking it any later inverts the order of step events and risks a
       * deadlock with an executing observation.  The lock order is:
       *
       *   t_sequence_materialization -> t_observation_execution -> t_obscalc
       */
      private def lockObservationExecution(
        observationId: Observation.Id
      )(using @unused t: Transaction[F]): F[Unit] =
        session.unique(Statements.LockObservationExecution)(observationId).void

      override def requireNoOngoingStep(
        observationId: Observation.Id,
        sequenceType:  SequenceType
      )(using Transaction[F]): F[Either[OdbError, Unit]] =
        session.option(Statements.SelectOngoingStep)(observationId, sequenceType).map:
          _.toLeft(()).leftMap: stepId =>
            OdbError.InvalidArgument(s"The ${sequenceType.tag} sequence of observation $observationId cannot be edited while step $stepId is executing.".some)

      private def checkNoOngoingStep(
        observationId: Observation.Id,
        sequenceType:  SequenceType
      )(using Transaction[F]): ResultT[F, Unit] =
        ResultT(requireNoOngoingStep(observationId, sequenceType).map(_.fold(_.asFailure, Result.success)))

      /**
       * Marks the sequence as materialized, or updates the timestamp of the
       * last materialization.  Either way, records whether the sequence is now
       * customized (i.e., explicitly replaced rather than generated).
       *
       * @return `true` if a new row was inserted, `false` if an existing row
       *         was updated
       */
      private def markMaterializedOrUpdate(
        observationId: Observation.Id,
        sequenceType:  SequenceType,
        customized:    Boolean
      ): F[Boolean] =
        session.unique(Statements.MarkMaterializedOrUpdate)(observationId, sequenceType, customized)

      /**
       * Deletes the row in the t_squence_materialized table if it exists.
       *
       * @return `true` if a row was deleted, `false` otherwise.
       */
      private def deleteMaterialized(
        observationId: Observation.Id,
        sequenceType:  SequenceType
      ): F[Boolean] =
        session.unique(Statements.DeleteMaterialized)(observationId, sequenceType)

      private def atomBuilder[S, D](
        sequenceType: SequenceType,
        static:       S,
        namespace:    Option[UUID],
        estimator:    StepTimeEstimateCalculator[S, D]
      ): F[AtomBuilder[D]] =
        namespace
          .fold(UUIDGen[F].randomUUID)(_.pure[F])
          .map: uuid =>
            AtomBuilder.instantiate(estimator, static, uuid, sequenceType)

      private def replaceSequence[D](
        instrument:         Instrument,
        observationId:      Observation.Id,
        sequenceType:       SequenceType,
        sequence:           List[ProtoAtom[ProtoStep[D]]],
        batch:              AtomBatch,
        abandonOngoingStep: Boolean,
        customized:         Boolean,
        insertInstConfig:   (rows: List[(Step.Id, D)]) => Command[rows.type],
        atomBuilder:        AtomBuilder[D],
        customMask:         D => Option[MaskDefinition]
      )(using Transaction[F]): ResultT[F, Stream[Pure, Atom[D]]] =

        val checkAtomLength: ResultT[F, Unit] =
          if sequence.lengthIs <= SequenceAtomLimit then ResultT.unit
          else ResultT:
            OdbError
              .InvalidArgument(s"Execution sequences containing over $SequenceAtomLimit atoms are not supported.".some)
              .asFailureF

        // Only the science sequence is collapsed into a single atom for
        // unsplittable observations (see StreamingExecutionConfig.unsplit);
        // acquisition sequences are multi-atom by design.
        val checkUnsplittable: ResultT[F, Unit] =
          if sequenceType =!= SequenceType.Science then ResultT.unit
          else ResultT.liftF(observationService.selectIsSplittable(observationId)).flatMap:
            case Some(false) => // means that the observation is not dividable into multiple atoms
              val stepLimit = UnsplittableAtom.StepLimit.value
              val message   = sequence match
                case a :: Nil => Option.when(a.steps.size > stepLimit)(s"An unsplittable observation's atom may not contain more than $stepLimit steps.")
                case Nil      => none
                case _        => s"Unsplittable observations may only contain a single atom.".some
              message.fold(ResultT.unit)(m => ResultT(OdbError.InvalidArgument(m.some).asFailureF))
            case _           =>
              ResultT.unit

        // Daytime calibrations: science only, every step a day calibration, and never guided.
        val checkDaytime: ResultT[F, List[ProtoAtom[ProtoStep[D]]]] =
          ResultT.liftF(selectDaytimeCalibration(observationId)).flatMap:
            case None    => ResultT.pure(sequence)
            case Some(i) =>
              val masks    = sequence.flatMap(_.steps.toList).flatMap(s => customMask(s.value)).distinct
              val badClass = sequence.flatMap(_.steps.toList).exists(_.observeClass =!= ObserveClass.DayCal)
              if sequenceType =!= SequenceType.Science then
                ResultT(OdbError.InvalidArgument("Daytime calibrations have no acquisition sequence.".some).asFailureF)
              else if badClass then
                ResultT(OdbError.InvalidArgument("Every step of a daytime calibration must have observe class DAY_CAL.".some).asFailureF)
              else
                ResultT(attachmentMetadataService.validateDaytimeMasks(i, masks, List(observationId))).as:
                  sequence.map: atom =>
                    atom.copy(steps = atom.steps.map(step => step.copy(telescopeConfig = step.telescopeConfig.copy(guiding = StepGuideState.Disabled))))

        def doReplace(sequence: List[ProtoAtom[ProtoStep[D]]]): ResultT[F, Stream[Pure, Atom[D]]] =
          val atoms = atomBuilder.buildStream(Stream.emits(sequence))

          // Why take the execution lock only if the sequence is materialized?
          //
          // Materialized: steps may be executing, so we must take the
          // execution lock now, before markMaterializedOrUpdate fires the
          // triggers that lock t_obscalc.  Step events lock in that order too.
          //
          // Not materialized: there are no steps, so no step events to worry
          // about.  (Observe's first visit materializes both sequences before
          // any step runs.)  And we must not take the execution lock first:
          // that first visit inserts the materialization row and then takes
          // the execution lock.  If we held the execution lock while waiting
          // to insert the same row, each would wait on the other.
          //
          // The execution lock also keeps a step from starting between the
          // ongoing step check and the write.
          //
          // The batch is resolved before the unexecuted steps are deleted.
          // Right after an acquisition reset nothing of the new batch has
          // executed, so the delete removes the whole batch.  Resolving the
          // current batch afterwards would then fall back to the previous run,
          // and a later customized reset would copy that run's executed steps.
          for
            m <- ResultT.liftF(lockMaterialization(observationId, sequenceType))
            _ <- ResultT.liftF(lockObservationExecution(observationId).whenA(m))
            _ <- checkNoOngoingStep(observationId, sequenceType).unlessA(abandonOngoingStep)
            _ <- ResultT.liftF(markMaterializedOrUpdate(observationId, sequenceType, customized))
            b <- ResultT.liftF(selectAtomBatch(observationId, sequenceType, batch))
            _ <- ResultT.liftF(abandonAndDeleteUnexecuted(observationId, sequenceType))
            _ <- ResultT.liftF(insertSequenceInBatch(instrument, observationId, sequenceType, atoms.covary[F], b, insertInstConfig))
          yield atoms

        checkAtomLength *> checkUnsplittable *> checkDaytime.flatMap(doReplace)

      // A daytime calibration's instrument, when the observation is one.
      private def selectDaytimeCalibration(
        observationId: Observation.Id
      ): F[Option[Instrument]] =
        session.option(Statements.SelectDaytimeCalibration)(observationId).map(_.flatten)

      // A daytime calibration's static config comes from its mode, never from the stored one.
      private def staticFor[S](
        observationId: Observation.Id,
        instrument:    Instrument,
        daytime:       S
      )(select: => ResultT[F, S]): ResultT[F, S] =
        staticForF(observationId, instrument, daytime.pure[F])(select)

      private def staticForF[S](
        observationId: Observation.Id,
        instrument:    Instrument,
        daytime:       F[S]
      )(select: => ResultT[F, S]): ResultT[F, S] =
        ResultT.liftF(selectDaytimeCalibration(observationId)).flatMap:
          case Some(i) if i === instrument => ResultT.liftF(daytime)
          case Some(i)                     => ResultT(OdbError.InvalidArgument(s"Observation $observationId is a ${i.longName} daytime calibration.".some).asFailureF)
          case None                        => select

      private def gnirsStaticFor(
        observationId: Observation.Id
      )(using Transaction[F]): ResultT[F, GnirsStaticConfig] =
        val daytime: F[GnirsStaticConfig] =
          session.option(Statements.SelectDaytimeGnirsWellDepth)(observationId).map: w =>
            DaytimeConfig(Instrument.Gnirs, Nil, gnirsWellDepth = w.flatten).gnirsStatic
        staticForF(observationId, Instrument.Gnirs, daytime):
          selectStatic(observationId, "GNIRS", gnirsSequenceService.selectStaticOrDefault)

      private def ghostStaticFor(
        observationId: Observation.Id
      )(using Transaction[F]): ResultT[F, GhostStaticConfig] =
        val daytime: F[GhostStaticConfig] =
          session.option(Statements.SelectDaytimeGhostResolutionMode)(observationId).map: res =>
            DaytimeConfig(Instrument.Ghost, Nil, res.flatten).ghostStatic
        staticForF(observationId, Instrument.Ghost, daytime):
          ResultT(selectOrComputeGhostStatic(observationId).map(e => Result.fromEither(e.leftMap(_.asProblem))))

      private def selectStatic[S](
        observationId: Observation.Id,
        expected:      String,
        select:        (Observation.Id) => Transaction[F] ?=> F[Option[S]]
      )(using Transaction[F]): ResultT[F, S] =
        ResultT:
          select(observationId)
            .map: static =>
              Result.fromOption(
                static,
                OdbError
                  .InvalidArgument(s"Observation $observationId not found or is not a $expected observation.".some)
                  .asProblem
              )

      override def replaceFlamingos2Sequence(
        observationId:      Observation.Id,
        sequenceType:       SequenceType,
        sequence:           List[ProtoAtom[ProtoStep[Flamingos2DynamicConfig]]],
        batch:              AtomBatch,
        abandonOngoingStep: Boolean,
        customized:         Boolean      = true,
        namespace:          Option[UUID] = None
      )(using Transaction[F]): F[Result[Stream[Pure, Atom[Flamingos2DynamicConfig]]]] =

        (for
          s <- staticFor(observationId, Instrument.Flamingos2, DaytimeStatics.Flamingos2)(selectStatic(observationId, "Flamingos 2", flamingos2SequenceService.selectStaticOrDefault))
          b <- ResultT.liftF(atomBuilder(sequenceType, s, namespace, estimator.flamingos2Step))
          r <- replaceSequence(
                 Instrument.Flamingos2,
                 observationId,
                 sequenceType,
                 sequence,
                 batch,
                 abandonOngoingStep,
                 customized,
                 Flamingos2SequenceService.Statements.insertDynamics,
                 b,
                 InstrumentSetup.Flamingos2(_).customMask
               )
        yield r).value

      override def replaceFlamingos2Sequence(
        checked: CheckedWithId[(SequenceType, List[ProtoAtom[StepInput.Spec[Flamingos2DynamicConfig]]]), Observation.Id],
        abandonOngoingStep: Boolean
      )(using Transaction[F]): F[Result[Stream[Pure, Atom[Flamingos2DynamicConfig]]]] =
        checked.foldWithId(OdbError.InvalidArgument().asFailureF[F, Stream[Pure, Atom[Flamingos2DynamicConfig]]]) { case ((sequenceType, specs), oid) =>
          resolveStepPurposes(oid, specs).flatMap: sequence =>
            replaceFlamingos2Sequence(
              oid,
              sequenceType,
              sequence,
              AtomBatch.Current,
              abandonOngoingStep
            )
        }

      override def selectOrComputeGhostStatic(
        observationId: Observation.Id
      )(using Transaction[F]): F[Either[OdbError, GhostStaticConfig]] =
        for
          s0 <- ghostSequenceService.selectStatic(observationId)
          s  <- s0.fold(ghostIfuService.computeStatic(observationId))(_.asRight[OdbError].pure[F])
        yield s

      override def replaceGhostSequence(
        observationId:      Observation.Id,
        sequenceType:       SequenceType,
        sequence:           List[ProtoAtom[ProtoStep[GhostDynamicConfig]]],
        batch:              AtomBatch,
        abandonOngoingStep: Boolean,
        customized:         Boolean      = true,
        namespace:          Option[UUID] = None
      )(using Transaction[F]): F[Result[Stream[Pure, Atom[GhostDynamicConfig]]]] =
        (for
          s <- ghostStaticFor(observationId)
          b <- ResultT.liftF(atomBuilder(sequenceType, s, namespace, estimator.ghostStep))
          r <- replaceSequence(
                 Instrument.Ghost,
                 observationId,
                 sequenceType,
                 sequence,
                 batch,
                 abandonOngoingStep,
                 customized,
                 GhostSequenceService.Statements.insertDynamics,
                 b,
                 InstrumentSetup.Ghost(_).customMask
               )
        yield r).value

      override def replaceGhostSequence(
        checked: CheckedWithId[(SequenceType, List[ProtoAtom[StepInput.Spec[GhostDynamicConfig]]]), Observation.Id],
        abandonOngoingStep: Boolean
      )(using Transaction[F]): F[Result[Stream[Pure, Atom[GhostDynamicConfig]]]] =
        checked.foldWithId(OdbError.InvalidArgument().asFailureF[F, Stream[Pure, Atom[GhostDynamicConfig]]]) { case ((sequenceType, specs), oid) =>
          resolveStepPurposes(oid, specs).flatMap: sequence =>
            replaceGhostSequence(
              oid,
              sequenceType,
              sequence,
              AtomBatch.Current,
              abandonOngoingStep
            )
        }

      override def replaceGmosNorthSequence(
        observationId:      Observation.Id,
        sequenceType:       SequenceType,
        sequence:           List[ProtoAtom[ProtoStep[GmosNorth]]],
        batch:              AtomBatch,
        abandonOngoingStep: Boolean,
        customized:         Boolean      = true,
        namespace:          Option[UUID] = None
      )(using Transaction[F]): F[Result[Stream[Pure, Atom[GmosNorth]]]] =
        (for
          s <- staticFor(observationId, Instrument.GmosNorth, DaytimeStatics.GmosNorth)(selectStatic(observationId, "GMOS North", gmosSequenceService.selectGmosNorthStaticOrDefault))
          b <- ResultT.liftF(atomBuilder(sequenceType, s, namespace, estimator.gmosNorthStep))
          r <- replaceSequence(
                 Instrument.GmosNorth,
                 observationId,
                 sequenceType,
                 sequence,
                 batch,
                 abandonOngoingStep,
                 customized,
                 GmosSequenceService.Statements.insertNorthDynamics,
                 b,
                 InstrumentSetup.GmosNorth(_).customMask
               )
        yield r).value

      override def replaceGmosNorthSequence(
        checked: CheckedWithId[(SequenceType, List[ProtoAtom[StepInput.Spec[GmosNorth]]]), Observation.Id],
        abandonOngoingStep: Boolean
      )(using Transaction[F]): F[Result[Stream[Pure, Atom[GmosNorth]]]] =
        checked.foldWithId(OdbError.InvalidArgument().asFailureF[F, Stream[Pure, Atom[GmosNorth]]]) { case ((sequenceType, specs), oid) =>
          resolveStepPurposes(oid, specs).flatMap: sequence =>
            replaceGmosNorthSequence(
              oid,
              sequenceType,
              sequence,
              AtomBatch.Current,
              abandonOngoingStep
            )
        }

      override def replaceGmosSouthSequence(
        observationId:      Observation.Id,
        sequenceType:       SequenceType,
        sequence:           List[ProtoAtom[ProtoStep[GmosSouth]]],
        batch:              AtomBatch,
        abandonOngoingStep: Boolean,
        customized:         Boolean      = true,
        namespace:          Option[UUID] = None
      )(using Transaction[F]): F[Result[Stream[Pure, Atom[GmosSouth]]]] =
        (for
          s <- staticFor(observationId, Instrument.GmosSouth, DaytimeStatics.GmosSouth)(selectStatic(observationId, "GMOS South", gmosSequenceService.selectGmosSouthStaticOrDefault))
          b <- ResultT.liftF(atomBuilder(sequenceType, s, namespace, estimator.gmosSouthStep))
          r <- replaceSequence(
                 Instrument.GmosSouth,
                 observationId,
                 sequenceType,
                 sequence,
                 batch,
                 abandonOngoingStep,
                 customized,
                 GmosSequenceService.Statements.insertSouthDynamics,
                 b,
                 InstrumentSetup.GmosSouth(_).customMask
               )
        yield r).value


      override def replaceGmosSouthSequence(
        checked: CheckedWithId[(SequenceType, List[ProtoAtom[StepInput.Spec[GmosSouth]]]), Observation.Id],
        abandonOngoingStep: Boolean
      )(using Transaction[F]): F[Result[Stream[Pure, Atom[GmosSouth]]]] =
        checked.foldWithId(OdbError.InvalidArgument().asFailureF[F, Stream[Pure, Atom[GmosSouth]]]) { case ((sequenceType, specs), oid) =>
          resolveStepPurposes(oid, specs).flatMap: sequence =>
            replaceGmosSouthSequence(
              oid,
              sequenceType,
              sequence,
              AtomBatch.Current,
              abandonOngoingStep
            )
        }

      override def replaceIgrins2Sequence(
        observationId:      Observation.Id,
        sequenceType:       SequenceType,
        sequence:           List[ProtoAtom[ProtoStep[Igrins2DynamicConfig]]],
        batch:              AtomBatch,
        abandonOngoingStep: Boolean,
        customized:         Boolean      = true,
        namespace:          Option[UUID] = None
      )(using Transaction[F]): F[Result[Stream[Pure, Atom[Igrins2DynamicConfig]]]] =
        (for
          s <- staticFor(observationId, Instrument.Igrins2, DaytimeStatics.Igrins2)(selectStatic(observationId, "IGRINS-2", igrins2SequenceService.selectStaticOrDefault))
          b <- ResultT.liftF(atomBuilder(sequenceType, s, namespace, estimator.igrins2Step))
          r <- replaceSequence(
                 Instrument.Igrins2,
                 observationId,
                 sequenceType,
                 sequence,
                 batch,
                 abandonOngoingStep,
                 customized,
                 Igrins2SequenceService.Statements.insertDynamics,
                 b,
                 InstrumentSetup.Igrins2(_).customMask
               )
        yield r).value

      override def replaceIgrins2Sequence(
        checked: CheckedWithId[(SequenceType, List[ProtoAtom[StepInput.Spec[Igrins2DynamicConfig]]]), Observation.Id],
        abandonOngoingStep: Boolean
      )(using Transaction[F]): F[Result[Stream[Pure, Atom[Igrins2DynamicConfig]]]] =
        checked.foldWithId(OdbError.InvalidArgument().asFailureF[F, Stream[Pure, Atom[Igrins2DynamicConfig]]]) { case ((sequenceType, specs), oid) =>
          resolveStepPurposes(oid, specs).flatMap: sequence =>
            replaceIgrins2Sequence(
              oid,
              sequenceType,
              sequence,
              AtomBatch.Current,
              abandonOngoingStep
            )
        }

      override def replaceGnirsSequence(
        observationId:      Observation.Id,
        sequenceType:       SequenceType,
        sequence:           List[ProtoAtom[ProtoStep[GnirsDynamicConfig]]],
        batch:              AtomBatch,
        abandonOngoingStep: Boolean,
        customized:         Boolean      = true,
        namespace:          Option[UUID] = None
      )(using Transaction[F]): F[Result[Stream[Pure, Atom[GnirsDynamicConfig]]]] =
        (for
          s <- gnirsStaticFor(observationId)
          b <- ResultT.liftF(atomBuilder(sequenceType, s, namespace, estimator.gnirsStep))
          r <- replaceSequence(
                 Instrument.Gnirs,
                 observationId,
                 sequenceType,
                 sequence,
                 batch,
                 abandonOngoingStep,
                 customized,
                 GnirsSequenceService.Statements.insertDynamics,
                 b,
                 InstrumentSetup.Gnirs(_).customMask
               )
        yield r).value

      override def replaceGnirsSequence(
        checked: CheckedWithId[(SequenceType, List[ProtoAtom[StepInput.Spec[GnirsDynamicConfig]]]), Observation.Id],
        abandonOngoingStep: Boolean
      )(using Transaction[F]): F[Result[Stream[Pure, Atom[GnirsDynamicConfig]]]] =
        checked.foldWithId(OdbError.InvalidArgument().asFailureF[F, Stream[Pure, Atom[GnirsDynamicConfig]]]) { case ((sequenceType, specs), oid) =>
          resolveStepPurposes(oid, specs).flatMap: sequence =>
            replaceGnirsSequence(
              oid,
              sequenceType,
              sequence,
              AtomBatch.Current,
              abandonOngoingStep
            )
        }

      // A sequence edit may leave a step's purpose unspecified.  It is derived
      // from the observation's observing mode, as for a generated sequence.
      private def resolveStepPurposes[D](
        observationId: Observation.Id,
        sequence:      List[ProtoAtom[StepInput.Spec[D]]]
      )(using Transaction[F]): F[List[ProtoAtom[ProtoStep[D]]]] =
        session
          .option(Statements.SelectObservingModeType)(observationId)
          .flatMap: omt =>
            Services.asSuperUser:
              omt.flatten.traverse: t =>
                observingModeServices.selectObservingMode(List((observationId, t)))
          .map: modes =>
            val defaultPurpose =
              modes
                .flatMap(_.get(observationId))
                .fold(OffsetPurposeDefaults.AlwaysObject)(ObservingMode.Syntax.defaultOffsetPurpose)
            sequence.map(_.map(_.resolve(defaultPurpose)))

      private def resetAcquisition[D](
        observationId:      Observation.Id,
        stream:             Stream[F, Atom[D]],
        abandonOngoingStep: Boolean
      )(
        insert: (Observation.Id, SequenceType, Stream[F, Atom[D]]) => F[Unit]
      )(using Transaction[F], Services.ServiceAccess): F[Either[OdbError, Unit]] =
        val reset: F[Unit] = for
          _ <- markMaterializedOrUpdate(observationId, SequenceType.Acquisition, customized = false)
          _ <- abandonAndDeleteUnexecuted(observationId, SequenceType.Acquisition)
          _ <- insert(observationId, SequenceType.Acquisition, stream)
        yield ()

        lockMaterialization(observationId, SequenceType.Acquisition).ifM(
          lockObservationExecution(observationId) *>
            (if abandonOngoingStep then ().asRight[OdbError].pure[F] else requireNoOngoingStep(observationId, SequenceType.Acquisition))
              .flatMap(_.traverse(_ => reset)),
          ().asRight[OdbError].pure[F]
        )

      override def resetFlamingos2Acquisition(
        observationId:      Observation.Id,
        stream:             Stream[F, Atom[Flamingos2DynamicConfig]],
        abandonOngoingStep: Boolean
      )(using Transaction[F], Services.ServiceAccess): F[Either[OdbError, Unit]] =
        resetAcquisition(observationId, stream, abandonOngoingStep)(insertFlamingos2Sequence)

      override def resetGmosNorthAcquisition(
        observationId:      Observation.Id,
        stream:             Stream[F, Atom[GmosNorth]],
        abandonOngoingStep: Boolean
      )(using Transaction[F], Services.ServiceAccess): F[Either[OdbError, Unit]] =
        resetAcquisition(observationId, stream, abandonOngoingStep)(insertGmosNorthSequence)

      override def resetGmosSouthAcquisition(
        observationId:      Observation.Id,
        stream:             Stream[F, Atom[GmosSouth]],
        abandonOngoingStep: Boolean
      )(using Transaction[F], Services.ServiceAccess): F[Either[OdbError, Unit]] =
        resetAcquisition(observationId, stream, abandonOngoingStep)(insertGmosSouthSequence)

      override def resetGnirsAcquisition(
        observationId:      Observation.Id,
        stream:             Stream[F, Atom[GnirsDynamicConfig]],
        abandonOngoingStep: Boolean
      )(using Transaction[F], Services.ServiceAccess): F[Either[OdbError, Unit]] =
        resetAcquisition(observationId, stream, abandonOngoingStep)(insertGnirsSequence)

      private def materializeExecutionConfig[S, D](
        observationId: Observation.Id,
        stream:        StreamingExecutionConfig[F, S, D],
        sequenceTypes: Set[SequenceType],
        insertStatic:  (Observation.Id, S) => F[Option[Long]]
      )(
        insertSequence: (Observation.Id, SequenceType, Stream[F, Atom[D]]) => F[Unit]
      )(using Services.ServiceAccess): F[Unit] =

        def materializeSequence(sequenceType: SequenceType, s: Stream[F, Atom[D]]): F[Unit] =
          markMaterializedOrDoNothing(observationId, sequenceType).ifM(
            insertSequence(observationId, sequenceType, s),
            Applicative[F].unit
          ).whenA(sequenceTypes.contains(sequenceType))

        insertStatic(observationId, stream.static)                  *>
        materializeSequence(SequenceType.Acquisition, stream.acquisition) *>
        materializeSequence(SequenceType.Science,     stream.science)

      override def materializeFlamingos2ExecutionConfig(
        observationId: Observation.Id,
        stream:        StreamingExecutionConfig[F, Flamingos2StaticConfig, Flamingos2DynamicConfig],
        sequenceTypes: Set[SequenceType]
      )(using Transaction[F], Services.ServiceAccess): F[Unit] =
        materializeExecutionConfig(observationId, stream, sequenceTypes, flamingos2SequenceService.insertStatic)(insertFlamingos2Sequence)

      override def materializeGhostExecutionConfig(
        observationId: Observation.Id,
        stream:        StreamingExecutionConfig[F, GhostStaticConfig, GhostDynamicConfig],
        sequenceTypes: Set[SequenceType]
      )(using Transaction[F], Services.ServiceAccess): F[Unit] =
        materializeExecutionConfig(observationId, stream, sequenceTypes, ghostSequenceService.insertStatic)(insertGhostSequence)

      override def materializeGmosNorthExecutionConfig(
        observationId: Observation.Id,
        stream:        StreamingExecutionConfig[F, GmosNorthStatic, GmosNorth],
        sequenceTypes: Set[SequenceType]
      )(using Transaction[F], Services.ServiceAccess): F[Unit] =
        materializeExecutionConfig(observationId, stream, sequenceTypes, gmosSequenceService.insertGmosNorthStatic)(insertGmosNorthSequence)

      override def materializeGmosSouthExecutionConfig(
        observationId: Observation.Id,
        stream:        StreamingExecutionConfig[F, GmosSouthStatic, GmosSouth],
        sequenceTypes: Set[SequenceType]
      )(using Transaction[F], Services.ServiceAccess): F[Unit] =
        materializeExecutionConfig(observationId, stream, sequenceTypes, gmosSequenceService.insertGmosSouthStatic)(insertGmosSouthSequence)

      override def materializeIgrins2ExecutionConfig(
        observationId: Observation.Id,
        stream:        StreamingExecutionConfig[F, Igrins2StaticConfig, Igrins2DynamicConfig],
        sequenceTypes: Set[SequenceType]
      )(using Transaction[F], Services.ServiceAccess): F[Unit] =
        materializeExecutionConfig(observationId, stream, sequenceTypes, igrins2SequenceService.insertStatic)(insertIgrins2Sequence)

      override def materializeGnirsExecutionConfig(
        observationId: Observation.Id,
        stream:        StreamingExecutionConfig[F, GnirsStaticConfig, GnirsDynamicConfig],
        sequenceTypes: Set[SequenceType]
      )(using Transaction[F], Services.ServiceAccess): F[Unit] =
        materializeExecutionConfig(observationId, stream, sequenceTypes, gnirsSequenceService.insertStatic)(insertGnirsSequence)

      private def selectSequence[S, D](
        instrument:    Instrument,
        observationId: Observation.Id,
        sequenceType:  SequenceType,
        query:         Query[(Instrument, Observation.Id, SequenceType), (Atom.Id, Option[String], Step.Id, ProtoStep[D])],
        staticConfig:  S,
        estimator:     StepTimeEstimateCalculator[S, D]
      )(using Transaction[F]): F[Option[Stream[F, Atom[D]]]] =
        isMaterialized(observationId, sequenceType).ifF(
          session
            .stream(query)((instrument, observationId, sequenceType), 256)
            .through(atomPipe(staticConfig, estimator))
            .some,
          none
        )

      override def selectFlamingos2Sequence(
        observationId: Observation.Id,
        sequenceType:  SequenceType,
        staticConfig:  Flamingos2StaticConfig
      )(using Transaction[F]): F[Option[Stream[F, Atom[Flamingos2DynamicConfig]]]] =
        selectSequence(
          Instrument.Flamingos2,
          observationId,
          sequenceType,
          Statements.SelectFlamingos2Sequence,
          staticConfig,
          estimator.flamingos2Step
        )

      override def selectGhostSequence(
        observationId: Observation.Id,
        sequenceType:  SequenceType,
        staticConfig:  GhostStaticConfig
      )(using Transaction[F]): F[Option[Stream[F, Atom[GhostDynamicConfig]]]] =
        selectSequence(
          Instrument.Ghost,
          observationId,
          sequenceType,
          Statements.SelectGhostSequence,
          staticConfig,
          estimator.ghostStep
        )

      override def selectGmosNorthSequence(
        observationId: Observation.Id,
        sequenceType:  SequenceType,
        staticConfig:  GmosNorthStatic
      )(using Transaction[F]): F[Option[Stream[F, Atom[GmosNorth]]]] =
        selectSequence(
          Instrument.GmosNorth,
          observationId,
          sequenceType,
          Statements.SelectGmosNorthSequence,
          staticConfig,
          estimator.gmosNorthStep
        )

      override def selectGmosSouthSequence(
        observationId: Observation.Id,
        sequenceType:  SequenceType,
        staticConfig:  GmosSouthStatic
      )(using Transaction[F]): F[Option[Stream[F, Atom[GmosSouth]]]] =
        selectSequence(
          Instrument.GmosSouth,
          observationId,
          sequenceType,
          Statements.SelectGmosSouthSequence,
          staticConfig,
          estimator.gmosSouthStep
        )

      override def selectOrComputeScorpioStatic(
        observationId: Observation.Id
      )(using Transaction[F]): F[ScorpioStaticConfig] =
        scorpioSequenceService.selectStatic(observationId).map(_.getOrElse(ScorpioLongSlit.Static))

      override def replaceScorpioSequence(
        observationId:      Observation.Id,
        sequenceType:       SequenceType,
        sequence:           List[ProtoAtom[ProtoStep[ScorpioDynamicConfig]]],
        batch:              AtomBatch,
        abandonOngoingStep: Boolean,
        customized:         Boolean      = true,
        namespace:          Option[UUID] = None
      )(using Transaction[F]): F[Result[Stream[Pure, Atom[ScorpioDynamicConfig]]]] =
        (for
          _ <- ResultT.fromResult(sequence.flatMap(_.steps.toList).traverse_(step => ScorpioSequenceService.checkDynamic(step.value)))
          s <- staticFor(observationId, Instrument.Scorpio, ScorpioLongSlit.Static):
                 ResultT.liftF(selectOrComputeScorpioStatic(observationId))
          b <- ResultT.liftF(atomBuilder(sequenceType, s, namespace, estimator.scorpioStep))
          r <- replaceSequence(
                 Instrument.Scorpio,
                 observationId,
                 sequenceType,
                 sequence,
                 batch,
                 abandonOngoingStep,
                 customized,
                 ScorpioSequenceService.Statements.insertDynamics,
                 b,
                 _ => none
               )
        yield r).value

      override def insertScorpioSequence(
        observationId:  Observation.Id,
        sequenceType:   SequenceType,
        sequence:       Stream[F, Atom[ScorpioDynamicConfig]]
      )(using Transaction[F], Services.ServiceAccess): F[Unit] =
        insertSequence(
          Instrument.Scorpio,
          observationId,
          sequenceType,
          sequence,
          AtomBatch.Next,
          ScorpioSequenceService.Statements.insertDynamics
        )

      override def materializeScorpioExecutionConfig(
        observationId: Observation.Id,
        stream:        StreamingExecutionConfig[F, ScorpioStaticConfig, ScorpioDynamicConfig],
        sequenceTypes: Set[SequenceType]
      )(using Transaction[F], Services.ServiceAccess): F[Unit] =
        def insertStatic(oid: Observation.Id, static: ScorpioStaticConfig): F[Option[Long]] =
          scorpioSequenceService.insertStatic(oid, static).flatMap: r =>
            r.toOption.liftTo[F](new RuntimeException(s"Could not store the SCORPIO static config of $oid: ${r.toProblems.toList.map(_.message).mkString("; ")}"))

        materializeExecutionConfig(observationId, stream, sequenceTypes, insertStatic)(insertScorpioSequence)

      override def selectScorpioSequence(
        observationId: Observation.Id,
        sequenceType:  SequenceType,
        staticConfig:  ScorpioStaticConfig
      )(using Transaction[F]): F[Option[Stream[F, Atom[ScorpioDynamicConfig]]]] =
        selectSequence(
          Instrument.Scorpio,
          observationId,
          sequenceType,
          Statements.SelectScorpioSequence,
          staticConfig,
          estimator.scorpioStep
        )

      override def selectIgrins2Sequence(
        observationId: Observation.Id,
        sequenceType:  SequenceType,
        staticConfig:  Igrins2StaticConfig
      )(using Transaction[F]): F[Option[Stream[F, Atom[Igrins2DynamicConfig]]]] =
        selectSequence(
          Instrument.Igrins2,
          observationId,
          sequenceType,
          Statements.SelectIgrins2Sequence,
          staticConfig,
          estimator.igrins2Step
        )

      override def selectGnirsSequence(
        observationId: Observation.Id,
        sequenceType:  SequenceType,
        staticConfig:  GnirsStaticConfig
      )(using Transaction[F]): F[Option[Stream[F, Atom[GnirsDynamicConfig]]]] =
        selectSequence(
          Instrument.Gnirs,
          observationId,
          sequenceType,
          Statements.SelectGnirsSequence,
          staticConfig,
          estimator.gnirsStep
        )

      private def deleteMaterializedSequence(observationId: Observation.Id, sequenceType: SequenceType): F[Unit] =
        deleteMaterialized(observationId, sequenceType).ifM(
          abandonAndDeleteUnexecuted(observationId, sequenceType),
          Applicative[F].unit
        )

      override def deleteSequence(
        observationId: Observation.Id
      )(using Transaction[F]): F[Result[Unit]] =
        // Both materialization rows are locked before the execution lock so that
        // the execution lock is never held while waiting on one of them.
        def doDelete: F[Unit] = for {
          a <- lockMaterialization(observationId, SequenceType.Acquisition)
          s <- lockMaterialization(observationId, SequenceType.Science)
          _ <- lockObservationExecution(observationId).whenA(a || s)
          _ <- deleteMaterializedSequence(observationId, SequenceType.Acquisition)
          _ <- deleteMaterializedSequence(observationId, SequenceType.Science)
        } yield ()
        // AccessControl limits this to pre-execution, but we could still have visits. If there
        // are visits, it brings up questions about the static configs and whether we should delete those too.
        // For now, we'll just disallow deleting sequences with visits.
        visitService.hasVisits(observationId).ifM(
          OdbError.InvalidArgument(s"Cannot delete sequence for observation $observationId because it has visits.".some).asFailureF,
          doDelete.map(Result.success)
        )

      /**
       * Reads the atoms that `query` selects for `source` fully into memory
       * and, if there are any, hands them to `replace`. Reading completes
       * before `replace` writes, so `source` may be the observation being
       * replaced.
       */
      private def copySequence[D](
        instrument:   Instrument,
        source:       Observation.Id,
        sequenceType: SequenceType,
        query:        Query[(Instrument, Observation.Id, SequenceType), (Atom.Id, Option[String], Step.Id, ProtoStep[D])],
        replace:      List[ProtoAtom[ProtoStep[D]]] => F[Result[Stream[Pure, Atom[D]]]]
      ): F[Result[Unit]] =
        session
          .stream(query)((instrument, source, sequenceType), BatchSize)
          .map((aid, desc, _, step) => (aid, desc, step))
          .through(groupByAtom((_, desc, steps) => ProtoAtom(desc, steps)))
          .compile
          .toList
          .flatMap:
            case Nil   => Result.unit.pure[F]
            case atoms => replace(atoms).map(_.void)

      override def resetCustomizedAcquisition(
        observationId:      Observation.Id,
        abandonOngoingStep: Boolean
      )(using Transaction[F], Services.ServiceAccess): F[Result[Boolean]] =

        val acquisition: SequenceType = SequenceType.Acquisition

        def reset[D](
          instrument: Instrument,
          table:      Statements.DynamicTable[D],
          replace:    List[ProtoAtom[ProtoStep[D]]] => F[Result[Stream[Pure, Atom[D]]]]
        ): F[Result[Boolean]] =
          copySequence(instrument, observationId, acquisition, Statements.selectLatestSequence(table), replace)
            .map(_.as(true))

        def resetInstrument(instrument: Instrument): F[Result[Boolean]] =
          instrument match
            case Instrument.Flamingos2 => reset(instrument, Statements.Flamingos2Table, replaceFlamingos2Sequence(observationId, acquisition, _, AtomBatch.Next, abandonOngoingStep, customized = true))
            case Instrument.Ghost      => reset(instrument, Statements.GhostTable,      replaceGhostSequence(observationId, acquisition, _, AtomBatch.Next, abandonOngoingStep, customized = true))
            case Instrument.GmosNorth  => reset(instrument, Statements.GmosNorthTable,  replaceGmosNorthSequence(observationId, acquisition, _, AtomBatch.Next, abandonOngoingStep, customized = true))
            case Instrument.GmosSouth  => reset(instrument, Statements.GmosSouthTable,  replaceGmosSouthSequence(observationId, acquisition, _, AtomBatch.Next, abandonOngoingStep, customized = true))
            case Instrument.Igrins2    => reset(instrument, Statements.Igrins2Table,    replaceIgrins2Sequence(observationId, acquisition, _, AtomBatch.Next, abandonOngoingStep, customized = true))
            case Instrument.Gnirs      => reset(instrument, Statements.GnirsTable,      replaceGnirsSequence(observationId, acquisition, _, AtomBatch.Next, abandonOngoingStep, customized = true))
            case _                     => Result.success(false).pure[F]

        // Locking the materialization row keeps a concurrent replace from
        // landing between reading the current batch and overwriting it.
        session.option(Statements.SelectIsCustomizedForUpdate)(observationId, acquisition).flatMap:
          case Some(true) => observationService.selectInstrument(observationId).flatMap(_.fold(Result.success(false).pure[F])(resetInstrument))
          case _          => Result.success(false).pure[F]

      override def cloneSequence(
        source:        Observation.Id,
        clone:         Observation.Id,
        mode:          CloneSequenceMode,
        sequenceTypes: List[SequenceType],
        mask:          Option[Attachment.Id => F[Result[Attachment.Id]]]
      )(using Transaction[F]): F[Result[Unit]] =

        def remapGmos[A](fpu: Option[GmosFpuMask[A]], to: Attachment.Id => Attachment.Id): Option[GmosFpuMask[A]] =
          fpu.map:
            case GmosFpuMask.Custom(Defined(aid), w) => GmosFpuMask.Custom(Defined(to(aid)), w)
            case other                               => other

        // Asks for a mask only for the steps that are copied.
        def remapSteps[D](
          get:     D => Option[MaskDefinition],
          set:     (D, Attachment.Id => Attachment.Id) => D,
          replace: List[ProtoAtom[ProtoStep[D]]] => F[Result[Stream[Pure, Atom[D]]]]
        )(atoms: List[ProtoAtom[ProtoStep[D]]]): F[Result[Stream[Pure, Atom[D]]]] =
          mask.fold(replace(atoms)): f =>
            (for
              to <- atoms.flatMap(_.steps.toList.flatMap(s => get(s.value))).collect { case Defined(aid) => aid }.distinct.traverse(aid => ResultT(f(aid)).tupleLeft(aid)).map(_.toMap)
              as <- ResultT(replace(atoms.map(a => a.copy(steps = a.steps.map(s => s.copy(value = set(s.value, to)))))))
            yield as).value

        def remapFlamingos2(c: Flamingos2DynamicConfig, to: Attachment.Id => Attachment.Id): Flamingos2DynamicConfig =
          c.fpu.custom.fold(c): m =>
            m.mask match
              case Defined(aid) => c.copy(fpu = m.copy(mask = Defined(to(aid))))
              case _            => c
        def copy[D](
          instrument:   Instrument,
          sequenceType: SequenceType,
          table:        Statements.DynamicTable[D],
          pendingOnly:  Boolean,
          replace:      List[ProtoAtom[ProtoStep[D]]] => F[Result[Stream[Pure, Atom[D]]]]
        ): F[Result[Unit]] =
          copySequence(instrument, source, sequenceType, Statements.selectSequenceForClone(table, pendingOnly), replace)

        // The clone inherits the source's customization: a copy of hand-edited
        // steps is customized, a copy of generated steps is not.
        def copySequenceType(instrument: Instrument, sequenceType: SequenceType, pendingOnly: Boolean, customized: Boolean): F[Result[Unit]] =
          instrument match
            case Instrument.Flamingos2 => copy(instrument, sequenceType, Statements.Flamingos2Table, pendingOnly, remapSteps(InstrumentSetup.Flamingos2(_).customMask, remapFlamingos2, replaceFlamingos2Sequence(clone, sequenceType, _, AtomBatch.Current, abandonOngoingStep = false, customized)))
            case Instrument.Ghost      => copy(instrument, sequenceType, Statements.GhostTable,      pendingOnly, replaceGhostSequence(clone, sequenceType, _, AtomBatch.Current, abandonOngoingStep = false, customized))
            case Instrument.Scorpio    => copy(instrument, sequenceType, Statements.ScorpioTable,    pendingOnly, replaceScorpioSequence(clone, sequenceType, _, AtomBatch.Current, abandonOngoingStep = false, customized))
            case Instrument.GmosNorth  => copy(instrument, sequenceType, Statements.GmosNorthTable,  pendingOnly, remapSteps[GmosNorth](InstrumentSetup.GmosNorth(_).customMask, (c, to) => c.copy(fpu = remapGmos(c.fpu, to)), replaceGmosNorthSequence(clone, sequenceType, _, AtomBatch.Current, abandonOngoingStep = false, customized)))
            case Instrument.GmosSouth  => copy(instrument, sequenceType, Statements.GmosSouthTable,  pendingOnly, remapSteps[GmosSouth](InstrumentSetup.GmosSouth(_).customMask, (c, to) => c.copy(fpu = remapGmos(c.fpu, to)), replaceGmosSouthSequence(clone, sequenceType, _, AtomBatch.Current, abandonOngoingStep = false, customized)))
            case Instrument.Igrins2    => copy(instrument, sequenceType, Statements.Igrins2Table,    pendingOnly, replaceIgrins2Sequence(clone, sequenceType, _, AtomBatch.Current, abandonOngoingStep = false, customized))
            case Instrument.Gnirs      => copy(instrument, sequenceType, Statements.GnirsTable,      pendingOnly, replaceGnirsSequence(clone, sequenceType, _, AtomBatch.Current, abandonOngoingStep = false, customized))
            case _                     => Result.unit.pure[F]

        def copyIfMaterialized(instrument: Instrument, sequenceType: SequenceType, pendingOnly: Boolean): ResultT[F, Unit] =
          ResultT:
            session.option(Statements.SelectIsCustomized)(source, sequenceType).flatMap:
              case None             => Result.unit.pure[F]  // not materialized
              case Some(customized) => copySequenceType(instrument, sequenceType, pendingOnly, customized)

        def copyAll(pendingOnly: Boolean): F[Result[Unit]] =
          observationService.selectInstrument(source).flatMap:
            case None             => Result.unit.pure[F]
            case Some(instrument) =>
              sequenceTypes.traverse_(copyIfMaterialized(instrument, _, pendingOnly)).value

        mode match
          case CloneSequenceMode.None         => Result.unit.pure[F]
          case CloneSequenceMode.AllSteps     => copyAll(pendingOnly = false)
          case CloneSequenceMode.PendingSteps => copyAll(pendingOnly = true)

      private def insertSmartGcalSteps[S, D](
        observation:      VisitService.ObsDescription,
        observationId:    Observation.Id,
        sequenceType:     SequenceType,
        smartGcalTypes:   NonEmptyList[SmartGcalType],
        referenceStepId:  Option[Step.Id],
        afterStepId:      Option[Step.Id],
        static:           S,
        table:            Statements.DynamicTable[D],
        estimator:        StepTimeEstimateCalculator[S, D],
        expander:         SmartGcalExpander[F, S, D],
        insertInstConfig: (rows: List[(Step.Id, D)]) => Command[rows.type]
      )(using Transaction[F]): ResultT[F, NonEmptyList[Step.Id]] =

        val instrument: Instrument = observation.instrument

        def invalid[A](msg: String): Result[A] =
          OdbError.InvalidArgument(msg.some).asFailure

        // GCAL steps are taken with guiding disabled, at the reference step's
        // offset.
        def expand(reference: ProtoStep[D], sgt: SmartGcalType): ResultT[F, NonEmptyList[ProtoStep[D]]] =
          val smart = ProtoStep(
            reference.value,
            StepConfig.SmartGcal(sgt),
            reference.telescopeConfig.copy(guiding = StepGuideState.Disabled),
            observation.calibrationRole.gcalClass
          )
          ResultT:
            expander
              .expandStep(static, smart)
              .map:
                _.leftMap(_.message)
                  .flatMap(NonEmptyList.fromList(_).toRight(SmartGcalExpander.NoSteps))
                  .fold(m => invalid(s"Cannot insert a smart GCAL ${sgt.tag} step: $m"), Result.success)

        // The unexecuted part of an unsplittable observation's science
        // sequence is a single atom, which may not grow beyond the step limit.
        def checkUnsplittable(target: StepInsertion.Target, count: Int): ResultT[F, Unit] =
          val targetAtom = target match
            case StepInsertion.Target.Existing(aid, _, _) => aid.some
            case StepInsertion.Target.NewAtom(_)          => none
          val limit      = UnsplittableAtom.StepLimit.value

          val check: F[Result[Unit]] =
            session.unique(Statements.CountUnstartedSteps)(observationId, sequenceType, targetAtom).map: (atoms, pending) =>
              // the target atom adds to the count unless it is already pending
              if atoms + (if pending === 0 then 1 else 0) > 1 then invalid("Unsplittable observations may only contain a single atom.")
              else if pending + count > limit then invalid(s"An unsplittable observation's atom may not contain more than $limit steps.")
              else Result.unit

          if sequenceType =!= SequenceType.Science then ResultT.unit
          else ResultT(observationService.selectIsSplittable(observationId).flatMap:
            case Some(false) => check
            case _           => Result.unit.pure[F]
          )

        // Makes room for the new steps, returning the atom and index of the
        // first new step.
        def writeAtom(target: StepInsertion.Target, count: Int, batch: Int): F[(Atom.Id, Int)] =
          def makeRoom(atomIndex: Int): F[Unit] =
            session.execute(Statements.ShiftUnstartedAtoms)(observationId, sequenceType, atomIndex).void

          target match
            case StepInsertion.Target.Existing(aid, idx, atomIndex) =>
              for
                _ <- atomIndex.traverse_(i => makeRoom(i) *> session.execute(Statements.SetAtomIndex)(i, aid))
                _ <- session.execute(Statements.ShiftUnstartedSteps)(count, aid, idx)
              yield (aid, idx)
            case StepInsertion.Target.NewAtom(atomIndex)            =>
              for
                _   <- makeRoom(atomIndex)
                aid <- UUIDGen[F].randomUUID.map(Uid[Atom.Id].isoUuid.reverseGet)
                rows = List((aid, observationId, sequenceType, instrument, atomIndex, none[String], batch))
                _   <- session.execute(Statements.insertAtoms(rows))(rows)
              yield (aid, 0)

        def writeSteps(aid: Atom.Id, firstIndex: Int, steps: NonEmptyList[(Step.Id, ProtoStep[D], StepEstimate)]): F[Unit] =
          val stepRows = steps.toList.zipWithIndex.map { case ((sid, step, est), i) =>
            (sid, aid, instrument, step.stepConfig.stepType, firstIndex + i, step.observeClass,
             est.total, step.telescopeConfig, step.breakpoint)
          }
          val gcalRows = steps.toList.flatMap((sid, step, _) => StepConfig.gcal.getOption(step.stepConfig).tupleLeft(sid))
          val instRows = steps.toList.map((sid, step, _) => (sid, step.value))
          for
            _ <- session.execute(Statements.insertSteps(stepRows))(stepRows)
            _ <- session.execute(Statements.insertGcalConfigs(gcalRows))(gcalRows).whenA(gcalRows.nonEmpty)
            _ <- session.execute(insertInstConfig(instRows))(instRows)
          yield ()

        val key = (instrument, observationId, sequenceType)

        for
          // An unmaterialized sequence has no steps, so the plan below fails
          // and there is nothing to lock (see `doReplace`).
          m      <- ResultT.liftF(lockMaterialization(observationId, sequenceType))
          _      <- ResultT.liftF(lockObservationExecution(observationId).whenA(m))
          ref    <- ResultT.liftF(referenceStepId.flatTraverse(sid => session.option(Statements.selectInsertionStep(table))(key, sid)))
          after  <- ResultT.liftF(afterStepId.flatTraverse(sid => session.option(Statements.selectInsertionStep(table))(key, sid)))
          latest <- ResultT.liftF(session.option(Statements.selectLatestStartedStep(table))(key))
          next   <- ResultT.liftF(session.option(Statements.selectFirstUnstartedStep(table))(key))
          visit  <- ResultT.liftF(visitService.selectCurrent(observationId, observation))
          // The new steps are an edit of the current run of the sequence, as a
          // replacement is, so a new atom joins the current batch.
          batch  <- ResultT.liftF(session.unique(Statements.SelectCurrentAtomBatch)(observationId, sequenceType))
          plan   <- ResultT.fromResult(Result.fromEither(StepInsertion.plan(referenceStepId, ref, afterStepId, after, latest, next, visit, batch).leftMap(m => OdbError.InvalidArgument(m.some).asProblem)))
          // each distinct type is looked up once
          exp    <- smartGcalTypes.distinct.traverse(t => expand(plan.reference, t).tupleLeft(t)).map(_.toList.toMap)
          steps   = smartGcalTypes.flatMap(exp)
          _      <- checkUnsplittable(plan.target, steps.length)
          last    = plan.previous.fold(StepTimeEstimateCalculator.Last.empty[D])(StepTimeEstimateCalculator.Last.empty[D].next)
          ests    = steps.traverse(estimator.estimateOne(static, _)).runA(last).value
          ids    <- ResultT.liftF(steps.traverse(_ => UUIDGen[F].randomUUID.map(Uid[Step.Id].isoUuid.reverseGet)))
          target <- ResultT.liftF(writeAtom(plan.target, steps.length, batch))
          _      <- ResultT.liftF(writeSteps(target._1, target._2, ids.zip(steps).zip(ests).map { case ((i, s), e) => (i, s, e) }))
          _      <- ResultT.liftF(markMaterializedOrUpdate(observationId, sequenceType, customized = true))
        yield ids

      override def insertSmartGcal(
        observationId:   Observation.Id,
        sequenceType:    SequenceType,
        smartGcalTypes:  NonEmptyList[SmartGcalType],
        referenceStepId: Option[Step.Id],
        afterStepId:     Option[Step.Id]
      )(using Transaction[F]): F[Result[NonEmptyList[Step.Id]]] =

        val expanders = SmartGcalImplementation.fromService(smartGcalService)

        def insert[S, D](
          observation:      VisitService.ObsDescription,
          static:           ResultT[F, S],
          table:            Statements.DynamicTable[D],
          estimator:        StepTimeEstimateCalculator[S, D],
          expander:         SmartGcalExpander[F, S, D],
          insertInstConfig: (rows: List[(Step.Id, D)]) => Command[rows.type]
        ): ResultT[F, NonEmptyList[Step.Id]] =
          static.flatMap: s =>
            insertSmartGcalSteps(
              observation,
              observationId,
              sequenceType,
              smartGcalTypes,
              referenceStepId,
              afterStepId,
              s,
              table,
              estimator,
              expander,
              insertInstConfig
            )

        ResultT(session.option(Statements.SelectObsDescription)(observationId).map(o => Result.success(o.flatten)))
          .flatMap:
            case Some(o) =>
              o.instrument match
                case Instrument.Flamingos2 =>
                  insert(o, selectStatic(observationId, "Flamingos 2", flamingos2SequenceService.selectStaticOrDefault), Statements.Flamingos2Table, estimator.flamingos2Step, expanders.flamingos2, Flamingos2SequenceService.Statements.insertDynamics)
                case Instrument.Ghost      =>
                  insert(o, ghostStaticFor(observationId), Statements.GhostTable, estimator.ghostStep, expanders.ghost, GhostSequenceService.Statements.insertDynamics)
                case Instrument.GmosNorth  =>
                  insert(o, selectStatic(observationId, "GMOS North", gmosSequenceService.selectGmosNorthStaticOrDefault), Statements.GmosNorthTable, estimator.gmosNorthStep, expanders.gmosNorth, GmosSequenceService.Statements.insertNorthDynamics)
                case Instrument.GmosSouth  =>
                  insert(o, selectStatic(observationId, "GMOS South", gmosSequenceService.selectGmosSouthStaticOrDefault), Statements.GmosSouthTable, estimator.gmosSouthStep, expanders.gmosSouth, GmosSequenceService.Statements.insertSouthDynamics)
                case Instrument.Igrins2    =>
                  insert(o, selectStatic(observationId, "IGRINS-2", igrins2SequenceService.selectStaticOrDefault), Statements.Igrins2Table, estimator.igrins2Step, expanders.igrins2, Igrins2SequenceService.Statements.insertDynamics)
                case Instrument.Gnirs      =>
                  insert(o, gnirsStaticFor(observationId), Statements.GnirsTable, estimator.gnirsStep, expanders.gnirs, GnirsSequenceService.Statements.insertDynamics)
                case i                     =>
                  ResultT(OdbError.InvalidArgument(s"Smart GCAL steps cannot be inserted into a ${i.longName} sequence.".some).asFailureF)
            case None    =>
              ResultT(OdbError.InvalidArgument(s"Observation $observationId has no instrument.".some).asFailureF)
          .value

  object Statements:

    val SelectObservingModeType: Query[Observation.Id, Option[ObservingModeType]] =
      sql"""
        SELECT c_observing_mode_type
          FROM t_observation
         WHERE c_observation_id = $observation_id
      """.query(observing_mode_type.opt)

    val SelectDaytimeCalibration: Query[Observation.Id, Option[Instrument]] =
      sql"""
        SELECT c_instrument
          FROM t_observation
         WHERE c_observation_id   = $observation_id
           AND c_calibration_role = 'daytime_calibration'
      """.query(instrument.opt)

    val SelectDaytimeGhostResolutionMode: Query[Observation.Id, Option[GhostResolutionMode]] =
      sql"""
        SELECT c_ghost_resolution_mode
          FROM t_daytime_calibration
         WHERE c_observation_id = $observation_id
      """.query(ghost_resolution_mode.opt)

    val SelectDaytimeGnirsWellDepth: Query[Observation.Id, Option[GnirsWellDepth]] =
      sql"""
        SELECT c_gnirs_well_depth
          FROM t_daytime_calibration
         WHERE c_observation_id = $observation_id
      """.query(gnirs_well_depth.opt)

    val AbandonAndDeleteUnexecuted: Command[(Observation.Id, SequenceType)] =
      sql"""
        CALL abandon_ongoing_and_delete_unexecuted_steps($observation_id, $sequence_type)
      """.command

    private val atom_row: Codec[(
      Atom.Id,
      Observation.Id,
      SequenceType,
      Instrument,
      Int,
      Option[String],
      Int
    )] =
      atom_id *: observation_id *: sequence_type *: instrument *: int4 *: text.opt *: int4

    def insertAtoms(rows: List[(
      Atom.Id,
      Observation.Id,
      SequenceType,
      Instrument,
      Int,
      Option[String],
      Int
    )]): Command[rows.type] =
      val enc = atom_row.values.list(rows)
      sql"""
        INSERT INTO t_atom (
          c_atom_id,
          c_observation_id,
          c_sequence_type,
          c_instrument,
          c_atom_index,
          c_description,
          c_batch
        ) VALUES $enc
      """.command

    val SelectNextAtomBatch: Query[(Observation.Id, SequenceType), Int] =
      sql"""
        SELECT COALESCE(MAX(c_batch), 0) + 1
        FROM   t_atom
        WHERE  c_observation_id = $observation_id
          AND  c_sequence_type  = $sequence_type
      """.query(int4)

    val SelectCurrentAtomBatch: Query[(Observation.Id, SequenceType), Int] =
      sql"""
        SELECT COALESCE(MAX(c_batch), 1)
        FROM   t_atom
        WHERE  c_observation_id = $observation_id
          AND  c_sequence_type  = $sequence_type
      """.query(int4)

    private val step_row: Codec[(
      Step.Id,
      Atom.Id,
      Instrument,
      StepType,
      Int,
      ObserveClass,
      TimeSpan,
      TelescopeConfig,
      Breakpoint
    )] =
      step_id *: atom_id *: instrument *: step_type *: int4 *: obs_class *: time_span *:
        telescope_config *: breakpoint

    def insertSteps(rows: List[(
      Step.Id,
      Atom.Id,
      Instrument,
      StepType,
      Int,
      ObserveClass,
      TimeSpan,
      TelescopeConfig,
      Breakpoint
    )]): Command[rows.type] =
      val enc = step_row.values.list(rows)
      sql"""
        INSERT INTO t_step (
          c_step_id,
          c_atom_id,
          c_instrument,
          c_step_type,
          c_step_index,
          c_observe_class,
          c_time_estimate,
          c_offset_p,
          c_offset_q,
          c_guide_state,
          c_offset_purpose,
          c_breakpoint
        ) VALUES $enc
      """.command

    private def insertStepConfigFragment(table: String, columns: List[String]): Fragment[Void] =
      sql"""
        INSERT INTO #$table (
          c_step_id,
          #${encodeColumns(none, columns)}
        )
      """

    private val StepConfigGcalColumns: List[String] =
      List(
        "c_gcal_continuum",
        "c_gcal_ar_arc",
        "c_gcal_cuar_arc",
        "c_gcal_thar_arc",
        "c_gcal_xe_arc",
        "c_gcal_filter",
        "c_gcal_diffuser",
        "c_gcal_shutter"
      )

    private val gcal_row: Codec[(Step.Id, StepConfig.Gcal)] =
      step_id *: step_config_gcal

    def insertGcalConfigs(rows: List[(Step.Id, StepConfig.Gcal)]): Command[rows.type] =
      val enc = gcal_row.values.list(rows)
      sql"""
        ${insertStepConfigFragment("t_step_config_gcal", StepConfigGcalColumns)} VALUES $enc
      """.command

    private val StepConfigSmartGcalColumns: List[String] =
      List(
        "c_smart_gcal_type"
      )

    val InsertStepConfigSmartGcal: Command[(Step.Id, StepConfig.SmartGcal)] =
      sql"""
        ${insertStepConfigFragment("t_step_config_smart_gcal", StepConfigSmartGcalColumns)} SELECT
          $step_id,
          $step_config_smart_gcal
      """.command

    private val step_config: Codec[StepConfig] =
      (
        step_type               *:
        step_config_gcal.opt    *:
        step_config_smart_gcal.opt
      ).eimap { case (stepType, oGcal, oSmart) =>
        stepType match {
          case StepType.Bias      => StepConfig.Bias.asRight
          case StepType.Dark      => StepConfig.Dark.asRight
          case StepType.Gcal      => oGcal.toRight("Missing gcal step config definition")
          case StepType.Science   => StepConfig.Science.asRight
          case StepType.SmartGcal => oSmart.toRight("Missing smart gcal step config definition")
        }
      } { stepConfig =>
        (stepConfig.stepType,
         StepConfig.gcal.getOption(stepConfig),
         StepConfig.smartGcal.getOption(stepConfig)
        )
      }

    val DeleteAtomDigests: Command[Observation.Id] =
      sql"""
        DELETE FROM t_atom_digest WHERE c_observation_id = $observation_id
      """.command

    val atom_digest: Codec[AtomDigest] = (
      atom_id         *:
      obs_class       *:
      time_span       *:
      time_span       *:
      _step_type      *:
      _gcal_lamp_type *:
      int4_nonneg     *:
      int4_pos
    ).imap { case (a, c, n, p, ss, ls, nonNeg, pos) =>
      AtomDigest(
        a,
        c,
        CategorizedTime(ChargeClass.NonCharged -> n, ChargeClass.Program -> p),
        ss.toSet,
        ls.toSet,
        nonNeg,
        pos
      )
    } { (a: AtomDigest) => (
      a.id,
      a.observeClass,
      a.timeEstimate.nonCharged,
      a.timeEstimate.programTime,
      a.stepTypes.toList.sorted,
      a.lampTypes.toList.sorted,
      a.stepIndex,
      a.stepCount
    )}

    val atom_digest_row: Codec[(Observation.Id, Short, AtomDigest)] =
      observation_id *: int2 *: atom_digest

    val AtomDigestRowColumns: String =
      """
          c_observation_id,
          c_atom_index,
          c_atom_id,
          c_observe_class,
          c_non_charged_time_estimate,
          c_program_time_estimate,
          c_step_types,
          c_lamp_types,
          c_step_index,
          c_step_count
      """

    def insertAtomDigest(ds: List[(Observation.Id, Short, AtomDigest)]): Command[ds.type] =
      val enc = atom_digest_row.values.list(ds)
      sql"""
        INSERT INTO t_atom_digest (
          #$AtomDigestRowColumns
        ) VALUES $enc
      """.command

    // The cursor condition is added only when there is a cursor, so that first
    // and later pages are separate statements.  A single statement with an
    // optional cursor gets a generic plan that rereads every row of the batch
    // before the cursor once Postgres stops planning it for each execution.
    def selectAtomDigests(
      which: List[Observation.Id],
      after: Option[Observation.Id],
      limit: PosInt
    ): AppliedFragment =
      sql"""
        SELECT
          #$AtomDigestRowColumns
        FROM
          t_atom_digest
        WHERE
          c_observation_id IN ${observation_id.list(which).values}
      """.apply(which) |+|
      after.foldMap: a =>
        sql"""
          AND gid_index(c_observation_id) > gid_index($observation_id)
        """.apply(a)
      |+|
      sql"""
        ORDER BY gid_index(c_observation_id), c_atom_index
        LIMIT $int4
      """.apply(limit.value)

    final case class DynamicTable[D](
      name:    String,
      columns: List[String],
      decoder: Decoder[D]
    )

    val Flamingos2Table: DynamicTable[Flamingos2DynamicConfig] =
      DynamicTable("t_flamingos_2_dynamic", Flamingos2SequenceService.Statements.Flamingos2DynamicColumns, flamingos_2_dynamic)

    val GhostTable: DynamicTable[GhostDynamicConfig] =
      DynamicTable("t_ghost_dynamic", GhostSequenceService.Statements.DynamicColumns, ghost_dynamic)

    val ScorpioTable: DynamicTable[ScorpioDynamicConfig] =
      DynamicTable("t_scorpio_dynamic", ScorpioSequenceService.Statements.DynamicColumns, scorpio_dynamic)

    val GmosNorthTable: DynamicTable[GmosNorth] =
      DynamicTable("t_gmos_north_dynamic", GmosSequenceService.Statements.GmosDynamicColumns, gmos_north_dynamic)

    val GmosSouthTable: DynamicTable[GmosSouth] =
      DynamicTable("t_gmos_south_dynamic", GmosSequenceService.Statements.GmosDynamicColumns, gmos_south_dynamic)

    val Igrins2Table: DynamicTable[Igrins2DynamicConfig] =
      DynamicTable("t_igrins_2_dynamic", Igrins2SequenceService.Statements.Igrins2DynamicColumns, igrins_2_dynamic)

    val GnirsTable: DynamicTable[GnirsDynamicConfig] =
      DynamicTable("t_gnirs_dynamic", GnirsSequenceService.Statements.GnirsDynamicColumns, gnirs_dynamic)

    private def protoStep[D](table: DynamicTable[D]): Decoder[ProtoStep[D]] =
      (
        table.decoder     *:
        step_config       *:
        telescope_config  *:
        obs_class         *:
        breakpoint
      ).to[ProtoStep[D]]

    // The columns decoded by `protoStep`.
    private def protoStepColumns[D](table: DynamicTable[D]): String =
      s"""
          ${encodeColumns("i".some, table.columns)},
          s.c_step_type,
          ${encodeColumns("g".some, StepConfigGcalColumns)},
          ${encodeColumns("r".some, StepConfigSmartGcalColumns)},
          s.c_offset_p,
          s.c_offset_q,
          s.c_guide_state,
          s.c_offset_purpose,
          s.c_observe_class,
          s.c_breakpoint
      """

    // Joins the tables holding the columns decoded by `protoStep`.
    private def stepsFrom[D](table: DynamicTable[D]): String =
      s"""
        FROM t_atom a

        JOIN t_step s
          ON s.c_atom_id = a.c_atom_id

        LEFT JOIN t_step_execution se ON se.c_step_id = s.c_step_id

        JOIN ${table.name} i
          ON i.c_step_id = s.c_step_id

        LEFT JOIN t_step_config_gcal g
          ON g.c_step_id = s.c_step_id

        LEFT JOIN t_step_config_smart_gcal r
          ON r.c_step_id = s.c_step_id
      """

    private def selectSequence[D](
      table:      DynamicTable[D],
      stepFilter: String,
      orderBy:    String
    ): Query[(Instrument, Observation.Id, SequenceType), (Atom.Id, Option[String], Step.Id, ProtoStep[D])] =

      sql"""
        SELECT
          a.c_atom_id,
          a.c_description,
          s.c_step_id,
          #${protoStepColumns(table)}

        #${stepsFrom(table)}

        WHERE
          a.c_instrument     = $instrument      AND
          a.c_observation_id = $observation_id  AND
          a.c_sequence_type  = $sequence_type
          #$stepFilter
        ORDER BY
          #$orderBy
      """.query(atom_id *: text.opt *: step_id *: protoStep(table))

    // A step with no execution event, or only a 'not_started' one.
    private val IsUnstarted: String =
      "(se.c_step_id IS NULL OR se.c_execution_state = 'not_started')"

    private def insertionRow[D](table: DynamicTable[D]): Decoder[StepInsertion.Row[D]] =
      (
        atom_id                  *:
        int4                     *:
        int4                     *:
        step_id                  *:
        int4                     *:
        step_execution_state.opt *:
        visit_id.opt             *:
        protoStep(table)
      ).to[StepInsertion.Row[D]]

    // The columns decoded by `insertionRow`, followed by the joins they need
    // and the sequence selection.
    private def insertionRowFrom[D](table: DynamicTable[D]): Fragment[(Instrument, Observation.Id, SequenceType)] =
      sql"""
        SELECT
          a.c_atom_id,
          a.c_atom_index,
          a.c_batch,
          s.c_step_id,
          s.c_step_index,
          se.c_execution_state,
          se.c_visit_id,
          #${protoStepColumns(table)}

        #${stepsFrom(table)}

        WHERE
          a.c_instrument     = $instrument      AND
          a.c_observation_id = $observation_id  AND
          a.c_sequence_type  = $sequence_type
      """

    /** Selects a step of a sequence, executed or not. */
    def selectInsertionStep[D](
      table: DynamicTable[D]
    ): Query[((Instrument, Observation.Id, SequenceType), Step.Id), StepInsertion.Row[D]] =
      sql"""
        ${insertionRowFrom(table)}
          AND s.c_step_id = $step_id
      """.query(insertionRow(table))

    /** Selects the most recently started step of a sequence, if any. */
    def selectLatestStartedStep[D](
      table: DynamicTable[D]
    ): Query[(Instrument, Observation.Id, SequenceType), StepInsertion.Row[D]] =
      sql"""
        ${insertionRowFrom(table)}
          AND se.c_execution_state <> 'not_started'
        ORDER BY se.c_execution_order DESC
        LIMIT 1
      """.query(insertionRow(table))

    /** Selects the first unstarted step of a sequence, which would execute next. */
    def selectFirstUnstartedStep[D](
      table: DynamicTable[D]
    ): Query[(Instrument, Observation.Id, SequenceType), StepInsertion.Row[D]] =
      sql"""
        ${insertionRowFrom(table)}
          AND #$IsUnstarted
        ORDER BY a.c_atom_index, s.c_step_index
        LIMIT 1
      """.query(insertionRow(table))

    /**
     * Counts the atoms with unstarted steps in a sequence, and the unstarted
     * steps of the given atom.
     */
    val CountUnstartedSteps: Query[(Observation.Id, SequenceType, Option[Atom.Id]), (Int, Int)] =
      sql"""
        SELECT
          COUNT(DISTINCT a.c_atom_id)::int4,
          (COUNT(*) FILTER (WHERE a.c_atom_id = ${atom_id.opt}))::int4
        FROM t_atom a
        JOIN t_step s
          ON s.c_atom_id = a.c_atom_id
        LEFT JOIN t_step_execution se
          ON se.c_step_id = s.c_step_id
        WHERE a.c_observation_id = $observation_id
          AND a.c_sequence_type  = $sequence_type
          AND #$IsUnstarted
      """.query(int4 *: int4).contramap((o, t, a) => (a, o, t))

    /**
     * Shifts the step index of the unstarted steps of an atom, starting at a
     * given index, to make room for inserted steps.
     */
    val ShiftUnstartedSteps: Command[(Int, Atom.Id, Int)] =
      sql"""
        UPDATE t_step s
           SET c_step_index = s.c_step_index + $int4
         WHERE s.c_atom_id     = $atom_id
           AND s.c_step_index >= $int4
           AND NOT EXISTS (
             SELECT 1
               FROM t_step_execution se
              WHERE se.c_step_id = s.c_step_id
                AND se.c_execution_state <> 'not_started'
           )
      """.command

    /**
     * Increments the index of the atoms with unstarted steps, starting at a
     * given index, to make room for an atom placed ahead of them.
     */
    val ShiftUnstartedAtoms: Command[(Observation.Id, SequenceType, Int)] =
      sql"""
        UPDATE t_atom a
           SET c_atom_index = a.c_atom_index + 1
         WHERE a.c_observation_id = $observation_id
           AND a.c_sequence_type  = $sequence_type
           AND a.c_atom_index    >= $int4
           AND EXISTS (
             SELECT 1
               FROM t_step s
               LEFT JOIN t_step_execution se
                 ON se.c_step_id = s.c_step_id
              WHERE s.c_atom_id = a.c_atom_id
                AND #$IsUnstarted
           )
      """.command

    val SetAtomIndex: Command[(Int, Atom.Id)] =
      sql"""
        UPDATE t_atom
           SET c_atom_index = $int4
         WHERE c_atom_id    = $atom_id
      """.command

    /**
     * The observation's instrument and calibration role, provided it has an
     * instrument.
     */
    val SelectObsDescription: Query[Observation.Id, Option[VisitService.ObsDescription]] =
      sql"""
        SELECT c_instrument,
               c_calibration_role
          FROM t_observation
         WHERE c_observation_id = $observation_id
      """.query(instrument.opt *: calibration_role.opt).map: (i, r) =>
        i.map(VisitService.ObsDescription(_, r))

    private def selectRemainingSequence[D](
      table: DynamicTable[D]
    ): Query[(Instrument, Observation.Id, SequenceType), (Atom.Id, Option[String], Step.Id, ProtoStep[D])] =
      selectSequence(
        table,
        "AND (se.c_step_id IS NULL OR se.c_execution_state IN ( 'not_started', 'ongoing' ))",
        "a.c_atom_index, s.c_step_index"
      )

    /**
     * Atoms ordered by their first executed step, then by atom index, and
     * steps by execution order, then by step index, so unexecuted atoms and
     * steps follow executed ones.
     */
    private val ExecutionOrder: String =
      """
        (
          SELECT MIN(ae.c_execution_order)
          FROM t_step ast
          JOIN t_step_execution ae ON ae.c_step_id = ast.c_step_id
          WHERE ast.c_atom_id = a.c_atom_id
        ) NULLS LAST,
        a.c_atom_index,
        se.c_execution_order NULLS LAST,
        s.c_step_index
      """

    /** Selects a sequence to copy into a clone. */
    def selectSequenceForClone[D](
      table:       DynamicTable[D],
      pendingOnly: Boolean
    ): Query[(Instrument, Observation.Id, SequenceType), (Atom.Id, Option[String], Step.Id, ProtoStep[D])] =
      selectSequence(
        table,
        if pendingOnly then "AND (se.c_step_id IS NULL OR se.c_execution_state = 'not_started')" else "",
        ExecutionOrder
      )

    /**
     * Selects the current batch of atoms (see V1349 for `c_batch`), executed
     * or not. Abandoned steps are left out: a replacement in the same batch
     * supersedes them.
     */
    def selectLatestSequence[D](
      table: DynamicTable[D]
    ): Query[(Instrument, Observation.Id, SequenceType), (Atom.Id, Option[String], Step.Id, ProtoStep[D])] =
      selectSequence(
        table,
        """
          AND a.c_batch = (
            SELECT MAX(l.c_batch)
            FROM t_atom l
            WHERE l.c_observation_id = a.c_observation_id
              AND l.c_sequence_type  = a.c_sequence_type
          )
          AND (se.c_step_id IS NULL OR se.c_execution_state <> 'abandoned')
        """,
        ExecutionOrder
      )

    val SelectFlamingos2Sequence: Query[(Instrument, Observation.Id, SequenceType), (Atom.Id, Option[String], Step.Id, ProtoStep[Flamingos2DynamicConfig])] =
      selectRemainingSequence(Flamingos2Table)

    val SelectGhostSequence: Query[(Instrument, Observation.Id, SequenceType), (Atom.Id, Option[String], Step.Id, ProtoStep[GhostDynamicConfig])] =
      selectRemainingSequence(GhostTable)

    val SelectScorpioSequence: Query[(Instrument, Observation.Id, SequenceType), (Atom.Id, Option[String], Step.Id, ProtoStep[ScorpioDynamicConfig])] =
      selectRemainingSequence(ScorpioTable)

    val SelectGmosNorthSequence: Query[(Instrument, Observation.Id, SequenceType), (Atom.Id, Option[String], Step.Id, ProtoStep[GmosNorth])] =
      selectRemainingSequence(GmosNorthTable)

    val SelectGmosSouthSequence: Query[(Instrument, Observation.Id, SequenceType), (Atom.Id, Option[String], Step.Id, ProtoStep[GmosSouth])] =
      selectRemainingSequence(GmosSouthTable)

    val SelectIgrins2Sequence: Query[(Instrument, Observation.Id, SequenceType), (Atom.Id, Option[String], Step.Id, ProtoStep[Igrins2DynamicConfig])] =
      selectRemainingSequence(Igrins2Table)

    val SelectGnirsSequence: Query[(Instrument, Observation.Id, SequenceType), (Atom.Id, Option[String], Step.Id, ProtoStep[GnirsDynamicConfig])] =
      selectRemainingSequence(GnirsTable)

    val IsMaterialized: Query[(Observation.Id, SequenceType), Boolean] =
      sql"""
        SELECT EXISTS (
          SELECT 1
          FROM   t_sequence_materialization
          WHERE  c_observation_id = $observation_id
            AND  c_sequence_type  = $sequence_type
        )
      """.query(bool)

    /** Whether a materialized sequence is customized; no row if it is not materialized. */
    val SelectIsCustomized: Query[(Observation.Id, SequenceType), Boolean] =
      sql"""
        SELECT c_customized
        FROM   t_sequence_materialization
        WHERE  c_observation_id = $observation_id
          AND  c_sequence_type  = $sequence_type
      """.query(bool)

    /** `SelectIsCustomized`, holding the row lock that every sequence writer takes. */
    val SelectIsCustomizedForUpdate: Query[(Observation.Id, SequenceType), Boolean] =
      sql"""
        SELECT c_customized
        FROM   t_sequence_materialization
        WHERE  c_observation_id = $observation_id
          AND  c_sequence_type  = $sequence_type
        FOR NO KEY UPDATE
      """.query(bool)

    /**
     * Locks the sequence's materialization row, the lock that every sequence
     * writer holds before the execution lock and which guards the atom batch
     * numbers.  Selects nothing if the sequence is not materialized.
     */
    val LockMaterialization: Query[(Observation.Id, SequenceType), Int] =
      sql"""
        SELECT 1
          FROM t_sequence_materialization
         WHERE c_observation_id = $observation_id
           AND c_sequence_type  = $sequence_type
        FOR NO KEY UPDATE
      """.query(int4)

    /**
     * Takes the lock that serializes changes to an observation's execution
     * state, such as incoming step events.
     */
    val LockObservationExecution: Query[Observation.Id, Int] =
      sql"""
        SELECT 1 FROM lock_observation_execution($observation_id)
      """.query(int4)

    /** The executing step of the sequence, if any (at most one per observation). */
    val SelectOngoingStep: Query[(Observation.Id, SequenceType), Step.Id] =
      sql"""
        SELECT c_step_id
          FROM t_step_execution
         WHERE c_observation_id  = $observation_id
           AND c_sequence_type   = $sequence_type
           AND c_execution_state = 'ongoing'
      """.query(step_id)

    val MarkMaterializedOrDoNothing: Query[(Observation.Id, SequenceType), Boolean] =
      sql"""
        WITH ins AS (
          INSERT INTO t_sequence_materialization (
            c_observation_id,
            c_sequence_type,
            c_created,
            c_updated
          )
          VALUES ($observation_id, $sequence_type, now(), now())
          ON CONFLICT DO NOTHING
          RETURNING 1
        )
        SELECT EXISTS (SELECT 1 FROM ins) AS inserted
      """.query(bool)

    val MarkMaterializedOrUpdate: Query[(Observation.Id, SequenceType, Boolean), Boolean] =
      sql"""
        INSERT INTO t_sequence_materialization (
          c_observation_id,
          c_sequence_type,
          c_created,
          c_updated,
          c_customized
        )
        VALUES ($observation_id, $sequence_type, now(), now(), $bool)
        ON CONFLICT (c_observation_id, c_sequence_type)
        DO UPDATE SET c_updated = now(), c_customized = EXCLUDED.c_customized
        RETURNING (xmax = 0) AS inserted
      """.query(bool)

    val DeleteMaterialized: Query[(Observation.Id, SequenceType), Boolean] =
      sql"""
        WITH deleted_rows AS (
           DELETE FROM t_sequence_materialization
           WHERE c_observation_id = $observation_id
             AND c_sequence_type  = $sequence_type
           RETURNING 1
        )
        SELECT EXISTS (SELECT 1 FROM deleted_rows) AS deleted
      """.query(bool)
