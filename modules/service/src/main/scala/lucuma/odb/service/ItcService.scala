// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.Parallel
import cats.data.EitherT
import cats.data.NonEmptyChain
import cats.data.NonEmptyList
import cats.effect.Async
import cats.effect.Concurrent
import cats.effect.Resource
import cats.effect.syntax.concurrent.*
import cats.effect.syntax.spawn.*
import cats.syntax.applicative.*
import cats.syntax.applicativeError.*
import cats.syntax.apply.*
import cats.syntax.either.*
import cats.syntax.flatMap.*
import cats.syntax.foldable.*
import cats.syntax.functor.*
import cats.syntax.option.*
import cats.syntax.order.*
import cats.syntax.parallel.*
import cats.syntax.reducible.*
import cats.syntax.traverse.*
import clue.ResponseException
import fs2.Stream
import io.circe.syntax.*
import lucuma.core.data.Zipper
import lucuma.core.enums.AltairMode
import lucuma.core.enums.Band
import lucuma.core.enums.Flamingos2Filter
import lucuma.core.enums.Flamingos2ReadMode
import lucuma.core.enums.GmosNorthFilter
import lucuma.core.enums.GmosSouthFilter
import lucuma.core.enums.GnirsAcquisitionType
import lucuma.core.enums.GnirsFilter
import lucuma.core.enums.GnirsReadMode
import lucuma.core.math.SignalToNoise
import lucuma.core.math.Wavelength
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.Target
import lucuma.core.model.sequence.flamingos2.Flamingos2AcquisitionMode
import lucuma.core.model.sequence.gnirs.GnirsAcquisitionMode
import lucuma.core.util.TimeSpan
import lucuma.itc.AltairParameters
import lucuma.itc.AsterismIntegrationTimes
import lucuma.itc.Error.SourceTooBright
import lucuma.itc.IntegrationTime
import lucuma.itc.ItcGhostDetector
import lucuma.itc.ItcResultReadMode
import lucuma.itc.TargetIntegrationTime
import lucuma.itc.client.ClientCalculationResult
import lucuma.itc.client.ImagingInput
import lucuma.itc.client.ImagingParameters
import lucuma.itc.client.InstrumentMode
import lucuma.itc.client.ItcClient
import lucuma.itc.client.SpectroscopyInput
import lucuma.itc.client.SpectroscopyParameters
import lucuma.odb.data.ExposureTimeModeRole
import lucuma.odb.data.Itc
import lucuma.odb.data.ItcAcquisition
import lucuma.odb.data.ItcAcquisitionType
import lucuma.odb.data.ItcPeakPixel
import lucuma.odb.data.ItcResult
import lucuma.odb.data.ItcScience
import lucuma.odb.data.Md5Hash
import lucuma.odb.data.OdbError
import lucuma.odb.sequence.data.GeneratorParams
import lucuma.odb.sequence.data.ItcInput
import lucuma.odb.sequence.data.ItcInputDerivation
import lucuma.odb.sequence.data.MissingParamSet
import lucuma.odb.sequence.flamingos2
import lucuma.odb.sequence.gmos
import lucuma.odb.sequence.gnirs
import lucuma.odb.sequence.syntax.hash.*
import lucuma.odb.sequence.util.HashBytes
import lucuma.odb.service.NoTransaction
import lucuma.odb.service.Services.SuperUserAccess
import lucuma.odb.service.Services.Syntax.*
import lucuma.odb.util.Codecs.*
import lucuma.refined.*
import org.typelevel.log4cats.Logger
import skunk.*
import skunk.circe.codec.json.*
import skunk.codec.boolean.bool
import skunk.codec.text.text
import skunk.implicits.*

import scala.concurrent.duration.*

sealed trait ItcService[F[_]] {

  /**
   * Obtains the ITC results for a single target, first checking the cache and
   * then performing a query to the remote ITC service if necessary.
   *
   * This is the reader's entry point (the `observation.itc` field), so it has only the parameters
   * the database yields and never the Altair parameters a stored result may have been calculated
   * with. It therefore matches a cached result on the input hash alone; comparing a column it
   * cannot compute would miss every Altair result, call the remote service Altair-free, and
   * overwrite the generator's result with one the sequence does not use.
   */
  def lookup(
    programId:     Program.Id,
    observationId: Observation.Id
  )(using NoTransaction[F]): F[Either[OdbError, Itc]]

  /**
   * Using the provided generator parameters, calls the remote ITC service to
   * obtain the AsterismResult, if possible, then caches it for future reference.
   */
  def callRemote(
    programId:     Program.Id,
    observationId: Observation.Id,
    params:        GeneratorParams
  )(using NoTransaction[F]): F[Either[OdbError, Itc]]

  /**
   * Selects the cached ITC result for a single observation, if available and
   * still valid.
   * Returns Some(Right) for a cached success, Some(Left) for a
   * cached deterministic failure, and None if not cached.
   * Does not perform a remote ITC service call.
   *
   * This is the sequence generator's entry point, and the only one whose `params` carry the Altair
   * parameters resolved from a guide star, so it is also the only one that compares them.
   */
  def selectOne(
    programId:    Program.Id,
    observatinId: Observation.Id,
    params:       GeneratorParams
  )(using Transaction[F]): F[Option[Either[OdbError, Itc]]]

  /**
   * Selects the stored science results for an observation regardless of input hash, so a
   * slightly stale result still counts.  Does not call the remote ITC.
   */
  def selectStoredScience(
    programId:     Program.Id,
    observationId: Observation.Id
  )(using Transaction[F]): F[Option[ItcScience]]

  /**
   * Selects the cached ITC results for a program, for those observations where
   * it is available and still valid.  Does not perform a remote ITC service
   * call if not available.
   */
  def selectAll(
    programId: Program.Id,
    params:    Map[Observation.Id, GeneratorParams]
  )(using Transaction[F]): F[Map[Observation.Id, Itc]]

  def selectAll(
    params: Map[Observation.Id, GeneratorParams]
  )(using Transaction[F], SuperUserAccess): F[Map[Observation.Id, Itc]]

  /**
   * Ensures that every science observation in the program that could have an
   * ITC result actually has one stored, calling the remote service only for
   * those with no stored result or failure at all.  A live workflow
   * computation consults the cache alone, so without this a wholesale cache
   * purge (see the `itc_version_update` trigger, which discards every
   * non-frozen result when the ITC version changes) reads as an ITC failure on
   * every observation in the program.  Calibrations are skipped; they are not
   * validated against the ITC.
   */
  def warmAll(
    programId: Program.Id
  )(using NoTransaction[F], SuperUserAccess): F[Unit]

  /**
   * [[warmAll]] for particular observations: calls the remote service for each
   * of the given observations that has no stored result or failure at all, and
   * stores the outcome.  As with [[warmAll]], a stored failure or a result for
   * stale parameters is left alone (so that neither is re-requested on every
   * call), as are observations to which no ITC applies, whose parameters are
   * incomplete, or whose ITC depends on an unresolved Altair guide star.
   * Returns the observations for which something was stored.
   */
  def warm(
    params: List[(Program.Id, Observation.Id, GeneratorParams)]
  )(using NoTransaction[F]): F[Set[Observation.Id]]

  /**
   * Freezes the ITC result for an observation, making it durable and
   * authoritative.  A frozen result is exempt from the wholesale wipe on an ITC
   * version bump and is returned by all lookups regardless of the current input
   * hash, so that an executing observation no longer depends on the live ITC
   * service or on the disposable cache.  Intended to be called when execution
   * begins (the sequence is materialized), passing the same ITC result that fed
   * sequence generation.  Idempotent: the first frozen value wins and is never
   * overwritten by a later call.
   */
  def freeze(
    observationId: Observation.Id,
    input:         ItcInput,
    result:        Itc
  )(using Transaction[F]): F[Unit]

  /**
   * Selects the frozen (durable, authoritative) result for an observation, if one exists, ignoring
   * the input hash entirely. A caller that finds one knows the observation is executing against
   * it and that nothing it might recompute can replace it.
   */
  def selectFrozen(
    programId:     Program.Id,
    observationId: Observation.Id
  )(using Transaction[F]): F[Option[Itc]]

  /**
   * Performs a fresh remote ITC call for the ACQUISITION portion of an
   * observation only, bypassing the cache and any frozen result.  This is the
   * one point at which acquisition is re-derived during execution (via
   * resetAcquisition), so that an edited acquisition exposure-time mode takes
   * effect.  Unlike [[lookup]], ANY acquisition ITC failure — deterministic or
   * transient — is fatal (a Left): resetAcquisition must not overwrite a working
   * acquisition with a failure.  Returns NotApplicable for modes that have no
   * acquisition sequence (in which case resetAcquisition is a no-op).
   *
   * `params` come from the caller rather than from the database so that the acquisition is
   * re-derived with the same inputs the science side has, the Altair parameters resolved from the
   * observation's guide star included.
   */
  def callRemoteAcquisition(
    observationId: Observation.Id,
    params:        GeneratorParams
  )(using NoTransaction[F]): F[Either[OdbError, ItcAcquisition]]

  /**
   * Overwrites just the acquisition portion of an observation's stored ITC
   * result, leaving the science part and the frozen flag untouched.  Used by
   * resetAcquisition to keep the cached/frozen snapshot consistent with the
   * newly generated acquisition sequence.  A no-op if there is no stored row.
   *
   * `input` is the ITC input the acquisition was computed from; it says whether the
   * acquisition signal-to-noise is derived, in which case the published value is brought
   * in line with the classification here too, so the sequence just written and the value
   * the science user reads cannot disagree.
   */
  def updateAcquisition(
    observationId: Observation.Id,
    input:         ItcInput,
    acquisition:   ItcAcquisition
  )(using Transaction[F]): F[Unit]

}

object ItcService {

  object Error:
    def invalidObservation(
      oid:   Observation.Id,
      error: GeneratorParamsService.Error
    ): OdbError =
      val msg = error match
        case GeneratorParamsService.Error.MissingData(p) =>
          s"ITC cannot be queried until the following parameters are defined: ${p.params.map(_.name).intercalate(", ")}"
        case _                                           =>
          error.format
      OdbError.InvalidObservation(oid, msg.some)

    def itcError(
      problems: NonEmptyList[(Option[Target.Id], String)]
    ): OdbError =
      val ps = problems.map:
        case (None, msg)      => s"Asterism: $msg"
        case (Some(tid), msg) => s"Target '$tid': $msg"
      OdbError.ItcError(s"ITC returned errors: ${ps.intercalate(", ")}".some)

    def targetMismatch: OdbError =
      OdbError.ItcError("ITC provided conflicting results".some)

  end Error

  opaque type Result = Either[OdbError, Itc]

  object Result:
    def apply(e: Either[OdbError, Itc]): Result =
      e

  extension (r: Result)
    def toEither: Either[OdbError, Itc] =
      r

  private given HashBytes[AltairParameters] =
    case AltairParameters.Ngs(separation, brightness, fieldLens) =>
      Array.concat("ngs".hashBytes, separation.hashBytes, brightness.value.value.hashBytes, fieldLens.hashBytes)
    case AltairParameters.Lgs(separation, brightness)            =>
      Array.concat("lgs".hashBytes, separation.hashBytes, brightness.value.value.hashBytes)
    case AltairParameters.LgsP1                                  =>
      "lgsP1".hashBytes

  /**
   * The Altair parameters an ITC input was calculated with, as t_itc_result.c_altair_hash records
   * them. They are deliberately absent from the input hash: the generator resolves them from a
   * guide star, so a reader with only the database would never match a hash that folded them in.
   */
  private def altairHash(input: ItcInput): Option[Md5Hash] =
    input.altairParameters.map(p => Md5Hash.unsafeFromByteArray(p.md5))

  private def inputHash(input: ItcInput): Md5Hash =
    Md5Hash.unsafeFromByteArray(input.md5)

  // Recombines the two acquisition columns into the three-way ItcAcquisition:
  // a results blob is Available, a bare error is Failed, both absent is
  // NotApplicable (a mode with no acquisition sequence).
  private def assembleAcquisition(
    acquisitionResults: Option[ItcAcquisition.Available],
    acquisitionError:   Option[String]
  ): ItcAcquisition =
    acquisitionResults.getOrElse:
      acquisitionError.fold(ItcAcquisition.NotApplicable)(ItcAcquisition.Failed(_))

  // Recombines the four result columns into an Itc.  Science is required: a
  // science error means the whole result is unavailable (a Left); an
  // acquisition error is folded into the (Right) composite as a Failed.
  private def assembleItc(
    scienceResults:     Option[ItcScience],
    scienceError:       Option[String],
    acquisitionResults: Option[ItcAcquisition.Available],
    acquisitionError:   Option[String]
  ): Either[OdbError, Itc] =
    scienceResults match
      case Some(sci) => Itc(assembleAcquisition(acquisitionResults, acquisitionError), sci).asRight
      case None      => OdbError.ItcError(scienceError).asLeft

  // Splits an ItcAcquisition into its two storage columns (results, error).
  private def splitAcquisition(
    acquisition: ItcAcquisition
  ): (Option[ItcAcquisition.Available], Option[String]) =
    acquisition match
      case ItcAcquisition.NotApplicable       => (none, none)
      case ItcAcquisition.Failed(msg)         => (none, msg.some)
      case a @ ItcAcquisition.Available(_, _) => (a.some, none)

  // Bound on the number of simultaneous remote ITC calls made while warming a
  // program's cache, so that a wholly cold program cannot fan out unbounded.
  private val WarmConcurrency: Int = 4

  def pollVersionsForever[F[_]: Async: Logger](
    client:     Resource[F, ItcClient[F]],
    session:    Resource[F, Session[F]],
    pollPeriod: FiniteDuration
  ): F[Unit] = {
    val pollOnce: F[Unit] =
      for {
        v <- client.use(_.versions)
        _ <- session.use { s => s.transaction.use(_ => s.execute(Statements.UpdateItcVersion)(v.serverVersion.some, v.dataVersion)) }
      } yield ()

    val pollOnceLogError: F[Unit] =
      pollOnce.handleErrorWith { t =>
        Logger[F].info(t)(s"Error while polling ITC versions: ${t.getMessage}")
      }

    Stream
      .fixedDelay(pollPeriod)
      .zip(Stream.repeatEval(pollOnceLogError))
      .compile
      .drain
      .start
      .void

  }

  def instantiate[F[_]: Concurrent as F: Parallel: Logger as L: Services](client: ItcClient[F]): ItcService[F] =
    new ItcService[F] {

      override def lookup(
        pid: Program.Id,
        oid: Observation.Id
      )(using NoTransaction[F]): F[Either[OdbError, Itc]] =
        // A frozen result is authoritative once execution has begun: return it
        // without consulting the params, the input hash, or the remote service.
        services.transactionally(selectFrozen(pid, oid)).flatMap:
          case Some(itc) => itc.asRight.pure[F]
          case None      =>
            (for
              pr          <- EitherT(attemptLookup(pid, oid))
              (params, oa) = pr
              result      <- oa.fold(EitherT(callRemote(pid, oid, params)))(EitherT.fromEither(_))
            yield result).value

      override def callRemote(
        pid:    Program.Id,
        oid:    Observation.Id,
        params: GeneratorParams
      )(using NoTransaction[F]): F[Either[OdbError, Itc]] =
        def missing(m: MissingParamSet): F[Either[OdbError, Itc]] =
          Error.invalidObservation(oid, GeneratorParamsService.Error.MissingData(m)).asLeft[Itc].pure[F]

        params.itcInput match
          case ItcInputDerivation.Ready(p)      =>
            callRemoteItc(oid, p).flatTap: res =>
              services.transactionally(storeItc(pid, oid, p, res))
          case ItcInputDerivation.Incomplete(m) => missing(m)
          // No ITC applies to this mode; callers gate on Ready, so this is defensive.
          case ItcInputDerivation.NotApplicable =>
            OdbError.InvalidObservation(oid, "ITC is not applicable for this observing mode".some).asLeft[Itc].pure[F]

      // Selects the parameters then checks the cache
      // Returns None if not cached (call remote), Some(Right) for cached success,
      // Some(Left) for cached deterministic failure.
      private def attemptLookup(
        pid: Program.Id,
        oid: Observation.Id
      )(using NoTransaction[F]): F[Either[OdbError, (GeneratorParams, Option[Either[OdbError, Itc]])]] =
        services.transactionally {
          (for {
            p <- EitherT(generatorParamsService.selectOne(pid, oid).map(_.leftMap(Error.invalidObservation(oid, _))))
            r <- EitherT.liftF(selectOneCached(pid, oid, p, altairSensitive = false))
          } yield (p, r)).value
        }

      /**
       * Whether a stored result was calculated from exactly these parameters, Altair included.
       * Only a caller that resolved the guide star -- the sequence generator -- has Altair
       * parameters to match; a reader that has the database alone cannot, and so matches on the
       * input hash alone (see `lookup` and `selectAll`).
       */
      private def isCurrent(input: ItcInput, hash: Md5Hash, altair: Option[Md5Hash]): Boolean =
        hash === inputHash(input) && altairHash(input) === altair

      private def selectOneCached(
        pid:             Program.Id,
        oid:             Observation.Id,
        params:          GeneratorParams,
        altairSensitive: Boolean
      ): F[Option[Either[OdbError, Itc]]] =
        session
          .option(Statements.SelectOneCachedResult)(pid, oid)
          .map: rowOpt =>
            for
              (h, altair, sciOpt, sciErr, acqOpt, acqErr, frozen) <- rowOpt
              // A frozen result is returned regardless of the input hash, and even when the
              // parameters no longer yield an ITC input at all: once execution has begun it is
              // authoritative, so an observation whose inputs were edited afterwards still has one.
              if frozen || params.itcInput.toOption.exists: input =>
                   if altairSensitive then isCurrent(input, h, altair) else h === inputHash(input)
            yield assembleItc(sciOpt, sciErr, acqOpt, acqErr)

      // A frozen row always carries science results (it is only ever frozen from a successful
      // Itc), so this returns the Itc directly; the acquisition part may still be Failed.
      override def selectFrozen(
        pid: Program.Id,
        oid: Observation.Id
      )(using Transaction[F]): F[Option[Itc]] =
        session.option(Statements.SelectFrozenResult)(pid, oid).map: rowOpt =>
          rowOpt.map: (sci, acqOpt, acqErr) =>
            Itc(assembleAcquisition(acqOpt, acqErr), sci)

      override def selectOne(
        pid:    Program.Id,
        oid:    Observation.Id,
        params: GeneratorParams
      )(using Transaction[F]): F[Option[Either[OdbError, Itc]]] =
        selectOneCached(pid, oid, params, altairSensitive = true)

      override def selectStoredScience(
        pid: Program.Id,
        oid: Observation.Id
      )(using Transaction[F]): F[Option[ItcScience]] =
        session.option(Statements.SelectStoredScienceResult)(pid, oid).map(_.flatten)

      // These bulk readers have only the parameters the database yields, so they never carry the
      // Altair parameters a stored result may have been calculated with and match on the input
      // hash alone. Anything else would report every Altair observation's result as missing.
      override def selectAll(
        pid:    Program.Id,
        params: Map[Observation.Id, GeneratorParams]
      )(using Transaction[F]): F[Map[Observation.Id, Itc]] =
        session
          .execute(Statements.SelectAllItcResults)(pid)
          .map: rows =>
            rows.flatMap: (oid, hash, sci, acqOpt, acqErr, frozen) =>
              val results = Itc(assembleAcquisition(acqOpt, acqErr), sci)
              // A frozen result is returned regardless of the input hash.
              if frozen then (oid -> results).some
              else params.get(oid).flatMap(_.itcInput.toOption).flatMap: ps =>
                Option.when(hash === inputHash(ps))(oid -> results)
            .toMap

      override def selectAll(
        params: Map[Observation.Id, GeneratorParams]
      )(using Transaction[F], SuperUserAccess): F[Map[Observation.Id, Itc]] =
        NonEmptyList.fromList(params.keys.toList).fold(Map.empty.pure[F]): nel =>
          val enc = observation_id.nel(nel)
          session
            .execute(Statements.selectAllItcResults(enc))(nel)
            .map: rows =>
              rows
                .flatMap: (oid, hash, sci, acqOpt, acqErr, frozen) =>
                  val results = Itc(assembleAcquisition(acqOpt, acqErr), sci)
                  // A frozen result is returned regardless of the input hash.
                  if frozen then (oid -> results).some
                  else
                    for
                      params <- params.get(oid)
                      input  <- params.itcInput.toOption
                      pair   <- Option.when(hash === inputHash(input))(oid -> results)
                    yield pair
                .toMap

      override def warmAll(
        programId: Program.Id
      )(using NoTransaction[F], SuperUserAccess): F[Unit] =
        services
          .transactionally(selectWarmInputs(programId))
          .flatMap: inputs =>
            warmInputs(inputs.map((oid, input) => (programId, oid, input))).void

      override def warm(
        params: List[(Program.Id, Observation.Id, GeneratorParams)]
      )(using NoTransaction[F]): F[Set[Observation.Id]] =
        NonEmptyList.fromList(params.map(_._2)).fold(Set.empty.pure[F]): nel =>
          services
            .transactionally:
              session.execute(Statements.selectStoredObservations(observation_id.nel(nel)))(nel)
            .flatMap: stored =>
              val storedSet = stored.toSet
              warmInputs:
                params.flatMap: (pid, oid, ps) =>
                  if storedSet.contains(oid) then none
                  else warmInput(ps).map((pid, oid, _))

      private def warmInputs(
        inputs: List[(Program.Id, Observation.Id, ItcInput)]
      )(using NoTransaction[F]): F[Set[Observation.Id]] =
        // The remote calls are the slow part and touch no database, so they are
        // the only part that fans out. Everything else shares the one session
        // this `Services` holds, and Skunk permits only one transaction on a
        // session at a time.
        //
        // The writes stay one transaction per observation, as they were when
        // each was its own `lookup`: `insertOrUpdate` tolerates an observation
        // deleted out from under it, and a failed statement would otherwise
        // abort a shared transaction and discard every other result too.
        for
          results <- inputs.parTraverseN(WarmConcurrency): (pid, oid, input) =>
                       callRemoteItc(oid, input).map((pid, oid, input, _))
          _       <- results.traverse_ { case (pid, oid, input, result) =>
                       services.transactionally(storeItc(pid, oid, input, result))
                     }
        yield results.collect { case (_, oid, _, Right(_) | Left(OdbError.ItcError(_))) => oid }.toSet

      // The observations warmAll must actually call the remote service for,
      // paired with the input to call it with. An observation to which no ITC
      // applies, or whose parameters are incomplete, has nothing to warm.
      private def selectWarmInputs(
        programId: Program.Id
      )(using Transaction[F]): F[List[(Observation.Id, ItcInput)]] =
        for
          oids   <- session.execute(Statements.SelectUncachedObservations)(programId)
          params <- generatorParamsService.selectMany(programId, oids)
        yield oids.flatMap: oid =>
          params.get(oid).flatMap(_.toOption).flatMap(warmInput).tupleLeft(oid)

      /**
       * The input to warm an observation with, if any. Behind Altair the ITC is modelled from the
       * guide star the observation will use, which only sequence generation resolves: warming can
       * only guess at it, and would store a result the next generation discards. LGS+P1 is the
       * exception, its ITC parameters being the same whatever the star.
       */
      private def warmInput(params: GeneratorParams): Option[ItcInput] =
        params.itcInput.toOption.flatMap: input =>
          params.altair.map(_.mode) match
            case None                   => input.some
            case Some(AltairMode.LgsP1) => ItcInput.withAltairParameters(input, AltairParameters.LgsP1.some).some
            case Some(_)                => none

      // Records the outcome of a remote call. A deterministic ITC failure is
      // cached like a success; a transient one (a timeout, a dead service) is
      // not cached at all, so that it is retried.
      private def storeItc(
        pid:    Program.Id,
        oid:    Observation.Id,
        input:  ItcInput,
        result: Either[OdbError, Itc]
      )(using Transaction[F]): F[Unit] =
        result match
          case Right(r)                       => insertOrUpdate(pid, oid, input, r)
          case Left(e @ OdbError.ItcError(_)) => insertOrUpdateFailure(pid, oid, input, e)
          case Left(_)                        => F.unit

      // According to the spec we default if the target is too bright
      // https://app.shortcut.com/lucuma/story/1999/determine-exposure-time-for-acquisition-images
      //
      // The returned acquisition type is set only on the two-pass path of GNIRS and
      // Flamingos 2 (see below); it pins the mode the sequence uses.
      private def safeAcquisitionCall(
        oid:               Observation.Id,
        input:             ImagingInput,
        targets:           NonEmptyList[ItcInput.TargetDefinition],
        autoClassify:      Boolean,
        autoSignalToNoise: Boolean
      ): EitherT[F, OdbError, (Zipper[ItcResult], Option[ItcAcquisitionType])] =
        def go(imInput: ImagingInput, min: TimeSpan, max: TimeSpan): EitherT[F, OdbError, Zipper[ItcResult]] =
          // A target too bright for any exposure is imaged at the minimum, with the read
          // mode that exposure calls for.
          val tooBrightReadMode: Option[ItcResultReadMode] =
            imInput.mode match
              case InstrumentMode.GnirsImaging(filter = _)      => ItcResultReadMode.Gnirs(GnirsReadMode.forExposureTime(min)).some
              case InstrumentMode.Flamingos2Imaging(filter = _) => ItcResultReadMode.Flamingos2(Flamingos2ReadMode.forExposureTime(min)).some
              case _                                            => none

          val minimum: Zipper[IntegrationTime] =
            Zipper.one(IntegrationTime(min, 1.refined, readMode = tooBrightReadMode))

          val minimumMode: InstrumentMode =
            val etm: ExposureTimeMode = ExposureTimeMode.TimeAndCountMode(min, 1.refined, imInput.mode.exposureTimeMode.at)
            imInput.mode match
              case m: InstrumentMode.GmosNorthImaging  => m.copy(exposureTimeMode = etm)
              case m: InstrumentMode.GmosSouthImaging  => m.copy(exposureTimeMode = etm)
              case m: InstrumentMode.Flamingos2Imaging => m.copy(exposureTimeMode = etm, readMode = Flamingos2ReadMode.forExposureTime(min))
              case m: InstrumentMode.GnirsImaging      => m.copy(exposureTimeMode = etm, readMode = GnirsReadMode.forExposureTime(min))
              case m                                   => m

          // The S/N mode call reports nothing for a too bright target, so its S/N and
          // peak pixel come from a time and count call at the minimum exposure. A
          // failure here leaves them empty rather than failing the acquisition.
          def atMinimum(indices: List[Int]): F[Map[Int, TargetIntegrationTime]] =
            NonEmptyList
              .fromList(indices.flatMap(i => imInput.asterism.get(i).tupleLeft(i)))
              .fold(Map.empty.pure): tooBright =>
                client
                  .imaging(ImagingInput(ImagingParameters(imInput.constraints, minimumMode), tooBright.map(_._2)), useCache = false)
                  .map: ccr =>
                    tooBright.toList.map(_._1).zip(ccr.targetTimes.value.toList.map(_.value)).collect:
                      case (i, Right(r)) => i -> r
                    .toMap
                  .handleErrorWith: t =>
                    L.warn(t)(s"Observation $oid: no ITC result for a too bright acquisition at the minimum exposure").as(Map.empty)

          EitherT:
            client
              .imaging(imInput, useCache = false)
              .flatMap: ccr =>
                val tooBright: List[Int] =
                  ccr.targetTimes.value.toList.map(_.value).zipWithIndex.collect:
                    case (Left(SourceTooBright(_)), i) => i

                atMinimum(tooBright).map: recomputed =>
                  val modifiedTargetTimes =
                    ccr.targetTimes.modifyValue:
                      _.zipWithIndex.map: (outcome, index) =>
                        outcome.modifyValue:
                          case Left(SourceTooBright(_))    =>
                            recomputed
                              .get(index)
                              .fold(
                                TargetIntegrationTime(
                                  minimum, 
                                  Band.R.asLeft, // Band is meaningless here, but we need to provide one
                                  None, // Imaging doesn't return signal-to-noise at
                                  Nil // No ccd data for this case
                                ))(_.copy(times = minimum))
                              .asRight
                          case Right(r) if r.times.focus.exposureTime > max =>
                            r.copy(times = r.times.map(_.copy(exposureTime = max))).asRight
                          case Right(r) if r.times.focus.exposureTime < min =>
                            r.copy(times = r.times.map(_.copy(exposureTime = min))).asRight
                          case other => other

                  val modifiedCcr = ClientCalculationResult(ccr.versions, modifiedTargetTimes)
                  toTargetResults(targets, NonEmptyList.one(modifiedCcr)).map(_.head)
              .handleErrorWith:
                case e: ResponseException[?] =>
                  OdbError.ItcError(e.getMessage.some).asLeft.pure
                case t =>
                  OdbError.RemoteServiceCallError(s"Error calling ITC service: ${t.getMessage}".some).asLeft.pure

        def noType(z: EitherT[F, OdbError, Zipper[ItcResult]]): EitherT[F, OdbError, (Zipper[ItcResult], Option[ItcAcquisitionType])] =
          z.map((_, Option.empty[ItcAcquisitionType]))

        def withMode(mode: InstrumentMode): ImagingInput =
          ImagingInput.parameters.andThen(ImagingParameters.mode).replace(mode)(input)

        // The classification must not depend on the acquisition ETM, so it always runs
        // at the classification S/N — the acquisition ETM's own wavelength (`etm.at`,
        // present on both S/N and time-and-count modes) locates it.
        def classificationEtm(signalToNoise: SignalToNoise, etm: ExposureTimeMode): ExposureTimeMode =
          ExposureTimeMode.SignalToNoiseMode(signalToNoise, etm.at)

        // Two-pass: classify the target from a fixed brightness measurement first, then
        // compute the real exposure with the input the classification calls for. The
        // second call is skipped only when it would be identical to the first.
        // Time-and-count always needs it (the first ran at the classification S/N, not
        // the requested time/count).
        def twoPass[A](
          min:                 TimeSpan,
          max:                 TimeSpan,
          classificationInput: ImagingInput,
          classify:            IntegrationTime => A,
          realInput:           A => ImagingInput
        ): EitherT[F, OdbError, (Zipper[ItcResult], A)] =
          for
            z1                    <- go(classificationInput, min, max)
            acqType: A             = classify(z1.focus.value)
            second:  ImagingInput  = realInput(acqType)
            z2                    <- if second === classificationInput then EitherT.pure[F, OdbError](z1)
                                     else go(second, min, max)
          yield (z2, acqType)

        input.mode match
          case InstrumentMode.GmosNorthImaging(_, _, _, _) |
               InstrumentMode.GmosSouthImaging(_, _, _, _) =>
            noType(go(input, gmos.MinAcquisitionExposureTime, gmos.MaxAcquisitionExposureTime))
          case InstrumentMode.Flamingos2Imaging(etm, filter, _, port) if autoClassify =>
            // Bright or Faint is a matter of how long the target takes to reach the
            // classification S/N, over all the exposures that takes, whatever
            // exposure the acquisition then uses. The
            // filter and port are the acquisition's own; the read mode is the one a
            // signal-to-noise acquisition is requested with.
            twoPass(
              flamingos2.MinAcquisitionExposureTime,
              flamingos2.MaxAcquisitionExposureTime,
              withMode:
                InstrumentMode.Flamingos2Imaging(
                  classificationEtm(flamingos2.AcquisitionClassificationSignalToNoise, etm),
                  filter,
                  Flamingos2ReadMode.Bright,
                  port
                )
              ,
              t => Flamingos2AcquisitionMode.defaultFor(t.exposureTime *| t.totalExposureCount.value).acquisitionType,
              _ => input
            ).map((z, t) => (z, ItcAcquisitionType.Flamingos2(t).some))
          case InstrumentMode.Flamingos2Imaging(_, _, _, _) =>
            noType(go(input, flamingos2.MinAcquisitionExposureTime, flamingos2.MaxAcquisitionExposureTime))
          case InstrumentMode.GnirsImaging(etm, filter, camera, readMode, wellDepth, coadds, port, altair) =>
            val min: TimeSpan = gnirs.MinAcquisitionExposureTime
            val max: TimeSpan = gnirs.MaxAcquisitionExposureTime
            etm match
              case _ if autoClassify || autoSignalToNoise =>
                // The acquisition mode (Very Bright / Bright / Faint) is a function of
                // exposure time, but the exposure time depends on the filter (Very
                // Bright images in H2) which depends on the mode — and, in S/N mode, a
                // low requested S/N would shorten the exposure and misclassify a Bright
                // target as Very Bright. So classify in the broadband filter first, then
                // compute the real exposure at the resolved ETM in the mode-appropriate
                // filter.
                def gnirsInput(f: GnirsFilter, e: ExposureTimeMode): ImagingInput =
                  withMode(InstrumentMode.GnirsImaging(e, f, camera, readMode, wellDepth, coadds, port, altair))

                twoPass(
                  min,
                  max,
                  gnirsInput(filter, classificationEtm(gnirs.AcquisitionClassificationSignalToNoise, etm)),
                  t => GnirsAcquisitionMode.defaultFor(t.exposureTime, t.totalExposureCount).acquisitionType,
                  acqType =>
                    // Very Bright images through the acquisition filter in H2; the other
                    // classifications keep the broadband filter (already `filter`). Only
                    // when the filter is itself automatic — an explicitly chosen filter is
                    // never overridden, even though we still classify for the S/N.
                    val f2:   GnirsFilter      = if autoClassify && acqType === GnirsAcquisitionType.VeryBright then GnirsFilter.H2 else filter
                    // When the S/N is derived, the second pass runs at the S/N the
                    // classification calls for rather than at the placeholder carried in
                    // the input (see AcquisitionConfig.itcExposureTimeMode). A derived
                    // Faint needs no second pass, since Faint's S/N *is* the
                    // classification S/N.
                    val etm2: ExposureTimeMode = if autoSignalToNoise then ExposureTimeMode.SignalToNoiseMode(gnirs.acquisitionSignalToNoise(acqType), etm.at)
                                                 else etm
                    gnirsInput(f2, etm2)
                ).map((z, t) => (z, ItcAcquisitionType.Gnirs(t).some))
              case _ =>
                noType(go(input, min, max))
          case m                                                      =>
            EitherT.leftT:
              OdbError.InvalidObservation(oid, s"Acquisition is not supported for ${m.displayName}".some)

      // Runs the acquisition ITC call and folds its outcome into the three-way
      // ItcAcquisition.  A deterministic failure (ItcError) becomes a non-fatal
      // Failed carried inside the (successful) composite — science is unaffected.
      // A transient failure (RemoteServiceCallError) or an invalid observation
      // stays a fatal Left so it is not cached and the obscalc worker retries.
      private def acquisitionResult(
        oid:               Observation.Id,
        input:             ImagingInput,
        targets:           NonEmptyList[ItcInput.TargetDefinition],
        autoClassify:      Boolean,
        autoSignalToNoise: Boolean
      ): EitherT[F, OdbError, ItcAcquisition] =
        EitherT:
          safeAcquisitionCall(oid, input, targets, autoClassify, autoSignalToNoise).value.map:
            case Right((z, t))                  => ItcAcquisition.Available(z, t).asRight
            // Clearly label an ITC failure as an acquisition failure.
            case Left(e @ OdbError.ItcError(_)) => ItcAcquisition.Failed(s"Acquisition: ${e.detail.getOrElse("")}").asRight
            case Left(other)                    => other.asLeft

      private def toTargetResults(
        targets: NonEmptyList[ItcInput.TargetDefinition],
        results: NonEmptyList[ClientCalculationResult],
        signalToNoiseTargetId: Option[Target.Id] = none
      ): Either[OdbError, NonEmptyList[Zipper[ItcResult]]] =

        def convertErrors(
          itcErrors: NonEmptyChain[(lucuma.itc.Error, Int)]
        ): OdbError =
          Error.itcError:
            itcErrors.map { case (e, i) =>
              targets.get(i).map(_.targetId) -> e.message
            }.toNonEmptyList

        results.traverse: r =>
          r.targetTimes
           .partitionErrors
           .leftMap(convertErrors)
           .map: a =>
             val z = a.value.zipWithIndex.map { case (intTime, index) =>
               val t = targets.get(index).get
               // We keep the largest of the per-CCD peak pixel fluxes.  The ADU
               // maximum is taken over the per-CCD ADU values rather than
               // derived from the winning flux, since the gain differs per CCD.
               val peak = NonEmptyList.fromList(intTime.ccds).map: ccds =>
                 ItcPeakPixel(ccds.map(_.peakPixelFlux).maximum, ccds.map(_.adu).maximum)
               ItcResult(t.targetId, intTime.times.focus, intTime.signalToNoiseAt, peak)
             }
             // Pin the "selected" result to the user's signal-to-noise target,
             // if one is set and present; otherwise keep the automatic
             // (brightest) focus.
             signalToNoiseTargetId
               .flatMap(id => z.findFocus(_.targetId === id))
               .getOrElse(z)

      /**
       * A science result set keyed by something that varies per ITC call: the
       * filter for imaging modes, the central wavelength for GNIRS spectroscopy.
       * The results arrive as an ordered list, one per call.  The imaging modes
       * collapse it into a NonEmptyMap, since their keys are distinct by
       * construction; GNIRS spectroscopy keeps the order, because a central
       * wavelength may repeat and each occurrence is its own configuration.
       */
      sealed trait Keyed[A]:
        def pf: PartialFunction[InstrumentMode, A]
        def wrap(nel: NonEmptyList[(A, Zipper[ItcResult])]): ItcScience

      object Keyed:
        case object Flamingos2Imaging extends Keyed[Flamingos2Filter]:
          override def pf: PartialFunction[InstrumentMode, Flamingos2Filter] =
            case InstrumentMode.Flamingos2Imaging(filter = f) => f

          override def wrap(nel: NonEmptyList[(Flamingos2Filter, Zipper[ItcResult])]): ItcScience =
            ItcScience.Flamingos2Imaging(nel.toNem)

        case object GmosNorthImaging extends Keyed[GmosNorthFilter]:
          override def pf: PartialFunction[InstrumentMode, GmosNorthFilter] =
            case InstrumentMode.GmosNorthImaging(filter = f) => f

          override def wrap(nel: NonEmptyList[(GmosNorthFilter, Zipper[ItcResult])]): ItcScience =
            ItcScience.GmosNorthImaging(nel.toNem)

        case object GmosSouthImaging extends Keyed[GmosSouthFilter]:
          override def pf: PartialFunction[InstrumentMode, GmosSouthFilter] =
               case InstrumentMode.GmosSouthImaging(filter = f) => f

          override def wrap(nel: NonEmptyList[(GmosSouthFilter, Zipper[ItcResult])]): ItcScience =
            ItcScience.GmosSouthImaging(nel.toNem)

        case object GnirsImaging extends Keyed[GnirsFilter]:
          override def pf: PartialFunction[InstrumentMode, GnirsFilter] =
            case InstrumentMode.GnirsImaging(filter = f) => f

          override def wrap(nel: NonEmptyList[(GnirsFilter, Zipper[ItcResult])]): ItcScience =
            ItcScience.GnirsImaging(nel.toNem)

        case object GnirsSpectroscopy extends Keyed[Wavelength]:
          override def pf: PartialFunction[InstrumentMode, Wavelength] =
            case InstrumentMode.GnirsSpectroscopy(centralWavelength = w) => w

          override def wrap(nel: NonEmptyList[(Wavelength, Zipper[ItcResult])]): ItcScience =
            ItcScience.GnirsSpectroscopy(nel)

      private def callRemoteKeyedItc[A, I](
        oid:     Observation.Id,
        modes:   NonEmptyList[InstrumentMode],
        inputs:  NonEmptyList[I],
        targets: NonEmptyList[ItcInput.TargetDefinition],
        snTarget: Option[Target.Id],
        im:      Keyed[A],
        call:    I => F[ClientCalculationResult]
      ): EitherT[F, OdbError, ItcScience] =

        def extractKeys(
          remaining: List[InstrumentMode],
          keys:      List[A]
        ): Either[OdbError, NonEmptyList[A]] =
          remaining match
            case Nil    =>
              // remaining originally comes from a NonEmptyList
              NonEmptyList.fromListUnsafe(keys.reverse).asRight
            case h :: t =>
              if im.pf.isDefinedAt(h) then extractKeys(t, im.pf(h) :: keys)
              else OdbError.InvalidObservation(oid, s"Mixed instrument mode observations are not supported.".some).asLeft

        // One ITC call per key, in parallel.
        val clientCalculationResults: F[Either[OdbError, NonEmptyList[ClientCalculationResult]]] =
          inputs
            .parTraverse(call)
            .map(_.asRight)
            .handleErrorWith:
              case e: ResponseException[?] =>
                OdbError.ItcError(e.getMessage.some).asLeft.pure
              case t =>
                OdbError.RemoteServiceCallError(s"Error calling ITC service: ${t.getMessage}".some).asLeft.pure

        for
          fs <- EitherT.fromEither(extractKeys(modes.toList, Nil))
          cs <- EitherT(clientCalculationResults)
          ts <- EitherT.fromEither(toTargetResults(targets, cs, snTarget))
        yield im.wrap(fs.zip(ts))


      private def callRemoteItc(
        oid:   Observation.Id,
        input: ItcInput
      )(using NoTransaction[F]): F[Either[OdbError, Itc]] =

        def callSpectroscopy(si: SpectroscopyInput): EitherT[F, OdbError, ClientCalculationResult] =
          EitherT:
            client
              .spectroscopy(si, useCache = false)
              .map(_.asRight)
              .handleErrorWith:
                case e: ResponseException[?] =>
                  OdbError.ItcError(e.getMessage.some).asLeft.pure
                case t =>
                  OdbError.RemoteServiceCallError(s"Error calling ITC service: ${t.getMessage}".some).asLeft.pure

        // A placeholder result for GHOST, at least for now.
        //
        // * The ITC accepts the red and blue exposure time mode data, but
        //   only returns a single result set?  It isn't clear how to map this
        //   back onto the red and blue channels.
        //
        // * The ITC only handles Time And Count mode and we don't use the S/N
        //   value so we'll just short-circuit the call and make a fake result
        //   that has the time and count we need per channel.
        def ghost(
          ghost:   InstrumentMode.GhostSpectroscopy,
          targets: NonEmptyList[ItcInput.TargetDefinition]
        ): EitherT[F, OdbError, Itc] =
          def resultSet(d: ItcGhostDetector): Zipper[ItcResult] =
            Zipper.fromNel:
              targets.map: t =>
                val it = IntegrationTime(d.timeAndCount.time, d.timeAndCount.count)
                ItcResult(t.targetId, it, none, none)

          EitherT.pure:
            Itc(
              ItcAcquisition.NotApplicable,
              ItcScience.GhostIfu(
                resultSet(ghost.redDetector),
                resultSet(ghost.blueDetector)
              )
            )

        // Imaging modes have no acquisition ITC of their own (GNIRS folds one in
        // below), so their keyed science result is the whole thing.
        def imagingScience[A](
          oid: Observation.Id,
          im:  ItcInput.Imaging,
          k:   Keyed[A]
        ): EitherT[F, OdbError, Itc] =
          callRemoteKeyedItc(
            oid,
            im.science.map(_.mode),
            im.scienceInput,
            im.targets,
            im.signalToNoiseTargetId,
            k,
            client.imaging(_, useCache = false)
          ).map(Itc(ItcAcquisition.NotApplicable, _))

        def imaging(im: ItcInput.Imaging): EitherT[F, OdbError, Itc] =
          val science: EitherT[F, OdbError, Itc] =
            im.science.head.mode match
              case InstrumentMode.Flamingos2Imaging(_, _, _, _) =>
                imagingScience(oid, im, Keyed.Flamingos2Imaging)

              case InstrumentMode.GmosNorthImaging(_, _, _, _) =>
                imagingScience(oid, im, Keyed.GmosNorthImaging)

              case InstrumentMode.GmosSouthImaging(_, _, _, _) =>
                imagingScience(oid, im, Keyed.GmosSouthImaging)

              case InstrumentMode.GnirsImaging(filter = _) =>
                imagingScience(oid, im, Keyed.GnirsImaging)

              case m                                     =>
                EitherT.leftT:
                  OdbError.InvalidObservation(oid, s"Imaging ITC lookup is not supported for ${m.displayName}.".some)

          // GNIRS imaging has its own acquisition sequence, sized by a dedicated ITC pass;
          // other imaging modes have none (`acquisitionInput` is empty for them).
          im.acquisitionInput match
            case None        => science
            case Some(input) =>
              for
                sci <- science
                acq <- acquisitionResult(oid, input, im.acquisitionTargets, im.acqAutoClassify, im.gnirsAcqAutoSignalToNoise)
              yield sci.copy(acquisition = acq)

        def spectroscopy(sp: ItcInput.Spectroscopy): EitherT[F, OdbError, Itc] =
          for
            cr  <- callSpectroscopy(sp.scienceInput)
            sci <- EitherT.fromEither(toTargetResults(sp.targets, NonEmptyList.one(cr), sp.signalToNoiseTargetId).map(_.head))
            acq <- acquisitionResult(oid, sp.acquisitionInput, sp.acquisitionTargets, sp.acqAutoClassify, sp.gnirsAcqAutoSignalToNoise)
          yield Itc(acq, ItcScience.Spectroscopy(sci))

        // GNIRS spectroscopy: one science call per central wavelength, plus the
        // usual single acquisition pass (including the two-pass auto-classify).
        def gnirsSpectroscopy(sp: ItcInput.GnirsSpectroscopy): EitherT[F, OdbError, Itc] =
          for
            sci <- callRemoteKeyedItc[Wavelength, SpectroscopyInput](
                     oid,
                     sp.science.map(_.mode),
                     sp.scienceInput,
                     sp.targets,
                     sp.signalToNoiseTargetId,
                     Keyed.GnirsSpectroscopy,
                     client.spectroscopy(_, useCache = false)
                   )
            acq <- acquisitionResult(oid, sp.acquisitionInput, sp.acquisitionTargets, sp.acqAutoClassify, sp.gnirsAcqAutoSignalToNoise)
          yield Itc(acq, sci)

        // Modes with no acquisition sequence: the science call is the whole result.
        def scienceOnlySpectroscopy(sp: ItcInput.ScienceOnlySpectroscopy): EitherT[F, OdbError, Itc] =
          for
            cr  <- callSpectroscopy(sp.scienceInput)
            sci <- EitherT.fromEither(toTargetResults(sp.targets, NonEmptyList.one(cr), sp.signalToNoiseTargetId).map(_.head))
          yield Itc(ItcAcquisition.NotApplicable, ItcScience.Spectroscopy(sci))

        (input match
          case im @ ItcInput.Imaging(science = _) =>
            imaging(im)
          case sp @ ItcInput.Spectroscopy(science = _) =>
            spectroscopy(sp)
          case sp @ ItcInput.GnirsSpectroscopy(science = _) =>
            gnirsSpectroscopy(sp)
          case sp @ ItcInput.ScienceOnlySpectroscopy(SpectroscopyParameters(_, gh @ InstrumentMode.GhostSpectroscopy(_, _, _, _)), targets, _) =>
            ghost(gh, targets)
          case sp @ ItcInput.ScienceOnlySpectroscopy(SpectroscopyParameters(_, InstrumentMode.Igrins2Spectroscopy(_, _)), _, _) =>
            scienceOnlySpectroscopy(sp)
          case sp @ ItcInput.ScienceOnlySpectroscopy(SpectroscopyParameters(_, _: InstrumentMode.Flamingos2Spectroscopy), _, _) =>
            scienceOnlySpectroscopy(sp)
          case sp @ ItcInput.ScienceOnlySpectroscopy(SpectroscopyParameters(_, _: InstrumentMode.GmosNorthSpectroscopy), _, _) =>
            scienceOnlySpectroscopy(sp)
          case sp @ ItcInput.ScienceOnlySpectroscopy(SpectroscopyParameters(_, _: InstrumentMode.GmosSouthSpectroscopy), _, _) =>
            scienceOnlySpectroscopy(sp)
          case _ =>
            EitherT.leftT(OdbError.InvalidObservation(oid, s"Unrecognized ItcInput: $input".some))
        ).value

      private def insertOrUpdate(
        pid:     Program.Id,
        oid:     Observation.Id,
        input:   ItcInput,
        results: Itc
      )(using Transaction[F]): F[Unit] =
        session.execute(Statements.InsertOrUpdateItcResult)(pid, oid, inputHash(input), altairHash(input), results)
          .void
          .recoverWith {
            case SqlState.ForeignKeyViolation(_) =>
              L.info(s"Failed to insert or update ITC result for program $pid, observation $oid. Probably due to a deleted calibration observation.")
          } *> updateDerivedAcquisitionSignalToNoise(oid, input, results.acquisition)

      /**
       * Publishes the GNIRS acquisition signal-to-noise that follows from the brightness
       * classification the ITC just computed.
       *
       * This runs in the same transaction as the ITC result, so the stored acquisition
       * exposure time mode and the sequence sized from it can never disagree.  The write
       * only touches a *derived* row, so a value the user set is never overwritten, and it
       * is skipped when the value is unchanged -- which matters, because
       * t_exposure_time_mode carries both an observation-edit notify trigger and
       * etm_obscalc_invalidate_trigger.  A changed classification therefore costs exactly
       * one extra obscalc round: the next pass finds the ITC result cached (the derived S/N
       * is deliberately absent from the input hash -- see
       * AcquisitionConfig.itcExposureTimeMode), derives the same value, writes nothing, and
       * settles.
       */
      private def updateDerivedAcquisitionSignalToNoise(
        oid:         Observation.Id,
        input:       ItcInput,
        acquisition: ItcAcquisition
      )(using Transaction[F]): F[Unit] =
        val auto: Boolean =
          input match
            case i: ItcInput.Imaging                 => i.gnirsAcqAutoSignalToNoise
            case i: ItcInput.Spectroscopy            => i.gnirsAcqAutoSignalToNoise
            case i: ItcInput.GnirsSpectroscopy       => i.gnirsAcqAutoSignalToNoise
            case _: ItcInput.ScienceOnlySpectroscopy => false

        val acqType: Option[GnirsAcquisitionType] =
          acquisition match
            case ItcAcquisition.Available(_, t) => t.flatMap(_.gnirs)
            case _                              => none

        acqType
          .filter(_ => auto)
          .fold(F.unit): t =>
            exposureTimeModeService.updateDerivedSignalToNoise(
              List(oid),
              ExposureTimeModeRole.Acquisition,
              gnirs.acquisitionSignalToNoise(t)
            )

      override def freeze(
        oid:    Observation.Id,
        input:  ItcInput,
        result: Itc
      )(using Transaction[F]): F[Unit] =
        session.execute(Statements.FreezeItcResult)(oid, inputHash(input), altairHash(input), result)
          .void
          .recoverWith:
            case SqlState.ForeignKeyViolation(_) =>
              L.info(s"Failed to freeze ITC result for observation $oid. Probably due to a deleted observation.")
          // Pin the derived acquisition S/N to the frozen classification, so the published
          // value and the sequence being executed agree from here on.
          *> updateDerivedAcquisitionSignalToNoise(oid, input, result.acquisition)

      override def callRemoteAcquisition(
        oid:    Observation.Id,
        params: GeneratorParams
      )(using NoTransaction[F]): F[Either[OdbError, ItcAcquisition]] =
        val NotApplicable: EitherT[F, OdbError, ItcAcquisition] =
          EitherT.pure(ItcAcquisition.NotApplicable: ItcAcquisition)

        val acquisition: EitherT[F, OdbError, ItcAcquisition] =
          params.itcInput match
          case ItcInputDerivation.Ready(input)  =>
            input match
              case sp @ ItcInput.Spectroscopy(science = _)       =>
                safeAcquisitionCall(oid, sp.acquisitionInput, sp.acquisitionTargets, sp.acqAutoClassify, sp.gnirsAcqAutoSignalToNoise)
                  .map((z, t) => ItcAcquisition.Available(z, t): ItcAcquisition)

              // GNIRS spectroscopy has a single acquisition pass regardless of how
              // many central wavelengths the science side has.
              case sp @ ItcInput.GnirsSpectroscopy(science = _)  =>
                safeAcquisitionCall(oid, sp.acquisitionInput, sp.acquisitionTargets, sp.acqAutoClassify, sp.gnirsAcqAutoSignalToNoise)
                  .map((z, t) => ItcAcquisition.Available(z, t): ItcAcquisition)

              // GNIRS imaging has an acquisition sequence; other imaging modes don't
              // (`acquisitionInput` is empty for them).
              case im @ ItcInput.Imaging(science = _)            =>
                im.acquisitionInput match
                  case None        => NotApplicable
                  case Some(input) =>
                    safeAcquisitionCall(oid, input, im.acquisitionTargets, im.acqAutoClassify, im.gnirsAcqAutoSignalToNoise)
                      .map((z, t) => ItcAcquisition.Available(z, t): ItcAcquisition)

              // GHOST and IGRINS-2 spectroscopy have no acquisition sequence.
              case ItcInput.ScienceOnlySpectroscopy(science = _) =>
                NotApplicable

          // Incomplete parameters mean the acquisition ITC cannot be derived at
          // all: report that here rather than leaving it for a caller to notice.
          case ItcInputDerivation.Incomplete(m) =>
            EitherT.leftT:
              Error.invalidObservation(oid, GeneratorParamsService.Error.MissingData(m))

          // No ITC at all (exchange / visitor): there is no acquisition sequence.
          case ItcInputDerivation.NotApplicable =>
            NotApplicable

        acquisition.value

      override def updateAcquisition(
        oid:         Observation.Id,
        input:       ItcInput,
        acquisition: ItcAcquisition
      )(using Transaction[F]): F[Unit] =
        session.execute(Statements.UpdateItcAcquisition)(oid, acquisition)
          .void
          .recoverWith:
            case SqlState.ForeignKeyViolation(_) =>
              L.info(s"Failed to update ITC acquisition for observation $oid. Probably due to a deleted observation.")
          *> updateDerivedAcquisitionSignalToNoise(oid, input, acquisition)

      private def insertOrUpdateFailure(
        pid:   Program.Id,
        oid:   Observation.Id,
        input: ItcInput,
        error: OdbError.ItcError
      ): F[Unit] =
        val msg = error.detail.getOrElse("")
        session.execute(Statements.InsertOrUpdateItcFailure)(pid, oid, inputHash(input), altairHash(input), msg)
          .void
          .recoverWith:
            case SqlState.ForeignKeyViolation(_) =>
              L.info(s"Failed to insert or update ITC failure for program $pid, observation $oid. Probably due to a deleted calibration observation.")
    }

  object Statements {
    import lucuma.odb.json.itc.given
    import lucuma.odb.json.time.transport.given
    import lucuma.odb.json.wavelength.transport.given

    private val science: Codec[ItcScience] =
      jsonb.eimap(
        _.as[ItcScience].leftMap(f => s"Could not decode ITC science results: ${f.message}")
      )(_.asJson)

    private val acquisition: Codec[ItcAcquisition.Available] =
      jsonb.eimap(
        _.as[ItcAcquisition.Available].leftMap(f => s"Could not decode ITC acquisition results: ${f.message}")
      )(_.asJson)

    val UpdateItcVersion: Command[(
      Option[String],
      Option[String]
    )] =
      sql"""
        UPDATE t_itc_version
           SET c_version = ${text.opt},
               c_data    = ${text.opt}
      """.command

    val SelectOneCachedResult: Query[(
      Program.Id,
      Observation.Id,
    ), (Md5Hash, Option[Md5Hash], Option[ItcScience], Option[String], Option[ItcAcquisition.Available], Option[String], Boolean)] =
      sql"""
        SELECT
          c_hash,
          c_altair_hash,
          c_science_results,
          c_science_error,
          c_acquisition_results,
          c_acquisition_error,
          c_is_frozen
        FROM t_itc_result
        WHERE c_program_id     = $program_id     AND
              c_observation_id = $observation_id
      """.query(md5_hash *: md5_hash.opt *: science.opt *: text.opt *: acquisition.opt *: text.opt *: bool)

    val SelectStoredScienceResult: Query[(
      Program.Id,
      Observation.Id,
    ), Option[ItcScience]] =
      sql"""
        SELECT
          c_science_results
        FROM t_itc_result
        WHERE c_program_id     = $program_id     AND
              c_observation_id = $observation_id
      """.query(science.opt)

    val SelectFrozenResult: Query[(
      Program.Id,
      Observation.Id,
    ), (ItcScience, Option[ItcAcquisition.Available], Option[String])] =
      sql"""
        SELECT
          c_science_results,
          c_acquisition_results,
          c_acquisition_error
        FROM t_itc_result
        WHERE c_program_id      = $program_id     AND
              c_observation_id  = $observation_id AND
              c_is_frozen                         AND
              c_science_results IS NOT NULL
      """.query(science *: acquisition.opt *: text.opt)

    // Science observations in the program with no stored ITC result at all --
    // neither a success nor a cached failure.  A stale hash is not interesting
    // here: `lookup` re-derives such a result on demand anyway.
    val SelectUncachedObservations: Query[Program.Id, Observation.Id] =
      sql"""
        SELECT o.c_observation_id
        FROM t_observation o
        WHERE o.c_program_id       = $program_id AND
              o.c_existence        = 'present'   AND
              o.c_calibration_role IS NULL       AND
              NOT EXISTS (
                SELECT 1
                FROM t_itc_result r
                WHERE r.c_program_id     = o.c_program_id AND
                      r.c_observation_id = o.c_observation_id
              )
      """.query(observation_id)

    val SelectAllItcResults: Query[Program.Id, (Observation.Id, Md5Hash, ItcScience, Option[ItcAcquisition.Available], Option[String], Boolean)] =
      sql"""
        SELECT
          c_observation_id,
          c_hash,
          c_science_results,
          c_acquisition_results,
          c_acquisition_error,
          c_is_frozen
        FROM t_itc_result
        WHERE c_program_id      = $program_id AND
              c_science_results IS NOT NULL
      """.query(observation_id *: md5_hash *: science *: acquisition.opt *: text.opt *: bool)

    // The observations with any stored row: a success or a cached failure,
    // current or stale.
    def selectStoredObservations[A <: NonEmptyList[Observation.Id]](enc: skunk.Encoder[A]): Query[A, Observation.Id] =
      sql"""
        SELECT c_observation_id
        FROM t_itc_result
        WHERE c_observation_id IN ($enc)
      """.query(observation_id)

    def selectAllItcResults[A <: NonEmptyList[Observation.Id]](enc: skunk.Encoder[A]): Query[A, (Observation.Id, Md5Hash, ItcScience, Option[ItcAcquisition.Available], Option[String], Boolean)] =
      sql"""
        SELECT
          c_observation_id,
          c_hash,
          c_science_results,
          c_acquisition_results,
          c_acquisition_error,
          c_is_frozen
        FROM t_itc_result
        WHERE c_observation_id  IN ($enc) AND
              c_science_results IS NOT NULL
      """.query(observation_id *: md5_hash *: science *: acquisition.opt *: text.opt *: bool)

    val InsertOrUpdateItcResult: Command[(
      Program.Id,
      Observation.Id,
      Md5Hash,
      Option[Md5Hash],
      Itc
    )] =
      sql"""
        INSERT INTO t_itc_result (
          c_program_id,
          c_observation_id,
          c_hash,
          c_altair_hash,
          c_science_results,
          c_acquisition_results,
          c_acquisition_error
        ) VALUES (
          $program_id,
          $observation_id,
          $md5_hash,
          ${md5_hash.opt},
          $science,
          ${acquisition.opt},
          ${text.opt}
        )
        ON CONFLICT ON CONSTRAINT t_itc_result_pkey DO UPDATE
          SET c_hash                = EXCLUDED.c_hash,
              c_altair_hash         = EXCLUDED.c_altair_hash,
              c_science_results     = EXCLUDED.c_science_results,
              c_science_error       = NULL,
              c_acquisition_results = EXCLUDED.c_acquisition_results,
              c_acquisition_error   = EXCLUDED.c_acquisition_error
          WHERE NOT t_itc_result.c_is_frozen
      """.command
        .contramap { case (pid, oid, h, altairHash, itc) =>
          val (acqResults, acqError) = splitAcquisition(itc.acquisition)
          (pid, oid, h, altairHash, itc.science, acqResults, acqError)
        }

    // Promotes an observation's ITC result to frozen/authoritative.  Derives the
    // program id from t_observation (per the mode-table convention).  The first
    // frozen value wins: the WHERE guard on the conflict clause prevents a later
    // call from overwriting an already-frozen row.
    val FreezeItcResult: Command[(
      Observation.Id,
      Md5Hash,
      Option[Md5Hash],
      Itc
    )] =
      sql"""
        INSERT INTO t_itc_result (
          c_program_id,
          c_observation_id,
          c_hash,
          c_altair_hash,
          c_science_results,
          c_acquisition_results,
          c_acquisition_error,
          c_is_frozen
        )
        SELECT
          o.c_program_id,
          $observation_id,
          $md5_hash,
          ${md5_hash.opt},
          $science,
          ${acquisition.opt},
          ${text.opt},
          true
        FROM t_observation o
        WHERE o.c_observation_id = $observation_id
        ON CONFLICT ON CONSTRAINT t_itc_result_pkey DO UPDATE
          SET c_hash                = EXCLUDED.c_hash,
              c_altair_hash         = EXCLUDED.c_altair_hash,
              c_science_results     = EXCLUDED.c_science_results,
              c_science_error       = NULL,
              c_acquisition_results = EXCLUDED.c_acquisition_results,
              c_acquisition_error   = EXCLUDED.c_acquisition_error,
              c_is_frozen           = true
          WHERE NOT t_itc_result.c_is_frozen
      """.command
        .contramap { case (oid, h, altairHash, itc) =>
          val (acqResults, acqError) = splitAcquisition(itc.acquisition)
          (oid, h, altairHash, itc.science, acqResults, acqError, oid)
        }

    val InsertOrUpdateItcFailure: Command[(
      Program.Id,
      Observation.Id,
      Md5Hash,
      Option[Md5Hash],
      String
    )] =
      sql"""
        INSERT INTO t_itc_result (
          c_program_id,
          c_observation_id,
          c_hash,
          c_altair_hash,
          c_science_error
        ) VALUES (
          $program_id,
          $observation_id,
          $md5_hash,
          ${md5_hash.opt},
          $text
        )
        ON CONFLICT ON CONSTRAINT t_itc_result_pkey DO UPDATE
          SET c_hash                = EXCLUDED.c_hash,
              c_altair_hash         = EXCLUDED.c_altair_hash,
              c_science_results     = NULL,
              c_science_error       = EXCLUDED.c_science_error,
              c_acquisition_results = NULL,
              c_acquisition_error   = NULL
          WHERE NOT t_itc_result.c_is_frozen
      """.command

    // Overwrites only the acquisition columns, leaving science and the frozen
    // flag untouched — deliberately not guarded by NOT c_is_frozen, since
    // resetAcquisition updates the acquisition of a frozen (executing) row.
    val UpdateItcAcquisition: Command[(
      Observation.Id,
      ItcAcquisition
    )] =
      sql"""
        UPDATE t_itc_result
           SET c_acquisition_results = ${acquisition.opt},
               c_acquisition_error   = ${text.opt}
         WHERE c_observation_id = $observation_id
      """.command
        .contramap { case (oid, acq) =>
          val (acqResults, acqError) = splitAcquisition(acq)
          (acqResults, acqError, oid)
        }

  }

}
