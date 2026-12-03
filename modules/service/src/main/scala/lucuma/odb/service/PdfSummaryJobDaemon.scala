// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.effect.Async
import cats.effect.Resource
import cats.effect.std.Queue
import cats.effect.syntax.all.*
import cats.syntax.all.*
import fs2.Stream
import fs2.io.file.Files
import lucuma.odb.service.Services.Syntax.*
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.syntax.*
import org.typelevel.otel4s.trace.Tracer
import skunk.Session
import skunk.syntax.all.*

import scala.concurrent.duration.*

/**
 * Drives proposal-summary PDF jobs end to end: takes pending jobs one at a
 * time, renders each with pyexplore, uploads the PDF and records the
 * attachment, or records the failure.
 *
 * The `services` must carry a GraphQL mapping (see `OdbMapping.forObscalc`):
 * building the payload runs a GraphQL query through it.
 */
object PdfSummaryJobDaemon:

  val Channel = ident"ch_summary_job"

  val WaitToRestart = 5.seconds

  // The LISTEN session `run` pins for the life of the process.
  val ReservedSessions: Int = 1

  def run[F[_]: {Async, Files, LoggerFactory as LF, Tracer as T}](
    pollPeriod: FiniteDuration,
    session:    Resource[F, Session[F]],
    services:   Resource[F, Services[F]],
    renderer:   PdfRenderer[F],
    heartbeat:  F[Unit],
    keepFiles:  Boolean = false
  ): Resource[F, Unit] =
    given L: Logger[F] = LF.getLoggerFromName("pdf-summary-jobs")

    // Debugging only: nothing cleans up kept files.
    val workspace: Resource[F, fs2.io.file.Path] =
      if keepFiles then
        Resource.eval(Files[F].createTempDirectory)
          .evalTap(d => info"Keeping the rendered PDF in $d")
      else Files[F].tempDirectory

    def logged(what: String)(fa: F[Unit]): F[Unit] =
      fa.handleErrorWith(e => L.error(e)(s"PDF summary job daemon: $what failed"))

    def next: F[Option[PdfSummaryJobService.Prepared]] =
      services.useNonTransactionally:
        requireServiceAccessOrThrow:
          pdfSummaryJobService.next

    def fail(prepared: PdfSummaryJobService.Prepared, err: PdfRenderer.Error): F[Unit] =
      services.useTransactionally:
        requireServiceAccessOrThrow:
          pdfSummaryJobService.fail(prepared.job, err.message, err.permanent)
      *> warn"Summary job ${prepared.job.id} failed (permanent: ${err.permanent}): ${err.message}"

    // A render cut short by shutdown is not a failure: hand the job back now
    // rather than leaving it `rendering` until the stale sweep.
    def release(prepared: PdfSummaryJobService.Prepared): F[Unit] =
      services.useTransactionally:
        requireServiceAccessOrThrow:
          pdfSummaryJobService.release(prepared.job)
      *> info"Summary job ${prepared.job.id}: render interrupted, back to pending"

    def upload(prepared: PdfSummaryJobService.Prepared, out: fs2.io.file.Path): F[Unit] =
      Files[F].size(out).flatMap: bytes =>
        info"Summary job ${prepared.job.id}: uploading ${prepared.fileName} ($bytes bytes) to s3 ${prepared.remotePath}" *>
          services.useNonTransactionally:
            requireServiceAccessOrThrow:
              pdfSummaryJobService.finalize(prepared, Files[F].readAll(out))
          *> info"Summary job ${prepared.job.id} done: uploaded to s3 ${prepared.remotePath}, attachment recorded"

    // Render outside any transaction or pooled session: it takes minutes.
    def render(prepared: PdfSummaryJobService.Prepared): F[Unit] =
      workspace.use: dir =>
        val out = dir / prepared.fileName.value
        renderer.render(prepared.payload, prepared.job.style, out).flatMap:
          case Left(err)  => err.asLeft.pure[F]
          case Right(()) => upload(prepared, out).as(().asRight)
      .handleError(e => PdfRenderer.Error(s"${e.getClass.getSimpleName}: ${e.getMessage}", permanent = false).asLeft)
      .flatMap:
        case Left(err) => fail(prepared, err)
        case Right(()) => ().pure[F]

    def renderOne(prepared: PdfSummaryJobService.Prepared): F[Unit] =
      logged(s"rendering job ${prepared.job.id}"):
        T.rootSpan("pdf-summary-job.render").surround:
          info"Summary job ${prepared.job.id}: rendering (attempt ${prepared.job.attempts})" *>
            render(prepared)

    // Claiming is uncancelable so that a shutdown can never land between the
    // claim and the release handler, which would strand the job in `rendering`.
    def takeOne: F[Boolean] =
      Async[F].uncancelable: poll =>
        next.flatMap:
          case None           => false.pure[F]
          case Some(prepared) =>
            poll(renderOne(prepared))
              .onCancel(logged(s"releasing job ${prepared.job.id}")(release(prepared)))
              .as(true)

    // Takes jobs until nothing is waiting. A failure to take one ends the
    // drain; the next notification or poll starts another.
    def drain: F[Unit] =
      logged("draining pending jobs"):
        takeOne.ifM(drain, ().pure[F])

    val daemon: F[Unit] =
      for
        // A one-slot queue coalesces wake-ups so a single drain runs at a time.
        wake <- Queue.bounded[F, Unit](1)
        _    <- wake.offer(())
        events = Stream.resource(session).flatMap(_.channel(Channel).listen(1024)).evalMap(_ => wake.tryOffer(()).void)
        polls  = Stream.awakeEvery(pollPeriod).evalMap(_ => heartbeat *> wake.tryOffer(()).void)
        drains = Stream.repeatEval(wake.take *> drain)
        _    <- info"PDF summary job daemon: listening on $Channel, polling every $pollPeriod"
        // The LISTEN session dies with the database connection; restart the
        // whole thing rather than sit there deaf until the next deploy.
        _    <- Stream(events, polls, drains).parJoinUnbounded
                  .attempts(Stream.constant(WaitToRestart))
                  .evalTap:
                    case Left(e)  => Logger[F].error(e)(s"PDF summary job daemon crashed, restarting in $WaitToRestart")
                    case Right(_) => ().pure[F]
                  .compile.drain
      yield ()

    daemon.background.void
