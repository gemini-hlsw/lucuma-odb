// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.sso.service

import cats.effect.*
import cats.effect.syntax.all.*
import cats.syntax.all.*
import fs2.Stream
import fs2.concurrent.Topic
import org.typelevel.log4cats.Logger
import skunk.Session
import skunk.implicits.*

import scala.concurrent.duration.*

/**
 * The ids of the API keys that the database reports on channel `lucuma_api_key_deleted`, which the
 * trigger of V004 notifies for every deleted key, whatever deleted it. One session listens for the
 * life of the hub and publishes to every subscriber, so a subscriber that leaves does not stop the
 * others, as an `UNLISTEN` on a shared session would.
 */
trait ApiKeyRevocationHub[F[_]]:

  /**
   * A stream of the hex ids of the keys revoked after the resource is acquired. Revocations while
   * the hub reconnects to the database are lost. A subscriber that does not read its stream for
   * `MaxQueued` revocations delays every other one.
   */
  def subscribe: Resource[F, Stream[F, String]]

object ApiKeyRevocationHub:

  /** The most revocations that wait for a subscriber, or for the hub to read them from the database. */
  val MaxQueued: Int = 1024

  /**
   * A hub that listens on a session from `pool`, and listens again after `retryDelay` when the
   * session fails. The resource is acquired once the first LISTEN is in place, so no revocation
   * after that is missed. If the first attempt to listen fails, acquiring the resource fails.
   */
  def apply[F[_]: Temporal: Logger](
    pool:       Resource[F, Session[F]],
    retryDelay: FiniteDuration = 5.seconds
  ): Resource[F, ApiKeyRevocationHub[F]] =

    // `listening` holds the outcome of the first attempt to listen: `Right` once the LISTEN is in
    // place, or the error that stopped it. Completing it again has no effect.
    def listen(listening: Deferred[F, Either[Throwable, Unit]]): Stream[F, String] =
      for
        s  <- Stream.resource(pool)
        ns <- Stream.resource(s.channel(ident"lucuma_api_key_deleted").listenR(MaxQueued))
        _  <- Stream.eval(listening.complete(Right(())))
        n  <- ns
      yield n.value

    def listenForever(listening: Deferred[F, Either[Throwable, Unit]]): Stream[F, String] =
      val attempt: Stream[F, String] =
        listen(listening).handleErrorWith: e =>
          Stream.exec(listening.complete(Left(e)).void >> Logger[F].warn(e)("Lost the API key revocation channel."))
      (attempt ++ Stream.sleep_[F](retryDelay)).repeat

    for
      topic     <- Resource.eval(Topic[F, String])
      listening <- Resource.eval(Deferred[F, Either[Throwable, Unit]])
      // `publish1`, not `publish`, which closes the topic when its stream ends.
      _         <- listenForever(listening).evalMap(topic.publish1).compile.drain.background
      _         <- Resource.eval(listening.get.rethrow)
    yield new ApiKeyRevocationHub[F]:
      def subscribe: Resource[F, Stream[F, String]] =
        topic.subscribeAwait(MaxQueued)
