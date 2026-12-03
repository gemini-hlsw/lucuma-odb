// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.sso.service

import cats.effect.*
import cats.effect.std.Queue
import cats.syntax.all.*
import eu.timepit.refined.numeric.Positive
import lucuma.core.model.ServiceUser
import lucuma.core.model.StandardUser
import lucuma.core.model.User
import lucuma.core.refined.auto.*
import lucuma.sso.client.ApiKey
import lucuma.sso.client.SsoClient
import lucuma.sso.service.database.Database
import lucuma.sso.service.database.RoleRequest
import lucuma.sso.service.simulator.OrcidSimulator
import org.http4s.*
import org.http4s.client.Client
import org.http4s.dsl.io.*
import org.http4s.headers.*
import skunk.implicits.*

import scala.concurrent.duration.*

class ApiKeyRevocationSuite extends SsoSuite with Fixture {
  inline given Predicate[Long, Positive] with
    transparent inline def isValid(inline t: Long): Boolean = t > 0

  val Stage1: Uri = (SsoRoot / "auth" / "v1" / "stage1").withQueryParam("state", ExploreRoot)

  def bearer(token: String): Authorization =
    Authorization(Credentials.Token(AuthScheme.Bearer, token))

  def serviceJwt(writer: SsoJwtWriter[IO]): IO[String] =
    writer.newJwt(ServiceUser(User.Id(1L.refined), "test-service"))

  def loginAsBob(sso: Client[IO], sim: OrcidSimulator[IO], db: Resource[IO, Database[IO]]): IO[StandardUser] =
    for
      redir  <- sso.get(Stage1)(_.headers.get[Location].map(_.uri).get.pure[IO])
      stage2 <- sim.authenticate(redir, Bob, None)
      token  <- sso.get(stage2)(CookieReader[IO].getSessionToken)
      user   <- db.use(_.getStandardUserFromToken(token))
    yield user

  // Nothing in the service changes `user_enabled`; staff do it in SQL.
  def disable(id: User.Id): IO[Unit] =
    FMain.databasePoolResource[IO](SsoSimulator.config.database).flatten.use: session =>
      session
        .prepareR(sql"UPDATE lucuma_user SET user_enabled = false WHERE user_id = ${Database.user_id}".command)
        .use(_.execute(id))
        .void

  // A hub with a pool of its own.
  def hub: Resource[IO, ApiKeyRevocationHub[IO]] =
    hub(ApiKeyRevocationHub.MaxQueued)

  def hub(maxQueued: Int): Resource[IO, ApiKeyRevocationHub[IO]] =
    FMain.databasePoolResource[IO](SsoSimulator.config.database).flatMap(ApiKeyRevocationHub(_, maxQueued = maxQueued))

  // Subscribes to `hub`, then collects the revocations in the background for the life of the
  // resource. The subscription is in place before the resource is acquired, so none is missed.
  def collect(hub: ApiKeyRevocationHub[IO]): Resource[IO, Queue[IO, String]] =
    for
      s <- hub.subscribe
      q <- Resource.eval(Queue.unbounded[IO, String])
      _ <- s.evalMap(q.offer).compile.drain.background
    yield q

  def next[A](q: Queue[IO, A]): IO[A] =
    q.take.timeout(10.seconds)

  def hex(key: ApiKey): String =
    ApiKey.Id.fromString.reverseGet(key.id)

  test("The hub reports each key that SSO deletes, whatever deleted it.") {
    SsoSimulator[IO].use { case (db, sim, sso, _, _) =>
      hub.use: hub =>
        for
          bob    <- loginAsBob(sso, sim, db)
          staff  <- db.use(_.canonicalizeRole(bob, RoleRequest.Staff))
          k1     <- db.use(_.createApiKey(bob.role.id))
          k2     <- db.use(_.createApiKey(staff))
          k3     <- db.use(_.createApiKey(bob.role.id))
          events <- collect(hub).use: q =>
                      for
                        _  <- db.use(_.deleteApiKey(k1.id, Some(bob.id)))
                        e1 <- next(q)
                        _  <- db.use(_.deleteRole(staff))
                        e2 <- next(q)
                        _  <- disable(bob.id)
                        e3 <- next(q)
                      yield List(e1, e2, e3)
        yield assertEquals(events, List(k1, k2, k3).map(hex))
    }
  }

  test("A subscriber that leaves does not stop the revocations of another.") {
    SsoSimulator[IO].use { case (db, sim, sso, _, _) =>
      hub.use: hub =>
        for
          bob   <- loginAsBob(sso, sim, db)
          k1    <- db.use(_.createApiKey(bob.role.id))
          k2    <- db.use(_.createApiKey(bob.role.id))
          event <- collect(hub).use: q =>
                     for
                       // A second subscriber sees one revocation and leaves.
                       _ <- hub.subscribe.use: s =>
                              db.use(_.deleteApiKey(k1.id, Some(bob.id))) >> s.take(1).compile.drain
                       _ <- next(q)
                       _ <- db.use(_.deleteApiKey(k2.id, Some(bob.id)))
                       e <- next(q)
                     yield e
        yield assertEquals(event, hex(k2))
    }
  }

  test("A subscriber that does not read does not stop the revocations of another.") {
    SsoSimulator[IO].use { case (db, sim, sso, _, _) =>
      hub(maxQueued = 2).use: hub =>
        for
          bob    <- loginAsBob(sso, sim, db)
          keys   <- db.use(d => List.fill(4)(d.createApiKey(bob.role.id)).sequence)
          // The first subscriber never reads, so it falls behind after two revocations.
          events <- (hub.subscribe, collect(hub)).tupled.use: (_, q) =>
                      keys.traverse: k =>
                        db.use(_.deleteApiKey(k.id, Some(bob.id))) >> next(q)
        yield assertEquals(events, keys.map(hex))
    }
  }

  test("The hub fails to start, rather than waiting forever, if it cannot listen at first.") {
    val boom = new RuntimeException("No session for you.")
    ApiKeyRevocationHub[IO](Resource.raiseError[IO, skunk.Session[IO], Throwable](boom))
      .use_
      .timeout(10.seconds)
      .attempt
      .assertEquals(Left(boom))
  }

  // An API server that answers with the name of the user.
  def echoName(ssoClient: SsoClient[IO, SsoClient.UserInfo], key: ApiKey): IO[Status] =
    Client
      .fromHttpApp(
        HttpRoutes
          .of[IO] { case r@(GET -> Root / "echo-name") => ssoClient.map(_.user).require(r)(u => Ok(u.displayName)) }
          .orNotFound
      )
      .status(Request[IO](uri = Uri.unsafeFromString("http://whatever.com/echo-name"), headers = Headers(bearer(ApiKey.fromString.reverseGet(key)))))

  test("A client keeps a deleted key in its cache until maxAge.") {
    SsoSimulator[IO].use { case (db, sim, sso, reader, writer) =>
      for
        bob     <- loginAsBob(sso, sim, db)
        key     <- db.use(_.createApiKey(bob.role.id))
        jwt     <- serviceJwt(writer)
        cached  <- SsoClient.initial[IO](sso, SsoRoot, reader, jwt)
        brief   <- SsoClient.initial[IO](sso, SsoRoot, reader, jwt, maxAge = 1.milli)
        before  <- (echoName(cached, key), echoName(brief, key)).tupled
        _       <- db.use(_.deleteApiKey(key.id, Some(bob.id)))
        _       <- IO.sleep(10.millis)
        after   <- (echoName(cached, key), echoName(brief, key)).tupled
      yield
        assertEquals(before, (Status.Ok, Status.Ok))
        // The default maxAge keeps the key; a short one sends the client back to SSO, which refuses it.
        assertEquals(after, (Status.Ok, Status.Forbidden))
    }
  }

}
