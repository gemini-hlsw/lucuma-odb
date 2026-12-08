// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.sso.service

import cats.effect.*
import cats.syntax.all.*
import lucuma.core.model.*
import lucuma.sso.service.database.RoleRequest
import org.http4s.Headers
import org.http4s.Method
import org.http4s.Request
import org.http4s.RequestCookie
import org.http4s.Status
import org.http4s.headers.Cookie
import org.http4s.headers.Location

class SetRoleSuite extends SsoSuite with Fixture {

  def setRole(rid: StandardRole.Id) =
    (SsoRoot / "auth" / "v1" / "set-role").withQueryParam("role", rid.toString)

  test("Set role.") {
    SsoSimulator[IO].use { case (db, sim, sso, _, _) =>
      val stage1  = (SsoRoot / "auth" / "v1" / "stage1").withQueryParam("state", ExploreRoot)
      for {

        // Log in as Bob, who is new.
        redir  <- sso.get(stage1)(_.headers.get[Location].map(_.uri).get.pure[IO])
        stage2 <- sim.authenticate(redir, Bob, None)
        tok1   <- sso.get(stage2)(CookieReader[IO].getSessionToken)
        user1  <- db.use(_.getStandardUserFromToken(tok1))

        // Add an Admin role for Bob
        rid    <- db.use(_.canonicalizeRole(user1, RoleRequest.Admin))

        // Switch the role
        tok2   <- sso.run(Request[IO](method = Method.POST, uri = setRole(rid))).use(CookieReader[IO].getSessionToken)
        user2  <- db.use(_.getStandardUserFromToken(tok2))

        _ <- IO(user1.role.access === Access.Pi).assert
        _ <- IO(user2.role.access === Access.Admin).assert
        _ <- IO(user1.id === user2.id).assert
        _ <- IO(user2.role.id === rid).assert
        _ <- IO(user2.otherRoles.contains(user1.role)).assert

      } yield ()
    }
  }

  test("Set role ends the old session."):
    SsoSimulator[IO].use { case (db, sim, sso, _, _) =>
      val stage1  = (SsoRoot / "auth" / "v1" / "stage1").withQueryParam("state", ExploreRoot)

      // Replay a session cookie, bypassing the client's cookie jar.
      def refreshWith(tok: SessionToken): IO[Status] =
        sso.status:
          Request[IO](
            method  = Method.POST,
            uri     = SsoRoot / "api" / "v1" / "refresh-token",
            headers = Headers(Cookie(RequestCookie("lucuma-refresh-token", tok.value.toString)))
          )

      for {
        redir  <- sso.get(stage1)(_.headers.get[Location].map(_.uri).get.pure[IO])
        stage2 <- sim.authenticate(redir, Bob, None)
        tok1   <- sso.get(stage2)(CookieReader[IO].getSessionToken)
        user1  <- db.use(_.getStandardUserFromToken(tok1))
        rid    <- db.use(_.canonicalizeRole(user1, RoleRequest.Admin))

        // Switch to Admin: the Pi session ends.
        tok2   <- sso.run(Request[IO](method = Method.POST, uri = setRole(rid))).use(CookieReader[IO].getSessionToken)
        old1   <- db.use(_.findUserFromToken(tok1))
        s1     <- refreshWith(tok1)
        s2     <- refreshWith(tok2)

        // Switch back to Pi: the Admin session ends.
        tok3   <- sso.run(Request[IO](method = Method.POST, uri = setRole(user1.role.id))).use(CookieReader[IO].getSessionToken)
        user3  <- db.use(_.getStandardUserFromToken(tok3))
        old2   <- db.use(_.findUserFromToken(tok2))
        s3     <- refreshWith(tok2)
      } yield {
        assertEquals(old1, None)
        assertEquals(s1, Status.Forbidden)
        assertEquals(s2, Status.Ok)
        assertEquals(user3.role, user1.role)
        assertEquals(old2, None)
        assertEquals(s3, Status.Forbidden)
      }
    }

}
