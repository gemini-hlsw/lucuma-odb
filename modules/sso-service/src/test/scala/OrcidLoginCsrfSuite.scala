// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.sso.service

import cats.effect.*
import cats.syntax.all.*
import org.http4s.*
import org.http4s.client.Client
import org.http4s.headers.Location
import org.http4s.implicits.*

/**
 * The ORCID login must be bound to the browser that started it (login CSRF). Stage 1 sets a
 * login nonce cookie and puts the same nonce in the OAuth `state`. Stage 2 refuses a callback
 * whose `state` nonce does not match the cookie.
 */
class OrcidLoginCsrfSuite extends SsoSuite with Fixture {

  // The simulator uses a secure CookieService, so the cookie has the __Host- prefix.
  val NonceCookieName = LoginNonceCookies.SecureName

  val stage1: Uri =
    (SsoRoot / "auth" / "v1" / "stage1").withQueryParam("state", ExploreRoot)

  def orcidState(orcidUri: Uri): String =
    orcidUri.query.params.getOrElse("state", fail(s"No state in $orcidUri"))

  def loginState(orcidUri: Uri): LoginState =
    LoginState.decode(orcidState(orcidUri)).getOrElse(fail(s"Invalid state in $orcidUri"))

  def withState(link: Uri, state: String): Uri =
    link.removeQueryParam("state").withQueryParam("state", state)

  def nonceCookie(res: Response[IO]): Option[ResponseCookie] =
    res.cookies.find(_.name === NonceCookieName)

  /** Run stage 1 in `browser` and return the ORCID authorization URI that it redirects to. */
  def startLogin(browser: Client[IO]): IO[Uri] =
    browser.get(stage1) { res =>
      IO(assertEq(res.status, Status.Found)) *>
      res.headers.get[Location].map(_.uri).liftTo[IO](new RuntimeException("No Location header."))
    }

  /** Open `link` in `browser`, and expect `status` and no session token. */
  def expectRefused(browser: Client[IO], link: Uri, status: Status): IO[Unit] =
    browser.get(link) { res =>
      CookieReader[IO].findSessionToken(res).map { tok =>
        assertEq(res.status, status)
        assertEquals(tok, None)
      }
    }

  /** Open `link` in `browser`, and expect `status`, no session token, and no change to the nonce cookie. */
  def expectRefusedKeepingNonce(browser: Client[IO], link: Uri, status: Status): IO[Unit] =
    browser.get(link) { res =>
      CookieReader[IO].findSessionToken(res).map { tok =>
        assertEq(res.status, status)
        assertEquals(tok, None)
        assertEquals(nonceCookie(res), None, "a refused stage 2 request must not change the nonce cookie")
      }
    }

  /** Open `link` in `browser`, and expect a login that redirects to ExploreRoot. */
  def expectLoggedIn(browser: Client[IO], link: Uri): IO[SessionToken] =
    browser.get(link) { res =>
      IO {
        assertEq(res.status, Status.Found)
        assertEquals(res.headers.get[Location].map(_.uri), Some(ExploreRoot))
      } *> CookieReader[IO].getSessionToken(res)
    }

  test("Stage 1 sets a short-lived HttpOnly, Secure, SameSite=Lax nonce cookie and puts the nonce in state.") {
    SsoSimulator.browsers[IO].use { case (_, _, newBrowser, _, _) =>
      newBrowser.flatMap { browser =>
        browser.get(stage1) { res =>
          IO {
            assertEq(res.status, Status.Found)
            val cookie = nonceCookie(res).getOrElse(fail(s"No $NonceCookieName cookie in ${res.cookies}"))
            assert(cookie.content.length >= 43, s"nonce is too short: ${cookie.content}")
            assert(cookie.httpOnly, "nonce cookie must be HttpOnly")
            assert(cookie.secure, "nonce cookie must be Secure")
            assertEquals(cookie.sameSite, Some(SameSite.Lax))
            assertEquals(cookie.path, Some("/"))
            assertEquals(cookie.domain, None) // host-only, as the __Host- prefix requires
            assert(cookie.maxAge.exists(s => s > 0 && s <= LoginNonceCookies.MaxAge.toSeconds), s"nonce cookie must be short-lived: ${cookie.maxAge}")
            assertEquals(loginState(res.headers.get[Location].get.uri), LoginState(cookie.content, ExploreRoot))
          }
        }
      }
    }
  }

  test("Each stage 1 makes a new nonce.") {
    SsoSimulator.browsers[IO].use { case (_, _, newBrowser, _, _) =>
      for {
        browser <- newBrowser
        state1  <- startLogin(browser).map(orcidState)
        state2  <- startLogin(browser).map(orcidState)
      } yield assertNotEquals(state1, state2)
    }
  }

  test("A victim who opens the attacker's stage 2 link is not logged in.") {
    SsoSimulator.browsers[IO].use { case (_, sim, newBrowser, _, _) =>
      for {
        attacker <- newBrowser
        victim   <- newBrowser
        orcidUri <- startLogin(attacker)
        link     <- sim.authenticate(orcidUri, Alice, None) // the attacker logs in at ORCID and keeps the link
        _        <- expectRefused(victim, link, Status.Forbidden)
      } yield ()
    }
  }

  test("A victim whose own login is in progress who opens the attacker's stage 2 link is not logged in.") {
    SsoSimulator.browsers[IO].use { case (_, sim, newBrowser, _, _) =>
      for {
        attacker <- newBrowser
        victim   <- newBrowser
        orcidUri <- startLogin(attacker)
        link     <- sim.authenticate(orcidUri, Alice, None)
        _        <- startLogin(victim) // the victim has a nonce cookie, but not the attacker's nonce
        _        <- expectRefused(victim, link, Status.Forbidden)
      } yield ()
    }
  }

  test("A stage 2 link with a changed nonce is refused.") {
    SsoSimulator.browsers[IO].use { case (_, sim, newBrowser, _, _) =>
      for {
        browser  <- newBrowser
        orcidUri <- startLogin(browser)
        link     <- sim.authenticate(orcidUri, Bob, None)
        state     = loginState(link)
        tampered  = withState(link, state.copy(nonce = "A" * state.nonce.length).encode)
        _        <- expectRefused(browser, tampered, Status.Forbidden)
      } yield ()
    }
  }

  test("A stage 2 state without a nonce is refused.") {
    SsoSimulator.browsers[IO].use { case (_, sim, newBrowser, _, _) =>
      for {
        browser  <- newBrowser
        orcidUri <- startLogin(browser)
        link     <- sim.authenticate(orcidUri, Bob, None)
        _        <- expectRefused(browser, withState(link, ExploreRoot.renderString), Status.BadRequest)
      } yield ()
    }
  }

  test("Stage 2 still checks the redirect URI in the state, even when the nonce matches.") {
    SsoSimulator.browsers[IO].use { case (_, sim, newBrowser, _, _) =>
      for {
        browser  <- newBrowser
        orcidUri <- startLogin(browser)
        link     <- sim.authenticate(orcidUri, Bob, None)
        evil      = withState(link, loginState(link).copy(redirect = uri"https://evil.example.com/").encode)
        _        <- expectRefused(browser, evil, Status.BadRequest)
      } yield ()
    }
  }

  test("Stage 2 logs in, redirects to the requested URI, and deletes the nonce cookie, so the link works only once.") {
    SsoSimulator.browsers[IO].use { case (db, sim, newBrowser, _, _) =>
      for {
        browser  <- newBrowser
        orcidUri <- startLogin(browser)
        link     <- sim.authenticate(orcidUri, Bob, None)
        tok      <- browser.get(link) { res =>
                      IO {
                        assertEq(res.status, Status.Found)
                        assertEquals(res.headers.get[Location].map(_.uri), Some(ExploreRoot))
                        val removed = nonceCookie(res).getOrElse(fail(s"stage 2 did not delete the nonce cookie: ${res.cookies}"))
                        assertEquals(removed.content, "")
                        assertEquals(removed.expires, Some(HttpDate.Epoch))
                      } *> CookieReader[IO].getSessionToken(res)
                    }
        _        <- db.use(_.getStandardUserFromToken(tok))
        _        <- expectRefused(browser, link, Status.Forbidden)
      } yield ()
    }
  }

  test("A refused stage 2 request does not cancel the login that is in progress in this browser.") {
    SsoSimulator.browsers[IO].use { case (db, sim, newBrowser, _, _) =>
      for {
        attacker  <- newBrowser
        victim    <- newBrowser
        attackUri <- startLogin(attacker)
        attack    <- sim.authenticate(attackUri, Alice, None)
        orcidUri  <- startLogin(victim)
        own       <- sim.authenticate(orcidUri, Bob, None)
        _         <- expectRefusedKeepingNonce(victim, attack, Status.Forbidden)                         // nonce mismatch
        _         <- expectRefusedKeepingNonce(victim, withState(own, ExploreRoot.renderString), Status.BadRequest) // no nonce
        tok       <- expectLoggedIn(victim, own)
        _         <- db.use(_.getStandardUserFromToken(tok))
      } yield ()
    }
  }

  test("Stage 2 deletes the nonce cookie when the login fails after the nonce matched.") {
    SsoSimulator.browsers[IO].use { case (_, sim, newBrowser, _, _) =>
      for {
        browser  <- newBrowser
        orcidUri <- startLogin(browser)
        link     <- sim.authenticate(orcidUri, Bob, None)
        bogus     = link.removeQueryParam("code").withQueryParam("code", "not-a-valid-code") // ORCID refuses the code
        _        <- browser.get(bogus) { res =>
                      CookieReader[IO].findSessionToken(res).map { tok =>
                        assertEq(res.status, Status.InternalServerError)
                        assertEquals(tok, None)
                        val removed = nonceCookie(res).getOrElse(fail(s"stage 2 did not delete the nonce cookie: ${res.cookies}"))
                        assertEquals(removed.content, "")
                        assertEquals(removed.expires, Some(HttpDate.Epoch))
                      }
                    }
        _        <- expectRefused(browser, link, Status.Forbidden) // the nonce was used, so the real link fails too
      } yield ()
    }
  }

}
