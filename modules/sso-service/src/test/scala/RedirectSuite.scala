// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.sso.service

import cats.effect.*
import cats.syntax.all.*
import lucuma.common.config.Environment
import lucuma.sso.service.orcid.OrcidAccess
import lucuma.sso.service.orcid.OrcidPerson
import lucuma.sso.service.orcid.OrcidService
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.headers.Location
import org.http4s.implicits.*
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.noop.NoOpLogger
import org.typelevel.otel4s.trace.Tracer.Implicits.noop

class RedirectSuite extends CatsEffectSuite {

  given Logger[IO] = NoOpLogger[IO]

  // A value http4s cannot parse never reaches the redirect, so it counts as rejected.
  def valid(s: String, allowHttp: Boolean = false): Boolean =
    Uri.fromString(s).toOption.exists(Routes.validRedirect(_, "gemini.edu", allowHttp))

  val Accepted: List[String] =
    List(
      "https://gemini.edu",
      "https://explore.gemini.edu",
      "https://explore.gemini.edu/",
      "https://explore.gemini.edu:8443/p-123?tab=x#section",
      "HTTPS://Explore.Gemini.EDU/p-123",
      "https://a.b.gemini.edu/x",
    )

  val Rejected: List[String] =
    List(
      "http:attacker.example",
      "https:attacker.example",
      "//attacker.example",
      "///attacker.example",
      "/\\attacker.example",
      "/%5Cattacker.example",
      "\\\\attacker.example",
      "javascript:alert(1)",
      "data:text/html,<script>alert(1)</script>",
      "/",
      "/explore",
      "explore",
      "",
      "https://attacker.example",
      "https://attacker.example/.gemini.edu",
      "https://attacker.example/gemini.edu",
      "https://attacker.example?gemini.edu",
      "https://attacker.example#.gemini.edu",
      "https://notgemini.edu",
      "https://gemini.edu.attacker.example",
      "https://explore.gemini.edu.",
      "https://gemini.edu@attacker.example",
      "https://attacker.example@explore.gemini.edu",
      "https://user:pass@explore.gemini.edu",
      "https://attacker.example\\.gemini.edu",
      "https://attacker.example%5C.gemini.edu",
      "https://attacker.example%2F.gemini.edu",
      "https://attacker.example\t.gemini.edu",
      "https://explore.gemini.edu/\nSet-Cookie: x=y",
      "http://explore.gemini.edu",
      "ftp://explore.gemini.edu",
      "https://[::1]/",
      "https://127.0.0.1/",
    )

  Accepted.foreach: s =>
    test(s"accepts '$s'"):
      assert(valid(s))

  Rejected.foreach: s =>
    test(s"rejects '${s.replace("\n", "\\n").replace("\t", "\\t")}'"):
      assert(!valid(s))

  test("http is accepted only when allowed"):
    assert(valid("http://explore.gemini.edu:8080/", allowHttp = true))
    assert(!valid("http://explore.gemini.edu:8080/", allowHttp = false))
    assert(!valid("http://attacker.example", allowHttp = true))
    assert(!valid("http:attacker.example", allowHttp = true))

  val OrcidLogin: Uri = uri"https://orcid.example/oauth/authorize"

  val orcid: OrcidService[IO] =
    new OrcidService[IO]:
      def authenticationUri(redirect: Uri, state: Option[String]): IO[Uri] =
        OrcidLogin.withOptionQueryParam("state", state).pure[IO]
      def logoutUri(script: Option[String]): IO[Uri] = IO.stub
      def getAccessToken(redirect: Uri, code: String): IO[OrcidAccess] = IO.stub
      def getPerson(access: OrcidAccess): IO[OrcidPerson] = IO.stub

  def routes(environment: Environment): HttpApp[IO] =
    Routes[IO](
      dbPool       = null,
      odb          = null,
      orcid        = orcid,
      jwtReader    = null,
      jwtWriter    = null,
      publicUri    = uri"http://unused",
      cookies      = CookieService[IO]("gemini.edu", secure = true),
      cookieDomain = "gemini.edu",
      environment  = environment,
    ).orNotFound

  def stage1(environment: Environment, state: String): IO[Response[IO]] =
    routes(environment).run(Request[IO](uri = uri"/auth/v1/stage1".withQueryParam("state", state)))

  def assertRejected(res: Response[IO], state: String)(using munit.Location): Unit =
    assertEquals(res.status, Status.BadRequest, state)
    assert(res.headers.get[Location].isEmpty, state)

  def assertSentToOrcid(res: Response[IO], state: String)(using munit.Location): Unit =
    assertEquals(res.status, Status.Found, state)
    val location = res.headers.get[Location].map(_.uri)
    assertEquals(location.map(_.removeQueryParam("state")), Some(OrcidLogin), state)
    val loginState = location.flatMap(_.query.params.get("state")).flatMap(LoginState.decode)
    assertEquals(loginState.map(_.redirect), Uri.fromString(state).toOption, state)

  // A well-formed login nonce, so that stage 2 gets as far as the redirect check.
  val Nonce: String = "n" * 43

  val RouteRejected: List[String] =
    List(
      "http:attacker.example",
      "//attacker.example",
      "/\\attacker.example",
      "javascript:alert(1)",
      "/explore",
      "http://explore.gemini.edu",
      "https://attacker.example\t.gemini.edu",
      "https://attacker.example\\.gemini.edu",
    )

  RouteRejected.foreach: s =>
    val name = s.replace("\t", "\\t")

    test(s"stage1 answers 400 for '$name'"):
      stage1(Environment.Production, s).map(assertRejected(_, s))

    test(s"stage2 answers 400 for '$name'"):
      routes(Environment.Production)
        .run(Request[IO](uri = uri"/auth/v1/stage2?code=abc".withQueryParam("state", s"$Nonce.$s")))
        .map(assertRejected(_, s))

  test("stage1 sends a valid https redirect on to ORCID"):
    val state = "https://explore.gemini.edu/p-123?tab=x#section"
    stage1(Environment.Production, state).map(assertSentToOrcid(_, state))

  test("stage1 accepts http in the local environment only"):
    val state = "http://local.gemini.edu:8080/"
    stage1(Environment.Local, state).map(assertSentToOrcid(_, state)) *>
    stage1(Environment.Dev, state).map(assertRejected(_, state)) *>
    stage1(Environment.Production, state).map(assertRejected(_, state))

  test("rejected values are cleaned before they are logged"):
    val dirty = "https://x\u2028FAKE\u202e\n\tENTRY" + ("a" * 500)
    val clean = Routes.loggable(dirty)
    assert(clean.startsWith("https://xFAKEENTRYaaa"), clean)
    assertEquals(clean.length, 200)

}
