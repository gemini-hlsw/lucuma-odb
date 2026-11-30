// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.sso.service

import cats.effect.*
import lucuma.common.config.Environment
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

  def routes(environment: Environment): HttpApp[IO] =
    Routes[IO](
      dbPool       = null,
      odb          = null,
      orcid        = null,
      jwtReader    = null,
      jwtWriter    = null,
      publicUri    = uri"http://unused",
      cookies      = null,
      cookieDomain = "gemini.edu",
      environment  = environment,
    ).orNotFound

  def assertNoRedirect(path: Uri, state: String): IO[Unit] =
    routes(Environment.Production).run(Request[IO](uri = path.withQueryParam("state", state))).map: res =>
      assert(res.status.responseClass == Status.ClientError, s"$state -> ${res.status}")
      assert(res.headers.get[Location].isEmpty, state)

  List("http:attacker.example", "//attacker.example", "/\\attacker.example", "javascript:alert(1)", "/explore", "http://explore.gemini.edu").foreach: s =>
    test(s"stage1 does not redirect to '$s'"):
      assertNoRedirect(uri"/auth/v1/stage1", s)

    test(s"stage2 does not redirect to '$s'"):
      assertNoRedirect(uri"/auth/v1/stage2?code=abc", s)

  test("stage1 answers 400 for a parseable but invalid redirect"):
    routes(Environment.Production)
      .run(Request[IO](uri = uri"/auth/v1/stage1".withQueryParam("state", "http:attacker.example")))
      .map(res => assertEquals(res.status, Status.BadRequest))

}
