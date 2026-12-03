// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.sso.service

import cats.effect.*
import cats.implicits.*
import eu.timepit.refined.numeric.Positive
import io.circe.Json
import lucuma.core.model.ServiceUser
import lucuma.core.model.StandardRole
import lucuma.core.model.StandardUser
import lucuma.core.model.User
import lucuma.core.refined.auto.*
import lucuma.core.util.Gid
import lucuma.sso.client.ApiKey
import lucuma.sso.client.SsoClient
import lucuma.sso.client.SsoJwtClaim
import lucuma.sso.service.database.RoleRequest
import org.http4s.Credentials
import org.http4s.Headers
import org.http4s.Method
import org.http4s.QueryParamEncoder
import org.http4s.Request
import org.http4s.Status
import org.http4s.circe.*
import org.http4s.headers.Authorization
import org.http4s.headers.Location
import org.typelevel.ci.CIString
import skunk.codec.all.*
import skunk.implicits.*

import java.nio.charset.StandardCharsets
import java.security.MessageDigest

class ApiKeySuite extends SsoSuite with Fixture {
  inline given Predicate[Long, Positive] with
    transparent inline def isValid(inline t: Long): Boolean = t > 0

  implicit def gidQueryParamEncoder[A: Gid]: QueryParamEncoder[A] =
    QueryParamEncoder[String].contramap(Gid[A].fromString.reverseGet)

  val Secret: String = "0123456789abcdef" * 4

  test("ApiKey.fromString accepts and round-trips the gpp_<id>_<secret> format."):
    val s = s"gpp_10d_$Secret"
    val k = ApiKey.fromString.getOption(s)
    assertEquals(k.map(k => (k.id.value, k.body)), Some((0x10dL, Secret)))
    assertEquals(k.map(ApiKey.fromString.reverseGet), Some(s))

  test("ApiKey.fromString rejects other formats."):
    List(
      LegacyKey,                        // old format
      s"gpp_inv_10d_$Secret",           // invitation key
      s"gpp_inv_$Secret",               // invitation key
      s"gpp_10d_${Secret.toUpperCase}", // uppercase
      s"gpp_10d_${Secret.drop(1)}",     // short secret
      s"gpp_10d_${Secret}0",            // long secret
      s"gpp_10d.$Secret",               // wrong separator
      s"10d_$Secret",                   // no prefix
      s"gpp_0_$Secret",                 // id must be positive
    ).foreach: s =>
      assertEquals(ApiKey.fromString.getOption(s), None, s)

  test("ApiKey.parse accepts a valid key, revokes an old-format key, and states the expected format otherwise."):
    assertEquals(ApiKey.parse(s"gpp_10d_$Secret").map(k => (k.id.value, k.body)), Right((0x10dL, Secret)))
    assertEquals(ApiKey.parse(LegacyKey), Left(SsoClient.RevokedApiKey))
    List(s"gpp_10d_${Secret.drop(1)}", "gpp_", "not a key").foreach: s =>
      assertEquals(ApiKey.parse(s), Left(SsoClient.MalformedApiKey), s)
    assert(SsoClient.MalformedApiKey.contains(ApiKey.ExpectedFormat))

  test("ApiKey.looksLikeKey recognizes the API key prefix and the old format."):
    assert(ApiKey.looksLikeKey(s"gpp_10d_$Secret"))
    assert(ApiKey.looksLikeKey(s"gpp_10d_${Secret.drop(1)}"))
    assert(ApiKey.looksLikeKey(LegacyKey))
    assert(!ApiKey.looksLikeKey("not.a.jwt"))

  test("SSO stores the SHA-256 hash of the API key secret."):
    // The simulator's Database has no raw SQL access, so read the stored hash through another pool.
    val pool = FMain.databasePoolResource[IO](SsoSimulator.config.database)
    val q    = sql"""
      SELECT api_key_hash
      FROM   lucuma_api_key
      WHERE  api_key_id = $varchar
    """.query(bytea)
    def sha256(s: String): List[Byte] =
      MessageDigest.getInstance("SHA-256").digest(s.getBytes(StandardCharsets.UTF_8)).toList
    SsoSimulator[IO].use { case (db, sim, sso, _, _) =>
      val stage1  = (SsoRoot / "auth" / "v1" / "stage1").withQueryParam("state", ExploreRoot)
      for {
        redir  <- sso.get(stage1)(_.headers.get[Location].map(_.uri).get.pure[IO])
        stage2 <- sim.authenticate(redir, Bob, None)
        tok    <- sso.get(stage2)(CookieReader[IO].getSessionToken)
        user   <- db.use(_.getStandardUserFromToken(tok))
        apiKey <- db.use(_.createApiKey(user.role.id))
        stored <- pool.use(_.use(_.unique(q)(apiKey.id.value.toHexString)))
      } yield assertEquals(stored.toList, sha256(apiKey.body))
    }

  /** Exchange `key` for a JWT as a service user, and return the status and body of the response. */
  def exchange(key: String): IO[(Status, String)] =
    SsoSimulator[IO].use { case (_, _, sso, _, writer) =>
      writer.newJwt(ServiceUser(User.Id(1L.refined), "bogus")).flatMap: serviceJwt =>
        sso.run(
          Request[IO](
            uri     = (SsoRoot / "api" / "v1" / "exchange-api-key").withQueryParam("key", key),
            headers = Headers(Authorization(Credentials.Token(CIString("Bearer"), serviceJwt)))
          )
        ).use(r => r.as[String].tupleLeft(r.status))
    }

  test("Exchanging an old-format API key fails with a clear message."):
    assertIO(exchange(LegacyKey), (Status.BadRequest, SsoClient.RevokedApiKey))

  test("Exchanging a malformed API key fails with the expected format."):
    assertIO(exchange("bogus"), (Status.BadRequest, SsoClient.MalformedApiKey))

  /** Call the SSO GraphQL API with `bearer`, and return the status and body of the response. */
  def graphql(bearer: String): IO[(Status, String)] =
    SsoSimulator[IO].use { case (_, _, sso, _, _) =>
      sso.run(
        Request[IO](
          method  = Method.POST,
          uri     = SsoRoot / "graphql",
          headers = Headers(Authorization(Credentials.Token(CIString("Bearer"), bearer))),
        ).withEntity(Json.obj("query" -> Json.fromString("query { role { id } }")))
      ).use(r => r.as[String].tupleLeft(r.status))
    }

  test("Calling the SSO GraphQL API with an old-format API key fails with a clear message."):
    graphql(LegacyKey).map: (status, body) =>
      assertEquals(status, Status.Forbidden)
      assert(body.contains(SsoClient.RevokedApiKey), body)

  test("Calling the SSO GraphQL API with a malformed API key fails with the expected format."):
    graphql(s"gpp_10d_${Secret}0").map: (status, body) =>
      assertEquals(status, Status.Forbidden)
      assert(body.contains(SsoClient.MalformedApiKey), body)
      assert(body.contains(ApiKey.ExpectedFormat), body)

  test("Calling the SSO GraphQL API with an unknown API key fails with an invalid API key message."):
    graphql(s"gpp_10d_$Secret").map: (status, body) =>
      assertEquals(status, Status.Forbidden)
      assert(body.contains(SsoClient.InvalidApiKey), body)

  test("Create and redeem an API key.") {
    SsoSimulator[IO].use { case (db, sim, sso, reader, _) =>
      val stage1  = (SsoRoot / "auth" / "v1" / "stage1").withQueryParam("state", ExploreRoot)
      for {

        // Log in as Bob
        redir  <- sso.get(stage1)(_.headers.get[Location].map(_.uri).get.pure[IO])
        stage2 <- sim.authenticate(redir, Bob, None)
        _      <- sso.get(stage2)(CookieReader[IO].getSessionToken) // ensure we have our cookie

        // Exchange cookie for JWT
        jwt    <- sso.expect[String](
          Request[IO](
            method = Method.POST,
            uri = SsoRoot / "api" / "v1" / "refresh-token",
          )
        )

        // Get the user out of the JWT
        user   <- reader.decodeStandardUser(jwt)

        // Create an API Key
        apiKey <- sso.expect[ApiKey](
          Request[IO](
            method  = Method.POST,
            uri     = (SsoRoot / "api" / "v1" / "create-api-key").withQueryParam("role", user.role.id),
            headers = Headers(Authorization(Credentials.Token(CIString("Bearer"), jwt))),
          )
        )

        // Redeem it (TODO: use API but we need a service user to do it)
        user  <- db.use(_.findStandardUserFromApiKey(apiKey))

      } yield assert(user.exists(_.displayName == "Bob Dobbs"))
    } .onError(e => IO(println(e)))
  }

  test("Delete an API key and try to re-use it.") {
    SsoSimulator[IO].use { case (db, sim, sso, _, _) =>
      val stage1  = (SsoRoot / "auth" / "v1" / "stage1").withQueryParam("state", ExploreRoot)
      for {

        // Log in as Bob
        redir  <- sso.get(stage1)(_.headers.get[Location].map(_.uri).get.pure[IO])
        stage2 <- sim.authenticate(redir, Bob, None)
        tok    <- sso.get(stage2)(CookieReader[IO].getSessionToken)
        user   <- db.use(_.getStandardUserFromToken(tok))

        // Create an API Key
        apiKey <- db.use(_.createApiKey(user.role.id))

        // Delete it
        _      <- db.use(_.deleteApiKey(apiKey.id, Some(user.id)))

        // Try to redeem it, should fail
        user2  <- db.use(_.findStandardUserFromApiKey(apiKey))

      } yield assert(user2.isEmpty)
    } .onError(e => IO(println(e)))
  }

  test("Create an API key for another owned role.") {
    SsoSimulator[IO].use { case (db, sim, sso, _, _) =>
      val stage1  = (SsoRoot / "auth" / "v1" / "stage1").withQueryParam("state", ExploreRoot)
      for {

        // Log in as Bob
        redir  <- sso.get(stage1)(_.headers.get[Location].map(_.uri).get.pure[IO])
        stage2 <- sim.authenticate(redir, Bob, None)
        tok    <- sso.get(stage2)(CookieReader[IO].getSessionToken)
        user   <- db.use(_.getStandardUserFromToken(tok))
        staff  <- db.use(_.canonicalizeRole(user, RoleRequest.Staff))

        // Exchange cookie for JWT
        jwt    <- sso.expect[String](
          Request[IO](
            method = Method.POST,
            uri = SsoRoot / "api" / "v1" / "refresh-token",
          )
        )

        // Create an API Key for the staff role, which is not the active one
        apiKey <- sso.expect[ApiKey](
          Request[IO](
            method  = Method.POST,
            uri     = (SsoRoot / "api" / "v1" / "create-api-key").withQueryParam("role", staff),
            headers = Headers(Authorization(Credentials.Token(CIString("Bearer"), jwt))),
          )
        )

        // Redeem it
        user2  <- db.use(_.findStandardUserFromApiKey(apiKey))

      } yield assertEq(Some(staff), user2.map(_.role.id))
    } .onError(e => IO(println(e)))
  }

  test("Can't create an API key for someone else!") {
    SsoSimulator[IO].use { case (_, sim, sso, _, _) =>
      val stage1  = (SsoRoot / "auth" / "v1" / "stage1").withQueryParam("state", ExploreRoot)
      for {

        // Log in as Bob
        redir  <- sso.get(stage1)(_.headers.get[Location].map(_.uri).get.pure[IO])
        stage2 <- sim.authenticate(redir, Bob, None)
        _      <- sso.get(stage2)(CookieReader[IO].getSessionToken) // ensure we have our cookie

        // Exchange cookie for JWT
        jwt    <- sso.expect[String](
          Request[IO](
            method = Method.POST,
            uri = SsoRoot / "api" / "v1" / "refresh-token",
          )
        )

        // Create an API Key
        status <- sso.status(
          Request[IO](
            method  = Method.POST,
            uri     = (SsoRoot / "api" / "v1" / "create-api-key").withQueryParam("role", StandardRole.Id(1L.refined)), // no real role with id=1
            headers = Headers(Authorization(Credentials.Token(CIString("Bearer"), jwt))),
          )
        )

      } yield assertEq(Status.Forbidden, status)
    } .onError(e => IO(println(e)))
  }

  test("Promote an API key.") {
    SsoSimulator[IO].use { case (db, sim, sso, reader, writer) =>
      val stage1  = (SsoRoot / "auth" / "v1" / "stage1").withQueryParam("state", ExploreRoot)
      val Bearer = CIString("Bearer")
      import reader.entityDecoder
      for {

        // Log in as Bob
        redir  <- sso.get(stage1)(_.headers.get[Location].map(_.uri).get.pure[IO])
        stage2 <- sim.authenticate(redir, Bob, None)
        tok    <- sso.get(stage2)(CookieReader[IO].getSessionToken)
        user   <- db.use(_.getStandardUserFromToken(tok))

        // Create an API Key
        apiKey <- db.use(_.createApiKey(user.role.id))

        // Promote it to a JWT

        serviceJwt <- writer.newJwt(ServiceUser(User.Id(1L.refined), "bogus")) // need to call as a service user

        jwt <- sso.expect[SsoJwtClaim](
                Request[IO](
                  uri     = (SsoRoot / "api" / "v1" / "exchange-api-key").withQueryParam("key", apiKey),
                  headers = Headers(Authorization(Credentials.Token(Bearer, serviceJwt)))
                )
              )

      } yield assertEquals(Right(user), jwt.getUser)
    } .onError(e => IO(println(e)))
  }

  test("A promoted API key carries only its own role.") {
    SsoSimulator[IO].use { case (db, sim, sso, reader, writer) =>
      val stage1  = (SsoRoot / "auth" / "v1" / "stage1").withQueryParam("state", ExploreRoot)
      val Bearer = CIString("Bearer")
      import reader.entityDecoder
      for {

        // Log in as Bob, who also holds a staff role
        redir  <- sso.get(stage1)(_.headers.get[Location].map(_.uri).get.pure[IO])
        stage2 <- sim.authenticate(redir, Bob, None)
        tok    <- sso.get(stage2)(CookieReader[IO].getSessionToken)
        user   <- db.use(_.getStandardUserFromToken(tok))
        _      <- db.use(_.canonicalizeRole(user, RoleRequest.Staff))

        // Create an API Key for the active (PI) role
        apiKey <- db.use(_.createApiKey(user.role.id))

        // Promote it to a JWT
        serviceJwt <- writer.newJwt(ServiceUser(User.Id(1L.refined), "bogus"))
        jwt <- sso.expect[SsoJwtClaim](
                Request[IO](
                  uri     = (SsoRoot / "api" / "v1" / "exchange-api-key").withQueryParam("key", apiKey),
                  headers = Headers(Authorization(Credentials.Token(Bearer, serviceJwt)))
                )
              )

      } yield jwt.getUser match {
        case Right(promoted: StandardUser) =>
          assertEq(user.role.id, promoted.role.id)
          assert(promoted.otherRoles.isEmpty, promoted.otherRoles)
        case other =>
          fail(s"Expected a standard user, got $other")
      }
    } .onError(e => IO(println(e)))
  }

  test("Can't promote an API key without a user.") {
    SsoSimulator[IO].use { case (db, sim, sso, _, _) =>
      val stage1  = (SsoRoot / "auth" / "v1" / "stage1").withQueryParam("state", ExploreRoot)
      for {

        // Log in as Bob
        redir  <- sso.get(stage1)(_.headers.get[Location].map(_.uri).get.pure[IO])
        stage2 <- sim.authenticate(redir, Bob, None)
        tok    <- sso.get(stage2)(CookieReader[IO].getSessionToken)
        user   <- db.use(_.getStandardUserFromToken(tok))

        // Create an API Key
        apiKey <- db.use(_.createApiKey(user.role.id))

        // Promote it to a JWT
        status <- sso.status(
                    Request[IO](
                      uri = (SsoRoot / "api" / "v1" / "exchange-api-key").withQueryParam("key", apiKey),
                    )
                  )


      } yield assertEq(Status.Forbidden, status)
    } .onError(e => IO(println(e)))
  }

}
