// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.sso.service
package graphql

import cats.effect.*
import cats.implicits.*
import io.circe.ACursor
import io.circe.Decoder
import io.circe.Json
import lucuma.core.model.*
import lucuma.core.util.Gid
import lucuma.sso.client.ApiKey
import lucuma.sso.service.database.RoleRequest
import lucuma.sso.service.orcid.OrcidPerson
import org.http4s.Credentials
import org.http4s.Headers
import org.http4s.Method
import org.http4s.QueryParamEncoder
import org.http4s.Request
import org.http4s.circe.*
import org.http4s.client.Client
import org.http4s.headers.Authorization
import org.http4s.headers.Location
import org.typelevel.ci.CIString

trait GraphQLSuite { this: SsoSuite & Fixture =>

  implicit class ACursorOps(hc: ACursor) {
    def downFields(fields: String*): ACursor = fields.foldLeft(hc)(_ downField _)
    def require[A: Decoder]: A = hc.as[A].fold(e => sys.error(e.message), identity)
  }

  implicit def gidQueryParamEncoder[A: Gid]: QueryParamEncoder[A] =
    QueryParamEncoder[String].contramap(Gid[A].fromString.reverseGet)

  private def postGraphQL(bearerToken: String, query: String, sso: Client[IO]): IO[Json] =
    sso.fetchAs[Json](
      Request[IO](
        method  = Method.POST,
        uri     = SsoRoot / "graphql",
        headers = Headers(Authorization(Credentials.Token(CIString("Bearer"), bearerToken))),
      ).withEntity(
        Json.obj(
          "query" -> Json.fromString(query)
        )
      )
    )

  def doQueryAs(user: StandardUser, query: String, sso: Client[IO]): IO[Json] =
    for
      jwt <- sso.expect[String](Request[IO](method = Method.POST, uri = SsoRoot / "api" / "v1" / "refresh-token"))

      // Create an API Key
      apiKey <- sso.expect[ApiKey](
        Request[IO](
          method  = Method.POST,
          uri     = (SsoRoot / "api" / "v1" / "create-api-key").withQueryParam("role", user.role.id),
          headers = Headers(Authorization(Credentials.Token(CIString("Bearer"), jwt))),
        )
      )

      result <- postGraphQL(ApiKey.fromString.reverseGet(apiKey), query, sso)
    yield result

  // Authenticates with the session JWT directly, creating no API key, so the user may have zero.
  def doQueryViaJwt(query: String, sso: Client[IO]): IO[Json] =
    for
      jwt    <- sso.expect[String](Request[IO](method = Method.POST, uri = SsoRoot / "api" / "v1" / "refresh-token"))
      result <- postGraphQL(jwt, query, sso)
    yield result

  def queryAs(person: OrcidPerson, query: StandardUser => String, extraRole: Option[RoleRequest | StandardRole.Id], withOrcidId: Option[OrcidId], run: (StandardUser, String, Client[IO]) => IO[Json] = doQueryAs): IO[Json] =
    def setRole(rid: StandardRole.Id)  = (SsoRoot / "auth" / "v1" / "set-role").withQueryParam("role", rid.toString)
    SsoSimulator[IO].use: (db, sim, sso, _, _) =>
      val stage1  = (SsoRoot / "auth" / "v1" / "stage1").withQueryParam("state", ExploreRoot)
      for
        redir  <- sso.get(stage1)(_.headers.get[Location].map(_.uri).get.pure[IO])
        stage2 <- sim.authenticate(redir, person, withOrcidId)
        tok1   <- sso.get(stage2)(CookieReader[IO].getSessionToken) // ensure we have our cookie
        user1  <- db.use(_.getStandardUserFromToken(tok1))
        user2  <-
          extraRole match
            case None => user1.pure[IO]
            case Some(rr: RoleRequest) => 
              for
                rid    <- db.use(_.canonicalizeRole(user1, rr))
                tok2   <- sso.run(Request[IO](method = Method.POST, uri = setRole(rid))).use(CookieReader[IO].getSessionToken)
                user2  <- db.use(_.getStandardUserFromToken(tok2))
              yield user2
            case Some(rid: StandardRole.Id) => 
              for
                tok2   <- sso.run(Request[IO](method = Method.POST, uri = setRole(rid))).use(CookieReader[IO].getSessionToken)
                user2  <- db.use(_.getStandardUserFromToken(tok2))
              yield user2
        result <- run(user2, query(user2), sso)
      yield result
    .onError(e => IO(println(e)))

  case class As private (person: OrcidPerson, withOrcidId: Option[OrcidId], withRole: Option[RoleRequest | StandardRole.Id], useJwt: Boolean) {

    def withOrcidId(oid: OrcidId): As =
      copy(withOrcidId = Some(oid))

    def withRoleRequest(rr: RoleRequest): As = 
      copy(withRole = Some(rr))

    def withRole(rid: StandardRole.Id): As = 
      copy(withRole = Some(rid))

    def viaJwt: As =
      copy(useJwt = true)

    // just ensure the user exists
    def canonicalizeUser: IO[Unit] =
      query("bogus").void

    def query(query: String): IO[Json] =
      queryWithUser(_ => query)

    def queryWithUser(query: StandardUser => String): IO[Json] =
      val run: (StandardUser, String, Client[IO]) => IO[Json] =
        if useJwt then (_, q, sso) => doQueryViaJwt(q, sso) else doQueryAs
      queryAs(person, query, withRole, withOrcidId, run)

    def expectQuery(query: String, expected: Json): IO[Unit] =
      expectQueryWithUser(_ => query, expected)

    def expectQueryWithUser(query: StandardUser => String, expected: => Json): IO[Unit] =
      queryWithUser(query).map: result =>
        if result != expected then
          println(s"Result: $result\n\nExpected: $expected")
        assertEq(expected, result)

    def queryIds: IO[(User.Id, OrcidId)] =
      query("query { role { user { id orcidId }}}")
        .map: json =>
          (
            json.hcursor.downFields("data", "role", "user", "id").require[User.Id],
            json.hcursor.downFields("data", "role", "user", "orcidId").require[OrcidId],
          )

  }

  object As {
    def apply(person: OrcidPerson): As =
      apply(person, None, None, useJwt = false)
  }

  val AsAlice: As = As(Alice).withOrcidId(AliceOrcidId)
  val AsBob: As = As(Bob).withOrcidId(BobOrcidId)

}
