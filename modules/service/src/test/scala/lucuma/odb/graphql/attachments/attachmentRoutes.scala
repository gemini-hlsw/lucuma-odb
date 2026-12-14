// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package attachments

import cats.effect.IO
import cats.syntax.all.*
import eu.timepit.refined.types.string.NonEmptyString
import fs2.Stream
import lucuma.core.enums.AttachmentType
import lucuma.core.model.Attachment
import lucuma.core.model.Program
import lucuma.core.model.User
import lucuma.core.util.Enumerated
import lucuma.odb.service.AttachmentFileService
import lucuma.odb.service.AttachmentFileService.AttachmentException
import lucuma.odb.service.AttachmentFileService.AttachmentFile
import lucuma.odb.service.AttachmentFileService.CopiedAttachment
import lucuma.odb.service.NoTransaction
import lucuma.odb.service.Services.ServiceAccess
import lucuma.refined.*
import lucuma.sso.client.SsoClient
import org.http4s.*
import org.http4s.headers.Authorization
import org.http4s.implicits.*
import org.typelevel.ci.*
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.noop.NoOpLogger
import org.typelevel.log4cats.testing.TestingLogger
import skunk.Transaction

class attachmentRoutes extends AttachmentRoutesSuite {

  private given Logger[IO] = NoOpLogger[IO]

  private val attachmentId    = Attachment.Id(5.refined)
  private val fileName        = NonEmptyString.unsafeFrom("finder.png")

  private val service: AttachmentFileService[IO] = new AttachmentFileService[IO] {
    def getAttachment(
      user:         User,
      attachmentId: Attachment.Id
    )(using NoTransaction[IO]): IO[Either[AttachmentException, AttachmentFile[IO]]] = {
      val either = getError(user).fold(AttachmentFile(fileName, responseStream(fileContents)).asRight)(_.asLeft)
      IO(either)
    }

    def insertAttachment(
      user:           User,
      programId:      Program.Id,
      attachmentType: AttachmentType,
      fileName:       String,
      description:    Option[NonEmptyString],
      data:           Stream[IO, Byte]
    )(using NoTransaction[IO]): IO[Either[AttachmentException, Attachment.Id]] =
      getError(user).fold(attachmentId.asRight.pure[IO])(_.asLeft.pure)

    def updateAttachment(
      user: User,
      attachmentId: Attachment.Id,
      fileName: String,
      description: Option[NonEmptyString],
      data: Stream[cats.effect.IO, Byte]
    )(using NoTransaction[IO]): IO[Either[AttachmentException, Unit]] =
      getError(user).fold(().asRight.pure[IO])(_.asLeft.pure)

    def deleteAttachment(user: User, attachmentId: Attachment.Id)(using NoTransaction[IO]): IO[Either[AttachmentException, Unit]] =
      getError(user).fold(().asRight.pure[IO])(_.asLeft.pure)

    def getPresignedUrl(user: User, attachmentId: Attachment.Id)(using NoTransaction[IO]): IO[Either[AttachmentException, String]] =
      getError(user).fold(presignedUrl.asRight.pure[IO])(_.asLeft.pure)

    def copyAttachmentInto(attachmentId: Attachment.Id, programId: Program.Id)(using Transaction[IO], ServiceAccess): IO[Either[AttachmentException, CopiedAttachment]] =
      AttachmentException.FileNotFound.asLeft.pure

    def removeFiles(paths: List[NonEmptyString])(using ServiceAccess): IO[Unit] =
      IO.unit
  }

  private val routes: HttpApp[IO] = AttachmentRoutes(service, ssoClient, 1).orNotFound

  test("GET requires authorization") {
    val request = Request[IO](method = Method.GET, uri = uri"attachment/a-1")
    routes.run(request).assertResponse(Status.Forbidden, SsoClient.AccessDenied.some)
  }

  test("GETurl requires authorization") {
    val request = Request[IO](method = Method.GET, uri = uri"attachment/url/a-1")
    routes.run(request).assertResponse(Status.Forbidden, SsoClient.AccessDenied.some)
  }

  test("POST requires authorization") {
    val request = Request[IO](method = Method.POST,
                              uri = uri"attachment?programId=p-1&fileName=/file.txt/&attachmentType=finder"
    )
    routes.run(request).assertResponse(Status.Forbidden, SsoClient.AccessDenied.some)
  }

  test("PUT requires authorization") {
    val request = Request[IO](method = Method.PUT,
                              uri = uri"attachment/a-1?fileName=/file.txt"
    )
    routes.run(request).assertResponse(Status.Forbidden, SsoClient.AccessDenied.some)
  }

  test("DELETE requires authorization") {
    val request = Request[IO](method = Method.DELETE, uri = uri"attachment/a-1")
    routes.run(request).assertResponse(Status.Forbidden, SsoClient.AccessDenied.some)
  }

  test("GET requires valid user") {
    val request = Request[IO](method = Method.GET,
                              uri = uri"attachment/a-1",
                              headers = Headers(invalidAuthHeader)
    )
    routes.run(request).assertResponse(Status.Forbidden, SsoClient.AccessDenied.some)
  }

  test("GETurl requires valid user") {
    val request = Request[IO](method = Method.GET,
                              uri = uri"attachment/url/a-1",
                              headers = Headers(invalidAuthHeader)
    )
    routes.run(request).assertResponse(Status.Forbidden, SsoClient.AccessDenied.some)
  }

  test("POST requires valid user") {
    val request = Request[IO](method = Method.POST,
                              uri = uri"attachment?programId=p-1&fileName=/file.txt/&attachmentType=finder",
                              headers = Headers(invalidAuthHeader)
    )
    routes.run(request).assertResponse(Status.Forbidden, SsoClient.AccessDenied.some)
  }

  test("PUT requires valid user") {
    val request = Request[IO](method = Method.PUT,
                              uri = uri"attachment/a-1?fileName=/file.txt",
                              headers = Headers(invalidAuthHeader)
    )
    routes.run(request).assertResponse(Status.Forbidden, SsoClient.AccessDenied.some)
  }

  test("DELETE requires valid user") {
    val request = Request[IO](method = Method.DELETE,
                              uri = uri"attachment/a-1",
                              headers = Headers(invalidAuthHeader)
    )
    routes.run(request).assertResponse(Status.Forbidden, SsoClient.AccessDenied.some)
  }

  test("GET with a malformed token gives the reason, without the token") {
    val request = Request[IO](method = Method.GET,
                              uri = uri"attachment/a-1",
                              headers = Headers(Authorization(Credentials.Token(AuthScheme.Bearer, "not-a-real-jwt")))
    )
    routes.run(request).assertResponse(
      Status.Forbidden,
      "Access denied: Expected token to be composed of 2 or 3 parts separated by dots.".some
    )
  }

  test("valid GET returns file contents") {
    headers(pi).flatMap: hs =>
      val request =
        Request[IO](method = Method.GET, uri = uri"attachment/a-1", headers = hs)
      routes.run(request).assertResponse(Status.Ok, fileContents.some)
  }

  test("valid GET sends a type, forbids sniffing and asks for a download") {
    headers(pi).flatMap: hs =>
      val request =
        Request[IO](method = Method.GET, uri = uri"attachment/a-1", headers = hs)
      routes.run(request).map: resp =>
        assertEquals(resp.headers.headerValue(ci"Content-Type"), "image/png".some)
        assertEquals(resp.headers.headerValue(ci"X-Content-Type-Options"), "nosniff".some)
        assertEquals(resp.headers.headerValue(ci"Content-Disposition"), "attachment; filename=\"finder.png\"".some)
  }

  test("download headers cannot be broken out of by the file name") {
    val hostile = NonEmptyString.unsafeFrom("a\"b\r\nSet-Cookie: x=1;\u00e9.png")
    val value   = AttachmentRoutes.downloadHeaders(hostile).headerValue(ci"Content-Disposition")
    assertEquals(
      value,
      "attachment; filename=\"a?b??Set-Cookie: x=1;?.png\"; filename*=UTF-8''a%22b%0D%0ASet-Cookie%3A%20x%3D1%3B%C3%A9.png".some
    )
  }

  private def downloadContentType(fileName: String): Option[String] =
    AttachmentRoutes.downloadHeaders(NonEmptyString.unsafeFrom(fileName)).headerValue(ci"Content-Type")

  test("download content type for each accepted extension") {
    List(
      "f.jpg"  -> "image/jpeg",
      "f.jpeg" -> "image/jpeg",
      "f.png"  -> "image/png",
      "f.fits" -> "application/fits",
      "f.pdf"  -> "application/pdf",
      "f.sed"  -> "text/plain; charset=UTF-8",
      "f.txt"  -> "text/plain; charset=UTF-8",
      "f.dat"  -> "text/plain; charset=UTF-8"
    ).foreach: (n, mediaType) =>
      assertEquals(downloadContentType(n), mediaType.some, n)
  }

  test("every extension an attachment type accepts has a download content type") {
    Enumerated[AttachmentType].all.flatMap(_.fileExtensions).foreach: ext =>
      assertNotEquals(downloadContentType(s"f.${ext.value}"), "application/octet-stream".some, ext.value)
  }

  test("download of an unrecognized extension is an opaque octet stream") {
    List("page.html", "image.svg", "noextension", "script.js").foreach: n =>
      assertEquals(downloadContentType(n), "application/octet-stream".some, n)
  }

  test("valid GETurl returns url") {
    headers(pi).flatMap: hs =>
      val request =
        Request[IO](method = Method.GET, uri = uri"attachment/url/a-1", headers = hs)
      routes.run(request).assertResponse(Status.Ok, presignedUrl.some)
  }

  test("valid POST returns attachment") {
    headers(pi).flatMap: hs =>
      val request = Request[IO](method = Method.POST,
                                uri = uri"attachment?programId=p-1&fileName=/file.txt/&attachmentType=finder",
                                headers = hs
      )
      routes.run(request).assertResponse(Status.Ok, attachmentId.toString.some)
  }

  test("valid PUT returns Ok") {
    headers(pi).flatMap: hs =>
      val request = Request[IO](method = Method.PUT,
                                uri = uri"attachment/a-1?fileName=/file.txt",
                                headers = hs
      )
      routes.run(request).assertResponse(Status.Ok, none)
  }

  test("valid DELETE returns Ok") {
    headers(pi).flatMap: hs =>
      val request =
        Request[IO](method = Method.DELETE, uri = uri"attachment/a-1", headers = hs)
      routes.run(request).assertResponse(Status.Ok, none)
  }

  test("GET returns NotFound for invalid attachment id") {
    headers(pi).flatMap: hs =>
      val request =
        Request[IO](method = Method.GET, uri = uri"attachment/a-x1", headers = hs)
      routes.run(request).assertResponse(Status.NotFound, notFound)
  }

  test("GETurl returns NotFound for invalid attachment id") {
    headers(pi).flatMap: hs =>
      val request =
        Request[IO](method = Method.GET, uri = uri"attachment/url/a-x1", headers = hs)
      routes.run(request).assertResponse(Status.NotFound, notFound)
  }

  test("POST returns NotFound for invalid program id") {
    headers(pi).flatMap: hs =>
      val request = Request[IO](method = Method.POST,
                                uri = uri"attachment?programId=a-1&fileName=/file.txt/&attachmentType=finder",
                                headers = hs
      )
      routes.run(request).assertResponse(Status.NotFound, notFound)
  }

  test("POST returns NotFound for missing fileName") {
    headers(pi).flatMap: hs =>
      val request = Request[IO](method = Method.POST,
                                uri = uri"attachment?programId=p-1&attachmentType=finder",
                                headers = hs
      )
      routes.run(request).assertResponse(Status.NotFound, notFound)
  }

  test("POST returns NotFound for missing attachmentType") {
    headers(pi).flatMap: hs =>
      val request = Request[IO](method = Method.POST,
                                uri = uri"attachment?programId=p-1&fileName=/file.txt/",
                                headers = hs
      )
      routes.run(request).assertResponse(Status.NotFound, notFound)
  }

  test("PUT returns NotFound for invalid attachment id") {
    headers(pi).flatMap: hs =>
      val request = Request[IO](method = Method.PUT,
                                uri = uri"attachment/q-1?fileName=/file.txt",
                                headers = hs
      )
      routes.run(request).assertResponse(Status.NotFound, notFound)
  }

  test("PUT returns NotFound for missing fileName") {
    headers(pi).flatMap: hs =>
      val request = Request[IO](method = Method.PUT,
                                uri = uri"attachment/a-1",
                                headers = hs
      )
      routes.run(request).assertResponse(Status.NotFound, notFound)
  }

  test("DELETE returns NotFound for invalid attachment id") {
    headers(pi).flatMap: hs =>
      val request =
        Request[IO](method = Method.DELETE, uri = uri"attachment/a", headers = hs)
      routes.run(request).assertResponse(Status.NotFound, notFound)
  }

  test("GET returns Forbidden if service returns Forbidden") {
    headers(forbiddenUser).flatMap: hs =>
      val request = Request[IO](method = Method.GET,
                                uri = uri"attachment/a-1",
                                headers = hs
      )
      routes.run(request).assertResponse(Status.Forbidden, none)
  }

  test("A Forbidden refusal is logged at WARN with the user, the operation and the reason") {
    val log = TestingLogger.impl[IO]()
    val app = AttachmentRoutes(service, ssoClient, 1)(using summon, log).orNotFound
    headers(forbiddenUser).flatMap: hs =>
      val request = Request[IO](method = Method.GET, uri = uri"attachment/a-1", headers = hs)
      app.run(request).assertResponse(Status.Forbidden, none) >>
        log.logged.map: ms =>
          val ws = ms.collect { case TestingLogger.WARN(m, _) => m }
          assertEquals(ws.length, 1, ms)
          assert(ws.head.startsWith(s"Not authorized: user ${forbiddenUser.id}, operation GET "), ws.head)
          assert(ws.head.endsWith("attachment/a-1: No write access."), ws.head)
  }

  test("GET returns NotFound if service returns FileNotFound") {
    headers(fileNotFoundUser).flatMap: hs =>
      val request = Request[IO](method = Method.GET,
                                uri = uri"attachment/a-1",
                                headers = hs
      )
      routes.run(request).assertResponse(Status.NotFound, none)
  }

  test("GET returns BadRequest with message if service returns InvalidRequest") {
    headers(invalidFileUser).flatMap: hs =>
      val request = Request[IO](method = Method.GET,
                                uri = uri"attachment/a-1",
                                headers = hs
      )
      routes.run(request).assertResponse(Status.BadRequest, invalidFileName.some)
  }

  test("GETurl returns Forbidden if service returns Forbidden") {
    headers(forbiddenUser).flatMap: hs =>
      val request = Request[IO](method = Method.GET,
                                uri = uri"attachment/url/a-1",
                                headers = hs
      )
      routes.run(request).assertResponse(Status.Forbidden, none)
  }

  test("GETurl returns NotFound if service returns FileNotFound") {
    headers(fileNotFoundUser).flatMap: hs =>
      val request = Request[IO](method = Method.GET,
                                uri = uri"attachment/url/a-1",
                                headers = hs
      )
      routes.run(request).assertResponse(Status.NotFound, none)
  }

  test("GETurl returns BadRequest with message if service returns InvalidRequest") {
    headers(invalidFileUser).flatMap: hs =>
      val request = Request[IO](method = Method.GET,
                                uri = uri"attachment/url/a-1",
                                headers = hs
      )
      routes.run(request).assertResponse(Status.BadRequest, invalidFileName.some)
  }

  test("POST returns Forbidden if service returns Forbidden") {
    headers(forbiddenUser).flatMap: hs =>
      val request = Request[IO](method = Method.POST,
                                uri = uri"attachment?programId=p-1&fileName=/file.txt/&attachmentType=finder",
                                headers = hs
      )
      routes.run(request).assertResponse(Status.Forbidden, none)
  }

  test("POST returns NotFound if service returns FileNotFound") {
    headers(fileNotFoundUser).flatMap: hs =>
      val request = Request[IO](method = Method.POST,
                                uri = uri"attachment?programId=p-1&fileName=/file.txt/&attachmentType=finder",
                                headers = hs
      )
      routes.run(request).assertResponse(Status.NotFound, none)
  }

  test("POST returns BadRequest with message if service returns FileNotFound") {
    headers(invalidFileUser).flatMap: hs =>
      val request = Request[IO](method = Method.POST,
                                uri = uri"attachment?programId=p-1&fileName=/file.txt/&attachmentType=finder",
                                headers = hs
      )
      routes.run(request).assertResponse(Status.BadRequest, invalidFileName.some)
  }

  test("PUT returns BadRequest with message if service returns InvalidRequest") {
    headers(invalidFileUser).flatMap: hs =>
      val request = Request[IO](method = Method.PUT,
                                uri = uri"attachment/a-1?fileName=/file.txt",
                                headers = hs
      )
      routes.run(request).assertResponse(Status.BadRequest, invalidFileName.some)
  }

  test("PUT returns Forbidden if service returns Forbidden") {
    headers(forbiddenUser).flatMap: hs =>
      val request = Request[IO](method = Method.PUT,
                                uri = uri"attachment/a-1?fileName=/file.txt",
                                headers = hs
      )
      routes.run(request).assertResponse(Status.Forbidden, none)
  }

  test("PUT returns NotFound if service returns FileNotFound") {
    headers(fileNotFoundUser).flatMap: hs =>
      val request = Request[IO](method = Method.PUT,
                                uri = uri"attachment/a-1?fileName=/file.txt",
                                headers = hs
      )
      routes.run(request).assertResponse(Status.NotFound, none)
  }

  test("DELETE returns Forbidden if service returns Forbidden") {
    headers(forbiddenUser).flatMap: hs =>
      val request = Request[IO](method = Method.DELETE,
                                uri = uri"attachment/a-1",
                                headers = hs
      )
      routes.run(request).assertResponse(Status.Forbidden, none)
  }

  test("DELETE returns NotFound if service returns FileNotFound") {
    headers(fileNotFoundUser).flatMap: hs =>
      val request = Request[IO](method = Method.DELETE,
                                uri = uri"attachment/a-1",
                                headers = hs
      )
      routes.run(request).assertResponse(Status.NotFound, none)
  }

  test("DELETE returns BadRequest with message if service returns InvalidRequest") {
    headers(invalidFileUser).flatMap: hs =>
      val request = Request[IO](method = Method.DELETE,
                                uri = uri"attachment/a-1",
                                headers = hs
      )
      routes.run(request).assertResponse(Status.BadRequest, invalidFileName.some)
  }

}
