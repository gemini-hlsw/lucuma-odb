// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package query

import clue.ResponseException

// sc-11333: an unexpected exception must not give the client its message. A database error
// message holds the SQL statement and its bound values. The client gets a generic message with a
// reference instead, and the server logs the exception under that reference.
class internalErrorMessage extends OdbSuite:

  val pi = TestUsers.Standard.pi(1, 30)

  val validUsers = List(pi)

  // More ids than one SQL statement can bind, so skunk raises a TooManyParametersException. Its
  // message holds the SQL statement.
  private val tooManyIds: String =
    (1 to 33000).map(i => s"\"p-${i.toHexString}\"").mkString("[", ",", "]")

  private val ClientMessage = """Internal error \(reference [0-9a-f]{8}\)\.""".r

  test("a database error over the web socket gives a generic message with a reference"):
    query(
      user   = pi,
      query  = s"query { programs(WHERE: { id: { IN: $tooManyIds } }) { matches { id } } }",
      client = ClientOption.Ws
    ).intercept[ResponseException[Any]]
      .map: e =>
        val messages = e.errors.toList.map(_.message)
        assert(messages.forall(ClientMessage.matches), messages)
        assert(!messages.exists(_.contains("SELECT")), messages)
