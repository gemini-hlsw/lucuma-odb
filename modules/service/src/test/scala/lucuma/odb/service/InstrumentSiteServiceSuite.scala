// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.data.NonEmptyList
import cats.effect.IO
import lucuma.core.enums.Instrument
import lucuma.core.enums.Site
import lucuma.core.model.User
import lucuma.core.util.Timestamp
import lucuma.odb.FMain
import lucuma.odb.graphql.OdbSuite
import lucuma.odb.util.Codecs.*
import skunk.syntax.all.*

class InstrumentSiteServiceSuite extends OdbSuite:

  override val validUsers: List[User] = Nil

  def now: Timestamp =
    Timestamp.unsafeFromInstantTruncated(java.time.Instant.now)

  val rows: IO[Map[Instrument, Option[Site]]] =
    withSession(_.execute(
      sql"SELECT c_tag, c_site FROM t_instrument".query(instrument *: site.opt)
    )).map(_.toMap)

  def expected: Map[Instrument, Option[Site]] =
    InstrumentSiteService.sites(now).toMap

  // Every instrument at the wrong site, or at none.
  val scramble: IO[Unit] =
    withSession(_.execute(sql"""
      UPDATE t_instrument
         SET c_site = CASE c_site WHEN 'gn' THEN 'gs'::e_site WHEN 'gs' THEN NULL ELSE 'gn'::e_site END
    """.command).void)

  // Runs first, before any test changes the column.  It fails when lucuma-core
  // moves an instrument: the service puts that right when it starts, but a new
  // migration should record it too, so that a fresh database agrees.
  test("the migration gives each instrument the site lucuma-core does"):
    rows.map(assertEquals(_, expected))

  test("refresh corrects every site"):
    for
      _  <- scramble
      _  <- withSession(InstrumentSiteService.refresh(_, now))
      rs <- rows
    yield assertEquals(rs, expected)

  test("refresh leaves rows that agree alone"):
    for
      _ <- withSession(InstrumentSiteService.refresh(_, now))
      n <- withSession: s =>
             val all = NonEmptyList.fromListUnsafe(expected.toList)
             s.execute(InstrumentSiteService.Statements.update(all))(all)
    yield assertEquals(n, skunk.data.Completion.Update(0))

  test("the service sets the sites when it starts"):
    for
      _  <- scramble
      _  <- FMain.refreshInstrumentSites[IO](databaseConfig)
      rs <- rows
    yield assertEquals(rs, expected)

  test("the service doesn't start if the sites can't be set"):
    FMain.refreshInstrumentSites[IO](databaseConfig.copy(connection = databaseConfig.connection.copy(database = "missing")))
      .attempt
      .map(r => assert(r.isLeft))
