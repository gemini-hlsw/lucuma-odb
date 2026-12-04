// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.effect.IO
import cats.syntax.all.*
import lucuma.core.enums.Site
import lucuma.core.model.ObservingNight
import lucuma.core.model.User
import lucuma.core.util.Timestamp
import lucuma.odb.FMain
import lucuma.odb.graphql.OdbSuite
import lucuma.odb.service.TimeAccountingService.nauticalTwilight
import lucuma.odb.util.Codecs.*
import skunk.codec.temporal.date
import skunk.syntax.all.*

import java.time.LocalDate

class TwilightServiceSuite extends OdbSuite:

  override val validUsers: List[User] = Nil

  // Each test is at noon at GS, in the middle of observing night 2025-06-15.  At
  // GN that night has just begun, or is about to.
  val today: LocalDate = LocalDate.of(2025, 6, 15)

  def noon(d: LocalDate): Timestamp =
    Timestamp.unsafeFromInstantTruncated(d.atTime(12, 0).atZone(Site.GS.timezone).toInstant)

  type Row = (Site, LocalDate, Timestamp, Timestamp, Timestamp, Timestamp)

  val clear: IO[Unit] =
    withSession(_.execute(sql"DELETE FROM t_twilight".command).void)

  def refresh(d: LocalDate): IO[Unit] =
    withSession(TwilightService.refresh(_, noon(d)))

  val rows: IO[List[Row]] =
    withSession(_.execute(
      sql"SELECT c_site, c_date, c_start, c_end, c_dusk, c_dawn FROM t_twilight ORDER BY c_site, c_date"
        .query(site *: date *: core_timestamp *: core_timestamp *: core_timestamp *: core_timestamp)
    ))

  def expected(s: Site, d: LocalDate): Row =
    val n = ObservingNight.fromSiteAndLocalDate(s, d)
    val t = n.nauticalTwilight
    (s, d, Timestamp.unsafeFromInstantTruncated(n.start), Timestamp.unsafeFromInstantTruncated(n.end), t.start, t.end)

  test("fills the table"):
    for
      _  <- clear
      _  <- refresh(today)
      rs <- rows
    yield
      List(Site.GN, Site.GS).foreach: s =>
        val ds = rs.collect { case r if r._1 === s => r._2 }
        assertEquals(ds.head, TwilightService.FirstNight)
        assertEquals(ds.last, ObservingNight.fromSiteAndInstant(s, noon(today).toInstant).toLocalDate.plusDays(365))
        ds.zip(ds.drop(1)).foreach((a, b) => assertEquals(b, a.plusDays(1)))
      rs.foreach(r => assertEquals(r, expected(r._1, r._2)))

  test("doing it again changes nothing"):
    val versions = withSession(_.execute(sql"SELECT DISTINCT xmin::text::int8 FROM t_twilight".query(skunk.codec.numeric.int8)))
    for
      _  <- clear
      _  <- refresh(today)
      r0 <- rows
      v0 <- versions
      _  <- refresh(today)
      _  <- assertIO(rows, r0)
      _  <- assertIO(versions, v0) // no row was rewritten
    yield ()

  test("a later start adds the nights in between"):
    for
      _  <- clear
      _  <- refresh(today)
      r0 <- rows
      _  <- refresh(today.plusDays(10))
      r1 <- rows
    yield
      assertEquals(r1.size, r0.size + 20)
      r1.foreach(r => assertEquals(r, expected(r._1, r._2)))

  test("if the calculation changes, only nights that aren't over are updated"):
    for
      _  <- clear
      _  <- refresh(today)
      r0 <- rows
      // What another calculation would have produced.
      _  <- withSession(_.execute(sql"UPDATE t_twilight SET c_dusk = c_dusk + interval '1 minute'".command))
      r1 <- rows
      _  <- refresh(today)
      r2 <- rows
    yield
      val (over, rest) = (r0, r1, r2).parTupled.partition(_._1._4 <= noon(today))
      assert(over.exists((r, _, _) => r._1 === Site.GS && r._2.isEqual(today.minusDays(1))))
      assert(rest.exists((r, _, _) => r._1 === Site.GS && r._2.isEqual(today)))
      over.foreach((_, changed, after) => assertEquals(after, changed))
      rest.foreach((original, _, after) => assertEquals(after, original))

  test("the service fills the table when it starts"):
    for
      _  <- clear
      _  <- FMain.refreshTwilight[IO](databaseConfig)
      rs <- rows
    yield assert(rs.exists(r => r._1 === Site.GS && r._2.isEqual(LocalDate.now.plusDays(300))))

  test("the service starts even if the table can't be filled"):
    FMain.refreshTwilight[IO](databaseConfig.copy(connection = databaseConfig.connection.copy(database = "missing")))
