// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.effect.MonadCancelThrow
import cats.syntax.foldable.*
import cats.syntax.functor.*
import lucuma.core.enums.Site
import lucuma.core.model.ObservingNight
import lucuma.core.util.Enumerated
import lucuma.core.util.Timestamp
import lucuma.odb.service.TimeAccountingService.nauticalTwilight
import lucuma.odb.util.Codecs.*
import skunk.*
import skunk.codec.temporal.date
import skunk.implicits.*

import java.time.LocalDate

/**
 * Keeps the twilight table, `t_twilight`, which tells the database when each
 * night begins and ends.  The ODB service does this each time it starts.
 */
object TwilightService:

  /** The first night in the table, which is before either site used the ODB. */
  val FirstNight: LocalDate = LocalDate.of(2023, 1, 1)

  /**
   * How many days beyond the current night the table reaches.  The service is
   * restarted far more often than this.
   */
  val DaysAhead: Long = 365L

  // Keeps the parameter count of a single statement well below the limit.
  private val BatchSize: Int = 1000

  /**
   * Adds the nights that are missing from the table, from `FirstNight` to
   * `DaysAhead` beyond `now`, and updates the ones that aren't over yet.  If the
   * twilight calculation changes, nights to come then agree with time
   * accounting, which always uses the current calculation, while nights that are
   * over keep the times they were charged with.
   */
  def refresh[F[_]: MonadCancelThrow](session: Session[F], now: Timestamp): F[Unit] =
    val nights = Enumerated[Site].all.flatMap(nightsFor(_, now))

    // The nights are always written in the same order, so that two services
    // which start at once can't deadlock.
    session.transaction.use: _ =>
      nights.grouped(BatchSize).toList.traverse_ : batch =>
        session.execute(Statements.upsert(batch.size))((batch, now)).void

  private def nightsFor(site: Site, now: Timestamp): List[ObservingNight] =
    val last = ObservingNight.fromSiteAndInstant(site, now.toInstant).toLocalDate.plusDays(DaysAhead)
    List.unfold(FirstNight): d =>
      Option.when(!d.isAfter(last))((ObservingNight.fromSiteAndLocalDate(site, d), d.plusDays(1)))

  object Statements:

    private val night: Encoder[ObservingNight] =
      (site *: date *: core_timestamp *: core_timestamp *: core_timestamp *: core_timestamp).contramap: n =>
        val twilight = n.nauticalTwilight
        (
          n.site,
          n.toLocalDate,
          Timestamp.unsafeFromInstantTruncated(n.start),
          Timestamp.unsafeFromInstantTruncated(n.end),
          twilight.start,
          twilight.end
        )

    def upsert(count: Int): Command[(List[ObservingNight], Timestamp)] =
      sql"""
        INSERT INTO t_twilight AS t (
          c_site,
          c_date,
          c_start,
          c_end,
          c_dusk,
          c_dawn
        )
        VALUES ${night.values.list(count)}
        ON CONFLICT (c_site, c_date) DO UPDATE
          SET c_start = EXCLUDED.c_start,
              c_end   = EXCLUDED.c_end,
              c_dusk  = EXCLUDED.c_dusk,
              c_dawn  = EXCLUDED.c_dawn
          WHERE EXCLUDED.c_end > $core_timestamp
            AND (t.c_start, t.c_end, t.c_dusk, t.c_dawn)
                  IS DISTINCT FROM
                (EXCLUDED.c_start, EXCLUDED.c_end, EXCLUDED.c_dusk, EXCLUDED.c_dawn)
      """.command
