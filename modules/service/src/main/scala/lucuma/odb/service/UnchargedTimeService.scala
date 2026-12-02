// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.effect.Concurrent
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import cats.syntax.option.*
import grackle.Result
import lucuma.core.enums.Site
import lucuma.core.util.TimeSpan
import lucuma.odb.data.OdbError
import lucuma.odb.data.OdbErrorExtensions.*
import lucuma.odb.util.Codecs.*
import skunk.*
import skunk.codec.temporal.date
import skunk.implicits.*

import java.time.LocalDate

import Services.StaffAccess
import Services.Syntax.*

/**
 * Night time that isn't charged to any program.  The `v_uncharged_time` view
 * works it out.
 */
trait UnchargedTimeService[F[_]]:

  /**
   * Totals each category of uncharged time.  Fails unless the nights are in order
   * and all of them are in the twilight table, since the view has nothing to say
   * about the others.
   *
   * @param firstNight local date on which the first night ends
   * @param lastNight  local date on which the last night ends, inclusive
   * @param which      selects the rows of `v_uncharged_time` to add up, with their
   *                   category and duration
   */
  def selectTotals(
    site:       Site,
    firstNight: LocalDate,
    lastNight:  LocalDate,
    which:      AppliedFragment
  )(using Transaction[F], StaffAccess): F[Result[UnchargedTimeService.Totals]]

object UnchargedTimeService:

  case class Totals(
    startOfNight: TimeSpan,
    gap:          TimeSpan,
    endOfNight:   TimeSpan,
    unattributed: TimeSpan
  )

  def instantiate[F[_]: Concurrent](using Services[F]): UnchargedTimeService[F] =
    new UnchargedTimeService[F]:

      override def selectTotals(
        site:       Site,
        firstNight: LocalDate,
        lastNight:  LocalDate,
        which:      AppliedFragment
      )(using Transaction[F], StaffAccess): F[Result[Totals]] =

        def checkNights(covered: Option[(LocalDate, LocalDate)]): Result[Unit] =
          def invalid(message: String): Result[Unit] =
            OdbError.InvalidArgument(message.some).asFailure

          covered match
            case _ if lastNight.isBefore(firstNight)                                      =>
              invalid(s"The last night ($lastNight) is before the first ($firstNight).")
            case Some((from, to)) if !firstNight.isBefore(from) && !lastNight.isAfter(to) =>
              Result.unit
            case Some((from, to))                                                         =>
              invalid(s"Uncharged time at ${site.shortName} is only known from $from to $to.")
            case None                                                                     =>
              invalid(s"Uncharged time at ${site.shortName} isn't known.")

        val totals: F[Totals] =
          val af = Statements.selectTotals(which)
          session.unique(af.fragment.query(Statements.totals))(af.argument)

        session
          .unique(Statements.SelectNights)(site)
          .map(checkNights)
          .flatMap(_.traverse(_ => totals))

  object Statements:

    // The first and last night in the twilight table.
    val SelectNights: Query[Site, Option[(LocalDate, LocalDate)]] =
      sql"""
        SELECT MIN(c_date), MAX(c_date)
          FROM t_twilight
         WHERE c_site = $site
      """.query((date *: date).opt)

    val totals: Decoder[Totals] =
      (time_span *: time_span *: time_span *: time_span).to[Totals]

    def selectTotals(which: AppliedFragment): AppliedFragment =
      void"""
        SELECT
          COALESCE(SUM(c_duration) FILTER (WHERE c_category = 'start_of_night'), '0'::interval),
          COALESCE(SUM(c_duration) FILTER (WHERE c_category = 'gap'),            '0'::interval),
          COALESCE(SUM(c_duration) FILTER (WHERE c_category = 'end_of_night'),   '0'::interval),
          COALESCE(SUM(c_duration) FILTER (WHERE c_category = 'unattributed'),   '0'::interval)
        FROM (""" |+| which |+| void") AS w"
