// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.data.NonEmptyList
import cats.effect.MonadCancelThrow
import cats.syntax.foldable.*
import cats.syntax.functor.*
import lucuma.core.data.Metadata
import lucuma.core.enums.Instrument
import lucuma.core.enums.Site
import lucuma.core.util.Enumerated
import lucuma.core.util.Timestamp
import lucuma.odb.util.Codecs.*
import skunk.*
import skunk.implicits.*

/**
 * Keeps the site of each instrument, `t_instrument.c_site`, so that SQL can
 * tell where an observation will be observed.  Which site an instrument is at
 * is decided by lucuma-core, so the ODB service does this each time it starts.
 */
object InstrumentSiteService:

  /** Each instrument with the site it is at, `now`, if any. */
  def sites(now: Timestamp): List[(Instrument, Option[Site])] =
    Enumerated[Instrument].all.map: i =>
      (i, Metadata.placeholder.availability(i).siteForInstant(now.toInstant))

  /**
   * Sets the site of every instrument to the one it is at `now`.  Rows that
   * already agree are left alone.
   */
  def refresh[F[_]: MonadCancelThrow](session: Session[F], now: Timestamp): F[Unit] =
    NonEmptyList.fromList(sites(now)).traverse_ : all =>
      session.transaction.use: _ =>
        session.execute(Statements.update(all))(all).void

  object Statements:

    def update(sites: NonEmptyList[(Instrument, Option[Site])]): Command[sites.type] =
      sql"""
        UPDATE t_instrument AS t
           SET c_site = s.c_site
          FROM (VALUES ${(instrument *: site.opt).values.list(sites.size)}) AS s (c_tag, c_site)
         WHERE t.c_tag = s.c_tag
           AND t.c_site IS DISTINCT FROM s.c_site
      """.command.contramap(_.toList)
