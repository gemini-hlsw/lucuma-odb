// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql.topic

import cats.effect.*
import cats.effect.std.Supervisor
import cats.implicits.*
import fs2.Stream
import fs2.concurrent.Topic
import lucuma.core.enums.Partner
import lucuma.core.model.Group
import lucuma.core.model.Program
import lucuma.core.model.User
import lucuma.core.util.Gid
import org.typelevel.log4cats.Logger
import org.typelevel.otel4s.trace.Tracer
import skunk.implicits.*

object GroupCalculationTopic:

  /**
   * @param groupId the id of a group whose standing and progress were
   *   recalculated, or whose calculation is to be retried
   * @param programId the group's program's id
   * @param users users associated with this program
   * @param partners partners who may read the program (NGO audience)
   */
  case class Element(
    groupId:   Group.Id,
    programId: Program.Id,
    users:     List[User.Id],
    partners:  List[Partner]
  ) extends TopicElement

  // Sent by GroupStandingService for each group of a recalculated tree.
  private val topic =
    OdbTopic.define[(Group.Id, Program.Id), Element](
      "GroupCalculation",
      ident"ch_group_calculation_update",
      _._2,
      (update, users, partners) => Element(update._1, update._2, users, partners)
    ) {
      case Array(_gid, _pid) =>
        (Gid[Group.Id].fromString.getOption(_gid), Gid[Program.Id].fromString.getOption(_pid)).tupled
    }

  def create[F[_]: Concurrent: Logger](sup: Supervisor[F]): F[Topic[F, Element]] =
    topic.create(sup)

  def feed[F[_]: Concurrent: Logger: Tracer](
    sessions:  OdbTopic.Sessions[F],
    maxQueued: Int,
    top:       Topic[F, Element]
  ): Stream[F, Unit] =
    topic.feed(sessions, maxQueued, top)
