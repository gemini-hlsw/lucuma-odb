// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package query

import cats.effect.IO
import cats.syntax.all.*
import io.circe.Json
import io.circe.literal.*
import lucuma.core.enums.DatasetQaState
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.Site
import lucuma.core.enums.StepStage
import lucuma.core.model.ExecutionEvent.*
import lucuma.core.model.Observation
import lucuma.core.model.ObservingNight
import lucuma.core.model.Program
import lucuma.core.model.User
import lucuma.core.model.Visit
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp
import lucuma.odb.data.OdbError
import lucuma.odb.service.TimeAccountingService.nauticalTwilight
import lucuma.odb.service.TwilightService
import lucuma.odb.util.Codecs.*
import skunk.syntax.all.*

import java.time.LocalDate
import java.util.concurrent.atomic.AtomicInteger
import scala.util.Random

class unchargedTimes extends OdbSuite with DatabaseOperations with TimeAccountingTestSupport:

  // The observing night under test, which is long over.
  val night: ObservingNight = ObservingNight.fromSiteAndLocalDate(Site.GS, LocalDate.of(2023, 12, 20))
  val date: LocalDate       = night.toLocalDate
  val dusk: Timestamp       = night.nauticalTwilight.start
  val dawn: Timestamp       = night.nauticalTwilight.end

  // A night that hasn't happened yet.
  val futureNight: ObservingNight = ObservingNight.fromSiteAndLocalDate(Site.GS, LocalDate.now.plusDays(7))

  extension (t: Timestamp)
    def minutes(m: Int): Timestamp = t.plusMillisOption(m * 60_000L).get

  /** Minutes after dusk. */
  def t(m: Int): Timestamp = dusk.minutes(m)

  private val datasetIndex = new AtomicInteger(1)

  /** A visit with events at the given times.  Without a dataset, it isn't charged. */
  def facilityVisit(start: Timestamp, end: Timestamp, datasets: Int = 1): IO[VisitNode] =
    for
      v <- recordVisit(pi, serviceUser, ObservingModeType.GmosSouthLongSlit, start, 1, 1, datasets, datasetIndex.getAndAdd(datasets))
      _ <- insertSequence(v, start, end)
      _ <- runTimeAccounting(v.oid)
    yield v

  def visitorVisit(start: Timestamp, end: Timestamp): IO[Visit.Id] =
    for
      (p, o, v) <- recordVisitorVisit(start)
      _         <- insertSlew(p, o, v, start, end)
      _         <- runTimeAccounting(o)
    yield v

  /** Events for step 0 of the given atom, with its dataset. */
  def insertStep(v: VisitNode, atom: Int, start: Timestamp, end: Timestamp): IO[Unit] =
    val a = v.atoms(atom)
    val s = a.steps.head
    insertEvents(v.pid, List(
      StepEvent(EventId, start, v.oid, v.vid, none, a.aid, s.sid, StepStage.StartStep),
      StepEvent(EventId, end,   v.oid, v.vid, none, a.aid, s.sid, StepStage.EndStep)
    ))

  /** Makes step 0 of the given atom a daytime calibration, as if the sequence had been edited. */
  def setDayCal(v: VisitNode, atom: Int): IO[Unit] =
    withSession(_.execute(sql"UPDATE t_step SET c_observe_class = 'dayCal' WHERE c_step_id = $step_id".command)(v.atoms(atom).steps.head.sid).void)

  def setNotChargeable(vid: Visit.Id): IO[Unit] =
    withSession(_.execute(sql"UPDATE t_visit SET c_chargeable = false WHERE c_visit_id = $visit_id".command)(vid).void)

  /** Starts over with no events, and so no visits. */
  def reset: IO[Unit] =
    cleanup *> withSession(TwilightService.refresh(_, Timestamp.unsafeFromInstantTruncated(java.time.Instant.now)))

  /**
   * An entry in the result.
   *
   * @param kind   the reason if there is one, and otherwise the category
   * @param visits the visits of the preceding and following events, or the visit
   *               in which the time was lost
   */
  case class Entry(kind: String, start: Timestamp, end: Timestamp, visits: List[Visit.Id]):
    def duration: TimeSpan = TimeSpan.between(start, end)

  object Entry:
    def startOfNight(end: Timestamp, next: Visit.Id): Entry                             = Entry("START_OF_NIGHT", dusk, end, List(next))
    def gap(start: Timestamp, end: Timestamp, prev: Visit.Id, next: Visit.Id): Entry    = Entry("GAP", start, end, List(prev, next))
    def endOfNight(start: Timestamp, prev: Visit.Id): Entry                             = Entry("END_OF_NIGHT", start, dawn, List(prev))
    def noData(start: Timestamp, end: Timestamp, visit: Visit.Id): Entry                = Entry("NO_DATA", start, end, List(visit))
    def failedQa(start: Timestamp, end: Timestamp, visit: Visit.Id): Entry              = Entry("FAILED_QA", start, end, List(visit))
    def nonCharged(start: Timestamp, end: Timestamp, visit: Visit.Id): Entry            = Entry("NON_CHARGED", start, end, List(visit))
    def noVisits(n: ObservingNight): Entry                                              = Entry("NO_VISITS", n.nauticalTwilight.start, n.nauticalTwilight.end, Nil)

  def unchargedTimesQuery(
    selection:  String,
    site:       Site           = Site.GS,
    firstNight: LocalDate      = date,
    lastNight:  LocalDate      = date,
    where:      Option[String] = None,
    limit:      Option[Int]    = None,
    offset:     Option[String] = None
  ): String =
    s"""
      query {
        unchargedTimes(
          site: ${site.tag.toUpperCase}
          firstNight: "$firstNight"
          lastNight: "$lastNight"
          ${where.foldMap(w => s"WHERE: $w")}
          ${offset.orEmpty}
          ${limit.foldMap(n => s"LIMIT: $n")}
        ) {
          $selection
        }
      }
    """

  val EntrySelection: String =
    """
      matches {
        category
        interval { start end }
        ... on UnchargedStartOfNight { followingEvent { visit { id } recordedTime } }
        ... on UnchargedGap {
          precedingEvent { visit { id } recordedTime }
          followingEvent { visit { id } recordedTime }
        }
        ... on UnchargedEndOfNight { precedingEvent { visit { id } recordedTime } }
        ... on UnattributedTime { reason visit { id } }
      }
    """

  def entries(
    site:       Site           = Site.GS,
    firstNight: LocalDate      = date,
    lastNight:  LocalDate      = date,
    where:      Option[String] = None,
    limit:      Option[Int]    = None,
    offset:     Option[String] = None
  ): IO[List[Entry]] =
    query(staff, unchargedTimesQuery(EntrySelection, site, firstNight, lastNight, where, limit, offset)).flatMap(entriesOf)

  /** The entries in a result that selects `EntrySelection`. */
  def entriesOf(json: Json): IO[List[Entry]] =
    json.hcursor.downFields("unchargedTimes", "matches").values.toList.flatten.traverse: m =>
      val c = m.hcursor
      IO.fromEither:
        for
          category <- c.downField("category").as[String]
          reason   <- c.downField("reason").as[Option[String]]
          start    <- c.downFields("interval", "start").as[Timestamp]
          end      <- c.downFields("interval", "end").as[Timestamp]
          before   <- c.downField("precedingEvent").downFields("visit", "id").as[Option[Visit.Id]]
          after    <- c.downField("followingEvent").downFields("visit", "id").as[Option[Visit.Id]]
          visit    <- c.downField("visit").as[Option[Json]].flatMap(_.traverse(_.hcursor.downField("id").as[Visit.Id]))
          before_t <- c.downField("precedingEvent").downField("recordedTime").as[Option[Timestamp]]
          after_t  <- c.downField("followingEvent").downField("recordedTime").as[Option[Timestamp]]
        yield
          // The events are the ones that bound the interval.
          before_t.foreach(assertEquals(_, start))
          after_t.foreach(assertEquals(_, end))
          Entry(reason.getOrElse(category), start, end, List(before, after, visit).flatten)

  def seconds(entries: List[Entry]): BigDecimal =
    entries.foldMap(_.duration).toSeconds

  // ---- Rules ----

  test("start of night, gap and end of night"):
    for
      _ <- reset
      a <- facilityVisit(t(10), t(60))
      b <- facilityVisit(t(90), t(120))
      _ <- assertIO(
             entries(),
             List(
               Entry.startOfNight(t(10), a.vid),
               Entry.gap(t(60), t(90), a.vid, b.vid),
               Entry.endOfNight(t(120), b.vid)
             )
           )
    yield ()

  test("nothing between visits that abut, at dusk or at dawn"):
    for
      _ <- reset
      _ <- facilityVisit(dusk, t(60))
      _ <- facilityVisit(t(60), dawn)
      _ <- assertIO(entries(), Nil)
    yield ()

  test("visits across dusk and dawn"):
    for
      _ <- reset
      a <- facilityVisit(dusk.minutes(-30), t(60))
      b <- facilityVisit(dawn.minutes(-60), dawn.minutes(30))
      _ <- assertIO(entries(), List(Entry.gap(t(60), dawn.minutes(-60), a.vid, b.vid)))
    yield ()

  test("visits outside of the night don't count"):
    for
      _ <- reset
      _ <- facilityVisit(dusk.minutes(-60), dusk.minutes(-30))
      a <- facilityVisit(t(10), t(60))
      _ <- facilityVisit(dawn.minutes(30), dawn.minutes(60))
      _ <- assertIO(entries(), List(Entry.startOfNight(t(10), a.vid), Entry.endOfNight(t(60), a.vid)))
    yield ()

  test("a night with visits in the daytime only"):
    for
      _ <- reset
      _ <- facilityVisit(dusk.minutes(-60), dusk.minutes(-30))
      _ <- assertIO(entries(), List(Entry.noVisits(night)))
    yield ()

  test("a visit with a single event"):
    for
      _ <- reset
      a <- facilityVisit(t(30), t(30))
      _ <- assertIO(entries(), List(Entry.startOfNight(t(30), a.vid), Entry.endOfNight(t(30), a.vid)))
    yield ()

  test("a visitor visit is followed by nothing"):
    for
      _ <- reset
      a <- visitorVisit(t(10), t(12))
      b <- facilityVisit(t(90), t(120))
      c <- visitorVisit(t(150), t(152))
      _ <- assertIO(
             entries(),
             List(Entry.startOfNight(t(10), a), Entry.gap(t(120), t(150), b.vid, c))
           )
    yield ()

  test("a visitor visit that was ended is followed by a gap or the end of the night"):
    for
      _  <- reset
      a  <- visitorVisit(t(10), t(12))
      _  <- endObservingAt(Site.GS, t(60))
      b  <- facilityVisit(t(90), t(120))
      c  <- visitorVisit(t(120), t(122))
      _  <- endObservingAt(Site.GS, t(150))
      // These intervals start where the visit was ended, not at an event.
      es <- query(staff, unchargedTimesQuery("matches { category interval { start end } }"))
      _   = assertEquals(
              es.hcursor.downFields("unchargedTimes", "matches").values.toList.flatten.map: m =>
                val i = m.hcursor
                (
                  i.downField("category").require[String],
                  i.downFields("interval", "start").require[Timestamp],
                  i.downFields("interval", "end").require[Timestamp]
                ),
              List(
                ("START_OF_NIGHT", dusk,   t(10)),
                ("GAP",            t(60),  t(90)),
                ("END_OF_NIGHT",   t(150), dawn)
              )
            )
    yield ()

  test("the end of a visitor visit is decided by when it was recorded, not by its client time"):
    for
      _  <- reset
      a  <- visitorVisit(t(10), t(12))
      _  <- endObservingAt(Site.GS, t(13), t(11).some)
      _  <- endObservingAt(Site.GS, t(85), t(100).some)
      c  <- visitorVisit(t(90), t(92))
      _  <- assertIO(
              entries(),
              List(Entry.startOfNight(t(10), a), Entry.gap(t(12), t(90), a, c))
            )
    yield ()

  test("a visitor visit from before dusk"):
    for
      _ <- reset
      _ <- visitorVisit(dusk.minutes(-30), dusk.minutes(-28))
      b <- facilityVisit(t(90), t(120))
      _ <- assertIO(entries(), List(Entry.endOfNight(t(120), b.vid)))
    yield ()

  test("overlapping visits: a visit's charge ends where the next one starts"):
    for
      _ <- reset
      a <- facilityVisit(t(0), t(60))
      b <- facilityVisit(t(30), t(40))
      c <- facilityVisit(t(90), dawn)
      _ <- runTimeAccounting(a.oid)
      _ <- assertIO(entries(), List(Entry.gap(t(40), t(90), b.vid, c.vid)))
    yield ()

  test("visits that start at the same time: the newer one is charged"):
    for
      _ <- reset
      a <- facilityVisit(t(0), t(60))
      b <- facilityVisit(t(0), t(30))
      _ <- runTimeAccounting(a.oid)
      _ <- assertIO(entries(), List(Entry.endOfNight(t(30), b.vid)))
    yield ()

  test("a visit that isn't chargeable is part of a gap"):
    for
      _ <- reset
      a <- facilityVisit(dusk, t(60))
      x <- facilityVisit(t(70), t(80))
      _ <- setNotChargeable(x.vid)
      b <- facilityVisit(t(90), dawn)
      _ <- assertIO(entries(), List(Entry.gap(t(60), t(90), a.vid, b.vid)))
    yield ()

  test("no data"):
    for
      _ <- reset
      a <- facilityVisit(dusk.minutes(-10), t(60), datasets = 0)
      b <- facilityVisit(t(90), dawn)
      _ <- assertIO(
             entries(),
             List(Entry.noData(dusk, t(60), a.vid), Entry.gap(t(60), t(90), a.vid, b.vid))
           )
    yield ()

  test("failed QA: each run of a failed atom"):
    for
      _ <- reset
      v <- recordVisit(pi, serviceUser, ObservingModeType.GmosSouthLongSlit, dusk, 2, 1, 1, datasetIndex.getAndAdd(2))
      // The second atom, which passes, runs in the middle of the first.
      _ <- insertStep(v, 0, t(0),  t(10))
      _ <- insertStep(v, 1, t(20), t(30))
      _ <- insertStep(v, 0, t(40), t(50))
      _ <- updateDatasets(staff, DatasetQaState.Fail, v.atoms.head.steps.head.dids)
      _ <- runTimeAccounting(v.oid)
      _ <- assertIO(
             entries(),
             List(
               Entry.failedQa(t(0), t(10), v.vid),
               Entry.failedQa(t(40), t(50), v.vid),
               Entry.endOfNight(t(50), v.vid)
             )
           )
      _ <- assertIO(visitFinalProgramTime(v.vid), TimeSpan.between(t(10), t(40)))
    yield ()

  test("failed QA: adjacent discounts are merged"):
    for
      _ <- reset
      v <- recordVisit(pi, serviceUser, ObservingModeType.GmosSouthLongSlit, dusk, 2, 1, 1, datasetIndex.getAndAdd(2))
      _ <- insertStep(v, 0, t(0),  t(10))
      _ <- insertStep(v, 1, t(20), t(30))
      ds = v.atoms.flatMap(_.steps.head.dids)
      _ <- markWritten(ds, t(0))
      _ <- updateDatasets(staff, DatasetQaState.Fail, ds)
      _ <- runTimeAccounting(v.oid)
      _ <- assertIO(entries(), List(Entry.failedQa(t(0), t(30), v.vid), Entry.endOfNight(t(30), v.vid)))
    yield ()

  // A visit with three atoms, each with one step and one dataset, of which the
  // second is a daytime calibration.
  def dayCalVisit: IO[VisitNode] =
    for
      v <- recordVisit(pi, serviceUser, ObservingModeType.GmosSouthLongSlit, dusk, 3, 1, 1, datasetIndex.getAndAdd(3))
      _ <- setDayCal(v, 1)
      _ <- insertStep(v, 0, t(0),  t(10))
      _ <- insertStep(v, 1, t(20), t(30))
      _ <- insertStep(v, 2, t(40), t(50))
      _ <- runTimeAccounting(v.oid)
    yield v

  test("non-charged: a daytime calibration step in a visit that is charged"):
    for
      _ <- reset
      v <- dayCalVisit
      _ <- assertIO(entries(), List(Entry.nonCharged(t(20), t(30), v.vid), Entry.endOfNight(t(50), v.vid)))
      _ <- assertIO(visitFinalProgramTime(v.vid), TimeSpan.between(t(0), t(40)))
    yield ()

  test("non-charged: failed QA takes precedence, and is undone when the dataset passes"):
    for
      _ <- reset
      v <- dayCalVisit
      ds = v.atoms(1).steps.head.dids
      _ <- updateDatasets(staff, DatasetQaState.Fail, ds)
      _ <- runTimeAccounting(v.oid)
      _ <- assertIO(entries(), List(Entry.failedQa(t(20), t(30), v.vid), Entry.endOfNight(t(50), v.vid)))
      _ <- updateDatasets(staff, DatasetQaState.Pass, ds)
      _ <- runTimeAccounting(v.oid)
      _ <- assertIO(entries(), List(Entry.nonCharged(t(20), t(30), v.vid), Entry.endOfNight(t(50), v.vid)))
    yield ()

  test("non-charged: cut off at dusk and where the next visit starts"):
    for
      _ <- reset
      a <- recordVisit(pi, serviceUser, ObservingModeType.GmosSouthLongSlit, dusk, 1, 1, 1, datasetIndex.getAndAdd(1))
      _ <- setDayCal(a, 0)
      _ <- insertStep(a, 0, dusk.minutes(-10), t(30))
      _ <- runTimeAccounting(a.oid)
      // Doesn't recompute the first visit, as when it has stopped getting events.
      _ <- facilityVisit(t(20), dawn)
      _ <- assertIO(entries(), List(Entry.nonCharged(t(0), t(20), a.vid)))
    yield ()

  // ---- A night that isn't over ----

  test("time is reported once it is settled"):
    val d  = futureNight.toLocalDate
    val n0 = futureNight.nauticalTwilight.start
    for
      _ <- reset
      _ <- assertIO(entries(firstNight = d, lastNight = d), Nil)

      // The start of the night is settled, but what follows the visit, and
      // whether it will produce data, aren't.
      a <- facilityVisit(n0.minutes(10), n0.minutes(20), datasets = 0)
      s  = Entry("START_OF_NIGHT", n0, n0.minutes(10), List(a.vid))
      _ <- assertIO(entries(firstNight = d, lastNight = d), List(s))

      b <- facilityVisit(n0.minutes(30), n0.minutes(40))
      _ <- assertIO(
             entries(firstNight = d, lastNight = d),
             List(
               s,
               Entry.noData(n0.minutes(10), n0.minutes(20), a.vid),
               Entry.gap(n0.minutes(20), n0.minutes(30), a.vid, b.vid)
             )
           )
    yield ()

  // ---- The first night ----

  test("reporting starts at each site with the night of its first visit"):
    val next = ObservingNight.fromSiteAndLocalDate(Site.GS, date.plusDays(1))
    for
      _ <- reset
      _ <- assertIO(entries(firstNight = date.minusDays(3), lastNight = date.plusDays(3)), Nil)
      x <- facilityVisit(dusk.minutes(-1440), dusk.minutes(-1430))
      _ <- setNotChargeable(x.vid)
      a <- facilityVisit(dusk, t(60))
      _ <- assertIO(
             entries(firstNight = date.minusDays(3), lastNight = date.plusDays(1)),
             List(Entry.endOfNight(t(60), a.vid), Entry.noVisits(next))
           )
      _ <- assertIO(entries(site = Site.GN), Nil)
    yield ()

  // ---- Agreement with time accounting ----

  test("entries and charges add up to the night, whatever the visits"):

    // A visit whose events can be put anywhere.
    type Placement = (Timestamp, Timestamp) => IO[Unit]
    case class Candidate(oid: Observation.Id, vid: Visit.Id, place: Placement)

    def facility(datasets: Int): IO[Candidate] =
      recordVisit(pi, serviceUser, ObservingModeType.GmosSouthLongSlit, dusk, 1, 1, datasets, datasetIndex.getAndAdd(datasets))
        .map(v => Candidate(v.oid, v.vid, insertSequence(v, _, _)))

    // The first atom in the first third of the time, the second in the last third.
    def placeSteps(v: VisitNode): Placement = (start, end) =>
      val third = TimeSpan.between(start, end).toMilliseconds.toLong / 3
      insertStep(v, 0, start, start.plusMillisOption(third).get) *>
        insertStep(v, 1, start.plusMillisOption(2 * third).get, end)

    // The second of two atoms fails.
    val failing: IO[Candidate] =
      for
        v <- recordVisit(pi, serviceUser, ObservingModeType.GmosSouthLongSlit, dusk, 2, 1, 1, datasetIndex.getAndAdd(2))
        _ <- updateDatasets(staff, DatasetQaState.Fail, v.atoms.last.steps.head.dids)
      yield Candidate(v.oid, v.vid, placeSteps(v))

    // The second of two atoms is a daytime calibration.
    def dayCal: IO[Candidate] =
      for
        v <- recordVisit(pi, serviceUser, ObservingModeType.GmosSouthLongSlit, dusk, 2, 1, 1, datasetIndex.getAndAdd(2))
        _ <- setDayCal(v, 1)
      yield Candidate(v.oid, v.vid, placeSteps(v))

    val visitor: IO[Candidate] =
      recordVisitorVisit(dusk).map((p, o, v) => Candidate(o, v, insertSlew(p, o, v, _, _)))

    val nightMinutes = (TimeSpan.between(dusk, dawn).toMilliseconds / 60_000L).toInt

    // Starts and lengths are coarse enough that visits often touch or start at
    // the same time.
    def check(candidates: List[Candidate], seed: Long, random: Random): IO[Unit] =
      val chosen = random.shuffle(candidates).take(random.nextInt(candidates.size + 1)).map: c =>
        val start = dusk.minutes(20 * random.between(-3, nightMinutes / 20 + 3))
        (c, start, start.minutes(20 * random.nextInt(8)))
      for
        _ <- reset
        _ <- chosen.traverse_((c, start, end) => c.place(start, end))
        _ <- chosen.traverse_((c, _, _) => runTimeAccounting(c.oid))
        c <- chosen.traverse((c, _, _) => visitFinalProgramTime(c.vid))
        e <- entries()
      yield
        val clue = s"seed $seed\n$chosen\n$e"
        e.foreach(x => assert(dusk <= x.start && x.start < x.end && x.end <= dawn, clue))
        e.zip(e.drop(1)).foreach((x, y) => assert(x.end <= y.start, clue))
        // With no visits that start before the night ends, there is nothing to report.
        if chosen.nonEmpty then
          assertEquals(seconds(e) + c.combineAll.toSeconds, TimeSpan.between(dusk, dawn).toSeconds, clue)
        else
          assertEquals(e, Nil)

    for
      cs   <- List(facility(1), facility(1), facility(1), facility(0), facility(0), failing, dayCal, dayCal, visitor, visitor).sequence
      // A new seed each run, so that the runs add up to many more nights than one
      // could afford.  A failure reports its seed: put it here to replay it.
      seed <- IO(Random.nextLong())
      r     = new Random(seed)
      _    <- List.fill(10)(()).traverse_(_ => check(cs, seed, r))
    yield ()

  // ---- The query ----

  // Entries: start of night (10m), no data (50m), gap (30m), gap (5m), end of night
  val nightWithEverything: IO[(VisitNode, VisitNode, VisitNode)] =
    for
      _ <- reset
      a <- facilityVisit(t(10), t(60), datasets = 0)
      b <- facilityVisit(t(90), t(120))
      c <- facilityVisit(t(125), dawn.minutes(-7))
    yield (a, b, c)

  val TotalsSelection: String =
    "totals { startOfNight { minutes } gap { minutes } endOfNight { minutes } unattributed { minutes } }"

  val expectedTotals: Json =
    json"""
      {
        "startOfNight": { "minutes": 10.000000 },
        "gap":          { "minutes": 35.000000 },
        "endOfNight":   { "minutes":  7.000000 },
        "unattributed": { "minutes": 50.000000 }
      }
    """

  test("the fields of each type"):
    nightWithEverything.flatMap: (a, b, _) =>
      expect(
        user     = staff,
        query    = unchargedTimesQuery(
          s"""
            matches {
              __typename
              category
              night { site date }
              interval { start end duration { minutes } }
              ... on UnchargedStartOfNight { followingEvent { eventType observation { id } } }
              ... on UnchargedGap {
                precedingEvent { eventType observation { id } ... on SequenceEvent { command } }
                followingEvent { eventType observation { id } ... on SequenceEvent { command } }
              }
              ... on UnattributedTime { reason visit { id instrument } }
            }
            hasMore
          """,
          where = """{ duration: { GTE: { minutes: 10 } } }""".some
        ),
        expected =
          val n = json"""{ "site": "GS", "date": ${date.toString} }"""
          def interval(start: Timestamp, end: Timestamp, minutes: BigDecimal) =
            json"""{ "start": $start, "end": $end, "duration": { "minutes": $minutes } }"""
          json"""
            {
              "unchargedTimes": {
                "matches": [
                  {
                    "__typename": "UnchargedStartOfNight",
                    "category": "START_OF_NIGHT",
                    "night": $n,
                    "interval": ${interval(dusk, t(10), BigDecimal("10.000000"))},
                    "followingEvent": { "eventType": "SEQUENCE", "observation": { "id": ${a.oid} } }
                  },
                  {
                    "__typename": "UnattributedTime",
                    "category": "UNATTRIBUTED",
                    "night": $n,
                    "interval": ${interval(t(10), t(60), BigDecimal("50.000000"))},
                    "reason": "NO_DATA",
                    "visit": { "id": ${a.vid}, "instrument": "GMOS_SOUTH" }
                  },
                  {
                    "__typename": "UnchargedGap",
                    "category": "GAP",
                    "night": $n,
                    "interval": ${interval(t(60), t(90), BigDecimal("30.000000"))},
                    "precedingEvent": { "eventType": "SEQUENCE", "observation": { "id": ${a.oid} }, "command": "STOP" },
                    "followingEvent": { "eventType": "SEQUENCE", "observation": { "id": ${b.oid} }, "command": "START" }
                  }
                ],
                "hasMore": false
              }
            }
          """.asRight
      )

  test("a night without visits has no visit"):
    for
      _ <- reset
      _ <- facilityVisit(dusk, t(60))
      d  = date.plusDays(1)
      _ <- expect(
             user     = staff,
             query    = unchargedTimesQuery("matches { ... on UnattributedTime { reason visit { id } } }", firstNight = d, lastNight = d),
             expected = json"""{ "unchargedTimes": { "matches": [ { "reason": "NO_VISITS", "visit": null } ] } }""".asRight
           )
    yield ()

  test("WHERE filters on category and duration"):
    nightWithEverything.flatMap: (a, b, c) =>
      val longGap  = Entry.gap(t(60), t(90), a.vid, b.vid)
      val shortGap = Entry.gap(t(120), t(125), b.vid, c.vid)
      assertIO(entries(where = """{ category: { EQ: GAP } }""".some), List(longGap, shortGap)) *>
      assertIO(entries(where = """{ category: { EQ: GAP }, duration: { GT: { minutes: 5 } } }""".some), List(longGap)) *>
      assertIO(entries(where = """{ duration: { LT: { minutes: 7 } } }""".some), List(shortGap)) *>
      assertIO(entries(where = """{ category: { IN: [START_OF_NIGHT, END_OF_NIGHT] } }""".some).map(_.map(_.kind)), List("START_OF_NIGHT", "END_OF_NIGHT"))

  test("LIMIT and hasMore, and totals that ignore LIMIT"):
    nightWithEverything *>
      List((1, true), (4, true), (5, false)).traverse_ : (limit, hasMore) =>
        query(staff, unchargedTimesQuery(s"$TotalsSelection matches { category } hasMore", limit = limit.some)).map: json =>
          val c = json.hcursor.downField("unchargedTimes")
          assertEquals(c.downField("matches").values.map(_.size), limit.some)
          assertEquals(c.downField("hasMore").as[Boolean], hasMore.asRight)
          assertEquals(c.downField("totals").focus, expectedTotals.some)

  def offsetAt(t: Timestamp): String    = s"""OFFSET_AT: "${t.isoFormat}""""
  def offsetAfter(t: Timestamp): String = s"""OFFSET_AFTER: "${t.isoFormat}""""

  test("OFFSET_AT and OFFSET_AFTER"):
    for
      _   <- nightWithEverything
      all <- entries()
      _   <- assertIO(entries(offset = offsetAt(t(60)).some), all.drop(2))
      // An entry starts at or after the time.
      _   <- assertIO(entries(offset = offsetAt(t(61)).some), all.drop(3))
      _   <- assertIO(entries(offset = offsetAfter(t(60)).some), all.drop(3))
      _   <- assertIO(entries(offset = offsetAfter(t(61)).some), all.drop(3))
      _   <- assertIO(entries(offset = offsetAfter(all.last.start).some), Nil)
      // With WHERE, the offset needn't be the start of a match.
      _   <- assertIO(entries(where = """{ category: { EQ: GAP } }""".some, offset = offsetAfter(dusk).some), all.filter(_.kind === "GAP"))
    yield assertEquals(all.size, 5)

  test("paging through the matches with OFFSET_AFTER, and totals that ignore it"):
    def page(after: Option[Timestamp]): IO[(List[Entry], Boolean, Option[Json])] =
      for
        j  <- query(staff, unchargedTimesQuery(s"$TotalsSelection $EntrySelection hasMore", limit = 2.some, offset = after.map(offsetAfter)))
        es <- entriesOf(j)
      yield
        val c = j.hcursor.downField("unchargedTimes")
        (es, c.downField("hasMore").as[Boolean].toOption.get, c.downField("totals").focus)

    def pages(after: Option[Timestamp], acc: List[Entry]): IO[List[Entry]] =
      page(after).flatMap: (es, hasMore, totals) =>
        assertEquals(totals, expectedTotals.some)
        if hasMore then pages(es.lastOption.map(_.start), acc ++ es) else (acc ++ es).pure[IO]

    for
      _   <- nightWithEverything
      all <- entries()
      _   <- assertIO(pages(None, Nil), all)
    yield ()

  test("paging with OFFSET_AFTER carries on into the following nights"):
    val lastNight = date.plusDays(2)
    def pages(after: Option[Timestamp], acc: List[Entry]): IO[List[Entry]] =
      entries(lastNight = lastNight, limit = 2.some, offset = after.map(offsetAfter)).flatMap: es =>
        if es.isEmpty then acc.pure[IO] else pages(es.lastOption.map(_.start), acc ++ es)
    for
      _   <- nightWithEverything
      all <- entries(lastNight = lastNight)
      _   <- assertIO(pages(None, Nil), all)
    yield
      // The night with visits, then two without.
      assertEquals(all.map(_.kind).takeRight(3), List("END_OF_NIGHT", "NO_VISITS", "NO_VISITS"))

  test("OFFSET_AT and OFFSET_AFTER may not both be given"):
    reset *>
      expect(
        user     = staff,
        query    = unchargedTimesQuery("matches { category }", offset = s"${offsetAt(dusk)} ${offsetAfter(dusk)}".some),
        expected = List("Expected at most one of OFFSET_AT, OFFSET_AFTER").asLeft
      )

  test("totals follow WHERE"):
    def totals(where: String, startOfNight: Int, gap: Int, endOfNight: Int, unattributed: Int): IO[Unit] =
      query(staff, unchargedTimesQuery(TotalsSelection, where = where.some)).map: json =>
        val c = json.hcursor.downFields("unchargedTimes", "totals")
        assertEquals(
          List("startOfNight", "gap", "endOfNight", "unattributed").traverse(f => c.downFields(f, "minutes").as[BigDecimal]),
          List(startOfNight, gap, endOfNight, unattributed).map(BigDecimal(_)).asRight
        )
    nightWithEverything *>
      totals("""{ category: { EQ: GAP } }""", 0, 35, 0, 0) *>
      totals("""{ category: { EQ: GAP }, duration: { GT: { minutes: 5 } } }""", 0, 30, 0, 0) *>
      totals("""{ duration: { GTE: { minutes: 10 } } }""", 10, 30, 0, 50) *>
      totals("""{ category: { NIN: [GAP, UNATTRIBUTED] } }""", 10, 0, 7, 0) *>
      totals("""{ category: { IN: [] } }""", 0, 0, 0, 0)

  test("totals count every one of several gaps of the same length"):
    for
      _ <- reset
      _ <- facilityVisit(dusk, t(10))
      _ <- facilityVisit(t(20), t(30))
      _ <- facilityVisit(t(40), t(50))
      _ <- facilityVisit(t(60), dawn)
      _ <- expect(
             user     = staff,
             query    = unchargedTimesQuery("totals { gap { minutes } }"),
             expected = json"""{ "unchargedTimes": { "totals": { "gap": { "minutes": 30.000000 } } } }""".asRight
           )
    yield ()

  test("filtered and overall totals in one request"):
    nightWithEverything *>
      expect(
        user     = staff,
        query    =
          s"""
            query {
              all:  unchargedTimes(site: GS, firstNight: "$date", lastNight: "$date") { totals { gap { minutes } } }
              long: unchargedTimes(site: GS, firstNight: "$date", lastNight: "$date", WHERE: { duration: { GT: { minutes: 5 } } }) { totals { gap { minutes } } }
            }
          """,
        expected = json"""
          {
            "all":  { "totals": { "gap": { "minutes": 35.000000 } } },
            "long": { "totals": { "gap": { "minutes": 30.000000 } } }
          }
        """.asRight
      )

  test("totals alone"):
    nightWithEverything *>
      expect(
        user     = staff,
        query    = unchargedTimesQuery(TotalsSelection),
        expected = json"""{ "unchargedTimes": { "totals": $expectedTotals } }""".asRight
      )

  test("totals over several nights"):
    for
      _ <- nightWithEverything
      j <- query(staff, unchargedTimesQuery("totals { gap { minutes } unattributed { minutes } }", lastNight = date.plusDays(2)))
    yield
      val idle = List(1, 2).foldMap: i =>
        val n = ObservingNight.fromSiteAndLocalDate(Site.GS, date.plusDays(i)).nauticalTwilight
        TimeSpan.between(n.start, n.end)
      val c = j.hcursor.downFields("unchargedTimes", "totals")
      assertEquals(c.downFields("gap", "minutes").as[BigDecimal], BigDecimal(35).asRight)
      assertEquals(c.downFields("unattributed", "minutes").as[BigDecimal], (idle.toMinutes + 50).asRight)

  // ---- Rejected requests ----

  def expectInvalid(firstNight: LocalDate, lastNight: LocalDate, message: String): IO[Unit] =
    expectOdbError(
      staff,
      unchargedTimesQuery("matches { category }", firstNight = firstNight, lastNight = lastNight),
      { case OdbError.InvalidArgument(Some(m)) if m.contains(message) => () }
    )

  test("the last night may not be before the first"):
    reset *> expectInvalid(date, date.minusDays(1), "The last night (2023-12-19) is before the first (2023-12-20).")

  test("nights outside of the twilight table are rejected"):
    reset *>
      expectInvalid(TwilightService.FirstNight.minusDays(1), date, "Uncharged time at GS is only known from 2023-01-01 to") *>
      expectInvalid(date, LocalDate.now.plusDays(TwilightService.DaysAhead + 5), "Uncharged time at GS is only known from 2023-01-01 to")

  test("only staff may ask"):
    reset *>
      List(pi, pi2).traverse_ : u =>
        expectOdbError(
          u,
          unchargedTimesQuery("matches { category }"),
          { case OdbError.NotAuthorized(id, _) if id === u.id => () }
        )
