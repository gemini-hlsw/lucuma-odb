// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package query

import cats.effect.IO
import cats.syntax.either.*
import cats.syntax.functor.*
import cats.syntax.option.*
import cats.syntax.traverse.*
import eu.timepit.refined.types.numeric.PosInt
import io.circe.Json
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.enums.GmosAmpCount
import lucuma.core.enums.GmosAmpGain
import lucuma.core.enums.GmosAmpReadMode
import lucuma.core.enums.GmosDtax
import lucuma.core.enums.GmosNorthFilter
import lucuma.core.enums.GmosRoi
import lucuma.core.enums.GmosSouthFilter
import lucuma.core.enums.GmosXBinning
import lucuma.core.enums.GmosYBinning
import lucuma.core.enums.ObserveClass
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.Site
import lucuma.core.enums.StepGuideState
import lucuma.core.math.Offset
import lucuma.core.math.Wavelength
import lucuma.core.model.ImageQuality
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.Target
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.gmos.DynamicConfig.GmosNorth
import lucuma.core.model.sequence.gmos.GmosCcdMode
import lucuma.core.syntax.string.*
import lucuma.core.syntax.timespan.*
import lucuma.core.util.Enumerated
import lucuma.core.util.TimeSpan
import lucuma.itc.IntegrationTime
import lucuma.itc.client.ImagingInput
import lucuma.itc.client.InstrumentMode
import lucuma.odb.sequence.data.ProtoStep

class executionSciGmosNorthImaging extends ExecutionTestSupportForGmos:

  val Time120x06 = IntegrationTime(120.secondTimeSpan, PosInt.unsafeFrom( 6))
  val Time060x12 = IntegrationTime( 60.secondTimeSpan, PosInt.unsafeFrom(12))
  val Time030x30 = IntegrationTime( 30.secondTimeSpan, PosInt.unsafeFrom(30))

  // 120s x 6 in g, 60s x 12 in i, and 30s x 30 in Y
  override def fakeItcImagingResultFor(input: ImagingInput): Option[IntegrationTime] =
    input.mode match
      case InstrumentMode.GmosNorthImaging(_, f, _, _) =>
        f match
          case GmosNorthFilter.GPrime => Time120x06.some
          case GmosNorthFilter.IPrime => Time060x12.some
          case GmosNorthFilter.Y      => Time030x30.some
          case _                      => none

      case InstrumentMode.GmosSouthImaging(_, f, _, _) =>
        f match
          case GmosSouthFilter.GPrime => Time120x06.some
          case GmosSouthFilter.IPrime => Time060x12.some
          case GmosSouthFilter.Y      => Time030x30.some
          case _                      => none

      case _                                     =>
        none

  private def createObservation(
    pid:  Program.Id,
    tid:  Target.Id,
    site: Site
  )(
    mode: String
  ): IO[Observation.Id] =
    val req = site match
      case Site.GN => scienceRequirementsObject(ObservingModeType.GmosNorthImaging)
      case Site.GS => scienceRequirementsObject(ObservingModeType.GmosSouthImaging)

    query(
      user  = pi,
      query =
        s"""
          mutation {
            createObservation(input: {
            programId: ${pid.asJson}
              SET: {
                targetEnvironment: {
                  asterism: ${List(tid).asJson}
                }
                scienceRequirements: $req
                observingMode: $mode
                constraintSet: {
                  imageQuality: ${ImageQuality.Preset.PointEight.tag.toScreamingSnakeCase}
                }
              }
            }) {
              observation {
                id
              }
            }
          }
        """
    ).map(_.hcursor.downFields("createObservation", "observation", "id").require[Observation.Id])

  def enumerated(os: (Int, Int)*): String =
    val values = os.map: (p, q) =>
      s"""
        {
          offset: {
            p: { arcseconds: $p }
            q: { arcseconds: $q }
          }
        }
      """
    s"""
      enumerated: {
        values: ${values.mkString("[", ",", "]")}
      }
    """

  case class Step[L: Enumerated](
    filter:  L,
    time:    IntegrationTime,
    offset:  (Int, Int),
    obsClass: ObserveClass
  ):

    def toGmosNorthProtoStep(implicit ev: L =:= GmosNorthFilter): ProtoStep[GmosNorth] =
      ProtoStep(
        GmosNorth(
          time.exposureTime,
          GmosCcdMode(
            GmosXBinning.Two,
            GmosYBinning.Two,
            GmosAmpCount.Twelve,
            GmosAmpGain.Low,
            GmosAmpReadMode.Slow
          ),
          GmosDtax.Zero,
          GmosRoi.FullFrame,
          none,
          filter.asInstanceOf[GmosNorthFilter].some,
          none
        ),
        StepConfig.Science,
        TelescopeConfig(
          Offset.signedMicroarcseconds.reverseGet((
            offset._1.toLong * 1_000_000L,
            offset._2.toLong * 1_000_000L
          )),
          StepGuideState.Enabled,
          OffsetPurpose.Object
        ),
        obsClass
      )

    def withOffset(p: Int, q: Int): Step[L] =
      copy(offset = (p, q))

    def withClass(c: ObserveClass): Step[L] =
      copy(obsClass = c)

    def toJson(wavelength: L => Wavelength): Json =
      json"""
        {
          "instrumentConfig" : {
            "exposure" : { "seconds" : ${Json.fromBigDecimal(time.exposureTime.toSeconds)} },
            "readout" : {
              "xBin" : "TWO",
              "yBin" : "TWO",
              "ampReadMode": "SLOW",
              "ampGain": "LOW"
            },
            "roi" : "FULL_FRAME",
            "gratingConfig" : null,
            "filter" : ${Enumerated[L].tag(filter).toScreamingSnakeCase.asJson},
            "fpu" : null,
            "centralWavelength" : {
              "nanometers" : ${Json.fromBigDecimal(wavelength(filter).toNanometers.value.value)}
            }
          },
          "stepConfig" : { "stepType" : "SCIENCE" },
          "telescopeConfig" : {
            "offset" : {
              "p" : { "arcseconds" : ${Json.fromBigDecimal(BigDecimal(s"${offset._1}.000000"))} },
              "q" : { "arcseconds" : ${Json.fromBigDecimal(BigDecimal(s"${offset._1}.000000"))} }
            },
            "guiding" : "ENABLED"
          },
          "observeClass" : ${obsClass.tag.toScreamingSnakeCase},
          "breakpoint" : "DISABLED"
        }
      """

  object Step:
    def apply[L: Enumerated](filter: L, time: IntegrationTime): Step[L] =
      Step(filter, time, (0, 0), ObserveClass.Science)

  def atom[L](steps: Step[L]*)(w: L => Wavelength): Json =
    json"""{
      "description" : null,
      "observeClass" : "SCIENCE",
      "steps" : ${steps.map(_.toJson(w)).asJson}
    }"""

  def gnAtom(steps: Step[GmosNorthFilter]*): Json =
    atom[GmosNorthFilter](steps*)(_.wavelength)

  def expectedResult(
    atoms: List[Json]
  ): Json =
    Json.obj(
      "executionConfig" -> Json.obj(
        "gmosNorth" -> Json.obj(
          "science" -> Json.obj(
            "nextAtom" -> atoms.head,
            "possibleFuture" -> atoms.tail.asJson,
            "hasMore" -> false.asJson
          )
        )
      )
    )

  test("grouped, no offsets, no sky (INCREASING)"):
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createObservation(p, t, Site.GN):
          s"""{
            gmosNorthImaging: {
              variant: {
                grouped: {}
              }
              filters: [
                { filter: G_PRIME },
                { filter: I_PRIME },
                { filter: Y       }
              ]
            }
          }"""
      yield o

    val json: List[Json] = List(
      List.fill( 6)(gnAtom(Step(GmosNorthFilter.GPrime, Time120x06))) ++
      List.fill(12)(gnAtom(Step(GmosNorthFilter.IPrime, Time060x12))) ++
      List.fill(30)(gnAtom(Step(GmosNorthFilter.Y,      Time030x30)))
    ).flatten

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = gmosNorthScienceQuery(oid, 100.some),
        expected = expectedResult(json).asRight
      )

  test("grouped, no offsets, no sky (INCREASING), Unsplittable"):
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createObservation(p, t, Site.GN):
          s"""{
            gmosNorthImaging: {
              variant: {
                grouped: {}
              }
              filters: [
                { filter: G_PRIME },
                { filter: I_PRIME },
                { filter: Y       }
              ]
            }
          }"""
        _ <- setIsSplittableAs(pi, o, isSplittable = false)
      yield o

    val json: List[Json] = List(
      List.fill( 6)(gnAtom(Step(GmosNorthFilter.GPrime, Time120x06))) ++
      List.fill(12)(gnAtom(Step(GmosNorthFilter.IPrime, Time060x12))) ++
      List.fill(30)(gnAtom(Step(GmosNorthFilter.Y,      Time030x30)))
    ).flatten

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = gmosNorthScienceQuery(oid, 100.some),
        expected = expectedUnsplittableExecutionConfig(
          "gmosNorth",
          json.head,
          json.tail*
        ).asRight
      )

  test("grouped, no offsets, no sky (DECREASING)"):
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createObservation(p, t, Site.GN):
          s"""{
            gmosNorthImaging: {
              variant: {
                grouped: {
                  order: DECREASING
                }
              }
              filters: [
                { filter: G_PRIME },
                { filter: I_PRIME },
                { filter: Y       }
              ]
            }
          }"""
      yield o

    val json: List[Json] = List(
      List.fill(30)(gnAtom(Step(GmosNorthFilter.Y,      Time030x30))) ++
      List.fill(12)(gnAtom(Step(GmosNorthFilter.IPrime, Time060x12))) ++
      List.fill( 6)(gnAtom(Step(GmosNorthFilter.GPrime, Time120x06)))
    ).flatten

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = gmosNorthScienceQuery(oid, 100.some),
        expected = expectedResult(json).asRight
      )

  test("grouped, offsets, no sky"):
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createObservation(p, t, Site.GN):
          s"""{
            gmosNorthImaging: {
              variant: {
                grouped: {
                  pattern: { generators: [ {
                    ${enumerated((0 until 12).toList.fproduct(identity) *)}
                  } ], segments: [ { generator: 0, purpose: OBJECT } ] }
                }
              }
              filters: [
                { filter: G_PRIME },
                { filter: I_PRIME },
                { filter: Y       }
              ]
            }
          }"""
      yield o

    val g = (0 until  6).toList.map: n =>
      gnAtom(Step(GmosNorthFilter.GPrime, Time120x06).withOffset(n, n))
    val i = (0 until 12).toList.map: n =>
      gnAtom(Step(GmosNorthFilter.IPrime, Time060x12).withOffset(n, n))
    val y = (0 until 12).toList.map: n =>
      gnAtom(Step(GmosNorthFilter.Y,      Time030x30).withOffset(n, n))

    val json: List[Json] = g ++ i ++ y ++ y ++ y.take(6)

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = gmosNorthScienceQuery(oid, 100.some),
        expected = expectedResult(json).asRight
      )

  test("grouped, offsets, exposuresPerOffset"):
    // With exposuresPerOffset = 3 each object offset position gets three
    // consecutive exposures.  The filter with the most exposures is Y (30), so
    // the generator produces ceil(30 / 3) = 10 distinct offset positions
    // (0..9), each visited three times; shorter filters take a prefix.
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createObservation(p, t, Site.GN):
          s"""{
            gmosNorthImaging: {
              variant: {
                grouped: {
                  pattern: { generators: [ {
                    ${enumerated((0 until 12).toList.fproduct(identity) *)}
                  } ], segments: [ { generator: 0, purpose: OBJECT } ] }
                  exposuresPerOffset: 3
                }
              }
              filters: [
                { filter: G_PRIME },
                { filter: I_PRIME },
                { filter: Y       }
              ]
            }
          }"""
      yield o

    def grouped(f: GmosNorthFilter, t: IntegrationTime, positions: Int): List[Json] =
      (0 until positions).toList.flatMap(n => List.fill(3)(n)).map: n =>
        gnAtom(Step(f, t).withOffset(n, n))

    // 6 exposures -> 2 positions, 12 -> 4 positions, 30 -> 10 positions.
    val json: List[Json] =
      grouped(GmosNorthFilter.GPrime, Time120x06,  2) ++
      grouped(GmosNorthFilter.IPrime, Time060x12,  4) ++
      grouped(GmosNorthFilter.Y,      Time030x30, 10)

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = gmosNorthScienceQuery(oid, 100.some),
        expected = expectedResult(json).asRight
      )

  test("grouped, offsets, exposuresPerOffset far exceeding the exposure count"):
    // There is no ceiling on exposuresPerOffset.  Any value at or above a
    // filter's exposure count simply takes all of that filter's exposures at
    // the first offset position.
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createObservation(p, t, Site.GN):
          s"""{
            gmosNorthImaging: {
              variant: {
                grouped: {
                  pattern: { generators: [ {
                    ${enumerated((0 until 2).toList.fproduct(identity) *)}
                  } ], segments: [ { generator: 0, purpose: OBJECT } ] }
                  exposuresPerOffset: 1000000000
                }
              }
              filters: [
                { filter: G_PRIME },
                { filter: I_PRIME },
                { filter: Y       }
              ]
            }
          }"""
      yield o

    val json: List[Json] =
      List(
        GmosNorthFilter.GPrime -> Time120x06,
        GmosNorthFilter.IPrime -> Time060x12,
        GmosNorthFilter.Y      -> Time030x30
      ).flatMap: (f, t) =>
        List.fill(t.frameCount.value)(gnAtom(Step(f, t).withOffset(0, 0)))

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = gmosNorthScienceQuery(oid, 100.some),
        expected = expectedResult(json).asRight
      )

  test("grouped, no offsets, sky"):
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createObservation(p, t, Site.GN):
          s"""{
            gmosNorthImaging: {
              variant: {
                grouped: {
                  pattern: { generators: [ {}, {
                    ${enumerated((0 until 2).toList.fproduct(identity) *)}
                  }, {
                    ${enumerated((0 until 2).toList.fproduct(identity) *)}
                  } ], segments: [ { generator: 1, purpose: SKY, count: 2 }, { generator: 0, purpose: OBJECT }, { generator: 2, purpose: SKY, count: 2 } ] }
                }
              }
              filters: [
                { filter: G_PRIME },
                { filter: I_PRIME },
                { filter: Y       }
              ]
            }
          }"""
      yield o

    def mkAtom(f: GmosNorthFilter, t: IntegrationTime): Json =
      gnAtom(
        (
          Step(f, t).withOffset(0, 0).withClass(ObserveClass.Science) ::
          Step(f, t).withOffset(1, 1).withClass(ObserveClass.Science) ::
          List.fill(t.frameCount.value)(Step(f, t)).appendedAll:
            List(
              Step(f, t).withOffset(0, 0).withClass(ObserveClass.Science),
              Step(f, t).withOffset(1, 1).withClass(ObserveClass.Science)
            )
        )*
      )

    val g = mkAtom(GmosNorthFilter.GPrime, Time120x06)
    val i = mkAtom(GmosNorthFilter.IPrime, Time060x12)
    val y = mkAtom(GmosNorthFilter.Y,      Time030x30)

    val json: List[Json] = List(g, i, y)

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = gmosNorthScienceQuery(oid, 100.some),
        expected = expectedResult(json).asRight
      )

  test("grouped, repeating pattern: two object positions then one sky"):
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createObservation(p, t, Site.GN):
          s"""{
            gmosNorthImaging: {
              variant: {
                grouped: {
                  pattern: {
                    generators: [ { ${enumerated((5, 5), (6, 6))} }, { ${enumerated((0, 0), (1, 1))} } ]
                    segments: [
                      { generator: 0, purpose: OBJECT, count: 2 },
                      { generator: 1, purpose: SKY, count: 1 }
                    ]
                  }
                }
              }
              filters: [ { filter: G_PRIME } ]
            }
          }"""
      yield o

    val f = GmosNorthFilter.GPrime
    val t = Time120x06

    // Six exposures: three cycles, one atom each.  The sky list carries on
    // from one cycle to the next and wraps.
    def cycle(sky: Int): Json =
      gnAtom(
        Step(f, t).withOffset(5, 5),
        Step(f, t).withOffset(6, 6),
        Step(f, t).withOffset(sky, sky).withClass(ObserveClass.Science)
      )

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = gmosNorthScienceQuery(oid, 100.some),
        expected = expectedResult(List(cycle(0), cycle(1), cycle(0))).asRight
      )

  test("interleaved, no offsets, no sky"):
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createObservation(p, t, Site.GN):
          s"""{
            gmosNorthImaging: {
              variant: {
                interleaved: {}
              }
              filters: [
                { filter: G_PRIME },
                { filter: I_PRIME },
                { filter: Y       }
              ]
            }
          }"""
      yield o

    val oneGroup: List[Json] = List(
      gnAtom(Step(GmosNorthFilter.GPrime, Time120x06)),
      gnAtom(Step(GmosNorthFilter.IPrime, Time060x12)),
      gnAtom(Step(GmosNorthFilter.IPrime, Time060x12)),
      gnAtom(Step(GmosNorthFilter.Y,      Time030x30)),
      gnAtom(Step(GmosNorthFilter.Y,      Time030x30)),
      gnAtom(Step(GmosNorthFilter.Y,      Time030x30)),
      gnAtom(Step(GmosNorthFilter.Y,      Time030x30)),
      gnAtom(Step(GmosNorthFilter.Y,      Time030x30))
    )

    val json: List[Json] = List.fill(6)(oneGroup).flatten

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = gmosNorthScienceQuery(oid, 100.some),
        expected = expectedResult(json).asRight
      )

  test("interleaved, offsets, no sky"):
    val mode =
      s"""{
        gmosNorthImaging: {
          variant: {
            interleaved: {
              pattern: { generators: [ {
                ${enumerated((0 until 48).toList.fproduct(identity) *)}
              } ], segments: [ { generator: 0, purpose: OBJECT } ] }
            }
          }
          filters: [
            { filter: G_PRIME },
            { filter: I_PRIME },
            { filter: Y       }
          ]
        }
      }"""

    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createObservation(p, t, Site.GN)(mode)
      yield o

    // Every filter starts at the first offset: group i takes G's position i,
    // I's next two and Y's next five.
    def oneGroup(i: Int): List[Json] =
      List(gnAtom(Step(GmosNorthFilter.GPrime, Time120x06).withOffset(i, i)))                             ++
      (0 to 1).toList.map(j => gnAtom(Step(GmosNorthFilter.IPrime, Time060x12).withOffset(2*i+j, 2*i+j))) ++
      (0 to 4).toList.map(j => gnAtom(Step(GmosNorthFilter.Y,      Time030x30).withOffset(5*i+j, 5*i+j)))

    val json: List[Json] = (0 until 6).toList.flatMap(oneGroup)

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = gmosNorthScienceQuery(oid, 100.some),
        expected = expectedResult(json).asRight
      )

  // `size` consecutive exposures in one filter at a single offset position.
  private def stop(f: GmosNorthFilter, t: IntegrationTime, size: Int, offset: Int): List[Json] =
    List.fill(size)(gnAtom(Step(f, t).withOffset(offset, offset)))

  private def interleavedMode(offsetCount: Int, exposuresPerOffset: Int): String =
    s"""{
      gmosNorthImaging: {
        variant: {
          interleaved: {
            pattern: { generators: [ {
              ${enumerated((0 until offsetCount).toList.fproduct(identity) *)}
            } ], segments: [ { generator: 0, purpose: OBJECT } ] }
            exposuresPerOffset: $exposuresPerOffset
          }
        }
        filters: [
          { filter: G_PRIME },
          { filter: I_PRIME },
          { filter: Y       }
        ]
      }
    }"""

  test("interleaved, offsets, exposuresPerOffset"):
    // With 2 exposures per offset, G (6), I (12) and Y (30) need 3, 6 and 15
    // offset positions.  The shortest filter sets the group count (3), so each
    // group holds 1 G stop, 2 I stops and 5 Y stops -- the same shape as the
    // one-exposure-per-offset case, with every position doubled up.  Every
    // filter starts at the first offset.
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createObservation(p, t, Site.GN)(interleavedMode(24, 2))
      yield o

    def oneGroup(i: Int): List[Json] =
      stop(GmosNorthFilter.GPrime, Time120x06, 2, i)                                       ++
      (0 to 1).toList.flatMap(j => stop(GmosNorthFilter.IPrime, Time060x12, 2, 2*i + j))  ++
      (0 to 4).toList.flatMap(j => stop(GmosNorthFilter.Y,      Time030x30, 2, 5*i + j))

    val json: List[Json] = (0 until 3).toList.flatMap(oneGroup)

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = gmosNorthScienceQuery(oid, 100.some),
        expected = expectedResult(json).asRight
      )

  test("interleaved, offsets, exposuresPerOffset, short final positions"):
    // With 4 exposures per offset, G (6) needs 2 positions (4 + 2), I (12)
    // needs 3 (4 + 4 + 4) and Y (30) needs 8 (7 x 4 + 2).  That gives 2 groups,
    // with I's odd position falling in the first.  Each filter's final position
    // is short so that the ITC exposure counts are honored exactly.
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createObservation(p, t, Site.GN)(interleavedMode(13, 4))
      yield o

    val group0: List[Json] =
      stop(GmosNorthFilter.GPrime, Time120x06, 4, 0) ++
      stop(GmosNorthFilter.IPrime, Time060x12, 4, 0) ++
      stop(GmosNorthFilter.IPrime, Time060x12, 4, 1) ++
      (0 to 3).toList.flatMap(j => stop(GmosNorthFilter.Y, Time030x30, 4, j))

    val group1: List[Json] =
      stop(GmosNorthFilter.GPrime, Time120x06, 2, 1) ++
      stop(GmosNorthFilter.IPrime, Time060x12, 4, 2) ++
      stop(GmosNorthFilter.Y,      Time030x30, 4, 4) ++
      stop(GmosNorthFilter.Y,      Time030x30, 4, 5) ++
      stop(GmosNorthFilter.Y,      Time030x30, 4, 6) ++
      stop(GmosNorthFilter.Y,      Time030x30, 2, 7)

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = gmosNorthScienceQuery(oid, 100.some),
        expected = expectedResult(group0 ++ group1).asRight
      )

  test("interleaved, offsets, exposuresPerOffset far exceeding the exposure count"):
    // Every filter fits in a single stop, so there is one group with each
    // filter's exposures at the first offset position.
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createObservation(p, t, Site.GN)(interleavedMode(3, Int.MaxValue))
      yield o

    val json: List[Json] =
      stop(GmosNorthFilter.GPrime, Time120x06,  6, 0) ++
      stop(GmosNorthFilter.IPrime, Time060x12, 12, 0) ++
      stop(GmosNorthFilter.Y,      Time030x30, 30, 0)

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = gmosNorthScienceQuery(oid, 100.some),
        expected = expectedResult(json).asRight
      )

  test("interleaved, no offsets, sky"):
    val mode =
      s"""{
        gmosNorthImaging: {
          variant: {
            interleaved: {
              pattern: { generators: [ {}, {
                ${enumerated((100, 100), (200, 200))}
              }, {
                ${enumerated((100, 100), (200, 200))}
              } ], segments: [ { generator: 1, purpose: SKY, count: 2 }, { generator: 0, purpose: OBJECT }, { generator: 2, purpose: SKY, count: 2 } ] }
            }
          }
          filters: [
            { filter: G_PRIME },
            { filter: I_PRIME }
          ]
        }
      }"""

    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createObservation(p, t, Site.GN)(mode)
      yield o

    val oneGroup: Json =
      gnAtom(
        Step(GmosNorthFilter.GPrime, Time120x06).withOffset(100, 100).withClass(ObserveClass.Science),
        Step(GmosNorthFilter.GPrime, Time120x06).withOffset(200, 200).withClass(ObserveClass.Science),
        Step(GmosNorthFilter.IPrime, Time060x12).withOffset(100, 100).withClass(ObserveClass.Science),
        Step(GmosNorthFilter.IPrime, Time060x12).withOffset(200, 200).withClass(ObserveClass.Science),
        Step(GmosNorthFilter.GPrime, Time120x06),
        Step(GmosNorthFilter.IPrime, Time060x12),
        Step(GmosNorthFilter.IPrime, Time060x12),
        Step(GmosNorthFilter.IPrime, Time060x12).withOffset(200, 200).withClass(ObserveClass.Science),
        Step(GmosNorthFilter.IPrime, Time060x12).withOffset(100, 100).withClass(ObserveClass.Science),
        Step(GmosNorthFilter.GPrime, Time120x06).withOffset(200, 200).withClass(ObserveClass.Science),
        Step(GmosNorthFilter.GPrime, Time120x06).withOffset(100, 100).withClass(ObserveClass.Science),
      )

    val json: List[Json] = List.fill(6)(oneGroup)

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = gmosNorthScienceQuery(oid, 100.some),
        expected = expectedResult(json).asRight
      )

  private def preImagingMode(exposuresPerOffset: Option[Int]): String =
    s"""{
      gmosNorthImaging: {
        variant: {
          preImaging: {
            offset1: {
              p: { arcseconds: 1 }
              q: { arcseconds: 1 }
            }
            offset2: {
              p: { arcseconds: 2 }
              q: { arcseconds: 2 }
            }
            offset3: {
              p: { arcseconds: 3 }
              q: { arcseconds: 3 }
            }
            offset4: {
              p: { arcseconds: 4 }
              q: { arcseconds: 4 }
            }
            ${exposuresPerOffset.fold("")(k => s"exposuresPerOffset: $k")}
          }
        }
        filters: [
          { filter: G_PRIME },
          { filter: I_PRIME }
        ]
      }
    }"""

  test("preImaging"):
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createObservation(p, t, Site.GN)(preImagingMode(none))
      yield o

    // Pre-imaging would usually be done with a TimeAndCount mode with exactly
    // 4 exposures, but it should work with the other modes anyway.

    val g: List[Json] = List(
      gnAtom(Step(GmosNorthFilter.GPrime, Time120x06).withOffset(1, 1)),
      gnAtom(Step(GmosNorthFilter.GPrime, Time120x06).withOffset(2, 2)),
      gnAtom(Step(GmosNorthFilter.GPrime, Time120x06).withOffset(3, 3)),
      gnAtom(Step(GmosNorthFilter.GPrime, Time120x06).withOffset(4, 4)),
      gnAtom(Step(GmosNorthFilter.GPrime, Time120x06).withOffset(1, 1)),
      gnAtom(Step(GmosNorthFilter.GPrime, Time120x06).withOffset(2, 2))
    )

    val i: List[Json] = List(
      gnAtom(Step(GmosNorthFilter.IPrime, Time060x12).withOffset(1, 1)),
      gnAtom(Step(GmosNorthFilter.IPrime, Time060x12).withOffset(2, 2)),
      gnAtom(Step(GmosNorthFilter.IPrime, Time060x12).withOffset(3, 3)),
      gnAtom(Step(GmosNorthFilter.IPrime, Time060x12).withOffset(4, 4)),
      gnAtom(Step(GmosNorthFilter.IPrime, Time060x12).withOffset(1, 1)),
      gnAtom(Step(GmosNorthFilter.IPrime, Time060x12).withOffset(2, 2)),
      gnAtom(Step(GmosNorthFilter.IPrime, Time060x12).withOffset(3, 3)),
      gnAtom(Step(GmosNorthFilter.IPrime, Time060x12).withOffset(4, 4)),
      gnAtom(Step(GmosNorthFilter.IPrime, Time060x12).withOffset(1, 1)),
      gnAtom(Step(GmosNorthFilter.IPrime, Time060x12).withOffset(2, 2)),
      gnAtom(Step(GmosNorthFilter.IPrime, Time060x12).withOffset(3, 3)),
      gnAtom(Step(GmosNorthFilter.IPrime, Time060x12).withOffset(4, 4))
    )

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = gmosNorthScienceQuery(oid, 100.some),
        expected = expectedResult(g ++ i).asRight
      )

  test("preImaging, exposuresPerOffset"):
    // With exposuresPerOffset = 3, I' (12 exposures) takes three at each of the
    // four positions while G' (6 exposures) needs only the first two.
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createObservation(p, t, Site.GN)(preImagingMode(3.some))
      yield o

    def preImaging(f: GmosNorthFilter, t: IntegrationTime, positions: Int): List[Json] =
      (1 to positions).toList.flatMap(n => List.fill(3)(n)).map: n =>
        gnAtom(Step(f, t).withOffset(n, n))

    val json: List[Json] =
      preImaging(GmosNorthFilter.GPrime, Time120x06, 2) ++
      preImaging(GmosNorthFilter.IPrime, Time060x12, 4)

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = gmosNorthScienceQuery(oid, 100.some),
        expected = expectedResult(json).asRight
      )

  test("digest"):
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createObservation(p, t, Site.GN):
          s"""{
            gmosNorthImaging: {
              variant: {
                grouped: {
                  pattern: { generators: [ {
                    ${enumerated((0 until 4).toList.fproduct(identity) *)}
                  } ], segments: [ { generator: 0, purpose: OBJECT } ] }
                }
              }
              filters: [
                { filter: G_PRIME },
                { filter: I_PRIME },
                { filter: Y       }
              ]
            }
          }"""
        _ <- runObscalcUpdate(p, o)
      yield o

    val expected: Json =
      json"""
        {
          "observation" : {
            "execution" : {
              "digest" : {
                "state" : "READY",
                "value" : {
                  "science" : {
                    "atomCount" : 48,
                    "telescopeConfigs" : [
                      {
                        "guiding" : "ENABLED",
                        "offset" : {
                          "p" : { "microarcseconds" : 0 },
                          "q" : { "microarcseconds" : 0 }
                        }
                      },
                      {
                        "guiding" : "ENABLED",
                        "offset" : {
                          "p" : { "microarcseconds" : 1000000 },
                          "q" : { "microarcseconds" : 1000000 }
                        }
                      },
                      {
                        "guiding" : "ENABLED",
                        "offset" : {
                          "p" : { "microarcseconds" : 2000000 },
                          "q" : { "microarcseconds" : 2000000 }
                        }
                      },
                      {
                        "guiding" : "ENABLED",
                        "offset" : {
                          "p" : { "microarcseconds" : 3000000 },
                          "q" : { "microarcseconds" : 3000000 }
                        }
                      }
                    ]
                  }
                }
              }
            }
          }
        }
      """

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = s"""
          query {
            observation(observationId: "$oid") {
              execution {
                digest {
                  state
                  value {
                    science {
                      atomCount
                      telescopeConfigs {
                        guiding
                        offset {
                          p { microarcseconds }
                          q { microarcseconds }
                        }
                      }
                    }
                  }
                }
              }
            }
          }
        """,
        expected = expected.asRight
      )

  test("execute first step"):
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createObservation(p, t, Site.GN):
          s"""{
            gmosNorthImaging: {
              variant: {
                grouped: {}
              }
              filters: [
                { filter: G_PRIME },
                { filter: I_PRIME },
                { filter: Y       }
              ]
            }
          }"""

        v <- recordVisitAs(serviceUser, o)
        s <- firstScienceStepId(serviceUser, o)
        _  <- addEndStepEvent(s, v)
      yield o

    val json: List[Json] = List(
      List.fill( 5)(gnAtom(Step(GmosNorthFilter.GPrime, Time120x06))) ++
      List.fill(12)(gnAtom(Step(GmosNorthFilter.IPrime, Time060x12))) ++
      List.fill(30)(gnAtom(Step(GmosNorthFilter.Y,      Time030x30)))
    ).flatten

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = gmosNorthScienceQuery(oid, 100.some),
        expected = expectedResult(json).asRight
      )

  test("execute first filter"):
    val setup: IO[Observation.Id] =
      for
        p  <- createProgram
        t  <- createTargetWithProfileAs(pi, p)
        o  <- createObservation(p, t, Site.GN):
          s"""{
            gmosNorthImaging: {
              variant: {
                grouped: {}
              }
              filters: [
                { filter: G_PRIME },
                { filter: I_PRIME },
                { filter: Y       }
              ]
            }
          }"""

        v  <- recordVisitAs(serviceUser, o)
        ss <- scienceStepIds(serviceUser, o)
        _  <- ss.take(6).traverse(sid => addEndStepEvent(sid, v))
      yield o

    val json: List[Json] = List(
      List.fill(12)(gnAtom(Step(GmosNorthFilter.IPrime, Time060x12))) ++
      List.fill(30)(gnAtom(Step(GmosNorthFilter.Y,      Time030x30)))
    ).flatten

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = gmosNorthScienceQuery(oid, 100.some),
        expected = expectedResult(json).asRight
      )