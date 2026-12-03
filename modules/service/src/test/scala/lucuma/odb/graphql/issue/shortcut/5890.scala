// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql.issue.shortcut

import cats.data.NonEmptyChain
import cats.effect.IO
import cats.effect.Ref
import cats.syntax.either.*
import cats.syntax.option.*
import cats.syntax.traverse.*
import io.circe.Json
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.data.Zipper
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.Observation
import lucuma.core.model.Target
import lucuma.core.model.User
import lucuma.core.syntax.timespan.*
import lucuma.itc.AsterismIntegrationTimeOutcomes
import lucuma.itc.Error
import lucuma.itc.IntegrationTime
import lucuma.itc.TargetIntegrationTime
import lucuma.itc.TargetIntegrationTimeOutcome
import lucuma.itc.client.ClientCalculationResult
import lucuma.itc.client.ImagingInput
import lucuma.itc.client.ItcClient
import lucuma.itc.client.SpectroscopyInput
import lucuma.odb.graphql.OdbSuite
import lucuma.odb.graphql.TestUsers
import lucuma.odb.graphql.query.ObservingModeSetupOperations

// An acquisition target the ITC reports as too bright is imaged at the minimum
// exposure, and its S/N and peak pixel are the ones computed for that exposure.
class ShortCut_5890 extends OdbSuite with ObservingModeSetupOperations:

  val user: User = TestUsers.service(3)

  override val validUsers: List[User] =
    List(user)

  private val rerunFails: Ref[IO, Boolean] =
    Ref.unsafe(false)

  private val reruns: Ref[IO, List[ImagingInput]] =
    Ref.unsafe(Nil)

  // In S/N mode the first target is too bright; time and count always answers.
  override protected def itcClient: ItcClient[IO] =
    val base: ItcClient[IO] = super.itcClient
    new ItcClient[IO]:
      private def result(outcomes: List[Either[Error, TargetIntegrationTime]]): ClientCalculationResult =
        ClientCalculationResult(
          FakeItcVersions,
          AsterismIntegrationTimeOutcomes(NonEmptyChain.fromSeq(outcomes.map(TargetIntegrationTimeOutcome(_))).get)
        )

      private def success(input: ImagingInput, time: IntegrationTime): Either[Error, TargetIntegrationTime] =
        TargetIntegrationTime(
          Zipper.one(time),
          FakeBandOrLine,
          fakeSignalToNoiseAt(input.mode.exposureTimeMode.at).some,
          FakeItcCcds
        ).asRight

      override def imaging(input: ImagingInput, useCache: Boolean): IO[ClientCalculationResult] =
        input.mode.exposureTimeMode match
          case ExposureTimeMode.SignalToNoiseMode(_, _)          =>
            IO.pure:
              result:
                Error.SourceTooBright(BigDecimal(0.5)).asLeft ::
                  List.fill(input.asterism.length - 1)(success(input, FakeItcResult))
          case ExposureTimeMode.TimeAndCountMode(time, count, _) =>
            reruns.update(input :: _) *>
              rerunFails.get.flatMap:
                case true  => IO.raiseError(new RuntimeException("ITC unavailable"))
                case false => IO.pure(result(List.fill(input.asterism.length)(success(input, IntegrationTime(time, count)))))

      override def spectroscopy(input: SpectroscopyInput, useCache: Boolean): IO[ClientCalculationResult] =
        base.spectroscopy(input, useCache)

      override def spectroscopyIntegrationTimeAndGraphs(
        input:    lucuma.itc.client.SpectroscopyIntegrationTimeAndGraphsInput,
        useCache: Boolean = true
      ): IO[lucuma.itc.client.SpectroscopyIntegrationTimeAndGraphsResult] =
        base.spectroscopyIntegrationTimeAndGraphs(input, useCache)

      override def versions: IO[lucuma.itc.ItcVersions] =
        base.versions

  private def setup(targetCount: Int, fail: Boolean): IO[(Observation.Id, List[Target.Id])] =
    for
      _  <- rerunFails.set(fail)
      _  <- reruns.set(Nil)
      p  <- createProgramAs(user, "ShortCut 5890")
      ts <- (1 to targetCount).toList.traverse(_ => createTargetWithProfileAs(user, p))
      o  <- createGmosNorthLongSlitObservationAs(user, p, ts)
    yield (o, ts)

  private def query(oid: Observation.Id): String =
    s"""
      query {
        observation(observationId: "$oid") {
          itc {
            ... on ItcSpectroscopy {
              acquisition {
                selected {
                  targetId
                  exposureTime { seconds }
                  frameCount
                  signalToNoiseAt { single total }
                  peakPixel { flux adu }
                }
                all { targetId }
              }
            }
          }
        }
      }
    """

  private def expected(tid: Target.Id, all: List[Target.Id], signalToNoise: Json, peakPixel: Json): Json =
    json"""
      {
        "observation": {
          "itc": {
            "acquisition": {
              "selected": {
                "targetId": $tid,
                "exposureTime": { "seconds": 1.000000 },
                "frameCount": 1,
                "signalToNoiseAt": $signalToNoise,
                "peakPixel": $peakPixel
              },
              "all": ${all.map(t => Json.obj("targetId" -> t.asJson))}
            }
          }
        }
      }
    """

  private val FakeSignalToNoise: Json =
    json"""{ "single": 6.000, "total": 7.000 }"""

  private val FakePeakPixel: Json =
    Json.obj("flux" -> FakeItcPeakPixel.flux.asJson, "adu" -> FakeItcPeakPixel.adu.asJson)

  test("too bright: S/N and peak pixel come from the minimum exposure"):
    for
      (oid, ts) <- setup(1, fail = false)
      _         <- expect(user, query(oid), expected(ts.head, ts, FakeSignalToNoise, FakePeakPixel).asRight)
      rs        <- reruns.get
    yield
      assertEquals(
        rs.map(_.mode.exposureTimeMode).collect { case ExposureTimeMode.TimeAndCountMode(t, c, _) => (t, c.value) },
        List((1.secondTimeSpan, 1))
      )

  test("too bright: only the too bright targets are recomputed"):
    for
      (oid, ts) <- setup(2, fail = false)
      _         <- expect(user, query(oid), expected(ts.head, ts, FakeSignalToNoise, FakePeakPixel).asRight)
      rs        <- reruns.get
    yield assertEquals(rs.map(_.asterism.length), List(1))

  test("too bright: a failed recomputation keeps the minimum exposure without S/N"):
    for
      (oid, ts) <- setup(1, fail = true)
      _         <- expect(user, query(oid), expected(ts.head, ts, Json.Null, Json.Null).asRight)
    yield ()
