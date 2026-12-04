// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package query

import cats.effect.IO
import cats.syntax.all.*
import io.circe.Json
import io.circe.literal.*
import lucuma.core.enums.ObservingModeType
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.Target
import lucuma.core.model.User

class guideEnvironmentScorpio extends ExecutionTestSupport
                                with GuideEnvironmentSuite:

  override def createObservationAs(user: User, pid: Program.Id, tids: List[Target.Id]): IO[Observation.Id] =
    createObservationAs(user, pid, ObservingModeType.ScorpioLongSlit.some, tids*)

  private def probeQuery(oid: Observation.Id): String =
    s"""
      query {
        observation(observationId: "$oid") {
          targetEnvironment {
            guideEnvironment {
              posAngle { degrees }
              guideTargets {
                name
                probe
              }
            }
          }
        }
      }
    """

  private def pwfs2Result(posAngleDegrees: BigDecimal): Either[List[String], Json] =
    json"""
    {
      "observation": {
        "targetEnvironment": {
          "guideEnvironment": {
            "posAngle": {
              "degrees": $posAngleDegrees
            },
            "guideTargets": [
              {
                "name": "Gaia DR3 3219118640218737920",
                "probe": "PWFS2"
              }
            ]
          }
        }
      }
    }
    """.asRight

  // Imaging is not covered: its sequence cannot be generated yet, so the guide environment fails.
  private def observation(mode: ObservingModeType): IO[Observation.Id] =
    for
      p <- createProgramAs(pi)
      t <- createTargetWithProfileAs(pi, p)
      o <- createObservationAs(pi, p, mode.some, t)
      _ <- setObservationTimeAndDuration(pi, o, gaiaSuccess.some, fullTimeEstimate.some)
    yield o

  test("long slit sidereal target - AGS picks best star with PWFS2"):
    observation(ObservingModeType.ScorpioLongSlit).flatMap: oid =>
      expect(pi, probeQuery(oid), expected = pwfs2Result(BigDecimal("350.000000")))
