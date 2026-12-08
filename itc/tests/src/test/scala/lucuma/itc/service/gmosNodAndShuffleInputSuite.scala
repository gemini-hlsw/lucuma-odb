// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.itc.service

// The nod & shuffle input of the GMOS spectroscopy modes, through the GraphQL API.
class gmosNodAndShuffleInputSuite extends GraphQLSuite:

  // Grackle prefixes a binding failure with the argument path
  private def rejected(mode: String): String =
    s"Argument 'input.mode.$mode.nodAndShuffle' is invalid: "

  private val SignalToNoise: String = "signalToNoise: { value: 100, at: { nanometers: 600 } }"
  private val TimeAndCount: String  =
    "timeAndCount: { time: { seconds: 840 }, count: 3, at: { nanometers: 600 } }"

  private def spectroscopyQuery(
    mode:             String,
    fpu:              String,
    grating:          String,
    exposureTimeMode: String,
    nodAndShuffle:    String
  ): String =
    s"""
      query {
        spectroscopy(input: {
          asterism: [
            {
              sourceProfile: {
                point: {
                  bandNormalized: {
                    sed: { stellarLibrary: O5_V }
                    brightnesses: [ { band: R, value: 12, units: AB_MAGNITUDE } ]
                  }
                }
              },
              radialVelocity: { kilometersPerSecond: 0 }
            }
          ],
          constraints: {
            imageQuality: { preset: POINT_THREE },
            cloudExtinction: { preset: POINT_FIVE },
            skyBackground: DARK,
            waterVapor: DRY,
            elevationRange: { airMass: { min: 1, max: 2 } }
          },
          mode: {
            $mode: {
              exposureTimeMode: { $exposureTimeMode },
              centralWavelength: { nanometers: 600 },
              fpu: { builtin: $fpu },
              grating: $grating,
              nodAndShuffle: $nodAndShuffle
            }
          }
        }) {
          targetTimes {
            ... on TargetIntegrationTime {
              band
            }
          }
        }
      }
    """

  private def north(exposureTimeMode: String, nodAndShuffle: String): String =
    spectroscopyQuery("gmosNSpectroscopy",
                      "LONG_SLIT_0_25",
                      "B1200_G5301",
                      exposureTimeMode,
                      nodAndShuffle
    )

  private def south(exposureTimeMode: String, nodAndShuffle: String): String =
    spectroscopyQuery("gmosSSpectroscopy",
                      "LONG_SLIT_0_25",
                      "B1200_G5321",
                      exposureTimeMode,
                      nodAndShuffle
    )

  test("nod & shuffle is accepted with either exposure time mode, at both sites"):
    val nodAndShuffle: String = "{ stepExposureTime: { seconds: 840 }, nodToSky: false }"
    queryErrors(north(SignalToNoise, nodAndShuffle), Nil) *>
      queryErrors(north(TimeAndCount, nodAndShuffle), Nil) *>
      queryErrors(south(SignalToNoise, nodAndShuffle), Nil) *>
      queryErrors(south(TimeAndCount, nodAndShuffle), Nil)

  test("a nod to sky is accepted"):
    queryErrors(north(SignalToNoise, "{ stepExposureTime: { seconds: 840 }, nodToSky: true }"), Nil)

  test("a null nod & shuffle is no nod & shuffle"):
    queryErrors(north(SignalToNoise, "null"), Nil)

  test("a step too short to leave any time on the target is rejected"):
    val message: String =
      "The nod & shuffle step exposure time is too short to have any time on the target."
    queryErrors(
      north(SignalToNoise, "{ stepExposureTime: { microseconds: 0 }, nodToSky: false }"),
      List(rejected("gmosNSpectroscopy") + message)
    ) *>
      queryErrors(
        south(SignalToNoise, "{ stepExposureTime: { microseconds: 1 }, nodToSky: true }"),
        List(rejected("gmosSSpectroscopy") + message)
      )
