// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package feature

import cats.effect.IO
import cats.syntax.all.*
import io.circe.Decoder
import io.circe.Json
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.GroupTimingType
import lucuma.core.enums.ScienceBand
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.odb.graphql.query.ExecutionTestSupport

trait TelluricCalibrationsTestSupport:
  self: ExecutionTestSupport =>

  case class ObsInfo(id: Observation.Id, groupId: Option[Group.Id], groupIndex: Option[Int], calibrationRole: Option[CalibrationRole]) derives Decoder

  protected def setExposureTime(oid: Observation.Id, totalMinutes: Int, count: Int = 6): IO[Unit] =
    val perExposureMinutes = totalMinutes / count
    query(
      pi,
      s"""mutation {
        updateObservations(input: {
          WHERE: { id: { EQ: "$oid" } }
          SET: {
            observingMode: {
              flamingos2LongSlit: {
                exposureTimeMode: {
                  timeAndCount: {
                    time: { minutes: $perExposureMinutes },
                    count: $count,
                    at: { nanometers: 1390 }
                  }
                }
              }
            }
          }
        }) {
          observations { id }
        }
      }"""
    ).void

  protected def queryObservation(oid: Observation.Id): IO[ObsInfo] =
    query(
      serviceUser,
      s"""query {
            observation(observationId: "$oid") {
              id
              groupId
              groupIndex
              calibrationRole
            }
          }"""
    ).flatMap { c =>
      c.hcursor.downField("observation").as[ObsInfo]
        .leftMap(f => new RuntimeException(f.message))
        .liftTo[IO]
    }

  protected def queryScienceBand(oid: Observation.Id): IO[Option[ScienceBand]] =
    query(
      serviceUser,
      s"""query {
            observation(observationId: "$oid") {
              scienceBand
            }
          }"""
    ).flatMap: c =>
      c.hcursor.downFields("observation", "scienceBand").as[Option[ScienceBand]]
        .leftMap(f => new RuntimeException(f.message))
        .liftTo[IO]

  protected def queryObservationExists(oid: Observation.Id): IO[Boolean] =
    query(
      serviceUser,
      s"""query {
            observation(observationId: "$oid") {
              id
            }
          }"""
    ).map(_.hcursor.downField("observation").as[ObsInfo].isRight)

  protected def queryObservationsInGroup(gid: Group.Id): IO[List[ObsInfo]] =
    query(
      serviceUser,
      s"""query {
            group(groupId: "$gid") {
              elements {
                observation {
                  id
                  groupId
                  groupIndex
                  calibrationRole
                }
              }
            }
          }"""
    ).map: c =>
      c.hcursor
        .downField("group")
        .downField("elements")
        .values
        .toList
        .flatten
        .flatMap(_.hcursor.downField("observation").as[Option[ObsInfo]].toOption)
        .flatten

  // The calibrations in the science observation's calibration group.
  protected def calibrationObservationsFor(oid: Observation.Id, calibrationRole: CalibrationRole): IO[List[Observation.Id]] =
    queryObservation(oid).flatMap: obs =>
      obs.groupId.foldMapM: gid =>
        queryObservationsInGroup(gid).map(_.filter(_.calibrationRole.exists(_ === calibrationRole)).map(_.id))

  protected def calibrationObservationFor(oid: Observation.Id, calibrationRole: CalibrationRole): IO[Option[Observation.Id]] =
    calibrationObservationsFor(oid, calibrationRole).map(_.headOption)

  protected def queryGroupExists(gid: Group.Id): IO[Boolean] =
    query(
      serviceUser,
      s"""query {
            group(groupId: "$gid") {
              id
            }
          }"""
    ).map(_.hcursor.downField("group").focus.exists(!_.isNull))

  case class GroupNameAndRoles(name: String, calibrationRoles: List[CalibrationRole]) derives Decoder

  protected def queryGroupNameAndRoles(gid: Group.Id): IO[GroupNameAndRoles] =
    query(
      serviceUser,
      s"""query {
            group(groupId: "$gid") {
              name
              calibrationRoles
            }
          }"""
    ).flatMap: c =>
      c.hcursor.downField("group").as[GroupNameAndRoles].leftMap(f => new RuntimeException(f.message)).liftTo[IO]

  protected def queryGroupTiming(gid: Group.Id): IO[GroupTimingType] =
    query(
      serviceUser,
      s"""query {
            group(groupId: "$gid") {
              constraints { ... on AndGroupConstraints { timing { type } } }
            }
          }"""
    ).map(_.hcursor.downFields("group", "constraints", "timing", "type").require[GroupTimingType])

  protected def queryCalibrationsWithRole(pid: Program.Id, calibrationRole: CalibrationRole): IO[List[Observation.Id]] =
    query(
      serviceUser,
      s"""query {
            observations(WHERE: { program: { id: { EQ: "$pid" } }, calibrationRole: { EQ: ${calibrationRole.tag.toUpperCase} } }) {
              matches { id }
            }
          }"""
    ).flatMap: c =>
      c.hcursor.downFields("observations", "matches").as[List[Json]]
        .flatMap(_.traverse(_.hcursor.downField("id").as[Observation.Id]))
        .leftMap(f => new RuntimeException(f.message))
        .liftTo[IO]
