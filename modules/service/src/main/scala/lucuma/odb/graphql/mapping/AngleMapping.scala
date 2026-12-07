// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mapping

import cats.syntax.all.*
import grackle.Cursor
import grackle.Path
import grackle.Result
import grackle.skunk.SkunkMapping
import lucuma.core.math.Angle
import lucuma.core.math.Coordinates
import lucuma.core.math.Declination
import lucuma.core.math.HourAngle
import lucuma.core.math.RightAscension
import lucuma.odb.graphql.table.ArchiveDuplicationView
import lucuma.odb.graphql.table.ArchiveMatchView
import lucuma.odb.graphql.table.ChronConditionsEntryView
import lucuma.odb.graphql.table.ConfigurationRequestView
import lucuma.odb.graphql.table.ImagingConfigOptionTable
import lucuma.odb.graphql.table.ObservationView
import lucuma.odb.graphql.table.SpectroscopyConfigOptionTable
import lucuma.odb.graphql.table.TelescopeConfigGeneratorView
import lucuma.odb.graphql.table.VisitorTable
import lucuma.odb.graphql.util.MappingExtras
import lucuma.odb.json.angle.query.given

trait AngleMapping[F[_]] extends ObservationView[F]
                            with ChronConditionsEntryView[F]
                            with ImagingConfigOptionTable[F]
                            with TelescopeConfigGeneratorView[F]
                            with SpectroscopyConfigOptionTable[F]
                            with VisitorTable[F]
                            with ConfigurationRequestView[F]
                            with ArchiveDuplicationView[F]
                            with ArchiveMatchView[F]
                            with MappingExtras[F] {

  private val µPerMilli: Long = 1000L
  private val µPerSec: Long   = 1000L * µPerMilli
  private val µPerMin: Long   =   60L * µPerSec
  private val µPerUnit: Long  =   60L * µPerMin

  private def angleToTime(µs: Long): Angle => BigDecimal = angleToArc(µs * 15)
  private def angleToArc(µas: Long)(a: Angle): BigDecimal = BigDecimal(a.toMicroarcseconds) / µas

  private def angleMappingAtPath(
    path: Path,
    valueColumn: ColumnRef,
    idColumns: ColumnRef*
  ): ObjectMapping =
    computedAngleMappingAtPath(path, List(SqlField("value", valueColumn, hidden = true)), idColumns*)

  /**
   * An angle whose `value` is derived rather than read straight from a column.
   * `valueFields` supplies the hidden `value` field along with whatever it is
   * computed from.
   */
  private def computedAngleMappingAtPath(
    path: Path,
    valueFields: List[FieldMapping],
    idColumns: ColumnRef*
  ): ObjectMapping =
    ObjectMapping(path)(
      (idColumns.toList.zipWithIndex.map { (ref, idx) =>
        SqlField(s"synthetic_id$idx", ref, key = true, hidden = true)
      }) ++ valueFields ++ angleUnitFields*
    )

  private lazy val angleUnitFields: List[FieldMapping] =
    List(
      FieldRef[Angle]("value").as("microarcseconds", _.toMicroarcseconds),
      FieldRef[Angle]("value").as("microseconds", angleToTime(1L)),
      FieldRef[Angle]("value").as("milliarcseconds", angleToArc(µPerMilli)),
      FieldRef[Angle]("value").as("milliseconds", angleToTime(µPerMilli)),
      FieldRef[Angle]("value").as("arcseconds", angleToArc(µPerSec)),
      FieldRef[Angle]("value").as("seconds", angleToTime(µPerSec)),
      FieldRef[Angle]("value").as("arcminutes", angleToArc(µPerMin)),
      FieldRef[Angle]("value").as("minutes", angleToTime(µPerMin)),
      FieldRef[Angle]("value").as("degrees", angleToArc(µPerUnit)),
      FieldRef[Angle]("value").as("hours", angleToTime(µPerUnit)),
      FieldRef[Angle]("value").as("dms", c => Angle.dms.get(c).format),
      FieldRef[Angle]("value").as("hms", c => HourAngle.fromStringHMS.reverseGet(Angle.hourAngle.get(c)))
    )

  /**
   * Angular separation between a GOA match and the center the search that found
   * it ran around.  Derived here rather than in the view so lucuma-core remains
   * the one definition of the geometry.  The object is absent unless both
   * pointings are known, so the separation is always computable when asked for.
   */
  private lazy val ArchiveMatchDistanceMapping: ObjectMapping =
    computedAngleMappingAtPath(
      ArchiveMatchType / "distance",
      List(
        SqlField("matchRa",   ArchiveMatchView.Distance.Ra,        hidden = true),
        SqlField("matchDec",  ArchiveMatchView.Distance.Dec,       hidden = true),
        SqlField("searchRa",  ArchiveMatchView.Distance.SearchRa,  hidden = true),
        SqlField("searchDec", ArchiveMatchView.Distance.SearchDec, hidden = true),
        CursorField[Angle](
          "value",
          goaMatchSeparation,
          List("matchRa", "matchDec", "searchRa", "searchDec"),
          hidden = true
        )
      ),
      ArchiveMatchView.Distance.SyntheticId
    )

  private def goaMatchSeparation(c: Cursor): Result[Angle] =
    for
      ra        <- c.fieldAs[Option[RightAscension]]("matchRa")
      dec       <- c.fieldAs[Option[Declination]]("matchDec")
      searchRa  <- c.fieldAs[Option[RightAscension]]("searchRa")
      searchDec <- c.fieldAs[Option[Declination]]("searchDec")
      sep       <- Result.fromOption(
                     (ra, dec, searchRa, searchDec).mapN: (r, d, sr, sd) =>
                       Coordinates(sr, sd).angularDistance(Coordinates(r, d)),
                     "A GOA match distance needs a pointing for both the match and the search center."
                   )
    yield sep

  import ObservationView.ScienceRequirements.Spectroscopy
  import ObservationView.ScienceRequirements.Imaging

  lazy val AngleMappings: List[TypeMapping] =
    List(
      angleMappingAtPath(PosAngleConstraintType / "angle", ObservationView.PosAngleConstraint.Angle, ObservationView.Id),
      angleMappingAtPath(SpectroscopyScienceRequirementsType / "focalPlaneAngle", Spectroscopy.FocalPlaneAngle.Value, Spectroscopy.FocalPlaneAngle.SyntheticId),
      angleMappingAtPath(ConditionsMeasurementType / "seeing", ChronConditionsEntryView.Measurement.Seeing.Value, ChronConditionsEntryView.Measurement.Seeing.SyntheticId),
      angleMappingAtPath(ConditionsMeasurementType / "elevation", ChronConditionsEntryView.Measurement.Pointing.Elevation, ChronConditionsEntryView.Measurement.Pointing.SyntheticId),
      angleMappingAtPath(ConditionsMeasurementType / "azimuth", ChronConditionsEntryView.Measurement.Pointing.Azimuth, ChronConditionsEntryView.Measurement.Pointing.SyntheticId),
      angleMappingAtPath(SpectroscopyConfigOptionType / "slitWidth", SpectroscopyConfigOptionTable.SlitWidth, SpectroscopyConfigOptionTable.Instrument, SpectroscopyConfigOptionTable.Index),
      angleMappingAtPath(SpectroscopyConfigOptionType / "slitLength", SpectroscopyConfigOptionTable.SlitLength, SpectroscopyConfigOptionTable.Instrument, SpectroscopyConfigOptionTable.Index),
      angleMappingAtPath(ImagingConfigOptionType / "fov", ImagingConfigOptionTable.Fov, ImagingConfigOptionTable.Instrument, ImagingConfigOptionTable.Index),
      angleMappingAtPath(ArchiveDuplicationType / "searchRadius", ArchiveDuplicationView.SearchRadius.Value, ArchiveDuplicationView.SearchRadius.SyntheticId),
      angleMappingAtPath(ArchiveMatchType / "azimuth", ArchiveMatchView.Azimuth.Value, ArchiveMatchView.Azimuth.SyntheticId),
      angleMappingAtPath(ArchiveMatchType / "elevation", ArchiveMatchView.Elevation.Value, ArchiveMatchView.Elevation.SyntheticId),
      ArchiveMatchDistanceMapping,
      angleMappingAtPath(ImagingScienceRequirementsType / "minimumFov", Imaging.MinimumFovAngle.Value, Imaging.MinimumFovAngle.SyntheticId),
      angleMappingAtPath(RandomTelescopeConfigGeneratorType / "size", TelescopeConfigGeneratorView.Size, TelescopeConfigGeneratorView.Random.ObservationId),
      angleMappingAtPath(SpiralTelescopeConfigGeneratorType / "size", TelescopeConfigGeneratorView.Size, TelescopeConfigGeneratorView.Spiral.ObservationId),
      angleMappingAtPath(FixedGridTelescopeConfigGeneratorType / "stepP", TelescopeConfigGeneratorView.FixedGrid.StepP, TelescopeConfigGeneratorView.FixedGrid.ObservationId),
      angleMappingAtPath(FixedGridTelescopeConfigGeneratorType / "stepQ", TelescopeConfigGeneratorView.FixedGrid.StepQ, TelescopeConfigGeneratorView.FixedGrid.ObservationId),
      angleMappingAtPath(VisitorType / "agsDiameter", VisitorTable.AgsDiameter, VisitorTable.ObservationId),
      angleMappingAtPath(VisitorType / "scienceFovDiameter", VisitorTable.ScienceFovDiameter, VisitorTable.ObservationId),
      angleMappingAtPath(ConfigurationRequestType / "configuration" / "observingMode" / "visitor" / "radius", ConfigurationRequestView.Visitor.Radius, ConfigurationRequestView.Visitor.Id),
      angleMappingAtPath(ObservationType / "configuration" / "observingMode" / "visitor" / "radius", VisitorTable.AgsDiameter, VisitorTable.ObservationId),
    )

}
