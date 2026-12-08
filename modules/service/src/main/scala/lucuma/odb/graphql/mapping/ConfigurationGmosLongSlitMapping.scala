// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mapping

import lucuma.odb.graphql.table.ConfigurationRequestView
import lucuma.odb.graphql.table.GmosLongSlitConfigurationView

trait ConfigurationGmosLongSlitMappings[F[_]]
  extends GmosLongSlitConfigurationView[F]
     with ConfigurationRequestView[F] {

  // North

  lazy val ConfigurationGmosNorthLongSlitMappings = List(
    ConfigurationGmosNorthLongSlitMapping,
    ConfigurationRequestGmosNorthLongSlitMapping,
  )

  private lazy val ConfigurationGmosNorthLongSlitMapping: ObjectMapping =
    ObjectMapping(ObservationType / "configuration" / "observingMode" / "gmosNorthLongSlit")(
      SqlField("observationId", GmosNorthLongSlitConfigurationView.ObservationId, key = true, hidden = true),
      SqlField("grating", GmosNorthLongSlitConfigurationView.Grating),
      SqlField("isNodAndShuffle", GmosNorthLongSlitConfigurationView.IsNodAndShuffle),
    )

  private lazy val ConfigurationRequestGmosNorthLongSlitMapping: ObjectMapping =
    ObjectMapping(ConfigurationRequestType / "configuration" / "observingMode" / "gmosNorthLongSlit")(
      SqlField("id", ConfigurationRequestView.GmosNorthLongSlit.Id, key = true, hidden = true),
      SqlField("grating", ConfigurationRequestView.GmosNorthLongSlit.Grating),
      SqlField("isNodAndShuffle", ConfigurationRequestView.GmosNorthLongSlit.IsNodAndShuffle),
    )

  // South

  lazy val ConfigurationGmosSouthLongSlitMappings = List(
    ConfigurationGmosSouthLongSlitMapping,
    ConfigurationRequestGmosSouthLongSlitMapping,
  )

  private lazy val ConfigurationGmosSouthLongSlitMapping: ObjectMapping =
    ObjectMapping(ObservationType / "configuration" / "observingMode" / "gmosSouthLongSlit")(
      SqlField("observationId", GmosSouthLongSlitConfigurationView.ObservationId, key = true, hidden = true),
      SqlField("grating", GmosSouthLongSlitConfigurationView.Grating),
      SqlField("isNodAndShuffle", GmosSouthLongSlitConfigurationView.IsNodAndShuffle),
    )

  private lazy val ConfigurationRequestGmosSouthLongSlitMapping: ObjectMapping =
    ObjectMapping(ConfigurationRequestType / "configuration" / "observingMode" / "gmosSouthLongSlit")(
      SqlField("id", ConfigurationRequestView.GmosSouthLongSlit.Id, key = true, hidden = true),
      SqlField("grating", ConfigurationRequestView.GmosSouthLongSlit.Grating),
      SqlField("isNodAndShuffle", ConfigurationRequestView.GmosSouthLongSlit.IsNodAndShuffle),
    )

}
