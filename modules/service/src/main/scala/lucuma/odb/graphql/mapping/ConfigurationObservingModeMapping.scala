// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

package mapping

import grackle.skunk.SkunkMapping
import lucuma.core.enums.ObservingModeType
import lucuma.odb.syntax.observingModeType.*

import table.*

trait ConfigurationObservingModeMappings[F[_]]
  extends ObservationView[F]
     with GmosIfuView[F]
     with ConfigurationRequestView[F]
     with Flamingos2ImagingView[F]
     with Flamingos2LongSlitView[F]
     with GhostIfuView[F]
     with GmosImagingView[F]
     with GmosLongSlitConfigurationView[F]
     with GmosMosConfigurationView[F]
     with Flamingos2MosView[F]
     with GmosMosView[F]
     with GnirsImagingView[F]
     with GnirsSpectroscopyView[F]
     with Igrins2LongSlitView[F]
     with VisitorTable[F] {

  lazy val ConfigurationObservingModeMappings = List(
    ConfigurationObservingModeMapping,
    ConfigurationRequestObservingModeMapping,
  )

  private lazy val ConfigurationObservingModeMapping: ObjectMapping =
    ObjectMapping(ObservationType / "configuration" / "observingMode")(
      SqlField("synthetic_id", ObservationView.ObservingMode.SyntheticId, key = true, hidden = true),
      SqlField("instrument", ObservationView.Instrument),
      SqlField("mode", ObservationView.ObservingMode.ObservingModeType),
      SqlObject("flamingos2Imaging", Join(ObservationView.Id, Flamingos2ImagingView.ObservationId)),
      SqlObject("flamingos2LongSlit", Join(ObservationView.Id, Flamingos2LongSlitView.ObservationId)),
      SqlObject("flamingos2Mos", Join(ObservationView.Id, Flamingos2MosView.ObservationId)),
      SqlObject("ghostIfu", Join(ObservationView.Id, GhostIfuView.ObservationId)),
      SqlObject("gmosNorthLongSlit", Join(ObservationView.Id, GmosNorthLongSlitConfigurationView.ObservationId)),
      SqlObject("gmosSouthLongSlit", Join(ObservationView.Id, GmosSouthLongSlitConfigurationView.ObservationId)),
      SqlObject("gmosNorthMos", Join(ObservationView.Id, GmosNorthMosConfigurationView.ObservationId)),
      SqlObject("gmosSouthMos", Join(ObservationView.Id, GmosSouthMosConfigurationView.ObservationId)),
      SqlObject("gmosNorthIfu", Join(ObservationView.Id, GmosNorthIfuView.Common.ObservationId)),
      SqlObject("gmosSouthIfu", Join(ObservationView.Id, GmosSouthIfuView.Common.ObservationId)),
      SqlObject("gmosNorthImaging", Join(ObservationView.Id, GmosNorthImagingView.Common.ObservationId)),
      SqlObject("gmosSouthImaging", Join(ObservationView.Id, GmosSouthImagingView.Common.ObservationId)),
      SqlObject("igrins2LongSlit", Join(ObservationView.Id, Igrins2LongSlitView.ObservationId)),
      SqlObject("gnirsLongSlit", Join(ObservationView.Id, GnirsSpectroscopyView.ObservationId)),
      SqlObject("gnirsIfu", Join(ObservationView.Id, GnirsSpectroscopyView.ObservationId)),
      SqlObject("gnirsImaging", Join(ObservationView.Id, GnirsImagingView.ObservationId)),
      SqlObject("visitor", Join(ObservationView.Id, VisitorTable.ObservationId)),
    )

  private lazy val ConfigurationRequestObservingModeMapping: ObjectMapping =
    ObjectMapping(ConfigurationRequestType / "configuration" / "observingMode")(
      SqlField("synthetic_id", ConfigurationRequestView.Id, key = true, hidden = true),
      FieldRef[ObservingModeType]("mode").as("instrument", _.instrumentOption),
      SqlField("mode", ConfigurationRequestView.ObservingModeType),
      SqlObject("flamingos2Imaging"),
      SqlObject("flamingos2LongSlit"),
      SqlObject("flamingos2Mos"),
      SqlObject("ghostIfu"),
      SqlObject("gmosNorthLongSlit"),
      SqlObject("gmosSouthLongSlit"),
      SqlObject("gmosNorthMos"),
      SqlObject("gmosSouthMos"),
      SqlObject("gmosNorthIfu"),
      SqlObject("gmosSouthIfu"),
      SqlObject("gmosNorthImaging"),
      SqlObject("gmosSouthImaging"),
      SqlObject("gnirsLongSlit"),
      SqlObject("gnirsIfu"),
      SqlObject("gnirsImaging"),
      SqlObject("igrins2LongSlit"),
      SqlObject("visitor"),
    )

}
