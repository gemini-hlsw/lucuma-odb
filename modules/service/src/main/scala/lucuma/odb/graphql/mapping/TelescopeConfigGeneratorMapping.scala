// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mapping

import grackle.Path
import grackle.Query.Binding
import grackle.Query.OrderBy
import grackle.Query.OrderSelection
import grackle.Query.OrderSelections
import grackle.QueryCompiler.Elab
import grackle.TypeRef

import table.EnumeratedOffsetView
import table.ImagingSegmentTable
import table.TelescopeConfigGeneratorView

trait TelescopeConfigGeneratorMapping[F[_]] extends TelescopeConfigGeneratorView[F] with EnumeratedOffsetView[F] with ImagingSegmentTable[F]:

  /** The pattern lives on the row of the variant that holds it. */
  def imagingPatternMapping(
    path:          Path,
    keyColumn:     ColumnRef,
    observationId: ColumnRef
  ): ObjectMapping =
    ObjectMapping(path)(
      SqlField("observationId", keyColumn, key = true, hidden = true),
      SqlObject("generators",   Join(observationId, TelescopeConfigGeneratorView.ObservationId)),
      SqlObject("segments",     Join(observationId, ImagingSegmentTable.ObservationId))
    )

  lazy val ImagingSegmentMapping: ObjectMapping =
    ObjectMapping(ImagingSegmentType)(
      SqlField("observationId", ImagingSegmentTable.ObservationId, key = true, hidden = true),
      SqlField("index",         ImagingSegmentTable.Index, key = true, hidden = true),
      SqlField("generator",     ImagingSegmentTable.GeneratorIndex),
      SqlField("purpose",       ImagingSegmentTable.Purpose),
      SqlField("count",         ImagingSegmentTable.Count),
      SqlField("guiding",       ImagingSegmentTable.GuideState),
      SqlField("exposuresPerOffset", ImagingSegmentTable.ExposuresPerOffset)
    )

  lazy val EnumeratedTelescopeConfigGeneratorMapping: ObjectMapping =
    ObjectMapping(EnumeratedTelescopeConfigGeneratorType)(
      SqlField("observationId", TelescopeConfigGeneratorView.Enumerated.ObservationId, key = true, hidden = true),
      SqlField("index",         TelescopeConfigGeneratorView.Enumerated.GeneratorIndex, key = true, hidden = true),
      SqlObject("values",       Join(TelescopeConfigGeneratorView.Enumerated.GeneratorKey, EnumeratedOffsetView.GeneratorKey))
    )

  lazy val EnumeratedOffsetElaborator: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    case (EnumeratedTelescopeConfigGeneratorType, "values", Nil) =>
      Elab.transformChild: child =>
        OrderBy(
          OrderSelections(List(OrderSelection[Int](TelescopeConfigType / "index"))),
          child
        )

    case (ImagingPatternType, "generators", Nil) =>
      Elab.transformChild: child =>
        OrderBy(
          OrderSelections(List(OrderSelection[Int](TelescopeConfigGeneratorType / "index"))),
          child
        )

    case (ImagingPatternType, "segments", Nil) =>
      Elab.transformChild: child =>
        OrderBy(
          OrderSelections(List(OrderSelection[Int](ImagingSegmentType / "index"))),
          child
        )

  lazy val RandomTelescopeConfigGeneratorMapping: ObjectMapping =
    ObjectMapping(RandomTelescopeConfigGeneratorType)(
      SqlField("observationId", TelescopeConfigGeneratorView.Random.ObservationId, key = true, hidden = true),
      SqlField("index",         TelescopeConfigGeneratorView.Random.GeneratorIndex, key = true, hidden = true),
      SqlObject("size"),
      SqlObject("center"),
      SqlField("seed",          TelescopeConfigGeneratorView.Random.Seed),
      SqlField("count",         TelescopeConfigGeneratorView.Count),
      SqlField("shape",         TelescopeConfigGeneratorView.Random.Shape)
    )

  lazy val SpiralTelescopeConfigGeneratorMapping: ObjectMapping =
    ObjectMapping(SpiralTelescopeConfigGeneratorType)(
      SqlField("observationId", TelescopeConfigGeneratorView.Spiral.ObservationId, key = true, hidden = true),
      SqlField("index",         TelescopeConfigGeneratorView.Spiral.GeneratorIndex, key = true, hidden = true),
      SqlObject("size"),
      SqlObject("center"),
      SqlField("seed",          TelescopeConfigGeneratorView.Spiral.Seed),
      SqlField("count",         TelescopeConfigGeneratorView.Count)
    )

  lazy val UniformTelescopeConfigGeneratorMapping: ObjectMapping =
    ObjectMapping(UniformTelescopeConfigGeneratorType)(
      SqlField("observationId", TelescopeConfigGeneratorView.Uniform.ObservationId, key = true, hidden = true),
      SqlField("index",         TelescopeConfigGeneratorView.Uniform.GeneratorIndex, key = true, hidden = true),
      SqlObject("cornerA"),
      SqlObject("cornerB"),
      SqlField("count",         TelescopeConfigGeneratorView.Count)
    )

  lazy val FixedGridTelescopeConfigGeneratorMapping: ObjectMapping =
    ObjectMapping(FixedGridTelescopeConfigGeneratorType)(
      SqlField("observationId", TelescopeConfigGeneratorView.FixedGrid.ObservationId, key = true, hidden = true),
      SqlField("index",         TelescopeConfigGeneratorView.FixedGrid.GeneratorIndex, key = true, hidden = true),
      SqlField("rows",          TelescopeConfigGeneratorView.FixedGrid.Rows),
      SqlField("columns",       TelescopeConfigGeneratorView.FixedGrid.Columns),
      SqlObject("stepP"),
      SqlObject("stepQ"),
      SqlObject("center"),
      SqlField("addCenter",     TelescopeConfigGeneratorView.FixedGrid.AddCenter),
      SqlField("order",         TelescopeConfigGeneratorView.FixedGrid.Order)
    )

  lazy val TelescopeConfigGeneratorMapping: ObjectMapping =
    ObjectMapping(TelescopeConfigGeneratorType)(
      SqlField("observationId", TelescopeConfigGeneratorView.ObservationId, key = true, hidden = true),
      SqlField("index",         TelescopeConfigGeneratorView.GeneratorIndex, key = true, hidden = true),

      SqlField("generatorType", TelescopeConfigGeneratorView.TelescopeConfigGeneratorType),

      // The generator sub-shapes live on the same v_offset_generator row, so
      // they are mapped without a Join: a self-join here makes grackle emit a
      // fresh aliased copy of the view per sub-shape and path, which pushes
      // wide selections past the Postgres 1664-column target-list limit
      // (sc-9893).  Nullability comes from the synthetic CASE WHEN keys.
      SqlObject("enumerated"),
      SqlObject("random"),
      SqlObject("spiral"),
      SqlObject("uniform"),
      SqlObject("fixedGrid")
    )

  lazy val TelescopeConfigGeneratorMappings: List[TypeMapping] =
    List(
      EnumeratedTelescopeConfigGeneratorMapping,
      ImagingSegmentMapping,
      TelescopeConfigGeneratorMapping,
      RandomTelescopeConfigGeneratorMapping,
      SpiralTelescopeConfigGeneratorMapping,
      UniformTelescopeConfigGeneratorMapping,
      FixedGridTelescopeConfigGeneratorMapping
    )