// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package resource.server.http4s

import cats.ApplicativeThrow
import grackle.*
import lucuma.odb.graphql.schema.SchemaStitcher
import org.typelevel.log4cats.Logger

object GraphQlRoutes:

  def loadSchema[F[_]: ApplicativeThrow: Logger]: F[Schema] =
    SchemaStitcher.load("graphql/resource.graphql")
