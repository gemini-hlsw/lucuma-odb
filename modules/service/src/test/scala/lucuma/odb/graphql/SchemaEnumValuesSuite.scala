// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

import cats.effect.IO
import cats.syntax.all.*
import grackle.DirectiveDef
import grackle.EnumType
import io.circe.Encoder
import lucuma.core.model.User
import lucuma.core.util.Enumerated
import org.typelevel.otel4s.metrics.MeterProvider
import org.typelevel.otel4s.trace.Tracer
import org.typelevel.otel4s.trace.TracerProvider

/** Checks the schema's enums against the `Enumerated` that their leaf mapping encodes with. */
class SchemaEnumValuesSuite extends OdbSuite:

  val validUsers: List[User] = Nil

  // Enums whose leaf mapping encodes with something other than an `Enumerated`.
  private val NotEnumerated: List[String] =
    List("Ignore", "MosDispersionDirection", "MosSlitPriority", "TacCategory")

  private case class Checked(
    name:             String,
    schemaValues:     List[String],
    scalaValues:      List[String],
    schemaDeprecated: Map[String, String],
    scalaObsolete:    Map[String, String]
  )

  private def schemaName[A](enumerated: Enumerated[A])(a: A): Option[String] =
    enumerated(a).asString

  // A missing reason reads as the GraphQL default one.
  private def obsolete[A](enumerated: Enumerated[A]): Map[String, String] =
    enumerated.all
      .filter(enumerated.isObsolete)
      .flatMap: a =>
        schemaName(enumerated)(a).tupleRight:
          enumerated.obsoleteReason(a).getOrElse(DirectiveDef.DefaultDeprecationReason)
      .toMap

  // Leaf mappings resolve an enum's `Encoder` to its `Enumerated`; None if it is something else.
  private def check(enumType: EnumType, encoder: Encoder[?]): Option[Checked] =
    encoder match
      case enumerated: Enumerated[?] =>
        Checked(
          enumType.name,
          enumType.enumValues.map(_.name),
          enumerated.all.flatMap(schemaName(enumerated)),
          enumType.enumValues.flatMap(v => v.deprecationReason.tupleLeft(v.name)).toMap,
          obsolete(enumerated)
        ).some
      case _                         => none

  // Every schema enum with a leaf mapping: Left if it is not encoded by an `Enumerated`.
  private def enums: IO[List[Either[String, Checked]]] =
    given Tracer[IO]         = Tracer.noop
    given TracerProvider[IO] = TracerProvider.noop
    given MeterProvider[IO]  = MeterProvider.noop
    mapping.use: m =>
      IO:
        m.typeMappings.mappings.toList
          .collect:
            case m.LeafMapping(tpe, encoder) =>
              tpe.dealias match
                case enumType @ EnumType(_, _, _, _) =>
                  check(enumType, encoder).toRight(enumType.name).some
                case _                               => none
          .flatten

  test("schema enums are encoded by an Enumerated"):
    enums.map: es =>
      assert(es.exists(_.isRight), "no enum leaf mappings were checked")
      assertEquals(es.flatMap(_.left.toOption).sorted, NotEnumerated)

  // Values only the schema has are fine: inputs using them are rejected when decoded.
  test("Enumerated values are all in the schema"):
    enums.map: es =>
      val mismatches: List[String] =
        es.flatMap(_.toOption)
          .flatMap: c =>
            val onlyScala: List[String] = c.scalaValues.filterNot(c.schemaValues.contains)
            Option.when(onlyScala.nonEmpty)(s"${c.name}: not in schema $onlyScala")
      assertEquals(mismatches, Nil)

  test("deprecated schema enum values match obsolete Enumerated values"):
    enums.map: es =>
      val mismatches: List[String] =
        es.flatMap(_.toOption)
          .flatMap: c =>
            val deprecated: Map[String, String] =
              c.schemaDeprecated.filter((name, _) => c.scalaValues.contains(name))
            Option.when(deprecated =!= c.scalaObsolete):
              s"${c.name}: schema deprecates $deprecated, Enumerated marks obsolete ${c.scalaObsolete}"
      assertEquals(mismatches, Nil)
