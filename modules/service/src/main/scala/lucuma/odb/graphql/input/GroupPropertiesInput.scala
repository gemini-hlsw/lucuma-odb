// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

package input

import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegShort
import eu.timepit.refined.types.string.NonEmptyString
import lucuma.core.model.Group
import lucuma.core.model.group.GroupConstraints
import lucuma.odb.data.Existence
import lucuma.odb.data.Nullable
import lucuma.odb.graphql.binding.*

object GroupPropertiesInput {

  case class Create(
    name: Option[NonEmptyString],
    description: Option[NonEmptyString],
    constraints: GroupConstraints,
    parentGroupId: Option[Group.Id],
    parentGroupIndex: Option[NonNegShort],
    existence: Existence
  ) {

    def withEdit(edit: Edit): Create =
      Create(
        edit.name.toOptionOption.getOrElse(name),
        edit.description.toOptionOption.getOrElse(description),
        edit.constraints.fold(constraints)(_.applyTo(constraints)),
        edit.parentGroupId.toOptionOption.getOrElse(parentGroupId),
        edit.parentGroupIndex.orElse(parentGroupIndex),
        edit.existence.getOrElse(existence)
      )

  }

  case class Edit(
    name: Nullable[NonEmptyString],
    description: Nullable[NonEmptyString],
    constraints: Option[GroupConstraintsInput.Edit],
    parentGroupId: Nullable[Group.Id],
    parentGroupIndex: Option[NonNegShort],
    existence: Option[Existence]
  )

  val Empty: Create =
    Create(None, None, GroupConstraints.Default, None, None, Existence.Default)

  val CreateBinding: Matcher[Create] =
    ObjectFieldsBinding.rmap {
      case List(
        NonEmptyStringBinding.Option("name", rName),
        NonEmptyStringBinding.Option("description", rDescription),
        GroupConstraintsInput.CreateBinding.NonNullable("constraints", rConstraints),
        GroupIdBinding.Option("parentGroup", rParentGroup),
        NonNegShortBinding.Option("parentGroupIndex", rParentGroupIndex),
        ExistenceBinding.Option("existence", rExistence),
      ) =>
        (rName, rDescription, rConstraints, rParentGroup, rParentGroupIndex, rExistence).parMapN {
          (name, description, constraints, parentGroup, parentGroupIndex, existence) =>
            Create(
              name,
              description,
              constraints.getOrElse(GroupConstraints.Default),
              parentGroup,
              parentGroupIndex,
              existence.getOrElse(Existence.Default),
            )
        }
    }

  val EditBinding: Matcher[Edit] =
    ObjectFieldsBinding.rmap {
      case List(
        NonEmptyStringBinding.Nullable("name", rName),
        NonEmptyStringBinding.Nullable("description", rDescription),
        GroupConstraintsInput.Binding.NonNullable("constraints", rConstraints),
        GroupIdBinding.Nullable("parentGroup", rParentGroup),
        NonNegShortBinding.NonNullable("parentGroupIndex", rParentGroupIndex),
        ExistenceBinding.Option("existence", rExistence),
      ) =>
        (rName, rDescription, rConstraints, rParentGroup, rParentGroupIndex, rExistence).parMapN(Edit.apply)
    }

}
