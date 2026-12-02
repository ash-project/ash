# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Error.Query.UnsortableField do
  @moduledoc "Used when attempting to sort on a field that cannot be used for sorting"

  use Splode.Error, fields: [:resource, :field, :reason], class: :invalid

  def message(%{field: field, reason: :type, resource: resource}) do
    "#{inspect(field)} is not sortable on #{inspect(resource)}, as its type is not sortable by the data layer"
  end

  def message(%{field: field, reason: :to_many, resource: resource}) do
    "#{inspect(field)} is not sortable on #{inspect(resource)}, as it is a to-many relationship. Use an aggregate, like `first`, to sort on related data through a to-many relationship"
  end

  def message(%{field: field, reason: :reference, resource: resource}) do
    "#{inspect(field)} is not sortable on #{inspect(resource)}, as it refers to a field or relationship that is not sortable"
  end

  def message(%{field: field, resource: resource}) do
    "#{inspect(field)} is not sortable on #{inspect(resource)}"
  end
end
