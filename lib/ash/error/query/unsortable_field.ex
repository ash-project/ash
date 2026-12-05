# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Error.Query.UnsortableField do
  @moduledoc """
  Used when attempting to sort on a field that cannot be used for sorting.

  `sortable_fields` lists the public fields of `resource`, other than `field`, that can be
  sorted on.
  """

  use Splode.Error,
    fields: [:resource, :field, :reason, sortable_fields: []],
    class: :invalid

  def exception(opts) do
    opts
    |> Keyword.put_new_lazy(:sortable_fields, fn ->
      List.delete(Ash.Sort.sortable_fields(opts[:resource]), opts[:field])
    end)
    |> super()
  end

  def message(%{field: field, reason: :type, resource: resource}) do
    "#{inspect(field)} is not sortable on #{inspect(resource)}, as its type is not sortable by the data layer"
  end

  def message(%{field: field, reason: :to_many, resource: resource}) do
    "#{inspect(field)} is not sortable on #{inspect(resource)}, as it is a to-many relationship. Use an aggregate, like `first`, to sort on related data through a to-many relationship"
  end

  def message(%{field: field, reason: :unstable_storage, resource: resource}) do
    "#{inspect(field)} is not sortable on #{inspect(resource)}, as it refers to a value whose storage is unstable"
  end

  def message(%{field: field, reason: :reference, resource: resource}) do
    "#{inspect(field)} is not sortable on #{inspect(resource)}, as it refers to a field or relationship that is not sortable"
  end

  def message(%{field: field, resource: resource}) do
    "#{inspect(field)} is not sortable on #{inspect(resource)}"
  end
end
