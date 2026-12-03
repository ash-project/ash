# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Resource.Verifiers.ValidateRelationshipStorageStability do
  @moduledoc """
  Raises an error on relationships that join on attributes with unstable storage.

  The data layer joins relationships by comparing stored values, which it
  cannot do for attributes with unstable storage. See
  `c:Ash.Type.storage_stability/1`.
  """
  use Spark.Dsl.Verifier

  def verify(dsl) do
    module = Spark.Dsl.Verifier.get_persisted(dsl, :module)

    dsl
    |> Ash.Resource.Info.relationships()
    |> Enum.reject(&Map.get(&1, :no_attributes?, false))
    |> Enum.find_value(:ok, fn relationship ->
      relationship
      |> join_attributes(dsl)
      |> Enum.find_value(fn {resource, name} ->
        case attribute(resource, name) do
          %{type: type, constraints: constraints} ->
            if Ash.Type.storage_stability(type, constraints) != :stable do
              error(module, relationship, resource, name)
            end

          nil ->
            nil
        end
      end)
    end)
  end

  defp join_attributes(%{type: :many_to_many} = relationship, dsl) do
    [
      {dsl, relationship.source_attribute},
      {relationship.through, relationship.source_attribute_on_join_resource},
      {relationship.through, relationship.destination_attribute_on_join_resource},
      {relationship.destination, relationship.destination_attribute}
    ]
  end

  defp join_attributes(relationship, dsl) do
    [
      {dsl, relationship.source_attribute},
      {relationship.destination, relationship.destination_attribute}
    ]
  end

  defp attribute(resource, name) when is_atom(resource) and not is_nil(resource) do
    case Code.ensure_compiled(resource) do
      {:module, resource} -> Ash.Resource.Info.attribute(resource, name)
      _ -> nil
    end
  end

  defp attribute(dsl, name), do: Ash.Resource.Info.attribute(dsl, name)

  defp error(module, relationship, resource, name) do
    resource = if is_atom(resource), do: resource, else: module

    {:error,
     Spark.Error.DslError.exception(
       module: module,
       path: [:relationships, relationship.name],
       message:
         "Relationship #{inspect(relationship.name)} joins on #{inspect(resource)}.#{name}, " <>
           "whose storage is unstable. Join on an attribute with stable storage instead."
     )}
  end
end
