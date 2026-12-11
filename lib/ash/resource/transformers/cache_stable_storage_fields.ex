# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Resource.Transformers.CacheStableStorageFields do
  @moduledoc false
  # Persists which fields of a resource only use stable storage, so that the
  # check for unstable storage does not have to expand those calculations.
  # Other resources are not read, so that resources do not depend on each other
  # at compile time. The type of a `count` or `exists` aggregate does not
  # depend on the other resource.
  use Spark.Dsl.Transformer

  def after?(_), do: true

  def transform(dsl_state) do
    names =
      Enum.map(Ash.Resource.Info.attributes(dsl_state), & &1.name) ++
        Enum.map(Ash.Resource.Info.aggregates(dsl_state), & &1.name) ++
        Enum.map(Ash.Resource.Info.calculations(dsl_state), & &1.name)

    known =
      Enum.reduce(names, %{}, fn name, known ->
        dsl_state |> stable_field?(name, known) |> elem(1)
      end)

    # A field can be named `__struct__`, which makes `known` look like a struct to
    # the `Enumerable` protocol.
    stable = for {name, true} <- Map.to_list(known), into: MapSet.new(), do: name

    {:ok, Spark.Dsl.Transformer.persist(dsl_state, :stable_storage_fields, stable)}
  end

  @doc false
  @spec stable_storage_field?(Ash.Resource.t(), atom()) :: boolean()
  def stable_storage_field?(resource, name) do
    resource
    |> Spark.Dsl.Extension.get_persisted(:stable_storage_fields, MapSet.new())
    |> MapSet.member?(name)
  end

  defp stable_field?(dsl_state, name, known) do
    cond do
      Map.has_key?(known, name) ->
        {Map.fetch!(known, name), known}

      attribute = Ash.Resource.Info.attribute(dsl_state, name) ->
        stable? = Ash.Type.storage_stability(attribute.type, attribute.constraints) == :stable
        {stable?, Map.put(known, name, stable?)}

      aggregate = Ash.Resource.Info.aggregate(dsl_state, name) ->
        stable? = aggregate.kind in [:count, :exists]
        {stable?, Map.put(known, name, stable?)}

      true ->
        stable_calculation?(dsl_state, name, known)
    end
  end

  # A calculation counts as not stable while it is checked, so that one that
  # references itself is not stable.
  defp stable_calculation?(dsl_state, name, known) do
    known = Map.put(known, name, false)

    {stable?, known} =
      case Ash.Resource.Info.calculation(dsl_state, name) do
        %{calculation: {Ash.Resource.Calculation.Expression, opts}} ->
          stable_expression?(dsl_state, opts[:expr], known)

        _ ->
          {false, known}
      end

    {stable?, Map.put(known, name, stable?)}
  end

  defp stable_expression?(dsl_state, expression, known) do
    Ash.Filter.reduce(expression, {true, known}, fn
      %Ash.Query.Ref{attribute: name, relationship_path: []}, {true, known} when is_atom(name) ->
        case stable_field?(dsl_state, name, known) do
          {true, known} -> {:skip, {true, known}}
          {false, known} -> {:halt, {false, known}}
        end

      %Ash.Query.Ref{}, {_, known} ->
        {:halt, {false, known}}

      %Ash.Query.Call{name: name}, {_, known} when name in [:exists, :parent] ->
        {:halt, {false, known}}

      %Ash.Query.Call{relationship_path: [_ | _]}, {_, known} ->
        {:halt, {false, known}}

      %struct{}, {_, known} when struct in [Ash.Query.Exists, Ash.Query.Parent] ->
        {:halt, {false, known}}

      _, acc ->
        {:cont, acc}
    end)
  end

  # The unstable references of the other calculations of a resource can depend
  # on any module, so they are only cached by default in `:embedded` mode, a
  # release, where no module changes while the VM runs.
  @runtime_cache_flag {__MODULE__, :runtime_cache?}

  @doc false
  @spec cached_unstable_storage_refs(Ash.Resource.t(), atom()) :: {:ok, list()} | :error
  def cached_unstable_storage_refs(resource, name) do
    case :persistent_term.get(cache_key(resource, name), :error) do
      :error -> :error
      refs -> {:ok, refs}
    end
  end

  @doc false
  @spec cache_unstable_storage_refs(Ash.Resource.t(), atom(), list()) :: :ok
  def cache_unstable_storage_refs(resource, name, refs) do
    if :persistent_term.get(@runtime_cache_flag, :code.get_mode() == :embedded) do
      :persistent_term.put(cache_key(resource, name), refs)
    end

    :ok
  end

  @doc false
  @spec runtime_cache(boolean()) :: :ok
  def runtime_cache(enabled?) when is_boolean(enabled?) do
    for {{__MODULE__, :unstable_storage_refs, _, _} = key, _} <- :persistent_term.get() do
      :persistent_term.erase(key)
    end

    :persistent_term.put(@runtime_cache_flag, enabled?)
  end

  defp cache_key(resource, name), do: {__MODULE__, :unstable_storage_refs, resource, name}
end
