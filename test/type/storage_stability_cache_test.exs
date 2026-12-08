# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Type.StorageStabilityCacheTest do
  @moduledoc false
  # Not async: `runtime_cache/1` is VM-global.
  use ExUnit.Case, async: false

  import Ash.Expr

  alias Ash.Resource.Transformers.CacheStableStorageFields

  defmodule Sealed do
    @moduledoc false
    use Ash.Type.NewType, subtype_of: :string

    @impl Ash.Type
    def storage_stability(_constraints), do: :runtime
  end

  defmodule Thing do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Type.StorageStabilityCacheTest.Domain,
      data_layer: Ash.DataLayer.Ets

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
      attribute :secret, Ash.Test.Type.StorageStabilityCacheTest.Sealed, public?: true
    end

    calculations do
      calculate :secret_taken?,
                :boolean,
                expr(exists(Ash.Test.Type.StorageStabilityCacheTest.Thing, secret == "a"))
    end
  end

  defmodule Domain do
    @moduledoc false
    use Ash.Domain, validate_config_inclusion?: false

    resources do
      resource Thing
    end
  end

  setup do
    on_exit(fn -> CacheStableStorageFields.runtime_cache(false) end)
    CacheStableStorageFields.runtime_cache(false)
  end

  defp check(calculation) do
    Ash.Filter.unstable_storage_refs(%Ash.Query.Ref{attribute: calculation, resource: Thing})
  end

  defp resource_calculation(name) do
    {:ok, calculation} = Ash.Query.Calculation.from_resource_calculation(Thing, name)
    calculation
  end

  test "nothing is cached while it is turned off" do
    assert [%{attribute: %{name: :secret}}] = check(resource_calculation(:secret_taken?))
    assert :error = CacheStableStorageFields.cached_unstable_storage_refs(Thing, :secret_taken?)
  end

  test "turning it on caches the references of calculations of the resource" do
    CacheStableStorageFields.runtime_cache(true)

    refs = check(resource_calculation(:secret_taken?))
    assert [%{attribute: %{name: :secret}}] = refs

    assert {:ok, ^refs} =
             CacheStableStorageFields.cached_unstable_storage_refs(Thing, :secret_taken?)

    assert ^refs = check(resource_calculation(:secret_taken?))
  end

  test "calculations that share their name with a calculation of the resource are not cached" do
    CacheStableStorageFields.runtime_cache(true)

    {:ok, calculation} =
      Ash.Query.Calculation.new(
        :secret_taken?,
        Ash.Resource.Calculation.Expression,
        [expr: expr(name == "x")],
        :boolean,
        []
      )

    assert [] = check(calculation)
    assert :error = CacheStableStorageFields.cached_unstable_storage_refs(Thing, :secret_taken?)
  end

  describe "query calculations with the name of a resource calculation" do
    defp query_calculation(expression) do
      Thing
      |> Ash.Query.calculate(:secret_taken?, :boolean, expression)
      |> Map.fetch!(:calculations)
      |> Map.fetch!(:secret_taken?)
    end

    test "do not read the cache of the resource calculation" do
      CacheStableStorageFields.runtime_cache(true)

      refs = check(resource_calculation(:secret_taken?))
      assert [%{attribute: %{name: :secret}}] = refs

      assert [] = check(query_calculation(expr(name == "x")))

      assert {:ok, ^refs} =
               CacheStableStorageFields.cached_unstable_storage_refs(Thing, :secret_taken?)
    end

    test "do not fill the cache of the resource calculation" do
      CacheStableStorageFields.runtime_cache(true)

      assert [] = check(query_calculation(expr(name == "x")))
      assert :error = CacheStableStorageFields.cached_unstable_storage_refs(Thing, :secret_taken?)

      assert [%{attribute: %{name: :secret}}] =
               check(query_calculation(expr(exists(Thing, secret == "b") or name == "x")))

      assert :error = CacheStableStorageFields.cached_unstable_storage_refs(Thing, :secret_taken?)
      assert [%{attribute: %{name: :secret}}] = check(resource_calculation(:secret_taken?))
    end
  end

  test "turning it off clears the cache" do
    CacheStableStorageFields.runtime_cache(true)
    check(resource_calculation(:secret_taken?))
    CacheStableStorageFields.runtime_cache(false)

    assert :error = CacheStableStorageFields.cached_unstable_storage_refs(Thing, :secret_taken?)
  end
end
