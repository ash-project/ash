# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Type.StorageStabilityTest do
  use ExUnit.Case, async: true

  require Ash.Query

  defmodule Scrambled do
    @moduledoc false
    use Ash.Type

    @impl true
    def storage_type(_), do: :string

    @impl true
    def storage_stability(constraints), do: Keyword.get(constraints, :stability, :runtime)

    @impl true
    def constraints, do: [stability: [type: {:in, [:stable, :runtime, :opaque]}]]

    @impl true
    def cast_input(nil, _), do: {:ok, nil}
    def cast_input(value, _) when is_binary(value), do: {:ok, value}
    def cast_input(_, _), do: :error

    @impl true
    def cast_stored(value, _), do: {:ok, value}

    @impl true
    def dump_to_native(value, _), do: {:ok, value}
  end

  defmodule ScrambledSubtype do
    @moduledoc false
    use Ash.Type.NewType, subtype_of: Ash.Test.Type.StorageStabilityTest.Scrambled
  end

  defmodule StableScrambled do
    @moduledoc false
    use Ash.Type.NewType, subtype_of: Ash.Test.Type.StorageStabilityTest.Scrambled

    @impl Ash.Type
    def storage_stability(_constraints), do: :stable
  end

  defmodule Sealed do
    @moduledoc false
    use Ash.Type.NewType, subtype_of: :string

    @impl Ash.Type
    def storage_stability(_constraints), do: :runtime
  end

  defmodule Thing do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Type.StorageStabilityTest.Domain,
      data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    actions do
      defaults [:read, create: :*]
    end

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
      attribute :secret, Scrambled, public?: true
      attribute :hidden, Scrambled, constraints: [stability: :opaque], public?: true
      attribute :plain, Scrambled, constraints: [stability: :stable], public?: true
    end
  end

  defmodule Domain do
    @moduledoc false
    use Ash.Domain, validate_config_inclusion?: false

    resources do
      resource Thing
    end
  end

  test "types are stable unless they say otherwise" do
    assert Ash.Type.storage_stability(:string, []) == :stable
    assert Ash.Type.storage_stability(Scrambled, []) == :runtime
    assert Ash.Type.storage_stability(Scrambled, stability: :opaque) == :opaque
    assert Ash.Type.storage_stability({:array, Scrambled}, items: []) == :runtime
    assert Ash.Type.storage_stability(ScrambledSubtype, []) == :runtime
  end

  test "new types can override the storage stability of their subtype" do
    assert Ash.Type.storage_stability(StableScrambled, []) == :stable
    assert Ash.Type.storage_stability(Sealed, []) == :runtime
  end

  test "attributes with unstable storage cannot be sorted" do
    refute Ash.Resource.Info.attribute(Thing, :secret).sortable?
    refute Ash.Resource.Info.attribute(Thing, :hidden).sortable?
    assert Ash.Resource.Info.attribute(Thing, :plain).sortable?
    assert Ash.Resource.Info.attribute(Thing, :name).sortable?

    assert_raise Ash.Error.Invalid, fn ->
      Thing |> Ash.Query.sort(:secret) |> Ash.read!()
    end
  end
end
