# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Type.StorageStabilityTest do
  use ExUnit.Case, async: true

  import Ash.Expr
  require Ash.Query
  require Ash.Sort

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

  defmodule Profile do
    @moduledoc false
    use Ash.Resource, data_layer: :embedded

    attributes do
      attribute :name, :string, public?: true
      attribute :secret, Ash.Test.Type.StorageStabilityTest.Scrambled, public?: true
    end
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
      defaults [:read, create: :*, update: :*]

      update :suffix_name do
        require_atomic? false
        change atomic_update(:name, expr(secret <> "-x"))
      end

      update :suffix_name_atomically do
        change atomic_update(:name, expr(secret <> "-x"))
      end

      update :require_secret do
        accept [:name]
        validate attribute_equals(:secret, "a")
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
      attribute :secret, Scrambled, public?: true
      attribute :hidden, Scrambled, constraints: [stability: :opaque], public?: true
      attribute :plain, Scrambled, constraints: [stability: :stable], public?: true
      attribute :holder_id, :uuid, public?: true
      attribute :profile, Profile, public?: true

      attribute :details, :map,
        constraints: [fields: [secret: [type: Ash.Test.Type.StorageStabilityTest.Scrambled]]],
        public?: true
    end

    calculations do
      calculate :secret_copy, :string, expr(secret), public?: true
      calculate :profile_secret, :string, expr(profile[:secret]), public?: true
      calculate :lower_name_and_secret, :string, expr(fragment("lower(?)", name) <> secret)

      calculate :secret_taken?,
                :boolean,
                expr(exists(Ash.Test.Type.StorageStabilityTest.Thing, secret == "a")),
                public?: true

      calculate :hidden_copy, :string, expr(hidden), public?: true
      calculate :hidden_present?, :boolean, expr(not is_nil(hidden)), public?: true
      calculate :name_shouted, :string, expr(name <> "!")
      calculate :name_shouted_twice, :string, expr(name_shouted <> name_shouted)
    end
  end

  defmodule Holder do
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
    end

    relationships do
      has_many :things, Ash.Test.Type.StorageStabilityTest.Thing, public?: true
    end

    aggregates do
      count :secret_count, :things, field: :secret, public?: true
      first :first_secret, :things, :secret, public?: true
      list :secrets, :things, :secret
      exists :has_secret, :things, filter: expr(not is_nil(secret))
      max :max_secret, :things, :secret
      count :unique_secret_count, :things, field: :secret, uniq?: true
      list :secret_copies, :things, :secret_copy
    end

    calculations do
      calculate :first_secret_shouted, :string, expr(first_secret <> "!")
      calculate :secret_count_plus_one, :integer, expr(secret_count + 1)
    end
  end

  defmodule CountingAggregate do
    @moduledoc false
    use Ash.Resource.Aggregate.CustomAggregate

    @impl true
    def min_supported_storage_stability(_opts), do: :runtime
  end

  defmodule Domain do
    @moduledoc false
    use Ash.Domain, validate_config_inclusion?: false

    resources do
      resource Thing
      resource Holder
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

  test "containers are as stable as their least stable value" do
    stable_fields = [fields: [name: [type: :string]]]
    unstable_fields = [fields: [name: [type: :string], secret: [type: Scrambled]]]

    assert Ash.Type.storage_stability(:map, stable_fields) == :stable
    assert Ash.Type.storage_stability(:map, unstable_fields) == :runtime
    assert Ash.Type.storage_stability(:keyword, unstable_fields) == :runtime
    assert Ash.Type.storage_stability(:struct, unstable_fields) == :runtime
    assert Ash.Type.storage_stability(Profile, []) == :runtime

    assert Ash.Type.storage_stability(:union,
             types: [
               plain: [type: :string],
               hidden: [type: Scrambled, constraints: [stability: :opaque]]
             ]
           ) == :opaque

    refute Ash.Resource.Info.attribute(Thing, :profile).sortable?
    refute Ash.Resource.Info.attribute(Thing, :details).sortable?
  end

  test "finds unstable storage even when the expression cannot be hydrated" do
    assert [%{attribute: %{name: :secret}}] =
             Ash.Filter.unstable_storage_refs(expr(secret == does_not_exist), Thing)

    assert [] = Ash.Filter.unstable_storage_refs(expr(name == does_not_exist), Thing)
  end

  test "remembers which fields only use stable storage" do
    alias Ash.Resource.Transformers.CacheStableStorageFields

    assert CacheStableStorageFields.stable_storage_field?(Thing, :name)
    refute CacheStableStorageFields.stable_storage_field?(Thing, :secret)
    assert CacheStableStorageFields.stable_storage_field?(Thing, :name_shouted)
    assert CacheStableStorageFields.stable_storage_field?(Thing, :name_shouted_twice)
    refute CacheStableStorageFields.stable_storage_field?(Thing, :secret_copy)
    refute CacheStableStorageFields.stable_storage_field?(Thing, :profile_secret)
    refute CacheStableStorageFields.stable_storage_field?(Thing, :hidden_present?)

    assert CacheStableStorageFields.stable_storage_field?(Holder, :secret_count)
    refute CacheStableStorageFields.stable_storage_field?(Holder, :first_secret)
    assert CacheStableStorageFields.stable_storage_field?(Holder, :secret_count_plus_one)
    refute CacheStableStorageFields.stable_storage_field?(Holder, :first_secret_shouted)
  end

  test "checks calculations that share their name with a calculation that only uses stable storage" do
    {:ok, calculation} =
      Ash.Query.Calculation.new(
        :name_shouted,
        Ash.Resource.Calculation.Expression,
        [expr: expr(secret)],
        :string,
        []
      )

    assert [%{attribute: %{name: :secret}}] =
             Ash.Filter.unstable_storage_refs(%Ash.Query.Ref{
               attribute: calculation,
               resource: Thing
             })
  end

  describe "query calculations with the name of a resource calculation" do
    defp query_calculation(name, expression) do
      Thing
      |> Ash.Query.calculate(name, :string, expression)
      |> Map.fetch!(:calculations)
      |> Map.fetch!(name)
    end

    defp check(calculation),
      do:
        Ash.Filter.unstable_storage_refs(%Ash.Query.Ref{attribute: calculation, resource: Thing})

    test "are checked by their own expression" do
      assert [%{attribute: %{name: :secret}}] =
               check(query_calculation(:name_shouted, expr(secret)))

      assert [] = check(query_calculation(:name_shouted, expr(name <> "!")))

      assert [%{attribute: %{name: :secret}}] =
               check(query_calculation(:not_a_calculation, expr(secret)))
    end

    test "cannot be sorted on if their own expression uses unstable storage" do
      Thing |> Ash.Changeset.for_create(:create, %{name: "a", secret: "b"}) |> Ash.create!()

      assert {:error, error} =
               Thing
               |> Ash.Query.sort([{query_calculation(:name_shouted, expr(secret)), :asc}])
               |> Ash.read()

      assert Exception.message(error) =~ "storage is unstable"

      assert {:ok, [_]} =
               Thing
               |> Ash.Query.sort([{query_calculation(:name_shouted, expr(name <> "!")), :asc}])
               |> Ash.read()
    end
  end

  test "attributes with unstable storage cannot be sorted" do
    refute Ash.Resource.Info.attribute(Thing, :secret).sortable?
    refute Ash.Resource.Info.attribute(Thing, :hidden).sortable?
    assert Ash.Resource.Info.attribute(Thing, :plain).sortable?
    assert Ash.Resource.Info.attribute(Thing, :name).sortable?

    assert_raise Ash.Error.Invalid, fn ->
      Thing |> Ash.Query.sort(:secret) |> Ash.read!()
    end

    assert_raise Ash.Error.Invalid, fn ->
      Thing |> Ash.Query.distinct(:name) |> Ash.Query.distinct_sort(secret: :asc) |> Ash.read!()
    end

    assert [] =
             Thing
             |> Ash.Query.distinct(:name)
             |> Ash.Query.distinct_sort(name: :desc)
             |> Ash.read!()
  end

  describe "filters" do
    setup do
      Thing |> Ash.Changeset.for_create(:create, %{secret: "a", hidden: "b"}) |> Ash.create!()
      Thing |> Ash.Changeset.for_create(:create, %{}) |> Ash.create!()
      :ok
    end

    test "allow attributes with unstable storage in is_nil checks" do
      assert [%{secret: "a"}] = Thing |> Ash.Query.filter(not is_nil(secret)) |> Ash.read!()
      assert [%{secret: nil}] = Thing |> Ash.Query.filter(is_nil(secret)) |> Ash.read!()
      assert [%{hidden: "b"}] = Thing |> Ash.Query.filter(not is_nil(hidden)) |> Ash.read!()
    end

    test "reject other references to attributes with unstable storage" do
      error =
        assert_raise Ash.Error.Invalid, fn ->
          Thing |> Ash.Query.filter(secret == "a") |> Ash.read!()
        end

      assert Exception.message(error) =~ "except in is_nil checks"

      assert_raise Ash.Error.Invalid, fn ->
        Thing |> Ash.Query.filter(is_nil(secret) or secret == "a") |> Ash.read!()
      end

      assert_raise Ash.Error.Invalid, fn ->
        Thing |> Ash.Query.filter(hidden == "b") |> Ash.read!()
      end

      assert [] = Thing |> Ash.Query.filter(plain == "x") |> Ash.read!()
    end

    test "reject references through calculations" do
      error =
        assert_raise Ash.Error.Invalid, fn ->
          Thing |> Ash.Query.filter(secret_copy == "a") |> Ash.read!()
        end

      assert Exception.message(error) =~ "secret cannot be referenced in filters"
    end

    test "allow stable fields of containers with unstable storage" do
      Thing
      |> Ash.Changeset.for_create(:create, %{profile: %{name: "n", secret: "p"}})
      |> Ash.create!()

      assert [_] = Thing |> Ash.Query.filter(profile[:name] == "n") |> Ash.read!()
      assert [_] = Thing |> Ash.Query.filter(not is_nil(profile[:secret])) |> Ash.read!()

      assert [_, _, _] =
               Thing
               |> Ash.Query.sort([{Ash.Sort.expr_sort(profile[:name], :string), :asc}])
               |> Ash.read!()

      assert_raise Ash.Error.Invalid, fn ->
        Thing
        |> Ash.Query.sort([{Ash.Sort.expr_sort(profile[:secret], :string), :asc}])
        |> Ash.read!()
      end
    end

    test "reject references to unstable values in containers" do
      assert [_, _] = Thing |> Ash.Query.filter(is_nil(profile)) |> Ash.read!()

      for filter <- [
            expr(profile[:secret] == "a"),
            expr(details[:secret] == "a"),
            expr(profile == ^%{name: "n"})
          ] do
        error =
          assert_raise Ash.Error.Invalid, fn ->
            Thing |> Ash.Query.filter(^filter) |> Ash.read!()
          end

        assert Exception.message(error) =~ "except in is_nil checks"
      end
    end

    test "reject references in parent" do
      error =
        assert_raise Ash.Error.Invalid, fn ->
          Thing |> Ash.Query.filter(exists(Holder, parent(secret) == "a")) |> Ash.read!()
        end

      assert Exception.message(error) =~ "secret cannot be referenced in filters"
    end

    test "reject references in unrelated exists inside of calculations" do
      error =
        assert_raise Ash.Error.Invalid, fn ->
          Thing |> Ash.Query.filter(secret_taken?) |> Ash.read!()
        end

      assert Exception.message(error) =~ "secret cannot be referenced in filters"
    end

    test "reject references in unrelated exists" do
      error =
        assert_raise Ash.Error.Invalid, fn ->
          Thing |> Ash.Query.filter(exists(Thing, secret == "a")) |> Ash.read!()
        end

      assert Exception.message(error) =~ "secret cannot be referenced in filters"
    end
  end

  describe "calculations" do
    setup do
      Thing |> Ash.Changeset.for_create(:create, %{secret: "a", hidden: "b"}) |> Ash.create!()
      :ok
    end

    test "evaluate references to attributes with runtime storage on loaded values" do
      assert [%{secret_copy: "a"}] = Thing |> Ash.Query.load(:secret_copy) |> Ash.read!()
    end

    test "evaluate references into containers with runtime storage on loaded values" do
      Thing
      |> Ash.Changeset.for_create(:create, %{profile: %{name: "n", secret: "p"}})
      |> Ash.create!()

      assert ["p"] =
               Thing
               |> Ash.Query.filter(not is_nil(profile))
               |> Ash.Query.load(:profile_secret)
               |> Ash.read!()
               |> Enum.map(& &1.profile_secret)
    end

    test "Ash.calculate never sends values with unstable storage to the data layer" do
      assert {:ok, "a"} = Ash.calculate(Thing, :secret_copy, refs: %{secret: "a"})

      assert {:error, error} =
               Ash.calculate(Thing, :secret_copy, refs: %{secret: "a"}, data_layer?: true)

      assert Exception.message(error) =~ "the data layer cannot receive the value of :secret"
    end

    test "reject expressions that cannot be calculated in Elixir" do
      error =
        assert_raise Ash.Error.Invalid, fn ->
          Thing |> Ash.Query.load(:lower_name_and_secret) |> Ash.read!()
        end

      assert Exception.message(error) =~ "cannot be calculated in Elixir"
    end

    test "reject references to attributes with opaque storage" do
      error =
        assert_raise Ash.Error.Invalid, fn ->
          Thing |> Ash.Query.load(:hidden_copy) |> Ash.read!()
        end

      assert Exception.message(error) =~ "hidden cannot be referenced"
    end

    test "allow attributes with opaque storage in is_nil checks" do
      assert [%{hidden_present?: true}] =
               Thing |> Ash.Query.load(:hidden_present?) |> Ash.read!()
    end
  end

  describe "aggregates" do
    setup do
      holder = Holder |> Ash.Changeset.for_create(:create, %{}) |> Ash.create!()

      Thing
      |> Ash.Changeset.for_create(:create, %{secret: "a", holder_id: holder.id})
      |> Ash.create!()

      %{holder: holder}
    end

    test "count, return and check the existence of values with unstable storage", %{
      holder: holder
    } do
      assert %{secret_count: 1, first_secret: "a", secrets: ["a"], has_secret: true} =
               Ash.load!(holder, [:secret_count, :first_secret, :secrets, :has_secret])
    end

    test "cannot compare values with unstable storage", %{holder: holder} do
      for aggregate <- [:max_secret, :unique_secret_count] do
        error =
          assert_raise Ash.Error.Invalid, fn -> Ash.load!(holder, aggregate) end

        assert Exception.message(error) =~ "because its storage is not stable"
      end
    end

    test "cannot use expression calculations on values with unstable storage", %{
      holder: holder
    } do
      error = assert_raise Ash.Error.Invalid, fn -> Ash.load!(holder, :secret_copies) end
      assert Exception.message(error) =~ "references secret, whose storage is unstable"
    end

    test "results with unstable storage are treated like attributes with unstable storage", %{
      holder: holder
    } do
      assert [_] = Holder |> Ash.Query.filter(not is_nil(first_secret)) |> Ash.read!()

      error =
        assert_raise Ash.Error.Invalid, fn ->
          Holder |> Ash.Query.filter(first_secret == "a") |> Ash.read!()
        end

      assert Exception.message(error) =~ "except in is_nil checks"

      assert_raise Ash.Error.Invalid, fn ->
        Holder |> Ash.Query.sort(:first_secret) |> Ash.read!()
      end

      assert %{first_secret_shouted: "a!"} = Ash.load!(holder, :first_secret_shouted)

      {filter_caps, _} = Ash.Info.Manifest.Generator.CapabilitiesBuilder.build()
      resource = Ash.Info.Manifest.Generator.ResourceBuilder.build(Holder, [], filter_caps)
      first_secret = resource.fields[:first_secret]
      refute first_secret.sortable?
      assert Enum.map(first_secret.filter_operators, & &1.name) == [:is_nil]
      assert resource.fields[:secret_count].sortable?
    end

    test "report the least stable storage they support" do
      assert Ash.Query.Aggregate.min_supported_storage_stability(:list, false) == :opaque
      assert Ash.Query.Aggregate.min_supported_storage_stability(:list, true) == :stable
      assert Ash.Query.Aggregate.min_supported_storage_stability(:max, false) == :stable

      assert Ash.Query.Aggregate.min_supported_storage_stability(
               :custom,
               false,
               {CountingAggregate, []}
             ) == :runtime
    end
  end

  describe "writes" do
    setup do
      thing =
        Thing |> Ash.Changeset.for_create(:create, %{name: "n", secret: "a"}) |> Ash.create!()

      %{thing: thing}
    end

    test "evaluate expressions for attributes with unstable storage on the loaded record", %{
      thing: thing
    } do
      changeset =
        thing
        |> Ash.Changeset.for_update(:update, %{})
        |> Ash.Changeset.atomic_update(:secret, expr(name))

      refute Keyword.has_key?(changeset.atomics, :secret)
      assert Ash.Changeset.get_attribute(changeset, :secret) == "n"
      assert %{secret: "n"} = Ash.update!(changeset)
    end

    test "evaluate expressions that reference attributes with unstable storage on the loaded record",
         %{thing: thing} do
      changeset = Ash.Changeset.for_update(thing, :suffix_name, %{})

      refute Keyword.has_key?(changeset.atomics, :name)
      assert %{name: "a-x"} = Ash.update!(changeset)
    end

    test "reject actions that must be atomic and reference attributes with unstable storage", %{
      thing: thing
    } do
      error =
        assert_raise Ash.Error.Framework, fn ->
          thing |> Ash.Changeset.for_update(:suffix_name_atomically, %{}) |> Ash.update!()
        end

      assert Exception.message(error) =~ "because its storage is unstable"
    end

    test "cannot run atomic changes that reference attributes with unstable storage atomically" do
      assert %Ash.BulkResult{status: :error, errors: [error]} =
               Ash.bulk_update(Thing, :suffix_name, %{}, strategy: :atomic)

      assert Exception.message(error) =~ "because its storage is unstable"

      assert %Ash.BulkResult{status: :success, records: [%{name: "a-x"}]} =
               Ash.bulk_update(Thing, :suffix_name, %{},
                 strategy: [:atomic, :stream],
                 return_records?: true
               )
    end

    test "run validations that reference attributes with unstable storage on the loaded record" do
      assert %Ash.BulkResult{status: :error, errors: [error]} =
               Ash.bulk_update(Thing, :require_secret, %{name: "m"}, strategy: :atomic)

      assert Exception.message(error) =~ "because its storage is unstable"

      assert %Ash.BulkResult{status: :success, records: [%{name: "m"}]} =
               Ash.bulk_update(Thing, :require_secret, %{name: "m"},
                 strategy: [:atomic, :stream],
                 return_records?: true
               )
    end
  end

  test "identities cannot use attributes with unstable storage" do
    output =
      ExUnit.CaptureIO.capture_io(:stderr, fn ->
        defmodule UnstableIdentity do
          @moduledoc false
          use Ash.Resource,
            domain: Ash.Test.Type.StorageStabilityTest.Domain,
            validate_domain_inclusion?: false,
            data_layer: Ash.DataLayer.Ets

          attributes do
            uuid_primary_key :id
            attribute :secret, Ash.Test.Type.StorageStabilityTest.Scrambled, public?: true
          end

          identities do
            identity :unique_secret, [:secret]
          end
        end
      end)

    assert output =~ "Identity keys must have stable storage, but :secret does not"
  end

  test "primary keys cannot have unstable storage" do
    output =
      ExUnit.CaptureIO.capture_io(:stderr, fn ->
        defmodule UnstablePrimaryKey do
          @moduledoc false
          use Ash.Resource,
            domain: Ash.Test.Type.StorageStabilityTest.Domain,
            validate_domain_inclusion?: false,
            data_layer: Ash.DataLayer.Ets

          attributes do
            attribute :id, Ash.Test.Type.StorageStabilityTest.Scrambled,
              primary_key?: true,
              allow_nil?: false
          end
        end
      end)

    assert output =~ "Primary keys must have stable storage, but :id does not"
  end

  test "upserts cannot compute values from incoming values with unstable storage" do
    changeset =
      Thing
      |> Ash.Changeset.for_create(:create, %{name: "x", secret: "a"}, upsert?: true)
      |> Ash.Changeset.atomic_update(:name, expr(upsert_conflict(:secret)))

    refute changeset.valid?

    assert Exception.message(Ash.Error.to_error_class(changeset.errors)) =~
             "because its storage is unstable"
  end

  test "relationships cannot join on attributes with unstable storage" do
    output =
      ExUnit.CaptureIO.capture_io(:stderr, fn ->
        defmodule UnstableRelationship do
          @moduledoc false
          use Ash.Resource,
            domain: Ash.Test.Type.StorageStabilityTest.Domain,
            validate_domain_inclusion?: false,
            data_layer: Ash.DataLayer.Ets

          attributes do
            uuid_primary_key :id
            attribute :secret, Ash.Test.Type.StorageStabilityTest.Scrambled, public?: true
          end

          relationships do
            has_many :things, Ash.Test.Type.StorageStabilityTest.Thing,
              source_attribute: :secret,
              destination_attribute: :name
          end
        end
      end)

    assert output =~ "Relationship :things joins on"
    assert output =~ "secret, whose storage is unstable"
  end

  test "multitenancy cannot use attributes with unstable storage" do
    output =
      ExUnit.CaptureIO.capture_io(:stderr, fn ->
        defmodule UnstableTenant do
          @moduledoc false
          use Ash.Resource,
            domain: Ash.Test.Type.StorageStabilityTest.Domain,
            validate_domain_inclusion?: false,
            data_layer: Ash.DataLayer.Ets

          multitenancy do
            strategy :attribute
            attribute :tenant
          end

          attributes do
            uuid_primary_key :id
            attribute :tenant, Ash.Test.Type.StorageStabilityTest.Scrambled, public?: true
          end
        end
      end)

    assert output =~ "Attribute tenant used in multitenancy configuration has unstable storage"
  end

  test "the manifest offers only is_nil for attributes with unstable storage" do
    {filter_caps, _} = Ash.Info.Manifest.Generator.CapabilitiesBuilder.build()
    resource = Ash.Info.Manifest.Generator.ResourceBuilder.build(Thing, [], filter_caps)

    secret = resource.fields[:secret]
    assert secret.filterable?
    refute secret.sortable?
    assert Enum.map(secret.filter_operators, & &1.name) == [:is_nil]
    assert secret.filter_functions == []
    assert Enum.any?(resource.fields[:plain].filter_operators, &(&1.name == :==))
  end
end
