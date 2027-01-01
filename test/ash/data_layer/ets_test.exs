# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.DataLayer.EtsTest do
  use ExUnit.Case, async: false

  alias Ash.DataLayer.Ets, as: EtsDataLayer
  alias Ash.DataLayer.Ets.Query
  import Ash.Test

  require Ash.Query

  setup do
    on_exit(fn ->
      Ash.DataLayer.Ets.stop(__MODULE__.EtsTestUser)
    end)
  end

  alias Ash.Test.Domain, as: Domain

  defmodule EtsTestUser do
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    actions do
      defaults [:read, :destroy, create: :*]

      update :update do
        accept :*
        require_atomic? false
      end
    end

    identities do
      identity :unique_name, [:name], pre_check_with: Domain
    end

    attributes do
      uuid_primary_key :id, writable?: true
      attribute :name, :string, public?: true
      attribute :age, :integer, public?: true
      attribute :title, :string, public?: true
      attribute :roles, {:array, :atom}, public?: true
      create_timestamp :inserted_at
      update_timestamp :updated_at, writable?: true, public?: true
    end
  end

  defmodule EtsNoPrimaryKeyTestEvent do
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    actions do
      defaults [:read, create: :*]
    end

    attributes do
      attribute :name, :string, public?: true
    end
  end

  defmodule EtsIntegerPrimaryKeyTestUser do
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    actions do
      defaults [:read, :destroy, create: :*]
    end

    attributes do
      integer_primary_key :id, writable?: true
      attribute :name, :string, public?: true
    end
  end

  defmodule EtsPosition do
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    import Ash.Expr

    ets do
      private? true
    end

    actions do
      defaults [:read]

      create :create, accept: [:unrealized_pnl]

      update :add_pnl do
        change atomic_update(
                 :unrealized_pnl,
                 expr(unrealized_pnl + ^Decimal.new("0.0816"))
               )
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :unrealized_pnl, :decimal, allow_nil?: false, public?: true
    end
  end

  test "won't compile with identities that don't precheck" do
    output =
      ExUnit.CaptureIO.capture_io(:stderr, fn ->
        defmodule Example do
          use Ash.Resource,
            domain: Domain,
            data_layer: Ash.DataLayer.Ets

          attributes do
            uuid_primary_key :id
            attribute :name, :string, public?: true
          end

          identities do
            identity :unique_name, [:name]
          end
        end
      end)

    assert String.contains?(output, "pre_check_with")
  end

  test "debug logging formats structs without Enumerable in atomics (e.g. Decimal)" do
    previous_level = Logger.level()
    Logger.configure(level: :debug)
    on_exit(fn -> Logger.configure(level: previous_level) end)

    position =
      EtsPosition
      |> Ash.Changeset.for_create(:create, %{unrealized_pnl: Decimal.new("1.0")})
      |> Ash.create!()

    log =
      ExUnit.CaptureLog.capture_log(fn ->
        position
        |> Ash.Changeset.for_update(:add_pnl, %{})
        |> Ash.update!()
      end)

    refute log =~ "Failed to format changes"
    assert log =~ "0.0816"
  end

  test "resource_to_query" do
    assert %Query{resource: EtsTestUser} = EtsDataLayer.resource_to_query(EtsTestUser, nil)
  end

  test "limit, offset, filter, sort" do
    query = EtsDataLayer.resource_to_query(EtsTestUser, nil)
    assert {:ok, %Query{limit: 3}} = EtsDataLayer.limit(query, 3, :foo)
    assert {:ok, %Query{offset: 10}} = EtsDataLayer.offset(query, 10, :foo)
    assert {:ok, %Query{filter: :all}} = EtsDataLayer.filter(query, :all, :foo)
    assert {:ok, %Query{sort: :asc}} = EtsDataLayer.sort(query, :asc, :foo)
  end

  test "create" do
    assert %EtsTestUser{id: id, name: "Mike"} = create_user(%{name: "Mike"})

    assert [{%{id: ^id}, %EtsTestUser{name: "Mike", id: ^id}}] = user_table()
  end

  test "create rejects a duplicate primary key instead of overwriting" do
    id = Ash.UUID.generate()

    assert %EtsTestUser{id: ^id, name: "Mike"} = create_user(%{id: id, name: "Mike"})

    assert {:error, %Ash.Error.Invalid{} = error} =
             EtsTestUser
             |> Ash.Changeset.for_create(:create, %{id: id, name: "Joe"})
             |> Ash.create()

    assert Exception.message(error) =~ "has already been taken"

    assert [{%{id: ^id}, %EtsTestUser{name: "Mike", id: ^id}}] = user_table()
  end

  test "create allows duplicate rows for a resource without a primary key" do
    for name <- ["a", "b", "a"] do
      assert {:ok, _} =
               EtsNoPrimaryKeyTestEvent
               |> Ash.Changeset.for_create(:create, %{name: name})
               |> Ash.create()
    end

    names = EtsNoPrimaryKeyTestEvent |> Ash.read!() |> Enum.map(& &1.name) |> Enum.sort()
    assert names == ["a", "a", "b"]
  end

  test "update" do
    %EtsTestUser{id: id} = user = create_user(%{name: "Mike"})

    assert [{%{id: ^id}, %EtsTestUser{id: ^id, name: "Mike"}}] = user_table()

    user
    |> Ash.Changeset.for_update(:update, %{name: "Joe"})
    |> Ash.update!()

    assert [{%{id: ^id}, %EtsTestUser{name: "Joe", id: ^id}}] = user_table()
  end

  test "upsert" do
    %EtsTestUser{id: id} = create_user(%{name: "Mike"}, upsert?: true)

    assert [{%{id: ^id}, %EtsTestUser{id: ^id, name: "Mike"}}] = user_table()

    create_user(%{name: "Joe", id: id}, upsert?: true)

    assert [{%{id: ^id}, %EtsTestUser{name: "Joe", id: ^id}}] = user_table()
  end

  test "upsert reports whether the record was inserted or updated" do
    upsert = fn params ->
      EtsTestUser
      |> Ash.Changeset.for_create(:create, params)
      |> Ash.create!(upsert?: true)
    end

    inserted = upsert.(%{name: "Mike"})
    assert Ash.Resource.get_metadata(inserted, :upsert_action) == :insert

    updated = upsert.(%{name: "Joe", id: inserted.id})
    assert Ash.Resource.get_metadata(updated, :upsert_action) == :update
  end

  test "upsert with nil key value" do
    %EtsTestUser{id: id} =
      create_user(%{name: nil}, upsert?: true, upsert_identity: :unique_name)

    assert [{%{id: ^id}, %EtsTestUser{id: ^id, name: nil}}] = user_table()

    create_user(%{name: nil, age: 25},
      upsert?: true,
      upsert_identity: :unique_name
    )

    assert [{%{id: ^id}, %EtsTestUser{name: nil, age: 25}}] =
             user_table()
  end

  test "upsert with empty upsert_fields does not update update_timestamp" do
    past = DateTime.add(DateTime.utc_now(), -60, :second)

    %EtsTestUser{id: id} = create_user(%{name: "Mike", updated_at: past})

    updated =
      create_user(%{name: "Mike Updated", id: id},
        upsert?: true,
        upsert_fields: []
      )

    assert updated.id == id
    assert updated.name == "Mike"
    assert DateTime.compare(updated.updated_at, past) == :eq
  end

  test "upsert does not update update_timestamp when touch_update_defaults? is false" do
    past = DateTime.add(DateTime.utc_now(), -60, :second)

    %EtsTestUser{id: id} = create_user(%{name: "Mike", updated_at: past})

    updated =
      create_user(%{name: "Mike Updated", id: id},
        upsert?: true,
        touch_update_defaults?: false
      )

    assert updated.id == id
    assert updated.name == "Mike Updated"
    assert DateTime.compare(updated.updated_at, past) == :eq
  end

  test "upsert preserves explicitly set update_default fields when touch_update_defaults? is false" do
    past = DateTime.add(DateTime.utc_now(), -120, :second)
    explicit_time = DateTime.add(DateTime.utc_now(), -30, :second)

    %EtsTestUser{id: id} = create_user(%{name: "Mike", updated_at: past})

    updated =
      create_user(%{name: "Mike Updated", id: id, updated_at: explicit_time},
        upsert?: true,
        touch_update_defaults?: false
      )

    assert updated.id == id
    assert updated.name == "Mike Updated"
    assert DateTime.compare(updated.updated_at, explicit_time) == :eq
  end

  test "upsert does not update update_timestamp when values are unchanged" do
    past = DateTime.add(DateTime.utc_now(), -60, :second)

    %EtsTestUser{id: id} = create_user(%{name: "Mike", age: 30, updated_at: past})

    unchanged_default =
      create_user(%{name: "Mike", id: id}, upsert?: true, upsert_identity: :unique_name)

    assert DateTime.compare(unchanged_default.updated_at, past) == :eq

    unchanged_explicit =
      create_user(%{name: "Mike", id: id},
        upsert?: true,
        upsert_identity: :unique_name,
        upsert_fields: [:name]
      )

    assert DateTime.compare(unchanged_explicit.updated_at, past) == :eq

    unchanged_replace_except =
      create_user(%{name: "Mike", age: 30, id: id},
        upsert?: true,
        upsert_identity: :unique_name,
        upsert_fields: {:replace_all_except, [:inserted_at]}
      )

    assert DateTime.compare(unchanged_replace_except.updated_at, past) == :eq

    # :replace_all includes create_timestamp :inserted_at, whose fresh default changes the row
    changed_replace_all =
      create_user(%{name: "Mike", age: 30, id: id},
        upsert?: true,
        upsert_identity: :unique_name,
        upsert_fields: :replace_all
      )

    assert DateTime.after?(changed_replace_all.updated_at, past)
  end

  test "upsert does not update update_timestamp when only non-upserted fields differ" do
    past = DateTime.add(DateTime.utc_now(), -60, :second)

    %EtsTestUser{id: id} = create_user(%{name: "Mike", age: 30, updated_at: past})

    updated =
      create_user(%{name: "Mike", age: 31, id: id},
        upsert?: true,
        upsert_identity: :unique_name,
        upsert_fields: [:name]
      )

    assert updated.age == 30
    assert DateTime.compare(updated.updated_at, past) == :eq
  end

  test "upsert updates update_timestamp only when an upserted field actually changes including nil transitions" do
    past = DateTime.add(DateTime.utc_now(), -60, :second)

    %EtsTestUser{id: id} = create_user(%{name: "Mike", title: nil, updated_at: past})

    nil_to_nil =
      create_user(%{name: "Mike", title: nil, id: id},
        upsert?: true,
        upsert_identity: :unique_name,
        upsert_fields: [:name, :title]
      )

    assert DateTime.compare(nil_to_nil.updated_at, past) == :eq

    nil_to_value =
      create_user(%{name: "Mike", title: "Engineer", id: id},
        upsert?: true,
        upsert_identity: :unique_name,
        upsert_fields: [:name, :title]
      )

    assert nil_to_value.title == "Engineer"
    assert DateTime.after?(nil_to_value.updated_at, past)

    later = DateTime.add(DateTime.utc_now(), -30, :second)

    create_user(%{name: "Mike", id: id, updated_at: later},
      upsert?: true,
      upsert_identity: :unique_name,
      upsert_fields: [:name, :updated_at]
    )

    value_to_nil =
      create_user(%{name: "Mike", title: nil, id: id},
        upsert?: true,
        upsert_identity: :unique_name,
        upsert_fields: [:name, :title]
      )

    assert is_nil(value_to_nil.title)
    assert DateTime.after?(value_to_nil.updated_at, later)
  end

  test "upsert with explicit updated_at sets it even when other fields are unchanged" do
    past = DateTime.add(DateTime.utc_now(), -120, :second)
    explicit_time = DateTime.add(DateTime.utc_now(), -30, :second)

    %EtsTestUser{id: id} = create_user(%{name: "Mike", updated_at: past})

    updated =
      create_user(%{name: "Mike", id: id, updated_at: explicit_time},
        upsert?: true,
        upsert_identity: :unique_name,
        upsert_fields: [:name, :updated_at]
      )

    assert DateTime.compare(updated.updated_at, explicit_time) == :eq
  end

  test "upsert with atomic_update only bumps update_timestamp when atomic result changes" do
    require Ash.Expr
    past = DateTime.add(DateTime.utc_now(), -60, :second)

    %EtsTestUser{id: id} = create_user(%{name: "Mike", age: 30, updated_at: past})

    unchanged =
      EtsTestUser
      |> Ash.Changeset.for_create(:create, %{name: "Mike", id: id}, upsert?: true)
      |> Ash.Changeset.atomic_update(:age, Ash.Expr.expr(age + 0))
      |> Ash.create!(upsert?: true, upsert_identity: :unique_name, upsert_fields: [])

    assert unchanged.age == 30
    assert DateTime.compare(unchanged.updated_at, past) == :eq

    changed =
      EtsTestUser
      |> Ash.Changeset.for_create(:create, %{name: "Mike", id: id}, upsert?: true)
      |> Ash.Changeset.atomic_update(:age, Ash.Expr.expr(age + 1))
      |> Ash.create!(upsert?: true, upsert_identity: :unique_name, upsert_fields: [])

    assert changed.age == 31
    assert DateTime.after?(changed.updated_at, past)
  end

  test "bulk_create with upsert updates update_timestamp" do
    past = DateTime.add(DateTime.utc_now(), -60, :second)

    %EtsTestUser{id: id} = create_user(%{name: "Mike", updated_at: past})

    assert [{_, %EtsTestUser{updated_at: stored}}] = user_table()
    assert DateTime.compare(stored, past) == :eq

    result =
      Ash.bulk_create!(
        [%{name: "Mike Updated", id: id}],
        EtsTestUser,
        :create,
        upsert?: true,
        upsert_fields: [:name],
        return_records?: true
      )

    assert [%EtsTestUser{id: ^id, name: "Mike Updated", updated_at: new_updated_at}] =
             result.records

    assert DateTime.after?(new_updated_at, past)
  end

  test "bulk_create with empty upsert does not update update_timestamp" do
    past = DateTime.add(DateTime.utc_now(), -60, :second)

    %EtsTestUser{id: id} = create_user(%{name: "Mike", updated_at: past})

    result =
      Ash.bulk_create!(
        [%{name: "Mike Updated", id: id}],
        EtsTestUser,
        :create,
        upsert?: true,
        upsert_fields: [],
        return_records?: true
      )

    assert [%EtsTestUser{id: ^id, updated_at: new_updated_at}] = result.records
    assert DateTime.compare(new_updated_at, past) == :eq
  end

  test "bulk_create with upsert does not update update_timestamp when touch_update_defaults? is false" do
    past = DateTime.add(DateTime.utc_now(), -60, :second)

    %EtsTestUser{id: id} = create_user(%{name: "Mike", updated_at: past})

    assert [{_, %EtsTestUser{updated_at: stored}}] = user_table()
    assert DateTime.compare(stored, past) == :eq

    result =
      Ash.bulk_create!(
        [%{name: "Mike Updated", id: id}],
        EtsTestUser,
        :create,
        upsert?: true,
        upsert_fields: [:name],
        touch_update_defaults?: false,
        return_records?: true
      )

    assert [%EtsTestUser{id: ^id, name: "Mike Updated", updated_at: new_updated_at}] =
             result.records

    assert DateTime.compare(new_updated_at, past) == :eq
  end

  test "bulk_create with upsert preserves explicitly set update_default fields when touch_update_defaults? is false" do
    past = DateTime.add(DateTime.utc_now(), -120, :second)
    explicit_time = DateTime.add(DateTime.utc_now(), -30, :second)

    %EtsTestUser{id: id} = create_user(%{name: "Mike", updated_at: past})

    result =
      Ash.bulk_create!(
        [%{name: "Mike Updated", id: id, updated_at: explicit_time}],
        EtsTestUser,
        :create,
        upsert?: true,
        upsert_fields: [:name, :updated_at],
        touch_update_defaults?: false,
        return_records?: true
      )

    assert [%EtsTestUser{id: ^id, name: "Mike Updated", updated_at: new_updated_at}] =
             result.records

    assert DateTime.compare(new_updated_at, explicit_time) == :eq
  end

  test "bulk_create with upsert only bumps update_timestamp on changed records" do
    past = DateTime.add(DateTime.utc_now(), -60, :second)

    %EtsTestUser{id: unchanged_id} = create_user(%{name: "Mike", age: 30, updated_at: past})
    %EtsTestUser{id: changed_id} = create_user(%{name: "Joe", age: 25, updated_at: past})
    new_id = Ash.UUID.generate()

    result =
      Ash.bulk_create!(
        [
          %{id: unchanged_id, name: "Mike", age: 99},
          %{id: changed_id, name: "Joe Updated", age: 25},
          %{id: new_id, name: "New", age: 20}
        ],
        EtsTestUser,
        :create,
        upsert?: true,
        upsert_fields: [:name],
        return_records?: true
      )

    by_id = Map.new(result.records, &{&1.id, &1})

    assert DateTime.compare(by_id[unchanged_id].updated_at, past) == :eq
    assert by_id[unchanged_id].age == 30
    assert DateTime.after?(by_id[changed_id].updated_at, past)
    assert by_id[changed_id].name == "Joe Updated"
    assert by_id[new_id].name == "New"
  end

  test "destroy" do
    mike = create_user(%{name: "Mike"})
    %EtsTestUser{id: joes_id} = joe = create_user(%{name: "Joe"})

    assert length(user_table()) == 2

    Ash.destroy!(mike)

    assert [{%{id: ^joes_id}, ^joe}] = strip_metadata(user_table())
  end

  test "stop deletes a private table, and the next write makes a new one" do
    create_user(%{name: "Mike"})

    assert :ok = Ash.DataLayer.Ets.stop(EtsTestUser)
    assert :ok = Ash.DataLayer.Ets.stop(EtsTestUser)
    assert [] = Ash.read!(EtsTestUser)

    create_user(%{name: "Joe"})
    assert [%EtsTestUser{name: "Joe"}] = Ash.read!(EtsTestUser)
  end

  test "get" do
    create_user(%{name: "Mike"})
    create_user(%{name: "Joe"})
    %{id: id} = create_user(%{name: "Matthew"})
    create_user(%{name: "Zachary"})

    assert %EtsTestUser{id: ^id, name: "Matthew"} = Ash.get!(EtsTestUser, id)
  end

  test "sort" do
    mike = create_user(%{name: "Mike"})
    joe = create_user(%{name: "Joe"})
    matthew = create_user(%{name: "Matthew"})
    zachary = create_user(%{name: "Zachary"})

    query =
      EtsTestUser
      |> Ash.Query.new()
      |> Ash.Query.sort(:name)

    assert [^joe, ^matthew, ^mike, ^zachary] = strip_metadata(Ash.read!(query))
  end

  test "limit" do
    _mike = create_user(%{name: "Mike"})
    joe = create_user(%{name: "Joe"})
    matthew = create_user(%{name: "Matthew"})
    _zachary = create_user(%{name: "Zachary"})

    query =
      EtsTestUser
      |> Ash.Query.new()
      |> Ash.Query.sort(:name)
      |> Ash.Query.limit(2)

    assert [^joe, ^matthew] = strip_metadata(Ash.read!(query))
  end

  test "offset" do
    mike = create_user(%{name: "Mike"})
    _joe = create_user(%{name: "Joe"})
    matthew = create_user(%{name: "Matthew"})
    zachary = create_user(%{name: "Zachary"})

    query =
      EtsTestUser
      |> Ash.Query.new()
      |> Ash.Query.sort(:name)
      |> Ash.Query.offset(1)

    assert [^matthew, ^mike, ^zachary] = strip_metadata(Ash.read!(query))
  end

  describe "filter" do
    setup do
      mike = create_user(%{name: "Mike", age: 37, title: "Dad", roles: [:user]})
      joe = create_user(%{name: "Joe", age: 11, roles: [:admin, :support]})
      matthew = create_user(%{name: "Matthew", age: 9, roles: [:admin, :manager]})
      zachary = create_user(%{name: "Zachary", age: 6, roles: [:admin, :manager]})
      %{mike: mike, zachary: zachary, matthew: matthew, joe: joe}
    end

    test "values", %{zachary: zachary, matthew: matthew, joe: joe} do
      assert [^zachary] = strip_metadata(filter_users(name: "Zachary"))
      assert [^joe] = strip_metadata(filter_users(name: "Joe"))
      assert [^matthew] = strip_metadata(filter_users(age: 9))
    end

    test "has", %{matthew: matthew, zachary: zachary, joe: joe} do
      assert [^joe, ^matthew, ^zachary] =
               strip_metadata(filter_users(roles: [has: :admin]))

      assert [] =
               filter_users(roles: [has: :unknown])
    end

    test "intersects", %{matthew: matthew, zachary: zachary, joe: joe} do
      assert [^joe, ^matthew, ^zachary] =
               strip_metadata(filter_users(roles: [intersects: [:manager, :support]]))

      assert [] =
               filter_users(roles: [intersects: [:unknown]])
    end

    test "or, in, eq", %{mike: mike, zachary: zachary, joe: joe} do
      assert [^joe, ^mike, ^zachary] =
               strip_metadata(
                 filter_users(
                   or: [
                     [name: [in: ["Zachary", "Mike"]]],
                     [age: [eq: 11]]
                   ]
                 )
               )
    end

    test "and, in, eq", %{mike: mike} do
      assert [^mike] =
               strip_metadata(
                 filter_users(
                   and: [
                     [name: [in: ["Zachary", "Mike"]]],
                     [age: [eq: 37]]
                   ]
                 )
               )
    end

    test "and, in, not", %{zachary: zachary} do
      assert [^zachary] =
               strip_metadata(
                 filter_users(
                   and: [
                     [name: [in: ["Zachary", "Mike"]]],
                     [not: [age: 37]]
                   ]
                 )
               )
    end

    test "gt", %{mike: mike, joe: joe} do
      assert [^joe, ^mike] = strip_metadata(filter_users(age: [gt: 10]))
    end

    test "lt", %{zachary: zachary, matthew: matthew} do
      assert [^matthew, ^zachary] = strip_metadata(filter_users(age: [lt: 10]))
    end

    test "boolean", %{zachary: zachary, matthew: matthew} do
      assert [^matthew, ^zachary] = strip_metadata(filter_users(and: [true, age: [lt: 10]]))
    end

    test "is_nil", %{zachary: zachary, matthew: matthew, joe: joe} do
      assert [^joe, ^matthew, ^zachary] = strip_metadata(filter_users(title: [is_nil: true]))
    end
  end

  describe "integer primary key" do
    test "create" do
      supplied_id = 1

      %EtsIntegerPrimaryKeyTestUser{id: id} =
        EtsIntegerPrimaryKeyTestUser
        |> Ash.Changeset.for_create(:create, %{id: supplied_id, name: "Mike"})
        |> Ash.create!()

      assert supplied_id == id
    end

    test "create id key not supplied" do
      assert_raise(Ash.Error.Invalid, ~r/invalid primary key/i, fn ->
        EtsIntegerPrimaryKeyTestUser
        |> Ash.Changeset.for_create(:create, %{name: "Mike"})
        |> Ash.create!()
      end)
    end

    test "bulk create" do
      supplied_ids = [1, 2]

      result =
        Ash.bulk_create!(
          [
            %{id: List.first(supplied_ids), name: "Foo"},
            %{id: List.last(supplied_ids), name: "Bar"}
          ],
          EtsIntegerPrimaryKeyTestUser,
          :create,
          return_records?: true
        )

      ids =
        result.records
        |> Enum.map(& &1.id)

      assert Enum.sort(supplied_ids) == Enum.sort(ids)
    end

    test "bulk create id key not supplied" do
      assert_raise(Ash.Error.Invalid, ~r/invalid primary key/i, fn ->
        Ash.bulk_create!([%{name: "Foo"}, %{name: "Bar"}], EtsIntegerPrimaryKeyTestUser, :create)
      end)
    end
  end

  defmodule EtsMultitenantTestUser do
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    multitenancy do
      strategy :context
    end

    actions do
      defaults [:read, :destroy, create: :*, update: :*]
    end

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
    end
  end

  # Tenant values are usually request-derived. Reading an unknown tenant must not
  # intern an atom, create an ETS table, or spawn a table manager, because none of
  # those are ever reclaimed. See GHSA-2x3m-xq2g-j5v2.
  describe "context multitenancy does not allocate for unknown tenants" do
    setup do
      # warm up lazy module loading so it does not pollute the measurements
      Ash.read!(EtsMultitenantTestUser, tenant: "warmup")
      on_exit(fn -> Ash.DataLayer.Ets.stop(EtsMultitenantTestUser, "warmup") end)
      :ok
    end

    test "reading an unknown tenant allocates nothing and returns no records" do
      before_atoms = :erlang.system_info(:atom_count)
      before_processes = :erlang.system_info(:process_count)
      before_tables = length(:ets.all())

      for i <- 1..50 do
        assert [] = Ash.read!(EtsMultitenantTestUser, tenant: "unknown-tenant-#{i}")
      end

      assert :erlang.system_info(:atom_count) == before_atoms
      assert :erlang.system_info(:process_count) == before_processes
      assert length(:ets.all()) == before_tables
    end

    test "writing a tenant still creates its table, and reads then see the data" do
      on_exit(fn -> Ash.DataLayer.Ets.stop(EtsMultitenantTestUser, "written") end)

      user =
        EtsMultitenantTestUser
        |> Ash.Changeset.for_create(:create, %{name: "Mike"}, tenant: "written")
        |> Ash.create!()

      assert [%{name: "Mike"}] = Ash.read!(EtsMultitenantTestUser, tenant: "written")
      assert [] = Ash.read!(EtsMultitenantTestUser, tenant: "not-written")

      user
      |> Ash.Changeset.for_update(:update, %{name: "Zach"}, tenant: "written")
      |> Ash.update!()

      assert [%{name: "Zach"}] = Ash.read!(EtsMultitenantTestUser, tenant: "written")
    end

    test "updating a record in a tenant that was never written is a stale record" do
      user = struct(EtsMultitenantTestUser, id: Ash.UUID.generate(), name: "Ghost")

      user = %{
        user
        | __meta__: %Ecto.Schema.Metadata{state: :loaded, schema: EtsMultitenantTestUser}
      }

      assert {:error, %Ash.Error.Invalid{errors: [%Ash.Error.Changes.StaleRecord{}]}} =
               user
               |> Ash.Changeset.for_update(:update, %{name: "Zach"}, tenant: "never-written")
               |> Ash.update()

      assert :ok =
               user
               |> Ash.Changeset.for_destroy(:destroy, %{}, tenant: "never-written")
               |> Ash.destroy()
    end
  end

  defmodule EtsSharedTableTestEvent do
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    actions do
      defaults [:read, create: :*]
    end

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
    end
  end

  test "processes making the first create on a shared table at once all succeed" do
    on_exit(fn -> Ash.DataLayer.Ets.stop(EtsSharedTableTestEvent) end)

    tasks =
      for i <- 1..50 do
        Task.async(fn ->
          receive do
            :go -> Ash.create(EtsSharedTableTestEvent, %{name: "event #{i}"})
          end
        end)
      end

    Enum.each(tasks, &send(&1.pid, :go))

    assert [] == tasks |> Task.await_many() |> Enum.reject(&match?({:ok, _}, &1))
    assert length(Ash.read!(EtsSharedTableTestEvent)) == 50
  end

  defp filter_users(filter) do
    EtsTestUser
    |> Ash.Query.new()
    |> Ash.Query.sort(:name)
    |> Ash.Query.filter(^filter)
    |> Ash.read!()
  end

  defp create_user(attrs, opts \\ []) do
    EtsTestUser
    |> Ash.Changeset.for_create(:create, attrs)
    |> Ash.create!(opts)
    |> strip_metadata()
  end

  defp user_table do
    table = Process.get({:ash_ets_table, EtsTestUser, nil})

    if table do
      table
      |> ETS.Set.to_list!()
      |> Enum.map(&cast_user!/1)
    else
      []
    end
  end

  defmodule EtsTransactionAccount do
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      transaction_group :accounts
    end

    actions do
      defaults [:read, :destroy]

      create :create do
        primary? true
        accept [:email]
      end

      create :create_then_fail do
        accept [:email]

        change after_action(fn _changeset, _record, _context ->
                 raise "after the write"
               end)
      end

      create :create_slowly do
        accept [:email]

        change after_action(fn _changeset, record, _context ->
                 Process.sleep(50)
                 {:ok, record}
               end)
      end

      create :create_then_read_late do
        accept [:email]

        change after_action(fn _changeset, record, _context ->
                 Process.sleep(100)
                 Ash.read!(Ash.DataLayer.EtsTest.EtsTransactionAccount)
                 Process.sleep(1_000)
                 {:ok, record}
               end)
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :email, :string, public?: true
    end

    identities do
      identity :unique_email, [:email], pre_check_with: Domain
    end
  end

  defmodule EtsPrivateTransactionAccount do
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
      transaction_group :accounts
    end

    actions do
      defaults [:read, create: :*]
    end

    attributes do
      uuid_primary_key :id
    end
  end

  defmodule EtsTransactionLeft do
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      transaction_group :sides
    end

    actions do
      defaults [:read, create: :*]
    end

    attributes do
      uuid_primary_key :id
    end
  end

  defmodule EtsTransactionRight do
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      transaction_group :sides
    end

    actions do
      defaults [:read, create: :*]
    end

    attributes do
      uuid_primary_key :id
    end
  end

  defmodule EtsTransactionNote do
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      transaction_group :sides
    end

    actions do
      defaults [:read, :destroy, create: :*, update: :*]
    end

    attributes do
      uuid_primary_key :id
      attribute :body, :string, public?: true
    end
  end

  defmodule EtsTransactionHandle do
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      transaction_group :sides
    end

    actions do
      defaults [:read, :destroy, create: [:handle]]
    end

    attributes do
      uuid_primary_key :id
      attribute :handle, :ci_string, public?: true
    end

    identities do
      identity :unique_handle, [:handle]
    end
  end

  defmodule EtsTransactionMember do
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      transaction_group :members
    end

    multitenancy do
      strategy :attribute
      attribute :organization
    end

    actions do
      defaults [:read, create: [:email]]
    end

    attributes do
      uuid_primary_key :id
      attribute :organization, :string, public?: true
      attribute :email, :string, public?: true
    end

    identities do
      identity :unique_email, [:email]
    end
  end

  defmodule EtsTransactionSeat do
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      transaction_group :members
    end

    actions do
      defaults [:read, create: [:email, :active]]
    end

    attributes do
      uuid_primary_key :id
      attribute :email, :string, public?: true
      attribute :active, :boolean, public?: true
    end

    identities do
      identity :unique_active_email, [:email], where: expr(active == true)
    end
  end

  defmodule EtsTransactionEntry do
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      transaction_group :accounts
    end

    actions do
      defaults [:read]

      create :create do
        primary? true
        accept [:id, :email]
      end

      create :create_outside_transaction do
        accept [:id, :email]
        transaction? false
      end
    end

    attributes do
      uuid_primary_key :id, writable?: true, public?: true
      attribute :email, :string, public?: true
    end
  end

  defmodule EtsTransactionTag do
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      transaction_group :sides
    end

    actions do
      defaults [:read, :destroy, create: [:name]]
    end

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
    end

    identities do
      identity :unique_name, [:name], pre_check_with: Domain
    end
  end

  defmodule EtsTransactionTenant do
    defstruct [:id]

    defimpl Ash.ToTenant do
      def to_tenant(%{id: id}, _resource), do: "org_#{id}"
    end
  end

  defmodule EtsTransactionPrintableTenant do
    defstruct [:id]

    defimpl Ash.ToTenant do
      def to_tenant(%{id: id}, _resource), do: "org_#{id}"
    end

    defimpl String.Chars do
      def to_string(%{id: id}), do: "printed_#{id}"
    end
  end

  defmodule EtsTransactionTenantAccount do
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      transaction_group :tenant_accounts
    end

    multitenancy do
      strategy :context
    end

    actions do
      defaults [:read, create: [:email]]
    end

    attributes do
      uuid_primary_key :id
      attribute :email, :string, public?: true
    end

    identities do
      identity :unique_email, [:email], pre_check_with: Domain
    end
  end

  describe "transactions on a shared table" do
    setup do
      on_exit(fn ->
        for resource <- [
              EtsTransactionAccount,
              EtsTransactionEntry,
              EtsTransactionLeft,
              EtsTransactionRight,
              EtsTransactionNote,
              EtsTransactionTag,
              EtsTransactionHandle,
              EtsTransactionMember,
              EtsTransactionSeat,
              EtsSharedTableTestEvent
            ] do
          Ash.DataLayer.Ets.stop(resource)
        end

        Ash.DataLayer.Ets.stop(EtsTransactionTenantAccount, "org_1")
      end)
    end

    test "a resource that names a transaction group has them, private or not" do
      assert Ash.DataLayer.data_layer_can?(EtsTransactionAccount, :transact)
      assert Ash.DataLayer.data_layer_can?(EtsPrivateTransactionAccount, :transact)
      refute Ash.DataLayer.data_layer_can?(EtsSharedTableTestEvent, :transact)
    end

    test "another process reads only what a transaction has committed, without waiting for it, in a transaction or not" do
      parent = self()

      writer =
        Task.async(fn ->
          Ash.transaction(EtsTransactionAccount, fn ->
            Ash.create!(EtsTransactionAccount, %{email: "uncommitted@example.com"})
            send(parent, :written)

            receive do
              :commit -> :committed
            end
          end)
        end)

      assert_receive :written
      assert [] = Ash.read!(EtsTransactionAccount)

      assert {:ok, []} =
               Ash.transaction(EtsTransactionAccount, fn -> Ash.read!(EtsTransactionAccount) end)

      send(writer.pid, :commit)
      assert {:ok, :committed} = Task.await(writer)
      assert [_] = Ash.read!(EtsTransactionAccount)
    end

    test "a transaction reads what it wrote before it commits" do
      assert {:ok, [%{email: "mine@example.com"}]} =
               Ash.transaction(EtsTransactionAccount, fn ->
                 Ash.create!(EtsTransactionAccount, %{email: "mine@example.com"})
                 Ash.read!(EtsTransactionAccount)
               end)
    end

    test "a private table's transaction leaves nothing behind when it rolls back" do
      assert {:error, _} =
               Ash.transaction(EtsPrivateTransactionAccount, fn ->
                 Ash.create!(EtsPrivateTransactionAccount, %{})
                 Ash.DataLayer.rollback(EtsPrivateTransactionAccount, :rolled_back)
               end)

      assert [] = Ash.read!(EtsPrivateTransactionAccount)
    end

    test "a transaction and a destroy wait, in turn, for another transaction holding the record they write" do
      parent = self()
      note = Ash.create!(EtsTransactionNote, %{body: "first"})

      holder =
        Task.async(fn ->
          Ash.transaction(EtsTransactionRight, fn ->
            Ash.update!(note, %{body: "second"})
            send(parent, :holds)

            receive do
              :finish -> :holder_finished
            end
          end)
        end)

      assert_receive :holds

      waiter =
        Task.async(fn ->
          Ash.transaction(EtsTransactionLeft, fn ->
            Ash.update!(note, %{body: "third"})
            :waiter_finished
          end)
        end)

      refute Task.yield(waiter, 100)
      destroyer = Task.async(fn -> Ash.destroy(note) end)
      refute Task.yield(destroyer, 100)

      send(holder.pid, :finish)
      assert {:ok, :holder_finished} = Task.await(holder)
      assert {:ok, :waiter_finished} = Task.await(waiter)
      assert :ok = Task.await(destroyer)
      assert [] = Ash.read!(EtsTransactionNote)
    end

    test "transactions writing different records of one table do not wait for each other" do
      parent = self()
      note = Ash.create!(EtsTransactionNote, %{body: "first"})

      holder =
        Task.async(fn ->
          Ash.transaction(EtsTransactionRight, fn ->
            Ash.update!(note, %{body: "second"})
            send(parent, :holds)

            receive do
              :finish -> :holder_finished
            end
          end)
        end)

      assert_receive :holds

      other =
        Task.async(fn ->
          Ash.transaction(EtsTransactionLeft, fn ->
            Ash.create!(EtsTransactionNote, %{body: "other"})
          end)
        end)

      assert {:ok, {:ok, %{body: "other"}}} = Task.yield(other, 1_000)

      send(holder.pid, :finish)
      assert {:ok, :holder_finished} = Task.await(holder)
    end

    test "of two transactions waiting for each other, one fails with a deadlock and the other completes" do
      parent = self()
      [one, two] = [Ash.UUID.generate(), Ash.UUID.generate()]

      first =
        Task.async(fn ->
          Ash.transaction(EtsTransactionEntry, fn ->
            Ash.create!(EtsTransactionEntry, %{id: one})
            send(parent, :first_holds)

            receive do
              :cross -> Ash.create!(EtsTransactionEntry, %{id: two})
            end

            :first_finished
          end)
        end)

      assert_receive :first_holds

      second =
        Task.async(fn ->
          Ash.transaction(EtsTransactionEntry, fn ->
            Ash.create!(EtsTransactionEntry, %{id: two})
            send(parent, :second_holds)

            receive do
              :cross -> Ash.create!(EtsTransactionEntry, %{id: one})
            end

            :second_finished
          end)
        end)

      assert_receive :second_holds
      send(first.pid, :cross)
      refute Task.yield(first, 100)
      send(second.pid, :cross)

      assert {:error, %Ash.Error.Unknown.UnknownError{error: "deadlock detected" <> _}} =
               Task.await(second)

      assert {:ok, :first_finished} = Task.await(first)
      assert [_, _] = Ash.read!(EtsTransactionEntry)
    end

    test "of two processes nesting two groups' transactions in opposite orders, one fails with a deadlock and the other completes" do
      parent = self()
      id = Ash.UUID.generate()

      first =
        Task.async(fn ->
          Ash.transaction(EtsTransactionEntry, fn ->
            Ash.create!(EtsTransactionEntry, %{id: id})
            send(parent, :first_holds)

            receive do
              :cross -> Ash.create!(EtsTransactionHandle, %{handle: "crossed"})
            end

            :first_finished
          end)
        end)

      assert_receive :first_holds

      second =
        Task.async(fn ->
          Ash.transaction(EtsTransactionHandle, fn ->
            Ash.create!(EtsTransactionHandle, %{handle: "crossed"})
            send(parent, :second_holds)

            receive do
              :cross ->
                case Ash.create(EtsTransactionEntry, %{id: id}) do
                  {:ok, _entry} -> :second_finished
                  {:error, error} -> Ash.DataLayer.rollback(EtsTransactionHandle, error)
                end
            end
          end)
        end)

      assert_receive :second_holds
      send(first.pid, :cross)
      refute Task.yield(first, 100)
      send(second.pid, :cross)

      assert {:error, error} = Task.await(second)
      assert Exception.message(error) =~ "deadlock detected"
      assert {:ok, :first_finished} = Task.await(first)
      assert [%{id: ^id}] = Ash.read!(EtsTransactionEntry)
      assert [_] = Ash.read!(EtsTransactionHandle)
    end

    test "a bulk create stores no two records of one identity from its own batch" do
      result =
        Ash.bulk_create(
          [%{email: "same@example.com"}, %{email: "same@example.com"}],
          EtsTransactionAccount,
          :create,
          return_errors?: true
        )

      assert result.status == :error
      assert [] = Ash.read!(EtsTransactionAccount)
    end

    test "an action that runs past its timeout leaves none of its writes" do
      assert {:error, %Ash.Error.Invalid{errors: [%Ash.Error.Invalid.Timeout{}]}} =
               Ash.create(EtsTransactionAccount, %{email: "late@example.com"},
                 action: :create_slowly,
                 timeout: 10
               )

      assert [] = Ash.read!(EtsTransactionAccount)
    end

    test "simultaneous creates of one identity value keep one record" do
      results =
        at_once(20, fn _ -> Ash.create(EtsTransactionAccount, %{email: "same@example.com"}) end)

      assert Enum.count(results, &match?({:ok, _}, &1)) == 1
      assert Enum.count(results, &match?({:error, %Ash.Error.Invalid{}}, &1)) == 19
      assert [_] = Ash.read!(EtsTransactionAccount)
    end

    test "a rollback leaves none of the transaction's writes" do
      assert {:error, _} =
               Ash.transaction(EtsTransactionAccount, fn ->
                 Ash.create!(EtsTransactionAccount, %{email: "kept@example.com"})
                 Ash.DataLayer.rollback(EtsTransactionAccount, :rolled_back)
               end)

      assert [] = Ash.read!(EtsTransactionAccount)
    end

    test "an action that raises after its write leaves no record" do
      result =
        try do
          Ash.create(EtsTransactionAccount, %{email: "gone@example.com"},
            action: :create_then_fail
          )
        rescue
          error -> {:raised, error}
        end

      refute match?({:ok, _}, result)
      assert [] = Ash.read!(EtsTransactionAccount)
    end

    test "a rollback through one resource of a group leaves none of the group's writes" do
      assert {:error, _} =
               Ash.transaction([EtsTransactionLeft, EtsTransactionRight], fn ->
                 Ash.create!(EtsTransactionLeft, %{})
                 Ash.create!(EtsTransactionRight, %{})
                 Ash.DataLayer.rollback(EtsTransactionRight, :rolled_back)
               end)

      assert [] = Ash.read!(EtsTransactionLeft)
      assert [] = Ash.read!(EtsTransactionRight)
    end

    test "another group's transaction inside one keeps what it committed when the outer rolls back" do
      assert {:error, _} =
               Ash.transaction(EtsTransactionLeft, fn ->
                 Ash.create!(EtsTransactionLeft, %{})
                 Ash.create!(EtsTransactionAccount, %{email: "committed@example.com"})
                 Ash.DataLayer.rollback(EtsTransactionLeft, :rolled_back)
               end)

      assert [] = Ash.read!(EtsTransactionLeft)
      assert [_] = Ash.read!(EtsTransactionAccount)
    end

    test "a rollback leaves what was written to a table outside any transaction" do
      assert {:error, _} =
               Ash.transaction(EtsTransactionLeft, fn ->
                 Ash.create!(EtsTransactionLeft, %{})
                 Ash.create!(EtsSharedTableTestEvent, %{name: "outside"})
                 Ash.DataLayer.rollback(EtsTransactionLeft, :rolled_back)
               end)

      assert [] = Ash.read!(EtsTransactionLeft)
      assert [_] = Ash.read!(EtsSharedTableTestEvent)
    end

    test "a tenant that Ash.ToTenant converts transacts" do
      assert {:ok, _} =
               Ash.create(EtsTransactionTenantAccount, %{email: "a@example.com"},
                 tenant: %EtsTransactionTenant{id: 1}
               )

      assert [_] = Ash.read!(EtsTransactionTenantAccount, tenant: "org_1")
    end

    test "callers naming one tenant differently wait for one identity value" do
      parent = self()

      first =
        Task.async(fn ->
          Ash.transaction(EtsTransactionTenantAccount, fn ->
            Ash.create!(EtsTransactionTenantAccount, %{email: "same@example.com"},
              tenant: %EtsTransactionPrintableTenant{id: 1}
            )

            send(parent, :written)

            receive do
              :commit -> :committed
            end
          end)
        end)

      assert_receive :written

      second =
        Task.async(fn ->
          Ash.create(EtsTransactionTenantAccount, %{email: "same@example.com"}, tenant: "org_1")
        end)

      refute Task.yield(second, 300)

      send(first.pid, :commit)
      assert {:ok, :committed} = Task.await(first)
      assert {:error, %Ash.Error.Invalid{}} = Task.await(second)
      assert [_] = Ash.read!(EtsTransactionTenantAccount, tenant: "org_1")
    end

    test "a write outside any transaction waits for the transaction holding its record" do
      parent = self()
      id = Ash.UUID.generate()

      holder =
        Task.async(fn ->
          Ash.transaction(EtsTransactionEntry, fn ->
            Ash.create!(EtsTransactionEntry, %{id: id, email: "inside@example.com"})
            send(parent, :written)

            receive do
              :commit -> :committed
            end
          end)
        end)

      assert_receive :written

      outside =
        Task.async(fn ->
          Ash.create(EtsTransactionEntry, %{id: id, email: "outside@example.com"},
            action: :create_outside_transaction
          )
        end)

      refute Task.yield(outside, 100)

      send(holder.pid, :commit)
      assert {:ok, :committed} = Task.await(holder)
      assert {:error, _} = Task.await(outside)
      assert [%{email: "inside@example.com"}] = Ash.read!(EtsTransactionEntry)
    end

    test "a create nested in a transaction is refused an identity another transaction stored first" do
      parent = self()

      first =
        Task.async(fn ->
          Ash.transaction(EtsTransactionLeft, fn ->
            Ash.create!(EtsTransactionLeft, %{})

            EtsTransactionTag
            |> Ash.Changeset.for_create(:create, %{name: "elixir"})
            |> Ash.Changeset.before_action(fn changeset ->
              send(parent, :pre_checked)

              receive do
                :insert -> changeset
              end
            end)
            |> Ash.create()
          end)
        end)

      assert_receive :pre_checked

      assert {:ok, _} = Ash.create(EtsTransactionTag, %{name: "elixir"})

      send(first.pid, :insert)

      assert {:error,
              %Ash.Error.Invalid{
                errors: [%Ash.Error.Changes.InvalidChanges{message: "has already been taken"}]
              }} = Task.await(first)

      assert [_] = Ash.read!(EtsTransactionTag)
    end

    test "an action past its timeout stops at the next table it reads" do
      {micros, result} =
        :timer.tc(fn ->
          Ash.create(EtsTransactionAccount, %{email: "late@example.com"},
            action: :create_then_read_late,
            timeout: 50
          )
        end)

      assert {:error, %Ash.Error.Invalid{errors: [%Ash.Error.Invalid.Timeout{}]}} = result
      assert micros < 1_000_000
      assert [] = Ash.read!(EtsTransactionAccount)
    end

    test "a transaction past its timeout while waiting for a record returns a timeout" do
      parent = self()
      note = Ash.create!(EtsTransactionNote, %{body: "first"})

      holder =
        Task.async(fn ->
          Ash.transaction(EtsTransactionRight, fn ->
            Ash.update!(note, %{body: "second"})
            send(parent, :holds)

            receive do
              :finish -> :holder_finished
            end
          end)
        end)

      assert_receive :holds

      assert {:error, %Ash.Error.Invalid.Timeout{}} =
               Ash.transaction(EtsTransactionLeft, fn -> Ash.update(note, %{body: "late"}) end,
                 timeout: 200
               )

      send(holder.pid, :finish)
      assert {:ok, :holder_finished} = Task.await(holder)
    end

    test "a transaction whose table its own process stops commits none of its writes" do
      assert {:error, _} =
               Ash.transaction([EtsTransactionLeft, EtsTransactionRight], fn ->
                 Ash.create!(EtsTransactionLeft, %{})
                 Ash.create!(EtsTransactionRight, %{})
                 Ash.DataLayer.Ets.stop(EtsTransactionRight)
               end)

      assert [] = Ash.read!(EtsTransactionLeft)
    end

    test "a stop waits for the transaction holding its table, and a write asking for the table meanwhile runs once it is gone" do
      parent = self()

      holder =
        Task.async(fn ->
          Ash.transaction([EtsTransactionLeft, EtsTransactionRight], fn ->
            Ash.create!(EtsTransactionLeft, %{})
            Ash.create!(EtsTransactionRight, %{})
            send(parent, :written)

            receive do
              :commit -> :committed
            end
          end)
        end)

      assert_receive :written

      stopper = Task.async(fn -> Ash.DataLayer.Ets.stop(EtsTransactionRight) end)
      refute Task.yield(stopper, 100)

      later = Task.async(fn -> Ash.create(EtsTransactionRight, %{}) end)
      refute Task.yield(later, 100)

      send(holder.pid, :commit)
      assert {:ok, :committed} = Task.await(holder)
      assert :ok = Task.await(stopper)
      assert {:ok, %{id: id}} = Task.await(later)
      assert [_] = Ash.read!(EtsTransactionLeft)
      assert [%{id: ^id}] = Ash.read!(EtsTransactionRight)
    end

    test "a stop past its timeout raises naming the transaction that holds the table, and leaves nothing waiting behind it" do
      parent = self()

      holder =
        Task.async(fn ->
          Ash.transaction(EtsTransactionRight, fn ->
            Ash.create!(EtsTransactionRight, %{})
            send(parent, :written)

            receive do
              :commit -> :committed
            end
          end)
        end)

      assert_receive :written

      message =
        "the table of #{inspect(EtsTransactionRight)} was not stopped within 100ms: " <>
          "the transactions of #{inspect([holder.pid])} hold it"

      assert_raise RuntimeError, message, fn ->
        Ash.DataLayer.Ets.stop(EtsTransactionRight, nil, timeout: 100)
      end

      assert {:ok, _} =
               Task.await(Task.async(fn -> Ash.create(EtsTransactionRight, %{}) end), 1000)

      send(holder.pid, :commit)
      assert {:ok, :committed} = Task.await(holder)
      assert [_, _] = Ash.read!(EtsTransactionRight)
    end

    test "a stop raises when a transaction holding its table waits for the caller's own transaction" do
      parent = self()
      note = Ash.create!(EtsTransactionNote, %{body: "first"})

      assert {:ok, waiter} =
               Ash.transaction(EtsTransactionLeft, fn ->
                 Ash.update!(note, %{body: "held"})

                 waiter =
                   Task.async(fn ->
                     Ash.transaction(EtsTransactionRight, fn ->
                       Ash.create!(EtsTransactionRight, %{})
                       send(parent, :written)
                       Ash.update!(note, %{body: "waited"})
                       :waiter_finished
                     end)
                   end)

                 assert_receive :written
                 refute Task.yield(waiter, 100)

                 message =
                   "the table of #{inspect(EtsTransactionRight)} was not stopped: " <>
                     "the transactions holding it wait for one the caller has open"

                 assert_raise RuntimeError, message, fn ->
                   Ash.DataLayer.Ets.stop(EtsTransactionRight)
                 end

                 waiter
               end)

      assert {:ok, :waiter_finished} = Task.await(waiter)
      assert [%{body: "waited"}] = Ash.read!(EtsTransactionNote)
      assert [_] = Ash.read!(EtsTransactionRight)
    end

    test "a stop raises when a transaction holding its table waits for one the caller has open in another group" do
      parent = self()

      assert {:ok, waiter} =
               Ash.transaction(EtsTransactionHandle, fn ->
                 Ash.create!(EtsTransactionHandle, %{handle: "held"})

                 waiter =
                   Task.async(fn ->
                     Ash.transaction(EtsTransactionEntry, fn ->
                       Ash.create!(EtsTransactionEntry, %{})
                       send(parent, :written)
                       Ash.create(EtsTransactionHandle, %{handle: "held"})
                     end)
                   end)

                 assert_receive :written
                 refute Task.yield(waiter, 100)

                 message =
                   "the table of #{inspect(EtsTransactionEntry)} was not stopped: " <>
                     "the transactions holding it wait for one the caller has open"

                 assert_raise RuntimeError, message, fn ->
                   Ash.DataLayer.Ets.stop(EtsTransactionEntry)
                 end

                 waiter
               end)

      assert {:ok, {:error, %Ash.Error.Invalid{}}} = Task.await(waiter)
      assert [_] = Ash.read!(EtsTransactionEntry)
      assert [%{handle: handle}] = Ash.read!(EtsTransactionHandle)
      assert to_string(handle) == "held"
    end

    test "writers of one identity value wait for each other, and writers of other values do not" do
      parent = self()

      holder =
        Task.async(fn ->
          Ash.transaction(EtsTransactionTag, fn ->
            Ash.create!(EtsTransactionTag, %{name: "elixir"})
            send(parent, :written)

            receive do
              :commit -> :committed
            end
          end)
        end)

      assert_receive :written

      other = Task.async(fn -> Ash.create(EtsTransactionTag, %{name: "erlang"}) end)
      assert {:ok, {:ok, _}} = Task.yield(other, 1_000)

      same = Task.async(fn -> Ash.create(EtsTransactionTag, %{name: "elixir"}) end)
      refute Task.yield(same, 100)

      send(holder.pid, :commit)
      assert {:ok, :committed} = Task.await(holder)

      assert {:error,
              %Ash.Error.Invalid{
                errors: [%Ash.Error.Changes.InvalidChanges{message: "has already been taken"}]
              }} = Task.await(same)

      assert [_, _] = Ash.read!(EtsTransactionTag)
    end

    test "an identity holds without a pre-check, comparing values as their type does" do
      parent = self()

      holder =
        Task.async(fn ->
          Ash.transaction(EtsTransactionHandle, fn ->
            Ash.create!(EtsTransactionHandle, %{handle: "Elixir"})
            send(parent, :written)

            receive do
              :commit -> :committed
            end
          end)
        end)

      assert_receive :written

      other = Task.async(fn -> Ash.create(EtsTransactionHandle, %{handle: "elixir"}) end)
      refute Task.yield(other, 100)

      send(holder.pid, :commit)
      assert {:ok, :committed} = Task.await(holder)

      assert {:error,
              %Ash.Error.Invalid{
                errors: [%Ash.Error.Changes.InvalidChanges{message: "has already been taken"}]
              }} = Task.await(other)

      assert [_] = Ash.read!(EtsTransactionHandle)
    end

    test "a create is refused a value until the destroy that frees it commits" do
      parent = self()
      handle = Ash.create!(EtsTransactionHandle, %{handle: "elixir"})

      holder =
        Task.async(fn ->
          Ash.transaction(EtsTransactionHandle, fn ->
            Ash.destroy!(handle)
            send(parent, :destroyed)

            receive do
              :commit -> :committed
            end
          end)
        end)

      assert_receive :destroyed

      assert {:error,
              %Ash.Error.Invalid{
                errors: [%Ash.Error.Changes.InvalidChanges{message: "has already been taken"}]
              }} = Ash.create(EtsTransactionHandle, %{handle: "Elixir"})

      send(holder.pid, :commit)
      assert {:ok, :committed} = Task.await(holder)
      assert {:ok, _} = Ash.create(EtsTransactionHandle, %{handle: "Elixir"})
      assert [_] = Ash.read!(EtsTransactionHandle)
    end

    test "an identity of an attribute-multitenant resource holds one value per tenant" do
      assert {:ok, _} = Ash.create(EtsTransactionMember, %{email: "a@example.com"}, tenant: "one")
      assert {:ok, _} = Ash.create(EtsTransactionMember, %{email: "a@example.com"}, tenant: "two")

      assert {:error, %Ash.Error.Invalid{}} =
               Ash.create(EtsTransactionMember, %{email: "a@example.com"}, tenant: "one")
    end

    test "an identity with a where holds one value among the records it admits" do
      assert {:ok, _} = Ash.create(EtsTransactionSeat, %{email: "a@example.com", active: false})
      assert {:ok, _} = Ash.create(EtsTransactionSeat, %{email: "a@example.com", active: true})
      assert {:ok, _} = Ash.create(EtsTransactionSeat, %{email: "a@example.com", active: false})

      assert {:error, %Ash.Error.Invalid{}} =
               Ash.create(EtsTransactionSeat, %{email: "a@example.com", active: true})
    end

    test "a bulk update leaves out a record that stopped matching while it waited" do
      parent = self()
      note = Ash.create!(EtsTransactionNote, %{body: "open"})

      holder =
        Task.async(fn ->
          Ash.transaction(EtsTransactionNote, fn ->
            Ash.update!(note, %{body: "closed"})
            send(parent, :closed)

            receive do
              :commit -> :committed
            end
          end)
        end)

      assert_receive :closed

      updater =
        Task.async(fn ->
          EtsTransactionNote
          |> Ash.Query.filter(body == "open")
          |> Ash.bulk_update(:update, %{body: "seen"},
            strategy: :atomic,
            return_records?: true,
            return_errors?: true
          )
        end)

      refute Task.yield(updater, 100)

      send(holder.pid, :commit)
      assert {:ok, :committed} = Task.await(holder)
      assert %Ash.BulkResult{status: :success, records: []} = Task.await(updater)
      assert [%{body: "closed"}] = Ash.read!(EtsTransactionNote)
    end
  end

  # Runs `fun` for 1..count in as many processes released together, giving each three
  # seconds; one still running then is reported as `:still_running`.
  defp at_once(count, fun) do
    tasks =
      for n <- 1..count do
        Task.async(fn ->
          receive do
            :go -> fun.(n)
          end
        end)
      end

    Enum.each(tasks, &send(&1.pid, :go))

    tasks
    |> Task.yield_many(3_000)
    |> Enum.map(fn
      {_task, {:ok, result}} ->
        result

      {task, nil} ->
        Task.shutdown(task, :brutal_kill)
        :still_running
    end)
  end

  defp cast_user!({pkey, attrs}) do
    {:ok, user} = Ash.DataLayer.Ets.cast_record(attrs, EtsTestUser)
    {pkey, user}
  end
end
