# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Policy.RuntimeCheckRecordFilteringTest do
  @moduledoc false
  # The update and destroy tests use Mnesia, which is global.
  use ExUnit.Case, async: false

  import ExUnit.CaptureLog

  defmodule AllowedOnlyCheck do
    @moduledoc false
    use Ash.Policy.Check

    def describe(_), do: "record is allowed"

    def strict_check(_actor, _context, _opts), do: {:ok, :unknown}

    def check(_actor, records, _context, _opts) do
      Enum.filter(records, & &1.allowed)
    end
  end

  defmodule Record do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, :destroy, create: :*, update: :*])
    end

    policies do
      policy action_type([:create, :update, :destroy]) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        authorize_if(AllowedOnlyCheck)
      end
    end
  end

  # The rule of `Record`, on an attribute that a read does not select by default.
  defmodule NotSelectedByDefaultRecord do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)

      attribute(:allowed, :boolean,
        allow_nil?: false,
        public?: true,
        select_by_default?: false
      )
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        authorize_if(AllowedOnlyCheck)
      end
    end
  end

  defmodule DeniedOnlyCheck do
    @moduledoc false
    use Ash.Policy.Check

    def describe(_), do: "record is denied"

    def strict_check(_actor, _context, _opts), do: {:ok, :unknown}

    def check(_actor, records, _context, _opts) do
      Enum.reject(records, & &1.allowed)
    end
  end

  # The rule of `Record`, written as a check that must be false.
  defmodule ForbidIfRecord do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        forbid_if(DeniedOnlyCheck)
        authorize_if(always())
      end
    end
  end

  # Two filter checks that every record must meet, in one runtime policy.
  defmodule TwoFiltersRecord do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
      attribute(:shown, :boolean, allow_nil?: false, default: true, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        forbid_unless(expr(shown == true))
        authorize_if(expr(allowed == true))
      end
    end
  end

  # Two filter policies next to a policy that needs a runtime check.
  defmodule TwoFiltersAndRuntime do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
      attribute(:visible, :boolean, allow_nil?: false, public?: true)
      attribute(:published, :boolean, allow_nil?: false, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        authorize_if(expr(visible == true))
      end

      policy action_type(:read) do
        authorize_if(expr(published == true))
      end

      policy action_type(:read) do
        access_type(:runtime)
        authorize_if(AllowedOnlyCheck)
      end
    end
  end

  # The rule of `Record`, written with `authorize_unless`.
  defmodule AuthorizeUnlessRecord do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        authorize_unless(DeniedOnlyCheck)
      end
    end
  end

  defmodule NeverCheck do
    @moduledoc false
    use Ash.Policy.Check

    def describe(_), do: "never, decided against the records"

    def strict_check(_actor, _context, _opts), do: {:ok, :unknown}

    def check(_actor, _records, _context, _opts), do: []
  end

  # The rule of `Record`, as an expression a runtime policy leaves to the records.
  defmodule ExprUnlessRecord do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        authorize_if(NeverCheck)
        authorize_unless(expr(allowed == false))
      end
    end
  end

  # The rule of `ForbidIfRecord`, on update and destroy, which need a transaction.
  defmodule MnesiaRecord do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Mnesia,
      authorizers: [Ash.Policy.Authorizer]

    attributes do
      uuid_primary_key(:id)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
      attribute(:body, :string, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, :destroy, create: :*, update: [:body]])
    end

    policies do
      policy action_type([:read, :create]) do
        authorize_if(always())
      end

      policy action_type([:update, :destroy]) do
        access_type(:runtime)
        forbid_if(DeniedOnlyCheck)
        authorize_if(always())
      end
    end
  end

  # A grant to read a document, in the tenant it was written in.
  defmodule TenantGrant do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    multitenancy do
      strategy(:attribute)
      attribute(:org_id)
      global?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:org_id, :string, public?: true)
      attribute(:doc_id, :uuid, public?: true)
      attribute(:user_id, :string, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end
  end

  # Two filter checks, either of which allows a record, in one runtime policy. One of them
  # looks at related records of the tenant.
  defmodule TenantDoc do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    multitenancy do
      strategy(:attribute)
      attribute(:org_id)
      global?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:org_id, :string, public?: true)
      attribute(:owner_id, :string, public?: true)
    end

    relationships do
      has_many(:grants, TenantGrant, destination_attribute: :doc_id, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])

      read :all_tenants do
        multitenancy(:bypass)
      end
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        authorize_if(expr(owner_id == ^actor(:id)))
        authorize_if(expr(exists(grants, user_id == ^actor(:id))))
      end
    end
  end

  # The same policy shape on a temporal resource.
  defmodule VersionedDoc do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    temporal do
      strategy(:context)
      attribute(:valid_at)
    end

    attributes do
      attribute(:id, :integer, primary_key?: true, allow_nil?: false, public?: true)
      attribute(:body, :string, public?: true)
      attribute(:owner_id, :string, public?: true)
      attribute(:shown, :boolean, default: false, public?: true)

      attribute(:valid_at, Ash.Type.Range,
        allow_nil?: false,
        constraints: [
          inner_type: :datetime,
          inner_constraints: [precision: :second],
          lower: [inclusive?: true],
          upper: [inclusive?: false]
        ]
      )
    end

    actions do
      defaults([:read])

      create :create do
        primary?(true)
        accept([:id, :body, :owner_id, :shown])
      end

      update :update do
        primary?(true)
        accept([:body, :shown])
      end
    end

    policies do
      policy action_type([:create, :update]) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        authorize_if(expr(owner_id == ^actor(:id)))
        authorize_if(expr(shown == true))
      end
    end
  end

  defmodule Domain do
    @moduledoc false
    use Ash.Domain

    resources do
      resource(NotSelectedByDefaultRecord)
      resource(TenantGrant)
      resource(TenantDoc)
      resource(VersionedDoc)
      resource(Record)
      resource(ForbidIfRecord)
      resource(TwoFiltersRecord)
      resource(TwoFiltersAndRuntime)
      resource(AuthorizeUnlessRecord)
      resource(ExprUnlessRecord)
      resource(MnesiaRecord)
    end
  end

  test "a runtime read check filters every denied record, not just the first" do
    allowed =
      Record |> Ash.Changeset.for_create(:create, %{allowed: true}) |> Ash.create!()

    for _ <- 1..3 do
      Record |> Ash.Changeset.for_create(:create, %{allowed: false}) |> Ash.create!()
    end

    assert {:ok, records} = Ash.read(Record, authorize?: true)
    assert Enum.map(records, & &1.id) == [allowed.id]
  end

  test "a runtime read check that must be false keeps the records it is false for" do
    allowed =
      ForbidIfRecord |> Ash.Changeset.for_create(:create, %{allowed: true}) |> Ash.create!()

    for _ <- 1..3 do
      ForbidIfRecord |> Ash.Changeset.for_create(:create, %{allowed: false}) |> Ash.create!()
    end

    assert {:ok, records} = Ash.read(ForbidIfRecord, authorize?: true)
    assert Enum.map(records, & &1.id) == [allowed.id]
  end

  test "a runtime policy with two filter checks applies both" do
    # A read that does not end grows without bound, so it is stopped early.
    Process.flag(:max_heap_size, %{size: 20_000_000, kill: true, error_logger: false})

    create = &(TwoFiltersRecord |> Ash.Changeset.for_create(:create, &1) |> Ash.create!())
    allowed = create.(%{allowed: true})
    create.(%{allowed: true, shown: false})
    create.(%{allowed: false})

    assert {:ok, records} = Ash.read(TwoFiltersRecord, authorize?: true)
    assert Enum.map(records, & &1.id) == [allowed.id]
  end

  @tag timeout: 10_000
  test "two filter policies next to a runtime check apply both filters and the check" do
    create = fn attrs ->
      TwoFiltersAndRuntime |> Ash.Changeset.for_create(:create, attrs) |> Ash.create!()
    end

    allowed = create.(%{allowed: true, visible: true, published: true})
    create.(%{allowed: false, visible: true, published: true})
    create.(%{allowed: true, visible: false, published: true})
    create.(%{allowed: true, visible: true, published: false})

    assert {:ok, records} = Ash.read(TwoFiltersAndRuntime, authorize?: true)
    assert Enum.map(records, & &1.id) == [allowed.id]
  end

  defp create_allowed_and_denied(resource) do
    allowed = resource |> Ash.Changeset.for_create(:create, %{allowed: true}) |> Ash.create!()
    denied = resource |> Ash.Changeset.for_create(:create, %{allowed: false}) |> Ash.create!()
    %{allowed: allowed, denied: denied}
  end

  test "authorize_unless a runtime check keeps the records it is false for" do
    %{allowed: allowed} = create_allowed_and_denied(AuthorizeUnlessRecord)

    assert {:ok, records} = Ash.read(AuthorizeUnlessRecord, authorize?: true)
    assert Enum.map(records, & &1.id) == [allowed.id]
  end

  test "authorize_unless an expression a runtime policy leaves to the records keeps the records it is false for" do
    %{allowed: allowed} = create_allowed_and_denied(ExprUnlessRecord)

    assert {:ok, records} = Ash.read(ExprUnlessRecord, authorize?: true)
    assert Enum.map(records, & &1.id) == [allowed.id]
  end

  for resource <- [Record, ForbidIfRecord] do
    test "#{inspect(resource)}: a runtime check is given the attributes the read did not select" do
      resource = unquote(resource)
      %{allowed: allowed} = create_allowed_and_denied(resource)

      assert {:ok, records} =
               resource |> Ash.Query.select([:id]) |> Ash.read(authorize?: true)

      assert Enum.map(records, & &1.id) == [allowed.id]
      assert [%Ash.NotLoaded{}] = Enum.map(records, & &1.allowed)
    end
  end

  test "a runtime check is given the attributes that are not selected by default" do
    %{allowed: allowed, denied: denied} = create_allowed_and_denied(NotSelectedByDefaultRecord)

    assert {:ok, records} = Ash.read(NotSelectedByDefaultRecord, authorize?: true)
    assert Enum.map(records, & &1.id) == [allowed.id]
    assert [%Ash.NotLoaded{}] = Enum.map(records, & &1.allowed)

    assert {:ok, records} =
             NotSelectedByDefaultRecord |> Ash.Query.select([:id]) |> Ash.read(authorize?: true)

    assert Enum.map(records, & &1.id) == [allowed.id]

    assert {:error, %Ash.Error.Invalid{errors: [%Ash.Error.Query.NotFound{}]}} =
             Ash.get(NotSelectedByDefaultRecord, denied.id, authorize?: true)
  end

  describe "a filter check that is decided against the records" do
    test "looks at the related records of the tenant of the read only" do
      doc = Ash.create!(TenantDoc, %{owner_id: "owner"}, tenant: "org_a", authorize?: false)

      Ash.create!(TenantGrant, %{doc_id: doc.id, user_id: "other"}, tenant: "org_b")

      assert [] = Ash.read!(TenantDoc, actor: %{id: "other"}, tenant: "org_a")

      Ash.create!(TenantGrant, %{doc_id: doc.id, user_id: "other"}, tenant: "org_a")

      assert [%{id: id}] = Ash.read!(TenantDoc, actor: %{id: "other"}, tenant: "org_a")
      assert id == doc.id
    end

    test "reads the records of every tenant for an action that bypasses multitenancy" do
      Ash.create!(TenantDoc, %{owner_id: "owner"}, tenant: "org_a", authorize?: false)
      Ash.create!(TenantDoc, %{owner_id: "owner"}, tenant: "org_b", authorize?: false)

      assert [_, _] =
               Ash.read!(TenantDoc, action: :all_tenants, actor: %{id: "owner"}, tenant: "org_a")
    end

    test "is decided on the version of the records that a read as of a point in time returns" do
      on_exit(fn -> Ash.DataLayer.Ets.stop(VersionedDoc) end)

      hidden_then_shown =
        Ash.create!(VersionedDoc, %{id: 1, body: "hidden", owner_id: "owner"},
          as_of: ~U[2020-06-01 00:00:00Z],
          authorize?: false
        )

      Ash.update!(hidden_then_shown, %{body: "shown", shown: true},
        as_of: ~U[2021-06-01 00:00:00Z],
        authorize?: false
      )

      shown_then_hidden =
        Ash.create!(VersionedDoc, %{id: 2, body: "shown", owner_id: "owner", shown: true},
          as_of: ~U[2020-06-01 00:00:00Z],
          authorize?: false
        )

      Ash.update!(shown_then_hidden, %{body: "hidden", shown: false},
        as_of: ~U[2021-06-01 00:00:00Z],
        authorize?: false
      )

      assert [%{id: 2, body: "shown"}] =
               VersionedDoc
               |> Ash.Query.as_of(~U[2020-09-01 00:00:00Z])
               |> Ash.read!(actor: %{id: "other"})

      assert [%{id: 1, body: "shown"}] = Ash.read!(VersionedDoc, actor: %{id: "other"})
    end
  end

  describe "update and destroy" do
    setup do
      capture_log(fn -> Ash.DataLayer.Mnesia.start(Domain, [MnesiaRecord]) end)

      on_exit(fn ->
        capture_log(fn ->
          :mnesia.stop()
          :mnesia.delete_schema([node()])
        end)
      end)

      create_allowed_and_denied(MnesiaRecord)
    end

    test "forbid_if a runtime check forbids updating the records it is true for", ctx do
      assert {:error, %Ash.Error.Forbidden{}} =
               Ash.update(ctx.denied, %{body: "changed"}, authorize?: true)

      assert {:ok, _} = Ash.update(ctx.allowed, %{body: "changed"}, authorize?: true)
    end

    test "forbid_if a runtime check forbids destroying the records it is true for", ctx do
      assert {:error, %Ash.Error.Forbidden{}} = Ash.destroy(ctx.denied, authorize?: true)
      assert :ok = Ash.destroy(ctx.allowed, authorize?: true)

      assert [ctx.denied.id] ==
               MnesiaRecord |> Ash.read!(authorize?: false) |> Enum.map(& &1.id)
    end
  end

  describe "an atomic bulk destroy" do
    # It does not read the records it destroys, so a read check that is decided against them
    # cannot run.
    setup do
      create_allowed_and_denied(Record)
    end

    test "is forbidden by a runtime read check, and destroys nothing" do
      for opts <- [[], [strategy: [:atomic]]] do
        assert %Ash.BulkResult{status: :error, errors: [%Ash.Error.Forbidden{}]} =
                 Ash.bulk_destroy(
                   Record,
                   :destroy,
                   %{},
                   [authorize?: true, return_errors?: true] ++ opts
                 )

        assert [_, _] = Ash.read!(Record, authorize?: false)
      end
    end

    test "control: an atomic bulk update is forbidden by it too" do
      assert %Ash.BulkResult{status: :error, errors: [%Ash.Error.Forbidden{}]} =
               Ash.bulk_update(Record, :update, %{allowed: true},
                 authorize?: true,
                 strategy: [:atomic],
                 return_errors?: true
               )
    end

    test "control: a bulk destroy on :stream destroys only the records the check allows", ctx do
      assert %Ash.BulkResult{status: :success} =
               Ash.bulk_destroy(Record, :destroy, %{}, authorize?: true, strategy: [:stream])

      assert [ctx.denied.id] == Record |> Ash.read!(authorize?: false) |> Enum.map(& &1.id)
    end
  end
end
