# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Actions.MultitenancyTest do
  use ExUnit.Case, async: true

  require Ash.Query

  alias Ash.Test.Domain, as: Domain

  defmodule PassingIfTenantIsNotNil do
    use Ash.Policy.SimpleCheck

    def describe(_), do: "pass if tenant is present"

    def match?(_actor, %{query: %{tenant: tenant}}, _) when not is_nil(tenant) do
      true
    end
  end

  defmodule User do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    multitenancy do
      strategy(:attribute)
      attribute(:org_id)
    end

    policies do
      policy action(:bypass_tenant_with_policy) do
        authorize_if PassingIfTenantIsNotNil
      end

      policy action(:bypass_all_tenant_with_policy) do
        authorize_if PassingIfTenantIsNotNil
      end

      policy action(:has_policies) do
        authorize_if relates_to_actor_via(:self)
      end

      policy always() do
        authorize_if always()
      end
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]

      read :has_policies

      read :allow_global do
        multitenancy(:allow_global)
      end

      read :bypass_tenant do
        multitenancy(:bypass)
      end

      read :bypass_tenant_with_policy do
        multitenancy(:bypass)
      end

      read :bypass_all_tenant_with_policy do
        multitenancy(:bypass_all)
      end

      read :bypass_all do
        multitenancy(:bypass_all)
      end

      create :create_bypass do
        multitenancy(:bypass)
      end

      create :create_allow_global do
        multitenancy(:allow_global)
      end

      destroy :destroy_bypass do
        multitenancy(:bypass)
      end

      destroy :destroy_allow_global do
        multitenancy(:allow_global)
      end

      update :update_bypass do
        multitenancy(:bypass)
      end

      update :update_allow_global do
        multitenancy(:allow_global)
      end
    end

    attributes do
      uuid_primary_key :id

      attribute :name, :string do
        public?(true)
      end

      attribute :org_id, :uuid do
        public?(true)
      end
    end

    calculations do
      calculate :name_lower, :string, expr(string_downcase(name)), public?: true

      calculate :name_lower_bypass, :string, expr(string_downcase(name)),
        public?: true,
        multitenancy: :bypass

      calculate :name_lower_allow_global, :string, expr(string_downcase(name)),
        public?: true,
        multitenancy: :allow_global

      calculate :cross_tenant_post_count,
                :integer,
                Ash.Actions.MultitenancyTest.CrossTenantPostCount,
                public?: true,
                multitenancy: :bypass
    end

    relationships do
      has_many :posts, Ash.Actions.MultitenancyTest.Post,
        destination_attribute: :author_id,
        public?: true

      has_many :comments, Ash.Actions.MultitenancyTest.Comment,
        destination_attribute: :commenter_id,
        public?: true

      has_one :self, __MODULE__, destination_attribute: :id, source_attribute: :id
    end
  end

  defmodule Like do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    multitenancy do
      strategy(:attribute)
      attribute(:org_id)
    end

    actions do
      default_accept :*
      defaults [:read, :create]
    end

    attributes do
      uuid_primary_key :id

      attribute :org_id, :uuid do
        public?(true)
      end
    end

    relationships do
      belongs_to :post, Post do
        public?(true)
      end
    end
  end

  defmodule Post do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key :id

      attribute :name, :string do
        public?(true)
      end

      attribute :org_id, :uuid do
        public?(true)
      end
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]
    end

    relationships do
      has_many :comments, Ash.Actions.MultitenancyTest.Comment,
        destination_attribute: :post_id,
        public?: true

      has_many :likes, Ash.Actions.MultitenancyTest.Like,
        destination_attribute: :post_id,
        public?: true

      belongs_to :author, User do
        public?(true)
      end
    end
  end

  defmodule Comment do
    @doc false

    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    multitenancy do
      strategy(:context)
      global?(false)
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]

      read :allow_global do
        multitenancy(:allow_global)
      end

      read :bypass_tenant do
        multitenancy(:bypass)
      end

      create :create_bypass do
        multitenancy(:bypass)
      end

      create :create_allow_global do
        multitenancy(:allow_global)
      end

      destroy :destroy_bypass do
        multitenancy(:bypass)
      end

      destroy :destroy_allow_global do
        multitenancy(:allow_global)
      end

      update :update_bypass do
        multitenancy(:bypass)
      end

      update :update_allow_global do
        multitenancy(:allow_global)
      end
    end

    attributes do
      uuid_primary_key :id

      attribute :name, :string do
        public?(true)
      end

      attribute :org_id, :uuid do
        public?(true)
      end
    end

    calculations do
      calculate :name_lower_bypass, :string, expr(string_downcase(name)),
        public?: true,
        multitenancy: :bypass
    end

    relationships do
      belongs_to :commenter, User do
        public?(true)
      end

      belongs_to :post, Post do
        public?(true)
      end
    end
  end

  defmodule Tenant do
    @doc false

    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]
    end

    attributes do
      integer_primary_key :id, writable?: true
    end

    defimpl Ash.ToTenant do
      def to_tenant(tenant, _resource), do: tenant.id
    end
  end

  defmodule CrossTenantPostCount do
    use Ash.Resource.Calculation

    def load(_, _, _) do
      [:posts]
    end

    def calculate(records, _, _) do
      Enum.map(records, fn record ->
        length(record.posts || [])
      end)
    end
  end

  defmodule OtherThingName do
    use Ash.Resource.Calculation

    def load(_, _, _) do
      [other_thing: [:name]]
    end

    def calculate(records, _, _) do
      Enum.map(records, &(&1.other_thing && &1.other_thing.name))
    end
  end

  defmodule OtherThingNameReversed do
    use Ash.Resource.Calculation

    def calculate(records, _, _) do
      # Normally you would just load :other_thing in the load callback
      # This simulates cases where you're conditionally loading based on
      # runtime conditions so you do it manually in the calculation
      records
      |> Ash.load!(:other_thing_name)
      |> Enum.map(&(&1.other_thing_name && String.reverse(&1.other_thing_name)))
    end
  end

  defmodule MultitenantThing do
    @doc false

    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    multitenancy do
      strategy(:attribute)
      attribute(:tenant_id)
      parse_attribute {MultitenantThing, :parse_tenant, []}
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]
    end

    attributes do
      uuid_primary_key :id

      attribute :tenant_id, :string do
        public?(true)
      end

      attribute :name, :string do
        public?(true)
      end
    end

    relationships do
      belongs_to :other_thing, MultitenantThing, public?: true
    end

    calculations do
      calculate :other_thing_name, :string, OtherThingName, public?: true
      calculate :other_thing_name_reversed, :string, OtherThingNameReversed, public?: true
    end

    def parse_tenant(id), do: "tenant_#{id}"
  end

  defmodule ManualBulkCreate do
    use Ash.Resource.ManualCreate

    def create(changeset, _opts, _context) do
      Ash.DataLayer.create(changeset.resource, changeset)
    end

    def bulk_create(changesets, _opts, _context) do
      Enum.map(changesets, fn changeset ->
        {:ok, record} = Ash.DataLayer.create(changeset.resource, changeset)

        {:ok,
         Ash.Resource.put_metadata(
           record,
           :bulk_create_index,
           changeset.context.bulk_create.index
         )}
      end)
    end
  end

  defmodule ManualPost do
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    multitenancy do
      strategy(:attribute)
      attribute(:org_id)
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]

      create :manual_create do
        manual fn changeset, _ ->
          Ash.DataLayer.create(changeset.resource, changeset)
        end
      end

      create :manual_create_with_notifications do
        manual fn changeset, _ ->
          with {:ok, record} <- Ash.DataLayer.create(changeset.resource, changeset) do
            {:ok, record, %{notifications: []}}
          end
        end
      end

      create :manual_bulk_create do
        manual ManualBulkCreate
      end

      create :create_with_result_and_notifications do
        change before_action(fn changeset, _ ->
                 {:ok, record} = Ash.DataLayer.create(changeset.resource, changeset)
                 Ash.Changeset.set_result(changeset, {:ok, record, %{notifications: []}})
               end)
      end

      update :manual_update do
        require_atomic? false

        manual fn changeset, _ ->
          Ash.DataLayer.update(changeset.resource, changeset)
        end
      end

      update :manual_update_with_result do
        require_atomic? false

        change before_action(fn changeset, _ ->
                 {:ok, record} = Ash.DataLayer.update(changeset.resource, changeset)
                 Ash.Changeset.set_result(changeset, {:ok, record})
               end)

        manual fn _changeset, _ ->
          raise "unreachable: the result was set in a before_action hook"
        end
      end

      update :update_with_result_and_notifications do
        require_atomic? false

        change before_action(fn changeset, _ ->
                 {:ok, record} = Ash.DataLayer.update(changeset.resource, changeset)
                 Ash.Changeset.set_result(changeset, {:ok, record, %{notifications: []}})
               end)
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
      attribute :org_id, :uuid, public?: true
    end
  end

  describe "ToTenant and parse_attribute are applied in the correct order" do
    setup do
      tenant1 =
        Tenant
        |> Ash.Changeset.for_create(:create, %{id: 1})
        |> Ash.create!()

      tenant2 =
        Tenant
        |> Ash.Changeset.for_create(:create, %{id: 2})
        |> Ash.create!()

      %{tenant1: tenant1, tenant2: tenant2}
    end

    test "with tenant on changeset and query", %{tenant1: tenant1, tenant2: tenant2} do
      thing =
        MultitenantThing
        |> Ash.Changeset.for_create(:create, %{name: "foo"}, tenant: tenant1)
        |> Ash.create!()

      thing
      |> Ash.Changeset.for_update(:update, %{name: "bar"}, tenant: tenant1)
      |> Ash.update!()

      assert [%{tenant_id: "tenant_1", name: "bar"}] =
               MultitenantThing
               |> Ash.Query.set_tenant(tenant1)
               |> Ash.read!()

      assert MultitenantThing |> Ash.Query.set_tenant(tenant2) |> Ash.read!() == []
    end

    test "with tenant in options", %{tenant1: tenant1, tenant2: tenant2} do
      thing =
        MultitenantThing
        |> Ash.Changeset.for_create(:create, %{name: "foo"})
        |> Ash.create!(tenant: tenant1)

      thing
      |> Ash.Changeset.for_update(:update, %{name: "bar"})
      |> Ash.update!(tenant: tenant1)

      assert [%{tenant_id: "tenant_1", name: "bar"}] =
               MultitenantThing
               |> Ash.read!(tenant: tenant1)

      assert MultitenantThing |> Ash.read!(tenant: tenant2) == []
    end
  end

  describe "attribute multitenancy" do
    setup do
      %{tenant1: Ash.UUID.generate(), tenant2: Ash.UUID.generate()}
    end

    test "a simple write works when a tenant is specified", %{tenant1: tenant1} do
      User
      |> Ash.Changeset.for_create(:create, %{}, tenant: tenant1)
      |> Ash.create!()
    end

    test "an error is produced when a tenant is not specified" do
      assert_raise Ash.Error.Invalid, ~r/require a tenant to be specified/, fn ->
        User
        |> Ash.Changeset.for_create(:create, %{})
        |> Ash.create!()
      end
    end

    test "a record written to one tenant cannot be read from another", %{
      tenant1: tenant1,
      tenant2: tenant2
    } do
      User
      |> Ash.Changeset.for_create(:create, %{}, tenant: tenant1)
      |> Ash.create!()

      assert User |> Ash.Query.set_tenant(tenant2) |> Ash.read!() == []
    end

    test "prior filters are not affected by the addition of a multitenancy attribute", %{
      tenant1: tenant1
    } do
      user1 =
        User
        |> Ash.Changeset.for_create(:create, %{}, tenant: tenant1)
        |> Ash.create!()

      User
      |> Ash.Query.for_read(:has_policies, %{}, actor: user1, tenant: tenant1)
      |> Ash.read!()
    end

    test ":bypass and :bypass_all does not alter the initial query", %{tenant1: tenant1} do
      User
      |> Ash.Query.for_read(:bypass_tenant_with_policy, %{}, tenant: tenant1)
      |> Ash.read!()

      User
      |> Ash.Query.for_read(:bypass_all_tenant_with_policy, %{}, tenant: tenant1)
      |> Ash.read!()
    end

    test "supports :allow_global multitenancy on the read action", %{
      tenant1: tenant1,
      tenant2: tenant2
    } do
      user1 =
        User
        |> Ash.Changeset.for_create(:create, %{}, tenant: tenant1)
        |> Ash.create!()

      user2 =
        User
        |> Ash.Changeset.for_create(:create, %{}, tenant: tenant2)
        |> Ash.create!()

      assert [fetched_user1, fetched_user2] =
               User
               |> Ash.Query.for_read(:allow_global)
               |> Ash.read!()

      assert Enum.sort([fetched_user1.id, fetched_user2.id]) == Enum.sort([user1.id, user2.id])

      assert [fetched_user1] =
               User
               |> Ash.Query.for_read(:allow_global)
               |> Ash.Query.set_tenant(tenant1)
               |> Ash.read!()

      assert fetched_user1.id == user1.id
    end

    test "supports :bypass multitenancy on the read action", %{
      tenant1: tenant1,
      tenant2: tenant2
    } do
      user1 =
        User
        |> Ash.Changeset.for_create(:create, %{}, tenant: tenant1)
        |> Ash.create!()

      user2 =
        User
        |> Ash.Changeset.for_create(:create, %{}, tenant: tenant2)
        |> Ash.create!()

      assert [fetched_user1, fetched_user2] =
               User
               |> Ash.Query.for_read(:bypass_tenant)
               |> Ash.Query.set_tenant(tenant1)
               |> Ash.read!()

      assert Enum.sort([fetched_user1.id, fetched_user2.id]) == Enum.sort([user1.id, user2.id])
    end

    test "a record written to one tenant cannot be read from another with aggregate queries", %{
      tenant1: tenant1,
      tenant2: tenant2
    } do
      User
      |> Ash.Changeset.new()
      |> Ash.Changeset.set_tenant(tenant1)
      |> Ash.create!()

      assert User |> Ash.Query.set_tenant(tenant2) |> Ash.list!(:name) == []
    end

    test "a record can be updated in a tenant", %{tenant1: tenant1, tenant2: tenant2} do
      User
      |> Ash.Changeset.for_create(:create, %{}, tenant: tenant1)
      |> Ash.create!()
      |> Ash.Changeset.for_update(:update, %{}, tenant: tenant1)
      |> Ash.update!()

      assert User |> Ash.Query.set_tenant(tenant2) |> Ash.read!() == []
    end

    test "updates require a tenant as well", %{tenant1: tenant1} do
      assert_raise Ash.Error.Invalid, ~r/require a tenant to be specified/, fn ->
        User
        |> Ash.Changeset.for_create(:create, %{}, tenant: tenant1)
        |> Ash.create!()
        |> Map.update!(:__metadata__, &Map.delete(&1, :tenant))
        |> Ash.Changeset.for_update(:update, %{})
        |> Ash.update!()
      end
    end

    test "a record for a different tenant cant be updated from the other one", %{
      tenant1: tenant1,
      tenant2: tenant2
    } do
      assert_raise Ash.Error.Invalid, ~r/Attempted to update stale record/, fn ->
        User
        |> Ash.Changeset.for_create(:create, %{}, tenant: tenant1)
        |> Ash.create!()
        |> Ash.Changeset.for_update(:update, %{name: "new name"}, tenant: tenant2)
        |> Ash.update!()
      end
    end

    test "a record can be destroyed in a tenant", %{tenant1: tenant1} do
      User
      |> Ash.Changeset.for_create(:create, %{}, tenant: tenant1)
      |> Ash.create!()
      |> Ash.Changeset.for_update(:update, %{}, tenant: tenant1)
      |> Ash.destroy!()
    end

    test "tenant is set on data in calculations", %{tenant1: tenant1} do
      thing1 =
        MultitenantThing
        |> Ash.Changeset.for_create(:create, %{name: "foo"}, tenant: tenant1)
        |> Ash.create!()

      thing2 =
        MultitenantThing
        |> Ash.Changeset.for_create(:create, %{name: "bar", other_thing_id: thing1.id},
          tenant: tenant1
        )
        |> Ash.create!()

      thing2 =
        thing2
        |> Ash.Changeset.for_update(:update, %{name: "bar updated"})
        |> Ash.update!()

      %{other_thing_name_reversed: "oof"} = Ash.load!(thing2, :other_thing_name_reversed)

      %{other_thing_name_reversed: "oof"} =
        MultitenantThing
        |> Ash.get!(thing2.id, tenant: tenant1, load: :other_thing_name_reversed)
    end

    test "supports :bypass_all multitenancy on a read action", %{tenant1: tenant1} do
      user =
        User
        |> Ash.Changeset.for_create(:create, %{}, tenant: tenant1)
        |> Ash.create!()

      post =
        Post
        |> Ash.Changeset.for_create(:create, %{author_id: user.id}, tenant: tenant1)
        |> Ash.create!()

      like =
        Like
        |> Ash.Changeset.for_create(:create, %{post_id: post.id}, tenant: tenant1)
        |> Ash.create!()

      [%{posts: [%{likes: [%{id: like_id}]}]}] =
        User
        |> Ash.Query.for_read(:bypass_all, %{})
        |> Ash.Query.load(posts: :likes)
        |> Ash.read!()

      assert like_id == like.id
    end
  end

  describe "changesets without a tenant" do
    setup do
      user =
        User
        |> Ash.Changeset.for_create(:create, %{}, tenant: Ash.UUID.generate())
        |> Ash.create!()
        |> Map.update!(:__metadata__, &Map.delete(&1, :tenant))

      %{user: user}
    end

    test "a create returns a TenantRequired error" do
      assert {:error, %Ash.Error.Invalid{errors: [%Ash.Error.Invalid.TenantRequired{} = error]}} =
               User
               |> Ash.Changeset.for_create(:create, %{})
               |> Ash.create()

      assert error.resource == User
    end

    test "an update returns a TenantRequired error", %{user: user} do
      assert {:error, %Ash.Error.Invalid{errors: [%Ash.Error.Invalid.TenantRequired{} = error]}} =
               user
               |> Ash.Changeset.for_update(:update, %{})
               |> Ash.update()

      assert error.resource == User
    end

    test "a destroy returns a TenantRequired error", %{user: user} do
      assert {:error, %Ash.Error.Invalid{errors: [%Ash.Error.Invalid.TenantRequired{} = error]}} =
               user
               |> Ash.Changeset.for_destroy(:destroy)
               |> Ash.destroy()

      assert error.resource == User
    end
  end

  describe "Ash.Query.apply_to/3" do
    test "sorts and loads in the tenant it is given" do
      other_b = Ash.create!(MultitenantThing, %{name: "b"}, tenant: "1")
      other_a = Ash.create!(MultitenantThing, %{name: "a"}, tenant: "1")

      # records that do not carry the tenant they were read in
      things =
        for other <- [other_b, other_a] do
          MultitenantThing
          |> Ash.create!(%{other_thing_id: other.id}, tenant: "1")
          |> Map.put(:__metadata__, %{})
        end

      assert {:ok, sorted} =
               MultitenantThing
               |> Ash.Query.sort(:other_thing_name)
               |> Ash.Query.load(:other_thing)
               |> Ash.Query.apply_to(things, tenant: "1")

      assert Enum.map(sorted, & &1.other_thing.id) == [other_a.id, other_b.id]
    end
  end

  describe "contextual multitenancy" do
    setup do
      %{tenant1: Ash.UUID.generate(), tenant2: Ash.UUID.generate()}
    end

    test "a simple write works when a tenant is specified", %{tenant1: tenant1} do
      Comment
      |> Ash.Changeset.for_create(:create, %{}, tenant: tenant1)
      |> Ash.create!()
    end

    test "a record written to one tenant cannot be read from another", %{
      tenant1: tenant1,
      tenant2: tenant2
    } do
      Comment
      |> Ash.Changeset.for_create(:create, %{}, tenant: tenant1)
      |> Ash.create!()

      assert Comment |> Ash.Query.set_tenant(tenant2) |> Ash.read!() == []
    end

    test "a record can be updated in a tenant", %{tenant1: tenant1, tenant2: tenant2} do
      Comment
      |> Ash.Changeset.for_create(:create, %{}, tenant: tenant1)
      |> Ash.Changeset.set_tenant(tenant1)
      |> Ash.create!()
      |> Ash.Changeset.for_update(:update, %{}, tenant: tenant1)
      |> Ash.update!()

      assert Comment |> Ash.Query.set_tenant(tenant2) |> Ash.read!() == []
    end

    test "a filtered update that changes nothing reads the record from its tenant", %{
      tenant1: tenant1
    } do
      comment =
        Comment
        |> Ash.Changeset.for_create(:create, %{name: "fred"}, tenant: tenant1)
        |> Ash.create!()

      assert {:ok, %{name: "fred"}} =
               comment
               |> Ash.Changeset.for_update(:update, %{}, tenant: tenant1)
               |> Ash.Changeset.filter(name: "fred")
               |> Ash.update()

      assert {:error, %Ash.Error.Invalid{errors: [%Ash.Error.Changes.StaleRecord{}]}} =
               comment
               |> Ash.Changeset.for_update(:update, %{}, tenant: tenant1)
               |> Ash.Changeset.filter(name: "george")
               |> Ash.update()
    end

    test "a record can be destroyed in a tenant", %{tenant1: tenant1} do
      Comment
      |> Ash.Changeset.for_create(:create, %{}, tenant: tenant1)
      |> Ash.create!()
      |> Ash.Changeset.for_update(:update, %{}, tenant: tenant1)
      |> Ash.destroy!()
    end

    test "a record cannot be read without tenant specified", %{
      tenant1: tenant1
    } do
      Comment
      |> Ash.Changeset.for_create(:create, %{}, tenant: tenant1)
      |> Ash.create!()

      result = Comment |> Ash.read()
      assert {:error, %Ash.Error.Invalid{errors: [%Ash.Error.Invalid.TenantRequired{}]}} = result
    end

    test "an aggregate can be used with a tenant specified", %{
      tenant1: tenant1
    } do
      assert 0 = Ash.count!(Comment, tenant: tenant1)
    end

    test "an aggregate can be used with a scope that provides a tenant", %{
      tenant1: tenant1
    } do
      scope = %{tenant: tenant1}
      assert 0 = Ash.count!(Comment, scope: scope)
    end

    test "an aggregate cannot be used without tenant specified", %{
      tenant1: tenant1
    } do
      Comment
      |> Ash.Changeset.new()
      |> Ash.Changeset.set_tenant(tenant1)
      |> Ash.create!()

      result = User |> Ash.count()
      assert {:error, %Ash.Error.Invalid{errors: [%Ash.Error.Invalid.TenantRequired{}]}} = result
    end

    test "supports :allow_global multitenancy on the read action", %{
      tenant1: tenant1,
      tenant2: tenant2
    } do
      comment1 =
        Comment
        |> Ash.Changeset.for_create(:create, %{}, tenant: tenant1)
        |> Ash.create!()

      _comment2 =
        Comment
        |> Ash.Changeset.for_create(:create, %{}, tenant: tenant2)
        |> Ash.create!()

      # We can't actually read all the posts because the ETS data layer
      # can't query across contextual tenants, but the read action
      # doesn't raise Ash.Error.Invalid.TenantRequired
      Comment
      |> Ash.Query.for_read(:allow_global)
      |> Ash.read!()

      assert [fetched_comment1] =
               Comment
               |> Ash.Query.for_read(:allow_global)
               |> Ash.Query.set_tenant(tenant1)
               |> Ash.read!()

      assert fetched_comment1.id == comment1.id
    end

    test "supports :bypass multitenancy on the read action" do
      # We can't actually read all the posts because the ETS data layer
      # can't query across contextual tenants, but the read action
      # doesn't raise Ash.Error.Invalid.TenantRequired
      Comment
      |> Ash.Query.for_read(:bypass_tenant)
      |> Ash.read!()
    end
  end

  describe "tenant_from_attribute option" do
    defmodule TenantFromAttributeThing do
      @moduledoc false
      use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

      ets do
        private?(true)
      end

      multitenancy do
        strategy(:attribute)
        attribute(:tenant_id)
        parse_attribute {__MODULE__, :parse_tenant, []}
        tenant_from_attribute({__MODULE__, :format_tenant, []})
      end

      actions do
        default_accept :*
        defaults [:read, :destroy, create: :*, update: :*]
      end

      attributes do
        uuid_primary_key :id

        attribute :tenant_id, :integer do
          public?(true)
        end

        attribute :name, :string do
          public?(true)
        end
      end

      def parse_tenant("org_" <> id), do: String.to_integer(id)
      def parse_tenant(id) when is_integer(id), do: id

      def format_tenant(id) when is_integer(id), do: "org_#{id}"
    end

    test "tenant_from_attribute option can be configured" do
      assert {TenantFromAttributeThing, :format_tenant, []} ==
               Ash.Resource.Info.multitenancy_tenant_from_attribute(TenantFromAttributeThing)
    end

    test "default is identity function when not specified" do
      assert {Ash.Resource.Dsl, :identity, []} ==
               Ash.Resource.Info.multitenancy_tenant_from_attribute(User)
    end

    test "round-trip conversion works with parse_attribute and tenant_from_attribute" do
      tenant = "org_42"

      {m1, f1, a1} = Ash.Resource.Info.multitenancy_parse_attribute(TenantFromAttributeThing)
      attribute_value = apply(m1, f1, [tenant | a1])
      assert attribute_value == 42

      {m2, f2, a2} =
        Ash.Resource.Info.multitenancy_tenant_from_attribute(TenantFromAttributeThing)

      tenant_result = apply(m2, f2, [attribute_value | a2])
      assert tenant_result == tenant
    end

    test "works with create and read operations" do
      tenant = "org_123"

      thing =
        TenantFromAttributeThing
        |> Ash.Changeset.for_create(:create, %{name: "test"}, tenant: tenant)
        |> Ash.create!()

      assert thing.tenant_id == 123

      results =
        TenantFromAttributeThing
        |> Ash.Query.set_tenant(tenant)
        |> Ash.read!()

      assert [%{tenant_id: 123, name: "test"}] = results

      {m, f, a} =
        Ash.Resource.Info.multitenancy_tenant_from_attribute(TenantFromAttributeThing)

      converted_tenant = apply(m, f, [thing.tenant_id | a])
      assert converted_tenant == tenant
    end
  end

  describe "destroy multitenancy bypass" do
    setup do
      %{tenant1: Ash.UUID.generate(), tenant2: Ash.UUID.generate()}
    end

    test "destroy with :bypass multitenancy can delete records without tenant", %{
      tenant1: tenant1,
      tenant2: tenant2
    } do
      user1 =
        User
        |> Ash.Changeset.for_create(:create, %{name: "User1"}, tenant: tenant1)
        |> Ash.create!()

      _user2 =
        User
        |> Ash.Changeset.for_create(:create, %{name: "User2"}, tenant: tenant2)
        |> Ash.create!()

      assert length(User |> Ash.Query.set_tenant(tenant1) |> Ash.read!()) == 1
      assert length(User |> Ash.Query.set_tenant(tenant2) |> Ash.read!()) == 1

      user1
      |> Ash.Changeset.for_destroy(:destroy_bypass)
      |> Ash.destroy!()

      assert Enum.empty?(User |> Ash.Query.set_tenant(tenant1) |> Ash.read!())
      assert length(User |> Ash.Query.set_tenant(tenant2) |> Ash.read!()) == 1
    end

    test "destroy with :bypass multitenancy ignores tenant even if set", %{
      tenant1: tenant1,
      tenant2: tenant2
    } do
      user =
        User
        |> Ash.Changeset.for_create(:create, %{name: "Test"}, tenant: tenant1)
        |> Ash.create!()

      assert length(User |> Ash.Query.set_tenant(tenant1) |> Ash.read!()) == 1

      user
      |> Ash.Changeset.for_destroy(:destroy_bypass, %{}, tenant: tenant2)
      |> Ash.destroy!()

      assert Enum.empty?(User |> Ash.Query.set_tenant(tenant1) |> Ash.read!())
    end

    test "destroy with :allow_global works with tenant", %{tenant1: tenant1} do
      user =
        User
        |> Ash.Changeset.for_create(:create, %{name: "Test"}, tenant: tenant1)
        |> Ash.create!()

      assert length(User |> Ash.Query.set_tenant(tenant1) |> Ash.read!()) == 1

      user
      |> Ash.Changeset.for_destroy(:destroy_allow_global, %{}, tenant: tenant1)
      |> Ash.destroy!()

      assert Enum.empty?(User |> Ash.Query.set_tenant(tenant1) |> Ash.read!())
    end

    test "destroy with :allow_global works without tenant (uses record metadata)", %{
      tenant1: tenant1
    } do
      user =
        User
        |> Ash.Changeset.for_create(:create, %{name: "Test"}, tenant: tenant1)
        |> Ash.create!()

      assert length(User |> Ash.Query.set_tenant(tenant1) |> Ash.read!()) == 1

      user
      |> Ash.Changeset.for_destroy(:destroy_allow_global)
      |> Ash.destroy!()

      assert Enum.empty?(User |> Ash.Query.set_tenant(tenant1) |> Ash.read!())
    end

    test "destroy with :enforce (default) requires tenant", %{tenant1: tenant1} do
      user =
        User
        |> Ash.Changeset.for_create(:create, %{name: "Test"}, tenant: tenant1)
        |> Ash.create!()

      assert length(User |> Ash.Query.set_tenant(tenant1) |> Ash.read!()) == 1

      assert_raise Ash.Error.Invalid, ~r/require a tenant to be specified/, fn ->
        user
        |> Map.update!(:__metadata__, &Map.delete(&1, :tenant))
        |> Ash.Changeset.for_destroy(:destroy)
        |> Ash.destroy!()
      end
    end

    test "destroy with :bypass works for context multitenancy strategy", %{
      tenant1: tenant1
    } do
      comment =
        Comment
        |> Ash.Changeset.for_create(:create, %{}, tenant: tenant1)
        |> Ash.create!()

      assert length(Comment |> Ash.Query.set_tenant(tenant1) |> Ash.read!()) == 1

      comment
      |> Ash.Changeset.for_destroy(:destroy_bypass)
      |> Ash.destroy!()

      assert Enum.empty?(Comment |> Ash.Query.set_tenant(tenant1) |> Ash.read!())
    end

    test "destroy with :allow_global works for context multitenancy", %{tenant1: tenant1} do
      comment =
        Comment
        |> Ash.Changeset.for_create(:create, %{}, tenant: tenant1)
        |> Ash.create!()

      assert length(Comment |> Ash.Query.set_tenant(tenant1) |> Ash.read!()) == 1

      comment
      |> Ash.Changeset.for_destroy(:destroy_allow_global, %{}, tenant: tenant1)
      |> Ash.destroy!()

      assert Enum.empty?(Comment |> Ash.Query.set_tenant(tenant1) |> Ash.read!())
    end

    test "destroy with :bypass on attribute strategy deletes from any tenant", %{
      tenant1: tenant1,
      tenant2: tenant2
    } do
      _user1 =
        User
        |> Ash.Changeset.for_create(:create, %{name: "T1 User"}, tenant: tenant1)
        |> Ash.create!()

      user2 =
        User
        |> Ash.Changeset.for_create(:create, %{name: "T2 User"}, tenant: tenant2)
        |> Ash.create!()

      assert 1 ==
               User
               |> Ash.Query.for_read(:bypass_tenant)
               |> Ash.Query.filter(org_id == ^tenant1)
               |> Ash.read!()
               |> length()

      assert 1 ==
               User
               |> Ash.Query.for_read(:bypass_tenant)
               |> Ash.Query.filter(org_id == ^tenant2)
               |> Ash.read!()
               |> length()

      user2
      |> Ash.Changeset.for_destroy(:destroy_bypass, %{}, tenant: tenant1)
      |> Ash.destroy!()

      assert 1 ==
               User
               |> Ash.Query.for_read(:bypass_tenant)
               |> Ash.Query.filter(org_id == ^tenant1)
               |> Ash.read!()
               |> length()

      assert 0 ==
               User
               |> Ash.Query.for_read(:bypass_tenant)
               |> Ash.Query.filter(org_id == ^tenant2)
               |> Ash.read!()
               |> length()
    end
  end

  describe "update multitenancy bypass" do
    setup do
      %{tenant1: Ash.UUID.generate(), tenant2: Ash.UUID.generate()}
    end

    test "update with :bypass multitenancy can update records without tenant", %{
      tenant1: tenant1,
      tenant2: tenant2
    } do
      user1 =
        User
        |> Ash.Changeset.for_create(:create, %{name: "User1"}, tenant: tenant1)
        |> Ash.create!()

      _user2 =
        User
        |> Ash.Changeset.for_create(:create, %{name: "User2"}, tenant: tenant2)
        |> Ash.create!()

      assert length(User |> Ash.Query.set_tenant(tenant1) |> Ash.read!()) == 1
      assert length(User |> Ash.Query.set_tenant(tenant2) |> Ash.read!()) == 1

      updated =
        user1
        |> Ash.Changeset.for_update(:update_bypass, %{name: "Updated User1"})
        |> Ash.update!()

      assert updated.name == "Updated User1"
      assert [fetched] = User |> Ash.Query.set_tenant(tenant1) |> Ash.read!()
      assert fetched.name == "Updated User1"
    end

    test "update with :bypass multitenancy ignores tenant even if set", %{
      tenant1: tenant1,
      tenant2: tenant2
    } do
      user =
        User
        |> Ash.Changeset.for_create(:create, %{name: "Test"}, tenant: tenant1)
        |> Ash.create!()

      assert length(User |> Ash.Query.set_tenant(tenant1) |> Ash.read!()) == 1

      updated =
        user
        |> Ash.Changeset.for_update(:update_bypass, %{name: "Updated"}, tenant: tenant2)
        |> Ash.update!()

      assert updated.name == "Updated"
      assert [fetched] = User |> Ash.Query.set_tenant(tenant1) |> Ash.read!()
      assert fetched.name == "Updated"
    end

    test "update with :allow_global works with tenant", %{tenant1: tenant1} do
      user =
        User
        |> Ash.Changeset.for_create(:create, %{name: "Test"}, tenant: tenant1)
        |> Ash.create!()

      assert length(User |> Ash.Query.set_tenant(tenant1) |> Ash.read!()) == 1

      updated =
        user
        |> Ash.Changeset.for_update(:update_allow_global, %{name: "Updated"}, tenant: tenant1)
        |> Ash.update!()

      assert updated.name == "Updated"
    end

    test "update with :allow_global works without tenant (uses record metadata)", %{
      tenant1: tenant1
    } do
      user =
        User
        |> Ash.Changeset.for_create(:create, %{name: "Test"}, tenant: tenant1)
        |> Ash.create!()

      assert length(User |> Ash.Query.set_tenant(tenant1) |> Ash.read!()) == 1

      updated =
        user
        |> Ash.Changeset.for_update(:update_allow_global, %{name: "Updated"})
        |> Ash.update!()

      assert updated.name == "Updated"
    end

    test "update with :enforce (default) requires tenant", %{tenant1: tenant1} do
      user =
        User
        |> Ash.Changeset.for_create(:create, %{name: "Test"}, tenant: tenant1)
        |> Ash.create!()

      assert length(User |> Ash.Query.set_tenant(tenant1) |> Ash.read!()) == 1

      assert_raise Ash.Error.Invalid, ~r/require a tenant to be specified/, fn ->
        user
        |> Map.update!(:__metadata__, &Map.delete(&1, :tenant))
        |> Ash.Changeset.for_update(:update, %{name: "Updated"})
        |> Ash.update!()
      end
    end

    test "update with :bypass works for context multitenancy strategy", %{
      tenant1: tenant1
    } do
      comment =
        Comment
        |> Ash.Changeset.for_create(:create, %{name: "Original"}, tenant: tenant1)
        |> Ash.create!()

      assert length(Comment |> Ash.Query.set_tenant(tenant1) |> Ash.read!()) == 1

      updated =
        comment
        |> Ash.Changeset.for_update(:update_bypass, %{name: "Updated"})
        |> Ash.update!()

      assert updated.name == "Updated"
    end

    test "update with :allow_global works for context multitenancy", %{tenant1: tenant1} do
      comment =
        Comment
        |> Ash.Changeset.for_create(:create, %{name: "Original"}, tenant: tenant1)
        |> Ash.create!()

      assert length(Comment |> Ash.Query.set_tenant(tenant1) |> Ash.read!()) == 1

      updated =
        comment
        |> Ash.Changeset.for_update(:update_allow_global, %{name: "Updated"}, tenant: tenant1)
        |> Ash.update!()

      assert updated.name == "Updated"
    end

    test "update with :bypass on attribute strategy updates from any tenant", %{
      tenant1: tenant1,
      tenant2: tenant2
    } do
      _user1 =
        User
        |> Ash.Changeset.for_create(:create, %{name: "T1 User"}, tenant: tenant1)
        |> Ash.create!()

      user2 =
        User
        |> Ash.Changeset.for_create(:create, %{name: "T2 User"}, tenant: tenant2)
        |> Ash.create!()

      assert 1 ==
               User
               |> Ash.Query.for_read(:bypass_tenant)
               |> Ash.Query.filter(org_id == ^tenant1)
               |> Ash.read!()
               |> length()

      assert 1 ==
               User
               |> Ash.Query.for_read(:bypass_tenant)
               |> Ash.Query.filter(org_id == ^tenant2)
               |> Ash.read!()
               |> length()

      updated =
        user2
        |> Ash.Changeset.for_update(:update_bypass, %{name: "Updated T2 User"}, tenant: tenant1)
        |> Ash.update!()

      assert updated.name == "Updated T2 User"

      assert [fetched] =
               User
               |> Ash.Query.for_read(:bypass_tenant)
               |> Ash.Query.filter(org_id == ^tenant2)
               |> Ash.read!()

      assert fetched.name == "Updated T2 User"
    end
  end

  describe "create multitenancy bypass" do
    setup do
      %{tenant1: Ash.UUID.generate(), tenant2: Ash.UUID.generate()}
    end

    test "create with :bypass multitenancy can create records without tenant" do
      user =
        User
        |> Ash.Changeset.for_create(:create_bypass, %{name: "Test"})
        |> Ash.create!()

      assert user.name == "Test"
      assert is_nil(user.org_id)
    end

    test "create with :bypass multitenancy ignores tenant even if set", %{
      tenant1: tenant1,
      tenant2: tenant2
    } do
      user =
        User
        |> Ash.Changeset.for_create(:create_bypass, %{name: "Test"}, tenant: tenant1)
        |> Ash.create!()

      assert user.name == "Test"
      assert is_nil(user.org_id)

      assert Enum.empty?(User |> Ash.Query.set_tenant(tenant1) |> Ash.read!())
      assert Enum.empty?(User |> Ash.Query.set_tenant(tenant2) |> Ash.read!())

      assert [fetched] =
               User
               |> Ash.Query.for_read(:bypass_tenant)
               |> Ash.read!()

      assert fetched.id == user.id
    end

    test "create with :allow_global works with tenant", %{tenant1: tenant1} do
      user =
        User
        |> Ash.Changeset.for_create(:create_allow_global, %{name: "Test"}, tenant: tenant1)
        |> Ash.create!()

      assert user.name == "Test"
      assert user.org_id == tenant1

      assert [fetched] = User |> Ash.Query.set_tenant(tenant1) |> Ash.read!()
      assert fetched.id == user.id
    end

    test "create with :allow_global works without tenant" do
      user =
        User
        |> Ash.Changeset.for_create(:create_allow_global, %{name: "Test"})
        |> Ash.create!()

      assert user.name == "Test"
      assert is_nil(user.org_id)
    end

    test "create with :enforce (default) requires tenant" do
      assert_raise Ash.Error.Invalid, ~r/require a tenant to be specified/, fn ->
        User
        |> Ash.Changeset.for_create(:create, %{name: "Test"})
        |> Ash.create!()
      end
    end

    test "create with :bypass works for context multitenancy strategy" do
      comment =
        Comment
        |> Ash.Changeset.for_create(:create_bypass, %{name: "Test"})
        |> Ash.create!()

      assert comment.name == "Test"
    end

    test "create with :allow_global works for context multitenancy", %{tenant1: tenant1} do
      comment =
        Comment
        |> Ash.Changeset.for_create(:create_allow_global, %{name: "Test"}, tenant: tenant1)
        |> Ash.create!()

      assert comment.name == "Test"

      assert [fetched] = Comment |> Ash.Query.set_tenant(tenant1) |> Ash.read!()
      assert fetched.id == comment.id
    end

    test "create with :allow_global works without tenant for context multitenancy" do
      comment =
        Comment
        |> Ash.Changeset.for_create(:create_allow_global, %{name: "Test"})
        |> Ash.create!()

      assert comment.name == "Test"
    end
  end

  describe "bulk create multitenancy bypass" do
    setup do
      %{tenant1: Ash.UUID.generate(), tenant2: Ash.UUID.generate()}
    end

    test "bulk_create with :bypass multitenancy can create records without tenant" do
      result =
        Ash.bulk_create(
          [%{name: "Test1"}, %{name: "Test2"}],
          User,
          :create_bypass,
          return_records?: true,
          return_errors?: true
        )

      assert result.status == :success
      assert length(result.records) == 2
      assert Enum.all?(result.records, &is_nil(&1.org_id))
    end

    test "bulk_create with :bypass multitenancy ignores tenant even if set", %{tenant1: tenant1} do
      result =
        Ash.bulk_create(
          [%{name: "Test1"}, %{name: "Test2"}],
          User,
          :create_bypass,
          tenant: tenant1,
          return_records?: true,
          return_errors?: true
        )

      assert result.status == :success
      assert length(result.records) == 2
      assert Enum.all?(result.records, &is_nil(&1.org_id))

      # Records should not be found with tenant filter
      assert Enum.empty?(User |> Ash.Query.set_tenant(tenant1) |> Ash.read!())

      # Records should be found with bypass read
      assert length(User |> Ash.Query.for_read(:bypass_tenant) |> Ash.read!()) == 2
    end

    test "bulk_create with :allow_global works with tenant", %{tenant1: tenant1} do
      result =
        Ash.bulk_create(
          [%{name: "Test1"}, %{name: "Test2"}],
          User,
          :create_allow_global,
          tenant: tenant1,
          return_records?: true,
          return_errors?: true
        )

      assert result.status == :success
      assert length(result.records) == 2
      assert Enum.all?(result.records, &(&1.org_id == tenant1))
    end

    test "bulk_create with :allow_global works without tenant" do
      result =
        Ash.bulk_create(
          [%{name: "Test1"}, %{name: "Test2"}],
          User,
          :create_allow_global,
          return_records?: true,
          return_errors?: true
        )

      assert result.status == :success
      assert length(result.records) == 2
      assert Enum.all?(result.records, &is_nil(&1.org_id))
    end

    test "bulk_create with :enforce (default) requires tenant" do
      result =
        Ash.bulk_create(
          [%{name: "Test1"}, %{name: "Test2"}],
          User,
          :create,
          return_records?: true,
          return_errors?: true
        )

      assert result.status == :error
      assert result.error_count == 1
    end

    test "bulk_create with :bypass works for context multitenancy strategy" do
      result =
        Ash.bulk_create(
          [%{name: "Test1"}, %{name: "Test2"}],
          Comment,
          :create_bypass,
          return_records?: true,
          return_errors?: true
        )

      assert result.status == :success
      assert length(result.records) == 2
    end
  end

  describe "bulk update multitenancy bypass" do
    setup do
      tenant1 = Ash.UUID.generate()
      tenant2 = Ash.UUID.generate()

      user1 =
        User
        |> Ash.Changeset.for_create(:create, %{name: "User1"}, tenant: tenant1)
        |> Ash.create!()

      user2 =
        User
        |> Ash.Changeset.for_create(:create, %{name: "User2"}, tenant: tenant2)
        |> Ash.create!()

      %{tenant1: tenant1, tenant2: tenant2, user1: user1, user2: user2}
    end

    test "bulk_update with :bypass can update records across tenants without tenant", %{
      user1: user1,
      user2: user2
    } do
      result =
        User
        |> Ash.Query.for_read(:bypass_tenant)
        |> Ash.Query.filter(id in [^user1.id, ^user2.id])
        |> Ash.bulk_update(:update_bypass, %{name: "Updated"},
          return_records?: true,
          return_errors?: true,
          strategy: [:atomic, :stream]
        )

      assert result.status == :success
      assert length(result.records) == 2
      assert Enum.all?(result.records, &(&1.name == "Updated"))
    end

    test "bulk_update with :bypass ignores tenant even if set", %{
      tenant1: tenant1,
      user1: user1,
      user2: user2
    } do
      result =
        User
        |> Ash.Query.for_read(:bypass_tenant)
        |> Ash.Query.filter(id in [^user1.id, ^user2.id])
        |> Ash.bulk_update(:update_bypass, %{name: "Updated"},
          tenant: tenant1,
          return_records?: true,
          return_errors?: true,
          strategy: [:atomic, :stream]
        )

      assert result.status == :success
      assert length(result.records) == 2
    end

    test "bulk_update with :allow_global works with tenant", %{tenant1: tenant1, user1: user1} do
      result =
        User
        |> Ash.Query.set_tenant(tenant1)
        |> Ash.Query.filter(id == ^user1.id)
        |> Ash.bulk_update(:update_allow_global, %{name: "Updated"},
          tenant: tenant1,
          return_records?: true,
          return_errors?: true,
          strategy: [:atomic, :stream]
        )

      assert result.status == :success
      assert length(result.records) == 1
      assert hd(result.records).name == "Updated"
    end

    test "bulk_update with :allow_global works without tenant using bypass read", %{
      user1: user1,
      user2: user2
    } do
      result =
        User
        |> Ash.Query.for_read(:bypass_tenant)
        |> Ash.Query.filter(id in [^user1.id, ^user2.id])
        |> Ash.bulk_update(:update_allow_global, %{name: "Updated"},
          return_records?: true,
          return_errors?: true,
          strategy: [:atomic, :stream]
        )

      assert result.status == :success
      assert length(result.records) == 2
    end
  end

  describe "bulk destroy multitenancy bypass" do
    setup do
      tenant1 = Ash.UUID.generate()
      tenant2 = Ash.UUID.generate()

      user1 =
        User
        |> Ash.Changeset.for_create(:create, %{name: "User1"}, tenant: tenant1)
        |> Ash.create!()

      user2 =
        User
        |> Ash.Changeset.for_create(:create, %{name: "User2"}, tenant: tenant2)
        |> Ash.create!()

      %{tenant1: tenant1, tenant2: tenant2, user1: user1, user2: user2}
    end

    test "bulk_destroy with :bypass can delete records across tenants without tenant", %{
      user1: user1,
      user2: user2
    } do
      result =
        User
        |> Ash.Query.for_read(:bypass_tenant)
        |> Ash.Query.filter(id in [^user1.id, ^user2.id])
        |> Ash.bulk_destroy(:destroy_bypass, %{},
          return_errors?: true,
          strategy: [:atomic, :stream]
        )

      assert result.status == :success

      # Verify records are deleted
      assert Enum.empty?(User |> Ash.Query.for_read(:bypass_tenant) |> Ash.read!())
    end

    test "bulk_destroy with :bypass ignores tenant even if set", %{
      tenant1: tenant1,
      user1: user1,
      user2: user2
    } do
      result =
        User
        |> Ash.Query.for_read(:bypass_tenant)
        |> Ash.Query.filter(id in [^user1.id, ^user2.id])
        |> Ash.bulk_destroy(:destroy_bypass, %{},
          tenant: tenant1,
          return_errors?: true,
          strategy: [:atomic, :stream]
        )

      assert result.status == :success

      # Both records deleted even though tenant1 was set
      assert Enum.empty?(User |> Ash.Query.for_read(:bypass_tenant) |> Ash.read!())
    end

    test "bulk_destroy with :allow_global works with tenant", %{tenant1: tenant1, user1: user1} do
      result =
        User
        |> Ash.Query.set_tenant(tenant1)
        |> Ash.Query.filter(id == ^user1.id)
        |> Ash.bulk_destroy(:destroy_allow_global, %{},
          tenant: tenant1,
          return_errors?: true,
          strategy: [:atomic, :stream]
        )

      assert result.status == :success

      # user1 deleted, user2 still exists
      remaining = User |> Ash.Query.for_read(:bypass_tenant) |> Ash.read!()
      assert length(remaining) == 1
      refute hd(remaining).id == user1.id
    end

    test "bulk_destroy with :allow_global works without tenant using bypass read", %{
      user1: user1,
      user2: user2
    } do
      result =
        User
        |> Ash.Query.for_read(:bypass_tenant)
        |> Ash.Query.filter(id in [^user1.id, ^user2.id])
        |> Ash.bulk_destroy(:destroy_allow_global, %{},
          return_errors?: true,
          strategy: [:atomic, :stream]
        )

      assert result.status == :success

      # All records deleted
      assert Enum.empty?(User |> Ash.Query.for_read(:bypass_tenant) |> Ash.read!())
    end
  end

  describe "calculation multitenancy bypass" do
    setup do
      tenant1 = Ash.UUID.generate()
      tenant2 = Ash.UUID.generate()

      user1 =
        User
        |> Ash.Changeset.for_create(:create, %{name: "alice"}, tenant: tenant1)
        |> Ash.create!()

      user2 =
        User
        |> Ash.Changeset.for_create(:create, %{name: "bob"}, tenant: tenant2)
        |> Ash.create!()

      Post
      |> Ash.Changeset.for_create(:create, %{author_id: user1.id}, tenant: tenant1)
      |> Ash.create!()

      %{tenant1: tenant1, tenant2: tenant2, user1: user1, user2: user2}
    end

    test "bypass calculation returns 2 records, no-bypass returns 1 for same data", %{
      tenant1: tenant1
    } do
      # No bypass: tenant1 only sees its own record
      no_bypass =
        User
        |> Ash.Query.set_tenant(tenant1)
        |> Ash.Query.load(:name_lower)
        |> Ash.read!()

      assert length(no_bypass) == 1
      assert hd(no_bypass).name_lower == "alice"

      # Bypass: same data, sees both tenants
      bypass =
        User
        |> Ash.Query.for_read(:bypass_tenant)
        |> Ash.Query.load(:name_lower_bypass)
        |> Ash.read!()

      assert length(bypass) == 2
      assert Enum.map(bypass, & &1.name_lower_bypass) |> Enum.sort() == ["alice", "bob"]
    end

    test "bypass module calculation loads across tenants, no-bypass only loads within tenant", %{
      tenant1: tenant1
    } do
      # No bypass: tenant1 sees 1 user with 1 post
      no_bypass =
        User
        |> Ash.Query.set_tenant(tenant1)
        |> Ash.Query.load(:cross_tenant_post_count)
        |> Ash.read!()

      assert length(no_bypass) == 1
      assert hd(no_bypass).cross_tenant_post_count == 1

      # Bypass: sees 2 users — alice with 1 post, bob with 0
      bypass =
        User
        |> Ash.Query.for_read(:bypass_tenant)
        |> Ash.Query.load(:cross_tenant_post_count)
        |> Ash.read!()

      assert length(bypass) == 2

      counts = bypass |> Enum.sort_by(& &1.name) |> Enum.map(& &1.cross_tenant_post_count)
      assert counts == [1, 0]
    end

    test "allow_global with tenant returns 1, without tenant returns 2", %{
      tenant1: tenant1
    } do
      # With tenant: scoped to tenant1 only
      with_tenant =
        User
        |> Ash.Query.for_read(:allow_global)
        |> Ash.Query.set_tenant(tenant1)
        |> Ash.Query.load(:name_lower_allow_global)
        |> Ash.read!()

      assert length(with_tenant) == 1
      assert hd(with_tenant).name_lower_allow_global == "alice"

      # Without tenant: sees all
      without_tenant =
        User
        |> Ash.Query.for_read(:allow_global)
        |> Ash.Query.load(:name_lower_allow_global)
        |> Ash.read!()

      assert length(without_tenant) == 2
    end

    test "bypass and no-bypass calculations on same query return different visibility", %{
      tenant1: tenant1
    } do
      # Load both bypass and no-bypass on a bypass read (sees 2 records)
      bypass_read =
        User
        |> Ash.Query.for_read(:bypass_tenant)
        |> Ash.Query.load([:name_lower_bypass, :name_lower])
        |> Ash.read!()

      assert length(bypass_read) == 2
      bypass_values = bypass_read |> Enum.map(& &1.name_lower_bypass) |> Enum.sort()
      no_bypass_values = bypass_read |> Enum.map(& &1.name_lower) |> Enum.sort()

      # Both calculations computed for all 2 records
      assert bypass_values == ["alice", "bob"]
      assert no_bypass_values == ["alice", "bob"]

      # Tenanted read: only 1 record, so both calculations only see 1
      tenanted_read =
        User
        |> Ash.Query.set_tenant(tenant1)
        |> Ash.Query.load([:name_lower_bypass, :name_lower])
        |> Ash.read!()

      assert length(tenanted_read) == 1
      assert hd(tenanted_read).name_lower_bypass == "alice"
      assert hd(tenanted_read).name_lower == "alice"
    end

    test "context strategy allows bypass calculation (unlike aggregates)", %{
      tenant1: tenant1
    } do
      Comment
      |> Ash.Changeset.for_create(:create, %{name: "hello"}, tenant: tenant1)
      |> Ash.create!()

      # No bypass: requires tenant, returns 1
      with_tenant =
        Comment
        |> Ash.Query.set_tenant(tenant1)
        |> Ash.Query.load(:name_lower_bypass)
        |> Ash.read!()

      assert length(with_tenant) == 1
      assert hd(with_tenant).name_lower_bypass == "hello"

      bypass =
        Comment
        |> Ash.Query.for_read(:bypass_tenant)
        |> Ash.Query.load(:name_lower_bypass)
        |> Ash.read!()

      assert is_list(bypass)
    end
  end

  describe "tenant metadata on manual and set_result results" do
    setup do
      %{tenant: Ash.UUID.generate()}
    end

    defp create_manual_post(tenant) do
      ManualPost
      |> Ash.Changeset.for_create(:create, %{name: "a"}, tenant: tenant)
      |> Ash.create!()
      |> then(&%{&1 | __metadata__: Map.delete(&1.__metadata__, :tenant)})
    end

    test "manual create returning notifications", %{tenant: tenant} do
      record =
        ManualPost
        |> Ash.Changeset.for_create(:manual_create_with_notifications, %{name: "a"},
          tenant: tenant
        )
        |> Ash.create!()

      assert record.__metadata__[:tenant] == tenant

      assert %{name: "b"} =
               record
               |> Ash.Changeset.for_update(:update, %{name: "b"})
               |> Ash.update!()
    end

    test "create result set with notifications", %{tenant: tenant} do
      record =
        ManualPost
        |> Ash.Changeset.for_create(:create_with_result_and_notifications, %{name: "a"},
          tenant: tenant
        )
        |> Ash.create!()

      assert record.__metadata__[:tenant] == tenant
    end

    test "manual update", %{tenant: tenant} do
      record =
        tenant
        |> create_manual_post()
        |> Ash.Changeset.for_update(:manual_update, %{name: "b"}, tenant: tenant)
        |> Ash.update!()

      assert record.__metadata__[:tenant] == tenant
    end

    test "manual update result set in a hook", %{tenant: tenant} do
      record =
        tenant
        |> create_manual_post()
        |> Ash.Changeset.for_update(:manual_update_with_result, %{name: "b"}, tenant: tenant)
        |> Ash.update!()

      assert record.__metadata__[:tenant] == tenant
    end

    test "update result set with notifications", %{tenant: tenant} do
      record =
        tenant
        |> create_manual_post()
        |> Ash.Changeset.for_update(:update_with_result_and_notifications, %{name: "b"},
          tenant: tenant
        )
        |> Ash.update!()

      assert record.__metadata__[:tenant] == tenant
    end

    test "bulk create with a non-bulk manual create", %{tenant: tenant} do
      %{records: records} =
        Ash.bulk_create!([%{name: "a"}, %{name: "b"}], ManualPost, :manual_create,
          tenant: tenant,
          return_records?: true
        )

      assert [_, _] = records
      assert Enum.all?(records, &(&1.__metadata__[:tenant] == tenant))
    end

    test "bulk create with a bulk manual create", %{tenant: tenant} do
      %{records: records} =
        Ash.bulk_create!([%{name: "a"}, %{name: "b"}], ManualPost, :manual_bulk_create,
          tenant: tenant,
          return_records?: true
        )

      assert [_, _] = records
      assert Enum.all?(records, &(&1.__metadata__[:tenant] == tenant))
    end
  end

  defmodule UpsertTicket do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    multitenancy do
      strategy :attribute
      attribute :org_id
      # pre-checking an `all_tenants?` identity requires it
      global? true
    end

    identities do
      identity :unique_email, [:email], all_tenants?: true, pre_check_with: Domain
    end

    actions do
      defaults [:read]

      create :open do
        primary? true
        accept [:id, :subject, :email, :secret]
      end

      create :save do
        accept [:id, :subject]
        upsert? true
        upsert_fields [:subject]
      end

      create :save_all_fields do
        accept [:id, :subject]
        upsert? true
      end

      create :save_by_email do
        accept [:email, :subject]
        upsert? true
        upsert_identity :unique_email
        upsert_fields [:subject]
      end

      create :save_unless_locked do
        accept [:id, :subject]
        upsert? true
        upsert_fields [:subject]
        upsert_condition expr(subject != "locked")
      end

      create :save_bypass do
        accept [:id, :subject, :org_id]
        multitenancy :bypass
        upsert? true
        upsert_fields [:subject]
      end
    end

    attributes do
      uuid_primary_key :id, writable?: true, public?: true
      attribute :org_id, :string, allow_nil?: false, public?: true
      attribute :subject, :string, public?: true
      attribute :email, :string, public?: true
      attribute :secret, :string, public?: true
    end
  end

  describe "upserts with attribute multitenancy" do
    setup do
      victim =
        Ash.create!(
          UpsertTicket,
          %{subject: "theirs", email: "victim@example.com", secret: "secret"},
          tenant: "org2"
        )

      %{victim: victim}
    end

    test "an upsert on the primary key doesn't update or return a record in another tenant", %{
      victim: victim
    } do
      assert {:error, error} =
               Ash.create(UpsertTicket, %{id: victim.id, subject: "hello"},
                 action: :save,
                 tenant: "org1"
               )

      assert stale_record?(error)
      refute inspect(error) =~ "secret"
      assert %{org_id: "org2", subject: "theirs"} = reload_ticket(victim)
    end

    test "an upsert on the primary key doesn't return a skipped record in another tenant", %{
      victim: victim
    } do
      assert {:error, error} =
               Ash.create(UpsertTicket, %{id: victim.id, subject: "hello"},
                 action: :save,
                 tenant: "org1",
                 return_skipped_upsert?: true
               )

      assert stale_record?(error)
      refute inspect(error) =~ "secret"
      assert %{org_id: "org2", subject: "theirs"} = reload_ticket(victim)
    end

    test "an upsert on the primary key with the default upsert fields doesn't move a record from another tenant",
         %{victim: victim} do
      assert {:error, _} =
               Ash.create(UpsertTicket, %{id: victim.id, subject: "hello"},
                 action: :save_all_fields,
                 tenant: "org1"
               )

      assert %{org_id: "org2", subject: "theirs"} = reload_ticket(victim)
    end

    test "an upsert on the primary key still updates a record in the same tenant", %{
      victim: victim
    } do
      assert %{id: id, org_id: "org2", subject: "hello", secret: "secret"} =
               Ash.create!(UpsertTicket, %{id: victim.id, subject: "hello"},
                 action: :save,
                 tenant: "org2"
               )

      assert id == victim.id
    end

    test "the tenant is combined with the action's upsert condition", %{victim: victim} do
      assert {:error, error} =
               Ash.create(UpsertTicket, %{id: victim.id, subject: "hello"},
                 action: :save_unless_locked,
                 tenant: "org1"
               )

      assert stale_record?(error)
      assert %{org_id: "org2", subject: "theirs"} = reload_ticket(victim)

      assert %{subject: "hello"} =
               Ash.create!(UpsertTicket, %{id: victim.id, subject: "hello"},
                 action: :save_unless_locked,
                 tenant: "org2"
               )
    end

    test "an upsert that bypasses multitenancy is not scoped to the tenant", %{victim: victim} do
      assert %{org_id: "org2", subject: "hello"} =
               Ash.create!(UpsertTicket, %{id: victim.id, subject: "hello", org_id: "org1"},
                 action: :save_bypass,
                 tenant: "org1"
               )
    end

    test "a bulk upsert on the primary key doesn't update or return a record in another tenant",
         %{victim: victim} do
      result =
        Ash.bulk_create([%{id: victim.id, subject: "hello"}], UpsertTicket, :save,
          tenant: "org1",
          return_records?: true,
          return_errors?: true
        )

      refute Enum.any?(result.records || [], &(&1.id == victim.id))
      refute inspect(result) =~ "secret"
      assert %{org_id: "org2", subject: "theirs"} = reload_ticket(victim)
    end

    test "a bulk upsert on the primary key doesn't return a skipped record in another tenant",
         %{victim: victim} do
      result =
        Ash.bulk_create([%{id: victim.id, subject: "hello"}], UpsertTicket, :save,
          tenant: "org1",
          return_records?: true,
          return_errors?: true,
          return_skipped_upsert?: true
        )

      refute Enum.any?(result.records || [], &(&1.id == victim.id))
      refute inspect(result) =~ "secret"
      assert %{org_id: "org2", subject: "theirs"} = reload_ticket(victim)
    end

    test "a bulk upsert on the primary key still updates a record in the same tenant", %{
      victim: victim
    } do
      assert %{records: [%{org_id: "org2", subject: "hello"}]} =
               Ash.bulk_create!([%{id: victim.id, subject: "hello"}], UpsertTicket, :save,
                 tenant: "org2",
                 return_records?: true
               )
    end

    test "an upsert on an all_tenants? identity doesn't update or return a record in another tenant",
         %{victim: victim} do
      assert {:error, error} =
               Ash.create(UpsertTicket, %{email: victim.email, subject: "hello"},
                 action: :save_by_email,
                 tenant: "org1"
               )

      refute inspect(error) =~ "secret"
      assert %{org_id: "org2", subject: "theirs"} = reload_ticket(victim)
    end

    test "a bulk upsert on an all_tenants? identity doesn't update or return a record in another tenant",
         %{victim: victim} do
      result =
        Ash.bulk_create([%{email: victim.email, subject: "hello"}], UpsertTicket, :save_by_email,
          tenant: "org1",
          return_records?: true,
          return_errors?: true
        )

      refute Enum.any?(result.records || [], &(&1.id == victim.id))
      refute inspect(result) =~ "secret"
      assert %{org_id: "org2", subject: "theirs"} = reload_ticket(victim)
    end

    test "an upsert on an all_tenants? identity still updates a record in the same tenant", %{
      victim: victim
    } do
      assert %{id: id, subject: "hello"} =
               Ash.create!(UpsertTicket, %{email: victim.email, subject: "hello"},
                 action: :save_by_email,
                 tenant: "org2"
               )

      assert id == victim.id
    end
  end

  defp reload_ticket(record) do
    Ash.get!(UpsertTicket, record.id, tenant: record.org_id)
  end

  defp stale_record?(%{errors: errors}) do
    Enum.any?(errors, &match?(%Ash.Error.Changes.StaleRecord{}, &1))
  end
end
