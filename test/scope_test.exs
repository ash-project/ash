# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.ScopeTest do
  use ExUnit.Case, async: true

  alias Ash.Test.Domain, as: Domain

  defmodule MyScope do
    defstruct [:actor, :tenant]

    defimpl Ash.Scope.ToOpts do
      def get_actor(%{actor: actor}), do: {:ok, actor}
      def get_tenant(%{tenant: tenant}), do: {:ok, tenant}
      def get_context(_), do: :error
      def get_tracer(_), do: :error
      def get_authorize?(_), do: {:ok, false}
    end
  end

  defmodule MultiTenantResource do
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    multitenancy do
      strategy :attribute
      attribute :tenant_id
    end

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
      attribute :tenant_id, :string, allow_nil?: false, public?: true
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]

      destroy :soft_destroy do
        soft? true
        require_atomic? false

        change fn changeset, context ->
          if context.actor do
            changeset
          else
            Ash.Changeset.add_error(changeset, "actor is required")
          end
        end
      end
    end
  end

  defmodule RequireActorDomain do
    use Ash.Domain, validate_config_inclusion?: false

    authorization do
      require_actor? true
      authorize :when_requested
    end

    resources do
      allow_unregistered? true
    end
  end

  defmodule Post do
    use Ash.Resource, domain: RequireActorDomain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    actions do
      defaults [:read, :destroy, create: [:title]]

      update :publish do
        accept []
        change set_attribute(:published, true)
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :title, :string, public?: true
      attribute :published, :boolean, default: false, public?: true
    end
  end

  defmodule AlwaysAuthorizeDomain do
    use Ash.Domain, validate_config_inclusion?: false

    authorization do
      authorize :always
    end

    resources do
      allow_unregistered? true
    end
  end

  defmodule Note do
    use Ash.Resource,
      domain: AlwaysAuthorizeDomain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private? true
    end

    actions do
      default_accept :*
      defaults [:read, create: :*]

      action :count_notes, :integer do
        run fn _input, context ->
          {:ok, __MODULE__ |> Ash.read!(scope: context) |> length()}
        end
      end

      action :count_notes_twice_removed, :integer do
        run fn _input, context ->
          __MODULE__
          |> Ash.ActionInput.for_action(:count_notes, %{}, scope: context)
          |> Ash.run_action()
        end
      end

      action :secret_read_with_authorization, :term do
        run fn _input, context ->
          [note] = Ash.read!(__MODULE__, scope: context, actor: :someone, authorize?: true)
          {:ok, note.secret}
        end
      end

      create :create_with_copy do
        change after_action(fn _changeset, note, context ->
                 Ash.create!(__MODULE__, %{body: "copy"}, scope: context)
                 {:ok, note}
               end)
      end
    end

    policies do
      policy always() do
        authorize_if actor_present()
      end
    end

    field_policies do
      field_policy :secret do
        forbid_if always()
      end

      field_policy :* do
        authorize_if always()
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :body, :string, public?: true
      attribute :secret, :string, public?: true
    end
  end

  describe "Ash.Scope.to_opts/1 with Map" do
    test "handles nested shared context pattern" do
      context = %{
        actor: :some_actor,
        context: %{
          shared: %{application: "test_app", user_id: 123}
        }
      }

      opts = Ash.Scope.to_opts(context)

      assert Keyword.has_key?(opts, :actor)
      assert Keyword.has_key?(opts, :context)
      assert opts[:actor] == :some_actor
      assert opts[:context] == %{shared: %{application: "test_app", user_id: 123}}
    end

    test "handles top-level shared context pattern" do
      context = %{
        actor: :some_actor,
        shared: %{application: "test_app", user_id: 123}
      }

      opts = Ash.Scope.to_opts(context)

      assert Keyword.has_key?(opts, :actor)
      assert Keyword.has_key?(opts, :context)
      assert opts[:actor] == :some_actor
      assert opts[:context] == %{shared: %{application: "test_app", user_id: 123}}
    end

    test "handles empty shared context" do
      context = %{
        actor: :some_actor,
        shared: %{}
      }

      opts = Ash.Scope.to_opts(context)

      assert Keyword.has_key?(opts, :actor)
      assert Keyword.has_key?(opts, :context)
      assert opts[:actor] == :some_actor
      assert opts[:context] == %{shared: %{}}
    end

    test "handles context without shared key" do
      context = %{
        actor: :some_actor,
        tenant: "tenant_123"
      }

      opts = Ash.Scope.to_opts(context)

      assert Keyword.has_key?(opts, :actor)
      assert Keyword.has_key?(opts, :tenant)
      refute Keyword.has_key?(opts, :context)
      assert opts[:actor] == :some_actor
      assert opts[:tenant] == "tenant_123"
    end

    test "prioritizes top-level shared over nested context" do
      context = %{
        actor: :some_actor,
        shared: %{application: "top_level"},
        context: %{
          shared: %{application: "nested"}
        }
      }

      opts = Ash.Scope.to_opts(context)

      assert opts[:context] == %{shared: %{application: "top_level"}}
    end

    test "handles all standard context keys" do
      context = %{
        actor: :test_actor,
        tenant: "test_tenant",
        authorize?: true,
        tracer: :test_tracer,
        shared: %{custom_data: "test"}
      }

      opts = Ash.Scope.to_opts(context)

      assert opts[:actor] == :test_actor
      assert opts[:tenant] == "test_tenant"
      assert opts[:authorize?] == true
      assert opts[:tracer] == :test_tracer
      assert opts[:context] == %{shared: %{custom_data: "test"}}
    end
  end

  describe "scope with update (issue #2662)" do
    test "scope tenant is used when record metadata has no tenant" do
      record =
        MultiTenantResource
        |> Ash.Changeset.for_create(:create, %{name: "original", tenant_id: "tenant_1"},
          tenant: "tenant_1"
        )
        |> Ash.create!()

      # Simulate a record whose metadata does not have a tenant set
      # (e.g. loaded from a context where tenant wasn't propagated)
      record = put_in(record.__metadata__[:tenant], nil)

      scope = %MyScope{actor: nil, tenant: "tenant_1"}

      assert {:ok, updated} =
               Ash.update(record, %{name: "updated"}, scope: scope)

      assert updated.name == "updated"
    end

    test "scope tenant is used via Ash.Scope.to_opts workaround" do
      record =
        MultiTenantResource
        |> Ash.Changeset.for_create(:create, %{name: "original", tenant_id: "tenant_1"},
          tenant: "tenant_1"
        )
        |> Ash.create!()

      record = put_in(record.__metadata__[:tenant], nil)

      scope = %MyScope{actor: nil, tenant: "tenant_1"}
      opts = Ash.Scope.to_opts(scope, action: :update)

      assert {:ok, updated} = Ash.update(record, %{name: "updated"}, opts)
      assert updated.name == "updated"
    end
  end

  describe "scope with destroy (issue #2662)" do
    test "scope tenant is used when record metadata has no tenant" do
      record =
        MultiTenantResource
        |> Ash.Changeset.for_create(:create, %{name: "to_delete", tenant_id: "tenant_1"},
          tenant: "tenant_1"
        )
        |> Ash.create!()

      record = put_in(record.__metadata__[:tenant], nil)

      scope = %MyScope{actor: nil, tenant: "tenant_1"}

      assert :ok = Ash.destroy(record, scope: scope)
    end

    test "scope actor is available to soft destroy changes" do
      record =
        MultiTenantResource
        |> Ash.Changeset.for_create(:create, %{name: "to_archive", tenant_id: "tenant_1"},
          tenant: "tenant_1"
        )
        |> Ash.create!()

      actor = %{id: Ash.UUID.generate()}
      scope = %MyScope{actor: actor, tenant: "tenant_1"}

      assert :ok = Ash.destroy(record, action: :soft_destroy, scope: scope)
    end

    test "direct actor and tenant are available to soft destroy changes" do
      record =
        MultiTenantResource
        |> Ash.Changeset.for_create(:create, %{name: "to_archive", tenant_id: "tenant_1"},
          tenant: "tenant_1"
        )
        |> Ash.create!()

      actor = %{id: Ash.UUID.generate()}

      assert :ok =
               Ash.destroy(record,
                 action: :soft_destroy,
                 actor: actor,
                 tenant: "tenant_1"
               )
    end
  end

  describe "Ash.Context.to_opts/1 (deprecated)" do
    test "delegates to Ash.Scope.to_opts/1" do
      context = %{
        actor: :some_actor,
        shared: %{application: "test_app"}
      }

      scope_opts = Ash.Scope.to_opts(context)
      context_opts = Ash.Context.to_opts(context)

      assert scope_opts == context_opts
    end
  end

  describe "bulk actions resolve the actor from scope: (require_actor? true)" do
    setup do
      actor = %{id: Ash.UUID.generate()}

      post =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "hello"}, actor: actor)
        |> Ash.create!()

      %{actor: actor, scope: %MyScope{actor: actor}, post: post}
    end

    for strategy <- [:stream, :atomic_batches, :atomic] do
      @strategy strategy

      test "bulk_update (list input), strategy #{strategy}", %{post: post, scope: scope} do
        assert %Ash.BulkResult{status: :success, records: [%Post{published: true}]} =
                 Ash.bulk_update([post], :publish, %{},
                   scope: scope,
                   strategy: @strategy,
                   return_records?: true,
                   return_errors?: true
                 )
      end

      test "bulk_update (query input), strategy #{strategy}", %{scope: scope} do
        assert %Ash.BulkResult{status: :success} =
                 Ash.bulk_update(Post, :publish, %{},
                   scope: scope,
                   strategy: @strategy,
                   return_records?: true,
                   return_errors?: true
                 )
      end

      test "bulk_destroy, strategy #{strategy}", %{post: post, scope: scope} do
        assert %Ash.BulkResult{status: :success} =
                 Ash.bulk_destroy([post], :destroy, %{},
                   scope: scope,
                   strategy: @strategy,
                   return_errors?: true
                 )
      end
    end

    test "bulk_create", %{scope: scope} do
      assert %Ash.BulkResult{status: :success, records: [_, _]} =
               Ash.bulk_create([%{title: "a"}, %{title: "b"}], Post, :create,
                 scope: scope,
                 return_records?: true,
                 return_errors?: true
               )
    end

    test "update_many", %{post: post, scope: scope} do
      assert %Ash.BulkResult{status: :success} =
               Ash.update_many([{post, %{}}], Post, :publish,
                 scope: scope,
                 return_records?: true,
                 return_errors?: true
               )
    end
  end

  describe "bulk action telemetry reflects the actor resolved from scope:" do
    setup do
      actor = %{id: Ash.UUID.generate()}

      post =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "hello"}, actor: actor)
        |> Ash.create!()

      %{actor: actor, scope: %MyScope{actor: actor}, post: post}
    end

    test "bulk_update span metadata carries the scope actor", %{
      post: post,
      actor: actor,
      scope: scope
    } do
      assert %Ash.BulkResult{status: :success} =
               Ash.bulk_update([post], :publish, %{},
                 scope: scope,
                 strategy: :stream,
                 tracer: Ash.Tracer.Simple,
                 return_records?: true,
                 return_errors?: true
               )

      span = Enum.find(Ash.Tracer.Simple.gather_spans(), &(&1.type == :bulk_update))
      assert span, "expected a :bulk_update span"
      assert span.metadata.actor == actor
    end

    test "bulk_create span metadata carries the scope actor", %{actor: actor, scope: scope} do
      assert %Ash.BulkResult{status: :success} =
               Ash.bulk_create([%{title: "a"}], Post, :create,
                 scope: scope,
                 tracer: Ash.Tracer.Simple,
                 return_records?: true,
                 return_errors?: true
               )

      span = Enum.find(Ash.Tracer.Simple.gather_spans(), &(&1.type == :bulk_create))
      assert span, "expected a :bulk_create span"
      assert span.metadata.actor == actor
    end

    test "bulk_destroy span metadata carries the scope actor", %{
      post: post,
      actor: actor,
      scope: scope
    } do
      assert %Ash.BulkResult{status: :success} =
               Ash.bulk_destroy([post], :destroy, %{},
                 scope: scope,
                 strategy: :stream,
                 tracer: Ash.Tracer.Simple,
                 return_errors?: true
               )

      span = Enum.find(Ash.Tracer.Simple.gather_spans(), &(&1.type == :bulk_destroy))
      assert span, "expected a :bulk_destroy span"
      assert span.metadata.actor == actor
    end
  end

  describe "the scope of an internal call in a domain that always authorizes" do
    @internal [authorize?: false, context: %{private: %{internal?: true}}]

    test "a generic action's call with its scope skips authorization too" do
      Ash.create!(Note, %{body: "note"}, @internal)

      assert 1 ==
               Note
               |> Ash.ActionInput.for_action(:count_notes, %{}, @internal)
               |> Ash.run_action!()
    end

    test "a change's call with its scope skips authorization too" do
      Note
      |> Ash.Changeset.for_create(:create_with_copy, %{body: "note"}, @internal)
      |> Ash.create!()

      assert ["copy", "note"] ==
               Note |> Ash.read!(@internal) |> Enum.map(& &1.body) |> Enum.sort()
    end

    test "so does a call made with the scope of such a call" do
      Ash.create!(Note, %{body: "note"}, @internal)

      assert 1 ==
               Note
               |> Ash.ActionInput.for_action(:count_notes_twice_removed, %{}, @internal)
               |> Ash.run_action!()
    end

    test "a call with its scope that authorizes keeps its field policies" do
      Ash.create!(Note, %{body: "note", secret: "secret"}, @internal)

      assert %Ash.ForbiddenField{} =
               Note
               |> Ash.ActionInput.for_action(:secret_read_with_authorization, %{}, @internal)
               |> Ash.run_action!()
    end

    test "the scope of an authorized call does not skip authorization" do
      context = %Ash.Resource.Change.Context{
        authorize?: true,
        source_context: %{shared: %{a: 1}, private: %{internal?: true}}
      }

      assert {:ok, %{shared: %{a: 1}}} == Ash.Scope.ToOpts.get_context(context)
    end

    test "the scope of an unauthorized call that is not internal does not skip it" do
      context = %Ash.Resource.Change.Context{
        authorize?: false,
        source_context: %{shared: %{a: 1}, private: %{internal?: false}}
      }

      assert {:ok, %{shared: %{a: 1}}} == Ash.Scope.ToOpts.get_context(context)
    end
  end
end
