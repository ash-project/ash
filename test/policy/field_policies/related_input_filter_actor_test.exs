# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Policy.FieldPolicies.RelatedInputFilterActorTest do
  @moduledoc false
  use ExUnit.Case

  defmodule Domain do
    @moduledoc false
    use Ash.Domain, validate_config_inclusion?: false

    authorization do
      require_actor? true
    end

    resources do
      allow_unregistered? true
    end
  end

  defmodule QueryTenantIs do
    @moduledoc false
    use Ash.Policy.SimpleCheck

    def describe(opts), do: "query tenant is #{inspect(opts[:tenant])}"

    def match?(_actor, %{query: %{tenant: tenant}}, opts), do: tenant == opts[:tenant]
    def match?(_, _, _), do: false
  end

  defmodule Author do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private? true
    end

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
      attribute :code, :string, public?: true
    end

    actions do
      defaults [:read, create: [:name, :code]]
    end

    policies do
      policy always() do
        authorize_if always()
      end
    end

    field_policies do
      field_policy :name do
        authorize_if actor_present()
      end

      field_policy :code do
        authorize_if {QueryTenantIs, tenant: "org"}
      end
    end
  end

  defmodule Post do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private? true
    end

    attributes do
      uuid_primary_key :id
    end

    relationships do
      belongs_to :author, Author, public?: true
    end

    actions do
      defaults [:read, create: [:author_id]]
    end

    policies do
      policy always() do
        authorize_if always()
      end
    end
  end

  test "an input filter through a relationship into a resource with field policies uses the actor" do
    actor = %{id: 1}
    author = Ash.create!(Author, %{name: "x"}, actor: actor, authorize?: false)
    other = Ash.create!(Author, %{name: "y"}, actor: actor, authorize?: false)
    post = Ash.create!(Post, %{author_id: author.id}, actor: actor, authorize?: false)
    Ash.create!(Post, %{author_id: other.id}, actor: actor, authorize?: false)

    assert {:ok, [%{id: post_id}]} =
             Post
             |> Ash.Query.filter_input(%{author: %{name: "x"}})
             |> Ash.read(actor: actor)

    assert post_id == post.id
  end

  test "an input filter through a relationship into a resource with field policies uses the tenant" do
    actor = %{id: 1}
    author = Ash.create!(Author, %{code: "a"}, actor: actor, authorize?: false)
    other = Ash.create!(Author, %{code: "b"}, actor: actor, authorize?: false)
    post = Ash.create!(Post, %{author_id: author.id}, actor: actor, authorize?: false)
    Ash.create!(Post, %{author_id: other.id}, actor: actor, authorize?: false)

    query = Ash.Query.filter_input(Post, %{author: %{code: "a"}})

    assert {:ok, [%{id: post_id}]} = Ash.read(query, actor: actor, tenant: "org")
    assert post_id == post.id

    assert {:ok, []} = Ash.read(query, actor: actor, tenant: "other")
  end
end
