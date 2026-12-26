# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Policy.FilterConditionTest do
  use ExUnit.Case, async: true

  defmodule Resource do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.FilterConditionTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults([:read, :destroy, create: :*, update: :*])
    end

    attributes do
      uuid_primary_key :id
      attribute :visible, :boolean, allow_nil?: false, public?: true
    end

    policies do
      default_access_type :filter

      policy [action(:read), expr(visible == true)] do
        authorize_if always()
      end
    end
  end

  defmodule RuntimeFalsyCheck do
    @moduledoc false
    use Ash.Policy.Check

    @impl Ash.Policy.Check
    def describe(_), do: "returns false at runtime"

    @impl Ash.Policy.Check
    def strict_check(_, _, _), do: {:ok, :unknown}

    @impl Ash.Policy.Check
    def check(_actor, _list, _map, _options), do: []
  end

  defmodule FilterFalsyCheck do
    @moduledoc false
    use Ash.Policy.Check

    @impl Ash.Policy.Check
    def describe(_), do: "returns false in a filter"

    @impl Ash.Policy.Check
    def strict_check(_, _, _), do: {:ok, false}
  end

  defmodule FinalBypassResource do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.FilterConditionTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults([:read, :destroy, create: :*, update: :*])
    end

    attributes do
      uuid_primary_key :id
    end

    policies do
      bypass always() do
        access_type :runtime
        description "Bypass never active"
        authorize_if FilterFalsyCheck
      end
    end
  end

  defmodule RuntimeBypassResource do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.FilterConditionTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults([:read, :destroy, create: :*, update: :*])
    end

    attributes do
      uuid_primary_key :id
    end

    policies do
      default_access_type :filter

      bypass RuntimeFalsyCheck do
        description "Bypass never active"
        authorize_if always()
      end
    end
  end

  defmodule Domain do
    @moduledoc false
    use Ash.Domain

    authorization do
      authorize :by_default
    end

    resources do
      resource Resource
      resource RuntimeBypassResource
      resource FinalBypassResource
    end
  end

  test "condition in filter policy is evaluated" do
    Resource
    |> Ash.Changeset.for_create(:create, %{visible: true}, authorize?: false)
    |> Ash.create!()

    Resource
    |> Ash.Changeset.for_create(:create, %{visible: false}, authorize?: false)
    |> Ash.create!()

    [visible_resource] =
      Resource
      |> Ash.Query.for_read(:read, %{}, actor: %{id: "foo"})
      |> Ash.read!()

    assert visible_resource.visible == true
  end

  test "can use other resource's calculation in expr" do
    defmodule Author do
      @moduledoc false
      use Ash.Resource,
        domain: Ash.Test.Policy.FilterConditionTest.Diary,
        data_layer: Ash.DataLayer.Ets,
        authorizers: [Ash.Policy.Authorizer]

      ets do
        private?(true)
      end

      actions do
        default_accept :*
        defaults([:read, :destroy, create: :*, update: :*])
      end

      attributes do
        uuid_primary_key :id
        attribute :is_active, :boolean, public?: true
      end

      calculations do
        calculate :is_deactivated, :boolean, expr(not is_active)
      end

      policies do
        policy action_type(:create) do
          authorize_if always()
        end

        policy action_type(:read) do
          authorize_if always()
        end

        policy action_type(:update) do
          authorize_if expr(id == ^actor(:id))
        end
      end
    end

    defmodule Post do
      @moduledoc false
      use Ash.Resource,
        domain: Ash.Test.Policy.FilterConditionTest.Diary,
        data_layer: Ash.DataLayer.Ets,
        authorizers: [Ash.Policy.Authorizer]

      ets do
        private?(true)
      end

      actions do
        default_accept :*
        defaults([:read, :destroy, create: :*, update: :*])
      end

      attributes do
        uuid_primary_key :id
        attribute :title, :string, public?: true
        attribute :is_active, :boolean, default: true, public?: true
      end

      relationships do
        belongs_to :author, Author, public?: true
      end

      changes do
        change relate_actor(:author)
      end

      policies do
        policy action_type(:create) do
          authorize_if always()
        end

        policy action_type(:read) do
          authorize_if always()
        end

        policy action_type(:update) do
          forbid_if expr(author.is_deactivated)
          authorize_if always()
        end
      end
    end

    defmodule Diary do
      @moduledoc false
      use Ash.Domain

      authorization do
        authorize :by_default
      end

      resources do
        resource Author
        resource Post
      end
    end

    assert author =
             Author
             |> Ash.Changeset.for_create(:create, %{is_active: false})
             |> Ash.create!()

    assert post =
             Post
             |> Ash.Changeset.for_create(:create, %{title: "title 1"}, actor: author)
             |> Ash.create!()

    assert {:error, %Ash.Error.Forbidden{}} =
             post
             |> Ash.Changeset.for_update(:update, %{title: "title 2"}, actor: author)
             |> Ash.update()
  end

  test "bypass works with filter policies" do
    RuntimeBypassResource
    |> Ash.Changeset.for_create(:create, %{}, authorize?: false)
    |> Ash.create!()

    assert [] =
             RuntimeBypassResource
             |> Ash.Query.for_read(:read, %{}, actor: nil, authorize?: true)
             |> Ash.read!()
  end

  test "bypass at the end works with filter policies" do
    FinalBypassResource
    |> Ash.Changeset.for_create(:create, %{}, authorize?: false)
    |> Ash.create!()

    assert [] =
             FinalBypassResource
             |> Ash.Query.for_read(:read, %{}, actor: nil, authorize?: true)
             |> Ash.read!()
  end

  # A `nil` actor must not get more access than an actor whose fields are `nil`. A filter
  # check that references the actor used to be decided as `false` up front for a `nil`
  # actor, which refuses under `authorize_if` but authorizes under `forbid_if` and
  # `authorize_unless`.
  defmodule Doc do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private? true
    end

    attributes do
      uuid_primary_key :id
      attribute :title, :string, public?: true
      attribute :private, :boolean, public?: true, default: false
      attribute :owner_id, :uuid, public?: true
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, :create, :update]

      update :update_unless do
        accept [:title]
      end
    end

    policies do
      policy action_type(:create) do
        authorize_if always()
      end

      policy action_type(:read) do
        forbid_if expr(private == true and owner_id != ^actor(:id))
        authorize_if always()
      end

      policy action(:update) do
        forbid_if expr(owner_id != ^actor(:id))
        authorize_if always()
      end

      policy action(:update_unless) do
        authorize_unless expr(owner_id != ^actor(:id))
      end

      policy action_type(:destroy) do
        forbid_if expr(owner_id != ^actor(:id))
        authorize_if always()
      end
    end
  end

  defp create_docs(_context) do
    owner_id = Ash.UUID.generate()

    public = Ash.create!(Doc, %{title: "public", owner_id: owner_id}, authorize?: false)

    private =
      Ash.create!(Doc, %{title: "private", private: true, owner_id: owner_id}, authorize?: false)

    %{public: public, private: private, owner_id: owner_id}
  end

  for {label, actor} <- [
        {"a nil actor", quote(do: nil)},
        {"an actor with a nil id", quote(do: %{id: nil})},
        {"another actor", quote(do: %{id: Ash.UUID.generate()})}
      ] do
    describe "nil actor filter checks: #{label}" do
      setup :create_docs

      test "does not read a private record through forbid_if", %{public: public} do
        assert [%{id: id}] = Ash.read!(Doc, actor: unquote(actor))
        assert id == public.id
      end

      test "cannot update a record through forbid_if", %{private: private} do
        assert {:error, %Ash.Error.Forbidden{}} =
                 private
                 |> Ash.Changeset.for_update(:update, %{title: "pwned"}, actor: unquote(actor))
                 |> Ash.update()
      end

      test "cannot update a record through authorize_unless", %{private: private} do
        assert {:error, %Ash.Error.Forbidden{}} =
                 private
                 |> Ash.Changeset.for_update(:update_unless, %{title: "pwned"},
                   actor: unquote(actor)
                 )
                 |> Ash.update()
      end

      test "cannot destroy a record through forbid_if", %{private: private} do
        assert {:error, %Ash.Error.Forbidden{}} = Ash.destroy(private, actor: unquote(actor))
      end
    end
  end

  describe "nil actor filter checks: the owner" do
    setup :create_docs

    test "can read, update and destroy", %{private: private, owner_id: owner_id} do
      actor = %{id: owner_id}
      assert length(Ash.read!(Doc, actor: actor)) == 2

      assert {:ok, _} =
               private
               |> Ash.Changeset.for_update(:update_unless, %{title: "mine"}, actor: actor)
               |> Ash.update()

      assert :ok = Ash.destroy(private, actor: actor)
    end
  end
end
