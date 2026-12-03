# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Actions.Bulk.AtomicRelatedAuthorizationTest do
  @moduledoc false
  # An atomic bulk update or destroy must apply the read policies of the related
  # records its query's filter looks at, as a read of the same query does.
  use ExUnit.Case, async: true

  require Ash.Query

  defmodule Domain do
    @moduledoc false
    use Ash.Domain, validate_config_inclusion?: false

    resources do
      allow_unregistered? true
    end
  end

  defmodule Doc do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private? true
    end

    actions do
      defaults [:read, create: [:secret, :owner_id, :org_id]]
    end

    policies do
      policy action_type(:read) do
        authorize_if expr(owner_id == ^actor(:id))
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :secret, :string, public?: true
      attribute :owner_id, :integer, public?: true
    end

    relationships do
      belongs_to :org, Ash.Test.Actions.Bulk.AtomicRelatedAuthorizationTest.Org,
        public?: true,
        attribute_public?: true
    end
  end

  defmodule Org do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private? true
    end

    actions do
      defaults [:read, :destroy, create: []]

      update :flag do
        accept []
        change set_attribute(:flagged, true)
      end
    end

    policies do
      policy always() do
        authorize_if always()
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :flagged, :boolean, public?: true, default: false
    end

    relationships do
      has_many :docs, Doc, public?: true
    end

    aggregates do
      count :docs_count, :docs, public?: true
    end
  end

  @owner %{id: 1}
  @other %{id: 2}

  setup do
    org = Ash.create!(Org, %{}, authorize?: false)
    Ash.create!(Doc, %{secret: "hunter2", owner_id: @owner.id, org_id: org.id}, authorize?: false)
    %{org: org}
  end

  defp by_secret, do: Ash.Query.filter_input(Org, %{docs: %{secret: %{eq: "hunter2"}}})
  defp by_count, do: Ash.Query.filter(Org, docs_count > 0)

  defp flagged_count do
    Org |> Ash.Query.filter(flagged == true) |> Ash.count!(authorize?: false)
  end

  for {name, query_fun} <- [
        {"a relationship reference from filter_input", :by_secret},
        {"an aggregate", :by_count}
      ] do
    describe "a filter on #{name}" do
      test "an atomic bulk update matches no record whose related records the actor cannot read" do
        query = unquote(query_fun)()

        assert Ash.read!(query, actor: @other) == []

        assert %Ash.BulkResult{status: :success, records: []} =
                 Ash.bulk_update!(query, :flag, %{},
                   actor: @other,
                   strategy: :atomic,
                   return_records?: true
                 )

        assert flagged_count() == 0
      end

      test "an atomic bulk update matches the record when the actor can read its related records" do
        query = unquote(query_fun)()

        assert %Ash.BulkResult{status: :success, records: [_]} =
                 Ash.bulk_update!(query, :flag, %{},
                   actor: @owner,
                   strategy: :atomic,
                   return_records?: true
                 )

        assert flagged_count() == 1
      end

      test "an atomic bulk destroy matches no record whose related records the actor cannot read" do
        query = unquote(query_fun)()

        assert %Ash.BulkResult{status: :success} =
                 Ash.bulk_destroy!(query, :destroy, %{}, actor: @other, strategy: :atomic)

        assert Ash.count!(Org, authorize?: false) == 1
      end

      test "an atomic bulk destroy matches the record when the actor can read its related records" do
        query = unquote(query_fun)()

        assert %Ash.BulkResult{status: :success} =
                 Ash.bulk_destroy!(query, :destroy, %{}, actor: @owner, strategy: :atomic)

        assert Ash.count!(Org, authorize?: false) == 0
      end
    end
  end
end
