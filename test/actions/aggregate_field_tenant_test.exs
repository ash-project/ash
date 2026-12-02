# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Actions.AggregateFieldTenantTest do
  @moduledoc false
  use ExUnit.Case, async: true

  require Ash.Expr
  require Ash.Query

  defmodule Group do
    @moduledoc false
    use Ash.Resource, domain: Ash.Test.Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    actions do
      defaults [:read, create: [:name]]

      read :bypass_all_read do
        multitenancy :bypass_all
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
    end

    relationships do
      has_many :orgs, Ash.Test.Actions.AggregateFieldTenantTest.Org, public?: true
    end

    aggregates do
      sum :total_notes, :orgs, :notes_count, public?: true
      sum :total_global_notes, :orgs, :global_notes_count, public?: true
      sum :total_allow_global, :orgs, :allow_global_count, public?: true
      sum :total_inner_bypass, :orgs, :bypass_count, public?: true

      # Aggregates that use an aggregate over a multitenant resource in a filter and in a sort.
      count :orgs_with_notes, :orgs, public?: true, filter: expr(notes_count > 0)
      first :org_with_most_notes, :orgs, :name, public?: true, sort: [notes_count: :desc]
    end
  end

  defmodule Org do
    @moduledoc false
    use Ash.Resource, domain: Ash.Test.Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    actions do
      defaults [:read, create: [:name, :group_id]]
    end

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
    end

    relationships do
      belongs_to :group, Ash.Test.Actions.AggregateFieldTenantTest.Group,
        public?: true,
        attribute_public?: true

      has_many :notes, Ash.Test.Actions.AggregateFieldTenantTest.Note, public?: true
      has_many :global_notes, Ash.Test.Actions.AggregateFieldTenantTest.GlobalNote, public?: true
    end

    aggregates do
      count :notes_count, :notes, public?: true
      count :global_notes_count, :global_notes, public?: true
      count :allow_global_count, :notes, public?: true, read_action: :allow_global_read
      count :bypass_count, :notes, public?: true, multitenancy: :bypass
    end
  end

  defmodule Note do
    @moduledoc false
    use Ash.Resource, domain: Ash.Test.Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    multitenancy do
      strategy :attribute
      attribute :org_id
    end

    actions do
      defaults [:read, create: [:body, :org_id]]

      read :allow_global_read do
        multitenancy :allow_global
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :body, :string, public?: true
    end

    relationships do
      belongs_to :org, Ash.Test.Actions.AggregateFieldTenantTest.Org,
        public?: true,
        allow_nil?: false,
        attribute_public?: true
    end
  end

  defmodule GlobalNote do
    @moduledoc false
    use Ash.Resource, domain: Ash.Test.Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    multitenancy do
      strategy :attribute
      attribute :org_id
      global? true
    end

    actions do
      defaults [:read, create: [:body, :org_id]]
    end

    attributes do
      uuid_primary_key :id
      attribute :body, :string, public?: true
    end

    relationships do
      belongs_to :org, Ash.Test.Actions.AggregateFieldTenantTest.Org,
        public?: true,
        allow_nil?: false,
        attribute_public?: true
    end
  end

  setup do
    group = Ash.create!(Group, %{name: "group"})
    org = Ash.create!(Org, %{name: "org", group_id: group.id})
    Ash.create!(Note, %{body: "a note", org_id: org.id}, tenant: org.id)
    Ash.create!(GlobalNote, %{body: "a global note", org_id: org.id}, tenant: org.id)

    %{group: group, org: org}
  end

  # The paths of the `TenantRequired` errors in a result. The error names the aggregate that was
  # asked for. The ETS data layer loads an aggregate field itself and raises there too, but with
  # the path of the field inside it, so the path tells the two apart.
  defp tenant_required_paths({:error, %Ash.Error.Invalid{errors: errors}}),
    do: for(%Ash.Error.Invalid.TenantRequired{path: path} <- errors, do: path)

  defp tenant_required_paths(_result), do: []

  test "loading an aggregate over a multitenant resource requires a tenant", %{org: org} do
    assert [[:notes_count]] =
             Org
             |> Ash.Query.filter(id == ^org.id)
             |> Ash.Query.load(:notes_count)
             |> Ash.read()
             |> tenant_required_paths()

    assert {:ok, [%{notes_count: 1}]} =
             Org
             |> Ash.Query.filter(id == ^org.id)
             |> Ash.Query.load(:notes_count)
             |> Ash.read(tenant: org.id)
  end

  test "Ash.aggregate over such an aggregate field requires a tenant", %{org: org} do
    query = Ash.Query.filter(Org, id == ^org.id)

    assert [[:n]] =
             query |> Ash.aggregate({:n, :sum, field: :notes_count}) |> tenant_required_paths()

    assert {:ok, %{n: 1}} = Ash.aggregate(query, {:n, :sum, field: :notes_count}, tenant: org.id)
  end

  test "a loaded stacked aggregate over such an aggregate field requires a tenant", %{
    group: group,
    org: org
  } do
    query = Group |> Ash.Query.filter(id == ^group.id) |> Ash.Query.load(:total_notes)

    assert [[:total_notes]] = query |> Ash.read() |> tenant_required_paths()
    assert {:ok, [%{total_notes: 1}]} = Ash.read(query, tenant: org.id)
  end

  test "filtering or sorting on an aggregate over a multitenant resource requires a tenant", %{
    group: group,
    org: org
  } do
    by_org = Ash.Query.filter(Org, id == ^org.id)
    by_group = Ash.Query.filter(Group, id == ^group.id)

    for query <- [
          Ash.Query.filter(by_org, notes_count == 1),
          Ash.Query.sort(by_org, notes_count: :desc),
          Ash.Query.filter(by_group, total_notes == 1),
          Ash.Query.sort(by_group, total_notes: :desc)
        ] do
      assert [_ | _] = query |> Ash.read() |> tenant_required_paths()
      assert [_ | _] = query |> Ash.count() |> tenant_required_paths()
      assert {:ok, [_]} = Ash.read(query, tenant: org.id)
    end
  end

  test "no tenant is required to filter on an aggregate that needs none", %{org: org} do
    for field <- [:global_notes_count, :allow_global_count, :bypass_count] do
      assert {:ok, [_]} =
               Org
               |> Ash.Query.filter(id == ^org.id and ^Ash.Expr.ref(field) == 1)
               |> Ash.read()
    end
  end

  test "Ash.aggregate requires the tenant of the aggregates in a requested aggregate's query", %{
    org: org
  } do
    query = Ash.Query.filter(Org, id == ^org.id)

    for aggregate <- [
          {:n, :count, query: [filter: Ash.Expr.expr(notes_count == 1)]},
          {:n, :first, field: :name, query: [sort: [notes_count: :desc]]}
        ] do
      assert [[:n, :notes_count]] = query |> Ash.aggregate(aggregate) |> tenant_required_paths()
      assert {:ok, %{n: _}} = Ash.aggregate(query, aggregate, tenant: org.id)
    end
  end

  for {field, stacked, why} <- [
        {:global_notes_count, :total_global_notes, "reads a `global? true` resource"},
        {:allow_global_count, :total_allow_global, "reads with an `:allow_global` action"},
        {:bypass_count, :total_inner_bypass, "bypasses multitenancy"}
      ] do
    test "no tenant is required of a field aggregate that #{why}", %{group: group, org: org} do
      assert {:ok, %{n: 1}} =
               Org
               |> Ash.Query.filter(id == ^org.id)
               |> Ash.aggregate({:n, :sum, field: unquote(field)})

      assert {:ok, [%{unquote(stacked) => 1}]} =
               Group
               |> Ash.Query.filter(id == ^group.id)
               |> Ash.Query.load(unquote(stacked))
               |> Ash.read()
    end
  end

  test "a stacked aggregate's own tenant is the tenant its field aggregate needs", %{
    group: group,
    org: org
  } do
    assert {:ok, [%{aggregates: %{n: 1}}]} =
             Group
             |> Ash.Query.filter(id == ^group.id)
             |> Ash.Query.aggregate(:n, :sum, :orgs, field: :notes_count, tenant: org.id)
             |> Ash.read()
  end

  test "no tenant is required of a field aggregate under a read that bypasses multitenancy", %{
    group: group
  } do
    assert {:ok, [%{total_notes: 1}]} =
             Group
             |> Ash.Query.filter(id == ^group.id)
             |> Ash.Query.for_read(:bypass_all_read)
             |> Ash.Query.load(:total_notes)
             |> Ash.read()
  end

  test "no tenant is required of the aggregates in a loaded aggregate's filter or sort under a read that bypasses multitenancy",
       %{group: group} do
    query = Group |> Ash.Query.filter(id == ^group.id) |> Ash.Query.for_read(:bypass_all_read)

    assert {:ok, [%{orgs_with_notes: 1}]} =
             query |> Ash.Query.load(:orgs_with_notes) |> Ash.read()

    assert {:ok, [%{org_with_most_notes: "org"}]} =
             query |> Ash.Query.load(:org_with_most_notes) |> Ash.read()
  end
end
