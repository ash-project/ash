# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Actions.AggregateFieldTenantTest do
  @moduledoc false
  use ExUnit.Case, async: true

  require Ash.Expr
  require Ash.Query

  # A calculation that builds its expression from the actor. It counts the notes for an actor
  # who counts them, and uses no aggregate for any other.
  defmodule NotesForActor do
    @moduledoc false
    use Ash.Resource.Calculation

    @impl true
    def expression(_opts, %{actor: %{counts_notes?: true}}), do: expr(notes_count)
    def expression(_opts, %{actor: %{counts_notes?: false}}), do: expr(0)
  end

  defmodule NotesCount do
    @moduledoc false
    use Ash.Resource.Calculation

    @impl true
    def load(_query, _opts, _context), do: [:notes_count]

    @impl true
    def calculate(records, _opts, _context), do: Enum.map(records, & &1.notes_count)
  end

  # A domain that refuses a read with `authorize?: false`.
  defmodule AuthorizesAlways do
    @moduledoc false
    use Ash.Domain, validate_config_inclusion?: false

    resources do
      allow_unregistered? true
    end

    authorization do
      authorize :always
    end
  end

  defmodule Reply do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Actions.AggregateFieldTenantTest.AuthorizesAlways,
      data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    actions do
      defaults [:read, create: [:topic_id]]
    end

    attributes do
      uuid_primary_key :id
      attribute :topic_id, :uuid, public?: true
    end
  end

  defmodule Topic do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Actions.AggregateFieldTenantTest.AuthorizesAlways,
      data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    multitenancy do
      strategy :attribute
      attribute :tenant_id
    end

    actions do
      defaults [:read, create: []]
    end

    attributes do
      uuid_primary_key :id
      attribute :tenant_id, :string, public?: true
    end

    relationships do
      has_many :replies, Ash.Test.Actions.AggregateFieldTenantTest.Reply,
        public?: true,
        destination_attribute: :topic_id
    end

    aggregates do
      count :replies_count, :replies, public?: true
    end

    calculations do
      calculate :replies_calc, :integer, expr(replies_count + 0), public?: true
    end
  end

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

      # Aggregates that use a calculation over such an aggregate as a field and in a sort.
      sum :total_notes_calc, :orgs, :notes_calc, public?: true
      first :org_with_most_notes_calc, :orgs, :name, public?: true, sort: [notes_calc: :desc]

      # Aggregates that use a calculation that builds its expression from the actor.
      sum :total_notes_for_actor, :orgs, :notes_for_actor, public?: true

      first :org_with_most_notes_for_actor, :orgs, :name,
        public?: true,
        sort: [notes_for_actor: :desc]
    end

    calculations do
      calculate :total_notes_twice, :integer, expr(total_notes * 2), public?: true

      calculate :total_notes_for_actor_twice,
                :integer,
                expr(total_notes_for_actor * 2),
                public?: true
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

    calculations do
      # Calculations that use an aggregate over a multitenant resource: by name, inline, and
      # through another calculation.
      calculate :notes_calc, :integer, expr(notes_count + 0), public?: true
      calculate :inline_notes_calc, :integer, expr(count(notes)), public?: true
      calculate :nested_notes_calc, :integer, expr(notes_calc + 0), public?: true

      # A calculation with no expression, which loads the aggregate it needs itself.
      calculate :module_notes_calc, :integer, NotesCount, public?: true

      calculate :notes_calc_with_argument, :integer, expr(notes_count + ^arg(:add)) do
        public? true
        argument :add, :integer, allow_nil?: false
      end

      calculate :untenanted_calc,
                :integer,
                expr(global_notes_count + allow_global_count + bypass_count),
                public?: true

      calculate :notes_for_actor,
                :integer,
                Ash.Test.Actions.AggregateFieldTenantTest.NotesForActor,
                public?: true

      calculate :notes_for_actor_calc, :integer, expr(notes_for_actor + 0), public?: true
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

  for calculation <- [:notes_calc, :inline_notes_calc, :nested_notes_calc] do
    test "loading or sorting on #{calculation}, which uses such an aggregate, requires a tenant",
         %{org: org} do
      by_org = Ash.Query.filter(Org, id == ^org.id)

      for query <- [
            Ash.Query.load(by_org, unquote(calculation)),
            Ash.Query.sort(by_org, [{unquote(calculation), :desc}])
          ] do
        assert [[unquote(calculation), _aggregate]] =
                 query |> Ash.read() |> tenant_required_paths()

        assert {:ok, [_]} = Ash.read(query, tenant: org.id)
      end

      assert {:ok, [%{unquote(calculation) => 1}]} =
               by_org |> Ash.Query.load(unquote(calculation)) |> Ash.read(tenant: org.id)
    end
  end

  test "a calculation with an argument, or one that is not on the resource, requires the tenant of its aggregates",
       %{org: org} do
    by_org = Ash.Query.filter(Org, id == ^org.id)

    with_argument = Ash.Query.load(by_org, notes_calc_with_argument: %{add: 1})

    assert [[:notes_calc_with_argument, :notes_count]] =
             with_argument |> Ash.read() |> tenant_required_paths()

    assert {:ok, [%{notes_calc_with_argument: 2}]} = Ash.read(with_argument, tenant: org.id)

    ad_hoc = Ash.Query.calculate(by_org, :c, :integer, Ash.Expr.expr(notes_count + 0))

    assert [[:c, :notes_count]] = ad_hoc |> Ash.read() |> tenant_required_paths()
    assert {:ok, [%{calculations: %{c: 1}}]} = Ash.read(ad_hoc, tenant: org.id)
  end

  test "a calculation over a stacked aggregate requires the tenant of its field aggregate", %{
    group: group,
    org: org
  } do
    query = Group |> Ash.Query.filter(id == ^group.id) |> Ash.Query.load(:total_notes_twice)

    assert [[:total_notes_twice, :total_notes]] = query |> Ash.read() |> tenant_required_paths()
    assert {:ok, [%{total_notes_twice: 2}]} = Ash.read(query, tenant: org.id)
  end

  test "an aggregate over such a calculation requires a tenant", %{group: group, org: org} do
    by_org = Ash.Query.filter(Org, id == ^org.id)

    for aggregate <- [
          {:n, :sum, field: :notes_calc},
          {:n, :sum, expr: Ash.Expr.expr(notes_count + 0), expr_type: :integer}
        ] do
      assert [[:n]] = by_org |> Ash.aggregate(aggregate) |> tenant_required_paths()
      assert {:ok, %{n: 1}} = Ash.aggregate(by_org, aggregate, tenant: org.id)
    end

    by_group = Ash.Query.filter(Group, id == ^group.id)

    for {aggregate, value} <- [total_notes_calc: 1, org_with_most_notes_calc: "org"] do
      query = Ash.Query.load(by_group, aggregate)

      assert [[^aggregate | _]] = query |> Ash.read() |> tenant_required_paths()
      assert {:ok, [%{^aggregate => ^value}]} = Ash.read(query, tenant: org.id)
    end
  end

  test "no tenant is required of a calculation that uses aggregates that need none", %{org: org} do
    by_org = Ash.Query.filter(Org, id == ^org.id)

    assert {:ok, [%{untenanted_calc: 3}]} =
             by_org |> Ash.Query.load(:untenanted_calc) |> Ash.read()

    assert {:ok, [_]} = by_org |> Ash.Query.sort(untenanted_calc: :desc) |> Ash.read()
    assert {:ok, %{n: 3}} = Ash.aggregate(by_org, {:n, :sum, field: :untenanted_calc})
  end

  test "distinct and distinct_sort on an aggregate over a multitenant resource require a tenant",
       %{org: org} do
    by_org = Ash.Query.filter(Org, id == ^org.id)

    for query <- [
          Ash.Query.distinct(by_org, :notes_count),
          by_org |> Ash.Query.distinct(:name) |> Ash.Query.distinct_sort(notes_count: :desc)
        ] do
      assert [_ | _] = query |> Ash.read() |> tenant_required_paths()
      assert {:ok, [_]} = Ash.read(query, tenant: org.id)
    end
  end

  test "an aggregate over a multitenant resource in a combination requires a tenant", %{org: org} do
    by_org = Ash.Expr.expr(id == ^org.id)

    for combination <- [
          Ash.Query.Combination.base(filter: Ash.Expr.expr(id == ^org.id and notes_count == 1)),
          Ash.Query.Combination.base(filter: by_org, sort: [notes_count: :desc]),
          # A combination keeps its sort as it was given, so a field in it can have no
          # direction, or be named by a string.
          Ash.Query.Combination.base(filter: by_org, sort: [:notes_count]),
          Ash.Query.Combination.base(filter: by_org, sort: [{"notes_count", :desc}]),
          Ash.Query.Combination.base(filter: by_org, sort: "-notes_count"),
          Ash.Query.Combination.base(
            filter: by_org,
            calculations: %{notes: Ash.Expr.calc(notes_count, type: :integer)}
          )
        ] do
      query = Ash.Query.combination_of(Org, [combination])

      assert [_ | _] = query |> Ash.read() |> tenant_required_paths()
      assert {:ok, [_]} = Ash.read(query, tenant: org.id)
    end
  end

  test "an aggregate over a multitenant resource in a combination requires a tenant to count", %{
    org: org
  } do
    by_org = Ash.Expr.expr(id == ^org.id)

    for sort <- [[notes_count: :desc], [:notes_count], [{"notes_count", :desc}]] do
      query =
        Ash.Query.combination_of(Org, [Ash.Query.Combination.base(filter: by_org, sort: sort)])

      assert [_ | _] = query |> Ash.count() |> tenant_required_paths()
      assert {:ok, 1} = Ash.count(query, tenant: org.id)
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

  test "an aggregate's own tenant is the tenant of the aggregates in its filter and sort", %{
    group: group,
    org: org
  } do
    by_group = Ash.Query.filter(Group, id == ^group.id)

    assert {:ok, [%{aggregates: %{n: 1}}]} =
             by_group
             |> Ash.Query.aggregate(:n, :count, :orgs,
               query: [filter: Ash.Expr.expr(notes_count == 1)],
               tenant: org.id
             )
             |> Ash.read()

    assert {:ok, [%{aggregates: %{n: "org"}}]} =
             by_group
             |> Ash.Query.aggregate(:n, :first, :orgs,
               field: :name,
               query: [sort: [notes_count: :desc]],
               tenant: org.id
             )
             |> Ash.read()
  end

  # The ETS data layer loads the field of an aggregate in the aggregate's tenant itself. A data
  # layer that computes the field in its own query, as AshPostgres does, reads the tenant from
  # the field it is given.
  test "an aggregate's own tenant is given to its field aggregate", %{org: org} do
    for field <- [:notes_count, :notes_calc] do
      {:ok, aggregate} =
        Ash.Query.Aggregate.new(Group, :n, :sum, path: [:orgs], field: field, tenant: org.id)

      aggregate =
        Ash.Actions.Read.add_calc_context(aggregate, nil, false, nil, nil, Ash.Test.Domain, Group)

      assert aggregate.field.context.tenant == org.id
    end
  end

  describe "an aggregate that is given a tenant" do
    # A second org in the group, with two notes in its tenant: the first org has one note in its
    # tenant, so every aggregate below has a different value in each tenant.
    setup %{group: group, org: org} do
      other_org = Ash.create!(Org, %{name: "other org", group_id: group.id})

      for body <- ["first", "second"] do
        Ash.create!(Note, %{body: body, org_id: other_org.id}, tenant: other_org.id)
      end

      %{
        by_org: Ash.Query.filter(Org, id == ^org.id),
        by_group: Ash.Query.filter(Group, id == ^group.id),
        tenant: org.id,
        other_tenant: other_org.id
      }
    end

    test "is read in its tenant when the read has another tenant", context do
      %{by_org: by_org, by_group: by_group, tenant: tenant, other_tenant: other_tenant} = context

      assert {:ok, [%{aggregates: %{n: 1}}]} =
               by_org
               |> Ash.Query.aggregate(:n, :count, :notes, tenant: tenant)
               |> Ash.read(tenant: other_tenant)

      assert {:ok, [%{aggregates: %{n: 1}}]} =
               by_group
               |> Ash.Query.aggregate(:n, :count, [:orgs, :notes], tenant: tenant)
               |> Ash.read(tenant: other_tenant)
    end

    test "keeps its tenant next to an aggregate with another tenant", context do
      %{by_group: by_group, tenant: tenant, other_tenant: other_tenant} = context

      query =
        by_group
        |> Ash.Query.aggregate(:n, :count, [:orgs, :notes], tenant: tenant)
        |> Ash.Query.aggregate(:other, :count, [:orgs, :notes], tenant: other_tenant)

      for opts <- [[], [tenant: tenant], [tenant: other_tenant]] do
        assert {:ok, [%{aggregates: %{n: 1, other: 2}}]} = Ash.read(query, opts)
      end
    end

    test "has its field read in its tenant when the read has another tenant", context do
      %{by_group: by_group, tenant: tenant, other_tenant: other_tenant} = context

      for field <- [:notes_count, :notes_calc, :module_notes_calc] do
        assert {:ok, [%{aggregates: %{n: 1}}]} =
                 by_group
                 |> Ash.Query.aggregate(:n, :sum, :orgs, field: field, tenant: tenant)
                 |> Ash.read(tenant: other_tenant)
      end
    end

    test "has its filter read in its tenant", context do
      %{by_group: by_group, tenant: tenant, other_tenant: other_tenant} = context

      for filter <- [Ash.Expr.expr(notes_count == 1), Ash.Expr.expr(notes_calc == 1)],
          opts <- [[], [tenant: other_tenant]] do
        assert {:ok, [%{aggregates: %{n: 1}}]} =
                 by_group
                 |> Ash.Query.aggregate(:n, :count, :orgs,
                   query: [filter: filter],
                   tenant: tenant
                 )
                 |> Ash.read(opts)
      end
    end

    test "has its sort read in its tenant", context do
      %{by_group: by_group, tenant: tenant, other_tenant: other_tenant} = context

      for sort <- [:notes_count, :notes_calc], opts <- [[], [tenant: other_tenant]] do
        assert {:ok, [%{aggregates: %{n: "org"}}]} =
                 by_group
                 |> Ash.Query.aggregate(:n, :first, :orgs,
                   field: :name,
                   query: [sort: [{sort, :desc}]],
                   tenant: tenant
                 )
                 |> Ash.read(opts)
      end
    end

    test "has its field read in its tenant by Ash.aggregate", context do
      %{group: group, tenant: tenant, other_tenant: other_tenant} = context
      query = Ash.Query.filter(Org, group_id == ^group.id)

      for field <- [:notes_count, :notes_calc, :module_notes_calc],
          opts <- [[], [tenant: other_tenant]] do
        assert {:ok, %{n: 1}} =
                 Ash.aggregate(query, {:n, :sum, field: field, tenant: tenant}, opts)
      end
    end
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

  test "no tenant is required of the aggregates in a calculation under a read that bypasses multitenancy",
       %{group: group} do
    query = Group |> Ash.Query.filter(id == ^group.id) |> Ash.Query.for_read(:bypass_all_read)

    assert {:ok, [%{total_notes_twice: 2}]} =
             query |> Ash.Query.load(:total_notes_twice) |> Ash.read()

    assert {:ok, [%{total_notes_calc: 1}]} =
             query |> Ash.Query.load(:total_notes_calc) |> Ash.read()

    assert {:ok, [%{org_with_most_notes_calc: "org"}]} =
             query |> Ash.Query.load(:org_with_most_notes_calc) |> Ash.read()
  end

  describe "a calculation that builds its expression from the actor" do
    test "is given the actor where the tenants are required", %{group: group, org: org} do
      # The calculation uses no aggregate for this actor, so nothing here needs a tenant.
      actor = %{counts_notes?: false}
      by_org = Ash.Query.filter(Org, id == ^org.id)
      by_group = Ash.Query.filter(Group, id == ^group.id)

      assert {:ok, 1} = by_org |> Ash.Query.sort(:notes_for_actor) |> Ash.count(actor: actor)
      assert {:ok, 1} = by_org |> Ash.Query.load(:notes_for_actor) |> Ash.count(actor: actor)

      assert {:ok, [_]} =
               by_org |> Ash.Query.sort(:notes_for_actor_calc) |> Ash.read(actor: actor)

      for field <- [
            :total_notes_for_actor,
            :org_with_most_notes_for_actor,
            :total_notes_for_actor_twice
          ] do
        assert {:ok, [_]} = by_group |> Ash.Query.sort(field) |> Ash.read(actor: actor)
      end

      assert {:ok, [%{total_notes_for_actor_twice: 0}]} =
               by_group |> Ash.Query.load(:total_notes_for_actor_twice) |> Ash.read(actor: actor)
    end

    test "requires the tenant of the aggregate it uses for the actor", %{org: org} do
      actor = %{counts_notes?: true}
      sorted = Org |> Ash.Query.filter(id == ^org.id) |> Ash.Query.sort(:notes_for_actor)

      assert [[:notes_for_actor, :notes_count]] =
               sorted |> Ash.read(actor: actor) |> tenant_required_paths()

      assert [[:notes_for_actor, :notes_count]] =
               sorted |> Ash.count(actor: actor) |> tenant_required_paths()

      assert {:ok, [_]} = Ash.read(sorted, actor: actor, tenant: org.id)
      assert {:ok, 1} = Ash.count(sorted, actor: actor, tenant: org.id)
    end
  end

  describe "an aggregate in a domain that always authorizes" do
    # The read requires the tenant of each aggregate that it uses. The query that it builds to find
    # that tenant is never run, so the domain must not refuse it.
    test "a calculation over it is loaded, filtered on and sorted on" do
      opts = [tenant: "tenant", actor: %{id: Ash.UUID.generate()}]

      assert {:ok, []} = Topic |> Ash.Query.load(:replies_calc) |> Ash.read(opts)
      assert {:ok, []} = Topic |> Ash.Query.filter(replies_calc == 1) |> Ash.read(opts)
      assert {:ok, []} = Topic |> Ash.Query.sort(:replies_calc) |> Ash.read(opts)
    end

    test "it is loaded, filtered on and sorted on" do
      opts = [tenant: "tenant", actor: %{id: Ash.UUID.generate()}]

      assert {:ok, []} = Topic |> Ash.Query.load(:replies_count) |> Ash.read(opts)
      assert {:ok, []} = Topic |> Ash.Query.filter(replies_count == 1) |> Ash.read(opts)
      assert {:ok, []} = Topic |> Ash.Query.sort(:replies_count) |> Ash.read(opts)
    end

    test "a calculation over it is still refused when the read is not authorized" do
      actor = %{id: Ash.UUID.generate()}

      assert_raise Ash.Error.Forbidden.DomainRequiresAuthorization, fn ->
        Topic
        |> Ash.Query.load(:replies_calc)
        |> Ash.read!(tenant: "tenant", actor: actor, authorize?: false)
      end
    end
  end
end
