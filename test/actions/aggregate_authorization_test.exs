# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Actions.AggregateAuthorizationTest do
  @moduledoc false
  use ExUnit.Case, async: true

  require Ash.Expr
  require Ash.Query

  alias __MODULE__.{Doc, Group, Memo, Mixed, Note, Org, Owned, Page, Secret}

  defmodule Group do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private? true
    end

    actions do
      defaults [:read, create: [:name]]
    end

    policies do
      policy always() do
        authorize_if always()
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
    end

    relationships do
      has_many :orgs, Ash.Test.Actions.AggregateAuthorizationTest.Org, public?: true
    end

    aggregates do
      sum :total_secrets, :orgs, :secrets_count, public?: true

      # The join filter uses an aggregate over notes, which only their owner can read.
      count :docs_of_orgs_with_notes, [:orgs, :docs] do
        public? true
        join_filter :orgs, expr(docs_with_notes > 0)
      end
    end
  end

  defmodule Org do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private? true
    end

    actions do
      defaults [:read, create: [:name, :owner, :code, :group_id]]

      read :by_owner do
        argument :owner, :string, allow_nil?: false
      end

      read :by_context
    end

    policies do
      policy action([:read, :create]) do
        authorize_if always()
      end

      policy action(:by_owner) do
        authorize_if expr(owner == ^arg(:owner))
      end

      policy action(:by_context) do
        authorize_if expr(owner == ^context(:owner))
      end
    end

    field_policies do
      field_policy :code do
        forbid_if always()
      end

      field_policy :* do
        authorize_if always()
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
      attribute :owner, :string, public?: true
      attribute :code, :string, public?: true
    end

    relationships do
      belongs_to :group, Ash.Test.Actions.AggregateAuthorizationTest.Group,
        public?: true,
        attribute_public?: true

      has_many :secrets, Ash.Test.Actions.AggregateAuthorizationTest.Secret, public?: true
      has_many :docs, Ash.Test.Actions.AggregateAuthorizationTest.Doc, public?: true
    end

    aggregates do
      count :secrets_count, :secrets, public?: true

      # Aggregates that read secrets on the way to something else, and with no relationship.
      count :secret_parts_count, [:secrets, :parts], public?: true
      count :all_secrets_count, Ash.Test.Actions.AggregateAuthorizationTest.Secret, public?: true

      # The filter and the sort use aggregates over notes, which only their owner can read.
      count :docs_with_notes, :docs, public?: true, filter: expr(notes_count > 0)

      sum :loaded_notes_total, :docs, :loaded_notes_count, public?: true
      sum :hidden_notes_total, :docs, :hidden_notes_count, public?: true

      first :doc_with_most_notes, :docs, :title,
        public?: true,
        sort: [notes_count: :desc, title: :asc]

      first :doc_with_best_notes_score, :docs, :title,
        public?: true,
        sort: [notes_score: :desc, title: :asc]
    end
  end

  # A read check that passes an admin outright and otherwise can only be decided against the
  # records, of which it keeps none.
  defmodule KeepsNone do
    @moduledoc false
    use Ash.Policy.Check

    def describe(_), do: "admins, or none of the records"
    def strict_check(%{admin: true}, _authorizer, _opts), do: {:ok, true}
    def strict_check(_actor, _authorizer, _opts), do: {:ok, :unknown}
    def check(_actor, _records, _authorizer, _opts), do: []
  end

  # Read only through a runtime check that keeps no record: reading returns nothing, and
  # loading an aggregate over it is forbidden.
  defmodule Secret do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private? true
    end

    actions do
      defaults [:read, create: [:org_id]]
    end

    policies do
      policy action_type(:read) do
        access_type :runtime
        authorize_if Ash.Test.Actions.AggregateAuthorizationTest.KeepsNone
      end

      policy action_type(:create) do
        authorize_if always()
      end
    end

    attributes do
      uuid_primary_key :id
    end

    relationships do
      belongs_to :org, Ash.Test.Actions.AggregateAuthorizationTest.Org,
        public?: true,
        attribute_public?: true

      has_many :parts, Ash.Test.Actions.AggregateAuthorizationTest.Part, public?: true
    end
  end

  # Read only through a filter and a runtime check together: the filter keeps two of its three
  # rows, and the runtime check none.
  defmodule Mixed do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private? true
    end

    actions do
      defaults [:read, create: [:name]]
    end

    policies do
      policy action_type(:read) do
        authorize_if expr(name != "filtered")
      end

      policy action_type(:read) do
        access_type :runtime
        authorize_if Ash.Test.Actions.AggregateAuthorizationTest.KeepsNone
      end

      policy action_type(:create) do
        authorize_if always()
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
    end
  end

  # Read through `access_type :runtime` policies made of filter checks. `:read` has one check,
  # which a filter decides completely. `:own_or_shared` has two, either of which is enough, so
  # they are checked against the records that were read.
  defmodule Owned do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private? true
    end

    actions do
      defaults create: [:name, :owner_id]

      read :read do
        primary? true
        pagination offset?: true, required?: false
      end

      read :own_or_shared do
        pagination offset?: true, required?: false, countable: :by_default
      end
    end

    policies do
      policy action(:read) do
        access_type :runtime
        authorize_if expr(owner_id == ^actor(:id))
      end

      policy action(:own_or_shared) do
        access_type :runtime
        authorize_if expr(owner_id == ^actor(:id))
        authorize_if expr(name == "shared")
      end

      policy action_type(:create) do
        authorize_if always()
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
      attribute :owner_id, :uuid, public?: true
    end
  end

  # A calculation with no expression, which loads the aggregate it returns.
  defmodule LoadedNotesCount do
    @moduledoc false
    use Ash.Resource.Calculation

    def load(_query, _opts, _context), do: [:notes_count]
    def calculate(records, _opts, _context), do: Enum.map(records, & &1.notes_count)
  end

  # Anyone can read a doc. Its notes can only be read by their owner.
  defmodule Doc do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private? true
    end

    actions do
      defaults [:read, :destroy, create: [:title, :org_id], update: [:title]]
    end

    policies do
      policy always() do
        authorize_if always()
      end
    end

    field_policies do
      field_policy :hidden_notes_count do
        forbid_if always()
      end

      field_policy :* do
        authorize_if always()
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :title, :string, public?: true
    end

    relationships do
      belongs_to :org, Ash.Test.Actions.AggregateAuthorizationTest.Org,
        public?: true,
        attribute_public?: true

      has_many :notes, Ash.Test.Actions.AggregateAuthorizationTest.Note, public?: true

      has_many :notes_through_action, Ash.Test.Actions.AggregateAuthorizationTest.Note,
        public?: true,
        read_action: :relationship_read
    end

    calculations do
      calculate :notes_score, :integer, expr(notes_count * 2), public?: true

      calculate :loaded_notes_count,
                :integer,
                Ash.Test.Actions.AggregateAuthorizationTest.LoadedNotesCount,
                public?: true

      # The same calculation, hidden from everyone by a field policy.
      calculate :hidden_notes_count,
                :integer,
                Ash.Test.Actions.AggregateAuthorizationTest.LoadedNotesCount,
                public?: true

      # Aggregates inside a list and inside a map.
      calculate :note_bodies, :string, expr(string_join([first_note_body], ",")), public?: true
      calculate :notes_summary, :map, expr(%{count: notes_count}), public?: true
    end

    aggregates do
      count :notes_count, :notes, public?: true
      first :first_note_body, :notes, :body, public?: true

      # The aggregate reads with one action and its relationship with another.
      count :notes_count_other_action, :notes_through_action do
        public? true
        read_action :aggregate_read
      end

      # The relationship in the middle of the path has a read action.
      count :attachments_count, [:notes_through_action, :attachments], public?: true
    end
  end

  defmodule Note do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private? true
    end

    actions do
      defaults [:read, create: [:body, :owner_id, :doc_id]]

      read :relationship_read
      read :aggregate_read
    end

    policies do
      policy action_type(:read) do
        authorize_if expr(owner_id == ^actor(:id))
      end

      policy action_type(:create) do
        authorize_if always()
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :body, :string, public?: true
      attribute :owner_id, :uuid, public?: true
    end

    relationships do
      belongs_to :doc, Ash.Test.Actions.AggregateAuthorizationTest.Doc,
        public?: true,
        attribute_public?: true

      has_many :attachments, Ash.Test.Actions.AggregateAuthorizationTest.Attachment, public?: true
    end

    aggregates do
      count :all_notes_count, Ash.Test.Actions.AggregateAuthorizationTest.Note, public?: true
      count :all_memos_count, Ash.Test.Actions.AggregateAuthorizationTest.Memo, public?: true
    end
  end

  # Anyone can read a memo that is not a draft.
  defmodule Memo do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private? true
    end

    actions do
      defaults [:read, create: [:body]]
    end

    policies do
      policy action_type(:read) do
        authorize_if expr(body != "draft")
      end

      policy action_type(:create) do
        authorize_if always()
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :body, :string, public?: true
    end
  end

  defmodule Attachment do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private? true
    end

    actions do
      defaults [:read, create: [:note_id]]
    end

    policies do
      policy always() do
        authorize_if always()
      end
    end

    attributes do
      uuid_primary_key :id
    end

    relationships do
      belongs_to :note, Ash.Test.Actions.AggregateAuthorizationTest.Note,
        public?: true,
        attribute_public?: true
    end
  end

  defmodule Part do
    @moduledoc false
    use Ash.Resource, domain: Ash.Test.Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    actions do
      defaults [:read, create: [:secret_id]]
    end

    attributes do
      uuid_primary_key :id
    end

    relationships do
      belongs_to :secret, Ash.Test.Actions.AggregateAuthorizationTest.Secret,
        public?: true,
        attribute_public?: true
    end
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

  defmodule Page do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Actions.AggregateAuthorizationTest.AuthorizesAlways,
      data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    actions do
      defaults [:read, create: [:title]]
    end

    attributes do
      uuid_primary_key :id
      attribute :title, :string, public?: true
    end

    calculations do
      calculate :title_length, :integer, expr(string_length(title)), public?: true
    end
  end

  setup do
    owner = %{id: Ash.UUID.generate()}
    other = %{id: Ash.UUID.generate()}

    group = Ash.create!(Group, %{name: "group"}, authorize?: false)

    org =
      Ash.create!(Org, %{name: "org", owner: "o", code: "c", group_id: group.id},
        authorize?: false
      )

    for _ <- 1..3, do: Ash.create!(Secret, %{org_id: org.id}, authorize?: false)

    # Sorts before "doc" by title, and after it by notes for those who can read the note.
    Ash.create!(Doc, %{title: "a doc without notes", org_id: org.id}, authorize?: false)
    doc = Ash.create!(Doc, %{title: "doc", org_id: org.id}, authorize?: false)

    note =
      Ash.create!(Note, %{body: "note", owner_id: owner.id, doc_id: doc.id}, authorize?: false)

    Ash.create!(Attachment, %{note_id: note.id}, authorize?: false)

    %{group: group, org: org, doc: doc, owner: owner, other: other}
  end

  describe "a field aggregate whose read policy cannot be a filter" do
    test "is forbidden on a stacked aggregate, as loading it is", %{group: group, org: org} do
      actor = %{id: 1}

      assert {:ok, []} = Ash.read(Secret, actor: actor)

      assert {:error, %Ash.Error.Forbidden{}} =
               Org
               |> Ash.Query.filter(id == ^org.id)
               |> Ash.Query.load(:secrets_count)
               |> Ash.read(actor: actor)

      assert {:error, %Ash.Error.Forbidden{}} =
               Group
               |> Ash.Query.filter(id == ^group.id)
               |> Ash.Query.load(:total_secrets)
               |> Ash.read(actor: actor)
    end

    test "is forbidden on Ash.aggregate, as loading it is", %{group: group, org: org} do
      actor = %{id: 1}

      assert {:error, %Ash.Error.Forbidden{}} =
               Org
               |> Ash.Query.filter(id == ^org.id)
               |> Ash.aggregate({:n, :sum, field: :secrets_count}, actor: actor)

      assert {:error, %Ash.Error.Forbidden{}} =
               Group
               |> Ash.Query.filter(id == ^group.id)
               |> Ash.sum(:total_secrets, actor: actor)
    end

    test "is forbidden when sorting or filtering on a stacked aggregate", %{group: group} do
      actor = %{id: 1}
      query = Ash.Query.filter(Group, id == ^group.id)

      assert {:error, %Ash.Error.Forbidden{}} =
               query |> Ash.Query.sort(total_secrets: :asc) |> Ash.read(actor: actor)

      assert {:error, %Ash.Error.Forbidden{}} =
               query |> Ash.Query.filter(total_secrets > 0) |> Ash.read(actor: actor)
    end
  end

  describe "an aggregate that reads a resource whose read policy cannot be a filter" do
    test "is forbidden when it reads the resource on the way to another", %{org: org} do
      assert {:error, %Ash.Error.Forbidden{}} =
               Org
               |> Ash.Query.filter(id == ^org.id)
               |> Ash.Query.load(:secret_parts_count)
               |> Ash.read(actor: %{id: 1})
    end

    test "is forbidden when it reads the resource with no relationship", %{org: org} do
      assert {:error, %Ash.Error.Forbidden{}} =
               Org
               |> Ash.Query.filter(id == ^org.id)
               |> Ash.Query.load(:all_secrets_count)
               |> Ash.read(actor: %{id: 1})
    end

    test "is forbidden as the field of Ash.aggregate", %{org: org} do
      query = Ash.Query.filter(Org, id == ^org.id)

      for field <- [:secret_parts_count, :all_secrets_count] do
        assert {:error, %Ash.Error.Forbidden{}} = Ash.sum(query, field, actor: %{id: 1})
      end
    end
  end

  describe "an aggregate used in another aggregate's filter" do
    test "counts only the related rows the actor can read", %{
      org: org,
      owner: owner,
      other: other
    } do
      query = Org |> Ash.Query.filter(id == ^org.id) |> Ash.Query.load(:docs_with_notes)

      assert %{docs_with_notes: 1} = Ash.read_one!(query, actor: owner)
      assert %{docs_with_notes: 0} = Ash.read_one!(query, actor: other)
    end

    test "is authorized when the outer aggregate is filtered on", %{org: org, other: other} do
      assert [] =
               Org
               |> Ash.Query.filter(id == ^org.id and docs_with_notes > 0)
               |> Ash.read!(actor: other)
    end

    test "is authorized when the outer aggregate is the field of Ash.aggregate", %{
      org: org,
      owner: owner,
      other: other
    } do
      query = Ash.Query.filter(Org, id == ^org.id)

      assert Ash.sum!(query, :docs_with_notes, actor: owner) == 1
      assert Ash.sum!(query, :docs_with_notes, actor: other) == 0
    end

    test "is authorized when the outer aggregate is built for the query", %{
      org: org,
      owner: owner,
      other: other
    } do
      query =
        Org
        |> Ash.Query.filter(id == ^org.id)
        |> Ash.Query.aggregate(:n, :count, :docs, query: [filter: Ash.Expr.expr(notes_count > 0)])

      assert %{aggregates: %{n: 1}} = Ash.read_one!(query, actor: owner)
      assert %{aggregates: %{n: 0}} = Ash.read_one!(query, actor: other)
    end
  end

  describe "an aggregate used in another aggregate's sort" do
    test "sorts by the related rows the actor can read", %{org: org, owner: owner, other: other} do
      query = Org |> Ash.Query.filter(id == ^org.id) |> Ash.Query.load(:doc_with_most_notes)

      assert %{doc_with_most_notes: "doc"} = Ash.read_one!(query, actor: owner)
      assert %{doc_with_most_notes: "a doc without notes"} = Ash.read_one!(query, actor: other)
    end

    test "is authorized when the outer aggregate is filtered on", %{org: org, other: other} do
      assert [] =
               Org
               |> Ash.Query.filter(id == ^org.id and doc_with_most_notes == "doc")
               |> Ash.read!(actor: other)
    end

    test "is authorized inside a calculation that is sorted on", %{
      org: org,
      owner: owner,
      other: other
    } do
      query =
        Org |> Ash.Query.filter(id == ^org.id) |> Ash.Query.load(:doc_with_best_notes_score)

      assert %{doc_with_best_notes_score: "doc"} = Ash.read_one!(query, actor: owner)

      assert %{doc_with_best_notes_score: "a doc without notes"} =
               Ash.read_one!(query, actor: other)

      assert %{doc_with_best_notes_score: "doc"} = Ash.read_one!(query, authorize?: false)
    end
  end

  describe "an aggregate inside a list, a map or a custom expression" do
    test "is authorized in a filter", %{doc: doc, owner: owner, other: other} do
      query = Ash.Query.filter(Doc, id == ^doc.id and 1 in [notes_count])

      assert [_] = Ash.read!(query, actor: owner)
      assert [] = Ash.read!(query, actor: other)
    end

    test "is authorized in a calculation", %{doc: doc, owner: owner, other: other} do
      query =
        Doc
        |> Ash.Query.filter(id == ^doc.id)
        |> Ash.Query.load([:note_bodies, :notes_summary])

      assert %{note_bodies: "note", notes_summary: %{count: 1}} =
               Ash.read_one!(query, actor: owner)

      assert %{note_bodies: "", notes_summary: %{count: 0}} = Ash.read_one!(query, actor: other)
    end

    test "is authorized in the argument of a custom expression", %{
      doc: doc,
      owner: owner,
      other: other
    } do
      query =
        Ash.Query.filter(Doc, id == ^doc.id and jaro_distance(first_note_body, "note") == 1.0)

      assert [_] = Ash.read!(query, actor: owner)
      assert [] = Ash.read!(query, actor: other)
    end

    test "is authorized in another aggregate's filter", %{org: org, owner: owner, other: other} do
      query =
        Org
        |> Ash.Query.filter(id == ^org.id)
        |> Ash.Query.aggregate(:n, :count, :docs,
          query: [filter: Ash.Expr.expr(1 in [notes_count])]
        )

      assert %{aggregates: %{n: 1}} = Ash.read_one!(query, actor: owner)
      assert %{aggregates: %{n: 0}} = Ash.read_one!(query, actor: other)
    end

    test "is authorized in the filter of an aggregate requested from Ash.aggregate", %{
      doc: doc,
      owner: owner,
      other: other
    } do
      query = Ash.Query.filter(Doc, id == ^doc.id)
      aggregate = {:n, :count, query: Ash.Query.filter(Doc, 1 in [notes_count])}

      assert Ash.aggregate!(query, aggregate, actor: owner).n == 1
      assert Ash.aggregate!(query, aggregate, actor: other).n == 0
    end
  end

  describe "an aggregate used in another aggregate's join filter" do
    test "joins only through the related rows the actor can read", %{
      group: group,
      owner: owner,
      other: other
    } do
      query =
        Group |> Ash.Query.filter(id == ^group.id) |> Ash.Query.load(:docs_of_orgs_with_notes)

      assert %{docs_of_orgs_with_notes: 2} = Ash.read_one!(query, actor: owner)
      assert %{docs_of_orgs_with_notes: 0} = Ash.read_one!(query, actor: other)
    end
  end

  describe "an aggregate used in a read's distinct or distinct_sort" do
    test "tells apart only the related rows the actor can read", %{
      org: org,
      owner: owner,
      other: other
    } do
      query = Doc |> Ash.Query.filter(org_id == ^org.id) |> Ash.Query.distinct(:notes_count)

      assert [_, _] = Ash.read!(query, actor: owner)
      assert [_] = Ash.read!(query, actor: other)
    end

    test "sorts by the related rows the actor can read", %{org: org, owner: owner, other: other} do
      query =
        Doc
        |> Ash.Query.filter(org_id == ^org.id)
        |> Ash.Query.distinct(:org_id)
        |> Ash.Query.distinct_sort(notes_count: :desc, title: :asc)

      assert [%{title: "doc"}] = Ash.read!(query, actor: owner)
      assert [%{title: "a doc without notes"}] = Ash.read!(query, actor: other)
    end
  end

  describe "an aggregate used in a combination" do
    test "is authorized in the combination's filter", %{doc: doc, owner: owner, other: other} do
      for filter <- [
            Ash.Expr.expr(notes_count == 1),
            Ash.Expr.expr(count(notes) == 1),
            Ash.Expr.expr(notes_score == 2)
          ] do
        query =
          Doc
          |> Ash.Query.filter(id == ^doc.id)
          |> Ash.Query.combination_of([Ash.Query.Combination.base(filter: filter)])

        assert [_] = Ash.read!(query, actor: owner)
        assert [] = Ash.read!(query, actor: other)
      end
    end

    test "takes its sort in the forms that a query takes one", %{doc: doc, owner: owner} do
      # A combination keeps its sort as it was given. `Ash.aggregate/3` does not apply it.
      for sort <- [[:title], :title, "title", [{:title, :asc}, :id]] do
        query =
          Doc
          |> Ash.Query.filter(id == ^doc.id)
          |> Ash.Query.combination_of([Ash.Query.Combination.base(sort: sort)])

        assert {:ok, [_]} = Ash.read(query, actor: owner)
        assert {:ok, 1} = Ash.count(query, actor: owner)
      end
    end

    test "sorts the combination when nothing is authorized", %{org: org} do
      query =
        Ash.Query.combination_of(Doc, [
          Ash.Query.Combination.base(
            filter: Ash.Expr.expr(org_id == ^org.id),
            sort: [notes_count: :desc, title: :asc],
            limit: 1
          )
        ])

      assert [%{title: "doc"}] = Ash.read!(query, authorize?: false)
    end

    test "is authorized in the combination's sort", %{org: org, owner: owner, other: other} do
      for sort <- [
            [notes_count: :desc, title: :asc],
            [notes_score: :desc, title: :asc],
            # A field can be named by a string, which the query of the combination resolves.
            [{"notes_count", :desc}, {"title", :asc}],
            [{"notes_score", :desc}, {"title", :asc}],
            "-notes_count,title"
          ] do
        query =
          Ash.Query.combination_of(Doc, [
            Ash.Query.Combination.base(
              filter: Ash.Expr.expr(org_id == ^org.id),
              sort: sort,
              limit: 1
            )
          ])

        assert [%{title: "doc"}] = Ash.read!(query, actor: owner)
        assert [%{title: "a doc without notes"}] = Ash.read!(query, actor: other)
      end
    end

    test "is authorized in the combination's calculations", %{
      doc: doc,
      owner: owner,
      other: other
    } do
      query =
        Doc
        |> Ash.Query.filter(id == ^doc.id)
        |> Ash.Query.combination_of([
          Ash.Query.Combination.base(
            calculations: %{notes: Ash.Expr.calc(notes_count, type: :integer)}
          )
        ])

      assert [%{calculations: %{notes: 1}}] = Ash.read!(query, actor: owner)
      assert [%{calculations: %{notes: 0}}] = Ash.read!(query, actor: other)
    end
  end

  describe "an aggregate that an atomic bulk update or destroy sorts on" do
    setup %{org: org} do
      query =
        Doc
        |> Ash.Query.filter(org_id == ^org.id)
        |> Ash.Query.sort(notes_count: :desc, title: :asc)
        |> Ash.Query.limit(1)

      %{query: query}
    end

    test "chooses the row to update by the related rows the actor can read", %{
      query: query,
      doc: doc,
      owner: owner,
      other: other
    } do
      update = fn actor ->
        Ash.bulk_update!(query, :update, %{title: "updated"},
          actor: actor,
          strategy: :atomic,
          return_records?: true
        )
      end

      # The actor who cannot read the note is given the doc that sorts first by title.
      assert %Ash.BulkResult{records: [%{id: id}]} = update.(other)
      assert id != doc.id

      assert %Ash.BulkResult{records: [%{id: id}]} = update.(owner)
      assert id == doc.id
    end

    test "chooses the row to destroy by the related rows the actor can read", %{
      query: query,
      doc: doc,
      other: other
    } do
      assert %Ash.BulkResult{records: [%{id: id}]} =
               Ash.bulk_destroy!(query, :destroy, %{},
                 actor: other,
                 strategy: :atomic,
                 return_records?: true
               )

      assert id != doc.id
    end
  end

  describe "an aggregate in a combination of an atomic bulk update or destroy" do
    test "is authorized in the combination's filter", %{doc: doc, owner: owner, other: other} do
      for filter <- [
            Ash.Expr.expr(notes_count == 1),
            Ash.Expr.expr(count(notes) == 1),
            Ash.Expr.expr(notes_score == 2)
          ] do
        query =
          Doc
          |> Ash.Query.filter(id == ^doc.id)
          |> Ash.Query.combination_of([Ash.Query.Combination.base(filter: filter)])

        update =
          &Ash.bulk_update!(query, :update, %{title: "updated"},
            actor: &1,
            strategy: :atomic,
            return_records?: true
          )

        assert %Ash.BulkResult{records: []} = update.(other)
        assert %Ash.BulkResult{records: [_]} = update.(owner)
      end
    end

    test "is authorized in the combination's sort", %{org: org, doc: doc, other: other} do
      for sort <- [
            [notes_count: :desc, title: :asc],
            [notes_score: :desc, title: :asc],
            [{"notes_count", :desc}, {"title", :asc}]
          ] do
        query =
          Ash.Query.combination_of(Doc, [
            Ash.Query.Combination.base(
              filter: Ash.Expr.expr(org_id == ^org.id),
              sort: sort,
              limit: 1
            )
          ])

        # The actor who cannot read the note is given the doc that sorts first by title.
        assert %Ash.BulkResult{records: [%{id: id}]} =
                 Ash.bulk_update!(query, :update, %{title: "a doc that is updated"},
                   actor: other,
                   strategy: :atomic,
                   return_records?: true
                 )

        assert id != doc.id
      end
    end

    test "is authorized when the rows are destroyed", %{doc: doc, other: other} do
      query =
        Doc
        |> Ash.Query.filter(id == ^doc.id)
        |> Ash.Query.combination_of([
          Ash.Query.Combination.base(filter: Ash.Expr.expr(notes_count == 1))
        ])

      assert %Ash.BulkResult{records: []} =
               Ash.bulk_destroy!(query, :destroy, %{},
                 actor: other,
                 strategy: :atomic,
                 return_records?: true
               )
    end
  end

  describe "two aggregates with no relationship in one expression" do
    # Postgres counts the notes the policy of a memo lets through, whoever owns them. ETS applies
    # the policy of a note as well, so there the mistake only shows as a count that is too low.
    test "each read with the policy of their own resource", %{doc: doc, owner: owner} do
      # The read policy of a memo would not let this note through.
      Ash.create!(Note, %{body: "draft", owner_id: owner.id, doc_id: doc.id}, authorize?: false)
      Ash.create!(Memo, %{body: "memo"}, authorize?: false)

      assert [_, _] =
               Note
               |> Ash.Query.filter(all_memos_count == 1 and all_notes_count == 2)
               |> Ash.read!(actor: owner)

      assert [_, _] =
               Note
               |> Ash.Query.filter(all_notes_count == 2 and all_memos_count == 1)
               |> Ash.read!(actor: owner)
    end
  end

  describe "an aggregate over a calculation that loads what it needs" do
    test "loads it as the actor, like loading the calculation does", %{
      org: org,
      doc: doc,
      owner: owner,
      other: other
    } do
      doc_query = Doc |> Ash.Query.filter(id == ^doc.id) |> Ash.Query.load(:loaded_notes_count)

      assert %{loaded_notes_count: 1} = Ash.read_one!(doc_query, actor: owner)
      assert %{loaded_notes_count: 0} = Ash.read_one!(doc_query, actor: other)

      org_query = Org |> Ash.Query.filter(id == ^org.id) |> Ash.Query.load(:loaded_notes_total)

      assert %{loaded_notes_total: 1} = Ash.read_one!(org_query, actor: owner)
      assert %{loaded_notes_total: 0} = Ash.read_one!(org_query, actor: other)
      assert %{loaded_notes_total: 1} = Ash.read_one!(org_query, authorize?: false)
    end

    test "loads it as the actor from Ash.aggregate", %{doc: doc, owner: owner, other: other} do
      query = Ash.Query.filter(Doc, id == ^doc.id)

      assert Ash.sum!(query, :loaded_notes_count, actor: owner) == 1
      assert Ash.sum!(query, :loaded_notes_count, actor: other) == 0
      assert Ash.sum!(query, :loaded_notes_count, authorize?: false) == 1
    end

    test "is not given the field policy of the calculation", %{
      org: org,
      doc: doc,
      owner: owner,
      other: other
    } do
      doc_query = Ash.Query.filter(Doc, id == ^doc.id)

      assert %{hidden_notes_count: %Ash.ForbiddenField{}} =
               doc_query |> Ash.Query.load(:hidden_notes_count) |> Ash.read_one!(actor: owner)

      assert Ash.sum(doc_query, :hidden_notes_count, actor: owner) == {:ok, 1}
      assert Ash.max(doc_query, :hidden_notes_count, actor: owner) == {:ok, 1}
      assert Ash.sum(doc_query, :hidden_notes_count, actor: other) == {:ok, 0}

      org_query = Org |> Ash.Query.filter(id == ^org.id) |> Ash.Query.load(:hidden_notes_total)

      assert %{hidden_notes_total: 1} = Ash.read_one!(org_query, actor: owner)
      assert %{hidden_notes_total: 0} = Ash.read_one!(org_query, actor: other)
    end
  end

  describe "an aggregate over a calculation in a domain that always authorizes" do
    test "is answered by Ash.aggregate" do
      Ash.create!(Page, %{title: "abc"})

      assert Ash.sum(Page, :title_length) == {:ok, 3}
      assert Ash.max(Page, :title_length) == {:ok, 3}
    end
  end

  describe "an aggregate whose read action is not its relationship's" do
    test "counts only the related rows the actor can read", %{
      doc: doc,
      owner: owner,
      other: other
    } do
      query =
        Doc |> Ash.Query.filter(id == ^doc.id) |> Ash.Query.load(:notes_count_other_action)

      assert %{notes_count_other_action: 1} = Ash.read_one!(query, actor: owner)
      assert %{notes_count_other_action: 0} = Ash.read_one!(query, actor: other)
    end
  end

  describe "an aggregate over a path whose first relationship has a read action" do
    test "counts only the rows related through records the actor can read", %{
      doc: doc,
      owner: owner,
      other: other
    } do
      query = Doc |> Ash.Query.filter(id == ^doc.id) |> Ash.Query.load(:attachments_count)

      assert %{attachments_count: 1} = Ash.read_one!(query, actor: owner)
      assert %{attachments_count: 0} = Ash.read_one!(query, actor: other)
    end
  end

  describe "an aggregate's query filter is authorized like the main query's" do
    test "a policy on the read action's arguments still sees them", %{org: org} do
      query =
        Org |> Ash.Query.filter(id == ^org.id) |> Ash.Query.for_read(:by_owner, %{owner: "o"})

      assert Ash.count!(query, actor: %{id: 1}) == 1

      assert Ash.aggregate!(
               query,
               {:n, :count, query: Ash.Query.filter_input(Org, %{name: "org"})},
               actor: %{id: 1}
             ).n == 1
    end

    test "a policy on the query's context still sees it", %{org: org} do
      query =
        Org
        |> Ash.Query.filter(id == ^org.id)
        |> Ash.Query.for_read(:by_context)
        |> Ash.Query.set_context(%{owner: "o"})

      assert Ash.count!(query, actor: %{id: 1}) == 1

      assert Ash.aggregate!(
               query,
               {:n, :count, query: Ash.Query.filter_input(Org, %{name: "org"})},
               actor: %{id: 1}
             ).n == 1
    end

    test "an input reference to a forbidden field matches nothing", %{org: org} do
      query = Ash.Query.filter(Org, id == ^org.id)
      forbidden = Ash.Query.filter_input(Org, %{code: "c"})

      assert Ash.count!(Ash.Query.filter_input(query, %{code: "c"}), actor: %{id: 1}) == 0
      assert Ash.aggregate!(query, {:n, :count, query: forbidden}, actor: %{id: 1}).n == 0
    end
  end

  describe "an aggregate over a resource whose read policy needs a runtime check" do
    # The error a read policy that cannot be decided before the read gives an aggregate.
    defp must_pass_strict_check?(
           {:error, %Ash.Error.Forbidden{errors: [%Ash.Error.Forbidden.Policy{} = error]}}
         ),
         do: error.must_pass_strict_check?

    defp must_pass_strict_check?(_result), do: false

    test "is forbidden, as loading one over it is" do
      opts = [actor: %{id: 1}]

      assert {:ok, []} = Ash.read(Secret, opts)
      assert must_pass_strict_check?(Ash.count(Secret, opts))
      assert must_pass_strict_check?(Ash.exists(Secret, opts))
      assert must_pass_strict_check?(Ash.aggregate(Secret, {:n, :list, field: :id}, opts))
    end

    test "is forbidden when a filter policy comes with the runtime check" do
      for name <- ["kept", "kept", "filtered"], do: Ash.create!(Mixed, %{name: name})
      opts = [actor: %{id: 1}]

      assert {:ok, []} = Ash.read(Mixed, opts)
      assert must_pass_strict_check?(Ash.count(Mixed, opts))
      assert {:ok, 2} = Ash.count(Mixed, actor: %{id: 1, admin: true})
    end

    test "is answered when the check passes without the records" do
      assert {:ok, 3} = Ash.count(Secret, actor: %{id: 1, admin: true})
      assert {:ok, 3} = Ash.count(Secret, authorize?: false)
    end
  end

  describe "a read policy with `access_type :runtime` made of filter checks" do
    setup %{owner: owner, other: other} do
      Ash.create!(Owned, %{name: "mine", owner_id: owner.id})
      Ash.create!(Owned, %{name: "shared", owner_id: other.id})
      Ash.create!(Owned, %{name: "theirs", owner_id: other.id})

      :ok
    end

    test "is applied to an aggregate when a filter decides it", %{owner: owner} do
      opts = [actor: owner]

      assert {:ok, [%{name: "mine"}]} = Ash.read(Owned, opts)
      assert {:ok, 1} = Ash.count(Owned, opts)
      assert {:ok, true} = Ash.exists(Owned, opts)
      assert {:ok, %{names: ["mine"]}} = Ash.aggregate(Owned, {:names, :list, field: :name}, opts)

      assert {:ok, %{results: [%{name: "mine"}], count: 1}} =
               Ash.read(Owned, opts ++ [page: [limit: 10, count: true]])
    end

    test "forbids an aggregate when the records decide it", %{owner: owner} do
      opts = [actor: owner]
      query = Ash.Query.for_read(Owned, :own_or_shared)

      assert {:ok, records} = Ash.read(query, opts)
      assert ["mine", "shared"] = records |> Enum.map(& &1.name) |> Enum.sort()

      assert must_pass_strict_check?(Ash.count(query, opts))
      assert must_pass_strict_check?(Ash.exists(query, opts))
    end

    test "gives a page no count when the records decide it", %{owner: owner} do
      query = Ash.Query.for_read(Owned, :own_or_shared)

      # The action counts by default, so a page is counted whether or not it is asked for.
      assert {:ok, %{results: [_, _], count: nil}} =
               Ash.read(query, actor: owner, page: [limit: 10])

      assert {:ok, %{results: [_, _], count: nil}} =
               Ash.read(query, actor: owner, page: [limit: 10, count: true])

      assert {:ok, %{results: [_, _, _], count: 3}} =
               Ash.read(query, authorize?: false, page: [limit: 10])
    end
  end
end
