# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Sort.SortTest do
  @moduledoc false
  use ExUnit.Case, async: true

  require Ash.Query
  require Ash.Sort

  alias Ash.Test.Domain, as: Domain

  defmodule Author do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
      attribute :unsortable_name, :string, public?: true, sortable?: false
      attribute :private_name, :string
    end

    calculations do
      calculate :name_and_private_name, :string, expr(name <> " " <> private_name) do
        public? true
      end
    end

    actions do
      defaults [:read, :create, :update]
    end
  end

  defmodule Post do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    actions do
      default_accept :*
      defaults [:read, :create, :update]
    end

    attributes do
      uuid_primary_key :id

      attribute :title, :string do
        public? true
      end

      attribute :contents, :string do
        public? true
      end

      attribute :unsortable_title, :string, public?: true, sortable?: false
      attribute :points, :integer
      attribute :score, :decimal
    end

    aggregates do
      count :comment_count, :comments_by_author, public?: true, sortable?: false
    end

    calculations do
      calculate :title_calculation, :string, expr(title),
        public?: true,
        sortable?: false

      calculate :context_dependent, :string, Ash.Test.Sort.SortTest.ContextDependent do
        public? true
      end
    end

    relationships do
      belongs_to :author, Author do
        public? true
      end

      belongs_to :unsortable_author, Author do
        public? true
        sortable? false
      end

      belongs_to :private_author, Author

      has_many :comments_by_author, Ash.Test.Sort.SortTest.Comment do
        no_attributes? true
        public? true
        filter expr(author_id == parent(author.id))
      end
    end
  end

  defmodule Comment do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    actions do
      default_accept :*
      defaults [:read, :create, :update]
    end

    attributes do
      uuid_primary_key :id

      attribute :contents, :string do
        public? true
      end
    end

    relationships do
      belongs_to :author, Ash.Test.Sort.SortTest.Author do
        public? true
      end

      belongs_to :post, Ash.Test.Sort.SortTest.Author do
        public? true
      end
    end
  end

  defmodule ArgumentPost do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    actions do
      default_accept :*
      defaults [:create]

      read :read do
        primary? true
        argument :since, :integer, allow_nil?: false
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :title, :string, public?: true
    end
  end

  defmodule ReferenceAuthor do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
      attribute :internal_score, :string, sortable?: false
    end

    calculations do
      calculate :display_name, :string, expr(name <> internal_score), public?: true
    end

    actions do
      default_accept :*
      defaults [:read, :create]
    end
  end

  defmodule ReferencePost do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    attributes do
      uuid_primary_key :id
      attribute :title, :string, public?: true
      attribute :internal_rank, :string, sortable?: false
    end

    relationships do
      belongs_to :author, Ash.Test.Sort.SortTest.ReferenceAuthor, public?: true
      belongs_to :internal_reviewer, Ash.Test.Sort.SortTest.ReferenceAuthor, sortable?: false
    end

    calculations do
      calculate :ranked_title, :string, expr(title <> internal_rank), public?: true
      calculate :reviewed_title, :string, expr(title <> internal_reviewer.name), public?: true
      calculate :nested_title, :string, expr(ranked_title <> "!"), public?: true
      calculate :shouted_title, :string, expr(title <> "!"), public?: true
    end

    actions do
      default_accept :*
      defaults [:read, :create]
    end
  end

  defmodule PolicyAuthor do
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
      attribute :nickname, :string, public?: true
      attribute :hidden, :boolean, default: false, sortable?: false
      attribute :nickname_hidden, :boolean, default: false, sortable?: false
    end

    policies do
      policy always() do
        authorize_if expr(hidden == false)
      end
    end

    field_policies do
      field_policy :nickname do
        authorize_if expr(nickname_hidden == false)
      end

      field_policy :* do
        authorize_if always()
      end
    end

    actions do
      defaults [:read, create: [:name, :nickname, :hidden, :nickname_hidden]]
    end
  end

  defmodule NicknameAuthor do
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
      attribute :nickname, :string, public?: true
      attribute :nickname_hidden, :boolean, default: false, sortable?: false
    end

    policies do
      policy always() do
        authorize_if always()
      end
    end

    field_policies do
      field_policy :nickname do
        authorize_if expr(nickname_hidden == false)
      end

      field_policy :* do
        authorize_if always()
      end
    end

    actions do
      defaults [:read, create: [:nickname, :nickname_hidden]]
    end
  end

  defmodule ActorTitle do
    @moduledoc false
    use Ash.Resource.Calculation

    # Needs the actor to build its expression.
    @impl true
    def expression(_opts, %{actor: %{id: id}}), do: expr(title <> ^id)
  end

  defmodule PolicyPost do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    attributes do
      uuid_primary_key :id
      attribute :title, :string, public?: true
      attribute :internal_rank, :string, sortable?: false
    end

    relationships do
      belongs_to :author, Ash.Test.Sort.SortTest.PolicyAuthor, public?: true
      belongs_to :nickname_author, Ash.Test.Sort.SortTest.NicknameAuthor, public?: true
    end

    calculations do
      calculate :author_name, :string, expr(author.name) do
        public? true
        authorize? true
      end

      calculate :ranked_title, :string, expr(title <> internal_rank), public?: true

      calculate :actor_title, :string, ActorTitle, public?: true
    end

    actions do
      default_accept :*
      defaults [:read, :create, :destroy]
    end
  end

  defmodule ContextDependent do
    @moduledoc false
    use Ash.Resource.Calculation

    @impl true
    def expression(_opts, context) do
      case context.source_context[:sort_field] do
        nil -> raise "requires :sort_field in the source context"
        field -> expr(^ref(field))
      end
    end
  end

  defmodule NoSortDataLayer do
    use Spark.Dsl.Extension, sections: []

    @behaviour Ash.DataLayer

    @impl true
    def can?(_, :read), do: true
    def can?(_, :sort), do: false
    def can?(_, {:sort, _}), do: false
    def can?(_, _), do: false

    @impl true
    def resource_to_query(resource, _), do: %{resource: resource}

    @impl true
    def run_query(_, _), do: {:ok, []}
  end

  defmodule NoSortAuthor do
    use Ash.Resource, data_layer: NoSortDataLayer, domain: Ash.Test.Domain

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
    end

    actions do
      defaults [:read]
    end
  end

  defmodule NoSortPost do
    use Ash.Resource, data_layer: NoSortDataLayer, domain: Ash.Test.Domain

    attributes do
      uuid_primary_key :id
      attribute :title, :string, public?: true
    end

    relationships do
      belongs_to :author, NoSortAuthor, public?: true
    end

    actions do
      defaults [:read]
    end
  end

  defmodule Rating do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    attributes do
      uuid_primary_key :id
      attribute :score, :integer, public?: true
      attribute :rated_id, :uuid, public?: true
    end

    actions do
      default_accept :*
      defaults [:read, :create]
    end
  end

  defmodule Embedded do
    @moduledoc false
    use Ash.Resource, data_layer: :embedded

    attributes do
      attribute :value, :string, public?: true
    end
  end

  defmodule RuntimeOnly do
    @moduledoc false
    use Ash.Resource.Calculation

    @impl true
    def calculate(records, _opts, _context), do: Enum.map(records, fn _ -> "value" end)
  end

  defmodule FieldKinds do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    attributes do
      uuid_primary_key :id
      attribute :title, :string, public?: true
      attribute :secret, :string
      attribute :unsortable, :string, public?: true, sortable?: false
      attribute :embedded, Embedded, public?: true
      attribute :tags, {:array, :string}, public?: true
    end

    relationships do
      has_many :ratings, Rating, destination_attribute: :rated_id, public?: true
    end

    aggregates do
      avg :average_score, :ratings, :score, public?: true
    end

    calculations do
      calculate :shout, :string, expr(title <> "!"), public?: true
      calculate :runtime_only, :string, RuntimeOnly, public?: true

      calculate :suffixed, :string, expr(title <> ^arg(:suffix)) do
        public? true
        argument :suffix, :string, allow_nil?: false
      end

      calculate :suffixed_or_bang, :string, expr(title <> ^arg(:suffix)) do
        public? true
        argument :suffix, :string, allow_nil?: false, default: "!"
      end
    end

    actions do
      defaults [:read]
    end
  end

  defmodule Rated do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    attributes do
      uuid_primary_key :id
      attribute :title, :string, public?: true
    end

    relationships do
      has_many :ratings, Rating, destination_attribute: :rated_id, public?: true
    end

    aggregates do
      avg :average_score, :ratings, :score, public?: true
    end

    actions do
      default_accept :*
      defaults [:read, :create]
    end
  end

  describe "sort input" do
    test "simple string sort parses properly" do
      assert %{sort: [title: :asc, contents: :desc]} =
               Ash.Query.sort_input(Post, "+title,-contents")
    end

    test "simple atom sort parses properly" do
      assert %{sort: [title: :asc]} =
               Ash.Query.sort_input(Post, :title)
    end

    test "a list of string sorts parse properly" do
      assert %{sort: [title: :asc, contents: :desc]} =
               Ash.Query.sort_input(Post, ["+title", "-contents"])
    end

    test "a sort that is neither a string nor a list adds an error to the query" do
      for input <- [5, %{}, %{"title" => "asc"}] do
        assert %Ash.Query{valid?: false, errors: [%Ash.Error.Query.InvalidSort{sort: ^input}]} =
                 Ash.Query.sort_input(Post, input)
      end
    end

    test "a list containing a non-field value adds an error to the query" do
      assert %Ash.Query{
               valid?: false,
               errors: [%Ash.Error.Query.InvalidSort{sort: %{"field" => "title"}}]
             } = Ash.Query.sort_input(Post, [%{"field" => "title"}])
    end
  end

  describe "sorting on calculations whose expression/2 reads context.source_context" do
    test "does not raise when the query has no context set" do
      assert %Ash.Query{valid?: true} = Ash.Query.sort(Post, context_dependent: :asc)
    end

    test "does not raise when the query context was set before sorting" do
      assert %Ash.Query{valid?: true} =
               Post
               |> Ash.Query.set_context(%{sort_field: :title})
               |> Ash.Query.sort(context_dependent: :asc)
    end

    test "reads successfully when the context is set" do
      b = Post |> Ash.Changeset.for_create(:create, %{title: "b"}) |> Ash.create!()
      a = Post |> Ash.Changeset.for_create(:create, %{title: "a"}) |> Ash.create!()

      ids =
        Post
        |> Ash.Query.set_context(%{sort_field: :title})
        |> Ash.Query.sort(context_dependent: :asc)
        |> Ash.read!()
        |> Enum.map(& &1.id)

      assert ids == [a.id, b.id]
    end
  end

  describe "parse_input/2" do
    test "simple string sort parses properly" do
      assert {:ok, [title: :asc, contents: :desc]} =
               Ash.Sort.parse_input(Post, "+title,-contents")
    end

    test "a string sort can parse relationships" do
      {:ok, [{%Ash.Query.Calculation{}, :asc}] = sort} =
        Ash.Sort.parse_input(Post, "+author.name_and_private_name")

      Post
      |> Ash.Query.sort(sort)
      |> Ash.read!()
    end

    test "a string sort can parse calculations" do
      {:ok, [{%Ash.Query.Calculation{}, :desc_nils_last}]} =
        Ash.Sort.parse_input(Author, [{"name_and_private_name", {%{}, :desc_nils_last}}])

      assert [{%Ash.Query.Calculation{}, :desc_nils_last}] =
               Author
               |> Ash.Query.sort_input([{"name_and_private_name", {%{}, :desc_nils_last}}])
               |> Map.get(:sort)
    end

    test "a string sort can parse relationships as atoms" do
      {:ok, [{%Ash.Query.Calculation{}, :asc}] = sort} =
        Ash.Sort.parse_input(Post, "author.name_and_private_name": :asc)

      Post
      |> Ash.Query.sort(sort)
      |> Ash.read!()
    end

    test "a sort can be just a string" do
      {:ok, [{%Ash.Query.Calculation{}, :asc}] = sort} =
        Ash.Sort.parse_input(Post, "author.name_and_private_name")

      Post
      |> Ash.Query.sort(sort)
      |> Ash.read!()
    end

    test "a string sort honors private relationships" do
      {:error,
       %Ash.Error.Query.NoSuchField{
         resource: Ash.Test.Sort.SortTest.Post,
         field: "name"
       }} =
        Ash.Sort.parse_input(Post, "+private_author.name")
    end

    test "a string sort honors private fields" do
      {:error,
       %Ash.Error.Query.NoSuchField{
         resource: Ash.Test.Sort.SortTest.Author,
         field: "private_name"
       }} =
        Ash.Sort.parse_input(Post, "+author.private_name")
    end

    test "private attributes cannot be used" do
      assert {:error, %Ash.Error.Query.NoSuchField{}} = Ash.Sort.parse_input(Post, "points")
    end

    test "a sort that is neither a string nor a list is an error" do
      assert {:error, %Ash.Error.Query.InvalidSort{sort: 5}} = Ash.Sort.parse_input(Post, 5)

      assert {:error, %Ash.Error.Query.InvalidSort{sort: %{"title" => "asc"}}} =
               Ash.Sort.parse_input(Post, %{"title" => "asc"})
    end

    test "a relationship cannot be sorted by directly (clean error, not a crash)" do
      assert {:error, %Ash.Error.Query.UnsortableField{field: :author}} =
               Ash.Sort.parse_input(Post, author: :asc)
    end

    test "a list sort parses properly" do
      assert {:ok, [title: :asc, contents: :desc]} =
               Ash.Sort.parse_input(Post, ["title", "-contents"])
    end

    test "a regular sort parses properly" do
      assert {:ok, [title: :asc, contents: :desc]} =
               Ash.Sort.parse_input(Post, title: :asc, contents: :desc)
    end

    test "++ and -- modifiers work properly" do
      assert {:ok, [title: :asc_nils_first, contents: :desc_nils_last]} =
               Ash.Sort.parse_input(Post, "++title,--contents")
    end

    test "can sort by nested relationships" do
      author = Author |> Ash.Changeset.for_create(:create) |> Ash.create!()
      author2 = Author |> Ash.Changeset.for_create(:create) |> Ash.create!()
      Post |> Ash.Changeset.for_create(:create, %{author_id: author.id}) |> Ash.create!()
      Post |> Ash.Changeset.for_create(:create, %{author_id: author2.id}) |> Ash.create!()

      sort = Ash.Sort.parse_input!(Post, "-author.id")
      author_ids = Post |> Ash.Query.sort(sort) |> Ash.read!() |> Enum.map(& &1.author_id)
      assert Enum.reverse(Enum.sort([author.id, author2.id])) == author_ids

      sort = Ash.Sort.parse_input!(Post, "author.id")
      author_ids = Post |> Ash.Query.sort(sort) |> Ash.read!() |> Enum.map(& &1.author_id)
      assert Enum.sort([author.id, author2.id]) == author_ids
      # TODO: Write assertion here
    end

    test "returns UnsortableField error when data layer cannot sort field type" do
      assert {:error, %Ash.Error.Query.UnsortableField{field: :name}} =
               Ash.Sort.parse_input(NoSortAuthor, "name")
    end

    test "returns UnsortableField error for relationship field with unsortable type" do
      assert {:error, %Ash.Error.Query.UnsortableField{field: :name}} =
               Ash.Sort.parse_input(NoSortPost, "author.name")
    end

    test "parse_input rejects top-level fields configured with sortable?: false" do
      for field <- [:unsortable_title, :comment_count, :title_calculation] do
        assert {:error,
                %Ash.Error.Query.UnsortableField{
                  resource: Ash.Test.Sort.SortTest.Post,
                  field: ^field
                }} = Ash.Sort.parse_input(Post, field)
      end
    end

    test "sort_input rejects top-level fields configured with sortable?: false" do
      for field <- [:unsortable_title, :comment_count, :title_calculation] do
        assert %Ash.Query{
                 valid?: false,
                 errors: [
                   %Ash.Error.Query.UnsortableField{
                     resource: Ash.Test.Sort.SortTest.Post,
                     field: ^field
                   }
                 ]
               } = Ash.Query.sort_input(Post, field)
      end
    end

    test "sorting through a to-many relationship is rejected" do
      for query <- [
            Ash.Query.sort_input(Post, "comments_by_author.contents"),
            Ash.Query.sort(Post, "comments_by_author.contents")
          ] do
        assert %Ash.Query{
                 valid?: false,
                 errors: [
                   %Ash.Error.Query.UnsortableField{
                     resource: Ash.Test.Sort.SortTest.Post,
                     field: :comments_by_author,
                     reason: :to_many
                   }
                 ]
               } = query
      end
    end

    test "sort rejects top-level fields configured with sortable?: false" do
      for field <- [:unsortable_title, :comment_count, :title_calculation] do
        assert %Ash.Query{
                 valid?: false,
                 errors: [
                   %Ash.Error.Query.UnsortableField{
                     resource: Ash.Test.Sort.SortTest.Post,
                     field: ^field
                   }
                 ]
               } = Ash.Query.sort(Post, field)
      end
    end

    test "expression sorts reject references to unsortable fields and relationships at read time" do
      require Ash.Sort

      assert {:error,
              %Ash.Error.Invalid{
                errors: [
                  %Ash.Error.Query.UnsortableField{
                    resource: Ash.Test.Sort.SortTest.Post,
                    field: :unsortable_title
                  }
                ]
              }} =
               Post
               |> Ash.Query.sort(Ash.Sort.expr_sort(unsortable_title, :string))
               |> Ash.read()

      assert {:error,
              %Ash.Error.Invalid{
                errors: [
                  %Ash.Error.Query.UnsortableField{
                    resource: Ash.Test.Sort.SortTest.Author,
                    field: :unsortable_name
                  }
                ]
              }} =
               Post
               |> Ash.Query.sort(Ash.Sort.expr_sort(author.unsortable_name, :string))
               |> Ash.read()

      assert {:error,
              %Ash.Error.Invalid{
                errors: [
                  %Ash.Error.Query.UnsortableField{
                    resource: Ash.Test.Sort.SortTest.Post,
                    field: :unsortable_author
                  }
                ]
              }} =
               Post
               |> Ash.Query.sort(Ash.Sort.expr_sort(unsortable_author.name, :string))
               |> Ash.read()
    end

    test "nested sorts enforce field and relationship flags" do
      assert {:ok, [{%Ash.Query.Calculation{}, :asc}]} =
               Ash.Sort.parse_input(Post, "author.name")

      assert {:error,
              %Ash.Error.Query.UnsortableField{
                resource: Ash.Test.Sort.SortTest.Author,
                field: :unsortable_name
              }} = Ash.Sort.parse_input(Post, "author.unsortable_name")

      assert {:error,
              %Ash.Error.Query.UnsortableField{
                resource: Ash.Test.Sort.SortTest.Post,
                field: :unsortable_author
              }} = Ash.Sort.parse_input(Post, "unsortable_author.name")
    end
  end

  describe "an UnsortableField error" do
    test "lists the public fields that can be sorted on" do
      for field <- ["unsortable", "embedded"] do
        assert {:error,
                %Ash.Error.Query.UnsortableField{
                  sortable_fields: [
                    :id,
                    :title,
                    :average_score,
                    :shout,
                    :suffixed,
                    :suffixed_or_bang
                  ]
                }} = Ash.Sort.parse_input(FieldKinds, field)
      end
    end

    test "lists a calculation that needs an argument, which a sort can give it" do
      assert :suffixed in Ash.Sort.sortable_fields(FieldKinds)

      assert {:ok, [_]} =
               Ash.Sort.parse_input(FieldKinds, [{"suffixed", {%{"suffix" => "?"}, :asc}}])
    end

    test "lists the fields of the resource it is about" do
      assert %Ash.Query{
               valid?: false,
               errors: [
                 %Ash.Error.Query.UnsortableField{
                   resource: Ash.Test.Sort.SortTest.Post,
                   reason: :to_many,
                   sortable_fields: sortable_fields
                 }
               ]
             } = Ash.Query.sort_input(Post, "comments_by_author.contents")

      assert sortable_fields == Ash.Sort.sortable_fields(Post)
      assert :title in sortable_fields
      refute :unsortable_title in sortable_fields
      refute :points in sortable_fields
    end

    test "is empty when the data layer can sort nothing" do
      assert {:error, %Ash.Error.Query.UnsortableField{sortable_fields: []}} =
               Ash.Sort.parse_input(NoSortAuthor, "name")

      assert {:error,
              %Ash.Error.Query.UnsortableField{resource: NoSortAuthor, sortable_fields: []}} =
               Ash.Sort.parse_input(NoSortPost, "author.name")
    end

    test "never lists the field it is about" do
      assert %{sortable_fields: sortable_fields} =
               Ash.Error.Query.UnsortableField.exception(resource: FieldKinds, field: :shout)

      assert :title in sortable_fields
      refute :shout in sortable_fields
    end

    test "keeps a list it is given, and is empty without a resource" do
      assert %{sortable_fields: [:title]} =
               Ash.Error.Query.UnsortableField.exception(
                 resource: FieldKinds,
                 field: :unsortable,
                 sortable_fields: [:title]
               )

      assert %{sortable_fields: []} = Ash.Error.Query.UnsortableField.exception(field: :name)
    end
  end

  describe "an avg aggregate" do
    test "can be sorted on" do
      for {title, scores} <- [{"low", [1, 2]}, {"high", [5, 6]}] do
        rated = Ash.create!(Rated, %{title: title})

        for score <- scores do
          Ash.create!(Rating, %{score: score, rated_id: rated.id})
        end
      end

      assert ["high", "low"] ==
               Rated
               |> Ash.Query.sort(average_score: :desc)
               |> Ash.read!()
               |> Enum.map(& &1.title)

      assert ["low", "high"] ==
               Rated
               |> Ash.Query.sort_input("average_score")
               |> Ash.read!()
               |> Enum.map(& &1.title)
    end
  end

  describe "runtime_sort/3 rekey" do
    test "returns the input records reordered by the sort" do
      a = %Post{id: "1", title: "a"}
      b = %Post{id: "2", title: "b"}
      c = %Post{id: "3", title: "c"}

      assert [^c, ^b, ^a] =
               Ash.Actions.Sort.runtime_sort([a, b, c], [title: :desc], resource: Post)
    end

    test "rekeys duplicate primary keys to the first matching input record" do
      # Two distinct records share a primary key: every occurrence must resolve
      # to the *first* one in the input, not the last.
      a = %Post{id: "1", title: "x"}
      b = %Post{id: "1", title: "y"}
      c = %Post{id: "2", title: "z"}

      assert [^c, ^a, ^a] =
               Ash.Actions.Sort.runtime_sort([a, b, c], [title: :desc], resource: Post)
    end

    test "does not rekey records whose primary key is nil" do
      # A nil key matches nothing, including another nil-keyed record, so each is
      # returned as-is rather than collapsed onto a shared nil bucket.
      a = %Post{id: nil, title: "z"}
      b = %Post{id: nil, title: "a"}

      assert [^b, ^a] =
               Ash.Actions.Sort.runtime_sort([a, b], [title: :asc], resource: Post)
    end
  end

  describe "runtime_sort/3 loading attributes" do
    test "sorts by the values the records hold" do
      posts =
        for title <- ["a", "b", "c"] do
          Post
          |> Ash.Changeset.for_create(:create, %{title: title})
          |> Ash.create!()
        end

      held =
        posts
        |> Enum.zip(["c", "b", "a"])
        |> Enum.map(fn {post, title} -> %{post | title: title} end)

      assert Enum.map(Enum.reverse(posts), & &1.id) ==
               held
               |> Ash.Actions.Sort.runtime_sort([title: :asc], domain: Domain)
               |> Enum.map(& &1.id)
    end

    test "sorts by an attribute the records hold without reading them again" do
      posts =
        for title <- ["b", "a"] do
          ArgumentPost
          |> Ash.Changeset.for_create(:create, %{title: title})
          |> Ash.create!()
        end

      assert ["a", "b"] ==
               posts
               |> Ash.Actions.Sort.runtime_sort([title: :asc], domain: Domain)
               |> Enum.map(& &1.title)
    end

    test "sorts records that can only be enumerated once" do
      {:ok, agent} =
        Agent.start_link(fn ->
          for {id, title} <- [{"1", "b"}, {"2", "c"}, {"3", "a"}], do: %Post{id: id, title: title}
        end)

      once =
        fn -> Agent.get_and_update(agent, &Enum.split(&1, 1)) end
        |> Stream.repeatedly()
        |> Stream.take_while(&(&1 != []))
        |> Stream.concat()

      assert ["a", "b", "c"] ==
               once
               |> Ash.Actions.Sort.runtime_sort([title: :asc], resource: Post, domain: Domain)
               |> Enum.map(& &1.title)
    end

    test "loads an attribute the records do not hold" do
      posts =
        for title <- ["b", "c", "a"] do
          Post
          |> Ash.Changeset.for_create(:create, %{title: title})
          |> Ash.create!()
        end

      not_loaded =
        Enum.map(posts, &%{&1 | title: %Ash.NotLoaded{field: :title, type: :attribute}})

      assert Enum.map([Enum.at(posts, 1), hd(posts), Enum.at(posts, 2)], & &1.id) ==
               not_loaded
               |> Ash.Actions.Sort.runtime_sort([title: :desc], domain: Domain)
               |> Enum.map(& &1.id)
    end
  end

  defp reference_sort_error(query) do
    assert {:error, %Ash.Error.Invalid{errors: [error]}} = Ash.read(query)
    error
  end

  defp sorted_titles(query, opts \\ [actor: %{id: "actor"}]) do
    query |> Ash.read!(opts) |> Enum.map(& &1.title)
  end

  describe "a sort on a calculation that refers to something that cannot be sorted on" do
    setup do
      author = Ash.create!(ReferenceAuthor, %{name: "author"})
      Ash.create!(ReferencePost, %{title: "title", author_id: author.id})
      :ok
    end

    test "a sort on a calculation names the calculation, not a private field or relationship it refers to" do
      for {query, field} <- [
            {Ash.Query.sort_input(ReferencePost, "ranked_title"), :ranked_title},
            {Ash.Query.sort_input(ReferencePost, "reviewed_title"), :reviewed_title},
            {Ash.Query.sort_input(ReferencePost, "nested_title"), :nested_title},
            {Ash.Query.sort(ReferencePost, :ranked_title), :ranked_title}
          ] do
        assert %Ash.Error.Query.UnsortableField{
                 field: ^field,
                 resource: ReferencePost,
                 reason: :reference
               } =
                 error = reference_sort_error(query)

        refute Exception.message(error) =~ "internal"
      end
    end

    test "a sort through a relationship names the related calculation" do
      assert %Ash.Error.Query.UnsortableField{
               field: :display_name,
               resource: ReferenceAuthor,
               reason: :reference
             } =
               error =
               reference_sort_error(Ash.Query.sort_input(ReferencePost, "author.display_name"))

      refute Exception.message(error) =~ "internal"
    end

    test "an expression that refers to several calculations names the one that can't be sorted on" do
      assert %Ash.Error.Query.UnsortableField{
               field: :ranked_title,
               resource: ReferencePost,
               reason: :reference
             } =
               reference_sort_error(
                 Ash.Query.sort(
                   ReferencePost,
                   Ash.Sort.expr_sort(shouted_title <> ranked_title, :string)
                 )
               )

      assert %Ash.Error.Query.UnsortableField{
               field: :display_name,
               resource: ReferenceAuthor,
               reason: :reference
             } =
               reference_sort_error(
                 Ash.Query.sort(
                   ReferencePost,
                   Ash.Sort.expr_sort(shouted_title <> author.display_name, :string)
                 )
               )
    end

    test "a sort built with expr_sort still names the unsortable relationship it goes through" do
      assert %Ash.Error.Query.UnsortableField{field: :internal_reviewer, resource: ReferencePost} =
               reference_sort_error(
                 Ash.Query.sort(
                   ReferencePost,
                   Ash.Sort.expr_sort(internal_reviewer.display_name, :string)
                 )
               )
    end
  end

  describe "a sort whose read or field policies use an unsortable field" do
    setup do
      # The author of "by a" is hidden, so the actor can't read it. The author
      # of "by y" can be read, but its nickname is hidden by a field policy.
      # Each post's nickname author can be read, and only the nickname of
      # "by y"'s is hidden.
      for {title, author} <- [
            {"by z", %{name: "z", nickname: "zz"}},
            {"by y", %{name: "y", nickname: "aa", nickname_hidden: true}},
            {"by a", %{name: "a", nickname: "a", hidden: true}}
          ] do
        nickname_author =
          Ash.create!(NicknameAuthor, Map.take(author, [:nickname, :nickname_hidden]))

        author = Ash.create!(PolicyAuthor, author, authorize?: false)

        Ash.create!(PolicyPost, %{
          title: title,
          author_id: author.id,
          nickname_author_id: nickname_author.id
        })
      end

      :ok
    end

    test "is not refused through a relationship whose read policy uses one, and sees only readable records" do
      assert ["by y", "by z", "by a"] ==
               sorted_titles(Ash.Query.sort_input(PolicyPost, "author.name"))
    end

    test "is not refused through a relationship whose field policy uses one, and sees only visible values" do
      assert ["by a", "by z", "by y"] ==
               sorted_titles(Ash.Query.sort_input(PolicyPost, "nickname_author.nickname"))
    end

    test "is not refused on a field whose own field policy uses one" do
      assert ["z", "y"] ==
               PolicyAuthor
               |> Ash.Query.sort_input("nickname")
               |> Ash.read!(actor: %{id: "actor"})
               |> Enum.map(& &1.name)
    end

    test "is not refused for a calculation that authorizes its related data" do
      assert ["by y", "by z", "by a"] ==
               sorted_titles(Ash.Query.sort_input(PolicyPost, "author_name"))
    end

    test "checks the sort again with the actor that its calculations need" do
      query =
        PolicyPost
        |> Ash.Query.sort_input("author.name")
        |> Ash.Query.sort(:actor_title)

      assert {:ok, 3} = Ash.count(query, actor: %{id: "actor"})
      assert ["by y", "by z", "by a"] == sorted_titles(query)
    end

    test "still orders an atomic bulk destroy by what the actor can read" do
      assert %Ash.BulkResult{records: [%{title: "by y"}]} =
               PolicyPost
               |> Ash.Query.sort_input("author.name")
               |> Ash.Query.limit(1)
               |> Ash.bulk_destroy!(:destroy, %{},
                 strategy: [:atomic],
                 actor: %{id: "actor"},
                 return_records?: true
               )
    end

    test "still refuses the rest of the sort when it refers to a field that can't be sorted on" do
      assert %Ash.Error.Query.UnsortableField{field: :ranked_title, resource: PolicyPost} =
               PolicyPost
               |> Ash.Query.sort_input("author.name")
               |> Ash.Query.sort(:ranked_title)
               |> reference_sort_error()
    end

    test "is not refused on a distinct query" do
      assert ["by y", "by z", "by a"] ==
               PolicyPost
               |> Ash.Query.sort_input("author.name")
               |> Ash.Query.distinct(:title)
               |> sorted_titles()
    end

    test "still refuses a sort that a before_transaction hook adds" do
      assert %Ash.Error.Query.UnsortableField{field: :ranked_title, resource: PolicyPost} =
               PolicyPost
               |> Ash.Query.before_transaction(&Ash.Query.sort(&1, :ranked_title))
               |> reference_sort_error()
    end

    test "without authorization, sorts on every record's value" do
      assert ["by a", "by y", "by z"] ==
               sorted_titles(Ash.Query.sort_input(PolicyPost, "author.name"), authorize?: false)
    end
  end
end
