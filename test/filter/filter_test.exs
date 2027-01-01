# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Filter.FilterTest do
  @moduledoc false
  use ExUnit.Case, async: true

  import Ash.Expr
  import Ash.Test

  alias Ash.Filter
  alias Ash.Test.Domain, as: Domain

  require Ash.Query
  require Ash.Expr

  defmodule Image do
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    attributes do
      uuid_primary_key :id
      attribute :meta, :map, allow_nil?: false, default: %{}, public?: true
      attribute :format, :string, allow_nil?: false, default: "jpg", public?: true
    end

    actions do
      default_accept :*
      defaults [:create, :read, :update]
    end

    calculations do
      calculate :viewed?, :boolean, expr(not meta["not-viewed"])
    end
  end

  defmodule EmbeddedBio do
    @moduledoc false
    use Ash.Resource, data_layer: :embedded

    attributes do
      uuid_primary_key :id

      attribute :bio, :string do
        public?(true)
      end

      attribute :title, :string do
        public?(true)
      end
    end
  end

  defmodule Profile do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]

      read :get_path_search do
        argument :input, :map

        filter expr(get_path(embedded_bio, [:title]) == get_path(^arg(:input), :title))
        filter expr(embedded_bio[:title] != "__fake_value_dude__")
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :bio, :string, public?: true
      attribute :embedded_bio, EmbeddedBio, public?: true
      attribute :private, :string
    end

    calculations do
      calculate :isnt_fred, :string, expr(not embedded_bio["title"] == "fred")
    end

    relationships do
      belongs_to :user, Ash.Test.Filter.FilterTest.User do
        public?(true)
      end
    end
  end

  defmodule User do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]

      read :with_invalid_value_behind_is_nil_check do
        argument :ids, {:array, :uuid}

        filter expr(
                 # credo:disable-for-next-line Credo.Check.Refactor.NegatedConditionsWithElse
                 if not is_nil(^arg(:ids)) do
                   id in ^arg(:ids)
                 else
                   true
                 end
               )
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
      attribute :allow_second_author, :boolean, public?: true
      attribute :special, :boolean, public?: true
      attribute :roles, {:array, :atom}, public?: true
    end

    relationships do
      has_many :posts, Ash.Test.Filter.FilterTest.Post,
        destination_attribute: :author1_id,
        public?: true

      has_many :second_posts, Ash.Test.Filter.FilterTest.Post,
        destination_attribute: :author1_id,
        public?: true

      has_one :profile, Profile, destination_attribute: :user_id, public?: true
    end

    aggregates do
      count :count_of_posts, :posts, public?: true
    end

    calculations do
      calculate :has_friend, :boolean, expr(true) do
        public? true
      end

      calculate :name_plus_text, :string, expr(name <> ^arg(:text)) do
        argument :text, :string, allow_nil?: false
      end
    end
  end

  # `postz` is intentionally invalid to exercise error handling in FilterCheck.
  defmodule InvalidExistsFilterCheck do
    use Ash.Policy.FilterCheck

    @impl true
    def describe(_opts), do: "contains an invalid exists expression"

    @impl true
    def filter(_actor, _context, _opts), do: expr(exists(postz, true))
  end

  defmodule PolicyUser do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key :id
    end

    actions do
      defaults [:read]
    end

    policies do
      policy action_type(:read) do
        authorize_if InvalidExistsFilterCheck
      end
    end
  end

  defmodule PostLink do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]
    end

    relationships do
      belongs_to :source_post, Ash.Test.Filter.FilterTest.Post,
        primary_key?: true,
        allow_nil?: false,
        public?: true

      belongs_to :destination_post, Ash.Test.Filter.FilterTest.Post,
        primary_key?: true,
        allow_nil?: false,
        public?: true
    end
  end

  defmodule Post do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]
    end

    attributes do
      uuid_primary_key :id

      attribute :title, :string do
        public?(true)
      end

      attribute :contents, :string do
        public?(true)
      end

      attribute :points, :integer do
        public?(true)
      end

      attribute :approved_at, :datetime do
        public?(true)
      end

      attribute :category, :ci_string do
        public?(true)
      end
    end

    calculations do
      calculate :cool_titles, {:array, :string}, expr(["yo", "dawg"]) do
        public?(true)
      end

      calculate :lucky_numbers, {:array, :integer}, expr([7, 13]) do
        public?(true)
      end
    end

    relationships do
      belongs_to :author1, User,
        destination_attribute: :id,
        source_attribute: :author1_id,
        attribute_public?: false,
        public?: true

      belongs_to :special_author1, User do
        destination_attribute :id
        source_attribute :author1_id
        define_attribute? false
        public? true
        filter expr(special == true)
      end

      belongs_to :author2, User,
        destination_attribute: :id,
        source_attribute: :author2_id,
        public?: true

      has_many :source_post_links, PostLink, public?: true, destination_attribute: :source_post_id

      has_many :same_related_posts, __MODULE__,
        through: [:source_post_links, :destination_post],
        public?: true

      many_to_many :related_posts, __MODULE__,
        through: PostLink,
        source_attribute_on_join_resource: :source_post_id,
        destination_attribute_on_join_resource: :destination_post_id,
        public?: true
    end
  end

  defmodule SoftDeletePost do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    resource do
      base_filter is_nil: :deleted_at
    end

    actions do
      default_accept :*
      defaults [:read, create: :*, update: :*]

      destroy :destroy do
        primary? true
        soft? true

        change set_attribute(:deleted_at, &DateTime.utc_now/0)
      end
    end

    attributes do
      uuid_primary_key :id

      attribute :deleted_at, :utc_datetime do
        public?(true)
      end
    end
  end

  describe "reduce/3" do
    setup do
      %{filter: Filter.parse!(Post, expr(title == "a" or (points > 1 and contents == "b")))}
    end

    defp ref_names(filter, func) do
      filter
      |> Filter.reduce([], func)
      |> Enum.reverse()
    end

    test "visits every reference", %{filter: filter} do
      assert ref_names(filter, fn
               %Ash.Query.Ref{attribute: %{name: name}}, acc -> {:cont, [name | acc]}
               _, acc -> {:cont, acc}
             end)
             |> Enum.sort() == [:contents, :points, :title]
    end

    test "skips the expressions inside of an expression", %{filter: filter} do
      assert ref_names(filter, fn
               %Ash.Query.BooleanExpression{op: :and}, acc -> {:skip, acc}
               %Ash.Query.Ref{attribute: %{name: name}}, acc -> {:cont, [name | acc]}
               _, acc -> {:cont, acc}
             end) == [:title]
    end

    test "stops the walk", %{filter: filter} do
      assert ref_names(filter, fn
               %Ash.Query.Ref{attribute: %{name: name}}, acc -> {:halt, [name | acc]}
               _, acc -> {:cont, acc}
             end)
             |> length() == 1
    end
  end

  describe "in" do
    test "in can be done with references on both sides" do
      Post
      |> Ash.Changeset.for_create(:create, %{title: "dawg"})
      |> Ash.create!()

      Post
      |> Ash.Changeset.for_create(:create, %{title: "lame"})
      |> Ash.create!()

      assert [_] =
               Post
               |> Ash.Query.filter(title in cool_titles)
               |> Ash.read!()
    end

    test "a value on the left of `in` is cast to the item type of the reference on the right" do
      Post
      |> Ash.Changeset.for_create(:create, %{title: "foo"})
      |> Ash.create!()

      assert [_] =
               Post
               |> Ash.Query.filter(^"7" in lucky_numbers)
               |> Ash.read!()
    end

    test "a value on the left of `in` that can't be cast to the item type is an invalid filter" do
      query = Ash.Query.filter(Post, ^"not a number" in lucky_numbers)

      refute query.valid?
      assert [%Ash.Error.Query.InvalidFilterValue{}] = query.errors
    end
  end

  describe "comparison casting" do
    test "a value on the left of a comparison is cast to the type of the reference on the right" do
      Post
      |> Ash.Changeset.for_create(:create, %{title: "foo", points: 10})
      |> Ash.create!()

      assert [_] =
               Post
               |> Ash.Query.filter(^"5" < points)
               |> Ash.read!()
    end
  end

  describe "exists/2 errors" do
    test "returns a helpful error for invalid exists syntax" do
      expression = Ash.Expr.expr(exists(posts.title == "bar"))

      assert {:error, error} = Ash.Filter.hydrate_refs(expression, %{resource: User})

      message = error_message(error)

      assert message =~ "Invalid `exists/2` expression"
      assert message =~ "exists(foo.bar == \"bar\")"
      assert message =~ "exists(foo, bar == \"bar\")"
    end

    test "returns a helpful error for an unknown relationship" do
      expression = Ash.Expr.expr(exists(postz, true))

      assert {:error, error} = Ash.Filter.hydrate_refs(expression, %{resource: User})

      message = error_message(error)

      assert message =~ "Invalid `exists/2` expression"
      assert message =~ "Could not find a related resource at path [:postz]"
      assert message =~ "Ensure the relationship name is spelled correctly"
    end

    test "returns a helpful error for an unknown nested relationship" do
      expression = Ash.Expr.expr(exists(posts.comentz, true))

      assert {:error, error} = Ash.Filter.hydrate_refs(expression, %{resource: User})

      message = error_message(error)

      assert message =~ "Invalid `exists/2` expression"
      assert message =~ "Could not find a related resource at path [:posts, :comentz]"
    end
  end

  describe "exists/2" do
    test "hydrates valid exists syntax" do
      expression = Ash.Expr.expr(exists(posts, title == "bar"))

      assert {:ok, %Ash.Query.Exists{path: [:posts], expr: hydrated_expr}} =
               Ash.Filter.hydrate_refs(expression, %{resource: User})

      refute hydrated_expr == expression.expr
    end

    test "returns exists errors from filter policy checks" do
      assert {:error, error} = Ash.can({PolicyUser, :read}, nil)

      message = error_message(error)

      assert message =~ "Invalid `exists/2` expression"
      assert message =~ "Could not find a related resource at path [:postz]"
      assert message =~ "PolicyUser"
    end
  end

  describe "predicate optimization" do
    # Testing against the stringified query may be a bad idea, but its a quick win and we
    # can switch to actually checking the structure if this bites us
    test "equality does not simplify to `in`" do
      stringified_query =
        Post
        |> Ash.Query.filter(title == "foo" or title == "bar")
        |> inspect()

      assert stringified_query =~ ~S(title == "foo" or title == "bar")
    end

    test "in with equality does not simplify to `in`" do
      stringified_query =
        Post
        |> Ash.Query.filter(title in ["foo", "bar", "baz"] or title == "bar")
        |> inspect()

      assert stringified_query =~ ~S(title == "bar" or title in ["bar", "baz", "foo"])
    end

    test "multiple nested equality does not simplify to `in`" do
      import Ash.Expr
      keys = [:id]

      records =
        for i <- ["foo", "bar", "baz", "buz"] do
          %{id: i}
        end

      expr =
        Enum.reduce(records, expr(false), fn record, filter_expr ->
          all_keys_match_expr =
            Enum.reduce(keys, expr(true), fn key, key_expr ->
              expr(^key_expr and ^ref(key) == ^Map.get(record, key))
            end)

          expr(^filter_expr or ^all_keys_match_expr)
        end)

      stringified_query =
        Post
        |> Ash.Query.filter(^expr)
        |> inspect()

      assert stringified_query =~ ~S(id == "foo" or id == "bar" or id == "baz" or id == "buz")
    end

    test "in across ands in ors isn't optimized" do
      stringified_query =
        Post
        |> Ash.Query.filter(
          title == "foo" or
            (title == "bar" and points == 5) or
            (title == "baz" and points == 10)
        )
        |> inspect()

      assert stringified_query =~ ~S(title == "foo")
      assert stringified_query =~ ~S(title == "bar")
      assert stringified_query =~ ~S(title == "baz")
    end

    test "in with non-equality simplifies to `in`" do
      stringified_query =
        Post
        |> Ash.Query.filter(title in ["foo", "bar", "baz"] and title != "bar")
        |> inspect()

      assert stringified_query =~ ~S(title in ["baz", "foo"])
    end

    test "in with or-in does not simplify to `in`" do
      stringified_query =
        Post
        |> Ash.Query.filter(title in ["foo", "bar"] or title in ["bar", "baz"])
        |> inspect()

      assert stringified_query =~ ~S(title in ["bar", "foo"] or title in ["bar", "baz"])
    end

    test "in with and-in simplifies to `in` when multiple values overlap" do
      stringified_query =
        Post
        |> Ash.Query.filter(title in ["foo", "bar", "baz"] and title in ["bar", "baz", "bif"])
        |> inspect()

      assert stringified_query =~ ~S(title in ["bar", "baz"])
    end

    test "in with and-in simplifies to `eq` when one value overlaps" do
      stringified_query =
        Post
        |> Ash.Query.filter(title in ["foo", "bar"] and title in ["bar", "baz", "bif"])
        |> inspect()

      assert stringified_query =~ ~S(title == "bar")
    end

    test "duplicate not-equal filters are simplified correctly" do
      stringified_query =
        Post
        |> Ash.Query.filter(title != "foo")
        |> Ash.Query.filter(title != "foo")
        |> inspect()

      assert stringified_query =~ ~S(title != "foo")
    end
  end

  describe "no such function errors" do
    test "provide disambiguation" do
      assert_raise Ash.Error.Invalid, ~r/calculation with the same name/, fn ->
        User
        |> Ash.Query.filter(name_plus_text("text") == "foobar")
        |> Ash.read!()
      end
    end

    test "name the missing function" do
      assert_raise Ash.Error.Invalid, ~r/No such function not_a_function for resource/, fn ->
        Post
        |> Ash.Query.filter(not_a_function(title) == "foobar")
        |> Ash.read!()
      end
    end
  end

  describe "sigils" do
    test "can be compared against attributes" do
      %{id: post_id} =
        Post
        |> Ash.Changeset.for_create(:create, %{
          title: "title1",
          approved_at: ~U[2025-04-09 12:00:00Z]
        })
        |> Ash.create!()

      Post
      |> Ash.Changeset.for_create(:create, %{
        title: "title2",
        approved_at: ~U[2025-04-10 12:00:00Z]
      })
      |> Ash.create!()

      assert [%Post{id: ^post_id}] =
               Post
               |> Ash.Query.filter(approved_at == ~U[2025-04-09 12:00:00Z])
               |> Ash.read!()
    end
  end

  describe "simple attribute filters" do
    setup do
      post1 =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "title1", contents: "contents1", points: 1})
        |> Ash.create!()
        |> strip_metadata()

      post2 =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "title2", contents: "contents2", points: 2})
        |> Ash.create!()
        |> strip_metadata()

      %{post1: post1, post2: post2}
    end

    test "single filter field", %{post1: post1} do
      assert [^post1] =
               Post
               |> Ash.Query.filter(title == ^post1.title)
               |> Ash.read!()
               |> strip_metadata()
    end

    test "multiple filter field matches", %{post1: post1} do
      assert [^post1] =
               Post
               |> Ash.Query.filter(title == ^post1.title and contents == ^post1.contents)
               |> Ash.read!()
               |> strip_metadata()
    end

    test "no field matches" do
      assert [] =
               Post
               |> Ash.Query.filter(title == "no match")
               |> Ash.read!()
    end

    test "no field matches single record, but each matches one record", %{
      post1: post1,
      post2: post2
    } do
      assert [] =
               Post
               |> Ash.Query.filter(title == ^post1.title and contents == ^post2.contents)
               |> Ash.read!()
    end

    test "less than works", %{
      post1: post1,
      post2: post2
    } do
      assert [^post1] =
               Post
               |> Ash.Query.filter(points < 2)
               |> Ash.read!()
               |> strip_metadata()

      assert [^post1, ^post2] =
               Post
               |> Ash.Query.filter(points < 3)
               |> Ash.Query.sort(points: :asc)
               |> Ash.read!()
               |> strip_metadata()
    end

    test "greater than works", %{
      post1: post1,
      post2: post2
    } do
      assert [^post2] =
               Post
               |> Ash.Query.filter(points > 1)
               |> Ash.read!()
               |> strip_metadata()

      assert [^post1, ^post2] =
               Post
               |> Ash.Query.filter(points > 0)
               |> Ash.Query.sort(points: :asc)
               |> Ash.read!()
               |> strip_metadata()
    end
  end

  describe "where/2" do
    setup do
      post1 =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "title1", contents: "contents1", points: 1})
        |> Ash.create!()
        |> strip_metadata()

      post2 =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "title2", contents: "contents2", points: 2})
        |> Ash.create!()
        |> strip_metadata()

      %{post1: post1, post2: post2}
    end

    test "filters with keyword syntax", %{post1: post1} do
      assert [^post1] =
               Post
               |> Ash.Query.where(title: "title1")
               |> Ash.read!()
               |> strip_metadata()
    end

    test "filters with map syntax", %{post1: post1} do
      assert [^post1] =
               Post
               |> Ash.Query.where(%{title: "title1"})
               |> Ash.read!()
               |> strip_metadata()
    end

    test "combines with existing filter using and", %{post1: post1} do
      assert [^post1] =
               Post
               |> Ash.Query.where(title: [in: ["title1", "title2"]])
               |> Ash.Query.where(points: [less_than: 2])
               |> Ash.read!()
               |> strip_metadata()
    end

    test "filters with expression syntax via Ash.Expr.expr/1", %{post2: post2} do
      import Ash.Expr

      assert [^post2] =
               Post
               |> Ash.Query.where(expr(points > 1))
               |> Ash.read!()
               |> strip_metadata()
    end

    test "no-ops for nil" do
      query = Post |> Ash.Query.where(nil)
      assert query.filter == nil
    end

    test "no-ops for empty list" do
      query = Post |> Ash.Query.where([])
      assert query.filter == nil
    end
  end

  describe "embedded filters" do
    setup do
      Profile
      |> Ash.Changeset.for_create(:create, %{embedded_bio: %{title: "Dr.", bio: "foo"}})
      |> Ash.create!()

      Profile
      |> Ash.Changeset.for_create(:create, %{
        embedded_bio: %{title: "Highlander", bio: "There can be only one"}
      })
      |> Ash.create!()

      :ok
    end

    test "simple equality filters work" do
      assert [%Profile{embedded_bio: %EmbeddedBio{title: "Dr."}}] =
               Profile
               |> Ash.Query.filter(embedded_bio[:title] == "Dr.")
               |> Ash.read!()
    end

    test "expressions work on accessed values" do
      assert [%Profile{embedded_bio: %EmbeddedBio{title: "Highlander"}}] =
               Profile
               |> Ash.Query.filter(contains(embedded_bio[:bio], "can be only one"))
               |> Ash.read!()
    end
  end

  describe "relationship filters" do
    setup do
      post1 =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "title1", contents: "contents1", points: 1})
        |> Ash.create!()
        |> strip_metadata()

      post2 =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "title2", contents: "contents2", points: 2})
        |> Ash.create!()
        |> strip_metadata()

      post3 =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "title3", contents: "contents3", points: 3})
        |> Ash.Changeset.manage_relationship(:related_posts, [post1, post2],
          type: :append_and_remove
        )
        |> Ash.create!()
        |> strip_metadata()

      post4 =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "title4", contents: "contents4", points: 4})
        |> Ash.Changeset.manage_relationship(:related_posts, [post3], type: :append_and_remove)
        |> Ash.create!()
        |> strip_metadata()

      profile1 =
        Profile
        |> Ash.Changeset.for_create(:create, %{bio: "dope"})
        |> Ash.create!()
        |> strip_metadata()

      user1 =
        User
        |> Ash.Changeset.for_create(:create, %{name: "broseph"})
        |> Ash.Changeset.manage_relationship(:posts, [post1, post2], type: :append_and_remove)
        |> Ash.Changeset.manage_relationship(:profile, profile1, type: :append_and_remove)
        |> Ash.create!()
        |> strip_metadata()

      user2 =
        User
        |> Ash.Changeset.for_create(:create, %{name: "broseph", special: false})
        |> Ash.Changeset.manage_relationship(:posts, [post2], type: :append_and_remove)
        |> Ash.create!()
        |> strip_metadata()

      profile2 =
        Profile
        |> Ash.Changeset.for_create(:create, %{bio: "dope2"})
        |> Ash.Changeset.manage_relationship(:user, user2, type: :append_and_remove)
        |> Ash.create!()
        |> strip_metadata()

      %{
        post1: Ash.reload!(post1),
        post2: Ash.reload!(post2),
        post3: Ash.reload!(post3),
        post4: Ash.reload!(post4),
        profile1: Ash.reload!(profile1),
        user1: Ash.reload!(user1),
        user2: Ash.reload!(user2),
        profile2: Ash.reload!(profile2)
      }
    end

    test "filtering on a has_one relationship", %{profile2: profile2, user2: %{id: user2_id}} do
      assert [%{id: ^user2_id}] =
               User
               |> Ash.Query.filter(profile == ^profile2.id)
               |> Ash.read!()
    end

    test "filtering on a belongs_to relationship", %{profile1: %{id: id}, user1: user1} do
      assert [%{id: ^id}] =
               Profile
               |> Ash.Query.filter(user == ^user1.id)
               |> Ash.read!()
    end

    test "filtering on a has_many relationship", %{user2: %{id: user2_id}, post2: post2} do
      assert [%{id: ^user2_id}] =
               User
               |> Ash.Query.filter(posts == ^post2.id)
               |> Ash.read!()
    end

    test "filtering on a many_to_many relationship", %{post4: %{id: post4_id}, post3: post3} do
      assert [%{id: ^post4_id}] =
               Post
               |> Ash.Query.filter(related_posts == ^post3.id)
               |> Ash.read!()
    end

    test "filtering on a through relationship", %{post4: %{id: post4_id}, post3: post3} do
      assert [%{id: ^post4_id}] =
               Post
               |> Ash.Query.filter(same_related_posts == ^post3.id)
               |> Ash.read!()
    end

    test "relationship filters are honored when filtering on relationships", %{post2: post} do
      post = Ash.load!(post, [:special_author1, :author1])

      assert post.author1
      refute post.special_author1
    end
  end

  describe "filter subset logic" do
    test "can detect a filter is a subset of itself" do
      filter = Filter.parse!(Post, %{points: 1})

      assert Filter.strict_subset_of?(filter, filter)
    end

    test "can detect a filter is a subset of itself *and* something else" do
      filter = Filter.parse!(Post, points: 1)

      candidate = Filter.add_to_filter!(filter, title: "Title")

      assert Filter.strict_subset_of?(filter, candidate)
    end

    test "can detect a filter is not a subset of itself *or* something else" do
      filter = Filter.parse!(Post, points: 1)

      candidate = Filter.add_to_filter!(filter, [title: "Title"], :or)

      refute Filter.strict_subset_of?(filter, candidate)
    end

    test "can detect a filter is a subset based on a simplification" do
      query = Ash.Query.filter(Post, points in [1, 2])

      assert Ash.Query.superset_of?(query, points == 1)
      assert Ash.Query.subset_of?(query, points in [1, 2, 3])
      assert Ash.Query.equivalent_to?(query, points == 1 or points == 2)
    end

    test "can detect a filter is not a subset based on a simplification" do
      filter = Filter.parse!(Post, points: [in: [1, 2]])

      candidate = Filter.parse!(Post, points: 3)

      refute Filter.strict_subset_of?(filter, candidate)
    end

    test "can detect that `not is_nil(field)` is the same as `field is_nil false`" do
      filter = Filter.parse!(Post, not: [is_nil: :points])
      candidate = Filter.parse!(Post, points: [is_nil: false])

      assert Filter.strict_subset_of?(filter, candidate)
      assert Filter.strict_subset_of?(candidate, filter)
    end

    test "`not is_nil(field)` is a superset of `field == value`, never a subset" do
      not_nil = Filter.parse!(Post, points: [is_nil: false])
      specific = Filter.parse!(Post, points: 1)

      assert Filter.strict_subset_of?(not_nil, specific)
      refute Filter.strict_subset_of?(specific, not_nil)
    end

    test "can detect a more complicated scenario" do
      filter = Filter.parse!(Post, or: [[points: [in: [1, 2, 3]]], [points: 4], [points: 5]])

      candidate = Filter.parse!(Post, or: [[points: 1], [points: 3], [points: 5]])

      assert Filter.strict_subset_of?(filter, candidate)
    end

    test "can detect less than and greater than closing in on a single value" do
      filter = Filter.parse!(Post, points: [greater_than: 1, less_than: 3])

      candidate = Filter.parse!(Post, points: 2)

      assert Filter.strict_subset_of?(filter, candidate)
    end

    test "doesnt have false positives on less than and greater than closing in on a single value" do
      filter = Filter.parse!(Post, points: [greater_than: 1, less_than: 3])

      candidate = Filter.parse!(Post, points: 4)

      refute Filter.strict_subset_of?(filter, candidate)
    end

    test "understands unrelated negations" do
      filter = Filter.parse!(Post, or: [[points: [in: [1, 2, 3]]], [points: 4], [points: 5]])

      candidate =
        Filter.parse!(Post, or: [[points: 1], [points: 3], [points: 5]], not: [points: 7])

      assert Filter.strict_subset_of?(filter, candidate)
    end

    test "understands relationship filter subsets" do
      id1 = Ash.UUID.generate()
      id2 = Ash.UUID.generate()
      filter = Filter.parse!(Post, author1: [id: [in: [id1, id2]]])

      candidate = Filter.parse!(Post, author1: id1)

      assert Filter.strict_subset_of?(filter, candidate)
    end

    test "understands relationship filter subsets when a value coincides with the join field" do
      id1 = Ash.UUID.generate()
      id2 = Ash.UUID.generate()
      filter = Filter.parse!(Post, author1: [id: [in: [id1, id2]]])

      candidate = Filter.parse!(Post, author1_id: id1)

      assert Filter.strict_subset_of?(filter, candidate)
    end

    test "allows to omit the join field for belongs_to relationships" do
      id1 = Ash.UUID.generate()
      id2 = Ash.UUID.generate()
      filter = Filter.parse!(Post, author1: [in: [id1, id2]])

      candidate = Filter.parse!(Post, author1: id1)

      assert Filter.strict_subset_of?(filter, candidate)

      # aggregate
      assert Filter.parse!(Post, author1: [count_of_posts: 0])

      # calculation
      assert Filter.parse!(Post, author1: [has_friend: true])

      # relationship
      assert Filter.parse!(Post, author1: [profile: id1])

      # combinations
      assert Filter.parse!(Post, author1: [eq: 1, has_friend: true])
    end

    test "raises an error if the underlying parse returns an error" do
      filter = Filter.parse!(Post, points: 1)

      err =
        assert_raise(Ash.Error.Query.NoSuchField, fn ->
          Filter.add_to_filter!(filter, bad_field: "bad field")
        end)

      [bread_crumbs] = err.bread_crumbs
      assert bread_crumbs =~ "parsing addition of filter statement: [bad_field: \"bad field\"]"
      assert bread_crumbs =~ ", to resource: " <> (Post |> Module.split() |> Enum.join("."))
    end
  end

  describe "parse!" do
    test "raises an error if the statement is invalid" do
      err =
        assert_raise(Ash.Error.Invalid, fn ->
          Filter.parse!(Post, flarb: 1)
        end)

      [bread_crumbs] = err.bread_crumbs
      assert bread_crumbs =~ "parsing addition of filter statement: [flarb: 1]"
      assert bread_crumbs =~ ", to resource: " <> (Post |> Module.split() |> Enum.join("."))

      [inner_error] = err.errors
      [inner_error_context] = inner_error.bread_crumbs
      assert inner_error_context =~ "parsing addition of filter statement: [flarb: 1]"

      assert inner_error_context =~
               ", to resource: " <> (Post |> Module.split() |> Enum.join("."))
    end
  end

  describe "parse_input" do
    test "parse_input works when no private attributes are used" do
      Ash.Filter.parse_input!(Profile, bio: "foo")
    end

    test "parse_input fails when a private attribute is used" do
      Ash.Filter.parse!(Profile, private: "private")

      assert_raise(Ash.Error.Query.NoSuchField, fn ->
        Ash.Filter.parse_input!(Profile, private: "private")
      end)
    end

    test "parse_input rejects `lazy`, which would otherwise run an arbitrary MFA" do
      Ash.Filter.parse!(Profile, lazy: {{Kernel, :+, [1, 1]}})

      assert_raise(Ash.Error.Query.NoSuchField, fn ->
        Ash.Filter.parse_input!(Profile, lazy: {{Kernel, :+, [1, 1]}})
      end)
    end

    test "parse_input rejects `error`, which would otherwise call `exception/1` on an arbitrary module" do
      Ash.Filter.parse!(Profile, error: {Ash.Error.Query.NotFound, []})

      assert_raise(Ash.Error.Query.NoSuchField, fn ->
        Ash.Filter.parse_input!(Profile, error: {Ash.Error.Query.NotFound, []})
      end)
    end

    test "a valid nested predicate under a to-one relationship parses" do
      assert {:ok, _} =
               Ash.Filter.parse_input(Post, %{
                 "author1" => %{"name" => %{"contains" => "a"}}
               })

      assert {:ok, _} =
               Ash.Filter.parse_input(Post, %{
                 "author1" => [%{"name" => %{"contains" => "a"}}, %{"special" => true}]
               })
    end

    test "an unknown predicate nested under a to-one relationship returns an error" do
      assert {:error, %Ash.Error.Query.NoSuchFilterPredicate{key: "special", resource: User}} =
               Ash.Filter.parse_input(Post, %{
                 "author1" => %{
                   "name" => %{"contains" => "a", "special" => %{"eq" => true}}
                 }
               })

      query =
        Ash.Query.filter_input(Post, %{
          "author1" => %{"name" => %{"contains" => "a", "special" => %{"eq" => true}}}
        })

      refute query.valid?
      assert [%Ash.Error.Query.NoSuchFilterPredicate{key: "special"}] = query.errors
    end

    test "an invalid predicate value under a to-one relationship returns an error" do
      assert {:error, %Ash.Error.Query.InvalidFilterValue{}} =
               Ash.Filter.parse_input(Post, %{"author1" => %{"name" => %{"in" => "x"}}})

      assert {:error, %Ash.Error.Query.InvalidFilterValue{}} =
               Ash.Filter.parse_input(Post, %{"author1" => %{"name" => %{"is_nil" => "yes"}}})
    end

    test "a list of bare values under a to-one relationship returns the same error as a to-many" do
      assert {:error, %Ash.Error.Query.InvalidFilterValue{} = to_one} =
               Ash.Filter.parse_input(Post, %{"author1" => ["x"]})

      assert {:error, %Ash.Error.Query.InvalidFilterValue{} = to_many} =
               Ash.Filter.parse_input(User, %{"posts" => ["x"]})

      assert to_one.value == to_many.value
    end
  end

  describe "base_filter" do
    test "resources that apply to the base filter are returned" do
      %{id: id} =
        SoftDeletePost
        |> Ash.Changeset.for_create(:create, %{})
        |> Ash.create!()

      assert [%{id: ^id}] = Ash.read!(SoftDeletePost)
    end

    test "resources that don't apply to the base filter are not returned" do
      SoftDeletePost
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()
      |> Ash.destroy!()

      assert [] = Ash.read!(SoftDeletePost)
    end
  end

  describe "intersects/2" do
    test "works when provided" do
      User
      |> Ash.Changeset.for_create(:create, %{roles: [:foo, :bar]})
      |> Ash.create!()

      User
      |> Ash.Changeset.for_create(:create, %{roles: [:foo, :baz]})
      |> Ash.create!()

      assert [%{roles: [:foo, :bar]}] =
               User
               |> Ash.Query.filter(intersects(roles, [:bar]))
               |> Ash.read!()

      assert [] =
               User
               |> Ash.Query.filter(intersects(roles, [:buz]))
               |> Ash.read!()
    end

    test "works for checking if the second argument is nil" do
      User
      |> Ash.Changeset.for_create(:create, %{roles: nil})
      |> Ash.create!()

      User
      |> Ash.Changeset.for_create(:create, %{roles: [:buz, :baz]})
      |> Ash.create!()

      assert [] =
               User
               |> Ash.Query.filter(has(roles, nil))
               |> Ash.read!()
    end

    test "works for checking if array is nil" do
      User
      |> Ash.Changeset.for_create(:create, %{roles: nil})
      |> Ash.create!()

      User
      |> Ash.Changeset.for_create(:create, %{roles: [:buz, :baz]})
      |> Ash.create!()

      assert [] =
               User
               |> Ash.Query.filter(has(roles, :foo))
               |> Ash.read!()
    end
  end

  describe "has/2" do
    test "works when provided" do
      User
      |> Ash.Changeset.for_create(:create, %{roles: [:foo, :bar]})
      |> Ash.create!()

      User
      |> Ash.Changeset.for_create(:create, %{roles: [:foo, :baz]})
      |> Ash.create!()

      assert [%{roles: [:foo, :bar]}] =
               User
               |> Ash.Query.filter(has(roles, :bar))
               |> Ash.read!()

      assert [] =
               User
               |> Ash.Query.filter(has(roles, :Foo))
               |> Ash.read!()
    end

    test "works for checking if array is nil" do
      User
      |> Ash.Changeset.for_create(:create, %{roles: nil})
      |> Ash.create!()

      User
      |> Ash.Changeset.for_create(:create, %{roles: [:buz, :baz]})
      |> Ash.create!()

      assert [] =
               User
               |> Ash.Query.filter(has(roles, :foo))
               |> Ash.read!()
    end
  end

  describe "contains/2" do
    test "works for simple strings" do
      Post
      |> Ash.Changeset.for_create(:create, %{title: "foobar"})
      |> Ash.create!()

      Post
      |> Ash.Changeset.for_create(:create, %{title: "bazbuz"})
      |> Ash.create!()

      assert [%{title: "foobar"}] =
               Post
               |> Ash.Query.filter(contains(title, "oba"))
               |> Ash.read!()
    end

    test "works for simple strings with a case insensitive search term" do
      Post
      |> Ash.Changeset.for_create(:create, %{title: "foobar"})
      |> Ash.create!()

      Post
      |> Ash.Changeset.for_create(:create, %{title: "bazbuz"})
      |> Ash.create!()

      assert [%{title: "foobar"}] =
               Post
               |> Ash.Query.filter(contains(title, ^%Ash.CiString{string: "OBA"}))
               |> Ash.read!()
    end

    test "works for case insensitive strings" do
      Post
      |> Ash.Changeset.for_create(:create, %{category: "foobar"})
      |> Ash.create!()

      Post
      |> Ash.Changeset.for_create(:create, %{category: "bazbuz"})
      |> Ash.create!()

      assert [%{category: %Ash.CiString{string: "foobar"}}] =
               Post
               |> Ash.Query.filter(contains(category, "OBA"))
               |> Ash.read!()
    end
  end

  describe "length/1" do
    test "with an attribute" do
      user1 =
        User
        |> Ash.Changeset.for_create(:create, %{roles: [:user]})
        |> Ash.create!()

      _user2 =
        User
        |> Ash.Changeset.for_create(:create, %{roles: []})
        |> Ash.create!()

      user1_id = user1.id

      assert [%User{id: ^user1_id}] =
               User
               |> Ash.Query.filter(length(roles) > 0)
               |> Ash.read!()
    end

    test "with an explicit list" do
      user1 =
        User
        |> Ash.Changeset.for_create(:create, %{roles: [:user]})
        |> Ash.create!()

      user1_id = user1.id
      explicit_list = [:foo]

      assert [%User{id: ^user1_id}] =
               User
               |> Ash.Query.filter(length(^explicit_list) > 0)
               |> Ash.read!()

      assert [] =
               User
               |> Ash.Query.filter(length(^explicit_list) > 1)
               |> Ash.read!()
    end

    test "when nil" do
      user1 =
        User
        |> Ash.Changeset.for_create(:create, %{roles: [:user]})
        |> Ash.create!()

      _user2 =
        User
        |> Ash.Changeset.for_create(:create)
        |> Ash.create!()

      user1_id = user1.id

      assert [%User{id: ^user1_id}] =
               User
               |> Ash.Query.filter(length(roles || []) > 0)
               |> Ash.read!()
    end

    test "with bad input" do
      User
      |> Ash.Changeset.for_create(:create, %{name: "fred"})
      |> Ash.create!()

      assert_raise(Ash.Error.Unknown, fn ->
        User
        |> Ash.Query.filter(length(name) > 0)
        |> Ash.read!()
      end)
    end
  end

  describe "get_path/2" do
    test "it can be used by name" do
      profile =
        Profile
        |> Ash.Changeset.for_create(:create, %{embedded_bio: %{title: "fred"}})
        |> Ash.create!()

      profile_id = profile.id

      Profile
      |> Ash.Changeset.for_create(:create, %{embedded_bio: %{title: "george"}})
      |> Ash.create!()

      assert [%{id: ^profile_id}] =
               Profile
               |> Ash.Query.filter(get_path(embedded_bio, :title) == "fred")
               |> Ash.read!()
    end

    test "it can be used with strings" do
      Ash.create!(Image, %{meta: %{"not-viewed" => true}})
      |> Ash.Changeset.for_update(:update)
      |> Ash.update!(load: :viewed?)
    end

    test "it can be used with arguments" do
      profile =
        Profile
        |> Ash.Changeset.for_create(:create, %{embedded_bio: %{title: "fred"}})
        |> Ash.create!()

      profile_id = profile.id

      Profile
      |> Ash.Changeset.for_create(:create, %{embedded_bio: %{title: "george"}})
      |> Ash.create!()

      assert [%{id: ^profile_id}] =
               Profile
               |> Ash.Query.for_read(:get_path_search, %{input: %{title: "fred"}})
               |> Ash.read!()
    end
  end

  test "errors are not produced by eager evaluation" do
    assert [] =
             User
             |> Ash.Query.for_read(:with_invalid_value_behind_is_nil_check, %{})
             |> Ash.read!()
  end

  describe "calls in filters" do
    test "calls are evaluated and can be used in predicates" do
      post1 =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "title1", contents: "contents1", points: 2})
        |> Ash.create!()

      post_id = post1.id

      assert [%Post{id: ^post_id}] =
               Post
               |> Ash.Query.filter(points + 1 == 3)
               |> Ash.read!()
    end

    test "function calls are evaluated properly" do
      post1 =
        Post
        |> Ash.Changeset.for_create(:create, %{
          title: "title1",
          approved_at: DateTime.new!(Date.utc_today() |> Date.add(-7), Time.utc_now())
        })
        |> Ash.create!()

      Post
      |> Ash.Changeset.for_create(:create, %{
        title: "title1",
        approved_at: DateTime.new!(Date.utc_today() |> Date.add(-7 * 4), Time.utc_now())
      })
      |> Ash.create!()

      post_id = post1.id

      assert [%Post{id: ^post_id}] =
               Post
               |> Ash.Query.filter(approved_at > ago(2, :week))
               |> Ash.read!()
    end

    test "now() evaluates to the current datetime" do
      post1 =
        Post
        |> Ash.Changeset.for_create(:create, %{
          title: "title1",
          approved_at: DateTime.new!(Date.utc_today() |> Date.add(7), Time.utc_now())
        })
        |> Ash.create!()

      Post
      |> Ash.Changeset.for_create(:create, %{
        title: "title1",
        approved_at: DateTime.new!(Date.utc_today() |> Date.add(-7), Time.utc_now())
      })
      |> Ash.create!()

      post_id = post1.id

      assert [%Post{id: ^post_id}] =
               Post
               |> Ash.Query.filter(approved_at > now())
               |> Ash.read!()
    end

    test "start_of_day() respects timezone" do
      approved_at = ~U[2025-04-09 12:00:00Z]

      nz_start_of_day =
        approved_at
        |> DateTime.shift_zone!("Pacific/Auckland")
        |> DateTime.to_date()
        |> DateTime.new!(Time.new!(0, 0, 0), "Pacific/Auckland")
        |> DateTime.shift_zone!("Etc/UTC")

      just_before_nz_start_of_day =
        nz_start_of_day
        |> DateTime.shift(second: -1)

      post1 =
        Post
        |> Ash.Changeset.for_create(:create, %{
          title: "title1",
          approved_at: nz_start_of_day
        })
        |> Ash.create!()

      post2 =
        Post
        |> Ash.Changeset.for_create(:create, %{
          title: "title2",
          approved_at: just_before_nz_start_of_day
        })
        |> Ash.create!()

      post1_id = post1.id

      assert [%Post{id: ^post1_id}] =
               Post
               |> Ash.Query.filter(
                 approved_at >= start_of_day(^nz_start_of_day, "Pacific/Auckland")
               )
               |> Ash.read!()

      post2_id = post2.id

      assert [%Post{id: ^post2_id}] =
               Post
               |> Ash.Query.filter(
                 approved_at < start_of_day(^nz_start_of_day, "Pacific/Auckland")
               )
               |> Ash.read!()
    end
  end

  test "using tuple instead of keyword list does not raise an error" do
    Post
    |> Ash.Query.filter(id: {:in, [Ash.UUID.generate()]})
    |> Ash.read!()
  end

  test "parsing input with embedded references works" do
    Profile
    |> Ash.Changeset.for_create(:create, %{
      embedded_bio: %{title: "Mr."}
    })
    |> Ash.create!()

    Profile
    |> Ash.Changeset.for_create(:create, %{
      embedded_bio: %{title: "Dr."}
    })
    |> Ash.create!()

    assert [%{embedded_bio: %{title: "Dr."}}] =
             Profile
             |> Ash.Query.filter_input(%{embedded_bio: %{at_path: [:title], eq: "Dr."}})
             |> Ash.read!()
  end

  describe "is_distinct_from/2 and is_not_distinct_from/2" do
    test "is_distinct_from with nil values" do
      _post1 =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "post1", category: nil})
        |> Ash.create!()

      post2 =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "post2", category: "tech"})
        |> Ash.create!()

      # NULL IS DISTINCT FROM NULL -> false, so this should only return post2
      results =
        Post
        |> Ash.Query.filter(is_distinct_from(category, nil))
        |> Ash.read!()

      assert length(results) == 1
      assert hd(results).id == post2.id
    end

    test "is_not_distinct_from with nil values" do
      post1 =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "post1", category: nil})
        |> Ash.create!()

      _post2 =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "post2", category: "tech"})
        |> Ash.create!()

      # NULL IS NOT DISTINCT FROM NULL -> true, so this should only return post1
      results =
        Post
        |> Ash.Query.filter(is_not_distinct_from(category, nil))
        |> Ash.read!()

      assert length(results) == 1
      assert hd(results).id == post1.id
    end

    test "is_distinct_from with non-nil values" do
      _post1 =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "post1", category: "tech"})
        |> Ash.create!()

      post2 =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "post2", category: "news"})
        |> Ash.create!()

      results =
        Post
        |> Ash.Query.filter(is_distinct_from(category, "tech"))
        |> Ash.read!()

      assert length(results) == 1
      assert hd(results).id == post2.id
    end

    test "is_not_distinct_from with non-nil values" do
      post1 =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "post1", category: "tech"})
        |> Ash.create!()

      _post2 =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "post2", category: "news"})
        |> Ash.create!()

      results =
        Post
        |> Ash.Query.filter(is_not_distinct_from(category, "tech"))
        |> Ash.read!()

      assert length(results) == 1
      assert hd(results).id == post1.id
    end

    test "is_distinct_from with literals is eagerly evaluated" do
      assert Image
             |> Ash.Query.filter(is_distinct_from("jpg", "png"))
             |> inspect() =~
               ~S(filter: #Ash.Filter<true>)

      assert Image
             |> Ash.Query.filter(is_distinct_from("jpg", nil))
             |> inspect() =~
               ~S(filter: #Ash.Filter<true>)

      assert Image
             |> Ash.Query.filter(is_distinct_from("jpg", "jpg"))
             |> inspect() =~
               ~S(filter: #Ash.Filter<false>)
    end

    test "is_not_distinct_from with literals is eagerly evaluated" do
      assert Image
             |> Ash.Query.filter(is_not_distinct_from("jpg", "png"))
             |> inspect() =~
               ~S(filter: #Ash.Filter<false>)

      assert Image
             |> Ash.Query.filter(is_not_distinct_from("jpg", nil))
             |> inspect() =~
               ~S(filter: #Ash.Filter<false>)

      assert Image
             |> Ash.Query.filter(is_not_distinct_from("jpg", "jpg"))
             |> inspect() =~
               ~S(filter: #Ash.Filter<true>)
    end
  end

  defmodule NoJoinDataLayer do
    @moduledoc false
    use Spark.Dsl.Extension, sections: []

    @behaviour Ash.DataLayer

    @impl true
    def can?(_, {:join, _}), do: false
    def can?(_, {:filter_relationship, _}), do: true
    def can?(_, {:filter_expr, _}), do: true
    def can?(_, :filter), do: true
    def can?(_, :boolean_filter), do: true
    def can?(_, :expression_calculation), do: true
    def can?(_, :nested_expressions), do: true
    def can?(_, :read), do: true
    def can?(_, _), do: false

    @impl true
    def resource_to_query(resource, _), do: %{resource: resource}

    @impl true
    def run_query(_, _), do: {:ok, []}
  end

  defmodule NoJoinAuthor do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: NoJoinDataLayer

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
    end

    actions do
      defaults [:read]
    end
  end

  defmodule NoJoinComment do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: NoJoinDataLayer

    attributes do
      uuid_primary_key :id
      attribute :title, :string, public?: true
      attribute :body, :string, public?: true
      attribute :post_id, :uuid, public?: true
    end

    actions do
      defaults [:read]
    end
  end

  defmodule NoJoinPost do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: NoJoinDataLayer

    attributes do
      uuid_primary_key :id
      attribute :title, :string, public?: true
    end

    actions do
      defaults [:read]
    end

    relationships do
      belongs_to :author, NoJoinAuthor, public?: true
      has_many :comments, NoJoinComment, destination_attribute: :post_id, public?: true
    end
  end

  describe "map_reduce/3" do
    test "threads the accumulator through every expression" do
      filter = Filter.parse!(Post, expr(title == "foo" and (points > 1 or contents == "bar")))

      {mapped, visited} =
        Filter.map_reduce(filter, [], fn
          %Ash.Query.Ref{attribute: %{name: name}} = ref, acc -> {ref, [name | acc]}
          other, acc -> {other, acc}
        end)

      assert mapped == filter
      assert Enum.sort(visited) == [:contents, :points, :title]
    end

    test "replaces expressions like map/2" do
      filter = Filter.parse!(Post, expr(points > 1 and points < 10))

      {mapped, count} =
        Filter.map_reduce(filter, 0, fn
          %Ash.Query.Operator.GreaterThan{} = op, count -> {%{op | right: 5}, count + 1}
          other, count -> {other, count}
        end)

      assert count == 1

      assert mapped ==
               Filter.map(filter, fn
                 %Ash.Query.Operator.GreaterThan{} = op -> %{op | right: 5}
                 other -> other
               end)

      assert %Ash.Query.BooleanExpression{left: %Ash.Query.Operator.GreaterThan{right: 5}} =
               mapped.expression
    end

    test "does not traverse into the result of {:halt, expr}" do
      filter = Filter.parse!(Post, expr(not (points > 1)))

      {mapped, visited} =
        Filter.map_reduce(filter, [], fn
          %Ash.Query.Not{} = not_expr, acc -> {{:halt, not_expr}, [:not | acc]}
          other, acc -> {other, [other.__struct__ | acc]}
        end)

      assert mapped == filter
      refute Ash.Query.Operator.GreaterThan in visited
      assert :not in visited
    end

    test "works on bare expressions and empty filters" do
      empty = %Filter{resource: Post, expression: nil}
      assert {^empty, :untouched} = Filter.map_reduce(empty, :untouched, &{&1, &2})

      assert {[1, {2, 3}], 6} =
               Filter.map_reduce([1, {2, 3}], 0, fn
                 value, acc when is_integer(value) -> {value, acc + value}
                 other, acc -> {other, acc}
               end)
    end
  end

  describe "data layers that cannot join" do
    test "one ref through a relationship is allowed" do
      assert %{valid?: true} = Ash.Query.filter(NoJoinPost, comments.title == "foo")
    end

    test "two refs through the same relationship are allowed" do
      assert %{valid?: true} = Ash.Query.filter(NoJoinPost, comments.title == comments.body)
    end

    test "refs through two different relationships are still rejected" do
      assert %{valid?: false} = Ash.Query.filter(NoJoinPost, comments.title == author.name)
    end
  end

  defp error_message(error) when is_binary(error), do: error
  defp error_message(error), do: Exception.message(error)

  defmodule AtPathAddress do
    @moduledoc false
    use Ash.Resource, data_layer: :embedded

    attributes do
      attribute(:city, :string, public?: true)
      attribute(:door_code, :string, public?: false)
    end

    actions do
      defaults([:read, create: [:city, :door_code]])
    end
  end

  defmodule AtPathProfile do
    @moduledoc false
    use Ash.Resource, data_layer: :embedded

    attributes do
      attribute(:bio, :string, public?: true)
      attribute(:ssn, :string, public?: false)
      attribute(:address, AtPathAddress, public?: true)
      attribute(:secret_address, AtPathAddress, public?: false)
    end

    actions do
      defaults([:read, create: [:bio, :ssn, :address, :secret_address]])
    end
  end

  defmodule AtPathPerson do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:name, :string, public?: true)
      attribute(:profile, AtPathProfile, public?: true)
      attribute(:profiles, {:array, AtPathProfile}, public?: true)

      attribute(:anything, :union,
        public?: true,
        constraints: [
          types: [
            profile: [type: AtPathProfile, tag: :type, tag_value: "profile"],
            text: [type: :string]
          ]
        ]
      )

      attribute(:settings, :map,
        public?: true,
        constraints: [fields: [theme: [type: :string], token: [type: :string]]]
      )

      attribute(:extra, :map, public?: true)
    end

    actions do
      defaults([:read, create: :*])
    end
  end

  defp read_at_path_input(filter) do
    AtPathPerson
    |> Ash.Query.filter_input(filter)
    |> Ash.read()
  end

  defp at_path_names({:ok, people}), do: {:ok, people |> Enum.map(& &1.name) |> Enum.sort()}
  defp at_path_names(other), do: other

  defp seed_at_path_people(_context) do
    for {name, ssn, city, door_code} <- [
          {"alice", "123-45-6789", "Springfield", "1111"},
          {"bob", "987-65-4321", "Shelbyville", "2222"}
        ] do
      profile = %{
        bio: "#{name} bio",
        ssn: ssn,
        address: %{city: city, door_code: door_code},
        secret_address: %{city: "Hidden", door_code: door_code}
      }

      Ash.Seed.seed!(AtPathPerson, %{
        name: name,
        profile: profile,
        profiles: [profile],
        settings: %{theme: "dark", token: name},
        extra: %{"anything" => name}
      })
    end

    :ok
  end

  describe "at_path input: private keys are rejected" do
    setup :seed_at_path_people

    test "a private attribute of an embedded resource" do
      assert {:error, %Ash.Error.Invalid{}} =
               read_at_path_input(%{"profile" => %{"at_path" => ["ssn"], "eq" => "123-45-6789"}})

      assert {:error, %Ash.Error.Invalid{}} =
               read_at_path_input(%{
                 "profile" => %{"at_path" => [:ssn], "string_starts_with" => "987"}
               })

      assert {:error, %Ash.Error.Invalid{}} =
               read_at_path_input(profile: [at_path: [:ssn], greater_than: "500"])
    end

    test "a private attribute of a nested embedded resource" do
      assert {:error, %Ash.Error.Invalid{}} =
               read_at_path_input(%{
                 "profile" => %{"at_path" => ["address", "door_code"], "eq" => "1111"}
               })
    end

    test "a public attribute below a private one" do
      assert {:error, %Ash.Error.Invalid{}} =
               read_at_path_input(%{
                 "profile" => %{"at_path" => ["secret_address", "city"], "eq" => "Hidden"}
               })
    end

    test "a key that is not an attribute of the embedded resource" do
      assert {:error, %Ash.Error.Invalid{}} =
               read_at_path_input(%{"profile" => %{"at_path" => ["__meta__"], "is_nil" => false}})
    end

    test "a private attribute inside an array of embedded resources" do
      assert {:error, %Ash.Error.Invalid{}} =
               read_at_path_input(%{
                 "profiles" => %{"at_path" => [0, "ssn"], "eq" => "123-45-6789"}
               })
    end

    test "a private attribute of an embedded resource in a union" do
      assert {:error, %Ash.Error.Invalid{}} =
               read_at_path_input(%{"anything" => %{"at_path" => ["ssn"], "eq" => "123-45-6789"}})
    end

    test "naming the private attribute directly is rejected too" do
      assert {:error, %Ash.Error.Invalid{}} =
               read_at_path_input(%{"profile" => %{"ssn" => "123-45-6789"}})
    end

    test "get_path and access syntax in an expression given as input" do
      assert {:error, %Ash.Error.Invalid{}} =
               read_at_path_input(Ash.Expr.expr(get_path(profile, [:ssn]) == "123-45-6789"))

      assert {:error, %Ash.Error.Invalid{}} =
               read_at_path_input(Ash.Expr.expr(profile[:ssn] == "123-45-6789"))

      assert {:error, %Ash.Error.Invalid{}} =
               read_at_path_input(Ash.Expr.expr(profile[:address][:door_code] == "1111"))
    end
  end

  describe "at_path input: public keys still work" do
    setup :seed_at_path_people

    test "a public attribute of an embedded resource" do
      assert {:ok, ["alice"]} =
               at_path_names(
                 read_at_path_input(%{"profile" => %{"at_path" => ["bio"], "eq" => "alice bio"}})
               )
    end

    test "a public attribute of a nested embedded resource" do
      assert {:ok, ["alice"]} =
               at_path_names(
                 read_at_path_input(%{
                   "profile" => %{"at_path" => ["address", "city"], "eq" => "Springfield"}
                 })
               )
    end

    test "fields of a map with field constraints" do
      assert {:ok, ["bob"]} =
               at_path_names(
                 read_at_path_input(%{"settings" => %{"at_path" => ["token"], "eq" => "bob"}})
               )
    end

    test "keys of a map without field constraints" do
      assert {:ok, ["alice"]} =
               at_path_names(
                 read_at_path_input(%{"extra" => %{"at_path" => ["anything"], "eq" => "alice"}})
               )
    end

    test "get_path and access syntax in an expression given as input" do
      assert {:ok, ["alice"]} =
               at_path_names(
                 read_at_path_input(Ash.Expr.expr(get_path(profile, [:bio]) == "alice bio"))
               )

      assert {:ok, ["bob"]} =
               at_path_names(
                 read_at_path_input(Ash.Expr.expr(profile[:address][:city] == "Shelbyville"))
               )
    end
  end

  describe "at_path input: not" do
    setup :seed_at_path_people

    test "applies the outer at_path to the negated predicates" do
      assert {:ok, ["bob"]} =
               at_path_names(
                 read_at_path_input(%{
                   "profile" => %{"at_path" => ["bio"], "not" => %{"eq" => "alice bio"}}
                 })
               )

      assert {:ok, ["bob"]} =
               at_path_names(
                 read_at_path_input(profile: [at_path: [:bio], not: [eq: "alice bio"]])
               )

      assert {:ok, ["bob"]} =
               at_path_names(
                 read_at_path_input(%{"profile" => %{"at_path" => ["bio"], "not" => "alice bio"}})
               )
    end

    test "an at_path inside not is relative to the outer one" do
      assert {:ok, ["bob"]} =
               at_path_names(
                 read_at_path_input(%{
                   "profile" => %{
                     "at_path" => ["address"],
                     "not" => %{"at_path" => ["city"], "eq" => "Springfield"}
                   }
                 })
               )
    end

    test "rejects private keys" do
      assert {:error, %Ash.Error.Invalid{}} =
               read_at_path_input(%{
                 "profile" => %{"at_path" => ["ssn"], "not" => %{"eq" => "123-45-6789"}}
               })

      assert {:error, %Ash.Error.Invalid{}} =
               read_at_path_input(%{
                 "profile" => %{"not" => %{"at_path" => ["ssn"], "eq" => "123-45-6789"}}
               })

      assert {:error, %Ash.Error.Invalid{}} =
               read_at_path_input(%{
                 "profile" => %{
                   "at_path" => ["address"],
                   "not" => %{"at_path" => ["door_code"], "eq" => "1111"}
                 }
               })
    end

    test "without at_path is unchanged" do
      assert {:ok, ["bob"]} =
               at_path_names(read_at_path_input(%{"name" => %{"not" => %{"eq" => "alice"}}}))

      assert {:ok, ["bob"]} = at_path_names(read_at_path_input(%{"name" => %{"not" => "alice"}}))
      assert {:ok, ["bob"]} = at_path_names(read_at_path_input(name: [not: [eq: "alice"]]))
    end
  end

  describe "at_path in trusted filters" do
    setup :seed_at_path_people

    test "can use private keys" do
      assert ["alice"] =
               AtPathPerson
               |> Ash.Query.filter(get_path(profile, [:ssn]) == "123-45-6789")
               |> Ash.read!()
               |> Enum.map(& &1.name)
    end
  end
end
