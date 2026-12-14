# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Actions.AggregateTest do
  @moduledoc false
  use ExUnit.Case, async: true

  require Ash.Expr
  require Ash.Query

  alias Ash.Test.Domain, as: Domain

  defmodule Comment.ReadActionModifyQuery do
    def modify(_ash_query, _ecto_query) do
      raise "Should raise!"
    end
  end

  defmodule Comment.FilterByThingArgument do
    def modify(ash_query, data_layer_query) do
      filter = Ash.Filter.parse!(ash_query.resource, thing: ash_query.arguments.thing)
      Ash.DataLayer.filter(data_layer_query, filter, ash_query.resource)
    end
  end

  defmodule Comment do
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]

      read :with_modify_query do
        modify_query {Comment.ReadActionModifyQuery, :modify, []}
      end

      read :by_thing_argument do
        argument :thing, :string, allow_nil?: false
        modify_query {Comment.FilterByThingArgument, :modify, []}
      end
    end

    attributes do
      uuid_primary_key :id

      attribute :public, :boolean do
        public?(true)
        default false
      end

      attribute :thing, :string do
        public?(true)
      end

      attribute :thing2, :decimal do
        public?(true)
      end

      attribute :thing3, :integer do
        public?(true)
      end

      attribute :thing4, :utc_datetime_usec do
        public?(true)
      end

      create_timestamp :created_at
    end

    calculations do
      calculate :doubled_thing3, :integer, expr(thing3 * 2) do
        public?(true)
      end
    end

    relationships do
      belongs_to :post, Ash.Test.Actions.AggregateTest.Post do
        public?(true)
      end

      belongs_to :parent, Ash.Test.Actions.AggregateTest.Comment do
        public? true
      end

      has_many :children, Ash.Test.Actions.AggregateTest.Comment do
        destination_attribute :parent_id
      end
    end

    policies do
      policy do
        condition(always())
        authorize_if expr(public == true)
      end
    end

    aggregates do
      count :count_of_children_relationship_based, :children

      count :count_of_child_posts, [:children, :post]

      count :count_of_children_resource_based, Comment do
        filter expr(parent_id == parent(id))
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
      defaults [:read, :create, :update, :destroy]
    end

    attributes do
      uuid_primary_key :id, writable?: true
    end

    defimpl Ash.ToTenant do
      def to_tenant(tenant, _resource), do: tenant.id
    end
  end

  defmodule Post do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]
      read :unpublic

      read :with_foo do
        prepare build(filter: [foo: true])
      end
    end

    attributes do
      uuid_primary_key :id

      attribute :title, :string do
        public?(true)
      end

      attribute :views, :integer

      attribute :public, :boolean do
        public?(true)
        default false
      end

      attribute :tenant, :string do
        public?(true)
      end

      attribute :thing, :string do
        public?(true)
      end

      attribute :foo, :boolean, default: false, public?: true
    end

    multitenancy do
      global? true
      strategy :attribute
      attribute :tenant
    end

    aggregates do
      count :count_of_comments, :comments do
        public? false
      end

      count :count_of_comments_matching_actor, :comments do
        public? false
        filter expr(thing == ^actor(:name))
      end

      count :count_of_posts, [:comments, :post] do
        public? false
      end

      count :count_of_comment_posts_with_matching_things, [:comments, :post] do
        public? false
        join_filter(:comments, expr(parent(thing) == thing))
      end

      count :count_of_posts_of_commented_replies, [:comments, :post] do
        public? false

        join_filter(
          :comments,
          expr(exists(children, public == true and exists(post, not is_nil(id))))
        )
      end

      count :count_of_comments_unauthorized, :comments do
        public? true
        authorize? false
      end

      count :count_of_comments_modify_query, :comments do
        public? true
        read_action :with_modify_query
      end

      min :min_of_thing2, :comments, :thing2 do
        public? true
        authorize? false
      end

      first :first_comment_public_or_false, :comments, :public do
        public? true
        authorize? false
        default false
      end

      first :first_unrelated_comment_public, Comment, :public do
        public? true
        authorize? false
        default true
        filter expr(thing == "unrelated-first-public")
      end

      max :max_of_thing2, :comments, :thing2 do
        public? true
        authorize? false
      end

      avg :average_of_thing2, :comments, :thing2 do
        public? true
        authorize? false
      end

      min :min_of_thing3, :comments, :thing3 do
        public? true
        authorize? false
      end

      max :max_of_thing3, :comments, :thing3 do
        public? true
        authorize? false
      end

      avg :average_of_thing3, :comments, :thing3 do
        public? true
        authorize? false
      end

      min :min_of_thing4, :comments, :thing4 do
        public? true
        authorize? false
      end

      max :max_of_thing4, :comments, :thing4 do
        public? true
        authorize? false
      end

      sum :sum_of_doubled_thing3, :comments, :doubled_thing3 do
        public? true
        authorize? false
      end

      sum :sum_of_count_of_children_relationship_based,
          :comments,
          :count_of_children_relationship_based

      sum :sum_of_count_of_children_resource_based, :comments, :count_of_children_resource_based

      sum :sum_of_count_of_child_posts, :comments, :count_of_child_posts
    end

    relationships do
      has_many :comments, Comment do
        public?(true)
      end

      has_many :latest_comments, Comment do
        limit(2)
        sort created_at: :desc
        public?(true)
      end
    end

    policies do
      policy action(:read) do
        authorize_if expr(public == true)
      end

      policy action(:unpublic) do
        authorize_if expr(public == false)
      end
    end
  end

  defmodule ScopedCount do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults [:read, create: :*]

      read :public_only do
        prepare build(filter: [public: true])
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :public, :boolean, public?: true, default: false
    end
  end

  defmodule NoPrimaryReadComment do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      defaults create: :*
      read :list
    end

    attributes do
      uuid_primary_key :id
      attribute :post_id, :uuid, public?: true
      attribute :parent_id, :uuid, public?: true
    end

    relationships do
      has_many :replies, __MODULE__ do
        destination_attribute :parent_id
        read_action :list
      end
    end
  end

  defmodule NoPrimaryReadPost do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      defaults [:read, create: :*]
    end

    attributes do
      uuid_primary_key :id
    end

    relationships do
      has_many :comments, NoPrimaryReadComment do
        destination_attribute :post_id
        read_action :list
      end

      has_many :comments_without_read_action, NoPrimaryReadComment do
        destination_attribute :post_id
      end
    end

    aggregates do
      count :comment_count, :comments do
        read_action :list
      end

      count :reply_count, [:comments, :replies] do
        read_action :list
      end

      count :comment_count_without_read_action, :comments_without_read_action
    end
  end

  describe "Ash.aggregate" do
    test "aggregates with a path are rejected" do
      assert {:error,
              %Ash.Error.Invalid{
                errors: [%Ash.Error.Query.InvalidQuery{field: :path, value: [:comments]} = error]
              }} =
               Ash.aggregate(Post, {:total, :sum, path: [:comments], field: :thing3},
                 authorize?: false
               )

      assert Exception.message(error) =~ "against Ash.Test.Actions.AggregateTest.Comment"

      assert {:error, %Ash.Error.Invalid{errors: [%Ash.Error.Query.InvalidQuery{field: :path}]}} =
               Ash.count(Post, path: [:comments], authorize?: false)
    end

    test "an aggregate's read_action filter is not bypassed by a supplied `action`" do
      ScopedCount |> Ash.Changeset.for_create(:create, %{public: true}) |> Ash.create!()
      ScopedCount |> Ash.Changeset.for_create(:create, %{public: false}) |> Ash.create!()

      assert %{c: 1} =
               Ash.aggregate!(ScopedCount, {:c, :count, [read_action: :public_only]},
                 authorize?: false
               )

      assert %{c: 1} =
               Ash.aggregate!(ScopedCount, {:c, :count, [read_action: :public_only]},
                 action: :read,
                 authorize?: false
               )
    end

    test "allows counting records" do
      assert %{count: 0} = Ash.aggregate!(Post, {:count, :count}, authorize?: false)

      Post
      |> Ash.Changeset.for_create(:create, %{title: "title"})
      |> Ash.create!(authorize?: false)

      assert %{count: 1} = Ash.aggregate!(Post, {:count, :count}, authorize?: false)

      Post
      |> Ash.Changeset.for_create(:create, %{title: "title"})
      |> Ash.create!(authorize?: false)

      assert %{count: 2} = Ash.aggregate!(Post, {:count, :count}, authorize?: false)
    end

    test "a false default is returned when there is nothing to aggregate" do
      mine = Ash.Query.filter(Comment, thing == "no-such-comment")

      assert %{v: false} =
               Ash.aggregate!(mine, {:v, :first, field: :public, default: false},
                 authorize?: false
               )
    end

    test "aggregates over a calculation field" do
      for thing3 <- [1, 2] do
        Comment
        |> Ash.Changeset.for_create(:create, %{thing: "calculated", thing3: thing3})
        |> Ash.create!(authorize?: false)
      end

      mine = Ash.Query.filter(Comment, thing == "calculated")

      assert %{v: 6} =
               Ash.aggregate!(mine, {:v, :sum, field: :doubled_thing3}, authorize?: false)
    end

    test "min, max and sum over no records at all return the default" do
      mine = Ash.Query.filter(Comment, thing == "no-such-comment")

      for kind <- [:min, :max, :sum] do
        assert %{v: nil} =
                 Ash.aggregate!(mine, {:v, kind, field: :thing3}, authorize?: false)

        assert %{v: :none} =
                 Ash.aggregate!(mine, {:v, kind, field: :thing3, default: :none},
                   authorize?: false
                 )
      end
    end

    test "min, max and sum over records whose values are all nil return the default" do
      for _ <- 1..2 do
        Comment
        |> Ash.Changeset.for_create(:create, %{public: true, thing: "all-nil", thing3: nil})
        |> Ash.create!(authorize?: false)
      end

      mine = Ash.Query.filter(Comment, thing == "all-nil")

      for kind <- [:min, :max, :sum] do
        assert %{v: nil} =
                 Ash.aggregate!(mine, {:v, kind, field: :thing3}, authorize?: false)

        assert %{v: :none} =
                 Ash.aggregate!(mine, {:v, kind, field: :thing3, default: :none},
                   authorize?: false
                 )
      end
    end

    test "a datetime field sorts and firsts by chronology" do
      # Erlang term order compares a struct's fields in alphabetical key order,
      # so for a DateTime :day (31 vs 1) decides before :year is ever reached.
      # These two instants therefore order one way by term order and the
      # opposite way by chronology.
      early = ~U[2020-12-31 23:00:00.000000Z]
      late = ~U[2026-01-01 00:00:00.000000Z]

      for at <- [early, late] do
        Comment
        |> Ash.Changeset.for_create(:create, %{public: true, thing: "chrono", thing4: at})
        |> Ash.create!(authorize?: false)
      end

      mine = Ash.Query.filter(Comment, thing == "chrono")

      assert [^late, ^early] =
               mine
               |> Ash.Query.sort(thing4: :desc)
               |> Ash.read!(authorize?: false)
               |> Enum.map(& &1.thing4)

      assert %{first: ^late} =
               mine
               |> Ash.Query.sort(thing4: :desc)
               |> Ash.aggregate!({:first, :first, field: :thing4}, authorize?: false)
    end

    test "min and max of a datetime field agree with that ordering" do
      early = ~U[2020-12-31 23:00:00.000000Z]
      late = ~U[2026-01-01 00:00:00.000000Z]

      for at <- [early, late] do
        Comment
        |> Ash.Changeset.for_create(:create, %{public: true, thing: "extremes", thing4: at})
        |> Ash.create!(authorize?: false)
      end

      mine = Ash.Query.filter(Comment, thing == "extremes")

      assert %{max: ^late} =
               Ash.aggregate!(mine, {:max, :max, field: :thing4}, authorize?: false)

      assert %{min: ^early} =
               Ash.aggregate!(mine, {:min, :min, field: :thing4}, authorize?: false)
    end

    test "honors tenant" do
      assert %{count: 0} = Ash.aggregate!(Post, {:count, :count}, authorize?: false)

      Post
      |> Ash.Changeset.for_create(:create, %{title: "title", tenant: "foo"})
      |> Ash.create!(authorize?: false)

      assert %{count: 1} =
               Ash.aggregate!(Post, {:count, :count}, tenant: "foo", authorize?: false)

      Post
      |> Ash.Changeset.for_create(:create, %{title: "title", tenant: "foo"})
      |> Ash.create!(authorize?: false)

      Post
      |> Ash.Changeset.for_create(:create, %{title: "title", tenant: "bar"})
      |> Ash.create!(authorize?: false)

      assert %{count: 2} =
               Ash.aggregate!(Post, {:count, :count}, tenant: "foo", authorize?: false)

      assert %{count: 3} = Ash.aggregate!(Post, {:count, :count}, authorize?: false)
    end

    test "honors tenant as struct" do
      tenant_foo = Ash.create!(Tenant, %{})
      tenant_bar = Ash.create!(Tenant, %{})

      assert %{count: 0} = Ash.aggregate!(Post, {:count, :count}, authorize?: false)

      Post
      |> Ash.Changeset.for_create(:create, %{title: "title"}, tenant: tenant_foo)
      |> Ash.create!(authorize?: false)

      assert %{count: 1} =
               Ash.aggregate!(Post, {:count, :count}, tenant: tenant_foo, authorize?: false)

      Post
      |> Ash.Changeset.for_create(:create, %{title: "title"}, tenant: tenant_foo)
      |> Ash.create!(authorize?: false)

      Post
      |> Ash.Changeset.for_create(:create, %{title: "title"}, tenant: tenant_bar)
      |> Ash.create!(authorize?: false)

      assert %{count: 2} =
               Ash.aggregate!(Post, {:count, :count}, tenant: tenant_foo, authorize?: false)

      assert %{count: 3} = Ash.aggregate!(Post, {:count, :count}, authorize?: false)
    end

    test "counts should match read + Enum count" do
      # create 10 unpublished posts
      Enum.each(1..10, fn _ ->
        Ash.Seed.seed!(Post, %{public: false})
      end)

      # create 1 public post
      Ash.Seed.seed!(Post, %{public: true, views: 0})

      query =
        Post
        |> Ash.Query.for_read(:read)
        |> Ash.Query.filter(public == true)
        |> Ash.Query.sort(views: :desc)
        |> Ash.Query.limit(1)

      direct_count = Ash.count!(query)
      enum_count = query |> Ash.read!() |> Enum.count()
      assert direct_count == enum_count
    end

    test "runs authorization" do
      assert %{count: 0} = Ash.aggregate!(Post, {:count, :count}, authorize?: true)

      assert 0 = Ash.count!(Post, authorize?: true)

      Post
      |> Ash.Changeset.for_create(:create, %{title: "title"})
      |> Ash.create!(authorize?: false)

      assert %{count: 0} = Ash.aggregate!(Post, {:count, :count}, authorize?: true)
      assert 0 = Ash.count!(Post, authorize?: true)

      assert %{count: 1} =
               Post
               |> Ash.Query.for_read(:unpublic)
               |> Ash.aggregate!({:count, :count}, actor: nil)

      assert %{count: 1} =
               Ash.aggregate!(Post, {:count, :count}, actor: nil, action: :unpublic)

      assert 1 = Ash.count!(Post, actor: nil, action: :unpublic, authorize?: true)
      assert 0 = Ash.count!(Post, authorize?: true)

      Post
      |> Ash.Changeset.for_create(:create, %{title: "title", public: true})
      |> Ash.create!(authorize?: false)

      assert %{count: 1} = Ash.aggregate!(Post, {:count, :count}, authorize?: true)
      assert 1 = Ash.count!(Post, authorize?: true)
    end

    test "use custom actions from the query" do
      Post
      |> Ash.Changeset.for_create(:create, %{title: "without foo", foo: false})
      |> Ash.create!(authorize?: false)

      assert false ==
               Post
               |> Ash.Query.for_read(:with_foo)
               |> Ash.exists?(authorize?: false)

      Post
      |> Ash.Changeset.for_create(:create, %{title: "with foo", foo: true})
      |> Ash.create!(authorize?: false)

      assert 1 ==
               Post
               |> Ash.Query.for_read(:with_foo)
               |> Ash.count!(authorize?: false)

      assert ["with foo"] ==
               Post
               |> Ash.Query.for_read(:with_foo)
               |> Ash.list!(:title, authorize?: false)
    end

    test "returns error for invalid input" do
      assert {:error, %Ash.Error.Invalid{errors: [%Ash.Error.Invalid.NoSuchInput{input: :bar}]}} =
               Post
               |> Ash.Query.for_read(:with_foo, %{bar: "no such input"})
               |> Ash.exists(authorize?: false)
    end
  end

  describe "aggregate loading" do
    test "a false default is used when the relationship is empty" do
      post =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "title", public: true})
        |> Ash.create!(authorize?: false)

      assert %{first_comment_public_or_false: false} =
               Ash.load!(post, :first_comment_public_or_false, authorize?: false)
    end

    test "an unrelated aggregate's false result is not replaced by its default" do
      post =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "title", public: true})
        |> Ash.create!(authorize?: false)

      Comment
      |> Ash.Changeset.for_create(:create, %{thing: "unrelated-first-public", public: false})
      |> Ash.create!(authorize?: false)

      assert %{first_unrelated_comment_public: false} =
               Ash.load!(post, :first_unrelated_comment_public, authorize?: false)
    end

    test "the actor can be used in aggregate filters" do
      post =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "title", public: true})
        |> Ash.create!(authorize?: false)

      Comment
      |> Ash.Changeset.for_create(:create, %{post_id: post.id, thing: "foobar", public: true})
      |> Ash.create!(authorize?: false)

      count =
        Ash.load!(post, :count_of_comments_matching_actor, actor: %{name: "foobar"})
        |> Map.get(:count_of_comments_matching_actor)

      assert count == 1
    end

    test "loading aggregates can be authorized or not" do
      post =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "title", public: true})
        |> Ash.create!(authorize?: false)

      Comment
      |> Ash.Changeset.for_create(:create, %{post_id: post.id, public: true})
      |> Ash.create!(authorize?: false)

      Comment
      |> Ash.Changeset.for_create(:create, %{post_id: post.id, public: false})
      |> Ash.create!(authorize?: false)

      assert %{count_of_comments: 2, count_of_comments_unauthorized: 2} =
               Ash.load!(post, [:count_of_comments, :count_of_comments_unauthorized],
                 authorize?: false
               )

      assert %{count_of_comments: 1, count_of_comments_unauthorized: 2} =
               Ash.load!(post, [:count_of_comments, :count_of_comments_unauthorized],
                 authorize?: true
               )
    end

    test "loads relationship with limit" do
      post =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "title", public: true})
        |> Ash.create!(authorize?: false)

      Comment
      |> Ash.Changeset.for_create(:create, %{post_id: post.id, public: true})
      |> Ash.create!(authorize?: false)

      Comment
      |> Ash.Changeset.for_create(:create, %{post_id: post.id, public: false})
      |> Ash.create!(authorize?: false)

      Comment
      |> Ash.Changeset.for_create(:create, %{post_id: post.id, public: false})
      |> Ash.create!(authorize?: false)

      assert %{latest_comments: latest_comments} =
               Ash.load!(post, [:latest_comments], authorize?: false)

      assert 2 == Enum.count(latest_comments)
    end

    test "join filters are applied" do
      post =
        Post
        |> Ash.Changeset.for_create(:create, %{
          title: "title",
          public: true,
          thing: "not the same"
        })
        |> Ash.create!(authorize?: false)

      Comment
      |> Ash.Changeset.for_create(:create, %{
        post_id: post.id,
        public: true,
        thing: "doesnt match"
      })
      |> Ash.create!(authorize?: false)

      assert Ash.load!(post, :count_of_comment_posts_with_matching_things, authorize?: false).count_of_comment_posts_with_matching_things ==
               0

      Comment
      |> Ash.Changeset.for_create(:create, %{
        post_id: post.id,
        public: true,
        thing: "not the same"
      })
      |> Ash.create!(authorize?: false)

      assert Ash.load!(post, :count_of_comment_posts_with_matching_things, authorize?: false).count_of_comment_posts_with_matching_things ==
               1
    end

    test "multi-step aggregate join filters resolve exists paths against the resource at their subpath" do
      # regression test for https://github.com/ash-project/ash/issues/2801
      # the join filter at [:comments] is a filter on Comment, so exists paths
      # inside it must resolve against Comment, not the aggregate's destination
      post =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "title", public: true})
        |> Ash.create!(authorize?: false)

      comment =
        Comment
        |> Ash.Changeset.for_create(:create, %{post_id: post.id, public: true})
        |> Ash.create!(authorize?: false)

      assert Ash.load!(post, :count_of_posts_of_commented_replies, authorize?: false).count_of_posts_of_commented_replies ==
               0

      Comment
      |> Ash.Changeset.for_create(:create, %{
        post_id: post.id,
        parent_id: comment.id,
        public: true
      })
      |> Ash.create!(authorize?: false)

      assert Ash.load!(post, :count_of_posts_of_commented_replies, authorize?: false).count_of_posts_of_commented_replies ==
               1
    end

    test "add_calc_context resolves multi-step aggregate join filters against the resource at their subpath" do
      # mimics how SQL data layers re-add calc context to aggregates whose
      # join_filters were populated from policy filters on intermediate
      # resources: https://github.com/ash-project/ash/issues/2801
      {:ok, aggregate} =
        Ash.Query.Aggregate.new(Post, :count_of_posts_of_commented_replies, :count,
          path: [:comments, :post],
          join_filters: %{
            [:comments] =>
              Ash.Expr.expr(exists(children, public == true and exists(post, not is_nil(id))))
          }
        )

      assert %Ash.Query.Aggregate{} =
               Ash.Actions.Read.add_calc_context(aggregate, nil, true, nil, nil, Domain, Post,
                 parent_stack: []
               )
    end

    test "min and max aggregates over a relationship order a datetime chronologically" do
      early = ~U[2020-12-31 23:00:00.000000Z]
      late = ~U[2026-01-01 00:00:00.000000Z]

      post =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "title", public: true})
        |> Ash.create!(authorize?: false)

      for at <- [early, late] do
        Comment
        |> Ash.Changeset.for_create(:create, %{post_id: post.id, public: true, thing4: at})
        |> Ash.create!(authorize?: false)
      end

      assert Ash.load!(post, :min_of_thing4, authorize?: false).min_of_thing4 == early
      assert Ash.load!(post, :max_of_thing4, authorize?: false).max_of_thing4 == late
    end

    test "aggregations on decimal fields succeed" do
      post =
        Post
        |> Ash.Changeset.for_create(:create, %{
          title: "title",
          public: true,
          thing: "not the same"
        })
        |> Ash.create!(authorize?: false)

      Comment
      |> Ash.Changeset.for_create(:create, %{
        post_id: post.id,
        public: true,
        thing: "doesnt match",
        thing2: 10,
        thing3: 100
      })
      |> Ash.create!(authorize?: false)

      Comment
      |> Ash.Changeset.for_create(:create, %{
        post_id: post.id,
        public: true,
        thing: "doesnt match",
        thing2: 20,
        thing3: 200
      })
      |> Ash.create!(authorize?: false)

      Comment
      |> Ash.Changeset.for_create(:create, %{
        post_id: post.id,
        public: true,
        thing: "doesnt match",
        thing2: nil,
        thing3: nil
      })
      |> Ash.create!(authorize?: false)

      assert Decimal.eq?(
               Ash.load!(post, :min_of_thing2, authorize?: false).min_of_thing2,
               Decimal.new(10)
             )

      assert Decimal.eq?(
               Ash.load!(post, :max_of_thing2, authorize?: false).max_of_thing2,
               Decimal.new(20)
             )

      assert Decimal.eq?(
               Ash.load!(post, :average_of_thing2, authorize?: false).average_of_thing2,
               Decimal.new(15)
             )

      assert Ash.load!(post, :min_of_thing3, authorize?: false).min_of_thing3 == 100
      assert Ash.load!(post, :max_of_thing3, authorize?: false).max_of_thing3 == 200
      assert Ash.load!(post, :average_of_thing3, authorize?: false).average_of_thing3 == 150
    end

    test "aggregations with read_action should apply modify_query" do
      post =
        Post
        |> Ash.Changeset.for_create(:create, %{
          title: "title",
          public: true,
          thing: "not the same"
        })
        |> Ash.create!(authorize?: false)

      assert_raise Ash.Error.Unknown, ~r/Should raise!/, fn ->
        Ash.read!(Comment, action: :with_modify_query, authorize?: false)
      end

      assert_raise Ash.Error.Unknown, ~r/Should raise!/, fn ->
        Ash.load!(post, :count_of_comments_modify_query, authorize?: false)
      end
    end

    test "aggregates over a read action give modify_query the action's arguments" do
      for thing <- ["a", "a", "b"] do
        Ash.create!(Comment, %{public: true, thing: thing}, authorize?: false)
      end

      query = Ash.Query.for_read(Comment, :by_thing_argument, %{thing: "a"})

      assert length(Ash.read!(query, authorize?: false)) == 2
      assert Ash.count!(query, authorize?: false) == 2
      assert Ash.exists?(query, authorize?: false)
    end

    test "an aggregate's query for a read action with arguments keeps them when authorizing" do
      post = Ash.create!(Post, %{public: true}, authorize?: false)

      for thing <- ["c", "c", "d"] do
        Ash.create!(Comment, %{post_id: post.id, public: true, thing: thing}, authorize?: false)
      end

      query = Ash.Query.for_read(Comment, :by_thing_argument, %{thing: "c"})

      for authorize? <- [false, true] do
        assert %{aggregates: %{c_count: 2}} =
                 Post
                 |> Ash.Query.filter(id == ^post.id)
                 |> Ash.Query.aggregate(:c_count, :count, :comments, query: query)
                 |> Ash.read_one!(authorize?: authorize?)
      end
    end

    test "aggregates can reference calculations" do
      post = Post |> Ash.create!(%{public: true}, authorize?: false)

      Comment
      |> Ash.create!(%{post_id: post.id, public: true, thing3: 5}, authorize?: false)

      Comment
      |> Ash.create!(%{post_id: post.id, public: true, thing3: 10}, authorize?: false)

      Comment
      |> Ash.create!(%{post_id: post.id, public: true, thing3: 3}, authorize?: false)

      post = Ash.load!(post, :sum_of_doubled_thing3, authorize?: false)

      assert post.sum_of_doubled_thing3 == 36
    end

    test "Info.aggregate_type returns correct type for aggregate referencing a calculation" do
      # sum_of_doubled_thing3 references the doubled_thing3 calculation on Comment.
      # Previously this returned {:ok, nil} because attribute/2 was used instead of field/2.
      assert {:ok, Ash.Type.Integer} =
               Ash.Resource.Info.aggregate_type(Post, :sum_of_doubled_thing3)
    end

    test "aggregates can sum on counts" do
      post = Post |> Ash.create!(%{public: true}, authorize?: false)

      comment =
        Comment
        |> Ash.create!(%{post_id: post.id, public: true}, authorize?: false)

      Comment
      |> Ash.create!(%{post_id: post.id, public: false, parent_id: comment.id}, authorize?: false)

      post =
        Ash.load!(post, [
          :sum_of_count_of_children_relationship_based,
          :sum_of_count_of_children_resource_based,
          comments: :count_of_children_relationship_based
        ])

      assert post.sum_of_count_of_children_relationship_based == 0
      assert post.sum_of_count_of_children_resource_based == 0
    end

    test "aggregates can sum on counts through a multi-hop relationship path" do
      post = Post |> Ash.create!(%{public: true}, authorize?: false)

      comment =
        Comment
        |> Ash.create!(%{post_id: post.id, public: true}, authorize?: false)

      Comment
      |> Ash.create!(%{post_id: post.id, public: true, parent_id: comment.id},
        authorize?: false
      )

      post = Ash.load!(post, :sum_of_count_of_child_posts)

      assert post.sum_of_count_of_child_posts == 1
    end

    test "aggregates use their read action when the destination has no primary read action" do
      post = Ash.create!(NoPrimaryReadPost, %{})
      comment = Ash.create!(NoPrimaryReadComment, %{post_id: post.id})
      Ash.create!(NoPrimaryReadComment, %{parent_id: comment.id})

      assert %{comment_count: 1, reply_count: 1} =
               Ash.load!(post, [:comment_count, :reply_count])
    end

    test "aggregates over a destination with no read action to use return an error" do
      post = Ash.create!(NoPrimaryReadPost, %{})

      assert {:error,
              %Ash.Error.Invalid{
                errors: [%Ash.Error.Query.NoReadAction{resource: NoPrimaryReadComment}]
              }} = Ash.load(post, :comment_count_without_read_action)
    end
  end
end
