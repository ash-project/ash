# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Policy.ComplexTest do
  @doc false
  use ExUnit.Case, async: false
  require Ash.Query
  require Ash.Expr

  alias Ash.Test.Support.PolicyComplex.{Bio, Comment, Post, User}

  setup do
    old_env = Application.get_env(:ash, :policies, [])

    Application.put_env(
      :ash,
      :policies,
      Keyword.merge(old_env, show_policy_breakdowns?: true)
    )

    on_exit(fn ->
      Application.put_env(:ash, :policies, old_env)
    end)

    me = User.create!("me", %{email: "me@app.com", bio_text: "this is my bio"}, authorize?: false)
    my_friend = User.create!("my friend", %{email: "my_friend@app.com"}, authorize?: false)

    a_friend_of_my_friend =
      User.create!("a friend of my friend", %{email: "friends_friend@app.com"}, authorize?: false)

    User.add_friend!(me, my_friend.id, actor: me, authorize?: false)

    User.add_friend!(my_friend, a_friend_of_my_friend.id, actor: my_friend, authorize?: false)
    post_by_me = Post.create!("post by me", actor: me, authorize?: false)
    post_by_my_friend = Post.create!("post by my friend", actor: my_friend, authorize?: false)

    post_by_a_friend_of_my_friend =
      Post.create!("post by a friend of my friend",
        actor: a_friend_of_my_friend,
        authorize?: false
      )

    comment_by_me_on_my_post =
      Comment.create!(post_by_me.id, "comment by me on my own post", actor: me, authorize?: false)

    comment_by_my_friend_on_my_post =
      Comment.create!(post_by_me.id, "comment by my friend on my",
        actor: my_friend,
        authorize?: false
      )

    # comment_by_a_friend_of_a_friend_on_my_post =
    Comment.create!(
      post_by_me.id,
      "comment by a friend of a friend on my post",
      actor: a_friend_of_my_friend,
      authorize?: false
    )

    comment_by_a_friend_of_a_friend_on_his_own_post =
      Comment.create!(
        post_by_a_friend_of_my_friend.id,
        "comment by a friend of a friend on his own post",
        actor: a_friend_of_my_friend,
        authorize?: false
      )

    comment_by_a_friend_of_a_friend_on_my_friends_post =
      Comment.create!(
        post_by_my_friend.id,
        "comment by a friend of a friend on my friend's post",
        actor: a_friend_of_my_friend,
        authorize?: false
      )

    [
      me: me,
      my_friend: my_friend,
      a_friend_of_my_friend: a_friend_of_my_friend,
      post_by_me: post_by_me,
      post_by_my_friend: post_by_my_friend,
      post_by_a_friend_of_my_friend: post_by_a_friend_of_my_friend,
      comment_by_me_on_my_post: comment_by_me_on_my_post,
      comment_by_my_friend_on_my_post: comment_by_my_friend_on_my_post,
      comment_by_a_friend_of_a_friend_on_his_own_post:
        comment_by_a_friend_of_a_friend_on_his_own_post,
      comment_by_a_friend_of_a_friend_on_my_friends_post:
        comment_by_a_friend_of_a_friend_on_my_friends_post
    ]
  end

  test "it properly limits on reads", %{
    me: me,
    post_by_me: post_by_me,
    post_by_my_friend: post_by_my_friend
  } do
    assert [post_by_me.id, post_by_my_friend.id] |> Enum.sort() ==
             Post
             |> Ash.read!(actor: me)
             |> Enum.map(& &1.id)
             |> Enum.sort()
  end

  test "it applies policies from the domain", %{me: me} do
    assert_raise Ash.Error.Forbidden,
                 ~r/authorize unless: actor.forbidden_by_domain == true | ✓ |/,
                 fn ->
                   Ash.read!(Post, actor: %{me | forbidden_by_domain: true})
                 end
  end

  test "it properly limits on reads of comments", %{
    me: me,
    comment_by_me_on_my_post: comment_by_me_on_my_post,
    comment_by_my_friend_on_my_post: comment_by_my_friend_on_my_post
  } do
    assert [comment_by_me_on_my_post.id, comment_by_my_friend_on_my_post.id] |> Enum.sort() ==
             Comment
             |> Ash.read!(actor: me)
             |> Enum.map(& &1.id)
             |> Enum.sort()
  end

  test "it properly scopes filters", %{me: me} do
    assert [_] =
             Post
             |> Ash.Query.filter(comments.text == "comment by a friend of a friend on my post")
             |> Ash.read!(actor: me, authorize?: false)

    assert [] =
             Post
             |> Ash.Query.filter_input(
               comments: [text: "comment by a friend of a friend on my post"]
             )
             |> Ash.read!(actor: me)

    assert [] =
             Post
             |> Ash.Query.filter_input(
               Ash.Expr.expr(
                 exists(comments, text == "comment by a friend of a friend on my post")
               )
             )
             |> Ash.read!(actor: me)
  end

  test "it properly scopes exists in filters", %{me: me, post_by_me: post_by_me} do
    assert [post_by_me.id] ==
             Post
             |> Ash.Query.filter_input(Ash.Expr.expr(exists(comments, true)))
             |> Ash.read!(actor: me)
             |> Enum.map(& &1.id)
  end

  test "it properly scopes single loads", %{me: me} do
    assert [%{best_friend: %{name: "me"}}] =
             User
             |> Ash.Query.filter(best_friend.name == "me")
             |> Ash.Query.deselect(:private_email)
             |> Ash.Query.load(:best_friend)
             |> Ash.read!(actor: me)
  end

  test "aggregates can be loaded and filtered on", %{me: me} do
    Post
    |> Ash.Query.load(:count_of_comments)
    |> Ash.Query.filter(count_of_comments == 10)
    |> Ash.read!(actor: me)
  end

  test "forbidden fields can be returned for relationships", %{me: me} do
    assert [%Ash.ForbiddenField{}, %Ash.ForbiddenField{}] =
             Post
             |> Ash.Query.load(:forbidden_field_author)
             |> Ash.read!(actor: me)
             |> Enum.map(& &1.forbidden_field_author)
  end

  test "forbidden relationships preserve other loaded relationships", %{
    me: me,
    post_by_me: post
  } do
    load = [
      comments: [],
      forbidden_field_author: Ash.Query.for_read(User, :always_forbid)
    ]

    for load <- [load, Enum.reverse(load)] do
      assert %Post{
               comments: [_ | _],
               forbidden_field_author: %Ash.ForbiddenField{}
             } = Ash.load!(post, load, actor: me)
    end
  end

  test "forbidden relationships fail without allowing forbidden fields", %{
    me: me,
    post_by_me: post
  } do
    load = [author: Ash.Query.for_read(User, :always_forbid)]

    assert {:error, %Ash.Error.Forbidden{}} = Ash.load(post, load, actor: me)

    assert {:error, %Ash.Error.Forbidden{}} =
             Post |> Ash.Query.load(load) |> Ash.read(actor: me)
  end

  test "calculations containing aggregates authorize their aggregates", %{
    me: me,
    post_by_my_friend: post_by_my_friend,
    a_friend_of_my_friend: a_friend_of_my_friend
  } do
    Comment.create!(
      post_by_my_friend.id,
      "comment by a friend of a friend on my friend's post",
      actor: a_friend_of_my_friend,
      authorize?: false
    )

    Comment.create!(
      post_by_my_friend.id,
      "comment by a friend of a friend on my friend's post",
      actor: a_friend_of_my_friend,
      authorize?: false
    )

    Comment.create!(
      post_by_my_friend.id,
      "comment by a friend of a friend on my friend's post",
      actor: a_friend_of_my_friend,
      authorize?: false
    )

    assert [2, 0] ==
             Post
             |> Ash.Query.load(:count_of_comments_calc)
             |> Ash.Query.sort(count_of_comments_calc: :desc)
             |> Ash.read!(actor: me)
             |> Enum.map(& &1.count_of_comments_calc)
  end

  test "aggregates join paths are authorized", %{me: me, post_by_me: post_by_me} do
    count_of_commenters_without_authorization =
      Post
      |> Ash.Query.load(:count_of_commenters)
      |> Ash.Query.filter(id == ^post_by_me.id)
      |> Ash.read_one!(authorize?: false)
      |> Map.get(:count_of_commenters)

    assert count_of_commenters_without_authorization == 3

    count_of_commenters_with_authorization =
      Post
      |> Ash.Query.load(:count_of_commenters)
      |> Ash.Query.filter(id == ^post_by_me.id)
      |> Ash.read_one!(actor: me)
      |> Map.get(:count_of_commenters)

    assert count_of_commenters_with_authorization == 2
  end

  test "multiple aggregates join paths are authorized", %{me: me, post_by_me: post_by_me} do
    assert %{always_forbidden_comments: 0, always_forbidden_author: 0} =
             Post
             |> Ash.Query.load([:always_forbidden_comments, :always_forbidden_author])
             |> Ash.Query.filter(id == ^post_by_me.id)
             |> Ash.read_one!(actor: me)
             |> Map.take([:always_forbidden_comments, :always_forbidden_author])
  end

  test "aggregates in calculations are authorized", %{me: me} do
    Post
    |> Ash.Query.load([:count_of_comments_calc, :count_of_comments])
    |> Ash.read!(actor: me, authorize?: true)
  end

  test "data can be loaded without forbidden errors from selecting", %{me: me} do
    users =
      Ash.Test.Support.PolicyComplex.User
      |> Ash.Query.deselect(:private_email)
      |> Ash.read!(actor: me)

    users
    |> Ash.load!([:posts], actor: me, authorize?: true)
  end

  test "loading data honors `accessing_from` policies", %{me: me} do
    Ash.load!(me, [:bio], authorize?: true, actor: me)
    me |> User.set_bio!("New bio!", authorize?: true, actor: me)

    User
    |> Ash.Query.filter(bio == "New bio!")
    |> Ash.Query.deselect(:private_email)
    |> Ash.read_one!(authorize?: true, actor: me)

    me |> Ash.load!([:bio_text], authorize?: true, actor: me)

    assert [] = Ash.read!(Bio, actor: me, authorize?: true)
  end

  test "it calls runtime checks when policy access_type == :runtime", %{
    me: me,
    comment_by_me_on_my_post: comment_by_me_on_my_post
  } do
    comment_id = comment_by_me_on_my_post.id

    assert [_] =
             Comment
             |> Ash.Query.for_read(:read_with_runtime_check, %{}, actor: me)
             |> Ash.Query.filter(id == ^comment_id)
             |> Ash.read!()

    assert_received {:runtime_check_executed, [_]}
  end

  test "it calls runtime checks when policy access_type == :runtime, removing records that don't match",
       %{
         me: me,
         comment_by_me_on_my_post: comment_by_me_on_my_post
       } do
    comment_id = comment_by_me_on_my_post.id

    Process.put(:fail_runtime_check, true)

    assert [] =
             Comment
             |> Ash.Query.for_read(:read_with_runtime_check, %{}, actor: me)
             |> Ash.Query.filter(id == ^comment_id)
             |> Ash.read!()

    assert_received {:runtime_check_executed, [_]}
  end

  test "calculations get context and actor", %{me: me, post_by_me: post} do
    assert [_] = Post.erasable!(actor: me, context: %{post_id: post.id})
    assert %{text: "[deleted]"} = Post.erase!(post, actor: me, context: %{post_id: post.id})
  end

  describe "atomic bulk update and destroy apply related policies like read" do
    defp changed_by_atomic_bulk(query, actor) do
      opts = [actor: actor, authorize?: true, strategy: :atomic]

      updated =
        query
        |> Ash.bulk_update!(:update, %{text: "changed"}, [return_records?: true] ++ opts)
        |> Map.fetch!(:records)
        |> length()

      before = Ash.count!(Post, authorize?: false)
      Ash.bulk_destroy!(query, :destroy, %{}, opts)

      %{updated: updated, destroyed: before - Ash.count!(Post, authorize?: false)}
    end

    test "filter_input across a relationship to a record the actor cannot read", %{me: me} do
      assert Post
             |> Ash.Query.filter_input(
               comments: [text: "comment by a friend of a friend on my post"]
             )
             |> changed_by_atomic_bulk(me) == %{updated: 0, destroyed: 0}
    end

    test "filter_input across a relationship to a record the actor can read", %{me: me} do
      assert Post
             |> Ash.Query.filter_input(comments: [text: "comment by me on my own post"])
             |> changed_by_atomic_bulk(me) == %{updated: 1, destroyed: 1}
    end

    # `me` can see 2 of the 3 comments on their post.
    test "filter_input on an aggregate counts only the related records the actor can read",
         %{me: me} do
      assert Post
             |> Ash.Query.filter_input(count_of_comments: 3)
             |> changed_by_atomic_bulk(me) == %{updated: 0, destroyed: 0}

      assert Post
             |> Ash.Query.filter_input(count_of_comments: 2)
             |> changed_by_atomic_bulk(me) == %{updated: 1, destroyed: 1}
    end
  end

  describe "count, exists and aggregate apply related policies like read" do
    defp answers(query, actor) do
      opts = [actor: actor, authorize?: true]

      %{
        read: query |> Ash.read!(opts) |> Enum.map(& &1.text) |> Enum.sort(),
        count: Ash.count!(query, opts),
        exists: Ash.exists?(query, opts),
        aggregate_count: Ash.aggregate!(query, {:n, :count}, opts).n,
        aggregate_list: query |> Ash.aggregate!({:t, :list, field: :text}, opts) |> Map.get(:t)
      }
    end

    defp assert_consistent(answers, expected_texts) do
      assert answers.read == expected_texts
      assert answers.count == length(expected_texts)
      assert answers.exists == (expected_texts != [])
      assert answers.aggregate_count == length(expected_texts)
      assert Enum.sort(answers.aggregate_list) == expected_texts
    end

    test "filter_input across a relationship", %{me: me} do
      Post
      |> Ash.Query.filter_input(comments: [text: "comment by a friend of a friend on my post"])
      |> answers(me)
      |> assert_consistent([])

      Post
      |> Ash.Query.filter_input(comments: [text: "comment by me on my own post"])
      |> answers(me)
      |> assert_consistent(["post by me"])
    end

    test "filter_input across a relationship inside a map literal", %{me: me} do
      Post
      |> Ash.Query.filter_input(
        Ash.Expr.expr(
          %{text: comments.text} == %{text: "comment by a friend of a friend on my post"}
        )
      )
      |> answers(me)
      |> assert_consistent([])

      Post
      |> Ash.Query.filter_input(
        Ash.Expr.expr(
          %{"text" => comments.text} == %{"text" => "comment by a friend of a friend on my post"}
        )
      )
      |> answers(me)
      |> assert_consistent([])

      Post
      |> Ash.Query.filter_input(
        Ash.Expr.expr(%{text: comments.text} == %{text: "comment by me on my own post"})
      )
      |> answers(me)
      |> assert_consistent(["post by me"])
    end

    # `me` can see 2 of the 3 comments on their post.
    test "filter_input on an aggregate", %{me: me} do
      Post
      |> Ash.Query.filter_input(count_of_comments: 3)
      |> answers(me)
      |> assert_consistent([])

      Post
      |> Ash.Query.filter_input(count_of_comments: 2)
      |> answers(me)
      |> assert_consistent(["post by me"])
    end

    test "filter on an aggregate", %{me: me} do
      Post
      |> Ash.Query.filter(count_of_comments == 3)
      |> answers(me)
      |> assert_consistent([])
    end

    test "filter_input on a calculation over an aggregate", %{me: me} do
      Post
      |> Ash.Query.filter_input(count_of_comments_calc: 3)
      |> answers(me)
      |> assert_consistent([])
    end

    test "sorting on an aggregate with a limit", %{
      me: me,
      a_friend_of_my_friend: a_friend_of_my_friend,
      post_by_my_friend: post_by_my_friend
    } do
      # Comments `me` can't see, so that by hidden count my friend's post (4)
      # outranks mine (3), while by visible count mine (2) outranks theirs (0).
      for i <- 1..3 do
        Comment.create!(post_by_my_friend.id, "hidden #{i}",
          actor: a_friend_of_my_friend,
          authorize?: false
        )
      end

      query =
        Post
        |> Ash.Query.sort_input("-count_of_comments")
        |> Ash.Query.limit(1)

      opts = [actor: me, authorize?: true]

      assert ["post by me"] = query |> Ash.read!(opts) |> Enum.map(& &1.text)
      assert ["post by me"] = Ash.aggregate!(query, {:t, :list, field: :text}, opts).t
    end
  end

  describe "a calculation used as an aggregate's field authorizes the aggregates in it" do
    # `me` can see 2 of the 3 comments on their own post, the only post `me`
    # wrote, so `count_of_comments` loaded on it is 2, and so is
    # `count_of_comments_calc`, which is `expr(count_of_comments)`.
    test "a loaded stacked aggregate over a resource calculation", %{me: me} do
      opts = [actor: me, authorize?: true]
      # Selecting `private_email` is forbidden, so the query selects only `id`.
      query = User |> Ash.Query.filter(id == ^me.id) |> Ash.Query.select([:id])

      over_aggregate =
        query
        |> Ash.Query.aggregate(:comments, :sum, :posts, field: :count_of_comments)
        |> Ash.read_one!(opts)

      over_calculation =
        query
        |> Ash.Query.aggregate(:comments, :sum, :posts, field: :count_of_comments_calc)
        |> Ash.read_one!(opts)

      assert over_aggregate.aggregates.comments == 2
      assert over_calculation.aggregates.comments == 2
    end

    test "a loaded stacked aggregate over an expression holding an inline aggregate", %{me: me} do
      opts = [actor: me, authorize?: true]
      query = User |> Ash.Query.filter(id == ^me.id) |> Ash.Query.select([:id])

      counts =
        for text <- [
              "comment by me on my own post",
              "comment by a friend of a friend on my post"
            ],
            into: %{} do
          {:ok, calculation} =
            Ash.Query.Calculation.new(
              :matching,
              Ash.Resource.Calculation.Expression,
              [expr: Ash.Expr.expr(count(comments, query: [filter: text == ^text]))],
              :integer,
              []
            )

          user =
            query
            |> Ash.Query.aggregate(:matching, :sum, :posts, field: calculation)
            |> Ash.read_one!(opts)

          {text, user.aggregates.matching}
        end

      assert counts == %{
               "comment by me on my own post" => 1,
               "comment by a friend of a friend on my post" => 0
             }
    end

    test "a filter on a stacked aggregate over a resource calculation", %{me: me} do
      opts = [actor: me, authorize?: true]
      query = User |> Ash.Query.filter(id == ^me.id) |> Ash.Query.select([:id])

      assert Ash.count!(Ash.Query.filter(query, sum(posts, field: :count_of_comments) == 2), opts) ==
               1

      assert Ash.count!(
               Ash.Query.filter(query, sum(posts, field: :count_of_comments_calc) == 3),
               opts
             ) == 0

      assert Ash.count!(
               Ash.Query.filter(query, sum(posts, field: :count_of_comments_calc) == 2),
               opts
             ) == 1
    end
  end

  describe "Ash.aggregate authorizes an aggregate's field like a loaded aggregate" do
    # `me` can see 2 of the 3 comments on their own post.
    @visible_texts ["comment by me on my own post", "comment by my friend on my"]

    test "an aggregate field counts only the related rows the actor can read", %{
      me: me,
      post_by_me: post_by_me
    } do
      opts = [actor: me, authorize?: true]
      query = Ash.Query.filter(Post, id == ^post_by_me.id)

      assert %{count_of_comments: 2} =
               query |> Ash.Query.load(:count_of_comments) |> Ash.read_one!(opts)

      assert Ash.aggregate!(query, {:n, :sum, field: :count_of_comments}, opts).n == 2
      assert Ash.aggregate!(query, {:n, :max, field: :count_of_comments}, opts).n == 2
      assert Ash.aggregate!(query, {:n, :list, field: :count_of_comments}, opts).n == [2]
      assert Ash.sum!(query, :count_of_comments, opts) == 2
    end

    test "a query aggregate field returns no value from a row the actor cannot read", %{
      me: me,
      post_by_me: post_by_me
    } do
      opts = [actor: me, authorize?: true]
      query = Ash.Query.filter(Post, id == ^post_by_me.id)

      {:ok, texts} =
        Ash.Query.Aggregate.new(Post, :comment_texts, :list, path: [:comments], field: :text)

      assert query
             |> Ash.aggregate!({:t, :list, field: texts}, opts)
             |> Map.get(:t)
             |> List.flatten()
             |> Enum.sort() == @visible_texts
    end

    test "a calculation field authorizes the aggregates in it", %{
      me: me,
      post_by_me: post_by_me
    } do
      opts = [actor: me, authorize?: true]
      query = Ash.Query.filter(Post, id == ^post_by_me.id)

      assert Ash.aggregate!(query, {:n, :sum, field: :count_of_comments_calc}, opts).n == 2
    end

    test "with authorize?: false every row is counted", %{post_by_me: post_by_me} do
      query = Ash.Query.filter(Post, id == ^post_by_me.id)

      assert Ash.aggregate!(query, {:n, :sum, field: :count_of_comments}, authorize?: false).n ==
               3
    end
  end

  describe "Ash.aggregate authorizes an aggregate's query filter like the main query's" do
    # `me` can see 2 of the 3 comments on their own post; the third is this one.
    @hidden_text "comment by a friend of a friend on my post"

    test "an aggregate referenced in the filter counts only the related rows the actor can read",
         %{me: me, post_by_me: post_by_me} do
      opts = [actor: me, authorize?: true]
      query = Ash.Query.filter(Post, id == ^post_by_me.id)

      assert Ash.count!(Ash.Query.filter(query, count_of_comments == 3), opts) == 0

      assert Ash.aggregate!(
               query,
               {:n, :count, query: [filter: Ash.Expr.expr(count_of_comments == 3)]},
               opts
             ).n == 0

      assert Ash.aggregate!(
               query,
               {:n, :count, query: [filter: Ash.Expr.expr(count_of_comments == 2)]},
               opts
             ).n == 1
    end

    test "an input reference through a relationship sees only the related rows the actor can read",
         %{me: me, post_by_me: post_by_me} do
      opts = [actor: me, authorize?: true]
      query = Ash.Query.filter(Post, id == ^post_by_me.id)
      matching = &Ash.Query.filter_input(Post, %{comments: %{text: &1}})

      assert Ash.aggregate!(query, {:n, :count, query: matching.(@hidden_text)}, opts).n == 0

      assert Ash.aggregate!(
               query,
               {:n, :count, query: matching.("comment by me on my own post")},
               opts
             ).n == 1
    end

    test "with authorize?: false the filter sees every row", %{post_by_me: post_by_me} do
      query = Ash.Query.filter(Post, id == ^post_by_me.id)

      assert Ash.aggregate!(
               query,
               {:n, :count, query: [filter: Ash.Expr.expr(count_of_comments == 3)]},
               authorize?: false
             ).n == 1
    end
  end
end
