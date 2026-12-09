# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.ReactorGetTest do
  @moduledoc false
  use ExUnit.Case, async: true

  alias __MODULE__, as: Self
  alias Ash.Test.Domain

  defmodule Post do
    @moduledoc false
    use Ash.Resource, data_layer: Ash.DataLayer.Ets, domain: Domain

    ets do
      private? true
    end

    attributes do
      uuid_primary_key :id
      attribute :title, :string, allow_nil?: false, public?: true
      attribute :number, :integer, public?: true
      attribute :metadata, :map, public?: true
      attribute :private_title, :string
    end

    relationships do
      has_many :comments, Self.Comment, public?: true
    end

    actions do
      default_accept :*
      defaults [:read, create: [:title, :number, :metadata, :private_title]]

      read :with_title do
        argument :title, :string, allow_nil?: false
        filter expr(title == ^arg(:title))
      end
    end

    code_interface do
      define :create
      define :by_metadata, action: :read, get_by: :metadata
    end
  end

  defmodule Comment do
    @moduledoc false
    use Ash.Resource, data_layer: Ash.DataLayer.Ets, domain: Domain

    ets do
      private? true
    end

    attributes do
      uuid_primary_key :id
      attribute :comment, :string, allow_nil?: false, public?: true
    end

    relationships do
      belongs_to :post, Self.Post, public?: true
    end

    actions do
      default_accept :*
      defaults [:read, create: :*]
    end

    code_interface do
      define :create
    end
  end

  defmodule SimpleGetReactor do
    @moduledoc false
    use Reactor, extensions: [Ash.Reactor]

    input(:post_id)

    get :post, Self.Post, :read do
      by %{id: input(:post_id)}
    end

    return :post
  end

  test "it automatically filters the records by the supplied keys" do
    posts =
      ~w[Marty Doc Einstein]
      |> Enum.map(&Post.create!(%{title: &1}))

    post_id = hd(posts).id

    assert {:ok, %{id: ^post_id}} =
             Reactor.run(SimpleGetReactor, %{post_id: post_id}, %{}, async?: false)
  end

  defmodule GetByTitleReactor do
    @moduledoc false
    use Reactor, extensions: [Ash.Reactor]

    input :title

    get :post, Self.Post do
      by title: input(:title)
    end
  end

  defmodule GetWithActionInputReactor do
    @moduledoc false
    use Reactor, extensions: [Ash.Reactor]

    input :post_id
    input :title

    get :post, Self.Post, :with_title do
      by %{id: input(:post_id)}
      inputs %{title: input(:title)}
    end
  end

  defmodule RequiredGetReactor do
    @moduledoc false
    use Reactor, extensions: [Ash.Reactor]

    input :post_id

    get :post, Self.Post do
      by %{id: input(:post_id)}
      fail_on_not_found? true
    end
  end

  defmodule CompositeGetReactor do
    @moduledoc false
    use Reactor, extensions: [Ash.Reactor]

    input :post_id
    input :title

    get :post, Self.Post do
      by %{id: input(:post_id), title: input(:title)}
    end
  end

  test "uses the primary read action and accepts a keyword lookup template" do
    post = Post.create!(%{title: "Marty"})

    assert {:ok, %{id: id}} =
             Reactor.run(GetByTitleReactor, %{title: "Marty"}, %{}, async?: false)

    assert id == post.id
  end

  test "passes action inputs separately from lookup fields" do
    post = Post.create!(%{title: "Marty"})

    assert {:ok, %{id: id}} =
             Reactor.run(GetWithActionInputReactor, %{post_id: post.id, title: "Marty"}, %{},
               async?: false
             )

    assert id == post.id

    assert {:ok, nil} =
             Reactor.run(GetWithActionInputReactor, %{post_id: post.id, title: "Doc"}, %{},
               async?: false
             )
  end

  test "filters by all supplied lookup fields" do
    post = Post.create!(%{title: "Marty"})

    assert {:ok, %{id: id}} =
             Reactor.run(CompositeGetReactor, %{post_id: post.id, title: "Marty"}, %{},
               async?: false
             )

    assert id == post.id

    assert {:ok, nil} =
             Reactor.run(CompositeGetReactor, %{post_id: post.id, title: "Doc"}, %{},
               async?: false
             )
  end

  test "returns nil when no record matches" do
    assert {:ok, nil} =
             Reactor.run(SimpleGetReactor, %{post_id: Ash.UUID.generate()}, %{}, async?: false)
  end

  test "can fail when no record matches" do
    RequiredGetReactor
    |> Reactor.run(%{post_id: Ash.UUID.generate()}, %{}, async?: false)
    |> Ash.Test.assert_has_error(fn
      %Reactor.Error.Invalid.RunStepError{
        error: %Ash.Error.Invalid{errors: [%Ash.Error.Query.NotFound{}]}
      } ->
        true

      _ ->
        false
    end)
  end

  test "returns an error when multiple records match" do
    Post.create!(%{title: "Marty"})
    Post.create!(%{title: "Marty"})

    GetByTitleReactor
    |> Reactor.run(%{title: "Marty"}, %{}, async?: false)
    |> Ash.Test.assert_has_error(fn
      %Reactor.Error.Invalid.RunStepError{error: error} ->
        Exception.message(error) =~ "expected at most one result"

      _ ->
        false
    end)
  end

  defmodule LoadGetReactor do
    @moduledoc false
    use Reactor, extensions: [Ash.Reactor]

    input :post_id

    get :post, Self.Post do
      by %{id: input(:post_id)}
      load value(comments: [:comment])
    end
  end

  test "loads related records" do
    post = Post.create!(%{title: "Marty"})
    comment = Comment.create!(%{post_id: post.id, comment: "This is heavy"})

    assert {:ok, %{comments: [%{id: id}]}} =
             Reactor.run(LoadGetReactor, %{post_id: post.id}, %{}, async?: false)

    assert id == comment.id
  end

  test "requires at least one lookup field" do
    assert_raise Spark.Error.DslError, ~r/At least one lookup field/, fn ->
      defmodule EmptyByReactor do
        @moduledoc false
        use Reactor, extensions: [Ash.Reactor]

        get :post, Self.Post do
          by %{}
        end
      end
    end
  end

  defmodule SameNameGetReactor do
    @moduledoc false
    use Reactor, extensions: [Ash.Reactor]

    input :lookup_title
    input :action_title

    get :post, Self.Post, :with_title do
      by %{title: input(:lookup_title)}
      inputs %{title: input(:action_title)}
    end
  end

  test "lookup fields and action arguments can have the same name with different values" do
    post = Post.create!(%{title: "Marty"})

    assert {:ok, %{id: id}} =
             Reactor.run(SameNameGetReactor, %{lookup_title: "Marty", action_title: "Marty"}, %{},
               async?: false
             )

    assert id == post.id

    assert {:ok, nil} =
             Reactor.run(SameNameGetReactor, %{lookup_title: "Marty", action_title: "Doc"}, %{},
               async?: false
             )

    assert {:ok, nil} =
             Reactor.run(SameNameGetReactor, %{lookup_title: "Doc", action_title: "Marty"}, %{},
               async?: false
             )
  end

  defmodule ResultGetReactor do
    @moduledoc false
    use Reactor, extensions: [Ash.Reactor]

    create :create_post, Self.Post do
      inputs %{title: value("Marty")}
    end

    get :post, Self.Post do
      by %{id: result(:create_post, [:id]), title: value("Marty")}
    end
  end

  test "lookup values can depend on step results and literal values" do
    assert {:ok, %{title: "Marty"}} = Reactor.run(ResultGetReactor, %{}, %{}, async?: false)
  end

  defmodule NumberGetReactor do
    @moduledoc false
    use Reactor, extensions: [Ash.Reactor]

    input :number

    get :post, Self.Post do
      by %{number: input(:number)}
    end
  end

  test "casts lookup values to the field type" do
    post = Post.create!(%{title: "Marty", number: 42})
    assert {:ok, %{id: id}} = Reactor.run(NumberGetReactor, %{number: "42"}, %{}, async?: false)
    assert id == post.id
  end

  test "rejects invalid and nil lookup values" do
    for number <- ["invalid", nil] do
      NumberGetReactor
      |> Reactor.run(%{number: number}, %{}, async?: false)
      |> Ash.Test.assert_has_error(fn
        %Reactor.Error.Invalid.RunStepError{error: %Ash.Error.Invalid{}} -> true
        _ -> false
      end)
    end
  end

  defmodule PrivateGetReactor do
    @moduledoc false
    use Reactor, extensions: [Ash.Reactor]

    get :post, Self.Post do
      by %{private_title: value("secret")}
    end
  end

  test "supports private lookup fields like get_by code interfaces" do
    post = Post.create!(%{title: "Marty", private_title: "secret"})
    assert {:ok, %{id: id}} = Reactor.run(PrivateGetReactor, %{}, %{}, async?: false)
    assert id == post.id
  end

  defmodule MapGetReactor do
    @moduledoc false
    use Reactor, extensions: [Ash.Reactor]

    input :metadata

    get :post, Self.Post do
      by %{metadata: input(:metadata)}
    end
  end

  test "treats map lookup values as data rather than filter operators" do
    metadata = %{"eq" => "Marty"}
    post = Post.create!(%{title: "Marty", metadata: metadata})

    assert {:ok, %{id: id}} =
             Reactor.run(MapGetReactor, %{metadata: metadata}, %{}, async?: false)

    assert id == post.id
    assert Post.by_metadata!(metadata).id == post.id
  end

  test "requires the by option" do
    assert_raise Spark.Error.DslError, ~r/by/, fn ->
      defmodule MissingByReactor do
        @moduledoc false
        use Reactor, extensions: [Ash.Reactor]

        get :post, Self.Post
      end
    end
  end
end
