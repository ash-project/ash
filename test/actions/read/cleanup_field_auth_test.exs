# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Actions.Read.CleanupFieldAuthTest do
  @moduledoc false
  use ExUnit.Case, async: true

  alias Ash.Test.Domain, as: Domain

  defmodule Author do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
      attribute :secret, :string, public?: true
    end

    relationships do
      has_many :posts, Ash.Test.Actions.Read.CleanupFieldAuthTest.Post, public?: true
    end
  end

  defmodule Post do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    attributes do
      uuid_primary_key :id
      attribute :secret, :string, public?: true
    end

    relationships do
      belongs_to :author, Author, public?: true
    end
  end

  defmodule Settings do
    @moduledoc false
    use Ash.Resource, data_layer: :embedded

    attributes do
      attribute :language, :string, public?: true
    end
  end

  defmodule WrappedSettings do
    @moduledoc false
    use Ash.Type.NewType, subtype_of: Settings
  end

  defmodule Doc do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    actions do
      defaults [:read, create: :*]
    end

    attributes do
      uuid_primary_key :id
      attribute :settings, Settings, public?: true
      attribute :wrapped_settings, WrappedSettings, public?: true
    end
  end

  @forbidden_secret %Ash.ForbiddenField{field: :secret, type: :attribute}

  defp with_secret_visible(record, visible?) do
    %{record | calculations: %{{:__ash_fields_are_visible__, [:secret]} => visible?}}
  end

  test "applies field policies to the related records of every record" do
    id = Ash.UUID.generate()
    hidden = with_secret_visible(%Author{id: id, name: "a", secret: "s"}, false)
    # same primary key, different value: must not reuse the cleanup of `hidden`
    visible = with_secret_visible(%Author{id: id, name: "a", secret: "s"}, true)

    posts = [
      %Post{id: Ash.UUID.generate(), author: hidden},
      %Post{id: Ash.UUID.generate(), author: hidden},
      %Post{id: Ash.UUID.generate(), author: visible},
      %Post{id: Ash.UUID.generate(), author: nil},
      %Post{id: Ash.UUID.generate(), author: %Ash.NotLoaded{field: :author}}
    ]

    query = Ash.Query.load(Post, :author)

    assert [p1, p2, p3, p4, p5] = Ash.Actions.Read.cleanup_field_auth(posts, query)

    assert %{secret: @forbidden_secret, calculations: calculations} = p1.author
    assert calculations == %{}
    assert p2.author == p1.author
    assert %{secret: "s", calculations: calculations} = p3.author
    assert calculations == %{}
    assert p4.author == nil
    assert %Ash.NotLoaded{} = p5.author
  end

  test "applies field policies to related lists and pages, keeping their shape" do
    hidden_post = fn ->
      with_secret_visible(%Post{id: Ash.UUID.generate(), secret: "s"}, false)
    end

    visible_post = with_secret_visible(%Post{id: Ash.UUID.generate(), secret: "s"}, true)
    shared_post = hidden_post.()

    page = %Ash.Page.Offset{
      results: [hidden_post.(), shared_post],
      limit: 2,
      offset: 0,
      more?: true
    }

    authors = [
      %Author{id: Ash.UUID.generate(), posts: [hidden_post.(), visible_post, shared_post]},
      %Author{id: Ash.UUID.generate(), posts: page},
      %Author{id: Ash.UUID.generate(), posts: []},
      %Author{id: Ash.UUID.generate(), posts: %Ash.NotLoaded{field: :posts}},
      %Author{id: Ash.UUID.generate(), posts: [shared_post]}
    ]

    query = Ash.Query.load(Author, :posts)

    assert [a1, a2, a3, a4, a5] = Ash.Actions.Read.cleanup_field_auth(authors, query)

    assert [
             %{secret: @forbidden_secret},
             %{id: visible_id, secret: "s"},
             %{id: shared_id, secret: @forbidden_secret}
           ] = a1.posts

    assert visible_id == visible_post.id
    assert shared_id == shared_post.id

    assert %Ash.Page.Offset{
             results: [%{secret: @forbidden_secret}, %{secret: @forbidden_secret}],
             more?: true
           } = a2.posts

    assert a3.posts == []
    assert %Ash.NotLoaded{} = a4.posts
    assert [%{id: ^shared_id, secret: @forbidden_secret}] = a5.posts

    for post <- a1.posts ++ a2.posts.results ++ a5.posts do
      assert post.calculations == %{}
    end
  end

  test "reads embedded attributes, including a NewType of an embedded resource" do
    Ash.create!(Doc, %{settings: %{language: "en"}, wrapped_settings: %{language: "pl"}})

    assert [
             %Doc{
               settings: %Settings{language: "en"},
               wrapped_settings: %Settings{language: "pl"}
             }
           ] =
             Ash.read!(Doc)
  end
end
