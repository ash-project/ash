# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Changeset.ChangesetTest do
  @moduledoc false
  use ExUnit.Case, async: true

  alias Ash.Test.Domain, as: Domain

  require Ash.Query

  defmodule KeywordErrorValidation do
    @moduledoc false
    use Ash.Resource.Validation

    @impl true
    def init(opts), do: {:ok, opts}

    @impl true
    def validate(_changeset, opts, _context) do
      {:error, field: opts[:field], message: opts[:message]}
    end
  end

  defmodule Slugify do
    use Ash.Resource.Change

    def change(changeset, _opts, _context) do
      Ash.Changeset.before_transaction(changeset, &maybe_slugify_title/1)
    end

    def maybe_slugify_title(changeset) do
      case Ash.Changeset.get_attribute(changeset, :title) do
        title when is_binary(title) ->
          Ash.Changeset.force_change_new_attribute(
            changeset,
            :slug,
            title
            |> String.replace(~r/\s+/, "-")
            |> String.downcase()
          )

        _ ->
          changeset
      end
    end
  end

  defmodule Category do
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    identities do
      identity :unique_name, [:name], pre_check_with: Domain
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]

      create :create_with_confirmation do
        argument :confirm_name, :string do
          allow_nil? false
        end

        argument :false_optional_argument, :boolean do
          allow_nil? false
          default false
        end

        argument :true_optional_argument, :boolean do
          allow_nil? false
          default true
        end

        validate confirm(:name, :confirm_name)
      end

      create :create_with_required_argument do
        argument :confirm_name, :string do
          allow_nil? false
        end
      end

      create :with_name_validation do
        validate present(:name), message: "this validates the name is present"
      end

      create :create_with_private_argument do
        argument :ip_address_public, :string, allow_nil?: false, public?: true
      end

      create :create_with_keyword_argument_validation do
        argument :token, :string, allow_nil?: false

        validate {KeywordErrorValidation, field: :token, message: "invalid token"}
      end

      create :create_with_keyword_attribute_validation do
        validate {KeywordErrorValidation, field: :name, message: "invalid name"}
      end

      create :create_with_private_only_argument do
        argument :secret, :string, allow_nil?: true, public?: false
      end

      update :update_with_private_argument do
        require_atomic? true
        argument :secret, :string, allow_nil?: true, public?: false
        argument :public_note, :string, allow_nil?: true, public?: true
      end

      create :with_constrained_name_validation do
        validate present(:short_name), message: "this validates the short name is present"
      end
    end

    attributes do
      uuid_primary_key :id

      attribute :name, :string do
        public?(true)
      end

      attribute :short_name, :string do
        public?(true)
        constraints max_length: 5
      end
    end

    relationships do
      many_to_many :posts, Ash.Test.Changeset.ChangesetTest.Post,
        public?: true,
        through: Ash.Test.Changeset.ChangesetTest.PostCategory,
        destination_attribute_on_join_resource: :post_id,
        source_attribute_on_join_resource: :category_id
    end
  end

  defmodule Author do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [
        Ash.Test.Authorizer
      ]

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]
    end

    attributes do
      uuid_primary_key :id

      attribute :name, :string do
        public?(true)
      end
    end

    relationships do
      has_many :posts, Ash.Test.Changeset.ChangesetTest.Post,
        destination_attribute: :author_id,
        public?: true

      has_many :unique_posts, Ash.Test.Changeset.ChangesetTest.UniqueNamePerAuthor,
        destination_attribute: :author_id,
        public?: true

      has_many :composite_key_posts, Ash.Test.Changeset.ChangesetTest.CompositeKeyPost,
        destination_attribute: :author_id,
        public?: true
    end
  end

  defmodule PostCategory do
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
      attribute :priority, :integer, default: 0, public?: true
    end

    relationships do
      belongs_to :post, Ash.Test.Changeset.ChangesetTest.Post,
        public?: true,
        primary_key?: true,
        allow_nil?: false

      belongs_to :category, Ash.Test.Changeset.ChangesetTest.Category,
        public?: true,
        primary_key?: true,
        allow_nil?: false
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
    end

    relationships do
      belongs_to :author, Author do
        public?(true)
      end

      many_to_many :categories, Ash.Test.Changeset.ChangesetTest.Category,
        public?: true,
        through: Ash.Test.Changeset.ChangesetTest.PostCategory,
        destination_attribute_on_join_resource: :category_id,
        source_attribute_on_join_resource: :post_id
    end
  end

  defmodule SlugifiedPost do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, update: :*]

      create :create do
        change Slugify
      end
    end

    attributes do
      uuid_primary_key :id

      attribute :title, :string do
        public?(true)
        allow_nil? false
      end

      attribute :slug, :string do
        allow_nil? false
      end
    end
  end

  defmodule BatchChangeSetPublishedAt do
    @moduledoc false
    use Ash.Resource.Change

    @impl true
    def batch_change(changesets, _opts, _context) do
      Enum.map(changesets, fn changeset ->
        if Ash.Changeset.fetch_change(changeset, :published) == {:ok, true} do
          Ash.Changeset.force_change_attribute(changeset, :first_published_at, DateTime.utc_now())
        else
          changeset
        end
      end)
    end
  end

  defmodule ChangeSetSlugOnPublish do
    @moduledoc false
    use Ash.Resource.Change

    @impl true
    def change(changeset, _opts, _context) do
      if Ash.Changeset.fetch_change(changeset, :first_published_at) != :error do
        name = Ash.Changeset.get_attribute(changeset, :name) || "untitled"
        slug = name |> String.downcase() |> String.replace(~r/\s+/, "-")
        Ash.Changeset.force_change_attribute(changeset, :slug, slug)
      else
        changeset
      end
    end
  end

  defmodule PublishablePost do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    attributes do
      uuid_primary_key :id

      attribute :name, :string, public?: true
      attribute :slug, :string, public?: true
      attribute :published, :boolean, default: false, public?: true
      attribute :first_published_at, :utc_datetime, public?: true
    end

    actions do
      defaults [:read]

      create :create do
        accept [:name, :published]

        change BatchChangeSetPublishedAt
        change ChangeSetSlugOnPublish
      end

      update :update do
        accept [:name, :published]
        require_atomic? false

        change BatchChangeSetPublishedAt
        change ChangeSetSlugOnPublish
      end
    end
  end

  defmodule TenantPost do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]
    end

    multitenancy do
      strategy :attribute
      attribute :tenant
    end

    attributes do
      uuid_primary_key :id

      attribute :title, :string do
        public?(true)
      end

      attribute :contents, :string do
        public?(true)
      end

      attribute :tenant, :string do
        public?(true)
      end
    end

    code_interface do
      define :create
    end

    relationships do
      belongs_to :author, Author do
        public?(true)
      end

      many_to_many :categories, Ash.Test.Changeset.ChangesetTest.Category,
        public?: true,
        through: Ash.Test.Changeset.ChangesetTest.PostCategory,
        destination_attribute_on_join_resource: :category_id,
        source_attribute_on_join_resource: :post_id
    end
  end

  defmodule CompositeKeyPost do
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
      attribute :serial, :integer, primary_key?: true, allow_nil?: false, public?: true
      attribute :title, :string, public?: true
      attribute :contents, :string, public?: true
    end

    relationships do
      belongs_to :author, Author do
        public?(true)
      end

      many_to_many :categories, Ash.Test.Changeset.ChangesetTest.Category,
        public?: true,
        through: Ash.Test.Changeset.ChangesetTest.PostCategory,
        destination_attribute_on_join_resource: :category_id,
        source_attribute_on_join_resource: :post_id
    end
  end

  defmodule UniqueNamePerAuthor do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]
    end

    identities do
      identity :unique_name_per_author, [:title, :author_id], pre_check_with: Domain
    end

    attributes do
      uuid_primary_key :id

      attribute :title, :string do
        public?(true)
      end

      attribute :contents, :string do
        public?(true)
      end
    end

    relationships do
      belongs_to :author, Author do
        public?(true)
      end

      many_to_many :categories, Ash.Test.Changeset.ChangesetTest.Category,
        public?: true,
        through: Ash.Test.Changeset.ChangesetTest.PostCategory,
        destination_attribute_on_join_resource: :category_id,
        source_attribute_on_join_resource: :post_id
    end
  end

  defmodule NonResource do
    @moduledoc false
    defstruct [:name]
  end

  defmodule Tag do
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

      attribute :name, :string do
        public?(true)
        allow_nil?(false)
      end

      attribute :category, :string do
        public?(true)
      end

      attribute :priority, :integer do
        public?(true)
      end
    end
  end

  defmodule ResourceWithMultipleConstraintChanges do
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

      attribute :publication_status, :atom do
        public? true
        allow_nil? false
        default :draft
      end

      attribute :published_at, :utc_datetime_usec, public?: true
    end

    changes do
      change set_attribute(:publication_status, :published) do
        where [
          attribute_equals(:published_at, nil),
          compare(:published_at,
            less_than_or_equal_to: &DateTime.utc_now/0
          )
        ]
      end
    end
  end

  defmodule ResourceWithWrongActionType do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      defaults [:read, :destroy]

      create :create do
        accept [:name]
      end

      # This is intentionally wrong - creating a create action named :update
      create :update do
        accept [:name]
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
    end
  end

  test "before transaction hooks can set values" do
    post =
      SlugifiedPost
      |> Ash.create!(%{title: "Foo Bar"}, action: :create)

    assert post.slug == "foo-bar"
  end

  describe "new" do
    test "it wraps a new resource in a `create` changeset" do
      assert %Ash.Changeset{
               action_type: :create,
               attributes: %{},
               data: %Category{},
               errors: [],
               valid?: true
             } =
               Category
               |> Ash.Changeset.new()
    end

    test "it wraps a resource's record in an `update` changeset" do
      record =
        Category
        |> Ash.Changeset.for_create(:create, %{name: "foo"})
        |> Ash.create!()

      assert %Ash.Changeset{
               action_type: :update,
               attributes: %{},
               data: %Category{name: "foo"},
               errors: [],
               valid?: true
             } =
               record
               |> Ash.Changeset.new()
    end

    test "it raises an error for a non-resource record" do
      assert_raise ArgumentError,
                   ~r/`Ash.Test.Changeset.ChangesetTest.NonResource` is not a Spark DSL module/,
                   fn ->
                     %NonResource{name: "foo"}
                     |> Ash.Changeset.new()
                   end
    end
  end

  describe "with_hooks/2" do
    test "it applies a before_transaction function on a changeset" do
      capitalize_name = fn changeset = %Ash.Changeset{attributes: %{name: name}} ->
        %{
          changeset
          | attributes: Map.merge(changeset.attributes, %{name: String.capitalize(name)})
        }
      end

      changeset =
        Category
        |> Ash.Changeset.for_create(:create, %{name: "foo"})

      changeset = %{changeset | before_transaction: [capitalize_name]}

      category = changeset |> Ash.create!()

      assert %Category{name: "Foo"} = category
    end

    test "it applies a before_action function on a changeset" do
      capitalize_name = fn changeset = %Ash.Changeset{attributes: %{name: name}} ->
        %{
          changeset
          | attributes: Map.merge(changeset.attributes, %{name: String.capitalize(name)})
        }
      end

      changeset =
        Category
        |> Ash.Changeset.for_create(:create, %{name: "foo"})

      changeset = %{changeset | before_action: [capitalize_name]}

      category = changeset |> Ash.create!()

      assert %Category{name: "Foo"} = category
    end

    test "it applies a after_action function on a changeset" do
      capitalize_name = fn _changeset, result = %{name: _} ->
        {:ok, %{result | name: "modified"}}
      end

      changeset =
        Category
        |> Ash.Changeset.for_create(:create, %{name: "foo"})

      changeset = %{changeset | after_action: [capitalize_name]}

      category = changeset |> Ash.create!()
      assert %Category{name: "modified"} = category

      assert {:ok, %Category{name: "foo"}} = Ash.get(Category, category.id)
    end

    test "it applies an around_transaction function on a changeset" do
      change_name = fn changeset, callback ->
        %{attributes: %{name: name}} = changeset

        changeset = %{
          changeset
          | attributes: Map.merge(changeset.attributes, %{name: "#{name}_before"})
        }

        {:ok, result, changeset, notifications} = callback.(changeset)

        result = %{result | name: "#{result.name}_after"}

        {:ok, result, changeset, notifications}
      end

      changeset =
        Category
        |> Ash.Changeset.for_create(:create, %{name: "foo"})
        |> Ash.Changeset.around_transaction(change_name)

      category = changeset |> Ash.create!()

      assert %Category{name: "foo_before_after"} = category
    end
  end

  describe "after_action hooks" do
    test "every hook sees the after_action phase, not only the first" do
      test_pid = self()

      Category
      |> Ash.Changeset.for_create(:create, %{name: "foo"})
      |> Ash.Changeset.after_action(fn changeset, record ->
        send(test_pid, {:phase, 1, changeset.phase})
        {:ok, record}
      end)
      |> Ash.Changeset.after_action(fn changeset, record ->
        send(test_pid, {:phase, 2, changeset.phase})
        {:ok, record}
      end)
      |> Ash.create!()

      assert_received {:phase, 1, :after_action}
      assert_received {:phase, 2, :after_action}
    end
  end

  describe "get_attribute/2" do
    setup do
      category =
        Category
        |> Ash.Changeset.for_create(:create, %{name: "foo"})
        |> Ash.create!()

      {:ok, %{category: category}}
    end

    test "it get an attribute of the changeset", %{category: category} do
      changeset =
        category
        |> Ash.Changeset.for_update(:update, %{name: "bar"})

      assert "bar" == Ash.Changeset.get_attribute(changeset, :name)
    end

    test "it falls back to the original value of the attribute", %{category: category} do
      changeset =
        category
        |> Ash.Changeset.new()

      assert "foo" == Ash.Changeset.get_attribute(changeset, :name)
    end

    test "it returns nil if the attribute not found" do
      changeset =
        Category
        |> Ash.Changeset.new()

      assert %{} == changeset.attributes

      assert is_nil(Ash.Changeset.get_attribute(changeset, :not_there))
    end
  end

  describe "fetch_change/2" do
    test "it get a changed attribute of the changeset" do
      category =
        Category
        |> Ash.Changeset.for_create(:create, %{name: "foo"})
        |> Ash.create!()

      changeset =
        category
        |> Ash.Changeset.for_update(:update, %{name: "bar"})

      assert {:ok, "bar"} == Ash.Changeset.fetch_change(changeset, :name)
    end

    test "it returns :error if the attribute not found" do
      changeset =
        Category
        |> Ash.Changeset.new()

      assert %{} == changeset.attributes

      assert :error == Ash.Changeset.fetch_change(changeset, :none)
    end
  end

  describe "set_context/2" do
    test "it sets context to a given map" do
      changeset =
        Category
        |> Ash.Changeset.new()
        |> Ash.Changeset.set_context(%{key: "value"})

      assert "value" == changeset.context.key
    end
  end

  describe "put_context/2" do
    test "it puts a value in a context key" do
      changeset =
        Category
        |> Ash.Changeset.new()
        |> Ash.Changeset.put_context(:key, "value")

      assert "value" == changeset.context.key
    end
  end

  describe "manage_relationship/3" do
    test "it works for belongs_to relationships" do
      author = %{name: "title"}

      post =
        Post
        |> Ash.Changeset.new()
        |> Ash.Changeset.manage_relationship(:author, author, on_no_match: :create)
        |> Ash.create!()

      assert [%{name: "title"}] = Ash.read!(Author)

      assert %{name: "title"} = Ash.load!(post, :author).author
    end

    test "it removes belongs_to entities on replace" do
      author = %{name: "title"}

      post =
        Post
        |> Ash.Changeset.new()
        |> Ash.Changeset.manage_relationship(:author, author, on_no_match: :create)
        |> Ash.create!()

      new_author = %{name: "title2"}

      post =
        post
        |> Ash.Changeset.new()
        |> Ash.Changeset.manage_relationship(:author, new_author,
          on_no_match: :create,
          on_missing: :destroy
        )
        |> Ash.update!()

      assert [%{name: "title2"}] = Ash.read!(Author)

      assert %{name: "title2"} = Ash.load!(post, :author).author
    end

    test "upsert with many_to_many relationships creates and relates records, and returns the created/related records" do
      Category
      |> Ash.Changeset.for_create(:create, %{name: "foo"})
      |> Ash.create!()

      post =
        Post
        |> Ash.Changeset.new()
        |> Ash.Changeset.manage_relationship(:categories, [%{name: "foo"}, %{name: "bar"}],
          on_lookup: :relate,
          on_no_match: :create
        )
        |> Ash.create!()

      assert [%{name: "bar"}, %{name: "foo"}] = Enum.sort_by(post.categories, & &1.name)
    end

    test "value_is_key option determines what single values are keyed as" do
      changeset =
        Post
        |> Ash.Changeset.new()
        |> Ash.Changeset.manage_relationship(:categories, ["foo", "bar"],
          on_lookup: :relate,
          on_no_match: :create
        )

      inputs = changeset.relationships.categories |> Enum.at(0) |> elem(0)

      assert inputs == [%{id: "foo"}, %{id: "bar"}]

      changeset =
        Post
        |> Ash.Changeset.new()
        |> Ash.Changeset.manage_relationship(:categories, ["foo", "bar"],
          value_is_key: :name,
          on_lookup: :relate,
          on_no_match: :create
        )

      inputs = changeset.relationships.categories |> Enum.at(0) |> elem(0)

      assert inputs == [%{name: "foo"}, %{name: "bar"}]
    end

    test "upsert with many_to_many relationships can eager validate" do
      Category
      |> Ash.Changeset.for_create(:create, %{name: "foo"})
      |> Ash.create!()

      assert %{valid?: false, errors: [%Ash.Error.Query.NotFound{}]} =
               Post
               |> Ash.Changeset.new()
               |> Ash.Changeset.manage_relationship(:categories, [%{name: "foo"}, %{name: "bar"}],
                 on_lookup: :relate,
                 eager_validate_with: Ash,
                 use_identities: [:unique_name]
               )

      assert %{valid?: true} =
               Post
               |> Ash.Changeset.new()
               |> Ash.Changeset.manage_relationship(:categories, [%{name: "foo"}],
                 on_lookup: :relate,
                 eager_validate_with: Ash,
                 use_identities: [:unique_name]
               )
    end

    test "upsert with many_to_many relationships can eager validate with eager_validate?" do
      Category
      |> Ash.Changeset.for_create(:create, %{name: "foo"})
      |> Ash.create!()

      assert %{valid?: false, errors: [%Ash.Error.Query.NotFound{}]} =
               Post
               |> Ash.Changeset.new()
               |> Ash.Changeset.manage_relationship(:categories, [%{name: "foo"}, %{name: "bar"}],
                 on_lookup: :relate,
                 eager_validate?: true,
                 use_identities: [:unique_name]
               )

      assert %{valid?: true} =
               Post
               |> Ash.Changeset.new()
               |> Ash.Changeset.manage_relationship(:categories, [%{name: "foo"}],
                 on_lookup: :relate,
                 eager_validate?: true,
                 use_identities: [:unique_name]
               )
    end

    test "it creates related entities" do
      post1 = %{title: "title"}
      post2 = %{title: "title"}

      author =
        Author
        |> Ash.Changeset.new()
        |> Ash.Changeset.manage_relationship(:posts, [post1, post2], on_no_match: :create)
        |> Ash.create!()

      assert [%{title: "title"}, %{title: "title"}] = Ash.read!(Post)

      assert %{posts: [%{title: "title"}, %{title: "title"}]} = Ash.load!(author, :posts)
    end

    test "it ignores creates if configured" do
      post1 = %{title: "title"}
      post2 = %{title: "title"}

      author =
        Author
        |> Ash.Changeset.new()
        |> Ash.Changeset.manage_relationship(:posts, [post1, post2], on_no_match: :ignore)
        |> Ash.create!()

      assert [] = Ash.read!(Post)

      assert %{posts: []} = Ash.load!(author, :posts)
    end

    test "it errors on creates if configured" do
      post1 = %{title: "title"}
      post2 = %{title: "title"}

      assert_raise Ash.Error.Invalid,
                   ~r/Invalid value provided for posts: changes would create a new related record/,
                   fn ->
                     Author
                     |> Ash.Changeset.new()
                     |> Ash.Changeset.manage_relationship(:posts, [post1, post2],
                       on_no_match: :error
                     )
                     |> Ash.create!()
                   end
    end

    test "it destroys related records if not present" do
      post1 = %{title: "title"}
      post2 = %{title: "title"}

      author =
        Author
        |> Ash.Changeset.new()
        |> Ash.Changeset.manage_relationship(:posts, [post1, post2], on_no_match: :create)
        |> Ash.create!()

      assert [%{title: "title"}, %{title: "title"}] = Ash.read!(Post)

      author
      |> Ash.Changeset.new()
      |> Ash.Changeset.manage_relationship(:posts, [], on_missing: :destroy)
      |> Ash.update!()

      assert [] = Ash.read!(Post)
    end

    test "it unrelates records if specified" do
      post1 = %{title: "title"}
      post2 = %{title: "title1"}

      author =
        Author
        |> Ash.Changeset.new()
        |> Ash.Changeset.manage_relationship(:unique_posts, [post1, post2],
          on_no_match: :create,
          use_identities: [:unique_name_per_author]
        )
        |> Ash.create!()

      assert [%{title: "title"}, %{title: "title1"}] =
               Enum.sort_by(Ash.read!(UniqueNamePerAuthor), & &1.title)

      author =
        author
        |> Ash.Changeset.new()
        |> Ash.Changeset.manage_relationship(:unique_posts, [%{title: "title"}],
          on_missing: :unrelate,
          use_identities: [:unique_name_per_author]
        )
        |> Ash.update!()

      assert [%{title: "title"}, %{title: "title1"}] =
               Enum.sort_by(Ash.read!(UniqueNamePerAuthor), & &1.title)

      assert %{unique_posts: [%{title: "title"}]} = Ash.load!(author, :unique_posts)
    end

    test "it properly assumes the destination field of the relationship matches records when not provided" do
      post1 = %{title: "title"}
      post2 = %{title: "title"}

      author =
        Author
        |> Ash.Changeset.new()
        |> Ash.Changeset.manage_relationship(:posts, [post1, post2], on_no_match: :create)
        |> Ash.create!()

      assert [%{title: "title"}, %{title: "title"}] = Ash.read!(Post)

      author =
        author
        |> Ash.Changeset.new()
        |> Ash.Changeset.manage_relationship(:posts, [], on_missing: :unrelate)
        |> Ash.update!()

      assert [%{title: "title"}, %{title: "title"}] = Ash.read!(Post)

      assert %{posts: []} = Ash.load!(author, :posts)
    end

    test "it updates records" do
      post1 = %{title: "title"}
      post2 = %{title: "title"}

      author =
        Author
        |> Ash.Changeset.new()
        |> Ash.Changeset.manage_relationship(:posts, [post1, post2], on_no_match: :create)
        |> Ash.create!()

      assert posts = [%{title: "title"}, %{title: "title"}] = Ash.read!(Post)

      post_ids = Enum.map(posts, &Map.get(&1, :id))
      input = Enum.map(post_ids, &%{"id" => &1, title: "new_title"})

      author
      |> Ash.Changeset.new()
      |> Ash.Changeset.manage_relationship(:posts, input, on_match: :update)
      |> Ash.update!()

      assert [%{title: "new_title"}, %{title: "new_title"}] = Ash.read!(Post)
    end

    test "it updates only join records in many_to_many relationships with on_match: :update_join" do
      post =
        Post
        |> Ash.Changeset.new()
        |> Ash.Changeset.manage_relationship(
          :categories,
          [%{name: "foo", priority: 0}, %{name: "bar", priority: 1}],
          on_no_match: :create,
          join_keys: [:priority]
        )
        |> Ash.create!()

      assert [%{id: foo_id, name: "foo"}, %{id: bar_id, name: "bar"}] =
               Ash.read!(Category) |> Enum.sort_by(& &1.name, :desc)

      assert [%{category_id: ^foo_id, priority: 0}, %{category_id: ^bar_id, priority: 1}] =
               Ash.read!(PostCategory) |> Enum.sort_by(& &1.priority)

      post
      |> Ash.Changeset.new()
      |> Ash.Changeset.manage_relationship(
        :categories,
        [%{name: "foo", priority: 2}],
        on_match: :update_join,
        use_identities: [:unique_name],
        join_keys: [:priority]
      )
      |> Ash.update!()

      assert [%{id: ^foo_id, name: "foo"}, %{id: ^bar_id, name: "bar"}] =
               Ash.read!(Category) |> Enum.sort_by(& &1.name, :desc)

      assert [%{category_id: ^bar_id, priority: 1}, %{category_id: ^foo_id, priority: 2}] =
               Ash.read!(PostCategory) |> Enum.sort_by(& &1.priority)
    end
  end

  describe "manage_relationship/3 type: :append_and_remove" do
    test "it replaces entities to a resource's relationship" do
      post1 = Post |> Ash.Changeset.for_create(:create, %{title: "title1"}) |> Ash.create!()
      post2 = Post |> Ash.Changeset.for_create(:create, %{title: "title2"}) |> Ash.create!()

      author =
        Author
        |> Ash.Changeset.new()
        |> Ash.Changeset.manage_relationship(:posts, [post1], type: :append_and_remove)
        |> Ash.create!()

      [author] =
        Author
        |> Ash.Query.load(posts: [:author])
        |> Ash.Query.filter(id == ^author.id)
        |> Ash.read!()

      assert [author_post] = author.posts

      assert author_post.id == post1.id

      author =
        author
        |> Ash.Changeset.new()
        |> Ash.Changeset.manage_relationship(:posts, [post2], type: :append_and_remove)
        |> Ash.update!()

      [author] =
        Author
        |> Ash.Query.load(posts: [:author])
        |> Ash.Query.filter(id == ^author.id)
        |> Ash.read!()

      assert [author_post] = author.posts

      assert author_post.id == post2.id
    end

    test "it accepts a map %{att1: value1, att2: value2} representing primary key as a second param" do
      post1 =
        CompositeKeyPost
        |> Ash.Changeset.for_create(:create, %{serial: 1})
        |> Ash.create!()

      author =
        Author
        |> Ash.Changeset.new()
        |> Ash.Changeset.manage_relationship(
          :composite_key_posts,
          [%{id: post1.id, serial: post1.serial}],
          type: :append_and_remove
        )
        |> Ash.create!()

      [fetched_post] =
        CompositeKeyPost
        |> Ash.Query.load(author: :composite_key_posts)
        |> Ash.Query.filter(id == ^post1.id and serial == ^post1.serial)
        |> Ash.read!()

      assert Ash.reload!(author) == Ash.reload!(fetched_post.author)
    end

    test "it accepts a list of maps representing primary_keys as a second param" do
      post1 =
        CompositeKeyPost
        |> Ash.Changeset.for_create(:create, %{serial: 1})
        |> Ash.create!()

      post2 =
        CompositeKeyPost
        |> Ash.Changeset.for_create(:create, %{serial: 2})
        |> Ash.create!()

      author =
        Author
        |> Ash.Changeset.new()
        |> Ash.Changeset.manage_relationship(
          :composite_key_posts,
          [
            %{id: post1.id, serial: post1.serial},
            %{id: post2.id, serial: post2.serial}
          ],
          type: :append_and_remove
        )
        |> Ash.create!()

      [fetched_post] =
        CompositeKeyPost
        |> Ash.Query.load(author: :composite_key_posts)
        |> Ash.Query.filter(id == ^post1.id and serial == ^post1.serial)
        |> Ash.read!()

      assert Ash.reload!(author) == Ash.reload!(fetched_post.author)
    end

    test "it accepts mix of entities and maps representing primary_keys as a second param" do
      post1 =
        CompositeKeyPost
        |> Ash.Changeset.for_create(:create, %{serial: 1})
        |> Ash.create!()

      post2 =
        CompositeKeyPost
        |> Ash.Changeset.for_create(:create, %{serial: 2})
        |> Ash.create!()

      author =
        Author
        |> Ash.Changeset.new()
        |> Ash.Changeset.manage_relationship(
          :composite_key_posts,
          [
            %{id: post1.id, serial: post1.serial},
            post2
          ],
          type: :append_and_remove
        )
        |> Ash.create!()

      [fetched_author] =
        Author
        |> Ash.Query.load(:composite_key_posts)
        |> Ash.Query.filter(id == ^author.id)
        |> Ash.read!()

      assert Enum.sort(Enum.map(fetched_author.composite_key_posts, & &1.id)) ==
               Enum.sort([post1.id, post2.id])
    end

    test "it returns error if one of relationship entities is invalid" do
      post1 =
        CompositeKeyPost
        |> Ash.Changeset.for_create(:create, %{serial: 1})
        |> Ash.create!()

      post2 =
        CompositeKeyPost
        |> Ash.Changeset.for_create(:create, %{serial: 2})
        |> Ash.create!()

      invalid_post =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "a title"})
        |> Ash.create!()

      changeset =
        Author
        |> Ash.Changeset.new()
        |> Ash.Changeset.manage_relationship(
          :composite_key_posts,
          [
            %{id: post1.id, serial: post1.serial},
            post2,
            invalid_post
          ],
          type: :append_and_remove
        )

      assert [%Ash.Error.Changes.InvalidRelationship{} = relation_error] = changeset.errors
      assert relation_error.message =~ "cannot provide structs that don't match the destination"
    end

    test "it returns error if relationship does not exists" do
      post1 = Post |> Ash.Changeset.for_create(:create, %{title: "foo"}) |> Ash.create!()

      changeset =
        Author
        |> Ash.Changeset.new()
        |> Ash.Changeset.manage_relationship(:na, post1, type: :append_and_remove)

      assert %{} == changeset.relationships
      assert [%Ash.Error.Changes.NoSuchRelationship{}] = changeset.errors
    end
  end

  describe "changing_attribute?/2" do
    test "it returns true if the attribute is being changed by the current changeset" do
      changeset = Post |> Ash.Changeset.for_create(:create, %{title: "title1"})
      assert Ash.Changeset.changing_attribute?(changeset, :title)
    end

    test "it returns false if the attribute is NOT being changed by the current changeset" do
      changeset = Post |> Ash.Changeset.for_create(:create, %{title: "title1"})
      refute Ash.Changeset.changing_attribute?(changeset, :contents)
    end
  end

  describe "changing_relationship?/2" do
    test "it returns true if the attribute is being changed by the current changeset" do
      post = Post |> Ash.Changeset.for_create(:create, %{title: "title2"}) |> Ash.create!()

      changeset =
        Author
        |> Ash.Changeset.new()
        |> Ash.Changeset.manage_relationship(:posts, [post], type: :append_and_remove)

      assert Ash.Changeset.changing_relationship?(changeset, :posts)
    end

    test "it returns false if the attribute is NOT being changed by the current changeset" do
      changeset = Post |> Ash.Changeset.for_create(:create, %{title: "title1"})
      refute Ash.Changeset.changing_relationship?(changeset, :posts)
    end
  end

  describe "change_new_attribute/3" do
    test "it changes attribute if it's not currently being changed" do
      changeset =
        Post
        |> Ash.Changeset.new()
        |> Ash.Changeset.change_new_attribute(:contents, "some content")
        |> Ash.Changeset.for_create(:create, %{title: "title1"})

      assert %Ash.Changeset{attributes: %{title: "title1", contents: "some content"}} = changeset
    end

    test "it keeps the current value of attribute if it's currently being changed" do
      changeset =
        Post
        |> Ash.Changeset.new()
        |> Ash.Changeset.change_new_attribute(:title, "another title")
        |> Ash.Changeset.for_create(:create, %{title: "title1"})

      assert %Ash.Changeset{
               attributes: %{
                 title: "title1"
               }
             } = changeset
    end
  end

  describe "arguments" do
    test "arguments can be used in valid changes" do
      Category
      |> Ash.Changeset.new()
      |> Ash.Changeset.set_argument(:confirm_name, "foo")
      |> Ash.Changeset.for_create(:create_with_confirmation, %{"name" => "foo"})
      |> Ash.create!()
    end

    test "arguments can be provided as strings" do
      Category
      |> Ash.Changeset.new()
      |> Ash.Changeset.set_argument("confirm_name", "foo")
      |> Ash.Changeset.for_create(:create_with_confirmation, %{"name" => "foo"})
      |> Ash.create!()
    end

    test "arguments can be used in invalid changes" do
      assert_raise Ash.Error.Invalid, ~r/confirmation did not match value/, fn ->
        Category
        |> Ash.Changeset.new()
        |> Ash.Changeset.set_argument(:confirm_name, "bar")
        |> Ash.Changeset.for_create(:create_with_confirmation, %{"name" => "foo"})
        |> Ash.create!()
      end
    end

    test "required arguments can't be nil" do
      assert_raise Ash.Error.Invalid, ~r/argument confirm_name is required/, fn ->
        Category
        |> Ash.Changeset.for_create(:create_with_required_argument, %{"name" => "foo"})
        |> Ash.create!()
      end
    end

    test "optional arguments should use the default" do
      changeset =
        Category
        |> Ash.Changeset.for_create(:create_with_confirmation)

      assert Ash.Changeset.get_argument(changeset, :true_optional_argument) == true
      assert Ash.Changeset.get_argument(changeset, :false_optional_argument) == false
    end

    test "arguments not defined on the action add an error" do
      changeset =
        Category
        |> Ash.Changeset.for_create(:create_with_confirmation)
        |> Ash.Changeset.force_set_argument(:unknown_argument, "foo")

      assert Enum.any?(changeset.errors, fn error ->
               match?(%Ash.Error.Invalid.NoSuchInput{input: :unknown_argument}, error)
             end)

      refute Map.has_key?(changeset.arguments, :unknown_argument)
      assert is_nil(changeset.arguments[nil])
    end

    test "arguments set before choosing an action are checked against its declarations" do
      changeset =
        Category
        |> Ash.Changeset.new()
        |> Ash.Changeset.set_argument(:unknown_argument, "foo")

      assert changeset.valid?

      changeset = Ash.Changeset.for_create(changeset, :create)

      refute changeset.valid?

      assert [%Ash.Error.Invalid.NoSuchInput{input: :unknown_argument, action: :create}] =
               changeset.errors
    end
  end

  describe "validation keyword errors" do
    test "keyword list errors on action arguments use InvalidArgument" do
      assert [
               %Ash.Error.Changes.InvalidArgument{
                 class: :invalid,
                 field: :token,
                 message: "invalid token",
                 path: []
               }
             ] =
               Ash.Changeset.for_create(Category, :create_with_keyword_argument_validation, %{
                 token: "bad"
               }).errors
    end

    test "keyword list errors on attributes use InvalidAttribute" do
      assert [
               %Ash.Error.Changes.InvalidAttribute{
                 class: :invalid,
                 field: :name,
                 message: "invalid name",
                 path: []
               }
             ] =
               Ash.Changeset.for_create(Category, :create_with_keyword_attribute_validation, %{
                 name: "bad"
               }).errors
    end
  end

  describe "private argument boundary (public?: false)" do
    test "create: a private argument cannot be set from string-keyed params" do
      changeset =
        Ash.Changeset.for_create(Category, :create_with_private_only_argument, %{
          "secret" => "attacker"
        })

      refute Map.has_key?(changeset.arguments, :secret),
             "private argument must not be settable from string-keyed params"
    end

    test "atomic update: a private argument cannot be set from string-keyed params" do
      changeset =
        Ash.Changeset.fully_atomic_changeset(Category, :update_with_private_argument, %{
          "secret" => "attacker"
        })

      assert match?(%Ash.Changeset{}, changeset),
             "expected a changeset, got: #{inspect(changeset)}"

      assert Enum.any?(changeset.errors, fn error ->
               match?(%Ash.Error.Invalid.NoSuchInput{input: "secret"}, error)
             end),
             "expected string-keyed private argument to be rejected as NoSuchInput"

      refute Map.has_key?(changeset.arguments, :secret),
             "private argument must not be present in changeset.arguments"
    end

    test "atomic update: a private argument cannot be set from atom-keyed params" do
      changeset =
        Ash.Changeset.fully_atomic_changeset(Category, :update_with_private_argument, %{
          secret: "attacker"
        })

      assert match?(%Ash.Changeset{}, changeset),
             "expected a changeset, got: #{inspect(changeset)}"

      assert Enum.any?(changeset.errors, fn error ->
               match?(%Ash.Error.Invalid.NoSuchInput{input: :secret}, error)
             end),
             "expected atom-keyed private argument to be rejected as NoSuchInput"

      refute Map.has_key?(changeset.arguments, :secret),
             "private argument must not be present in changeset.arguments"
    end

    test "atomic update: a public argument is still accepted from params" do
      changeset =
        Ash.Changeset.fully_atomic_changeset(Category, :update_with_private_argument, %{
          "public_note" => "hello"
        })

      assert match?(%Ash.Changeset{}, changeset),
             "expected a changeset, got: #{inspect(changeset)}"

      refute Enum.any?(changeset.errors, fn error ->
               match?(%Ash.Error.Invalid.NoSuchInput{}, error)
             end),
             "a public argument must not be rejected as NoSuchInput"

      assert Ash.Changeset.get_argument(changeset, :public_note) == "hello"
    end
  end

  describe "for_<action>" do
    test "arguments are validated" do
      assert [
               %Ash.Error.Changes.InvalidAttribute{
                 class: :invalid,
                 field: :confirm_name,
                 message: "confirmation did not match value",
                 path: []
               }
             ] =
               Ash.Changeset.for_create(Category, :create_with_confirmation, %{
                 "name" => "foo",
                 "confirm_name" => "bar"
               }).errors
    end

    test "private_arguments are validated" do
      assert [
               %Ash.Error.Changes.InvalidArgument{
                 class: :invalid,
                 field: :ip_address_public,
                 message: "can't set public arguments using the private_arguments option."
               }
             ] =
               Ash.Changeset.for_create(Category, :create_with_private_argument, %{},
                 private_arguments: %{ip_address_public: "123"}
               ).errors

      assert [
               %Ash.Error.Changes.InvalidArgument{
                 class: :invalid,
                 field: :ip_address_public,
                 message: "can't set public arguments with set_private_argument/3"
               },
               %Ash.Error.Changes.Required{
                 class: :invalid,
                 field: :ip_address_public
               }
             ] =
               Ash.Changeset.for_create(Category, :create_with_private_argument, %{})
               |> Ash.Changeset.set_private_argument(:ip_address_public, "123")
               |> Map.get(:errors)

      assert [] =
               Ash.Changeset.for_create(
                 Category,
                 :create_with_private_argument,
                 %{ip_address_public: "123"},
                 private_arguments: %{}
               ).errors
    end

    test "for_action works the same as calling for_<action>" do
      changeset_1 =
        Category
        |> Ash.Changeset.for_create(:create)

      changeset_2 =
        Category
        |> Ash.Changeset.for_action(:create)

      assert changeset_1 == changeset_2
    end

    test "a message can be specified as part of a `present` validation" do
      assert [
               %Ash.Error.Changes.InvalidAttribute{
                 class: :invalid,
                 field: :name,
                 message: "this validates the name is present",
                 path: []
               }
             ] =
               Ash.Changeset.for_create(Category, :with_name_validation, %{"name" => ""}).errors
    end

    test "a `present` validation is dropped for a field that already failed to cast" do
      errors =
        Ash.Changeset.for_create(Category, :with_constrained_name_validation, %{
          "short_name" => "far too long to fit"
        }).errors

      assert [%Ash.Error.Changes.InvalidAttribute{field: :short_name, message: message}] = errors
      assert message =~ "length must be less than or equal to"
    end

    test "a `present` validation still reports a field that is merely absent" do
      errors =
        Ash.Changeset.for_create(Category, :with_constrained_name_validation, %{
          "short_name" => ""
        }).errors

      assert [
               %Ash.Error.Changes.InvalidAttribute{
                 field: :short_name,
                 message: "this validates the short name is present"
               }
             ] = errors
    end

    test "it fails when the requested create action doesn't exist on the resource" do
      assert_raise(ArgumentError, ~r/no such create action/i, fn ->
        Ash.Changeset.for_create(Category, :bananas, %{}, [])
      end)
    end

    test "it fails when the requested update action doesn't exist on the resource" do
      category = Ash.create!(Category, action: :create)

      assert_raise(ArgumentError, ~r/no such update action/i, fn ->
        Ash.Changeset.for_update(category, :bananas, %{}, [])
      end)
    end

    test "it fails when the requested destroy action doesn't exist on the resource" do
      category = Ash.create!(Category, action: :create)

      assert_raise(ArgumentError, ~r/no such destroy action/i, fn ->
        Ash.Changeset.for_destroy(category, :bananas, %{}, [])
      end)
    end

    test "it fails when the action type doesn't match the changeset function" do
      # Test calling for_update with a create action
      record =
        ResourceWithWrongActionType
        |> Ash.Changeset.for_create(:create, %{name: "test"})
        |> Ash.create!()

      # After the fix, it should produce a clear error about wrong action type
      assert_raise(
        ArgumentError,
        ~r/Action :update is a :create action, but we were expecting an :update action/,
        fn ->
          Ash.Changeset.for_update(record, :update, %{name: "updated"})
        end
      )
    end

    test "it provides helpful suggestion in action type mismatch error" do
      record =
        ResourceWithWrongActionType
        |> Ash.Changeset.for_create(:create, %{name: "test"})
        |> Ash.create!()

      error_message =
        assert_raise(
          ArgumentError,
          fn ->
            Ash.Changeset.for_update(record, :update, %{name: "updated"})
          end
        ).message

      assert error_message =~ "Perhaps"
      assert error_message =~ "is not an :update action?"
    end

    test "it provides helpful error when passing module to for_update" do
      assert_raise(
        ArgumentError,
        ~r/The first argument of.*for_update.*must be one of/,
        fn ->
          # apply/3 hides the intentionally-wrong argument type from the type checker
          apply(Ash.Changeset, :for_update, [
            ResourceWithWrongActionType,
            :update,
            %{name: "test"}
          ])
        end
      )
    end

    test "it provides helpful error when passing ID to for_update" do
      error_message =
        assert_raise(
          ArgumentError,
          fn ->
            # apply/3 hides the intentionally-wrong argument type from the type checker
            apply(Ash.Changeset, :for_update, ["some-id", :update, %{name: "test"}])
          end
        ).message

      assert error_message =~ "The first argument of"
      assert error_message =~ "for_update"
      assert error_message =~ "must be one of"
    end

    test "it provides helpful error when passing record to for_create" do
      record =
        ResourceWithWrongActionType
        |> Ash.Changeset.for_create(:create, %{name: "test"})
        |> Ash.create!()

      error_message =
        assert_raise(
          ArgumentError,
          fn ->
            Ash.Changeset.for_create(record, :create, %{name: "test2"})
          end
        ).message

      assert error_message =~ "The first argument of"
      assert error_message =~ "for_create"
      assert error_message =~ "must be a resource module"
    end
  end

  describe "update_change/3" do
    test "updates the attribute if it exists" do
      changeset =
        Tag
        |> Ash.Changeset.new()
        |> Ash.Changeset.change_attribute(:name, "FOO")
        |> Ash.Changeset.update_change(:name, &String.downcase/1)
        |> Ash.Changeset.for_create(:create)

      assert %Ash.Changeset{attributes: %{name: "foo"}} = changeset
    end

    test "does not call the update function if the attribute is not set" do
      Tag
      |> Ash.Changeset.new()
      |> Ash.Changeset.update_change(:category, fn _ -> raise "I should not be called" end)
      |> Ash.Changeset.for_create(:create)
    end

    test "does not call the update function on attributes that failed initial validation" do
      Tag
      |> Ash.Changeset.new()
      |> Ash.Changeset.change_attribute(:priority, "foo")
      |> Ash.Changeset.update_change(:priority, fn _ -> raise "I should not be called" end)
      |> Ash.Changeset.for_create(:create)
    end

    test "gets called with casted attributes" do
      changeset =
        Tag
        |> Ash.Changeset.new()
        |> Ash.Changeset.change_attribute(:priority, "3")
        |> Ash.Changeset.update_change(:priority, &(&1 + 1))
        |> Ash.Changeset.for_create(:create)

      assert %Ash.Changeset{attributes: %{priority: 4}} = changeset
    end
  end

  describe "present?" do
    test "for non-relationship attribute" do
      # when present
      changeset = Ash.Changeset.for_create(Post, :create, %{title: "title"})
      assert Ash.Changeset.present?(changeset, :title)

      # when absent
      changeset = Ash.Changeset.for_create(Post, :create, %{title: nil})
      refute Ash.Changeset.present?(changeset, :title)
    end

    test "for belongs_to relationship and its source attribute" do
      author = Ash.Changeset.for_create(Author, :create) |> Ash.create!()

      # when present
      changeset =
        Ash.Changeset.for_create(Post, :create)
        |> Ash.Changeset.manage_relationship(:author, author, type: :append_and_remove)

      assert Ash.Changeset.present?(changeset, :author)
      assert Ash.Changeset.present?(changeset, :author_id)

      # when absent
      changeset = Ash.Changeset.for_create(Post, :create)

      refute Ash.Changeset.present?(changeset, :author)
      refute Ash.Changeset.present?(changeset, :author_id)

      # when absent (set to nil)
      changeset =
        Ash.Changeset.for_create(Post, :create)
        |> Ash.Changeset.manage_relationship(:author, nil, type: :append_and_remove)

      refute Ash.Changeset.present?(changeset, :author)
      refute Ash.Changeset.present?(changeset, :author_id)
    end
  end

  test "some test" do
    resource =
      ResourceWithMultipleConstraintChanges
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()

    updated_resource =
      resource
      |> Ash.Changeset.for_update(:update, %{published_at: ~U[2024-01-01T09:22:22Z]})
      |> Ash.update!()

    assert :published == updated_resource.publication_status
  end

  describe "force_change_attribute" do
    test "it changes the attribute to a value" do
      post = Ash.Changeset.for_create(Post, :create) |> Ash.create!()

      changeset =
        post
        |> Ash.Changeset.for_update(:update, %{})
        |> Ash.Changeset.force_change_attribute(:title, "foo")

      assert changeset.attributes == %{title: "foo"}
    end

    test "it sets the attribute to `nil` when the original value isn't available" do
      post = Ash.Changeset.for_create(Post, :create) |> Ash.create!()

      changeset =
        %Post{id: post.id}
        |> Ash.Changeset.for_update(:update, %{})
        |> Ash.Changeset.force_change_attribute(:title, nil)

      assert changeset.attributes == %{title: nil}
    end
  end

  describe "batch_change and change callback ordering" do
    test "changes are applied in the correct order on create when mixing batch_change and change callbacks" do
      assert {:ok,
              %PublishablePost{
                published: true,
                slug: "my-first-post",
                first_published_at: first_published_at
              }} =
               PublishablePost
               |> Ash.Changeset.for_create(:create, %{name: "My First Post", published: true})
               |> Ash.create()

      refute is_nil(first_published_at)
    end

    test "changes are applied in the correct order on update when mixing batch_change and change callbacks" do
      {:ok, resource} =
        PublishablePost
        |> Ash.Changeset.for_create(:create, %{name: "My First Post", published: false})
        |> Ash.create()

      assert {:ok,
              %PublishablePost{
                published: true,
                slug: "my-first-post",
                first_published_at: first_published_at
              }} =
               resource
               |> Ash.Changeset.for_update(:update, %{published: true})
               |> Ash.update()

      refute is_nil(first_published_at)
    end
  end

  describe "get_data/2" do
    test "it returns the value from the changeset data" do
      post =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "original"})
        |> Ash.create!()

      changeset = Ash.Changeset.for_update(post, :update, %{title: "updated"})
      assert Ash.Changeset.get_data(changeset, :title) == "original"
    end

    test "it raises when original data is not available" do
      changeset = %{
        Ash.Changeset.new(Post)
        | data: %Ash.Changeset.OriginalDataNotAvailable{}
      }

      assert_raise ArgumentError, ~r/Original data is not available/, fn ->
        # apply/3 hides the intentionally-invalid changeset from the type checker
        apply(Ash.Changeset, :get_data, [changeset, :title])
      end
    end
  end

  defmodule NoDistinctDataLayer do
    @moduledoc false
    use Spark.Dsl.Extension, sections: []
    @behaviour Ash.DataLayer

    @impl true
    def can?(_, :read), do: true
    def can?(_, :create), do: true
    def can?(_, :update), do: true
    def can?(_, :nested_expressions), do: true
    def can?(_, _), do: false

    @impl true
    def resource_to_query(_resource, _domain), do: %{}

    @impl true
    def run_query(_query, _resource), do: {:ok, []}
  end

  defmodule NoDistinctPost do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: NoDistinctDataLayer

    actions do
      defaults [:read, create: :*, update: :*]
    end

    attributes do
      uuid_primary_key :id
      attribute :title, :string, public?: true, allow_nil?: true
      attribute :contents, :string, public?: true, allow_nil?: true
      update_timestamp :updated_at, writable?: true, public?: true
    end
  end

  describe "atomic_default_condition/4" do
    test "returns ref(key) when :comparisons is empty" do
      changeset = Ash.Changeset.for_create(Post, :create, %{title: "hello"})
      expr = Ash.Changeset.atomic_default_condition(changeset, :updated_at, :new, comparisons: [])

      assert {:_ref, [], :updated_at} = expr
    end

    test "returns ref(key) when :fields is empty" do
      changeset = Ash.Changeset.for_create(Post, :create, %{title: "hello"})
      expr = Ash.Changeset.atomic_default_condition(changeset, :updated_at, :new, fields: [])

      assert {:_ref, [], :updated_at} = expr
    end

    test "restricts comparisons to :fields with literal values or UpsertConflict" do
      past = DateTime.add(DateTime.utc_now(), -60, :second)
      now = DateTime.utc_now()
      record = %NoDistinctPost{title: "same", contents: "changed", updated_at: past}

      changeset =
        Ash.Changeset.for_create(NoDistinctPost, :create, %{
          title: "same",
          contents: "new contents"
        })

      literal_expr =
        Ash.Changeset.atomic_default_condition(changeset, :updated_at, now, fields: [:title])

      assert {:ok, ^past} =
               Ash.Expr.eval(literal_expr, resource: NoDistinctPost, record: record)

      conflict_expr =
        Ash.Changeset.atomic_default_condition(changeset, :updated_at, now,
          fields: [:title],
          reference_changes_via_conflict?: true
        )

      assert inspect(conflict_expr) =~ "upsert_conflict(:title)"
      refute inspect(conflict_expr) =~ ":contents"
    end

    test "uses explicit :comparisons over changeset attributes" do
      past = DateTime.add(DateTime.utc_now(), -60, :second)
      now = DateTime.utc_now()
      record = %NoDistinctPost{title: "same", contents: "old", updated_at: past}

      changeset =
        Ash.Changeset.for_create(NoDistinctPost, :create, %{title: "same", contents: "new"})

      unchanged_expr =
        Ash.Changeset.atomic_default_condition(changeset, :updated_at, now,
          comparisons: [{:title, "same"}]
        )

      assert {:ok, ^past} =
               Ash.Expr.eval(unchanged_expr, resource: NoDistinctPost, record: record)

      changed_expr =
        Ash.Changeset.atomic_default_condition(changeset, :updated_at, now,
          comparisons: [{:title, "different"}]
        )

      assert {:ok, ^now} =
               Ash.Expr.eval(changed_expr, resource: NoDistinctPost, record: record)
    end

    test "detects nil <-> non-nil changes when data layer lacks is_distinct_from" do
      past = DateTime.add(DateTime.utc_now(), -60, :second)
      now = DateTime.utc_now()

      changeset_to_value =
        Ash.Changeset.for_create(NoDistinctPost, :create, %{title: "hello"})

      expr_to_value =
        Ash.Changeset.atomic_default_condition(changeset_to_value, :updated_at, now,
          fields: [:title]
        )

      assert {:ok, ^now} =
               Ash.Expr.eval(expr_to_value,
                 resource: NoDistinctPost,
                 record: %NoDistinctPost{title: nil, updated_at: past}
               )

      changeset_to_nil =
        Ash.Changeset.for_create(NoDistinctPost, :create, %{title: nil})

      expr_to_nil =
        Ash.Changeset.atomic_default_condition(changeset_to_nil, :updated_at, now,
          fields: [:title]
        )

      assert {:ok, ^now} =
               Ash.Expr.eval(expr_to_nil,
                 resource: NoDistinctPost,
                 record: %NoDistinctPost{title: "hello", updated_at: past}
               )

      assert {:ok, ^past} =
               Ash.Expr.eval(expr_to_nil,
                 resource: NoDistinctPost,
                 record: %NoDistinctPost{title: nil, updated_at: past}
               )
    end
  end
end
