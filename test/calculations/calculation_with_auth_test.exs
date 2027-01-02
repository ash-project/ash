# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Resource.CalculationWithAuthTest do
  @moduledoc false
  use ExUnit.Case, async: true

  require Ash.Query
  require Ash.Expr

  alias Ash.Test.Domain, as: Domain

  defmodule Name do
    use Ash.Resource.Calculation

    @impl true
    def load(_, _, _), do: [:first_name, :last_name, :show_last_name]

    @impl true
    def calculate(records, _, _) do
      {:ok,
       records
       |> Enum.map(fn
         %{
           first_name: first_name,
           show_last_name: true,
           last_name: last_name
         } ->
           "#{first_name} #{last_name}"

         %{
           first_name: first_name,
           show_last_name: false
         } ->
           first_name
       end)}
    end
  end

  defmodule SelfName do
    use Ash.Resource.Calculation

    @impl true
    def load(_, _, _), do: [self: [:first_name, :last_name, :show_last_name]]

    @impl true
    def calculate(records, _, _) do
      {:ok,
       records
       |> Enum.map(fn
         %{
           self: %{
             first_name: first_name,
             show_last_name: true,
             last_name: last_name
           }
         } ->
           "#{first_name} #{last_name}"

         %{
           self: %{
             first_name: first_name,
             show_last_name: false
           }
         } ->
           first_name
       end)}
    end
  end

  defmodule SelfSelfName do
    use Ash.Resource.Calculation

    @impl true
    def load(_, _, _), do: [self: [self: [:first_name, :last_name, :show_last_name]]]

    @impl true
    def calculate(records, _, _) do
      {:ok,
       records
       |> Enum.map(fn
         %{
           self: %{
             self: %{
               first_name: first_name,
               show_last_name: true,
               last_name: last_name
             }
           }
         } ->
           "#{first_name} #{last_name}"

         %{
           self: %{
             self: %{
               first_name: first_name,
               show_last_name: false
             }
           }
         } ->
           first_name
       end)}
    end
  end

  defmodule EmbeddedNotAllowed do
    use Ash.Resource.Calculation

    @impl true
    def load(_, _, _), do: [embedded: [:not_allowed]]

    @impl true
    def calculate(records, _, _) do
      Enum.map(records, fn record ->
        record.embedded && record.embedded.not_allowed
      end)
    end
  end

  defmodule Embedded do
    use Ash.Resource,
      data_layer: :embedded,
      authorizers: [Ash.Policy.Authorizer]

    resource do
      require_primary_key? false
    end

    attributes do
      attribute :allowed, :string, public?: true
      attribute :not_allowed, :string, public?: true
    end

    policies do
      policy always() do
        authorize_if always()
      end
    end

    field_policies do
      field_policy :allowed do
        authorize_if always()
      end

      field_policy :not_allowed do
        forbid_if always()
      end
    end
  end

  defmodule Resource do
    use Ash.Resource,
      domain: Domain,
      authorizers: [Ash.Policy.Authorizer],
      data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    attributes do
      uuid_primary_key :id

      attribute :first_name, :string
      attribute :last_name, :string

      attribute :show_last_name, :boolean, public?: true
      attribute :embedded, Embedded
    end

    code_interface do
      domain Domain

      define :create
      define :read
    end

    calculations do
      calculate :name, :string, Name, public?: true
      calculate :self_name, :string, SelfName, public?: true
      calculate :self_self_name, :string, SelfSelfName, public?: true
      calculate :embedded_not_allowed, :string, EmbeddedNotAllowed, public?: true
    end

    policies do
      policy always() do
        authorize_if always()
      end
    end

    field_policies do
      field_policy :show_last_name do
        forbid_if always()
      end

      field_policy [:name, :self_name, :self_self_name, :embedded_not_allowed] do
        authorize_if always()
      end
    end

    actions do
      defaults [:read, create: [:first_name, :last_name, :show_last_name, :embedded]]
    end

    relationships do
      has_one :self, __MODULE__ do
        source_attribute :id
        destination_attribute :id
      end
    end
  end

  test "can calculate even if calculate depends on forbidden field" do
    Resource.create!(%{first_name: "Homer", last_name: "Simpson", show_last_name: false})

    [%{name: "Homer", show_last_name: %Ash.ForbiddenField{}}] =
      Resource.read!(%{}, load: [:name, :show_last_name], authorize?: true)
  end

  test "can calculate even if calculate depends on forbidden field from a relationship" do
    Resource.create!(%{first_name: "Homer", last_name: "Simpson", show_last_name: false})

    [%{self_name: "Homer"}] =
      Resource.read!(%{}, load: [:self_name, self: [:show_last_name]], authorize?: true)
  end

  test "can calculate even if calculate depends on forbidden field from a relationsip, and the field will show as forbidden in the final data" do
    Resource.create!(%{first_name: "Homer", last_name: "Simpson", show_last_name: false})

    [%{self_name: "Homer", self: %{show_last_name: %Ash.ForbiddenField{}}}] =
      Resource.read!(%{}, load: [:self_name, self: [:show_last_name]], authorize?: true)
  end

  test "can calculate even if calculate depends on forbidden field from a relationsip two levels deep, and the field will show as forbidden in the final data" do
    Resource.create!(%{first_name: "Homer", last_name: "Simpson", show_last_name: false})

    [%{self_self_name: "Homer", self: %{self: %{show_last_name: %Ash.ForbiddenField{}}}}] =
      Resource.read!(%{},
        load: [:self_self_name, self: [self: [:show_last_name]]],
        authorize?: true
      )
  end

  test "can calculate even if calculate depends on forbidden field from an embedded attribute" do
    Resource.create!(%{
      first_name: "Homer",
      last_name: "Simpson",
      show_last_name: false,
      embedded: %{allowed: "shown", not_allowed: "hidden"}
    })

    [%{embedded_not_allowed: "hidden"}] =
      Resource.read!(%{}, load: [:embedded_not_allowed], authorize?: true)
  end

  test "can calculate even if calculate depends on forbidden field from an embedded field, and the field will show as forbidden in the final data" do
    Resource.create!(%{
      first_name: "Homer",
      last_name: "Simpson",
      show_last_name: false,
      embedded: %{allowed: "shown", not_allowed: "hidden"}
    })

    [%{embedded_not_allowed: "hidden", embedded: %{not_allowed: %Ash.ForbiddenField{}}}] =
      Resource.read!(%{}, load: [:embedded_not_allowed], authorize?: true)
  end

  defmodule Org do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    attributes do
      uuid_primary_key :id
      attribute :public, :boolean, public?: true
    end

    actions do
      default_accept :*
      defaults [:read, :create]
    end
  end

  defmodule GatedAuthor do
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
    end

    relationships do
      belongs_to :org, Org, public?: true
    end

    policies do
      policy action_type(:read) do
        authorize_if expr(org.public == true)
      end

      policy action_type(:create) do
        authorize_if always()
      end
    end

    actions do
      default_accept :*
      defaults [:read, :create]
    end
  end

  # A resource whose reads select less than the default attributes, unless they select others.
  defmodule Profile do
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
      attribute :bio, :string, public?: true
    end

    preparations do
      prepare build(select: [:id, :name])
    end

    actions do
      default_accept :*
      defaults [:read, :create]
    end
  end

  # A type that loads through and cannot merge loads: it has no `merge_load/4`.
  defmodule Tagged do
    @moduledoc false
    use Ash.Type

    @impl true
    def storage_type(_), do: :string

    @impl true
    def cast_input(value, _), do: {:ok, value}

    @impl true
    def cast_stored(value, _), do: {:ok, value}

    @impl true
    def dump_to_native(value, _), do: {:ok, value}

    @impl true
    def can_load?(_), do: true

    @impl true
    def load(values, load, _constraints, _context) do
      {:ok,
       Enum.map(values, fn value ->
         [value | _] = String.split(value, "+")
         "#{value}+#{Enum.join(load, ",")}"
       end)}
    end
  end

  # Reads the value at `path` on each record, having loaded `load`.
  defmodule ValueAt do
    @moduledoc false
    use Ash.Resource.Calculation

    @impl true
    def load(_query, opts, _context), do: opts[:load]

    @impl true
    def calculate(records, opts, _context) do
      path = Enum.map(opts[:path], &Access.key/1)

      {:ok,
       Enum.map(records, fn record ->
         case get_in(record, path) do
           %Ash.NotLoaded{} -> nil
           value -> value
         end
       end)}
    end
  end

  defmodule Address do
    @moduledoc false
    use Ash.Resource, data_layer: :embedded

    attributes do
      attribute :street, :string, public?: true
      attribute :tag, :union, public?: true, constraints: [types: [tag: [type: Tagged]]]
      attribute :plain_tag, Tagged, public?: true
    end

    calculations do
      calculate :formatted, :string, expr(street <> "!") do
        public? true
      end

      calculate :shout, :string, expr(street <> "!!") do
        public? true
      end

      calculate :tagged_street, Tagged, expr(street) do
        public? true
      end
    end
  end

  defmodule Home do
    @moduledoc false
    use Ash.Resource.Calculation

    @impl true
    def load(_query, _opts, _context), do: [:address]

    @impl true
    def calculate(authors, _opts, _context), do: {:ok, Enum.map(authors, & &1.address)}
  end

  defmodule HomeMap do
    @moduledoc false
    use Ash.Resource.Calculation

    @impl true
    def load(_query, _opts, _context), do: [:address]

    @impl true
    def calculate(authors, _opts, _context), do: {:ok, Enum.map(authors, &%{a: &1.address})}
  end

  defmodule Author do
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
      attribute :visible, :boolean, public?: true, default: true
      attribute :address, Address, public?: true
      attribute :tag, :union, public?: true, constraints: [types: [tag: [type: Tagged]]]
    end

    relationships do
      has_many :edited_posts, Ash.Test.Resource.CalculationWithAuthTest.Post,
        destination_attribute: :editor_id,
        public?: true

      has_many :edited_posts_with_named_author, Ash.Test.Resource.CalculationWithAuthTest.Post do
        destination_attribute :editor_id
        filter expr(not is_nil(author_name))
        public? true
      end

      has_many :edited_posts_with_named_author_through_calculation,
               Ash.Test.Resource.CalculationWithAuthTest.Post do
        destination_attribute :editor_id
        filter expr(author_name_or_none != "none")
        public? true
      end

      has_one :first_edited_post_sorted_by_author_name,
              Ash.Test.Resource.CalculationWithAuthTest.Post do
        destination_attribute :editor_id
        from_many? true
        sort author_name: :asc_nils_last
        public? true
      end
    end

    aggregates do
      list :edited_post_author_names, :edited_posts, :author_name do
        sort title: :asc
        include_nil? true
        public? true
      end

      count :count_of_edited_posts_with_named_author, :edited_posts_with_named_author do
        public? true
      end

      count :count_of_edited_posts_with_gated_author, :edited_posts do
        filter expr(not is_nil(gated_author_name))
        public? true
      end

      list :edited_post_trusted_author_names, :edited_posts, :trusted_author_name do
        sort title: :asc
        include_nil? true
        public? true
      end

      first :first_edited_byline, :edited_posts, :byline do
        public? true
      end
    end

    calculations do
      calculate :edited_a_post_by_g2,
                :boolean,
                expr(exists(edited_posts, gated_author_name == "g2")) do
        public? true
      end

      calculate :home, Address, Home do
        public? true
      end

      calculate :home_map, :map, HomeMap do
        public? true
        constraints fields: [a: [type: Address]]
      end

      calculate :home_struct, :struct, Home do
        public? true
        constraints instance_of: Address
      end

      # Two loads of different things through the same value, which the type inside cannot merge.
      for {name, load, path} <- [
            {:address_tag, [address: [tag: [tag: [:x]]]], [:address, :tag, :value]},
            {:address_other_tag, [address: [tag: [tag: [:y]]]], [:address, :tag, :value]},
            {:home_tag, [home: {%{}, [tag: [tag: [:x]]]}], [:home, :tag, :value]},
            {:home_other_tag, [home: {%{}, [tag: [tag: [:y]]]}], [:home, :tag, :value]},
            {:home_struct_tag, [home_struct: {%{}, [tag: [tag: [:x]]]}],
             [:home_struct, :tag, :value]},
            {:home_struct_other_tag, [home_struct: {%{}, [tag: [tag: [:y]]]}],
             [:home_struct, :tag, :value]},
            # One load through a value to a field whose type cannot merge loads.
            {:home_struct_tagged_street, [home_struct: {%{}, [tagged_street: {%{}, [:x]}]}],
             [:home_struct, :tagged_street]},
            {:home_plain_tag, [home: {%{}, [plain_tag: [:x]]}], [:home, :plain_tag]}
          ] do
        calculate name, :string, {ValueAt, load: load, path: path} do
          public? true
        end
      end

      for {name, load} <- [
            home_street: [a: [:formatted]],
            other_home_street: [a: [:formatted]],
            home_street_keyword: [a: [formatted: %{}]],
            home_street_and_shout: [a: [:formatted, :shout]],
            home_shout_and_street: [a: [:shout, :formatted]],
            home_address: [a: []]
          ] do
        calculate name,
                  :string,
                  fn authors, _ ->
                    Enum.map(authors, &(&1.home_map.a && &1.home_map.a.street))
                  end do
          public? true
          load home_map: {%{}, load}
        end
      end
    end

    policies do
      policy action_type(:read) do
        authorize_if expr(visible == true)
      end

      policy action_type(:create) do
        authorize_if always()
      end
    end

    actions do
      default_accept :*
      defaults [:read, :create]

      read :read_names do
        prepare build(select: [:id, :name])
      end
    end
  end

  defmodule Comment do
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
      attribute :body, :string, public?: true
      attribute :visible, :boolean, public?: true, default: true
    end

    relationships do
      belongs_to :post, Ash.Test.Resource.CalculationWithAuthTest.Post, public?: true
    end

    policies do
      policy action_type(:read) do
        authorize_if expr(visible == true)
      end

      policy action_type(:create) do
        authorize_if always()
      end
    end

    actions do
      default_accept :*
      defaults [:read, :create]
    end
  end

  defmodule SecretAuthor do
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
      attribute :secret, :string, public?: true
      attribute :show_secret, :boolean, public?: true, default: false
      attribute :never_shown, :string, public?: true
    end

    policies do
      policy always() do
        authorize_if always()
      end
    end

    field_policies do
      field_policy :secret do
        authorize_if expr(show_secret == true)
      end

      field_policy :never_shown do
        forbid_if always()
      end

      field_policy :* do
        authorize_if always()
      end
    end

    actions do
      default_accept :*
      defaults [:read, :create]
    end
  end

  defmodule AuthorName do
    @moduledoc false
    use Ash.Resource.Calculation

    @impl true
    def load(_query, _opts, _context), do: [author: [:name]]

    @impl true
    def calculate(records, _opts, _context) do
      {:ok, Enum.map(records, &(&1.author && &1.author.name))}
    end
  end

  defmodule Byline do
    @moduledoc false
    use Ash.Resource, data_layer: :embedded

    relationships do
      belongs_to :author, Author, public?: true, attribute_writable?: true, domain: Domain
    end
  end

  defmodule BylineAuthorName do
    @moduledoc false
    use Ash.Resource.Calculation

    @impl true
    def load(_query, _opts, _context), do: [byline: [author: [:name]]]

    @impl true
    def calculate(records, _opts, _context) do
      {:ok, Enum.map(records, &(&1.byline && &1.byline.author && &1.byline.author.name))}
    end
  end

  defmodule CurrentBylineAuthorName do
    @moduledoc false
    use Ash.Resource.Calculation

    @impl true
    def load(_query, _opts, _context), do: [current_byline: {%{}, [author: [:name]]}]

    @impl true
    def calculate(records, _opts, _context) do
      {:ok,
       Enum.map(records, fn record ->
         byline = record.current_byline
         byline && byline.author && byline.author.name
       end)}
    end
  end

  defmodule SecretOf do
    @moduledoc false
    use Ash.Resource.Calculation

    @impl true
    def load(_query, opts, _context), do: [secret_author: [opts[:field]]]

    @impl true
    def calculate(records, opts, _context) do
      {:ok,
       Enum.map(records, fn record ->
         case record.secret_author && Map.fetch!(record.secret_author, opts[:field]) do
           %Ash.ForbiddenField{} -> "forbidden"
           value -> value
         end
       end)}
    end
  end

  defmodule CommentBodies do
    @moduledoc false
    use Ash.Resource.Calculation

    @impl true
    def load(_query, _opts, _context), do: [comments: [:body]]

    @impl true
    def calculate(records, _opts, _context) do
      {:ok, Enum.map(records, &(&1.comments |> Enum.map(fn c -> c.body end) |> Enum.sort()))}
    end
  end

  defmodule Post do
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
      attribute :title, :string, public?: true
      attribute :byline, Byline, public?: true
    end

    relationships do
      belongs_to :author, Author, public?: true
      belongs_to :editor, Author, public?: true
      belongs_to :secret_author, SecretAuthor, public?: true
      belongs_to :profile, Profile, public?: true

      belongs_to :author_by_name, Author do
        public? true
        source_attribute :author_id
        define_attribute? false
        read_action :read_names
      end

      belongs_to :gated_author, GatedAuthor, public?: true
      has_many :comments, Comment, public?: true
    end

    calculations do
      calculate :author_name, :string, expr(author.name) do
        public? true
        authorize? true
      end

      calculate :trusted_author_name, :string, expr(author.name) do
        public? true
      end

      calculate :gated_author_name, :string, expr(gated_author.name) do
        public? true
        authorize? true
      end

      calculate :author_name_or_none,
                :string,
                expr(if(is_nil(author_name), "none", author_name)) do
        public? true
      end

      calculate :has_comments, :boolean, expr(exists(comments, true)) do
        public? true
        authorize? true
      end

      calculate :trusted_has_comments, :boolean, expr(exists(comments, true)) do
        public? true
      end

      calculate :loaded_author_name, :string, AuthorName do
        public? true
        authorize? true
      end

      calculate :has_unrelated_comments,
                :boolean,
                expr(
                  exists(Ash.Test.Resource.CalculationWithAuthTest.Comment, post_id == parent(id))
                ) do
        public? true
        authorize? true
      end

      calculate :has_comment_posts, :boolean, expr(exists(comments.post, true)) do
        public? true
        authorize? true
      end

      calculate :trusted_has_comment_posts, :boolean, expr(exists(comments.post, true)) do
        public? true
      end

      calculate :has_comment_on_self, :boolean, expr(exists(comments.post, id == parent(id))) do
        public? true
        authorize? true
      end

      calculate :secret, :string, expr(secret_author.secret) do
        public? true
        authorize? true
      end

      calculate :trusted_loaded_author_name, :string, AuthorName do
        public? true
      end

      calculate :byline_author_name, :string, BylineAuthorName do
        public? true
        authorize? true
      end

      calculate :other_byline_author_name, :string, BylineAuthorName do
        public? true
        authorize? true
      end

      calculate :current_byline, Byline, expr(byline) do
        public? true
      end

      calculate :current_byline_author_name, :string, CurrentBylineAuthorName do
        public? true
        authorize? true
      end

      calculate :other_current_byline_author_name, :string, CurrentBylineAuthorName do
        public? true
        authorize? true
      end

      calculate :loaded_secret, :string, {SecretOf, field: :secret} do
        public? true
        authorize? true
      end

      calculate :loaded_never_shown, :string, {SecretOf, field: :never_shown} do
        public? true
        authorize? true
      end

      calculate :loaded_profile_bio,
                :string,
                {ValueAt, load: [profile: [:bio]], path: [:profile, :bio]} do
        public? true
        authorize? true
      end

      calculate :loaded_author_by_name_visible,
                :boolean,
                {ValueAt, load: [author_by_name: [:visible]], path: [:author_by_name, :visible]} do
        public? true
        authorize? true
      end

      calculate :loaded_comment_bodies, {:array, :string}, CommentBodies do
        public? true
        authorize? true
      end

      calculate :loaded_author_byline,
                :string,
                fn posts, _ ->
                  Enum.map(posts, &(&1.loaded_author_name && "by #{&1.loaded_author_name}"))
                end do
        public? true
        load [:loaded_author_name]
      end

      calculate :loaded_author_street,
                :string,
                fn posts, _ ->
                  Enum.map(posts, &(&1.author && &1.author.address.formatted))
                end do
        public? true
        authorize? true
        load author: [address: [:formatted]]
      end

      calculate :loaded_author_home_street,
                :string,
                fn posts, _ ->
                  Enum.map(posts, &(&1.author && &1.author.home.formatted))
                end do
        public? true
        authorize? true
        load author: [home: {%{}, [:formatted]}]
      end

      for {name, load} <- [loaded_author_address_tag: :x, loaded_author_address_other_tag: :y] do
        calculate name,
                  :string,
                  {ValueAt,
                   load: [author: [address: [tag: [tag: [load]]]]],
                   path: [:author, :address, :tag, :value]} do
          public? true
          authorize? true
        end
      end

      calculate :loaded_author_home_tag,
                :string,
                {ValueAt,
                 load: [author: [home: {%{}, [tag: [tag: [:x]]]}]],
                 path: [:author, :home, :tag, :value]} do
        public? true
        authorize? true
      end

      calculate :loaded_author_first_edited_byline_author_name,
                :string,
                {ValueAt,
                 load: [author: [first_edited_byline: [author: [:name]]]],
                 path: [:author, :first_edited_byline, :author, :name]} do
        public? true
        authorize? true
      end

      for name <- [:loaded_author_home, :second_loaded_author_home, :third_loaded_author_home] do
        calculate name,
                  :string,
                  fn posts, _ -> Enum.map(posts, &(&1.author && &1.author.home.street)) end do
          public? true
          authorize? true
          load author: [:home]
        end
      end

      for {name, load} <- [loaded_author_tag: :x, loaded_author_other_tag: :y] do
        calculate name,
                  :string,
                  fn posts, _ ->
                    Enum.map(posts, &(&1.author && &1.author.tag && &1.author.tag.value))
                  end do
          public? true
          authorize? true
          load author: [tag: [tag: [load]]]
        end
      end

      calculate :loaded_author_edited_post_count,
                :integer,
                fn posts, _ ->
                  Enum.map(
                    posts,
                    &(&1.author && &1.author.count_of_edited_posts_with_named_author)
                  )
                end do
        public? true
        authorize? true
        load author: [:count_of_edited_posts_with_named_author]
      end

      calculate :loaded_author_edited_post_titles,
                {:array, :string},
                fn posts, _ ->
                  Enum.map(
                    posts,
                    &(&1.author &&
                        &1.author.edited_posts |> Enum.map(fn p -> p.title end) |> Enum.sort())
                  )
                end do
        public? true
        authorize? true
        load author: [edited_posts: [:title]]
      end
    end

    policies do
      policy always() do
        authorize_if always()
      end
    end

    field_policies do
      field_policy :* do
        authorize_if always()
      end
    end

    actions do
      default_accept :*
      defaults [:read, :create]
    end
  end

  # Loads `opts[:load]`, and returns what is at `opts[:path]` in each record.
  defmodule LoadedValue do
    @moduledoc false
    use Ash.Resource.Calculation

    @impl true
    def load(_query, opts, _context), do: opts[:load]

    @impl true
    def calculate(records, opts, _context) do
      {:ok, Enum.map(records, &dig(&1, opts[:path]))}
    end

    defp dig(value, []), do: value
    defp dig(nil, _path), do: nil

    defp dig(values, path) when is_list(values),
      do: values |> Enum.map(&dig(&1, path)) |> Enum.sort()

    defp dig(value, [key | rest]), do: value |> Map.get(key) |> dig(rest)
  end

  defmodule Note do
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
      attribute :body, :string, public?: true
      attribute :visible, :boolean, public?: true, default: true
      attribute :shelf_id, :uuid, public?: true
    end

    policies do
      policy action_type(:read) do
        authorize_if expr(visible == true)
      end

      policy action_type(:create) do
        authorize_if always()
      end
    end

    actions do
      default_accept :*
      defaults [:read, :create]
    end
  end

  defmodule Pin do
    @moduledoc false
    use Ash.Resource, data_layer: :embedded

    relationships do
      belongs_to :note, Note, public?: true, attribute_writable?: true, domain: Domain
    end
  end

  # Has no authorizer.
  defmodule Shelf do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    attributes do
      uuid_primary_key :id
      attribute :library_id, :uuid, public?: true
      attribute :outer_shelf_id, :uuid, public?: true
      attribute :pin, Pin, public?: true
      attribute :secret_embed, Embedded, public?: true
    end

    relationships do
      has_many :notes, Note, destination_attribute: :shelf_id, public?: true

      has_one :first_note, Note do
        destination_attribute :shelf_id
        from_many? true
        sort body: :asc
        public? true
      end

      has_one :inner_shelf, __MODULE__, destination_attribute: :outer_shelf_id, public?: true
    end

    aggregates do
      count :note_count, :notes, public?: true
    end

    calculations do
      calculate :note_count_in_expression, :integer, expr(count(notes)), public?: true

      calculate :has_hidden_note, :boolean, expr(exists(notes, body == "hidden")) do
        public? true
        authorize? true
      end

      calculate :first_note_body, :string, expr(first_note.body) do
        public? true
        authorize? true
      end

      calculate :note_bodies,
                {:array, :string},
                {LoadedValue, load: [notes: [:body]], path: [:notes, :body]} do
        public? true
        authorize? true
      end
    end

    actions do
      default_accept :*
      defaults [:read, :create]

      read :with_note_count do
        prepare build(load: [:note_count])
      end
    end
  end

  # The same as `Shelf`, with an authorizer that allows everything.
  defmodule GuardedShelf do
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
      attribute :library_id, :uuid, public?: true
    end

    relationships do
      has_many :notes, Note, destination_attribute: :shelf_id, public?: true
    end

    aggregates do
      count :note_count, :notes, public?: true
    end

    policies do
      policy always() do
        authorize_if always()
      end
    end

    actions do
      default_accept :*
      defaults [:read, :create]
    end
  end

  # Has no authorizer.
  defmodule Tag do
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
    end

    actions do
      default_accept :*
      defaults [:read, :create]
    end
  end

  defmodule Tagging do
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
      attribute :library_id, :uuid, public?: true
      attribute :tag_id, :uuid, public?: true
      attribute :visible, :boolean, public?: true, default: true
    end

    relationships do
      belongs_to :tag, Tag do
        define_attribute? false
        source_attribute :tag_id
        public? true
      end
    end

    policies do
      policy action_type(:read) do
        authorize_if expr(visible == true)
      end

      policy action_type(:create) do
        authorize_if always()
      end
    end

    actions do
      default_accept :*
      defaults [:read, :create]
    end
  end

  defmodule HasShelfWithTwoNotes do
    @moduledoc false
    use Ash.Resource.Calculation

    @impl true
    def load(_query, _opts, _context) do
      [shelf: Shelf |> Ash.Query.filter(note_count == 2)]
    end

    @impl true
    def calculate(records, _opts, _context) do
      {:ok, Enum.map(records, &(!is_nil(&1.shelf)))}
    end
  end

  defmodule Library do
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
    end

    relationships do
      has_one :shelf, Shelf, destination_attribute: :library_id, public?: true

      has_one :shelf_with_two_notes, Shelf do
        destination_attribute :library_id
        filter expr(note_count == 2)
        public? true
      end

      has_many :shelf_list, Shelf, destination_attribute: :library_id, public?: true

      has_many :inner_shelves_counted, Shelf do
        through [:shelf_list, :inner_shelf]
        read_action :with_note_count
        public? true
      end

      has_one :guarded_shelf, GuardedShelf, destination_attribute: :library_id, public?: true

      has_one :shelf_with_note_count, Shelf do
        destination_attribute :library_id
        read_action :with_note_count
        public? true
      end

      many_to_many :tags, Tag do
        through Tagging
        source_attribute_on_join_resource :library_id
        destination_attribute_on_join_resource :tag_id
        public? true
      end

      has_many :taggings, Tagging, destination_attribute: :library_id, public?: true

      has_many :tags_through_taggings, Tag do
        through [:taggings, :tag]
        public? true
      end
    end

    calculations do
      calculate :shelf_note_count,
                :integer,
                {LoadedValue, load: [shelf: [:note_count]], path: [:shelf, :note_count]} do
        authorize? true
      end

      calculate :guarded_shelf_note_count,
                :integer,
                {LoadedValue,
                 load: [guarded_shelf: [:note_count]], path: [:guarded_shelf, :note_count]} do
        authorize? true
      end

      calculate :trusted_shelf_note_count,
                :integer,
                {LoadedValue, load: [shelf: [:note_count]], path: [:shelf, :note_count]}

      calculate :inner_shelf_note_count,
                :integer,
                {LoadedValue,
                 load: [shelf: [inner_shelf: [:note_count]]],
                 path: [:shelf, :inner_shelf, :note_count]} do
        authorize? true
      end

      calculate :shelf_note_count_in_expression,
                :integer,
                {LoadedValue,
                 load: [shelf: [:note_count_in_expression]],
                 path: [:shelf, :note_count_in_expression]} do
        authorize? true
      end

      calculate :shelf_has_hidden_note,
                :boolean,
                {LoadedValue, load: [shelf: [:has_hidden_note]], path: [:shelf, :has_hidden_note]} do
        authorize? true
      end

      calculate :shelf_first_note_body,
                :string,
                {LoadedValue, load: [shelf: [:first_note_body]], path: [:shelf, :first_note_body]} do
        authorize? true
      end

      calculate :shelf_note_bodies,
                {:array, :string},
                {LoadedValue, load: [shelf: [:note_bodies]], path: [:shelf, :note_bodies]} do
        authorize? true
      end

      calculate :shelf_pin_body,
                :string,
                {LoadedValue,
                 load: [shelf: [pin: [note: [:body]]]], path: [:shelf, :pin, :note, :body]} do
        authorize? true
      end

      calculate :prepared_shelf_note_count,
                :integer,
                {LoadedValue,
                 load: [:shelf_with_note_count], path: [:shelf_with_note_count, :note_count]} do
        authorize? true
      end

      calculate :tag_names,
                {:array, :string},
                {LoadedValue, load: [tags: [:name]], path: [:tags, :name]} do
        authorize? true
      end

      calculate :tag_names_through_taggings,
                {:array, :string},
                {LoadedValue,
                 load: [tags_through_taggings: [:name]], path: [:tags_through_taggings, :name]} do
        authorize? true
      end

      calculate :filtered_shelf_id,
                :uuid,
                {LoadedValue,
                 load: [shelf_with_two_notes: [:id]], path: [:shelf_with_two_notes, :id]} do
        authorize? true
      end

      calculate :shelf_secret_embed,
                :term,
                {LoadedValue, load: [shelf: [:secret_embed]], path: [:shelf, :secret_embed]} do
        authorize? true
      end

      calculate :inner_shelf_note_counts_through,
                {:array, :integer},
                {LoadedValue,
                 load: [:inner_shelves_counted], path: [:inner_shelves_counted, :note_count]} do
        authorize? true
      end

      calculate :has_shelf_with_two_notes, :boolean, HasShelfWithTwoNotes do
        authorize? true
      end
    end

    policies do
      policy always() do
        authorize_if always()
      end
    end

    actions do
      default_accept :*
      defaults [:read, :create]
    end
  end

  defp create_library(_) do
    library = Ash.create!(Library, %{}, authorize?: false)
    pinned_note = Ash.create!(Note, %{body: "pinned", visible: false}, authorize?: false)

    shelf =
      Ash.create!(
        Shelf,
        %{
          library_id: library.id,
          pin: %{note_id: pinned_note.id},
          secret_embed: %{allowed: "shown", not_allowed: "hidden"}
        },
        authorize?: false
      )

    inner_shelf = Ash.create!(Shelf, %{outer_shelf_id: shelf.id}, authorize?: false)
    guarded_shelf = Ash.create!(GuardedShelf, %{library_id: library.id}, authorize?: false)

    for shelf_id <- [shelf.id, inner_shelf.id, guarded_shelf.id],
        {body, visible} <- [{"hidden", false}, {"shown", true}] do
      Ash.create!(Note, %{shelf_id: shelf_id, body: body, visible: visible}, authorize?: false)
    end

    for {name, visible} <- [{"hidden", false}, {"shown", true}] do
      tag = Ash.create!(Tag, %{name: name}, authorize?: false)

      Ash.create!(Tagging, %{library_id: library.id, tag_id: tag.id, visible: visible},
        authorize?: false
      )
    end

    :ok
  end

  defp create_posts(_) do
    hidden_a = Ash.create!(Author, %{name: "a", visible: false}, authorize?: false)
    visible_b = Ash.create!(Author, %{name: "b", visible: true}, authorize?: false)
    hidden_c = Ash.create!(Author, %{name: "c", visible: false}, authorize?: false)

    secret_a = Ash.create!(SecretAuthor, %{secret: "a", show_secret: false}, authorize?: false)
    secret_b = Ash.create!(SecretAuthor, %{secret: "b", show_secret: true}, authorize?: false)
    secret_c = Ash.create!(SecretAuthor, %{secret: "c", show_secret: false}, authorize?: false)

    public_org = Ash.create!(Org, %{public: true}, authorize?: false)
    private_org = Ash.create!(Org, %{public: false}, authorize?: false)
    g1 = Ash.create!(GatedAuthor, %{name: "g1", org_id: public_org.id}, authorize?: false)
    g2 = Ash.create!(GatedAuthor, %{name: "g2", org_id: private_org.id}, authorize?: false)

    post_1 =
      Ash.create!(
        Post,
        %{
          title: "1",
          byline: %{author_id: hidden_c.id},
          gated_author_id: g1.id,
          author_id: hidden_c.id,
          editor_id: visible_b.id,
          secret_author_id: secret_c.id
        },
        authorize?: false
      )

    post_2 =
      Ash.create!(
        Post,
        %{
          title: "2",
          byline: %{author_id: visible_b.id},
          gated_author_id: g2.id,
          author_id: visible_b.id,
          editor_id: visible_b.id,
          secret_author_id: secret_b.id
        },
        authorize?: false
      )

    post_3 =
      Ash.create!(
        Post,
        %{
          title: "3",
          byline: %{author_id: hidden_a.id},
          author_id: hidden_a.id,
          editor_id: visible_b.id,
          secret_author_id: secret_a.id
        },
        authorize?: false
      )

    Ash.create!(Comment, %{body: "hidden", visible: false, post_id: post_1.id}, authorize?: false)

    Ash.create!(Comment, %{body: "shown", visible: true, post_id: post_2.id}, authorize?: false)

    %{post_1: post_1, post_2: post_2, post_3: post_3}
  end

  defp titles(posts), do: Enum.map(posts, & &1.title)

  # Every key under which a read keeps what it loaded for a calculation, anywhere in a term.
  defp dependency_keys(%_{} = struct), do: struct |> Map.from_struct() |> dependency_keys()

  defp dependency_keys(map) when is_map(map) do
    Enum.flat_map(map, fn
      {{:__calc_dep__, _} = key, _value} -> [key]
      {_key, value} -> dependency_keys(value)
    end)
  end

  defp dependency_keys(list) when is_list(list), do: Enum.flat_map(list, &dependency_keys/1)
  defp dependency_keys(_), do: []

  defp post_with_addressed_author do
    author =
      Ash.create!(
        Author,
        %{name: "d", address: %{street: "x", tag: "t", plain_tag: "p"}, tag: "t"},
        authorize?: false
      )

    Ash.create!(
      Post,
      %{title: "4", author_id: author.id, editor_id: author.id, byline: %{author_id: author.id}},
      authorize?: false
    )
  end

  defp post_with_hidden_byline_author do
    hidden = Ash.create!(Author, %{name: "h", visible: false}, authorize?: false)
    editor = Ash.create!(Author, %{name: "e"}, authorize?: false)

    Ash.create!(
      Post,
      %{title: "5", author_id: editor.id, editor_id: editor.id, byline: %{author_id: hidden.id}},
      authorize?: false
    )
  end

  # How many reads of `resource` the traced action ran, its loads included.
  defp reads_of(resource) do
    name = "domain:#{Ash.Resource.Info.short_name(resource)}.read"

    Ash.Tracer.Simple.gather_spans()
    |> spans()
    |> Enum.count(&(&1.type == :action and &1.name == name))
  end

  defp spans(spans), do: Enum.flat_map(spans, &[&1 | spans(&1.spans)])

  describe "sort_input on a related field" do
    setup :create_posts

    test "does not order by related records the actor cannot read" do
      # Without authorization, hidden authors "a" and "c" would order post 3 before post 1.
      assert ["2", "1", "3"] =
               Post
               |> Ash.Query.sort_input("author.name,title")
               |> Ash.read!(authorize?: true)
               |> titles()

      assert ["1", "3", "2"] =
               Post
               |> Ash.Query.sort_input("-author.name,title")
               |> Ash.read!(authorize?: true)
               |> titles()
    end

    test "does not order by related fields hidden by field policies" do
      assert ["2", "1", "3"] =
               Post
               |> Ash.Query.sort_input("secret_author.secret,title")
               |> Ash.read!(authorize?: true)
               |> titles()
    end

    test "rejects sorting through to-many relationships" do
      assert %Ash.Query{
               errors: [%Ash.Error.Query.UnsortableField{field: :comments, reason: :to_many}]
             } = Ash.Query.sort_input(Post, "comments.body")

      assert %Ash.Query{
               errors: [%Ash.Error.Query.UnsortableField{field: :comments, reason: :to_many}]
             } = Ash.Query.sort(Post, "comments.body")
    end

    test "still sorts on related data when not authorizing" do
      assert ["3", "2", "1"] =
               Post
               |> Ash.Query.sort_input("author.name")
               |> Ash.read!(authorize?: false)
               |> titles()
    end
  end

  describe "calculations with authorize? true" do
    setup :create_posts

    test "related references resolve to nil when the related record is not readable" do
      assert [nil, "b", nil] =
               Post
               |> Ash.Query.sort(:title)
               |> Ash.Query.load(:author_name)
               |> Ash.read!(authorize?: true)
               |> Enum.map(& &1.author_name)
    end

    test "calculations without authorize? are unchanged" do
      assert ["c", "b", "a"] =
               Post
               |> Ash.Query.sort(:title)
               |> Ash.Query.load(:trusted_author_name)
               |> Ash.read!(authorize?: true)
               |> Enum.map(& &1.trusted_author_name)
    end

    test "related references are not authorized when the query is not authorized" do
      assert ["c", "b", "a"] =
               Post
               |> Ash.Query.sort(:title)
               |> Ash.Query.load(:author_name)
               |> Ash.read!(authorize?: false)
               |> Enum.map(& &1.author_name)
    end

    test "sorting on the calculation uses the authorized value" do
      assert ["2", "1", "3"] =
               Post
               |> Ash.Query.sort(author_name: :asc, title: :asc)
               |> Ash.read!(authorize?: true)
               |> titles()
    end

    test "filtering on the calculation uses the authorized value" do
      assert [] =
               Post
               |> Ash.Query.filter(author_name == "a")
               |> Ash.read!(authorize?: true)

      assert ["1", "3"] =
               Post
               |> Ash.Query.filter(is_nil(author_name))
               |> Ash.Query.sort(:title)
               |> Ash.read!(authorize?: true)
               |> titles()
    end

    test "exists only sees readable related records" do
      assert [false, true, false] =
               Post
               |> Ash.Query.sort(:title)
               |> Ash.Query.load(:has_comments)
               |> Ash.read!(authorize?: true)
               |> Enum.map(& &1.has_comments)

      assert [true, true, false] =
               Post
               |> Ash.Query.sort(:title)
               |> Ash.Query.load(:trusted_has_comments)
               |> Ash.read!(authorize?: true)
               |> Enum.map(& &1.trusted_has_comments)
    end

    test "unrelated exists only sees readable records" do
      assert [false, true, false] =
               Post
               |> Ash.Query.sort(:title)
               |> Ash.Query.load(:has_unrelated_comments)
               |> Ash.read!(authorize?: true)
               |> Enum.map(& &1.has_unrelated_comments)
    end

    test "exists through multiple relationships only sees readable records" do
      assert [false, true, false] =
               Post
               |> Ash.Query.sort(:title)
               |> Ash.Query.load(:has_comment_posts)
               |> Ash.read!(authorize?: true)
               |> Enum.map(& &1.has_comment_posts)

      assert [true, true, false] =
               Post
               |> Ash.Query.sort(:title)
               |> Ash.Query.load(:trusted_has_comment_posts)
               |> Ash.read!(authorize?: true)
               |> Enum.map(& &1.trusted_has_comment_posts)

      assert [false, true, false] =
               Post
               |> Ash.Query.sort(:title)
               |> Ash.Query.load(:has_comment_on_self)
               |> Ash.read!(authorize?: true)
               |> Enum.map(& &1.has_comment_on_self)
    end

    test "fields hidden by field policies resolve to nil" do
      assert [nil, "b", nil] =
               Post
               |> Ash.Query.sort(:title)
               |> Ash.Query.load(:secret)
               |> Ash.read!(authorize?: true)
               |> Enum.map(& &1.secret)
    end

    test "filtering on exists only sees readable related records" do
      assert ["2"] =
               Post
               |> Ash.Query.filter(has_comments)
               |> Ash.read!(authorize?: true)
               |> titles()
    end
  end

  describe "aggregates over calculations with authorize? true" do
    setup :create_posts

    test "use the authorized value" do
      assert [%{edited_post_author_names: [nil, "b", nil]}] =
               Author
               |> Ash.Query.load(:edited_post_author_names)
               |> Ash.read!(authorize?: true)

      assert [%{edited_post_trusted_author_names: ["c", "b", "a"]}] =
               Author
               |> Ash.Query.load(:edited_post_trusted_author_names)
               |> Ash.read!(authorize?: true)
    end
  end

  describe "relationship definitions" do
    setup :create_posts

    test "run calculations in their filters unauthorized" do
      assert [%{edited_posts_with_named_author: posts}] =
               Author
               |> Ash.Query.load(:edited_posts_with_named_author)
               |> Ash.read!(authorize?: true)

      assert ["1", "2", "3"] = posts |> Enum.map(& &1.title) |> Enum.sort()

      assert [%{count_of_edited_posts_with_named_author: 3}] =
               Author
               |> Ash.Query.load(:count_of_edited_posts_with_named_author)
               |> Ash.read!(authorize?: true)
    end

    test "run calculations used by calculations in their filters unauthorized" do
      assert [%{edited_posts_with_named_author_through_calculation: posts}] =
               Author
               |> Ash.Query.load(:edited_posts_with_named_author_through_calculation)
               |> Ash.read!(authorize?: true)

      assert ["1", "2", "3"] = posts |> Enum.map(& &1.title) |> Enum.sort()
    end

    test "run calculations in their sorts unauthorized" do
      assert [%{first_edited_post_sorted_by_author_name: %{title: "3"}}] =
               Author
               |> Ash.Query.load(:first_edited_post_sorted_by_author_name)
               |> Ash.read!(authorize?: true)
    end
  end

  describe "calculations with authorize? true that load related data" do
    setup :create_posts

    test "relationships they load are authorized" do
      assert [nil, "b", nil] =
               Post
               |> Ash.Query.sort(:title)
               |> Ash.Query.load(:loaded_author_name)
               |> Ash.read!(authorize?: true)
               |> Enum.map(& &1.loaded_author_name)
    end

    test "authorized and unauthorized loads of the same relationship are kept apart" do
      posts =
        Post
        |> Ash.Query.sort(:title)
        |> Ash.Query.load([:loaded_author_name, :trusted_loaded_author_name])
        |> Ash.read!(authorize?: true)

      assert [nil, "b", nil] = Enum.map(posts, & &1.loaded_author_name)
      assert ["c", "b", "a"] = Enum.map(posts, & &1.trusted_loaded_author_name)
    end

    test "authorized loads share the query's own load of the relationship" do
      posts =
        Post
        |> Ash.Query.sort(:title)
        |> Ash.Query.load([:loaded_author_name, :author])
        |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

      assert [nil, "b", nil] = Enum.map(posts, & &1.loaded_author_name)
      assert [nil, "b", nil] = Enum.map(posts, &(&1.author && &1.author.name))
      assert reads_of(Author) == 1
    end

    test "authorized loads share the query's own load when loaded through another calculation" do
      posts =
        Post
        |> Ash.Query.sort(:title)
        |> Ash.Query.load([:loaded_author_byline, :author])
        |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

      assert [nil, "by b", nil] = Enum.map(posts, & &1.loaded_author_byline)
      assert [nil, "b", nil] = Enum.map(posts, &(&1.author && &1.author.name))
      assert reads_of(Author) == 1
    end

    test "unauthorized loads keep their own read beside the query's own load" do
      posts =
        Post
        |> Ash.Query.sort(:title)
        |> Ash.Query.load([:trusted_loaded_author_name, :author])
        |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

      assert ["c", "b", "a"] = Enum.map(posts, & &1.trusted_loaded_author_name)
      assert [nil, "b", nil] = Enum.map(posts, &(&1.author && &1.author.name))
      assert reads_of(Author) == 2
    end

    test "authorized loads do not share a limited load of the relationship", %{post_2: post_2} do
      Ash.create!(Comment, %{body: "also shown", visible: true, post_id: post_2.id},
        authorize?: false
      )

      posts =
        Post
        |> Ash.Query.sort(:title)
        |> Ash.Query.load([:loaded_comment_bodies, comments: Ash.Query.limit(Comment, 1)])
        |> Ash.read!(authorize?: true)

      assert [[], ["also shown", "shown"], []] = Enum.map(posts, & &1.loaded_comment_bodies)
      assert [0, 1, 0] = Enum.map(posts, &length(&1.comments))
    end

    test "authorized loads do not share a load whose hooks change its records", %{
      post_2: post_2
    } do
      Ash.create!(Comment, %{body: "also shown", visible: true, post_id: post_2.id},
        authorize?: false
      )

      first_only =
        Ash.Query.after_action(Comment, fn _query, comments -> {:ok, Enum.take(comments, 1)} end)

      posts =
        Post
        |> Ash.Query.sort(:title)
        |> Ash.Query.load([:loaded_comment_bodies, comments: first_only])
        |> Ash.read!(authorize?: true)

      assert [[], ["also shown", "shown"], []] = Enum.map(posts, & &1.loaded_comment_bodies)
      assert [0, 1, 0] = Enum.map(posts, &length(&1.comments))
    end

    test "authorized loads do not share a relationship the records already have, loaded lazily" do
      posts =
        Post
        |> Ash.Query.sort(:title)
        |> Ash.Query.load(:author)
        |> Ash.read!(authorize?: false)
        |> Ash.load!([:loaded_author_name, :author], lazy?: true, authorize?: true)

      assert [nil, "b", nil] = Enum.map(posts, & &1.loaded_author_name)
    end

    test "authorized loads do not share a relationship the records already have, reusing values" do
      posts =
        Post
        |> Ash.Query.sort(:title)
        |> Ash.Query.load(author: [:count_of_edited_posts_with_named_author])
        |> Ash.read!(authorize?: false)
        |> Ash.load!([:loaded_author_edited_post_count, :author],
          reuse_values?: true,
          authorize?: true
        )

      assert [nil, 3, nil] = Enum.map(posts, & &1.loaded_author_edited_post_count)
    end

    test "authorized loads do not share a load that selects less than they need" do
      posts =
        Post
        |> Ash.Query.sort(:title)
        |> Ash.Query.load([:loaded_author_name, author: Ash.Query.select(Author, [:id])])
        |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

      assert [nil, "b", nil] = Enum.map(posts, & &1.loaded_author_name)
      assert [nil, %Ash.NotLoaded{}, nil] = Enum.map(posts, &(&1.author && &1.author.name))
      assert reads_of(Author) == 2
    end

    test "authorized loads do not share a load whose resource's preparations select less than they need" do
      profile = Ash.create!(Profile, %{name: "n", bio: "b"}, authorize?: false)
      post = Ash.create!(Post, %{title: "4", profile_id: profile.id}, authorize?: false)

      assert [%{loaded_profile_bio: "b", profile: %{name: "n", bio: %Ash.NotLoaded{}}}] =
               Post
               |> Ash.Query.filter(id == ^post.id)
               |> Ash.Query.load([:loaded_profile_bio, :profile])
               |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

      assert reads_of(Profile) == 2
    end

    test "authorized loads do not share a load whose read action's preparations select less than they need",
         %{post_2: post_2} do
      assert [
               %{
                 loaded_author_by_name_visible: true,
                 author_by_name: %{name: "b", visible: %Ash.NotLoaded{}}
               }
             ] =
               Post
               |> Ash.Query.filter(id == ^post_2.id)
               |> Ash.Query.load([:loaded_author_by_name_visible, :author_by_name])
               |> Ash.read!(authorize?: true)
    end

    test "authorized loads do not share a load whose domain differs" do
      posts =
        Post
        |> Ash.Query.sort(:title)
        |> Ash.Query.load([:loaded_author_name, author: Ash.Query.new(Author, domain: Domain)])
        |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

      assert [nil, "b", nil] = Enum.map(posts, & &1.loaded_author_name)
      assert [nil, "b", nil] = Enum.map(posts, &(&1.author && &1.author.name))
      assert reads_of(Author) == 2
    end

    test "authorized loads do not share a load that lacks a calculation they need" do
      post = post_with_addressed_author()

      assert [%{loaded_author_home_street: "x!", author: %{home: %Ash.NotLoaded{}}}] =
               Post
               |> Ash.Query.filter(id == ^post.id)
               |> Ash.Query.load([:loaded_author_home_street, :author])
               |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

      assert reads_of(Author) == 2
    end

    test "authorized loads do not share a load that lacks a relationship they need" do
      posts =
        Post
        |> Ash.Query.sort(:title)
        |> Ash.Query.load([:loaded_author_edited_post_titles, :author])
        |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

      assert [nil, ["1", "2", "3"], nil] = Enum.map(posts, & &1.loaded_author_edited_post_titles)
      assert [nil, %{edited_posts: %Ash.NotLoaded{}}, nil] = Enum.map(posts, & &1.author)
      assert reads_of(Author) == 2
    end

    test "authorized loads share a load that has the relationship they need among others" do
      posts =
        Post
        |> Ash.Query.sort(:title)
        |> Ash.Query.load([
          :loaded_author_edited_post_titles,
          author: [
            :edited_posts_with_named_author,
            :edited_posts,
            :edited_posts_with_named_author_through_calculation
          ]
        ])
        |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

      assert [nil, ["1", "2", "3"], nil] = Enum.map(posts, & &1.loaded_author_edited_post_titles)
      assert [nil, %{edited_posts: [_, _, _]}, nil] = Enum.map(posts, & &1.author)
      assert reads_of(Author) == 1
    end

    test "authorized loads do not share a load that lacks an aggregate they need" do
      posts =
        Post
        |> Ash.Query.sort(:title)
        |> Ash.Query.load([:loaded_author_edited_post_count, :author])
        |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

      assert [nil, 3, nil] = Enum.map(posts, & &1.loaded_author_edited_post_count)

      assert [nil, %{count_of_edited_posts_with_named_author: %Ash.NotLoaded{}}, nil] =
               Enum.map(posts, & &1.author)

      assert reads_of(Author) == 2
    end

    # An authorized query does not reuse an aggregate it has for a dependency.
    test "authorized loads do not share a load for an aggregate, even one it has" do
      posts =
        Post
        |> Ash.Query.sort(:title)
        |> Ash.Query.load([
          :loaded_author_edited_post_count,
          author: [:count_of_edited_posts_with_named_author]
        ])
        |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

      assert [nil, 3, nil] = Enum.map(posts, & &1.loaded_author_edited_post_count)

      assert [nil, %{count_of_edited_posts_with_named_author: 3}, nil] =
               Enum.map(posts, & &1.author)

      assert reads_of(Author) == 2
    end

    test "authorized loads share a load with an improper list in a calculation's arguments" do
      post = post_with_addressed_author()

      author =
        Ash.Query.calculate(Author, :my_home, Address, Home, %{iodata: ["a" | "b"]})

      assert [%{loaded_author_name: "d", author: %{calculations: %{my_home: %{street: "x"}}}}] =
               Post
               |> Ash.Query.filter(id == ^post.id)
               |> Ash.Query.load([:loaded_author_name, author: author])
               |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

      assert reads_of(Author) == 1
    end

    test "authorized loads share a load that already loads through what they need" do
      post = post_with_addressed_author()

      assert [%{loaded_author_home_street: "x!", author: %{home: %{formatted: "x!"}}}] =
               Post
               |> Ash.Query.filter(id == ^post.id)
               |> Ash.Query.load([
                 :loaded_author_home_street,
                 author: [home: {%{}, [:formatted]}]
               ])
               |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

      assert reads_of(Author) == 1
    end

    for calculations <- [
          [:loaded_author_home, :second_loaded_author_home],
          [:loaded_author_home, :second_loaded_author_home, :third_loaded_author_home]
        ] do
      test "#{length(calculations)} authorized loads do not share a load that has the calculation they need under another name" do
        post = post_with_addressed_author()
        author = Ash.Query.calculate(Author, :my_home, Address, Home)

        assert [loaded] =
                 Post
                 |> Ash.Query.filter(id == ^post.id)
                 |> Ash.Query.load(unquote(calculations) ++ [author: author])
                 |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

        assert Enum.all?(unquote(calculations), &(Map.fetch!(loaded, &1) == "x"))
        assert %{street: "x"} = loaded.author.calculations.my_home
        assert reads_of(Author) == 2
      end
    end

    test "authorized loads do not share a load that has the calculation they load through under another name" do
      post = post_with_addressed_author()
      author = Ash.Query.calculate(Author, :my_home, Address, Home)

      assert [%{loaded_author_home_street: "x!"} = loaded] =
               Post
               |> Ash.Query.filter(id == ^post.id)
               |> Ash.Query.load([:loaded_author_home_street, author: author])
               |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

      assert %{street: "x", formatted: %Ash.NotLoaded{}} = loaded.author.calculations.my_home
      assert reads_of(Author) == 2
    end

    test "authorized loads share a load of the same thing through a type that cannot merge loads" do
      post = post_with_addressed_author()

      assert [%{loaded_author_tag: "t+x", author: %{tag: %{value: "t+x"}}}] =
               Post
               |> Ash.Query.filter(id == ^post.id)
               |> Ash.Query.load([:loaded_author_tag, author: [tag: [tag: [:x]]]])
               |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

      assert reads_of(Author) == 1
    end

    test "authorized loads share a load that selects what they need and no more, through a type that cannot merge loads" do
      post = post_with_addressed_author()
      author = Author |> Ash.Query.select([:id]) |> Ash.Query.load(tag: [tag: [:x]])

      assert [%{loaded_author_tag: "t+x", author: %{name: %Ash.NotLoaded{}}}] =
               Post
               |> Ash.Query.filter(id == ^post.id)
               |> Ash.Query.load([:loaded_author_tag, author: author])
               |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

      assert reads_of(Author) == 1
    end

    test "authorized loads read on their own when a type cannot merge what they load through" do
      post = post_with_addressed_author()

      assert [%{loaded_author_tag: "t+x", author: %{tag: %{value: "t+y"}}}] =
               Post
               |> Ash.Query.filter(id == ^post.id)
               |> Ash.Query.load([:loaded_author_tag, author: [tag: [tag: [:y]]]])
               |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

      assert reads_of(Author) == 2
    end

    test "authorized loads each read on their own when a type cannot merge what any of them loads through" do
      post = post_with_addressed_author()

      assert [
               %{
                 loaded_author_tag: "t+x",
                 loaded_author_other_tag: "t+y",
                 author: %{tag: %{value: "t+z"}}
               }
             ] =
               Post
               |> Ash.Query.filter(id == ^post.id)
               |> Ash.Query.load([
                 :loaded_author_tag,
                 :loaded_author_other_tag,
                 author: [tag: [tag: [:z]]]
               ])
               |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

      assert reads_of(Author) == 3
    end

    for {beside, load} <- [
          {"the same attribute", [address: [tag: [tag: [:y]]]]},
          {"the same attribute and a calculation of its value",
           [address: [:formatted, tag: [tag: [:y]]]]}
        ] do
      test "authorized loads read on their own when a type inside an embedded value cannot merge what they load through, beside a load through #{beside}" do
        post = post_with_addressed_author()

        assert [
                 %{
                   loaded_author_address_tag: "t+x",
                   author: %{address: %{tag: %{value: "t+y"}}}
                 }
               ] =
                 Post
                 |> Ash.Query.filter(id == ^post.id)
                 |> Ash.Query.load([:loaded_author_address_tag, author: unquote(load)])
                 |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

        assert reads_of(Author) == 2
      end
    end

    test "authorized loads read on their own when a type inside an embedded value cannot merge what they load through, beside a load that selects less" do
      post = post_with_addressed_author()

      author =
        Author |> Ash.Query.select([:id]) |> Ash.Query.load(address: [tag: [tag: [:y]]])

      assert [
               %{
                 loaded_author_address_tag: "t+x",
                 author: %{name: %Ash.NotLoaded{}, address: %{tag: %{value: "t+y"}}}
               }
             ] =
               Post
               |> Ash.Query.filter(id == ^post.id)
               |> Ash.Query.load([:loaded_author_address_tag, author: author])
               |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

      assert reads_of(Author) == 2
    end

    test "authorized loads read on their own when a type inside an embedded calculation cannot merge what they load through" do
      post = post_with_addressed_author()

      assert [%{loaded_author_home_tag: "t+x", author: %{home: %{tag: %{value: "t+y"}}}}] =
               Post
               |> Ash.Query.filter(id == ^post.id)
               |> Ash.Query.load([
                 :loaded_author_home_tag,
                 author: [home: {%{}, [tag: [tag: [:y]]]}]
               ])
               |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

      assert reads_of(Author) == 2
    end

    test "authorized loads keep what they load through a calculation the load has under another name, loaded through differently" do
      post = post_with_addressed_author()

      author =
        Author
        |> Ash.Query.calculate(:my_home, Address, Home)
        |> Ash.Query.load_through(:calculation, :my_home, tag: [tag: [:y]])

      assert [%{loaded_author_home_tag: "t+x"} = loaded] =
               Post
               |> Ash.Query.filter(id == ^post.id)
               |> Ash.Query.load([:loaded_author_home_tag, author: author])
               |> Ash.read!(authorize?: true)

      assert %{tag: %{value: "t+y"}} = loaded.author.calculations.my_home
    end

    for {byline_author, name} <- [{"the actor can read", "d"}, {"the actor cannot read", nil}],
        load <- [
          [:first_edited_byline],
          [first_edited_byline: [:author]],
          [first_edited_byline: [author: [:name]]]
        ] do
      test "authorized loads keep what they load through an aggregate, to an author #{byline_author}, beside #{inspect(load)}" do
        post =
          if unquote(name),
            do: post_with_addressed_author(),
            else: post_with_hidden_byline_author()

        assert [%{author: author} = loaded] =
                 Post
                 |> Ash.Query.filter(id == ^post.id)
                 |> Ash.Query.load([
                   :loaded_author_first_edited_byline_author_name,
                   author: unquote(load)
                 ])
                 |> Ash.read!(authorize?: true)

        assert loaded.loaded_author_first_edited_byline_author_name == unquote(name)

        # the actor's own load is given no more than it asked for
        if unquote(load) == [:first_edited_byline] do
          assert %Ash.NotLoaded{} = author.first_edited_byline.author
        end
      end
    end

    test "a shared load hides the fields that field policies hide from the actor" do
      unshared =
        Post
        |> Ash.Query.sort(:title)
        |> Ash.Query.load([
          :loaded_secret,
          secret_author: Ash.Query.set_context(SecretAuthor, %{unshared: true})
        ])
        |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

      assert reads_of(SecretAuthor) == 2

      shared =
        Post
        |> Ash.Query.sort(:title)
        |> Ash.Query.load([:loaded_secret, :secret_author])
        |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

      assert reads_of(SecretAuthor) == 1

      assert ["forbidden", "b", "forbidden"] = Enum.map(unshared, & &1.loaded_secret)
      assert ["forbidden", "b", "forbidden"] = Enum.map(shared, & &1.loaded_secret)

      assert [%Ash.ForbiddenField{}, "b", %Ash.ForbiddenField{}] =
               Enum.map(shared, & &1.secret_author.secret)
    end

    test "a shared load hides the fields that field policies hide from everyone" do
      unshared =
        Post
        |> Ash.Query.sort(:title)
        |> Ash.Query.load([
          :loaded_never_shown,
          secret_author: Ash.Query.set_context(SecretAuthor, %{unshared: true})
        ])
        |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

      assert reads_of(SecretAuthor) == 2

      shared =
        Post
        |> Ash.Query.sort(:title)
        |> Ash.Query.load([:loaded_never_shown, :secret_author])
        |> Ash.read!(authorize?: true, tracer: Ash.Tracer.Simple)

      assert reads_of(SecretAuthor) == 1

      for posts <- [unshared, shared] do
        assert ["forbidden", "forbidden", "forbidden"] = Enum.map(posts, & &1.loaded_never_shown)

        assert [%Ash.ForbiddenField{}, %Ash.ForbiddenField{}, %Ash.ForbiddenField{}] =
                 Enum.map(posts, & &1.secret_author.never_shown)
      end
    end

    for authorize? <- [true, false] do
      test "a relationship dependency keeps what it loads through an attribute (authorize?: #{authorize?})" do
        post = post_with_addressed_author()

        assert [%{loaded_author_street: "x!"}] =
                 Post
                 |> Ash.Query.filter(id == ^post.id)
                 |> Ash.Query.load([:loaded_author_street, :author])
                 |> Ash.read!(authorize?: unquote(authorize?))
      end

      test "a relationship dependency keeps what it loads through a calculation (authorize?: #{authorize?})" do
        post = post_with_addressed_author()

        assert [%{loaded_author_home_street: "x!"}] =
                 Post
                 |> Ash.Query.filter(id == ^post.id)
                 |> Ash.Query.load([:loaded_author_home_street, :author])
                 |> Ash.read!(authorize?: unquote(authorize?))
      end
    end

    test "a relationship dependency keeps what it loads through a calculation the load has under another name" do
      post = post_with_addressed_author()
      author = Ash.Query.calculate(Author, :my_home, Address, Home)

      assert [%{loaded_author_home_street: "x!"} = loaded] =
               Post
               |> Ash.Query.filter(id == ^post.id)
               |> Ash.Query.load([:loaded_author_home_street, author: author])
               |> Ash.read!(authorize?: false)

      assert %{street: "x", formatted: %Ash.NotLoaded{}} = loaded.author.calculations.my_home
    end

    test "a relationship dependency shares a load of the same thing through a type that cannot merge loads" do
      post = post_with_addressed_author()

      assert [%{loaded_author_tag: "t+x", author: %{tag: %{value: "t+x"}}}] =
               Post
               |> Ash.Query.filter(id == ^post.id)
               |> Ash.Query.load([:loaded_author_tag, author: [tag: [tag: [:x]]]])
               |> Ash.read!(authorize?: false, tracer: Ash.Tracer.Simple)

      assert reads_of(Author) == 1
    end

    test "a relationship dependency reads on its own when a type cannot merge what it loads through" do
      post = post_with_addressed_author()

      assert [%{loaded_author_tag: "t+x", author: %{tag: %{value: "t+y"}}}] =
               Post
               |> Ash.Query.filter(id == ^post.id)
               |> Ash.Query.load([:loaded_author_tag, author: [tag: [tag: [:y]]]])
               |> Ash.read!(authorize?: false, tracer: Ash.Tracer.Simple)

      assert reads_of(Author) == 2
    end

    for authorize? <- [true, false] do
      test "relationship dependencies read apart when a type cannot merge what they load through (authorize?: #{authorize?})" do
        post = post_with_addressed_author()

        assert [%{loaded_author_tag: "t+x", loaded_author_other_tag: "t+y"}] =
                 Post
                 |> Ash.Query.filter(id == ^post.id)
                 |> Ash.Query.load([:loaded_author_tag, :loaded_author_other_tag])
                 |> Ash.read!(authorize?: unquote(authorize?), tracer: Ash.Tracer.Simple)

        assert reads_of(Author) == 2
      end

      test "relationship dependencies read apart when a type inside an embedded value cannot merge what they load through (authorize?: #{authorize?})" do
        post = post_with_addressed_author()

        assert [%{loaded_author_address_tag: "t+x", loaded_author_address_other_tag: "t+y"}] =
                 Post
                 |> Ash.Query.filter(id == ^post.id)
                 |> Ash.Query.load([:loaded_author_address_tag, :loaded_author_address_other_tag])
                 |> Ash.read!(authorize?: unquote(authorize?), tracer: Ash.Tracer.Simple)

        assert reads_of(Author) == 2
      end

      for load <- [[:author], [author: [:first_edited_byline]]] do
        test "a relationship dependency keeps what it loads through an aggregate beside #{inspect(load)} (authorize?: #{authorize?})" do
          post = post_with_addressed_author()

          assert [%{loaded_author_first_edited_byline_author_name: "d"}] =
                   Post
                   |> Ash.Query.filter(id == ^post.id)
                   |> Ash.Query.load([
                     :loaded_author_first_edited_byline_author_name | unquote(load)
                   ])
                   |> Ash.read!(authorize?: unquote(authorize?))
        end
      end

      # The calculations below are on the resource that is read, and nothing can be read again
      # for them. A load-through they cannot be given is left out, and the read does not fail.
      for calculations <- [
            [:home_street, :other_home_street],
            [:home_street, :home_street_keyword],
            [:home_street_and_shout, :home_shout_and_street],
            [:home_street, :home_address]
          ] do
        test "#{inspect(calculations)} load through a calculation whose type cannot merge loads, and the read does not fail (authorize?: #{authorize?})" do
          post_with_addressed_author()

          assert {:ok, [_]} =
                   Author
                   |> Ash.Query.filter(name == "d")
                   |> Ash.Query.load(unquote(calculations))
                   |> Ash.read(authorize?: unquote(authorize?))
        end
      end

      for {through, calculations} <- [
            {"an embedded attribute", [:address_tag, :address_other_tag]},
            {"an embedded calculation", [:home_tag, :home_other_tag]},
            {"a struct calculation", [:home_struct_tag, :home_struct_other_tag]}
          ] do
        test "calculations load different things through #{through} that a type inside cannot merge, and the read does not fail (authorize?: #{authorize?})" do
          post_with_addressed_author()

          assert {:ok, [_]} =
                   Author
                   |> Ash.Query.filter(name == "d")
                   |> Ash.Query.load(unquote(calculations))
                   |> Ash.read(authorize?: unquote(authorize?))
        end
      end

      for {through, calculation} <- [
            {"a struct calculation to a calculation", :home_struct_tagged_street},
            {"an embedded calculation to an attribute", :home_plain_tag}
          ] do
        test "a calculation loads through #{through} whose type cannot merge loads, and the read does not fail (authorize?: #{authorize?})" do
          post_with_addressed_author()

          assert {:ok, [_]} =
                   Author
                   |> Ash.Query.filter(name == "d")
                   |> Ash.Query.load(unquote(calculation))
                   |> Ash.read(authorize?: unquote(authorize?))
        end
      end
    end

    test "a relationship dependency reads on its own when a type inside an embedded value cannot merge what it loads through" do
      post = post_with_addressed_author()

      assert [
               %{
                 loaded_author_address_tag: "t+x",
                 author: %{address: %{tag: %{value: "t+z"}}}
               }
             ] =
               Post
               |> Ash.Query.filter(id == ^post.id)
               |> Ash.Query.load([
                 :loaded_author_address_tag,
                 author: [address: [tag: [tag: [:z]]]]
               ])
               |> Ash.read!(authorize?: false, tracer: Ash.Tracer.Simple)

      assert reads_of(Author) == 2
    end

    test "relationship dependencies read apart when a type cannot merge what they load through a relationship the records have" do
      post = post_with_addressed_author()

      assert [%{loaded_author_tag: "t+x", loaded_author_other_tag: "t+y"}] =
               Post
               |> Ash.Query.filter(id == ^post.id)
               |> Ash.Query.load(:author)
               |> Ash.read!(authorize?: false)
               |> Ash.load!([:loaded_author_tag, :loaded_author_other_tag],
                 reuse_values?: true,
                 authorize?: false
               )
    end

    test "relationships they load are not authorized when the query is not authorized" do
      assert ["c", "b", "a"] =
               Post
               |> Ash.Query.sort(:title)
               |> Ash.Query.load(:loaded_author_name)
               |> Ash.read!(authorize?: false)
               |> Enum.map(& &1.loaded_author_name)
    end

    test "relationships that are already loaded are not reused" do
      assert [nil, "b", nil] =
               Post
               |> Ash.Query.sort(:title)
               |> Ash.Query.load(:author)
               |> Ash.read!(authorize?: false)
               |> Ash.load!([:loaded_author_name], authorize?: true, reuse_values?: true)
               |> Enum.map(& &1.loaded_author_name)
    end

    test "works with Ash.load" do
      assert [nil, "b", nil] =
               Post
               |> Ash.Query.sort(:title)
               |> Ash.read!(authorize?: false)
               |> Ash.load!([:loaded_author_name], authorize?: true)
               |> Enum.map(& &1.loaded_author_name)
    end

    test "relationships they load through an embedded attribute are authorized" do
      assert [nil, "b", nil] =
               Post
               |> Ash.Query.sort(:title)
               |> Ash.Query.load(:byline_author_name)
               |> Ash.read!(authorize?: true)
               |> Enum.map(& &1.byline_author_name)
    end

    test "relationships that several of them load through the same embedded attribute are authorized" do
      posts =
        Post
        |> Ash.Query.sort(:title)
        |> Ash.Query.load([:byline_author_name, :other_byline_author_name])
        |> Ash.read!(authorize?: true)

      assert [nil, "b", nil] = Enum.map(posts, & &1.byline_author_name)
      assert [nil, "b", nil] = Enum.map(posts, & &1.other_byline_author_name)

      # what was loaded for them is not left on the value it was loaded through
      assert [] = dependency_keys(posts)
    end

    test "relationships they load through an embedded attribute that the query also loads through are authorized" do
      posts =
        Post
        |> Ash.Query.sort(:title)
        |> Ash.Query.load([:byline_author_name, byline: [:author]])
        |> Ash.read!(authorize?: true)

      assert [nil, "b", nil] = Enum.map(posts, & &1.byline_author_name)
      assert [nil, "b", nil] = Enum.map(posts, &(&1.byline.author && &1.byline.author.name))
    end

    test "relationships that several of them load through the same calculation are authorized" do
      posts =
        Post
        |> Ash.Query.sort(:title)
        |> Ash.Query.load([
          :current_byline_author_name,
          :other_current_byline_author_name,
          :current_byline
        ])
        |> Ash.read!(authorize?: true)

      assert [nil, "b", nil] = Enum.map(posts, & &1.current_byline_author_name)
      assert [nil, "b", nil] = Enum.map(posts, & &1.other_current_byline_author_name)

      # what was loaded for them is not left on the value it was loaded through
      assert [] = dependency_keys(posts)
    end
  end

  describe "what a read loads for the dependencies of a calculation" do
    setup :create_posts

    test "is not left on the records it returns" do
      posts =
        Post
        |> Ash.Query.sort(:title)
        |> Ash.Query.load(:trusted_loaded_author_name)
        |> Ash.read!(authorize?: true)

      assert ["c", "b", "a"] = Enum.map(posts, & &1.trusted_loaded_author_name)
      assert [] = dependency_keys(posts)
    end

    test "is not left on the related records it returns" do
      authors =
        Author
        |> Ash.Query.load(edited_posts: [:trusted_loaded_author_name])
        |> Ash.read!(authorize?: true)

      assert [%{name: "b", edited_posts: posts}] = authors
      assert ["a", "b", "c"] = posts |> Enum.map(& &1.trusted_loaded_author_name) |> Enum.sort()
      assert [] = dependency_keys(authors)
    end
  end

  describe "authorized calculations whose related read policies use other relationships" do
    setup :create_posts

    test "loading" do
      assert ["g1", nil, nil] =
               Post
               |> Ash.Query.sort(:title)
               |> Ash.Query.load(:gated_author_name)
               |> Ash.read!(authorize?: true)
               |> Enum.map(& &1.gated_author_name)
    end

    test "filtering" do
      assert ["1"] =
               Post
               |> Ash.Query.filter(not is_nil(gated_author_name))
               |> Ash.read!(authorize?: true)
               |> titles()
    end

    test "sort_input" do
      assert ["2", "3", "1"] =
               Post
               |> Ash.Query.sort_input("-gated_author.name,title")
               |> Ash.read!(authorize?: true)
               |> titles()
    end

    test "aggregate filters" do
      assert [%{count_of_edited_posts_with_gated_author: 1}] =
               Author
               |> Ash.Query.load(:count_of_edited_posts_with_gated_author)
               |> Ash.read!(authorize?: true)
    end

    test "exists in calculations" do
      assert [%{edited_a_post_by_g2: false}] =
               Author
               |> Ash.Query.load(:edited_a_post_by_g2)
               |> Ash.read!(authorize?: true)
    end
  end

  describe "query calculations with authorize? true" do
    setup :create_posts

    test "related references only see readable related records" do
      calculate = fn query, opts ->
        Ash.Query.calculate(
          query,
          :adhoc_author_name,
          :string,
          Ash.Expr.expr(author.name),
          %{},
          [],
          %{},
          opts
        )
      end

      assert [nil, "b", nil] =
               Post
               |> Ash.Query.sort(:title)
               |> calculate.(authorize?: true)
               |> Ash.read!(authorize?: true)
               |> Enum.map(& &1.calculations.adhoc_author_name)

      assert ["c", "b", "a"] =
               Post
               |> Ash.Query.sort(:title)
               |> calculate.([])
               |> Ash.read!(authorize?: true)
               |> Enum.map(& &1.calculations.adhoc_author_name)
    end

    test "relationships they load are authorized" do
      calculate = fn query, opts ->
        Ash.Query.calculate(
          query,
          :adhoc_loaded_author_name,
          :string,
          AuthorName,
          %{},
          [],
          %{},
          opts
        )
      end

      assert [nil, "b", nil] =
               Post
               |> Ash.Query.sort(:title)
               |> calculate.(authorize?: true)
               |> Ash.read!(authorize?: true)
               |> Enum.map(& &1.calculations.adhoc_loaded_author_name)

      assert ["c", "b", "a"] =
               Post
               |> Ash.Query.sort(:title)
               |> calculate.([])
               |> Ash.read!(authorize?: true)
               |> Enum.map(& &1.calculations.adhoc_loaded_author_name)
    end
  end

  defp load_library(load, opts) do
    [library] = Library |> Ash.Query.load(load) |> Ash.read!(opts)
    library
  end

  describe "calculations with authorize? true that load related data through a resource with no authorizer" do
    setup :create_library

    test "authorize its aggregates" do
      assert %{shelf_note_count: 1} = load_library(:shelf_note_count, authorize?: true)
    end

    test "authorize the aggregates in the expressions of its calculations" do
      assert %{shelf_note_count_in_expression: 1} =
               load_library(:shelf_note_count_in_expression, authorize?: true)
    end

    test "authorize its calculations with authorize? true" do
      assert %{
               shelf_has_hidden_note: false,
               shelf_first_note_body: nil,
               shelf_note_bodies: ["shown"]
             } =
               load_library(
                 [:shelf_has_hidden_note, :shelf_first_note_body, :shelf_note_bodies],
                 authorize?: true
               )
    end

    test "authorize the aggregates of its relationships with no authorizer" do
      assert %{inner_shelf_note_count: 1} =
               load_library(:inner_shelf_note_count, authorize?: true)
    end

    test "authorize the relationships of its embedded attributes" do
      assert %{shelf_pin_body: nil} = load_library(:shelf_pin_body, authorize?: true)
    end

    test "authorize the aggregates in the filter of what they load" do
      assert %{has_shelf_with_two_notes: false} =
               load_library(:has_shelf_with_two_notes, authorize?: true)
    end

    test "authorize what the read action of the relationship loads" do
      assert %{prepared_shelf_note_count: 1} =
               load_library(:prepared_shelf_note_count, authorize?: true)
    end

    test "authorize the join resource of a many to many relationship" do
      assert %{tag_names: ["shown"]} = load_library(:tag_names, authorize?: true)
    end

    test "authorize the resources a relationship goes through" do
      assert %{tag_names_through_taggings: ["shown"]} =
               load_library(:tag_names_through_taggings, authorize?: true)
    end

    test "are kept apart from calculations without authorize? true" do
      assert %{shelf_note_count: 1, trusted_shelf_note_count: 2} =
               load_library([:shelf_note_count, :trusted_shelf_note_count], authorize?: true)

      assert %{shelf_note_count: 1, trusted_shelf_note_count: 2} =
               load_library([:trusted_shelf_note_count, :shelf_note_count], authorize?: true)
    end

    test "don't reuse a relationship loaded without authorization" do
      [library] =
        Library |> Ash.Query.load(shelf: [:note_count]) |> Ash.read!(authorize?: false)

      assert library.shelf.note_count == 2

      assert %{shelf_note_count: 1} =
               Ash.load!(library, :shelf_note_count, authorize?: true, reuse_values?: true)
    end

    test "authorize the aggregates in the filter of the relationship they load" do
      assert %{filtered_shelf_id: nil} = load_library(:filtered_shelf_id, authorize?: true)
    end

    test "apply the field policies of the embedded attributes of what they load" do
      assert %{shelf_secret_embed: %{allowed: "shown", not_allowed: %Ash.ForbiddenField{}}} =
               load_library(:shelf_secret_embed, authorize?: true)
    end

    test "authorize what the read action of a through relationship loads" do
      assert %{inner_shelf_note_counts_through: [1]} =
               load_library(:inner_shelf_note_counts_through, authorize?: true)
    end

    test "see everything when the query is not authorized" do
      for {calculation, value} <- [
            shelf_note_count: 2,
            shelf_note_count_in_expression: 2,
            shelf_has_hidden_note: true,
            shelf_first_note_body: "hidden",
            shelf_note_bodies: ["hidden", "shown"],
            inner_shelf_note_count: 2,
            shelf_pin_body: "pinned",
            has_shelf_with_two_notes: true,
            prepared_shelf_note_count: 2,
            tag_names: ["hidden", "shown"],
            tag_names_through_taggings: ["hidden", "shown"],
            inner_shelf_note_counts_through: [2]
          ] do
        assert Map.fetch!(load_library(calculation, authorize?: false), calculation) == value
      end

      assert %{filtered_shelf_id: id} = load_library(:filtered_shelf_id, authorize?: false)
      refute is_nil(id)

      assert %{shelf_secret_embed: %{not_allowed: "hidden"}} =
               load_library(:shelf_secret_embed, authorize?: false)
    end

    test "authorize the aggregates of a relationship with an authorizer" do
      assert %{guarded_shelf_note_count: 1} =
               load_library(:guarded_shelf_note_count, authorize?: true)
    end
  end
end
