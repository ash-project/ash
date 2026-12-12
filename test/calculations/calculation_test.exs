# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.CalculationTest do
  @moduledoc false
  use ExUnit.Case, async: true

  require Ash.Query
  alias Ash.Test.Domain, as: Domain

  defmodule FriendLink do
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults([:read, :destroy, create: :*, update: :*])
    end

    relationships do
      belongs_to :source, Ash.Test.CalculationTest.User do
        public?(true)
        allow_nil?(false)
        primary_key?(true)
      end

      belongs_to :target, Ash.Test.CalculationTest.User do
        public?(true)
        allow_nil?(false)
        primary_key?(true)
      end
    end
  end

  defmodule FullNameWithSelect do
    use Ash.Resource.Calculation

    def load(_, _, _) do
      [:first_name, :last_name]
    end

    def calculate(records, _, _) do
      Enum.map(records, fn record ->
        "#{record.first_name} #{record.last_name}"
      end)
    end
  end

  defmodule Metadata do
    use Ash.Resource.Calculation

    def calculate(records, _opts, _context) do
      Enum.map(records, &Ash.Resource.get_metadata(&1, :example_metadata))
    end
  end

  defmodule Concat do
    # An example concatenation calculation, that accepts the delimiter as an argument
    use Ash.Resource.Calculation

    def init(opts) do
      if opts[:keys] && is_list(opts[:keys]) && Enum.all?(opts[:keys], &is_atom/1) do
        {:ok, opts}
      else
        {:error, "Expected a `keys` option for which keys to concat"}
      end
    end

    def calculate(records, opts, %{arguments: %{separator: separator}}) do
      Enum.map(records, fn record ->
        Enum.map_join(opts[:keys], separator, fn key ->
          to_string(Map.get(record, key))
        end)
      end)
    end

    def expression(opts, context) do
      expr(string_join(^Enum.map(opts[:keys], &ref/1), ^context.arguments.separator))
    end
  end

  defmodule NameWithUsersName do
    # Don't do this kind of thing in real life
    use Ash.Resource.Calculation

    def load(_, _, _) do
      [:full_name]
    end

    def calculate(records, _opts, %{actor: actor}) do
      Enum.map(records, fn record ->
        record.full_name <> " " <> actor.first_name <> " " <> actor.last_name
      end)
    end
  end

  defmodule ConcatWithLoad do
    # An example concatenation calculation, that accepts the delimiter as an argument
    use Ash.Resource.Calculation

    def init(opts) do
      if opts[:keys] && is_list(opts[:keys]) && Enum.all?(opts[:keys], &is_atom/1) do
        {:ok, opts}
      else
        {:error, "Expected a `keys` option for which keys to concat"}
      end
    end

    def load(_query, opts, _) do
      opts[:keys]
    end

    def calculate(records, opts, _) do
      Enum.map(records, fn record ->
        Enum.map_join(opts[:keys], " ", fn key ->
          to_string(Map.get(record, key))
        end)
      end)
    end
  end

  defmodule BestFriendsName do
    use Ash.Resource.Calculation

    def load(_query, _opts, _) do
      [best_friend: :full_name]
    end

    def calculate(records, _opts, _) do
      Enum.map(records, fn record ->
        record.best_friend && record.best_friend.full_name
      end)
    end
  end

  defmodule BestFriendsNameDifferent do
    use Ash.Resource.Calculation

    def load(_query, _opts, _) do
      [best_friend: [full_name: %{separator: ":"}]]
    end

    def calculate(records, _opts, _) do
      Enum.map(records, fn record ->
        record.best_friend && record.best_friend.full_name
      end)
    end
  end

  defmodule BestFriendsActive do
    use Ash.Resource.Calculation

    def load(_query, _opts, _) do
      [best_friend: :active]
    end

    def calculate(records, _opts, _) do
      Enum.map(records, fn record ->
        record.best_friend && record.best_friend.active
      end)
    end
  end

  defmodule BestFriendsFirstNameThatFails do
    use Ash.Resource.Calculation

    def load(_query, _opts, _) do
      [:best_friend]
    end

    def calculate(records, _opts, _) do
      Enum.map(records, fn record ->
        record.best_friend && record.best_friend.first_name
      end)
    end
  end

  defmodule NamesOfBestFriendsOfMe do
    use Ash.Resource.Calculation

    def load(_query, _opts, %{arguments: args}) do
      if args[:only_special] do
        query =
          Ash.Test.CalculationTest.User
          |> Ash.Query.filter(special == true)
          |> Ash.Query.load(:full_name)

        [best_friends_of_me: query]
      else
        [best_friends_of_me: :full_name]
      end
    end

    def calculate(records, _opts, _) do
      Enum.map(records, fn record ->
        record.best_friends_of_me
        |> Enum.map(& &1.full_name)
        |> Enum.sort()
        |> Enum.join(" - ")
      end)
    end
  end

  defmodule BestFriendsFirstNamePlusStuff do
    use Ash.Resource.Calculation

    def load(_query, _opts, _) do
      [:best_friends_first_name]
    end

    def calculate(records, _opts, _) do
      Enum.map(records, fn record ->
        record.best_friends_first_name && record.best_friends_first_name <> " stuff"
      end)
    end
  end

  defmodule BestFriendsBestFriendsFirstName do
    use Ash.Resource.Calculation

    def load(_query, _opts, _) do
      [best_friend: :best_friends_first_name]
    end

    def calculate(records, _opts, _) do
      Enum.map(records, fn record ->
        "bf: #{record.best_friend && record.best_friend.best_friends_first_name}"
      end)
    end
  end

  defmodule FullNamePlusFirstName do
    use Ash.Resource.Calculation

    def load(_, _, _) do
      [:first_name, :full_name_with_select]
    end

    def calculate(records, _, _) do
      Enum.map(records, fn record ->
        record.full_name_with_select <> " #{record.first_name}"
      end)
    end
  end

  defmodule FriendsNames do
    use Ash.Resource.Calculation

    def load(_query, _opts, _) do
      [
        friends:
          Ash.Test.CalculationTest.User
          |> Ash.Query.load([:full_name, :prefix])
          |> Ash.Query.limit(5)
      ]
    end

    def calculate(records, _opts, _) do
      Enum.map(records, fn record ->
        record.friends
        |> Enum.map_join(" | ", fn friend ->
          if friend.prefix do
            friend.prefix <> " " <> friend.full_name
          else
            friend.full_name
          end
        end)
      end)
    end
  end

  defmodule RoleHasUser do
    @moduledoc "never do this, this is done for testing only"

    use Ash.Resource.Calculation

    def load(_, _, _) do
      [:user]
    end

    def calculate(list, _opts, _context) do
      Enum.map(list, &(not is_nil(&1.user)))
    end
  end

  defmodule RolesHaveUser do
    use Ash.Resource.Calculation

    def load(_, _, _) do
      [roles: [:has_user]]
    end

    def calculate(list, _, _) do
      Enum.map(list, fn user ->
        Enum.all?(user.roles, & &1.has_user)
      end)
    end
  end

  defmodule DummyCalc do
    use Ash.Resource.Calculation

    def load(_, _, _) do
      []
    end

    def calculate(list, _opts, _context) do
      send(self(), :dummy_calc_calculated)
      Enum.map(list, fn _ -> "foo" end)
    end
  end

  defmodule DummyCalc2 do
    use Ash.Resource.Calculation

    def load(_, _, _) do
      [:dummy_calc]
    end

    def calculate(list, _opts, _context) do
      Enum.map(list, fn _ -> "bar" end)
    end
  end

  defmodule Role do
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    actions do
      default_accept :*
      defaults([:read, :destroy, create: :*, update: :*])

      read :by_user_name do
        argument :user_name, :string, allow_nil?: false
        filter expr(user_name == ^arg(:user_name))
      end
    end

    ets do
      private?(true)
    end

    aggregates do
      first :user_is_active, :user, :is_active do
        public? true
        default(false)
      end

      list :names, :user, :first_name do
        public? true
      end
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:name, :string, public?: true)

      attribute :is_active, :boolean do
        public?(true)
        allow_nil?(false)
        default(false)
      end
    end

    calculations do
      calculate :active, :boolean do
        public?(true)
        calculation(expr(is_active && user_is_active))
      end

      calculate :active_elixir, :boolean do
        calculation fn record, _ ->
          record.is_active && record.user_is_active
        end
      end

      calculate :has_user, :boolean, RoleHasUser

      calculate :user_is_active_with_calc, :boolean, expr(user.is_active || false)

      calculate :user_name,
                :string,
                expr(
                  if is_nil(^actor(:id)) do
                    "no actor"
                  else
                    at(names, 0)
                  end
                )

      calculate :active_string, :string, expr("Is active: #{is_active}")
    end

    relationships do
      belongs_to(:user, Ash.Test.CalculationTest.User) do
        public?(true)
      end
    end
  end

  defmodule Bio do
    use Ash.Resource, data_layer: :embedded

    attributes do
      attribute :greeting, :string do
        public?(true)
      end
    end

    calculations do
      calculate :say_hello, :string, expr(greeting <> " " <> ^arg(:to)) do
        public?(true)
        argument :to, :string, allow_nil?: false
      end
    end
  end

  # Test resources for related calculations merged into one relationship load
  defmodule Constant do
    use Ash.Resource.Calculation

    @impl true
    def calculate(records, opts, _context), do: Enum.map(records, fn _ -> opts[:value] end)
  end

  defmodule Window do
    use Ash.Resource.Calculation

    @impl true
    def load(_query, _opts, %{arguments: %{with_pauses?: true}}),
      do: [rule: [parent: [:timezone, :pauses]]]

    def load(_query, _opts, _context), do: [rule: [parent: [:timezone]]]

    @impl true
    def calculate(children, _opts, %{arguments: %{with_pauses?: with_pauses?}}) do
      Enum.map(children, fn child ->
        pauses = if with_pauses?, do: Enum.map(child.rule.parent.pauses, & &1.id)
        %{timezone: child.rule.parent.timezone, pauses: pauses}
      end)
    end
  end

  defmodule WithWindow do
    use Ash.Resource.Calculation

    @impl true
    def load(_query, opts, _context), do: [window: [with_pauses?: opts[:with_pauses?]]]

    @impl true
    def calculate(children, _opts, _context), do: Enum.map(children, & &1.window)
  end

  defmodule PauseIds do
    use Ash.Resource.Calculation

    @impl true
    def load(_query, _opts, _context), do: [rule: [parent: [:pauses]]]

    @impl true
    def calculate(children, _opts, _context) do
      Enum.map(children, fn child -> Enum.map(child.rule.parent.pauses, & &1.id) end)
    end
  end

  defmodule PauseMonthsSince do
    use Ash.Resource.Calculation
    require Ash.Query

    @impl true
    def load(_query, opts, _context) do
      pauses =
        Ash.Test.CalculationTest.Pause
        |> Ash.Query.filter(month >= ^opts[:month])
        |> Ash.Query.select([:month])

      [rule: [parent: [pauses: pauses]]]
    end

    @impl true
    def calculate(children, _opts, _context) do
      Enum.map(children, fn child ->
        case child.rule.parent.pauses do
          nil -> nil
          pauses -> pauses |> Enum.map(& &1.month) |> Enum.sort()
        end
      end)
    end
  end

  defmodule Forward do
    use Ash.Resource.Calculation

    @impl true
    def load(_query, opts, _context), do: [opts[:calc]]

    @impl true
    def calculate(records, opts, _context), do: Enum.map(records, &Map.get(&1, opts[:calc]))
  end

  defmodule LoadChildren do
    use Ash.Resource.Calculation

    @impl true
    def load(_query, opts, _context), do: [children: [opts[:calc]]]

    @impl true
    def calculate(parents, opts, _context) do
      Enum.map(parents, fn parent -> Enum.map(parent.children, &Map.get(&1, opts[:calc])) end)
    end
  end

  defmodule Pause do
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      defaults([:read, create: :*])
    end

    attributes do
      uuid_primary_key :id
      attribute :month, :integer, public?: true
    end

    relationships do
      belongs_to :parent, Ash.Test.CalculationTest.Parent,
        public?: true,
        attribute_writable?: true
    end
  end

  defmodule Rule do
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      defaults([:read, create: :*])
    end

    attributes do
      uuid_primary_key :id
    end

    relationships do
      belongs_to :parent, Ash.Test.CalculationTest.Parent,
        public?: true,
        attribute_writable?: true
    end
  end

  # Test resources for no_attributes relationship calculation bug
  defmodule Toy do
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults([:read, :destroy, create: :*, update: :*])
    end

    relationships do
      belongs_to :child, Ash.Test.CalculationTest.Child, public?: true
    end

    attributes do
      uuid_primary_key :id
    end
  end

  defmodule Child do
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    relationships do
      belongs_to :parent, Ash.Test.CalculationTest.Parent, public?: true
      belongs_to :rule, Ash.Test.CalculationTest.Rule, public?: true
      has_many :toys, Ash.Test.CalculationTest.Toy, public?: true
    end

    actions do
      default_accept :*
      defaults([:read, :destroy, create: :*, update: :*])
    end

    attributes do
      uuid_primary_key :id
    end

    calculations do
      calculate :calc_foo, :string, Ash.Test.CalculationTest.Child.CalcFoo
      calculate :calc_bar, :string, Ash.Test.CalculationTest.Child.CalcBar
      calculate :calc_baz, :string, Ash.Test.CalculationTest.Child.CalcBaz

      calculate :one, :integer, {Ash.Test.CalculationTest.Constant, value: 1}
      calculate :two, :integer, {Ash.Test.CalculationTest.Constant, value: 2}

      calculate :window, :map, Ash.Test.CalculationTest.Window do
        argument :with_pauses?, :boolean, allow_nil?: false
      end

      calculate :timetable, :map, {Ash.Test.CalculationTest.WithWindow, with_pauses?: false}
      calculate :todos, :map, {Ash.Test.CalculationTest.WithWindow, with_pauses?: true}
      calculate :forwarded_todos, :map, {Ash.Test.CalculationTest.Forward, calc: :todos}
      calculate :pause_ids, {:array, :uuid}, Ash.Test.CalculationTest.PauseIds

      calculate :pause_months_since_jan,
                {:array, :integer},
                {Ash.Test.CalculationTest.PauseMonthsSince, month: 1}

      calculate :pause_months_since_jun,
                {:array, :integer},
                {Ash.Test.CalculationTest.PauseMonthsSince, month: 6}
    end

    defmodule CalcFoo do
      use Ash.Resource.Calculation

      @impl true
      def load(_, _, _) do
        [
          parent: [grandparent: [:grandchild_toys]]
        ]
      end

      @impl true
      def calculate(records, _, _) do
        records |> Enum.map(fn _ -> "foo" end)
      end
    end

    defmodule CalcBar do
      use Ash.Resource.Calculation

      @impl true
      def load(_, _, _) do
        [
          parent: [grandparent: [:grandchild_toys]]
        ]
      end

      @impl true
      def calculate(records, _, _) do
        records |> Enum.map(fn _ -> "bar" end)
      end
    end

    defmodule CalcBaz do
      use Ash.Resource.Calculation

      @impl true
      def load(_, _, _) do
        [
          parent: [grandparent: [:grandchild_toys]]
        ]
      end

      @impl true
      def calculate(records, _, _) do
        records |> Enum.map(fn _ -> "baz" end)
      end
    end
  end

  defmodule Parent do
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults([:read, :destroy, create: :*, update: :*])
    end

    attributes do
      uuid_primary_key :id
      attribute :timezone, :string, public?: true
    end

    relationships do
      has_many :children, Ash.Test.CalculationTest.Child, public?: true
      has_many :pauses, Ash.Test.CalculationTest.Pause, public?: true
      belongs_to :grandparent, Ash.Test.CalculationTest.Grandparent, public?: true
    end

    calculations do
      # each of these loads the calculation of the same name on `children`
      calculate :one, {:array, :integer}, {Ash.Test.CalculationTest.LoadChildren, calc: :one}
      calculate :two, {:array, :integer}, {Ash.Test.CalculationTest.LoadChildren, calc: :two}

      calculate :timetable,
                {:array, :map},
                {Ash.Test.CalculationTest.LoadChildren, calc: :timetable}

      calculate :todos, {:array, :map}, {Ash.Test.CalculationTest.LoadChildren, calc: :todos}

      calculate :children_pause_ids,
                {:array, {:array, :uuid}},
                {Ash.Test.CalculationTest.LoadChildren, calc: :pause_ids}

      calculate :children_pause_months_since_jan,
                {:array, {:array, :integer}},
                {Ash.Test.CalculationTest.LoadChildren, calc: :pause_months_since_jan}

      calculate :children_pause_months_since_jun,
                {:array, {:array, :integer}},
                {Ash.Test.CalculationTest.LoadChildren, calc: :pause_months_since_jun}
    end
  end

  defmodule Grandparent do
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults([:read, :destroy, create: :*, update: :*])
    end

    attributes do
      uuid_primary_key :id
    end

    relationships do
      has_many :parents, Ash.Test.CalculationTest.Parent,
        public?: true,
        destination_attribute: :grandparent_id

      # This is the problematic no_attributes? relationship
      has_many :grandchild_toys, Ash.Test.CalculationTest.Toy do
        no_attributes? true
        public? true
        filter expr(child.parent.grandparent_id == parent(id))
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
      defaults([:read, :destroy, create: :*, update: :*])

      read :paginated do
        pagination do
          keyset?(true)
          default_limit(10)
        end
      end

      read :start_conversations do
        argument :with, :string
        prepare build(load: [said_hello_to: {%{first_name: arg(:with)}, [:full_name]}])
      end
    end

    preparations do
      prepare fn query, _ ->
        if query.context[:only_special] do
          Ash.Query.filter(query, special == true)
        else
          query
        end
      end
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:first_name, :string, public?: true)
      attribute(:last_name, :string, public?: true)
      attribute(:prefix, :string, public?: true)
      attribute(:special, :boolean, public?: true)
      attribute(:is_active, :boolean, public?: true)
      attribute(:bio, Bio, public?: true)
      attribute :year_of_birth, :integer, public?: true
    end

    changes do
      change fn changeset, _ ->
        if changeset.action_type == :create do
          Ash.Changeset.after_action(changeset, fn changeset, result ->
            {:ok, Ash.Resource.put_metadata(result, :example_metadata, "example metadata")}
          end)
        else
          changeset
        end
      end
    end

    calculations do
      calculate :say_hello_to_fred, :string do
        public?(true)

        calculation fn records, _ ->
          Enum.map(records, fn record ->
            record.bio.say_hello
          end)
        end

        load bio: [say_hello: %{to: "Fred"}]
      end

      calculate :bio_greeting, :string, expr(bio[:greeting])

      calculate :say_hello_to_fred_expr, :string, expr(record.bio.say_hello(to: "Fred"))

      calculate :say_hello_to_george_expr, :string, expr(record.bio.say_hello(to: "George"))

      calculate :say_hello_to_george, :string do
        public?(true)

        calculation fn records, _ ->
          Enum.map(records, fn record ->
            record.bio.say_hello
          end)
        end

        load bio: [say_hello: %{to: "George"}]
      end

      calculate :example_metadata, :string, Metadata do
        public?(true)
      end

      calculate :metadata_plus_metadata,
                :string,
                concat([:example_metadata, :example_metadata]) do
        public?(true)
      end

      calculate :active, :boolean, expr(is_active) do
        public?(true)
      end

      calculate :full_name, :string, {Concat, keys: [:first_name, :last_name]} do
        public?(true)
        load([:first_name, :last_name])
        # We currently need to use the [allow_empty?: true, trim?: false] constraints here.
        # As it's an empty string, the separator would otherwise be trimmed and set to `nil`.
        argument(:separator, :string,
          default: " ",
          allow_expr?: true,
          constraints: [allow_empty?: true, trim?: false]
        )
      end

      calculate :full_name_with_select, :string, FullNameWithSelect do
        public?(true)
        # We currently need to use the [allow_empty?: true, trim?: false] constraints here.
        # As it's an empty string, the separator would otherwise be trimmed and set to `nil`.
        argument(:separator, :string,
          default: " ",
          constraints: [allow_empty?: true, trim?: false]
        )
      end

      calculate :full_name_with_select_plus_something,
                :string,
                expr(full_name_with_select <> "_something") do
        public?(true)
      end

      calculate :best_friends_best_friends_first_name, :string, BestFriendsBestFriendsFirstName do
        public?(true)
      end

      calculate :best_friends_first_name_plus_stuff,
                :string,
                BestFriendsFirstNamePlusStuff do
        public?(true)
      end

      calculate :best_friends_first_name_that_fails,
                :string,
                BestFriendsFirstNameThatFails do
        public?(true)
      end

      calculate :full_name_plus_first_name, :string, FullNamePlusFirstName do
        public?(true)
      end

      calculate :full_name_plus_full_name,
                :string,
                {ConcatWithLoad, keys: [:full_name, :full_name]} do
        public?(true)
      end

      calculate :full_name_plus_full_name_plus_full_name,
                :string,
                {ConcatWithLoad, keys: [:full_name, :full_name_plus_full_name]} do
        public?(true)
      end

      calculate :slug, :string, expr(full_name <> "123") do
        public?(true)
      end

      calculate :friends_names, :string, FriendsNames do
        public?(true)
      end

      calculate :expr_full_name, :string, expr(first_name <> " " <> last_name) do
        public?(true)
      end

      calculate :string_join_full_name,
                :string,
                expr(string_join([first_name, last_name], " ")) do
        public?(true)
      end

      calculate :string_join_full_name_ci,
                :ci_string,
                expr(string_join([first_name, last_name], ~i" ")) do
        public?(true)
      end

      calculate :best_friends_name, :string, BestFriendsName do
        public?(true)
      end

      calculate :best_friends_name_different, :string, BestFriendsNameDifferent do
        public?(true)
      end

      calculate :best_friends_active, :boolean, BestFriendsActive do
        public?(true)
      end

      calculate :names_of_best_friends_of_me, :string, NamesOfBestFriendsOfMe do
        public?(true)
        argument(:only_special, :boolean, default: false)
      end

      calculate :name_with_users_name, :string, NameWithUsersName do
        public?(true)
      end

      calculate :full_name_with_salutation,
                :string,
                expr(^arg(:salutation) <> " " <> conditional_full_name) do
        argument(:salutation, :string, allow_nil?: false)
        public?(true)
      end

      calculate :email_salutation,
                :string,
                expr(
                  if is_nil(^arg(:salutation)),
                    do: "Hello,",
                    else: full_name_with_salutation(salutation: ^arg(:salutation)) <> ","
                ) do
        argument(:salutation, :string)
      end

      calculate :conditional_full_name,
                :string,
                expr(
                  if(
                    not is_nil(first_name) and not is_nil(last_name),
                    first_name <> " " <> last_name,
                    "(none)"
                  )
                ) do
        public?(true)
      end

      calculate :conditional_full_name_block,
                :string,
                expr(
                  if not is_nil(first_name) and not is_nil(last_name) do
                    first_name <> " " <> last_name
                  else
                    "(none)"
                  end
                ) do
        public?(true)
      end

      calculate :conditional_full_name_cond,
                :string,
                expr(
                  cond do
                    not is_nil(first_name) and not is_nil(last_name) ->
                      first_name <> " " <> last_name

                    not is_nil(first_name) ->
                      first_name

                    true ->
                      "(none)"
                  end
                ) do
        public?(true)
      end

      calculate :role_user_name_from_agg, :string, expr(role_user_name) do
        public?(true)
      end

      calculate :roles_have_user, :boolean, RolesHaveUser do
        public?(true)
      end

      calculate :dummy_calc, :string, DummyCalc do
        public?(true)
      end

      calculate :dummy_calc2, :string, DummyCalc2 do
        public?(true)
      end

      calculate :said_hello_to, :struct, Ash.Test.CalculationTest.SaidHelloTo do
        public? true
        argument :first_name, :string
        constraints instance_of: __MODULE__
      end

      calculate :yob_string, :string, expr("Born in: " <> year_of_birth)

      calculate :non_field_full_name, :string, expr(first_name <> " " <> last_name) do
        public?(true)
        field?(false)
      end
    end

    aggregates do
      first :best_friends_first_name, :best_friend, :first_name do
        public? true
      end

      first :role_user_name, :roles, :user_name do
        public? true
      end
    end

    relationships do
      belongs_to :best_friend, __MODULE__ do
        public?(true)
      end

      has_many :best_friends_of_me, __MODULE__ do
        public?(true)
        destination_attribute(:best_friend_id)
      end

      has_many :roles, Ash.Test.CalculationTest.Role do
        public?(true)
      end

      many_to_many :friends, __MODULE__ do
        public?(true)
        through(FriendLink)
        destination_attribute_on_join_resource(:target_id)
        source_attribute_on_join_resource(:source_id)
      end

      has_many :source_friend_links, FriendLink do
        public?(true)
        destination_attribute(:source_id)
      end

      has_many :friends_named_zach, __MODULE__ do
        public?(true)
        through([:source_friend_links, :target])
        filter expr(first_name == "zach")
      end

      has_many :friends_named_brian, __MODULE__ do
        public?(true)
        through([:source_friend_links, :target])
        filter expr(first_name == "brian")
      end
    end

    code_interface do
      define :start_conversations, args: [:with]
    end
  end

  defmodule SaidHelloTo do
    use Ash.Resource.Calculation

    def calculate(records, _opts, context) do
      Enum.map(records, fn _record ->
        %User{first_name: context.arguments[:first_name]}
      end)
    end
  end

  defmodule ActorActive do
    use Ash.Resource.Calculation

    def load(_, _, _) do
      [user: [:active], role: [:active]]
    end

    def calculate(records, _, _) do
      Enum.map(records, fn actor ->
        if actor.role do
          actor.role.active
        else
          actor.user.active
        end
      end)
    end
  end

  defmodule Actor do
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets

    actions do
      default_accept :*
      defaults([:read, :destroy, create: :*, update: :*])
    end

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
    end

    calculations do
      calculate :active, :boolean, ActorActive do
        public?(true)
      end
    end

    relationships do
      belongs_to :user, User do
        public?(true)
      end

      belongs_to :role, Role do
        public?(true)
      end
    end
  end

  defmodule UserFirstNameForWarranty do
    use Ash.Resource.Calculation

    @impl true
    def load(_, _, _) do
      [product: [user: [:first_name]]]
    end

    @impl true
    def calculate(records, _, %{arguments: arguments}) do
      if arguments.assert_strict? do
        Enum.each(records, &assert(%Ash.NotLoaded{} = &1.product.user.last_name))
      end

      Enum.map(records, & &1.product.user.first_name)
    end
  end

  defmodule ReversedUserFirstNameForWarranty do
    use Ash.Resource.Calculation

    @impl true
    def load(_, _, _) do
      [:user_first_name]
    end

    @impl true
    def calculate(records, _, _) do
      Enum.map(records, &String.reverse(&1.user_first_name))
    end
  end

  defmodule Product do
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets

    actions do
      default_accept :*
      defaults([:read, :destroy, update: :*])

      create :create do
        primary? true

        accept [:name, :user_id]
      end
    end

    preparations do
      prepare fn query, _ ->
        Ash.Query.before_action(query, fn query ->
          send(self(), :product_read)
          query
        end)
      end
    end

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute :name, :string
    end

    relationships do
      belongs_to :user, User
    end
  end

  defmodule Warranty do
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets

    actions do
      default_accept :*
      defaults([:read, :destroy, update: :*])

      create :create do
        primary? true

        accept [:expiry, :product_id]
      end
    end

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute :expiry, :datetime
    end

    calculations do
      calculate :user_first_name, :string, UserFirstNameForWarranty do
        argument :assert_strict?, :boolean, default: false
        public?(true)
      end

      calculate :reversed_user_first_name, :string, ReversedUserFirstNameForWarranty do
        public?(true)
      end
    end

    relationships do
      belongs_to :product, Product
    end
  end

  setup do
    user1 =
      User
      |> Ash.Changeset.for_create(:create, %{
        first_name: "zach",
        last_name: "daniel",
        bio: %{greeting: "Yo! "},
        year_of_birth: 1990
      })
      |> Ash.create!()

    admin_role =
      Role
      |> Ash.Changeset.for_create(:create, %{name: "admin"})
      |> Ash.create!()

    normie_role =
      Role
      |> Ash.Changeset.for_create(:create, %{name: "normie"})
      |> Ash.create!()

    actor1 =
      Actor
      |> Ash.Changeset.for_create(:create, %{user_id: user1.id, role_id: admin_role.id})
      |> Ash.create!()

    user2 =
      User
      |> Ash.Changeset.for_create(:create, %{first_name: "brian", last_name: "cranston"})
      |> Ash.Changeset.manage_relationship(:best_friend, user1, type: :append_and_remove)
      |> Ash.Changeset.manage_relationship(:friends, user1, type: :append_and_remove)
      |> Ash.create!()

    actor2 =
      Actor
      |> Ash.Changeset.for_create(:create, %{user_id: user2.id, role_id: normie_role.id})
      |> Ash.create!()

    %{
      user1: user1,
      user2: user2,
      admin_role: admin_role,
      normie_role: normie_role,
      actor1: actor1,
      actor2: actor2
    }
  end

  test "calculations can refer to `to_one` relationships in filters" do
    Role
    |> Ash.Query.filter(user_is_active_with_calc == true)
    |> Ash.read!()
  end

  test "it uses default arguments" do
    full_names =
      User
      |> Ash.Query.load(:full_name)
      |> Ash.read!()
      |> Enum.map(& &1.full_name)
      |> Enum.sort()

    assert full_names == ["brian cranston", "zach daniel"]
  end

  test "loads dependencies", %{user1: user} do
    assert %{slug: "zach daniel123"} = Ash.load!(user, [:slug])
  end

  describe "field?: false calculations" do
    test "do not add a key to the resource struct" do
      refute Map.has_key?(%User{}, :non_field_full_name)
    end

    test "can be loaded and appear in the calculations map", %{user1: user} do
      user = Ash.load!(user, [:non_field_full_name])
      assert user.calculations[:non_field_full_name] == "zach daniel"
    end

    test "can be loaded via Ash.Query.load", %{user1: _user1} do
      users =
        User
        |> Ash.Query.load(:non_field_full_name)
        |> Ash.read!()

      assert Enum.all?(users, fn user ->
               is_binary(user.calculations[:non_field_full_name])
             end)
    end

    test "Ash.Resource.loaded? returns false when not loaded", %{user1: user} do
      refute Ash.Resource.loaded?(user, :non_field_full_name)
    end

    test "Ash.Resource.loaded? returns true when loaded", %{user1: user} do
      user = Ash.load!(user, [:non_field_full_name])
      assert Ash.Resource.loaded?(user, :non_field_full_name)
    end

    test "works with Ash.calculate", %{user1: user} do
      assert {:ok, "zach daniel"} =
               Ash.calculate(user, :non_field_full_name, domain: Domain)
    end

    test "works with Ash.calculate on resource (no record)" do
      assert {:ok, result} =
               Ash.calculate(User, :non_field_full_name,
                 domain: Domain,
                 refs: %{first_name: "zach", last_name: "daniel"}
               )

      assert result == "zach daniel"
    end
  end

  test "calculations can depend on relationships directly" do
    Role
    |> Ash.Query.load(:has_user)
    |> Ash.read!()
  end

  test "read actions can load calculations that use the actor", %{actor1: actor} do
    user =
      User
      |> Ash.Changeset.for_create(:create, %{first_name: "zach"})
      |> Ash.create!()

    Role
    |> Ash.Changeset.for_create(:create, %{user_id: user.id})
    |> Ash.create!()

    assert [%{user_name: "zach"}] =
             Role
             |> Ash.Query.for_read(:by_user_name, %{user_name: "zach"}, actor: actor)
             |> Ash.Query.load(:user_name)
             |> Ash.read!()
  end

  test "calculations that depend on relationships directly can be loaded from elsewhere", %{
    user1: user1,
    admin_role: role
  } do
    role
    |> Ash.Changeset.for_update(:update)
    |> Ash.Changeset.manage_relationship(:user, user1, type: :append)
    |> Ash.update!()

    User
    |> Ash.Query.load(roles: :has_user)
    |> Ash.read!()
  end

  test "calculations can depend on calculations that depend on relationships directly", %{
    user1: user1,
    admin_role: role
  } do
    role
    |> Ash.Changeset.for_update(:update, %{})
    |> Ash.Changeset.manage_relationship(:user, user1, type: :append)
    |> Ash.update!()

    User
    |> Ash.Query.load(:roles_have_user)
    |> Ash.read!()
  end

  test "calculations can access the actor", %{user1: user1, user2: user2} do
    assert %{
             name_with_users_name: "zach daniel brian cranston"
           } =
             user1
             |> Ash.load!(:name_with_users_name, actor: user2)
  end

  test "it loads anything specified by the load callback" do
    full_names =
      User
      |> Ash.Query.load(:full_name_plus_full_name)
      |> Ash.read!()
      |> Enum.map(& &1.full_name_plus_full_name)
      |> Enum.sort()

    assert full_names == ["brian cranston brian cranston", "zach daniel zach daniel"]
  end

  test "it loads anything specified by the load callback, even when nested" do
    full_names =
      User
      |> Ash.Query.load(:full_name_plus_full_name_plus_full_name)
      |> Ash.read!()
      |> Enum.map(& &1.full_name_plus_full_name_plus_full_name)
      |> Enum.sort()

    assert full_names == [
             "brian cranston brian cranston brian cranston",
             "zach daniel zach daniel zach daniel"
           ]
  end

  test "it reloads anything specified by the load callback if its already been loaded when using `lazy?: false`" do
    full_names =
      User
      |> Ash.Query.load([:full_name, :full_name_plus_full_name])
      |> Ash.read!()
      |> Enum.map(&%{&1 | full_name: &1.full_name <> " more"})
      |> Ash.load!(:full_name_plus_full_name)
      |> Enum.map(& &1.full_name_plus_full_name)
      |> Enum.sort()

    assert full_names == [
             "brian cranston brian cranston",
             "zach daniel zach daniel"
           ]
  end

  test "loads calculations once even if they're needed from other calculations in the same load" do
    User
    |> Ash.read!()
    |> Ash.load!([:dummy_calc, :dummy_calc2], actor: %{}, authorize?: false)

    # DummyCalc should be only loaded once
    assert_receive :dummy_calc_calculated
    refute_receive :dummy_calc_calculated
  end

  test "loads calculations once if they're needed from other calculations if reuse_values?: true" do
    User
    |> Ash.read!()
    |> Ash.load!([:dummy_calc])
    |> Ash.load!([:dummy_calc2], reuse_values?: true)

    # DummyCalc should be only loaded once
    assert_receive :dummy_calc_calculated
    refute_receive :dummy_calc_calculated
  end

  test "nested calculations are loaded if necessary" do
    best_friends_names =
      User
      |> Ash.Query.load([:best_friends_name])
      |> Ash.read!(authorize?: false)
      |> Enum.map(& &1.best_friends_name)
      |> Enum.sort()

    assert best_friends_names == [nil, "zach daniel"]
  end

  test "nested calculations are loaded differently if necessary" do
    res =
      User
      |> Ash.Query.load([:best_friends_name, :best_friends_name_different])
      |> Ash.read!(authorize?: false)

    best_friends_names =
      res
      |> Enum.map(& &1.best_friends_name)
      |> Enum.sort()

    best_friends_names_different =
      res
      |> Enum.map(& &1.best_friends_name_different)
      |> Enum.sort()

    assert best_friends_names == [nil, "zach daniel"]
    assert best_friends_names_different == [nil, "zach:daniel"]
  end

  test "nested calculations inside nested relationships are loaded differently if necessary" do
    res =
      User
      |> Ash.Query.load(
        best_friends_of_me: [
          :id,
          :best_friends_name,
          :best_friends_name_different,
          best_friend: [:id]
        ]
      )
      |> Ash.read!(authorize?: false)
      |> Enum.flat_map(& &1.best_friends_of_me)

    best_friends_names =
      res
      |> Enum.map(& &1.best_friends_name)
      |> Enum.sort()

    best_friends_names_different =
      res
      |> Enum.map(& &1.best_friends_name_different)
      |> Enum.sort()

    assert best_friends_names == ["zach daniel"]
    assert best_friends_names_different == ["zach:daniel"]
  end

  test "calculations must specify required fields by default" do
    assert_raise Ash.Error.Framework,
                 ~r/Invalid return from calculation, expected a value, got \`%Ash.NotLoaded{}\`/,
                 fn ->
                   User
                   |> Ash.Query.load([:best_friends_first_name_that_fails])
                   |> Ash.read!()
                 end
  end

  test "nested aggregates are loaded if necessary" do
    best_friends_first_names_plus_stuff =
      User
      |> Ash.Query.load([:best_friends_first_name_plus_stuff])
      |> Ash.read!()
      |> Enum.map(& &1.best_friends_first_name_plus_stuff)
      |> Enum.sort()

    assert best_friends_first_names_plus_stuff == [nil, "zach stuff"]
  end

  test "arguments can be supplied" do
    full_names =
      User
      |> Ash.Query.load(full_name: %{separator: " - "})
      |> Ash.read!()
      |> Enum.map(& &1.full_name)
      |> Enum.sort()

    assert full_names == ["brian - cranston", "zach - daniel"]
  end

  test "fields are selected if necessary for the calculation" do
    full_names =
      User
      |> Ash.Query.select(:first_name)
      |> Ash.Query.load(full_name: %{separator: " - "})
      |> Ash.read!()
      |> Enum.map(& &1.full_name)
      |> Enum.sort()

    assert full_names == ["brian - cranston", "zach - daniel"]
  end

  test "custom calculations can be added to a query" do
    full_names =
      User
      |> Ash.Query.calculate(:full_name, :string, {Concat, keys: [:first_name, :last_name]}, %{
        separator: " \o.o/ "
      })
      |> Ash.read!()
      |> Enum.map(& &1.calculations.full_name)
      |> Enum.sort()

    assert full_names == ["brian \o.o/ cranston", "zach \o.o/ daniel"]
  end

  test "expression based calculations are resolved via evaluating the expression" do
    full_names =
      User
      |> Ash.Query.load(:expr_full_name)
      |> Ash.read!()
      |> Enum.map(& &1.expr_full_name)
      |> Enum.sort()

    assert full_names == ["brian cranston", "zach daniel"]
  end

  test "expression based calculations can be sorted on" do
    full_names =
      User
      |> Ash.Query.load(:expr_full_name)
      |> Ash.Query.sort(:expr_full_name)
      |> Ash.read!()
      |> Enum.map(& &1.expr_full_name)

    assert full_names == ["brian cranston", "zach daniel"]

    full_names =
      User
      |> Ash.Query.load(:expr_full_name)
      |> Ash.Query.sort(expr_full_name: :desc)
      |> Ash.read!()
      |> Enum.map(& &1.expr_full_name)

    assert full_names == ["zach daniel", "brian cranston"]
  end

  test "can sort on calculation in paginated read" do
    full_names =
      User
      |> Ash.Query.for_read(:paginated)
      |> Ash.Query.load(full_name_with_salutation: [salutation: "Mr"])
      |> Ash.Query.sort(full_name_with_salutation: {%{salutation: "Mr"}, :asc})
      |> Ash.read!()
      |> Map.get(:results)
      |> Enum.map(& &1.full_name_with_salutation)

    assert full_names == ["Mr brian cranston", "Mr zach daniel"]
  end

  test "the `if` calculation resolves the first expr when true, and the second when false" do
    User
    |> Ash.Changeset.for_create(:create, %{first_name: "bob"})
    |> Ash.create!()

    full_names =
      User
      |> Ash.Query.load(:conditional_full_name)
      |> Ash.read!()
      |> Enum.map(& &1.conditional_full_name)
      |> Enum.sort()

    assert full_names == ["(none)", "brian cranston", "zach daniel"]
  end

  test "the `if` calculation can use the `do` style syntax" do
    User
    |> Ash.Changeset.for_create(:create, %{first_name: "bob"})
    |> Ash.create!()

    full_names =
      User
      |> Ash.Query.load(:conditional_full_name_block)
      |> Ash.read!()
      |> Enum.map(& &1.conditional_full_name_block)
      |> Enum.sort()

    assert full_names == ["(none)", "brian cranston", "zach daniel"]
  end

  test "the `if` calculation can use the `cond` style syntax" do
    User
    |> Ash.Changeset.for_create(:create, %{first_name: "bob"})
    |> Ash.create!()

    full_names =
      User
      |> Ash.Query.load(:conditional_full_name_cond)
      |> Ash.read!()
      |> Enum.map(& &1.conditional_full_name_cond)
      |> Enum.sort()

    assert full_names == ["bob", "brian cranston", "zach daniel"]
  end

  test "expression based calculations can handle lists of fields" do
    User
    |> Ash.Changeset.for_create(:create, %{first_name: "bob"})
    |> Ash.create!()

    full_names =
      User
      |> Ash.Query.load(:string_join_full_name)
      |> Ash.read!()
      |> Enum.map(& &1.string_join_full_name)
      |> Enum.sort()

    assert full_names == ["bob", "brian cranston", "zach daniel"]

    ci_full_names =
      User
      |> Ash.Query.load(:string_join_full_name_ci)
      |> Ash.read!()
      |> Enum.map(&Ash.CiString.value(&1.string_join_full_name_ci))
      |> Enum.sort()

    assert ci_full_names == ["bob", "brian cranston", "zach daniel"]
  end

  test "expression with nested non-nil argument calculation works when using 'if' to check for nils" do
    User
    |> Ash.Changeset.for_create(:create, %{first_name: "bob"})
    |> Ash.create!()

    email_salutations =
      User
      |> Ash.Query.load(email_salutation: [salutation: "Hi"])
      |> Ash.read!()
      |> Enum.map(& &1.email_salutation)
      |> Enum.sort()

    assert email_salutations == ["Hi (none),", "Hi brian cranston,", "Hi zach daniel,"]

    email_salutations =
      User
      |> Ash.Query.load(:email_salutation)
      |> Ash.read!()
      |> Enum.map(& &1.email_salutation)
      |> Enum.sort()

    assert email_salutations == ["Hello,", "Hello,", "Hello,"]
  end

  test "simple expression calculations will be run in memory" do
    user =
      User
      |> Ash.Changeset.for_create(:create, %{first_name: "bob", last_name: "sagat"})
      |> Ash.create!()

    assert "george sagat" ==
             user
             |> Map.put(:first_name, "george")
             |> Ash.load!(:string_join_full_name, reuse_values?: true)
             |> Map.get(:string_join_full_name)
  end

  test "loading calculations with different relationship dependencies won't collide", %{
    user1: %{id: user1_id} = user1
  } do
    User
    |> Ash.Changeset.for_create(:create, %{
      first_name: "chidi",
      last_name: "anagonye",
      special: true
    })
    |> Ash.Changeset.manage_relationship(:best_friend, user1, type: :append_and_remove)
    |> Ash.create!()

    assert %{
             calculations: %{
               names_of_best_friends_of_me: "brian cranston - chidi anagonye",
               names_of_special_best_friends_of_me: "chidi anagonye"
             }
           } =
             User
             |> Ash.Query.filter(id == ^user1_id)
             |> Ash.Query.load_calculation_as(
               :names_of_best_friends_of_me,
               :names_of_special_best_friends_of_me,
               %{
                 only_special: true
               }
             )
             |> Ash.Query.load_calculation_as(
               :names_of_best_friends_of_me,
               :names_of_best_friends_of_me
             )
             |> Ash.read_one!()
  end

  test "loading calculations with different relationship dependencies won't collide, when manually loading one of the deps",
       %{
         user1: %{id: user1_id} = user1
       } do
    User
    |> Ash.Changeset.for_create(:create, %{
      first_name: "chidi",
      last_name: "anagonye",
      special: true
    })
    |> Ash.Changeset.manage_relationship(:best_friend, user1, type: :append_and_remove)
    |> Ash.create!()

    assert %{
             calculations: %{
               names_of_best_friends_of_me: "brian cranston - chidi anagonye",
               names_of_special_best_friends_of_me: "chidi anagonye"
             }
           } =
             User
             |> Ash.Query.filter(id == ^user1_id)
             |> Ash.Query.load(:best_friends_of_me)
             |> Ash.Query.load_calculation_as(
               :names_of_best_friends_of_me,
               :names_of_special_best_friends_of_me,
               %{
                 only_special: true
               }
             )
             |> Ash.Query.load_calculation_as(
               :names_of_best_friends_of_me,
               :names_of_best_friends_of_me
             )
             |> Ash.read_one!()
  end

  describe "a calculation's relationship dependency and a load of the same relationship that reads different records" do
    setup %{user1: user1} do
      User
      |> Ash.Changeset.for_create(:create, %{
        first_name: "chidi",
        last_name: "anagonye",
        special: true
      })
      |> Ash.Changeset.manage_relationship(:best_friend, user1, type: :append_and_remove)
      |> Ash.create!()

      :ok
    end

    test "a limited load does not limit the calculation", %{user1: %{id: user1_id}} do
      assert %{names_of_best_friends_of_me: "brian cranston - chidi anagonye"} =
               user =
               User
               |> Ash.Query.filter(id == ^user1_id)
               |> Ash.Query.load([
                 :names_of_best_friends_of_me,
                 best_friends_of_me: Ash.Query.limit(User, 1)
               ])
               |> Ash.read_one!(authorize?: false)

      assert length(user.best_friends_of_me) == 1
    end

    test "an offset load does not offset the calculation", %{user1: %{id: user1_id}} do
      assert %{names_of_best_friends_of_me: "brian cranston - chidi anagonye"} =
               user =
               User
               |> Ash.Query.filter(id == ^user1_id)
               |> Ash.Query.load([
                 :names_of_best_friends_of_me,
                 best_friends_of_me: Ash.Query.offset(User, 1)
               ])
               |> Ash.read_one!(authorize?: false)

      assert length(user.best_friends_of_me) == 1
    end

    test "a load with a different context does not change the calculation", %{
      user1: %{id: user1_id}
    } do
      assert %{names_of_best_friends_of_me: "brian cranston - chidi anagonye"} =
               user =
               User
               |> Ash.Query.filter(id == ^user1_id)
               |> Ash.Query.load([
                 :names_of_best_friends_of_me,
                 best_friends_of_me: Ash.Query.set_context(User, %{only_special: true})
               ])
               |> Ash.read_one!(authorize?: false)

      assert [%{first_name: "chidi"}] = user.best_friends_of_me
    end

    test "a limited load does not limit the calculation when reusing values", %{
      user1: %{id: user1_id}
    } do
      user =
        User
        |> Ash.Query.filter(id == ^user1_id)
        |> Ash.Query.load(:best_friends_of_me)
        |> Ash.read_one!(authorize?: false)

      assert %{names_of_best_friends_of_me: "brian cranston - chidi anagonye"} =
               user =
               Ash.load!(
                 user,
                 [:names_of_best_friends_of_me, best_friends_of_me: Ash.Query.limit(User, 1)],
                 reuse_values?: true,
                 authorize?: false
               )

      assert length(user.best_friends_of_me) == 1
    end
  end

  test "calculations that depend on many to many relationships will load", %{user2: user2} do
    assert %{
             friends_names: "zach daniel"
           } =
             User
             |> Ash.Query.filter(id == ^user2.id)
             |> Ash.Query.load(:friends_names)
             |> Ash.read_one!()
  end

  test "when already loading a calculation's dependency it is used" do
    full_names =
      User
      |> Ash.Query.load([:full_name, :full_name_plus_full_name])
      |> Ash.read!()
      |> Enum.map(& &1.full_name_plus_full_name)
      |> Enum.sort()

    assert full_names == ["brian cranston brian cranston", "zach daniel zach daniel"]
  end

  test "when already loading a nested calculation dependency, it is used" do
    best_friends_names =
      User
      |> Ash.Query.load([:best_friends_name, best_friend: [:full_name]])
      |> Ash.read!()
      |> Enum.map(& &1.best_friends_name)
      |> Enum.sort()

    assert best_friends_names == [nil, "zach daniel"]
  end

  test "loading a nested aggregate works" do
    best_friends_best_friends_first_names =
      User
      |> Ash.Query.load(:best_friends_best_friends_first_name)
      |> Ash.read!()
      |> Enum.map(& &1.best_friends_best_friends_first_name)
      |> Enum.sort()

    assert best_friends_best_friends_first_names == ["bf: ", "bf: "]
  end

  test "loading a nested aggregate works even when its already being loaded" do
    best_friends_best_friends_first_names =
      User
      |> Ash.Query.load([
        :best_friends_best_friends_first_name,
        best_friend: [best_friend: [:first_name]]
      ])
      |> Ash.read!()
      |> Enum.map(& &1.best_friends_best_friends_first_name)
      |> Enum.sort()

    assert best_friends_best_friends_first_names == ["bf: ", "bf: "]
  end

  test "loading a calculation with selects that loads a calculation with selects works" do
    assert ["brian cranston brian", "zach daniel zach"] ==
             User
             |> Ash.Query.select([])
             |> Ash.Query.load([
               :full_name_plus_first_name
             ])
             |> Ash.read!()
             |> Enum.map(& &1.full_name_plus_first_name)
             |> Enum.sort()
  end

  test "nested calculations that depend on aggregates work" do
    assert [false, false] =
             Actor
             |> Ash.Query.load(:active)
             |> Ash.read!(authorize?: true)
             |> Enum.map(& &1.active)
  end

  test "aggregates using calculations pass actor to calculations", %{
    user1: user,
    actor1: actor,
    admin_role: role
  } do
    user1 = user

    role
    |> Ash.Changeset.for_update(:update, %{}, actor: actor)
    |> Ash.Changeset.manage_relationship(:user, user1, type: :append)
    |> Ash.update!(actor: actor)

    roles = Role |> Ash.Query.load(:user_name) |> Ash.read!(actor: actor)

    zach_role =
      Enum.find(roles, fn role ->
        role.user_name == "zach"
      end)

    assert zach_role.user_name == "zach"

    users =
      User
      |> Ash.Query.select([])
      |> Ash.Query.load([:role_user_name, :role_user_name_from_agg])
      |> Ash.read!(actor: actor)

    zach_user =
      Enum.find(users, fn user ->
        user.id == zach_role.user_id
      end)

    assert zach_user.role_user_name == "zach"
    assert zach_user.role_user_name_from_agg == "zach"
  end

  test "invalid calculation arguments show errors in the query" do
    assert %{valid?: false} =
             User
             |> Ash.Query.load(full_name: %{separator: %{foo: :bar}})
  end

  test "calculation dependencies with conflicting load throughs still receive the appropriate values",
       %{user1: user1} do
    user1
    |> Ash.load!([:say_hello_to_fred, :say_hello_to_george])
  end

  test "calculation dependencies can detect non-loaded nested values", %{user1: user1} do
    greeting =
      user1
      |> Map.update!(:bio, fn bio ->
        %{bio | greeting: "A new value it definitely wasn't before!"}
      end)
      |> Ash.load!([:bio_greeting], reuse_values?: true)
      |> Map.get(:bio_greeting)

    assert greeting == "A new value it definitely wasn't before!"

    greeting =
      user1
      |> Map.update!(:bio, fn bio ->
        %{bio | greeting: %Ash.NotLoaded{}}
      end)
      |> Ash.load!([:bio_greeting], reuse_values?: true)
      |> Map.get(:bio_greeting)

    assert greeting == "Yo!"
  end

  test "calculation dependencies are reused if `reuse_values?` is `true`", %{user1: user1} do
    greeting =
      user1
      |> Map.update!(:bio, fn bio ->
        %{bio | greeting: "A new value it definitely wasn't before!"}
      end)
      |> Ash.load!([:bio_greeting], reuse_values?: true)
      |> Map.get(:bio_greeting)

    assert greeting == "A new value it definitely wasn't before!"
  end

  test "expression calculations that depend on runtime calculations work", %{user1: user1} do
    assert [%{full_name_with_select_plus_something: "zach daniel_something"}] =
             User
             |> Ash.Query.filter(id == ^user1.id)
             |> Ash.Query.load(:full_name_with_select_plus_something)
             |> Ash.read!()
  end

  test "calculations that extract metadata will be loaded as a dependency of the concat calculation",
       %{user1: user1} do
    assert "example metadataexample metadata" ==
             user1
             |> Ash.load!(:metadata_plus_metadata)
             |> Map.get(:metadata_plus_metadata)
  end

  test "metadata is persisted after an update", %{user1: user1} do
    assert %{example_metadata: "example metadata"} =
             user1.__metadata__

    assert %{example_metadata: "example metadata"} =
             user1
             |> Ash.Changeset.for_update(:update, %{first_name: "something new"})
             |> Ash.update!()
             |> Map.get(:__metadata__)
  end

  test "arguments can be referenced in calculations", %{user1: user1} do
    user1_id = user1.id

    assert [%{id: ^user1_id}] =
             User
             |> Ash.Query.filter(full_name(separator: first_name) == "zachzachdaniel")
             |> Ash.read!()
  end

  test "loads private relationships", %{user1: user1} do
    product =
      Product
      |> Ash.Changeset.for_create(:create, %{name: "SuperFoo3000", user_id: user1.id})
      |> Ash.create!()

    warranty =
      Warranty
      |> Ash.Changeset.for_create(:create, %{product_id: product.id})
      |> Ash.create!()

    assert %{user_first_name: "zach"} = Ash.load!(warranty, :user_first_name)
  end

  test "applies strict_loads? also to nested relationships", %{user1: user1} do
    product =
      Product
      |> Ash.Changeset.for_create(:create, %{name: "SuperFoo3000", user_id: user1.id})
      |> Ash.create!()

    warranty =
      Warranty
      |> Ash.Changeset.for_create(:create, %{product_id: product.id})
      |> Ash.create!()

    Ash.load!(warranty, user_first_name: [assert_strict?: true])
  end

  test "loads relationships in nested calculations", %{user1: user1} do
    product =
      Product
      |> Ash.Changeset.for_create(:create, %{name: "SuperFoo3000", user_id: user1.id})
      |> Ash.create!()

    warranty =
      Warranty
      |> Ash.Changeset.for_create(:create, %{product_id: product.id})
      |> Ash.create!()

    assert %{reversed_user_first_name: "hcaz"} = Ash.load!(warranty, :reversed_user_first_name)
  end

  test "doesn't load relationships if there is no need", %{user1: user1} do
    product =
      Product
      |> Ash.Changeset.for_create(:create, %{name: "SuperFoo3000", user_id: user1.id})
      |> Ash.create!()

    warranty =
      Warranty
      |> Ash.Changeset.for_create(:create, %{product_id: product.id})
      |> Ash.create!()

    warranty = %{warranty | product: product}

    Ash.load!(warranty, [user_first_name: [assert_strict?: true]], reuse_values?: false)

    assert_received(:product_read)

    Ash.load!(warranty, [user_first_name: [assert_strict?: true]], reuse_values?: true)
    refute_received(:product_read)
  end

  test "calculations with arguments can be loaded through both in preparations and with load statements" do
    first_result =
      User.start_conversations!("Rebecca",
        load: [said_hello_to: {%{first_name: "Rebecca"}, [:full_name_with_select]}]
      )
      |> hd()

    # Loaded in a preparation in the action
    assert first_result.said_hello_to.full_name == "Rebecca "

    # Loaded with the additional load statement
    assert first_result.said_hello_to.full_name_with_select == "Rebecca "
  end

  test "string interpolation works for non string attributes", %{
    user1: user1,
    admin_role: admin_role
  } do
    assert %{yob_string: "Born in: 1990"} = Ash.load!(user1, :yob_string)
    assert %{active_string: "Is active: false"} = Ash.load!(admin_role, :active_string)
  end

  describe "no_attributes relationships" do
    setup do
      {:ok, grandparent} =
        Grandparent
        |> Ash.Changeset.for_create(:create, %{})
        |> Ash.create()

      {:ok, parent} =
        Parent
        |> Ash.Changeset.for_create(:create, %{grandparent_id: grandparent.id})
        |> Ash.create()

      {:ok, child} =
        Child
        |> Ash.Changeset.for_create(:create, %{parent_id: parent.id})
        |> Ash.create()

      {:ok, toy} =
        Toy
        |> Ash.Changeset.for_create(:create, %{child_id: child.id})
        |> Ash.create()

      %{child: child, parent: parent, grandparent: grandparent, toy: toy}
    end

    test "loading multiple calculations with no_attributes relationship should not raise KeyError",
         %{
           child: child
         } do
      # This should not raise a KeyError - this was the original bug
      result = Ash.load!(child, [:calc_foo, :calc_bar, :calc_baz])

      assert result.calc_foo == "foo"
      assert result.calc_bar == "bar"
      assert result.calc_baz == "baz"
    end

    test "loading calculations separately works", %{child: child} do
      # This works as expected and should continue to work
      result = child |> Ash.load!([:calc_foo, :calc_bar]) |> Ash.load!(:calc_baz)

      assert result.calc_foo == "foo"
      assert result.calc_bar == "bar"
      assert result.calc_baz == "baz"
    end
  end

  defmodule QueryContextsCalc do
    use Ash.Resource.Calculation

    def calculate(records, _opts, context) do
      Enum.map(records, fn _ ->
        Map.take(context.source_context, [:preparation_time, :before_transaction])
      end)
    end
  end

  defmodule PreparationTime do
    use Ash.Resource.Preparation

    require Ash.Query

    @impl Ash.Resource.Preparation
    def prepare(query, _opts, _context) do
      Ash.Query.put_context(query, :preparation_time, "preparation time")
    end
  end

  defmodule BeforeTransaction do
    use Ash.Resource.Preparation

    require Ash.Query

    @impl Ash.Resource.Preparation
    def prepare(query, _opts, _context) do
      Ash.Query.before_transaction(query, fn query ->
        Ash.Query.put_context(query, :before_transaction, "before transaction")
      end)
    end
  end

  defmodule ContextTestPost do
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults([:read, :destroy, create: :*, update: :*])

      read :context_read do
        prepare __MODULE__.Preparations.PreparationTime
        prepare __MODULE__.Preparations.BeforeTransaction
      end
    end

    attributes do
      uuid_v7_primary_key :id
      attribute :title, :string, public?: true
    end

    calculations do
      calculate :query_contexts, :map, Ash.Test.CalculationTest.QueryContextsCalc do
        public?(true)
      end
    end

    defmodule Preparations do
      defmodule PreparationTime do
        use Ash.Resource.Preparation

        require Ash.Query

        @impl Ash.Resource.Preparation
        def prepare(query, _opts, _context) do
          Ash.Query.put_context(query, :preparation_time, "preparation time")
        end
      end

      defmodule BeforeTransaction do
        use Ash.Resource.Preparation

        require Ash.Query

        @impl Ash.Resource.Preparation
        def prepare(query, _opts, _context) do
          Ash.Query.before_transaction(query, fn query ->
            Ash.Query.put_context(query, :before_transaction, "before transaction")
          end)
        end
      end
    end
  end

  test "through relationships with filters load correct friends, and calculations work on the results",
       %{user1: user1, user2: user2} do
    user1 =
      user1
      |> Ash.Changeset.for_update(:update)
      |> Ash.Changeset.manage_relationship(:best_friend, user2, type: :append_and_remove)
      |> Ash.Changeset.manage_relationship(:friends, user2, type: :append_and_remove)
      |> Ash.update!()

    user1 = Ash.load!(user1, [:friends_named_zach, :friends_named_brian])
    user2 = Ash.load!(user2, [:friends_named_zach, :friends_named_brian])

    assert user1.friends_named_zach == []
    assert user2.friends_named_brian == []
    assert [%{first_name: "brian"}] = user1.friends_named_brian
    assert [%{first_name: "zach"} = user1] = user2.friends_named_zach
    assert %{best_friends_name: "brian cranston"} = Ash.load!(user1, :best_friends_name)
  end

  describe "calculation context" do
    setup do
      Ash.Seed.seed!(ContextTestPost, %{title: "First Post"})
      :ok
    end

    test "calculations can access context added in the query at preparation time" do
      result =
        ContextTestPost
        |> Ash.Query.for_read(:context_read, %{}, authorize?: false)
        |> Ash.Query.load([:query_contexts])
        |> Ash.read_one!()

      assert %{preparation_time: "preparation time"} = result.query_contexts
    end

    test "calculations can access context added in before_transaction hooks" do
      result =
        ContextTestPost
        |> Ash.Query.for_read(:context_read, %{}, authorize?: false)
        |> Ash.Query.load([:query_contexts])
        |> Ash.read_one!()

      assert %{before_transaction: "before transaction"} = result.query_contexts
    end
  end

  describe "related calculations merged into one relationship load" do
    setup do
      parent = Ash.Seed.seed!(Parent, %{timezone: "Europe/Berlin"})
      rule = Ash.Seed.seed!(Rule, %{parent_id: parent.id})
      Ash.Seed.seed!(Child, %{parent_id: parent.id, rule_id: rule.id})
      pause = Ash.Seed.seed!(Pause, %{parent_id: parent.id})

      %{parent: parent, pause: pause}
    end

    for authorize? <- [true, false] do
      test "calculations load same-named related calculations through one relationship, authorize?: #{authorize?}",
           %{parent: parent} do
        assert %{one: [1], two: [2]} =
                 Ash.get!(Parent, parent.id, load: [:one, :two], authorize?: unquote(authorize?))

        assert %{one: [1], two: [2]} =
                 Ash.load!(parent, [:one, :two], authorize?: unquote(authorize?))
      end
    end

    test "a related calculation merged into an already loaded relationship gets its nested loads",
         %{parent: parent, pause: pause} do
      loaded =
        Ash.get!(Parent, parent.id,
          load: [:children_pause_ids, children: [:rule]],
          authorize?: false
        )

      assert loaded.children_pause_ids == [[pause.id]]
      assert [%{rule: %Rule{}}] = loaded.children
    end

    test "a dependency renamed to avoid a conflicting calculation is not replaced by an alias to itself",
         %{pause: pause} do
      # `todos` is a dependency of `forwarded_todos`, and its own dependency
      # `window(with_pauses?: true)` is renamed because `window` is loaded with other arguments
      child = Ash.read_one!(Child, load: [:forwarded_todos, window: [with_pauses?: false]])

      assert child.window == %{timezone: "Europe/Berlin", pauses: nil}
      assert child.forwarded_todos == %{timezone: "Europe/Berlin", pauses: [pause.id]}
    end

    test "related calculations load a shared calculation with different arguments",
         %{parent: parent, pause: pause} do
      loaded = Ash.get!(Parent, parent.id, load: [:timetable, :todos], authorize?: false)

      assert loaded.timetable == [%{timezone: "Europe/Berlin", pauses: nil}]
      assert loaded.todos == [%{timezone: "Europe/Berlin", pauses: [pause.id]}]
    end

    for authorize? <- [true, false] do
      test "related calculations load one nested relationship with different queries, authorize?: #{authorize?}",
           %{parent: parent} do
        Ash.Seed.seed!(Pause, %{parent_id: parent.id, month: 1})
        Ash.Seed.seed!(Pause, %{parent_id: parent.id, month: 6})

        loaded =
          Ash.get!(Parent, parent.id,
            load: [:children_pause_months_since_jan, :children_pause_months_since_jun],
            authorize?: unquote(authorize?)
          )

        assert loaded.children_pause_months_since_jan == [[1, 6]]
        assert loaded.children_pause_months_since_jun == [[6]]
      end

      test "related calculations load one nested relationship with different queries through a loaded relationship, authorize?: #{authorize?}",
           %{parent: parent} do
        Ash.Seed.seed!(Pause, %{parent_id: parent.id, month: 1})
        Ash.Seed.seed!(Pause, %{parent_id: parent.id, month: 6})

        parent = Ash.get!(Parent, parent.id, load: [children: :rule], authorize?: false)

        loaded =
          Ash.load!(parent, [:children_pause_months_since_jan, :children_pause_months_since_jun],
            reuse_values?: true,
            authorize?: unquote(authorize?)
          )

        assert loaded.children_pause_months_since_jan == [[1, 6]]
        assert loaded.children_pause_months_since_jun == [[6]]
      end
    end
  end
end
