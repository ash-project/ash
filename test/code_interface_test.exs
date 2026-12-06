# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.CodeInterfaceTest do
  @moduledoc false
  use ExUnit.Case, async: true

  doctest Ash.CodeInterface, import: true

  alias Ash.Test.Domain, as: Domain

  defmodule Notifier do
    use Ash.Notifier

    def notify(notification) do
      send(Application.get_env(__MODULE__, :notifier_test_pid), {:notification, notification})
      :ok
    end
  end

  defmodule NonStreamable do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets, notifiers: [Notifier]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
    end

    actions do
      defaults create: [:name]

      update :update do
        primary? true
        require_atomic? false
        accept [:name]

        change fn changeset, _ ->
          changeset
        end
      end

      read :read do
        primary? true
      end
    end

    code_interface do
      define :update
    end
  end

  defmodule User do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets, notifiers: [Notifier]

    ets do
      private?(true)
    end

    code_interface do
      define :get_user, action: :read, get_by: :id
      define :get_user_safely, action: :read, get_by: :id, not_found_error?: false
      define :get_user_by_first_name, action: :read, get_by: :first_name
      define :update_user_by_id, action: :update, get_by: :id, get?: true
      define :destroy_user_by_id, action: :destroy, get_by: :id
      define :read_users, action: :read
      define :get_by_id, action: :by_id, get?: true, args: [:id]
      define :update_by_id, action: :update_by_id_without_filter, get?: true, args: [:id]
      define :destroy_by_id, action: :destroy_by_id_without_filter, get?: true, args: [:id]
      define :create, args: [{:optional, :first_name}]
      define :insert, action: :create
      define :hello, args: [:name]
      define :user_exists?, args: [:first_name]

      define :update_by_id_map do
        action :update_by_id_without_filter
        get? true
        args [:map]

        custom_input :map, :map do
          transform to: :id, using: &Map.fetch!(&1, :id)
        end
      end

      define :hello_excluded do
        action :hello
        exclude_inputs([:name])
      end

      define :hello_to_user do
        action :hello
        args [:user]

        custom_input :user, :map do
          allow_nil? false
          transform to: :name, using: &Map.fetch!(&1, :name)
        end
      end

      define :hello_actor_with_default,
        default_options: [actor: %{name: "William Shatner"}],
        action: :hello_actor

      define :hello_actor_with_function_default,
        default_options: fn ->
          [actor: %{name: "Dynamic Actor at #{DateTime.utc_now() |> DateTime.to_iso8601()}"}]
        end,
        action: :hello_actor

      define :get_user_with_invalid_load,
        default_options: [load: [[invalid: :load]]],
        action: :read,
        get_by: :id

      define :hello_actor
      define :create_with_map, args: [:map]
      define :update_with_map, args: [:map]

      define :bulk_create, action: :create
      define :update, action: :update
      define :destroy, action: :destroy
      define :create_with_private, action: :create_with_private
      define :update_with_private, action: :update_with_private
      define :atomic_update_with_private, action: :atomic_update_with_private
      define :assign_with_private, action: :assign_with_private
      define :destroy_with_private, action: :destroy_with_private
      define :soft_destroy_with_private, action: :soft_destroy_with_private

      define_calculation(:full_name, args: [:first_name, :last_name])

      define_calculation(:full_name_excluded,
        exclude_inputs: [:first_name],
        calculation: :full_name
      )

      define_calculation(:full_name_opt,
        calculation: :full_name,
        args: [:first_name, :last_name, {:optional, :separator}]
      )

      define_calculation(:full_name_record, calculation: :full_name, args: [:_record])

      define_calculation(:full_name_functional_record,
        calculation: :full_name_functional,
        args: [:_record]
      )
    end

    actions do
      default_accept :*

      read :read do
        primary? true
        pagination keyset?: true, required?: false
      end

      create :create

      create :create_with_map do
        argument :map, :map, allow_nil?: false
      end

      update :update

      update :update_with_map do
        argument :map, :map, allow_nil?: false
      end

      destroy :destroy

      read :by_id do
        argument :id, :uuid, allow_nil?: false

        filter expr(id == ^arg(:id))
      end

      update :update_by_id_without_filter do
        argument :id, :string, allow_nil?: false
        # missing filter
      end

      destroy :destroy_by_id_without_filter do
        argument :id, :string, allow_nil?: false
        # missing filter
      end

      action :hello, :string do
        argument :name, :string, allow_nil?: false

        run(fn input, _ ->
          {:ok, "Hello #{input.arguments.name}"}
        end)
      end

      action :user_exists?, :boolean do
        argument :first_name, :string, allow_nil?: false

        run fn input, _ ->
          exists =
            User
            |> Ash.Query.filter_input(first_name: input.arguments.first_name)
            |> Ash.exists?()

          {:ok, exists}
        end
      end

      action :hello_actor, :string do
        run(fn input, context ->
          {:ok, "Hello, #{context.actor.name}."}
        end)
      end

      create :create_with_private do
        argument :private_tag, :string, allow_nil?: false, public?: false
        accept [:first_name, :last_name]

        change fn changeset, _ ->
          Ash.Changeset.change_attribute(
            changeset,
            :last_name,
            "#{changeset.arguments.private_tag}_tagged"
          )
        end
      end

      update :update_with_private do
        require_atomic? false
        argument :private_flag, :string, allow_nil?: false, public?: false
        accept [:first_name, :last_name]

        change fn changeset, _ ->
          Ash.Changeset.change_attribute(
            changeset,
            :last_name,
            "#{changeset.arguments.private_flag}_flagged"
          )
        end
      end

      update :atomic_update_with_private do
        require_atomic? false
        argument :private_flag, :string, allow_nil?: false, public?: false
        accept [:first_name, :last_name]

        change atomic_update(:last_name, expr(^arg(:private_flag) <> "_flagged"))
      end

      update :assign_with_private do
        argument :trigger_side_effect?, :boolean,
          allow_nil?: false,
          public?: false,
          default: true

        accept [:first_name]

        change set_attribute(:last_name, "side_effect") do
          where argument_equals(:trigger_side_effect?, true)
        end
      end

      destroy :destroy_with_private do
        argument :private_reason, :string, allow_nil?: false, public?: false
        accept []
      end

      destroy :soft_destroy_with_private do
        require_atomic? false
        soft? true
        argument :private_reason, :string, allow_nil?: false, public?: false
        accept []

        change fn changeset, _ ->
          changeset
          |> Ash.Changeset.change_attribute(:deleted_at, DateTime.utc_now())
          |> Ash.Changeset.change_attribute(
            :last_name,
            "soft_destroyed_by_#{changeset.arguments.private_reason}"
          )
        end
      end
    end

    calculations do
      calculate :full_name, :string, expr(first_name <> ^arg(:separator) <> last_name) do
        public?(true)

        argument :separator, :string,
          default: " ",
          allow_nil?: false,
          constraints: [allow_empty?: true, trim?: false]
      end

      calculate :full_name_functional,
                :string,
                fn records, _ ->
                  Enum.map(records, fn record ->
                    record.first_name <> " " <> record.last_name
                  end)
                end,
                load: [:first_name, :last_name]
    end

    attributes do
      uuid_primary_key :id

      attribute :first_name, :string do
        public?(true)
        allow_nil? false
        default "fred"
      end

      attribute :last_name, :string do
        public?(true)
      end

      attribute :deleted_at, :utc_datetime do
        public?(true)
      end
    end
  end

  defmodule Domain do
    use Ash.Domain

    resources do
      resource User do
        define :get_user, action: :read, get_by: :id

        define :hello_to_user do
          action :hello
          args [:user]

          custom_input :user, :map do
            allow_nil? false
            transform to: :name, using: &Map.fetch!(&1, :name)
          end
        end

        define_calculation(:full_name, args: [:first_name, :last_name])
      end
    end
  end

  defmodule HandBuilt do
    @moduledoc false
    # Interfaces built by hand rather than by the `code_interface` DSL. Their `get?`
    # and `not_found_error?` are `nil`, where the DSL always sets a boolean.
    require Ash.CodeInterface

    Ash.CodeInterface.define_interface(Ash.Test.Domain, User, [
      %Ash.Resource.Interface{name: :list, action: :read},
      %Ash.Resource.Interface{name: :rename, action: :update},
      %Ash.Resource.Interface{
        name: :rename_keeping_first_name,
        action: :update,
        exclude_inputs: [:first_name]
      },
      %Ash.Resource.Interface{name: :remove, action: :destroy},
      %Ash.Resource.Interface{
        name: :auth_only,
        action: :read,
        functions: [:can?],
        exclude_inputs: nil
      }
    ])
  end

  @context %{test: "value"}

  setup do
    Application.put_env(Notifier, :notifier_test_pid, self())

    :ok
  end

  # The `{module, function, arity}` of each frame in the stacktrace of what `fun` raises.
  defp frames_of_raise(fun) do
    fun.()
  rescue
    _ ->
      for {module, function, arity, _location} <- __STACKTRACE__ do
        {module, function, arity}
      end
  else
    result -> flunk("expected an exception, got: #{inspect(result)}")
  end

  test "generated functions record the line of their `define`" do
    # `mix test` compiles without debug info, which holds the recorded locations.
    debug_info = Code.get_compiler_option(:debug_info)
    Code.put_compiler_option(:debug_info, true)

    compiled =
      try do
        Code.compile_string("""
        defmodule Ash.Test.CodeInterfaceTest.DefineLine do
          use Ash.Resource, domain: Ash.Test.Domain, data_layer: Ash.DataLayer.Ets

          attributes do
            uuid_primary_key :id
          end

          actions do
            defaults [:read, create: []]
          end

          code_interface do
            define :list, action: :read
            define :create
          end
        end
        """)
      after
        Code.put_compiler_option(:debug_info, debug_info)
      end

    {module, binary} = List.keyfind(compiled, Ash.Test.CodeInterfaceTest.DefineLine, 0)

    {:ok, {_, [debug_info: {:debug_info_v1, backend, data}]}} =
      :beam_lib.chunks(binary, [:debug_info])

    {:ok, %{definitions: definitions}} = backend.debug_info(:elixir_v1, module, data, [])
    metas = Map.new(definitions, fn {fun_arity, _kind, meta, _clauses} -> {fun_arity, meta} end)

    assert metas[{:list!, 0}][:line] == 13
    assert metas[{:list, 1}][:line] == 13
    assert metas[{:create!, 0}][:line] == 14
    assert metas[{:can_create?, 1}][:line] == 14

    # The file, and with it every line in the body and in stacktraces, stays Ash's.
    {file, _line} = metas[{:create!, 0}][:file]
    assert String.ends_with?(file, "lib/ash/code_interface.ex")
  end

  describe "exclude_inputs" do
    test "raises an error when used" do
      assert_raise ArgumentError,
                   ~r/`name` not accepted by Ash\.Test\.CodeInterfaceTest\.User\.hello_excluded\/2/,
                   fn -> User.hello_excluded(%{name: "fred"}) end

      assert_raise ArgumentError,
                   ~r/`first_name` not accepted by Ash\.Test\.CodeInterfaceTest\.User\.full_name\/1/,
                   fn ->
                     User.full_name_excluded!(args: %{first_name: "Zach"})
                   end
    end
  end

  describe "custom_input" do
    test "exclude inputs from required positional arguments" do
      assert_raise ArgumentError, ~r/`name` not accepted/, fn ->
        User.hello_to_user(%{name: "name"}, %{name: "name"})
      end

      assert_raise ArgumentError, ~r/`name` not accepted/, fn ->
        Domain.hello_to_user(%{name: "name"}, %{name: "name"})
      end
    end

    test "are validated" do
      assert_raise Ash.Error.Invalid, ~r/custom_input user is required/, fn ->
        User.hello_to_user!(nil)
      end

      assert_raise Ash.Error.Invalid, ~r/custom_input user is required/, fn ->
        Domain.hello_to_user!(nil)
      end

      assert_raise Ash.Error.Invalid, ~r/Invalid value provided for map: is invalid/, fn ->
        User.update_by_id_map!(10)
      end

      assert_raise Ash.Error.Invalid, ~r/custom_input user is required/, fn ->
        Domain.hello_to_user!(nil)
      end
    end

    test "are suppled and transformed" do
      assert "Hello name" == User.hello_to_user!(%{name: "name"})
      assert "Hello name" == Domain.hello_to_user!(%{name: "name"})
    end
  end

  describe "stacktraces" do
    test "include the generated function when its inputs are rejected" do
      rejected = %{name: "fred"}

      for {frame, fun} <- [
            {{User, :hello_excluded, 2}, fn -> User.hello_excluded(rejected) end},
            {{User, :hello_excluded!, 2}, fn -> User.hello_excluded!(rejected) end},
            {{User, :input_to_hello_excluded, 2},
             fn -> User.input_to_hello_excluded(rejected) end},
            {{User, :can_hello_excluded, 3}, fn -> User.can_hello_excluded(nil, rejected) end},
            {{User, :can_hello_excluded?, 3}, fn -> User.can_hello_excluded?(nil, rejected) end},
            # With a positional argument, and defined on a domain.
            {{User, :hello_to_user, 3}, fn -> User.hello_to_user(rejected, rejected) end},
            {{Domain, :hello_to_user!, 3}, fn -> Domain.hello_to_user!(rejected, rejected) end}
          ] do
        assert frame in frames_of_raise(fun)
      end
    end

    test "include the generated function when its subject cannot be built" do
      assert {User, :read_users!, 2} in frames_of_raise(fn ->
               User.read_users!(query: :not_a_query)
             end)
    end

    test "include the generated function when the action raises" do
      id = Ash.UUID.generate()

      for {frame, fun} <- [
            {{User, :get_user!, 3}, fn -> User.get_user!(id) end},
            {{Domain, :get_user!, 3}, fn -> Domain.get_user!(id) end},
            {{User, :update_user_by_id!, 3}, fn -> User.update_user_by_id!(id, %{}) end},
            {{User, :destroy_user_by_id!, 3}, fn -> User.destroy_user_by_id!(id) end}
          ] do
        assert frame in frames_of_raise(fun)
      end
    end
  end

  describe "interfaces built without the DSL" do
    test "read interfaces whose `get?` is `nil` return lists" do
      %{id: id} = User.create!("bob")

      assert {:ok, [%User{id: ^id}]} = HandBuilt.list()
      assert [%User{id: ^id}] = HandBuilt.list!()
      assert %Ash.Query{action: %{name: :read}} = HandBuilt.query_to_list()
      assert HandBuilt.can_list?(nil)
    end

    test "update and destroy interfaces whose `get?` is `nil` take a record or an id" do
      bob = User.create!("bob")
      fred = User.create!("fred")

      assert {:ok, %User{first_name: "robert"}} = HandBuilt.rename(bob, %{first_name: "robert"})
      assert %User{first_name: "rob"} = HandBuilt.rename!(bob.id, %{first_name: "rob"})
      assert HandBuilt.can_rename?(nil, bob)

      assert :ok = HandBuilt.remove(bob)
      assert :ok = HandBuilt.remove!(fred.id)
      assert [] = HandBuilt.list!()
    end

    test "option hints name the module that defines the interface" do
      bob = User.create!("bob")

      error =
        assert_raise Spark.Options.ValidationError, fn ->
          HandBuilt.rename(bob, first_name: "fred")
        end

      assert Exception.message(error) =~ "Ash.Test.CodeInterfaceTest.HandBuilt.rename/3"
    end

    test "authorization helpers accept `exclude_inputs: nil`" do
      assert HandBuilt.can_auth_only?(nil)
    end

    test "rejected inputs name the interface with its full arity" do
      bob = User.create!("bob")
      message = ~r/`first_name` not accepted by .*User\.rename_keeping_first_name\/3/

      assert_raise ArgumentError, message, fn ->
        HandBuilt.rename_keeping_first_name(bob, %{first_name: "robert"})
      end

      assert_raise ArgumentError, message, fn ->
        HandBuilt.can_rename_keeping_first_name?(nil, bob, %{first_name: "robert"})
      end
    end
  end

  describe "generic actions" do
    test "can be invoked" do
      assert "Hello fred" == User.hello!("fred")
      assert {:ok, "Hello george"} == User.hello("george")
    end

    test "have a helper method to produce inputs" do
      assert %Ash.ActionInput{action: %{name: :hello}, params: %{name: "bob"}} =
               User.input_to_hello("bob")
    end

    test "have a helper to test authorization" do
      assert {:ok, true} == User.can_hello(nil, "fred")
      assert User.can_hello?(nil, "fred")
    end
  end

  describe "predicate code interfaces" do
    test "?-suffixed interfaces return a bare boolean" do
      User.create!("alice")

      assert User.user_exists?("alice") == true
      assert User.user_exists?("brian") == false
    end

    test "?-suffixed interfaces do not return ok/error tuples" do
      User.create!("alice")

      refute match?({:ok, _}, User.user_exists?("alice"))
      refute match?({:error, _}, User.user_exists?("brian"))
    end

    test "?-suffixed interfaces generate a tuple-returning function without ?" do
      User.create!("alice")

      assert User.user_exists("alice") == {:ok, true}
      assert User.user_exists("brian") == {:ok, false}
    end

    test "?-suffixed interfaces do not generate a ! variant" do
      assert function_exported?(User, :user_exists, 1)
      assert function_exported?(User, :user_exists?, 1)
      refute function_exported?(User, :user_exists!, 1)
      refute function_exported?(User, :"user_exists?!", 1)
    end

    test "option hints name the function that was called" do
      for {name, fun} <- [
            {"user_exists/3", fn -> User.user_exists("alice", first_name: "alice") end},
            {"user_exists?/3", fn -> User.user_exists?("alice", first_name: "alice") end},
            {"input_to_user_exists?/3",
             fn -> User.input_to_user_exists?("alice", first_name: "alice") end}
          ] do
        error = assert_raise Spark.Options.ValidationError, fun

        assert Exception.message(error) =~
                 "given as an option to `Ash.Test.CodeInterfaceTest.User.#{name}`"
      end
    end

    test "authorization helpers do not double the question mark" do
      assert function_exported?(User, :can_user_exists?, 2)
      refute function_exported?(User, :"can_user_exists??", 2)

      assert {:ok, true} == User.can_user_exists(nil, "alice")
      assert User.can_user_exists?(nil, "alice") == true
    end
  end

  describe "read actions" do
    test "have a helper methods to produce queries" do
      assert %Ash.Query{action: %{name: :read}} = User.query_to_read_users()
      assert %Ash.Query{action: %{name: :by_id}} = User.query_to_get_by_id("some uuid")
    end

    test "results can be sorted" do
      User.create!("bob")
      User.create!("cob")

      assert [%{first_name: "bob"}, %{first_name: "cob"}] =
               User.read_users!(query: [sort: [first_name: :asc]], authorize?: false)

      assert [%{first_name: "cob"}, %{first_name: "bob"}] =
               User.read_users!(query: [sort: [first_name: :desc]], authorize?: false)
    end

    test "results can be streamed" do
      User.create!("bob")
      User.create!("cob")

      assert [%{first_name: "bob"}, %{first_name: "cob"}] =
               User.read_users!(
                 query: [sort: [first_name: :asc]],
                 authorize?: false,
                 stream?: true
               )
               |> Enum.to_list()

      assert [%{first_name: "bob"}, %{first_name: "cob"}] =
               User.read_users!(
                 query: [sort: [first_name: :asc]],
                 authorize?: false,
                 stream?: true,
                 stream_options: [batch_size: 1]
               )
               |> Enum.to_list()
    end

    test "have a helper to test authorization" do
      assert {:ok, true} == User.can_read_users(nil)
      assert {:ok, true} == User.can_get_by_id(nil, "some uuid")
      assert User.can_read_users?(nil)
      assert User.can_get_by_id?(nil, "some uuid")
    end
  end

  describe "code interface get_by validation" do
    test "validates lookup values like action get_by before filtering" do
      invalid_id = "not a uuid"

      query = User.query_to_get_user(invalid_id)

      assert [%Ash.Error.Query.InvalidArgument{field: :id, message: "is invalid"}] =
               query.errors

      assert {:error, %Ash.Error.Invalid{errors: [%Ash.Error.Query.InvalidArgument{field: :id}]}} =
               User.get_user(invalid_id)

      assert_raise Ash.Error.Invalid, fn ->
        User.get_user!(invalid_id)
      end

      by_id_query = Ash.Query.for_read(User, :by_id, %{id: invalid_id})

      assert [%Ash.Error.Query.InvalidArgument{field: :id}] = by_id_query.errors
    end
  end

  describe "read get actions" do
    test "raise on not found by default" do
      assert_raise Ash.Error.Invalid, ~r/not found/, fn ->
        User.get_user!(Ash.UUID.generate())
      end

      assert_raise Ash.Error.Invalid, ~r/not found/, fn ->
        Domain.get_user!(Ash.UUID.generate())
      end
    end

    test "do not raise on not found if were defined with `not_found_error?: false`" do
      assert nil == User.get_user_safely!(Ash.UUID.generate())
    end

    test "do not raise on not found if option `not_found_error?: false` is passed" do
      assert nil == User.get_user!(Ash.UUID.generate(), not_found_error?: false)
      assert nil == Domain.get_user!(Ash.UUID.generate(), not_found_error?: false)
      assert nil == User.get_user_safely!(Ash.UUID.generate(), not_found_error?: false)
    end

    test "raise on not found if option `not_found_error?: true` is passed" do
      assert_raise Ash.Error.Invalid, ~r/not found/, fn ->
        User.get_user_safely!(Ash.UUID.generate(), not_found_error?: true)
      end
    end

    test "can take a @context options" do
      assert {:ok, nil} ==
               User.get_user(Ash.UUID.generate(), not_found_error?: false, context: @context)

      assert nil ==
               User.get_user!(Ash.UUID.generate(), not_found_error?: false, context: @context)
    end
  end

  describe "get_by casting" do
    test "invalid values for get_by error like action arguments do" do
      assert_raise Ash.Error.Invalid, ~r/Invalid value provided for id: is invalid/, fn ->
        User.get_user!("not a uuid")
      end

      assert_raise Ash.Error.Invalid, ~r/Invalid value provided for id: is invalid/, fn ->
        Domain.get_user!("not a uuid")
      end
    end

    test "invalid values for get_by return `InvalidArgument` errors, not `InvalidFilterValue`" do
      assert {:error, %Ash.Error.Invalid{errors: [error]}} = User.get_user("not a uuid")
      assert %Ash.Error.Query.InvalidArgument{} = error
      assert error.field == :id
      assert error.value == "not a uuid"
      assert error.message == "is invalid"
    end

    test "valid values for get_by still match records" do
      user = User.create!("fred", context: @context)

      assert User.get_user!(user.id).id == user.id
      assert {:ok, %{id: id}} = User.get_user(user.id)
      assert id == user.id
    end

    test "values castable to the field type still work" do
      User.create!("fred", context: @context)
      assert %User{first_name: "fred"} = User.get_user_by_first_name!("fred")
    end

    test "update interfaces with get_by cast values" do
      user = User.create!("fred", context: @context)

      assert {:error, %Ash.Error.Invalid{errors: [%Ash.Error.Query.InvalidArgument{} = error]}} =
               User.update_user_by_id("not a uuid", %{first_name: "bob_updated"})

      assert error.field == :id

      assert %User{first_name: "bob_updated"} =
               User.update_user_by_id!(user.id, %{first_name: "bob_updated"})
    end

    test "destroy interfaces with get_by cast values" do
      user = User.create!("fred", context: @context)

      assert {:error, %Ash.Error.Invalid{errors: [%Ash.Error.Query.InvalidArgument{} = error]}} =
               User.destroy_user_by_id("not a uuid")

      assert error.field == :id

      assert :ok = User.destroy_user_by_id!(user.id)
    end
  end

  describe "create actions" do
    test "have a helper methods to produce changeset" do
      assert %Ash.Changeset{action: %{name: :create}, attributes: %{first_name: "fred"}} =
               User.changeset_to_create()

      assert %Ash.Changeset{action: %{name: :create}, attributes: %{first_name: "bob"}} =
               User.changeset_to_create("bob")
    end

    test "can handle when a map is provided as an argument value" do
      User.create_with_map!(%{some_random_key: 10})
    end

    test "have a helper to test authorization" do
      assert {:ok, true} == User.can_create(nil)
      assert {:ok, true} == User.can_create(nil, "bob")
      assert User.can_create?(nil)
      assert User.can_create?(nil, "bob")
    end

    test "can take a @context options" do
      assert {:ok, _record} = User.create("bob", context: @context)
      assert _record = User.create!("bob", context: @context)
    end

    test "bulk_create can take a @context options" do
      assert %Ash.BulkResult{status: :success} =
               User.bulk_create([%{first_name: "bob"}, %{first_name: "other_bob"}],
                 context: @context
               )
    end

    test "bulk_create can be take an empty list" do
      assert_raise ArgumentError, ~r/Cannot provide an empty list for params/, fn ->
        # Note, this is an unfortunately required breaking change
        # We can't tell the difference between an empty set of inputs to create one record w/o inputs
        # and an empty list to create no records as a bulk action
        User.bulk_create!([])
      end

      assert %Ash.BulkResult{status: :success} = User.bulk_create!([], [])
    end

    test "create code interface adds a hint when params are passed as a lone keyword list" do
      error =
        assert_raise Spark.Options.ValidationError, fn ->
          User.insert(first_name: "fred")
        end

      message = Exception.message(error)
      assert message =~ "unknown options"
      assert message =~ "`:first_name` is an input"
      assert message =~ "Ash.Test.CodeInterfaceTest.User.insert/2"
      assert message =~ "Ash.Test.CodeInterfaceTest.User.insert(%{:first_name => value}, [])"
      assert message =~ "Pass inputs as a map in the params argument"
      assert message =~ "Hint:"
    end

    test "bang create code interface hint uses the bang function name" do
      error =
        assert_raise Spark.Options.ValidationError, fn ->
          User.insert!(first_name: "fred")
        end

      message = Exception.message(error)
      assert message =~ "unknown options"
      assert message =~ "`:first_name` is an input"
      assert message =~ "Ash.Test.CodeInterfaceTest.User.insert!/2"
      assert message =~ "Ash.Test.CodeInterfaceTest.User.insert!(%{:first_name => value}, [])"
      assert message =~ "Hint:"
    end

    test "create code interface does not add a hint for non-input unknown options" do
      error =
        assert_raise Spark.Options.ValidationError, fn ->
          User.insert(not_an_input: true)
        end

      message = Exception.message(error)
      assert message =~ "unknown options"
      refute message =~ "Hint:"
      refute message =~ "Pass inputs as a map in the params argument"
    end
  end

  describe "update actions" do
    test "have a helper methods to produce changeset" do
      bob = User.create!("bob", context: @context)

      assert %Ash.Changeset{action: %{name: :update}, attributes: %{first_name: "fred"}} =
               User.changeset_to_update(bob, %{first_name: "fred"})
    end

    test "can handle when a map is provided as an argument value" do
      bob = User.create!("bob", context: @context)
      User.update_with_map!(bob, %{some_random_key: 10})
    end

    test "can take a @context options" do
      bob = User.create!("bob", context: @context)

      assert {:ok, _record} = User.update(bob, %{first_name: "bob_updated"}, context: @context)
      assert _record = User.update!(bob, %{first_name: "bob_updated"}, context: @context)
    end

    test "update code interface hint includes the record argument" do
      bob = User.create!("bob", context: @context)

      error =
        assert_raise Spark.Options.ValidationError, fn ->
          User.update(bob, first_name: "fred")
        end

      message = Exception.message(error)
      assert message =~ "unknown options"
      assert message =~ "`:first_name` is an input"
      assert message =~ "Ash.Test.CodeInterfaceTest.User.update/3"

      assert message =~
               "Ash.Test.CodeInterfaceTest.User.update(record, %{:first_name => value}, [])"

      assert message =~ "Hint:"
    end

    test "can take a query" do
      bob = User.create!("bob", context: @context)
      require Ash.Query

      User
      |> Ash.Query.filter(id == ^bob.id)
      |> User.update!(%{first_name: "bob_updated"})
    end

    test "non-streamable actions can be used when limit: 1" do
      record =
        NonStreamable
        |> Ash.create!(%{name: "name"})

      record.id
      |> NonStreamable.update!(%{name: "new name"})
    end

    test "can take an id" do
      bob = User.create!("bob", context: @context)
      require Ash.Query

      assert_received {:notification, %Ash.Notifier.Notification{}}

      bob = User.update!(bob.id, %{first_name: "bob_updated"})

      assert bob.first_name == "bob_updated"

      assert_received {:notification,
                       %Ash.Notifier.Notification{resource: User, action: %{name: :update}}}
    end

    test "bulk update can take a @context options" do
      bob1 = User.create!("bob", context: @context)
      bob2 = User.create!("bob", context: @context)

      assert %Ash.BulkResult{status: :success} =
               User.update([bob1, bob2], %{first_name: "other_bob"}, context: @context)

      assert result =
               User.update!([bob1, bob2], %{first_name: "different_bob"},
                 context: @context,
                 bulk_options: [return_records?: true]
               )

      Enum.map(result.records, &assert(&1.first_name == "different_bob"))
    end

    test "bulk update can take an empty list" do
      assert %Ash.BulkResult{status: :success} = User.update([], %{first_name: "other_bob"})
    end

    test "bulk update can take an empty list and keyword params" do
      assert %Ash.BulkResult{status: :success} =
               User.update([], [first_name: "other_bob"], [])
    end
  end

  describe "destroy actions" do
    test "have a helper methods to produce changeset" do
      bob = User.create!("bob", context: @context)

      assert %Ash.Changeset{action: %{name: :destroy}} = User.changeset_to_destroy(bob)
    end

    test "can take a @context options" do
      bob1 = User.create!("bob", context: @context)
      bob2 = User.create!("bob", context: @context)

      assert :ok = User.destroy(bob1, context: @context)
      assert :ok = User.destroy!(bob2, context: @context)
    end

    test "bulk destroy can take a @context options" do
      bob1 = User.create!("bob", context: @context)
      bob2 = User.create!("bob", context: @context)

      assert %Ash.BulkResult{status: :success} = User.destroy([bob1, bob2], context: @context)

      bob3 = User.create!("bob", context: @context)
      bob4 = User.create!("bob", context: @context)

      assert %Ash.BulkResult{status: :success} = User.destroy!([bob3, bob4], context: @context)
    end

    test "bulk destroy can take an id" do
      bob1 = User.create!("bob", context: @context)
      User.destroy!(bob1.id)
    end

    test "bulk destroy can take an empty list" do
      assert %Ash.BulkResult{status: :success} = User.destroy([])
    end
  end

  describe "calculations" do
    test "calculation value can be fetched dynamically" do
      assert {:ok, "Zach Daniel"} =
               Ash.calculate(User, :full_name, refs: %{first_name: "Zach", last_name: "Daniel"})
    end

    test "the same calculation can be fetched with the calculation interface" do
      assert "Zach Daniel" = User.full_name!("Zach", "Daniel")
      assert "Zach Daniel" = Domain.full_name!("Zach", "Daniel")
    end

    test "the same calculation can be fetched with the calculation interface with optional" do
      assert "Zach Daniel" = User.full_name_opt!("Zach", "Daniel")
      assert "Zach-Daniel" = User.full_name_opt!("Zach", "Daniel", "-")
    end

    test "the calculation can accept a record" do
      user =
        User
        |> Ash.Changeset.for_create(:create, %{first_name: "Zach", last_name: "Daniel"})
        |> Ash.create!()

      assert "Zach Daniel" = User.full_name_record!(user)
      assert "Zach Daniel" = User.full_name_functional_record!(user)
    end
  end

  test "get_by! adds the proper arguments and filters" do
    user =
      User
      |> Ash.Changeset.for_create(:create, %{first_name: "ted", last_name: "Danson"})
      |> Ash.create!()

    assert User.get_by_id!(user.id).id == user.id

    assert {:ok, user} = User.get_by_id(user.id)
    assert user.id == user.id
  end

  test "update/destroy returns error for get? true and missing filter" do
    user =
      User
      |> Ash.Changeset.for_create(:create, %{first_name: "ted", last_name: "Danson"})
      |> Ash.create!()

    User
    |> Ash.Changeset.for_create(:create, %{first_name: "fred", last_name: "Danson"})
    |> Ash.create!()

    assert_raise Ash.Error.Invalid, fn ->
      User.update_by_id!(user.id, %{})
    end

    assert_raise Ash.Error.Invalid, fn ->
      User.destroy_by_id!(user.id, %{})
    end
  end

  test "update/destroy with `get? true` work with `can_`" do
    user =
      User
      |> Ash.Changeset.for_create(:create, %{first_name: "ted", last_name: "Danson"})
      |> Ash.create!()

    User
    |> Ash.Changeset.for_create(:create, %{first_name: "fred", last_name: "Danson"})
    |> Ash.create!()

    assert User.can_update_by_id?(user, user.id, %{})
    assert User.can_destroy_by_id?(user, user.id, %{})
  end

  test "optional arguments are optional" do
    assert User.create!().first_name == "fred"
    assert User.create!("joe").first_name == "joe"
  end

  test "it handles keyword inputs properly" do
    assert {:ok, %{last_name: "weasley"}} =
             User.create("fred", [last_name: "weasley"], actor: nil)

    assert %{last_name: "weasley"} = User.create!("fred", [last_name: "weasley"], actor: nil)
  end

  test "default options" do
    assert "Hello, Leonard Nimoy." =
             User.hello_actor_with_default!(actor: %{name: "Leonard Nimoy"})

    assert "Hello, William Shatner." = User.hello_actor_with_default!()
  end

  test "default options with function" do
    assert "Hello, Override Actor." =
             User.hello_actor_with_function_default!(actor: %{name: "Override Actor"})

    result = User.hello_actor_with_function_default!()
    assert result =~ "Hello, Dynamic Actor at "
    # ISO8601 timestamp format contains 'T'
    assert result =~ "T"
    # UTC timestamps end with 'Z'
    assert result =~ "Z"
  end

  test "default options with invalid load returns error" do
    user = User.create!("john")

    assert {:error, %Ash.Error.Invalid{errors: [error]}} =
             User.get_user_with_invalid_load(user.id)

    assert %Ash.Error.Query.InvalidLoad{load: {:invalid, :load}} = error
  end

  test "default options with function are called each time" do
    result1 = User.hello_actor_with_function_default!()
    result2 = User.hello_actor_with_function_default!()

    assert result1 =~ "Hello, Dynamic Actor at "
    assert result2 =~ "Hello, Dynamic Actor at "

    # They should have different timestamps, proving the function was called each time
    refute result1 == result2

    # Test that function-based defaults can still be overridden
    assert "Hello, Override Actor." =
             User.hello_actor_with_function_default!(actor: %{name: "Override Actor"})
  end

  defmodule Scope do
    defstruct [:actor, :tenant, :context]

    defimpl Ash.Scope.ToOpts do
      def get_actor(%{actor: actor}), do: {:ok, actor}
      def get_tenant(%{tenant: tenant}), do: {:ok, tenant}
      def get_context(%{context: context}), do: {:ok, context}
      def get_tracer(_), do: :error
      def get_authorize?(_), do: :error
    end
  end

  defmodule ScopedResource do
    use Ash.Resource,
      domain: Ash.Test.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer],
      primary_read_warning?: false

    ets do
      private? true
    end

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
    end

    code_interface do
      define :create
      define :read
      define :update
      define :destroy
      define :hello
      define :update_by_id, action: :atomic_update, get_by: :id
    end

    policies do
      policy always() do
        access_type :strict
        authorize_if actor_attribute_equals(:allowed?, true)
      end
    end

    actions do
      create :create do
        primary? true
        change &Ash.Test.CodeInterfaceTest.ScopedResource.record_context/2
      end

      read :read do
        primary? true
        prepare &Ash.Test.CodeInterfaceTest.ScopedResource.record_context/2
      end

      update :update do
        require_atomic? false
        change &Ash.Test.CodeInterfaceTest.ScopedResource.record_context/2
      end

      update :atomic_update do
        change set_attribute(:name, actor(:name))
      end

      destroy :destroy do
        require_atomic? false
        change &Ash.Test.CodeInterfaceTest.ScopedResource.record_context/2
      end

      action :hello, :string do
        prepare &Ash.Test.CodeInterfaceTest.ScopedResource.record_context/2
        run fn _, _ -> {:ok, "hello"} end
      end
    end

    def record_context(subject, context) do
      send(
        self(),
        {:prepared, subject.action.name, context.actor, subject.tenant, subject.context}
      )

      subject
    end
  end

  defmodule ContextScope do
    defstruct [:current_user, :org_id, :product_id]

    defimpl Ash.Scope.ToOpts do
      def get_actor(%{current_user: current_user}), do: {:ok, current_user}
      def get_tenant(_), do: {:ok, nil}

      def get_context(%{org_id: org_id, product_id: product_id}),
        do: {:ok, %{shared: %{org_id: org_id, product_id: product_id}}}

      def get_tracer(_), do: :error

      def get_authorize?(_), do: :error
    end
  end

  defmodule LogEvent do
    @moduledoc false
    use Ash.Resource,
      data_layer: Ash.DataLayer.Ets,
      domain: Ash.Test.Domain

    ets do
      private?(true)
    end

    code_interface do
      define :create, args: [:event]
    end

    attributes do
      uuid_primary_key :id
      attribute(:user_id, :uuid, public?: true)
      attribute(:org_id, :uuid, public?: true)
      attribute(:product_id, :integer, public?: true)
      attribute(:event, :string, public?: true)
    end

    actions do
      defaults [:read]

      create :create do
        accept [:event]

        change set_attribute(:user_id, actor(:id))
        change set_attribute(:org_id, context(:org_id))
        change set_attribute(:product_id, context(:product_id))
      end
    end
  end

  defmodule ContextUser do
    @moduledoc false
    use Ash.Resource,
      data_layer: Ash.DataLayer.Ets,
      domain: Ash.Test.Domain

    ets do
      private?(true)
    end

    code_interface do
      define :enable_product, args: [:product_id]
    end

    actions do
      create :create do
        primary? true
        accept [:last_used_product_id]
      end

      update :enable_product do
        require_atomic? false

        argument :product_id, :integer

        change set_attribute(:last_used_product_id, arg(:product_id))

        change after_action(fn changeset, user, context ->
                 LogEvent.create!(
                   "product enabled",
                   scope: context,
                   context: %{
                     shared: %{product_id: Ash.Changeset.get_argument(changeset, :product_id)}
                   }
                 )

                 {:ok, user}
               end)
      end
    end

    attributes do
      uuid_primary_key :id
      attribute(:last_used_product_id, :integer, public?: true)
    end
  end

  test "uses scope options" do
    scope = %Scope{actor: %{name: "Jelly Belly"}}
    assert "Hello, Jelly Belly." = User.hello_actor!(scope: scope)
    assert "Hello, Jimmy Bimmy." = User.hello_actor!(scope: scope, actor: %{name: "Jimmy Bimmy"})

    assert "Hello, William Shatner." = User.hello_actor_with_default!()
  end

  describe "authorization helpers with scopes" do
    for action <- [:create, :read, :update, :destroy, :hello], helper <- [:can, :can?] do
      suffix = if helper == :can?, do: "?", else: ""
      function = String.to_atom("can_#{action}#{suffix}")
      expected = if helper == :can?, do: true, else: {:ok, true}
      denied = if helper == :can?, do: false, else: {:ok, false}

      test "#{helper} #{action} resolves scopes before preparing the subject" do
        action = unquote(action)
        actor = %{allowed?: true}
        scope = %Scope{actor: actor, tenant: "tenant", context: %{shared: %{locale: "en"}}}
        record = %ScopedResource{id: Ash.UUID.generate()}
        args = if action in [:update, :destroy], do: [record], else: []
        function = unquote(function)
        expected = unquote(Macro.escape(expected))

        assert apply(ScopedResource, function, [scope | args]) == expected

        assert_received {:prepared, ^action, ^actor, "tenant", %{shared: %{locale: "en"}}}

        assert apply(ScopedResource, function, [scope | args] ++ [[tenant: "override"]]) ==
                 expected

        assert_received {:prepared, ^action, ^actor, "override", %{shared: %{locale: "en"}}}

        assert apply(
                 ScopedResource,
                 function,
                 [scope | args] ++ [[context: %{shared: %{locale: "de"}}]]
               ) ==
                 expected

        assert_received {:prepared, ^action, ^actor, "tenant", %{shared: %{locale: "de"}}}

        denied_scope = %{scope | actor: %{allowed?: false}}

        assert apply(ScopedResource, function, [denied_scope | args]) ==
                 unquote(Macro.escape(denied))
      end
    end

    test "an explicit actor and scope option still prepare the subject with that actor" do
      actor = %{allowed?: true}

      scope = %Scope{
        actor: %{allowed?: false},
        tenant: "tenant",
        context: %{shared: %{locale: "en"}}
      }

      assert ScopedResource.can_create?(actor, scope: scope)
      assert_received {:prepared, :create, ^actor, "tenant", %{shared: %{locale: "en"}}}
    end

    test "nil actors still override actors from scope options" do
      scope = %Scope{
        actor: %{allowed?: true},
        tenant: "tenant",
        context: %{shared: %{locale: "en"}}
      }

      refute ScopedResource.can_create?(nil, scope: scope)
      assert_received {:prepared, :create, nil, "tenant", %{shared: %{locale: "en"}}}
    end

    test "a positional scope takes precedence over a scope option" do
      actor = %{allowed?: true}
      scope = %Scope{actor: actor, tenant: "tenant", context: %{shared: %{locale: "en"}}}
      other_scope = %Scope{actor: %{allowed?: false}, tenant: "other"}

      assert ScopedResource.can_create?(scope, scope: other_scope)
      assert_received {:prepared, :create, ^actor, "tenant", %{shared: %{locale: "en"}}}
    end

    test "atomic helpers resolve scopes for queries and changesets" do
      scope = %Scope{
        actor: %{allowed?: true, name: "new name"},
        tenant: "tenant",
        context: %{shared: %{locale: "en"}}
      }

      id = Ash.UUID.generate()

      assert ScopedResource.can_update_by_id?(scope, id)
      assert_received {:prepared, :read, actor, "tenant", %{shared: %{locale: "en"}}}
      assert actor == scope.actor

      assert {:ok, true} = ScopedResource.can_update_by_id(scope, id)

      denied_scope = %{scope | actor: %{allowed?: false, name: "new name"}}
      refute ScopedResource.can_update_by_id?(denied_scope, id)

      assert {:error, %Ash.Error.Forbidden.Policy{}} =
               ScopedResource.can_update_by_id(denied_scope, id)
    end
  end

  test "private arguments can be passed through code interface for create" do
    user =
      User.create_with_private!(%{first_name: "john"},
        private_arguments: %{private_tag: "test"}
      )

    assert user.last_name == "test_tagged"
  end

  test "private arguments can be passed through code interface for bulk_create" do
    %Ash.BulkResult{records: users} =
      User.create_with_private!([%{first_name: "john"}, %{first_name: "jane"}],
        private_arguments: %{private_tag: "bulk_test"},
        bulk_options: [return_records?: true]
      )

    assert length(users) == 2

    assert Enum.all?(users, fn user ->
             user.last_name == "bulk_test_tagged"
           end)
  end

  test "private arguments can be passed through code interface for update" do
    user = User.create!("john")

    updated =
      User.update_with_private!(user, %{}, private_arguments: %{private_flag: "updated"})

    assert updated.last_name == "updated_flagged"
  end

  test "private arguments can be passed through code interface for bulk_update" do
    %Ash.BulkResult{records: users} =
      User.insert!([%{first_name: "john"}, %{first_name: "jane"}],
        bulk_options: [return_records?: true]
      )

    %Ash.BulkResult{records: updated_users} =
      User.update_with_private!(users, %{},
        private_arguments: %{private_flag: "bulk_updated"},
        bulk_options: [return_records?: true]
      )

    assert length(updated_users) == 2

    assert Enum.all?(updated_users, fn user ->
             user.last_name == "bulk_updated_flagged"
           end)
  end

  test "private arguments can be passed through code interface for atomic update" do
    user = User.create!("john")

    updated =
      User.atomic_update_with_private!(user, %{}, private_arguments: %{private_flag: "updated"})

    assert updated.last_name == "updated_flagged"
  end

  test "private arguments survive the atomic upgrade on a `require_atomic?` update" do
    user = User.create!("john")

    updated =
      User.assign_with_private!(user, %{}, private_arguments: %{trigger_side_effect?: false})

    refute updated.last_name == "side_effect"

    updated =
      User.assign_with_private!(user, %{}, private_arguments: %{trigger_side_effect?: true})

    assert updated.last_name == "side_effect"
  end

  test "private arguments can be passed through code interface for atomic bulk_update" do
    %Ash.BulkResult{records: users} =
      User.insert!([%{first_name: "john"}, %{first_name: "jane"}],
        bulk_options: [return_records?: true]
      )

    %Ash.BulkResult{records: updated_users} =
      User.atomic_update_with_private!(users, %{},
        private_arguments: %{private_flag: "bulk_updated"},
        bulk_options: [return_records?: true]
      )

    assert length(updated_users) == 2

    assert Enum.all?(updated_users, fn user ->
             user.last_name == "bulk_updated_flagged"
           end)
  end

  test "private arguments can be passed through code interface for destroy" do
    user = User.create!("john")

    :ok = User.destroy_with_private!(user, private_arguments: %{private_reason: "admin"})

    assert {:error, %Ash.Error.Invalid{errors: [%Ash.Error.Query.NotFound{}]}} =
             User.get_user(user.id)
  end

  test "private arguments can be passed through code interface for bulk destroy" do
    %Ash.BulkResult{records: users} =
      User.insert!([%{first_name: "john"}, %{first_name: "jane"}],
        bulk_options: [return_records?: true]
      )

    %Ash.BulkResult{status: :success} =
      User.destroy_with_private!(users, %{},
        private_arguments: %{private_reason: "cleanup"},
        bulk_options: [return_records?: false]
      )

    Enum.each(users, fn user ->
      assert {:error, %Ash.Error.Invalid{errors: [%Ash.Error.Query.NotFound{}]}} =
               User.get_user(user.id)
    end)
  end

  test "private arguments can be passed through code interface for soft destroy" do
    user = User.create!("john")

    :ok = User.soft_destroy_with_private!(user, private_arguments: %{private_reason: "admin"})

    updated_user = User.get_user!(user.id)

    assert updated_user.last_name == "soft_destroyed_by_admin"
    assert updated_user.deleted_at != nil
  end

  test "private arguments can be passed through code interface for bulk soft destroy" do
    %Ash.BulkResult{records: users} =
      User.insert!([%{first_name: "john"}, %{first_name: "jane"}],
        bulk_options: [return_records?: true]
      )

    %Ash.BulkResult{status: :success} =
      User.soft_destroy_with_private!(users, %{},
        private_arguments: %{private_reason: "cleanup"},
        bulk_options: [return_records?: false]
      )

    update_users = User.read_users!()

    Enum.each(update_users, fn updated_user ->
      assert updated_user.last_name == "soft_destroyed_by_cleanup"
      assert updated_user.deleted_at != nil
    end)
  end

  test "scope and context are merged correctly" do
    org_id = "8eaafd6e-ed0f-44cc-9429-c30c77d606dd"

    user = Ash.create!(ContextUser, %{last_used_product_id: 0})
    assert user.last_used_product_id == 0

    scope = %ContextScope{current_user: user, org_id: org_id, product_id: nil}

    user = ContextUser.enable_product!(user, 123, scope: scope)
    assert user.last_used_product_id == 123
    log_event = Ash.read_one!(LogEvent)
    user_id = user.id

    assert %Ash.Test.CodeInterfaceTest.LogEvent{
             user_id: ^user_id,
             org_id: ^org_id,
             product_id: 123,
             event: "product enabled"
           } = log_event
  end
end

defmodule CodeInterfaceStacktraceTestInterface do
  @moduledoc false
  # Named outside `Ash.*` so Splode's `"Ash."` stacktrace filter treats it like a user module.
  require Ash.CodeInterface

  Ash.CodeInterface.define_interface(Ash.Test.Domain, Ash.Test.CodeInterfaceTest.User, [
    %Ash.Resource.Interface{name: :read_users, action: :read},
    %Ash.Resource.Interface{name: :get_by_id, action: :by_id, get?: true, args: [:id]}
  ])
end

defmodule Ash.Test.CodeInterfaceStacktraceDepthTest do
  @moduledoc false
  # `async: false` because `:erlang.system_flag(:backtrace_depth, 8)` is VM-wide.
  use ExUnit.Case, async: false

  alias Ash.Test.CodeInterfaceTest.User

  defp frames_of_raise(fun) do
    fun.()
  rescue
    _ ->
      for {module, function, arity, _location} <- __STACKTRACE__ do
        {module, function, arity}
      end
  else
    result -> flunk("expected an exception, got: #{inspect(result)}")
  end

  defp stored_frames_of(errors) do
    for nested <- errors,
        %{stacktrace: stacktrace} <- [nested.stacktrace],
        is_list(stacktrace),
        {module, function, arity, _location} <- stacktrace do
      {module, function, arity}
    end
  end

  test "keep generated frames at the VM default backtrace depth of 8" do
    previous_depth = :erlang.system_flag(:backtrace_depth, 8)

    try do
      assert {User, :read_users!, 2} in frames_of_raise(fn -> User.read_users!(42) end)

      assert {User, :query_to_read_users, 2} in frames_of_raise(fn ->
               User.query_to_read_users(42)
             end)

      load_error =
        assert_raise Ash.Error.Invalid, fn ->
          CodeInterfaceStacktraceTestInterface.read_users!(query: [load: [bogus: "wrong"]])
        end

      assert {CodeInterfaceStacktraceTestInterface, :read_users!, 2} in stored_frames_of(
               load_error.errors
             )

      invalid_arg_error =
        assert_raise Ash.Error.Invalid, fn ->
          CodeInterfaceStacktraceTestInterface.get_by_id!("invalid uuid")
        end

      assert {CodeInterfaceStacktraceTestInterface, :get_by_id!, 3} in stored_frames_of(
               invalid_arg_error.errors
             )

      assert {:error, %Ash.Error.Invalid{errors: get_by_id_errors}} =
               CodeInterfaceStacktraceTestInterface.get_by_id("invalid uuid")

      assert {CodeInterfaceStacktraceTestInterface, :get_by_id, 3} in stored_frames_of(
               get_by_id_errors
             )

      query = CodeInterfaceStacktraceTestInterface.query_to_get_by_id("invalid uuid")

      assert {CodeInterfaceStacktraceTestInterface, :query_to_get_by_id, 3} in stored_frames_of(
               query.errors
             )
    after
      :erlang.system_flag(:backtrace_depth, previous_depth)
    end
  end
end
