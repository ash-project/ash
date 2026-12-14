# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Type.TypeTest do
  @moduledoc false
  use ExUnit.Case, async: true

  alias Ash.Test.Domain, as: Domain

  defmodule StorageByConstraint do
    @moduledoc false
    use Ash.Type

    def storage_type(constraints), do: if(constraints[:as_binary], do: :binary, else: :string)

    def cast_input(value, _), do: {:ok, value}
    def cast_stored(value, _), do: {:ok, value}
    def dump_to_native(value, _), do: {:ok, value}
  end

  defmodule ConfiguredDefault do
    @moduledoc false
    use Ash.Type

    def storage_type(_), do: :string

    def constraints do
      [prefix: [type: :string, default: Application.get_env(:ash, __MODULE__, "a")]]
    end

    def cast_input(value, _), do: {:ok, value}
    def cast_stored(value, _), do: {:ok, value}
    def dump_to_native(value, _), do: {:ok, value}
  end

  defmodule PostTitle do
    @moduledoc false
    use Ash.Type

    def storage_type(_), do: :string

    def constraints do
      [
        max_length: [
          type: :pos_integer,
          doc: "The maximum length of the title"
        ]
      ]
    end

    def apply_constraints(value, constraints) do
      if constraints[:max_length] && String.length(value) >= constraints[:max_length] do
        {:error,
         message: "is too long, max_length is %{max_length}", max_length: constraints[:max_length]}
      else
        :ok
      end
    end

    def cast_input(value, _) when is_binary(value) do
      if String.match?(value, ~r/[a-zA-Z\w]*/) do
        {:ok, value}
      else
        {:error, "must match ~r/[a-zA-Z\w]*/"}
      end
    end

    def cast_input(_, _), do: :error

    def cast_stored(value, _) when is_binary(value), do: {:ok, value}
    def cast_stored(_, _), do: :error

    def dump_to_native(nil, _), do: {:ok, nil}
    def dump_to_native(value, _) when is_binary(value), do: {:ok, value}
    def dump_to_native(_, _), do: :error
  end

  defmodule Post do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key :id
      attribute :title, PostTitle, constraints: [max_length: 10], public?: true

      attribute :post_type, :atom,
        allow_nil?: false,
        constraints: [one_of: [:text, :video]],
        public?: true
    end

    actions do
      default_accept :*
      defaults [:read, create: :*]
    end
  end

  test "it accepts valid data" do
    post =
      Post
      |> Ash.Changeset.for_create(:create, %{title: "foobar", post_type: :text})
      |> Ash.create!()

    assert post.title == "foobar"
  end

  test "it rejects invalid title data" do
    assert_raise(Ash.Error.Invalid, ~r/is too long, max_length is 10/, fn ->
      Post
      |> Ash.Changeset.for_create(:create, %{title: "foobarbazbuzbiz", post_type: :text})
      |> Ash.create!()
    end)
  end

  test "storage_type/2 forwards item constraints to inner type for array types" do
    assert {:array, :binary} =
             Ash.Type.storage_type({:array, StorageByConstraint}, items: [as_binary: true])

    assert {:array, :string} =
             Ash.Type.storage_type({:array, StorageByConstraint}, [])
  end

  test "rewrite/4 passes %Ash.NotLoaded{} and %Ash.ForbiddenField{} through for {:array, _} types" do
    # Regression test for #2764. rewrite/4 only handled `{:array, _}` when the value was a
    # list, so a NotLoaded or ForbiddenField value (for example an unselected array of an
    # embedded resource reaching field policy cleanup) fell through to the generic clause
    # and tried to `apply` on the `{:array, _}` type tuple, raising ArgumentError.
    not_loaded = %Ash.NotLoaded{type: :attribute, field: :things}
    forbidden = %Ash.ForbiddenField{type: :attribute, field: :things}

    assert ^not_loaded = Ash.Type.rewrite({:array, :string}, not_loaded, [], [])
    assert ^forbidden = Ash.Type.rewrite({:array, :string}, forbidden, [], [])
  end

  test "load/5 passes %Ash.ForbiddenField{} and %Ash.NotLoaded{} in a list of values through" do
    # Regression test for #3109. A lone ForbiddenField was passed through, but one inside the
    # list of values reached the embedded type's load/4, which called Ash.load/3 on it.
    note = Ash.Test.Support.PolicyField.AdminNote
    forbidden = %Ash.ForbiddenField{type: :attribute, field: :admin_note}
    not_loaded = %Ash.NotLoaded{type: :attribute, field: :admin_note}

    assert {:ok, [^forbidden, nil, %{__struct__: ^note, body: "note"}, ^not_loaded]} =
             Ash.Type.load(
               note,
               [forbidden, nil, struct(note, body: "note"), not_loaded],
               [],
               [],
               %{domain: Domain, actor: nil, tenant: nil, tracer: nil, authorize?: false}
             )
  end

  test "init/2 reads constraints/0 each time, so a type's defaults can come from config" do
    assert {:ok, [prefix: "a"]} = Ash.Type.init(ConfiguredDefault, [])

    Application.put_env(:ash, ConfiguredDefault, "b")
    on_exit(fn -> Application.delete_env(:ash, ConfiguredDefault) end)

    assert {:ok, [prefix: "b"]} = Ash.Type.init(ConfiguredDefault, [])
  end

  test "returns error for invalid keys" do
    foo = {:foo, [type: :string]}
    bar = {:bar, [type: :integer]}
    constraints = [fields: [foo, bar]]
    invalid_key = {:something, :invalid}

    assert {:error, error} = Ash.Type.init(:map, constraints ++ [invalid_key])

    assert error =~
             "unknown options [:something], valid options are: [:preserve_nil_values?, :fields]"

    invalid_foo = {:foo, [type: :string, instance_of: "invalid"]}
    invalid_constraints = [fields: [invalid_foo, bar]]

    assert {:error, error} = Ash.Type.init(:map, invalid_constraints)

    assert error =~
             "unknown options [:instance_of], valid options are: [:type, :allow_nil?, :description, :constraints, :init?] (in options [:fields, :foo])"

    invalid_foo = {:foo, [type: :string, constraints: [invalid_key]]}
    invalid_constraints = [fields: [invalid_foo, bar]]

    assert {:error, error} = Ash.Type.init(:map, invalid_constraints)

    assert error =~
             "unknown options [:something], valid options are: [:max_length, :min_length, :length_count, :match, :trim?, :allow_empty?]"
  end
end
