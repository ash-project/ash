# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

if Code.ensure_loaded?(Ecto.HMAC) do
  defmodule Ash.Type.HMAC do
    @constraints [
      key: [
        type: :mfa,
        required: true,
        doc: """
        A `{module, function, args}` tuple that returns the hash algorithm and the key.
        See `Ecto.HMAC` for the format of the key.
        It is called each time a value is hashed, so it must be cheap.
        """
      ]
    ]

    @moduledoc """
    Represents a binary that is stored as its HMAC, so encrypted values can be looked up.

    A builtin type that can be referenced via `:hmac`. Requires Ecto 3.15 or later.

    This type uses `Ecto.HMAC` to hash values. Read its documentation for the
    key format and the security implications.

    You cannot filter on values encrypted with `Ash.Type.Encrypted`. To look
    them up, store the HMAC of the value in a separate attribute and filter on it:

    ```elixir
    attributes do
      attribute :ssn, :encrypted do
        constraints keys: {MyApp.Keys, :encryption_keys, []}
        sensitive? true
      end

      attribute :ssn_lookup, :hmac do
        constraints key: {MyApp.Keys, :hmac_key, []}
        sensitive? true
      end
    end
    ```

    Keep both attributes in sync in your actions, for example with a change
    that sets `ssn_lookup` to the value of `ssn`.

    The attribute holds the original value until the record is saved. After
    that, and when the record is read from the data layer, it holds an
    `Ash.HMAC` struct.

    ### Normalization

    To make lookups ignore certain differences, such as dashes and spaces in
    social security numbers, `use Ash.Type.HMAC` and implement `c:encode/2`:

    ```elixir
    defmodule MyApp.Types.SSNLookup do
      use Ash.Type.HMAC

      @impl Ash.Type.HMAC
      def encode(ssn, _constraints) when is_binary(ssn),
        do: {:ok, String.replace(ssn, ["-", " "], "")}

      def encode(_, _), do: :error
    end
    ```

    To hash values that are not binaries, also implement `c:Ash.Type.cast_input/2`.
    Your implementation does not need to accept `Ash.HMAC` structs. Filters on
    these values do not match in data layers that filter in memory, such as
    `Ash.DataLayer.Ets`.

    ### Constraints

    #{Spark.Options.docs(@constraints)}
    """

    use Ash.Type

    @typedoc """
    An original value before the record is saved, or an `Ash.HMAC` after.
    Subtypes that hash other values pass their type as `value`.
    """
    @type t(value) :: value | Ash.HMAC.t()

    @typedoc "An original binary before the record is saved, or an `Ash.HMAC` after."
    @type t :: t(binary())

    @doc "Encodes a value into the binary to hash."
    @callback encode(value :: term, Ash.Type.constraints()) :: {:ok, binary} | :error

    @doc false
    defmacro __using__(_opts) do
      quote location: :keep do
        use Ash.Type
        @behaviour Ash.Type.HMAC
        @before_compile Ash.Type.HMAC

        @impl Ash.Type
        def constraints, do: Ash.Type.HMAC.constraints()

        @impl Ash.Type
        def storage_type(_), do: :binary

        @impl Ash.Type
        def matches_type?(value, constraints), do: Ash.Type.HMAC.matches_type?(value, constraints)

        @impl Ash.Type
        def cast_input(value, constraints), do: Ash.Type.HMAC.cast_input(value, constraints)

        @impl Ash.Type.HMAC
        def encode(value, constraints), do: Ash.Type.HMAC.encode(value, constraints)

        @impl Ash.Type
        def cast_stored(value, constraints),
          do: Ash.Type.HMAC.load(__MODULE__, value, constraints)

        @impl Ash.Type
        def dump_to_native(value, constraints),
          do: Ash.Type.HMAC.hash(__MODULE__, value, constraints)

        @impl Ash.Type
        def dump_to_embedded(value, constraints),
          do: Ash.Type.HMAC.dump_to_embedded(__MODULE__, value, constraints)

        @impl Ash.Type
        def cast_from_embedded(value, constraints),
          do: Ash.Type.HMAC.cast_from_embedded(__MODULE__, value, constraints)

        @impl Ash.Type
        def equal?(left, right), do: Ash.Type.HMAC.equal?(left, right)

        defoverridable matches_type?: 2, cast_input: 2, encode: 2
      end
    end

    # Subtypes may override cast_input/2 and matches_type?/2 for their own
    # values. These clauses keep stored hashes valid for them.
    @doc false
    defmacro __before_compile__(_env) do
      quote location: :keep do
        defoverridable cast_input: 2, matches_type?: 2

        @impl Ash.Type
        def cast_input(%Ash.HMAC{} = value, _constraints), do: {:ok, value}
        def cast_input(value, constraints), do: super(value, constraints)

        @impl Ash.Type
        def matches_type?(%Ash.HMAC{}, _constraints), do: true
        def matches_type?(value, constraints), do: super(value, constraints)
      end
    end

    @impl Ash.Type
    def constraints, do: @constraints

    @impl Ash.Type
    def storage_type(_), do: :binary

    @impl Ash.Type
    def generator(_constraints), do: StreamData.binary()

    @impl Ash.Type
    def matches_type?(%Ash.HMAC{}, _), do: true
    def matches_type?(value, _), do: is_binary(value)

    @impl Ash.Type
    def cast_input(nil, _), do: {:ok, nil}
    def cast_input(%Ash.HMAC{} = value, _), do: {:ok, value}
    def cast_input(value, _) when is_binary(value), do: {:ok, value}
    def cast_input(_, _), do: :error

    @doc false
    def encode(value, _constraints) when is_binary(value), do: {:ok, value}
    def encode(_value, _constraints), do: :error

    @impl Ash.Type
    def cast_stored(value, constraints), do: load(__MODULE__, value, constraints)

    @impl Ash.Type
    def dump_to_native(value, constraints), do: hash(__MODULE__, value, constraints)

    @impl Ash.Type
    def dump_to_embedded(value, constraints),
      do: dump_to_embedded(__MODULE__, value, constraints)

    @impl Ash.Type
    def cast_from_embedded(value, constraints),
      do: cast_from_embedded(__MODULE__, value, constraints)

    @impl Ash.Type
    def equal?(%Ash.HMAC{hash: left}, %Ash.HMAC{hash: right}), do: left == right
    def equal?(left, right), do: left == right

    @doc false
    def load(_module, nil, _constraints), do: {:ok, nil}

    def load(module, value, constraints) when is_binary(value),
      do: {:ok, %Ash.HMAC{hash: value, type: module, constraints: constraints}}

    def load(_module, _value, _constraints), do: :error

    @doc false
    def cast_from_embedded(_module, nil, _constraints), do: {:ok, nil}

    def cast_from_embedded(module, value, constraints) when is_binary(value) do
      case Base.decode64(value) do
        {:ok, hash} -> load(module, hash, constraints)
        :error -> :error
      end
    end

    def cast_from_embedded(_module, _value, _constraints), do: :error

    @doc false
    def hash(_module, nil, _constraints), do: {:ok, nil}
    def hash(_module, %Ash.HMAC{hash: hash}, _constraints), do: {:ok, hash}

    def hash(module, value, constraints) do
      with {:ok, binary} <- module.encode(value, constraints) do
        {key_module, key_function, key_args} = Keyword.fetch!(constraints, :key)
        {:ok, Ecto.HMAC.hash(apply(key_module, key_function, key_args), binary)}
      end
    end

    # Embedded values are stored as JSON, so the HMAC is Base64 encoded.
    @doc false
    def dump_to_embedded(module, value, constraints) do
      with {:ok, hash} when is_binary(hash) <- hash(module, value, constraints) do
        {:ok, Base.encode64(hash)}
      end
    end
  end
end
