# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

if Code.ensure_loaded?(Ecto.Encrypted) do
  defmodule Ash.Type.Encrypted do
    @constraints [
      keys: [
        type: :mfa,
        required: true,
        doc: """
        A `{module, function, args}` tuple that returns the list of keys.
        See `Ecto.Encrypted` for the format of the keys.
        The first key encrypts values. All keys can decrypt values.
        """
      ]
    ]

    @moduledoc """
    Represents a binary that is encrypted before it is written to the data layer.

    A builtin type that can be referenced via `:encrypted`. Requires Ecto 3.15 or later.

    This type uses `Ecto.Encrypted` to encrypt and decrypt values. Read its
    documentation for the key format, key rotation, and limitations.

    ```elixir
    attribute :ssn, :encrypted do
      constraints keys: {MyApp.Keys, :encryption_keys, []}
      sensitive? true
    end
    ```

    Set `sensitive? true` on the attribute, so the decrypted value does not
    show up in logs and error reports.

    Encrypting the same value twice gives different results, so you cannot
    filter on encrypted attributes. To look up encrypted values, store their
    HMAC in a separate attribute with `Ash.Type.HMAC`.

    ### Encrypting other values

    By default, only binaries can be encrypted. To encrypt other values,
    `use Ash.Type.Encrypted` and override `c:Ash.Type.cast_input/2`,
    `c:encode/2` and `c:decode/2`:

    ```elixir
    defmodule MyApp.Types.EncryptedMap do
      use Ash.Type.Encrypted

      @impl Ash.Type
      def cast_input(nil, _), do: {:ok, nil}
      def cast_input(value, _) when is_map(value), do: {:ok, value}
      def cast_input(_, _), do: :error

      @impl Ash.Type.Encrypted
      def encode(value, _constraints), do: {:ok, Jason.encode!(value)}

      @impl Ash.Type.Encrypted
      def decode(binary, _constraints) do
        case Jason.decode(binary) do
          {:ok, value} -> {:ok, value}
          {:error, _} -> :error
        end
      end
    end
    ```

    ### Constraints

    #{Spark.Options.docs(@constraints)}
    """

    use Ash.Type

    @typedoc "A decrypted value. Subtypes that encrypt other values pass their type as `value`."
    @type t(value) :: value

    @typedoc "A decrypted binary."
    @type t :: t(binary())

    @doc "Encodes a value into the binary to encrypt."
    @callback encode(value :: t(term()), Ash.Type.constraints()) :: {:ok, binary} | :error

    @doc "Decodes a decrypted binary back into a value."
    @callback decode(binary, Ash.Type.constraints()) :: {:ok, t(term())} | :error

    @doc false
    defmacro __using__(_opts) do
      quote location: :keep do
        use Ash.Type
        @behaviour Ash.Type.Encrypted

        @impl Ash.Type
        def constraints, do: Ash.Type.Encrypted.constraints()

        @impl Ash.Type
        def storage_type(_), do: :binary

        @impl Ash.Type
        def matches_type?(value, constraints),
          do: Ash.Type.Encrypted.matches_type?(value, constraints)

        @impl Ash.Type
        def cast_input(value, constraints), do: Ash.Type.Encrypted.cast_input(value, constraints)

        @impl Ash.Type.Encrypted
        def encode(value, constraints), do: Ash.Type.Encrypted.encode(value, constraints)

        @impl Ash.Type.Encrypted
        def decode(binary, constraints), do: Ash.Type.Encrypted.decode(binary, constraints)

        @impl Ash.Type
        def cast_stored(value, constraints),
          do: Ash.Type.Encrypted.decrypt(__MODULE__, value, constraints)

        @impl Ash.Type
        def dump_to_native(value, constraints),
          do: Ash.Type.Encrypted.encrypt(__MODULE__, value, constraints)

        @impl Ash.Type
        def dump_to_embedded(value, constraints),
          do: Ash.Type.Encrypted.dump_to_embedded(__MODULE__, value, constraints)

        @impl Ash.Type
        def cast_from_embedded(value, constraints),
          do: Ash.Type.Encrypted.cast_from_embedded(__MODULE__, value, constraints)

        defoverridable matches_type?: 2, cast_input: 2, encode: 2, decode: 2
      end
    end

    @impl Ash.Type
    def constraints, do: @constraints

    @impl Ash.Type
    def storage_type(_), do: :binary

    @impl Ash.Type
    def generator(_constraints), do: StreamData.binary()

    @impl Ash.Type
    def matches_type?(value, _), do: is_binary(value)

    @impl Ash.Type
    def cast_input(nil, _), do: {:ok, nil}
    def cast_input(value, _) when is_binary(value), do: {:ok, value}
    def cast_input(_, _), do: :error

    @doc false
    def encode(value, _constraints) when is_binary(value), do: {:ok, value}
    def encode(_value, _constraints), do: :error

    @doc false
    def decode(binary, _constraints), do: {:ok, binary}

    @impl Ash.Type
    def cast_stored(value, constraints), do: decrypt(__MODULE__, value, constraints)

    @impl Ash.Type
    def dump_to_native(value, constraints), do: encrypt(__MODULE__, value, constraints)

    @impl Ash.Type
    def dump_to_embedded(value, constraints),
      do: dump_to_embedded(__MODULE__, value, constraints)

    @impl Ash.Type
    def cast_from_embedded(value, constraints),
      do: cast_from_embedded(__MODULE__, value, constraints)

    @doc false
    def encrypt(_module, nil, _constraints), do: {:ok, nil}

    def encrypt(module, value, constraints) do
      with {:ok, binary} <- module.encode(value, constraints) do
        {:ok, Ecto.Encrypted.encrypt(keys(constraints), binary)}
      end
    end

    @doc false
    def decrypt(_module, nil, _constraints), do: {:ok, nil}

    def decrypt(module, value, constraints) when is_binary(value) do
      with {:ok, binary} <- Ecto.Encrypted.decrypt(keys(constraints), value) do
        module.decode(binary, constraints)
      end
    end

    def decrypt(_module, _value, _constraints), do: :error

    # Embedded values are stored as JSON, so the ciphertext is Base64 encoded.
    @doc false
    def dump_to_embedded(module, value, constraints) do
      with {:ok, binary} when is_binary(binary) <- encrypt(module, value, constraints) do
        {:ok, Base.encode64(binary)}
      end
    end

    @doc false
    def cast_from_embedded(_module, nil, _constraints), do: {:ok, nil}

    def cast_from_embedded(module, value, constraints) when is_binary(value) do
      case Base.decode64(value) do
        {:ok, binary} -> decrypt(module, binary, constraints)
        :error -> :error
      end
    end

    def cast_from_embedded(_module, _value, _constraints), do: :error

    defp keys(constraints) do
      {module, function, args} = Keyword.fetch!(constraints, :keys)
      apply(module, function, args)
    end
  end
end
