# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Type.Encrypted do
  @constraints [
    keys: [
      type: :mfa,
      required: true,
      doc: """
      A `{module, function, args}` tuple that returns the list of keys.
      See `Ecto.Encrypted` for the format of the keys.
      The first key encrypts values. All keys can decrypt values.
      It is called each time a value is encrypted or decrypted, so it must be cheap.
      """
    ],
    inner_type: [
      type: Ash.OptionsHelpers.ash_type(),
      default: :string,
      doc: """
      The type of the values to encrypt. If the inner type stores strings or
      binaries, its native value is encrypted. Otherwise, the JSON of its
      embedded value is encrypted.
      """
    ],
    inner_constraints: [
      type: :keyword_list,
      default: [],
      doc: "The constraints of `inner_type`."
    ],
    decrypt?: [
      type: :boolean,
      default: true,
      doc: """
      Whether to decrypt values read from the data layer. If `false`, the
      attribute holds an `Ash.Encrypted` struct, which `Ash.Encrypted.decrypt/1`
      decrypts.
      """
    ],
    read_compatibility: [
      type: {:spark_behaviour, Ash.Type.Encrypted.ReadCompatibility},
      doc: """
      A module, or a `{module, opts}` tuple, that implements
      `Ash.Type.Encrypted.ReadCompatibility`. Ash calls it for stored values
      that `Ecto.Encrypted` cannot decrypt.
      """
    ]
  ]

  @moduledoc """
  Represents a value that is encrypted before it is written to the data layer.

  A builtin type that can be referenced via `:encrypted`.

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

  The ciphertext is not bound to a record or a column. Someone who can write
  to the database can copy a ciphertext to another record, or to another
  column that uses the same keys. Ash then decrypts it as a valid value. To
  keep ciphertexts in their columns, use different keys for different columns.

  ### Encrypting other values

  The `inner_type` casts the value, and applies its constraints. It is
  `:string` by default.

  If the inner type stores strings or binaries, such as `:string` and
  `:binary`, its native value is encrypted. Otherwise, the JSON of its
  embedded value is encrypted:

  ```elixir
  attribute :date_of_birth, :encrypted do
    constraints keys: {MyApp.Keys, :encryption_keys, []}, inner_type: :date
    sensitive? true
  end
  ```

  To use the same keys and inner type for many attributes, define a
  `Ash.Type.NewType`:

  ```elixir
  defmodule MyApp.Types.EncryptedDate do
    use Ash.Type.NewType,
      subtype_of: :encrypted,
      constraints: [keys: {MyApp.Keys, :encryption_keys, []}, inner_type: :date]
  end
  ```

  ### Decrypting on demand

  To decrypt values only when you need them, set `decrypt?: false`. When
  Ash reads the attribute, it holds an `Ash.Encrypted` struct, and
  `Ash.Encrypted.decrypt/1` decrypts it:

  ```elixir
  attribute :ssn, :encrypted do
    constraints keys: {MyApp.Keys, :encryption_keys, []}, decrypt?: false
    sensitive? true
  end
  ```

  ```elixir
  {:ok, ssn} = Ash.Encrypted.decrypt(user.ssn)
  ```

  You can set an attribute to an `Ash.Encrypted` struct, for example to copy
  a value to another attribute. The other attribute must use the same
  `keys`, `inner_type` and `inner_constraints`.

  Do not make these attributes public. The struct holds the ciphertext, and
  an API could expose it.

  Expressions can use these attributes only in `is_nil` checks, because Ash
  cannot read their values. Comparing an `Ash.Encrypted` struct, for example
  in a validation, raises an error.

  ### Querying and updating

  Encrypting the same value twice gives different results, so the data layer
  cannot compare encrypted values. Ash only lets the data layer check whether
  they are `nil`, count them, and return them. Ash does everything else in
  Elixir, on the decrypted values. See `c:Ash.Type.storage_stability/1`.

  * **Sorting:** You cannot sort on encrypted attributes. Ash sets
    `sortable?` to `false` for them.
  * **Filtering:** Filters can use encrypted attributes only in `is_nil`
    checks. To look up encrypted values, store their HMAC in a separate
    attribute with `Ash.Type.HMAC`, and filter on it.
  * **Calculations:** Ash runs expression calculations that use encrypted
    attributes in Elixir, on the decrypted values. Functions accept an
    encrypted attribute like a value of its `inner_type`. For example,
    `expr(string_length(ssn))` works.
  * **Aggregates:** `count`, `first`, `list` and `exists` aggregates work on
    encrypted attributes. `max`, `min`, `sum`, `avg` and `uniq?` do not. The
    results of `first` and `list` follow the same rules as encrypted
    attributes.
  * **Atomic updates:** The data layer cannot encrypt values. If an atomic
    update calculates a value for an encrypted attribute, or uses an
    encrypted attribute, Ash calculates it in Elixir, from the loaded
    record. Actions that must be atomic (`require_atomic? true`) cannot do
    this. Set `require_atomic? false` on them. Bulk updates need the
    `:stream` strategy for them, for example `strategy: [:atomic, :stream]`.
  * **Identities, primary keys, relationships and multitenancy:** Encrypted
    attributes cannot be identity keys, primary keys or tenant attributes,
    and relationships cannot join on them. Use an HMAC of the value instead.
  * **Embedded resources, maps and unions:** These follow the same rules if
    they contain an encrypted value. Filters can still use their other
    fields, for example `profile[:name]`.

  ### Constraints

  #{Spark.Options.docs(@constraints)}
  """

  use Ash.Type

  @typedoc "A decrypted value, or an `Ash.Encrypted` with `decrypt?: false`."
  @type t(value) :: value | Ash.Encrypted.t()

  @typedoc "A decrypted binary, or an `Ash.Encrypted` with `decrypt?: false`."
  @type t :: t(binary())

  @impl Ash.Type
  def constraints, do: @constraints

  @constraints_schema Spark.Options.new!(@constraints)

  @impl Ash.Type
  def constraints_schema, do: @constraints_schema

  @impl Ash.Type
  def init(constraints), do: init_inner_type(constraints)

  @impl Ash.Type
  def storage_type(_), do: :binary

  @impl Ash.Type
  def storage_stability(constraints) do
    if Keyword.get(constraints, :decrypt?, true), do: :runtime, else: :opaque
  end

  @impl Ash.Type
  def acts_as(constraints) do
    if Keyword.get(constraints, :decrypt?, true) do
      Keyword.get(constraints, :inner_type, Ash.Type.String)
    end
  end

  @impl Ash.Type
  def generator(constraints) do
    {type, inner_constraints} = inner_type(constraints)
    Ash.Type.generator(type, inner_constraints)
  end

  @impl Ash.Type
  def matches_type?(%Ash.Encrypted{}, _), do: true

  def matches_type?(value, constraints) do
    {type, inner_constraints} = inner_type(constraints)
    Ash.Type.matches_type?(type, value, inner_constraints)
  end

  @impl Ash.Type
  def cast_input(nil, _), do: {:ok, nil}

  def cast_input(%Ash.Encrypted{constraints: from} = value, constraints) do
    if same_encryption?(from, constraints),
      do: {:ok, value},
      else: {:error, "the value was encrypted with other keys, inner type, or inner constraints"}
  end

  def cast_input(value, constraints) do
    {type, inner_constraints} = inner_type(constraints)
    Ash.Type.cast_input(type, value, inner_constraints)
  end

  @impl Ash.Type
  def apply_constraints(nil, _), do: {:ok, nil}
  def apply_constraints(%Ash.Encrypted{} = value, _), do: {:ok, value}

  def apply_constraints(value, constraints) do
    {type, inner_constraints} = inner_type(constraints)
    Ash.Type.apply_constraints(type, value, inner_constraints)
  end

  @impl Ash.Type
  def cast_stored(nil, _), do: {:ok, nil}

  def cast_stored(value, constraints) when is_binary(value) do
    if Keyword.get(constraints, :decrypt?, true) do
      decrypt(value, constraints)
    else
      {:ok, %Ash.Encrypted{ciphertext: value, constraints: constraints}}
    end
  end

  def cast_stored(_, _), do: :error

  @impl Ash.Type
  def dump_to_native(nil, _), do: {:ok, nil}

  def dump_to_native(%Ash.Encrypted{ciphertext: ciphertext}, constraints) do
    if encrypted_with_first_key?(ciphertext, constraints) do
      {:ok, ciphertext}
    else
      with {:ok, decrypted} <- decrypt(ciphertext, constraints) do
        dump_to_native(decrypted, constraints)
      end
    end
  end

  def dump_to_native(value, constraints) do
    with {:ok, binary} <- encode_inner_type(value, constraints) do
      {:ok, Ecto.Encrypted.encrypt(keys(constraints), binary)}
    end
  end

  # Embedded values are stored as JSON, so the ciphertext is Base64 encoded.
  @impl Ash.Type
  def dump_to_embedded(value, constraints) do
    with {:ok, binary} when is_binary(binary) <- dump_to_native(value, constraints) do
      {:ok, Base.encode64(binary)}
    end
  end

  @impl Ash.Type
  def cast_from_embedded(nil, _), do: {:ok, nil}

  def cast_from_embedded(value, constraints) when is_binary(value) do
    case Base.decode64(value) do
      {:ok, binary} -> cast_stored(binary, constraints)
      :error -> :error
    end
  end

  def cast_from_embedded(_, _), do: :error

  # Embedded resources and unions of them use these callbacks to run their
  # actions. Values that are not decrypted cannot be passed on.
  @impl Ash.Type
  def handle_change(%Ash.Encrypted{}, new_value, _), do: {:ok, new_value}
  def handle_change(_, %Ash.Encrypted{} = new_value, _), do: {:ok, new_value}

  def handle_change(old_value, new_value, constraints) do
    {type, inner_constraints} = inner_type(constraints)
    Ash.Type.handle_change(type, old_value, new_value, inner_constraints)
  end

  @impl Ash.Type
  def prepare_change(%Ash.Encrypted{}, new_value, _), do: {:ok, new_value}
  def prepare_change(_, %Ash.Encrypted{} = new_value, _), do: {:ok, new_value}

  def prepare_change(old_value, new_value, constraints) do
    {type, inner_constraints} = inner_type(constraints)
    Ash.Type.prepare_change(type, old_value, new_value, inner_constraints)
  end

  @doc false
  def decrypt(ciphertext, constraints) do
    case Ecto.Encrypted.decrypt(keys(constraints), ciphertext) do
      {:ok, binary} -> decode_inner_type(binary, constraints)
      :error -> decrypt_compatible(ciphertext, constraints)
    end
  end

  defp decrypt_compatible(ciphertext, constraints) do
    case constraints[:read_compatibility] do
      nil -> :error
      {module, opts} -> module.decrypt(ciphertext, opts, constraints)
    end
  end

  @doc false
  def init_inner_type(constraints) do
    type = Ash.Type.get_type(Keyword.get(constraints, :inner_type, :string))

    with {:ok, inner_constraints} <-
           Ash.Type.init(type, Keyword.get(constraints, :inner_constraints, [])) do
      {:ok,
       constraints
       |> Keyword.put(:inner_type, type)
       |> Keyword.put(:inner_constraints, inner_constraints)}
    end
  end

  @doc false
  def inner_type(constraints) do
    {Keyword.get(constraints, :inner_type, Ash.Type.String),
     Keyword.get(constraints, :inner_constraints, [])}
  end

  @doc false
  def encode_inner_type(value, constraints) do
    {type, inner_constraints} = inner_type(constraints)

    result =
      if native_binary?(type, inner_constraints) do
        Ash.Type.dump_to_native(type, value, inner_constraints)
      else
        with {:ok, embedded} <- Ash.Type.dump_to_embedded(type, value, inner_constraints) do
          Jason.encode(embedded)
        end
      end

    case result do
      {:ok, binary} when is_binary(binary) -> {:ok, binary}
      _ -> :error
    end
  end

  defp decode_inner_type(binary, constraints) do
    {type, inner_constraints} = inner_type(constraints)

    if native_binary?(type, inner_constraints) do
      Ash.Type.cast_stored(type, binary, inner_constraints)
    else
      case Jason.decode(binary) do
        {:ok, embedded} -> Ash.Type.cast_from_embedded(type, embedded, inner_constraints)
        {:error, _} -> :error
      end
    end
  end

  defp native_binary?(type, constraints),
    do: Ash.Type.storage_type(type, constraints) in [:string, :binary]

  @doc false
  def same_encryption?(left, right) do
    Enum.all?([:keys, :inner_type, :inner_constraints], &(left[&1] == right[&1]))
  end

  # `Ecto.Encrypted` documents this format. The tag of the key is stored in
  # plaintext after the version of the format.
  defp encrypted_with_first_key?(<<1, size, tag::binary-size(size), _::binary>>, constraints),
    do: match?([%{tag: ^tag} | _], keys(constraints))

  defp encrypted_with_first_key?(_, _), do: false

  defp keys(constraints) do
    {module, function, args} = Keyword.fetch!(constraints, :keys)
    apply(module, function, args)
  end
end
