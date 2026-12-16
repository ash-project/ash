# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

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
    ],
    inner_type: [
      type: Ash.OptionsHelpers.ash_type(),
      default: :string,
      doc: """
      The type of the values to hash. If the inner type stores strings or
      binaries, its native value is hashed. Otherwise, the JSON of its
      embedded value is hashed.
      """
    ],
    inner_constraints: [
      type: :keyword_list,
      default: [],
      doc: "The constraints of `inner_type`."
    ]
  ]

  @moduledoc """
  Represents a value that is stored as its HMAC, so encrypted values can be looked up.

  A builtin type that can be referenced via `:hmac`.

  This type uses `Ecto.HMAC` to hash values. Read its documentation for the
  key format and the security implications.

  You cannot filter on values encrypted with `Ash.Type.Encrypted`. To look
  them up, store the HMAC of the value in a separate attribute and filter on it:

  ```elixir
  attributes do
    attribute :ssn, :encrypted do
      constraints keys: {MyApp.Keys, :encryption_keys, []}
      sensitive? true
      filterable? false
      sortable? false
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

  ### Hashing other values

  The `inner_type` casts the value, and applies its constraints. It is
  `:string` by default.

  If the inner type stores strings or binaries, such as `:string` and
  `:binary`, its native value is hashed. Otherwise, the JSON of its embedded
  value is hashed:

  ```elixir
  attribute :date_of_birth_lookup, :hmac do
    constraints key: {MyApp.Keys, :hmac_key, []}, inner_type: :date
    sensitive? true
  end
  ```

  Hashes match only if the same value always gives the same bytes. Inner
  types without a canonical representation do not compare correctly. For
  example, `:ci_string` keeps the case of the value, and `:map` does not
  guarantee the order of its keys.

  ### Normalization

  To make lookups ignore certain differences, such as dashes and spaces in
  social security numbers, use an inner type that normalizes the value when
  it casts it:

  ```elixir
  defmodule MyApp.Types.SSN do
    use Ash.Type.NewType, subtype_of: :string

    @impl Ash.Type
    def cast_input(ssn, constraints) when is_binary(ssn),
      do: super(String.replace(ssn, ["-", " "], ""), constraints)

    def cast_input(value, constraints), do: super(value, constraints)
  end

  defmodule MyApp.Types.SSNLookup do
    use Ash.Type.NewType,
      subtype_of: :hmac,
      constraints: [key: {MyApp.Keys, :hmac_key, []}, inner_type: MyApp.Types.SSN]
  end
  ```

  ### Constraints

  #{Spark.Options.docs(@constraints)}
  """

  use Ash.Type

  @typedoc """
  An original value before the record is saved, or an `Ash.HMAC` after.
  Pass the type of `inner_type` as `value`.
  """
  @type t(value) :: value | Ash.HMAC.t()

  @typedoc "An original binary before the record is saved, or an `Ash.HMAC` after."
  @type t :: t(binary())

  @impl Ash.Type
  def constraints, do: @constraints

  @constraints_schema Spark.Options.new!(@constraints)

  @impl Ash.Type
  def constraints_schema, do: @constraints_schema

  @impl Ash.Type
  def init(constraints), do: Ash.Type.Encrypted.init_inner_type(constraints)

  @impl Ash.Type
  def storage_type(_), do: :binary

  @impl Ash.Type
  def generator(constraints) do
    {type, inner_constraints} = Ash.Type.Encrypted.inner_type(constraints)
    Ash.Type.generator(type, inner_constraints)
  end

  @impl Ash.Type
  def matches_type?(%Ash.HMAC{}, _), do: true

  def matches_type?(value, constraints) do
    {type, inner_constraints} = Ash.Type.Encrypted.inner_type(constraints)
    Ash.Type.matches_type?(type, value, inner_constraints)
  end

  @impl Ash.Type
  def cast_input(nil, _), do: {:ok, nil}

  def cast_input(%Ash.HMAC{constraints: from} = value, constraints) do
    if same_hashing?(from, constraints),
      do: {:ok, value},
      else: {:error, "the hash was calculated with another key, inner type, or inner constraints"}
  end

  def cast_input(value, constraints) do
    {type, inner_constraints} = Ash.Type.Encrypted.inner_type(constraints)
    Ash.Type.cast_input(type, value, inner_constraints)
  end

  @impl Ash.Type
  def apply_constraints(nil, _), do: {:ok, nil}
  def apply_constraints(%Ash.HMAC{} = value, _), do: {:ok, value}

  def apply_constraints(value, constraints) do
    {type, inner_constraints} = Ash.Type.Encrypted.inner_type(constraints)
    Ash.Type.apply_constraints(type, value, inner_constraints)
  end

  @impl Ash.Type
  def cast_from_untrusted_embedded(value, constraints),
    do: cast_from_embedded(value, constraints)

  @impl Ash.Type
  def cast_stored(nil, _), do: {:ok, nil}

  def cast_stored(value, constraints) when is_binary(value),
    do: {:ok, %Ash.HMAC{hash: value, constraints: constraints}}

  def cast_stored(_, _), do: :error

  @impl Ash.Type
  def dump_to_native(nil, _), do: {:ok, nil}
  def dump_to_native(%Ash.HMAC{hash: hash}, _), do: {:ok, hash}

  def dump_to_native(value, constraints) do
    with {:ok, binary} <- Ash.Type.Encrypted.encode_inner_type(value, constraints) do
      {module, function, args} = Keyword.fetch!(constraints, :key)
      {:ok, Ecto.HMAC.hash(apply(module, function, args), binary)}
    end
  end

  # Embedded values are stored as JSON, so the HMAC is Base64 encoded.
  @impl Ash.Type
  def dump_to_embedded(value, constraints) do
    with {:ok, hash} when is_binary(hash) <- dump_to_native(value, constraints) do
      {:ok, Base.encode64(hash)}
    end
  end

  @impl Ash.Type
  def cast_from_embedded(nil, _), do: {:ok, nil}

  def cast_from_embedded(value, constraints) when is_binary(value) do
    case Base.decode64(value) do
      {:ok, hash} -> cast_stored(hash, constraints)
      :error -> :error
    end
  end

  def cast_from_embedded(_, _), do: :error

  @doc false
  def same_hashing?(left, right),
    do: Enum.all?([:key, :inner_type, :inner_constraints], &(left[&1] == right[&1]))

  @impl Ash.Type
  def equal?(%Ash.HMAC{hash: left}, %Ash.HMAC{hash: right}), do: left == right

  def equal?(%Ash.HMAC{} = left, right) when not is_nil(right),
    do: Ash.HMAC.compare(left, right) == :eq

  def equal?(left, %Ash.HMAC{} = right) when not is_nil(left),
    do: Ash.HMAC.compare(right, left) == :eq

  def equal?(left, right), do: left == right
end
