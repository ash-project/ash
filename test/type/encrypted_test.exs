# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Type.EncryptedTest do
  use ExUnit.Case, async: true

  defmodule Keys do
    @v1 :crypto.strong_rand_bytes(32)
    @v2 :crypto.strong_rand_bytes(32)

    def v1, do: [%{tag: "v1", cipher: :aes_256_gcm, key: @v1}]

    def v2,
      do: [%{tag: "v2", cipher: :chacha20_poly1305, key: @v2} | v1()]
  end

  defmodule EncryptedDate do
    use Ash.Type.NewType,
      subtype_of: :encrypted,
      constraints: [keys: {Ash.Type.EncryptedTest.Keys, :v1, []}, inner_type: :date]
  end

  defmodule Legacy do
    @behaviour Ash.Type.Encrypted.ReadCompatibility

    @impl true
    def decrypt("legacy:" <> value, opts, _constraints),
      do: {:ok, Keyword.get(opts, :prefix, "") <> value}

    def decrypt(_stored, _opts, _constraints), do: :error
  end

  defmodule Person do
    use Ash.Resource, domain: Ash.Type.EncryptedTest.Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    actions do
      defaults [:read, create: [:ssn, :note, :born_on, :ssns]]

      update :require_note do
        require_atomic? false
        validate attribute_equals(:note, "hello")
      end
    end

    attributes do
      uuid_primary_key :id

      attribute :ssn, :encrypted do
        constraints keys: {Ash.Type.EncryptedTest.Keys, :v1, []}
        public? true
        sensitive? true
        filterable? false
        sortable? false
      end

      attribute :note, :encrypted do
        constraints keys: {Ash.Type.EncryptedTest.Keys, :v1, []}, decrypt?: false
        sensitive? true
      end

      attribute :born_on, EncryptedDate,
        public?: true,
        sensitive?: true,
        filterable?: false,
        sortable?: false

      attribute :ssns, {:array, :encrypted},
        constraints: [items: [keys: {Ash.Type.EncryptedTest.Keys, :v1, []}]],
        public?: true,
        sensitive?: true,
        filterable?: false,
        sortable?: false
    end

    calculations do
      calculate :ssn_length, :integer, expr(string_length(ssn))
      calculate :ssn_has_dash?, :boolean, expr(contains(ssn, "-"))
      calculate :born_this_millennium?, :boolean, expr(born_on >= type("2000-01-01", :date))
      calculate :note_length, :integer, expr(string_length(note))
    end
  end

  defmodule Upcased do
    use Ash.Type.NewType, subtype_of: :string

    @impl Ash.Type
    def handle_change(_old_value, new_value, _constraints), do: {:ok, String.upcase(new_value)}

    @impl Ash.Type
    def prepare_change(_old_value, new_value, _constraints), do: {:ok, String.trim(new_value)}
  end

  defmodule Domain do
    use Ash.Domain, validate_config_inclusion?: false

    resources do
      resource Person
    end
  end

  @constraints [keys: {Keys, :v1, []}]

  defp constraints(type \\ :encrypted, constraints \\ @constraints) do
    {:ok, constraints} = Ash.Type.init(type, constraints)
    constraints
  end

  test "is registered as :encrypted" do
    assert Ash.Type.get_type(:encrypted) == Ash.Type.Encrypted
    assert Ash.Type.Encrypted.storage_type(constraints()) == :binary
  end

  test "has unstable storage" do
    assert Ash.Type.storage_stability(:encrypted, constraints()) == :runtime

    assert Ash.Type.storage_stability(
             :encrypted,
             constraints(:encrypted, keys: {Keys, :v1, []}, decrypt?: false)
           ) == :opaque

    assert Ash.Type.storage_stability(EncryptedDate, []) == :runtime
  end

  test "requires the keys constraint" do
    assert {:error, _} = Ash.Type.init(:encrypted, [])
  end

  test "casts only binaries by default" do
    assert {:ok, "secret"} = Ash.Type.cast_input(:encrypted, "secret", constraints())
    assert {:ok, nil} = Ash.Type.cast_input(:encrypted, nil, constraints())
    assert {:error, _} = Ash.Type.cast_input(:encrypted, 1, constraints())
  end

  test "encrypts on dump and decrypts on load" do
    assert {:ok, dumped} = Ash.Type.dump_to_native(:encrypted, "secret", constraints())
    assert is_binary(dumped)
    refute dumped =~ "secret"

    assert {:ok, other} = Ash.Type.dump_to_native(:encrypted, "secret", constraints())
    assert dumped != other

    assert {:ok, "secret"} = Ash.Type.cast_stored(:encrypted, dumped, constraints())
  end

  test "handles nil" do
    assert {:ok, nil} = Ash.Type.dump_to_native(:encrypted, nil, constraints())
    assert {:ok, nil} = Ash.Type.cast_stored(:encrypted, nil, constraints())
    assert {:ok, nil} = Ash.Type.dump_to_embedded(:encrypted, nil, constraints())
    assert {:ok, nil} = Ash.Type.cast_from_embedded(:encrypted, nil, constraints())
  end

  test "decrypts values encrypted with an older key" do
    {:ok, dumped} = Ash.Type.dump_to_native(:encrypted, "secret", constraints())

    assert {:ok, "secret"} =
             Ash.Type.cast_stored(
               :encrypted,
               dumped,
               constraints(:encrypted, keys: {Keys, :v2, []})
             )
  end

  test "fails to load tampered or unknown values" do
    {:ok, dumped} = Ash.Type.dump_to_native(:encrypted, "secret", constraints())
    tampered = binary_part(dumped, 0, byte_size(dumped) - 1) <> <<0>>

    assert :error = Ash.Type.Encrypted.cast_stored(tampered, constraints())
    assert :error = Ash.Type.Encrypted.cast_stored("garbage", constraints())
  end

  test "stores Base64 encoded ciphertext in embedded values" do
    assert {:ok, embedded} = Ash.Type.dump_to_embedded(:encrypted, "secret", constraints())
    assert {:ok, ciphertext} = Base.decode64(embedded)
    refute ciphertext =~ "secret"
    assert {:ok, "secret"} = Ash.Type.cast_from_embedded(:encrypted, embedded, constraints())
  end

  test "supports arrays" do
    type = {:array, :encrypted}
    constraints = constraints(type, items: @constraints)

    assert {:ok, dumped} = Ash.Type.dump_to_native(type, ["a", "b"], constraints)
    assert {:ok, ["a", "b"]} = Ash.Type.cast_stored(type, dumped, constraints)
  end

  test "encrypts the JSON of the embedded value of the inner type" do
    constraints =
      constraints(:encrypted,
        keys: {Keys, :v1, []},
        inner_type: :map,
        inner_constraints: [fields: [count: [type: :integer]]]
      )

    assert {:ok, value} = Ash.Type.cast_input(:encrypted, %{"count" => "1"}, constraints)
    assert {:ok, %{count: 1}} = Ash.Type.apply_constraints(:encrypted, value, constraints)
    assert {:error, _} = Ash.Type.cast_input(:encrypted, "a", constraints)
    assert Ash.Type.matches_type?(:encrypted, %{count: 1}, constraints)
    refute Ash.Type.matches_type?(:encrypted, "a", constraints)

    assert {:ok, dumped} = Ash.Type.dump_to_native(:encrypted, %{count: 1}, constraints)
    assert {:ok, ~s({"count":1})} = Ash.Type.cast_stored(:encrypted, dumped, constraints())
    assert {:ok, %{count: 1}} = Ash.Type.cast_stored(:encrypted, dumped, constraints)

    assert {:ok, embedded} = Ash.Type.dump_to_embedded(:encrypted, %{count: 1}, constraints)
    assert {:ok, %{count: 1}} = Ash.Type.cast_from_embedded(:encrypted, embedded, constraints)
  end

  test "encrypts the native value of inner types that store binaries" do
    constraints = constraints(:encrypted, keys: {Keys, :v1, []}, inner_type: :binary)
    value = <<0, 255, 1>>

    assert {:ok, dumped} = Ash.Type.dump_to_native(:encrypted, value, constraints)
    assert {:ok, ^value} = Ash.Type.cast_stored(:encrypted, dumped, constraints)
  end

  test "applies the constraints of the inner type" do
    constraints =
      constraints(:encrypted,
        keys: {Keys, :v1, []},
        inner_type: :integer,
        inner_constraints: [max: 10]
      )

    assert {:ok, 5} = Ash.Type.apply_constraints(:encrypted, 5, constraints)
    assert {:error, _} = Ash.Type.apply_constraints(:encrypted, 11, constraints)
  end

  test "returns Ash.Encrypted structs with decrypt?: false" do
    constraints = constraints(:encrypted, keys: {Keys, :v1, []}, decrypt?: false)
    {:ok, dumped} = Ash.Type.dump_to_native(:encrypted, "secret", constraints)

    assert {:ok, %Ash.Encrypted{ciphertext: ^dumped} = encrypted} =
             Ash.Type.cast_stored(:encrypted, dumped, constraints)

    assert {:ok, "secret"} = Ash.Encrypted.decrypt(encrypted)
    assert {:ok, ^encrypted} = Ash.Type.cast_input(:encrypted, encrypted, constraints)
    assert {:ok, ^encrypted} = Ash.Type.apply_constraints(:encrypted, encrypted, constraints)
    assert Ash.Type.matches_type?(:encrypted, encrypted, constraints)
    assert {:ok, ^dumped} = Ash.Type.dump_to_native(:encrypted, encrypted, constraints)
    assert inspect(encrypted) == "#Ash.Encrypted<...>"

    {:ok, embedded} = Ash.Type.dump_to_embedded(:encrypted, encrypted, constraints)

    assert {:ok, %Ash.Encrypted{ciphertext: ^dumped}} =
             Ash.Type.cast_from_embedded(:encrypted, embedded, constraints)
  end

  test "encrypts Ash.Encrypted structs again unless the first key encrypted them" do
    v1 = constraints(:encrypted, keys: {Keys, :v1, []}, decrypt?: false)
    v2 = constraints(:encrypted, keys: {Keys, :v2, []}, decrypt?: false)
    {:ok, dumped} = Ash.Type.dump_to_native(:encrypted, "secret", v1)
    {:ok, encrypted} = Ash.Type.cast_stored(:encrypted, dumped, v2)

    assert {:ok, <<1, 2, "v2", _::binary>> = rotated} =
             Ash.Type.dump_to_native(:encrypted, encrypted, v2)

    {:ok, encrypted} = Ash.Type.cast_stored(:encrypted, rotated, v2)
    assert {:ok, ^rotated} = Ash.Type.dump_to_native(:encrypted, encrypted, v2)
    assert {:ok, "secret"} = Ash.Encrypted.decrypt(encrypted)
  end

  test "refuses Ash.Encrypted structs of attributes that encrypt differently" do
    strings = constraints(:encrypted, keys: {Keys, :v1, []}, decrypt?: false)
    {:ok, dates} = Ash.Type.init(EncryptedDate, decrypt?: false)
    {:ok, dumped} = Ash.Type.dump_to_native(:encrypted, "2026-12-03", strings)
    {:ok, encrypted} = Ash.Type.cast_stored(:encrypted, dumped, strings)

    assert {:error, _} = Ash.Type.cast_input(EncryptedDate, encrypted, dates)
  end

  test "passes changes on to the inner type" do
    constraints = constraints(:encrypted, keys: {Keys, :v1, []}, inner_type: Upcased)

    assert {:ok, "NEW"} = Ash.Type.handle_change(:encrypted, "old", "new", constraints)
    assert {:ok, "new"} = Ash.Type.prepare_change(:encrypted, "old", " new ", constraints)

    {:ok, dumped} = Ash.Type.dump_to_native(:encrypted, "old", constraints)

    {:ok, encrypted} =
      Ash.Type.cast_stored(:encrypted, dumped, Keyword.put(constraints, :decrypt?, false))

    assert {:ok, "new"} = Ash.Type.handle_change(:encrypted, encrypted, "new", constraints)
  end

  test "decrypts Ash.Encrypted structs with the inner type" do
    {:ok, constraints} = Ash.Type.init(EncryptedDate, decrypt?: false)
    {:ok, dumped} = Ash.Type.dump_to_native(EncryptedDate, ~D[2026-12-03], constraints)

    assert {:ok, %Ash.Encrypted{} = encrypted} =
             Ash.Type.cast_stored(EncryptedDate, dumped, constraints)

    assert {:ok, ^encrypted} = Ash.Type.cast_input(EncryptedDate, encrypted, constraints)
    assert {:ok, ~D[2026-12-03]} = Ash.Encrypted.decrypt(encrypted)
  end

  test "new types can set the keys and the inner type" do
    {:ok, constraints} = Ash.Type.init(EncryptedDate, [])

    assert {:ok, ~D[2026-12-03]} = Ash.Type.cast_input(EncryptedDate, "2026-12-03", constraints)
    assert {:ok, dumped} = Ash.Type.dump_to_native(EncryptedDate, ~D[2026-12-03], constraints)
    assert {:ok, ~D[2026-12-03]} = Ash.Type.cast_stored(EncryptedDate, dumped, constraints)
  end

  describe "read_compatibility" do
    test "reads values that Ecto.Encrypted cannot decrypt" do
      constraints = constraints(:encrypted, keys: {Keys, :v1, []}, read_compatibility: Legacy)

      assert {:ok, "secret"} = Ash.Type.cast_stored(:encrypted, "legacy:secret", constraints)
      assert :error = Ash.Type.Encrypted.cast_stored("garbage", constraints)
    end

    test "passes the options" do
      constraints =
        constraints(:encrypted,
          keys: {Keys, :v1, []},
          read_compatibility: {Legacy, prefix: "old-"}
        )

      assert {:ok, "old-secret"} = Ash.Type.cast_stored(:encrypted, "legacy:secret", constraints)
    end

    test "writes values in the format of Ecto.Encrypted" do
      constraints = constraints(:encrypted, keys: {Keys, :v1, []}, read_compatibility: Legacy)
      {:ok, value} = Ash.Type.cast_stored(:encrypted, "legacy:secret", constraints)
      {:ok, dumped} = Ash.Type.dump_to_native(:encrypted, value, constraints)

      assert {:ok, "secret"} = Ash.Type.cast_stored(:encrypted, dumped, constraints())
    end

    test "reads values with decrypt?: false" do
      constraints =
        constraints(:encrypted,
          keys: {Keys, :v1, []},
          read_compatibility: Legacy,
          decrypt?: false
        )

      assert {:ok, %Ash.Encrypted{} = encrypted} =
               Ash.Type.cast_stored(:encrypted, "legacy:secret", constraints)

      assert {:ok, "secret"} = Ash.Encrypted.decrypt(encrypted)
    end

    test "writes values with decrypt?: false in the format of Ecto.Encrypted" do
      constraints =
        constraints(:encrypted,
          keys: {Keys, :v1, []},
          read_compatibility: Legacy,
          decrypt?: false
        )

      {:ok, encrypted} = Ash.Type.cast_stored(:encrypted, "legacy:secret", constraints)
      {:ok, dumped} = Ash.Type.dump_to_native(:encrypted, encrypted, constraints)

      assert {:ok, "secret"} = Ash.Type.cast_stored(:encrypted, dumped, constraints())
    end

    test "without it, fails to read values in other formats" do
      assert :error = Ash.Type.Encrypted.cast_stored("legacy:secret", constraints())
    end
  end

  test "warns about attributes that are not safe" do
    output =
      ExUnit.CaptureIO.capture_io(:stderr, fn ->
        defmodule Unsafe do
          use Ash.Resource,
            domain: Ash.Type.EncryptedTest.Domain,
            validate_domain_inclusion?: false,
            data_layer: Ash.DataLayer.Ets

          attributes do
            uuid_primary_key :id

            attribute :ssn, :encrypted,
              constraints: [keys: {Ash.Type.EncryptedTest.Keys, :v1, []}, decrypt?: false],
              public?: true

            attribute :born_on, Ash.Type.EncryptedTest.EncryptedDate,
              sensitive?: true,
              filterable?: false,
              sortable?: false
          end
        end
      end)

    assert output =~ "Unsafe.ssn: set `sensitive? true`"
    assert output =~ "Unsafe.ssn: do not make the attribute public"
    refute output =~ "Unsafe.born_on"
  end

  test "runs expression calculations on the decrypted values" do
    Person
    |> Ash.Changeset.for_create(:create, %{ssn: "123-45-6789", born_on: ~D[2001-02-03]})
    |> Ash.create!()

    assert [%{ssn_length: 11, ssn_has_dash?: true, born_this_millennium?: true}] =
             Person
             |> Ash.Query.load([:ssn_length, :ssn_has_dash?, :born_this_millennium?])
             |> Ash.read!()
  end

  test "rejects functions on values that are not decrypted" do
    assert_raise Ash.Error.Unknown, ~r/`string_length` cannot be applied to `note`/, fn ->
      Person |> Ash.Query.load(:note_length) |> Ash.read!()
    end
  end

  test "cannot compare values that are not decrypted" do
    encrypted = %Ash.Encrypted{ciphertext: "x", constraints: []}

    assert_raise ArgumentError, ~r/Cannot compare a value that is not decrypted/, fn ->
      Comp.equal?(encrypted, "x")
    end

    assert_raise ArgumentError, ~r/Cannot compare a value that is not decrypted/, fn ->
      Comp.equal?("x", encrypted)
    end
  end

  test "validations fail instead of comparing values that are not decrypted" do
    person =
      Person |> Ash.Changeset.for_create(:create, %{note: "hello"}) |> Ash.create!()

    assert_raise Ash.Error.Unknown, ~r/Cannot compare a value that is not decrypted/, fn ->
      person |> Ash.Changeset.for_update(:require_note, %{}) |> Ash.update!()
    end
  end

  test "encrypts and decrypts attributes of a resource" do
    Person
    |> Ash.Changeset.for_create(:create, %{
      ssn: "secret",
      born_on: ~D[2026-12-03],
      ssns: ["a", "b"]
    })
    |> Ash.create!()

    assert [%{ssn: "secret", born_on: ~D[2026-12-03], ssns: ["a", "b"]}] = Ash.read!(Person)
  end
end
