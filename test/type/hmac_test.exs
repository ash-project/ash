# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

if Code.ensure_loaded?(Ecto.HMAC) do
  defmodule Ash.Type.HMACTest do
    use ExUnit.Case, async: true

    defmodule Keys do
      @key :crypto.strong_rand_bytes(32)

      def key, do: %{algorithm: :sha256, key: @key}
    end

    defmodule SSNLookup do
      use Ash.Type.HMAC

      @impl Ash.Type.HMAC
      def encode(ssn, _constraints) when is_binary(ssn),
        do: {:ok, String.replace(ssn, ["-", " "], "")}

      def encode(_, _), do: :error
    end

    defmodule IntegerLookup do
      use Ash.Type.HMAC

      @impl Ash.Type
      def cast_input(nil, _), do: {:ok, nil}
      def cast_input(value, _) when is_integer(value), do: {:ok, value}
      def cast_input(_, _), do: :error

      @impl Ash.Type
      def matches_type?(value, _), do: is_integer(value)

      @impl Ash.Type.HMAC
      def encode(value, _constraints) when is_integer(value),
        do: {:ok, Integer.to_string(value)}

      def encode(_, _), do: :error
    end

    defmodule Person do
      use Ash.Resource, domain: Ash.Type.HMACTest.Domain, data_layer: Ash.DataLayer.Ets

      ets do
        private? true
      end

      actions do
        defaults [:read, create: :*, update: :*]
      end

      attributes do
        uuid_primary_key :id
        attribute :name, :string, public?: true

        attribute :ssn_lookup, :hmac,
          constraints: [key: {Keys, :key, []}],
          public?: true,
          sensitive?: true
      end
    end

    defmodule Domain do
      use Ash.Domain, validate_config_inclusion?: false

      resources do
        resource Person
      end
    end

    @constraints [key: {Keys, :key, []}]
    @ssn "123-45-6789"

    defp constraints(type \\ :hmac) do
      {:ok, constraints} = Ash.Type.init(type, @constraints)
      constraints
    end

    defp hash(value), do: Ecto.HMAC.hash(Keys.key(), value)

    test "is registered as :hmac" do
      assert Ash.Type.get_type(:hmac) == Ash.Type.HMAC
      assert Ash.Type.HMAC.storage_type(constraints()) == :binary
    end

    test "requires the key constraint" do
      assert {:error, _} = Ash.Type.init(:hmac, [])
    end

    test "hashes plain values on dump" do
      hash = hash(@ssn)
      assert {:ok, ^hash} = Ash.Type.dump_to_native(:hmac, @ssn, constraints())
    end

    test "loads the hash as an Ash.HMAC struct" do
      hash = hash(@ssn)
      assert {:ok, %Ash.HMAC{hash: ^hash}} = Ash.Type.cast_stored(:hmac, hash, constraints())
    end

    test "does not hash Ash.HMAC structs again" do
      hash = hash(@ssn)
      {:ok, loaded} = Ash.Type.cast_stored(:hmac, hash, constraints())

      assert {:ok, ^loaded} = Ash.Type.cast_input(:hmac, loaded, constraints())
      assert Ash.Type.matches_type?(:hmac, loaded, constraints())
      assert {:ok, ^hash} = Ash.Type.dump_to_native(:hmac, loaded, constraints())
    end

    test "compares loaded hashes by hash only" do
      hash = hash(@ssn)
      {:ok, loaded} = Ash.Type.cast_stored(:hmac, hash, constraints())
      {:ok, subtype_loaded} = Ash.Type.cast_stored(SSNLookup, hash, constraints(SSNLookup))

      assert Ash.Type.equal?(:hmac, loaded, subtype_loaded)
      assert Comp.equal?(loaded, subtype_loaded)
    end

    test "compares loaded hashes with plain binaries by hashing them" do
      {:ok, loaded} = Ash.Type.cast_stored(:hmac, hash(@ssn), constraints())

      {:ok, normalized} =
        Ash.Type.cast_stored(SSNLookup, hash("123456789"), constraints(SSNLookup))

      assert Comp.equal?(loaded, @ssn)
      assert Comp.equal?(@ssn, loaded)
      refute Comp.equal?(loaded, "999-99-9999")
      assert Comp.equal?(normalized, "123 45 6789")
    end

    test "does not inspect the constraints" do
      {:ok, loaded} = Ash.Type.cast_stored(:hmac, hash(@ssn), constraints())
      inspected = inspect(loaded)

      assert inspected =~ "hash:"
      refute inspected =~ "constraints"
      refute inspected =~ "Keys"
    end

    test "handles nil" do
      assert {:ok, nil} = Ash.Type.cast_input(:hmac, nil, constraints())
      assert {:ok, nil} = Ash.Type.dump_to_native(:hmac, nil, constraints())
      assert {:ok, nil} = Ash.Type.cast_stored(:hmac, nil, constraints())
      assert {:ok, nil} = Ash.Type.dump_to_embedded(:hmac, nil, constraints())
      assert {:ok, nil} = Ash.Type.cast_from_embedded(:hmac, nil, constraints())
    end

    test "stores Base64 encoded hashes in embedded values" do
      hash = hash(@ssn)

      assert {:ok, embedded} = Ash.Type.dump_to_embedded(:hmac, @ssn, constraints())
      assert embedded == Base.encode64(hash)

      assert {:ok, %Ash.HMAC{hash: ^hash} = loaded} =
               Ash.Type.cast_from_embedded(:hmac, embedded, constraints())

      assert {:ok, ^embedded} = Ash.Type.dump_to_embedded(:hmac, loaded, constraints())
    end

    test "subtypes can normalize values" do
      constraints = constraints(SSNLookup)
      hash = hash("123456789")

      assert {:ok, ^hash} = Ash.Type.dump_to_native(SSNLookup, "123-45 6789", constraints)
      assert {:ok, "123-45 6789"} = Ash.Type.cast_input(SSNLookup, "123-45 6789", constraints)
    end

    test "subtypes with their own cast_input/2 accept Ash.HMAC structs" do
      constraints = constraints(IntegerLookup)
      hash = hash("42")
      {:ok, loaded} = Ash.Type.cast_stored(IntegerLookup, hash, constraints)

      assert {:ok, ^hash} = Ash.Type.dump_to_native(IntegerLookup, 42, constraints)
      assert {:ok, ^loaded} = Ash.Type.cast_input(IntegerLookup, loaded, constraints)
      assert Ash.Type.matches_type?(IntegerLookup, loaded, constraints)
      assert {:ok, ^hash} = Ash.Type.dump_to_native(IntegerLookup, loaded, constraints)
      assert {:error, _} = Ash.Type.cast_input(IntegerLookup, "42", constraints)
    end

    describe "in a resource" do
      require Ash.Query

      setup do
        person =
          Person
          |> Ash.Changeset.for_create(:create, %{name: "a", ssn_lookup: @ssn})
          |> Ash.create!()

        %{person: person}
      end

      test "holds the hash after create", %{person: person} do
        hash = hash(@ssn)
        assert %Ash.HMAC{hash: ^hash} = person.ssn_lookup
      end

      test "keeps the hash when other attributes change", %{person: person} do
        person
        |> Ash.Changeset.for_update(:update, %{name: "b"})
        |> Ash.update!()

        hash = hash(@ssn)
        assert %Ash.HMAC{hash: ^hash} = Ash.get!(Person, person.id).ssn_lookup
      end

      test "filters by plain values", %{person: person} do
        assert [%{id: id}] = Person |> Ash.Query.filter(ssn_lookup == ^@ssn) |> Ash.read!()
        assert id == person.id
        assert [] = Person |> Ash.Query.filter(ssn_lookup == "999-99-9999") |> Ash.read!()
        assert [_] = Person |> Ash.Query.filter(ssn_lookup in [^@ssn, "x"]) |> Ash.read!()
      end

      test "filters by loaded values", %{person: person} do
        loaded = person.ssn_lookup
        assert [_] = Person |> Ash.Query.filter(ssn_lookup == ^loaded) |> Ash.read!()
      end

      test "does not hash the hash when copied to another record", %{person: person} do
        copy =
          Person
          |> Ash.Changeset.for_create(:create, %{name: "copy", ssn_lookup: person.ssn_lookup})
          |> Ash.create!()

        hash = hash(@ssn)
        assert %Ash.HMAC{hash: ^hash} = copy.ssn_lookup
      end
    end
  end
end
