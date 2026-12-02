# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

if Code.ensure_loaded?(Ecto.Encrypted) do
  defmodule Ash.Type.EncryptedTest do
    use ExUnit.Case, async: true

    defmodule Keys do
      @v1 :crypto.strong_rand_bytes(32)
      @v2 :crypto.strong_rand_bytes(32)

      def v1, do: [%{tag: "v1", cipher: :aes_256_gcm, key: @v1}]

      def v2,
        do: [%{tag: "v2", cipher: :chacha20_poly1305, key: @v2} | v1()]
    end

    defmodule EncryptedMap do
      use Ash.Type.Encrypted

      @impl Ash.Type
      def cast_input(nil, _), do: {:ok, nil}
      def cast_input(value, _) when is_map(value), do: {:ok, value}
      def cast_input(_, _), do: :error

      @impl Ash.Type.Encrypted
      def encode(value, _constraints), do: {:ok, Jason.encode!(value)}

      @impl Ash.Type.Encrypted
      def decode(binary, _constraints), do: Jason.decode(binary)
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

    test "subtypes can encrypt other values" do
      constraints = constraints(EncryptedMap)
      value = %{"a" => 1}

      assert {:ok, ^value} = Ash.Type.cast_input(EncryptedMap, value, constraints)
      assert {:error, _} = Ash.Type.cast_input(EncryptedMap, "a", constraints)
      assert {:ok, dumped} = Ash.Type.dump_to_native(EncryptedMap, value, constraints)
      assert {:ok, ^value} = Ash.Type.cast_stored(EncryptedMap, dumped, constraints)
      assert {:ok, embedded} = Ash.Type.dump_to_embedded(EncryptedMap, value, constraints)
      assert {:ok, ^value} = Ash.Type.cast_from_embedded(EncryptedMap, embedded, constraints)
    end
  end
end
