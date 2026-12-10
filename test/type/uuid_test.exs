# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Type.UUIDTest do
  @moduledoc false
  use ExUnit.Case, async: true

  test "it casts binary UUIDs to string" do
    uuid = "a7cec9ba-15de-4c56-99e4-c2abc91a2209"

    assert {:ok, binary_uuid} = Ash.Type.dump_to_native(Ash.Type.UUID, uuid)
    assert {:ok, ^uuid} = Ash.Type.cast_input(Ash.Type.UUID, binary_uuid)
  end

  test "cast_input/3 accepts valid uuid strings 16 bytes" do
    assert {:ok, "a7cec9ba-15de-4c56-99e4-c2abc91a2209"} =
             Ash.Type.cast_input(Ash.Type.UUID, "a7cec9ba-15de-4c56-99e4-c2abc91a2209")
  end

  test "it returns an error when casting strings with length of 16 bytes" do
    # A bare 16-byte binary is now accepted as a raw UUID (see
    # "cast_input/3 accepts any 16-byte binary" below); this covers the
    # Ash.Type wrapper rejecting a non-canonical value via dump_to_native.
    assert {:error, "is invalid"} =
             Ash.Type.cast_input(Ash.Type.UUID, "not-a-uuid-string")
  end

  test "coerce/2 accepts any 128-bit binary and encodes it" do
    # Create an arbitrary 16-byte (128-bit) binary
    arbitrary_binary = "abcdefghabcdefgh"
    assert byte_size(arbitrary_binary) == 16

    # coerce should accept it and encode it to a UUID string format
    assert {:ok, result} = Ash.Type.coerce(Ash.Type.UUID, arbitrary_binary)
    assert is_binary(result)
    # Should be in UUID format: 8-4-4-4-12 with hyphens
    assert String.length(result) == 36

    assert String.match?(
             result,
             ~r/^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$/
           )
  end

  test "cast_input/3 accepts reordered UUIDs" do
    uuid = "a7cec9ba-15de-6c56-99e4-c2abc91a2209"
    {:ok, binary_uuid} = Ecto.UUID.dump(uuid)

    assert {:ok, ^uuid} = Ash.Type.cast_input(Ash.Type.UUID, binary_uuid)
    assert {:ok, ^uuid} = Ash.Type.cast_input(Ash.Type.UUID, uuid)
    assert {:ok, ^uuid} = Ash.Type.cast_stored(Ash.Type.UUID, binary_uuid)
  end

  test "cast_input/3 accepts UUIDs with any version" do
    for {version, uuid} <- [
          {0, "a7cec9ba-15de-0c56-99e4-c2abc91a2209"},
          {6, "a7cec9ba-15de-6c56-99e4-c2abc91a2209"},
          {8, "a7cec9ba-15de-8c56-99e4-c2abc91a2209"},
          {15, "a7cec9ba-15de-fc56-99e4-c2abc91a2209"}
        ] do
      {:ok, binary_uuid} = Ecto.UUID.dump(uuid)

      assert {:ok, ^uuid} = Ash.Type.cast_input(Ash.Type.UUID, binary_uuid),
             "expected version #{version} binary to cast"

      assert {:ok, ^uuid} = Ash.Type.cast_input(Ash.Type.UUID, uuid),
             "expected version #{version} string to cast"

      assert {:ok, ^uuid} = Ash.Type.cast_stored(Ash.Type.UUID, binary_uuid),
             "expected version #{version} binary to load"
    end
  end

  test "cast_input/3 accepts UUIDs with any variant" do
    for variant <- ["09e4", "f9e4"] do
      uuid = "a7cec9ba-15de-6c56-#{variant}-c2abc91a2209"
      {:ok, binary_uuid} = Ecto.UUID.dump(uuid)

      assert {:ok, ^uuid} = Ash.Type.cast_input(Ash.Type.UUID, binary_uuid),
             "expected variant #{variant} binary to cast"

      assert {:ok, ^uuid} = Ash.Type.cast_stored(Ash.Type.UUID, binary_uuid),
             "expected variant #{variant} binary to load"
    end

    for uuid <- [
          "00000000-0000-0000-0000-000000000000",
          "ffffffff-ffff-ffff-ffff-ffffffffffff"
        ] do
      {:ok, binary_uuid} = Ecto.UUID.dump(uuid)

      assert {:ok, ^uuid} = Ash.Type.cast_input(Ash.Type.UUID, binary_uuid)
      assert {:ok, ^uuid} = Ash.Type.cast_stored(Ash.Type.UUID, binary_uuid)
    end
  end

  test "cast_input/3 accepts any 16-byte binary as a raw UUID" do
    # A raw UUID binary and an arbitrary 16-byte string are byte-identical,
    # so cast_input cannot distinguish them (matching Ecto.UUID.cast/1).
    # Search-string detection must use the canonical text form instead;
    # see the string rejection test below.
    for {value, expected} <- [
          {<<"123456A", 0xC2, 0xA7, "@abc.us">>, "31323334-3536-41c2-a740-6162632e7573"},
          {"abcdefghabcdefgh", "61626364-6566-6768-6162-636465666768"},
          {"abcdef@yahoo.com", "61626364-6566-4079-6168-6f6f2e636f6d"}
        ] do
      assert byte_size(value) == 16
      assert {:ok, ^expected} = Ash.Type.cast_input(Ash.Type.UUID, value)
    end
  end

  test "cast_input/3 rejects non-canonical UUID strings" do
    # The string clause is where search-string protection lives: only the
    # canonical 36-character hyphenated hex form is accepted.
    for value <- [
          "abcdefghabcdefghi",
          "user@example.com!",
          "a7cec9ba-15de-6c56-99e4-c2abc91a220",
          "a7cec9ba-15de-6c56-99e4-c2abc91a2209x",
          "gzcec9ba-15de-6c56-99e4-c2abc91a2209"
        ] do
      assert {:error, "is invalid"} = Ash.Type.cast_input(Ash.Type.UUID, value),
             "expected #{inspect(value)} to be rejected"
    end
  end

  test "coerce/2 accepts valid UUID binary" do
    uuid = "a7cec9ba-15de-4c56-99e4-c2abc91a2209"
    {:ok, binary_uuid} = Ash.Type.dump_to_native(Ash.Type.UUID, uuid)

    assert {:ok, ^uuid} = Ash.Type.coerce(Ash.Type.UUID, binary_uuid)
  end
end
