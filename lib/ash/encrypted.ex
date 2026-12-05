# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Encrypted do
  @moduledoc """
  Represents an encrypted value that was read from the data layer, but not decrypted.

  `Ash.Type.Encrypted` returns this struct when its `decrypt?` constraint is `false`.

  For the type implementation, see `Ash.Type.Encrypted`.
  """

  @derive {Inspect, only: []}
  defstruct [:ciphertext, constraints: []]

  @type t :: %__MODULE__{ciphertext: binary(), constraints: Ash.Type.constraints()}

  @doc "Decrypts the value."
  @spec decrypt(t()) :: {:ok, term()} | :error
  def decrypt(%__MODULE__{ciphertext: ciphertext, constraints: constraints}),
    do: Ash.Type.Encrypted.decrypt(ciphertext, constraints)

  # The struct holds a ciphertext, which differs each time a value is
  # encrypted. Comparing it would give wrong results, for example in
  # validations.
  @doc false
  @spec compare(term(), term()) :: no_return()
  def compare(_left, _right) do
    raise ArgumentError,
          "Cannot compare a value that is not decrypted. " <>
            "Decrypt it with `Ash.Encrypted.decrypt/1`, or set `decrypt?: true`."
  end
end

import Ash.Type.Comparable

# `compare/2` always raises. `apply/3` keeps the type checker from flagging
# the result clauses of `defcomparable` as unreachable.
defcomparable left :: Ash.Encrypted, right :: Any do
  apply(Ash.Encrypted, :compare, [left, right])
end
