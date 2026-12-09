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
end
