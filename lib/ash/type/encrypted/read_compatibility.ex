# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Type.Encrypted.ReadCompatibility do
  @moduledoc """
  Reads values that were encrypted in another format, for example by `AshCloak`.

  Set it with the `read_compatibility` constraint of `Ash.Type.Encrypted`.
  Ash calls it only for stored values that `Ecto.Encrypted` cannot decrypt.
  Ash always writes values in the format of `Ecto.Encrypted`. So when Ash
  reads a value and writes it again, the value is migrated.
  """

  @doc """
  Decrypts a stored value, and returns the decrypted value.

  `opts` are the options given with the module in the `read_compatibility`
  constraint. `constraints` are the constraints of the attribute.
  """
  @callback decrypt(
              stored :: binary(),
              opts :: Keyword.t(),
              constraints :: Ash.Type.constraints()
            ) ::
              {:ok, term()} | :error
end
