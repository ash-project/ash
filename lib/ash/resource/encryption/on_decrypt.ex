# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Resource.Encryption.OnDecrypt do
  @moduledoc """
  The behaviour for a callback that runs before encrypted values are decrypted.

  Ash calls it once for each attribute and batch of records, after field
  policies. It only receives values that will be returned.

  Return `:ok` to decrypt the values, or `:forbidden` to return them as
  `Ash.ForbiddenField` instead.
  """

  defmodule Context do
    @moduledoc "The context for an `Ash.Resource.Encryption.OnDecrypt` callback."
    defstruct [:actor, :tenant, :authorize?, :tracer, source_context: %{}]

    @type t :: %__MODULE__{
            actor: Ash.Resource.Record.t() | nil,
            tenant: term(),
            authorize?: boolean() | nil,
            tracer: Ash.Tracer.t() | [Ash.Tracer.t()] | nil,
            source_context: map()
          }
  end

  @callback on_decrypt(
              records :: [Ash.Resource.Record.t()],
              attribute :: atom(),
              opts :: Keyword.t(),
              context :: Context.t()
            ) :: :ok | :forbidden

  defmacro __using__(_) do
    quote do
      @behaviour Ash.Resource.Encryption.OnDecrypt
    end
  end
end

defmodule Ash.Resource.Encryption.OnDecrypt.Function do
  @moduledoc false
  use Ash.Resource.Encryption.OnDecrypt

  @impl true
  def on_decrypt(records, attribute, [fun: {m, f, a}], context) do
    apply(m, f, [records, attribute, context | a])
  end

  def on_decrypt(records, attribute, [fun: fun], context) do
    fun.(records, attribute, context)
  end
end
