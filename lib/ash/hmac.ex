# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

if Code.ensure_loaded?(Ecto.HMAC) do
  defmodule Ash.HMAC do
    @moduledoc """
    Represents an HMAC that was read from the data layer.

    For the type implementation, see `Ash.Type.HMAC`.
    """

    @derive {Inspect, only: [:hash]}
    defstruct [:hash, :type, constraints: []]

    @type t :: %__MODULE__{hash: binary(), type: module(), constraints: Ash.Type.constraints()}

    @doc false
    def compare(%__MODULE__{hash: left}, %__MODULE__{hash: right}), do: do_compare(left, right)

    def compare(%__MODULE__{hash: hash, type: type, constraints: constraints}, value) do
      case Ash.Type.HMAC.hash(type, value, constraints) do
        {:ok, value_hash} -> do_compare(hash, value_hash)
        _ -> :gt
      end
    end

    defp do_compare(left, right) when left == right, do: :eq
    defp do_compare(left, right) when left < right, do: :lt
    defp do_compare(_, _), do: :gt
  end

  import Ash.Type.Comparable

  defcomparable left :: Ash.HMAC, right :: BitString do
    Ash.HMAC.compare(left, right)
  end

  defcomparable left :: Ash.HMAC, right :: Ash.HMAC do
    Ash.HMAC.compare(left, right)
  end
end
