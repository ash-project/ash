# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.HMAC do
  @moduledoc """
  Represents an HMAC that was read from the data layer.

  For the type implementation, see `Ash.Type.HMAC`.
  """

  @derive {Inspect, only: [:hash]}
  defstruct [:hash, constraints: []]

  @type t :: %__MODULE__{hash: binary(), constraints: Ash.Type.constraints()}

  @doc false
  def compare(%__MODULE__{hash: left_hash} = left, %__MODULE__{hash: right_hash} = right) do
    if Ash.Type.HMAC.same_hashing?(left.constraints, right.constraints) do
      do_compare(left_hash, right_hash)
    else
      raise ArgumentError,
            "cannot compare hashes that were calculated with another key, inner type, or inner constraints"
    end
  end

  def compare(%__MODULE__{hash: hash, constraints: constraints}, value) do
    with {:ok, value} <- Ash.Type.HMAC.cast_input(value, constraints),
         {:ok, value_hash} when is_binary(value_hash) <-
           Ash.Type.HMAC.dump_to_native(value, constraints) do
      do_compare(hash, value_hash)
    else
      _ -> :gt
    end
  end

  defp do_compare(left, right) when left == right, do: :eq
  defp do_compare(left, right) when left < right, do: :lt
  defp do_compare(_, _), do: :gt
end

import Ash.Type.Comparable

defcomparable left :: Ash.HMAC, right :: Any do
  Ash.HMAC.compare(left, right)
end

defcomparable left :: Ash.HMAC, right :: Ash.HMAC do
  Ash.HMAC.compare(left, right)
end
