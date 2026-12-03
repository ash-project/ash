# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Resource.Aggregate.CustomAggregate do
  @moduledoc """
  The root behavior for a custom aggregate.

  See data layers for their implementation of custom aggregates.
  """
  @type t :: {module(), Keyword.t()}
  @callback describe(t()) :: String.t()

  @doc """
  The least stable storage of the aggregated field that this aggregate supports.

  Storage stabilities go from `:stable` to `:runtime` to `:opaque`. Return
  `:opaque` if the aggregate only counts or returns the stored values, and
  does not compare them. Defaults to `:stable`. See
  `c:Ash.Type.storage_stability/1`.
  """
  @callback min_supported_storage_stability(opts :: Keyword.t()) :: Ash.Type.storage_stability()

  defmacro __using__(_) do
    quote do
      @behaviour Ash.Resource.Aggregate.CustomAggregate

      def describe({module, opts}) do
        inspect({module, opts})
      end

      def min_supported_storage_stability(_opts), do: :stable

      defoverridable describe: 1, min_supported_storage_stability: 1
    end
  end
end
