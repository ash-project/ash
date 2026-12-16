# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Error.Application.Error do
  @moduledoc """
  A generic application or integration failure.

  Use when no more specific builtin error applies. Optional fields support
  retry hints for callers and API layers.
  """

  use Splode.Error,
    fields: [:message, :service, :reason, :retryable?, :retry_after],
    class: :application

  def message(%{message: message, service: service, reason: reason} = error) do
    base =
      cond do
        message -> message
        reason -> reason
        true -> "Application error"
      end

    base <> service_fragment(service) <> retry_fragment(error)
  end

  defp service_fragment(nil), do: ""
  defp service_fragment(service), do: " (#{service})"

  defp retry_fragment(%{retryable?: true, retry_after: retry_after})
       when not is_nil(retry_after),
       do: ". Retry after #{retry_after}s"

  defp retry_fragment(%{retryable?: true}), do: ". Retryable"
  defp retry_fragment(_), do: ""
end