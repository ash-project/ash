# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Error.Application.RateLimited do
  @moduledoc """
  Used when an external service or dependency rate-limited the request.
  """

  use Splode.Error,
    fields: [:service, :reason, :retryable?, :retry_after],
    class: :application

  def message(%{service: service, reason: reason} = error) do
    "#{service} rate limit exceeded#{reason_fragment(reason)}#{retry_fragment(error)}"
  end

  defp reason_fragment(nil), do: ""
  defp reason_fragment(reason), do: ": #{reason}"

  defp retry_fragment(%{retryable?: true, retry_after: retry_after})
       when not is_nil(retry_after),
       do: ". Retry after #{retry_after}s"

  defp retry_fragment(%{retryable?: true}), do: ". Retryable"
  defp retry_fragment(_), do: ""
end