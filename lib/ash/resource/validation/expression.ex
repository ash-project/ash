# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Resource.Validation.Expression do
  @moduledoc false

  use Ash.Resource.Validation

  @impl true
  def temporal_safe?(_opts), do: true

  @impl true
  def atomic(_changeset, opts, _context) do
    {:atomic, :*, opts[:condition], opts[:error_expr]}
  end
end
