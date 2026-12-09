# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Temporal.Precise.CaptureAsOf do
  @moduledoc """
  Reports the instant a read is made as of back to the caller.
  """
  use Ash.Resource.Preparation

  @impl true
  def temporal_safe?(_opts), do: true

  @impl true
  def prepare(query, _opts, _context) do
    send(self(), {:captured_as_of, query.as_of})
    query
  end
end

defmodule Ash.Test.Temporal.Precise do
  @moduledoc """
  A temporal resource whose period is to the microsecond.
  """
  use Ash.Resource,
    domain: Ash.Test.Domain,
    data_layer: Ash.DataLayer.Ets

  ets do
    private? true
  end

  temporal do
    strategy :context
    attribute :valid_at
  end

  actions do
    defaults [:read, :destroy, create: [:id, :name], update: [:name]]

    read :capture_as_of do
      prepare Ash.Test.Temporal.Precise.CaptureAsOf
    end
  end

  attributes do
    attribute :id, :integer, primary_key?: true, allow_nil?: false, public?: true
    attribute :name, :string, public?: true
  end
end
