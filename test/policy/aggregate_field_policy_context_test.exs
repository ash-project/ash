# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Policy.AggregateFieldPolicyContextTest do
  @moduledoc false
  use ExUnit.Case

  defmodule Bill do
    use Ash.Resource,
      domain: Ash.Test.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private? true
    end

    attributes do
      uuid_primary_key :id
      attribute :amount, :integer, public?: true
      attribute :secret, :integer, public?: true
    end

    actions do
      defaults [:read, create: [:amount, :secret]]
    end

    policies do
      policy always() do
        authorize_if always()
      end
    end

    field_policies do
      field_policy :amount do
        authorize_if context_equals([:shared, :details], true)
      end

      field_policy :secret do
        forbid_if context_equals([:shared, :hide_secret], true)
        authorize_if always()
      end
    end
  end

  setup do
    Ash.create!(Bill, %{amount: 25, secret: 7}, authorize?: false)
    :ok
  end

  test "the field policy of an aggregated field is checked with the caller's context" do
    opts = [context: %{shared: %{details: true}}, authorize?: true, authorize_fields?: true]

    assert {:ok, 25} = Ash.sum(Bill, :amount, opts)
  end

  test "a field policy that forbids based on the caller's context forbids the aggregate" do
    opts = [context: %{shared: %{hide_secret: true}}, authorize?: true, authorize_fields?: true]

    assert {:error, %Ash.Error.Forbidden{}} = Ash.sum(Bill, :secret, opts)
  end
end
