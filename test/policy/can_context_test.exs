# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Policy.CanContextTest do
  @moduledoc false
  use ExUnit.Case, async: true

  defmodule Domain do
    @moduledoc false
    use Ash.Domain, validate_config_inclusion?: false

    resources do
      allow_unregistered? true
    end
  end

  defmodule Ticket do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private? true
    end

    attributes do
      uuid_primary_key :id
    end

    actions do
      defaults [:read, :destroy, create: [], update: []]

      action :ping, :boolean do
        run fn _, _ -> {:ok, true} end
      end
    end

    policies do
      policy always() do
        # strict, so a failing read is forbidden instead of filtered to nothing
        # regardless of `no_filter_static_forbidden_reads?`
        access_type :strict
        authorize_if context_equals([:shared, :ok], true)
      end
    end
  end

  @yes %{shared: %{ok: true}}
  @no %{shared: %{ok: false}}

  describe "the `context` option is applied to a built subject" do
    test "query" do
      query = Ash.Query.for_read(Ticket, :read, %{}, context: @yes)
      refute Ash.can?(query, nil, context: @no)
      assert Ash.can?(Ash.Query.for_read(Ticket, :read, %{}, context: @no), nil, context: @yes)
    end

    test "create changeset" do
      changeset = Ash.Changeset.for_create(Ticket, :create, %{}, context: @yes)
      refute Ash.can?(changeset, nil, context: @no)

      changeset = Ash.Changeset.for_create(Ticket, :create, %{}, context: @no)
      assert Ash.can?(changeset, nil, context: @yes)
    end

    test "update changeset" do
      ticket = Ash.create!(Ticket, %{}, authorize?: false)

      changeset = Ash.Changeset.for_update(ticket, :update, %{}, context: @yes)
      refute Ash.can?(changeset, nil, context: @no)

      changeset = Ash.Changeset.for_update(ticket, :update, %{}, context: @no)
      assert Ash.can?(changeset, nil, context: @yes)
    end

    test "action input" do
      input = Ash.ActionInput.for_action(Ticket, :ping, %{}, context: @yes)
      refute Ash.can?(input, nil, context: @no)

      input = Ash.ActionInput.for_action(Ticket, :ping, %{}, context: @no)
      assert Ash.can?(input, nil, context: @yes)
    end

    test "agrees with the action it is authorizing" do
      Ash.create!(Ticket, %{}, authorize?: false)
      query = Ash.Query.for_read(Ticket, :read, %{}, context: @yes)

      refute Ash.can?(query, nil, context: @no)
      assert {:error, %Ash.Error.Forbidden{}} = Ash.read(query, context: @no, authorize?: true)

      query = Ash.Query.for_read(Ticket, :read, %{}, context: @no)

      assert Ash.can?(query, nil, context: @yes)
      assert {:ok, [_]} = Ash.read(query, context: @yes, authorize?: true)
    end
  end
end
