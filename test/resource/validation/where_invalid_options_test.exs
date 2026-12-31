# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Resource.Validation.WhereInvalidOptionsTest do
  @moduledoc false
  use ExUnit.Case, async: true

  alias Ash.Test.Domain, as: Domain

  defmodule Post do
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    actions do
      create :create do
        accept [:status, :limit]

        validate compare(:limit, less_than: 10) do
          where compare(:status, equals: "limited")
        end
      end

      create :valid_condition do
        accept [:status, :limit]

        validate compare(:limit, less_than: 10) do
          where compare(:status, is_equal: "limited")
        end
      end

      read :read do
        primary? true
        argument :limit, :integer

        validate compare(:limit, less_than: 10) do
          where compare(:limit, equals: 11)
        end
      end

      read :prepared do
        argument :limit, :integer

        prepare build(limit: 1) do
          where compare(:limit, equals: 11)
        end
      end

      action :run, :integer do
        argument :limit, :integer

        validate compare(:limit, less_than: 10) do
          where compare(:limit, equals: 11)
        end

        run fn input, _ -> {:ok, input.arguments.limit} end
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :status, :string, public?: true
      attribute :limit, :integer, public?: true
    end
  end

  @message ~r/invalid options for `where` condition Ash.Resource.Validation.Compare.*equals/s

  test "changesets raise rather than skip the validation" do
    assert_raise Ash.Error.Unknown, @message, fn ->
      Ash.Changeset.for_create(Post, :create, %{status: "limited", limit: 11})
    end
  end

  test "queries raise rather than skip the validation or preparation" do
    for action <- [:read, :prepared] do
      assert_raise ArgumentError, @message, fn ->
        Ash.Query.for_read(Post, action, %{limit: 11})
      end
    end
  end

  test "generic actions raise rather than skip the validation" do
    assert_raise ArgumentError, @message, fn ->
      Ash.ActionInput.for_action(Post, :run, %{limit: 11})
    end
  end

  test "a valid condition still decides whether the validation runs" do
    refute Ash.Changeset.for_create(Post, :valid_condition, %{status: "limited", limit: 11}).valid?

    assert Ash.Changeset.for_create(Post, :valid_condition, %{status: "open", limit: 11}).valid?
  end
end
