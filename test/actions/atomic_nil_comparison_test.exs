# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Actions.AtomicNilComparisonTest do
  @moduledoc false
  use ExUnit.Case, async: true

  require Ash.Query

  alias Ash.Test.Domain, as: Domain

  defmodule Post do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private? true
    end

    policies do
      policy action(:claim) do
        authorize_if changing_attributes(status: [from: nil])
      end

      policy action(:clear) do
        authorize_if changing_attributes(status: [to: nil])
      end

      policy always() do
        authorize_if always()
      end
    end

    actions do
      default_accept :*
      defaults [:read, create: :*]

      update :confirm_password do
        accept []
        argument :password, :string
        argument :password_confirmation, :string
        validate confirm(:password, :password_confirmation)
      end

      update :require_a_or_b do
        accept []
        validate data_one_of(:status, ["a", "b"])
      end

      update :require_a_or_unset do
        accept []
        validate data_one_of(:status, ["a", nil])
      end

      update :claim do
        accept [:status]
      end

      update :clear do
        accept [:status]
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :status, :string, public?: true
    end
  end

  defp update(status, action, input) do
    post =
      Post
      |> Ash.Changeset.for_create(:create, %{status: status})
      |> Ash.create!(authorize?: false)

    Post
    |> Ash.Query.filter(id == ^post.id)
    |> Ash.bulk_update(action, input,
      strategy: :atomic,
      authorize?: true,
      return_records?: true,
      return_errors?: true
    )
    |> case do
      %Ash.BulkResult{status: :success, records: [_]} -> :ok
      %Ash.BulkResult{status: :success, records: []} -> :not_updated
      %Ash.BulkResult{status: :error, errors: [%Ash.Error.Forbidden{} | _]} -> :forbidden
      %Ash.BulkResult{status: :error} -> :invalid
    end
  end

  test "builtin validations and checks compare against nil atomically" do
    expected = [
      {nil, :confirm_password, %{password: "x", password_confirmation: "x"}, :ok},
      {nil, :confirm_password, %{password: "x", password_confirmation: "y"}, :invalid},
      {nil, :confirm_password, %{password: "x", password_confirmation: nil}, :invalid},
      {nil, :confirm_password, %{password: nil, password_confirmation: "x"}, :invalid},
      {nil, :confirm_password, %{password: nil, password_confirmation: nil}, :ok},
      {"a", :require_a_or_b, %{}, :ok},
      {"c", :require_a_or_b, %{}, :invalid},
      {nil, :require_a_or_b, %{}, :invalid},
      {"a", :require_a_or_unset, %{}, :ok},
      {"c", :require_a_or_unset, %{}, :invalid},
      {nil, :require_a_or_unset, %{}, :ok},
      {nil, :claim, %{status: "a"}, :ok},
      {"b", :claim, %{status: "a"}, :not_updated},
      {"a", :clear, %{status: nil}, :ok},
      {"a", :clear, %{status: "b"}, :forbidden}
    ]

    actual =
      Enum.map(expected, fn {status, action, input, _} ->
        {status, action, input, update(status, action, input)}
      end)

    assert actual == expected
  end
end
