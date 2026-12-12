# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.DataLayer.TransactionReasonTest do
  @moduledoc false
  use ExUnit.Case, async: true

  alias Ash.Test.Domain, as: Domain

  defmodule ReportingEts do
    @moduledoc false
    # ETS, except that each transaction's reason is sent to the calling process.
    use Spark.Dsl.Extension,
      sections: Ash.DataLayer.Ets.sections(),
      transformers: Ash.DataLayer.Ets.transformers()

    @behaviour Ash.DataLayer

    callbacks = Ash.DataLayer.behaviour_info(:callbacks)

    for {name, arity} = function <- Ash.DataLayer.Ets.__info__(:functions),
        function in callbacks,
        name not in [:can?, :transaction, :rollback, :in_transaction?] do
      args = Macro.generate_arguments(arity, __MODULE__)

      @impl true
      def unquote(name)(unquote_splicing(args)) do
        Ash.DataLayer.Ets.unquote(name)(unquote_splicing(args))
      end
    end

    @impl true
    def can?(_, :transact), do: true
    def can?(resource, feature), do: Ash.DataLayer.Ets.can?(resource, feature)

    @impl true
    def in_transaction?(_), do: Process.get({__MODULE__, :in_transaction?}, false)

    @impl true
    def rollback(_, value), do: throw({__MODULE__, :rollback, value})

    @impl true
    def transaction(_resource, func, _timeout, reason) do
      send(self(), {:transaction_reason, reason})
      in_transaction? = Process.put({__MODULE__, :in_transaction?}, true)

      try do
        {:ok, func.()}
      catch
        {__MODULE__, :rollback, value} -> {:error, value}
      after
        Process.put({__MODULE__, :in_transaction?}, in_transaction? || false)
      end
    end
  end

  defmodule AfterAction do
    @moduledoc false
    # An after action hook, which an atomic bulk action runs in a transaction.
    use Ash.Resource.Change

    @impl true
    def change(changeset, _opts, _context),
      do: Ash.Changeset.after_action(changeset, fn _changeset, record -> {:ok, record} end)

    @impl true
    def atomic(changeset, opts, context), do: {:ok, change(changeset, opts, context)}
  end

  defmodule Post do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: ReportingEts

    ets do
      private? true
    end

    attributes do
      uuid_primary_key :id
      attribute :title, :string, public?: true
    end

    actions do
      default_accept :*
      defaults [:read]

      create :create do
        primary? true
        argument :prefix, :string
      end

      update :rename do
        accept []
        require_atomic? false
        argument :new_title, :string, allow_nil?: false
        change set_attribute(:title, arg(:new_title))
      end

      update :rename_atomic do
        accept []
        argument :new_title, :string, allow_nil?: false
        change atomic_update(:title, expr(^arg(:new_title)))
        change AfterAction
      end

      destroy :destroy do
        require_atomic? false
        argument :because, :string
      end

      destroy :destroy_atomic do
        argument :because, :string
        change AfterAction
      end
    end
  end

  defp reasons(type) do
    receive do
      {:transaction_reason, %{type: ^type} = reason} -> [reason | reasons(type)]
    after
      0 -> []
    end
  end

  test "a create's transaction carries the action's arguments" do
    Ash.create!(Post, %{title: "title", prefix: "a"})

    assert [%{metadata: %{resource: Post, action: :create, arguments: %{prefix: "a"}}}] =
             reasons(:create)
  end

  test "an update's transaction carries the action's arguments" do
    post = Ash.create!(Post, %{title: "title"})
    Ash.update!(post, %{new_title: "renamed"}, action: :rename)

    assert [%{metadata: %{action: :rename, arguments: %{new_title: "renamed"}}}] =
             reasons(:update)
  end

  test "a destroy's transaction carries the action's arguments" do
    post = Ash.create!(Post, %{title: "title"})
    post |> Ash.Changeset.for_destroy(:destroy, %{because: "done"}) |> Ash.destroy!()

    assert [%{metadata: %{action: :destroy, arguments: %{because: "done"}}}] =
             reasons(:destroy)
  end

  test "an atomic bulk update's transaction carries the action's arguments" do
    Ash.create!(Post, %{title: "title"})

    Ash.bulk_update!(Post, :rename_atomic, %{new_title: "renamed"}, strategy: :atomic)

    assert [%{metadata: %{action: :rename_atomic, arguments: %{new_title: "renamed"}}}] =
             reasons(:bulk_update)
  end

  test "an atomic bulk destroy's transaction carries the action's arguments" do
    Ash.create!(Post, %{title: "title"})

    Ash.bulk_destroy!(Post, :destroy_atomic, %{because: "done"}, strategy: :atomic)

    assert [%{metadata: %{action: :destroy_atomic, arguments: %{because: "done"}}}] =
             reasons(:bulk_destroy)
  end
end
