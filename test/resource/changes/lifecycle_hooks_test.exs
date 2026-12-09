# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Resource.Changes.LifecycleHooksTest do
  @moduledoc false
  use ExUnit.Case, async: true

  alias Ash.Test.Domain, as: Domain

  defmodule TimeMachine do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    attributes do
      uuid_primary_key :id

      attribute :name, :string do
        public?(true)
      end
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, update: :*]

      create :create_with_before_action do
        argument :caller, :term

        change before_action(fn changeset, _context ->
                 send(changeset.arguments.caller, changeset.phase)
                 changeset
               end)
      end

      create :create_with_before_transaction do
        argument :caller, :term

        change before_transaction(fn changeset, _context ->
                 send(changeset.arguments.caller, changeset.phase)

                 changeset
               end)
      end

      create :create_with_before_transaction_error do
        argument :caller, :term

        change before_transaction(fn _changeset, _context ->
                 {:error, "refused"}
               end)

        change after_transaction(fn changeset, result, _context ->
                 send(changeset.arguments.caller, {:after_transaction, result})

                 result
               end)
      end

      create :create_with_invalid_before_transaction do
        change before_transaction(fn _changeset, _context ->
                 :invalid
               end)
      end

      create :create_with_after_action do
        argument :caller, :term

        change after_action(fn changeset, record, _context ->
                 send(changeset.arguments.caller, changeset.phase)

                 {:ok, record}
               end)
      end

      create :create_with_after_transaction do
        argument :caller, :term

        change after_transaction(fn changeset, {:ok, record}, _context ->
                 send(changeset.arguments.caller, changeset.phase)

                 {:ok, record}
               end)
      end
    end
  end

  describe "before_action/2" do
    test "it is called before the action is run" do
      TimeMachine
      |> Ash.Changeset.for_create(:create_with_before_action,
        name: "Delorean DMC-12",
        caller: self()
      )
      |> Ash.create!()

      assert_received :before_action
    end
  end

  describe "before_transaction/2" do
    test "it is called before the transaction is run" do
      TimeMachine
      |> Ash.Changeset.for_create(:create_with_before_transaction,
        name: "Delorean DMC-12",
        caller: self()
      )
      |> Ash.create!()

      assert_received :before_transaction
    end

    test "returning an error tuple fails the action and runs after_transaction hooks" do
      assert {:error, %Ash.Error.Invalid{} = error} =
               TimeMachine
               |> Ash.Changeset.for_create(:create_with_before_transaction_error,
                 name: "Delorean DMC-12",
                 caller: self()
               )
               |> Ash.create()

      assert Exception.message(error) =~ "refused"
      assert_received {:after_transaction, {:error, _}}
    end

    test "returning an error tuple fails the record in a bulk create" do
      assert %Ash.BulkResult{status: :error, errors: [error]} =
               Ash.bulk_create(
                 [%{name: "Delorean DMC-12", caller: self()}],
                 TimeMachine,
                 :create_with_before_transaction_error,
                 return_errors?: true
               )

      assert Exception.message(error) =~ "refused"
    end

    test "returning an invalid value raises an error" do
      assert_raise Ash.Error.Framework,
                   ~r/Invalid return value from before_transaction hook/,
                   fn ->
                     TimeMachine
                     |> Ash.Changeset.for_create(:create_with_invalid_before_transaction,
                       name: "Delorean DMC-12"
                     )
                     |> Ash.create!()
                   end
    end
  end

  describe "after_action/2" do
    test "it is called after the action is run" do
      TimeMachine
      |> Ash.Changeset.for_create(:create_with_after_action,
        name: "Delorean DMC-12",
        caller: self()
      )
      |> Ash.create!()

      assert_received :after_action
    end
  end

  describe "after_transaction/2" do
    test "it is called after the transaction is run" do
      TimeMachine
      |> Ash.Changeset.for_create(:create_with_after_transaction,
        name: "Delorean DMC-12",
        caller: self()
      )
      |> Ash.create!()

      assert_received :after_transaction
    end
  end
end
