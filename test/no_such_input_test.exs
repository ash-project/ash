# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.NoSuchInputTest do
  @moduledoc false
  use ExUnit.Case, async: true

  alias Ash.Error.Invalid.NoSuchInput
  alias Ash.Test.Domain, as: Domain

  defmodule Note do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    actions do
      defaults [:read]

      create :create do
        accept [:title]
        argument :tag, :string
        argument :skip_review_token, :string, public?: false
      end

      update :update do
        accept [:title]
        argument :skip_review_token, :string, public?: false
      end

      destroy :destroy do
        argument :skip_review_token, :string, public?: false
      end

      read :search do
        argument :q, :string
        argument :skip_review_token, :string, public?: false
      end

      action :ping, :string do
        argument :skip_review_token, :string, public?: false
        run fn _input, _context -> {:ok, "pong"} end
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :title, :string, public?: true
    end
  end

  @near_miss "skip_review_tokn"

  defp no_such_input(%{errors: errors}) do
    assert [%NoSuchInput{} = error] = Enum.filter(errors, &match?(%NoSuchInput{}, &1))
    error
  end

  defp refute_names_private_argument(error) do
    refute Enum.any?(error.inputs, &(to_string(&1) == "skip_review_token"))
    assert error.did_you_mean == []
    refute Exception.message(error) =~ "skip_review_token"
  end

  setup do
    %{note: Ash.create!(Note, %{title: "a"}, action: :create)}
  end

  describe "the inputs an error lists leave out private arguments" do
    test "on a create" do
      error = no_such_input(Ash.Changeset.for_create(Note, :create, %{@near_miss => "x"}))

      refute_names_private_argument(error)
      assert Enum.sort(Enum.filter(error.inputs, &is_atom/1)) == [:tag, :title]
    end

    test "on an update", %{note: note} do
      error = no_such_input(Ash.Changeset.for_update(note, :update, %{@near_miss => "x"}))

      refute_names_private_argument(error)
      assert Enum.filter(error.inputs, &is_atom/1) == [:title]
    end

    test "on a destroy", %{note: note} do
      error = no_such_input(Ash.Changeset.for_destroy(note, :destroy, %{@near_miss => "x"}))

      refute_names_private_argument(error)
      assert Exception.message(error) =~ "No valid inputs exist"
    end

    test "on a read" do
      error = no_such_input(Ash.Query.for_read(Note, :search, %{@near_miss => "x"}))

      refute_names_private_argument(error)
      assert error.inputs == [:q]
    end

    test "on a generic action" do
      error = no_such_input(Ash.ActionInput.for_action(Note, :ping, %{@near_miss => "x"}))

      refute_names_private_argument(error)
      assert error.inputs == []
    end
  end

  describe "public inputs are still suggested" do
    test "a near miss of a public argument" do
      error = no_such_input(Ash.Changeset.for_create(Note, :create, %{"tagg" => "x"}))

      assert error.did_you_mean == ["tag"]
      assert Exception.message(error) =~ "* tag"
    end

    test "a near miss of an accepted attribute" do
      error = no_such_input(Ash.Changeset.for_create(Note, :create, %{"titel" => "x"}))

      assert error.did_you_mean == ["title"]
    end
  end

  describe "building the error directly" do
    test "keeps the type of the inputs it is given" do
      inputs = Ash.Resource.Info.action_inputs(Note, :create)
      error = NoSuchInput.exception(resource: Note, action: :create, input: "x", inputs: inputs)

      assert %MapSet{} = error.inputs
      assert MapSet.equal?(error.inputs, MapSet.new([:tag, :title, "tag", "title"]))
    end

    test "leaves the inputs alone without a resource and action" do
      error = NoSuchInput.exception(input: "skip_review_tokn", inputs: ["skip_review_token"])

      assert error.inputs == ["skip_review_token"]
      assert error.did_you_mean == ["skip_review_token"]
    end

    test "leaves the inputs alone for an unknown action" do
      error =
        NoSuchInput.exception(
          resource: Note,
          action: :missing,
          input: "skip_review_tokn",
          inputs: ["skip_review_token"]
        )

      assert error.inputs == ["skip_review_token"]
    end
  end
end
