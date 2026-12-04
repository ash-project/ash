# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Actions.ReloadContextTest do
  @moduledoc """
  An action reloads the records it wrote to return them. The reload is part of the action,
  so it runs with the action's context, whichever path ran it: a single create, update or
  destroy, an atomic update, or a bulk action with any strategy.
  """
  use ExUnit.Case, async: true

  require Ash.Query

  defmodule Marked do
    @moduledoc false
    use Ash.Policy.SimpleCheck

    @impl true
    def describe(_opts), do: "the call is marked"

    @impl true
    def match?(_actor, %{subject: %{context: %{private: %{marked?: true}}}}, _opts), do: true
    def match?(_actor, _context, _opts), do: false
  end

  defmodule SeenContext do
    @moduledoc false
    use Ash.Resource.Calculation

    @impl true
    def load(_query, _opts, _context), do: []

    @impl true
    def calculate(records, _opts, %{source_context: context}) do
      seen = %{
        caller: context[:caller],
        shared: context[:shared][:tag],
        marked?: context[:private][:marked?] == true,
        bookkeeping:
          Enum.filter([:bulk_create, :bulk_update, :bulk_destroy], &(context[&1] != nil)),
        use_atomic_update_data?: context[:data_layer][:use_atomic_update_data?]
      }

      Enum.map(records, fn _ -> seen end)
    end
  end

  defmodule Post do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Actions.ReloadContextTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private? true
    end

    actions do
      default_accept :*
      defaults [:read, create: :*]

      update :update do
        primary? true
        accept [:title]
      end

      update :update_non_atomic do
        accept [:title]
        require_atomic? false
      end

      destroy :destroy do
        primary? true
      end

      destroy :destroy_non_atomic do
        require_atomic? false
      end
    end

    policies do
      policy always() do
        authorize_if always()
      end
    end

    field_policies do
      field_policy :secret do
        authorize_if Marked
      end

      field_policy :* do
        authorize_if always()
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :title, :string, public?: true
      attribute :secret, :string, public?: true
    end

    calculations do
      calculate :seen, :map, SeenContext, public?: true
    end
  end

  defmodule Domain do
    @moduledoc false
    use Ash.Domain

    authorization do
      authorize :always
    end

    resources do
      resource Post
    end
  end

  @context %{caller: :value, shared: %{tag: :shared}, private: %{marked?: true}}
  @opts [actor: %{id: 1}, authorize?: true, context: @context]

  @expected_seen %{
    caller: :value,
    shared: :shared,
    marked?: true,
    bookkeeping: [],
    use_atomic_update_data?: nil
  }

  defp post do
    Post
    |> Ash.Changeset.for_create(:create, %{title: "title", secret: "secret"}, @opts)
    |> Ash.create!()
  end

  defp query, do: Post |> Ash.Query.set_context(@context)

  defp assert_reloaded_with_context(record) do
    assert record.secret == "secret"
    assert record.seen == @expected_seen
  end

  defp bulk_records(%Ash.BulkResult{status: :success, records: [_ | _] = records}), do: records

  defp bulk_records(result) do
    flunk("expected a successful bulk result with records, got: #{inspect(result)}")
  end

  describe "creates" do
    test "a bulk create" do
      [%{title: "title", secret: "secret"}]
      |> Ash.bulk_create(
        Post,
        :create,
        @opts ++ [return_records?: true, return_errors?: true, load: [:seen]]
      )
      |> bulk_records()
      |> Enum.each(&assert_reloaded_with_context/1)
    end
  end

  describe "updates" do
    test "an atomic update" do
      post()
      |> Ash.Changeset.for_update(:update, %{title: "new"}, @opts)
      |> Ash.update!(load: [:seen])
      |> assert_reloaded_with_context()
    end

    # A domain that always authorizes accepts `authorize?: false` only with the
    # `internal?` flag, so a reload without it refused the records already written.
    test "an atomic update run internally (#3166)" do
      assert %{title: "new"} =
               post()
               |> Ash.Changeset.for_update(:update, %{title: "new"},
                 authorize?: false,
                 context: %{private: %{internal?: true}}
               )
               |> Ash.update!()
    end

    test "a non-atomic update" do
      post()
      |> Ash.Changeset.for_update(:update_non_atomic, %{title: "new"}, @opts)
      |> Ash.update!(load: [:seen])
      |> assert_reloaded_with_context()
    end

    for strategy <- [:atomic, :stream] do
      test "a bulk update with the #{inspect(strategy)} strategy" do
        post = post()

        query()
        |> Ash.Query.filter(id == ^post.id)
        |> Ash.bulk_update(
          :update,
          %{title: "new"},
          @opts ++
            [
              return_records?: true,
              return_errors?: true,
              load: [:seen],
              strategy: unquote(strategy)
            ]
        )
        |> bulk_records()
        |> Enum.each(&assert_reloaded_with_context/1)
      end
    end
  end

  describe "destroys" do
    test "a destroy" do
      post()
      |> Ash.Changeset.for_destroy(:destroy_non_atomic, %{}, @opts)
      |> Ash.destroy!(return_destroyed?: true, load: [:seen])
      |> assert_reloaded_with_context()
    end

    for strategy <- [:atomic, :stream] do
      test "a bulk destroy with the #{inspect(strategy)} strategy" do
        post = post()

        query()
        |> Ash.Query.filter(id == ^post.id)
        |> Ash.bulk_destroy(
          :destroy,
          %{},
          @opts ++
            [
              return_records?: true,
              return_errors?: true,
              load: [:seen],
              strategy: unquote(strategy)
            ]
        )
        |> bulk_records()
        |> Enum.each(&assert_reloaded_with_context/1)
      end
    end
  end

  describe "reload_context/1" do
    test "leaves out the keys a bulk or atomic write keeps for itself" do
      context =
        Map.merge(@context, %{
          bulk_create: %{index: 0, ref: make_ref()},
          bulk_update: %{index: 0, ref: make_ref()},
          bulk_destroy: %{index: 0, ref: make_ref()},
          data_layer: %{use_atomic_update_data?: true, table: "other"}
        })

      assert Ash.Actions.Helpers.reload_context(context) ==
               Map.put(@context, :data_layer, %{table: "other"})
    end
  end
end
