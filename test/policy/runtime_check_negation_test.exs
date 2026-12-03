# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Policy.RuntimeCheckNegationTest do
  @moduledoc false
  # Mnesia is global, so this module can't run async.
  use ExUnit.Case, async: false

  import ExUnit.CaptureLog
  require Ash.Query

  defmodule OnHold do
    @moduledoc false
    use Ash.Policy.Check

    def describe(_), do: "the record is on hold"
    def strict_check(_actor, _authorizer, _opts), do: {:ok, :unknown}
    def check(_actor, records, _authorizer, _opts), do: Enum.filter(records, & &1.on_hold)
  end

  defmodule Never do
    @moduledoc false
    use Ash.Policy.Check

    def describe(_), do: "never, decided against the records"
    def strict_check(_actor, _authorizer, _opts), do: {:ok, :unknown}
    def check(_actor, _records, _authorizer, _opts), do: []
  end

  defmodule Domain do
    @moduledoc false
    use Ash.Domain, validate_config_inclusion?: false

    resources do
      allow_unregistered? true
    end
  end

  defmodule Note do
    @moduledoc false
    defmacro __using__(opts) do
      data_layer = opts[:data_layer] || Ash.DataLayer.Ets

      ets =
        if data_layer == Ash.DataLayer.Ets do
          quote do
            ets do
              private? true
            end
          end
        end

      quote do
        use Ash.Resource,
          domain: Ash.Test.Policy.RuntimeCheckNegationTest.Domain,
          data_layer: unquote(data_layer),
          authorizers: [Ash.Policy.Authorizer]

        unquote(ets)

        actions do
          defaults [:read, :destroy, create: [:body, :on_hold], update: [:body]]
        end

        attributes do
          uuid_primary_key :id
          attribute :body, :string, public?: true
          attribute :on_hold, :boolean, public?: true, allow_nil?: false, default: false
        end
      end
    end
  end

  defmodule ForbidIf do
    @moduledoc false
    use Note

    policies do
      policy action_type(:read) do
        access_type :runtime
        forbid_if OnHold
        authorize_if always()
      end
    end
  end

  defmodule AuthorizeUnless do
    @moduledoc false
    use Note

    policies do
      policy action_type(:read) do
        access_type :runtime
        authorize_unless OnHold
      end
    end
  end

  defmodule AuthorizeIf do
    @moduledoc false
    use Note

    policies do
      policy action_type(:read) do
        access_type :runtime
        authorize_if OnHold
      end
    end
  end

  defmodule ExprUnless do
    @moduledoc false
    use Note

    policies do
      policy action_type(:read) do
        access_type :runtime
        authorize_if Never
        authorize_unless expr(on_hold == true)
      end
    end
  end

  defmodule MnesiaNote do
    @moduledoc false
    use Note, data_layer: Ash.DataLayer.Mnesia

    policies do
      policy action_type([:read, :create]) do
        authorize_if always()
      end

      policy action_type([:update, :destroy]) do
        access_type :runtime
        forbid_if OnHold
        authorize_if always()
      end
    end
  end

  defp read_bodies(resource) do
    Ash.create!(resource, %{body: "open"}, authorize?: false)
    Ash.create!(resource, %{body: "held", on_hold: true}, authorize?: false)

    resource
    |> Ash.read!(actor: %{id: 1})
    |> Enum.map(& &1.body)
    |> Enum.sort()
  end

  describe "reads" do
    test "forbid_if a runtime check forbids the records it is true for" do
      assert read_bodies(ForbidIf) == ["open"]
    end

    test "authorize_unless a runtime check forbids the records it is true for" do
      assert read_bodies(AuthorizeUnless) == ["open"]
    end

    test "authorize_if a runtime check allows the records it is true for" do
      assert read_bodies(AuthorizeIf) == ["held"]
    end

    test "authorize_unless an expression left to the records forbids the records it is true for" do
      assert read_bodies(ExprUnless) == ["open"]
    end
  end

  describe "reads that select fewer attributes" do
    defp read_ids_selecting_body(resource) do
      open = Ash.create!(resource, %{body: "open"}, authorize?: false)
      held = Ash.create!(resource, %{body: "held", on_hold: true}, authorize?: false)

      records =
        resource
        |> Ash.Query.select([:body])
        |> Ash.read!(actor: %{id: 1})

      assert Enum.all?(records, &match?(%Ash.NotLoaded{}, &1.on_hold))

      ids = MapSet.new(records, & &1.id)
      %{open: MapSet.member?(ids, open.id), held: MapSet.member?(ids, held.id)}
    end

    test "a runtime check is given the attributes the read did not select" do
      assert read_ids_selecting_body(AuthorizeIf) == %{open: false, held: true}
    end

    test "forbid_if a runtime check is given the attributes the read did not select" do
      assert read_ids_selecting_body(ForbidIf) == %{open: true, held: false}
    end
  end

  describe "updates and destroys" do
    setup do
      capture_log(fn -> Ash.DataLayer.Mnesia.start(Domain, [MnesiaNote]) end)

      on_exit(fn ->
        capture_log(fn ->
          :mnesia.stop()
          :mnesia.delete_schema([node()])
        end)
      end)

      open = Ash.create!(MnesiaNote, %{body: "open"}, authorize?: false)
      held = Ash.create!(MnesiaNote, %{body: "held", on_hold: true}, authorize?: false)

      %{open: open, held: held, actor: %{id: 1}}
    end

    test "forbid_if a runtime check forbids updating a record it is true for", ctx do
      assert {:error, %Ash.Error.Forbidden{}} =
               Ash.update(ctx.held, %{body: "changed"}, actor: ctx.actor)

      assert {:ok, _} = Ash.update(ctx.open, %{body: "changed"}, actor: ctx.actor)
    end

    test "forbid_if a runtime check forbids destroying a record it is true for", ctx do
      assert {:error, %Ash.Error.Forbidden{}} = Ash.destroy(ctx.held, actor: ctx.actor)
      assert :ok = Ash.destroy(ctx.open, actor: ctx.actor)

      assert ["held"] ==
               MnesiaNote |> Ash.read!(authorize?: false) |> Enum.map(& &1.body)
    end
  end
end
