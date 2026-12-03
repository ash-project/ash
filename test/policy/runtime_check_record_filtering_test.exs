# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Policy.RuntimeCheckRecordFilteringTest do
  @moduledoc false
  # The update and destroy tests use Mnesia, which is global.
  use ExUnit.Case, async: false

  import ExUnit.CaptureLog

  defmodule AllowedOnlyCheck do
    @moduledoc false
    use Ash.Policy.Check

    def describe(_), do: "record is allowed"

    def strict_check(_actor, _context, _opts), do: {:ok, :unknown}

    def check(_actor, records, _context, _opts) do
      Enum.filter(records, & &1.allowed)
    end
  end

  defmodule Record do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        authorize_if(AllowedOnlyCheck)
      end
    end
  end

  defmodule DeniedOnlyCheck do
    @moduledoc false
    use Ash.Policy.Check

    def describe(_), do: "record is denied"

    def strict_check(_actor, _context, _opts), do: {:ok, :unknown}

    def check(_actor, records, _context, _opts) do
      Enum.reject(records, & &1.allowed)
    end
  end

  # The rule of `Record`, written as a check that must be false.
  defmodule ForbidIfRecord do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        forbid_if(DeniedOnlyCheck)
        authorize_if(always())
      end
    end
  end

  # Two filter checks that every record must meet, in one runtime policy.
  defmodule TwoFiltersRecord do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
      attribute(:shown, :boolean, allow_nil?: false, default: true, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        forbid_unless(expr(shown == true))
        authorize_if(expr(allowed == true))
      end
    end
  end

  # Two filter policies next to a policy that needs a runtime check.
  defmodule TwoFiltersAndRuntime do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
      attribute(:visible, :boolean, allow_nil?: false, public?: true)
      attribute(:published, :boolean, allow_nil?: false, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        authorize_if(expr(visible == true))
      end

      policy action_type(:read) do
        authorize_if(expr(published == true))
      end

      policy action_type(:read) do
        access_type(:runtime)
        authorize_if(AllowedOnlyCheck)
      end
    end
  end

  # The rule of `Record`, written with `authorize_unless`.
  defmodule AuthorizeUnlessRecord do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        authorize_unless(DeniedOnlyCheck)
      end
    end
  end

  defmodule NeverCheck do
    @moduledoc false
    use Ash.Policy.Check

    def describe(_), do: "never, decided against the records"

    def strict_check(_actor, _context, _opts), do: {:ok, :unknown}

    def check(_actor, _records, _context, _opts), do: []
  end

  # The rule of `Record`, as an expression a runtime policy leaves to the records.
  defmodule ExprUnlessRecord do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        authorize_if(NeverCheck)
        authorize_unless(expr(allowed == false))
      end
    end
  end

  # The rule of `ForbidIfRecord`, on update and destroy, which need a transaction.
  defmodule MnesiaRecord do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Mnesia,
      authorizers: [Ash.Policy.Authorizer]

    attributes do
      uuid_primary_key(:id)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
      attribute(:body, :string, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, :destroy, create: :*, update: [:body]])
    end

    policies do
      policy action_type([:read, :create]) do
        authorize_if(always())
      end

      policy action_type([:update, :destroy]) do
        access_type(:runtime)
        forbid_if(DeniedOnlyCheck)
        authorize_if(always())
      end
    end
  end

  defmodule Domain do
    @moduledoc false
    use Ash.Domain

    resources do
      resource(Record)
      resource(ForbidIfRecord)
      resource(TwoFiltersRecord)
      resource(TwoFiltersAndRuntime)
      resource(AuthorizeUnlessRecord)
      resource(ExprUnlessRecord)
      resource(MnesiaRecord)
    end
  end

  test "a runtime read check filters every denied record, not just the first" do
    allowed =
      Record |> Ash.Changeset.for_create(:create, %{allowed: true}) |> Ash.create!()

    for _ <- 1..3 do
      Record |> Ash.Changeset.for_create(:create, %{allowed: false}) |> Ash.create!()
    end

    assert {:ok, records} = Ash.read(Record, authorize?: true)
    assert Enum.map(records, & &1.id) == [allowed.id]
  end

  test "a runtime read check that must be false keeps the records it is false for" do
    allowed =
      ForbidIfRecord |> Ash.Changeset.for_create(:create, %{allowed: true}) |> Ash.create!()

    for _ <- 1..3 do
      ForbidIfRecord |> Ash.Changeset.for_create(:create, %{allowed: false}) |> Ash.create!()
    end

    assert {:ok, records} = Ash.read(ForbidIfRecord, authorize?: true)
    assert Enum.map(records, & &1.id) == [allowed.id]
  end

  test "a runtime policy with two filter checks applies both" do
    # A read that does not end grows without bound, so it is stopped early.
    Process.flag(:max_heap_size, %{size: 20_000_000, kill: true, error_logger: false})

    create = &(TwoFiltersRecord |> Ash.Changeset.for_create(:create, &1) |> Ash.create!())
    allowed = create.(%{allowed: true})
    create.(%{allowed: true, shown: false})
    create.(%{allowed: false})

    assert {:ok, records} = Ash.read(TwoFiltersRecord, authorize?: true)
    assert Enum.map(records, & &1.id) == [allowed.id]
  end

  @tag timeout: 10_000
  test "two filter policies next to a runtime check apply both filters and the check" do
    create = fn attrs ->
      TwoFiltersAndRuntime |> Ash.Changeset.for_create(:create, attrs) |> Ash.create!()
    end

    allowed = create.(%{allowed: true, visible: true, published: true})
    create.(%{allowed: false, visible: true, published: true})
    create.(%{allowed: true, visible: false, published: true})
    create.(%{allowed: true, visible: true, published: false})

    assert {:ok, records} = Ash.read(TwoFiltersAndRuntime, authorize?: true)
    assert Enum.map(records, & &1.id) == [allowed.id]
  end

  defp create_allowed_and_denied(resource) do
    allowed = resource |> Ash.Changeset.for_create(:create, %{allowed: true}) |> Ash.create!()
    denied = resource |> Ash.Changeset.for_create(:create, %{allowed: false}) |> Ash.create!()
    %{allowed: allowed, denied: denied}
  end

  test "authorize_unless a runtime check keeps the records it is false for" do
    %{allowed: allowed} = create_allowed_and_denied(AuthorizeUnlessRecord)

    assert {:ok, records} = Ash.read(AuthorizeUnlessRecord, authorize?: true)
    assert Enum.map(records, & &1.id) == [allowed.id]
  end

  test "authorize_unless an expression a runtime policy leaves to the records keeps the records it is false for" do
    %{allowed: allowed} = create_allowed_and_denied(ExprUnlessRecord)

    assert {:ok, records} = Ash.read(ExprUnlessRecord, authorize?: true)
    assert Enum.map(records, & &1.id) == [allowed.id]
  end

  for resource <- [Record, ForbidIfRecord] do
    test "#{inspect(resource)}: a runtime check is given the attributes the read did not select" do
      resource = unquote(resource)
      %{allowed: allowed} = create_allowed_and_denied(resource)

      assert {:ok, records} =
               resource |> Ash.Query.select([:id]) |> Ash.read(authorize?: true)

      assert Enum.map(records, & &1.id) == [allowed.id]
      assert [%Ash.NotLoaded{}] = Enum.map(records, & &1.allowed)
    end
  end

  describe "update and destroy" do
    setup do
      capture_log(fn -> Ash.DataLayer.Mnesia.start(Domain, [MnesiaRecord]) end)

      on_exit(fn ->
        capture_log(fn ->
          :mnesia.stop()
          :mnesia.delete_schema([node()])
        end)
      end)

      create_allowed_and_denied(MnesiaRecord)
    end

    test "forbid_if a runtime check forbids updating the records it is true for", ctx do
      assert {:error, %Ash.Error.Forbidden{}} =
               Ash.update(ctx.denied, %{body: "changed"}, authorize?: true)

      assert {:ok, _} = Ash.update(ctx.allowed, %{body: "changed"}, authorize?: true)
    end

    test "forbid_if a runtime check forbids destroying the records it is true for", ctx do
      assert {:error, %Ash.Error.Forbidden{}} = Ash.destroy(ctx.denied, authorize?: true)
      assert :ok = Ash.destroy(ctx.allowed, authorize?: true)

      assert [ctx.denied.id] ==
               MnesiaRecord |> Ash.read!(authorize?: false) |> Enum.map(& &1.id)
    end
  end
end
