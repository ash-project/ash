# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Policy.AuthorizationMatrixTest.Fixtures do
  @moduledoc false

  # The same resource, to be put in a domain with each `authorize` setting.
  defmacro defpost(post, domain) do
    quote do
      defmodule unquote(post) do
        @moduledoc false
        use Ash.Resource,
          domain: unquote(domain),
          data_layer: Ash.DataLayer.Ets,
          authorizers: [Ash.Policy.Authorizer]

        ets do
          private?(true)
        end

        attributes do
          uuid_primary_key(:id)
          attribute(:name, :string, allow_nil?: false, public?: true)
          attribute(:text, :string, public?: true)
          attribute(:hidden, :boolean, allow_nil?: false, default: false, public?: true)
          attribute(:locked, :boolean, allow_nil?: false, default: false, public?: true)
        end

        actions do
          default_accept([:text])
          defaults([:read, :destroy, update: [:text], create: [:name]])

          action :ping, :atom do
            run(fn _input, _context -> {:ok, :pong} end)
          end
        end

        policies do
          policy action_type(:read) do
            authorize_if(expr(^ref(:hidden) == false))
          end

          policy action_type([:update, :destroy]) do
            authorize_if(expr(^ref(:locked) == false))
          end

          # nothing is allowed to be created or pinged, so these succeed only unauthorized
          policy action_type([:create, :action]) do
            authorize_if(never())
          end
        end
      end
    end
  end
end

defmodule Ash.Test.Policy.AuthorizationMatrixTest do
  @moduledoc false
  # An action can be told to authorize in three places: the options of the call, the options
  # its query, changeset or input was built with, and the `authorize` setting of the domain.
  # This runs the supported combinations through every kind of action, and checks that the
  # policies are applied exactly when `expected/3` says so.
  #
  # A query, changeset or input that is already built is to be given its actor and
  # `authorize?` when it is built. Calling its action with other options than it was built
  # with is not supported, and is not in here.
  #
  # Each resource holds a record the read policy hides, a record the write policies forbid,
  # and a record neither applies to, so the two kinds of policy are seen separately. Nothing
  # is allowed to be created, and its generic action is allowed to nobody.
  #
  # No policy here looks at the actor, and none is a check that is run against the records.
  # Those are tested where they matter: see the bulk action tests and
  # `Ash.Test.Policy.RuntimeCheckRecordFilteringTest`.
  use ExUnit.Case, async: true

  require Ash.Test.Policy.AuthorizationMatrixTest.Fixtures
  alias Ash.Test.Policy.AuthorizationMatrixTest.Fixtures

  defmodule WhenRequestedDomain do
    @moduledoc false
    use Ash.Domain, validate_config_inclusion?: false

    authorization do
      authorize(:when_requested)
    end

    resources do
      allow_unregistered?(true)
    end
  end

  defmodule AlwaysDomain do
    @moduledoc false
    use Ash.Domain, validate_config_inclusion?: false

    authorization do
      authorize(:always)
    end

    resources do
      allow_unregistered?(true)
    end
  end

  # `Ash.Test.Domain` has the default setting, `authorize :by_default`
  Fixtures.defpost(ByDefaultPost, Ash.Test.Domain)
  Fixtures.defpost(WhenRequestedPost, WhenRequestedDomain)
  Fixtures.defpost(AlwaysPost, AlwaysDomain)

  @resources %{
    by_default: ByDefaultPost,
    when_requested: WhenRequestedPost,
    always: AlwaysPost
  }

  @actor %{id: "user"}

  # What a resource or a record is acted on with. An actor is a request to authorize where the
  # domain authorizes when requested, also when it is `nil`. `authorize?: nil` is the same as
  # not giving the option.
  @called_with [
    [],
    [actor: @actor],
    [actor: nil],
    [authorize?: true],
    [authorize?: false],
    [actor: @actor, authorize?: false],
    [authorize?: nil]
  ]

  # What a query, changeset or input is built with
  @built_with [
    [],
    [actor: @actor],
    [authorize?: true],
    [authorize?: false],
    [actor: @actor, authorize?: false]
  ]

  @operations [
    :read,
    :create,
    :update,
    :destroy,
    :action,
    {:bulk_update, :atomic},
    {:bulk_update, :stream},
    {:bulk_destroy, :atomic},
    {:bulk_destroy, :stream}
  ]

  # `{built, called}`: `:unbuilt` is a resource or a record, called with any of the options.
  # What is built is called with nothing more, or with the options it was built with.
  @subjects Enum.map(@called_with, &{:unbuilt, &1}) ++
              Enum.flat_map(@built_with, fn built ->
                Enum.uniq([{built, []}, {built, [authorize?: nil]}, {built, built}])
              end)

  # Whether the policies are applied (`:authorized`), are not (`:unauthorized`), or the action
  # is refused because the domain does not allow turning authorization off (`:refused`). It
  # is the same for every kind of action: `authorize?` is what the call gives, otherwise what
  # the query, changeset or input was built with, and otherwise decided by the domain.
  defp expected(mode, built, called) do
    built = if built == :unbuilt, do: [], else: built
    actor? = Keyword.has_key?(called, :actor) or Keyword.has_key?(built, :actor)

    authorize? =
      if is_boolean(called[:authorize?]), do: called[:authorize?], else: built[:authorize?]

    cond do
      mode == :always and authorize? == false -> :refused
      mode == :always -> :authorized
      is_boolean(authorize?) -> if authorize?, do: :authorized, else: :unauthorized
      mode == :by_default -> :authorized
      mode == :when_requested -> if actor?, do: :authorized, else: :unauthorized
    end
  end

  # Combinations that are known to go wrong, with the reason and what they do instead. They
  # are to be removed from here as they are fixed.
  defp known_gap(mode, operation, built, called) do
    bulk? = match?({_, _}, operation)
    expected = expected(mode, built, called)
    built_opts = if built == :unbuilt, do: [], else: built

    cond do
      operation == :action and called == [authorize?: nil] and expected != :refused ->
        {"a generic action does not take `authorize?: nil`", :invalid}

      mode != :always and expected == :authorized and called == [authorize?: nil] and
          !(bulk? and built_authorized?(mode, built)) ->
        {"`authorize?: nil` turns authorization off", :unauthorized}

      bulk? and mode != :always and built_opts[:authorize?] == false and called == [] and
          (mode == :by_default or Keyword.has_key?(built_opts, :actor)) ->
        {"a bulk action does not take `authorize?: false` from the query it is given",
         :authorized}

      true ->
        nil
    end
  end

  # whether `for_read` stores `authorize?: true` on a query built with these options
  defp built_authorized?(_mode, :unbuilt), do: false

  defp built_authorized?(mode, built) do
    case built[:authorize?] do
      nil -> mode == :by_default or Keyword.has_key?(built, :actor)
      authorize? -> authorize?
    end
  end

  for {mode, resource} <- @resources,
      operation <- @operations,
      {built, called} <- @subjects,
      # a generic action is always run from an input that is built
      !(operation == :action and built == :unbuilt) do
    name =
      "#{mode}: #{inspect(operation)} of a subject built with #{inspect(built)}, " <>
        "called with #{inspect(called)}"

    test name do
      mode = unquote(mode)
      resource = unquote(resource)
      operation = unquote(Macro.escape(operation))
      built = unquote(Macro.escape(built))
      called = unquote(Macro.escape(called))

      case known_gap(mode, operation, built, called) do
        nil ->
          assert observe(resource, operation, built, called) == expected(mode, built, called)

        {reason, gap} ->
          # an entry that no longer shows is to be removed
          assert observe(resource, operation, built, called) == gap, "no longer a gap: #{reason}"
      end
    end
  end

  defp seed(resource) do
    for {name, hidden, locked} <- [
          {"free", false, false},
          {"hidden", true, false},
          {"locked", false, true}
        ],
        into: %{} do
      {name,
       Ash.Seed.seed!(resource, %{name: name, text: "original", hidden: hidden, locked: locked})}
    end
  end

  defp all(resource) do
    resource
    |> Ash.Query.set_context(%{private: %{internal?: true}})
    |> Ash.read!(authorize?: false)
  end

  defp names(records), do: records |> Enum.map(& &1.name) |> Enum.sort()

  defp changed(resource),
    do: resource |> all() |> Enum.filter(&(&1.text == "changed")) |> names()

  defp query(resource, :unbuilt), do: resource
  defp query(resource, built), do: Ash.Query.for_read(resource, :read, %{}, built)

  # a domain that always authorizes raises when it is told not to
  defp observe(resource, operation, built, called) do
    run(resource, seed(resource), operation, built, called)
  rescue
    error ->
      if refused?(error), do: :refused, else: reraise(error, __STACKTRACE__)
  end

  defp refused?(%Ash.Error.Forbidden.DomainRequiresAuthorization{}), do: true
  defp refused?(%{errors: errors}) when is_list(errors), do: Enum.any?(errors, &refused?/1)
  defp refused?(_), do: false

  defp run(resource, _records, :read, built, called) do
    case resource |> query(built) |> Ash.read!(called) |> names() do
      ["free", "locked"] -> :authorized
      ["free", "hidden", "locked"] -> :unauthorized
    end
  end

  defp run(resource, _records, :create, built, called) do
    result =
      case built do
        :unbuilt ->
          Ash.create(resource, %{name: "created"}, called)

        built ->
          resource
          |> Ash.Changeset.for_create(:create, %{name: "created"}, built)
          |> Ash.create(called)
      end

    written(result, "created" in names(all(resource)))
  end

  defp run(resource, %{"locked" => locked}, :update, built, called) do
    result =
      case built do
        :unbuilt ->
          Ash.update(locked, %{text: "changed"}, called)

        built ->
          locked
          |> Ash.Changeset.for_update(:update, %{text: "changed"}, built)
          |> Ash.update(called)
      end

    written(result, changed(resource) == ["locked"])
  end

  defp run(resource, %{"locked" => locked}, :destroy, built, called) do
    result =
      case built do
        :unbuilt -> Ash.destroy(locked, called)
        built -> locked |> Ash.Changeset.for_destroy(:destroy, %{}, built) |> Ash.destroy(called)
      end

    written(result, names(all(resource)) == ["free", "hidden"])
  end

  defp run(resource, _records, :action, built, called) do
    case resource |> Ash.ActionInput.for_action(:ping, %{}, built) |> Ash.run_action(called) do
      {:ok, :pong} -> :unauthorized
      {:error, error} -> forbidden(error)
    end
  end

  defp run(resource, _records, {:bulk_update, strategy}, built, called) do
    Ash.bulk_update(
      query(resource, built),
      :update,
      %{text: "changed"},
      bulk_opts(strategy, called)
    )

    case changed(resource) do
      ["free"] -> :authorized
      ["free", "hidden", "locked"] -> :unauthorized
    end
  end

  defp run(resource, _records, {:bulk_destroy, strategy}, built, called) do
    Ash.bulk_destroy(query(resource, built), :destroy, %{}, bulk_opts(strategy, called))

    case names(all(resource)) do
      ["hidden", "locked"] -> :authorized
      [] -> :unauthorized
    end
  end

  # A record the write policies forbid is an error of the stream strategy. It is not to stop
  # the records after it.
  defp bulk_opts(strategy, called) do
    [
      strategy: strategy,
      allow_stream_with: :full_read,
      return_errors?: true,
      stop_on_error?: false
    ] ++
      called
  end

  # the write policies forbid what is written
  defp written(:ok, true), do: :unauthorized
  defp written({:ok, _}, true), do: :unauthorized
  defp written({:error, error}, false), do: forbidden(error)

  # only an error of the policies shows that they were applied
  defp forbidden(%Ash.Error.Forbidden{}), do: :authorized

  defp forbidden(%Ash.Error.Unknown{
         errors: [%{error: "** (Spark.Options.ValidationError)" <> _}]
       }),
       do: :invalid
end
