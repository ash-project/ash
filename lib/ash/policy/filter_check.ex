# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Policy.FilterCheck do
  @moduledoc """
  A type of check that is represented by a filter statement

  You can customize what the "negative" filter looks like by defining `c:reject/3`. This is important for
  filters over related data. For example, given an `owner` relationship and a data layer like `ash_postgres`
  where `column != NULL` does *not* evaluate to true (see postgres docs on NULL for more):

      # The opposite of
      `owner.id == 1`
      # in most cases is not
      `not(owner.id == 1)`
      # because in postgres that would be `NOT (owner.id = NULL)` in cases where there was no owner
      # A better opposite would be
      `owner.id != 1 or is_nil(owner.id)`
      # alternatively
      `not(owner.id == 1) or is_nil(owner.id)`
      # All records
      `true`
      # No records
      `false`
      # Keyword syntax (id == 1)
      [id: 1]

  By being able to customize the `reject` filter, you can use related filters in your policies. Without it,
  they will likely have undesired effects.
  """
  @type options :: Keyword.t()
  @type context :: %{
          required(:action) => Ash.Resource.Actions.action(),
          required(:resource) => Ash.Resource.t(),
          required(:domain) => Ash.Domain.t(),
          optional(:query) => Ash.Query.t(),
          optional(:changeset) => Ash.Changeset.t(),
          optional(:action_input) => Ash.ActionInput.t(),
          optional(any) => any
        }

  @callback filter(actor :: term, context(), options()) :: Keyword.t() | Ash.Expr.t()
  @callback reject(actor :: term, context(), options()) :: Keyword.t() | Ash.Expr.t()
  @optional_callbacks [reject: 3]

  defmacro __using__(_) do
    quote do
      @behaviour Ash.Policy.FilterCheck
      @behaviour Ash.Policy.Check

      import Ash.Expr
      require Ash.Query

      def type, do: :filter

      def init(opts), do: {:ok, opts}

      def requires_original_data?(_, _), do: false

      def eager_evaluate?, do: false

      def strict_check_context(opts) do
        []
      end

      def strict_check(nil, authorizer, opts) do
        opts = Keyword.put_new(opts, :resource, authorizer.resource)

        if Ash.Expr.template_references_actor?(filter(nil, authorizer, opts)) do
          {:ok, false}
        else
          try_strict_check(nil, authorizer, opts)
        end
      end

      def strict_check(actor, authorizer, opts) do
        try_strict_check(actor, authorizer, opts)
      end

      defp try_strict_check(actor, authorizer, opts) do
        opts = Keyword.put_new(opts, :resource, authorizer.resource)

        context =
          case authorizer.subject do
            %{context: context} -> context
            _ -> %{}
          end

        filter = filter(actor, authorizer, opts)

        filter =
          Ash.Expr.fill_template(
            filter,
            actor: actor,
            tenant: authorizer.subject.to_tenant,
            args: Ash.Policy.FilterCheck.args(authorizer),
            context: context
          )

        case Ash.Filter.hydrate_refs(filter, %{resource: authorizer.resource}) do
          {:ok, hydrated_filter} ->
            hydrated_filter
            |> Ash.Actions.Read.add_calc_context_to_filter(
              actor,
              true,
              authorizer.subject.tenant,
              context[:private][:tracer],
              authorizer.domain,
              authorizer.resource,
              source_context: context
            )
            |> then(fn expr ->
              no_filter_static_forbidden_reads? =
                Keyword.get(
                  Application.get_env(:ash, :policies, []),
                  :no_filter_static_forbidden_reads?,
                  true
                )

              cond do
                # Time-travel read (`as_of` set on the query): a check that depends on
                # `now()`/`ago()`/`from_now()` must be applied as a data-layer filter — where it
                # gets anchored to `as_of` (see `Ash.Actions.Read.add_calc_context_to_query`) —
                # never eagerly evaluated here. Eager evaluation would resolve relative time
                # against the wall clock, ignoring `as_of` (and re-evaluating `now()`). Defer it.
                # Only reads have a data-layer filter to defer to; other action types still eval.
                authorizer.action.type == :read and as_of_set?(authorizer) and
                    references_relative_time?(expr) ->
                  defer_to_filter(expr)

                no_filter_static_forbidden_reads? || authorizer.for_fields ||
                  authorizer.action.type != :read ||
                    context[:private][:pre_flight_authorization?] ->
                  try_eval(expr, authorizer)

                true ->
                  defer_to_filter(expr)
              end
            end)
            |> case do
              {:ok, v} when v in [true, false] ->
                {:ok, v}

              {:ok, nil} ->
                {:ok, false}

              _ ->
                {:ok, :unknown}
            end

          {:error, error} ->
            {:error, error}
        end
      end

      # `as_of` is a core field on every subject (query/changeset/action_input); it is
      # non-nil only when time-travel is requested (or defaulted for a temporal read).
      defp as_of_set?(authorizer) do
        case authorizer.subject do
          %{as_of: as_of} -> not is_nil(as_of)
          _ -> false
        end
      end

      defp references_relative_time?(expr) do
        Ash.Expr.template_references?(expr, &Ash.Temporal.relative_time_function?/1)
      end

      defp defer_to_filter(true), do: {:ok, true}
      defp defer_to_filter(false), do: {:ok, false}
      defp defer_to_filter(other), do: other

      defp try_eval(expression, %{
             resource: resource,
             action_input: %Ash.ActionInput{tenant: tenant} = action_input,
             actor: actor
           }) do
        expression =
          Ash.Expr.fill_template(
            expression,
            actor: actor,
            tenant: action_input.to_tenant,
            args: action_input.arguments,
            context: action_input.context
          )

        case Ash.Filter.hydrate_refs(expression, %{
               resource: resource,
               unknown_on_unknown_refs?: true,
               aggregates: %{},
               calculations: %{},
               public?: false
             }) do
          {:ok, hydrated} ->
            Ash.Expr.eval_hydrated(hydrated,
              resource: resource,
              unknown_on_unknown_refs?: true,
              actor: actor,
              tenant: tenant
            )

          {:error, error} ->
            {:error, error}
        end
      end

      defp try_eval(expression, %{
             resource: resource,
             query: %Ash.Query{tenant: tenant} = query,
             actor: actor
           }) do
        case Ash.Filter.hydrate_refs(expression, %{
               resource: resource,
               aggregates: query.aggregates,
               calculations: query.calculations,
               public?: false
             }) do
          {:ok, hydrated} ->
            Ash.Expr.eval_hydrated(hydrated,
              resource: resource,
              unknown_on_unknown_refs?: true,
              actor: actor,
              tenant: tenant
            )

          {:error, error} ->
            {:error, error}
        end
      end

      defp try_eval(expression, %{
             resource: resource,
             changeset: %Ash.Changeset{action_type: :create, tenant: tenant} = changeset,
             actor: actor
           }) do
        expression =
          Ash.Expr.fill_template(
            expression,
            actor: actor,
            tenant: changeset.to_tenant,
            args: changeset.arguments,
            context: changeset.context,
            changeset: changeset
          )

        case Ash.Filter.hydrate_refs(expression, %{
               resource: resource,
               unknown_on_unknown_refs?: true,
               aggregates: %{},
               calculations: %{},
               public?: false
             }) do
          {:ok, hydrated} ->
            Ash.Expr.eval_hydrated(hydrated,
              resource: resource,
              unknown_on_unknown_refs?: true,
              actor: actor,
              tenant: tenant
            )

          {:error, error} ->
            {:error, error}
        end
      end

      defp try_eval(expression, %{
             resource: resource,
             changeset: %Ash.Changeset{data: data, tenant: tenant} = changeset,
             actor: actor
           }) do
        expression =
          Ash.Expr.fill_template(
            expression,
            actor: actor,
            tenant: changeset.to_tenant,
            args: changeset.arguments,
            context: changeset.context,
            changeset: changeset
          )

        case Ash.Filter.hydrate_refs(expression, %{
               resource: resource,
               aggregates: %{},
               calculations: %{},
               public?: false
             }) do
          {:ok, hydrated} ->
            opts = [
              resource: resource,
              unknown_on_unknown_refs?: true,
              actor: actor,
              tenant: tenant
            ]

            # We don't want to authorize on stale data in real life
            # but when using utilities to check if something *will* be authorized
            # that is our intent
            opts =
              if changeset.context[:private][:pre_flight_authorization?] do
                case data do
                  %Ash.Changeset.OriginalDataNotAvailable{reason: :atomic_query_destroy} ->
                    opts

                  data ->
                    Keyword.put(opts, :record, data)
                end
              else
                opts
              end

            hydrated
            |> Ash.Expr.eval_hydrated(opts)

          {:error, error} ->
            {:error, error}
        end
      end

      defp try_eval(expression, %{resource: resource, actor: actor}) do
        case Ash.Filter.hydrate_refs(expression, %{
               resource: resource,
               aggregates: %{},
               calculations: %{},
               public?: false
             }) do
          {:ok, hydrated} ->
            Ash.Expr.eval_hydrated(hydrated,
              resource: resource,
              unknown_on_unknown_refs?: true,
              actor: actor
            )

          {:error, error} ->
            {:error, error}
        end
      end

      def auto_filter(actor, authorizer, opts) do
        opts = Keyword.put_new(opts, :resource, authorizer.resource)

        context =
          case authorizer.subject do
            %{context: context} -> context
            _ -> %{}
          end

        Ash.Expr.fill_template(
          filter(actor, authorizer, opts),
          actor: actor,
          tenant: authorizer.subject.to_tenant,
          args: Ash.Policy.FilterCheck.args(authorizer),
          context: context
        )
      end

      def auto_filter_not(actor, authorizer, opts) do
        opts = Keyword.put_new(opts, :resource, authorizer.resource)

        context =
          case authorizer.subject do
            %{context: context} -> context
            _ -> %{}
          end

        Ash.Expr.fill_template(
          reject(actor, authorizer, opts),
          actor: actor,
          tenant: authorizer.subject.to_tenant,
          args: Ash.Policy.FilterCheck.args(authorizer),
          context: context
        )
      end

      def reject(actor, authorizer, opts) do
        opts = Keyword.put_new(opts, :resource, authorizer.resource)
        [not: filter(actor, authorizer, opts)]
      end

      def check(actor, data, authorizer, opts) do
        pkey = Ash.Resource.Info.primary_key(authorizer.resource)

        filter = Ash.pkey_filter(data, pkey)

        authorizer.resource
        |> Ash.Query.filter(^filter)
        |> Ash.Query.filter(^auto_filter(actor, authorizer, opts))
        |> Ash.Query.set_context(%{private: %{internal?: true}})
        |> Ash.Policy.FilterCheck.read_as_subject(authorizer)
        |> case do
          {:ok, authorized_data} ->
            authorized_pkeys = Enum.map(authorized_data, &Map.take(&1, pkey))

            Enum.filter(data, fn record ->
              Map.take(record, pkey) in authorized_pkeys
            end)

          {:error, error} ->
            {:error, error}
        end
      end

      def expand_description(actor, authorizer, opts) do
        changeset =
          case authorizer.subject do
            %Ash.Changeset{} = changeset -> changeset
            _ -> nil
          end

        opts = Keyword.update(opts, :resource, authorizer.resource, &(&1 || authorizer.resource))

        {:ok,
         actor
         |> filter(authorizer, opts)
         |> Ash.Expr.fill_template(
           actor: actor,
           tenant: authorizer.subject.to_tenant,
           args: authorizer.subject.arguments,
           context: authorizer.subject.context,
           changeset: changeset
         )
         |> inspect()}
      end

      def prefer_expanded_description?, do: false

      defoverridable init: 1,
                     reject: 3,
                     requires_original_data?: 2,
                     expand_description: 3,
                     prefer_expanded_description?: 0
    end
  end

  @doc false
  # Reads the records a filter check is decided against as the action reads them: in its
  # tenant, with its multitenancy, and at the point in time of a read "as of" one. Otherwise
  # the filter is decided on the rows of every tenant, and on the current version of the
  # records.
  def read_as_subject(query, %{subject: subject} = authorizer) do
    query
    |> Ash.Query.set_context(%{private: %{multitenancy: subject_multitenancy(authorizer)}})
    |> Ash.Actions.Read.unpaginated_read(
      nil,
      [
        authorize?: false,
        domain: authorizer.domain,
        tenant: Ash.Policy.Authorizer.subject_tenant(subject)
      ] ++ Ash.Policy.Authorizer.subject_as_of(subject)
    )
  end

  # An action that bypasses multitenancy reads the records of every tenant, so the records are
  # read again in the same way. The context of the subject decides before its action, as it
  # does for the action itself.
  defp subject_multitenancy(%{subject: %{context: %{private: %{multitenancy: multitenancy}}}})
       when not is_nil(multitenancy),
       do: multitenancy

  defp subject_multitenancy(%{subject: %{context: %{multitenancy: multitenancy}}})
       when not is_nil(multitenancy),
       do: multitenancy

  defp subject_multitenancy(%{action: action}), do: Map.get(action, :multitenancy)

  def is_filter_check?(module) do
    :erlang.function_exported(module, :filter, 3)
  end

  @doc false
  def args(%{changeset: %{arguments: arguments}}) do
    arguments
  end

  def args(%{query: %{arguments: arguments}}) do
    arguments
  end

  def args(%{action_input: %{arguments: arguments}}) do
    arguments
  end

  def args(_), do: %{}
end
