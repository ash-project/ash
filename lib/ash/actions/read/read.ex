# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Actions.Read do
  @moduledoc false

  alias Ash.Actions.Helpers
  alias Ash.Actions.Read.RelatedAuthorization
  alias Ash.Error.Invalid.{LimitRequired, NonCountableAction, PaginationRequired}
  alias Ash.Filter

  require Logger
  require Ash.Query
  import Ash.Expr
  require Ash.Tracer

  def unpaginated_read(query, action \\ nil, opts \\ []) do
    run(query, action, Keyword.put(opts, :skip_pagination?, true))
  end

  def read_and_return_unpaged(query, action \\ nil, opts \\ []) do
    run(query, action, Keyword.put(opts, :return_unpaged?, true))
  end

  @spec run(Ash.Query.t(), Ash.Resource.Actions.action(), Keyword.t()) ::
          {:ok, Ash.Page.page() | list(Ash.Resource.Record.t())}
          | {:ok, Ash.Page.page() | list(Ash.Resource.Record.t()), Ash.Query.t()}
          | {:error, term}
  def run(query, action, opts \\ [])

  def run(%{valid?: false, errors: errors}, _action, _opts) do
    {:error, Ash.Error.to_error_class(errors)}
  end

  def run(query, action, opts) do
    query = Ash.Query.new(query)

    domain =
      query.domain || opts[:domain] || Ash.Resource.Info.domain(query.resource) ||
        Ash.Actions.Helpers.maybe_embedded_domain(query.resource)

    if !domain do
      raise Ash.Error.Framework.AssumptionFailed, message: "got a query without a domain"
    end

    query =
      if opts[:initial_data] do
        Ash.Query.set_context(query, %{query_for: :load})
      else
        query
      end

    {query, opts} = Ash.Actions.Helpers.set_context_and_get_opts(domain, query, opts)
    query = Helpers.apply_opts_load(query, opts)

    query = %{query | domain: domain}

    action = get_action(query.resource, action || query.action)

    try do
      tracer =
        if opts[:initial_data] do
          nil
        else
          opts[:tracer]
        end

      Ash.Tracer.span :action,
                      fn ->
                        Ash.Domain.Info.span_name(query.domain, query.resource, action.name)
                      end,
                      tracer do
        metadata = fn ->
          %{
            domain: query.domain,
            resource: query.resource,
            resource_short_name: Ash.Resource.Info.short_name(query.resource),
            actor: opts[:actor],
            tenant: opts[:tenant],
            action: action.name,
            authorize?: opts[:authorize?]
          }
        end

        Ash.Tracer.telemetry_span [:ash, Ash.Domain.Info.short_name(query.domain), :read],
                                  metadata,
                                  skip?: !!opts[:initial_data] do
          Ash.Tracer.set_metadata(tracer, :action, metadata)

          case forbidden_before_around_transaction(query, action, opts) do
            {:error, error} ->
              {:error, error}
              |> run_after_transaction_hooks(query)
              |> handle_run_error(query, action, opts)

            :ok ->
              run_around_transaction_hooks(query, fn query ->
                query
                |> do_run(action, opts)
                |> handle_run_error(query, action, opts)
              end)
          end
        end
      end
    rescue
      e ->
        reraise Ash.Error.to_error_class(e,
                  query: query,
                  stacktrace: __STACKTRACE__,
                  bread_crumbs: [
                    "Exception raised in: #{inspect(query.resource)}.#{action.name}"
                  ]
                ),
                __STACKTRACE__
    end
  end

  defp handle_run_error({:error, error}, query, action, opts) do
    error =
      Ash.Error.to_error_class(
        error,
        bread_crumbs: "Error returned from: #{inspect(query.resource)}.#{action.name}"
      )

    if opts[:tracer] do
      stacktrace =
        case error do
          %{stacktrace: %{stacktrace: stacktrace}} ->
            stacktrace || []

          _ ->
            {:current_stacktrace, stacktrace} =
              Process.info(self(), :current_stacktrace)

            stacktrace
        end

      Ash.Tracer.set_handled_error(opts[:tracer], Ash.Error.to_error_class(error),
        stacktrace: stacktrace
      )
    end

    {:error, error}
  end

  defp handle_run_error(other, _query, _action, _opts), do: other

  # An `around_transaction` hook wraps the whole read, and the read is authorized inside it.
  # So that the hook does not run for a read the policies forbid outright, such a read is
  # refused before its hooks. The hooks of a query that was not built for the action are
  # the caller's own, and the action is not known to be authorized with them yet.
  #
  # Only a forbidden read is refused here. Anything else is left to the read, which
  # authorizes again with everything it knows.
  defp forbidden_before_around_transaction(%{around_transaction: []}, _action, _opts), do: :ok

  defp forbidden_before_around_transaction(query, action, opts) do
    opts = sanitize_opts(opts, query)

    with true <- query.__validated_for_action__ == action.name,
         false <- !!opts[:unsafe_no_authorize?],
         {:ok, %{valid?: true} = query} <- handle_multitenancy(query),
         {:error, error} <- authorize_query(query, opts),
         %Ash.Error.Forbidden{} = error <- Ash.Error.to_error_class(error, query: query) do
      {:error, error}
    else
      _ -> :ok
    end
  end

  defp run_around_transaction_hooks(%{around_transaction: []} = query, func),
    do: func.(query)

  defp run_around_transaction_hooks(%{around_transaction: [around | rest]} = query, func) do
    query
    |> set_phase(:around_transaction)
    |> around.(fn query ->
      run_around_transaction_hooks(%{query | around_transaction: rest}, func)
    end)
  end

  defp run_before_transaction_hooks(%{before_transaction: []} = query) do
    {:ok, query}
  end

  defp run_before_transaction_hooks(query) do
    Enum.reduce_while(
      query.before_transaction,
      {:ok, query},
      fn before_transaction, {:ok, query} ->
        tracer = query.context[:private][:tracer]

        metadata = fn ->
          %{
            domain: query.domain,
            resource: query.resource,
            resource_short_name: Ash.Resource.Info.short_name(query.resource),
            actor: query.context[:private][:actor],
            tenant: query.tenant,
            action: query.action && query.action.name,
            authorize?: query.context[:private][:authorize?]
          }
        end

        result =
          Ash.Tracer.span :before_transaction,
                          "before_transaction",
                          tracer do
            Ash.Tracer.set_metadata(tracer, :before_transaction, metadata)

            Ash.Tracer.telemetry_span [:ash, :before_transaction], metadata do
              before_transaction.(query)
            end
          end

        case result do
          %Ash.Query{} = query ->
            {:cont, {:ok, query}}

          {:error, error} ->
            {:halt, {:error, error}}

          other ->
            raise """
            Invalid return value from before_transaction hook. Expected one of:

            * %Ash.Query{}
            * {:error, error}

            Got:

            #{inspect(other)}
            """
        end
      end
    )
  end

  defp run_after_transaction_hooks(result, %{after_transaction: []} = _query) do
    result
  end

  defp run_after_transaction_hooks(result, query) do
    query.after_transaction
    |> Enum.reduce(
      result,
      fn after_transaction, result ->
        tracer = query.context[:private][:tracer]

        metadata = fn ->
          %{
            domain: query.domain,
            resource: query.resource,
            resource_short_name: Ash.Resource.Info.short_name(query.resource),
            actor: query.context[:private][:actor],
            tenant: query.tenant,
            action: query.action && query.action.name,
            authorize?: query.context[:private][:authorize?]
          }
        end

        Ash.Tracer.span :after_transaction,
                        "after_transaction",
                        tracer do
          Ash.Tracer.set_metadata(tracer, :after_transaction, metadata)

          Ash.Tracer.telemetry_span [:ash, :after_transaction], metadata do
            after_transaction.(query, result)
          end
        end
      end
    )
  end

  defp do_run(query, action, opts) do
    {query, opts} =
      if opts[:unsafe_no_authorize?] do
        {Ash.Query.set_context(query, %{private: %{authorize?: false}}),
         Keyword.put(opts, :authorize?, false)}
      else
        {query, opts}
      end

    opts = sanitize_opts(opts, query)
    action = get_action(query.resource, query.action || action)

    query =
      if action.type == :read do
        for_read(
          query,
          action,
          opts[:initial_data],
          actor: opts[:actor],
          authorize?: opts[:authorize?],
          timeout: opts[:timeout],
          tenant: opts[:tenant]
        )
      else
        query
      end

    initial_query = query
    query = add_field_level_auth(query, query.domain, opts)

    query = %{
      query
      | timeout:
          opts[:timeout] || query.timeout || (query.action && query.action.timeout) ||
            Ash.Domain.Info.timeout(query.domain)
    }

    query =
      add_calc_context_to_query(
        query,
        opts[:actor],
        opts[:authorize?],
        query.tenant,
        opts[:tracer],
        query.domain,
        expand?: false,
        parent_stack: parent_stack_from_context(query.context),
        source_context: query.context
      )

    relationship? = Map.has_key?(query.context, :accessing_from)

    page_opts =
      cond do
        # with no page, an unpaginated read doesn't pick up the action's default limit or
        # run a count for it
        opts[:skip_pagination?] -> nil
        Keyword.has_key?(opts, :page) -> page_opts(action, opts[:page], relationship?)
        true -> page_opts(action, query.page, relationship?)
      end
      |> clamp_page_limit(action, query)

    opts = Keyword.delete(opts, :page)

    query = Ash.Query.page(query, page_opts)

    query =
      if opts[:initial_data] do
        query
      else
        load_and_select_sort(query, page_opts)
      end

    query = add_relationship_count_aggregates(query)

    pkey = Ash.Resource.Info.primary_key(query.resource)

    # we should probably lazily check this
    missing_pkeys? =
      Enum.empty?(pkey) ||
        (opts[:initial_data] &&
           Enum.any?(opts[:initial_data], fn record ->
             Enum.any?(Map.take(record, pkey), fn {_, v} -> is_nil(v) end)
           end))

    reuse_values? = Keyword.get(opts, :reuse_values?, false)

    # Lazily loading onto existing records: drop calculations and aggregates the
    # records already have *before* the calculations are split and their
    # dependencies are selected, otherwise they (and the data layer query for
    # their dependencies) would still run.
    query =
      if opts[:lazy?] && opts[:initial_data] do
        unload_loaded_calculations_and_aggregates(query, opts[:initial_data])
      else
        query
      end

    case Ash.Actions.Read.Calculations.split_and_load_calculations(
           query.domain,
           query,
           missing_pkeys?,
           Keyword.fetch(opts, :initial_data),
           reuse_values?,
           opts[:authorize?]
         ) do
      {:error, %Ash.Query{errors: errors} = query} ->
        {:error, Ash.Error.to_error_class(errors, query: query)}

      {:error, error} ->
        {:error, Ash.Error.to_error_class(error)}

      {:ok, calculations_in_query, calculations_at_runtime, query} ->
        query =
          add_calc_context_to_query(
            query,
            opts[:actor],
            opts[:authorize?],
            query.tenant,
            opts[:tracer],
            query.domain,
            expand?: false,
            parent_stack: parent_stack_from_context(query.context),
            source_context: query.context
          )

        calculations_at_runtime =
          Enum.map(
            calculations_at_runtime,
            &add_calc_context(
              &1,
              opts[:actor],
              opts[:authorize?],
              query.tenant,
              opts[:tracer],
              query.domain,
              query.resource,
              parent_stack: parent_stack_from_context(query.context),
              source_context: query.context
            )
          )

        calculations_in_query =
          Enum.map(
            calculations_in_query,
            &add_calc_context(
              &1,
              opts[:actor],
              opts[:authorize?],
              query.tenant,
              opts[:tracer],
              query.domain,
              query.resource,
              parent_stack: parent_stack_from_context(query.context),
              source_context: query.context
            )
          )

        source_fields =
          if !opts[:initial_data] do
            source_fields(query)
          end

        query =
          if opts[:initial_data] do
            select =
              source_fields(query, opts[:lazy?] && opts[:initial_data]) ++ (query.select || [])

            select =
              if reuse_values? do
                remove_already_selected(select, opts[:initial_data])
              else
                select
              end

            %{query | select: select}
          else
            Ash.Query.ensure_selected(query, source_fields)
          end

        {query, stop?} = add_async_limiter(query, calculations_at_runtime, opts)

        if opts[:data_layer_query?] do
          data_layer_query(
            query,
            calculations_at_runtime,
            calculations_in_query,
            source_fields,
            opts
          )
        else
          try do
            data_result =
              if opts[:initial_data] do
                load(
                  opts[:initial_data],
                  query,
                  calculations_at_runtime,
                  calculations_in_query,
                  missing_pkeys?,
                  opts
                )
              else
                do_read(
                  query,
                  calculations_at_runtime,
                  calculations_in_query,
                  source_fields,
                  opts
                )
              end

            {data_result, query_ran} =
              case data_result do
                {:ok, _result, _count, _calculations_at_runtime, _calculations_in_query, query} =
                    data_result ->
                  {data_result, query}

                {{:error, _} = data_result, query} ->
                  {data_result, query}

                data_result ->
                  {data_result, query}
              end

            query = Ash.Query.set_context(query, %{shared: query_ran.context[:shared]})

            with {:ok, data, count, calculations_at_runtime, calculations_in_query, new_query} <-
                   data_result,
                 data = add_read_metadata(data, new_query),
                 {:ok, data} <-
                   load_through_attributes(
                     data,
                     %{query_ran | calculations: Map.new(calculations_in_query, &{&1.name, &1})},
                     query.domain,
                     opts[:actor],
                     opts[:tracer],
                     opts[:authorize?]
                   ),
                 {:ok, data} <-
                   load_relationships(data, query, opts),
                 {:ok, data} <-
                   Ash.Actions.Read.Calculations.run(
                     data,
                     query,
                     calculations_at_runtime,
                     calculations_in_query
                   ),
                 {:ok, data} <-
                   load_through_attributes(
                     data,
                     %{
                       query
                       | calculations: Map.new(calculations_at_runtime, &{&1.name, &1}),
                         load_through:
                           Map.drop(query.load_through || %{}, [:attribute, :aggregate])
                     },
                     query.domain,
                     opts[:actor],
                     opts[:tracer],
                     opts[:authorize?],
                     false
                   ) do
              data
              |> Helpers.restrict_field_access(query)
              |> add_read_metadata(new_query)
              |> attach_fields(opts[:initial_data], initial_query, query, missing_pkeys?)
              |> cleanup_field_auth(query)
              |> Ash.Actions.Read.Calculations.remove_dependencies(query, initial_query)
              |> add_page(
                query.action,
                count,
                new_query.sort,
                query,
                new_query,
                opts
              )
              |> add_query(query, opts)
            else
              {:error, %Ash.Query{errors: errors} = query} ->
                {:error, Ash.Error.to_error_class(errors, query: query)}

              {:error, error} ->
                {:error, Ash.Error.to_error_class(error, query: query)}
            end
          after
            if stop? do
              Agent.stop(query.context[:private][:async_limiter])
            end
          end
        end
    end
  end

  defp load_relationships(data, query, opts) do
    lazy? = !!opts[:lazy?]
    reuse_values? = !!opts[:reuse_values?]

    context =
      %{
        actor: opts[:actor],
        tenant: query.tenant,
        authorize?: opts[:authorize?],
        domain: query.domain
      }

    if query.load in [[], nil] do
      {:ok, data}
    else
      case query.action.manual do
        {module, opts} ->
          if module.has_load_relationships?() do
            Ash.Resource.ManualRead.load_relationships(module, query, data, opts, context, lazy?)
          else
            Ash.Actions.Read.Relationships.load(
              data,
              query,
              lazy?,
              reuse_values?
            )
          end

        _ ->
          Ash.Actions.Read.Relationships.load(
            data,
            query,
            lazy?,
            reuse_values?
          )
      end
    end
  end

  defp do_read(
         %{action: action} = query,
         calculations_at_runtime,
         calculations_in_query,
         source_fields,
         opts
       ) do
    with {:ok, %{valid?: true} = query} <- handle_multitenancy(query),
         query <- add_select_if_none_exists(query),
         pre_authorization_query <- query,
         :ok <- validate_sort_input(query, opts),
         {:ok, query} <- authorize_query(query, opts),
         {:ok, sort} <-
           add_calc_context_to_sort(
             query.sort,
             opts[:actor],
             opts[:authorize?],
             query.tenant,
             opts[:tracer],
             query.resource,
             query.domain,
             parent_stack: parent_stack_from_context(query.context),
             first_combination: Enum.at(query.combination_of, 0),
             source_context: query.context
           ),
         query <- %{
           query
           | filter:
               add_calc_context_to_filter(
                 query.filter,
                 opts[:actor],
                 opts[:authorize?],
                 query.tenant,
                 opts[:tracer],
                 query.domain,
                 query.resource,
                 parent_stack: parent_stack_from_context(query.context),
                 source_context: query.context
               ),
             sort: sort
         } do
      case run_before_transaction_hooks(query) do
        {:ok, query} ->
          # Update calculation contexts with any context changes from before_transaction hooks
          query =
            add_calc_context_to_query(
              query,
              opts[:actor],
              opts[:authorize?],
              query.tenant,
              opts[:tracer],
              query.domain,
              expand?: false,
              parent_stack: parent_stack_from_context(query.context),
              source_context: query.context
            )

          calculations_at_runtime =
            Enum.map(calculations_at_runtime, fn calc ->
              add_calc_context(
                calc,
                opts[:actor],
                opts[:authorize?],
                query.tenant,
                opts[:tracer],
                query.domain,
                query.resource,
                source_context: query.context
              )
            end)

          calculations_in_query =
            Enum.map(calculations_in_query, fn calc ->
              add_calc_context(
                calc,
                opts[:actor],
                opts[:authorize?],
                query.tenant,
                opts[:tracer],
                query.domain,
                query.resource,
                source_context: query.context
              )
            end)

          maybe_in_transaction(query, opts, fn notify_callback ->
            with query_before_pagination <- query,
                 {query, calculations_at_runtime, calculations_in_query} <-
                   Ash.Actions.Read.Calculations.deselect_known_forbidden_fields(
                     query,
                     calculations_at_runtime,
                     calculations_in_query,
                     source_fields
                   ),
                 {:ok, data_layer_calculations} <-
                   hydrate_calculations(query, calculations_in_query),
                 {:ok, query} <- hydrate_aggregates(query),
                 {:ok, query} <-
                   hydrate_sort(
                     query,
                     opts[:actor],
                     opts[:authorize?],
                     query.tenant,
                     opts[:tracer],
                     query.domain
                   ),
                 {:ok, query} <-
                   hydrate_combinations(
                     query,
                     opts[:actor],
                     opts[:authorize?],
                     query.tenant,
                     opts[:tracer],
                     query.domain,
                     query.resource,
                     expand?: true,
                     parent_stack: parent_stack_from_context(query.context),
                     source_context: query.context
                   ),
                 {:ok, query, data_layer_calculations, relationship_path_filters} <-
                   authorize_related(
                     query,
                     pre_authorization_query,
                     data_layer_calculations,
                     opts
                   ),
                 query <- Ash.Query.unset(query, :calculations),
                 {%{valid?: true} = query, before_notifications} <- run_before_action(query),
                 {:ok, count} <-
                   fetch_count(
                     query,
                     query_before_pagination,
                     relationship_path_filters,
                     opts,
                     true
                   ) do
              ensure_task_stopped(count, fn ->
                with {:ok, query} <- paginate(query, action, opts[:skip_pagination?]),
                     :ok <- validate_combinations(query, calculations_at_runtime, query.load),
                     {:ok, data_layer_query} <-
                       Ash.Query.data_layer_query(query,
                         data_layer_calculations: data_layer_calculations,
                         run_authorize_results?: true
                       ),
                     {{:ok, results}, query} <-
                       run_query(
                         set_phase(query, :executing),
                         data_layer_query,
                         %{
                           actor: opts[:actor],
                           tenant: query.tenant,
                           authorize?: opts[:authorize?],
                           domain: query.domain
                         },
                         !Keyword.has_key?(opts, :initial_data)
                       )
                       |> Helpers.rollback_if_in_transaction(
                         query.resource,
                         query
                       ),
                     :ok <- validate_get(results, query.action, query),
                     {query, results} <- drop_pagination_extra(query, results, opts),
                     results <- add_keysets(query, results, query.sort),
                     {:ok, results} <- run_authorize_results(query, results),
                     {:ok, results, after_notifications} <- run_after_action(query, results),
                     {:ok, count} <- maybe_await(count, query.timeout) do
                  notify_callback.(query, before_notifications ++ after_notifications)

                  with {:ok, results} <- run_after_transaction_hooks({:ok, results}, query) do
                    {:ok, results, count, calculations_at_runtime, calculations_in_query, query}
                  end
                else
                  other ->
                    other
                    |> handle_failed_query(notify_callback, query)
                    |> run_after_transaction_hooks(query)
                end
              end)
            else
              other ->
                other
                |> handle_failed_query(notify_callback, query)
                |> run_after_transaction_hooks(query)
            end
          end)

        {:error, error} ->
          error_result = {:error, error}
          run_after_transaction_hooks(error_result, query)
      end
    else
      {:ok, query} ->
        {run_after_transaction_hooks({:error, query}, query), query}

      {:error, error} ->
        {run_after_transaction_hooks({:error, error}, query), query}
    end
  end

  defp ensure_task_stopped(%Task{} = task, fun) do
    fun.()
  after
    Task.shutdown(task, :brutal_kill)
  end

  defp ensure_task_stopped(_, fun), do: fun.()

  defp handle_failed_query(result, notify_callback, authorized_query) do
    case result do
      {%{valid?: false} = query, before_notifications} ->
        notify_callback.(query, before_notifications)
        {:error, query}

      {{:error, %Ash.Query{} = query}, _} ->
        {:error, query}

      {{:error, error}, query} ->
        {:error, Ash.Query.add_error(query, replace_forbidden_placeholder(error, query))}

      {:ok, %Ash.Query{valid?: false} = query} ->
        {:error, query}

      %Ash.Query{} = query ->
        {:error, query}

      {:error, error} ->
        {:error, replace_forbidden_placeholder(error, authorized_query)}
    end
  end

  defp replace_forbidden_placeholder(
         %Ash.Error.Forbidden.Placeholder{authorizer: authorizer},
         query
       ) do
    Ash.Authorizer.exception(
      authorizer,
      :forbidden,
      query.context[:private][:authorizer_state][authorizer]
    )
  end

  defp replace_forbidden_placeholder(error, _query), do: error

  defp data_layer_query(
         %{action: action} = query,
         calculations_at_runtime,
         calculations_in_query,
         source_fields,
         opts
       ) do
    initial_query = query

    with {:ok, %{valid?: true} = query} <- handle_multitenancy(query),
         query <- add_select_if_none_exists(query),
         pre_authorization_query <- query,
         :ok <- validate_sort_input(query, opts),
         {:ok, query} <- authorize_query(query, opts),
         {:ok, sort} <-
           add_calc_context_to_sort(
             query.sort,
             opts[:actor],
             opts[:authorize?],
             query.tenant,
             opts[:tracer],
             query.resource,
             query.domain,
             parent_stack: parent_stack_from_context(query.context),
             first_combination: Enum.at(query.combination_of, 0),
             source_context: query.context
           ),
         query <- %{
           query
           | filter:
               add_calc_context_to_filter(
                 query.filter,
                 opts[:actor],
                 opts[:authorize?],
                 query.tenant,
                 opts[:tracer],
                 query.domain,
                 query.resource,
                 parent_stack: parent_stack_from_context(query.context),
                 source_context: query.context
               ),
             sort: sort
         },
         query_before_pagination <- query,
         {query, calculations_at_runtime, calculations_in_query} <-
           Ash.Actions.Read.Calculations.deselect_known_forbidden_fields(
             query,
             calculations_at_runtime,
             calculations_in_query,
             source_fields
           ),
         {:ok, data_layer_calculations} <- hydrate_calculations(query, calculations_in_query),
         {:ok, query} <- hydrate_aggregates(query),
         {:ok, query} <-
           hydrate_sort(
             query,
             opts[:actor],
             opts[:authorize?],
             query.tenant,
             opts[:tracer],
             query.domain
           ),
         {:ok, query} <-
           hydrate_combinations(
             query,
             opts[:actor],
             opts[:authorize?],
             query.tenant,
             opts[:tracer],
             query.domain,
             query.resource,
             expand?: true,
             parent_stack: parent_stack_from_context(query.context),
             source_context: query.context
           ),
         {:ok, query, data_layer_calculations, relationship_path_filters} <-
           authorize_related(query, pre_authorization_query, data_layer_calculations, opts),
         query <- Ash.Query.unset(query, :calculations),
         {%{valid?: true} = query, before_notifications} <- run_before_action(query),
         {:ok, count} <-
           fetch_count(
             query,
             query_before_pagination,
             relationship_path_filters,
             opts,
             false
           ) do
      ensure_task_stopped(count, fn ->
        with {:ok, query} <- paginate(query, action, opts[:skip_pagination?]),
             :ok <- validate_combinations(query, calculations_at_runtime, query.load),
             {:ok, data_layer_query} <-
               Ash.Query.data_layer_query(query,
                 data_layer_calculations: data_layer_calculations,
                 run_authorize_results?: true
               ) do
          # `Ash.page/2` reruns the read with these, so it must produce a page.
          page_opts = Keyword.delete(opts, :data_layer_query?)

          {:ok,
           %{
             query: data_layer_query,
             ash_query: query,
             load: fn query_ran, data ->
               case data do
                 %struct{results: results} = page
                 when struct in [Ash.Page.Offset, Ash.Page.Keyset] ->
                   with {:ok, results} <-
                          load_data_layer_results(
                            results,
                            query_ran,
                            query,
                            initial_query,
                            calculations_at_runtime,
                            calculations_in_query,
                            opts
                          ) do
                     {:ok, %{page | results: results}}
                   end

                 results when is_list(results) ->
                   # Raw rows from a data layer query the caller ran themselves.
                   with {:ok, results} <-
                          load_data_layer_results(
                            results,
                            query_ran,
                            query,
                            initial_query,
                            calculations_at_runtime,
                            calculations_in_query,
                            opts
                          ),
                        {:ok, resolved_count} <- count.() do
                     {:ok,
                      add_page(
                        results,
                        query.action,
                        resolved_count,
                        query.sort,
                        initial_query,
                        query,
                        page_opts
                      )}
                   else
                     {:error, error} ->
                       {:error, Ash.Error.to_error_class(error, query: query)}
                   end
               end
             end,
             run: fn data_layer_query ->
               notify? = !Process.put(:ash_started_transaction?, true)

               try do
                 with {{:ok, results}, query} <-
                        run_query(
                          set_phase(query, :executing),
                          data_layer_query,
                          %{
                            actor: opts[:actor],
                            tenant: query.tenant,
                            authorize?: opts[:authorize?],
                            domain: query.domain
                          },
                          !Keyword.has_key?(opts, :initial_data)
                        )
                        |> Helpers.rollback_if_in_transaction(
                          query.resource,
                          query
                        ),
                      :ok <- validate_get(results, query.action, query),
                      {query, results} <- drop_pagination_extra(query, results, opts),
                      results <- add_keysets(query, results, query.sort),
                      {:ok, results} <- run_authorize_results(query, results),
                      {:ok, results, after_notifications} <- run_after_action(query, results),
                      {:ok, resolved_count} <- count.() do
                   notify_or_store(query, before_notifications ++ after_notifications, notify?)

                   {:ok,
                    results
                    |> add_read_metadata(query)
                    |> add_page(
                      query.action,
                      resolved_count,
                      query.sort,
                      initial_query,
                      query,
                      page_opts
                    )}
                 else
                   {%{valid?: false} = query, before_notifications} ->
                     notify_or_store(query, before_notifications, notify?)
                     {:error, Ash.Error.to_ash_error(query)}

                   {{:error, %Ash.Query{} = query}, _} ->
                     {:error, Ash.Error.to_ash_error(query)}

                   {{:error, error}, query} ->
                     {:error,
                      Ash.Error.to_ash_error(
                        Ash.Query.add_error(query, replace_forbidden_placeholder(error, query))
                      )}

                   {:ok, %Ash.Query{valid?: false} = query} ->
                     {:error, Ash.Error.to_ash_error(query)}

                   %Ash.Query{} = query ->
                     {:error, Ash.Error.to_ash_error(query)}

                   {:error, error} ->
                     {:error, Ash.Error.to_ash_error(replace_forbidden_placeholder(error, query))}
                 end
               after
                 if notify? do
                   Process.delete(:ash_started_transaction?)
                   notify_or_store(query, [], true)
                 end
               end
             end,
             count: fn -> count.() end
           }}
        else
          {:error, error} ->
            {{:error, error}, query}
        end
      end)
    else
      {:ok, query} ->
        {{:error, query}, query}

      {:error, error} ->
        {{:error, error}, query}
    end
  end

  defp validate_combinations(%{combination_of: []}, _, _) do
    :ok
  end

  defp validate_combinations(query, runtime_calculations, load) do
    case query.combination_of do
      [%{type: type} | _] when type != :base ->
        {:error, "Invalid combinations. The first combination must have type `:base`."}

      combination_of ->
        default_select =
          MapSet.to_list(Ash.Resource.Info.selected_by_default_attribute_names(query.resource))

        fieldsets =
          Enum.map(
            combination_of,
            &Enum.sort(Enum.uniq((&1.select || default_select) ++ Map.keys(&1.calculations)))
          )

        case Enum.uniq(fieldsets) do
          [fieldset] ->
            if requires_pkey_but_not_selecting_it(
                 query,
                 fieldset,
                 default_select,
                 runtime_calculations,
                 load
               ) do
              :ok
            else
              {:error,
               "When runtime calculations, loads, or more attributes in the parent select but not the combination fieldsets are present, all fieldsets must contain the primary key of the resource."}
            end

          _ ->
            {:error,
             """
             Invalid combinations. All fieldsets must be the same, got the following:

             #{inspect(query.combination_of)}
             """}
        end
    end
  end

  defp requires_pkey_but_not_selecting_it(
         query,
         fieldset,
         default_select,
         runtime_calculations,
         load
       ) do
    Enum.all?(query.select || default_select, &(&1 in fieldset)) ||
      (Enum.empty?(runtime_calculations) && Enum.empty?(load)) ||
      Enum.all?(
        Ash.Resource.Info.primary_key(query.resource),
        &Enum.member?(fieldset, &1)
      )
  end

  defp add_relationship_count_aggregates(query) do
    Enum.reduce(query.load, query, fn {relationship_name, related_query}, query ->
      relationship = Ash.Resource.Info.relationship(query.resource, relationship_name)

      related_query =
        case related_query do
          [] -> Ash.Query.new(relationship.destination)
          query -> query
        end

      needs_count? = related_query.page && related_query.page[:count] == true

      if needs_count? do
        related_query =
          Ash.Query.unset(related_query, [
            :sort,
            :distinct,
            :distinct_sort,
            :lock,
            :load,
            :page,
            :aggregates
          ])

        aggregate_name = paginated_relationship_count_aggregate_name(relationship.name)

        query
        |> Ash.Query.aggregate(aggregate_name, :count, relationship.name,
          query: related_query,
          default: 0
        )
      else
        query
      end
    end)
  end

  @doc false
  def paginated_relationship_count_aggregate_name(relationship_name) do
    "__paginated_#{relationship_name}_count__"
  end

  # Everything `Ash.read/2` does to records after they come back from the data
  # layer, minus paging.
  defp load_data_layer_results(
         records,
         query_ran,
         query,
         initial_query,
         calculations_at_runtime,
         calculations_in_query,
         opts
       ) do
    with {:ok, records} <-
           load_through_attributes(
             records,
             %{query_ran | calculations: Map.new(calculations_in_query, &{&1.name, &1})},
             query.domain,
             opts[:actor],
             opts[:tracer],
             opts[:authorize?]
           ),
         {:ok, records} <- load_relationships(records, query, opts),
         {:ok, records} <-
           Ash.Actions.Read.Calculations.run(
             records,
             query,
             calculations_at_runtime,
             calculations_in_query
           ),
         {:ok, records} <-
           load_through_attributes(
             records,
             %{
               query
               | calculations: Map.new(calculations_at_runtime, &{&1.name, &1}),
                 load_through: Map.drop(query.load_through || %{}, [:attribute, :aggregate])
             },
             query.domain,
             opts[:actor],
             opts[:tracer],
             opts[:authorize?],
             false
           ) do
      records =
        records
        |> Helpers.restrict_field_access(query)
        |> add_read_metadata(query)
        |> attach_fields(nil, initial_query, query, false)
        |> cleanup_field_auth(query)
        |> Ash.Actions.Read.Calculations.remove_dependencies(query, initial_query)

      {:ok, records}
    else
      {:error, %Ash.Query{errors: errors} = query} ->
        {:error, Ash.Error.to_error_class(errors, query: query)}

      {:error, error} ->
        {:error, Ash.Error.to_error_class(error, query: query)}
    end
  end

  @doc false
  def cleanup_field_auth(records, query, top_level? \\ true)

  def cleanup_field_auth(
        records,
        %{context: %{private: %{loading_relationship?: true}}},
        _top_level?
      ) do
    records
  end

  def cleanup_field_auth(nil, _query, _top_level?), do: nil
  def cleanup_field_auth([], _query, _top_level?), do: []
  def cleanup_field_auth(%Ash.NotLoaded{} = not_loaded, _query, _top_level?), do: not_loaded

  def cleanup_field_auth([%resource{} | _] = records, [], top_level?),
    do: cleanup_field_auth(records, resource |> Ash.Query.new(), top_level?)

  def cleanup_field_auth(%struct{results: results} = page, query, top_level?)
      when struct in [Ash.Page.Keyset, Ash.Page.Offset] do
    %{page | results: cleanup_field_auth(results, query, top_level?)}
  end

  def cleanup_field_auth(records, %{resource: resource} = query, top_level?)
      when is_list(records) do
    records =
      if top_level? do
        records
      else
        query =
          Ash.Query.set_context(query, %{private: %{cleaning_up_field_auth?: true}})

        Helpers.restrict_field_access(records, query)
      end

    # Ensure loadable attributes are included in load_through for cleanup,
    # even if they weren't explicitly in the query's load_through.
    # This matches what load_through_attributes does dynamically.
    attribute_load_through =
      resource
      |> Ash.Resource.Info.attributes()
      |> Enum.filter(fn %{name: name, type: type, constraints: constraints} ->
        Ash.Type.can_load?(type, constraints) && (is_nil(query.select) || name in query.select)
      end)
      |> Enum.map(& &1.name)
      |> Enum.reduce(query.load_through[:attribute] || %{}, fn name, acc ->
        Map.put_new(acc, name, [])
      end)

    # Embedded resources are cleaned up like related records, in one call per level.
    embedded_loads =
      for {name, further_load} <- attribute_load_through,
          type = Ash.Resource.Info.attribute(resource, name).type,
          Ash.Resource.Info.resource?(type),
          do: {name, Ash.Query.load(type, further_load)}

    attribute_load_through = Map.drop(attribute_load_through, Keyword.keys(embedded_loads))

    records =
      Enum.reduce(query.load ++ embedded_loads, records, fn {name, related_query}, records ->
        cleanup_related_field_auth(records, name, related_query)
      end)

    records =
      Enum.reduce(
        attribute_load_through,
        records,
        fn {attr_name, further_load}, records ->
          attribute = Ash.Resource.Info.attribute(resource, attr_name)

          Enum.map(records, fn record ->
            case record do
              %Ash.ForbiddenField{} ->
                record

              %Ash.NotLoaded{} ->
                record

              nil ->
                record

              record ->
                Map.update!(record, attribute.name, fn value ->
                  Ash.Type.rewrite(
                    attribute.type,
                    value,
                    [{:cleanup_field_auth, further_load}],
                    attribute.constraints
                  )
                end)
            end
          end)
        end
      )

    Enum.reduce(
      query.load_through[:calculation] || %{},
      records,
      fn {calc_name, further_load}, records ->
        Enum.map(records, fn record ->
          case Map.get(query.calculations, calc_name) do
            %{load: load, type: type, constraints: constraints} when not is_nil(load) ->
              case record do
                %Ash.ForbiddenField{} ->
                  record

                %Ash.NotLoaded{} ->
                  record

                nil ->
                  record

                record ->
                  Map.update!(record, load, fn value ->
                    Ash.Type.rewrite(
                      type,
                      value,
                      [{:cleanup_field_auth, further_load}],
                      constraints
                    )
                  end)
              end

            %{load: nil, name: name, type: type, constraints: constraints} ->
              case record do
                %Ash.ForbiddenField{} ->
                  record

                %Ash.NotLoaded{} ->
                  record

                nil ->
                  record

                record ->
                  if Map.has_key?(record.calculations, name) do
                    Map.update!(record, :calculations, fn calculations ->
                      Map.update!(calculations, name, fn value ->
                        Ash.Type.rewrite(
                          type,
                          value,
                          [{:cleanup_field_auth, further_load}],
                          constraints
                        )
                      end)
                    end)
                  else
                    record
                  end
              end

            nil ->
              record
          end
        end)
      end
    )
  end

  def cleanup_field_auth(record, query, top_level?) do
    record
    |> List.wrap()
    |> cleanup_field_auth(query, top_level?)
    |> Enum.at(0)
  end

  # Cleans up the related records of all `records` in one call instead of one call per
  # record. The same related record is often loaded under many records (e.g. the parent
  # of many children, with its own loads), so each distinct related value is cleaned
  # once and the result is reused wherever it appears.
  defp cleanup_related_field_auth(records, name, related_query) do
    related =
      Enum.flat_map(records, fn
        %Ash.ForbiddenField{} -> []
        %Ash.NotLoaded{} -> []
        nil -> []
        record -> record |> Map.fetch!(name) |> related_for_cleanup()
      end)

    primary_key =
      case related_query do
        %Ash.Query{resource: resource} -> {resource, Ash.Resource.Info.primary_key(resource)}
        _ -> nil
      end

    {indexes, distinct, _seen, _count} =
      Enum.reduce(related, {[], [], %{}, 0}, fn value, {indexes, distinct, seen, count} ->
        key = cleanup_dedup_key(value, primary_key)

        case seen do
          # Only reuse the result for exactly the same value, the key just finds it cheaply.
          %{^key => {^value, index}} ->
            {[index | indexes], distinct, seen, count}

          _ ->
            seen = if key, do: Map.put(seen, key, {value, count}), else: seen
            {[count | indexes], [value | distinct], seen, count + 1}
        end
      end)

    cleaned =
      distinct
      |> Enum.reverse()
      |> cleanup_field_auth(related_query, false)
      |> List.to_tuple()

    {records, []} =
      Enum.map_reduce(
        records,
        indexes |> Enum.reverse() |> Enum.map(&elem(cleaned, &1)),
        fn
          %Ash.ForbiddenField{} = record, cleaned ->
            {record, cleaned}

          %Ash.NotLoaded{} = record, cleaned ->
            {record, cleaned}

          nil, cleaned ->
            {nil, cleaned}

          record, cleaned ->
            {value, cleaned} = record |> Map.fetch!(name) |> put_back_cleaned(cleaned)
            {Map.put(record, name, value), cleaned}
        end
      )

    records
  end

  defp cleanup_dedup_key(%resource{} = record, {resource, [_ | _] = primary_key}),
    do: Map.take(record, primary_key)

  defp cleanup_dedup_key(_value, _primary_key), do: nil

  defp related_for_cleanup(nil), do: []
  defp related_for_cleanup(%Ash.NotLoaded{}), do: []
  defp related_for_cleanup(%Ash.ForbiddenField{}), do: []
  defp related_for_cleanup(related) when is_list(related), do: related

  defp related_for_cleanup(%struct{results: results})
       when struct in [Ash.Page.Keyset, Ash.Page.Offset],
       do: results

  defp related_for_cleanup(related), do: [related]

  defp put_back_cleaned(nil, cleaned), do: {nil, cleaned}
  defp put_back_cleaned(%Ash.NotLoaded{} = value, cleaned), do: {value, cleaned}
  defp put_back_cleaned(%Ash.ForbiddenField{} = value, cleaned), do: {value, cleaned}

  defp put_back_cleaned(related, cleaned) when is_list(related),
    do: split_cleaned(related, cleaned)

  defp put_back_cleaned(%struct{results: results} = page, cleaned)
       when struct in [Ash.Page.Keyset, Ash.Page.Offset] do
    {results, cleaned} = split_cleaned(results, cleaned)
    {%{page | results: results}, cleaned}
  end

  defp put_back_cleaned(_related, [value | cleaned]), do: {value, cleaned}

  defp split_cleaned(related, cleaned), do: Enum.split(cleaned, length(related))

  defp agg_refs(query, calculations_in_query) do
    sort_expressions =
      query.sort
      |> List.wrap()
      |> Enum.flat_map(fn
        {%Ash.Query.Calculation{} = calc, _direction} ->
          if Ash.Resource.Calculation.has_expression?(calc.module) do
            [{calc, Ash.Resource.Calculation.expression(calc.module, calc.opts, calc.context)}]
          else
            []
          end

        _ ->
          []
      end)

    sort_aggregates =
      query.sort
      |> List.wrap()
      |> Enum.flat_map(fn
        {%Ash.Query.Aggregate{} = agg, _direction} -> [agg]
        _ -> []
      end)

    (calculations_in_query ++ sort_expressions)
    |> Enum.flat_map(fn {_calc, expr} ->
      expr
      |> Ash.Filter.hydrate_refs(%{
        resource: query.resource,
        public?: false,
        first_combination: Enum.at(query.combination_of, 0),
        parent_stack: parent_stack_from_context(query.context)
      })
      |> case do
        {:ok, expr} ->
          expr
          |> Ash.Filter.used_aggregates(:*, true)
          |> Enum.map(fn %Ash.Query.Ref{
                           attribute: aggregate,
                           relationship_path: relationship_path
                         } ->
            %{
              aggregate
              | resource: query.resource,
                relationship_path: relationship_path ++ aggregate.relationship_path,
                related?: Map.get(aggregate, :related?, true)
            }
          end)

        _ ->
          []
      end
    end)
    |> Enum.concat(sort_aggregates)
    |> Enum.concat(Map.values(query.aggregates))
  end

  defp source_fields(query, lazy_for_initial_data \\ nil) do
    Enum.flat_map(query.load, fn {name, _} ->
      if lazy_for_initial_data && Ash.Resource.loaded?(lazy_for_initial_data, name, lists: :any) do
        []
      else
        case Ash.Resource.Info.relationship(query.resource, name) do
          %{manual: {module, opts}} ->
            case module.select(opts) do
              :* -> query.resource |> Ash.Resource.Info.attributes() |> Enum.map(& &1.name)
              fields -> fields
            end

          %{no_attributes?: true} ->
            []

          %{source_attribute: source_attribute} ->
            [source_attribute]
        end
      end
    end)
  end

  defp clear_async_limiter(%{context: %{private: %{async_limiter: async_limiter}}} = query)
       when is_pid(async_limiter) do
    put_in(query.context.private.async_limiter, nil)
  end

  defp clear_async_limiter(query), do: query

  def add_async_limiter(
        %{context: %{private: %{async_limiter: async_limiter}}} = query,
        _context,
        _opts
      )
      when is_pid(async_limiter) do
    {query, false}
  end

  def add_async_limiter(query, calculations_at_runtime, opts) do
    if Enum.count_until(calculations_at_runtime, 2) + Enum.count_until(query.load, 2) >= 2 &&
         !Application.get_env(:ash, :disable_async?) do
      {:ok, limiter} =
        Ash.Actions.Read.AsyncLimiter.start_link(
          opts[:max_concurrency] || System.schedulers_online() * 2
        )

      {Ash.Query.set_context(query, %{private: %{async_limiter: limiter}}), true}
    else
      {query, false}
    end
  end

  defp maybe_in_transaction(query, opts, func) do
    notify? = !Process.put(:ash_started_transaction?, true)
    queued_notifications = Process.get(:ash_notifications)

    try do
      cond do
        query.action.transaction? ->
          Ash.DataLayer.transaction(
            [query.resource | query.action.touches_resources],
            fn ->
              func.(&notify_or_store(&1, &2, notify?))
            end,
            query.timeout,
            %{
              type: :read,
              metadata: %{
                query: query,
                resource: query.resource,
                action: query.action.name
              },
              tenant: query.tenant,
              data_layer_context: query.context[:data_layer]
            },
            rollback_on_error?: false
          )
          |> case do
            {:error, :rollback} when not is_nil(query.timeout) ->
              Helpers.restore_queued_notifications(queued_notifications)

              {:error,
               Ash.Error.Invalid.Timeout.exception(
                 timeout: query.timeout,
                 name: fn -> "#{inspect(query.resource)}.#{query.action.name}" end
               )}

            {:error, {:error, error}} ->
              Helpers.restore_queued_notifications(queued_notifications)
              {:error, error}

            {:error, error} ->
              Helpers.restore_queued_notifications(queued_notifications)
              {:error, error}

            {:ok, result} ->
              result
          end

        query.timeout ->
          Ash.ProcessHelpers.task_with_timeout(
            fn ->
              func.(&notify_or_store(&1, &2, notify?))
            end,
            query.resource,
            query.timeout,
            "#{inspect(query.resource)}.#{query.action.name}",
            opts[:tracer]
          )

        true ->
          func.(&notify_or_store(&1, &2, notify?))
      end
    catch
      kind, reason ->
        if notify?, do: Helpers.restore_queued_notifications(queued_notifications)
        :erlang.raise(kind, reason, __STACKTRACE__)
    after
      if notify? do
        Process.delete(:ash_started_transaction?)
        # Anything queued during a committed transaction can be sent now that it is over
        notify_or_store(query, [], true)
      end
    end
  end

  defp notify_or_store(_query, notifications, notify?) do
    if notify? do
      notifications
      |> Enum.concat(Helpers.take_queued_notifications())
      |> Ash.Notifier.notify()
      |> Helpers.queue_notifications()
    else
      Helpers.queue_notifications(notifications)
    end
  end

  defp add_select_if_none_exists(query) do
    if query.select do
      query
    else
      Ash.Query.select(
        query,
        Ash.Resource.Info.selected_by_default_attribute_names(query.resource)
      )
    end
  end

  defp load(
         [first | _] = initial_data,
         query,
         calculations_at_runtime,
         calculations_in_query,
         missing_pkeys?,
         opts
       ) do
    must_be_reselected =
      query.select
      |> List.wrap()
      |> Kernel.--(Ash.Resource.Info.primary_key(query.resource))

    must_be_reselected =
      if opts[:reuse_values?] && !missing_pkeys? do
        must_be_reselected
        |> Enum.reject(&Ash.Resource.selected?(first, &1, forbidden_means_selected?: true))
      else
        must_be_reselected
      end

    {query, calculations_at_runtime, calculations_in_query} =
      Ash.Actions.Read.Calculations.deselect_known_forbidden_fields(
        query,
        calculations_at_runtime,
        calculations_in_query
      )

    if missing_pkeys? ||
         (Enum.empty?(must_be_reselected) && Enum.empty?(query.aggregates) &&
            Enum.empty?(calculations_in_query)) do
      {:ok, initial_data, 0, calculations_at_runtime, calculations_in_query, query}
    else
      reselect_and_load(
        initial_data,
        query,
        must_be_reselected,
        calculations_in_query,
        calculations_at_runtime,
        opts
      )
    end
  end

  defp reselect_and_load(
         initial_data,
         query,
         must_be_reselected,
         calculations_in_query,
         calculations_at_runtime,
         opts
       ) do
    primary_key = Ash.Resource.Info.primary_key(query.resource)

    if Enum.empty?(primary_key) do
      {:error,
       """
       Cannot reselect fields or perform query/runtime calculations for resources that do not have a primary key using `Ash.load`.
       You must ensure that all necessary fields are present, and use the `reuse_values?` option, and compute calculations when
       the query is run.

       Attempted to reselect #{inspect(must_be_reselected)}.

       Attempted to perform query calculations #{inspect(calculations_in_query)}.

       Attempted to perform runtime calculations #{inspect(calculations_at_runtime)}.
       """}
    else
      filter =
        case List.wrap(initial_data) do
          [] ->
            false

          records ->
            Ash.pkey_filter(records, primary_key)
        end

      with %{valid?: true} = query <-
             query
             |> Ash.Query.unset([
               :filter,
               :sort,
               :limit,
               :offset,
               :distinct,
               :select,
               :calculations
             ])
             |> Ash.Query.select([])
             |> Ash.Query.load(calculations_in_query)
             |> Ash.Query.select(must_be_reselected)
             |> Ash.DataLayer.Simple.set_data(initial_data)
             |> Ash.Query.do_filter(filter),
           {:ok, %{valid?: true} = query} <- handle_multitenancy(query),
           {:ok, data_layer_calculations} <-
             hydrate_calculations(
               query,
               calculations_in_query
             ),
           {:ok, query} <- hydrate_aggregates(query),
           {:ok, relationship_path_filters} <-
             Ash.Filter.relationship_filters(
               query.domain,
               %{query | filter: nil},
               opts[:actor],
               query.tenant,
               agg_refs(query, data_layer_calculations),
               opts[:authorize?]
             ),
           {:ok, data_layer_calculations} <-
             authorize_calculation_expressions(
               data_layer_calculations,
               query.resource,
               opts[:authorize?],
               relationship_path_filters,
               opts[:actor],
               query.tenant,
               opts[:tracer],
               query.domain,
               parent_stack_from_context(query.context),
               query.context
             ),
           {:ok, query} <-
             authorize_loaded_aggregates(
               query,
               relationship_path_filters,
               opts[:actor],
               opts[:authorize?],
               query.tenant,
               opts[:tracer]
             ),
           {:ok, data_layer_query} <- Ash.Query.data_layer_query(query),
           {:ok, data_layer_query} <-
             Ash.DataLayer.add_aggregates(
               data_layer_query,
               Map.values(query.aggregates),
               query.resource
             ),
           {:ok, data_layer_query} <-
             Ash.DataLayer.add_calculations(
               data_layer_query,
               data_layer_calculations,
               query.resource
             ),
           {{:ok, results}, query} <-
             run_query(
               query,
               data_layer_query,
               %{
                 actor: opts[:actor],
                 tenant: query.tenant,
                 authorize?: opts[:authorize?],
                 domain: query.domain
               },
               true
             ) do
        results
        |> attach_fields(initial_data, query, query, false, true)
        |> cleanup_field_auth(query)
        |> compute_expression_at_runtime_for_missing_records(query, data_layer_calculations)
        |> case do
          {:ok, result} ->
            {:ok, result, 0, calculations_at_runtime, calculations_in_query, query}

          {:error, error} ->
            {:error, error}
        end
      end
    end
  end

  defp hydrate_combinations(
         query,
         actor,
         authorize?,
         tenant,
         tracer,
         domain,
         _resource,
         opts
       ) do
    Enum.reduce_while(query.combination_of, {:ok, []}, fn combination, {:ok, acc} ->
      with {:ok, sort} <- hydrate_combination_sort(query, combination.sort),
           {:ok, sort} <-
             add_calc_context_to_sort(
               sort,
               actor,
               authorize?,
               tenant,
               tracer,
               query.resource,
               domain,
               opts
             ),
           {:ok, %{sort: sort}} <-
             hydrate_sort(
               %{query | sort: sort, distinct: [], distinct_sort: []},
               actor,
               authorize?,
               tenant,
               tracer,
               domain
             ),
           {:ok, filter} <- hydrate_combination_filter(query, combination.filter),
           {:ok, calculations} <- hydrate_combination_calculations(query, combination) do
        {:cont,
         {:ok,
          [
            %{
              combination
              | filter:
                  add_calc_context_to_filter(
                    filter,
                    actor,
                    authorize?,
                    tenant,
                    tracer,
                    domain,
                    query.resource,
                    opts
                  ),
                calculations:
                  Map.new(calculations, fn {key, val} ->
                    {key,
                     add_calc_context(
                       val,
                       actor,
                       authorize?,
                       tenant,
                       tracer,
                       domain,
                       query.resource,
                       opts
                     )}
                  end),
                sort: sort
            }
            | acc
          ]}}
      else
        {:error, error} -> {:halt, {:error, error}}
      end
    end)
    |> case do
      {:ok, combinations} -> {:ok, %{query | combination_of: Enum.reverse(combinations)}}
      {:error, error} -> {:error, error}
    end
  end

  # A combination is given its filter as an expression, which is only parsed when the data layer
  # query of the combination is built. It is parsed here as that query parses it, so that the
  # aggregates it uses are there to be authorized.
  defp hydrate_combination_filter(_query, nil), do: {:ok, nil}

  defp hydrate_combination_filter(query, filter) do
    case Ash.Query.do_filter(Ash.Query.new(query.resource), filter) do
      %{valid?: true, filter: filter} -> {:ok, filter}
      %{errors: errors} -> {:error, errors}
    end
  end

  # A combination keeps its sort as it was given, and it is only made a list of fields and
  # directions when the data layer query of the combination is built. It is made one here as
  # that query makes it, so that the aggregates it names are there to be authorized.
  defp hydrate_combination_sort(query, sort) do
    case Ash.Query.sort(Ash.Query.new(query.resource), sort) do
      %{valid?: true, sort: sort} -> {:ok, sort}
      %{errors: errors} -> {:error, errors}
    end
  end

  defp hydrate_combination_calculations(query, combination) do
    Enum.reduce_while(combination.calculations, {:ok, %{}}, fn {key, calc}, {:ok, acc} ->
      case hydrate_calculations(query, [calc]) do
        {:ok, [{calc, expression}]} ->
          {:cont,
           {:ok,
            Map.put(acc, key, %{
              calc
              | module: Ash.Resource.Calculation.Expression,
                opts: [expr: expression]
            })}}

        {:error, error} ->
          {:halt, {:error, error}}
      end
    end)
  end

  # A read orders its rows by `distinct` and `distinct_sort` as well as by `sort`.
  @sort_keys [:sort, :distinct, :distinct_sort]

  defp hydrate_sort(query, actor, authorize?, tenant, tracer, domain) do
    @sort_keys
    |> Enum.reject(&(Map.get(query, &1) in [nil, []]))
    |> Enum.reduce_while({:ok, query}, fn key, {:ok, query} ->
      query
      |> Map.get(key)
      |> Enum.map(fn {field, direction} ->
        if is_atom(field) do
          case Ash.Resource.Info.field(query.resource, field) do
            %Ash.Resource.Calculation{} = calc -> {calc, direction}
            %Ash.Resource.Aggregate{} = agg -> {agg, direction}
            _field -> {field, direction}
          end
        else
          {field, direction}
        end
      end)
      |> Enum.reduce_while({:ok, []}, fn
        {%Ash.Resource.Calculation{} = resource_calculation, direction}, {:ok, sort} ->
          with {:ok, calc} <-
                 Ash.Query.Calculation.from_resource_calculation(
                   query.resource,
                   resource_calculation,
                   source_context: query.context
                 ),
               {:ok, entry} <- hydrate_sort_calculation(query, calc, direction) do
            {:cont, {:ok, [entry | sort]}}
          else
            {:error, error} -> {:halt, {:error, error}}
          end

        {%Ash.Query.Calculation{} = calc, direction}, {:ok, sort} ->
          case hydrate_sort_calculation(query, calc, direction) do
            {:ok, entry} -> {:cont, {:ok, [entry | sort]}}
            {:error, error} -> {:halt, {:error, error}}
          end

        {%Ash.Resource.Aggregate{} = agg, direction}, {:ok, sort} ->
          case query_aggregate_from_resource_aggregate(query, agg) do
            {:ok, agg} -> {:cont, {:ok, [{agg, direction} | sort]}}
            {:error, error} -> {:halt, {:error, error}}
          end

        {other, direction}, {:ok, sort} ->
          {:cont, {:ok, [{other, direction} | sort]}}
      end)
      |> case do
        {:ok, sort} ->
          sort =
            Enum.map(sort, fn {field, direction} ->
              case field do
                %struct{} = field
                when struct in [
                       Ash.Query.Calculation,
                       Ash.Aggregate.Calculation,
                       Ash.Resource.Calculation,
                       Ash.Resource.Aggregate
                     ] ->
                  {add_calc_context(
                     field,
                     actor,
                     authorize?,
                     tenant,
                     tracer,
                     domain,
                     query.resource,
                     parent_stack: parent_stack_from_context(query.context),
                     source_context: query.context
                   ), direction}

                field ->
                  {field, direction}
              end
            end)

          {:cont, {:ok, %{query | key => Enum.reverse(sort)}}}

        {:error, error} ->
          {:halt, {:error, error}}
      end
    end)
  end

  defp hydrate_sort_calculation(query, calc, direction) do
    with {:ok, [{calc, expression}]} <- hydrate_calculations(query, [calc]),
         :ok <- validate_stable_sort(query, calc, expression) do
      {:ok,
       {%{calc | module: Ash.Resource.Calculation.Expression, opts: [expr: expression]},
        direction}}
    end
  end

  # Unlike `sortable?`, this applies to every sort, because the data layer
  # cannot sort on values with unstable storage.
  defp validate_stable_sort(query, calc, expression) do
    case Ash.Filter.unstable_storage_refs(expression) do
      [] ->
        :ok

      [ref | _] ->
        {:error,
         Ash.Error.Query.UnsortableField.exception(
           field: calc.calc_name || ref.attribute.name,
           resource: query.resource,
           reason: :unstable_storage
         )}
    end
  end

  # A sort given as input can't refer to a field or relationship that can't be
  # sorted on, even through a calculation. The fields it names were checked when
  # it was given, and here the calculations it names are checked for what they
  # refer to. This runs before authorization, so the conditions that read and
  # field policies add to the sort don't count. Sorts that aren't input are
  # written by the developer, and are trusted.
  defp validate_sort_input(%{sort_input_indices: []}, _opts), do: :ok

  defp validate_sort_input(query, opts) do
    query.sort
    |> Enum.with_index()
    |> Enum.reduce_while(:ok, fn {{field, _direction}, index}, :ok ->
      with true <- index in query.sort_input_indices,
           {:ok, calc} <- sort_input_calculation(query, field),
           :ok <- validate_sort_input_calculation(query, calc, opts) do
        {:cont, :ok}
      else
        {:error, error} -> {:halt, {:error, error}}
        _ -> {:cont, :ok}
      end
    end)
  end

  defp sort_input_calculation(_query, %Ash.Query.Calculation{} = calc), do: {:ok, calc}

  defp sort_input_calculation(query, field) when is_atom(field) do
    case Ash.Resource.Info.field(query.resource, field) do
      %Ash.Resource.Calculation{} = calc ->
        Ash.Query.Calculation.from_resource_calculation(query.resource, calc,
          source_context: query.context
        )

      _ ->
        :none
    end
  end

  defp sort_input_calculation(_query, _field), do: :none

  defp validate_sort_input_calculation(query, calc, opts) do
    calc =
      add_calc_context(
        %{calc | authorize?: false},
        opts[:actor],
        false,
        query.tenant,
        opts[:tracer],
        query.domain,
        query.resource,
        source_context: query.context
      )

    with {:ok, [{_calc, expression}]} <- hydrate_calculations(query, [calc]) do
      Ash.Sort.validate_expression_refs(query.resource, expression, calculation: calc.calc_name)
    end
  end

  defp hydrate_aggregates(query) do
    Enum.reduce_while(query.aggregates, {:ok, %{}}, fn {key, aggregate}, {:ok, aggregates} ->
      aggregate = %{
        aggregate
        | query: %{
            aggregate.query
            | filter:
                Ash.Expr.fill_template(
                  aggregate.query.filter,
                  actor: query.context[:private][:actor],
                  tenant: query.to_tenant,
                  args: %{},
                  context: query.context
                )
          }
      }

      case hydrate_sort(
             aggregate.query,
             query.context[:private][:actor],
             query.context[:private][:authorize?],
             query.tenant,
             query.context[:private][:tracer],
             query.domain
           ) do
        {:ok, agg_query} ->
          aggregate = %{aggregate | query: agg_query}

          case aggregate.field do
            %Ash.Query.Calculation{} = calculation ->
              if Ash.Resource.Calculation.has_expression?(calculation.module) and
                   Ash.DataLayer.data_layer_can?(query.resource, :expression_calculation) do
                expression =
                  Ash.Resource.Calculation.expression(
                    calculation.module,
                    calculation.opts,
                    calculation.context
                  )

                expression =
                  Ash.Expr.fill_template(
                    expression,
                    actor: query.context[:private][:actor],
                    tenant: query.to_tenant,
                    args: calculation.context.arguments,
                    context: query.context
                  )

                # The aggregate query targets the related resource, or the
                # destination resource of an unrelated aggregate.
                case Ash.Filter.hydrate_refs(expression, %{
                       resource: aggregate.query.resource,
                       public?: false,
                       parent_stack: parent_stack_from_context(query.context)
                     }) do
                  {:ok, expression} ->
                    {calculation, expression} =
                      RelatedAuthorization.authorize_calculation(
                        calculation,
                        expression,
                        aggregate.query.resource,
                        parent_stack: parent_stack_from_context(query.context),
                        domain: query.domain
                      )

                    new_field = %{
                      calculation
                      | module: Ash.Resource.Calculation.Expression,
                        opts: [expr: expression]
                    }

                    {:cont, {:ok, Map.put(aggregates, key, %{aggregate | field: new_field})}}

                  {:error, error} ->
                    {:halt, {:error, error}}
                end
              else
                {:cont, {:ok, Map.put(aggregates, key, aggregate)}}
              end

            _other ->
              {:cont, {:ok, Map.put(aggregates, key, aggregate)}}
          end

        {:error, error} ->
          {:halt, {:error, error}}
      end
    end)
    |> case do
      {:ok, aggregates} ->
        {:ok, %{query | aggregates: aggregates}}

      {:error, error} ->
        {:error, error}
    end
  end

  # Records the reselect didn't return (unpersisted, deleted, filtered out) have no row to run
  # data layer calculations against, so their expressions are evaluated in memory instead, and
  # anything that can't be evaluated in memory (fragments, aggregates, related refs) is `nil`.
  # 4.0: find a better way to handle this, like leaving these calculations not loaded or
  # erroring, instead of guessing from whatever the record happens to carry.
  defp compute_expression_at_runtime_for_missing_records(data, query, data_layer_calculations) do
    if Enum.any?(data, & &1.__metadata__[:private][:missing_from_data_layer]) do
      {require_calculating, rest} =
        data
        |> Stream.with_index()
        |> Stream.map(fn {record, index} ->
          Ash.Resource.put_metadata(record, :private, %{result_index: index})
        end)
        |> Enum.split_with(& &1.__metadata__[:private][:missing_from_data_layer])

      calculations =
        Enum.map(data_layer_calculations, fn {calc, expression} ->
          %{calc | module: Ash.Resource.Calculation.Expression, opts: [expr: expression]}
        end)

      require_calculating
      |> recalculate(query, calculations)
      |> case do
        {:ok, result} ->
          {:ok,
           result
           |> Enum.concat(rest)
           |> Enum.sort_by(& &1.__metadata__[:private][:result_index])}

        {:error, error} ->
          {:error, error}
      end
    else
      {:ok, data}
    end
  end

  defp recalculate(require_calculating, query, data_layer_calculations) do
    Ash.Actions.Read.Calculations.run(require_calculating, query, data_layer_calculations, [])
  end

  defp authorize_query(query, opts) do
    if opts[:authorize?] && !Enum.empty?(Ash.Resource.Info.authorizers(query.resource)) do
      case Ash.can(query, opts[:actor],
             return_forbidden_error?: true,
             maybe_is: false,
             pre_flight?: false,
             filter_with: opts[:authorize_with] || :filter,
             run_queries?: false,
             alter_source?: true
           ) do
        {:ok, true} ->
          {:ok, query}

        {:ok, true, query} ->
          {:ok, query}

        {:ok, false, error} ->
          {:error, error}

        {:error, error} ->
          {:error, error}
      end
    else
      {:ok, query}
    end
  end

  defp unload_loaded_calculations_and_aggregates(query, initial_data) do
    query =
      query
      |> Map.update!(:calculations, fn calculations ->
        loaded_keys =
          calculations
          |> Enum.filter(fn
            {{:__calc_dep__, _}, _} ->
              false

            {_key, calc} ->
              Ash.Resource.loaded?(initial_data, calc)
          end)
          |> Enum.map(&elem(&1, 0))

        Map.drop(calculations, loaded_keys)
      end)
      |> Map.update!(:aggregates, fn aggregates ->
        loaded_keys =
          aggregates
          |> Enum.filter(fn {_key, calc} ->
            Ash.Resource.loaded?(initial_data, calc)
          end)
          |> Enum.map(&elem(&1, 0))

        Map.drop(aggregates, loaded_keys)
      end)

    query
    |> Map.update!(:load_through, fn load_through ->
      Map.update(load_through, :calculation, %{}, fn calculations ->
        Map.take(calculations, Map.keys(query.calculations))
      end)
    end)
  end

  defp load_through_attributes(
         results,
         query,
         domain,
         actor,
         tracer,
         authorize?,
         attrs? \\ true
       ) do
    query.resource
    |> Ash.Resource.Info.attributes()
    |> Enum.filter(fn %{name: name, type: type, constraints: constraints} ->
      Ash.Type.can_load?(type, constraints) && (is_nil(query.select) || name in query.select)
    end)
    |> Enum.map(& &1.name)
    |> Enum.reduce(query.load_through, fn name, load_through ->
      Map.update(load_through, :attribute, %{name => []}, &Map.put_new(&1, name, []))
    end)
    |> then(fn load_through ->
      # Ensure every loadable calculation in the query is included in
      # load_through, even when no nested load was requested. This lets
      # `Ash.Type.load` run on calc values whose type defines its own
      # load logic — e.g. a calc returning `:struct` with `instance_of:`
      # a resource will get that resource's field policies applied even
      # without an explicit sub-load.
      Enum.reduce(query.calculations, load_through, fn {name, calc}, load_through ->
        {inner_type, inner_constraints} =
          case calc.type do
            {:array, type} -> {type, calc.constraints[:items] || []}
            type -> {type, calc.constraints || []}
          end

        if inner_type && Ash.Type.can_load?(inner_type, inner_constraints) do
          Map.update(load_through, :calculation, %{name => []}, &Map.put_new(&1, name, []))
        else
          load_through
        end
      end)
    end)
    |> Enum.reduce_while({:ok, results}, fn
      {kind, load_through}, {:ok, results} when kind in [:calculation, :aggregate] ->
        # Calculations and aggregates both store their value either in a
        # named field (when `load` is set) or in the record's `calculations`
        # or `aggregates` map, so they are loaded through the same way.
        {fields, record_key} =
          case kind do
            :calculation -> {query.calculations, :calculations}
            :aggregate -> {query.aggregates, :aggregates}
          end

        load_through
        |> Map.take(Map.keys(fields))
        |> Enum.reduce_while({:ok, results}, fn {name, load_statement}, {:ok, results} ->
          field = Map.get(fields, name)

          values =
            case field.load do
              nil ->
                Enum.map(results, &Map.get(Map.get(&1, record_key), field.name))

              load ->
                Enum.map(results, &Map.get(&1, load))
            end

          case field.type do
            {:array, type} ->
              Enum.reduce_while(values, {:ok, []}, fn list, {:ok, acc} ->
                case Ash.Type.load(
                       type,
                       list,
                       load_statement,
                       field.constraints[:items] || [],
                       %{
                         domain: domain,
                         actor: actor,
                         tenant: query.tenant,
                         tracer: tracer,
                         authorize?: authorize?,
                         shared: query.context[:shared] || %{}
                       }
                     ) do
                  {:ok, new_values} ->
                    {:cont, {:ok, [new_values | acc]}}

                  {:error, error} ->
                    {:halt, {:error, error}}
                end
              end)
              |> case do
                {:ok, list} ->
                  case field.load do
                    nil ->
                      {:cont,
                       {:ok,
                        Enum.zip_with(results, Enum.reverse(list), fn record, value ->
                          Map.update!(record, record_key, fn existing ->
                            Map.put(existing, field.name, value)
                          end)
                        end)}}

                    load ->
                      {:cont,
                       {:ok,
                        Enum.zip_with(results, Enum.reverse(list), fn record, value ->
                          Map.put(record, load, value)
                        end)}}
                  end

                {:error, error} ->
                  {:halt, {:error, error}}
              end

            _ ->
              case Ash.Type.load(
                     field.type,
                     values,
                     load_statement,
                     field.constraints,
                     %{
                       domain: domain,
                       actor: actor,
                       tenant: query.tenant,
                       tracer: tracer,
                       authorize?: authorize?,
                       shared: query.context[:shared] || %{}
                     }
                   ) do
                {:ok, new_values} ->
                  case field.load do
                    nil ->
                      {:cont,
                       {:ok,
                        Enum.zip_with(results, new_values, fn record, value ->
                          Map.update!(record, record_key, fn existing ->
                            Map.put(existing, field.name, value)
                          end)
                        end)}}

                    load ->
                      {:cont,
                       {:ok,
                        Enum.zip_with(results, new_values, fn record, value ->
                          Map.put(record, load, value)
                        end)}}
                  end

                {:error, error} ->
                  {:halt, {:error, error}}
              end
          end
        end)
        |> case do
          {:ok, results} ->
            {:cont, {:ok, results}}

          {:error, error} ->
            {:halt, {:error, error}}
        end

      {:attribute, load_through}, {:ok, results} when attrs? ->
        load_through
        |> Enum.reject(fn {_, v} -> is_nil(v) end)
        |> Enum.reduce_while({:ok, results}, fn {name, load_statement}, {:ok, results} ->
          load_statement =
            if is_map(load_statement) and not is_struct(load_statement) do
              Map.to_list(load_statement)
            else
              load_statement
            end

          attribute = Ash.Resource.Info.attribute(query.resource, name)

          values = Enum.map(results, &Map.get(&1, attribute.name))

          case attribute.type do
            {:array, type} ->
              Enum.reduce_while(values, {:ok, []}, fn list, {:ok, acc} ->
                case Ash.Type.load(
                       type,
                       list,
                       load_statement,
                       attribute.constraints[:items] || [],
                       %{
                         domain: domain,
                         actor: actor,
                         tenant: query.tenant,
                         tracer: tracer,
                         authorize?: authorize?,
                         shared: query.context[:shared] || %{}
                       }
                     ) do
                  {:ok, new_values} ->
                    {:cont, {:ok, [new_values | acc]}}

                  {:error, error} ->
                    {:halt, {:error, error}}
                end
              end)
              |> case do
                {:ok, list} ->
                  {:cont,
                   {:ok,
                    Enum.zip_with(results, Enum.reverse(list), fn record, value ->
                      Map.put(record, attribute.name, value)
                    end)}}

                {:error, error} ->
                  {:halt, {:error, error}}
              end

            _ ->
              case Ash.Type.load(
                     attribute.type,
                     values,
                     load_statement,
                     attribute.constraints,
                     %{
                       domain: domain,
                       actor: actor,
                       tenant: query.tenant,
                       tracer: tracer,
                       authorize?: authorize?,
                       shared: query.context[:shared] || %{}
                     }
                   ) do
                {:ok, new_values} ->
                  {:cont,
                   {:ok,
                    Enum.zip_with(results, new_values, fn record, value ->
                      Map.put(record, attribute.name, value)
                    end)}}

                {:error, error} ->
                  {:halt, {:error, error}}
              end
          end
        end)
        |> case do
          {:ok, results} ->
            {:cont, {:ok, results}}

          {:error, error} ->
            {:halt, {:error, error}}
        end

      _, {:ok, results} ->
        {:cont, {:ok, results}}
    end)
  end

  @doc false
  def add_calc_context_to_filter(
        filter,
        actor,
        authorize?,
        tenant,
        tracer,
        domain \\ nil,
        resource \\ nil,
        opts \\ []
      ) do
    # backward compatibility fix
    # really need to stop these from being called elsewhere
    {domain, resource, opts} =
      if is_list(domain) and resource == nil and opts == [] do
        case filter do
          %Ash.Filter{resource: resource} ->
            {nil, resource, opts}

          _ ->
            {nil, nil, []}
        end
      else
        {domain, resource, opts}
      end

    {filter, _cache} =
      add_calc_context_to_filter_cached(
        filter,
        actor,
        authorize?,
        tenant,
        tracer,
        domain,
        resource,
        opts,
        %{}
      )

    filter
  end

  @doc false
  def add_calc_context_to_filter_cached(
        filter,
        actor,
        authorize?,
        tenant,
        tracer,
        domain,
        resource,
        opts,
        cache
      ) do
    Ash.Filter.map_reduce(filter, cache, fn
      # Anchor relative-time expressions to the query's `as_of` (temporal reads).
      # `as_of` rides in `opts[:as_of]` (optional — `nil` leaves wall-clock behavior),
      # threaded by `add_calc_context_to_query` and by data layers at their call sites.
      %{__struct__: module} = relative_time, cache
      when module in [
             Ash.Query.Function.Now,
             Ash.Query.Function.Today,
             Ash.Query.Function.Ago,
             Ash.Query.Function.FromNow
           ] ->
        {Ash.Temporal.anchor_relative_time(relative_time, opts[:as_of]), cache}

      %Ash.Query.Parent{} = parent, cache ->
        if List.wrap(opts[:parent_stack]) != [] do
          {expr, cache} =
            add_calc_context_to_filter_cached(
              parent.expr,
              actor,
              authorize?,
              tenant,
              tracer,
              domain,
              hd(opts[:parent_stack]),
              Keyword.update!(opts, :parent_stack, &tl/1),
              cache
            )

          {%{parent | expr: expr}, cache}
        else
          {parent, cache}
        end

      %Ash.Query.Exists{} = exists, cache ->
        if resource do
          exists_resource =
            if exists.related? do
              Ash.Resource.Info.related(resource, exists.at_path ++ exists.path)
            else
              exists.resource
            end

          {expr, cache} =
            add_calc_context_to_filter_cached(
              exists.expr,
              actor,
              authorize?,
              tenant,
              tracer,
              domain,
              exists_resource,
              Keyword.update(opts, :parent_stack, [resource], &[resource | &1]),
              cache
            )

          {%{exists | expr: expr}, cache}
        else
          {exists, cache}
        end

      %Ash.Query.Ref{attribute: %Ash.Resource.Calculation{}} = ref, _cache ->
        raise Ash.Error.Framework.AssumptionFailed,
          message: "unhandled calculation in filter statement #{inspect(ref)}"

      %Ash.Query.Ref{attribute: %Ash.Resource.Aggregate{}} = ref, _cache ->
        raise Ash.Error.Framework.AssumptionFailed,
          message: "unhandled calculation in filter statement #{inspect(ref)}"

      %Ash.Query.Ref{
        attribute: %Ash.Query.Calculation{} = calc,
        relationship_path: relationship_path
      } = ref,
      cache ->
        calc = add_calc_context(calc, actor, authorize?, tenant, tracer, domain, resource, opts)

        if Keyword.get(opts, :expand?, false) &&
             Ash.Resource.Calculation.has_expression?(calc.module) do
          key = {ref.resource, calc, actor, authorize?, tenant, tracer, domain, opts}

          {expanded_calc, cache} =
            fetch_or_put_expansion(cache, {ref.resource, calc.name}, key, fn cache ->
              expand_calculation_ref(
                calc,
                ref,
                actor,
                authorize?,
                tenant,
                tracer,
                domain,
                opts,
                cache
              )
            end)

          # Return a Ref at the relationship path with the expanded calculation
          {%{ref | attribute: expanded_calc, relationship_path: relationship_path}, cache}
        else
          {%{ref | attribute: calc}, cache}
        end

      %Ash.Query.Ref{attribute: %Ash.Query.Aggregate{} = agg} = ref, cache ->
        {%{
           ref
           | attribute:
               add_calc_context(
                 agg,
                 actor,
                 authorize?,
                 tenant,
                 tracer,
                 domain,
                 ref.resource,
                 opts
               )
         }, cache}

      other, cache ->
        {other, cache}
    end)
  end

  defp expand_calculation_ref(calc, ref, actor, authorize?, tenant, tracer, domain, opts, cache) do
    expr =
      case Ash.Resource.Calculation.expression(calc.module, calc.opts, calc.context) do
        %Ash.Query.Function.Type{} = expr ->
          expr

        %Ash.Query.Call{name: :type} = expr ->
          expr

        expr ->
          if calc.type do
            {:ok, expr} =
              Ash.Query.Function.Type.new([expr, calc.type, calc.constraints])

            expr
          else
            expr
          end
      end

    {:ok, expr} =
      Ash.Filter.hydrate_refs(
        expr,
        %{
          resource: ref.resource,
          parent_stack: opts[:parent_stack] || [],
          public?: false
        }
      )

    expr =
      Ash.Expr.fill_template(
        expr,
        actor: actor,
        tenant: tenant,
        args: calc.context.arguments,
        context: opts[:source_context] || %{}
      )

    {calc, expr} =
      RelatedAuthorization.authorize_calculation(calc, expr, ref.resource,
        parent_stack: opts[:parent_stack],
        domain: domain
      )

    {expr, cache} =
      add_calc_context_to_filter_cached(
        expr,
        actor,
        authorize?,
        tenant,
        tracer,
        domain,
        ref.resource,
        opts,
        cache
      )

    expanded_calc = %Ash.Query.Calculation{
      name: calc.name,
      calc_name: calc.calc_name,
      module: Ash.Resource.Calculation.Expression,
      opts: [expr: expr],
      type: calc.type,
      constraints: calc.constraints,
      filterable?: calc.filterable?,
      sortable?: calc.sortable?,
      sensitive?: calc.sensitive?,
      authorize?: calc.authorize?,
      allow_nil?: calc.allow_nil?,
      load: calc.load,
      select: calc.select,
      context: calc.context
    }

    {expanded_calc, cache}
  end

  defp fetch_or_put_expansion(cache, bucket, key, fun) do
    entries = Map.get(cache, bucket, [])

    case Enum.find(entries, fn {entry_key, _} -> entry_key === key end) do
      {_, value} ->
        {value, cache}

      nil ->
        {value, cache} = fun.(cache)
        {value, Map.update(cache, bucket, [{key, value}], &[{key, value} | &1])}
    end
  end

  defp add_calc_context_to_sort(empty, _, _, _, _, _, _, _opts) when empty in [[], nil],
    do: {:ok, empty}

  defp add_calc_context_to_sort(sort, actor, authorize?, tenant, tracer, resource, domain, opts) do
    sort
    |> Enum.reduce_while({:ok, []}, fn
      {%struct{} = calc, order}, {:ok, acc}
      when struct in [
             Ash.Query.Calculation,
             Ash.Aggregate.Calculation,
             Ash.Resource.Calculation,
             Ash.Resource.Aggregate
           ] ->
        calc = add_calc_context(calc, actor, authorize?, tenant, tracer, domain, resource, opts)

        if should_expand_expression?(struct, calc, opts) do
          case expand_expression(
                 calc,
                 resource,
                 domain,
                 opts[:parent_stack],
                 opts[:first_combination]
               ) do
            {:ok, calc, expr} ->
              args =
                case calc do
                  %Ash.Query.Calculation{context: %{arguments: arguments}} -> arguments
                  _ -> %{}
                end

              expr =
                Ash.Expr.fill_template(
                  expr,
                  actor: actor,
                  tenant: tenant,
                  args: args,
                  context: opts[:source_context]
                )

              expr =
                add_calc_context_to_filter(
                  expr,
                  actor,
                  authorize?,
                  tenant,
                  tracer,
                  domain,
                  resource,
                  opts
                )

              module = Ash.Resource.Calculation.Expression
              calc = %{calc | module: module, opts: [expr: expr]}
              {:cont, {:ok, [{calc, order} | acc]}}

            error ->
              {:halt, error}
          end
        else
          {:cont, {:ok, [{calc, order} | acc]}}
        end

      {calc, order}, {:ok, acc} ->
        {:cont, {:ok, [{calc, order} | acc]}}
    end)
    |> then(fn
      {:ok, sort} -> {:ok, Enum.reverse(sort)}
      result -> result
    end)
  end

  defp should_expand_expression?(struct, calc, opts) do
    struct == Ash.Query.Calculation &&
      Keyword.get(opts, :expand?, true) &&
      Ash.Resource.Calculation.has_expression?(calc.module)
  end

  defp expand_expression(calc, resource, domain, parent_stack, first_combination) do
    Ash.Resource.Calculation.expression(calc.module, calc.opts, calc.context)
    |> case do
      %Ash.Query.Function.Type{} = expr ->
        expr

      %Ash.Query.Call{name: :type} = expr ->
        expr

      expr ->
        if calc.type do
          {:ok, expr} =
            Ash.Query.Function.Type.new([expr, calc.type, calc.constraints])

          expr
        else
          expr
        end
    end
    |> Ash.Filter.hydrate_refs(%{
      resource: resource,
      public?: false,
      parent_stack: parent_stack,
      first_combination: first_combination
    })
    |> case do
      {:ok, expr} ->
        {calc, expr} =
          RelatedAuthorization.authorize_calculation(calc, expr, resource,
            parent_stack: parent_stack,
            domain: domain
          )

        {:ok, calc, expr}

      {:error, error} ->
        {:error, error}
    end
  end

  @doc false
  def handle_multitenancy(query), do: handle_multitenancy(query, nil)

  # `source_query` is the query that is being read, when `query` is one handled on the way to
  # it, such as an aggregate's. What that query uses is handled for the read, so the read's
  # `:bypass_all` covers it. It is `nil` when `query` is the query being read.
  defp handle_multitenancy(query, source_query) do
    action_multitenancy =
      get_shared_multitenancy(query) || get_action(query.resource, query.action).multitenancy

    case action_multitenancy do
      :enforce ->
        query = handle_attribute_multitenancy(query)

        with :ok <- validate_multitenancy(query) do
          {:ok, query}
        end

      :allow_global ->
        {:ok, handle_attribute_multitenancy(query)}

      :bypass ->
        {:ok, query}

      :bypass_all ->
        query = Ash.Query.set_context(query, %{shared: %{multitenancy: :bypass_all}})

        {:ok, query}
    end
    |> case do
      {:ok, query} -> handle_aggregate_multitenancy(query, source_query || query)
      other -> other
    end
  end

  defp handle_attribute_multitenancy(query) do
    if query.tenant && Ash.Resource.Info.multitenancy_strategy(query.resource) == :attribute do
      multitenancy_attribute = Ash.Resource.Info.multitenancy_attribute(query.resource)

      if multitenancy_attribute do
        {m, f, a} = Ash.Resource.Info.multitenancy_parse_attribute(query.resource)
        attribute_value = apply(m, f, [query.to_tenant | a])
        Ash.Query.filter(query, ^ref(multitenancy_attribute) == ^attribute_value)
      else
        query
      end
    else
      query
    end
  end

  defp get_action(resource, action) do
    cond do
      action && is_atom(action) ->
        Ash.Resource.Info.action(resource, action)

      action ->
        action

      true ->
        Ash.Resource.Info.primary_action!(resource, :read)
    end
  end

  defp sanitize_opts(opts, query) do
    Keyword.merge(opts, Map.get(query.context, :override_domain_params) || [])
  end

  @doc false
  def for_read(query, action, initial_data, args \\ %{}, opts) do
    if query.__validated_for_action__ == action.name do
      query
    else
      previous = Map.take(query, [:load, :aggregates, :calculations, :load_through])

      query
      |> Ash.Query.for_read(action.name, args, opts)
      |> restore_loads(previous, initial_data)
    end
  end

  # `keep_read_action_loads_when_loading?` is a compile-time constant, so we
  # dispatch on it at compile time to avoid an always-true/always-false condition.
  if Ash.Actions.Helpers.keep_read_action_loads_when_loading?() do
    defp restore_loads(query, previous, _initial_data), do: merge_loads(query, query, previous)
  else
    defp restore_loads(query, previous, initial_data) do
      cond do
        initial_data -> Map.merge(query, previous)
        query.context[:loading_relationships?] -> merge_loads(query, previous, query)
        true -> merge_loads(query, query, previous)
      end
    end
  end

  defp merge_loads(query, base, overrides) do
    %{
      query
      | load: Keyword.merge(base.load, overrides.load),
        aggregates: Map.merge(base.aggregates, overrides.aggregates),
        calculations: Map.merge(base.calculations, overrides.calculations),
        load_through: %{
          calculation:
            Map.merge(
              base.load_through[:calculation] || %{},
              overrides.load_through[:calculation] || %{}
            ),
          attribute:
            Map.merge(
              base.load_through[:attribute] || %{},
              overrides.load_through[:attribute] || %{}
            ),
          aggregate:
            Map.merge(
              base.load_through[:aggregate] || %{},
              overrides.load_through[:aggregate] || %{}
            )
        }
    }
  end

  defp validate_multitenancy(query) do
    if is_nil(Ash.Resource.Info.multitenancy_strategy(query.resource)) ||
         Ash.Resource.Info.multitenancy_global?(query.resource) || query.tenant do
      :ok
    else
      {:error, Ash.Error.Invalid.TenantRequired.exception(resource: query.resource)}
    end
  end

  defp handle_aggregate_multitenancy(query, source_query) do
    query.aggregates
    |> Enum.reduce_while({:ok, %{}}, fn {key, aggregate}, {:ok, acc} ->
      case aggregate_query_for_tenant(aggregate, query.tenant, source_query) do
        {:ok, q} -> {:cont, {:ok, Map.put(acc, key, %{aggregate | query: q})}}
        {:error, error} -> {:halt, {:error, Ash.Error.set_path(error, aggregate.name)}}
      end
    end)
    |> case do
      {:ok, aggregates} ->
        calculations =
          Map.new(query.calculations, fn {key, calculation} ->
            {key, apply_calculation_tenant(calculation)}
          end)

        with :ok <- require_referenced_aggregate_tenants(query, source_query) do
          {:ok, %{query | aggregates: aggregates, calculations: calculations}}
        end

      {:error, error} ->
        {:error, error}
    end
  end

  # The query of an aggregate once its tenant is applied and required. Every aggregate needs the
  # tenant of what it reads, however the query reaches it: loaded, filtered or sorted on, or as
  # another aggregate's field.
  defp aggregate_query_for_tenant(aggregate, tenant, source_query) do
    aggregate_query = apply_aggregate_tenant(aggregate.query, tenant, aggregate.multitenancy)

    with :ok <- validate_aggregate_multitenancy(aggregate),
         {:ok, %{valid?: true} = aggregate_query} <-
           handle_multitenancy(aggregate_query, source_query),
         :ok <- require_field_tenant(aggregate, aggregate_query, source_query) do
      {:ok, aggregate_query}
    else
      {:ok, %Ash.Query{errors: errors}} -> {:error, errors}
      {:error, error} -> {:error, error}
    end
  end

  # The aggregates that `query` filters or sorts on, and those in its calculations, are not among
  # its loaded aggregates.
  defp require_referenced_aggregate_tenants(query, source_query) do
    if bypass_all?([source_query, query]) do
      :ok
    else
      query
      |> referenced_aggregates(source_query)
      |> require_aggregate_tenants(query.tenant, source_query)
    end
  end

  defp require_aggregate_tenants(aggregates, tenant, source_query) do
    Enum.reduce_while(aggregates, :ok, fn
      {path, {:ok, aggregate}}, :ok ->
        case aggregate_query_for_tenant(aggregate, tenant, source_query) do
          {:ok, _} -> {:cont, :ok}
          {:error, error} -> {:halt, {:error, Ash.Error.set_path(error, path)}}
        end

      {_path, {:error, error}}, :ok ->
        {:halt, {:error, error}}
    end)
  end

  defp referenced_aggregates(query, source_query) do
    in_filter =
      if query.filter do
        for aggregate <- Ash.Filter.used_aggregates(query.filter, :*) do
          {[aggregate.name], {:ok, aggregate}}
        end
      else
        []
      end

    in_sort =
      @sort_keys
      |> Enum.flat_map(&List.wrap(Map.get(query, &1)))
      |> Enum.flat_map(fn {field, _direction} -> field_aggregates(query, field, source_query) end)

    in_calculations =
      query.calculations
      |> Map.values()
      |> Enum.flat_map(&field_aggregates(query, &1, source_query))

    in_combinations =
      Enum.flat_map(
        query.combination_of,
        &referenced_aggregates(combination_query(query, &1), source_query)
      )

    in_filter ++ in_sort ++ in_calculations ++ in_combinations
  end

  # A combination as the query that it is: the query's resource with the combination's filter,
  # sort and calculations. A filter that cannot be parsed, or a sort on a field that does not
  # exist, is an error of the read, which is returned when the combinations are hydrated.
  defp combination_query(query, combination) do
    filter =
      case hydrate_combination_filter(query, combination.filter) do
        {:ok, filter} -> filter
        {:error, _error} -> nil
      end

    sort =
      case hydrate_combination_sort(query, combination.sort) do
        {:ok, sort} -> sort
        {:error, _error} -> []
      end

    %{
      query
      | filter: filter,
        sort: sort,
        distinct: [],
        distinct_sort: [],
        calculations: combination.calculations,
        combination_of: []
    }
  end

  @doc false
  # An aggregate requested from `Ash.aggregate/3` is not one of its query's aggregates, so
  # `handle_multitenancy/1` does not see it. Its query has no action, so only the aggregates it
  # uses are checked: the query it is requested on has had its tenant required already.
  def require_requested_aggregate_tenants(aggregate, query) do
    aggregate_query =
      apply_aggregate_tenant(aggregate.query, query.tenant, aggregate.multitenancy)

    with :ok <- require_field_tenant(aggregate, aggregate_query, query),
         :ok <- require_referenced_aggregate_tenants(aggregate_query, query) do
      :ok
    else
      {:error, error} -> {:error, Ash.Error.set_path(error, aggregate.name)}
    end
  end

  # An aggregate whose field is an aggregate reads that aggregate's resource too, so it needs
  # that resource's tenant, as loading the field aggregate does. So does one whose field is a
  # calculation that uses an aggregate. The field is followed from aggregate to aggregate, each
  # with the tenant of the aggregate it is the field of. Nothing is required when the read or
  # the aggregate bypasses multitenancy for what it reads.
  defp require_field_tenant(aggregate, aggregate_query, source_query) do
    if bypass_all?([source_query, aggregate_query]) do
      :ok
    else
      aggregate_query
      |> field_aggregates(aggregate.field, source_query)
      |> Enum.map(fn {_path, field} -> {[], field} end)
      |> require_aggregate_tenants(aggregate_query.tenant, source_query)
    end
  end

  # Whether one of `queries` bypasses multitenancy for everything that it reads.
  defp bypass_all?(queries) do
    Enum.any?(queries, &(get_shared_multitenancy(&1) == :bypass_all))
  end

  # The aggregates that a field of `query`'s resource uses, each with the path to it from the
  # query: the field itself if it is an aggregate, and the aggregates in its expression if it is
  # a calculation, including those in the calculations that it uses.
  defp field_aggregates(_query, %Ash.Query.Aggregate{} = field, _source_query) do
    [{[field.name], {:ok, field}}]
  end

  defp field_aggregates(query, %Ash.Query.Calculation{} = calculation, source_query) do
    # A calculation that is sorted on is renamed, and keeps the name it has on the resource.
    name = calculation.calc_name || calculation.name

    query
    |> expand_calculation(calculation, source_query)
    |> Ash.Filter.used_aggregates(:*)
    |> Enum.map(&{[name, &1.name], {:ok, &1}})
  end

  defp field_aggregates(query, name, source_query) when is_atom(name) and not is_nil(name) do
    case Ash.Resource.Info.field(query.resource, name) do
      %Ash.Resource.Aggregate{} = resource_aggregate ->
        # This query is only built to see which tenant it needs, and is never run. It is given
        # the actor of the query being read, which the preparations of its read action may
        # need. A domain that requires an actor needs the option to be there, whatever is in it.
        private = source_query.context[:private] || %{}

        aggregate =
          resource_aggregate_to_query_aggregate(query.resource, resource_aggregate,
            actor: private[:actor],
            tenant: query.tenant,
            authorize?: false,
            internal?: true
          )

        [{[name], aggregate}]

      %Ash.Resource.Calculation{} ->
        case Ash.Query.Calculation.from_resource_calculation(query.resource, name) do
          {:ok, calculation} -> field_aggregates(query, calculation, source_query)
          {:error, error} -> [{[name], {:error, error}}]
        end

      _ ->
        []
    end
  end

  defp field_aggregates(_query, _field, _source_query), do: []

  # A calculation builds its expression from its context, which a read gives it after it has
  # required the tenants. So it is given here, with the actor of the query being read, to the
  # calculation and to the calculations that its expression uses. Nothing is authorized: the
  # expression is only built to see which aggregates it uses.
  defp expand_calculation(query, calculation, source_query) do
    private = source_query.context[:private] || %{}

    add_calc_context_to_filter(
      %Ash.Query.Ref{attribute: calculation, relationship_path: [], resource: query.resource},
      private[:actor],
      false,
      query.tenant,
      private[:tracer],
      query.domain || source_query.domain,
      query.resource,
      expand?: true,
      internal?: true,
      parent_stack: parent_stack_from_context(query.context),
      source_context: query.context
    )
  end

  defp apply_aggregate_tenant(aggregate_query, fallback_tenant, :bypass) do
    aggregate_query
    |> Ash.Query.set_tenant(aggregate_query.tenant || fallback_tenant)
    |> Ash.Query.set_context(%{shared: %{private: %{multitenancy: :bypass_all}}})
  end

  defp apply_aggregate_tenant(aggregate_query, fallback_tenant, _multitenancy) do
    Ash.Query.set_tenant(aggregate_query, aggregate_query.tenant || fallback_tenant)
  end

  defp validate_aggregate_multitenancy(aggregate) do
    if aggregate.multitenancy == :bypass do
      with :ok <- validate_context_multitenancy_strategy(aggregate.resource, nil, aggregate.name) do
        Enum.reduce_while(aggregate.relationship_path, {:ok, aggregate.resource}, fn
          rel_name, {:ok, current_resource} ->
            relationship = Ash.Resource.Info.relationship(current_resource, rel_name)

            relationship.destination
            |> validate_context_multitenancy_strategy(rel_name, aggregate.name)
            |> case do
              :ok -> {:cont, {:ok, relationship.destination}}
              error -> {:halt, error}
            end
        end)
        |> case do
          {:ok, _} -> :ok
          error -> error
        end
      end
    else
      :ok
    end
  end

  # Validate context multitenancy and its relationships are not used with bypass
  # Ref: https://github.com/ash-project/ash_postgres/pull/649#issuecomment-3536654583
  defp validate_context_multitenancy_strategy(resource, relationship_name, aggregate_name) do
    if Ash.Resource.Info.multitenancy_strategy(resource) == :context do
      location = relationship_name && " in relationship `#{relationship_name}`"

      {:error,
       Ash.Error.Query.InvalidQuery.exception(
         field: aggregate_name,
         message: """
         Aggregate `#{aggregate_name}` uses `multitenancy: :bypass` but resource \
         `#{inspect(resource)}`#{location} uses `:context` multitenancy strategy. \
         Multitenancy bypass only supports `:attribute` strategy.
         """
       )}
    else
      :ok
    end
  end

  defp apply_calculation_tenant(%{multitenancy: multitenancy} = calculation)
       when multitenancy in [:bypass, :bypass_all, :allow_global] do
    mode = if multitenancy == :allow_global, do: :allow_global, else: :bypass_all

    updated_context =
      Map.update!(calculation.context, :source_context, fn source_context ->
        Ash.Helpers.deep_merge_maps(source_context, %{
          private: %{multitenancy: mode}
        })
      end)

    %{calculation | context: updated_context}
  end

  defp apply_calculation_tenant(calculation), do: calculation

  # Stamp the read's tenant and `as_of` onto each record's metadata so a later
  # `Ash.load/3` of the same record can reuse them (same as tenants — see `Ash.load/3`).
  # `put_new` so a value carried from an originating read is never overwritten.
  defp add_read_metadata(data, query) do
    data
    |> add_tenant(query)
    |> add_as_of(query)
  end

  defp add_tenant(data, query) do
    if Ash.Resource.Info.multitenancy_strategy(query.resource) do
      Enum.map(data, fn item ->
        %{item | __metadata__: Map.put_new(item.__metadata__, :tenant, query.tenant)}
      end)
    else
      data
    end
  end

  defp add_as_of(data, %{as_of: as_of} = query) when not is_nil(as_of) do
    if Ash.Resource.Info.temporal?(query.resource) do
      Enum.map(data, fn item ->
        %{item | __metadata__: Map.put_new(item.__metadata__, :as_of, as_of)}
      end)
    else
      data
    end
  end

  defp add_as_of(data, _query), do: data

  defp add_query(result, query, opts) do
    if opts[:return_query?] do
      query = clear_async_limiter(query)
      {:ok, result, query}
    else
      {:ok, result}
    end
  end

  @doc false
  def add_page(data, action, count, sort, original_query, new_query, opts) do
    cond do
      not paginated?(original_query, action, opts) ->
        data

      opts[:return_unpaged?] ->
        Ash.Page.Unpaged.new(
          data,
          opts,
          new_query.context[:pagination_more_by_source] || %{}
        )

      true ->
        to_page(data, action, count, sort, original_query, new_query, opts)
    end
  end

  @doc false
  def to_page(data, action, count, sort, original_query, new_query, opts) do
    # prevent leakage of stale pid as we stop it at the end of reading
    original_query =
      clear_async_limiter(original_query)

    count = count || new_query.context[:full_count]
    page_opts = original_query.page

    {data, rest} =
      if page_opts[:limit] do
        Enum.split(data, page_opts[:limit])
      else
        {data, []}
      end

    data =
      if page_opts[:before] do
        Enum.reverse(data)
      else
        data
      end

    more? =
      if use_data_layer_keyset?(original_query, action.pagination) do
        last_record = List.last(data)
        not is_nil(last_record) && not is_nil(last_record.__metadata__[:keyset])
      else
        # `drop_pagination_extra/3` already removed the extra row and put `more?`
        # on the context. Raw rows given to `load` skip it, so there the extra
        # row is still in `data` and ends up in `rest`.
        cond do
          is_boolean(new_query.context[:pagination_more?]) ->
            new_query.context[:pagination_more?]

          is_map(new_query.context[:pagination_more_by_source]) ->
            # A relationship load: one answer per `__lateral_join_source__`.
            case data do
              [record | _] ->
                Map.get(
                  new_query.context[:pagination_more_by_source],
                  record.__lateral_join_source__,
                  false
                )

              [] ->
                false
            end

          true ->
            not Enum.empty?(rest)
        end
      end

    # A keyset stream continues from the keyset of the last record, whatever type of page
    # it is given. Without one it would read its first batch again, forever.
    if more? && original_query.context[:private][:streaming_by_keyset?] do
      data
      |> Enum.take(-1)
      |> Ash.Page.Keyset.ensure_keysets!(original_query.resource, sort)
    end

    if page_opts[:offset] do
      Ash.Page.Offset.new(data, count, original_query, more?, opts)
    else
      cond do
        action.pagination.keyset? && (page_opts[:after] || page_opts[:before]) ->
          keyset_page(data, count, sort, original_query, more?, opts, action)

        action.pagination.offset? && action.pagination.keyset? ->
          case Application.get_env(:ash, :default_page_type, :offset) do
            :keyset ->
              keyset_page(data, count, sort, original_query, more?, opts, action)

            :offset ->
              Ash.Page.Offset.new(data, count, original_query, more?, opts)
          end

        action.pagination.offset? ->
          Ash.Page.Offset.new(data, count, original_query, more?, opts)

        true ->
          keyset_page(data, count, sort, original_query, more?, opts, action)
      end
    end
  end

  defp keyset_page(data, count, sort, original_query, more?, opts, action) do
    # Keysets Ash computed itself are `nil` for records whose sort values it
    # couldn't encode, which a keyset page can't be built with
    if !use_data_layer_keyset?(original_query, action.pagination) do
      Ash.Page.Keyset.ensure_keysets!(data, original_query.resource, sort)
    end

    Ash.Page.Keyset.new(data, count, sort, original_query, more?, opts)
  end

  defp add_keysets(original_query, data, sort) do
    pagination =
      if Application.get_env(:ash, :show_keysets_for_all_actions?, true) do
        action =
          Enum.find(
            Ash.Resource.Info.actions(original_query.resource),
            &(&1.type == :read && &1.pagination && &1.pagination.keyset?)
          )

        action && action.pagination
      else
        pagination = original_query.action.pagination

        if pagination_type(original_query.page, pagination) == :keyset do
          pagination
        end
      end

    if pagination && !use_data_layer_keyset?(original_query, pagination) do
      Ash.Page.Keyset.data_with_keyset(data, original_query.resource, sort)
    else
      data
    end
  end

  # Drops the extra row fetched to determine `more?` and records `more?` on the
  # query context, so `to_page/7` can build the page without it.
  defp drop_pagination_extra(query, results, opts) do
    cond do
      not paginated?(query, query.action, opts) ->
        {query, results}

      match?(%{data_layer: %{lateral_join_source: {_, _}}}, query.context) ->
        # A lateral join fetches `limit + 1` rows per source record.
        drop_pagination_extra_per_parent(query, results, query.page[:limit])

      true ->
        {results, more?} = take_page(results, query.page[:limit])
        {Ash.Query.set_context(query, %{pagination_more?: more?}), results}
    end
  end

  # `more?` per `__lateral_join_source__`, carried to the per-parent `to_page/7`
  # call via `Ash.Page.Unpaged.more_by_source`. Rows of one parent all carry the
  # same source value, so no key normalization is needed here.
  defp drop_pagination_extra_per_parent(query, results, limit) do
    groups =
      results
      |> Enum.with_index()
      |> Enum.group_by(fn {record, _index} -> record.__lateral_join_source__ end)

    more_by_source =
      Map.new(groups, fn {source, records} -> {source, length(records) > limit} end)

    results =
      groups
      |> Enum.flat_map(fn {_source, records} -> Enum.take(records, limit) end)
      |> Enum.sort_by(&elem(&1, 1))
      |> Enum.map(&elem(&1, 0))

    {%{query | context: Map.put(query.context, :pagination_more_by_source, more_by_source)},
     results}
  end

  defp take_page(results, limit) do
    {results, extra} = Enum.split(results, limit)
    {results, extra != []}
  end

  defp paginated?(%{page: page_opts}, action, opts) do
    not (opts[:skip_pagination?] || action.pagination == false ||
           page_opts in [nil, false] || is_nil(page_opts[:limit]))
  end

  defp remove_already_selected(fields, %struct{results: results})
       when struct in [Ash.Page.Keyset, Ash.Page.Offset],
       do: remove_already_selected(fields, results)

  defp remove_already_selected(fields, record) when not is_list(record),
    do: remove_already_selected(fields, List.wrap(record))

  defp remove_already_selected(fields, initial_data) do
    Enum.reject(fields, fn field ->
      Enum.any?(initial_data, &Ash.Resource.selected?(&1, field))
    end)
  end

  defp attach_fields(
         data,
         nil,
         _original_query,
         _query,
         _missing_pkeys?
       ) do
    data
  end

  defp use_data_layer_keyset?(query, pagination) do
    cond do
      !Ash.DataLayer.data_layer_can?(query.resource, :keyset) -> false
      pagination.via_data_layer? != :data_layer_default -> pagination.via_data_layer?
      Ash.Resource.Info.data_layer(query.resource).data_layer_keyset_by_default?() == true -> true
      true -> false
    end
  end

  defp attach_fields(
         data_with_selected,
         data,
         original_query,
         query,
         missing_pkeys?,
         no_relationships? \\ false
       ) do
    {aggregates_in_data, aggregates_in_aggregates} =
      original_query.aggregates
      |> Map.values()
      |> Enum.split_with(& &1.load)

    {calculations_in_data, calculations_in_calculations} =
      original_query.calculations
      |> Map.values()
      |> Enum.split_with(& &1.load)

    fields_from_data =
      (original_query.select || []) ++
        Enum.map(aggregates_in_data, & &1.load) ++ Enum.map(calculations_in_data, & &1.load)

    fields_from_data =
      if no_relationships? do
        fields_from_data
      else
        Keyword.keys(original_query.load || []) ++ fields_from_data
      end

    fields_from_aggregates =
      Enum.map(aggregates_in_aggregates, & &1.name)

    fields_from_calculations =
      Enum.map(calculations_in_calculations, & &1.name)

    fields_from_calculations =
      query.calculations
      |> Map.keys()
      |> Enum.filter(&match?({:__ash_fields_are_visible__, _}, &1))
      |> Enum.concat(fields_from_calculations)

    if Enum.empty?(fields_from_calculations) and Enum.empty?(fields_from_aggregates) and
         Enum.empty?(fields_from_data) do
      data
    else
      pkey = Ash.Resource.Info.primary_key(original_query.resource)
      # we have to assume they are all there and in the same order. Not my
      # favorite thing, but no way around it in the short term.
      if Ash.Resource.Info.embedded?(original_query.resource) || Enum.empty?(pkey) ||
           missing_pkeys? do
        Enum.zip_with([data, data_with_selected], fn [record, match] ->
          record
          |> Map.merge(Map.take(match, fields_from_data))
          |> Map.update!(
            :aggregates,
            &Map.merge(
              &1,
              Map.take(match.aggregates, fields_from_aggregates)
            )
          )
          |> Map.update!(
            :calculations,
            &Map.merge(
              &1,
              Map.take(match.calculations, fields_from_calculations)
            )
          )
        end)
      else
        if Ash.Resource.Info.primary_key_simple_equality?(original_query.resource) do
          # Not keyed on a temporal resource's period: the read is at one instant, so it returns
          # one version of each record, and the version a record was read as may since have
          # been split by a later write. `Ash.load/3` reads records held at other instants apart.
          key_fun =
            case pkey do
              [field] -> &{Map.get(&1, field), &1}
              fields -> &{Map.take(&1, fields), &1}
            end

          data_with_selected = Map.new(data_with_selected, key_fun)

          Enum.map(data, fn record ->
            case Map.fetch(data_with_selected, elem(key_fun.(record), 0)) do
              {:ok, match} ->
                record
                |> Map.merge(Map.take(match, fields_from_data))
                |> Map.update!(
                  :aggregates,
                  &Map.merge(
                    &1,
                    Map.take(match.aggregates, fields_from_aggregates)
                  )
                )
                |> Map.update!(
                  :calculations,
                  &Map.merge(
                    &1,
                    Map.take(match.calculations, fields_from_calculations)
                  )
                )

              :error ->
                Ash.Resource.put_metadata(record, :private, %{missing_from_data_layer: true})
            end
          end)
        else
          Enum.map(data, fn record ->
            case Enum.find(data_with_selected, fn selected_record ->
                   record.__struct__.primary_key_matches?(record, selected_record)
                 end) do
              nil ->
                Ash.Resource.put_metadata(record, :private, %{missing_from_data_layer: true})

              match ->
                record
                |> Map.merge(Map.take(match, fields_from_data))
                |> Map.update!(
                  :aggregates,
                  &Map.merge(
                    &1,
                    Map.take(match.aggregates, fields_from_aggregates)
                  )
                )
                |> Map.update!(
                  :calculations,
                  &Map.merge(
                    &1,
                    Map.take(match.calculations, fields_from_calculations)
                  )
                )
            end
          end)
        end
      end
    end
  end

  defp validate_get([_, _ | _] = results, %{get?: true}, query) do
    {:error,
     Ash.Error.Invalid.MultipleResults.exception(
       count: Enum.count(results),
       at_least?: true,
       query: query
     )}
  end

  defp validate_get(_, _, _), do: :ok

  @doc false
  def add_calc_context_to_query(query, actor, authorize?, tenant, tracer, domain, opts) do
    # Thread the query's `as_of` so `now()`/`ago()`/`from_now()` are anchored to it
    # during calc/aggregate/filter expansion (see `add_calc_context_to_filter`).
    opts = Keyword.put_new(opts, :as_of, Ash.Temporal.resolve_read_as_of(query.as_of))

    {:ok, sort} =
      add_calc_context_to_sort(
        query.sort,
        actor,
        authorize?,
        tenant,
        tracer,
        query.resource,
        domain,
        Keyword.put(opts, :first_combination, Enum.at(query.combination_of, 0))
      )

    %{
      query
      | sort: sort,
        aggregates:
          Map.new(query.aggregates, fn {key, agg} ->
            {key,
             add_calc_context(
               agg,
               actor,
               agg.authorize? && authorize?,
               tenant,
               tracer,
               domain,
               query.resource,
               opts
             )}
          end),
        calculations:
          Map.new(query.calculations, fn {key, calc} ->
            {key,
             add_calc_context(
               calc,
               actor,
               authorize?,
               tenant,
               tracer,
               domain,
               query.resource,
               opts
             )}
          end),
        filter:
          add_calc_context_to_filter(
            query.filter,
            actor,
            authorize?,
            tenant,
            tracer,
            domain,
            query.resource,
            opts
          )
    }
    |> add_calc_context_to_loads(actor, authorize?, tenant, tracer, domain)
  end

  defp add_calc_context_to_loads(query, actor, authorize?, tenant, tracer, domain) do
    %{
      query
      | load:
          Keyword.new(query.load, fn {key, related_query} ->
            case related_query do
              %Ash.Query{} = related_query ->
                {key,
                 add_calc_context_to_loads(
                   related_query,
                   actor,
                   authorize?,
                   tenant,
                   tracer,
                   domain
                 )}

              other ->
                load =
                  query.resource
                  |> Ash.Resource.Info.related(key)
                  |> Ash.Query.new(domain: query.domain)
                  |> Ash.Query.load(other)
                  |> add_calc_context_to_loads(actor, authorize?, tenant, tracer, domain)

                {key, load}
            end
          end)
    }
  end

  def add_calc_context(
        item,
        actor,
        authorize?,
        tenant,
        tracer,
        domain,
        resource \\ nil,
        opts \\ []
      )

  @doc false
  def add_calc_context(
        %Ash.Query.Aggregate{} = agg,
        actor,
        authorize?,
        tenant,
        tracer,
        domain,
        resource,
        opts
      ) do
    # The aggregate is read in its tenant, which is its own when it was given one. So is what is
    # inside of it: its field, and the aggregates and calculations in its filter and sort.
    inner_tenant = agg.query.tenant || tenant

    query =
      if is_nil(agg.query.__validated_for_action__) && agg.relationship_path != [] do
        read_action =
          agg.read_action || Ash.Resource.Info.primary_action!(agg.query.resource, :read).name

        domain =
          if agg.query.domain do
            agg.query.domain
          else
            Ash.Domain.Info.related_domain(agg.resource, agg.relationship_path, domain)
          end

        agg.query
        |> Ash.Query.set_context(%{private: %{require_actor?: false}})
        |> then(fn query ->
          # A query built only to see which tenant it needs is never run. A domain that always
          # authorizes refuses it unless it is internal.
          if opts[:internal?],
            do: Ash.Query.set_context(query, %{private: %{internal?: true}}),
            else: query
        end)
        |> Ash.Query.set_context(%{shared: opts[:source_context][:shared]})
        |> Ash.Query.for_read(read_action, agg.read_action_arguments || %{},
          domain: domain,
          actor: actor,
          tenant: inner_tenant,
          authorize?: agg.authorize? && authorize?
        )
      else
        agg.query
        |> Ash.Query.set_context(%{
          private: %{
            authorize?: agg.authorize? && authorize?,
            actor: actor
          }
        })
        |> Ash.Query.set_context(%{shared: opts[:source_context][:shared]})
      end

    query = %{
      query
      | filter:
          Ash.Expr.fill_template(
            query.filter,
            actor: actor,
            tenant: tenant,
            args: %{},
            context: opts[:source_context] || %{}
          )
    }

    authorize? =
      case agg.name do
        {:__calc_dep__, _} ->
          true

        _ ->
          authorize?
      end

    opts =
      if resource do
        Keyword.update(opts, :parent_stack, [resource], &[resource | &1])
      else
        opts
      end

    field =
      if is_atom(agg.field) do
        Ash.Resource.Info.field(query.resource, agg.field)
      else
        agg.field
      end

    field =
      case field do
        %struct{} = nested
        when struct in [
               Ash.Query.Aggregate,
               Ash.Query.Calculation,
               Ash.Resource.Aggregate,
               Ash.Resource.Calculation
             ] ->
          add_calc_context(
            nested,
            actor,
            authorize?,
            inner_tenant,
            tracer,
            domain,
            query.resource,
            opts
          )

        _ ->
          agg.field
      end

    %{
      agg
      | context:
          Map.merge(
            %{
              actor: actor,
              authorize?: authorize?,
              tenant: tenant,
              tracer: tracer
            },
            agg.context
          ),
        query:
          add_calc_context_to_query(query, actor, authorize?, inner_tenant, tracer, domain, opts),
        field: field,
        join_filters:
          Map.new(agg.join_filters, fn {key, filter} ->
            {key,
             add_calc_context_to_filter(
               filter,
               actor,
               authorize?,
               tenant,
               tracer,
               domain,
               Ash.Resource.Info.related(agg.resource, key),
               opts
             )}
          end)
    }
  end

  def add_calc_context(
        %Ash.Resource.Aggregate{} = agg,
        actor,
        authorize?,
        tenant,
        tracer,
        domain,
        resource,
        opts
      ) do
    agg_opts = [
      actor: actor,
      authorize?: authorize?,
      tenant: tenant,
      tracer: tracer,
      domain: domain
    ]

    {:ok, aggregate} = resource_aggregate_to_query_aggregate(resource, agg, agg_opts)

    add_calc_context(aggregate, actor, authorize?, tenant, tracer, domain, resource, opts)
  end

  def add_calc_context(
        %Ash.Resource.Calculation{} = calc,
        actor,
        authorize?,
        tenant,
        tracer,
        domain,
        resource,
        opts
      ) do
    {:ok, calc} =
      Ash.Query.Calculation.from_resource_calculation(resource, calc.name,
        source_context: opts[:source_context]
      )

    add_calc_context(calc, actor, authorize?, tenant, tracer, domain, resource, opts)
  end

  def add_calc_context(calc, actor, authorize?, tenant, tracer, _domain, _resource, opts) do
    authorize? =
      case calc.name do
        {:__calc_dep__, _} ->
          true

        _ ->
          authorize?
      end

    %{
      calc
      | context: %{
          calc.context
          | actor: actor,
            authorize?: authorize?,
            tenant: tenant,
            tracer: tracer,
            source_context: opts[:source_context] || %{}
        }
    }
  end

  # Authorizes every aggregate that `expression` uses, according to the aggregate's `authorize?`
  # option. `Ash.Filter.update_aggregates/5` has no way to return an error, so an aggregate that
  # cannot be authorized is thrown out of it.
  defp authorize_expression_aggregates(
         expression,
         resource,
         authorize?,
         relationship_path_filters,
         actor,
         tenant,
         tracer,
         domain,
         parent_stack,
         source_context
       ) do
    if authorize? do
      updated =
        Filter.update_aggregates(
          expression,
          resource,
          fn aggregate, ref, parent_stack ->
            if aggregate.authorize? do
              case authorize_aggregate(
                     aggregate,
                     relationship_path_filters,
                     actor,
                     authorize?,
                     tenant,
                     tracer,
                     domain,
                     resource,
                     ref.relationship_path,
                     parent_stack,
                     source_context
                   ) do
                {:ok, aggregate} -> aggregate
                {:error, error} -> throw({__MODULE__, :unauthorized_aggregate, error})
              end
            else
              aggregate
            end
          end,
          [],
          Enum.map(parent_stack, &{&1, []})
        )

      {:ok, updated}
    else
      {:ok, expression}
    end
  catch
    {__MODULE__, :unauthorized_aggregate, error} -> {:error, error}
  end

  defp add_join_filters(
         current_join_filters,
         aggregate_relationship_path,
         resource,
         path_filters,
         prefix \\ []
       ) do
    if aggregate_relationship_path == [] do
      {:ok, current_join_filters}
    else
      aggregate_relationship_path
      |> :lists.droplast()
      |> Ash.Query.Aggregate.subpaths()
      |> Enum.reduce_while({:ok, current_join_filters}, fn path, {:ok, current_join_filters} ->
        last_relationship = last_relationship(resource, prefix ++ path)

        case Map.fetch(path_filters, Ash.Filter.relationship_filter_key(last_relationship)) do
          {:ok, filter} ->
            filter = unwrap_filter_expression(filter)

            {:cont,
             {:ok,
              Map.update(current_join_filters, path, filter, fn current_filter ->
                current_filter = unwrap_filter_expression(current_filter)
                Ash.Query.BooleanExpression.new(:and, current_filter, filter)
              end)}}

          :error ->
            {:halt, {:error, missing_policy_filter(last_relationship.destination)}}
        end
      end)
    end
  end

  # Every relationship an authorized aggregate reads through has a policy filter by the time it
  # is looked up. If one is ever missing, the aggregate is refused rather than run without it.
  defp missing_policy_filter(resource) do
    Ash.Error.Framework.AssumptionFailed.exception(
      message: "No authorization filter was built for an aggregate over #{inspect(resource)}."
    )
  end

  defp unwrap_filter_expression(%Ash.Filter{expression: expression}), do: expression
  defp unwrap_filter_expression(other), do: other

  defp maybe_await(%Task{} = task, timeout) do
    case Task.await(task, timeout) do
      {:__exception__, e, stacktrace} ->
        reraise e, stacktrace

      other ->
        other
    end
  end

  defp maybe_await(other, _timeout), do: other

  defp fetch_count(
         %{context: %{full_count: full_count}},
         _,
         _,
         _,
         return?
       )
       when not is_nil(full_count) do
    if return? do
      {:ok, {:ok, full_count}}
    else
      {:ok, fn -> {:ok, full_count} end}
    end
  end

  defp fetch_count(
         %{action: %{manual: {_mod, _opts}}},
         _,
         _,
         _,
         return?
       ) do
    if return? do
      {:ok, {:ok, nil}}
    else
      {:ok, fn -> {:ok, nil} end}
    end
  end

  defp fetch_count(
         %{action: action, resource: resource, page: page} = query,
         query_before_pagination,
         relationship_path_filters,
         opts,
         return?
       ) do
    needs_count? =
      action.pagination && page &&
        (page[:count] == true ||
           (page[:count] != false and action.pagination.countable == :by_default))

    cond do
      query.filter && query.filter.expression == false ->
        result = if needs_count?, do: 0, else: nil

        if return? do
          {:ok, {:ok, result}}
        else
          {:ok, fn -> {:ok, result} end}
        end

      Map.has_key?(query.context, :accessing_from) and needs_count? ->
        if return? do
          # Relationship count is fetched by the parent using aggregates, just return nil here
          {:ok, {:ok, nil}}
        else
          {:ok, fn -> {:ok, nil} end}
        end

      # The count is taken in the data layer, where a check that is decided against the records
      # never runs, so it would count records that the read itself goes on to remove. The page
      # is given no count instead.
      needs_count? && query.authorize_results != [] ->
        if return? do
          {:ok, {:ok, nil}}
        else
          {:ok, fn -> {:ok, nil} end}
        end

      needs_count? ->
        with {:ok, filter} <-
               filter_with_related(
                 query,
                 opts[:authorize?],
                 relationship_path_filters
               ),
             query <-
               query
               |> Ash.Query.unset([:sort, :distinct_sort, :lock, :load, :limit, :offset, :page])
               |> Ash.Query.limit(query_before_pagination.limit)
               |> Ash.Query.offset(query_before_pagination.offset)
               |> Map.put(:filter, filter),
             {:ok, data_layer_query} <- Ash.Query.data_layer_query(query) do
          if return? do
            if Ash.DataLayer.in_transaction?(resource) ||
                 !Ash.DataLayer.can?(:async_engine, resource) ||
                 Application.get_env(:ash, :disable_async?) do
              case do_fetch_count(query, data_layer_query) do
                {:ok, count} -> {:ok, {:ok, count}}
                {:error, error} -> {:error, error}
              end
            else
              {:ok,
               Ash.ProcessHelpers.async(
                 fn ->
                   do_fetch_count(query, data_layer_query)
                 end,
                 opts
               )}
            end
          else
            {:ok, fn -> do_fetch_count(query, data_layer_query) end}
          end
        end

      true ->
        if return? do
          {:ok, {:ok, nil}}
        else
          {:ok, fn -> {:ok, nil} end}
        end
    end
  end

  defp warn_if_before_action_load_changed(query, query_after) do
    if query.load != query_after.load do
      Logger.warning("""
      Cannot add load statements in before_action hooks on read actions.

      The load on resource #{inspect(query_after.resource)} was changed in a before_action hook.

      Before:
      #{inspect(query)}

      After:
      #{inspect(query_after)}

      Load statements added in before_action hooks are not supported and will be ignored. Use `prepare` to add loads to read actions instead.
      """)
    end

    query_after
  end

  defp run_before_action(query) do
    query =
      query
      |> Ash.Query.put_context(:private, %{in_before_action?: true})
      |> set_phase(:before_action)

    query.before_action
    |> Enum.reduce_while({query, []}, fn before_action, {query, notifications} ->
      case before_action.(query) do
        {%{valid?: false} = query, new_notifications} ->
          {:halt, {query, notifications ++ new_notifications}}

        %{valid?: false} = query ->
          {:halt, {query, notifications}}

        {query, new_notifications} ->
          {:cont, {query, notifications ++ new_notifications}}

        query ->
          {:cont, {query, notifications}}
      end
    end)
    |> then(fn {query_after, notifications} ->
      query_after = warn_if_before_action_load_changed(query, query_after)
      {set_phase(query_after), notifications}
    end)
  end

  @doc false
  def run_authorize_results(query, results) do
    query = set_phase(query, :after_action)

    query.authorize_results
    |> Enum.reduce_while({query, {:ok, results}}, fn authorize_results, {query, {:ok, results}} ->
      case authorize_results.(query, results) do
        {:ok, results} ->
          {:cont, {query, {:ok, results}}}

        {:error, error} ->
          {:halt, {query, {:error, error}}}
      end
    end)
    |> elem(1)
  end

  defp run_after_action(query, results) do
    query = set_phase(query, :after_action)

    query.after_action
    |> Enum.reduce_while({query, {:ok, results, []}}, fn after_action,
                                                         {query, {:ok, results, notifications}} ->
      case after_action.(query, results) do
        {:ok, results} ->
          {:cont, {query, {:ok, results, notifications}}}

        {:ok, results, new_notifications} ->
          {:cont, {query, {:ok, results, notifications ++ new_notifications}}}

        {:error, error} ->
          {:halt, {query, {:error, error}}}
      end
    end)
    |> elem(1)
  end

  defp add_field_level_auth(query, domain, opts) do
    if opts[:authorize?] do
      do_add_field_level_auth(query, domain, opts)
    else
      query
    end
  end

  @dialyzer {:nowarn_function, do_add_field_level_auth: 3}
  defp do_add_field_level_auth(query, domain, opts) do
    data = %{
      query: query,
      changeset: nil,
      subject: query,
      domain: domain,
      resource: query.resource,
      action_input: nil
    }

    query.resource
    |> Ash.Resource.Info.authorizers()
    |> Enum.reduce(query, fn authorizer, query ->
      state =
        Ash.Authorizer.initial_state(
          authorizer,
          opts[:actor],
          query.resource,
          query.action,
          query.domain
        )

      state =
        cond do
          is_struct(state) ->
            if Map.has_key?(state, :subject) && !state.subject do
              Map.put(state, :subject, query)
            else
              state
            end

          !Map.has_key?(state, :subject) ->
            Map.put(state, :subject, query)

          true ->
            state
        end

      context = Map.take(data, Ash.Authorizer.strict_check_context(authorizer, data))

      case Ash.Authorizer.add_calculations(authorizer, query, state, context) do
        {:ok, query, _} ->
          query

        {:error, error} ->
          Ash.Query.add_error(query, error)
      end
    end)
  end

  defp do_fetch_count(query, data_layer_query) do
    with {:ok, %{count: count}} <- run_count_query(query, data_layer_query) do
      {:ok, count}
    end
  end

  defp run_count_query(
         %{
           resource: destination_resource,
           context: %{
             data_layer: %{lateral_join_source: {root_data, path}}
           },
           action: %{
             name: read_action
           }
         } = query,
         data_layer_query
       ) do
    case Ash.Query.Aggregate.new(destination_resource, :count, :count,
           read_action: read_action,
           query: Ash.Query.unset(query, :sort)
         ) do
      {:ok, aggregate} ->
        Ash.DataLayer.run_aggregate_query_with_lateral_join(
          data_layer_query,
          [aggregate],
          root_data,
          destination_resource,
          path
        )

      {:error, error} ->
        {:error, error}
    end
  end

  defp run_count_query(query, data_layer_query) do
    case Ash.Query.Aggregate.new(query.resource, :count, :count, tenant: query.tenant) do
      {:ok, aggregate} ->
        Ash.DataLayer.run_aggregate_query(data_layer_query, [aggregate], query.resource)

      {:error, error} ->
        {:error, error}
    end
  end

  def page_opts(action, page_opts, relationship?) do
    cond do
      action.type != :read ->
        nil

      action.pagination == false ->
        nil

      Keyword.keyword?(page_opts) && !Keyword.has_key?(page_opts, :limit) &&
          action.pagination.default_limit ->
        Keyword.put(page_opts, :limit, action.pagination.default_limit)

      is_nil(page_opts) and
        (action.pagination.required? or action.pagination.paginate_by_default?) and
          not relationship? ->
        if action.pagination.default_limit do
          [limit: action.pagination.default_limit]
        else
          page_opts
        end

      true ->
        page_opts
    end
  end

  defp clamp_page_limit(page_opts, %{pagination: %{max_page_size: max}}, query)
       when is_list(page_opts) and is_integer(max) do
    limit = page_opts[:limit]

    if is_integer(limit) and limit > max and
         !query.context[:private][:bypass_max_page_size?] do
      Keyword.put(page_opts, :limit, max)
    else
      page_opts
    end
  end

  defp clamp_page_limit(page_opts, _action, _query), do: page_opts

  @doc false
  def paginate(starting_query, _action, true) do
    {:ok, starting_query}
  end

  def paginate(starting_query, action, _skip?) do
    page_opts = starting_query.page

    cond do
      action.pagination == false && page_opts ->
        {:error, "Pagination is not supported"}

      action.pagination == false ->
        {:ok, starting_query}

      page_opts == false ->
        if action.pagination.required? do
          {:error, PaginationRequired.exception([])}
        else
          {:ok, starting_query}
        end

      page_opts[:count] == true && !action.pagination.countable ->
        {:error,
         NonCountableAction.exception(resource: starting_query.resource, action: action.name)}

      page_opts[:limit] ->
        page_opts =
          Keyword.put(
            page_opts || [],
            :limit,
            page_opts[:limit] || action.pagination.default_limit
          )

        case do_paginate(starting_query, action.pagination, page_opts) do
          {:ok, query} ->
            {:ok, query}

          {:error, error} ->
            {:error, error}
        end

      action.pagination.required? ->
        {:error, LimitRequired.exception([])}

      true ->
        {:ok, starting_query}
    end
  end

  defp do_paginate(query, pagination, page_opts) do
    # We want to make 100% sure that there is a stable sort at the end
    # of the sort for pagination
    query =
      if Ash.Actions.Sort.sorting_on_identity?(query) do
        query
      else
        Ash.Query.sort(
          query,
          pagination.stable_sort || Ash.Resource.Info.primary_key(query.resource)
        )
      end

    paginated =
      case pagination_type(page_opts, query.action.pagination) do
        :keyset -> keyset_pagination(query, pagination, page_opts)
        :offset -> limit_offset_pagination(query, pagination, page_opts)
      end

    case paginated do
      {:ok, query} ->
        if page_opts[:filter] do
          {:ok, Ash.Query.filter(query, ^page_opts[:filter])}
        else
          {:ok, query}
        end

      {:error, error} ->
        {:error, error}
    end
  end

  defp pagination_type(_page_opts, pagination) when pagination in [nil, false], do: nil

  defp pagination_type(page_opts, pagination) do
    cond do
      !page_opts ->
        nil

      page_opts[:before] || page_opts[:after] ->
        :keyset

      page_opts[:offset] ->
        :offset

      pagination.keyset? ->
        :keyset

      pagination.offset? ->
        :offset

      true ->
        nil
    end
  end

  defp keyset_pagination(query, pagination, opts) do
    if use_data_layer_keyset?(query, pagination) do
      limited = Ash.Query.limit(query, limit(query, opts[:limit], query.limit, pagination))

      context = %{
        data_layer: %{
          keyset_opts: opts
        }
      }

      {:ok, Ash.Query.set_context(limited, context)}
    else
      limited = Ash.Query.limit(query, limit(query, opts[:limit], query.limit, pagination) + 1)

      if opts[:before] || opts[:after] do
        reversed =
          if opts[:before] do
            # Reversing a sort flips the direction of each entry and keeps
            # their order, so the same entries are still input.
            limited
            |> Ash.Query.unset(:sort)
            |> Map.put(:sort, Ash.Sort.reverse(limited.sort))
            |> Map.put(:sort_input_indices, limited.sort_input_indices)
          else
            limited
          end

        after_or_before =
          if opts[:before] do
            :before
          else
            :after
          end

        case Ash.Page.Keyset.filter(
               query,
               opts[:before] || opts[:after],
               query.sort,
               after_or_before
             ) do
          {:ok, filter} ->
            {:ok, Ash.Query.do_filter(reversed, filter)}

          {:error, error} ->
            {:error, error}
        end
      else
        {:ok, limited}
      end
    end
  end

  defp load_and_select_sort(query, page_opts) do
    if Application.get_env(:ash, :show_keysets_for_all_actions?, true) do
      # in 4.0 remove this branch
      show_keyset? =
        query.resource
        |> Ash.Resource.Info.actions()
        |> Enum.any?(&match?(%{pagination: %{keyset?: true}}, &1))

      if show_keyset? do
        query.sort
        |> Enum.map(&elem(&1, 0))
        |> then(fn load ->
          Ash.Query.load(query, load)
        end)
      else
        query
      end
    else
      case pagination_type(page_opts, query.action.pagination) do
        :keyset ->
          query.sort
          |> Enum.map(&elem(&1, 0))
          |> then(fn load ->
            Ash.Query.load(query, load)
          end)

        _ ->
          query
      end
    end
  end

  defp limit(query, page_size, query_limit, pagination) do
    max_page_size = pagination && pagination.max_page_size

    if query.context[:private][:bypass_max_page_size?] do
      [page_size, query_limit]
      |> Enum.filter(&is_integer/1)
      |> Enum.min(fn -> max_page_size end)
    else
      [page_size, query_limit, max_page_size]
      |> Enum.filter(&is_integer/1)
      |> Enum.min()
    end
  end

  defp limit_offset_pagination(query, pagination, opts) do
    limited = Ash.Query.limit(query, limit(query, opts[:limit], query.limit, pagination) + 1)

    if opts[:offset] do
      {:ok, Ash.Query.offset(limited, opts[:offset])}
    else
      {:ok, limited}
    end
  end

  defp run_query(
         %{context: %{private: %{action_result: result}}} = query,
         _data_layer_query,
         _context,
         load_attributes?
       ) do
    cond do
      query.limit == 0 ->
        {:ok, []}

      query.filter && query.filter.expression == false ->
        Logger.debug("""
        #{inspect(query.resource)}.#{query.action.name}: skipped query run due to filter being false"
        """)

        {:ok, []}

      true ->
        result
        |> Helpers.select(query)
        |> Helpers.load_runtime_types(query, load_attributes?)
        |> case do
          {:ok, result} ->
            Ash.load(result, query, domain: query.domain, reuse_values?: true)

          other ->
            other
        end
    end
    |> then(&{&1, query})
  end

  defp run_query(
         %{
           resource: destination_resource,
           context: %{
             data_layer: %{
               lateral_join_source: {root_data, path}
             }
           }
         } = query,
         data_layer_query,
         _context,
         load_attributes?
       ) do
    cond do
      query.limit == 0 ->
        {:ok, []}

      query.filter && query.filter.expression == false ->
        Logger.debug("""
        #{inspect(query.resource)}.#{query.action.name}: skipped query run due to filter being false"
        """)

        {:ok, []}

      true ->
        data_layer_query
        |> Ash.DataLayer.run_query_with_lateral_join(
          root_data,
          destination_resource,
          path
        )
        |> Helpers.select(query)
        |> Helpers.load_runtime_types(query, load_attributes?)
    end
    |> then(&{&1, query})
  end

  defp run_query(
         %{action: %{manual: {mod, opts}}} = query,
         data_layer_query,
         context,
         load_attributes?
       ) do
    {result, query} =
      Ash.Resource.ManualRead.read(mod, query, data_layer_query, opts, context)
      |> case do
        {:ok, result, extra_info} ->
          query =
            if extra_info[:full_count] do
              Ash.Query.set_context(query, %{full_count: extra_info[:full_count]})
            else
              query
            end

          {{:ok, result}, query}

        other ->
          {other, query}
      end

    result
    |> validate_manual_action_return_result!(query.resource, query.action)
    |> Helpers.select(query)
    |> Helpers.load_runtime_types(query, load_attributes?)
    |> then(&{&1, query})
  end

  defp run_query(
         %{resource: resource} = query,
         data_layer_query,
         _context,
         load_attributes?
       ) do
    cond do
      query.limit == 0 ->
        {:ok, []}

      query.filter && query.filter.expression == false ->
        Logger.debug("""
        #{inspect(query.resource)}.#{query.action.name}: skipped query run due to filter being false"
        """)

        {:ok, []}

      true ->
        data_layer_query
        |> Ash.DataLayer.run_query(resource)
        |> Helpers.rollback_if_in_transaction(query.resource, query)
        |> Helpers.select(query)
        |> Helpers.load_runtime_types(query, load_attributes?)
    end
    |> then(&{&1, query})
  end

  @dialyzer {:nowarn_function, validate_manual_action_return_result!: 3}
  defp validate_manual_action_return_result!({:ok, list} = result, _resource, _)
       when is_list(list) do
    result
  end

  defp validate_manual_action_return_result!({:error, _error} = result, _resource, _) do
    result
  end

  defp validate_manual_action_return_result!(other, resource, action) do
    raise Ash.Error.Framework.InvalidReturnType,
      message: """
      Manual action #{inspect(action.name)} on #{inspect(resource)} returned an invalid result.

      Expected one of the following:

      * {:ok, [list, of, results]}
      * {:error, error}

      Got:

      #{inspect(other)}
      """
  end

  defp hydrate_calculations(
         query,
         calculations_to_add
       ) do
    as_of = Ash.Temporal.resolve_read_as_of(query.as_of)

    calculations_to_add
    |> Enum.reduce_while({:ok, [], %{}}, fn calculation, {:ok, calculations, cache} ->
      if Ash.DataLayer.data_layer_can?(query.resource, :expression_calculation) do
        expression =
          Ash.Resource.Calculation.expression(
            calculation.module,
            calculation.opts,
            calculation.context
          )

        expression =
          Ash.Expr.fill_template(
            expression,
            actor: calculation.context.actor,
            tenant: query.to_tenant,
            args: calculation.context.arguments,
            context: calculation.context.source_context
          )

        case Ash.Filter.hydrate_refs(expression, %{
               resource: query.resource,
               public?: false,
               first_combination: Enum.at(query.combination_of, 0),
               parent_stack: parent_stack_from_context(query.context)
             }) do
          {:ok, expression} ->
            {calculation, expression} =
              RelatedAuthorization.authorize_calculation(
                calculation,
                expression,
                query.resource,
                parent_stack: parent_stack_from_context(query.context),
                domain: query.domain
              )

            {expression, cache} =
              add_calc_context_to_filter_cached(
                expression,
                calculation.context.actor,
                calculation.context.authorize?,
                calculation.context.tenant,
                calculation.context.tracer,
                query.domain,
                query.resource,
                [
                  expand?: true,
                  parent_stack: parent_stack_from_context(query.context),
                  source_context: query.context,
                  as_of: as_of
                ],
                cache
              )

            {:cont, {:ok, [{calculation, expression} | calculations], cache}}

          {:error, error} ->
            {:halt, {:error, error}}
        end
      else
        {:halt,
         {:error,
          "Expression calculations are not supported by #{Ash.Resource.Info.data_layer(query.resource)}"}}
      end
    end)
    |> case do
      {:ok, calculations, _cache} -> {:ok, calculations}
      {:error, error} -> {:error, error}
    end
  end

  @doc false
  def parent_stack_from_context(
        %{
          data_layer: %{lateral_join_source: {_, [{%{resource: resource}, _, _, _} | _]}}
        } = context
      ) do
    [resource] ++ List.wrap(context[:parent_stack])
  end

  def parent_stack_from_context(context) do
    List.wrap(context[:parent_stack])
  end

  defp authorize_calculation_expressions(
         hydrated_calculations,
         resource,
         authorize?,
         relationship_path_filters,
         actor,
         tenant,
         tracer,
         domain,
         parent_stack,
         source_context
       ) do
    hydrated_calculations
    |> Enum.reduce_while({:ok, []}, fn {calculation, expression}, {:ok, calculations} ->
      case authorize_expression_aggregates(
             expression,
             resource,
             authorize?,
             relationship_path_filters,
             actor,
             tenant,
             tracer,
             domain,
             parent_stack,
             source_context
           ) do
        {:ok, expression} -> {:cont, {:ok, [{calculation, expression} | calculations]}}
        {:error, error} -> {:halt, {:error, error}}
      end
    end)
    |> case do
      {:ok, calculations} -> {:ok, Enum.reverse(calculations)}
      {:error, error} -> {:error, error}
    end
  end

  defp authorize_loaded_aggregates(
         query,
         path_filters,
         actor,
         authorize?,
         tenant,
         tracer
       ) do
    Enum.reduce_while(query.aggregates, {:ok, query}, fn {name, aggregate}, {:ok, query} ->
      case authorize_aggregate_on(
             aggregate,
             query.resource,
             path_filters,
             actor,
             authorize?,
             tenant,
             tracer,
             query.domain,
             parent_stack_from_context(query.context),
             query.context
           ) do
        {:ok, aggregate} ->
          {:cont, {:ok, %{query | aggregates: Map.put(query.aggregates, name, aggregate)}}}

        {:error, error} ->
          {:halt, {:error, error}}
      end
    end)
  end

  # An aggregate on `resource` that is loaded or sorted on is authorized according to its
  # `authorize?` option.
  defp authorize_aggregate_on(
         aggregate,
         resource,
         path_filters,
         actor,
         authorize?,
         tenant,
         tracer,
         domain,
         parent_stack,
         source_context
       ) do
    if authorize? && aggregate.authorize? do
      authorize_aggregate(
        aggregate,
        path_filters,
        actor,
        authorize?,
        tenant,
        tracer,
        domain,
        resource,
        [],
        parent_stack,
        source_context
      )
    else
      {:ok,
       add_calc_context(
         aggregate,
         actor,
         authorize?,
         tenant,
         tracer,
         domain,
         resource,
         parent_stack: parent_stack,
         source_context: source_context
       )}
    end
  end

  defp authorize_sorts(query, path_filters, actor, authorize?, tenant, tracer) do
    @sort_keys
    |> Enum.reject(&(Map.get(query, &1) in [nil, []]))
    |> Enum.reduce_while({:ok, query}, fn key, {:ok, query} ->
      case authorize_sort(
             Map.get(query, key),
             query.resource,
             path_filters,
             actor,
             authorize?,
             tenant,
             tracer,
             query.domain,
             parent_stack_from_context(query.context),
             query.context
           ) do
        {:ok, sort} -> {:cont, {:ok, %{query | key => sort}}}
        {:error, error} -> {:halt, {:error, error}}
      end
    end)
  end

  # Each combination reads the query's resource with the filter, sort and calculations it was
  # given. The aggregates in them are authorized as the ones the query uses are.
  defp authorize_combinations(query, path_filters, actor, authorize?, tenant, tracer) do
    parent_stack = parent_stack_from_context(query.context)

    authorize_expression = fn expression ->
      authorize_expression_aggregates(
        expression,
        query.resource,
        authorize?,
        path_filters,
        actor,
        tenant,
        tracer,
        query.domain,
        parent_stack,
        query.context
      )
    end

    query.combination_of
    |> Enum.reduce_while({:ok, []}, fn combination, {:ok, combinations} ->
      with {:ok, filter} <- authorize_expression.(combination.filter),
           {:ok, sort} <-
             authorize_sort(
               combination.sort,
               query.resource,
               path_filters,
               actor,
               authorize?,
               tenant,
               tracer,
               query.domain,
               parent_stack,
               query.context
             ),
           {:ok, calculations} <-
             authorize_combination_calculations(combination.calculations, authorize_expression) do
        combination = %{combination | filter: filter, sort: sort, calculations: calculations}
        {:cont, {:ok, [combination | combinations]}}
      else
        {:error, error} -> {:halt, {:error, error}}
      end
    end)
    |> case do
      {:ok, combinations} -> {:ok, %{query | combination_of: Enum.reverse(combinations)}}
      {:error, error} -> {:error, error}
    end
  end

  defp authorize_combination_calculations(calculations, authorize_expression) do
    Enum.reduce_while(calculations, {:ok, %{}}, fn {name, calculation}, {:ok, calculations} ->
      case authorize_expression.(calculation.opts[:expr]) do
        {:ok, expression} ->
          {:cont, {:ok, Map.put(calculations, name, %{calculation | opts: [expr: expression]})}}

        {:error, error} ->
          {:halt, {:error, error}}
      end
    end)
  end

  # Authorizes the aggregates that a sort on `resource` uses, directly or in a calculation.
  defp authorize_sort(
         sort,
         resource,
         path_filters,
         actor,
         authorize?,
         tenant,
         tracer,
         domain,
         parent_stack,
         source_context
       ) do
    sort
    |> List.wrap()
    |> Enum.reduce_while({:ok, []}, fn
      {%Ash.Query.Aggregate{} = aggregate, direction}, {:ok, sort} ->
        case authorize_aggregate_on(
               aggregate,
               resource,
               path_filters,
               actor,
               authorize?,
               tenant,
               tracer,
               domain,
               parent_stack,
               source_context
             ) do
          {:ok, new_agg} -> {:cont, {:ok, [{new_agg, direction} | sort]}}
          {:error, error} -> {:halt, {:error, error}}
        end

      {%Ash.Query.Calculation{
         module: Ash.Resource.Calculation.Expression,
         opts: [expr: expression]
       } = calc, direction},
      {:ok, sort} ->
        case authorize_expression_aggregates(
               expression,
               resource,
               authorize?,
               path_filters,
               actor,
               tenant,
               tracer,
               domain,
               parent_stack,
               source_context
             ) do
          {:ok, new_expr} ->
            {:cont, {:ok, [{%{calc | opts: [expr: new_expr]}, direction} | sort]}}

          {:error, error} ->
            {:halt, {:error, error}}
        end

      {other, direction}, {:ok, sort} ->
        {:cont, {:ok, [{other, direction} | sort]}}

      # A combination keeps its sort as it was given, and `Ash.aggregate/3` does not hydrate it,
      # so a field in it can have no direction. No aggregate was built for it to authorize.
      other, {:ok, sort} ->
        {:cont, {:ok, [other | sort]}}
    end)
    |> case do
      {:ok, reversed_sort} -> {:ok, Enum.reverse(reversed_sort)}
      {:error, error} -> {:error, error}
    end
  end

  defp query_aggregate_from_resource_aggregate(query, resource_aggregate) do
    resource = query.resource

    {related_resource, aggregate_opts} =
      if Map.get(resource_aggregate, :related?, true) do
        related_resource =
          Ash.Resource.Info.related(resource, resource_aggregate.relationship_path)

        opts = [path: resource_aggregate.relationship_path]
        {related_resource, opts}
      else
        related_resource = resource_aggregate.resource
        opts = [resource: related_resource]
        {related_resource, opts}
      end

    read_action =
      resource_aggregate.read_action ||
        Ash.Resource.Info.primary_action!(related_resource, :read).name

    opts = query.context[:private] |> Map.take([:actor, :authorize?, :tenant]) |> Map.to_list()

    with %{valid?: true} = aggregate_query <-
           Ash.Query.for_read(related_resource, read_action, %{}, opts),
         %{valid?: true} = aggregate_query <-
           Ash.Query.Aggregate.build_query(
             aggregate_query,
             resource,
             filter: resource_aggregate.filter,
             sort: resource_aggregate.sort
           ),
         {:ok, query_aggregate} <-
           (
             full_opts =
               [
                 agg_name: resource_aggregate.name,
                 query: aggregate_query,
                 field: resource_aggregate.field,
                 default: resource_aggregate.default,
                 filterable?: resource_aggregate.filterable?,
                 type: resource_aggregate.type,
                 constraints: resource_aggregate.constraints,
                 implementation: resource_aggregate.implementation,
                 include_nil?: resource_aggregate.include_nil?,
                 uniq?: resource_aggregate.uniq?,
                 read_action: read_action,
                 authorize?: resource_aggregate.authorize?,
                 multitenancy: resource_aggregate.multitenancy,
                 join_filters:
                   Map.new(resource_aggregate.join_filters, &{&1.relationship_path, &1.filter})
               ] ++ aggregate_opts

             Ash.Query.Aggregate.new(
               resource,
               resource_aggregate.name,
               resource_aggregate.kind,
               full_opts
             )
           ) do
      {:ok, Map.put(query_aggregate, :load, resource_aggregate.name)}
    else
      {:error, error} ->
        {:error, error}

      %{errors: errors} ->
        {:error, errors}
    end
  end

  defp authorize_aggregate(
         aggregate,
         path_filters,
         actor,
         authorize?,
         tenant,
         tracer,
         domain,
         resource,
         ref_path,
         parent_stack,
         source_context
       ) do
    aggregate =
      add_calc_context(aggregate, actor, authorize?, tenant, tracer, domain, resource,
        parent_stack: parent_stack,
        source_context: source_context
      )

    # What is inside of the aggregate is read in the aggregate's tenant, so that is the tenant
    # its field, filter and sort are expanded and authorized with.
    inner_tenant = aggregate.query.tenant || tenant

    # Calculations are expanded here rather than by the data layer, so that their expressions
    # are authorized before the data layer decides what it needs to join.
    expand = fn filter, filter_resource, tenant ->
      add_calc_context_to_filter(
        filter,
        actor,
        authorize?,
        tenant,
        tracer,
        domain,
        filter_resource,
        expand?: true,
        parent_stack: related_parent_stack(aggregate, resource, parent_stack),
        source_context: source_context
      )
    end

    # An aggregate over the rows of the query it was requested on has no relationship path to
    # authorize.
    aggregates = if over_source?(aggregate), do: [], else: [aggregate]

    # The policy filters for what this aggregate reads are built here, where they are used, so
    # an aggregate is authorized the same way wherever it is reached from: a load, a filter, a
    # sort, a calculation, `Ash.aggregate/3`, or another aggregate's field, filter or sort.
    with {:ok, path_filters} <-
           Ash.Filter.relationship_filters(
             domain,
             aggregate.query,
             actor,
             tenant,
             aggregates,
             authorize?,
             path_filters
           ),
         {:ok, policy_filter} <- aggregate_policy_filter(aggregate, path_filters),
         {:ok, aggregate} <- authorize_aggregate_input_refs(aggregate, actor),
         {:ok, filter} <-
           filter_with_related(aggregate.query, authorize?, path_filters),
         filter = expand.(filter, aggregate.query.resource, inner_tenant),
         {:ok, filter} <-
           authorize_expression_aggregates(
             filter,
             aggregate.query.resource,
             authorize?,
             path_filters,
             actor,
             inner_tenant,
             tracer,
             domain,
             related_parent_stack(aggregate, resource, parent_stack),
             source_context
           ),
         # The sort names aggregates and calculations until it is hydrated, which only the
         # aggregates loaded on a query have had done for them.
         {:ok, %{sort: sort}} <-
           hydrate_sort(aggregate.query, actor, authorize?, inner_tenant, tracer, domain),
         {:ok, sort} <-
           authorize_sort(
             sort,
             aggregate.query.resource,
             path_filters,
             actor,
             authorize?,
             inner_tenant,
             tracer,
             domain,
             related_parent_stack(aggregate, resource, parent_stack),
             source_context
           ),
         {:ok, field} <-
           aggregate_field_with_related_filters(
             aggregate,
             path_filters,
             actor,
             authorize?,
             inner_tenant,
             tracer,
             domain,
             ref_path,
             parent_stack,
             source_context
           ),
         {:ok, join_filters} <-
           authorize_join_filters(
             aggregate,
             expand,
             path_filters,
             actor,
             authorize?,
             tenant,
             tracer,
             domain,
             related_parent_stack(aggregate, resource, parent_stack),
             source_context
           ),
         {:ok, join_filters} <-
           add_join_filters(
             join_filters,
             aggregate.relationship_path,
             aggregate.resource,
             path_filters
           ) do
      {:ok,
       %{
         aggregate
         | query:
             Ash.Query.filter(%{aggregate.query | filter: filter, sort: sort}, ^policy_filter),
           field: field,
           join_filters: join_filters
       }}
    end
  end

  # Authorizes the aggregates in an aggregate's join filters. A join filter is a filter on the
  # resource at its path from the aggregate's resource.
  defp authorize_join_filters(
         aggregate,
         expand,
         path_filters,
         actor,
         authorize?,
         tenant,
         tracer,
         domain,
         parent_stack,
         source_context
       ) do
    Enum.reduce_while(aggregate.join_filters, {:ok, %{}}, fn {path, join_filter},
                                                             {:ok, join_filters} ->
      related = Ash.Resource.Info.related(aggregate.resource, path)

      case authorize_expression_aggregates(
             expand.(join_filter, related, tenant),
             related,
             authorize?,
             path_filters,
             actor,
             tenant,
             tracer,
             domain,
             parent_stack,
             source_context
           ) do
        {:ok, join_filter} -> {:cont, {:ok, Map.put(join_filters, path, join_filter)}}
        {:error, error} -> {:halt, {:error, error}}
      end
    end)
  end

  # The read policy of the rows an aggregate reads, as a filter on them. An aggregate over the
  # rows of the query it was requested on reads what that query's policy lets through.
  defp aggregate_policy_filter(aggregate, path_filters) do
    if over_source?(aggregate) do
      {:ok, true}
    else
      key =
        if Map.get(aggregate, :related?, true) do
          aggregate.resource
          |> last_relationship(aggregate.relationship_path)
          |> Ash.Filter.relationship_filter_key(aggregate.query)
        else
          Ash.Filter.unrelated_aggregate_filter_key(aggregate.query)
        end

      case Map.fetch(path_filters, key) do
        {:ok, filter} -> {:ok, filter}
        :error -> {:error, missing_policy_filter(aggregate.query.resource)}
      end
    end
  end

  # An aggregate requested from `Ash.aggregate/3` has no relationship path: it aggregates the rows
  # of the query it was requested on.
  defp over_source?(aggregate) do
    Map.get(aggregate, :related?, true) && aggregate.relationship_path in [nil, []]
  end

  # What `parent/1` refers to in the filter and the field of an aggregate on `resource`.
  defp related_parent_stack(aggregate, resource, parent_stack) do
    if over_source?(aggregate), do: parent_stack, else: [resource | parent_stack]
  end

  @doc false
  # Authorizes an aggregate requested from `Ash.aggregate/3` the way an aggregate loaded on a read
  # is. Its filter is on the rows of `query`, so it is checked with that query's action, arguments
  # and context, and policies that use them see what they see for the query.
  def authorize_requested_aggregate(aggregate, query, opts) do
    if opts[:authorize?] && aggregate.authorize? do
      aggregate_query =
        %{
          aggregate.query
          | domain: query.domain,
            action: aggregate.query.action || query.action,
            arguments: Map.merge(query.arguments, aggregate.query.arguments),
            context: Ash.Helpers.deep_merge_maps(query.context, aggregate.query.context)
        }
        |> Ash.Query.set_tenant(aggregate.query.tenant || query.tenant)

      case authorize_aggregate(
             %{aggregate | query: aggregate_query},
             %{},
             opts[:actor],
             true,
             query.tenant,
             opts[:tracer],
             query.domain,
             query.resource,
             [],
             parent_stack_from_context(query.context),
             query.context
           ) do
        {:ok, authorized} ->
          {:ok,
           %{
             aggregate
             | query: %{
                 aggregate.query
                 | filter: authorized.query.filter,
                   sort: authorized.query.sort
               },
               field: authorized.field
           }}

        {:error, error} ->
          {:error, Ash.Error.set_path(error, aggregate.name)}
      end
    else
      {:ok, aggregate}
    end
  end

  defp authorize_aggregate_input_refs(aggregate, actor) do
    if has_input_filter_refs?(aggregate.query.filter) do
      query =
        if Map.get(aggregate, :related?, true) && !over_source?(aggregate) do
          relationship = last_relationship(aggregate.resource, aggregate.relationship_path)

          Ash.Query.set_context(aggregate.query, %{
            accessing_from: %{source: relationship.source, name: relationship.name}
          })
        else
          aggregate.query
        end

      case Ash.can(query, actor,
             run_queries?: false,
             pre_flight?: false,
             alter_source?: true,
             no_check?: true,
             return_forbidden_error?: true,
             maybe_is: false
           ) do
        {:ok, true} ->
          {:ok, aggregate}

        {:ok, true, %{filter: filter}} ->
          {:ok, %{aggregate | query: %{aggregate.query | filter: filter}}}

        {:ok, false, _error} ->
          false_filter = %Ash.Filter{expression: false, resource: aggregate.query.resource}
          {:ok, %{aggregate | query: %{aggregate.query | filter: false_filter}}}

        {:error, error} ->
          {:error, error}
      end
    else
      {:ok, aggregate}
    end
  end

  defp has_input_filter_refs?(filter) do
    # Unlike list_refs/1, input detection must include unrelated exists and
    # their parent expressions, which the authorizer also rewrites.
    filter
    |> Ash.Filter.flat_map(fn
      %Ash.Query.Ref{input?: true} -> [true]
      %Ash.Query.Exists{expr: expr} -> [has_input_filter_refs?(expr)]
      %Ash.Query.Parent{expr: expr} -> [has_input_filter_refs?(expr)]
      _ -> []
    end)
    |> Enum.any?()
  end

  # The data layer evaluates the expression of the field, so it cannot use values with unstable
  # storage. The expression can depend on the actor, so it is checked only here.
  defp validate_aggregate_field_storage(field, expr) do
    case Ash.Filter.unstable_storage_refs(expr) do
      [] ->
        :ok

      [ref | _] ->
        {:error,
         Ash.Error.Query.InvalidQuery.exception(
           field: field.name,
           message:
             "aggregates cannot use #{field.name}, because it references " <>
               "#{ref.attribute.name}, whose storage is unstable"
         )}
    end
  end

  defp aggregate_field_with_related_filters(
         %{field: nil},
         _path_filters,
         _actor,
         _authorize?,
         _tenant,
         _tracer,
         _domain,
         _ref_path,
         _parent_stack,
         _source_context
       ),
       do: {:ok, nil}

  defp aggregate_field_with_related_filters(
         %{field: %Ash.Query.Calculation{} = field} = agg,
         path_filters,
         actor,
         authorize?,
         tenant,
         tracer,
         domain,
         _ref_path,
         parent_stack,
         source_context
       ) do
    calc =
      add_calc_context(field, actor, authorize?, tenant, tracer, domain, agg.resource,
        parent_stack: parent_stack,
        source_context: source_context
      )

    related_resource = Ash.Resource.Info.related(agg.resource, agg.relationship_path)

    if Ash.Resource.Calculation.has_expression?(calc.module) do
      expr =
        case Ash.Resource.Calculation.expression(calc.module, calc.opts, calc.context) do
          %Ash.Query.Function.Type{} = expr ->
            expr

          %Ash.Query.Call{name: :type} = expr ->
            expr

          expr ->
            if calc.type do
              {:ok, expr} =
                Ash.Query.Function.Type.new([expr, calc.type, calc.constraints])

              expr
            else
              expr
            end
        end

      expr =
        Ash.Expr.fill_template(
          expr,
          actor: actor,
          tenant: tenant,
          args: calc.context.arguments,
          context: calc.context.source_context
        )

      {:ok, expr} =
        Ash.Filter.hydrate_refs(
          expr,
          %{
            resource: related_resource,
            public?: false
          }
        )

      {calc, expr} =
        RelatedAuthorization.authorize_calculation(calc, expr, related_resource, domain: domain)

      expr =
        add_calc_context_to_filter(
          expr,
          actor,
          authorize?,
          tenant,
          tracer,
          domain,
          agg.query.resource,
          source_context: agg.query.context
        )

      # Aggregates are authorized according to their `authorize?` option, whatever the
      # calculation's is.
      with :ok <- validate_aggregate_field_storage(field, expr),
           {:ok, expr} <- do_filter_with_related(related_resource, expr, path_filters),
           {:ok, expr} <-
             authorize_expression_aggregates(
               expr,
               related_resource,
               authorize?,
               path_filters,
               actor,
               tenant,
               tracer,
               domain,
               related_parent_stack(agg, agg.resource, parent_stack),
               source_context
             ) do
        {:ok,
         %{
           field
           | module: Ash.Resource.Calculation.Expression,
             opts: [expr: expr],
             authorize?: calc.authorize?
         }}
      end
    else
      {:ok, calc}
    end
  end

  defp aggregate_field_with_related_filters(
         %{field: %Ash.Query.Aggregate{} = field} = agg,
         path_filters,
         actor,
         authorize?,
         tenant,
         tracer,
         domain,
         ref_path,
         parent_stack,
         source_context
       ) do
    field =
      add_calc_context(field, actor, authorize?, tenant, tracer, domain, agg.resource,
        parent_stack: parent_stack,
        source_context: source_context
      )

    if authorize? && field.authorize? do
      related_resource = Ash.Resource.Info.related(agg.resource, agg.relationship_path)

      authorize_aggregate(
        field,
        path_filters,
        actor,
        authorize?,
        tenant,
        tracer,
        domain,
        related_resource,
        ref_path,
        related_parent_stack(agg, agg.resource, parent_stack),
        source_context
      )
    else
      {:ok, field}
    end
  end

  defp aggregate_field_with_related_filters(
         aggregate,
         path_filters,
         actor,
         authorize?,
         tenant,
         tracer,
         domain,
         ref_path,
         parent_stack,
         source_context
       )
       when is_atom(aggregate.field) do
    related_resource = Ash.Resource.Info.related(aggregate.resource, aggregate.relationship_path)

    case Ash.Resource.Info.field(related_resource, aggregate.field) do
      %Ash.Resource.Calculation{} = resource_calculation ->
        case Ash.Query.Calculation.from_resource_calculation(
               aggregate.resource,
               resource_calculation,
               source_context: aggregate.context[:source_context] || %{}
             ) do
          {:ok, calculation} ->
            aggregate_field_with_related_filters(
              %{aggregate | field: calculation},
              path_filters,
              actor,
              authorize?,
              tenant,
              tracer,
              domain,
              ref_path,
              parent_stack,
              source_context
            )

          {:error, error} ->
            {:error, error}
        end

      %Ash.Resource.Aggregate{} = resource_aggregate ->
        opts = [
          actor: actor,
          authorize?: authorize?,
          tenant: tenant,
          tracer: tracer,
          domain: domain
        ]

        case resource_aggregate_to_query_aggregate(related_resource, resource_aggregate, opts) do
          {:ok, query_aggregate} ->
            aggregate_field_with_related_filters(
              %{aggregate | field: query_aggregate},
              path_filters,
              actor,
              authorize?,
              tenant,
              tracer,
              domain,
              ref_path,
              parent_stack,
              source_context
            )

          {:error, error} ->
            {:error, error}
        end

      _ ->
        {:ok, aggregate.field}
    end
  end

  defp resource_aggregate_to_query_aggregate(resource, resource_aggregate, opts) do
    {agg_related_resource, aggregate_opts} =
      if Map.get(resource_aggregate, :related?, true) do
        agg_related_resource =
          Ash.Resource.Info.related(resource, resource_aggregate.relationship_path)

        opts_for_aggregate = [path: resource_aggregate.relationship_path]
        {agg_related_resource, opts_for_aggregate}
      else
        agg_related_resource = resource_aggregate.resource
        opts_for_aggregate = [resource: agg_related_resource]
        {agg_related_resource, opts_for_aggregate}
      end

    read_action =
      resource_aggregate.read_action ||
        Ash.Resource.Info.primary_action!(agg_related_resource, :read).name

    # A domain that always authorizes refuses a query that is not authorized, unless it is internal.
    {internal?, opts} = Keyword.pop(opts, :internal?, false)

    base_query =
      if internal?,
        do: Ash.Query.set_context(agg_related_resource, %{private: %{internal?: true}}),
        else: agg_related_resource

    with %{valid?: true} = aggregate_query <-
           Ash.Query.for_read(base_query, read_action, %{}, opts),
         %{valid?: true} = aggregate_query <-
           Ash.Query.Aggregate.build_query(
             aggregate_query,
             resource,
             filter: resource_aggregate.filter,
             sort: resource_aggregate.sort
           ) do
      Ash.Query.Aggregate.new(
        resource,
        resource_aggregate.name,
        resource_aggregate.kind,
        [
          agg_name: resource_aggregate.name,
          query: aggregate_query,
          field: resource_aggregate.field,
          default: resource_aggregate.default,
          filterable?: resource_aggregate.filterable?,
          type: resource_aggregate.type,
          constraints: resource_aggregate.constraints,
          include_nil?: resource_aggregate.include_nil?,
          implementation: resource_aggregate.implementation,
          uniq?: resource_aggregate.uniq?,
          read_action: read_action,
          authorize?: resource_aggregate.authorize?,
          multitenancy: resource_aggregate.multitenancy,
          join_filters:
            Map.new(resource_aggregate.join_filters, &{&1.relationship_path, &1.filter})
        ] ++ aggregate_opts
      )
    else
      %Ash.Query{errors: errors} -> {:error, errors}
      {:error, error} -> {:error, error}
    end
  end

  @doc false
  def authorize_related(query, pre_authorization_query, data_layer_calculations, opts) do
    with filter <-
           add_calc_context_to_filter(
             query.filter,
             opts[:actor],
             opts[:authorize?],
             query.tenant,
             opts[:tracer],
             query.domain,
             query.resource,
             expand?: true,
             parent_stack: parent_stack_from_context(query.context),
             source_context: query.context
           ),
         aggregate_refs <- agg_refs(query, data_layer_calculations ++ [{nil, filter}]),
         {:ok, query, filter, data_layer_calculations, relationship_path_filters} <-
           authorize_related_filters(
             query,
             pre_authorization_query,
             data_layer_calculations,
             aggregate_refs,
             opts
           ),
         {:ok, filter} <-
           Filter.run_other_data_layer_filters(
             query.domain,
             query.resource,
             filter,
             query.tenant
           ),
         filter <-
           add_calc_context_to_filter(
             filter,
             opts[:actor],
             opts[:authorize?],
             query.tenant,
             opts[:tracer],
             query.domain,
             query.resource,
             expand?: true,
             parent_stack: parent_stack_from_context(query.context),
             source_context: query.context
           ),
         {:ok, filter} <-
           authorize_expression_aggregates(
             filter,
             query.resource,
             opts[:authorize?],
             relationship_path_filters,
             opts[:actor],
             query.tenant,
             opts[:tracer],
             query.domain,
             parent_stack_from_context(query.context),
             query.context
           ),
         query <- Map.put(query, :filter, filter) do
      {:ok, %{query | filter: filter}, data_layer_calculations, relationship_path_filters}
    end
  end

  defp authorize_related_filters(
         query,
         pre_authorization_query,
         data_layer_calculations,
         aggregate_refs,
         opts
       ) do
    authorize = fn ->
      do_authorize_related(
        query,
        pre_authorization_query,
        data_layer_calculations,
        aggregate_refs,
        opts
      )
    end

    if opts[:authorize?] do
      Helpers.authorization_span(query, :authorize_related, opts, authorize)
    else
      authorize.()
    end
  end

  defp do_authorize_related(
         query,
         pre_authorization_query,
         data_layer_calculations,
         aggregate_refs,
         opts
       ) do
    with {:ok, relationship_path_filters} <-
           Ash.Filter.relationship_filters(
             query.domain,
             pre_authorization_query,
             opts[:actor],
             query.tenant,
             aggregate_refs,
             opts[:authorize?]
           ),
         {:ok, data_layer_calculations} <-
           authorize_calculation_expressions(
             data_layer_calculations,
             query.resource,
             opts[:authorize?],
             relationship_path_filters,
             opts[:actor],
             query.tenant,
             opts[:tracer],
             query.domain,
             parent_stack_from_context(query.context),
             query.context
           ),
         {:ok, query} <-
           authorize_loaded_aggregates(
             query,
             relationship_path_filters,
             opts[:actor],
             opts[:authorize?],
             query.tenant,
             opts[:tracer]
           ),
         {:ok, query} <-
           authorize_sorts(
             query,
             relationship_path_filters,
             opts[:actor],
             opts[:authorize?],
             query.tenant,
             opts[:tracer]
           ),
         {:ok, query} <-
           authorize_combinations(
             query,
             relationship_path_filters,
             opts[:actor],
             opts[:authorize?],
             query.tenant,
             opts[:tracer]
           ),
         {:ok, filter} <-
           filter_with_related(
             query,
             opts[:authorize?],
             relationship_path_filters
           ) do
      {:ok, query, filter, data_layer_calculations, relationship_path_filters}
    end
  end

  @doc false
  # An atomic bulk update or destroy runs its query without reading it, so its sort and its
  # combinations have not been hydrated as a read hydrates them. They are hydrated here, so
  # that the aggregates they use are there to be authorized.
  def authorize_related_for_bulk(query, pre_authorization_query, opts) do
    with {:ok, query} <-
           hydrate_sort(
             query,
             opts[:actor],
             opts[:authorize?],
             query.tenant,
             opts[:tracer],
             query.domain
           ),
         {:ok, query} <-
           hydrate_combinations(
             query,
             opts[:actor],
             opts[:authorize?],
             query.tenant,
             opts[:tracer],
             query.domain,
             query.resource,
             expand?: true,
             parent_stack: parent_stack_from_context(query.context),
             source_context: query.context
           ),
         {:ok, query, _, _} <- authorize_related(query, pre_authorization_query, [], opts) do
      {:ok, query}
    end
  end

  @doc false
  def prepare_for_aggregate(query, pre_authorization_query, opts) do
    # An in-memory data layer evaluates the filter as it is handed to it, so
    # `now()`, `ago()` and the other relative time functions are anchored to `as_of` here.
    calc_context_opts = [
      parent_stack: parent_stack_from_context(query.context),
      source_context: query.context,
      as_of: Ash.Temporal.resolve_read_as_of(query.as_of)
    ]

    with :ok <- validate_sort_input(pre_authorization_query, opts),
         {:ok, sort} <-
           add_calc_context_to_sort(
             query.sort,
             opts[:actor],
             opts[:authorize?],
             query.tenant,
             opts[:tracer],
             query.resource,
             query.domain,
             calc_context_opts
           ),
         query <- %{
           query
           | filter:
               add_calc_context_to_filter(
                 query.filter,
                 opts[:actor],
                 opts[:authorize?],
                 query.tenant,
                 opts[:tracer],
                 query.domain,
                 query.resource,
                 calc_context_opts
               ),
             sort: sort
         },
         {:ok, query} <-
           hydrate_sort(
             query,
             opts[:actor],
             opts[:authorize?],
             query.tenant,
             opts[:tracer],
             query.domain
           ),
         {:ok, query, _, _} <- authorize_related(query, pre_authorization_query, [], opts) do
      {:ok, query}
    end
  end

  defp filter_with_related(
         query,
         authorize?,
         path_filters
       ) do
    if authorize? do
      do_filter_with_related(query.resource, query.filter, path_filters)
    else
      {:ok, query.filter}
    end
  end

  defp do_filter_with_related(
         resource,
         %Ash.Filter{expression: expression} = filter,
         path_filters
       ) do
    case do_filter_with_related(resource, expression, path_filters) do
      {:ok, new_expr} ->
        {:ok, %{filter | expression: new_expr}}

      other ->
        other
    end
  end

  defp do_filter_with_related(
         resource,
         %Ash.Query.BooleanExpression{op: :or, left: left, right: right},
         path_filters
       ) do
    with {:ok, left} <- do_filter_with_related(resource, left, path_filters),
         {:ok, right} <- do_filter_with_related(resource, right, path_filters) do
      {:ok, Ash.Query.BooleanExpression.optimized_new(:or, left, right)}
    end
  end

  # Input references through relationships are filtered by the related resource's read policies.
  # The body of an `exists` is relative to its destination, so it is authorized on its own, and
  # each relationship in the path of an input `exists` is authorized inside of it.
  defp do_filter_with_related(resource, filter_expr, path_filters) do
    filter_expr
    |> input_refs_outside_of_exists()
    |> Enum.map(& &1.relationship_path)
    |> Enum.concat(input_exists_at_paths(filter_expr))
    |> Enum.reject(&(&1 == []))
    |> Enum.uniq()
    |> Enum.reduce(authorize_exists(resource, filter_expr, path_filters), fn path, filter ->
      Ash.Query.BooleanExpression.optimized_new(
        :and,
        filter,
        RelatedAuthorization.relationship_condition(resource, path, path_filters)
      )
    end)
    |> then(&{:ok, &1})
  end

  defp authorize_exists(resource, filter_expr, path_filters) do
    Ash.Filter.map(filter_expr, fn
      %Ash.Query.Exists{related?: true, at_path: at_path, path: path, expr: exists_expr} =
          exists ->
        {:ok, exists_expr} =
          do_filter_with_related(
            Ash.Resource.Info.related(resource, at_path ++ path),
            exists_expr,
            path_filters
          )

        exists = %{exists | expr: exists_expr}

        if exists.input? do
          {:halt,
           RelatedAuthorization.authorize_exists_path(
             exists,
             Ash.Resource.Info.related(resource, at_path),
             path_filters
           )}
        else
          {:halt, exists}
        end

      %Ash.Query.Exists{related?: false, expr: exists_expr, resource: unrelated_resource} =
          exists ->
        {:ok, exists_expr} =
          do_filter_with_related(unrelated_resource, exists_expr, path_filters)

        primary_read_action = Ash.Resource.Info.primary_action!(unrelated_resource, :read)
        filter_key = {:unrelated_exists, unrelated_resource, primary_read_action.name}

        case Map.get(path_filters, filter_key) do
          nil ->
            {:halt, %{exists | expr: exists_expr}}

          %Ash.Filter{expression: false} ->
            {:halt, false}

          auth_filter ->
            {:halt,
             %{
               exists
               | expr:
                   Ash.Query.BooleanExpression.optimized_new(
                     :and,
                     exists_expr,
                     auth_filter.expression
                   )
             }}
        end

      other ->
        other
    end)
  end

  # Input references that are relative to `resource`. References in the body of an `exists` are
  # relative to its destination, except for those in `parent/1`.
  defp input_refs_outside_of_exists(expr) do
    Ash.Filter.flat_map(expr, fn
      %Ash.Query.Ref{input?: true} = ref ->
        [ref]

      %Ash.Query.Exists{at_path: at_path, expr: exists_expr} ->
        exists_expr
        |> Ash.Filter.flat_map(fn
          %Ash.Query.Parent{expr: parent_expr} -> input_refs_outside_of_exists(parent_expr)
          _ -> []
        end)
        |> Enum.map(&%{&1 | relationship_path: at_path ++ &1.relationship_path})

      _ ->
        []
    end)
  end

  defp input_exists_at_paths(expr) do
    Ash.Filter.flat_map(expr, fn
      %Ash.Query.Exists{related?: true, input?: true, at_path: at_path} -> [at_path]
      _ -> []
    end)
  end

  defp last_relationship(resource, list) do
    path = :lists.droplast(list)
    last = List.last(list)

    Ash.Resource.Info.relationship(Ash.Resource.Info.related(resource, path), last)
  end

  defp set_phase(query, phase \\ :preparing)
       when phase in ~w[preparing before_action after_action executing around_transaction]a,
       do: %{query | phase: phase}

  defp get_shared_multitenancy(%{context: %{private: %{multitenancy: multitenancy}}}) do
    multitenancy
  end

  defp get_shared_multitenancy(%{context: %{multitenancy: multitenancy}}) do
    multitenancy
  end

  defp get_shared_multitenancy(_) do
    nil
  end
end
