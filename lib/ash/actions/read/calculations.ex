# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Actions.Read.Calculations do
  @moduledoc false

  require Ash.Tracer

  def calculate(resource_or_record, calculation, opts) do
    reuse_values? =
      if opts[:record] || is_struct(resource_or_record) do
        opts[:reuse_values?]
      else
        true
      end

    {resource, record} =
      case resource_or_record do
        %resource{} = record -> {resource, record}
        resource -> {resource, opts[:record]}
      end

    {_, opts} =
      Ash.Actions.Helpers.set_context_and_get_opts(
        opts[:domain] || Ash.Resource.Info.domain(resource),
        Ash.Query.new(resource),
        opts
      )

    as_of = Ash.Temporal.resolve_read_as_of(opts[:as_of])
    source_context = source_context(opts[:context], as_of)

    with {:calc,
          %{
            arguments: calc_arguments,
            calculation: {module, calc_opts},
            type: type,
            constraints: constraints
          }} <- {:calc, Ash.Resource.Info.calculation(resource, calculation)},
         record <- struct(record || resource, opts[:refs] || %{}) do
      args = opts[:args] || %{}

      arguments =
        Enum.reduce(calc_arguments, %{}, fn arg, arguments ->
          if Map.has_key?(args, arg.name) do
            Map.put(arguments, arg.name, args[arg.name])
          else
            if is_nil(arg.default) do
              arguments
            else
              Map.put(arguments, arg.name, arg.default)
            end
          end
        end)

      primary_key =
        case Ash.Resource.Info.primary_key(resource) do
          [] ->
            nil

          primary_key ->
            Enum.reduce_while(primary_key, %{}, fn key, acc ->
              case Map.get(record, key) do
                nil -> {:halt, nil}
                %Ash.NotLoaded{} -> {:halt, nil}
                other -> {:cont, Map.put(acc, key, other)}
              end
            end)
        end

      calc_context =
        %Ash.Resource.Calculation.Context{
          actor: opts[:actor],
          domain: opts[:domain],
          tenant: opts[:tenant],
          authorize?: opts[:authorize?],
          tracer: opts[:tracer],
          resource: opts[:resource],
          arguments: arguments,
          type: type,
          constraints: constraints,
          source_context: source_context
        }

      if reuse_values? && Ash.Resource.Calculation.has_expression?(module) do
        expr =
          case Ash.Resource.Calculation.expression(module, calc_opts, calc_context) do
            {:ok, result} -> {:ok, result}
            {:error, error} -> {:error, error}
            result -> {:ok, result}
          end

        with {:ok, expr} <- expr,
             {:ok, expr} <-
               Ash.Filter.hydrate_refs(expr, %{resource: resource}) do
          # `now()`, `ago()` and the other relative time functions only exist as structs once
          # hydrated. The data layer is handed this expression as it is, so they are anchored
          # to `as_of` here rather than left to the fill that evaluating in Elixir does.
          expr =
            Ash.Expr.fill_template(expr,
              actor: opts[:actor],
              tenant: opts[:tenant],
              args: arguments,
              context: source_context
            )

          if is_nil(primary_key) && requires_primary_key?(expr) do
            {:error,
             Ash.Error.Query.CalculationRequiresPrimaryKey.exception(
               resource: resource,
               calculation: calculation
             )}
          else
            if is_nil(primary_key) do
              unstable_refs = Ash.Filter.unstable_storage_refs(expr)
              expr = replace_refs(expr, Keyword.put(opts, :record, record))

              evaled =
                try do
                  if opts[:data_layer?] do
                    :unknown
                  else
                    case try_evaluate(
                           expr,
                           resource,
                           %Ash.Query.Calculation{
                             module: module,
                             opts: calc_opts,
                             context: calc_context
                           },
                           {:ok, [record]},
                           reuse_values?
                         ) do
                      {:ok, calculation} ->
                        with_trace(
                          fn ->
                            {:ok,
                             Ash.Resource.Calculation.calculate(
                               calculation.module,
                               [record],
                               calculation.opts,
                               calculation.context
                             )
                             |> Enum.at(0)}
                          end,
                          resource,
                          calculation,
                          opts
                        )

                      _ ->
                        :unknown
                    end
                  end
                rescue
                  _ ->
                    :unknown
                end

              case evaled do
                {:ok, result} ->
                  {:ok, result}

                :unknown ->
                  # The references were replaced with the values of the record. For
                  # attributes with unstable storage, these are decrypted values or
                  # ciphertexts, which must not be sent to the data layer.
                  data_layer_result =
                    cond do
                      unstable_refs != [] ->
                        {:unstable_storage, hd(unstable_refs)}

                      Ash.DataLayer.data_layer_can?(resource, :calculate) ->
                        Ash.DataLayer.calculate(resource, [expr], %{
                          calculation_context: calc_context,
                          primary_key: primary_key
                        })

                      true ->
                        :cant_calculate
                    end

                  case data_layer_result do
                    {:unstable_storage, ref} ->
                      {:error,
                       Ash.Error.Query.InvalidExpression.exception(
                         expression: calculation,
                         message:
                           "cannot be calculated in Elixir, and the data layer cannot receive " <>
                             "the value of #{inspect(ref.attribute.name)}, because its storage is unstable"
                       )}

                    {:ok, result} ->
                      {:ok, Enum.at(result, 0)}

                    :cant_calculate ->
                      {:error,
                       "Failed to run calculation in memory, or in the data layer, and no `calculate/3` is defined on #{inspect(module)}. Data layer does not support one-off calculations."}

                    {:error, error} ->
                      if Ash.Resource.Calculation.has_calculate?(module) do
                        case with_trace(
                               fn ->
                                 Ash.Resource.Calculation.calculate(
                                   module,
                                   [record],
                                   calc_opts,
                                   calc_context
                                 )
                               end,
                               resource,
                               calculation,
                               opts
                             ) do
                          [result] ->
                            result

                          {:ok, [result]} ->
                            {:ok, result}

                          {:ok, _} ->
                            {:error, "Invalid calculation return"}

                          {:error, error} ->
                            {:error, error}

                          :unknown ->
                            {:error,
                             "Failed to run calculation in memory, or in the data layer. Data layer returned #{inspect(error)}"}
                        end
                      else
                        {:error,
                         "Failed to run calculation in memory, or in the data layer, and no `calculate/3` is defined on #{inspect(module)}. Data layer returned #{inspect(error)}"}
                      end
                  end
              end
            else
              case Ash.load(record, [{calculation, arguments}],
                     actor: opts[:actor],
                     domain: opts[:domain],
                     tenant: opts[:tenant],
                     authorize?: opts[:authorize?],
                     reuse_values?: reuse_values?,
                     tracer: opts[:tracer],
                     resource: opts[:resource],
                     as_of: as_of,
                     context: opts[:context] || %{}
                   ) do
                {:ok, record} -> {:ok, get_calculation_value(record, resource, calculation)}
                {:error, error} -> {:error, error}
              end
            end
          end
        end
      else
        if primary_key do
          case Ash.load(record, [{calculation, arguments}],
                 actor: opts[:actor],
                 domain: opts[:domain],
                 tenant: opts[:tenant],
                 authorize?: opts[:authorize?],
                 reuse_values?: reuse_values?,
                 tracer: opts[:tracer],
                 resource: opts[:resource],
                 as_of: as_of,
                 context: opts[:context] || %{}
               ) do
            {:ok, record} -> {:ok, get_calculation_value(record, resource, calculation)}
            {:error, error} -> {:error, error}
          end
        else
          if Ash.Resource.Calculation.has_calculate?(module) do
            case with_trace(
                   fn ->
                     Ash.Resource.Calculation.calculate(
                       module,
                       [record],
                       calc_opts,
                       calc_context
                     )
                   end,
                   resource,
                   calculation,
                   opts
                 ) do
              [result] ->
                {:ok, result}

              {:ok, [result]} ->
                {:ok, result}

              {:ok, _} ->
                {:error, "Invalid calculation return"}

              {:error, error} ->
                {:error, error}
            end
          else
            {:error,
             "Module #{inspect(module)} does not have an expression or calculate function"}
          end
        end
      end
    else
      {:calc, nil} ->
        {:error, "No such calculation"}
    end
  end

  # Carries `as_of` the way `Ash.Query.as_of/2` does, so a calculation finds it where it
  # would when loaded by a query read as of that instant.
  defp source_context(context, nil), do: context || %{}

  defp source_context(context, as_of) do
    Ash.Helpers.deep_merge_maps(context || %{}, %{as_of: as_of, shared: %{as_of: as_of}})
  end

  defp requires_primary_key?(expr) do
    Ash.Filter.find_value(expr, fn
      %Ash.Query.Ref{attribute: %agg_struct{}}
      when agg_struct in [Ash.Query.Aggregate, Ash.Resource.Aggregate] ->
        true

      %Ash.Query.Exists{} ->
        true

      %Ash.Query.Parent{} ->
        true

      _ ->
        false
    end) ||
      false
  end

  defp replace_refs(expr, opts) do
    Ash.Filter.map(expr, fn
      %Ash.Query.Ref{relationship_path: path, attribute: %Ash.Resource.Attribute{} = attribute} ->
        Ash.Expr.get_path(opts[:record] || %{}, path ++ [attribute.name])

      %Ash.Query.Exists{expr: expr} = exists ->
        %{
          exists
          | expr:
              Ash.Filter.map(expr, fn
                %Ash.Query.Parent{expr: expr} = parent ->
                  %{parent | expr: replace_refs(expr, opts)}

                other ->
                  other
              end)
        }

      other ->
        other
    end)
  end

  def run([], _, _, _calculations_in_query), do: {:ok, []}

  def run(records, ash_query, calculations_at_runtime, calculations_in_query) do
    do_run_calculations(
      calculations_at_runtime,
      records,
      ash_query,
      MapSet.new(calculations_in_query, & &1.name)
    )
  end

  defp do_run_calculations(calculations, records, ash_query, done, tasks \\ [])
  defp do_run_calculations([], records, _ash_query, _done, []), do: {:ok, records}

  defp do_run_calculations(calculations, records, ash_query, done, tasks) do
    {do_now, do_later} =
      Enum.split_with(calculations, fn calc ->
        ash_query.context[:calculation_dependencies][calc.name]
        |> Kernel.||([])
        |> Enum.all?(&(&1 in done))
      end)

    if tasks == [] and do_now == [] do
      raise """
      Circular calculation dependency detected. Remaining calculations

      #{Enum.map_join(do_later, "\n\n", fn calc -> "* " <> inspect(calc) <> "\n" <> inspect(ash_query.context[:calculation_dependencies][calc.name]) end)}
      """
    end

    {newly_done, remaining} =
      do_now
      |> do_run_calcs(ash_query, records)
      |> Stream.concat(tasks)
      |> Ash.Actions.Read.AsyncLimiter.await_at_least_one()

    {completed_errors, completed_results} =
      Enum.split_with(newly_done, &match?({_name, _calculation, {:error, _error}}, &1))

    if completed_errors == [] do
      case Enum.find(Enum.reverse(completed_results), &match?({:__exception__, _, _}, &1)) do
        {:__exception__, error, stacktrace} ->
          Ash.Actions.Read.AsyncLimiter.await_all(remaining)
          reraise error, stacktrace

        nil ->
          :ok
      end
    end

    records =
      Enum.reduce_while(completed_errors ++ completed_results, {:ok, records}, fn
        {_name, calculation, calculation_results}, {:ok, records} ->
          case calculation_results do
            {:ok, value} ->
              new_records = attach_calculation_results(calculation, records, value)
              {:cont, {:ok, new_records}}

            {:error, error} ->
              {:halt, {:error, error}}

            nil ->
              {:cont, {:ok, records}}

            other ->
              {:cont, {:ok, attach_calculation_results(calculation, records, other)}}
          end
      end)

    case records do
      {:ok, records} ->
        do_run_calculations(
          do_later,
          records,
          ash_query,
          MapSet.union(MapSet.new(newly_done, &elem(&1, 0)), done),
          remaining
        )

      {:error, error} ->
        Ash.Actions.Read.AsyncLimiter.await_all(remaining)
        {:error, error}
    end
  end

  defp do_run_calcs(calcs, ash_query, records, acc \\ [])

  defp do_run_calcs([], _ash_query, _records, acc) do
    acc
  end

  defp do_run_calcs([calculation | rest], ash_query, records, acc) do
    result =
      Ash.Actions.Read.AsyncLimiter.async_or_inline(
        ash_query,
        Ash.Context.to_opts(calculation.context),
        !calculation.async? && Enum.empty?(rest),
        fn ->
          {calculation.name, calculation, run_calculation(calculation, ash_query, records)}
        end
      )

    do_run_calcs(rest, ash_query, records, [result | acc])
  end

  defp attach_calculation_results(calculation, records, nil) do
    if calculation.load do
      Enum.map(records, fn record ->
        Map.put(record, calculation.load, nil)
      end)
    else
      Enum.zip_with(records, fn record ->
        Map.update!(record, :calculations, &Map.put(&1, calculation.name, nil))
      end)
    end
  end

  defp attach_calculation_results(calculation, [%resource{} | _] = records, values)
       when is_map(values) and not is_struct(values) do
    case Ash.Resource.Info.primary_key(resource) do
      [key] ->
        if calculation.load do
          Enum.map(records, fn record ->
            value =
              case Map.fetch(values, Map.get(record, key)) do
                {:ok, value} ->
                  value

                :error ->
                  Map.get(record, Map.take(record, [key]))
              end

            Map.put(record, calculation.load, value)
          end)
        else
          Enum.map(records, fn record ->
            value =
              case Map.fetch(values, Map.get(record, key)) do
                {:ok, value} ->
                  value

                :error ->
                  Map.get(record, Map.take(record, [key]))
              end

            Map.update!(record, :calculations, &Map.put(&1, calculation.name, value))
          end)
        end

      pkey ->
        if calculation.load do
          Enum.map(records, fn record ->
            value = Map.get(record, Map.take(record, pkey))

            Map.put(record, calculation.load, value)
          end)
        else
          Enum.map(records, fn record ->
            value = Map.get(record, Map.take(record, pkey))

            Map.update!(record, :calculations, &Map.put(&1, calculation.name, value))
          end)
        end
    end
  end

  defp attach_calculation_results(calculation, records, values) do
    if calculation.load do
      Enum.zip_with([records, values], fn
        [record, %Ash.NotLoaded{}] ->
          raise Ash.Error.Framework.AssumptionFailed,
            message: """
            Invalid return from calculation, expected a value, got `%Ash.NotLoaded{}`

            Calculation: #{inspect(calculation.name)}
            Record: #{inspect(record)}
            """

        [record, value] ->
          Map.put(record, calculation.load, value)
      end)
    else
      Enum.zip_with([records, values], fn
        [record, %Ash.NotLoaded{}] ->
          raise Ash.Error.Framework.AssumptionFailed,
            message: """
            Invalid return from calculation, expected a value, got `%Ash.NotLoaded{}`

            Calculation: #{inspect(calculation.name)}
            Record: #{inspect(record)}
            """

        [record, value] ->
          Map.update!(record, :calculations, &Map.put(&1, calculation.name, value))
      end)
    end
  end

  defp run_calculation(calculation, ash_query, records) do
    context = Map.put(calculation.context, :domain, ash_query.domain)

    opts =
      Ash.Expr.fill_template(
        calculation.opts,
        actor: calculation.context.actor,
        tenant: ash_query.to_tenant,
        args: calculation.context.arguments,
        context: calculation.context.source_context
      )

    records
    |> apply_transient_calculation_values(calculation, ash_query, [])
    |> run_calculate(
      calculation.module,
      opts,
      context,
      ash_query.resource,
      calculation.name,
      Ash.Context.to_opts(context)
    )
    |> case do
      :unknown ->
        Enum.map(records, fn _ ->
          nil
        end)

      result ->
        result
    end
  end

  defp run_calculate(records, module, opts, context, resource, calculation_name, run_opts) do
    with_trace(
      fn -> Ash.Resource.Calculation.calculate(module, records, opts, context) end,
      resource,
      calculation_name,
      run_opts
    )
  rescue
    e ->
      if Enum.any?(__STACKTRACE__, fn {m, f, a, meta} ->
           (m == module && f == :calculate && a == 3) || meta[:fake?]
         end) do
        reraise e, __STACKTRACE__
      else
        {stacktrace_before, stacktrace_after} =
          Enum.split_while(__STACKTRACE__, fn {module, function, arity, _meta} ->
            module != __MODULE__ && function == :run_calculate && arity == 4
          end)

        reraise e,
                stacktrace_before ++ [{module, :calculate, 3, [fake?: true]} | stacktrace_after]
      end
  end

  defp with_trace(callback, resource, calculation_name, opts) do
    short_name = Ash.Resource.Info.short_name(resource)
    tracer = opts[:tracer]

    Ash.Tracer.span :calculation,
                    fn ->
                      calculation_name =
                        if is_atom(calculation_name) do
                          to_string(calculation_name)
                        else
                          String.replace(inspect(calculation_name), ~r/[^a-zA-Z0-9_\-?]/, "")
                        end

                      "#{short_name}:calculation:#{calculation_name}"
                    end,
                    tracer do
      metadata = fn ->
        calculation_name =
          if is_atom(calculation_name) do
            to_string(calculation_name)
          else
            String.replace(inspect(calculation_name), ~r/[^a-zA-Z0-9_\-?]/, "")
          end

        %{
          resource: resource,
          resource_short_name: short_name,
          calculation: calculation_name,
          actor: opts[:actor],
          tenant: opts[:tenant],
          authorize?: opts[:authorize?]
        }
      end

      Ash.Tracer.telemetry_span [:ash, :calculation],
                                metadata,
                                skip?: !!opts[:initial_data] do
        Ash.Tracer.set_metadata(tracer, :action, metadata)
        callback.()
      end
    end
  end

  defp apply_transient_calculation_values(records, calculation, ash_query, path) do
    ash_query
    |> get_all_rewrites(calculation, path)
    |> rewrite(records)
  end

  @doc false
  # What a read loads for the dependencies of its calculations is kept on the records, under
  # a `{:__calc_dep__, _}` name, until the calculations have run. It is removed here, so that
  # the read returns only what was asked of it. A dependency of a calculation that does not
  # authorize what it loads is read without authorization, and would otherwise stay on a
  # record that an authorized read returns.
  #
  # A read removes what it added itself: the names that are in `query`, which it ran, and
  # not in `initial_query`, which it was given. What it was given under such a name is the
  # dependency of a calculation in the read that built that query. That read rewrites its
  # records from it after this one returns, and removes it in turn.
  def remove_dependencies(records, query, initial_query) do
    records
    |> remove_own_dependencies(query, initial_query)
    |> remove_loaded_dependencies(query, initial_query)
  end

  defp remove_own_dependencies(records, query, initial_query) do
    case own_dependency_names(query) -- own_dependency_names(initial_query) do
      [] -> records
      names -> update_records(records, &drop_dependencies(&1, names, false))
    end
  end

  # The dependencies that the read added to the queries of the relationships it loads, and
  # to what it loads through attributes, calculations and aggregates, are on the related
  # records and on those values.
  defp remove_loaded_dependencies(records, query, initial_query) do
    relationships =
      for {name, load} <- query.load || [],
          names = dependency_names(load) -- dependency_names(initial_query.load[name]),
          names != [] do
        {name, names}
      end

    load_throughs =
      for {kind, loads} <- query.load_through || %{},
          {name, load} <- loads,
          names =
            dependency_names(load) -- dependency_names(initial_query.load_through[kind][name]),
          names != [] do
        {load_through_location(query, kind, name), names}
      end

    if relationships == [] and load_throughs == [] do
      records
    else
      update_records(records, fn record ->
        record =
          Enum.reduce(relationships, record, fn {name, names}, record ->
            Map.update!(record, name, &drop_dependencies(&1, names, true))
          end)

        Enum.reduce(load_throughs, record, fn
          {{:field, name}, names}, record ->
            Map.update!(record, name, &drop_dependencies(&1, names, true))

          {{key, name}, names}, record ->
            case Map.fetch!(record, key) do
              %{^name => value} = values ->
                Map.put(record, key, Map.put(values, name, drop_dependencies(value, names, true)))

              _ ->
                record
            end
        end)
      end)
    end
  end

  defp load_through_location(_query, :attribute, name), do: {:field, name}

  defp load_through_location(query, :calculation, name) do
    case query.calculations[name] do
      %{load: load} when not is_nil(load) -> {:field, load}
      _ -> {:calculations, name}
    end
  end

  defp load_through_location(query, :aggregate, name) do
    case query.aggregates[name] do
      %{load: load} when not is_nil(load) -> {:field, load}
      _ -> {:aggregates, name}
    end
  end

  defp own_dependency_names(query) do
    for {{:__calc_dep__, _} = name, _} <- Enum.concat(query.calculations, query.aggregates) do
      name
    end
  end

  # Every dependency name in a query, or in a load statement, at any depth.
  defp dependency_names(%Ash.Query{} = query) do
    own_dependency_names(query) ++
      dependency_names(query.load) ++
      Enum.flat_map(query.load_through || %{}, fn {_kind, loads} ->
        Enum.flat_map(loads, fn {_name, load} -> dependency_names(load) end)
      end)
  end

  defp dependency_names(load) when is_list(load) do
    Enum.flat_map(load, fn
      {_name, {args, load}} when is_map(args) -> dependency_names(load)
      {_name, load} -> dependency_names(load)
      _ -> []
    end)
  end

  defp dependency_names(_), do: []

  defp update_records(records, fun) do
    Enum.map(records, fn
      %{calculations: _, aggregates: _} = record -> fun.(record)
      other -> other
    end)
  end

  @not_walked_for_dependencies [:__struct__, :__meta__, :__metadata__, :__order__]

  # Removes the dependencies with these names from a record, and with `deep?` from every
  # record in a value: in a list, a union, a map, and the fields of a record.
  defp drop_dependencies(%Ash.NotLoaded{} = value, _names, _deep?), do: value
  defp drop_dependencies(%Ash.ForbiddenField{} = value, _names, _deep?), do: value

  defp drop_dependencies(%Ash.Union{value: value} = union, names, deep?) do
    %{union | value: drop_dependencies(value, names, deep?)}
  end

  defp drop_dependencies(%struct{results: results} = page, names, deep?)
       when struct in [Ash.Page.Keyset, Ash.Page.Offset] do
    %{page | results: drop_dependencies(results, names, deep?)}
  end

  defp drop_dependencies(
         %{calculations: calculations, aggregates: aggregates} = record,
         names,
         deep?
       )
       when is_struct(record) and is_map(calculations) and is_map(aggregates) do
    record = %{
      record
      | calculations: Map.drop(calculations, names),
        aggregates: Map.drop(aggregates, names)
    }

    if deep? do
      Enum.reduce(Map.keys(record) -- @not_walked_for_dependencies, record, fn key, record ->
        case Map.fetch!(record, key) do
          value when is_list(value) or is_map(value) ->
            Map.put(record, key, drop_dependencies(value, names, true))

          _ ->
            record
        end
      end)
    else
      record
    end
  end

  defp drop_dependencies(value, _names, _deep?) when is_struct(value), do: value

  defp drop_dependencies(values, names, true) when is_list(values) do
    Enum.map(values, &drop_dependencies(&1, names, true))
  end

  defp drop_dependencies(values, names, true) when is_map(values) do
    Map.new(values, fn {key, value} -> {key, drop_dependencies(value, names, true)} end)
  end

  defp drop_dependencies(value, _names, _deep?), do: value

  def get_all_rewrites(ash_query, calculation, path) do
    Enum.flat_map(
      [:relationships, :calculations, :aggregates, :load_through],
      &get_rewrites(ash_query, calculation, path, &1)
    )
  end

  def rewrite([], records), do: records
  def rewrite(_rewrites, nil), do: nil
  def rewrite(_rewrites, []), do: []
  def rewrite(_, %Ash.NotLoaded{} = not_loaded), do: not_loaded
  def rewrite(_, %Ash.ForbiddenField{} = forbidden), do: forbidden

  def rewrite(rewrites, %struct{results: results} = page)
      when struct in [Ash.Page.Keyset, Ash.Page.Offset] do
    %{page | results: rewrite(results, rewrites)}
  end

  def rewrite(rewrites, record) when not is_list(record) do
    rewrites
    |> rewrite([record])
    |> Enum.at(0)
  end

  def rewrite(rewrites, [%resource{} | _] = records) do
    rewrites
    |> Enum.sort_by(fn
      {{path, _, _, _}, _} ->
        Enum.count(path)

      _ ->
        :infinity
    end)
    |> Enum.reduce(records, fn
      {:cleanup_field_auth, further_load}, records ->
        query =
          resource
          |> Ash.Query.load(further_load)

        Ash.Actions.Read.cleanup_field_auth(records, query, false)

      {{path, data, calc_name, calc_load}, source}, records when path != [] ->
        rewrite_at_path(records, {{path, data, calc_name, calc_load}, source})

      {{_, {:calc, to_name, to_load}, _, _}, source}, records ->
        if to_load do
          Enum.map(records, fn record ->
            case record do
              %Ash.NotLoaded{} ->
                record

              %Ash.ForbiddenField{} ->
                record

              nil ->
                record

              record ->
                Map.put(record, to_load, Map.get(record.calculations, source))
            end
          end)
        else
          Enum.map(records, fn record ->
            case record do
              %Ash.NotLoaded{} ->
                record

              %Ash.ForbiddenField{} ->
                record

              nil ->
                record

              record ->
                Map.update!(
                  record,
                  :calculations,
                  &Map.put(&1, to_name, Map.get(record.calculations, source))
                )
            end
          end)
        end

      {{_, {:agg, to_name, to_load}, _, _}, source}, records ->
        if to_load do
          Enum.map(records, fn record ->
            case record do
              %Ash.NotLoaded{} ->
                record

              %Ash.ForbiddenField{} ->
                record

              nil ->
                record

              record ->
                Map.put(record, to_load, Map.get(record.aggregates, source))
            end
          end)
        else
          Enum.map(records, fn record ->
            case record do
              %Ash.NotLoaded{} ->
                record

              %Ash.ForbiddenField{} ->
                record

              nil ->
                record

              record ->
                Map.update!(
                  record,
                  :aggregates,
                  &Map.put(&1, to_name, Map.get(record.aggregates, source))
                )
            end
          end)
        end

      {{path, {:rel, rel_name}, _, _}, source}, records ->
        records
        |> update_at_path(path, fn record ->
          Map.put(record, rel_name, Map.get(record.calculations, source))
        end)
    end)
  end

  defp rewrite_at_path(
         records,
         {{[{:attr, type, constraints, name} | rest], data, calc_name, calc_load}, source}
       ) do
    new_rewrites = [
      {{rest, data, calc_name, calc_load}, source}
    ]

    Enum.map(records, fn record ->
      Map.update!(record, name, &Ash.Type.rewrite(type, &1, new_rewrites, constraints))
    end)
  end

  defp rewrite_at_path(
         records,
         {{[{:rel, name} | rest], data, calc_name, calc_load}, source}
       ) do
    new_rewrites = [
      {{rest, data, calc_name, calc_load}, source}
    ]

    Enum.map(records, fn record ->
      Map.update!(record, name, &rewrite(new_rewrites, &1))
    end)
  end

  defp rewrite_at_path(
         records,
         {{[{:calc, type, constraints, name, load} | rest], data, calc_name, calc_load}, source}
       ) do
    new_rewrites = [
      {{rest, data, calc_name, calc_load}, source}
    ]

    if load do
      Enum.map(records, fn record ->
        Map.update!(record, load, &Ash.Type.rewrite(type, &1, new_rewrites, constraints))
      end)
    else
      Enum.map(records, fn record ->
        Map.update!(record, :calculations, fn calculations ->
          calculations
          |> Map.put_new(name, nil)
          |> Map.update!(name, &Ash.Type.rewrite(type, &1, new_rewrites, constraints))
        end)
      end)
    end
  end

  defp update_at_path(nil, [], _), do: nil
  defp update_at_path(%Ash.NotLoaded{} = value, _, _), do: value
  defp update_at_path(%Ash.ForbiddenField{} = value, _, _), do: value

  defp update_at_path(records, path, func) when is_list(records) do
    Enum.map(records, &update_at_path(&1, path, func))
  end

  defp update_at_path(record, [], func) do
    func.(record)
  end

  defp update_at_path(record, [key | rest], func) do
    Map.update!(record, key, &update_at_path(&1, rest, func))
  end

  defp load_through_calculation_rewrites(ash_query, calculation, path) do
    ash_query.load_through[:calculations]
    |> Kernel.||(%{})
    |> Enum.flat_map(fn {calc_name, further_load} ->
      through_calculation = ash_query.calculations[calc_name]

      if through_calculation && through_calculation.type do
        through_calculation.type
        |> Ash.Type.get_rewrites(further_load, calculation, path, calculation.constraints || [])
        |> Enum.map(fn
          {{path, rewrite_data, calc_name, calc_load}, source} ->
            {{path ++
                [
                  {:calc, through_calculation.type, through_calculation.constraints,
                   through_calculation.name, through_calculation.load}
                ], rewrite_data, calc_name, calc_load}, source}
        end)
      else
        []
      end
    end)
  end

  defp load_through_attribute_rewrites(ash_query, calculation, path) do
    ash_query.load_through[:attribute]
    |> Kernel.||(%{})
    |> Enum.flat_map(fn {attr_name, further_load} ->
      attr = Ash.Resource.Info.attribute(ash_query.resource, attr_name)

      attr.type
      |> Ash.Type.get_rewrites(further_load, calculation, path, attr.constraints)
      |> Enum.map(fn {{path, rewrite_data, calc_name, calc_load}, source} ->
        {{path ++ [{:attr, attr.type, attr.constraints, attr.name}], rewrite_data, calc_name,
          calc_load}, source}
      end)
    end)
  end

  defp get_rewrites(ash_query, calculation, path, :load_through) do
    load_through_calculation_rewrites(ash_query, calculation, path) ++
      load_through_attribute_rewrites(ash_query, calculation, path)
  end

  defp get_rewrites(ash_query, calculation, path, :relationships) do
    ash_query.load
    |> Enum.flat_map(fn
      {name, []} ->
        relationship = Ash.Resource.Info.relationship(ash_query.resource, name)

        if Ash.Resource.Calculation.strict_loads?(calculation.module) do
          []
        else
          query = Ash.Query.new(relationship.destination)

          query
          |> get_all_rewrites(calculation, path)
          |> Enum.map(fn {{path, data, calc_name, calc_load}, source} ->
            {{[{:rel, name} | path], data, calc_name, calc_load}, source}
          end)
        end

      {name, query} ->
        nested_rewrites = query |> get_all_rewrites(calculation, path)

        nested_rewrites
        |> Enum.map(fn {{path, data, calc_name, calc_load}, source} ->
          {{[{:rel, name} | path], data, calc_name, calc_load}, source}
        end)
    end)
    |> Enum.concat(load_relationship_rewrites(ash_query, calculation, path))
  end

  defp get_rewrites(ash_query, calculation, path, key) do
    calc_name = calculation.name
    calc_load = calculation.load

    ash_query
    |> Kernel.||(%{})
    |> Map.get(key, %{})
    |> Enum.flat_map(fn {_, calculation} ->
      case calculation.name do
        {:__calc_dep__, values} = source ->
          Enum.flat_map(values, fn
            {^path, {_, _, _}, ^calc_name, ^calc_load} = rewrite ->
              [{rewrite, source}]

            {^path, {:rel, name}, ^calc_name, ^calc_load} = rewrite ->
              [
                {rewrite, source}
                | get_all_rewrites(
                    calculation.opts[:query],
                    calculation,
                    path
                  )
                  |> Enum.map(fn {{path, data, calc_name, calc_load}, source} ->
                    {{[{:rel, name} | path], data, calc_name, calc_load}, source}
                  end)
              ]

            _ ->
              []
          end)

        _ ->
          []
      end
    end)
  end

  defp load_relationship_rewrites(ash_query, top_calculation, path) do
    ash_query.calculations
    |> Enum.filter(fn {_calc_name, calculation} ->
      calculation.module == Ash.Resource.Calculation.LoadRelationship &&
        match?({:__calc_dep__, _}, calculation.name)
    end)
    |> Enum.flat_map(fn {_calc_name, calculation} ->
      get_all_rewrites(
        calculation.opts[:query],
        top_calculation,
        path
      )
      |> Enum.map(fn {{path, data, calc_name, calc_load}, source} ->
        {{[{:rel, calculation.opts[:relationship]} | path], data, calc_name, calc_load}, source}
      end)
    end)
  end

  # TODO: This currently must assume that all relationship loads are different if
  # authorize?: true, because the policies have not yet been applied.

  def split_and_load_calculations(
        domain,
        ash_query,
        missing_pkeys?,
        initial_data,
        reuse_values?,
        authorize?
      ) do
    can_expression_calculation? =
      !missing_pkeys? &&
        Ash.DataLayer.data_layer_can?(ash_query.resource, :expression_calculation)

    ash_query =
      Enum.reduce(ash_query.calculations, ash_query, fn {_name, calc}, ash_query ->
        load_calculation_requirements(
          domain,
          ash_query,
          calc,
          can_expression_calculation?,
          initial_data,
          reuse_values?,
          authorize?
        )
      end)

    if ash_query.valid? do
      ash_query.calculations
      |> Map.values()
      |> Enum.reduce_while({:ok, [], [], ash_query}, fn calculation,
                                                        {:ok, in_query, at_runtime, ash_query} ->
        if Ash.Resource.Calculation.has_expression?(calculation.module) do
          expression =
            calculation.opts
            |> Ash.Expr.fill_template(
              actor: calculation.context.actor,
              tenant: ash_query.to_tenant,
              args: calculation.context.arguments,
              context: calculation.context.source_context
            )
            |> then(
              &Ash.Resource.Calculation.expression(calculation.module, &1, calculation.context)
            )
            |> Ash.Expr.fill_template(
              actor: calculation.context.actor,
              tenant: ash_query.to_tenant,
              args: calculation.context.arguments,
              context: calculation.context.source_context
            )

          expression =
            case Ash.Filter.hydrate_refs(expression, %{
                   resource: ash_query.resource,
                   public?: false,
                   source_context: ash_query.context
                 }) do
              {:ok, hydrated} ->
                Ash.Actions.Read.add_calc_context_to_filter(
                  hydrated,
                  calculation.context.actor,
                  calculation.context.authorize?,
                  calculation.context.tenant,
                  calculation.context.tracer,
                  domain,
                  ash_query.resource,
                  parent_stack: Ash.Actions.Read.parent_stack_from_context(ash_query.context),
                  source_context: ash_query.context
                )

              _ ->
                expression
            end

          case try_evaluate(
                 expression,
                 ash_query.resource,
                 calculation,
                 initial_data,
                 reuse_values?
               ) do
            {:ok, new_calculation} ->
              {:cont, {:ok, in_query, [new_calculation | at_runtime], ash_query}}

            _ ->
              if can_expression_calculation? do
                case should_be_in_expression?(calculation, expression, ash_query) do
                  {:ok, true} ->
                    {:cont, {:ok, [calculation | in_query], at_runtime, ash_query}}

                  {:ok, false} ->
                    {:cont, {:ok, in_query, [calculation | at_runtime], ash_query}}

                  {:error, error} ->
                    {:halt, {:error, error}}
                end
              else
                if Ash.Resource.Calculation.has_calculate?(calculation.module) do
                  {:cont, {:ok, in_query, [calculation | at_runtime], ash_query}}
                else
                  {:cont,
                   {:ok, in_query,
                    [
                      %{
                        calculation
                        | module: Ash.Resource.Calculation.RuntimeExpression,
                          opts: [expr: expression],
                          required_loads: [],
                          select: []
                      }
                      | at_runtime
                    ], ash_query}}
                end
              end
          end
        else
          {:cont, {:ok, in_query, [calculation | at_runtime], ash_query}}
        end
      end)
    else
      {:error, ash_query}
    end
  end

  defp try_evaluate(
         expression,
         resource,
         calculation,
         {:ok, initial_data},
         reuse_values?
       ) do
    refs =
      expression
      |> Ash.Filter.list_refs(false, false, true, true)

    if reuse_values? do
      Enum.all?(refs, fn ref ->
        # consider doing `lists: :any`?
        Ash.Resource.loaded?(initial_data, ref.relationship_path ++ [ref.attribute],
          strict?: true,
          type: :request
        )
      end)
    else
      refs == []
    end
    |> if do
      if reuse_values? && calculation.module != Ash.Resource.Calculation.Expression &&
           Ash.Resource.Calculation.has_calculate?(calculation.module) do
        {:ok, calculation}
      else
        expression =
          Ash.Expr.fill_template(expression, context: calculation.context.source_context)

        Enum.reduce_while(initial_data, {:ok, []}, fn record, {:ok, results} ->
          case Ash.Expr.eval(expression,
                 record: record,
                 resource: resource,
                 unknown_on_unknown_refs?: true
               ) do
            {:ok, result} ->
              {:cont, {:ok, [result | results]}}

            _ ->
              {:halt, :error}
          end
        end)
        |> case do
          {:ok, values} ->
            {:ok,
             %{
               calculation
               | module: Ash.Resource.Calculation.Literal,
                 opts: [value: Enum.reverse(values), precomputed?: true],
                 required_loads: [],
                 select: []
             }}

          _ ->
            :error
        end
      end
    end
  end

  defp try_evaluate(expression, resource, calculation, _, _) do
    expression = Ash.Expr.fill_template(expression, context: calculation.context.source_context)

    case Ash.Expr.eval(expression,
           resource: resource,
           unknown_on_unknown_refs?: true
         ) do
      {:ok, result} ->
        {:ok,
         %{
           calculation
           | module: Ash.Resource.Calculation.Literal,
             opts: [value: result],
             required_loads: [],
             select: []
         }}

      _ ->
        :error
    end
  end

  @doc false
  def map_without_calc_deps(calculations) do
    Enum.reduce(calculations, %{}, fn
      {{:__calc_dep__, _}, _}, acc ->
        acc

      {{:__ash_runtime_sort__, _}, _}, acc ->
        acc

      {name, calculation}, acc ->
        Map.put(acc, name, calculation)
    end)
  end

  defp should_be_in_expression?(calculation, expression \\ nil, ash_query) do
    if Ash.Resource.Calculation.has_expression?(calculation.module) do
      case Map.fetch(calculation.context, :should_be_in_expression?) do
        {:ok, value} ->
          {:ok, value}

        :error ->
          expression =
            expression ||
              calculation.opts
              |> then(
                &Ash.Resource.Calculation.expression(calculation.module, &1, calculation.context)
              )
              |> Ash.Expr.fill_template(
                actor: calculation.context.actor,
                tenant: ash_query.to_tenant,
                args: calculation.context.arguments,
                context: calculation.context.source_context
              )

          expression
          |> Ash.Filter.hydrate_refs(%{
            resource: ash_query.resource,
            public?: false,
            source_context: ash_query.context
          })
          |> case do
            {:ok, expression} ->
              expression =
                Ash.Actions.Read.add_calc_context_to_filter(
                  expression,
                  calculation.context.actor,
                  calculation.context.authorize?,
                  calculation.context.tenant,
                  calculation.context.tracer,
                  ash_query.domain,
                  ash_query.resource,
                  parent_stack: Ash.Actions.Read.parent_stack_from_context(ash_query.context),
                  source_context: ash_query.context
                )

              unstable_refs = Ash.Filter.unstable_storage_refs(expression)

              case Enum.find(unstable_refs, &opaque_storage?/1) do
                nil ->
                  in_data_layer? =
                    expression
                    |> Ash.Filter.used_calculations(ash_query.resource, :*)
                    |> Enum.all?(fn %{module: module} ->
                      Ash.Resource.Calculation.has_expression?(module)
                    end)

                  {:ok, in_data_layer? && unstable_refs == []}

                ref ->
                  {:error,
                   Ash.Error.Query.InvalidExpression.exception(
                     expression: expression,
                     message:
                       "#{ref.attribute.name} cannot be referenced, except in is_nil checks, " <>
                         "because its values cannot be read"
                   )}
              end

            {:error, error} ->
              {:error,
               Ash.Error.to_ash_error(error, nil,
                 bread_crumbs: ["Building expression for calculation: #{inspect(calculation)}"]
               )}
          end
      end
    else
      {:ok, false}
    end
  end

  defp opaque_storage?(%{attribute: %{type: type, constraints: constraints}}),
    do: Ash.Type.storage_stability(type, constraints) == :opaque

  defp load_calculation_requirements(
         domain,
         query,
         calculation,
         can_expression_calculation?,
         initial_data,
         reuse_values?,
         authorize?,
         calc_path \\ [],
         relationship_path \\ [],
         checked_calculations \\ []
       ) do
    if {calculation.module, calculation.opts} in checked_calculations do
      query
    else
      has_expression? = Ash.Resource.Calculation.has_expression?(calculation.module)

      should_be_in_expression_result =
        if has_expression? do
          should_be_in_expression?(calculation, query)
        else
          {:ok, false}
        end

      case should_be_in_expression_result do
        {:error, error} ->
          Ash.Query.add_error(query, error)

        {:ok, true} ->
          Map.update!(query, :calculations, fn calculations ->
            Map.update!(calculations, calculation.name, fn calc ->
              Map.update!(calc, :context, fn context ->
                Map.put(context, :should_be_in_expression?, true)
              end)
            end)
          end)

        {:ok, false} ->
          query =
            if has_expression? do
              Map.update!(query, :calculations, fn calculations ->
                Map.update!(calculations, calculation.name, fn calc ->
                  Map.update!(calc, :context, fn context ->
                    Map.put(context, :should_be_in_expression?, false)
                  end)
                end)
              end)
            else
              query
            end

          checked_calculations = [{calculation.module, calculation.opts} | checked_calculations]

          calculation.required_loads
          |> List.wrap()
          |> Enum.concat(List.wrap(calculation.select))
          |> do_load_calculation_requirements(
            domain,
            query,
            calculation.name,
            calculation.name,
            calculation.load,
            calc_path,
            Ash.Resource.Calculation.strict_loads?(calculation.module),
            relationship_path,
            can_expression_calculation?,
            checked_calculations,
            initial_data,
            reuse_values?,
            authorize?,
            authorize? && calculation.authorize?
          )
      end
    end
  end

  # `calc_name`/`calc_load`/`calc_path` identify the top level calculation for rewrites,
  # `dep_source` is the calculation in `query` that depends on the requirements, if any.
  # `authorize_relationships?` is set for calculations with `authorize?: true`, whose
  # relationship dependencies are loaded with authorization.
  defp do_load_calculation_requirements(
         requirements,
         domain,
         query,
         calc_name,
         dep_source,
         calc_load,
         calc_path,
         strict_loads?,
         relationship_path,
         can_expression_calculation?,
         checked_calculations,
         initial_data,
         reuse_values?,
         authorize?,
         authorize_relationships?
       ) do
    requirements
    |> Enum.map(fn
      {key, value} ->
        {key, value}

      key ->
        {key, []}
    end)
    |> Enum.reduce(
      query,
      &load_single_calculation_dependency(
        &1,
        &2,
        domain,
        calc_name,
        dep_source,
        calc_load,
        calc_path,
        strict_loads?,
        relationship_path,
        can_expression_calculation?,
        checked_calculations,
        initial_data,
        reuse_values?,
        authorize?,
        authorize_relationships?
      )
    )
  end

  defp load_single_calculation_dependency(
         {load, further},
         query,
         domain,
         calc_name,
         dep_source,
         calc_load,
         calc_path,
         strict_loads?,
         relationship_path,
         can_expression_calculation?,
         checked_calculations,
         initial_data,
         reuse_values?,
         authorize?,
         authorize_relationships?
       ) do
    cond do
      match?(%Ash.Query.Calculation{}, load) ->
        load_depended_on_calc(
          query,
          load,
          further,
          domain,
          calc_name,
          dep_source,
          calc_load,
          calc_path,
          relationship_path,
          can_expression_calculation?,
          checked_calculations,
          initial_data,
          strict_loads?,
          reuse_values?,
          authorize?,
          authorize_relationships?
        )

      match?(%Ash.Query.Aggregate{}, load) ->
        if loaded_and_reusable?(initial_data, relationship_path, load, reuse_values?) do
          query
        else
          aggregate = load

          # What the aggregate is loaded through goes under the name it has in this query.
          merge_load_through = fn query, load_type, name ->
            do_merge_load_through(
              query,
              further,
              load_type,
              name,
              aggregate.type,
              aggregate.constraints,
              domain,
              calc_name,
              calc_load,
              calc_path,
              relationship_path,
              initial_data,
              strict_loads?,
              reuse_values?,
              authorize?,
              authorize_relationships?
            )
          end

          case find_equivalent_aggregate(query, aggregate, authorize?) do
            {:ok, equivalent_aggregate} ->
              if equivalent_aggregate.load == aggregate.load and
                   equivalent_aggregate.name == aggregate.name do
                merge_load_through.(query, :aggregate, aggregate.name)
              else
                new_calc_name =
                  {:__calc_dep__,
                   [
                     {calc_path, {:agg, equivalent_aggregate.name, equivalent_aggregate.load},
                      calc_name, calc_load}
                   ]}

                Ash.Query.calculate(
                  query,
                  new_calc_name,
                  equivalent_aggregate.type,
                  {Ash.Resource.Calculation.FetchAgg,
                   load: equivalent_aggregate.name, name: equivalent_aggregate.load},
                  %{},
                  equivalent_aggregate.constraints,
                  equivalent_aggregate.context
                )
                |> merge_load_through.(:calculation, new_calc_name)
                |> add_calculation_dependency(dep_source, new_calc_name)
              end

            :error ->
              new_agg =
                if query.aggregates[aggregate.name] do
                  %{
                    aggregate
                    | name:
                        {:__calc_dep__,
                         [
                           {calc_path, {:agg, aggregate.name, aggregate.load}, calc_name,
                            calc_load}
                         ]},
                      load: nil
                  }
                else
                  aggregate
                end

              query
              |> Ash.Query.load(new_agg, strict?: strict_loads?)
              |> merge_load_through.(:aggregate, new_agg.name)
          end
        end

      attr = Ash.Resource.Info.attribute(query.resource, load) ->
        depended_on_fields = query.context[:private][:depended_on_fields] || []

        query =
          Ash.Query.set_context(query, %{
            private: %{depended_on_fields: [attr.name | depended_on_fields]}
          })

        query
        |> Ash.Query.ensure_selected(attr.name)
        |> do_merge_load_through(
          further,
          :attribute,
          attr.name,
          attr.type,
          attr.constraints,
          domain,
          calc_name,
          calc_load,
          calc_path,
          relationship_path,
          initial_data,
          strict_loads?,
          reuse_values?,
          authorize?,
          authorize_relationships?
        )

      agg = Ash.Resource.Info.aggregate(query.resource, load) ->
        if loaded_and_reusable?(initial_data, relationship_path, load, reuse_values?) do
          query
        else
          Ash.Query.load(query, agg.name, strict?: strict_loads?)
        end

      resource_calculation = Ash.Resource.Info.calculation(query.resource, load) ->
        {args, load_through} =
          case further do
            {args, load_through} ->
              {args, load_through}

            args ->
              {args, nil}
          end

        {name, load} =
          cond do
            Keyword.keyword?(args) ->
              case Keyword.fetch(args, :as) do
                {:ok, value} ->
                  {value, nil}

                :error ->
                  {resource_calculation.name, resource_calculation.name}
              end

            is_map(args) ->
              case Map.fetch(args, :as) do
                {:ok, value} ->
                  {value, nil}

                :error ->
                  {resource_calculation.name, resource_calculation.name}
              end

            true ->
              {resource_calculation.name, resource_calculation.name}
          end

        case Ash.Query.Calculation.from_resource_calculation(query.resource, resource_calculation,
               args: Map.new(args),
               source_context: query.context
             ) do
          {:ok, calculation} ->
            calculation = %{calculation | load: load, name: name}

            calculation =
              Ash.Query.select_and_load_calc(
                resource_calculation,
                %{calculation | load: load, calc_name: resource_calculation.name},
                query
              )

            load_single_calculation_dependency(
              {calculation, load_through},
              query,
              domain,
              calc_name,
              dep_source,
              calc_load,
              calc_path,
              strict_loads?,
              relationship_path,
              can_expression_calculation?,
              checked_calculations,
              initial_data,
              reuse_values?,
              authorize?,
              authorize_relationships?
            )

          {:error, error} ->
            Ash.Query.add_error(query, :load, error)
        end

      relationship = Ash.Resource.Info.relationship(query.resource, load) ->
        query = Ash.Query.ensure_selected(query, relationship.source_attribute)

        further = to_loaded_query(relationship.destination, further, strict_loads?)

        # We can't know how a relationship that is already loaded was authorized
        reusable? =
          !authorize_relationships? &&
            loaded_and_reusable?(initial_data, relationship_path, relationship, reuse_values?)

        if reusable? do
          case query.load[relationship.name] do
            nil ->
              related_query =
                relationship.destination
                |> Ash.Query.set_context(%{private: %{lazy?: true, reuse_values?: reuse_values?}})
                |> Ash.Query.select([])
                |> merge_query_load(
                  further,
                  relationship.domain || domain,
                  calc_path,
                  calc_name,
                  calc_load,
                  relationship_path ++ [relationship.name],
                  initial_data,
                  strict_loads?,
                  reuse_values?,
                  authorize?,
                  authorize_relationships?
                )

              Ash.Query.load(query, [{relationship.name, related_query}], strict?: strict_loads?)

            related_query ->
              merged_query =
                merge_query_load(
                  related_query,
                  further,
                  relationship.domain || domain,
                  calc_path,
                  calc_name,
                  calc_load,
                  relationship_path ++ [relationship.name],
                  initial_data,
                  strict_loads?,
                  reuse_values?,
                  authorize?,
                  authorize_relationships?
                )

              # A dependency that cannot be merged into the load reads on its own.
              if merged_query.valid? do
                Ash.Query.load(query, [{relationship.name, merged_query}], strict?: strict_loads?)
              else
                add_new_relationship_calc(
                  relationship,
                  query,
                  domain,
                  calc_name,
                  dep_source,
                  calc_load,
                  calc_path,
                  strict_loads?,
                  relationship_path,
                  initial_data,
                  reuse_values?,
                  further,
                  authorize_relationships?
                )
              end
          end
        else
          current_load = query.load[relationship.name]

          # The dependency can use the query's own load of the relationship when that load reads
          # what the dependency would: both unauthorized, or both authorized for the same actor
          # because the calculation is `authorize?: true`. A trusted calculation in an
          # authorized query reads on its own, and sees records the actor cannot.
          same_read? =
            current_load &&
              if authorize? do
                authorize_relationships? &&
                  !loaded_on_records?(initial_data, relationship_path ++ [relationship.name]) &&
                  same_authorized_read?(current_load, further)
              else
                compatible_relationships?(current_load, further)
              end

          merged_load =
            if same_read? do
              merge_query_load(
                current_load,
                further,
                relationship.domain || domain,
                calc_path,
                calc_name,
                calc_load,
                relationship_path ++ [relationship.name],
                initial_data,
                strict_loads?,
                reuse_values?,
                authorize?,
                authorize_relationships?
              )
            end

          cond do
            # An unauthorized load takes on what the dependency needs.
            merged_load && merged_load.valid? && !authorize? ->
              %{query | load: Keyword.put(query.load, relationship.name, merged_load)}

            # An authorized load is the actor's, and stays as it is: the dependency uses it only
            # if it already has all the dependency needs, so that merging changes nothing.
            merged_load && merged_load.valid? &&
                unchanged?(
                  with_default_select(current_load, relationship),
                  with_default_select(merged_load, relationship)
                ) ->
              query

            # Any other dependency, also one that cannot be merged into the load, reads on its
            # own.
            current_load || authorize? ->
              add_new_relationship_calc(
                relationship,
                query,
                domain,
                calc_name,
                dep_source,
                calc_load,
                calc_path,
                strict_loads?,
                relationship_path,
                initial_data,
                reuse_values?,
                further,
                authorize_relationships?
              )

            true ->
              Ash.Query.load(query, [{relationship.name, further}], strict?: strict_loads?)
          end
        end

      true ->
        raise "unknown load for #{inspect(query)}: #{inspect(load)}"
    end
  end

  defp add_new_relationship_calc(
         relationship,
         query,
         domain,
         calc_name,
         dep_source,
         calc_load,
         calc_path,
         strict_loads?,
         relationship_path,
         initial_data,
         reuse_values?,
         further,
         authorize_relationships?
       ) do
    # Authorized and unauthorized loads of the same relationship can't share results. Whether
    # authorizing a load changes it can't be told from the query: a relationship's own filter
    # and sort, the read action it uses, the types of the attributes it selects and what is
    # loaded on it can all reach a resource with read or field policies. So a calculation with
    # `authorize? true` always loads its relationships with authorization.
    authorize? = authorize_relationships?

    {type, constraints} =
      case relationship.cardinality do
        :many -> {{:array, :struct}, items: [instance_of: relationship.destination]}
        :one -> {:struct, instance_of: relationship.destination}
      end

    # A dependency joins another dependency's read of the relationship if the two can be merged,
    # and reads on its own if not.
    case Enum.find_value(query.calculations, fn {key, existing_calculation} ->
           if existing_calculation.module == Ash.Resource.Calculation.LoadRelationship &&
                existing_calculation.opts[:relationship] == relationship.name &&
                existing_calculation.opts[:opts][:authorize?] == authorize? &&
                compatible_relationships?(existing_calculation.opts[:query], further) &&
                match?(%{name: {:__calc_dep__, _}}, existing_calculation) do
             merged_query =
               merge_query_load(
                 existing_calculation.opts[:query],
                 further,
                 relationship.domain || domain,
                 calc_path,
                 calc_name,
                 calc_load,
                 relationship_path ++ [relationship.name],
                 initial_data,
                 strict_loads?,
                 reuse_values?,
                 # must match how `LoadRelationship` reads the query, or the merged
                 # calculations get their requirements loaded twice, in two different ways
                 authorize?,
                 authorize?
               )

             if merged_query.valid?, do: {key, existing_calculation, merged_query}
           end
         end) do
      nil ->
        new_calc_name =
          {:__calc_dep__,
           [
             {calc_path, {:rel, relationship.name}, calc_name, calc_load}
           ]}

        query
        |> Ash.Query.calculate(
          new_calc_name,
          type,
          {
            Ash.Resource.Calculation.LoadRelationship,
            relationship: relationship.name,
            query: further,
            opts: [authorize?: authorize?],
            domain: relationship.domain || domain
          },
          %{},
          constraints
        )
        |> add_calculation_dependency(dep_source, new_calc_name)

      {key, existing_calculation, merged_query} ->
        new_calculation =
          existing_calculation
          |> Map.update!(:opts, &Keyword.put(&1, :query, merged_query))
          |> Map.update!(:name, fn {:__calc_dep__, paths} ->
            {:__calc_dep__,
             [{calc_path, {:rel, relationship.name}, calc_name, calc_load} | paths]}
          end)

        query
        |> rename_and_replace_calculation(key, new_calculation)
        |> add_calculation_dependency(dep_source, new_calculation.name)
    end
  end

  defp rename_and_replace_calculation(query, current_key, new_calc) do
    new_calculations =
      query.calculations
      |> Map.delete(current_key)
      |> Map.put(new_calc.name, new_calc)

    new_load_through =
      if query.load_through[:calculation][current_key] do
        Map.update!(query.load_through, :calculation, fn load_through_calcs ->
          load_through_calcs
          |> Map.delete(current_key)
          |> Map.put(new_calc, load_through_calcs[current_key])
        end)
      else
        query.load_through
      end

    %{query | calculations: new_calculations, load_through: new_load_through}
    |> Map.update!(:context, fn context ->
      Map.update(context, :calculation_dependencies, %{}, fn calculation_dependencies ->
        Map.new(calculation_dependencies, fn {key, value} ->
          new_key =
            if key == current_key do
              new_calc.name
            else
              key
            end

          {new_key,
           MapSet.new(value, fn depends_on ->
             if depends_on == current_key do
               new_calc.name
             else
               depends_on
             end
           end)}
        end)
      end)
    end)
  end

  defp load_depended_on_calc(
         query,
         calculation,
         further,
         domain,
         calc_name,
         dep_source,
         calc_load,
         calc_path,
         relationship_path,
         can_expression_calculation?,
         checked_calculations,
         initial_data,
         strict_loads?,
         reuse_values?,
         authorize?,
         authorize_relationships?
       ) do
    if loaded_and_reusable?(initial_data, relationship_path, calculation, reuse_values?) do
      do_merge_load_through(
        query,
        further,
        :calculation,
        calculation.name,
        calculation.type,
        calculation.constraints,
        domain,
        calc_name,
        calc_load,
        calc_path,
        relationship_path,
        initial_data,
        strict_loads?,
        reuse_values?,
        authorize?,
        authorize_relationships?
      )
    else
      renamed_calc_name =
        {:__calc_dep__,
         [{calc_path, {:calc, calculation.name, calculation.load}, calc_name, calc_load}]}

      case find_equivalent_calculation(query, calculation, authorize?) do
        {:ok, equivalent_calculation} ->
          # the equivalent calculation may be this same dependency, already added and renamed
          if (equivalent_calculation.load == calculation.load and
                equivalent_calculation.name == calculation.name) or
               equivalent_calculation.name == renamed_calc_name do
            query =
              do_merge_load_through(
                query,
                further,
                :calculation,
                equivalent_calculation.name,
                equivalent_calculation.type,
                equivalent_calculation.constraints,
                domain,
                calc_name,
                calc_load,
                calc_path,
                relationship_path,
                initial_data,
                strict_loads?,
                reuse_values?,
                authorize?,
                authorize_relationships?
              )

            add_calculation_dependency(query, dep_source, equivalent_calculation.name)
          else
            # The dependent reads the renamed calculation, so what it loads through goes there,
            # and the equivalent calculation the query already has is left as it is.
            query
            |> Ash.Query.calculate(
              renamed_calc_name,
              equivalent_calculation.type,
              {Ash.Resource.Calculation.FetchCalc,
               load: equivalent_calculation.load && equivalent_calculation.name,
               name: equivalent_calculation.load || equivalent_calculation.name},
              equivalent_calculation.context.arguments,
              equivalent_calculation.constraints,
              equivalent_calculation.context
            )
            |> do_merge_load_through(
              further,
              :calculation,
              renamed_calc_name,
              equivalent_calculation.type,
              equivalent_calculation.constraints,
              domain,
              calc_name,
              calc_load,
              calc_path,
              relationship_path,
              initial_data,
              strict_loads?,
              reuse_values?,
              authorize?,
              authorize_relationships?
            )
            |> add_calculation_dependency(dep_source, renamed_calc_name)
            |> add_calculation_dependency(renamed_calc_name, equivalent_calculation.name)
          end

        :error ->
          new_calculation =
            if query.calculations[calculation.name] do
              %{
                calculation
                | name: renamed_calc_name,
                  load: nil
              }
            else
              calculation
            end

          # Only a dependent outside this read, one with no `dep_source`, is given what it loads
          # through a calculation. A calculation that runs after the data layer's read is loaded
          # through too late for a dependent in this read to see it. One that the data layer runs
          # is loaded through in time, but its dependent is not given it yet either.
          further = if dep_source, do: nil, else: further

          query =
            query
            |> Ash.Query.load(new_calculation, strict?: strict_loads?)
            |> do_merge_load_through(
              further,
              :calculation,
              new_calculation.name,
              new_calculation.type,
              new_calculation.constraints,
              domain,
              calc_name,
              calc_load,
              calc_path,
              relationship_path,
              initial_data,
              strict_loads?,
              reuse_values?,
              authorize?,
              authorize_relationships?
            )

          case should_be_in_expression?(new_calculation, query) do
            {:error, error} ->
              Ash.Query.add_error(query, error)

            {:ok, should_be_in_expression?} ->
              new_calculation =
                if should_be_in_expression? do
                  new_calculation
                else
                  query.calculations[new_calculation.name]
                end

              domain
              |> load_calculation_requirements(
                query,
                new_calculation,
                can_expression_calculation?,
                initial_data,
                reuse_values?,
                authorize?,
                calc_path,
                relationship_path,
                checked_calculations
              )
              |> add_calculation_dependency(dep_source, new_calculation.name)
          end
      end
    end
  end

  defp do_merge_load_through(
         query,
         further,
         load_type,
         name,
         type,
         constraints,
         domain,
         calc_name,
         calc_load,
         calc_path,
         relationship_path,
         initial_data,
         strict_loads?,
         reuse_values?,
         authorize?,
         authorize_relationships?
       ) do
    case Map.fetch(
           query.load_through[load_type] || %{},
           name
         ) do
      :error ->
        if further in [nil, []] do
          query
        else
          load_through =
            query.load_through
            |> Map.put_new(load_type, %{})
            |> Map.update!(
              load_type,
              &Map.put(&1, name, further)
            )

          %{query | load_through: load_through}
        end

      {:ok, value} ->
        case merge_load_through(
               value || [],
               further || [],
               type,
               constraints,
               domain,
               calc_name,
               calc_load,
               calc_path,
               relationship_path,
               initial_data,
               strict_loads?,
               reuse_values?,
               authorize?,
               authorize_relationships?
             ) do
          {:ok, merged} ->
            load_through = Map.update!(query.load_through, load_type, &Map.put(&1, name, merged))

            %{query | load_through: load_through}

          {:error, error} ->
            Ash.Query.add_error(query, :load, error)
        end
    end
  end

  defp loaded_and_reusable?({:ok, initial_data}, relationship_path, calculation, true) do
    Ash.Resource.loaded?(initial_data, relationship_path ++ [calculation], type: :request)
  end

  defp loaded_and_reusable?(_initial_data, _relationship_path, _calculation, false) do
    false
  end

  # A relationship the records already have may be kept as it is (`lazy?`) or have its values
  # reused (`reuse_values?`), so a load of it can't be shown to be the actor's own read.
  defp loaded_on_records?({:ok, records}, path),
    do: Ash.Resource.loaded?(records, path, lists: :any)

  defp loaded_on_records?(:error, _path), do: false

  defp add_calculation_dependency(query, nil, _dest), do: query

  defp add_calculation_dependency(query, source, dest) do
    %{
      query
      | context:
          query.context
          |> Map.put_new(:calculation_dependencies, %{})
          |> Map.update!(:calculation_dependencies, fn deps ->
            Map.update(deps, source, MapSet.new([dest]), &MapSet.put(&1, dest))
          end)
    }
  end

  defp find_equivalent_calculation(query, calculation, authorize?) do
    reusable? =
      if authorize? && Ash.Resource.Calculation.has_expression?(calculation.module) do
        Ash.Resource.Calculation.expression(
          calculation.module,
          calculation.opts,
          calculation.context
        )
        |> Ash.Filter.list_refs(false, false, true, true)
        |> Enum.any?(&(&1.relationship_path != []))
        |> Kernel.not()
      else
        true
      end

    if reusable? do
      Enum.find_value(query.calculations, :error, fn {_, other_calc} ->
        if other_calc.module == calculation.module and other_calc.opts == calculation.opts and
             other_calc.context.arguments == calculation.context.arguments do
          {:ok, other_calc}
        end
      end)
    else
      :error
    end
  end

  defp find_equivalent_aggregate(query, agg, authorize?) do
    if !authorize? || match?({:__calc_dep__, _}, agg.name) do
      Enum.find_value(query.aggregates, :error, fn {_, other_agg} ->
        if other_agg == agg do
          {:ok, other_agg}
        end
      end)
    else
      :error
    end
  end

  defp compatible_relationships?(left, right) do
    # use this?
    # Ash.Query.equivalent_to?(left, right.filter) and
    left.resource == right.resource and
      left.filter == right.filter and
      left.sort == right.sort
  end

  # The fields a dependency's merge into a load may change: `unchanged?/2` checks that it did not,
  # and `read_context/1` what the context may differ in.
  @merged_fields [:load, :calculations, :aggregates, :load_through, :select, :context]

  # Two authorized reads by the same actor return the same records only if they are the same
  # read: every field but the merged ones is equal, and neither query is invalid. A field added to
  # `Ash.Query` later keeps two loads apart until it is listed above.
  defp same_authorized_read?(left, right) do
    left.valid? and right.valid? and
      Map.drop(Map.from_struct(left), @merged_fields) ==
        Map.drop(Map.from_struct(right), @merged_fields) and
      read_context(left) == read_context(right)
  end

  # Whether merging a dependency into a load left the load as it was, all the way down. A
  # difference this does not know about counts as a change, which costs a second read. Equal parts
  # are not walked, so what they hold, such as an actor or an improper list, does not matter.
  defp unchanged?(same, same), do: true

  defp unchanged?(%Ash.Query{} = load, %Ash.Query{} = merged),
    do: unchanged?(comparable_query(load), comparable_query(merged))

  defp unchanged?(%{} = left, %{} = right) when map_size(left) == map_size(right) do
    Enum.all?(Map.keys(left), fn key ->
      is_map_key(right, key) and unchanged?(Map.fetch!(left, key), Map.fetch!(right, key))
    end)
  end

  defp unchanged?([left | lefts], [right | rights]),
    do: unchanged?(left, right) and unchanged?(lefts, rights)

  defp unchanged?(left, right) when is_tuple(left) and is_tuple(right),
    do: unchanged?(Tuple.to_list(left), Tuple.to_list(right))

  defp unchanged?(_, _), do: false

  # A query as a plain map, without what a merge changes that no read of records looks at: the
  # order of the select, and what `read_context/1` drops from the context.
  defp comparable_query(query) do
    query
    |> Map.from_struct()
    |> Map.merge(%{
      select: query.select && MapSet.new(query.select),
      context: read_context(query)
    })
  end

  # A merge turns a `nil` select into the default attributes. The two read the same, unless a
  # preparation selects: that replaces a `nil` select, and only adds to any other.
  defp with_default_select(%{select: nil} = query, relationship) do
    if prepared?(relationship) do
      query
    else
      select = Ash.Resource.Info.selected_by_default_attribute_names(query.resource)
      %{query | select: Enum.to_list(select)}
    end
  end

  defp with_default_select(query, _relationship), do: query

  # Whether the read of a relationship may run preparations. The read action of a relationship
  # with a `through` path depends on the path, so such a relationship counts as prepared.
  defp prepared?(%{through: through}) when is_list(through), do: true

  defp prepared?(%{destination: destination} = relationship) do
    action =
      if relationship.read_action do
        Ash.Resource.Info.action(destination, relationship.read_action)
      else
        Ash.Resource.Info.primary_action!(destination, :read)
      end

    action.preparations != [] or Ash.Resource.Info.preparations(destination) != []
  end

  # A load's context, less what calculations sharing the load have added to it: the fields they
  # asked it for, and the record of which calculation depends on which, which no read of records
  # looks at. Any other difference, even a key nothing reads, keeps two loads apart: that errs
  # toward a second read.
  defp read_context(%{context: context}) do
    context = Map.delete(context, :calculation_dependencies)

    case Map.delete(context[:private] || %{}, :depended_on_fields) do
      private when map_size(private) == 0 -> Map.delete(context, :private)
      private -> Map.put(context, :private, private)
    end
  end

  defp merge_load_through(
         old,
         new,
         type,
         constraints,
         domain,
         calc_name,
         calc_load,
         calc_path,
         relationship_path,
         initial_data,
         strict_loads?,
         reuse_values?,
         authorize?,
         authorize_relationships?
       ) do
    case Ash.Type.merge_load(type, old, new, constraints, %{
           domain: domain,
           calc_name: calc_name,
           calc_load: calc_load,
           calc_path: calc_path,
           relationship_path: relationship_path,
           initial_data: initial_data,
           reuse_values?: reuse_values?,
           authorize?: authorize?,
           authorize_relationships?: authorize_relationships?,
           strict_loads?: strict_loads?
         }) do
      {:ok, result} ->
        {:ok, result}

      # Loading the same thing twice needs no merge.
      :error when old == new ->
        {:ok, old}

      :error ->
        {:error,
         """
         Encountered a type #{inspect(type)} which cannot merge loads, and cannot be used in calculation dependencies.
         """}

      {:error, error} ->
        {:error,
         """
         Encountered an error loading through type #{inspect(type)}.

         Error: #{inspect(error)}
         """}
    end
  end

  def merge_query_load(
        left,
        right,
        domain,
        calc_path,
        calc_name,
        calc_load,
        relationship_path,
        initial_data \\ :error,
        strict_loads? \\ false,
        reuse_values? \\ false,
        authorize? \\ true,
        authorize_relationships? \\ false
      ) do
    can_expression_calculation? =
      Ash.DataLayer.data_layer_can?(left.resource, :expression_calculation)

    merge = fn requirements ->
      do_load_calculation_requirements(
        requirements,
        domain,
        left,
        calc_name,
        nil,
        calc_load,
        calc_path,
        strict_loads?,
        relationship_path,
        can_expression_calculation?,
        [],
        initial_data,
        reuse_values?,
        authorize?,
        authorize_relationships?
      )
    end

    load_through = right.load_through

    # What `right` loads through an attribute, a calculation or an aggregate goes with it, or it
    # is lost.
    calculations =
      Enum.map(right.calculations, fn {name, calculation} ->
        {calculation, load_through[:calculation][name] || []}
      end)

    aggregates =
      Enum.map(right.aggregates, fn {name, aggregate} ->
        {aggregate, load_through[:aggregate][name] || []}
      end)

    merged =
      merge.(
        right.load ++
          calculations ++
          aggregates ++
          query_select(right, strict_loads?) ++
          Map.to_list(load_through[:attribute] || %{})
      )

    # A load-through that cannot be merged leaves the merged query invalid, and the dependency
    # is then read on its own, through the relationship it is behind. Behind no relationship
    # there is nothing to read again, so `right` is merged without what it loads through, as it
    # was before that was passed on.
    if merged.valid? or relationship_path not in [nil, []] do
      merged
    else
      merge.(
        right.load ++
          Map.values(right.calculations) ++
          Map.values(right.aggregates) ++ query_select(right, strict_loads?)
      )
    end
  end

  defp query_select(%{resource: resource, select: nil}, false) do
    resource
    |> Ash.Resource.Info.attributes()
    |> Enum.map(& &1.name)
  end

  defp query_select(%{select: select}, _), do: List.wrap(select)

  defp to_loaded_query(resource, %Ash.Query{resource: resource} = query, strict_loads?) do
    if strict_loads? do
      Ash.Query.select(query, [])
    else
      query
    end
  end

  defp to_loaded_query(resource, loads, strict_loads?) do
    if strict_loads? do
      resource
      |> Ash.Query.select([])
      |> Ash.Query.load(apply_strict(resource, loads, strict_loads?), strict?: strict_loads?)
    else
      resource
      |> Ash.Query.load(loads)
    end
  end

  defp apply_strict(resource, loads, strict_loads?) do
    loads
    |> List.wrap()
    |> Enum.map(fn
      {key, value} ->
        if relationship = Ash.Resource.Info.relationship(resource, key) do
          {key, to_loaded_query(relationship.destination, value, strict_loads?)}
        else
          {key, value}
        end

      key ->
        if relationship = Ash.Resource.Info.relationship(resource, key) do
          {key, to_loaded_query(relationship.destination, [], strict_loads?)}
        else
          key
        end
    end)
  end

  # Deselect fields that we know statically cannot be seen
  # The field may be reselected later as a calculation dependency
  # this is an optimization not a guarantee
  def deselect_known_forbidden_fields(
        ash_query,
        calculations_at_runtime,
        calculations_in_query,
        skip \\ []
      ) do
    depended_on_fields = ash_query.context[:private][:depended_on_fields] || []

    calculations_at_runtime
    |> Enum.concat(calculations_in_query)
    |> Enum.reduce([], fn
      %{
        name: {:__ash_fields_are_visible__, fields},
        module: module,
        opts: opts
      },
      deselect_fields
      when module in [
             Ash.Resource.Calculation.Expression,
             Ash.Resource.Calculation.RuntimeExpression,
             Ash.Resource.Calculation.Literal
           ] ->
        value =
          if Keyword.has_key?(opts, :expr) do
            # expression
            opts[:expr]
          else
            # literal
            opts[:value]
          end

        if value == false do
          deselect_fields ++ fields
        else
          deselect_fields
        end

      _, deselect_fields ->
        deselect_fields
    end)
    |> Enum.uniq()
    |> Kernel.--(depended_on_fields)
    |> Kernel.--(skip)
    |> then(
      &unload_forbidden_fields(ash_query, &1, calculations_at_runtime, calculations_in_query)
    )
  end

  defp unload_forbidden_fields(ash_query, fields, calculations_at_runtime, calculations_in_query) do
    fields
    |> Enum.group_by(fn field ->
      cond do
        Ash.Resource.Info.attribute(ash_query.resource, field) ->
          :attribute

        Ash.Resource.Info.aggregate(ash_query.resource, field) ->
          :aggregate

        Ash.Resource.Info.calculation(ash_query.resource, field) ->
          :calculation
      end
    end)
    |> Enum.reduce({ash_query, calculations_at_runtime, calculations_in_query}, fn
      {:attribute, fields}, {ash_query, calculations_at_runtime, calculations_in_query} ->
        {ash_query
         |> Ash.Query.deselect(fields)
         |> unload_attribute_calculations(fields), calculations_at_runtime, calculations_in_query}

      {:aggregate, fields}, {ash_query, calculations_at_runtime, calculations_in_query} ->
        {unload_aggregates(ash_query, fields), calculations_at_runtime, calculations_in_query}

      {:calculation, fields}, {ash_query, calculations_at_runtime, calculations_in_query} ->
        unload_calculations(ash_query, fields, calculations_at_runtime, calculations_in_query)
    end)
  end

  defp unload_aggregates(ash_query, fields) do
    drop =
      ash_query.aggregates
      |> Enum.flat_map(fn {name, %{agg_name: agg_name}} ->
        if agg_name in fields do
          [name]
        else
          []
        end
      end)

    %{ash_query | aggregates: Map.drop(ash_query.aggregates, drop)}
  end

  defp unload_attribute_calculations(ash_query, fields) do
    drop =
      ash_query.calculations
      |> Enum.flat_map(fn
        {name, %{module: Ash.Resource.Calculation.LoadAttribute, opts: opts}} ->
          if opts[:attribute] in fields do
            [name]
          else
            []
          end

        _ ->
          []
      end)

    %{ash_query | calculations: Map.drop(ash_query.calculations, drop)}
  end

  defp unload_calculations(ash_query, fields, calculations_at_runtime, calculations_in_query) do
    drop =
      ash_query.calculations
      |> Enum.flat_map(fn
        {name, %{calc_name: calc_name}} ->
          if calc_name in fields do
            [name]
          else
            []
          end
      end)

    Enum.reduce(
      drop,
      {ash_query, calculations_at_runtime, calculations_in_query},
      fn drop, {ash_query, calculations_at_runtime, calculations_in_query} ->
        if Enum.any?(ash_query.context[:calculation_dependencies] || [], fn {_source, dest} ->
             drop in dest
           end) do
          {%{ash_query | calculations: Map.delete(ash_query.calculations, drop)},
           calculations_at_runtime, calculations_in_query}
        else
          {%{ash_query | calculations: Map.delete(ash_query.calculations, drop)},
           Enum.reject(calculations_at_runtime, &(&1.name == drop)),
           Enum.reject(calculations_in_query, &(&1 == drop))}
        end
      end
    )
    |> remove_unreferenced_calculations()
  end

  defp remove_unreferenced_calculations(
         {ash_query, calculations_at_runtime, calculations_in_query}
       ) do
    {ash_query, Enum.filter(calculations_at_runtime, &used?(ash_query, &1.name)),
     Enum.filter(calculations_in_query, &used?(ash_query, &1.name))}
  end

  defp used?(_ash_query, {:__ash_fields_are_visible__, _}), do: true

  defp used?(ash_query, name) do
    Map.has_key?(ash_query.calculations, name) ||
      Enum.any?(ash_query.context[:calculation_dependencies] || [], fn {_source, dest} ->
        name in dest
      end)
  end

  defp get_calculation_value(record, resource, calculation_name) do
    case Ash.Resource.Info.calculation(resource, calculation_name) do
      %{field?: false} -> Map.get(record.calculations, calculation_name)
      _ -> Map.get(record, calculation_name)
    end
  end
end
