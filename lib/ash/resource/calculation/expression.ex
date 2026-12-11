# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Resource.Calculation.Expression do
  @moduledoc false
  use Ash.Resource.Calculation

  def expression(opts, context) do
    expr =
      Ash.Expr.fill_template(
        opts[:expr],
        actor: context.actor,
        tenant: context.tenant,
        args: context.arguments,
        context: context.source_context
      )

    if type = context.type do
      case expr do
        %Ash.Query.Function.Type{arguments: [_, ^type | _]} ->
          expr

        %Ash.Query.Call{name: :type, args: [_, ^type | _]} ->
          expr

        _ ->
          {:ok, expr} =
            Ash.Query.Function.Type.new([
              expr,
              context.type,
              context.constraints || []
            ])

          expr
      end
    else
      expr
    end
  end

  def calculate([], _, _), do: []

  def calculate([%resource{} | _] = records, opts, context) do
    fill_opts = [
      actor: context.actor,
      tenant: context.tenant,
      args: context.arguments,
      context: context.source_context || %{}
    ]

    expression = Ash.Expr.fill_template(opts[:expr], fill_opts)

    Enum.reduce_while(records, {:ok, []}, fn record, {:ok, values} ->
      case Ash.Filter.hydrate_refs(expression, %{
             resource: resource,
             public?: false,
             eval?: true
           }) do
        {:ok, expression} ->
          # `now()`, `ago()` and the other relative time functions only exist as structs once
          # hydrated, so this second pass is what anchors them to the query's `as_of`.
          expression = Ash.Expr.fill_template(expression, fill_opts)

          case Ash.Expr.eval_hydrated(expression,
                 record: record,
                 resource: resource,
                 actor: context.actor,
                 unknown_on_unknown_refs?: true
               ) do
            {:ok, value} ->
              value = try_cast_stored(value, context.type, context.constraints)
              {:cont, {:ok, [value | values]}}

            :unknown ->
              # Expressions with unstable storage cannot run in the data layer
              # either, so `nil` would hide that they cannot be calculated.
              if Ash.Filter.references_unstable_storage?(expression) do
                {:halt,
                 {:error,
                  Ash.Error.Query.InvalidExpression.exception(
                    expression: expression,
                    message:
                      "cannot be calculated in Elixir, and cannot be calculated in the " <>
                        "data layer, because it references values with unstable storage"
                  )}}
              else
                {:cont, {:ok, [nil | values]}}
              end

            {:error, error} ->
              {:halt, {:error, error}}
          end

        {:error, error} ->
          {:halt, {:error, error}}
      end
    end)
    |> case do
      {:ok, values} ->
        {:ok, Enum.reverse(values)}

      :unknown ->
        :unknown

      {:error, error} ->
        {:error, error}
    end
  end

  def try_cast_stored(value, nil, _constraints), do: value

  def try_cast_stored(value, type, constraints) do
    case Ash.Type.cast_stored(type, value, constraints || []) do
      {:ok, value} -> value
      _ -> value
    end
  end

  def load(query, opts, context) do
    expr =
      Ash.Expr.fill_template(
        opts[:expr],
        actor: context.actor,
        tenant: context.tenant,
        args: context.arguments,
        context: context.source_context || %{}
      )

    case Ash.Filter.hydrate_refs(expr, %{
           resource: query.resource,
           calculations: query.calculations,
           aggregates: query.aggregates,
           public?: false,
           eval?: true
         }) do
      {:ok, expression} ->
        expression
        |> Ash.Filter.list_refs()
        |> Enum.reduce([], fn
          %{attribute: %Ash.Query.Aggregate{} = agg, relationship_path: relationship_path}, acc ->
            add_at_path(acc, relationship_path, agg)

          %{attribute: %Ash.Query.Calculation{} = calc, relationship_path: relationship_path},
          acc ->
            add_at_path(acc, relationship_path, calc)

          %{attribute: %{name: name}, relationship_path: relationship_path}, acc ->
            add_at_path(acc, relationship_path, name)
        end)
        |> Enum.concat(Ash.Filter.used_aggregates(expression))
        |> Enum.uniq()

      {:error, _} ->
        []
    end
  end

  defp add_at_path(acc, [], value) do
    Enum.uniq([value | acc])
  end

  defp add_at_path(acc, [first | rest], value) do
    Enum.reduce(acc, {acc, false}, fn
      {key, current}, {acc, _found?} when key == first ->
        {[{key, add_at_path(List.wrap(current), rest, value)} | acc], true}

      key, {acc, _found?} when key == first ->
        {[{key, add_at_path([], rest, value)} | acc], true}

      v, {acc, found?} ->
        {[v | acc], found?}
    end)
    |> case do
      {acc, false} ->
        [{first, add_at_path([], rest, value)} | acc]

      {acc, _} ->
        acc
    end
  end
end
