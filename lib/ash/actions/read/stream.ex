# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Actions.Read.Stream do
  @moduledoc false

  def run!(domain, query, opts) do
    run(domain, query, opts, :raise)
  end

  # Like `run!/3`, but when a read fails, the stream emits whatever `on_error` returns for the
  # error and then ends, instead of raising. `:raise` raises, as `run!/3` does.
  def run(domain, query, opts, on_error) do
    Ash.Resource.Change.warn_on_action_in_change()

    query = Ash.Query.new(query)

    {query, opts} = Ash.Actions.Helpers.set_context_and_get_opts(domain, query, opts)

    query =
      if query.action do
        query
      else
        Ash.Query.for_read(
          query,
          Ash.Resource.Info.primary_action!(query.resource, :read).name,
          %{},
          opts
        )
      end

    query
    |> stream_strategy!(opts[:stream_with], opts[:allow_stream_with])
    |> do_stream(
      query,
      domain,
      Keyword.drop(opts, [:stream_with, :allow_stream_with]),
      on_error
    )
  end

  defp do_stream(:keyset, query, domain, opts, on_error) do
    {batch_size, opts} =
      Keyword.pop(
        opts,
        :batch_size,
        query.action.pagination.default_limit || query.action.pagination.max_page_size || 250
      )

    batch_size = validate_batch_size!(batch_size, query)

    query =
      Ash.Query.set_context(query, %{
        private: %{bypass_max_page_size?: true, streaming_by_keyset?: true}
      })

    Stream.resource(
      fn -> nil end,
      fn
        false ->
          {:halt, nil}

        after_keyset ->
          keyset = if after_keyset != nil, do: [after: after_keyset], else: []
          page_opts = Keyword.merge(keyset, limit: batch_size)

          opts =
            Keyword.merge(opts, page: page_opts, domain: domain)

          case read(query, opts, on_error) do
            {:ok, %{more?: true, results: results}} ->
              {results, List.last(results).__metadata__.keyset}

            {:ok, %{results: results}} ->
              {results, false}

            {:error, elements} ->
              {elements, false}
          end
      end,
      & &1
    )
    |> take_query_limit(query)
  end

  defp do_stream(:offset, query, domain, opts, on_error) do
    if can_pagination_offset?(query) do
      stream_with_offset_pagination(query, domain, opts, on_error)
    else
      stream_with_limit_offset(query, domain, opts, on_error)
    end
  end

  defp do_stream(:full_read, query, domain, opts, on_error) do
    opts = Keyword.drop(opts, [:batch_size])

    Stream.resource(
      fn -> true end,
      fn
        false ->
          {:halt, false}

        true ->
          case read(query, Keyword.put(opts, :domain, domain), on_error) do
            {:ok, results} -> {results, false}
            {:error, elements} -> {elements, false}
          end
      end,
      & &1
    )
  end

  defp stream_with_offset_pagination(query, domain, opts, on_error) do
    {limit, opts} =
      Keyword.pop(
        opts,
        :batch_size,
        query.action.pagination.default_limit || query.action.pagination.max_page_size || 250
      )

    limit = validate_batch_size!(limit, query)

    query = Ash.Query.set_context(query, %{private: %{bypass_max_page_size?: true}})

    Stream.resource(
      fn -> 0 end,
      fn
        false ->
          {:halt, nil}

        offset ->
          page_opts = [limit: limit, offset: offset]

          opts =
            Keyword.put(opts, :page, page_opts)

          case read(query, Keyword.put(opts, :domain, domain), on_error) do
            {:ok, %{more?: true, results: results}} ->
              {results, offset + limit}

            {:ok, %{results: results}} ->
              {results, false}

            {:error, elements} ->
              {elements, false}
          end
      end,
      & &1
    )
    |> take_query_limit(query)
  end

  defp stream_with_limit_offset(query, domain, opts, on_error) do
    {limit, opts} =
      Keyword.pop(
        opts,
        :batch_size,
        (query.action.pagination &&
           (query.action.pagination.default_limit ||
              query.action.pagination.max_page_size)) || 250
      )

    limit = validate_batch_size!(limit, query)

    query = Ash.Query.set_context(query, %{private: %{bypass_max_page_size?: true}})

    Stream.resource(
      fn -> 0 end,
      fn
        false ->
          {:halt, nil}

        offset ->
          query =
            query
            |> Ash.Query.limit(limit)
            |> Ash.Query.offset(offset)

          case read(query, Keyword.put(opts, :domain, domain), on_error) do
            {:ok, results} when length(results) < limit ->
              {results, false}

            {:ok, results} ->
              {results, offset + limit}

            {:error, elements} ->
              {elements, false}
          end
      end,
      & &1
    )
    |> take_query_limit(query)
  end

  defp read(query, opts, :raise), do: {:ok, Ash.read!(query, opts)}

  defp read(query, opts, on_error) do
    case Ash.read(query, opts) do
      {:ok, results} -> {:ok, results}
      {:error, error} -> {:error, on_error.(error)}
    end
  end

  @doc false
  def stream_strategy!(query, chosen_strategy, allowed_strategy) do
    case stream_strategy(query, chosen_strategy, allowed_strategy) do
      {:error, error} ->
        raise error

      strategy ->
        strategy
    end
  end

  def stream_strategy(query, chosen_strategy, _) when not is_nil(chosen_strategy) do
    case chosen_strategy do
      :keyset ->
        if can_keyset?(query) do
          :keyset
        else
          {:error,
           Ash.Error.Invalid.NonStreamableAction.exception(
             resource: query.resource,
             action: query.action,
             types: [:keyset]
           )}
        end

      :offset ->
        if can_offset?(query) do
          :offset
        else
          {:error,
           Ash.Error.Invalid.NonStreamableAction.exception(
             resource: query.resource,
             action: query.action,
             types: [:offset]
           )}
        end

      :full_read ->
        :full_read
    end
  end

  def stream_strategy(query, nil, allowed_strategy) when not is_nil(allowed_strategy) do
    cond do
      can_keyset?(query) and allowed_strategy in [:keyset, :offset, :full_read] ->
        :keyset

      can_offset?(query) and allowed_strategy in [:offset, :full_read] ->
        :offset

      allowed_strategy == :full_read ->
        :full_read

      allowed_strategy == :keyset ->
        {:error,
         Ash.Error.Invalid.NonStreamableAction.exception(
           resource: query.resource,
           action: query.action,
           types: [:keyset]
         )}

      allowed_strategy == :offset ->
        {:error,
         Ash.Error.Invalid.NonStreamableAction.exception(
           resource: query.resource,
           action: query.action,
           types: [:keyset, :offset]
         )}
    end
  end

  defp can_offset?(query) do
    not requires_keyset_pagination?(query) and
      (can_pagination_offset?(query) || can_limit_offset?(query))
  end

  defp can_pagination_offset?(query) do
    query.action.pagination && query.action.pagination.offset?
  end

  def requires_keyset_pagination?(query) do
    query.action.pagination && query.action.pagination.keyset? &&
      not query.action.pagination.offset? &&
      query.action.pagination.required?
  end

  defp can_limit_offset?(query) do
    Ash.DataLayer.data_layer_can?(query.resource, :limit) &&
      Ash.DataLayer.data_layer_can?(query.resource, :offset)
  end

  defp can_keyset?(query) do
    query.action.pagination && query.action.pagination.keyset?
  end

  defp validate_batch_size!(batch_size, query) do
    if !(is_integer(batch_size) and batch_size > 0) do
      raise ArgumentError,
            "Invalid `:batch_size` #{inspect(batch_size)} for streaming #{inspect(query.resource)}. " <>
              "`:batch_size` must be a positive integer."
    end

    max_page_size = query.action.pagination && query.action.pagination.max_page_size

    if max_page_size do
      min(batch_size, max_page_size)
    else
      batch_size
    end
  end

  defp take_query_limit(stream, query) do
    if query.limit do
      Stream.take(stream, query.limit)
    else
      stream
    end
  end
end
