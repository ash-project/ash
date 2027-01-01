# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Actions.Helpers.Bulk do
  @moduledoc false

  require Logger

  @typedoc """
  Tagged result tuple carrying a record/error with its associated changeset.

  Used throughout bulk operations to maintain changeset context for hook execution.
  """
  @type tagged_result ::
          {:ok, Ash.Resource.Record.t(), Ash.Changeset.t()}
          | {:error, term(), Ash.Changeset.t()}

  @typedoc """
  Extended tagged result that includes hook completion markers.

  The `_hooks_done` variants indicate after_transaction hooks have already run,
  preventing double execution during result processing.
  """
  @type tagged_result_with_hooks ::
          tagged_result()
          | {:ok_hooks_done, Ash.Resource.Record.t(), Ash.Changeset.t()}
          | {:error_hooks_done, term(), Ash.Changeset.t()}

  # Adds the read policies of the related records a bulk query's filter, sort and
  # combinations look at. A read of the query does this for relationship references from
  # `Ash.Query.filter_input/2` and for aggregates, so an atomic update or destroy
  # must too, or which rows it changes tells the actor about related records
  # they cannot read. `pre_authorization_query` is the query before its own
  # read policy was added.
  def authorize_related(query, pre_authorization_query, opts) do
    if opts[:authorize?] && opts[:authorize_query?] do
      Ash.Actions.Read.authorize_related_for_bulk(query, pre_authorization_query, opts)
    else
      {:ok, query}
    end
  end

  @doc """
  Streams the records a bulk update or destroy reads with its query.

  A failed read doesn't raise. It ends the stream with a read error element, which the
  batch callback wrapped by `with_read_errors/3` turns into an error of the bulk action.
  """
  @spec stream_query(Ash.Domain.t(), Ash.Query.t(), Keyword.t()) :: Enumerable.t()
  def stream_query(domain, query, opts) do
    opts = opts |> Ash.StreamOpts.validate!() |> Ash.StreamOpts.to_options()

    Ash.Actions.Read.Stream.run(domain, query, opts, &[{:ash_bulk_read_error, &1}])
  end

  @doc """
  Wraps the batch callback of a bulk update or destroy to handle a read error that ends the
  records streamed by `stream_query/3`.

  The batch's records are processed first. The read error is then handled like any other
  error of the action: rolled back with `rollback_on_error?`, thrown with `stop_on_error?`,
  and otherwise returned as an `{:error, error}` result.
  """
  @spec with_read_errors((list() -> Enumerable.t()), Ash.Resource.t(), Keyword.t()) ::
          (list() -> Enumerable.t())
  def with_read_errors(callback, resource, opts) do
    fn batch ->
      case Enum.split_with(batch, &(!read_error?(&1))) do
        {_records, []} ->
          callback.(batch)

        {records, [read_error | _]} ->
          results = if records == [], do: [], else: callback.(records)

          error =
            read_error
            |> read_error_reason()
            |> Ash.Error.to_error_class()
            |> maybe_rollback(resource, opts)
            |> maybe_stop_on_error(opts)

          Enum.concat(results, [{:error, error}])
      end
    end
  end

  # Records in a batch of `stream_batches` are paired with their index.
  defp read_error?({:ash_bulk_read_error, _error}), do: true
  defp read_error?({{:ash_bulk_read_error, _error}, _index}), do: true
  defp read_error?(_), do: false

  defp read_error_reason({:ash_bulk_read_error, error}), do: error
  defp read_error_reason({{:ash_bulk_read_error, error}, _index}), do: error

  @doc """
  Conditionally rolls back transaction for bulk operations.

  Only rolls back if `opts[:transaction]` and `opts[:rollback_on_error?]` are set
  and we're inside a transaction. Returns the error unchanged for piping.
  """
  @spec maybe_rollback(error, Ash.Resource.t(), Keyword.t()) :: error when error: term()
  def maybe_rollback(error, resource, opts) do
    if opts[:transaction] && opts[:rollback_on_error?] do
      if Ash.DataLayer.in_transaction?(resource) do
        Ash.DataLayer.rollback(resource, error)
      end
    end

    error
  end

  @doc """
  Adds the `filter` option of a bulk update or destroy to the changeset of a record.

  Records read with a query were filtered when they were read, but may no longer
  match by the time they're updated or destroyed, and records that were passed in
  haven't been filtered at all. Records that don't match are skipped.
  """
  @spec add_filter(Ash.Changeset.t(), Keyword.t()) :: Ash.Changeset.t()
  def add_filter(changeset, opts) do
    if opts[:filter] && Ash.DataLayer.data_layer_can?(changeset.resource, :changeset_filter) do
      Ash.Changeset.filter(changeset, opts[:filter])
    else
      changeset
    end
  end

  @doc """
  Conditionally stops bulk operation on error.

  Throws if `stop_on_error?` is set and `return_stream?` is false.
  Otherwise returns the error unchanged for piping.
  """
  @spec maybe_stop_on_error(error, Keyword.t()) :: error | no_return() when error: term()
  def maybe_stop_on_error(error, opts) do
    if stop_on_error?(opts) do
      throw({:error, Ash.Error.to_error_class(error)})
    end

    error
  end

  @doc """
  Conditionally stops bulk create operation on error.

  In addition to the checks performed in from `maybe_stop_on_error/2`, we pass
  the resource and check if the data layer supports partial success (via
  `:bulk_create_with_partial_success`). If it does, we don't stop on error
  because the data layer may have already persisted some records successfully.
  Stopping would hide those successful results from the caller.

  Returns the error unchanged for piping.
  """
  @spec maybe_stop_on_bulk_create_error(error, Ash.Resource.t() | nil, Keyword.t()) ::
          error | no_return()
        when error: term()
  def maybe_stop_on_bulk_create_error(error, resource, opts) do
    if stop_on_error?(opts) &&
         !Ash.DataLayer.data_layer_can?(resource, :bulk_create_with_partial_success) do
      throw({:error, Ash.Error.to_error_class(error)})
    end

    error
  end

  @doc """
  Conditionally stops bulk create operation after a batch with errors.

  For data layers that support `:bulk_create_with_partial_success`, when
  `stop_on_error?` is true, we stop at the end of the first batch containing
  errors (instead of at the first individual error). This allows us to return
  all results from that batch, including successfully persisted records.

  When stopping, notifications accumulated in `{:bulk_notifications, ref}` are
  handled via `build_batch_partial_success_result/3`, which calls
  `return_notifications_or_notify/2` to either return them or send them
  immediately depending on `notify?` and `return_notifications?` options.

  Designed for use with `Stream.transform/3`. Returns `{[batch_results_list],
  acc ++ batch_results_list}` to continue processing, or throws
  `{:batch_partial_success, accumulated ++ batch_results_list, ref}` to signal
  that processing should stop.
  """
  @spec maybe_stop_on_bulk_create_batch_error(
          Enumerable.t(),
          Ash.Resource.t(),
          Keyword.t(),
          reference(),
          Enumerable.t()
        ) :: {Enumerable.t(), Enumerable.t()} | no_return()
  def maybe_stop_on_bulk_create_batch_error(batch_results, resource, opts, ref, acc) do
    batch_results_list = Enum.to_list(batch_results)

    if stop_on_error?(opts) and
         Ash.DataLayer.data_layer_can?(resource, :bulk_create_with_partial_success) and
         any_batch_errors?(batch_results) do
      throw({:batch_partial_success, acc ++ batch_results_list, ref})
    else
      # Return the result in the format expected by Stream.transform since we're called by it
      {[batch_results_list], acc ++ batch_results_list}
    end
  end

  defp any_batch_errors?(batch_results) do
    Enum.any?(batch_results, &match?({:error, _}, &1))
  end

  @doc """
  Constructs a BulkResult from batch results after a batch partial success.

  Called when `maybe_stop_on_bulk_create_batch_error` throws, to build the final result
  with all records and errors from the batch that caused the stop.
  """
  @spec build_batch_partial_success_result(
          batch_results :: [Ash.Resource.Record.t() | {:error, term()}],
          reference(),
          Keyword.t()
        ) :: Ash.BulkResult.t()
  def build_batch_partial_success_result(batch_results, ref, opts) do
    {records, error_tuples} =
      Enum.split_with(batch_results, fn
        {:error, _} -> false
        _ -> true
      end)

    errors = Enum.map(error_tuples, &(&1 |> elem(1) |> Ash.Error.to_ash_error()))

    status = if Process.get({:any_success?, ref}), do: :partial_success, else: :error

    notifications = return_notifications_or_notify(ref, opts)

    result = %Ash.BulkResult{
      status: status,
      records: records,
      notifications: notifications
    }

    {error_count, errors} = Ash.Actions.Helpers.Bulk.errors(result, errors, opts)

    %{result | errors: errors, error_count: error_count}
  end

  @doc """
  Handles notifications at the end of a bulk operation.

  This function consolidates the notification handling logic that is used in
  multiple places in bulk operations. It handles three cases:

  1. `notify?: false` - Returns `nil`, notifications are discarded
  2. `return_notifications?: true` - Returns the accumulated notifications from
     `{:bulk_notifications, ref}` for the caller to handle
  3. `notify?: true` and `return_notifications?: false` - Calls
     `Ash.Notifier.notify/1` to send notifications immediately (or defer them
     if in a transaction by storing in `:ash_notifications`), then returns `nil`
  """
  @spec return_notifications_or_notify(reference(), Keyword.t()) :: list() | nil
  def return_notifications_or_notify(ref, opts) do
    cond do
      opts[:return_notifications?] ->
        # We return notifications
        Process.delete({:bulk_notifications, ref}) || []

      !opts[:notify?] ->
        # Nothing to do, just return nil
        nil

      true ->
        # Here notify? == true and return_notifications? == false, so we need to notify as a side effect
        # (possibly storing in ash_notifications for later) and return nil
        unsent_notifications =
          (Process.delete({:bulk_notifications, ref}) || [])
          |> Ash.Notifier.notify()

        if Process.get(:ash_started_transaction?) do
          Ash.Actions.Helpers.queue_notifications(unsent_notifications)
        end

        nil
    end
  end

  defp stop_on_error?(opts), do: opts[:stop_on_error?] && !opts[:return_stream?]

  @doc """
  Looks up the changeset for a result record using ref metadata.

  First tries ref metadata (new), falls back to index->ref lookup (legacy).
  """
  def lookup_changeset(result, changesets_by_ref, changesets_by_index, opts) do
    index_key = opts[:index_key]
    ref_key = opts[:ref_key] || :bulk_action_ref

    result.__metadata__
    |> get_ref_from_metadata(ref_key, index_key, changesets_by_index)
    |> then(&changesets_by_ref[&1])
  end

  defp get_ref_from_metadata(metadata, ref_key, index_key, changesets_by_index) do
    with nil <- metadata[ref_key],
         index when not is_nil(index) <- metadata[index_key],
         ref when not is_nil(ref) <- changesets_by_index[index] do
      ref
    else
      ref when not is_nil(ref) -> ref
      _ -> nil
    end
  end

  @doc """
  Sets bulk operation metadata on a result record from a changeset.

  Uses pattern matching to extract index/ref from changeset context.
  """
  def put_metadata(result, %{context: %{bulk_create: %{index: index, ref: ref}}}) do
    result
    |> Ash.Resource.put_metadata(:bulk_create_index, index)
    |> maybe_put_ref_metadata(ref, :bulk_action_ref)
  end

  def put_metadata(result, %{context: %{bulk_destroy: %{index: index, ref: ref}}}) do
    result
    |> Ash.Resource.put_metadata(:bulk_destroy_index, index)
    |> maybe_put_ref_metadata(ref, :bulk_action_ref)
  end

  def put_metadata(result, %{context: %{bulk_update: %{index: index, ref: ref}}}) do
    result
    |> Ash.Resource.put_metadata(:bulk_update_index, index)
    |> maybe_put_ref_metadata(ref, :bulk_action_ref)
  end

  def put_metadata(result, _changeset), do: result

  @doc """
  Sets bulk operation metadata with explicit values (for batch operations).

  Used when index/ref are already extracted as separate variables.
  """
  def put_metadata(result, index, ref, index_key) when is_integer(index) do
    result
    |> Ash.Resource.put_metadata(index_key, index)
    |> maybe_put_ref_metadata(ref, :bulk_action_ref)
  end

  defp maybe_put_ref_metadata(result, ref, ref_key) do
    if Application.get_env(:ash, :test_bulk_index_only, false) do
      result
    else
      Ash.Resource.put_metadata(result, ref_key, ref)
    end
  end

  @doc """
  Sets the error path to include the bulk operation index from the changeset context.

  Extracts the index from bulk_create, bulk_update, or bulk_destroy context
  and prepends it to the error's path.
  """
  def set_index_path(error, %{context: %{bulk_create: %{index: index}}}),
    do: Ash.Error.set_path(error, [index])

  def set_index_path(error, %{context: %{bulk_update: %{index: index}}}),
    do: Ash.Error.set_path(error, [index])

  def set_index_path(error, %{context: %{bulk_destroy: %{index: index}}}),
    do: Ash.Error.set_path(error, [index])

  def set_index_path(error, _changeset), do: error

  @doc """
  Validates multitenancy requirements for bulk operations.

  Checks if tenant is required based on resource configuration, action settings,
  and context overrides. Returns `:ok` or an error with `TenantRequired` exception.
  """
  @spec validate_multitenancy(Ash.Resource.t(), Ash.Resource.Actions.action(), keyword()) ::
          :ok | {:error, Exception.t()}
  def validate_multitenancy(resource, action, opts) do
    if Ash.Resource.Info.multitenancy_strategy(resource) &&
         !Ash.Resource.Info.multitenancy_global?(resource) && !opts[:tenant] &&
         Map.get(action, :multitenancy) not in [:bypass, :bypass_all, :allow_global] &&
         get_in(opts, [:context, :shared, :private, :multitenancy]) not in [
           :bypass,
           :bypass_all,
           :allow_global
         ] do
      {:error, Ash.Error.Invalid.TenantRequired.exception(resource: resource)}
    else
      :ok
    end
  end

  @doc """
  Marks that at least one record succeeded in a bulk operation.

  Only sets to true, never overwrites true with false.
  This ensures partial_success status when some batches succeed and others fail.
  """
  @spec set_success(reference(), atom()) :: :ok
  def set_success(ref, status) when status != :error do
    Process.put({:any_success?, ref}, true)
    :ok
  end

  def set_success(_ref, :error), do: :ok

  @doc """
  Stores notification in process dictionary for bulk operations.
  """
  @spec store_notification(reference(), list() | term() | nil, Keyword.t()) :: :ok
  def store_notification(_ref, empty, _opts) when empty in [[], nil], do: :ok

  def store_notification(ref, notification, opts) do
    if opts[:notify?] || opts[:return_notifications?] do
      notifications = Process.get({:bulk_notifications, ref}) || []

      new_notifications =
        if is_list(notification) do
          notification ++ notifications
        else
          [notification | notifications]
        end

      Process.put({:bulk_notifications, ref}, new_notifications)
    end

    :ok
  end

  @doc """
  Accumulates errors for bulk operation results.

  Returns `{error_count, errors}` tuple.
  """
  @spec errors(Ash.BulkResult.t(), term(), Keyword.t()) :: {non_neg_integer(), list()}
  def errors(result, invalid, opts) when is_list(invalid) do
    Enum.reduce(invalid, {result.error_count, result.errors}, fn invalid, {error_count, errors} ->
      errors(%{result | error_count: error_count, errors: errors}, invalid, opts)
    end)
  end

  def errors(result, nil, _opts) do
    {result.error_count + 1, []}
  end

  def errors(result, {:error, error}, opts) do
    if opts[:return_errors?] do
      {result.error_count + 1, [error | List.wrap(result.errors)]}
    else
      {result.error_count + 1, []}
    end
  end

  def errors(result, invalid, opts) do
    if Enumerable.impl_for(invalid) do
      invalid = Enum.to_list(invalid)
      errors(result, invalid, opts)
    else
      errors(result, {:error, invalid}, opts)
    end
  end

  @doc """
  Splits a list of changesets into valid and invalid ones.

  Returns a tuple where the first element contains valid changesets and the second
  contains error tuples for invalid changesets in the form `{:error, error, changeset}`.

  If `stop_on_error?` is true and `return_stream?` is false, throws on the first
  invalid changeset encountered.
  """
  @spec split_valid_invalid_changesets([Ash.Changeset.t()], Keyword.t()) ::
          {[Ash.Changeset.t()], [{:error, Ash.Error.t(), Ash.Changeset.t()}]}
  def split_valid_invalid_changesets(changesets, _opts) do
    changesets
    |> Enum.reduce({[], []}, fn
      %{valid?: false} = changeset, {batch_acc, results_acc} ->
        # in case of stop_on_error? we need to throw from here
        # and stop processing further changesets
        error = Ash.Error.to_error_class(changeset.errors, changeset: changeset)

        {batch_acc, [{:error, error, changeset} | results_acc]}

      changeset, {batch_acc, results_acc} ->
        {[changeset | batch_acc], results_acc}
    end)
    |> then(fn {batch, invalid_changeset_errors} ->
      {Enum.reverse(batch), Enum.reverse(invalid_changeset_errors)}
    end)
  end

  @doc """
  Checks if notifications need to be tracked for this bulk operation.
  """
  @spec need_notifications?(Keyword.t()) :: boolean()
  def need_notifications?(opts) do
    opts[:notify?] || opts[:return_notifications?]
  end

  @typedoc """
  Map correlating changeset references to their changesets.

  Built during result processing to enable matching loaded records back to
  their original changesets via the `bulk_changeset_id` metadata.
  """
  @type changeset_by_id :: %{reference() => Ash.Changeset.t()}

  @typedoc """
  Function that creates a notification from a changeset and loaded record.
  """
  @type notification_fn ::
          (Ash.Changeset.t(), Ash.Resource.Record.t(), Keyword.t() ->
             Ash.Notifier.Notification.t())

  @doc """
  Stores notifications for loaded records by matching via changeset_id in metadata.

  Uses a unique reference (changeset_id) to correlate loaded records back to their
  original changesets, which works for all resources including those without primary keys.

  Buffers notifications in the process dictionary via `store_notification/3`.
  """
  @spec store_notifications_for_loaded_records(
          loaded_records :: [Ash.Resource.Record.t()],
          changeset_by_id(),
          bulk_ref :: reference(),
          notification_fn(),
          opts :: Keyword.t()
        ) :: :ok
  def store_notifications_for_loaded_records(
        loaded_records,
        changeset_by_id,
        ref,
        notification_fn,
        opts
      ) do
    if need_notifications?(opts) do
      Enum.each(loaded_records, fn loaded ->
        changeset_id = loaded.__metadata__[:bulk_changeset_id]

        case Map.fetch(changeset_by_id, changeset_id) do
          {:ok, changeset} ->
            store_notification(ref, notification_fn.(changeset, loaded, opts), opts)

          :error ->
            Logger.warning("""
            Bulk operation: Could not find changeset for loaded record.
            bulk_changeset_id: #{inspect(changeset_id)}
            This may indicate a bug in bulk operation result processing.
            """)
        end
      end)
    end

    :ok
  end

  @doc """
  Removes internal bulk_changeset_id metadata from records before returning.

  The bulk_changeset_id is an internal implementation detail used for matching
  loaded records back to their changesets. It should not be exposed to users.
  """
  @spec clean_changeset_id_metadata(list()) :: list()
  def clean_changeset_id_metadata(records) when is_list(records) do
    Enum.map(records, &clean_changeset_id_metadata/1)
  end

  def clean_changeset_id_metadata(record) when is_struct(record) do
    case record.__metadata__[:bulk_changeset_id] do
      nil -> record
      _id -> Map.update!(record, :__metadata__, &Map.delete(&1, :bulk_changeset_id))
    end
  end

  def clean_changeset_id_metadata(other), do: other

  @doc """
  Runs batch validation for a validation that implements `batch_validate/3`.

  Splits the batch into matching/non-matching changesets based on `where` and
  `only_when_valid?` conditions, runs `batch_validate` on the matches, and
  merges the results back together.

  If the validation's `batch_callbacks?/3` returns `false`, `validate_individually` is called
  with the matches instead.
  """
  def run_batch_validation(
        %{validation: {module, opts}} = validation,
        batch,
        validation_context,
        actor,
        validate_individually
      ) do
    {matches, non_matches} =
      if Enum.empty?(validation.where) && !validation.only_when_valid? do
        {batch, []}
      else
        Enum.split_with(batch, fn changeset ->
          applies_from_only_when_valid? =
            if validation.only_when_valid?, do: changeset.valid?, else: true

          applies_from_where? =
            Enum.all?(validation.where || [], fn {where_module, where_opts} ->
              where_opts =
                Ash.Actions.Helpers.callback_opts(
                  Ash.Resource.Validation,
                  where_module,
                  where_opts,
                  actor,
                  changeset
                )

              Ash.Resource.Validation.validate(
                where_module,
                changeset,
                where_opts,
                validation_context
              ) == :ok
            end)

          applies_from_where? and applies_from_only_when_valid?
        end)
      end

    if Enum.empty?(matches) do
      non_matches
    else
      validated =
        case opts do
          {:templated, opts} ->
            opts = Ash.Actions.Helpers.init_opts!(Ash.Resource.Validation, module, opts)
            do_batch_validate(module, matches, opts, validation_context, validate_individually)

          opts ->
            # The options depend on each changeset, so each is validated with its own
            Enum.flat_map(matches, fn changeset ->
              opts =
                Ash.Actions.Helpers.callback_opts(
                  Ash.Resource.Validation,
                  module,
                  opts,
                  actor,
                  changeset
                )

              do_batch_validate(
                module,
                [changeset],
                opts,
                validation_context,
                validate_individually
              )
            end)
        end

      Enum.concat(validated, non_matches)
    end
  end

  defp do_batch_validate(module, batch, opts, validation_context, validate_individually) do
    if module.batch_callbacks?(batch, opts, validation_context) do
      Ash.Temporal.assert_temporal_safe!(:validation, module, opts, batch)

      batch
      |> module.batch_validate(opts, struct(validation_context, bulk?: true))
      |> Enum.to_list()
    else
      validate_individually.(batch)
    end
  end
end
