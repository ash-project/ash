# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Actions.Update do
  @moduledoc false

  alias Ash.Actions.Helpers

  require Ash.Tracer
  import Ash.Expr

  @spec run(Ash.Domain.t(), Ash.Resource.Record.t(), Ash.Resource.Actions.action(), Keyword.t()) ::
          :ok
          | {:ok, Ash.Resource.Record.t(), list(Ash.Notifier.Notification.t())}
          | {:ok, Ash.Resource.Record.t()}
          | {:error, Ash.Changeset.t()}
          | {:error, term}
  def run(domain, %{valid?: false, errors: errors} = changeset, action, opts) do
    Ash.Resource.Change.warn_on_action_in_change()
    changeset = changeset(changeset, domain, action, opts)
    errors = Helpers.process_errors(changeset, errors)

    case Ash.Changeset.run_after_transactions(
           {:error, Ash.Error.to_error_class(errors, changeset: changeset)},
           changeset
         ) do
      {:ok, result} ->
        {:ok, result}

      {:error, error} ->
        {:error, Ash.Error.to_error_class(error, changeset: %{changeset | domain: domain})}
    end
  end

  def run(domain, changeset, action, opts) do
    Ash.Resource.Change.warn_on_action_in_change()

    if changeset.atomics != [] &&
         !Ash.DataLayer.data_layer_can?(changeset.resource, {:atomic, :update}) do
      {:error,
       Ash.Error.Invalid.AtomicsNotSupported.exception(
         resource: changeset.resource,
         action_type: :update
       )}
    else
      changeset =
        if Map.get(action, :multitenancy) in [:bypass, :bypass_all] do
          Ash.Changeset.set_context(changeset, %{
            shared: %{private: %{multitenancy: :bypass_all}}
          })
        else
          changeset
        end

      atomic_upgrade_read =
        case action.atomic_upgrade_with do
          nil ->
            Ash.Resource.Info.primary_action(changeset.resource, :read)

          atomic_upgrade_with ->
            Ash.Resource.Info.action(changeset.resource, atomic_upgrade_with) ||
              raise ArgumentError,
                    "#{inspect(changeset.resource)}.atomic_upgrade_with is set to #{atomic_upgrade_with}, which is not a valid action"
        end

      dirty_hooks = changeset.dirty_hooks -- [:after_action, :after_transaction]

      {fully_atomic_changeset, params} =
        cond do
          !action.require_atomic? && !action.atomic_upgrade? ->
            {{:not_atomic, "action has `atomic_upgrade? false`"}, nil}

          !Ash.DataLayer.data_layer_can?(changeset.resource, :expr_error) && opts[:authorize?] ->
            {{:not_atomic, "data layer does not support adding errors to a query"}, nil}

          !Ash.DataLayer.data_layer_can?(changeset.resource, :update_query) ->
            {{:not_atomic, "data layer does not support updating a query"}, nil}

          :manage_relationships in changeset.dirty_hooks ->
            {{:not_atomic, "cannot atomically manage relationships"}, nil}

          !Enum.empty?(dirty_hooks) ->
            {{:not_atomic,
              "cannot atomically run a changeset with hooks in any phase other than `after_action` or `after_transaction`, got hooks in phases #{inspect(dirty_hooks)}"},
             nil}

          !atomic_upgrade_read ->
            {{:not_atomic,
              "cannot atomically update a record without a primary read action or a configured `atomic_upgrade_with` action"},
             nil}

          opts[:atomic_upgrade?] == false ->
            {{:not_atomic, "atomic upgrade was disabled with opts"}, nil}

          true ->
            private_argument_names =
              action.arguments
              |> Enum.reject(& &1.public?)
              |> Enum.map(& &1.name)

            {private_arguments, arguments} =
              Map.split(changeset.arguments, private_argument_names)

            params =
              changeset.casted_attributes
              |> Map.merge(arguments)
              |> Map.merge(Map.drop(changeset.casted_arguments, private_argument_names))

            res =
              Ash.Changeset.fully_atomic_changeset(
                changeset.resource,
                action,
                params,
                opts
                |> Keyword.merge(
                  context: changeset.context_changes,
                  notify?: true,
                  data: changeset.data,
                  assume_casted?: true,
                  no_atomic_constraints: changeset.no_atomic_constraints,
                  private_arguments: private_arguments,
                  atomics:
                    Keyword.merge(
                      changeset.atomic_changes,
                      Keyword.new(changeset.attribute_changes)
                    ),
                  tenant: changeset.tenant,
                  timeout: opts[:timeout] || changeset.timeout
                )
              )
              |> then(fn
                %Ash.Changeset{} = atomic_changeset ->
                  atomic_changeset
                  |> restore_hooks(
                    &Ash.Changeset.after_action/3,
                    changeset.atomic_after_action_prepend,
                    changeset.atomic_after_action
                  )
                  |> restore_hooks(
                    &Ash.Changeset.after_transaction/3,
                    changeset.atomic_after_transaction_prepend,
                    changeset.atomic_after_transaction
                  )

                other ->
                  other
              end)

            {res, params}
        end

      case fully_atomic_changeset do
        %Ash.Changeset{} = atomic_changeset ->
          atomic_changeset =
            %{atomic_changeset | data: changeset.data}
            |> Ash.Changeset.set_context(%{data_layer: %{use_atomic_update_data?: true}})
            |> Map.put(:load, changeset.load)
            |> Map.put(:select, changeset.select)
            |> Ash.Changeset.set_context(changeset.context)

          # the atomic changeset carries filters added by the action's changes,
          # so the caller's filters are added to it rather than replacing it
          atomic_changeset =
            if changeset.added_filter do
              case Ash.Filter.add_to_filter(atomic_changeset.filter, changeset.added_filter) do
                {:ok, filter} ->
                  %{atomic_changeset | filter: filter}

                {:error, error} ->
                  Ash.Changeset.add_error(atomic_changeset, error)
              end
            else
              atomic_changeset
            end

          {atomic_changeset, opts} =
            Ash.Actions.Helpers.set_context_and_get_opts(domain, atomic_changeset, opts)

          atomic_changeset = Helpers.apply_opts_load(atomic_changeset, opts)

          opts =
            Keyword.merge(opts,
              atomic_changeset: atomic_changeset,
              return_records?: true,
              notify?: true,
              return_notifications?: opts[:return_notifications?],
              return_errors?: true
            )

          primary_key = Ash.Resource.Info.primary_key(atomic_changeset.resource)
          primary_key_filter = changeset.data |> Map.take(primary_key) |> Map.to_list()

          query =
            atomic_changeset.resource
            |> Ash.Query.set_context(%{private: %{internal?: true}})
            |> Ash.Query.for_read(atomic_upgrade_read.name, %{},
              actor: opts[:actor],
              authorize?: false,
              context: atomic_changeset.context,
              tenant: atomic_changeset.tenant,
              tracer: opts[:tracer]
            )
            |> Ash.Query.do_filter(primary_key_filter)
            |> Ash.Actions.Helpers.unscope_write_read_as_of(atomic_changeset.as_of)

          authorize_changeset_with =
            if Ash.DataLayer.data_layer_can?(atomic_changeset.resource, :expr_error) do
              :error
            else
              :filter
            end

          case Ash.Actions.Update.Bulk.run(
                 domain,
                 query,
                 fully_atomic_changeset.action,
                 params,
                 Keyword.merge(opts,
                   strategy: [:atomic, :stream],
                   resource: atomic_changeset.resource,
                   read_action: atomic_upgrade_read.name,
                   tenant: atomic_changeset.tenant,
                   authorize_query?: false,
                   return_records?: true,
                   atomic_changeset: atomic_changeset,
                   authorize_changeset_with: authorize_changeset_with,
                   transaction:
                     Keyword.get(opts, :transaction?, true) && action.transaction? && :batch
                 )
               ) do
            %Ash.BulkResult{status: :success, records: [record], notifications: notifications} ->
              if opts[:return_notifications?] do
                {:ok, record, List.wrap(notifications)}
              else
                {:ok, record}
              end

            %Ash.BulkResult{status: :success, records: []} ->
              primary_key = Ash.Resource.Info.primary_key(atomic_changeset.resource)

              {:error,
               Ash.Error.to_error_class(
                 Ash.Error.Changes.StaleRecord.exception(
                   resource: fully_atomic_changeset.resource,
                   filter: Map.take(changeset.data, primary_key)
                 ),
                 changeset: atomic_changeset
               )}

            %Ash.BulkResult{status: :error, errors: errors} ->
              {:error, Ash.Error.to_error_class(errors, changeset: atomic_changeset)}
          end

        other ->
          if Ash.DataLayer.data_layer_can?(changeset.resource, :update_query) &&
               Ash.DataLayer.data_layer_can?(changeset.resource, :expr_error) &&
               action.require_atomic? &&
               match?({:not_atomic, _reason}, other) do
            {:not_atomic, reason} = other

            {:error,
             Ash.Error.Framework.MustBeAtomic.exception(
               resource: changeset.resource,
               action: action.name,
               reason: reason
             )}
          else
            {changeset, opts} =
              Ash.Actions.Helpers.set_context_and_get_opts(domain, changeset, opts)

            changeset =
              changeset
              |> Helpers.apply_opts_load(opts)
              |> Helpers.refuse_load_over_range()

            Ash.Tracer.span :action,
                            fn ->
                              Ash.Domain.Info.span_name(
                                domain,
                                changeset.resource,
                                action.name
                              )
                            end,
                            opts[:tracer] do
              metadata = fn ->
                %{
                  domain: domain,
                  resource: changeset.resource,
                  resource_short_name: Ash.Resource.Info.short_name(changeset.resource),
                  actor: opts[:actor],
                  tenant: opts[:tenant],
                  action: action.name,
                  authorize?: opts[:authorize?]
                }
              end

              Ash.Tracer.set_metadata(opts[:tracer], :action, metadata)

              Ash.Tracer.telemetry_span [:ash, Ash.Domain.Info.short_name(domain), :update],
                                        metadata do
                case do_run(domain, changeset, action, opts) do
                  {:error, error} ->
                    error =
                      Ash.Error.to_error_class(
                        error,
                        bread_crumbs:
                          "Error returned from: #{inspect(changeset.resource)}.#{action.name}"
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

                  other ->
                    other
                end
              end
            end
          end
      end
    end
  rescue
    e ->
      reraise Ash.Error.to_error_class(e,
                changeset: changeset,
                stacktrace: __STACKTRACE__,
                bread_crumbs: [
                  "Exception raised in: #{inspect(changeset.resource)}.#{action.name}"
                ]
              ),
              __STACKTRACE__
  end

  @doc false
  def do_run(domain, changeset, action, opts) do
    with %{valid?: true} = changeset <- handle_multitenancy(changeset, action),
         %{valid?: true} = changeset <- changeset(changeset, domain, action, opts),
         %{valid?: true} = changeset <- authorize(changeset, opts),
         %{valid?: true} = changeset <-
           Ash.Changeset.add_atomic_validations(changeset, opts[:actor], []),
         {:ok, result, instructions} <- commit(changeset, domain, opts) do
      add_notifications(
        changeset.resource,
        result,
        changeset.action,
        instructions,
        opts[:return_notifications?]
      )
    end
    |> case do
      {:ok, result} ->
        {:ok, result}

      {:ok, result, notifications} ->
        {:ok, result, notifications}

      :ok ->
        :ok

      %Ash.Changeset{errors: errors} = changeset ->
        errors = Helpers.process_errors(changeset, errors)

        Ash.Changeset.run_after_transactions(
          {:error, Ash.Error.to_error_class(errors, changeset: changeset)},
          changeset
        )

      {:error, error} ->
        errors = Helpers.process_errors(changeset, List.wrap(error))
        {:error, Ash.Error.to_error_class(errors, changeset: changeset)}
    end
  end

  # Adds the hooks that were added to the original changeset outside of its
  # action's changes to the atomic changeset rebuilt from those changes, in the
  # same place relative to the action's hooks (see `Ash.Changeset.after_action/3`).
  defp restore_hooks(atomic_changeset, add_hook, prepended, appended) do
    atomic_changeset =
      prepended
      |> Enum.reverse()
      |> Enum.reduce(atomic_changeset, &add_hook.(&2, &1, prepend?: true))

    Enum.reduce(appended, atomic_changeset, &add_hook.(&2, &1, []))
  end

  defp authorize(changeset, opts) do
    if opts[:authorize?] && Ash.Actions.Helpers.authorizers?(changeset) do
      case Ash.can(changeset, opts[:actor],
             alter_source?: true,
             return_forbidden_error?: true,
             pre_flight?: false,
             maybe_is: false
           ) do
        {:ok, true, changeset} ->
          changeset

        {:ok, false, error} ->
          Ash.Changeset.add_error(changeset, error)

        {:error, error} ->
          Ash.Changeset.add_error(changeset, error)
      end
    else
      changeset
    end
  end

  defp add_tenant({:ok, data}, changeset) do
    metadata =
      data.__metadata__
      |> then(fn metadata ->
        if changeset.tenant, do: Map.put(metadata, :tenant, changeset.tenant), else: metadata
      end)
      |> Ash.Actions.Helpers.put_write_as_of(changeset.resource, changeset.as_of)

    {:ok, %{data | __metadata__: metadata}}
  end

  defp add_tenant({:ok, data, instructions}, changeset) do
    {:ok, data} = add_tenant({:ok, data}, changeset)
    {:ok, data, instructions}
  end

  defp add_tenant(other, _changeset) do
    other
  end

  defp add_notifications(
         resource,
         result,
         action,
         instructions,
         return_notifications?
       ) do
    if return_notifications? do
      {:ok, result, Map.get(instructions, :notifications, [])}
    else
      Helpers.warn_missed!(resource, action, instructions)

      {:ok, result}
    end
  end

  defp changeset(changeset, domain, action, opts) do
    changeset = %{changeset | domain: domain}

    if changeset.__validated_for_action__ == action.name do
      changeset
    else
      Ash.Changeset.for_update(changeset, action.name, %{}, opts)
    end
    |> Ash.Changeset.timeout(opts[:timeout] || changeset.timeout)
  end

  defp commit(changeset, domain, opts) do
    can_atomic_update? =
      Ash.DataLayer.data_layer_can?(changeset.resource, {:atomic, :update})

    result =
      changeset
      |> then(fn changeset ->
        if Enum.empty?(changeset.relationships) do
          changeset
        else
          Ash.Changeset.before_action(
            changeset,
            &Ash.Actions.ManagedRelationships.setup_managed_belongs_to_relationships(
              &1,
              opts[:actor],
              authorize?: opts[:authorize?],
              actor: opts[:actor]
            )
          )
        end
      end)
      |> Ash.Changeset.with_hooks(
        fn
          %{atomics: atomics} when atomics != [] and not can_atomic_update? ->
            {:error,
             Ash.Error.Invalid.AtomicsNotSupported.exception(
               resource: changeset.resource,
               action_type: :update
             )}

          changeset ->
            changeset =
              changeset
              |> Ash.Changeset.hydrate_atomic_refs(opts[:actor])
              |> Ash.Changeset.apply_atomic_constraints(opts[:actor])
              |> Ash.Changeset.set_action_select()

            case Ash.Actions.ManagedRelationships.setup_managed_belongs_to_relationships(
                   changeset,
                   opts[:actor],
                   actor: opts[:actor],
                   authorize?: opts[:authorize?]
                 ) do
              {:error, error} ->
                {:error, error}

              {changeset, manage_instructions} ->
                # Recompute changed? after setup_managed_belongs_to_relationships
                # may have set FK attributes via force_change_attribute (e.g. when
                # manage_relationship is called from before_transaction hooks on
                # update actions). Without this, the changed? flag computed before
                # the func callback would be false, causing the DB update to be
                # skipped entirely.
                changed? =
                  Ash.Changeset.changing_attributes?(changeset) or
                    not Enum.empty?(changeset.atomics)

                changeset =
                  changeset
                  |> Ash.Changeset.put_context(
                    :changed?,
                    changeset.context[:changed?] || changed?
                  )
                  |> Ash.Changeset.require_values(
                    :update,
                    true
                  )
                  |> Ash.Changeset.require_values(
                    :update,
                    false,
                    changeset.action.require_attributes
                  )

                changeset = set_tenant(changeset)

                if changeset.valid? do
                  if changeset.action.manual do
                    {mod, action_opts} = changeset.action.manual

                    if result = changeset.context[:private][:action_result] do
                      add_tenant(result, changeset)
                    else
                      changeset
                      |> Ash.Changeset.set_defaults(:update, true)
                      |> then(fn cs ->
                        Ash.Resource.ManualUpdate.update(
                          mod,
                          cs,
                          action_opts,
                          %Ash.Resource.ManualUpdate.Context{
                            select: changeset.select,
                            actor: opts[:actor],
                            source_context: changeset.context,
                            tenant: changeset.tenant,
                            authorize?: opts[:authorize?],
                            domain: changeset.domain
                          }
                        )
                        |> validate_manual_action_return_result!(
                          changeset.resource,
                          changeset.action
                        )
                      end)
                      |> add_tenant(changeset)
                      |> manage_relationships(domain, changeset,
                        actor: opts[:actor],
                        authorize?: opts[:authorize?]
                      )
                    end
                  else
                    cond do
                      result = changeset.context[:private][:action_result] ->
                        result
                        |> add_tenant(changeset)
                        |> manage_relationships(domain, changeset,
                          actor: opts[:actor],
                          authorize?: opts[:authorize?]
                        )

                      changeset.context.changed? ->
                        changeset =
                          if Enum.empty?(changeset.attributes) &&
                               Ash.DataLayer.data_layer_can?(changeset.resource, :atomic_update) do
                            Ash.Changeset.atomic_defaults(changeset)
                          else
                            Ash.Changeset.set_defaults(changeset, :update, true)
                          end

                        case Ash.Changeset.handle_allow_nil_atomics(changeset, opts[:actor]) do
                          %Ash.Changeset{valid?: true} = changeset ->
                            changeset.resource
                            |> Ash.DataLayer.update(changeset)
                            |> case do
                              {:ok, data} ->
                                {:ok, %{data | __metadata__: changeset.data.__metadata__}}

                              {:error, :no_rollback, error} ->
                                {:error, :no_rollback, error}

                              {:error, error} ->
                                {:error, error}
                            end
                            |> Helpers.rollback_if_in_transaction(
                              changeset.resource,
                              changeset
                            )
                            |> add_tenant(changeset)
                            |> manage_relationships(domain, changeset,
                              actor: opts[:actor],
                              authorize?: opts[:authorize?]
                            )

                          %Ash.Changeset{valid?: false} = changeset ->
                            {:error, changeset}
                        end

                      true ->
                        result =
                          if is_nil(changeset.filter) do
                            {:ok, changeset.data}
                          else
                            {:ok, record_filter} =
                              Ash.Filter.get_filter(changeset.resource, changeset.data)

                            changeset.resource
                            |> Ash.Query.set_tenant(changeset.tenant)
                            |> Ash.Query.do_filter(changeset.filter)
                            |> Ash.Query.do_filter(record_filter)
                            |> Ash.Query.as_of(Ash.Temporal.resolve_write_as_of(changeset.as_of))
                            |> Ash.Query.select(changeset.action_select)
                            |> Ash.Query.data_layer_query()
                            |> case do
                              {:ok, data_layer_query} ->
                                data_layer_query
                                |> Ash.DataLayer.run_query(changeset.resource)
                                |> case do
                                  {:ok, [record]} ->
                                    attribute_names =
                                      Ash.Resource.Info.attribute_names(changeset.resource)

                                    {:ok,
                                     Map.merge(
                                       changeset.data,
                                       Map.take(record, Enum.to_list(attribute_names))
                                     )}

                                  {:error, :no_rollback, error} ->
                                    {:error, :no_rollback, error}

                                  {:error, error} ->
                                    {:error, error}

                                  _ ->
                                    {:error,
                                     Ash.Error.Changes.StaleRecord.exception(
                                       resource: changeset.resource
                                     )}
                                end

                              {:error, error} ->
                                {:error, error}
                            end
                          end

                        result
                        |> Helpers.rollback_if_in_transaction(
                          changeset.resource,
                          changeset
                        )
                        |> add_tenant(changeset)
                        |> manage_relationships(domain, changeset,
                          actor: opts[:actor],
                          authorize?: opts[:authorize?]
                        )
                    end
                  end
                  |> case do
                    {:ok, result} ->
                      result =
                        Helpers.select(result, %{
                          resource: changeset.resource,
                          select: changeset.action_select
                        })

                      {:ok, result, %{notifications: manage_instructions.notifications}}

                    {:ok, result, notifications} ->
                      result =
                        Helpers.select(result, %{
                          resource: changeset.resource,
                          select: changeset.action_select
                        })

                      {:ok, result,
                       Map.update!(
                         notifications,
                         :notifications,
                         &(&1 ++ manage_instructions.notifications)
                       )}

                    {:error, error} ->
                      {:error, Ash.Changeset.add_error(changeset, error)}
                  end
                else
                  {:error, changeset}
                end
            end
        end,
        transaction?: Keyword.get(opts, :transaction?, true) && changeset.action.transaction?,
        rollback_on_error?: opts[:rollback_on_error?],
        notification_metadata: opts[:notification_metadata],
        return_notifications?: opts[:return_notifications?],
        transaction_metadata: %{
          type: :update,
          metadata: %{
            record: changeset.data,
            resource: changeset.resource,
            action: changeset.action.name,
            actor: opts[:actor]
          }
        }
      )

    case result do
      {:ok, updated, changeset, instructions} ->
        {:ok, updated, instructions}
        |> Helpers.load(changeset, domain,
          actor: opts[:actor],
          reuse_values?: true,
          action: Ash.Resource.Info.primary_action(changeset.resource, :read) || changeset.action,
          authorize?: opts[:authorize?],
          tracer: opts[:tracer]
        )
        |> Helpers.notify(changeset, opts)
        |> Helpers.select(changeset)
        |> Helpers.restrict_field_access(changeset)

      {:error, changeset} ->
        {:error, changeset}
    end
  end

  defp validate_manual_action_return_result!({:ok, %resource{}} = result, resource, _) do
    result
  end

  defp validate_manual_action_return_result!(
         {:ok, %resource{}, %{notifications: _notifications}} = result,
         resource,
         _
       ) do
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

      * {:ok, %Resource{}}
      * {:ok, %Resource{}, notifications}
      * {:error, error}

      Got:

      #{inspect(other)}
      """
  end

  defp manage_relationships(
         {:ok, updated, %{notifications: notifications}},
         domain,
         changeset,
         engine_opts
       ) do
    case manage_relationships({:ok, updated}, domain, changeset, engine_opts) do
      {:ok, updated, info} ->
        {:ok, updated, Map.update(info, :notifications, notifications, &(&1 ++ notifications))}

      other ->
        other
    end
  end

  defp manage_relationships({:ok, updated}, domain, changeset, engine_opts) do
    with {:ok, loaded} <-
           Ash.Actions.ManagedRelationships.load(domain, updated, changeset, engine_opts),
         {:ok, with_relationships, new_notifications} <-
           Ash.Actions.ManagedRelationships.manage_relationships(
             loaded,
             changeset,
             engine_opts[:actor],
             engine_opts
           ) do
      {:ok, with_relationships, %{notifications: new_notifications}}
    end
  end

  defp manage_relationships(other, _, _, _), do: other

  defp set_tenant(changeset) do
    if Helpers.get_multitenancy_from_context(changeset) in [:bypass, :bypass_all] do
      changeset
    else
      case Helpers.validate_changeset_multitenancy(changeset) do
        :ok -> handle_attribute_multitenancy(changeset)
        {:error, error} -> Ash.Changeset.add_error(changeset, error)
      end
    end
  end

  defp handle_multitenancy(changeset, action) do
    case Map.get(action, :multitenancy) || :enforce do
      :enforce ->
        changeset = handle_attribute_multitenancy(changeset)

        case Helpers.validate_changeset_multitenancy(changeset) do
          :ok -> changeset
          {:error, error} -> Ash.Changeset.add_error(changeset, error)
        end

      :allow_global ->
        handle_attribute_multitenancy(changeset)

      _ ->
        Ash.Changeset.set_context(changeset, %{
          shared: %{private: %{multitenancy: :bypass_all}}
        })
    end
  end

  defp handle_attribute_multitenancy(changeset) do
    if changeset.tenant &&
         Ash.Resource.Info.multitenancy_strategy(changeset.resource) == :attribute do
      attribute = Ash.Resource.Info.multitenancy_attribute(changeset.resource)

      {m, f, a} = Ash.Resource.Info.multitenancy_parse_attribute(changeset.resource)
      attribute_value = apply(m, f, [changeset.to_tenant | a])

      Ash.Changeset.filter(changeset, expr(^ref(attribute) == ^attribute_value))
    else
      changeset
    end
  end
end
