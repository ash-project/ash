# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Can do
  @moduledoc """
  Contains the Ash.can function logic.
  """

  require Ash.Query
  require Logger

  @type subject ::
          Ash.Query.t()
          | Ash.Changeset.t()
          | Ash.ActionInput.t()
          | {Ash.Resource.t(), atom | Ash.Resource.Actions.action()}
          | {Ash.Resource.t(), atom | Ash.Resource.Actions.action(), input :: map}
          | {Ash.Resource.Record.t(), atom | Ash.Resource.Actions.action()}
          | {Ash.Resource.Record.t(), atom | Ash.Resource.Actions.action(), input :: map}

  @type check_entry :: subject() | {subject(), Keyword.t()}

  @type checks ::
          [check_entry()]
          | [{atom(), check_entry()}]

  @doc """
  Returns whether an actor can perform all of the given actions.

  You should prefer to use `Ash.can_do_all?/3` over this module, directly.

  Each entry in `checks` is the same shape accepted by `can?/3`, or `{subject, opts}`
  to provide per-check options. Per-check options are merged on top of the shared
  options, so values like `tenant` and `context` only need to be provided once.

  When `checks` is a keyword list, use `Ash.can_do_all/3` to get a map of results
  keyed by the provided names.

  Can raise an exception if `return_forbidden_error?` is truthy in opts or there's an error.
  """
  @spec can_do_all?(checks(), Ash.actor() | Ash.Scope.t(), Keyword.t()) ::
          boolean() | no_return()
  def can_do_all?(checks, actor_or_scope, opts \\ []) when is_list(checks) do
    opts =
      opts
      |> Keyword.put_new(:maybe_is, true)
      |> Keyword.put_new(:filter_with, :filter)
      |> Keyword.put_new(:short_circuit?, true)

    case can_do_all(checks, actor_or_scope, opts) do
      {:ok, results} ->
        results
        |> result_values()
        |> Enum.all?(fn
          true -> true
          false -> false
          :maybe -> opts[:maybe_is] == true
          other -> other == opts[:maybe_is]
        end)

      {:error, error} ->
        raise Ash.Error.to_ash_error(error)
    end
  end

  @doc """
  Returns whether an actor can perform each of the given actions.

  You should prefer to use `Ash.can_do_all/3` over this module, directly.

  Returns `{:ok, results}` where `results` is a list (when `checks` is a list) or a map
  (when `checks` is a keyword list). Each value is `true`, `false`, or `:maybe`.

  Each entry in `checks` is the same shape accepted by `can/3`, or `{subject, opts}`
  to provide per-check options. Per-check options are merged on top of the shared
  options, so values like `tenant` and `context` only need to be provided once.
  """
  @spec can_do_all(checks(), Ash.actor() | Ash.Scope.t(), Keyword.t()) ::
          {:ok, list(boolean() | :maybe) | map()}
          | {:error, Ash.Error.t()}
  def can_do_all(checks, actor_or_scope, opts \\ []) when is_list(checks) do
    opts = Keyword.put_new(opts, :short_circuit?, false)
    shared_opts = prepare_shared_opts(actor_or_scope, opts)
    {keyed?, entries} = normalize_checks(checks)
    short_circuit? = opts[:short_circuit?]

    entries
    |> Enum.reduce_while({:ok, []}, fn {key, subject, check_opts}, {:ok, acc} ->
      merged_opts = Keyword.merge(shared_opts, check_opts)

      with {:ok, domain} <- fetch_domain(subject, merged_opts),
           {:ok, result} <- evaluate_can(subject, domain, actor_or_scope, merged_opts) do
        entry = {key, result}
        acc = acc ++ [entry]

        if short_circuit? && result == false do
          {:halt, {:ok, acc}}
        else
          {:cont, {:ok, acc}}
        end
      else
        {:error, error} -> {:halt, {:error, error}}
      end
    end)
    |> case do
      {:ok, acc} -> {:ok, format_results(keyed?, acc)}
      other -> other
    end
  end

  @doc """
  Returns whether an actor can perform an action, query, or changeset.

  You should prefer to use `Ash.can?/3` over this module, directly.

  Can raise an exception if return_forbidden_error is truthy in opts or there's an error.
  """
  @spec can?(subject(), Ash.Domain.t(), Ash.Resource.Record.t(), Keyword.t()) ::
          boolean() | no_return()
  def can?(action_or_query_or_changeset, domain, actor, opts \\ []) do
    opts =
      opts
      |> Keyword.put_new(:maybe_is, true)
      |> Keyword.put_new(:filter_with, :filter)

    case can(action_or_query_or_changeset, domain, actor, opts) do
      {:ok, :maybe} ->
        opts[:maybe_is]

      {:ok, result} ->
        result

      {:ok, true, _} ->
        true

      {:ok, false, error} ->
        if opts[:return_forbidden_error?] do
          raise Ash.Error.to_ash_error(error)
        else
          false
        end

      {:error, error} ->
        raise Ash.Error.to_ash_error(error)
    end
  end

  @doc """
  Returns a an ok tuple if the actor can perform the action, query, or changeset,
  an error tuple if an error happens, and a ok tuple with maybe if maybe is set to true
  or not set.

  You should prefer to use `Ash.can/3` over this module, directly.

  Note: `maybe_is` is set to `:maybe`, if not set.
  """
  @spec can(subject(), Ash.Domain.t(), Ash.actor() | Ash.Scope.t(), Keyword.t()) ::
          {:ok, boolean() | :maybe}
          | {:ok, boolean(), term()}
          | {:ok, boolean(), Ash.Changeset.t(), Ash.Query.t()}
          | {:error, Ash.Error.t()}
  def can(action_or_query_or_changeset, domain, actor_or_scope, opts \\ []) do
    opts = Keyword.put_new(opts, :maybe_is, :maybe)
    opts = Keyword.put_new(opts, :run_queries?, true)
    opts = Keyword.put_new(opts, :filter_with, :filter)
    pre_flight? = Keyword.get(opts, :pre_flight?, true)

    context =
      Ash.Helpers.deep_merge_maps(opts[:context] || %{}, %{
        private: %{pre_flight_authorization?: pre_flight?}
      })

    {actor, opts} = resolve_actor_and_opts(actor_or_scope, opts)

    opts = Keyword.update(opts, :context, context, &Ash.Helpers.deep_merge_maps(&1, context))

    {resource, action_or_query_or_changeset, input, opts} =
      case resource_subject_input(action_or_query_or_changeset, domain, actor, opts) do
        {resource, action_or_query_or_changeset, input, new_opts} ->
          {resource, action_or_query_or_changeset, input, Keyword.merge(new_opts, opts)}

        {resource, action_or_query_or_changeset, input} ->
          {resource, action_or_query_or_changeset, input, opts}
      end

    check_actor_as_of!(actor, Ash.Temporal.resolve_write_as_of(opts[:as_of]))

    subject =
      build_subject(action_or_query_or_changeset, resource, input, actor, pre_flight?, opts)

    if opts[:validate?] && !subject.valid? do
      {:ok, false, Ash.Error.to_error_class(subject.errors)}
    else
      subject = %{subject | domain: domain}

      reuse_values? = Keyword.get(opts, :reuse_values?, false)

      opts =
        if pre_flight? && !reuse_values? && opts[:data] do
          fields = [:__metadata__ | Enum.to_list(Ash.Resource.Info.attribute_names(resource))]

          Keyword.update!(opts, :data, fn data ->
            data
            |> List.wrap()
            |> Enum.map(fn record ->
              struct(resource, Map.take(record, fields))
            end)
          end)
        else
          opts
        end

      subject =
        case subject do
          %Ash.Query{} ->
            subject

          %Ash.Changeset{} = changeset ->
            if pre_flight? && !reuse_values? && is_struct(changeset.data, resource) do
              fields = [:__metadata__ | Enum.to_list(Ash.Resource.Info.attribute_names(resource))]

              %{changeset | data: struct(resource, Map.take(changeset.data, fields))}
            else
              changeset
            end

          %Ash.ActionInput{} ->
            subject
        end
        |> Ash.Subject.set_context(%{
          private: %{
            authorizer_log?: opts[:log?] || false,
            log_policy_breakdown?: opts[:log_policy_breakdown?]
          }
        })

      case Ash.Domain.Info.resource(domain, resource) do
        {:ok, _} ->
          Ash.Actions.Helpers.authorization_span(subject, :run_checks, opts, fn ->
            domain
            |> run_check(actor, subject, opts)
            |> alter_source(domain, actor, subject, opts)
          end)

        {:error, error} ->
          {:error, error}
      end
    end
  end

  # An actor's attributes are trusted exactly as provided, but a temporal authorization reads
  # data `as_of` its instant. If the actor was fetched as of a *different* instant than the
  # one being authorized, the decision mixes the actor's state at one time with data at
  # another — a silent inconsistency. Reject it. (Only compares when both are concrete
  # instants: a `:now`/absent `as_of`, or an actor with no `as_of` stamp — e.g. a
  # non-temporal actor — has nothing to conflict and is allowed through.)
  defp check_actor_as_of!(actor, %DateTime{} = as_of) do
    case actor do
      %{__metadata__: %{as_of: %DateTime{} = actor_as_of}} ->
        if DateTime.compare(actor_as_of, as_of) != :eq do
          raise ArgumentError, """
          Mismatched `as_of` between the actor and the authorization request.

          The actor was fetched as of #{inspect(actor_as_of)}, but authorization was requested
          as of #{inspect(as_of)}. An actor's attributes are trusted as provided, while data is
          read as of the query's instant — mixing two different instants yields inconsistent
          authorization decisions.

          Fetch the actor as of the same instant you are authorizing:

              actor = Ash.get!(Resource, id, as_of: as_of)

          See the "Authorization" section of the "Temporal Resources" guide.
          """
        end

      _ ->
        :ok
    end
  end

  defp check_actor_as_of!(_actor, _as_of), do: :ok

  @doc """
  Evaluates field policies for the given fields in the context of the given
  action, query, or changeset, without needing any records in hand.

  You should prefer to use `Ash.can_see_fields?/4` or `Ash.can_see_fields/4`
  over this module, directly.

  Returns `{:ok, results}` where each requested field maps to `true`, `false`,
  or `{:filter, expr}` when its visibility depends on the record it is read
  from (i.e its field policies use filter checks).

  When a record is provided via the `:data` option (or the subject is a
  `{record, read_action}` tuple), record-dependent fields are instead resolved
  by evaluating their filters against that record. With `run_queries?: false`,
  filters that cannot be resolved from the record's in-memory values remain
  `{:filter, expr}` for the caller to collapse.
  """
  @spec evaluate_field_policies(
          subject() | Ash.Resource.t(),
          Ash.Domain.t(),
          Ash.actor() | Ash.Scope.t(),
          list(atom()),
          Keyword.t()
        ) :: {:ok, %{atom() => boolean() | {:filter, term()}}} | {:error, Ash.Error.t()}
  def evaluate_field_policies(
        action_or_query_or_changeset,
        domain,
        actor_or_scope,
        fields,
        opts \\ []
      )

  def evaluate_field_policies(resource, domain, actor_or_scope, fields, opts)
      when is_atom(resource) do
    if Ash.Resource.Info.resource?(resource) do
      action = Ash.Resource.Info.primary_action!(resource, :read)
      evaluate_field_policies({resource, action}, domain, actor_or_scope, fields, opts)
    else
      raise ArgumentError,
        message: "Invalid resource/action/query/changeset \"#{inspect(resource)}\""
    end
  end

  def evaluate_field_policies(action_or_query_or_changeset, domain, actor_or_scope, fields, opts) do
    pre_flight? = Keyword.get(opts, :pre_flight?, true)

    context =
      Ash.Helpers.deep_merge_maps(opts[:context] || %{}, %{
        private: %{pre_flight_authorization?: pre_flight?}
      })

    {actor, opts} = resolve_actor_and_opts(actor_or_scope, opts)

    opts = Keyword.update(opts, :context, context, &Ash.Helpers.deep_merge_maps(&1, context))

    {resource, action_or_query_or_changeset, input, opts} =
      case resource_subject_input(action_or_query_or_changeset, domain, actor, opts) do
        {resource, action_or_query_or_changeset, input, new_opts} ->
          {resource, action_or_query_or_changeset, input, Keyword.merge(new_opts, opts)}

        {resource, action_or_query_or_changeset, input} ->
          {resource, action_or_query_or_changeset, input, opts}
      end

    validate_fields!(resource, fields)

    subject =
      build_subject(action_or_query_or_changeset, resource, input, actor, pre_flight?, opts)

    if is_nil(subject.action) do
      raise ArgumentError,
        message: """
        Cannot evaluate field policies for a #{inspect(subject.__struct__)} without an action.

        Use `for_read/3` (or the equivalent for your subject) to set an action first.
        """
    end

    subject = %{subject | domain: domain}

    case Ash.Domain.Info.resource(domain, resource) do
      {:ok, _} ->
        with {:ok, results} <-
               Ash.Authorizer.evaluate_field_policies(subject, fields,
                 actor: actor,
                 tenant: opts[:tenant],
                 domain: domain
               ) do
          resolve_filters_with_data(
            results,
            resource,
            opts[:data],
            actor,
            opts[:tenant],
            domain,
            Keyword.get(opts, :run_queries?, true)
          )
        end

      {:error, error} ->
        {:error, error}
    end
  end

  defp resolve_filters_with_data(
         results,
         _resource,
         nil,
         _actor,
         _tenant,
         _domain,
         _run_queries?
       ),
       do: {:ok, results}

  defp resolve_filters_with_data(results, resource, data, actor, tenant, domain, run_queries?) do
    # a `{record, read_action}` subject arrives as `data: [record]`
    records = List.wrap(data)

    if invalid = Enum.find(records, &(!is_struct(&1, resource))) do
      raise ArgumentError,
        message: """
        Invalid record provided in the `data` option when evaluating field policies: #{inspect(invalid)}

        Expected a record of #{inspect(resource)}.
        """
    end

    # Fields that share a filter expression came from the same field policy
    # group, so we only need to evaluate each expression once.
    filter_groups =
      results
      |> Enum.filter(&match?({_field, {:filter, _expr}}, &1))
      |> Enum.group_by(fn {_field, {:filter, expr}} -> expr end, fn {field, _value} -> field end)

    cond do
      Enum.empty?(filter_groups) ->
        {:ok, results}

      run_queries? ->
        run_filters_with_queries(results, filter_groups, records, actor, tenant, domain)

      true ->
        {:ok, eval_filters_in_memory(results, filter_groups, records, resource, actor, tenant)}
    end
  end

  defp run_filters_with_queries(results, filter_groups, records, actor, tenant, domain) do
    calculations =
      Enum.map(filter_groups, fn {expr, group_fields} ->
        {:ok, calculation} =
          Ash.Query.Calculation.new(
            {:__ash_field_visibility__, group_fields},
            Ash.Resource.Calculation.Expression,
            [expr: expr],
            :boolean,
            async?: false,
            actor: actor,
            tenant: tenant
          )

        calculation
      end)

    # `reuse_values?: true` evaluates the filters eagerly against the
    # records when possible, only dropping to the data layer for
    # references it can't resolve in memory.
    load_opts = [
      actor: actor,
      tenant: tenant,
      domain: domain,
      authorize?: false,
      reuse_values?: true
    ]

    case Ash.load(records, calculations, load_opts) do
      {:ok, loaded} ->
        loaded = List.wrap(loaded)

        resolved =
          Enum.reduce(filter_groups, results, fn {_expr, group_fields}, results ->
            visible? =
              Enum.all?(
                loaded,
                & &1.calculations[{:__ash_field_visibility__, group_fields}]
              )

            Enum.reduce(group_fields, results, &Map.put(&2, &1, visible?))
          end)

        {:ok, resolved}

      {:error, error} ->
        {:error, error}
    end
  end

  # Evaluates each filter against the record in memory only. Evaluations
  # that can't be resolved from the record's loaded values stay `{:filter,
  # expr}`, for the caller to collapse (e.g via the `filter_is` option),
  # though a definitive `false` always wins.
  defp eval_filters_in_memory(results, filter_groups, records, resource, actor, tenant) do
    Enum.reduce(filter_groups, results, fn {expr, group_fields}, results ->
      expr = Ash.Expr.fill_template(expr, actor: actor, tenant: tenant)

      value =
        Enum.reduce_while(records, true, fn record, value ->
          case Ash.Expr.eval(expr,
                 resource: resource,
                 record: record,
                 unknown_on_unknown_refs?: true
               ) do
            {:ok, falsey} when falsey in [false, nil] -> {:halt, false}
            {:ok, _} -> {:cont, value}
            _unknown_or_error -> {:cont, {:filter, expr}}
          end
        end)

      Enum.reduce(group_fields, results, &Map.put(&2, &1, value))
    end)
  end

  defp validate_fields!(resource, fields) do
    known =
      resource
      |> Ash.Resource.Info.fields([:attributes, :calculations, :aggregates])
      |> MapSet.new(& &1.name)

    case Enum.reject(fields, &MapSet.member?(known, &1)) do
      [] ->
        :ok

      invalid ->
        raise ArgumentError,
          message: """
          Invalid field(s) provided when evaluating field policies: #{inspect(invalid)}

          Only attributes, calculations and aggregates on #{inspect(resource)} are supported.
          Field policies do not apply to relationships.
          """
    end
  end

  defp resolve_actor_and_opts(actor_or_scope, opts) do
    if is_struct(actor_or_scope) and Ash.Scope.ToOpts.impl_for(actor_or_scope) do
      opts
      |> Keyword.put(:scope, actor_or_scope)
      |> Ash.Actions.Helpers.apply_scope_to_opts()
      |> Keyword.pop(:actor)
    else
      {actor_or_scope,
       opts |> Ash.Actions.Helpers.apply_scope_to_opts() |> Keyword.delete(:actor)}
    end
  end

  defp build_subject(action_or_query_or_changeset, resource, input, actor, pre_flight?, opts) do
    case action_or_query_or_changeset do
      %Ash.ActionInput{} = action_input ->
        action_input
        |> Ash.ActionInput.set_tenant(opts[:tenant] || action_input.tenant)
        |> Ash.ActionInput.set_as_of(opts[:as_of] || action_input.as_of)
        |> Ash.ActionInput.set_context(%{
          private: %{actor: actor, pre_flight_authorization?: pre_flight?}
        })

      %Ash.Query{} = query ->
        query
        |> Ash.Query.set_tenant(opts[:tenant] || query.tenant)
        |> Ash.Query.as_of(opts[:as_of] || query.as_of)
        |> Ash.Query.set_context(%{
          private: %{actor: actor, pre_flight_authorization?: pre_flight?}
        })

      %Ash.Changeset{} = changeset ->
        changeset
        |> Ash.Changeset.set_tenant(opts[:tenant] || changeset.tenant)
        |> Ash.Changeset.as_of(opts[:as_of] || changeset.as_of)
        |> Ash.Changeset.set_context(%{
          private: %{actor: actor, pre_flight_authorization?: pre_flight?}
        })

      %{type: :update, name: name} ->
        if opts[:data] do
          Ash.Changeset.for_update(opts[:data], name, input,
            actor: actor,
            tenant: opts[:tenant],
            as_of: opts[:as_of],
            context: opts[:context]
          )
        else
          resource
          |> struct()
          |> Ash.Changeset.for_update(name, input,
            actor: actor,
            tenant: opts[:tenant],
            as_of: opts[:as_of],
            context: opts[:context]
          )
        end

      %{type: :create, name: name} ->
        Ash.Changeset.for_create(resource, name, input,
          actor: actor,
          tenant: opts[:tenant],
          as_of: opts[:as_of],
          context: opts[:context]
        )

      %{type: :read, name: name} ->
        Ash.Query.for_read(resource, name, input,
          actor: actor,
          tenant: opts[:tenant],
          as_of: opts[:as_of],
          context: opts[:context]
        )

      %{type: :destroy, name: name} ->
        if opts[:data] do
          Ash.Changeset.for_destroy(opts[:data], name, input,
            actor: actor,
            tenant: opts[:tenant],
            as_of: opts[:as_of],
            context: opts[:context]
          )
        else
          resource
          |> struct()
          |> Ash.Changeset.for_destroy(name, input,
            actor: actor,
            tenant: opts[:tenant],
            as_of: opts[:as_of],
            context: opts[:context]
          )
        end

      %{type: :action, name: name} ->
        Ash.ActionInput.for_action(resource, name, input,
          actor: actor,
          tenant: opts[:tenant],
          as_of: opts[:as_of],
          context: opts[:context]
        )

      _ ->
        raise ArgumentError,
          message: "Invalid action/query/changeset \"#{inspect(action_or_query_or_changeset)}\""
    end
  end

  defp resource_subject_input(action_or_query_or_changeset, domain, actor, opts) do
    case action_or_query_or_changeset do
      %Ash.Query{} = query ->
        {query.resource, query, nil}

      %Ash.Changeset{} = changeset ->
        {changeset.resource, changeset, nil}

      %Ash.ActionInput{} = input ->
        {input.resource, input, nil}

      {resource, name} when is_atom(name) and is_atom(resource) ->
        action =
          Ash.Resource.Info.action(resource, name) ||
            raise ArgumentError, "No such action #{name} on #{inspect(resource)}"

        resource_subject_input(
          {resource, action, %{}},
          domain,
          actor,
          opts
        )

      {resource, name, input} when is_atom(name) and is_atom(resource) and not is_nil(name) ->
        action =
          Ash.Resource.Info.action(resource, name) ||
            raise ArgumentError, "No such action #{name} on #{inspect(resource)}"

        resource_subject_input(
          {resource, action, input},
          domain,
          actor,
          opts
        )

      {%Ash.Query{} = query, name} ->
        query
        |> Ash.Query.for_read(name, %{},
          actor: actor,
          tenant: opts[:tenant],
          context: opts[:context]
        )
        |> resource_subject_input(domain, actor, opts)

      {%Ash.Changeset{} = changeset, name} ->
        changeset
        |> Ash.Changeset.for_action(name, %{},
          actor: actor,
          tenant: opts[:tenant],
          context: opts[:context]
        )
        |> resource_subject_input(domain, actor, opts)

      {%Ash.ActionInput{} = input, name} ->
        input
        |> Ash.ActionInput.for_action(name, %{},
          actor: actor,
          tenant: opts[:tenant],
          context: opts[:context]
        )
        |> resource_subject_input(domain, actor, opts)

      {%Ash.Query{} = query, name, input} ->
        query
        |> Ash.Query.for_read(name, input,
          actor: actor,
          tenant: opts[:tenant],
          context: opts[:context]
        )
        |> resource_subject_input(domain, actor, opts)

      {%Ash.Changeset{} = changeset, name, input} ->
        changeset
        |> Ash.Changeset.for_action(name, input,
          actor: actor,
          tenant: opts[:tenant],
          context: opts[:context]
        )
        |> resource_subject_input(domain, actor, opts)

      {%Ash.ActionInput{} = input, name, action_input} ->
        input
        |> Ash.ActionInput.for_action(name, action_input,
          actor: actor,
          tenant: opts[:tenant],
          context: opts[:context]
        )
        |> resource_subject_input(domain, actor, opts)

      {%resource{} = record, name}
      when is_atom(name) and is_atom(resource) and not is_nil(name) ->
        action =
          Ash.Resource.Info.action(resource, name) ||
            raise ArgumentError, "No such action #{name} on #{inspect(resource)}"

        resource_subject_input(
          {record, action, %{}},
          domain,
          actor,
          opts
        )

      {%resource{} = record, name, input}
      when is_atom(name) and is_atom(resource) and not is_nil(name) ->
        action =
          Ash.Resource.Info.action(resource, name) ||
            raise ArgumentError, "No such action #{name} on #{inspect(resource)}"

        resource_subject_input(
          {record, action, input},
          domain,
          actor,
          opts
        )

      {resource, %struct{} = action}
      when struct in [
             Ash.Resource.Actions.Create,
             Ash.Resource.Actions.Read,
             Ash.Resource.Actions.Update,
             Ash.Resource.Actions.Destroy,
             Ash.Resource.Actions.Action
           ] ->
        resource_subject_input({resource, action, %{}}, domain, actor, opts)

      {%resource{} = record, %Ash.Resource.Actions.Read{} = action, input} ->
        {resource,
         Ash.Query.for_read(resource, action.name, input,
           domain: domain,
           tenant: opts[:tenant],
           context: opts[:context],
           actor: actor
         ), input, data: [record]}

      {%resource{}, %Ash.Resource.Actions.Action{} = action, input} ->
        {resource,
         Ash.ActionInput.for_action(resource, action.name, input,
           domain: domain,
           tenant: opts[:tenant],
           context: opts[:context],
           actor: actor
         ), input}

      {%resource{}, %Ash.Resource.Actions.Create{} = action, input} ->
        {resource,
         Ash.Changeset.for_create(resource, action.name, input,
           domain: domain,
           tenant: opts[:tenant],
           context: opts[:context],
           actor: actor
         ), input}

      {%resource{} = record, %struct{} = action, input}
      when struct in [
             Ash.Resource.Actions.Update,
             Ash.Resource.Actions.Destroy
           ] ->
        {resource,
         Ash.Changeset.for_action(record, action.name, input,
           domain: domain,
           tenant: opts[:tenant],
           context: opts[:context],
           actor: actor
         ), input}

      {resource, %Ash.Resource.Actions.Read{} = action, input} ->
        {resource,
         Ash.Query.for_read(resource, action.name, input,
           domain: domain,
           tenant: opts[:tenant],
           context: opts[:context],
           actor: actor
         ), input}

      {resource, %Ash.Resource.Actions.Action{} = action, input} ->
        {resource,
         Ash.ActionInput.for_action(resource, action.name, input,
           domain: domain,
           tenant: opts[:tenant],
           context: opts[:context],
           actor: actor
         ), input}

      {resource, %Ash.Resource.Actions.Create{} = action, input} ->
        {resource,
         Ash.Changeset.for_create(resource, action.name, input,
           domain: domain,
           tenant: opts[:tenant],
           context: opts[:context],
           actor: actor
         ), input}

      {resource, %struct{} = action, input}
      when struct in [
             Ash.Resource.Actions.Update,
             Ash.Resource.Actions.Destroy
           ] ->
        {resource, action, input}

      {resource, action} ->
        raise ArgumentError, """
        If providing an update or destroy action, you must provide a record to update or destroy.

        Got: #{inspect({resource, action})}
        """
    end
  end

  defp alter_source({:ok, true, query}, domain, actor, %Ash.Changeset{} = subject, opts) do
    create_pending = get_in(query.context || %{}, [:private, :create_authorize_results_pending])

    changeset_pending =
      get_in(query.context || %{}, [:private, :changeset_authorize_results_pending])

    cond do
      create_pending && subject.action_type == :create ->
        subject = install_create_authorize_results(subject, actor, opts, create_pending)

        case alter_source({:ok, true}, domain, actor, subject, opts) do
          {:ok, true, new_subject} -> {:ok, true, new_subject}
          other -> other
        end

      changeset_pending && subject.action_type in [:update, :destroy] ->
        subject =
          install_changeset_authorize_results(subject, actor, opts, changeset_pending, query)

        case alter_source({:ok, true}, domain, actor, subject, opts) do
          {:ok, true, new_subject} -> {:ok, true, new_subject}
          other -> other
        end

      true ->
        case alter_source(
               {:ok, true},
               domain,
               actor,
               subject,
               Keyword.put(opts, :base_query, query)
             ) do
          {:ok, true, new_subject} -> {:ok, true, new_subject, query}
          other -> other
        end
    end
  end

  defp alter_source({:ok, true, query}, domain, actor, _subject, opts) do
    alter_source({:ok, true}, domain, actor, query, opts)
  end

  defp alter_source({:ok, true}, domain, actor, subject, opts) do
    if opts[:alter_source?] do
      subject.resource
      |> Ash.Resource.Info.authorizers()
      |> case do
        [] ->
          {:ok, true, subject}

        authorizers ->
          Enum.reduce_while(authorizers, {:ok, true, subject}, fn authorizer, acc ->
            {subject, base_query} =
              case acc do
                {:ok, true, subject} -> {subject, opts[:base_query]}
                {:ok, true, subject, query} -> {subject, query}
              end

            case alter_subject(
                   subject,
                   authorizer,
                   domain,
                   actor,
                   Keyword.put(opts, :base_query, base_query)
                 ) do
              {:ok, true, _subject} = altered -> {:cont, altered}
              {:ok, true, _subject, _query} = altered -> {:cont, altered}
              other -> {:halt, other}
            end
          end)
      end
    else
      {:ok, true}
    end
  end

  defp alter_source(other, _, _, _, _), do: other

  defp alter_subject(subject, authorizer, domain, actor, opts) do
    authorizer_state =
      Ash.Authorizer.initial_state(
        authorizer,
        actor,
        subject.resource,
        subject.action,
        domain
      )

    context = %{
      actor: actor,
      tenant: subject.to_tenant,
      domain: domain,
      resource: subject.resource,
      query: nil,
      changeset: nil,
      action_input: nil,
      subject: subject
    }

    case subject do
      %Ash.Query{} = query ->
        alter_query(query, authorizer, authorizer_state, context, opts)

      %Ash.Changeset{} = changeset ->
        context = Map.put(context, :changeset, changeset)

        with {:ok, changeset, authorizer_state} <-
               Ash.Authorizer.add_calculations(
                 authorizer,
                 changeset,
                 authorizer_state,
                 context
               ) do
          if opts[:base_query] do
            case alter_query(opts[:base_query], authorizer, authorizer_state, context, opts) do
              {:ok, true, query} ->
                {:ok, true, changeset, query}

              other ->
                other
            end
          else
            {:ok, true, changeset}
          end
        end

      %Ash.ActionInput{} = action_input ->
        {:ok, true, action_input}
    end
  end

  defp alter_query(query, authorizer, authorizer_state, context, opts) do
    context = Map.put(context, :query, query)

    with {:ok, query, _} <-
           Ash.Authorizer.add_calculations(
             authorizer,
             query,
             authorizer_state,
             context
           ),
         {:ok, new_filter} <-
           Ash.Authorizer.alter_filter(
             authorizer,
             authorizer_state,
             query.filter,
             context
           ),
         {:ok, hydrated} <-
           Ash.Filter.hydrate_refs(new_filter, %{
             resource: query.resource,
             public?: false
           }),
         hydrated <- fill_template(hydrated, context, opts),
         {:ok, new_sort} <-
           Ash.Authorizer.alter_sort(
             authorizer,
             authorizer_state,
             query.sort,
             context
           ) do
      {:ok, true, %{query | filter: hydrated, sort: new_sort}}
    end
  end

  defp fill_template(expr, context, opts) do
    {:ok, expr} =
      Ash.Filter.hydrate_refs(expr, %{
        resource: context.resource,
        public?: false
      })

    if opts[:atomic_changeset] do
      Ash.Expr.fill_template(
        expr,
        actor: context.actor,
        tenant: opts[:atomic_changeset].to_tenant,
        args: opts[:atomic_changeset].arguments,
        context: opts[:atomic_changeset].context,
        changeset: opts[:atomic_changeset]
      )
    else
      expr
    end
  end

  defp run_check(domain, actor, subject, opts) do
    authorizers =
      Ash.Resource.Info.authorizers(subject.resource)
      |> Enum.map(fn authorizer ->
        authorizer_state =
          Ash.Authorizer.initial_state(
            authorizer,
            actor,
            subject.resource,
            subject.action,
            domain
          )

        context = %{
          actor: actor,
          tenant: subject.to_tenant,
          domain: domain,
          resource: subject.resource,
          query: nil,
          changeset: nil,
          action_input: nil,
          subject: subject
        }

        context =
          case subject do
            %Ash.Query{} -> Map.put(context, :query, subject)
            %Ash.Changeset{} -> Map.put(context, :changeset, subject)
            %Ash.ActionInput{} -> Map.put(context, :action_input, subject)
          end

        {authorizer, authorizer_state, context}
      end)

    base_query =
      case subject do
        %Ash.Query{} = query ->
          opts[:base_query] || query

        _ ->
          opts[:base_query]
      end

    case authorizers do
      [] ->
        if opts[:log?] do
          Logger.info("No authorizers present on #{inspect(subject.resource)}")
        end

        {:ok, true}

      authorizers ->
        authorizers
        |> Enum.reduce_while(
          {false, base_query, []},
          fn {authorizer, authorizer_state, context}, {_authorized?, query, authorizers} ->
            case Ash.Authorizer.strict_check(authorizer, authorizer_state, context) do
              {:error, %{class: :forbidden} = e} when is_exception(e) ->
                {:halt, {false, e, {authorizer, authorizer_state, context}}}

              {:error, error} ->
                {:halt, {:error, authorizer, error}}

              {:authorized, authorizer_state} ->
                {:cont, {true, query, [{authorizer, authorizer_state, context} | authorizers]}}

              _ when not is_nil(context.action_input) ->
                raise """
                Cannot use filter or runtime checks with generic actions

                Failed when authorizing #{inspect(subject.resource)}.#{subject.action.name}
                """

              {:filter, authorizer_state, filter} ->
                filter = fill_template(filter, context, opts)

                {:cont,
                 {true,
                  apply_filter(
                    query,
                    subject,
                    domain,
                    filter,
                    authorizer,
                    authorizer_state,
                    context,
                    opts
                  ), [{authorizer, authorizer_state, context} | authorizers]}}

              {:filter, filter} ->
                filter = fill_template(filter, context, opts)

                {:cont,
                 {true,
                  apply_filter(
                    query,
                    subject,
                    domain,
                    filter,
                    authorizer,
                    authorizer_state,
                    context,
                    opts
                  ), [{authorizer, authorizer_state, context} | authorizers]}}

              {:continue, authorizer_state} ->
                cond do
                  match?(%Ash.Changeset{action_type: :create}, subject) ->
                    {:cont,
                     {true,
                      stash_create_pending(
                        query,
                        subject,
                        domain,
                        authorizer,
                        authorizer_state,
                        context
                      ), [{authorizer, authorizer_state, context} | authorizers]}}

                  opts[:no_check?] ->
                    {:halt,
                     opts[:on_must_pass_strict_check] ||
                       {:error, {authorizer, authorizer_state, context},
                        Ash.Authorizer.exception(
                          authorizer,
                          :must_pass_strict_check,
                          authorizer_state
                        )}}

                  opts[:alter_source?] || !match?(%Ash.Query{}, subject) ->
                    query_with_hook =
                      Ash.Query.authorize_results(
                        or_query(query, subject.resource, domain, subject),
                        fn query, results ->
                          context = Map.merge(context, %{data: results, query: query})

                          case check_with_span(authorizer, authorizer_state, context, opts) do
                            :authorized ->
                              {:ok, results}

                            {:error, :forbidden, authorizer_state} ->
                              {:error,
                               Ash.Authorizer.exception(authorizer, :forbidden, authorizer_state)}

                            {:error, error} ->
                              {:error, error}

                            {:data, data} ->
                              {:ok, data}
                          end
                        end
                      )

                    {:cont,
                     {true, query_with_hook,
                      [{authorizer, authorizer_state, context} | authorizers]}}

                  opts[:maybe_is] == false ->
                    {:halt,
                     {false, Ash.Authorizer.exception(authorizer, :forbidden, authorizer_state),
                      {authorizer, authorizer_state, context}}}

                  true ->
                    {:halt,
                     {:maybe, nil, [{authorizer, authorizer_state, context} | authorizers]}}
                end

              {:filter_and_continue, filter, authorizer_state} ->
                filter = fill_template(filter, context, opts)

                cond do
                  match?(%Ash.Changeset{action_type: :create}, subject) ->
                    {:cont,
                     {true,
                      apply_filter(
                        query,
                        subject,
                        domain,
                        filter,
                        authorizer,
                        authorizer_state,
                        context,
                        Keyword.put(opts, :create_filter_kind, :filter_and_continue)
                      ), [{authorizer, authorizer_state, context} | authorizers]}}

                  opts[:no_check?] ->
                    {:halt,
                     opts[:on_must_pass_strict_check] ||
                       {:error, {authorizer, authorizer_state, context},
                        Ash.Authorizer.exception(
                          authorizer,
                          :must_pass_strict_check,
                          authorizer_state
                        )}}

                  opts[:alter_source?] || !match?(%Ash.Query{}, subject) ->
                    query_with_hook =
                      query
                      |> apply_filter(
                        subject,
                        domain,
                        filter,
                        authorizer,
                        authorizer_state,
                        context,
                        opts
                      )
                      |> Ash.Query.authorize_results(fn query, results ->
                        context = Map.merge(context, %{data: results, query: query})

                        case check_with_span(authorizer, authorizer_state, context, opts) do
                          :authorized ->
                            {:ok, results}

                          {:error, :forbidden, authorizer_state} ->
                            {:error,
                             Ash.Authorizer.exception(authorizer, :forbidden, authorizer_state)}

                          {:error, error} ->
                            {:error, error}

                          {:data, data} ->
                            {:ok, data}
                        end
                      end)

                    {:cont,
                     {true, query_with_hook,
                      [{authorizer, authorizer_state, context} | authorizers]}}

                  opts[:maybe_is] == false ->
                    {:halt,
                     {false, Ash.Authorizer.exception(authorizer, :forbidden, authorizer_state),
                      {authorizer, authorizer_state, context}}}

                  true ->
                    {:halt,
                     {:maybe, nil, [{authorizer, authorizer_state, context} | authorizers]}}
                end
            end
          end
        )
        |> case do
          {:error, _authorizer, error} ->
            {:error, error}

          # `on_must_pass_strict_check` values are returned as-is
          {:error, error} ->
            {:error, error}

          {true, nil, _} ->
            {:ok, true}

          {true, query, authorizers} when not is_nil(query) ->
            if opts[:run_queries?] do
              run_queries(subject, actor, opts, authorizers, query)
            else
              if opts[:alter_source?] do
                {:ok, true, query}
              else
                {:ok, :maybe}
              end
            end

          {false, error, authorizer} ->
            if opts[:return_forbidden_error?] do
              {:ok, false, error || authorizer_exception([authorizer])}
            else
              {:ok, false}
            end

          {:maybe, _v, authorizers} ->
            if opts[:maybe_is] == false && opts[:return_forbidden_error?] do
              {:ok, false, authorizer_exception(authorizers)}
            else
              {:ok, opts[:maybe_is]}
            end
        end
    end
  end

  defp run_changeset_query(
         %Ash.Changeset{data: data, resource: resource, tenant: tenant} = changeset,
         actor,
         opts,
         authorizers,
         query
       ) do
    subject = changeset
    pkey = Ash.Resource.Info.primary_key(resource)
    pkey_value = Map.take(data, pkey)

    query =
      Map.update!(query, :filter, fn filter ->
        Ash.Expr.fill_template(
          filter,
          actor: actor,
          tenant: changeset.to_tenant,
          args: changeset.arguments,
          context: changeset.context,
          changeset: changeset
        )
      end)

    if pkey_value |> Map.values() |> Enum.any?(&is_nil/1) do
      {:ok, :maybe}
    else
      query
      |> Ash.Query.do_filter(pkey_value)
      |> Ash.Query.set_tenant(tenant)
      |> select_for_authorize_results()
      |> Ash.Actions.Read.add_calc_context_to_query(
        actor,
        true,
        query.tenant,
        opts[:tracer],
        query.domain,
        expand?: false,
        parent_stack: Ash.Actions.Read.parent_stack_from_context(subject.context),
        source_context: subject.context
      )
      |> Ash.Query.data_layer_query()
      |> case do
        {:ok, data_layer_query} ->
          data_layer_query
          |> Ash.DataLayer.run_query(resource)
          |> Ash.Actions.Helpers.rollback_if_in_transaction(query.resource, query)
          |> case do
            {:ok, results} ->
              case Ash.Actions.Read.run_authorize_results(query, results) do
                {:ok, []} ->
                  if opts[:return_forbidden_error?] do
                    {:ok, false, authorizer_exception(authorizers)}
                  else
                    {:ok, false}
                  end

                {:ok, [_]} ->
                  {:ok, true}

                {:error, error} ->
                  if opts[:return_forbidden_error?] do
                    {:ok, false, error}
                  else
                    {:ok, false}
                  end
              end

            {:error, error} ->
              {:error, error}

            _ ->
              if opts[:return_forbidden_error?] do
                {:ok, false, authorizer_exception(authorizers)}
              else
                {:ok, false}
              end
          end

        {:error, error} ->
          {:error, error}
      end
    end
  end

  # The records this query returns are only counted, unless a check is run
  # against them with `check/4`. That check reads their attributes, so it must
  # get the whole record and not just the primary key. The whole record includes
  # the attributes that are not selected by default: a data layer that left one
  # out would give the check `nil` for it.
  defp select_for_authorize_results(%{authorize_results: []} = query) do
    Ash.Query.select(query, [])
  end

  defp select_for_authorize_results(query) do
    Ash.Query.select(
      query,
      Enum.map(Ash.Resource.Info.attributes(query.resource), & &1.name),
      replace?: true
    )
  end

  defp defer_changeset_authorization?(changeset, query, opts) do
    cond do
      !opts[:alter_source?] ->
        false

      query.authorize_results == [] ->
        false

      Ash.DataLayer.in_transaction?(changeset.resource) ->
        false

      !Ash.DataLayer.data_layer_can?(changeset.resource, :transact) ->
        false

      changeset.action && changeset.action.transaction? == false ->
        false

      changeset.before_transaction != [] or changeset.around_transaction != [] ->
        raise """
        Cannot run runtime policy checks for #{inspect(changeset.resource)}.#{changeset.action.name}

        Runtime checks (`access_type :runtime`) on update and destroy actions are evaluated inside the
        action's transaction, but this changeset has `before_transaction` or `around_transaction` hooks,
        which run outside of the transaction and would run before authorization.

        Either remove those hooks, wrap the action in a transaction yourself (e.g `Ash.transaction/2`),
        or restructure the policy to use only filter and/or strict checks.
        """

      true ->
        true
    end
  end

  defp stash_changeset_pending(query, authorizers) do
    Ash.Query.set_context(query, %{
      private: %{changeset_authorize_results_pending: authorizers}
    })
  end

  defp install_changeset_authorize_results(changeset, actor, opts, authorizers, query) do
    Ash.Changeset.before_action(
      changeset,
      fn changeset ->
        # `transaction?: false` can still be passed when running the action, in which
        # case runtime checks can't be evaluated safely. Fail loudly rather than
        # silently authorize.
        if Ash.DataLayer.in_transaction?(changeset.resource) do
          case run_changeset_query(changeset, actor, opts, authorizers, query) do
            {:ok, true} ->
              changeset

            {:ok, false, error} ->
              Ash.Changeset.add_error(changeset, error)

            {:ok, _} ->
              Ash.Changeset.add_error(changeset, authorizer_exception(authorizers))

            {:error, error} ->
              Ash.Changeset.add_error(changeset, error)
          end
        else
          raise """
          Cannot run runtime policy checks for #{inspect(changeset.resource)}.#{changeset.action.name}

          Runtime checks (`access_type :runtime`) on update and destroy actions must be evaluated inside
          the action's transaction, but the action is not running in a transaction.
          """
        end
      end,
      prepend?: true
    )
  end

  defp apply_filter(query, subject, domain, filter, authorizer, authorizer_state, context, opts) do
    resource = subject.resource
    filter = Ash.Filter.parse!(resource, filter).expression

    case subject do
      %Ash.Changeset{action_type: :create} ->
        kind = opts[:create_filter_kind] || :filter

        stash_create_pending(
          query,
          subject,
          domain,
          authorizer,
          authorizer_state,
          context,
          {kind, filter}
        )

      _ ->
        case opts[:filter_with] || :filter do
          :filter ->
            Ash.Query.filter(or_query(query, resource, domain, subject), ^filter)

          :error ->
            Ash.Query.filter(
              or_query(query, resource, domain, subject),
              if ^filter do
                true
              else
                error(Ash.Error.Forbidden.Placeholder, %{
                  authorizer: ^inspect(authorizer)
                })
              end
            )
            |> Ash.Query.set_context(%{
              private: %{authorizer_state: %{authorizer => authorizer_state}}
            })
        end
    end
  end

  defp stash_create_pending(
         query,
         subject,
         domain,
         authorizer,
         authorizer_state,
         context,
         disposition \\ {:continue, nil}
       ) do
    query = or_query(query, subject.resource, domain, subject)
    existing = get_in(query.context || %{}, [:private, :create_authorize_results_pending]) || []

    Ash.Query.set_context(query, %{
      private: %{
        create_authorize_results_pending: [
          {authorizer, authorizer_state, context, disposition} | existing
        ]
      }
    })
  end

  defp run_queries(subject, actor, opts, authorizers, query) do
    case subject do
      %Ash.Query{tenant: tenant} ->
        if opts[:data] do
          data = List.wrap(opts[:data])

          pkey = Ash.Resource.Info.primary_key(query.resource)

          if Enum.any?(data, fn record ->
               pkey |> Enum.map(&Map.get(record, &1)) |> Enum.any?(&is_nil/1)
             end) do
            {:ok, :maybe}
          else
            query
            |> Ash.Query.do_filter(Ash.pkey_filter(data, pkey))
            |> select_for_authorize_results()
            |> Ash.Query.set_tenant(tenant)
            |> Ash.Actions.Read.add_calc_context_to_query(
              actor,
              true,
              query.tenant,
              opts[:tracer],
              query.domain,
              expand?: false,
              parent_stack: Ash.Actions.Read.parent_stack_from_context(subject.context),
              source_context: subject.context
            )
            |> Ash.Query.data_layer_query()
            |> case do
              {:ok, data_layer_query} ->
                data_layer_query
                |> Ash.DataLayer.run_query(query.resource)
                |> Ash.Actions.Helpers.rollback_if_in_transaction(query.resource, query)
                |> case do
                  {:ok, results} ->
                    case Ash.Actions.Read.run_authorize_results(query, results) do
                      {:ok, results} ->
                        if Enum.count(results) == Enum.count(data) do
                          {:ok, true}
                        else
                          if opts[:return_forbidden_error?] do
                            {:ok, false, authorizer_exception(authorizers)}
                          else
                            {:ok, false}
                          end
                        end

                      {:error, error} ->
                        {:error, error}
                    end

                  {:error, error} ->
                    {:error, error}
                end

              {:error, error} ->
                {:error, error}
            end
          end
        else
          {:ok, true}
        end

      %Ash.Changeset{action_type: type} = changeset when type in [:update, :destroy] ->
        if defer_changeset_authorization?(changeset, query, opts) do
          {:ok, true, stash_changeset_pending(query, authorizers)}
        else
          run_changeset_query(changeset, actor, opts, authorizers, query)
        end

      %Ash.Changeset{action_type: :create} = changeset ->
        case get_in(query.context, [:private, :create_authorize_results_pending]) do
          nil ->
            raise Ash.Error.Forbidden.CannotFilterCreates,
              filter: query.filter,
              resource: changeset.resource,
              action: changeset.action && changeset.action.name

          _pending ->
            {:ok, true, query}
        end

      %Ash.Changeset{} = changeset ->
        raise Ash.Error.Forbidden.CannotFilterCreates,
          filter: query.filter,
          resource: changeset.resource,
          action: changeset.action && changeset.action.name
    end
  end

  defp install_create_authorize_results(changeset, actor, opts, pending) do
    cond do
      !Ash.DataLayer.data_layer_can?(changeset.resource, :transact) ->
        raise Ash.Error.Forbidden.CannotFilterCreates,
          filter: nil,
          resource: changeset.resource,
          action: changeset.action && changeset.action.name

      changeset.action && changeset.action.transaction? == false ->
        raise Ash.Error.Forbidden.CannotFilterCreates,
          filter: nil,
          resource: changeset.resource,
          action: changeset.action.name

      (changeset.before_transaction != [] or changeset.around_transaction != []) and
          not (changeset.action && changeset.action.allow_post_action_authorization?) ->
        raise Ash.Error.Forbidden.CannotFilterCreates,
          filter: nil,
          resource: changeset.resource,
          action: changeset.action && changeset.action.name,
          reason: :non_transactional_hooks

      true ->
        :ok
    end

    Enum.reduce(pending, changeset, fn entry, cs ->
      Ash.Changeset.authorize_results(cs, fn cs, [record] ->
        # Runtime guard: even though the install-time guard verified the data
        # layer supports transactions and the action's `transaction?` is true,
        # bulk creates accept a separate `transaction: false` option that can
        # bypass that wrapping. If we're not actually inside a transaction
        # when the hook fires, the post-insert authorization can't roll back
        # the row — fail loudly rather than silently authorize.
        if Ash.DataLayer.in_transaction?(cs.resource) do
          evaluate_create_pending(entry, cs, record, actor, opts)
        else
          raise Ash.Error.Forbidden.CannotFilterCreates,
            filter: nil,
            resource: cs.resource,
            action: cs.action && cs.action.name
        end
      end)
    end)
  end

  defp evaluate_create_pending(
         {authorizer, authorizer_state, context, {kind, filter}},
         changeset,
         record,
         actor,
         opts
       ) do
    case kind do
      :filter ->
        # All scenarios were filterable — the combined filter is both
        # necessary and sufficient. One SELECT covers every filter check.
        case filter_matches?(changeset, record, filter, actor, opts) do
          {:ok, true} -> {:ok, [record]}
          {:ok, false} -> forbidden(authorizer, authorizer_state)
          {:error, error} -> {:error, error}
        end

      :filter_and_continue ->
        # The filter is globally required but not sufficient on its own.
        # One SELECT short-circuits the forbidden case; if the row matches,
        # fall through to check/3 to evaluate the remaining scenarios.
        case filter_matches?(changeset, record, filter, actor, opts) do
          {:ok, false} ->
            forbidden(authorizer, authorizer_state)

          {:ok, true} ->
            delegate_to_authorizer_check(authorizer, authorizer_state, context, changeset, record)

          {:error, error} ->
            {:error, error}
        end

      :continue ->
        # No pre-flight filter — every check is :unknown / runtime. Delegate
        # straight to the authorizer's check/3 callback, which will run
        # check_fact for each unresolved scenario.
        delegate_to_authorizer_check(authorizer, authorizer_state, context, changeset, record)
    end
  end

  defp filter_matches?(_changeset, _record, nil, _actor, _opts), do: {:ok, true}
  defp filter_matches?(_changeset, _record, true, _actor, _opts), do: {:ok, true}

  # The filter is decided on the inserted record as the create action would decide it: for its
  # actor, in its tenant and with its context, which the calculations the filter refers to read
  # with `^actor(...)`, `^context(...)` and the like.
  defp filter_matches?(changeset, record, filter, actor, opts) do
    resource = changeset.resource
    pkey = Ash.Resource.Info.primary_key(resource)
    pkey_filter = record |> Map.take(pkey) |> Map.to_list()

    resource
    |> Ash.Query.new(domain: changeset.domain)
    |> Ash.Query.set_tenant(changeset.tenant)
    |> Ash.Query.set_context(changeset.context)
    |> Ash.Query.set_context(%{private: %{actor: actor, internal?: true}})
    |> Ash.Query.do_filter(pkey_filter)
    |> Ash.Query.filter(^filter)
    |> Ash.Actions.Read.add_calc_context_to_query(
      actor,
      true,
      changeset.tenant,
      opts[:tracer],
      changeset.domain,
      expand?: true,
      parent_stack: Ash.Actions.Read.parent_stack_from_context(changeset.context),
      source_context: changeset.context
    )
    |> Ash.Query.data_layer_query()
    |> case do
      {:ok, data_layer_query} ->
        case Ash.DataLayer.run_query(data_layer_query, resource) do
          {:ok, [_ | _]} -> {:ok, true}
          {:ok, []} -> {:ok, false}
          {:error, :no_rollback, error} -> {:error, error}
          {:error, error} -> {:error, error}
        end

      {:error, error} ->
        {:error, error}
    end
  end

  defp check_with_span(authorizer, state, context, opts) do
    subject = context.changeset || context.query || context.action_input

    Ash.Actions.Helpers.authorization_span(subject, :runtime_check, opts, fn ->
      Ash.Authorizer.check(authorizer, state, context)
    end)
  end

  defp delegate_to_authorizer_check(authorizer, authorizer_state, context, changeset, record) do
    context = Map.merge(context, %{data: [record], changeset: changeset})

    case check_with_span(authorizer, authorizer_state, context, []) do
      :authorized ->
        {:ok, [record]}

      {:data, [_ | _]} ->
        {:ok, [record]}

      {:data, []} ->
        forbidden(authorizer, authorizer_state)

      {:error, :forbidden, state} ->
        {:error, Ash.Authorizer.exception(authorizer, :forbidden, state)}

      {:error, error} ->
        {:error, error}
    end
  end

  defp forbidden(authorizer, authorizer_state) do
    {:error, Ash.Authorizer.exception(authorizer, :forbidden, authorizer_state)}
  end

  defp or_query(query, resource, domain, subject) do
    query || Ash.Query.set_context(Ash.Query.new(resource, domain: domain), subject.context)
  end

  defp authorizer_exception([{authorizer, authorizer_state, _context}]) do
    Ash.Authorizer.exception(authorizer, :forbidden, authorizer_state)
  end

  defp authorizer_exception(authorizers) do
    authorizers
    |> Enum.map(&authorizer_exception([&1]))
    |> Ash.Error.to_error_class()
  end

  defp prepare_shared_opts(actor_or_scope, opts) do
    opts = Keyword.put_new(opts, :maybe_is, :maybe)
    opts = Keyword.put_new(opts, :run_queries?, true)
    opts = Keyword.put_new(opts, :filter_with, :filter)
    pre_flight? = Keyword.get(opts, :pre_flight?, true)

    context =
      Ash.Helpers.deep_merge_maps(opts[:context] || %{}, %{
        private: %{pre_flight_authorization?: pre_flight?}
      })

    {_actor, opts} =
      if is_struct(actor_or_scope) and Ash.Scope.ToOpts.impl_for(actor_or_scope) do
        opts
        |> Keyword.put(:scope, actor_or_scope)
        |> Ash.Actions.Helpers.apply_scope_to_opts()
        |> Keyword.pop(:actor)
      else
        {actor_or_scope,
         opts |> Ash.Actions.Helpers.apply_scope_to_opts() |> Keyword.delete(:actor)}
      end

    Keyword.update(opts, :context, context, &Ash.Helpers.deep_merge_maps(&1, context))
  end

  defp normalize_checks(checks) do
    if keyed_checks?(checks) do
      {true,
       Enum.map(checks, fn {key, entry} ->
         {subject, opts} = normalize_check_entry(entry)
         {key, subject, opts}
       end)}
    else
      {false,
       checks
       |> Enum.with_index()
       |> Enum.map(fn {entry, index} ->
         {subject, opts} = normalize_check_entry(entry)
         {index, subject, opts}
       end)}
    end
  end

  defp keyed_checks?(checks) do
    Keyword.keyword?(checks) and
      Enum.all?(checks, fn {key, entry} ->
        check_entry?(entry) and not resource_key?(key, entry)
      end)
  end

  defp resource_key?(key, {resource, _}) when key == resource, do: true
  defp resource_key?(key, {resource, _, _}) when key == resource, do: true
  defp resource_key?(_, _), do: false

  defp check_entry?({subject, opts}) when is_list(opts) do
    if Keyword.keyword?(opts), do: check_entry?(subject), else: false
  end

  defp check_entry?(%Ash.Query{}), do: true
  defp check_entry?(%Ash.Changeset{}), do: true
  defp check_entry?(%Ash.ActionInput{}), do: true

  defp check_entry?({%resource{} = _record, action}) when is_atom(action) and is_atom(resource),
    do: Ash.Resource.Info.resource?(resource)

  defp check_entry?({%resource{} = _record, action, input})
       when is_atom(action) and is_map(input) and is_atom(resource),
       do: Ash.Resource.Info.resource?(resource)

  defp check_entry?({resource, action}) when is_atom(resource) and is_atom(action),
    do: Ash.Resource.Info.resource?(resource)

  defp check_entry?({resource, action, input})
       when is_atom(resource) and is_atom(action) and is_map(input),
       do: Ash.Resource.Info.resource?(resource)

  defp check_entry?(_), do: false

  defp normalize_check_entry({subject, opts}) when is_list(opts) do
    if Keyword.keyword?(opts) do
      {subject, opts}
    else
      {{subject, opts}, []}
    end
  end

  defp normalize_check_entry(subject), do: {subject, []}

  defp format_results(true, results), do: Map.new(results)
  defp format_results(false, results), do: Enum.map(results, fn {_, result} -> result end)

  defp result_values(results) when is_map(results), do: Map.values(results)
  defp result_values(results) when is_list(results), do: results

  defp fetch_domain(subject, opts) do
    case Ash.Helpers.get_domain(subject, opts) do
      nil ->
        {:error,
         ArgumentError.exception(
           "Could not determine domain for #{inspect(subject)}. Please specify the `:domain` option."
         )}

      domain ->
        {:ok, domain}
    end
  end

  defp evaluate_can(subject, domain, actor_or_scope, opts) do
    case can(subject, domain, actor_or_scope, opts) do
      {:ok, :maybe} ->
        {:ok, opts[:maybe_is]}

      {:ok, result} when result in [true, false, :maybe] ->
        {:ok, result}

      {:ok, true, _} ->
        {:ok, true}

      {:ok, false, error} ->
        if opts[:return_forbidden_error?] do
          {:error, error}
        else
          {:ok, false}
        end

      {:error, error} ->
        {:error, error}
    end
  end
end
