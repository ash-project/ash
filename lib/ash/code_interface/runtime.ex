# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.CodeInterface.Runtime do
  @moduledoc false
  # The bodies of the functions that `Ash.CodeInterface` generates for a `define`.
  #
  # A generated function passes its arguments on to these helpers together with a
  # literal `config` map describing the `define`. Each step (input preparation,
  # subject resolution, execution) tail-calls into `Ash.CodeInterface` or
  # `Ash.Query`, while the generated function sequences the steps and wraps the
  # final call in `return/1`, keeping the generated function on the stack at the
  # same backtrace depth as an inlined body.

  # The identity function. Generated functions wrap their final call into this
  # module with it so the call is not a tail call and the generated function stays
  # in the stacktrace of anything raised below it.
  def return(result), do: result

  def prepare_action(config, params, opts, bang?) do
    prepare_action(config, %{}, %{}, params, opts, bang?)
  end

  def prepare_action(config, arg_params, filter_params, params, opts, bang?) do
    %{
      module: module,
      resource: resource,
      action_name: action_name,
      action_type: action_type,
      interface_name: interface_name,
      action_fn: action_fn,
      bang_fn: bang_fn,
      action_arity: action_arity,
      interface_options: interface_options,
      default_options: default_options,
      exclude_inputs: exclude_inputs,
      custom_inputs: custom_inputs,
      require_reference?: require_reference?
    } = config

    function_name = if bang?, do: bang_fn, else: action_fn

    {params_or_opts, opts} =
      if action_type == :create do
        Ash.CodeInterface.create_params_and_opts(
          params,
          opts,
          module,
          {function_name, action_arity}
        )
      else
        Ash.CodeInterface.normalize_params_and_opts(params, opts)
      end

    Ash.CodeInterface.resolve_params_and_opts(
      params_or_opts,
      opts,
      default_options,
      interface_options,
      arg_params,
      exclude_inputs || [],
      resource,
      interface_name,
      action_name,
      action_type,
      require_reference?,
      module,
      function_name,
      action_arity,
      custom_inputs,
      filter_params
    )
  end

  def prepare_subject(config, params_or_opts, opts) do
    prepare_subject(config, %{}, %{}, params_or_opts, opts)
  end

  def prepare_subject(config, arg_params, filter_params, params_or_opts, opts) do
    %{
      module: module,
      resource: resource,
      action_name: action_name,
      action_type: action_type,
      interface_name: interface_name,
      subject_fn: subject_fn,
      action_arity: action_arity,
      interface_options: interface_options,
      default_options: default_options,
      exclude_inputs: exclude_inputs,
      custom_inputs: custom_inputs,
      require_reference?: require_reference?
    } = config

    Ash.CodeInterface.resolve_params_and_opts(
      params_or_opts,
      opts,
      default_options,
      interface_options,
      arg_params,
      exclude_inputs || [],
      resource,
      interface_name,
      action_name,
      action_type,
      require_reference?,
      module,
      subject_fn,
      action_arity,
      custom_inputs,
      filter_params
    )
  end

  def prepare_can(config, actor_or_scope, params_or_opts, opts) do
    prepare_can(config, %{}, actor_or_scope, params_or_opts, opts)
  end

  def prepare_can(config, arg_params, actor_or_scope, params_or_opts, opts) do
    %{
      resource: resource,
      interface_name: interface_name,
      can_arity: can_arity,
      interface_options: interface_options,
      exclude_inputs: exclude_inputs,
      custom_inputs: custom_inputs
    } = config

    Ash.CodeInterface.can_opts(
      params_or_opts,
      opts,
      arg_params,
      resource,
      interface_name,
      exclude_inputs,
      can_arity,
      custom_inputs,
      interface_options,
      actor_or_scope
    )
  end

  def resolve_read_subject(
        %{domain: domain, resource: resource},
        {_params, opts, _arg_params, _filter_params, custom_input_errors}
      ) do
    Ash.CodeInterface.resolve_read_subject(opts, domain, resource, custom_input_errors)
  end

  def resolve_read_subject(
        %{domain: domain, resource: resource},
        {_params, opts, custom_input_errors}
      ) do
    Ash.CodeInterface.resolve_read_subject(opts, domain, resource, custom_input_errors)
  end

  def for_read(
        %{action_name: action_name},
        {query, query_opts, _opts},
        {params, _resolved_opts, _arg_params, _filter_params, _custom_input_errors}
      ) do
    Ash.Query.for_read(query, action_name, params, query_opts)
  end

  def for_read(
        %{action_name: action_name},
        {query, query_opts, _opts},
        {params, _resolved_opts, _custom_input_errors}
      ) do
    Ash.Query.for_read(query, action_name, params, query_opts)
  end

  def apply_get_by_filter(
        %{resource: resource},
        query,
        {_params, _opts, _arg_params, filter_params, _custom_input_errors}
      ) do
    Ash.CodeInterface.apply_get_by_filter(query, resource, filter_params)
  end

  def apply_get_by_filter(%{resource: resource}, query, filter_params) do
    Ash.CodeInterface.apply_get_by_filter(query, resource, filter_params)
  end

  def add_query_errors(
        query,
        {_params, _opts, _arg_params, _filter_params, custom_input_errors}
      ) do
    Ash.Query.add_error(query, custom_input_errors)
  end

  def add_query_errors(query, {_params, _opts, custom_input_errors}) do
    Ash.Query.add_error(query, custom_input_errors)
  end

  def resolve_subject(config, resolved) do
    resolve_subject(config, nil, resolved)
  end

  # Returns `{subject, subject_opts, opts}` for non-read actions: the input or
  # changeset of the action, the options it was built with, and the options left
  # for the action.
  def resolve_subject(
        config,
        record,
        {params, opts, _arg_params, filter_params, custom_input_errors}
      ) do
    %{
      domain: domain,
      resource: resource,
      action_name: action_name,
      action_type: action_type,
      require_reference?: require_reference?,
      filter_keys?: filter_keys?
    } = config

    case action_type do
      :action ->
        Ash.CodeInterface.resolve_action_subject(
          opts,
          params,
          domain,
          resource,
          action_name,
          custom_input_errors
        )

      :create ->
        Ash.CodeInterface.resolve_create_subject(
          opts,
          params,
          custom_input_errors,
          domain,
          resource,
          action_name
        )

      :update ->
        if require_reference? && !filter_keys? do
          Ash.CodeInterface.resolve_update_subject_with_record(
            opts,
            params,
            domain,
            resource,
            action_name,
            record,
            filter_params,
            custom_input_errors
          )
        else
          Ash.CodeInterface.resolve_update_subject_without_record(
            opts,
            domain,
            resource,
            filter_params
          )
        end

      :destroy ->
        if require_reference? do
          Ash.CodeInterface.resolve_destroy_subject_with_record(
            opts,
            params,
            domain,
            resource,
            action_name,
            record,
            filter_params,
            custom_input_errors
          )
        else
          Ash.CodeInterface.resolve_destroy_subject_without_record(
            opts,
            domain,
            resource,
            filter_params
          )
        end
    end
  end

  def resolve_can_subject(config, prepared) do
    resolve_can_subject(config, nil, %{}, prepared)
  end

  def resolve_can_subject(
        config,
        record,
        filter_params,
        {params, opts, custom_input_errors}
      ) do
    resolve_subject(config, record, {params, opts, nil, filter_params, custom_input_errors})
  end

  def act_read(
        %{get?: get?, not_found_error?: not_found_error?},
        query,
        {_orig_query, _query_opts, opts},
        bang?
      ) do
    cond do
      get? && bang? ->
        Ash.CodeInterface.read_get_act!(query, not_found_error?, opts)

      get? ->
        Ash.CodeInterface.read_get_act(query, not_found_error?, opts)

      bang? ->
        Ash.CodeInterface.read_list_act!(query, opts)

      true ->
        Ash.CodeInterface.read_list_act(query, opts)
    end
  end

  # `get?` is the interface's own value, which is `nil` rather than `false` on an
  # `Ash.Resource.Interface` that did not come from the DSL. `update_act` and
  # `destroy_act` tell the two apart.
  def act(
        config,
        {subject, subject_opts, opts},
        {params, _opts, _arg_params, filter_params, custom_input_errors},
        bang?
      ) do
    %{
      resource: resource,
      action_name: action_name,
      action_type: action_type,
      get?: get?
    } = config

    case action_type do
      :action ->
        if bang?, do: Ash.run_action!(subject, opts), else: Ash.run_action(subject, opts)

      :create ->
        if bang? do
          Ash.CodeInterface.create_act!(
            subject,
            custom_input_errors,
            opts,
            subject_opts,
            resource,
            action_name
          )
        else
          Ash.CodeInterface.create_act(
            subject,
            custom_input_errors,
            opts,
            subject_opts,
            resource,
            action_name
          )
        end

      :update ->
        if bang? do
          Ash.CodeInterface.update_act!(
            subject,
            custom_input_errors,
            params,
            opts,
            subject_opts,
            filter_params,
            resource,
            action_name,
            get?
          )
        else
          Ash.CodeInterface.update_act(
            subject,
            custom_input_errors,
            params,
            opts,
            subject_opts,
            filter_params,
            resource,
            action_name,
            get?
          )
        end

      :destroy ->
        if bang? do
          Ash.CodeInterface.destroy_act!(
            subject,
            custom_input_errors,
            params,
            opts,
            subject_opts,
            filter_params,
            resource,
            action_name,
            get?
          )
        else
          Ash.CodeInterface.destroy_act(
            subject,
            custom_input_errors,
            params,
            opts,
            subject_opts,
            filter_params,
            resource,
            action_name,
            get?
          )
        end
    end
  end

  def finish_can_read(config, prepared, query, {_orig_query, query_opts, opts}, question_mark?) do
    finish_can(config, prepared, {query, query_opts, opts}, question_mark?)
  end

  def finish_can(
        config,
        {params, original_opts, _custom_input_errors},
        {subject, _subject_opts, opts},
        question_mark?
      ) do
    %{action_name: action_name, interface_name: interface_name} = config
    actor = original_opts[:actor]
    # Subject resolution removes these shared options from `opts`. Atomic
    # authorization still needs them to build its query and changeset.
    shared_opts = Keyword.take(original_opts, [:tenant, :as_of, :context])
    opts = Keyword.merge(shared_opts, opts)

    if question_mark? do
      Ash.CodeInterface.can?(params, opts, actor, subject, action_name, interface_name)
    else
      Ash.CodeInterface.can(params, opts, actor, subject, action_name, interface_name)
    end
  end
end
