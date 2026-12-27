# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Policy.Authorizer do
  defstruct [
    :actor,
    :resource,
    :query,
    :changeset,
    :action_input,
    :data,
    :action,
    :domain,
    :scenarios,
    :real_scenarios,
    :check_scenarios,
    :subject,
    :for_fields,
    :solver_statement,
    context: %{},
    policies: [],
    facts: %{},
    data_facts: %{}
  ]

  @type t :: %__MODULE__{
          actor: term,
          resource: Ash.Resource.t(),
          query: Ash.Query.t() | nil,
          changeset: Ash.Changeset.t() | nil,
          action_input: Ash.ActionInput.t() | nil,
          subject: Ash.Query.t() | Ash.Changeset.t() | Ash.ActionInput.t(),
          context: map,
          data: term,
          solver_statement: term,
          action: Ash.Resource.Actions.Action.t(),
          domain: Ash.Domain.t(),
          scenarios: [map],
          real_scenarios: [map],
          check_scenarios: [map],
          policies: [term] | nil,
          facts: map(),
          data_facts: map()
        }

  require Ash.Expr

  alias Ash.Policy.{Checker, Policy}

  @check_schema [
    check: [
      type:
        {:or,
         [
           {:custom, __MODULE__, :template_var, []},
           {:spark_behaviour, Ash.Policy.Check, Ash.Policy.Check.Builtins},
           {:custom, __MODULE__, :expr_check, []}
         ]},
      required: true,
      doc: """
      The check to run. See `Ash.Policy.Check` for more.
      """
    ],
    name: [
      type: :string,
      required: false,
      doc: "A short name or description for the check, used when explaining authorization results"
    ]
  ]

  @authorize_if %Spark.Dsl.Entity{
    name: :authorize_if,
    describe: "If the check is true, the request is authorized, otherwise run remaining checks.",
    args: [:check],
    depend_on_only_behaviour_modules: [:check],
    schema: @check_schema,
    examples: [
      "authorize_if logged_in()",
      "authorize_if actor_attribute_matches_record(:group, :group)"
    ],
    target: Ash.Policy.Check,
    transform: {Ash.Policy.Check, :transform, []},
    auto_set_fields: [
      type: :authorize_if
    ]
  }

  @forbid_if %Spark.Dsl.Entity{
    name: :forbid_if,
    describe: "If the check is true, the request is forbidden, otherwise run remaining checks.",
    args: [:check],
    depend_on_only_behaviour_modules: [:check],
    schema: @check_schema,
    target: Ash.Policy.Check,
    transform: {Ash.Policy.Check, :transform, []},
    examples: [
      "forbid_if not_logged_in()",
      "forbid_if actor_attribute_matches_record(:group, :blacklisted_groups)"
    ],
    auto_set_fields: [
      type: :forbid_if
    ]
  }

  @authorize_unless %Spark.Dsl.Entity{
    name: :authorize_unless,
    describe: "If the check is true, run remaining checks, otherwise the request is authorized.",
    args: [:check],
    depend_on_only_behaviour_modules: [:check],
    schema: @check_schema,
    target: Ash.Policy.Check,
    transform: {Ash.Policy.Check, :transform, []},
    examples: [
      "authorize_unless not_logged_in()",
      "authorize_unless actor_attribute_matches_record(:group, :blacklisted_groups)"
    ],
    auto_set_fields: [
      type: :authorize_unless
    ]
  }

  @forbid_unless %Spark.Dsl.Entity{
    name: :forbid_unless,
    describe: "If the check is true, run remaining checks, otherwise the request is forbidden.",
    args: [:check],
    depend_on_only_behaviour_modules: [:check],
    schema: @check_schema,
    target: Ash.Policy.Check,
    transform: {Ash.Policy.Check, :transform, []},
    examples: [
      "forbid_unless logged_in()",
      "forbid_unless actor_attribute_matches_record(:group, :group)"
    ],
    auto_set_fields: [
      type: :forbid_unless
    ]
  }

  @policy %Spark.Dsl.Entity{
    name: :policy,
    describe: """
    A policy has a name, a condition, and a list of checks.

    Checks apply logically in the order they are specified, from top to bottom.
    If no check explicitly authorizes the request, then the request is forbidden.
    This means that, if you want to "blacklist" instead of "whitelist", you likely
    want to add an `authorize_if always()` at the bottom of your policy, like so:

    ```elixir
    policy action_type(:read) do
      forbid_if not_logged_in()
      forbid_if user_is_denylisted()
      forbid_if user_is_in_denylisted_group()

      authorize_if always()
    end
    ```

    If the policy should always run, use the `always()` check, like so:

    ```elixir
    policy always() do
      ...
    end
    ```

    See the [policies guide](/documentation/topics/security/policies.md) for more.
    """,
    schema: [
      description: [
        type: :string,
        doc: "A description for the policy, used when explaining authorization results"
      ],
      access_type: [
        type: {:one_of, [:strict, :filter, :runtime]},
        doc: """
        Determines how the policy is applied. See the guide for more.
        """
      ],
      condition: [
        type: {:custom, __MODULE__, :validate_condition, []},
        doc: """
        A check or list of checks that must be true in order for this policy to apply.
        """
      ],
      error_message: [
        type: {:or, [:string, {:fun, 2}]},
        doc: """
        A custom error message to surface when this policy is the reason a request is forbidden.

        Either a string, or a 2-arity function `(subject, context) -> String.t() | Exception.t()`.
        Returning an exception struct replaces the default `Ash.Error.Forbidden.Policy` entirely;
        returning a string sets the message on the default error.

        `subject` is the changeset/query/action input being authorized; `context` is a map of
        `:resource`, `:action`, `:actor`, `:domain`, and `:tenant`.

        Only takes effect when the policy is the one responsible for denying the request —
        the framework re-evaluates policies to identify which one failed and uses its
        `error_message`. If multiple policies contributed to the denial, the first one in
        source order whose state is `:forbidden` wins, falling back to the first whose state
        is `:unknown` (i.e. didn't authorize).
        """
      ]
    ],
    args: [{:optional, :condition}],
    target: Ash.Policy.Policy,
    depend_on_only_behaviour_modules: [:condition],
    transform: {Ash.Policy.Policy, :transform, []},
    entities: [
      policies: [
        @authorize_if,
        @forbid_if,
        @authorize_unless,
        @forbid_unless
      ]
    ]
  }

  @policy_group %Spark.Dsl.Entity{
    name: :policy_group,
    target: Ash.Policy.PolicyGroup,
    transform: {Ash.Policy.PolicyGroup, :transform, []},
    describe: """
    Groups a set of policies together by some condition.

    If the condition on the policy group does not apply, then none of the policies within it apply.

    This is primarily syntactic sugar. At compile time, the conditions from the policy group are
    added to each policy it contains, and the list is flattened out. This exists primarily to make it
    easier to reason about and write policies.

    The following are equivalent:

    ```elixir
    policy_group condition1 do
      policy condition2 do
        ...
      end

      policy condition3 do
        ...
      end
    end
    ```

    and

    ```elixir
    policy [condition1, condition2] do
      ...
    end

    policy [condition1, condition3] do
      ...
    end
    ```
    """,
    schema: [
      condition: [
        type: {:custom, __MODULE__, :validate_condition, []},
        doc: """
        A check or list of checks that must be true in order for this policy to apply.
        """
      ]
    ],
    args: [:condition],
    depend_on_only_behaviour_modules: [:condition],
    recursive_as: :policies,
    entities: [
      policies: [
        @policy
      ]
    ]
  }

  @bypass %{
    @policy
    | name: :bypass,
      auto_set_fields: [bypass?: true],
      describe:
        "A policy that, if passed, will skip all following policies. If failed, authorization moves on to the next policy"
  }

  @policies %Spark.Dsl.Section{
    name: :policies,
    describe: """
    A section for declaring authorization policies.

    Each policy that applies must pass independently in order for the
    request to be authorized.

    See the [policies guide](/documentation/topics/security/policies.md) for more.
    """,
    examples: [
      """
      policies do
        # Anything you can use in a condition, you can use in a check, and vice-versa
        # This policy applies if the actor is a super_user
        # Additionally, this policy is declared as a `bypass`. That means that this check is allowed to fail without
        # failing the whole request, and that if this check *passes*, the entire request passes.
        bypass actor_attribute_equals(:super_user, true) do
          authorize_if always()
        end

        # This will likely be a common occurrence. Specifically, policies that apply to all read actions
        policy action_type(:read) do
          # unless the actor is an active user, forbid their request
          forbid_unless actor_attribute_equals(:active, true)
          # if the record is marked as public, authorize the request
          authorize_if attribute(:public, true)
          # if the actor is related to the data via that data's `owner` relationship, authorize the request
          authorize_if relates_to_actor_via(:owner)
        end
      end
      """
    ],
    entities: [
      @policy,
      @policy_group,
      @bypass
    ],
    imports: [
      Ash.Policy.Check.Builtins,
      Ash.Expr
    ],
    schema: [
      default_access_type: [
        type: {:one_of, [:strict, :filter, :runtime]},
        default: :filter,
        doc: """
        The default access type of policies for this resource.
        """
      ]
    ]
  }

  @field_policy %Spark.Dsl.Entity{
    name: :field_policy,
    describe: """
    Field policies behave similarly to policies. See `d:Ash.Policy.Authorizer.field_policies`
    for more.
    """,
    identifier: {:auto, :unique_integer},
    schema: [
      description: [
        type: :string,
        doc: "A description for the policy, used when explaining authorization results"
      ],
      fields: [
        type: {:wrap_list, :atom},
        doc: "The field or fields that the policy applies to."
      ],
      condition: [
        type: {:custom, __MODULE__, :validate_condition, []},
        doc:
          "A check or list of checks that must be true in order for this field policy to apply. If not specified, it always applies."
      ]
    ],
    args: [:fields, {:optional, :condition}],
    depend_on_only_behaviour_modules: [:condition],
    target: Ash.Policy.FieldPolicy,
    transform: {Ash.Policy.FieldPolicy, :transform, []},
    entities: [
      policies: [
        @authorize_if,
        @forbid_if,
        @authorize_unless,
        @forbid_unless
      ]
    ]
  }

  @field_policy_bypass %{
    @field_policy
    | name: :field_policy_bypass,
      auto_set_fields: [bypass?: true],
      describe:
        "A field policy that, if passed, will skip all following field policies for that field or fields. If failed, field authorization moves on to the next policy"
  }

  @field_policies %Spark.Dsl.Section{
    name: :field_policies,
    imports: [
      Ash.Policy.Check.Builtins,
      Ash.Expr
    ],
    describe: """
    Authorize access to specific fields via policies scoped to fields.

    If *any* field policies exist then *all* fields must be authorized by a field policy.
    If you want a "deny-list" style, then you can add policies for specific fields
    and add a catch-all policy using the special field name `:*`. All policies that apply
    to a field must be authorized.

    The only exception to the above behavior is primary keys, which can always be read by everyone.

    Additionally, keep in mind that adding `Ash.Policy.Authorizer` will require that all actions
    pass policies. If you want to just add field policies, you will need to add a policy that allows
    all access explicitly, i.e

    ```elixir
    policies do
      policy always() do
        authorize_if always()
      end
    end
    ```

    Using expressions: unlike in regular policies, expressions in field policies cannot refer
    to related entities currently. Instead, you will need to create aggregates or expression calculations
    that return the results you want to reference.

    In results, forbidden fields will be replaced with a special value: `%Ash.ForbiddenField{}`.

    When these fields are referred to in filters, they will be replaced with an expression that evaluates
    to `nil`. To support this behavior, only expression/filter checks are allowed in field policies.
    """,
    examples: [
      """
      field_policies do
        field_policy :admin_only_field do
          authorize_if actor_attribute_equals(:admin, true)
        end
      end
      """,
      """
      # Example of denylist style
      field_policies do
        field_policy [:sensitive, :fields] do
          authorize_if actor_attribute_equals(:admin, true)
        end

        field_policy :* do
          authorize_if always()
        end
      end
      """
    ],
    entities: [
      @field_policy_bypass,
      @field_policy
    ],
    schema: [
      private_fields: [
        type: {:one_of, [:show, :hide, :include]},
        default: Application.compile_env(:ash, :policies)[:private_fields] || :show,
        doc: """
        How private fields should be handled by field policies in internal functions. See the [Policies guide](documentation/topics/security/policies.md#field-policies) for more.
        """
      ]
    ]
  }

  @sections [@policies, @field_policies]

  @moduledoc """
  An authorization extension for ash resources.

  To add this extension to a resource, add it to the list of `authorizers` like so:

  ```elixir
  use Ash.Resource,
    ...,
    authorizers: [
      Ash.Policy.Authorizer
    ]
  ```

  A resource can be given a set of policies, which are enforced on each call to a resource action.

  For reads, policies can be configured to filter out data that the actor shouldn't see, as opposed to
  resulting in a forbidden error.

  See the [policies guide](/documentation/topics/security/policies.md) for practical examples.

  Policies are solved/managed via a boolean satisfiability solver. To read more about boolean satisfiability,
  see this page: https://en.wikipedia.org/wiki/Boolean_satisfiability_problem. At the end of
  the day, however, it is not necessary to understand exactly how Ash takes your
  authorization requirements and determines if a request is allowed. The
  important thing to understand is that Ash may or may not run any/all of your
  authorization rules as they may be deemed unnecessary. As such, authorization
  checks should have no side effects. Ideally, the checks built-in to ash should
  cover the bulk of your needs.
  """

  require Logger

  use Ash.Authorizer

  @transformers [
    Ash.Policy.Authorizer.Transformers.AddMissingFieldPolicies,
    Ash.Policy.Authorizer.Transformers.CacheFieldPolicies
  ]

  @persisters [
    Ash.Policy.Authorizer.Transformers.CachePolicyExpressions
  ]

  @verifiers [
    Ash.Policy.Authorizer.Verifiers.VerifyInAuthorizers,
    Ash.Policy.Authorizer.Verifiers.VerifySatSolverImplementation,
    Ash.Policy.Authorizer.Verifiers.VerifyResources,
    Ash.Policy.Authorizer.Verifiers.VerifyFieldPoliciesHaveReadAction
  ]

  use Spark.Dsl.Extension,
    sections: @sections,
    transformers: @transformers,
    persisters: @persisters,
    verifiers: @verifiers

  @impl true
  def exception({:changeset_doesnt_match_filter, filter}, state) do
    state
    |> base_exception_opts()
    |> Keyword.merge(changeset_doesnt_match_filter: true, filter: filter)
    |> build_policy_exception(state)
  end

  def exception(:must_pass_strict_check, state) do
    state
    |> base_exception_opts()
    |> Keyword.put(:must_pass_strict_check?, true)
    |> build_policy_exception(state)
  end

  def exception(_, state) do
    state
    |> base_exception_opts()
    |> Keyword.put(:must_pass_strict_check?, false)
    |> build_policy_exception(state)
  end

  defp base_exception_opts(state) do
    [
      scenarios: Map.get(state, :scenarios),
      facts: Map.get(state, :facts),
      solver_statement: Map.get(state, :solver_statement),
      domain: Map.get(state, :domain),
      subject: Map.get(state, :subject),
      policies: Map.get(state, :policies),
      resource: Map.get(state, :resource),
      action: Map.get(state, :action),
      actor: Map.get(state, :actor)
    ]
  end

  # If the responsible policy specifies an `error_message`, either replace the
  # default exception entirely (when the function returns an `Exception.t()`)
  # or surface a custom message on the standard policy-breakdown error.
  defp build_policy_exception(opts, state) do
    case responsible_error_message(state) do
      {:replace, exception} ->
        exception

      {:message, message} ->
        Ash.Error.Forbidden.Policy.exception(Keyword.put(opts, :custom_message, message))

      :none ->
        Ash.Error.Forbidden.Policy.exception(opts)
    end
  end

  defp responsible_error_message(state) do
    policies = Map.get(state, :policies) || []
    facts = Map.get(state, :facts, %{})

    case Policy.responsible_for_forbidden(policies, facts) do
      {%Policy{error_message: nil}, _} ->
        :none

      {%Policy{error_message: message}, _} when is_binary(message) ->
        {:message, message}

      {%Policy{error_message: fun}, _} when is_function(fun, 2) ->
        case fun.(Map.get(state, :subject), error_message_context(state)) do
          message when is_binary(message) ->
            {:message, message}

          %{__exception__: true} = exception ->
            {:replace, exception}

          other ->
            raise ArgumentError, """
            Invalid return from a policy `error_message` function.

            Expected a string or an exception struct, got: #{inspect(other)}
            """
        end

      nil ->
        :none
    end
  end

  defp error_message_context(state) do
    %{
      resource: Map.get(state, :resource),
      action: Map.get(state, :action),
      actor: Map.get(state, :actor),
      domain: Map.get(state, :domain),
      tenant: Map.get(state, :tenant)
    }
  end

  if Code.ensure_loaded?(Igniter) do
    def install(igniter, module, type, _path, argv) do
      yes = "--yes" in argv or "-y" in argv

      igniter =
        with {:ok, nil} <-
               Igniter.Project.Deps.get_dep(igniter, :picosat_elixir),
             {:ok, nil} <- Igniter.Project.Deps.get_dep(igniter, :simple_sat) do
          {solver, notice_type} =
            if yes do
              case :os.type() do
                {_, :nt} ->
                  {{:simple_sat, "~> 0.1"}, :windows}

                _ ->
                  {{:picosat_elixir, "~> 0.2"}, :not_windows}
              end
            else
              case :os.type() do
                {_, :nt} ->
                  {Igniter.Util.IO.select(
                     """
                     Ash.Policy.Authorizer requires a SAT solver (Boolean Satisfiability Solver). This solver is used to
                     check policy requirements to answer questions like "Is this user allowed to do this action?" and
                     "What filter must be applied to this query to show only the allowed records a user can see?".

                     Which SAT solver would you like to use?

                     1. `:picosat_elixir` (recommended) - A NIF wrapper around the PicoSAT SAT solver. Fast, production ready, battle tested.
                     2. `:simple_sat` (only if necessary) - A pure Elixir SAT solver. Slower than PicoSAT, but no NIF dependency.
                     """,
                     [
                       {:picosat_elixir, "~> 0.2"},
                       {:simple_sat, "~> 0.1"}
                     ],
                     display: &to_string(elem(&1, 0))
                   ), nil}

                _ ->
                  {{:picosat_elixir, "~> 0.2"}, :not_windows}
              end
            end

          igniter =
            case notice_type do
              :windows ->
                notice =
                  """
                  Ash.Policy.Authorizer requires a SAT solver (Boolean Satisfiability Solver). This solver is used to
                  check policy requirements to answer questions like "Is this user allowed to do this action?" and
                  "What filter must be applied to this query to show only the allowed records a user can see?".

                  We detected that you are using windows, and so have installed `:simple_sat`, due to
                  users on windows often having trouble installing `:picosat_elixir`.

                  You can stick with `:simple_sat`, but we suggest switching to `:picosat_elixir` at some point,
                  for performance reasons.

                  For more, see the documentation for `:picosat_elixir`: https://github.com/bitwalker/picosat_elixir
                  """

                Igniter.add_notice(igniter, notice)

              :not_windows ->
                notice =
                  """
                  Ash.Policy.Authorizer requires a SAT solver (Boolean Satisfiability Solver). This solver is used to
                  check policy requirements to answer questions like "Is this user allowed to do this action?" and
                  "What filter must be applied to this query to show only the allowed records a user can see?".

                  We have installed `:picosat_elixir` by default. This can occasionally cause problems for some users.

                  If you encounter issues compiling `:picosat_elixir`, first remove it from your dependencies list,
                  and then run:

                      mix igniter.install simple_sat && mix deps.compile ash --force
                  """

                Igniter.add_notice(igniter, notice)

              _ ->
                igniter
            end

          igniter
          |> Igniter.Project.Deps.add_dep(solver, yes?: yes)
          |> Igniter.apply_and_fetch_dependencies(yes: yes, yes_to_deps: true)
        else
          _ ->
            igniter
        end

      igniter
      |> Spark.Igniter.add_extension(
        module,
        type,
        :authorizers,
        Ash.Policy.Authorizer
      )
    end
  end

  @doc false
  # We can't actually validate that they are check modules here
  # without causing compile time dependencies
  def validate_check({module, opts}) when is_atom(module) and is_list(opts) do
    {:ok, {module, opts}}
  end

  def validate_check(module) when is_atom(module) do
    validate_check({module, []})
  end

  def validate_check(other) do
    {:ok, {Ash.Policy.Check.Expression, expr: other}}
  end

  def validate_condition(conditions) when is_list(conditions) do
    {:ok,
     Enum.map(conditions, fn condition ->
       {:ok, v} = condition |> validate_check()
       v
     end)}
  end

  @doc false
  def validate_condition(condition) do
    validate_condition([condition])
  end

  @impl true
  def initial_state(actor, resource, action, domain) do
    %__MODULE__{
      resource: resource,
      actor: actor,
      action: action,
      domain: domain,
      policies: Ash.Policy.Info.policies(domain, resource)
    }
  end

  @impl true
  def strict_check_context(_authorizer) do
    [:query, :changeset, :domain, :resource, :action_input]
  end

  @impl true
  def check_context(_authorizer) do
    [:query, :changeset, :data, :domain, :resource, :action_input]
  end

  @impl true
  def check(authorizer, context) do
    check_result(%{authorizer | data: context.data})
  end

  @impl true
  def strict_check(authorizer, context) do
    authorizer
    |> ensure_context_in_authorizer(context)
    |> get_policies()
    |> strict_check_result()
    |> case do
      {:authorized, authorizer} ->
        log_successful_policy_breakdown(authorizer)
        {:authorized, authorizer}

      {:filter, authorizer, filter} ->
        log_successful_policy_breakdown(authorizer, filter)
        {:filter, authorizer, filter}

      {:filter_and_continue, filter, authorizer} ->
        log_successful_policy_breakdown(authorizer, filter)

        # The filter is necessary but not sufficient: runtime checks remain that
        # must be evaluated against the returned data. Callers (see `Ash.Can`)
        # apply the filter and attach an `authorize_results` hook that runs
        # `check/2` on the results. Collapsing this to `:filter` here would
        # silently drop the runtime checks.
        {:filter_and_continue, filter, authorizer}

      {:error, error} ->
        {:error, error}

      {:continue, authorizer} ->
        {:continue, authorizer}

      {other, _authorizer} ->
        other
    end
  end

  @impl true
  def alter_filter(
        %Ash.Filter{expression: expression, resource: resource} = filter,
        authorizer,
        context
      ) do
    authorizer = ensure_context_in_authorizer(authorizer, context)

    {expr, _acc} =
      replace_refs(expression, authorizer_acc(authorizer, resource, context))

    {:ok, %{filter | expression: expr}}
  end

  def alter_filter(filter, _, _), do: {:ok, filter}

  defp authorizer_acc(authorizer, resource, context) do
    %{
      stack: [{resource, [], context.query.action, context.query.domain, nil}],
      authorizers: %{
        {resource, context.query.action, nil} => authorizer
      },
      actor: authorizer.actor,
      tenant: context.query.tenant
    }
  end

  def alter_sort(
        sort,
        authorizer,
        context
      ) do
    authorizer = ensure_context_in_authorizer(authorizer, context)

    case Ash.Policy.Info.field_policies(authorizer.resource) do
      [] ->
        {:ok, sort}

      _ ->
        altered =
          sort
          |> Enum.with_index()
          |> Enum.reduce(
            {[], authorizer_acc(authorizer, authorizer.resource, context)},
            fn {sort, index}, {new_sorts, acc} ->
              {sort, acc} =
                if index in context.query.sort_input_indices do
                  authorize_sort(sort, authorizer, context, acc)
                else
                  {sort, acc}
                end

              {new_sorts ++ [sort], acc}
            end
          )
          |> elem(0)

        {:ok, altered}
    end
  end

  defp authorize_sort({field, data}, authorizer, context, acc) do
    field_name =
      case field do
        %Ash.Query.Calculation{} = calculation ->
          calculation.calc_name

        field when is_atom(field) ->
          field
      end

    # Sorts on related fields are calculations with `authorize?: true`, which apply the related
    # resource's field policies when they are expanded.
    if field_name do
      type = get_type(authorizer.resource, field)

      case field_condition(
             authorizer.resource,
             field_name,
             context.query.action,
             context.query.domain,
             nil,
             acc
           ) do
        {:none, acc} ->
          {{field, data}, acc}

        {:expr, expr, acc} ->
          ref =
            case field do
              %Ash.Query.Calculation{} = calculation ->
                %Ash.Query.Ref{
                  attribute: calculation,
                  relationship_path: [],
                  resource: context.query.resource,
                  input?: false
                }

              field when is_atom(field) ->
                %Ash.Query.Ref{
                  attribute: Ash.Resource.Info.field(context.query.resource, field),
                  relationship_path: [],
                  resource: context.query.resource,
                  input?: false
                }
            end

          {type, constraints} =
            case type do
              {:array, _} -> {type, []}
              {type, constraints} -> {type, constraints}
              type -> {type, nil}
            end

          expr =
            Ash.Expr.calc(
              if ^expr do
                ^ref
              else
                nil
              end,
              type: type,
              constraints: constraints
            )

          {{expr, data}, acc}
      end
    else
      {{field, data}, acc}
    end
  end

  defp get_type(_resource, %{type: type, constraints: constraints}), do: {type, constraints}

  defp get_type(resource, field) do
    case Ash.Resource.Info.field(resource, field) do
      %Ash.Resource.Aggregate{kind: kind, field: field, relationship_path: relationship_path} ->
        if field do
          related = Ash.Resource.Info.related(resource, relationship_path)
          {field_type, constraints} = get_type(related, field)
          Ash.Query.Aggregate.kind_to_type(kind, field_type, constraints)
        else
          Ash.Query.Aggregate.kind_to_type(kind, nil, nil)
        end

      %{type: type, constraints: constraints} ->
        {type, constraints}
    end
  end

  defp replace_refs(expression, acc) do
    case expression do
      %Ash.Query.BooleanExpression{op: op, left: left, right: right} ->
        {left, acc} = replace_refs(left, acc)
        {right, acc} = replace_refs(right, acc)
        {Ash.Query.BooleanExpression.optimized_new(op, left, right), acc}

      %Ash.Query.Not{expression: not_expr} = expr ->
        {not_expr, acc} = replace_refs(not_expr, acc)
        {%{expr | expression: not_expr}, acc}

      %Ash.Query.Parent{expr: expr} = this ->
        original_stack = acc.stack
        {expr, acc} = replace_refs(expr, %{acc | stack: Enum.drop(acc.stack, 1)})

        {%{this | expr: expr}, %{acc | stack: original_stack}}

      %Ash.CustomExpression{expression: expression, simple_expression: simple_expression} =
          custom_expression ->
        {expression, acc} = replace_refs(expression, acc)
        {simple_expression, acc} = replace_refs(simple_expression, acc)
        {%{custom_expression | expression: expression, simple_expression: simple_expression}, acc}

      %Ash.Query.Exists{expr: expr, resource: resource, related?: false} = exists ->
        original_stack = acc.stack
        [{_, _, _, domain, _} | _] = original_stack
        domain = Ash.Resource.Info.domain(resource) || domain
        action = Ash.Resource.Info.primary_action!(resource, :read)

        {expr, acc} =
          replace_refs(expr, %{
            acc
            | stack: [{resource, [], action, domain, nil} | original_stack]
          })

        {%{exists | expr: expr}, %{acc | stack: original_stack}}

      %Ash.Query.Exists{expr: expr, at_path: at_path, path: path} = exists ->
        full_path = at_path ++ path
        original_stack = acc.stack
        [{resource, current_path, _, domain, _} | _] = original_stack
        accessing_from = accessing_from(resource, full_path)
        {resource, action} = related_with_action(resource, full_path)

        {expr, acc} =
          replace_refs(expr, %{
            acc
            | stack: [
                {resource, current_path ++ full_path, action, domain, accessing_from}
                | original_stack
              ]
          })

        {%{exists | expr: expr}, %{acc | stack: original_stack}}

      %{__operator__?: true, left: left, right: right} = op ->
        {left, acc} = replace_refs(left, acc)
        {right, acc} = replace_refs(right, acc)

        {%{op | left: left, right: right}, acc}

      %{__function__?: true, arguments: arguments} = function ->
        {args, acc} =
          Enum.reduce(arguments, {[], acc}, fn arg, {args, acc} ->
            {arg, acc} = replace_refs(arg, acc)
            {[arg | args], acc}
          end)

        {%{function | arguments: Enum.reverse(args)}, acc}

      %Ash.Query.Ref{input?: true} = ref ->
        do_replace_ref(ref, acc)

      other ->
        {other, acc}
    end
  end

  defp do_replace_ref(
         %{
           attribute: %struct{name: name},
           relationship_path: relationship_path
         } = ref,
         acc
       )
       when struct in [Ash.Resource.Attribute, Ash.Resource.Aggregate, Ash.Resource.Calculation] do
    replace_named_ref(name, relationship_path, ref, acc)
  end

  defp do_replace_ref(
         %{
           attribute: %Ash.Query.Calculation{calc_name: name},
           relationship_path: relationship_path
         } = ref,
         acc
       )
       when is_atom(name) and not is_nil(name) do
    replace_named_ref(name, relationship_path, ref, acc)
  end

  defp do_replace_ref(
         %{
           attribute: %Ash.Query.Aggregate{agg_name: name},
           relationship_path: relationship_path
         } = ref,
         acc
       )
       when is_atom(name) and not is_nil(name) do
    replace_named_ref(name, relationship_path, ref, acc)
  end

  defp do_replace_ref(ref, acc) do
    {ref, acc}
  end

  defp replace_named_ref(
         name,
         relationship_path,
         ref,
         %{stack: [{parent, _path, action, domain, accessing_from} | _]} = acc
       ) do
    resource = Ash.Resource.Info.related(parent, relationship_path)

    accessing_from =
      if relationship_path == [],
        do: accessing_from,
        else: accessing_from(parent, relationship_path)

    action =
      case relationship_path do
        [] ->
          action

        path ->
          case Map.get(
                 Ash.Resource.Info.relationship(parent, path) || %{},
                 :read_action
               ) do
            nil ->
              Ash.Resource.Info.primary_action!(resource, :read)

            read_action ->
              Ash.Resource.Info.action(resource, read_action)
          end
      end

    expression_for_ref(resource, name, action, domain, accessing_from, ref, acc)
  end

  # A longer path may be an expanded `through`, and using its last hop would reveal fields that
  # loading the `through` hides.
  defp accessing_from(resource, [name]) do
    relationship = Ash.Resource.Info.relationship(resource, name)
    %{source: relationship.source, name: relationship.name}
  end

  defp accessing_from(_resource, _path), do: nil

  defp related_with_action(resource, path) do
    first = :lists.droplast(path)
    last = List.last(path)

    relationship =
      resource
      |> Ash.Resource.Info.related(first)
      |> Ash.Resource.Info.relationship(last)

    if relationship.read_action do
      {relationship.destination,
       Ash.Resource.Info.action(relationship.destination, relationship.read_action)}
    else
      {relationship.destination,
       Ash.Resource.Info.primary_action!(relationship.destination, :read)}
    end
  end

  defp expression_for_ref(resource, field, action, domain, accessing_from, ref, acc) do
    case field_condition(resource, field, action, domain, accessing_from, acc) do
      {:none, acc} ->
        {ref, acc}

      {:expr, expr, acc} ->
        # the field condition is relative to `resource`, so move it to the ref's path
        expr = Ash.Filter.move_to_relationship_path(expr, ref.relationship_path)

        {Ash.Expr.expr(
           if ^expr do
             ^ref
           else
             nil
           end
         ), acc}
    end
  end

  defp field_condition(resource, field, action, domain, accessing_from, acc) do
    if Ash.Policy.Authorizer in Ash.Resource.Info.authorizers(resource) &&
         !Enum.empty?(Ash.Policy.Info.field_policies(resource)) do
      key = {resource, action, accessing_from}

      {authorizer, acc} =
        case Map.fetch(acc.authorizers, key) do
          {:ok, authorizer} ->
            {authorizer, acc}

          :error ->
            authorizer = initial_state(acc.actor, resource, action, domain)

            query =
              resource
              |> Ash.Query.set_context(
                if(accessing_from, do: %{accessing_from: accessing_from}, else: %{})
              )
              |> Ash.Query.for_read(action.name, %{}, actor: acc.actor, tenant: acc.tenant)

            authorizer =
              ensure_context_in_authorizer(authorizer, %{
                query: query,
                changeset: nil,
                action_input: nil,
                domain: domain
              })

            {authorizer, %{acc | authorizers: Map.put(acc.authorizers, key, authorizer)}}
        end

      {expr, authorizer} =
        if field in Ash.Resource.Info.primary_key(resource) do
          # primary keys are always accessible
          {true, authorizer}
        else
          policies = Ash.Policy.Info.field_policies_for_field(resource, field)

          case strict_check_result(
                 %{
                   authorizer
                   | policies: policies
                 },
                 for_fields: [field],
                 context_description: "accessing field in filter"
               ) do
            {:authorized, authorizer} ->
              log_successful_policy_breakdown(authorizer)
              {true, authorizer}

            {:error, _} ->
              {false, authorizer}

            {:filter, authorizer, filter} ->
              log_successful_policy_breakdown(authorizer)
              {filter, authorizer}

            {:filter_and_continue, filter, _authorizer} ->
              raise """
              Was given a partial filter for a field policy for field #{inspect(field)}.

              Filter: #{inspect(filter)}

              Field policies must currently use only filter checks or simple checks.
              """

            {:continue, _} ->
              raise """
              Detected necessity for a runtime check for a field policy for field #{inspect(field)}.

              Field policies must currently use only filter checks or simple checks.
              """
          end
        end

      new_acc = %{acc | authorizers: Map.put(acc.authorizers, key, authorizer)}

      if expr == true do
        {:none, new_acc}
      else
        {:expr, expr, %{acc | authorizers: Map.put(acc.authorizers, key, authorizer)}}
      end
    else
      {:none, acc}
    end
  end

  @impl true
  def apply_field_level_auth(_resource, [], _opts), do: {:ok, []}

  def apply_field_level_auth(resource, records, opts) do
    if Ash.Policy.Info.field_policies(resource) == [] do
      {:ok, records}
    else
      actor = opts[:actor]
      tenant = opts[:tenant]
      domain = opts[:domain] || Ash.Resource.Info.domain(resource)
      context = opts[:context] || %{}
      restrict_to = opts[:for_fields]

      only_public? =
        case Ash.Policy.Info.private_fields_policy(resource) do
          :include -> false
          :show -> true
          :hide -> false
        end

      action = Ash.Resource.Info.primary_action(resource, :read)

      # Synthetic query just for the strict_check_result calls below.
      # It's never executed — we only need actor/tenant/domain/shared context
      # to compute the policy expressions.
      query =
        resource
        |> Ash.Query.new()
        |> Ash.Query.set_tenant(tenant)
        |> Ash.Query.set_context(context)
        |> Ash.Query.set_context(%{private: %{actor: actor}})

      authorizer =
        initial_state(actor, resource, action, domain)
        |> Map.merge(%{
          query: query,
          changeset: nil,
          action_input: nil,
          subject: query,
          context: query.context,
          domain: domain
        })

      pkey = Ash.Resource.Info.primary_key(resource)
      records = List.wrap(records)

      candidate_fields = fields_for_records(records, resource, only_public?)

      candidate_fields =
        if restrict_to do
          Enum.filter(candidate_fields, &(&1 in restrict_to))
        else
          candidate_fields
        end

      # Resolve each policy group:
      #   * `:authorized` → leave fields alone.
      #   * `:error`      → scrub fields directly (unconditional deny).
      #   * `:filter`     → build a `__ash_field_auth_check__` calc and
      #                     defer to `Ash.load` to evaluate it (eagerly
      #                     when `reuse_values?: true` resolves all refs,
      #                     otherwise via the data layer). We use a name
      #                     *other than* `__ash_fields_are_visible__`
      #                     specifically because `restrict_field_access`
      #                     strips that name unconditionally — we need
      #                     to read the value ourselves and scrub.
      candidate_fields
      |> Enum.reject(&(&1 in pkey))
      |> Enum.group_by(fn field ->
        Ash.Policy.Info.field_policies_for_field(resource, field)
      end)
      |> Enum.reduce_while({records, [], authorizer}, fn {policies, fields},
                                                         {records, calcs, authorizer} ->
        case strict_check_result(
               %{authorizer | policies: policies},
               for_fields: fields,
               context_description: "applying field-level auth"
             ) do
          {:authorized, authorizer} ->
            {:cont, {records, calcs, authorizer}}

          {:error, _exception} ->
            {:cont, {Enum.map(records, &scrub_fields(&1, fields)), calcs, authorizer}}

          {:filter, authorizer, expr} ->
            parsed =
              case expr do
                %Ash.Filter{expression: e} -> e
                other -> Ash.Filter.parse!(resource, other).expression
              end

            {:ok, calc} =
              Ash.Query.Calculation.new(
                {:__ash_field_auth_check__, fields},
                Ash.Resource.Calculation.Expression,
                [expr: parsed],
                :boolean,
                async?: false,
                actor: actor,
                tenant: tenant,
                source_context: query.context
              )

            {:cont, {records, [calc | calcs], authorizer}}

          {:filter_and_continue, _, _} ->
            {:halt, {:error, only_simple_or_filter_error()}}

          {:continue, _} ->
            {:halt, {:error, only_simple_or_filter_error()}}
        end
      end)
      |> case do
        {:error, error} ->
          {:error, error}

        {records, [], _authorizer} ->
          {:ok, records}

        {records, calcs, _authorizer} ->
          # Evaluate the visibility calcs via `Ash.load` with
          # `reuse_values?: true`. The calc engine tries eager eval
          # against the records (no DB hit for simple/filter checks),
          # and only drops to the data layer for refs it can't resolve
          # — and when it does, it batches across the whole record
          # set.
          load_opts = [
            actor: actor,
            tenant: tenant,
            domain: domain,
            context: context,
            authorize?: false,
            reuse_values?: true
          ]

          case Ash.load(records, calcs, load_opts) do
            {:ok, loaded} ->
              {:ok, Enum.map(List.wrap(loaded), &apply_field_auth_check_results/1)}

            {:error, error} ->
              {:error, error}
          end
      end
    end
  end

  @impl true
  def evaluate_field_policies(subject, fields, opts) do
    resource = subject.resource

    if Enum.empty?(Ash.Policy.Info.field_policies(resource)) do
      # If there are no field policies, access is allowed by default
      {:ok, Map.new(fields, &{&1, true})}
    else
      domain = opts[:domain] || Ash.Resource.Info.domain(resource)

      authorizer =
        opts[:actor]
        |> initial_state(resource, subject.action, domain)
        |> ensure_context_in_authorizer(%{
          query: (match?(%Ash.Query{}, subject) && subject) || nil,
          changeset: (match?(%Ash.Changeset{}, subject) && subject) || nil,
          action_input: (match?(%Ash.ActionInput{}, subject) && subject) || nil,
          domain: domain
        })

      pkey = Ash.Resource.Info.primary_key(resource)

      fields
      |> Enum.group_by(fn field ->
        if field in pkey do
          # primary keys are always accessible
          :__primary_key__
        else
          Ash.Policy.Info.field_policies_for_field(resource, field)
        end
      end)
      |> Enum.reduce_while({:ok, %{}, authorizer}, fn
        {:__primary_key__, group}, {:ok, results, authorizer} ->
          {:cont, {:ok, put_fields(results, group, true), authorizer}}

        {nil, group}, {:ok, results, authorizer} ->
          # Fields without field policies can only be private fields here,
          # since coverage of public fields is enforced at compile time, so
          # `private_fields` decides their visibility.
          visible? = Ash.Policy.Info.private_fields_policy(resource) == :show
          {:cont, {:ok, put_fields(results, group, visible?), authorizer}}

        {policies, group}, {:ok, results, authorizer} ->
          case strict_check_result(
                 %{authorizer | policies: policies},
                 for_fields: group,
                 context_description: "evaluating field policies"
               ) do
            {:authorized, authorizer} ->
              log_successful_policy_breakdown(authorizer)
              {:cont, {:ok, put_fields(results, group, true), authorizer}}

            {:error, _error} ->
              {:cont, {:ok, put_fields(results, group, false), authorizer}}

            {:filter, authorizer, filter} ->
              log_successful_policy_breakdown(authorizer)
              %{expression: expr} = Ash.Filter.parse!(resource, filter)
              {:cont, {:ok, put_fields(results, group, {:filter, expr}), authorizer}}

            {:filter_and_continue, _filter, _authorizer} ->
              {:halt, {:error, only_simple_or_filter_error()}}

            {:continue, _authorizer} ->
              {:halt, {:error, only_simple_or_filter_error()}}
          end
      end)
      |> case do
        {:ok, results, _authorizer} -> {:ok, results}
        {:error, error} -> {:error, error}
      end
    end
  end

  defp put_fields(results, fields, value) do
    Enum.reduce(fields, results, &Map.put(&2, &1, value))
  end

  @impl true
  def protected_fields(resource) do
    resource
    |> Ash.Policy.Info.field_policies()
    |> Enum.flat_map(& &1.fields)
    |> Enum.uniq()
    |> Enum.filter(&protected_field?(resource, &1))
  end

  defp protected_field?(resource, field) do
    resource
    |> Ash.Policy.Info.field_policies_for_field(field)
    |> case do
      nil ->
        false

      policies ->
        Policy.expression(policies, %{resource: resource}) != true
    end
  end

  defp only_simple_or_filter_error do
    Ash.Error.Forbidden.exception(
      errors: ["Field policies must currently use only filter checks or simple checks"]
    )
  end

  defp fields_for_records(records, resource, only_public?) do
    resource
    |> Ash.Resource.Info.fields([:attributes, :calculations, :aggregates])
    |> then(fn fields ->
      if only_public?, do: Stream.filter(fields, & &1.public?), else: fields
    end)
    |> Stream.map(& &1.name)
    |> Enum.filter(fn name -> Enum.any?(records, &Ash.Resource.selected?(&1, name)) end)
  end

  defp scrub_fields(record, fields) do
    Enum.reduce(fields, record, fn field, record ->
      type =
        case Ash.Resource.Info.field(record.__struct__, field) do
          %Ash.Resource.Aggregate{} -> :aggregate
          %Ash.Resource.Attribute{} -> :attribute
          %Ash.Resource.Calculation{} -> :calculation
          _ -> :attribute
        end

      Map.put(record, field, %Ash.ForbiddenField{field: field, type: type})
    end)
  end

  # After `Ash.load` populates the field-auth-check calcs on each
  # record, walk them and scrub any field whose calc resolved falsy.
  # Also strip the synthetic calc entries from the result so callers
  # don't see them.
  defp apply_field_auth_check_results(record) do
    record.calculations
    |> Enum.reduce(record, fn
      {{:__ash_field_auth_check__, fields}, value}, rec ->
        rec =
          if value do
            rec
          else
            scrub_fields(rec, fields)
          end

        Map.update!(rec, :calculations, &Map.delete(&1, {:__ash_field_auth_check__, fields}))

      _, rec ->
        rec
    end)
  end

  @impl true
  def add_calculations(query_or_changeset, authorizer, context) do
    authorizer = ensure_context_in_authorizer(authorizer, context)

    if Ash.Policy.Info.field_policies(query_or_changeset.resource) == [] do
      # If there are no field policies, access is allowed by default
      # and we don't need to add any calculations
      {:ok, query_or_changeset, authorizer}
    else
      only_public? =
        case Ash.Policy.Info.private_fields_policy(query_or_changeset.resource) do
          :include -> false
          :show -> true
          :hide -> false
        end

      accessing_fields =
        case query_or_changeset do
          %Ash.Query{} = query ->
            Ash.Query.accessing(query, [:attributes, :calculations, :aggregates], only_public?)

          %Ash.Changeset{} = changeset ->
            Ash.Changeset.accessing(
              changeset,
              [:attributes, :calculations, :aggregates],
              only_public?
            )
        end

      pkey = Ash.Resource.Info.primary_key(query_or_changeset.resource)

      accessing_fields
      # primary keys are always accessible
      |> Enum.reject(&(&1 in pkey))
      |> Enum.group_by(fn field ->
        Ash.Policy.Info.field_policies_for_field(query_or_changeset.resource, field)
      end)
      |> Enum.reduce(
        {query_or_changeset, authorizer},
        fn {policies, fields}, {query_or_changeset, authorizer} ->
          {expr, authorizer} =
            case strict_check_result(
                   %{
                     authorizer
                     | policies: policies
                   }
                   |> add_query_or_changeset(query_or_changeset),
                   for_fields: fields,
                   context_description: "selecting or loading fields"
                 ) do
              {:authorized, authorizer} ->
                log_successful_policy_breakdown(authorizer)
                {true, authorizer}

              {:error, _} ->
                {false, authorizer}

              {:filter, authorizer, filter} ->
                log_successful_policy_breakdown(authorizer)
                {filter, authorizer}

              {:filter_and_continue, filter, _authorizer} ->
                raise """
                Was given a partial filter for a field policy for fields #{inspect(fields)}.

                Filter: #{inspect(filter)}

                Field policies must currently use only filter checks or simple checks.
                """

              {:continue, _} ->
                raise """
                Detected necessity for a runtime check for a field policy for fields #{inspect(fields)}.

                Field policies must currently use only filter checks or simple checks.
                """
            end

          # This is a hack that we need to clean up.
          # Creating this kind of expression should be its own thing that we do
          # with something in the `Expr` module

          %{expression: expr} = Ash.Filter.parse!(query_or_changeset.resource, expr)

          {:ok, calculation} =
            Ash.Query.Calculation.new(
              {:__ash_fields_are_visible__, fields},
              Ash.Resource.Calculation.Expression,
              [expr: expr],
              :boolean,
              async?: false
            )

          case query_or_changeset do
            %Ash.Query{} = query ->
              {Ash.Query.load(
                 query,
                 calculation
               ), authorizer}

            %Ash.Changeset{} = query ->
              {Ash.Changeset.load(
                 query,
                 calculation
               ), authorizer}
          end
        end
      )
      |> then(fn {result, authorizer} ->
        {:ok, result, authorizer}
      end)
    end
  end

  defp ensure_context_in_authorizer(authorizer, context) do
    subject = context.query || context.changeset || context[:action_input]

    %{
      authorizer
      | query: context.query,
        changeset: context.changeset,
        action_input: context[:action_input],
        subject: subject,
        context: (subject && subject.context) || %{},
        domain: context.domain
    }
  end

  defp add_query_or_changeset(
         authorizer,
         %Ash.Query{} = query
       ),
       do: %{authorizer | query: query, subject: query}

  defp add_query_or_changeset(
         authorizer,
         %Ash.Changeset{} = changeset
       ),
       do: %{authorizer | changeset: changeset, subject: changeset}

  defp add_query_or_changeset(
         authorizer,
         _
       ),
       do: authorizer

  @doc false
  def strict_check_all_facts(authorizer) do
    case Checker.strict_check_all_facts(authorizer) do
      {:ok, authorizer, new_facts} ->
        %{authorizer | facts: new_facts}

      _ ->
        authorizer
    end
  end

  defp strict_filter(authorizer) do
    {filterable, require_check} =
      authorizer.scenarios
      |> Enum.split_with(fn scenario ->
        Enum.all?(scenario, fn {{check_module, opts}, _} ->
          opts[:access_type] == :filter ||
            match?(
              {:ok, v} when is_boolean(v),
              Ash.Policy.Policy.fetch_fact(authorizer.facts, {check_module, opts})
            )
        end)
      end)

    {filter, deferred_scenarios} = strict_filters(filterable, authorizer)

    require_check = require_check ++ deferred_scenarios

    case {filter, require_check} do
      {[], []} ->
        {:authorized, authorizer}

      {_filters, []} ->
        if Enum.any?(filter, &(&1 == true)) do
          {:authorized, authorizer}
        else
          case filter do
            [filter] ->
              with {:ok, %Ash.Filter{expression: filter}} <-
                     Ash.Filter.parse(authorizer.resource, filter) do
                {:filter, authorizer, filter}
              end

            filters ->
              with {:ok, %Ash.Filter{expression: filter}} <-
                     Ash.Filter.parse(authorizer.resource, or: filters) do
                {:filter, authorizer, filter}
              end
          end
        end

      {_filters, _require_check} ->
        case global_filters(authorizer) do
          nil ->
            maybe_forbid_strict(authorizer)

          {filters, scenarios_without_global} ->
            with {:ok, %Ash.Filter{expression: filter}} <-
                   Ash.Filter.parse(authorizer.resource, and: filters) do
              if filter_decides_read?(authorizer, scenarios_without_global) do
                {:filter, authorizer, filter}
              else
                {:filter_and_continue, filter,
                 %{authorizer | check_scenarios: scenarios_without_global}}
              end
            end
        end
    end
  end

  # Any one scenario is enough to authorize a record. A scenario with nothing left in it, once
  # the checks that every scenario requires have become the filter, is met by every record the
  # filter keeps, so there is nothing to check against the records. This is what makes an
  # `access_type :runtime` policy with a single filter check a plain filter, which a read that
  # returns no records to check, like an aggregate, can still apply.
  defp filter_decides_read?(authorizer, scenarios_without_global) do
    authorizer.action.type == :read && Enum.any?(scenarios_without_global, &(&1 == %{}))
  end

  defp strict_filters(filterable, authorizer) do
    filterable
    |> Enum.map(fn scenario ->
      relevant =
        scenario
        |> Enum.filter(fn {{check_module, check_opts}, _} ->
          Ash.Policy.Check.type(check_module) == :filter &&
            check_opts[:access_type] in [:filter, :runtime]
        end)
        |> Enum.reject(fn {{check_module, check_opts}, result} ->
          match?({:ok, ^result}, Policy.fetch_fact(authorizer.facts, {check_module, check_opts}))
        end)
        |> Map.new()

      {scenario, relevant}
    end)
    |> Enum.reduce({[], []}, fn {original_scenario, relevant}, {or_filters, deferred} ->
      if relevant == %{} do
        {[false | or_filters], deferred}
      else
        per_check =
          Enum.map(relevant, fn
            {{check_module, check_opts}, true} ->
              resolve_auto_filter(check_module, check_opts, authorizer, :positive)

            {{check_module, check_opts}, false} ->
              resolve_auto_filter(check_module, check_opts, authorizer, :negative)
          end)

        cond do
          Enum.any?(per_check, &(&1 == :unknown)) ->
            {or_filters, [original_scenario | deferred]}

          per_check == [] ->
            {or_filters, deferred}

          match?([_], per_check) ->
            {[hd(per_check) | or_filters], deferred}

          true ->
            {[[and: per_check] | or_filters], deferred}
        end
      end
    end)
    |> then(fn {or_filters, deferred} -> {Enum.reverse(or_filters), Enum.reverse(deferred)} end)
  end

  defp resolve_auto_filter(check_module, check_opts, authorizer, direction) do
    fetch =
      case direction do
        :positive ->
          fn ->
            Ash.Policy.Check.auto_filter(
              check_module,
              authorizer.actor,
              authorizer,
              check_opts
            )
          end

        :negative ->
          fn ->
            if :erlang.function_exported(check_module, :auto_filter_not, 3) do
              Ash.Policy.Check.auto_filter_not(
                check_module,
                authorizer.actor,
                authorizer,
                check_opts
              )
            else
              case Ash.Policy.Check.auto_filter(
                     check_module,
                     authorizer.actor,
                     authorizer,
                     check_opts
                   ) do
                :unknown -> :unknown
                inner -> [not: nil_to_false(inner)]
              end
            end
          end
      end

    result =
      try do
        fetch.()
      rescue
        e ->
          reraise Ash.Error.to_ash_error(e, __STACKTRACE__,
                    bread_crumbs:
                      "Creating filter for check: #{Ash.Policy.Check.describe(check_module, check_opts)} on resource: #{authorizer.resource}"
                  ),
                  __STACKTRACE__
      end

    case result do
      :unknown -> :unknown
      nil -> false
      false -> false
      other -> other
    end
  end

  defp nil_to_false(nil), do: false
  defp nil_to_false(v), do: v

  def print_tuple_boolean({op, l, r}) when op in [:and, :or] do
    "(#{print_tuple_boolean(l)} #{op} #{print_tuple_boolean(r)})"
  end

  def print_tuple_boolean({:not, l}) do
    "not #{print_tuple_boolean(l)}"
  end

  def print_tuple_boolean({check, opts}) do
    Ash.Policy.Check.describe(check, opts)
  end

  def print_tuple_boolean(v) do
    inspect(v)
  end

  defp maybe_forbid_strict(authorizer) do
    {:continue, %{authorizer | check_scenarios: authorizer.scenarios}}
  end

  defp global_filters(authorizer, scenarios \\ nil, filter \\ []) do
    scenarios = scenarios || authorizer.scenarios

    global_check_value =
      Enum.find_value(scenarios, fn scenario ->
        Enum.find(scenario, fn {{check_module, _opts} = check, value} ->
          Ash.Policy.Check.type(check_module) == :filter &&
            Enum.all?(scenarios, &(Map.fetch(&1, check) == {:ok, value}))
        end)
      end)

    case global_check_value do
      nil ->
        case filter do
          [] ->
            nil

          filter ->
            {filter, scenarios}
        end

      {{check_module, check_opts}, required_status} ->
        additional_filter =
          if required_status do
            Ash.Policy.Check.auto_filter(check_module, authorizer.actor, authorizer, check_opts)
          else
            if :erlang.function_exported(check_module, :auto_filter_not, 3) do
              Ash.Policy.Check.auto_filter_not(
                check_module,
                authorizer.actor,
                authorizer,
                check_opts
              )
            else
              case Ash.Policy.Check.auto_filter(
                     check_module,
                     authorizer.actor,
                     authorizer,
                     check_opts
                   ) do
                :unknown -> :unknown
                inner -> [not: nil_to_false(inner)]
              end
            end
          end

        case additional_filter do
          :unknown ->
            # A globally-required filter can't be expressed pre-flight; let
            # the require_check pipeline handle it via check/4 instead of
            # extracting a global filter for it.
            case filter do
              [] -> nil
              filter -> {filter, scenarios}
            end

          additional_filter ->
            additional_filter = nil_to_false(additional_filter)
            scenarios = remove_clause(scenarios, {check_module, check_opts})
            new_facts = Map.put(authorizer.facts, {check_module, check_opts}, required_status)

            global_filters(
              %{authorizer | facts: new_facts},
              scenarios,
              [additional_filter | filter]
            )
        end
    end
  end

  defp remove_clause(scenarios, clause) do
    Enum.map(scenarios, &Map.delete(&1, clause))
  end

  defp check_result(authorizer) do
    {data, authorizer, any_forbidden?} =
      authorizer.data
      |> Enum.reduce({[], authorizer, false}, fn record, {data, authorizer, any_forbidden?} ->
        authorizer.scenarios
        |> Enum.reject(&scenario_impossible?(&1, authorizer, record))
        |> case do
          [] ->
            {data, authorizer, true}

          scenarios ->
            case do_check_result(scenarios, authorizer, record) do
              {:ok, authorizer} ->
                {[record | data], authorizer, any_forbidden?}

              {:forbidden, authorizer} ->
                {data, authorizer, true}
            end
        end
      end)

    log_successful_policy_breakdown(authorizer)

    if any_forbidden? do
      {:data, Enum.reverse(data)}
    else
      :authorized
    end
  end

  defp log_successful_policy_breakdown(authorizer, filter \\ nil) do
    case Ash.Policy.Info.log_successful_policy_breakdowns() do
      nil ->
        if authorizer.subject.context[:private][:authorizer_log?] do
          do_log_successful_policy_breakdown(authorizer, filter, :info)
        else
          :ok
        end

      level ->
        do_log_successful_policy_breakdown(authorizer, filter, level)
    end
  end

  defp do_log_successful_policy_breakdown(authorizer, filter, level) do
    title =
      "Successful authorization: #{inspect(authorizer.resource)}.#{authorizer.action.name}\n"

    Logger.log(
      level,
      [
        title
        | Ash.Error.Forbidden.Policy.get_breakdown(
            authorizer.facts,
            filter,
            authorizer.policies,
            success?: true,
            help_text?: false,
            domain: authorizer.domain,
            resource: authorizer.resource,
            actor: authorizer.actor,
            action: authorizer.action,
            subject: authorizer.subject,
            for_fields: authorizer.for_fields
          )
      ]
    )
  end

  defp do_check_result(cleaned_scenarios, authorizer, record) do
    if Enum.any?(cleaned_scenarios, &scenario_applies?(&1, authorizer, record)) do
      {:ok, authorizer}
    else
      case Enum.reject(cleaned_scenarios, &scenario_impossible?(&1, authorizer, record)) do
        [] ->
          {:forbidden, authorizer}

        scenarios ->
          check_facts_until_known(scenarios, authorizer, record)
      end
    end
  end

  defp scenario_applies?(scenario, authorizer, record) do
    Enum.all?(scenario, fn {clause, requirement} ->
      case Policy.fetch_fact(authorizer.facts, clause) do
        {:ok, ^requirement} ->
          true

        _ ->
          record_fact(authorizer, clause, record) == {:ok, requirement}
      end
    end)
  end

  defp scenario_impossible?(scenario, authorizer, record) do
    Enum.any?(scenario, fn {clause, requirement} ->
      case Map.fetch(authorizer.facts, clause) do
        {:ok, value} when is_boolean(value) and value != requirement ->
          true

        _ ->
          case record_fact(authorizer, clause, record) do
            {:ok, value} -> value != requirement
            :error -> false
          end
      end
    end)
  end

  # `data_facts` holds, per check run with `check/4`, the primary keys of the
  # records that check is true for. A record missing from that set is one the
  # check is false for.
  defp record_fact(authorizer, clause, record) do
    case Map.fetch(authorizer.data_facts, clause) do
      {:ok, ids_that_match} ->
        pkey = Map.take(record, Ash.Resource.Info.primary_key(authorizer.resource))

        {:ok, MapSet.member?(ids_that_match, pkey)}

      :error ->
        :error
    end
  end

  defp check_facts_until_known(scenarios, authorizer, record) do
    scenarios
    |> find_fact_to_check(authorizer)
    |> case do
      nil ->
        if Enum.any?(scenarios, &scenario_applies?(&1, authorizer, record)) do
          {:ok, authorizer}
        else
          {:forbidden, authorizer}
        end

      {fact, _value} ->
        new_authorizer =
          check_fact(fact, authorizer)

        if Enum.any?(scenarios, &scenario_applies?(&1, new_authorizer, record)) do
          {:ok, new_authorizer}
        else
          check_facts_until_known(scenarios, new_authorizer, record)
        end
    end
  end

  defp check_fact({check_module, check_opts}, authorizer) do
    if Ash.Policy.Check.type(check_module) == :simple do
      raise "Assumption failed"
    else
      if authorizer.action.type == :read ||
           (Ash.DataLayer.data_layer_can?(authorizer.resource, :transact) &&
              Ash.DataLayer.in_transaction?(authorizer.resource)) do
        authorized_records =
          Ash.Policy.Check.check(
            check_module,
            authorizer.actor,
            records_for_check(authorizer),
            authorizer,
            check_opts
          )

        pkey = Ash.Resource.Info.primary_key(authorizer.resource)

        pkeys = MapSet.new(authorized_records, &Map.take(&1, pkey))

        %{
          authorizer
          | data_facts: Map.put(authorizer.data_facts, {check_module, check_opts}, pkeys)
        }
      else
        raise """
        Attempted to use a `check/4` function on a non-read action with a resource who's data layer does
        not support transactions or is not currently in a transaction. This means that you have a policy
        set to `access_type :runtime` that is unsafe to be set as such. Authorization over
        create/update/destroy actions for resources that don't support transactions must only be done with
        filter and/or strict checks.
        """
      end
    end
  end

  # A check run with `check/4` reads the records' attributes, so it is given
  # them as a read that selects every attribute would return them, even when
  # the read selected fewer. That includes the attributes that are not selected
  # by default. An attribute left out would reach it as `%Ash.NotLoaded{}`,
  # which is truthy. The records the read returns are not changed: the check's
  # result is kept by primary key.
  defp records_for_check(authorizer) do
    missing =
      authorizer.resource
      |> Ash.Resource.Info.attributes()
      |> Enum.map(& &1.name)
      |> Enum.filter(fn attribute ->
        Enum.any?(authorizer.data, &match?(%Ash.NotLoaded{}, Map.get(&1, attribute)))
      end)

    if missing == [] do
      authorizer.data
    else
      Ash.load!(
        authorizer.data,
        missing,
        [
          reuse_values?: true,
          authorize?: false,
          domain: authorizer.domain,
          tenant: subject_tenant(authorizer.subject),
          # Made by the authorizer, so a domain that requires authorization allows it. An action
          # that bypasses multitenancy has records of every tenant, so they are loaded that way.
          context: %{private: %{internal?: true, multitenancy: subject_multitenancy(authorizer)}}
        ] ++ subject_as_of(authorizer.subject)
      )
    end
  end

  @doc false
  # The records of `records` that `filter` is true for, decided in the data layer as the action
  # decides it: for its actor, in its tenant and with its multitenancy, and at its point in time.
  # The calculations in the filter are given the action's context, as the action's own
  # calculations are, so they read the same `^actor(...)` and `^context(...)`. The action's
  # context is not the context of this query, which is only what it needs to be read.
  #
  # The records are not read through a read action, so its filter and preparations are not part
  # of the check: the filter is decided on exactly the records it is given.
  #
  # `source` holds the action's `:resource`, `:domain`, `:actor`, `:subject` and `:action`, as
  # the authorizer's state does.
  def records_matching(records, filter, source, tracer \\ nil) do
    %{resource: resource, domain: domain, actor: actor, subject: subject} = source
    tenant = subject_tenant(subject)
    action_context = Map.get(subject, :context) || %{}

    resource
    |> Ash.Query.new(domain: domain)
    |> Ash.Query.set_tenant(tenant)
    |> Ash.Query.as_of(subject_as_of(subject)[:as_of])
    |> Ash.Query.set_context(%{
      private: %{actor: actor, internal?: true, multitenancy: subject_multitenancy(source)}
    })
    |> Ash.Query.do_filter(Ash.pkey_filter(records, Ash.Resource.Info.primary_key(resource)))
    |> Ash.Query.do_filter(filter)
    |> Ash.Actions.Read.handle_multitenancy()
    |> case do
      {:ok, query} ->
        query
        |> Ash.Actions.Read.add_calc_context_to_query(
          actor,
          true,
          tenant,
          tracer,
          domain,
          expand?: true,
          parent_stack: Ash.Actions.Read.parent_stack_from_context(action_context),
          source_context: action_context
        )
        |> Ash.Query.data_layer_query()
        |> case do
          {:ok, data_layer_query} ->
            case Ash.DataLayer.run_query(data_layer_query, resource) do
              {:ok, results} -> {:ok, results}
              {:error, :no_rollback, error} -> {:error, error}
              {:error, error} -> {:error, error}
            end

          {:error, error} ->
            {:error, error}
        end

      {:error, error} ->
        {:error, error}
    end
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

  @doc false
  def subject_tenant(%{tenant: tenant}), do: tenant
  def subject_tenant(_), do: nil

  @doc false
  # A read "as of" a point in time is given that version's attributes. A write "as of" one
  # changes the version of that point in time, or of the start of the range it is given.
  def subject_as_of(%Ash.Query{as_of: as_of}) when not is_nil(as_of), do: [as_of: as_of]

  def subject_as_of(%Ash.Changeset{as_of: as_of}) when not is_nil(as_of) do
    case Ash.Temporal.resolve_write_as_of(as_of) do
      nil -> []
      as_of -> [as_of: as_of]
    end
  end

  def subject_as_of(_), do: []

  defp find_fact_to_check(scenarios, authorizer) do
    scenarios
    |> Enum.concat()
    |> Enum.find(fn {key, _value} ->
      authorizer.facts[key] in [:unknown, nil] and not Map.has_key?(authorizer.data_facts, key)
    end)
  end

  defp strict_check_result(authorizer, opts \\ []) do
    %{authorizer | for_fields: opts[:for_fields]}
    |> Checker.strict_check_scenarios()
    |> handle_strict_check_result(opts)
  end

  defp handle_strict_check_result({:ok, true, authorizer}, _opts), do: {:authorized, authorizer}

  defp handle_strict_check_result({:ok, none, authorizer}, opts) when none in [false, []] do
    handle_strict_check_result({:error, authorizer, :unsatisfiable}, opts)
  end

  defp handle_strict_check_result({:ok, scenarios, authorizer}, _opts) do
    case Checker.find_real_scenarios(scenarios, authorizer.facts) do
      [] ->
        maybe_strict_filter(authorizer, scenarios)

      _real_scenarios ->
        {:authorized, authorizer}
    end
  end

  defp handle_strict_check_result({:error, authorizer, :unsatisfiable}, opts) do
    base_opts =
      base_exception_opts(authorizer)
      |> Keyword.merge(
        context_description: opts[:context_description],
        for_fields: opts[:for_fields],
        scenarios: []
      )

    cond do
      authorizer.action.type == :action || Enum.empty?(authorizer.policies || []) ->
        {:error, build_policy_exception(base_opts, authorizer)}

      forbidden_due_to_strict_policy?(authorizer) ->
        {:error, build_policy_exception(base_opts, authorizer)}

      true ->
        {:filter, authorizer, false}
    end
  end

  defp handle_strict_check_result({:error, _authorizer, exception}, _opts) do
    {:error, Ash.Error.to_ash_error(exception)}
  end

  defp maybe_strict_filter(authorizer, scenarios) do
    strict_filter(%{authorizer | scenarios: scenarios})
  end

  defp forbidden_due_to_strict_policy?(authorizer) do
    no_filter_static_forbidden_reads? =
      Keyword.get(
        Application.get_env(:ash, :policies, []),
        :no_filter_static_forbidden_reads?,
        true
      )

    if no_filter_static_forbidden_reads? || authorizer.for_fields ||
         authorizer.action.type != :read do
      true
    else
      if Enum.any?(authorizer.policies, fn policy ->
           {all_conditions_true?, _authorizer} =
             Enum.reduce_while(policy.condition || [], {true, authorizer}, fn
               {check_module, check_opts}, {_acc, auth} ->
                 case Policy.fetch_or_strict_check_fact(auth, {check_module, check_opts}) do
                   {:ok, true, updated_auth} ->
                     {:cont, {true, updated_auth}}

                   _ ->
                     {:halt, {false, auth}}
                 end
             end)

           all_conditions_true?
         end) do
        authorizer.policies
        |> Enum.reduce_while(false, fn policy, _acc ->
          if policy.access_type == :strict do
            {all_conditions_true?, updated_authorizer} =
              Enum.reduce_while(
                policy.condition || [],
                {true, authorizer},
                fn {check_module, check_opts}, {_acc, auth} ->
                  case Policy.fetch_or_strict_check_fact(auth, {check_module, check_opts}) do
                    {:ok, true, updated_auth} ->
                      {:cont, {true, updated_auth}}

                    _ ->
                      {:halt, {false, auth}}
                  end
                end
              )

            if all_conditions_true? and policy_fails_statically?(updated_authorizer, policy) do
              {:halt, true}
            else
              {:cont, false}
            end
          else
            {:cont, false}
          end
        end)
      else
        true
      end
    end
  end

  defp policy_fails_statically?(authorizer, policy) do
    Enum.reduce_while(policy.policies, {:forbidden, authorizer}, fn check, {status, auth} ->
      case check.type do
        :authorize_if ->
          case Policy.fetch_or_strict_check_fact(
                 auth,
                 {check.check_module, check.check_opts}
               ) do
            {:ok, true, updated_auth} ->
              {:halt, {:authorized, updated_auth}}

            {:ok, _, updated_auth} ->
              {:cont, {status, updated_auth}}

            {:error, updated_auth} ->
              {:halt, {:forbidden, updated_auth}}
          end

        :forbid_if ->
          case Policy.fetch_or_strict_check_fact(
                 auth,
                 {check.check_module, check.check_opts}
               ) do
            {:ok, true, updated_auth} ->
              {:halt, {:forbidden, updated_auth}}

            {:ok, _, updated_auth} ->
              {:cont, {status, updated_auth}}

            {:error, updated_auth} ->
              {:halt, {:forbidden, updated_auth}}
          end

        :authorize_unless ->
          case Policy.fetch_or_strict_check_fact(
                 auth,
                 {check.check_module, check.check_opts}
               ) do
            {:ok, false, updated_auth} ->
              {:halt, {:authorized, updated_auth}}

            {:ok, _, updated_auth} ->
              {:cont, {status, updated_auth}}

            {:error, updated_auth} ->
              {:halt, {:forbidden, updated_auth}}
          end

        :forbid_unless ->
          case Policy.fetch_or_strict_check_fact(
                 auth,
                 {check.check_module, check.check_opts}
               ) do
            {:ok, false, updated_auth} ->
              {:halt, {:forbidden, updated_auth}}

            {:ok, _, updated_auth} ->
              {:cont, {status, updated_auth}}

            {:error, updated_auth} ->
              {:halt, {:forbidden, updated_auth}}
          end
      end
    end)
    |> elem(0)
    |> Kernel.==(:forbidden)
  end

  defp get_policies(authorizer) do
    %{
      authorizer
      | policies: Ash.Policy.Info.policies(authorizer.domain, authorizer.resource)
    }
  end

  def expr_check(expr) do
    {:ok, {Ash.Policy.Check.Expression, expr: expr}}
  end

  @templates [
    :_actor,
    :_arg,
    :_ref,
    :_combination,
    :_parent,
    :_atomic_ref,
    :_context
  ]

  def template_var({template_var, _} = expr)
      when template_var in @templates do
    {:ok, {Ash.Policy.Check.Expression, expr: expr}}
  end

  def template_var({template_var, _, _} = expr)
      when template_var in @templates do
    {:ok, {Ash.Policy.Check.Expression, expr: expr}}
  end

  def template_var(_), do: {:error, "not a template var"}
end
