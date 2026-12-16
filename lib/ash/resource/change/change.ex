# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Resource.Change do
  @moduledoc """
  The behaviour for an action-specific resource change.

  `c:init/1` is defined automatically by `use Ash.Resource.Change`, but can be implemented if you want to validate/transform any
  options passed to the module.

  The main function is `c:change/3`. It takes the changeset, any options that were provided
  when this change was configured on a resource, and the context, which currently only has
  the actor.
  """
  require Logger

  @change_callback_process_key {__MODULE__, :change_callback}

  defstruct [
    :change,
    :on,
    :only_when_valid?,
    :description,
    :always_atomic?,
    where: [],
    __spark_metadata__: nil
  ]

  @typedoc """
  A change declaration from the resource DSL. It records the implementation,
  the action types it applies to, and any `:where` conditions.

  See [Changes](/documentation/topics/resources/changes.md).
  """
  @type t :: %__MODULE__{__spark_metadata__: Spark.Dsl.Entity.spark_meta()}
  @typedoc """
  A change implementation module or a `{module, opts}` tuple.

  The implementation receives the options after `c:init/1` normalizes them.
  """
  @type ref :: {module(), Keyword.t()} | module()

  @doc false
  def schema do
    [
      on: [
        type: {:wrap_list, {:in, [:create, :update, :destroy]}},
        default: [:create, :update],
        doc: """
        The action types the change should run on. Destroy actions are omitted by default as most changes don't make sense for a destroy.
        """
      ],
      only_when_valid?: [
        type: :boolean,
        default: false,
        doc: """
        If the change should only be run on valid changes. By default, all changes are run unless stated otherwise here.
        """
      ],
      description: [
        type: :string,
        doc: "An optional description for the change"
      ],
      change: [
        type:
          {:spark_function_behaviour, Ash.Resource.Change, Ash.Resource.Change.Builtins,
           {Ash.Resource.Change.Function, 2}},
        doc: """
        The module and options for a change. Also accepts a function that takes the changeset and the context. See `Ash.Resource.Change.Builtins` for builtin changes.
        """,
        required: true
      ],
      where: [
        type:
          {:wrap_list,
           {:spark_function_behaviour, Ash.Resource.Validation, Ash.Resource.Validation.Builtins,
            {Ash.Resource.Validation.Function, 2}}},
        required: false,
        default: [],
        doc: """
        Validations that should pass in order for this change to apply. These validations failing will result in this change being ignored.
        """
      ],
      always_atomic?: [
        type: :boolean,
        default: false,
        doc:
          "By default, changes are only run atomically if all changes will be run atomically or if there is no `change/3` callback defined. Set this to `true` to run it atomically always."
      ]
    ]
  end

  @doc false
  def action_schema do
    Keyword.delete(schema(), :on)
  end

  @doc false
  def change({module, opts}) when is_atom(module) do
    if Keyword.keyword?(opts) do
      {:ok, {module, opts}}
    else
      {:error, "Expected opts to be a keyword, got: #{inspect(opts)}"}
    end
  end

  def change(module) when is_atom(module), do: {:ok, {module, []}}

  def change(other) do
    {:error, "Expected a module and opts, got: #{inspect(other)}"}
  end

  @doc false
  @spec change(module(), Ash.Changeset.t(), Keyword.t(), Ash.Resource.Change.Context.t()) ::
          Ash.Changeset.t()
  def change(module, changeset, opts, context) do
    Ash.Temporal.assert_temporal_safe!(:change, module, opts, changeset)

    previous_callback = Process.get(@change_callback_process_key)

    Process.put(@change_callback_process_key, %{
      module: module,
      resource: changeset.resource,
      action: changeset.action && changeset.action.name,
      warn?: changeset.context[:warn_on_actions_in_change?] != false,
      warned?: false
    })

    try do
      Ash.BehaviourHelpers.call_and_validate_return(
        module,
        :change,
        [changeset, opts, context],
        [%Ash.Changeset{}],
        behaviour: __MODULE__,
        callback_name: "change/3"
      )
    after
      if previous_callback do
        Process.put(@change_callback_process_key, previous_callback)
      else
        Process.delete(@change_callback_process_key)
      end
    end
  end

  @doc false
  def warn_on_action_in_change do
    case Process.get(@change_callback_process_key) do
      %{warn?: true, warned?: false} = callback ->
        if Application.get_env(:ash, :warn_on_actions_in_change?, true) != false do
          Process.put(@change_callback_process_key, %{callback | warned?: true})

          Logger.warning("""
          An Ash action was called from inside the `change/3` callback for #{inspect(callback.resource)}.#{callback.action}.

          Actions called in a change callback run while the changeset is being built. Move the action call into a lifecycle hook such as `before_action/2` or `after_action/2` when appropriate.

          To silence this warning for all actions, set `config :ash, :warn_on_actions_in_change?, false`.
          To silence it for this action, set `warn_on_actions_in_change?: false` in the changeset context before this change runs.
          """)
        end

      _ ->
        :ok
    end
  end

  @doc false
  @spec init(module(), Keyword.t()) :: {:ok, Keyword.t()} | {:error, term()}
  def init(module, opts) do
    Ash.BehaviourHelpers.call_and_validate_return(
      module,
      :init,
      [opts],
      [{:ok, :_}, {:error, :_}],
      behaviour: __MODULE__,
      callback_name: "init/1"
    )
  end

  @doc false
  @spec atomic(module(), Ash.Changeset.t(), Keyword.t(), Ash.Resource.Change.Context.t()) ::
          {:ok, Ash.Changeset.t()}
          | {:atomic, %{optional(atom()) => Ash.Expr.t() | {:atomic, Ash.Expr.t()}}}
          | {:atomic, Ash.Changeset.t(), %{optional(atom()) => Ash.Expr.t()}}
          | {:atomic, Ash.Changeset.t(), %{optional(atom()) => Ash.Expr.t()}, list()}
          | {:atomic, %{optional(atom()) => Ash.Expr.t()}, list()}
          | {:atomic_set, %{optional(atom()) => Ash.Expr.t() | {:atomic, Ash.Expr.t()}}}
          | list(
              {:atomic, %{optional(atom()) => Ash.Expr.t() | {:atomic, Ash.Expr.t()}}}
              | {:atomic_set, %{optional(atom()) => Ash.Expr.t() | {:atomic, Ash.Expr.t()}}}
            )
          | {:not_atomic, String.t()}
          | :ok
          | {:error, term()}
  def atomic(module, changeset, opts, context) do
    Ash.Temporal.assert_temporal_safe!(:change, module, opts, changeset)

    result = apply(module, :atomic, [changeset, opts, context])

    if valid_atomic_result?(result) do
      result
    else
      raise Ash.Error.Framework.InvalidReturnType,
        message: """
        Invalid value returned from #{inspect(module)}.atomic/3.

        The callback #{inspect(__MODULE__)}.atomic/3 expects one of: :ok, {:ok, Ash.Changeset.t()},
        {:atomic, map}, {:atomic_set, map}, {:not_atomic, String.t()}, {:error, term()}, or a list of atomic/atomic_set tuples.
        """
    end
  end

  @dialyzer {:nowarn_function, valid_atomic_result?: 1}
  defp valid_atomic_result?(:ok), do: true
  defp valid_atomic_result?({:ok, %Ash.Changeset{}}), do: true
  defp valid_atomic_result?({:error, _}), do: true
  defp valid_atomic_result?({:not_atomic, s}) when is_binary(s), do: true
  defp valid_atomic_result?({:atomic, map}) when is_map(map), do: true
  defp valid_atomic_result?({:atomic_set, map}) when is_map(map), do: true
  defp valid_atomic_result?({:atomic, %Ash.Changeset{}, map}) when is_map(map), do: true

  defp valid_atomic_result?({:atomic, %Ash.Changeset{}, map, list})
       when is_map(map) and is_list(list),
       do: true

  defp valid_atomic_result?({:atomic, map, list}) when is_map(map) and is_list(list), do: true

  defp valid_atomic_result?(list) when is_list(list) do
    Enum.all?(list, fn
      {:atomic, m} when is_map(m) -> true
      {:atomic_set, m} when is_map(m) -> true
      _ -> false
    end)
  end

  @doc false
  @spec batch_change(module(), [Ash.Changeset.t()], Keyword.t(), Ash.Resource.Change.Context.t()) ::
          [Ash.Changeset.t()]
  def batch_change(module, changesets, opts, context) do
    Ash.Temporal.assert_temporal_safe!(:change, module, opts, changesets)

    result = apply(module, :batch_change, [changesets, opts, context])
    result_list = Enum.to_list(result)

    if is_list(result_list) and
         Enum.all?(result_list, &is_struct(&1, Ash.Changeset)) do
      result_list
    else
      raise Ash.Error.Framework.InvalidReturnType,
        message: """
        Invalid value returned from #{inspect(module)}.batch_change/3.

        The callback #{inspect(__MODULE__)}.batch_change/3 expects one of the following return types:

          Enumerable.t(Ash.Changeset.t()) (e.g. a list of changesets)
        """
    end
  end

  @doc false
  @spec before_batch(module(), [Ash.Changeset.t()], Keyword.t(), Ash.Resource.Change.Context.t()) ::
          [Ash.Changeset.t() | Ash.Notifier.Notification.t()]
  def before_batch(module, changesets, opts, context) do
    result = apply(module, :before_batch, [changesets, opts, context])
    result_list = Enum.to_list(result)

    if is_list(result_list) and
         Enum.all?(result_list, fn
           %Ash.Changeset{} -> true
           %Ash.Notifier.Notification{} -> true
           _ -> false
         end) do
      result_list
    else
      raise Ash.Error.Framework.InvalidReturnType,
        message: """
        Invalid value returned from #{inspect(module)}.before_batch/3.

        The callback #{inspect(__MODULE__)}.before_batch/3 expects one of the following return types:

          Enumerable.t(Ash.Changeset.t() | Ash.Notifier.Notification.t()) (e.g. a list of changesets and/or notifications)
        """
    end
  end

  @doc false
  @spec after_batch(
          module(),
          [{Ash.Changeset.t(), Ash.Resource.Record.t()}],
          Keyword.t(),
          Ash.Resource.Change.Context.t()
        ) ::
          :ok
          | [
              {:ok, Ash.Resource.Record.t()}
              | {:error, Ash.Error.t()}
              | Ash.Notifier.Notification.t()
            ]
  def after_batch(module, changesets_and_results, opts, context) do
    result = apply(module, :after_batch, [changesets_and_results, opts, context])

    if result == :ok do
      :ok
    else
      result_list = Enum.to_list(result)

      if is_list(result_list) and
           Enum.all?(result_list, fn
             {:ok, _} -> true
             {:error, _} -> true
             %Ash.Notifier.Notification{} -> true
             _ -> false
           end) do
        result_list
      else
        raise Ash.Error.Framework.InvalidReturnType,
          message: """
          Invalid value returned from #{inspect(module)}.after_batch/3.

          The callback #{inspect(__MODULE__)}.after_batch/3 expects one of the following return types:

            :ok
            Enumerable.t({:ok, Ash.Resource.Record.t()} | {:error, Ash.Error.t()} | Ash.Notifier.Notification.t())
          """
      end
    end
  end

  @doc false
  @spec batch_callbacks?(
          module(),
          any(),
          Keyword.t(),
          map()
        ) :: boolean()
  def batch_callbacks?(module, changesets_or_query, opts, context) do
    Ash.BehaviourHelpers.call_and_validate_return(
      module,
      :batch_callbacks?,
      [changesets_or_query, opts, context],
      [true, false],
      behaviour: __MODULE__,
      callback_name: "batch_callbacks?/3"
    )
  end

  defmodule Context do
    @moduledoc """
    The context for a change.

    This is passed into various callbacks for `Ash.Resource.Change`.
    """
    defstruct [:actor, :tenant, :authorize?, :tracer, bulk?: false, source_context: %{}]

    @typedoc """
    Action information passed to change callbacks. `:source_context` is the
    context of the subject the change is running on. Pass `scope: context` to
    a nested action to carry over the actor, tenant, and shared context.
    """
    @type t :: %__MODULE__{
            actor: Ash.Resource.Record.t() | nil,
            tenant: term(),
            source_context: map(),
            authorize?: boolean() | nil,
            tracer: Ash.Tracer.t() | [Ash.Tracer.t()] | nil,
            bulk?: boolean
          }
  end

  @type context :: Context.t()

  @doc """
  Validates and normalizes the options in a resource's change declaration.

  Return `{:ok, opts}` to pass those options to the change callbacks or
  `{:error, error}` to reject the configuration. The default accepts the
  supplied options unchanged.
  """
  @callback init(opts :: Keyword.t()) :: {:ok, Keyword.t()} | {:error, term}
  @doc """
  Returns the changeset to use for the action.

  Use `Ash.Changeset` functions to change attributes, manage relationships,
  or register hooks. `opts` are the change's configured options and `context`
  contains action information such as the actor and tenant.

      @impl true
      def change(changeset, _opts, _context) do
        Ash.Changeset.change_attribute(changeset, :status, :published)
      end

  See `c:atomic/3` for changes that must also work in an atomic update.
  """
  @callback change(changeset :: Ash.Changeset.t(), opts :: Keyword.t(), context :: Context.t()) ::
              Ash.Changeset.t()

  @doc """
  Replaces `change/3` for batch actions, allowing to optimize changes for bulk actions.

  You can define only `batch_change/3`, and it will be used for both single and batch actions.
  It cannot, however, be used in place of the `atomic/3` callback.
  """
  @callback batch_change(
              changesets :: [Ash.Changeset.t()],
              opts :: Keyword.t(),
              context :: Context.t()
            ) ::
              Enumerable.t(Ash.Changeset.t())

  @doc """
  Runs on each batch before it is dispatched to the data layer.
  """
  @callback before_batch(
              changesets :: [Ash.Changeset.t()],
              opts :: Keyword.t(),
              context :: Context.t()
            ) ::
              Enumerable.t(Ash.Changeset.t() | Ash.Notifier.Notification.t())

  @doc """
  Runs on each batch result after it is dispatched to the data layer.
  """
  @callback after_batch(
              changesets_and_results :: [{Ash.Changeset.t(), Ash.Resource.Record.t()}],
              opts :: Keyword.t(),
              context :: Context.t()
            ) ::
              :ok
              | Enumerable.t(
                  {:ok, Ash.Resource.Record.t()}
                  | {:error, Ash.Error.t()}
                  | Ash.Notifier.Notification.t()
                )

  @doc """
  Whether or not batch callbacks should be run (if they are defined). Defaults to `true`.
  """
  @callback batch_callbacks?(
              changesets_or_query :: [Ash.Changeset.t()] | Ash.Query.t(),
              opts :: Keyword.t(),
              context :: Context.t()
            ) ::
              boolean

  @doc """
  The atomic version of a change. This is called instead of `c:change/3` when running
  atomically. Atomic changes are expressed as maps of attribute names to expressions
  that will be evaluated in the data layer.

  ## Return Values

  - `{:atomic, atomics}` - A map of attribute names to expressions for updating existing records.
    Used during the UPDATE phase (for updates or the ON CONFLICT clause of upserts).
    The expression can reference existing values using `atomic_ref(:field)`.

  - `{:atomic_set, atomics}` - A map of attribute names to expressions for creating records.
    Used during the INSERT phase of create actions. Cannot use `atomic_ref/1` since there
    is no existing row to reference. For update actions, behaves the same as `{:atomic, ...}`.

  - A list containing both `{:atomic, ...}` and `{:atomic_set, ...}` tuples when you need
    to set values for both the INSERT and UPDATE phases (useful for upserts).

  - `{:ok, changeset}` - Return a modified changeset (the change was applied in-memory).

  - `{:not_atomic, reason}` - Indicates the change cannot run atomically.

  - `:ok` - No changes needed.

  - `{:error, term}` - An error occurred.

  ## Examples

      # Simple atomic update (increment counter)
      def atomic(_changeset, _opts, _context) do
        {:atomic, %{counter: expr(counter + 1)}}
      end

      # Atomic set for creates (set timestamp)
      def atomic(_changeset, _opts, _context) do
        {:atomic_set, %{created_at: expr(now())}}
      end

      # Both insert and update values (for upserts)
      def atomic(_changeset, _opts, _context) do
        [
          {:atomic_set, %{created_at: expr(now())}},
          {:atomic, %{updated_at: expr(now())}}
        ]
      end
  """
  @callback atomic(changeset :: Ash.Changeset.t(), opts :: Keyword.t(), context :: Context.t()) ::
              {:ok, Ash.Changeset.t()}
              | {:atomic, %{optional(atom()) => Ash.Expr.t() | {:atomic, Ash.Expr.t()}}}
              | {:atomic, Ash.Changeset.t(), %{optional(atom()) => Ash.Expr.t()}}
              | {:atomic, Ash.Changeset.t(), %{optional(atom()) => Ash.Expr.t()},
                 list(
                   {:atomic, involved_fields :: list(atom) | :*, condition_expr :: Ash.Expr.t(),
                    error_expr :: Ash.Expr.t()}
                 )}
              | {:atomic, %{optional(atom()) => Ash.Expr.t()},
                 list(
                   {:atomic, involved_fields :: list(atom) | :*, condition_expr :: Ash.Expr.t(),
                    error_expr :: Ash.Expr.t()}
                 )}
              | {:atomic_set, %{optional(atom()) => Ash.Expr.t() | {:atomic, Ash.Expr.t()}}}
              | list(
                  {:atomic, %{optional(atom()) => Ash.Expr.t() | {:atomic, Ash.Expr.t()}}}
                  | {:atomic_set, %{optional(atom()) => Ash.Expr.t() | {:atomic, Ash.Expr.t()}}}
                )
              | {:not_atomic, String.t()}
              | :ok
              | {:error, term()}

  @doc """
  Reports whether the change can use `c:atomic/3`.

  `use Ash.Resource.Change` generates this from the callbacks the module defines.
  """
  @callback atomic?() :: boolean

  @doc """
  Reports whether Ash can call `c:change/3` on this module.

  `use Ash.Resource.Change` also generates a single-record implementation
  when the module implements only `c:batch_change/3` for non-atomic changes.
  """
  @callback has_change?() :: boolean

  @doc """
  Reports whether the module implements `c:batch_change/3`.

  `use Ash.Resource.Change` defines this callback automatically.
  """
  @callback has_batch_change?() :: boolean
  @doc """
  Reports whether the module implements `c:after_batch/3`.

  `use Ash.Resource.Change` defines this callback automatically.
  """
  @callback has_after_batch?() :: boolean
  @doc """
  Reports whether the module implements `c:before_batch/3`.

  `use Ash.Resource.Change` defines this callback automatically.
  """
  @callback has_before_batch?() :: boolean

  @doc """
  Whether this change is safe to run as part of an action on a temporal resource.

  Every action on a [temporal resource](/documentation/topics/advanced/temporal-resources.md)
  runs "as of" a point in time, which may be in the past or the future. A change that runs
  there must not assume the write is happening now: it must not read the wall clock (use
  `now()` in expressions, or the changeset's `as_of`), must not have side effects that
  assume the present, and must perform any reads or nested actions through Ash so that
  `as_of` is threaded to them.

  Defaults to `false`. Running a change that is not temporal safe on a temporal resource
  raises `Ash.Error.Framework.NotTemporalSafe`. Return `true` to declare the change safe,
  inspecting `opts` if it is only safe for some configurations.
  """
  @callback temporal_safe?(opts :: Keyword.t()) :: boolean

  @optional_callbacks before_batch: 3,
                      after_batch: 3,
                      batch_change: 3,
                      change: 3,
                      atomic: 3,
                      temporal_safe?: 1

  @doc """
  Sets up a module-based resource change.

  Defines overridable defaults for `c:init/1`, `c:batch_callbacks?/3`, and
  `c:temporal_safe?/1`. It imports `Ash.Expr` and requires `Ash.Query`.

  Compilation requires at least one of `c:change/3`, `c:batch_change/3`,
  or `c:atomic/3`. Declare the module with `change MyApp.Publish` or pass
  change-specific options with `change {MyApp.Publish, status: :published}`.
  The `use` macro takes no configuration options.

  See [Changes](/documentation/topics/resources/changes.md).
  """
  defmacro __using__(_) do
    quote do
      @behaviour Ash.Resource.Change
      @before_compile Ash.Resource.Change

      import Ash.Expr
      require Ash.Query

      @impl true
      def init(opts), do: {:ok, opts}

      @impl true
      def batch_callbacks?(_, _, _), do: true

      @impl true
      def temporal_safe?(_opts), do: false

      defoverridable init: 1, batch_callbacks?: 3, temporal_safe?: 1
    end
  end

  defmacro __before_compile__(_) do
    quote do
      if !Module.defines?(__MODULE__, {:change, 3}, :def) &&
           !Module.defines?(__MODULE__, {:atomic, 3}, :def) &&
           !Module.defines?(__MODULE__, {:batch_change, 3}, :def) do
        raise """
        Must define at least one of the following functions in #{inspect(__MODULE__)}:

            def change(changeset, opts, context)

            def batch_change(changesets, opts, context)

            def atomic(changeset, opts, context)

        Perhaps you have a typo or have incorrectly defined one of the above functions?
        """
      end

      if Module.defines?(__MODULE__, {:change, 3}, :def) do
        @impl true
        def has_change?, do: true
      else
        if Module.defines?(__MODULE__, {:batch_change, 3}, :def) do
          @impl true
          def change(changeset, opts, context) do
            changeset
            |> simulate_before_batch(opts, context)
            |> then(fn changeset ->
              [changeset] |> batch_change(opts, context) |> Enum.at(0)
            end)
            |> simulate_after_batch(opts, context)
          end

          if Module.defines?(__MODULE__, {:before_batch, 3}, :def) do
            defp simulate_before_batch(changeset, opts, context) do
              Ash.Changeset.before_action(changeset, fn changeset ->
                {[changeset], notifications} =
                  Enum.split_with(
                    Ash.Resource.Change.before_batch(__MODULE__, [changeset], opts, context),
                    fn
                      %Ash.Notifier.Notification{} ->
                        false

                      %Ash.Changeset{} ->
                        true

                      other ->
                        raise "Expected before_batch/3 to return a list of changesets and notifications, got: #{inspect(other)}"
                    end
                  )

                {changeset, %{notifications: notifications}}
              end)
            end
          else
            defp simulate_before_batch(changeset, _opts, _context) do
              changeset
            end
          end

          if Module.defines?(__MODULE__, {:after_batch, 3}, :def) do
            defp simulate_after_batch(changeset, opts, context) do
              Ash.Changeset.after_action(changeset, fn changeset, result ->
                Ash.Resource.Change.after_batch(__MODULE__, [{changeset, result}], opts, context)
                |> then(fn
                  :ok -> [{:ok, result}]
                  other -> other
                end)
                |> Enum.reduce({[], [], []}, fn item, {records, errors, notifications} ->
                  case item do
                    {:ok, record} -> {[record | records], errors, notifications}
                    {:error, error} -> {records, [error | errors], notifications}
                    %Ash.Notifier.Notification{} -> {records, errors, [item | notifications]}
                  end
                end)
                |> case do
                  {[record], [], notifications} ->
                    {:ok, record, notifications}

                  {other, [], _notifications} ->
                    raise "Invalid return value from `after_batch/3`. Expected exactly one record: #{inspect(other)}"

                  {_, errors, _notifications} ->
                    {:error, errors}
                end
              end)
            end
          else
            defp simulate_after_batch(changeset, _opts, _context), do: changeset
          end

          @impl true
          def has_change?, do: true
        else
          @impl true
          def has_change?, do: false
        end
      end

      if Module.defines?(__MODULE__, {:batch_change, 3}, :def) do
        @impl true
        def has_batch_change?, do: true
      else
        @impl true
        def has_batch_change?, do: false
      end

      if Module.defines?(__MODULE__, {:before_batch, 3}, :def) do
        @impl true
        def has_before_batch?, do: true
      else
        @impl true
        def has_before_batch?, do: false
      end

      if Module.defines?(__MODULE__, {:after_batch, 3}, :def) do
        @impl true
        def has_after_batch?, do: true
      else
        @impl true
        def has_after_batch?, do: false
      end

      if Module.defines?(__MODULE__, {:atomic, 3}, :def) do
        if !Module.defines?(__MODULE__, {:atomic?, 0}, :def) do
          @impl true
          def atomic?, do: true
        end
      else
        if !Module.defines?(__MODULE__, {:atomic?, 0}, :def) do
          @impl true
          def atomic?, do: false
        end

        @impl true
        def atomic(_changeset, _opts, _context) do
          {:not_atomic, "#{inspect(__MODULE__)} does not implement `atomic/3`"}
        end
      end
    end
  end
end
