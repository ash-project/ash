# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Resource.Actions.Update do
  @moduledoc "Represents a update action on a resource."

  defstruct [
    :name,
    :primary?,
    :description,
    :error_handler,
    :multitenancy,
    accept: nil,
    require_attributes: [],
    allow_nil_input: [],
    skip_unknown_inputs: [],
    manual: nil,
    manual?: false,
    require_atomic?: Application.compile_env(:ash, :require_atomic_by_default?, true),
    atomic_upgrade?: true,
    atomic_upgrade_with: nil,
    action_select: nil,
    notifiers: [],
    atomics: [],
    delay_global_validations?: false,
    skip_global_validations?: false,
    arguments: [],
    changes: [],
    emits: [],
    reject: [],
    metadata: [],
    transaction?: true,
    public?: true,
    touches_resources: [],
    minimum_bulk_strategy: nil,
    type: :update,
    __spark_metadata__: nil
  ]

  @typedoc """
  The definition of an update action. It describes accepted attributes,
  arguments, changes, and whether the action requires atomic execution.

  See [Update actions](/documentation/topics/actions/update-actions.md).
  """
  @type t :: %__MODULE__{
          type: :update,
          name: atom,
          manual: module | nil,
          multitenancy: atom,
          skip_unknown_inputs: list(atom | String.t()),
          atomic_upgrade?: boolean(),
          action_select: list(atom) | nil,
          atomic_upgrade_with: atom() | nil,
          notifiers: list(module),
          accept: nil | list(atom),
          require_attributes: list(atom),
          allow_nil_input: list(atom),
          require_atomic?: boolean,
          arguments: list(Ash.Resource.Actions.Argument.t()),
          delay_global_validations?: boolean,
          skip_global_validations?: boolean,
          primary?: boolean,
          public?: boolean,
          touches_resources: list(atom),
          description: String.t() | nil,
          __spark_metadata__: Spark.Dsl.Entity.spark_meta()
        }

  import Ash.Resource.Actions.SharedOptions

  @global_opts shared_options()
  @create_update_opts create_update_opts()

  @opt_schema [
                manual: [
                  type:
                    {:spark_function_behaviour, Ash.Resource.ManualUpdate,
                     {Ash.Resource.ManualUpdate.Function, 2}},
                  doc: """
                  Override the update behavior. Accepts a module or module and opts, or a function that takes the changeset and context. See the [manual actions guide](/documentation/topics/manual-actions.md) for more.
                  """
                ],
                require_atomic?: [
                  type: :boolean,
                  doc: """
                  Require that the update be atomic. This means that all changes and validations implement the `atomic` callback. See the guide on atomic updates for more.
                  """,
                  default: Application.compile_env(:ash, :require_atomic_by_default?, true)
                ],
                atomic_upgrade?: [
                  type: :boolean,
                  doc: """
                  If set to `true`, atomic upgrades will be performed. Ignored if `required_atomic?` is `true`. See the update actions guide for more.
                  """,
                  default: false
                ],
                atomic_upgrade_with: [
                  type: {:or, [:atom, nil]},
                  doc: """
                  Configure the read action used when performing atomic upgrades. Defaults to the primary read action.
                  """
                ],
                multitenancy: [
                  type: {:in, [:enforce, :allow_global, :bypass, :bypass_all]},
                  default: :enforce,
                  doc: """
                  This setting defines how this action handles multitenancy. `:enforce` requires a tenant to be set (the default behavior), `:allow_global` allows using this action both with and without a tenant, `:bypass` completely ignores the tenant even if it's set, `:bypass_all` like `:bypass` but also bypasses the tenancy requirement for the nested resources.
                  """
                ],
                minimum_bulk_strategy: [
                  type: {:or, [{:in, [:atomic, :atomic_batches, :stream]}, nil]},
                  doc: "The minimum strategy allowed for bulk updates.",
                  default: nil
                ]
              ]
              |> Spark.Options.merge(
                @global_opts,
                "Action Options"
              )
              |> Spark.Options.merge(
                @create_update_opts,
                "Create/Update Options"
              )

  @doc false
  def opt_schema, do: @opt_schema

  def transform(%{manual: manual} = action) when not is_nil(manual) do
    {:ok, %{action | require_atomic?: false}}
  end

  def transform(action), do: {:ok, action}
end
