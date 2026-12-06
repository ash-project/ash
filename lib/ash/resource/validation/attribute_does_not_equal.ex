# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Resource.Validation.AttributeDoesNotEqual do
  @moduledoc false

  use Ash.Resource.Validation

  @impl true
  def temporal_safe?(_opts), do: true

  import Ash.Gettext

  alias Ash.Error.Changes.InvalidAttribute
  import Ash.Expr

  @opt_schema [
    attribute: [
      type: :atom,
      required: true,
      doc: "The attribute to check"
    ],
    value: [
      type: :any,
      required: true,
      doc: "The value the attribute must not equal"
    ]
  ]

  opt_schema = @opt_schema

  defmodule Opts do
    @moduledoc false
    use Spark.Options.Validator, schema: opt_schema
  end

  @impl true
  def init(opts) do
    case Opts.validate(opts) do
      {:ok, opts} ->
        {:ok, Opts.to_options(opts)}

      {:error, error} ->
        {:error, Exception.message(error)}
    end
  end

  @impl true
  def validate(changeset, opts, _context) do
    value = Ash.Changeset.get_attribute(changeset, opts[:attribute])

    if Comp.equal?(value, opts[:value]) do
      {:error,
       [
         field: opts[:attribute],
         value: Ash.Resource.Validation.maybe_redact(changeset, opts[:attribute], value)
       ]
       |> with_description(opts)
       |> InvalidAttribute.exception()}
    else
      :ok
    end
  end

  @impl true
  def atomic(changeset, opts, context) do
    error_value =
      if Ash.Resource.Validation.should_redact?(changeset, opts[:attribute]) do
        Ash.Helpers.redact(nil)
      else
        atomic_ref(opts[:attribute])
      end

    condition =
      if is_nil(opts[:value]) do
        expr(is_nil(^atomic_ref(opts[:attribute])))
      else
        expr(
          not is_nil(^atomic_ref(opts[:attribute])) and
            ^atomic_ref(opts[:attribute]) == ^opts[:value]
        )
      end

    {:atomic, [opts[:attribute]], condition,
     expr(
       error(^InvalidAttribute, %{
         field: ^opts[:attribute],
         value: ^error_value,
         message: ^(context.message || error_message("must not equal %{value}")),
         vars: %{field: ^opts[:attribute], value: ^opts[:value]}
       })
     )}
  end

  @impl true
  def describe(opts) do
    [
      message: error_message("must not equal %{value}"),
      vars: [field: opts[:attribute], value: opts[:value]]
    ]
  end
end
