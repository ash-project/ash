# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Resource.Validation.Required do
  @moduledoc false
  use Ash.Resource.Validation

  @impl true
  def temporal_safe?(_opts), do: true

  import Ash.Gettext

  alias Ash.Error.Changes.InvalidAttribute
  import Ash.Expr

  @opt_schema [
    attributes: [
      type: {:wrap_list, :atom},
      required: true,
      hide: true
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
  def supports(_opts), do: [Ash.Changeset, Ash.Query, Ash.ActionInput]

  @impl true
  def validate(subject, opts, _context) do
    opts[:attributes]
    |> Enum.reject(&present?(subject, &1))
    |> case do
      [] ->
        :ok

      missing ->
        {:error,
         Enum.map(missing, fn attribute ->
           [
             field: attribute,
             value: Ash.Subject.get_attribute(subject, attribute),
             required?: true
           ]
           |> with_description(opts)
           |> InvalidAttribute.exception()
         end)}
    end
  end

  @impl true
  def atomic(_changeset, [attributes: []], _context), do: :ok

  def atomic(changeset, opts, context) do
    message = context.message || error_message("is required")

    Enum.map(opts[:attributes], fn attribute ->
      value =
        if Enum.any?(changeset.action.arguments, &(&1.name == attribute)) do
          Ash.Changeset.get_argument(changeset, attribute)
        else
          expr(^atomic_ref(attribute))
        end

      {:atomic, [attribute], expr(is_nil(^value)),
       expr(
         error(^InvalidAttribute, %{
           field: ^attribute,
           value: ^value,
           message: ^message,
           required?: true
         })
       )}
    end)
  end

  @impl true
  def describe(opts) do
    [vars: opts, message: error_message("is required")]
  end

  defp present?(%Ash.Changeset{} = changeset, attribute) do
    Ash.Changeset.present?(changeset, attribute)
  end

  defp present?(subject, attribute) do
    case Ash.Subject.get_argument(subject, attribute) do
      nil -> false
      _value -> true
    end
  end
end
