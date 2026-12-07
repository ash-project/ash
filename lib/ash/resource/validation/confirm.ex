# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Resource.Validation.Confirm do
  @moduledoc false
  use Ash.Resource.Validation

  @impl true
  def temporal_safe?(_opts), do: true

  import Ash.Gettext
  alias Ash.Changeset
  alias Ash.Error.Changes.InvalidAttribute
  require Ash.Expr

  @impl true
  def init(opts) do
    case opts[:field] do
      nil ->
        {:error, "Field is required"}

      field when is_atom(field) ->
        case opts[:confirmation] do
          nil ->
            {:error, "Confirmation is required"}

          confirmation when is_atom(confirmation) ->
            {:ok, [confirmation: confirmation, field: field]}

          confirmation ->
            {:error, "Expected an atom for confirmation, got: #{inspect(confirmation)}"}
        end

      field ->
        {:error, "Expected an atom for field, got: #{inspect(field)}"}
    end
  end

  @impl true
  def supports(_opts), do: [Ash.Changeset, Ash.Query, Ash.ActionInput]

  @impl true
  def validate(subject, opts, _context) do
    confirmation_value =
      Ash.Subject.get_argument_or_attribute(subject, opts[:confirmation])

    value =
      Ash.Subject.get_argument_or_attribute(subject, opts[:field])

    if Comp.equal?(confirmation_value, value) do
      :ok
    else
      error_value =
        if Ash.Resource.Validation.should_redact?(subject, opts[:confirmation]) ||
             Ash.Resource.Validation.should_redact?(subject, opts[:field]) do
          Ash.Helpers.redact(confirmation_value)
        else
          confirmation_value
        end

      {:error,
       [field: opts[:confirmation], value: error_value]
       |> with_description(opts)
       |> InvalidAttribute.exception()}
    end
  end

  @impl true
  def atomic(changeset, opts, context) do
    confirmation =
      case Changeset.fetch_argument_or_change(changeset, opts[:confirmation]) do
        {:ok, value} ->
          value

        :error ->
          Changeset.atomic_ref(changeset, opts[:confirmation])
      end

    value =
      case Changeset.fetch_argument_or_change(changeset, opts[:field]) do
        {:ok, value} ->
          value

        :error ->
          Changeset.atomic_ref(changeset, opts[:field])
      end

    error_value =
      if Ash.Resource.Validation.should_redact?(changeset, opts[:confirmation]) ||
           Ash.Resource.Validation.should_redact?(changeset, opts[:field]) do
        Ash.Helpers.redact(nil)
      else
        confirmation
      end

    {:atomic, [opts[:confirmation], opts[:field]], mismatch(confirmation, value),
     Ash.Expr.expr(
       error(^InvalidAttribute, %{
         field: ^opts[:confirmation],
         value: ^error_value,
         message: ^(context.message || error_message("confirmation did not match value"))
       })
     )}
  end

  defp mismatch(nil, nil), do: false
  defp mismatch(nil, other), do: Ash.Expr.expr(not is_nil(^other))
  defp mismatch(other, nil), do: Ash.Expr.expr(not is_nil(^other))

  defp mismatch(left, right) do
    Ash.Expr.expr(is_nil(^left) != is_nil(^right) or (not is_nil(^left) and ^left != ^right))
  end

  @impl true
  def describe(_opts) do
    [
      message: error_message("confirmation did not match value"),
      vars: []
    ]
  end
end
