# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Resource.Encryption.Decrypt do
  @moduledoc false

  alias Ash.Resource.Encryption.OnDecrypt

  @spec decrypt(term(), Ash.Query.t() | Ash.Changeset.t()) :: term()
  def decrypt(result, %Ash.Query{context: %{private: %{loading_relationship?: true}}}),
    do: result

  def decrypt({:ok, record, instructions}, query_or_changeset),
    do: {:ok, decrypt(record, query_or_changeset), instructions}

  def decrypt({:ok, record}, query_or_changeset),
    do: {:ok, decrypt(record, query_or_changeset)}

  def decrypt({:error, error}, _query_or_changeset), do: {:error, error}

  def decrypt(%struct{results: results} = page, query_or_changeset)
      when struct in [Ash.Page.Keyset, Ash.Page.Offset],
      do: %{page | results: decrypt(results, query_or_changeset)}

  def decrypt(records, query_or_changeset) when is_list(records) do
    decrypt_records(records, query_or_changeset.resource, fn -> context(query_or_changeset) end)
  end

  def decrypt(record, query_or_changeset) do
    [record] |> decrypt(query_or_changeset) |> hd()
  end

  @spec decrypt_fields(list(), Ash.Query.t(), [atom()]) :: list()
  def decrypt_fields(records, query, fields),
    do: decrypt_records(records, query.resource, fields, fn -> context(query) end)

  defp decrypt_records(records, resource, fields \\ :all, context) do
    resource
    |> Spark.Dsl.Extension.get_persisted(:ash_encryption_attributes, [])
    |> Enum.filter(fn {name, _} -> fields == :all or name in fields end)
    |> case do
      [] ->
        records

      attributes ->
        context = context.()
        Enum.reduce(attributes, records, &decrypt_attribute(&2, &1, context))
    end
  end

  @doc false
  def invalid_stored_value(encrypted) do
    Ash.Error.Unknown.InvalidStoredValue.exception(
      type: Ash.Type.Encrypted,
      value: encrypted,
      constraints: encrypted.constraints,
      error: "could not be decrypted"
    )
  end

  defp decrypt_attribute(records, {name, on_decrypt}, context) do
    case Enum.filter(records, &encrypted?(&1, name)) do
      [] ->
        records

      encrypted ->
        replace =
          case on_decrypt(on_decrypt, encrypted, name, context) do
            :ok -> &decrypt!/1
            :forbidden -> fn _ -> %Ash.ForbiddenField{field: name, type: :attribute} end
          end

        Enum.map(records, fn record ->
          if encrypted?(record, name) do
            Map.update!(record, name, replace)
          else
            record
          end
        end)
    end
  end

  defp encrypted?(%{} = record, name), do: match?(%Ash.Encrypted{}, Map.get(record, name))
  defp encrypted?(_record, _name), do: false

  defp on_decrypt(nil, _records, _name, _context), do: :ok

  defp on_decrypt({module, opts}, records, name, context) do
    case module.on_decrypt(records, name, opts, context) do
      result when result in [:ok, :forbidden] ->
        result

      other ->
        raise ArgumentError,
              "expected #{inspect(module)}.on_decrypt/4 to return :ok or :forbidden, got: #{inspect(other)}"
    end
  end

  defp decrypt!(encrypted) do
    case Ash.Encrypted.decrypt(encrypted) do
      {:ok, value} -> value
      :error -> raise invalid_stored_value(encrypted)
    end
  end

  defp context(%{context: context, tenant: tenant}) do
    private = context[:private] || %{}

    %OnDecrypt.Context{
      actor: private[:actor],
      tenant: tenant,
      authorize?: private[:authorize?],
      tracer: private[:tracer],
      source_context: context
    }
  end
end
