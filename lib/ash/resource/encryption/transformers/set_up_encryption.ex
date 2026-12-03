# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Resource.Encryption.Transformers.SetUpEncryption do
  @moduledoc false
  use Spark.Dsl.Transformer

  alias Ash.Resource.Encryption.Info
  alias Spark.Dsl.Transformer

  @impl true
  def transform(dsl) do
    module = Transformer.get_persisted(dsl, :module)
    on_decrypt = Info.on_decrypt(dsl)

    dsl
    |> Info.attributes()
    |> Enum.reduce_while({:ok, dsl}, fn encrypted, {:ok, dsl} ->
      case set_up(dsl, module, encrypted) do
        {:ok, dsl} -> {:cont, {:ok, dsl}}
        {:error, error} -> {:halt, {:error, error}}
      end
    end)
    |> case do
      {:ok, dsl} ->
        {:ok,
         Transformer.persist(
           dsl,
           :ash_encryption_attributes,
           dsl
           |> Info.attributes()
           |> Enum.map(&{&1.name, &1.on_decrypt || on_decrypt})
         )}

      {:error, error} ->
        {:error, error}
    end
  end

  defp set_up(dsl, module, encrypted) do
    attribute = Ash.Resource.Info.attribute(dsl, encrypted.name)

    cond do
      is_nil(attribute) ->
        {:error, dsl_error(module, encrypted, "No attribute called #{inspect(encrypted.name)}")}

      not Ash.Resource.Encryption.encrypted_type?(attribute.type) ->
        {:error,
         dsl_error(
           module,
           encrypted,
           "Attribute #{inspect(encrypted.name)} must be of type Ash.Type.Encrypted or a subtype"
         )}

      true ->
        {:ok,
         Transformer.replace_entity(
           dsl,
           [:attributes],
           %{attribute | constraints: Keyword.put(attribute.constraints, :decrypt?, false)},
           &(&1.name == attribute.name)
         )}
    end
  end

  defp dsl_error(module, encrypted, message) do
    Spark.Error.DslError.exception(
      module: module,
      path: [:encryption, :attribute, encrypted.name],
      message: message,
      location: Spark.Dsl.Entity.anno(encrypted)
    )
  end
end
