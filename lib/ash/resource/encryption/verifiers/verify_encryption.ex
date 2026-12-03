# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Resource.Encryption.Verifiers.VerifyEncryption do
  @moduledoc false
  use Spark.Dsl.Verifier

  alias Ash.Resource.Encryption.Info
  alias Spark.Dsl.Verifier

  @impl true
  def verify(dsl) do
    module = Verifier.get_persisted(dsl, :module)

    if Ash.Resource.Info.embedded?(dsl) and Info.attributes(dsl) != [] do
      {:error,
       Spark.Error.DslError.exception(
         module: module,
         path: [:encryption],
         message: "Embedded resources cannot use Ash.Resource.Encryption"
       )}
    else
      dsl
      |> Info.attributes()
      |> Enum.find_value(:ok, &verify_attribute(dsl, module, &1))
    end
  end

  defp verify_attribute(dsl, module, encrypted) do
    attribute = Ash.Resource.Info.attribute(dsl, encrypted.name)

    if attribute.primary_key? do
      dsl_error(module, encrypted, "Cannot encrypt primary key #{inspect(encrypted.name)}")
    end
  end

  defp dsl_error(module, encrypted, message) do
    {:error,
     Spark.Error.DslError.exception(
       module: module,
       path: [:encryption, :attribute, encrypted.name],
       message: message,
       location: Spark.Dsl.Entity.anno(encrypted)
     )}
  end
end
