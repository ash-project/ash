# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Resource.Verifiers.VerifyIdentityFields do
  @moduledoc """
  Raises an error on potentially incompatible identity and primary key attributes.
  """
  use Spark.Dsl.Verifier

  def verify(dsl) do
    identities = Ash.Resource.Info.identities(dsl)

    for identity <- identities do
      for key <- identity.keys do
        attribute = Ash.Resource.Info.attribute(dsl, key)

        if !(attribute || Ash.Resource.Info.calculation(dsl, key)) do
          raise Spark.Error.DslError,
            module: Spark.Dsl.Verifier.get_persisted(dsl, :module),
            message: "All identity keys must be attributes or calculations. Got: #{inspect(key)}",
            path: [:identities, identity.name]
        end

        if attribute &&
             Ash.Type.storage_stability(attribute.type, attribute.constraints) != :stable do
          raise Spark.Error.DslError,
            module: Spark.Dsl.Verifier.get_persisted(dsl, :module),
            message:
              "Identity keys must have stable storage, but #{inspect(key)} does not. " <>
                "Use a key with stable storage instead, for example an HMAC of the value.",
            path: [:identities, identity.name]
        end
      end
    end

    for key <- Ash.Resource.Info.primary_key(dsl) do
      attribute = Ash.Resource.Info.attribute(dsl, key)

      if Ash.Type.storage_stability(attribute.type, attribute.constraints) != :stable do
        raise Spark.Error.DslError,
          module: Spark.Dsl.Verifier.get_persisted(dsl, :module),
          message:
            "Primary keys must have stable storage, but #{inspect(key)} does not. " <>
              "Use a key with stable storage instead.",
          path: [:attributes, key]
      end
    end

    :ok
  end
end
