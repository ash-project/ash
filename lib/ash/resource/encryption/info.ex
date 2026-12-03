# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Resource.Encryption.Info do
  @moduledoc "Introspection helpers for `Ash.Resource.Encryption`."

  @doc "The encrypted attributes configured for a resource."
  @spec attributes(Spark.Dsl.t() | Ash.Resource.t()) :: [Ash.Resource.Encryption.Attribute.t()]
  def attributes(resource) do
    Spark.Dsl.Extension.get_entities(resource, [:encryption])
  end

  @doc "The `on_decrypt` callback for all encrypted attributes of a resource."
  @spec on_decrypt(Spark.Dsl.t() | Ash.Resource.t()) :: {module(), Keyword.t()} | nil
  def on_decrypt(resource) do
    Spark.Dsl.Extension.get_opt(resource, [:encryption], :on_decrypt, nil)
  end
end
