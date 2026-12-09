# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Resource.Verifiers.ValidateEncryptedAttributes do
  @moduledoc """
  Shows a warning when attributes of the types `Ash.Type.Encrypted` and
  `Ash.Type.HMAC` do not use the options that keep their values safe.
  """
  use Spark.Dsl.Verifier

  @impl true
  def verify(dsl) do
    module = Spark.Dsl.Verifier.get_persisted(dsl, :module)

    dsl
    |> Ash.Resource.Info.attributes()
    |> Enum.flat_map(fn attribute ->
      {type, constraints} = base_type(attribute.type, attribute.constraints)

      attribute
      |> problems(type, constraints)
      |> Enum.map(&"#{inspect(module)}.#{attribute.name}: #{&1}")
    end)
    |> case do
      [] -> :ok
      warnings -> {:warn, warnings}
    end
  end

  defp problems(attribute, Ash.Type.Encrypted, constraints) do
    [
      !attribute.sensitive? &&
        "set `sensitive? true`, so the decrypted value does not show up in logs and error reports.",
      attribute.filterable? != false &&
        "set `filterable? false`. The data layer cannot compare encrypted values.",
      attribute.sortable? &&
        "set `sortable? false`. The data layer cannot sort encrypted values.",
      attribute.public? && Keyword.get(constraints, :decrypt?, true) == false &&
        "do not make the attribute public. With `decrypt?: false`, it holds the ciphertext, and an API could expose it."
    ]
    |> Enum.filter(& &1)
  end

  defp problems(attribute, Ash.Type.HMAC, _constraints) do
    if attribute.sensitive? do
      []
    else
      ["set `sensitive? true`. The attribute holds the original value until the record is saved."]
    end
  end

  defp problems(_attribute, _type, _constraints), do: []

  defp base_type({:array, type}, constraints),
    do: base_type(type, Keyword.get(constraints, :items, []))

  defp base_type(type, constraints) do
    type = Ash.Type.get_type(type)

    if Ash.Type.NewType.new_type?(type) do
      base_type(
        Ash.Type.NewType.subtype_of(type),
        Ash.Type.NewType.constraints(type, constraints)
      )
    else
      {type, constraints}
    end
  end
end
