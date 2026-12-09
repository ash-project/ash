# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Notifier.PubSub.Verifiers.VerifyInNotifiers do
  @moduledoc "Warns when `Ash.Notifier.PubSub` is in a resource's extensions but not in its notifiers"
  use Spark.Dsl.Verifier

  def verify(dsl) do
    module = Spark.Dsl.Verifier.get_persisted(dsl, :module)

    if !Ash.Resource.Info.resource?(module) || registered?(dsl) do
      :ok
    else
      {:warn,
       {"""
        Ash.Notifier.PubSub was found in extensions, but not in `notifiers` for #{inspect(module)}.
        Please add it to the `notifiers` list, *not* the `extensions` list,
        otherwise no notifications would be published.

        For example:

        use Ash.Resource,
          notifiers: [Ash.Notifier.PubSub]

        If you only want some actions to publish, add it to those actions' `notifiers` option.
        If you send notifications to it yourself with `for: Ash.Notifier.PubSub`, you can ignore this warning.
        """, Spark.Dsl.Extension.get_section_anno(dsl, [:pub_sub])}}
    end
  end

  defp registered?(dsl) do
    Ash.Notifier.PubSub in Ash.Resource.Info.notifiers(dsl) ||
      dsl
      |> Ash.Resource.Info.actions()
      |> Enum.any?(&(Ash.Notifier.PubSub in List.wrap(Map.get(&1, :notifiers))))
  end
end
