# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defimpl Reactor.Dsl.Build, for: Ash.Reactor.Dsl.Get do
  alias Ash.Reactor.GetStep
  alias Reactor.{Argument, Builder, Step.ReturnAllArguments}
  import Ash.Reactor.BuilderUtils

  @doc false
  @impl true
  def build(get, reactor) do
    by_step_name = {:__by__, get.name}

    by_arguments =
      Enum.map(get.by, fn {name, source} -> %Argument{name: name, source: source} end)

    with {:ok, reactor, arguments} <- build_input_arguments(reactor, get),
         {:ok, reactor} <-
           Builder.add_step(reactor, by_step_name, ReturnAllArguments, by_arguments,
             ref: :step_name
           ) do
      arguments =
        arguments
        |> Enum.concat(by: {:result, by_step_name})
        |> maybe_append(get.actor)
        |> maybe_append(get.tenant)
        |> maybe_append(get.load)
        |> maybe_append(get.context)
        |> Enum.concat(get.wait_for)

      action_options =
        get
        |> Map.take([:action, :authorize?, :domain, :fail_on_not_found?, :resource])
        |> Enum.to_list()

      step_options =
        get
        |> Map.take([:async?, :guards])
        |> Map.put(:ref, :step_name)
        |> Enum.to_list()

      Builder.add_step(
        reactor,
        get.name,
        {GetStep, action_options},
        arguments,
        step_options
      )
    end
  end

  @doc false
  @impl true
  def verify(_get, _dsl_state), do: :ok
end
