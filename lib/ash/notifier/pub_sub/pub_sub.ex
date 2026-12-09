# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Notifier.PubSub do
  require Logger

  @publish %Spark.Dsl.Entity{
    name: :publish,
    target: Ash.Notifier.PubSub.Publication,
    no_depend_modules: [:dispatcher],
    transform: {Ash.Notifier.PubSub.Publication, :transform, []},
    describe: "Configure a given action to publish its results over a given topic.",
    examples: [
      "publish :create, \"created\"",
      "publish \"my_event\", :create, \"created\"",
      """
      publish :assign, "assigned"
      """
    ],
    schema: Ash.Notifier.PubSub.Publication.schema(),
    args: [{:optional, :event}, :action, :topic]
  }

  @publish_all %Spark.Dsl.Entity{
    name: :publish_all,
    target: Ash.Notifier.PubSub.Publication,
    no_depend_modules: [:dispatcher],
    transform: {Ash.Notifier.PubSub.Publication, :transform, []},
    describe: """
    Works the same as `publish`, except that it takes a type and publishes all actions of that type.
    """,
    examples: [
      "publish_all :create, \"created\"",
      "publish_all \"my_creates\", :create, \"created\""
    ],
    schema: Ash.Notifier.PubSub.Publication.publish_all_schema(),
    args: [{:optional, :event}, :type, :topic]
  }

  @pub_sub %Spark.Dsl.Section{
    name: :pub_sub,
    describe: """
    A section for configuring how resource actions are published over pubsub
    """,
    examples: [
      """
      pub_sub do
        module MyEndpoint
        prefix "post"

        publish :destroy, ["destroyed", :id]
        publish :update, ["updated", :name], event: "name_change"
        publish_all :create, "created"
      end
      """
    ],
    entities: [
      @publish,
      @publish_all
    ],
    no_depend_modules: [:module],
    schema: [
      module: [
        type: :atom,
        doc: "The module to call `broadcast/3` on e.g module.broadcast(topic, event, message).",
        required: true
      ],
      prefix: [
        type: :string,
        doc:
          "A prefix for all pubsub messages, e.g `users`. A message with `created` would be published as `users:created`"
      ],
      delimiter: [
        type: :string,
        doc: "A delimiter for building topics. Default is a colon (:)"
      ],
      filter: [
        type: {:fun, 1},
        doc:
          "A filter for notifications. Receives a notification, and ignores it if the function returns a falsy value. Both this and filters on specific publications must return a truthy value for a notification to be emitted."
      ],
      transform: [
        type: {:fun, 1},
        doc:
          "A transformer for notifications. Specific transformers on each publication *override* this option"
      ],
      broadcast_type: [
        type: {:one_of, [:notification, :phoenix_broadcast, :broadcast]},
        default: :notification,
        doc: """
        What shape the event payloads will be in. See
        """
      ],
      name: [
        type: :atom,
        doc: "A named pub sub to pass as the first argument to broadcast."
      ]
    ]
  }

  @sections [@pub_sub]

  @moduledoc """
  A builtin notifier to help you publish events over any kind of pub-sub tooling.

  This is plug and play with `Phoenix.PubSub`, but could be used with any pubsub system.

  You configure a module that defines a `broadcast/3` function, and then add some "publications"
  which configure under what conditions an event should be sent and what the topic should be.

  ## Example

  ```elixir
  defmodule MyApp.User do
    use Ash.Resource,
      # ...
      notifiers: [Ash.Notifier.PubSub]

    # ...

    pub_sub do
      module MyAppWeb.Endpoint

      prefix "user"
      publish :update, ["updated", :_pkey]
    end
  end
  ```

  ## Debugging PubSub

  It can be quite frustrating when setting up pub_sub when everything appears to be set up properly, but
  you aren't receiving events. This usually means some kind of mismatch between the event names produced
  by the resource/config of your publications, and you can use the following flag to display debug
  information about all pub sub events.

  ```elixir
  config :ash, :pub_sub, debug?: true
  ```

  ## Topic Templates

  Often you want to include some piece of data in the thing being changed, like the `:id` attribute. This
  is done by providing a list as the topic, and using atoms which will be replaced by their corresponding
  values. They will ultimately be joined with `:`.

  For example:

  ```elixir
  prefix "user"

  publish :create, ["created", :user_id]
  ```

  This might publish a message to "user:created:1" for example.

  For updates, if the field in the template is being changed, a message is sent
  to *both* values. So if you change `user 1` to `user 2`, the same message would
  be published to `user:updated:1` and `user:updated:2`. If there are multiple
  attributes in the template, and they are all being changed, a message is sent for
  every combination of substitutions.

  ## Important

  If the previous value was `nil` or the field was not selected on the data passed into the action, then a
  notification is not sent for the previous value.

  If the new value is `nil` then a notification is not sent for the new value.

  ## Template parts

  Templates may contain lists, in which case all combinations of values in the list will be used. Add
  `nil` to the list if you want to produce a pattern where that entry is omitted.

  The atom `:_tenant` may be used. If the changeset has a tenant set on it, that
  value will be used, otherwise that combination of values is ignored.

  The atom `:_pkey` may be used. It will be a stringified, concatenation of the primary key fields,
  or just the primary key if there is only one primary key field.

  The atom `nil` may be used. It only makes sense to use it in the context of a list of alternatives,
  and adds a pattern where that part is skipped.

  ```elixir
  publish :updated, [[:team_id, :_tenant], "updated", [:id, nil]]
  ```

  Would produce the following messages, given a `team_id` of 1, a `tenant` of `org_1`, and an `id` of `50`:

  ```elixir
  "1:updated:50"
  "1:updated"
  "org_1:updated:50"
  "org_1:updated"
  ```

  ## Custom Delimiters

  It's possible to change the default delimiter used when generating topics. This is useful when working with message brokers
  like RabbitMQ, which rely on a different set of delimiters for routing.


  ```elixir
  pub_sub do
    delimiter "."
  end
  ```

  ## Named Pubsub modules

  If you are using a phoenix `Endpoint` module for pubsub then this is unnecessary. If you want to use a custom pub sub started
  with something like `{Phoenix.PubSub, name: MyName}`, then you can provide `MyName` to here.

  ## Broadcast Types

  Configured with `broadcast_type`.

  - `:notification` just sends the notification
  - `:phoenix_broadcast` sends a `%Phoenix.Socket.Broadcast{}` (see above)
  - `:broadcast` sends `%{topic: (topic), event: (event), payload: (notification)}`

  ## Loading data before broadcast

  Publications support a `load` option that declares fields to load onto `notification.data`
  before the notification is broadcast. This is useful when a `transform` or `filter` function,
  or a subscriber, needs access to related data that is not present on the record returned by
  the action.

  The value is any load statement accepted by `Ash.Query.load/2`.

  ```elixir
  pub_sub do
    module MyAppWeb.Endpoint
    prefix "post"

    publish :create, "created", load: [:comment, author: [:full_name]]
    publish :update, ["updated", :id], load: [:comment, author: [:full_name]]
  end
  ```

  Different publications on the same resource can request different loads. Loads that are
  identical across publications are deduplicated and fetched only once.
  """

  use Spark.Dsl.Extension,
    sections: @sections,
    persisters: [
      Ash.Notifier.PubSub.Persisters.SetCalcReturns
    ],
    verifiers: [
      Ash.Notifier.PubSub.Verifiers.VerifyActionNames,
      Ash.Notifier.PubSub.Verifiers.VerifyCalcTransforms,
      Ash.Notifier.PubSub.Verifiers.VerifyInNotifiers
    ]

  use Ash.Notifier

  alias Ash.Notifier.PubSub.Info

  @doc false
  def notify(%Ash.Notifier.Notification{resource: resource} = notification) do
    filter = Ash.Notifier.PubSub.Info.filter(resource)

    resource
    |> Ash.Notifier.PubSub.Info.publications()
    |> Enum.filter(&matches?(&1, notification.action))
    |> Enum.with_index()
    |> Enum.each(fn {pub, index} ->
      if (is_nil(pub.filter) || pub.filter.(notification)) &&
           (is_nil(filter) || filter.(notification)) do
        enriched = enrich_for_publication(notification, pub, index)
        publish_notification(pub, enriched)
      end
    end)
  end

  @doc false
  def load(resource, action) do
    resource
    |> Ash.Notifier.PubSub.Info.publications()
    |> Enum.filter(&matches?(&1, action))
    |> Enum.with_index()
    |> Enum.flat_map(fn {publication, index} ->
      calc_loads = load_for_calc_transform(publication, resource)

      statement = publication_statement(publication, resource, action)

      statement_loads =
        case statement do
          [] ->
            []

          statement ->
            case Ash.Query.Calculation.new(
                   {:pub_sub_dependency, index},
                   Ash.Notifier.NotifierDependencies,
                   [statement: statement],
                   Ash.Type.Map,
                   []
                 ) do
              {:ok, calc} -> [calc]
              _ -> []
            end
        end

      calc_loads ++ statement_loads
    end)
  end

  # Everything a publication needs loaded onto `notification.data`: the explicit
  # `load` option plus every loadable atom referenced by the topic template, so
  # a topic key like `[:some_calculation]` resolves without also listing it
  # under `load`.
  defp publication_statement(publication, resource, action) do
    Enum.uniq(List.wrap(publication.load) ++ topic_loads(publication.topic, resource, action))
  end

  # The atoms in a topic template (it's a nested list of strings and atoms) that
  # the action's result won't already carry and so must be loaded: calculations,
  # aggregates, and attributes not selected by the action. Attributes the action
  # already selects are skipped, as are the special atoms (`:_tenant`, `:_pkey`,
  # `nil`), which are resolved from the changeset rather than loaded.
  defp topic_loads(topic, resource, action) do
    selected =
      case Map.get(action, :action_select) do
        nil -> Ash.Resource.Info.selected_by_default_attribute_names(resource)
        select -> MapSet.new(select)
      end

    topic
    |> List.wrap()
    |> List.flatten()
    |> Enum.filter(&is_atom/1)
    |> Enum.reject(&(&1 in [:_tenant, :_pkey, nil]))
    |> Enum.uniq()
    |> Enum.filter(&needs_load?(&1, resource, selected))
  end

  defp needs_load?(key, resource, selected) do
    # Attributes hit 99% of cases — check that first.
    cond do
      Ash.Resource.Info.attribute(resource, key) -> not MapSet.member?(selected, key)
      Ash.Resource.Info.calculation(resource, key) -> true
      Ash.Resource.Info.aggregate(resource, key) -> true
      true -> false
    end
  end

  defp load_for_calc_transform(%{transform: calc_name}, resource)
       when is_atom(calc_name) and not is_nil(calc_name) do
    case Ash.Resource.Info.calculation(resource, calc_name) do
      nil ->
        []

      calc ->
        case Ash.Query.Calculation.new(
               calc_name,
               elem(calc.calculation, 0),
               elem(calc.calculation, 1),
               calc.type,
               calc.constraints
             ) do
          {:ok, query_calc} -> [query_calc]
          _ -> []
        end
    end
  end

  defp load_for_calc_transform(_, _), do: []

  # Enriches a notification with the per-publication loaded data before broadcasting.
  defp enrich_for_publication(notification, pub, index) do
    case publication_statement(pub, notification.resource, notification.action) do
      [] ->
        notification

      statement ->
        extra =
          get_in(notification.data, [Access.key(:calculations, %{}), {:pub_sub_dependency, index}]) ||
            %{}

        resource = notification.resource

        enriched_data =
          Enum.reduce(extra, notification.data, fn {key, value}, data ->
            case Ash.Notifier.placement_for_key(key, statement, resource) do
              :struct -> Map.put(data, key, value)
              :calculations -> Map.update!(data, :calculations, &Map.put(&1 || %{}, key, value))
            end
          end)

        %{notification | data: enriched_data}
    end
  end

  @doc false
  def requires_original_data?(resource, action) do
    resource
    |> Ash.Notifier.PubSub.Info.publications()
    |> Enum.filter(&(&1.previous_values? && matches?(&1, action)))
    |> Enum.flat_map(fn publish ->
      publish.topic
      |> List.flatten()
      |> Enum.filter(&is_atom/1)
    end)
    |> Enum.any?(&Ash.Resource.Info.field(resource, &1))
  end

  defp publish_notification(publish, notification) do
    debug? = Application.get_env(:ash, :pub_sub)[:debug?] || false
    event = to_string(publish.event || notification.action.name)
    prefix = Ash.Notifier.PubSub.Info.prefix(notification.resource) || ""
    delimiter = Info.delimiter(notification.resource)

    topics =
      publish.topic
      |> fill_template(notification, delimiter, publish.previous_values?)
      |> Enum.map(fn topic ->
        case {prefix, topic} do
          {"", ""} -> ""
          {prefix, ""} -> prefix
          {"", topic} -> topic
          {prefix, topic} -> "#{prefix}#{delimiter}#{topic}"
        end
      end)

    if debug? do
      Logger.debug("""
      Broadcasting to topics #{inspect(topics)} via #{inspect(Ash.Notifier.PubSub.Info.module(notification.resource))}.broadcast

      Notification:

      #{inspect(notification)}
      """)
    end

    transform = publish.transform || Ash.Notifier.PubSub.Info.transform(notification.resource)

    value =
      cond do
        is_atom(transform) and not is_nil(transform) ->
          get_calculation_value(notification, transform)

        is_function(transform) ->
          transform.(notification)

        true ->
          notification
      end

    Enum.each(topics, fn topic ->
      args =
        case Ash.Notifier.PubSub.Info.name(notification.resource) do
          nil ->
            [topic, event, to_payload(topic, event, notification, value)]

          pub_sub ->
            payload = to_payload(topic, event, notification, value)

            [pub_sub, topic, payload]
        end

      args =
        case publish.dispatcher do
          nil ->
            args

          dispatcher ->
            args ++ [dispatcher]
        end

      apply(Ash.Notifier.PubSub.Info.module(notification.resource), :broadcast, args)
    end)
  end

  defp get_calculation_value(notification, calc_name) do
    Map.get(notification.data.calculations, calc_name)
  end

  def to_payload(topic, event, notification, value) do
    case Ash.Notifier.PubSub.Info.broadcast_type(notification.resource) do
      :phoenix_broadcast ->
        %{
          __struct__: Phoenix.Socket.Broadcast,
          topic: topic,
          event: event,
          payload: value
        }

      :broadcast ->
        %{
          topic: topic,
          event: event,
          payload: value
        }

      :notification ->
        value
    end
  end

  defp fill_template(topic, _notification, _delimiter, _previous_values?) when is_binary(topic),
    do: [topic]

  defp fill_template(topic, notification, delimiter, previous_values?) do
    topic
    |> all_combinations_of_values(notification, notification.action.type, previous_values?)
    |> Enum.map(&List.flatten/1)
    |> Enum.map(&Enum.join(&1, delimiter))
    |> Enum.uniq()
  end

  defp all_combinations_of_values(
         items,
         notification,
         action_type,
         _previous_values?,
         trail \\ []
       )

  defp all_combinations_of_values([], _, _, _previous_values?, trail), do: [Enum.reverse(trail)]

  defp all_combinations_of_values(
         [nil | rest],
         notification,
         action_type,
         previous_values?,
         trail
       ) do
    all_combinations_of_values(rest, notification, action_type, previous_values?, trail)
  end

  defp all_combinations_of_values(
         [item | rest],
         notification,
         action_type,
         previous_values?,
         trail
       )
       when is_binary(item) do
    all_combinations_of_values(rest, notification, action_type, previous_values?, [item | trail])
  end

  defp all_combinations_of_values(
         [:_tenant | rest],
         notification,
         action_type,
         previous_values?,
         trail
       ) do
    if notification.changeset.to_tenant do
      all_combinations_of_values(rest, notification, action_type, previous_values?, [
        notification.changeset.to_tenant | trail
      ])
    else
      []
    end
  end

  defp all_combinations_of_values([:_pkey | rest], notification, type, true, trail)
       when type in [:update, :destroy] do
    pkey = Ash.Resource.Info.primary_key(notification.changeset.resource)
    pkey_value_before_change = Enum.map_join(pkey, "-", &Map.get(notification.changeset.data, &1))
    pkey_value_after_change = Enum.map_join(pkey, "-", &Map.get(notification.data, &1))

    [pkey_value_before_change, pkey_value_after_change]
    |> Enum.uniq()
    |> Enum.flat_map(fn possible_value ->
      all_combinations_of_values(rest, notification, type, true, [
        possible_value | trail
      ])
    end)
  end

  defp all_combinations_of_values([:_pkey | rest], notification, type, _, trail)
       when type in [:update, :destroy] do
    pkey = Ash.Resource.Info.primary_key(notification.changeset.resource)
    pkey_value_after_change = Enum.map_join(pkey, "-", &Map.get(notification.data, &1))

    all_combinations_of_values(rest, notification, type, false, [pkey_value_after_change | trail])
  end

  defp all_combinations_of_values(
         [:_pkey | rest],
         notification,
         action_type,
         previous_values?,
         trail
       ) do
    pkey = Ash.Resource.Info.primary_key(notification.changeset.resource)

    all_combinations_of_values(rest, notification, action_type, previous_values?, [
      Enum.map_join(pkey, "-", &Map.get(notification.data, &1)) | trail
    ])
  end

  defp all_combinations_of_values([item | rest], notification, type, true, trail)
       when is_atom(item) and type in [:update, :destroy] do
    value_before_change = topic_value(notification.changeset.data, item)
    value_after_change = topic_value(notification.data, item)

    [value_before_change, value_after_change]
    |> Enum.filter(&publishable_value?(&1, notification))
    |> Enum.uniq()
    |> Enum.flat_map(fn possible_value ->
      all_combinations_of_values(rest, notification, type, true, [possible_value | trail])
    end)
  end

  defp all_combinations_of_values([item | rest], notification, type, _, trail)
       when is_atom(item) and type in [:update, :destroy] do
    value_after_change = topic_value(notification.data, item)

    if publishable_value?(value_after_change, notification) do
      all_combinations_of_values(rest, notification, type, false, [value_after_change | trail])
    else
      []
    end
  end

  defp all_combinations_of_values(
         [item | rest],
         notification,
         action_type,
         previous_values?,
         trail
       )
       when is_atom(item) do
    value = topic_value(notification.data, item)

    if publishable_value?(value, notification) do
      all_combinations_of_values(rest, notification, action_type, previous_values?, [
        value | trail
      ])
    else
      []
    end
  end

  defp all_combinations_of_values(
         [item | rest],
         notification,
         action_type,
         previous_values?,
         trail
       )
       when is_list(item) do
    Enum.flat_map(item, fn possible_value ->
      all_combinations_of_values(
        [possible_value | rest],
        notification,
        action_type,
        previous_values?,
        trail
      )
    end)
  end

  # Reads a topic value off the record, falling back to the loaded calculations
  # map. `enrich_for_publication/3` places named calculations under
  # `record.calculations[key]` (per `Ash.Notifier.placement_for_key/3`) rather
  # than on the struct field, so a calculation-keyed topic must look there too.
  defp topic_value(data, item) do
    case Map.get(data, item) do
      %Ash.NotLoaded{} = not_loaded ->
        case data do
          %{calculations: %{^item => value}} -> value
          _ -> not_loaded
        end

      value ->
        value
    end
  end

  defp publishable_value?(nil, _notification), do: false

  defp publishable_value?(
         %Ash.NotLoaded{field: field},
         %{topic: topic, resource: resource}
       ) do
    Logger.warning(
      "Not publishing notification `#{inspect(topic)}` for #{inspect(resource)} because `#{field}` is not loaded"
    )

    false
  end

  defp publishable_value?(%Ash.NotLoaded{field: field}, notification) do
    Logger.warning(
      "Not publishing notification for #{inspect(notification.resource)} because `#{field}` is not loaded"
    )

    false
  end

  defp publishable_value?(
         %Ash.ForbiddenField{field: field},
         %{topic: topic, resource: resource}
       ) do
    Logger.warning(
      "Not publishing notification `#{inspect(topic)}` for #{inspect(resource)} because `#{field}` is an `%Ash.ForbiddenField{}`"
    )

    false
  end

  defp publishable_value?(%Ash.ForbiddenField{field: field}, notification) do
    Logger.warning(
      "Not publishing notification for #{inspect(notification.resource)} because `#{field}` is an `%Ash.ForbiddenField{}`"
    )

    false
  end

  defp publishable_value?(_, _), do: true

  defp matches?(%{action: action}, %{name: action}), do: true

  defp matches?(%{type: type, except: except}, %{type: type, name: action}) do
    action not in except
  end

  defp matches?(_, _), do: false
end
