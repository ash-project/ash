# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Query.Aggregate do
  @moduledoc "Represents an aggregated association value"
  defstruct [
    :name,
    :relationship_path,
    :default_value,
    :resource,
    :query,
    :field,
    :kind,
    :type,
    :constraints,
    :implementation,
    :load,
    :read_action,
    :read_action_arguments,
    :agg_name,
    :multitenancy,
    join_filters: %{},
    context: %{},
    authorize?: true,
    include_nil?: false,
    uniq?: false,
    filterable?: true,
    sortable?: true,
    sensitive?: false,
    related?: true
  ]

  @type t :: %__MODULE__{}

  @kinds [:count, :first, :sum, :list, :max, :min, :avg, :exists, :custom]
  @type kind :: unquote(Enum.reduce(@kinds, &{:|, [], [&1, &2]}))

  alias Ash.Error.Query.{NoReadAction, NoSuchRelationship}

  @doc false
  def kinds, do: @kinds

  @doc false
  def subpaths([]), do: []

  def subpaths([first | rest]) do
    [[first] | Enum.map(subpaths(rest), &[first | &1])]
  end

  @schema [
    path: [
      type: {:list, :atom},
      doc:
        "The relationship path to aggregate over. Only used when adding aggregates to a query.",
      default: []
    ],
    agg_name: [
      type: :any,
      hide: true,
      doc: "A resource calculation this calculation maps to."
    ],
    query: [
      type: :any,
      doc:
        "A base query to use for the aggregate, or a keyword list to be passed to `Ash.Query.build/2`"
    ],
    field: [
      type: {:or, [:atom, {:struct, Ash.Query.Calculation}, {:struct, Ash.Query.Aggregate}]},
      doc: "The field to use for the aggregate. Not necessary for all aggregate types."
    ],
    expr: [
      type: :any,
      doc: "An expression to aggregate, cannot be used with `field`."
    ],
    expr_type: [
      type:
        {:or,
         [Ash.OptionsHelpers.ash_type(), {:tuple, [Ash.OptionsHelpers.ash_type(), :keyword_list]}]},
      doc: "The type of the expression, required if `expr` is used."
    ],
    arguments: [
      type: :map,
      doc: "Arguments to pass to the field, if field is a calculation."
    ],
    default: [
      type: :any,
      doc: "A default value to use for the aggregate if it returns `nil`."
    ],
    filterable?: [
      type: :boolean,
      doc: "Whether or not this aggregate may be used in filters.",
      default: true
    ],
    sortable?: [
      type: :boolean,
      doc: "Whether or not this aggregate may be used in sorts.",
      default: true
    ],
    type: [
      type: :any,
      doc: "A type to use for the aggregate."
    ],
    constraints: [
      type: :any,
      doc: "Type constraints to use for the aggregate.",
      default: []
    ],
    implementation: [
      type: :any,
      doc: "The implementation for any custom aggregates."
    ],
    read_action: [
      type: :atom,
      doc:
        "The read action to use for the aggregate. Defaults to the final relationship's read action, then the primary read action."
    ],
    uniq?: [
      type: :boolean,
      default: false,
      doc:
        "Whether or not to only consider unique values. Only relevant for `count` and `list` aggregates."
    ],
    include_nil?: [
      type: :boolean,
      default: false,
      doc:
        "Whether or not to include `nil` values in the aggregate. Only relevant for `list` and `first` aggregates."
    ],
    join_filters: [
      type: {:map, {:wrap_list, :atom}, :any},
      default: %{},
      doc: """
      A map of relationship paths (an atom or list of atoms), to an expression to apply when fetching the aggregate data. See the aggregates guide for more.
      """
    ],
    sensitive?: [
      type: :boolean,
      doc: "Whether or not references to this aggregate will be considered sensitive",
      default: false
    ],
    tenant: [
      type: :any,
      doc: "The tenant to use for the aggregate, if applicable.",
      default: nil
    ],
    multitenancy: [
      type: {:in, [:bypass]},
      doc: """
      Configures multitenancy behavior for the aggregate.

      * `:bypass` - Aggregate data across all tenants, ignoring the tenant context even if it's set.
      """
    ],
    authorize?: [
      type: :boolean,
      default: true,
      doc: """
      Whether or not the aggregate query should authorize based on the target action.

      See `d:Ash.Resource.Dsl.aggregates|count` for more information.
      """
    ],
    resource: [
      type: :atom,
      doc: "For unrelated aggregates, the target resource to aggregate over"
    ],
    related?: [
      type: :boolean,
      default: true,
      doc:
        "Whether this aggregate uses a relationship path (true) or a direct resource reference (false)"
    ]
  ]

  @keys Keyword.keys(@schema)

  @doc false
  def opt_keys do
    @keys
  end

  schema = @schema

  defmodule Opts do
    @moduledoc false
    use Spark.Options.Validator, schema: schema
  end

  @doc """
  Create a new aggregate, used with `Query.aggregate` or `Ash.aggregate`, raising on errors.

  See `new/4` for more information.

  ### Options

  #{Spark.Options.docs(@schema)}
  """
  def new!(resource, name, kind, opts \\ []) do
    case new(resource, name, kind, opts) do
      {:ok, aggregate} ->
        aggregate

      {:error, error} ->
        raise Ash.Error.to_error_class(error)
    end
  end

  @doc """
  Create a new aggregate, used with `Query.aggregate` or `Ash.aggregate`

  ### Options

  #{Spark.Options.docs(@schema)}
  """
  def new(resource, name, kind, opts \\ []) do
    opts =
      Enum.reject(opts, fn
        {_key, nil} ->
          true

        _ ->
          false
      end)

    with {:ok, %Opts{} = opts} <- Opts.validate(opts) do
      agg_name = agg_name(opts)

      {target_resource, related?} =
        if opts.resource do
          {opts.resource, false}
        else
          {Ash.Resource.Info.related(resource, opts.path), true}
        end

      query =
        case opts.query || Ash.Query.new(target_resource) do
          %Ash.Query{} = query -> query
          build_opts -> build_query(target_resource, resource, build_opts)
        end

      query =
        if opts.multitenancy == :bypass do
          query
          |> Ash.Query.set_context(%{
            shared: %{private: %{multitenancy: :bypass_all}}
          })
        else
          query
        end

      Enum.reduce_while(opts.join_filters, {:ok, %{}}, fn {path, filter}, {:ok, acc} ->
        case parse_join_filter(resource, path, filter) do
          {:ok, filter} ->
            {:cont, {:ok, Map.put(acc, path, filter)}}

          {:error, error} ->
            {:halt, {:error, error}}
        end
      end)
      |> case do
        {:ok, join_filters} ->
          relationship_path = if related?, do: opts.path, else: []
          field = opts.field
          default = opts.default
          filterable? = opts.filterable?
          sortable? = opts.sortable?
          sensitive? = opts.sensitive?
          type = opts.type
          constraints = opts.constraints
          implementation = opts.implementation
          uniq? = opts.uniq?

          {read_action, read_action_arguments} =
            if :read_action in opts.__set__ do
              {opts.read_action, %{}}
            else
              if related? do
                relationship = Ash.Resource.Info.relationship(resource, opts.path)

                if relationship do
                  {relationship.read_action, Map.get(relationship, :read_action_arguments, %{})}
                else
                  {nil, %{}}
                end
              else
                {Ash.Resource.Info.primary_action!(opts.resource, :read).name, %{}}
              end
            end

          query =
            if read_action && !query.action do
              action = Ash.Resource.Info.action(target_resource, read_action)
              %{query | action: action}
            else
              query
            end

          authorize? = opts.authorize?
          include_nil? = opts.include_nil?

          if kind == :custom && !type do
            raise ArgumentError, "Must supply type when building a `custom` aggregate"
          end

          if kind == :custom && !implementation do
            raise ArgumentError, "Must supply implementation when building a `custom` aggregate"
          end

          related = target_resource

          if opts.field && opts.expr do
            raise ArgumentError, "Cannot supply both `field` and `expr` for an aggregate"
          end

          {field, attribute_type, attribute_constraints} =
            if opts.expr do
              if is_nil(opts.expr_type) do
                raise ArgumentError, "Must supply `expr_type` when using `expr`"
              else
                {expr_type, expr_constraints} =
                  case opts.expr_type do
                    {type, constraints} ->
                      {type, constraints}

                    type ->
                      {type, []}
                  end

                name =
                  if is_binary(name) or is_atom(name) do
                    to_string(name)
                  else
                    inspect(name)
                  end

                {:ok, calc} =
                  Ash.Query.Calculation.new(
                    "#{name}_expr",
                    Ash.Resource.Calculation.Expression,
                    [expr: opts.expr],
                    expr_type,
                    expr_constraints,
                    sensitive?: opts.sensitive?,
                    sortable?: opts.sortable?,
                    filterable?: opts.filterable?,
                    calc_name: nil
                  )

                {calc, expr_type, expr_constraints}
              end
            else
              if field do
                case field do
                  %{type: type, constraints: constraints} ->
                    {field, type, constraints}

                  field when is_atom(field) ->
                    case Ash.Resource.Info.field(related, field) do
                      %Ash.Resource.Aggregate{} = aggregate ->
                        {:ok, type, constraints} = aggregate_type(related, aggregate)
                        {field, type, constraints}

                      %{type: type, constraints: constraints} ->
                        {field, type, constraints}

                      _ ->
                        raise "No such field for #{inspect(related)}: #{inspect(field)}"
                    end
                end
              else
                {field, nil, nil}
              end
            end

          field =
            case field do
              %Ash.Query.Calculation{} = field ->
                field

              %Ash.Query.Aggregate{} = field ->
                field

              field when is_atom(field) ->
                case Ash.Resource.Info.field(related, field) do
                  %Ash.Resource.Calculation{} = calc ->
                    calc =
                      Ash.Query.Calculation.from_resource_calculation!(related, calc,
                        args: opts.arguments || %{}
                      )

                    %{calc | load: field}

                  _ ->
                    field
                end
            end

          default =
            if is_function(default) do
              default.()
            else
              default
            end

          with :ok <- validate_uniq(uniq?, kind),
               :ok <-
                 validate_storage_stability(
                   related,
                   kind,
                   uniq?,
                   implementation,
                   field,
                   attribute_type,
                   attribute_constraints
                 ),
               :ok <- if(related?, do: validate_path(resource, relationship_path), else: :ok),
               {:ok, type, constraints} <-
                 get_type(kind, type, attribute_type, attribute_constraints, constraints),
               %{valid?: true} = query <- build_query(related, resource, query) do
            # Tenant is already set for bypass earlier, just handle normal tenant case here
            query =
              if opts.multitenancy != :bypass && opts.tenant do
                Ash.Query.set_tenant(query, opts.tenant)
              else
                query
              end

            {:ok,
             %__MODULE__{
               name: name,
               agg_name: agg_name,
               resource: if(related?, do: resource, else: target_resource),
               constraints: constraints,
               default_value: if(is_nil(default), do: default_value(kind), else: default),
               relationship_path: relationship_path,
               implementation: implementation,
               include_nil?: include_nil?,
               field: field,
               kind: kind,
               type: type,
               uniq?: uniq?,
               query: query,
               filterable?: filterable?,
               sortable?: sortable?,
               sensitive?: sensitive?,
               authorize?: authorize?,
               read_action: read_action,
               read_action_arguments: read_action_arguments,
               multitenancy: opts.multitenancy,
               join_filters:
                 Map.new(join_filters, fn {key, value} -> {List.wrap(key), value} end),
               related?: related?
             }}
          else
            %{valid?: false} = query ->
              {:error, query.errors}

            {:error, error} ->
              {:error, error}
          end

        {:error, error} ->
          {:error, error}
      end
    end
  end

  defp agg_name(opts) do
    if :agg_name in opts.__set__ do
      opts.agg_name
    end
  end

  defp parse_join_filter(resource, path, filter) do
    [last_relationship | relationships] =
      path_to_reversed_relationships(resource, path)

    top_parent_resource = (List.last(relationships) || last_relationship).source

    parent_resources =
      relationships |> Enum.map(& &1.destination) |> Enum.concat([top_parent_resource])

    Ash.Filter.parse(last_relationship.destination, filter, %{
      parent_stack: parent_resources
    })
  end

  defp path_to_reversed_relationships(resource, path, acc \\ [])
  defp path_to_reversed_relationships(_resource, [], acc), do: acc

  defp path_to_reversed_relationships(resource, [first | rest], acc) do
    relationship = Ash.Resource.Info.relationship(resource, first)

    if !relationship do
      raise ArgumentError, "No such relationship: #{inspect(resource)}.#{first} in join_filter"
    end

    path_to_reversed_relationships(relationship.destination, rest, [
      relationship | acc
    ])
  end

  defp validate_uniq(true, kind) when kind in [:count, :list], do: :ok

  defp validate_uniq(true, kind),
    do:
      {:error,
       "#{kind} aggregates do not support the `uniq?` option. Only count and list are supported currently."}

  defp validate_uniq(_, _), do: :ok

  @doc """
  Returns the least stable storage that an aggregate supports for its field.

  Storage stabilities go from `:stable` to `:runtime` to `:opaque`. An
  aggregate supports its minimum and every more stable level. The data layer
  can count values with unstable storage, return them, and check whether they
  exist. It cannot compare them, so `uniq?`, `max`, `min`, `sum` and `avg`
  need `:stable` storage. Custom aggregates answer through
  `c:Ash.Resource.Aggregate.CustomAggregate.min_supported_storage_stability/1`.

  See `c:Ash.Type.storage_stability/1`.
  """
  @spec min_supported_storage_stability(kind(), boolean(), term()) ::
          Ash.Type.storage_stability()
  def min_supported_storage_stability(kind, uniq?, implementation \\ nil)

  def min_supported_storage_stability(:custom, _uniq?, {module, opts}) do
    if Code.ensure_loaded?(module) and
         function_exported?(module, :min_supported_storage_stability, 1) do
      module.min_supported_storage_stability(opts)
    else
      :stable
    end
  end

  def min_supported_storage_stability(kind, false, _implementation)
      when kind in [:count, :first, :list, :exists],
      do: :opaque

  def min_supported_storage_stability(_kind, _uniq?, _implementation), do: :stable

  defp storage_stability_rank(:stable), do: 0
  defp storage_stability_rank(:runtime), do: 1
  defp storage_stability_rank(:opaque), do: 2

  defp validate_storage_stability(
         _resource,
         _kind,
         _uniq?,
         _implementation,
         nil,
         _type,
         _constraints
       ),
       do: :ok

  # Expression calculations run in the data layer, which cannot evaluate
  # expressions on values with unstable storage.
  defp validate_storage_stability(
         resource,
         _kind,
         _uniq?,
         _implementation,
         %Ash.Query.Calculation{} = calculation,
         _type,
         _constraints
       ) do
    if Ash.Resource.Calculation.has_expression?(calculation.module) do
      calculation.module
      |> Ash.Resource.Calculation.expression(calculation.opts, calculation.context)
      |> Ash.Filter.hydrate_refs(%{resource: resource, public?: false})
      |> case do
        {:ok, expression} ->
          case Ash.Filter.unstable_storage_refs(expression) do
            [] ->
              :ok

            [ref | _] ->
              {:error,
               Ash.Error.Query.InvalidQuery.exception(
                 field: calculation.name,
                 message:
                   "aggregates cannot use #{calculation.name}, because it references " <>
                     "#{ref.attribute.name}, whose storage is unstable"
               )}
          end

        {:error, _} ->
          :ok
      end
    else
      :ok
    end
  end

  defp validate_storage_stability(
         _resource,
         kind,
         uniq?,
         implementation,
         field,
         type,
         constraints
       ) do
    stability = if type, do: Ash.Type.storage_stability(type, constraints), else: :stable

    minimum = min_supported_storage_stability(kind, uniq?, implementation)

    if storage_stability_rank(stability) <= storage_stability_rank(minimum) do
      :ok
    else
      {:error,
       Ash.Error.Query.InvalidQuery.exception(
         field: field,
         message:
           "#{inspect(kind)} aggregates#{if uniq?, do: " with `uniq?`"} cannot use #{inspect(field)}, " <>
             "because its storage is not stable"
       )}
    end
  end

  defp get_type(:custom, type, _, _attribute_constraints, provided_constraints),
    do: {:ok, type, provided_constraints || []}

  defp get_type(_, type, _, _attribute_constraints, provided_constraints) when not is_nil(type),
    do: {:ok, type, provided_constraints || []}

  defp get_type(kind, _, attribute_type, attribute_constraints, provided_constraints) do
    kind_to_type(kind, attribute_type, attribute_constraints || provided_constraints)
  end

  defp validate_path(_, []), do: :ok

  defp validate_path(resource, [relationship | rest]) do
    case Ash.Resource.Info.relationship(resource, relationship) do
      nil ->
        {:error, NoSuchRelationship.exception(resource: resource, relationship: relationship)}

      %{type: :many_to_many, through: through, destination: destination} ->
        cond do
          !Ash.Resource.Info.primary_action(through, :read) ->
            {:error, NoReadAction.exception(resource: through, when: "aggregating")}

          !Ash.Resource.Info.primary_action(destination, :read) ->
            {:error, NoReadAction.exception(resource: destination, when: "aggregating")}

          !Ash.DataLayer.data_layer(through) == Ash.DataLayer.data_layer(resource) ->
            {:error, "Cannot cross data layer boundaries when building an aggregate"}

          true ->
            validate_path(destination, rest)
        end

      relationship ->
        cond do
          !Ash.Resource.Info.primary_action(relationship.destination, :read) ->
            NoReadAction.exception(resource: relationship.destination, when: "aggregating")

          !Ash.DataLayer.data_layer(relationship.destination) ==
              Ash.DataLayer.data_layer(resource) ->
            {:error, "Cannot cross data layer boundaries when building an aggregate"}

          true ->
            validate_path(relationship.destination, rest)
        end
    end
  end

  @doc false
  def split_aggregate_opts(opts) do
    {left, right} = Keyword.split(opts, opt_keys())

    right =
      case Keyword.fetch(left, :tenant) do
        {:ok, value} ->
          Keyword.put(right, :tenant, value)

        :error ->
          right
      end

    right =
      case Keyword.fetch(left, :authorize?) do
        {:ok, value} ->
          Keyword.put(right, :authorize?, value)

        :error ->
          right
      end

    case Keyword.fetch(right, :action) do
      {:ok, action} ->
        {Keyword.put(left, :read_action, action), right}

      :error ->
        {left, right}
    end
  end

  def default_value(:count), do: 0
  def default_value(:first), do: nil
  def default_value(:sum), do: nil
  def default_value(:max), do: nil
  def default_value(:min), do: nil
  def default_value(:avg), do: nil
  def default_value(:exists), do: nil
  def default_value(:list), do: []
  def default_value(:custom), do: nil

  @doc false
  def build_query(resource, _parent, nil), do: Ash.Query.new(resource)

  def build_query(resource, parent, build_opts) when is_list(build_opts) do
    cond do
      build_opts[:limit] ->
        Ash.Query.add_error(resource, "Cannot set limit on aggregate query")

      build_opts[:offset] && build_opts[:offset] != 0 ->
        Ash.Query.add_error(resource, "Cannot set offset on aggregate query")

      true ->
        {filter, build_opts} = Keyword.pop(build_opts, :filter)

        case Ash.Query.build(resource, build_opts) do
          %{valid?: true} = query ->
            resource
            |> build_query(parent, query)
            |> Ash.Query.do_filter(filter, parent_stack: [parent])

          %{valid?: false} = query ->
            query
        end
    end
  end

  def build_query(_resource, _parent, %Ash.Query{} = query) do
    cond do
      query.limit ->
        Ash.Query.add_error(query, "Cannot set limit on aggregate query")

      query.offset && query.offset != 0 ->
        Ash.Query.add_error(query, "Cannot set offset on aggregate query")

      true ->
        Ash.Query.unset(query, [:load, :limit, :offset])
    end
  end

  @doc false
  def kind_to_type({:custom, type}, _attribute_type, _attribute_constraints), do: {:ok, type, []}

  def kind_to_type(kind, attribute_type, attribute_constraints)
      when kind in [:first, :sum, :max, :min],
      do: {:ok, attribute_type, attribute_constraints || []}

  def kind_to_type(:list, attribute_type, attribute_constraints),
    do: {:ok, {:array, attribute_type}, [items: attribute_constraints || []]}

  def kind_to_type(kind, attribute_type, _attribute_constraints) do
    with {:ok, type} <- kind_to_type(kind, attribute_type) do
      {:ok, type, []}
    end
  end

  defp kind_to_type(:count, _attribute_type), do: {:ok, Ash.Type.Integer}
  defp kind_to_type(:exists, _attribute_type), do: {:ok, Ash.Type.Boolean}
  defp kind_to_type(kind, nil), do: {:error, "Must provide field type for #{kind}"}
  defp kind_to_type(:avg, _attribute_type), do: {:ok, :float}

  defp kind_to_type(kind, attribute_type) when kind in [:first, :sum, :max, :min],
    do: {:ok, attribute_type}

  defp kind_to_type(kind, _attribute_type), do: {:error, "Invalid aggregate kind: #{kind}"}

  defimpl Inspect do
    import Inspect.Algebra

    def inspect(%{query: nil} = aggregate, opts) do
      container_doc(
        "#" <> to_string(aggregate.kind) <> "<",
        [Enum.join(aggregate.relationship_path, ".")],
        ">",
        opts,
        fn str, _ -> str end,
        separator: ""
      )
    end

    def inspect(%{query: query} = aggregate, opts) do
      field =
        if aggregate.field do
          if is_atom(aggregate.field) do
            [to_string(aggregate.field)]
          else
            case aggregate.field do
              %{agg_name: agg_name} ->
                [to_string(agg_name)]

              %{calc_name: calc_name} ->
                [to_string(calc_name)]

              _ ->
                [inspect(aggregate.field)]
            end
          end
        else
          []
        end

      container_doc(
        "#" <> to_string(aggregate.kind) <> "<",
        [
          concat([
            Enum.join(aggregate.relationship_path ++ field, "."),
            concat(" from ", to_doc(query, opts))
          ])
        ],
        ">",
        opts,
        fn str, _ -> str end
      )
    end
  end

  @doc false
  def aggregate_type(resource, aggregate) do
    with {:ok, field_type, field_constraints} <- aggregate_field_type(resource, aggregate) do
      kind_to_type(aggregate.kind, field_type, field_constraints)
    end
  end

  defp aggregate_field_type(_resource, %{field: nil}), do: {:ok, nil, nil}

  defp aggregate_field_type(resource, aggregate) do
    related =
      case aggregate do
        %{related?: false, resource: unrelated_resource}
        when not is_nil(unrelated_resource) ->
          unrelated_resource

        _ ->
          Ash.Resource.Info.related(resource, aggregate.relationship_path)
      end

    case Ash.Resource.Info.field(related, aggregate.field) do
      %Ash.Resource.Aggregate{} = nested_agg ->
        # Recursively resolve the type of the nested aggregate
        aggregate_type(related, nested_agg)

      %{type: type, constraints: constraints} ->
        {:ok, type, constraints}

      _ ->
        {:ok, nil, nil}
    end
  end
end
