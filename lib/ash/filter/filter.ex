# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Filter do
  # credo:disable-for-this-file Credo.Check.Readability.StrictModuleLayout
  @dialyzer {:nowarn_function, do_map: 2, map: 2}
  require Logger

  alias Ash.Resource.Transformers.CacheStableStorageFields

  alias Ash.Error.Query.{
    InvalidFilterValue,
    NoSuchField,
    NoSuchFilterPredicate,
    NoSuchFunction,
    NoSuchOperator
  }

  alias Ash.Error.Invalid.InvalidPrimaryKey

  alias Ash.Query.Function.{
    Ago,
    At,
    CompositeType,
    Contains,
    CountNils,
    DateAdd,
    DateTimeAdd,
    Error,
    Fragment,
    FromNow,
    GetPath,
    Has,
    If,
    Intersects,
    IsDistinctFrom,
    IsNil,
    IsNotDistinctFrom,
    Lazy,
    Length,
    Minus,
    Now,
    RangeAdjacent,
    RangeContains,
    RangeLower,
    RangeOverlaps,
    RangeUpper,
    Rem,
    Round,
    StartOfDay,
    StringDowncase,
    StringEndsWith,
    StringJoin,
    StringLength,
    StringPosition,
    StringSplit,
    StringStartsWith,
    StringTrim,
    Today,
    Type
  }

  alias Ash.Query.Operator.{
    Eq,
    GreaterThan,
    GreaterThanOrEqual,
    In,
    LessThan,
    LessThanOrEqual,
    NotEq
  }

  alias Ash.Query.{Aggregate, BooleanExpression, Calculation, Call, Function, Not, Operator, Ref}

  @custom_expressions Application.compile_env(:ash, :custom_expressions) || []

  @functions [
    Ago,
    At,
    CompositeType,
    Contains,
    CountNils,
    DateAdd,
    DateTimeAdd,
    Fragment,
    FromNow,
    GetPath,
    Has,
    IsDistinctFrom,
    IsNil,
    IsNotDistinctFrom,
    If,
    Intersects,
    Lazy,
    Length,
    Minus,
    Now,
    RangeAdjacent,
    RangeContains,
    RangeLower,
    RangeOverlaps,
    RangeUpper,
    Error,
    Rem,
    Round,
    Today,
    Type,
    StartOfDay,
    StringDowncase,
    StringEndsWith,
    StringJoin,
    StringLength,
    StringPosition,
    StringSplit,
    StringStartsWith,
    StringTrim
  ]

  @inline_aggregates [:count, :first, :sum, :list, :max, :min, :avg, :custom_aggregate]

  @operators [
               Ash.Query.Operator.IsNil,
               Eq,
               NotEq,
               In,
               LessThan,
               GreaterThan,
               LessThanOrEqual,
               GreaterThanOrEqual
             ] ++ Ash.Query.Operator.Basic.operator_modules()

  @builtins @functions ++ @operators

  @operators_with_aliases @operators |> Enum.reject(&(&1.name() == &1.operator()))

  @operator_aliases [
                      equals: Eq,
                      not_equals: NotEq,
                      gt: GreaterThan,
                      lt: LessThan,
                      gte: GreaterThanOrEqual,
                      lte: LessThanOrEqual
                    ] ++ Enum.map(@operators_with_aliases, &{&1.name(), &1})

  @moduledoc """
  The representation of a filter in Ash.

  ## Security Concerns

  Do not pass user input directly to `Ash.Query.filter/2`, it will not be sanitised. Instead use
  `Ash.Filter.parse_input/2` or `Ash.Query.filter_input/2`.

  Refer to those functions for more information on how to safely work with user input.

  ## Writing a filter

  ### Built In Predicates

  #{Enum.map_join(@operators, "\n", &"* `#{&1.operator()}`")}
  #{Enum.map_join(@operator_aliases, "\n", fn {key, val} -> "* `#{key}` (alias
  for `#{val.operator()}`)" end)}

  ### BooleanExpression syntax

  The expression syntax ultimately just builds the keyword list style filter,
  but with lots of conveniences that would be very annoying to do manually.

  Examples

  ```elixir
  Ash.Query.filter(resource, name == "Zardoz")
  Ash.Query.filter(resource, first_name == "Zar" and last_name == "Doz")
  Ash.Query.filter(resource, first_name == "Zar" and last_name in ["Doz", "Daz"] and high_score > 10)
  Ash.Query.filter(resource, first_name == "Zar" or last_name == "Doz" or (high_score > 10 and high_score < -10))
  ```

  ### Expressions

  More complex filters can be built using Ash Expressions.

  Examples

  ```elixir
  # Filter based on the contents of a string attribute
  Ash.Query.filter(Helpdesk.Support.Ticket, contains(subject, "2"))
  # Filter based on the attribute of a joined relationship:
  Ash.Query.filter(Helpdesk.Support.Ticket, representative.name == ^name)
  ```

  See the [Expressions guide](/documentation/topics/reference/expressions.md)
  guide for more information.

  ### Keyword list syntax

  A filter is a nested keyword list (with some exceptions, like `true` for
  everything and `false` for nothing).

  The key is the "predicate" (or "condition") and the value is the parameter.
  You can use `and` and `or` to create nested filters. Data layers can expose
  custom predicates. Eventually, you will be able to define your own custom
  predicates, which will be a mechanism for you to attach complex filters
  supported by the data layer to your queries.

  ** Important ** In a given keyword list, all predicates are considered to be
  "ands". So `[or: [first_name: "Tom", last_name: "Bombadil"]]` doesn't mean
  'First name == "tom" or last_name == "bombadil"'. To say that, you want to
  provide a list of filters, like so: `[or: [[first_name: "Tom"], [last_name:
  "Bombadil"]]]`

  Some example filters:

  ```elixir
  Ash.Query.filter(resource, [name: "Zardoz"])
  Ash.Query.filter(resource, [first_name: "Zar", last_name: "Doz"])
  Ash.Query.filter(resource, [first_name: "Zar", last_name: [in: ["Doz", "Daz"]], high_score: [greater_than: 10]])
  Ash.Query.filter(resource, [or: [
    [first_name: "Zar"],
    [last_name: "Doz"],
    [or: [
      [high_score: [greater_than: 10]],
      [high_score: [less_than: -10]]
    ]
  ]]])
  ```

  ### Other formats

  Maps are also accepted, as are maps with string keys. Technically, a list of
  `[{"string_key", value}]` would also work.
  """

  @builtin_operators Enum.map(@operators, &{&1.operator(), &1}) ++ @operator_aliases
  @builtin_functions Enum.map(@functions, &{&1.name(), &1})

  @string_builtin_operators Enum.into(@builtin_operators, %{}, fn {key, value} ->
                              {to_string(key), value}
                            end)

  @string_builtin_functions Enum.into(@builtin_functions, %{}, fn {key, value} ->
                              {to_string(key), value}
                            end)

  defstruct [:resource, :expression]

  @type t :: %__MODULE__{}

  def builtins, do: @builtins
  def builtin_functions, do: @functions
  def builtin_operators, do: @operators
  def builtin_predicate_operators, do: Enum.filter(@operators, & &1.predicate?())

  defmodule Simple do
    @moduledoc "Represents a simplified filter, with a simple list of predicates"
    defstruct [:resource, :predicates]

    defmodule Not do
      @moduledoc "A negated predicate"
      defstruct [:predicate]
    end
  end

  @doc """
  Parses a filter statement, accepting *only public attributes/relationships* and
  honoring field policies & related resource policies, raising on errors.

  See `parse/2` for more on filter parsing, and the [policies guide](/documentation/topics/security/policies.md)
  for more on input references.
  """
  def parse_input(
        resource,
        statement,
        opts \\ []
      ) do
    context = %{
      resource: resource,
      root_resource: resource,
      relationship_path: [],
      public?: true,
      input?: true,
      data_layer: Ash.DataLayer.data_layer(resource),
      ref_transformer: opts[:ref_transformer]
    }

    with {:ok, expression} <- parse_expression(statement, context),
         {:ok, expression} <- hydrate_refs(expression, context),
         :ok <- validate_references(expression, resource) do
      {:ok, %__MODULE__{expression: expression, resource: resource}}
    end
  end

  @doc """
  Parses a filter statement, accepting *only public attributes/relationships* and
  honoring field policies & related resource policies, raising on errors.

  See `parse_input/2` for more
  """
  def parse_input!(resource, statement) do
    case parse_input(resource, statement) do
      {:ok, filter} ->
        filter

      {:error, error} ->
        raise error
    end
  end

  @doc """
  Parses a filter statement

  See `parse/2` for more
  """
  def parse!(resource, statement, context \\ %{}) do
    case parse(resource, statement, context) do
      {:ok, filter} ->
        filter

      {:error, error} ->
        raise Ash.Error.to_error_class(error,
                bread_crumbs: parse_bread_crumbs(resource, statement, context)
              )
    end
  end

  @doc """
  Parses a filter statement

  See the module documentation for more information on the supported formats for filter
  statements.

  ### Important

  If you are trying to validate a filter supplied from an external/untrusted source,
  be sure to use `parse_input/2` instead!
  """
  def parse(resource, statement, context \\ %{})

  def parse(_resource, nil, _context) do
    {:ok, nil}
  end

  def parse(resource, statement, original_context) do
    context =
      Map.merge(
        %{
          resource: resource,
          relationship_path: [],
          public?: false,
          input?: false,
          root_resource: resource,
          data_layer: Ash.DataLayer.data_layer(resource)
        },
        original_context
      )

    with {:ok, expression} <- parse_expression(statement, context),
         {:ok, expression} <- hydrate_refs(expression, context),
         :ok <- validate_references(expression, resource) do
      {:ok, %__MODULE__{expression: expression, resource: resource}}
    end
  end

  defp validate_references(expression, resource) do
    refs =
      expression
      |> list_refs()
      |> Enum.map(fn ref ->
        field =
          case ref.attribute do
            field when is_atom(field) or is_binary(field) ->
              case Ash.Resource.Info.field(resource, field) do
                nil ->
                  field

                field ->
                  field
              end

            field ->
              field
          end

        %{ref | attribute: field}
      end)

    errors =
      refs
      |> Enum.flat_map(fn
        %{attribute: attribute, relationship_path: relationship_path}
        when is_atom(attribute) or is_binary(attribute) ->
          [
            NoSuchField.exception(
              field: attribute,
              resource: Ash.Resource.Info.related(resource, relationship_path)
            )
          ]

        ref ->
          filterable_errors(ref)
      end)

    unstable_storage_errors =
      expression
      |> unstable_storage_refs()
      |> Enum.map(
        &Ash.Error.Query.InvalidFilterReference.exception(
          field: &1.attribute.name,
          nil_check?: true
        )
      )

    multiple_filter_errors =
      refs
      |> Enum.filter(fn ref ->
        is_map(ref.attribute) &&
          Map.fetch(ref.attribute, :filterable?) == {:ok, :simple_equality}
      end)
      |> Enum.group_by(& &1.attribute.name)
      |> Enum.flat_map(fn
        {_, []} ->
          []

        {_, [_]} ->
          []

        {name, _} ->
          [
            Ash.Error.Query.InvalidFilterReference.exception(
              field: name,
              simple_equality?: true
            )
          ]
      end)

    case Enum.concat([errors, multiple_filter_errors, unstable_storage_errors]) do
      [] ->
        :ok

      errors ->
        {:error, Enum.uniq(errors)}
    end
  end

  @doc """
  Whether an expression references attributes with unstable storage outside
  of `is_nil` checks. The data layer cannot evaluate these expressions.

  See `c:Ash.Type.storage_stability/1`.
  """
  @spec references_unstable_storage?(term()) :: boolean()
  def references_unstable_storage?(expression), do: unstable_storage_refs(expression) != []

  @doc false
  # Walks the expression once. Expands calculations and looks into unrelated
  # `exists`, because their expressions end up in the data layer too.
  def unstable_storage_refs(expression) do
    {refs, _cache} = do_unstable_storage_refs(expression, %{})
    Enum.uniq(refs)
  end

  @doc false
  def unstable_storage_refs(expression, resource) do
    {refs, _cache} = unstable_storage_refs_in(expression, resource, %{})
    Enum.uniq(refs)
  end

  # Hydrates the expression first. If that fails, looks the referenced
  # attributes up by name, so that a failure never hides unstable storage.
  defp unstable_storage_refs_in(expression, resource, cache) do
    case hydrate_refs(expression, %{resource: resource, relationship_path: [], public?: false}) do
      {:ok, expression} ->
        do_unstable_storage_refs(expression, cache)

      _ ->
        refs =
          expression
          |> list_refs()
          |> Enum.flat_map(fn
            %Ref{attribute: name, relationship_path: path} = ref
            when is_atom(name) or is_binary(name) ->
              related = Ash.Resource.Info.related(resource, path)
              attribute = related && Ash.Resource.Info.attribute(related, name)

              if attribute &&
                   Ash.Type.storage_stability(attribute.type, attribute.constraints) != :stable do
                [%{ref | attribute: attribute, resource: related}]
              else
                []
              end

            _ ->
              []
          end)

        {refs, cache}
    end
  end

  defp do_unstable_storage_refs(expression, cache) do
    {refs, cache} = reduce(expression, {[], cache}, &unstable_storage_step/2)
    {Enum.reverse(refs), cache}
  end

  defp unstable_storage_step(%Ash.Query.Operator.IsNil{left: left, right: right}, acc) do
    if nil_check_target?(left) do
      {:skip, reduce(right, acc, &unstable_storage_step/2)}
    else
      {:cont, acc}
    end
  end

  defp unstable_storage_step(
         %Ash.Query.Function.GetPath{
           arguments: [%Ref{attribute: %Ash.Resource.Attribute{} = attribute} = ref, path]
         },
         {refs, cache} = acc
       )
       when is_list(path) do
    case type_at_path(attribute.type, attribute.constraints, path) do
      {:ok, type, constraints} ->
        if Ash.Type.storage_stability(type, constraints) == :stable,
          do: {:skip, acc},
          else: {:skip, {[ref | refs], cache}}

      :error ->
        {:cont, acc}
    end
  end

  defp unstable_storage_step(
         %Ref{attribute: %Calculation{} = calculation, resource: resource},
         {refs, cache}
       ) do
    {nested, cache} = calculation_unstable_storage_refs(calculation, resource, cache)
    {:skip, {Enum.reverse(nested, refs), cache}}
  end

  defp unstable_storage_step(
         %Ref{attribute: %struct{type: type, constraints: constraints}} = ref,
         {refs, cache} = acc
       )
       when struct in [Ash.Resource.Attribute, Ash.Query.Aggregate] and not is_nil(type) do
    if Ash.Type.storage_stability(type, constraints || []) == :stable,
      do: {:skip, acc},
      else: {:skip, {[ref | refs], cache}}
  end

  defp unstable_storage_step(%Ash.Query.Exists{expr: expr}, acc),
    do: {:skip, reduce(expr, acc, &unstable_storage_step/2)}

  defp unstable_storage_step(%Ash.Query.Parent{expr: expr}, acc),
    do: {:skip, reduce(expr, acc, &unstable_storage_step/2)}

  defp unstable_storage_step(
         %Ash.Query.UpsertConflict{attribute: name, resource: resource},
         {refs, cache} = acc
       )
       when not is_nil(resource) do
    case Ash.Resource.Info.attribute(resource, name) do
      %Ash.Resource.Attribute{type: type, constraints: constraints} = attribute ->
        if Ash.Type.storage_stability(type, constraints) == :stable,
          do: {:skip, acc},
          else: {:skip, {[%Ref{attribute: attribute, resource: resource} | refs], cache}}

      nil ->
        {:skip, acc}
    end
  end

  defp unstable_storage_step(_expression, acc), do: {:cont, acc}

  defp nil_check_target?(%Ref{attribute: %Calculation{}}), do: false
  defp nil_check_target?(%Ref{}), do: true

  defp nil_check_target?(%Ash.Query.Function.GetPath{
         arguments: [%Ref{attribute: %Ash.Resource.Attribute{} = attribute}, path]
       })
       when is_list(path),
       do: type_at_path(attribute.type, attribute.constraints, path) != :error

  defp nil_check_target?(_), do: false

  defp calculation_unstable_storage_refs(calculation, resource, cache) do
    cond do
      not Ash.Resource.Calculation.has_expression?(calculation.module) ->
        {[], cache}

      resource_calculation?(calculation, resource) ->
        resource_calculation_unstable_storage_refs(calculation, resource, cache)

      true ->
        expand_calculation_unstable_storage_refs(calculation, resource, cache)
    end
  end

  # `Ash.Query.calculate/4` can give a calculation the name of a calculation of
  # the resource, so the expression must be the same too.
  defp resource_calculation?(
         %Calculation{module: Ash.Resource.Calculation.Expression, opts: opts} = calculation,
         resource
       )
       when not is_nil(resource) do
    match?(
      %{calculation: {Ash.Resource.Calculation.Expression, ^opts}},
      Ash.Resource.Info.calculation(resource, calculation_name(calculation))
    )
  end

  defp resource_calculation?(_calculation, _resource), do: false

  defp resource_calculation_unstable_storage_refs(calculation, resource, cache) do
    if CacheStableStorageFields.stable_storage_field?(resource, calculation_name(calculation)) do
      {[], cache}
    else
      expand_calculation_unstable_storage_refs(calculation, resource, cache)
    end
  end

  defp calculation_name(calculation), do: calculation.calc_name || calculation.name

  # `cache` holds the result for each calculation that this check expanded,
  # found with `===` like in `calculation_refs/4`.
  defp expand_calculation_unstable_storage_refs(calculation, resource, cache) do
    bucket = {resource, calculation.name}
    key = {resource, calculation}
    entries = Map.get(cache, bucket, [])

    case Enum.find(entries, fn {entry_key, _} -> entry_key === key end) do
      {_, refs} ->
        {refs, cache}

      nil ->
        {refs, cache} =
          calculation.module
          |> Ash.Resource.Calculation.expression(calculation.opts, calculation.context)
          |> unstable_storage_refs_in(resource, cache)

        refs = Enum.uniq(refs)
        {refs, Map.update(cache, bucket, [{key, refs}], &[{key, refs} | &1])}
    end
  end

  # `profile[:name]` only reads one field of `profile`. Gives the reference the
  # type of that field, so that a stable field of a container with unstable
  # storage can still be used. Keeps the reference when the type of the field
  # is unknown.
  @doc false
  def resolve_get_path_types(expression) do
    map(expression, fn
      %Ash.Query.Function.GetPath{
        arguments: [%Ref{attribute: %Ash.Resource.Attribute{} = attribute} = ref, path]
      } = get_path
      when is_list(path) ->
        case type_at_path(attribute.type, attribute.constraints, path) do
          {:ok, type, constraints} ->
            # A container with an unstable value is not sortable, but its
            # stable fields can still be sorted on.
            sortable? =
              attribute.sortable? or
                (Ash.Type.storage_stability(attribute.type, attribute.constraints) != :stable and
                   Ash.Type.storage_stability(type, constraints) == :stable)

            %{
              ref
              | attribute: %{
                  attribute
                  | type: type,
                    constraints: constraints,
                    sortable?: sortable?
                }
            }

          :error ->
            get_path
        end

      other ->
        other
    end)
  end

  defp type_at_path(type, constraints, []), do: {:ok, type, constraints}

  defp type_at_path({:array, type}, constraints, [index | rest]) when is_integer(index),
    do: type_at_path(type, constraints[:items] || [], rest)

  defp type_at_path(type, constraints, [key | rest] = path) do
    type = Ash.Type.get_type(type)

    cond do
      not is_atom(type) ->
        :error

      Ash.Type.storage_stability(type, constraints) == :stable ->
        {:ok, type, constraints}

      Ash.Type.NewType.new_type?(type) ->
        type_at_path(
          Ash.Type.NewType.subtype_of(type),
          Ash.Type.NewType.constraints(type, constraints),
          path
        )

      Ash.Type.embedded_type?(type) ->
        case Ash.Resource.Info.attribute(type, key) do
          %{type: type, constraints: constraints} -> type_at_path(type, constraints, rest)
          nil -> :error
        end

      Keyword.has_key?(constraints, :fields) ->
        case Enum.find(constraints[:fields], fn {name, _} -> to_string(name) == to_string(key) end) do
          {_name, config} -> type_at_path(config[:type], config[:constraints] || [], rest)
          nil -> :error
        end

      true ->
        :error
    end
  end

  # This handles manually added calculations and aggregates
  defp filterable_errors(%{attribute: field} = ref) do
    case Map.fetch(field, :filterable?) do
      :error ->
        []

      {:ok, true} ->
        []

      {:ok, false} ->
        [Ash.Error.Query.InvalidFilterReference.exception(field: field.name)]

      {:ok, :simple_equality} ->
        if ref.simple_equality? do
          []
        else
          [
            Ash.Error.Query.InvalidFilterReference.exception(
              field: field.name,
              simple_equality?: true
            )
          ]
        end
    end
  end

  @doc """
  Returns a filter statement that would find a single record based on the input.

  For example:

      iex> get_filter(MyApp.Post, 1)
      {:ok, %{id: 1}} #using primary key
      iex> get_filter(MyApp.Post, id: 1)
      {:ok, %{id: 1}} #using primary key
      iex> get_filter(MyApp.Post, author_id: 1, publication_id: 2, first_name: "fred")
      {:ok, %{author_id: 1, publication_id: 1}} # using a unique identity
      iex> get_filter(MyApp.Post, first_name: "fred")
      :error # not enough information
  """
  def get_filter(resource, id) do
    primary_key = Ash.Resource.Info.primary_key(resource)

    keyval? =
      Keyword.keyword?(id) ||
        (is_map(id) and (not is_struct(id) || Ash.Resource.Info.resource?(id.__struct__)))

    case {primary_key, id} do
      {[field], [{field, value}]} ->
        case cast_value(resource, field, value, id) do
          {:ok, value} ->
            {:ok, %{field => value}}

          {:error, error} ->
            {:error, error}
        end

      {[field], value} when not keyval? ->
        case cast_value(resource, field, value, id) do
          {:ok, value} ->
            {:ok, %{field => value}}

          {:error, error} ->
            {:error, error}
        end

      {fields, value} ->
        multitenancy_attribute = Ash.Resource.Info.multitenancy_attribute(resource)
        fields = Enum.reject(fields, fn key -> key == multitenancy_attribute end)

        {keyval?, value} =
          case fields do
            [field] when not keyval? ->
              {true, [{field, value}]}

            _ ->
              {keyval?, value}
          end

        if keyval? do
          with :error <- get_keys(value, fields, resource),
               :error <- get_identity_filter(resource, id) do
            {:error, InvalidPrimaryKey.exception(resource: resource, value: id)}
          end
        else
          {:error, InvalidPrimaryKey.exception(resource: resource, value: id)}
        end
    end
  end

  defp get_keys(value, fields, resource, nils_distinct? \\ true) do
    original_value = value

    Enum.reduce_while(fields, {:ok, %{}}, fn field, {:ok, vals} ->
      case fetch(value, field) do
        {:ok, value} ->
          case cast_value(resource, field, value, original_value) do
            {:ok, value} ->
              if value == nil && nils_distinct? do
                {:halt, :error}
              else
                {:cont, {:ok, Map.put(vals, field, value)}}
              end

            {:error, _error} ->
              {:halt, :error}
          end

        :error ->
          case fetch(value, to_string(field)) do
            {:ok, value} ->
              case cast_value(resource, field, value, original_value) do
                {:ok, value} ->
                  if value == nil && nils_distinct? do
                    {:halt, :error}
                  else
                    {:cont, {:ok, Map.put(vals, field, value)}}
                  end

                {:error, _error} ->
                  {:halt, :error}
              end

            :error ->
              {:halt, :error}
          end
      end
    end)
    |> case do
      {:ok, values} ->
        {:ok,
         Map.new(values, fn
           {key, nil} ->
             {key, [is_nil: true]}

           {key, value} ->
             {key, value}
         end)}

      :error ->
        :error

      {:error, error} ->
        {:error, error}
    end
  end

  defp cast_value(resource, field, value, id) do
    attribute = Ash.Resource.Info.attribute(resource, field)

    if attribute do
      case Ash.Type.cast_input(attribute.type, value, attribute.constraints) do
        {:ok, value} ->
          {:ok, value}

        _ ->
          {:error, InvalidPrimaryKey.exception(resource: resource, value: id)}
      end
    else
      {:error, InvalidPrimaryKey.exception(resource: resource, value: id)}
    end
  end

  defp fetch(val, key) when is_map(val), do: Map.fetch(val, key)
  defp fetch(val, key) when is_list(val) and is_atom(key), do: Keyword.fetch(val, key)
  defp fetch(_, _), do: :error

  defp get_identity_filter(resource, id) do
    resource
    |> Ash.Resource.Info.identities()
    |> Enum.find_value(
      :error,
      fn identity ->
        case get_keys(id, identity.keys, resource, identity.nils_distinct?) do
          {:ok, key} ->
            {:ok, key}

          _ ->
            nil
        end
      end
    )
  end

  defmodule SimpleFilterOptions do
    @moduledoc false

    use Spark.Options.Validator,
      schema: [
        skip_invalid?: [
          type: :boolean,
          default: false,
          doc:
            "If an invalid filter expression is reached that can't be used with a simple filter (like an `or` statement, or a non-predicate expression), it will be ignored instead of raising an error."
        ]
      ]
  end

  @doc """
  Transform an expression based filter to a simple filter, which is just a list of predicates

  Options:

  #{SimpleFilterOptions.docs()}
  """
  def to_simple_filter(%{resource: resource, expression: expression}, opts \\ []) do
    %SimpleFilterOptions{} = opts = SimpleFilterOptions.validate!(opts)
    predicates = get_predicates(expression, opts.skip_invalid?)

    %Simple{resource: resource, predicates: predicates}
  end

  @doc """
  Can be used to find a simple equality predicate on an attribute

  Prefer `fetch_simple_equality_predicate/2`.
  """
  def find_simple_equality_predicate(expression, attribute) do
    expression
    |> find(&simple_eq?(&1, attribute), false)
    |> case do
      nil ->
        nil

      %{right: right, left: left} ->
        Enum.find([right, left], fn value ->
          !Ash.Expr.expr?(value)
        end)
    end
  end

  @doc """
  Can be used to find a simple equality predicate on an attribute

  Use this when your attribute is configured with `filterable? :simple_equality`, and you want to
  to find the value that it is being filtered on with (if any).
  """
  @spec fetch_simple_equality_predicate(Ash.Expr.t(), atom()) :: {:ok, term()} | :error
  def fetch_simple_equality_predicate(expression, attribute) do
    expression
    |> find(&simple_eq?(&1, attribute), false)
    |> case do
      nil ->
        :error

      %{right: right, left: left} ->
        Enum.find_value([right, left], :error, fn value ->
          if !Ash.Expr.expr?(value) do
            {:ok, value}
          end
        end)
    end
  end

  defp simple_eq?(%Eq{left: %Ref{}, right: %Ref{}}, _), do: false

  defp simple_eq?(%Eq{right: %Ref{}} = eq, attribute) do
    simple_eq?(%{eq | left: eq.right, right: eq.left}, attribute)
  end

  defp simple_eq?(%Eq{left: %Ref{attribute: attribute}}, attribute), do: true
  defp simple_eq?(%Eq{left: %Ref{attribute: %{name: attribute}}}, attribute), do: true
  defp simple_eq?(_, _), do: false

  def find_value(expr, pred) do
    do_find(expr, pred, true, true, true, true)
  end

  @doc "Find an expression inside of a filter that matches the provided predicate"
  def find(expr, pred, ors? \\ true, ands? \\ true, structures? \\ false) do
    do_find(expr, pred, false, ors?, ands?, structures?)
  end

  @doc """
  Returns true if the expression uses `parent/1` to reference the scope outside of it.

  `exists` and aggregates are scopes of their own, so a `parent/1` inside of them only counts
  if it is nested deeply enough to escape them, i.e `exists(posts, parent(parent(id)) == author_id)`.
  Expressions of calculations and aggregates referenced by the expression are checked as well.
  """
  @spec has_parent_expr?(term) :: boolean
  def has_parent_expr?(expr), do: has_parent_expr?(expr, 0)

  # `depth` is how many scopes (`exists` or aggregates) deep we are.
  defp has_parent_expr?(expr, depth) do
    reduce(expr, false, fn expr, false -> has_parent_step(expr, depth) end)
  end

  defp has_parent_step(%Ash.Query.Parent{expr: expr}, depth),
    do: parent_found(depth == 0 || has_parent_expr?(expr, depth - 1))

  defp has_parent_step(%Call{name: :parent, args: [expr]}, depth),
    do: parent_found(depth == 0 || has_parent_expr?(expr, depth - 1))

  defp has_parent_step(%Ash.Query.Exists{expr: expr}, depth),
    do: parent_found(has_parent_expr?(expr, depth + 1))

  defp has_parent_step(%Ref{attribute: attribute}, depth),
    do: parent_found(has_parent_expr?(attribute, depth))

  defp has_parent_step(%Aggregate{} = aggregate, depth) do
    query_has_parent_expr? =
      case aggregate.query do
        %Ash.Query{filter: filter, sort: sort} -> has_parent_expr?([filter, sort], depth + 1)
        _ -> false
      end

    parent_found(
      query_has_parent_expr? ||
        has_parent_expr?(aggregate.field, depth + 1) ||
        has_parent_expr?(Map.values(aggregate.join_filters || %{}), depth + 1)
    )
  end

  defp has_parent_step(%Calculation{module: module, opts: opts, context: context}, depth) do
    parent_found(
      Ash.Resource.Calculation.has_expression?(module) &&
        module
        |> Ash.Resource.Calculation.expression(opts, context)
        |> has_parent_expr?(depth)
    )
  end

  defp has_parent_step(_expr, _depth), do: {:cont, false}

  defp parent_found(true), do: {:halt, true}
  defp parent_found(_), do: {:skip, false}

  defp do_find(expr, pred, value?, ors?, ands?, structures?) do
    reduce(expr, nil, fn expr, nil ->
      if value = pred.(expr) do
        {:halt, if(value?, do: value, else: expr)}
      else
        find_step(expr, pred, value?, ors?, ands?, structures?)
      end
    end)
  end

  defp find_step(%BooleanExpression{op: :or}, _, _, false, _, _), do: {:skip, nil}
  defp find_step(%BooleanExpression{op: :and}, _, _, _, false, _), do: {:skip, nil}
  defp find_step(%Ash.CustomExpression{}, _, _, _, _, false), do: {:skip, nil}
  defp find_step(%MapSet{}, _, _, _, _, false), do: {:skip, nil}

  defp find_step(expr, _, _, _, _, false)
       when is_list(expr) or is_tuple(expr) or (is_map(expr) and not is_struct(expr)),
       do: {:skip, nil}

  defp find_step(expr, pred, value?, ors?, ands?, true) when is_struct(expr) do
    if reduce_traverses?(expr) do
      {:cont, nil}
    else
      case do_find(Map.to_list(expr), pred, value?, ors?, ands?, true) do
        nil -> {:skip, nil}
        found -> {:halt, found}
      end
    end
  end

  defp find_step(_expr, _, _, _, _, _), do: {:cont, nil}

  defp get_predicates(expr, skip_invalid?, acc \\ [])

  defp get_predicates(true, _skip_invalid?, acc), do: acc
  defp get_predicates(false, _, _), do: false
  defp get_predicates(_, _, false), do: false

  defp get_predicates(%BooleanExpression{op: :and, left: left, right: right}, skip_invalid?, acc) do
    acc = get_predicates(left, skip_invalid?, acc)
    get_predicates(right, skip_invalid?, acc)
  end

  defp get_predicates(%Not{expression: expression}, skip_invalid?, acc) do
    expression
    |> get_predicates(skip_invalid?)
    |> Enum.reduce(acc, fn predicate, acc ->
      [%Simple.Not{predicate: predicate} | acc]
    end)
  end

  defp get_predicates(%{__predicate__?: true} = predicate, _skip_invalid?, acc),
    do: [predicate | acc]

  defp get_predicates(_invalid, true, acc), do: acc

  defp get_predicates(invalid, false, _acc) do
    raise "Invalid filter statement provided: #{inspect(invalid)} while constructing a simple filter. To skip invalid statements, use `skip_invalid?: true`."
  end

  def used_calculations(
        filter,
        resource,
        relationship_path \\ [],
        _calculations \\ %{},
        _aggregates \\ %{},
        return_refs? \\ false
      ) do
    {refs, _cache} = do_used_calculations(filter, resource, %{})

    refs
    |> Enum.filter(fn
      %Ref{attribute: %Calculation{}, relationship_path: ref_relationship_path} ->
        relationship_path == :* ||
          (relationship_path in [nil, []] and ref_relationship_path in [nil, []]) ||
          relationship_path == ref_relationship_path

      _ ->
        false
    end)
    |> then(fn refs ->
      if return_refs? do
        refs
      else
        Enum.map(refs, & &1.attribute)
      end
    end)
  end

  # The calculations referenced in `filter`, and in the expressions of those calculations, and so
  # on. `cache` holds the calculations used by each calculation visited so far, because a
  # calculation can be reached through many others. Entries are found by comparing with `===`
  # instead of hashing, for the reasons given in `calculation_refs/4`.
  defp do_used_calculations(filter, resource, cache) do
    filter
    |> list_refs()
    |> Enum.filter(fn
      %{attribute: %Calculation{}} ->
        true

      _ ->
        false
    end)
    |> Enum.flat_map_reduce(cache, fn %{attribute: calculation} = calculation_ref, cache ->
      if Ash.Resource.Calculation.has_expression?(calculation.module) do
        resource = Ash.Resource.Info.related(resource, calculation_ref.relationship_path)
        bucket = {resource, calculation.name}
        key = {resource, calculation}
        entries = Map.get(cache, bucket, [])

        {nested, cache} =
          case Enum.find(entries, fn {entry_key, _} -> entry_key === key end) do
            {_, nested} ->
              {nested, cache}

            nil ->
              expression =
                Ash.Resource.Calculation.expression(
                  calculation.module,
                  calculation.opts,
                  calculation.context
                )

              {nested, cache} =
                case hydrate_refs(expression, %{
                       resource: resource,
                       relationship_path: [],
                       public?: false
                     }) do
                  {:ok, expression} -> do_used_calculations(expression, resource, cache)
                  _ -> {[], cache}
                end

              {nested, Map.update(cache, bucket, [{key, nested}], &[{key, nested} | &1])}
          end

        {[calculation_ref | nested], cache}
      else
        {[calculation_ref], cache}
      end
    end)
  end

  def used_aggregates(filter, relationship_path \\ [], return_refs? \\ false) do
    refs =
      filter
      |> list_refs(false, false, true)
      |> Enum.filter(fn
        %Ref{attribute: %Aggregate{}, relationship_path: ref_relationship_path} ->
          relationship_path == :* ||
            (relationship_path in [nil, []] and ref_relationship_path in [nil, []]) ||
            relationship_path == ref_relationship_path

        _ref ->
          false
      end)

    if return_refs? do
      refs
    else
      Enum.map(refs, & &1.attribute)
    end
    |> Enum.uniq()
  end

  def put_at_path(value, []), do: value
  def put_at_path(value, [key | rest]), do: [{key, put_at_path(value, rest)}]

  def add_to_filter!(
        base,
        addition,
        op \\ :and,
        aggregates \\ %{},
        calculations \\ %{},
        context \\ %{}
      ) do
    case add_to_filter(base, addition, op, aggregates, calculations, context) do
      {:ok, value} ->
        value

      {:error, error} ->
        raise Ash.Error.to_ash_error(error, nil,
                bread_crumbs: parse_bread_crumbs(base.resource, addition, context)
              )
    end
  end

  def add_to_filter(
        base,
        addition,
        op \\ :and,
        aggregates \\ %{},
        calculations \\ %{},
        context \\ %{}
      )

  def add_to_filter(nil, %__MODULE__{} = addition, _, _, _, _), do: {:ok, addition}

  def add_to_filter(
        %__MODULE__{} = base,
        %__MODULE__{} = addition,
        op,
        _,
        _,
        _
      ) do
    {:ok,
     %{
       base
       | expression: BooleanExpression.optimized_new(op, base.expression, addition.expression)
     }}
  end

  def add_to_filter(%__MODULE__{} = base, statement, op, aggregates, calculations, context) do
    case parse(base.resource, statement, context) do
      {:ok, filter} -> add_to_filter(base, filter, op, aggregates, calculations)
      {:error, error} -> {:error, error}
    end
  end

  defp parse_bread_crumbs(%{resource: resource} = _filter, addition, context) do
    parse_bread_crumbs(resource, addition, context)
  end

  defp parse_bread_crumbs(resource, addition, context) do
    context_str = if context, do: ", given context: #{inspect(context)}", else: ""

    "parsing addition of filter statement: #{inspect(addition)}, to resource: #{inspect(resource)}" <>
      context_str
  end

  @doc """
  Returns true if the second argument is a strict subset (always returns the same or less data) of the first
  """
  def strict_subset_of(nil, _), do: true

  def strict_subset_of(_, nil), do: false

  def strict_subset_of(%{resource: resource}, %{resource: other_resource})
      when resource != other_resource,
      do: false

  def strict_subset_of(filter, candidate) do
    strict_subset(filter, candidate)
  end

  @doc "Returns true if the candidate filter returns the same or less data than the filter"
  @spec strict_subset(t(), t()) :: boolean | :maybe
  def strict_subset(filter, candidate) do
    case {filter, candidate} do
      {%{expression: nil}, %{expression: nil}} ->
        true

      {%{expression: nil}, _candidate_expr} ->
        true

      {_filter_expr, %{expression: nil}} ->
        false

      {filter, candidate} ->
        do_strict_subset(filter, candidate)
    end
  end

  defp do_strict_subset(filter, candidate) do
    filter =
      map(filter, fn
        %Ref{} = ref ->
          %{ref | input?: false}

        other ->
          other
      end)

    candidate =
      map(candidate, fn
        %Ref{} = ref ->
          %{ref | input?: false}

        other ->
          other
      end)

    expr = BooleanExpression.new(:and, filter.expression, candidate.expression)

    formula =
      filter.resource
      |> Ash.Expr.to_sat_expression(expr)
      |> Crux.Formula.from_expression()

    if Crux.satisfiable?(formula) do
      expr = BooleanExpression.new(:and, Not.new(filter.expression), candidate.expression)

      formula =
        filter.resource
        |> Ash.Expr.to_sat_expression(expr)
        |> Crux.Formula.from_expression()

      if Crux.satisfiable?(formula) do
        :maybe
      else
        true
      end
    else
      false
    end
  end

  def strict_subset_of?(filter, candidate) do
    strict_subset_of(filter, candidate) == true
  end

  @doc false
  def relationship_filters(domain, query, actor, tenant, aggregates, authorize?, filters \\ %{}) do
    if authorize? do
      paths_with_refs =
        query.filter
        |> relationship_paths(true, true, true)
        |> Enum.map(fn {path, refs} ->
          refs = Enum.filter(refs, & &1.input?)
          {path, refs}
        end)
        |> Enum.reject(fn {path, refs} -> path == [] || refs == [] end)

      refs =
        group_refs_by_all_paths(paths_with_refs)

      unrelated_exists = collect_unrelated_exists_with_input_refs(query.filter)

      paths_with_refs
      |> Enum.map(&elem(&1, 0))
      |> Enum.concat(input_exists_paths(query.filter))
      |> Enum.uniq()
      |> Enum.reduce_while({:ok, filters}, fn path, {:ok, filters} ->
        expanded_relationships = expand_through_path(query.resource, path)

        case Enum.reduce_while(expanded_relationships, {:ok, filters}, fn relationship,
                                                                          {:ok, filters} ->
               add_authorization_path_filter(
                 filters,
                 relationship,
                 domain,
                 query.context[:shared],
                 actor,
                 tenant,
                 refs
               )
             end) do
          {:ok, filters} -> {:cont, {:ok, filters}}
          {:error, error} -> {:halt, {:error, error}}
        end
      end)
      |> add_aggregate_path_authorization(
        domain,
        refs,
        aggregates,
        query,
        actor,
        tenant,
        refs,
        authorize?
      )
      |> add_unrelated_exists_authorization(
        domain,
        unrelated_exists,
        query,
        actor,
        tenant,
        authorize?
      )
    else
      {:ok, filters}
    end
  end

  @doc false
  # Adds authorization filters for specific relationships and unrelated exists, keyed the same
  # way as `relationship_filters/7`. Items are `{:relationship, relationship}` or
  # `{:unrelated_exists, exists}`.
  def relationship_authorization_filters(domain, shared, actor, tenant, items, filters) do
    Enum.reduce_while(items, {:ok, filters}, fn
      {:relationship, relationship}, {:ok, filters} ->
        add_authorization_path_filter(filters, relationship, domain, shared, actor, tenant, [])

      {:unrelated_exists, exists}, {:ok, filters} ->
        case add_unrelated_exists_filter(filters, exists, domain, actor, tenant) do
          {:ok, filters} -> {:cont, {:ok, filters}}
          {:error, error} -> {:halt, {:error, error}}
        end
    end)
  end

  defp add_authorization_path_filter(
         filters,
         last_relationship,
         domain,
         shared,
         actor,
         tenant,
         _refs,
         base_related_query \\ nil,
         _aggregate? \\ false
       ) do
    key = relationship_filter_key(last_relationship, base_related_query)

    if filters[key] do
      {:cont, {:ok, filters}}
    else
      case relationship_query(
             last_relationship,
             domain,
             actor,
             tenant,
             base_related_query,
             %{shared: shared}
           ) do
        %{errors: []} = related_query ->
          related_query
          |> Ash.Query.set_context(%{
            accessing_from: %{
              source: last_relationship.source,
              name: last_relationship.name
            }
          })
          |> Ash.Query.select([])
          |> Map.put(:filter, nil)
          |> Ash.can(actor,
            run_queries?: false,
            pre_flight?: false,
            alter_source?: true,
            no_check?: true,
            return_forbidden_error?: true,
            maybe_is: false
          )
          |> case do
            {:ok, true, authorized_related_query} ->
              related_filter =
                if is_nil(authorized_related_query.filter) do
                  %Ash.Filter{expression: true, resource: related_query.resource}
                else
                  authorized_related_query.filter
                end

              {:cont, {:ok, Map.put(filters, key, related_filter)}}

            {:ok, false, _error} ->
              {:cont,
               {:ok,
                Map.put(filters, key, %Ash.Filter{
                  expression: false,
                  resource: related_query.resource
                })}}

            {:error, error} ->
              {:halt, {:error, error}}
          end

        %{errors: errors} ->
          {:halt, {:error, errors}}
      end
    end
  end

  @doc false
  # The key of a relationship's authorization filter in the result of `relationship_filters/7`.
  #
  # The filter is the read policy of the action the related records are read with. An aggregate
  # reads the last relationship of its path with the action of its query, so that query is given
  # for it. Any other relationship is read with its `read_action`, or the primary read.
  def relationship_filter_key(relationship, aggregate_query \\ nil) do
    {relationship.source, relationship.name,
     relationship_read_action(relationship, aggregate_query)}
  end

  defp relationship_read_action(relationship, aggregate_query) do
    (aggregate_query && aggregate_query.action && aggregate_query.action.name) ||
      relationship_default_read_action(relationship)
  end

  defp relationship_default_read_action(relationship) do
    relationship.read_action ||
      Ash.Resource.Info.primary_action!(relationship.destination, :read).name
  end

  @doc false
  # The key of an unrelated aggregate's authorization filter in the result of
  # `relationship_filters/7`.
  #
  # The filter is the read policy of the action of the aggregate's query, on the resource of that
  # query. That is the resource the aggregate reads: `aggregate.resource` is the resource of the
  # query that uses the aggregate when it was found in an expression.
  def unrelated_aggregate_filter_key(aggregate_query) do
    {aggregate_query.resource, aggregate_query.action.name}
  end

  defp add_aggregate_path_authorization(
         {:ok, path_filters},
         domain,
         refs,
         aggregates,
         query,
         actor,
         tenant,
         refs,
         authorize?
       ) do
    shared = %{shared: query.context[:shared]}

    refs
    |> Enum.flat_map(fn {_path, refs} ->
      refs
      |> Enum.filter(
        &match?(
          %Ref{attribute: %Ash.Query.Aggregate{}, input?: true},
          &1
        )
      )
      |> Enum.map(& &1.attribute)
    end)
    |> Enum.concat(aggregates)
    |> Enum.filter(& &1.authorize?)
    |> Enum.reduce_while({:ok, path_filters}, fn aggregate, {:ok, filters} ->
      aggregate_query = Ash.Query.set_context(aggregate.query, shared)
      aggregate = %{aggregate | query: aggregate_query}

      if Map.get(aggregate, :related?, true) do
        aggregate.relationship_path
        |> :lists.droplast()
        |> Ash.Query.Aggregate.subpaths()
        |> Enum.reduce_while({:ok, filters}, fn subpath, {:ok, filters} ->
          # Path is relative to the aggregate's own source, which differs from
          # `query.resource` when this is a nested aggregate's inner aggregate.
          last_relationship = last_relationship(aggregate.resource, subpath)

          add_authorization_path_filter(
            filters,
            last_relationship,
            domain,
            query.context[:shared],
            actor,
            tenant,
            refs
          )
        end)
      else
        # The result is shared by every unrelated aggregate over this resource and action, so it
        # can only hold the authorization filter, not this aggregate's own filter.
        resource = aggregate_query.resource
        filter_key = unrelated_aggregate_filter_key(aggregate_query)

        if filters[filter_key] do
          {:ok, filters}
        else
          case Ash.can(Map.put(aggregate_query, :filter, nil), actor,
                 run_queries?: false,
                 pre_flight?: false,
                 alter_source?: true,
                 no_check?: true,
                 return_forbidden_error?: true,
                 maybe_is: false
               ) do
            {:ok, true, authorized_query} ->
              filter =
                authorized_query.filter || %Ash.Filter{expression: true, resource: resource}

              {:ok, Map.put(filters, filter_key, filter)}

            {:ok, false, _error} ->
              false_filter = %Ash.Filter{expression: false, resource: resource}
              {:ok, Map.put(filters, filter_key, false_filter)}

            {:error, error} ->
              {:error, error}
          end
        end
      end
      |> case do
        {:ok, filters} ->
          if Map.get(aggregate, :related?, true) do
            last_relationship = last_relationship(aggregate.resource, aggregate.relationship_path)

            case relationship_filters(
                   domain,
                   aggregate.query,
                   actor,
                   tenant,
                   [],
                   authorize?,
                   filters
                 ) do
              {:ok, filters} ->
                add_authorization_path_filter(
                  filters,
                  last_relationship,
                  domain,
                  query.context[:shared],
                  actor,
                  tenant,
                  refs,
                  aggregate.query,
                  true
                )

              {:error, error} ->
                {:halt, {:error, error}}
            end
          else
            case relationship_filters(
                   domain,
                   aggregate.query,
                   actor,
                   tenant,
                   [],
                   authorize?,
                   filters
                 ) do
              {:ok, filters} ->
                {:cont, {:ok, filters}}

              {:error, error} ->
                {:halt, {:error, error}}
            end
          end

        {:error, error} ->
          {:halt, {:error, error}}
      end
    end)
  end

  defp add_aggregate_path_authorization({:error, error}, _, _, _, _, _, _, _, _) do
    {:error, error}
  end

  defp add_unrelated_exists_authorization(
         {:ok, filters},
         domain,
         unrelated_exists_items,
         query,
         actor,
         tenant,
         authorize?
       ) do
    if authorize? do
      unrelated_exists_items
      |> Enum.reduce_while({:ok, filters}, fn item, {:ok, filters} ->
        case item do
          {:unrelated_exists, exists} ->
            case add_unrelated_exists_filter(filters, exists, domain, actor, tenant) do
              {:ok, new_filters} ->
                {:cont, {:ok, new_filters}}

              {:error, error} ->
                {:halt, {:error, error}}
            end

          {:relationship_path_in_exists, resource, path} ->
            case add_relationship_path_in_exists_filter(
                   filters,
                   resource,
                   path,
                   domain,
                   query,
                   actor,
                   tenant
                 ) do
              {:ok, new_filters} ->
                {:cont, {:ok, new_filters}}

              {:error, error} ->
                {:halt, {:error, error}}
            end
        end
      end)
    else
      {:ok, filters}
    end
  end

  defp add_unrelated_exists_authorization({:error, error}, _, _, _, _, _, _) do
    {:error, error}
  end

  # The paths of `exists` that came from input are authorized even when the `exists` has no
  # references inside of it, e.g `exists(comments, true)`.
  defp input_exists_paths(filter) do
    flat_map(filter, fn
      %Ash.Query.Exists{related?: true, at_path: at_path, path: path, expr: expr} = exists ->
        nested = Enum.map(input_exists_paths(expr), &(at_path ++ path ++ &1))

        if exists.input? do
          [at_path ++ path | nested]
        else
          nested
        end

      _ ->
        []
    end)
  end

  defp collect_unrelated_exists_with_input_refs(filter) do
    filter
    |> Ash.Filter.flat_map(&collect_unrelated_exists_from_expression/1)
    |> Enum.uniq_by(fn
      {:unrelated_exists, exists} -> exists
      {:relationship_path_in_exists, resource, path} -> {resource, path}
    end)
  end

  defp collect_unrelated_exists_from_expression(
         %Ash.Query.Exists{related?: false, resource: resource, expr: expr} = exists
       ) do
    exists_item = {:unrelated_exists, exists}
    relationship_paths = collect_relationship_paths_with_input_refs(expr, resource)
    nested_exists = collect_unrelated_exists_from_expression(expr)

    [exists_item | relationship_paths ++ nested_exists]
  end

  defp collect_unrelated_exists_from_expression(%Ash.Query.Exists{related?: true}) do
    []
  end

  defp collect_unrelated_exists_from_expression(_), do: []

  defp collect_relationship_paths_with_input_refs(expr, resource) do
    paths_with_refs =
      expr
      |> Ash.Filter.relationship_paths(false, true, false)
      |> Enum.filter(fn {_path, refs} ->
        Enum.any?(refs, & &1.input?)
      end)
      |> Enum.map(fn {path, _refs} -> path end)
      |> Enum.reject(&(&1 == []))

    Enum.map(paths_with_refs, fn path ->
      {:relationship_path_in_exists, resource, path}
    end)
  end

  defp add_unrelated_exists_filter(
         filters,
         %Ash.Query.Exists{resource: unrelated_resource} = _exists,
         _domain,
         actor,
         tenant
       ) do
    primary_read_action = Ash.Resource.Info.primary_action!(unrelated_resource, :read)

    base_query =
      Ash.Query.for_read(
        unrelated_resource,
        primary_read_action.name,
        %{},
        actor: actor,
        tenant: tenant,
        authorize?: true
      )

    case Ash.can(base_query, actor,
           run_queries?: false,
           pre_flight?: false,
           alter_source?: true,
           no_check?: true,
           return_forbidden_error?: true,
           maybe_is: false
         ) do
      {:ok, true, authorized_query} ->
        related_filter =
          if is_nil(authorized_query.filter) do
            %Ash.Filter{expression: true, resource: unrelated_resource}
          else
            authorized_query.filter
          end

        filter_key = {:unrelated_exists, unrelated_resource, primary_read_action.name}
        {:ok, Map.put(filters, filter_key, related_filter)}

      {:ok, false, _error} ->
        filter_key = {:unrelated_exists, unrelated_resource, primary_read_action.name}
        false_filter = %Ash.Filter{expression: false, resource: unrelated_resource}
        {:ok, Map.put(filters, filter_key, false_filter)}

      {:error, error} ->
        {:error, error}
    end
  end

  defp add_relationship_path_in_exists_filter(
         filters,
         resource,
         path,
         domain,
         _query,
         actor,
         tenant
       ) do
    last_relationship = last_relationship(resource, path)
    key = relationship_filter_key(last_relationship)

    case relationship_query(last_relationship, domain, actor, tenant, nil) do
      %{errors: []} = related_query ->
        if filters[key] do
          {:ok, filters}
        else
          case Ash.can(related_query, actor,
                 run_queries?: false,
                 pre_flight?: false,
                 alter_source?: true,
                 no_check?: true,
                 return_forbidden_error?: true,
                 maybe_is: false
               ) do
            {:ok, true, authorized_related_query} ->
              related_filter =
                if is_nil(authorized_related_query.filter) do
                  %Ash.Filter{expression: true, resource: related_query.resource}
                else
                  authorized_related_query.filter
                end

              {:ok, Map.put(filters, key, related_filter)}

            {:ok, false, _error} ->
              {:ok,
               Map.put(filters, key, %Ash.Filter{
                 expression: false,
                 resource: related_query.resource
               })}

            {:error, error} ->
              {:error, error}
          end
        end

      error_query ->
        {:error, error_query.errors}
    end
  end

  defp relationship_query(relationship, domain, actor, tenant, base, source_context \\ %{}) do
    base_query = base || Ash.Query.new(relationship.destination)
    domain = relationship.domain || domain

    action = relationship_read_action(relationship, base)

    query =
      relationship.destination
      |> Ash.Query.set_context(relationship.context)
      |> Ash.Query.set_context(source_context)
      |> Ash.Query.sort(relationship.sort, prepend?: true)

    if query.__validated_for_action__ == action do
      query
    else
      Ash.Query.for_read(
        query,
        action,
        relationship_query_arguments(relationship, base_query, action),
        actor: actor,
        authorize?: true,
        tenant: tenant,
        domain: domain,
        context: source_context
      )
    end
  end

  # The base query's arguments and the relationship's are each for their own action, so they
  # only apply when that action is the one that is read
  defp relationship_query_arguments(relationship, base_query, action) do
    relationship_arguments =
      if relationship_default_read_action(relationship) == action do
        relationship_read_action_arguments(relationship)
      else
        %{}
      end

    if base_query.action && base_query.action.name == action do
      Map.merge(base_query.arguments || %{}, relationship_arguments)
    else
      relationship_arguments
    end
  end

  defp relationship_read_action_arguments(relationship) do
    Map.get(relationship, :read_action_arguments, %{})
  end

  defp group_refs_by_all_paths(paths_with_refs) do
    all_paths_with_refs =
      paths_with_refs
      |> Enum.flat_map(fn {path, refs} ->
        Enum.map(refs, fn ref -> {path, ref} end)
      end)
      |> Enum.uniq()

    acc = %{
      [] => Enum.map(all_paths_with_refs, &elem(&1, 1))
    }

    Enum.reduce(all_paths_with_refs, acc, &add_ref_to_relevant_paths/2)
  end

  defp add_ref_to_relevant_paths(path_ref, acc, trail \\ [])

  defp add_ref_to_relevant_paths({[], ref}, acc, trail) do
    Map.update(acc, trail, [ref], &[ref | &1])
  end

  defp add_ref_to_relevant_paths({[next | rest], ref}, acc, trail) do
    new_trail = trail ++ [next]
    new_acc = Map.update(acc, new_trail, [ref], &[ref | &1])

    add_ref_to_relevant_paths({rest, ref}, new_acc, new_trail)
  end

  def map(%__MODULE__{expression: nil} = filter, _) do
    filter
  end

  def map(%__MODULE__{expression: expression} = filter, func) do
    %{filter | expression: do_map(func.(expression), func)}
  end

  def map(expression, func) do
    do_map(func.(expression), func)
  end

  defp do_map(expression, func) do
    case expression do
      {:halt, expr} ->
        expr

      value when is_tuple(value) ->
        value
        |> Tuple.to_list()
        |> map(func)
        |> List.to_tuple()

      value when is_list(value) ->
        Enum.map(value, &map(&1, func))

      %MapSet{} = value ->
        MapSet.new(value, &map(&1, func))

      %BooleanExpression{left: left, right: right} = expr ->
        %{expr | left: map(left, func), right: map(right, func)}

      %Not{expression: not_expr} = expr ->
        %{expr | expression: map(not_expr, func)}

      %Ash.Query.Parent{} = this ->
        # you have to map over the internals of this yourself
        this

      %Ash.CustomExpression{expression: expression, simple_expression: simple_expression} =
          custom_expression ->
        %{
          custom_expression
          | expression: map(expression, func),
            simple_expression: map(simple_expression, func)
        }

      %Ash.Query.Exists{} = expr ->
        # you have to map over the internals of exists yourself
        expr

      %Ash.Query.Call{args: args} = op ->
        %{op | args: map(args, func)}

      %{__operator__?: true, left: left, right: right} = op ->
        %{op | left: map(left, func), right: map(right, func)}

      %{__function__?: true, arguments: arguments} = function ->
        %{
          function
          | arguments:
              Enum.map(arguments, fn
                {key, arg} when is_atom(key) ->
                  {key, map(arg, func)}

                arg ->
                  map(arg, func)
              end)
        }

      %Ash.Query.Ref{} = expr ->
        # you have to map over the internals of exists yourself
        expr

      value when is_map(value) ->
        value
        |> Map.to_list()
        |> map(func)
        |> Map.new()

      other ->
        other
    end
  end

  @doc """
  Like `map/2`, but threads an accumulator through the traversal.

  `func` is called with each expression (parents before their children) and the current
  accumulator, and must return `{new_expression, acc}`. Return `{{:halt, new_expression}, acc}`
  to replace an expression without traversing into the result.

  As with `map/2`, the internals of `parent/1`, `exists/2` and refs are not traversed;
  handle those in `func` yourself if needed.

  ```elixir
  Ash.Filter.map_reduce(expression, 0, fn
    %Ash.Query.Ref{} = ref, count -> {ref, count + 1}
    other, count -> {other, count}
  end)
  ```
  """
  @spec map_reduce(term, acc, (term, acc -> {term, acc})) :: {term, acc} when acc: term
  def map_reduce(%__MODULE__{expression: nil} = filter, acc, _) do
    {filter, acc}
  end

  def map_reduce(%__MODULE__{expression: expression} = filter, acc, func) do
    {expression, acc} = func.(expression, acc)
    {expression, acc} = do_map_reduce(expression, acc, func)
    {%{filter | expression: expression}, acc}
  end

  def map_reduce(expression, acc, func) do
    {expression, acc} = func.(expression, acc)
    do_map_reduce(expression, acc, func)
  end

  defp do_map_reduce(expression, acc, func) do
    case expression do
      {:halt, expr} ->
        {expr, acc}

      value when is_tuple(value) ->
        {list, acc} = value |> Tuple.to_list() |> map_reduce(acc, func)
        {List.to_tuple(list), acc}

      value when is_list(value) ->
        Enum.map_reduce(value, acc, &map_reduce(&1, &2, func))

      %MapSet{} = value ->
        {list, acc} = Enum.map_reduce(value, acc, &map_reduce(&1, &2, func))
        {MapSet.new(list), acc}

      %BooleanExpression{left: left, right: right} = expr ->
        {left, acc} = map_reduce(left, acc, func)
        {right, acc} = map_reduce(right, acc, func)
        {%{expr | left: left, right: right}, acc}

      %Not{expression: not_expr} = expr ->
        {not_expr, acc} = map_reduce(not_expr, acc, func)
        {%{expr | expression: not_expr}, acc}

      %Ash.Query.Parent{} = this ->
        # you have to map over the internals of this yourself
        {this, acc}

      %Ash.CustomExpression{expression: expression, simple_expression: simple_expression} =
          custom_expression ->
        {expression, acc} = map_reduce(expression, acc, func)
        {simple_expression, acc} = map_reduce(simple_expression, acc, func)

        {%{custom_expression | expression: expression, simple_expression: simple_expression}, acc}

      %Ash.Query.Exists{} = expr ->
        # you have to map over the internals of exists yourself
        {expr, acc}

      %Ash.Query.Call{args: args} = op ->
        {args, acc} = map_reduce(args, acc, func)
        {%{op | args: args}, acc}

      %{__operator__?: true, left: left, right: right} = op ->
        {left, acc} = map_reduce(left, acc, func)
        {right, acc} = map_reduce(right, acc, func)
        {%{op | left: left, right: right}, acc}

      %{__function__?: true, arguments: arguments} = function ->
        {arguments, acc} =
          Enum.map_reduce(arguments, acc, fn
            {key, arg}, acc when is_atom(key) ->
              {arg, acc} = map_reduce(arg, acc, func)
              {{key, arg}, acc}

            arg, acc ->
              map_reduce(arg, acc, func)
          end)

        {%{function | arguments: arguments}, acc}

      %Ash.Query.Ref{} = expr ->
        # you have to map over the internals of refs yourself
        {expr, acc}

      value when is_map(value) ->
        {list, acc} = value |> Map.to_list() |> map_reduce(acc, func)
        {Map.new(list), acc}

      other ->
        {other, acc}
    end
  end

  @doc """
  Walks an expression and reduces it to a single value, like `Enum.reduce/3`.

  `func` receives each expression before the expressions inside of it, and
  returns one of:

    * `{:cont, acc}` to continue with the expressions inside of it.
    * `{:skip, acc}` to continue, but skip the expressions inside of it.
    * `{:halt, acc}` to stop the walk and return `acc`.

  As with `map/2`, the internals of `parent/1`, `exists/2` and refs are not
  traversed. Handle those in `func` yourself if needed. Structs other than
  expressions are not traversed either.

  ```elixir
  Ash.Filter.reduce(expression, 0, fn
    %Ash.Query.Ref{}, count -> {:cont, count + 1}
    _other, count -> {:cont, count}
  end)
  ```
  """
  @spec reduce(term, acc, (term, acc -> {:cont | :skip | :halt, acc})) :: acc when acc: term
  def reduce(expression, acc, func) do
    {_, acc} = do_reduce(expression, acc, func)
    acc
  end

  defp do_reduce(expression, acc, func) do
    case func.(expression, acc) do
      {:cont, acc} -> reduce_inner(expression, acc, func)
      {:skip, acc} -> {:cont, acc}
      {:halt, acc} -> {:halt, acc}
    end
  end

  @compile {:inline, reduce_inner: 3}
  defp reduce_inner(expression, acc, func) do
    case expression do
      %__MODULE__{expression: expression} ->
        do_reduce(expression, acc, func)

      %BooleanExpression{left: left, right: right} ->
        reduce_pair(left, right, acc, func)

      %Not{expression: expression} ->
        do_reduce(expression, acc, func)

      %Ash.CustomExpression{expression: expression, simple_expression: simple_expression} ->
        reduce_pair(expression, simple_expression, acc, func)

      %Call{args: args} ->
        reduce_list(args, acc, func)

      %{__operator__?: true, left: left, right: right} ->
        reduce_pair(left, right, acc, func)

      %{__function__?: true, arguments: arguments} ->
        reduce_list(arguments, acc, func)

      %MapSet{} = set ->
        reduce_list(MapSet.to_list(set), acc, func)

      list when is_list(list) ->
        reduce_list(list, acc, func)

      tuple when is_tuple(tuple) ->
        reduce_list(Tuple.to_list(tuple), acc, func)

      map when is_map(map) and not is_struct(map) ->
        reduce_list(Enum.flat_map(map, fn {key, value} -> [key, value] end), acc, func)

      _ ->
        {:cont, acc}
    end
  end

  defp reduce_pair(left, right, acc, func) do
    case do_reduce(left, acc, func) do
      {:cont, acc} -> do_reduce(right, acc, func)
      halted -> halted
    end
  end

  defp reduce_list([], acc, _func), do: {:cont, acc}

  defp reduce_list([expression | rest], acc, func) do
    case do_reduce(expression, acc, func) do
      {:cont, acc} -> reduce_list(rest, acc, func)
      halted -> halted
    end
  end

  # Whether `reduce/3` goes into the expressions inside of `expression`.
  defp reduce_traverses?(%__MODULE__{}), do: true
  defp reduce_traverses?(%BooleanExpression{}), do: true
  defp reduce_traverses?(%Not{}), do: true
  defp reduce_traverses?(%Ash.CustomExpression{}), do: true
  defp reduce_traverses?(%Call{}), do: true
  defp reduce_traverses?(%MapSet{}), do: true
  defp reduce_traverses?(%{__operator__?: true}), do: true
  defp reduce_traverses?(%{__function__?: true}), do: true
  defp reduce_traverses?(value) when is_struct(value), do: false
  defp reduce_traverses?(value), do: is_list(value) or is_tuple(value) or is_map(value)

  def flat_map(%__MODULE__{expression: nil}, _) do
    []
  end

  def flat_map(%__MODULE__{expression: expression}, func) do
    flat_map(expression, func)
  end

  def flat_map(expression, func) do
    expression
    |> reduce([], fn
      %BooleanExpression{} = expression, acc -> {:cont, [func.(expression) | acc]}
      %Not{} = expression, acc -> {:cont, [func.(expression) | acc]}
      %{__operator__?: true} = expression, acc -> {:cont, [func.(expression) | acc]}
      %{__function__?: true} = expression, acc -> {:cont, [func.(expression) | acc]}
      %Ash.CustomExpression{}, acc -> {:cont, acc}
      %Call{}, acc -> {:cont, acc}
      %MapSet{}, acc -> {:cont, acc}
      value, acc when is_list(value) or is_tuple(value) -> {:cont, acc}
      value, acc when is_map(value) and not is_struct(value) -> {:cont, [func.(value) | acc]}
      other, acc -> {:skip, [func.(other) | acc]}
    end)
    |> Enum.reverse()
    |> Enum.concat()
  end

  @doc false
  def update_aggregates(filter, resource, mapper, nested_path, parent_paths) do
    {filter, _cache} =
      do_update_aggregates(filter, resource, mapper, nested_path, parent_paths, %{})

    filter
  end

  # `cache` holds the result for each calculation visited so far, because a calculation can be
  # reached through many others (see `calculation_refs/4`).
  defp do_update_aggregates(
         %__MODULE__{expression: expression} = filter,
         resource,
         mapper,
         nested_path,
         parent_paths,
         cache
       ) do
    {expression, cache} =
      do_update_aggregates(expression, resource, mapper, nested_path, parent_paths, cache)

    {%{filter | expression: expression}, cache}
  end

  defp do_update_aggregates(expression, resource, mapper, nested_path, parent_paths, cache) do
    case expression do
      {key, value} when is_atom(key) ->
        {value, cache} =
          do_update_aggregates(value, resource, mapper, nested_path, parent_paths, cache)

        {{key, value}, cache}

      %Ash.Query.Exists{expr: expr, path: path, at_path: at_path} = exists ->
        related = Ash.Resource.Info.related(resource, nested_path)

        {expr, cache} =
          do_update_aggregates(
            expr,
            related,
            mapper,
            at_path ++ path,
            [
              {related, nested_path} | parent_paths
            ],
            cache
          )

        {%{exists | expr: expr}, cache}

      %Ash.Query.Parent{expr: expr} = exists ->
        {resource, parent_path} = Enum.at(parent_paths, 0) || []

        {expr, cache} =
          do_update_aggregates(
            expr,
            resource,
            mapper,
            parent_path,
            Enum.drop(parent_paths, 1),
            cache
          )

        {%{exists | expr: expr}, cache}

      %Not{expression: expression} = not_expr ->
        {expression, cache} =
          do_update_aggregates(expression, resource, mapper, nested_path, parent_paths, cache)

        {%{not_expr | expression: expression}, cache}

      %BooleanExpression{left: left, right: right} = expression ->
        {left, cache} =
          do_update_aggregates(left, resource, mapper, nested_path, parent_paths, cache)

        {right, cache} =
          do_update_aggregates(right, resource, mapper, nested_path, parent_paths, cache)

        {%{expression | left: left, right: right}, cache}

      %{__operator__?: true, left: left, right: right} = op ->
        {left, cache} =
          do_update_aggregates(left, resource, mapper, nested_path, parent_paths, cache)

        {right, cache} =
          do_update_aggregates(right, resource, mapper, nested_path, parent_paths, cache)

        {%{op | left: left, right: right}, cache}

      %{__function__?: true, arguments: args} = func ->
        {args, cache} =
          Enum.map_reduce(
            args,
            cache,
            &do_update_aggregates(&1, resource, mapper, nested_path, parent_paths, &2)
          )

        {%{func | arguments: args}, cache}

      %Ref{attribute: %Aggregate{} = agg} = ref ->
        {%{
           ref
           | attribute:
               mapper.(
                 agg,
                 %{ref | relationship_path: nested_path ++ ref.relationship_path},
                 Enum.map(parent_paths, &elem(&1, 0))
               )
         }, cache}

      %Ref{attribute: %Calculation{module: module} = calc} = ref ->
        if Ash.Resource.Calculation.has_expression?(module) do
          nested_path = nested_path ++ ref.relationship_path
          bucket = {ref.resource, calc.name}
          key = {ref.resource, calc, resource, nested_path, parent_paths}
          entries = Map.get(cache, bucket, [])

          case Enum.find(entries, fn {entry_key, _} -> entry_key === key end) do
            {_, nil} ->
              {ref, cache}

            {_, calc} ->
              {%{ref | attribute: calc}, cache}

            nil ->
              {new_calc, cache} =
                update_calculation_aggregates(
                  calc,
                  ref.resource,
                  resource,
                  mapper,
                  nested_path,
                  parent_paths,
                  cache
                )

              cache = Map.update(cache, bucket, [{key, new_calc}], &[{key, new_calc} | &1])

              if new_calc do
                {%{ref | attribute: new_calc}, cache}
              else
                {ref, cache}
              end
          end
        else
          {ref, cache}
        end

      list when is_list(list) ->
        Enum.map_reduce(
          list,
          cache,
          &do_update_aggregates(&1, resource, mapper, nested_path, parent_paths, &2)
        )

      map when is_map(map) and not is_struct(map) ->
        {keys, values} = Enum.unzip(map)

        {keys, cache} =
          do_update_aggregates(keys, resource, mapper, nested_path, parent_paths, cache)

        {values, cache} =
          do_update_aggregates(values, resource, mapper, nested_path, parent_paths, cache)

        {Map.new(Enum.zip(keys, values)), cache}

      %Ash.CustomExpression{expression: expression, simple_expression: simple} = custom ->
        {expression, cache} =
          do_update_aggregates(expression, resource, mapper, nested_path, parent_paths, cache)

        {simple, cache} =
          do_update_aggregates(simple, resource, mapper, nested_path, parent_paths, cache)

        {%{custom | expression: expression, simple_expression: simple}, cache}

      other ->
        {other, cache}
    end
  end

  defp update_calculation_aggregates(
         %Calculation{module: module, opts: opts, context: context} = calc,
         calc_resource,
         resource,
         mapper,
         nested_path,
         parent_paths,
         cache
       ) do
    expr =
      module
      |> Ash.Resource.Calculation.expression(opts, context)
      |> Ash.Expr.fill_template(
        actor: context.actor,
        tenant: context.tenant,
        args: context.arguments,
        context: context.source_context
      )

    case hydrate_refs(expr, %{resource: calc_resource, public?: false}) do
      {:ok, expr} ->
        {new_expr, cache} =
          do_update_aggregates(expr, resource, mapper, nested_path, parent_paths, cache)

        {%{calc | module: Ash.Resource.Calculation.Expression, opts: [expr: new_expr]}, cache}

      _ ->
        {nil, cache}
    end
  end

  def run_other_data_layer_filters(domain, resource, %{expression: expression} = filter, tenant) do
    case do_run_other_data_layer_filters(expression, domain, resource, tenant) do
      {:ok, new_expression} -> {:ok, %{filter | expression: new_expression}}
      {:error, error} -> {:error, error}
    end
  end

  def run_other_data_layer_filters(_, _, filter, _tenant) when filter in [nil, true, false],
    do: {:ok, filter}

  defp do_run_other_data_layer_filters(
         %BooleanExpression{op: op, left: left, right: right},
         domain,
         resource,
         tenant
       ) do
    left_result = do_run_other_data_layer_filters(left, domain, resource, tenant)
    right_result = do_run_other_data_layer_filters(right, domain, resource, tenant)

    case {left_result, right_result} do
      {{:ok, left}, {:ok, right}} ->
        {:ok, BooleanExpression.optimized_new(op, left, right)}

      {{:error, error}, _} ->
        {:error, error}

      {_, {:error, error}} ->
        {:error, error}
    end
  end

  defp do_run_other_data_layer_filters(%Not{expression: expression}, domain, resource, tenant) do
    case do_run_other_data_layer_filters(expression, domain, resource, tenant) do
      {:ok, expr} -> {:ok, Not.new(expr)}
      {:error, error} -> {:error, error}
    end
  end

  defp do_run_other_data_layer_filters(
         %Ash.Query.Exists{path: path, expr: expr, at_path: at_path} = exists,
         domain,
         resource,
         tenant
       ) do
    case shortest_path_to_changed_data_layer(resource, at_path ++ path) do
      {:ok, shortest_path} ->
        relationship = Ash.Resource.Info.relationship(resource, shortest_path)
        related = relationship.destination

        expr =
          move_to_relationship_path(expr, Enum.drop(at_path ++ path, Enum.count(shortest_path)))

        read_action =
          relationship.read_action ||
            Ash.Resource.Info.primary_action!(relationship.destination, :read).name

        query =
          related
          |> Ash.Query.do_filter(expr)
          |> Ash.Query.set_context(relationship.context)
          |> Ash.Query.set_tenant(tenant)
          |> Map.put(:domain, domain)
          |> Ash.Query.set_context(%{private: %{internal?: true}})
          |> Ash.Query.for_read(read_action, relationship_read_action_arguments(relationship))

        case Ash.Actions.Read.unpaginated_read(query, nil, authorize?: false) do
          {:ok, data} ->
            records_to_expression(data, relationship, :lists.droplast(shortest_path))

          {:error, error} ->
            {:error, error}
        end

      :error ->
        {:ok, exists}
    end
  end

  defp do_run_other_data_layer_filters(%{__predicate__?: _} = predicate, domain, resource, tenant) do
    predicate
    |> relationship_paths()
    |> filter_paths_that_change_data_layers(resource)
    |> Enum.find_value(fn path ->
      case split_expression_by_relationship_path(predicate, path) do
        {nil, _} ->
          nil

        {for_path, nil} ->
          {path, for_path}
      end
    end)
    |> case do
      nil ->
        {:ok, predicate}

      {path, new_predicate} ->
        relationship = Ash.Resource.Info.relationship(resource, path)

        fetch_related_data(resource, path, new_predicate, domain, relationship, tenant)
    end
  end

  defp do_run_other_data_layer_filters(other, _domain, _resource, _data), do: {:ok, other}

  defp split_expression_by_relationship_path(%__MODULE__{expression: expression}, path) do
    split_expression_by_relationship_path(expression, path)
  end

  defp split_expression_by_relationship_path(
         %BooleanExpression{op: op, left: left, right: right},
         path
       ) do
    {new_for_path_left, new_without_path_left} = split_expression_by_relationship_path(left, path)

    {new_for_path_right, new_without_path_right} =
      split_expression_by_relationship_path(right, path)

    {BooleanExpression.optimized_new(op, new_for_path_left, new_for_path_right),
     BooleanExpression.optimized_new(op, new_without_path_left, new_without_path_right)}
  end

  defp split_expression_by_relationship_path(%Not{expression: expression}, path) do
    {new_for_path, new_without_path} = split_expression_by_relationship_path(expression, path)
    {Not.new(new_for_path), Not.new(new_without_path)}
  end

  defp split_expression_by_relationship_path(
         %{
           __predicate__?: _,
           left: left,
           right: right
         } = predicate,
         path
       ) do
    refs = list_refs([left, right])

    if Enum.any?(refs, &List.starts_with?(&1.relationship_path, path)) do
      if Enum.all?(refs, &List.starts_with?(&1.relationship_path, path)) do
        {scope_refs(predicate, path), nil}
      else
        {scope_refs(predicate, path), predicate}
      end
    else
      {nil, predicate}
    end
  end

  defp split_expression_by_relationship_path(
         %{__predicate__?: _, arguments: args} = predicate,
         path
       ) do
    refs = list_refs(args)

    if Enum.any?(refs, &List.starts_with?(&1.relationship_path, path)) do
      if Enum.all?(refs, &List.starts_with?(&1.relationship_path, path)) do
        {scope_refs(predicate, path), nil}
      else
        {scope_refs(predicate, path), predicate}
      end
    else
      {nil, predicate}
    end
  end

  defp scope_refs(%BooleanExpression{left: left, right: right} = expr, path) do
    %{expr | left: scope_refs(left, path), right: scope_refs(right, path)}
  end

  defp scope_refs(%Not{expression: expression} = expr, path) do
    %{expr | expression: scope_refs(expression, path)}
  end

  defp scope_refs(%{__predicate__?: _, left: left, right: right} = pred, path) do
    %{pred | left: scope_refs(left, path), right: scope_refs(right, path)}
  end

  defp scope_refs(%{__predicate__?: _, arguments: arguments} = pred, path) do
    %{pred | args: Enum.map(arguments, &scope_refs(&1, path))}
  end

  defp scope_refs({key, value}, path) do
    {key, scope_refs(value, path)}
  end

  defp scope_refs(%Ref{relationship_path: ref_path} = ref, path) do
    if List.starts_with?(ref_path, path) do
      %{ref | relationship_path: Enum.drop(ref_path, Enum.count(path))}
    else
      ref
    end
  end

  defp scope_refs(other, _), do: other

  def prefix_refs(%BooleanExpression{left: left, right: right} = expr, path) do
    %{expr | left: prefix_refs(left, path), right: prefix_refs(right, path)}
  end

  def prefix_refs(%Not{expression: expression} = expr, path) do
    %{expr | expression: prefix_refs(expression, path)}
  end

  def prefix_refs(%{__predicate__?: _, left: left, right: right} = pred, path) do
    %{pred | left: prefix_refs(left, path), right: prefix_refs(right, path)}
  end

  def prefix_refs(%{__predicate__?: _, argsuments: arguments} = pred, path) do
    %{pred | args: Enum.map(arguments, &prefix_refs(&1, path))}
  end

  def prefix_refs(%Ref{relationship_path: ref_path} = ref, path) do
    if List.starts_with?(ref_path, path) do
      %{ref | relationship_path: path ++ ref_path}
    else
      ref
    end
  end

  def prefix_refs(other, _), do: other

  defp fetch_related_data(
         resource,
         path,
         new_predicate,
         domain,
         %{type: :many_to_many, join_relationship: join_relationship, through: through} =
           relationship,
         tenant
       ) do
    if Ash.DataLayer.data_layer(through) == Ash.DataLayer.data_layer(resource) &&
         Ash.DataLayer.data_layer_can?(resource, {:join, through}) do
      filter = %__MODULE__{
        resource: relationship.destination,
        expression: new_predicate
      }

      relationship.destination
      |> Ash.Query.new(domain: domain)
      |> Ash.Query.do_filter(filter)
      |> filter_related_in(
        relationship,
        :lists.droplast(path) ++ [join_relationship],
        domain,
        tenant
      )
    else
      filter = %__MODULE__{
        resource: through,
        expression: new_predicate
      }

      relationship.destination
      |> Ash.Query.new(domain: Ash.Filter.ShadowDomain)
      |> Ash.Query.do_filter(filter)
      |> Ash.Query.do_filter(relationship.filter, parent_stack: [relationship.source])
      |> Ash.Query.sort(relationship.sort, prepend?: true)
      |> Ash.Query.set_context(relationship.context)
      |> Ash.Query.set_context(%{private: %{internal?: true}})
      |> Ash.Query.for_read(
        relationship.read_action ||
          Ash.Resource.Info.primary_action!(relationship.destination, :read).name,
        relationship_read_action_arguments(relationship)
      )
      |> Ash.Actions.Read.unpaginated_read(nil, authorize?: false)
      |> case do
        {:ok, results} ->
          relationship.through
          |> Ash.Query.new(domain: domain)
          |> Ash.Query.do_filter([
            {relationship.destination_attribute_on_join_resource,
             in: Enum.map(results, &Map.get(&1, relationship.destination_attribute))}
          ])
          |> filter_related_in(
            Ash.Resource.Info.relationship(resource, join_relationship),
            :lists.droplast(path),
            domain,
            tenant
          )

        {:error, error} ->
          {:error, error}
      end
    end
  end

  defp fetch_related_data(
         _resource,
         path,
         new_predicate,
         domain,
         relationship,
         tenant
       ) do
    filter = %__MODULE__{
      resource: relationship.destination,
      expression: new_predicate
    }

    relationship.destination
    |> Ash.Query.new(domain: domain)
    |> Ash.Query.do_filter(filter)
    |> Ash.Query.do_filter(relationship.filter, parent_stack: [relationship.source])
    |> Ash.Query.sort(relationship.sort, prepend?: true)
    |> Ash.Query.set_context(relationship.context)
    |> Ash.Query.set_context(%{private: %{internal?: true, authorize?: false}})
    |> filter_related_in(relationship, :lists.droplast(path), domain, tenant)
  end

  defp filter_related_in(
         query,
         relationship,
         path,
         _domain,
         tenant
       ) do
    query =
      query
      |> Ash.Query.set_tenant(tenant)
      |> Ash.Query.for_read(
        relationship.read_action ||
          Ash.Resource.Info.primary_action!(relationship.destination, :read).name,
        relationship_read_action_arguments(relationship)
      )

    case Ash.Actions.Read.unpaginated_read(query, nil, authorize?: false) do
      {:ok, data} ->
        records_to_expression(
          data,
          relationship,
          path
        )

      {:error, error} ->
        {:error, error}
    end
  end

  defp records_to_expression([], _, _), do: {:ok, false}

  defp records_to_expression(_, %{no_attributes?: true}, _), do: {:ok, true}

  defp records_to_expression([single_record], %{type: :many_to_many} = relationship, path) do
    Ash.Query.Operator.new(
      Eq,
      %Ref{
        relationship_path: path ++ [relationship.join_relationship],
        resource: relationship.through,
        attribute:
          Ash.Resource.Info.attribute(
            relationship.through,
            relationship.destination_attribute_on_join_resource
          )
      },
      Map.get(single_record, relationship.destination_attribute)
    )
  end

  defp records_to_expression([single_record], relationship, path) do
    Ash.Query.Operator.new(
      Eq,
      %Ref{
        relationship_path: path,
        resource: relationship.source,
        attribute: Ash.Resource.Info.attribute(relationship.source, relationship.source_attribute)
      },
      Map.get(single_record, relationship.destination_attribute)
    )
  end

  defp records_to_expression(records, relationship, path) do
    Enum.reduce_while(records, {:ok, nil}, fn record, {:ok, expression} ->
      case records_to_expression([record], relationship, path) do
        {:ok, operator} ->
          if is_nil(expression) do
            {:cont, {:ok, operator}}
          else
            {:cont, {:ok, BooleanExpression.optimized_new(:or, expression, operator)}}
          end

        {:error, error} ->
          {:halt, {:error, error}}
      end
    end)
  end

  defp filter_paths_that_change_data_layers(paths, resource, acc \\ [])
  defp filter_paths_that_change_data_layers([], _resource, acc), do: acc

  defp filter_paths_that_change_data_layers([path | rest], resource, acc) do
    case shortest_path_to_changed_data_layer(resource, path) do
      {:ok, path} ->
        new_rest = Enum.reject(rest, &List.starts_with?(&1, path))
        filter_paths_that_change_data_layers(new_rest, resource, [path | acc])

      :error ->
        filter_paths_that_change_data_layers(rest, resource, acc)
    end
  end

  defp shortest_path_to_changed_data_layer(resource, path, acc \\ [])
  defp shortest_path_to_changed_data_layer(_resource, [], _acc), do: :error

  defp shortest_path_to_changed_data_layer(resource, [relationship | rest], acc) do
    relationship = Ash.Resource.Info.relationship(resource, relationship)

    if relationship.type == :many_to_many do
      if Ash.DataLayer.data_layer_can?(resource, {:join, relationship.through}) do
        shortest_path_to_changed_data_layer(relationship.destination, rest, [
          relationship.name | acc
        ])
      else
        {:ok, Enum.reverse([relationship.name | acc])}
      end
    else
      if Ash.DataLayer.data_layer_can?(resource, {:join, relationship.destination}) do
        shortest_path_to_changed_data_layer(relationship.destination, rest, [
          relationship.name | acc
        ])
      else
        {:ok, Enum.reverse([relationship.name | acc])}
      end
    end
  end

  def relationship_paths(
        filter_or_expression,
        include_exists? \\ false,
        with_refs? \\ false,
        expand_aggregates? \\ false
      )

  def relationship_paths(nil, _, _, _), do: []
  def relationship_paths(%__MODULE__{expression: nil}, _, _, _), do: []

  def relationship_paths(
        %__MODULE__{expression: expression},
        include_exists?,
        with_refs?,
        expand_aggregates?
      ),
      do: relationship_paths(expression, include_exists?, with_refs?, expand_aggregates?)

  def relationship_paths(expression, include_exists?, with_refs?, expand_aggregates?) do
    {paths, _cache} =
      do_relationship_paths(expression, include_exists?, with_refs?, expand_aggregates?, %{})

    paths =
      paths
      |> List.wrap()
      |> List.flatten()

    if with_refs? do
      paths
      |> Enum.group_by(&elem(&1, 0), &elem(&1, 1))
      |> Map.new(fn {key, values} ->
        {key, Enum.uniq(values)}
      end)
    else
      paths
      |> Enum.uniq()
      |> Enum.map(fn {path} -> path end)
    end
  end

  # `cache` holds the paths inside of each calculation visited so far (see
  # `calculation_relationship_paths/5`).
  defp do_relationship_paths(expression, include_exists?, with_refs?, expand_aggregates?, cache) do
    {paths, cache} =
      reduce(expression, {[], cache}, fn
        expression, {paths, cache}
        when is_struct(expression, Ref) or is_struct(expression, Ash.Query.Exists) ->
          {new_paths, cache} =
            relationship_paths_node(
              expression,
              include_exists?,
              with_refs?,
              expand_aggregates?,
              cache
            )

          {:skip, {Enum.reverse(List.flatten(new_paths), paths), cache}}

        %Call{}, acc ->
          {:skip, acc}

        %MapSet{}, acc ->
          {:skip, acc}

        tuple, acc when is_tuple(tuple) and not is_atom(elem(tuple, 0)) ->
          {:skip, acc}

        _expression, acc ->
          {:cont, acc}
      end)

    {Enum.reverse(paths), cache}
  end

  defp relationship_paths_node(
         %Ref{
           relationship_path: path,
           attribute: %Ash.Query.Calculation{module: module}
         } = ref,
         include_exists?,
         with_references?,
         expand_aggregates?,
         cache
       ) do
    path_and_ref =
      if with_references? do
        {path, ref}
      else
        {path}
      end

    if Ash.Resource.Calculation.has_expression?(module) do
      case calculation_relationship_paths(
             ref,
             include_exists?,
             with_references?,
             expand_aggregates?,
             cache
           ) do
        {:ok, nested, cache} ->
          # This validation needs to be added back in at some point
          # it was removed because we currently can't tell the difference between relationship paths
          # that appear inside of the path to `exists`, i.e `exists(to_many, ....)`.
          # nested
          # |> Enum.map(fn
          #   {nested_path, _ref} ->
          #     nested_path

          #   {nested_path} ->
          #     nested_path
          # end)
          # |> Enum.find(fn path ->
          #   not to_one_path?(path, resource)
          # end)
          # |> case do
          #   nil ->
          #     :ok

          #   path ->
          # raise """
          # Only to-one relationship references are allowed in a calculation reference paths.
          # Got: #{inspect(Enum.join(path, "."))} in #{inspect(ref)}

          # To extract a single value from a to_many relationship or path that includes a
          # to_many relationship, use a `first` aggregate.
          # """
          # end

          nested =
            Enum.map(nested, fn
              {nested_path, ref} ->
                {path ++ nested_path, ref}

              {nested_path} ->
                {path ++ nested_path}
            end)

          {[path_and_ref | nested], cache}

        {:error, cache} ->
          {[path_and_ref], cache}
      end
    else
      {[path_and_ref], cache}
    end
  end

  defp relationship_paths_node(
         %Ref{
           relationship_path: path,
           attribute: %Ash.Query.Aggregate{} = aggregate
         } = ref,
         include_exists?,
         with_refs?,
         true,
         cache
       ) do
    this_agg_ref =
      if with_refs? do
        {path, ref}
      else
        {path}
      end

    {agg_refs, cache} = aggregate_refs(path, aggregate, include_exists?, with_refs?, cache)
    {[this_agg_ref | agg_refs], cache}
  end

  defp relationship_paths_node(%Ref{relationship_path: path} = ref, _, true, _, cache) do
    {[{path, ref}], cache}
  end

  defp relationship_paths_node(%Ref{relationship_path: path}, _, false, _, cache) do
    {[{path}], cache}
  end

  defp relationship_paths_node(
         %Ash.Query.Exists{at_path: at_path, related?: related?, expr: expression},
         false,
         with_refs?,
         expand_aggregates?,
         cache
       ) do
    {if related? && !with_refs? do
       [{at_path}]
     else
       []
     end
     |> Kernel.++(
       parent_relationship_paths(
         expression,
         at_path,
         false,
         with_refs?,
         expand_aggregates?,
         cache
       )
     ), cache}
  end

  defp relationship_paths_node(
         %Ash.Query.Exists{
           path: path,
           expr: expression,
           at_path: at_path,
           related?: related?
         },
         include_exists?,
         false,
         expand_aggregates?,
         cache
       ) do
    if related? do
      {paths, cache} =
        do_relationship_paths(expression, include_exists?, false, expand_aggregates?, cache)

      {paths
       |> List.flatten()
       |> Enum.flat_map(fn {rel_path} ->
         [{at_path ++ path ++ rel_path}]
       end)
       |> then(&[{at_path} | &1])
       |> Kernel.++(
         parent_relationship_paths(
           expression,
           at_path,
           include_exists?,
           false,
           expand_aggregates?,
           cache
         )
       ), cache}
    else
      {[], cache}
    end
  end

  defp relationship_paths_node(
         %Ash.Query.Exists{
           path: path,
           expr: expression,
           at_path: at_path,
           related?: related?
         },
         include_exists?,
         true,
         expand_aggregates?,
         cache
       ) do
    if related? do
      {paths, cache} =
        do_relationship_paths(expression, include_exists?, true, expand_aggregates?, cache)

      {paths
       |> List.flatten()
       |> Enum.flat_map(fn {rel_path, ref} ->
         [{at_path ++ path ++ rel_path, ref}]
       end)
       |> Kernel.++(
         parent_relationship_paths(
           expression,
           at_path,
           include_exists?,
           true,
           expand_aggregates?,
           cache
         )
       ), cache}
    else
      {[], cache}
    end
  end

  # The paths inside of the expression of the calculation of `ref`, relative to `ref`. They are
  # cached, deduplicated, and found by comparing with `===`, for the reasons given in
  # `calculation_refs/4`.
  defp calculation_relationship_paths(
         %Ref{resource: resource, attribute: %Ash.Query.Calculation{} = calc},
         include_exists?,
         with_references?,
         expand_aggregates?,
         cache
       ) do
    bucket = {resource, calc.name}
    key = {resource, calc}
    entries = Map.get(cache, bucket, [])

    case Enum.find(entries, fn {entry_key, _} -> entry_key === key end) do
      {_, nil} ->
        {:error, cache}

      {_, nested} ->
        {:ok, nested, cache}

      nil ->
        expression = Ash.Resource.Calculation.expression(calc.module, calc.opts, calc.context)

        {nested, cache} =
          case hydrate_refs(expression, %{
                 resource: resource,
                 relationship_path: [],
                 public?: false
               }) do
            {:ok, expression} ->
              {nested, cache} =
                do_relationship_paths(
                  expression,
                  include_exists?,
                  with_references?,
                  expand_aggregates?,
                  cache
                )

              {nested |> List.wrap() |> List.flatten() |> Enum.uniq(), cache}

            _ ->
              {nil, cache}
          end

        cache = Map.update(cache, bucket, [{key, nested}], &[{key, nested} | &1])

        if nested do
          {:ok, nested, cache}
        else
          {:error, cache}
        end
    end
  end

  defp aggregate_refs(path, aggregate, include_exists?, with_refs?, cache) do
    {query_rel_paths, cache} =
      if aggregate.related? && aggregate.query && aggregate.query.filter do
        do_relationship_paths(aggregate.query.filter, include_exists?, with_refs?, true, cache)
      else
        {[], cache}
      end

    {paths, cache} =
      if aggregate.field do
        related = Ash.Resource.Info.related(aggregate.resource, aggregate.relationship_path)

        field_ref =
          case aggregate.field do
            field when is_atom(field) ->
              Ash.Resource.Info.field(related, aggregate.field)

            field ->
              field
          end

        field_ref = field_to_ref(related, field_ref)

        {field_paths, cache} =
          do_relationship_paths(field_ref, include_exists?, with_refs?, true, cache)

        {query_rel_paths ++ field_paths, cache}
      else
        {query_rel_paths, cache}
      end

    {Enum.map(paths, fn
       {agg_path} ->
         {path ++ aggregate.relationship_path ++ agg_path}

       {agg_path, ref} ->
         {path ++ aggregate.relationship_path ++ agg_path,
          %{
            ref
            | relationship_path: path ++ aggregate.relationship_path ++ ref.relationship_path,
              input?: true
          }}
     end), cache}
  end

  defp field_to_ref(resource, %Ash.Resource.Attribute{} = attr) do
    %Ref{
      resource: resource,
      attribute: attr,
      relationship_path: []
    }
  end

  defp field_to_ref(resource, %Ash.Resource.Aggregate{} = aggregate) do
    related = Ash.Resource.Info.related(resource, aggregate.relationship_path)

    read_action =
      aggregate.read_action || Ash.Resource.Info.primary_action!(related, :read).name

    with %{valid?: true} = aggregate_query <- Ash.Query.for_read(related, read_action),
         %{valid?: true} = aggregate_query <-
           Ash.Query.Aggregate.build_query(
             aggregate_query,
             resource,
             filter: aggregate.filter,
             sort: aggregate.sort
           ) do
      case Aggregate.new(
             resource,
             aggregate.name,
             aggregate.kind,
             agg_name: aggregate.name,
             path: aggregate.relationship_path,
             query: aggregate_query,
             field: aggregate.field,
             default: aggregate.default,
             filterable?: aggregate.filterable?,
             type: aggregate.type,
             constraints: aggregate.constraints,
             include_nil?: aggregate.include_nil?,
             implementation: aggregate.implementation,
             uniq?: aggregate.uniq?,
             read_action: read_action,
             authorize?: aggregate.authorize?,
             multitenancy: aggregate.multitenancy,
             join_filters: Map.new(aggregate.join_filters, &{&1.relationship_path, &1.filter})
           ) do
        {:ok, query_aggregate} ->
          query_aggregate = %{query_aggregate | load: aggregate.name}
          field_to_ref(resource, query_aggregate)

        {:error, error} ->
          raise "Could not construct aggregate #{inspect(aggregate)}: #{inspect(error)}"
      end
    else
      %{errors: errors} ->
        raise "Could not construct aggregate #{inspect(aggregate)}: #{inspect(errors)}"
    end
  end

  defp field_to_ref(resource, %Ash.Resource.Calculation{} = calc) do
    case Calculation.from_resource_calculation(resource, calc) do
      {:ok, calc} ->
        calc = %{calc | load: calc.name}
        field_to_ref(resource, calc)

      {:error, error} ->
        raise "Could not construct calculation #{inspect(calc)}: #{inspect(error)}"
    end
  end

  defp field_to_ref(resource, field) do
    %Ref{
      resource: resource,
      attribute: field,
      relationship_path: []
    }
  end

  defp parent_relationship_paths(
         expression,
         at_path,
         include_exists?,
         with_refs?,
         expand_aggregates?,
         cache
       ) do
    expression
    |> flat_map(fn
      %Ash.Query.Parent{expr: expr} ->
        {paths, _cache} =
          do_relationship_paths(expr, include_exists?, with_refs?, expand_aggregates?, cache)

        paths
        |> Enum.flat_map(fn
          {rel_path, ref} ->
            [{at_path ++ rel_path, ref}]

          {rel_path} ->
            [{at_path ++ rel_path}]
        end)

      _ ->
        []
    end)
  end

  @doc false
  def embed_predicates(nil), do: nil

  def embed_predicates(%__MODULE__{expression: expression} = filter) do
    %{filter | expression: embed_predicates(expression)}
  end

  def embed_predicates(%Not{expression: expression} = not_expr) do
    %{not_expr | expression: embed_predicates(expression)}
  end

  def embed_predicates(%BooleanExpression{left: left, right: right} = expr) do
    %{expr | left: embed_predicates(left), right: embed_predicates(right)}
  end

  def embed_predicates(%Call{args: args} = call) do
    %{call | args: embed_predicates(args)}
  end

  def embed_predicates(%{__predicate__?: true} = pred) do
    %{pred | embedded?: true}
  end

  def embed_predicates(list) when is_list(list) do
    Enum.map(list, &embed_predicates(&1))
  end

  def embed_predicates(other), do: other

  def list_refs(
        expression,
        no_longer_simple? \\ false,
        in_an_eq? \\ false,
        expand_calculations? \\ false,
        expand_get_path? \\ false
      ) do
    {refs, _cache} =
      do_list_refs(
        expression,
        no_longer_simple?,
        in_an_eq?,
        expand_calculations?,
        expand_get_path?,
        %{}
      )

    refs
    |> Enum.uniq()
    |> Enum.reject(& &1.combinations?)
  end

  # `cache` holds the refs inside of each calculation expanded so far (see `calculation_refs/4`).
  defp do_list_refs(
         list,
         no_longer_simple?,
         in_an_eq?,
         expand_calculations?,
         expand_get_path?,
         cache
       )
       when is_list(list) do
    Enum.flat_map_reduce(
      list,
      cache,
      &do_list_refs(&1, no_longer_simple?, in_an_eq?, expand_calculations?, expand_get_path?, &2)
    )
  end

  defp do_list_refs(
         {key, value},
         no_longer_simple?,
         in_an_eq?,
         expand_calculations?,
         expand_get_path?,
         cache
       )
       when is_atom(key),
       do:
         do_list_refs(
           value,
           no_longer_simple?,
           in_an_eq?,
           expand_calculations?,
           expand_get_path?,
           cache
         )

  defp do_list_refs(
         %__MODULE__{expression: expression},
         no_longer_simple?,
         in_an_eq?,
         expand_calculations?,
         expand_get_path?,
         cache
       ) do
    do_list_refs(
      expression,
      no_longer_simple?,
      in_an_eq?,
      expand_calculations?,
      expand_get_path?,
      cache
    )
  end

  defp do_list_refs(
         expression,
         no_longer_simple?,
         in_an_eq?,
         expand_calculations?,
         expand_get_path?,
         cache
       ) do
    case expression do
      %Call{name: :get_path, args: [%Ref{} = ref, path]} when expand_get_path? == true ->
        expand_get_path_refs(ref, path, expand_calculations?, cache)

      %Ash.Query.Function.GetPath{arguments: [%Ref{} = ref, path]}
      when expand_get_path? == true ->
        expand_get_path_refs(ref, path, expand_calculations?, cache)

      %BooleanExpression{left: left, right: right, op: op} ->
        no_longer_simple? = no_longer_simple? || op == :or

        {left_refs, cache} =
          do_list_refs(
            left,
            no_longer_simple?,
            false,
            expand_calculations?,
            expand_get_path?,
            cache
          )

        {right_refs, cache} =
          do_list_refs(
            right,
            no_longer_simple?,
            false,
            expand_calculations?,
            expand_get_path?,
            cache
          )

        {left_refs ++ right_refs, cache}

      %Not{expression: not_expr} ->
        do_list_refs(not_expr, true, false, expand_calculations?, expand_get_path?, cache)

      %struct{__predicate__?: _, left: left, right: right} ->
        in_an_eq? = struct == Ash.Query.Operator.Eq

        {left_refs, cache} =
          do_list_refs(
            left,
            no_longer_simple?,
            in_an_eq?,
            expand_calculations?,
            expand_get_path?,
            cache
          )

        {right_refs, cache} =
          do_list_refs(
            right,
            no_longer_simple?,
            in_an_eq?,
            expand_calculations?,
            expand_get_path?,
            cache
          )

        {left_refs ++ right_refs, cache}

      %Ash.CustomExpression{expression: expression} ->
        do_list_refs(
          expression,
          no_longer_simple?,
          false,
          expand_calculations?,
          expand_get_path?,
          cache
        )

      %{__predicate__?: _, arguments: args} ->
        Enum.flat_map_reduce(
          args,
          cache,
          &do_list_refs(&1, true, false, expand_calculations?, expand_get_path?, &2)
        )

      value when is_map(value) and not is_struct(value) ->
        Enum.flat_map_reduce(value, cache, fn {key, value}, cache ->
          {key_refs, cache} =
            do_list_refs(key, true, false, expand_calculations?, expand_get_path?, cache)

          {value_refs, cache} =
            do_list_refs(value, true, false, expand_calculations?, expand_get_path?, cache)

          {key_refs ++ value_refs, cache}
        end)

      %Ash.Query.Exists{related?: false} ->
        {[], cache}

      %Ash.Query.Exists{at_path: at_path, path: path, expr: expr} ->
        parent_refs_inside_of_exists =
          flat_map(expr, fn
            %Ash.Query.Parent{expr: expr} ->
              {refs, _cache} =
                do_list_refs(expr, true, false, expand_calculations?, expand_get_path?, cache)

              Enum.map(refs, &%{&1 | relationship_path: at_path ++ &1.relationship_path})

            _ ->
              []
          end)

        {refs, cache} =
          do_list_refs(expr, true, false, expand_calculations?, expand_get_path?, cache)

        {refs
         |> Enum.map(&%{&1 | relationship_path: at_path ++ path ++ &1.relationship_path})
         |> Enum.concat(parent_refs_inside_of_exists), cache}

      %Call{args: args, relationship_path: relationship_path} ->
        {refs, cache} =
          Enum.flat_map_reduce(
            args,
            cache,
            &do_list_refs(&1, true, false, expand_calculations?, expand_get_path?, &2)
          )

        {Enum.map(refs, &%{&1 | relationship_path: relationship_path ++ &1.relationship_path}),
         cache}

      %Ref{
        attribute: %Calculation{module: module},
        relationship_path: calc_relationship_path
      } = ref ->
        if expand_calculations? && Ash.Resource.Calculation.has_expression?(module) do
          case calculation_refs(ref, expand_calculations?, expand_get_path?, cache) do
            {:ok, nested_refs, cache} ->
              nested_refs =
                Enum.map(nested_refs, fn ref ->
                  %{ref | relationship_path: calc_relationship_path ++ ref.relationship_path}
                end)

              {[%{ref | simple_equality?: !no_longer_simple? && in_an_eq?} | nested_refs], cache}

            {:error, cache} ->
              {[%{ref | simple_equality?: !no_longer_simple? && in_an_eq?}], cache}
          end
        else
          {[%{ref | simple_equality?: !no_longer_simple? && in_an_eq?}], cache}
        end

      %Ref{} = ref ->
        {[%{ref | simple_equality?: !no_longer_simple? && in_an_eq?}], cache}

      _ ->
        {[], cache}
    end
  end

  # The refs inside of the expression of the calculation of `ref`, relative to `ref`.
  #
  # An expression calculation can reference other calculations, and when it was expanded (see
  # `Ash.Actions.Read.add_calc_context_to_filter_cached/9`) its expression contains them, and so on.
  # A calculation referenced from several places is listed once per path to it, so this is cached
  # in `cache`. Only the first occurrence of each ref matters (refs are deduplicated), so the cached
  # refs are deduplicated, which keeps them as small as the number of distinct refs.
  #
  # Entries are grouped by a small bucket key and found by comparing the calculation with `===`,
  # instead of hashing it, because an expanded calculation can be large, while references to the
  # same calculation usually share the same term, which compares equal immediately.
  defp calculation_refs(
         %Ref{attribute: %Calculation{} = calc, resource: resource},
         expand_calculations?,
         expand_get_path?,
         cache
       ) do
    bucket = {resource, calc.name}
    key = {resource, calc}
    entries = Map.get(cache, bucket, [])

    case Enum.find(entries, fn {entry_key, _} -> entry_key === key end) do
      {_, nil} ->
        {:error, cache}

      {_, refs} ->
        {:ok, refs, cache}

      nil ->
        expression = Ash.Resource.Calculation.expression(calc.module, calc.opts, calc.context)

        {refs, cache} =
          case hydrate_refs(expression, %{
                 resource: resource,
                 relationship_path: [],
                 public?: false
               }) do
            {:ok, expression} ->
              {refs, cache} =
                do_list_refs(
                  expression,
                  true,
                  false,
                  expand_calculations?,
                  expand_get_path?,
                  cache
                )

              {Enum.uniq(refs), cache}

            _ ->
              {nil, cache}
          end

        cache = Map.update(cache, bucket, [{key, refs}], &[{key, refs} | &1])

        if refs do
          {:ok, refs, cache}
        else
          {:error, cache}
        end
    end
  end

  def list_predicates(%__MODULE__{expression: expression}) do
    list_predicates(expression)
  end

  def list_predicates(expression) do
    case expression do
      %BooleanExpression{left: left, right: right} ->
        list_predicates(left) ++ list_predicates(right)

      %Not{expression: not_expr} ->
        list_predicates(not_expr)

      %{__predicate__?: true} = pred ->
        [pred]

      %Ash.Query.Exists{} = exists ->
        exists

      _ ->
        []
    end
  end

  defp expand_get_path_refs(ref, path, expand_calculations?, cache) do
    if is_list(path) && Enum.all?(path, &(is_atom(&1) || is_binary(&1))) do
      attribute = List.last(path)
      path = :lists.droplast(path)

      {[
         %{
           ref
           | relationship_path: ref.relationship_path ++ [ref.attribute] ++ path,
             attribute: attribute
         }
       ], cache}
    else
      do_list_refs(ref, true, false, expand_calculations?, false, cache)
    end
  end

  defp transform_ref(%{ref_transformer: nil}, name), do: name

  defp transform_ref(%{ref_transformer: transformer, resource: resource}, name) do
    transformer.(resource, name) || name
  end

  defp transform_ref(_context, name), do: name

  defp attribute(%{public?: true, resource: resource} = context, attribute)
       when not is_nil(resource) do
    Ash.Resource.Info.public_attribute(resource, transform_ref(context, attribute))
  end

  defp attribute(%{public?: false, resource: resource} = context, attribute)
       when not is_nil(resource) do
    Ash.Resource.Info.attribute(resource, transform_ref(context, attribute))
  end

  defp attribute(_, _), do: nil

  defp aggregate(%{public?: true, resource: resource} = context, aggregate)
       when not is_nil(resource) do
    Ash.Resource.Info.public_aggregate(resource, transform_ref(context, aggregate))
  end

  defp aggregate(%{public?: false, resource: resource} = context, aggregate)
       when not is_nil(resource) do
    Ash.Resource.Info.aggregate(resource, transform_ref(context, aggregate))
  end

  defp aggregate(_, _), do: nil

  defp calculation(%{public?: true, resource: resource} = context, calculation)
       when not is_nil(resource) do
    Ash.Resource.Info.public_calculation(resource, transform_ref(context, calculation))
  end

  defp calculation(%{public?: false, resource: resource} = context, calculation)
       when not is_nil(resource) do
    Ash.Resource.Info.calculation(resource, transform_ref(context, calculation))
  end

  defp calculation(_, _), do: nil

  defp relationship(%{public?: true, resource: resource} = context, relationship)
       when not is_nil(resource) do
    Ash.Resource.Info.public_relationship(resource, transform_ref(context, relationship))
  end

  defp relationship(%{public?: false, resource: resource} = context, relationship)
       when not is_nil(resource) do
    Ash.Resource.Info.relationship(resource, transform_ref(context, relationship))
  end

  defp relationship(_, _), do: nil

  defp related(context, relationship) when not is_list(relationship) do
    related(context, [relationship])
  end

  defp related(context, []), do: context.resource

  defp related(context, [rel | rest]) do
    case relationship(context, rel) do
      %{destination: destination} -> related(%{context | resource: destination}, rest)
      nil -> nil
    end
  end

  defp parse_expression(%__MODULE__{expression: expression}, context),
    do: {:ok, move_to_relationship_path(expression, context[:relationship_path] || [])}

  defp parse_expression(statement, context) when is_list(statement) do
    Enum.reduce_while(statement, {:ok, true}, fn expression_part, {:ok, expression} ->
      case add_expression_part(expression_part, context, expression) do
        {:ok, new_expression} ->
          {:cont, {:ok, new_expression}}

        {:error, error} ->
          {:halt, {:error, error}}
      end
    end)
  end

  defp parse_expression(statement, context) do
    parse_expression([statement], context)
  end

  defp add_expression_part(boolean, context, expression, could_be_function? \\ true)

  defp add_expression_part(boolean, context, nil, _) do
    add_expression_part(boolean, context, true)
  end

  defp add_expression_part(boolean, _context, expression, _could_be_function?)
       when is_boolean(boolean) do
    {:ok, BooleanExpression.optimized_new(:and, expression, boolean)}
  end

  defp add_expression_part(
         %__MODULE__{expression: adding_expression},
         context,
         expression,
         _could_be_function?
       ) do
    {:ok,
     BooleanExpression.optimized_new(
       :and,
       expression,
       move_to_relationship_path(adding_expression, context[:relationship_path] || [])
     )}
  end

  defp add_expression_part({not_key, nested_statement}, context, expression, _could_be_function?)
       when not_key in [:not, "not"] do
    case parse_expression(nested_statement, context) do
      {:ok, nested_expression} ->
        {:ok, BooleanExpression.optimized_new(:and, expression, Not.new(nested_expression))}

      {:error, error} ->
        {:error, error}
    end
  end

  defp add_expression_part({or_key, nested_statements}, context, expression, _could_be_function?)
       when or_key in [:or, "or"] do
    with {:ok, nested_expression} <- parse_and_join(nested_statements, :or, context),
         :ok <- validate_data_layers_support_boolean_filters(nested_expression) do
      {:ok, BooleanExpression.optimized_new(:and, expression, nested_expression)}
    end
  end

  defp add_expression_part({and_key, nested_statements}, context, expression, _could_be_function?)
       when and_key in [:and, "and"] do
    case parse_and_join(nested_statements, :and, context) do
      {:ok, nested_expression} ->
        {:ok, BooleanExpression.optimized_new(:and, expression, nested_expression)}

      {:error, error} ->
        {:error, error}
    end
  end

  defp add_expression_part(%Call{} = call, context, expression, _could_be_function?) do
    case resolve_call(call, context) do
      {:ok, result} ->
        {:ok, BooleanExpression.optimized_new(:and, expression, result)}

      {:error, error} ->
        {:error, error}
    end
  end

  defp add_expression_part(
         %Ash.Query.Parent{expr: expr} = this,
         context,
         expression,
         _could_be_function?
       ) do
    case parse_expression(expr, %{context | resource: context.root_resource}) do
      {:ok, result} ->
        {:ok, BooleanExpression.optimized_new(:and, expression, %{this | expr: result})}

      {:error, error} ->
        {:error, error}
    end
  end

  defp add_expression_part(
         %Ash.CustomExpression{} = custom,
         _context,
         expression,
         _could_be_function?
       ) do
    {:ok, BooleanExpression.optimized_new(:and, expression, custom)}
  end

  defp add_expression_part(
         %Ash.Query.Exists{
           at_path: at_path,
           path: path,
           expr: exists_expression,
           related?: related?,
           resource: resource
         } = exists,
         context,
         expression,
         _could_be_function?
       ) do
    # Check if data layer supports unrelated exists
    if !related? && !Ash.DataLayer.data_layer_can?(context.resource, {:exists, :unrelated}) do
      raise "Data layer does not support unrelated exists expressions"
    end

    related =
      if related? do
        related(context, at_path ++ path)
      else
        resource
      end

    if !related do
      raise """
      Could not determine related resource for `exists/2` expression.

      Context Resource: #{inspect(context)}
      Context Relationship Path: #{inspect(context[:relationship_path])}
      At Path: #{inspect(at_path)}
      Path: #{inspect(path)}
      Related: #{inspect(related)}
      Expression: #{inspect(exists)}
      """
    end

    case parse_expression(
           exists_expression,
           %{
             context
             | resource: related,
               root_resource: related
           }
           |> Map.update(
             :parent_stack,
             [context[:root_resource]],
             &[context[:root_resource] | &1]
           )
         ) do
      {:ok, result} ->
        {:ok,
         BooleanExpression.optimized_new(:and, expression, %{
           exists
           | expr: result,
             input?: context[:input?] || false
         })}

      {:error, error} ->
        {:error, error}
    end
  end

  defp add_expression_part(%Ref{} = ref, _context, _expression, _could_be_function?) do
    {:ok, %{ref | bare?: true}}
  end

  defp add_expression_part(
         {%Ref{} = ref, nested_statement},
         context,
         expression,
         _could_be_function?
       ) do
    case related(context, ref.relationship_path) do
      nil ->
        {:error,
         NoSuchField.exception(
           field: List.first(ref.relationship_path),
           resource: context.resource
         )}

      related ->
        new_context = %{
          relationship_path: ref.relationship_path,
          resource: related,
          root_resource: context.root_resource,
          public?: context.public?
        }

        case ref.attribute do
          %Ash.Query.Calculation{} = calc ->
            add_expression_part({calc, nested_statement}, new_context, expression)

          %Ash.Query.Aggregate{} = agg ->
            add_expression_part({agg, nested_statement}, new_context, expression)

          %{name: name} ->
            add_expression_part({name, nested_statement}, new_context, expression)
        end
    end
  end

  defp add_expression_part(
         %BooleanExpression{op: op, left: left, right: right},
         context,
         expression,
         _could_be_function?
       ) do
    add_expression_part({op, [left, right]}, context, expression)
  end

  defp add_expression_part(
         %Not{expression: not_expression},
         context,
         expression,
         _could_be_function?
       ) do
    add_expression_part({:not, not_expression}, context, expression)
  end

  defp add_expression_part(%_{__predicate__?: _} = pred, context, expression, _could_be_function?) do
    {:ok,
     BooleanExpression.optimized_new(
       :and,
       expression,
       move_to_relationship_path(pred, context[:relationship_path] || [])
     )}
  end

  defp add_expression_part(%_{} = record, context, expression, _could_be_function?) do
    pkey_filter =
      record
      |> Map.take(Ash.Resource.Info.primary_key(context.resource))
      |> Map.to_list()

    add_expression_part(pkey_filter, context, expression)
  end

  defp add_expression_part({:is_nil, attribute}, context, expression, true)
       when is_atom(attribute) or is_binary(attribute) do
    add_expression_part({attribute, [is_nil: true]}, context, expression)
  end

  defp add_expression_part({:fragment, _}, _context, _expression, _could_be_function?) do
    raise "Cannot use fragment outside of expression syntax"
  end

  defp add_expression_part({function, args}, context, expression, true)
       when is_tuple(args) and (is_atom(function) or is_binary(function)) do
    case get_function(function, context.resource, context.public?) do
      nil ->
        case calculation(context, function) do
          nil ->
            add_expression_part({function, [args]}, context, expression)

          resource_calculation when tuple_size(args) == 2 ->
            {args, nested_statement} = args

            with {:ok, args} <- calculation_input(args),
                 {:ok, calculation} <-
                   Calculation.from_resource_calculation(context.resource, resource_calculation,
                     args: args,
                     allow_expr?: !context[:input?]
                   ) do
              calculation = %{calculation | load: calculation.name}

              case parse_predicates(nested_statement, calculation, context) do
                {:ok, nested_statement} ->
                  {:ok, BooleanExpression.optimized_new(:and, expression, nested_statement)}

                {:error, error} ->
                  {:error, error}
              end
            end
        end

      function_module ->
        nested_statement = Tuple.to_list(args)

        with {:ok, args} <- hydrate_refs(List.wrap(nested_statement), context),
             refs <- list_refs(args),
             :ok <- validate_refs(refs, context.root_resource, {function, nested_statement}),
             {:ok, function} <- Function.new(function_module, args) do
          if can_filter_expr?(context, function) do
            {:ok, BooleanExpression.optimized_new(:and, expression, function)}
          else
            {:error,
             "data layer `#{inspect(context[:data_layer] || Ash.DataLayer.data_layer(context.resource))}` does not support the function #{inspect(function)}"}
          end
        end
    end
  end

  defp add_expression_part({field, nested_statement}, context, expression, _could_be_function?)
       when is_atom(field) or (is_binary(field) and not is_tuple(nested_statement)) do
    cond do
      rel = relationship(context, field) ->
        with rel_type when rel_type != :many_to_many <- rel.type,
             true <- !Map.get(rel, :no_attributes),
             dest <- rel.destination,
             dest_attr <- rel.destination_attribute,
             [pk] when pk == dest_attr <- Ash.Resource.Info.primary_key(dest),
             attr <- attribute(%{public?: context[:public?], resource: dest}, pk),
             %Ash.Resource.Attribute{} = attr,
             true <- is_list(nested_statement) or is_map(nested_statement) do
          dest_context = %{public?: context[:public?], resource: dest}

          Enum.reduce_while(nested_statement, {:ok, true}, fn item, {:ok, acc} ->
            result =
              with {key, val} <- item,
                   true <-
                     is_nil(aggregate(dest_context, key)) and
                       is_nil(attribute(dest_context, key)) and
                       is_nil(calculation(dest_context, key)) and
                       is_nil(relationship(dest_context, key)) do
                # A predicate on the destination's primary key, e.g. `author: [eq: id]`
                nested_statement =
                  if is_list(nested_statement) do
                    [{dest_attr, {key, val}}]
                  else
                    Map.put(%{}, dest_attr, Map.put(%{}, key, val))
                  end

                add_expression_part({field, nested_statement}, context, expression)
              else
                _ ->
                  # Anything else is a statement on the destination, parsed exactly
                  # as it would be under a to-many relationship.
                  nested_statement =
                    if is_list(nested_statement) do
                      [item]
                    else
                      Map.new([item])
                    end

                  add_expression_part_relationship(rel, nested_statement, context, expression)
              end

            case result do
              {:ok, expr_part} ->
                {:cont, {:ok, BooleanExpression.optimized_new(:and, acc, expr_part)}}

              {:error, error} ->
                {:halt, {:error, error}}
            end
          end)
        else
          _ -> add_expression_part_relationship(rel, nested_statement, context, expression)
        end

      attr = attribute(context, field) ->
        case parse_predicates(nested_statement, attr, context) do
          {:ok, nested_statement} ->
            {:ok, BooleanExpression.optimized_new(:and, expression, nested_statement)}

          {:error, error} ->
            {:error, error}
        end

      aggregate = aggregate(context, field) ->
        # Check data layer support - for unrelated aggregates, we need to check for :unrelated capability
        aggregate_capability =
          if Map.get(aggregate, :related?, true),
            do: {:aggregate, aggregate.kind},
            else: {:aggregate, :unrelated}

        if Ash.DataLayer.data_layer_can?(context.resource, aggregate_capability) do
          # Handle both related and unrelated aggregates
          {related, aggregate_opts} =
            if Map.get(aggregate, :related?, true) do
              # Related aggregate - follow relationship path
              related = Ash.Resource.Info.related(context.resource, aggregate.relationship_path)
              opts = [path: aggregate.relationship_path]
              {related, opts}
            else
              # Unrelated aggregate - use target resource directly
              related = aggregate.resource
              opts = [resource: related]
              {related, opts}
            end

          read_action =
            aggregate.read_action || Ash.Resource.Info.primary_action!(related, :read).name

          with %{valid?: true} = aggregate_query <- Ash.Query.for_read(related, read_action),
               %{valid?: true} = aggregate_query <-
                 Ash.Query.Aggregate.build_query(
                   aggregate_query,
                   context.resource,
                   filter: aggregate.filter,
                   sort: aggregate.sort
                 ),
               {:ok, query_aggregate} <-
                 Aggregate.new(
                   context.resource,
                   aggregate.name,
                   aggregate.kind,
                   [
                     agg_name: aggregate.name,
                     query: aggregate_query,
                     field: aggregate.field,
                     default: aggregate.default,
                     filterable?: aggregate.filterable?,
                     sortable?: aggregate.sortable?,
                     sensitive?: aggregate.sensitive?,
                     type: aggregate.type,
                     include_nil?: aggregate.include_nil?,
                     constraints: aggregate.constraints,
                     implementation: aggregate.implementation,
                     uniq?: aggregate.uniq?,
                     read_action: read_action,
                     authorize?: aggregate.authorize?,
                     multitenancy: aggregate.multitenancy,
                     join_filters:
                       Map.new(aggregate.join_filters, &{&1.relationship_path, &1.filter})
                   ] ++ aggregate_opts
                 ) do
            query_aggregate = %{query_aggregate | load: aggregate.name}

            case parse_predicates(nested_statement, query_aggregate, context) do
              {:ok, nested_statement} ->
                {:ok, BooleanExpression.optimized_new(:and, expression, nested_statement)}

              {:error, error} ->
                {:error, error}
            end
          else
            %{valid?: false, errors: errors} ->
              {:error, errors}

            {:error, error} ->
              {:error, error}
          end
        else
          {:error,
           Ash.Error.Query.AggregatesNotSupported.exception(
             resource: context.resource,
             feature: "using"
           )}
        end

      resource_calculation = calculation(context, field) ->
        {input, nested_statement} =
          case nested_statement do
            %{"input" => input} ->
              {input, Map.delete(nested_statement, "input")}

            %{input: input} ->
              {input, Map.delete(nested_statement, :input)}

            _ ->
              {%{}, nested_statement}
          end

        with {:ok, input} <- calculation_input(input),
             {:ok, calculation} <-
               Calculation.from_resource_calculation(
                 context.resource,
                 resource_calculation,
                 args: transform_calculation_input(input, resource_calculation, context),
                 allow_expr?: !context[:input?]
               ) do
          calculation = %{calculation | load: calculation.name}

          case parse_predicates(nested_statement, calculation, context) do
            {:ok, nested_statement} ->
              {:ok, BooleanExpression.optimized_new(:and, expression, nested_statement)}

            {:error, error} ->
              {:error, error}
          end
        end

      true ->
        {:error,
         NoSuchField.exception(
           field: field,
           resource: context.resource
         )}
    end
  end

  defp add_expression_part(
         {%{__struct__: field_struct} = calc, rest},
         context,
         expression,
         _could_be_function?
       )
       when field_struct in [Ash.Query.Calculation, Ash.Query.Aggregate] do
    case parse_predicates(rest, calc, context) do
      {:ok, nested_statement} ->
        {:ok, BooleanExpression.optimized_new(:and, expression, nested_statement)}

      {:error, error} ->
        {:error, error}
    end
  end

  defp add_expression_part(value, context, expression, _could_be_function?) when is_map(value) do
    # Can't call `parse_expression/2` here because it will loop

    Enum.reduce_while(value, {:ok, true}, fn {key, value}, {:ok, expression} ->
      case add_expression_part({key, value}, context, expression, false) do
        {:ok, new_expression} ->
          {:cont, {:ok, new_expression}}

        {:error, error} ->
          {:halt, {:error, error}}
      end
    end)
    |> case do
      {:ok, new_expression} ->
        {:ok, BooleanExpression.optimized_new(:and, expression, new_expression)}

      {:error, error} ->
        {:error, error}
    end
  end

  defp add_expression_part(value, context, expression, _could_be_function?) when is_list(value) do
    Enum.reduce_while(value, {:ok, expression}, fn value, {:ok, expression} ->
      case add_expression_part(value, context, expression) do
        {:ok, expression} -> {:cont, {:ok, expression}}
        {:error, error} -> {:halt, {:error, error}}
      end
    end)
  end

  defp add_expression_part(value, _context, _expression, _could_be_function?) do
    {:error, InvalidFilterValue.exception(value: value)}
  end

  # The input of a calculation in a filter statement, as a map.
  defp calculation_input(nil), do: {:ok, %{}}
  defp calculation_input(input) when is_map(input) and not is_struct(input), do: {:ok, input}

  defp calculation_input(input) when is_list(input) do
    if Keyword.keyword?(input) do
      {:ok, Map.new(input)}
    else
      calculation_input(:invalid, input)
    end
  end

  defp calculation_input(input), do: calculation_input(:invalid, input)

  defp calculation_input(:invalid, input) do
    {:error,
     InvalidFilterValue.exception(value: input, message: "calculation input must be a map")}
  end

  defp transform_calculation_input(input, resource_calculation, context) do
    case context[:ref_transformer] do
      nil ->
        input

      transformer ->
        Map.new(input, fn {key, val} ->
          new_key =
            transformer.(
              context.resource,
              {:calculation_argument, resource_calculation.name, key}
            ) || key

          {new_key, val}
        end)
    end
  end

  defp add_expression_part_relationship(rel, nested_statement, context, expression) do
    context =
      case Map.get(rel, :through) do
        through when is_list(through) ->
          context
          |> Map.update!(:relationship_path, fn path -> path ++ through end)
          |> Map.put(:resource, rel.destination)

        _ ->
          context
          |> Map.update!(:relationship_path, fn path -> path ++ [rel.name] end)
          |> Map.put(:resource, rel.destination)
      end

    if is_list(nested_statement) || is_map(nested_statement) do
      case parse_expression(nested_statement, context) do
        {:ok, nested_expression} ->
          {:ok, BooleanExpression.optimized_new(:and, expression, nested_expression)}

        {:error, error} ->
          {:error, error}
      end
    else
      with [field] <- Ash.Resource.Info.primary_key(context.resource),
           attribute when not is_nil(attribute) <- attribute(context, field),
           {:ok, casted} <-
             Ash.Type.cast_input(attribute.type, nested_statement, attribute.constraints) do
        add_expression_part({field, casted}, context, expression)
      else
        _other ->
          {:error,
           InvalidFilterValue.exception(
             value: inspect(nested_statement),
             message:
               "a single value must be castable to the primary key of the resource: #{inspect(context.resource)}"
           )}
      end
    end
  end

  defp can_filter_expr?(context, expr) do
    cond do
      context[:eval?] || is_nil(context.resource) ->
        true

      data_layer = context[:data_layer] ->
        Ash.DataLayer.can?(data_layer, context.resource, {:filter_expr, expr})

      true ->
        Ash.DataLayer.data_layer_can?(context.resource, {:filter_expr, expr})
    end
    |> case do
      false ->
        false

      true ->
        true
    end
  end

  defp each_related(_resource, []), do: []

  defp each_related(resource, [item | rest]) do
    relationship = Ash.Resource.Info.relationship(resource, item)

    if relationship do
      if relationship.type == :many_to_many do
        [
          relationship.through,
          relationship.destination | each_related(relationship.destination, rest)
        ]
      else
        [relationship.destination | each_related(relationship.destination, rest)]
      end
    else
      {:current_stacktrace, stacktrace} = Process.info(self(), :current_stacktrace)

      Logger.warning(
        "Failed to detect relationship #{inspect(resource)} | #{inspect([item | rest])}\n#{Exception.format_stacktrace(stacktrace)}"
      )

      []
    end
  end

  defp validate_refs(refs, resource, expr) do
    with :ok <- validate_filterable_relationship_paths(refs, resource) do
      validate_not_crossing_data_layer_boundaries(refs, resource, expr)
    end
  end

  defp validate_filterable_relationship_paths(refs, resource) do
    Enum.find_value(
      refs,
      :ok,
      fn ref ->
        case check_filterable(resource, ref.relationship_path) do
          :ok ->
            false

          {:error, error} ->
            {:error, error}
        end
      end
    )
  end

  defp check_filterable(_resource, []), do: :ok

  defp check_filterable(resource, [relationship | rest]) do
    relationship = Ash.Resource.Info.relationship(resource, relationship)

    if relationship.filterable? do
      if Ash.DataLayer.data_layer_can?(resource, {:filter_relationship, relationship}) do
        check_filterable(relationship.destination, rest)
      else
        {:error, "#{inspect(resource)}.#{relationship.name} is not filterable"}
      end
    else
      {:error,
       "#{inspect(resource)}.#{relationship.name} has been configured as filterable?: false"}
    end
  end

  defp validate_not_crossing_data_layer_boundaries(refs, resource, expr) do
    refs
    |> Enum.flat_map(&each_related(resource, &1.relationship_path))
    |> Enum.filter(& &1)
    |> Enum.uniq()
    |> Enum.group_by(&Ash.DataLayer.data_layer/1)
    |> Map.to_list()
    |> case do
      [] ->
        :ok

      [{_data_layer, [_]}] ->
        :ok

      [{_data_layer, resources}] ->
        can_join? =
          Enum.all?(resources, fn resource ->
            resources
            |> Kernel.--([resource])
            |> Enum.all?(fn other_resource ->
              Ash.DataLayer.data_layer_can?(resource, {:join, other_resource})
            end)
          end)

        if can_join? do
          :ok
        else
          {:error,
           Ash.Error.Query.InvalidExpression.exception(
             expression: expr,
             message:
               "cannot access multiple resources for a data layer that can't be joined from within a single expression"
           )}
        end

      [_ | _] ->
        {:error,
         Ash.Error.Query.InvalidExpression.exception(
           expression: expr,
           message: "cannot access multiple data layers within a single expression"
         )}
    end
  end

  defp resolve_call(
         %Call{name: name, args: args, operator?: true, relationship_path: relationship_path} =
           call,
         context
       ) do
    with :ok <- validate_datalayer_supports_nested_expressions(args, context.resource),
         {:op, op_module} when not is_nil(op_module) <- {:op, get_operator(name)},
         context <-
           Map.merge(context, %{
             resource: Ash.Resource.Info.related(context.resource, relationship_path),
             relationship_path: []
           }),
         {:ok, [left, right]} <- hydrate_refs(args, context),
         refs <- list_refs([left, right]),
         :ok <- validate_refs(refs, context.root_resource, call),
         {:ok, operator} <- Operator.new(op_module, left, right) do
      if is_boolean(operator) do
        {:ok, operator}
      else
        case maybe_operator_expression(operator, context) do
          {:ok, custom_expr} ->
            {:ok, custom_expr}

          :unknown ->
            if can_filter_expr?(context, operator) do
              {:ok, operator}
            else
              {:error,
               "data layer `#{inspect(context[:data_layer] || Ash.DataLayer.data_layer(context.resource))}` does not support the operator #{inspect(operator)}"}
            end
        end
      end
    else
      {:op, nil} ->
        {:error, NoSuchOperator.exception(operator: name)}

      other ->
        other
    end
  end

  defp resolve_call(
         %Call{name: :parent, args: [arg], relationship_path: []},
         context
       ) do
    do_hydrate_refs(%Ash.Query.Parent{expr: arg}, context)
  end

  defp resolve_call(
         %Call{name: :upsert_conflict, args: [arg], relationship_path: []},
         context
       ) do
    do_hydrate_refs(Ash.Query.UpsertConflict.new(arg), context)
  end

  defp resolve_call(%Call{name: name, args: args} = call, context)
       when name in @inline_aggregates do
    resource = Ash.Resource.Info.related(context.resource, call.relationship_path)
    first_arg = Enum.at(args, 0)

    # Check if this is an unrelated aggregate (resource module)
    {related, path, unrelated?} =
      case first_arg do
        module when is_atom(module) ->
          # Check if it's a module that looks like a resource (starts with uppercase)
          module_string = to_string(module)

          if String.match?(module_string, ~r/^[A-Z]/) and Code.ensure_loaded?(module) do
            # This is an unrelated aggregate
            {module, [], true}
          else
            # This is a relationship path
            path = refs_to_path(first_arg)
            related = Ash.Resource.Info.related(resource, path)

            if !related do
              raise "Expression `#{inspect(call)}` is invalid. `#{inspect(first_arg)}` is not a valid relationship path from #{inspect(resource)}."
            end

            {related, path, false}
          end

        _ ->
          # This is a relationship path
          path = refs_to_path(first_arg)
          related = Ash.Resource.Info.related(resource, path)

          if !related do
            raise "Expression `#{inspect(call)}` is invalid. `#{inspect(first_arg)}` is not a valid relationship path from #{inspect(resource)}."
          end

          {related, path, false}
      end

    opts = Enum.at(args, 1) || []

    kind =
      if name == :custom_aggregate do
        :custom
      else
        name
      end

    # Check data layer capability for unrelated aggregates
    capability = if unrelated?, do: {:aggregate, :unrelated}, else: {:aggregate, kind}

    if Ash.DataLayer.data_layer_can?(context.resource, capability) do
      if Keyword.keyword?(opts) do
        # Convert inline aggregate options to proper aggregate options
        opts =
          opts
          |> convert_inline_aggregate_options()
          |> then(fn opts ->
            if unrelated? do
              Keyword.put(opts, :resource, related)
            else
              Keyword.put(opts, :path, path)
            end
          end)

        with {:ok, agg} <-
               Aggregate.new(
                 resource,
                 agg_name(kind, opts),
                 kind,
                 opts
               ) do
          {:ok,
           %Ref{
             relationship_path: call.relationship_path,
             attribute: agg
           }}
        end
      else
        {:error, "Aggregate options must be keyword list. In: #{inspect(call)}"}
      end
    else
      {:error,
       Ash.Error.Query.AggregatesNotSupported.exception(resource: resource, feature: "using")}
    end
  end

  defp resolve_call(%Call{name: :if, args: args}, context) do
    do_hydrate_refs(
      %Ash.Query.Function.If{__predicate__?: false, name: :if, arguments: args},
      context
    )
  end

  defp resolve_call(%Call{name: name, args: args} = call, context) do
    could_be_calculation? = Enum.count_until(args, 2) == 1 && Keyword.keyword?(Enum.at(args, 0))

    resource =
      if context.resource do
        Ash.Resource.Info.related(context.resource, call.relationship_path)
      end

    context =
      Map.merge(context, %{
        resource: resource,
        relationship_path: []
      })

    resource_calculation =
      if could_be_calculation? do
        calculation(%{context | resource: resource}, name)
      end

    cond do
      resource_calculation ->
        with {:ok, calculation} <-
               Calculation.from_resource_calculation(context.resource, resource_calculation,
                 args: Map.new(Enum.at(args, 0) || [])
               ) do
          {:ok,
           %Ref{
             attribute: %{calculation | load: resource_calculation.name},
             relationship_path:
               Map.get(context, :relationship_path, []) ++ call.relationship_path,
             resource: resource
           }}
        end

      custom_expression =
          custom_expression(name, args) ->
        {module, arguments} = custom_expression

        data_layer =
          if resource do
            Ash.Resource.Info.data_layer(resource)
          else
            Ash.DataLayer.Simple
          end

        with {:ok, expr} <- Ash.CustomExpression.expression(module, data_layer, arguments),
             {:ok, expr} <- hydrate_refs(expr, context) do
          if data_layer == Ash.DataLayer.Simple do
            {:ok,
             %Ash.CustomExpression{
               arguments: arguments,
               expression: expr,
               simple_expression: {:ok, expr}
             }}
          else
            with {:ok, simple_expr} <-
                   Ash.CustomExpression.expression(module, Ash.DataLayer.Simple, arguments),
                 {:ok, simple_expr} <- hydrate_refs(simple_expr, context) do
              {:ok,
               %Ash.CustomExpression{
                 arguments: arguments,
                 expression: expr,
                 simple_expression: {:ok, simple_expr}
               }}
            else
              {:error, error} ->
                {:error, error}

              :unknown ->
                {:ok,
                 %Ash.CustomExpression{
                   arguments: arguments,
                   expression: expr,
                   simple_expression: :unknown
                 }}
            end
          end
        else
          {:error, error} ->
            {:error, error}

          :unknown ->
            {:error,
             "Custom expression: `#{inspect(module)}` returned `:unknown` for data layer `#{inspect(data_layer)}` for arguments `#{inspect(arguments)}`"}
        end

      true ->
        with :ok <- validate_datalayer_supports_nested_expressions(args, context.resource),
             {:ok, args} <- hydrate_refs(args, context),
             :ok <- check_public_get_path(name, args, context),
             refs <- list_refs(args),
             :ok <- validate_refs(refs, context.root_resource, call),
             {:func, function_module} when not is_nil(function_module) <-
               {:func, get_function(name, context.resource, context.public?)},
             {:ok, function} <- Function.new(function_module, args) do
          if Ash.Expr.expr?(function) and not is_struct(function, function_module) do
            hydrate_refs(function, context)
          else
            if can_filter_expr?(context, function) do
              {:ok, function}
            else
              function.arguments
              |> List.wrap()
              |> Enum.reduce_while({:ok, []}, fn arg, {:ok, acc} ->
                case Ash.Expr.eval(arg, unknown_on_unknown_refs?: true) do
                  {:ok, value} ->
                    {:cont, {:ok, [value | acc]}}

                  _ ->
                    {:halt,
                     {:error,
                      "data layer `#{inspect(context[:data_layer] || Ash.DataLayer.data_layer(context.resource))}` does not support the function #{inspect(function)}"}}
                end
              end)
              |> case do
                {:ok, arguments} ->
                  function = %{function | arguments: Enum.reverse(arguments)}

                  case function_module.evaluate(function) do
                    {:known, result} ->
                      {:ok, result}

                    _ ->
                      {:error,
                       "data layer `#{inspect(context[:data_layer] || Ash.DataLayer.data_layer(context.resource))}` does not support the function #{inspect(function)}"}
                  end

                {:error, error} ->
                  {:error, error}
              end
            end
          end
        else
          {:func, nil} ->
            {:error,
             NoSuchFunction.exception(
               function: name,
               resource: context.resource,
               could_be_calculation?: !!calculation(%{context | resource: resource}, name)
             )}

          other ->
            other
        end
    end
  end

  # This kind of sucks, but anonymous aggregates need consistent names currently.
  # We may want to move this into the data layer to be responsible for setting these
  # names
  defp agg_name(kind, opts) do
    opts_string =
      opts
      |> Keyword.take([
        :query,
        :field,
        :expr,
        :expr_type,
        :default,
        :filterable?,
        :type,
        :constraints,
        :implementation,
        :read_action,
        :uniq?,
        :authorize?
      ])
      |> Keyword.reject(fn {_key, value} -> is_nil(value) end)
      |> case do
        [] ->
          ""

        opts ->
          inspect(opts)
      end

    "#{kind}(#{Enum.join(opts[:path] || [], ".")}#{opts_string})"
  end

  defp refs_to_path(%Ref{relationship_path: relationship_path, attribute: attribute}) do
    attribute =
      case attribute do
        %{name: name} ->
          name

        name ->
          name
      end

    relationship_path ++ [attribute]
  end

  defp refs_to_path(list) when is_list(list) do
    Enum.flat_map(list, fn item -> refs_to_path(item) end)
  end

  defp refs_to_path(item), do: [item]

  # Convert inline aggregate options to proper aggregate options
  defp convert_inline_aggregate_options(opts) do
    opts
    |> Keyword.pop(:filter)
    |> case do
      {nil, opts} ->
        opts

      {filter, opts} ->
        # Convert filter: expr(...) to query: [filter: expr(...)]
        query = [filter: filter]
        Keyword.put(opts, :query, query)
    end
  end

  defp validate_datalayer_supports_nested_expressions(args, resource) do
    if resource && Enum.any?(args, &Ash.Expr.expr?/1) &&
         !Ash.DataLayer.data_layer_can?(resource, :nested_expressions) do
      {:error, "Datalayer does not support nested expressions"}
    else
      :ok
    end
  end

  # Over two literals the operator is evaluated on construction, so the result arrives here.
  defp maybe_operator_expression(
         %{__operator__?: true, left: left, right: right} = operator,
         context
       ) do
    case Ash.Query.Operator.operator_expression(operator) do
      {:ok, expr_module} ->
        arguments = [left, right]
        resource = context[:resource]

        data_layer =
          if resource do
            Ash.Resource.Info.data_layer(resource)
          else
            Ash.DataLayer.Simple
          end

        with {:ok, expr} <- Ash.CustomExpression.expression(expr_module, data_layer, arguments),
             {:ok, expr} <- hydrate_refs(expr, context) do
          if data_layer == Ash.DataLayer.Simple do
            {:ok,
             %Ash.CustomExpression{
               module: expr_module,
               arguments: arguments,
               expression: expr,
               simple_expression: {:ok, expr}
             }}
          else
            with {:ok, simple_expr} <-
                   Ash.CustomExpression.expression(expr_module, Ash.DataLayer.Simple, arguments),
                 {:ok, simple_expr} <- hydrate_refs(simple_expr, context) do
              {:ok,
               %Ash.CustomExpression{
                 module: expr_module,
                 arguments: arguments,
                 expression: expr,
                 simple_expression: {:ok, simple_expr}
               }}
            else
              {:error, _error} ->
                :unknown

              :unknown ->
                {:ok,
                 %Ash.CustomExpression{
                   module: expr_module,
                   arguments: arguments,
                   expression: expr,
                   simple_expression: :unknown
                 }}
            end
          end
        else
          :unknown -> :unknown
          {:error, _} -> :unknown
        end

      :unknown ->
        :unknown
    end
  end

  defp maybe_operator_expression(_, _), do: :unknown

  def custom_expression(name, args) do
    with module when not is_nil(module) <- Enum.find(@custom_expressions, &(&1.name() == name)),
         args when not is_nil(args) <-
           Enum.find_value(
             Ash.CustomExpression.initialized_arguments(module),
             &Ash.Query.Function.try_cast_arguments(&1, args)
           ) do
      {module, args}
    end
  end

  def hydrate_refs(value, context) do
    context =
      context
      |> Map.put_new(:resource, nil)
      |> Map.put_new(:root_resource, context[:resource])
      |> Map.put_new(:public?, false)

    do_hydrate_refs(value, context)
  end

  def do_hydrate_refs(%__MODULE__{expression: expression} = filter, context) do
    with {:ok, expr} <- do_hydrate_refs(expression, context) do
      {:ok, %{filter | expression: expr}}
    end
  end

  def do_hydrate_refs({:_ref, value}, context) do
    do_hydrate_refs(
      %Ash.Query.Ref{
        attribute: value,
        relationship_path: [],
        input?: Map.get(context, :input?, false),
        resource: context.root_resource
      },
      context
    )
  end

  def do_hydrate_refs({:_combinations, value}, context) do
    do_hydrate_refs(
      %Ash.Query.Ref{
        attribute: value,
        relationship_path: [],
        input?: Map.get(context, :input?, false),
        combinations?: true,
        resource: context.root_resource
      },
      context
    )
  end

  def do_hydrate_refs({:_ref, path, value}, context) do
    do_hydrate_refs(
      %Ash.Query.Ref{
        attribute: value,
        relationship_path: path,
        input?: Map.get(context, :input?, false),
        resource: context.root_resource
      },
      context
    )
  end

  def do_hydrate_refs({key, value}, context) when is_atom(key) or is_binary(key) do
    case do_hydrate_refs(value, context) do
      {:ok, hydrated} ->
        {:ok, {key, hydrated}}

      other ->
        other
    end
  end

  def do_hydrate_refs(%Ref{combinations?: true, attribute: attribute} = ref, %{
        resource: resource,
        first_combination: first_combination
      })
      when is_atom(attribute) and not is_nil(first_combination) do
    with :error <- combination_calc(first_combination, attribute),
         :error <- combination_attr(resource, first_combination, attribute) do
      {:error, "Invalid combination reference #{inspect(ref)}"}
    else
      {:error, error} -> {:error, error}
      {:ok, attr} -> {:ok, %{ref | attribute: attr}}
    end
  end

  def do_hydrate_refs(%Ref{combinations?: true} = ref, _) do
    {:ok, ref}
  end

  def do_hydrate_refs(
        %Ref{relationship_path: relationship_path, resource: nil} = ref,
        %{resource: resource} = context
      )
      when not is_nil(resource) do
    case Ash.Resource.Info.related(resource, relationship_path || []) do
      nil ->
        {:error, "Invalid reference #{inspect(ref)}"}

      related ->
        do_hydrate_refs(
          %{ref | resource: related},
          context
        )
    end
  end

  def do_hydrate_refs(
        %Ref{attribute: %Ash.Query.Aggregate{} = agg} = ref,
        _context
      ) do
    if Ash.DataLayer.data_layer_can?(agg.resource, {:aggregate, agg.kind}) do
      {:ok, ref}
    else
      {:error,
       Ash.Error.Query.AggregatesNotSupported.exception(resource: agg.resource, feature: "using")}
    end
  end

  def do_hydrate_refs(
        %Ref{attribute: attribute} = ref,
        context
      )
      when is_atom(attribute) or is_binary(attribute) do
    ref = %{ref | input?: ref.input? || context[:input?] || false}

    case related(context, ref.relationship_path) do
      nil ->
        {:error,
         "Invalid reference #{inspect(ref)} at relationship_path #{inspect(ref.relationship_path)}"}

      related ->
        context = %{context | resource: related}

        cond do
          attribute = attribute(context, attribute) ->
            {:ok, %{ref | attribute: attribute, resource: related}}

          resource_calculation = calculation(context, attribute) ->
            from_resource_opts =
              if context[:source_context] do
                [source_context: context[:source_context]]
              else
                []
              end

            case Calculation.from_resource_calculation(
                   context.resource,
                   resource_calculation,
                   from_resource_opts
                 ) do
              {:ok, calculation} ->
                calculation = %{calculation | load: calculation.name}

                {:ok, %{ref | attribute: calculation, resource: related}}

              {:error, error} ->
                {:error, error}
            end

          aggregate = aggregate(context, attribute) ->
            # Check data layer support - for unrelated aggregates, we need to check for :unrelated capability
            aggregate_capability =
              if Map.get(aggregate, :related?, true),
                do: {:aggregate, aggregate.kind},
                else: {:aggregate, :unrelated}

            if Ash.DataLayer.data_layer_can?(context.resource, aggregate_capability) do
              # Handle both related and unrelated aggregates
              {agg_related, aggregate_opts} =
                if Map.get(aggregate, :related?, true) do
                  # Related aggregate - follow relationship path
                  agg_related = Ash.Resource.Info.related(related, aggregate.relationship_path)
                  opts = [path: aggregate.relationship_path]
                  {agg_related, opts}
                else
                  # Unrelated aggregate - use target resource directly
                  agg_related = aggregate.resource
                  opts = [resource: agg_related]
                  {agg_related, opts}
                end

              with %{valid?: true} = aggregate_query <-
                     Ash.Query.new(agg_related),
                   %{valid?: true} = aggregate_query <-
                     Ash.Query.Aggregate.build_query(
                       aggregate_query,
                       context.resource,
                       filter: aggregate.filter,
                       sort: aggregate.sort
                     ),
                   {:ok, query_aggregate} <-
                     Aggregate.new(
                       related,
                       aggregate.name,
                       aggregate.kind,
                       [
                         agg_name: aggregate.name,
                         query: aggregate_query,
                         field: aggregate.field,
                         default: aggregate.default,
                         filterable?: aggregate.filterable?,
                         type: aggregate.type,
                         sortable?: aggregate.sortable?,
                         include_nil?: aggregate.include_nil?,
                         sensitive?: aggregate.sensitive?,
                         constraints: aggregate.constraints,
                         implementation: aggregate.implementation,
                         uniq?: aggregate.uniq?,
                         read_action: aggregate.read_action,
                         authorize?: aggregate.authorize?,
                         multitenancy: aggregate.multitenancy,
                         join_filters:
                           Map.new(aggregate.join_filters, &{&1.relationship_path, &1.filter})
                       ] ++ aggregate_opts
                     ) do
                query_aggregate = %{query_aggregate | load: aggregate.name}

                {:ok, %{ref | attribute: query_aggregate, resource: related}}
              else
                %{valid?: false, errors: errors} ->
                  {:error, errors}

                {:error, error} ->
                  {:error, error}
              end
            else
              {:error,
               Ash.Error.Query.AggregatesNotSupported.exception(
                 resource: context.resource,
                 feature: "using"
               )}
            end

          relationship = relationship(context, attribute) ->
            case Ash.Resource.Info.primary_key(relationship.destination) do
              [key] ->
                new_ref = %{
                  ref
                  | relationship_path: ref.relationship_path ++ [relationship.name],
                    attribute: attribute(%{context | resource: relationship.destination}, key),
                    resource: relationship.destination
                }

                {:ok, new_ref}

              _ ->
                {:error,
                 "Invalid reference #{inspect(ref)} when hydrating relationship ref for #{inspect(ref.relationship_path ++ [relationship.name])}. Require single attribute primary key."}
            end

          true ->
            {:error, "Invalid reference #{inspect(ref)}"}
        end
    end
  end

  def do_hydrate_refs(%BooleanExpression{left: left, right: right} = expr, context) do
    case do_hydrate_refs(left, context) do
      {:error, error} ->
        {:error, error}

      {:ok, true} ->
        if expr.op == :or do
          {:ok, true}
        else
          do_hydrate_refs(right, context)
        end

      {:ok, false} ->
        if expr.op == :or do
          do_hydrate_refs(right, context)
        else
          {:ok, false}
        end

      {:ok, left} ->
        case do_hydrate_refs(right, context) do
          {:ok, true} ->
            if expr.op == :or do
              {:ok, true}
            else
              {:ok, left}
            end

          {:ok, false} ->
            if expr.op == :or do
              {:ok, left}
            else
              {:ok, false}
            end

          {:ok, right} ->
            {:ok, %{expr | left: left, right: right}}

          {:error, error} ->
            {:error, error}
        end
    end
  end

  def do_hydrate_refs(%Not{expression: expression} = expr, context) do
    with {:ok, expression} <- do_hydrate_refs(expression, context) do
      case expression do
        true ->
          {:ok, false}

        false ->
          {:ok, true}

        _ ->
          {:ok, %{expr | expression: expression}}
      end
    end
  end

  def do_hydrate_refs(%Call{} = call, context) do
    resolve_call(call, context)
  end

  def do_hydrate_refs(
        %{
          __predicate__?: _,
          name: :&&,
          left: left,
          right: right
        } = expr,
        context
      ) do
    case do_hydrate_refs(left, context) do
      {:ok, true} ->
        do_hydrate_refs(right, context)

      {:ok, false} ->
        {:ok, false}

      {:ok, nil} ->
        {:ok, nil}

      {:ok, v} ->
        right_hydrated = do_hydrate_refs(right, context)

        if Ash.Expr.expr?(v) do
          case right_hydrated do
            {:ok, right} -> {:ok, %{expr | left: left, right: right}}
            {:error, error} -> {:error, error}
          end
        else
          right_hydrated
        end

      {:error, error} ->
        {:error, error}
    end
  end

  def do_hydrate_refs(
        %{
          __predicate__?: _,
          name: :||,
          left: left,
          right: right
        } = expr,
        context
      ) do
    case do_hydrate_refs(left, context) do
      {:ok, true} ->
        {:ok, true}

      {:ok, false} ->
        do_hydrate_refs(right, context)

      {:ok, nil} ->
        do_hydrate_refs(right, context)

      {:ok, v} ->
        if Ash.Expr.expr?(v) do
          v
        else
          case do_hydrate_refs(right, context) do
            {:ok, right} -> {:ok, %{expr | left: left, right: right}}
            {:error, error} -> {:error, error}
          end
        end

      {:error, error} ->
        {:error, error}
    end
  end

  def do_hydrate_refs(%{__predicate__?: _, left: left, right: right} = expr, context) do
    with {:ok, left} <- do_hydrate_refs(left, context),
         {:ok, right} <- do_hydrate_refs(right, context) do
      {:ok, %{expr | left: left, right: right}}
    else
      other ->
        other
    end
  end

  def do_hydrate_refs(
        %{
          __predicate__?: _,
          name: :if,
          arguments: [predicate, [{:do, consequence}, {:else, otherwise}]]
        } = expr,
        context
      ) do
    do_hydrate_refs(%{expr | arguments: [predicate, consequence, otherwise]}, context)
  end

  def do_hydrate_refs(
        %{
          __predicate__?: _,
          name: :if,
          arguments: [predicate, [{:do, consequence}]]
        } = expr,
        context
      ) do
    do_hydrate_refs(%{expr | arguments: [predicate, consequence, nil]}, context)
  end

  def do_hydrate_refs(
        %{
          __predicate__?: _,
          name: :if,
          arguments: [predicate, [consequence]]
        } = expr,
        context
      ) do
    do_hydrate_refs(%{expr | arguments: [predicate, consequence, nil]}, context)
  end

  def do_hydrate_refs(
        %{__predicate__?: _, name: :if, arguments: [predicate, consequence, otherwise]} = expr,
        context
      ) do
    case do_hydrate_refs(predicate, context) do
      {:ok, true} ->
        do_hydrate_refs(consequence, context)

      {:ok, v} when v in [false, nil] ->
        do_hydrate_refs(otherwise, context)

      {:ok, predicate} ->
        if Ash.Expr.expr?(predicate) do
          with {:ok, consequence} <- do_hydrate_refs(consequence, context),
               {:ok, otherwise} <- do_hydrate_refs(otherwise, context) do
            {:ok, %{expr | arguments: [predicate, consequence, otherwise]}}
          end
        else
          do_hydrate_refs(consequence, context)
        end

      {:error, error} ->
        {:error, error}
    end
  end

  def do_hydrate_refs(%{__predicate__?: _, arguments: arguments} = expr, context) do
    case do_hydrate_refs(arguments, context) do
      {:ok, args} ->
        with :ok <- check_public_get_path(expr, args, context) do
          {:ok, %{expr | arguments: args}}
        end

      other ->
        other
    end
  end

  def do_hydrate_refs(%Ash.Query.Parent{expr: expr} = this, context) do
    if !Map.has_key?(context, :parent_stack) || context.parent_stack in [[], nil] do
      {:ok, this}
    else
      context =
        %{
          context
          | resource: hd(context.parent_stack),
            root_resource: hd(context.parent_stack),
            parent_stack: tl(context.parent_stack)
        }
        |> Map.put(:relationship_path, [])

      case do_hydrate_refs(expr, context) do
        {:ok, expr} ->
          {:ok, %{this | expr: expr}}

        other ->
          other
      end
    end
  end

  def do_hydrate_refs(
        %Ash.Query.UpsertConflict{attribute: attribute} = this,
        %{conflicting_upsert_values: %{} = resource} = context
      ) do
    context
    |> Map.merge(%{resource: resource, relationship_path: []})
    |> attribute(attribute)
    |> case do
      %Ash.Resource.Attribute{name: ^attribute} ->
        {:ok, Map.fetch!(resource, attribute)}

      nil ->
        {:error, "Invalid reference #{inspect(this)}"}
    end
  end

  def do_hydrate_refs(%Ash.Query.UpsertConflict{} = this, context),
    do: {:ok, %{this | resource: this.resource || context[:resource]}}

  def do_hydrate_refs(
        %Ash.Query.Exists{related?: false, resource: nil} = exists,
        _context
      ) do
    {:error, exists_unrelated_resource_error(exists)}
  end

  def do_hydrate_refs(
        %Ash.Query.Exists{expr: expr, related?: false, resource: resource} = exists,
        context
      ) do
    context = %{
      resource: resource,
      root_resource: resource,
      parent_stack: [context[:root_resource] | context[:parent_stack] || []],
      relationship_path: [],
      public?: context[:public?],
      input?: context[:input?],
      data_layer: Ash.DataLayer.data_layer(resource)
    }

    case do_hydrate_refs(expr, context) do
      {:ok, expr} ->
        {:ok, %{exists | expr: expr}}

      other ->
        other
    end
  end

  def do_hydrate_refs(
        %Ash.Query.Exists{expr: expr, at_path: at_path, path: path} = exists,
        context
      ) do
    resource = context[:resource]

    case validate_exists_paths(exists, resource, at_path, path) do
      :ok ->
        expanded_at_path = expand_through_path_names(resource, at_path)

        at_path_resource =
          if expanded_at_path == [] do
            resource
          else
            Ash.Resource.Info.related(resource, expanded_at_path)
          end

        expanded_path = expand_through_path_names(at_path_resource, path)

        new_resource =
          Ash.Resource.Info.related(resource, expanded_at_path ++ expanded_path)

        if new_resource do
          context = %{
            resource: new_resource,
            root_resource: new_resource,
            parent_stack: [context[:root_resource] | context[:parent_stack] || []],
            relationship_path: [],
            public?: context[:public?],
            input?: context[:input?],
            data_layer: Ash.DataLayer.data_layer(new_resource)
          }

          case do_hydrate_refs(expr, context) do
            {:ok, expr} ->
              {:ok, %{exists | expr: expr, at_path: expanded_at_path, path: expanded_path}}

            other ->
              other
          end
        else
          exists_related_hydrate_error(
            exists,
            resource,
            expanded_at_path,
            expanded_path
          )
        end

      {:error, error} ->
        {:error, error}
    end
  end

  def do_hydrate_refs(list, context) when is_list(list) do
    list
    |> Enum.reduce_while({:ok, []}, fn val, {:ok, acc} ->
      case do_hydrate_refs(val, context) do
        {:ok, value} ->
          {:cont, {:ok, [value | acc]}}

        {:error, error} ->
          {:halt, {:error, error}}
      end
    end)
    |> case do
      {:ok, value} -> {:ok, Enum.reverse(value)}
      {:error, error} -> {:error, error}
    end
  end

  def do_hydrate_refs(map, context) when is_map(map) and not is_struct(map) do
    map
    |> Enum.reduce_while({:ok, %{}}, fn {key, value}, {:ok, acc} ->
      with {:ok, key} <- do_hydrate_refs(key, context),
           {:ok, value} <- do_hydrate_refs(value, context) do
        {:cont, {:ok, Map.put(acc, key, value)}}
      else
        {:error, error} ->
          {:halt, {:error, error}}
      end
    end)
  end

  def do_hydrate_refs(%Ref{} = ref, context) do
    {:ok, %{ref | input?: ref.input? || context[:input?] || false}}
  end

  def do_hydrate_refs(val, _context) do
    {:ok, val}
  end

  defp combination_calc(first_combination, attribute) do
    with {:ok, calc} <- Map.fetch(first_combination.calculations, attribute) do
      case calc do
        %Ash.Query.Calculation{type: type, constraints: constraints} when not is_nil(type) ->
          {:ok, %Ash.Query.CombinationAttr{type: type, constraints: constraints, name: attribute}}

        %Ash.Query.Calculation{} = calculation ->
          {:error,
           """
           Calculation #{inspect(calculation)} must be added with a type to refer to it with `combinations/1`

           For example:

             calc(foo <> bar, type: :string)
           """}

        other ->
          {:error, "Invalid combination calculation #{inspect(other)}"}
      end
    end
  end

  defp combination_attr(resource, first_combination, attribute_name) do
    attribute = Ash.Resource.Info.attribute(resource, attribute_name)

    if attribute do
      if (first_combination.select && attribute_name in first_combination.select) ||
           attribute_name in Ash.Resource.Info.selected_by_default_attribute_names(resource) do
        {:ok,
         %Ash.Query.CombinationAttr{
           type: attribute.type,
           constraints: attribute.constraints,
           name: attribute.name
         }}
      else
        {:error, "#{attribute_name} is not selected nor is it a calculation in the combinations."}
      end
    else
      :error
    end
  end

  defp validate_data_layers_support_boolean_filters(%BooleanExpression{
         op: :or,
         left: left,
         right: right
       }) do
    left_resources =
      left
      |> map(fn
        %Ref{} = ref ->
          [ref.resource]

        _ ->
          []
      end)
      |> List.flatten()
      |> Enum.uniq()

    right_resources =
      right
      |> map(fn
        %Ref{} = ref ->
          [ref.resource]

        _ ->
          []
      end)
      |> List.flatten()
      |> Enum.uniq()

    left_resources
    |> Enum.filter(&(&1 in right_resources))
    |> Enum.reduce_while(:ok, fn resource, :ok ->
      if Ash.DataLayer.data_layer_can?(resource, :boolean_filter) do
        {:cont, :ok}
      else
        {:halt, {:error, "Data layer for #{resource} does not support boolean filters"}}
      end
    end)
  end

  defp validate_data_layers_support_boolean_filters(_), do: :ok

  def move_exprs_to_relationship_path(refs, []), do: refs

  def move_exprs_to_relationship_path(refs, path) do
    Enum.map(refs, &move_to_relationship_path(&1, path))
  end

  def move_to_relationship_path(expression, []), do: expression

  def move_to_relationship_path(expression, relationship_path) do
    case expression do
      {key, value} when is_atom(key) ->
        {key, move_to_relationship_path(value, relationship_path)}

      %Not{expression: expression} = not_expr ->
        %{not_expr | expression: move_to_relationship_path(expression, relationship_path)}

      %BooleanExpression{left: left, right: right} = expression ->
        %{
          expression
          | left: move_to_relationship_path(left, relationship_path),
            right: move_to_relationship_path(right, relationship_path)
        }

      %{__operator__?: true, left: left, right: right} = op ->
        left = move_to_relationship_path(left, relationship_path)
        right = move_to_relationship_path(right, relationship_path)
        %{op | left: left, right: right}

      %Ref{} = ref ->
        add_to_ref_path(ref, relationship_path)

      %{__function__?: true, arguments: args} = func ->
        %{func | arguments: Enum.map(args, &move_to_relationship_path(&1, relationship_path))}

      %Ash.Query.Exists{} = exists ->
        %{exists | at_path: relationship_path ++ exists.at_path}

      %Call{relationship_path: call_path} = call ->
        %{call | relationship_path: relationship_path ++ call_path}

      %__MODULE__{expression: expression} = filter ->
        %{filter | expression: move_to_relationship_path(expression, relationship_path)}

      list when is_list(list) ->
        Enum.map(list, &move_to_relationship_path(&1, relationship_path))

      value when is_map(value) and not is_struct(value) ->
        Map.new(value, fn {key, value} ->
          {move_to_relationship_path(key, relationship_path),
           move_to_relationship_path(value, relationship_path)}
        end)

      other ->
        other
    end
  end

  defp add_to_ref_path(%Ref{relationship_path: relationship_path} = ref, to_add) do
    %{ref | relationship_path: to_add ++ relationship_path}
  end

  defp parse_and_join([statement | statements], op, context) do
    case parse_expression(statement, context) do
      {:ok, nested_expression} ->
        Enum.reduce_while(statements, {:ok, nested_expression}, fn statement, {:ok, expression} ->
          case parse_expression(statement, context) do
            {:ok, nested_expression} ->
              {:cont, {:ok, BooleanExpression.optimized_new(op, expression, nested_expression)}}

            {:error, error} ->
              {:halt, {:error, error}}
          end
        end)

      {:error, error} ->
        {:error, error}
    end
  end

  defp parse_and_join(statement, op, context)
       when is_map(statement) and not is_struct(statement) do
    statement
    |> Enum.reduce_while({:ok, []}, fn
      {key, value}, {:ok, acc} when is_integer(key) ->
        {:cont, {:ok, [{key, value} | acc]}}

      {key, value}, {:ok, acc} when is_binary(key) ->
        case Integer.parse(key) do
          {int, ""} ->
            {:cont, {:ok, [{int, value} | acc]}}

          _ ->
            {:halt, :error}
        end

      _, _ ->
        {:halt, :error}
    end)
    |> case do
      {:ok, value} ->
        value
        |> Enum.sort_by(&elem(&1, 0))
        |> Enum.map(&elem(&1, 1))

      :error ->
        [statement]
    end
    |> parse_and_join(op, context)
  end

  defp parse_and_join(statement, _op, _context) do
    {:error,
     InvalidFilterValue.exception(
       value: statement,
       message: "expected a non-empty list or map"
     )}
  end

  defp parse_predicates(value, field, context)
       when not is_list(value) and not is_map(value) do
    parse_predicates([eq: value], field, context)
  end

  defp parse_predicates(value, field, context) when value == %{} do
    parse_predicates([eq: true], field, context)
  end

  defp parse_predicates(%struct{} = value, field, context)
       when struct not in [Not, BooleanExpression, Ref, Call] do
    parse_predicates([eq: value], field, context)
  end

  defp parse_predicates(%_{__predicate__: _} = values, field, context) do
    parse_predicates([eq: values], field, context)
  end

  defp parse_predicates(values, attr, context) do
    if is_map(values) || Keyword.keyword?(values) do
      at_path =
        if is_map(values) do
          Map.get(values, :at_path) || Map.get(values, "at_path")
        else
          Keyword.get(values, :at_path)
        end

      {values, at_path} =
        if is_list(at_path) do
          if is_map(values) do
            {Map.drop(values, [:at_path, "at_path"]), at_path}
          else
            {Keyword.delete(values, :at_path), at_path}
          end
        else
          {values, nil}
        end

      parse_predicates_at_path(values, attr, at_path, context)
    else
      parse_predicates_at_path(values, attr, nil, context)
    end
  end

  # Input may only reach public attributes, so every key of a `get_path` that
  # goes into an embedded resource must be a public attribute of it. This covers
  # `at_path` in filter input as well as `get_path` and `attr[:key]` in expressions
  # given as input. Map keys aren't attributes, so maps and their fields take any path.
  defp check_public_get_path(
         :get_path,
         [%Ref{attribute: %Ash.Resource.Attribute{} = attribute}, path],
         %{public?: true}
       ) do
    if is_list(path) and Enum.all?(path, &(is_atom(&1) or is_binary(&1) or is_integer(&1))) do
      case private_path_key(attribute.type, attribute.constraints || [], path) do
        nil ->
          :ok

        {key, resource} ->
          {:error, NoSuchField.exception(field: key, resource: resource)}
      end
    else
      {:error,
       InvalidFilterValue.exception(
         value: path,
         message: "the path of `get_path` in filter input must be a list of keys"
       )}
    end
  end

  defp check_public_get_path(%Ash.Query.Function.GetPath{}, args, context),
    do: check_public_get_path(:get_path, args, context)

  defp check_public_get_path(_name, _args, _context), do: :ok

  defp private_path_key(_type, _constraints, []), do: nil

  defp private_path_key({:array, type}, constraints, [index | rest]) when is_integer(index),
    do: private_path_key(type, constraints[:items] || [], rest)

  defp private_path_key({:array, type}, constraints, path),
    do: private_path_key(type, constraints[:items] || [], path)

  defp private_path_key(type, constraints, [key | rest] = path) do
    type = Ash.Type.get_type(type)

    cond do
      not is_atom(type) ->
        nil

      Ash.Type.NewType.new_type?(type) ->
        private_path_key(
          Ash.Type.NewType.subtype_of(type),
          Ash.Type.NewType.constraints(type, constraints),
          path
        )

      Ash.Type.embedded_type?(type) ->
        case Ash.Resource.Info.public_attribute(type, key_name(key)) do
          %{type: type, constraints: constraints} -> private_path_key(type, constraints, rest)
          nil -> {key, type}
        end

      type == Ash.Type.Union ->
        Enum.find_value(constraints[:types] || [], fn {_name, config} ->
          private_path_key(config[:type], config[:constraints] || [], path)
        end)

      Keyword.has_key?(constraints, :fields) ->
        case Enum.find(constraints[:fields], fn {name, _} -> to_string(name) == to_string(key) end) do
          {_name, config} -> private_path_key(config[:type], config[:constraints] || [], rest)
          nil -> nil
        end

      true ->
        nil
    end
  end

  # The predicates under `not` apply at the same path, and a path of their own
  # continues from it.
  defp nested_at_path(value, nil), do: value

  defp nested_at_path(value, at_path) when is_map(value) and not is_struct(value) do
    inner = Map.get(value, :at_path) || Map.get(value, "at_path")

    value
    |> Map.drop([:at_path, "at_path"])
    |> Map.put(:at_path, at_path ++ List.wrap(inner))
  end

  defp nested_at_path(value, at_path) when is_list(value) and value != [] do
    if Keyword.keyword?(value) do
      inner = Keyword.get(value, :at_path)
      Keyword.put(value, :at_path, at_path ++ List.wrap(inner))
    else
      [eq: value, at_path: at_path]
    end
  end

  defp nested_at_path(value, at_path), do: [eq: value, at_path: at_path]

  defp key_name(key) when is_atom(key), do: key
  defp key_name(key) when is_binary(key), do: key
  defp key_name(key), do: to_string(key)

  defp parse_predicates_at_path(values, attr, at_path, context) do
    if is_map(values) || Keyword.keyword?(values) do
      Enum.reduce_while(values, {:ok, true}, fn
        {key, value}, {:ok, expression} when key in [:not, "not"] ->
          case parse_predicates(nested_at_path(value, at_path), attr, context) do
            {:ok, not_expression} ->
              {:cont,
               {:ok,
                BooleanExpression.optimized_new(:and, expression, %Not{
                  expression: not_expression
                })}}

            {:error, error} ->
              {:halt, {:error, error}}
          end

        {key, value}, {:ok, expression} ->
          case get_operator(key) do
            nil ->
              case get_predicate_function(key, context.resource, context.public?) do
                nil ->
                  error = NoSuchFilterPredicate.exception(key: key, resource: context.resource)
                  {:halt, {:error, error}}

                function_module ->
                  left =
                    if is_list(at_path) do
                      %Call{
                        name: :get_path,
                        args: [
                          %Ref{
                            attribute: attr,
                            relationship_path: context[:relationship_path] || [],
                            resource: context.resource,
                            input?: context[:input?] || false
                          },
                          at_path
                        ]
                      }
                    else
                      %Ref{
                        attribute: attr,
                        relationship_path: context[:relationship_path] || [],
                        resource: context.resource,
                        input?: context[:input?] || false
                      }
                    end

                  with {:ok, args} <- hydrate_refs([left, value], context),
                       refs <- list_refs(args),
                       :ok <- validate_refs(refs, context.root_resource, {key, [left, value]}),
                       {:ok, function} <- Function.new(function_module, args) do
                    if can_filter_expr?(context, function) do
                      {:cont, {:ok, BooleanExpression.optimized_new(:and, expression, function)}}
                    else
                      {:halt,
                       {:error,
                        "data layer `#{inspect(context[:data_layer] || Ash.DataLayer.data_layer(context.resource))}` does not support the function #{inspect(function)}"}}
                    end
                  else
                    {:error, %{__exception__: true} = error} ->
                      {:halt, {:error, error}}

                    {:error, error} ->
                      {:halt,
                       {:error,
                        InvalidFilterValue.exception(
                          value: value,
                          message: to_string(error)
                        )}}
                  end
              end

            operator_module ->
              left =
                if is_list(at_path) do
                  %Call{
                    name: :get_path,
                    args: [
                      %Ref{
                        attribute: attr,
                        relationship_path: context[:relationship_path] || [],
                        resource: context.resource,
                        input?: context[:input?] || false
                      },
                      at_path
                    ]
                  }
                else
                  %Ref{
                    attribute: attr,
                    relationship_path: context[:relationship_path] || [],
                    resource: context.resource,
                    input?: context[:input?] || false
                  }
                end

              with {:ok, [left, right]} <- hydrate_refs([left, value], context),
                   refs <- list_refs([left, right]),
                   :ok <- validate_refs(refs, context.root_resource, {attr, value}),
                   {:ok, operator} <- Operator.new(operator_module, left, right) do
                if is_boolean(operator) do
                  {:cont, {:ok, operator}}
                else
                  case maybe_operator_expression(operator, context) do
                    {:ok, custom_expr} ->
                      {:cont,
                       {:ok, BooleanExpression.optimized_new(:and, expression, custom_expr)}}

                    :unknown ->
                      if can_filter_expr?(context, operator) do
                        {:cont,
                         {:ok, BooleanExpression.optimized_new(:and, expression, operator)}}
                      else
                        {:halt,
                         {:error,
                          "data layer `#{inspect(context[:data_layer] || Ash.DataLayer.data_layer(context.resource))}` does not support the operator #{inspect(operator)}"}}
                      end
                  end
                end
              else
                {:known, value} ->
                  {:cont, {:ok, value}}

                {:error, %{__exception__: true} = error} ->
                  {:halt, {:error, error}}

                {:error, error} ->
                  {:halt,
                   {:error,
                    InvalidFilterValue.exception(
                      value: value,
                      message: if(is_binary(error), do: error, else: inspect(error))
                    )}}
              end
          end
      end)
    else
      parse_predicates([eq: values], attr, context)
    end
  end

  def get_predicate_function(key, resource, public?) do
    case get_function(key, resource, public?)
         |> List.wrap()
         |> Enum.filter(& &1.predicate?()) do
      [] ->
        nil

      [function] ->
        function
    end
  end

  def get_function(key, resource, public?) when is_atom(key) do
    function = @builtin_functions[key]

    function =
      if function do
        function
      else
        if resource do
          Enum.find(Ash.DataLayer.data_layer_functions(resource), &(&1.name() == key))
        end
      end

    if public? && function && function.private?() do
      nil
    else
      function
    end
  end

  def get_function(key, resource, public?) when is_binary(key) do
    function =
      Map.get(@string_builtin_functions, key) ||
        Enum.find(Ash.DataLayer.data_layer_functions(resource), &(to_string(&1.name()) == key))

    if public? && function && function.private?() do
      nil
    else
      function
    end
  end

  def get_function(_, _, _), do: nil

  def get_operator(key) when is_atom(key) do
    @builtin_operators[key]
  end

  def get_operator(key) when is_binary(key) do
    Map.get(@string_builtin_operators, key)
  end

  def get_operator(_), do: nil

  defimpl Inspect do
    import Inspect.Algebra

    @custom_colors [
      number: :cyan
    ]

    def inspect(
          %{expression: expression},
          opts
        ) do
      opts = %{opts | syntax_colors: Keyword.merge(opts.syntax_colors, @custom_colors)}
      expression = sanitize(expression)
      concat(["#Ash.Filter<", to_doc(expression, opts), ">"])
    end

    defp sanitize(%BooleanExpression{left: left, right: right} = expr) do
      %{expr | left: sanitize(left), right: sanitize(right)}
    end

    defp sanitize(%Not{expression: expression} = not_expr) do
      %{not_expr | expression: sanitize(expression)}
    end

    defp sanitize(%{__operator__?: true, left: left, right: right} = op) do
      [left, right] = poison_exprs([left, right])
      %{op | left: left, right: right}
    end

    defp sanitize(%{__function__?: true, arguments: arguments} = func) do
      %{func | arguments: poison_exprs(arguments)}
    end

    defp sanitize(%Call{args: arguments} = call) do
      %{call | args: poison_exprs(arguments)}
    end

    defp sanitize(%Ash.Query.Parent{expr: expr} = exists) do
      %{exists | expr: sanitize(expr)}
    end

    defp sanitize(%Ash.Query.Exists{expr: expr} = exists) do
      %{exists | expr: sanitize(expr)}
    end

    defp sanitize(other) do
      other
    end

    defp poison_exprs(values) do
      if Enum.any?(values, &refers_to_sensitive?/1) do
        Enum.map(values, &scrub_values/1)
      else
        values
      end
    end

    defp scrub_values(%BooleanExpression{left: left, right: right} = expr) do
      %{expr | left: scrub_values(left), right: scrub_values(right)}
    end

    defp scrub_values(%Not{expression: expression} = not_expr) do
      %{not_expr | expression: scrub_values(expression)}
    end

    defp scrub_values(%{__operator__?: true, left: left, right: right} = op) do
      [left, right] = poison_exprs([left, right])
      %{op | left: left, right: right}
    end

    defp scrub_values(%{__function__?: true, arguments: arguments} = func) do
      %{func | arguments: poison_exprs(arguments)}
    end

    defp scrub_values(%Call{args: arguments} = call) do
      %{call | args: poison_exprs(arguments)}
    end

    defp scrub_values(%Ref{} = ref), do: ref

    defp scrub_values(value) do
      Ash.Helpers.redact(value)
    end

    defp refers_to_sensitive?(expr) do
      Ash.Filter.find(expr, fn
        %Ref{attribute: %{sensitive?: true}} ->
          true

        _ ->
          false
      end)
    end
  end

  defp expand_through_path(resource, path) do
    expand_through_path(resource, path, [])
  end

  defp expand_through_path(_resource, [], acc), do: Enum.reverse(acc)

  defp expand_through_path(resource, [name | rest], acc) do
    relationship = Ash.Resource.Info.relationship(resource, name)

    if is_nil(relationship) do
      raise Ash.Error.Query.NoSuchRelationship,
        resource: resource,
        relationship: name
    end

    case Map.get(relationship, :through) do
      through when is_list(through) ->
        nested_rels = expand_through_path(resource, through, [])
        destination = List.last(nested_rels).destination
        expand_through_path(destination, rest, Enum.reverse(nested_rels) ++ acc)

      _ ->
        expand_through_path(relationship.destination, rest, [relationship | acc])
    end
  end

  defp expand_through_path_names(resource, path) do
    resource
    |> expand_through_path(path)
    |> Enum.map(& &1.name)
  end

  defp exists_related_hydrate_error(exists, resource, at_path, path) do
    full_path = at_path ++ path

    if exists_invalid_path?(full_path) do
      {:error, exists_invalid_syntax_error(exists, resource)}
    else
      {:error, exists_invalid_relationship_path_error(exists, resource, full_path)}
    end
  end

  defp validate_exists_paths(exists, resource, at_path, path) do
    cond do
      exists_invalid_path?(at_path) or exists_invalid_path?(path) ->
        {:error, exists_invalid_syntax_error(exists, resource)}

      not exists_relationship_path_valid?(resource, at_path) ->
        {:error, exists_invalid_relationship_path_error(exists, resource, at_path ++ path)}

      true ->
        at_path_resource =
          if at_path == [] do
            resource
          else
            Ash.Resource.Info.related(resource, at_path)
          end

        if exists_relationship_path_valid?(at_path_resource, path) do
          :ok
        else
          {:error, exists_invalid_relationship_path_error(exists, resource, at_path ++ path)}
        end
    end
  end

  defp exists_relationship_path_valid?(_resource, []), do: true

  defp exists_relationship_path_valid?(resource, [name | rest]) do
    case Ash.Resource.Info.relationship(resource, name) do
      nil -> false
      %{destination: destination} -> exists_relationship_path_valid?(destination, rest)
    end
  end

  defp exists_invalid_path?(path) when is_list(path) do
    operators =
      Ash.Query.Operator.operator_symbols()
      |> Kernel.++([:and, :or, :not])
      |> MapSet.new()

    Enum.any?(path, &MapSet.member?(operators, &1))
  end

  defp exists_invalid_syntax_error(%Ash.Query.Exists{} = exists, resource) do
    """
    Invalid `exists/2` expression on #{inspect(resource)}.

    The first argument to `exists/2` must be a relationship (or resource module), and the second must be a filter condition.

    If you wrote something like `exists(foo.bar == "bar")`, use `exists(foo, bar == "bar")` instead.

    Expression: #{inspect(exists)}
    """
    |> String.trim()
  end

  defp exists_invalid_relationship_path_error(%Ash.Query.Exists{} = exists, resource, path) do
    """
    Invalid `exists/2` expression on #{inspect(resource)}.

    Could not find a related resource at path #{inspect(path)}.

    Ensure the relationship name is spelled correctly. The correct syntax is `exists(relationship, condition)`.

    Expression: #{inspect(exists)}
    """
    |> String.trim()
  end

  defp exists_unrelated_resource_error(%Ash.Query.Exists{} = exists) do
    """
    Invalid `exists/2` expression.

    Could not determine the resource for an unrelated `exists/2` expression.

    The first argument must be a resource module, e.g. `exists(MyApp.User, condition)`.

    Expression: #{inspect(exists)}
    """
    |> String.trim()
  end

  defp last_relationship(resource, list) do
    path = :lists.droplast(list)
    last = List.last(list)

    with related when not is_nil(related) <- Ash.Resource.Info.related(resource, path),
         relationship when not is_nil(relationship) <-
           Ash.Resource.Info.relationship(related, last) do
      relationship
    else
      _ ->
        raise """
        Attempted to read relationship path that does not exist.

        Resource: #{inspect(resource)}
        Path: #{inspect(list)}
        """
    end
  end
end
