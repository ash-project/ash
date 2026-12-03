# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Sort do
  @moduledoc """
  Utilities and types for sorting.
  """

  @typedoc """
  Sort direction, optionally with explicit placement of `nil` values.
  `:asc` and `:desc` use the data layer's default nil ordering.
  """
  @type sort_order ::
          :asc | :desc | :asc_nils_first | :asc_nils_last | :desc_nils_first | :desc_nils_last

  @typedoc """
  One sort criterion. Use a field name for ascending order or pair it
  with a direction. Calculation sorts can also supply calculation arguments.
  """
  @type sort_item ::
          String.t()
          | atom
          | {atom, sort_order}
          | %Ash.Query.Calculation{}
          | {%Ash.Query.Calculation{}, sort_order}
          | {atom, {Keyword.t() | map, sort_order}}

  @typedoc """
  A sort statement with one criterion or a list of criteria. List order
  sets sort priority, with later criteria used to break ties. See
  `Ash.Query.sort/3` and `parse_input/3`.
  """
  @type t ::
          list(sort_item)
          | sort_item

  alias Ash.Error.Query.{InvalidSort, InvalidSortOrder, NoSuchField, UnsortableField}

  @doc """
  Builds an expression to be used in a sort statement. Prefer to use `Ash.Expr.calc/2` instead.

  For example:

  ```elixir
  Ash.Query.sort(query, Ash.Sort.expr_sort(author.full_name, :string))

  Ash.Query.sort(query, [{Ash.Sort.expr_sort(author.full_name, :string), :desc_nils_first}])
  ```
  """
  @spec expr_sort(Ash.Expr.t(), Ash.Type.t() | nil) :: Ash.Expr.t()
  defmacro expr_sort(expression, type \\ nil) do
    quote generated: true do
      require Ash.Expr

      type = unquote(type)

      {type, constraints} =
        case type do
          {:array, _} ->
            {type, []}

          {type, constraints} ->
            {type, constraints}

          type ->
            {type, []}

          nil ->
            {nil, []}
        end

      Ash.Expr.calc(unquote(expression),
        type: type,
        constraints: constraints,
        name: :__calc__
      )
    end
  end

  @doc """
  A utility for parsing sorts provided from external input. Only allows sorting on public fields.

  See `Ash.Query.sort/3` for supported formats.

  ## Handling specific values

  A handler function may be provided that takes a string, and returns the relevant sort
  It won't be given any prefixes, only the field. This allows for things like parsing the calculation values
  out of the sort, or setting calculation values if they are not included in the sort string.

  To return calculation parameters, return `{:field, %{param: :value}}`. This will end up as something
  like `{:field, {%{param: :value}, :desc}}`, with the corresponding sort order.

  This handler function will only be called if you pass in a string or list of strings for the sort.
  Atoms will be assumed to have already been handled. The handler should return `nil` if it is not handling
  the given field.
  """
  @spec parse_input(
          Ash.Resource.t(),
          String.t()
          | list(atom | String.t() | {atom, sort_order()} | list(String.t()))
          | nil,
          nil | (String.t() -> nil | atom | {atom, map})
        ) ::
          {:ok, Ash.Sort.t()} | {:error, term}
  def parse_input(resource, sort, handler \\ nil)

  def parse_input(_, "", _), do: {:ok, []}

  def parse_input(_, [], _), do: {:ok, []}

  def parse_input(resource, sort, handler) when is_binary(sort) do
    sort = String.split(sort, ",")
    parse_input(resource, sort, handler)
  end

  def parse_input(resource, field, handler) when is_atom(field) do
    case parse_sort(resource, field, handler) do
      {:ok, value} -> {:ok, [value]}
      {:error, error} -> {:error, error}
    end
  end

  def parse_input(resource, sort, handler) when is_list(sort) do
    sort
    |> Enum.reduce_while({:ok, []}, fn field, {:ok, sort} ->
      case parse_sort(resource, field, handler) do
        {:ok, value} -> {:cont, {:ok, [value | sort]}}
        {:error, error} -> {:halt, {:error, error}}
      end
    end)
    |> case do
      {:ok, values} -> {:ok, Enum.reverse(values)}
      {:error, error} -> {:error, error}
    end
  end

  def parse_input(_resource, nil, _), do: {:ok, nil}

  def parse_input(_resource, sort, _), do: {:error, InvalidSort.exception(sort: sort)}

  @doc """
  Same as `parse_input/2` except raises any errors

  See `parse_input/2` for more.
  """
  def parse_input!(resource, sort, handler \\ nil) do
    case parse_input(resource, sort, handler) do
      {:ok, sort} ->
        sort

      {:error, error} ->
        raise Ash.Error.to_error_class(error)
    end
  end

  @doc """
  Parses one sort field and direction for a resource.

  Pass a field name, a field and direction tuple, or a string with an
  optional prefix. An unprefixed name sorts in ascending order.

  - `"+title"` sorts ascending.
  - `"-title"` sorts descending.
  - `"++title"` sorts ascending with nils first.
  - `"--title"` sorts descending with nils last.

  Returns `{:ok, {field, direction}}` or `{:error, error}`.

  ## Arguments

  - `handler` optionally resolves a string field name after the direction prefix
    is stripped. See `parse_input/3` for the handler's return values.
  - `public_only?` defaults to `true`. Pass `false` for trusted application
    sorts that can refer to private fields.

  ## Examples

  With public `:title` and `:published_at` attributes on `MyApp.Post`:

      Ash.Sort.parse_sort(MyApp.Post, "-published_at")
      # => {:ok, {:published_at, :desc}}

      Ash.Sort.parse_sort(MyApp.Post, "title")
      # => {:ok, {:title, :asc}}

  ## See also

  - `parse_input/3` for parsing a complete sort statement
  - `Ash.Query.sort_input/3` for applying a client-supplied sort to a query
  """
  def parse_sort(resource, sort, handler \\ nil, public_only? \\ true)

  def parse_sort(resource, {field, {input, direction}}, handler, public_only?)
      when direction in [
             :asc,
             :desc,
             :asc_nils_first,
             :asc_nils_last,
             :desc_nils_first,
             :desc_nils_last
           ] do
    case get_field(resource, field, handler, public_only?, input) do
      {:error, error} -> {:error, error}
      {:ok, field} -> {:ok, add_order(field, direction)}
    end
  end

  def parse_sort(resource, {field, direction}, handler, public_only?)
      when direction in [
             :asc,
             :desc,
             :asc_nils_first,
             :asc_nils_last,
             :desc_nils_first,
             :desc_nils_last
           ] do
    case get_field(resource, field, handler, public_only?) do
      {:error, error} -> {:error, error}
      {:ok, field} -> {:ok, add_order(field, direction)}
    end
  end

  def parse_sort(resource, {field, input}, handler, public_only?) when not is_atom(input) do
    case get_field(resource, field, handler, public_only?, input) do
      {:error, error} -> {:error, error}
      {:ok, field} -> {:ok, add_order(field, :asc)}
    end
  end

  def parse_sort(_resource, {_field, order}, _, _) do
    {:error, InvalidSortOrder.exception(order: order)}
  end

  def parse_sort(resource, "++" <> field, handler, public_only?) do
    case get_field(resource, field, handler, public_only?) do
      {:error, error} -> {:error, error}
      {:ok, field} -> {:ok, add_order(field, :asc_nils_first)}
    end
  end

  def parse_sort(resource, "--" <> field, handler, public_only?) do
    case get_field(resource, field, handler, public_only?) do
      {:error, error} -> {:error, error}
      {:ok, field} -> {:ok, add_order(field, :desc_nils_last)}
    end
  end

  def parse_sort(resource, "+" <> field, handler, public_only?) do
    case get_field(resource, field, handler, public_only?) do
      {:error, error} -> {:error, error}
      {:ok, field} -> {:ok, add_order(field, :asc)}
    end
  end

  def parse_sort(resource, "-" <> field, handler, public_only?) do
    case get_field(resource, field, handler, public_only?) do
      {:error, error} -> {:error, error}
      {:ok, field} -> {:ok, add_order(field, :desc)}
    end
  end

  def parse_sort(resource, field, handler, public_only?)
      when is_binary(field) or is_atom(field) or is_struct(field) do
    case get_field(resource, field, handler, public_only?) do
      {:error, error} -> {:error, error}
      {:ok, field} -> {:ok, add_order(field, :asc)}
    end
  end

  def parse_sort(_resource, sort, _, _), do: {:error, InvalidSort.exception(sort: sort)}

  defp add_order({field, map}, order) when is_map(map) do
    {field, {map, order}}
  end

  defp add_order(field, order) do
    {field, order}
  end

  defp get_field(resource, field, handler, only_public?, input \\ %{}) do
    case call_handler(field, handler) do
      nil ->
        {path, field} =
          cond do
            is_binary(field) ->
              case Enum.reverse(String.split(field, ".", trim: true)) do
                [] -> {[], ""}
                [field | path] -> {Enum.reverse(path), field}
              end

            is_atom(field) ->
              case Enum.reverse(String.split(to_string(field), ".", trim: true)) do
                [] -> {[], ""}
                [_] -> {[], field}
                [field | path] -> {Enum.reverse(path), field}
              end

            true ->
              {[], field}
          end

        case path do
          [] ->
            case do_get_field(resource, field, only_public?, input) do
              {:ok, field} ->
                with :ok <- validate_sortable(resource, field) do
                  case field do
                    %Ash.Query.Aggregate{} = field -> {:ok, field}
                    %Ash.Query.Calculation{} = field -> {:ok, field}
                    %{name: name} -> {:ok, name}
                  end
                end

              {:error, error} ->
                {:error, error}
            end

          path ->
            case related_field(resource, path, field, only_public?, input) do
              {:ok, path, field, type, constraints} ->
                attribute =
                  case field do
                    %struct{} = thing
                    when struct in [Ash.Query.Aggregate, Ash.Query.Calculation] ->
                      thing

                    %{name: name} ->
                      name
                  end

                ref = %Ash.Query.Ref{
                  attribute: attribute,
                  relationship_path: path,
                  resource: Ash.Resource.Info.related(resource, path),
                  input?: true
                }

                # The related data is only visible if the actor can read it
                Ash.Query.Calculation.new(
                  :__calc__,
                  Ash.Resource.Calculation.Expression,
                  [expr: ref],
                  type,
                  constraints,
                  authorize?: true
                )

              {:error, error} ->
                {:error, error}
            end
        end

      {:error, error} ->
        {:error, error}

      {:ok, ok} ->
        {:ok, ok}

      value ->
        {:ok, value}
    end
  end

  defp do_get_field(resource, field, true, input) do
    case Ash.Resource.Info.public_field(resource, field) do
      %Ash.Resource.Calculation{} = calc ->
        input_calculation(resource, calc, input)

      nil ->
        {:error, NoSuchField.exception(field: field, resource: resource)}

      other ->
        {:ok, other}
    end
  end

  defp do_get_field(_resource, %Ash.Query.Calculation{} = calc, _, _input) do
    {:ok, calc}
  end

  defp do_get_field(_resource, %Ash.Query.Aggregate{} = agg, _, _input) do
    {:ok, agg}
  end

  defp do_get_field(resource, field, _, input) do
    case Ash.Resource.Info.field(resource, field) do
      %Ash.Resource.Calculation{} = calc ->
        input_calculation(resource, calc, input)

      nil ->
        {:error, NoSuchField.exception(field: field, resource: resource)}

      other ->
        {:ok, other}
    end
  end

  defp input_calculation(resource, calc, input) do
    with {:ok, args} <- calculation_input(calc, input),
         {:ok, calc} <-
           Ash.Query.Calculation.from_resource_calculation(resource, calc, args: args) do
      {:ok, %{calc | name: :__calc__}}
    end
  end

  # The input of a calculation in a sort, as a map.
  defp calculation_input(_calc, nil), do: {:ok, %{}}

  defp calculation_input(_calc, input) when is_map(input) and not is_struct(input),
    do: {:ok, input}

  defp calculation_input(calc, input) when is_list(input) do
    if Keyword.keyword?(input) do
      {:ok, Map.new(input)}
    else
      {:error, InvalidSort.exception(sort: {calc.name, input})}
    end
  end

  defp calculation_input(calc, input),
    do: {:error, InvalidSort.exception(sort: {calc.name, input})}

  defp do_get_relationship(resource, relationship, true) do
    Ash.Resource.Info.public_relationship(resource, relationship)
  end

  defp do_get_relationship(resource, relationship, _) do
    Ash.Resource.Info.relationship(resource, relationship)
  end

  @doc false
  # The public fields of a resource that can be sorted on: those
  # `Ash.Resource.Info.sortable?/3` allows whose type the data layer can sort.
  # An `Ash.Error.Query.UnsortableField` error lists them.
  @spec sortable_fields(Ash.Resource.t()) :: [atom]
  def sortable_fields(resource) do
    if Ash.Resource.Info.resource?(resource) do
      for field <- Ash.Resource.Info.public_fields(resource),
          Ash.Resource.Info.sortable?(resource, field.name, include_private?: false),
          type_sortable?(resource, field),
          do: field.name
    else
      []
    end
  end

  defp type_sortable?(resource, %Ash.Resource.Aggregate{} = aggregate) do
    case get_type(resource, aggregate) do
      {type, constraints} ->
        do_type_sortable?(resource, type, constraints)

      nil ->
        false
    end
  end

  # an ugly workaround
  defp type_sortable?(_resource, %Ash.Query.Calculation{}), do: true

  # A relationship name is not a sortable field on its own (sort *through* it with a
  # relationship path or an aggregate). It has no `:constraints`, so guard before we
  # reach `field.constraints` below and report it cleanly as unsortable.
  defp type_sortable?(_resource, %struct{})
       when struct in [
              Ash.Resource.Relationships.BelongsTo,
              Ash.Resource.Relationships.HasOne,
              Ash.Resource.Relationships.HasMany,
              Ash.Resource.Relationships.ManyToMany
            ],
       do: false

  defp type_sortable?(resource, field) do
    do_type_sortable?(resource, field.type, field.constraints)
  end

  defp validate_sortable(resource, %{sortable?: false} = field) do
    {:error, UnsortableField.exception(field: field_name(field), resource: resource)}
  end

  defp validate_sortable(resource, field) do
    if type_sortable?(resource, field) do
      :ok
    else
      {:error, UnsortableField.exception(field: field_name(field), resource: resource)}
    end
  end

  @doc false
  # Refuses a sort on an expression that refers to a field or relationship that
  # can't be sorted on. Each calculation the expression refers to is checked on
  # its own, and when something inside one can't be sorted on, the error names
  # that calculation rather than the field inside it, which may be private.
  # `calculation:` names the calculation that `expression` is the body of, for
  # the same reason.
  def validate_expression_refs(resource, expression, opts \\ []) do
    expression
    |> Ash.Filter.resolve_get_path_types()
    |> Ash.Filter.list_refs()
    |> Enum.find_value(:ok, fn ref ->
      case validate_expression_ref(resource, ref) do
        :ok -> nil
        error -> error
      end
    end)
    |> name_calculation(opts[:calculation], resource)
  end

  defp validate_expression_ref(
         resource,
         %Ash.Query.Ref{attribute: %Ash.Query.Calculation{} = calc} = ref
       ) do
    with :ok <- validate_ref(resource, ref) do
      ref
      |> Ash.Filter.list_refs(false, false, true)
      |> Enum.find_value(:ok, fn inner ->
        case validate_ref(resource, inner) do
          :ok -> nil
          error -> error
        end
      end)
      |> name_calculation(
        calc.calc_name,
        Ash.Resource.Info.related(resource, ref.relationship_path)
      )
    end
  end

  defp validate_expression_ref(resource, ref), do: validate_ref(resource, ref)

  defp validate_ref(resource, %Ash.Query.Ref{attribute: field, relationship_path: path}) do
    with {:ok, related} <- validate_sortable_relationship_path(resource, path) do
      case field do
        %{sortable?: false} ->
          {:error, UnsortableField.exception(field: field_name(field), resource: related)}

        _ ->
          :ok
      end
    end
  end

  defp name_calculation({:error, %UnsortableField{}}, name, resource) when not is_nil(name) do
    {:error, UnsortableField.exception(field: name, resource: resource, reason: :reference)}
  end

  defp name_calculation(result, _name, _resource), do: result

  defp validate_sortable_relationship_path(resource, []) do
    {:ok, resource}
  end

  defp validate_sortable_relationship_path(resource, [first | rest]) do
    case Ash.Resource.Info.relationship(resource, first) do
      %{sortable?: false, name: name} ->
        {:error, UnsortableField.exception(field: name, resource: resource)}

      %{sortable?: true, destination: destination} ->
        validate_sortable_relationship_path(destination, rest)

      _ ->
        {:error, NoSuchField.exception(field: first, resource: resource)}
    end
  end

  defp field_name(%Ash.Query.Calculation{calc_name: name}) when not is_nil(name), do: name
  defp field_name(%{name: name}), do: name

  defp get_type(resource, %Ash.Resource.Aggregate{} = aggregate) do
    case Ash.Query.Aggregate.aggregate_type(resource, aggregate) do
      {:ok, type, constraints} ->
        {type, constraints}

      _other ->
        nil
    end
  end

  defp get_type(_resource, field) do
    {field.type, field.constraints}
  end

  defp do_type_sortable?(resource, type, constraints) do
    # An `avg` aggregate's type is the short name `:float`.
    type = Ash.Type.get_type(type)

    if Ash.Type.embedded_type?(type) or
         Ash.Type.storage_stability(type, constraints || []) != :stable do
      false
    else
      Ash.DataLayer.data_layer_can?(
        resource,
        {:sort, Ash.Type.storage_type(type, constraints)}
      )
    end
  end

  defp call_handler(field, handler) when is_binary(field) and is_function(handler, 1) do
    handler.(field)
  end

  defp call_handler(_, _), do: nil

  defp related_field(resource, path, field, only_public?, input, acc \\ [])

  defp related_field(resource, [], field, only_public?, input, acc) do
    case do_get_field(resource, field, only_public?, input) do
      {:error, error} ->
        {:error, error}

      {:ok, field} ->
        with :ok <- validate_sortable(resource, field) do
          {type, constraints} = get_type(resource, field)
          {:ok, Enum.reverse(acc), field, type, constraints}
        end
    end
  end

  defp related_field(resource, [first | rest], field, only_public?, input, acc) do
    case do_get_relationship(resource, first, only_public?) do
      %{sortable?: false, name: name} ->
        {:error, UnsortableField.exception(field: name, resource: resource)}

      # Sorting through a to-many relationship would produce a row per related record
      %{cardinality: :many, name: name} ->
        {:error, UnsortableField.exception(field: name, resource: resource, reason: :to_many)}

      %{sortable?: true, destination: destination, name: name} ->
        related_field(destination, rest, field, only_public?, input, [name | acc])

      _ ->
        {:error, NoSuchField.exception(field: field, resource: resource)}
    end
  end

  @doc """
  Reverses an Ash sort statement.
  """
  def reverse(sort) when is_list(sort) do
    Enum.map(sort, &reverse/1)
  end

  def reverse(sort) when is_atom(sort) do
    reverse({sort, :asc})
  end

  def reverse({key, {order, args}}) do
    {key, {reverse_order(order), args}}
  end

  def reverse({key, order}) do
    {key, reverse_order(order)}
  end

  defp reverse_order(:asc), do: :desc
  defp reverse_order(:desc), do: :asc
  defp reverse_order(:asc_nils_last), do: :desc_nils_first
  defp reverse_order(:asc_nils_first), do: :desc_nils_last
  defp reverse_order(:desc_nils_first), do: :asc_nils_last
  defp reverse_order(:desc_nils_last), do: :asc_nils_first

  @doc """
  A utility for sorting a list of records at runtime.

  For example:

      Ash.Sort.runtime_sort([record1, record2, record3], name: :asc, type: :desc_nils_last)

  Keep in mind that it is unrealistic to expect this runtime sort to always
  be exactly the same as a sort that may have been applied by your data layer.
  This is especially true for strings. For example, `Postgres` strings have a
  collation that affects their sorting, making it unpredictable from the perspective
  of a tool using the database: https://www.postgresql.org/docs/current/collation.html
  """
  defdelegate runtime_sort(results, sort, opts \\ []), to: Ash.Actions.Sort
end
