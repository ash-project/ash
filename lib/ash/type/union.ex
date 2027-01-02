# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Type.Union do
  @include_source_by_default Application.compile_env(
                               :ash,
                               :include_embedded_source_by_default?,
                               true
                             )
  @constraints [
    storage: [
      type: {:one_of, [:type_and_value, :map_with_tag]},
      default: :type_and_value,
      doc: """
      How the value will be stored when persisted.

      `:type_and_value` will store the type and value in a map like so `{type: :type_name, value: the_value}`
      `:map_with_tag` will store the value directly. This only works if all types have a `tag` and `tag_value` configured.
      """
    ],
    include_source?: [
      type: :boolean,
      default: @include_source_by_default,
      doc:
        "Whether to include the source changeset in the context. Defaults to the value of `config :ash, :include_embedded_source_by_default`, or `true`. In 4.x, the default will be `false`."
    ],
    types: [
      type: {:custom, __MODULE__, :union_types, []},
      doc: """
      The types to be unioned, a map of an identifier for the enum value to its configuration.

      When using `tag` and `tag_value` we are referring to a map key that must equal a certain value
      in order for the value to be considered an instance of that type.

      For example:

          types:  [
            int: [
              type: :integer,
              constraints: [
                max: 10
              ]
            ],
            object: [
              type: MyObjectType,
              # The default value is `true`
              # this passes the tag key/value to the nested type
              # when casting input
              cast_tag?: true,
              tag: :type,
              tag_value: "my_object"
            ],
            other_object: [
              type: MyOtherObjectType,
              cast_tag?: true,
              tag: :type,
              tag_value: "my_other_object"
            ],
            other_object_without_type: [
              type: MyOtherObjectTypeWithoutType,
              cast_tag?: false,
              tag: :type,
              tag_value: nil
            ]
          ]

      IMPORTANT:

      This is stored as a map under the hood. Filters over the data will need to take this into account.

      Additionally, if you are not using a tag, a value will be considered to be of the given type if it successfully casts.
      This means that, for example, if you try to cast `"10"` as a union of a string and an integer, it will end up as `"10"` because
      it is a string. If you put the integer type ahead of the string type, it will cast first and `10` will be the value.

      Each union arm also accepts `init?: false`, which skips compile-time
      initialisation of that arm's type constraints. Use this to break recursive
      type references.
      """
    ]
  ]

  @impl true
  def referenced_types(constraints), do: Ash.Type.field_referenced_types(constraints[:types])

  @impl true
  def init(constraints) do
    if is_list(constraints[:types]) do
      constraints[:types]
      |> List.wrap()
      |> Enum.reduce_while({:ok, []}, fn {name, config}, {:ok, types} ->
        type = config[:type]
        constraints = config[:constraints] || []

        if Keyword.get(config, :init?, true) do
          case Ash.Type.init(type, constraints) do
            {:ok, constraints} ->
              {:cont, {:ok, [{name, Keyword.put(config, :constraints, constraints)} | types]}}

            {:error, error} ->
              {:halt, {:error, error}}
          end
        else
          {:cont, {:ok, [{name, config} | types]}}
        end
      end)
      |> case do
        {:ok, types} ->
          {:ok, Keyword.put(constraints, :types, types)}

        {:error, error} ->
          {:error, error}
      end
    else
      {:error, "types must be a list, got `#{constraints[:types]}`"}
    end
  end

  @doc false
  def union_types(value) do
    {:ok,
     Enum.reduce(value, [], fn {name, config}, types ->
       config =
         Keyword.update!(config, :type, fn type ->
           Ash.Type.get_type(type)
         end)

       if config[:type] == Ash.Union do
         config
         |> Keyword.update!(:constraints, fn constraints ->
           Keyword.update!(constraints, :types, fn types ->
             {:ok, types} = union_types(types)
             types
           end)
         end)
         |> Keyword.get(:constraints)
         |> Keyword.get(:types)
         |> Enum.reduce(types, fn {new_name, new_config}, types ->
           if types[new_name] do
             raise "Detected a conflict in nested union type names. They must be unique all the way down."
           else
             Keyword.put(types, new_name, new_config)
           end
         end)
       else
         Keyword.put(types, name, config)
       end
     end)
     |> Keyword.new(fn {key, config} ->
       type = Ash.Type.get_type(config[:type])
       Code.ensure_compiled!(unwrap_type(type))

       if !Ash.Type.ash_type?(type) do
         raise """
         Unknown type in union type \"#{key}\": #{inspect(config[:type])}
         """
       end

       {key, config |> Keyword.put(:type, type)}
     end)}
  end

  defp unwrap_type({:array, type}), do: unwrap_type(type)
  defp unwrap_type(type), do: type

  @moduledoc """
  A union between multiple types, distinguished with a tag or by attempting to validate.

  Union types allow you to define attributes that can hold values of different types. There are two
  main strategies for distinguishing between types:

  1. **Tagged unions** - Uses a specific field (tag) and value (tag_value) to identify the type
  2. **Untagged unions** - Attempts to cast the value against each type in order until one succeeds

  ## Basic Usage

  Define a union type in an attribute:

      attribute :content, :union,
        constraints: [
          types: [
            text: [type: :string],
            number: [type: :integer],
            flag: [type: :boolean]
          ]
        ]

  Values are wrapped in an `%Ash.Union{}` struct with `:type` and `:value` fields:

      # Reading union values
      %Ash.Union{type: :text, value: "Hello"}
      %Ash.Union{type: :number, value: 42}

  ## Tagged Unions

  Tagged unions use a discriminator field to identify the type. This is more reliable but requires
  the data to include the tag field:

      attribute :data, :union,
        constraints: [
          types: [
            user: [
              type: :map,
              tag: :type,
              tag_value: "user"
            ],
            admin: [
              type: :map,
              tag: :type,
              tag_value: "admin"
            ]
          ]
        ]

  Input data must include the tag field:

      # Valid inputs
      %{type: "user", name: "John", email: "john@example.com"}
      %{type: "admin", name: "Jane", permissions: ["read", "write"]}

  ### Tag Options

  - `tag` - The field name to check (e.g., `:type`, `:kind`, `:__type__`)
  - `tag_value` - The expected value for this type (string, atom, or nil)
  - `cast_tag?` - Whether to include the tag in the final value (default: `true`)

  When `cast_tag?: false`, the tag field is removed from the final value.

  ## Untagged Unions

  Without tags, union types attempt to cast values against each type in order:

      attribute :flexible, :union,
        constraints: [
          types: [
            integer: [type: :integer],
            string: [type: :string]
          ]
        ]

  **Order matters!** The first successful cast wins:

      # "42" would be cast as :integer (42), not :string ("42")
      # if integer comes first in the types list

  ## Mixed Tagged and Untagged Types

  You can mix tagged and untagged types within a single union. Tagged types are checked first
  by their tag values, and if no tagged type matches, untagged types are tried in order:

      attribute :flexible_data, :union,
        constraints: [
          types: [
            # Tagged types - checked first by tag
            user: [
              type: :map,
              tag: :type,
              tag_value: "user"
            ],
            admin: [
              type: :map,
              tag: :type,
              tag_value: "admin"
            ],
            # Untagged types - tried in order if no tag matches
            number: [type: :integer],
            text: [type: :string]
          ]
        ]

  This allows for both explicit type identification (via tags) and fallback casting:

      # Tagged - uses :type field to determine it's a user
      %{type: "user", name: "John"}

      # Untagged - tries :integer first, then :string
      42        # -> %Ash.Union{type: :number, value: 42}
      "hello"   # -> %Ash.Union{type: :text, value: "hello"}

  ## Storage Modes

  Union values can be stored in different formats:

  ### `:type_and_value` (default)

  Stores as a map with explicit type and value fields:

      # Stored as: %{"type" => "text", "value" => "Hello"}

  ### `:map_with_tag`

  Stores the value directly (requires all types to have tags):

      # Stored as: %{"type" => "user", "name" => "John", "email" => "john@example.com"}

      constraints: [
        storage: :map_with_tag,
        types: [
          user: [type: :map, tag: :type, tag_value: "user"],
          admin: [type: :map, tag: :type, tag_value: "admin"]
        ]
      ]

  ## Embedded Resources

  Union types work seamlessly with embedded resources:

      attribute :contact_info, :union,
        constraints: [
          types: [
            email: [
              type: EmailContact,
              tag: :type,
              tag_value: "email"
            ],
            phone: [
              type: PhoneContact,
              tag: :type,
              tag_value: "phone"
            ]
          ]
        ]

  ## Arrays of Unions

  Union types support arrays using the standard `{:array, :union}` syntax:

      attribute :mixed_data, {:array, :union},
        constraints: [
          items: [
            types: [
              text: [type: :string],
              number: [type: :integer]
            ]
          ]
        ]

  ## Advanced Input Formats

  Union types support multiple input formats for flexibility:

  ### Direct Union Struct

      %Ash.Union{type: :text, value: "Hello"}

  ### Tagged Map (when tags are configured)

      %{type: "text", content: "Hello"}

  ### Explicit Union Format

      %{
        "_union_type" => "text",
        "_union_value" => "Hello"
      }

      # Or with the value merged in
      %{
        "_union_type" => "text",
        "content" => "Hello"
      }

  ## Nested Unions

  Unions can contain other union types. All type names must be unique across the entire
  nested structure:

      types: [
        simple: [type: :string],
        complex: [
          type: :union,
          constraints: [
            types: [
              # Names must be unique - can't reuse 'simple'
              nested_text: [type: :string],
              nested_num: [type: :integer]
            ]
          ]
        ]
      ]

  ## Loading and Calculations

  Union types support loading related data when member types are loadable (like embedded resources):

      # Load through all union types
      query |> Ash.Query.load(union_field: :*)

      # Load through specific type
      query |> Ash.Query.load(union_field: [user: [:profile, :preferences]])

  ## Error Handling

  Union casting provides detailed error information:

  - **Tagged unions**: Clear errors when tags don't match expected values
  - **Untagged unions**: Aggregated errors from all attempted type casts
  - **Array unions**: Errors include index and path information for debugging

  ## NewType Integration

  Create reusable union types with `Ash.Type.NewType`:

      defmodule MyApp.Types.ContactMethod do
        use Ash.Type.NewType,
          subtype_of: :union,
          constraints: [
            types: [
              email: [type: :string, constraints: [match: ~r/@/]],
              phone: [type: :string, constraints: [match: ~r/^\d+$/]]
            ]
          ]
      end

  ## Performance Considerations

  - **Tagged unions** are more efficient as they avoid trial-and-error casting
  - **Type order matters** in untagged unions - put more specific types first
  - **Use constraints** on member types to fail fast on invalid data

  ## Constraints

  #{Spark.Options.docs(@constraints)}
  """
  use Ash.Type

  @impl true
  def constraints, do: @constraints

  @constraints_schema Spark.Options.new!(@constraints)

  @impl true
  def constraints_schema, do: @constraints_schema

  @impl true
  def matches_type?(%Ash.Union{type: type, value: value}, constraints) do
    Ash.Type.matches_type?(constraints[:types][type], value)
  end

  ## Find the minimal supported type?
  @impl true
  def storage_type(_), do: :map

  @impl true
  def equal?(left, right), do: equal?(left, right, [])

  @impl true
  def equal?(
        %Ash.Union{type: type_name, value: left},
        %Ash.Union{type: type_name, value: right},
        constraints
      ) do
    case constraints[:types][type_name] do
      nil ->
        left == right

      config ->
        Ash.Type.equal?(config[:type], left, right, config[:constraints] || [])
    end
  end

  def equal?(left, right, _constraints), do: left == right

  @impl true
  def acts_as(_), do: :map

  @impl true
  def storage_stability(constraints) do
    constraints
    |> Keyword.get(:types, [])
    |> List.wrap()
    |> Enum.map(fn {_name, config} ->
      Ash.Type.storage_stability(config[:type], config[:constraints] || [])
    end)
    |> Ash.Type.least_stable_storage()
  end

  def loaded?(%Ash.Union{type: type, value: value}, path_to_load, constraints, opts) do
    config = constraints[:types][type]

    if opts[:type] == :request do
      case path_to_load do
        [:* | rest] ->
          Ash.Type.loaded?(config[:type], value, rest, config[:constraints], opts)

        [^type | rest] ->
          Ash.Type.loaded?(config[:type], value, rest, config[:constraints], opts)

        [first | _rest] ->
          if Enum.any?(constraints[:types], fn {key, _} -> key == first end) do
            true
          else
            false
          end

        [] ->
          true
      end
    else
      case path_to_load do
        [:value | rest] ->
          Ash.Type.loaded?(config[:type], value, rest, config[:constraints], opts)

        [] ->
          true

        _ ->
          false
      end
    end
  end

  @impl true
  def load(unions, load, constraints, context) do
    load = load || []

    if Enum.any?(constraints[:types], fn {_name, config} ->
         Ash.Type.can_load?(config[:type], config[:constraints])
       end) do
      unions
      |> Stream.with_index()
      |> Stream.map(fn {item, index} ->
        Map.put(item, :__index__, index)
      end)
      |> Enum.group_by(& &1.type)
      |> Enum.reduce_while({:ok, []}, fn {name, values}, {:ok, acc} ->
        value_indexes_to_full_index =
          values
          |> Enum.with_index()
          |> Map.new(fn {value, index} ->
            {index, value.__index__}
          end)

        values = Enum.map(values, & &1.value)

        our_load =
          if load[:*] || load[name] do
            List.wrap(load[:*]) ++ List.wrap(load[name])
          end

        type_config = constraints[:types][name]

        result =
          cond do
            is_nil(type_config) ->
              {:ok, values}

            our_load ->
              load_union_values(
                type_config[:type],
                values,
                our_load,
                type_config[:constraints],
                context
              )

            true ->
              type = type_config[:type]
              type_constraints = type_config[:constraints]

              if Ash.Type.can_load?(type, type_constraints) do
                load_union_values(type, values, [], type_constraints, context)
              else
                {:ok, values}
              end
          end

        case result do
          {:ok, values} ->
            values_with_index =
              values
              |> Enum.with_index()
              |> Enum.map(fn {value, index} ->
                Map.put(
                  %Ash.Union{value: value, type: name},
                  :__index__,
                  Map.get(value_indexes_to_full_index, index)
                )
              end)

            {:cont, {:ok, [values_with_index | acc]}}

          {:error, error} ->
            {:halt, {:error, error}}
        end
      end)
      |> case do
        {:ok, batches} ->
          {:ok,
           batches
           |> Stream.flat_map(& &1)
           |> Enum.sort_by(& &1.__index__)
           |> Enum.map(&Map.delete(&1, :__index__))}

        {:error, error} ->
          {:error, error}
      end
    else
      {:ok, unions}
    end
  end

  # Flatten array-member values into one batched leaf load, then regroup per union.
  defp load_union_values({:array, inner} = type, values, load, constraints, context) do
    shapes =
      Enum.map(values, fn
        value when is_list(value) -> length(value)
        other -> other
      end)

    flat =
      Enum.flat_map(values, fn
        value when is_list(value) -> value
        _ -> []
      end)

    inner_result =
      case inner do
        {:array, _} ->
          load_union_values(inner, flat, load, constraints[:items] || [], context)

        _ ->
          Ash.Type.load(type, flat, load, constraints, context)
      end

    case inner_result do
      {:ok, loaded} -> {:ok, regroup_union_values(loaded, shapes)}
      {:error, error} -> {:error, error}
    end
  end

  defp load_union_values(type, values, load, constraints, context) do
    Ash.Type.load(type, values, load, constraints, context)
  end

  defp regroup_union_values(loaded, shapes) do
    {regrouped, []} =
      Enum.map_reduce(shapes, loaded, fn
        length, remaining when is_integer(length) -> Enum.split(remaining, length)
        passthrough, remaining -> {passthrough, remaining}
      end)

    regrouped
  end

  def generator(constraints) do
    constraints[:types]
    |> Enum.map(fn {name, config} ->
      config[:type]
      |> Ash.Type.generator(config[:constraints] || [])
      |> StreamData.map(fn value ->
        %Ash.Union{type: name, value: value}
      end)
    end)
    |> StreamData.one_of()
  end

  @impl Ash.Type
  def merge_load(left, right, constraints, context) do
    constraints[:types]
    |> Enum.reduce_while({:ok, []}, fn {name, config}, {:ok, acc} ->
      merged =
        [left[name], right[name], left[:*], right[:*]]
        |> Enum.reject(&is_nil/1)
        |> case do
          [] ->
            {:ok, []}

          load_statements ->
            Enum.reduce_while(load_statements, {:ok, []}, fn load_statement, {:ok, merged} ->
              if merged in [nil, [], %{}] do
                {:cont, {:ok, load_statement}}
              else
                case Ash.Type.merge_load(
                       config[:type],
                       merged,
                       load_statement,
                       config[:constraints],
                       context
                     ) do
                  {:ok, merged} -> {:cont, {:ok, merged}}
                  {:error, error} -> {:halt, {:error, error}}
                  :error -> {:halt, :error}
                end
              end
            end)
        end

      case merged do
        {:ok, empty} when empty in [nil, []] ->
          {:cont, {:ok, acc}}

        {:ok, merged} ->
          {:cont, {:ok, Keyword.put(acc, name, merged)}}

        {:error, error} ->
          {:halt, {:error, error}}

        :error ->
          {:halt, :error}
      end
    end)
  end

  @impl Ash.Type
  def get_rewrites(merged_load, calculation, path, constraints) do
    merged_load
    |> Enum.flat_map(fn {key, type_load} ->
      if Ash.Type.can_load?(
           constraints[:types][key][:type],
           constraints[:types][key][:constraints] || []
         ) do
        constraints[:types][key][:type]
        |> Ash.Type.get_rewrites(
          type_load,
          calculation,
          path,
          constraints[:types][key][:constraints] || []
        )
        |> Enum.map(fn {{rewrite_path, data, name, load}, source} ->
          {{[key | rewrite_path], data, name, load}, source}
        end)
      else
        []
      end
    end)
  end

  @impl Ash.Type
  def rewrite(value, rewrites, constraints) do
    type_rewrites =
      Enum.flat_map(rewrites, fn
        {:cleanup_field_auth, further} ->
          [{:cleanup_field_auth, further[value.type] || []}]

        {{[first | path_rest], data, name, load}, source} ->
          if first == value.type do
            [{{path_rest, data, name, load}, source}]
          else
            []
          end

        _ ->
          []
      end)

    Map.update!(
      value,
      :value,
      &Ash.Type.rewrite(
        constraints[:types][value.type][:type],
        &1,
        type_rewrites,
        constraints[:types][value.type][:constraints] || []
      )
    )
  end

  @impl true
  def cast_input(nil, _), do: {:ok, nil}

  def cast_input(%Ash.Union{value: value, type: type_name}, constraints) do
    case try_cast_type(value, constraints, type_name, constraints[:types][type_name], [], false) do
      {_, {:ok, value}} ->
        {:ok, value}

      {_, {:expose_error, errors}} ->
        {:error, errors}

      {_, {:error, error}} ->
        {:error, List.flatten(Keyword.values(error))}
    end
  end

  def cast_input(%{"_union_type" => union_type, "_union_value" => value}, constraints) do
    case Enum.find(constraints[:types], fn {key, _} ->
           to_string(key) == union_type
         end) do
      {type, _config} ->
        cast_input(%Ash.Union{value: value, type: type}, constraints)

      _ ->
        cast_input(Map.delete(value, "_union_type"), constraints)
    end
  end

  def cast_input(%{"_union_type" => union_type} = value, constraints) do
    case Enum.find(constraints[:types], fn {key, _} ->
           to_string(key) == union_type
         end) do
      {type, _config} ->
        cast_input(%Ash.Union{value: Map.delete(value, "_union_type"), type: type}, constraints)

      _ ->
        cast_input(Map.delete(value, "_union_type"), constraints)
    end
  end

  def cast_input(value, constraints) do
    types = constraints[:types] || []

    types
    |> Enum.reduce_while({:error, []}, fn {type_name, config}, {:error, errors} ->
      try_cast_type(value, constraints, type_name, config, errors)
    end)
    |> case do
      {:error, errors} when is_binary(errors) ->
        {:error, errors}

      {:error, errors} ->
        {:error, error_message(errors)}

      {:expose_error, errors} ->
        {:error, errors}

      {:ok, value} ->
        {:ok, value}

      value ->
        value
    end
  end

  defp try_cast_type(value, constraints, type_name, config, errors, tags_must_match? \\ true) do
    type = config[:type]

    if is_map(value) && config[:tag] do
      tag_value = config[:tag_value]

      value =
        if Ash.Type.embedded_type?(type) && !is_struct(value) do
          Enum.reduce(Ash.Resource.Info.attributes(type), value, fn attr, value ->
            with {:array, _nested_type} <- attr.type,
                 true <- has_key?(value, attr.name) do
              update_key(value, attr.name, fn value ->
                if is_map(value) && !is_struct(value) do
                  Map.values(value)
                else
                  value
                end
              end)
            else
              _ ->
                value
            end
          end)
        else
          value
        end

      if !tags_must_match? || tags_equal?(tag_value, get_tag(value, config[:tag])) do
        value =
          if Keyword.get(config, :cast_tag?, true) do
            value
          else
            Map.drop(value, [config[:tag], to_string(config[:tag])])
          end

        config_constraints =
          if Ash.Type.embedded_type?(config[:type]) do
            Keyword.put(config[:constraints] || [], :__union_tag__, config[:tag])
          else
            config[:constraints] || []
          end

        constraints_with_include_source =
          if Ash.Type.embedded_type?(config[:type]) and
               function_exported?(config[:type], :include_source, 2) do
            Keyword.put_new_lazy(config_constraints, :include_source?, fn ->
              Keyword.get(constraints, :include_source?, @include_source_by_default)
            end)
          else
            config_constraints
          end

        constraints_with_source =
          Ash.Type.include_source(
            config[:type],
            constraints[:__source__],
            constraints_with_include_source
          )

        case Ash.Type.cast_input(
               type,
               value,
               constraints_with_source
             ) do
          {:ok, value} ->
            case Ash.Type.apply_constraints(type, value, constraints_with_source) do
              {:ok, value} ->
                {:halt,
                 {:ok,
                  %Ash.Union{
                    value: value,
                    type: type_name
                  }}}

              {:error, other} ->
                {:halt, {:expose_error, other}}
            end

          {:error, other} ->
            {:halt, {:expose_error, other}}

          :error ->
            {:halt, {:error, "is not a valid #{type_name}"}}
        end
      else
        {:cont,
         {:error,
          Keyword.put(errors, type_name, "#{config[:tag]} does not equal #{config[:tag_value]}")}}
      end
    else
      if config[:tag] do
        {:cont, {:error, Keyword.put(errors, type_name, "is not a map")}}
      else
        case Ash.Type.cast_input(type, value, config[:constraints] || []) do
          {:ok, value} ->
            case Ash.Type.apply_constraints(type, value, config[:constraints] || []) do
              {:ok, value} ->
                {:halt,
                 {:ok,
                  %Ash.Union{
                    value: value,
                    type: type_name
                  }}}

              {:error, other} ->
                {:cont, {:error, Keyword.put(errors, type_name, other)}}
            end

          {:error, other} ->
            {:cont, {:error, Keyword.put(errors, type_name, other)}}

          :error ->
            {:cont, {:error, Keyword.put(errors, type_name, "is invalid")}}
        end
      end
    end
  end

  defp get_tag(map, tag) do
    Map.get(map, tag, Map.get(map, to_string(tag)))
  end

  defp tags_equal?(tag_value, their_tag_value) do
    cond do
      is_atom(tag_value) ->
        their_tag_value == tag_value || their_tag_value == to_string(tag_value)

      is_binary(tag_value) && is_atom(their_tag_value) ->
        to_string(their_tag_value) == tag_value

      true ->
        their_tag_value == tag_value
    end
  end

  defp has_key?(map, key) do
    Map.has_key?(map, key) || Map.has_key?(map, to_string(key))
  end

  defp update_key(map, key, func) do
    cond do
      Map.has_key?(map, key) ->
        Map.update!(map, key, func)

      Map.has_key?(map, to_string(key)) ->
        Map.update!(map, to_string(key), func)

      true ->
        map
    end
  end

  defp error_message(errors) do
    "No union type matched\n" <>
      Enum.map_join(errors, "\n", fn {key, errors} ->
        "  #{key}: #{inspect(errors)}"
      end)
  end

  @impl true
  def cast_stored(nil, _), do: {:ok, nil}

  # stored values are in the embedded format (see `dump_to_native/2`),
  # so they are loaded with `cast_from_embedded`
  def cast_stored(value, constraints) when is_map(value) do
    cast_union(value, constraints, &Ash.Type.cast_from_embedded/3)
  end

  def cast_stored(_, _), do: :error

  @impl true
  def dump_to_native(nil, _), do: {:ok, nil}

  # the inner value is dumped with `dump_to_embedded` because the dumped map
  # is JSON-encoded by data layers, and `dump_to_native` may produce values
  # that are not JSON-safe (e.g. raw binaries for `:binary`/`:uuid_v7`)
  def dump_to_native(%Ash.Union{value: value, type: type_name}, union_constraints) do
    dump_union(value, type_name, union_constraints, &Ash.Type.dump_to_embedded/3)
  end

  @impl true
  def dump_to_embedded(nil, _), do: {:ok, nil}

  def dump_to_embedded(%Ash.Union{value: value, type: type_name}, union_constraints) do
    dump_union(value, type_name, union_constraints, &Ash.Type.dump_to_embedded/3)
  end

  def dump_to_embedded(_, _), do: :error

  @impl true
  def cast_from_embedded(nil, _), do: {:ok, nil}

  def cast_from_embedded(value, constraints) when is_map(value) do
    cast_union(value, constraints, &Ash.Type.cast_from_embedded/3)
  end

  def cast_from_embedded(_, _), do: :error

  defp cast_union(value, constraints, cast_fn) do
    types = constraints[:types] || []

    case constraints[:storage] do
      :type_and_value ->
        case value do
          %{"type" => type, "value" => value} ->
            type =
              if is_binary(type) do
                String.to_existing_atom(type)
              else
                type
              end

            case Keyword.fetch(types, type) do
              {:ok, config} ->
                case cast_fn.(config[:type], value, config[:constraints]) do
                  {:ok, casted_value} ->
                    {:ok, %Ash.Union{value: casted_value, type: type}}

                  other ->
                    other
                end

              other ->
                other
            end

          _ ->
            :error
        end

      :map_with_tag ->
        case Enum.find(types, fn {_type_name, config} ->
               if !(config[:tag] && config[:tag_value]) do
                 raise "Found a type without a tag when using the `:map_with_tag` storage constraint. Constraints: #{inspect(constraints)}"
               end

               their_tag_value = get_tag(value, config[:tag])

               tags_equal?(config[:tag_value], their_tag_value)
             end) do
          nil ->
            :error

          {type_name, config} ->
            case cast_fn.(config[:type], value, config[:constraints]) do
              {:ok, casted_value} ->
                {:ok, %Ash.Union{value: casted_value, type: type_name}}

              other ->
                other
            end
        end
    end
  end

  defp dump_union(value, type_name, union_constraints, dump_fn) do
    type = union_constraints[:types][type_name][:type]

    if type do
      constraints = union_constraints[:types][type_name][:constraints] || []

      case union_constraints[:storage] do
        :type_and_value ->
          case dump_fn.(type, value, constraints) do
            {:ok, value} ->
              {:ok, %{"type" => type_name, "value" => value}}

            other ->
              other
          end

        :map_with_tag ->
          config = union_constraints[:types][type_name]

          if !(config[:tag] && config[:tag_value]) do
            raise "Found a type without a tag when using the `:map_with_tag` storage constraint. Constraints: #{inspect(union_constraints)}"
          end

          case dump_fn.(
                 type,
                 value,
                 constraints
               ) do
            {:error, error} ->
              {:error, error}

            {:ok, nil} ->
              {:ok, nil}

            {:ok, value} ->
              value =
                value
                |> Map.drop([config[:tag], to_string(config[:tag])])
                |> Map.put(config[:tag], config[:tag_value])

              {:ok, value}
          end
      end
    else
      :error
    end
  end

  @impl true
  def handle_change(nil, nil, _constraints),
    do: {:ok, nil}

  def handle_change(nil, %Ash.Union{type: type_name, value: new_value}, constraints),
    do: do_handle_change(type_name, nil, new_value, constraints)

  def handle_change(%Ash.Union{type: type_name, value: old_value}, nil, constraints),
    do: do_handle_change(type_name, old_value, nil, constraints)

  def handle_change(
        %Ash.Union{type: type_name, value: old_value},
        %Ash.Union{type: type_name, value: new_value},
        constraints
      ),
      do: do_handle_change(type_name, old_value, new_value, constraints)

  def handle_change(
        %Ash.Union{},
        %Ash.Union{type: type_name, value: new_value},
        constraints
      ),
      do: do_handle_change(type_name, nil, new_value, constraints)

  defp do_handle_change(type_name, old_value, new_value, constraints) do
    with {:ok, type_configs} <- Keyword.fetch(constraints, :types),
         {:ok, type_config} <- Keyword.fetch(type_configs, type_name),
         {:ok, type} <- Keyword.fetch(type_config, :type),
         type_constraints <- Keyword.get(type_config, :constraints, []),
         type <- Ash.Type.get_type(type),
         {:ok, new_value} <- Ash.Type.handle_change(type, old_value, new_value, type_constraints) do
      {:ok, %Ash.Union{type: type_name, value: new_value}}
    end
  end

  @impl true
  def prepare_change_array(
        old_values,
        new_values,
        constraints
      ) do
    if Enum.any?(constraints[:types] || [], fn {_name, config} ->
         Ash.Type.prepare_change_array?(config[:type])
       end) do
      old_values_by_type =
        old_values
        |> List.wrap()
        |> Stream.with_index()
        |> Stream.map(fn {item, index} ->
          Map.put(item, :__index__, index)
        end)
        |> Enum.group_by(& &1.type, & &1.value)

      new_values
      |> Stream.with_index()
      |> Stream.map(fn {item, index} ->
        if is_map(item) do
          Map.put(item, :__index__, index)
        else
          {:untagged, item, index}
        end
      end)
      |> Enum.group_by(
        fn
          {:untagged, _item, _index} ->
            :__ash_untagged_unions__

          %Ash.Union{type: type} ->
            type

          item ->
            Enum.find_value(
              constraints[:types] || [],
              :__ash_untagged_unions__,
              fn {name, config} ->
                field = config[:tag]
                tag = config[:tag_value]

                if field && tag && tags_equal?(get_tag(item, field), tag) do
                  name
                end
              end
            )
        end,
        fn
          %Ash.Union{value: value} = union ->
            {:union_value, value, :maps.get(:__index__, union, nil)}

          other ->
            other
        end
      )
      |> Enum.reduce_while({:ok, []}, fn
        {:__ash_untagged_unions__, values}, {:ok, acc} ->
          {:cont, {:ok, [values | acc]}}

        {name, new_values}, {:ok, acc} ->
          value_indexes_to_full_index =
            new_values
            |> Enum.with_index()
            |> Map.new(fn
              {{:union_value, _value, value_index}, index} ->
                {index, value_index}

              {value, index} ->
                {index, value.__index__}
            end)

          new_values =
            Enum.map(new_values, fn
              {:union_value, value, _} ->
                case value do
                  %{__index__: _} = value ->
                    Map.delete(value, :__index__)

                  value ->
                    value
                end

              value ->
                case value do
                  %{__index__: _} = value ->
                    Map.delete(value, :__index__)

                  value ->
                    value
                end
            end)

          type = constraints[:types][name][:type]
          type_constraints = constraints[:types][name][:constraints] || []

          type_constraints =
            if union_tag = constraints[:types][name][:tag] do
              Keyword.put(type_constraints, :__union_tag__, union_tag)
            else
              type_constraints
            end

          type_constraints =
            if Ash.Type.embedded_type?(type) do
              Keyword.put_new_lazy(type_constraints, :include_source?, fn ->
                Keyword.get(constraints, :include_source?, @include_source_by_default)
              end)
            else
              type_constraints
            end

          item_constraints =
            Ash.Type.include_source({:array, type}, constraints[:__source__],
              items: type_constraints
            )

          result =
            Ash.Type.prepare_change(
              {:array, type},
              old_values_by_type[name] || [],
              new_values,
              item_constraints
            )

          case result do
            {:ok, values} ->
              values_with_index =
                values
                |> Enum.with_index()
                |> Enum.map(fn {value, index} ->
                  Map.put(
                    %Ash.Union{value: value, type: name},
                    :__index__,
                    Map.get(value_indexes_to_full_index, index)
                  )
                end)

              {:cont, {:ok, [values_with_index | acc]}}

            {:error, error} ->
              {:halt, {:error, error}}
          end
      end)
      |> case do
        {:ok, batches} ->
          {:ok,
           batches
           |> Stream.flat_map(& &1)
           |> Enum.sort_by(fn
             {:untagged, _item, index} ->
               index

             item ->
               item.__index__
           end)
           |> Enum.map(fn
             {:untagged, item, _} ->
               item

             item ->
               Map.delete(item, :__index__)
           end)}

        {:error, error} ->
          {:error, error}
      end
    else
      {:ok, new_values}
    end
  end

  @impl true
  def include_source(constraints, changeset) do
    if Keyword.get(constraints, :include_source?, @include_source_by_default) do
      Keyword.put(constraints, :__source__, changeset)
    else
      constraints
    end
  end

  @impl true
  def handle_change_array(
        old_values,
        new_values,
        constraints
      ) do
    if Enum.any?(constraints[:types] || [], fn {_name, config} ->
         Ash.Type.handle_change_array?(config[:type])
       end) do
      old_values_by_type =
        old_values
        |> List.wrap()
        |> Stream.with_index()
        |> Stream.map(fn {item, index} ->
          Map.put(item, :__index__, index)
        end)
        |> Enum.group_by(& &1.type, & &1.value)

      new_values
      |> Stream.with_index()
      |> Stream.map(fn {item, index} ->
        Map.put(item, :__index__, index)
      end)
      |> Enum.group_by(& &1.type)
      |> Enum.reduce_while({:ok, []}, fn {name, new_values}, {:ok, acc} ->
        value_indexes_to_full_index =
          new_values
          |> Enum.with_index()
          |> Map.new(fn {value, index} ->
            {index, value.__index__}
          end)

        new_values = Enum.map(new_values, & &1.value)

        type = constraints[:types][name][:type]
        type_constraints = constraints[:types][name][:constraints] || []

        type_constraints =
          if union_tag = constraints[:types][name][:tag] do
            Keyword.put(type_constraints, :__union_tag__, union_tag)
          else
            type_constraints
          end

        result =
          Ash.Type.handle_change(
            {:array, type},
            old_values_by_type[name] || [],
            new_values,
            Keyword.put(constraints, :items, type_constraints)
          )

        case result do
          {:ok, values} ->
            values_with_index =
              values
              |> Enum.with_index()
              |> Enum.map(fn {value, index} ->
                Map.put(
                  %Ash.Union{value: value, type: name},
                  :__index__,
                  Map.get(value_indexes_to_full_index, index)
                )
              end)

            {:cont, {:ok, [values_with_index | acc]}}

          {:error, error} ->
            {:halt, {:error, error}}
        end
      end)
      |> case do
        {:ok, batches} ->
          {:ok,
           batches
           |> Stream.flat_map(& &1)
           |> Enum.sort_by(& &1.__index__)
           |> Enum.map(&Map.delete(&1, :__index__))}

        {:error, error} ->
          {:error, error}
      end
    else
      {:ok, new_values}
    end
  end

  @impl true
  def prepare_change(_old_value, nil, _constraints), do: {:ok, nil}

  def prepare_change(nil, new_value, constraints) do
    case cast_input(new_value, constraints) do
      {:ok, %Ash.Union{type: type_name, value: value}} ->
        do_prepare_change(type_name, nil, value, constraints)

      {:error, _} ->
        {:ok, new_value}
    end
  end

  def prepare_change(
        %Ash.Union{type: type_name, value: old_value},
        %Ash.Union{type: type_name, value: new_value},
        constraints
      ) do
    with {:ok, type_configs} <- Keyword.fetch(constraints, :types),
         {:ok, type_config} <- Keyword.fetch(type_configs, type_name),
         {:ok, type} <- Keyword.fetch(type_config, :type),
         type_constraints <- Keyword.get(type_config, :constraints, []),
         type_constraints <-
           Keyword.put(type_constraints, :__union_tag__, type_config[:tag]),
         type <- Ash.Type.get_type(type),
         {:ok, value} <- Ash.Type.prepare_change(type, old_value, new_value, type_constraints) do
      {:ok, %Ash.Union{type: type_name, value: value}}
    end
  end

  def prepare_change(
        %Ash.Union{},
        %Ash.Union{type: type_name, value: new_value},
        constraints
      ) do
    with {:ok, type_configs} <- Keyword.fetch(constraints, :types),
         {:ok, type_config} <- Keyword.fetch(type_configs, type_name),
         {:ok, type} <- Keyword.fetch(type_config, :type),
         type_constraints <- Keyword.get(type_config, :constraints, []),
         type_constraints <-
           Keyword.put(type_constraints, :__union_tag__, type_config[:tag]),
         type <- Ash.Type.get_type(type),
         {:ok, value} <- Ash.Type.prepare_change(type, nil, new_value, type_constraints) do
      {:ok, %Ash.Union{type: type_name, value: value}}
    end
  end

  def prepare_change(%Ash.Union{type: type_name, value: old_value}, new_value, constraints)
      when is_map(new_value) do
    constraints
    |> Keyword.get(:types, [])
    |> Keyword.get(type_name, [])
    |> Map.new()
    |> case do
      %{tag: field, tag_value: tag} ->
        if tags_equal?(get_tag(new_value, field), tag),
          do: do_prepare_change(type_name, old_value, new_value, constraints),
          else: {:ok, new_value}

      _ ->
        {:ok, new_value}
    end
  end

  def prepare_change(%Ash.Union{type: type_name, value: old_value}, new_value, constraints) do
    case cast_input(new_value, constraints) do
      {:ok, %Ash.Union{type: ^type_name, value: value}} ->
        do_prepare_change(type_name, old_value, value, constraints)

      {:ok, %Ash.Union{type: other_type, value: value}} ->
        do_prepare_change(other_type, nil, value, constraints)

      {:error, _} ->
        {:ok, new_value}
    end
  end

  @impl true
  def can_load?(constraints) do
    Enum.any?(constraints[:types], fn {_key, config} ->
      Ash.Type.can_load?(config[:type], config[:constraints])
    end)
  end

  defp do_prepare_change(type_name, old_value, new_value, constraints) do
    with {:ok, type_configs} <- Keyword.fetch(constraints, :types),
         {:ok, type_config} <- Keyword.fetch(type_configs, type_name),
         {:ok, type} <- Keyword.fetch(type_config, :type),
         type_constraints <- Keyword.get(type_config, :constraints, []),
         type_constraints <-
           Keyword.put(type_constraints, :__union_tag__, type_config[:tag]),
         type <- Ash.Type.get_type(type),
         {:ok, value} <- Ash.Type.prepare_change(type, old_value, new_value, type_constraints) do
      {:ok, %Ash.Union{type: type_name, value: value}}
    end
  end
end
