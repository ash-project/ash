# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

if !Code.ensure_loaded?(Comp) do
  defmodule Comp do
    @moduledoc """
    Provides utilities to implement and work with `Comparable` types
    """

    @type left :: term
    @type right :: term

    defmacro gt, do: :gt
    defmacro lt, do: :lt
    defmacro eq, do: :eq

    # Same-type primitives have no custom comparator, so `Any.To.Any` would
    # just apply `==`/`<`/`>`. Skip the dispatch struct entirely.
    defguardp primitive_pair(left, right)
              when (is_binary(left) and is_binary(right)) or
                     (is_number(left) and is_number(right)) or
                     (is_atom(left) and is_atom(right))

    @doc """
    Helper to define ordering relation for pair of types,
    accepts two `term :: type` pairs
    and block of code where relation is described.

    ## Examples

        iex> quote do
        ...>   use Comp
        ...>   defmodule Foo do
        ...>     defstruct [:value, :meta]
        ...>   end
        ...>   defmodule Bar do
        ...>     defstruct [:value, :meta]
        ...>   end
        ...>   defcomparable %Foo{value: left} :: Foo, %Foo{value: right} :: Foo do
        ...>     Comp.compare(left, right)
        ...>   end
        ...>   defcomparable %Foo{value: left} :: Foo, %Bar{value: right} :: Bar do
        ...>     Comp.compare(left, right)
        ...>   end
        ...>   defcomparable %Foo{value: left} :: Foo, right :: Integer do
        ...>     Comp.compare(left, right)
        ...>   end
        ...> end
        ...> |> Code.compile_quoted
        iex> quote do
        ...>   x = %Foo{value: 1, meta: 1}
        ...>   y = %Foo{value: 1, meta: 2}
        ...>   Comp.equal?(x, y) && Comp.equal?(y, x)
        ...> end
        ...> |> Code.eval_quoted
        ...> |> elem(0)
        true
        iex> quote do
        ...>   x = %Foo{value: 1, meta: 1}
        ...>   y = %Bar{value: 1, meta: 2}
        ...>   Comp.equal?(x, y) && Comp.equal?(y, x)
        ...> end
        ...> |> Code.eval_quoted
        ...> |> elem(0)
        true
        iex> quote do
        ...>   x = %Foo{value: 1, meta: 1}
        ...>   y = 1
        ...>   Comp.equal?(x, y) && Comp.equal?(y, x)
        ...> end
        ...> |> Code.eval_quoted
        ...> |> elem(0)
        true
    """
    defmacro defcomparable(
               {:"::", _, [left_expression, quoted_left_type]},
               {:"::", _, [right_expression, quoted_right_type]},
               do: code
             ) do
      {left_type, []} = Code.eval_quoted(quoted_left_type, [], __CALLER__)

      {right_type, []} = Code.eval_quoted(quoted_right_type, [], __CALLER__)

      lr_type =
        [Comparable, Type, left_type, To, right_type]
        |> Module.concat()

      rl_type =
        [Comparable, Type, right_type, To, left_type]
        |> Module.concat()

      lr_impl =
        quote do
          defmodule unquote(lr_type) do
            @fields [:left, :right]
            @enforce_keys @fields
            defstruct @fields
          end

          defimpl Comparable, for: unquote(lr_type) do
            def compare(%unquote(lr_type){
                  left: unquote(left_expression),
                  right: unquote(right_expression)
                }) do
              unquote(code)
            end
          end
        end

      if lr_type == rl_type do
        lr_impl
      else
        quote do
          unquote(lr_impl)

          defmodule unquote(rl_type) do
            @fields [:left, :right]
            @enforce_keys @fields
            defstruct @fields
          end

          defimpl Comparable, for: unquote(rl_type) do
            def compare(%unquote(rl_type){
                  left: unquote(right_expression),
                  right: unquote(left_expression)
                }) do
              unquote(code)
            end
          end
        end
      end
    end

    @doc """
    Is left term equal to right term?

    ## Examples

        iex> Comp.equal?(1, 1)
        true
        iex> Comp.equal?(1, :hello)
        false
    """
    @spec equal?(left, right) :: boolean
    def equal?(left, right) when primitive_pair(left, right), do: left == right

    def equal?(left, right) do
      left
      |> new(right)
      |> Comparable.compare() == eq()
    end

    @doc """
    Is left term not equal to right term?

    ## Examples

        iex> Comp.not_equal?(1, 1)
        false
        iex> Comp.not_equal?(1, :hello)
        true
    """
    @spec not_equal?(left, right) :: boolean
    def not_equal?(left, right) when primitive_pair(left, right), do: left != right

    def not_equal?(left, right) do
      left
      |> new(right)
      |> Comparable.compare() != eq()
    end

    @doc """
    Is left term greater than right term?

    ## Examples

        iex> Comp.greater_than?(1, 1)
        false
        iex> Comp.greater_than?(1, 2)
        false
        iex> Comp.greater_than?(2, 1)
        true
    """
    @spec greater_than?(left, right) :: boolean
    def greater_than?(left, right) when primitive_pair(left, right), do: left > right

    def greater_than?(left, right) do
      left
      |> new(right)
      |> Comparable.compare() == gt()
    end

    @doc """
    Is left term less than right term?

    ## Examples

        iex> Comp.less_than?(1, 1)
        false
        iex> Comp.less_than?(1, 2)
        true
        iex> Comp.less_than?(2, 1)
        false
    """
    @spec less_than?(left, right) :: boolean
    def less_than?(left, right) when primitive_pair(left, right), do: left < right

    def less_than?(left, right) do
      left
      |> new(right)
      |> Comparable.compare() == lt()
    end

    @doc """
    Is left term greater or equal to right term?

    ## Examples

        iex> Comp.greater_or_equal?(1, 1)
        true
        iex> Comp.greater_or_equal?(1, 2)
        false
        iex> Comp.greater_or_equal?(2, 1)
        true
    """
    @spec greater_or_equal?(left, right) :: boolean
    def greater_or_equal?(left, right) when primitive_pair(left, right), do: left >= right

    def greater_or_equal?(left, right) do
      left
      |> new(right)
      |> Comparable.compare() != lt()
    end

    @doc """
    Is left term less or equal to right term?

    ## Examples

        iex> Comp.less_or_equal?(1, 1)
        true
        iex> Comp.less_or_equal?(1, 2)
        true
        iex> Comp.less_or_equal?(2, 1)
        false
    """
    @spec less_or_equal?(left, right) :: boolean
    def less_or_equal?(left, right) when primitive_pair(left, right), do: left <= right

    def less_or_equal?(left, right) do
      left
      |> new(right)
      |> Comparable.compare() != gt()
    end

    @doc """
    Returns the biggest of the two given terms, if terms are equal - then the first one is returned

    ## Examples

        iex> Comp.max(1, 1)
        1
        iex> Comp.max(1, 2)
        2
        iex> Comp.max(2, 1)
        2
    """
    @spec max(left, right) :: left | right
    def max(left, right) do
      left
      |> new(right)
      |> Comparable.compare()
      |> case do
        gt() -> left
        lt() -> right
        eq() -> left
      end
    end

    @doc """
    Returns the smallest of the two given terms, if terms are equal - then the first one is returned

    ## Examples

        iex> Comp.min(1, 1)
        1
        iex> Comp.min(1, 2)
        1
        iex> Comp.min(2, 1)
        1
    """
    @spec min(left, right) :: left | right
    def min(left, right) do
      left
      |> new(right)
      |> Comparable.compare()
      |> case do
        gt() -> right
        lt() -> left
        eq() -> left
      end
    end

    def type_of(v) when is_atom(v), do: Atom
    def type_of(v) when is_bitstring(v), do: BitString
    def type_of(v) when is_float(v), do: Float
    def type_of(v) when is_function(v), do: Function
    def type_of(v) when is_integer(v), do: Integer
    def type_of(v) when is_pid(v), do: PID
    def type_of(v) when is_port(v), do: Port
    def type_of(v) when is_reference(v), do: Reference
    def type_of(v) when is_tuple(v), do: Tuple
    def type_of(v) when is_list(v), do: List
    def type_of(%t{}), do: t
    def type_of(v) when is_map(v), do: Map

    @doc """
    Compare left and right term

    ## Examples

        iex> Comp.compare(1, 2)
        :lt
        iex> Comp.compare(2, 1)
        :gt
        iex> Comp.compare(1, 1)
        :eq
    """
    @spec compare(left, right) :: Comparable.ord()
    def compare(left, right) when primitive_pair(left, right) do
      cond do
        left == right -> :eq
        left > right -> :gt
        true -> :lt
      end
    end

    def compare(left, right) do
      left
      |> new(right)
      |> Comparable.compare()
    end

    defp new(left, right) do
      %{__struct__: dispatch(type_of(left), type_of(right)), left: left, right: right}
    end

    # Elixir protocols dispatch on their first argument only. To dispatch on
    # both operand types, `Comparable` encodes the type pair into a synthetic
    # struct (`Comparable.Type.<L>.To.<R>`) and dispatches the protocol on that.
    # Resolving a pair to that module is a pure function of the two type atoms,
    # so memoize it rather than rebuilding the module name — and catching the
    # `ArgumentError` for every pair with no specific comparator — on every
    # single comparison.
    #
    # Whether it is cached at all depends on whether code can still change.
    # Comparators only ever appear, so the one way a cached answer can go stale
    # is a pair resolving to the `Any.To.Any` fallback before its own
    # comparator is implemented.
    #
    #   * `:embedded` — a release. Every module is loaded at boot and none
    #     arrives later, so the resolution is fixed for the life of the VM and
    #     `:persistent_term` can hold it once for every process.
    #
    #   * `:interactive` — `mix`, `iex`, tests. Code is loaded lazily and
    #     recompiled in place, so a comparator's atom can appear after a
    #     fallback was cached. Nothing is cached, which is what this did before.
    #
    # `memoize_dispatch/1` turns it on or off at runtime whatever the mode, and
    # `reset_dispatch/0` clears what has been cached. Both are needed where a
    # comparator can appear after a fallback was cached, and turning it on is
    # how a benchmark or a test observes the cached path at all, since both run
    # interactively.
    #
    # Being off means nothing is written, so a read is a `:persistent_term`
    # miss and the answer is resolved as it was before. The flag is therefore
    # only consulted when a pair is first resolved, never on a cached read.
    @memoize_flag {__MODULE__, :memoize_dispatch?}

    @doc """
    Turns memoization of the type-pair dispatch on or off, and clears it.

    Defaults to on in `:embedded` mode — a release, where every module is
    loaded at boot so a resolution cannot change — and off under `mix`, `iex`
    and tests, where code is loaded lazily and recompiled in place.

    Turn it on to measure or test the cached path, and off (or call
    `reset_dispatch/0`) after defining a comparator at runtime.
    """
    @spec memoize_dispatch(boolean()) :: :ok
    def memoize_dispatch(memoize?) when is_boolean(memoize?) do
      reset_dispatch()
      :persistent_term.put(@memoize_flag, memoize?)
    end

    @doc """
    Discards every memoized type-pair dispatch.

    Only needed when a comparator is defined after a pair has already been
    resolved, which in a release cannot happen.
    """
    @spec reset_dispatch() :: :ok
    def reset_dispatch do
      for {{__MODULE__, :dispatch, _, _} = key, _} <- :persistent_term.get() do
        :persistent_term.erase(key)
      end

      :ok
    end

    defp memoize_dispatch? do
      :persistent_term.get(@memoize_flag, :code.get_mode() == :embedded)
    end

    defp dispatch(left_type, right_type) do
      key = {__MODULE__, :dispatch, left_type, right_type}

      case :persistent_term.get(key, nil) do
        nil ->
          module = resolve_dispatch(left_type, right_type)
          if memoize_dispatch?(), do: :persistent_term.put(key, module)
          module

        module ->
          module
      end
    end

    defp resolve_dispatch(left_type, right_type) do
      Enum.find_value(
        [{left_type, right_type}, {left_type, Any}, {Any, right_type}],
        fn {left_type, right_type} -> implemented_dispatch(left_type, right_type) end
      ) || any_to_any()
    end

    defp implemented_dispatch(left_type, right_type) do
      lr_type = Module.safe_concat([Comparable, Type, left_type, To, right_type])
      if Comparable.impl_for(%{__struct__: lr_type}), do: lr_type
    rescue
      ArgumentError -> nil
    end

    defp any_to_any do
      [Comparable, Type, Any, To, Any]
      |> Module.safe_concat()
    end
  end
end
