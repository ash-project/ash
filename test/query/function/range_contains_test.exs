# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Query.Function.RangeContainsTest do
  use ExUnit.Case, async: true

  alias Ash.Query.Function.RangeContains

  defp r(lower, upper, bounds \\ :"[)"),
    do: %Ash.Range{lower: lower, upper: upper, bounds: bounds}

  defp contains?(range, value), do: RangeContains.evaluate(%{arguments: [range, value]})

  test "a nil argument is nil" do
    assert {:known, nil} = contains?(nil, 5)
    assert {:known, nil} = contains?(r(1, 10), nil)
  end

  test "holds a value between its bounds" do
    assert {:known, true} = contains?(r(1, 10), 5)
    assert {:known, false} = contains?(r(1, 10), 20)
  end

  test "a bound holds its own value only when inclusive" do
    assert {:known, true} = contains?(r(1, 10), 1)
    assert {:known, false} = contains?(r(1, 10), 10)
    assert {:known, true} = contains?(r(1, 10, :"[]"), 10)
    assert {:known, false} = contains?(r(1, 10, :"()"), 1)
  end

  test "holds a range that lies within it" do
    assert {:known, true} = contains?(r(1, 10), r(3, 5))
    assert {:known, true} = contains?(r(1, 10), r(1, 10))
    assert {:known, false} = contains?(r(1, 10), r(5, 20))
  end

  test "an unbounded end holds everything beyond it" do
    assert {:known, true} = contains?(r(nil, 10), -999)
    assert {:known, true} = contains?(r(1, nil), 999)
  end

  test "an empty range holds nothing but the empty range" do
    assert {:known, false} = contains?(Ash.Range.empty(), 5)
    assert {:known, true} = contains?(r(1, 10), Ash.Range.empty())
    assert {:known, true} = contains?(Ash.Range.empty(), Ash.Range.empty())
  end

  describe "type resolution" do
    defp range_ref(inner_type) do
      {:ok, constraints} = Ash.Type.init(Ash.Type.Range, inner_type: inner_type)

      ref = %Ash.Query.Ref{
        attribute: %Ash.Resource.Attribute{
          name: :during,
          type: Ash.Type.Range,
          constraints: constraints
        },
        relationship_path: [],
        resource: nil
      }

      {ref, Ash.Type.Range.type_parameter(constraints)}
    end

    test "a point resolves to the inner type, not to a range" do
      cases = [
        {:integer, 5},
        {:date, ~D[2026-03-01]},
        {:naive_datetime, ~N[2026-03-01 00:00:00]},
        {:datetime, ~U[2026-03-01 00:00:00Z]},
        {:utc_datetime_usec, ~U[2026-03-01 00:00:00.123456Z]}
      ]

      for {inner_type, point} <- cases do
        {ref, inner} = range_ref(inner_type)

        assert {[{Ash.Type.Range, _}, ^inner], {Ash.Type.Boolean, []}} =
                 Ash.Expr.determine_types(RangeContains, [ref, point])
      end
    end

    test "an expression of the inner type resolves as a point" do
      {ref, inner} = range_ref(:utc_datetime_usec)
      {:ok, now} = Ash.Query.Function.Now.new([])

      assert {[{Ash.Type.Range, _}, ^inner], {Ash.Type.Boolean, []}} =
               Ash.Expr.determine_types(RangeContains, [ref, now])
    end

    test "a range resolves to the range type" do
      {ref, _inner} = range_ref(:integer)

      assert {[{Ash.Type.Range, _}, {Ash.Type.Range, _}], {Ash.Type.Boolean, []}} =
               Ash.Expr.determine_types(RangeContains, [ref, r(2, 3)])
    end
  end
end
