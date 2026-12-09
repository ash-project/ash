# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Query.Function.RangeBoundsTest.CustomInteger do
  @moduledoc false
  use Ash.Type.NewType, subtype_of: :integer
end

defmodule Ash.Query.Function.RangeBoundsTest do
  use ExUnit.Case, async: true

  alias Ash.Query.Function.RangeLower
  alias Ash.Query.Function.RangeUpper
  alias Ash.Query.Operator.Eq
  alias Ash.Query.Operator.{GreaterThan, GreaterThanOrEqual, LessThan, LessThanOrEqual}

  defp r(lower, upper, bounds \\ :"[)"),
    do: %Ash.Range{lower: lower, upper: upper, bounds: bounds}

  defp lower(range), do: RangeLower.evaluate(%{arguments: [range]})
  defp upper(range), do: RangeUpper.evaluate(%{arguments: [range]})

  test "a nil range is nil" do
    assert {:known, nil} = lower(nil)
    assert {:known, nil} = upper(nil)
  end

  test "each end is returned as the inner type holds it" do
    assert {:known, 1} = lower(r(1, 10))
    assert {:known, 10} = upper(r(1, 10))
  end

  test "the value is returned whatever the inclusivity" do
    assert {:known, 1} = lower(r(1, 10, :"(]"))
    assert {:known, 10} = upper(r(1, 10, :"[]"))
  end

  test "an unbounded end is nil" do
    assert {:known, nil} = lower(r(nil, 10))
    assert {:known, 10} = upper(r(nil, 10))
    assert {:known, 1} = lower(r(1, nil))
    assert {:known, nil} = upper(r(1, nil))
  end

  test "an empty range has neither end" do
    assert {:known, nil} = lower(Ash.Range.empty())
    assert {:known, nil} = upper(Ash.Range.empty())
  end

  test "a datetime range keeps its inner type" do
    from = ~U[2026-01-01 00:00:00.000000Z]
    to = ~U[2026-02-01 00:00:00.000000Z]

    assert {:known, ^from} = lower(r(from, to))
    assert {:known, ^to} = upper(r(from, to))
  end

  describe "type resolution" do
    # Regression coverage for ash-project/ash#2884. A bound extractor's result
    # type comes from the Range attribute's inner_type constraint, and must be
    # available to the comparison so that the literal is typed as that same
    # inner type (rather than as Ash.Type.Range).
    test "range_lower/1 and range_upper/1 comparisons resolve literals to the range inner type" do
      cases = [
        {:integer, 42, Ash.Type.Integer},
        {:date, ~D[2026-03-01], Ash.Type.Date},
        {:naive_datetime, ~N[2026-03-01 00:00:00], Ash.Type.NaiveDatetime},
        {:datetime, ~U[2026-03-01 00:00:00Z], Ash.Type.DateTime},
        {:utc_datetime_usec, ~U[2026-03-01 00:00:00.123456Z], Ash.Type.UtcDatetimeUsec}
      ]

      for {inner_type, literal, expected_type} <- cases do
        {:ok, constraints} = Ash.Type.init(Ash.Type.Range, inner_type: inner_type)

        range_ref = %Ash.Query.Ref{
          attribute: %Ash.Resource.Attribute{
            name: :stay,
            type: Ash.Type.Range,
            constraints: constraints
          },
          relationship_path: [],
          resource: nil
        }

        lower = %RangeLower{arguments: [range_ref]}
        upper = %RangeUpper{arguments: [range_ref]}
        {^expected_type, inner_constraints} = Ash.Type.Range.type_parameter(constraints)
        expected = {expected_type, inner_constraints}

        assert {:ok, ^expected} = Ash.Expr.determine_type(lower)
        assert {:ok, ^expected} = Ash.Expr.determine_type(upper)

        for bound <- [lower, upper],
            operator <- [Eq, LessThan, LessThanOrEqual, GreaterThan, GreaterThanOrEqual],
            operands <- [[bound, literal], [literal, bound]] do
          assert {[^expected, ^expected], {Ash.Type.Boolean, []}} =
                   Ash.Expr.determine_types(operator, operands)

          comparison = struct(operator, left: hd(operands), right: List.last(operands))

          assert {:ok, {Ash.Type.Boolean, []}} = Ash.Expr.determine_type(comparison)
          assert {:ok, {Ash.Type.Boolean, []}} = Ash.Expr.determine_type_tree(comparison).type
        end
      end
    end

    test "a nil comparison literal adopts the known range bound type" do
      {:ok, constraints} = Ash.Type.init(Ash.Type.Range, inner_type: :date)

      range_ref = %Ash.Query.Ref{
        attribute: %Ash.Resource.Attribute{
          name: :stay,
          type: Ash.Type.Range,
          constraints: constraints
        },
        relationship_path: [],
        resource: nil
      }

      lower = %RangeLower{arguments: [range_ref]}

      assert {[{Ash.Type.Date, []}, {Ash.Type.Date, []}], {Ash.Type.Boolean, []}} =
               Ash.Expr.determine_types(Eq, [lower, nil])
    end

    test "datetime inner constraints are preserved by range_lower/1" do
      {:ok, constraints} =
        Ash.Type.init(Ash.Type.Range,
          inner_type: :datetime,
          inner_constraints: [precision: :microsecond]
        )

      range_ref = %Ash.Query.Ref{
        attribute: %Ash.Resource.Attribute{
          name: :stay,
          type: Ash.Type.Range,
          constraints: constraints
        },
        relationship_path: [],
        resource: nil
      }

      lower = %RangeLower{arguments: [range_ref]}
      value = ~U[2026-03-01 00:00:00.123456Z]

      {Ash.Type.DateTime, inner_constraints} = Ash.Type.Range.type_parameter(constraints)

      assert {[{Ash.Type.DateTime, ^inner_constraints}, {Ash.Type.DateTime, ^inner_constraints}],
              {Ash.Type.Boolean, []}} =
               Ash.Expr.determine_types(Eq, [lower, value])
    end

    test "a custom NewType can be used as a range inner type" do
      inner_type = Ash.Query.Function.RangeBoundsTest.CustomInteger
      {:ok, constraints} = Ash.Type.init(Ash.Type.Range, inner_type: inner_type)

      range_ref = %Ash.Query.Ref{
        attribute: %Ash.Resource.Attribute{
          name: :stay,
          type: Ash.Type.Range,
          constraints: constraints
        },
        relationship_path: [],
        resource: nil
      }

      lower = %RangeLower{arguments: [range_ref]}
      {^inner_type, inner_constraints} = Ash.Type.Range.type_parameter(constraints)
      expected = {inner_type, inner_constraints}

      assert {:ok, ^expected} = Ash.Expr.determine_type(lower)

      assert {[^expected, ^expected], {Ash.Type.Boolean, []}} =
               Ash.Expr.determine_types(Eq, [lower, 42])
    end

    test "a range without an inner type and malformed function calls stay unresolved" do
      untyped_range_ref = %Ash.Query.Ref{
        attribute: %Ash.Resource.Attribute{
          name: :stay,
          type: Ash.Type.Range,
          constraints: []
        },
        relationship_path: [],
        resource: nil
      }

      assert :error = Ash.Expr.determine_type(%RangeLower{arguments: [untyped_range_ref]})
      assert :error = Ash.Expr.determine_type(%RangeLower{arguments: [:not_a_range_reference]})
      assert :error = Ash.Expr.determine_type(%RangeUpper{arguments: [:not_a_range_reference]})
    end

    test "comparing range bounds with incompatible inner types still determines the predicate result" do
      {:ok, integer_constraints} = Ash.Type.init(Ash.Type.Range, inner_type: :integer)
      {:ok, date_constraints} = Ash.Type.init(Ash.Type.Range, inner_type: :date)

      range_ref = fn name, constraints ->
        %Ash.Query.Ref{
          attribute: %Ash.Resource.Attribute{
            name: name,
            type: Ash.Type.Range,
            constraints: constraints
          },
          relationship_path: [],
          resource: nil
        }
      end

      left = %RangeLower{arguments: [range_ref.(:integer_range, integer_constraints)]}
      right = %RangeUpper{arguments: [range_ref.(:date_range, date_constraints)]}
      comparison = %Eq{left: left, right: right}

      assert {:ok, {Ash.Type.Boolean, []}} = Ash.Expr.determine_type(comparison)
      assert {:ok, {Ash.Type.Boolean, []}} = Ash.Expr.determine_type_tree(comparison).type
    end

    test "an invalid literal does not prevent determining the predicate result" do
      {:ok, constraints} = Ash.Type.init(Ash.Type.Range, inner_type: :date)

      range_ref = %Ash.Query.Ref{
        attribute: %Ash.Resource.Attribute{
          name: :stay,
          type: Ash.Type.Range,
          constraints: constraints
        },
        relationship_path: [],
        resource: nil
      }

      lower = %RangeLower{arguments: [range_ref]}

      assert {:ok, {Ash.Type.Boolean, []}} =
               Ash.Expr.determine_type(%Eq{left: lower, right: "not a date"})
    end
  end
end
