# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Type.RangeTest do
  use ExUnit.Case, async: true

  alias Ash.Range

  defmodule Booking do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Domain,
      data_layer: Ash.DataLayer.Ets,
      validate_domain_inclusion?: false

    attributes do
      uuid_primary_key :id

      attribute :required, Ash.Type.Range,
        constraints: [inner_type: :integer, lower: [required?: true]],
        public?: true

      attribute :inclusive, Ash.Type.Range,
        constraints: [inner_type: :naive_datetime, upper: [inclusive?: true]],
        public?: true

      attribute :gridded, Ash.Type.Range,
        constraints: [inner_type: :integer, resolution: 5],
        public?: true

      attribute :limited, Ash.Type.Range,
        constraints: [inner_type: :integer, lower: [limit: 10]],
        public?: true
    end

    actions do
      default_accept :*
      defaults [:create]
    end
  end

  {:ok, constraints} =
    Ash.Type.init(Ash.Type.Range,
      inner_type: :datetime,
      inner_constraints: [precision: :microsecond]
    )

  {:ok, date_constraints} = Ash.Type.init(Ash.Type.Range, inner_type: :date)
  {:ok, int_constraints} = Ash.Type.init(Ash.Type.Range, inner_type: :integer)
  @constraints constraints
  @date_constraints date_constraints
  @int_constraints int_constraints

  @lower ~U[2026-01-01 00:00:00.000000Z]
  @upper ~U[2026-02-01 00:00:00.000000Z]

  test "the :range short name resolves to Ash.Type.Range" do
    assert Ash.Type.get_type(:range) == Ash.Type.Range
  end

  test "a NewType of a supported inner type may be the inner type, and keeps its constraints" do
    {:ok, constraints} = Ash.Type.init(Ash.Type.Range, inner_type: :utc_datetime_usec)
    lower = ~U[2026-01-01 00:00:00.123456Z]

    assert {:ok, %Range{lower: ^lower}} =
             Ash.Type.cast_input(Ash.Type.Range, %{lower: lower, upper: nil}, constraints)

    assert Ash.Type.Range.base_type(constraints[:inner_type]) == Ash.Type.DateTime
  end

  test "an inner type that is not a supported type, or a NewType of one, is refused" do
    assert {:error, _} = Ash.Type.init(Ash.Type.Range, inner_type: :string)
  end

  test "storage_type is the logical :range (data layer chooses the concrete type)" do
    assert Ash.Type.Range.storage_type(@constraints) == :range
    assert Ash.Type.Range.storage_type(@date_constraints) == :range
  end

  test "generator/1 produces ordered ranges of the inner type" do
    {:ok, int_constraints} =
      Ash.Type.init(Ash.Type.Range, inner_type: :integer, inner_constraints: [min: 0, max: 100])

    int_constraints
    |> Ash.Type.Range.generator()
    |> Enum.take(50)
    |> Enum.each(fn %Range{lower: lower, upper: upper, bounds: :"[)"} ->
      assert is_integer(lower) and lower in 0..100
      assert is_integer(upper) and upper in 0..100
      assert lower <= upper
    end)
  end

  test "cast_input from an Ash.Range struct casts the bounds via the inner type" do
    assert {:ok, %Range{lower: @lower, upper: @upper, bounds: :"[)"}} =
             Ash.Type.cast_input(
               Ash.Type.Range,
               %Range{lower: @lower, upper: @upper},
               @constraints
             )
  end

  test "cast_input from a {lower, upper} tuple defaults bounds to [)" do
    assert {:ok, %Range{lower: @lower, upper: @upper, bounds: :"[)"}} =
             Ash.Type.cast_input(Ash.Type.Range, {@lower, @upper}, @constraints)
  end

  test "cast_input from a bounds string resolves it to the atom" do
    assert {:ok, %Range{lower: @lower, upper: @upper, bounds: :"[]"}} =
             Ash.Type.cast_input(
               Ash.Type.Range,
               %{lower: @lower, upper: @upper, bounds: "[]"},
               @constraints
             )
  end

  test "cast_input refuses a bounds that is not a bounds specifier" do
    for bounds <- [:not_a_bound, :inclusive_inclusive, :"[x", "nonsense", 5] do
      assert {:error, _} =
               Ash.Type.cast_input(
                 Ash.Type.Range,
                 %{lower: 1, upper: 9, bounds: bounds},
                 @int_constraints
               ),
             "expected #{inspect(bounds)} to be refused"
    end
  end

  test "an unrecognized bounds is refused rather than read as exclusive at both ends" do
    assert {:error, _} =
             Ash.Type.cast_input(
               Ash.Type.Range,
               %Range{lower: 1, upper: 9, bounds: :not_a_bound},
               @int_constraints
             )
  end

  test "cast_input refuses a value that is not a range" do
    for value <- [~U[2026-01-01 00:00:00Z], ~D[2026-01-01], Decimal.new(1), "nope", 5] do
      assert {:error, _} = Ash.Type.cast_input(Ash.Type.Range, value, @constraints),
             "expected #{inspect(value)} to be refused"
    end
  end

  test "cast_stored refuses a value that is not a range" do
    assert {:error, _} =
             Ash.Type.cast_stored(Ash.Type.Range, ~U[2026-01-01 00:00:00Z], @constraints)
  end

  test "apply_constraints refuses a value that is not a range" do
    assert {:error, _} =
             Ash.Type.apply_constraints(Ash.Type.Range, ~U[2026-01-01 00:00:00Z], @constraints)

    assert {:error, _} =
             Ash.Type.apply_constraints(Ash.Type.Range, %{lower: 1, upper: 5}, @int_constraints)
  end

  test "cast_stored refuses a bounds that is not a bounds specifier" do
    assert {:error, _} =
             Ash.Type.cast_stored(
               Ash.Type.Range,
               %{"lower" => 1, "upper" => 9, "bounds" => "nonsense"},
               @int_constraints
             )
  end

  test "dump_to_native refuses a bounds that is not a bounds specifier" do
    assert :error =
             Ash.Type.dump_to_native(
               Ash.Type.Range,
               %Range{lower: 1, upper: 9, bounds: :not_a_bound},
               @int_constraints
             )

    assert {:ok, %Range{bounds: :"[]"}} =
             Ash.Type.dump_to_native(
               Ash.Type.Range,
               %Range{lower: 1, upper: 9, bounds: :"[]"},
               @int_constraints
             )
  end

  test "apply_constraints refuses a bounds that is not a bounds specifier" do
    assert {:error, _} =
             Ash.Type.apply_constraints(
               Ash.Type.Range,
               %Range{lower: 1, upper: 9, bounds: :not_a_bound},
               @int_constraints
             )
  end

  test "a nil bound is an unbounded end" do
    assert {:ok, %Range{lower: @lower, upper: nil}} =
             Ash.Type.cast_input(Ash.Type.Range, %Range{lower: @lower, upper: nil}, @constraints)
  end

  test "round-trips through dump_to_native and cast_stored" do
    {:ok, range} =
      Ash.Type.cast_input(Ash.Type.Range, %Range{lower: @lower, upper: @upper}, @constraints)

    {:ok, native} = Ash.Type.dump_to_native(Ash.Type.Range, range, @constraints)
    assert %{lower: _, upper: _, bounds: :"[)"} = native

    assert {:ok, ^range} = Ash.Type.cast_stored(Ash.Type.Range, native, @constraints)
  end

  test "apply_constraints rejects a lower bound greater than the upper" do
    {:ok, range} =
      Ash.Type.cast_input(Ash.Type.Range, %Range{lower: @upper, upper: @lower}, @constraints)

    assert {:error, _} = Ash.Type.apply_constraints(Ash.Type.Range, range, @constraints)
  end

  describe "bound constraints" do
    defp init!(constraints), do: Ash.Type.init(Ash.Type.Range, constraints) |> elem(1)

    defp apply!(range, constraints),
      do: Ash.Type.apply_constraints(Ash.Type.Range, range, constraints)

    test "a changeset error fills in the message's vars" do
      cases = [
        {:required, %{lower: nil, upper: 5}, "range must have a :lower bound", [bound: :lower]},
        {:inclusive, %{lower: ~N[2026-01-01 00:00:00], upper: ~N[2026-01-02 00:00:00]},
         ~s(range :upper bound must be "inclusive"), [bound: :upper, required: "inclusive"]},
        {:gridded, %{lower: 3, upper: 10}, "range :lower bound must be on the grid",
         [bound: :lower, resolution: 5]},
        {:limited, %{lower: 5, upper: 20}, "range :lower bound must be within its limit 10",
         [bound: :lower, limit: 10]}
      ]

      for {attribute, input, message, vars} <- cases do
        changeset =
          Ash.Changeset.for_create(Booking, :create, %{attribute => input})

        assert [%{field: ^attribute, vars: ^vars} = error] = changeset.errors
        assert Exception.message(error) =~ message
      end
    end

    test "a required bound must be there" do
      constraints = init!(inner_type: :integer, lower: [required?: true])

      assert {:error, _} = apply!(%Range{lower: nil, upper: 5, bounds: :"()"}, constraints)
      assert {:ok, %Range{lower: 1}} = apply!(%Range{lower: 1, upper: 5}, constraints)
    end

    test "each end is required independently" do
      constraints = init!(inner_type: :integer, upper: [required?: true])

      assert {:error, _} = apply!(%Range{lower: 1, upper: nil}, constraints)
      assert {:ok, _} = apply!(%Range{lower: nil, upper: 5, bounds: :"()"}, constraints)
    end

    test "a bound must carry the inclusivity asked for" do
      constraints = init!(inner_type: :datetime, upper: [inclusive?: false])

      assert {:ok, _} = apply!(%Range{lower: @lower, upper: @upper, bounds: :"[)"}, constraints)

      assert {:error, _} =
               apply!(%Range{lower: @lower, upper: @upper, bounds: :"[]"}, constraints)
    end

    test "inclusivity is not checked on an end that is not there" do
      constraints = init!(inner_type: :datetime, lower: [inclusive?: true])

      assert {:ok, _} = apply!(%Range{lower: nil, upper: @upper, bounds: :"()"}, constraints)
    end

    test "a discrete exclusive lower, cast to an inclusive one, satisfies inclusive?" do
      # `(,5]` canonicalizes to `(,6)`, so the lower is exclusive only because it is absent.
      constraints = init!(inner_type: :integer, lower: [inclusive?: true])

      {:ok, range} =
        Ash.Type.cast_input(
          Ash.Type.Range,
          %Range{lower: nil, upper: 5, bounds: :"(]"},
          constraints
        )

      assert {:ok, _} = apply!(range, constraints)
    end

    test "a discrete range refuses inclusivity its `[)` form can never have" do
      for constraints <- [
            [inner_type: :integer],
            [inner_type: :date],
            [inner_type: :datetime, resolution: Duration.new!(hour: 1)]
          ] do
        assert {:error, _} =
                 Ash.Type.init(Ash.Type.Range, constraints ++ [lower: [inclusive?: false]])

        assert {:error, _} =
                 Ash.Type.init(Ash.Type.Range, constraints ++ [upper: [inclusive?: true]])

        assert {:ok, _} =
                 Ash.Type.init(
                   Ash.Type.Range,
                   constraints ++ [lower: [inclusive?: true], upper: [inclusive?: false]]
                 )
      end
    end

    test "a continuous range accepts either inclusivity" do
      assert {:ok, _} =
               Ash.Type.init(Ash.Type.Range,
                 inner_type: :datetime,
                 lower: [inclusive?: false],
                 upper: [inclusive?: true]
               )
    end

    test "a lower bound must be at or above its limit, whatever its inclusivity" do
      constraints = init!(inner_type: :datetime, lower: [limit: @lower])

      assert {:ok, _} = apply!(%Range{lower: @lower, upper: @upper, bounds: :"[)"}, constraints)
      assert {:ok, _} = apply!(%Range{lower: @lower, upper: @upper, bounds: :"()"}, constraints)

      assert {:error, _} =
               apply!(
                 %Range{lower: ~U[2025-12-31 23:59:59.999999Z], upper: @upper, bounds: :"(]"},
                 constraints
               )
    end

    test "an upper limit is excluded: an exclusive bound may meet it, an inclusive one may not" do
      constraints = init!(inner_type: :datetime, upper: [limit: @upper])

      assert {:ok, _} = apply!(%Range{lower: @lower, upper: @upper, bounds: :"[)"}, constraints)

      assert {:error, _} =
               apply!(%Range{lower: @lower, upper: @upper, bounds: :"[]"}, constraints)

      assert {:ok, _} =
               apply!(
                 %Range{lower: @lower, upper: ~U[2026-01-31 23:59:59.999999Z], bounds: :"[]"},
                 constraints
               )

      assert {:error, _} =
               apply!(
                 %Range{lower: @lower, upper: ~U[2026-02-01 00:00:00.000001Z], bounds: :"[)"},
                 constraints
               )
    end

    test "a limited end must be there, since an unbounded end runs past any limit" do
      lower = init!(inner_type: :integer, lower: [limit: 1])
      upper = init!(inner_type: :integer, upper: [limit: 10])

      assert {:error, _} = apply!(%Range{lower: nil, upper: 5, bounds: :"()"}, lower)
      assert {:error, _} = apply!(%Range{lower: 1, upper: nil, bounds: :"[)"}, upper)
    end

    test "a discrete inclusive upper at the limit is cast past it" do
      constraints = init!(inner_type: :integer, upper: [limit: 10])

      {:ok, at_limit} =
        Ash.Type.cast_input(
          Ash.Type.Range,
          %Range{lower: 1, upper: 10, bounds: :"[]"},
          constraints
        )

      {:ok, below} =
        Ash.Type.cast_input(
          Ash.Type.Range,
          %Range{lower: 1, upper: 9, bounds: :"[]"},
          constraints
        )

      assert {:error, _} = apply!(at_limit, constraints)
      assert {:ok, %Range{upper: 10, bounds: :"[)"}} = apply!(below, constraints)
    end

    test "a limit is cast by the inner type" do
      constraints = init!(inner_type: :date, lower: [limit: "2025-01-01"])

      assert constraints[:lower][:limit] == ~D[2025-01-01]

      assert {:error, _} =
               apply!(%Range{lower: ~D[2024-12-31], upper: ~D[2025-02-01]}, constraints)
    end

    test "a limit the inner type cannot cast is refused" do
      assert {:error, _} =
               Ash.Type.init(Ash.Type.Range, inner_type: :date, lower: [limit: "never"])
    end

    test ":start and :end are the limits" do
      constraints = init!(inner_type: :integer, lower: [limit: 1], upper: [limit: 10])

      assert {:ok, %Range{lower: 1, upper: 10, bounds: :"[)"}} =
               Ash.Type.cast_input(
                 Ash.Type.Range,
                 %Range{lower: :start, upper: :end},
                 constraints
               )
    end

    test ":start and :end are unbounded where there is no limit" do
      lower_only = init!(inner_type: :integer, lower: [limit: 1])

      assert {:ok, %Range{lower: 1, upper: nil}} =
               Ash.Type.cast_input(Ash.Type.Range, %Range{lower: :start, upper: :end}, lower_only)

      assert {:ok, %Range{lower: nil, upper: nil}} =
               Ash.Type.cast_input(
                 Ash.Type.Range,
                 %Range{lower: :start, upper: :end},
                 init!(inner_type: :integer)
               )
    end

    test ":start and :end name one end each" do
      constraints = init!(inner_type: :integer, lower: [limit: 1], upper: [limit: 10])

      assert {:error, _} =
               Ash.Type.cast_input(Ash.Type.Range, %Range{lower: :end, upper: 5}, constraints)

      assert {:error, _} =
               Ash.Type.cast_input(Ash.Type.Range, %Range{lower: 2, upper: :start}, constraints)
    end

    test "unconstrained by default" do
      constraints = init!(inner_type: :integer)

      assert {:ok, _} = apply!(%Range{lower: nil, upper: nil, bounds: :"()"}, constraints)
    end

    test "a period is the three constraints together" do
      constraints =
        init!(
          inner_type: :datetime,
          inner_constraints: [precision: :microsecond],
          lower: [required?: true, inclusive?: true],
          upper: [inclusive?: false]
        )

      assert {:ok, _} = apply!(%Range{lower: @lower, upper: nil, bounds: :"[)"}, constraints)
      assert {:error, _} = apply!(%Range{lower: nil, upper: @upper, bounds: :"()"}, constraints)

      assert {:error, _} =
               apply!(%Range{lower: @lower, upper: @upper, bounds: :"[]"}, constraints)

      assert {:error, _} = apply!(Range.empty(), constraints)
    end
  end

  describe "Allen relations" do
    defp ar(lower, upper, bounds \\ :"[)"),
      do: %Range{lower: lower, upper: upper, bounds: bounds}

    defp pairs do
      [
        precedes: {ar(1, 3), ar(5, 7)},
        meets: {ar(1, 5), ar(5, 7)},
        overlaps: {ar(1, 5), ar(3, 7)},
        finished_by: {ar(1, 7), ar(3, 7)},
        contains: {ar(1, 9), ar(3, 7)},
        starts: {ar(1, 5), ar(1, 7)},
        equals: {ar(1, 5), ar(1, 5)},
        started_by: {ar(1, 7), ar(1, 5)},
        during: {ar(3, 5), ar(1, 7)},
        finishes: {ar(3, 7), ar(1, 7)},
        overlapped_by: {ar(3, 7), ar(1, 5)},
        met_by: {ar(5, 7), ar(1, 5)},
        preceded_by: {ar(5, 7), ar(1, 3)}
      ]
    end

    test "each of the thirteen" do
      for {expected, {left, right}} <- pairs() do
        assert Range.relation(left, right) == expected
      end
    end

    test "the pairs cover every relation, in Allen's order" do
      assert Keyword.keys(pairs()) == Range.relations()
    end

    test "converses mirror: swapping the operands walks the order inward" do
      for {expected, {left, right}} <- pairs() do
        converse =
          Enum.at(Range.relations(), 12 - Enum.find_index(Range.relations(), &(&1 == expected)))

        assert Range.relation(right, left) == converse
      end
    end

    test "meets needs exactly one side to include the value" do
      assert Range.relation(ar(1, 5, :"[)"), ar(5, 9, :"[)")) == :meets
      assert Range.relation(ar(1, 5, :"[]"), ar(5, 9, :"[)")) == :overlaps
      assert Range.relation(ar(1, 5, :"[)"), ar(5, 9, :"()")) == :precedes
    end

    test "an unbounded end reaches past every bound" do
      assert Range.relation(ar(nil, nil, :"()"), ar(1, 5)) == :contains
      assert Range.relation(ar(1, nil), ar(1, 5)) == :started_by
      assert Range.relation(ar(nil, 5, :"()"), ar(1, 5)) == :finished_by
    end

    test "an empty range has no relation" do
      assert Range.relation(Range.empty(), ar(1, 5)) == nil
      assert Range.relation(ar(1, 5), Range.empty()) == nil
      assert Range.relation(Range.empty(), Range.empty()) == nil
    end
  end

  describe "adjacent?/2" do
    # Cross-checked against Postgres 19: `-|-` on numrange and int4range agrees case
    # for case, canonical form included.
    defp adj(lower, upper, bounds), do: %Range{lower: lower, upper: upper, bounds: bounds}

    test "one ends where the other begins, with exactly one side including that value" do
      assert Range.adjacent?(adj(1, 5, :"[)"), adj(5, 9, :"[)"))
      assert Range.adjacent?(adj(1, 5, :"()"), adj(5, 9, :"[)"))
      assert Range.adjacent?(adj(1, 5, :"[)"), adj(5, 9, :"[]"))
    end

    test "sharing the value is overlap, and excluding it from both leaves a gap" do
      refute Range.adjacent?(adj(1, 5, :"[]"), adj(5, 9, :"[)"))
      refute Range.adjacent?(adj(1, 5, :"()"), adj(5, 9, :"()"))
      refute Range.adjacent?(adj(1, 5, :"[)"), adj(6, 9, :"[)"))
    end

    test "is symmetric, where Allen's meets is directional" do
      left = adj(1, 5, :"[)")
      right = adj(5, 9, :"[)")

      assert Range.relation(left, right) == :meets
      assert Range.relation(right, left) == :met_by
      assert Range.adjacent?(left, right)
      assert Range.adjacent?(right, left)
    end

    test "an empty range is adjacent to nothing, not even itself" do
      refute Range.adjacent?(Range.empty(), adj(1, 9, :"[)"))
      refute Range.adjacent?(adj(1, 9, :"[)"), Range.empty())
      refute Range.adjacent?(Range.empty(), Range.empty())
    end

    test "a discrete inner type answers on the [) form" do
      {:ok, constraints} = Ash.Type.init(Ash.Type.Range, inner_type: :integer)
      {:ok, left} = Ash.Type.cast_input(Ash.Type.Range, adj(1, 4, :"[]"), constraints)
      {:ok, right} = Ash.Type.cast_input(Ash.Type.Range, adj(5, 9, :"[)"), constraints)

      assert {left.lower, left.upper, left.bounds} == {1, 5, :"[)"}
      assert Range.adjacent?(left, right)
      refute Range.adjacent?(adj(1, 4, :"[]"), adj(5, 9, :"[)"))
    end

    test "consecutive ranges hold every value between them once" do
      tiles = [adj(1, 5, :"[)"), adj(5, 9, :"[)"), adj(9, 13, :"[)")]

      assert tiles
             |> Enum.chunk_every(2, 1, :discard)
             |> Enum.all?(fn [a, b] ->
               Range.adjacent?(a, b)
             end)
    end
  end

  describe "ordering" do
    # Expectations are Postgres's own answers, on `numrange` so canonicalization
    # doesn't rewrite the bounds first.
    defp r(lower, upper, bounds \\ :"[)"), do: %Range{lower: lower, upper: upper, bounds: bounds}

    test "orders by lower bound first" do
      assert Ash.Range.compare(r(1, 9), r(5, 9)) == :lt
      assert Ash.Range.compare(r(5, 9), r(1, 9)) == :gt
    end

    test "orders by upper bound where lowers are equal" do
      assert Ash.Range.compare(r(1, 3), r(1, 9)) == :lt
    end

    test "identical ranges are equal" do
      assert Ash.Range.compare(r(1, 9), r(1, 9)) == :eq
    end

    test "an inclusive lower starts before an exclusive one at the same value" do
      assert Ash.Range.compare(r(1, 5, :"[)"), r(1, 5, :"()")) == :lt
    end

    test "an exclusive upper ends before an inclusive one at the same value" do
      assert Ash.Range.compare(r(1, 5, :"[)"), r(1, 5, :"[]")) == :lt
    end

    test "an unbounded lower is minus infinity" do
      assert Ash.Range.compare(r(nil, 5, :"()"), r(1, 5)) == :lt
    end

    test "an unbounded upper is plus infinity" do
      assert Ash.Range.compare(r(1, nil), r(1, 5)) == :gt
    end

    test "the empty range sorts first" do
      assert Ash.Range.compare(Range.empty(), r(nil, nil, :"()")) == :lt
      assert Ash.Range.compare(Range.empty(), Range.empty()) == :eq
    end

    test "Comp uses the comparator rather than term order" do
      assert Comp.compare(r(1, 9, :"()"), r(1, 3, :"[)")) == :gt
    end

    test "sorting agrees with Postgres" do
      sorted =
        [r(1, 5), r(nil, nil, :"()"), r(1, 3), Range.empty(), r(5, 9)]
        |> Enum.sort(Ash.Range)

      assert [
               %Range{empty?: true},
               %Range{lower: nil, upper: nil},
               %Range{lower: 1, upper: 3},
               %Range{lower: 1, upper: 5},
               %Range{lower: 5, upper: 9}
             ] = sorted
    end
  end

  describe "discrete ranges" do
    # Every expectation here is what Postgres renders for the same range, e.g.
    # `'[1,5]'::int4range` is `[1,6)` and `'(1,2)'::int4range` is `empty`.
    setup do
      {:ok, int} = Ash.Type.init(Ash.Type.Range, inner_type: :integer)
      {:ok, date} = Ash.Type.init(Ash.Type.Range, inner_type: :date)
      %{int: int, date: date}
    end

    defp cast!(range, constraints) do
      {:ok, cast} = Ash.Type.cast_input(Ash.Type.Range, range, constraints)
      cast
    end

    test "an inclusive upper moves on to the next value", %{int: int} do
      assert %Range{lower: 1, upper: 6, bounds: :"[)"} =
               cast!(%Range{lower: 1, upper: 5, bounds: :"[]"}, int)
    end

    test "an exclusive lower moves on to the next value", %{int: int} do
      assert %Range{lower: 2, upper: 5, bounds: :"[)"} =
               cast!(%Range{lower: 1, upper: 5, bounds: :"()"}, int)
    end

    test "both bounds move where neither is [)", %{int: int} do
      assert %Range{lower: 2, upper: 6, bounds: :"[)"} =
               cast!(%Range{lower: 1, upper: 5, bounds: :"(]"}, int)
    end

    test "a range already [) is unchanged", %{int: int} do
      assert %Range{lower: 1, upper: 5, bounds: :"[)"} =
               cast!(%Range{lower: 1, upper: 5, bounds: :"[)"}, int)
    end

    test "spellings of the same set cast to one value", %{int: int} do
      assert cast!(%Range{lower: 1, upper: 5, bounds: :"[]"}, int) ==
               cast!(%Range{lower: 1, upper: 6, bounds: :"[)"}, int)
    end

    test "a range of a single value keeps its value", %{int: int} do
      assert %Range{lower: 5, upper: 6, bounds: :"[)"} =
               cast!(%Range{lower: 5, upper: 5, bounds: :"[]"}, int)
    end

    test "bounds with no value between them are empty", %{int: int} do
      assert %Range{empty?: true} = cast!(%Range{lower: 1, upper: 2, bounds: :"()"}, int)
    end

    test "an unbounded end is exclusive", %{int: int} do
      assert %Range{lower: nil, upper: 6, bounds: :"()"} =
               cast!(%Range{lower: nil, upper: 5, bounds: :"[]"}, int)

      assert %Range{lower: 1, upper: nil, bounds: :"[)"} =
               cast!(%Range{lower: 1, upper: nil, bounds: :"[]"}, int)
    end

    test "dates are cast to [) by the day", %{date: date} do
      assert %Range{lower: ~D[2026-01-01], upper: ~D[2026-01-09], bounds: :"[)"} =
               cast!(%Range{lower: ~D[2026-01-01], upper: ~D[2026-01-08], bounds: :"[]"}, date)
    end

    test "a lower bound above its upper is left for apply_constraints to reject", %{int: int} do
      range = cast!(%Range{lower: 5, upper: 1, bounds: :"[]"}, int)

      assert %Range{lower: 5, upper: 1, bounds: :"[]"} = range
      assert {:error, _} = Ash.Type.apply_constraints(Ash.Type.Range, range, int)
    end

    test "a continuous inner type is left as written" do
      assert %Range{lower: @lower, upper: @upper, bounds: :"[]"} =
               cast!(%Range{lower: @lower, upper: @upper, bounds: :"[]"}, @constraints)
    end

    test "canonicalisation applies on the way out of storage too", %{int: int} do
      assert {:ok, %Range{lower: 1, upper: 6, bounds: :"[)"}} =
               Ash.Type.cast_stored(
                 Ash.Type.Range,
                 %Range{lower: 1, upper: 5, bounds: :"[]"},
                 int
               )
    end

    test "apply_constraints casts to [) a value that skipped casting", %{int: int} do
      assert {:ok, %Range{lower: 1, upper: 6, bounds: :"[)"}} =
               Ash.Type.apply_constraints(
                 Ash.Type.Range,
                 %Range{lower: 1, upper: 5, bounds: :"[]"},
                 int
               )
    end
  end

  describe "resolution" do
    defp grid!(constraints), do: Ash.Type.init(Ash.Type.Range, constraints) |> elem(1)

    test "without one, a range's resolution is its inner type's precision" do
      {:ok, second} = Ash.Type.init(Ash.Type.Range, inner_type: :utc_datetime)
      {:ok, naive} = Ash.Type.init(Ash.Type.Range, inner_type: :naive_datetime)

      assert Ash.Type.Range.resolution(@int_constraints) == 1
      assert Ash.Type.Range.resolution(@date_constraints) == Duration.new!(day: 1)
      assert Ash.Type.Range.resolution(second) == Duration.new!(second: 1)
      assert Ash.Type.Range.resolution(@constraints) == Duration.new!(microsecond: {1, 6})
      assert Ash.Type.Range.resolution(naive) == Duration.new!(second: 1)
    end

    test "is cast through Ash.Type.Duration, into its canonical units" do
      assert grid!(inner_type: :date, resolution: "P2W")[:resolution] ==
               Duration.new!(week: 2)

      assert {:error, _} = Ash.Type.init(Ash.Type.Range, inner_type: :date, resolution: [week: 2])

      assert grid!(
               inner_type: :date,
               resolution: Duration.new!(month: 15),
               anchor: ~D[2025-07-01]
             )[
               :resolution
             ] == Duration.new!(year: 1, month: 3)

      assert Ash.Type.Range.resolution(
               grid!(inner_type: :utc_datetime, resolution: Duration.new!(minute: 90))
             ) == Duration.new!(hour: 1, minute: 30)
    end

    test "a range on its grid casts to its one [) form, a resolution on" do
      constraints = grid!(inner_type: :utc_datetime, resolution: Duration.new!(minute: 5))

      assert %Range{lower: ~U[2026-10-07 10:05:00Z], upper: ~U[2026-10-07 10:15:00Z]} =
               cast!(
                 %Range{
                   lower: ~U[2026-10-07 10:05:00Z],
                   upper: ~U[2026-10-07 10:10:00Z],
                   bounds: :"[]"
                 },
                 constraints
               )

      assert %Range{lower: ~U[2026-10-07 10:10:00Z], upper: ~U[2026-10-07 10:15:00Z]} =
               cast!(
                 %Range{
                   lower: ~U[2026-10-07 10:05:00Z],
                   upper: ~U[2026-10-07 10:15:00Z],
                   bounds: :"()"
                 },
                 constraints
               )

      assert %Range{lower: 0, upper: 20, bounds: :"[)"} =
               cast!(
                 %Range{lower: 0, upper: 10, bounds: :"[]"},
                 grid!(inner_type: :integer, resolution: 10)
               )
    end

    test "a bound off the grid is refused" do
      constraints = grid!(inner_type: :utc_datetime, resolution: Duration.new!(minute: 5))

      assert {:ok, _} =
               apply!(
                 %Range{lower: ~U[2026-10-07 10:05:00Z], upper: ~U[2026-10-07 10:10:00Z]},
                 constraints
               )

      assert {:error, error} =
               apply!(
                 %Range{lower: ~U[2026-10-07 10:06:00Z], upper: ~U[2026-10-07 10:10:00Z]},
                 constraints
               )

      assert error[:message] =~ "must be on the grid of its resolution"
      assert error[:bound] == :lower

      assert {:error, _} =
               apply!(
                 %Range{lower: ~U[2026-10-07 10:05:00Z], upper: ~U[2026-10-07 10:10:30Z]},
                 constraints
               )
    end

    test "the period of a value starts on the grid, at or before it" do
      quarters =
        grid!(inner_type: :date, resolution: Duration.new!(month: 3), anchor: ~D[2025-07-01])

      fortnights =
        grid!(inner_type: :date, resolution: Duration.new!(week: 2), anchor: ~D[2025-06-23])

      tens = grid!(inner_type: :integer, resolution: 10)

      assert {:ok, %Range{lower: ~D[2026-01-01], upper: ~D[2026-04-01]}} =
               Ash.Type.Range.period(~D[2026-02-14], quarters)

      assert {:ok, %Range{lower: ~D[2025-04-01], upper: ~D[2025-07-01]}} =
               Ash.Type.Range.period(~D[2025-06-30], quarters)

      assert {:ok, %Range{lower: ~D[2019-02-25], upper: ~D[2019-03-11]}} =
               Ash.Type.Range.period(~D[2019-03-05], fortnights)

      assert {:ok, %Range{lower: -10, upper: 0}} = Ash.Type.Range.period(-3, tens)

      five_quarters =
        grid!(
          inner_type: :date,
          resolution: Duration.new!(year: 1, month: 3),
          anchor: ~D[2025-07-01]
        )

      fifteen_months =
        grid!(inner_type: :date, resolution: Duration.new!(month: 15), anchor: ~D[2025-07-01])

      for grid <- [five_quarters, fifteen_months] do
        assert {:ok, %Range{lower: ~D[2026-10-01], upper: ~D[2028-01-01]}} =
                 Ash.Type.Range.period(~D[2026-12-01], grid)
      end
    end

    test "a month grid counts whole months from the anchor, by its day" do
      monthly =
        grid!(inner_type: :date, resolution: Duration.new!(month: 1), anchor: ~D[2025-01-15])

      assert {:ok, %Range{lower: ~D[2025-02-15], upper: ~D[2025-03-15]}} =
               Ash.Type.Range.period(~D[2025-03-10], monthly)

      assert {:ok, %Range{lower: ~D[2025-03-15], upper: ~D[2025-04-15]}} =
               Ash.Type.Range.period(~D[2025-03-15], monthly)
    end

    test "without an anchor, minutes follow the UTC clock and weeks start on Monday" do
      assert {:ok, %Range{lower: ~U[2026-10-07 10:05:00Z], upper: ~U[2026-10-07 10:10:00Z]}} =
               Ash.Type.Range.period(
                 ~U[2026-10-07 10:07:30Z],
                 grid!(inner_type: :utc_datetime, resolution: Duration.new!(minute: 5))
               )

      assert {:ok, %Range{lower: ~D[2026-10-05], upper: ~D[2026-10-12]}} =
               Ash.Type.Range.period(
                 ~D[2026-10-07],
                 grid!(inner_type: :date, resolution: Duration.new!(week: 1))
               )
    end

    test "a resolution or anchor that cannot make a grid is refused" do
      for constraints <- [
            [inner_type: :date, resolution: Duration.new!(day: 0)],
            [inner_type: :date, resolution: Duration.new!(day: -1)],
            [inner_type: :date, resolution: "banana"],
            [
              inner_type: :date,
              resolution: Duration.new!(month: 1, day: 3),
              anchor: ~D[2025-01-01]
            ],
            [inner_type: :date, resolution: Duration.new!(hour: 36)],
            [inner_type: :utc_datetime, resolution: Duration.new!(microsecond: {500_000, 3})],
            [inner_type: :date, resolution: Duration.new!(month: 3)],
            [inner_type: :date, resolution: Duration.new!(month: 1), anchor: ~D[2025-01-31]],
            [inner_type: :date, resolution: Duration.new!(week: 2), anchor: "never"],
            [inner_type: :date, anchor: ~D[2025-06-23]],
            [inner_type: :integer, resolution: Duration.new!(day: 1)],
            [inner_type: :integer, resolution: 10, lower: [limit: 5]]
          ] do
        assert {:error, _} = Ash.Type.init(Ash.Type.Range, constraints),
               "expected #{inspect(constraints)} to be refused"
      end
    end

    test "an anchor the inner type would change is refused" do
      for anchor <- [~U[2025-07-01 00:00:00.5Z], ~D[2025-07-01]] do
        assert {:error, message} =
                 Ash.Type.init(Ash.Type.Range,
                   inner_type: :utc_datetime,
                   resolution: Duration.new!(day: 1),
                   anchor: anchor
                 )

        assert message =~ "is not a value of the inner type as it holds it"
      end
    end

    test "an anchor in a time zone aligns periods of a day or longer to its time of day" do
      sydney = DateTime.new!(~D[2025-07-01], ~T[00:00:00], "Australia/Sydney")

      years = grid!(inner_type: :utc_datetime, resolution: Duration.new!(year: 1), anchor: sydney)

      months =
        grid!(inner_type: :utc_datetime, resolution: Duration.new!(month: 1), anchor: sydney)

      days = grid!(inner_type: :utc_datetime, resolution: Duration.new!(day: 1), anchor: sydney)

      assert {:ok, %Range{lower: ~U[2025-06-30 14:00:00Z], upper: ~U[2026-06-30 14:00:00Z]}} =
               Ash.Type.Range.period(~U[2026-01-15 00:00:00Z], years)

      assert {:ok, %Range{lower: ~U[2025-10-31 13:00:00Z], upper: ~U[2025-11-30 13:00:00Z]}} =
               Ash.Type.Range.period(~U[2025-11-15 00:00:00Z], months)

      assert {:ok, %Range{lower: ~U[2025-10-04 14:00:00Z], upper: ~U[2025-10-05 13:00:00Z]}} =
               Ash.Type.Range.period(~U[2025-10-05 01:00:00Z], days)

      nine = DateTime.new!(~D[2025-07-01], ~T[09:00:00], "Australia/Sydney")
      mornings = grid!(inner_type: :utc_datetime, resolution: Duration.new!(day: 1), anchor: nine)

      # 08:00 on 10 October in Sydney is before that day's 09:00, so in the day from the 9th.
      assert {:ok, %Range{lower: ~U[2025-10-08 22:00:00Z], upper: ~U[2025-10-09 22:00:00Z]}} =
               Ash.Type.Range.period(~U[2025-10-09 21:00:00Z], mornings)
    end

    test "below a day, an anchor in a time zone gives periods of fixed elapsed time" do
      adelaide = DateTime.new!(~D[2025-07-01], ~T[00:00:00], "Australia/Adelaide")

      hours =
        grid!(inner_type: :utc_datetime, resolution: Duration.new!(hour: 1), anchor: adelaide)

      assert {:ok, %Range{lower: ~U[2025-07-01 02:30:00Z], upper: ~U[2025-07-01 03:30:00Z]}} =
               Ash.Type.Range.period(~U[2025-07-01 03:10:00Z], hours)
    end

    test "an anchor in a time zone is refused where a day of its grid would be skipped, repeated or split" do
      two_thirty = DateTime.new!(~D[2025-07-01], ~T[02:30:00], "Australia/Sydney")
      midnight = DateTime.new!(~D[2025-07-01], ~T[00:00:00], "Australia/Sydney")

      assert {:error, message} =
               Ash.Type.init(Ash.Type.Range,
                 inner_type: :utc_datetime,
                 resolution: Duration.new!(day: 1),
                 anchor: two_thirty
               )

      assert message =~ "falls in a gap or an overlap of Australia/Sydney"

      assert {:error, message} =
               Ash.Type.init(Ash.Type.Range,
                 inner_type: :utc_datetime,
                 resolution: Duration.new!(day: 1, hour: 12),
                 anchor: midnight
               )

      assert message =~ "is a whole number of days"

      assert {:ok, _} =
               Ash.Type.init(Ash.Type.Range,
                 inner_type: :utc_datetime,
                 resolution: Duration.new!(hour: 1),
                 anchor: two_thirty
               )
    end

    test "an anchor the inner type holds as given is accepted, whatever its declared precision" do
      assert {:ok, constraints} =
               Ash.Type.init(Ash.Type.Range,
                 inner_type: :utc_datetime,
                 resolution: Duration.new!(day: 1),
                 anchor: ~U[2025-07-01 00:00:00.000000Z]
               )

      assert constraints[:anchor] == ~U[2025-07-01 00:00:00Z]
    end

    test "a finer precision admits a finer resolution" do
      assert {:ok, _} =
               Ash.Type.init(Ash.Type.Range,
                 inner_type: :utc_datetime_usec,
                 resolution: Duration.new!(microsecond: {500_000, 3})
               )
    end
  end

  describe "period/2" do
    test "is the range from a value to the next value of its inner type" do
      assert {:ok, %Range{lower: 5, upper: 6, bounds: :"[)"}} =
               Ash.Type.Range.period(5, @int_constraints)

      assert {:ok, %Range{lower: ~D[2026-10-07], upper: ~D[2026-10-08]}} =
               Ash.Type.Range.period(~D[2026-10-07], @date_constraints)
    end

    test "a datetime's next value is one unit of its precision on, after the value is cast" do
      {:ok, second} = Ash.Type.init(Ash.Type.Range, inner_type: :utc_datetime)
      {:ok, naive} = Ash.Type.init(Ash.Type.Range, inner_type: :naive_datetime)

      assert {:ok, %Range{lower: ~U[2026-10-07 10:00:00Z], upper: ~U[2026-10-07 10:00:01Z]}} =
               Ash.Type.Range.period(~U[2026-10-07 10:00:00.5Z], second)

      assert {:ok,
              %Range{
                lower: ~U[2026-10-07 10:00:00.500000Z],
                upper: ~U[2026-10-07 10:00:00.500001Z]
              }} = Ash.Type.Range.period(~U[2026-10-07 10:00:00.500000Z], @constraints)

      assert {:ok, %Range{lower: ~N[2026-10-07 10:00:00], upper: ~N[2026-10-07 10:00:01]}} =
               Ash.Type.Range.period(~N[2026-10-07 10:00:00.5], naive)
    end

    test "a value the inner type cannot cast is refused" do
      assert {:error, _} = Ash.Type.Range.period("banana", @date_constraints)
      assert {:error, _} = Ash.Type.Range.period(nil, @int_constraints)
    end
  end

  describe "empty ranges" do
    test "a discrete range on one value is empty unless both bounds include it" do
      {:ok, constraints} = Ash.Type.init(Ash.Type.Range, inner_type: :integer)

      cast = fn bounds ->
        {:ok, cast} =
          Ash.Type.cast_input(
            Ash.Type.Range,
            %Range{lower: 5, upper: 5, bounds: bounds},
            constraints
          )

        cast
      end

      # Excluding either end leaves no points. Canonicalizing must see that before the
      # discrete shift, which would otherwise turn `(5, 5)` into `[6, 5)` and lose the
      # equality the rule tests. Postgres agrees on all four.
      assert cast.(:"[)") == Range.empty()
      assert cast.(:"(]") == Range.empty()
      assert cast.(:"()") == Range.empty()

      # Including both ends holds the point, so it is the single-point range.
      assert cast.(:"[]") == %Range{lower: 5, upper: 6, bounds: :"[)"}
    end

    test "an inverted range is still refused, as Postgres refuses it" do
      {:ok, constraints} = Ash.Type.init(Ash.Type.Range, inner_type: :integer)

      {:ok, cast} =
        Ash.Type.cast_input(
          Ash.Type.Range,
          %Range{lower: 9, upper: 2, bounds: :"[)"},
          constraints
        )

      assert {:error, _} = Ash.Type.apply_constraints(Ash.Type.Range, cast, constraints)
    end

    test "a range holding no values casts to the empty range" do
      assert {:ok, %Range{empty?: true, lower: nil, upper: nil}} =
               Ash.Type.cast_input(
                 Ash.Type.Range,
                 %Range{lower: @lower, upper: @lower},
                 @constraints
               )
    end

    test "every empty range casts to the same value" do
      {:ok, at_lower} =
        Ash.Type.cast_input(Ash.Type.Range, %Range{lower: @lower, upper: @lower}, @constraints)

      {:ok, at_upper} =
        Ash.Type.cast_input(Ash.Type.Range, %Range{lower: @upper, upper: @upper}, @constraints)

      assert at_lower == at_upper
      assert at_lower == Range.empty()
    end

    test "a range with both bounds inclusive is the single value, not empty" do
      assert {:ok, %Range{empty?: false, lower: @lower, upper: @lower}} =
               Ash.Type.cast_input(
                 Ash.Type.Range,
                 %Range{lower: @lower, upper: @lower, bounds: :"[]"},
                 @constraints
               )
    end

    test "an unbounded range is not empty" do
      assert {:ok, %Range{empty?: false}} =
               Ash.Type.cast_input(Ash.Type.Range, %Range{lower: nil, upper: nil}, @constraints)
    end

    test "the empty range survives a round trip through a data layer" do
      {:ok, range} =
        Ash.Type.cast_input(Ash.Type.Range, %Range{lower: @lower, upper: @lower}, @constraints)

      {:ok, native} = Ash.Type.dump_to_native(Ash.Type.Range, range, @constraints)

      assert {:ok, %Range{empty?: true}} =
               Ash.Type.cast_stored(Ash.Type.Range, native, @constraints)
    end

    test "a lower bound above the upper is rejected, not emptied" do
      {:ok, range} =
        Ash.Type.cast_input(Ash.Type.Range, %Range{lower: @upper, upper: @lower}, @constraints)

      refute range.empty?
      assert {:error, _} = Ash.Type.apply_constraints(Ash.Type.Range, range, @constraints)
    end

    test "an empty range is refused unless the attribute allows it" do
      assert {:error, _} =
               Ash.Type.apply_constraints(Ash.Type.Range, Range.empty(), @constraints)
    end

    test "allow_empty? keeps the empty range" do
      {:ok, constraints} =
        Ash.Type.init(Ash.Type.Range, inner_type: :integer, allow_empty?: true)

      assert {:ok, %Range{empty?: true}} =
               Ash.Type.apply_constraints(Ash.Type.Range, Range.empty(), constraints)
    end

    test "empty?/1 reports emptiness whether empty/0 or implied by the bounds" do
      assert Range.empty?(Range.empty())
      assert Range.empty?(%Range{lower: 5, upper: 5, bounds: :"[)"})
      assert Range.empty?(%Range{lower: 6, upper: 5, bounds: :"[]"})
      refute Range.empty?(%Range{lower: 5, upper: 5, bounds: :"[]"})
      refute Range.empty?(%Range{lower: 5, upper: 6, bounds: :"[)"})
      refute Range.empty?(%Range{lower: nil, upper: nil})
    end
  end

  describe "contains?/2" do
    test "a bounded range holds values between its bounds" do
      range = %Ash.Range{lower: 1, upper: 5, bounds: :"[)"}

      refute Ash.Range.contains?(range, 0)
      assert Ash.Range.contains?(range, 1)
      assert Ash.Range.contains?(range, 4)
      refute Ash.Range.contains?(range, 5)
    end

    test "a bound holds its own value only when inclusive" do
      assert Ash.Range.contains?(%Ash.Range{lower: 1, upper: 5, bounds: :"[]"}, 5)
      refute Ash.Range.contains?(%Ash.Range{lower: 1, upper: 5, bounds: :"()"}, 1)
      assert Ash.Range.contains?(%Ash.Range{lower: 1, upper: 5, bounds: :"(]"}, 5)
      refute Ash.Range.contains?(%Ash.Range{lower: 1, upper: 5, bounds: :"(]"}, 1)
    end

    test "an unbounded end holds everything beyond it" do
      assert Ash.Range.contains?(%Ash.Range{lower: nil, upper: 5}, -1_000)
      assert Ash.Range.contains?(%Ash.Range{lower: 1, upper: nil}, 1_000)
      assert Ash.Range.contains?(%Ash.Range{lower: nil, upper: nil}, 0)
    end

    test "an empty range holds nothing" do
      refute Ash.Range.contains?(%Ash.Range{lower: 5, upper: 5, bounds: :"[)"}, 5)
      refute Ash.Range.contains?(%Ash.Range{lower: 9, upper: 5}, 7)
    end

    test "holds datetimes by Comp, not by term order" do
      range = %Ash.Range{
        lower: ~U[2026-01-31 00:00:00Z],
        upper: ~U[2026-03-01 00:00:00Z],
        bounds: :"[)"
      }

      assert Ash.Range.contains?(range, ~U[2026-02-01 00:00:00Z])
      refute Ash.Range.contains?(range, ~U[2026-03-02 00:00:00Z])
    end
  end

  describe "contains?/2 with a range" do
    # Cross-checked against Postgres 19: `@>` on int4range agrees case for case.
    test "a range holds one that lies within it, sharing an endpoint or equal included" do
      outer = %Range{lower: 1, upper: 10, bounds: :"[)"}

      assert Range.contains?(outer, %Range{lower: 3, upper: 5, bounds: :"[)"})
      assert Range.contains?(outer, %Range{lower: 1, upper: 5, bounds: :"[)"})
      assert Range.contains?(outer, %Range{lower: 5, upper: 10, bounds: :"[)"})
      assert Range.contains?(outer, outer)
      refute Range.contains?(outer, %Range{lower: 5, upper: 20, bounds: :"[)"})
    end

    test "every range holds the empty range, and the empty range holds nothing else" do
      empty = Range.empty()
      range = %Range{lower: 1, upper: 10, bounds: :"[)"}

      assert Range.contains?(range, empty)
      assert Range.contains?(empty, empty)
      refute Range.contains?(empty, range)
      refute Range.contains?(empty, 5)
    end

    test "an unbounded end holds everything beyond it" do
      assert Range.contains?(
               %Range{lower: nil, upper: nil, bounds: :"[)"},
               %Range{lower: 1, upper: 10, bounds: :"[)"}
             )

      refute Range.contains?(
               %Range{lower: 1, upper: 10, bounds: :"[)"},
               %Range{lower: nil, upper: 10, bounds: :"[)"}
             )
    end
  end

  describe "intersects?/2" do
    test "two ranges sharing values intersect, in either order" do
      left = %Range{lower: 1, upper: 5, bounds: :"[)"}
      right = %Range{lower: 4, upper: 9, bounds: :"[)"}

      assert Range.intersects?(left, right)
      assert Range.intersects?(right, left)
    end

    test "a range contained in another intersects it" do
      assert Range.intersects?(
               %Range{lower: 1, upper: 9, bounds: :"[)"},
               %Range{lower: 3, upper: 4, bounds: :"[)"}
             )
    end

    test "adjacent ranges do not intersect" do
      refute Range.intersects?(
               %Range{lower: 1, upper: 3, bounds: :"[)"},
               %Range{lower: 3, upper: 5, bounds: :"[)"}
             )
    end

    test "bounds on the same value share it only when both include it" do
      assert Range.intersects?(
               %Range{lower: 1, upper: 3, bounds: :"[]"},
               %Range{lower: 3, upper: 5, bounds: :"[)"}
             )

      refute Range.intersects?(
               %Range{lower: 1, upper: 3, bounds: :"[]"},
               %Range{lower: 3, upper: 5, bounds: :"()"}
             )
    end

    test "an unbounded end intersects everything beyond it" do
      assert Range.intersects?(
               %Range{lower: 1, upper: nil, bounds: :"[)"},
               %Range{lower: 1_000, upper: nil, bounds: :"[)"}
             )

      assert Range.intersects?(
               %Range{lower: nil, upper: nil, bounds: :"[)"},
               %Range{lower: 3, upper: 4, bounds: :"[)"}
             )
    end

    test "an empty range intersects nothing, not even itself" do
      empty = %Range{lower: 5, upper: 5, bounds: :"[)"}

      refute Range.intersects?(empty, empty)
      refute Range.intersects?(empty, %Range{lower: nil, upper: nil, bounds: :"[)"})
    end

    test "compares datetimes by Comp, not by term order" do
      assert Range.intersects?(
               %Range{lower: ~U[2026-01-31 00:00:00Z], upper: nil, bounds: :"[)"},
               %Range{lower: ~U[2026-02-01 00:00:00Z], upper: nil, bounds: :"[)"}
             )

      refute Range.intersects?(
               %Range{lower: ~U[2026-01-31 00:00:00Z], upper: ~U[2026-02-01 00:00:00Z]},
               %Range{lower: ~U[2026-02-01 00:00:00Z], upper: ~U[2026-03-01 00:00:00Z]}
             )
    end
  end

  describe "embedded" do
    test "a range is dumped to a JSON-safe map and cast back" do
      range = %Range{lower: @lower, upper: @upper, bounds: :"[)"}

      assert {:ok, dumped} = Ash.Type.dump_to_embedded(Ash.Type.Range, range, @constraints)

      assert dumped == %{
               "lower" => @lower,
               "upper" => @upper,
               "bounds" => "[)"
             }

      json = dumped |> Jason.encode!() |> Jason.decode!()

      assert {:ok, ^range} = Ash.Type.cast_from_embedded(Ash.Type.Range, json, @constraints)
    end

    test "an unbounded end is dumped as nil" do
      range = %Range{lower: 3, upper: nil, bounds: :"[)"}

      assert {:ok, %{"lower" => 3, "upper" => nil, "bounds" => "[)"}} =
               Ash.Type.dump_to_embedded(Ash.Type.Range, range, @int_constraints)

      assert {:ok, ^range} =
               Ash.Type.cast_from_embedded(
                 Ash.Type.Range,
                 %{"lower" => 3, "upper" => nil, "bounds" => "[)"},
                 @int_constraints
               )
    end

    test "an empty range is dumped as an empty marker" do
      assert {:ok, %{"empty" => true}} =
               Ash.Type.dump_to_embedded(Ash.Type.Range, Range.empty(), @int_constraints)

      assert {:ok, %Range{empty?: true}} =
               Ash.Type.cast_from_embedded(
                 Ash.Type.Range,
                 %{"empty" => true},
                 @int_constraints
               )
    end

    test "a cast from embedded canonicalizes a discrete range" do
      assert {:ok, %Range{lower: ~D[2026-01-01], upper: ~D[2026-01-11], bounds: :"[)"}} =
               Ash.Type.cast_from_embedded(
                 Ash.Type.Range,
                 %{"lower" => "2026-01-01", "upper" => "2026-01-10", "bounds" => "[]"},
                 @date_constraints
               )
    end

    test "an array of ranges round-trips" do
      ranges = [%Range{lower: 1, upper: 3}, Range.empty()]

      assert {:ok, dumped} =
               Ash.Type.dump_to_embedded({:array, Ash.Type.Range}, ranges,
                 items: @int_constraints
               )

      assert {:ok, [%Range{lower: 1, upper: 3}, %Range{empty?: true}]} =
               Ash.Type.cast_from_embedded({:array, Ash.Type.Range}, dumped,
                 items: @int_constraints
               )
    end

    test "an untrusted value is cast when it is a valid range" do
      assert {:ok, %Range{lower: ~D[2026-01-01], upper: ~D[2026-02-01], bounds: :"[)"}} =
               Ash.Type.cast_from_untrusted_embedded(
                 Ash.Type.Range,
                 %{"lower" => "2026-01-01", "upper" => "2026-02-01", "bounds" => "[)"},
                 @date_constraints
               )
    end

    test "an untrusted value that is not the embedded format is refused" do
      for value <- [
            "[1,3)",
            [1, 3],
            %{"lower" => 1, "upper" => 3},
            %{"lower" => 1, "upper" => 3, "bounds" => "<>"},
            %{"lower" => "one", "upper" => 3, "bounds" => "[)"},
            %{"empty" => false},
            %{"empty" => true, "lower" => 1}
          ] do
        refute match?(
                 {:ok, _},
                 Ash.Type.cast_from_untrusted_embedded(Ash.Type.Range, value, @int_constraints)
               ),
               "expected #{inspect(value)} to be refused"
      end
    end

    test "an untrusted value must satisfy the constraints" do
      assert {:error, _} =
               Ash.Type.cast_from_untrusted_embedded(
                 Ash.Type.Range,
                 %{"lower" => 9, "upper" => 2, "bounds" => "[)"},
                 @int_constraints
               )

      assert {:error, _} =
               Ash.Type.cast_from_untrusted_embedded(
                 Ash.Type.Range,
                 %{"empty" => true},
                 @int_constraints
               )
    end
  end
end
