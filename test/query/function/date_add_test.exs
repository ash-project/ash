# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Query.Function.DateAddTest do
  use ExUnit.Case, async: true

  alias Ash.Query.Function.DateAdd

  describe "date_add query function" do
    test "1 year from today" do
      today = DateTime.utc_now() |> DateTime.to_date()

      assert {:known, %Date{} = date} =
               DateAdd.evaluate(%{arguments: [today, 1, :year]})

      assert date.year == today.year + 1
    end
  end

  describe "date_add :duration query function" do
    test "1 year from today" do
      today = DateTime.utc_now() |> DateTime.to_date()

      assert {:known, %Date{} = date} =
               DateAdd.evaluate(%{arguments: [today, Duration.new!(year: 1)]})

      assert date.year == today.year + 1
    end
  end

  describe "type resolution" do
    test "a factor and an interval resolve to a date" do
      assert {[{Ash.Type.Date, []}, {Ash.Type.Integer, []}, {Ash.Type.DurationName, []}],
              {Ash.Type.Date, []}} =
               Ash.Expr.determine_types(DateAdd, [~D[2026-01-01], 1, :day])
    end

    test "a duration resolves to a date" do
      assert {[{Ash.Type.Date, []}, {Ash.Type.Duration, []}], {Ash.Type.Date, []}} =
               Ash.Expr.determine_types(DateAdd, [~D[2026-01-01], Duration.new!(day: 1)])
    end
  end
end
