# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Query.Function.StringSplitTest do
  use ExUnit.Case, async: true

  import Ash.Expr

  alias Ash.Query.Function.StringSplit

  test "strings are split on the separator" do
    assert ["fo", "ar"] = eval!(expr(string_split("foo-bar", "o-b")))
  end

  test "strings are split on characters if a separator is not set" do
    assert ["a", "b"] = eval!(expr(string_split("a b")))
  end

  test "splits are not trimmed by default" do
    assert ["", "a", "b", ""] = eval!(expr(string_split("ab", "")))
  end

  test "splits can be trimmed on request" do
    assert ["", "a", "b", ""] = eval!(expr(string_split("ab", "", split?: true)))
  end

  test "ci_string values split into a list of ci_strings" do
    assert {:known, [%Ash.CiString{string: "foo"}, %Ash.CiString{string: "bar"}]} =
             StringSplit.evaluate(%{
               arguments: [%Ash.CiString{string: "Foo-Bar"}, "-", []]
             })
  end

  test "a ci_string delimiter splits case-insensitively into ci_strings" do
    assert {:known, [%Ash.CiString{string: "foo"}, %Ash.CiString{string: "bar"}]} =
             StringSplit.evaluate(%{
               arguments: ["FooXBar", %Ash.CiString{string: "x"}, []]
             })
  end
end
