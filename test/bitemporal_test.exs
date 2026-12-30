# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.BitemporalTest do
  use ExUnit.Case, async: true

  defmodule Rate do
    use Ash.Resource, domain: nil, data_layer: Ash.Test.Temporal.StubDataLayer

    temporal do
      strategy :context
      knowledge_attribute(:known_at)
    end

    attributes do
      uuid_primary_key :id
    end
  end

  @valid ~U[2026-02-16 00:00:00.000000Z]
  @known ~U[2026-01-18 00:00:00.000000Z]

  test "knowledge period is separate, generated and protected" do
    assert :known_at == Ash.Resource.Info.temporal_knowledge_attribute(Rate)
    assert :valid_at == Ash.Resource.Info.temporal_attribute(Rate)

    assert %{generated?: true, writable?: false, allow_nil?: false, always_select?: true} =
             Ash.Resource.Info.attribute(Rate, :known_at)

    refute Ash.Resource.Info.temporal_knowledge_attribute(Ash.Test.Temporal.Thing)
  end

  test "preserves both coordinates in the shared context" do
    query = Ash.Query.as_of(Rate, known: @known, valid: @valid)
    assert query.as_of == [valid: @valid, known: @known]
    assert query.context.shared.as_of == query.as_of
    assert Ash.Temporal.resolve_read_as_of(query.as_of) == @valid
    changeset = Ash.Changeset.new(Rate) |> Ash.Changeset.as_of(valid: @valid, known: @known)
    assert changeset.as_of == @valid
    assert changeset.context.shared.knowledge_as_of == @known
  end

  test "rejects malformed coordinates and pairs on single-period resources" do
    for bad <- [
          [known: @known],
          [valid: nil],
          [valid: @valid, unknown: @known],
          [valid: @valid, known: @known, known: @valid]
        ] do
      assert_raise Ash.Error.Query.AsOfNotAnInstant, fn -> Ash.Query.as_of(Rate, bad) end
    end

    assert_raise Ash.Error.Query.AsOfNotAnInstant, fn ->
      Ash.Query.as_of(Ash.Test.Temporal.Thing, valid: @valid, known: @known)
    end
  end
end
