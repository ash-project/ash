# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Sort.UnsortableReferenceTest do
  @moduledoc false
  use ExUnit.Case, async: true

  require Ash.Sort

  alias Ash.Test.Domain, as: Domain

  defmodule Author do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true
      attribute :internal_score, :string, sortable?: false
    end

    calculations do
      calculate :display_name, :string, expr(name <> internal_score), public?: true
    end

    actions do
      default_accept :*
      defaults [:read, :create]
    end
  end

  defmodule Post do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    attributes do
      uuid_primary_key :id
      attribute :title, :string, public?: true
      attribute :internal_rank, :string, sortable?: false
    end

    relationships do
      belongs_to :author, Author, public?: true
      belongs_to :internal_reviewer, Author, sortable?: false
    end

    calculations do
      calculate :ranked_title, :string, expr(title <> internal_rank), public?: true
      calculate :reviewed_title, :string, expr(title <> internal_reviewer.name), public?: true
      calculate :nested_title, :string, expr(ranked_title <> "!"), public?: true
      calculate :shouted_title, :string, expr(title <> "!"), public?: true
    end

    actions do
      default_accept :*
      defaults [:read, :create]
    end
  end

  setup do
    author = Ash.create!(Author, %{name: "author"})
    Ash.create!(Post, %{title: "title", author_id: author.id})
    :ok
  end

  defp sort_error(query) do
    assert {:error, %Ash.Error.Invalid{errors: [error]}} = Ash.read(query)
    error
  end

  test "a sort on a calculation names the calculation, not a private field or relationship it refers to" do
    for {query, field} <- [
          {Ash.Query.sort_input(Post, "ranked_title"), :ranked_title},
          {Ash.Query.sort_input(Post, "reviewed_title"), :reviewed_title},
          {Ash.Query.sort_input(Post, "nested_title"), :nested_title},
          {Ash.Query.sort(Post, :ranked_title), :ranked_title}
        ] do
      assert %Ash.Error.Query.UnsortableField{field: ^field, resource: Post, reason: :reference} =
               error = sort_error(query)

      refute Exception.message(error) =~ "internal"
    end
  end

  test "a sort through a relationship names the related calculation" do
    assert %Ash.Error.Query.UnsortableField{
             field: :display_name,
             resource: Author,
             reason: :reference
           } = error = sort_error(Ash.Query.sort_input(Post, "author.display_name"))

    refute Exception.message(error) =~ "internal"
  end

  test "an expression that refers to several calculations names the one that can't be sorted on" do
    assert %Ash.Error.Query.UnsortableField{
             field: :ranked_title,
             resource: Post,
             reason: :reference
           } =
             sort_error(
               Ash.Query.sort(Post, Ash.Sort.expr_sort(shouted_title <> ranked_title, :string))
             )

    assert %Ash.Error.Query.UnsortableField{
             field: :display_name,
             resource: Author,
             reason: :reference
           } =
             sort_error(
               Ash.Query.sort(
                 Post,
                 Ash.Sort.expr_sort(shouted_title <> author.display_name, :string)
               )
             )
  end

  test "a sort built with expr_sort still names the unsortable relationship it goes through" do
    assert %Ash.Error.Query.UnsortableField{field: :internal_reviewer, resource: Post} =
             sort_error(
               Ash.Query.sort(Post, Ash.Sort.expr_sort(internal_reviewer.display_name, :string))
             )
  end
end
