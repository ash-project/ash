# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Actions.Read.CleanupFieldAuthTest do
  @moduledoc false
  use ExUnit.Case, async: true

  alias Ash.Test.Domain, as: Domain

  defmodule Settings do
    @moduledoc false
    use Ash.Resource, data_layer: :embedded, authorizers: [Ash.Policy.Authorizer]

    attributes do
      attribute :language, :string, public?: true
      attribute :secret, :string, public?: true
      attribute :secret_visible?, :boolean, public?: true, default: false
    end

    policies do
      policy always() do
        authorize_if always()
      end
    end

    field_policies do
      field_policy :secret do
        authorize_if expr(secret_visible?)
      end

      field_policy :* do
        authorize_if always()
      end
    end
  end

  defmodule WrappedSettings do
    @moduledoc false
    use Ash.Type.NewType, subtype_of: Settings
  end

  defmodule Doc do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private? true
    end

    actions do
      defaults [:read, create: :*]
    end

    attributes do
      uuid_primary_key :id
      attribute :position, :integer, public?: true
      attribute :parent_id, :uuid, public?: true
      attribute :secret, :string, public?: true
      attribute :settings, Settings, public?: true
      attribute :wrapped_settings, WrappedSettings, public?: true
    end

    relationships do
      belongs_to :parent, __MODULE__, define_attribute?: false, public?: true
      has_many :children, __MODULE__, destination_attribute: :parent_id, public?: true
    end

    policies do
      policy always() do
        authorize_if always()
      end
    end

    field_policies do
      field_policy :secret do
        forbid_if always()
      end

      field_policy :* do
        authorize_if always()
      end
    end
  end

  defp create!(attrs), do: Ash.create!(Doc, attrs, authorize?: false)

  test "applies the field policies of embedded attributes to each record" do
    create!(%{position: 1, settings: %{language: "en", secret: "a"}})
    create!(%{position: 2, settings: nil})
    create!(%{position: 3, settings: %{language: "pl", secret: "b", secret_visible?: true}})
    create!(%{position: 4, wrapped_settings: %{language: "de", secret: "c"}})

    assert [first, second, third, fourth] =
             Doc |> Ash.Query.sort(:position) |> Ash.read!(authorize?: true)

    assert %Settings{language: "en", secret: %Ash.ForbiddenField{}} = first.settings
    assert second.settings == nil
    assert %Settings{language: "pl", secret: "b"} = third.settings
    assert %Settings{language: "de", secret: %Ash.ForbiddenField{}} = fourth.wrapped_settings
  end

  test "applies the field policies of related records and their embedded attributes" do
    parent = create!(%{secret: "s", settings: %{language: "en", secret: "a"}})

    for position <- 1..2 do
      create!(%{
        position: position,
        parent_id: parent.id,
        secret: "s",
        settings: %{language: "pl", secret: "b"}
      })
    end

    loaded = Ash.load!(parent, [children: [:parent]], authorize?: true)
    assert [_, _] = loaded.children

    paged = Ash.load!(parent, [children: Ash.Query.page(Doc, limit: 1)], authorize?: true)
    assert %{results: [_]} = paged.children

    parents = Enum.map(loaded.children, & &1.parent)

    for related <- loaded.children ++ parents ++ paged.children.results do
      assert %Ash.ForbiddenField{} = related.secret
      assert %Settings{secret: %Ash.ForbiddenField{}} = related.settings
    end
  end
end
