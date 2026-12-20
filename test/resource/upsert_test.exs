# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Resource.UpsertTest do
  @moduledoc false
  use ExUnit.Case, async: true
  import Ash.Expr

  alias Ash.Test.Domain, as: Domain

  defmodule LazyLoadVariants do
    @moduledoc false
    use Ash.Resource.Change

    def change(changeset, _opts, _context) do
      Ash.Changeset.after_action(changeset, fn _changeset, record ->
        Ash.load(record, :variants, lazy?: true)
      end)
    end
  end

  defmodule ProductCatalog.Product do
    @moduledoc false
    alias ProductCatalog.Variant, warn: false

    use Ash.Resource,
      data_layer: Ash.DataLayer.Ets,
      domain: Domain,
      extensions: []

    code_interface do
      define(:create)
      define(:upsert_variants, args: [:variants])
      define :upsert
      define :upsert_condition
    end

    changes do
      change(LazyLoadVariants)
    end

    identities do
      identity :unique_name, [:name] do
        pre_check_with Domain
      end
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]

      update :upsert_variants do
        require_atomic? false
        transaction?(true)

        argument :variants, {:array, :map} do
          allow_nil?(false)
        end

        change(
          manage_relationship(:variants, :variants,
            on_lookup: :ignore,
            on_no_match: :create,
            on_match: :update,
            use_identities: [:_primary_key, :sku]
          )
        )
      end

      create :upsert do
        upsert? true
        upsert_identity :unique_name
        upsert_fields({:replace, [:name]})
      end

      create :upsert_condition do
        upsert? true
        upsert_identity :unique_name
        upsert_condition expr(other == ^actor(:name))
      end
    end

    attributes do
      uuid_primary_key(:id)

      attribute :name, :string do
        public?(true)
      end

      attribute :other, :string do
        public?(true)
      end
    end

    relationships do
      has_many :variants, ProductCatalog.Variant do
        public?(true)
        destination_attribute(:product_id)
      end
    end
  end

  defmodule ProductCatalog.Variant do
    @moduledoc false
    alias ProductCatalog.Product, warn: false

    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets,
      extensions: []

    identities do
      identity(:sku, [:sku], pre_check_with: Domain)
    end

    actions do
      default_accept :*
      defaults([:read, :destroy, create: :*, update: :*])
    end

    attributes do
      uuid_primary_key(:id)

      attribute :product_id, :uuid do
        public?(true)
        allow_nil?(false)
      end

      attribute :sku, :string do
        public?(true)
        allow_nil?(false)
      end

      attribute(:color, :string, public?: true)
    end

    relationships do
      belongs_to :product, ProductCatalog.Product do
        public?(true)
      end
    end
  end

  alias ProductCatalog.Product

  describe "atomics" do
    test "atomics can be added to a changeset" do
      product =
        Product
        |> Ash.Changeset.for_create(:create, %{name: "foo"},
          upsert?: true,
          upsert_identity: :unique_name
        )
        |> Ash.Changeset.atomic_update(:name, expr(name <> " bar"))
        |> Ash.create!()

      assert product.name == "foo"

      updated =
        Product
        |> Ash.Changeset.for_create(:create, %{name: "foo"},
          upsert?: true,
          upsert_identity: :unique_name
        )
        |> Ash.Changeset.atomic_update(:name, expr(name <> " bar"))
        |> Ash.create!()

      assert updated.id == product.id
      assert updated.name == "foo bar"
    end
  end

  describe "upsert and load children" do
    test "Product.upsert_variants" do
      {:ok, p} = Product.create(%{})

      v = %{sku: "SOME_SKU", color: "Red"}
      v_updated = %{sku: v.sku, color: "Blue"}

      %{variants: [expected]} = Product.upsert_variants!(p, [v])

      assert expected.color == v.color

      # v_1 gets matched by sku and then updated
      assert %{variants: [expected_updated]} = Product.upsert_variants!(p, [v_updated])

      assert expected_updated.color == v_updated.color
    end

    test "upsert with upsert_fields" do
      product = Product.upsert!(%{name: "fred", other: "george"})
      assert product.name == "fred"
      assert product.other == "george"

      product = Product.upsert!(%{name: "fred", other: "malfoy"})
      assert product.other == "george"
    end

    test "upsert with :replace_all" do
      product = Product.upsert!(%{name: "fred", other: "george"})
      assert product.name == "fred"
      assert product.other == "george"

      product =
        Product
        |> Ash.Changeset.for_create(:upsert, %{name: "fred", other: "malfoy"},
          upsert_fields: :replace_all
        )
        |> Ash.create!()

      assert product.other == "malfoy"
    end

    test "upsert with replace list" do
      product = Product.upsert!(%{name: "fred", other: "george"})
      assert product.name == "fred"
      assert product.other == "george"

      product =
        Product
        |> Ash.Changeset.for_create(:upsert, %{name: "fred", other: "malfoy"},
          upsert_fields: [:name]
        )
        |> Ash.create!()

      assert product.other == "george"
    end

    test "upsert with :replace" do
      product = Product.upsert!(%{name: "fred", other: "george"})
      assert product.name == "fred"
      assert product.other == "george"

      product =
        Product
        |> Ash.Changeset.for_create(:upsert, %{name: "fred", other: "malfoy"},
          upsert_fields: {:replace, [:name]}
        )
        |> Ash.create!()

      assert product.other == "george"
    end

    test "upsert with :replace_all_except" do
      product = Product.upsert!(%{name: "fred", other: "george"})
      assert product.name == "fred"
      assert product.other == "george"

      product =
        Product
        |> Ash.Changeset.for_create(:upsert, %{name: "fred", other: "malfoy"},
          upsert_fields: {:replace_all_except, [:other]}
        )
        |> Ash.create!()

      assert product.other == "george"
    end
  end

  describe "upsert with upsert_condition referencing actor" do
    test "with correct actor" do
      Product.upsert_condition!(%{name: "fred", other: "george"}, actor: %{name: "george"})
      Product.upsert_condition!(%{name: "fred", other: "george"}, actor: %{name: "george"})
    end

    test "with wrong actor" do
      Product.upsert_condition!(%{name: "fred", other: "george"}, actor: %{name: "george"})

      assert_raise Ash.Error.Invalid, fn ->
        Product.upsert_condition!(%{name: "fred", other: "george"}, actor: %{name: "bob"})
      end
    end

    test "with no actor" do
      assert_raise Ash.Error.Invalid, fn ->
        Product.upsert_condition!(%{name: "fred", other: "george"})
      end
    end
  end

  defmodule Contact do
    @moduledoc false
    use Ash.Resource,
      data_layer: Ash.DataLayer.Ets,
      domain: Domain

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]
    end

    attributes do
      attribute(:email, :ci_string, primary_key?: true, allow_nil?: false, public?: true)
      attribute(:name, :string, public?: true)
      attribute(:note, :string, public?: true)
    end
  end

  defmodule Member do
    @moduledoc false
    use Ash.Resource,
      data_layer: Ash.DataLayer.Ets,
      domain: Domain

    ets do
      private?(true)
    end

    identities do
      identity :unique_email, [:email] do
        pre_check_with Domain
      end
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:email, :ci_string, allow_nil?: false, public?: true)
      attribute(:name, :string, public?: true)
      attribute(:note, :string, public?: true)
    end
  end

  defmodule KeyOnlyTag do
    @moduledoc false
    use Ash.Resource,
      data_layer: Ash.DataLayer.Ets,
      domain: Domain

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]
    end

    attributes do
      attribute(:name, :string, primary_key?: true, allow_nil?: false, public?: true)
    end
  end

  describe "upsert with false condition" do
    test "upsert with expr(false) condition fails on conflict" do
      # Create initial product
      Product.upsert!(%{name: "John", other: "initial"})

      # This should fail because the upsert_condition is false
      assert {:error, _} =
               Product
               |> Ash.Changeset.for_create(:create, %{name: "John", other: "updated"},
                 upsert?: true,
                 upsert_identity: :unique_name,
                 upsert_condition: expr(false)
               )
               |> Ash.create()
    end
  end

  describe "expand_upsert_fields wildcard vs explicit conflict key handling" do
    test "expand_upsert_fields/3 excludes upsert_keys for :replace_all and :replace_all_except only" do
      refute :email in Ash.Changeset.expand_upsert_fields(:replace_all, Member, [:email])
      assert :name in Ash.Changeset.expand_upsert_fields(:replace_all, Member, [:email])

      assert :email in Ash.Changeset.expand_upsert_fields(:replace_all, Member)

      except =
        Ash.Changeset.expand_upsert_fields({:replace_all_except, [:note]}, Member, [:email])

      refute :email in except
      refute :note in except
      assert :name in except

      assert Ash.Changeset.expand_upsert_fields({:replace, [:email, :name]}, Member, [:email]) ==
               [:email, :name]

      assert Ash.Changeset.expand_upsert_fields([:email, :name], Member, [:email]) ==
               [:email, :name]
    end

    test ":replace_all and :replace_all_except preserve ci_string primary key while explicit fields overwrite it" do
      Contact
      |> Ash.Changeset.for_create(:create, %{
        email: "Alice@Example.com",
        name: "Initial",
        note: "keep"
      })
      |> Ash.create!()

      updated_all =
        Contact
        |> Ash.Changeset.for_create(
          :create,
          %{email: "alice@example.com", name: "Updated", note: "changed"},
          upsert_fields: :replace_all
        )
        |> Ash.create!(upsert?: true)

      assert updated_all.email == Ash.CiString.new("Alice@Example.com")
      assert updated_all.name == "Updated"
      assert updated_all.note == "changed"

      updated_except =
        Contact
        |> Ash.Changeset.for_create(:create, %{
          email: "ALICE@example.com",
          name: "Updated2",
          note: "ignored"
        })
        |> Ash.create!(upsert?: true, upsert_fields: {:replace_all_except, [:note]})

      assert updated_except.email == Ash.CiString.new("Alice@Example.com")
      assert updated_except.name == "Updated2"
      assert updated_except.note == "changed"

      updated_explicit =
        Contact
        |> Ash.Changeset.for_create(:create, %{email: "alice@example.com", name: "Explicit"})
        |> Ash.create!(upsert?: true, upsert_fields: [:email, :name])

      assert updated_explicit.email == Ash.CiString.new("alice@example.com")
      assert updated_explicit.name == "Explicit"
    end

    test "deferred upsert_identity in Ash.create! re-expands wildcard upsert_fields from for_create" do
      created =
        Member
        |> Ash.Changeset.for_create(:create, %{
          email: "Carol@Example.com",
          name: "Initial",
          note: "keep"
        })
        |> Ash.create!()

      updated_except =
        Member
        |> Ash.Changeset.for_create(
          :create,
          %{email: "carol@example.com", name: "Updated", note: "ignored"},
          upsert_fields: {:replace_all_except, [:id, :note]}
        )
        |> Ash.create!(upsert?: true, upsert_identity: :unique_email)

      assert updated_except.id == created.id
      assert updated_except.email == Ash.CiString.new("Carol@Example.com")
      assert updated_except.name == "Updated"
      assert updated_except.note == "keep"

      # Explicit {:replace, fields} overwrites the ci_string identity key
      updated_replace =
        Member
        |> Ash.Changeset.for_create(:create, %{email: "carol@example.com", name: "Replaced"})
        |> Ash.create!(
          upsert?: true,
          upsert_identity: :unique_email,
          upsert_fields: {:replace, [:email, :name]}
        )

      assert updated_replace.id == created.id
      assert updated_replace.email == Ash.CiString.new("carol@example.com")
      assert updated_replace.name == "Replaced"
    end

    test "bulk_create :replace_all preserves ci_string conflict key while explicit upsert_fields overwrites it" do
      Contact
      |> Ash.Changeset.for_create(:create, %{email: "Bob@Example.com", name: "Initial"})
      |> Ash.create!()

      assert %Ash.BulkResult{records: [preserved]} =
               Ash.bulk_create!(
                 [%{email: "bob@example.com", name: "BulkAll"}],
                 Contact,
                 :create,
                 upsert?: true,
                 upsert_fields: :replace_all,
                 return_records?: true
               )

      assert preserved.email == Ash.CiString.new("Bob@Example.com")
      assert preserved.name == "BulkAll"

      assert %Ash.BulkResult{records: [overwritten]} =
               Ash.bulk_create!(
                 [%{email: "bob@example.com", name: "BulkExplicit"}],
                 Contact,
                 :create,
                 upsert?: true,
                 upsert_fields: [:email, :name],
                 return_records?: true
               )

      assert overwritten.email == Ash.CiString.new("bob@example.com")
      assert overwritten.name == "BulkExplicit"
    end

    test ":replace_all works on a key-only resource when stripping upsert_keys leaves no fields" do
      KeyOnlyTag
      |> Ash.Changeset.for_create(:create, %{name: "elixir"})
      |> Ash.create!()

      assert %{name: "elixir"} =
               KeyOnlyTag
               |> Ash.Changeset.for_create(:create, %{name: "elixir"})
               |> Ash.create!(upsert?: true, upsert_fields: :replace_all)

      assert %Ash.BulkResult{records: [%{name: "elixir"}]} =
               Ash.bulk_create!(
                 [%{name: "elixir"}],
                 KeyOnlyTag,
                 :create,
                 upsert?: true,
                 upsert_fields: :replace_all,
                 return_records?: true
               )
    end
  end
end
