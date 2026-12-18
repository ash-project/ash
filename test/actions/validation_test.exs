# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Actions.ValidationTest do
  @moduledoc false
  use ExUnit.Case, async: true

  require Ash.Query

  alias Ash.Test.Domain, as: Domain

  defmodule EmbeddedResource do
    @moduledoc false
    use Ash.Resource, data_layer: :embedded

    attributes do
      attribute :name, :string, allow_nil?: true, public?: true
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]
    end

    validations do
      validate present(:name)
    end
  end

  defmodule Profile do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]
    end

    validations do
      validate absent([:bio, :date]), on: :create
      validate present(:bio), on: :update
      validate absent(:date), on: :destroy

      validate one_of(:status, ["foo", "bar"])

      validate attribute_equals(:status, "foo") do
        where([attribute_equals(:foo, true)])
      end

      validate attribute_does_not_equal(:status, "foo"),
        where: attribute_equals(:foo, false)
    end

    attributes do
      uuid_primary_key :id

      attribute :bio, :string do
        public?(true)
      end

      attribute :date, :date do
        public?(true)
      end

      attribute :status, :string do
        public?(true)
      end

      attribute :foo, :boolean do
        public?(true)
      end

      attribute :embedded, EmbeddedResource do
        public?(true)
      end

      attribute :embedded_list, {:array, EmbeddedResource} do
        public?(true)
      end
    end
  end

  defmodule ExpressionValidationProfile do
    @moduledoc false

    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]
    end

    attributes do
      uuid_primary_key(:id)

      attribute :age, :integer do
        public?(true)
      end
    end

    validations do
      validate expr(^atomic_ref(:age) < 18),
        error_expr:
          expr(
            error(^Ash.Error.Changes.InvalidAttribute, %{
              field: :age,
              value: ^atomic_ref(:age),
              message: "must be at least 18",
              vars: %{}
            })
          ),
        on: :update
    end
  end

  describe "expression validations" do
    test "fails on update when the expression is true" do
      profile =
        ExpressionValidationProfile
        |> Ash.Changeset.for_create(:create, %{age: 18})
        |> Ash.create!()

      assert_raise Ash.Error.Invalid, ~r/must be at least 18/, fn ->
        profile
        |> Ash.Changeset.for_update(:update, %{age: 17})
        |> Ash.update!()
      end
    end

    test "passes on update when the expression is false" do
      profile =
        ExpressionValidationProfile
        |> Ash.Changeset.for_create(:create, %{age: 18})
        |> Ash.create!()

      updated =
        profile
        |> Ash.Changeset.for_update(:update, %{age: 19})
        |> Ash.update!()

      assert updated.age == 19
    end
  end

  test "validations run on create" do
    assert_raise(Ash.Error.Invalid, ~r/bio, date: must be absent/, fn ->
      Profile
      |> Ash.Changeset.for_create(:create, %{bio: "foobar"})
      |> Ash.create!()
    end)
  end

  test "validations only run when their when conditions validate properly" do
    Profile
    |> Ash.Changeset.for_create(:create, %{foo: false, status: "bar"})
    |> Ash.create!()

    Profile
    |> Ash.Changeset.for_create(:create, %{foo: true, status: "foo"})
    |> Ash.create!()

    assert_raise(Ash.Error.Invalid, ~r/status: must not equal \"foo\"/, fn ->
      Profile
      |> Ash.Changeset.for_create(:create, %{foo: false, status: "foo"})
      |> Ash.create!()
    end)

    assert_raise(Ash.Error.Invalid, ~r/status: must equal \"foo\"/, fn ->
      Profile
      |> Ash.Changeset.for_create(:create, %{foo: true, status: "bar"})
      |> Ash.create!()
    end)
  end

  test "validations run on update" do
    profile =
      Profile
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()

    assert_raise(Ash.Error.Invalid, ~r/bio: must be present/, fn ->
      profile
      |> Ash.Changeset.for_update(:update, %{})
      |> Ash.update!()
    end)
  end

  test "validations run on destroy" do
    profile =
      Profile
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()
      |> Ash.Changeset.for_update(:update, %{bio: "foo", date: Date.utc_today()})
      |> Ash.update!()

    assert_raise(Ash.Error.Invalid, ~r/date: must be absent/, fn ->
      profile
      |> Ash.destroy!()
    end)
  end

  describe "validations run for embedded resources" do
    test "they can return exceptions inside of embedded resources" do
      assert_raise(Ash.Error.Invalid, ~r/name: must be present/, fn ->
        Profile
        |> Ash.Changeset.for_create(:create, %{embedded: %{name: nil}})
        |> Ash.create!()
      end)
    end

    test "they can return exceptions inside of embedded lists" do
      assert_raise(Ash.Error.Invalid, ~r/name: must be present/, fn ->
        Profile
        |> Ash.Changeset.for_create(:create, %{embedded_list: [%{name: nil}]})
        |> Ash.create!()
      end)
    end
  end

  describe "one_of" do
    test "it succeeds if the value is in the list" do
      Profile
      |> Ash.Changeset.for_create(:create, %{status: "foo"})
      |> Ash.create!()
    end

    test "it fails if the value is not in the list" do
      assert_raise(Ash.Error.Invalid, ~r/expected one of \"foo, bar\"/, fn ->
        Profile
        |> Ash.Changeset.for_create(:create, %{status: "blart"})
        |> Ash.create!()
      end)
    end
  end

  describe "attribute_in" do
    defmodule AttributeInProfile do
      @moduledoc false
      use Ash.Resource,
        domain: Domain,
        data_layer: Ash.DataLayer.Ets

      ets do
        private? true
      end

      actions do
        default_accept :*
        defaults [:read, :destroy, create: :*, update: :*]
      end

      validations do
        validate attribute_in(:status, ["foo", "bar"])
      end

      attributes do
        uuid_primary_key :id

        attribute :status, :string do
          public?(true)
        end
      end
    end

    test "it succeeds if the value is in the list" do
      AttributeInProfile
      |> Ash.Changeset.for_create(:create, %{status: "foo"})
      |> Ash.create!()
    end

    test "it fails if the value is not in the list" do
      assert_raise(Ash.Error.Invalid, ~r/expected one of \"foo, bar\"/, fn ->
        AttributeInProfile
        |> Ash.Changeset.for_create(:create, %{status: "blart"})
        |> Ash.create!()
      end)
    end
  end

  describe "data_one_of" do
    defmodule StatusResource do
      @moduledoc false
      use Ash.Resource,
        domain: Domain,
        data_layer: Ash.DataLayer.Ets

      ets do
        private? true
      end

      actions do
        default_accept :*
        defaults [:read, :destroy, create: :*]

        update :update_non_atomic do
          require_atomic? false

          change fn changeset, _ctx ->
            # force non-atomic
            changeset
          end
        end

        update :update_atomic do
          require_atomic? true
        end
      end

      validations do
        validate data_one_of(:status, ["allowed", "valid"]), on: :update
      end

      attributes do
        uuid_primary_key :id

        attribute :status, :string do
          public?(true)
        end
      end
    end

    test "non-atomic: succeeds when original value is in the allowed list" do
      record =
        StatusResource
        |> Ash.Changeset.for_create(:create, %{status: "allowed"})
        |> Ash.create!()

      record
      |> Ash.Changeset.for_update(:update_non_atomic, %{status: "different"})
      |> Ash.update!()
    end

    test "non-atomic: fails when original value is not in the allowed list" do
      record =
        StatusResource
        |> Ash.Changeset.for_create(:create, %{status: "not_allowed"})
        |> Ash.create!()

      assert_raise(Ash.Error.Invalid, ~r/expected one of \"allowed, valid\"/, fn ->
        record
        |> Ash.Changeset.for_update(:update_non_atomic, %{status: "something"})
        |> Ash.update!()
      end)
    end

    test "atomic: succeeds when original value is in the allowed list" do
      record =
        StatusResource
        |> Ash.Changeset.for_create(:create, %{status: "valid"})
        |> Ash.create!()

      Ash.bulk_update!([record], :update_atomic, %{status: "changed"},
        return_records?: true,
        return_errors?: true
      )
    end

    test "atomic: fails when original value is not in the allowed list" do
      record =
        StatusResource
        |> Ash.Changeset.for_create(:create, %{status: "invalid"})
        |> Ash.create!()

      assert_raise(Ash.Error.Invalid, ~r/expected one of \"allowed, valid\"/, fn ->
        Ash.bulk_update!([record], :update_atomic, %{status: "updated"}, return_errors?: true)
      end)
    end
  end

  describe "attributes_present, attributes_absent" do
    defmodule Author do
      @moduledoc false
      use Ash.Resource,
        domain: Domain,
        data_layer: Ash.DataLayer.Ets

      ets do
        private? true
      end

      actions do
        default_accept :*
        defaults [:read, :destroy, create: :*, update: :*]

        update :fill_bar do
          require_atomic? false
          argument :bar, :integer, allow_nil?: false

          validate attributes_absent(:bar)
          validate present(:bar)

          change fn cs, _ctx ->
            arg_bar = cs |> Ash.Changeset.get_argument(:bar)
            cs |> Ash.Changeset.change_attribute(:bar, arg_bar)
          end

          validate attributes_present(:bar)
          validate present(:bar)
        end
      end

      attributes do
        uuid_primary_key :id

        attribute :bar, :integer do
          public?(true)
        end
      end
    end

    test "it checks an attribute but not an argument" do
      Author
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()
      |> Ash.Changeset.for_update(:fill_bar, %{bar: 1})
      |> Ash.update!()
    end
  end

  describe "present with at_least/at_most on atomic updates" do
    defmodule Contact do
      @moduledoc false
      use Ash.Resource,
        domain: Domain,
        data_layer: Ash.DataLayer.Ets

      ets do
        private? true
      end

      actions do
        default_accept :*
        defaults [:read, :destroy, create: :*]

        update :update_at_least do
          require_atomic? true
          validate present([:email, :phone], at_least: 1)
        end

        update :update_at_most do
          require_atomic? true
          validate present([:email, :phone], at_most: 1)
        end

        update :update_at_least_custom_message do
          require_atomic? true
          validate present([:email, :phone], at_least: 1), message: "need a way to reach you"
        end
      end

      attributes do
        uuid_primary_key :id
        attribute :email, :string, public?: true
        attribute :phone, :string, public?: true
      end
    end

    setup do
      %{record: Contact |> Ash.Changeset.for_create(:create, %{email: "a@b.c"}) |> Ash.create!()}
    end

    test "at_least passes with valid input", %{record: record} do
      assert %{phone: "555"} =
               record
               |> Ash.Changeset.for_update(:update_at_least, %{phone: "555"})
               |> Ash.update!()
    end

    test "at_least fails when too few are present", %{record: record} do
      assert_raise Ash.Error.Invalid, ~r/at least 1 of .* must be present/, fn ->
        record
        |> Ash.Changeset.for_update(:update_at_least, %{email: nil})
        |> Ash.update!()
      end
    end

    test "at_least works with an atomic bulk update", %{record: record} do
      assert %Ash.BulkResult{status: :success} =
               Contact
               |> Ash.Query.filter(id == ^record.id)
               |> Ash.bulk_update!(:update_at_least, %{phone: "555"}, strategy: :atomic)
    end

    test "at_most passes with valid input", %{record: record} do
      assert %{email: "x@y.z"} =
               record
               |> Ash.Changeset.for_update(:update_at_most, %{email: "x@y.z"})
               |> Ash.update!()
    end

    test "at_most fails when too many are present", %{record: record} do
      assert_raise Ash.Error.Invalid, ~r/at most 1 of .* must be present/, fn ->
        record
        |> Ash.Changeset.for_update(:update_at_most, %{phone: "555"})
        |> Ash.update!()
      end
    end

    test "at_least fails in an atomic bulk update", %{record: record} do
      assert %Ash.BulkResult{status: :error, errors: [error]} =
               Contact
               |> Ash.Query.filter(id == ^record.id)
               |> Ash.bulk_update(:update_at_least, %{email: nil},
                 strategy: :atomic,
                 return_errors?: true
               )

      assert Exception.message(error) =~ ~s(at least 1 of "email, phone" must be present)
    end

    test "at_most fails in an atomic bulk update", %{record: record} do
      assert %Ash.BulkResult{status: :error, errors: [error]} =
               Contact
               |> Ash.Query.filter(id == ^record.id)
               |> Ash.bulk_update(:update_at_most, %{phone: "555"},
                 strategy: :atomic,
                 return_errors?: true
               )

      assert Exception.message(error) =~ ~s(at most 1 of "email, phone" must be present)
    end

    test "a custom message is used in an atomic bulk update", %{record: record} do
      assert %Ash.BulkResult{status: :error, errors: [error]} =
               Contact
               |> Ash.Query.filter(id == ^record.id)
               |> Ash.bulk_update(:update_at_least_custom_message, %{email: nil},
                 strategy: :atomic,
                 return_errors?: true
               )

      assert Exception.message(error) =~ "need a way to reach you"
    end
  end

  describe "required" do
    defmodule Signup do
      @moduledoc false
      use Ash.Resource,
        domain: Domain,
        data_layer: Ash.DataLayer.Ets

      ets do
        private? true
      end

      actions do
        default_accept :*
        defaults [:read, :destroy]

        create :create do
          validate required([:email, :phone])
        end

        create :create_custom_message do
          validate required([:email, :phone]), message: "please fill this in"
        end

        update :update do
          require_atomic? true
          validate required([:email, :phone])
        end

        update :update_custom_message do
          require_atomic? true
          validate required([:email, :phone]), message: "please fill this in"
        end

        action :invite, :boolean do
          argument :email, :string
          argument :name, :string

          validate required([:email, :name])

          run fn _input, _ -> {:ok, true} end
        end
      end

      attributes do
        uuid_primary_key :id
        attribute :email, :string, public?: true
        attribute :phone, :string, public?: true
        attribute :age, :integer, public?: true
      end
    end

    test "returns an error only for the fields that are missing" do
      assert {:error, %Ash.Error.Invalid{errors: [error]}} =
               Signup
               |> Ash.Changeset.for_create(:create, %{email: "a@b.c"})
               |> Ash.create()

      assert %Ash.Error.Changes.InvalidAttribute{field: :phone, message: "is required"} = error
    end

    test "returns one error per missing field" do
      assert {:error, %Ash.Error.Invalid{errors: errors}} =
               Signup
               |> Ash.Changeset.for_create(:create, %{age: 20})
               |> Ash.create()

      assert errors |> Enum.map(& &1.field) |> Enum.sort() == [:email, :phone]
      assert Enum.all?(errors, &(&1.message == "is required"))
    end

    test "passes when every field is present" do
      assert %{email: "a@b.c", phone: "555"} =
               Signup
               |> Ash.Changeset.for_create(:create, %{email: "a@b.c", phone: "555"})
               |> Ash.create!()
    end

    test "does not add a required error to a field that failed to cast" do
      assert {:error, %Ash.Error.Invalid{errors: errors}} =
               Signup
               |> Ash.Changeset.for_create(:create, %{email: "a@b.c", phone: %{not: "a string"}})
               |> Ash.create()

      refute Enum.any?(errors, &(Map.get(&1, :message) == "is required"))
    end

    test "returns an error on the missing field in an atomic update" do
      record =
        Signup
        |> Ash.Changeset.for_create(:create, %{email: "a@b.c", phone: "555"})
        |> Ash.create!()

      assert {:error, %Ash.Error.Invalid{errors: [error]}} =
               record
               |> Ash.Changeset.for_update(:update, %{phone: nil})
               |> Ash.update()

      assert %Ash.Error.Changes.InvalidAttribute{field: :phone, message: "is required"} = error
    end

    test "returns an error in an atomic bulk update" do
      record =
        Signup
        |> Ash.Changeset.for_create(:create, %{email: "a@b.c", phone: "555"})
        |> Ash.create!()

      assert %Ash.BulkResult{status: :error, errors: [%Ash.Error.Invalid{errors: [error]}]} =
               Signup
               |> Ash.Query.filter(id == ^record.id)
               |> Ash.bulk_update(:update, %{phone: nil},
                 strategy: :atomic,
                 return_errors?: true
               )

      assert %Ash.Error.Changes.InvalidAttribute{field: :phone, message: "is required"} = error
    end

    test "a custom message is used for each missing field" do
      assert {:error, %Ash.Error.Invalid{errors: errors}} =
               Signup
               |> Ash.Changeset.for_create(:create_custom_message, %{age: 20})
               |> Ash.create()

      assert errors |> Enum.map(& &1.field) |> Enum.sort() == [:email, :phone]
      assert Enum.all?(errors, &(&1.message == "please fill this in"))
    end

    test "a custom message is used in an atomic update" do
      record =
        Signup
        |> Ash.Changeset.for_create(:create, %{email: "a@b.c", phone: "555"})
        |> Ash.create!()

      assert %Ash.BulkResult{status: :error, errors: [%Ash.Error.Invalid{errors: [error]}]} =
               Signup
               |> Ash.Query.filter(id == ^record.id)
               |> Ash.bulk_update(:update_custom_message, %{phone: nil},
                 strategy: :atomic,
                 return_errors?: true
               )

      assert %Ash.Error.Changes.InvalidAttribute{field: :phone, message: "please fill this in"} =
               error
    end

    test "returns an error for a missing argument of a generic action" do
      assert {:error, %Ash.Error.Invalid{errors: [error]}} =
               Signup
               |> Ash.ActionInput.for_action(:invite, %{email: "a@b.c"})
               |> Ash.run_action()

      assert %Ash.Error.Changes.InvalidAttribute{field: :name, message: "is required"} = error
    end
  end

  describe "sensitive value redaction in validation errors" do
    defmodule SensitiveResource do
      @moduledoc false
      use Ash.Resource,
        domain: Domain,
        data_layer: Ash.DataLayer.Ets

      ets do
        private? true
      end

      actions do
        default_accept :*
        defaults [:read, :destroy, create: :*, update: :*]

        create :create_with_sensitive_confirm do
          argument :confirm_secret, :string, allow_nil?: false, sensitive?: true
          validate confirm(:secret, :confirm_secret)
        end

        create :create_with_sensitive_one_of do
          validate one_of(:secret, ["allowed1", "allowed2"])
        end

        create :create_with_sensitive_argument_equals do
          argument :code, :string, allow_nil?: false, sensitive?: true
          validate argument_equals(:code, "correct")
        end

        create :create_with_sensitive_argument_does_not_equal do
          argument :code, :string, allow_nil?: false, sensitive?: true
          validate argument_does_not_equal(:code, "forbidden")
        end

        create :create_with_sensitive_argument_in do
          argument :code, :string, allow_nil?: false, sensitive?: true
          validate argument_in(:code, ["a", "b", "c"])
        end

        create :create_with_sensitive_compare do
          validate compare(:secret_number, greater_than: 10)
        end

        create :create_with_sensitive_string_length do
          validate string_length(:secret, min: 5)
        end

        update :update_atomic_sensitive_one_of do
          require_atomic? true
          validate one_of(:secret, ["allowed1", "allowed2"])
        end
      end

      attributes do
        uuid_primary_key :id

        attribute :secret, :string do
          public?(true)
          sensitive? true
        end

        attribute :secret_number, :integer do
          public?(true)
          sensitive? true
        end
      end
    end

    defp get_error(changeset) do
      changeset.errors |> List.first()
    end

    test "confirm: redacts value when field is sensitive" do
      error =
        SensitiveResource
        |> Ash.Changeset.for_create(:create_with_sensitive_confirm, %{
          "secret" => "foo",
          "confirm_secret" => "bar"
        })
        |> get_error()

      assert error.value == "**redacted**"
    end

    test "one_of: redacts value when attribute is sensitive" do
      error =
        SensitiveResource
        |> Ash.Changeset.for_create(:create_with_sensitive_one_of, %{"secret" => "invalid"})
        |> get_error()

      assert error.value == "**redacted**"
    end

    test "argument_equals: redacts value when argument is sensitive" do
      error =
        SensitiveResource
        |> Ash.Changeset.for_create(:create_with_sensitive_argument_equals, %{"code" => "wrong"})
        |> get_error()

      assert error.value == "**redacted**"
    end

    test "argument_does_not_equal: redacts value when argument is sensitive" do
      error =
        SensitiveResource
        |> Ash.Changeset.for_create(:create_with_sensitive_argument_does_not_equal, %{
          "code" => "forbidden"
        })
        |> get_error()

      assert error.value == "**redacted**"
    end

    test "argument_in: redacts value when argument is sensitive" do
      error =
        SensitiveResource
        |> Ash.Changeset.for_create(:create_with_sensitive_argument_in, %{"code" => "z"})
        |> get_error()

      assert error.value == "**redacted**"
    end

    test "compare: redacts value when attribute is sensitive" do
      error =
        SensitiveResource
        |> Ash.Changeset.for_create(:create_with_sensitive_compare, %{"secret_number" => 5})
        |> get_error()

      assert error.value == "**redacted**"
    end

    test "string_length: redacts value when attribute is sensitive" do
      error =
        SensitiveResource
        |> Ash.Changeset.for_create(:create_with_sensitive_string_length, %{"secret" => "ab"})
        |> get_error()

      assert error.value == "**redacted**"
    end

    test "atomic: redacts value when attribute is sensitive" do
      record =
        SensitiveResource
        |> Ash.Changeset.for_create(:create, %{secret: "bad_value"})
        |> Ash.create!()

      %Ash.BulkResult{errors: [%Ash.Error.Invalid{errors: errors}]} =
        Ash.bulk_update([record], :update_atomic_sensitive_one_of, %{}, return_errors?: true)

      assert Enum.any?(errors, &match?(%{value: "**redacted**"}, &1))
    end

    test "non-sensitive fields still show value" do
      error =
        Profile
        |> Ash.Changeset.for_create(:create, %{status: "blart"})
        |> get_error()

      assert error.value == "blart"
    end

    defmodule ConfirmResource do
      @moduledoc false
      use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

      ets do
        private? true
      end

      actions do
        default_accept :*
        defaults [:read, create: :*]

        update :confirm_secret_atomic do
          require_atomic? true
          argument :confirm_secret, :string, allow_nil?: false
          validate confirm(:secret, :confirm_secret)
        end
      end

      attributes do
        uuid_primary_key :id
        attribute :secret, :string, public?: true
      end
    end

    test "atomic confirm mismatch does not render the stored field value" do
      record =
        ConfirmResource
        |> Ash.Changeset.for_create(:create, %{secret: "TOP-SECRET-VALUE"})
        |> Ash.create!()

      %Ash.BulkResult{errors: [%Ash.Error.Invalid{errors: errors}]} =
        Ash.bulk_update([record], :confirm_secret_atomic, %{confirm_secret: "wrong-guess"},
          return_errors?: true
        )

      assert errors != []

      for error <- errors do
        refute inspect(error) =~ "TOP-SECRET-VALUE"
      end
    end
  end

  describe "conditional present validation with where clause" do
    defmodule Person do
      @moduledoc false
      use Ash.Resource,
        domain: Domain,
        data_layer: Ash.DataLayer.Ets

      ets do
        private? true
      end

      actions do
        default_accept :*
        defaults [:read, :destroy, create: :*, update: :*]
      end

      validations do
        validate present([:first_name, :last_name], where: [absent(:full_name)]) do
          message "must have either first_name and last_name or full_name"
        end
      end

      attributes do
        uuid_primary_key :id

        attribute :first_name, :string do
          public?(true)
        end

        attribute :last_name, :string do
          public?(true)
        end

        attribute :full_name, :string do
          public?(true)
        end
      end
    end

    test "validation does not trigger error when full_name is present" do
      assert_raise(
        Ash.Error.Invalid,
        ~r/unknown options \[:where\], valid options are: \[:at_least, :at_most, :exactly, :attributes\]/,
        fn ->
          Person
          |> Ash.Changeset.for_create(:create, %{full_name: "John Doe"})
          |> Ash.create!()
        end
      )
    end
  end

  describe "validations returning multiple errors" do
    defmodule MultipleErrors do
      @moduledoc false
      use Ash.Resource.Validation

      @impl true
      def validate(_changeset, _opts, _context) do
        {:error, ["first error", "second error"]}
      end
    end

    defmodule NeverRuns do
      @moduledoc false
      use Ash.Resource.Validation

      @impl true
      def validate(_changeset, _opts, _context) do
        {:error, "this validation should have been skipped"}
      end
    end

    defmodule MultiErrorProfile do
      @moduledoc false
      use Ash.Resource,
        domain: Domain,
        data_layer: Ash.DataLayer.Ets

      ets do
        private? true
      end

      attributes do
        uuid_primary_key :id
      end

      actions do
        default_accept :*
        defaults [:read, :destroy, create: :*, update: :*]

        create :multiple_errors do
          validate {MultipleErrors, []}
        end

        create :only_when_valid do
          validate {MultipleErrors, []}

          validate {NeverRuns, []} do
            only_when_valid? true
          end
        end
      end
    end

    test "a validation returning a list of errors produces one error per item" do
      assert {:error, error} =
               MultiErrorProfile
               |> Ash.Changeset.for_create(:multiple_errors, %{})
               |> Ash.create()

      assert [
               %Ash.Error.Changes.InvalidChanges{message: "first error"},
               %Ash.Error.Changes.InvalidChanges{message: "second error"}
             ] = error.errors
    end

    test "`only_when_valid?` skips validations after a previous one returned multiple errors" do
      assert {:error, error} =
               MultiErrorProfile
               |> Ash.Changeset.for_create(:only_when_valid, %{})
               |> Ash.create()

      assert [
               %Ash.Error.Changes.InvalidChanges{message: "first error"},
               %Ash.Error.Changes.InvalidChanges{message: "second error"}
             ] = error.errors
    end
  end
end
