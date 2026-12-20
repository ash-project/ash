# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Actions.BulkCreateTest do
  @moduledoc false
  use ExUnit.Case, async: true

  import Ash.Expr
  import ExUnit.CaptureLog

  alias Ash.Test.BulkTestChanges.ConditionalAfterActionErrorWithAfterTransaction
  alias Ash.Test.Domain, as: Domain

  defmodule Notifier do
    use Ash.Notifier

    def notify(notification) do
      send(self(), {:notification, notification})
      :ok
    end
  end

  defmodule AddAfterToTitle do
    use Ash.Resource.Change

    @impl Ash.Resource.Change
    def batch_change(changesets, _, _) do
      changesets
    end

    @impl Ash.Resource.Change
    def before_batch(changesets, _, _) do
      changesets
    end

    @impl Ash.Resource.Change
    def after_batch(results, _, _) do
      Stream.map(results, fn {_changeset, result} ->
        {:ok, %{result | title: result.title <> "_after"}}
      end)
    end
  end

  defmodule AddBeforeToTitle do
    use Ash.Resource.Change

    @impl Ash.Resource.Change
    def batch_change(changesets, _, _) do
      changesets
    end

    @impl Ash.Resource.Change
    def before_batch(changesets, _, _) do
      changesets
      |> Stream.map(fn changeset ->
        title = Ash.Changeset.get_attribute(changeset, :title)
        Ash.Changeset.force_change_attribute(changeset, :title, "before_" <> title)
      end)
    end

    @impl Ash.Resource.Change
    def after_batch(_, _, _) do
      :ok
    end
  end

  defmodule ChangeTitleBeforeAction do
    use Ash.Resource.Change

    @impl Ash.Resource.Change
    def change(changeset, _opts, _context) do
      Ash.Changeset.before_action(changeset, fn changeset ->
        Ash.Changeset.force_change_attribute(
          changeset,
          :title,
          "before_" <> Ash.Changeset.get_attribute(changeset, :title)
        )
      end)
    end
  end

  defmodule ChangeTitleInBeforeActionPhase do
    use Ash.Resource.Change

    @impl Ash.Resource.Change
    def change(changeset, _opts, _context) do
      Ash.Changeset.before_action(changeset, fn changeset ->
        Ash.Changeset.force_change_attribute(changeset, :title, "#{changeset.phase}")
      end)
    end
  end

  defmodule ChangeMessage do
    use Ash.Resource.Change

    @impl Ash.Resource.Change
    def change(changeset, opts, context) do
      send(self(), {:change, changeset, opts, context})
      changeset
    end

    @impl Ash.Resource.Change
    def batch_change(changesets, opts, context) do
      send(self(), {:batch_change, changesets, opts, context})
      changesets
    end

    @impl Ash.Resource.Change
    def after_batch(changesets_and_results, opts, context) do
      send(self(), {:after_batch, changesets_and_results, opts, context})
      :ok
    end
  end

  defmodule CopyTitleToStatusChange do
    @moduledoc false
    use Ash.Resource.Change

    @impl true
    def change(changeset, _, _) do
      title = Ash.Changeset.get_attribute(changeset, :title)
      Ash.Changeset.force_change_attribute(changeset, :status, title)
    end
  end

  defmodule ValidateStatusPresenceAndNotBad do
    @moduledoc false
    use Ash.Resource.Validation

    @impl true
    def validate(changeset, _, _) do
      case Ash.Changeset.get_attribute(changeset, :status) do
        nil -> {:error, field: :status, message: "status must be set"}
        "bad" -> {:error, field: :status, message: "status cannot be bad"}
        _ -> :ok
      end
    end
  end

  defmodule ValidateStatusNotUgly do
    @moduledoc false
    use Ash.Resource.Validation

    @impl true
    def validate(changeset, _, _) do
      case Ash.Changeset.get_attribute(changeset, :status) do
        nil -> {:error, field: :status, message: "status must be set by hook"}
        "ugly" -> {:error, field: :status, message: "status cannot be ugly"}
        _ -> :ok
      end
    end
  end

  defmodule ValidateCodeArgument do
    @moduledoc false
    use Ash.Resource.Validation

    @impl true
    def validate(changeset, _, _) do
      case Ash.Changeset.get_argument(changeset, :code) do
        "bad" -> {:error, field: :code, message: "code cannot be bad"}
        _ -> :ok
      end
    end
  end

  defmodule PostWithBulkValidationOrdering do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults [:read]

      create :create do
        primary? true
        accept [:title]
      end

      create :with_deferred_validation do
        accept [:title]
        argument :refuse?, :boolean, default: false

        change before_transaction(fn changeset, _context ->
                 if Ash.Changeset.get_argument(changeset, :refuse?) do
                   Ash.Changeset.add_error(changeset, "transaction guard rejected")
                 else
                   Ash.Changeset.force_change_attribute(changeset, :status, "admitted")
                 end
               end)

        validate attribute_equals(:status, "admitted"), before_action?: true
      end

      create :with_deferred_global_validation do
        accept [:title]

        change before_action(fn changeset, _context ->
                 Ash.Changeset.force_change_attribute(changeset, :status, "ugly")
               end)
      end

      create :with_code_argument do
        accept [:title]
        argument :code, :string
        validate ValidateCodeArgument
      end

      create :with_code_argument_message do
        accept [:title]
        argument :code, :string
        validate ValidateCodeArgument, message: "code is overridden"
      end
    end

    changes do
      change CopyTitleToStatusChange
    end

    validations do
      validate ValidateStatusPresenceAndNotBad
      validate ValidateStatusNotUgly, before_action?: true
    end

    policies do
      policy always() do
        authorize_if actor_attribute_equals(:allowed?, true)
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :title, :string, allow_nil?: false, public?: true
      attribute :status, :string, public?: true
    end
  end

  defmodule CaptureContext do
    @moduledoc false
    use Ash.Resource.Preparation

    @impl true
    def prepare(query, _opts, _context) do
      send(self(), {:query_context, query.context})
      query
    end
  end

  defmodule PostWithContextPreparation do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults [:read, create: :*]
    end

    preparations do
      prepare CaptureContext
    end

    attributes do
      uuid_primary_key :id
      attribute :title, :string, public?: true
    end
  end

  defmodule Org do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets

    attributes do
      uuid_primary_key :id
    end

    actions do
      default_accept :*
      defaults create: :*
    end
  end

  defmodule Author do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults [:read, :create, :update, :destroy]

      create :create_with_posts do
        argument :post_ids, {:array, :uuid} do
          allow_nil? false
          constraints min_length: 1
        end

        change manage_relationship(:post_ids, :posts, type: :append)
      end
    end

    attributes do
      uuid_primary_key :id

      attribute :name, :string do
        public?(true)
      end
    end

    relationships do
      has_many :posts, Ash.Test.Actions.BulkCreateTest.Post,
        destination_attribute: :author_id,
        public?: true
    end
  end

  defmodule PostLink do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    attributes do
      attribute :type, :string do
        public?(true)
      end
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]
    end

    relationships do
      belongs_to :source_post, Ash.Test.Actions.BulkCreateTest.Post,
        primary_key?: true,
        allow_nil?: false,
        public?: true

      belongs_to :destination_post, Ash.Test.Actions.BulkCreateTest.Post,
        primary_key?: true,
        allow_nil?: false,
        public?: true
    end
  end

  defmodule AtomicOnlyValidation do
    use Ash.Resource.Validation

    @impl true
    def atomic(_, _, _) do
      :ok
    end
  end

  defmodule AtomicOnlyChange do
    @moduledoc "A change that only implements atomic/3 — no change/3 or batch_change/3."
    use Ash.Resource.Change

    @impl true
    def atomic(_changeset, opts, _context) do
      value = opts[:expr]
      attribute = opts[:attribute]

      {:atomic_set, %{attribute => value}}
    end
  end

  defmodule NotAtomicChange do
    @moduledoc "A change that always returns {:not_atomic, reason} from atomic/3."
    use Ash.Resource.Change

    @impl true
    def atomic(_changeset, _opts, _context) do
      {:not_atomic, "this change cannot run atomically"}
    end
  end

  defmodule Post do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets,
      notifiers: [Notifier],
      authorizers: [Ash.Policy.Authorizer]

    alias Ash.Test.Actions.BulkCreateTest.Org

    ets do
      private? true
    end

    multitenancy do
      strategy :attribute
      attribute :org_id
      global? true
    end

    calculations do
      calculate :hidden_calc, :string, expr("something") do
        public?(true)
      end
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]

      create :create_with_before_action do
        accept [:title]
        change ChangeTitleBeforeAction
      end

      create :create_with_before_action_phase do
        accept [:title]
        change ChangeTitleInBeforeActionPhase
      end

      create :create_with_actor_referencing_upsert_condition do
        upsert? true
        upsert_condition expr(upsert_conflict(:title) != ^actor(:title))
      end

      create :create_with_related_posts do
        argument :related_post_ids, {:array, :uuid} do
          allow_nil? false
          constraints min_length: 1
        end

        change manage_relationship(:related_post_ids, :related_posts, type: :append)
      end

      create :create_with_change do
        change fn changeset, _ ->
                 title = Ash.Changeset.get_attribute(changeset, :title)
                 Ash.Changeset.force_change_attribute(changeset, :title, title <> "_stuff")
               end,
               only_when_valid?: true
      end

      create :create_with_argument do
        argument :a_title, :string do
          allow_nil? false
        end

        change set_attribute(:title, arg(:a_title))
      end

      create :create_with_before_transaction do
        change before_transaction(fn changeset, _context ->
                 title = Ash.Changeset.get_attribute(changeset, :title)

                 Ash.Changeset.force_change_attribute(
                   changeset,
                   :title,
                   "before_transaction_" <> title
                 )
               end)
      end

      create :create_with_after_action do
        change after_action(fn _changeset, result, _context ->
                 {:ok, %{result | title: result.title <> "_stuff"}}
               end)
      end

      create :create_with_after_batch do
        change {AddAfterToTitle, thing: context(:thing)}
        change AddBeforeToTitle
      end

      create :create_with_after_transaction do
        change after_transaction(fn
                 _changeset, {:ok, result}, _context ->
                   {:ok, %{result | title: result.title <> "_stuff"}}

                 _changeset, {:error, error}, _context ->
                   send(self(), {:error, error})
                   {:error, error}
               end)
      end

      create :create_with_policy do
        argument :authorize?, :boolean, allow_nil?: false

        change set_context(%{authorize?: arg(:authorize?)})
      end

      create :create_with_atomic_only_validation do
        validate AtomicOnlyValidation
      end

      create :create_message do
        change ChangeMessage
      end

      create :create_with_conditional_after_action_error do
        accept [:title, :author_id]
        change ConditionalAfterActionErrorWithAfterTransaction
      end

      create :create_with_nested_bulk_update do
        change after_action(fn changeset, result, context ->
                 other_posts = Post |> Ash.read!(tenant: changeset.tenant, authorize?: false)

                 other_posts
                 |> Enum.reject(fn post -> post.id == result.id end)
                 |> Ash.bulk_update!(:update, %{title2: "nested_update"},
                   notify?: true,
                   strategy: :stream,
                   return_records?: false,
                   tenant: changeset.tenant,
                   authorize?: false
                 )

                 {:ok, result}
               end)
      end

      create :create_with_nested_bulk_create do
        change after_action(fn changeset, result, context ->
                 Ash.bulk_create!([%{title: "nested_post"}], Post, :create,
                   notify?: true,
                   return_records?: false,
                   tenant: changeset.tenant,
                   authorize?: false
                 )

                 {:ok, result}
               end)
      end

      create :create_with_atomic_set do
        accept [:title]

        argument :title_suffix, :string, allow_nil?: false

        change atomic_set(:title2, expr(^arg(:title_suffix) <> "_computed"))
      end

      create :create_with_atomic_only_change do
        accept [:title]

        argument :suffix, :string, allow_nil?: false

        change {AtomicOnlyChange, attribute: :title2, expr: expr(^arg(:suffix) <> "_atomic_only")}
      end

      create :create_with_not_atomic_change do
        accept [:title]
        change NotAtomicChange
      end
    end

    identities do
      identity :unique_title, :title do
        pre_check_with Ash.Test.Actions.BulkCreateTest.Domain
      end
    end

    field_policies do
      field_policy [:hidden_calc, :hidden_attribute] do
        forbid_if always()
      end

      field_policy :* do
        authorize_if always()
      end
    end

    policies do
      policy action(:create_with_policy) do
        authorize_if context_equals(:authorize?, true)
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :title, :string, allow_nil?: false, public?: true
      attribute :title2, :string, public?: true
      attribute :title3, :string, public?: true
      attribute :hidden_attribute, :string, public?: true

      timestamps()
    end

    relationships do
      belongs_to :org, Org do
        public?(true)
        allow_nil? false
        attribute_public? false
      end

      belongs_to :author, Author, public?: true

      many_to_many :related_posts, __MODULE__,
        through: PostLink,
        source_attribute_on_join_resource: :source_post_id,
        destination_attribute_on_join_resource: :destination_post_id,
        public?: true
    end
  end

  defmodule Tenant do
    @doc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults [:read, :create, :update, :destroy]
    end

    attributes do
      uuid_primary_key :id, writable?: true
    end

    defimpl Ash.ToTenant do
      def to_tenant(tenant, _resource), do: tenant.id
    end
  end

  defmodule MultitenantTagLink do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    multitenancy do
      strategy :attribute
      attribute :tenant_id
    end

    attributes do
      attribute :type, :string do
        public?(true)
      end
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]
    end

    relationships do
      belongs_to :tenant, Tenant, allow_nil?: false, primary_key?: true

      belongs_to :source_tag, Ash.Test.Actions.BulkCreateTest.MultitenantTag,
        primary_key?: true,
        allow_nil?: false,
        public?: true

      belongs_to :destination_tag, Ash.Test.Actions.BulkCreateTest.MultitenantTag,
        primary_key?: true,
        allow_nil?: false,
        public?: true
    end
  end

  defmodule MultitenantTag do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    multitenancy do
      strategy :attribute
      attribute :tenant_id
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]

      create :create_with_related_tags do
        argument :related_tags, {:array, :string} do
          allow_nil? false
          constraints min_length: 1, items: [min_length: 1]
        end

        change manage_relationship(:related_tags,
                 on_lookup: :relate,
                 on_no_match: :create,
                 value_is_key: :name,
                 use_identities: [:name]
               )
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :name, :string, allow_nil?: false, public?: true

      timestamps()
    end

    relationships do
      belongs_to :tenant, Tenant, allow_nil?: false

      many_to_many :related_tags, __MODULE__,
        through: MultitenantTagLink,
        source_attribute_on_join_resource: :source_tag_id,
        destination_attribute_on_join_resource: :destination_tag_id,
        public?: true
    end

    identities do
      identity :name, [:name], pre_check_with: Domain
    end
  end

  defmodule Product do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      default_accept [:gtin, :title]
      defaults [:read, :update, :destroy]

      create :create do
        primary? true

        argument :price, :map
        change manage_relationship(:price, type: :create)

        upsert? true
        upsert_fields {:replace_all_except, [:gtin, :id, :inserted_at]}
        upsert_identity :unique_gtin
        upsert_condition expr(false)
      end
    end

    attributes do
      uuid_v7_primary_key :id

      attribute :gtin, :string do
        allow_nil? false
        public? true
      end

      attribute :title, :string, public?: true

      timestamps()
    end

    relationships do
      has_one :price, Ash.Test.Actions.BulkCreateTest.Price, public?: true
    end

    identities do
      identity :unique_gtin, :gtin do
        pre_check_with Ash.Test.Actions.BulkCreateTest.Domain
      end
    end
  end

  defmodule Price do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      default_accept [:max, :min, :rrp]

      defaults [:read, :update, :destroy]

      create :create do
        primary? true
        upsert? true
        upsert_fields {:replace_all_except, [:inserted_at]}
      end
    end

    attributes do
      attribute :max, :integer, public?: true
      attribute :min, :integer, public?: true
      attribute :rrp, :integer, public?: true
      timestamps()
    end

    relationships do
      belongs_to :product, Product do
        allow_nil? false
        primary_key? true
        public? false
      end
    end
  end

  test "returns created records" do
    org =
      Org
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()

    assert %Ash.BulkResult{records: [%{title: "title1"}, %{title: "title2"}]} =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
               return_records?: true,
               return_errors?: true,
               authorize?: false,
               sorted?: true,
               tenant: org.id
             )
  end

  test "reloads the created records with the action's context" do
    shared_context = %{some_id: Ash.UUID.generate()}

    assert %Ash.BulkResult{records: [%{title: "title"}]} =
             Ash.bulk_create!([%{title: "title"}], PostWithContextPreparation, :create,
               return_records?: true,
               context: %{caller: :value, shared: shared_context, private: %{marked?: true}}
             )

    assert_receive {:query_context, context}
    assert %{caller: :value, shared: ^shared_context, private: %{marked?: true}} = context
    refute Map.has_key?(context, :bulk_create)
  end

  test "runs before action hooks" do
    org =
      Org
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()

    assert %Ash.BulkResult{records: [%{title: "before_title1"}, %{title: "before_title2"}]} =
             Ash.bulk_create!(
               [%{title: "title1"}, %{title: "title2"}],
               Post,
               :create_with_before_action,
               return_records?: true,
               return_errors?: true,
               authorize?: false,
               sorted?: true,
               tenant: org.id
             )
  end

  test "runs before action hooks in the before_action phase" do
    org =
      Org
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()

    assert %Ash.BulkResult{records: [%{title: "before_action"}, %{title: "before_action"}]} =
             Ash.bulk_create!(
               [%{title: "title1"}, %{title: "title2"}],
               Post,
               :create_with_before_action_phase,
               return_records?: true,
               return_errors?: true,
               authorize?: false,
               sorted?: true,
               tenant: org.id
             )
  end

  test "runs changes" do
    org =
      Org
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()

    assert %Ash.BulkResult{
             records: [
               %{title: "title1_stuff", __metadata__: %{tenant: tenant}},
               %{title: "title2_stuff", __metadata__: %{tenant: tenant}}
             ]
           } =
             Ash.bulk_create!(
               [%{title: "title1"}, %{title: "title2"}],
               Post,
               :create_with_change,
               tenant: org.id,
               return_records?: true,
               authorize?: false,
               sorted?: true
             )

    assert tenant == org.id
  end

  test "accepts arguments" do
    org =
      Org
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()

    assert %Ash.BulkResult{records: [%{title: "title1"}, %{title: "title2"}]} =
             Ash.bulk_create!(
               [%{a_title: "title1"}, %{a_title: "title2"}],
               Post,
               :create_with_argument,
               return_records?: true,
               tenant: org.id,
               sorted?: true,
               authorize?: false
             )
  end

  test "runs after batch hooks" do
    org =
      Org
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()

    assert %Ash.BulkResult{
             records: [%{title: "before_title1_after"}, %{title: "before_title2_after"}]
           } =
             Ash.bulk_create!(
               [%{title: "title1"}, %{title: "title2"}],
               Post,
               :create_with_after_batch,
               tenant: org.id,
               return_records?: true,
               sorted?: true,
               authorize?: false
             )

    assert %{title: "before_title_after"} =
             Ash.create!(
               Post,
               %{title: "title"},
               action: :create_with_after_batch,
               tenant: org.id,
               authorize?: false
             )
  end

  test "runs after batch hooks with legacy data layers (no refs)" do
    Application.put_env(:ash, :test_bulk_index_only, true)

    try do
      org =
        Org
        |> Ash.Changeset.for_create(:create, %{})
        |> Ash.create!()

      assert %Ash.BulkResult{
               records: [%{title: "before_title1_after"}, %{title: "before_title2_after"}]
             } =
               Ash.bulk_create!(
                 [%{title: "title1"}, %{title: "title2"}],
                 Post,
                 :create_with_after_batch,
                 tenant: org.id,
                 return_records?: true,
                 sorted?: true,
                 authorize?: false
               )

      assert %{title: "before_title_after"} =
               Ash.create!(
                 Post,
                 %{title: "title"},
                 action: :create_with_after_batch,
                 tenant: org.id,
                 authorize?: false
               )
    after
      Application.delete_env(:ash, :test_bulk_index_only)
    end
  end

  test "will return error count" do
    org =
      Org
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()

    assert %Ash.BulkResult{records: [%{title: "title1_stuff"}], error_count: 1, errors: nil} =
             Ash.bulk_create(
               [%{title: "title1"}, %{title: %{foo: :bar}}],
               Post,
               :create_with_change,
               tenant: org.id,
               return_records?: true,
               stop_on_error?: false,
               return_errors?: false,
               sorted?: true,
               authorize?: false
             )
  end

  test "will return errors on request" do
    org =
      Org
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()

    assert %Ash.BulkResult{
             records: [%{title: "title1_stuff"}],
             error_count: 1,
             errors: [%Ash.Error.Invalid{}]
           } =
             Ash.bulk_create(
               [%{title: "title1"}, %{title: %{foo: :bar}}],
               Post,
               :create_with_change,
               tenant: org.id,
               return_records?: true,
               stop_on_error?: false,
               return_errors?: true,
               sorted?: true,
               authorize?: false
             )
  end

  test "supplies arguments to after_batch" do
    org =
      Org
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()

    assert %Ash.BulkResult{status: :success} =
             Ash.bulk_create!(
               [%{title: "title1"}],
               Post,
               :create_message,
               tenant: org.id,
               return_records?: false,
               return_errors?: true,
               authorize?: false
             )

    assert_received {:after_batch, [{%Ash.Changeset{}, %Post{}}], _opts, _context}
  end

  test "properly sets the status to `:partial_success` without `return_records?`" do
    org =
      Org
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()

    assert %Ash.BulkResult{
             error_count: 1,
             status: :partial_success,
             errors: [%Ash.Error.Invalid{}]
           } =
             Ash.bulk_create(
               [%{title: "title1"}, %{title: %{foo: :bar}}],
               Post,
               :create_with_change,
               tenant: org.id,
               return_errors?: true,
               stop_on_error?: false,
               sorted?: true,
               authorize?: false
             )
  end

  test "can upsert with list" do
    org =
      Org
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()

    assert %Ash.BulkResult{
             records: [
               %{title: "title1", title2: "changes", title3: "wont"},
               %{title: "title2", title2: "changes", title3: "wont"},
               %{title: "title3", title2: "changes", title3: "wont"}
             ]
           } =
             Ash.bulk_create!(
               [
                 %{title: "title1", title2: "changes", title3: "wont"},
                 %{title: "title2", title2: "changes", title3: "wont"},
                 %{title: "title3", title2: "changes", title3: "wont"}
               ],
               Post,
               :create,
               tenant: org.id,
               return_errors?: true,
               return_records?: true,
               sorted?: true,
               return_errors?: true,
               authorize?: false
             )

    assert %Ash.BulkResult{
             records: [
               %{title: "title1", title2: "did_change", title3: "wont"},
               %{title: "title2", title2: "did_change", title3: "wont"}
             ]
           } =
             Ash.bulk_create!(
               [
                 %{title: "title1", title2: "did_change", title3: "oh no"},
                 %{title: "title2", title2: "did_change", title3: "what happened"},
                 %{title: "title3", title2: "shouldn't even", title3: "be in result"}
               ],
               Post,
               :create,
               return_errors?: true,
               return_records?: true,
               tenant: org.id,
               upsert?: true,
               return_errors?: true,
               upsert_identity: :unique_title,
               upsert_fields: [:title2],
               upsert_condition: expr(upsert_conflict(:title) != "title3"),
               sorted?: true,
               authorize?: false
             )
  end

  test "can upsert with an actor reference in the upsert condition" do
    org =
      Org
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()

    assert %Ash.BulkResult{
             records: [
               %{title: "title1", title2: "changes", title3: "wont"},
               %{title: "title2", title2: "changes", title3: "wont"},
               %{title: "title3", title2: "changes", title3: "wont"}
             ]
           } =
             Ash.bulk_create!(
               [
                 %{title: "title1", title2: "changes", title3: "wont"},
                 %{title: "title2", title2: "changes", title3: "wont"},
                 %{title: "title3", title2: "changes", title3: "wont"}
               ],
               Post,
               :create,
               tenant: org.id,
               return_errors?: true,
               return_records?: true,
               sorted?: true,
               return_errors?: true,
               authorize?: false
             )

    assert %Ash.BulkResult{
             records: [
               %{title: "title1", title2: "did_change", title3: "wont"},
               %{title: "title2", title2: "did_change", title3: "wont"}
             ]
           } =
             Ash.bulk_create!(
               [
                 %{title: "title1", title2: "did_change", title3: "oh no"},
                 %{title: "title2", title2: "did_change", title3: "what happened"},
                 %{title: "title3", title2: "shouldn't even", title3: "be in result"}
               ],
               Post,
               :create_with_actor_referencing_upsert_condition,
               return_errors?: true,
               return_records?: true,
               tenant: org.id,
               upsert?: true,
               return_errors?: true,
               upsert_identity: :unique_title,
               upsert_fields: [:title2],
               actor: %{title: "title3"},
               upsert_condition: expr(upsert_conflict(:title) != ^actor(:title)),
               sorted?: true,
               authorize?: false
             )
  end

  test "respects upsert_condition despite we have a relationship" do
    product =
      Ash.bulk_create(
        [
          %{
            gtin: "1234567891011",
            title: "Nano Bubble Gum",
            price: %{
              min: 123,
              max: 456,
              rrp: 789
            }
          }
        ],
        Product,
        :create,
        return_errors?: true,
        return_records?: true
      )
      |> then(fn result -> List.first(result.records) end)

    assert product.gtin == "1234567891011"
    assert product.title == "Nano Bubble Gum"
    assert product.price.min == 123
    assert product.price.max == 456
    assert product.price.rrp == 789

    result =
      Ash.bulk_create(
        [
          %{
            gtin: "1234567891011",
            title: "Nano Bubble Gum",
            price: %{
              # Note: we try to change the price here.
              min: 234,
              max: 567,
              rrp: 890
            }
          }
        ],
        Product,
        :create,
        return_errors?: true,
        return_records?: true,
        upsert?: true,
        # But the upsert_condition says "no!".
        upsert_condition: expr(false)
      )

    assert result.records == []
  end

  test "returns skipped upserts when upsert_condition prevents update and return_skipped_upserts? is true" do
    org =
      Org
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()

    assert %Ash.BulkResult{records: [%{title: "title1", title2: "initial"}]} =
             Ash.bulk_create!(
               [%{title: "title1", title2: "initial"}],
               Post,
               :create,
               tenant: org.id,
               return_records?: true,
               authorize?: false
             )

    result =
      Ash.bulk_create(
        [%{title: "title1", title2: "attempted_change"}],
        Post,
        :create,
        tenant: org.id,
        return_records?: true,
        upsert?: true,
        upsert_identity: :unique_title,
        upsert_fields: [:title2],
        upsert_condition: expr(false),
        return_skipped_upsert?: true,
        authorize?: false
      )

    assert %Ash.BulkResult{records: [returned_record]} = result
    assert returned_record.title == "title1"
    # The title2 should still be "initial" since the upsert was skipped
    assert returned_record.title2 == "initial"
  end

  test "can upsert with :replace" do
    org =
      Org
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()

    assert %Ash.BulkResult{
             records: [
               %{title: "title1", title2: "changes", title3: "wont"},
               %{title: "title2", title2: "changes", title3: "wont"}
             ]
           } =
             Ash.bulk_create!(
               [
                 %{title: "title1", title2: "changes", title3: "wont"},
                 %{title: "title2", title2: "changes", title3: "wont"}
               ],
               Post,
               :create,
               tenant: org.id,
               return_records?: true,
               sorted?: true,
               authorize?: false
             )

    assert %Ash.BulkResult{
             records: [
               %{title: "title1", title2: "did_change", title3: "wont"},
               %{title: "title2", title2: "did_change", title3: "wont"}
             ]
           } =
             Ash.bulk_create!(
               [
                 %{title: "title1", title2: "did_change", title3: "oh no"},
                 %{title: "title2", title2: "did_change", title3: "what happened"}
               ],
               Post,
               :create,
               return_records?: true,
               upsert?: true,
               tenant: org.id,
               upsert_identity: :unique_title,
               upsert_fields: {:replace, [:title2]},
               sorted?: true,
               authorize?: false
             )
  end

  test "can upsert with :replace_all" do
    org =
      Org
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()

    assert %Ash.BulkResult{
             records: [
               %{title: "title1", title2: "changes", title3: "changes"},
               %{title: "title2", title2: "changes", title3: "changes"}
             ]
           } =
             Ash.bulk_create!(
               [
                 %{title: "title1", title2: "changes", title3: "changes"},
                 %{title: "title2", title2: "changes", title3: "changes"}
               ],
               Post,
               :create,
               return_records?: true,
               tenant: org.id,
               sorted?: true,
               authorize?: false
             )

    assert %Ash.BulkResult{
             records: [
               %{title: "title1", title2: "did_change", title3: "did_change"},
               %{title: "title2", title2: "did_change", title3: "did_change"}
             ]
           } =
             Ash.bulk_create!(
               [
                 %{title: "title1", title2: "did_change", title3: "did_change"},
                 %{title: "title2", title2: "did_change", title3: "did_change"}
               ],
               Post,
               :create,
               return_records?: true,
               tenant: org.id,
               upsert?: true,
               upsert_identity: :unique_title,
               upsert_fields: :replace_all,
               sorted?: true,
               authorize?: false
             )
  end

  test "can upsert with :replace_all_except" do
    org =
      Org
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()

    assert %Ash.BulkResult{
             records: [
               %{title: "title1", title2: "changes", title3: "wont"},
               %{title: "title2", title2: "changes", title3: "wont"}
             ]
           } =
             Ash.bulk_create!(
               [
                 %{title: "title1", title2: "changes", title3: "wont"},
                 %{title: "title2", title2: "changes", title3: "wont"}
               ],
               Post,
               :create,
               tenant: org.id,
               return_records?: true,
               sorted?: true,
               authorize?: false
             )

    assert %Ash.BulkResult{
             records: [
               %{title: "title1", title2: "did_change", title3: "wont"},
               %{title: "title2", title2: "did_change", title3: "wont"}
             ]
           } =
             Ash.bulk_create!(
               [
                 %{title: "title1", title2: "did_change", title3: "oh no"},
                 %{title: "title2", title2: "did_change", title3: "what happened"}
               ],
               Post,
               :create,
               return_records?: true,
               tenant: org.id,
               upsert?: true,
               upsert_identity: :unique_title,
               upsert_fields: {:replace_all_except, [:title, :title3]},
               sorted?: true,
               authorize?: false
             )
  end

  test "runs before transaction hooks" do
    org =
      Org
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()

    assert %Ash.BulkResult{
             records: [
               %{title: "before_transaction_title1"},
               %{title: "before_transaction_title2"}
             ]
           } =
             Ash.bulk_create!(
               [%{title: "title1"}, %{title: "title2"}],
               Post,
               :create_with_before_transaction,
               tenant: org.id,
               return_records?: true,
               sorted?: true,
               authorize?: false
             )
  end

  test "runs after action hooks" do
    org =
      Org
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()

    assert %Ash.BulkResult{records: [%{title: "title1_stuff"}, %{title: "title2_stuff"}]} =
             Ash.bulk_create!(
               [%{title: "title1"}, %{title: "title2"}],
               Post,
               :create_with_after_action,
               tenant: org.id,
               return_records?: true,
               sorted?: true,
               authorize?: false
             )
  end

  test "runs after transaction hooks on success" do
    org =
      Org
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()

    assert %Ash.BulkResult{
             records: [%{title: "title1_stuff"}, %{title: "title2_stuff"}]
           } =
             Ash.bulk_create!(
               [%{title: "title1"}, %{title: "title2"}],
               Post,
               :create_with_after_transaction,
               tenant: org.id,
               return_records?: true,
               return_errors?: true,
               sorted?: true,
               authorize?: false
             )
  end

  test "runs after transaction hooks on failure" do
    org =
      Org
      |> Ash.Changeset.for_create(:create, %{})
      |> Ash.create!()

    assert %Ash.BulkResult{error_count: 2} =
             Ash.bulk_create(
               [%{title: 1}, %{title: 2}],
               Post,
               :create_with_after_transaction,
               sorted?: true,
               stop_on_error?: false,
               authorize?: false,
               tenant: org.id
             )

    assert_receive {:error, _error}
    assert_receive {:error, _error}
  end

  describe "authorization" do
    test "policy success results in successes" do
      org =
        Org
        |> Ash.Changeset.for_create(:create, %{})
        |> Ash.create!()

      assert %Ash.BulkResult{records: [%{title: "title1"}, %{title: "title2"}]} =
               Ash.bulk_create!(
                 [%{title: "title1", authorize?: true}, %{title: "title2", authorize?: true}],
                 Post,
                 :create_with_policy,
                 tenant: org.id,
                 authorize?: true,
                 return_errors?: true,
                 return_records?: true,
                 sorted?: true
               )
    end

    test "field authorization is run" do
      org =
        Org
        |> Ash.Changeset.for_create(:create, %{})
        |> Ash.create!()

      assert %Ash.BulkResult{
               records: [
                 %{hidden_attribute: %Ash.ForbiddenField{}, hidden_calc: %Ash.ForbiddenField{}},
                 %{hidden_attribute: %Ash.ForbiddenField{}, hidden_calc: %Ash.ForbiddenField{}}
               ]
             } =
               Ash.bulk_create!(
                 [
                   %{title: "title1", authorize?: true},
                   %{title: "title2", authorize?: true}
                 ],
                 Post,
                 :create_with_policy,
                 authorize?: true,
                 tenant: org.id,
                 return_records?: true,
                 sorted?: true,
                 load: [:hidden_calc]
               )
    end

    test "policy failure results in failures" do
      org =
        Org
        |> Ash.Changeset.for_create(:create, %{})
        |> Ash.create!()

      assert %Ash.BulkResult{errors: [%Ash.Error.Forbidden{}, %Ash.Error.Forbidden{}]} =
               Ash.bulk_create(
                 [
                   %{title: "title1", authorize?: false},
                   %{title: "title2", authorize?: false}
                 ],
                 Post,
                 :create_with_policy,
                 authorize?: true,
                 tenant: org.id,
                 return_records?: true,
                 stop_on_error?: false,
                 return_errors?: true,
                 sorted?: true
               )
    end
  end

  describe "streaming" do
    test "a stream is returned when inputs are empty" do
      assert [] =
               []
               |> Ash.bulk_create!(
                 Post,
                 :create_with_policy,
                 authorize?: true,
                 return_stream?: true,
                 return_records?: true
               )
               |> Enum.to_list()
    end

    test "by default nothing is returned in the stream" do
      org =
        Org
        |> Ash.Changeset.for_create(:create, %{})
        |> Ash.create!()

      message =
        capture_log(fn ->
          assert [] =
                   [
                     %{title: "title1", authorize?: true},
                     %{title: "title2", authorize?: true}
                   ]
                   |> Ash.bulk_create!(
                     Post,
                     :create_with_policy,
                     authorize?: true,
                     tenant: org.id,
                     return_stream?: true
                   )
                   |> Enum.to_list()
        end)

      assert message =~
               "Bulk action was called with :return_stream? set to true, but no other :return_*? options were set."

      message =
        capture_log(fn ->
          assert [] =
                   [
                     %{title: "title1", authorize?: true},
                     %{title: "title2", authorize?: true}
                   ]
                   |> Ash.bulk_create!(
                     Post,
                     :create_with_policy,
                     authorize?: true,
                     tenant: org.id,
                     return_stream?: true,
                     return_nothing?: true
                   )
                   |> Enum.to_list()
        end)

      assert message == ""
    end

    test "batch size is honored while streaming" do
      org =
        Org
        |> Ash.Changeset.for_create(:create, %{})
        |> Ash.create!()

      assert [_] =
               [
                 %{title: "title1", authorize?: true},
                 %{title: "title2", authorize?: true},
                 %{title: "title3", authorize?: true}
               ]
               |> Ash.bulk_create!(
                 Post,
                 :create_with_policy,
                 tenant: org.id,
                 authorize?: true,
                 batch_size: 2,
                 return_records?: true,
                 return_stream?: true
               )
               |> Enum.take(1)

      assert Ash.count!(Post, authorize?: false) == 2
    end

    test "by returning notifications, you get the notifications in the stream" do
      org =
        Org
        |> Ash.Changeset.for_create(:create, %{})
        |> Ash.create!()

      assert [{:notification, _}, {:notification, _}] =
               [%{title: "title1", authorize?: true}, %{title: "title2", authorize?: true}]
               |> Ash.bulk_create!(
                 Post,
                 :create_with_policy,
                 tenant: org.id,
                 authorize?: true,
                 return_stream?: true,
                 return_notifications?: true
               )
               |> Enum.to_list()
    end

    test "notifications are sent with notify?: true" do
      org =
        Org
        |> Ash.Changeset.for_create(:create, %{})
        |> Ash.create!()

      assert [{:ok, %{title: "title1"}}, {:ok, %{title: "title2"}}] =
               [%{title: "title1", authorize?: true}, %{title: "title2", authorize?: true}]
               |> Ash.bulk_create!(
                 Post,
                 :create_with_policy,
                 authorize?: true,
                 tenant: org.id,
                 notify?: true,
                 return_stream?: true,
                 return_records?: true
               )
               |> Enum.to_list()
               |> Enum.sort_by(fn
                 {:ok, v} ->
                   v.title

                 _ ->
                   nil
               end)

      assert_received {:notification, %{data: %{title: "title1"}}}
      assert_received {:notification, %{data: %{title: "title2"}}}
    end

    test "by returning records, you get the records in the stream" do
      org =
        Org
        |> Ash.Changeset.for_create(:create, %{})
        |> Ash.create!()

      assert [{:ok, %{title: "title1"}}, {:ok, %{title: "title2"}}] =
               [%{title: "title1", authorize?: true}, %{title: "title2", authorize?: true}]
               |> Ash.bulk_create!(
                 Post,
                 :create_with_policy,
                 authorize?: true,
                 tenant: org.id,
                 return_stream?: true,
                 return_records?: true
               )
               |> Enum.to_list()
               |> Enum.sort_by(fn
                 {:ok, v} ->
                   v.title

                 _ ->
                   nil
               end)
    end

    test "by returning notifications and records, you get them both in the stream" do
      org =
        Org
        |> Ash.Changeset.for_create(:create, %{})
        |> Ash.create!()

      assert [
               {:notification, _},
               {:notification, _},
               {:ok, %{title: "title1"}},
               {:ok, %{title: "title2"}}
             ] =
               [%{title: "title1", authorize?: true}, %{title: "title2", authorize?: true}]
               |> Ash.bulk_create!(
                 Post,
                 :create_with_policy,
                 authorize?: true,
                 tenant: org.id,
                 return_stream?: true,
                 return_notifications?: true,
                 return_records?: true
               )
               |> Enum.to_list()
               |> Enum.sort_by(fn
                 {:ok, v} ->
                   v.title

                 {:notification, _} ->
                   true

                 _ ->
                   nil
               end)
    end

    test "any errors are also returned in the stream" do
      org =
        Org
        |> Ash.Changeset.for_create(:create, %{})
        |> Ash.create!()

      assert [
               {:error, %Ash.Error.Forbidden{}},
               {:notification, _},
               {:ok, %{title: "title1"}}
             ] =
               [
                 %{title: "title1", authorize?: true},
                 %{title: "title2", authorize?: false}
               ]
               |> Ash.bulk_create!(
                 Post,
                 :create_with_policy,
                 authorize?: true,
                 tenant: org.id,
                 return_stream?: true,
                 return_notifications?: true,
                 return_records?: true,
                 return_errors?: true
               )
               |> Enum.to_list()
               |> Enum.sort_by(fn
                 {:ok, v} ->
                   v.title

                 {:notification, _} ->
                   true

                 {:error, _} ->
                   false

                 _ ->
                   nil
               end)
    end
  end

  describe "load" do
    test "allows loading has_many relationship" do
      org = Ash.create!(Org, %{})
      post1 = Ash.create!(Post, %{title: "Post 1"}, tenant: org.id, authorize?: false)
      post2 = Ash.create!(Post, %{title: "Post 2"}, tenant: org.id, authorize?: false)

      load_query =
        Post
        |> Ash.Query.sort(title: :asc)
        |> Ash.Query.select([:title])

      assert %Ash.BulkResult{records: [author]} =
               Ash.bulk_create!(
                 [%{name: "Author", post_ids: [post2.id, post1.id]}],
                 Author,
                 :create_with_posts,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false,
                 tenant: org.id,
                 load: [posts: load_query]
               )

      assert [%Post{title: "Post 1"}, %Post{title: "Post 2"}] = author.posts
    end

    test "allows loading paginated has_many relationship" do
      org = Ash.create!(Org, %{})
      post1 = Ash.create!(Post, %{title: "Post 1"}, tenant: org.id, authorize?: false)
      post2 = Ash.create!(Post, %{title: "Post 2"}, tenant: org.id, authorize?: false)

      offset_pagination_query =
        Post
        |> Ash.Query.sort(title: :asc)
        |> Ash.Query.select([:title])
        |> Ash.Query.page(count: true, limit: 1)

      assert %Ash.BulkResult{records: [author]} =
               Ash.bulk_create!(
                 [%{name: "Author 1", post_ids: [post2.id, post1.id]}],
                 Author,
                 :create_with_posts,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false,
                 tenant: org.id,
                 load: [posts: offset_pagination_query]
               )

      assert %Ash.Page.Keyset{
               results: [%Post{title: "Post 1", __metadata__: %{keyset: keyset}}],
               limit: 1,
               count: 2,
               more?: true
             } = author.posts

      keyset_pagination_query =
        Post
        |> Ash.Query.sort(title: :asc)
        |> Ash.Query.select([:title])
        |> Ash.Query.page(count: true, limit: 1, after: keyset)

      assert %Ash.BulkResult{records: [author]} =
               Ash.bulk_create!(
                 [%{name: "Author 2", post_ids: [post2.id, post1.id]}],
                 Author,
                 :create_with_posts,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false,
                 tenant: org.id,
                 load: [posts: keyset_pagination_query]
               )

      assert %Ash.Page.Keyset{
               results: [%Post{title: "Post 2"}],
               limit: 1,
               count: 2,
               more?: false,
               before: nil,
               after: ^keyset
             } = author.posts
    end

    test "allows loading many_to_many relationship" do
      org = Ash.create!(Org, %{})
      related_post1 = Ash.create!(Post, %{title: "Related 1"}, tenant: org.id, authorize?: false)
      related_post2 = Ash.create!(Post, %{title: "Related 2"}, tenant: org.id, authorize?: false)

      load_query =
        Post
        |> Ash.Query.sort(title: :asc)
        |> Ash.Query.select([:title])

      assert %Ash.BulkResult{records: [post]} =
               Ash.bulk_create!(
                 [%{title: "Title", related_post_ids: [related_post2.id, related_post1.id]}],
                 Post,
                 :create_with_related_posts,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false,
                 tenant: org.id,
                 load: [related_posts: load_query]
               )

      assert [%Post{title: "Related 1"}, %Post{title: "Related 2"}] = post.related_posts
    end

    test "allows loading paginated many_to_many relationship" do
      org = Ash.create!(Org, %{})
      related_post1 = Ash.create!(Post, %{title: "Related 1"}, tenant: org.id, authorize?: false)
      related_post2 = Ash.create!(Post, %{title: "Related 2"}, tenant: org.id, authorize?: false)

      offset_pagination_query =
        Post
        |> Ash.Query.sort(title: :asc)
        |> Ash.Query.select([:title])
        |> Ash.Query.page(count: true, limit: 1)

      assert %Ash.BulkResult{records: [post]} =
               Ash.bulk_create!(
                 [%{title: "Post 1", related_post_ids: [related_post2.id, related_post1.id]}],
                 Post,
                 :create_with_related_posts,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false,
                 tenant: org.id,
                 load: [related_posts: offset_pagination_query]
               )

      assert %Ash.Page.Keyset{
               results: [%Post{title: "Related 1", __metadata__: %{keyset: keyset}}],
               limit: 1,
               count: 2,
               more?: true
             } = post.related_posts

      keyset_pagination_query =
        Post
        |> Ash.Query.sort(title: :asc)
        |> Ash.Query.select([:title])
        |> Ash.Query.page(count: true, limit: 1, after: keyset)

      assert %Ash.BulkResult{records: [post]} =
               Ash.bulk_create!(
                 [%{title: "Post 2", related_post_ids: [related_post2.id, related_post1.id]}],
                 Post,
                 :create_with_related_posts,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false,
                 tenant: org.id,
                 load: [related_posts: keyset_pagination_query]
               )

      assert %Ash.Page.Keyset{
               results: [%Post{title: "Related 2"}],
               limit: 1,
               count: 2,
               more?: false,
               before: nil,
               after: ^keyset
             } = post.related_posts
    end

    test "allows loading paginated many_to_many relationship for multitenant resources" do
      tenant = Ash.create!(Tenant, %{})
      _ = Ash.create!(MultitenantTag, %{name: "foo"}, tenant: tenant)

      offset_pagination_query =
        MultitenantTag
        |> Ash.Query.sort(name: :asc)
        |> Ash.Query.select([:name])
        |> Ash.Query.page(count: true, limit: 1)

      assert %Ash.BulkResult{records: [tag]} =
               Ash.bulk_create!(
                 [%{name: "tag 1", related_tags: ["foo", "bar"]}],
                 MultitenantTag,
                 :create_with_related_tags,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false,
                 tenant: tenant,
                 load: [related_tags: offset_pagination_query]
               )

      assert %Ash.Page.Keyset{
               results: [%MultitenantTag{name: "bar", __metadata__: %{keyset: keyset}}],
               limit: 1,
               count: 2,
               more?: true
             } = tag.related_tags

      keyset_pagination_query =
        MultitenantTag
        |> Ash.Query.sort(name: :asc)
        |> Ash.Query.select([:name])
        |> Ash.Query.page(count: true, limit: 1, after: keyset)

      assert %Ash.BulkResult{records: [tag]} =
               Ash.bulk_create!(
                 [%{name: "tag 2", related_tags: ["foo", "bar"]}],
                 MultitenantTag,
                 :create_with_related_tags,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false,
                 tenant: tenant,
                 load: [related_tags: keyset_pagination_query]
               )

      assert %Ash.Page.Keyset{
               results: [%MultitenantTag{name: "foo"}],
               limit: 1,
               count: 2,
               more?: false,
               before: nil,
               after: ^keyset
             } = tag.related_tags
    end
  end

  describe "nested bulk operations" do
    setup do
      org =
        Org
        |> Ash.Changeset.for_create(:create, %{})
        |> Ash.create!()

      Ash.bulk_create!(
        [%{title: "setup1"}, %{title: "setup2"}, %{title: "setup3"}],
        Post,
        :create,
        return_stream?: true,
        return_records?: true,
        authorize?: false,
        tenant: org.id
      )
      |> Enum.map(fn {:ok, result} -> result end)

      {:ok, %{org: org}}
    end

    test "supports bulk_update in after_action callbacks", %{org: org} do
      assert %Ash.BulkResult{} =
               Ash.bulk_create!(
                 [%{title: "trigger_nested"}],
                 Post,
                 :create_with_nested_bulk_update,
                 notify?: true,
                 return_records?: false,
                 authorize?: false,
                 tenant: org.id
               )
    end

    test "supports bulk_create in after_action callbacks", %{org: org} do
      assert %Ash.BulkResult{} =
               Ash.bulk_create!(
                 [%{title: "trigger_nested"}],
                 Post,
                 :create_with_nested_bulk_create,
                 notify?: true,
                 return_records?: false,
                 authorize?: false,
                 tenant: org.id
               )
    end
  end

  test "shows an error if an atomic only validation is used in a create" do
    assert_raise Ash.Error.Framework,
                 ~r/Create actions cannot be made atomic/,
                 fn ->
                   [%{title: "title1"}, %{title: "title2"}]
                   |> Ash.bulk_create!(
                     Post,
                     :create_with_atomic_only_validation,
                     authorize?: true,
                     return_errors?: true
                   )
                 end
  end

  describe "notifications contain loaded data" do
    setup do
      org =
        Org
        |> Ash.Changeset.for_create(:create, %{})
        |> Ash.create!()

      author =
        Author
        |> Ash.Changeset.for_create(:create, %{name: "Test Author"})
        |> Ash.create!()

      {:ok, %{org: org, author: author}}
    end

    defp post_inputs(author, count \\ 5) do
      for i <- 1..count, do: %{title: "Post #{i}", author_id: author.id}
    end

    test "transaction: :batch with notify?: true", %{org: org, author: author} do
      log =
        capture_log(fn ->
          assert %Ash.BulkResult{} =
                   Ash.bulk_create!(
                     post_inputs(author),
                     Post,
                     :create,
                     batch_size: 2,
                     transaction: :batch,
                     notify?: true,
                     return_records?: true,
                     authorize?: false,
                     tenant: org.id,
                     load: [:author]
                   )

          for _ <- 1..5 do
            assert_received {:notification, notification}
            assert %Author{name: "Test Author"} = notification.data.author
          end
        end)

      refute log =~ "Could not find changeset for loaded record"
    end

    test "transaction: :batch with return_notifications?: true", %{org: org, author: author} do
      {result, log} =
        with_log(fn ->
          Ash.bulk_create!(
            post_inputs(author),
            Post,
            :create,
            batch_size: 2,
            transaction: :batch,
            return_notifications?: true,
            return_records?: true,
            authorize?: false,
            tenant: org.id,
            load: [:author]
          )
        end)

      assert length(result.notifications) == 5

      for notification <- result.notifications do
        assert %Author{name: "Test Author"} = notification.data.author
      end

      refute log =~ "Could not find changeset for loaded record"
    end

    test "return_records?: false with notify?: true still loads notification data", %{
      org: org,
      author: author
    } do
      log =
        capture_log(fn ->
          assert %Ash.BulkResult{records: nil} =
                   Ash.bulk_create!(
                     post_inputs(author),
                     Post,
                     :create,
                     batch_size: 2,
                     notify?: true,
                     return_records?: false,
                     authorize?: false,
                     tenant: org.id,
                     load: [:author]
                   )

          for _ <- 1..5 do
            assert_received {:notification, notification}
            assert %Author{name: "Test Author"} = notification.data.author
          end
        end)

      refute log =~ "Could not find changeset for loaded record"
    end

    test "return_records?: false with return_notifications?: true still loads notification data",
         %{org: org, author: author} do
      {result, log} =
        with_log(fn ->
          Ash.bulk_create!(
            post_inputs(author),
            Post,
            :create,
            batch_size: 2,
            return_notifications?: true,
            return_records?: false,
            authorize?: false,
            tenant: org.id,
            load: [:author]
          )
        end)

      assert result.records == nil
      assert length(result.notifications) == 5

      for notification <- result.notifications do
        assert %Author{name: "Test Author"} = notification.data.author
      end

      refute log =~ "Could not find changeset for loaded record"
    end

    test "partial success with after_action failure and notify?: true", %{
      org: org,
      author: author
    } do
      {result, log} =
        with_log(fn ->
          Ash.bulk_create(
            [
              %{title: "ok_1", author_id: author.id},
              %{title: "ok_2", author_id: author.id},
              %{title: "ok_3", author_id: author.id},
              %{title: "fail_4", author_id: author.id},
              %{title: "ok_5", author_id: author.id}
            ],
            Post,
            :create_with_conditional_after_action_error,
            batch_size: 2,
            notify?: true,
            return_errors?: true,
            authorize?: false,
            tenant: org.id,
            load: [:author]
          )
        end)

      assert result.status == :partial_success
      assert result.error_count == 1

      for _ <- 1..2 do
        assert_received {:notification, notification}
        assert %Author{name: "Test Author"} = notification.data.author
      end

      refute_received {:notification, _}
      refute log =~ "Could not find changeset for loaded record"
    end

    test "partial success with after_action failure and return_notifications?: true", %{
      org: org,
      author: author
    } do
      {result, log} =
        with_log(fn ->
          Ash.bulk_create(
            [
              %{title: "ok_1", author_id: author.id},
              %{title: "ok_2", author_id: author.id},
              %{title: "ok_3", author_id: author.id},
              %{title: "fail_4", author_id: author.id},
              %{title: "ok_5", author_id: author.id}
            ],
            Post,
            :create_with_conditional_after_action_error,
            batch_size: 2,
            return_notifications?: true,
            return_errors?: true,
            authorize?: false,
            tenant: org.id,
            load: [:author]
          )
        end)

      assert result.status == :partial_success
      assert result.error_count == 1

      assert length(result.notifications) == 2

      for notification <- result.notifications do
        assert %Author{name: "Test Author"} = notification.data.author
      end

      refute log =~ "Could not find changeset for loaded record"
    end
  end

  describe "changeset_id metadata cleanup" do
    setup do
      org =
        Org
        |> Ash.Changeset.for_create(:create, %{})
        |> Ash.create!()

      {:ok, %{org: org}}
    end

    test "bulk_changeset_id is removed from returned records", %{org: org} do
      result =
        Ash.bulk_create!(
          [%{title: "Clean 1"}, %{title: "Clean 2"}, %{title: "Clean 3"}],
          Post,
          :create,
          return_records?: true,
          return_notifications?: true,
          authorize?: false,
          tenant: org.id
        )

      assert result.status == :success
      assert length(result.records) == 3

      for record <- result.records do
        refute Map.has_key?(record.__metadata__, :bulk_changeset_id)
        assert Map.has_key?(record.__metadata__, :bulk_create_index)
      end
    end
  end

  describe "data layer that stamps only :bulk_action_ref" do
    # Mirrors AshPostgres: since #2411 a data layer identifies returned records with
    # `:bulk_action_ref`, and is not required to stamp the legacy `:bulk_create_index`.
    # Core re-stamps the index later, in `process_results`.
    defmodule RefOnlyDataLayer do
      use Spark.Dsl.Extension, sections: []

      @behaviour Ash.DataLayer

      @impl true
      def can?(_, :create), do: true
      def can?(_, :bulk_create), do: true
      def can?(_, :read), do: true
      def can?(_, _), do: false

      @impl true
      def resource_to_query(_resource, _domain), do: %{}

      @impl true
      def run_query(_query, _resource), do: {:ok, []}

      @impl true
      def create(_resource, changeset) do
        {:ok, struct(changeset.resource, changeset.attributes)}
      end

      @impl true
      def bulk_create(resource, changesets, _opts) do
        records =
          Enum.map(changesets, fn changeset ->
            resource
            |> struct(changeset.attributes)
            |> Ash.Resource.put_metadata(:bulk_action_ref, changeset.context.bulk_create.ref)
          end)

        {:ok, records}
      end
    end

    defmodule RefOnlyPost do
      use Ash.Resource, data_layer: RefOnlyDataLayer, domain: Ash.Test.Domain

      attributes do
        uuid_primary_key :id
        attribute :title, :string, allow_nil?: false, public?: true
      end

      actions do
        default_accept :*
        defaults [:create]

        create :create_only_when_valid do
          change AddAfterToTitle, only_when_valid?: true
        end

        create :create_where_title_is_keep do
          change AddAfterToTitle, where: [attribute_equals(:title, "keep")]
        end
      end
    end

    test "after_batch receives every record for an only_when_valid? change" do
      assert %Ash.BulkResult{records: [%{title: "title1_after"}, %{title: "title2_after"}]} =
               Ash.bulk_create!(
                 [%{title: "title1"}, %{title: "title2"}],
                 RefOnlyPost,
                 :create_only_when_valid,
                 return_records?: true,
                 sorted?: true,
                 authorize?: false
               )
    end

    test "after_batch receives exactly the records a where clause matches" do
      assert %Ash.BulkResult{records: [%{title: "keep_after"}, %{title: "skip"}]} =
               Ash.bulk_create!(
                 [%{title: "keep"}, %{title: "skip"}],
                 RefOnlyPost,
                 :create_where_title_is_keep,
                 return_records?: true,
                 sorted?: true,
                 authorize?: false
               )
    end
  end

  describe "data layer partial_success" do
    defmodule PartialSuccessDataLayer do
      use Spark.Dsl.Extension, sections: []

      @behaviour Ash.DataLayer

      @impl true
      def can?(_, :create), do: true
      def can?(_, :bulk_create), do: true
      def can?(_, :bulk_create_with_partial_success), do: true
      def can?(_, :read), do: true
      def can?(_, _), do: false

      @impl true
      def resource_to_query(_resource, _domain), do: %{}

      @impl true
      def run_query(_query, _resource), do: {:ok, []}

      @impl true
      def create(_resource, changeset) do
        record =
          struct(changeset.resource, %{
            id: Ash.UUID.generate(),
            title: changeset.attributes.title
          })

        {:ok, record}
      end

      @impl true
      def bulk_create(resource, changesets, _opts) do
        {succeeded, failed} =
          Enum.reduce(changesets, {[], []}, fn changeset, {succeeded_acc, failed_acc} ->
            if String.contains?(changeset.attributes.title, "fail") do
              error = "Partial failure"
              {succeeded_acc, [{error, changeset} | failed_acc]}
            else
              record =
                resource
                |> struct(changeset.attributes)
                |> Ash.Actions.Helpers.Bulk.put_metadata(changeset)

              {[record | succeeded_acc], failed_acc}
            end
          end)

        if failed == [] do
          {:ok, Enum.reverse(succeeded)}
        else
          {:partial_success, Enum.reverse(failed), Enum.reverse(succeeded)}
        end
      end
    end

    defmodule PartialSuccessPost do
      use Ash.Resource,
        data_layer: PartialSuccessDataLayer,
        domain: Ash.Test.Domain,
        notifiers: [Notifier]

      attributes do
        uuid_primary_key :id
        attribute :title, :string, allow_nil?: false, public?: true
      end

      actions do
        default_accept :*
        defaults [:create]
      end
    end

    test "data layer can return {:partial_success, errors, results}" do
      result =
        Ash.bulk_create(
          [
            %{title: "success_1"},
            %{title: "fail_1"},
            %{title: "success_2"},
            %{title: "fail_2"}
          ],
          PartialSuccessPost,
          :create,
          return_records?: true,
          return_errors?: true
        )

      assert result.status == :partial_success
      assert result.error_count == 2
      assert [%{title: "success_1"}, %{title: "success_2"}] = result.records
      assert [%{error: "Partial failure"}, %{error: "Partial failure"}] = result.errors

      titles = Enum.map(result.records, & &1.title) |> Enum.sort()
      assert titles == ["success_1", "success_2"]
    end

    test "data layer partial_success without return_records?" do
      result =
        Ash.bulk_create(
          [
            %{title: "success_1"},
            %{title: "fail_1"},
            %{title: "success_2"}
          ],
          PartialSuccessPost,
          :create,
          return_records?: false,
          return_errors?: true
        )

      assert result.status == :partial_success
      assert result.error_count == 1
      assert result.records == nil
      assert length(result.errors) == 1
    end

    test "data layer partial_success without return_errors?" do
      result =
        Ash.bulk_create(
          [
            %{title: "success_1"},
            %{title: "fail_1"},
            %{title: "success_2"}
          ],
          PartialSuccessPost,
          :create,
          return_records?: true,
          return_errors?: false
        )

      assert result.status == :partial_success
      assert result.error_count == 1
      assert length(result.records) == 2
      assert result.errors == nil
    end

    test "data layer partial_success mixes with validation errors" do
      result =
        Ash.bulk_create(
          [
            %{title: "success_1"},
            %{title: "fail_1"},
            %{title: "success_2"},
            %{title: ""}
          ],
          PartialSuccessPost,
          :create,
          return_records?: true,
          return_errors?: true
        )

      assert result.status == :partial_success
      assert result.error_count == 2
      assert Enum.find(result.errors, &match?(%Ash.Error.Unknown.UnknownError{}, &1))
      assert Enum.find(result.errors, &match?(%Ash.Error.Invalid{}, &1))
    end

    test "stop_on_error? stops at end of batch with partial success data layer" do
      # With batch_size: 2, we have 2 batches:
      # Batch 1: [success_1, fail_1] -> partial success, stop here
      # Batch 2: [success_2, success_3] -> should NOT be processed
      result =
        Ash.bulk_create(
          [
            %{title: "success_1"},
            %{title: "fail_1"},
            %{title: "success_2"},
            %{title: "success_3"}
          ],
          PartialSuccessPost,
          :create,
          return_records?: true,
          return_errors?: true,
          stop_on_error?: true,
          batch_size: 2
        )

      assert result.status == :partial_success
      assert result.error_count == 1
      # Only records from first batch should be returned
      assert [%{title: "success_1"}] = result.records
      assert length(result.errors) == 1
    end

    test "stop_on_error? with all successes in first batch continues to next batch" do
      # With batch_size: 2, we have 2 batches:
      # Batch 1: [success_1, success_2] -> success, continue
      # Batch 2: [fail_1, success_3] -> partial success, stop here
      result =
        Ash.bulk_create(
          [
            %{title: "success_1"},
            %{title: "success_2"},
            %{title: "fail_1"},
            %{title: "success_3"}
          ],
          PartialSuccessPost,
          :create,
          return_records?: true,
          return_errors?: true,
          stop_on_error?: true,
          batch_size: 2
        )

      assert result.status == :partial_success
      assert result.error_count == 1
      # Records from both batches up to the error should be returned
      titles = Enum.map(result.records, & &1.title) |> Enum.sort()
      assert titles == ["success_1", "success_2", "success_3"]
    end

    test "stop_on_error? with no errors processes all batches" do
      result =
        Ash.bulk_create(
          [
            %{title: "success_1"},
            %{title: "success_2"},
            %{title: "success_3"},
            %{title: "success_4"}
          ],
          PartialSuccessPost,
          :create,
          return_records?: true,
          return_errors?: true,
          stop_on_error?: true,
          batch_size: 2
        )

      assert result.status == :success
      assert result.error_count == 0
      assert length(result.records) == 4
    end

    test "with stop_on_error?: false processes all batches even with errors" do
      result =
        Ash.bulk_create(
          [
            %{title: "success_1"},
            %{title: "success_2"},
            %{title: "fail"},
            %{title: "success_3"},
            %{title: "fail"},
            %{title: "success_4"}
          ],
          PartialSuccessPost,
          :create,
          return_records?: true,
          return_errors?: true,
          stop_on_error?: false,
          batch_size: 2
        )

      assert result.status == :partial_success
      assert result.error_count == 2
      assert length(result.records) == 4
    end

    test "stop_on_error? with return_notifications?: true returns notifications" do
      result =
        Ash.bulk_create(
          [
            %{title: "success_1"},
            %{title: "fail_1"},
            %{title: "success_2"},
            %{title: "success_3"}
          ],
          PartialSuccessPost,
          :create,
          return_records?: true,
          return_errors?: true,
          return_notifications?: true,
          stop_on_error?: true,
          batch_size: 2
        )

      assert result.status == :partial_success
      assert [%{title: "success_1"}] = result.records
      refute_received {:notification, _}
      assert length(result.notifications) == 1
    end

    test "stop_on_error? with notify?: true sends notifications" do
      result =
        Ash.bulk_create(
          [
            %{title: "success_1"},
            %{title: "fail_1"},
            %{title: "success_2"},
            %{title: "success_3"}
          ],
          PartialSuccessPost,
          :create,
          return_records?: true,
          return_errors?: true,
          notify?: true,
          stop_on_error?: true,
          batch_size: 2
        )

      assert result.status == :partial_success
      assert [%{title: "success_1"}] = result.records
      assert_received {:notification, _}
      assert result.notifications == nil
    end
  end

  describe "bulk_create global validation ordering" do
    test "succeeds when global change sets status that passes both validations" do
      assert %Ash.BulkResult{status: :success, records: [%{status: "good"}]} =
               Ash.bulk_create(
                 [%{title: "good"}],
                 PostWithBulkValidationOrdering,
                 :create,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false
               )
    end

    test "regular global validation rejects with correct error" do
      assert %Ash.BulkResult{status: :error, errors: [error]} =
               Ash.bulk_create(
                 [%{title: "bad"}],
                 PostWithBulkValidationOrdering,
                 :create,
                 return_errors?: true,
                 authorize?: false
               )

      assert %Ash.Error.Invalid{
               errors: [
                 %Ash.Error.Changes.InvalidAttribute{
                   field: :status,
                   message: "status cannot be bad"
                 }
               ]
             } = error
    end

    test "before_action? global validation rejects with correct error" do
      assert %Ash.BulkResult{status: :error, errors: [error]} =
               Ash.bulk_create(
                 [%{title: "ugly"}],
                 PostWithBulkValidationOrdering,
                 :create,
                 return_errors?: true,
                 authorize?: false
               )

      assert %Ash.Error.Invalid{
               errors: [
                 %Ash.Error.Changes.InvalidAttribute{
                   field: :status,
                   message: "status cannot be ugly"
                 }
               ]
             } = error
    end

    test "keyword errors on arguments become InvalidArgument, matching Ash.create" do
      assert %Ash.BulkResult{status: :error, errors: [bulk_error]} =
               Ash.bulk_create(
                 [%{title: "good", code: "bad"}],
                 PostWithBulkValidationOrdering,
                 :with_code_argument,
                 return_errors?: true,
                 authorize?: false
               )

      assert {:error, single_error} =
               PostWithBulkValidationOrdering
               |> Ash.Changeset.for_create(:with_code_argument, %{title: "good", code: "bad"},
                 authorize?: false
               )
               |> Ash.create()

      for error <- [bulk_error, single_error] do
        assert %Ash.Error.Invalid{
                 errors: [
                   %Ash.Error.Changes.InvalidArgument{field: :code, message: "code cannot be bad"}
                 ]
               } = error
      end
    end

    test "validation message overrides keyword errors, matching Ash.create" do
      assert %Ash.BulkResult{status: :error, errors: [bulk_error]} =
               Ash.bulk_create(
                 [%{title: "good", code: "bad"}],
                 PostWithBulkValidationOrdering,
                 :with_code_argument_message,
                 return_errors?: true,
                 authorize?: false
               )

      assert {:error, single_error} =
               PostWithBulkValidationOrdering
               |> Ash.Changeset.for_create(
                 :with_code_argument_message,
                 %{title: "good", code: "bad"},
                 authorize?: false
               )
               |> Ash.create()

      for error <- [bulk_error, single_error] do
        assert %Ash.Error.Invalid{
                 errors: [
                   %Ash.Error.Changes.InvalidArgument{field: :code, message: "code is overridden"}
                 ]
               } = error
      end
    end

    test "deferred action validation sees before_transaction changes" do
      assert %Ash.BulkResult{status: :success, records: [%{status: "admitted"}]} =
               Ash.bulk_create(
                 [%{title: "good"}],
                 PostWithBulkValidationOrdering,
                 :with_deferred_validation,
                 actor: %{allowed?: true},
                 authorize?: true,
                 return_records?: true,
                 return_errors?: true
               )
    end

    test "deferred global validation sees before_action changes" do
      assert %Ash.BulkResult{status: :error, errors: [error]} =
               Ash.bulk_create(
                 [%{title: "good"}],
                 PostWithBulkValidationOrdering,
                 :with_deferred_global_validation,
                 actor: %{allowed?: true},
                 authorize?: true,
                 return_errors?: true
               )

      assert Exception.message(error) =~ "status cannot be ugly"
    end

    test "policy denial precedes deferred validation errors" do
      assert %Ash.BulkResult{status: :error, errors: [%Ash.Error.Forbidden{}]} =
               Ash.bulk_create(
                 [%{title: "good"}],
                 PostWithBulkValidationOrdering,
                 :with_deferred_validation,
                 actor: %{allowed?: false},
                 authorize?: true,
                 return_errors?: true
               )
    end

    test "before_transaction rejection precedes deferred validation errors" do
      assert %Ash.BulkResult{status: :error, errors: [error]} =
               Ash.bulk_create(
                 [%{title: "good", refuse?: true}],
                 PostWithBulkValidationOrdering,
                 :with_deferred_validation,
                 actor: %{allowed?: true},
                 authorize?: true,
                 return_errors?: true
               )

      assert Exception.message(error) =~ "transaction guard rejected"
      refute Exception.message(error) =~ "must equal"
    end
  end

  describe "atomic_set in bulk_create" do
    test "atomic_set changes are applied to each record" do
      org = Ash.create!(Org, %{})

      assert %Ash.BulkResult{status: :success, records: records} =
               Ash.bulk_create!(
                 [
                   %{title: "post1", title_suffix: "alpha"},
                   %{title: "post2", title_suffix: "beta"}
                 ],
                 Post,
                 :create_with_atomic_set,
                 return_records?: true,
                 authorize?: false,
                 tenant: org.id
               )

      [record1, record2] = Enum.sort_by(records, & &1.title)
      assert record1.title2 == "alpha_computed"
      assert record2.title2 == "beta_computed"
    end

    test "atomic_set changes work with single record" do
      org = Ash.create!(Org, %{})

      assert %Ash.BulkResult{status: :success, records: [record]} =
               Ash.bulk_create!(
                 [%{title: "solo", title_suffix: "gamma"}],
                 Post,
                 :create_with_atomic_set,
                 return_records?: true,
                 authorize?: false,
                 tenant: org.id
               )

      assert record.title2 == "gamma_computed"
    end

    test "atomic-only change module (no change/3) works in bulk_create" do
      org = Ash.create!(Org, %{})

      assert %Ash.BulkResult{status: :success, records: records} =
               Ash.bulk_create!(
                 [
                   %{title: "post1", suffix: "foo"},
                   %{title: "post2", suffix: "bar"}
                 ],
                 Post,
                 :create_with_atomic_only_change,
                 return_records?: true,
                 authorize?: false,
                 tenant: org.id
               )

      [record1, record2] = Enum.sort_by(records, & &1.title)
      assert record1.title2 == "foo_atomic_only"
      assert record2.title2 == "bar_atomic_only"
    end

    test "not_atomic change adds error to changeset in bulk_create" do
      org = Ash.create!(Org, %{})

      assert %Ash.BulkResult{status: :error, errors: [_ | _]} =
               Ash.bulk_create(
                 [%{title: "post1"}],
                 Post,
                 :create_with_not_atomic_change,
                 return_errors?: true,
                 authorize?: false,
                 tenant: org.id
               )
    end
  end

  test "expand_upsert_fields excludes both identity keys and attribute multitenancy key for :replace_all" do
    keys = Ash.Actions.Helpers.upsert_keys(Post, :unique_title)
    assert :title in keys
    assert :org_id in keys

    expanded = Ash.Changeset.expand_upsert_fields(:replace_all, Post, keys)
    refute :title in expanded
    refute :org_id in expanded
    assert :title2 in expanded
  end
end
