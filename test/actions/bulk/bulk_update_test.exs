# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Actions.BulkUpdateTest do
  @moduledoc false
  use ExUnit.Case, async: false

  import ExUnit.CaptureLog

  require Ash.Query
  import Ash.Expr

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

    @impl true
    def change(changeset, _, _) do
      changeset
    end

    @impl true
    def batch_change(changesets, _opts, _context) do
      changesets
    end

    @impl true
    def after_batch(results, _, _) do
      Stream.map(results, fn {_changeset, result} ->
        {:ok, %{result | title: result.title <> "_after"}}
      end)
    end
  end

  defmodule AddBeforeToTitle do
    use Ash.Resource.Change

    @impl true
    def batch_change(changesets, _opts, _context) do
      changesets
    end

    @impl true
    def before_batch(changesets, _, _) do
      Stream.map(changesets, fn changeset ->
        title = Ash.Changeset.get_attribute(changeset, :title)
        Ash.Changeset.force_change_attribute(changeset, :title, "before_" <> title)
      end)
    end
  end

  defmodule RecordBatchSizes do
    use Ash.Resource.Change

    @impl true
    def batch_change(changesets, _, _) do
      batch_size = length(changesets)

      Stream.map(changesets, fn changeset ->
        Ash.Changeset.force_change_attribute(changeset, :change_batch_size, batch_size)
      end)
    end

    @impl true
    def before_batch(changesets, _, _) do
      batch_size = length(changesets)

      Stream.map(changesets, fn changeset ->
        Ash.Changeset.force_change_attribute(changeset, :before_batch_size, batch_size)
      end)
    end

    @impl true
    def after_batch(results, _, _) do
      batch_size = length(results)

      Stream.map(results, fn {_, result} ->
        {:ok, %{result | after_batch_size: batch_size}}
      end)
    end
  end

  defmodule AtomicallyRequireActor do
    use Ash.Resource.Change

    def change(changeset, _, context) do
      if context.actor do
        changeset
      else
        Ash.Changeset.add_error(changeset, "actor is required")
      end
    end

    def atomic(changeset, _, context) do
      if context.actor do
        {:atomic, changeset, %{}}
      else
        {:atomic, Ash.Changeset.add_error(changeset, "actor is required"), %{}}
      end
    end
  end

  defmodule ManualUpdate do
    use Ash.Resource.ManualUpdate

    def update(changeset, _opts, _context) do
      {:ok, changeset.data}
    end
  end

  defmodule Address do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: :embedded

    attributes do
      attribute :line1, :string, allow_nil?: false, public?: true
      attribute :line2, :string, allow_nil?: true, public?: true
      attribute :city, :string, allow_nil?: false, public?: true
      attribute :state, :string, allow_nil?: false, public?: true
      attribute :zip_code, :string, allow_nil?: false, public?: true
      attribute :country, :string, allow_nil?: false, public?: true
    end
  end

  defmodule Contact do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: :embedded

    # actions do
    #   defaults [:read, :create, :update, :destroy]
    # end

    attributes do
      attribute :email, :string, allow_nil?: false, public?: true
      attribute :address, Address, allow_nil?: false, public?: true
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
    end

    attributes do
      uuid_primary_key :id

      attribute :name, :string do
        public? true
      end

      attribute :contact, Contact do
        public? true
      end
    end

    relationships do
      has_many :posts, Ash.Test.Actions.BulkUpdateTest.Post,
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
      belongs_to :source_post, Ash.Test.Actions.BulkUpdateTest.Post,
        primary_key?: true,
        allow_nil?: false,
        public?: true

      belongs_to :destination_post, Ash.Test.Actions.BulkUpdateTest.Post,
        primary_key?: true,
        allow_nil?: false,
        public?: true
    end
  end

  defmodule TitleIsLocked do
    @moduledoc false
    use Ash.Policy.SimpleCheck

    def describe(_opts), do: "the title is locked"
    def requires_original_data?(_authorizer, _opts), do: true

    def match?(_actor, %{changeset: %Ash.Changeset{data: post}}, _opts),
      do: post.title == "locked"

    def match?(_actor, _context, _opts), do: false
  end

  defmodule AtomicOnlyValidation do
    use Ash.Resource.Validation

    @impl true
    def atomic(_, _, _) do
      :ok
    end
  end

  defmodule AtomicOnlyNotEqual do
    use Ash.Resource.Validation

    @impl true
    def init(opts) do
      if is_atom(opts[:attribute]), do: {:ok, opts}, else: {:error, "attribute must be an atom"}
    end

    @impl true
    def atomic(_changeset, opts, _context) do
      {:atomic, [opts[:attribute]], expr(^atomic_ref(opts[:attribute]) == ^opts[:value]),
       expr(
         error(^Ash.Error.Changes.InvalidAttribute, %{
           field: ^opts[:attribute],
           value: ^atomic_ref(opts[:attribute]),
           message: "is not allowed",
           vars: %{}
         })
       )}
    end
  end

  defmodule BatchSetTitle2 do
    use Ash.Resource.Change

    @impl true
    def change(changeset, opts, _) do
      Ash.Changeset.force_change_attribute(changeset, :title2, opts[:value])
    end

    @impl true
    def batch_change(changesets, opts, context) do
      send(self(), {:batch_change, length(changesets)})
      Enum.map(changesets, &change(&1, opts, context))
    end
  end

  defmodule NeverAtomicValidation do
    use Ash.Resource.Validation

    @impl true
    def atomic(_, _, _), do: {:not_atomic, "some reason"}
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
      data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      default_accept :*
      defaults [:read, create: :*]

      update :update do
        primary? true
        accept [:title]
        require_atomic? false
      end

      update :update_with_code_argument do
        accept [:title]
        argument :code, :string
        require_atomic? false
        validate ValidateCodeArgument
      end
    end

    changes do
      change CopyTitleToStatusChange, on: [:update]
    end

    validations do
      validate ValidateStatusPresenceAndNotBad, on: [:update]
      validate ValidateStatusNotUgly, on: [:update], before_action?: true
    end

    attributes do
      uuid_primary_key :id
      attribute :title, :string, allow_nil?: false, public?: true
      attribute :status, :string, public?: true
    end
  end

  defmodule Post do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets,
      notifiers: [Notifier],
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private? true
    end

    validations do
      validate AtomicOnlyValidation,
        on: [:update]
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, create: :*, update: :*]

      update :update_requiring_atomic do
        require_atomic? false
        minimum_bulk_strategy(:atomic)

        change after_action(fn _changeset, result, _context ->
                 {:ok, result}
               end)
      end

      update :update_requiring_atomic_batches do
        require_atomic? false
        minimum_bulk_strategy(:atomic_batches)

        change after_action(fn _changeset, result, _context ->
                 {:ok, result}
               end)
      end

      update :update_requiring_stream do
        require_atomic? false
        minimum_bulk_strategy(:stream)

        change after_action(fn _changeset, result, _context ->
                 {:ok, result}
               end)
      end

      read :query_with_after_action do
        pagination keyset?: true

        prepare fn query, _ ->
          Ash.Query.after_action(query, fn _query, records ->
            {:ok, records}
          end)
        end
      end

      update :update_manual do
        manual ManualUpdate
      end

      update :update_unless_locked

      update :update_with_change do
        require_atomic? false

        change fn changeset, _ ->
          title = Ash.Changeset.get_attribute(changeset, :title)
          Ash.Changeset.force_change_attribute(changeset, :title, title <> "_stuff")
        end
      end

      update :update_with_atomic_only_validation do
        validate {AtomicOnlyNotEqual, attribute: :title2, value: "forbidden"}
      end

      update :update_with_atomic_only_condition do
        validate attribute_equals(:title, "title1"),
          where: [{AtomicOnlyNotEqual, attribute: :title2, value: "skipped"}]
      end

      update :update_with_templated_validation do
        argument :left, :string
        argument :right, :string

        validate argument_equals(:left, arg(:right))
      end

      update :update_with_templated_condition do
        argument :left, :string
        argument :right, :string

        validate attribute_equals(:title, "never"),
          where: [argument_equals(:left, arg(:right))]
      end

      update :update_with_context_templated_batch_change do
        require_atomic? false
        change {BatchSetTitle2, value: context(:new_title2)}
      end

      update :update_with_never_atomic_validation do
        validate NeverAtomicValidation
      end

      update :update_with_argument do
        require_atomic? false

        argument :a_title, :string do
          allow_nil? false
        end

        change set_attribute(:title2, arg(:a_title))
      end

      update :update_with_context do
        require_atomic? false

        change fn changeset, _ ->
          send(self(), {:changeset_context, changeset.context})
          changeset
        end
      end

      update :update_with_before_transaction do
        require_atomic? false

        change before_transaction(fn changeset, _context ->
                 title = Ash.Changeset.get_attribute(changeset, :title)

                 Ash.Changeset.force_change_attribute(
                   changeset,
                   :title,
                   "before_transaction_" <> title
                 )
               end)
      end

      update :update_with_after_action do
        require_atomic? false

        change after_action(fn _changeset, result, _context ->
                 {:ok, %{result | title: result.title <> "_stuff"}}
               end)
      end

      update :update_with_after_batch do
        require_atomic? false
        change AddAfterToTitle
        change AddBeforeToTitle
      end

      update :update_with_batch_sizes do
        require_atomic? false
        change RecordBatchSizes
      end

      update :update_with_after_transaction do
        require_atomic? false

        change after_transaction(fn
                 _changeset, {:ok, result}, _context ->
                   {:ok, %{result | title: result.title <> "_stuff"}}

                 _changeset, {:error, error}, _context ->
                   send(self(), {:error, error})
                   {:error, error}
               end)
      end

      update :update_with_policy do
        require_atomic? false
        argument :authorize?, :boolean, allow_nil?: false

        change set_context(%{authorize?: arg(:authorize?)})
        change AtomicallyRequireActor
      end

      update :update_with_policy_user_sets_context do
        require_atomic? false

        change AtomicallyRequireActor
      end

      update :update_with_policy_without_requiring_actor do
        argument :authorize?, :boolean, allow_nil?: false

        change set_context(%{authorize?: arg(:authorize?)})
      end

      update :update_with_match do
        validate match(:title4, "^[a-z]+$"), message: "Title must be lowercase"
      end

      update :update_with_filter do
        change filter(expr(title == "foo"))
      end

      update :update_fails_on_title2 do
        require_atomic? false

        change fn changeset, _context ->
          if changeset.data.title == "title2" do
            Ash.Changeset.add_error(changeset, "title2 is not allowed")
          else
            changeset
          end
        end
      end

      update :update_with_conditional_after_action_error do
        change ConditionalAfterActionErrorWithAfterTransaction
      end

      read :forbidden_read

      read :read_unhidden

      update :update_as_actor

      update :set_forbidden_parent do
        require_atomic? false
        argument :parent_id, :uuid, allow_nil?: false
        change manage_relationship(:parent_id, :forbidden_parent, type: :append)
      end

      update :remove_related_posts do
        require_atomic? false

        argument :related_posts, {:array, :uuid} do
          allow_nil? false
        end

        change manage_relationship(:related_posts, type: :remove)
      end

      update :update_with_ignored_relationship do
        argument :related_posts, {:array, :uuid}

        change manage_relationship(:related_posts, type: :append, ignore?: true)
      end
    end

    identities do
      identity :unique_title, :title do
        pre_check_with Ash.Test.Actions.BulkUpdateTest.Domain
      end
    end

    calculations do
      calculate :hidden_calc, :string, expr("something") do
        public?(true)
      end

      # Reports the context its query ran with, so tests can check what a reload sees.
      calculate :reload_context, :term, fn records, %{source_context: context} ->
        Enum.map(records, fn _ -> context end)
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

    code_interface do
      define :update_with_policy_without_requiring_actor
    end

    policies do
      policy action(:forbidden_read) do
        access_type :strict
        forbid_if always()
      end

      policy action(:update_with_policy) do
        authorize_if context_equals(:authorize?, true)
      end

      policy action(:update_unless_locked) do
        forbid_if TitleIsLocked
        authorize_if always()
      end

      policy action(:read_unhidden) do
        authorize_if expr(title != "hidden")
      end

      policy action(:update_as_actor) do
        authorize_if actor_present()
      end

      policy action(:update_with_policy_without_requiring_actor) do
        authorize_if context_equals(:authorize?, true)
      end

      policy action(:update_with_policy_user_sets_context) do
        authorize_if context_equals(:authorize?, true)
      end

      policy always() do
        authorize_if always()
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :title, :string, allow_nil?: false, public?: true
      attribute :title2, :string, public?: true
      attribute :title3, :string, public?: true
      attribute :title4, :string, public?: true
      attribute :hidden_attribute, :string, public?: true

      attribute :score, :integer, public?: true, constraints: [min: 0]

      attribute :before_batch_size, :integer
      attribute :after_batch_size, :integer
      attribute :change_batch_size, :integer

      timestamps()
    end

    relationships do
      belongs_to :author, Author, public?: true

      belongs_to :forbidden_parent, __MODULE__, read_action: :forbidden_read

      many_to_many :related_posts, __MODULE__,
        through: PostLink,
        source_attribute_on_join_resource: :source_post_id,
        destination_attribute_on_join_resource: :destination_post_id,
        public?: true
    end
  end

  defmodule MnesiaComment do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Mnesia,
      notifiers: [Notifier]

    attributes do
      uuid_primary_key :id
      attribute :body, :string, public?: true
    end

    relationships do
      belongs_to :post, Ash.Test.Actions.BulkUpdateTest.MnesiaPost, public?: true
    end

    actions do
      defaults [:read, create: [:body, :post_id]]
    end
  end

  # Atomic
  test "does not fall back when the action requires atomic bulk updates" do
    post = Ash.create!(Post, %{title: "title1"}, authorize?: false)

    assert_raise Ash.Error.Invalid, fn ->
      Ash.bulk_update!(
        [post],
        :update_requiring_atomic,
        %{title2: "updated"},
        strategy: [:atomic, :atomic_batches, :stream]
      )
    end
  end

  # Atomic Batches
  test "does not fall back when the action requires atomic batches" do
    post = Ash.create!(Post, %{title: "title1"}, authorize?: false)

    assert_raise Ash.Error.Invalid, fn ->
      Ash.bulk_update!(
        [post],
        :update_requiring_atomic_batches,
        %{title2: "updated"},
        strategy: [:atomic, :atomic_batches, :stream]
      )
    end
  end

  # Stream
  test "allows falling back to stream when minimum_bulk_strategy is :stream" do
    post = Ash.create!(Post, %{title: "title1"}, authorize?: false)

    assert %Ash.BulkResult{status: :success, records: [updated]} =
             Ash.bulk_update!(
               [post],
               :update_requiring_stream,
               %{title2: "updated"},
               strategy: [:atomic, :atomic_batches, :stream],
               return_records?: true
             )

    assert updated.title2 == "updated"
  end

  # Blocks caller from passing a weaker strategy
  test "raises when caller requests :stream on an action requiring :atomic" do
    Ash.create!(Post, %{title: "title1"}, authorize?: false)

    assert_raise Ash.Error.Invalid, fn ->
      Ash.bulk_update!(
        Post,
        :update_requiring_atomic,
        %{title2: "updated"},
        strategy: [:stream]
      )
    end
  end

  defmodule MnesiaPost do
    @doc false

    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Mnesia, notifiers: [Notifier]

    mnesia do
      table :mnesia_post_updates
    end

    attributes do
      uuid_primary_key :id
      attribute :title, :string, allow_nil?: false, public?: true
      attribute :title2, :string, public?: true

      timestamps()
    end

    relationships do
      has_many :comments, MnesiaComment, destination_attribute: :post_id, public?: true
    end

    code_interface do
      define :add_comments, args: [:comments]
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, :create, :update]

      update :add_comments do
        require_atomic? false
        touches_resources [MnesiaComment]
        argument :comments, {:array, :map}, allow_nil?: false
        change manage_relationship(:comments, :comments, type: :create)

        change after_action(fn _changeset, record, _context ->
                 if record.title == "fail", do: {:error, "boom"}, else: {:ok, record}
               end)
      end

      update :error_in_before_action_on_title2 do
        atomic_upgrade? false

        change before_action(fn changeset, context ->
                 if changeset.data.title == "title2" do
                   Ash.Changeset.add_error(changeset, "not good")
                 else
                   changeset
                 end
               end)
      end

      update :update_with_after_action do
        atomic_upgrade? false

        change after_action(fn changeset, result, context ->
                 result
                 |> Ash.Changeset.for_update(:other_update, %{}, Ash.Context.to_opts(context))
                 |> Ash.update()
               end)
      end

      update :other_update

      update :update_with_nested_bulk_update do
        atomic_upgrade? false

        change after_action(fn changeset, result, context ->
                 other_posts = MnesiaPost |> Ash.read!()

                 other_posts
                 |> Enum.reject(fn post -> post.id == result.id end)
                 |> Ash.bulk_update!(:update, %{title2: "nested_update"},
                   notify?: true,
                   strategy: :stream,
                   return_records?: false
                 )

                 {:ok, result}
               end)
      end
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

      belongs_to :source_tag, Ash.Test.Actions.BulkUpdateTest.MultitenantTag,
        primary_key?: true,
        allow_nil?: false,
        public?: true

      belongs_to :destination_tag, Ash.Test.Actions.BulkUpdateTest.MultitenantTag,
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

      update :add_related_tags do
        require_atomic? false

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

  setup do
    on_exit(fn ->
      capture_log(fn ->
        :mnesia.stop()
        :mnesia.delete_schema([node()])
      end)
    end)

    capture_log(fn ->
      Ash.DataLayer.Mnesia.start(Domain, [MnesiaPost, MnesiaComment])
    end)

    :ok
  end

  test "returns updated records" do
    assert %Ash.BulkResult{
             records: [%{title2: "updated value"}, %{title2: "updated value"}] = records
           } =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
               return_stream?: true,
               return_records?: true,
               authorize?: false
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_update!(:update, %{title2: "updated value"},
               resource: Post,
               strategy: :atomic_batches,
               return_records?: true,
               return_errors?: true,
               authorize?: false
             )

    Enum.each(records, fn record ->
      refute Map.has_key?(record.__metadata__, :bulk_action_ref)
    end)
  end

  test "update_many keeps the timeout when it falls back to atomic bulk updates" do
    post = Ash.create!(Post, %{title: "post"}, authorize?: false)

    assert %Ash.BulkResult{status: :success, notifications: [%{changeset: %{timeout: 500}}]} =
             Ash.update_many!([{post, %{title2: "updated"}}], Post, :update,
               strategy: :atomic_batches,
               timeout: 500,
               authorize?: false,
               return_notifications?: true
             )
  end

  test "atomic updates that return records leave nothing in the process dictionary" do
    Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create, authorize?: false)

    for strategy <- [:atomic, :atomic_batches] do
      assert %Ash.BulkResult{status: :success, records: [_, _]} =
               Ash.bulk_update!(Post, :update, %{title2: "updated value"},
                 strategy: strategy,
                 return_records?: true,
                 authorize?: false
               )

      assert leftover_bulk_keys() == []
    end
  end

  defp leftover_bulk_keys do
    Enum.filter(
      Process.get_keys(),
      &match?({key, _} when key in [:any_success?, :bulk_notifications], &1)
    )
  end

  test "the `filter` option skips records that no longer match it with the stream strategy" do
    [unchanged, changed] =
      Ash.bulk_create!([%{title: "title"}, %{title: "title"}], Post, :create,
        return_records?: true,
        authorize?: false
      ).records

    Ash.update!(changed, %{title: "changed"}, authorize?: false)

    assert %Ash.BulkResult{records: [%{id: id}]} =
             Ash.bulk_update!([unchanged, changed], :update, %{title2: "updated value"},
               resource: Post,
               strategy: :stream,
               filter: [title: "title"],
               return_records?: true,
               return_errors?: true,
               authorize?: false
             )

    assert id == unchanged.id
    assert Ash.get!(Post, changed.id, authorize?: false).title2 == nil
  end

  test "sends notifications" do
    assert %Ash.BulkResult{records: [%{title2: "updated value"}, %{title2: "updated value"}]} =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
               return_stream?: true,
               return_records?: true,
               authorize?: false
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_update!(:update, %{title2: "updated value"},
               resource: Post,
               strategy: :atomic_batches,
               return_records?: true,
               notify?: true,
               return_errors?: true,
               authorize?: false
             )

    assert_received {:notification, %{data: %{title: "title1"}}}
    assert_received {:notification, %{data: %{title: "title2"}}}
  end

  test "sends notifications with stream strategy in transactions" do
    assert %Ash.BulkResult{records: [%{title2: "updated value"}, %{title2: "updated value"}]} =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], MnesiaPost, :create,
               return_stream?: true,
               return_records?: true,
               authorize?: false
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_update!(:update, %{title2: "updated value"},
               resource: MnesiaPost,
               strategy: :stream,
               allow_stream_with: :full_read,
               return_records?: true,
               notify?: true,
               return_errors?: true,
               authorize?: false
             )

    assert_received {:notification,
                     %{
                       data: %{title: "title1"},
                       changeset: %{attributes: %{title2: "updated value"}}
                     }}

    assert_received {:notification,
                     %{
                       data: %{title: "title2"},
                       changeset: %{attributes: %{title2: "updated value"}}
                     }}
  end

  test "sends only the correct amount notifications with stream strategy in transactions, when run in a before action hook" do
    MnesiaPost
    |> Ash.Changeset.for_create(:create, %{title: "title_pre"})
    |> Ash.Changeset.before_action(fn changeset ->
      Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], MnesiaPost, :create,
        return_stream?: true,
        return_records?: true,
        authorize?: false
      )
      |> Stream.map(fn {:ok, result} ->
        result
      end)
      |> Ash.bulk_update!(:update, %{title2: "updated value"},
        resource: MnesiaPost,
        strategy: :stream,
        allow_stream_with: :full_read,
        return_records?: true,
        notify?: true,
        return_errors?: true,
        authorize?: false
      )

      changeset
    end)
    |> Ash.create!()

    assert_received {:notification, %{changeset: %{action: %{type: :create}}}}

    assert_received {:notification,
                     %{
                       data: %{title: "title1"},
                       changeset: %{attributes: %{title2: "updated value"}}
                     }}

    assert_received {:notification,
                     %{
                       data: %{title: "title2"},
                       changeset: %{attributes: %{title2: "updated value"}}
                     }}

    refute_received {:notification, _}
  end

  test "rolls back on errors in a `before_action` hook" do
    Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], MnesiaPost, :create,
      return_stream?: true,
      return_records?: true,
      authorize?: false
    )
    |> Stream.map(fn {:ok, result} ->
      result
    end)
    |> Ash.bulk_update(:error_in_before_action_on_title2, %{title2: "updated value"},
      resource: MnesiaPost,
      strategy: :stream,
      allow_stream_with: :full_read,
      return_records?: true,
      notify?: true,
      return_errors?: true,
      authorize?: false
    )

    # the first mutation didn't happen
    assert MnesiaPost |> Ash.read!() |> Enum.map(& &1.title) |> Enum.sort() == [
             "title1",
             "title2"
           ]
  end

  test "sends notifications with after action hooks in stream strategy in transactions" do
    assert %Ash.BulkResult{records: [%{title2: "updated value"}, %{title2: "updated value"}]} =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], MnesiaPost, :create,
               return_stream?: true,
               return_records?: true,
               authorize?: false
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_update!(:update_with_after_action, %{title2: "updated value"},
               resource: MnesiaPost,
               strategy: :stream,
               allow_stream_with: :full_read,
               return_records?: true,
               notify?: true,
               return_errors?: true,
               authorize?: false
             )

    assert_received {:notification,
                     %{
                       data: %{title: "title1"},
                       changeset: %{attributes: %{title2: "updated value"}}
                     }}

    assert_received {:notification,
                     %{
                       data: %{title: "title2"},
                       changeset: %{attributes: %{title2: "updated value"}}
                     }}

    assert_received {:notification, %{changeset: %{action: %{name: :other_update}}}}
  end

  test "sends notifications with after action hooks with regular updates" do
    Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], MnesiaPost, :create,
      return_stream?: true,
      return_records?: true,
      authorize?: false
    )
    |> Enum.each(fn {:ok, result} ->
      result
      |> Ash.Changeset.for_update(:update_with_after_action, %{title2: "updated value"})
      |> Ash.update!()
    end)

    assert_received {:notification,
                     %{
                       data: %{title: "title1"},
                       changeset: %{attributes: %{title2: "updated value"}}
                     }}

    assert_received {:notification,
                     %{
                       data: %{title: "title2"},
                       changeset: %{attributes: %{title2: "updated value"}}
                     }}

    assert_received {:notification, %{changeset: %{action: %{name: :other_update}}}}
  end

  test "notifications can be returned" do
    assert %Ash.BulkResult{
             records: [%{title2: "updated value"}, %{title2: "updated value"}],
             notifications: [
               %{data: %{title2: "updated value"}},
               %{data: %{title2: "updated value"}}
             ]
           } =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
               return_stream?: true,
               return_records?: true,
               authorize?: false
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_update!(:update, %{title2: "updated value"},
               resource: Post,
               strategy: :atomic_batches,
               return_records?: true,
               return_notifications?: true,
               return_errors?: true,
               authorize?: false
             )
  end

  # Ets has no transactions and Mnesia has no `update_query`, so no data layer
  # here runs an atomic bulk update inside a transaction. A queued notification
  # of a Mnesia resource gets the same result: it cannot be sent inside the
  # Mnesia transaction, so the atomic update reports it as missed.
  test "an atomic bulk update given the action's name can report missed notifications" do
    post = Ash.create!(Post, %{title: "title1"}, authorize?: false)

    missed = %Ash.Notifier.Notification{resource: MnesiaPost, domain: Domain, for: [Notifier]}

    log =
      capture_log(fn ->
        assert {:atomic, %Ash.BulkResult{status: :success}} =
                 :mnesia.transaction(fn ->
                   Ash.Actions.Helpers.queue_notifications([missed])

                   Post
                   |> Ash.Query.filter(id == ^post.id)
                   |> Ash.bulk_update(:update, %{title2: "updated value"},
                     strategy: :atomic,
                     notify?: true,
                     authorize?: false
                   )
                 end)
      end)

    assert log =~ "Missed 1 notifications in action"
    assert log =~ "BulkUpdateTest.Post.update"
  end

  test "an atomic bulk update does not report a notification for no notifiers as missed" do
    post = Ash.create!(Post, %{title: "title1"}, authorize?: false)

    for_no_notifiers = %Ash.Notifier.Notification{resource: MnesiaPost, domain: Domain, for: []}
    missed = %{for_no_notifiers | for: [Notifier]}

    log =
      capture_log(fn ->
        assert {:atomic, %Ash.BulkResult{status: :success, notifications: [^missed]}} =
                 :mnesia.transaction(fn ->
                   Ash.Actions.Helpers.queue_notifications([for_no_notifiers, missed])

                   Post
                   |> Ash.Query.filter(id == ^post.id)
                   |> Ash.bulk_update(:update, %{title2: "updated value"},
                     strategy: :atomic,
                     notify?: true,
                     authorize?: false
                   )
                 end)
      end)

    assert log =~ "Missed 1 notifications in action"
  end

  test "context provided in opts is set on changesets, query context is not" do
    Ash.bulk_create!([%{title: "title1"}], Post, :create)

    Post
    |> Ash.Query.set_context(%{from_query: true})
    |> Ash.bulk_update!(:update_with_context, %{},
      context: %{from_opts: true},
      strategy: [:stream],
      return_errors?: true,
      authorize?: false
    )

    assert_received {:changeset_context, context}
    assert context[:from_opts]
    refute context[:from_query]
  end

  test "runs changes" do
    assert %Ash.BulkResult{
             records: [
               %{title: "title1_stuff", title2: "updated value"},
               %{title: "title2_stuff", title2: "updated value"}
             ]
           } =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
               return_stream?: true,
               return_records?: true,
               authorize?: false
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_update!(:update_with_change, %{title2: "updated value"},
               resource: Post,
               strategy: :stream,
               return_records?: true,
               return_errors?: true,
               authorize?: false
             )
             |> Map.update!(:records, fn records ->
               Enum.sort_by(records, & &1.title)
             end)
  end

  test "an atomic-only validation with options runs with the stream strategy" do
    post = Ash.create!(Post, %{title: "title1"}, authorize?: false)

    update = fn title2 ->
      Ash.bulk_update([post], :update_with_atomic_only_validation, %{title2: title2},
        resource: Post,
        strategy: :stream,
        return_records?: true,
        return_errors?: true,
        authorize?: false
      )
    end

    assert %Ash.BulkResult{status: :success, records: [%{title2: "allowed"}]} = update.("allowed")
    assert %Ash.BulkResult{status: :error, errors: [error]} = update.("forbidden")
    assert Exception.message(error) =~ "is not allowed"
  end

  test "an atomic-only validation with options can be a condition with the stream strategy" do
    post = Ash.create!(Post, %{title: "title2"}, authorize?: false)

    update = fn title2 ->
      Ash.bulk_update([post], :update_with_atomic_only_condition, %{title2: title2},
        resource: Post,
        strategy: :stream,
        return_errors?: true,
        authorize?: false
      )
    end

    assert %Ash.BulkResult{status: :success} = update.("skipped")
    assert %Ash.BulkResult{status: :error, errors: [error]} = update.("validated")
    assert Exception.message(error) =~ "must equal"
  end

  for strategy <- [:atomic, :stream] do
    test "validation options are templated with the #{strategy} strategy" do
      post = Ash.create!(Post, %{title: "title"}, authorize?: false)

      update = fn left, right ->
        Ash.bulk_update(
          [post],
          :update_with_templated_validation,
          %{left: left, right: right},
          resource: Post,
          strategy: unquote(strategy),
          return_errors?: true,
          authorize?: false
        )
      end

      assert %Ash.BulkResult{status: :success} = update.("same", "same")
      assert %Ash.BulkResult{status: :error, errors: [error]} = update.("same", "different")
      assert Exception.message(error) =~ ~s(must equal "different")
    end

    test "validation condition options are templated with the #{strategy} strategy" do
      post = Ash.create!(Post, %{title: "title"}, authorize?: false)

      update = fn left, right ->
        Ash.bulk_update(
          [post],
          :update_with_templated_condition,
          %{left: left, right: right},
          resource: Post,
          strategy: unquote(strategy),
          return_errors?: true,
          authorize?: false
        )
      end

      assert %Ash.BulkResult{status: :success} = update.("same", "different")
      assert %Ash.BulkResult{status: :error, errors: [error]} = update.("same", "same")
      assert Exception.message(error) =~ ~s(must equal "never")
    end
  end

  test "a validation that cannot be made atomic is an error with the stream strategy" do
    post = Ash.create!(Post, %{title: "title"}, authorize?: false)

    assert %Ash.BulkResult{status: :error, errors: [error]} =
             Ash.bulk_update([post], :update_with_never_atomic_validation, %{title2: "new"},
               resource: Post,
               strategy: :stream,
               return_errors?: true,
               authorize?: false
             )

    assert Exception.message(error) =~ "must be run atomically, but it could not be: some reason"
  end

  test "a batch change with options templated from context is run once for each record" do
    posts = for i <- 1..3, do: Ash.create!(Post, %{title: "title#{i}"}, authorize?: false)

    assert %Ash.BulkResult{status: :success, records: records} =
             Ash.bulk_update(posts, :update_with_context_templated_batch_change, %{},
               resource: Post,
               strategy: :stream,
               context: %{new_title2: "from context"},
               return_records?: true,
               return_errors?: true,
               authorize?: false
             )

    assert Enum.map(records, & &1.title2) == List.duplicate("from context", 3)
    assert Enum.sort(Enum.map(records, & &1.id)) == Enum.sort(Enum.map(posts, & &1.id))

    for _ <- 1..3, do: assert_received({:batch_change, 1})
    refute_received {:batch_change, _}
  end

  test "manual updates are supported" do
    assert %Ash.BulkResult{
             records: [
               %{title: "title1"},
               %{title: "title2"}
             ]
           } =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
               return_stream?: true,
               return_records?: true,
               authorize?: false
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_update!(:update_manual, %{},
               resource: Post,
               strategy: :stream,
               return_records?: true,
               return_errors?: true,
               authorize?: false
             )
             |> Map.update!(:records, fn records ->
               Enum.sort_by(records, & &1.title)
             end)
  end

  test "accepts arguments" do
    assert %Ash.BulkResult{
             records: [
               %{title: "title1", title2: "updated value"},
               %{title: "title2", title2: "updated value"}
             ]
           } =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
               return_stream?: true,
               return_records?: true,
               authorize?: false
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_update!(:update_with_argument, %{a_title: "updated value"},
               resource: Post,
               return_records?: true,
               return_errors?: true,
               authorize?: false
             )
             |> Map.update!(:records, fn records ->
               Enum.sort_by(records, & &1.title)
             end)
  end

  test "runs after batch hooks" do
    assert %Ash.BulkResult{
             records: [
               %{title: "before_title1_after", title2: "updated value"},
               %{title: "before_title2_after", title2: "updated value"}
             ]
           } =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
               return_stream?: true,
               return_records?: true,
               authorize?: false
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_update!(:update_with_after_batch, %{title2: "updated value"},
               resource: Post,
               strategy: :stream,
               return_records?: true,
               return_errors?: true,
               authorize?: false
             )
             |> Map.update!(:records, fn records ->
               Enum.sort_by(records, & &1.title)
             end)
  end

  test "runs after batch hooks with legacy data layers (no refs)" do
    Application.put_env(:ash, :test_bulk_index_only, true)

    try do
      assert %Ash.BulkResult{
               records: [
                 %{title: "before_title1_after", title2: "updated value"},
                 %{title: "before_title2_after", title2: "updated value"}
               ]
             } =
               Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
                 return_stream?: true,
                 return_records?: true,
                 authorize?: false
               )
               |> Stream.map(fn {:ok, result} ->
                 result
               end)
               |> Enum.to_list()
               |> Ash.bulk_update!(:update_with_after_batch, %{title2: "updated value"},
                 resource: Post,
                 strategy: :stream,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false
               )
               |> Map.update!(:records, fn records ->
                 Enum.sort_by(records, & &1.title)
               end)
    after
      Application.delete_env(:ash, :test_bulk_index_only)
    end
  end

  test "runs changes in batches" do
    create_records = fn count ->
      Stream.iterate(1, &(&1 + 1))
      |> Stream.map(fn i -> %{title: "title#{i}"} end)
      |> Stream.take(count)
      |> Ash.bulk_create!(Post, :create, return_stream?: true, return_records?: true)
      |> Stream.map(fn {:ok, result} -> result end)
    end

    update_records = fn records, opts ->
      opts = [resource: Post, return_records?: true, strategy: :stream] ++ opts
      Ash.bulk_update!(records, :update_with_batch_sizes, %{}, opts)
    end

    batch_size_frequencies = fn %Ash.BulkResult{records: records} ->
      records
      |> Enum.map(&Map.take(&1, [:before_batch_size, :after_batch_size, :change_batch_size]))
      |> Enum.frequencies()
    end

    assert create_records.(101)
           |> update_records.([])
           |> batch_size_frequencies.() == %{
             %{change_batch_size: 100, before_batch_size: 100, after_batch_size: 100} => 100,
             %{change_batch_size: 1, before_batch_size: 1, after_batch_size: 1} => 1
           }

    assert create_records.(10)
           |> update_records.(batch_size: 3)
           |> batch_size_frequencies.() == %{
             %{change_batch_size: 3, before_batch_size: 3, after_batch_size: 3} => 9,
             %{change_batch_size: 1, before_batch_size: 1, after_batch_size: 1} => 1
           }
  end

  test "will return error count" do
    assert %Ash.BulkResult{
             error_count: 2
           } =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
               return_stream?: true,
               return_records?: true,
               authorize?: false
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_update(:update, %{title2: %{invalid: :value}},
               resource: Post,
               strategy: :stream,
               stop_on_error?: false,
               return_records?: true,
               authorize?: false
             )
  end

  test "will return errors on request" do
    assert %Ash.BulkResult{
             error_count: 1,
             errors: [%Ash.Error.Invalid{}]
           } =
             Ash.bulk_create!([%{title: "title1"}], Post, :create,
               return_stream?: true,
               return_records?: true,
               authorize?: false
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_update(:update, %{title2: %{invalid: :value}},
               strategy: :stream,
               resource: Post,
               return_errors?: true,
               authorize?: false
             )
  end

  test "runs match validation with atomic_batches strategy" do
    assert %Ash.BulkResult{
             error_count: 1,
             errors: [
               %{errors: [%{field: :title4, message: "Title must be lowercase"}]}
             ]
           } =
             Ash.bulk_create!([%{title: "title1"}], Post, :create,
               return_stream?: true,
               return_records?: true,
               authorize?: false
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_update(:update_with_match, %{title4: "INVALID"},
               strategy: :atomic,
               resource: Post,
               return_errors?: true,
               authorize?: false
             )
  end

  test "runs before transaction hooks" do
    assert %Ash.BulkResult{
             records: [
               %{title: "before_transaction_title1", title2: "updated value"},
               %{title: "before_transaction_title2", title2: "updated value"}
             ]
           } =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
               return_stream?: true,
               return_records?: true,
               authorize?: false
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_update!(:update_with_before_transaction, %{title2: "updated value"},
               resource: Post,
               strategy: :stream,
               return_records?: true,
               return_errors?: true,
               authorize?: false
             )
             |> Map.update!(:records, fn records ->
               Enum.sort_by(records, & &1.title)
             end)
  end

  test "runs after action hooks" do
    assert %Ash.BulkResult{
             records: [
               %{title: "title1_stuff", title2: "updated value"},
               %{title: "title2_stuff", title2: "updated value"}
             ]
           } =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
               return_stream?: true,
               return_records?: true,
               authorize?: false
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_update!(:update_with_after_action, %{title2: "updated value"},
               resource: Post,
               strategy: :stream,
               return_records?: true,
               return_errors?: true,
               authorize?: false
             )
             |> Map.update!(:records, fn records ->
               Enum.sort_by(records, & &1.title)
             end)
  end

  test "runs after transaction hooks on success" do
    assert %Ash.BulkResult{
             records: [
               %{title: "title1_stuff", title2: "updated value"},
               %{title: "title2_stuff", title2: "updated value"}
             ]
           } =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
               return_stream?: true,
               return_records?: true,
               authorize?: false
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_update!(:update_with_after_transaction, %{title2: "updated value"},
               resource: Post,
               strategy: :stream,
               return_records?: true,
               return_errors?: true,
               authorize?: false
             )
             |> Map.update!(:records, fn records ->
               Enum.sort_by(records, & &1.title)
             end)
  end

  test "runs after transaction hooks on failure" do
    assert %Ash.BulkResult{error_count: 2} =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
               return_stream?: true,
               return_records?: true,
               authorize?: false
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_update(:update_with_after_transaction, %{title2: 3},
               resource: Post,
               strategy: :stream,
               return_records?: true,
               return_errors?: true,
               stop_on_error?: false,
               authorize?: false
             )

    assert_receive {:error, _}
    assert_receive {:error, _}
  end

  test "works with empty list without the need to define a domain" do
    assert %Ash.BulkResult{records: []} =
             Ash.bulk_update!([], :update, %{title2: 3}, return_records?: true)
  end

  test "handles numeric constraints correctly" do
    assert %Ash.BulkResult{
             records: [%{score: 3}, %{score: 3}]
           } =
             Ash.bulk_create!(
               [%{title: "title1", score: 1}, %{title: "title2", score: 2}],
               Post,
               :create,
               return_stream?: true,
               return_records?: true,
               authorize?: false
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_update!(:update, %{score: 3},
               resource: Post,
               strategy: :atomic,
               return_records?: true,
               return_errors?: true,
               authorize?: false
             )
  end

  describe "authorization" do
    test "policy success results in successes" do
      assert %Ash.BulkResult{records: [_, _], errors: []} =
               Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
                 return_stream?: true,
                 return_records?: true,
                 authorize?: false
               )
               |> Stream.map(fn {:ok, result} ->
                 result
               end)
               |> Ash.bulk_update(
                 :update_with_policy,
                 %{title2: "updated value", authorize?: true},
                 authorize?: true,
                 actor: %{foo: :bar},
                 resource: Post,
                 return_records?: true,
                 return_errors?: true
               )
    end

    test "policy success results in successes with user-supplied context" do
      Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
        return_stream?: true,
        return_records?: true,
        authorize?: false
      )
      |> Stream.run()

      assert %Ash.BulkResult{records: [_, _], errors: []} =
               Ash.bulk_update!(
                 Post |> Ash.Query.for_read(:query_with_after_action, %{}),
                 :update_with_policy_user_sets_context,
                 %{title2: "updated value"},
                 authorize?: true,
                 strategy: :stream,
                 actor: %{foo: :bar},
                 context: %{authorize?: true},
                 resource: Post,
                 return_records?: true,
                 return_errors?: true
               )
    end

    test "field authorization is run" do
      assert %Ash.BulkResult{
               records: [
                 %{
                   hidden_attribute: %Ash.ForbiddenField{},
                   hidden_calc: %Ash.ForbiddenField{}
                 },
                 %{
                   hidden_attribute: %Ash.ForbiddenField{},
                   hidden_calc: %Ash.ForbiddenField{}
                 }
               ],
               errors: []
             } =
               Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
                 return_stream?: true,
                 return_records?: true,
                 authorize?: false
               )
               |> Stream.map(fn {:ok, result} ->
                 result
               end)
               |> Ash.bulk_update(
                 :update_with_policy,
                 %{title2: "updated value", authorize?: true},
                 authorize?: true,
                 actor: %{foo: :bar},
                 resource: Post,
                 return_records?: true,
                 return_errors?: true,
                 load: [:hidden_calc]
               )
    end

    test "policy failure results in failures" do
      assert %Ash.BulkResult{errors: [%Ash.Error.Forbidden{}], records: []} =
               Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
                 return_stream?: true,
                 return_records?: true,
                 authorize?: false
               )
               |> Stream.map(fn {:ok, result} ->
                 result
               end)
               |> Ash.bulk_update(
                 :update_with_policy,
                 %{title2: "updated value", authorize?: false},
                 strategy: :atomic,
                 authorize?: true,
                 stop_on_error?: false,
                 authorize_with: :error,
                 actor: %{foo: :bar},
                 resource: Post,
                 return_records?: true,
                 return_errors?: true
               )

      assert %Ash.BulkResult{
               errors: [%Ash.Error.Forbidden{}, %Ash.Error.Forbidden{}],
               records: []
             } =
               Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
                 return_stream?: true,
                 return_records?: true,
                 authorize?: false
               )
               |> Stream.map(fn {:ok, result} ->
                 result
               end)
               |> Ash.bulk_update(
                 :update_with_policy,
                 %{title2: "updated value", authorize?: false},
                 strategy: :stream,
                 actor: %{foo: :bar},
                 authorize?: true,
                 stop_on_error?: false,
                 resource: Post,
                 return_records?: true,
                 return_errors?: true
               )
    end

    test "policy failure results in failures when using code interface" do
      Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
        return_stream?: true,
        return_records?: true
      )
      |> Enum.each(fn {:ok, post} ->
        assert_raise Ash.Error.Forbidden, fn ->
          Post.update_with_policy_without_requiring_actor!(post.id, %{
            title2: "updated value",
            authorize?: false
          })
        end
      end)
    end

    test "a policy requiring the original data is checked against each record of a query" do
      Ash.bulk_create!([%{title: "unlocked"}, %{title: "locked"}], Post, :create,
        authorize?: false
      )

      assert %Ash.BulkResult{status: :success, records: [%{title2: "updated value"}]} =
               Post
               |> Ash.Query.filter(title == "unlocked")
               |> Ash.bulk_update(:update_unless_locked, %{title2: "updated value"},
                 strategy: [:atomic, :atomic_batches, :stream],
                 authorize?: true,
                 return_records?: true,
                 return_errors?: true
               )

      assert %Ash.BulkResult{status: :error, errors: [%Ash.Error.Forbidden{}]} =
               Post
               |> Ash.Query.filter(title == "locked")
               |> Ash.bulk_update(:update_unless_locked, %{title2: "updated value"},
                 strategy: [:atomic, :atomic_batches, :stream],
                 authorize?: true,
                 return_errors?: true
               )
    end

    test "a policy requiring the original data needs the stream strategy for a query" do
      Ash.bulk_create!([%{title: "unlocked"}], Post, :create, authorize?: false)

      assert %Ash.BulkResult{status: :error, errors: [error]} =
               Ash.bulk_update(Post, :update_unless_locked, %{title2: "updated value"},
                 strategy: [:atomic, :atomic_batches],
                 authorize?: true,
                 return_errors?: true
               )

      assert Exception.message(error) =~ "had no matching bulk strategy that could be used"
      assert Exception.message(error) =~ "Could not use `:stream`: Not in requested strategies"
    end

    test "a policy requiring the original data does not skip the read policies of a query" do
      Ash.bulk_create!([%{title: "visible"}, %{title: "hidden"}], Post, :create,
        authorize?: false
      )

      assert %Ash.BulkResult{status: :success, records: [%{title: "visible"}]} =
               Ash.bulk_update(Post, :update_unless_locked, %{title2: "updated value"},
                 read_action: :read_unhidden,
                 strategy: [:atomic, :stream],
                 allow_stream_with: :full_read,
                 authorize?: true,
                 return_records?: true,
                 return_errors?: true
               )

      assert [%{title: "hidden", title2: nil}, %{title: "visible", title2: "updated value"}] =
               Post |> Ash.Query.sort(:title) |> Ash.read!(authorize?: false)

      # the caller can still opt out of authorizing the query
      assert %Ash.BulkResult{status: :success, records: [_, _]} =
               Ash.bulk_update(Post, :update_unless_locked, %{title2: "updated value"},
                 read_action: :read_unhidden,
                 strategy: [:atomic, :stream],
                 allow_stream_with: :full_read,
                 authorize?: true,
                 authorize_query?: false,
                 return_records?: true,
                 return_errors?: true
               )
    end

    # the stream strategy reads the query and then writes each record
    test "a query that is built for a read action is read and written as the actor it is built with" do
      Ash.bulk_create!([%{title: "visible"}, %{title: "hidden"}], Post, :create,
        authorize?: false
      )

      assert %Ash.BulkResult{status: :success, records: [%{title: "visible"}]} =
               Post
               |> Ash.Query.for_read(:read_unhidden, %{}, actor: %{id: "user"})
               |> Ash.bulk_update(:update_as_actor, %{title2: "updated value"},
                 strategy: :stream,
                 allow_stream_with: :full_read,
                 return_records?: true,
                 return_errors?: true
               )

      assert [%{title: "hidden", title2: nil}, %{title: "visible", title2: "updated value"}] =
               Post |> Ash.Query.sort(:title) |> Ash.read!(authorize?: false)
    end

    test "an actor that is given to the bulk action is used, and not the one of its query" do
      Ash.bulk_create!([%{title: "visible"}], Post, :create, authorize?: false)

      assert %Ash.BulkResult{records: []} =
               Post
               |> Ash.Query.for_read(:read_unhidden, %{}, actor: %{id: "user"})
               |> Ash.bulk_update(:update_as_actor, %{title2: "updated value"},
                 actor: nil,
                 strategy: :stream,
                 allow_stream_with: :full_read,
                 return_records?: true,
                 return_errors?: true
               )

      assert [%{title: "visible", title2: nil}] = Ash.read!(Post, authorize?: false)
    end

    test "a policy requiring the original data is checked against each record given" do
      %Ash.BulkResult{records: [unlocked, locked]} =
        Ash.bulk_create!([%{title: "unlocked"}, %{title: "locked"}], Post, :create,
          authorize?: false,
          return_records?: true,
          sorted?: true
        )

      assert %Ash.BulkResult{status: :success, records: [%{title2: "updated value"}]} =
               Ash.bulk_update([unlocked], :update_unless_locked, %{title2: "updated value"},
                 strategy: [:atomic, :atomic_batches, :stream],
                 authorize?: true,
                 return_records?: true,
                 return_errors?: true
               )

      assert %Ash.BulkResult{status: :error, errors: [%Ash.Error.Forbidden{}]} =
               Ash.bulk_update([locked], :update_unless_locked, %{title2: "updated value"},
                 strategy: [:atomic, :atomic_batches, :stream],
                 authorize?: true,
                 return_errors?: true
               )

      assert %Ash.BulkResult{status: :error, errors: [error]} =
               Ash.bulk_update([locked], :update_unless_locked, %{title2: "updated value"},
                 authorize?: true,
                 return_errors?: true
               )

      assert Exception.message(error) =~ "Could not use `:stream`: Not in requested strategies"

      assert is_nil(Ash.get!(Post, locked.id, authorize?: false).title2)
    end

    test "respects filter when using atomic" do
      assert %Ash.BulkResult{
               records: [
                 %{title: "foo", title2: "updated value"}
               ]
             } =
               Ash.bulk_create!([%{title: "foo"}, %{title: "bar"}], Post, :create,
                 return_stream?: true,
                 return_records?: true,
                 authorize?: false
               )
               |> Stream.map(fn {:ok, result} ->
                 result
               end)
               |> Ash.bulk_update!(:update_with_filter, %{title2: "updated value"},
                 resource: Post,
                 strategy: :atomic_batches,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false
               )
    end
  end

  test "respects filter when using stream" do
    assert %Ash.BulkResult{
             records: [
               %{title: "foo", title2: "updated value"}
             ]
           } =
             Ash.bulk_create!([%{title: "foo"}, %{title: "bar"}], Post, :create,
               return_stream?: true,
               return_records?: true,
               authorize?: false
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_update!(:update_with_filter, %{title2: "updated value"},
               resource: Post,
               strategy: :stream,
               return_records?: true,
               return_errors?: true,
               authorize?: false
             )
  end

  test "streams instead of using atomic batches when the read action adds hooks" do
    Ash.bulk_create!([%{title: "title"}], Post, :create, authorize?: false)

    assert %Ash.BulkResult{status: :success, records: [%{title2: "updated value"}]} =
             Ash.bulk_update(Post, :update, %{title2: "updated value"},
               read_action: :query_with_after_action,
               strategy: [:atomic, :atomic_batches, :stream],
               authorize?: false,
               return_records?: true,
               return_errors?: true
             )

    assert %Ash.BulkResult{status: :error, errors: [error]} =
             Ash.bulk_update(Post, :update, %{title2: "updated value"},
               read_action: :query_with_after_action,
               strategy: [:atomic, :atomic_batches],
               authorize?: false,
               return_errors?: true
             )

    assert Exception.message(error) =~
             "Could not use `:atomic_batches`: cannot atomically update a query if it has `after_action` hooks"
  end

  test "stop_on_error? stops processing on invalid changesets" do
    # Create 3 records - the middle one (title2) will fail the action's change
    result =
      Ash.bulk_create!(
        [%{title: "title1"}, %{title: "title2"}, %{title: "title3"}],
        Post,
        :create,
        return_stream?: true,
        return_records?: true,
        authorize?: false
      )
      |> Stream.map(fn {:ok, result} -> result end)
      |> Ash.bulk_update(:update_fails_on_title2, %{title2: "updated"},
        resource: Post,
        strategy: :stream,
        return_notifications?: true,
        return_errors?: true,
        return_records?: true,
        authorize?: false
      )

    # With stop_on_error?: true (default from config), should stop on first error
    # No records should be updated, no notifications, 1 error
    assert result.records == []
    assert result.notifications == nil
    assert result.error_count == 1
  end

  describe "load" do
    for strategy <- [:atomic, :stream] do
      test "reloads the updated records with the action's context with the #{inspect(strategy)} strategy" do
        post = Ash.create!(Post, %{title: "title"}, authorize?: false)

        assert %Ash.BulkResult{records: [post]} =
                 Post
                 |> Ash.Query.filter(id == ^post.id)
                 |> Ash.bulk_update!(:update, %{title2: "updated"},
                   strategy: unquote(strategy),
                   context: %{caller: :value, shared: %{tag: :shared}, private: %{marked?: true}},
                   return_records?: true,
                   authorize?: false,
                   load: [:reload_context]
                 )

        assert %{caller: :value, shared: %{tag: :shared}, private: %{marked?: true}} =
                 post.reload_context

        refute Map.has_key?(post.reload_context, :bulk_update)
        refute post.reload_context[:data_layer][:use_atomic_update_data?]
      end
    end

    test "the reload leaves out the keys a bulk or atomic write keeps for itself" do
      context = %{
        caller: :value,
        bulk_create: %{index: 0, ref: make_ref()},
        bulk_update: %{index: 0, ref: make_ref()},
        bulk_destroy: %{index: 0, ref: make_ref()},
        data_layer: %{use_atomic_update_data?: true, table: "other"}
      }

      assert Ash.Actions.Helpers.reload_context(context) ==
               %{caller: :value, data_layer: %{table: "other"}}
    end

    test "allows loading has_many relationship" do
      author =
        Author
        |> Ash.Changeset.for_create(:create, %{name: "Name"})
        |> Ash.create!()

      for n <- [2, 1] do
        Post
        |> Ash.Changeset.for_create(:create, %{title: "Post #{n}"})
        |> Ash.Changeset.manage_relationship(:author, author, type: :append_and_remove)
        |> Ash.create!()
      end

      load_query =
        Post
        |> Ash.Query.sort(title: :asc)
        |> Ash.Query.select([:title])

      assert %Ash.BulkResult{records: [author]} =
               Ash.bulk_update!([author], :update, %{name: "Updated Name"},
                 resource: Author,
                 strategy: :atomic_batches,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false,
                 load: [posts: load_query]
               )

      assert [%Post{title: "Post 1"}, %Post{title: "Post 2"}] = author.posts
    end

    test "allows loading paginated has_many relationship" do
      author =
        Author
        |> Ash.Changeset.for_create(:create, %{name: "Name"})
        |> Ash.create!()

      for n <- [2, 1] do
        Post
        |> Ash.Changeset.for_create(:create, %{title: "Post #{n}"})
        |> Ash.Changeset.manage_relationship(:author, author, type: :append_and_remove)
        |> Ash.create!()
      end

      offset_pagination_query =
        Post
        |> Ash.Query.sort(title: :asc)
        |> Ash.Query.select([:title])
        |> Ash.Query.page(count: true, limit: 1)

      assert %Ash.BulkResult{records: [author]} =
               Ash.bulk_update!([author], :update, %{name: "Updated Name 1"},
                 resource: Author,
                 strategy: :atomic_batches,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false,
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
               Ash.bulk_update!([author], :update, %{name: "Updated Name 2"},
                 resource: Author,
                 strategy: :atomic_batches,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false,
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
      related_post1 = Ash.create!(Post, %{title: "Related 1"})
      related_post2 = Ash.create!(Post, %{title: "Related 2"})

      post =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "Title"})
        |> Ash.Changeset.manage_relationship(:related_posts, [related_post2, related_post1],
          type: :append_and_remove
        )
        |> Ash.create!()

      load_query =
        Post
        |> Ash.Query.sort(title: :asc)
        |> Ash.Query.select([:title])

      assert %Ash.BulkResult{records: [post]} =
               Ash.bulk_update!([post], :update, %{title: "Updated Title"},
                 resource: Post,
                 strategy: :atomic_batches,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false,
                 load: [related_posts: load_query]
               )

      assert [%Post{title: "Related 1"}, %Post{title: "Related 2"}] = post.related_posts
    end

    test "allows loading paginated many_to_many relationship" do
      related_post1 = Ash.create!(Post, %{title: "Related 1"})
      related_post2 = Ash.create!(Post, %{title: "Related 2"})

      post =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "Title"})
        |> Ash.Changeset.manage_relationship(:related_posts, [related_post2, related_post1],
          type: :append_and_remove
        )
        |> Ash.create!()

      offset_pagination_query =
        Post
        |> Ash.Query.sort(title: :asc)
        |> Ash.Query.select([:title])
        |> Ash.Query.page(count: true, limit: 1)

      assert %Ash.BulkResult{records: [post]} =
               Ash.bulk_update!([post], :update, %{title: "Updated Title 1"},
                 resource: Post,
                 strategy: :atomic_batches,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false,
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
               Ash.bulk_update!([post], :update, %{title: "Updated Title 2"},
                 resource: Post,
                 strategy: :atomic_batches,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false,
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
      tag = Ash.create!(MultitenantTag, %{name: "tag"}, tenant: tenant)
      _ = Ash.create!(MultitenantTag, %{name: "existing"}, tenant: tenant)

      offset_pagination_query =
        MultitenantTag
        |> Ash.Query.sort(name: :asc)
        |> Ash.Query.select([:name])
        |> Ash.Query.page(count: true, limit: 1)

      assert %Ash.BulkResult{records: [tag]} =
               Ash.bulk_update!([tag], :add_related_tags, %{related_tags: ["existing"]},
                 resource: MultitenantTag,
                 strategy: :stream,
                 tenant: tenant,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false,
                 load: [related_tags: offset_pagination_query]
               )

      assert %Ash.Page.Keyset{
               results: [%MultitenantTag{name: "existing", __metadata__: %{keyset: keyset}}],
               limit: 1,
               count: 1,
               more?: false
             } = tag.related_tags

      keyset_pagination_query =
        MultitenantTag
        |> Ash.Query.sort(name: :asc)
        |> Ash.Query.select([:name])
        |> Ash.Query.page(count: true, limit: 1, after: keyset)

      assert %Ash.BulkResult{records: [tag]} =
               Ash.bulk_update!([tag], :add_related_tags, %{related_tags: ["new"]},
                 resource: MultitenantTag,
                 tenant: tenant,
                 strategy: :stream,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false,
                 load: [related_tags: keyset_pagination_query]
               )

      assert %Ash.Page.Keyset{
               results: [%MultitenantTag{name: "new"}],
               limit: 1,
               count: 2,
               more?: false,
               before: nil,
               after: ^keyset
             } = tag.related_tags
    end
  end

  describe "notifications contain loaded data" do
    setup do
      author =
        Author
        |> Ash.Changeset.for_create(:create, %{name: "Test Author"})
        |> Ash.create!()

      {:ok, %{author: author}}
    end

    defp flush_notifications do
      receive do
        {:notification, _} -> flush_notifications()
      after
        0 -> :ok
      end
    end

    defp create_posts_with_author_for_update(author, count \\ 5) do
      posts =
        for i <- 1..count do
          Post
          |> Ash.Changeset.for_create(:create, %{title: "Post #{i}"})
          |> Ash.Changeset.manage_relationship(:author, author, type: :append_and_remove)
          |> Ash.create!()
        end

      flush_notifications()
      posts
    end

    test "strategy [:stream], transaction: :batch, notify?: true", %{author: author} do
      posts = create_posts_with_author_for_update(author)

      assert %Ash.BulkResult{} =
               Ash.bulk_update!(posts, :update, %{title2: "updated"},
                 resource: Post,
                 strategy: [:stream],
                 transaction: :batch,
                 batch_size: 2,
                 notify?: true,
                 return_records?: true,
                 authorize?: false,
                 load: [:author]
               )

      for _ <- 1..5 do
        assert_received {:notification, notification}
        assert %Author{name: "Test Author"} = notification.data.author
      end
    end

    test "strategy [:stream], transaction: :batch, return_notifications?: true", %{author: author} do
      posts = create_posts_with_author_for_update(author)

      result =
        Ash.bulk_update!(posts, :update, %{title2: "updated"},
          resource: Post,
          strategy: [:stream],
          transaction: :batch,
          batch_size: 2,
          return_notifications?: true,
          return_records?: true,
          authorize?: false,
          load: [:author]
        )

      assert length(result.notifications) == 5

      for notification <- result.notifications do
        assert %Author{name: "Test Author"} = notification.data.author
      end
    end

    test "strategy [:atomic], transaction: :batch, notify?: true", %{author: author} do
      posts = create_posts_with_author_for_update(author)
      post_ids = Enum.map(posts, & &1.id)

      assert %Ash.BulkResult{} =
               Post
               |> Ash.Query.filter(id in ^post_ids)
               |> Ash.bulk_update!(:update, %{title2: "updated"},
                 strategy: [:atomic],
                 transaction: :batch,
                 batch_size: 2,
                 notify?: true,
                 return_records?: true,
                 authorize?: false,
                 load: [:author]
               )

      for _ <- 1..5 do
        assert_received {:notification, notification}
        assert %Author{name: "Test Author"} = notification.data.author
      end
    end

    test "strategy [:atomic], transaction: :batch, return_notifications?: true", %{author: author} do
      posts = create_posts_with_author_for_update(author)
      post_ids = Enum.map(posts, & &1.id)

      result =
        Post
        |> Ash.Query.filter(id in ^post_ids)
        |> Ash.bulk_update!(:update, %{title2: "updated"},
          strategy: [:atomic],
          timeout: 500,
          transaction: :batch,
          batch_size: 2,
          return_notifications?: true,
          return_records?: true,
          authorize?: false,
          load: [:author]
        )

      assert length(result.notifications) == 5

      for notification <- result.notifications do
        assert %Author{name: "Test Author"} = notification.data.author
        assert notification.changeset.timeout == 500
      end
    end

    test "strategy [:atomic_batches], transaction: :batch, notify?: true", %{author: author} do
      posts = create_posts_with_author_for_update(author)

      assert %Ash.BulkResult{} =
               Ash.bulk_update!(posts, :update, %{title2: "updated"},
                 resource: Post,
                 strategy: [:atomic_batches],
                 transaction: :batch,
                 batch_size: 2,
                 notify?: true,
                 return_records?: true,
                 authorize?: false,
                 load: [:author]
               )

      for _ <- 1..5 do
        assert_received {:notification, notification}
        assert %Author{name: "Test Author"} = notification.data.author
      end
    end

    test "strategy [:atomic_batches], transaction: :batch, return_notifications?: true", %{
      author: author
    } do
      posts = create_posts_with_author_for_update(author)

      result =
        Ash.bulk_update!(posts, :update, %{title2: "updated"},
          resource: Post,
          strategy: [:atomic_batches],
          timeout: 500,
          transaction: :batch,
          batch_size: 2,
          return_notifications?: true,
          return_records?: true,
          authorize?: false,
          load: [:author]
        )

      assert length(result.notifications) == 5

      for notification <- result.notifications do
        assert %Author{name: "Test Author"} = notification.data.author
        assert notification.changeset.timeout == 500
      end
    end

    test "return_records?: false with notify?: true still loads notification data", %{
      author: author
    } do
      posts = create_posts_with_author_for_update(author)

      assert %Ash.BulkResult{records: nil} =
               Ash.bulk_update!(posts, :update, %{title2: "updated"},
                 resource: Post,
                 strategy: [:stream],
                 batch_size: 2,
                 notify?: true,
                 return_records?: false,
                 authorize?: false,
                 load: [:author]
               )

      for _ <- 1..5 do
        assert_received {:notification, notification}
        assert %Author{name: "Test Author"} = notification.data.author
      end
    end

    test "return_records?: false with return_notifications?: true still loads notification data",
         %{author: author} do
      posts = create_posts_with_author_for_update(author)

      result =
        Ash.bulk_update!(posts, :update, %{title2: "updated"},
          resource: Post,
          strategy: [:stream],
          batch_size: 2,
          return_notifications?: true,
          return_records?: false,
          authorize?: false,
          load: [:author]
        )

      assert result.records == nil
      assert length(result.notifications) == 5

      for notification <- result.notifications do
        assert %Author{name: "Test Author"} = notification.data.author
      end
    end

    defp create_posts_for_partial_success_update(author) do
      posts =
        for title <- ["ok_1", "ok_2", "ok_3", "fail_4", "ok_5"] do
          Post
          |> Ash.Changeset.for_create(:create, %{title: title})
          |> Ash.Changeset.manage_relationship(:author, author, type: :append_and_remove)
          |> Ash.create!()
        end

      flush_notifications()
      posts
    end

    test "partial success with after_action failure and notify?: true", %{author: author} do
      posts = create_posts_for_partial_success_update(author)

      result =
        Ash.bulk_update(posts, :update_with_conditional_after_action_error, %{title2: "updated"},
          resource: Post,
          strategy: [:stream],
          batch_size: 2,
          notify?: true,
          return_errors?: true,
          authorize?: false,
          load: [:author]
        )

      assert result.status == :partial_success
      assert result.error_count == 1

      for _ <- 1..2 do
        assert_received {:notification, notification}
        assert %Author{name: "Test Author"} = notification.data.author
      end

      refute_received {:notification, _}
    end

    test "partial success with after_action failure and return_notifications?: true", %{
      author: author
    } do
      posts = create_posts_for_partial_success_update(author)

      result =
        Ash.bulk_update(posts, :update_with_conditional_after_action_error, %{title2: "updated"},
          resource: Post,
          strategy: [:stream],
          batch_size: 2,
          return_notifications?: true,
          return_errors?: true,
          authorize?: false,
          load: [:author]
        )

      assert result.status == :partial_success
      assert result.error_count == 1

      assert length(result.notifications) == 2

      for notification <- result.notifications do
        assert %Author{name: "Test Author"} = notification.data.author
      end
    end

    test "partial success with strategy [:atomic] and notify?: true", %{author: author} do
      posts = create_posts_for_partial_success_update(author)
      post_ids = Enum.map(posts, & &1.id)

      result =
        Post
        |> Ash.Query.filter(id in ^post_ids)
        |> Ash.bulk_update(:update_with_conditional_after_action_error, %{title2: "updated"},
          strategy: [:atomic],
          batch_size: 2,
          notify?: true,
          return_errors?: true,
          authorize?: false,
          load: [:author]
        )

      assert result.status == :partial_success
      assert result.error_count == 1

      refute_received {:notification, _}
    end

    test "partial success with strategy [:atomic] and return_notifications?: true", %{
      author: author
    } do
      posts = create_posts_for_partial_success_update(author)
      post_ids = Enum.map(posts, & &1.id)

      result =
        Post
        |> Ash.Query.filter(id in ^post_ids)
        |> Ash.bulk_update(:update_with_conditional_after_action_error, %{title2: "updated"},
          strategy: [:atomic],
          batch_size: 2,
          return_notifications?: true,
          return_errors?: true,
          authorize?: false,
          load: [:author]
        )

      assert result.status == :partial_success
      assert result.error_count == 1

      assert result.notifications == []
    end

    test "partial success with strategy [:atomic_batches] and notify?: true", %{author: author} do
      posts = create_posts_for_partial_success_update(author)

      result =
        Ash.bulk_update(posts, :update_with_conditional_after_action_error, %{title2: "updated"},
          resource: Post,
          strategy: [:atomic_batches],
          batch_size: 2,
          notify?: true,
          return_errors?: true,
          authorize?: false,
          load: [:author]
        )

      assert result.status == :partial_success
      assert result.error_count == 1

      for _ <- 1..2 do
        assert_received {:notification, notification}
        assert %Author{name: "Test Author"} = notification.data.author
      end

      refute_received {:notification, _}
    end

    test "partial success with strategy [:atomic_batches] and return_notifications?: true", %{
      author: author
    } do
      posts = create_posts_for_partial_success_update(author)

      result =
        Ash.bulk_update(posts, :update_with_conditional_after_action_error, %{title2: "updated"},
          resource: Post,
          strategy: [:atomic_batches],
          batch_size: 2,
          return_notifications?: true,
          return_errors?: true,
          authorize?: false,
          load: [:author]
        )

      assert result.status == :partial_success
      assert result.error_count == 1

      assert length(result.notifications) == 2

      for notification <- result.notifications do
        assert %Author{name: "Test Author"} = notification.data.author
      end
    end
  end

  describe "embedded attribute update" do
    test "allows partially updating an embedded attribute" do
      address = %{
        line1: "123 Memory Lane",
        city: "Springfield",
        state: "NY",
        zip_code: "06101",
        country: "US"
      }

      contact = %{
        email: "ashley@example.com",
        address: address
      }

      author =
        Author
        |> Ash.Changeset.for_create(:create, %{name: "Name", contact: contact})
        |> Ash.create!()

      assert %Ash.BulkResult{records: [author], error_count: 0, errors: []} =
               Ash.bulk_update!([author], :update, %{contact: %{email: "brooklyn@example.com"}},
                 resource: Author,
                 strategy: :stream,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false
               )

      assert author.contact.email == "brooklyn@example.com"
    end
  end

  describe "nested bulk operations" do
    setup do
      Ash.bulk_create!(
        [%{title: "test1"}, %{title: "test2"}, %{title: "test3"}],
        MnesiaPost,
        :create,
        return_stream?: true,
        return_records?: true,
        authorize?: false
      )
      |> Enum.map(fn {:ok, result} -> result end)

      :ok
    end

    test "supports bulk updates in after_action callbacks" do
      assert %Ash.BulkResult{} =
               MnesiaPost
               |> Ash.Query.filter(expr(title == "test1"))
               |> Ash.bulk_update!(:update_with_nested_bulk_update, %{title2: "trigger_nested"},
                 strategy: :stream,
                 notify?: true,
                 return_records?: false,
                 authorize?: false
               )
    end

    test "supports nested operations with atomic strategy" do
      assert %Ash.BulkResult{} =
               MnesiaPost
               |> Ash.Query.filter(expr(title == "test1"))
               |> Ash.bulk_update!(:update_with_nested_bulk_update, %{title2: "trigger_nested"},
                 strategy: :atomic_batches,
                 notify?: true,
                 return_records?: false,
                 authorize?: false
               )
    end

    test "maintains notification isolation between operations" do
      assert %Ash.BulkResult{notifications: notifications} =
               MnesiaPost
               |> Ash.Query.filter(expr(title == "test1"))
               |> Ash.bulk_update!(:update_with_nested_bulk_update, %{title2: "trigger_nested"},
                 strategy: :stream,
                 notify?: true,
                 return_notifications?: true,
                 return_records?: false,
                 authorize?: false
               )

      assert is_list(notifications)
      refute Enum.empty?(notifications)
    end
  end

  describe "notifications from rolled-back managed relationships" do
    test "single-record code interface updates discard rolled-back relationship notifications" do
      post = Ash.create!(MnesiaPost, %{title: "fail"}, notify?: false)

      assert {:error, _} = MnesiaPost.add_comments(post, [%{body: "rolled back"}])
      assert [] = Ash.read!(MnesiaComment)
      refute_received {:notification, %{resource: MnesiaComment}}
    end

    test "code interface updates by id discard rolled-back relationship notifications" do
      post = Ash.create!(MnesiaPost, %{title: "fail"}, notify?: false)

      assert {:error, _} = MnesiaPost.add_comments(post.id, [%{body: "rolled back"}])
      assert [] = Ash.read!(MnesiaComment)
      refute_received {:notification, %{resource: MnesiaComment}}
    end

    test "bulk updates do not send notifications from a rolled-back batch" do
      post = Ash.create!(MnesiaPost, %{title: "fail"}, notify?: false)

      result = bulk_update_with_comments([post], notify?: true)

      assert result.status == :error
      assert [] = Ash.read!(MnesiaComment)
      refute_received {:notification, %{resource: MnesiaComment}}
    end

    test "bulk updates do not return notifications from a rolled-back batch" do
      post = Ash.create!(MnesiaPost, %{title: "fail"}, notify?: false)

      result = bulk_update_with_comments([post], return_notifications?: true)

      assert result.status == :error
      assert result.notifications == []
      assert [] = Ash.read!(MnesiaComment)
      refute_received {:notification, %{resource: MnesiaComment}}
    end

    test "a failed batch preserves returned notifications from earlier committed batches" do
      successful = Ash.create!(MnesiaPost, %{title: "success"}, notify?: false)
      failing = Ash.create!(MnesiaPost, %{title: "fail"}, notify?: false)

      result =
        bulk_update_with_comments([successful, failing],
          batch_size: 1,
          return_notifications?: true
        )

      assert result.error_count == 1
      assert [%{post_id: post_id, id: comment_id}] = Ash.read!(MnesiaComment)
      assert post_id == successful.id

      assert [%{resource: MnesiaComment, data: %{id: ^comment_id}}] =
               Enum.filter(result.notifications, &(&1.resource == MnesiaComment))

      refute_received {:notification, %{resource: MnesiaComment}}
    end

    test "a later failure discards relationship notifications for the entire batch" do
      successful = Ash.create!(MnesiaPost, %{title: "success"}, notify?: false)
      failing = Ash.create!(MnesiaPost, %{title: "fail"}, notify?: false)

      result = bulk_update_with_comments([successful, failing], batch_size: 2, notify?: true)

      assert result.error_count == 2
      assert [] = Ash.read!(MnesiaComment)
      refute_received {:notification, %{resource: MnesiaComment}}
    end

    test "streamed results do not send notifications from a rolled-back batch" do
      post = Ash.create!(MnesiaPost, %{title: "fail"}, notify?: false)

      results =
        [post]
        |> bulk_update_with_comments(return_stream?: true, notify?: true)
        |> Enum.to_list()

      assert [{:error, _}] = results
      assert [] = Ash.read!(MnesiaComment)
      refute_received {:notification, %{resource: MnesiaComment}}
    end

    test "successful batches send notifications for committed relationships" do
      post = Ash.create!(MnesiaPost, %{title: "success"}, notify?: false)

      result = bulk_update_with_comments([post], notify?: true)

      assert result.status == :success
      assert [%{id: comment_id}] = Ash.read!(MnesiaComment)
      assert_received {:notification, %{resource: MnesiaComment, data: %{id: ^comment_id}}}
    end

    test "notifications are preserved when rollback is disabled and relationships persist" do
      post = Ash.create!(MnesiaPost, %{title: "fail"}, notify?: false)

      result = bulk_update_with_comments([post], rollback_on_error?: false, notify?: true)

      assert result.status == :error
      assert [%{id: comment_id}] = Ash.read!(MnesiaComment)
      assert_received {:notification, %{resource: MnesiaComment, data: %{id: ^comment_id}}}
    end
  end

  defp bulk_update_with_comments(posts, opts) do
    Ash.bulk_update(
      posts,
      :add_comments,
      %{comments: [%{body: "created by relationship"}]},
      Keyword.merge(
        [
          resource: MnesiaPost,
          strategy: [:stream],
          transaction: :batch,
          stop_on_error?: false,
          return_errors?: true,
          authorize?: false
        ],
        opts
      )
    )
  end

  describe "bulk update with manage_relationship" do
    test "manage_relationship changes are applied in bulk updates" do
      related_post1 = Ash.create!(Post, %{title: "Related 1"})
      related_post2 = Ash.create!(Post, %{title: "Related 2"})

      post =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "Main Post"})
        |> Ash.Changeset.manage_relationship(:related_posts, [related_post1, related_post2],
          type: :append_and_remove
        )
        |> Ash.create!()

      post_with_relations = Ash.load!(post, :related_posts)
      assert length(post_with_relations.related_posts) == 2

      assert %Ash.BulkResult{records: [updated_post]} =
               Ash.bulk_update!(
                 [post],
                 :remove_related_posts,
                 %{related_posts: [related_post1.id]},
                 resource: Post,
                 strategy: :stream,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false
               )

      updated_post = Ash.load!(updated_post, :related_posts)
      assert length(updated_post.related_posts) == 1
      assert hd(updated_post.related_posts).id == related_post2.id
    end

    test "a failing managed belongs_to returns its error when notifying" do
      parent = Ash.create!(Post, %{title: "parent"})

      # loading the current parent fails, as its read action is forbidden
      post =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "post"})
        |> Ash.Changeset.force_change_attribute(:forbidden_parent_id, parent.id)
        |> Ash.create!()

      assert %Ash.BulkResult{status: :error, errors: [%Ash.Error.Forbidden{}]} =
               Post
               |> Ash.Query.filter(id == ^post.id)
               |> Ash.bulk_update(:set_forbidden_parent, %{parent_id: post.id},
                 strategy: :stream,
                 notify?: true,
                 return_errors?: true,
                 authorize?: true
               )
    end

    test "manage_relationship falls back to stream when atomic requested" do
      related_post1 = Ash.create!(Post, %{title: "Related A"})
      related_post2 = Ash.create!(Post, %{title: "Related B"})

      post =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "Main Post 2"})
        |> Ash.Changeset.manage_relationship(:related_posts, [related_post1, related_post2],
          type: :append_and_remove
        )
        |> Ash.create!()

      assert %Ash.BulkResult{records: [updated_post]} =
               Ash.bulk_update!(
                 [post],
                 :remove_related_posts,
                 %{related_posts: [related_post1.id]},
                 resource: Post,
                 strategy: [:atomic_batches, :stream],
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false
               )

      updated_post = Ash.load!(updated_post, :related_posts)
      assert length(updated_post.related_posts) == 1
      assert hd(updated_post.related_posts).id == related_post2.id
    end

    test "manage_relationship works in multitenant bulk updates" do
      tenant = Ash.create!(Tenant, %{})
      tag = Ash.create!(MultitenantTag, %{name: "main_tag"}, tenant: tenant)
      _ = Ash.create!(MultitenantTag, %{name: "related_tag"}, tenant: tenant)

      assert %Ash.BulkResult{records: [updated_tag]} =
               Ash.bulk_update!([tag], :add_related_tags, %{related_tags: ["related_tag"]},
                 resource: MultitenantTag,
                 strategy: :stream,
                 tenant: tenant,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false
               )

      updated_tag = Ash.load!(updated_tag, :related_tags, tenant: tenant)
      assert length(updated_tag.related_tags) == 1
      assert hd(updated_tag.related_tags).name == "related_tag"
    end

    test "bulk_update sets tenant in __metadata__ on returned records" do
      tenant = Ash.create!(Tenant, %{})
      tag = Ash.create!(MultitenantTag, %{name: "test_tag"}, tenant: tenant)

      assert %Ash.BulkResult{records: [updated_tag]} =
               Ash.bulk_update!([tag], :update, %{name: "updated_tag"},
                 resource: MultitenantTag,
                 strategy: :stream,
                 tenant: tenant,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false
               )

      assert updated_tag.__metadata__.tenant == tenant.id
    end

    test "bulk_update sets tenant in __metadata__ on returned records with atomic strategy" do
      tenant = Ash.create!(Tenant, %{})
      tag = Ash.create!(MultitenantTag, %{name: "test_tag"}, tenant: tenant)

      assert %Ash.BulkResult{records: [updated_tag]} =
               Ash.bulk_update!([tag], :update, %{name: "updated_tag"},
                 resource: MultitenantTag,
                 strategy: :atomic,
                 tenant: tenant,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false
               )

      assert updated_tag.__metadata__.tenant == tenant.id
    end

    test "ignored manage_relationship runs atomically and does not modify relationships" do
      related_post = Ash.create!(Post, %{title: "Related"})

      post =
        Post
        |> Ash.Changeset.for_create(:create, %{title: "Main"})
        |> Ash.Changeset.manage_relationship(:related_posts, [related_post],
          type: :append_and_remove
        )
        |> Ash.create!()

      assert %Ash.BulkResult{records: [updated_post]} =
               Ash.bulk_update!(
                 [post],
                 :update_with_ignored_relationship,
                 %{title2: "updated", related_posts: []},
                 resource: Post,
                 strategy: :atomic,
                 return_records?: true,
                 return_errors?: true,
                 authorize?: false
               )

      assert updated_post.title2 == "updated"

      updated_post = Ash.load!(updated_post, :related_posts)
      assert length(updated_post.related_posts) == 1
      assert hd(updated_post.related_posts).id == related_post.id
    end
  end

  describe "bulk_update global validation ordering" do
    test "succeeds when global change sets status that passes both validations" do
      post =
        PostWithBulkValidationOrdering
        |> Ash.Changeset.for_create(:create, %{title: "initial"})
        |> Ash.create!()

      assert %Ash.BulkResult{status: :success, records: [%{status: "good"}]} =
               Ash.bulk_update(
                 [post],
                 :update,
                 %{title: "good"},
                 resource: PostWithBulkValidationOrdering,
                 return_records?: true,
                 return_errors?: true,
                 strategy: :stream,
                 authorize?: false
               )
    end

    test "regular global validation rejects with correct error" do
      post =
        PostWithBulkValidationOrdering
        |> Ash.Changeset.for_create(:create, %{title: "initial"})
        |> Ash.create!()

      assert %Ash.BulkResult{status: :error, errors: [error]} =
               Ash.bulk_update(
                 [post],
                 :update,
                 %{title: "bad"},
                 resource: PostWithBulkValidationOrdering,
                 return_errors?: true,
                 strategy: :stream,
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
      post =
        PostWithBulkValidationOrdering
        |> Ash.Changeset.for_create(:create, %{title: "initial"})
        |> Ash.create!()

      assert %Ash.BulkResult{status: :error, errors: [error]} =
               Ash.bulk_update(
                 [post],
                 :update,
                 %{title: "ugly"},
                 resource: PostWithBulkValidationOrdering,
                 return_errors?: true,
                 strategy: :stream,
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

    test "keyword errors on arguments become InvalidArgument" do
      post =
        PostWithBulkValidationOrdering
        |> Ash.Changeset.for_create(:create, %{title: "initial"})
        |> Ash.create!()

      assert %Ash.BulkResult{status: :error, errors: [error]} =
               Ash.bulk_update(
                 [post],
                 :update_with_code_argument,
                 %{title: "good", code: "bad"},
                 resource: PostWithBulkValidationOrdering,
                 return_errors?: true,
                 strategy: :stream,
                 authorize?: false
               )

      assert %Ash.Error.Invalid{
               errors: [
                 %Ash.Error.Changes.InvalidArgument{field: :code, message: "code cannot be bad"}
               ]
             } = error
    end

    test "before_action? validation falls back from atomic to stream strategy" do
      post =
        PostWithBulkValidationOrdering
        |> Ash.Changeset.for_create(:create, %{title: "initial"})
        |> Ash.create!()

      assert %Ash.BulkResult{status: :success, records: [%{status: "good"}]} =
               Ash.bulk_update(
                 [post],
                 :update,
                 %{title: "good"},
                 resource: PostWithBulkValidationOrdering,
                 return_records?: true,
                 return_errors?: true,
                 strategy: [:atomic, :stream],
                 authorize?: false
               )
    end
  end

  defmodule PrivateArgResource do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key :id
      attribute :audit_note, :string, public?: true
    end

    actions do
      default_accept :*
      defaults [:read, :create]

      update :relabel do
        require_atomic? false
        argument :internal_reason, :string, public?: false
        change set_attribute(:audit_note, arg(:internal_reason))
      end
    end
  end

  describe "private action arguments" do
    test "are not settable from a user parameter map" do
      record =
        PrivateArgResource
        |> Ash.Changeset.for_create(:create, %{audit_note: "original"})
        |> Ash.create!()

      result =
        Ash.bulk_update!([record], :relabel, %{"internal_reason" => "ATTACKER_CONTROLLED"},
          strategy: [:stream],
          return_records?: true
        )

      [updated] = result.records
      refute updated.audit_note == "ATTACKER_CONTROLLED"
    end
  end
end
