# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Actions.BulkDestroyTest do
  @moduledoc false
  use ExUnit.Case, async: false

  import ExUnit.CaptureLog

  require Ash.Query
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

    def change(changeset, _, _) do
      changeset
    end

    def atomic(_, _, _), do: :ok

    def batch_change(changesets, _, _) do
      changesets
    end

    def after_batch(results, _, _) do
      Stream.map(results, fn {_changeset, result} ->
        {:ok, %{result | title: result.title <> "_after"}}
      end)
    end
  end

  defmodule ListOnlyBatchChange do
    use Ash.Resource.Change

    def batch_change([], _, _), do: []
    def batch_change([_ | _] = changesets, _, _), do: changesets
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
        public?(true)
      end
    end

    relationships do
      has_many :posts, Ash.Test.Actions.BulkDestroyTest.Post,
        destination_attribute: :author_id,
        public?: true
    end

    aggregates do
      count :post_count, :posts, public?: true
    end

    calculations do
      calculate :has_posts?, :boolean, expr(exists(posts, true)), public?: true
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
      belongs_to :source_post, Ash.Test.Actions.BulkDestroyTest.Post,
        primary_key?: true,
        allow_nil?: false,
        public?: true

      belongs_to :destination_post, Ash.Test.Actions.BulkDestroyTest.Post,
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

  defmodule AtomicOnlyTitleNotForbidden do
    use Ash.Resource.Validation
    import Ash.Expr

    @impl true
    def atomic(_, _, _) do
      {:atomic, [:title], expr(^ref(:title) == "forbidden"),
       expr(
         error(^Ash.Error.Changes.InvalidAttribute, %{
           field: :title,
           value: ^ref(:title),
           message: "is not allowed",
           vars: %{}
         })
       )}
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

      destroy :destroy do
        primary? true
        require_atomic? false
      end

      destroy :destroy_with_code_argument do
        argument :code, :string
        require_atomic? false
        validate ValidateCodeArgument
      end
    end

    changes do
      change CopyTitleToStatusChange, on: [:destroy]
    end

    validations do
      validate ValidateStatusPresenceAndNotBad, on: [:destroy]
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
      notifiers: [Notifier],
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private? true
    end

    code_interface do
      define :destroy_with_policy
    end

    validations do
      validate AtomicOnlyValidation,
        on: [:destroy]
    end

    actions do
      default_accept :*
      defaults [:destroy, create: :*, update: :*]

      destroy :destroy_requiring_atomic do
        require_atomic? false
        minimum_bulk_strategy(:atomic)

        change after_action(fn _changeset, result, _context ->
                 {:ok, result}
               end)
      end

      destroy :destroy_requiring_atomic_batches do
        require_atomic? false
        minimum_bulk_strategy(:atomic_batches)

        change after_action(fn _changeset, result, _context ->
                 {:ok, result}
               end)
      end

      destroy :destroy_requiring_stream do
        require_atomic? false
        minimum_bulk_strategy(:stream)

        change after_action(fn _changeset, result, _context ->
                 {:ok, result}
               end)
      end

      read :read do
        primary? true
        pagination keyset?: true, required?: false
      end

      read :read_with_before_action do
        pagination keyset?: true, required?: false
        prepare fn query, _context -> Ash.Query.before_action(query, & &1) end
      end

      read :read_unhidden

      destroy :destroy_unless_locked

      destroy :archive_unless_locked do
        soft? true
        change set_attribute(:title2, "archived")
      end

      destroy :destroy_with_change do
        require_atomic? false

        change fn changeset, _ ->
          title = Ash.Changeset.get_attribute(changeset, :title)
          Ash.Changeset.force_change_attribute(changeset, :title, title <> "_stuff")
        end
      end

      destroy :destroy_with_validation do
        validate attribute_does_not_equal(:title, "can't delete")
      end

      destroy :destroy_with_atomic_only_validation do
        validate AtomicOnlyTitleNotForbidden
      end

      destroy :destroy_with_before_action_atomic_only_validation do
        require_atomic? false
        validate AtomicOnlyTitleNotForbidden, before_action?: true
      end

      destroy :destroy_with_argument do
        require_atomic? false

        argument :a_title, :string do
          allow_nil? false
        end
      end

      destroy :destroy_with_after_action do
        require_atomic? false

        change after_action(fn _changeset, result, _context ->
                 {:ok, %{result | title: result.title <> "_stuff"}}
               end)
      end

      destroy :destroy_with_after_batch do
        require_atomic? false
        change AddAfterToTitle
      end

      destroy :destroy_with_list_only_batch_change do
        require_atomic? false
        change ListOnlyBatchChange
      end

      destroy :destroy_with_after_transaction do
        require_atomic? false

        argument :a_title, :string

        change after_transaction(fn
                 _changeset, {:ok, result}, _context ->
                   {:ok, %{result | title: result.title <> "_stuff"}}

                 _changeset, {:error, error}, _context ->
                   send(self(), {:error, error})
               end)
      end

      destroy :destroy_with_policy do
        require_atomic? false
        argument :authorize?, :boolean, allow_nil?: false

        change set_context(%{authorize?: arg(:authorize?)})
      end

      destroy :destroy_with_filter do
        change filter(expr(title == "foo"))
      end

      destroy :destroy_with_context do
        require_atomic? false

        change fn changeset, _ ->
          send(self(), {:changeset_context, changeset.context})
          changeset
        end
      end

      destroy :soft do
        require_atomic? false
        soft? true
        change set_attribute(:title2, "archived")
      end

      destroy :forbidden_destroy do
      end

      destroy :destroy_with_conditional_after_action_error do
        change ConditionalAfterActionErrorWithAfterTransaction
      end

      destroy :destroy_with_nested_bulk_create do
        require_atomic? false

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

      destroy :destroy_with_nested_bulk_update do
        require_atomic? false

        change after_action(fn changeset, result, context ->
                 other_posts = Post |> Ash.read!(tenant: changeset.tenant, authorize?: false)

                 other_posts
                 |> Enum.take(2)
                 |> Ash.bulk_update!(:update, %{title2: "nested_update"},
                   notify?: true,
                   return_records?: false,
                   authorize?: false
                 )

                 {:ok, result}
               end)
      end

      destroy :destroy_with_nested_bulk_destroy do
        require_atomic? false

        change after_action(fn changeset, result, context ->
                 other_posts = Post |> Ash.read!(tenant: changeset.tenant, authorize?: false)

                 other_posts
                 |> Enum.take(1)
                 |> Ash.bulk_destroy!(:destroy, %{},
                   notify?: true,
                   return_records?: false,
                   authorize?: false
                 )

                 {:ok, result}
               end)
      end
    end

    identities do
      identity :unique_title, :title do
        pre_check_with Ash.Test.Actions.BulkUpdateTest.Domain
      end
    end

    policies do
      policy action(:forbidden_destroy) do
        authorize_if never()
      end

      policy action(:destroy_with_policy) do
        authorize_if context_equals(:authorize?, true)
      end

      policy action([:destroy_unless_locked, :archive_unless_locked]) do
        forbid_if TitleIsLocked
        authorize_if always()
      end

      policy action(:read_unhidden) do
        authorize_if expr(title != "hidden")
      end

      policy action(:read) do
        authorize_if always()
      end

      policy always() do
        authorize_if always()
      end
    end

    calculations do
      # Reports the context its query ran with, so tests can check what a reload sees.
      calculate :reload_context, :term, fn records, %{source_context: context} ->
        Enum.map(records, fn _ -> context end)
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :title, :string, allow_nil?: false, public?: true
      attribute :title2, :string, public?: true
      attribute :title3, :string, public?: true

      timestamps()
    end

    relationships do
      belongs_to :author, Author, public?: true

      many_to_many :related_posts, __MODULE__,
        through: PostLink,
        source_attribute_on_join_resource: :source_post_id,
        destination_attribute_on_join_resource: :destination_post_id,
        public?: true
    end
  end

  # Atomic
  test "does not fall back when the action requires atomic bulk destroys" do
    post = Ash.create!(Post, %{title: "title1"}, authorize?: false)

    assert_raise Ash.Error.Invalid, fn ->
      Ash.bulk_destroy!(
        [post],
        :destroy_requiring_atomic,
        %{},
        strategy: [:atomic, :atomic_batches, :stream]
      )
    end
  end

  # Atomic Batches
  test "does not fall back when the action requires atomic batches destroys" do
    post = Ash.create!(Post, %{title: "title1"}, authorize?: false)

    assert_raise Ash.Error.Invalid, fn ->
      Ash.bulk_destroy!(
        [post],
        :destroy_requiring_atomic_batches,
        %{},
        strategy: [:atomic, :atomic_batches, :stream]
      )
    end
  end

  # Stream
  test "allows falling back to stream when minimum_bulk_strategy is :stream" do
    post = Ash.create!(Post, %{title: "title1"}, authorize?: false)

    assert %Ash.BulkResult{status: :success, records: [destroyed]} =
             Ash.bulk_destroy!(
               [post],
               :destroy_requiring_stream,
               %{},
               strategy: [:atomic, :atomic_batches, :stream],
               return_records?: true
             )

    assert destroyed.id == post.id
    assert Ash.read!(Post, authorize?: false) == []
  end

  # Blocks caller from passing a weaker strategy
  test "raises when caller requests :stream on an action requiring :atomic" do
    Ash.create!(Post, %{title: "title1"}, authorize?: false)

    assert_raise Ash.Error.Invalid, fn ->
      Ash.bulk_destroy!(
        Post,
        :destroy_requiring_atomic,
        %{},
        strategy: [:stream]
      )
    end
  end

  defmodule MnesiaPost do
    @doc false

    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Mnesia, notifiers: [Notifier]

    mnesia do
      table :mnesia_post_destroys
    end

    attributes do
      uuid_primary_key :id
      attribute :title, :string, allow_nil?: false, public?: true

      timestamps()
    end

    actions do
      default_accept :*
      defaults [:read, :destroy, :create, :update]
    end
  end

  defmodule StrictPost do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private? true
    end

    actions do
      default_accept :*
      defaults [:create]

      read :read do
        primary? true
        pagination keyset?: true, required?: false
      end

      read :read_for_destroy do
        pagination keyset?: true, required?: false
      end

      destroy :destroy do
        primary? true
      end

      destroy :destroy_with_read_action do
      end
    end

    policies do
      default_access_type :strict

      policy action(:create) do
        authorize_if always()
      end

      policy action(:read_for_destroy) do
        authorize_if always()
      end

      policy action(:destroy_with_read_action) do
        authorize_if always()
      end

      policy action(:destroy) do
        authorize_if always()
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :title, :string, allow_nil?: false, public?: true
    end
  end

  setup do
    capture_log(fn ->
      Ash.DataLayer.Mnesia.start(Domain, [MnesiaPost])
    end)

    on_exit(fn ->
      capture_log(fn ->
        :mnesia.stop()
        :mnesia.delete_schema([node()])
      end)
    end)
  end

  test "an atomic bulk destroy does not report a notification for no notifiers as missed" do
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
                   |> Ash.bulk_destroy(:destroy, %{},
                     strategy: :atomic,
                     notify?: true,
                     authorize?: false
                   )
                 end)
      end)

    assert log =~ "Missed 1 notifications in action"
  end

  test "returns destroyed records" do
    assert %Ash.BulkResult{records: [%{}, %{}]} =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
               return_stream?: true,
               return_records?: true
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_destroy!(:destroy, %{},
               resource: Post,
               strategy: :stream,
               return_records?: true,
               return_errors?: true
             )

    assert [] = Ash.read!(Post)
  end

  test "atomic destroys that return records leave nothing in the process dictionary" do
    for strategy <- [:atomic, :atomic_batches] do
      Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create)

      assert %Ash.BulkResult{status: :success, records: [_, _]} =
               Ash.bulk_destroy!(Post, :destroy, %{},
                 strategy: strategy,
                 return_records?: true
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

  test "passes batch_change/3 a list with the stream strategy" do
    Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create)

    assert %Ash.BulkResult{status: :success, records: [_, _]} =
             Ash.bulk_destroy!(Post, :destroy_with_list_only_batch_change, %{},
               strategy: :stream,
               return_records?: true,
               return_errors?: true
             )

    assert [] = Ash.read!(Post)
  end

  test "the `filter` option skips records that no longer match it with the stream strategy" do
    [unchanged, changed] =
      Ash.bulk_create!([%{title: "title"}, %{title: "title"}], Post, :create,
        return_records?: true,
        authorize?: false
      ).records

    Ash.update!(changed, %{title: "changed"}, authorize?: false)

    assert %Ash.BulkResult{records: [%{id: id}]} =
             Ash.bulk_destroy!([unchanged, changed], :destroy, %{},
               resource: Post,
               strategy: :stream,
               filter: [title: "title"],
               return_records?: true,
               return_errors?: true,
               authorize?: false
             )

    assert id == unchanged.id
    assert [%{id: remaining_id}] = Ash.read!(Post, authorize?: false)
    assert remaining_id == changed.id
  end

  for strategy <- [:atomic, :atomic_batches, :stream] do
    test "the `filter` option applies to a query input with the #{strategy} strategy" do
      Ash.bulk_create!([%{title: "keep"}, %{title: "destroy"}], Post, :create, authorize?: false)

      Ash.bulk_destroy!(Post, :destroy, %{},
        strategy: unquote(strategy),
        filter: [title: "destroy"],
        authorize?: false
      )

      assert [%{title: "keep"}] = Ash.read!(Post, authorize?: false)
    end

    test "the `filter` option applies to a list input with the #{strategy} strategy" do
      records =
        Ash.bulk_create!([%{title: "keep"}, %{title: "destroy"}], Post, :create,
          return_records?: true,
          authorize?: false
        ).records

      Ash.bulk_destroy!(records, :destroy, %{},
        resource: Post,
        strategy: unquote(strategy),
        filter: [title: "destroy"],
        authorize?: false
      )

      assert [%{title: "keep"}] = Ash.read!(Post, authorize?: false)
    end
  end

  for strategy <- [:atomic, :stream] do
    test "returns private attributes selected by default with the #{strategy} strategy" do
      Ash.bulk_create!([%{title: "title1"}], Post, :create)

      assert %Ash.BulkResult{records: [%{inserted_at: %DateTime{}}]} =
               Ash.bulk_destroy!(Post, :destroy, %{},
                 strategy: unquote(strategy),
                 return_records?: true,
                 return_errors?: true
               )
    end
  end

  test "sends notifications" do
    assert %Ash.BulkResult{records: [%{}, %{}]} =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
               return_stream?: true,
               return_records?: true
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_destroy!(:destroy, %{},
               resource: Post,
               strategy: :stream,
               notify?: true,
               return_records?: true,
               return_errors?: true
             )

    assert_received {:notification, %{data: %{title: "title1"}}}
    assert_received {:notification, %{data: %{title: "title2"}}}
  end

  test "sends notifications with stream strategy in transactions" do
    assert %Ash.BulkResult{records: [%{}, %{}]} =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], MnesiaPost, :create,
               return_stream?: true,
               return_records?: true,
               authorize?: false
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_destroy!(:destroy, %{},
               resource: MnesiaPost,
               strategy: :stream,
               allow_stream_with: :full_read,
               return_records?: true,
               notify?: true,
               return_errors?: true
             )

    assert_received {:notification,
                     %{
                       data: %{title: "title1"}
                     }}

    assert_received {:notification,
                     %{
                       data: %{title: "title2"}
                     }}
  end

  test "doesn't send notifications if not asked to" do
    assert %Ash.BulkResult{records: [%{}, %{}]} =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
               return_stream?: true,
               return_records?: true
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_destroy!(:destroy, %{},
               resource: Post,
               strategy: :stream,
               return_records?: true,
               return_errors?: true
             )

    refute_received {:notification, _}
  end

  test "notifications can be returned" do
    assert %Ash.BulkResult{records: [%{}, %{}], notifications: [%{}, %{}]} =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
               return_stream?: true,
               return_records?: true
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_destroy!(:destroy, %{},
               resource: Post,
               strategy: :stream,
               return_notifications?: true,
               return_records?: true,
               return_errors?: true
             )
  end

  test "runs changes" do
    assert %Ash.BulkResult{
             records: [
               %{title: "title1_stuff"},
               %{title: "title2_stuff"}
             ]
           } =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
               return_stream?: true,
               return_records?: true
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_destroy!(:destroy_with_change, %{},
               resource: Post,
               strategy: [:stream],
               return_records?: true,
               return_errors?: true
             )
             |> Map.update!(:records, fn records ->
               Enum.sort_by(records, & &1.title)
             end)

    assert [] = Ash.read!(Post)
  end

  test "context provided in opts is set on changesets, query context is not" do
    Ash.bulk_create!([%{title: "title1"}], Post, :create)

    Post
    |> Ash.Query.set_context(%{from_query: true})
    |> Ash.bulk_destroy!(:destroy_with_context, %{},
      context: %{from_opts: true},
      strategy: [:stream],
      return_errors?: true
    )

    assert_received {:changeset_context, context}
    assert context[:from_opts]
    refute context[:from_query]

    assert [] = Ash.read!(Post)
  end

  test "accepts arguments" do
    assert %Ash.BulkResult{
             records: [
               %{title: "title1", title2: nil},
               %{title: "title2", title2: nil}
             ]
           } =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
               return_stream?: true,
               return_records?: true
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_destroy!(:destroy_with_argument, %{a_title: "a value"},
               resource: Post,
               strategy: [:stream],
               return_records?: true,
               return_errors?: true
             )
             |> Map.update!(:records, fn records ->
               Enum.sort_by(records, & &1.title)
             end)

    assert [] = Ash.read!(Post)
  end

  test "runs validations" do
    assert_raise Ash.Error.Invalid, ~r/must not equal "can't delete"/, fn ->
      assert %Ash.BulkResult{
               records: [
                 %{title: "title1", title2: nil},
                 %{title: "title2", title2: nil}
               ]
             } =
               Ash.bulk_create!([%{title: "can't delete"}, %{title: "title2"}], Post, :create,
                 return_stream?: true,
                 return_records?: true
               )
               |> Stream.map(fn {:ok, result} ->
                 result
               end)
               |> Ash.bulk_destroy!(:destroy_with_validation, %{},
                 resource: Post,
                 return_records?: true,
                 return_errors?: true
               )
    end
  end

  test "an atomic-only validation refuses a record with the stream strategy" do
    %{records: posts} =
      Ash.bulk_create!([%{title: "allowed"}, %{title: "forbidden"}], Post, :create,
        return_records?: true,
        authorize?: false
      )

    assert %Ash.BulkResult{status: :partial_success, errors: [error]} =
             Ash.bulk_destroy(posts, :destroy_with_atomic_only_validation, %{},
               resource: Post,
               strategy: :stream,
               stop_on_error?: false,
               return_records?: true,
               return_errors?: true,
               authorize?: false
             )

    assert Exception.message(error) =~ "is not allowed"
    assert [%{title: "forbidden"}] = Ash.read!(Post, authorize?: false)
  end

  test "an atomic-only before_action? validation is an error with the stream strategy" do
    post = Ash.create!(Post, %{title: "allowed"}, authorize?: false)

    assert %Ash.BulkResult{status: :error, errors: [error]} =
             Ash.bulk_destroy([post], :destroy_with_before_action_atomic_only_validation, %{},
               resource: Post,
               strategy: :stream,
               return_errors?: true,
               authorize?: false
             )

    assert Exception.message(error) =~ "must define `validate/3`"
    assert [_] = Ash.read!(Post, authorize?: false)
  end

  test "runs after batch hooks" do
    assert %Ash.BulkResult{
             records: [
               %{title: "title1_after"},
               %{title: "title2_after"}
             ]
           } =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
               return_stream?: true,
               return_records?: true
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_destroy!(:destroy_with_after_batch, %{},
               resource: Post,
               strategy: [:atomic],
               return_records?: true,
               return_errors?: true
             )
             |> Map.update!(:records, fn records ->
               Enum.sort_by(records, & &1.title)
             end)

    assert [] = Ash.read!(Post)
  end

  test "runs after batch hooks with legacy data layers (no refs)" do
    Application.put_env(:ash, :test_bulk_index_only, true)

    try do
      assert %Ash.BulkResult{
               records: [
                 %{title: "title1_after"},
                 %{title: "title2_after"}
               ]
             } =
               Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
                 return_stream?: true,
                 return_records?: true
               )
               |> Stream.map(fn {:ok, result} ->
                 result
               end)
               |> Ash.bulk_destroy!(:destroy_with_after_batch, %{},
                 resource: Post,
                 strategy: [:atomic],
                 return_records?: true,
                 return_errors?: true
               )
               |> Map.update!(:records, fn records ->
                 Enum.sort_by(records, & &1.title)
               end)

      assert [] = Ash.read!(Post)
    after
      Application.delete_env(:ash, :test_bulk_index_only)
    end
  end

  test "will return errors on request" do
    assert %Ash.BulkResult{
             error_count: 1,
             errors: [%Ash.Error.Invalid{}]
           } =
             Ash.bulk_create!([%{title: "title1"}], Post, :create,
               return_stream?: true,
               return_records?: true
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_destroy(:destroy_with_argument, %{a_title: %{invalid: :value}},
               resource: Post,
               strategy: :stream,
               return_errors?: true
             )

    assert [_] = Ash.read!(Post)
  end

  test "runs after action hooks" do
    assert %Ash.BulkResult{
             records: [
               %{title: "title1_stuff"},
               %{title: "title2_stuff"}
             ]
           } =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
               return_stream?: true,
               return_records?: true
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_destroy!(:destroy_with_after_action, %{},
               resource: Post,
               strategy: :stream,
               return_records?: true,
               return_errors?: true
             )
             |> Map.update!(:records, fn records ->
               Enum.sort_by(records, & &1.title)
             end)

    assert [] = Ash.read!(Post)
  end

  test "runs after transaction hooks on success" do
    assert %Ash.BulkResult{
             records: [
               %{title: "title1_stuff"},
               %{title: "title2_stuff"}
             ]
           } =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
               return_stream?: true,
               return_records?: true
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_destroy!(:destroy_with_after_transaction, %{},
               strategy: :stream,
               resource: Post,
               return_records?: true,
               return_errors?: true
             )
             |> Map.update!(:records, fn records ->
               Enum.sort_by(records, & &1.title)
             end)

    assert [] = Ash.read!(Post)
  end

  test "runs after transaction hooks on failure" do
    assert %Ash.BulkResult{
             error_count: 1,
             errors: [%Ash.Error.Invalid{}]
           } =
             Ash.bulk_create!([%{title: "title1"}], Post, :create,
               return_stream?: true,
               return_records?: true
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_destroy(:destroy_with_after_transaction, %{a_title: %{invalid: :value}},
               resource: Post,
               strategy: :stream,
               return_errors?: true
             )

    assert_receive {:error, _error}
  end

  test "soft destroys" do
    assert %Ash.BulkResult{
             records: [
               %{title2: "archived"},
               %{title2: "archived"}
             ]
           } =
             Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
               return_stream?: true,
               return_records?: true
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_destroy!(:soft, %{},
               strategy: [:stream],
               resource: Post,
               return_records?: true,
               return_errors?: true
             )
             |> Map.update!(:records, fn records ->
               Enum.sort_by(records, & &1.title)
             end)
  end

  test "works with empty list without the need to define a domain" do
    assert %Ash.BulkResult{records: []} =
             Ash.bulk_destroy!([], :destroy, %{}, return_records?: true)
  end

  describe "authorization" do
    test "a policy requiring the original data is checked against each record given" do
      %Ash.BulkResult{records: [unlocked, locked]} =
        Ash.bulk_create!([%{title: "unlocked"}, %{title: "locked"}], Post, :create,
          return_records?: true,
          sorted?: true
        )

      assert %Ash.BulkResult{status: :success} =
               Ash.bulk_destroy([unlocked], :destroy_unless_locked, %{},
                 authorize?: true,
                 return_errors?: true
               )

      assert %Ash.BulkResult{status: :error, errors: [%Ash.Error.Forbidden{}]} =
               Ash.bulk_destroy([locked], :destroy_unless_locked, %{},
                 authorize?: true,
                 return_errors?: true
               )

      assert [%{title: "locked"}] = Ash.read!(Post, authorize?: false)
    end

    test "a soft destroy with a policy requiring the original data streams the query" do
      Ash.bulk_create!([%{title: "unlocked"}], Post, :create)

      assert %Ash.BulkResult{status: :success, records: [%{title2: "archived"}]} =
               Post
               |> Ash.Query.filter(title == "unlocked")
               |> Ash.bulk_destroy(:archive_unless_locked, %{},
                 strategy: [:atomic, :atomic_batches, :stream],
                 authorize?: true,
                 return_records?: true,
                 return_errors?: true
               )
    end

    test "a soft destroy with a policy requiring the original data does not skip the read policies of a query" do
      Ash.bulk_create!([%{title: "visible"}, %{title: "hidden"}], Post, :create)

      assert %Ash.BulkResult{status: :success, records: [%{title: "visible"}]} =
               Ash.bulk_destroy(Post, :archive_unless_locked, %{},
                 read_action: :read_unhidden,
                 strategy: [:atomic, :stream],
                 allow_stream_with: :full_read,
                 authorize?: true,
                 return_records?: true,
                 return_errors?: true
               )

      assert [%{title: "hidden", title2: nil}, %{title: "visible", title2: "archived"}] =
               Post |> Ash.Query.sort(:title) |> Ash.read!(authorize?: false)
    end

    test "policy success results in successes" do
      assert %Ash.BulkResult{records: [_, _], errors: []} =
               Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
                 return_stream?: true,
                 return_records?: true
               )
               |> Stream.map(fn {:ok, result} ->
                 result
               end)
               |> Ash.bulk_destroy(
                 :destroy_with_policy,
                 %{authorize?: true},
                 strategy: [:atomic_batches],
                 authorize?: true,
                 resource: Post,
                 return_records?: true,
                 return_errors?: true
               )
    end

    test "policy success results in successes with query" do
      Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
        return_records?: true
      )

      assert %Ash.BulkResult{errors: []} =
               Post
               |> Ash.Query.filter(title: [in: ["title1", "title2"]])
               |> Ash.bulk_destroy(
                 :destroy_with_policy,
                 %{authorize?: true},
                 strategy: :stream,
                 authorize?: true,
                 return_errors?: true
               )
    end

    test "policy failure results in failures" do
      assert %Ash.BulkResult{errors: [%Ash.Error.Forbidden{}], records: []} =
               Ash.bulk_create!([%{title: "title1"}, %{title: "title2"}], Post, :create,
                 return_stream?: true,
                 return_records?: true
               )
               |> Stream.map(fn {:ok, result} ->
                 result
               end)
               |> Ash.bulk_destroy(
                 :destroy_with_policy,
                 %{authorize?: false},
                 authorize?: true,
                 strategy: :atomic,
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
                 return_records?: true
               )
               |> Stream.map(fn {:ok, result} ->
                 result
               end)
               |> Ash.bulk_destroy(
                 :destroy_with_policy,
                 %{authorize?: false},
                 authorize?: true,
                 strategy: :stream,
                 resource: Post,
                 stop_on_error?: false,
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
          Post.destroy_with_policy!(post.id, %{authorize?: false})
        end
      end)
    end
  end

  test "respects filter with atomics" do
    assert %Ash.BulkResult{records: [%{title: "foo"}]} =
             Ash.bulk_create!([%{title: "foo"}, %{title: "bar"}], Post, :create,
               return_stream?: true,
               return_records?: true
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_destroy!(:destroy_with_filter, %{},
               resource: Post,
               strategy: :atomic_batches,
               return_records?: true,
               return_errors?: true
             )

    assert [%{title: "bar"}] = Ash.read!(Post)
  end

  test "respects filter with stream" do
    assert %Ash.BulkResult{records: [%{title: "foo"}]} =
             Ash.bulk_create!([%{title: "foo"}, %{title: "bar"}], Post, :create,
               return_stream?: true,
               return_records?: true
             )
             |> Stream.map(fn {:ok, result} ->
               result
             end)
             |> Ash.bulk_destroy!(:destroy_with_filter, %{},
               resource: Post,
               strategy: :stream,
               return_records?: true,
               return_errors?: true
             )

    assert [%{title: "bar"}] = Ash.read!(Post)
  end

  test "validates the passed-in action" do
    bulk_result =
      [%{title: "title1"}, %{title: "title2"}]
      |> Ash.bulk_create!(Post, :create, return_records?: true)
      |> Map.get(:records)
      |> Ash.bulk_destroy(:this_is_not_an_actual_destroy_action, %{}, return_errors?: true)

    assert bulk_result.status == :error
    assert [] != bulk_result.errors

    assert [_, _] = Ash.read!(Post)
  end

  test "skipping authorization checks is honoured" do
    posts =
      Ash.bulk_create!([%{title: "delete me"}], Post, :create, return_records?: true)
      |> Map.get(:records)

    result =
      %Ash.BulkResult{} = Ash.bulk_destroy(posts, :forbidden_destroy, %{}, authorize?: false)

    assert result.status == :success
    assert result.error_count == 0

    assert [] = Ash.read!(Post)
  end

  describe "load" do
    for strategy <- [:atomic, :stream] do
      test "reloads the destroyed records with the action's context with the #{inspect(strategy)} strategy" do
        post = Ash.create!(Post, %{title: "title"}, authorize?: false)

        assert %Ash.BulkResult{records: [post]} =
                 Post
                 |> Ash.Query.filter(id == ^post.id)
                 |> Ash.bulk_destroy!(:destroy, %{},
                   strategy: unquote(strategy),
                   context: %{caller: :value, shared: %{tag: :shared}, private: %{marked?: true}},
                   return_records?: true,
                   authorize?: false,
                   load: [:reload_context]
                 )

        assert %{caller: :value, shared: %{tag: :shared}, private: %{marked?: true}} =
                 post.reload_context

        refute Map.has_key?(post.reload_context, :bulk_destroy)
      end
    end

    test "allows loading has_many relationship" do
      post1 = Ash.create!(Post, %{title: "Post 1"})
      post2 = Ash.create!(Post, %{title: "Post 2"})

      load_query =
        Post
        |> Ash.Query.sort(title: :asc)
        |> Ash.Query.select([:title])

      assert %Ash.BulkResult{records: [author]} =
               Author
               |> Ash.Changeset.for_create(:create, %{name: "Author"})
               |> Ash.Changeset.manage_relationship(:posts, [post2, post1],
                 type: :append_and_remove
               )
               |> Ash.create!()
               |> List.wrap()
               |> Ash.bulk_destroy!(:destroy, %{},
                 resource: Author,
                 return_records?: true,
                 load: [posts: load_query]
               )

      assert [%Post{title: "Post 1"}, %Post{title: "Post 2"}] = author.posts
    end

    test "allows loading many_to_many relationship" do
      related_post1 = Ash.create!(Post, %{title: "Related 1"})
      related_post2 = Ash.create!(Post, %{title: "Related 2"})

      load_query =
        Post
        |> Ash.Query.sort(title: :asc)
        |> Ash.Query.select([:title])

      assert %Ash.BulkResult{records: [post]} =
               Post
               |> Ash.Changeset.for_create(:create, %{title: "Title"})
               |> Ash.Changeset.manage_relationship(
                 :related_posts,
                 [related_post2, related_post1],
                 type: :append_and_remove
               )
               |> Ash.create!()
               |> List.wrap()
               |> Ash.bulk_destroy!(:destroy, %{},
                 resource: Post,
                 return_records?: true,
                 load: [related_posts: load_query]
               )

      assert [%Post{title: "Related 1"}, %Post{title: "Related 2"}] = post.related_posts
    end

    test "loads aggregates and calculations before destroying when streaming" do
      post = Ash.create!(Post, %{title: "Post"})

      author =
        Author
        |> Ash.Changeset.for_create(:create, %{name: "Author"})
        |> Ash.Changeset.manage_relationship(:posts, [post], type: :append_and_remove)
        |> Ash.create!()

      assert %Ash.BulkResult{records: [author]} =
               Ash.bulk_destroy!([author], :destroy, %{},
                 resource: Author,
                 strategy: :stream,
                 return_records?: true,
                 load: [:post_count, :has_posts?]
               )

      assert author.post_count == 1
      assert author.has_posts?
    end

    test "warns when loading aggregates with an atomic strategy" do
      for strategy <- [:atomic, :atomic_batches] do
        Ash.create!(Author, %{name: "Author"})

        log =
          capture_log(fn ->
            Ash.bulk_destroy!(Author, :destroy, %{},
              strategy: strategy,
              return_records?: true,
              load: [:post_count]
            )
          end)

        assert log =~ ":post_count"
      end
    end
  end

  describe "nested bulk operations" do
    setup do
      posts =
        Ash.bulk_create!(
          [%{title: "setup1"}, %{title: "setup2"}, %{title: "setup3"}],
          Post,
          :create,
          return_stream?: true,
          return_records?: true,
          authorize?: false
        )
        |> Enum.map(fn {:ok, result} -> result end)

      {:ok, %{posts: posts}}
    end

    test "supports bulk_create in after_action callbacks", %{posts: posts} do
      post_to_destroy = List.first(posts)

      assert %Ash.BulkResult{} =
               Ash.bulk_destroy!([post_to_destroy], :destroy_with_nested_bulk_create, %{},
                 notify?: true,
                 return_records?: false,
                 authorize?: false,
                 strategy: [:stream]
               )
    end

    test "supports bulk_update in after_action callbacks", %{posts: posts} do
      post_to_destroy = List.first(posts)

      assert %Ash.BulkResult{} =
               Ash.bulk_destroy!([post_to_destroy], :destroy_with_nested_bulk_update, %{},
                 notify?: true,
                 return_records?: false,
                 authorize?: false,
                 strategy: [:stream]
               )
    end

    test "supports bulk_destroy in after_action callbacks", %{posts: posts} do
      [post_to_destroy | _] = posts

      assert %Ash.BulkResult{} =
               Ash.bulk_destroy!([post_to_destroy], :destroy_with_nested_bulk_destroy, %{},
                 notify?: true,
                 return_records?: false,
                 authorize?: false,
                 strategy: [:stream]
               )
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

    defp create_posts_with_author(author, count \\ 5) do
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
      posts = create_posts_with_author(author)

      assert %Ash.BulkResult{} =
               Ash.bulk_destroy!(posts, :destroy, %{},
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
      posts = create_posts_with_author(author)

      result =
        Ash.bulk_destroy!(posts, :destroy, %{},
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
      posts = create_posts_with_author(author)
      post_ids = Enum.map(posts, & &1.id)

      assert %Ash.BulkResult{} =
               Post
               |> Ash.Query.filter(id in ^post_ids)
               |> Ash.bulk_destroy!(:destroy, %{},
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
      posts = create_posts_with_author(author)
      post_ids = Enum.map(posts, & &1.id)

      result =
        Post
        |> Ash.Query.filter(id in ^post_ids)
        |> Ash.bulk_destroy!(:destroy, %{},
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
      posts = create_posts_with_author(author)

      assert %Ash.BulkResult{} =
               Ash.bulk_destroy!(posts, :destroy, %{},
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
      posts = create_posts_with_author(author)

      result =
        Ash.bulk_destroy!(posts, :destroy, %{},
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
      posts = create_posts_with_author(author)

      assert %Ash.BulkResult{records: nil} =
               Ash.bulk_destroy!(posts, :destroy, %{},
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
      posts = create_posts_with_author(author)

      result =
        Ash.bulk_destroy!(posts, :destroy, %{},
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

    test "notification data preserves all attributes regardless of select option", %{
      author: author
    } do
      posts = create_posts_with_author(author)

      result =
        Ash.bulk_destroy!(posts, :destroy, %{},
          strategy: [:stream],
          batch_size: 2,
          return_notifications?: true,
          return_records?: true,
          authorize?: false,
          select: [:id]
        )

      assert length(result.notifications) == 5

      for notification <- result.notifications do
        # Notification data should have all attributes, not just the ones in select
        refute match?(%Ash.NotLoaded{}, notification.data.title),
               "Expected title to be loaded in notification data, got #{inspect(notification.data.title)}"

        refute match?(%Ash.NotLoaded{}, notification.data.author_id),
               "Expected author_id to be loaded in notification data, got #{inspect(notification.data.author_id)}"
      end

      # But returned records should respect the select option
      for record <- result.records do
        assert match?(%Ash.NotLoaded{}, record.title),
               "Expected title to be NotLoaded in returned records when select: [:id], got #{inspect(record.title)}"
      end
    end

    defp create_posts_for_partial_success_destroy(author) do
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
      posts = create_posts_for_partial_success_destroy(author)

      result =
        Ash.bulk_destroy(posts, :destroy_with_conditional_after_action_error, %{},
          strategy: [:stream],
          batch_size: 2,
          notify?: true,
          return_errors?: true,
          authorize?: false,
          load: [:author]
        )

      assert result.status == :partial_success
      assert result.error_count == 1

      for _ <- 1..3 do
        assert_received {:notification, notification}
        assert %Author{name: "Test Author"} = notification.data.author
      end

      refute_received {:notification, _}
    end

    test "partial success with after_action failure and return_notifications?: true", %{
      author: author
    } do
      posts = create_posts_for_partial_success_destroy(author)

      result =
        Ash.bulk_destroy(posts, :destroy_with_conditional_after_action_error, %{},
          strategy: [:stream],
          batch_size: 2,
          return_notifications?: true,
          return_errors?: true,
          authorize?: false,
          load: [:author]
        )

      assert result.status == :partial_success
      assert result.error_count == 1
      assert length(result.notifications) == 3

      for notification <- result.notifications do
        assert %Author{name: "Test Author"} = notification.data.author
      end
    end

    test "partial success with strategy [:atomic] and notify?: true", %{author: author} do
      posts = create_posts_for_partial_success_destroy(author)
      post_ids = Enum.map(posts, & &1.id)

      result =
        Post
        |> Ash.Query.filter(id in ^post_ids)
        |> Ash.bulk_destroy(:destroy_with_conditional_after_action_error, %{},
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
      posts = create_posts_for_partial_success_destroy(author)
      post_ids = Enum.map(posts, & &1.id)

      result =
        Post
        |> Ash.Query.filter(id in ^post_ids)
        |> Ash.bulk_destroy(:destroy_with_conditional_after_action_error, %{},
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
      posts = create_posts_for_partial_success_destroy(author)

      result =
        Ash.bulk_destroy(posts, :destroy_with_conditional_after_action_error, %{},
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
      posts = create_posts_for_partial_success_destroy(author)

      result =
        Ash.bulk_destroy(posts, :destroy_with_conditional_after_action_error, %{},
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

  describe "bulk_destroy global validation ordering" do
    test "succeeds when global change sets status that passes validation" do
      post =
        PostWithBulkValidationOrdering
        |> Ash.Changeset.for_create(:create, %{title: "good"})
        |> Ash.create!()

      assert %Ash.BulkResult{status: :success} =
               Ash.bulk_destroy(
                 [post],
                 :destroy,
                 %{},
                 resource: PostWithBulkValidationOrdering,
                 return_errors?: true,
                 strategy: :stream,
                 authorize?: false
               )
    end

    test "global validation rejects with correct error" do
      post =
        PostWithBulkValidationOrdering
        |> Ash.Changeset.for_create(:create, %{title: "bad"})
        |> Ash.create!()

      assert %Ash.BulkResult{status: :error, errors: [error]} =
               Ash.bulk_destroy(
                 [post],
                 :destroy,
                 %{},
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

    test "keyword errors on arguments become InvalidArgument" do
      post =
        PostWithBulkValidationOrdering
        |> Ash.Changeset.for_create(:create, %{title: "good"})
        |> Ash.create!()

      assert %Ash.BulkResult{status: :error, errors: [error]} =
               Ash.bulk_destroy(
                 [post],
                 :destroy_with_code_argument,
                 %{code: "bad"},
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
  end

  describe "read_action option" do
    test "bulk_destroy respects read_action option when query is not pre-validated" do
      StrictPost
      |> Ash.Changeset.for_create(:create, %{title: "test"})
      |> Ash.create!(authorize?: false)

      # Build a query without __validated_for_action__ (as AshGraphql does via do_filter)
      query = Ash.Query.do_filter(StrictPost, %{title: "test"})

      # Primary :read is forbidden under strict access type,
      # but :read_for_destroy is authorized
      assert %Ash.BulkResult{status: :success} =
               Ash.bulk_destroy(query, :destroy_with_read_action, %{},
                 read_action: :read_for_destroy,
                 authorize?: true,
                 return_errors?: true
               )
    end

    test "streams instead of using atomic batches when the read action adds hooks" do
      Ash.bulk_create!([%{title: "soft"}, %{title: "hard"}], Post, :create)

      assert %Ash.BulkResult{status: :success, records: [%{title2: "archived"}]} =
               Post
               |> Ash.Query.filter(title == "soft")
               |> Ash.bulk_destroy(:archive_unless_locked, %{},
                 read_action: :read_with_before_action,
                 strategy: [:atomic, :atomic_batches, :stream],
                 return_records?: true,
                 return_errors?: true
               )

      assert %Ash.BulkResult{status: :success} =
               Post
               |> Ash.Query.filter(title == "hard")
               |> Ash.bulk_destroy(:destroy, %{},
                 read_action: :read_with_before_action,
                 strategy: [:atomic, :atomic_batches, :stream],
                 return_errors?: true
               )

      assert [%{title: "soft"}] = Ash.read!(Post)
    end

    test "bulk_destroy fails when read_action is not specified and primary read is forbidden" do
      StrictPost
      |> Ash.Changeset.for_create(:create, %{title: "test"})
      |> Ash.create!(authorize?: false)

      query = Ash.Query.do_filter(StrictPost, %{title: "test"})

      # Without read_action, bulk_destroy should use the primary :read action
      # which is forbidden under strict access type
      assert %Ash.BulkResult{status: :error} =
               Ash.bulk_destroy(query, :destroy_with_read_action, %{},
                 authorize?: true,
                 return_errors?: true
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

      destroy :archive do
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
        Ash.bulk_destroy!([record], :archive, %{"internal_reason" => "ATTACKER_CONTROLLED"},
          strategy: [:stream],
          return_records?: true
        )

      [destroyed] = result.records
      refute destroyed.audit_note == "ATTACKER_CONTROLLED"
    end

    test "can still be set server-side via :private_arguments" do
      record =
        PrivateArgResource
        |> Ash.Changeset.for_create(:create, %{audit_note: "original"})
        |> Ash.create!()

      result =
        Ash.bulk_destroy!([record], :archive, %{},
          strategy: [:stream],
          private_arguments: %{internal_reason: "SERVER_SET"},
          return_records?: true
        )

      [destroyed] = result.records
      assert destroyed.audit_note == "SERVER_SET"
    end
  end
end
