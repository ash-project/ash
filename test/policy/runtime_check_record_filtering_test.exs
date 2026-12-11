# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Policy.RuntimeCheckRecordFilteringTest do
  @moduledoc false
  # The update and destroy tests use Mnesia, which is global.
  use ExUnit.Case, async: false
  use Mimic

  import ExUnit.CaptureLog

  defmodule AllowedOnlyCheck do
    @moduledoc false
    use Ash.Policy.Check

    def describe(_), do: "record is allowed"

    def strict_check(_actor, _context, _opts), do: {:ok, :unknown}

    def check(_actor, records, _context, _opts) do
      Enum.filter(records, & &1.allowed)
    end
  end

  defmodule Record do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, :destroy, create: :*, update: :*])
    end

    policies do
      policy action_type([:create, :update, :destroy]) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        authorize_if(AllowedOnlyCheck)
      end
    end

    code_interface do
      define(:destroy_record, action: :destroy)
    end
  end

  # The rule of `Record`, on an attribute that a read does not select by default.
  defmodule NotSelectedByDefaultRecord do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)

      attribute(:allowed, :boolean,
        allow_nil?: false,
        public?: true,
        select_by_default?: false
      )
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        authorize_if(AllowedOnlyCheck)
      end
    end
  end

  defmodule DeniedOnlyCheck do
    @moduledoc false
    use Ash.Policy.Check

    def describe(_), do: "record is denied"

    def strict_check(_actor, _context, _opts), do: {:ok, :unknown}

    def check(_actor, records, _context, _opts) do
      Enum.reject(records, & &1.allowed)
    end
  end

  # The rule of `Record`, written as a check that must be false.
  defmodule ForbidIfRecord do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        forbid_if(DeniedOnlyCheck)
        authorize_if(always())
      end
    end
  end

  # Two filter checks that every record must meet, in one runtime policy.
  defmodule TwoFiltersRecord do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
      attribute(:shown, :boolean, allow_nil?: false, default: true, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        forbid_unless(expr(shown == true))
        authorize_if(expr(allowed == true))
      end
    end
  end

  # Two filter policies next to a policy that needs a runtime check.
  defmodule TwoFiltersAndRuntime do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
      attribute(:visible, :boolean, allow_nil?: false, public?: true)
      attribute(:published, :boolean, allow_nil?: false, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        authorize_if(expr(visible == true))
      end

      policy action_type(:read) do
        authorize_if(expr(published == true))
      end

      policy action_type(:read) do
        access_type(:runtime)
        authorize_if(AllowedOnlyCheck)
      end
    end
  end

  # The rule of `Record`, written with `authorize_unless`.
  defmodule AuthorizeUnlessRecord do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        authorize_unless(DeniedOnlyCheck)
      end
    end
  end

  defmodule NeverCheck do
    @moduledoc false
    use Ash.Policy.Check

    def describe(_), do: "never, decided against the records"

    def strict_check(_actor, _context, _opts), do: {:ok, :unknown}

    def check(_actor, _records, _context, _opts), do: []
  end

  # The rule of `Record`, as an expression a runtime policy leaves to the records.
  defmodule ExprUnlessRecord do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        authorize_if(NeverCheck)
        authorize_unless(expr(allowed == false))
      end
    end
  end

  # The rule of `ForbidIfRecord`, on update and destroy, which need a transaction.
  defmodule MnesiaRecord do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Mnesia,
      authorizers: [Ash.Policy.Authorizer]

    attributes do
      uuid_primary_key(:id)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
      attribute(:body, :string, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, :destroy, create: :*, update: [:body]])
    end

    policies do
      policy action_type([:read, :create]) do
        authorize_if(always())
      end

      policy action_type([:update, :destroy]) do
        access_type(:runtime)
        forbid_if(DeniedOnlyCheck)
        authorize_if(always())
      end
    end
  end

  # A grant to read a document, in the tenant it was written in.
  defmodule TenantGrant do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    multitenancy do
      strategy(:attribute)
      attribute(:org_id)
      global?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:org_id, :string, public?: true)
      attribute(:doc_id, :uuid, public?: true)
      attribute(:user_id, :string, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end
  end

  # Two filter checks, either of which allows a record, in one runtime policy. One of them
  # looks at related records of the tenant.
  defmodule TenantDoc do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    multitenancy do
      strategy(:attribute)
      attribute(:org_id)
      global?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:org_id, :string, public?: true)
      attribute(:owner_id, :string, public?: true)
    end

    relationships do
      has_many(:grants, TenantGrant, destination_attribute: :doc_id, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])

      read :all_tenants do
        multitenancy(:bypass)
      end
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        authorize_if(expr(owner_id == ^actor(:id)))
        authorize_if(expr(exists(grants, user_id == ^actor(:id))))
      end
    end
  end

  # The same policy shape on a temporal resource.
  defmodule VersionedDoc do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    temporal do
      strategy(:context)
      attribute(:valid_at)
    end

    attributes do
      attribute(:id, :integer, primary_key?: true, allow_nil?: false, public?: true)
      attribute(:body, :string, public?: true)
      attribute(:owner_id, :string, public?: true)
      attribute(:shown, :boolean, default: false, public?: true)

      attribute(:valid_at, Ash.Type.Range,
        allow_nil?: false,
        constraints: [
          inner_type: :datetime,
          inner_constraints: [precision: :second],
          lower: [inclusive?: true],
          upper: [inclusive?: false]
        ]
      )
    end

    actions do
      defaults([:read])

      create :create do
        primary?(true)
        accept([:id, :body, :owner_id, :shown])
      end

      update :update do
        primary?(true)
        accept([:body, :shown])
      end
    end

    policies do
      policy action_type([:create, :update]) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        authorize_if(expr(owner_id == ^actor(:id)))
        authorize_if(expr(shown == true))
      end
    end
  end

  # A post and its tags, joined by join records that carry the rule of `Record`: as a check
  # decided against the join records (`RuntimePostTag`), or as a filter (`FilterPostTag`).
  defmodule Tag do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:name, :string, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end
  end

  # A tag whose read check is decided against the records.
  defmodule RuntimeTag do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:name, :string, public?: true)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        authorize_if(AllowedOnlyCheck)
      end
    end
  end

  defmodule RuntimePostTag do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      attribute(:post_id, :uuid, primary_key?: true, allow_nil?: false, public?: true)
      attribute(:tag_id, :uuid, primary_key?: true, allow_nil?: false, public?: true)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
    end

    relationships do
      belongs_to(:tag, Tag, source_attribute: :tag_id, define_attribute?: false)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        authorize_if(AllowedOnlyCheck)
      end
    end
  end

  defmodule FilterPostTag do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      attribute(:post_id, :uuid, primary_key?: true, allow_nil?: false, public?: true)
      attribute(:tag_id, :uuid, primary_key?: true, allow_nil?: false, public?: true)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
    end

    relationships do
      belongs_to(:tag, Tag, source_attribute: :tag_id, define_attribute?: false)

      # With a sort, a has_one reads its destination per parent: the last step of a through
      # path over it is a lateral join step on the destination.
      has_one(:runtime_tag, RuntimeTag,
        source_attribute: :tag_id,
        destination_attribute: :id,
        sort: [name: :asc]
      )
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        authorize_if(expr(allowed == true))
      end
    end
  end

  defmodule Post do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end

    relationships do
      many_to_many(:runtime_tags, Tag,
        through: RuntimePostTag,
        source_attribute_on_join_resource: :post_id,
        destination_attribute_on_join_resource: :tag_id
      )

      has_many(:runtime_post_tags, RuntimePostTag, destination_attribute: :post_id)
      has_many(:runtime_tags_through, Tag, through: [:runtime_post_tags, :tag])

      many_to_many(:filter_tags, Tag,
        through: FilterPostTag,
        source_attribute_on_join_resource: :post_id,
        destination_attribute_on_join_resource: :tag_id
      )

      has_many(:filter_post_tags, FilterPostTag, destination_attribute: :post_id)
      has_many(:filter_tags_through, Tag, through: [:filter_post_tags, :tag])

      has_many(:runtime_destination_tags_through, RuntimeTag,
        through: [:filter_post_tags, :runtime_tag]
      )
    end
  end

  defmodule EveryRecordCheck do
    @moduledoc false
    use Ash.Policy.Check

    def describe(_), do: "always, decided against the records"

    def strict_check(_actor, _context, _opts), do: {:ok, :unknown}

    def check(_actor, records, _context, _opts), do: records
  end

  defmodule OwnedByActor do
    @moduledoc false
    use Ash.Resource.Calculation

    def load(_query, _opts, _context), do: [:owner_id]

    def calculate(records, _opts, %{actor: actor}) do
      Enum.map(records, &(not is_nil(actor) and &1.owner_id == actor.id))
    end
  end

  # Its primary read action needs an argument, so a read through it without one fails.
  defmodule ArgumentNote do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:owner_id, :string, public?: true)
    end

    actions do
      default_accept(:*)
      defaults(create: :*)

      read :read do
        primary?(true)
        argument(:required_thing, :string, allow_nil?: false)
      end

      read(:own_runtime)
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action(:own_runtime) do
        access_type(:runtime)
        forbid_unless(EveryRecordCheck)
        authorize_if(expr(owner_id == ^actor(:id)))
      end
    end
  end

  # Filter checks on calculations that depend on the actor or on the context of the action,
  # which a runtime check before them leaves to be decided against the records.
  defmodule ActorNote do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
      transaction_group(:actor_note)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:owner_id, :string, public?: true)
      attribute(:org, :string, public?: true)
      attribute(:title, :string, public?: true)
    end

    calculations do
      calculate(
        :hidden_from_actor?,
        :boolean,
        expr(not is_nil(^actor(:id)) and owner_id != ^actor(:id))
      )

      calculate(:owned_by_actor?, :boolean, expr(owner_id == ^actor(:id)))
      calculate(:owned_by_actor_module?, :boolean, OwnedByActor)
      calculate(:in_context_org?, :boolean, expr(org == ^context(:org)))
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])

      read(:forbid_others)
      read(:forbid_others_runtime)
      read(:authorize_own_runtime)
      read(:authorize_own_module_runtime)
      read(:authorize_unless_others_runtime)
      read(:context_org_runtime)

      update :update_runtime do
        accept([:title])
        require_atomic?(false)
      end

      update :retitle_runtime do
        accept([:title])
        require_atomic?(false)
      end
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action(:read) do
        authorize_if(always())
      end

      policy action(:forbid_others) do
        authorize_if(NeverCheck)
        forbid_if(expr(hidden_from_actor? == true))
        authorize_if(always())
      end

      policy action([:forbid_others_runtime, :update_runtime]) do
        access_type(:runtime)
        authorize_if(NeverCheck)
        forbid_if(expr(hidden_from_actor? == true))
        authorize_if(always())
      end

      policy action(:authorize_own_runtime) do
        access_type(:runtime)
        forbid_unless(EveryRecordCheck)
        authorize_if(expr(owned_by_actor? == true))
      end

      policy action(:authorize_own_module_runtime) do
        access_type(:runtime)
        forbid_unless(EveryRecordCheck)
        authorize_if(expr(owned_by_actor_module? == true))
      end

      policy action(:authorize_unless_others_runtime) do
        access_type(:runtime)
        authorize_if(NeverCheck)
        authorize_unless(expr(hidden_from_actor? == true))
      end

      policy action(:context_org_runtime) do
        access_type(:runtime)
        forbid_unless(EveryRecordCheck)
        authorize_if(expr(in_context_org? == true))
      end

      # A title may not be changed to the name of the org of the note.
      policy action(:retitle_runtime) do
        access_type(:runtime)
        authorize_if(NeverCheck)
        forbid_if(expr(^atomic_ref(:title) == org))
        authorize_if(always())
      end
    end
  end

  # `TenantDoc`, with a check run against the records instead of its filter checks.
  defmodule TenantAllowedRecord do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    multitenancy do
      strategy(:attribute)
      attribute(:org_id)
      global?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:org_id, :string, public?: true)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])

      read :all_tenants do
        multitenancy(:bypass)
      end
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        authorize_if(AllowedOnlyCheck)
      end
    end
  end

  # A temporal resource whose updates are authorized against the version they change.
  defmodule VersionedOwnedDoc do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
      transaction_group(:versioned_owned_doc)
    end

    temporal do
      strategy(:context)
      attribute(:valid_at)
    end

    attributes do
      attribute(:id, :integer, primary_key?: true, allow_nil?: false, public?: true)
      attribute(:owner_id, :string, public?: true)
      attribute(:body, :string, public?: true)

      attribute(:valid_at, Ash.Type.Range,
        allow_nil?: false,
        constraints: [
          inner_type: :datetime,
          inner_constraints: [precision: :second],
          lower: [inclusive?: true],
          upper: [inclusive?: false]
        ]
      )
    end

    actions do
      defaults([:read])

      create :create do
        primary?(true)
        accept([:id, :owner_id, :body])
      end

      update :update do
        primary?(true)
        accept([:owner_id, :body])
        require_atomic?(false)
      end

      update :edit do
        accept([:body])
        require_atomic?(false)
      end

      update :edit_runtime do
        accept([:body])
        require_atomic?(false)
      end
    end

    policies do
      policy action([:read, :create, :update]) do
        authorize_if(always())
      end

      policy action(:edit) do
        authorize_if(NeverCheck)
        forbid_if(expr(owner_id != ^actor(:id)))
        authorize_if(always())
      end

      policy action(:edit_runtime) do
        access_type(:runtime)
        authorize_if(NeverCheck)
        forbid_if(expr(owner_id != ^actor(:id)))
        authorize_if(always())
      end
    end
  end

  # `TenantAllowedRecord`'s check, in a domain that requires authorization.
  defmodule AlwaysAuthorizedRecord do
    @moduledoc false
    use Ash.Resource,
      domain: Ash.Test.Policy.RuntimeCheckRecordFilteringTest.AlwaysAuthorizeDomain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key(:id)
      attribute(:allowed, :boolean, allow_nil?: false, public?: true)
    end

    actions do
      default_accept(:*)
      defaults([:read, create: :*])
    end

    policies do
      policy action_type(:create) do
        authorize_if(always())
      end

      policy action_type(:read) do
        access_type(:runtime)
        authorize_if(AllowedOnlyCheck)
      end
    end
  end

  defmodule AlwaysAuthorizeDomain do
    @moduledoc false
    use Ash.Domain

    authorization do
      authorize(:always)
    end

    resources do
      resource(AlwaysAuthorizedRecord)
    end
  end

  defmodule Domain do
    @moduledoc false
    use Ash.Domain

    resources do
      resource(Tag)
      resource(RuntimeTag)
      resource(RuntimePostTag)
      resource(FilterPostTag)
      resource(Post)
      resource(ActorNote)
      resource(ArgumentNote)
      resource(TenantAllowedRecord)
      resource(VersionedOwnedDoc)
      resource(NotSelectedByDefaultRecord)
      resource(TenantGrant)
      resource(TenantDoc)
      resource(VersionedDoc)
      resource(Record)
      resource(ForbidIfRecord)
      resource(TwoFiltersRecord)
      resource(TwoFiltersAndRuntime)
      resource(AuthorizeUnlessRecord)
      resource(ExprUnlessRecord)
      resource(MnesiaRecord)
    end
  end

  test "a runtime read check filters every denied record, not just the first" do
    allowed =
      Record |> Ash.Changeset.for_create(:create, %{allowed: true}) |> Ash.create!()

    for _ <- 1..3 do
      Record |> Ash.Changeset.for_create(:create, %{allowed: false}) |> Ash.create!()
    end

    assert {:ok, records} = Ash.read(Record, authorize?: true)
    assert Enum.map(records, & &1.id) == [allowed.id]
  end

  test "a runtime read check that must be false keeps the records it is false for" do
    allowed =
      ForbidIfRecord |> Ash.Changeset.for_create(:create, %{allowed: true}) |> Ash.create!()

    for _ <- 1..3 do
      ForbidIfRecord |> Ash.Changeset.for_create(:create, %{allowed: false}) |> Ash.create!()
    end

    assert {:ok, records} = Ash.read(ForbidIfRecord, authorize?: true)
    assert Enum.map(records, & &1.id) == [allowed.id]
  end

  test "a runtime policy with two filter checks applies both" do
    # A read that does not end grows without bound, so it is stopped early.
    Process.flag(:max_heap_size, %{size: 20_000_000, kill: true, error_logger: false})

    create = &(TwoFiltersRecord |> Ash.Changeset.for_create(:create, &1) |> Ash.create!())
    allowed = create.(%{allowed: true})
    create.(%{allowed: true, shown: false})
    create.(%{allowed: false})

    assert {:ok, records} = Ash.read(TwoFiltersRecord, authorize?: true)
    assert Enum.map(records, & &1.id) == [allowed.id]
  end

  @tag timeout: 10_000
  test "two filter policies next to a runtime check apply both filters and the check" do
    create = fn attrs ->
      TwoFiltersAndRuntime |> Ash.Changeset.for_create(:create, attrs) |> Ash.create!()
    end

    allowed = create.(%{allowed: true, visible: true, published: true})
    create.(%{allowed: false, visible: true, published: true})
    create.(%{allowed: true, visible: false, published: true})
    create.(%{allowed: true, visible: true, published: false})

    assert {:ok, records} = Ash.read(TwoFiltersAndRuntime, authorize?: true)
    assert Enum.map(records, & &1.id) == [allowed.id]
  end

  defp create_allowed_and_denied(resource) do
    allowed = resource |> Ash.Changeset.for_create(:create, %{allowed: true}) |> Ash.create!()
    denied = resource |> Ash.Changeset.for_create(:create, %{allowed: false}) |> Ash.create!()
    %{allowed: allowed, denied: denied}
  end

  test "authorize_unless a runtime check keeps the records it is false for" do
    %{allowed: allowed} = create_allowed_and_denied(AuthorizeUnlessRecord)

    assert {:ok, records} = Ash.read(AuthorizeUnlessRecord, authorize?: true)
    assert Enum.map(records, & &1.id) == [allowed.id]
  end

  test "authorize_unless an expression a runtime policy leaves to the records keeps the records it is false for" do
    %{allowed: allowed} = create_allowed_and_denied(ExprUnlessRecord)

    assert {:ok, records} = Ash.read(ExprUnlessRecord, authorize?: true)
    assert Enum.map(records, & &1.id) == [allowed.id]
  end

  for resource <- [Record, ForbidIfRecord] do
    test "#{inspect(resource)}: a runtime check is given the attributes the read did not select" do
      resource = unquote(resource)
      %{allowed: allowed} = create_allowed_and_denied(resource)

      assert {:ok, records} =
               resource |> Ash.Query.select([:id]) |> Ash.read(authorize?: true)

      assert Enum.map(records, & &1.id) == [allowed.id]
      assert [%Ash.NotLoaded{}] = Enum.map(records, & &1.allowed)
    end
  end

  test "a runtime check is given the attributes that are not selected by default" do
    %{allowed: allowed, denied: denied} = create_allowed_and_denied(NotSelectedByDefaultRecord)

    assert {:ok, records} = Ash.read(NotSelectedByDefaultRecord, authorize?: true)
    assert Enum.map(records, & &1.id) == [allowed.id]
    assert [%Ash.NotLoaded{}] = Enum.map(records, & &1.allowed)

    assert {:ok, records} =
             NotSelectedByDefaultRecord |> Ash.Query.select([:id]) |> Ash.read(authorize?: true)

    assert Enum.map(records, & &1.id) == [allowed.id]

    assert {:error, %Ash.Error.Invalid{errors: [%Ash.Error.Query.NotFound{}]}} =
             Ash.get(NotSelectedByDefaultRecord, denied.id, authorize?: true)
  end

  test "a query with a runtime read check is only turned into a data layer query by a caller that runs the check" do
    assert {:ok, true, query} =
             Record
             |> Ash.Query.for_read(:read)
             |> Ash.can(nil, alter_source?: true, run_queries?: false, maybe_is: false)

    assert [_] = query.authorize_results

    assert {:error, %Ash.Error.Framework.AssumptionFailed{}} = Ash.Query.data_layer_query(query)
    assert {:ok, _} = Ash.Query.data_layer_query(query, run_authorize_results?: true)
  end

  describe "a filter check that is decided against the records" do
    test "looks at the related records of the tenant of the read only" do
      doc = Ash.create!(TenantDoc, %{owner_id: "owner"}, tenant: "org_a", authorize?: false)

      Ash.create!(TenantGrant, %{doc_id: doc.id, user_id: "other"}, tenant: "org_b")

      assert [] = Ash.read!(TenantDoc, actor: %{id: "other"}, tenant: "org_a")

      Ash.create!(TenantGrant, %{doc_id: doc.id, user_id: "other"}, tenant: "org_a")

      assert [%{id: id}] = Ash.read!(TenantDoc, actor: %{id: "other"}, tenant: "org_a")
      assert id == doc.id
    end

    test "reads the records of every tenant for an action that bypasses multitenancy" do
      Ash.create!(TenantDoc, %{owner_id: "owner"}, tenant: "org_a", authorize?: false)
      Ash.create!(TenantDoc, %{owner_id: "owner"}, tenant: "org_b", authorize?: false)

      assert [_, _] =
               Ash.read!(TenantDoc, action: :all_tenants, actor: %{id: "owner"}, tenant: "org_a")
    end

    test "is decided on the version of the records that a read as of a point in time returns" do
      on_exit(fn -> Ash.DataLayer.Ets.stop(VersionedDoc) end)

      hidden_then_shown =
        Ash.create!(VersionedDoc, %{id: 1, body: "hidden", owner_id: "owner"},
          as_of: ~U[2020-06-01 00:00:00Z],
          authorize?: false
        )

      Ash.update!(hidden_then_shown, %{body: "shown", shown: true},
        as_of: ~U[2021-06-01 00:00:00Z],
        authorize?: false
      )

      shown_then_hidden =
        Ash.create!(VersionedDoc, %{id: 2, body: "shown", owner_id: "owner", shown: true},
          as_of: ~U[2020-06-01 00:00:00Z],
          authorize?: false
        )

      Ash.update!(shown_then_hidden, %{body: "hidden", shown: false},
        as_of: ~U[2021-06-01 00:00:00Z],
        authorize?: false
      )

      assert [%{id: 2, body: "shown"}] =
               VersionedDoc
               |> Ash.Query.as_of(~U[2020-09-01 00:00:00Z])
               |> Ash.read!(actor: %{id: "other"})

      assert [%{id: 1, body: "shown"}] = Ash.read!(VersionedDoc, actor: %{id: "other"})
    end

    # The action bypasses multitenancy, so the records come from every tenant.
    test "is given the attributes the read did not select, for records of every tenant" do
      allowed = Ash.create!(TenantAllowedRecord, %{allowed: true}, tenant: "org_a")
      Ash.create!(TenantAllowedRecord, %{allowed: false}, tenant: "org_b")

      assert [%{id: id}] =
               TenantAllowedRecord
               |> Ash.Query.select([:id])
               |> Ash.read!(action: :all_tenants, tenant: "org_a")

      assert id == allowed.id
    end

    test "is decided on the version of the record that an update as of a point in time changes" do
      on_exit(fn -> Ash.DataLayer.Ets.stop(VersionedOwnedDoc) end)

      doc =
        Ash.create!(VersionedOwnedDoc, %{id: 1, owner_id: "bob", body: "bob's"},
          as_of: ~U[2020-06-01 00:00:00Z]
        )

      Ash.update!(doc, %{owner_id: "alice", body: "alice's"}, as_of: ~U[2021-06-01 00:00:00Z])

      bobs_version =
        VersionedOwnedDoc
        |> Ash.Query.as_of(~U[2020-09-01 00:00:00Z])
        |> Ash.read_one!()

      for action <- [:edit, :edit_runtime] do
        assert {:error, %Ash.Error.Forbidden{}} =
                 Ash.update(bobs_version, %{body: "changed"},
                   action: action,
                   actor: %{id: "alice"},
                   as_of: ~U[2020-09-01 00:00:00Z]
                 )
      end
    end
  end

  describe "a check decided against the records, in a domain that requires authorization" do
    test "is given the attributes the read did not select" do
      allowed = Ash.create!(AlwaysAuthorizedRecord, %{allowed: true})
      Ash.create!(AlwaysAuthorizedRecord, %{allowed: false})

      assert [%{id: id}] =
               AlwaysAuthorizedRecord
               |> Ash.Query.select([:id])
               |> Ash.read!()

      assert id == allowed.id
    end
  end

  describe "a filter check decided against the records" do
    test "is not decided through the primary read action, which needs an argument" do
      alices = Ash.create!(ArgumentNote, %{owner_id: "alice"})
      Ash.create!(ArgumentNote, %{owner_id: "bob"})

      assert [%{id: id}] =
               ArgumentNote
               |> Ash.Query.for_read(:own_runtime, %{}, actor: %{id: "alice"})
               |> Ash.read!()

      assert id == alices.id
    end
  end

  describe "a filter check that is decided against the records, on a calculation" do
    setup do
      alice_note =
        Ash.create!(ActorNote, %{owner_id: "alice", org: "org_a", title: "alice's"})

      bob_note = Ash.create!(ActorNote, %{owner_id: "bob", org: "org_b", title: "bob's"})

      %{alice_note: alice_note, bob_note: bob_note}
    end

    defp note_titles(action, opts \\ []) do
      ActorNote
      |> Ash.Query.for_read(action, %{}, opts)
      |> Ash.read!()
      |> Enum.map(& &1.title)
      |> Enum.sort()
    end

    test "that depends on the actor is decided for the actor with the default access type" do
      assert note_titles(:forbid_others, actor: %{id: "alice"}) == ["alice's"]
    end

    test "that depends on the actor forbids the records it is true for" do
      assert note_titles(:forbid_others_runtime, actor: %{id: "alice"}) == ["alice's"]
    end

    test "that depends on the actor authorizes the records it is true for" do
      assert note_titles(:authorize_own_runtime, actor: %{id: "alice"}) == ["alice's"]
    end

    test "that reads the actor from its context authorizes the records it is true for" do
      assert note_titles(:authorize_own_module_runtime, actor: %{id: "alice"}) == ["alice's"]
    end

    test "that depends on the actor, with authorize_unless, keeps the records it is false for" do
      assert note_titles(:authorize_unless_others_runtime, actor: %{id: "alice"}) == ["alice's"]
    end

    test "that depends on the context of the action is decided in that context" do
      assert note_titles(:context_org_runtime, actor: %{id: "alice"}, context: %{org: "org_a"}) ==
               ["alice's"]

      assert note_titles(:context_org_runtime,
               actor: %{id: "alice"},
               context: %{shared: %{org: "org_b"}}
             ) == ["bob's"]
    end

    test "that depends on the actor forbids updating the records it is true for", ctx do
      assert {:error, %Ash.Error.Forbidden{}} =
               Ash.update(ctx.bob_note, %{title: "changed"},
                 action: :update_runtime,
                 actor: %{id: "alice"}
               )

      assert {:ok, _} =
               Ash.update(ctx.alice_note, %{title: "changed"},
                 action: :update_runtime,
                 actor: %{id: "alice"}
               )
    end

    test "that refers to the new value of an attribute is decided on that value", ctx do
      assert {:error, %Ash.Error.Forbidden{}} =
               Ash.update(ctx.bob_note, %{title: "org_b"},
                 action: :retitle_runtime,
                 actor: %{id: "alice"}
               )

      assert {:ok, _} =
               Ash.update(ctx.bob_note, %{title: "changed"},
                 action: :retitle_runtime,
                 actor: %{id: "alice"}
               )
    end
  end

  describe "update and destroy" do
    setup do
      capture_log(fn -> Ash.DataLayer.Mnesia.start(Domain, [MnesiaRecord]) end)

      on_exit(fn ->
        capture_log(fn ->
          :mnesia.stop()
          :mnesia.delete_schema([node()])
        end)
      end)

      create_allowed_and_denied(MnesiaRecord)
    end

    test "forbid_if a runtime check forbids updating the records it is true for", ctx do
      assert {:error, %Ash.Error.Forbidden{}} =
               Ash.update(ctx.denied, %{body: "changed"}, authorize?: true)

      assert {:ok, _} = Ash.update(ctx.allowed, %{body: "changed"}, authorize?: true)
    end

    test "forbid_if a runtime check forbids destroying the records it is true for", ctx do
      assert {:error, %Ash.Error.Forbidden{}} = Ash.destroy(ctx.denied, authorize?: true)
      assert :ok = Ash.destroy(ctx.allowed, authorize?: true)

      assert [ctx.denied.id] ==
               MnesiaRecord |> Ash.read!(authorize?: false) |> Enum.map(& &1.id)
    end
  end

  describe "an atomic bulk destroy" do
    # It does not read the records it destroys, so a read check that is decided against them
    # cannot run.
    setup do
      create_allowed_and_denied(Record)
    end

    test "is forbidden by a runtime read check, and destroys nothing" do
      for opts <- [[], [strategy: [:atomic]], [strategy: [:atomic, :stream]]] do
        assert %Ash.BulkResult{status: :error, errors: [%Ash.Error.Forbidden{}]} =
                 Ash.bulk_destroy(
                   Record,
                   :destroy,
                   %{},
                   [authorize?: true, return_errors?: true] ++ opts
                 )

        assert [_, _] = Ash.read!(Record, authorize?: false)
      end
    end

    test "a destroy through a code interface given a primary key is forbidden, and destroys nothing",
         ctx do
      # The code interface runs a bulk destroy with `[:atomic, :stream, :atomic_batches]`,
      # and the atomic strategy is refused, as for an update through a code interface.
      for record <- [ctx.allowed, ctx.denied] do
        assert {:error, %Ash.Error.Forbidden{}} =
                 Record.destroy_record(record.id, authorize?: true)
      end

      assert [_, _] = Ash.read!(Record, authorize?: false)
    end

    test "control: an atomic bulk update is forbidden by it too" do
      assert %Ash.BulkResult{status: :error, errors: [%Ash.Error.Forbidden{}]} =
               Ash.bulk_update(Record, :update, %{allowed: true},
                 authorize?: true,
                 strategy: [:atomic],
                 return_errors?: true
               )
    end

    test "control: a bulk destroy on :stream destroys only the records the check allows", ctx do
      assert %Ash.BulkResult{status: :success} =
               Ash.bulk_destroy(Record, :destroy, %{}, authorize?: true, strategy: [:stream])

      assert [ctx.denied.id] == Record |> Ash.read!(authorize?: false) |> Enum.map(& &1.id)
    end
  end

  describe "a read check on a join resource that is decided against the join records" do
    # A lateral join reads the join records in the data layer, where the check cannot run.
    setup do
      post = Ash.create!(Post, %{}, authorize?: false)

      for {name, allowed?} <- [{"allowed", true}, {"denied", false}],
          tag = Ash.create!(Tag, %{name: name}, authorize?: false),
          join <- [RuntimePostTag, FilterPostTag] do
        Ash.create!(join, %{post_id: post.id, tag_id: tag.id, allowed: allowed?},
          authorize?: false
        )
      end

      %{post: post}
    end

    defp load_tags(post, relationship, limit \\ nil) do
      query = if limit, do: Ash.Query.limit(Tag, limit), else: Ash.Query.new(Tag)

      case Ash.load(post, [{relationship, query}], authorize?: true) do
        {:ok, post} -> post |> Map.fetch!(relationship) |> Enum.map(& &1.name) |> Enum.sort()
        {:error, error} -> error
      end
    end

    defp prefer_lateral_join_for_many_to_many do
      stub(Ash.DataLayer, :prefer_lateral_join_for_many_to_many?, fn _ -> true end)
    end

    test "a many_to_many reads the join records with a read that runs the check", %{post: post} do
      assert load_tags(post, :runtime_tags) == ["allowed"]
    end

    test "a many_to_many that would be a lateral join reads the join records instead", ctx do
      prefer_lateral_join_for_many_to_many()
      reject(Ash.DataLayer, :run_query_with_lateral_join, 4)

      assert load_tags(ctx.post, :runtime_tags) == ["allowed"]
    end

    test "control: a many_to_many whose join resource has a filter policy is a lateral join",
         ctx do
      prefer_lateral_join_for_many_to_many()
      test_pid = self()

      stub(Ash.DataLayer, :run_query_with_lateral_join, fn query, data, resource, path ->
        send(test_pid, :lateral_join)
        call_original(Ash.DataLayer, :run_query_with_lateral_join, [query, data, resource, path])
      end)

      assert load_tags(ctx.post, :filter_tags) == ["allowed"]
      assert_received :lateral_join
    end

    test "a many_to_many read without a lateral join keeps each post's join records apart", ctx do
      prefer_lateral_join_for_many_to_many()
      other_post = Ash.create!(Post, %{}, authorize?: false)
      [allowed_tag] = Ash.read!(Tag, authorize?: false) |> Enum.filter(&(&1.name == "allowed"))

      # The tag the first post may show through an allowed join record is joined to the
      # second post by a denied one.
      Ash.create!(
        RuntimePostTag,
        %{post_id: other_post.id, tag_id: allowed_tag.id, allowed: false},
        authorize?: false
      )

      assert {:ok, [first, second]} =
               Ash.load([ctx.post, other_post], [:runtime_tags], authorize?: true)

      assert Enum.map(first.runtime_tags, & &1.name) == ["allowed"]
      assert second.runtime_tags == []
    end

    # The last step of the path is a has_one with a sort, so it reads its destination per
    # parent, in a lateral-join step on the destination, where the destination's check can't run.
    test "a through relationship that reads its destination per parent is forbidden", ctx do
      for {name, allowed?} <- [{"allowed", true}, {"denied", false}] do
        tag = Ash.create!(RuntimeTag, %{name: name, allowed: allowed?}, authorize?: false)

        Ash.create!(FilterPostTag, %{post_id: ctx.post.id, tag_id: tag.id, allowed: true},
          authorize?: false
        )
      end

      assert {:error, %Ash.Error.Forbidden{}} =
               Ash.load(ctx.post, [:runtime_destination_tags_through], authorize?: true)
    end

    test "a many_to_many that must be a lateral join is forbidden", %{post: post} do
      assert %Ash.Error.Forbidden{} = load_tags(post, :runtime_tags, 10)
    end

    test "a through relationship is forbidden", %{post: post} do
      assert %Ash.Error.Forbidden{} = load_tags(post, :runtime_tags_through)
      assert %Ash.Error.Forbidden{} = load_tags(post, :runtime_tags_through, 10)
    end

    test "control: a filter policy on the join resource is applied by a lateral join", ctx do
      assert load_tags(ctx.post, :filter_tags, 10) == ["allowed"]
      assert load_tags(ctx.post, :filter_tags_through) == ["allowed"]
    end
  end
end
