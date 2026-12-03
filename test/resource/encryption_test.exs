# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Resource.EncryptionTest do
  use ExUnit.Case, async: true

  defmodule Keys do
    @encryption_key :crypto.strong_rand_bytes(32)

    def encryption_keys, do: [%{tag: "v1", cipher: :aes_256_gcm, key: @encryption_key}]
  end

  defmodule Audit do
    use Ash.Resource.Encryption.OnDecrypt

    @impl true
    def on_decrypt(records, attribute, opts, context) do
      send(self(), {:on_decrypt, attribute, Enum.map(records, & &1.id), context.actor})

      case Process.get(:on_decrypt_result) do
        nil -> Keyword.get(opts, :result, :ok)
        result -> result
      end
    end
  end

  defmodule SSNLength do
    use Ash.Resource.Calculation

    @impl true
    def load(_, _, _), do: [:ssn]

    @impl true
    def calculate(records, _, _) do
      Enum.map(records, fn
        %{ssn: %Ash.ForbiddenField{}} -> nil
        %{ssn: ssn} -> String.length(ssn)
      end)
    end
  end

  defmodule EncryptedDate do
    use Ash.Type.NewType,
      subtype_of: :encrypted,
      constraints: [
        keys: {Ash.Test.Resource.EncryptionTest.Keys, :encryption_keys, []},
        inner_type: :date
      ]
  end

  defmodule Person do
    use Ash.Resource,
      domain: Ash.Test.Resource.EncryptionTest.Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer],
      extensions: [Ash.Resource.Encryption]

    ets do
      private? true
    end

    actions do
      defaults [:read, :destroy, create: :*, update: :*]
    end

    policies do
      policy always() do
        authorize_if always()
      end
    end

    field_policies do
      field_policy [:ssn, :note] do
        authorize_if actor_attribute_equals(:admin, true)
      end

      field_policy :* do
        authorize_if always()
      end
    end

    encryption do
      on_decrypt(Audit)

      attribute :ssn

      attribute :note do
        on_decrypt({Audit, result: :forbidden})
      end

      attribute :born_on
    end

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true

      attribute :ssn, :encrypted do
        constraints keys: {Keys, :encryption_keys, []}
        public? true
        sensitive? true
      end

      attribute :note, :encrypted do
        constraints keys: {Keys, :encryption_keys, []}
        public? true
      end

      attribute :born_on, EncryptedDate, public?: true
      attribute :team_id, :uuid, public?: true
    end

    calculations do
      calculate :ssn_length, :integer, SSNLength, public?: true
    end
  end

  defmodule Team do
    use Ash.Resource,
      domain: Ash.Test.Resource.EncryptionTest.Domain,
      data_layer: Ash.DataLayer.Ets

    ets do
      private? true
    end

    actions do
      defaults [:read, create: :*]
    end

    attributes do
      uuid_primary_key :id
    end

    relationships do
      has_many :people, Person, public?: true
    end
  end

  defmodule Domain do
    use Ash.Domain, validate_config_inclusion?: false

    resources do
      resource Person
      resource Team
    end
  end

  @admin %{admin: true}
  @user %{admin: false}
  @ssn "123-45-6789"

  defp create(attrs \\ %{}) do
    Person
    |> Ash.Changeset.for_create(:create, Map.merge(%{name: "a", ssn: @ssn}, attrs), actor: @admin)
    |> Ash.create!()
  end

  defp flush_on_decrypt do
    receive do
      {:on_decrypt, _, _, _} = message -> [message | flush_on_decrypt()]
    after
      0 -> []
    end
  end

  test "sets decrypt?: false on configured attributes" do
    assert Ash.Resource.Info.attribute(Person, :ssn).constraints[:decrypt?] == false
  end

  test "decrypts values returned from create" do
    person = create()
    assert person.ssn == @ssn
    assert [{:on_decrypt, :ssn, [id], @admin}] = flush_on_decrypt()
    assert id == person.id
  end

  test "decrypts new types with an inner type" do
    person = create(%{born_on: ~D[1990-05-17]})
    assert person.born_on == ~D[1990-05-17]
    assert Ash.Resource.Info.attribute(Person, :born_on).constraints[:decrypt?] == false
    assert [%{born_on: ~D[1990-05-17]}] = Ash.read!(Person, actor: @admin)
  end

  test "decrypts values for actors that field policies allow" do
    person = create()
    flush_on_decrypt()

    assert [%{ssn: @ssn}] = Ash.read!(Person, actor: @admin)
    assert [{:on_decrypt, :ssn, [id], @admin}] = flush_on_decrypt()
    assert id == person.id
  end

  test "does not decrypt or call on_decrypt for forbidden values" do
    create()
    flush_on_decrypt()

    assert [%{ssn: %Ash.ForbiddenField{}}] = Ash.read!(Person, actor: @user)
    assert [] = flush_on_decrypt()
  end

  test "decrypts without authorization" do
    create()
    flush_on_decrypt()

    assert [%{ssn: @ssn}] = Ash.read!(Person, authorize?: false)
    assert [{:on_decrypt, :ssn, [_], nil}] = flush_on_decrypt()
  end

  test "calls on_decrypt once for each batch" do
    create()
    create(%{ssn: "987-65-4321"})
    flush_on_decrypt()

    assert [_, _] = Ash.read!(Person, actor: @admin)
    assert [{:on_decrypt, :ssn, [_, _], @admin}] = flush_on_decrypt()
  end

  test "returns forbidden fields when on_decrypt returns :forbidden" do
    create()
    flush_on_decrypt()
    Process.put(:on_decrypt_result, :forbidden)

    assert [%{ssn: %Ash.ForbiddenField{field: :ssn}}] = Ash.read!(Person, actor: @admin)
  end

  test "uses the on_decrypt of the attribute over the one of the section" do
    person = create(%{note: "private"})
    flush_on_decrypt()

    assert [%{note: %Ash.ForbiddenField{field: :note}}] =
             Person |> Ash.Query.select([:note]) |> Ash.read!(actor: @admin)

    assert [{:on_decrypt, :note, [id], @admin}] = flush_on_decrypt()
    assert id == person.id
  end

  test "does not decrypt attributes that are not selected" do
    create(%{note: "private"})
    flush_on_decrypt()

    assert [%{ssn: %Ash.NotLoaded{}, note: %Ash.NotLoaded{}}] =
             Person |> Ash.Query.select([:name]) |> Ash.read!(actor: @admin)

    assert [] = flush_on_decrypt()
  end

  test "decrypts values loaded with Ash.load" do
    person = create(%{note: "private"})
    Process.put(:on_decrypt_result, :ok)

    assert %{note: "private"} = Ash.load!(person, [:note], actor: @admin)
  end

  test "decrypts values of loaded relationships" do
    team = Team |> Ash.Changeset.for_create(:create, %{}) |> Ash.create!()
    create(%{team_id: team.id})
    flush_on_decrypt()

    assert %{people: [%{ssn: @ssn}]} = Ash.load!(team, [:people], actor: @admin)
    assert %{people: [%{ssn: %Ash.ForbiddenField{}}]} = Ash.load!(team, [:people], actor: @user)
  end

  test "decrypts values that calculations load" do
    person = create()
    flush_on_decrypt()

    assert [%{ssn_length: 11}] =
             Person
             |> Ash.Query.select([:name])
             |> Ash.Query.load(:ssn_length)
             |> Ash.read!(actor: @admin)

    assert [{:on_decrypt, :ssn, [id], @admin}] = flush_on_decrypt()
    assert id == person.id
  end

  test "decrypts values that calculations load when field policies hide them" do
    create()
    flush_on_decrypt()

    assert [%{ssn: %Ash.ForbiddenField{}, ssn_length: 11}] =
             Person |> Ash.Query.load(:ssn_length) |> Ash.read!(actor: @user)

    assert [{:on_decrypt, :ssn, [_], @user}] = flush_on_decrypt()
  end

  test "Ash.calculate decrypts values that calculations load" do
    create()
    [person] = Person |> Ash.Query.select([:name]) |> Ash.read!(actor: @admin)
    flush_on_decrypt()

    assert {:ok, 11} = Ash.calculate(person, :ssn_length, actor: @admin)
    assert [{:on_decrypt, :ssn, [id], @admin}] = flush_on_decrypt()
    assert id == person.id

    assert {:ok, 11} = Ash.calculate(Person, :ssn_length, refs: %{ssn: @ssn}, actor: @admin)
    assert [] = flush_on_decrypt()
  end

  test "calculations get forbidden fields when on_decrypt returns :forbidden" do
    create()
    Process.put(:on_decrypt_result, :forbidden)

    assert [%{ssn_length: nil}] =
             Person
             |> Ash.Query.select([:name])
             |> Ash.Query.load(:ssn_length)
             |> Ash.read!(actor: @admin)
  end

  test "decrypts values returned from update" do
    person = create()

    updated =
      person
      |> Ash.Changeset.for_update(:update, %{ssn: "111-11-1111"}, actor: @admin)
      |> Ash.update!()

    assert updated.ssn == "111-11-1111"
    assert [%{ssn: "111-11-1111"}] = Ash.read!(Person, actor: @admin)
  end

  test "keeps encrypted values when other attributes change" do
    person = create()

    person
    |> Ash.Changeset.for_update(:update, %{name: "b"}, actor: @admin)
    |> Ash.update!()

    assert [%{name: "b", ssn: @ssn}] = Ash.read!(Person, actor: @admin)
  end

  for strategy <- [:atomic, :atomic_batches, :stream] do
    test "bulk updates with the #{strategy} strategy" do
      person = create()
      flush_on_decrypt()

      assert %Ash.BulkResult{status: :success, records: [updated]} =
               Ash.bulk_update!(Person, :update, %{ssn: "222-22-2222"},
                 strategy: unquote(strategy),
                 return_records?: true,
                 actor: @admin
               )

      assert updated.id == person.id
      assert updated.ssn == "222-22-2222"

      assert [%{ssn: "222-22-2222"}] = Ash.read!(Person, actor: @admin)
    end
  end

  test "bulk creates" do
    assert %Ash.BulkResult{status: :success, records: [created]} =
             Ash.bulk_create!([%{name: "a", ssn: @ssn}], Person, :create,
               return_records?: true,
               actor: @admin
             )

    assert created.ssn == @ssn
  end

  describe "verification" do
    test "rejects attributes that are not encrypted" do
      assert_raise Spark.Error.DslError, ~r/must be of type Ash.Type.Encrypted/, fn ->
        defmodule NotEncrypted do
          use Ash.Resource,
            domain: Ash.Test.Resource.EncryptionTest.Domain,
            validate_domain_inclusion?: false,
            extensions: [Ash.Resource.Encryption]

          encryption do
            attribute :name
          end

          attributes do
            uuid_primary_key :id
            attribute :name, :string
          end
        end
      end
    end

    test "rejects primary keys" do
      output =
        ExUnit.CaptureIO.capture_io(:stderr, fn ->
          defmodule EncryptedPrimaryKey do
            use Ash.Resource,
              domain: Ash.Test.Resource.EncryptionTest.Domain,
              validate_domain_inclusion?: false,
              extensions: [Ash.Resource.Encryption]

            encryption do
              attribute :id
            end

            attributes do
              attribute :id, :encrypted,
                primary_key?: true,
                allow_nil?: false,
                constraints: [keys: {Keys, :encryption_keys, []}]
            end
          end
        end)

      assert output =~ "Cannot encrypt primary key :id"
    end
  end
end
