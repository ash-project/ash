# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Actions.PaginationTest do
  use ExUnit.Case, async: false
  use Mimic

  require Ash.Query
  require Ash.Sort

  alias Ash.Test.Domain, as: Domain

  defmodule Post do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    attributes do
      uuid_primary_key :id

      attribute :user_id, :uuid do
        public?(true)
      end

      attribute :body, :string do
        public?(true)
      end
    end

    actions do
      default_accept :*
      defaults [:destroy, create: :*, update: :*]

      read :read do
        primary? true
        pagination offset?: true, required?: true, default_limit: 25
      end
    end

    relationships do
      belongs_to :user, Ash.Actions.PaginationTest.User, define_attribute?: false, public?: true
    end
  end

  defmodule Code do
    @moduledoc false
    # doesn't implement `cast_from_untrusted_embedded/2`
    use Ash.Type

    def storage_type(_), do: :string
    def cast_input(value, _), do: {:ok, value}
    def cast_stored(value, _), do: {:ok, value}
    def dump_to_native(value, _), do: {:ok, value}
  end

  defmodule Coded do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    attributes do
      attribute :code, Code, primary_key?: true, allow_nil?: false, public?: true
      attribute :count, :integer, public?: true
    end

    actions do
      defaults [:read, create: [:code], update: [:count]]
    end
  end

  defmodule User do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    ets do
      private?(true)
    end

    actions do
      default_accept :*

      read :offset do
        pagination offset?: true, countable: true, required?: true
      end

      read :optional_offset do
        pagination offset?: true, countable: true, required?: false
      end

      read :paginate_by_default do
        pagination offset?: true,
                   countable: true,
                   required?: false,
                   paginate_by_default?: true,
                   default_limit: 3
      end

      read :offset_countable_by_default do
        pagination offset?: true, countable: :by_default, required?: false
      end

      read :required_offset_with_default do
        pagination offset?: true, countable: true, required?: false, default_limit: 25
      end

      read :keyset do
        pagination keyset?: true, countable: true
      end

      read :keyset_before_action do
        prepare(
          before_action(fn query, _ -> Ash.Query.filter(query, name in ["0", "1", "2"]) end)
        )

        pagination keyset?: true, countable: true
      end

      read :optional_keyset do
        pagination keyset?: true, countable: true, required?: false
      end

      read :keyset_countable_by_default do
        pagination keyset?: true, countable: :by_default, required?: false
      end

      read :required_keyset_with_default do
        pagination keyset?: true, countable: true, required?: false, default_limit: 25
      end

      read :both_required do
        primary? true
        pagination keyset?: true, offset?: true, countable: true
      end

      read :both_optional do
        pagination keyset?: true, offset?: true, countable: true, default_limit: 25
      end

      read :small_max_page_size do
        pagination keyset?: true, offset?: true, countable: true, max_page_size: 3
      end

      defaults create: :*, update: :*
    end

    attributes do
      uuid_primary_key :id

      attribute :name, :string do
        public?(true)
      end

      attribute :subname, :string do
        public?(true)
      end

      attribute :secret_name, :string do
        public?(true)
        sensitive?(true)
      end

      attribute :data, :term do
        public?(true)
      end
    end

    aggregates do
      count :count_of_posts, :posts do
        public? true
      end
    end

    calculations do
      calculate :name_with_arg, :string, expr(name) do
        public?(true)

        argument :does_nothing, :boolean do
          allow_nil? false
        end
      end
    end

    relationships do
      has_many :posts, Post do
        public?(true)
      end
    end
  end

  test "pagination is required by default" do
    assert_raise Ash.Error.Invalid, ~r/Pagination is required/, fn ->
      Ash.read!(User, page: false)
    end
  end

  test "a default limit allows not specifying page parameters" do
    assert_raise Ash.Error.Invalid, ~r/Limit is required/, fn ->
      Ash.read!(User, page: [offset: 1])
    end

    Ash.read!(User, action: :required_offset_with_default)
  end

  describe "offset pagination" do
    setup do
      for i <- 0..9 do
        user = Ash.create!(Ash.Changeset.for_create(User, :create, %{name: "#{i}"}))

        if i != 0 do
          for x <- 1..i do
            Ash.create!(
              Ash.Changeset.for_create(Post, :create, %{body: "#{i}-#{x}", user_id: user.id})
            )
          end
        end
      end

      :ok
    end

    test "can be limited" do
      assert Enum.count(Ash.read!(User, action: :optional_offset, page: false)) == 10

      assert Enum.count(Ash.read!(User, action: :optional_offset, page: [limit: 5]).results) ==
               5
    end

    test "can be offset" do
      assert Enum.count(Ash.read!(User, action: :optional_offset, page: false)) == 10

      assert Enum.count(
               Ash.read!(User, action: :optional_offset, page: [offset: 5, limit: 5]).results
             ) == 5
    end

    test "can include a full count" do
      assert Ash.read!(User, action: :optional_offset, page: [limit: 1, count: true]).count ==
               10
    end

    test "can include a full count with an offset" do
      assert Ash.read!(User,
               action: :optional_offset,
               page: [offset: 5, limit: 1, count: true]
             ).count ==
               10
    end

    test "can default to including a count" do
      assert Ash.read!(User, action: :offset_countable_by_default, page: [limit: 1]).count ==
               10
    end

    test "count is not included by default otherwise" do
      assert is_nil(Ash.read!(User, action: :optional_offset, page: [limit: 1]).count)
    end

    test "`count: false` prevents the count from occurring even if it is on `by_default`" do
      assert is_nil(
               Ash.read!(User,
                 action: :offset_countable_by_default,
                 page: [limit: 1, count: false]
               ).count
             )
    end

    test "pagination works with a sort applied" do
      names =
        User
        |> Ash.Query.sort(:name)
        |> Ash.read!(page: [offset: 5, limit: 5])
        |> Map.get(:results)
        |> Enum.map(& &1.name)

      assert names == ["5", "6", "7", "8", "9"]
    end

    test "pagination works with a reversed sort applied" do
      names =
        User
        |> Ash.Query.sort(name: :desc)
        |> Ash.read!(page: [offset: 5, limit: 5])
        |> Map.get(:results)
        |> Enum.map(& &1.name)

      assert names == ["4", "3", "2", "1", "0"]
    end

    test "pagination works with a filter" do
      names =
        User
        |> Ash.Query.sort(name: :desc)
        |> Ash.Query.filter(name in ["4", "3", "2", "1", "0"])
        |> Ash.read!(page: [offset: 1, limit: 5])
        |> Map.get(:results)
        |> Enum.map(& &1.name)

      assert names == ["3", "2", "1", "0"]
    end

    test "the next page can be fetched" do
      assert %{results: [%{name: "3"}]} =
               page =
               User
               |> Ash.Query.sort(name: :desc)
               |> Ash.Query.filter(name in ["4", "3", "2", "1", "0"])
               |> Ash.read!(page: [offset: 1, limit: 1])

      assert %{results: [%{name: "2"}]} = Ash.page!(page, :next)
    end

    test "the previous page can be fetched" do
      assert %{results: [%{name: "3"}]} =
               page =
               User
               |> Ash.Query.sort(name: :desc)
               |> Ash.Query.filter(name in ["4", "3", "2", "1", "0"])
               |> Ash.read!(page: [offset: 1, limit: 1])

      assert %{results: [%{name: "4"}]} = Ash.page!(page, :prev)
    end

    test "the first page can be fetched" do
      assert %{results: [%{name: "2"}]} =
               page =
               User
               |> Ash.Query.sort(name: :desc)
               |> Ash.Query.filter(name in ["4", "3", "2", "1", "0"])
               |> Ash.read!(page: [offset: 2, limit: 1])

      assert %{results: [%{name: "4"}]} = Ash.page!(page, :first)
    end

    test "the last page can be fetched if the count was requested" do
      assert %{results: [%{name: "3"}]} =
               page =
               User
               |> Ash.Query.sort(name: :desc)
               |> Ash.Query.filter(name in ["4", "3", "2", "1", "0"])
               |> Ash.read!(page: [offset: 1, limit: 1, count: true])

      assert %{results: [%{name: "0"}]} = Ash.page!(page, :last)
    end

    test "the same page can be re-fetched" do
      assert %{results: [%{name: "3"}]} =
               page =
               User
               |> Ash.Query.sort(name: :desc)
               |> Ash.Query.filter(name in ["4", "3", "2", "1", "0"])
               |> Ash.read!(page: [offset: 1, limit: 1, count: true])

      assert %{results: [%{name: "3"}]} = Ash.page!(page, :self)
    end

    test "paginate_by_default? applies default limit when no page opts" do
      assert %Ash.Page.Offset{results: results} =
               User
               |> Ash.read!(action: :paginate_by_default)

      assert Enum.count(results) == 3
    end
  end

  describe "keyset pagination with nil fields" do
    setup do
      users =
        for i <- 0..9 do
          if rem(i, 2) == 0 do
            Ash.create!(Ash.Changeset.for_create(User, :create, %{name: "#{i}", subname: "#{i}"}))
          else
            Ash.create!(Ash.Changeset.for_create(User, :create, %{name: "#{i}"}))
          end
        end

      [users: users]
    end

    test "can be paged through when a non-nil value is the keyset" do
      %{results: first_results} =
        User
        |> Ash.Query.sort([:subname, :name])
        |> Ash.Query.select([:name])
        |> Ash.read!(action: :keyset, page: [limit: 5])

      assert Enum.map(first_results, & &1.name) == ~w(0 2 4 6 8)

      keyset =
        first_results |> List.last(first_results) |> Map.get(:__metadata__) |> Map.get(:keyset)

      %{results: second_results} =
        User
        |> Ash.Query.sort([:subname, :name])
        |> Ash.Query.select([:name])
        |> Ash.read!(action: :keyset, page: [limit: 5, after: keyset])

      assert Enum.map(second_results, & &1.name) == ~w(1 3 5 7 9)
    end

    test "can be paged through  when a nil value is the keyset" do
      %{results: first_results} =
        User
        |> Ash.Query.sort([:subname, :name])
        |> Ash.read!(action: :keyset, page: [limit: 6])

      assert Enum.map(first_results, & &1.name) == ~w(0 2 4 6 8 1)

      keyset =
        first_results |> List.last(first_results) |> Map.get(:__metadata__) |> Map.get(:keyset)

      %{results: second_results} =
        User
        |> Ash.Query.sort([:subname, :name])
        |> Ash.read!(action: :keyset, page: [limit: 6, after: keyset])

      assert Enum.map(second_results, & &1.name) == ~w(3 5 7 9)
    end

    test "can be paged through when a non-nil value is the keyset using asc_nils_first" do
      %{results: first_results} =
        User
        |> Ash.Query.sort(subname: :asc_nils_first, name: :asc_nils_first)
        |> Ash.read!(action: :keyset, page: [limit: 5])

      assert Enum.map(first_results, & &1.name) == ~w(1 3 5 7 9)

      keyset =
        first_results |> List.last(first_results) |> Map.get(:__metadata__) |> Map.get(:keyset)

      %{results: second_results} =
        User
        |> Ash.Query.sort(subname: :asc_nils_first, name: :asc_nils_first)
        |> Ash.read!(action: :keyset, page: [limit: 5, after: keyset])

      assert Enum.map(second_results, & &1.name) == ~w(0 2 4 6 8)
    end

    test "can be paged through when a non-nil value is the keyset using desc_nils_first" do
      %{results: first_results} =
        User
        |> Ash.Query.sort(subname: :desc_nils_first, name: :desc_nils_first)
        |> Ash.read!(action: :keyset, page: [limit: 5])

      assert Enum.map(first_results, & &1.name) == ~w(9 7 5 3 1)

      keyset =
        first_results |> List.last(first_results) |> Map.get(:__metadata__) |> Map.get(:keyset)

      %{results: second_results} =
        User
        |> Ash.Query.sort(subname: :desc_nils_first, name: :desc_nils_first)
        |> Ash.read!(action: :keyset, page: [limit: 5, after: keyset])

      assert Enum.map(second_results, & &1.name) == ~w(8 6 4 2 0)
    end

    test "can be paged through  when a nil value is the keyset using asc_nils_first" do
      %{results: first_results} =
        User
        |> Ash.Query.sort(subname: :asc_nils_first, name: :asc_nils_first)
        |> Ash.read!(action: :keyset, page: [limit: 6])

      assert Enum.map(first_results, & &1.name) == ~w(1 3 5 7 9 0)

      keyset =
        first_results |> List.last(first_results) |> Map.get(:__metadata__) |> Map.get(:keyset)

      %{results: second_results} =
        User
        |> Ash.Query.sort(subname: :asc_nils_first, name: :asc_nils_first)
        |> Ash.read!(action: :keyset, page: [limit: 5, after: keyset])

      assert Enum.map(second_results, & &1.name) == ~w(2 4 6 8)
    end

    test "can be paged through  when a nil value is the keyset using desc_nils_first" do
      %{results: first_results} =
        User
        |> Ash.Query.sort(subname: :desc_nils_first, name: :desc_nils_first)
        |> Ash.read!(action: :keyset, page: [limit: 6])

      assert Enum.map(first_results, & &1.name) == ~w(9 7 5 3 1 8)

      keyset =
        first_results |> List.last(first_results) |> Map.get(:__metadata__) |> Map.get(:keyset)

      %{results: second_results} =
        User
        |> Ash.Query.sort(subname: :desc_nils_first, name: :desc_nils_first)
        |> Ash.read!(action: :keyset, page: [limit: 5, after: keyset])

      assert Enum.map(second_results, & &1.name) == ~w(6 4 2 0)
    end
  end

  describe "keyset pagination" do
    setup do
      users =
        for i <- 0..9 do
          user =
            Ash.create!(
              Ash.Changeset.for_create(User, :create, %{name: "#{i}", secret_name: "secret-#{i}"})
            )

          if i != 0 do
            for x <- 1..i do
              Ash.create!(
                Ash.Changeset.for_create(Post, :create, %{body: "#{i}-#{x}", user_id: user.id})
              )
            end
          end
        end

      [users: users]
    end

    test "can be limited" do
      assert Enum.count(Ash.read!(User, action: :optional_keyset, page: false)) == 10

      assert Enum.count(Ash.read!(User, action: :optional_keyset, page: [limit: 5]).results) ==
               5
    end

    test "can include a full count" do
      assert Ash.read!(User, action: :optional_keyset, page: [limit: 1, count: true]).count ==
               10
    end

    test "can include a full count with a sort and limit" do
      assert 10 =
               User
               |> Ash.Query.sort(:name)
               |> Ash.read!(action: :optional_keyset, page: [limit: 1, count: true])
               |> Map.get(:count)
    end

    test "can default to including a count" do
      assert Ash.read!(User, action: :keyset_countable_by_default, page: [limit: 1]).count ==
               10
    end

    test "count is not included by default otherwise" do
      assert is_nil(Ash.read!(User, action: :optional_keyset, page: [limit: 1]).count)
    end

    test "`count: false` prevents the count from occurring even if it is on `by_default`" do
      assert is_nil(
               Ash.read!(User,
                 action: :keyset_countable_by_default,
                 page: [limit: 1, count: false]
               ).count
             )
    end

    test "can ask for records after a specific keyset" do
      %{results: [%{id: id, __metadata__: %{keyset: keyset}}]} =
        Ash.read!(User, action: :keyset, page: [limit: 1])

      %{results: [%{id: next_id}]} =
        Ash.read!(User, action: :keyset, page: [limit: 1, after: keyset])

      refute id == next_id
    end

    test "can get the full count when asking for records after a specific keyset" do
      %{results: [%{__metadata__: %{keyset: keyset}}], count: 10} =
        Ash.read!(User, action: :keyset, page: [count: true, limit: 1])

      assert %{count: 10} =
               Ash.read!(User, action: :keyset, page: [count: true, limit: 1, after: keyset])
    end

    test "can get the full count when asking for records after a specific keyset use the query after applying `before_action` hooks" do
      %{results: [%{__metadata__: %{keyset: keyset}}], count: 3} =
        Ash.read!(User, action: :keyset_before_action, page: [count: true, limit: 1])

      assert %{count: 3} =
               Ash.read!(User,
                 action: :keyset_before_action,
                 page: [count: true, limit: 1, after: keyset]
               )
    end

    test "an invalid keyset returns an appropriate error" do
      assert_raise(Ash.Error.Invalid, ~r/Invalid value provided as a keyset/, fn ->
        Ash.read!(User, action: :keyset, page: [limit: 1, after: "~"])
      end)
    end

    test "an invalid keyset sorted on a sensitive attribute is redacted" do
      %{results: [%{__metadata__: %{keyset: keyset}}]} =
        User
        |> Ash.Query.sort(secret_name: :asc)
        |> Ash.read!(action: :keyset, page: [limit: 1])

      # the keyset was built for a different sort, so it no longer
      # zips with the sort of the query it is applied to here
      error =
        assert_raise(Ash.Error.Invalid, fn ->
          User
          |> Ash.Query.sort(secret_name: :asc, subname: :asc)
          |> Ash.read!(action: :keyset, page: [limit: 1, after: keyset])
        end)

      message = Exception.message(error)

      assert message =~ "**redacted**"
      refute message =~ keyset
    end

    test "an invalid keyset sorted on non-sensitive attributes is not redacted" do
      %{results: [%{__metadata__: %{keyset: keyset}}]} =
        Ash.read!(User, action: :keyset, page: [limit: 1])

      error =
        assert_raise(Ash.Error.Invalid, fn ->
          User
          |> Ash.Query.sort(name: :asc)
          |> Ash.read!(action: :keyset, page: [limit: 1, after: keyset])
        end)

      assert Exception.message(error) =~ keyset
    end

    test "a signed keyset can be used to fetch the next page" do
      put_keyset_signing_secret("secret")

      %{results: [%{id: id, __metadata__: %{keyset: keyset}}]} =
        Ash.read!(User, action: :keyset, page: [limit: 1])

      %{results: [%{id: next_id}]} =
        Ash.read!(User, action: :keyset, page: [limit: 1, after: keyset])

      refute id == next_id
    end

    test "a tampered signed keyset is rejected" do
      put_keyset_signing_secret("secret")

      %{results: [%{__metadata__: %{keyset: first}}, %{__metadata__: %{keyset: second}}]} =
        Ash.read!(User, action: :keyset, page: [limit: 2])

      # the signature from one keyset with the values from another, both of
      # which are valid on their own
      <<signature::binary-size(32), _::binary>> = Base.decode64!(first)
      <<_::binary-size(32), values::binary>> = Base.decode64!(second)
      tampered = Base.encode64(signature <> values)

      assert_raise(Ash.Error.Invalid, ~r/Invalid value provided as a keyset/, fn ->
        Ash.read!(User, action: :keyset, page: [limit: 1, after: tampered])
      end)
    end

    test "an unsigned keyset is rejected when a signing secret is configured" do
      %{results: [%{__metadata__: %{keyset: keyset}}]} =
        Ash.read!(User, action: :keyset, page: [limit: 1])

      put_keyset_signing_secret("secret")

      assert_raise(Ash.Error.Invalid, ~r/Invalid value provided as a keyset/, fn ->
        Ash.read!(User, action: :keyset, page: [limit: 1, after: keyset])
      end)
    end

    test "a keyset too short to contain a signature is rejected" do
      query = Ash.Query.new(User)
      sort = [{:name, :asc}]

      put_keyset_signing_secret("secret")

      # A keyset for a single short sort value is only a few bytes, and is
      # otherwise a valid term, so the length check is the only thing that rejects it
      short = Base.encode64(:erlang.term_to_binary(["0"]))
      assert byte_size(Base.decode64!(short)) < 32

      assert {:error, %Ash.Error.Page.InvalidKeyset{}} =
               Ash.Page.Keyset.filter(query, short, sort, :after)
    end

    test "a read that isn't paginated doesn't compute keysets" do
      assert [_ | _] =
               records =
               User
               |> Ash.Query.sort(name: :asc)
               |> Ash.read!(action: :optional_keyset)

      assert Enum.all?(records, &(not Map.has_key?(&1.__metadata__, :keyset)))
    end

    test "with show_keysets_for_all_actions?, a read that isn't paginated computes keysets" do
      previous = Application.get_env(:ash, :show_keysets_for_all_actions?)
      Application.put_env(:ash, :show_keysets_for_all_actions?, true)
      on_exit(fn -> Application.put_env(:ash, :show_keysets_for_all_actions?, previous) end)

      assert [_ | _] =
               records =
               User
               |> Ash.Query.sort(name: :asc)
               |> Ash.read!(action: :optional_keyset)

      assert Enum.all?(records, &is_binary(&1.__metadata__[:keyset]))
    end

    test "keysets are not signed when no signing secret is configured" do
      %{results: [record]} =
        User
        |> Ash.Query.sort(name: :asc)
        |> Ash.read!(action: :keyset, page: [limit: 1])

      # with no signature, the keyset is just the sort values as JSON
      assert Base.decode64!(record.__metadata__.keyset) ==
               Jason.encode!([record.name, record.id])
    end

    test "an empty signing secret raises when generating keysets" do
      put_keyset_signing_secret("")

      assert_raise(Ash.Error.Unknown, ~r/keyset_signing_secret .* got an empty string/, fn ->
        Ash.read!(User, action: :keyset, page: [limit: 1])
      end)
    end

    test "a non-string signing secret raises when generating keysets" do
      put_keyset_signing_secret(12_345)

      assert_raise(Ash.Error.Unknown, ~r/keyset_signing_secret .* got a non-string value/, fn ->
        Ash.read!(User, action: :keyset, page: [limit: 1])
      end)
    end

    test "a non-string signing secret raises instead of reporting an invalid keyset" do
      %{results: [%{__metadata__: %{keyset: keyset}}]} =
        Ash.read!(User, action: :keyset, page: [limit: 1])

      put_keyset_signing_secret(12_345)

      assert_raise(ArgumentError, ~r/keyset_signing_secret .* got a non-string value/, fn ->
        Ash.Page.Keyset.filter(Ash.Query.new(User), keyset, [{:id, :asc}], :after)
      end)
    end

    test "a keyset signed with a different secret is rejected" do
      put_keyset_signing_secret("secret")

      %{results: [%{__metadata__: %{keyset: keyset}}]} =
        Ash.read!(User, action: :keyset, page: [limit: 1])

      put_keyset_signing_secret("other secret")

      assert_raise(Ash.Error.Invalid, ~r/Invalid value provided as a keyset/, fn ->
        Ash.read!(User, action: :keyset, page: [limit: 1, after: keyset])
      end)
    end

    test "keysets are encrypted with the secret" do
      put_keyset_signing_secret("secret")

      %{results: [record]} =
        User
        |> Ash.Query.sort(name: :asc)
        |> Ash.read!(action: :keyset, page: [limit: 1])

      message = :erlang.term_to_binary([record.name, record.id])
      bytes = Base.decode64!(record.__metadata__.keyset)

      refute bytes =~ message
      refute bytes == :crypto.mac(:hmac, :sha256, "secret", message) <> message
    end

    test "signed keysets are not limited by max_keyset_byte_size" do
      put_keyset_signing_secret("secret")

      %{results: [%{id: id, __metadata__: %{keyset: keyset}}]} =
        Ash.read!(User, action: :keyset, page: [limit: 1])

      put_max_keyset_byte_size(1)

      %{results: [%{id: next_id}]} =
        Ash.read!(User, action: :keyset, page: [limit: 1, after: keyset])

      refute id == next_id
    end

    test "unsigned keysets are limited by max_keyset_byte_size" do
      %{results: [%{__metadata__: %{keyset: keyset}}]} =
        Ash.read!(User, action: :keyset, page: [limit: 1])

      put_max_keyset_byte_size(1)

      assert_raise(Ash.Error.Invalid, ~r/Invalid value provided as a keyset/, fn ->
        Ash.read!(User, action: :keyset, page: [limit: 1, after: keyset])
      end)
    end

    test "keyset pages work when sorted by an expression with no known type" do
      sort = [{Ash.Sort.expr_sort(name), :asc}]

      page = User |> Ash.Query.sort(sort) |> Ash.read!(action: :keyset, page: [limit: 3])
      assert Enum.map(page.results, & &1.name) == ["0", "1", "2"]

      next = Ash.page!(page, :next)
      assert Enum.map(next.results, & &1.name) == ["3", "4", "5"]
    end

    test "a keyset page sorted by values with no JSON form raises without a signing secret" do
      Ash.create!(Ash.Changeset.for_create(User, :create, %{name: "term", data: {:a, 1}}))

      assert_raise(Ash.Error.Unknown, ~r/sorted by :data.*keyset_signing_secret/s, fn ->
        User
        |> Ash.Query.sort(data: :asc)
        |> Ash.read!(action: :keyset, page: [limit: 1])
      end)

      results = User |> Ash.Query.sort(data: :asc) |> Ash.read!(action: :optional_keyset)
      refute Map.has_key?(Enum.find(results, &(&1.name == "term")).__metadata__, :keyset)
    end

    test "a keyset stream whose cursor has no JSON form raises instead of repeating its first batch" do
      put_default_page_type(:offset)

      for i <- 1..5 do
        Ash.create!(Ash.Changeset.for_create(User, :create, %{name: "term", data: {:a, i}}))
      end

      query =
        User
        |> Ash.Query.for_read(:both_required)
        |> Ash.Query.filter(name == "term")
        |> Ash.Query.sort(data: :asc)

      stream = fn opts ->
        query
        |> Ash.stream!([stream_with: :keyset] ++ opts)
        |> Stream.take(12)
        |> Enum.map(& &1.data)
      end

      assert_raise(Ash.Error.Unknown, ~r/sorted by :data.*keyset_signing_secret/s, fn ->
        stream.(batch_size: 2)
      end)

      # no cursor is needed when everything fits in one batch
      assert stream.(batch_size: 5) == for(i <- 1..5, do: {:a, i})

      put_keyset_signing_secret("secret")
      assert stream.(batch_size: 2) == for(i <- 1..5, do: {:a, i})
    end

    test "a bulk update that streams by a primary key with no JSON form raises instead of repeating its first batch" do
      put_default_page_type(:offset)

      for code <- ~w(a b c), do: Ash.create!(Coded, %{code: code})

      update = fn ->
        Ash.bulk_update!(Coded, :update, %{count: 1}, strategy: :stream, batch_size: 2)
      end

      assert_raise(Ash.Error.Unknown, ~r/sorted by :code.*keyset_signing_secret/s, update)
      assert Enum.map(Ash.read!(Coded), & &1.count) == [nil, nil, nil]

      put_keyset_signing_secret("secret")
      update.()
      assert Enum.map(Ash.read!(Coded), & &1.count) == [1, 1, 1]
    end

    test "an untyped expression sort over values with no JSON form names the expression and its type" do
      Ash.create!(Ash.Changeset.for_create(User, :create, %{name: "term", data: {:a, 1}}))

      assert_raise(
        Ash.Error.Unknown,
        ~r/sorted by the expression `data`.*Ash.Type.Term/s,
        fn ->
          User
          |> Ash.Query.sort([{Ash.Sort.expr_sort(data), :asc}])
          |> Ash.read!(action: :keyset, page: [limit: 1])
        end
      )
    end

    test "a keyset page sorted by values with no JSON form pages with a signing secret" do
      put_keyset_signing_secret("secret")

      for data <- [{:a, 1}, {:b, 2}] do
        Ash.create!(Ash.Changeset.for_create(User, :create, %{name: "term", data: data}))
      end

      page =
        User
        |> Ash.Query.filter(name == "term")
        |> Ash.Query.sort(data: :asc)
        |> Ash.read!(action: :keyset, page: [limit: 1])

      assert [%{data: {:a, 1}}] = page.results
      assert [%{data: {:b, 2}}] = Ash.page!(page, :next).results
    end

    test "values with no JSON form are encoded as signed terms with a signing secret" do
      put_keyset_signing_secret("secret")

      sort = [{:data, :asc}, {:id, :asc}]
      record = %{Ash.read_first!(User) | data: {:not, "json"}}

      [%{__metadata__: %{keyset: keyset}}] =
        Ash.Page.Keyset.data_with_keyset([record], User, sort)

      assert is_binary(keyset)
      assert {:ok, _} = Ash.Page.Keyset.filter(Ash.Query.new(User), keyset, sort, :after)
    end

    test "can ask for records before a specific keyset" do
      %{results: [%{id: id, __metadata__: %{keyset: keyset}}]} =
        Ash.read!(User, action: :keyset, page: [limit: 1])

      %{results: [%{id: next_id, __metadata__: %{keyset: keyset2}}]} =
        Ash.read!(User, action: :keyset, page: [limit: 1, after: keyset])

      refute id == next_id

      %{results: [%{id: before_id}]} =
        Ash.read!(User, action: :keyset, page: [limit: 1, before: keyset2])

      assert id == before_id
    end

    test "can ask for records before a specific keyset, with the sort order honored" do
      %{results: users} =
        User |> Ash.Query.sort(:name) |> Ash.read!(action: :keyset, page: [limit: 100])

      users = Enum.sort_by(users, & &1.name)
      last_user = List.last(users)

      %{results: results} =
        User
        |> Ash.Query.sort(:name)
        |> Ash.read!(action: :keyset, page: [limit: 2, before: last_user.__metadata__.keyset])

      assert Enum.map(results, & &1.name) == [
               "7",
               "8"
             ]
    end

    test "can ask for records before a specific keyset, with the full count shown" do
      %{results: users} =
        User |> Ash.Query.sort(:name) |> Ash.read!(action: :keyset, page: [limit: 100])

      users = Enum.sort_by(users, & &1.name)
      last_user = List.last(users)
      assert Enum.count(users) == 10

      assert %{count: 10} =
               User
               |> Ash.Query.sort(:name)
               |> Ash.read!(
                 action: :keyset,
                 page: [count: true, limit: 2, before: last_user.__metadata__.keyset]
               )
    end

    test "pagination works with a sort applied" do
      page =
        User
        |> Ash.Query.filter(name == "4")
        |> Ash.Query.sort(:name)
        |> Ash.read!(page: [limit: 1])

      keyset = Enum.at(page.results, 0).__metadata__.keyset

      names =
        User
        |> Ash.Query.sort(:name)
        |> Ash.read!(page: [after: keyset, limit: 5])
        |> Map.get(:results)
        |> Enum.map(& &1.name)

      assert names == ["5", "6", "7", "8", "9"]
    end

    test "pagination works with a :desc sort applied" do
      page =
        User
        |> Ash.Query.filter(name == "4")
        |> Ash.Query.sort(name: :desc)
        |> Ash.read!(page: [limit: 1])

      keyset = Enum.at(page.results, 0).__metadata__.keyset

      names =
        User
        |> Ash.Query.sort(:name)
        |> Ash.read!(page: [after: keyset, limit: 5])
        |> Map.get(:results)
        |> Enum.map(& &1.name)

      assert names == ["5", "6", "7", "8", "9"]
    end

    test "pagination works with a sort applied that uses an aggregate" do
      page =
        User
        |> Ash.Query.filter(count_of_posts == 4)
        |> Ash.Query.sort(:name)
        |> Ash.read!(page: [limit: 1])

      keyset = Enum.at(page.results, 0).__metadata__.keyset

      page =
        User
        |> Ash.Query.sort(:count_of_posts)
        |> Ash.read!(page: [after: keyset, limit: 4])

      names =
        page
        |> Map.get(:results)
        |> Enum.map(& &1.name)

      assert names == ["5", "6", "7", "8"]
      assert page.more?
    end

    test "pagination more? is false when there are no more records" do
      page =
        User
        |> Ash.Query.filter(count_of_posts == 5)
        |> Ash.Query.sort(:name)
        |> Ash.read!(page: [limit: 1])

      keyset = Enum.at(page.results, 0).__metadata__.keyset

      page =
        User
        |> Ash.Query.sort(:count_of_posts)
        |> Ash.read!(page: [after: keyset, limit: 4])

      names =
        page
        |> Map.get(:results)
        |> Enum.map(& &1.name)

      assert names == ["6", "7", "8", "9"]
      refute page.more?
    end

    test "pagination works with a sort applied that uses an aggregate using `before`" do
      page =
        User
        |> Ash.Query.filter(count_of_posts == 4)
        |> Ash.Query.sort(:name)
        |> Ash.read!(page: [limit: 1])

      keyset = Enum.at(page.results, 0).__metadata__.keyset

      page =
        User
        |> Ash.Query.sort(:count_of_posts)
        |> Ash.read!(page: [before: keyset, limit: 3])

      names =
        page
        |> Map.get(:results)
        |> Enum.map(& &1.name)

      assert names == ["1", "2", "3"]
      assert page.more?

      page =
        User
        |> Ash.Query.sort(:count_of_posts)
        |> Ash.read!(page: [after: keyset, limit: 4])

      names =
        page
        |> Map.get(:results)
        |> Enum.map(& &1.name)

      assert names == ["5", "6", "7", "8"]
      assert page.more?
    end

    test "pagination more? is false when there are no more records using `before`" do
      page =
        User
        |> Ash.Query.filter(count_of_posts == 4)
        |> Ash.Query.sort(:name)
        |> Ash.read!(page: [limit: 1])

      keyset = Enum.at(page.results, 0).__metadata__.keyset

      page =
        User
        |> Ash.Query.sort(:count_of_posts)
        |> Ash.read!(page: [before: keyset, limit: 4])

      names =
        page
        |> Map.get(:results)
        |> Enum.map(& &1.name)

      assert names == ["0", "1", "2", "3"]
      refute page.more?
    end

    test "pagination works with a sort applied that uses an aggregate desc" do
      User
      |> Ash.Query.load(:count_of_posts)
      |> Ash.read!(page: [limit: 10])
      |> Map.get(:results)
      |> Enum.map(&{&1.name, &1.count_of_posts})

      page =
        User
        |> Ash.Query.filter(count_of_posts == 4)
        |> Ash.Query.sort(:name)
        |> Ash.read!(page: [limit: 1])

      keyset = Enum.at(page.results, 0).__metadata__.keyset

      names =
        User
        |> Ash.Query.sort(count_of_posts: :desc)
        |> Ash.read!(page: [after: keyset, limit: 5])
        |> Map.get(:results)
        |> Enum.map(& &1.name)

      assert names == ["3", "2", "1", "0"]
    end

    test "pagination works with a sort applied that uses a calculation with arguments" do
      page =
        User
        |> Ash.Query.filter(name_with_arg(does_nothing: true) == "4")
        |> Ash.Query.sort(name_with_arg: %{does_nothing: true})
        |> Ash.read!(page: [limit: 1])

      keyset = Enum.at(page.results, 0).__metadata__.keyset

      names =
        User
        |> Ash.Query.sort(name_with_arg: %{does_nothing: true})
        |> Ash.read!(page: [after: keyset, limit: 5])
        |> Map.get(:results)
        |> Enum.map(& &1.name)

      assert names == ["5", "6", "7", "8", "9"]
    end

    test "pagination utilities work with a sort applied that uses a calculation with arguments" do
      assert %{results: [%{name_with_arg: "5"}]} =
               User
               |> Ash.Query.sort(name_with_arg: %{does_nothing: true})
               |> Ash.Query.load(name_with_arg: %{does_nothing: true})
               |> Ash.read!(page: [limit: 1, offset: 4])
               |> Ash.page!(:next)
    end

    test "pagination works with a sort applied that uses a calculation desc" do
      page =
        User
        |> Ash.Query.filter(name_with_arg(does_nothing: true) == "4")
        |> Ash.Query.sort(name_with_arg: {%{does_nothing: true}, :desc})
        |> Ash.read!(page: [limit: 1])

      keyset = Enum.at(page.results, 0).__metadata__.keyset

      names =
        User
        |> Ash.Query.sort(name_with_arg: {%{does_nothing: true}, :desc})
        |> Ash.read!(page: [after: keyset, limit: 5])
        |> Map.get(:results)
        |> Enum.map(& &1.name)

      assert names == ["3", "2", "1", "0"]
    end

    test "pagination works with a reversed sort applied" do
      page =
        User
        |> Ash.Query.filter(name == "5")
        |> Ash.Query.sort(name: :desc)
        |> Ash.read!(page: [limit: 1])

      keyset = Enum.at(page.results, 0).__metadata__.keyset

      names =
        User
        |> Ash.Query.sort(name: :desc)
        |> Ash.read!(page: [after: keyset, limit: 5])
        |> Map.get(:results)
        |> Enum.map(& &1.name)

      assert names == ["4", "3", "2", "1", "0"]
    end

    test "pagination works with a filter" do
      page =
        User
        |> Ash.Query.filter(name == "5")
        |> Ash.Query.sort(name: :desc)
        |> Ash.read!(page: [limit: 1])

      keyset = Enum.at(page.results, 0).__metadata__.keyset

      names =
        User
        |> Ash.Query.sort(name: :desc)
        |> Ash.Query.filter(name != "4")
        |> Ash.read!(page: [after: keyset, limit: 5])
        |> Map.get(:results)
        |> Enum.map(& &1.name)

      assert names == ["3", "2", "1", "0"]
    end

    test "the next page can be fetched" do
      assert %{results: [%{name: "4"}]} =
               page =
               User
               |> Ash.Query.sort(name: :desc)
               |> Ash.Query.filter(name in ["4", "3", "2", "1", "0"])
               |> Ash.read!(page: [limit: 1])

      assert %{results: [%{name: "3"}]} = Ash.page!(page, :next)
    end

    test "the previous page can be fetched" do
      assert %{results: [%{name: "4"}]} =
               page =
               User
               |> Ash.Query.sort(name: :desc)
               |> Ash.Query.filter(name in ["4", "3", "2", "1", "0"])
               |> Ash.read!(page: [limit: 1], action: :optional_keyset)

      assert %{results: [%{name: "3"}]} = page = Ash.page!(page, :next)
      assert %{results: [%{name: "4"}]} = Ash.page!(page, :prev)
    end

    test "the first page can be fetched" do
      assert %{results: [%{name: "4"}]} =
               page =
               User
               |> Ash.Query.sort(name: :desc)
               |> Ash.Query.filter(name in ["4", "3", "2", "1", "0"])
               |> Ash.read!(page: [limit: 1])

      assert %{results: [%{name: "3"}]} = page = Ash.page!(page, :next)
      assert %{results: [%{name: "4"}]} = Ash.page!(page, :first)
    end

    test "the same page can be re-fetched" do
      assert %{results: [%{name: "4"}]} =
               page =
               User
               |> Ash.Query.sort(name: :desc)
               |> Ash.Query.filter(name in ["4", "3", "2", "1", "0"])
               |> Ash.read!(page: [limit: 1])

      assert %{results: [%{name: "3"}]} = page = Ash.page!(page, :next)
      assert %{results: [%{name: "3"}]} = Ash.page!(page, :self)
    end

    test "the prev request right after the initial query remains the same as the initial result (like offset pagination)" do
      assert %{results: [%{name: "4"}]} =
               page =
               User
               |> Ash.Query.sort(name: :desc)
               |> Ash.Query.filter(name in ["4", "3", "2", "1", "0"])
               |> Ash.read!(action: :keyset, page: [limit: 1])

      assert %{results: [%{name: "4"}]} = Ash.page!(page, :prev)
    end
  end

  describe "when both are supported" do
    setup do
      for i <- 0..9 do
        Ash.create!(Ash.Changeset.for_create(User, :create, %{name: "#{i}"}))
      end

      :ok
    end

    test "it defaults to keyset pagination" do
      assert %Ash.Page.Keyset{} = Ash.read!(User, action: :both_optional, page: [limit: 10])
    end

    test "it adds a keyset to the records, even though it returns an offset page" do
      for result <- Ash.read!(User, action: :both_optional, page: [limit: 10]).results do
        refute is_nil(result.__metadata__.keyset)
      end
    end

    test "invalid page options are an invalid error, like Ash.Query.page/2" do
      for page <- [
            [after: "x", offset: 1],
            [limit: 0],
            [limit: -1],
            [limit: "x"],
            [limit: 1, offset: -1],
            "x"
          ] do
        assert {:error, %Ash.Error.Invalid{errors: [%Ash.Error.Query.InvalidPage{page: ^page}]}} =
                 Ash.read(User, action: :both_optional, page: page)

        assert {:error, %Ash.Error.Invalid{errors: [%Ash.Error.Query.InvalidPage{page: ^page}]}} =
                 Ash.read_one(User, action: :both_optional, page: page)
      end
    end
  end

  describe "when the limit exceeds max_page_size" do
    setup do
      for i <- 0..9 do
        Ash.create!(Ash.Changeset.for_create(User, :create, %{name: "#{i}"}))
      end

      :ok
    end

    test "offset pages are capped and report more?" do
      page = Ash.read!(User, action: :small_max_page_size, page: [limit: 100, offset: 0])

      assert %Ash.Page.Offset{limit: 3, more?: true} = page
      assert length(page.results) == 3
      assert length(Ash.page!(page, :next).results) == 3
    end

    test "keyset pages are capped and report more?" do
      page = Ash.read!(User, action: :small_max_page_size, page: [limit: 100])

      assert %Ash.Page.Keyset{limit: 3, more?: true} = page
      assert length(page.results) == 3
      assert length(Ash.page!(page, :next).results) == 3
    end

    test "the last capped page reports no more" do
      page = Ash.read!(User, action: :small_max_page_size, page: [limit: 100, offset: 9])

      assert %Ash.Page.Offset{limit: 3, more?: false} = page
      assert length(page.results) == 1
    end
  end

  describe "Ash.unpaginated_read/2" do
    setup do
      for i <- 0..9 do
        Ash.create!(Ash.Changeset.for_create(User, :create, %{name: "#{i}"}))
      end

      :ok
    end

    test "reads every record from an action that requires pagination" do
      assert {:ok, users} = Ash.unpaginated_read(User, action: :offset)
      assert length(users) == 10
    end

    test "doesn't apply the action's default limit" do
      assert length(Ash.unpaginated_read!(User, action: :paginate_by_default)) == 10
    end

    test "ignores page options on the query, but not its limit" do
      assert length(
               User
               |> Ash.Query.page(limit: 2)
               |> Ash.unpaginated_read!(action: :offset)
             ) == 10

      assert length(
               User
               |> Ash.Query.limit(4)
               |> Ash.unpaginated_read!(action: :offset)
             ) == 4
    end

    test "doesn't accept page options" do
      assert {:error, error} = Ash.unpaginated_read(User, action: :offset, page: [limit: 2])
      assert Exception.message(error) =~ "unknown options [:page]"
    end
  end

  describe "loading with pagination" do
    test "it does not paginate loads" do
      user = Ash.create!(Ash.Changeset.for_create(User, :create, %{name: "user"}))
      Ash.create!(Ash.Changeset.for_create(Post, :create, %{user_id: user.id}))

      assert [_ | _] =
               user
               |> Ash.load!([posts: :user], tenant: nil, actor: nil)
               |> Map.get(:posts)
    end
  end

  describe "Query.page/2" do
    setup do
      users =
        for i <- 0..9 do
          user = Ash.create!(Ash.Changeset.for_create(User, :create, %{name: "#{i}"}))

          if i != 0 do
            for x <- 1..i do
              Ash.create!(
                Ash.Changeset.for_create(Post, :create, %{body: "#{i}-#{x}", user_id: user.id})
              )
            end
          end
        end

      [users: users]
    end

    test "works with offset pagination" do
      assert User
             |> Ash.Query.page(false)
             |> Ash.read!(action: :optional_offset)
             |> Enum.count() == 10

      assert User
             |> Ash.Query.page(limit: 5)
             |> Ash.read!(action: :optional_offset)
             |> Map.fetch!(:results)
             |> Enum.count() == 5
    end

    test "works with keyset pagination" do
      assert User
             |> Ash.Query.page(false)
             |> Ash.read!(action: :optional_keyset)
             |> Enum.count() == 10

      assert User
             |> Ash.Query.page(limit: 5)
             |> Ash.read!(action: :optional_keyset)
             |> Map.fetch!(:results)
             |> Enum.count() == 5
    end

    test "allows retrieving the pages with Ash.page!/2" do
      assert %{results: [%{name: "4"}]} =
               page =
               User
               |> Ash.Query.sort(name: :desc)
               |> Ash.Query.filter(name in ["4", "3", "2", "1", "0"])
               |> Ash.Query.page(limit: 1)
               |> Ash.read!()

      assert %{results: [%{name: "3"}]} = Ash.page!(page, :next)
    end

    test "gets overridden by opts" do
      assert User
             |> Ash.Query.page(limit: 5)
             |> Ash.read!(page: [limit: 3])
             |> Map.fetch!(:results)
             |> Enum.count() == 3
    end
  end

  describe "counting" do
    test "counts synchronously when async is disabled" do
      disable_async? = Application.get_env(:ash, :disable_async?)
      Application.put_env(:ash, :disable_async?, true)
      on_exit(fn -> Application.put_env(:ash, :disable_async?, disable_async?) end)

      reject(&Ash.ProcessHelpers.async/2)

      assert Ash.read!(User, action: :optional_offset, page: [limit: 1, count: true]).count ==
               0
    end

    test "counts asynchronously when async is enabled" do
      disable_async? = Application.get_env(:ash, :disable_async?)
      Application.put_env(:ash, :disable_async?, false)
      on_exit(fn -> Application.put_env(:ash, :disable_async?, disable_async?) end)

      stub(Ash.DataLayer, :in_transaction?, fn _ -> false end)

      stub(Ash.DataLayer, :can?, fn
        :async_engine, _ -> true
        feature, resource -> Mimic.call_original(Ash.DataLayer, :can?, [feature, resource])
      end)

      expect(
        Ash.ProcessHelpers,
        :async,
        1,
        &Mimic.call_original(Ash.ProcessHelpers, :async, [&1, &2])
      )

      assert Ash.read!(User, action: :optional_offset, page: [limit: 1, count: true]).count ==
               0
    end
  end

  defp put_keyset_signing_secret(secret) do
    previous = Application.get_env(:ash, :keyset_signing_secret)
    Application.put_env(:ash, :keyset_signing_secret, secret)
    on_exit(fn -> Application.put_env(:ash, :keyset_signing_secret, previous) end)
  end

  defp put_default_page_type(type) do
    previous = Application.get_env(:ash, :default_page_type)
    Application.put_env(:ash, :default_page_type, type)
    on_exit(fn -> Application.put_env(:ash, :default_page_type, previous) end)
  end

  defp put_max_keyset_byte_size(max_keyset_byte_size) do
    previous = Application.get_env(:ash, :max_keyset_byte_size)
    Application.put_env(:ash, :max_keyset_byte_size, max_keyset_byte_size)

    on_exit(fn ->
      if previous do
        Application.put_env(:ash, :max_keyset_byte_size, previous)
      else
        Application.delete_env(:ash, :max_keyset_byte_size)
      end
    end)
  end

  # Keysets are built before field policies run, so they must not reveal a value of a field
  # hidden by a field policy, or one of a field that isn't public.
  defmodule Employee do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets,
      authorizers: [Ash.Policy.Authorizer]

    ets do
      private? true
    end

    attributes do
      uuid_primary_key :id
      attribute :name, :string, public?: true, allow_nil?: false
      attribute :salary, :integer, public?: true, allow_nil?: false
      attribute :rank, :integer, allow_nil?: false
    end

    calculations do
      calculate :salary_for_actor, :integer, expr(salary + ^actor(:bonus)) do
        public? true
      end
    end

    actions do
      defaults [:destroy, create: [:name, :salary, :rank]]

      read :read do
        primary? true
        pagination keyset?: true, required?: false
      end
    end

    policies do
      policy always() do
        authorize_if always()
      end
    end

    field_policies do
      # an actor only sees their own salary
      field_policy [:salary, :salary_for_actor] do
        authorize_if expr(name == ^actor(:name))
      end

      field_policy :* do
        authorize_if always()
      end
    end
  end

  defp create_employees(_context) do
    for {name, salary, rank} <- [{"a", 50_000, 3}, {"b", 123_456, 1}, {"c", 99_999, 2}] do
      Ash.create!(Employee, %{name: name, salary: salary, rank: rank}, authorize?: false)
    end

    :ok
  end

  @actor %{name: "a", bonus: 0}

  defp page(query, page_opts, actor \\ @actor) do
    Ash.read!(query, actor: actor, page: page_opts)
  end

  # every page of one record, following `after` keysets
  defp names_by_page(query, actor \\ @actor) do
    Stream.unfold(page(query, [limit: 1], actor), fn
      nil ->
        nil

      %{results: []} ->
        nil

      %{results: [record], more?: more?} ->
        next =
          if more?, do: page(query, [limit: 1, after: record.__metadata__.keyset], actor)

        {record, next}
    end)
    |> Enum.map(& &1.name)
  end

  defp decode_json(keyset), do: keyset |> Base.decode64!() |> Jason.decode!()

  describe "keyset secrecy without a signing secret" do
    setup :create_employees

    test "a keyset sorted by a public field holds its values" do
      %{results: [record]} = page(Ash.Query.sort(Employee, name: :asc), limit: 1)
      assert decode_json(record.__metadata__.keyset) == ["a", record.id]
    end

    test "a keyset never holds a value hidden by a field policy" do
      %{results: records} = page(Ash.Query.sort(Employee, salary: :desc), limit: 3)

      for record <- records do
        decoded = decode_json(record.__metadata__.keyset)

        if record.name == "a" do
          assert decoded == [50_000, record.id]
        else
          assert %Ash.ForbiddenField{} = record.salary
          assert decoded == %{"ref" => [record.id]}
        end
      end
    end

    test "pages sorted by a field hidden by a field policy follow each other" do
      assert names_by_page(Ash.Query.sort(Employee, salary: :desc)) == ["b", "c", "a"]
      assert names_by_page(Ash.Query.sort(Employee, salary: :asc)) == ["a", "c", "b"]
    end

    test "a keyset never holds the value of a field that isn't public" do
      %{results: records} = page(Ash.Query.sort(Employee, rank: :asc), limit: 3)

      for record <- records do
        assert decode_json(record.__metadata__.keyset) == %{"ref" => [record.id]}
      end
    end

    test "pages sorted by a field that isn't public follow each other" do
      assert names_by_page(Ash.Query.sort(Employee, rank: :asc)) == ["b", "c", "a"]
    end

    test "a keyset sorted by an expression over a field that isn't public refers to its record" do
      query = Ash.Query.sort(Employee, [{Ash.Sort.expr_sort(rank * -1, :integer), :asc}])
      %{results: [record | _]} = page(query, limit: 3)

      assert decode_json(record.__metadata__.keyset) == %{"ref" => [record.id]}
      assert names_by_page(query) == ["a", "c", "b"]
    end

    test "pages sorted by a calculation are computed with the inputs of the read" do
      query = Ash.Query.sort(Employee, salary_for_actor: :desc)
      actor = %{name: "a", bonus: 7}

      %{results: records} = page(query, [limit: 3], actor)
      assert Enum.any?(records, &match?(%{__metadata__: %{keyset: _}}, &1))
      assert names_by_page(query, actor) == ["b", "c", "a"]
    end

    test "a keyset that refers to a deleted record is rejected" do
      %{results: [record]} = page(Ash.Query.sort(Employee, rank: :asc), limit: 1)
      Ash.destroy!(record, authorize?: false)

      assert_raise Ash.Error.Invalid, ~r/Invalid value provided as a keyset/, fn ->
        page(Ash.Query.sort(Employee, rank: :asc),
          limit: 1,
          after: record.__metadata__.keyset
        )
      end
    end

    test "a keyset that refers to a record that doesn't exist is rejected" do
      keyset = Base.encode64(Jason.encode!(%{"ref" => [Ash.UUID.generate()]}))

      assert_raise Ash.Error.Invalid, ~r/Invalid value provided as a keyset/, fn ->
        page(Ash.Query.sort(Employee, rank: :asc), limit: 1, after: keyset)
      end
    end
  end

  describe "keyset secrecy with a signing secret" do
    setup :create_employees

    setup do
      put_keyset_signing_secret("secret")
    end

    test "keysets are encrypted" do
      %{results: records} = page(Ash.Query.sort(Employee, salary: :desc), limit: 3)

      for record <- records do
        bytes = Base.decode64!(record.__metadata__.keyset)
        refute bytes =~ :erlang.term_to_binary(record.id)
        refute bytes =~ :erlang.term_to_binary(123_456)
        refute bytes =~ :erlang.term_to_binary(99_999)
      end
    end

    test "pages sorted by fields the actor may not see follow each other" do
      assert names_by_page(Ash.Query.sort(Employee, salary: :desc)) == ["b", "c", "a"]
      assert names_by_page(Ash.Query.sort(Employee, rank: :asc)) == ["b", "c", "a"]
    end

    test "a keyset that is only signed is still accepted" do
      %{results: [first, second | _]} = page(Ash.Query.sort(Employee, name: :asc), limit: 3)

      message = :erlang.term_to_binary([first.name, first.id])
      signed = Base.encode64(:crypto.mac(:hmac, :sha256, "secret", message) <> message)

      assert %{results: [%{id: id}]} =
               page(Ash.Query.sort(Employee, name: :asc), limit: 1, after: signed)

      assert id == second.id
    end

    test "a tampered keyset is rejected" do
      %{results: [record]} = page(Ash.Query.sort(Employee, name: :asc), limit: 1)
      <<head::binary-size(20), byte, rest::binary>> = Base.decode64!(record.__metadata__.keyset)
      tampered = Base.encode64(<<head::binary, Bitwise.bxor(byte, 1), rest::binary>>)

      assert_raise Ash.Error.Invalid, ~r/Invalid value provided as a keyset/, fn ->
        page(Ash.Query.sort(Employee, name: :asc), limit: 1, after: tampered)
      end
    end
  end
end
