# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Actions.Read.AsyncLimiterTest do
  @moduledoc false
  use ExUnit.Case, async: true

  require Ash.Query

  alias Ash.Actions.Read.AsyncLimiter

  defmodule Domain do
    @moduledoc false
    use Ash.Domain, validate_config_inclusion?: false

    resources do
      allow_unregistered? true
    end
  end

  defmodule Rendezvous do
    @moduledoc """
    Reports that it started, then blocks until released.

    Every participant is only released once all of them have started, so a read that runs them
    one after the other never gets past the first.
    """
    def wait(%{shared: %{controller: controller}}, name) do
      send(controller, {:started, name, self()})

      receive do
        :release -> :ok
      after
        2_000 -> raise "#{name} was never released"
      end
    end

    def wait(_context, _name), do: :ok
  end

  defmodule BlockingCalculation do
    @moduledoc false
    use Ash.Resource.Calculation

    @impl true
    def calculate(records, opts, context) do
      if context.source_context[:shared][:fail?], do: raise("calculation failed")

      Rendezvous.wait(context.source_context, opts[:name])
      Enum.map(records, fn _ -> opts[:name] end)
    end
  end

  defmodule Comment do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets,
      primary_read_warning?: false,
      validate_domain_inclusion?: false

    actions do
      defaults create: :*

      read :read do
        primary? true

        prepare fn query, _ ->
          Ash.Query.before_action(query, fn query ->
            Rendezvous.wait(query.context, query.context.accessing_from.name)
            query
          end)
        end
      end
    end

    attributes do
      uuid_primary_key :id
      attribute :post_id, :uuid, public?: true
    end
  end

  defmodule Post do
    @moduledoc false
    use Ash.Resource,
      domain: Domain,
      data_layer: Ash.DataLayer.Ets,
      validate_domain_inclusion?: false

    actions do
      defaults [:read, create: :*]
    end

    attributes do
      uuid_primary_key :id
    end

    relationships do
      has_many :comments, Comment, destination_attribute: :post_id
      has_many :other_comments, Comment, destination_attribute: :post_id
      has_many :same, __MODULE__, source_attribute: :id, destination_attribute: :id
    end

    calculations do
      calculate :first, :atom, {BlockingCalculation, name: :first} do
        async? true
      end

      calculate :second, :atom, {BlockingCalculation, name: :second} do
        async? true
      end
    end
  end

  describe "data_layer_query/2" do
    # Not a private ets table, because those are never read concurrently
    setup do
      %{post: Ash.create!(Post, %{})}
    end

    test "building a query does not start a limiter" do
      links = links()

      %{ash_query: ash_query} =
        Ash.data_layer_query!(Ash.Query.load(Post, [:comments, :other_comments, :first, :second]))

      assert links() == links
      refute ash_query.context[:private][:async_limiter]
    end

    test "a process that builds a query and exits normally leaves nothing behind" do
      test = self()

      {pid, ref} =
        spawn_monitor(fn ->
          Ash.data_layer_query!(Ash.Query.load(Post, [:comments, :other_comments]))
          send(test, {:links, links()})
        end)

      assert_receive {:links, links}, 2_000
      assert_receive {:DOWN, ^ref, :process, ^pid, :normal}, 2_000
      refute Enum.any?(links, &(is_pid(&1) and Process.alive?(&1)))
    end

    test "running and loading does not leave a limiter behind", %{post: post} do
      links = links()

      dlq =
        Post
        |> Ash.Query.filter(id == ^post.id)
        |> Ash.Query.load([:comments, :other_comments])
        |> Ash.data_layer_query!()

      # the same query can be loaded any number of times
      for _ <- 1..2 do
        {:ok, results} = dlq.run.(dlq.query)
        assert {:ok, [%{comments: [], other_comments: []}]} = dlq.load.(dlq.ash_query, results)
      end

      assert links() == links
    end

    test "a load that raises does not leave a limiter behind", %{post: post} do
      links = links()

      dlq =
        Post
        |> Ash.Query.filter(id == ^post.id)
        |> Ash.Query.load([:first, :second])
        |> Ash.Query.set_context(%{shared: %{fail?: true}})
        |> Ash.data_layer_query!()

      {:ok, results} = dlq.run.(dlq.query)

      assert_raise RuntimeError, ~r/calculation failed/, fn ->
        dlq.load.(dlq.ash_query, results)
      end

      assert links() == links
    end

    for {kind, load} <- [
          # relationships are all loaded before any calculation starts
          relationships: [[:comments, :other_comments]],
          calculations: [[:first, :second]],
          mixed: [[:comments, :other_comments], [:first, :second]]
        ] do
      test "loads #{kind} concurrently, like a regular read", %{post: post} do
        query = blocking_query(post, unquote(List.flatten(load)))

        assert_concurrent(unquote(load), fn -> Ash.read!(query) end)

        assert_concurrent(unquote(load), fn ->
          dlq = Ash.data_layer_query!(query)
          {:ok, results} = dlq.run.(dlq.query)
          {:ok, results} = dlq.load.(dlq.ash_query, results)
          results
        end)
      end
    end

    test "loads concurrently after the process that built the query is gone", %{post: post} do
      load = [:comments, :other_comments]
      query = blocking_query(post, load)
      test = self()

      {builder, ref} =
        spawn_monitor(fn ->
          send(test, {:built, Ash.data_layer_query!(query)})
          exit(:shutdown)
        end)

      assert_receive {:built, dlq}, 2_000
      assert_receive {:DOWN, ^ref, :process, ^builder, :shutdown}, 2_000

      {:ok, results} = dlq.run.(dlq.query)

      assert_concurrent([load], fn ->
        {:ok, results} = dlq.load.(dlq.ash_query, results)
        results
      end)
    end

    test "loads concurrently after a limiter it was built under is stopped", %{post: post} do
      load = [:comments, :other_comments]
      {:ok, limiter} = AsyncLimiter.start_link(4)

      dlq =
        post
        |> blocking_query(load)
        |> Ash.Query.set_context(%{private: %{async_limiter: limiter}})
        |> Ash.data_layer_query!()

      Agent.stop(limiter)
      {:ok, results} = dlq.run.(dlq.query)

      assert_concurrent([load], fn ->
        {:ok, results} = dlq.load.(dlq.ash_query, results)
        results
      end)
    end

    test "respects `max_concurrency` when loading", %{post: post} do
      query = blocking_query(post, [:first, :second])

      # The limiter counts the calling process, so this leaves no room for a task.
      dlq = Ash.data_layer_query!(query, max_concurrency: 1)
      {:ok, results} = dlq.run.(dlq.query)

      task = Task.async(fn -> dlq.load.(dlq.ash_query, results) end)
      pid = task.pid

      assert_receive {:started, one, ^pid}, 2_000
      refute_receive {:started, _, _}, 100
      send(pid, :release)
      assert_receive {:started, other, ^pid}, 2_000
      send(pid, :release)

      assert Enum.sort([one, other]) == [:first, :second]
      assert {:ok, [%{first: :first, second: :second}]} = Task.await(task)
    end
  end

  describe "max_concurrency" do
    setup do
      %{post: Ash.create!(Post, %{})}
    end

    test "of zero runs everything in the calling process", %{post: post} do
      query = blocking_query(post, [:first, :second])
      assert_serial([:first, :second], fn -> Ash.read!(query, max_concurrency: 0) end)
    end

    # Reads with only one thing to load don't start a limiter, but a read nested in them does
    for {depth, load} <- [
          one: [same: [:first, :second]],
          two: [same: [same: [:first, :second]]]
        ] do
      test "is respected by reads nested #{depth} deep", %{post: post} do
        query = blocking_query(post, unquote(load))

        assert_serial([:first, :second], fn -> Ash.read!(query, max_concurrency: 1) end)

        assert_serial([:first, :second], fn ->
          dlq = Ash.data_layer_query!(query, max_concurrency: 1)
          {:ok, results} = dlq.run.(dlq.query)
          {:ok, results} = dlq.load.(dlq.ash_query, results)
          results
        end)

        assert_concurrent([[:first, :second]], fn -> Ash.read!(query, max_concurrency: 2) end)
        assert_concurrent([[:first, :second]], fn -> Ash.read!(query) end)
      end
    end
  end

  defp assert_serial(names, fun) do
    task = Task.async(fun)

    started =
      for _ <- names do
        assert_receive {:started, name, pid}, 2_000
        refute_receive {:started, _, _}, 100
        send(pid, :release)
        name
      end

    assert Enum.sort(started) == Enum.sort(names)
    assert [_] = Task.await(task)
  end

  defp blocking_query(post, load) do
    Post
    |> Ash.Query.filter(id == ^post.id)
    |> Ash.Query.load(load)
    |> Ash.Query.set_context(%{shared: %{controller: self()}})
  end

  # Nothing in a group is released until all of it has started, which can only happen concurrently.
  defp assert_concurrent(groups, fun) do
    task = Task.async(fun)

    for names <- groups do
      pids =
        for name <- names do
          assert_receive {:started, ^name, pid}, 1_000, "#{name} did not start concurrently"
          pid
        end

      assert length(Enum.uniq(pids)) == length(names)
      Enum.each(pids, &send(&1, :release))
    end

    assert [_] = Task.await(task)
  end

  defp links do
    {:links, links} = Process.info(self(), :links)
    Enum.sort(links)
  end

  test "await_at_least_one blocks for pending tasks instead of busy-spinning" do
    fast = Task.async(fn -> Process.sleep(50) end)
    slow = Task.async(fn -> Process.sleep(400) end)

    {:reductions, before} = Process.info(self(), :reductions)
    {complete, remaining} = AsyncLimiter.await_at_least_one([fast, slow])
    {:reductions, aft} = Process.info(self(), :reductions)

    assert length(complete) == 1
    assert [%Task{}] = remaining

    assert aft - before < 500_000

    Task.shutdown(slow)
  end
end
