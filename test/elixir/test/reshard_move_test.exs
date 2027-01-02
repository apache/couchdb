defmodule ReshardMoveTest do
  use CouchTestCase
  import ReshardHelpers

  @moduletag :cluster_test

  @moduledoc """
  Move shards to another node with the "move" resharding job.

  Note: we need a 3 node setup,  run with `make elixir-cluster`!
  """

  @docs 200
  @new_docs 10

  setup do
    db = random_db_name()
    # With q=3 and n=2 each of the three nodes has no copy of one range
    {:ok, _} = create_db(db, query: %{q: 3, n: 2})

    set_config({"reshard", "replication_batch_size", "10"})

    on_exit(fn ->
      reset_reshard_state()
      delete_db(db)
    end)

    {:ok, [db: db]}
  end

  test "move shard to another node", context do
    move_shard(context[:db], "true")
  end

  test "move shard without file copy", context do
    move_shard(context[:db], "false")
  end

  defp move_shard(db, file_copy) do
    set_config({"reshard", "move_file_copy", file_copy})
    nodes = cluster_nodes()
    assert length(nodes) == 3

    add_docs(1..@docs, db)

    ddoc = %{
      _id: "_design/v",
      views: %{
        by_int: %{
          map: "function(doc) {if (doc.integer) {emit(doc.integer, null);}}",
          reduce: "_count"
        }
      }
    }

    resp = Couch.put("/#{db}/_design/v", body: ddoc)
    assert resp.status_code in [201, 202]
    assert view_count(base_url(), db) == @docs

    resp = Couch.put("/#{db}/_local/ckpt", body: %{seq: "abc", n: 1})
    assert resp.status_code == 201

    purge_doc(db, "1")

    since = changes(base_url(), db)["last_seq"]
    {range, source, other, target} = pick_move(db, nodes, since)
    assert {String.to_atom(source), range_ints(range)} in seq_shards(since)

    new_ids = Enum.map(add_docs((@docs + 1)..(@docs + @new_docs), db), & &1[:_id])

    source_uuid = shard_uuid(source, shard_name(db, range))
    other_uuid = shard_uuid(other, shard_name(db, range))
    assert source_uuid != other_uuid
    source_seq = shard_seq(source, shard_name(db, range))

    resp = post_move_job(db, source, range, target)
    assert resp.status_code == 201
    [job] = resp.body
    assert job["ok"] == true
    assert job["node"] == source
    shard = job["shard"]
    assert shard == shard_name(db, range)
    id = job["id"]

    wait_job_completed(id)

    resp = get_job(id)
    assert resp.status_code == 200
    body = resp.body
    assert body["type"] == "move"
    assert body["node"] == source
    assert body["target_node"] == target
    assert body["source"] == shard
    assert body["target"] == [shard]
    assert body["job_state"] == "completed"
    assert body["split_state"] == "completed"

    # By now target should have replaced the source in the shard map
    map = shard_map(db)
    assert map["by_range"][range] == Enum.sort([other, target])
    refute range in Map.get(map["by_node"], source, [])
    assert range in map["by_node"][target]

    assert Enum.take(map["changelog"], -2) == [
             ["add", range, target],
             ["remove", range, source]
           ]

    resp = Couch.get("/#{db}/_shards")
    assert resp.status_code == 200
    assert resp.body["shards"][range] == Enum.sort([other, target])

    # If we do a file copy we keep the same uuid
    same_uuid = shard_uuid(target, shard) == source_uuid
    assert same_uuid == (file_copy == "true")
    assert shard_uuid(other, shard) == other_uuid

    # The target is above the last sequence of the source
    assert shard_seq(target, shard) > source_seq

    # Every node returns the same docs, view rows, local doc and purge
    expected_docs = @docs + @new_docs + 1 - 1
    expected_rows = @docs + @new_docs - 1

    Enum.each(nodes, fn node ->
      url = node_url(node)
      assert db_info(url, db)["doc_count"] == expected_docs
      assert view_count(url, db) == expected_rows
      assert all_docs_total(url, db) == expected_docs
      assert Couch.get("#{url}/#{db}/_local/ckpt").body["n"] == 1
      assert Couch.get("#{url}/#{db}/1").status_code == 404

      # Check for rewinds, we want 0 rewinds
      results = changes(url, db, %{since: since})["results"]
      ids = Enum.map(results, & &1["id"])
      assert MapSet.subset?(MapSet.new(new_ids), MapSet.new(ids))
      assert length(results) < 30
    end)

    # We can write to the target
    resp = Couch.put("#{node_url(target)}/#{db}/after-move", body: %{a: 1})
    assert resp.status_code in [201, 202]
    assert db_info(base_url(), db)["doc_count"] == expected_docs + 1

    resp = remove_job(id)
    assert resp.status_code == 200
    assert get_jobs() == []
  end

  test "move job validation", context do
    db = context[:db]
    nodes = cluster_nodes()
    [{range, [source, other]} | _] = Enum.sort(shard_map(db)["by_range"])
    [target] = nodes -- [source, other]

    # other node has a copy already, so we fail
    resp = post_move_job(db, source, range, other)
    assert resp.status_code == 500
    [job] = resp.body
    assert job["node"] == source
    assert job["error"] =~ "target_node_already_has_range"

    # No such source node
    body = %{:type => :move, :db => db, :range => range, :target_node => target}
    resp = Couch.post("/_reshard/jobs", body: body)
    assert resp.status_code == 400

    # We didn't specify a target
    body = %{:type => :move, :db => db, :node => source, :range => range}
    resp = Couch.post("/_reshard/jobs", body: body)
    assert resp.status_code == 400

    # We got a whacky target name
    resp = post_move_job(db, source, range, "nosuchnode@127.0.0.1")
    assert resp.status_code == 400

    # target has to be different than source
    resp = post_move_job(db, source, range, source)
    assert resp.status_code == 400

    assert get_jobs() == []
    assert shard_map(db)["by_range"][range] == Enum.sort([source, other])
  end

  # Get a sequence, unpack it then move one of the shards in the sequence. With
  # multiple nodes we don't know which copy will return for which range. So do
  # we seq unpack hack.
  #
  # The target is the last node: the last copy of a range by node name takes
  # over for a missing one, so the feed continues on the target.
  defp pick_move(db, nodes, since) do
    target = List.last(nodes)
    by_range = shard_map(db)["by_range"]
    {range, holders} = Enum.find(by_range, fn {_, holders} -> target not in holders end)
    referenced = seq_shards(since)

    [source] =
      Enum.filter(holders, &({String.to_atom(&1), range_ints(range)} in referenced))

    [other] = holders -- [source]
    {range, source, other, target}
  end

  # Various helpers

  defp cluster_nodes do
    resp = Couch.get("/_membership")
    assert resp.status_code == 200
    assert Enum.sort(resp.body["all_nodes"]) == Enum.sort(resp.body["cluster_nodes"])
    Enum.sort(resp.body["all_nodes"])
  end

  defp base_url do
    Couch.Http.base_url()
  end

  defp node_url(node) do
    resp = Couch.get("/_node/#{node}/_config/chttpd/port")
    assert resp.status_code == 200
    "http://127.0.0.1:#{resp.body}"
  end

  defp shard_map(db) do
    resp = Couch.get("/_node/_local/_dbs/#{db}")
    assert resp.status_code == 200
    resp.body
  end

  defp shard_name(db, range) do
    "shards/#{range}/#{db}#{List.to_string(shard_map(db)["shard_suffix"])}"
  end

  # Get the uuid of a shard copy by reading the local db info remotely
  defp shard_uuid(node, shard) do
    resp = Couch.get("/_node/#{node}/#{URI.encode_www_form(shard)}")
    assert resp.status_code == 200
    assert is_binary(resp.body["uuid"])
    resp.body["uuid"]
  end

  defp shard_seq(node, shard) do
    resp = Couch.get("/_node/#{node}/#{URI.encode_www_form(shard)}")
    assert resp.status_code == 200
    assert is_integer(resp.body["update_seq"])
    resp.body["update_seq"]
  end

  defp db_info(url, db) do
    resp = Couch.get("#{url}/#{db}")
    assert resp.status_code == 200
    resp.body
  end

  defp view_count(url, db) do
    resp = Couch.get("#{url}/#{db}/_design/v/_view/by_int")
    assert resp.status_code == 200
    [%{"value" => count}] = resp.body["rows"]
    count
  end

  defp all_docs_total(url, db) do
    resp = Couch.get("#{url}/#{db}/_all_docs", query: %{limit: 0})
    assert resp.status_code == 200
    resp.body["total_rows"]
  end

  defp changes(url, db, query \\ %{}) do
    resp = Couch.get("#{url}/#{db}/_changes", query: query)
    assert resp.status_code == 200
    resp.body
  end

  defp purge_doc(db, id) do
    resp = Couch.get("/#{db}/#{id}")
    assert resp.status_code == 200
    rev = resp.body["_rev"]
    resp = Couch.post("/#{db}/_purge", body: %{id => [rev]})
    assert resp.status_code in [201, 202]
    assert Couch.get("/#{db}/#{id}").status_code == 404
  end

  defp add_docs(range, db) do
    docs = create_docs(range)
    resp = Couch.post("/#{db}/_bulk_docs", body: %{docs: docs}, query: %{w: 3})
    assert resp.status_code in [201, 202]
    assert length(resp.body) == length(docs)
    rev(docs, resp.body)
  end

  defp range_ints(range) do
    range
    |> String.split("-")
    |> Enum.map(&String.to_integer(&1, 16))
  end

  # decode changes seq to {node, range} tuples
  defp seq_shards(seq) when is_binary(seq) do
    [_, opaque] = String.split(seq, "-", parts: 2)
    {:ok, bin} = Base.url_decode64(opaque, padding: false)
    bin
    |> :erlang.binary_to_term()
    |> Enum.map(fn {node, range, _seq} -> {node, range} end)
  end
end
