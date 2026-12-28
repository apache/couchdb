% Licensed under the Apache License, Version 2.0 (the "License"); you may not
% use this file except in compliance with the License. You may obtain a copy of
% the License at
%
%   http://www.apache.org/licenses/LICENSE-2.0
%
% Unless required by applicable law or agreed to in writing, software
% distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
% WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
% License for the specific language governing permissions and limitations under
% the License.

-module(mem3_rep).

-export([
    go/2,
    go/3,
    make_local_id/2,
    make_local_id/3,
    make_purge_id/2,
    verify_purge_checkpoint/2,
    cleanup_purge_checkpoints/1,
    have_all_purge_checkpoints/1,
    find_source_seq/4,
    find_split_target_seq/4,
    local_id_hash/1
]).

-export([
    changes_enumerator/2
]).

-include_lib("mem3/include/mem3.hrl").
-include_lib("couch/include/couch_db.hrl").

-record(acc, {
    batch_size,
    batch_count,
    seq = 0,
    revcount = 0,
    source,
    targets,
    filter,
    db,
    hashfun,
    incomplete_ranges,
    rexi_timeout
}).

-record(tgt, {
    shard,
    seq = 0,
    infos = [],
    localid,
    purgeid,
    purge_seq = 0,
    history = {[]},
    remaining = 0
}).

-define(DEFAULT_REXI_TIMEOUT, 600000).
-define(CHECKPOINT_PREFIX, "_local/shard-sync-").
-define(PURGE_PREFIX, "_local/purge-mem3-").
-define(UUID_SIZE, 32).
-define(PURGE_TYPE, <<"internal_replication">>).

go(Source, Target) ->
    go(Source, Target, []).

go(DbName, Node, Opts) when is_binary(DbName), is_atom(Node) ->
    go(#shard{name = DbName, node = config:node_name()}, #shard{name = DbName, node = Node}, Opts);
go(#shard{} = Source0, #shard{} = Target0, Opts) ->
    Source = add_range(Source0),
    Target = add_range(Target0),
    case mem3:db_is_current(Source) of
        true ->
            go(Source, targets_map(Source, Target), Opts);
        false ->
            % Database could have been recreated
            {error, missing_source}
    end;
go(#shard{} = Source, #{} = Targets0, Opts) when map_size(Targets0) > 0 ->
    Targets = maps:map(fun(_, T) -> #tgt{shard = T} end, Targets0),
    case couch_server:exists(Source#shard.name) of
        true ->
            sync_security(Source, Targets),
            BatchSize =
                case proplists:get_value(batch_size, Opts) of
                    BS when is_integer(BS), BS > 0 -> BS;
                    _ -> 100
                end,
            BatchCount =
                case proplists:get_value(batch_count, Opts) of
                    all -> all;
                    BC when is_integer(BC), BC > 0 -> BC;
                    _ -> 1
                end,
            IncompleteRanges = config:get_boolean(
                "mem3",
                "incomplete_ranges",
                false
            ),
            RexiTimeout =
                case proplists:get_value(rexi_timeout, Opts) of
                    T when is_integer(T), T > 0 -> T;
                    _ -> ?DEFAULT_REXI_TIMEOUT
                end,
            Filter = proplists:get_value(filter, Opts),
            Acc = #acc{
                batch_size = BatchSize,
                batch_count = BatchCount,
                source = Source,
                targets = Targets,
                filter = Filter,
                incomplete_ranges = IncompleteRanges,
                rexi_timeout = RexiTimeout
            },
            go(Acc);
        false ->
            {error, missing_source}
    end.

go(#acc{source = Source, batch_count = BC} = Acc) ->
    case couch_db:open(Source#shard.name, [?ADMIN_CTX]) of
        {ok, Db} ->
            Resp =
                try
                    HashFun = mem3_hash:get_hash_fun(couch_db:name(Db)),
                    repl(Acc#acc{db = Db, hashfun = HashFun})
                catch
                    error:{error, missing_source} ->
                        {error, missing_source};
                    error:{not_found, no_db_file} ->
                        {error, missing_target}
                after
                    couch_db:close(Db)
                end,
            case Resp of
                {ok, P, Targets} when P > 0, BC == all ->
                    go(Acc#acc{targets = Targets});
                {ok, P, Targets} when P > 0, BC > 1 ->
                    go(Acc#acc{targets = Targets, batch_count = BC - 1});
                {ok, P, _Targets} ->
                    {ok, P};
                Else ->
                    Else
            end;
        {not_found, no_db_file} ->
            {error, missing_source}
    end.

make_local_id(Source, Target) ->
    make_local_id(Source, Target, undefined).

make_local_id(#shard{node = SourceNode}, #shard{node = TargetNode}, Filter) ->
    make_local_id(SourceNode, TargetNode, Filter);
make_local_id(SourceThing, TargetThing, F) when is_binary(F) ->
    S = local_id_hash(SourceThing),
    T = local_id_hash(TargetThing),
    <<?CHECKPOINT_PREFIX, S/binary, "-", T/binary, F/binary>>;
make_local_id(SourceThing, TargetThing, Filter) ->
    S = local_id_hash(SourceThing),
    T = local_id_hash(TargetThing),
    F = filter_hash(Filter),
    <<?CHECKPOINT_PREFIX, S/binary, "-", T/binary, F/binary>>.

filter_hash(Filter) when is_function(Filter) ->
    {new_uniq, Hash} = erlang:fun_info(Filter, new_uniq),
    B = couch_util:encodeBase64Url(Hash),
    <<"-", B/binary>>;
filter_hash(_) ->
    <<>>.

local_id_hash(Thing) ->
    couch_util:encodeBase64Url(couch_hash:md5_hash(?term_to_bin(Thing))).

make_purge_id(SourceUUID, TargetUUID) ->
    <<?PURGE_PREFIX, SourceUUID/binary, "-", TargetUUID/binary>>.

remote_id_to_local(<<?PURGE_PREFIX, Remote:?UUID_SIZE/binary, "-", Local:?UUID_SIZE/binary>>) ->
    <<?PURGE_PREFIX, Local/binary, "-", Remote/binary>>.

% If the shard map changed, nodes are decomissioned, or user upgraded from a
% version before 3.6 we may have some some checkpoints to clean up. Call this
% function before compacting, right before we calculate the minimum purge
% sequence, and also before we replicate purges to/from other copies.
%
cleanup_purge_checkpoints(ShardName) when is_binary(ShardName) ->
    couch_util:with_db(ShardName, fun(Db) -> cleanup_purge_checkpoints(Db) end);
cleanup_purge_checkpoints(Db) ->
    Shards = shards(couch_db:name(Db)),
    UUID = couch_db:get_uuid(Db),
    FoldFun = fun(#doc{id = Id, body = {Props}}, Acc) ->
        case Id of
            <<?PURGE_PREFIX, UUID:?UUID_SIZE/binary, "-", _:?UUID_SIZE/binary>> ->
                case verify_checkpoint_shard(Shards, Props) of
                    true -> {ok, Acc};
                    false -> {ok, [Id | Acc]}
                end;
            <<?PURGE_PREFIX, _:?UUID_SIZE/binary, "-", _:?UUID_SIZE/binary>> ->
                % Cleanup checkpoints not originating at the current shard.
                % Previously, before version 3.6, during a pull from shard B to
                % shard A we checkpointed on target B with doc ID
                % mem3-purge-$AUuid-$BUuid. That created a redundant checkpoint
                % which was the same as target B pushing changes to target A,
                % which already had a checkpoint: mem3-purge-$BUuid-$AUuid,
                % with the same direction and same purge sequence ID. So here
                % we remove those redundant checkpoints.
                {ok, [Id | Acc]};
            _ ->
                {stop, Acc}
        end
    end,
    ToDelete = fold_purge_checkpoints(Db, FoldFun, []),
    DeleteFun = fun(DocId) -> delete_checkpoint(Db, DocId) end,
    lists:foreach(DeleteFun, ToDelete).

% Check if we have all the internal replicator purge checkpoints. Call this
% before compaction starts to avoid removing purge infos before the internal
% replicator has managed to create the first checkpoint.
%
have_all_purge_checkpoints(ShardName) when is_binary(ShardName) ->
    couch_util:with_db(ShardName, fun(Db) -> have_all_purge_checkpoints(Db) end);
have_all_purge_checkpoints(Db) ->
    Name = couch_db:name(Db),
    Shards = shards(Name),
    ReplicatePurges = config:get_boolean("mem3", "replicate_purges", true),
    % Check if we're moving the shard and don't drop purge infos yet
    not mem3_reshard:is_moving(Name) andalso
        have_all_purge_checkpoints(ReplicatePurges, Db, Shards).

have_all_purge_checkpoints(true, Db, [_ | _] = Shards) ->
    ShardName = couch_db:name(Db),
    UUID = couch_db:get_uuid(Db),
    IsShardsDb = ShardName == mem3_sync:shards_db(),
    FoldFun = fun(#doc{id = Id, body = {Props}}, Acc) ->
        case Id of
            <<?PURGE_PREFIX, UUID:?UUID_SIZE/binary, "-", _:?UUID_SIZE/binary>> ->
                case verify_checkpoint_shard(Shards, Props) of
                    true ->
                        Range =
                            case IsShardsDb of
                                % Shards db doesn't have a bona-fide range but
                                % we pretend it's a real db but giving it the
                                % full range to prevent it from being
                                % undefined.
                                true -> [0, ?RING_END];
                                false -> couch_util:get_value(<<"range">>, Props)
                            end,
                        TBin = couch_util:get_value(<<"target">>, Props),
                        TNode = binary_to_existing_atom(TBin, latin1),
                        {ok, sets:add_element({TNode, Range}, Acc)};
                    false ->
                        {ok, Acc}
                end;
            _ ->
                {stop, Acc}
        end
    end,
    CheckpointSet = fold_purge_checkpoints(Db, FoldFun, couch_util:new_set()),
    CopySet =
        case IsShardsDb of
            true ->
                % We're dealing with the shards db itself. By convention
                % mem3:shards/1 returns a single #shard{} record with node =
                % node(), name = _dbs, range = [0, ?RING_END] and it should
                % replicate in a ring to the dbs copy on "next" node in a ring.
                % We push purges to the next node and the previous node pull
                % purges from us, so we expect to have only two purge
                % checkpoints for the next and previous nodes.
                Next = mem3_sync:find_next_node(),
                Prev = mem3_sync:find_previous_node(),
                % If we're the only node, then next == node() and prev == node()
                case Next == config:node_name() of
                    true ->
                        couch_util:new_set();
                    false ->
                        couch_util:set_from_list([
                            {Next, [0, ?RING_END]},
                            {Prev, [0, ?RING_END]}
                        ])
                end;
            false ->
                % Keep only shard copies. These are not necessarily ones with a matching
                % ranges but also overlapping ranges, since the shards may have been split.
                SrcRange = mem3:range(ShardName),
                IsCopy = fun(#shard{name = Name, node = Node, range = Range}) ->
                    (not (Name == ShardName andalso Node == config:node_name())) andalso
                        mem3_util:range_overlap(SrcRange, Range)
                end,
                Copies = [{T, R} || #shard{node = T, range = R} = S <- Shards, IsCopy(S)],
                couch_util:set_from_list(Copies)
        end,
    sets:size(sets:subtract(CopySet, CheckpointSet)) == 0;
have_all_purge_checkpoints(false, _Db, _Shards) ->
    % If purges are not replicated then we assume we have all (0) checkpoints.
    true;
have_all_purge_checkpoints(_, _Db, []) ->
    % For a unsharded db we also assume we have all (0) checkpoints.
    true.

delete_checkpoint(Db, DocId) ->
    DbName = couch_db:name(Db),
    LogMsg = "~p : deleting inactive purge checkpoint ~s : ~s",
    couch_log:warning(LogMsg, [?MODULE, DbName, DocId]),
    try couch_db:open_doc(Db, DocId, []) of
        {ok, Doc = #doc{}} ->
            Deleted = Doc#doc{deleted = true, body = {[]}},
            couch_db:update_doc(Db, Deleted, [?ADMIN_CTX]);
        {not_found, _} ->
            ok
    catch
        Tag:Error ->
            ErrLog = "~p : error deleting checkpoint ~s : ~s error: ~p:~p",
            couch_log:error(ErrLog, [?MODULE, DbName, DocId, Tag, Error]),
            ok
    end.

fold_purge_checkpoints(Db, FoldFun, Acc0) ->
    Opts = [{start_key, list_to_binary(?PURGE_PREFIX)}],
    {ok, Acc1} = couch_db:fold_local_docs(Db, FoldFun, Acc0, Opts),
    Acc1.

verify_purge_checkpoint(DbName, Props) ->
    try
        case couch_util:get_value(<<"type">>, Props) of
            ?PURGE_TYPE -> verify_checkpoint_shard(shards(DbName), Props);
            _ -> false
        end
    catch
        Tag:Error ->
            ErrLog = "~p : invalid checkpoint shard:~s props:~p error: ~p:~p",
            couch_log:error(ErrLog, [?MODULE, DbName, Props, Tag, Error]),
            false
    end.

shards(DbName) ->
    try
        mem3:shards(mem3:dbname(DbName))
    catch
        error:database_does_not_exist ->
            []
    end.

verify_checkpoint_shard(Shards, Props) when is_list(Shards), is_list(Props) ->
    TBin = couch_util:get_value(<<"target">>, Props),
    TNode = binary_to_existing_atom(TBin, latin1),
    ShardsDb = mem3_sync:shards_db(),
    case Shards of
        [#shard{dbname = ShardsDb}] ->
            % This is shards db itself. It's a special case since replications
            % copies are other shard db copies replicated in a ring. We push
            % purges to the next and node and the previous node pull purges
            % from us. So we expect to have two purge replication checkpoints.
            Next = mem3_sync:find_next_node(),
            Prev = mem3_sync:find_previous_node(),
            % If we're the only node, the next == node()
            case Next == config:node_name() of
                true -> false;
                false -> TNode == Next orelse TNode == Prev
            end;
        _ ->
            Range = couch_util:get_value(<<"range">>, Props),
            Fun = fun(S, Acc) ->
                case mem3:range(S) == Range of
                    true -> [mem3:node(S) | Acc];
                    false -> Acc
                end
            end,
            Nodes = lists:foldl(Fun, [], Shards),
            lists:member(TNode, Nodes) andalso lists:member(TNode, mem3:nodes())
    end.

%% @doc Find and return the largest update_seq in SourceDb
%% that the client has seen from TargetNode.
%%
%% When reasoning about this function it is very important to
%% understand the direction of replication for this comparison.
%% We're only interesting in internal replications initiated
%% by this node to the node being replaced. When doing a
%% replacement the most important thing is that the client doesn't
%% miss any updates. This means we can only fast-forward as far
%% as they've seen updates on this node. We can detect that by
%% looking for our push replication history and choosing the
%% largest source_seq that has a target_seq =< TgtSeq.
find_source_seq(SrcDb, TgtNode, TgtUUIDPrefix, TgtSeq) ->
    SrcDbName = couch_db:name(SrcDb),
    case find_repl_doc(SrcDb, TgtUUIDPrefix) of
        {ok, TgtUUID, Doc} ->
            SrcNode = atom_to_binary(config:node_name(), utf8),
            SrcEpochs = epochs(SrcDb),
            find_source_seq_int(SrcDbName, Doc, SrcNode, TgtNode, TgtUUID, TgtSeq, SrcEpochs);
        {not_found, _} ->
            couch_log:warning(
                "~p find_source_seq repl doc not_found "
                "src_db: ~p, tgt_node: ~p, tgt_uuid_prefix: ~p, tgt_seq: ~p",
                [?MODULE, SrcDbName, TgtNode, TgtUUIDPrefix, TgtSeq]
            ),
            0
    end.

find_source_seq_int(SrcDbName, #doc{} = Doc, SrcNode0, TgtNode0, TgtUUID, TgtSeq, SrcEpochs) ->
    #doc{body = {Props}} = Doc,
    SrcNode =
        case is_atom(SrcNode0) of
            true -> atom_to_binary(SrcNode0, utf8);
            false -> SrcNode0
        end,
    TgtNode =
        case is_atom(TgtNode0) of
            true -> atom_to_binary(TgtNode0, utf8);
            false -> TgtNode0
        end,
    % This is split off purely for the ability to run unit tests
    % against this bit of code without requiring all sorts of mocks.
    {History} = couch_util:get_value(<<"history">>, Props, {[]}),
    SrcHistory = source_history(SrcNode, SrcEpochs, History),
    TgtEpochs = [{N, S} || [N, S] <- couch_util:get_value(~"target_epochs", Props, [])],
    % Look in file epochs to see if we can match checkpoints to the sequence
    % from when the sequence was emitted (possibly when shard was on a
    % different node)
    UseableHistory = lists:filter(
        fun({Entry}) ->
            EntryNode = couch_util:get_value(~"target_node", Entry),
            EntrySeq = couch_util:get_value(~"target_seq", Entry),
            SameFile =
                EntryNode =:= TgtNode orelse
                    (epoch_owner(EntryNode, EntrySeq, TgtEpochs) andalso
                        epoch_owner(TgtNode, TgtSeq, TgtEpochs)),
            SameFile andalso
                couch_util:get_value(~"target_uuid", Entry) =:= TgtUUID andalso
                EntrySeq =< TgtSeq
        end,
        SrcHistory
    ),

    % This relies on SrcHistory being ordered desceding by source
    % sequence.
    case UseableHistory of
        [{Entry} | _] ->
            couch_util:get_value(<<"source_seq">>, Entry);
        [] ->
            couch_log:warning(
                "~p find_source_seq_int nil useable history "
                "src_db: ~s src_node: ~p, tgt_node: ~p, tgt_uuid: ~p, tgt_seq: ~p, "
                "src_history: ~p",
                [?MODULE, SrcDbName, SrcNode, TgtNode, TgtUUID, TgtSeq, SrcHistory]
            ),
            0
    end.

% Checkpoints of this node but also of nodes this file was on before
source_history(SrcNode, SrcEpochs, History) ->
    Own = couch_util:get_value(SrcNode, History, []),
    Before = [
        {Entry}
     || {N, Entries} <- History,
        N =/= SrcNode,
        {Entry} <- Entries,
        epoch_owner(N, couch_util:get_value(~"source_seq", Entry), SrcEpochs)
    ],
    SortFun = fun({A}, {B}) ->
        couch_util:get_value(~"source_seq", A) >= couch_util:get_value(~"source_seq", B)
    end,
    case Before of
        [] -> Own;
        [_ | _] -> lists:sort(SortFun, Own ++ Before)
    end.

% True if the node owned the file at that sequence. Sequence when file was
% copied to the next node counts for both nodes, since at the start the file
% would have been the same on both nodes.
epoch_owner(Node, Seq, Epochs) ->
    epoch_owner(Node, Seq, Epochs, infinity).

epoch_owner(Node, Seq, [{Node, Start} | _], End) when Seq >= Start, Seq =< End ->
    true;
epoch_owner(Node, Seq, [{_, Start} | Rest], _EndSeq) ->
    epoch_owner(Node, Seq, Rest, Start);
epoch_owner(_Node, _Seq, [], _End) ->
    false.

epochs(Db) ->
    [{atom_to_binary(N), Seq} || {N, Seq} <- couch_db:get_epochs(Db)].

find_split_target_seq(TgtDb, SrcNode0, SrcUUIDPrefix, SrcSeq) ->
    SrcNode =
        case is_atom(SrcNode0) of
            true -> atom_to_binary(SrcNode0, utf8);
            false -> SrcNode0
        end,
    case find_split_target_seq_int(TgtDb, SrcNode, SrcUUIDPrefix) of
        {ok, [{BulkCopySeq, BulkCopySeq} | _]} when SrcSeq =< BulkCopySeq ->
            % Check if source sequence is at or below the initial bulk copy
            % checkpointed sequence. That sequence or anything lower than it
            % can be directly replaced with the same value for each target. For
            % extra safety we assert that the initial source and target
            % sequences are the same value
            SrcSeq;
        {ok, Seqs = [{_, _} | _]} ->
            % Pick the target sequence for the greatest source sequence that is
            % less than `SrcSeq`.
            case lists:takewhile(fun({Seq, _}) -> Seq < SrcSeq end, Seqs) of
                [] ->
                    couch_log:warning(
                        "~p find_split_target_seq target seq not found "
                        "tgt_db: ~p, src_uuid_prefix: ~p, src_seq: ~p",
                        [?MODULE, couch_db:name(TgtDb), SrcUUIDPrefix, SrcSeq]
                    ),
                    0;
                [{_, _} | _] = Seqs1 ->
                    {_, TSeq} = lists:last(Seqs1),
                    TSeq
            end;
        {not_found, _} ->
            couch_log:warning(
                "~p find_split_target_seq target seq not found "
                "tgt_db: ~p, src_uuid_prefix: ~p, src_seq: ~p",
                [?MODULE, couch_db:name(TgtDb), SrcUUIDPrefix, SrcSeq]
            ),
            0
    end.

repl(#acc{db = Db0} = Acc0) ->
    erlang:put(io_priority, {internal_repl, couch_db:name(Db0)}),
    Acc1 = calculate_start_seq_multi(Acc0),
    try
        Acc3 =
            case config:get_boolean("mem3", "replicate_purges", true) of
                true ->
                    Acc2 = pull_purges_multi(Acc1),
                    push_purges_multi(Acc2);
                false ->
                    Acc1
            end,
        {ok, Count} = push_changes(Acc3),
        {ok, Count, keep_purge_seqs(Acc0, Acc3)}
    catch
        throw:{finished, Pending, #acc{} = Acc} ->
            {ok, Pending, keep_purge_seqs(Acc0, Acc)}
    end.

% Return how far each target pushed its purges. When a target is not in the
% shard map, as when tooling replicates (external rsync for ex) to a copy
% before adding it to the shard map, its checkpoint is removed as inactive by
% cleanup_purge_checkpoints/1. That runs before every batch so we make sure to
% keep the purge sequence in the job context not per batch.
%
keep_purge_seqs(#acc{targets = Targets0}, #acc{targets = Targets}) ->
    maps:map(
        fun(Key, #tgt{} = T0) ->
            #tgt{purge_seq = PurgeSeq} = maps:get(Key, Targets),
            T0#tgt{purge_seq = PurgeSeq}
        end,
        Targets0
    ).

pull_purges_multi(#acc{} = Acc0) ->
    #acc{
        source = Source,
        targets = Targets0,
        batch_size = Count,
        seq = UpdateSeq,
        hashfun = HashFun
    } = Acc0,
    with_src_db(Acc0, fun(Db) ->
        cleanup_purge_checkpoints(Db),
        Targets = maps:map(
            fun(_, #tgt{} = T) ->
                pull_purges(Db, Count, Source, T, HashFun)
            end,
            reset_remaining(Targets0)
        ),
        Remaining = maps:fold(
            fun(_, #tgt{remaining = R}, Sum) ->
                Sum + R
            end,
            0,
            Targets
        ),
        if
            Remaining == 0 ->
                Acc0#acc{targets = Targets};
            true ->
                PurgeSeq = couch_db:get_purge_seq(Db),
                OldestPurgeSeq = couch_db:get_oldest_purge_seq(Db),
                PurgesToPush = PurgeSeq - OldestPurgeSeq,
                Changes = couch_db:count_changes_since(Db, UpdateSeq),
                Pending = Remaining + PurgesToPush + Changes,
                throw({finished, Pending, Acc0})
        end
    end).

pull_purges(Db, Count, #shard{} = SrcShard, #tgt{} = Tgt0, HashFun) ->
    #tgt{shard = TgtShard} = Tgt0,
    SrcUUID = couch_db:get_uuid(Db),
    #shard{node = TgtNode, name = TgtDbName} = TgtShard,
    {RemoteId, Infos, ThroughSeq, Remaining} =
        mem3_rpc:load_purge_infos(TgtNode, TgtDbName, SrcUUID, Count),
    Tgt = Tgt0#tgt{purgeid = RemoteId},
    if
        Infos == [] ->
            ok;
        true ->
            % When shard ranges are split it's possible to pull purges from a
            % larger target range to a smaller source range, we don't want to
            % pull purges which don't belong on the source, so we filter them
            % out using the same pickfun which we use when picking documents
            #shard{range = SrcRange} = SrcShard,
            BelongsFun = fun({_UUID, Id, _Revs}) when is_binary(Id) ->
                case SrcRange of
                    [B, E] when is_integer(B), is_integer(E) ->
                        mem3_reshard_job:pickfun(Id, [SrcRange], HashFun) =:= SrcRange;
                    undefined ->
                        % We may replicate node-local databases
                        % which are not associated with a shard range. In that case
                        % range will be undefined.
                        true
                end
            end,
            Infos1 = lists:filter(BelongsFun, Infos),
            {ok, _} = couch_db:purge_docs(Db, Infos1, [?REPLICATED_CHANGES]),
            % A checkpoint from the target, but it's the same one the target
            % uses when it pushes to us. So we write it from the target's point
            % of view: it's the source and we are the target.
            Body = purge_cp_body(TgtShard, SrcShard, ThroughSeq),
            mem3_rpc:save_purge_checkpoint(TgtNode, TgtDbName, RemoteId, Body)
    end,
    Tgt#tgt{remaining = max(0, Remaining)}.

push_purges_multi(#acc{} = Acc) ->
    #acc{
        source = SrcShard,
        targets = Targets0,
        batch_size = BatchSize,
        seq = UpdateSeq,
        hashfun = HashFun
    } = Acc,
    with_src_db(Acc, fun(Db) ->
        Targets = maps:map(
            fun(_, #tgt{} = T) ->
                push_purges(Db, BatchSize, SrcShard, T, HashFun)
            end,
            reset_remaining(Targets0)
        ),
        Remaining = maps:fold(
            fun(_, #tgt{remaining = R}, Sum) ->
                Sum + R
            end,
            0,
            Targets
        ),
        if
            Remaining == 0 ->
                Acc#acc{targets = Targets};
            true ->
                Changes = couch_db:count_changes_since(Db, UpdateSeq),
                throw({finished, Remaining + Changes, Acc#acc{targets = Targets}})
        end
    end).

push_purges(Db, BatchSize, SrcShard, Tgt, HashFun) ->
    #tgt{shard = TgtShard, purgeid = RemotePurgeId} = Tgt,
    LocalPurgeId = remote_id_to_local(RemotePurgeId),
    #shard{node = TgtNode, range = TgtRange, name = TgtDbName} = TgtShard,
    CheckpointSeq =
        case couch_db:open_doc(Db, LocalPurgeId, []) of
            {ok, #doc{body = {Props}}} ->
                couch_util:get_value(~"purge_seq", Props);
            {not_found, _} ->
                Oldest = couch_db:get_oldest_purge_seq(Db),
                max(0, Oldest - 1)
        end,
    % The checkpoint may be cleaned since the prev batch of this job, see
    % keep_purge_seqs/2. Then continue from where that batch stopped.
    StartSeq = max(CheckpointSeq, Tgt#tgt.purge_seq),
    BelongsFun = fun(Id) when is_binary(Id) ->
        case TgtRange of
            [B, E] when is_integer(B), is_integer(E) ->
                mem3_reshard_job:pickfun(Id, [TgtRange], HashFun) =:= TgtRange;
            undefined ->
                % We may replicate node-local databases which are not associated
                % with a shard range. In that case range will be undefined.
                true
        end
    end,
    FoldFun = fun({PSeq, UUID, Id, Revs}, {Count, Infos, _}) ->
        case BelongsFun(Id) of
            true ->
                NewCount = Count + length(Revs),
                NewInfos = [{UUID, Id, Revs} | Infos],
                Status =
                    if
                        NewCount < BatchSize -> ok;
                        true -> stop
                    end,
                {Status, {NewCount, NewInfos, PSeq}};
            false ->
                % In case of split shard ranges, purges, like documents, will
                % belong only to one target
                {ok, {Count, Infos, PSeq}}
        end
    end,
    InitAcc = {0, [], StartSeq},
    {ok, {_, Infos, ThroughSeq}} =
        couch_db:fold_purge_infos(Db, StartSeq, FoldFun, InitAcc),
    if
        Infos == [] ->
            ok;
        true ->
            ok = purge_on_target(TgtNode, TgtDbName, Infos),
            Body = purge_cp_body(SrcShard, TgtShard, ThroughSeq),
            Doc = #doc{id = LocalPurgeId, body = Body},
            {ok, _} = couch_db:update_doc(Db, Doc, [])
    end,
    Remaining = max(0, couch_db:get_purge_seq(Db) - ThroughSeq),
    Tgt#tgt{remaining = Remaining, purge_seq = ThroughSeq}.

calculate_start_seq_multi(#acc{} = Acc) ->
    #acc{db = Db, targets = Targets0, filter = Filter} = Acc,
    FilterHash = filter_hash(Filter),
    Targets = maps:map(
        fun(_, #tgt{} = T) ->
            calculate_start_seq(Db, FilterHash, T)
        end,
        Targets0
    ),
    % There will always be at least one target
    #tgt{seq = Seq0} = hd(maps:values(Targets)),
    Seq = maps:fold(fun(_, #tgt{seq = S}, M) -> min(S, M) end, Seq0, Targets),
    Acc#acc{seq = Seq, targets = Targets}.

calculate_start_seq(Db, FilterHash, #tgt{shard = TgtShard} = Tgt) ->
    UUID = couch_db:get_uuid(Db),
    #shard{node = Node, name = Name} = TgtShard,
    {NewDocId, Doc} = mem3_rpc:load_checkpoint(
        Node,
        Name,
        config:node_name(),
        UUID,
        FilterHash
    ),
    #doc{id = FoundId, body = {TProps}} = Doc,
    Tgt1 = Tgt#tgt{localid = NewDocId},
    % NewDocId and FoundId may be different the first time
    % this code runs to save our newly named internal replication
    % checkpoints. We store NewDocId to use when saving checkpoints
    % but use FoundId to reuse the same docid that the target used.
    case couch_db:open_doc(Db, FoundId, [ejson_body]) of
        {ok, #doc{body = {SProps}}} ->
            SourceSeq = couch_util:get_value(<<"seq">>, SProps, 0),
            TargetSeq = couch_util:get_value(<<"seq">>, TProps, 0),
            % We resume from the lower update seq stored in the two
            % shard copies. We also need to be sure and use the
            % corresponding history. A difference here could result
            % from either a write failure on one of the nodes or if
            % either shard was truncated by an operator.
            case SourceSeq =< TargetSeq of
                true ->
                    Seq = SourceSeq,
                    History = couch_util:get_value(<<"history">>, SProps, {[]});
                false ->
                    Seq = TargetSeq,
                    History = couch_util:get_value(<<"history">>, TProps, {[]})
            end,
            Tgt1#tgt{seq = Seq, history = History};
        {not_found, _} ->
            compare_epochs(Db, Tgt1)
    end.

push_changes(#acc{} = Acc0) ->
    #acc{
        db = Db0,
        seq = Seq
    } = Acc0,

    % Avoid needless rewriting the internal replication
    % checkpoint document if nothing is replicated.
    UpdateSeq = couch_db:get_update_seq(Db0),
    if
        Seq < UpdateSeq ->
            ok;
        true ->
            checkpoint_moved(Acc0, UpdateSeq),
            throw({finished, 0, Acc0})
    end,

    with_src_db(Acc0, fun(Db) ->
        Acc1 = Acc0#acc{db = Db},
        Fun = fun ?MODULE:changes_enumerator/2,
        {ok, Acc2} = couch_db:fold_changes(Db, Seq, Fun, Acc1),
        {ok, #acc{seq = LastSeq}} = replicate_batch_multi(Acc2),
        {ok, couch_db:count_changes_since(Db, LastSeq)}
    end).

% If we detect a shard move (last checkpoint was for another node) and there is
% not change on it after the move, write an updated checkpoint. This will help
% change feeds avoid a rewind (see find_source_seq/4)
checkpoint_moved(#acc{db = Db, targets = Targets} = Acc, UpdateSeq) ->
    SrcNode = atom_to_binary(config:node_name()),
    SrcEpochs = epochs(Db),
    TVals = maps:values(Targets),
    Moved = [T || #tgt{seq = S} = T <- TVals, S =:= UpdateSeq, moved(T, SrcNode, SrcEpochs)],
    case Moved of
        [] ->
            ok;
        [_ | _] ->
            % Looks like we moved, do the update
            with_src_db(Acc, fun(SrcDb) ->
                [update_locals(T, SrcDb, UpdateSeq) || T <- Moved]
            end)
    end.

moved(#tgt{} = Tgt, SrcNode, SrcEpochs) ->
    #tgt{shard = #shard{node = TgtNode0}, history = {History}} = Tgt,
    TgtNode = atom_to_binary(TgtNode0),
    case source_history(SrcNode, SrcEpochs, History) of
        [{Last} | _] ->
            % File moved, had another owner
            couch_util:get_value(~"target_node", Last) =/= TgtNode;
        [] ->
            false
    end.

compare_epochs(Db, #tgt{shard = TgtShard} = Tgt) ->
    #shard{node = Node, name = Name} = TgtShard,
    UUID = couch_db:get_uuid(Db),
    Epochs = couch_db:get_epochs(Db),
    Seq = mem3_rpc:find_common_seq(Node, Name, UUID, Epochs),
    Tgt#tgt{seq = Seq, history = {[]}}.

changes_enumerator(#doc_info{id = DocId}, #acc{db = Db} = Acc) ->
    {ok, FDI} = couch_db:get_full_doc_info(Db, DocId),
    changes_enumerator(FDI, Acc);
changes_enumerator(#full_doc_info{} = FDI, #acc{} = Acc0) ->
    #acc{
        revcount = C,
        targets = Targets0,
        hashfun = HashFun,
        incomplete_ranges = IncompleteRanges
    } = Acc0,
    #doc_info{high_seq = Seq, revs = Revs} = couch_doc:to_doc_info(FDI),
    {Count, Targets} =
        case filter_doc(Acc0#acc.filter, FDI) of
            keep ->
                NewTargets = changes_append_fdi(
                    FDI,
                    Targets0,
                    HashFun,
                    IncompleteRanges
                ),
                {C + length(Revs), NewTargets};
            discard ->
                {C, Targets0}
        end,
    Acc1 = Acc0#acc{seq = Seq, revcount = Count, targets = Targets},
    Go =
        if
            Count < Acc1#acc.batch_size -> ok;
            true -> stop
        end,
    {Go, Acc1}.

changes_append_fdi(
    #full_doc_info{id = Id} = FDI,
    Targets,
    HashFun,
    IncompleteRanges
) ->
    case mem3_reshard_job:pickfun(Id, maps:keys(Targets), HashFun) of
        not_in_range when IncompleteRanges ->
            Targets;
        not_in_range when not IncompleteRanges ->
            ErrMsg = "~p : ~p not in any target ranges: ~p",
            TShards = [TS || #tgt{shard = TS} <- maps:values(Targets)],
            TNames = [TN || #shard{name = TN} <- TShards],
            couch_log:error(ErrMsg, [?MODULE, Id, TNames]),
            error({error, {Id, not_in_target_ranges}});
        Key ->
            maps:update_with(
                Key,
                fun(#tgt{infos = Infos} = T) ->
                    T#tgt{infos = [FDI | Infos]}
                end,
                Targets
            )
    end.

replicate_batch_multi(#acc{targets = Targets0, seq = Seq, db = Db, rexi_timeout = Timeout} = Acc) ->
    Targets = maps:map(
        fun(_, #tgt{} = T) ->
            replicate_batch(T, Db, Seq, Timeout)
        end,
        Targets0
    ),
    {ok, Acc#acc{targets = Targets, revcount = 0}}.

replicate_batch(#tgt{shard = TgtShard, infos = Infos} = Target, Db, Seq, Timeout) ->
    #shard{node = Node, name = Name} = TgtShard,
    case find_missing_revs(Target) of
        [] ->
            ok;
        Missing ->
            lists:map(
                fun(Chunk) ->
                    Docs = open_docs(Db, Infos, Chunk),
                    ok = save_on_target(Node, Name, Docs, Timeout)
                end,
                chunk_revs(Missing)
            )
    end,
    update_locals(Target, Db, Seq),
    Target#tgt{infos = []}.

find_missing_revs(#tgt{shard = TgtShard, infos = Infos}) ->
    #shard{node = Node, name = Name} = TgtShard,
    IdsRevs = lists:map(
        fun(FDI) ->
            #doc_info{id = Id, revs = RevInfos} = couch_doc:to_doc_info(FDI),
            {Id, [R || #rev_info{rev = R} <- RevInfos]}
        end,
        Infos
    ),
    Missing = mem3_rpc:get_missing_revs(Node, Name, IdsRevs, [
        {io_priority, {internal_repl, Name}},
        ?ADMIN_CTX
    ]),
    lists:filter(
        fun
            ({_Id, [], _Ancestors}) -> false;
            ({_Id, _Revs, _Ancestors}) -> true
        end,
        Missing
    ).

chunk_revs(Revs) ->
    Limit = list_to_integer(config:get("mem3", "rev_chunk_size", "5000")),
    chunk_revs(Revs, Limit).

chunk_revs(Revs, Limit) ->
    chunk_revs(Revs, {0, []}, [], Limit).

chunk_revs([], {_Count, Chunk}, Chunks, _Limit) ->
    [Chunk | Chunks];
chunk_revs([{Id, R, A} | Revs], {Count, Chunk}, Chunks, Limit) when length(R) =< Limit - Count ->
    chunk_revs(
        Revs,
        {Count + length(R), [{Id, R, A} | Chunk]},
        Chunks,
        Limit
    );
chunk_revs([{Id, R, A} | Revs], {Count, Chunk}, Chunks, Limit) ->
    {This, Next} = lists:split(Limit - Count, R),
    chunk_revs(
        [{Id, Next, A} | Revs],
        {0, []},
        [[{Id, This, A} | Chunk] | Chunks],
        Limit
    ).

open_docs(Db, Infos, Missing) ->
    InfoMap = #{Id => FDI || #full_doc_info{id = Id} = FDI <- Infos},
    Specs = lists:flatmap(
        fun({Id, Revs, _}) ->
            #full_doc_info{rev_tree = Tree} = map_get(Id, InfoMap),
            {Revs1, _} = couch_key_tree:get_key_leafs(Tree, Revs),
            [{Id, Del, Ptr, Path} || {#leaf{deleted = Del, ptr = Ptr}, Path} <- Revs1]
        end,
        Missing
    ),
    couch_db:make_docs(Db, Specs).

save_on_target(Node, Name, Docs, Timeout) ->
    mem3_rpc:update_docs(
        Node,
        Name,
        Docs,
        [
            ?REPLICATED_CHANGES,
            full_commit,
            ?ADMIN_CTX,
            {io_priority, {internal_repl, Name}}
        ],
        Timeout
    ),
    ok.

purge_on_target(Node, Name, PurgeInfos) ->
    mem3_rpc:purge_docs(Node, Name, PurgeInfos, [
        ?REPLICATED_CHANGES,
        full_commit,
        ?ADMIN_CTX,
        {io_priority, {internal_repl, Name}}
    ]),
    ok.

update_locals(Target, Db, Seq) ->
    #tgt{shard = TgtShard, localid = Id, history = History} = Target,
    #shard{node = Node, name = Name} = TgtShard,
    NewEntry = [
        {<<"source_node">>, atom_to_binary(config:node_name(), utf8)},
        {<<"source_uuid">>, couch_db:get_uuid(Db)},
        {<<"source_seq">>, Seq},
        {<<"timestamp">>, list_to_binary(mem3_util:iso8601_timestamp())}
    ],
    NewBody = mem3_rpc:save_checkpoint(Node, Name, Id, Seq, NewEntry, History),
    {ok, _} = couch_db:update_doc(Db, #doc{id = Id, body = NewBody}, []).

purge_cp_body(#shard{} = Source, #shard{} = Target, PurgeSeq) ->
    {[
        {<<"type">>, ?PURGE_TYPE},
        {<<"updated_on">>, os:system_time(second)},
        {<<"purge_seq">>, PurgeSeq},
        {<<"source">>, atom_to_binary(Source#shard.node, latin1)},
        {<<"target">>, atom_to_binary(Target#shard.node, latin1)},
        {<<"range">>, Target#shard.range}
    ]}.

find_repl_doc(SrcDb, TgtUUIDPrefix) ->
    SrcUUID = couch_db:get_uuid(SrcDb),
    S = local_id_hash(SrcUUID),
    DocIdPrefix = <<?CHECKPOINT_PREFIX, S/binary, "-">>,
    FoldFun = fun(#doc{id = DocId, body = {BodyProps}} = Doc, _) ->
        TgtUUID = couch_util:get_value(<<"target_uuid">>, BodyProps, <<>>),
        case is_prefix(DocIdPrefix, DocId) of
            true ->
                case is_prefix(TgtUUIDPrefix, TgtUUID) of
                    true ->
                        {stop, {TgtUUID, Doc}};
                    false ->
                        {ok, not_found}
                end;
            _ ->
                {stop, not_found}
        end
    end,
    Options = [{start_key, DocIdPrefix}],
    case couch_db:fold_local_docs(SrcDb, FoldFun, not_found, Options) of
        {ok, {TgtUUID, Doc}} ->
            {ok, TgtUUID, Doc};
        {ok, not_found} ->
            {not_found, missing};
        Else ->
            couch_log:error("Error finding replication doc: ~w", [Else]),
            {not_found, missing}
    end.

find_split_target_seq_int(TgtDb, Node, SrcUUIDPrefix) ->
    TgtUUID = couch_db:get_uuid(TgtDb),
    FoldFun = fun(#doc{body = {Props}}, _) ->
        DocTgtUUID = couch_util:get_value(<<"target_uuid">>, Props, <<>>),
        case TgtUUID == DocTgtUUID of
            true ->
                {History} = couch_util:get_value(<<"history">>, Props, {[]}),
                HProps = couch_util:get_value(Node, History, []),
                case get_target_seqs(HProps, TgtUUID, Node, SrcUUIDPrefix, []) of
                    [] ->
                        % No replication found from source to target
                        {ok, not_found};
                    [{_, _} | _] = SeqPairs ->
                        % Found shared replicated history from source to target
                        % Return sorted list by the earliest source sequence
                        {stop, lists:sort(SeqPairs)}
                end;
            false ->
                {ok, not_found}
        end
    end,
    Options = [{start_key, <<?CHECKPOINT_PREFIX>>}],
    case couch_db:fold_local_docs(TgtDb, FoldFun, not_found, Options) of
        {ok, Seqs} when is_list(Seqs) ->
            {ok, Seqs};
        {ok, not_found} ->
            {not_found, missing};
        Else ->
            couch_log:error("Error finding replication doc: ~w", [Else]),
            {not_found, missing}
    end.

% Get target sequences for each checkpoint when source replicated to the target
% The "target" is the current db where the history entry was read from and "source"
% is another, now possibly deleted, database.
get_target_seqs([], _TgtUUID, _Node, _SrcUUIDPrefix, Acc) ->
    lists:reverse(Acc);
get_target_seqs([{Entry} | HProps], TgtUUID, Node, SrcUUIDPrefix, Acc) ->
    SameTgt = couch_util:get_value(<<"target_uuid">>, Entry) =:= TgtUUID,
    SameNode = couch_util:get_value(<<"target_node">>, Entry) =:= Node,
    SrcUUID = couch_util:get_value(<<"source_uuid">>, Entry),
    IsPrefix = is_prefix(SrcUUIDPrefix, SrcUUID),
    Acc1 =
        case SameTgt andalso SameNode andalso IsPrefix of
            true ->
                EntrySourceSeq = couch_util:get_value(<<"source_seq">>, Entry),
                EntryTargetSeq = couch_util:get_value(<<"target_seq">>, Entry),
                [{EntrySourceSeq, EntryTargetSeq} | Acc];
            false ->
                Acc
        end,
    get_target_seqs(HProps, TgtUUID, Node, SrcUUIDPrefix, Acc1).

with_src_db(#acc{source = Source}, Fun) ->
    case couch_db:open(Source#shard.name, [?ADMIN_CTX]) of
        {ok, Db} ->
            try
                Fun(Db)
            after
                couch_db:close(Db)
            end;
        {not_found, _} ->
            error({error, missing_source})
    end.

is_prefix(Prefix, Subject) ->
    binary:longest_common_prefix([Prefix, Subject]) == size(Prefix).

filter_doc(Filter, FullDocInfo) when is_function(Filter) ->
    try Filter(FullDocInfo) of
        discard -> discard;
        _ -> keep
    catch
        _:_ ->
            keep
    end;
filter_doc(_, _) ->
    keep.

sync_security(#shard{} = Source, #{} = Targets) ->
    maps:map(
        fun(_, #tgt{shard = Target}) ->
            mem3_sync_security:maybe_sync(Source, Target)
        end,
        Targets
    ).

targets_map(
    #shard{name = <<"shards/", _/binary>> = SrcName} = Src,
    #shard{name = <<"shards/", _/binary>>, node = TgtNode} = Tgt
) ->
    % Parse range from name in case the passed shard is built with a name only
    SrcRange = mem3:range(SrcName),
    Shards0 = mem3:shards(mem3:dbname(SrcName)),
    Shards1 = [S || S <- Shards0, not shard_eq(S, Src)],
    Shards2 = [S || S <- Shards1, check_overlap(SrcRange, TgtNode, S)],
    case [{R, S} || #shard{range = R} = S <- Shards2] of
        [] ->
            % If target map is empty, create a target map with just
            % that one target. This is to support tooling which may be
            % moving / copying shards using mem3:go/2,3 before the
            % shards are present in the shard map
            #{mem3:range(SrcName) => Tgt};
        [_ | _] = TMapList ->
            maps:from_list(TMapList)
    end;
targets_map(_Src, Tgt) ->
    #{[0, ?RING_END] => Tgt}.

shard_eq(#shard{name = Name, node = Node}, #shard{name = Name, node = Node}) ->
    true;
shard_eq(_, _) ->
    false.

check_overlap(SrcRange, Node, #shard{node = Node, range = TgtRange}) ->
    mem3_util:range_overlap(SrcRange, TgtRange);
check_overlap([_, _], _, #shard{}) ->
    false.

reset_remaining(#{} = Targets) ->
    maps:map(
        fun(_, #tgt{} = T) ->
            T#tgt{remaining = 0}
        end,
        Targets
    ).

add_range(#shard{name = DbName} = Shard) when is_binary(DbName) ->
    case DbName of
        <<"shards/", _Start:8/binary, "-", _End:8/binary, "/", _/binary>> ->
            Shard#shard{range = mem3:range(DbName)};
        <<_/binary>> ->
            % We may replicate local dbs which do not have a shard range.
            Shard
    end.

-ifdef(TEST).

-include_lib("couch/include/couch_eunit.hrl").

name_node_to_shard_local_db_test() ->
    DbName = <<"foo">>,
    Node = 'n1@bar.net',
    Shard = add_range(#shard{name = DbName, node = Node}),
    ?assertMatch(#shard{}, Shard),
    ?assertEqual(DbName, Shard#shard.name),
    ?assertEqual(Node, Shard#shard.node),
    ?assertEqual(undefined, Shard#shard.range).

name_node_to_shard_local_shard_test() ->
    DbName = <<"shards/00000000-7fffffff/db.1687450595">>,
    Node = 'n2@baz.org',
    Shard = add_range(#shard{name = DbName, node = Node}),
    ?assertMatch(#shard{}, Shard),
    ?assertEqual(DbName, Shard#shard.name),
    ?assertEqual(Node, Shard#shard.node),
    ?assertEqual([0, 2147483647], Shard#shard.range).

find_source_seq_int_test_() ->
    {
        setup,
        fun() -> meck:expect(couch_log, warning, 2, ok) end,
        fun(_) -> meck:unload() end,
        with([
            ?TDEF(t_unknown_node),
            ?TDEF(t_unknown_uuid),
            ?TDEF(t_ok),
            ?TDEF(t_old_ok),
            ?TDEF(t_different_node),
            ?TDEF(t_target_moved),
            ?TDEF(t_source_moved)
        ])
    }.

t_unknown_node(_) ->
    ?assertEqual(
        find_source_seq_int(~"db", doc_(), ~"foo", ~"bing", ~"bar_uuid", 10, []),
        0
    ).

t_unknown_uuid(_) ->
    ?assertEqual(
        find_source_seq_int(~"db", doc_(), ~"foo", ~"bar", ~"teapot", 10, []),
        0
    ).

t_ok(_) ->
    ?assertEqual(
        find_source_seq_int(~"db", doc_(), ~"foo", ~"bar", ~"bar_uuid", 100, []),
        100
    ).

t_old_ok(_) ->
    ?assertEqual(
        find_source_seq_int(~"db", doc_(), ~"foo", ~"bar", ~"bar_uuid", 84, []),
        50
    ).

t_different_node(_) ->
    ?assertEqual(
        find_source_seq_int(~"db", doc_(), ~"foo2", ~"bar", ~"bar_uuid", 92, []),
        31
    ).

t_target_moved(_) ->
    % Target copied from bar to baz when it was at 85. The
    % checkpoint at 100 is from a copy which was left behind on bar.
    Doc = doc_([[~"baz", 85], [~"bar", 0]]),
    Find = fun(TgtNode, TgtSeq) ->
        find_source_seq_int(~"db", Doc, ~"foo", TgtNode, ~"bar_uuid", TgtSeq, [])
    end,
    ?assertEqual(90, Find(~"baz", 100)),
    ?assertEqual(90, Find(~"baz", 85)),
    % Not a sequence from baz, the file got there at 85
    ?assertEqual(0, Find(~"baz", 84)),
    ?assertEqual(100, Find(~"bar", 100)).

t_source_moved(_) ->
    % File copied from foo to foo3 @ seq=50. Checkpoints from foo after 50 are
    % from a copy which was left behind there.
    Find = fun(TgtSeq, SrcEpochs) ->
        find_source_seq_int(~"db", doc_(), ~"foo3", ~"bar", ~"bar_uuid", TgtSeq, SrcEpochs)
    end,
    ?assertEqual(50, Find(100, [{~"foo3", 50}, {~"foo", 0}])),
    ?assertEqual(40, Find(50, [{~"foo3", 50}, {~"foo", 0}])),
    ?assertEqual(0, Find(100, [{~"foo3", 0}])).

-define(SNODE, <<"source_node">>).
-define(SUUID, <<"source_uuid">>).
-define(SSEQ, <<"source_seq">>).
-define(TNODE, <<"target_node">>).
-define(TUUID, <<"target_uuid">>).
-define(TSEQ, <<"target_seq">>).

doc_() ->
    doc_([]).

doc_(TargetEpochs) ->
    Foo_Bar = [
        {[
            {?SNODE, <<"foo">>},
            {?SUUID, <<"foo_uuid">>},
            {?SSEQ, 100},
            {?TNODE, <<"bar">>},
            {?TUUID, <<"bar_uuid">>},
            {?TSEQ, 100}
        ]},
        {[
            {?SNODE, <<"foo">>},
            {?SUUID, <<"foo_uuid">>},
            {?SSEQ, 90},
            {?TNODE, <<"bar">>},
            {?TUUID, <<"bar_uuid">>},
            {?TSEQ, 85}
        ]},
        {[
            {?SNODE, <<"foo">>},
            {?SUUID, <<"foo_uuid">>},
            {?SSEQ, 50},
            {?TNODE, <<"bar">>},
            {?TUUID, <<"bar_uuid">>},
            {?TSEQ, 51}
        ]},
        {[
            {?SNODE, <<"foo">>},
            {?SUUID, <<"foo_uuid">>},
            {?SSEQ, 40},
            {?TNODE, <<"bar">>},
            {?TUUID, <<"bar_uuid">>},
            {?TSEQ, 45}
        ]},
        {[
            {?SNODE, <<"foo">>},
            {?SUUID, <<"foo_uuid">>},
            {?SSEQ, 2},
            {?TNODE, <<"bar">>},
            {?TUUID, <<"bar_uuid">>},
            {?TSEQ, 2}
        ]}
    ],
    Foo2_Bar = [
        {[
            {?SNODE, <<"foo2">>},
            {?SUUID, <<"foo_uuid">>},
            {?SSEQ, 100},
            {?TNODE, <<"bar">>},
            {?TUUID, <<"bar_uuid">>},
            {?TSEQ, 100}
        ]},
        {[
            {?SNODE, <<"foo2">>},
            {?SUUID, <<"foo_uuid">>},
            {?SSEQ, 92},
            {?TNODE, <<"bar">>},
            {?TUUID, <<"bar_uuid">>},
            {?TSEQ, 93}
        ]},
        {[
            {?SNODE, <<"foo2">>},
            {?SUUID, <<"foo_uuid">>},
            {?SSEQ, 31},
            {?TNODE, <<"bar">>},
            {?TUUID, <<"bar_uuid">>},
            {?TSEQ, 30}
        ]}
    ],
    History =
        {[
            {<<"foo">>, Foo_Bar},
            {<<"foo2">>, Foo2_Bar}
        ]},
    #doc{
        body = {[{~"target_epochs", TargetEpochs}, {~"history", History}]}
    }.

targets_map_test_() ->
    {
        setup,
        fun() -> meck:new(mem3, [passthrough]) end,
        fun(_) -> meck:unload() end,
        with([
            ?TDEF(target_not_a_shard),
            ?TDEF(source_contained_in_target),
            ?TDEF(multiple_targets),
            ?TDEF(uneven_overlap),
            ?TDEF(target_not_in_shard_map)
        ])
    }.

target_not_a_shard(_) ->
    ?assertEqual(#{[0, ?RING_END] => <<"t">>}, targets_map(<<"s">>, <<"t">>)).

source_contained_in_target(_) ->
    R07 = [16#00000000, 16#7fffffff],
    R8f = [16#80000000, 16#ffffffff],
    R0f = [16#00000000, 16#ffffffff],

    Shards = [
        #shard{node = 'n1', range = R07},
        #shard{node = 'n1', range = R8f},
        #shard{node = 'n2', range = R07},
        #shard{node = 'n2', range = R8f},
        #shard{node = 'n3', range = R0f}
    ],
    meck:expect(mem3, shards, 1, Shards),

    SrcName1 = <<"shards/00000000-7fffffff/d.1551893552">>,
    TgtName1 = <<"shards/00000000-7fffffff/d.1551893552">>,

    Src1 = #shard{name = SrcName1, node = 'n1'},
    Tgt1 = #shard{name = TgtName1, node = 'n2'},
    Map1 = targets_map(Src1, Tgt1),
    ?assertEqual(1, map_size(Map1)),
    ?assertMatch(#{R07 := #shard{node = 'n2'}}, Map1),

    Tgt2 = #shard{name = TgtName1, node = 'n3'},
    Map2 = targets_map(Src1, Tgt2),
    ?assertEqual(1, map_size(Map2)),
    ?assertMatch(#{R0f := #shard{node = 'n3'}}, Map2).

multiple_targets(_) ->
    R07 = [16#00000000, 16#7fffffff],
    R8f = [16#80000000, 16#ffffffff],
    R0f = [16#00000000, 16#ffffffff],

    Shards = [
        #shard{node = 'n1', range = R07},
        #shard{node = 'n1', range = R8f},
        #shard{node = 'n2', range = R0f}
    ],
    meck:expect(mem3, shards, 1, Shards),

    SrcName = <<"shards/00000000-ffffffff/d.1551893552">>,
    TgtName = <<"shards/00000000-7fffffff/d.1551893552">>,

    Src = #shard{name = SrcName, node = 'n2'},
    Tgt = #shard{name = TgtName, node = 'n1'},
    Map = targets_map(Src, Tgt),
    ?assertEqual(2, map_size(Map)),
    ?assertMatch(#{R07 := #shard{node = 'n1'}}, Map),
    ?assertMatch(#{R8f := #shard{node = 'n1'}}, Map).

uneven_overlap(_) ->
    R04 = [16#00000000, 16#4fffffff],
    R26 = [16#20000000, 16#6fffffff],
    R58 = [16#50000000, 16#8fffffff],
    R9f = [16#90000000, 16#ffffffff],
    Shards = [
        #shard{node = 'n1', range = R04},
        #shard{node = 'n1', range = R58},
        #shard{node = 'n1', range = R9f},
        #shard{node = 'n2', range = R26}
    ],

    meck:expect(mem3, shards, 1, Shards),

    SrcName = <<"shards/20000000-6fffffff/d.1551893552">>,
    TgtName = <<"shards/20000000-6fffffff/d.1551893552">>,

    Src = #shard{name = SrcName, node = 'n2'},
    Tgt = #shard{name = TgtName, node = 'n1'},
    Map = targets_map(Src, Tgt),
    ?assertEqual(2, map_size(Map)),
    ?assertMatch(#{R04 := #shard{node = 'n1'}}, Map),
    ?assertMatch(#{R58 := #shard{node = 'n1'}}, Map).

target_not_in_shard_map(_) ->
    R0f = [16#00000000, 16#ffffffff],
    Name = <<"shards/00000000-ffffffff/d.1551893552">>,
    Shards = [
        #shard{name = Name, node = 'n1', range = R0f},
        #shard{name = Name, node = 'n2', range = R0f}
    ],
    meck:expect(mem3, shards, 1, Shards),
    Src = #shard{name = Name, node = 'n1'},
    Tgt = #shard{name = Name, node = 'n3'},
    Map = targets_map(Src, Tgt),
    ?assertEqual(1, map_size(Map)),
    ?assertMatch(#{R0f := #shard{name = Name, node = 'n3'}}, Map).

purge_checkpoints_test_() ->
    {
        foreach,
        fun() ->
            Ctx = test_util:start_couch([mem3, fabric]),
            config:set("mem3", "replicate_purges", "true", false),
            meck:new(mem3, [passthrough]),
            meck:new(mem3_sync, [passthrough]),
            meck:expect(mem3, nodes, 0, [node(), n2, n3]),
            Ctx
        end,
        fun(Ctx) ->
            meck:unload(),
            config:delete("mem3", "replicate_purges", false),
            test_util:stop_couch(Ctx)
        end,
        [
            ?TDEF_FE(t_not_sharded),
            ?TDEF_FE(t_purges_not_replicated),
            ?TDEF_FE(t_have_all_checkpoints),
            ?TDEF_FE(t_have_all_shards_db),
            ?TDEF_FE(t_verify_checkpoint_shards_db)
        ]
    }.

t_not_sharded(_) ->
    meck:expect(mem3, shards, 1, meck:raise(error, database_does_not_exist)),
    Name = <<"mem3_rep_test", (couch_uuids:random())/binary>>,
    {ok, Db} = couch_server:create(Name, [?ADMIN_CTX]),
    couch_db:close(Db),
    ?assert(have_all_purge_checkpoints(Name)),
    ok = couch_server:delete(Name, [?ADMIN_CTX]).

t_purges_not_replicated(_) ->
    R07 = [16#00000000, 16#7fffffff],
    R8f = [16#80000000, 16#ffffffff],
    R0f = [16#00000000, 16#ffffffff],

    Shards = [
        #shard{node = node(), range = R07},
        #shard{node = node(), range = R8f},
        #shard{node = 'n2', range = R07},
        #shard{node = 'n2', range = R8f},
        #shard{node = 'n3', range = R0f}
    ],
    meck:expect(mem3, shards, 1, Shards),

    SrcName = <<"shards/00000000-7fffffff/d.1551893550">>,
    {ok, Db} = couch_server:create(SrcName, [?ADMIN_CTX]),
    couch_db:close(Db),
    ?assert(not have_all_purge_checkpoints(SrcName)),
    config:set("mem3", "replicate_purges", "false", false),
    ?assert(have_all_purge_checkpoints(SrcName)),
    ok = couch_server:delete(SrcName, [?ADMIN_CTX]).

t_have_all_checkpoints(_) ->
    R07 = [16#00000000, 16#7fffffff],
    R8f = [16#80000000, 16#ffffffff],
    R0f = [16#00000000, 16#ffffffff],

    SrcName = <<"shards/00000000-7fffffff/d.1551893551">>,
    SrcName1 = <<"shards/80000000-ffffffff/d.1551893551">>,
    TgtName1 = <<"shards/00000000-7fffffff/d.1551893551">>,
    TgtName2 = <<"shards/80000000-ffffffff/d.1551893551">>,
    TgtName3 = <<"shards/00000000-ffffffff/d.1551893551">>,

    Shards = [
        #shard{node = node(), name = SrcName, range = R07},
        #shard{node = node(), name = SrcName1, range = R8f},
        #shard{node = 'n2', name = TgtName1, range = R07},
        #shard{node = 'n2', name = TgtName2, range = R8f},
        #shard{node = 'n3', name = TgtName3, range = R0f}
    ],
    meck:expect(mem3, shards, 1, Shards),

    Src1 = #shard{name = SrcName, node = node(), range = R07},
    Tgt1 = #shard{name = TgtName1, node = 'n2', range = R07},
    Tgt2 = #shard{name = TgtName2, node = 'n2', range = R8f},
    Tgt3 = #shard{name = TgtName3, node = 'n3', range = R0f},

    {ok, Db} = couch_server:create(SrcName, [?ADMIN_CTX]),
    SrcUuid = couch_db:get_uuid(Db),

    TgtUuid1 = couch_uuids:random(),
    % <<"875ce187a5c0f36ee75896d74d10300c">>,
    Body1 = purge_cp_body(Src1, Tgt1, 42),
    DocId1 = make_purge_id(SrcUuid, TgtUuid1),
    Doc1 = #doc{id = DocId1, body = Body1},
    {ok, _} = couch_db:update_doc(Db, Doc1, [?ADMIN_CTX]),
    % Not enough checkpoints
    ?assert(not have_all_purge_checkpoints(SrcName)),

    Body2 = purge_cp_body(Src1, Tgt2, 43),
    TgtUuid2 = couch_uuids:random(),
    DocId2 = make_purge_id(SrcUuid, TgtUuid2),
    Doc2 = #doc{id = DocId2, body = Body2},
    {ok, _} = couch_db:update_doc(Db, Doc2, [?ADMIN_CTX]),
    % Still not enough checkpoints
    ?assert(not have_all_purge_checkpoints(SrcName)),

    Body3 = purge_cp_body(Src1, Tgt3, 44),
    TgtUuid3 = couch_uuids:random(),
    DocId3 = make_purge_id(SrcUuid, TgtUuid3),
    Doc3 = #doc{id = DocId3, body = Body3},
    {ok, _} = couch_db:update_doc(Db, Doc3, [?ADMIN_CTX]),
    % Now should have all the checkpoints
    ?assert(have_all_purge_checkpoints(SrcName)),

    couch_db:close(Db),
    ok = couch_server:delete(SrcName, [?ADMIN_CTX]).

t_have_all_shards_db(_) ->
    Dbs = mem3_sync:shards_db(),
    {ok, Db} = mem3_util:ensure_exists(Dbs),
    SrcUuid = couch_db:get_uuid(Db),

    Range = [0, ?RING_END],
    Shards = [
        #shard{node = node(), name = Dbs, dbname = Dbs, range = Range}
    ],
    meck:expect(mem3, shards, 1, Shards),

    % Same as in go/3, mem3_sync replicates by name, so its source and target
    % shards don't have a range
    Src1 = add_range(#shard{name = Dbs, node = node()}),
    Tgt1 = add_range(#shard{name = Dbs, node = 'n2'}),
    Tgt2 = add_range(#shard{name = Dbs, node = 'n3'}),
    ?assertEqual(undefined, Src1#shard.range),

    % We're the only node: don't expect any other checkpoints
    meck:expect(mem3_sync, find_next_node, 0, node()),
    meck:expect(mem3_sync, find_previous_node, 0, node()),
    ?assert(have_all_purge_checkpoints(Dbs)),

    % There is another node and we don't have a checkpoint for it
    meck:expect(mem3_sync, find_next_node, 0, 'n2'),
    meck:expect(mem3_sync, find_previous_node, 0, 'n3'),
    ?assert(not have_all_purge_checkpoints(Dbs)),

    Body1 = purge_cp_body(Src1, Tgt1, 42),
    TgtUuid1 = couch_uuids:random(),
    DocId1 = make_purge_id(SrcUuid, TgtUuid1),
    Doc1 = #doc{id = DocId1, body = Body1},
    {ok, _} = couch_db:update_doc(Db, Doc1, [?ADMIN_CTX]),

    % After adding the checkpoint for n2, we should still get false because
    % there is no previous checkpoint for n3 pull purges from us
    ?assert(not have_all_purge_checkpoints(Dbs)),

    Body2 = purge_cp_body(Src1, Tgt2, 43),
    TgtUuid2 = couch_uuids:random(),
    DocId2 = make_purge_id(SrcUuid, TgtUuid2),
    Doc2 = #doc{id = DocId2, body = Body2},
    {ok, _} = couch_db:update_doc(Db, Doc2, [?ADMIN_CTX]),

    % After adding the checkpoint for n3, we should get true
    ?assert(have_all_purge_checkpoints(Dbs)),

    couch_db:close(Db),
    ok = couch_server:delete(Dbs, [?ADMIN_CTX]).

t_verify_checkpoint_shards_db(_) ->
    Dbs = mem3_sync:shards_db(),
    Range = [0, ?RING_END],
    Shards = [
        #shard{node = node(), name = Dbs, dbname = Dbs, range = Range}
    ],
    Props1 = [
        {<<"target">>, atom_to_binary(n2, latin1)},
        {<<"range">>, Range}
    ],
    ?assert(not verify_checkpoint_shard(Shards, Props1)),
    meck:expect(mem3_sync, find_next_node, 0, 'n2'),
    ?assert(verify_checkpoint_shard(Shards, Props1)),

    Props2 = [
        {<<"target">>, atom_to_binary(n3, latin1)},
        {<<"range">>, Range}
    ],
    ?assert(not verify_checkpoint_shard(Shards, Props2)),
    meck:expect(mem3_sync, find_previous_node, 0, 'n3'),
    ?assert(verify_checkpoint_shard(Shards, Props2)).

-endif.
