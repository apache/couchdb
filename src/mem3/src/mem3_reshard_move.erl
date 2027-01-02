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

-module(mem3_reshard_move).

-export([
    create_target/1,
    create_target_rpc/1,
    copy_local_docs/2,
    mirror_checkpoints/2,
    target_in_shard_map/2,
    shard_exists/1,
    delete_target/1,
    notify_updated/1,
    push_from_peers/1,
    db_uuid/1,
    bump_update_seq/2,
    bump_update_seq_rpc/2
]).

-include_lib("couch/include/couch_db.hrl").
-include_lib("mem3/include/mem3.hrl").

-define(RPC_TIMEOUT_MSEC, 60000).
-define(LOCAL_DOCS_BATCH, 100).

% The target is not in the shard map yet. We have a constraint in mem3_rep that
% we only auto-create files for entries in the shard map, or we run replication
% jobs if the target file already exists. So we're explicitly creating the
% shard file here.
-spec create_target(#shard{}) -> ok.
create_target(#shard{name = Name, node = Node}) ->
    case rpc_call(Node, ?MODULE, create_target_rpc, [Name]) of
        ok -> ok;
        Error -> exit({error, {target_create_failed, Node, Name, Error}})
    end.

% RPC callback of the above create_target
create_target_rpc(Name) ->
    DbOpts = mem3_shards:opts_for_db(mem3:dbname(Name)),
    case couch_db:open_int(Name, [{create_if_missing, true}, ?ADMIN_CTX | DbOpts]) of
        {ok, Db} ->
            couch_db:close(Db),
            ok;
        Else ->
            Else
    end.

% Intern replicator doesn't do local files so copy them separately and handle
% checkpoints as special cases.
-spec copy_local_docs(#shard{}, #shard{}) -> ok.
copy_local_docs(#shard{name = SrcName}, #shard{name = TgtName, node = TgtNode}) ->
    couch_util:with_db(SrcName, fun(Db) ->
        FoldFun = fun(#doc{id = Id} = Doc, {Count, Docs}) ->
            case Id of
                <<?LOCAL_DOC_PREFIX, "shard-sync-", _/binary>> ->
                    {ok, {Count, Docs}};
                <<?LOCAL_DOC_PREFIX, "purge-", _/binary>> ->
                    {ok, {Count, Docs}};
                <<?LOCAL_DOC_PREFIX, _/binary>> when Count + 1 >= ?LOCAL_DOCS_BATCH ->
                    ok = write_local_docs(TgtNode, TgtName, [Doc | Docs]),
                    {ok, {0, []}};
                <<?LOCAL_DOC_PREFIX, _/binary>> ->
                    {ok, {Count + 1, [Doc | Docs]}}
            end
        end,
        {ok, {_, Docs}} = couch_db:fold_local_docs(Db, FoldFun, {0, []}, []),
        ok = write_local_docs(TgtNode, TgtName, Docs)
    end).

% Flip source->target checkpoints on the target as target->source. Changes
% feeds with a since from source continues on the target. (see
% mem3_rep:find_source_seq/4)
-spec mirror_checkpoints(#shard{}, #shard{}) -> ok.
mirror_checkpoints(#shard{} = Src, #shard{} = Tgt) ->
    #shard{name = SrcName, node = SrcNode} = Src,
    #shard{name = TgtName, node = TgtNode} = Tgt,
    TgtUUID = rpc_call(TgtNode, ?MODULE, db_uuid, [TgtName]),
    couch_util:with_db(SrcName, fun(Db) ->
        SrcUUID = couch_db:get_uuid(Db),
        DocId = mem3_rep:make_local_id(SrcUUID, TgtUUID),
        case couch_db:open_doc(Db, DocId, [ejson_body]) of
            {ok, #doc{}} when SrcUUID =:= TgtUUID ->
                % Target is a file copy, it needs no mirrored checkpoint
                ok;
            {ok, #doc{body = {Props}}} ->
                Doc = flip_doc(Props, SrcNode, SrcUUID, TgtNode, TgtUUID),
                ok = write_local_docs(TgtNode, TgtName, [Doc]);
            {not_found, _} ->
                ok
        end
    end).

flip_doc(Props, SrcNode, SrcUUID, TgtNode, TgtUUID) ->
    SrcNodeBin = atom_to_binary(SrcNode, utf8),
    TgtNodeBin = atom_to_binary(TgtNode, utf8),
    {History} = couch_util:get_value(~"history", Props, {[]}),
    Entries = couch_util:get_value(SrcNodeBin, History, []),
    Mirrored = [mirror_entry(E) || E <- Entries],
    Seq =
        case Mirrored of
            [{First} | _] -> couch_util:get_value(~"source_seq", First, 0);
            [] -> 0
        end,
    Body =
        {[
            {~"seq", Seq},
            {~"target_uuid", SrcUUID},
            {~"history", {[{TgtNodeBin, Mirrored}]}}
        ]},
    #doc{id = mem3_rep:make_local_id(TgtUUID, SrcUUID), body = Body}.

mirror_entry({Props}) ->
    {[swap_kv(KV) || KV <- Props]}.

swap_kv({~"source_node", V}) ->
    {~"target_node", V};
swap_kv({~"source_uuid", V}) ->
    {~"target_uuid", V};
swap_kv({~"source_seq", V}) ->
    {~"target_seq", V};
swap_kv({~"target_node", V}) ->
    {~"source_node", V};
swap_kv({~"target_uuid", V}) ->
    {~"source_uuid", V};
swap_kv({~"target_seq", V}) ->
    {~"source_seq", V};
swap_kv(KV) ->
    KV.

-spec target_in_shard_map(#shard{}, #shard{}) -> boolean().
target_in_shard_map(#shard{dbname = DbName}, #shard{node = TNode, range = TRange}) ->
    try mem3:shards(DbName) of
        Shards ->
            lists:any(
                fun(#shard{node = N, range = R}) ->
                    N =:= TNode andalso mem3_util:range_overlap(R, TRange)
                end,
                Shards
            )
    catch
        error:database_does_not_exist ->
            false
    end.

-spec shard_exists(#shard{}) -> boolean().
shard_exists(#shard{name = Name, node = Node}) ->
    case is_local(Node) of
        true -> couch_server:exists(Name);
        false -> rpc_call(Node, couch_server, exists, [Name])
    end.

-spec delete_target(#shard{}) -> ok | not_found.
delete_target(#shard{name = Name, node = Node}) ->
    case is_local(Node) of
        true -> couch_server:delete(Name, [?ADMIN_CTX]);
        false -> rpc_call(Node, couch_server, delete, [Name, [?ADMIN_CTX]])
    end.

-spec notify_updated(#shard{}) -> ok.
notify_updated(#shard{name = Name, node = Node}) ->
    case is_local(Node) of
        true ->
            couch_event:notify(Name, updated);
        false ->
            true = rpc:cast(Node, couch_event, notify, [Name, updated]),
            ok
    end.

% Update checkpoints on other copies for this target so changes feed keep working (
% (see mem3_rep:find_source_seq/4)
-spec push_from_peers(#shard{}) -> ok.
push_from_peers(#shard{name = TgtName, node = TgtNode}) ->
    Shards = mem3_shards:for_shard_range(TgtName),
    lists:foreach(
        fun(#shard{name = Name, node = Node}) ->
            true = rpc:cast(Node, mem3_sync, push, [Name, TgtNode])
        end,
        [S || #shard{node = Node} = S <- Shards, Node =/= TgtNode]
    ).

% Ensure source seq always stays strictly behind target seq. Bump the target
% sequence artifically.
-spec bump_update_seq(#shard{}, #shard{}) -> ok.
bump_update_seq(#shard{name = SrcName}, #shard{name = TgtName, node = TgtNode}) ->
    SrcSeq = couch_util:with_db(SrcName, fun couch_db:get_update_seq/1),
    ok = rpc_call(TgtNode, ?MODULE, bump_update_seq_rpc, [TgtName, SrcSeq + 1]).

% RPC callback of the above
-spec bump_update_seq_rpc(binary(), non_neg_integer()) -> ok.
bump_update_seq_rpc(DbName, Seq) ->
    couch_util:with_db(DbName, fun(Db) -> couch_db:bump_update_seq(Db, Seq) end).

% RPC callback for the uuids on the target
-spec db_uuid(binary()) -> binary().
db_uuid(DbName) ->
    couch_util:with_db(DbName, fun couch_db:get_uuid/1).

% Private helpers

write_local_docs(_Node, _Name, []) ->
    ok;
write_local_docs(Node, Name, Docs) ->
    Opts = [?ADMIN_CTX, {io_priority, {reshard, Name}}],
    Res = mem3_rpc:update_docs(Node, Name, Docs, Opts, ?RPC_TIMEOUT_MSEC),
    case [R || R <- Res, not is_ok(R)] of
        [] ->
            ok;
        [_ | _] = Errors ->
            exit({error, {local_docs_write_failed, Node, Name, Errors}})
    end.

is_ok({ok, _}) ->
    true;
is_ok(_) ->
    false.

is_local(Node) ->
    Node =:= config:node_name().

rpc_call(Node, M, F, A) ->
    case rpc:call(Node, M, F, A, ?RPC_TIMEOUT_MSEC) of
        {badrpc, Reason} -> exit({error, {badrpc, Node, Reason}});
        Res -> Res
    end.
