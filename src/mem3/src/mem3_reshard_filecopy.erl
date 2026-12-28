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

% Use fast file copy for moving shard. Our files are append-only so we can
% always copy an existing file. We'll have to just do the index files first and
% then do the db shards.

-module(mem3_reshard_filecopy).

-export([
    copy/2,
    cleanup/1
]).

% Callbacks for RPC funs
-export([
    receiver_start/2,
    receiver_init/3,
    search_dir/1,
    cleanup_rpc/1
]).

-include_lib("kernel/include/file.hrl").
-include_lib("couch/include/couch_db.hrl").
-include_lib("mem3/include/mem3.hrl").

-define(CHUNK_BYTES, 1048576).
-define(CHUNK_WINDOW, 8).
-define(RATE_LIMIT, 67108864).
% A copy this far behind its rate limit still catches up
-define(RATE_SLACK_USEC, 100000).
-define(TMP_SUFFIX, ".reshardfilemv").
-define(TIMEOUT_MSEC, 60000).

-ifdef(TEST).
-define(SEARCH_TIMEOUT_MSEC, 500).
-else.
-define(SEARCH_TIMEOUT_MSEC, 30000).
-endif.

% Do the copy. Return the files sent + their sizes
-spec copy(#shard{}, #shard{}) ->
    {ok, [{db | {view, binary()} | {search, string(), string()}, non_neg_integer()}]}
    | not_supported.
copy(#shard{name = SrcName}, #shard{name = TgtName, node = TgtNode} = Tgt) ->
    Oldest = oldest_purge_seq(SrcName),
    case source_files(SrcName, Tgt) of
        not_supported ->
            not_supported;
        Files ->
            Pid = start_receiver(TgtNode, TgtName),
            Ref = monitor(process, Pid),
            Check = fun() -> check_purge_infos(SrcName, Oldest) end,
            try
                SendFun = fun(File, When) -> send_file(Pid, Ref, File, When, Check) end,
                {Sent, _} = lists:mapfoldl(SendFun, now_usec(), Files),
                ok = call(Pid, Ref, commit),
                {ok, lists:append(Sent)}
            after
                demonitor(Ref, [flush])
            end
    end.

% Cleanup interrupted transfers
-spec cleanup(#shard{}) -> ok.
cleanup(#shard{name = Name, node = Node}) ->
    case rpc:call(Node, ?MODULE, cleanup_rpc, [Name], ?TIMEOUT_MSEC) of
        ok -> ok;
        {badrpc, Reason} -> exit({error, {badrpc, Node, Reason}})
    end.

% Sender

source_files(Name, Tgt) ->
    couch_util:with_db(Name, fun(Db) ->
        case couch_db_engine:get_engine(Db) of
            couch_bt_engine ->
                ok = delete_own_checkpoint(Db),
                DbPath = couch_db:get_filepath(Db),
                Sigs = lists:sort(maps:keys(couch_mrview_util:get_signatures(Db))),
                % TODO: add nouveau index snapshots here too
                Views = [{{view, Sig}, view_path(Name, Sig)} || Sig <- Sigs],
                search_files(Name, DbPath, Tgt) ++ Views ++ [{db, DbPath}];
            _ ->
                % We don't really have other engines in play but since we have
                % the abstraction in place, we'll play along.
                not_supported
        end
    end).

% Try to copy search indexes from snapshot. It's ok if we can't, we'll rebuild
% them on the target so don't fail the job. If we get a timeout thoug we don't
% want to give up and instead we'll retry (a rebuild may tkae days and the
% block/timeout may be a temporary ops issue only).
search_files(Name, DbPath, #shard{name = TgtName, node = TgtNode}) ->
    try
        {ok, DDocs} = mem3_reshard_index:design_docs(Name),
        case maps:keys(dreyfus_util:get_signatures_from_ddocs(Name, DDocs)) of
            [] ->
                [];
            Sigs ->
                {ok, TgtDir} = rpc:call(TgtNode, ?MODULE, search_dir, [TgtName], ?TIMEOUT_MSEC),
                {ok, Dir} = search_dir(Name),
                cleanup_search_on_exit(Dir),
                [
                    {{search, filename:join(TgtDir, Sig), File}, Path}
                 || Sig <- lists:map(fun binary_to_list/1, lists:sort(Sigs)),
                    {File, Path} <- search_snapshot(Name, Sig, DbPath, filename:join(Dir, Sig))
                ]
        end
    catch
        _:Timeout when Timeout =:= timeout; Timeout =:= {badmatch, timeout} ->
            exit({error, {filecopy_search_timeout, Name}});
        error:{badmatch, not_available} ->
            LogMsg = "~p no search index snapshots for ~s, will rebuild on target",
            couch_log:notice(LogMsg, [?MODULE, Name]),
            [];
        Tag:Error ->
            LogMsg = "~p can't copy search indexes of ~s : ~p:~p",
            couch_log:warning(LogMsg, [?MODULE, Name, Tag, Error]),
            []
    end.

search_snapshot(Name, Sig, DbPath, IndexDir) ->
    Dir = IndexDir ++ ?TMP_SUFFIX,
    file:del_dir_r(Dir),
    IndexPath = iolist_to_binary([Name, "/", Sig]),
    % As a sanity check see if we're on the same host and same owner
    SameUid = same_owner(DbPath, IndexDir),
    Dir1 = unicode:characters_to_binary(Dir),
    case SameUid andalso clouseau(create_snapshot, [IndexPath, Dir1]) of
        ok ->
            {ok, Files} = file:list_dir(Dir),
            [{File, filename:join(Dir, File)} || File <- Files];
        {error, timeout} ->
            throw(timeout);
        Else ->
            LogMsg = "~p can't do search index snapshot of ~s : ~p",
            couch_log:notice(LogMsg, [?MODULE, IndexPath, Else]),
            []
    end.

same_owner(Path1, Path2) ->
    case {file:read_file_info(Path1), file:read_file_info(Path2)} of
        {{ok, #file_info{uid = Uid}}, {ok, #file_info{uid = Uid}}} -> true;
        _ -> false
    end.

% Where Clouseau keeps the search indexes of a shard
-spec search_dir(binary()) -> {ok, string()} | not_available | timeout.
search_dir(Name) ->
    DbDir = config:get("couchdb", "database_dir", "."),
    CanSnapshot = clouseau(can_snapshot, []),
    case CanSnapshot =:= true andalso clouseau(get_root_dir, []) of
        {ok, Root} ->
            Root1 = unicode:characters_to_list(Root),
            % Clouseau has to be on this host and run as our user
            case same_owner(DbDir, Root1) of
                true ->
                    {ok, filename:join(Root1, binary_to_list(Name))};
                false ->
                    LogMsg = "~p clouseau dir ~s is not on this host or not ours",
                    couch_log:warning(LogMsg, [?MODULE, Root1]),
                    not_available
            end;
        Res when Res =:= {error, timeout}; CanSnapshot =:= {error, timeout} ->
            timeout;
        _ ->
            not_available
    end.

% Use a timeout with clouseau. A stuck clouseau shouldn't hang our job
% (clouseau can get stuck essentially forever currently).
clouseau(Fun, Args) ->
    Caller = self(),
    Call = fun() ->
        Res = apply(clouseau_rpc, Fun, Args),
        is_process_alive(Caller) orelse late_reply(Fun, Args),
        Res
    end,
    case couch_util:with_proc(erlang, apply, [Call, []], ?SEARCH_TIMEOUT_MSEC) of
        {ok, Res} ->
            Res;
        {error, Error} ->
            couch_log:warning("~p clouseau ~p failed : ~p", [?MODULE, Fun, Error]),
            {error, Error}
    end.

% Clouseau still gets to a request after we stop waiting for it. A snapshot
% made then has no one else to remove it.
late_reply(create_snapshot, [_IndexPath, Dir]) -> file:del_dir_r(Dir);
late_reply(_Fun, _Args) -> ok.

% If somehow a compaction ends after we snapshot search or open a view file,
% and before db is opened, it could drop purge infos those haven't seen. Search
% can't recover and views would reset. In that case crash and retry the job. We
% do try to avoid this by having the compaction process check if files are
% being copied, so hopefully if we retry we'll only retry once (if compaction
% already was running).
check_purge_infos(Name, Oldest) ->
    case oldest_purge_seq(Name) of
        % no purge infos means oldest = 0. The first one seq = 1, etc.
        Oldest1 when Oldest1 > max(1, Oldest) ->
            exit({error, {filecopy_purges_compacted, Oldest, Oldest1}});
        _ ->
            ok
    end.

% A compaction renames its file before it updates the cached db. A call to
% the updater returns after both, so we don't read a stale purge seq.
oldest_purge_seq(Name) ->
    couch_util:with_db(Name, fun couch_db:get_compactor_pid_sync/1),
    couch_util:with_db(Name, fun couch_db:get_oldest_purge_seq/1).

% If we move the shard and catch it up we'll have a checkpoint between the two
% copies of this uuid. We don't want it to look like a checkpoint between these
% two new copies so we clear it.
delete_own_checkpoint(Db) ->
    UUID = couch_db:get_uuid(Db),
    case couch_db:open_doc(Db, mem3_rep:make_local_id(UUID, UUID), []) of
        {ok, #doc{} = Doc} ->
            {ok, _} = couch_db:update_doc(Db, Doc#doc{deleted = true}, []),
            ok;
        {not_found, _} ->
            ok
    end.

start_receiver(Node, Name) ->
    case rpc:call(Node, ?MODULE, receiver_start, [Name, self()], ?TIMEOUT_MSEC) of
        {ok, Pid} when is_pid(Pid) -> Pid;
        {badrpc, Reason} -> exit({error, {badrpc, Node, Reason}});
        {error, Reason} -> exit({error, {filecopy_receiver, Node, Reason}})
    end.

% The descriptor + position are recorded once (a compaction may swap the file
% and the file may be appended in the meantime). When is the rate-limiting
% next time we can send next chunk (TODO: fold this into one, nicer and better
% IOQ 4 at some point that supports rate limiting).
send_file(Pid, Ref, {Key, Path}, When, Check) ->
    case file:open(Path, [read, raw, binary]) of
        {ok, Fd} ->
            try
                {ok, Size} = file:position(Fd, eof),
                % Only the db file check is needed, the others fail early
                Check(),
                ok = call(Pid, Ref, {open, Key}),
                {Hash, When1} = send_chunks({Fd, Pid, Ref}, 0, Size, 0, ~"", When),
                ok = call(Pid, Ref, {close, Size, Hash}),
                {[{Key, Size}], When1}
            after
                file:close(Fd)
            end;
        {error, enoent} when element(1, Key) =:= view ->
            % View was not built yet
            {[], When};
        {error, Reason} ->
            exit({error, {filecopy_open_failed, Path, Reason}})
    end.

send_chunks(_Io, Pos, Size, 0, Hash, When) when Pos >= Size ->
    {Hash, When};
send_chunks({_, _, Ref} = Io, Pos, Size, InFlight, Hash, When) when
    Pos >= Size; InFlight >= ?CHUNK_WINDOW
->
    receive
        {Ref, ack} ->
            send_chunks(Io, Pos, Size, InFlight - 1, Hash, When);
        {'DOWN', Ref, process, _, Reason} ->
            exit({error, {filecopy_receiver_down, Reason}})
    after ?TIMEOUT_MSEC ->
        exit({error, filecopy_ack_timeout})
    end;
send_chunks({Fd, Pid, Ref} = Io, Pos, Size, InFlight, Hash, When) ->
    Len = min(?CHUNK_BYTES, Size - Pos),
    When1 = rate_limit(Len, When),
    case file:pread(Fd, Pos, Len) of
        {ok, Bin} when byte_size(Bin) =:= Len ->
            Pid ! {Ref, self(), {chunk, Bin}},
            Hash1 = hash(Hash, Bin),
            send_chunks(Io, Pos + Len, Size, InFlight + 1, Hash1, When1);
        Else ->
            exit({error, {filecopy_read_failed, Pos, Len, Else}})
    end.

% Running xxHash for all the chunks
hash(Hash, Bin) ->
    exxhash:xxhash128(<<Hash/binary, (exxhash:xxhash128(Bin))/binary>>).

% Read the limit with every chunk. This lets users tweak the limit and get an immediate effect.
rate_limit(Len, When) ->
    Rate = config:get_integer("reshard", "move_file_copy_rate_limit", ?RATE_LIMIT),
    {Msec, When1} = wait_msec(now_usec(), When, Len, Rate),
    Msec > 0 andalso timer:sleep(Msec),
    When1.

% How long to wait before sending len bytes and when the next chunk may go.
% Don't burst after a longer stall than the slack.
wait_msec(Now, _When, _Len, Rate) when Rate =< 0 ->
    {0, Now};
wait_msec(Now, When, Len, Rate) ->
    At = max(Now - ?RATE_SLACK_USEC, When),
    {max(0, At - Now) div 1000, At + Len * 1000000 div Rate}.

now_usec() ->
    erlang:monotonic_time(microsecond).

call(Pid, Ref, Msg) ->
    Pid ! {Ref, self(), Msg},
    receive
        {Ref, {reply, ok}} ->
            ok;
        {Ref, {reply, {error, Reason}}} ->
            exit({error, {filecopy_receiver, Reason}});
        {'DOWN', Ref, process, _, Reason} ->
            exit({error, {filecopy_receiver_down, Reason}})
    after ?TIMEOUT_MSEC ->
        exit({error, filecopy_timeout})
    end.

% Receiver

receiver_start(Name, Sender) when is_binary(Name), is_pid(Sender) ->
    case couch_server:exists(Name) of
        true ->
            {error, target_exists};
        false ->
            % We don't resume index copies, re-copy them from scratch on retry
            SearchDir = search_dir(Name),
            with_search_dir(SearchDir, fun file:del_dir_r/1),
            {ok, spawn(?MODULE, receiver_init, [Name, Sender, SearchDir])}
    end.

receiver_init(Name, Sender, SearchDir) ->
    Ref = monitor(process, Sender),
    St = #{
        name => Name,
        sender => Sender,
        ref => Ref,
        file => undefined,
        done => []
    },
    try
        recv_loop(St)
    after
        cleanup_rpc(Name, SearchDir)
    end.

% Files get their "final" names on commit only. Db file is last. This way the
% shard file appears on the target "atomically" as it were.
recv_loop(#{name := Name, sender := Sender, ref := Ref, file := File, done := Done} = St) ->
    receive
        {Tag, Sender, {open, Key}} when File =:= undefined ->
            {Path, Tmp, Final} = paths(Name, Key),
            ok = filelib:ensure_dir(Path),
            {ok, Fd} = file:open(Path, [write, raw, binary]),
            Sender ! {Tag, {reply, ok}},
            recv_loop(St#{file := {Fd, Tmp, Final, 0, ~""}});
        {Tag, Sender, {chunk, Bin}} when File =/= undefined ->
            {Fd, Tmp, Final, Bytes, Hash} = File,
            ok = file:write(Fd, Bin),
            Sender ! {Tag, ack},
            File1 = {Fd, Tmp, Final, Bytes + byte_size(Bin), hash(Hash, Bin)},
            recv_loop(St#{file := File1});
        {Tag, Sender, {close, Size, SenderHash}} when File =/= undefined ->
            {Fd, Tmp, Final, Bytes, Hash} = File,
            ok = file:datasync(Fd),
            ok = file:close(Fd),
            case {Bytes, Hash} of
                {Size, SenderHash} ->
                    Sender ! {Tag, {reply, ok}},
                    recv_loop(St#{file := undefined, done := [{Tmp, Final} | Done]});
                _ ->
                    Error = {mismatch, Final, {Size, SenderHash}, {Bytes, Hash}},
                    Sender ! {Tag, {reply, {error, Error}}}
            end;
        {Tag, Sender, commit} when File =:= undefined ->
            lists:foreach(
                fun({Tmp, Final}) -> ok = file:rename(Tmp, Final) end,
                lists:uniq(lists:reverse(Done))
            ),
            Sender ! {Tag, {reply, ok}};
        {'DOWN', Ref, process, Sender, _} ->
            File =:= undefined orelse file:close(element(1, File))
    end.

cleanup_rpc(Name) when is_binary(Name) ->
    cleanup_rpc(Name, search_dir(Name)).

cleanup_rpc(Name, SearchDir) ->
    DbTmp = final_path(Name, db) ++ ?TMP_SUFFIX,
    ViewDir = couch_index_util:index_dir(mrview, Name),
    ViewTmps = filelib:wildcard(filename:join(ViewDir, "*.view" ++ ?TMP_SUFFIX)),
    lists:foreach(fun(Path) -> file:delete(Path) end, [DbTmp | ViewTmps]),
    with_search_dir(SearchDir, fun cleanup_search/1).

% We have to remove snapshot to avoid wasting disk space. If a worker of a job
% is killed, it can't clean up so we do it for them.
cleanup_search_on_exit(Dir) ->
    Pid = self(),
    spawn(fun() ->
        Ref = monitor(process, Pid),
        receive
            {'DOWN', Ref, process, Pid, _} -> cleanup_search(Dir)
        end
    end).

cleanup_search(Dir) ->
    Tmps = filelib:wildcard(filename:join(Dir, "*" ++ ?TMP_SUFFIX)),
    lists:foreach(fun(Path) -> file:del_dir_r(Path) end, Tmps).

% Ask clouseau for the directory once and pass the answer around
with_search_dir({ok, Dir}, Fun) ->
    Fun(Dir),
    ok;
with_search_dir(_, _Fun) ->
    ok.

% Search index is a directory so we rename it as a whole
paths(_Name, {search, Dir, File}) ->
    Tmp = Dir ++ ?TMP_SUFFIX,
    {filename:join(Tmp, File), Tmp, Dir};
paths(Name, Key) ->
    Final = final_path(Name, Key),
    Tmp = Final ++ ?TMP_SUFFIX,
    {Tmp, Tmp, Final}.

final_path(Name, db) ->
    {ok, Path} = couch_server:get_engine_path(Name, couch_bt_engine),
    Path;
final_path(Name, {view, Sig}) ->
    view_path(Name, Sig).

view_path(Name, Sig) ->
    couch_index_util:index_file(mrview, Name, binary_to_list(Sig) ++ ".view").

-ifdef(TEST).

-include_lib("eunit/include/eunit.hrl").

-define(MB, 1048576).

rate_limiter_test() ->
    Now = 5000000,
    % No limit
    ?assertEqual({0, Now}, wait_msec(Now, Now + 9000000, ?MB, 0)),
    % 1MB chunks at 4MB per second are 250 msec apart
    ?assertEqual({0, Now + 250000}, wait_msec(Now, Now, ?MB, 4 * ?MB)),
    ?assertEqual({250, Now + 500000}, wait_msec(Now, Now + 250000, ?MB, 4 * ?MB)),
    % A little behind is made up for
    ?assertEqual({0, Now - 50000 + 250000}, wait_msec(Now, Now - 50000, ?MB, 4 * ?MB)),
    % Far behind, only the slack is made up for
    ?assertEqual(
        {0, Now - ?RATE_SLACK_USEC + 250000},
        wait_msec(Now, Now - 60000000, ?MB, 4 * ?MB)
    ).

-endif.
