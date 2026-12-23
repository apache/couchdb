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
    receiver_init/2,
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

% Do the copy. Return the files sent + their sizes
-spec copy(#shard{}, #shard{}) ->
    {ok, [{db | {view, binary()} | {search, string(), string()}, non_neg_integer()}]}
    | not_supported.
copy(#shard{name = SrcName}, #shard{name = TgtName, node = TgtNode} = Tgt) ->
    case source_files(SrcName, Tgt) of
        not_supported ->
            not_supported;
        Files ->
            Pid = start_receiver(TgtNode, TgtName),
            Ref = monitor(process, Pid),
            try
                SendFun = fun(File, When) -> send_file(Pid, Ref, File, When) end,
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
% them on the target so don't fail the job.
search_files(Name, DbPath, #shard{name = TgtName, node = TgtNode}) ->
    try
        {ok, DDocs} = mem3_reshard_index:design_docs(Name),
        case maps:keys(dreyfus_util:get_signatures_from_ddocs(Name, DDocs)) of
            [] ->
                [];
            Sigs ->
                {ok, TgtDir} = rpc:call(TgtNode, ?MODULE, search_dir, [TgtName], ?TIMEOUT_MSEC),
                {ok, Dir} = search_dir(Name),
                cleanup_search_on_exit(Name),
                [
                    {{search, filename:join(TgtDir, Sig), File}, Path}
                 || Sig <- lists:map(fun binary_to_list/1, lists:sort(Sigs)),
                    {File, Path} <- search_snapshot(Name, Sig, DbPath, filename:join(Dir, Sig))
                ]
        end
    catch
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
    case SameUid andalso clouseau_rpc:create_snapshot(IndexPath, Dir1) of
        ok ->
            {ok, Files} = file:list_dir(Dir),
            [{File, filename:join(Dir, File)} || File <- Files];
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
search_dir(Name) ->
    case clouseau_rpc:can_snapshot() andalso clouseau_rpc:get_root_dir() of
        {ok, Root} ->
            Root1 = unicode:characters_to_list(Root),
            {ok, filename:join(Root1, binary_to_list(Name))};
        _ ->
            not_available
    end.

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
send_file(Pid, Ref, {Key, Path}, When) ->
    case file:open(Path, [read, raw, binary]) of
        {ok, Fd} ->
            try
                {ok, Size} = file:position(Fd, eof),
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
            with_search_dir(Name, fun file:del_dir_r/1),
            {ok, spawn(?MODULE, receiver_init, [Name, Sender])}
    end.

receiver_init(Name, Sender) ->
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
        cleanup_rpc(Name)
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
    DbTmp = final_path(Name, db) ++ ?TMP_SUFFIX,
    ViewDir = couch_index_util:index_dir(mrview, Name),
    ViewTmps = filelib:wildcard(filename:join(ViewDir, "*.view" ++ ?TMP_SUFFIX)),
    lists:foreach(fun(Path) -> file:delete(Path) end, [DbTmp | ViewTmps]),
    cleanup_search(Name).

% We have to remove snapshot to avoid wasting disk space. If a worker of a job
% is killed, it can't clean up so we do it for them.
cleanup_search_on_exit(Name) ->
    Pid = self(),
    spawn(fun() ->
        Ref = monitor(process, Pid),
        receive
            {'DOWN', Ref, process, Pid, _} -> cleanup_search(Name)
        end
    end).

cleanup_search(Name) ->
    with_search_dir(Name, fun(Dir) ->
        Tmps = filelib:wildcard(filename:join(Dir, "*" ++ ?TMP_SUFFIX)),
        lists:foreach(fun(Path) -> file:del_dir_r(Path) end, Tmps)
    end).

with_search_dir(Name, Fun) ->
    case search_dir(Name) of
        {ok, Dir} -> Fun(Dir);
        not_available -> ok
    end,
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
