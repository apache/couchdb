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

-module(mem3_reshard_filecopy_test).

-include_lib("couch/include/couch_eunit.hrl").
-include_lib("couch/include/couch_db.hrl").
-include_lib("mem3/include/mem3.hrl").

-define(TIMEOUT, 60).
-define(DDOC, ~"_design/d").
-define(TMP, ".reshardfilemv").

start_couch() ->
    test_util:start_couch([mem3, fabric]).

stop_couch(Ctx) ->
    test_util:stop_couch(Ctx).

setup() ->
    DbName = ?tempdb(),
    ok = with_proc(fun() -> fabric:create_db(DbName, [{q, 1}, {n, 1}]) end),
    [#shard{name = Name} = Src] = mem3:local_shards(DbName),
    TgtName = binary:replace(Name, DbName, <<DbName/binary, "_copy">>),
    {DbName, Src, Src#shard{name = TgtName}}.

teardown({DbName, _Src, #shard{name = TgtName}}) ->
    meck:unload(),
    config:delete("reshard", "move_file_copy_rate_limit", false),
    couch_server:delete(TgtName, [?ADMIN_CTX]),
    file:del_dir_r(couch_index_util:index_dir("", TgtName)),
    with_proc(fun() -> fabric:delete_db(DbName, [?ADMIN_CTX]) end).

mem3_reshard_filecopy_test_() ->
    {
        "mem3 shard file copy tests",
        {
            setup,
            fun start_couch/0,
            fun stop_couch/1,
            {
                foreach,
                fun setup/0,
                fun teardown/1,
                [
                    ?TDEF_FE(t_cp_without_views, ?TIMEOUT),
                    ?TDEF_FE(t_cp_db_and_view, ?TIMEOUT),
                    ?TDEF_FE(t_cp_with_unbuilt_view, ?TIMEOUT),
                    ?TDEF_FE(t_cp_search_index, ?TIMEOUT),
                    ?TDEF_FE(t_cp_search_index_purges_compacted, ?TIMEOUT),
                    ?TDEF_FE(t_cp_view_purges_compacted, ?TIMEOUT),
                    ?TDEF_FE(t_cp_without_clouseau, ?TIMEOUT),
                    ?TDEF_FE(t_cp_with_stuck_clouseau, ?TIMEOUT),
                    ?TDEF_FE(t_cp_with_stuck_snapshot, ?TIMEOUT),
                    ?TDEF_FE(t_search_dir_owner_check, ?TIMEOUT),
                    ?TDEF_FE(t_target_exists, ?TIMEOUT),
                    ?TDEF_FE(t_own_checkpoint_is_not_copied, ?TIMEOUT),
                    ?TDEF_FE(t_rate_limit, ?TIMEOUT),
                    ?TDEF_FE(t_engine_check, ?TIMEOUT),
                    ?TDEF_FE(t_cleanup_works_on_death, ?TIMEOUT),
                    ?TDEF_FE(t_cleanup_removes_temp_junk, ?TIMEOUT),
                    ?TDEF_FE(t_hashing_works, ?TIMEOUT)
                ]
            }
        }
    }.

t_cp_without_views({DbName, Src, Tgt}) ->
    add_docs(DbName, 1, 10),
    #shard{name = TgtName} = Tgt,
    ?assertMatch({ok, [{db, _}]}, mem3_reshard_filecopy:copy(Src, Tgt)),
    ?assertEqual([], view_files(TgtName)),
    ?assertMatch(#{doc_count := 10}, db_info(TgtName)).

t_cp_db_and_view({DbName, Src, Tgt}) ->
    % Add a healthy amount of views
    add_docs(DbName, 1, 100),
    add_view(DbName),
    ?assertEqual(100, view_count(DbName)),
    add_local_doc(DbName),
    #shard{name = SrcName} = Src,
    #shard{name = TgtName} = Tgt,
    [SrcView] = view_files(SrcName),

    % views go first then dbs
    ?assertMatch({ok, [{{view, _}, _}, {db, _}]}, mem3_reshard_filecopy:copy(Src, Tgt)),
    ?assertEqual([], tmp_files(TgtName)),
    ?assertEqual(file:read_file(db_file(SrcName)), file:read_file(db_file(TgtName))),
    [TgtView] = view_files(TgtName),
    ?assertEqual(filename:basename(SrcView), filename:basename(TgtView)),
    ?assertEqual(file:read_file(SrcView), file:read_file(TgtView)),
    % Ensure we get the same uuid, seqs and local docs
    SrcInfo = db_info(SrcName),
    TgtInfo = db_info(TgtName),
    ?assertMatch(#{doc_count := 101, update_seq := 101}, SrcInfo),
    ?assertEqual(SrcInfo, TgtInfo),
    ?assertMatch({ok, #doc{}}, open_doc(TgtName, ~"_local/l")),
    ?assertMatch({ok, #doc{}}, open_doc(TgtName, ~"doc050")).

t_cp_with_unbuilt_view({DbName, Src, Tgt}) ->
    % We had a view but it was not built. We expect to get the same sig!
    add_docs(DbName, 1, 10),
    add_view(DbName),
    #shard{name = SrcName} = Src,
    #shard{name = TgtName} = Tgt,
    lists:foreach(fun(F) -> ok = file:delete(F) end, view_files(SrcName)),
    ?assertMatch({ok, [{db, _}]}, mem3_reshard_filecopy:copy(Src, Tgt)),
    ?assertEqual([], view_files(TgtName)),
    ?assertMatch(#{doc_count := 11}, db_info(TgtName)).

t_cp_search_index({DbName, Src, Tgt}) ->
    #shard{name = SrcName} = Src,
    #shard{name = TgtName} = Tgt,
    Root = mock_clouseau(),
    % The third index is not built
    [Sig1, Sig2, _] = add_search(DbName, [~"i1", ~"i2", ~"i3"]),
    Files = [{"_0.cfs", ~"docs"}, {"segments_1", ~"one"}],
    write_files(filename:join([Root, SrcName, Sig1]), Files),
    write_files(filename:join([Root, SrcName, Sig2]), Files),
    % Let's pretend an older copy left these around. They shouldn't end up in
    % the new index
    write_files(filename:join([Root, TgtName, Sig1]), [{"segments_9", ~"old"}]),
    write_files(filename:join([Root, TgtName, "0123"]), [{"segments_9", ~"old"}]),

    {ok, Sent} = with_proc(fun() -> mem3_reshard_filecopy:copy(Src, Tgt) end),
    ?assertMatch([{{search, _, _}, _}, _, _, {{search, _, _}, _}, {db, _}], Sent),
    Expect = lists:sort([{filename:join(S, F), B} || S <- [Sig1, Sig2], {F, B} <- Files]),
    ?assertEqual(Expect, read_files(filename:join(Root, TgtName))),
    % We should be cleaning up after ourselves
    SrcDir = filename:join(Root, binary_to_list(SrcName)),
    WaitFun = fun() ->
        case filelib:wildcard("*" ++ ?TMP, SrcDir) of
            [] -> ok;
            _ -> wait
        end
    end,
    ?assertEqual(ok, test_util:wait(WaitFun)),
    ?assertEqual(Expect, read_files(list_to_binary(SrcDir))),
    ?assertMatch(#{doc_count := 1}, db_info(TgtName)),
    ok = file:del_dir_r(Root).

t_cp_search_index_purges_compacted({DbName, Src, Tgt}) ->
    #shard{name = SrcName} = Src,
    #shard{name = TgtName} = Tgt,
    add_docs(DbName, 1, 10),
    meck:new(couch_db, [passthrough]),
    Root = mock_clouseau(),
    [Sig] = add_search(DbName, [~"i1"]),
    write_files(filename:join([Root, SrcName, Sig]), [{"segments_1", ~"whatevs"}]),
    meck:expect(couch_db, get_oldest_purge_seq, 1, meck:seq([5, 7])),
    ?assertError(
        {error, {filecopy_purges_compacted, 5, 7}},
        with_proc(fun() -> mem3_reshard_filecopy:copy(Src, Tgt) end)
    ),
    ?assertNot(couch_server:exists(TgtName)),
    WaitFun = fun() ->
        case read_files(filename:join(Root, TgtName)) ++ tmp_files(TgtName) of
            [] -> ok;
            _ -> wait
        end
    end,
    ?assertEqual(ok, test_util:wait(WaitFun)),
    % The first purge info is not a dropped one
    meck:reset(couch_db),
    meck:expect(couch_db, get_oldest_purge_seq, 1, meck:seq([0, 1])),
    {ok, Sent} = with_proc(fun() -> mem3_reshard_filecopy:copy(Src, Tgt) end),
    ?assertMatch([{{search, _, _}, _}, {db, _}], Sent),
    % 1 at startup + 2 (once for every file)
    ?assertEqual(3, meck:num_calls(couch_db, get_oldest_purge_seq, 1)),
    ok = file:del_dir_r(Root).

t_cp_view_purges_compacted({DbName, Src, Tgt}) ->
    % Without search indexes too, a view would reset on the target
    add_docs(DbName, 1, 10),
    add_view(DbName),
    meck:new(couch_db, [passthrough]),
    meck:expect(couch_db, get_oldest_purge_seq, 1, meck:seq([5, 7])),
    ?assertError(
        {error, {filecopy_purges_compacted, 5, 7}},
        with_proc(fun() -> mem3_reshard_filecopy:copy(Src, Tgt) end)
    ),
    #shard{name = TgtName} = Tgt,
    ?assertNot(couch_server:exists(TgtName)).

t_cp_without_clouseau({DbName, Src, Tgt}) ->
    add_search(DbName, [~"i1"]),
    #shard{name = TgtName} = Tgt,
    ?assertMatch({ok, [{db, _}]}, mem3_reshard_filecopy:copy(Src, Tgt)),
    ?assertMatch(#{doc_count := 1}, db_info(TgtName)).

t_cp_with_stuck_clouseau({DbName, Src, Tgt}) ->
    mock_clouseau(),
    meck:expect(clouseau_rpc, can_snapshot, fun() -> timer:sleep(infinity) end),
    #shard{name = SrcName} = Src,
    #shard{name = TgtName} = Tgt,
    % No search indexes so everything works
    ?assertMatch({ok, [{db, _}]}, mem3_reshard_filecopy:copy(Src, Tgt)),
    ok = couch_server:delete(TgtName, [?ADMIN_CTX]),
    % With search, fail and retry
    add_search(DbName, [~"i1"]),
    ?assertExit(
        {error, {filecopy_search_timeout, SrcName}},
        mem3_reshard_filecopy:copy(Src, Tgt)
    ),
    ?assertNot(couch_server:exists(TgtName)).

t_cp_with_stuck_snapshot({DbName, Src, Tgt}) ->
    % Multiple indexes and a timeout
    #shard{name = SrcName} = Src,
    #shard{name = TgtName} = Tgt,
    Root = mock_clouseau(),
    Test = self(),
    [Sig1, _, _] = Sigs = add_search(DbName, [~"i1", ~"i2", ~"i3"]),
    [write_files(filename:join([Root, SrcName, Sig]), [{"segments_1", ~"one"}]) || Sig <- Sigs],
    meck:expect(clouseau_rpc, create_snapshot, fun(Path, Dir) ->
        case lists:suffix(Sig1, ?b2l(Path)) of
            true ->
                snapshot(Root, Path, Dir);
            false ->
                Test ! snapshot,
                timer:sleep(1500),
                ok = snapshot(Root, Path, Dir),
                Test ! snapshot_done,
                ok
        end
    end),
    Copy = fun() -> mem3_reshard_filecopy:copy(Src, Tgt) end,
    % Oops! timeout
    ?assertError({error, {filecopy_search_timeout, SrcName}}, with_proc(Copy)),
    ?assertNot(couch_server:exists(TgtName)),
    receive
        snapshot_done -> ok
    after 10000 -> error(timeout)
    end,
    % Cleanup up 1st and late one. We don't want to leave junk behind
    SrcDir = filename:join(Root, binary_to_list(SrcName)),
    WaitFun = fun() ->
        case filelib:wildcard("*" ++ ?TMP, SrcDir) of
            [] -> ok;
            _ -> wait
        end
    end,
    ?assertEqual(ok, test_util:wait(WaitFun)),
    Calls = fun Recv() ->
        receive
            snapshot -> [snapshot | Recv()]
        after 0 -> []
        end
    end,
    % Never tried the 3rd one
    ?assertEqual([snapshot], Calls()),
    ok = file:del_dir_r(Root).

t_search_dir_owner_check({_DbName, #shard{name = Name}, _Tgt}) ->
    Root = mock_clouseau(),
    % Clouseau's directory is not on this host
    ?assertEqual(not_available, mem3_reshard_filecopy:search_dir(Name)),
    ok = file:make_dir(Root),
    ?assertEqual({ok, filename:join(Root, ?b2l(Name))}, mem3_reshard_filecopy:search_dir(Name)),
    ok = file:del_dir(Root).

t_target_exists({DbName, Src, Tgt}) ->
    % Don't overwrite or mess with an existing target by default
    add_docs(DbName, 1, 10),
    #shard{name = TgtName} = Tgt,
    {ok, _} = mem3_reshard_filecopy:copy(Src, Tgt),
    add_docs(DbName, 11, 20),
    ?assertExit(
        {error, {filecopy_receiver, _, target_exists}},
        mem3_reshard_filecopy:copy(Src, Tgt)
    ),
    % The count is from the first copy. We didn't blow it away
    ?assertMatch(#{doc_count := 10}, db_info(TgtName)),
    ?assertEqual([], tmp_files(TgtName)).

t_own_checkpoint_is_not_copied({DbName, Src, Tgt}) ->
    % Make sure checkpoint cleanup works
    add_docs(DbName, 1, 10),
    #shard{name = SrcName} = Src,
    #shard{name = TgtName} = Tgt,
    #{uuid := UUID} = db_info(SrcName),
    Id = mem3_rep:make_local_id(UUID, UUID),
    {ok, _} = couch_util:with_db(SrcName, fun(Db) ->
        couch_db:update_doc(Db, #doc{id = Id, body = {[{~"seq", 99}]}}, [])
    end),
    ?assertMatch({ok, #doc{}}, open_doc(SrcName, Id)),
    {ok, _} = mem3_reshard_filecopy:copy(Src, Tgt),
    ?assertMatch({not_found, _}, open_doc(SrcName, Id)),
    ?assertMatch({not_found, _}, open_doc(TgtName, Id)),
    ?assertMatch(#{doc_count := 10}, db_info(TgtName)).

t_rate_limit({DbName, Src, Tgt}) ->
    add_docs(DbName, 1, 100),
    add_view(DbName),
    #shard{name = SrcName} = Src,
    #shard{name = TgtName} = Tgt,
    % Make the rate equal to the size so we get a file per second.
    [ViewFile] = view_files(SrcName),
    Rate = filelib:file_size(ViewFile),
    config:set("reshard", "move_file_copy_rate_limit", integer_to_list(Rate), false),
    {Usec, {ok, _}} = timer:tc(fun() -> mem3_reshard_filecopy:copy(Src, Tgt) end),
    ?assert(Usec >= 990000),
    ?assertEqual(file:read_file(db_file(SrcName)), file:read_file(db_file(TgtName))).

t_engine_check({DbName, Src, Tgt}) ->
    % This is unlikely but let's test it anyway
    add_docs(DbName, 1, 10),
    #shard{name = TgtName} = Tgt,
    meck:new(couch_db_engine, [passthrough]),
    meck:expect(couch_db_engine, get_engine, 1, some_other_engine),
    ?assertEqual(not_supported, mem3_reshard_filecopy:copy(Src, Tgt)),
    meck:unload(couch_db_engine),
    ?assertNot(couch_server:exists(TgtName)),
    ?assertEqual([], tmp_files(TgtName)).

t_cleanup_works_on_death({_DbName, _Src, #shard{name = TgtName}}) ->
    % If sender dies receiver will clean up
    Test = self(),
    {Sender, SenderRef} = spawn_monitor(fun() ->
        {ok, Pid} = mem3_reshard_filecopy:receiver_start(TgtName, self()),
        ok = req(Pid, {open, db}),
        ack = req(Pid, {chunk, ~"some bytes"}),
        Test ! {receiver, Pid},
        receive
            die -> ok
        end
    end),
    Receiver =
        receive
            {receiver, Pid} -> Pid
        after 10000 -> error(timeout)
        end,
    ReceiverRef = monitor(process, Receiver),
    ?assertEqual([db_file(TgtName) ++ ?TMP], tmp_files(TgtName)),
    Sender ! die,
    wait_down(SenderRef),
    wait_down(ReceiverRef),
    ?assertEqual([], tmp_files(TgtName)),
    ?assertNot(couch_server:exists(TgtName)).

t_cleanup_removes_temp_junk({_DbName, _Src, #shard{name = TgtName} = Tgt}) ->
    DbTmp = db_file(TgtName) ++ ?TMP,
    ViewTmp = filename:join(view_dir(TgtName), "0123456789abcdef.view" ++ ?TMP),
    ok = filelib:ensure_dir(DbTmp),
    ok = filelib:ensure_dir(ViewTmp),
    ok = file:write_file(DbTmp, ~"x"),
    ok = file:write_file(ViewTmp, ~"y"),
    ?assertEqual(lists:sort([DbTmp, ViewTmp]), tmp_files(TgtName)),
    ?assertEqual(ok, mem3_reshard_filecopy:cleanup(Tgt)),
    ?assertEqual([], tmp_files(TgtName)).

t_hashing_works({_DbName, _Src, #shard{name = TgtName}}) ->
    Bin = ~"bananas",
    {ok, Pid} = mem3_reshard_filecopy:receiver_start(TgtName, self()),
    Ref = monitor(process, Pid),
    ok = req(Pid, {open, db}),
    ack = req(Pid, {chunk, Bin}),
    Res = req(Pid, {close, byte_size(Bin), ~"wrong hash"}),
    ?assertMatch({error, {mismatch, _, _, _}}, Res),
    wait_down(Ref),
    ?assertEqual([], tmp_files(TgtName)),
    ?assertNot(couch_server:exists(TgtName)).

% Helpers

req(Pid, Msg) ->
    Tag = make_ref(),
    Pid ! {Tag, self(), Msg},
    receive
        {Tag, {reply, Reply}} -> Reply;
        {Tag, ack} -> ack
    after 10000 -> error(timeout)
    end.

wait_down(Ref) ->
    receive
        {'DOWN', Ref, process, _, _} -> ok
    after 10000 -> error(timeout)
    end.

db_file(Name) ->
    {ok, Path} = couch_server:get_engine_path(Name, couch_bt_engine),
    Path.

view_dir(Name) ->
    couch_index_util:index_dir(mrview, Name).

view_files(Name) ->
    lists:sort(filelib:wildcard(filename:join(view_dir(Name), "*.view"))).

tmp_files(Name) ->
    lists:sort(
        filelib:wildcard(db_file(Name) ++ ?TMP) ++
            filelib:wildcard(filename:join(view_dir(Name), "*" ++ ?TMP))
    ).

db_info(Name) ->
    couch_util:with_db(Name, fun(Db) ->
        {ok, DocCount} = couch_db:get_doc_count(Db),
        #{
            doc_count => DocCount,
            update_seq => couch_db:get_update_seq(Db),
            purge_seq => couch_db:get_purge_seq(Db),
            uuid => couch_db:get_uuid(Db),
            epochs => couch_db:get_epochs(Db)
        }
    end).

open_doc(Name, Id) ->
    couch_util:with_db(Name, fun(Db) -> couch_db:open_doc(Db, Id, []) end).

add_docs(DbName, From, To) ->
    Docs = [
        #doc{id = iolist_to_binary(io_lib:format("doc~3..0B", [I])), body = {[{~"v", I}]}}
     || I <- lists:seq(From, To)
    ],
    {ok, _} = with_proc(fun() -> fabric:update_docs(DbName, Docs, [?ADMIN_CTX]) end),
    ok.

add_local_doc(DbName) ->
    Doc = #doc{id = ~"_local/l", body = {[{~"a", 1}]}},
    {ok, _} = with_proc(fun() -> fabric:update_doc(DbName, Doc, [?ADMIN_CTX]) end),
    ok.

add_view(DbName) ->
    Views = {[{~"v", {[{~"map", ~"function(doc) { emit(doc.v, null); }"}]}}]},
    DDoc = #doc{id = ?DDOC, body = {[{~"views", Views}]}},
    {ok, _} = with_proc(fun() -> fabric:update_doc(DbName, DDoc, [?ADMIN_CTX]) end),
    view_count(DbName),
    ok.

add_search(DbName, Names) ->
    Fun = fun(Name) -> <<"function(doc) { index('", Name/binary, "', doc.v); }">> end,
    Indexes = {[{Name, {[{~"index", Fun(Name)}]}} || Name <- Names]},
    DDoc = #doc{id = ?DDOC, body = {[{~"indexes", Indexes}]}},
    {ok, _} = with_proc(fun() -> fabric:update_doc(DbName, DDoc, [?ADMIN_CTX]) end),
    Sigs = maps:keys(dreyfus_util:get_signatures_from_ddocs(DbName, [DDoc])),
    lists:sort([binary_to_list(Sig) || Sig <- Sigs]).

% Set up clouseau in a tmp location
mock_clouseau() ->
    Root = ?tempfile(),
    meck:new(clouseau_rpc, [passthrough]),
    meck:expect(clouseau_rpc, can_snapshot, 0, true),
    meck:expect(clouseau_rpc, get_root_dir, 0, {ok, ?l2b(Root)}),
    meck:expect(clouseau_rpc, create_snapshot, fun(Path, Dir) -> snapshot(Root, Path, Dir) end),
    Root.

snapshot(Root, Path, Dir) ->
    Index = filename:join(Root, Path),
    ok = file:make_dir(Dir),
    {ok, Names} = file:list_dir(Index),
    [ok = file:make_link(filename:join(Index, N), filename:join(Dir, N)) || N <- Names],
    ok.

write_files(Dir, Files) ->
    ok = filelib:ensure_path(Dir),
    [ok = file:write_file(filename:join(Dir, Name), Bin) || {Name, Bin} <- Files].

read_files(Dir) ->
    Paths = filelib:wildcard("*/*", binary_to_list(Dir)),
    [
        begin
            {ok, Bin} = file:read_file(filename:join(Dir, Path)),
            {Path, Bin}
        end
     || Path <- lists:sort(Paths)
    ].

view_count(DbName) ->
    {ok, Rows} = with_proc(fun() -> fabric:query_view(DbName, ~"d", ~"v") end),
    length([Row || {row, _} = Row <- Rows]).

with_proc(Fun) ->
    GL = group_leader(),
    {Pid, Ref} = spawn_monitor(fun() ->
        group_leader(GL, self()),
        exit({with_proc_res, Fun()})
    end),
    receive
        {'DOWN', Ref, process, Pid, {with_proc_res, Res}} ->
            Res;
        {'DOWN', Ref, process, Pid, Error} ->
            error(Error)
    after 30000 ->
        erlang:demonitor(Ref, [flush]),
        exit(Pid, kill),
        error({with_proc_timeout, Fun})
    end.
