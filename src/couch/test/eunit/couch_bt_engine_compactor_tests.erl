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

-module(couch_bt_engine_compactor_tests).

-include_lib("couch/include/couch_eunit.hrl").
-include_lib("couch/include/couch_db.hrl").

-define(DELAY, 100).
-define(WAIT_DELAY_COUNT, 50).

setup() ->
    DbName = ?tempdb(),
    {ok, Db} = couch_db:create(DbName, [?ADMIN_CTX]),
    ok = couch_db:close(Db),
    create_docs(DbName),
    DbName.

teardown(DbName) when is_binary(DbName) ->
    meck:unload(),
    config:delete("database_compaction", "doc_buffer_size", false),
    config:delete("database_compaction", "checkpoint_after", false),
    couch_server:delete(DbName, [?ADMIN_CTX]),
    ok.

basic_compaction_test_() ->
    {
        setup,
        fun test_util:start_couch/0,
        fun test_util:stop_couch/1,
        {
            foreach,
            fun setup/0,
            fun teardown/1,
            [
                fun compaction_resume/1,
                fun is_compacting_works/1,
                fun preserve_purges_without_all_checkpoints/1,
                fun purge_copy_uses_checkpoint_after/1
            ]
        }
    }.

compaction_resume(DbName) ->
    ?_test(begin
        check_db_validity(DbName),
        compact_db(DbName),
        check_db_validity(DbName),

        % Force an error when copying document ids
        with_mecked_emsort(fun() ->
            compact_db(DbName)
        end),

        check_db_validity(DbName),
        compact_db(DbName),
        check_db_validity(DbName)
    end).

is_compacting_works(DbName) ->
    ?_test(begin
        check_db_validity(DbName),
        meck:new(couch_emsort, [passthrough]),
        ok = wait_in_emsort_bind(self()),
        {_Pid, Ref} = spawn_monitor(fun() -> compact_db(DbName) end),
        receive
            {in_emsort_bind, From} ->
                % When emsort:open(Fd, Options) is called the files should
                % have been created already
                ?assert(couch_db:is_compacting(DbName)),
                From ! {please_continue, self()}
        end,
        receive
            {'DOWN', Ref, _, _, _} -> ok
        end,
        meck:unload(couch_emsort)
    end).

preserve_purges_without_all_checkpoints(DbName) ->
    ?_test(begin
        purge_docs(DbName),
        ?assertEqual({1, 3, 3}, purge_info_stats(DbName)),
        meck:new(mem3_rep, [passthrough]),
        meck:expect(mem3_rep, have_all_purge_checkpoints, 1, false),
        compact_db(DbName),
        ?assert(meck:called(mem3_rep, have_all_purge_checkpoints, 1)),
        ?assertEqual({1, 3, 3}, purge_info_stats(DbName)),
        meck:unload(mem3_rep)
    end).

purge_copy_uses_checkpoint_after(DbName) ->
    ?_test(begin
        config:set("database_compaction", "doc_buffer_size", "1", false),
        config:set("database_compaction", "checkpoint_after", "1", false),
        purge_docs(DbName),
        TestPid = self(),
        meck:new(couch_file, [passthrough]),
        meck:new(couch_bt_engine_compactor_ev, [passthrough]),
        meck:expect(couch_bt_engine_compactor_ev, event, fun
            (purge_done) ->
                TestPid ! {headers, meck:num_calls(couch_file, write_header, 2, self())};
            (_) ->
                ok
        end),
        compact_db(DbName),
        % Each of the 3 purges writes a header to both the data and the meta file
        receive
            {headers, Count} -> ?assertEqual(6, Count)
        end
    end).

purge_docs(DbName) ->
    couch_util:with_db(DbName, fun(Db) ->
        PurgeFun = fun(DocId) ->
            {ok, #doc{revs = {Pos, [Rev | _]}}} = couch_db:open_doc(Db, DocId, []),
            {couch_uuids:random(), DocId, [{Pos, Rev}]}
        end,
        PInfos = lists:map(PurgeFun, [~"doc1", ~"doc2", ~"doc3"]),
        {ok, _} = couch_db:purge_docs(Db, PInfos)
    end).

% Return {OldestPurgeSeq, PurgeSeq, PurgeInfosCount}
purge_info_stats(DbName) ->
    couch_util:with_db(DbName, fun(Db) ->
        FoldFun = fun(_, Acc) -> {ok, Acc + 1} end,
        {ok, Count} = couch_db:fold_purge_infos(Db, FoldFun, 0),
        {couch_db:get_oldest_purge_seq(Db), couch_db:get_purge_seq(Db), Count}
    end).

check_db_validity(DbName) ->
    couch_util:with_db(DbName, fun(Db) ->
        ?assertEqual({ok, 3}, couch_db:get_doc_count(Db)),
        ?assertEqual(3, couch_db:count_changes_since(Db, 0))
    end).

with_mecked_emsort(Fun) ->
    meck:new(couch_emsort, [passthrough]),
    meck:expect(couch_emsort, iter, fun(_) -> error(kaboom) end),
    try
        Fun()
    after
        meck:unload()
    end.

create_docs(DbName) ->
    couch_util:with_db(DbName, fun(Db) ->
        Doc1 = couch_doc:from_json_obj(
            {[
                {<<"_id">>, <<"doc1">>},
                {<<"value">>, 1}
            ]}
        ),
        Doc2 = couch_doc:from_json_obj(
            {[
                {<<"_id">>, <<"doc2">>},
                {<<"value">>, 2}
            ]}
        ),
        Doc3 = couch_doc:from_json_obj(
            {[
                {<<"_id">>, <<"doc3">>},
                {<<"value">>, 3}
            ]}
        ),
        {ok, _} = couch_db:update_docs(Db, [Doc1, Doc2, Doc3])
    end).

compact_db(DbName) ->
    couch_util:with_db(DbName, fun(Db) ->
        {ok, _} = couch_db:start_compact(Db)
    end),
    wait_db_compact_done(DbName, ?WAIT_DELAY_COUNT).

wait_db_compact_done(_DbName, 0) ->
    Failure = [
        {module, ?MODULE},
        {line, ?LINE},
        {reason, "DB compaction failed to finish"}
    ],
    error({assertion_failed, Failure});
wait_db_compact_done(DbName, N) ->
    IsDone = couch_util:with_db(DbName, fun(Db) ->
        not is_pid(couch_db:get_compactor_pid(Db))
    end),
    if
        IsDone ->
            ok;
        true ->
            timer:sleep(?DELAY),
            wait_db_compact_done(DbName, N - 1)
    end.

wait_in_emsort_bind(WaitingPid) when is_pid(WaitingPid) ->
    meck:expect(couch_emsort, open, fun(Fd, Options) ->
        % Intercept first call to bind only the rest should pass through
        meck:expect(couch_emsort, open, fun(F, O) ->
            meck:passthrough([F, O])
        end),
        WaitingPid ! {in_emsort_bind, self()},
        receive
            {please_continue, WaitingPid} ->
                ok
        end,
        meck:passthrough([Fd, Options])
    end).
