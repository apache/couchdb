% Licensed under the Apache License, Version 2.0 (the "License"); you may not
% use this file except in compliance with the License. You may obtain a copy of
% the License at
%
% http://www.apache.org/licenses/LICENSE-2.0
%
% Unless required by applicable law or agreed to in writing, software
% distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
% WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
% License for the specific language governing permissions and limitations under
% the License.

-module(dreyfus_config_test).

-include_lib("eunit/include/eunit.hrl").

start() ->
    test_util:start_couch([dreyfus]).

setup() ->
    meck:new(ioq, [passthrough]).

teardown(_) ->
    config:delete("dreyfus", "index_snapshots", false),
    config:delete("dreyfus", "name", false),
    meck:unload().

dreyfus_config_test_() ->
    {
        "dreyfus config tests",
        {
            setup,
            fun start/0,
            fun test_util:stop_couch/1,
            {
                foreach,
                fun setup/0,
                fun teardown/1,
                [
                    fun check_black_list/0,
                    fun check_delete_from_blacklist/0,
                    fun check_index_snapshots_can_be_disabled/0
                ]
            }
        }
    }.

check_black_list() ->
    Index = "mydb.myddocid.myindexname",
    Index2 = "mydb2.myddocid2.myindexname2",
    Index3 = "mydb3.myddocid3.myindexname3",
    ok = config:set("dreyfus_blacklist", Index, "true"),
    ok = config:set("dreyfus_blacklist", Index2, "true"),
    ok = config:set("dreyfus_blacklist", Index3, "true"),
    dreyfus_test_util:wait_config_change(Index3, "true"),
    FinalBl = [Index3, Index2, Index],
    lists:foreach(
        fun(I) ->
            ?assertEqual("true", dreyfus_config:get(I))
        end,
        FinalBl
    ).

check_delete_from_blacklist() ->
    Index = "mydb.myddocid.myindexname",
    Index2 = "mydb2.myddocid2.myindexname2",
    ok = config:set("dreyfus_blacklist", Index, "true"),
    dreyfus_test_util:wait_config_change(Index, "true"),
    ok = config:delete("dreyfus_blacklist", Index),
    dreyfus_test_util:wait_config_change(Index, undefined),
    ok = config:set("dreyfus_blacklist", Index2, "true"),
    dreyfus_test_util:wait_config_change(Index2, "true"),
    ?assertEqual(undefined, dreyfus_config:get(Index)),
    ?assertEqual("true", dreyfus_config:get(Index2)).

check_index_snapshots_can_be_disabled() ->
    % We'll make a stand-in process for the main clouseau pid
    Test = self(),
    Main = spawn_link(fun Loop() ->
        receive
            {'$gen_call', From, version} ->
                Test ! version,
                gen_server:reply(From, {ok, ~"3.3.0"}),
                Loop()
        end
    end),
    true = register(main, Main),
    ok = config:set("dreyfus", "name", atom_to_list(node()), false),
    ?assert(clouseau_rpc:can_snapshot()),
    ok = config:set("dreyfus", "index_snapshots", "false", false),
    ?assertNot(clouseau_rpc:can_snapshot()),
    unlink(Main),
    exit(Main, kill),
    % only one call when snapshots are off
    ?assertEqual({messages, [version]}, process_info(self(), messages)),
    ?assertEqual(0, meck:num_calls(ioq, call_search, '_')).
