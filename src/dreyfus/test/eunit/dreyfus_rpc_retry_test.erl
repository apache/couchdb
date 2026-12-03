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

-module(dreyfus_rpc_retry_test).

-include_lib("couch/include/couch_eunit.hrl").

dreyfus_rpc_retry_test_() ->
    {
        setup,
        fun() ->
            meck:new(dreyfus_index_manager, [non_strict]),
            meck:new(dreyfus_index, [non_strict]),
            meck:expect(dreyfus_index_manager, get_index, fun(_, _) -> {ok, self()} end),
            meck:expect(dreyfus_index, await, fun(_, _) -> {ok, self(), 0} end)
        end,
        fun(_) -> meck:unload() end,
        ?TDEF_FE(index_closed_under_call_is_retried)
    }.

index_closed_under_call_is_retried(_) ->
    NoProc = {noproc, {gen_server, call, []}},
    Closed = [
        fun() -> {'EXIT', lru} end,
        fun() -> {'EXIT', noproc} end,
        fun() -> {'EXIT', NoProc} end,
        fun() -> {error, lru} end,
        fun() -> exit(NoProc) end
    ],
    lists:foreach(fun(F) -> ?assertEqual(retry, call_search(F)) end, Closed),
    % dreyfus_index stopping while we wait on it
    meck:expect(dreyfus_index, await, fun(_, _) -> exit({normal, {gen_server, call, []}}) end),
    ?assertEqual(retry, call_search(fun() -> ok end)),
    meck:expect(dreyfus_index, await, fun(_, _) -> {ok, self(), 0} end),
    % other results are passed through
    Others = [{ok, hits}, {error, bad_request}, {'EXIT', noconnection}],
    lists:foreach(fun(R) -> ?assertEqual(R, call_search(fun() -> R end)) end, Others).

call_search(Search) ->
    meck:expect(dreyfus_index, search, fun(_, _) -> Search() end),
    dreyfus_rpc:try_index_call(search, <<"db">>, index, args, 0).
