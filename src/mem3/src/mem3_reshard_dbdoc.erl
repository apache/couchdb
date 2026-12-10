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

-module(mem3_reshard_dbdoc).

-export([
    update_shard_map/1
]).

-include_lib("couch/include/couch_db.hrl").
-include("mem3_reshard.hrl").

-define(CONFLICT_RETRIES, 50).

update_shard_map(#job{source = Source} = Job) ->
    JobStr = mem3_reshard_job:jobfmt(Job),
    LogMsg1 = "~p : ~p calling update_shard_map",
    couch_log:notice(LogMsg1, [?MODULE, JobStr]),
    try
        ok = update_db_doc(Job, ?CONFLICT_RETRIES),
        LogMsg2 = "~p : ~p update_shard_map returned",
        couch_log:notice(LogMsg2, [?MODULE, JobStr]),
        TimeoutMSec = shard_update_timeout_msec(),
        UntilSec = mem3_reshard:now_sec() + (TimeoutMSec div 1000),
        case wait_source_removed(Source, 5, UntilSec) of
            true ->
                ok;
            false ->
                exit(shard_update_did_not_propagate)
        end
    catch
        _:Err ->
            exit(Err)
    end.

% Jobs for the same db may update the doc at the same time
update_db_doc(#job{type = Type, source = Source, target = Target} = Job, Retries) ->
    case mem3:get_db_doc(mem3:dbname(Source#shard.name)) of
        {ok, #doc{body = Body} = Doc} ->
            case is_updated(Body, Source, Target) of
                true ->
                    % A retried or restarted job may have updated it already
                    ok;
                false ->
                    NewBody = update_shard_props(Body, Source, Target, Type),
                    case mem3:update_db_doc(Doc#doc{body = NewBody}) of
                        {ok, _} ->
                            ok;
                        {error, conflict} when Retries > 0 ->
                            update_db_doc(Job, Retries - 1);
                        {error, UpdateError} ->
                            exit(UpdateError)
                    end
            end;
        Error ->
            exit(Error)
    end.

is_updated({Props}, #shard{} = Source, [#shard{} | _] = Targets) ->
    {ByNode} = couch_util:get_value(~"by_node", Props, {[]}),
    {ByRange} = couch_util:get_value(~"by_range", Props, {[]}),
    InByNode = fun(#shard{} = S) ->
        lists:member(range_key(S), couch_util:get_value(node_key(S), ByNode, []))
    end,
    InByRange = fun(#shard{} = S) ->
        lists:member(node_key(S), couch_util:get_value(range_key(S), ByRange, []))
    end,
    not InByNode(Source) andalso not InByRange(Source) andalso
        lists:all(InByNode, Targets) andalso lists:all(InByRange, Targets).

update_shard_props({Props0}, #shard{} = Source, [#shard{} | _] = Targets, Type) ->
    {ByNode0} = couch_util:get_value(<<"by_node">>, Props0, {[]}),
    ByNodeKV = {<<"by_node">>, {update_by_node(ByNode0, Source, Targets)}},
    Props1 = lists:keyreplace(<<"by_node">>, 1, Props0, ByNodeKV),

    {ByRange0} = couch_util:get_value(<<"by_range">>, Props1, {[]}),
    ByRangeKV = {<<"by_range">>, {update_by_range(ByRange0, Source, Targets)}},
    Props2 = lists:keyreplace(<<"by_range">>, 1, Props1, ByRangeKV),

    Changelog = couch_util:get_value(<<"changelog">>, Props2, []),
    ChangelogEntries = changelog_entries(Type, Source, Targets),
    ChangelogKV = {~"changelog", Changelog ++ ChangelogEntries},
    Props3 = lists:keyreplace(<<"changelog">>, 1, Props2, ChangelogKV),

    {Props3}.

changelog_entries(split, Source, Targets) ->
    {Node, Range} = {node_key(Source), range_key(Source)},
    TRanges = [range_key(T) || T <- Targets],
    [[~"split", Range, TRanges, Node]];
changelog_entries(move, Source, Targets) ->
    Adds = [[~"add", range_key(T), node_key(T)] || T <- Targets],
    Adds ++ [[~"remove", range_key(Source), node_key(Source)]].

update_by_node(ByNode, #shard{} = Source, [#shard{} | _] = Targets) ->
    ByNode1 = remove_range_from_node(ByNode, node_key(Source), range_key(Source)),
    lists:foldl(
        fun(#shard{} = T, Acc) ->
            add_range_to_node(Acc, node_key(T), range_key(T))
        end,
        ByNode1,
        Targets
    ).

remove_range_from_node(ByNode, NodeKey, Range) ->
    case lists:keyfind(NodeKey, 1, ByNode) of
        {_, Ranges} ->
            case lists:member(Range, Ranges) of
                true -> ok;
                false -> throw({source_node_missing_range, NodeKey, Range})
            end,
            case Ranges -- [Range] of
                [] ->
                    % last range gone => remove node entry
                    lists:keydelete(NodeKey, 1, ByNode);
                Ranges1 ->
                    lists:keyreplace(NodeKey, 1, ByNode, {NodeKey, lists:sort(Ranges1)})
            end;
        false ->
            throw({source_node_missing, NodeKey})
    end.

add_range_to_node(ByNode, NodeKey, Range) ->
    case lists:keyfind(NodeKey, 1, ByNode) of
        {_, Ranges} ->
            case lists:member(Range, Ranges) of
                true -> throw({target_node_already_has_range, NodeKey, Range});
                false -> ok
            end,
            lists:keyreplace(NodeKey, 1, ByNode, {NodeKey, lists:sort([Range | Ranges])});
        false ->
            % sort like fabric_db_create:make_document/3, not sure how hard of
            % a constraint that is
            lists:sort([{NodeKey, [Range]} | ByNode])
    end.

update_by_range(ByRange, Source, Targets) ->
    ByRange1 = remove_node_from_source(ByRange, Source),
    lists:foldl(fun add_node_to_target_foldl/2, ByRange1, Targets).

remove_node_from_source(ByRange, Source) ->
    {NodeKey, SKey} = {node_key(Source), range_key(Source)},
    {_, SourceNodes} = lists:keyfind(SKey, 1, ByRange),
    % Double check that source had node to begin with
    case lists:member(NodeKey, SourceNodes) of
        true ->
            ok;
        false ->
            throw({source_shard_missing_node, NodeKey, SourceNodes})
    end,
    SourceNodes1 = SourceNodes -- [NodeKey],
    case SourceNodes1 of
        [] ->
            % If last node deleted, remove entry
            lists:keydelete(SKey, 1, ByRange);
        _ ->
            lists:keyreplace(SKey, 1, ByRange, {SKey, SourceNodes1})
    end.

add_node_to_target_foldl(#shard{} = Target, ByRange) ->
    {NodeKey, TKey} = {node_key(Target), range_key(Target)},
    case lists:keyfind(TKey, 1, ByRange) of
        {_, Nodes} ->
            % Double check that target does not have node already
            case lists:member(NodeKey, Nodes) of
                false ->
                    ok;
                true ->
                    throw({target_shard_already_has_node, NodeKey, Nodes})
            end,
            Nodes1 = lists:sort([NodeKey | Nodes]),
            lists:keyreplace(TKey, 1, ByRange, {TKey, Nodes1});
        false ->
            % fabric_db_create:make_document/3 says they should be sorted
            lists:sort([{TKey, [NodeKey]} | ByRange])
    end.

node_key(#shard{node = Node}) ->
    couch_util:to_binary(Node).

range_key(#shard{range = [B, E]}) ->
    mem3_util:range_to_hex([B, E]).

shard_update_timeout_msec() ->
    config:get_integer("reshard", "shard_update_timeout_msec", 300000).

wait_source_removed(#shard{name = Name} = Source, SleepSec, UntilSec) ->
    case check_source_removed(Source) of
        true ->
            true;
        false ->
            case mem3_reshard:now_sec() < UntilSec of
                true ->
                    LogMsg = "~p : Waiting for shard ~p removal confirmation",
                    couch_log:notice(LogMsg, [?MODULE, Name]),
                    timer:sleep(SleepSec * 1000),
                    wait_source_removed(Source, SleepSec, UntilSec);
                false ->
                    false
            end
    end.

check_source_removed(#shard{name = Name}) ->
    DbName = mem3:dbname(Name),
    Live = mem3_util:live_nodes(),
    ShardNodes = [N || #shard{node = N} <- mem3:shards(DbName)],
    Nodes = lists:usort([N || N <- ShardNodes, lists:member(N, Live)]),
    {Responses, _} = rpc:multicall(Nodes, mem3, shards, [DbName]),
    Shards = lists:usort(lists:flatten(Responses)),
    [] =:= matching_shards(Name, node(), Shards).

matching_shards(Name, Node, Shards) ->
    [S || #shard{name = SN, node = N} = S <- Shards, SN =:= Name, N =:= Node].

-ifdef(TEST).

-include_lib("couch/include/couch_eunit.hrl").

-define(R0F, ~"00000000-ffffffff").
-define(R07, ~"00000000-7fffffff").
-define(R8F, ~"80000000-ffffffff").

update_shard_props_split_test() ->
    Props0 = props([{~"n1", [?R0F]}, {~"n2", [?R0F]}], [{?R0F, [~"n1", ~"n2"]}]),
    Source = shard(n1, [0, 16#ffffffff]),
    Targets = [shard(n1, [0, 16#7fffffff]), shard(n1, [16#80000000, 16#ffffffff])],
    {Props} = update_shard_props(Props0, Source, Targets, split),
    ?assertNot(is_updated(Props0, Source, Targets)),
    ?assert(is_updated({Props}, Source, Targets)),
    ?assertEqual(
        {[{~"n1", [?R07, ?R8F]}, {~"n2", [?R0F]}]},
        get(~"by_node", Props)
    ),
    ?assertEqual(
        {[{?R07, [~"n1"]}, {?R0F, [~"n2"]}, {?R8F, [~"n1"]}]},
        get(~"by_range", Props)
    ),
    ?assertEqual(
        [[~"add", ?R0F, ~"n1"], [~"split", ?R0F, [?R07, ?R8F], ~"n1"]],
        get(~"changelog", Props)
    ).

update_shard_props_move_test() ->
    Props0 = props(
        [{~"n1", [?R07, ?R8F]}, {~"n2", [?R07, ?R8F]}],
        [{?R07, [~"n1", ~"n2"]}, {?R8F, [~"n1", ~"n2"]}]
    ),
    Source = shard(n1, [0, 16#7fffffff]),
    Targets = [shard(n3, [0, 16#7fffffff])],
    {Props} = update_shard_props(Props0, Source, Targets, move),
    ?assertNot(is_updated(Props0, Source, Targets)),
    ?assert(is_updated({Props}, Source, Targets)),
    ?assertEqual(
        {[{~"n1", [?R8F]}, {~"n2", [?R07, ?R8F]}, {~"n3", [?R07]}]},
        get(~"by_node", Props)
    ),
    ?assertEqual(
        {[{?R07, [~"n2", ~"n3"]}, {?R8F, [~"n1", ~"n2"]}]},
        get(~"by_range", Props)
    ),
    ?assertEqual(
        [[~"add", ?R0F, ~"n1"], [~"add", ?R07, ~"n3"], [~"remove", ?R07, ~"n1"]],
        get(~"changelog", Props)
    ).

update_shard_props_move_last_range_test() ->
    Props0 = props([{~"n1", [?R0F]}, {~"n2", [?R0F]}], [{?R0F, [~"n1", ~"n2"]}]),
    Source = shard(n1, [0, 16#ffffffff]),
    Targets = [shard(n3, [0, 16#ffffffff])],
    {Props} = update_shard_props(Props0, Source, Targets, move),
    ?assertNot(is_updated(Props0, Source, Targets)),
    ?assert(is_updated({Props}, Source, Targets)),
    % n1 by_node entry should be be empty to it should be gone altogether
    ?assertEqual({[{~"n2", [?R0F]}, {~"n3", [?R0F]}]}, get(~"by_node", Props)),
    ?assertEqual({[{?R0F, [~"n2", ~"n3"]}]}, get(~"by_range", Props)).

update_shard_props_move_errors_test() ->
    Props0 = props([{~"n1", [?R0F]}, {~"n2", [?R0F]}], [{?R0F, [~"n1", ~"n2"]}]),
    Source = shard(n1, [0, 16#ffffffff]),
    ?assertThrow(
        {target_node_already_has_range, ~"n2", ?R0F},
        update_shard_props(Props0, Source, [shard(n2, [0, 16#ffffffff])], move)
    ),
    ?assertThrow(
        {source_node_missing_range, ~"n1", ?R07},
        update_shard_props(Props0, shard(n1, [0, 16#7fffffff]), [shard(n3, [0, 16#7fffffff])], move)
    ),
    ?assertThrow(
        {source_node_missing, ~"n9"},
        update_shard_props(Props0, shard(n9, [0, 16#ffffffff]), [shard(n3, [0, 16#ffffffff])], move)
    ).

shard(Node, [B, E]) ->
    #shard{node = Node, range = [B, E]}.

props(ByNode, ByRange) ->
    {[
        {~"shard_suffix", ".123"},
        {~"changelog", [[~"add", ?R0F, ~"n1"]]},
        {~"by_node", {ByNode}},
        {~"by_range", {ByRange}}
    ]}.

get(Key, Props) ->
    couch_util:get_value(Key, Props).

-endif.
