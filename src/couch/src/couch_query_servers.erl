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

-module(couch_query_servers).

-export([try_compile/4]).
-export([start_doc_map/3, map_doc_raw/2, stop_doc_map/1, raw_to_ejson/1]).
-export([reduce/3, reduce/4, rereduce/3, rereduce/4, validate_doc_update/6]).
-export([filter_docs/5]).
-export([filter_view/4]).
-export([finalize/2]).
-export([rewrite/3]).
-export([reduce_limit_threshold/0, reduce_limit_ratio/0]).

-export([with_ddoc_proc/3, proc_prompt/2, ddoc_prompt/4, ddoc_proc_prompt/3, json_doc/1]).

% For 210-os-proc-pool.t
-export([get_os_process/1, get_ddoc_process/3, ret_os_process/1]).

-include_lib("couch/include/couch_db.hrl").

-define(SUMERROR, <<
    "The _sum function requires that map values be numbers, "
    "arrays of numbers, or objects. Objects cannot be mixed with other "
    "data structures. Objects can be arbitrarily nested, provided that the values "
    "for all fields are themselves numbers, arrays of numbers, or objects."
>>).

-define(STATERROR, <<
    "The _stats function requires that map values be numbers "
    "or arrays of numbers, not '~p'"
>>).

try_compile(Proc, FunctionType, FunctionName, FunctionSource) ->
    try
        case FunctionType of
            validate_doc_update ->
                proc_prompt(Proc, [<<"validate_fun">>, FunctionSource]);
            _ ->
                proc_prompt(Proc, [<<"add_fun">>, FunctionSource])
        end,
        ok
    catch
        {compilation_error, E} ->
            Fmt = "Compilation of the ~s function in the '~s' view failed: ~s",
            Msg = io_lib:format(Fmt, [FunctionType, FunctionName, E]),
            throw({compilation_error, Msg});
        {os_process_error, {exit_status, ExitStatus}} ->
            Fmt = "Compilation of the ~s function in the '~s' view failed with exit status: ~p",
            Msg = io_lib:format(Fmt, [FunctionType, FunctionName, ExitStatus]),
            throw({compilation_error, Msg})
    end.

start_doc_map(Lang, Functions, Lib) ->
    Proc = get_os_process(Lang),
    case Lib of
        {[]} -> ok;
        Lib -> true = proc_prompt(Proc, [<<"add_lib">>, Lib])
    end,
    lists:foreach(
        fun(FunctionSource) ->
            true = proc_prompt(Proc, [<<"add_fun">>, FunctionSource])
        end,
        Functions
    ),
    {ok, Proc}.

map_doc_raw(Proc, Doc) ->
    Json = couch_doc:to_json_obj(Doc, []),
    {ok, proc_prompt_raw(Proc, [<<"map_doc">>, Json])}.

stop_doc_map(nil) ->
    ok;
stop_doc_map(Proc) ->
    ok = ret_os_process(Proc).

group_reductions_results([]) ->
    [];
group_reductions_results(List) ->
    {Heads, Tails} = lists:foldl(
        fun([H | T], {HAcc, TAcc}) ->
            {[H | HAcc], [T | TAcc]}
        end,
        {[], []},
        List
    ),
    case Tails of
        % no tails left
        [[] | _] ->
            [Heads];
        _ ->
            [Heads | group_reductions_results(Tails)]
    end.

finalize(<<"_approx_count_distinct", _/binary>>, Reduction) ->
    true = couch_hyper:is_hyper(Reduction),
    {ok, round(couch_hyper:card(Reduction))};
finalize(<<"_stats", _/binary>>, Unpacked) ->
    {ok, pack_stats(Unpacked)};
finalize(<<"_first", _/binary>>, {_K, _Id, V}) ->
    {ok, V};
finalize(<<"_last", _/binary>>, {_K, _Id, V}) ->
    {ok, V};
finalize(_RedSrc, Reduction) ->
    {ok, Reduction}.

rereduce(Lang, RedSrcs, _ReducedValues) ->
    rereduce(Lang, RedSrcs, _ReducedValues, <<>>).

rereduce(_Lang, [], _ReducedValues, _Ctx) ->
    {ok, []};
rereduce(Lang, RedSrcs, ReducedValues, Ctx) ->
    Grouped = group_reductions_results(ReducedValues),
    Results = lists:zipwith(
        fun
            (<<"_", _/binary>> = FunSrc, Values) ->
                {ok, [Result]} = builtin_reduce(
                    rereduce, [FunSrc], [[[], V] || V <- Values], [], Ctx
                ),
                Result;
            (FunSrc, Values) ->
                os_rereduce(Lang, [FunSrc], Values, Ctx)
        end,
        RedSrcs,
        Grouped
    ),
    {ok, Results}.

reduce(Lang, RedSrcs, _KVs) ->
    reduce(Lang, RedSrcs, _KVs, <<>>).

reduce(_Lang, [], _KVs, _Ctx) ->
    {ok, []};
reduce(Lang, RedSrcs, KVs, Ctx) ->
    {OsRedSrcs, BuiltinReds} = lists:partition(
        fun
            (<<"_", _/binary>>) -> false;
            (_OsFun) -> true
        end,
        RedSrcs
    ),
    {ok, OsResults} = os_reduce(Lang, OsRedSrcs, KVs, Ctx),
    {ok, BuiltinResults} = builtin_reduce(reduce, BuiltinReds, KVs, [], Ctx),
    recombine_reduce_results(RedSrcs, OsResults, BuiltinResults, []).

recombine_reduce_results([], [], [], Acc) ->
    {ok, lists:reverse(Acc)};
recombine_reduce_results([<<"_", _/binary>> | RedSrcs], OsResults, [BRes | BuiltinResults], Acc) ->
    recombine_reduce_results(RedSrcs, OsResults, BuiltinResults, [BRes | Acc]);
recombine_reduce_results([_OsFun | RedSrcs], [OsR | OsResults], BuiltinResults, Acc) ->
    recombine_reduce_results(RedSrcs, OsResults, BuiltinResults, [OsR | Acc]).

os_reduce(_Lang, [], _KVs, _Ctx) ->
    {ok, []};
os_reduce(Lang, OsRedSrcs, KVs, Ctx) ->
    Proc = get_os_process(Lang),
    OsResults =
        try proc_prompt(Proc, [<<"reduce">>, OsRedSrcs, KVs, Ctx]) of
            [true, Reductions] -> Reductions
        catch
            throw:{reduce_overflow_error, Msg} ->
                [{[{reduce_overflow_error, Msg}]} || _ <- OsRedSrcs]
        after
            ok = ret_os_process(Proc)
        end,
    {ok, OsResults}.

os_rereduce(Lang, OsRedSrcs, KVs, Ctx) ->
    case get_overflow_error(KVs) of
        undefined ->
            Proc = get_os_process(Lang),
            try proc_prompt(Proc, [<<"rereduce">>, OsRedSrcs, KVs, Ctx]) of
                [true, [Reduction]] -> Reduction
            catch
                throw:{reduce_overflow_error, Msg} ->
                    {[{reduce_overflow_error, Msg}]}
            after
                ok = ret_os_process(Proc)
            end;
        Error ->
            Error
    end.

get_overflow_error([]) ->
    undefined;
get_overflow_error([{[{reduce_overflow_error, _}]} = Error | _]) ->
    Error;
get_overflow_error([_ | Rest]) ->
    get_overflow_error(Rest).

builtin_reduce(_Re, [], _KVs, Acc, _Ctx) ->
    {ok, lists:reverse(Acc)};
builtin_reduce(Re, [<<"_sum", _/binary>> | BuiltinReds], KVs, Acc, Ctx) ->
    Sum = builtin_sum_rows(KVs, 0),
    Red = check_sum_overflow(?term_size(KVs), ?term_size(Sum), Sum, Ctx),
    builtin_reduce(Re, BuiltinReds, KVs, [Red | Acc], Ctx);
builtin_reduce(reduce, [<<"_count", _/binary>> | BuiltinReds], KVs, Acc, Ctx) ->
    Count = length(KVs),
    builtin_reduce(reduce, BuiltinReds, KVs, [Count | Acc], Ctx);
builtin_reduce(rereduce, [<<"_count", _/binary>> | BuiltinReds], KVs, Acc, Ctx) ->
    Count = builtin_sum_rows(KVs, 0),
    builtin_reduce(rereduce, BuiltinReds, KVs, [Count | Acc], Ctx);
builtin_reduce(Re, [<<"_stats", _/binary>> | BuiltinReds], KVs, Acc, Ctx) ->
    Stats = builtin_stats(Re, KVs),
    builtin_reduce(Re, BuiltinReds, KVs, [Stats | Acc], Ctx);
builtin_reduce(Re, [<<"_approx_count_distinct", _/binary>> | BuiltinReds], KVs, Acc, Ctx) ->
    Distinct = approx_count_distinct(Re, KVs),
    builtin_reduce(Re, BuiltinReds, KVs, [Distinct | Acc], Ctx);
builtin_reduce(Re, [<<"_top_", N/binary>> | BuiltinReds], KVs, Acc, Ctx) ->
    Top = builtin_rank_n(Re, fun rank_fun_top/2, binary_to_integer(N), KVs),
    builtin_reduce(Re, BuiltinReds, KVs, [Top | Acc], Ctx);
builtin_reduce(Re, [<<"_bottom_", N/binary>> | BuiltinReds], KVs, Acc, Ctx) ->
    Bottom = builtin_rank_n(Re, fun rank_fun_bottom/2, binary_to_integer(N), KVs),
    builtin_reduce(Re, BuiltinReds, KVs, [Bottom | Acc], Ctx);
builtin_reduce(Re, [<<"_first", _/binary>> | BuiltinReds], KVs, Acc, Ctx) ->
    First = builtin_first_last(Re, fun builtin_cmp_first/2, KVs),
    builtin_reduce(Re, BuiltinReds, KVs, [First | Acc], Ctx);
builtin_reduce(Re, [<<"_last", _/binary>> | BuiltinReds], KVs, Acc, Ctx) ->
    Last = builtin_first_last(Re, fun builtin_cmp_last/2, KVs),
    builtin_reduce(Re, BuiltinReds, KVs, [Last | Acc], Ctx).

builtin_sum_rows([], Acc) ->
    Acc;
builtin_sum_rows([[_Key, Value] | RestKVs], Acc) ->
    try sum_values(Value, Acc) of
        NewAcc ->
            builtin_sum_rows(RestKVs, NewAcc)
    catch
        throw:{builtin_reduce_error, Obj} ->
            Obj;
        throw:{invalid_value, Reason, Cause} ->
            {[
                {<<"error">>, <<"builtin_reduce_error">>},
                {<<"reason">>, Reason},
                {<<"caused_by">>, Cause}
            ]}
    end.

sum_values(Value, Acc) when is_number(Value), is_number(Acc) ->
    Acc + Value;
sum_values(Value, Acc) when is_list(Value), is_list(Acc) ->
    sum_arrays(Acc, Value);
sum_values(Value, Acc) when is_number(Value), is_list(Acc) ->
    sum_arrays(Acc, [Value]);
sum_values(Value, Acc) when is_list(Value), is_number(Acc) ->
    sum_arrays([Acc], Value);
sum_values({Props}, Acc) ->
    case lists:keyfind(<<"error">>, 1, Props) of
        {<<"error">>, <<"builtin_reduce_error">>} ->
            throw({builtin_reduce_error, {Props}});
        false ->
            ok
    end,
    case Acc of
        0 ->
            {Props};
        {AccProps} ->
            {sum_objects(lists:sort(Props), lists:sort(AccProps))}
    end;
sum_values(Else, _Acc) ->
    throw_sum_error(Else).

sum_objects([{K1, V1} | Rest1], [{K1, V2} | Rest2]) ->
    [{K1, sum_values(V1, V2)} | sum_objects(Rest1, Rest2)];
sum_objects([{K1, V1} | Rest1], [{K2, V2} | Rest2]) when K1 < K2 ->
    [{K1, V1} | sum_objects(Rest1, [{K2, V2} | Rest2])];
sum_objects([{K1, V1} | Rest1], [{K2, V2} | Rest2]) when K1 > K2 ->
    [{K2, V2} | sum_objects([{K1, V1} | Rest1], Rest2)];
sum_objects([], Rest) ->
    Rest;
sum_objects(Rest, []) ->
    Rest.

sum_arrays([], []) ->
    [];
sum_arrays([_ | _] = Xs, []) ->
    Xs;
sum_arrays([], [_ | _] = Ys) ->
    Ys;
sum_arrays([X | Xs], [Y | Ys]) when is_number(X), is_number(Y) ->
    [X + Y | sum_arrays(Xs, Ys)];
sum_arrays(Else, _) ->
    throw_sum_error(Else).

check_sum_overflow(InSize, OutSize, Sum, Ctx) ->
    Overflowed = OutSize > reduce_limit_threshold() andalso OutSize * reduce_limit_ratio() > InSize,
    case config:get("query_server_config", "reduce_limit", "true") of
        "true" when Overflowed ->
            Msg = log_sum_overflow(InSize, OutSize, Ctx),
            {[
                {<<"error">>, <<"builtin_reduce_error">>},
                {<<"reason">>, Msg}
            ]};
        "log" when Overflowed ->
            log_sum_overflow(InSize, OutSize, Ctx),
            Sum;
        _ ->
            Sum
    end.

log_sum_overflow(InSize, OutSize, Ctx) ->
    Fmt =
        "Reduce output must shrink more rapidly: "
        "input size: ~b "
        "output size: ~b "
        "context: ~s",
    Msg = iolist_to_binary(io_lib:format(Fmt, [InSize, OutSize, Ctx])),
    couch_log:error(Msg, []),
    Msg.

reduce_limit_threshold() ->
    config:get_integer("query_server_config", "reduce_limit_threshold", 5000).

reduce_limit_ratio() ->
    config:get_float("query_server_config", "reduce_limit_ratio", 2.0).

builtin_stats(_, []) ->
    {0, 0, 0, 0, 0};
builtin_stats(_, [[_, First] | Rest]) ->
    lists:foldl(
        fun([_Key, Value], Acc) ->
            stat_values(Value, Acc)
        end,
        build_initial_accumulator(First),
        Rest
    ).

stat_values(Value, Acc) when is_list(Value), is_list(Acc) ->
    lists:zipwith(fun stat_values/2, Value, Acc);
stat_values({PreRed}, Acc) when is_list(PreRed) ->
    stat_values(unpack_stats({PreRed}), Acc);
stat_values(Value, Acc) when is_number(Value) ->
    stat_values({Value, 1, Value, Value, Value * Value}, Acc);
stat_values(Value, Acc) when is_number(Acc) ->
    stat_values(Value, {Acc, 1, Acc, Acc, Acc * Acc});
stat_values(Value, Acc) when is_tuple(Value), is_tuple(Acc) ->
    {Sum0, Cnt0, Min0, Max0, Sqr0} = Value,
    {Sum1, Cnt1, Min1, Max1, Sqr1} = Acc,
    {
        Sum0 + Sum1,
        Cnt0 + Cnt1,
        min(Min0, Min1),
        max(Max0, Max1),
        Sqr0 + Sqr1
    };
stat_values(Else, _Acc) ->
    throw_stat_error(Else).

build_initial_accumulator(L) when is_list(L) ->
    [build_initial_accumulator(X) || X <- L];
build_initial_accumulator(X) when is_number(X) ->
    {X, 1, X, X, X * X};
build_initial_accumulator({_, _, _, _, _} = AlreadyUnpacked) ->
    AlreadyUnpacked;
build_initial_accumulator({Props}) ->
    unpack_stats({Props});
build_initial_accumulator(Else) ->
    Msg = io_lib:format("non-numeric _stats input: ~w", [Else]),
    throw({invalid_value, iolist_to_binary(Msg)}).

unpack_stats({PreRed}) when is_list(PreRed) ->
    {
        get_number(<<"sum">>, PreRed),
        get_number(<<"count">>, PreRed),
        get_number(<<"min">>, PreRed),
        get_number(<<"max">>, PreRed),
        get_number(<<"sumsqr">>, PreRed)
    }.

pack_stats({Sum, Cnt, Min, Max, Sqr}) ->
    {[
        {<<"sum">>, Sum},
        {<<"count">>, Cnt},
        {<<"min">>, Min},
        {<<"max">>, Max},
        {<<"sumsqr">>, Sqr}
    ]};
pack_stats({Packed}) ->
    % Legacy code path before we had the finalize operation
    {Packed};
pack_stats(Stats) when is_list(Stats) ->
    lists:map(fun pack_stats/1, Stats).

get_number(Key, Props) ->
    case couch_util:get_value(Key, Props) of
        X when is_number(X) ->
            X;
        undefined when is_binary(Key) ->
            get_number(binary_to_atom(Key, latin1), Props);
        undefined ->
            Msg = io_lib:format(
                "user _stats input missing required field ~s (~p)",
                [Key, Props]
            ),
            throw({invalid_value, iolist_to_binary(Msg)});
        Else ->
            Msg = io_lib:format(
                "non-numeric _stats input received for ~s: ~w",
                [Key, Else]
            ),
            throw({invalid_value, iolist_to_binary(Msg)})
    end.

% TODO allow customization of precision in the ddoc.
approx_count_distinct(reduce, KVs) ->
    lists:foldl(
        fun([[Key, _Id], _Value], Filter) ->
            couch_hyper:insert(?term_to_bin(Key), Filter)
        end,
        couch_hyper:new(11),
        KVs
    );
approx_count_distinct(rereduce, Reds) ->
    couch_hyper:union([Filter || [_, Filter] <- Reds]).

builtin_rank_n(reduce, RankFun, N, KVs) when is_integer(N), N > 0 ->
    Fun = fun([[_Key, _Id], Value], Acc) -> lists:umerge(RankFun, Acc, [Value]) end,
    lists:sublist(lists:foldl(Fun, [], KVs), N);
builtin_rank_n(rereduce, _Rank, N, []) when is_integer(N), N > 0 ->
    [];
builtin_rank_n(rereduce, RankFun, N, [[_, KVs0] | Rest]) when is_integer(N), N > 0 ->
    Fun = fun([_, KVs], Acc) -> lists:umerge(RankFun, Acc, KVs) end,
    lists:sublist(lists:foldl(Fun, KVs0, Rest), N).

rank_fun_top(A, B) ->
    couch_ejson_compare:less(A, B) >= 0.

rank_fun_bottom(A, B) ->
    couch_ejson_compare:less(A, B) =< 0.

builtin_first_last(reduce, _CmpFun, []) ->
    [];
builtin_first_last(reduce, CmpFun, [[[Key0, Id0], Value0] | Rest]) ->
    lists:foldl(
        fun([[K, Id], V], {AccK, AccId, _AccV} = Acc) ->
            case CmpFun({K, Id}, {AccK, AccId}) of
                true -> {K, Id, V};
                false -> Acc
            end
        end,
        {Key0, Id0, Value0},
        Rest
    );
builtin_first_last(rereduce, _CmpFun, []) ->
    [];
builtin_first_last(rereduce, CmpFun, [[_, {K0, Id0, V0}] | Rest]) ->
    lists:foldl(
        fun([_, {K, Id, V}], {AccK, AccId, _AccV} = Acc) ->
            case CmpFun({K, Id}, {AccK, AccId}) of
                true -> {K, Id, V};
                false -> Acc
            end
        end,
        {K0, Id0, V0},
        Rest
    ).

builtin_cmp_first(A, B) ->
    couch_ejson_compare:less_json_ids(A, B).

builtin_cmp_last(A, B) ->
    not couch_ejson_compare:less_json_ids(A, B).

% use the function stored in ddoc.validate_doc_update to test an update.
-spec validate_doc_update(Db, DDoc, EditDoc, DiskDoc, Ctx, SecObj) -> ok when
    Db :: term(),
    DDoc :: ddoc(),
    EditDoc :: doc(),
    DiskDoc :: doc() | nil,
    Ctx :: user_ctx(),
    SecObj :: sec_obj().

validate_doc_update(Db, DDoc, EditDoc, DiskDoc, Ctx, SecObj) ->
    JsonEditDoc = couch_doc:to_json_obj(EditDoc, [revs]),
    JsonDiskDoc = json_doc(DiskDoc),
    Args = [JsonEditDoc, JsonDiskDoc, Ctx, SecObj],

    Resp =
        case ddoc_prompt(Db, DDoc, [<<"validate_doc_update">>], Args) of
            Code when Code =:= 1; Code =:= ok; Code =:= true ->
                ok;
            Other ->
                couch_stats:increment_counter([couchdb, query_server, vdu_rejects], 1),
                Other
        end,
    case Resp of
        ok ->
            ok;
        {[{<<"forbidden">>, Message}]} ->
            throw({forbidden, Message});
        {[{<<"unauthorized">>, Message}]} ->
            throw({unauthorized, Message});
        {[{_, Message}]} ->
            throw({unknown_error, Message});
        Message when is_binary(Message) ->
            throw({unknown_error, Message})
    end.

rewrite(Req, Db, DDoc) ->
    Fields = [
        F
     || F <- chttpd_external:json_req_obj_fields(),
        F =/= <<"info">>,
        F =/= <<"form">>,
        F =/= <<"uuid">>,
        F =/= <<"id">>
    ],
    JsonReq = chttpd_external:json_req_obj(Req, Db, null, Fields),
    case ddoc_prompt(Db, DDoc, [<<"rewrites">>], [JsonReq]) of
        {[{<<"forbidden">>, Message}]} ->
            throw({forbidden, Message});
        {[{<<"unauthorized">>, Message}]} ->
            throw({unauthorized, Message});
        [<<"no_dispatch_rule">>] ->
            undefined;
        [<<"ok">>, {V} = Rewrite] when is_list(V) ->
            ok = validate_rewrite_response(Rewrite),
            Rewrite;
        [<<"ok">>, _] ->
            throw_rewrite_error(<<"bad rewrite">>);
        V ->
            couch_log:error("bad rewrite return ~p", [V]),
            throw({unknown_error, V})
    end.

validate_rewrite_response({Fields}) when is_list(Fields) ->
    validate_rewrite_response_fields(Fields).

validate_rewrite_response_fields([{Key, Value} | Rest]) ->
    validate_rewrite_response_field(Key, Value),
    validate_rewrite_response_fields(Rest);
validate_rewrite_response_fields([]) ->
    ok.

validate_rewrite_response_field(<<"method">>, Method) when is_binary(Method) ->
    ok;
validate_rewrite_response_field(<<"method">>, _) ->
    throw_rewrite_error(<<"bad method">>);
validate_rewrite_response_field(<<"path">>, Path) when is_binary(Path) ->
    ok;
validate_rewrite_response_field(<<"path">>, _) ->
    throw_rewrite_error(<<"bad path">>);
validate_rewrite_response_field(<<"body">>, Body) when is_binary(Body) ->
    ok;
validate_rewrite_response_field(<<"body">>, _) ->
    throw_rewrite_error(<<"bad body">>);
validate_rewrite_response_field(<<"headers">>, {Props} = Headers) when is_list(Props) ->
    validate_object_fields(Headers);
validate_rewrite_response_field(<<"headers">>, _) ->
    throw_rewrite_error(<<"bad headers">>);
validate_rewrite_response_field(<<"query">>, {Props} = Query) when is_list(Props) ->
    validate_object_fields(Query);
validate_rewrite_response_field(<<"query">>, _) ->
    throw_rewrite_error(<<"bad query">>);
validate_rewrite_response_field(<<"code">>, Code) when
    is_integer(Code) andalso Code >= 200 andalso Code < 600
->
    ok;
validate_rewrite_response_field(<<"code">>, _) ->
    throw_rewrite_error(<<"bad code">>);
validate_rewrite_response_field(K, V) ->
    couch_log:debug("unknown rewrite field ~p=~p", [K, V]),
    ok.

validate_object_fields({Props}) when is_list(Props) ->
    lists:foreach(
        fun
            ({Key, Value}) when is_binary(Key) andalso is_binary(Value) ->
                ok;
            ({Key, Value}) ->
                Reason = io_lib:format(
                    "object key/value must be strings ~p=~p", [Key, Value]
                ),
                throw_rewrite_error(Reason);
            (Value) ->
                throw_rewrite_error(io_lib:format("bad value ~p", [Value]))
        end,
        Props
    ).

throw_rewrite_error(Reason) when is_list(Reason) ->
    throw_rewrite_error(iolist_to_binary(Reason));
throw_rewrite_error(Reason) when is_binary(Reason) ->
    throw({rewrite_error, Reason}).

json_doc_options() ->
    json_doc_options([]).

json_doc_options(Options) ->
    Limit = config:get_integer("query_server_config", "revs_limit", 20),
    [{revs, Limit} | Options].

json_doc(Doc) ->
    json_doc(Doc, json_doc_options()).

json_doc(nil, _) ->
    null;
json_doc(Doc, Options) ->
    couch_doc:to_json_obj(Doc, Options).

filter_view(Db, DDoc, VName, Docs) ->
    Options = json_doc_options(),
    JsonDocs = [json_doc(Doc, Options) || Doc <- Docs],
    [true, Passes] = ddoc_prompt(Db, DDoc, [<<"views">>, VName, <<"map">>], [JsonDocs]),
    {ok, Passes}.

filter_docs(Req, Db, DDoc, FName, Docs) ->
    JsonReq =
        case Req of
            {json_req, JsonObj} ->
                JsonObj;
            #httpd{} = HttpReq ->
                chttpd_external:json_req_obj(HttpReq, Db)
        end,
    Options = json_doc_options(),
    JsonDocs = [json_doc(Doc, Options) || Doc <- Docs],
    try
        {ok, filter_docs_int(Db, DDoc, FName, JsonReq, JsonDocs)}
    catch
        throw:{os_process_error, {exit_status, 1}} ->
            %% batch used too much memory, retry sequentially.
            Fun = fun(JsonDoc) ->
                filter_docs_int(Db, DDoc, FName, JsonReq, [JsonDoc])
            end,
            {ok, lists:flatmap(Fun, JsonDocs)}
    end.

filter_docs_int(Db, DDoc, FName, JsonReq, JsonDocs) ->
    [true, Passes] = ddoc_prompt(
        Db,
        DDoc,
        [<<"filters">>, FName],
        [JsonDocs, JsonReq]
    ),
    Passes.

ddoc_proc_prompt({Proc, DDocId}, FunPath, Args) ->
    proc_prompt(Proc, [<<"ddoc">>, DDocId, FunPath, Args]).

ddoc_prompt(Db, DDoc, FunPath, Args) ->
    with_ddoc_proc(Db, DDoc, fun({Proc, DDocId}) ->
        proc_prompt(Proc, [<<"ddoc">>, DDocId, FunPath, Args])
    end).

with_ddoc_proc(Db, #doc{id = DDocId, revs = {Start, [DiskRev | _]}} = DDoc, Fun) ->
    Rev = couch_doc:rev_to_str({Start, DiskRev}),
    DbKey = db_key(Db),
    DDocKey = {DDocId, Rev},
    Proc = get_ddoc_process(DDoc, DbKey, DDocKey),
    try Fun({Proc, DDocId}) of
        Resp ->
            ok = ret_os_process(Proc),
            Resp
    catch
        Tag:Err:Stack ->
            safe_proc_stop(Proc),
            erlang:raise(Tag, Err, Stack)
    end.

db_key(DbName) when is_binary(DbName) ->
    Name = mem3:dbname(DbName),
    case config:get("query_server_config", "db_tag", "name") of
        "prefix" ->
            case binary:split(Name, <<"/">>) of
                [Prefix, _] when byte_size(Prefix) > 0 -> Prefix;
                _ -> Name
            end;
        "none" ->
            undefined;
        _ ->
            Name
    end;
db_key(Db) ->
    db_key(couch_db:name(Db)).

proc_prompt(Proc, Args) ->
    case proc_prompt_raw(Proc, Args) of
        {json, Json} ->
            raw_to_ejson({json, Json});
        EJson ->
            EJson
    end.

proc_prompt_raw(#proc{prompt_fun = {Mod, Func}} = Proc, Args) ->
    apply(Mod, Func, [Proc#proc.pid, Args]).

raw_to_ejson({json, Json}) ->
    try
        ?JSON_DECODE(Json)
    catch
        throw:{invalid_json, {_, invalid_string}} ->
            Forced =
                try
                    force_utf8(Json)
                catch
                    _:_ ->
                        Json
                end,
            ?JSON_DECODE(Forced)
    end;
raw_to_ejson(EJson) ->
    EJson.

force_utf8(Bin) ->
    case binary:match(Bin, <<"\\u">>) of
        {Start, 2} ->
            <<Prefix:Start/binary, Rest1/binary>> = Bin,
            {Insert, Rest3} =
                case check_uescape(Rest1) of
                    {ok, Skip} ->
                        <<Skipped:Skip/binary, Rest2/binary>> = Rest1,
                        {Skipped, Rest2};
                    {error, Skip} ->
                        <<_:Skip/binary, Rest2/binary>> = Rest1,
                        {<<16#EF, 16#BF, 16#BD>>, Rest2}
                end,
            RestForced = force_utf8(Rest3),
            <<Prefix/binary, Insert/binary, RestForced/binary>>;
        nomatch ->
            Bin
    end.

check_uescape(Data) ->
    case extract_uescape(Data) of
        {Hi, Rest} when Hi >= 16#D800, Hi < 16#DC00 ->
            case extract_uescape(Rest) of
                {Lo, _} when Lo >= 16#DC00, Lo =< 16#DFFF ->
                    % A low surrogate pair
                    UTF16 = <<
                        Hi:16/big-unsigned-integer,
                        Lo:16/big-unsigned-integer
                    >>,
                    try
                        [_] = xmerl_ucs:from_utf16be(UTF16),
                        {ok, 12}
                    catch
                        _:_ ->
                            {error, 6}
                    end;
                {_, _} ->
                    % Found a uescape that's not a low half
                    {error, 6};
                false ->
                    % No hex escape found
                    {error, 6}
            end;
        {Hi, _} when Hi >= 16#DC00, Hi =< 16#DFFF ->
            % Found a low surrogate half without a high half
            {error, 6};
        {_, _} ->
            % Found a uescape we don't care about
            {ok, 6};
        false ->
            % Incomplete uescape which we don't care about
            {ok, 2}
    end.

extract_uescape(<<"\\u", Code:4/binary, Rest/binary>>) ->
    {binary_to_integer(Code, 16), Rest};
extract_uescape(_) ->
    false.

proc_stop(Proc) ->
    {Mod, Func} = Proc#proc.stop_fun,
    apply(Mod, Func, [Proc#proc.pid]).

proc_set_timeout(Proc, Timeout) ->
    {Mod, Func} = Proc#proc.set_timeout_fun,
    apply(Mod, Func, [Proc#proc.pid, Timeout]).

get_ddoc_process(#doc{} = DDoc, DbKey, DDocKey) ->
    % remove this case statement
    case couch_proc_manager:get_proc(DDoc, DbKey, DDocKey) of
        {ok, Proc, {QueryConfig}} ->
            % process knows the ddoc
            try proc_prompt(Proc, [~"reset", {QueryConfig}]) of
                true ->
                    proc_set_timeout(Proc, couch_util:get_value(~"timeout", QueryConfig)),
                    Proc;
                _ ->
                    safe_proc_stop(Proc),
                    get_ddoc_process(DDoc, DbKey, DDocKey)
            catch
                _:_ ->
                    safe_proc_stop(Proc),
                    get_ddoc_process(DDoc, DbKey, DDocKey)
            end;
        Error ->
            throw(Error)
    end.

get_os_process(Lang) ->
    case couch_proc_manager:get_proc(Lang) of
        {ok, Proc, {QueryConfig}} ->
            try proc_prompt(Proc, [~"reset", {QueryConfig}]) of
                true ->
                    proc_set_timeout(Proc, couch_util:get_value(~"timeout", QueryConfig)),
                    Proc;
                _ ->
                    safe_proc_stop(Proc),
                    get_os_process(Lang)
            catch
                _:_ ->
                    safe_proc_stop(Proc),
                    get_os_process(Lang)
            end;
        Error ->
            throw(Error)
    end.

ret_os_process(Proc) ->
    true = couch_proc_manager:ret_proc(Proc),
    couch_util:safe_unlink(Proc#proc.pid),
    ok.

throw_sum_error(Else) ->
    throw({invalid_value, ?SUMERROR, Else}).

throw_stat_error(Else) ->
    throw({invalid_value, iolist_to_binary(io_lib:format(?STATERROR, [Else]))}).

safe_proc_stop(Proc) ->
    try
        proc_stop(Proc)
    catch
        throw:Term -> Term;
        exit:Reason -> {'EXIT', Reason};
        error:Reason:Stacktrace -> {'EXIT', {Reason, Stacktrace}}
    end.

-ifdef(TEST).

-include_lib("couch/include/couch_eunit.hrl").

builtin_sum_rows_negative_test() ->
    A = [{[{<<"a">>, 1}]}, {[{<<"a">>, 2}]}, {[{<<"a">>, 3}]}],
    E = {[{<<"error">>, <<"builtin_reduce_error">>}]},
    ?assertEqual(E, builtin_sum_rows([["K", E]], [])),
    % The below case is where the value is invalid, but no error because
    % it's only one document.
    ?assertEqual(A, builtin_sum_rows([["K", A]], [])),
    {Result} = builtin_sum_rows([["K", A]], [1, 2, 3]),
    ?assertEqual(
        {<<"error">>, <<"builtin_reduce_error">>},
        lists:keyfind(<<"error">>, 1, Result)
    ).

sum_values_test() ->
    ?assertEqual(3, sum_values(1, 2)),
    ?assertEqual([2, 4, 6], sum_values(1, [1, 4, 6])),
    ?assertEqual([3, 5, 7], sum_values([3, 2, 4], [0, 3, 3])),
    X =
        {[
            {<<"a">>, 1},
            {<<"b">>, [1, 2]},
            {<<"c">>, {[{<<"d">>, 3}]}},
            {<<"g">>, 1}
        ]},
    Y =
        {[
            {<<"a">>, 2},
            {<<"b">>, 3},
            {<<"c">>, {[{<<"e">>, 5}]}},
            {<<"f">>, 1},
            {<<"g">>, 1}
        ]},
    Z =
        {[
            {<<"a">>, 3},
            {<<"b">>, [4, 2]},
            {<<"c">>, {[{<<"d">>, 3}, {<<"e">>, 5}]}},
            {<<"f">>, 1},
            {<<"g">>, 2}
        ]},
    ?assertEqual(Z, sum_values(X, Y)),
    ?assertEqual(Z, sum_values(Y, X)).

sum_values_negative_test() ->
    % invalid value
    A = [{[{<<"a">>, 1}]}, {[{<<"a">>, 2}]}, {[{<<"a">>, 3}]}],
    B = ["error 1", "error 2"],
    C = [<<"error 3">>, <<"error 4">>],
    KV =
        {[
            {<<"error">>, <<"builtin_reduce_error">>},
            {<<"reason">>, ?SUMERROR},
            {<<"caused_by">>, <<"some cause">>}
        ]},
    ?assertThrow({invalid_value, _, _}, sum_values(A, [1, 2, 3])),
    ?assertThrow({invalid_value, _, _}, sum_values(A, 0)),
    ?assertThrow({invalid_value, _, _}, sum_values(B, [1, 2])),
    ?assertThrow({invalid_value, _, _}, sum_values(C, [0])),
    ?assertThrow({builtin_reduce_error, KV}, sum_values(KV, [0])).

stat_values_test() ->
    ?assertEqual({1, 2, 0, 1, 1}, stat_values(1, 0)),
    ?assertEqual({11, 2, 1, 10, 101}, stat_values(1, 10)),
    ?assertEqual(
        [
            {9, 2, 2, 7, 53},
            {14, 2, 3, 11, 130},
            {18, 2, 5, 13, 194}
        ],
        stat_values([2, 3, 5], [7, 11, 13])
    ).

reduce_stats_test() ->
    ?assertEqual(
        [
            {[{<<"sum">>, 2}, {<<"count">>, 1}, {<<"min">>, 2}, {<<"max">>, 2}, {<<"sumsqr">>, 4}]}
        ],
        test_reduce(<<"_stats">>, [[[null, key], 2]])
    ),

    ?assertEqual(
        [
            [
                {[
                    {<<"sum">>, 1},
                    {<<"count">>, 1},
                    {<<"min">>, 1},
                    {<<"max">>, 1},
                    {<<"sumsqr">>, 1}
                ]},
                {[
                    {<<"sum">>, 2},
                    {<<"count">>, 1},
                    {<<"min">>, 2},
                    {<<"max">>, 2},
                    {<<"sumsqr">>, 4}
                ]}
            ]
        ],
        test_reduce(<<"_stats">>, [[[null, key], [1, 2]]])
    ),

    ?assertEqual(
        {[{<<"sum">>, 2}, {<<"count">>, 1}, {<<"min">>, 2}, {<<"max">>, 2}, {<<"sumsqr">>, 4}]},
        element(2, finalize(<<"_stats">>, {2, 1, 2, 2, 4}))
    ),

    ?assertEqual(
        [
            {[{<<"sum">>, 1}, {<<"count">>, 1}, {<<"min">>, 1}, {<<"max">>, 1}, {<<"sumsqr">>, 1}]},
            {[{<<"sum">>, 2}, {<<"count">>, 1}, {<<"min">>, 2}, {<<"max">>, 2}, {<<"sumsqr">>, 4}]}
        ],
        element(
            2,
            finalize(<<"_stats">>, [
                {1, 1, 1, 1, 1},
                {2, 1, 2, 2, 4}
            ])
        )
    ),

    ?assertEqual(
        [
            {[{<<"sum">>, 1}, {<<"count">>, 1}, {<<"min">>, 1}, {<<"max">>, 1}, {<<"sumsqr">>, 1}]},
            {[{<<"sum">>, 2}, {<<"count">>, 1}, {<<"min">>, 2}, {<<"max">>, 2}, {<<"sumsqr">>, 4}]}
        ],
        element(
            2,
            finalize(<<"_stats">>, [
                {1, 1, 1, 1, 1},
                {[
                    {<<"sum">>, 2},
                    {<<"count">>, 1},
                    {<<"min">>, 2},
                    {<<"max">>, 2},
                    {<<"sumsqr">>, 4}
                ]}
            ])
        )
    ),

    ?assertEqual(
        [
            {[{<<"sum">>, 1}, {<<"count">>, 1}, {<<"min">>, 1}, {<<"max">>, 1}, {<<"sumsqr">>, 1}]},
            {[{<<"sum">>, 2}, {<<"count">>, 1}, {<<"min">>, 2}, {<<"max">>, 2}, {<<"sumsqr">>, 4}]}
        ],
        element(
            2,
            finalize(<<"_stats">>, [
                {[
                    {<<"sum">>, 1},
                    {<<"count">>, 1},
                    {<<"min">>, 1},
                    {<<"max">>, 1},
                    {<<"sumsqr">>, 1}
                ]},
                {2, 1, 2, 2, 4}
            ])
        )
    ),
    ok.

test_reduce(Reducer, KVs) ->
    ?assertMatch({ok, _}, reduce(<<"javascript">>, [Reducer], KVs)),
    {ok, Reduced} = reduce(<<"javascript">>, [Reducer], KVs),
    {ok, Finalized} = finalize(Reducer, Reduced),
    Finalized.

force_utf8_test() ->
    % "\uDCA5\uD83D"
    Ok = [
        <<"foo">>,
        <<"\\u00A0">>,
        <<"\\u0032">>,
        <<"\\uD83D\\uDCA5">>,
        <<"foo\\uD83D\\uDCA5bar">>,
        % Truncated but we doesn't break replacements
        <<"\\u0FA">>
    ],
    lists:foreach(
        fun(Case) ->
            ?assertEqual(Case, force_utf8(Case))
        end,
        Ok
    ),

    NotOk = [
        <<"\\uDCA5">>,
        <<"\\uD83D">>,
        <<"fo\\uDCA5bar">>,
        <<"foo\\uD83Dbar">>,
        <<"\\uDCA5\\uD83D">>,
        <<"\\uD83Df\\uDCA5">>,
        <<"\\uDCA5\\u00A0">>,
        <<"\\uD83D\\u00A0">>
    ],
    ToJSON = fun(Bin) -> <<34, Bin/binary, 34>> end,
    lists:foreach(
        fun(Case) ->
            try
                ?assertNotEqual(Case, force_utf8(Case)),
                ?assertThrow(_, ?JSON_DECODE(ToJSON(Case))),
                ?assertMatch(<<_/binary>>, ?JSON_DECODE(ToJSON(force_utf8(Case))))
            catch
                T:R ->
                    io:format(standard_error, "~p~n~p~n", [T, R])
            end
        end,
        NotOk
    ).

db_key_test_() ->
    {
        foreach,
        fun setup/0,
        fun teardown/1,
        [
            ?TDEF_FE(t_db_key_default),
            ?TDEF_FE(t_db_key_prefix),
            ?TDEF_FE(t_db_key_none)
        ]
    }.

setup() ->
    meck:new(config, [passthrough]),
    meck:expect(config, get, fun(_, _, Default) -> Default end),
    ok.

teardown(_) ->
    meck:unload().

t_db_key_default(_) ->
    ?assertEqual(<<"foo">>, db_key(<<"foo">>)),
    ?assertEqual(<<"foo/bar">>, db_key(<<"foo/bar">>)),
    ?assertEqual(<<"foo/bar">>, db_key(<<"shards/00000000-3fffffff/foo/bar.1415960794">>)).

t_db_key_prefix(_) ->
    meck:expect(config, get, fun(_, "db_tag", _) -> "prefix" end),
    ?assertEqual(<<"foo">>, db_key(<<"foo">>)),
    ?assertEqual(<<"foo">>, db_key(<<"foo/bar">>)),
    ?assertEqual(<<"foo">>, db_key(<<"shards/00000000-3fffffff/foo/bar.1415960794">>)),
    ?assertEqual(<<"/foo">>, db_key(<<"/foo">>)).

t_db_key_none(_) ->
    meck:expect(config, get, fun(_, "db_tag", _) -> "none" end),
    ?assertEqual(undefined, db_key(<<"foo">>)),
    ?assertEqual(undefined, db_key(<<"foo/bar">>)),
    ?assertEqual(undefined, db_key(<<"shards/00000000-3fffffff/foo/bar.1415960794">>)).

-endif.
