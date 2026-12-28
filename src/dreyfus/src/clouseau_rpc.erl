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

%% -*- erlang-indent-level: 4;indent-tabs-mode: nil -*-

-module(clouseau_rpc).

-include("dreyfus.hrl").

-export([open_index/3]).
-export([await/2, commit/2, get_update_seq/1, info/1, search/2]).
-export([group1/7, group2/2]).
-export([delete/2, update/3, cleanup/1, cleanup/2, rename/1]).
-export([analyze/2, version/0, disk_size/1]).
-export([set_purge_seq/2, get_purge_seq/1, get_root_dir/0]).
-export([can_snapshot/0, create_snapshot/2]).
-export([connected/0]).
-export([check_service/1, check_service/2, check_services/0, check_services/1]).

%% string represented as binary
-type string_as_binary(_Value) :: nonempty_binary().

-type shard() :: string_as_binary(_).
-type path() :: string_as_binary(_).

-type error() :: any().
-type throw(_Reason) :: no_return().

-type analyzer_name() :: string_as_binary(_).

-type field_name() :: string_as_binary(_).

-type seq() :: non_neg_integer().
-type commit_seq() :: seq().
-type purge_seq() :: seq().
-type committed_seq() :: seq().
-type pending_seq() :: seq().
-type update_seq() :: seq().

-type analyzer_fields() :: [{field_name(), analyzer_name() | [analyzer_name()]}].

-type indexer_pid() :: pid().

%% Example of the message
%%   {[
%%       {<<"name">>,<<"perfield">>},
%%       {<<"default">>,<<"keyword">>},
%%       {<<"fields">>,{[
%%           {<<"$default">>,<<"standard">>}
%%       ]}}
%%   ]}
-type analyzer() ::
    analyzer_name()
    | [
        {string_as_binary(name), analyzer_name()}
        | {string_as_binary(default), analyzer()}
        | {string_as_binary(fields), {analyzer_fields()}}
        | {string_as_binary(stopwords), [field_name()]}
    ].

-define(SEARCH_SERVICE_TIMEOUT, 2000).

-spec open_index(Peer :: pid(), Path :: shard(), Analyzer :: analyzer()) ->
    {ok, indexer_pid()} | error().
open_index(Peer, Path, Analyzer) ->
    rpc({main, clouseau()}, {open, Peer, Path, Analyzer}).

-spec disk_size(Path :: shard()) ->
    {ok, {disk_size, non_neg_integer()}} | error().

disk_size(Path) ->
    rpc({main, clouseau()}, {disk_size, Path}).

-spec get_root_dir() ->
    {ok, path()} | error().

get_root_dir() ->
    call({main, clouseau()}, {get_root_dir}).

%% Clouseau 2.x can't handle get_root_dir and create_snapshot calls from Erlang
-spec can_snapshot() -> boolean().

can_snapshot() ->
    Enabled = config:get_boolean("dreyfus", "index_snapshots", true),
    case Enabled andalso version(fun call/2) of
        {ok, <<"2.", _/binary>>} -> false;
        {ok, _} -> true;
        {error, _} -> false;
        false -> false
    end.

%% Hard-link files from last index commit to new dir
-spec create_snapshot(Path :: shard(), SnapshotDir :: path()) -> ok | error().

create_snapshot(Path, SnapshotDir) ->
    call({main, clouseau()}, {create_snapshot, Path, SnapshotDir}).

%% not used ???
-spec await(Ref :: indexer_pid(), MinSeq :: commit_seq()) ->
    ok | error().

await(Ref, MinSeq) ->
    rpc(Ref, {await, MinSeq}).

%% deprecated
-spec commit(Ref :: indexer_pid(), NewCommitSeq :: commit_seq()) ->
    ok | error().

commit(Ref, NewCommitSeq) ->
    rpc(Ref, {commit, NewCommitSeq}).

-type info_result_item() ::
    {disk_size, non_neg_integer()}
    | {doc_count, non_neg_integer()}
    | {doc_del_count, non_neg_integer()}
    | {pending_seq, pending_seq()}
    | {committed_seq, committed_seq()}
    | {purge_seq, purge_seq()}.

-spec info(Ref :: indexer_pid()) ->
    {ok, [info_result_item()]} | error().

info(Ref) ->
    rpc(Ref, info).

-spec get_update_seq(Ref :: indexer_pid()) ->
    {ok, update_seq()} | error().

get_update_seq(Ref) ->
    rpc(Ref, get_update_seq).

-spec set_purge_seq(Ref :: indexer_pid(), Seq :: purge_seq()) ->
    ok | error().

set_purge_seq(Ref, Seq) ->
    rpc(Ref, {set_purge_seq, Seq}).

-spec get_purge_seq(Ref :: indexer_pid()) ->
    {ok, purge_seq()} | error().

get_purge_seq(Ref) ->
    rpc(Ref, get_purge_seq).

-type query() :: string_as_binary(_).
-type range_name() :: string_as_binary(_).
-type range_label() :: string_as_binary(_).
-type range_query() :: string_as_binary(_).
-type partition() :: string_as_binary(_).

-type limit() :: non_neg_integer().
-type bookmark() :: string_as_binary(_).

-type search_arg() ::
    {query, query()}
    | {partition, partition()}
    | {limit, limit()}
    | {refresh, boolean()}
    | {'after', bookmark()}
    | {sort, group_sort()}
    | {include_fields, [field_name()]}
    | {counts, [field_name()]}
    | {ranges, [{range_name(), [{range_label(), range_query()}]}]}
    | {highlight_fields, [field_name()]}
    | {highlight_pre_tag, string_as_binary(_)}
    | {highlight_post_tag, string_as_binary(_)}
    | {highlight_number, pos_integer()}
    | {highlight_size, pos_integer()}
    | {legacy, boolean()}.

-spec search(Ref :: indexer_pid(), Args :: [search_arg()]) ->
    {ok, #top_docs{}} | error().

search(Ref, Args) ->
    case rpc(Ref, {search, Args}) of
        {ok, Response} when is_list(Response) ->
            {ok, #top_docs{
                update_seq = couch_util:get_value(update_seq, Response),
                total_hits = couch_util:get_value(total_hits, Response),
                hits = couch_util:get_value(hits, Response),
                counts = couch_util:get_value(counts, Response),
                ranges = couch_util:get_value(ranges, Response)
            }};
        Else ->
            Else
    end.

-type offset() :: non_neg_integer().
-type group_sort() ::
    relevance
    | field_name()
    | [field_name()].

-spec group1(
    Ref :: indexer_pid(),
    Query :: query(),
    GroupBy :: field_name(),
    Refresh :: boolean(),
    Sort :: group_sort(),
    Offset :: offset(),
    Limit :: limit()
) -> {ok, [{field_name(), sort_values()}]} | error().

group1(Ref, Query, GroupBy, Refresh, Sort, Offset, Limit) ->
    rpc(Ref, {group1, Query, GroupBy, Refresh, Sort, Offset, Limit}).

-type group_name() :: string_as_binary(_) | null.
-type sort_values() :: [string_as_binary(_) | null].
-type groups() :: [{group_name(), sort_values()}].

-type query_arg() ::
    {query, string_as_binary(_)}
    | {field, field_name()}
    | {refresh, boolean()}
    | {groups, groups()}
    | {group_sort, group_sort()}
    | {sort, group_sort()}
    | {limit, limit()}
    | {include_fields, [field_name()]}
    | {highlight_fields, [field_name()]}
    | {highlight_pre_tag, string_as_binary(_)}
    | {highlight_post_tag, string_as_binary(_)}
    | {highlight_number, pos_integer()}
    | {highlight_size, pos_integer()}.

-type grouped_results() :: [{field_name(), TotalHits :: non_neg_integer(), [#hit{}]}].
-spec group2(Ref :: indexer_pid(), Args :: [query_arg()]) ->
    {ok, {TotalHits :: non_neg_integer(), TotalGroupedHits :: non_neg_integer(), grouped_results()}}.

group2(Ref, Args) ->
    rpc(Ref, {group2, Args}).

-spec delete(Ref :: indexer_pid(), Id :: docid()) ->
    ok.

delete(Ref, Id) ->
    rpc(Ref, {delete, couch_util:to_binary(Id)}).

-type docid() :: string_as_binary(_).

-type field_value() ::
    string_as_binary(_)
    | boolean()
    | number().

-type field_option() ::
    {string_as_binary(store), yes_or_no()}
    | {string_as_binary(boost), number()}
    | {string_as_binary(index), boolean()}
    | {string_as_binary(term_vector), yes_or_no()}
    | {string_as_binary(facet), boolean()}.

-type yes_or_no() :: string_as_binary(yes) | string_as_binary(no).

-spec update(
    Ref :: indexer_pid(), Id :: docid(), Fields :: [{field_name(), field_value(), [field_option()]}]
) ->
    ok.
update(Ref, Id, Fields) ->
    rpc(Ref, {update, Id, Fields}).

-spec cleanup(DbName :: string_as_binary(_)) -> ok.
cleanup(DbName) ->
    gen_server:cast({cleanup, clouseau()}, {cleanup, DbName}).

-spec rename(DbName :: string_as_binary(_)) -> ok.
rename(DbName) ->
    gen_server:cast({cleanup, clouseau()}, {rename, DbName}).

-type sig() :: string_as_binary(_).

%% `Sig` in `ActiveSigs` list here is a hashed version of an index function
%% and an analyzer represented in a Javascript function in a design document.
%% `Sig` is used to check if an index description is changed,
%% and the index needs to be reconstructed.
-spec cleanup(DbName :: string_as_binary(_), SigList :: list() | SigMap :: #{sig() => true}) ->
    ok.

% Compatibility clause to help when running search index cleanup during
% a mixed cluster state. Remove after version 3.6
%
cleanup(DbName, SigList) when is_list(SigList) ->
    SigMap = #{Sig => true || Sig <- SigList},
    cleanup(DbName, SigMap);
cleanup(DbName, #{} = SigMap) ->
    ActiveSigs = maps:keys(SigMap),
    gen_server:cast({cleanup, clouseau()}, {cleanup, DbName, ActiveSigs}).

%% a binary with value <<"tokens">>
-type tokens_tag() :: string_as_binary(_).

% Example
%  {ok, {[
%      {<<"tokens">>, [
%          <<"ablanks@renovations.com">>
%      ]}
%  ]}}

-spec analyze(Analyzer :: analyzer(), Text :: string_as_binary(_)) ->
    {ok, [{tokens_tag(), [string_as_binary(_)]}]} | error().

analyze(Analyzer, Text) ->
    rpc({analyzer, clouseau()}, {analyze, Analyzer, Text}).

-spec version() -> {ok, binary()} | {error, term()}.
version() ->
    version(fun rpc/2).

version(Call) ->
    try Call({main, clouseau()}, version) of
        {ok, Ver} when is_binary(Ver) -> {ok, Ver};
        _ -> {error, noconnection}
    catch
        _:_ ->
            {error, noconnection}
    end.

-spec clouseau_major_vsn() -> binary() | throw({atom(), binary()}).
clouseau_major_vsn() ->
    case version() of
        {ok, <<Major, _/binary>>} ->
            <<Major>>;
        {error, noconnection} ->
            throw({noconnection, <<"Clouseau node is not connected.">>})
    end.

-spec connected() -> boolean().

connected() ->
    HiddenNodes = nodes(hidden),
    case lists:member(clouseau(), HiddenNodes) of
        true ->
            true;
        false ->
            % We might have just booted up, so let's ping
            case net_adm:ping(clouseau()) of
                pong ->
                    % We can ping, but is the main process up?
                    case version() of
                        {ok, _} -> true;
                        {error, _} -> false
                    end;
                _ ->
                    false
            end
    end.

rpc(Ref, Msg) ->
    ioq:call_search(Ref, Msg, erlang:get(io_priority)).

% Skip ioq as these are rarely called calls (snapshots) and most importantly
% callers may timeout and we wouldn't want to take up an ioq slot for them in
% that case.
call(Ref, Msg) ->
    gen_server:call(Ref, Msg, infinity).

clouseau() ->
    list_to_atom(config:get("dreyfus", "name", "clouseau@127.0.0.1")).

-type service() :: sup | main | analyzer | cleanup.
-type liveness_status() :: alive | timeout.

-spec clouseau_services(MajorVsn) -> [service()] when
    MajorVsn :: binary().
clouseau_services(_MajorVsn) ->
    [sup, main, analyzer, cleanup].

-spec is_valid(Service) -> boolean() when
    Service :: atom().
is_valid(Service) when is_atom(Service) ->
    lists:member(Service, clouseau_services(clouseau_major_vsn())).

-spec check_service(Service) -> Result when
    Service :: service(),
    Result :: {service(), liveness_status()} | throw({atom(), binary()}).
check_service(Service) ->
    check_service(Service, ?SEARCH_SERVICE_TIMEOUT).

-spec check_service(Service, Timeout) -> Result when
    Service :: service(),
    Timeout :: timeout(),
    Result :: {service(), liveness_status()} | throw({atom(), binary()}).
check_service(Service, Timeout) when is_list(Service) ->
    check_service(list_to_atom(Service), Timeout);
check_service(Service, Timeout) when is_atom(Service) ->
    case is_valid(Service) of
        true ->
            Ref = make_ref(),
            {Service, clouseau()} ! {ping, self(), Ref},
            receive
                {pong, Ref} ->
                    {Service, alive}
            after Timeout ->
                {Service, timeout}
            end;
        false ->
            NoService = atom_to_binary(Service),
            throw({not_found, <<"no such service: ", NoService/binary>>})
    end.

-spec check_services() -> Result when
    Result :: [{service(), liveness_status()}] | throw({atom(), binary()}).
check_services() ->
    check_services(?SEARCH_SERVICE_TIMEOUT).

-spec check_services(Timeout) -> Result when
    Timeout :: timeout(),
    Result :: [{service(), liveness_status()}] | throw({atom(), binary()}).
check_services(Timeout) ->
    case connected() of
        true ->
            Services = clouseau_services(clouseau_major_vsn()),
            [check_service(S, Timeout) || S <- Services];
        false ->
            throw({noconnection, <<"Clouseau node is not connected.">>})
    end.
