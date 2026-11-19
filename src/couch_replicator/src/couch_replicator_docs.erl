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

-module(couch_replicator_docs).

-export([
    before_doc_update/3,
    after_doc_read/2,
    delete_old_rep_ddoc/1,
    remove_state_fields/2,
    update_doc_completed/3,
    update_failed/3,
    update_rep_id/1,
    update_triggered/2,
    update_error/2
]).

-include_lib("couch/include/couch_db.hrl").
-include("couch_replicator.hrl").

% The ID of now deleted design doc. On every *_replicator db discovery we try
% to delete it. At some point in the future, remove this logic altogether.
-define(REP_DESIGN_DOC, <<"_design/_replicator">>).
-define(OWNER, <<"owner">>).
-define(OWNER_ERR, ~"Can't update replication documents from other users.").
% Use an atom as the replicator application role. Users cannot create atom
% roles, only binaries. This way we ensure nobody can pretend to be the
% replicator app.
-define(REPLICATOR_ROLE, replicator).
-define(CTX, {user_ctx, #user_ctx{roles = [<<"_admin">>, ?REPLICATOR_ROLE]}}).
-define(replace(L, K, V), lists:keystore(K, 1, L, {K, V})).

remove_state_fields(DbName, DocId) ->
    update_rep_doc(DbName, DocId, [
        {<<"_replication_state">>, undefined},
        {<<"_replication_state_time">>, undefined},
        {<<"_replication_state_reason">>, undefined},
        {<<"_replication_id">>, undefined},
        {<<"_replication_stats">>, undefined}
    ]).

-spec update_doc_completed(binary(), binary(), [_]) -> any().
update_doc_completed(DbName, DocId, Stats) ->
    update_rep_doc(DbName, DocId, [
        {<<"_replication_state">>, <<"completed">>},
        {<<"_replication_state_reason">>, undefined},
        {<<"_replication_stats">>, {Stats}}
    ]),
    couch_stats:increment_counter([
        couch_replicator,
        docs,
        completed_state_updates
    ]).

-spec update_failed(binary(), binary(), any()) -> any().
update_failed(DbName, DocId, Error) ->
    Reason = error_reason(Error),
    couch_log:error(
        "Error processing replication doc `~s` from `~s`: ~s",
        [DocId, DbName, Reason]
    ),
    update_rep_doc(DbName, DocId, [
        {<<"_replication_state">>, <<"failed">>},
        {<<"_replication_stats">>, undefined},
        {<<"_replication_state_reason">>, Reason}
    ]),
    couch_stats:increment_counter([
        couch_replicator,
        docs,
        failed_state_updates
    ]).

-spec update_triggered(#rep{}, rep_id()) -> ok.
update_triggered(Rep, {Base, Ext}) ->
    #rep{
        db_name = DbName,
        doc_id = DocId
    } = Rep,
    update_rep_doc(DbName, DocId, [
        {<<"_replication_state">>, <<"triggered">>},
        {<<"_replication_state_reason">>, undefined},
        {<<"_replication_id">>, iolist_to_binary([Base, Ext])},
        {<<"_replication_stats">>, undefined}
    ]),
    ok.

-spec update_error(#rep{}, any()) -> ok.
update_error(#rep{db_name = DbName, doc_id = DocId, id = RepId}, Error) ->
    Reason = error_reason(Error),
    BinRepId =
        case RepId of
            {Base, Ext} ->
                iolist_to_binary([Base, Ext]);
            _Other ->
                null
        end,
    update_rep_doc(DbName, DocId, [
        {<<"_replication_state">>, <<"error">>},
        {<<"_replication_state_reason">>, Reason},
        {<<"_replication_stats">>, undefined},
        {<<"_replication_id">>, BinRepId}
    ]),
    ok.

-spec delete_old_rep_ddoc(binary()) -> ok.
delete_old_rep_ddoc(RepDb) ->
    case mem3:belongs(RepDb, ?REP_DESIGN_DOC) of
        true -> delete_old_rep_ddoc(RepDb, ?REP_DESIGN_DOC);
        false -> ok
    end.

-spec delete_old_rep_ddoc(binary(), binary()) -> ok.
delete_old_rep_ddoc(RepDb, DDocId) ->
    case open_rep_doc(RepDb, DDocId) of
        {not_found, no_db_file} ->
            ok;
        {not_found, _Reason} ->
            ok;
        {ok, Doc} ->
            DeletedDoc = Doc#doc{deleted = true, body = {[]}},
            try
                save_rep_doc(RepDb, DeletedDoc)
            catch
                throw:conflict ->
                    % ignore, we'll retry next time
                    ok
            end
    end,
    ok.

% Update a #rep{} record with a replication_id. Calculating the id might involve
% fetching a filter from the source db, and so it could fail intermittently.
% In case of a failure to fetch the filter this function will throw a
%  `{filter_fetch_error, Reason} exception.
update_rep_id(Rep) ->
    RepId = couch_replicator_ids:replication_id(Rep),
    Rep#rep{id = RepId}.

update_rep_doc(RepDbName, RepDocId, KVs) ->
    update_rep_doc(RepDbName, RepDocId, KVs, 1).

update_rep_doc(RepDbName, RepDocId, KVs, Wait) when is_binary(RepDocId) ->
    try
        case open_rep_doc(RepDbName, RepDocId) of
            {ok, LastRepDoc} ->
                update_rep_doc(RepDbName, LastRepDoc, KVs, Wait * 2);
            _ ->
                ok
        end
    catch
        throw:conflict ->
            Msg = "Conflict when updating replication doc `~s`. Retrying.",
            couch_log:error(Msg, [RepDocId]),
            ok = timer:sleep(rand:uniform(min(128, Wait)) * 100),
            update_rep_doc(RepDbName, RepDocId, KVs, Wait * 2)
    end;
update_rep_doc(RepDbName, #doc{body = {RepDocBody}} = RepDoc, KVs, _Try) ->
    NewRepDocBody = lists:foldl(
        fun
            ({K, undefined}, Body) ->
                lists:keydelete(K, 1, Body);
            ({<<"_replication_state">> = K, State} = KV, Body) ->
                case get_json_value(K, Body) of
                    State ->
                        Body;
                    _ ->
                        Body1 = lists:keystore(K, 1, Body, KV),
                        Timestamp = couch_replicator_utils:iso8601(os:timestamp()),
                        lists:keystore(
                            <<"_replication_state_time">>,
                            1,
                            Body1,
                            {<<"_replication_state_time">>, Timestamp}
                        )
                end;
            ({K, _V} = KV, Body) ->
                lists:keystore(K, 1, Body, KV)
        end,
        RepDocBody,
        KVs
    ),
    case NewRepDocBody of
        RepDocBody ->
            ok;
        _ ->
            % Might not succeed - when the replication doc is deleted right
            % before this update (not an error, ignore).
            save_rep_doc(RepDbName, RepDoc#doc{body = {NewRepDocBody}})
    end.

open_rep_doc(DbName, DocId) ->
    ioq:maybe_set_io_priority({system, DbName}),
    case couch_db:open_int(DbName, [?CTX, sys_db]) of
        {ok, Db} ->
            try
                couch_db:open_doc(Db, DocId, [ejson_body])
            after
                couch_db:close(Db)
            end;
        Else ->
            Else
    end.

save_rep_doc(DbName, Doc) ->
    ioq:maybe_set_io_priority({system, DbName}),
    {ok, Db} = couch_db:open_int(DbName, [?CTX, sys_db]),
    try
        couch_db:update_doc(Db, Doc, [])
    catch
        % User can accidentally write a VDU which prevents _replicator from
        % updating replication documents. Avoid crashing replicator and thus
        % preventing all other replication jobs on the node from running.
        throw:{forbidden, Reason} ->
            Msg = "~p VDU function preventing doc update to ~s ~s ~p",
            couch_log:error(Msg, [?MODULE, DbName, Doc#doc.id, Reason]),
            {ok, forbidden}
    after
        couch_db:close(Db)
    end.

-spec before_doc_update(#doc{}, Db :: any(), couch_db:update_type()) -> #doc{}.
before_doc_update(#doc{id = <<?DESIGN_DOC_PREFIX, _/binary>>} = Doc, _Db, _UpdateType) ->
    Doc;
before_doc_update(#doc{id = <<?LOCAL_DOC_PREFIX, _/binary>>} = Doc, _Db, _UpdateType) ->
    Doc;
before_doc_update(#doc{} = Doc, Db, ?REPLICATED_CHANGES) ->
    % internal replicator and admin skips owner check
    case couch_db:is_admin(Db) of
        true -> Doc;
        false -> before_doc_update(Doc, Db, ?INTERACTIVE_EDIT)
    end;
before_doc_update(#doc{body = {Body}} = Doc, Db, _UpdateType) ->
    #user_ctx{roles = Roles, name = Name} = couch_db:get_user_ctx(Db),
    IsReplicator = lists:member(?REPLICATOR_ROLE, Roles),
    Doc1 =
        case IsReplicator of
            true -> Doc;
            false -> before_doc_update_owner(get_value(?OWNER, Body), Name, Db, Doc)
        end,
    IsFailed = get_value(<<"_replication_state">>, Body) =:= <<"failed">>,
    case IsReplicator orelse Doc1#doc.deleted orelse IsFailed of
        true ->
            ok;
        false ->
            try
                couch_replicator_parse:parse_rep_doc_without_id(Doc1#doc.body)
            catch
                throw:{bad_rep_doc, Error} ->
                    throw({forbidden, Error})
            end
    end,
    Doc1.

before_doc_update_owner(undefined, Name, Db, #doc{body = {Body}} = Doc) ->
    ok = check_stored_owner(Name, Db, Doc),
    Doc#doc{body = {?replace(Body, ?OWNER, Name)}};
before_doc_update_owner(Name, Name, Db, #doc{} = Doc) ->
    ok = check_stored_owner(Name, Db, Doc),
    Doc;
before_doc_update_owner(Other, Name, Db, #doc{body = {Body}} = Doc) ->
    try couch_db:check_is_admin(Db) of
        ok when Other =:= null ->
            Doc#doc{body = {?replace(Body, ?OWNER, Name)}};
        ok ->
            Doc;
        _ ->
            throw({forbidden, ?OWNER_ERR})
    catch
        _:_ ->
            throw({forbidden, ?OWNER_ERR})
    end.

check_stored_owner(Name, Db, #doc{id = DocId}) ->
    case couch_db:is_clustered(Db) orelse couch_db:is_admin(Db) of
        true ->
            ok;
        false ->
            {ok, Leafs} = couch_db:open_doc_revs(Db, DocId, all, []),
            case lists:all(fun(Leaf) -> is_leaf_owner(Name, Leaf) end, Leafs) of
                true -> ok;
                false -> throw({forbidden, ?OWNER_ERR})
            end
    end.

is_leaf_owner(Name, {ok, #doc{deleted = false, body = {Body}}}) ->
    get_value(?OWNER, Body) =:= Name;
is_leaf_owner(_Name, _DeletedOrMissing) ->
    true.

-spec after_doc_read(#doc{}, Db :: any()) -> #doc{}.
after_doc_read(#doc{id = <<?DESIGN_DOC_PREFIX, _/binary>>} = Doc, _Db) ->
    Doc;
after_doc_read(#doc{body = {Body}} = Doc, Db) ->
    Ctx = #user_ctx{roles = Roles, name = Name} = couch_db:get_user_ctx(Db),
    IsReplicator = lists:member(?REPLICATOR_ROLE, Roles),
    % Internal replicator opens dbs with the ?ADMIN_CTX macro
    IsInternalRepl = (Ctx == ?ADMIN_USER),
    try couch_db:check_is_admin(Db) of
        ok ->
            Doc;
        _ ->
            doc_or_redacted_doc(Doc, Name, IsReplicator, IsInternalRepl)
    catch
        _:_ ->
            doc_or_redacted_doc(Doc, Name, IsReplicator, IsInternalRepl)
    end.

doc_or_redacted_doc(#doc{body = {Body}} = Doc, Name, IsReplicator, IsInternalRepl) ->
    case get_value(?OWNER, Body) of
        Name ->
            Doc;
        _Other when (IsReplicator orelse IsInternalRepl) ->
            % When the replicator itself updates the doc don't patch it with a fake
            % rev and strip the creds
            Doc;
        _Other ->
            % Not admin, user name doesn't match, and it's not the
            % replicator app: this is another user reading it. Strip
            % the creds and make up a fake "rev" since we're returning
            % a technically non-existent document body
            NewBody = strip_body_credentials(Body),
            #doc{revs = {Pos, [_ | Revs]}} = Doc,
            NewDoc = Doc#doc{body = {NewBody}, revs = {Pos - 1, Revs}},
            NewRevId = couch_db:new_revid(NewDoc),
            NewDoc#doc{revs = {Pos, [NewRevId | Revs]}}
    end.

-define(CREDS, [~"source", ~"target", ~"proxy", ~"source_proxy", ~"target_proxy"]).

strip_body_credentials(Body) ->
    lists:map(
        fun({K, V}) ->
            case lists:member(K, ?CREDS) of
                true -> {K, strip_credentials(V)};
                false -> {K, V}
            end
        end,
        Body
    ).

-spec strip_credentials
    (binary()) -> binary() | null;
    ({[_]}) -> {[_]};
    (number() | boolean() | null | list()) -> null.
strip_credentials(Url) when is_binary(Url) ->
    strip_url_userinfo(Url);
strip_credentials({Props0}) when is_list(Props0) ->
    Props1 = lists:keydelete(<<"headers">>, 1, Props0),
    % Strip "auth" just like headers, for replication plugins it can be a place
    % to stash credential that are not necessarily in headers
    Props2 = lists:keydelete(<<"auth">>, 1, Props1),
    % Object form endpoints may have creds in "url"
    Props3 =
        case lists:keyfind(~"url", 1, Props2) of
            {~"url", Url} -> ?replace(Props2, ~"url", strip_credentials(Url));
            false -> Props2
        end,
    {Props3};
strip_credentials(_Other) ->
    % Failed or broken replication docs. Just hide the whole thing as might
    % still contain mistyped creds.
    null.

% Remove userinfo from url. Match the parser with the replicator. If we can't
% parse remove everything between scheme and last "@"
%
strip_url_userinfo(Url) when is_binary(Url) ->
    case uri_string:parse(Url) of
        #{userinfo := _} = UriMap ->
            case uri_string:recompose(maps:remove(userinfo, UriMap)) of
                <<_/binary>> = NoCreds -> NoCreds;
                {error, _, _} -> null
            end;
        #{} ->
            Url;
        {error, _, _} ->
            % \1 is scheme in any case, maybe with leading spaces. Use dotall
            % to match even newlines in case passwords have those too somehow
            re:replace(Url, "^(\\s*[a-zA-Z][a-zA-Z0-9+.-]*://).*@", "\\1", [
                dotall, {return, binary}
            ])
    end.

error_reason({shutdown, Error}) ->
    error_reason(Error);
error_reason({bad_rep_doc, Reason}) ->
    to_binary(Reason);
error_reason({error, {Error, Reason}}) when
    is_atom(Error), is_binary(Reason)
->
    to_binary(io_lib:format("~s: ~s", [Error, Reason]));
error_reason({error, Reason}) ->
    to_binary(Reason);
error_reason(Reason) ->
    to_binary(Reason).

to_binary(Val) ->
    couch_util:to_binary(Val).

get_value(Key, Props) ->
    couch_util:get_value(Key, Props).

get_json_value(Key, Obj) ->
    couch_replicator_utils:get_json_value(Key, Obj).

-ifdef(TEST).

-include_lib("couch/include/couch_eunit.hrl").

check_strip_credentials_test() ->
    [
        ?assertEqual(Expected, strip_credentials(Body))
     || {Expected, Body} <- [
            {
                <<"https://remote_server/database">>,
                <<"https://foo:bar@remote_server/database">>
            },
            {
                {[{<<"_id">>, <<"foo">>}]},
                {[{<<"_id">>, <<"foo">>}, {<<"headers">>, <<"bar">>}]}
            },
            {
                {[{<<"_id">>, <<"foo">>}, {<<"other">>, <<"bar">>}]},
                {[{<<"_id">>, <<"foo">>}, {<<"other">>, <<"bar">>}]}
            },
            {
                {[{<<"_id">>, <<"foo">>}]},
                {[{<<"_id">>, <<"foo">>}, {<<"headers">>, <<"baz">>}]}
            },
            {
                {[{<<"_id">>, <<"foo">>}]},
                {[{<<"_id">>, <<"foo">>}, {<<"auth">>, <<"pluginsecret">>}]}
            },
            {
                {[{~"url", ~"https://remote_server/database"}]},
                {[{~"url", ~"https://foo:bar@remote_server/database"}]}
            },
            {
                {[{~"url", ~"http://remote_server/database"}]},
                {[
                    {~"url", ~"http://foo:bar@remote_server/database"},
                    {~"headers", ~"bar"},
                    {~"auth", ~"pluginsecret"}
                ]}
            },
            {
                {[{~"url", ~"https://remote_server/database"}]},
                {[{~"url", ~"https://foo:p%40ss%3Aw@remote_server/database"}]}
            },
            {
                ~"HTTPS://remote_server/database",
                ~"HTTPS://foo:bar@remote_server/database"
            },
            {
                ~"https://remote_server/database",
                ~"https://:bar@remote_server/database"
            },
            {
                ~"https://remote_server/database",
                ~"https://foo@remote_server/database"
            },
            {
                ~"https://remote_server/database",
                ~"https://foo:b@r@remote_server/database"
            },
            {
                ~"https://remote_server/database",
                ~"https://foo:b/r@remote_server/database"
            },
            {
                ~"http://[::1]:5984/db?a=b",
                ~"http://foo:bar@[::1]:5984/db?a=b"
            },
            {
                ~"http://remote_server/d@b",
                ~"http://foo:bar@remote_server/d@b"
            },
            {
                ~"http://remote_server/database",
                ~"http://remote_server/database"
            },
            {
                ~"localdb",
                ~"localdb"
            },
            {
                null,
                [~"https://foo:bar@remote_server/database"]
            },
            {
                null,
                42
            }
        ]
    ].

check_strip_body_credentials_test() ->
    Body = [
        {~"_id", ~"foo"},
        {~"source", {[{~"url", ~"https://u:p1@s/db"}]}},
        {~"target", ~"https://u:p2@t/db"},
        {~"proxy", ~"http://u:p3@proxy:3128"},
        {~"source_proxy", ~"socks5://u:p4@sproxy:1080"},
        {~"target_proxy", ~"http://u:p5@tproxy:3128"},
        {~"other", ~"https://u:p6@x/db"}
    ],
    ?assertEqual(
        [
            {~"_id", ~"foo"},
            {~"source", {[{~"url", ~"https://s/db"}]}},
            {~"target", ~"https://t/db"},
            {~"proxy", ~"http://proxy:3128"},
            {~"source_proxy", ~"socks5://sproxy:1080"},
            {~"target_proxy", ~"http://tproxy:3128"},
            {~"other", ~"https://u:p6@x/db"}
        ],
        strip_body_credentials(Body)
    ),
    % Missing fields are not added
    ?assertEqual([{~"_id", ~"foo"}], strip_body_credentials([{~"_id", ~"foo"}])).

setup() ->
    TmpDbName = ?tempdb(),
    DbName = <<TmpDbName/binary, "/_replicator">>,
    {ok, Db} = couch_db:create(DbName, [?ADMIN_CTX]),
    ok = couch_db:close(Db),
    DbName.

teardown(DbName) when is_binary(DbName) ->
    couch_server:delete(DbName, [?ADMIN_CTX]),
    ok.

create_old_rep_ddoc(DbName) ->
    couch_util:with_db(DbName, fun(Db) ->
        Doc = #doc{id = ?REP_DESIGN_DOC, body = {[]}},
        {ok, _} = couch_db:update_docs(Db, [Doc]),
        ok
    end).

clean_old_replicator_ddoc_test_() ->
    {
        setup,
        fun test_util:start_couch/0,
        fun test_util:stop_couch/1,
        {
            foreach,
            fun setup/0,
            fun teardown/1,
            [
                ?TDEF_FE(t_clean_old_ddoc),
                ?TDEF_FE(t_old_ddoc_already_cleaned),
                ?TDEF_FE(t_ddoc_delete_missing_db)
            ]
        }
    }.

t_clean_old_ddoc(DbName) ->
    ok = create_old_rep_ddoc(DbName),
    ?assertMatch({ok, #doc{}}, open_rep_doc(DbName, ?REP_DESIGN_DOC)),
    delete_old_rep_ddoc(DbName),
    ?assertEqual({not_found, deleted}, open_rep_doc(DbName, ?REP_DESIGN_DOC)).

t_old_ddoc_already_cleaned(DbName) ->
    ok = delete_old_rep_ddoc(DbName),
    ?assertEqual({not_found, missing}, open_rep_doc(DbName, ?REP_DESIGN_DOC)).

t_ddoc_delete_missing_db(_DbName) ->
    ok = delete_old_rep_ddoc(<<"someotherdb">>).

replicator_can_update_docs_test_() ->
    {
        setup,
        fun test_util:start_couch/0,
        fun test_util:stop_couch/1,
        {
            foreach,
            fun setup/0,
            fun teardown/1,
            [
                ?TDEF_FE(t_remove_state_fields),
                ?TDEF_FE(t_update_doc_completed),
                ?TDEF_FE(t_update_failed),
                ?TDEF_FE(t_update_triggered),
                ?TDEF_FE(t_update_error),
                ?TDEF_FE(t_after_doc_read_as_admin),
                ?TDEF_FE(t_after_doc_read_as_replicator),
                ?TDEF_FE(t_after_doc_read_internal_replicator),
                ?TDEF_FE(t_after_doc_read_matching_owner),
                ?TDEF_FE(t_after_doc_read_not_matching_owner),
                ?TDEF_FE(t_after_doc_read_not_matching_owner_object_endpoints),
                ?TDEF_FE(t_after_doc_read_not_matching_owner_proxies)
            ]
        }
    }.

t_remove_state_fields(DbName) ->
    DocId = <<"doc1">>,
    Doc = #doc{
        id = DocId,
        body = {[{<<"_replication_state">>, <<"triggered">>}]}
    },
    save_rep_doc(DbName, Doc),
    remove_state_fields(DbName, DocId),
    {ok, Doc2} = open_rep_doc(DbName, DocId),
    ?assertEqual({[]}, Doc2#doc.body).

t_update_doc_completed(DbName) ->
    DocId = <<"doc1">>,
    Doc = #doc{
        id = DocId,
        body = {[{<<"_replication_state">>, <<"triggered">>}]}
    },
    save_rep_doc(DbName, Doc),
    update_doc_completed(DbName, DocId, [{<<"foo">>, 1}]),
    {ok, Doc2} = open_rep_doc(DbName, DocId),
    {Props} = Doc2#doc.body,
    State = get_value(<<"_replication_state">>, Props),
    ?assertEqual(<<"completed">>, State),
    Stats = get_value(<<"_replication_stats">>, Props),
    ?assertEqual({[{<<"foo">>, 1}]}, Stats).

t_update_failed(DbName) ->
    DocId = <<"doc1">>,
    Doc = #doc{
        id = DocId,
        body =
            {[
                {<<"_replication_state">>, <<"triggered">>},
                {<<"_replication_stats">>, {[{<<"foo">>, 1}]}}
            ]}
    },
    save_rep_doc(DbName, Doc),
    Error = {error, {foo, bar}},
    update_failed(DbName, DocId, Error),
    {ok, Doc2} = open_rep_doc(DbName, DocId),
    {Props} = Doc2#doc.body,
    State = get_value(<<"_replication_state">>, Props),
    ?assertEqual(<<"failed">>, State),
    Reason = get_value(<<"_replication_state_reason">>, Props),
    ?assertEqual(<<"{foo,bar}">>, Reason),
    % stats should have been cleared
    Stats = get_value(<<"_replication_stats">>, Props),
    ?assertEqual(undefined, Stats).

t_update_triggered(DbName) ->
    DocId = <<"doc1">>,
    Doc = #doc{
        id = DocId,
        body = {[{}]}
    },
    save_rep_doc(DbName, Doc),
    Rep = #rep{db_name = DbName, doc_id = DocId},
    update_triggered(Rep, {"123", "+continuous"}),
    {ok, Doc2} = open_rep_doc(DbName, DocId),
    {Props} = Doc2#doc.body,
    State = get_value(<<"_replication_state">>, Props),
    ?assertEqual(<<"triggered">>, State),
    Stats = get_value(<<"_replication_stats">>, Props),
    ?assertEqual(undefined, Stats),
    RepId = get_value(<<"_replication_id">>, Props),
    ?assertEqual(<<"123+continuous">>, RepId).

t_update_error(DbName) ->
    DocId = <<"doc1">>,
    Doc = #doc{
        id = DocId,
        body = {[{}]}
    },
    save_rep_doc(DbName, Doc),
    Rep = #rep{db_name = DbName, doc_id = DocId, id = null},
    Error = {error, foo},
    update_error(Rep, Error),
    {ok, Doc2} = open_rep_doc(DbName, DocId),
    {Props} = Doc2#doc.body,
    State = get_value(<<"_replication_state">>, Props),
    ?assertEqual(<<"error">>, State),
    Stats = get_value(<<"_replication_stats">>, Props),
    ?assertEqual(undefined, Stats),
    RepId = get_value(<<"_replication_id">>, Props),
    ?assertEqual(null, RepId).

t_after_doc_read_as_admin(DbName) ->
    DocId = <<"doc1">>,
    Map = #{
        <<"source">> => <<"https://user1:pass1@localhost:5984/db1">>,
        <<"target">> => <<"https://user2:pass2@localhost:5984/db2">>,
        ?OWNER => <<"o1">>
    },
    {ok, _} = write_doc(DbName, DocId, Map),
    Ctx = {user_ctx, #user_ctx{name = <<"o2">>, roles = [<<"_admin">>, <<"potato">>]}},
    Map1 = read_doc(DbName, DocId, Ctx),
    ?assertEqual(Map, Map1).

t_after_doc_read_as_replicator(DbName) ->
    DocId = <<"doc1">>,
    Map = #{
        <<"source">> => <<"https://user1:pass1@localhost:5984/db1">>,
        <<"target">> => <<"https://user2:pass2@localhost:5984/db2">>,
        ?OWNER => <<"o1">>
    },
    {ok, _} = write_doc(DbName, DocId, Map),
    Ctx = {user_ctx, #user_ctx{name = <<"o2">>, roles = [?REPLICATOR_ROLE, <<"potato">>]}},
    Map1 = read_doc(DbName, DocId, Ctx),
    ?assertEqual(Map, Map1).

t_after_doc_read_internal_replicator(DbName) ->
    DocId = <<"doc1">>,
    Map = #{
        <<"source">> => <<"https://user1:pass1@localhost:5984/db1">>,
        <<"target">> => <<"https://user2:pass2@localhost:5984/db2">>,
        ?OWNER => <<"o1">>
    },
    {ok, _} = write_doc(DbName, DocId, Map),
    Map1 = read_doc(DbName, DocId, ?ADMIN_CTX),
    ?assertEqual(Map, Map1).

t_after_doc_read_matching_owner(DbName) ->
    DocId = <<"doc1">>,
    Map = #{
        <<"source">> => <<"https://user1:pass1@localhost:5984/db1">>,
        <<"target">> => <<"https://user2:pass2@localhost:5984/db2">>,
        ?OWNER => <<"o1">>
    },
    {ok, _} = write_doc(DbName, DocId, Map),
    Ctx = {user_ctx, #user_ctx{name = <<"o1">>, roles = [<<"tomato">>, <<"potato">>]}},
    Map1 = read_doc(DbName, DocId, Ctx),
    ?assertEqual(Map, Map1).

t_after_doc_read_not_matching_owner(DbName) ->
    DocId = <<"doc1">>,
    Map = #{
        <<"source">> => <<"https://user1:pass1@localhost:5984/db1">>,
        <<"target">> => <<"https://user2:pass2@localhost:5984/db2">>,
        ?OWNER => <<"o1">>
    },
    {ok, _} = write_doc(DbName, DocId, Map),
    Ctx = {user_ctx, #user_ctx{name = <<"o2">>, roles = [<<"tomato">>, <<"potato">>]}},
    Map1 = read_doc(DbName, DocId, Ctx),
    StrippedMap = #{
        <<"source">> => <<"https://localhost:5984/db1">>,
        <<"target">> => <<"https://localhost:5984/db2">>,
        ?OWNER => <<"o1">>
    },
    ?assertEqual(StrippedMap, Map1).

t_after_doc_read_not_matching_owner_object_endpoints(DbName) ->
    DocId = ~"doc1",
    Map = #{
        ~"source" => #{~"url" => ~"https://user1:pass1@localhost:5984/db1"},
        ~"target" => #{
            ~"url" => ~"https://user2:pass2@localhost:5984/db2",
            ~"headers" => #{~"Authorization" => ~"Bearer secret"},
            ~"auth" => #{
                ~"basic" => #{~"username" => ~"u", ~"password" => ~"p"}
            }
        },
        ?OWNER => ~"o1"
    },
    {ok, _} = write_doc(DbName, DocId, Map),
    Ctx = {user_ctx, #user_ctx{name = ~"o2", roles = [~"tomato", ~"potato"]}},
    Map1 = read_doc(DbName, DocId, Ctx),
    StrippedMap = #{
        ~"source" => #{~"url" => ~"https://localhost:5984/db1"},
        ~"target" => #{~"url" => ~"https://localhost:5984/db2"},
        ?OWNER => ~"o1"
    },
    ?assertEqual(StrippedMap, Map1).

t_after_doc_read_not_matching_owner_proxies(DbName) ->
    DocId = ~"doc1",
    Map = #{
        ~"source" => ~"https://localhost:5984/db1",
        ~"target" => ~"https://localhost:5984/db2",
        ~"source_proxy" => ~"http://user1:pass1@proxy1:3128",
        ~"target_proxy" => ~"socks5://user2:pass2@proxy2:1080",
        ?OWNER => ~"o1"
    },
    {ok, _} = write_doc(DbName, DocId, Map),
    Ctx = {user_ctx, #user_ctx{name = ~"o2", roles = [~"tomato", ~"potato"]}},
    Map1 = read_doc(DbName, DocId, Ctx),
    StrippedMap = #{
        ~"source" => ~"https://localhost:5984/db1",
        ~"target" => ~"https://localhost:5984/db2",
        ~"source_proxy" => ~"http://proxy1:3128",
        ~"target_proxy" => ~"socks5://proxy2:1080",
        ?OWNER => ~"o1"
    },
    ?assertEqual(StrippedMap, Map1),
    % Owner still sees everything
    OwnerCtx = {user_ctx, #user_ctx{name = ~"o1", roles = []}},
    ?assertEqual(Map, read_doc(DbName, DocId, OwnerCtx)).

-define(NOPE, {forbidden, ?OWNER_ERR}).

replicator_owner_test_() ->
    {
        setup,
        fun test_util:start_couch/0,
        fun test_util:stop_couch/1,
        {
            foreach,
            fun setup/0,
            fun teardown/1,
            [
                ?TDEF_FE(t_owner_can_update),
                ?TDEF_FE(t_others_cannot_update),
                ?TDEF_FE(t_others_cannot_delete),
                ?TDEF_FE(t_admin_can_update),
                ?TDEF_FE(t_owners_in_conflicts)
            ]
        }
    }.

t_owner_can_update(DbName) ->
    {ok, Rev1} = update(DbName, ~"o1", rep_doc({0, []}, [])),
    {ok, Rev2} = update(DbName, ~"o1", rep_doc(Rev1, [])),
    ?assertEqual({ok, []}, update_repl(DbName, ~"o1", rep_doc(child(Rev2), [{?OWNER, ~"o1"}]))),
    ?assertEqual({ok, []}, update_repl(DbName, ~"o1", rep_doc({9, [~"x"]}, [{?OWNER, ~"o1"}]))),
    ?assertEqual([{3, ~"o1"}, {9, ~"o1"}], leafs(DbName)).

t_others_cannot_update(DbName) ->
    {ok, Rev} = update(DbName, ~"o1", rep_doc({0, []}, [])),
    ?assertEqual(?NOPE, update(DbName, ~"o2", rep_doc(Rev, []))),
    ?assertEqual(?NOPE, update(DbName, ~"o2", rep_doc(Rev, [{?OWNER, ~"o2"}]))),
    ?assertEqual(?NOPE, update_repl(DbName, ~"o2", rep_doc(child(Rev), [{?OWNER, ~"o2"}]))),
    ?assertEqual([{1, ~"o1"}], leafs(DbName)).

t_others_cannot_delete(DbName) ->
    {ok, Rev} = update(DbName, ~"o1", rep_doc({0, []}, [])),
    ?assertEqual(?NOPE, update(DbName, ~"o2", deleted(Rev))),
    ?assertEqual(?NOPE, update_repl(DbName, ~"o2", deleted(child(Rev)))),
    ?assertEqual([{1, ~"o1"}], leafs(DbName)).

t_admin_can_update(DbName) ->
    {ok, Rev} = update(DbName, ~"o1", rep_doc({0, []}, [])),
    AdminCtx = #user_ctx{name = ~"adm", roles = [~"_admin"]},
    ?assertMatch({ok, _}, update(DbName, AdminCtx, rep_doc(Rev, [{?OWNER, ~"o1"}]))),
    Doc = rep_doc({9, [~"x"]}, [{?OWNER, ~"o2"}]),
    ?assertEqual({ok, []}, update_repl(DbName, ?ADMIN_USER, Doc)),
    ?assertEqual([{2, ~"o1"}, {9, ~"o2"}], leafs(DbName)).

t_owners_in_conflicts(DbName) ->
    Doc1 = rep_doc({1, [~"a"]}, [{?OWNER, ~"o1"}]),
    Doc2 = rep_doc({1, [~"b"]}, [{?OWNER, ~"o2"}]),
    {ok, []} = update_repl(DbName, ?ADMIN_USER, Doc1),
    {ok, []} = update_repl(DbName, ?ADMIN_USER, Doc2),
    ?assertEqual(?NOPE, update(DbName, ~"o1", rep_doc({1, [~"a"]}, []))),
    ?assertEqual(?NOPE, update(DbName, ~"o2", rep_doc({1, [~"b"]}, []))),
    ?assertEqual([{1, ~"o1"}, {1, ~"o2"}], leafs(DbName)).

rep_doc(Revs, Props) ->
    Endpoints = [
        {~"source", ~"http://localhost:5984/src"},
        {~"target", ~"http://localhost:5984/tgt"}
    ],
    #doc{id = ~"rep1", revs = revs(Revs), body = {Props ++ Endpoints}}.

deleted(Revs) ->
    #doc{id = ~"rep1", revs = revs(Revs), deleted = true, body = {[]}}.

revs({Pos, RevId}) when is_binary(RevId) ->
    {Pos, [RevId]};
revs({_, Revs} = Path) when is_list(Revs) ->
    Path.

child({Pos, RevId}) ->
    {Pos + 1, [~"child", RevId]}.

update(DbName, Name, Doc) when is_binary(Name) ->
    update(DbName, #user_ctx{name = Name}, Doc);
update(DbName, #user_ctx{} = Ctx, Doc) ->
    with_user_db(DbName, Ctx, fun(Db) -> couch_db:update_doc(Db, Doc, []) end).

update_repl(DbName, Name, Doc) when is_binary(Name) ->
    update_repl(DbName, #user_ctx{name = Name}, Doc);
update_repl(DbName, #user_ctx{} = Ctx, Doc) ->
    with_user_db(DbName, Ctx, fun(Db) ->
        couch_db:update_docs(Db, [Doc], [], ?REPLICATED_CHANGES)
    end).

with_user_db(DbName, Ctx, Fun) ->
    {ok, Db} = couch_db:open(DbName, [{user_ctx, Ctx}]),
    try
        Fun(Db)
    catch
        throw:{forbidden, _} = Error -> Error
    after
        couch_db:close(Db)
    end.

leafs(DbName) ->
    {ok, Db} = couch_db:open(DbName, [?ADMIN_CTX]),
    {ok, Leafs} = couch_db:open_doc_revs(Db, ~"rep1", all, []),
    couch_db:close(Db),
    lists:sort([
        {Pos, get_value(?OWNER, Props)}
     || {ok, #doc{revs = {Pos, _}, deleted = false, body = {Props}}} <- Leafs
    ]).

ejson_from_map(#{} = Map) ->
    ?JSON_DECODE(?JSON_ENCODE(Map)).

ejson_to_map({L} = EJson) when is_list(L) ->
    ?JSON_DECODE(?JSON_ENCODE(EJson), [return_maps]).

write_doc(DbName, DocId, #{} = Map) ->
    Doc = #doc{id = DocId, body = ejson_from_map(Map)},
    couch_util:with_db(DbName, fun(Db) ->
        couch_db:update_doc(Db, Doc, [])
    end).

read_doc(DbName, DocId, Ctx) ->
    {ok, Db} = couch_db:open(DbName, [Ctx]),
    {ok, Doc} = couch_db:open_doc(Db, DocId),
    couch_db:close(Db),
    ejson_to_map(Doc#doc.body).

-endif.
