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

-module(couch_mrview_cleanup).

-export([
    run/1,
    cleanup/2,
    cleanup_processes/2
]).

run(Db) ->
    Indices = couch_mrview_util:get_index_files(Db),
    Checkpoints = couch_mrview_util:get_purge_checkpoints(Db),
    {ok, Db1} = couch_db:reopen(Db),
    Sigs = couch_mrview_util:get_signatures(Db1),
    ok = cleanup_purges(Db1, Sigs, Checkpoints),
    ok = cleanup_indices(Sigs, Indices),
    ok = cleanup_processes(Db1, Sigs).

% erpc endpoint for fabric_index_cleanup:cleanup_indexes/2
%
cleanup(Dbs, #{} = Sigs) ->
    try
        lists:foreach(
            fun(Db) ->
                Indices = couch_mrview_util:get_index_files(Db),
                Checkpoints = couch_mrview_util:get_purge_checkpoints(Db),
                ok = cleanup_purges(Db, Sigs, Checkpoints),
                ok = cleanup_indices(Sigs, Indices),
                ok = cleanup_processes(Db, Sigs)
            end,
            Dbs
        )
    catch
        error:database_does_not_exist ->
            ok
    end.

% Clean up indexer processes whose signature is no longer in the valid set.
%
cleanup_processes(ShardName, #{} = Sigs) when is_binary(ShardName) ->
    Entries = couch_index_server:shard_entries(ShardName),
    lists:foreach(
        fun({DDocId, Sig}) ->
            HexSig = couch_util:to_hex_bin(Sig),
            case maps:find(HexSig, Sigs) of
                {ok, ValidDDocs} ->
                    % Sig in use. If DDocId doesn't reference it any
                    % longer drop the stale by_db row
                    case maps:is_key(DDocId, ValidDDocs) of
                        true ->
                            ok;
                        false ->
                            couch_index_server:forget_ddoc_binding(ShardName, DDocId, Sig)
                    end;
                error ->
                    case couch_index_server:shard_index_pid(ShardName, Sig) of
                        {ok, IndexPid} ->
                            try
                                gen_server:cast(IndexPid, {ddoc_updated, {not_found, deleted}})
                            catch
                                _:_ -> ok
                            end;
                        not_found ->
                            ok
                    end
            end
        end,
        Entries
    );
cleanup_processes(Db, #{} = Sigs) ->
    cleanup_processes(couch_db:name(Db), Sigs).

cleanup_purges(Db, Sigs, Checkpoints) ->
    couch_index_util:cleanup_purges(Db, Sigs, Checkpoints).

cleanup_indices(#{} = Sigs, #{} = IndexMap) ->
    Fun = fun(_, Files) -> lists:foreach(fun delete_file/1, Files) end,
    maps:map(Fun, maps:without(maps:keys(Sigs), IndexMap)),
    ok.

delete_file(File) ->
    RootDir = couch_index_util:root_dir(),
    couch_log:debug("~p : deleting inactive index : ~s", [?MODULE, File]),
    try
        couch_file:delete(RootDir, File, [sync])
    catch
        Tag:Error ->
            ErrLog = "~p : error deleting inactive index file ~s ~p:~p",
            couch_log:error(ErrLog, [?MODULE, File, Tag, Error]),
            ok
    end.
