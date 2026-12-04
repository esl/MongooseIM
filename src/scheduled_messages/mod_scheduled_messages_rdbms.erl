%%%-------------------------------------------------------------------
%%% @doc RDBMS backend for {@link mod_scheduled_messages}. The table IS the
%%% queue: `status' + `send_at' is the index every tick reads, and a claim
%%% is a `SELECT ... FOR UPDATE SKIP LOCKED' inside one transaction so two
%%% nodes ticking at the same moment split the due rows between them
%%% rather than both sending the same one.
%%% @end
%%%----------------------------------------------------------------------
-module(mod_scheduled_messages_rdbms).
-behaviour(mod_scheduled_messages_backend).

-export([init/2,
         insert/2, get/3, list/3, count_pending/2, reschedule/4, delete/3, delete_all/2,
         claim_due/4, take/4, release_stale/2, mark_sent/3, mark_failed/3,
         retry_later/4, purge_finished/3]).

%% Every column a row map carries, in the one order to_map/1 takes them.
-define(COLS, <<"id, user_jid, conversation, send_at, stanza, status, attempts, error">>).

-spec init(mongooseim:host_type(), gen_mod:module_opts()) -> ok.
init(HostType, _) ->
    prepare_queries(HostType),
    ok.

-spec insert(mongooseim:host_type(), map()) -> ok.
insert(HostType, #{id := Id, user_jid := User, conversation := Conv,
                   send_at := At, stanza := Stanza, created_at := Now}) ->
    {updated, 1} = mongoose_rdbms:execute_successfully(
                     HostType, sched_insert, [Id, HostType, User, Conv, At, Stanza, Now, Now]),
    ok.

-spec get(mongooseim:host_type(), binary(), binary()) ->
    {ok, mod_scheduled_messages_backend:row()} | not_found.
get(HostType, User, Id) ->
    case mongoose_rdbms:execute_successfully(HostType, sched_get, [User, Id]) of
        {selected, [Row]} -> {ok, to_map(Row)};
        {selected, []} -> not_found
    end.

-spec list(mongooseim:host_type(), binary(), binary() | all) ->
    [mod_scheduled_messages_backend:row()].
list(HostType, User, all) ->
    {selected, Rows} = mongoose_rdbms:execute_successfully(HostType, sched_list, [User]),
    [to_map(R) || R <- Rows];
list(HostType, User, Conversation) ->
    {selected, Rows} = mongoose_rdbms:execute_successfully(HostType, sched_list_conv,
                                                           [User, Conversation]),
    [to_map(R) || R <- Rows].

-spec count_pending(mongooseim:host_type(), binary()) -> non_neg_integer().
count_pending(HostType, User) ->
    {selected, [{N}]} = mongoose_rdbms:execute_successfully(
                          HostType, sched_count_pending, [User]),
    to_integer(N).

%% `{updated, 0}' is NOT success. The UPDATE is guarded on
%% `status = 'pending'' as well as the (user, id) pair, so it legitimately
%% matches nothing when the row was claimed, sent or cancelled between the
%% caller's lookup and this write. Reporting that as success would tell the
%% user a message was moved (or sent now) when it was not.
-spec reschedule(mongooseim:host_type(), binary(), binary(), integer()) -> ok | not_found.
reschedule(HostType, User, Id, At) ->
    updated(mongoose_rdbms:execute_successfully(
              HostType, sched_reschedule, [At, now_ms(), User, Id])).

-spec delete(mongooseim:host_type(), binary(), binary()) -> ok | not_found.
delete(HostType, User, Id) ->
    updated(mongoose_rdbms:execute_successfully(HostType, sched_delete, [User, Id])).

-spec delete_all(mongooseim:host_type(), binary()) -> ok.
delete_all(HostType, User) ->
    {updated, _} = mongoose_rdbms:execute_successfully(HostType, sched_delete_all, [User]),
    ok.

-spec claim_due(mongooseim:host_type(), binary(), integer(), pos_integer()) ->
    [mod_scheduled_messages_backend:row()].
claim_due(HostType, Node, Now, Limit) ->
    F = fun() ->
                {selected, Rows} = mongoose_rdbms:execute_successfully(
                                     HostType, sched_select_due, [HostType, Now, Limit]),
                lists:foreach(
                  fun(Row) ->
                          {updated, 1} = mongoose_rdbms:execute_successfully(
                                           HostType, sched_claim, [Node, Now, element(1, Row)])
                  end, Rows),
                %% The worker acts on the claim, so the row it is handed reads
                %% `sending' and carries claimed_by/claimed_at: take/4 checks
                %% them, so a copy that waited in a worker past a release and
                %% re-claim finds its claim gone and does not send again.
                [(to_map(R))#{status => <<"sending">>, claimed_by => Node, claimed_at => Now}
                 || R <- Rows]
        end,
    case mongoose_rdbms:sql_transaction(HostType, F) of
        {atomic, Rows} -> Rows;
        {aborted, Reason} -> error({claim_failed, Reason})
    end.

%% The worker is about to act on a row: still ours only if nobody released and
%% re-claimed it meanwhile. Restarts the stale clock, so it counts from when
%% the work starts, not from when the row joined the worker's queue.
-spec take(mongooseim:host_type(), binary(), binary(), integer()) -> ok | not_found.
take(HostType, Id, Node, ClaimedAt) ->
    updated(mongoose_rdbms:execute_successfully(
              HostType, sched_take, [now_ms(), Id, Node, ClaimedAt])).

-spec release_stale(mongooseim:host_type(), integer()) -> ok.
release_stale(HostType, Cutoff) ->
    {updated, _} = mongoose_rdbms:execute_successfully(HostType, sched_release_stale, [Cutoff]),
    ok.

-spec mark_sent(mongooseim:host_type(), binary(), binary()) -> ok.
mark_sent(HostType, Id, MessageId) ->
    {updated, _} = mongoose_rdbms:execute_successfully(
                     HostType, sched_mark_sent, [MessageId, now_ms(), Id]),
    ok.

-spec mark_failed(mongooseim:host_type(), binary(), binary()) -> ok.
mark_failed(HostType, Id, Reason) ->
    {updated, _} = mongoose_rdbms:execute_successfully(
                     HostType, sched_mark_failed, [Reason, now_ms(), Id]),
    ok.

-spec retry_later(mongooseim:host_type(), binary(), integer(), binary()) -> ok.
retry_later(HostType, Id, NextAt, Reason) ->
    {updated, _} = mongoose_rdbms:execute_successfully(
                     HostType, sched_retry_later, [NextAt, Reason, now_ms(), Id]),
    ok.

%% Rows sent before `Cutoff', at most `Limit' of them; how many went.
-spec purge_finished(mongooseim:host_type(), integer(), pos_integer()) -> non_neg_integer().
purge_finished(HostType, Cutoff, Limit) ->
    {updated, N} = mongoose_rdbms:execute_successfully(
                     HostType, sched_purge_finished, [Cutoff, Limit]),
    to_integer(N).

%%%----------------------------------------------------------------------
%%% Prepared queries
%%%----------------------------------------------------------------------

prepare_queries(HostType) ->
    T = scheduled_messages,
    %% -- what a client reaches: always scoped to the owning user --
    mongoose_rdbms:prepare(sched_insert, T,
        [id, host_type, user_jid, conversation, send_at, stanza, created_at, updated_at],
        <<"INSERT INTO scheduled_messages "
          "(id, host_type, user_jid, conversation, send_at, stanza, status, attempts, "
          "created_at, updated_at) "
          "VALUES (?, ?, ?, ?, ?, ?, 'pending', 0, ?, ?)">>),
    mongoose_rdbms:prepare(sched_get, T, [user_jid, id],
        <<"SELECT ", ?COLS/binary, " FROM scheduled_messages "
          "WHERE user_jid = ? AND id = ?">>),
    mongoose_rdbms:prepare(sched_list, T, [user_jid],
        <<"SELECT ", ?COLS/binary, " FROM scheduled_messages "
          "WHERE user_jid = ? AND status IN ('pending', 'sending', 'failed') ORDER BY send_at">>),
    mongoose_rdbms:prepare(sched_list_conv, T, [user_jid, conversation],
        <<"SELECT ", ?COLS/binary, " FROM scheduled_messages "
          "WHERE user_jid = ? AND conversation = ? "
          "AND status IN ('pending', 'sending', 'failed') ORDER BY send_at">>),
    mongoose_rdbms:prepare(sched_count_pending, T, [user_jid],
        <<"SELECT COUNT(*) FROM scheduled_messages WHERE user_jid = ? AND status = 'pending'">>),
    mongoose_rdbms:prepare(sched_reschedule, T, [send_at, updated_at, user_jid, id],
        <<"UPDATE scheduled_messages SET send_at = ?, updated_at = ?, error = NULL "
          "WHERE user_jid = ? AND id = ? AND status = 'pending'">>),
    %% A message the ticker has claimed ('sending') is on its way out and
    %% cannot be cancelled. Only pending (or failed, to dismiss it) goes.
    mongoose_rdbms:prepare(sched_delete, T, [user_jid, id],
        <<"DELETE FROM scheduled_messages WHERE user_jid = ? AND id = ? "
          "AND status IN ('pending', 'failed')">>),
    mongoose_rdbms:prepare(sched_delete_all, T, [user_jid],
        <<"DELETE FROM scheduled_messages WHERE user_jid = ?">>),
    %% -- the queue --
    %% SKIP LOCKED is what lets two nodes tick at once. The host_type filter
    %% keeps one host type's ticker from claiming another's rows.
    mongoose_rdbms:prepare(sched_select_due, T, [host_type, send_at, limit],
        <<"SELECT ", ?COLS/binary, " FROM scheduled_messages "
          "WHERE host_type = ? AND status = 'pending' AND send_at <= ? "
          "ORDER BY send_at LIMIT ? FOR UPDATE SKIP LOCKED">>),
    mongoose_rdbms:prepare(sched_claim, T, [claimed_by, claimed_at, id],
        <<"UPDATE scheduled_messages SET status = 'sending', claimed_by = ?, claimed_at = ? "
          "WHERE id = ?">>),
    mongoose_rdbms:prepare(sched_take, T, [claimed_at, id, claimed_by, claimed_at],
        <<"UPDATE scheduled_messages SET claimed_at = ? "
          "WHERE id = ? AND status = 'sending' AND claimed_by = ? AND claimed_at = ?">>),
    mongoose_rdbms:prepare(sched_release_stale, T, [claimed_at],
        <<"UPDATE scheduled_messages SET status = 'pending', claimed_by = NULL, claimed_at = NULL "
          "WHERE status = 'sending' AND claimed_at < ?">>),
    mongoose_rdbms:prepare(sched_mark_sent, T, [sent_message_id, updated_at, id],
        <<"UPDATE scheduled_messages SET status = 'sent', sent_message_id = ?, updated_at = ?, "
          "claimed_by = NULL, claimed_at = NULL WHERE id = ? AND status = 'sending'">>),
    mongoose_rdbms:prepare(sched_mark_failed, T, [error, updated_at, id],
        <<"UPDATE scheduled_messages SET status = 'failed', error = ?, updated_at = ?, "
          "claimed_by = NULL, claimed_at = NULL WHERE id = ? AND status = 'sending'">>),
    mongoose_rdbms:prepare(sched_retry_later, T, [send_at, error, updated_at, id],
        <<"UPDATE scheduled_messages SET status = 'pending', send_at = ?, attempts = attempts + 1, "
          "error = ?, updated_at = ?, claimed_by = NULL, claimed_at = NULL "
          "WHERE id = ? AND status = 'sending'">>),
    %% Bounded by a limit so one pass never holds a long lock; the ticker asks
    %% again until a pass comes back short. MySQL forbids selecting from the
    %% target table inside DELETE, so use DELETE ... LIMIT there.
    PurgeSQL = case mongoose_rdbms:db_engine(HostType) of
                   mysql ->
                       <<"DELETE FROM scheduled_messages "
                         "WHERE status = 'sent' AND updated_at < ? LIMIT ?">>;
                   _ ->
                       <<"DELETE FROM scheduled_messages WHERE id IN ("
                         "SELECT id FROM scheduled_messages WHERE status = 'sent' AND updated_at < ? LIMIT ?)">>
               end,
    mongoose_rdbms:prepare(sched_purge_finished, T, [updated_at, limit], PurgeSQL),
    ok.

updated({updated, 0}) -> not_found;
updated({updated, _}) -> ok.

to_map({Id, User, Conv, At, Stanza, Status, Attempts, Error}) ->
    #{id => Id, user_jid => User, conversation => Conv, send_at => to_integer(At),
      stanza => Stanza, status => Status, attempts => to_integer(Attempts),
      error => null_to_undefined(Error)}.

to_integer(N) when is_integer(N) -> N;
to_integer(B) when is_binary(B) -> binary_to_integer(B).

null_to_undefined(null) -> undefined;
null_to_undefined(V) -> V.

now_ms() -> erlang:system_time(millisecond).
