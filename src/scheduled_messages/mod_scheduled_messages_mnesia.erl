%%%-------------------------------------------------------------------
%%% @doc Mnesia backend for {@link mod_scheduled_messages}, so the module
%%% runs on a default node with no SQL database.
%%%
%%% One `set' table keyed by the row id, indexed on `user_jid' (what a
%%% client reaches) and `status'. A claim is one transaction that selects
%%% the due rows with a write lock and flips them to `sending', so two
%%% clustered nodes ticking at once never hand out the same row: Mnesia
%%% serialises them, where RDBMS uses SKIP LOCKED.
%%%
%%% The due and stale scans walk the table. That is fine for the volumes a
%%% Mnesia deployment carries; large installations should use rdbms.
%%% @end
%%%----------------------------------------------------------------------
-module(mod_scheduled_messages_mnesia).
-behaviour(mod_scheduled_messages_backend).

-include_lib("stdlib/include/ms_transform.hrl").

-export([init/2,
         insert/2, get/3, list/3, count_pending/2, reschedule/4, delete/3, delete_all/2,
         claim_due/4, take/4, release_stale/2, mark_sent/3, mark_failed/3,
         retry_later/4, purge_finished/3]).

-record(scheduled_message, {id :: binary(),
                            host_type :: mongooseim:host_type(),
                            user_jid :: binary(),
                            conversation :: binary(),
                            send_at :: integer(),
                            stanza :: binary(),
                            status :: binary(),
                            attempts = 0 :: non_neg_integer(),
                            error :: binary() | undefined,
                            sent_message_id :: binary() | undefined,
                            claimed_by :: binary() | undefined,
                            claimed_at :: integer() | undefined,
                            created_at :: integer(),
                            updated_at :: integer()}).

-define(TAB, scheduled_message).
-define(OPEN, [<<"pending">>, <<"sending">>, <<"failed">>]).

-spec init(mongooseim:host_type(), gen_mod:module_opts()) -> ok.
init(_, _) ->
    mongoose_mnesia:create_table(?TAB,
        [{disc_copies, [node()]}, {type, set},
         {attributes, record_info(fields, scheduled_message)},
         {index, [user_jid, status]}]),
    ok.

%%%----------------------------------------------------------------------
%%% What a client reaches: always scoped to the owning user
%%%----------------------------------------------------------------------

-spec insert(mongooseim:host_type(), map()) -> ok.
insert(HostType, #{id := Id, user_jid := User, conversation := Conv,
                   send_at := At, stanza := Stanza, created_at := Now}) ->
    Row = #scheduled_message{id = Id, host_type = HostType, user_jid = User,
                             conversation = Conv, send_at = At, stanza = Stanza,
                             status = <<"pending">>, created_at = Now, updated_at = Now},
    transaction(fun() -> mnesia:write(Row) end).

-spec get(mongooseim:host_type(), binary(), binary()) ->
    {ok, mod_scheduled_messages_backend:row()} | not_found.
get(_, User, Id) ->
    case mnesia:dirty_read(?TAB, Id) of
        [#scheduled_message{user_jid = User} = R] -> {ok, to_map(R)};
        _ -> not_found
    end.

-spec list(mongooseim:host_type(), binary(), binary() | all) ->
    [mod_scheduled_messages_backend:row()].
list(_, User, Scope) ->
    Open = [R || #scheduled_message{status = S, conversation = C} = R <- user_rows(User),
                 lists:member(S, ?OPEN),
                 Scope =:= all orelse C =:= Scope],
    [to_map(R) || R <- lists:keysort(#scheduled_message.send_at, Open)].

-spec count_pending(mongooseim:host_type(), binary()) -> non_neg_integer().
count_pending(_, User) ->
    length([R || #scheduled_message{status = <<"pending">>} = R <- user_rows(User)]).

%% `not_found' when the row is gone, not the user's, or no longer pending:
%% the same contract as the RDBMS guard on `status = 'pending''.
-spec reschedule(mongooseim:host_type(), binary(), binary(), integer()) -> ok | not_found.
reschedule(_, User, Id, At) ->
    transaction(fun() ->
        case mnesia:wread({?TAB, Id}) of
            [#scheduled_message{user_jid = User, status = <<"pending">>} = R] ->
                mnesia:write(R#scheduled_message{send_at = At, updated_at = now_ms(),
                                                 error = undefined});
            _ ->
                not_found
        end
    end).

-spec delete(mongooseim:host_type(), binary(), binary()) -> ok | not_found.
delete(_, User, Id) ->
    transaction(fun() ->
        case mnesia:wread({?TAB, Id}) of
            [#scheduled_message{user_jid = User, status = S}]
              when S =:= <<"pending">>; S =:= <<"failed">> ->
                mnesia:delete({?TAB, Id});
            _ ->
                not_found
        end
    end).

-spec delete_all(mongooseim:host_type(), binary()) -> ok.
delete_all(_, User) ->
    transaction(fun() ->
        Rows = mnesia:index_read(?TAB, User, #scheduled_message.user_jid),
        lists:foreach(fun(#scheduled_message{id = Id}) -> mnesia:delete({?TAB, Id}) end, Rows)
    end).

%%%----------------------------------------------------------------------
%%% The queue
%%%----------------------------------------------------------------------

-spec claim_due(mongooseim:host_type(), binary(), integer(), pos_integer()) ->
    [mod_scheduled_messages_backend:row()].
claim_due(HostType, Node, Now, Limit) ->
    MS = ets:fun2ms(fun(#scheduled_message{host_type = HT, status = <<"pending">>,
                                           send_at = SendAt} = R)
                          when HT =:= HostType, SendAt =< Now -> R end),
    Claimed = transaction(fun() ->
        Due = lists:sublist(lists:keysort(#scheduled_message.send_at,
                                          mnesia:select(?TAB, MS, write)), Limit),
        lists:map(fun(R) ->
            C = R#scheduled_message{status = <<"sending">>, claimed_by = Node,
                                    claimed_at = Now},
            ok = mnesia:write(C),
            C
        end, Due)
    end),
    %% Same shape the RDBMS backend hands out: take/4 checks the claim.
    [(to_map(R))#{claimed_by => Node, claimed_at => Now} || R <- Claimed].

-spec take(mongooseim:host_type(), binary(), binary(), integer()) -> ok | not_found.
take(_, Id, Node, ClaimedAt) ->
    transaction(fun() ->
        case mnesia:wread({?TAB, Id}) of
            [#scheduled_message{status = <<"sending">>, claimed_by = Node,
                                claimed_at = ClaimedAt} = R] ->
                mnesia:write(R#scheduled_message{claimed_at = now_ms()});
            _ ->
                not_found
        end
    end).

-spec release_stale(mongooseim:host_type(), integer()) -> ok.
release_stale(_, Cutoff) ->
    MS = ets:fun2ms(fun(#scheduled_message{status = <<"sending">>,
                                           claimed_at = ClaimedAt} = R)
                          when ClaimedAt < Cutoff -> R end),
    transaction(fun() ->
        lists:foreach(
          fun(R) ->
                  mnesia:write(R#scheduled_message{status = <<"pending">>,
                                                   claimed_by = undefined,
                                                   claimed_at = undefined})
          end, mnesia:select(?TAB, MS, write))
    end).

-spec mark_sent(mongooseim:host_type(), binary(), binary()) -> ok.
mark_sent(_, Id, MessageId) ->
    update_sending(Id, fun(R) ->
        R#scheduled_message{status = <<"sent">>, sent_message_id = MessageId}
    end).

-spec mark_failed(mongooseim:host_type(), binary(), binary()) -> ok.
mark_failed(_, Id, Reason) ->
    update_sending(Id, fun(R) ->
        R#scheduled_message{status = <<"failed">>, error = Reason}
    end).

-spec retry_later(mongooseim:host_type(), binary(), integer(), binary()) -> ok.
retry_later(_, Id, NextAt, Reason) ->
    update_sending(Id, fun(#scheduled_message{attempts = N} = R) ->
        R#scheduled_message{status = <<"pending">>, send_at = NextAt,
                            attempts = N + 1, error = Reason}
    end).

-spec purge_finished(mongooseim:host_type(), integer(), pos_integer()) -> non_neg_integer().
purge_finished(_, Cutoff, Limit) ->
    MS = ets:fun2ms(fun(#scheduled_message{status = <<"sent">>,
                                           updated_at = UpdatedAt} = R)
                          when UpdatedAt < Cutoff -> R end),
    transaction(fun() ->
        Gone = lists:sublist(mnesia:select(?TAB, MS, write), Limit),
        lists:foreach(fun(#scheduled_message{id = Id}) -> mnesia:delete({?TAB, Id}) end, Gone),
        length(Gone)
    end).

%%%----------------------------------------------------------------------
%%% Helpers
%%%----------------------------------------------------------------------

%% Only a row still in `sending' is finished; anything else was released
%% (and maybe claimed again) meanwhile and is not ours to touch.
update_sending(Id, Fun) ->
    transaction(fun() ->
        case mnesia:wread({?TAB, Id}) of
            [#scheduled_message{status = <<"sending">>} = R] ->
                R1 = Fun(R),
                mnesia:write(R1#scheduled_message{updated_at = now_ms(),
                                                  claimed_by = undefined,
                                                  claimed_at = undefined});
            _ ->
                ok
        end
    end).

user_rows(User) ->
    mnesia:dirty_index_read(?TAB, User, #scheduled_message.user_jid).

transaction(F) ->
    case mnesia:transaction(F) of
        {atomic, Result} -> Result;
        {aborted, Reason} -> error({scheduled_messages_mnesia_aborted, Reason})
    end.

to_map(#scheduled_message{id = Id, user_jid = User, conversation = Conv, send_at = At,
                          stanza = Stanza, status = Status, attempts = Attempts,
                          error = Error}) ->
    #{id => Id, user_jid => User, conversation => Conv, send_at => At,
      stanza => Stanza, status => Status, attempts => Attempts, error => Error}.

now_ms() -> erlang:system_time(millisecond).
