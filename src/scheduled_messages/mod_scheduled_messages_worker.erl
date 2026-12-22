%%%-------------------------------------------------------------------
%%% @doc Carries out one claimed row. Rows for the same {user, conversation}
%%% always land on the same worker (the ticker hashes them), which is the
%%% one ordering guarantee that matters: two messages a user scheduled
%%% for the same chat at 09:00 and 09:01 leave in that order.
%%%
%%% A row is sent with mongoose_stanza_api:send_stanza/3, the full
%%% user_send_packet chain with a synthetic c2s, so MAM, inbox, carbons,
%%% pushes and every other hook treat it as a message the user typed.
%%% @end
%%%----------------------------------------------------------------------
-module(mod_scheduled_messages_worker).
-behaviour(gen_server).

-include("jlib.hrl").
-include("mongoose.hrl").

-export([start_link/2, name/2, dispatch/3]).
-export([init/1, handle_call/3, handle_cast/2]).
-ignore_xref([start_link/2]).

-define(NS_STANZA_ID, <<"urn:xmpp:sid:0">>).
-define(MAX_ATTEMPTS, 3).
-define(RETRY_AFTER_MS, 30_000).
%% Lag beyond this is worth a line in the log: the pool is too small or a
%% node is wedged.
-define(LAG_WARN_MS, 30_000).

-spec name(mongooseim:host_type(), pos_integer()) -> atom().
name(HostType, Index) ->
    Base = list_to_atom("mod_scheduled_messages_worker_" ++ integer_to_list(Index)),
    gen_mod:get_module_proc(HostType, Base).

-spec start_link(mongooseim:host_type(), pos_integer()) -> {ok, pid()} | {error, term()}.
start_link(HostType, Index) ->
    gen_server:start_link({local, name(HostType, Index)}, ?MODULE, HostType, []).

-spec dispatch(mongooseim:host_type(), pos_integer(), map()) -> ok.
dispatch(HostType, Index, Row) ->
    gen_server:cast(name(HostType, Index), {dispatch, Row}).

init(HostType) ->
    {ok, HostType}.

handle_call(_, _, HostType) ->
    {reply, ignored, HostType}.

handle_cast({dispatch, Row}, HostType) ->
    try
        case still_claimed(HostType, Row) of
            true -> carry_out(HostType, Row);
            false -> ?LOG_INFO(#{what => scheduled_row_claim_lost, row_id => maps:get(id, Row)})
        end
    catch
        Class:Reason:Stack ->
            ?LOG_WARNING(#{what => scheduled_row_crashed, row_id => maps:get(id, Row),
                           class => Class, reason => Reason, stacktrace => Stack}),
            retry_or_fail(HostType, Row, <<"internal-error">>)
    end,
    {noreply, HostType};
handle_cast(_, HostType) ->
    {noreply, HostType}.

%% A row that sat in this queue past the stale window was put back and
%% claimed again, so another copy of it is on its way (or already sent).
%% Only the copy holding the current claim may act.
still_claimed(HostType, #{id := Id, claimed_by := Node, claimed_at := ClaimedAt}) ->
    mod_scheduled_messages_backend:take(HostType, Id, Node, ClaimedAt) =:= ok.

carry_out(HostType, #{id := Id, send_at := At} = Row) ->
    Now = erlang:system_time(millisecond),
    case Now - At > ?LAG_WARN_MS of
        true -> ?LOG_WARNING(#{what => scheduled_row_late, row_id => Id, lag_ms => Now - At});
        false -> ok
    end,
    send(HostType, Row).

send(HostType, #{id := Id, user_jid := UserBin, conversation := ToBin,
                 send_at := At, stanza := StanzaBin} = Row) ->
    UserJid = jid:from_binary(UserBin),
    ToJid = jid:from_binary(ToBin),
    case mod_scheduled_messages:allowed(HostType, UserJid, ToJid) of
        false ->
            %% No longer allowed to send there. Final, and the sender is told why.
            fail(HostType, Row, <<"not-allowed">>);
        true ->
            MessageId = mongoose_bin:gen_from_crypto(),
            Stanza = build_message(UserBin, ToBin, MessageId, StanzaBin),
            case mongoose_stanza_api:send_stanza(UserJid, Stanza, admin_api) of
                {ok, _} ->
                    ok = mod_scheduled_messages_backend:mark_sent(HostType, Id, MessageId),
                    mod_scheduled_messages:push_event(
                      UserJid, <<"sent">>,
                      #{<<"id">> => Id, <<"to">> => ToBin,
                        <<"at">> => integer_to_binary(At),
                        <<"message-id">> => MessageId}, all);
                {Error, _} ->
                    retry_or_fail(HostType, Row, atom_to_binary(Error, utf8))
            end
    end.

%% The stored children plus a fresh identity: the origin-id must be the id
%% the message actually goes out with, not one minted at scheduling.
build_message(FromBin, ToBin, MessageId, StanzaBin) ->
    Children0 = case exml:parse(<<"<m>", StanzaBin/binary, "</m>">>) of
                    {ok, #xmlel{children = Cs}} -> [C || #xmlel{} = C <- Cs];
                    _ -> []
                end,
    Children = [C || #xmlel{name = N} = C <- Children0,
                     N =/= <<"origin-id">>, N =/= <<"stanza-id">>],
    OriginId = #xmlel{name = <<"origin-id">>,
                      attrs = #{<<"xmlns">> => ?NS_STANZA_ID, <<"id">> => MessageId},
                      children = []},
    #xmlel{name = <<"message">>,
           attrs = #{<<"from">> => FromBin, <<"to">> => ToBin,
                     <<"type">> => stanza_type(ToBin), <<"id">> => MessageId},
           children = Children ++ [OriginId]}.

%% A room only accepts groupchat; everything else is chat.
stanza_type(ToBin) ->
    case binary:match(ToBin, <<"@muclight.">>) =/= nomatch
         orelse binary:match(ToBin, <<"@conference">>) =/= nomatch
         orelse binary:match(ToBin, <<"@muc">>) =/= nomatch of
        true -> <<"groupchat">>;
        false -> <<"chat">>
    end.

%%%----------------------------------------------------------------------
%%% Failure
%%%----------------------------------------------------------------------

retry_or_fail(HostType, #{attempts := Attempts} = Row, Reason) when Attempts + 1 < ?MAX_ATTEMPTS ->
    Next = erlang:system_time(millisecond) + ?RETRY_AFTER_MS,
    ok = mod_scheduled_messages_backend:retry_later(HostType, maps:get(id, Row), Next, Reason);
retry_or_fail(HostType, Row, Reason) ->
    fail(HostType, Row, Reason).

%% A failed message tells its sender why.
fail(HostType, #{id := Id, user_jid := UserBin, conversation := ToBin, send_at := At}, Reason) ->
    ok = mod_scheduled_messages_backend:mark_failed(HostType, Id, Reason),
    mod_scheduled_messages:push_event(
      jid:from_binary(UserBin), <<"failed">>,
      #{<<"id">> => Id, <<"to">> => ToBin, <<"at">> => integer_to_binary(At),
        <<"reason">> => Reason}, all).
