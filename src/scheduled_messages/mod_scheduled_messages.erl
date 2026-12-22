%%%-------------------------------------------------------------------
%%% @doc Scheduled messages -- "send this at 09:00 tomorrow".
%%%
%%% Server-side, because a client timer dies with the app: the message
%%% must leave at the chosen time whether the phone is on or not. The
%%% client only creates, lists, reschedules and cancels; the server keeps
%%% one queue in the backend and a small supervision tree per host type
%%% carries out what is due:
%%%
%%%   mod_scheduled_messages_sup (one_for_one)
%%%     |- mod_scheduled_messages_ticker   one per node: every `tick_ms'
%%%     |                                  claims due rows (atomically, so
%%%     |                                  two nodes never send the same
%%%     |                                  message) and hands them out
%%%     `- mod_scheduled_messages_worker   `workers' gen_servers; a row goes
%%%                                        to the worker hashed from
%%%                                        {user, conversation}, so two
%%%                                        messages for the same chat leave
%%%                                        in order while chats proceed in
%%%                                        parallel
%%%
%%% Dispatch goes through mongoose_stanza_api:send_stanza/3, i.e. the full
%%% user_send_packet hook chain with a synthetic c2s: MAM, inbox, carbons
%%% to the sender's other devices and pushes see it exactly as a message
%%% the user typed. The message gets a fresh id/origin-id and MAM time when
%%% it actually goes out; the scheduled-for time is metadata.
%%%
%%% Private until sent: nothing about a pending schedule reaches the
%%% recipient. The sender's other sessions are kept in step with body-less
%%% headlines (`created' / `updated' / `cancelled' / `sent' / `failed').
%%%
%%% Protocol, all addressed to the server. `at' is epoch milliseconds,
%%% server clock.
%%%
%%%   <iq type="set" id="s1">
%%%     <schedule xmlns="erlang-solutions.com:xmpp:scheduled-messages:0" to="peer|room" at="1788004800000">
%%%       <message><body>Good morning</body></message>
%%%     </schedule>
%%%   </iq>
%%%   <iq type="result" id="s1">
%%%     <scheduled xmlns="erlang-solutions.com:xmpp:scheduled-messages:0" id="SCH" at="..."/>
%%%   </iq>
%%%
%%%   <iq type="set"><reschedule xmlns="erlang-solutions.com:xmpp:scheduled-messages:0" id="SCH" at="..."/></iq>
%%%   <iq type="set"><cancel     xmlns="erlang-solutions.com:xmpp:scheduled-messages:0" id="SCH"/></iq>
%%%   <iq type="set"><send-now   xmlns="erlang-solutions.com:xmpp:scheduled-messages:0" id="SCH"/></iq>
%%%
%%%   <iq type="get"><scheduled xmlns="erlang-solutions.com:xmpp:scheduled-messages:0" jid="..."?/></iq>
%%%   <iq type="result">
%%%     <scheduled xmlns="erlang-solutions.com:xmpp:scheduled-messages:0">
%%%       <item id="SCH" to="..." at="..." status="pending"><message>...</message></item>
%%%     </scheduled>
%%%   </iq>
%%%
%%%   --- sync to the sender's other sessions ---
%%%   <message type="headline"><scheduled-event xmlns="erlang-solutions.com:xmpp:scheduled-messages:0"
%%%       action="created|updated|cancelled|sent|failed" id="SCH" to="..." at="..."
%%%       message-id="..."? reason="..."?/></message>
%%%
%%% Whether the user may send to the target is decided by privacy lists
%%% (mod_privacy / mod_blocking), both at creation and again right before
%%% dispatch: a block made after scheduling stops the message.
%%% @end
%%%----------------------------------------------------------------------
-module(mod_scheduled_messages).
-behaviour(gen_mod).
-behaviour(mongoose_module_metrics).

-include("jlib.hrl").
-include("mongoose.hrl").
-include("mongoose_ns.hrl").
-include("mongoose_config_spec.hrl").

-export([start/2, stop/1, hooks/1, supported_features/0, config_spec/0]).
-export([user_send_iq/3, remove_user/3]).
%% For the worker, and handle_iq/3 for the tests: everything below the hook
%% is a pure function of the IQ and the backend.
-export([push_event/4, item_el/1, allowed/3, handle_iq/3]).

-ignore_xref([user_send_iq/3, remove_user/3, push_event/4, item_el/1, allowed/3, handle_iq/3]).

-define(MIN_LEAD_MS, 60_000).
-define(MAX_LEAD_MS, 366 * 24 * 60 * 60 * 1000).
-define(MAX_STANZA_BYTES, 65_536).

%%%----------------------------------------------------------------------
%%% gen_mod
%%%----------------------------------------------------------------------

-spec start(mongooseim:host_type(), gen_mod:module_opts()) -> ok.
start(HostType, Opts) ->
    mod_scheduled_messages_backend:init(HostType, Opts),
    Proc = sup_name(HostType),
    ChildSpec = {Proc,
                 {mod_scheduled_messages_sup, start_link, [HostType, Opts]},
                 permanent, infinity, supervisor, [mod_scheduled_messages_sup]},
    {ok, _} = ejabberd_sup:start_child(ChildSpec),
    ok.

-spec stop(mongooseim:host_type()) -> ok.
stop(HostType) ->
    ejabberd_sup:stop_child(sup_name(HostType)).

sup_name(HostType) ->
    gen_mod:get_module_proc(HostType, mod_scheduled_messages_sup).

-spec hooks(mongooseim:host_type()) -> gen_hook:hook_list().
hooks(HostType) ->
    [{user_send_iq, HostType, fun ?MODULE:user_send_iq/3, #{}, 50},
     {remove_user, HostType, fun ?MODULE:remove_user/3, #{}, 50}].

-spec supported_features() -> [atom()].
supported_features() -> [dynamic_domains].

-spec config_spec() -> mongoose_config_spec:config_section().
config_spec() ->
    #section{
       items = #{<<"backend">> => #option{type = atom,
                                          validate = {module, mod_scheduled_messages}},
                 %% How often each node looks for due rows. Minute-level UX
                 %% needs nothing finer; one indexed query per tick.
                 <<"tick_ms">> => #option{type = integer, validate = positive},
                 %% Dispatch workers per node. Each send runs the whole
                 %% user_send_packet chain (MAM, inbox, pushes), so a
                 %% 09:00 burst must not queue behind one slow row.
                 <<"workers">> => #option{type = integer, validate = positive},
                 %% Rows per claim. A tick keeps claiming while batches come
                 %% back full, so this bounds one query, not one tick.
                 <<"batch_size">> => #option{type = integer, validate = positive},
                 <<"max_pending_per_user">> => #option{type = integer, validate = positive},
                 %% How long a sent row is kept before the ticker deletes it.
                 <<"retention_days">> => #option{type = integer, validate = positive}},
       defaults = #{<<"backend">> => rdbms,
                    <<"tick_ms">> => 5000,
                    <<"workers">> => 8,
                    <<"batch_size">> => 200,
                    <<"max_pending_per_user">> => 200,
                    <<"retention_days">> => 90}
      }.

%%%----------------------------------------------------------------------
%%% IQ handling
%%%----------------------------------------------------------------------

-spec user_send_iq(mongoose_acc:t(), mongoose_c2s_hooks:params(), gen_hook:extra()) ->
    mongoose_c2s_hooks:result().
user_send_iq(Acc, _, #{host_type := HostType}) ->
    case mongoose_iq:info(Acc) of
        {#iq{xmlns = ?NS_ESL_SCHEDULED_MESSAGES} = IQ, Acc1} ->
            FromJid = mongoose_acc:from_jid(Acc1),
            ToJid = mongoose_acc:to_jid(Acc1),
            Reply = handle_iq(HostType, FromJid, IQ),
            mongoose_router:route(mongoose_acc:update(ToJid, FromJid, jlib:iq_to_xml(Reply), Acc1)),
            {stop, Acc1};
        _ ->
            {ok, Acc}
    end.

-spec handle_iq(mongooseim:host_type(), jid:jid(), jlib:iq()) -> jlib:iq().
handle_iq(HostType, FromJid, #iq{type = set, sub_el = SubEl} = IQ) ->
    case SubEl#xmlel.name of
        <<"schedule">>   -> handle_schedule(HostType, FromJid, IQ);
        <<"reschedule">> -> handle_reschedule(HostType, FromJid, IQ);
        <<"cancel">>     -> handle_cancel(HostType, FromJid, IQ);
        <<"send-now">>   -> handle_send_now(HostType, FromJid, IQ);
        _                -> error_reply(IQ, bad_request)
    end;
handle_iq(HostType, FromJid, #iq{type = get, sub_el = SubEl} = IQ) ->
    case SubEl#xmlel.name of
        <<"scheduled">> -> handle_list(HostType, FromJid, IQ);
        _               -> error_reply(IQ, bad_request)
    end;
handle_iq(_, _, IQ) ->
    error_reply(IQ, not_allowed).

handle_schedule(HostType, FromJid, #iq{sub_el = SubEl} = IQ) ->
    Now = now_ms(),
    User = user_bin(FromJid),
    with_target(SubEl, IQ, fun(ToJid, ToBin) ->
        case validate_schedule(HostType, FromJid, ToJid, User, SubEl, Now) of
            {ok, At, Children} ->
                insert_schedule(HostType, FromJid, User, ToBin, At, Children, Now, IQ);
            {error, Reason} ->
                error_reply(IQ, Reason)
        end
    end).

validate_schedule(HostType, FromJid, ToJid, User, SubEl, Now) ->
    case {parse_at(SubEl, Now), message_children(SubEl)} of
        {error, _} ->
            {error, bad_request};
        {_, {error, Why}} ->
            {error, Why};
        {At, {ok, Children}} ->
            check_schedule_allowed(HostType, FromJid, ToJid, User, At, Children)
    end.

check_schedule_allowed(HostType, FromJid, ToJid, User, At, Children) ->
    case mod_scheduled_messages_backend:count_pending(HostType, User)
         >= max_pending(HostType) of
        true ->
            {error, resource_constraint};
        false ->
            case allowed(HostType, FromJid, ToJid) of
                false -> {error, forbidden};
                true -> {ok, At, Children}
            end
    end.

insert_schedule(HostType, FromJid, User, ToBin, At, Children, Now, IQ) ->
    Id = mongoose_bin:gen_from_crypto(),
    Row = #{id => Id, user_jid => User,
            conversation => ToBin, send_at => At,
            stanza => serialise(Children), created_at => Now},
    ok = mod_scheduled_messages_backend:insert(HostType, Row),
    push_event(FromJid, <<"created">>,
               #{<<"id">> => Id, <<"to">> => ToBin,
                 <<"at">> => integer_to_binary(At)},
               FromJid#jid.lresource),
    IQ#iq{type = result,
          sub_el = [#xmlel{name = <<"scheduled">>,
                           attrs = #{<<"xmlns">> => ?NS_ESL_SCHEDULED_MESSAGES,
                                     <<"id">> => Id,
                                     <<"at">> => integer_to_binary(At)},
                           children = []}]}.

handle_reschedule(HostType, FromJid, #iq{sub_el = SubEl} = IQ) ->
    with_own_pending(HostType, FromJid, SubEl, IQ, fun(#{id := Id, conversation := To}) ->
        case parse_at(SubEl, now_ms()) of
            error ->
                error_reply(IQ, bad_request);
            At ->
                case mod_scheduled_messages_backend:reschedule(
                       HostType, user_bin(FromJid), Id, At) of
                    not_found ->
                        vanished(<<"reschedule">>, FromJid, Id),
                        error_reply(IQ, item_not_found);
                    ok ->
                        push_event(FromJid, <<"updated">>,
                                   #{<<"id">> => Id, <<"to">> => To,
                                     <<"at">> => integer_to_binary(At)},
                                   FromJid#jid.lresource),
                        IQ#iq{type = result, sub_el = []}
                end
        end
    end).

%% A failed message can be cancelled too: that is how it is dismissed. Failed
%% rows are listed and never purged, so without this they stayed forever.
handle_cancel(HostType, FromJid, #iq{sub_el = SubEl} = IQ) ->
    with_own(HostType, FromJid, SubEl, IQ, [<<"pending">>, <<"failed">>],
             fun(#{id := Id, conversation := To}) ->
        case mod_scheduled_messages_backend:delete(HostType, user_bin(FromJid), Id) of
            not_found ->
                vanished(<<"cancel">>, FromJid, Id),
                error_reply(IQ, item_not_found);
            ok ->
                push_event(FromJid, <<"cancelled">>, #{<<"id">> => Id, <<"to">> => To},
                           FromJid#jid.lresource),
                IQ#iq{type = result, sub_el = []}
        end
    end).

%% "Send now" is a reschedule to the present: the ticker picks it up on
%% its next pass, through the same path as every other row, so there is
%% exactly one way a scheduled message leaves.
handle_send_now(HostType, FromJid, #iq{sub_el = SubEl} = IQ) ->
    with_own_pending(HostType, FromJid, SubEl, IQ, fun(#{id := Id, conversation := To}) ->
        Now = now_ms(),
        case mod_scheduled_messages_backend:reschedule(
               HostType, user_bin(FromJid), Id, Now) of
            not_found ->
                vanished(<<"send-now">>, FromJid, Id),
                error_reply(IQ, item_not_found);
            ok ->
                push_event(FromJid, <<"updated">>,
                           #{<<"id">> => Id, <<"to">> => To,
                             <<"at">> => integer_to_binary(Now)},
                           FromJid#jid.lresource),
                IQ#iq{type = result, sub_el = []}
        end
    end).

%% The row was pending when `with_own_pending' read it a moment ago and is
%% not pending now: the ticker claimed it in between. Logged because if it
%% turns up often it is not a race, it is a bug.
vanished(Op, FromJid, Id) ->
    ?LOG_WARNING(#{what => scheduled_message_vanished_before_write,
                   operation => Op, row_id => Id,
                   user => jid:to_binary(jid:to_bare(FromJid))}).

handle_list(HostType, FromJid, #iq{sub_el = SubEl} = IQ) ->
    Conversation =
        case exml_query:attr(SubEl, <<"jid">>, undefined) of
            undefined -> all;
            Bin -> case jid:from_binary(Bin) of
                       error -> error;
                       Jid -> jid:to_binary(jid:to_bare(Jid))
                   end
        end,
    case Conversation of
        error ->
            error_reply(IQ, bad_request);
        _ ->
            Rows = mod_scheduled_messages_backend:list(HostType, user_bin(FromJid), Conversation),
            Attrs0 = #{<<"xmlns">> => ?NS_ESL_SCHEDULED_MESSAGES},
            Attrs = case Conversation of all -> Attrs0; _ -> Attrs0#{<<"jid">> => Conversation} end,
            IQ#iq{type = result,
                  sub_el = [#xmlel{name = <<"scheduled">>, attrs = Attrs,
                                   children = [item_el(R) || R <- Rows]}]}
    end.

%% @doc One `<item/>' of the list.
-spec item_el(map()) -> exml:element().
item_el(#{id := Id, conversation := To, send_at := At, status := Status, stanza := Stanza} = Row) ->
    Attrs = #{<<"id">> => Id, <<"to">> => To, <<"at">> => integer_to_binary(At),
              <<"status">> => Status},
    #xmlel{name = <<"item">>,
           %% Why a failed one did not go out: the live `failed' event said so,
           %% but a reopened list could otherwise only show "failed".
           attrs = case {Status, maps:get(error, Row, undefined)} of
                       {<<"failed">>, Reason} when is_binary(Reason), Reason =/= <<>> ->
                           Attrs#{<<"reason">> => Reason};
                       _ ->
                           Attrs
                   end,
           children = [#xmlel{name = <<"message">>, attrs = #{}, children = deserialise(Stanza)}]}.

%%%----------------------------------------------------------------------
%%% Account removal
%%%----------------------------------------------------------------------

-spec remove_user(mongoose_acc:t(), #{jid := jid:jid()}, gen_hook:extra()) ->
    {ok, mongoose_acc:t()}.
remove_user(Acc, #{jid := Jid}, #{host_type := HostType}) ->
    ok = mod_scheduled_messages_backend:delete_all(HostType, user_bin(Jid)),
    {ok, Acc}.

%%%----------------------------------------------------------------------
%%% Sync to the sender's sessions
%%%----------------------------------------------------------------------

%% A body-less headline: mod_inbox ignores it, the pushers route it down
%% their silent branch, MAM does not archive it. `SkipResource' is the
%% session that issued the IQ (it already knows) or `all'.
-spec push_event(jid:jid(), binary(), #{binary() => binary()}, binary() | all) -> ok.
push_event(UserJid, Action, Attrs, SkipResource) ->
    BareJid = jid:to_bare(UserJid),
    Event = #xmlel{name = <<"scheduled-event">>,
                   attrs = Attrs#{<<"xmlns">> => ?NS_ESL_SCHEDULED_MESSAGES, <<"action">> => Action},
                   children = []},
    lists:foreach(
      fun(Resource) when Resource =:= SkipResource -> ok;
         (Resource) ->
              TargetJid = jid:replace_resource(BareJid, Resource),
              Stanza0 = #xmlel{name = <<"message">>,
                               attrs = #{<<"type">> => <<"headline">>,
                                         <<"id">> => mongoose_bin:gen_from_crypto()},
                               children = [Event]},
              Stanza = jlib:replace_from_to(BareJid, TargetJid, Stanza0),
              mongoose_router:route(mongoose_acc:new(BareJid, TargetJid, Stanza, ?LOCATION))
      end, ejabberd_sm:get_user_resources(BareJid)).

%%%----------------------------------------------------------------------
%%% Helpers
%%%----------------------------------------------------------------------

%% @doc May `From' send to `To'? Asked at creation (so the user is told
%% immediately) and again right before dispatch (state may have changed).
%% The same privacy-list checks a typed message goes through: the sender's
%% list outbound, then the recipient's list inbound (what mod_blocking and
%% mod_privacy maintain). With neither module loaded, the lists are empty
%% and everything is allowed.
-spec allowed(mongooseim:host_type(), jid:jid(), jid:jid()) -> boolean().
allowed(HostType, From, To0) ->
    To = jid:to_bare(To0),
    Msg = #xmlel{name = <<"message">>, attrs = #{<<"type">> => <<"chat">>}},
    privacy_allows(HostType, From, From, To, out, Msg)
        andalso case mongoose_domain_api:get_domain_host_type(To#jid.lserver) of
                    {ok, ToHostType} -> privacy_allows(ToHostType, To, From, To, in, Msg);
                    {error, not_found} -> true %% not ours: the remote server decides
                end.

privacy_allows(HostType, Owner, From, To, Dir, Msg) ->
    Acc = mongoose_acc:new(#{location => ?LOCATION, host_type => HostType,
                             lserver => Owner#jid.lserver, from_jid => From,
                             to_jid => To, element => Msg}),
    List = mongoose_hooks:privacy_get_user_list(HostType, Owner),
    {Res, _} = mongoose_privacy:privacy_check_packet(Acc, Owner, List, From, To, Dir),
    Res =:= allow.

with_target(SubEl, IQ, Fun) ->
    case jid:from_binary(exml_query:attr(SubEl, <<"to">>, <<>>)) of
        error -> error_reply(IQ, bad_request);
        #jid{luser = <<>>} -> error_reply(IQ, bad_request);
        ToJid -> Fun(jid:to_bare(ToJid), jid:to_binary(jid:to_bare(ToJid)))
    end.

%% The row must exist, be the caller's, and still be pending -- a message
%% already on its way out cannot be cancelled or moved.
with_own_pending(HostType, FromJid, SubEl, IQ, Fun) ->
    with_own(HostType, FromJid, SubEl, IQ, [<<"pending">>], Fun).

with_own(HostType, FromJid, SubEl, IQ, Statuses, Fun) ->
    case exml_query:attr(SubEl, <<"id">>, <<>>) of
        <<>> ->
            error_reply(IQ, bad_request);
        Id ->
            case mod_scheduled_messages_backend:get(HostType, user_bin(FromJid), Id) of
                {ok, #{status := Status} = Row} ->
                    case lists:member(Status, Statuses) of
                        true -> Fun(Row);
                        false -> error_reply(IQ, conflict)
                    end;
                not_found -> error_reply(IQ, item_not_found)
            end
    end.

%% Less than a minute ahead means "now": stored with `send_at = now' so
%% the ticker sends it on its next pass. More than a year ahead is a typo.
parse_at(SubEl, Now) ->
    case binary_to_int(exml_query:attr(SubEl, <<"at">>, <<>>)) of
        error -> error;
        At when At > Now + ?MAX_LEAD_MS -> error;
        At when At < Now + ?MIN_LEAD_MS -> Now;
        At -> At
    end.

message_children(SubEl) ->
    case exml_query:path(SubEl, [{element, <<"message">>}]) of
        undefined ->
            {error, bad_request};
        #xmlel{children = Children} ->
            Elems = [C || #xmlel{} = C <- Children],
            case Elems of
                [] -> {error, bad_request};
                _ ->
                    case byte_size(serialise(Elems)) > ?MAX_STANZA_BYTES of
                        true -> {error, not_acceptable};
                        false -> {ok, Elems}
                    end
            end
    end.

serialise(Children) ->
    iolist_to_binary([exml:to_binary(C) || C <- Children]).

deserialise(Bin) ->
    case exml:parse(<<"<m>", Bin/binary, "</m>">>) of
        {ok, #xmlel{children = Children}} -> [C || #xmlel{} = C <- Children];
        _ -> []
    end.

user_bin(Jid) ->
    jid:to_binary(jid:to_bare(jid:to_lower(Jid))).

max_pending(HostType) ->
    gen_mod:get_module_opt(HostType, ?MODULE, max_pending_per_user).

now_ms() ->
    erlang:system_time(millisecond).

binary_to_int(Bin) ->
    try binary_to_integer(Bin) catch _:_ -> error end.

error_reply(#iq{sub_el = SubEl} = IQ, Reason) ->
    IQ#iq{type = error, sub_el = [SubEl, make_error(Reason)]}.

make_error(bad_request)         -> mongoose_xmpp_errors:bad_request();
make_error(not_acceptable)      -> mongoose_xmpp_errors:not_acceptable();
make_error(not_allowed)         -> mongoose_xmpp_errors:not_allowed();
make_error(forbidden)           -> mongoose_xmpp_errors:forbidden();
make_error(conflict)            -> mongoose_xmpp_errors:conflict();
make_error(item_not_found)      -> mongoose_xmpp_errors:item_not_found();
make_error(resource_constraint) -> mongoose_xmpp_errors:resource_constraint().
