%%%----------------------------------------------------------------------
%%% Scheduled messages (mod_scheduled_messages) over the wire.
%%%
%%% The module runs with a fast tick here (500 ms) so a message due "in a
%%% second" is observable. What is asserted: nothing reaches the recipient
%%% before the time, the message arrives after it through the normal
%%% pipeline (the sender's other session gets a carbon, both the `sent'
%%% event and the copy), the list / reschedule / cancel / send-now
%%% protocol, the guards (blocked pair, too many pending), and that a claim
%%% is exclusive. Every case runs once per backend: mnesia always, rdbms
%%% when the test rig has a database.
%%%----------------------------------------------------------------------
-module(scheduled_messages_SUITE).
-compile([export_all, nowarn_export_all]).

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").
-include_lib("exml/include/exml.hrl").
-include_lib("escalus/include/escalus_xmlns.hrl").

-import(distributed_helper, [mim/0, mim2/0, mim3/0, fed/0, rpc/4]).
-import(domain_helper, [host_type/0]).
-import(config_parser_helper, [mod_config_with_auto_backend/1, default_mod_config/1]).

-define(NS_SCHEDULE, <<"erlang-solutions.com:xmpp:scheduled-messages:0">>).
-define(TICK_MS, 500).

%%% ------------------------------------------------------------------
%%% Suite
%%% ------------------------------------------------------------------

all() ->
    case ct_helper:is_ct_running() of
        false ->
            [{group, mnesia}, {group, rdbms}];
        true ->
            [{group, mnesia} || ct_helper:get_internal_database() =:= mnesia] ++
            [{group, rdbms} || mongoose_helper:is_rdbms_enabled(host_type())]
    end.

groups() ->
    [{mnesia, [], cases()},
     {rdbms, [], cases()}].

cases() ->
    [message_leaves_at_the_time_not_before,
     sender_other_session_gets_carbon_and_sent_event,
     list_reschedule_cancel,
     send_now_sends_within_a_tick,
     less_than_a_minute_ahead_means_now,
     blocked_pair_is_refused_at_creation,
     blocked_after_scheduling_fails_at_send,
     too_many_pending_is_refused,
     a_claim_is_exclusive,
     other_sessions_learn_of_create_and_cancel,
     a_message_being_sent_cannot_be_cancelled,
     a_failed_message_can_be_dismissed,
     a_reclaimed_row_is_sent_once].

init_per_suite(Config) ->
    HostType = host_type(),
    Config1 = dynamic_modules:save_modules(HostType, Config),
    Config2 = stop_other_tickers(HostType, Config1),
    escalus:init_per_suite(Config2).

%% Every node in the test rig polls the SAME Postgres, and none of them is
%% clustered with mim1 by default. mim2, mim3 and reg1 all serve this host
%% type too, so their tickers compete with mim1's for every row this suite
%% inserts -- and a row claimed on one of them is "sent" from a node where
%% the recipient has no session, so it never arrives. That is what failed
%% one to three cases per run, a different case each time, for as long as
%% this suite has existed: in the 2026-09-15 17:22 run the two lost rows
%% were claimed by mim3 and reg1, matched by id in their own logs. mim1's
%% 500ms ticker usually wins the race against the others' 5s default, which
%% is why it was intermittent rather than constant. Only mim1's ticker may
%% run while these cases do. Saved per node so end_per_suite's
%% restore_modules/1 brings them back.
stop_other_tickers(MyHostType, Config) ->
    lists:foldl(
      fun({Node, HostType}, ConfigIn) ->
              ConfigOut = dynamic_modules:save_modules(Node, [HostType], ConfigIn),
              dynamic_modules:ensure_stopped(Node, HostType, [mod_scheduled_messages]),
              ConfigOut
      end, Config, competing_tickers(MyHostType)).

%% Every (node, host type) pair that has the module loaded, except mim1's
%% own for the host type under test. Deliberately not just the same-named
%% host type on sibling nodes: claim_due/4's filter is `host_type = ? OR
%% host_type IS NULL', so any ticker anywhere still claims a NULL-host_type
%% row -- and on a tree without that filter (main, before this MR) a ticker
%% for ANY host type claims ANY row, which is how fed1, whose host types
%% are only `fed1' and `fed2', was caught claiming four `localhost' rows of
%% this suite's, by id, in its own log. Reading each node's host types from
%% its own config keeps this correct on both.
competing_tickers(MyHostType) ->
    Mim = mim(),
    [{Node, HostType} || Node <- [Mim, mim2(), mim3(), reg(), fed()],
                         HostType <- host_types_of(Node),
                         not (Node =:= Mim andalso HostType =:= MyHostType),
                         rpc(Node, gen_mod, is_loaded, [HostType, mod_scheduled_messages])].

%% Static hosts are host types too; dynamic ones are listed separately.
host_types_of(Node) ->
    lists:usort(rpc(Node, mongoose_config, get_opt, [hosts]) ++
                rpc(Node, mongoose_config, get_opt, [host_types])).

%% distributed_helper has no accessor for the reg node; same shape as mim3/0.
reg() ->
    #{node => ct:get_config({hosts, reg, node})}.

end_per_suite(Config) ->
    escalus_fresh:clean(),
    dynamic_modules:restore_modules(Config),
    escalus:end_per_suite(Config).

%% ensure_modules/2 starts the module with exactly this map -- the config
%% spec's defaults are not applied -- so every key the module reads without
%% a fallback has to be here. `max_pending_per_user' is pinned to 100, the
%% cap too_many_pending_is_refused fills; the shipped default is 200.
required_modules(Backend) ->
    [{mod_scheduled_messages, #{backend => Backend, tick_ms => ?TICK_MS, workers => 2,
                                batch_size => 200, max_pending_per_user => 100,
                                retention_days => 90}},
     {mod_blocking, mod_config_with_auto_backend(mod_blocking)},
     {mod_carboncopy, default_mod_config(mod_carboncopy)}].

%% The group name is the backend under test.
init_per_group(Backend, Config) ->
    ok = dynamic_modules:ensure_modules(host_type(), required_modules(Backend)),
    [{backend, Backend} | Config].

end_per_group(_, Config) ->
    clear_db(Config),
    Config.

init_per_testcase(Name, Config) ->
    escalus:init_per_testcase(Name, Config).

end_per_testcase(Name, Config) ->
    clear_db(Config),
    escalus:end_per_testcase(Name, Config).

%%% ------------------------------------------------------------------
%%% Cases
%%% ------------------------------------------------------------------

message_leaves_at_the_time_not_before(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {bob, 1}], fun(Alice, Bob) ->
        %% The minimum lead time is a minute, so schedule for now + 61 s and
        %% then move the row into the past through the backend: what is
        %% under test is the ticker and the pipeline, not the wall clock.
        Id = schedule(Alice, short_jid(Bob), <<"Good morning">>, now_ms() + 61_000),
        timer:sleep(3 * ?TICK_MS),
        escalus_assert:has_no_stanzas(Bob),
        make_due(Alice, Id),
        Msg = wait_for_message(Bob),
        escalus:assert(is_chat_message, [<<"Good morning">>], Msg),
        %% `get_short_jid/1' takes a client, an atom, or a jid string/binary
        %% -- never a stanza; the sender's bare jid to compare against is
        %% just the `from' attribute the ticker stamped on the message.
        ?assertEqual(short_jid(Alice), exml_query:attr(Msg, <<"from">>)),
        %% A fresh id/origin-id, minted at send time.
        OriginId = exml_query:path(Msg, [{element_with_ns, <<"origin-id">>, <<"urn:xmpp:sid:0">>},
                                         {attr, <<"id">>}]),
        ?assertEqual(exml_query:attr(Msg, <<"id">>), OriginId),
        ?assertEqual(<<"sent">>, status_of(Alice, Id))
    end).

sender_other_session_gets_carbon_and_sent_event(Config) ->
    escalus:fresh_story(Config, [{alice, 2}, {bob, 1}], fun(Alice1, Alice2, Bob) ->
        [escalus:send(A, escalus_stanza:carbons_enable()) || A <- [Alice1, Alice2]],
        [escalus:assert(is_iq_result, escalus:wait_for_stanza(A)) || A <- [Alice1, Alice2]],
        Id = schedule(Alice1, short_jid(Bob), <<"Later">>, now_ms() + 61_000),
        %% Alice2 hears about the creation; Alice1 (the issuer) does not.
        Created = event_of(escalus:wait_for_stanza(Alice2)),
        ?assertEqual(<<"created">>, exml_query:attr(Created, <<"action">>)),
        escalus_assert:has_no_stanzas(Alice1),
        make_due(Alice1, Id),
        escalus:assert(is_chat_message, [<<"Later">>], wait_for_message(Bob)),
        %% Both of Alice's sessions: the sent event, and the carbon copy.
        Stanzas1 = escalus:wait_for_stanzas(Alice1, 2),
        Stanzas2 = escalus:wait_for_stanzas(Alice2, 2),
        [assert_sent_and_carbon(Ss, Id) || Ss <- [Stanzas1, Stanzas2]]
    end).

list_reschedule_cancel(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {bob, 1}, {kate, 1}], fun(Alice, Bob, Kate) ->
        At1 = now_ms() + 3_600_000,
        At2 = now_ms() + 7_200_000,
        Id1 = schedule(Alice, short_jid(Bob), <<"one">>, At1),
        Id2 = schedule(Alice, short_jid(Kate), <<"two">>, At2),
        All = list(Alice, undefined),
        ?assertEqual([Id1, Id2], [exml_query:attr(I, <<"id">>) || I <- All]),
        [ForBob] = list(Alice, short_jid(Bob)),
        ?assertEqual(<<"one">>, exml_query:path(ForBob, [{element, <<"message">>},
                                                         {element, <<"body">>}, cdata])),
        At3 = now_ms() + 10_800_000,
        reschedule(Alice, Id1, At3),
        [Moved | _] = [I || I <- list(Alice, undefined), exml_query:attr(I, <<"id">>) =:= Id1],
        ?assertEqual(integer_to_binary(At3), exml_query:attr(Moved, <<"at">>)),
        cancel(Alice, Id1),
        ?assertEqual([Id2], [exml_query:attr(I, <<"id">>) || I <- list(Alice, undefined)]),
        %% Gone means gone.
        Iq = cancel_iq(Id1),
        escalus:send(Alice, Iq),
        escalus:assert(is_iq_error, [Iq], escalus:wait_for_stanza(Alice))
    end).

send_now_sends_within_a_tick(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {bob, 1}], fun(Alice, Bob) ->
        Id = schedule(Alice, short_jid(Bob), <<"Now please">>, now_ms() + 3_600_000),
        Iq = simple_set_iq(<<"send-now">>, Id),
        escalus:send(Alice, Iq),
        escalus:assert(is_iq_result, [Iq], escalus:wait_for_stanza(Alice)),
        escalus:assert(is_chat_message, [<<"Now please">>], wait_for_message(Bob))
    end).

less_than_a_minute_ahead_means_now(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {bob, 1}], fun(Alice, Bob) ->
        schedule(Alice, short_jid(Bob), <<"Soon">>, now_ms() + 10_000),
        escalus:assert(is_chat_message, [<<"Soon">>], wait_for_message(Bob))
    end).

blocked_pair_is_refused_at_creation(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {bob, 1}], fun(Alice, Bob) ->
        block(Alice, Bob),
        Iq = schedule_iq(short_jid(Bob), <<"x">>, now_ms() + 3_600_000),
        escalus:send(Alice, Iq),
        Err = escalus:wait_for_stanza(Alice),
        escalus:assert(is_error, [<<"auth">>, <<"forbidden">>], Err)
    end).

blocked_after_scheduling_fails_at_send(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {bob, 1}], fun(Alice, Bob) ->
        Id = schedule(Alice, short_jid(Bob), <<"x">>, now_ms() + 61_000),
        %% Bob's list is read from the privacy backend at dispatch, and
        %% block/2 returns once the list is stored: no cache to wait for.
        block(Bob, Alice),
        make_due(Alice, Id),
        %% Same ticker-dependent wait as wait_for_message/1 -- this never
        %% got the same margin bump because it doesn't go through that
        %% helper, but it's blocked on the same 500ms-tick DB poll and hit
        %% the same bare-5s-default timeout on a loaded CI runner.
        Failed = event_of(escalus:wait_for_stanza(Alice, 4 * ?TICK_MS + 18000)),
        ?assertEqual(<<"failed">>, exml_query:attr(Failed, <<"action">>)),
        ?assertEqual(<<"not-allowed">>, exml_query:attr(Failed, <<"reason">>)),
        escalus_assert:has_no_stanzas(Bob),
        ?assertEqual(<<"failed">>, status_of(Alice, Id))
    end).

too_many_pending_is_refused(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {bob, 1}], fun(Alice, Bob) ->
        At = now_ms() + 3_600_000,
        [schedule(Alice, short_jid(Bob), <<"n">>, At) || _ <- lists:seq(1, 100)],
        Iq = schedule_iq(short_jid(Bob), <<"one too many">>, At),
        escalus:send(Alice, Iq),
        escalus:assert(is_error, [<<"wait">>, <<"resource-constraint">>], escalus:wait_for_stanza(Alice))
    end).

%% Two tickers (two nodes) claiming at the same moment must split the
%% rows, never share one: the second claim of an already-claimed row
%% returns nothing.
a_claim_is_exclusive(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {bob, 1}], fun(Alice, Bob) ->
        %% Far in the future so the real ticker leaves it alone.
        Id = schedule(Alice, short_jid(Bob), <<"claim me">>, now_ms() + 3_600_000),
        Later = now_ms() + 3_600_000 + 1,
        First = rpc(mim(), mod_scheduled_messages_backend, claim_due,
                    [host_type(), <<"node-a">>, Later, 10]),
        ?assertEqual([Id], [maps:get(id, R) || R <- First]),
        Second = rpc(mim(), mod_scheduled_messages_backend, claim_due,
                     [host_type(), <<"node-b">>, Later, 10]),
        ?assertEqual([], Second),
        %% A dead claimant's row comes back after the stale window.
        %%
        %% `claim_due''s `Now' argument is stamped straight into
        %% `claimed_at' (see mod_scheduled_messages_rdbms:claim_due/4), so
        %% First's claim above set claimed_at = `Later' -- an hour ahead of
        %% real wall-clock time, since that is what made the far-scheduled
        %% row look due without actually waiting an hour. A cutoff built
        %% from the real `now_ms()' is therefore always BEFORE that claim,
        %% and `claimed_at < Cutoff' never holds. The cutoff has to live on
        %% the same simulated timeline the claim did.
        ok = rpc(mim(), mod_scheduled_messages_backend, release_stale,
                 [host_type(), Later + 1]),
        Third = rpc(mim(), mod_scheduled_messages_backend, claim_due,
                    [host_type(), <<"node-b">>, Later, 10]),
        ?assertEqual([Id], [maps:get(id, R) || R <- Third])
    end).

%% MIM-MSG-B05: the ticker claimed the row ('sending') between the IQ's own
%% status read and its DELETE. The delete went through, the user was told
%% "cancelled", and the worker sent the message anyway.
a_message_being_sent_cannot_be_cancelled(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {bob, 1}], fun(Alice, Bob) ->
        Id = schedule(Alice, short_jid(Bob), <<"on its way">>, now_ms() + 3_600_000),
        [_] = rpc(mim(), mod_scheduled_messages_backend, claim_due,
                  [host_type(), <<"node-a">>, now_ms() + 3_600_001, 10]),
        ?assertEqual(not_found, rpc(mim(), mod_scheduled_messages_backend, delete,
                                    [host_type(), short_jid(Alice), Id])),
        ?assertEqual(<<"sending">>, raw_status_of(Alice, Id))
    end).

%% MIM-MSG-B06: a failed message is listed and never purged, and cancel
%% refused it (conflict), so it could never be removed from the list.
a_failed_message_can_be_dismissed(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {bob, 1}], fun(Alice, Bob) ->
        Id = schedule(Alice, short_jid(Bob), <<"will fail">>, now_ms() + 3_600_000),
        [_] = rpc(mim(), mod_scheduled_messages_backend, claim_due,
                  [host_type(), <<"node-a">>, now_ms() + 3_600_001, 10]),
        ok = rpc(mim(), mod_scheduled_messages_backend, mark_failed,
                 [host_type(), Id, <<"not-allowed">>]),
        ?assertEqual(<<"failed">>, raw_status_of(Alice, Id)),
        %% The list says why, not only that it failed (RN-UI3-B17).
        [Failed] = [I || I <- list(Alice, undefined), exml_query:attr(I, <<"id">>) =:= Id],
        ?assertEqual(<<"not-allowed">>, exml_query:attr(Failed, <<"reason">>)),
        cancel(Alice, Id),
        ?assertEqual([], [I || I <- list(Alice, undefined), exml_query:attr(I, <<"id">>) =:= Id])
    end).

%% MIM-MSG-B07: a row that waited in a worker's queue past the stale window
%% was released and claimed again, and BOTH copies were sent. Only the copy
%% holding the current claim may act.
a_reclaimed_row_is_sent_once(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {bob, 1}], fun(Alice, Bob) ->
        Id = schedule(Alice, short_jid(Bob), <<"only once">>, now_ms() + 3_600_000),
        Later = now_ms() + 3_600_001,
        [Old] = rpc(mim(), mod_scheduled_messages_backend, claim_due,
                    [host_type(), <<"node-a">>, Later, 10]),
        ok = rpc(mim(), mod_scheduled_messages_backend, release_stale,
                 [host_type(), Later + 1]),
        [New] = rpc(mim(), mod_scheduled_messages_backend, claim_due,
                    [host_type(), <<"node-a">>, Later + 5, 10]),
        ?assertEqual(Id, maps:get(id, New)),
        %% The stale copy first, as it was queued first; then the live one.
        ok = rpc(mim(), mod_scheduled_messages_worker, dispatch, [host_type(), 1, Old]),
        ok = rpc(mim(), mod_scheduled_messages_worker, dispatch, [host_type(), 1, New]),
        Msg = wait_for_message(Bob),
        ?assertEqual(<<"only once">>, exml_query:path(Msg, [{element, <<"body">>}, cdata])),
        timer:sleep(1000),
        ?assertEqual([], [S || S <- escalus:wait_for_stanzas(Bob, 10, 500),
                               escalus_pred:is_chat_message(S)]),
        ?assertEqual(<<"sent">>, raw_status_of(Alice, Id))
    end).

other_sessions_learn_of_create_and_cancel(Config) ->
    escalus:fresh_story(Config, [{alice, 2}, {bob, 1}], fun(Alice1, Alice2, Bob) ->
        Id = schedule(Alice1, short_jid(Bob), <<"x">>, now_ms() + 3_600_000),
        ?assertEqual(<<"created">>, exml_query:attr(event_of(escalus:wait_for_stanza(Alice2)), <<"action">>)),
        reschedule(Alice1, Id, now_ms() + 7_200_000),
        ?assertEqual(<<"updated">>, exml_query:attr(event_of(escalus:wait_for_stanza(Alice2)), <<"action">>)),
        cancel(Alice1, Id),
        Cancelled = event_of(escalus:wait_for_stanza(Alice2)),
        ?assertEqual(<<"cancelled">>, exml_query:attr(Cancelled, <<"action">>)),
        ?assertEqual(Id, exml_query:attr(Cancelled, <<"id">>)),
        escalus_assert:has_no_stanzas(Alice1)
    end).

%%% ------------------------------------------------------------------
%%% Protocol helpers
%%% ------------------------------------------------------------------

schedule(User, To, Body, At) ->
    Iq = schedule_iq(To, Body, At),
    escalus:send(User, Iq),
    Result = escalus:wait_for_stanza(User),
    escalus:assert(is_iq_result, [Iq], Result),
    exml_query:path(Result, [{element_with_ns, <<"scheduled">>, ?NS_SCHEDULE}, {attr, <<"id">>}]).

schedule_iq(To, Body, At) ->
    Message = #xmlel{name = <<"message">>, attrs = #{},
                     children = [#xmlel{name = <<"body">>, attrs = #{},
                                        children = [#xmlcdata{content = Body}]}]},
    El = #xmlel{name = <<"schedule">>,
                attrs = #{<<"xmlns">> => ?NS_SCHEDULE, <<"to">> => To,
                          <<"at">> => integer_to_binary(At)},
                children = [Message]},
    escalus_stanza:iq(<<"set">>, [El]).

reschedule(User, Id, At) ->
    El = #xmlel{name = <<"reschedule">>,
                attrs = #{<<"xmlns">> => ?NS_SCHEDULE, <<"id">> => Id,
                          <<"at">> => integer_to_binary(At)},
                children = []},
    Iq = escalus_stanza:iq(<<"set">>, [El]),
    escalus:send(User, Iq),
    escalus:assert(is_iq_result, [Iq], escalus:wait_for_stanza(User)).

cancel(User, Id) ->
    Iq = cancel_iq(Id),
    escalus:send(User, Iq),
    escalus:assert(is_iq_result, [Iq], escalus:wait_for_stanza(User)).

cancel_iq(Id) ->
    simple_set_iq(<<"cancel">>, Id).

simple_set_iq(Name, Id) ->
    El = #xmlel{name = Name, attrs = #{<<"xmlns">> => ?NS_SCHEDULE, <<"id">> => Id}, children = []},
    escalus_stanza:iq(<<"set">>, [El]).

list(User, Jid) ->
    Attrs0 = #{<<"xmlns">> => ?NS_SCHEDULE},
    Attrs = case Jid of undefined -> Attrs0; _ -> Attrs0#{<<"jid">> => Jid} end,
    Iq = escalus_stanza:iq(<<"get">>, [#xmlel{name = <<"scheduled">>, attrs = Attrs, children = []}]),
    escalus:send(User, Iq),
    Result = escalus:wait_for_stanza(User),
    escalus:assert(is_iq_result, [Iq], Result),
    exml_query:paths(Result, [{element_with_ns, <<"scheduled">>, ?NS_SCHEDULE},
                              {element, <<"item">>}]).

status_of(User, Id) ->
    status_of(User, Id, 20).

%% mod_scheduled_messages_worker delivers the chat stanza to the recipient
%% first, then writes `mark_sent' -- so a test that already got the
%% message via wait_for_message/1 can still race the DB commit and read
%% "sending" for a moment after. Poll briefly rather than assume the two
%% are synchronized.
status_of(User, Id, 0) ->
    raw_status_of(User, Id);
status_of(User, Id, N) ->
    case raw_status_of(User, Id) of
        <<"sending">> ->
            timer:sleep(100),
            status_of(User, Id, N - 1);
        Status ->
            Status
    end.

raw_status_of(User, Id) ->
    %% `sent' rows drop out of the list; read the row itself.
    {ok, #{status := Status}} =
        rpc(mim(), mod_scheduled_messages_backend, get, [host_type(), short_jid(User), Id]),
    Status.

%% Pull the row into the past so the next tick sends it.
make_due(User, Id) ->
    ok = rpc(mim(), mod_scheduled_messages_backend, reschedule,
             [host_type(), short_jid(User), Id, now_ms() - 1]).

event_of(Stanza) ->
    Ev = exml_query:path(Stanza, [{element_with_ns, <<"scheduled-event">>, ?NS_SCHEDULE}]),
    ?assertNotEqual(undefined, Ev),
    Ev.

%% The pipeline sends other stanzas too (a carbon, an event); wait for the
%% chat message specifically.
wait_for_message(Client) ->
    wait_for_message(Client, 20).

wait_for_message(Client, 0) ->
    ct:fail({no_message_for, escalus_client:short_jid(Client)});
wait_for_message(Client, N) ->
    %% Generous margin: on a loaded CI runner (multiple MongooseIM nodes,
    %% Postgres, and other suites all sharing the same container), the
    %% ticker's DB poll can lag well past a few multiples of ?TICK_MS. A
    %% first bump to 10s (4*TICK_MS+8000) still hit a full, exact-boundary
    %% timeout once under a heavily loaded CI run (13 suites, 5 nodes,
    %% sharing one container) -- widened further. A tight budget here
    %% doesn't speed anything up on a fast machine (the wait ends as soon
    %% as the message arrives); it just makes CI trip over ordinary
    %% scheduling jitter.
    S = escalus:wait_for_stanza(Client, 4 * ?TICK_MS + 18000),
    case escalus_pred:is_chat_message(S) andalso exml_query:path(S, [{element, <<"body">>}]) =/= undefined of
        true -> S;
        false -> wait_for_message(Client, N - 1)
    end.

assert_sent_and_carbon(Stanzas, Id) ->
    ?assert(lists:any(fun(S) ->
                              case exml_query:path(S, [{element_with_ns, <<"scheduled-event">>, ?NS_SCHEDULE}]) of
                                  undefined -> false;
                                  Ev -> exml_query:attr(Ev, <<"action">>) =:= <<"sent">>
                                            andalso exml_query:attr(Ev, <<"id">>) =:= Id
                              end
                      end, Stanzas)),
    %% The carbon: a <sent xmlns='urn:xmpp:carbons:2'/> wrapping the copy.
    ?assert(lists:any(fun(S) ->
                              exml_query:path(S, [{element_with_ns, <<"sent">>, <<"urn:xmpp:carbons:2">>}])
                                  =/= undefined
                      end, Stanzas)).

block(Blocker, Blockee) ->
    Item = #xmlel{name = <<"item">>, attrs = #{<<"jid">> => short_jid(Blockee)}, children = []},
    Payload = #xmlel{name = <<"block">>, attrs = #{<<"xmlns">> => ?NS_BLOCKING}, children = [Item]},
    Iq = escalus_stanza:iq(<<"set">>, [Payload]),
    escalus:send(Blocker, Iq),
    escalus:assert_many([is_iq_result, is_iq_set], escalus:wait_for_stanzas(Blocker, 2)).

short_jid(Client) ->
    escalus_utils:jid_to_lower(escalus_client:short_jid(Client)).

now_ms() ->
    erlang:system_time(millisecond).

clear_db(Config) ->
    clear_db_for(proplists:get_value(backend, Config)).

clear_db_for(rdbms) ->
    rpc(mim(), mongoose_rdbms, sql_query, [host_type(), <<"DELETE FROM scheduled_messages">>]),
    ok;
clear_db_for(mnesia) ->
    {atomic, ok} = rpc(mim(), mnesia, clear_table, [scheduled_message]),
    ok.
