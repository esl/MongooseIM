%%==============================================================================
%% Copyright 2012 Erlang Solutions Ltd.
%%
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%% http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.
%%==============================================================================

-module(websockets_SUITE).
-compile([export_all, nowarn_export_all]).

-include_lib("escalus/include/escalus.hrl").
-include_lib("common_test/include/ct.hrl").
-include_lib("eunit/include/eunit.hrl").

-import(distributed_helper, [mim/0,
                             require_rpc_nodes/1,
                             rpc/4]).
-import(domain_helper, [host_type/0]).

%%--------------------------------------------------------------------
%% Suite configuration
%%--------------------------------------------------------------------

-define(REGISTRATION_TIMEOUT, 2).  %% seconds
-define(MAX_STANZA_SIZE, 200).

all() ->
    [metrics_test,
     unavailable_presence_on_ws_disconnect,
     {group, ws_chat},
     {group, wss_chat},
     {group, strip_invalid_from}].

groups() ->
    [{ws_chat, [parallel], test_cases()},
     {wss_chat, [parallel], test_cases()},
     {strip_invalid_from, [parallel], [unexpected_from_jid_is_stripped]}].

test_cases() ->
    [chat_msg,
     escape_chat_msg,
     escape_attrs,
     too_big_stanza_is_rejected,
     unexpected_from_jid_is_rejected,
     invalid_xmpp_version_is_rejected].

suite() ->
    require_rpc_nodes([mim]) ++ escalus:suite().

%%--------------------------------------------------------------------
%% Init & teardown
%%--------------------------------------------------------------------

init_per_suite(Config) ->
    instrument_helper:start(instrumentation_events()),
    Config1 = escalus:init_per_suite(Config),
    setup_listeners(Config1).

end_per_suite(Config) ->
    instrument_helper:stop(),
    restore_listeners(Config),
    escalus_fresh:clean(),
    escalus:end_per_suite(Config).

init_per_group(strip_invalid_from, Config) ->
    Listeners = mongoose_helper:get_listeners(mim(), #{module => ejabberd_cowboy}),
    [mongoose_helper:restart_listener(mim(), update_listener(L, #{invalid_from_policy => strip}))
     || L <- Listeners],
    [{original_listeners, Listeners}, {user, geralt} | Config];
init_per_group(GroupName, Config) ->
    case GroupName of
        wss_chat ->
            [{user, geralt_s} | Config];
        _ ->
            [{user, geralt} | Config]
    end.

end_per_group(strip_invalid_from, Config) ->
    restore_listeners(Config);
end_per_group(_GroupName, _Config) ->
    ok.

init_per_testcase(CaseName, Config) ->
    escalus:init_per_testcase(CaseName, Config).

end_per_testcase(CaseName, Config) ->
    escalus:end_per_testcase(CaseName, Config).

setup_listeners(Config) ->
    Listeners = mongoose_helper:get_listeners(mim(), #{module => ejabberd_cowboy}),
    [mongoose_helper:restart_listener(mim(), update_listener(L, #{max_stanza_size => ?MAX_STANZA_SIZE}))
     || L <- Listeners],
    [{original_listeners, Listeners} | Config].

update_listener(Listener = #{handlers := Handlers}, ExtraOpts) ->
    Listener#{handlers := [update_handler(H, ExtraOpts) || H <- Handlers]}.

update_handler(Handler = #{module := mongoose_websocket_handler}, ExtraOpts) ->
    maps:merge(Handler, ExtraOpts);
update_handler(Handler, _ExtraOpts) ->
    Handler.

restore_listeners(Config) ->
    Listeners = ?config(original_listeners, Config),
    [mongoose_helper:restart_listener(mim(), Listener) || Listener <- Listeners],
    ok.

%%--------------------------------------------------------------------
%% Message tests
%%--------------------------------------------------------------------

metrics_test(Config) ->
    escalus:fresh_story(Config, [{geralt, 1}, {geralt_s, 1}], fun metrics_test_story/2).

metrics_test_story(Geralt, GeraltS) ->
    escalus_client:send(GeraltS, escalus_stanza:chat_to(Geralt, ~"Hi!")),
    escalus:assert(is_chat_message, [~"Hi!"], escalus_client:wait_for_stanza(Geralt)),

    escalus_client:send(Geralt, escalus_stanza:chat_to(GeraltS, ~"Hello!")),
    escalus:assert(is_chat_message, [~"Hello!"], escalus_client:wait_for_stanza(GeraltS)),

    % Assert that correct events have been executed
    [instrument_helper:assert(Event, Label, fun(#{byte_size := BS}) -> BS > 0;
                                               (#{time := Time}) -> Time > 0 end)
     || {Event, Label} <- instrumentation_events()],

    ok.

%% When a websocket client abruptly drops the connection, the associated c2s
%% process must terminate.
unavailable_presence_on_ws_disconnect(Config) ->
    escalus:fresh_story_with_config(Config, [{alice, 1}, {geralt, 1}],
                                    fun unavailable_presence_on_ws_disconnect_story/3).

unavailable_presence_on_ws_disconnect_story(Config, Alice, Geralt) ->
    %% Geralt sends directed available presence to Alice
    AliceJid = escalus_client:short_jid(Alice),
    escalus:send(Geralt, escalus_stanza:presence_direct(AliceJid, ~"available")),
    Received = escalus:wait_for_stanza(Alice),
    escalus:assert(is_presence, Received),
    escalus_assert:is_stanza_from(Geralt, Received),

    %% Geralt's websocket connection dies abruptly
    C2SRef = sm_helper:monitor_session(Geralt),
    escalus_client:kill_connection(Config, Geralt),

    %% the associated c2s process must terminate
    ok = sm_helper:wait_for_process_termination(C2SRef),

    %% and Alice must receive unavailable presence from Geralt
    Received2 = escalus:wait_for_stanza(Alice, timer:seconds(5)),
    escalus:assert(is_presence_with_type, [~"unavailable"], Received2),
    escalus_assert:is_stanza_from(Geralt, Received2).

too_big_stanza_is_rejected(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {?config(user, Config), 1}],
                        fun too_big_stanza_is_rejected_story/2).

too_big_stanza_is_rejected_story(Alice, Geralt) ->
    BigBody = binary:encode_hex(crypto:strong_rand_bytes(?MAX_STANZA_SIZE)),
    escalus_client:send(Geralt, escalus_stanza:chat_to(Alice, BigBody)),
    escalus:assert(is_stream_error, [~"policy-violation", ~""], escalus_client:wait_for_stanza(Geralt)),
    escalus:assert(is_stream_end, escalus_client:wait_for_stanza(Geralt)),
    true = escalus_connection:wait_for_close(Geralt, timer:seconds(1)),
    escalus_assert:has_no_stanzas(Alice).

invalid_xmpp_version_is_rejected(Config) ->
    Spec0 = escalus_fresh:create_fresh_user(Config, ?config(user, Config)),
    Spec = [{stream_attrs, #{<<"version">> => <<"1.23456">>}} | Spec0],
    {ok, Conn, _} = escalus_connection:start(Spec, [{?MODULE, open_stream}]),
    [Start, Error, End] = escalus:wait_for_stanzas(Conn, 3),
    escalus:assert(is_stream_start, Start),
    escalus:assert(is_stream_error, [<<"unsupported-version">>, <<>>], Error),
    escalus:assert(is_stream_end, End).

chat_msg(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {?config(user, Config), 1}, {carol, 1}],
                        fun chat_msg_story/3).

chat_msg_story(Alice, Geralt, Carol) ->
    escalus_client:send(Alice, escalus_stanza:chat_to(Geralt, ~"Hi!")),
    FromAlice = escalus_client:wait_for_stanza(Geralt),
    escalus:assert(is_chat_message, [~"Hi!"], FromAlice),
    escalus:assert(has_ns, [~"jabber:client"], FromAlice),

    escalus_client:send(Geralt, escalus_stanza:chat_to(Alice, ~"Hello!")),
    escalus:assert(is_chat_message, [~"Hello!"], escalus_client:wait_for_stanza(Alice)),

    escalus_client:send(Geralt, escalus_stanza:chat_to(Carol, ~"Hey!")),
    escalus_assert:is_chat_message(~"Hey!", escalus_client:wait_for_stanza(Carol)).

escape_chat_msg(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {?config(user, Config), 1}, {carol, 1}],
                        fun escape_chat_msg_story/3).

escape_chat_msg_story(Alice, Geralt, Carol) ->
    special_chars_helper:check_cdata_from_to(Alice, Geralt, ~"Hi! & < >"),
    special_chars_helper:check_cdata_from_to(Geralt, Alice, ~"Hello! & < >"),
    special_chars_helper:check_cdata_from_to(Geralt, Carol, ~"Hey! & < >").

escape_attrs(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {?config(user, Config), 1}, {carol, 1}],
                        fun escape_attrs_story/3).

escape_attrs_story(Alice, Geralt, Carol) ->
    special_chars_helper:check_attr_from_to(Alice, Geralt),
    special_chars_helper:check_attr_from_to(Geralt, Alice),
    special_chars_helper:check_attr_from_to(Geralt, Carol).

unexpected_from_jid_is_rejected(Config) ->
    escalus:fresh_story_with_config(Config, [{?config(user, Config), 1}, {alice, 1}],
                                    fun unexpected_from_jid_is_rejected_story/3).

unexpected_from_jid_is_rejected_story(Config, Geralt, Alice) ->
    Body = ~"Invalid sender",
    Stanza = escalus_stanza:chat(escalus_client:username(Geralt), Alice, Body),
    escalus_client:send(Geralt, Stanza),
    escalus:assert(is_stream_error, [~"invalid-from", ~""], escalus_client:wait_for_stanza(Geralt)),
    escalus:assert(is_stream_end, escalus_client:wait_for_stanza(Geralt)),
    escalus_client:wait_for_close(Config, Geralt, timer:seconds(1)).

unexpected_from_jid_is_stripped(Config) ->
    escalus:fresh_story(Config, [{?config(user, Config), 1}, {alice, 1}],
                        fun unexpected_from_jid_is_stripped_story/2).

unexpected_from_jid_is_stripped_story(Geralt, Alice) ->
    Body = ~"Invalid sender",
    Stanza = escalus_stanza:chat(escalus_client:username(Geralt), Alice, Body),
    escalus_client:send(Geralt, Stanza),
    Received = escalus_client:wait_for_stanza(Alice),
    escalus:assert(is_chat_message_from_to,
                   [escalus_client:full_jid(Geralt), escalus_client:full_jid(Alice), Body],
                   Received).

instrumentation_events() ->
    instrument_helper:declared_events(mongoose_websocket_handler, [])
    ++ [{c2s_message_processed, #{host_type => host_type()}},
        {xmpp_element_out, #{host_type => host_type(), connection_type => c2s}},
        {xmpp_element_in, #{host_type => host_type(), connection_type => c2s}}].

open_stream(Conn = #client{module = Module, props = Props}, UnusedFeatures) ->
    escalus:send(Conn, Module:stream_start_req(Props)),
    {Conn, UnusedFeatures}.
