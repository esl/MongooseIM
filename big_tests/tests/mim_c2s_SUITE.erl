-module(mim_c2s_SUITE).

-compile([export_all, nowarn_export_all]).

-include_lib("common_test/include/ct.hrl").
-include_lib("eunit/include/eunit.hrl").
-include_lib("exml/include/exml_stream.hrl").
-include_lib("escalus/include/escalus.hrl").
-include_lib("escalus/include/escalus_xmlns.hrl").
-define(BAD_RESOURCE, <<"\x{EFBB}"/utf8>>).
-define(MAX_STANZA_SIZE, 1024).

-import(distributed_helper, [mim/0]).

%%--------------------------------------------------------------------
%% Suite configuration
%%--------------------------------------------------------------------

all() ->
    [
     {group, tcp},
     {group, basic},
     {group, strip_invalid_from},
     {group, backwards_compatible_session}
    ].

groups() ->
    [
     {tcp, [parallel], [two_users_can_log_and_chat]},
     {basic, [parallel],
      [
       client_sets_stream_from_server_answers_with_to,
       matching_stream_from_is_accepted,
       malformed_stream_from_is_rejected,
       malformed_stream_from_with_unsupported_version,
       unexpected_stream_from_is_rejected_after_sasl,
       stream_from_is_forgotten_after_starttls,
       malformed_stream_from_after_starttls_is_rejected,
       malformed_stream_from_after_restart_is_rejected,
       unexpected_stream_from_after_restart_is_rejected,
       malformed_from_jid_is_rejected,
       unexpected_from_jid_is_rejected,
       too_big_stanza_is_rejected,
       too_big_opening_tag_is_rejected,
       message_sent_to_malformed_jid_results_in_error,
       verify_session_establishment_is_not_announced,
       invalid_resource_fails_to_log
      ]},
     {strip_invalid_from, [parallel], [malformed_stream_from_is_stripped,
                                       unexpected_stream_from_is_stripped,
                                       malformed_from_jid_is_stripped,
                                       unexpected_from_jid_is_stripped]},
     {backwards_compatible_session, [parallel],
      [
       verify_session_establishment_is_announced
      ]}
    ].

%%--------------------------------------------------------------------
%% Init & teardown
%%--------------------------------------------------------------------
init_per_suite(Config) ->
    instrument_helper:start(instrumentation_events()),
    HostType = domain_helper:host_type(),
    Config1 = dynamic_modules:save_modules(HostType, Config),
    dynamic_modules:ensure_stopped(HostType, [mod_presence]),
    EscalusOverrides = [{initial_activity, fun(_) -> ok end},
                        {start_ready_clients, fun ?MODULE:escalus_start/2}],
    escalus:init_per_suite([{escalus_overrides, EscalusOverrides} | Config1 ]).

end_per_suite(Config) ->
    instrument_helper:stop(),
    dynamic_modules:restore_modules(Config),
    mongoose_helper:restore_config(Config),
    escalus:end_per_suite(Config).

init_per_group(basic, Config) ->
    Steps = [start_stream, stream_features, maybe_use_ssl, authenticate, bind],
    Config1 = save_c2s_listener(Config),
    Config2 = escalus_users:update_userspec(Config1, alice, connection_steps, Steps),
    Config3 = escalus_users:update_userspec(Config2, bob, connection_steps, Steps),
    configure_c2s_listener(Config3, #{backwards_compatible_session => false,
                                      max_stanza_size => ?MAX_STANZA_SIZE}),
    Config3;
init_per_group(tcp, Config) ->
    Config;
init_per_group(strip_invalid_from, Config) ->
    Config1 = save_c2s_listener(Config),
    configure_c2s_listener(Config1, #{invalid_from_policy => strip}),
    Config1;
init_per_group(backwards_compatible_session, Config) ->
    Config.

end_per_group(Group, Config) when Group =:= basic; Group =:= strip_invalid_from ->
    escalus_fresh:clean(),
    restore_c2s_listener(Config),
    Config;
end_per_group(Group, Config) when Group =:= tcp;
                                 Group =:= backwards_compatible_session ->
    escalus_fresh:clean(),
    Config.

init_per_testcase(Name, Config) ->
    escalus:init_per_testcase(Name, Config).

end_per_testcase(Name, Config) ->
    escalus:end_per_testcase(Name, Config).

%%--------------------------------------------------------------------
%% tests
%%--------------------------------------------------------------------
client_sets_stream_from_server_answers_with_to(Config) ->
    AliceSpec = escalus_fresh:create_fresh_user(Config, alice),
    Alice = escalus_connection:connect(AliceSpec),
    escalus_client:send(Alice, stream_start(Alice)),
    [StreamStartAnswer, _StreamFeatures] = escalus_client:wait_for_stanzas(Alice, 2, 500),
    #xmlstreamstart{name = <<"stream:stream">>, attrs = Attrs} = StreamStartAnswer,
    FromClient = jid:from_binary(escalus_utils:get_jid(Alice)),
    FromServerBin = maps:get(<<"to">>, Attrs),
    FromServer = jid:from_binary(FromServerBin),
    ?assert(jid:are_equal(FromClient, FromServer)),
    escalus_connection:stop(Alice).

matching_stream_from_is_accepted(Config) ->
    AliceSpec = escalus_fresh:create_fresh_user(Config, alice),
    Spec = [{starttls, required} | AliceSpec],
    Steps = [{?MODULE, set_matching_stream_from}, start_stream, stream_features,
             maybe_use_ssl, authenticate, bind],
    {ok, Alice, _Features} = escalus_connection:start(Spec, Steps),
    ?assert(escalus_tcp:is_using_ssl(Alice#client.rcv_pid)),
    escalus_connection:stop(Alice).

malformed_stream_from_is_rejected(Config) ->
    AliceSpec = escalus_fresh:create_fresh_user(Config, alice),
    Steps = [{?MODULE, set_invalid_stream_from}, start_stream],
    {ok, Alice, _Features} = escalus_connection:start(AliceSpec, Steps),
    assert_stream_error_and_close(Alice, ~"invalid-from").

malformed_stream_from_with_unsupported_version(Config) ->
    AliceSpec = escalus_fresh:create_fresh_user(Config, alice),
    Spec = [{stream_attrs, #{~"version" => ~"1.23456"}} | AliceSpec],
    Steps = [{?MODULE, set_invalid_stream_from}, start_stream],
    {ok, Alice, _Features} = escalus_connection:start(Spec, Steps),
    assert_stream_error_and_close(Alice, ~"unsupported-version").

unexpected_stream_from_is_rejected_after_sasl(Config) ->
    AliceSpec = escalus_fresh:create_fresh_user(Config, alice),
    Spec = [{starttls, required} | AliceSpec],
    Steps = [{?MODULE, set_unexpected_stream_from}, start_stream, stream_features,
             maybe_use_ssl, authenticate],
    {error, {connection_step_failed, {{escalus_session, authenticate}, _, _}, Reason}} =
        escalus_connection:start(Spec, Steps),
    {auth_failed, _User, AuthReply} = Reason,
    escalus:assert(is_stream_error, [~"invalid-from", ~""], AuthReply).

stream_from_is_forgotten_after_starttls(Config) ->
    AliceSpec = escalus_fresh:create_fresh_user(Config, alice),
    Spec = [{starttls, required} | AliceSpec],

    %% Correct the 'from' jid after STARTTLS - server forgets the initial one
    Steps = [{?MODULE, set_unexpected_stream_from}, start_stream, stream_features,
             {?MODULE, reset_stream_from}, maybe_use_ssl, authenticate],
    {ok, Alice, _Features} = escalus_connection:start(Spec, Steps),
    ?assert(escalus_tcp:is_using_ssl(Alice#client.rcv_pid)),
    escalus_connection:stop(Alice).

malformed_stream_from_after_starttls_is_rejected(Config) ->
    AliceSpec = escalus_fresh:create_fresh_user(Config, alice),
    Steps = [start_stream, stream_features, {?MODULE, set_invalid_stream_from},
             {?MODULE, starttls_without_features}],
    {ok, Alice, _Features} = escalus_connection:start(AliceSpec, Steps),
    assert_stream_error_and_close(Alice, ~"invalid-from").

malformed_stream_from_after_restart_is_rejected(Config) ->
    stream_from_after_restart_is_rejected(Config, {?MODULE, set_invalid_stream_from}).

unexpected_stream_from_after_restart_is_rejected(Config) ->
    stream_from_after_restart_is_rejected(Config, {?MODULE, set_unexpected_stream_from}).

stream_from_after_restart_is_rejected(Config, SetFrom) ->
    AliceSpec = escalus_fresh:create_fresh_user(Config, alice),
    Spec = [{starttls, required} | AliceSpec],
    Steps = [start_stream, stream_features, maybe_use_ssl,
             {?MODULE, authenticate_without_restart}, SetFrom, start_stream],
    {ok, Alice, _Features} = escalus_connection:start(Spec, Steps),
    assert_stream_error_and_close(Alice, ~"invalid-from").

malformed_from_jid_is_rejected(Config) ->
    escalus:fresh_story_with_config(Config, [{alice, 1}, {bob, 1}],
                                    fun malformed_from_jid_is_rejected_story/3).

malformed_from_jid_is_rejected_story(Config, Alice, Bob) ->
    Stanza = escalus_stanza:chat(~"@invalid", Bob, ~"Invalid sender"),
    escalus_client:send(Alice, Stanza),
    escalus:assert(is_stream_error, [~"invalid-from", ~""], escalus_client:wait_for_stanza(Alice)),
    escalus:assert(is_stream_end, escalus_client:wait_for_stanza(Alice)),
    escalus_client:wait_for_close(Config, Alice, timer:seconds(1)).

unexpected_from_jid_is_rejected(Config) ->
    escalus:fresh_story_with_config(Config, [{alice, 1}, {bob, 1}],
                                    fun unexpected_from_jid_is_rejected_story/3).

unexpected_from_jid_is_rejected_story(Config, Alice, Bob) ->
    Stanza = escalus_stanza:chat(escalus_client:username(Alice), Bob, ~"Invalid sender"),
    escalus_client:send(Alice, Stanza),
    escalus:assert(is_stream_error, [~"invalid-from", ~""], escalus_client:wait_for_stanza(Alice)),
    escalus:assert(is_stream_end, escalus_client:wait_for_stanza(Alice)),
    escalus_client:wait_for_close(Config, Alice, timer:seconds(1)).

malformed_stream_from_is_stripped(Config) ->
    stream_from_is_stripped(Config, {?MODULE, set_invalid_stream_from}).

unexpected_stream_from_is_stripped(Config) ->
    stream_from_is_stripped(Config, {?MODULE, set_unexpected_stream_from}).

stream_from_is_stripped(Config, SetFrom) ->
    Steps = [SetFrom, start_stream, stream_features, maybe_use_ssl, authenticate, bind, session],
    Config1 = escalus_users:update_userspec(Config, alice, connection_steps, Steps),
    Config2 = escalus_users:update_userspec(Config1, alice, starttls, required),
    Config3 = [{instrumentation_timestamp, instrument_helper:timestamp()} | Config2],
    escalus:fresh_story_with_config(Config3, [{alice, 1}, {bob, 1}],
                                    fun stream_from_is_stripped_story/3).

stream_from_is_stripped_story(Config, Alice, Bob) ->
    ?assert(escalus_tcp:is_using_ssl(Alice#client.rcv_pid)),
    Body = ~"Authenticated sender",
    escalus_client:send(Alice, escalus_stanza:chat_to(Bob, Body)),
    Received = escalus_client:wait_for_stanza(Bob),
    escalus:assert(is_chat_message_from_to,
                   [escalus_client:full_jid(Alice), escalus_client:full_jid(Bob), Body], Received),
    [instrument_helper:assert(Event, Label, fun(#{byte_size := Size}) -> Size > 0 end,
                              #{min_timestamp => ?config(instrumentation_timestamp, Config)})
     || {Event, Label} <- tls_instrumentation_events()].

malformed_from_jid_is_stripped(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {bob, 1}], fun malformed_from_jid_is_stripped_story/2).

malformed_from_jid_is_stripped_story(Alice, Bob) ->
    Body = ~"Invalid sender",
    Stanza = escalus_stanza:chat(~"@invalid", Bob, Body),
    escalus_client:send(Alice, Stanza),
    Received = escalus_client:wait_for_stanza(Bob),
    escalus:assert(is_chat_message_from_to,
                   [escalus_client:full_jid(Alice), escalus_client:full_jid(Bob), Body], Received).

unexpected_from_jid_is_stripped(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {bob, 1}], fun unexpected_from_jid_is_stripped_story/2).

unexpected_from_jid_is_stripped_story(Alice, Bob) ->
    Body = ~"Invalid sender",
    Stanza = escalus_stanza:chat(escalus_client:username(Alice), Bob, Body),
    escalus_client:send(Alice, Stanza),
    Received = escalus_client:wait_for_stanza(Bob),
    escalus:assert(is_chat_message_from_to,
                   [escalus_client:full_jid(Alice), escalus_client:full_jid(Bob), Body], Received).

two_users_can_log_and_chat(Config) ->
    escalus:fresh_story(Config,
                        [{alice, 1}, {bob, 1}], fun(Alice, Bob) ->
        escalus_client:send(Alice, escalus_stanza:chat_to(Bob, <<"Hi!">>)),
        escalus:assert(is_chat_message, [<<"Hi!">>], escalus_client:wait_for_stanza(Bob)),
        escalus_client:send(Bob, escalus_stanza:chat_to(Alice, <<"Hi!">>)),
        escalus:assert(is_chat_message, [<<"Hi!">>], escalus_client:wait_for_stanza(Alice)),

        % Assert that correct events have been executed
        [instrument_helper:assert(Event, Label, fun(#{byte_size := BS}) -> BS > 0;
                                                   (#{time := Time}) -> Time > 0 end)
         || {Event, Label} <- tcp_instrumentation_events() ++ common_instrumentation_events()],
        instrument_helper:assert_not_emitted(tls_instrumentation_events())
    end).

too_big_stanza_is_rejected(Config) ->
    AliceSpec = escalus_fresh:create_fresh_user(Config, alice),
    {ok, Alice, _Features} = escalus_connection:start(AliceSpec),
    BigBody = binary:encode_hex(crypto:strong_rand_bytes(?MAX_STANZA_SIZE)),
    escalus_client:send(Alice, escalus_stanza:chat_to(Alice, BigBody)),
    escalus:assert(is_stream_error, [<<"policy-violation">>, <<>>], escalus_client:wait_for_stanza(Alice)),
    escalus:assert(is_stream_end, escalus_client:wait_for_stanza(Alice)),
    true = escalus_connection:wait_for_close(Alice, timer:seconds(1)).

too_big_opening_tag_is_rejected(Config) ->
    AliceSpec = escalus_fresh:create_fresh_user(Config, alice),
    {ok, Alice, _Features} = escalus_connection:start(AliceSpec, []),
    BigAttrs = #{<<"bigattr">> => binary:encode_hex(crypto:strong_rand_bytes(?MAX_STANZA_SIZE))},
    escalus_client:send(Alice, #xmlel{name = <<"stream:stream">>, attrs = BigAttrs}),
    escalus:assert(is_stream_start, escalus_client:wait_for_stanza(Alice)),
    escalus:assert(is_stream_error, [<<"xml-not-well-formed">>, <<>>],
                   escalus_client:wait_for_stanza(Alice)),
    escalus:assert(is_stream_end, escalus_client:wait_for_stanza(Alice)),
    true = escalus_connection:wait_for_close(Alice, timer:seconds(1)).

message_sent_to_malformed_jid_results_in_error(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {bob, 1}], fun(Alice, Bob) ->
        % Alice sends message with malformed "to"
        Stanza = escalus_client:send_and_wait(Alice,
                                              escalus_stanza:chat_to(<<"@invalid">>, <<"Hi!">>)),
        % Alice receives error
        escalus_assert:is_error(Stanza, <<"modify">>, <<"jid-malformed">>),
        % Alice resends message with proper "to"
        escalus:send(Alice, escalus_stanza:chat_to(Bob, <<"Hi!">>)),
        % Bob gets the message
        escalus_assert:is_chat_message(<<"Hi!">>, escalus_client:wait_for_stanza(Bob))
    end).

invalid_resource_fails_to_log(Config) ->
    AliceSpec = escalus_fresh:create_fresh_user(Config, alice),
    Steps = [start_stream, stream_features, authenticate],
    {ok, Alice, _Features} = escalus_connection:start(AliceSpec, Steps),
    BindStanza = escalus_stanza:bind(?BAD_RESOURCE),
    escalus_connection:send(Alice, BindStanza),
    Response = escalus_client:wait_for_stanza(Alice),
    escalus_assert:is_error(Response, <<"modify">>, <<"bad-request">>),
    escalus_connection:stop(Alice).

verify_session_establishment_is_not_announced(Config) ->
    MaybeSessionFeature = start_connection_maybe_get_session_feature(Config),
    ?assertEqual(undefined, MaybeSessionFeature).

verify_session_establishment_is_announced(Config) ->
    MaybeSessionFeature = start_connection_maybe_get_session_feature(Config),
    ?assertNotEqual(undefined, MaybeSessionFeature).

start_connection_maybe_get_session_feature(Config) ->
    Steps = [start_stream, stream_features],
    AliceSpec = escalus_fresh:create_fresh_user(Config, alice),
    {ok, Client = #client{props = Props}, _} = escalus_connection:start(AliceSpec, Steps),
    ok = escalus_auth:auth_plain(Client, Props),
    escalus_connection:reset_parser(Client),
    Client1 = escalus_session:start_stream(Client),
    Features = escalus_connection:get_stanza(Client1, wait_for_features),
    escalus_connection:stop(Client1),
    exml_query:path(Features, [{element_with_ns, <<"session">>, ?NS_SESSION}]).

%%--------------------------------------------------------------------
%% helpers
%%--------------------------------------------------------------------

stream_start(Client) ->
    Server = escalus_utils:get_server(Client),
    From = escalus_utils:get_jid(Client),
    stream_start(Server, From).

stream_start(Server, From) ->
    #xmlstreamstart{name = <<"stream:stream">>,
                    attrs = #{<<"to">> => Server,
                             <<"from">> => From,
                             <<"version">> => <<"1.0">>,
                             <<"xml:lang">> => <<"en">>,
                             <<"xmlns">> => <<"jabber:client">>,
                             <<"xmlns:stream">> => <<"http://etherx.jabber.org/streams">>}}.

set_matching_stream_from(Client, Features) ->
    set_stream_from(Client, Features, escalus_client:short_jid(Client)).

set_invalid_stream_from(Client, Features) ->
    set_stream_from(Client, Features, ~"@invalid").

set_unexpected_stream_from(Client, Features) ->
    set_stream_from(Client, Features, escalus_client:username(Client)).

set_stream_from(Client = #client{props = Props}, Features, From) ->
    Attrs = proplists:get_value(stream_attrs, Props, #{}),
    NewProps = lists:keystore(stream_attrs, 1, Props, {stream_attrs, Attrs#{~"from" => From}}),
    {Client#client{props = NewProps}, Features}.

assert_stream_error_and_close(Alice, Condition) ->
    [Error, End] = escalus_client:wait_for_stanzas(Alice, 2),
    escalus:assert(is_stream_error, [Condition, ~""], Error),
    escalus:assert(is_stream_end, End),
    true = escalus_connection:wait_for_close(Alice, timer:seconds(1)).

reset_stream_from(Client = #client{props = Props}, Features) ->
    Attrs = proplists:get_value(stream_attrs, Props, #{}),
    NewProps = lists:keystore(stream_attrs, 1, Props, {stream_attrs, maps:remove(~"from", Attrs)}),
    {Client#client{props = NewProps}, Features}.

starttls_without_features(Client, _Features) ->
    {escalus_session:starttls(Client), []}.

authenticate_without_restart(Client = #client{props = Props}, _Features) ->
    ?assert(escalus_tcp:is_using_ssl(Client#client.rcv_pid)),
    ok = escalus_auth:auth_plain(Client, Props),
    escalus_connection:reset_parser(Client),
    {Client, []}.

save_c2s_listener(Config) ->
    C2SPort = ct:get_config({hosts, mim, c2s_port}),
    [C2SListener] = mongoose_helper:get_listeners(mim(), #{port => C2SPort, module => mongoose_c2s_listener}),
    [{c2s_listener, C2SListener} | Config].

restore_c2s_listener(Config) ->
    C2SListener = ?config(c2s_listener, Config),
    mongoose_helper:restart_listener(mim(), C2SListener).

configure_c2s_listener(Config, ExtraC2SOpts) ->
    C2SListener = ?config(c2s_listener, Config),
    NewC2SListener = maps:merge(C2SListener, ExtraC2SOpts),
    mongoose_helper:restart_listener(mim(), NewC2SListener).

escalus_start(Cfg, FlatCDs) ->
    {_, RClients} = lists:foldl(
        fun({UserSpec, BaseResource}, {N, Acc}) ->
                Resource = escalus_overridables:do(Cfg, modify_resource, [BaseResource],
                                                   {escalus_utils, identity}),
                {ok, Client} = escalus_client:start(Cfg, UserSpec, Resource),
                {N+1, [Client|Acc]}
        end, {1, []}, FlatCDs),
    Clients = lists:reverse(RClients),
    [ escalus_assert:has_no_stanzas(Client) || Client <- Clients ],
    Clients.

instrumentation_events() ->
    lists:filter(fun is_event_tested/1, instrument_helper:declared_events(mongoose_c2s, [])).

is_event_tested({c2s_auth_failed, _Labels}) -> false; % tested in metrics_session_SUITE
is_event_tested({_Event, #{host_type := HostType}}) -> HostType =:= domain_helper:host_type();
is_event_tested({_Event, _Labels}) -> true.

tcp_instrumentation_events() ->
    [{tcp_data_out, #{connection_type => c2s}},
     {tcp_data_in, #{connection_type => c2s}}].

tls_instrumentation_events() ->
    [{tls_data_out, #{connection_type => c2s}},
     {tls_data_in, #{connection_type => c2s}}].

common_instrumentation_events() ->
    HostType = domain_helper:host_type(),
    [{c2s_message_processed, #{host_type => HostType}},
     {xmpp_element_in, #{connection_type => c2s, host_type => HostType}},
     {xmpp_element_out, #{connection_type => c2s, host_type => HostType}}].
