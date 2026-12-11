-module(mod_filter_SUITE).
-moduledoc "Tests for user-originating stanza filtering".

-compile([export_all, nowarn_export_all]).

-include_lib("stdlib/include/assert.hrl").

suite() ->
    distributed_helper:require_rpc_nodes([mim]) ++ escalus:suite().

all() ->
    [{group, filtering}].

groups() ->
    [{filtering, [parallel], [alice_can_send_to_bob,
                              bob_can_send_to_alice,
                              alice_can_send_to_alice,
                              alice_can_set_presence,
                              alice_cannot_send_to_bob_with_different_suffix,
                              alice_cannot_send_to_bob_on_different_server,
                              alice_cannot_send_to_kate,
                              kate_cannot_send_to_alice,
                              kate_cannot_set_presence,
                              alice_can_ping_server,
                              kate_cannot_ping_server,
                              alice_cannot_ping_other_server,
                              alice_can_send_to_component,
                              kate_cannot_send_to_component,
                              alice_cannot_send_to_component_on_different_server,
                              alice_cannot_send_to_muc_light]}].

init_per_suite(Config) ->
    RequiredModules = required_modules(),
    Config1 = dynamic_modules:save_modules(maps:keys(RequiredModules), Config),
    maps:foreach(fun dynamic_modules:ensure_modules/2, RequiredModules),
    escalus:init_per_suite(Config1).

end_per_suite(Config) ->
    escalus_fresh:clean(),
    dynamic_modules:restore_modules(Config),
    escalus:end_per_suite(Config).

init_per_testcase(CaseName, Config) ->
    Config1 = escalus_overridables:override(Config, start_ready_clients,
                                            fun start_clients_without_presence/2),
    escalus:init_per_testcase(CaseName, Config1).

end_per_testcase(CaseName, Config) ->
    escalus:end_per_testcase(CaseName, Config).

required_modules() ->
    HostType = domain_helper:host_type(),
    Spec = #{HostType => primary_modules() ++ common_modules()},
    case domain_helper:secondary_host_type() of
        HostType -> Spec;
        SecondaryHostType -> Spec#{SecondaryHostType => common_modules()}
    end.

primary_modules() ->
    [{mod_presence, #{}},
     {mod_muc_light, config_parser_helper:mod_config_with_auto_backend(mod_muc_light)},
     {mod_filter, #{rules => config_parser_helper:example_mod_filter_rules()}}].

common_modules() ->
    [{mod_ping, config_parser_helper:mod_config(mod_ping, #{})}].

%% Rule 1: Matching users on the same server.

alice_can_send_to_bob(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {bob, 1}], fun send_chat/2).

bob_can_send_to_alice(Config) ->
    escalus:fresh_story(Config, [{bob, 1}, {alice, 1}], fun send_chat/2).

alice_can_send_to_alice(Config) ->
    escalus:fresh_story(Config, [{alice, 1}], fun send_chat_to_self/1).

alice_can_set_presence(Config) ->
    escalus:fresh_story(Config, [{alice, 1}], fun set_presence/1).

alice_cannot_send_to_bob_with_different_suffix(Config) ->
    Config1 = escalus_users:update_userspec(Config, bob, username, ~"bob_other"),
    escalus:fresh_story(Config1, [{alice, 1}, {bob, 1}], fun cannot_send_chat/2).

alice_cannot_send_to_bob_on_different_server(Config) ->
    Config1 = escalus_users:update_userspec(Config, bob, host, escalus_users:get_host(Config, bob)),
    Config2 = escalus_users:update_userspec(Config1, bob, server, domain_helper:secondary_domain()),
    escalus:fresh_story(Config2, [{alice, 1}, {bob, 1}], fun cannot_send_chat/2).

alice_cannot_send_to_kate(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {kate, 1}], fun cannot_send_chat/2).

kate_cannot_send_to_alice(Config) ->
    escalus:fresh_story(Config, [{kate, 1}, {alice, 1}], fun cannot_send_chat/2).

kate_cannot_set_presence(Config) ->
    escalus:fresh_story(Config, [{kate, 1}], fun cannot_set_presence/1).

%% Rule 2: Sending to the user's server.

alice_can_ping_server(Config) ->
    escalus:fresh_story(Config, [{alice, 1}], fun ping_server/1).

kate_cannot_ping_server(Config) ->
    escalus:fresh_story(Config, [{kate, 1}], fun cannot_ping_server/1).

alice_cannot_ping_other_server(Config) ->
    escalus:fresh_story(Config, [{alice, 1}], fun cannot_ping_other_server/1).

%% Rule 3: Sending to components below the user's server.

alice_can_send_to_component(Config) ->
    escalus:fresh_story(Config, [{alice, 1}], fun send_chat_to_component/1).

kate_cannot_send_to_component(Config) ->
    escalus:fresh_story(Config, [{kate, 1}], fun cannot_send_to_component/1).

alice_cannot_send_to_component_on_different_server(Config) ->
    escalus:fresh_story(Config, [{alice, 1}], fun cannot_send_to_other_component/1).

alice_cannot_send_to_muc_light(Config) ->
    escalus:fresh_story(Config, [{alice, 1}], fun cannot_query_muc_light/1).

%% Test helpers

start_clients_without_presence(Config, [{UserSpec, Resource}]) ->
    {ok, Client} = escalus_client:start(Config, UserSpec, Resource),
    [Client].

send_chat_to_self(Client) ->
    send_chat(Client, Client).

send_chat_to_component(Alice) ->
    Spec = component_helper:spec(filter_component),
    {Component, Address, _} = component_helper:connect_component(Spec),
    try
        Message = ~"Hello!",
        escalus:send(Alice, escalus_stanza:chat_to(Address, Message)),
        escalus:assert(is_chat_message, [Message], escalus:wait_for_stanza(Component))
    after
        component_helper:disconnect_component(Component, Address)
    end.

cannot_send_to_other_component(Alice) ->
    cannot_send_to_component(Alice, domain_helper:secondary_domain()).

cannot_send_to_component(Client) ->
    cannot_send_to_component(Client, escalus_client:server(Client)).

cannot_send_to_component(Client, Server) ->
    Spec = lists:keyreplace(server, 1, component_helper:spec(filter_component), {server, Server}),
    {Component, Address, _} = component_helper:connect_component(Spec),
    try
        cannot_send_chat(Client, Address, Component)
    after
        component_helper:disconnect_component(Component, Address)
    end.

cannot_query_muc_light(Alice) ->
    Request = escalus_stanza:disco_info(muc_light_helper:muc_host()),
    escalus:send(Alice, Request),
    Response = escalus:wait_for_stanza(Alice),
    escalus:assert(is_iq_error, [Request], Response),
    assert_filtered(Response).

send_chat(Sender, Recipient) ->
    Message = ~"Hello!",
    escalus:send(Sender, escalus_stanza:chat_to(Recipient, Message)),
    escalus:assert(is_chat_message, [Message], escalus:wait_for_stanza(Recipient)).

cannot_send_chat(Sender, Recipient) ->
    cannot_send_chat(Sender, Recipient, Recipient).

cannot_send_chat(Sender, Address, Recipient) ->
    escalus:send(Sender, escalus_stanza:chat_to(Address, ~"Hello!")),
    assert_filtered(escalus:wait_for_stanza(Sender)),
    [] = escalus:wait_for_stanzas(Recipient, 1, 500).

ping_server(Alice) ->
    Request = escalus_stanza:ping_request(escalus_client:server(Alice)),
    escalus:send(Alice, Request),
    escalus:assert(is_iq_result, [Request], escalus:wait_for_stanza(Alice)).

cannot_ping_other_server(Alice) ->
    cannot_ping_server(Alice, domain_helper:secondary_domain()).

cannot_ping_server(Client) ->
    cannot_ping_server(Client, escalus_client:server(Client)).

cannot_ping_server(Client, Server) ->
    Request = escalus_stanza:ping_request(Server),
    escalus:send(Client, Request),
    Response = escalus:wait_for_stanza(Client),
    escalus:assert(is_iq_error, [Request], Response),
    assert_filtered(Response).

set_presence(Client) ->
    escalus:send(Client, escalus_stanza:presence(~"available")),
    escalus:assert(is_presence_with_type, [~"available"], escalus:wait_for_stanza(Client)).

cannot_set_presence(Client) ->
    escalus:send(Client, escalus_stanza:presence(~"available")),
    %% Incoming presence errors are dropped before the client has any presence state.
    [] = escalus:wait_for_stanzas(Client, 1, 500).

assert_filtered(Stanza) ->
    escalus:assert(is_error, [~"cancel", ~"service-unavailable"], Stanza),
    Text = exml_query:path(Stanza, [{element, ~"error"}, {element, ~"text"}, cdata]),
    ?assertEqual(~"Filtered by the server", Text).
