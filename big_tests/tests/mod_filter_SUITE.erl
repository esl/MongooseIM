-module(mod_filter_SUITE).
-moduledoc "Tests for user-originating stanza filtering".

-compile([export_all, nowarn_export_all]).

-include_lib("stdlib/include/assert.hrl").
-include_lib("exml/include/exml.hrl").

suite() ->
    distributed_helper:require_rpc_nodes([mim]) ++ escalus:suite().

all() ->
    [{group, whitelist_filtering}, {group, blacklist_filtering}].

groups() ->
    [{whitelist_filtering, [parallel], whitelist_tests()},
     {blacklist_filtering, [parallel], blacklist_tests()}].

whitelist_tests() ->
    [alice_can_send_to_bob,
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
     alice_cannot_send_to_muc_light].

blacklist_tests() ->
    [alice_cannot_send_to_bob_from_res1,
     alice_can_send_to_bob_from_res2,
     alice_can_send_to_bob_at_other_resource,
     alice_can_ping_server,
     filtered_errors_are_silent].

init_per_suite(Config) ->
    escalus:init_per_suite(Config).

end_per_suite(Config) ->
    escalus:end_per_suite(Config).

init_per_group(GroupName, Config) ->
    RequiredModules = required_modules(GroupName),
    Config1 = dynamic_modules:save_modules(maps:keys(RequiredModules), Config),
    maps:foreach(fun dynamic_modules:ensure_modules/2, RequiredModules),
    Config1.

end_per_group(_GroupName, Config) ->
    escalus_fresh:clean(),
    dynamic_modules:restore_modules(Config),
    Config.

init_per_testcase(CaseName, Config) ->
    Config1 = escalus_overridables:override(Config, start_ready_clients,
                                            fun start_clients_without_presence/2),
    escalus:init_per_testcase(CaseName, Config1).

end_per_testcase(CaseName, Config) ->
    escalus:end_per_testcase(CaseName, Config).

required_modules(GroupName) ->
    HostType = domain_helper:host_type(),
    Spec = #{HostType => primary_modules(GroupName) ++ common_modules()},
    case domain_helper:secondary_host_type() of
        HostType -> Spec;
        SecondaryHostType -> Spec#{SecondaryHostType => common_modules()}
    end.

primary_modules(GroupName) ->
    [{mod_presence, #{}},
     {mod_muc_light, config_parser_helper:mod_config_with_auto_backend(mod_muc_light)},
     {mod_filter, #{rules => rules(GroupName)}}].

common_modules() ->
    [{mod_ping, config_parser_helper:mod_config(mod_ping, #{})}].

rules(whitelist_filtering) ->
    config_parser_helper:example_mod_filter_rules();
rules(blacklist_filtering) ->
    [#{stanza_type => message,
       sender => #{server => domain_helper:domain(), resource => ~"res1"},
       recipient => #{host_type => domain_helper:host_type(),
                      server_type => domain,
                      resource_regexp => ~"^res[0-9]+$"},
       action => deny}].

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

%% Blacklist filtering.

alice_cannot_send_to_bob_from_res1(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {bob, 1}], fun cannot_send_chat/2).

alice_can_send_to_bob_from_res2(Config) ->
    escalus:fresh_story(Config, [{alice, 2}, {bob, 1}], fun send_chat_from_second_resource/3).

alice_can_send_to_bob_at_other_resource(Config) ->
    Config1 = escalus_overridables:override(Config, modify_resource, fun rename_second_resource/1),
    escalus:fresh_story(Config1, [{alice, 1}, {bob, 2}], fun send_chat_to_second_resource/3).

filtered_errors_are_silent(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {bob, 1}], fun send_filtered_error/2).

%% Test helpers

start_clients_without_presence(Config, Specs) ->
    [start_client_without_presence(Config, UserSpec, Resource) || {UserSpec, Resource} <- Specs].

start_client_without_presence(Config, UserSpec, BaseResource) ->
    Resource = escalus_overridables:do(Config, modify_resource, [BaseResource],
                                       {escalus_utils, identity}),
    {ok, Client} = escalus_client:start(Config, UserSpec, Resource),
    Client.

rename_second_resource(~"res2") -> ~"other";
rename_second_resource(Resource) -> Resource.

send_chat_from_second_resource(_Alice1, Alice2, Bob) ->
    send_chat(Alice2, Bob).

send_chat_to_second_resource(Alice, _Bob1, Bob2) ->
    send_chat(Alice, Bob2).

send_filtered_error(Alice, Bob) ->
    Error = escalus_stanza:error_element(~"cancel", ~"service-unavailable"),
    Message = #xmlel{name = ~"message",
                     attrs = #{~"to" => escalus_client:full_jid(Bob), ~"type" => ~"error"},
                     children = [Error]},
    escalus:send(Alice, Message),
    [] = escalus:wait_for_stanzas(Alice, 1, 500),
    [] = escalus:wait_for_stanzas(Bob, 1, 500).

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
