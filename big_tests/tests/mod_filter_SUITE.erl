-module(mod_filter_SUITE).
-moduledoc "Tests for user-originating stanza filtering".

-compile([export_all, nowarn_export_all]).

-include_lib("stdlib/include/assert.hrl").
-include_lib("exml/include/exml.hrl").

-import(config_parser_helper,
        [mod_config/2, mod_config_with_auto_backend/1, example_mod_filter_rules/0]).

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
     alice_cannot_send_to_bob_with_different_suffix,
     alice_cannot_send_to_bob_on_different_server,
     alice_cannot_send_to_kate,
     kate_cannot_send_to_alice,
     alice_can_send_to_alice,
     alice_can_set_presence,
     kate_cannot_set_presence,
     alice_cannot_send_iq_result_to_kate,
     alice_cannot_send_error_to_kate,
     kate_can_use_stream_management,
     alice_can_ping_server,
     kate_cannot_ping_server,
     alice_cannot_ping_other_server,
     alice_can_send_to_component,
     alice_can_send_to_subdomain_component,
     kate_cannot_send_to_component,
     alice_cannot_send_to_component_on_different_server,
     alice_cannot_send_to_subdomain_component_on_different_server,
     alice_cannot_send_to_muc_light,
     alice_cannot_send_to_unknown_subdomain].

blacklist_tests() ->
    [alice_cannot_send_to_bob_from_res1,
     alice_can_send_to_bob_from_res2,
     alice_can_send_to_bob_at_other_resource,
     alice_can_ping_server].

init_per_suite(Config) ->
    escalus:init_per_suite(Config).

end_per_suite(Config) ->
    escalus_fresh:clean(),
    escalus:end_per_suite(Config).

init_per_group(GroupName, Config) ->
    RequiredModules = required_modules(GroupName),
    Config1 = dynamic_modules:save_modules(maps:keys(RequiredModules), Config),
    maps:foreach(fun dynamic_modules:ensure_modules/2, RequiredModules),
    Config1.

end_per_group(_GroupName, Config) ->
    dynamic_modules:restore_modules(Config).

init_per_testcase(CaseName, Config) ->
    Config1 = [{escalus_overrides, [{start_ready_clients, fun start_clients/2}]} | Config],
    escalus:init_per_testcase(CaseName, update_user_specs(CaseName, Config1)).

update_user_specs(alice_can_send_to_bob_from_res2, Config) ->
    escalus_users:update_userspec(Config, alice, resource, ~"res2");
update_user_specs(alice_can_send_to_bob_at_other_resource, Config) ->
    escalus_users:update_userspec(Config, bob, resource, ~"other");
update_user_specs(alice_cannot_send_to_bob_with_different_suffix, Config) ->
    escalus_users:update_userspec(Config, bob, username, ~"bob_other");
update_user_specs(alice_cannot_send_to_bob_on_different_server, Config) ->
    Config1 = escalus_users:update_userspec(Config, bob, host, escalus_users:get_host(Config, bob)),
    escalus_users:update_userspec(Config1, bob, server, domain_helper:secondary_domain());
update_user_specs(_CaseName, Config) ->
    Config.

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
     {mod_stream_management,
      mod_config(mod_stream_management, #{backend => ct_helper:get_internal_database(),
                                          ack_freq => never})},
     {mod_muc_light, mod_config_with_auto_backend(mod_muc_light)},
     {mod_filter, #{rules => rules(GroupName)}}].

common_modules() ->
    [{mod_ping, mod_config(mod_ping, #{})}].

rules(whitelist_filtering) ->
    example_mod_filter_rules();
rules(blacklist_filtering) ->
    [#{stanza_name => ~"message",
       sender => #{server => domain_helper:domain(), resource => ~"res1"},
       recipient => #{host_type => domain_helper:host_type(),
                      server_type => domain,
                      resource_regexp => ~"^res[0-9]+$"},
       action => deny}].

%% Whitelist rule 1: Alice and Bob can communicate with each other, and with themselves

alice_can_send_to_bob(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {bob, 1}], fun chat/2).

bob_can_send_to_alice(Config) ->
    escalus:fresh_story(Config, [{bob, 1}, {alice, 1}], fun chat/2).

alice_cannot_send_to_bob_with_different_suffix(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {bob, 1}], fun cannot_chat/2).

alice_cannot_send_to_bob_on_different_server(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {bob, 1}], fun cannot_chat/2).

alice_cannot_send_to_kate(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {kate, 1}], fun cannot_chat/2).

kate_cannot_send_to_alice(Config) ->
    escalus:fresh_story(Config, [{kate, 1}, {alice, 1}], fun cannot_chat/2).

alice_can_send_to_alice(Config) ->
    escalus:fresh_story(Config, [{alice, 1}], fun send_to_self/1).

alice_can_set_presence(Config) ->
    escalus:fresh_story(Config, [{alice, 1}], fun set_presence/1).

kate_cannot_set_presence(Config) ->
    escalus:fresh_story(Config, [{kate, 1}], fun cannot_set_presence/1).

alice_cannot_send_iq_result_to_kate(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {kate, 1}], fun cannot_send_iq_result/2).

alice_cannot_send_error_to_kate(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {kate, 1}], fun cannot_send_error/2).

kate_can_use_stream_management(Config) ->
    escalus:fresh_story(Config, [{kate, 1}], fun use_stream_management/1).

%% Whitelist rule 2: Alice and Bob can send to their server

alice_can_ping_server(Config) ->
    escalus:fresh_story(Config, [{alice, 1}], fun ping_server/1).

kate_cannot_ping_server(Config) ->
    escalus:fresh_story(Config, [{kate, 1}], fun cannot_ping_server/1).

alice_cannot_ping_other_server(Config) ->
    escalus:fresh_story(Config, [{alice, 1}], fun cannot_ping_other_server/1).

%% Whitelist rule 3: Alice and Bob can send to a subdomain component connected to their domain

alice_can_send_to_component(Config) ->
    escalus:fresh_story(Config, [{alice, 1}], fun send_to_component/1).

alice_can_send_to_subdomain_component(Config) ->
    escalus:fresh_story(Config, [{alice, 1}], fun send_to_subdomain_component/1).

kate_cannot_send_to_component(Config) ->
    escalus:fresh_story(Config, [{kate, 1}], fun cannot_send_to_component/1).

alice_cannot_send_to_component_on_different_server(Config) ->
    escalus:fresh_story(Config, [{alice, 1}], fun cannot_send_to_other_component/1).

alice_cannot_send_to_subdomain_component_on_different_server(Config) ->
    escalus:fresh_story(Config, [{alice, 1}], fun cannot_send_to_other_subdomain_component/1).

alice_cannot_send_to_muc_light(Config) ->
    escalus:fresh_story(Config, [{alice, 1}], fun cannot_query_muc_light/1).

alice_cannot_send_to_unknown_subdomain(Config) ->
    escalus:fresh_story(Config, [{alice, 1}], fun cannot_query_unknown_subdomain/1).

%% Blacklist rule

alice_cannot_send_to_bob_from_res1(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {bob, 1}], fun cannot_chat/2).

alice_can_send_to_bob_from_res2(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {bob, 1}], fun chat/2).

alice_can_send_to_bob_at_other_resource(Config) ->
    escalus:fresh_story(Config, [{alice, 1}, {bob, 1}], fun chat/2).

%% Test helpers

start_clients(Config, Specs) ->
    [start_client_without_presence(Config, UserSpec, Resource) || {UserSpec, Resource} <- Specs].

start_client_without_presence(Config, UserSpec, BaseResource) ->
    Resource = proplists:get_value(resource, UserSpec, BaseResource),
    {ok, Client} = escalus_client:start(Config, UserSpec, Resource),
    Client.

cannot_chat(Sender, Recipient) ->
    cannot_chat(Sender, Recipient, Recipient).

send_to_self(Client) ->
    chat(Client, Client).

chat(Sender, Recipient) ->
    Message = ~"Hello!",
    escalus:send(Sender, escalus_stanza:chat_to(Recipient, Message)),
    escalus:assert(is_chat_message, [Message], escalus:wait_for_stanza(Recipient)).

set_presence(Client) ->
    escalus:send(Client, escalus_stanza:presence(~"available")),
    escalus:assert(is_presence_with_type, [~"available"], escalus:wait_for_stanza(Client)).

cannot_set_presence(Client) ->
    escalus:send(Client, escalus_stanza:presence(~"available")),
    %% mod_presence drops the error because the session has no presence state yet.
    [] = escalus:wait_for_stanzas(Client, 1, 200).

cannot_send_iq_result(Alice, Kate) ->
    Result = escalus_stanza:iq(escalus_client:full_jid(Kate), ~"result", []),
    escalus:send(Alice, Result),
    [] = escalus:wait_for_stanzas(Alice, 1, 200), % IQ results are filtered silently
    escalus_assert:has_no_stanzas(Kate).

cannot_send_error(Alice, Kate) ->
    Error = escalus_stanza:error_element(~"cancel", ~"service-unavailable"),
    Message = #xmlel{name = ~"message",
                     attrs = #{~"to" => escalus_client:full_jid(Kate), ~"type" => ~"error"},
                     children = [Error]},
    escalus:send(Alice, Message),
    [] = escalus:wait_for_stanzas(Alice, 1, 200), % errors are filtered silently
    escalus_assert:has_no_stanzas(Kate).

use_stream_management(Client) ->
    escalus:send(Client, escalus_stanza:enable_sm()),
    escalus:assert(is_sm_enabled, escalus:wait_for_stanza(Client)),
    escalus:send(Client, escalus_stanza:sm_request()),
    escalus:assert(is_sm_ack, [0], escalus:wait_for_stanza(Client)),

    %% Send and receive one stanza, checking that filtering is enabled as well
    cannot_ping_server(Client),
    escalus:send(Client, escalus_stanza:sm_request()),
    escalus:assert(is_sm_ack, [1], escalus:wait_for_stanza(Client)).

ping_server(Alice) ->
    Request = escalus_stanza:ping_request(escalus_client:server(Alice)),
    escalus:send(Alice, Request),
    escalus:assert(is_iq_result, [Request], escalus:wait_for_stanza(Alice)).

cannot_ping_server(Client) ->
    cannot_ping_server(Client, escalus_client:server(Client)).

cannot_ping_other_server(Alice) ->
    cannot_ping_server(Alice, domain_helper:secondary_domain()).

cannot_ping_server(Client, Server) ->
    Request = escalus_stanza:ping_request(Server),
    escalus:send(Client, Request),
    Response = escalus:wait_for_stanza(Client),
    escalus:assert(is_iq_error, [Request], Response),
    assert_filtered(Response).

send_to_component(Alice) ->
    send_to_component(Alice, fun component_helper:connect_component/1).

send_to_subdomain_component(Alice) ->
    send_to_component(Alice, fun component_helper:connect_component_subdomain/1).

send_to_component(Alice, Connect) ->
    Spec = component_helper:spec(filter_component),
    {Component, Address, _} = Connect(Spec),
    try
        Message = ~"Hello!",
        escalus:send(Alice, escalus_stanza:chat_to(Address, Message)),
        escalus:assert(is_chat_message, [Message], escalus:wait_for_stanza(Component))
    after
        component_helper:disconnect_component(Component, Address)
    end.

cannot_send_to_component(Client) ->
    cannot_send_to_component(Client, escalus_client:server(Client)).

cannot_send_to_other_component(Alice) ->
    cannot_send_to_component(Alice, domain_helper:secondary_domain()).

cannot_send_to_other_subdomain_component(Alice) ->
    Connect = fun component_helper:connect_component_subdomain/1,
    cannot_send_to_component(Alice, domain_helper:secondary_domain(), Connect).

cannot_send_to_component(Client, Server) ->
    cannot_send_to_component(Client, Server, fun component_helper:connect_component/1).

cannot_send_to_component(Client, Server, Connect) ->
    Spec = lists:keyreplace(server, 1, component_helper:spec(filter_component), {server, Server}),
    {Component, Address, _} = Connect(Spec),
    try
        cannot_chat(Client, Address, Component)
    after
        component_helper:disconnect_component(Component, Address)
    end.

cannot_chat(Sender, Address, Recipient) ->
    escalus:send(Sender, escalus_stanza:chat_to(Address, ~"Hello!")),
    assert_filtered(escalus:wait_for_stanza(Sender)),
    [] = escalus:wait_for_stanzas(Recipient, 1, 200).

cannot_query_muc_light(Alice) ->
    cannot_query_domain(Alice, muc_light_helper:muc_host()).

cannot_query_unknown_subdomain(Alice) ->
    cannot_query_domain(Alice, <<"unknown.", (escalus_client:server(Alice))/binary>>).

cannot_query_domain(Sender, Domain) ->
    Request = escalus_stanza:disco_info(Domain),
    escalus:send(Sender, Request),
    Response = escalus:wait_for_stanza(Sender),
    escalus:assert(is_iq_error, [Request], Response),
    assert_filtered(Response).

assert_filtered(Stanza) ->
    escalus:assert(is_error, [~"cancel", ~"service-unavailable"], Stanza),
    Text = exml_query:path(Stanza, [{element, ~"error"}, {element, ~"text"}, cdata]),
    ?assertEqual(~"Filtered by the server", Text).
