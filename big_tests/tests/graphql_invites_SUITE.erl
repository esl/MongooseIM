-module(graphql_invites_SUITE).
-include_lib("stdlib/include/assert.hrl").

% elp:ignore W0054
-compile([export_all, nowarn_export_all]).

-import(distributed_helper, [mim/0, rpc/4]).
-import(domain_helper, [domain/0, host_type/0, secondary_domain/0]).
-import(graphql_helper, [execute_command/4, get_bad_request/1, get_err_code/1, get_not_loaded/1,
                         get_unauthorized/1, user_to_bin/1]).
-import(invites_helper, [create_account_invite/1,
                         create_account_invite/3,
                         create_reset_token/2,
                         create_roster_invite/1]).

%-include_lib("stdlib/include/assert.hrl").
%-include_lib("jid/include/jid.hrl").
-include("../../include/mod_invites.hrl").

-define(NONEXISTING_DOMAIN, <<"inexistantdomain.local">>).

suite() ->
    distributed_helper:require_rpc_nodes([mim]) ++ escalus:suite().

all() ->
    [{group, admin_http},
     {group, admin_cli},
     {group, domain_admin}].

groups() ->
    [{admin_http, [], admin_groups()},
     {admin_cli, [], admin_groups()},
     {domain_admin, [], domain_admin_groups()},
     {admin_invites, [], admin_invites_tests()},
     {admin_invites_not_configured, [], admin_invites_not_configured_tests()},
     {domain_admin_invites, [], domain_admin_invites_tests()},
     {domain_admin_invites_not_configured, [], admin_invites_not_configured_tests()}].

admin_groups() ->
    [{group, admin_invites},
     {group, admin_invites_not_configured}].

domain_admin_groups() ->
    [{group, domain_admin_invites},
     {group, domain_admin_invites_not_configured}].

admin_invites_tests() ->
    [admin_generate_invite,
     admin_generate_invite_with_username,
     admin_generate_invite_nonexisting,
     admin_list_invites,
     admin_list_invites_nonexisting,
     admin_delete_invite_by_token,
     admin_delete_invite_by_token_nonexisting,
     admin_expire_invite_by_token,
     admin_expire_invite_by_token_nonexisting,
     admin_expire_invites,
     admin_expire_invites_nonexisting,
     admin_cleanup_expired,
     admin_cleanup_expired_nonexisting,
     admin_generate_reset_token,
     admin_generate_reset_token_nonexisting
    ].

admin_invites_not_configured_tests() ->
    [admin_generate_invite_not_configured,
     admin_list_invites_not_configured,
     admin_expire_invite_not_configured,
     admin_expire_invites_not_configured,
     admin_delete_invite_not_configured,
     admin_cleanup_expired_not_configured,
     admin_generate_reset_token_not_configured
    ].

domain_admin_invites_tests() ->
    [domain_admin_generate_invite_no_permission,
     domain_admin_list_invites_no_permission,
     domain_admin_expire_invite_no_permission,
     domain_admin_expire_invites_no_permission,
     domain_admin_delete_invite_no_permission,
     domain_admin_cleanup_expired_no_permission,
     domain_admin_generate_reset_token_no_permission
    ].

%% Setup & Teardown

init_per_suite(Config) ->
    case mongoose_helper:is_rdbms_enabled(domain_helper:host_type()) of
        true ->
            Config1 = ejabberd_node_utils:init(mim(), Config),
            Config2 = escalus:init_per_suite(Config1),
            dynamic_modules:save_modules(host_type(), Config2);
        false ->
            {skip, "RDBMS not enabled"}
    end.

end_per_suite(Config) ->
    dynamic_modules:restore_modules(Config),
    escalus:end_per_suite(Config).

init_per_group(admin_http, Config) ->
    graphql_helper:init_admin_handler(Config);
init_per_group(admin_cli, Config) ->
    graphql_helper:init_admin_cli(Config);
init_per_group(domain_admin, Config) ->
    graphql_helper:init_domain_admin_handler(Config);
init_per_group(Group, Config) when Group == admin_invites;
                                   Group == domain_admin_invites ->
    ensure_module_started([mod_register, mod_roster, mod_adhoc,  mod_invites]),
    [{module_running, mod_invites} | Config];
init_per_group(Group, Config) when Group == admin_invites_not_configured;
                                   Group == domain_admin_invites_not_configured ->
    ensure_module_stopped(mod_invites),
    [{module_running, false} | Config].

end_per_group(Group, _Config) when Group == admin_http;
                                   Group == admin_cli;
                                   Group == domain_admin ->
    graphql_helper:clean(),
    escalus_fresh:clean();
end_per_group(_Group, _Config) ->
    escalus_fresh:clean().

% elp:ignore W0008 (unreachable_test)
ensure_module_started(Modules) ->
    ModOpts =
        [begin
             Opts = config_parser_helper:mod_config_with_auto_backend(
                      Module,
                      config_parser_helper:default_mod_config(Module)),
             {Module, Opts}
         end
         || Module <- Modules],
    dynamic_modules:ensure_modules(host_type(), ModOpts).

% elp:ignore W0008 (unreachable_test)
ensure_module_stopped(Module) ->
    dynamic_modules:ensure_modules(host_type(), [{Module, stopped}]).

init_per_testcase(TestCase, Config) ->
    escalus:init_per_testcase(TestCase, Config).

end_per_testcase(TestCase, Config) ->
    case proplists:get_value(module_running, Config, false) of
        false -> ok;
        Module -> rpc(mim(), get_backend(Module), clear_all, [host_type()])
    end,
    escalus:end_per_testcase(TestCase, Config).

% elp:ignore W0008 (unreachable_test)
get_backend(Module) ->
    % elp:ignore W0023 (atoms_exhaustion)
    list_to_atom(atom_to_list(Module) ++ "_backend").

%% Tests

admin_generate_invite(Config) ->
    Domain = domain_helper:domain(),
    Res = generate_invite(Domain, null, Config),
    ?assertMatch(#{<<"valid">> := true, <<"token">> := _, <<"account_name">> := <<>>},
                 get_ok_value(generateInvite, Res)).

admin_generate_invite_with_username(Config) ->
    Domain = domain_helper:domain(),
    Res1 = generate_invite(Domain, <<"juliet">>, Config),
    ?assertMatch(#{<<"valid">> := true, <<"token">> := _, <<"account_name">> := <<"juliet">>},
                 get_ok_value(generateInvite, Res1)),
    Res2 = generate_invite(Domain, <<"juliet">>, Config),
    ?assertMatch(<<"reserved">>,
                 get_err_code(Res2)).

admin_generate_invite_nonexisting(Config) ->
    Res = generate_invite(?NONEXISTING_DOMAIN, null, Config),
    ?assertEqual(<<"domain_not_found">>, get_err_code(Res)).

admin_list_invites(Config) ->
    escalus:create_users(Config),
    Res1 = list_invites(domain(), Config),
    ?assertMatch([], get_ok_value(listInvites, Res1)),
    #invite_token{} = create_account_invite({<<>>, domain()}),
    #invite_token{} = create_roster_invite({<<>>, domain()}),
    Res2 = list_invites(domain(), Config),
    ?assertMatch([#{<<"type">> := <<"roster_only">>},
                  #{<<"type">> := <<"account_only">>}
                 ], get_ok_value(listInvites, Res2)).

admin_list_invites_nonexisting(Config) ->
    Res = list_invites(?NONEXISTING_DOMAIN, Config),
    ?assertEqual(<<"domain_not_found">>, get_err_code(Res)).

admin_delete_invite_by_token(Config) ->
    #invite_token{token = Token} = create_account_invite({<<>>, domain()}),
    Res1 = delete_invite(domain(), Token, Config),
    ?assertEqual(true, get_ok_value(deleteInviteByToken, Res1)),
    Res2 = list_invites(domain(), Config),
    ?assertMatch([], get_ok_value(listInvites, Res2)).

admin_delete_invite_by_token_nonexisting(Config) ->
    #invite_token{token = Token} = create_account_invite({<<>>, domain()}),
    Res1 = delete_invite(?NONEXISTING_DOMAIN, Token, Config),
    ?assertEqual(<<"domain_not_found">>, get_err_code(Res1)),
    Res2 = delete_invite(domain(), <<"madeup_token">>, Config),
    ?assertEqual(<<"not_found">>, get_err_code(Res2)).

admin_expire_invite_by_token(Config) ->
    #invite_token{token = Token} = create_account_invite({<<>>, domain()}),
    Res1 = expire_invite(domain(), Token, Config),
    ?assertEqual(true, get_ok_value(expireInviteByToken, Res1)),
    Res2 = list_invites(domain(), Config),
    ?assertMatch([#{<<"valid">> := false}], get_ok_value(listInvites, Res2)).

admin_expire_invite_by_token_nonexisting(Config) ->
    #invite_token{token = Token} = create_account_invite({<<>>, domain()}),
    Res1 = expire_invite(?NONEXISTING_DOMAIN, Token, Config),
    ?assertEqual(<<"domain_not_found">>, get_err_code(Res1)),
    Res2 = expire_invite(domain(), <<"madeup_token">>, Config),
    ?assertEqual(<<"not_found">>, get_err_code(Res2)).

admin_expire_invites(Config) ->
    escalus:fresh_story_with_config(Config, [{alice, 1}],
                                    fun admin_expire_invites_story/2).

admin_expire_invites_story(Config, Alice) ->
    Username = escalus_client:username(Alice),
    #invite_token{} = create_account_invite({Username, domain()}),
    #invite_token{} = create_roster_invite({Username, domain()}),
    Res = expire_invites(domain(), Username, Config),
    ?assertEqual(1, get_ok_value(expireInvites, Res)).

admin_expire_invites_nonexisting(Config) ->
    Res1 = expire_invites(?NONEXISTING_DOMAIN, <<"alice">>, Config),
    ?assertEqual(<<"domain_not_found">>, get_err_code(Res1)),
    Res2 = expire_invite(domain(), <<"madeup_user">>, Config),
    ?assertEqual(<<"not_found">>, get_err_code(Res2)).

admin_cleanup_expired(Config) ->
    #invite_token{token = Token} = create_account_invite({<<>>, domain()}),
    Res1 = expire_invite(domain(), Token, Config),
    ?assertEqual(true, get_ok_value(expireInviteByToken, Res1)),
    Res2 = cleanup_expired(domain(), Config),
    ?assertEqual(1, get_ok_value(cleanupExpired, Res2)).

admin_cleanup_expired_nonexisting(Config) ->
    Res = cleanup_expired(?NONEXISTING_DOMAIN, Config),
    ?assertEqual(<<"domain_not_found">>, get_err_code(Res)).

admin_generate_reset_token(Config) ->
    escalus:fresh_story_with_config(Config, [{alice, 1}],
                                    fun admin_generate_reset_token_story/2).

admin_generate_reset_token_story(Config, Alice) ->
    Username = escalus_client:username(Alice),
    Res = generate_reset_token(domain(), Username, Config),
    ?assertMatch(
       #{<<"type">> := <<"reset_token">>},
       get_ok_value(generateResetToken, Res)
      ).

admin_generate_reset_token_nonexisting(Config) ->
    Res1 = generate_reset_token(?NONEXISTING_DOMAIN, <<"alice">>, Config),
    ?assertEqual(<<"domain_not_found">>, get_err_code(Res1)),
    Res2 = generate_reset_token(domain(), <<"madeup_user">>, Config),
    ?assertEqual(<<"user_not_found">>, get_err_code(Res2)).

admin_generate_invite_not_configured(Config) ->
    get_not_loaded(generate_invite(domain(), null, Config)).

admin_list_invites_not_configured(Config) ->
    get_not_loaded(list_invites(domain(), Config)).

admin_delete_invite_not_configured(Config) ->
    get_not_loaded(delete_invite(domain(), <<"some_token">>, Config)).

admin_expire_invite_not_configured(Config) ->
    get_not_loaded(expire_invite(domain(), <<"some_token">>, Config)).

admin_expire_invites_not_configured(Config) ->
    get_not_loaded(expire_invites(domain(), <<"alice">>, Config)).

admin_cleanup_expired_not_configured(Config) ->
    get_not_loaded(cleanup_expired(domain(), Config)).

admin_generate_reset_token_not_configured(Config) ->
    get_not_loaded(generate_reset_token(domain(), <<"alice">>, Config)).

domain_admin_generate_invite_no_permission(Config) ->
    get_unauthorized(generate_invite(secondary_domain(), null, Config)),
    get_unauthorized(generate_invite(?NONEXISTING_DOMAIN, null, Config)).

domain_admin_list_invites_no_permission(Config) ->
    get_unauthorized(list_invites(secondary_domain(), Config)),
    get_unauthorized(list_invites(?NONEXISTING_DOMAIN, Config)).

domain_admin_delete_invite_no_permission(Config) ->
    get_unauthorized(delete_invite(secondary_domain(), <<"some_token">>, Config)),
    get_unauthorized(delete_invite(?NONEXISTING_DOMAIN, <<"some_token">>, Config)).

domain_admin_expire_invite_no_permission(Config) ->
    get_unauthorized(expire_invite(secondary_domain(), <<"some_token">>, Config)),
    get_unauthorized(expire_invite(?NONEXISTING_DOMAIN, <<"some_token">>, Config)).

domain_admin_expire_invites_no_permission(Config) ->
    get_unauthorized(expire_invites(secondary_domain(), <<"alice">>, Config)),
    get_unauthorized(expire_invites(?NONEXISTING_DOMAIN, <<"alice">>, Config)).

domain_admin_cleanup_expired_no_permission(Config) ->
    get_unauthorized(cleanup_expired(secondary_domain(), Config)),
    get_unauthorized(cleanup_expired(?NONEXISTING_DOMAIN, Config)).

domain_admin_generate_reset_token_no_permission(Config) ->
    get_unauthorized(generate_reset_token(secondary_domain(), <<"alice">>, Config)),
    get_unauthorized(generate_reset_token(?NONEXISTING_DOMAIN, <<"alice">>, Config)).

%% Helpers

generate_invite(Domain, Username, Config) ->
    Args = #{domain => Domain, username => Username},
    execute_command(<<"generateInvite">>, Args, Config).

list_invites(Domain, Config) ->
    execute_command(<<"listInvites">>, domain_arg(Domain), Config).

delete_invite(Domain, Token, Config) ->
    Args = #{domain => Domain, token => Token},
    execute_command(<<"deleteInviteByToken">>, Args, Config).

expire_invite(Domain, Token, Config) ->
    Args = #{domain => Domain, token => Token},
    execute_command(<<"expireInviteByToken">>, Args, Config).

expire_invites(Domain, Username, Config) ->
    Args = #{user => jid:to_bare_binary(jid:make_bare(Username, Domain))},
    execute_command(<<"expireInvites">>, Args, Config).

cleanup_expired(Domain, Config) ->
    execute_command(<<"cleanupExpired">>, domain_arg(Domain), Config).

generate_reset_token(Domain, Username, Config) ->
    Args = #{user => jid:to_bare_binary(jid:make_bare(Username, Domain))},
    execute_command(<<"generateResetToken">>, Args, Config).

% elp:ignore W0008 (unreachable_test)
domain_arg(Domain) ->
    #{domain => Domain}.

get_ok_value(Cmd, Res) ->
    graphql_helper:get_ok_value([data, invites, Cmd], Res).

execute_command(Command, Args, Config) ->
    execute_command(<<"invites">>, Command, Args, Config).
