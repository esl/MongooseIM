-module(mod_invites_SUITE).

% elp:ignore W0054 (no_nowarn_suppressions)
-compile([export_all, nowarn_export_all]).
-include_lib("common_test/include/ct.hrl").
-include_lib("eunit/include/eunit.hrl").
-include_lib("exml/include/exml_stream.hrl").
-include_lib("escalus/include/escalus.hrl").
-include_lib("exml/include/exml.hrl").

-define(NS_COMMANDS, <<"http://jabber.org/protocol/commands">>).
-define(NS_FEATURE_IBR_TOKEN, <<"urn:xmpp:ibr-token:0">>).
-define(NS_INVITE_CREATE_ACCOUNT, <<"urn:xmpp:invite#create-account">>).
-define(NS_INVITE_INVITE, <<"urn:xmpp:invite#invite">>).
-define(NS_INVITE_INVITATION, <<"urn:xmpp:invite#invitation">>).
-define(NS_PARS, <<"urn:xmpp:pars:0">>).

-import(domain_helper, [host_type/0, domain/0]).
-import(config_parser_helper, [default_mod_config/1, mod_config/2]).
-import(distributed_helper, [mim/0, require_rpc_nodes/1, rpc/4]).
-import(invites_helper, [create_account_invite/1,
                         create_account_invite/3,
                         create_reset_token/2,
                         create_roster_invite/1,
                         list_invites/1]).

-define(match(Guard, Expr), ?assertMatch(Guard, Expr)).
-define(MAX_INVITES, 5).

-record(invite_token, {token :: binary(),
                       inviter :: {binary(), binary()},
                       %% A non-empty value if `invitee` indicates the invite has been used.
                       invitee = <<>> :: binary(),
                       created_at :: calendar:datetime(),
                       expires :: calendar:datetime(),
                       type = roster_only :: roster_only | account_only | account_subscription | reset_token,
                       %% If type is 'roster_only' then we indicate a token has been used to create
                       %% an account (if allowed) by setting `account_name` to the name of the user
                       %% (which should match `invitee`).
                       account_name = <<>> :: binary()
                      }).

%%--------------------------------------------------------------------
%% Suite configuration
%%--------------------------------------------------------------------

all() ->
    [{group, create_account_allowed},
     {group, create_account_not_allowed},
     {group, check_domain_isolation}].

groups() ->
    [{create_account_allowed, [parallel],
      [adhoc_items,
       adhoc_info_invite,
       adhoc_info_create_account,
       adhoc_command_invite,
       adhoc_command_create_account,
       max_invites,
       ibr_roster_invite,
       ibr_roster_invite_max_invites
      ]
     },
     {create_account_not_allowed, [parallel],
      [adhoc_items_create_account_not_allowed,
       adhoc_info_invite,
       adhoc_info_create_account_not_allowed,
       adhoc_command_invite,
       adhoc_command_create_account_not_allowed,
       preauthenticated_roster_subscription,
       pars_inviter_offline,
       pars_bad_token,
       stream_feature,
       ibr,
       ibr_conflict,
       ibr_roster_invite_not_allowed,
       reset_token
      ]
     },
    {check_domain_isolation, [sequence],
     maybe_check_domain_isolation(
       [pars_rejected,
        reserved_not_blocked_on_other_domain,
        list_invites_not_mixed,
        delete_by_token_not_found
       ])}].

% elp:ignore W0008 (unreachable_test)
maybe_check_domain_isolation(Tests) ->
    try distributed_helper:get_or_fail({hosts, mim, dynamic_domains}) of
        _Domains ->
            Tests
    catch
        _:_ ->
            []
    end.

suite() ->
    require_rpc_nodes([mim]) ++
    escalus:suite().

%%--------------------------------------------------------------------
%% Init & teardown
%%--------------------------------------------------------------------

init_per_suite(Config) ->
    HostType = domain_helper:host_type(),
    Config0 = dynamic_modules:save_modules(HostType, Config),
    CowboyPort = ct:get_config({hosts, mim, cowboy_port}),
    [HttpListener] = mongoose_helper:get_listeners(mim(), #{port => CowboyPort, module => ejabberd_cowboy}),
    #{handlers := Handlers} = HttpListener,
    InvitesHandler = #{module => mod_invites_http, host => '_', path => "/invites"},
    UpdatedHttpListener = HttpListener#{handlers => [InvitesHandler | Handlers]},
    mongoose_helper:restart_listener(mim(), UpdatedHttpListener),
    Config1 = [{http_listener, HttpListener} | Config0],
    escalus:init_per_suite(Config1).

end_per_suite(Config) ->
    OriginalHttpListener = ?config(http_listener, Config),
    mongoose_helper:restart_listener(mim(), OriginalHttpListener),
    dynamic_modules:restore_modules(Config),
    escalus:end_per_suite(Config).

init_per_group(create_account_allowed, Config) ->
    ModInvitesConfig = maps:merge(
                         default_mod_invites_config(),
                         #{access_create_account => register,
                           max_invites => ?MAX_INVITES,
                           landing_page => <<"http://{{host}}:5280/invites/{{invite.token}}">>
                          }),
    ModRegisterConfig = maps:merge(default_mod_config(mod_register),
                                   #{access => admin}),
    dynamic_modules:ensure_modules(domain_helper:host_type(), [{mod_invites, ModInvitesConfig},
                                                               {mod_register, ModRegisterConfig}]),
    rpc(mim(), mod_invites_backend, clear_all, [domain_helper:host_type()]),
    [{create_account_allowed, true} | Config];
init_per_group(create_account_not_allowed, Config) ->
    ModInvitesConfig = default_mod_invites_config(),
    ModRegisterConfig = maps:merge(default_mod_config(mod_register),
                                   #{access => admin}),
    dynamic_modules:ensure_modules(domain_helper:host_type(), [{mod_invites, ModInvitesConfig},
                                                               {mod_register, ModRegisterConfig}]),
    rpc(mim(), mod_invites_backend, clear_all, [domain_helper:host_type()]),
    [{create_account_allowed, false} | Config];
init_per_group(check_domain_isolation, Config) ->
    ModInvitesConfig = default_mod_invites_config(),
    ModRegisterConfig = maps:merge(default_mod_config(mod_register),
                                   #{access => admin}),
    dynamic_modules:ensure_modules(domain_helper:host_type(), [{mod_invites, ModInvitesConfig},
                                                               {mod_register, ModRegisterConfig}]),
    rpc(mim(), mod_invites_backend, clear_all, [domain_helper:host_type()]),
    Config.

end_per_group(_Group, Config) ->
    escalus_fresh:clean(),
    dynamic_modules:stop(domain_helper:host_type(), mod_invites),
    Config.

init_per_testcase(pars_bad_token = CaseName, Config) ->
    logger_ct_backend:start(),
    escalus:init_per_testcase(CaseName, Config);
init_per_testcase(CaseName, Config) ->
    escalus:init_per_testcase(CaseName, Config).

end_per_testcase(pars_bad_token = CaseName, Config) ->
    logger_ct_backend:stop(),
    escalus:init_per_testcase(CaseName, Config);
end_per_testcase(CaseName, Config) ->
    escalus:end_per_testcase(CaseName, Config).

%%--------------------------------------------------------------------
%% Adhoc commands tests
%%--------------------------------------------------------------------

with_alice(Config, Fun) ->
    escalus:fresh_story(Config, [{alice, 1}],
                        fun(Alice) ->
                                Server = escalus_client:server(Alice),
                                Fun(Alice, Server)
                        end).
-define(with_alice(Fun), with_alice(Config, Fun)).

adhoc_items(Config) ->
    ?with_alice(
       fun(Alice, Server) ->
               Stanza = escalus:send_and_wait(Alice, escalus_stanza:disco_items(Server, ?NS_COMMANDS)),
               escalus:assert(is_iq_result, Stanza),
               Query = exml_query:subelement(Stanza, <<"query">>),
               ItemInvite = exml_query:subelement_with_attr(Query, <<"node">>, ?NS_INVITE_INVITE),
               ?assertEqual(Server, exml_query:attr(ItemInvite, <<"jid">>)),
               ItemCreateAccount = exml_query:subelement_with_attr(Query, <<"node">>, ?NS_INVITE_CREATE_ACCOUNT),
               ?assertEqual(Server, exml_query:attr(ItemCreateAccount, <<"jid">>)),
               escalus:assert(is_stanza_from, [domain()], Stanza)
       end).

adhoc_info_invite(Config) ->
    ?with_alice(
       fun(Alice, Server) ->
               Stanza = escalus:send_and_wait(Alice, escalus_stanza:disco_info(Server, ?NS_INVITE_INVITE)),
               escalus:assert(is_iq_result, Stanza),
               escalus:assert(has_feature, [?NS_COMMANDS], Stanza),
               escalus:assert(has_identity, [<<"automation">>, <<"command-node">>], Stanza),
               escalus:assert(is_stanza_from, [domain()], Stanza)
       end).

adhoc_info_create_account(Config) ->
    ?with_alice(
       fun(Alice, Server) ->
               Stanza = escalus:send_and_wait(Alice, escalus_stanza:disco_info(Server, ?NS_INVITE_CREATE_ACCOUNT)),
               escalus:assert(is_iq_result, Stanza),
               escalus:assert(has_feature, [?NS_COMMANDS], Stanza),
               escalus:assert(has_identity, [<<"automation">>, <<"command-node">>], Stanza),
               escalus:assert(is_stanza_from, [domain()], Stanza)
       end).

adhoc_items_create_account_not_allowed(Config) ->
    ?with_alice(
       fun(Alice, Server) ->
               Stanza = escalus:send_and_wait(Alice, escalus_stanza:disco_items(Server, ?NS_COMMANDS)),
               escalus:assert(is_iq_result, Stanza),
               Query = exml_query:subelement(Stanza, <<"query">>),
               ?assertEqual(undefined,
                            exml_query:subelement_with_attr(Query, <<"node">>, ?NS_INVITE_CREATE_ACCOUNT)),
               Item = exml_query:subelement_with_attr(Query, <<"node">>, ?NS_INVITE_INVITE),
               ?assertEqual(Server, exml_query:attr(Item, <<"jid">>)),
               escalus:assert(is_stanza_from, [domain()], Stanza)
       end).

adhoc_info_create_account_not_allowed(Config) ->
    ?with_alice(
       fun(Alice, Server) ->
               Stanza = escalus:send_and_wait(Alice, escalus_stanza:disco_info(Server, ?NS_INVITE_CREATE_ACCOUNT)),
               escalus:assert(is_iq_error, Stanza),
               escalus:assert(is_stanza_from, [domain()], Stanza)
       end).

adhoc_command_invite(Config) ->
    ?with_alice(
       fun(Alice, Server) ->
               User = escalus_client:username(Alice),
               URI = send_adhoc_invite(Alice),
               ?match({match, [_, _]},
                      re:run(URI,
                             <<"xmpp:",
                               (re_escape(User))/binary,
                               "@",
                               Server/binary,
                               "\\?roster;preauth=(.+)">>)),
               ?assertEqual(?config(create_account_allowed, Config), has_ibr_suffix(URI)),
               Token = token_from_uri(URI),

               ?match(true, is_token_valid(Server, User, Token))
       end
      ).

adhoc_command_create_account(Config) ->
    ?with_alice(
      fun(Alice, Server) ->
              URI1 = test_create_account(Alice, <<>>, <<"0">>),
              ?assert(re:run(URI1, <<"xmpp:", Server/binary, "\\?register;preauth=(.+)">>) =/= nomatch),
              URI2 = test_create_account(Alice, <<"foobar1">>, <<"0">>),
              ?assert(re:run(URI2, <<"xmpp:foobar1@", Server/binary, "\\?register;preauth=(.+)">>) =/= nomatch),
              URI3 = test_create_account(Alice, <<>>, <<"1">>),
              ?assert(re:run(URI3, <<"xmpp:", Server/binary, "\\?register;preauth=(.+)">>) =/= nomatch),
              URI4 = test_create_account(Alice, <<"foobar2">>, <<"1">>),
              ?assert(re:run(URI4, <<"xmpp:foobar2@", Server/binary, "\\?register;preauth=(.+)">>) =/= nomatch),
              escalus:assert(is_iq_error,
                             send_adhoc_create_account(Alice, <<"foobar1">>, <<"0">>)),
              escalus:assert(is_iq_error,
                             send_adhoc_create_account(Alice, escalus_client:username(Alice), <<"0">>))

      end
      ).

adhoc_command_create_account_not_allowed(Config) ->
    ?with_alice(
      fun(Alice, Server) ->
              Stanza =
                  escalus_client:send_and_wait(Alice, escalus_stanza:to(
                                                        escalus_stanza:adhoc_request(?NS_INVITE_CREATE_ACCOUNT),
                                                        Server)),
              escalus:assert(is_iq_error, Stanza),
              escalus:assert(is_error, [<<"auth">>, <<"forbidden">>], Stanza),
              escalus:assert(is_stanza_from, [domain()], Stanza)
      end
      ).

max_invites(Config) ->
    escalus:fresh_story(
      Config, [{alice, 1}],
       fun(Alice) ->
               Server = escalus_client:server(Alice),
               lists:foreach(
                 fun(_) ->
                         escalus:assert(is_iq_result,
                                        send_adhoc_create_account(Alice, <<>>, <<"0">>))
                 end, lists:seq(1, ?MAX_INVITES)),
               escalus:assert(is_iq_error,
                              send_adhoc_create_account(Alice, <<>>, <<"0">>)),
               Token = token_from_uri(send_adhoc_invite(Alice)),
               Bob = fresh_client_with_stream(Config, bob),
               escalus:assert(
                 is_iq_error,
                 send_pars(Bob, Token)
                ),
               ?match(true, is_token_valid(Server, Token))
       end
     ).

%%--------------------------------------------------------------------
%% Preauthenticated Roster Subscription
%%--------------------------------------------------------------------
preauthenticated_roster_subscription(Config) ->
    escalus:fresh_story(
      Config, [{alice, 1}, {bob, 2}],
      fun(Alice, Bob, _Blob) ->
              BobJID = escalus_client:short_jid(Bob),
              PreAuthToken = token_from_uri(send_adhoc_invite(Bob)),
              escalus_client:send(
                Alice,
                escalus_stanza:iq_set(<<"jabber:iq:roster">>, [#xmlel{name = <<"item">>, attrs = #{<<"jid">> => escalus_client:short_jid(Bob)}}])
               ),
              _ = escalus_client:wait_for_stanzas(Alice, 2),
              escalus_client:send(
                Alice,
                escalus_stanza:to(
                  escalus_stanza:presence(<<"subscribe">>, [preauth(PreAuthToken)]),
                  BobJID
                 )),

              Stanzas = escalus_client:wait_for_stanzas(Alice, 5),
              {AliceIq, AlicePres} =
                  lists:foldl(
                    fun(#xmlel{name = <<"iq">>} = Iq, {_, Pres}) ->
                            {Iq, Pres};
                       (#xmlel{name = <<"presence">>} = Pres, {Iq, _}) ->
                            {Iq, Pres}
                    end, {undefined, undefined}, Stanzas
                   ),

              escalus:assert(is_roster_set, AliceIq),
              escalus:assert(roster_contains, [BobJID], AliceIq),
              Query = exml_query:subelement(AliceIq, <<"query">>),
              ?match([#xmlel{attrs = #{<<"subscription">> := <<"to">>}}], Query#xmlel.children),

              escalus:assert(is_presence_with_type, [<<"subscribed">>], AlicePres),

              [BobStanza] = escalus_client:wait_for_stanzas(Bob, 1),
              escalus:assert(is_roster_set, BobStanza),

              ok
      end).

pars_inviter_offline(Config) ->
    escalus:fresh_story(
      Config, [{alice, 1}, {bob, 1}],
      fun(Alice, Bob) ->
              BobJID = escalus_client:short_jid(Bob),
              PreAuthToken = token_from_uri(send_adhoc_invite(Bob)),
              mongoose_helper:logout_user(Config, Bob),

              escalus_client:send(
                Alice,
                escalus_stanza:iq_set(<<"jabber:iq:roster">>, [#xmlel{name = <<"item">>, attrs = #{<<"jid">> => escalus_client:short_jid(Bob)}}])
               ),
              _ = escalus_client:wait_for_stanzas(Alice, 2),

              escalus_client:send(
                Alice,
                escalus_stanza:to(
                  escalus_stanza:presence(<<"subscribe">>, [preauth(PreAuthToken)]),
                  BobJID
                 )),

              Stanzas = escalus_client:wait_for_stanzas(Alice, 5),
              {AliceIqs, AlicePresences} =
                  lists:foldl(
                    fun(#xmlel{name = <<"iq">>} = Iq, {Iqs, Pres}) ->
                            {[Iq | Iqs], Pres};
                       (#xmlel{name = <<"presence">>} = Pres, {Iqs, Presences}) ->
                            {Iqs, [Pres | Presences]}
                    end, {[], []}, Stanzas),

              AliceIq = hd(AliceIqs),
              escalus:assert(is_roster_set, AliceIq),
              escalus:assert(roster_contains, [BobJID], AliceIq),
              Query = exml_query:subelement(AliceIq, <<"query">>),
              ?match([#xmlel{attrs = #{<<"subscription">> := <<"to">>}}], Query#xmlel.children),

              escalus:assert_many(
                [fun(El) -> escalus_pred:is_presence_with_type(<<"subscribed">>, El) end,
                 fun(El) -> escalus_pred:is_presence_with_type(<<"subscribe">>, El) end],
                AlicePresences),

              ok
      end).

pars_bad_token(Config) ->
    escalus:fresh_story(
      Config, [{alice, 1}, {bob, 1}],
      fun(Alice, Bob) ->
              BobJID = escalus_client:short_jid(Bob),

              logger_ct_backend:capture(error),
              escalus_client:send(
                Alice,
                escalus_stanza:to(
                  escalus_stanza:presence(<<"subscribe">>, [preauth(<<"phantasy_token">>)]),
                  BobJID
                 )),

              logger_ct_backend:stop_capture(),
              FilterFun = fun(_, Msg) -> re:run(Msg, "(.*)") /= nomatch end,
              [] = logger_ct_backend:recv(FilterFun),
              ok
      end).

%%--------------------------------------------------------------------
%% Stream feature test
%%--------------------------------------------------------------------
stream_feature(Config) ->
    AliceSpec = escalus_fresh:create_fresh_user(Config, alice),
    Alice = escalus_connection:connect(AliceSpec),
    escalus_client:send(Alice, stream_start(Alice)),
    [_StreamStartAnswer, #xmlel{children = StreamFeatures}] = escalus_client:wait_for_stanzas(Alice, 2, 500),
    ?assert([F || #xmlel{name = <<"register">>, attrs = #{<<"xmlns">> := ?NS_FEATURE_IBR_TOKEN}} = F <- StreamFeatures] =/= []).

%%--------------------------------------------------------------------
%% IBR tests
%%--------------------------------------------------------------------

ibr(Config) ->
    Alice = fresh_client_with_stream(Config, alice),
    Username = escalus_client:username(Alice),
    Server = escalus_client:server(Alice),
    escalus:assert(
      is_iq_error,
      send_iq_register(Alice, Username, <<"topSigrid">>)
     ),
    escalus:assert(
      is_iq_error,
      send_pars(Alice, <<"madeuptoken">>)
     ),
    #invite_token{token = Token} = create_account_invite(Server),
    #invite_token{token = Token2} = create_account_invite({<<>>, Server}, <<"reserved">>, false),
    #invite_token{token = Token3} = create_account_invite({<<>>, Server}, <<"LOUD_RESERVED">>, false),
    escalus:assert(
      is_iq_result,
      send_pars(Alice, Token)
     ),
    escalus:assert(
      is_iq_error,
      send_iq_register(Alice, <<"reserved">>, <<"topSigrid">>)
     ),
    escalus:assert(
      is_iq_error,
      send_iq_register(Alice, <<"ReSeRvEd">>, <<"topSigrid">>)
     ),
    escalus:assert(
      is_iq_error,
      send_iq_register(Alice, <<"loud_reserved">>, <<"topSigrid">>)
     ),
    ?match(true, is_token_valid(Server, Token)),
    escalus:assert(
      is_iq_result,
      send_iq_register(Alice, Username, <<"topSigrid">>)
     ),
    ?match(false, is_token_valid(Server, Token)),
    unregister_user(Username, Server),
    delete_tokens(Server, [Token, Token2, Token3]),
    ok.

ibr_roster_invite(Config) ->
    Alice = fresh_client_with_stream(Config, alice),
    Username = escalus_client:username(Alice),
    Server = escalus_client:server(Alice),
    #invite_token{token = Token} = create_roster_invite({<<"ibr_roster_invite_inviter">>, Server}),

    escalus:assert(
      is_iq_result,
      send_pars(Alice, Token)
     ),
    ?match(true, is_token_valid(Server, Token)),
    escalus:assert(
      is_iq_result,
      escalus_client:send_and_wait(
        Alice,
        escalus_stanza:register_account(
                     [xmlel(<<"username">>, Username), xmlel(<<"password">>, <<"topSigrid">>)]
         )
       )
     ),
    ?match(true, is_token_valid(Server, Token)),
    escalus:assert(
      is_iq_error,
      send_pars(Alice, Token)
     ),
    escalus:assert(
      is_iq_error,
      escalus_client:send_and_wait(
        Alice,
        escalus_stanza:register_account(
                     [xmlel(<<"username">>, <<"another_account">>), xmlel(<<"password">>, <<"topSigrid">>)]
         )
       )
     ),

    lists:foldl(
      fun(_, Acc) ->
              #invite_token{token = AccountToken} = create_account_invite({<<"ibr_roster_invite_inviter">>, Server}),
              [AccountToken | Acc]
      end, [], lists:seq(1, ?MAX_INVITES - 1)
     ),
    {error,num_invites_exceeded} = create_account_invite({<<"ibr_roster_invite_inviter">>, Server}),
    unregister_user(Username, Server),
    delete_tokens(Server, [Token]).

ibr_roster_invite_not_allowed(Config) ->
    Alice = fresh_client_with_stream(Config, alice),
    Server = escalus_client:server(Alice),
    #invite_token{token = Token} = create_roster_invite({<<"ibr_roster_invite_not_allowed_inviter">>, Server}),
    escalus:assert(
      is_iq_error,
      send_pars(Alice, Token)
     ),
    delete_tokens(Server, [Token]).

ibr_roster_invite_max_invites(Config) ->
    Alice = fresh_client_with_stream(Config, alice),
    Server = escalus_client:server(Alice),
    #invite_token{token = Token} = create_roster_invite({<<"ibr_roster_invite_max_invites_inviter">>, Server}),
    Tokens = lists:foldl(
               fun(_, Acc) ->
                       #invite_token{token = AccountToken} =
                           create_account_invite({<<"ibr_roster_invite_max_invites_inviter">>, Server}, <<>>, false),
                       [AccountToken | Acc]
               end, [], lists:seq(1, ?MAX_INVITES)),
    escalus:assert(
      is_iq_error,
      send_pars(Alice, Token)
     ),
    delete_tokens(Server, [Token | Tokens]).

ibr_conflict(Config) ->
    %% To protect against abuse we need to keep track of tokens being used across simultaneous
    %% connections
    Alice = fresh_client_with_stream(Config, alice),
    Bob = fresh_client_with_stream(Config, bob),
    Server = escalus_client:server(Alice),
    #invite_token{token = Token} = create_account_invite(Server),
    escalus:assert(
      is_iq_result,
      send_pars(Alice, Token)
     ),
    escalus:assert(
      is_iq_result,
      send_pars(Bob, Token)
     ),
    escalus:assert(
      is_iq_result,
      escalus_client:send_and_wait(
        Alice,
        escalus_stanza:register_account(
                     [xmlel(<<"username">>, escalus_client:username(Alice)), xmlel(<<"password">>, <<"topSigrid">>)]
         )
       )
     ),
    escalus:assert(
      is_iq_error,
      escalus_client:send_and_wait(
        Bob,
        escalus_stanza:register_account(
                     [xmlel(<<"username">>, escalus_client:username(Bob)), xmlel(<<"password">>, <<"topSigrid">>)]
         )
       )
     ),
    ?match(false, is_token_valid(Server, Token)),
    unregister_user(escalus_client:username(Alice), Server),
    delete_tokens(Server, [Token]).

reset_token(Config) ->
    AliceSpec = escalus_fresh:create_fresh_user(Config, alice),
    Alice = escalus_connection:connect(AliceSpec),
    escalus_client:send(Alice, stream_start(Alice)),
    _ = escalus_client:wait_for_stanzas(Alice, 2, 500),

    Server = escalus_client:server(Alice),
    Username = escalus_client:username(Alice),

    #invite_token{token = Token} = create_reset_token(Server, Username),
    ?match(true, is_token_valid(Server, Token)),

    escalus:assert(
      is_iq_error,
      send_iq_register(Alice, Username, <<"newPassword">>)
     ),
    escalus:assert(
     is_iq_result,
      send_pars(Alice, Token)),
    escalus:assert(
      is_iq_result,
      send_iq_register(Alice, Username, <<"newPassword">>)
     ),
    ?match(true, check_password(jid:make_bare(Username, Server), <<"newPassword">>)),
    ?match(false, is_token_valid(Server, Token)),

    delete_tokens(Server, [Token]).

%%--------------------------------------------------------------------
%% Check Domain Isolation
%%--------------------------------------------------------------------

% elp:ignore W0008 (unreachable_test)
pars_rejected(Config) ->
    Alice = fresh_client_with_stream(Config, alice),
    #invite_token{token = Token} = create_account_invite(domain_helper:secondary_domain()),
    escalus:assert(
      is_iq_error,
      send_pars(Alice, Token)
     ),
    delete_tokens(domain_helper:secondary_domain(), [Token]).

% elp:ignore W0008 (unreachable_test)
reserved_not_blocked_on_other_domain(_Config) ->
    #invite_token{token = Token} = create_account_invite(domain_helper:domain(), <<"foo">>, false),
    #invite_token{token = SecondaryToken} = create_account_invite(domain_helper:secondary_domain(), <<"foo">>, false),
    delete_tokens(domain_helper:domain(), [Token]),
    delete_tokens(domain_helper:secondary_domain(), [SecondaryToken]).

% elp:ignore W0008 (unreachable_test)
list_invites_not_mixed(_Config) ->
    #invite_token{token = Token} = create_account_invite(domain_helper:domain()),
    #invite_token{token = SecondaryToken} = create_account_invite(domain_helper:secondary_domain()),
    ?match([#invite_token{token = Token}], list_invites(domain_helper:domain())),
    ?match([#invite_token{token = SecondaryToken}], list_invites(domain_helper:secondary_domain())),
    delete_tokens(domain_helper:domain(), [Token]),
    delete_tokens(domain_helper:secondary_domain(), [SecondaryToken]).

% elp:ignore W0008 (unreachable_test)
delete_by_token_not_found(_Config) ->
    #invite_token{token = Token} = create_account_invite(domain_helper:domain()),
    ?match({error, not_found}, invites_helper:delete_invite_by_token(domain_helper:secondary_domain(), Token)),
    ?match({error, not_found}, invites_helper:expire_invite_by_token(domain_helper:secondary_domain(), Token)).

%%--------------------------------------------------------------------
%% helpers
%%--------------------------------------------------------------------
default_mod_invites_config() ->
    maps:merge(default_mod_config(mod_invites),
              #{backend => mongoose_helper:mnesia_or_rdbms_backend()}).

% elp:ignore W0008 (unreachable_test)
send_adhoc_invite(Client) ->
    Server = escalus_client:server(Client),
    Stanza =
        escalus_client:send_and_wait(Client, escalus_stanza:to(
                                              escalus_stanza:adhoc_request(?NS_INVITE_INVITE),
                                              Server)),
    escalus:assert(is_iq_result, Stanza),
    escalus:assert(is_adhoc_response, [?NS_INVITE_INVITE, <<"completed">>], Stanza),
    #{ns := ?NS_INVITE_INVITATION, kvs := #{<<"uri">> := URI, <<"expire">> := _Expires}} =
        form_helper:find_and_parse_form(
          exml_query:subelement(Stanza, <<"command">>)),
    escalus:assert(is_stanza_from, [domain()], Stanza),
    URI.

send_adhoc_create_account(Client, Username, Subscription) ->
    Server = escalus_client:server(Client),
    FirstStep =
        escalus_client:send_and_wait(Client, escalus_stanza:to(
                                              escalus_stanza:adhoc_request(?NS_INVITE_CREATE_ACCOUNT),
                                              Server)),
    escalus:assert(is_iq_result, FirstStep),
    #xmlel{attrs = FirstCommandAttrs} = FirstCommand = exml_query:subelement(FirstStep, <<"command">>),
    #xmlel{attrs = #{<<"execute">> := <<"complete">>}, children = [#xmlel{name = <<"complete">>}]} = exml_query:subelement(FirstCommand, <<"actions">>),
    escalus:assert(is_adhoc_response, [?NS_INVITE_CREATE_ACCOUNT, <<"executing">>], FirstStep),
    #{type := <<"form">>, kvs := #{<<"username">> := _, <<"roster-subscription">> := _}} =
        form_helper:find_and_parse_form(FirstCommand),
    SID = maps:get(<<"sessionid">>, FirstCommandAttrs),
    FormSpec = #{type => <<"submit">>, fields => [#{var => <<"username">>, values => [Username]},
                                                  #{var => <<"roster-subscription">>, values => [Subscription]}]},
    SubmitForm = set_adhoc_command_sid(
                   SID,
                   escalus_stanza:adhoc_request(?NS_INVITE_CREATE_ACCOUNT, [form_helper:form(FormSpec)])),
    escalus_client:send_and_wait(Client, escalus_stanza:to(SubmitForm, Server)).

set_adhoc_command_sid(SID, IQ = #xmlel{children = Children}) ->
    UpdatedChildren = lists:map(
                        fun(#xmlel{name = <<"command">>, attrs = Attrs} = Command) ->
                                Command#xmlel{attrs = Attrs#{<<"sessionid">> => SID}};
                           (El) ->
                                El
                        end, Children),
    IQ#xmlel{children = UpdatedChildren}.

test_create_account(Client, Username, Subscription) ->
    Result = send_adhoc_create_account(Client, Username, Subscription),
    escalus:assert(is_iq_result, Result),
    escalus:assert(is_adhoc_response, [?NS_INVITE_CREATE_ACCOUNT, <<"completed">>], Result),
    #{ns := ?NS_INVITE_INVITATION, kvs := #{<<"uri">> := URI, <<"expire">> := _Expires}} =
        form_helper:find_and_parse_form(
          exml_query:subelement(Result, <<"command">>)),
    Token = token_from_uri(URI),
    ?match(true, is_token_valid(Client, Token)),
    escalus:assert(is_stanza_from, [domain()], Result),
    URI.

is_token_valid(#client{} = Client, Token) ->
    Username = escalus_client:username(Client),
    Server = escalus_client:server(Client),
    is_token_valid(Server, Username, Token);
is_token_valid(Server, Token) ->
    is_token_valid(Server, <<>>, Token).

is_token_valid(Server, Username, Token) ->
    HostType = domain_helper:host_type(),
    rpc(mim(), mod_invites, is_token_valid, [HostType, Token, {Username, Server}]).

send_iq_register(Client, Username, Password) ->
    escalus_client:send_and_wait(
      Client,
      escalus_stanza:register_account(
        [xmlel(<<"username">>, Username), xmlel(<<"password">>, Password)]
       )
     ).

% elp:ignore W0008 (unreachable_test)
token_from_uri(Uri) ->
    {match, [Token]} =
        re:run(Uri, ".+preauth=([a-zA-z0-9]+)", [{capture, all_but_first, binary}]),
    Token.

% elp:ignore W0008 (unreachable_test)
has_ibr_suffix(URI) ->
    re:run(URI, <<";ibr=y$">>) =/= nomatch.

% elp:ignore W0008 (unreachable_test)
re_escape(Str) ->
    re_escape(Str, <<>>).

re_escape(<<>>, Escaped) ->
    ct:pal("escaped: ~p", [Escaped]),
    Escaped;
re_escape(<<C:1/binary, Tail/binary>>, Acc) ->
    case lists:member(C,
                      [<<".">>,
                       <<"*">>,
                       <<"+">>,
                       <<"?">>,
                       <<"^">>,
                       <<"$">>,
                       <<"(">>,
                       <<")">>,
                       <<"[">>,
                       <<"]">>,
                       <<"{">>,
                       <<"}">>,
                       <<"|">>,
                       <<";">>,
                       <<"!">>,
                       <<"`">>,
                       <<"#">>,
                       <<"~">>,
                       <<"!">>,
                       <<"_">>,
                       <<"-">>,
                       <<"=">>,
                       <<"\\">>])
    of
        true ->
            re_escape(Tail, <<Acc/binary, <<"\\", C/binary>>/binary>>);
        false ->
            re_escape(Tail, <<Acc/binary, C/binary>>)
    end.

% elp:ignore W0008 (unreachable_test)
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

format_invite(Host, Invite) ->
    rpc(mim(), mod_invites, format_invite, [Host, Invite]).

unregister_user(Username, Server) ->
    rpc(mim(), ejabberd_admin, unregister, [Username, Server]).

delete_tokens(Server, Tokens) ->
    lists:foreach(fun(Token) ->
                          rpc(mim(), mod_invites_api, delete_invite_by_token, [Server, Token])
                  end, Tokens).

fresh_client_with_stream(Config, UsernameOrResourceSpec) ->
    ClientSpec = escalus_fresh:freshen_spec(Config, UsernameOrResourceSpec),
    Client = escalus_connection:connect(ClientSpec),
    escalus_client:send(Client, stream_start(Client)),
    [_StreamStartAnswer, #xmlel{children = _StreamFeatures}] = escalus_client:wait_for_stanzas(Client, 2, 500),
    Client.

xmlel(Name, Body) ->
    #xmlel{name = Name, children = [#xmlcdata{content = Body}]}.

send_pars(Client, Token) ->
    Pars = preauth(Token),
    escalus_client:send_and_wait(
      Client,
      escalus_stanza:iq(escalus_client:server(Client), <<"set">>, [Pars])).

check_password(User, Server, Password) ->
    Jid = jid:make_bare(User, Server),
    rpc(mim(), ejabberd_auth, check_password, [Jid, Password]).

% elp:ignore W0008 (unreachable_test)
preauth(Token) ->
    #xmlel{name = <<"preauth">>, attrs = #{<<"xmlns">> => ?NS_PARS, <<"token">> => Token }}.

check_password(Jid, Password) ->
    rpc(mim(), ejabberd_auth, check_password, [Jid, Password]).
