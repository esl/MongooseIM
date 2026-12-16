-module(mongoose_graphql_invites_admin_mutation).

-behaviour(mongoose_graphql).

-export([execute/4]).

-ignore_xref([execute/4]).

-include("../mongoose_graphql_types.hrl").

-import(mongoose_graphql_helper, [make_error/2, format_result/2]).

execute(_Ctx, _Obj, <<"generateInvite">>, Args) ->
    generate_invite(Args);
execute(_Ctx, _Obj, <<"cleanupExpired">>, Args) ->
    cleanup_expired(Args);
execute(_Ctx, _Obj, <<"deleteInviteByToken">>, Args) ->
    delete_invite_by_token(Args);
execute(_Ctx, _Obj, <<"expireInvites">>, Args) ->
    expire_invites(Args);
execute(_Ctx, _Obj, <<"expireInviteByToken">>, Args) ->
    expire_invite_by_token(Args);
execute(_Ctx, _Obj, <<"generateResetToken">>, Args) ->
    generate_reset_token(Args).

cleanup_expired(#{<<"domain">> := Domain} = Args) ->
    handle_cmd_result(mod_invites_api:cleanup_expired(Domain), Args).

delete_invite_by_token(#{<<"domain">> := Domain, <<"token">> := Token} = Args) ->
    handle_cmd_result(mod_invites_api:delete_invite_by_token(Domain, Token), Args).

expire_invites(#{<<"domain">> := Domain, <<"username">> := Username} = Args) ->
    handle_cmd_result(mod_invites_api:expire_invites(Domain, Username), Args).

expire_invite_by_token(#{<<"domain">> := Domain, <<"token">> := Token} = Args) ->
    handle_cmd_result(mod_invites_api:expire_invite_by_token(Domain, Token), Args).

-spec generate_invite(map()) -> {ok, map()} | {error, resolver_error()}.
generate_invite(#{<<"domain">> := Domain, <<"username">> := Username0} = Args) ->
    Username = null_to_bin(Username0),
    handle_invite_result(mod_invites_api:generate_invite(Domain, Username), Args).

generate_reset_token(#{<<"domain">> := Domain, <<"username">> := Username} = Args) ->
    handle_invite_result(mod_invites_api:generate_reset_token(Domain, Username), Args).

null_to_bin(null) -> <<>>;
null_to_bin(Bin) when is_binary(Bin) -> Bin.

handle_cmd_result({error, Error}, Context) ->
    make_error(Error, Context);
handle_cmd_result(ok, _) ->
    {ok, true};
handle_cmd_result(Result, _) ->
    {ok, Result}.

handle_invite_result({error, Error}, Context) ->
    make_error(Error, Context);
handle_invite_result(Invite, #{<<"domain">> := Domain}) ->
    {ok, HostType} = mongoose_domain_api:get_domain_host_type(Domain),
    {ok, mod_invites_api:format_invite(HostType, Domain, Invite)}.
