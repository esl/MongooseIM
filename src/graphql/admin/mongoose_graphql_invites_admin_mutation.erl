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

cleanup_expired(#{<<"host">> := Host} = Args) ->
    handle_cmd_result(mod_invites:cleanup_expired(Host), Args).

delete_invite_by_token(#{<<"host">> := Host, <<"token">> := Token} = Args) ->
    handle_cmd_result(mod_invites:delete_invite_by_token(Host, Token), Args).

expire_invites(#{<<"host">> := Host, <<"username">> := Username} = Args) ->
    handle_cmd_result(mod_invites:expire_invites(Host, Username), Args).

expire_invite_by_token(#{<<"host">> := Host, <<"token">> := Token} = Args) ->
    handle_cmd_result(mod_invites:expire_invite_by_token(Host, Token), Args).

-spec generate_invite(map()) -> {ok, map()} | {error, resolver_error()}.
generate_invite(#{<<"host">> := Host, <<"username">> := Username0} = Args) ->
    Username = null_to_bin(Username0),
    handle_invite_result(mod_invites:generate_invite(Host, Username), Args).

generate_reset_token(#{<<"host">> := Host, <<"username">> := Username} = Args) ->
    handle_invite_result(mod_invites:generate_reset_token(Host, Username), Args).

null_to_bin(null) -> <<>>;
null_to_bin(Bin) when is_binary(Bin) -> Bin.

handle_cmd_result({error, _} = Error, Context) ->
    make_error(Error, Context);
handle_cmd_result(Result, _) ->
    {ok, Result}.

handle_invite_result({error, _} = Error, Context) ->
    make_error(Error, Context);
handle_invite_result(Invite, #{<<"host">> := Host}) ->
    {ok, mod_invites:format_invite(Host, Invite)}.
