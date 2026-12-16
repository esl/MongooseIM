-module(mongoose_graphql_invites_admin_query).

-export([execute/4]).

-ignore_xref([execute/4]).

-include("../mongoose_graphql_types.hrl").
-include("mod_invites.hrl").

-import(mongoose_graphql_helper, [make_error/2, format_result/2]).

execute(_Ctx, _Obj, <<"listInvites">>, Args) ->
    list_invites(Args).

-spec list_invites(map()) -> {ok, [map()]} | {error, resolver_error()}.
list_invites(#{<<"domain">> := Domain}) ->
    case mod_invites_api:list_invites(Domain) of
        {error, Error} ->
            make_error(Error, #{domain => Domain});
        Invites ->
            {ok, HostType} = mongoose_domain_api:get_domain_host_type(Domain),
            {ok, [{ok, mod_invites_api:format_invite(HostType, Domain, Invite)} || Invite <- sort(Invites)]}
    end.

sort(Invites) ->
    lists:sort(fun(#invite_token{created_at = A}, #invite_token{created_at = B}) -> A < B end, Invites).
