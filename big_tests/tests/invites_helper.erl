-module(invites_helper).

-export([create_account_invite/1,
         create_account_invite/3,
         create_reset_token/2,
         create_roster_invite/1]).

-import(distributed_helper, [mim/0, require_rpc_nodes/1, rpc/4]).

create_account_invite({_User, _Host} = Inviter) ->
    create_account_invite(Inviter, <<>>, false);
create_account_invite(Host) ->
    create_account_invite({<<>>, Host}, <<>>, false).

create_account_invite(Inviter, AccountName, Subscribe) ->
    HostType = domain_helper:host_type(),
    rpc(mim(), mod_invites, create_account_invite, [HostType, Inviter, AccountName, Subscribe]).

create_roster_invite(Inviter) ->
    HostType = domain_helper:host_type(),
    rpc(mim(), mod_invites, create_roster_invite, [HostType, Inviter]).

create_reset_token(Server, User) ->
    HostType = domain_helper:host_type(),
    rpc(mim(), mod_invites, create_reset_token, [HostType, User, Server]).
