%%%----------------------------------------------------------------------
%%% File    : mod_invites_mnesia.erl
%%% Author  : Stefan Strigler <stefan@strigler.de>
%%% Created : Mon Sep 15 2025 by Stefan Strigler <stefan@strigler.de>
%%%
%%%
%%% This program is free software; you can redistribute it and/or
%%% modify it under the terms of the GNU General Public License as
%%% published by the Free Software Foundation; either version 2 of the
%%% License, or (at your option) any later version.
%%%
%%% This program is distributed in the hope that it will be useful,
%%% but WITHOUT ANY WARRANTY; without even the implied warranty of
%%% MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
%%% General Public License for more details.
%%%
%%% You should have received a copy of the GNU General Public License along
%%% with this program; if not, write to the Free Software Foundation, Inc.,
%%% 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA.
%%%
%%%----------------------------------------------------------------------
-module(mod_invites_mnesia).

-author('stefan@strigler.de').

-behaviour(mod_invites_backend).

-export([start/2, stop/1]).

-export([cleanup_expired/2,
         create_invite_t/2,
         delete_invite_by_token/3,
         expire_invite_by_token/3,
         expire_tokens/3,
         get_invite/3,
         get_invites_t/2,
         get_invite_by_invitee_t/2,
         is_reserved_t/4,
         is_token_valid/3,
         list_invites/2,
         remove_user/3,
         remove_domain/2,
         set_invitee/6,
         transaction/2]).

-export([clear_all/1]).
-ignore_xref([clear_all/1]).

-include("mod_invites.hrl").

%%====================================================================
%% API
%%====================================================================

%% ------------------------ Backend start/stop ------------------------

-spec start(HostType :: mongooseim:host_type(), gen_mod:module_opts()) -> ok.
start(_HostType, _Opts) ->
    mongoose_mnesia:create_table(invite_token,
                                 [{disc_copies, [node()]},
                                  {attributes, record_info(fields, invite_token)},
                                  {index, [inviter, invitee, account_name]}]),
    ok.


-spec stop(HostType :: mongooseim:host_type()) -> ok.
stop(_HostType) ->
    ok.

%% ------------------------ general invites mgmt ------------------------

cleanup_expired(_HostType, Domain) ->
    lists:foldl(fun(#invite_token{token = Token} = Invite, Count) ->
                   case mod_invites:is_expired(Invite) of
                       true ->
                           ok = mnesia:dirty_delete(invite_token, Token),
                           Count + 1;
                       false ->
                           Count
                   end
                end,
                0,
                mnesia:dirty_match_object(#invite_token{inviter = {'_', Domain}, _ = '_'})).

create_invite_t(_HostType, Invite) ->
    ok = mnesia:write(Invite).

delete_invite_by_token(_HostType, Domain, Token) ->
    case mnesia:dirty_read(invite_token, Token) of
        [#invite_token{inviter = {_, Domain}}] ->
            mnesia:dirty_delete(invite_token, Token);
        _ ->
            {error, not_found}
    end.

expire_invite_by_token(_HostType, Domain, Token) ->
    case mnesia:dirty_read(invite_token, Token) of
        [#invite_token{inviter = {_, Domain}} = Invite] ->
            mnesia:dirty_write(Invite#invite_token{expires = {{1970, 1, 1}, {0, 0, 1}}});
        _ ->
            {error, not_found}
    end.

expire_tokens(_HostType, Domain, User) ->
    length([mnesia:dirty_write(I#invite_token{expires = {{1970, 1, 1}, {0, 0, 1}}})
            || I <- mnesia:dirty_index_read(invite_token, {User, Domain}, #invite_token.inviter),
               not mod_invites:is_expired(I),
               I#invite_token.type /= roster_only]).

get_invite(_HostType, Domain, Token) ->
    case mnesia:dirty_read(invite_token, Token) of
        [#invite_token{inviter = {_, Domain}} = Invite] ->
            Invite;
        _ ->
            {error, not_found}
    end.

get_invite_by_invitee_t(_HostType, {User, Domain}) ->
    Invitee = jid:to_bare_binary({User, Domain}),
    Invites = mnesia:index_read(invite_token, Invitee, #invite_token.invitee),
    case [I
          || I = #invite_token{type = Type, account_name = AccountName} <- Invites,
             (Type =/= roster_only orelse AccountName == User) andalso Type =/= reset_token]
    of
        [Invite] ->
            Invite;
        [] ->
            %% It might be a roster_only invite was used to create account but invitee has not been
            %% set
            case [I || I = #invite_token{type = roster_only, inviter = {_, IHost}}
                           <- mnesia:index_read(invite_token, User, #invite_token.account_name), IHost == Domain] of
                [Invite] ->
                    Invite;
                _ ->
                    {error, not_found}
            end
    end.

get_invites_t(_HostType, Inviter) ->
    mnesia:index_read(invite_token, Inviter, #invite_token.inviter).

is_reserved_t(_HostType, Domain, Token, User) ->
    lists:filter(fun(#invite_token{inviter = {_, IDomain}} = I) when IDomain =:= Domain ->
                         not mod_invites:is_expired(I)
                             andalso (I#invite_token.token /= Token)
                             andalso (I#invite_token.invitee == <<>>);
                     (_) ->
                         false
                 end,
                 mnesia:index_read(invite_token, User, #invite_token.account_name))
    =/= [].

is_token_valid(_HostType, Token, Scope) ->
    case mnesia:dirty_read(invite_token, Token) of
        [Invite = #invite_token{invitee = <<>>, inviter = {_, Domain} = Inviter}]
            when Scope == Inviter; Scope == {<<>>, Domain} ->
            not mod_invites:is_expired(Invite);
        _ ->
            false
    end.

% elp:ignore W0048 (no_dialyzer_attribute)
-dialyzer({nowarn_function, list_invites/2}).
%% Dialzyer complains about record construction since we don't allow the wildcard attributes below.
%% I'd reather not adapt the record definition just to be able to use the match_object syntax here.
list_invites(_HostType, Domain) ->
    mnesia:dirty_match_object(#invite_token{inviter = {'_', Domain}, _ = '_'}).

remove_user(_HostType, Domain, User) ->
    Inviter = {User, Domain},
    [ok = mnesia:dirty_delete(invite_token, Token)
     || #invite_token{token = Token} <- mnesia:dirty_index_read(invite_token, Inviter, #invite_token.inviter)],
    F = fun() ->
                get_invite_by_invitee_t(Domain, Inviter)
        end,
    {atomic, Res} = transaction(Domain, F),
    case Res of
        {error, not_found} ->
            ok;
        #invite_token{token = Token} ->
            ok = mnesia:dirty_delete(invite_token, Token)
    end.

remove_domain(_HostType, LServer) ->
    F = fun() ->
                Tokens = mnesia:select(invite_token,
                                       [{#invite_token{token = '$1', inviter = {'_', LServer}, _ = '_'},
                                         [], ['$1']}]),
                lists:foreach(fun(T) -> mnesia:delete({invite_token, T}) end, Tokens)
        end,
    {atomic, ok} = mnesia:transaction(F),
    ok.

-spec set_invitee(binary(), fun(() -> OkOrError), binary(), binary(), binary(), binary()) ->
                     OkOrError | {error, conflict}
    when OkOrError :: ok | {error, term()}.
set_invitee(HostType, Fun, Domain, Token, Invitee, AccountName) ->
    TransactionF =
        fun() ->
           case hd(mnesia:read(invite_token, Token)) of
               #invite_token{type = Type,
                             invitee = OInvitee,
                             account_name = OAccountName}
                   when OInvitee =/= <<>>
                        orelse Type == roster_only
                               andalso OAccountName =/= <<>>
                               andalso AccountName =/= <<>> ->
                   {error, conflict};
               #invite_token{inviter = {_, Domain}} = Invite ->
                   case AccountName of
                       <<>> ->
                           ok = mnesia:write(Invite#invite_token{invitee = Invitee});
                       _ ->
                           ok = mnesia:write(Invite#invite_token{invitee = Invitee,
                                                                 account_name = AccountName})
                   end,
                   ok = Fun()
           end
        end,
    case transaction(HostType, TransactionF) of
        {atomic, Res} -> Res;
        %% different versions of erlang return different results
        %% https://github.com/erlang/otp/issues/10967
        {aborted, {badmatch, {error, _R} = Error }} -> Error;
        {aborted, {{badmatch, {error, _Res} = Error}, _}} -> Error
    end.

-spec clear_all(mongooseim:host_type()) -> ok.
clear_all(_HostType) ->
    mnesia:clear_table(invite_token),
    ok.

transaction(_HostType, Fun) ->
    mnesia:transaction(Fun).
