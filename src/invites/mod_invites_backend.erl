%%%----------------------------------------------------------------------
%%% File    : mod_invites_backend.erl
%%% Author  : Stefan Strigler <stefan@strigler.de>
%%% Purpose : Invites DB behaviour
%%% Created : 13 July 2016 by Stefan Strigler <stefan@strigler.de>
%%%----------------------------------------------------------------------

-module(mod_invites_backend).

-author('stefan@strigler.de').

-define(MAIN_MODULE, mod_invites).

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

-callback clear_all(mongooseim:host_type()) -> ok.
-callback cleanup_expired(HostType :: binary(), Domain :: binary()) -> non_neg_integer().
-callback create_invite_t(HostType :: binary(), Invite :: mod_invites:invite_token()) -> ok.
-callback delete_invite_by_token(HostType :: binary(), Domain :: binary(), Token :: binary()) -> ok | {error, not_found}.
-callback expire_invite_by_token(HostType :: binary(), Domain :: binary(), Token :: binary()) -> ok | {error, not_found}.
-callback expire_tokens(HostType :: binary(), Domain :: binary(), User :: binary()) -> non_neg_integer().
-callback get_invite(HostType :: binary(), Domain :: binary(), Token :: binary()) ->
    mod_invites:invite_token() | {error, not_found}.
-callback get_invite_by_invitee_t(HostType :: binary(), Invitee :: {User :: binary(), Domain :: binary()}) ->
    mod_invites:invite_token() | {error, not_found}.
-callback get_invites_t(HostType :: binary(), Inviter :: {User :: binary(), Domain :: binary()}) ->
    [mod_invites:invite_token()].
-callback is_reserved_t(HostType :: binary(), Domain :: binary(), Token :: binary(), AccountName :: binary()) -> boolean().
-callback is_token_valid(HostType :: binary(), Token :: binary(), {User :: binary(), Domain :: binary()}) -> boolean().
-callback list_invites(HostType :: binary(), Domain :: binary()) -> [tuple()].
-callback remove_user(HostType :: binary(), Domain :: binary(), User :: binary()) -> any().
-callback remove_domain(HostType :: binary(), Domain :: binary()) -> ok.
-callback set_invitee(HostType :: binary(),
                      fun(() -> OkOrError),
                         Domain :: binary(),
                         Token :: binary(),
                         Invitee :: binary(),
                         AccountName :: binary()) -> OkOrError | {error, conflict}
 when OkOrError :: ok | {error, term()}.
-callback transaction(HostType:: binary(), fun(() -> T)) -> {atomic, T} | {aborted, any()}.

-callback start(mongooseim:host_type(), gen_mod:module_opts()) -> ok.
-callback stop(mongooseim:host_type()) -> ok.

-spec start(mongooseim:host_type(), gen_mod:module_opts()) -> ok.
start(HostType, Opts) ->
    TrackedFuns = [cleanup_expired,
                   create_invite_t,
                   delete_invite_by_token,
                   expire_invite_by_token,
                   expire_tokens,
                   remove_domain,
                   remove_user,
                   set_invitee
                  ],
    mongoose_backend:init(HostType, ?MAIN_MODULE, TrackedFuns, Opts),
    Args = [HostType, Opts],
    mongoose_backend:call(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, Args).

-spec stop(mongooseim:host_type()) -> ok.
stop(HostType) ->
    Args = [HostType],
    mongoose_backend:call(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, Args).

-spec clear_all(mongooseim:host_type()) -> ok.
clear_all(HostType) ->
    mongoose_backend:call(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType]).

cleanup_expired(HostType, Domain) ->
    mongoose_backend:call_tracked(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, Domain]).

create_invite_t(HostType, Invite) ->
    mongoose_backend:call_tracked(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, Invite]).

delete_invite_by_token(HostType, Domain, Token) ->
    mongoose_backend:call_tracked(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, Domain, Token]).

expire_invite_by_token(HostType, Domain, Token) ->
    mongoose_backend:call_tracked(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, Domain, Token]).

expire_tokens(HostType, Domain, User) ->
    mongoose_backend:call_tracked(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, Domain, User]).

get_invite(HostType, Domain, Token) ->
    mongoose_backend:call(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, Domain, Token]).

get_invite_by_invitee_t(HostType, Invitee) ->
    mongoose_backend:call(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, Invitee]).

get_invites_t(HostType, Inviter) ->
    mongoose_backend:call(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, Inviter]).

is_reserved_t(HostType, Domain, Token, AccountName) ->
    mongoose_backend:call(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, Domain, Token, AccountName]).

is_token_valid(HostType, Token, Inviter) ->
    mongoose_backend:call(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, Token, Inviter]).

list_invites(HostType, Domain) ->
    mongoose_backend:call(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, Domain]).

remove_user(HostType, Domain, User) ->
    mongoose_backend:call_tracked(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, Domain, User]).

remove_domain(HostType, Domain) ->
    mongoose_backend:call_tracked(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, Domain]).

set_invitee(HostType, Fun, Domain, Token, Invitee, AccountName) ->
    mongoose_backend:call_tracked(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, Fun, Domain, Token, Invitee, AccountName]).

transaction(HostType, Fun) ->
    mongoose_backend:call(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, Fun]).
