%%%----------------------------------------------------------------------
%%% File    : mod_invites_db_backend.erl
%%% Author  : Stefan Strigler <stefan@strigler.de>
%%% Purpose : Invites DB behaviour
%%% Created : 13 July 2016 by Stefan Strigler <stefan@strigler.de>
%%%----------------------------------------------------------------------

-module(mod_invites_db_backend).

-author('stefan@strigler.de').

-define(MAIN_MODULE, mod_invites_db).

-export([start/2, stop/1]).

-export([clear_all/1]).
-ignore_xref([clear_all/1]).

-callback cleanup_expired(HostType :: binary(), Domain :: binary()) -> non_neg_integer().
-callback create_invite_t(HostType :: binary(), Invite :: mod_invites:invite_token()) -> mod_invites:invite_token().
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
-callback is_token_valid(Host :: binary(), binary(), {binary(), binary()}) -> boolean().
-callback list_invites(HostType :: binary(), Host :: binary()) -> [tuple()].
-callback remove_user(HostType :: binary(), User :: binary(), Domain :: binary()) -> any().
-callback set_invitee(HostType :: binary(),
                      Fun :: fun(() -> OkOrError),
                                Host :: binary(),
                                Token :: binary(),
                                Invitee :: binary(),
                                AccountName :: binary()) -> OkOrError | {error, conflict}
 when OkOrError :: ok | {error, term()}.
-callback transaction(HostType:: binary(), fun(() -> T)) -> {atomic, T} | {aborted, any()}.

-callback start(mongooseim:host_type(), gen_mod:module_opts()) -> ok.
-callback stop(mongooseim:host_type()) -> ok.

-spec start(mongooseim:host_type(), gen_mod:module_opts()) -> ok.
start(HostType, Opts) ->
    TrackedFuns = [],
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
