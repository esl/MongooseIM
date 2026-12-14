-module(mod_invites_api).

%% commands
-export([cleanup_expired/1,
         delete_invite_by_token/2,
         expire_invite_by_token/2,
         expire_invites/2,
         generate_invite/2,
         generate_reset_token/2,
         list_invites/1]).

-import(mod_invites, [try_db_call/3]).

-include("mod_invites.hrl").

-type cmd_error() :: {error, {atom(), iodata()}}.

-define(with_host_type(BLOCK), with_host_type(Host, fun(HostType) -> BLOCK end)).

with_host_type(Host, Fun) ->
    maybe
        {ok, HostType} ?= mongoose_domain_api:get_host_type(Host),
        Result = Fun(HostType),
        pretty_format_command_result(Result)
    else
        {error, not_found} ->
            {error, {<<"domain_not_found">>, pretty_format_command_error(host_unknown)}}
    end.

-spec cleanup_expired(Host :: binary()) -> non_neg_integer() | cmd_error().
cleanup_expired(Host) ->
    ?with_host_type(try_db_call(HostType, cleanup_expired, [Host])).

-spec delete_invite_by_token(binary(), binary()) -> ok | cmd_error().
delete_invite_by_token(Host, Token) ->
    ?with_host_type(try_db_call(HostType, delete_invite_by_token, [Host, Token])).

-spec expire_invites(binary(), binary()) -> non_neg_integer() | cmd_error().
expire_invites(Host, User) ->
    ?with_host_type(try_db_call(HostType, expire_tokens, [User, Host])).

-spec expire_invite_by_token(binary(), binary()) -> ok | cmd_error().
expire_invite_by_token(Host, Token) ->
    ?with_host_type(try_db_call(HostType, expire_invite_by_token, [Host, Token])).

-spec generate_invite(binary(), binary()) -> mod_invites:invite_token() | cmd_error().
generate_invite(Host, User) ->
    ?with_host_type(mod_invites:create_account_invite(HostType, {<<>>, Host}, User, false)).

-spec generate_reset_token(binary(), binary()) -> mod_invites:invite_token() | cmd_error().
generate_reset_token(Host, User) ->
    ?with_host_type(mod_invites:create_reset_token(HostType, User, Host)).

-spec list_invites(Host :: binary()) -> [mod_invites:invite_token()] | cmd_error().
list_invites(Host) ->
    ?with_host_type(mod_invites:try_db_call(HostType, list_invites, [Host])).

-spec pretty_format_command_result({error, atom()} | {ok, term() | term()}) -> cmd_error() | term().
pretty_format_command_result({error, Error}) ->
    {error, {to_error(Error), pretty_format_command_error(Error)}};
pretty_format_command_result({ok, Result}) ->
    Result;
pretty_format_command_result(Result) ->
    Result.

to_error({module_not_loaded, _, _}) ->
    <<"host_unknown">>;
to_error(Tuple) when is_tuple(Tuple), is_atom(element(1, Tuple)) ->
    atom_to_binary(element(1, Tuple));
to_error(Atom) when is_atom(Atom) ->
    atom_to_binary(Atom).

pretty_format_command_error({module_not_loaded, ?MODULE, Host}) ->
     lists:flatten(
         io_lib:format("Virtual host not known: ~s", [binary_to_list(Host)]));
pretty_format_command_error(host_unknown) ->
    "Virtual host not known";
pretty_format_command_error(not_found) ->
    "Token not found";
pretty_format_command_error(user_exists) ->
    "Username already taken";
pretty_format_command_error(user_not_found) ->
    "User does not exist";
pretty_format_command_error(reserved) ->
    "Username is reserved";
pretty_format_command_error(account_name_invalid) ->
    "Username is invalid";
pretty_format_command_error(Reason) ->
    lists:flatten(io_lib:format("command failed with reason: ~p", [Reason])).
