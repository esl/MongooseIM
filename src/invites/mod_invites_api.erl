-module(mod_invites_api).

%% commands
-export([cleanup_expired/1,
         delete_invite_by_token/2,
         expire_invite_by_token/2,
         expire_invites/1,
         generate_invite/2,
         generate_reset_token/1,
         list_invites/1]).

-export([format_invite/2]).

-include("mod_invites.hrl").
-include("jlib.hrl").

-type cmd_error() :: {error, {atom(), iodata()}}.

-define(with_host_type(BLOCK), with_host_type(Domain, fun(HostType) -> BLOCK end)).

with_host_type(Domain, Fun) ->
    maybe
        {ok, HostType} ?= mongoose_domain_api:get_domain_host_type(Domain),
        Result = Fun(HostType),
        pretty_format_command_result(Result)
    else
        {error, not_found} ->
            {error, {<<"domain_not_found">>, pretty_format_command_error(host_unknown)}}
    end.

-spec cleanup_expired(Domain :: binary()) -> non_neg_integer() | cmd_error().
cleanup_expired(Domain) ->
    ?with_host_type(mod_invites_backend:cleanup_expired(HostType, Domain)).

-spec delete_invite_by_token(binary(), binary()) -> ok | cmd_error().
delete_invite_by_token(Domain, Token) ->
    ?with_host_type(mod_invites_backend:delete_invite_by_token(HostType, Domain, Token)).

-spec expire_invites(jid:jid()) -> non_neg_integer() | cmd_error().
expire_invites(#jid{luser = User, lserver = Domain}) ->
    ?with_host_type(mod_invites_backend:expire_tokens(HostType, Domain, User)).

-spec expire_invite_by_token(binary(), binary()) -> ok | cmd_error().
expire_invite_by_token(Domain, Token) ->
    ?with_host_type(mod_invites_backend:expire_invite_by_token(HostType, Domain, Token)).

-spec generate_invite(binary(), binary()) -> mod_invites:invite_token() | cmd_error().
generate_invite(Domain, AccountName) ->
    ?with_host_type(mod_invites:create_account_invite(HostType, {<<>>, Domain}, AccountName, false)).

-spec generate_reset_token(jid:jid()) -> mod_invites:invite_token() | cmd_error().
generate_reset_token(#jid{luser = User, lserver = Domain}) ->
    ?with_host_type(mod_invites:create_reset_token(HostType, User, Domain)).

-spec list_invites(Domain :: binary()) -> [mod_invites:invite_token()] | cmd_error().
list_invites(Domain) ->
    ?with_host_type(mod_invites_backend:list_invites(HostType, Domain)).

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

format_invite(HostType,
              #invite_token{token = Token,
                            inviter = Inviter = {User, Domain},
                            invitee = Invitee,
                            created_at = CreatedAt,
                            expires = Expires,
                            type = Type,
                            account_name = AccountName} =
                  Invite) ->
    #{<<"token">> => Token,
      <<"valid">> => mod_invites:is_token_valid(HostType, Token, Inviter),
      <<"created_at">> => mod_invites:encode_datetime(CreatedAt),
      <<"expires">> => mod_invites:encode_datetime(Expires),
      <<"type">> => Type,
      <<"inviter">> => jid:to_binary(jid:make_bare(User, Domain)),
      <<"invitee">> => Invitee,
      <<"account_name">> => AccountName,
      <<"token_uri">> => mod_invites:token_uri(HostType, Invite),
      <<"landing_page">> => mod_invites:landing_page(HostType, Domain, Invite)
     }.
