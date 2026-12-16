%%%----------------------------------------------------------------------
%%% File    : mod_invites_rdbms.erl
%%% Author  : Stefan Strigler <stefan@strigler.de>
%%% Created : Mon Jul 20 2026 by Stefan Strigler <stefan@strigler.de>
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
-module(mod_invites_rdbms).

-behaviour(mod_invites_backend).

-include("mod_invites.hrl").

-export([start/2, stop/1]).

-export([ cleanup_expired/2
        , create_invite_t/2
        , delete_invite_by_token/3
        , expire_invite_by_token/3
        , expire_tokens/3
        , get_invite/3
        , get_invite_by_invitee_t/2
        , get_invites_t/2
        , is_reserved_t/4
        , is_token_valid/3
        , list_invites/2
        , remove_user/3
        , remove_domain/2
        , set_invitee/6
        , transaction/2
        ]).

-export([clear_all/1]).
-ignore_xref([clear_all/1]).

-import(mongoose_rdbms, [prepare/4, execute_successfully/3, sql_transaction/2]).

-define(SELECT_INVITE(Where),
        <<"SELECT lserver, token, luser, invitee, type, account_name, expires, created_at FROM invites WHERE "Where>>).

-spec start(mongooseim:host_type(), gen_mod:module_opts()) -> ok.
start(HostType, _Opts) ->
    prepare_queries(HostType),
    ok.

-spec stop(HostType :: mongooseim:host_type()) -> ok.
stop(_HostType) ->
    ok.

prepare_queries(_HostType) ->
    prepare(invites_cleanup_expired, invites,
            [lserver, expires],
            <<"DELETE FROM invites WHERE lserver = ? AND expires < ?">>),
    prepare(invites_create_invite, invites, [token, luser, lserver, type, created_at, expires, account_name],
            <<"INSERT INTO invites (token, luser, lserver, type, created_at, expires, account_name)"
              " VALUES (?, ?, ?, ?, ?, ?, ?)">>),
    prepare(invites_delete_invite_by_token, invites, [lserver, token],
           <<"DELETE FROM invites WHERE lserver = ? AND token = ?">>),
    prepare(invites_expire_invite_by_token, invites, [lserver, token],
           <<"UPDATE invites SET expires = '1970-01-01 00:00:01' WHERE lserver = ? AND token = ?">>),
    prepare(invites_expire_tokens, invites, [lserver, luser, expires],
           <<"UPDATE invites SET expires = '1970-01-01 00:00:01' WHERE lserver = ? AND luser = ?"
             " AND expires > ? AND type != 'R'">>),
    prepare(invites_get_invite, invites, [lserver, token],
           ?SELECT_INVITE("lserver = ? AND token = ?")),
    prepare(invites_get_invite_by_invitee, invites, [lserver, invitee, account_name],
           ?SELECT_INVITE(
              "lserver = ? AND (type != 'R' AND type != 'T' AND invitee = ? OR "
              "type = 'R' AND account_name = ?)")),
    prepare(invites_get_invites, invites, [lserver, luser],
            ?SELECT_INVITE("lserver = ? AND luser = ?")),
    prepare(invites_is_reserved, invites, [lserver, token, account_name, expires],
           <<"SELECT COUNT(*) FROM invites WHERE lserver = ? AND token != ? AND account_name = ?"
             " AND invitee = '' AND expires > ?">>),
    prepare(invites_is_token_valid, invites, [lserver, token, expires, luser, luser],
           <<"SELECT token FROM invites WHERE lserver = ? AND token = ? AND invitee = '' and expires > ?"
             " AND (? = '' OR luser = ?)">>),
    prepare(invites_list_invites, invites, [lserver],
            ?SELECT_INVITE("lserver = ?")),
    prepare(invites_remove_user, invites, [lserver, luser],
           <<"DELETE FROM invites WHERE lserver = ? AND luser = ?">>),
    prepare(invites_set_invitee, invites, [invitee, account_name, account_name, lserver, token, account_name],
           <<"UPDATE invites SET invitee = ?, account_name ="
             " CASE WHEN ? = '' THEN account_name ELSE ? END"
             " WHERE lserver = ? AND token = ? AND invitee = '' AND (type != 'R' OR account_name = '' OR ? = '')">>),
    prepare(invites_clear_all, invites, [], <<"DELETE FROM invites">>),
    prepare(invites_remove_domain, invites, [domain], <<"DELETE FROM invites WHERE lserver = ?">>),
    ok.

cleanup_expired(HostType, Domain) ->
    Now = calendar:universal_time(),
    {updated, Count} = exec(HostType, invites_cleanup_expired, [Domain, Now]),
    Count.

create_invite_t(HostType, Invite) ->
    #invite_token{inviter = {User, Domain},
                  token = Token,
                  account_name = AccountName,
                  created_at = CreatedAt,
                  expires = Expires,
                  type = Type0} = Invite,
    Type = enc_type(Type0),

    {updated, 1} = execute_successfully(
                     HostType, invites_create_invite,
                     [Token, User, Domain, Type, CreatedAt, Expires, AccountName]),
    ok.

delete_invite_by_token(HostType, Domain, Token) ->
    ensure_exists(exec(HostType, invites_delete_invite_by_token, [Domain, Token])).

expire_invite_by_token(HostType, Domain, Token) ->
    ensure_exists(exec(HostType, invites_expire_invite_by_token, [Domain, Token])).

expire_tokens(HostType, Domain, User) ->
    Now = calendar:universal_time(),
    {updated, Count} = exec(HostType, invites_expire_tokens, [Domain, User, Now]),
    Count.

get_invite(HostType, Domain, Token) ->
    row_to_invite(exec(HostType, invites_get_invite, [Domain, Token])).

get_invite_by_invitee_t(HostType, {User, Domain}) ->
    Invitee = jid:to_bare_binary(jid:make_bare(User, Domain)),
    row_to_invite(execute_successfully(HostType, invites_get_invite_by_invitee, [Domain, Invitee, User])).

get_invites_t(HostType, {User, Domain}) ->
    rows_to_invites(execute_successfully(HostType, invites_get_invites, [Domain, User])).

is_reserved_t(HostType, Domain, Token, AccountName) ->
    Now = calendar:universal_time(),
    count(execute_successfully(HostType, invites_is_reserved, [Domain, Token, AccountName, Now])) > 0.

is_token_valid(HostType, Token, {User, Domain}) ->
    Now = calendar:universal_time(),
    case exec(HostType, invites_is_token_valid, [Domain, Token, Now, User, User]) of
        {selected, []} ->
            false;
       {selected, _} ->
            true
    end.

list_invites(HostType, Domain) ->
    rows_to_invites(exec(HostType, invites_list_invites, [Domain])).

remove_user(HostType, Domain, User) ->
    {updated, _} = exec(HostType, invites_remove_user, [Domain, User]),
    F = fun() ->
                get_invite_by_invitee_t(Domain, {User, Domain})
        end,
    {atomic, Res} = transaction(Domain, F),
    case Res of
        {error, not_found} ->
            ok;
        #invite_token{token = Token} ->
            ok = delete_invite_by_token(HostType, Domain, Token)
    end.

remove_domain(HostType, Domain) ->
    {updated, _} = exec(HostType, invites_remove_domain, [Domain]),
    ok.

set_invitee(HostType, Fun, Domain, Token, Invitee, AccountName) ->
    TransactionF = fun() ->
                case execute_successfully(
                       HostType, invites_set_invitee,
                       [Invitee, AccountName, AccountName, Domain, Token, AccountName])
                of
                    {updated, 1} ->
                        ok = Fun();
                    {updated, 0} ->
                        {error, conflict}
                end
        end,
    case transaction(HostType, TransactionF) of
        {atomic, Res} -> Res;
        {aborted, {badmatch, {error, _R} = Error }} -> Error
    end.

-spec clear_all(mongooseim:host_type()) -> ok.
clear_all(HostType) ->
    {updated, _} = execute_successfully(HostType, invites_clear_all, []),
    ok.

transaction(HostType, Fun) ->
    sql_transaction(HostType, Fun).

%%--------------------------------------------------------------------
%%| helpers

exec(HostType, Fun, Args) ->
    trans(HostType, fun() -> execute_successfully(HostType, Fun, Args) end).

trans(HostType, F) ->
    {atomic, Res} = sql_transaction(HostType, F),
    Res.

ensure_exists({updated, 1}) -> ok;
ensure_exists({updated, 0}) -> {error, not_found}.

count({selected, [{Count}]}) -> Count.

enc_type(roster_only) ->
    <<"R">>;
enc_type(account_subscription) ->
    <<"S">>;
enc_type(account_only) ->
    <<"A">>;
enc_type(reset_token) ->
    <<"T">>.

dec_type(<<"R">>) ->
    roster_only;
dec_type(<<"S">>) ->
    account_subscription;
dec_type(<<"A">>) ->
    account_only;
dec_type(<<"T">>) ->
    reset_token.

row_to_invite({selected, Rows}) ->
    row_to_invite(Rows);
row_to_invite([]) ->
    {error, not_found};
row_to_invite([Row]) ->
    row_to_invite(Row);
row_to_invite({Host, Token, User, Invitee, Type, AccountName, Expires, CreatedAt}) ->
    #invite_token{
       token = Token,
       inviter = {User, Host},
       invitee = Invitee,
       type = dec_type(list_to_binary([Type])),
       account_name = AccountName,
       expires = fix_datetime(Expires),
       created_at = fix_datetime(CreatedAt)
      }.

fix_datetime({Date, {Hours, Minutes, Seconds}}) ->
    {Date, {Hours, Minutes, floor(Seconds)}}.

rows_to_invites({selected, Rows}) ->
    [row_to_invite(Row) || Row <- Rows].
