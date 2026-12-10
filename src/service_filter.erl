-module(service_filter).
-moduledoc "Stanza filtering according to a list of rules".
-behaviour(mongoose_service).

-include("mongoose_config_spec.hrl").
-include("mongoose.hrl").
-include_lib("jid/include/jid.hrl").

%% mongoose_service callbacks
-export([start/1, stop/0, config_spec/0]).

%% hook handlers
-export([filter_packet/3]).

%% config processing callbacks
-export([process_regexp/1]).

-type action() :: allow | deny.
-type jid_conditions() :: #{is_component => boolean(),
                            host_type => mongooseim:host_type(),
                            user => binary(),
                            server => binary(),
                            resource => binary(),
                            user_regexp => regexp(),
                            server_regexp => regexp(),
                            resource_regexp => regexp()}.
-type rule() :: #{action := action(),
                  origin => mongoose_acc:origin(),
                  sender => jid_conditions(),
                  recipient => jid_conditions()}.
-type bindings() :: #{binary() => binary()}.
-type regexp() :: {re:mp(), [binary()]}.

%% mongoose_service callbacks

-spec start(mongoose_service:options()) -> ok.
start(_Opts) ->
    gen_hook:add_handlers(hooks()).

-spec stop() -> ok.
stop() ->
    gen_hook:delete_handlers(hooks()).

-spec config_spec() -> mongoose_config_spec:config_section().
config_spec() ->
    #section{items = #{~"rules" => #list{items = rule_config_spec()}},
             defaults = #{~"rules" => []}}.

-spec hooks() -> gen_hook:hook_list().
hooks() ->
    [{filter_packet, global, fun ?MODULE:filter_packet/3, #{}, 10}].

-spec filter_packet(FPacketAcc, gen_hook:hook_params(), gen_hook:extra()) ->
          {ok, FPacketAcc} | {stop, drop} when
      FPacketAcc :: mongoose_hooks:filter_packet_acc() | drop.
filter_packet(FPacketAcc, _, _) ->
    maybe
        {_From, _To, Acc, _Packet} ?= FPacketAcc,
        false ?= mongoose_acc:get(?MODULE, ignore, false, Acc),
        Rules = mongoose_config:get_opt([services, ?MODULE, rules]),
        deny ?= match_rules(Rules, Acc),
        maybe_respond_with_error(FPacketAcc),
        {stop, drop}
    else
        _ -> {ok, FPacketAcc}
    end.

maybe_respond_with_error({From, To, Acc, _Packet}) ->
    case mongoose_acc:stanza_type(Acc) of
        ~"error" ->
            ok;
        _ ->
            Err = mongoose_xmpp_errors:service_unavailable(~"Filtered by the server"),
            Acc1 = mongoose_acc:set_permanent(?MODULE, ignore, true, Acc),
            {Acc2, Reply} = jlib:make_error_reply(Acc1, Err),
            mongoose_router:route(mongoose_acc:update(To, From, Reply, Acc2)),
            ok
    end.

%% Internal functions

-spec match_rules([rule()], mongoose_acc:t()) -> action().
match_rules([#{action := Action} = Rule | Rules], Acc) ->
    case match_conditions(conditions(Rule), Acc, #{}) of
        true ->
            ?LOG_WARNING("Matched rule ~p for acc ~p", [Rule, Acc]),
            Action;
        false ->
            match_rules(Rules, Acc)
    end;
match_rules([], _Acc) ->
    allow.

conditions(Rule) ->
    [{Entity, Key, Value} || Entity := Conditions <- maps:with([sender, recipient], Rule),
                             Key := Value <- Conditions].

match_conditions([], _Acc, _Bindings) ->
    true;
match_conditions([{Entity, Key, Value} | Rest], Acc, Bindings) ->
    case match_condition(Key, Value, get_jid(Entity, Acc), Bindings) of
        nomatch -> false;
        {match, NewBindings} -> match_conditions(Rest, Acc, NewBindings)
    end.

get_jid(sender, Acc) -> mongoose_acc:from_jid(Acc);
get_jid(recipient, Acc) -> mongoose_acc:to_jid(Acc).

match_condition(is_component, IsLocal, #jid{lserver = LServer}, Bindings) ->
    match(IsLocal, is_component(LServer), Bindings);
match_condition(host_type, HostType, #jid{lserver = LServer}, Bindings) ->
    match({ok, HostType}, mongoose_domain_api:get_host_type(LServer), Bindings);
match_condition(user, User, #jid{luser = LUser}, Bindings) ->
    match(User, LUser, Bindings);
match_condition(server, Server, #jid{lserver = LServer}, Bindings) ->
    match(Server, LServer, Bindings);
match_condition(resource, Resource, #jid{lresource = LResource}, Bindings) ->
    match(Resource, LResource, Bindings);
match_condition(user_regexp, Regexp, #jid{luser = LUser}, Bindings) ->
    match_regexp(Regexp, LUser, Bindings);
match_condition(server_regexp, Regexp, #jid{lserver = LServer}, Bindings) ->
    match_regexp(Regexp, LServer, Bindings);
match_condition(resource_regexp, Regexp, #jid{lresource = LResource}, Bindings) ->
    match_regexp(Regexp, LResource, Bindings).

match(Expected, Expected, Bindings) ->
    {match, Bindings};
match(_Expected, _Actual, _Bindings) ->
    nomatch.

-spec match_regexp(regexp(), binary(), bindings()) -> {match, bindings()} | nomatch.
match_regexp({Regexp, []}, Value, Bindings) ->
    case re:run(Value, Regexp, [{capture, none}]) of
        match -> {match, Bindings};
        nomatch -> nomatch
    end;
match_regexp({Regexp, CaptureKeys}, Value, Bindings) ->
    maybe
        {match, CaptureValues} ?= re:run(Value, Regexp, [{capture, all_names, binary}]),
        Captures = maps:from_list(lists:zip(CaptureKeys, CaptureValues)),
        {Merged, Merged} ?= {maps:merge(Captures, Bindings), maps:merge(Bindings, Captures)},
        {match, Merged}
    else
        _ -> nomatch
    end.

-spec is_component(jid:lserver()) -> boolean().
is_component(LServer) ->
    case mongoose_domain_api:get_subdomain_info(LServer) of
        {ok, #{packet_handler := Handler}} ->
            mongoose_packet_handler:module(Handler) =:= mongoose_component;
        {error, not_found} ->
            mongoose_component:has_component(LServer)
    end.

-spec rule_config_spec() -> mongoose_config_spec:config_section().
rule_config_spec() ->
    #section{items = #{~"sender" => jid_config_spec(),
                       ~"recipient" => jid_config_spec(),
                       ~"origin" => #option{type = atom,
                                            validate = {enum, [xmpp_c2s, xmpp_s2s, xmpp_component,
                                                               server, admin_api, client_api]}},
                       ~"action" => #option{type = atom,
                                            validate = {enum, [allow, deny]}}},
             required = [~"action"]}.

-spec jid_config_spec() -> mongoose_config_spec:config_section().
jid_config_spec() ->
    #section{items = #{~"is_component" => #option{type = boolean},
                       ~"host_type" => #option{type = binary, validate = non_empty},
                       ~"user" => #option{type = binary},
                       ~"server" => #option{type = binary},
                       ~"resource" => #option{type = binary},
                       ~"user_regexp" => regexp_option(),
                       ~"server_regexp" => regexp_option(),
                       ~"resource_regexp" => regexp_option()}}.

regexp_option() ->
    #option{type = binary, process = fun ?MODULE:process_regexp/1}.

-spec process_regexp(binary()) -> regexp().
process_regexp(Regexp) ->
    case re:compile(Regexp, [unicode]) of
        {ok, Compiled} ->
            {namelist, CaptureKeys} = re:inspect(Compiled, namelist),
            {Compiled, CaptureKeys};
        {error, {Reason, Offset}} ->
            error(#{what => invalid_regexp, text => ~"Invalid regular expression",
                    regexp => Regexp, regexp_reason => Reason, regexp_offset => Offset})
    end.
