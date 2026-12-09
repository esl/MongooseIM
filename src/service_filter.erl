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
-type jid_conditions() :: #{is_local_component => boolean(),
                            host_type => mongooseim:host_type(),
                            user_regexp => re:mp(),
                            server_regexp => re:mp(),
                            resource_regexp => re:mp()}.
-type rule() :: #{action := action(),
                  sender => jid_conditions(),
                  recipient => jid_conditions()}.
-type bindings() :: #{binary() => binary()}.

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
        {From, To, Acc, _Packet} ?= FPacketAcc,
        false ?= mongoose_acc:get(?MODULE, ignore, false, Acc),
        Rules = mongoose_config:get_opt([services, ?MODULE, rules]),
        deny ?= match_rules(Rules, From, To),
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

-spec match_rules([rule()], jid:jid(), jid:jid()) -> action().
match_rules([#{action := Action} = Rule | Rules], From, To) ->
    case match_conditions(conditions(Rule), From, To, #{}) of
        true ->
            ?LOG_WARNING("Matched rule ~p, from: ~p, to: ~p", [Rule, From, To]),
            Action;
        false ->
            match_rules(Rules, From, To)
    end;
match_rules([], _From, _To) ->
    allow.

conditions(Rule) ->
    [{Entity, Key, Value} || Entity := Conditions <- maps:with([sender, recipient], Rule),
                             Key := Value <- Conditions].

match_conditions([], _From, _To, _Bindings) ->
    true;
match_conditions([{sender, Key, Value} | Rest], From, To, Bindings) ->
    case match_condition(Key, Value, From, Bindings) of
        no_match -> false;
        {match, NewBindings} -> match_conditions(Rest, From, To, NewBindings)
    end;
match_conditions([{recipient, Key, Value} | Rest], From, To, Bindings) ->
    case match_condition(Key, Value, To, Bindings) of
        no_match -> false;
        {match, NewBindings} -> match_conditions(Rest, From, To, NewBindings)
    end.

match_condition(is_local_component, IsLocal, #jid{lserver = LServer}, _Bindings) ->
    is_local_component(LServer) =:= IsLocal;
match_condition(host_type, HostType, #jid{lserver = LServer}, _Bindings) ->
    mongoose_domain_api:get_host_type(LServer) =:= {ok, HostType};
match_condition(user_regexp, Regexp, #jid{luser = LUser}, Bindings) ->
    match_regexp(Regexp, LUser, Bindings);
match_condition(server_regexp, Regexp, #jid{lserver = LServer}, Bindings) ->
    match_regexp(Regexp, LServer, Bindings);
match_condition(resource_regexp, Regexp, #jid{lresource = LResource}, Bindings) ->
    match_regexp(Regexp, LResource, Bindings).

-spec match_regexp(re:mp(), binary(), bindings()) -> {match, bindings()} | no_match.
match_regexp(Regexp, Value, Bindings) ->
    {namelist, CaptureKeys} = re:inspect(Regexp, namelist),
    maybe
        {match, CaptureValues} ?= re:run(Value, Regexp, [{capture, all_names, binary}]),
        Captures = maps:from_list(lists:zip(CaptureKeys, CaptureValues)),
        Bindings ?= maps:with(maps:keys(Bindings), Captures),
        {match, maps:merge(Bindings, Captures)}
    else
        _ -> no_match
    end.

-spec is_local_component(jid:lserver()) -> boolean().
is_local_component(LServer) ->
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
                       ~"action" => #option{type = atom,
                                            validate = {enum, [allow, deny]}}},
             required = [~"action"]}.

-spec jid_config_spec() -> mongoose_config_spec:config_section().
jid_config_spec() ->
    #section{items = #{~"is_local_component" => #option{type = boolean},
                       ~"host_type" => #option{type = binary, validate = non_empty},
                       ~"user_regexp" => regexp_option(),
                       ~"server_regexp" => regexp_option(),
                       ~"resource_regexp" => regexp_option()}}.

regexp_option() ->
    #option{type = binary, process = fun ?MODULE:process_regexp/1}.

-spec process_regexp(binary()) -> re:mp().
process_regexp(Regexp) ->
    case re:compile(Regexp, [unicode]) of
        {ok, Compiled} ->
            Compiled;
        {error, {Reason, Offset}} ->
            error(#{what => invalid_regexp, text => ~"Invalid regular expression",
                    regexp => Regexp, regexp_reason => Reason, regexp_offset => Offset})
    end.
