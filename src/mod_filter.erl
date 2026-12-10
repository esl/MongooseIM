-module(mod_filter).
-moduledoc "Stanza filtering according to a list of rules".
-behaviour(gen_mod).

-include("mongoose_config_spec.hrl").
-include("mongoose.hrl").
-include_lib("jid/include/jid.hrl").

%% gen_mod callbacks
-export([start/2, stop/1, config_spec/0, hooks/1, supported_features/0]).

%% hook handlers
-export([user_send_packet/3]).

-record(regexp, {expr :: binary(), % stored for logs and debugging
                 compiled :: re:mp(),
                 namelist :: [binary()]}).

-type action() :: allow | deny.
-type stanza_type() :: message | presence | iq.
-type server_type() :: component | subdomain | domain | other.
-type jid_conditions() :: #{server_type => server_type(),
                            host_type => mongooseim:host_type(),
                            parent_domain => binary(),
                            user => binary(),
                            server => binary(),
                            resource => binary(),
                            user_regexp => binary(),
                            server_regexp => binary(),
                            resource_regexp => binary()}.
-type rule_config() :: #{action := action(),
                         stanza_type => stanza_type(),
                         sender => jid_conditions(),
                         recipient => jid_conditions()}.
-type condition_key() :: user | server | resource | host_type | server_type
                       | parent_domain
                       | user_regexp | server_regexp | resource_regexp.
-type condition_value() :: binary() | server_type() | regexp().
-type condition() :: {stanza_type, binary()}
                   | {sender | recipient, user | server | resource | host_type, binary()}
                   | {recipient, server_type, server_type()}
                   | {recipient, parent_domain, binary()}
                   | {sender | recipient, user_regexp | server_regexp | resource_regexp, regexp()}.
-type rule() :: {[condition()], action()}.
-type bindings() :: #{binary() => binary()}.
-type regexp() :: #regexp{}.

%% gen_mod callbacks

-spec start(mongooseim:host_type(), gen_mod:module_opts()) -> ok.
start(HostType, #{rules := RuleConfigs}) ->
    Rules = [{conditions(RuleConfig), maps:get(action, RuleConfig)} || RuleConfig <- RuleConfigs],
    persistent_term:put({?MODULE, HostType, rules}, Rules).

-spec stop(mongooseim:host_type()) -> ok.
stop(HostType) ->
    persistent_term:erase({?MODULE, HostType, rules}),
    ok.

-spec supported_features() -> [atom()].
supported_features() ->
    [dynamic_domains].

-spec config_spec() -> mongoose_config_spec:config_section().
config_spec() ->
    #section{items = #{~"rules" => #list{items = rule_config_spec()}},
             defaults = #{~"rules" => []}}.

-spec hooks(mongooseim:host_type()) -> gen_hook:hook_list().
hooks(HostType) ->
    [{user_send_packet, HostType, fun ?MODULE:user_send_packet/3, #{}, 10}].

-spec user_send_packet(mongoose_acc:t(), mongoose_c2s_hooks:params(), gen_hook:extra()) ->
    mongoose_c2s_hooks:result().
user_send_packet(Acc, _Params, #{host_type := HostType}) ->
    Rules = persistent_term:get({?MODULE, HostType, rules}),
    case match_rules(Rules, Acc) of
        allow ->
            {ok, Acc};
        deny ->
            maybe_respond_with_error(mongoose_acc:packet(Acc), Acc),
            {stop, Acc}
    end.

-spec maybe_respond_with_error({jid:jid(), jid:jid(), exml:element()}, mongoose_acc:t()) -> ok.
maybe_respond_with_error({From, To, _Packet}, Acc) ->
    case mongoose_acc:stanza_type(Acc) of
        ~"error" ->
            ok;
        _ ->
            Err = mongoose_xmpp_errors:service_unavailable(~"Filtered by the server"),
            {Acc1, Reply} = jlib:make_error_reply(Acc, Err),
            mongoose_router:route(mongoose_acc:update(To, From, Reply, Acc1)),
            ok
    end.

%% Internal functions

-spec match_rules([rule()], mongoose_acc:t()) -> action().
match_rules([{Conditions, Action} = Rule | Rules], Acc) ->
    case match_conditions(Conditions, Acc, #{}) of
        true ->
            ?LOG_WARNING(#{what => matched_rule, rule => Rule, acc => Acc}),
            Action;
        false ->
            match_rules(Rules, Acc)
    end;
match_rules([], _Acc) ->
    allow.

-spec conditions(rule_config()) -> [condition()].
conditions(RuleConfig) ->
    [{stanza_type, atom_to_binary(Type)} || stanza_type := Type <- RuleConfig] ++
    [prepare_condition(Entity, Key, Value) ||
        Entity := Conditions <- maps:with([sender, recipient], RuleConfig),
        Key := Value <- Conditions].

-spec prepare_condition(sender | recipient, condition_key(), binary() | server_type()) ->
    condition().
prepare_condition(Entity, Key, Expr)
        when Key =:= user_regexp; Key =:= server_regexp; Key =:= resource_regexp ->
    {Entity, Key, compile_regexp(Expr)};
prepare_condition(Entity, Key, Value) ->
    {Entity, Key, Value}.

-spec match_conditions([condition()], mongoose_acc:t(), bindings()) -> boolean().
match_conditions([], _Acc, _Bindings) ->
    true;
match_conditions([{stanza_type, Type} | Rest], Acc, Bindings) ->
    Type =:= mongoose_acc:stanza_name(Acc) andalso match_conditions(Rest, Acc, Bindings);
match_conditions([{Entity, Key, Value} | Rest], Acc, Bindings) ->
    case match_condition(Key, Value, get_jid(Entity, Acc), Bindings) of
        nomatch -> false;
        {match, NewBindings} -> match_conditions(Rest, Acc, NewBindings)
    end.

-spec get_jid(sender | recipient, mongoose_acc:t()) -> jid:jid().
get_jid(sender, Acc) -> mongoose_acc:from_jid(Acc);
get_jid(recipient, Acc) -> mongoose_acc:to_jid(Acc).

-spec match_condition(condition_key(), condition_value(), jid:jid(), bindings()) ->
    {match, bindings()} | nomatch.
match_condition(server_type, ServerType, #jid{lserver = LServer}, Bindings) ->
    match(ServerType, server_type(LServer), Bindings);
match_condition(host_type, HostType, #jid{lserver = LServer}, Bindings) ->
    match({ok, HostType}, mongoose_domain_api:get_host_type(LServer), Bindings);
match_condition(parent_domain, ParentDomain, #jid{lserver = LServer}, Bindings) ->
    match({ok, ParentDomain}, parent_domain(LServer), Bindings);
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

-spec match(term(), term(), bindings()) -> {match, bindings()} | nomatch.
match(Expected, Expected, Bindings) ->
    {match, Bindings};
match(_Expected, _Actual, _Bindings) ->
    nomatch.

-spec match_regexp(regexp(), binary(), bindings()) -> {match, bindings()} | nomatch.
match_regexp(#regexp{compiled = Regexp, namelist = []}, Value, Bindings) ->
    case re:run(Value, Regexp, [{capture, none}]) of
        match -> {match, Bindings};
        nomatch -> nomatch
    end;
match_regexp(#regexp{compiled = Regexp, namelist = CaptureKeys}, Value, Bindings) ->
    maybe
        {match, CaptureValues} ?= re:run(Value, Regexp, [{capture, all_names, binary}]),
        Captures = maps:from_list(lists:zip(CaptureKeys, CaptureValues)),
        {Merged, Merged} ?= {maps:merge(Captures, Bindings), maps:merge(Bindings, Captures)},
        {match, Merged}
    else
        _ -> nomatch
    end.

-spec parent_domain(jid:lserver()) -> {ok, jid:lserver()} | {error, not_found}.
parent_domain(LServer) ->
    case mongoose_domain_api:get_subdomain_info(LServer) of
        {ok, #{parent_domain := ParentDomain}} when is_binary(ParentDomain) ->
            {ok, ParentDomain};
        _ ->
            {error, not_found}
    end.

-spec server_type(jid:lserver()) -> server_type().
server_type(LServer) ->
    case mongoose_domain_api:get_subdomain_info(LServer) of
        {ok, #{packet_handler := Handler}} ->
            case mongoose_packet_handler:module(Handler) of
                mongoose_component -> component;
                _ -> subdomain
            end;
        {error, not_found} ->
            case mongoose_component:has_component(LServer) of
                true ->
                    component;
                false ->
                    case mongoose_domain_api:get_domain_host_type(LServer) of
                        {ok, _HostType} -> domain;
                        {error, not_found} -> other
                    end
            end
    end.

-spec rule_config_spec() -> mongoose_config_spec:config_section().
rule_config_spec() ->
    #section{items = #{~"sender" => jid_config_spec(),
                       ~"recipient" => recipient_jid_config_spec(),
                       ~"stanza_type" => #option{type = atom,
                                                 validate = {enum, [message, presence, iq]}},
                       ~"action" => #option{type = atom,
                                            validate = {enum, [allow, deny]}}},
             required = [~"action"]}.

-spec recipient_jid_config_spec() -> mongoose_config_spec:config_section().
recipient_jid_config_spec() ->
    mongoose_config_utils:merge_sections(jid_config_spec(), extra_recipient_config_spec()).

-spec jid_config_spec() -> mongoose_config_spec:config_section().
jid_config_spec() ->
    #section{items = #{~"user" => #option{type = binary},
                       ~"server" => #option{type = binary},
                       ~"resource" => #option{type = binary},
                       ~"user_regexp" => #option{type = binary, validate = regexp},
                       ~"server_regexp" => #option{type = binary, validate = regexp},
                       ~"resource_regexp" => #option{type = binary, validate = regexp}}}.

-spec extra_recipient_config_spec() -> mongoose_config_spec:config_section().
extra_recipient_config_spec() ->
    #section{items = #{~"server_type" => #option{type = atom, validate = {enum, server_types()}},
                       ~"host_type" => #option{type = binary, validate = non_empty},
                       ~"parent_domain" => #option{type = binary}}}.

-spec server_types() -> [server_type()].
server_types() ->
    [component, subdomain, domain, other].

-spec compile_regexp(binary()) -> regexp().
compile_regexp(Expr) ->
    {ok, Compiled} = re:compile(Expr, [unicode, ucp]),
    {namelist, CaptureKeys} = re:inspect(Compiled, namelist),
    #regexp{expr = Expr, compiled = Compiled, namelist = CaptureKeys}.
