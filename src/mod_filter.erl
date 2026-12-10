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

%% config processing callbacks
-export([process_regexp/1]).

-type action() :: allow | deny.
-type server_type() :: component | subdomain | domain | other.
-type jid_conditions() :: #{server_type => server_type(),
                            host_type => mongooseim:host_type(),
                            user => binary(),
                            server => binary(),
                            resource => binary(),
                            user_regexp => regexp(),
                            server_regexp => regexp(),
                            resource_regexp => regexp()}.
-type rule() :: #{action := action(),
                  sender => jid_conditions(),
                  recipient => jid_conditions()}.
-type bindings() :: #{binary() => binary()}.
-type regexp() :: {re:mp(), [binary()]}.

%% gen_mod callbacks

-spec start(mongooseim:host_type(), gen_mod:module_opts()) -> ok.
start(_HostType, _Opts) ->
    ok.

-spec stop(mongooseim:host_type()) -> ok.
stop(_HostType) ->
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
    Rules = gen_mod:get_module_opt(HostType, ?MODULE, rules),
    case match_rules(Rules, Acc) of
        allow ->
            {ok, Acc};
        deny ->
            maybe_respond_with_error(mongoose_acc:packet(Acc), Acc),
            {stop, Acc}
    end.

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
match_rules([#{action := Action} = Rule | Rules], Acc) ->
    case match_conditions(conditions(Rule), Acc, #{}) of
        true ->
            ?LOG_WARNING(#{what => matched_rule, rule => Rule, acc => Acc}),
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

match_condition(server_type, ServerType, #jid{lserver = LServer}, Bindings) ->
    match(ServerType, server_type(LServer), Bindings);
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
                       ~"action" => #option{type = atom,
                                            validate = {enum, [allow, deny]}}},
             required = [~"action"]}.

-spec recipient_jid_config_spec() -> mongoose_config_spec:config_section().
recipient_jid_config_spec() ->
    mongoose_config_utils:merge_sections(jid_config_spec(), extra_recipient_config_spec()).

jid_config_spec() ->
    Regexp = #option{type = binary, process = fun ?MODULE:process_regexp/1},
    #section{items = #{~"user" => #option{type = binary},
                       ~"server" => #option{type = binary},
                       ~"resource" => #option{type = binary},
                       ~"user_regexp" => Regexp,
                       ~"server_regexp" => Regexp,
                       ~"resource_regexp" => Regexp}}.

extra_recipient_config_spec() ->
    #section{items = #{~"server_type" => #option{
                           type = atom, validate = {enum, [component, subdomain, domain, other]}},
                       ~"host_type" => #option{type = binary, validate = non_empty}}}.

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
