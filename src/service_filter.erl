-module(service_filter).
-moduledoc "Stanza filtering according to a list of rules".
-behaviour(mongoose_service).

-include("mongoose_config_spec.hrl").

%% mongoose_service callbacks
-export([start/1, stop/0, config_spec/0]).

%% hook handlers
-export([filter_packet/3]).

-type action() :: allow | deny.
-type rule() :: #{action := action()}.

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
        deny ?= match_rules(Rules),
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

-spec match_rules([rule()]) -> action().
match_rules([#{action := Action} | _]) ->
    Action;
match_rules([]) ->
    allow.

-spec rule_config_spec() -> mongoose_config_spec:config_section().
rule_config_spec() ->
    #section{items = #{~"action" => #option{type = atom,
                                            validate = {enum, [allow, deny]}}},
             required = [~"action"]}.
