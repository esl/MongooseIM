-module(mod_filter).
-moduledoc "Stanza filtering according to a list of rules".
-behaviour(gen_mod).

-include("mongoose_config_spec.hrl").

%% gen_mod callbacks
-export([start/2, stop/1, config_spec/0, supported_features/0]).

%% gen_mod callbacks

-spec start(mongooseim:host_type(), gen_mod:module_opts()) -> ok.
start(_HostType, _Opts) ->
    ok.

-spec stop(mongooseim:host_type()) -> ok.
stop(_HostType) ->
    ok.

-spec config_spec() -> mongoose_config_spec:config_section().
config_spec() ->
    #section{items = #{~"rules" => #list{items = rule_config_spec()}},
             defaults = #{~"rules" => []}}.

-spec supported_features() -> [atom()].
supported_features() ->
    [dynamic_domains].

%% Internal functions

-spec rule_config_spec() -> mongoose_config_spec:config_section().
rule_config_spec() ->
    #section{items = #{~"action" => #option{type = atom,
                                           validate = {enum, [allow, deny]}}},
             required = [~"action"]}.
