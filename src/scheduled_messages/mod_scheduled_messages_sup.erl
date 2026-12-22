%%%-------------------------------------------------------------------
%%% @doc Supervision tree of {@link mod_scheduled_messages}, one per host
%%% type: the ticker that claims due rows and the pool of workers that
%%% send them. one_for_one -- a worker crashing on one bad row must not
%%% take the ticker down, and the ticker restarting must not drop the
%%% rows a worker is mid-way through.
%%% @end
%%%----------------------------------------------------------------------
-module(mod_scheduled_messages_sup).
-behaviour(supervisor).

-export([start_link/2, init/1]).
-ignore_xref([start_link/2]).

-spec start_link(mongooseim:host_type(), gen_mod:module_opts()) -> {ok, pid()} | {error, term()}.
start_link(HostType, Opts) ->
    Name = gen_mod:get_module_proc(HostType, ?MODULE),
    supervisor:start_link({local, Name}, ?MODULE, {HostType, Opts}).

init({HostType, Opts}) ->
    Workers = maps:get(workers, Opts, 8),
    WorkerSpecs =
        [#{id => mod_scheduled_messages_worker:name(HostType, I),
           start => {mod_scheduled_messages_worker, start_link, [HostType, I]},
           restart => permanent, shutdown => 5000, type => worker,
           modules => [mod_scheduled_messages_worker]}
         || I <- lists:seq(1, Workers)],
    TickerSpec =
        #{id => mod_scheduled_messages_ticker,
          start => {mod_scheduled_messages_ticker, start_link, [HostType, Opts]},
          restart => permanent, shutdown => 5000, type => worker,
          modules => [mod_scheduled_messages_ticker]},
    %% Workers first, so the ticker never hands a row to a name that is
    %% not registered yet.
    {ok, {#{strategy => one_for_one, intensity => 10, period => 60},
          WorkerSpecs ++ [TickerSpec]}}.
