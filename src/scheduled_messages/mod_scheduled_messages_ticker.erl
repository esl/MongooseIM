%%%-------------------------------------------------------------------
%%% @doc The cursor over the queue. Every `tick_ms' it does two things
%%% and nothing else: gives rows a dead worker left in `sending' back to
%%% the queue, and claims due rows -- `FOR UPDATE SKIP LOCKED', so the
%%% other node's ticker never sees a row this one is claiming -- and hands
%%% each to the worker hashed from {user, conversation}.
%%%
%%% One tick DRAINS: it keeps claiming while batches come back full, up to
%%% `?MAX_ROUNDS'. Scheduled messages bunch at round hours and at the start of the
%%% working day, so a fixed batch per tick would spread a 09:00 spike over
%%% several ticks and make everything in it late by as much as the spike
%%% is deep.
%%%
%%% The database is the queue. Nothing lives in this process across
%%% ticks, so a restart of the node, the module or this server loses
%%% nothing; and there is exactly one ticker per node because a second
%%% one would only poll the same index twice.
%%% @end
%%%----------------------------------------------------------------------
-module(mod_scheduled_messages_ticker).
-behaviour(gen_server).

-include("mongoose.hrl").

-export([start_link/2, drain/6, purge/4]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).
-ignore_xref([start_link/2, drain/6, purge/4]).

%% A row claimed longer ago than this belongs to a worker that died mid
%% send (or a node that went away); it goes back to `pending'.
-define(STALE_CLAIM_MS, 120_000).
%% The deepest spike one tick will take on. Beyond it the next tick
%% continues -- a stop, so a storage fault that keeps returning full
%% batches cannot spin this process forever.
-define(MAX_ROUNDS, 25).
%% Sent rows are cleared once an hour, a bounded slice at a time: nothing
%% reads them once they are out, and left alone they grow the table the due
%% query scans.
-define(PURGE_EVERY_MS, 3_600_000).
-define(PURGE_BATCH, 1000).
-define(PURGE_ROUNDS, 20).

-record(state, {host_type :: mongooseim:host_type(),
                tick_ms :: pos_integer(),
                workers :: pos_integer(),
                batch_size :: pos_integer(),
                retention_ms :: pos_integer(),
                purged_at = 0 :: integer(),
                node :: binary()}).

-spec start_link(mongooseim:host_type(), gen_mod:module_opts()) -> {ok, pid()} | {error, term()}.
start_link(HostType, Opts) ->
    Name = gen_mod:get_module_proc(HostType, ?MODULE),
    gen_server:start_link({local, Name}, ?MODULE, {HostType, Opts}, []).

init({HostType, Opts}) ->
    State = #state{host_type = HostType,
                   tick_ms = maps:get(tick_ms, Opts, 5000),
                   workers = maps:get(workers, Opts, 8),
                   batch_size = maps:get(batch_size, Opts, 200),
                   retention_ms = maps:get(retention_days, Opts, 90) * 86_400_000,
                   node = atom_to_binary(node(), utf8)},
    schedule_tick(State),
    {ok, State}.

handle_call(_, _, State) ->
    {reply, ignored, State}.

handle_cast(_, State) ->
    {noreply, State}.

handle_info(tick, State) ->
    try
        tick(State)
    catch
        Class:Reason:Stack ->
            %% Logged and carried on: a storage hiccup must not stop the
            %% ticker, the next pass simply tries again.
            ?LOG_WARNING(#{what => scheduled_messages_tick_failed,
                           class => Class, reason => Reason, stacktrace => Stack})
    end,
    State1 = purge_if_due(State),
    schedule_tick(State1),
    {noreply, State1};
handle_info(_, State) ->
    {noreply, State}.

%% A failed purge is logged and tried again next hour; it must not take the
%% ticker's claiming down with it.
purge_if_due(#state{host_type = HostType, retention_ms = Retention, purged_at = At} = State) ->
    Now = erlang:system_time(millisecond),
    case Now - At >= ?PURGE_EVERY_MS of
        false ->
            State;
        true ->
            try purge(HostType, Now - Retention, ?PURGE_BATCH, ?PURGE_ROUNDS) of
                Gone ->
                    Gone > 0 andalso ?LOG_INFO(#{what => scheduled_messages_purged, rows => Gone}),
                    State#state{purged_at = Now}
            catch
                Class:Reason:Stack ->
                    ?LOG_WARNING(#{what => scheduled_messages_purge_failed,
                                   class => Class, reason => Reason, stacktrace => Stack}),
                    State#state{purged_at = Now}
            end
    end.

%% @doc Delete finished rows older than `Cutoff', a slice at a time, until a
%% slice comes back short or `Rounds' are spent. Returns how many went.
-spec purge(mongooseim:host_type(), integer(), pos_integer(), non_neg_integer()) -> non_neg_integer().
purge(_, _, _, 0) ->
    0;
purge(HostType, Cutoff, Batch, Rounds) ->
    case mod_scheduled_messages_backend:purge_finished(HostType, Cutoff, Batch) of
        N when N < Batch -> N;
        N -> N + purge(HostType, Cutoff, Batch, Rounds - 1)
    end.

schedule_tick(#state{tick_ms = TickMs}) ->
    erlang:send_after(TickMs, self(), tick).

tick(#state{host_type = HostType, workers = Workers, batch_size = Batch, node = Node}) ->
    Now = erlang:system_time(millisecond),
    ok = mod_scheduled_messages_backend:release_stale(HostType, Now - ?STALE_CLAIM_MS),
    drain(HostType, Workers, Node, Now, Batch, ?MAX_ROUNDS).

%% @doc Claim and hand out until a batch comes back short, or `Rounds' are
%% spent. Split out from the tick so the spike behaviour is testable
%% without a clock.
-spec drain(mongooseim:host_type(), pos_integer(), binary(), integer(),
            pos_integer(), non_neg_integer()) -> ok.
drain(_, _, _, _, _, 0) ->
    ok;
drain(HostType, Workers, Node, Now, Batch, Rounds) ->
    Rows = mod_scheduled_messages_backend:claim_due(HostType, Node, Now, Batch),
    %% Only when there is something to say -- a tick that claims nothing is
    %% the common case and logging it would drown the log. Without this
    %% line there was no way to tell "the ticker never saw the row" from
    %% "the ticker sent it and delivery lost it".
    case Rows of
        [] -> ok;
        _ -> ?LOG_INFO(#{what => scheduled_messages_claimed,
                         host_type => HostType, count => length(Rows),
                         row_ids => [maps:get(id, R, undefined) || R <- Rows]})
    end,
    lists:foreach(
      fun(#{user_jid := User, conversation := Conv} = Row) ->
              Index = erlang:phash2({User, Conv}, Workers) + 1,
              mod_scheduled_messages_worker:dispatch(HostType, Index, Row)
      end, Rows),
    case length(Rows) < Batch of
        true -> ok;
        false -> drain(HostType, Workers, Node, Now, Batch, Rounds - 1)
    end.
