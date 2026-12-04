%%%-------------------------------------------------------------------
%%% @doc Backend dispatcher for {@link mod_scheduled_messages}.
%%%
%%% The storage is the queue. Calls a client can reach -- insert, get,
%%% list, count, reschedule, delete -- are scoped to the user who owns the
%%% row. The queue calls -- claim, take, release, mark, retry, purge -- act
%%% on ids the ticker claimed itself, so they take no user.
%%% @end
%%%----------------------------------------------------------------------
-module(mod_scheduled_messages_backend).

-export([init/2,
         insert/2, get/3, list/3, count_pending/2, reschedule/4, delete/3, delete_all/2,
         claim_due/4, take/4, release_stale/2, mark_sent/3, mark_failed/3,
         retry_later/4, purge_finished/3]).

-define(MAIN_MODULE, mod_scheduled_messages).

-type row() :: #{id := binary(),
                 user_jid := binary(),
                 conversation := binary(),
                 send_at := integer(),
                 stanza := binary(),
                 status := binary(),
                 attempts := non_neg_integer(),
                 error => binary() | undefined,
                 %% set on a row claim_due/4 hands out; take/4 checks them
                 claimed_by => binary(),
                 claimed_at => integer()}.
-export_type([row/0]).

-callback init(mongooseim:host_type(), gen_mod:module_opts()) -> ok.
-callback insert(mongooseim:host_type(), map()) -> ok.
-callback get(mongooseim:host_type(), binary(), binary()) -> {ok, row()} | not_found.
%% The user's unfinished rows (pending, sending, failed), soonest first: all
%% of them, or those of one conversation.
-callback list(mongooseim:host_type(), binary(), binary() | all) -> [row()].
-callback count_pending(mongooseim:host_type(), binary()) -> non_neg_integer().
%% `not_found' means the row was not there to change -- already claimed,
%% sent or cancelled. Callers must not report success for it.
-callback reschedule(mongooseim:host_type(), binary(), binary(), integer()) -> ok | not_found.
%% Only a pending or failed row can be deleted: one being sent is on its way.
-callback delete(mongooseim:host_type(), binary(), binary()) -> ok | not_found.
%% The account is going. Deleting nothing is normal.
-callback delete_all(mongooseim:host_type(), binary()) -> ok.
-callback claim_due(mongooseim:host_type(), binary(), integer(), pos_integer()) -> [row()].
-callback take(mongooseim:host_type(), binary(), binary(), integer()) -> ok | not_found.
-callback release_stale(mongooseim:host_type(), integer()) -> ok.
-callback mark_sent(mongooseim:host_type(), binary(), binary()) -> ok.
-callback mark_failed(mongooseim:host_type(), binary(), binary()) -> ok.
-callback retry_later(mongooseim:host_type(), binary(), integer(), binary()) -> ok.
%% Delete sent rows last touched before the cutoff, at most `Limit';
%% answers how many went.
-callback purge_finished(mongooseim:host_type(), integer(), pos_integer()) -> non_neg_integer().

-spec init(mongooseim:host_type(), gen_mod:module_opts()) -> ok.
init(HostType, Opts) ->
    TrackedFuns = [insert, get, list, count_pending, reschedule, delete, delete_all,
                   claim_due, take, release_stale, mark_sent, mark_failed,
                   retry_later, purge_finished],
    mongoose_backend:init(HostType, ?MAIN_MODULE, TrackedFuns, Opts),
    mongoose_backend:call(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, Opts]).

-spec insert(mongooseim:host_type(), map()) -> ok.
insert(HostType, Row) ->
    mongoose_backend:call_tracked(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, Row]).

-spec get(mongooseim:host_type(), binary(), binary()) -> {ok, row()} | not_found.
get(HostType, User, Id) ->
    mongoose_backend:call_tracked(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, User, Id]).

-spec list(mongooseim:host_type(), binary(), binary() | all) -> [row()].
list(HostType, User, Scope) ->
    mongoose_backend:call_tracked(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, User, Scope]).

-spec count_pending(mongooseim:host_type(), binary()) -> non_neg_integer().
count_pending(HostType, User) ->
    mongoose_backend:call_tracked(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, User]).

-spec reschedule(mongooseim:host_type(), binary(), binary(), integer()) -> ok | not_found.
reschedule(HostType, User, Id, At) ->
    mongoose_backend:call_tracked(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, User, Id, At]).

-spec delete(mongooseim:host_type(), binary(), binary()) -> ok | not_found.
delete(HostType, User, Id) ->
    mongoose_backend:call_tracked(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, User, Id]).

-spec delete_all(mongooseim:host_type(), binary()) -> ok.
delete_all(HostType, User) ->
    mongoose_backend:call_tracked(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, User]).

%% Atomically move up to `Limit' due rows to `sending' on behalf of `Node'
%% and return them. Rows another node is claiming at the same moment are
%% skipped, not waited for.
-spec claim_due(mongooseim:host_type(), binary(), integer(), pos_integer()) -> [row()].
claim_due(HostType, Node, Now, Limit) ->
    mongoose_backend:call_tracked(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, Node, Now, Limit]).

%% `ok' when the row is still the claim `Node' made at `ClaimedAt', refreshing
%% it; `not_found' when it was released (and maybe claimed again) meanwhile.
-spec take(mongooseim:host_type(), binary(), binary(), integer()) -> ok | not_found.
take(HostType, Id, Node, ClaimedAt) ->
    mongoose_backend:call_tracked(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, Id, Node, ClaimedAt]).

%% Rows claimed before `Cutoff' and never finished go back to `pending'.
-spec release_stale(mongooseim:host_type(), integer()) -> ok.
release_stale(HostType, Cutoff) ->
    mongoose_backend:call_tracked(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, Cutoff]).

-spec mark_sent(mongooseim:host_type(), binary(), binary()) -> ok.
mark_sent(HostType, Id, MessageId) ->
    mongoose_backend:call_tracked(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, Id, MessageId]).

-spec mark_failed(mongooseim:host_type(), binary(), binary()) -> ok.
mark_failed(HostType, Id, Reason) ->
    mongoose_backend:call_tracked(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, Id, Reason]).

-spec retry_later(mongooseim:host_type(), binary(), integer(), binary()) -> ok.
retry_later(HostType, Id, NextAt, Reason) ->
    mongoose_backend:call_tracked(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, Id, NextAt, Reason]).

-spec purge_finished(mongooseim:host_type(), integer(), pos_integer()) -> non_neg_integer().
purge_finished(HostType, Cutoff, Limit) ->
    mongoose_backend:call_tracked(HostType, ?MAIN_MODULE, ?FUNCTION_NAME, [HostType, Cutoff, Limit]).
