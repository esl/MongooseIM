-module(mongoose_graphql_operations).

-export([verify_operations/2]).

-include_lib("graphql/src/graphql_schema.hrl").
-include_lib("graphql/src/graphql_internal.hrl").

verify_operations(Ctx = #{operation_name := OpName}, Doc = #document{definitions = Definitions}) ->
    case get_requested_op(OpName, Definitions) of
        {ok, #op{ty = Ty} = ReqOp} ->
            Method = maps:get(method, Ctx, undefined),
            verify_op_type(Method, op_type(Ty)),
            Doc#document{definitions = lists:filter(fun(#op{} = Op) -> Op =:= ReqOp;
                                                       (_) -> true
                                                    end, Definitions)};
        {error, Reason} ->
            graphql_err:abort([], execute, Reason)
    end.

get_requested_op(OpName, Definitions) ->
    case [Op || Op = #op{id = Id} <- Definitions, is_requested_op(OpName, Id)] of
        [] -> {error, operation_not_found};
        [Op] -> {ok, Op};
        [_|_] -> {error, more_than_one_operation}
    end.

verify_op_type(Method, OpType) ->
    case is_supported(Method, OpType) of
        true ->
            ok;
        false ->
            Error = {unsupported_operation, Method, OpType},
            graphql_err:abort([], verify, Error)
    end.

is_supported(Method, subscription) -> Method =:= sse;
is_supported(Method, _) -> Method =/= sse.

is_requested_op(undefined, _) -> true;
is_requested_op(OpName, {name, _, Name}) -> OpName =:= Name.

op_type(undefined) -> query;
op_type({OpType, _}) -> OpType.
