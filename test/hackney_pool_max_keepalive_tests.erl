%%% The max_keepalive_timeout setting: the ceiling on how long a pooled connection may idle.
-module(hackney_pool_max_keepalive_tests).

-include_lib("eunit/include/eunit.hrl").


max_keepalive_timeout_test_() ->
    {setup,
     fun() ->
             _ = application:ensure_all_started(hackney),
             Old = application:get_env(hackney, max_keepalive_timeout),
             Old
     end,
     fun(Old) ->
             case Old of
                 {ok, V} -> application:set_env(hackney, max_keepalive_timeout, V);
                 undefined -> application:unset_env(hackney, max_keepalive_timeout)
             end
     end,
     [{"default ceiling stays 2000 ms", fun default_ceiling/0},
      {"setting raises the ceiling for start_pool and set_timeout", fun raised_ceiling/0},
      {timeout, 30, {"idle gap longer than 2 s reuses the connection when raised",
                     fun reuse_after_gap/0}}]}.

default_ceiling() ->
    application:unset_env(hackney, max_keepalive_timeout),
    Pool = unique_pool(),
    ok = hackney_pool:start_pool(Pool, [{timeout, 60000}]),
    try
        ?assertEqual(2000, hackney_pool:timeout(Pool)),
        hackney_pool:set_timeout(Pool, 90000),
        timer:sleep(50),
        ?assertEqual(2000, hackney_pool:timeout(Pool))
    after
        hackney_pool:stop_pool(Pool)
    end.

raised_ceiling() ->
    application:set_env(hackney, max_keepalive_timeout, 60000),
    Pool = unique_pool(),
    ok = hackney_pool:start_pool(Pool, [{timeout, 30000}]),
    try
        ?assertEqual(30000, hackney_pool:timeout(Pool)),
        hackney_pool:set_timeout(Pool, 90000),
        timer:sleep(50),
        ?assertEqual(60000, hackney_pool:timeout(Pool))
    after
        hackney_pool:stop_pool(Pool),
        application:unset_env(hackney, max_keepalive_timeout)
    end.

reuse_after_gap() ->
    Gap = 2500,
    Raised = connections_for_gap(Gap, [{timeout, 60000}], 60000),
    Default = connections_for_gap(Gap, [{timeout, 60000}], undefined),
    ?assertEqual(1, Raised),
    ?assertEqual(2, Default).

connections_for_gap(Gap, PoolOpts, Ceiling) ->
    case Ceiling of
        undefined -> application:unset_env(hackney, max_keepalive_timeout);
        N -> application:set_env(hackney, max_keepalive_timeout, N)
    end,
    {Server, Port, Counter} = start_server(),
    Pool = unique_pool(),
    ok = hackney_pool:start_pool(Pool, PoolOpts),
    Url = iolist_to_binary([<<"http://localhost:">>, integer_to_list(Port), <<"/200">>]),
    try
        {ok, 200, _, _} = hackney:request(get, Url, [], <<>>, [{pool, Pool}, {recv_timeout, 3000}]),
        timer:sleep(Gap),
        {ok, 200, _, _} = hackney:request(get, Url, [], <<>>, [{pool, Pool}, {recv_timeout, 3000}]),
        counter_get(Counter)
    after
        _ = (try hackney_pool:stop_pool(Pool) catch _:_ -> ok end),
        application:unset_env(hackney, max_keepalive_timeout),
        stop_server(Server)
    end.

unique_pool() ->
    list_to_atom("keepalive_cap_" ++ integer_to_list(erlang:unique_integer([positive]))).

%%====================================================================
%% Minimal keep-alive HTTP/1.1 server that counts accepted connections.
%%====================================================================

start_server() ->
    {ok, LSock} = gen_tcp:listen(0, [binary, {active, false}, {reuseaddr, true}]),
    {ok, Port} = inet:port(LSock),
    Counter = counters:new(1, []),
    Pid = spawn(fun() -> accept_loop(LSock, Counter) end),
    {Pid, Port, Counter}.

stop_server(Pid) -> exit(Pid, shutdown), ok.

counter_get(Counter) -> counters:get(Counter, 1).

accept_loop(LSock, Counter) ->
    case gen_tcp:accept(LSock, 2000) of
        {ok, Sock} ->
            counters:add(Counter, 1, 1),
            Pid = spawn(fun() -> serve(Sock) end),
            ok = gen_tcp:controlling_process(Sock, Pid),
            accept_loop(LSock, Counter);
        {error, timeout} ->
            accept_loop(LSock, Counter);
        {error, _} ->
            ok
    end.

serve(Sock) ->
    case read_request(Sock, <<>>) of
        {ok, Path} ->
            case gen_tcp:send(Sock, response(Path)) of
                ok when Path =:= <<"/204body">> ->
                    %% Misbehaving server: it declared a body on a 204 and the client
                    %% is expected to drop the connection.
                    serve(Sock);
                ok -> serve(Sock);
                {error, _} -> ok
            end;
        closed ->
            ok
    end.

read_request(Sock, Acc) ->
    case binary:match(Acc, <<"\r\n\r\n">>) of
        nomatch ->
            case gen_tcp:recv(Sock, 0, 30000) of
                {ok, Data} -> read_request(Sock, <<Acc/binary, Data/binary>>);
                {error, _} -> closed
            end;
        _ ->
            case binary:split(Acc, <<" ">>, [global]) of
                [_Method, P | _] -> {ok, P};
                _ -> {ok, <<"/">>}
            end
    end.

response(<<"/204">>) -> <<"HTTP/1.1 204 No Content\r\n\r\n">>;
response(<<"/304">>) -> <<"HTTP/1.1 304 Not Modified\r\n\r\n">>;
response(<<"/204cl0">>) -> <<"HTTP/1.1 204 No Content\r\nContent-Length: 0\r\n\r\n">>;
response(<<"/204body">>) -> <<"HTTP/1.1 204 No Content\r\nContent-Length: 5\r\n\r\nhello">>;
response(<<"/200">>) -> <<"HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok">>.
