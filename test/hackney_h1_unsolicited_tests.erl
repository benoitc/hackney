%%% Bytes that answer no request on an HTTP/1.1 connection (RFC 9112 9.3).
%%%
%%% hackney does not pipeline, so once a response is complete any byte the
%%% server sends before the next request is written answers nothing. Such
%%% bytes used to be kept and read as the next request's response; now the
%%% connection is not reused.
-module(hackney_h1_unsolicited_tests).

-include_lib("eunit/include/eunit.hrl").

unsolicited_test_() ->
    {setup,
     fun() -> {ok, _} = application:ensure_all_started(hackney), ok end,
     fun(_) -> ok end,
     [{"a response sent while the connection is idle is not read by the next request",
       {timeout, 30, fun idle_response_is_not_read/0}},
      {"bytes after a complete response close the connection",
       {timeout, 30, fun bytes_after_response_close/0}},
      {"a body sent to a HEAD request closes the connection",
       {timeout, 30, fun body_after_head_closes/0}},
      {"a clean connection is still reused",
       {timeout, 30, fun clean_connection_is_reused/0}}]}.

-define(POISON, <<"HTTP/1.1 200 OK\r\nContent-Length: 6\r\n\r\nPOISON">>).

%% The server answers request 1, then, while the connection sits idle in the
%% pool, sends a complete response nobody asked for. Request 2 must get the
%% answer to request 2.
idle_response_is_not_read() ->
    Self = self(),
    Push = fun(S) -> Self ! {pushed, gen_tcp:send(S, ?POISON)} end,
    {Port, Server} = server([[resp(<<"FIRST">>), {then, Push}, resp(<<"WRONG">>)],
                             [resp(<<"GOOD">>)]]),
    {Pool, Opts} = pool(),
    try
        ?assertMatch({ok, 200, _, <<"FIRST">>}, hackney:request(get, url(Port), [], <<>>, Opts)),
        wait_free(Pool, 1),
        Server ! push,
        receive {pushed, ok} -> ok after 5000 -> error(no_push) end,
        %% The idle connection sees the bytes and closes; the pool drops it.
        wait_free(Pool, 0),
        ?assertMatch({ok, 200, _, <<"GOOD">>}, hackney:request(get, url(Port), [], <<>>, Opts))
    after
        hackney_pool:stop_pool(Pool),
        Server ! stop
    end.

%% A valid response followed, in the same write, by a forged one.
bytes_after_response_close() ->
    {Port, Server} = server([[<<(resp(<<"FIRST">>))/binary, ?POISON/binary>>, resp(<<"WRONG">>)],
                             [resp(<<"GOOD">>)]]),
    {Pool, Opts} = pool(),
    try
        ?assertMatch({ok, 200, _, <<"FIRST">>}, hackney:request(get, url(Port), [], <<>>, Opts)),
        ?assertMatch({ok, 200, _, <<"GOOD">>}, hackney:request(get, url(Port), [], <<>>, Opts))
    after
        hackney_pool:stop_pool(Pool),
        Server ! stop
    end.

%% HEAD has no body: bytes after its headers are not the next response.
body_after_head_closes() ->
    Head = <<"HTTP/1.1 200 OK\r\nContent-Length: 6\r\n\r\n">>,
    {Port, Server} = server([[<<Head/binary, "POISON">>, resp(<<"WRONG">>)],
                             [resp(<<"GOOD">>)]]),
    {Pool, Opts} = pool(),
    try
        ?assertMatch({ok, 200, _}, hackney:request(head, url(Port), [], <<>>, Opts)),
        ?assertMatch({ok, 200, _, <<"GOOD">>}, hackney:request(get, url(Port), [], <<>>, Opts))
    after
        hackney_pool:stop_pool(Pool),
        Server ! stop
    end.

%% Without stray bytes both requests use the first connection.
clean_connection_is_reused() ->
    {Port, Server} = server([[resp(<<"FIRST">>), resp(<<"SECOND">>)],
                             [resp(<<"NEW-CONNECTION">>)]]),
    {Pool, Opts} = pool(),
    try
        ?assertMatch({ok, 200, _, <<"FIRST">>}, hackney:request(get, url(Port), [], <<>>, Opts)),
        ?assertMatch({ok, 200, _, <<"SECOND">>}, hackney:request(get, url(Port), [], <<>>, Opts))
    after
        hackney_pool:stop_pool(Pool),
        Server ! stop
    end.

%% Helpers

pool() ->
    Pool = list_to_atom("unsolicited_" ++ integer_to_list(erlang:unique_integer([positive]))),
    ok = hackney_pool:start_pool(Pool, [{max_connections, 1}]),
    {Pool, [{pool, Pool}, with_body, {recv_timeout, 2000}]}.

%% Wait, a bounded number of times, until the pool holds N idle connections.
wait_free(Pool, N) ->
    wait_free(Pool, N, 100).

wait_free(_Pool, _N, 0) ->
    error(pool_not_idle);
wait_free(Pool, N, Tries) ->
    case proplists:get_value(free_count, hackney_pool:get_stats(Pool)) of
        N -> ok;
        _ -> receive after 10 -> ok end, wait_free(Pool, N, Tries - 1)
    end.

resp(Body) ->
    <<"HTTP/1.1 200 OK\r\nContent-Length: ", (integer_to_binary(byte_size(Body)))/binary,
      "\r\n\r\n", Body/binary>>.

%% The Nth accepted connection answers its requests with the Nth script, in
%% order, repeating the last entry. A `{then, Fun}' entry runs Fun on the
%% socket when the server process receives `push'.
server(Scripts) ->
    Parent = self(),
    Pid = spawn(fun() ->
        {ok, L} = gen_tcp:listen(0, [binary, {active, false}, {reuseaddr, true}]),
        {ok, Port} = inet:port(L),
        Parent ! {port, self(), Port},
        accept_loop(L, Scripts, [])
    end),
    receive {port, Pid, Port} -> {Port, Pid} after 5000 -> error(no_server) end.

accept_loop(L, Scripts, Conns) ->
    receive
        stop ->
            [exit(C, kill) || C <- Conns],
            gen_tcp:close(L);
        push ->
            [C ! push || C <- Conns],
            accept_loop(L, Scripts, Conns)
    after 0 ->
        case gen_tcp:accept(L, 50) of
            {ok, S} ->
                [Script | More] = case Scripts of
                                      [] -> [[resp(<<"EXTRA">>)]];
                                      _ -> Scripts
                                  end,
                C = spawn(fun() -> receive go -> serve(S, Script) end end),
                ok = gen_tcp:controlling_process(S, C),
                C ! go,
                accept_loop(L, More, [C | Conns]);
            {error, timeout} ->
                accept_loop(L, Scripts, Conns)
        end
    end.

serve(S, [{then, Fun} | Rest]) ->
    receive push -> Fun(S) end,
    serve(S, Rest);
serve(S, [Resp | Rest]) ->
    case gen_tcp:recv(S, 0, 5000) of
        {ok, _Req} ->
            _ = gen_tcp:send(S, Resp),
            serve(S, case Rest of [] -> [Resp]; _ -> Rest end);
        {error, _} ->
            gen_tcp:close(S)
    end.

url(Port) ->
    "http://127.0.0.1:" ++ integer_to_list(Port) ++ "/".
