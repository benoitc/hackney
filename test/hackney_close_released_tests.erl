%%% -*- erlang -*-
%%%
%%% This file is part of hackney released under the Apache 2 license.
%%% See the NOTICE for more information.
%%%
%%% hackney:close/1 from a process whose use of a pooled HTTP/1.1 conn is
%%% over. The conn may already serve another caller, whose request must not
%%% fail. A close from any other process still cancels the request.
-module(hackney_close_released_tests).

-include_lib("eunit/include/eunit.hrl").

-define(POOL, hackney_close_released_pool).
-define(WAIT, 5000).

close_released_test_() ->
    [{Title, {timeout, 30, fun() -> run(Fun) end}}
      || {Title, Fun} <- [
        {"late close after async", fun(P) -> late_close(P, fun async/1) end},
        {"late close after {async, once}", fun(P) -> late_close(P, fun once/1) end},
        {"late close after a streamed upload", fun(P) -> late_close(P, fun upload/1) end},
        {"second close of a held conn", fun(P) -> late_close(P, fun held/1) end},
        {"late close keeps the idle conn", fun idle/1},
        {"late close does not extend recv_timeout", fun recv_timeout/1},
        {"another process can still cancel", fun cancel_from_other/1},
        {"a past user can close its new request", fun close_again/1}]].

%% Each case runs in its own process, which the server reports to, so no
%% message is left behind for the tests that follow.
run(Fun) ->
    {Pid, MRef} = spawn_monitor(fun() ->
        Port = setup(),
        try Fun(Port) after cleanup(Port) end
    end),
    receive {'DOWN', MRef, process, Pid, Reason} -> ?assertEqual(normal, Reason) end.

setup() ->
    {ok, _} = application:ensure_all_started(hackney),
    ok = hackney_pool:start_pool(?POOL, [{pool_size, 5}]),
    {ok, L} = gen_tcp:listen(0, [binary, {active, false}, {reuseaddr, true}]),
    {ok, Port} = inet:port(L),
    Test = self(),
    Pid = spawn(fun() -> accept(L, Test) end),
    ok = gen_tcp:controlling_process(L, Pid),
    Port.

cleanup(_Port) ->
    hackney_pool:stop_pool(?POOL).

%% The conn is reused by a request the server holds; the late close comes
%% while that request waits for its response.
late_close(Port, Use) ->
    Conn = Use(Port),
    wait_free(),
    {Other, Handler} = slow_request(Port, []),
    {Time, ok} = timer:tc(fun() -> hackney:close(Conn) end),
    ?assert(Time < 1000000),
    ?assert(is_process_alive(Conn)),
    Handler ! answer,
    receive {Other, R} -> ?assertMatch({ok, 200, _, <<"slow">>}, R)
    after ?WAIT -> error(no_result)
    end,
    %% It was the same conn: nothing else was dialed.
    ?assertEqual(1, dials()).

idle(Port) ->
    Conn = async(Port),
    wait_free(),
    ok = hackney:close(Conn),
    ?assertEqual(Conn, async(Port)).

recv_timeout(Port) ->
    Conn = async(Port),
    wait_free(),
    T0 = erlang:monotonic_time(millisecond),
    {Other, _Handler} = slow_request(Port, [{recv_timeout, 600}]),
    timer:sleep(300),
    ok = hackney:close(Conn),
    receive {Other, R} -> ?assertEqual({error, timeout}, R)
    after ?WAIT -> error(no_result)
    end,
    ?assert(erlang:monotonic_time(millisecond) - T0 < 850).

cancel_from_other(Port) ->
    {ok, Conn} = hackney:get(url(Port, "/slow"), [], <<>>, [async, {pool, ?POOL}]),
    _ = receive {slow, H} -> H after ?WAIT -> error(no_request) end,
    MRef = monitor(process, Conn),
    spawn(fun() -> hackney:close(Conn) end),
    receive {'DOWN', MRef, process, Conn, normal} -> ok
    after ?WAIT -> error(conn_still_up)
    end.

close_again(Port) ->
    Conn = async(Port),
    wait_free(),
    {ok, Conn} = hackney:get(url(Port, "/slow"), [], <<>>, [async, {pool, ?POOL}]),
    _ = receive {slow, H} -> H after ?WAIT -> error(no_request) end,
    MRef = monitor(process, Conn),
    ok = hackney:close(Conn),
    receive {'DOWN', MRef, process, Conn, normal} -> ok
    after ?WAIT -> error(conn_still_up)
    end.

%%====================================================================
%% Uses of a conn that hand its pid to the caller
%%====================================================================

async(Port) ->
    {ok, Conn} = hackney:get(url(Port, "/"), [], <<>>, [async, {pool, ?POOL}]),
    await_done(Conn, fun() -> ok end).

once(Port) ->
    {ok, Conn} = hackney:get(url(Port, "/"), [], <<>>, [{async, once}, {pool, ?POOL}]),
    await_done(Conn, fun() -> hackney:stream_next(Conn) end).

upload(Port) ->
    {ok, Conn} = hackney:request(post, url(Port, "/"), [], stream, [{pool, ?POOL}]),
    ok = hackney:send_body(Conn, <<"chunk">>),
    ok = hackney:finish_send_body(Conn),
    {ok, 200, _, Conn} = hackney:start_response(Conn),
    {ok, <<"ok">>} = hackney:body(Conn),
    Conn.

held(Port) ->
    {ok, Conn} = hackney:connect(url(Port, "/"), [{pool, ?POOL}]),
    {ok, 200, _, Conn} = hackney:send_request(Conn, {get, <<"/">>, [], <<>>}),
    {ok, <<"ok">>} = hackney:body(Conn),
    ok = hackney:close(Conn),
    Conn.

%%====================================================================
%% Helpers
%%====================================================================

slow_request(Port, Opts) ->
    Test = self(),
    Pid = spawn(fun() ->
        Test ! {self(), hackney:get(url(Port, "/slow"), [], <<>>, [{pool, ?POOL} | Opts])}
    end),
    receive {slow, Handler} -> {Pid, Handler}
    after ?WAIT -> error(no_request)
    end.

await_done(Conn, Next) ->
    Next(),
    receive
        {hackney_response, Conn, done} -> Conn;
        {hackney_response, Conn, {error, _} = E} -> error(E);
        {hackney_response, Conn, _} -> await_done(Conn, Next)
    after ?WAIT -> error(no_response)
    end.

wait_free() -> wait_free(100).
wait_free(0) -> error(conn_not_released);
wait_free(N) ->
    case proplists:get_value(free_count, hackney_pool:get_stats(?POOL)) of
        1 -> ok;
        _ -> timer:sleep(10), wait_free(N - 1)
    end.

dials() ->
    receive dial -> 1 + dials() after 0 -> 0 end.

url(Port, Path) ->
    iolist_to_binary(["http://127.0.0.1:", integer_to_list(Port), Path]).

accept(L, Test) ->
    {ok, S} = gen_tcp:accept(L),
    Test ! dial,
    Pid = spawn(fun() -> receive go -> serve(S, <<>>, Test) end end),
    ok = gen_tcp:controlling_process(S, Pid),
    Pid ! go,
    accept(L, Test).

serve(S, Buf, Test) ->
    case complete(Buf) of
        true ->
            Body = case binary:match(Buf, <<" /slow ">>) of
                nomatch -> <<"ok">>;
                _ -> Test ! {slow, self()}, receive answer -> <<"slow">> end
            end,
            _ = gen_tcp:send(S, ["HTTP/1.1 200 OK\r\nContent-Length: ",
                                 integer_to_list(byte_size(Body)), "\r\n\r\n", Body]),
            serve(S, <<>>, Test);
        false ->
            case gen_tcp:recv(S, 0) of
                {ok, D} -> serve(S, <<Buf/binary, D/binary>>, Test);
                {error, _} -> ok
            end
    end.

complete(<<"POST", _/binary>> = B) -> binary:match(B, <<"\r\n0\r\n\r\n">>) =/= nomatch;
complete(B) -> binary:match(B, <<"\r\n\r\n">>) =/= nomatch.
