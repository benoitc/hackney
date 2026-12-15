%%% Regression for the HTTP/1.1 reused-connection hang (active-once stranding).
%%%
%%% Idle pooled sockets are put in {active, once} for #544 close detection. That
%%% delivers the next inbound bytes (the start of the response on a reused
%%% connection) as a {tcp/ssl,Socket,Data} mailbox message and reverts the
%%% socket to passive; a passive recv then blocked on the empty socket buffer
%%% while the bytes sat stranded. The fix consumes those bytes (feeds them to the
%%% parser) instead of discarding the connection.
-module(hackney_h1_reuse_tests).

-include_lib("eunit/include/eunit.hrl").

-define(BODY, <<"{\"ok\":true,\"n\":12345}">>).

h1_reuse_test_() ->
    {setup,
     fun() -> _ = application:ensure_all_started(hackney), ok end,
     fun(_) -> ok end,
     [{"50 reused requests complete promptly with intact bodies",
       {timeout, 60, fun reuse_no_hang/0}},
      {"bytes received while idle close the connection",
       {timeout, 30, fun idle_bytes_close_the_connection/0}}]}.

%% Test A: many sequential reused requests must never block to recv_timeout and
%% must return byte-intact bodies (pool and {pool, false}).
reuse_no_hang() ->
    {Server, Port} = start_server(),
    Pool = h1_reuse_pool,
    _ = (try hackney_pool:stop_pool(Pool) catch _:_ -> ok end),
    ok = hackney_pool:start_pool(Pool, [{pool_size, 1}]),
    Url = iolist_to_binary([<<"https://localhost:">>, integer_to_list(Port), <<"/">>]),
    try
        [ run_one(Url, [{pool, Pool}]) || _ <- lists:seq(1, 50) ],
        [ run_one(Url, [{pool, false}]) || _ <- lists:seq(1, 50) ],
        ok
    after
        _ = (try hackney_pool:stop_pool(Pool) catch _:_ -> ok end),
        stop_server(Server)
    end.

run_one(Url, PoolOpt) ->
    Opts = PoolOpt ++ [{recv_timeout, 3000},
                       {ssl_options, [{insecure, true}, {verify, verify_none}]}],
    T0 = erlang:monotonic_time(millisecond),
    R = hackney:request(get, Url, [], <<>>, Opts),
    Ms = erlang:monotonic_time(millisecond) - T0,
    ?assert(Ms < 3000),
    ?assertMatch({ok, 200, _, ?BODY}, R).

%% Test B (deterministic): a response delivered while the conn is idle, with
%% no request outstanding, answers nothing (RFC 9112 9.3). The conn is closed
%% and the next request does not read those bytes as its response.
idle_bytes_close_the_connection() ->
    {Server, Port} = start_server(),
    {ok, ConnPid} = hackney_conn_sup:start_conn(
        #{host => "localhost", port => Port, transport => hackney_ssl,
          ssl_options => [{insecure, true}, {verify, verify_none}],
          recv_timeout => 3000, idle_timeout => infinity}),
    ok = hackney_conn:connect(ConnPid),
    try
        %% Request 1 over the raw conn; leaves it idle in connected/{active,once}.
        {ok, 200, _H1} = hackney_conn:request(ConnPid, <<"GET">>, <<"/">>, [], <<>>),
        {ok, ?BODY} = hackney_conn:body(ConnPid),
        {connected, ConnData} = sys:get_state(ConnPid),
        Socket = element(8, ConnData),  %% #conn_data.socket
        Unsolicited = <<"HTTP/1.1 200 OK\r\ncontent-type: text/plain\r\n"
                        "content-length: 8\r\n\r\nSTRANDED">>,
        ConnPid ! {ssl, Socket, Unsolicited},
        %% sys:get_state/1 is answered after the message above is handled.
        ?assertNotMatch({connected, _}, catch sys:get_state(ConnPid)),
        R = (catch hackney_conn:request(ConnPid, <<"GET">>, <<"/silent">>, [], <<>>)),
        ?assertNotMatch({ok, 200, _}, R)
    after
        _ = (try hackney_conn:close(ConnPid) catch _:_ -> ok end),
        stop_server(Server)
    end.

%%====================================================================
%% Minimal keep-alive HTTP/1.1 TLS server. /silent consumes the request
%% without responding.
%%====================================================================

start_server() ->
    Certs = cert_dir(),
    {ok, LSock} = ssl:listen(0,
        [{certfile, filename:join(Certs, "server.pem")},
         {keyfile, filename:join(Certs, "server.key")},
         {versions, ['tlsv1.2', 'tlsv1.3']},
         {active, false}, {mode, binary}, {reuseaddr, true}]),
    {ok, {_, Port}} = ssl:sockname(LSock),
    Pid = spawn(fun() -> accept_loop(LSock) end),
    {Pid, Port}.

stop_server(Pid) -> exit(Pid, shutdown), ok.

accept_loop(LSock) ->
    case ssl:transport_accept(LSock, 2000) of
        {ok, TSock} ->
            spawn(fun() ->
                case ssl:handshake(TSock, 5000) of
                    {ok, Sock} -> serve(Sock);
                    _ -> ok
                end
            end),
            accept_loop(LSock);
        {error, timeout} -> accept_loop(LSock);
        {error, _} -> ok
    end.

serve(Sock) ->
    case read_request(Sock, <<>>) of
        {ok, Path} ->
            case Path of
                <<"/silent">> -> ok;
                _ -> ok = ssl:send(Sock, response())
            end,
            serve(Sock);
        closed -> ok
    end.

read_request(Sock, Acc) ->
    case binary:match(Acc, <<"\r\n\r\n">>) of
        nomatch ->
            case ssl:recv(Sock, 0, 30000) of
                {ok, Data} -> read_request(Sock, <<Acc/binary, Data/binary>>);
                {error, _} -> closed
            end;
        _ ->
            Path = case binary:split(Acc, <<" ">>, [global]) of
                [_Method, P | _] -> P;
                _ -> <<"/">>
            end,
            {ok, Path}
    end.

response() ->
    [<<"HTTP/1.1 200 OK\r\ncontent-type: application/json\r\ncontent-length: ">>,
     integer_to_list(byte_size(?BODY)), <<"\r\n\r\n">>, ?BODY].

cert_dir() ->
    BeamDir = filename:dirname(code:which(?MODULE)),
    Root = filename:join([BeamDir, "..", "..", "..", "..", ".."]),
    filename:join([filename:absname(Root), "test", "certs"]).
