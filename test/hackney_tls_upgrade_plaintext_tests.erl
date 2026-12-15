%%% GHSA-qg6w-vwrc-55c8: http:// and https:// requests to the same host and
%%% port share a pool bucket, and an HTTPS request upgrades a pooled TCP
%%% connection to TLS in place. Bytes left on that connection by a plaintext
%%% response stayed in its read buffer through the upgrade, and the HTTPS
%%% request parsed them as its response before reading anything from TLS.
%%% The upgrade now refuses a connection that holds bytes received before TLS.
-module(hackney_tls_upgrade_plaintext_tests).

-include_lib("eunit/include/eunit.hrl").

-define(FORGED, <<"HTTP/1.1 200 OK\r\nContent-Length: 6\r\n\r\nFORGED">>).

upgrade_test_() ->
    {setup,
     fun() -> {ok, _} = application:ensure_all_started(hackney), ok end,
     fun(_) -> ok end,
     [{timeout, 30, {"https over a fresh connection works (control)",
                     fun fresh_https_works/0}},
      {timeout, 30, {"plaintext bytes are never read as the https response",
                     fun plaintext_not_read_as_https/0}}]}.

fresh_https_works() ->
    {Port, Server} = server(),
    {Pool, Opts} = pool(),
    try
        ?assertMatch({ok, 200, _, <<"REAL">>},
                     hackney:request(get, url("https", Port), [], <<>>, Opts))
    after
        hackney_pool:stop_pool(Pool),
        Server ! stop
    end.

plaintext_not_read_as_https() ->
    {Port, Server} = server(),
    {Pool, Opts} = pool(),
    try
        ?assertMatch({ok, 200, _, <<"PLAIN">>},
                     hackney:request(get, url("http", Port), [], <<>>, Opts)),
        case hackney:request(get, url("https", Port), [], <<>>, Opts) of
            {ok, 200, _, Body} -> ?assertEqual(<<"REAL">>, Body);
            {error, _} -> ok
        end
    after
        hackney_pool:stop_pool(Pool),
        Server ! stop
    end.

%% Helpers

pool() ->
    Pool = list_to_atom("tls_upgrade_" ++ integer_to_list(erlang:unique_integer([positive]))),
    ok = hackney_pool:start_pool(Pool, [{max_connections, 1}]),
    Opts = [{pool, Pool}, with_body, {recv_timeout, 3000},
            {ssl_options, [{cacertfile, filename:join(cert_dir(), "ca.pem")}]}],
    {Pool, Opts}.

url(Scheme, Port) ->
    Scheme ++ "://localhost:" ++ integer_to_list(Port) ++ "/".

cert_dir() ->
    filename:join(filename:dirname(code:which(?MODULE)), "certs").

%% One port for both schemes, as an on-path relay presents it. A connection
%% that starts with a TLS record is served over TLS. Otherwise the server
%% answers one plaintext request, appends a forged response, then completes
%% a TLS handshake on the same socket and answers over TLS.
server() ->
    Parent = self(),
    Pid = spawn(fun() ->
        {ok, L} = gen_tcp:listen(0, [binary, {active, false}, {reuseaddr, true}]),
        {ok, Port} = inet:port(L),
        Parent ! {port, self(), Port},
        accept_loop(L)
    end),
    receive {port, Pid, Port} -> {Port, Pid} after 5000 -> error(no_server) end.

accept_loop(L) ->
    receive
        stop -> gen_tcp:close(L)
    after 0 ->
        case gen_tcp:accept(L, 50) of
            {ok, S} ->
                C = spawn(fun() -> receive go -> serve(S) end end),
                ok = gen_tcp:controlling_process(S, C),
                C ! go,
                accept_loop(L);
            {error, timeout} ->
                accept_loop(L)
        end
    end.

serve(S) ->
    case gen_tcp:recv(S, 1, 5000) of
        {ok, <<16#16>>} ->
            tls(S, <<16#16>>);
        {ok, _PlainRequestStart} ->
            {ok, _Rest} = gen_tcp:recv(S, 0, 5000),
            ok = gen_tcp:send(S, <<"HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nPLAIN",
                                   ?FORGED/binary>>),
            case gen_tcp:recv(S, 1, 5000) of
                {ok, <<16#16>>} -> tls(S, <<16#16>>);
                _ -> gen_tcp:close(S)
            end;
        _ ->
            gen_tcp:close(S)
    end.

%% Complete a TLS handshake whose first byte was already read, then answer
%% one request over TLS.
tls(S, Peeked) ->
    ok = gen_tcp:unrecv(S, Peeked),
    Opts = [{certfile, filename:join(cert_dir(), "server.pem")},
            {keyfile, filename:join(cert_dir(), "server.key")}],
    case ssl:handshake(S, Opts, 5000) of
        {ok, T} ->
            case ssl:recv(T, 0, 5000) of
                {ok, _Req} ->
                    ssl:send(T, <<"HTTP/1.1 200 OK\r\nContent-Length: 4\r\n\r\nREAL">>),
                    receive after 200 -> ok end;
                _ ->
                    ok
            end,
            ssl:close(T);
        _ ->
            gen_tcp:close(S)
    end.
