%%% HTTP/1.1 response framing (RFC 9112 sections 4, 6.1, 6.3 and 7.1).
%%%
%%% A malformed status code or Content-Length used to raise inside the
%%% connection process and exit the caller. An invalid Content-Length, junk
%%% after a chunk size, or Transfer-Encoding on HTTP/1.0 or next to a
%%% Content-Length could leave bytes on a pooled connection that the next
%%% request then read as its response.
-module(hackney_response_framing_tests).

-include_lib("eunit/include/eunit.hrl").

%% Parser

status_code_must_be_three_digits_test_() ->
    [?_assertEqual({error, bad_request}, first_line(<<"HTTP/1.1 OK\r\n">>)),
     ?_assertEqual({error, bad_request}, first_line(<<"HTTP/1.1 abc ok\r\n">>)),
     ?_assertEqual({error, bad_request}, first_line(<<"HTTP/1.1  ok\r\n">>)),
     ?_assertEqual({error, bad_request}, first_line(<<"HTTP/1.1 20 ok\r\n">>)),
     ?_assertEqual({error, bad_request}, first_line(<<"HTTP/1.1 2000 ok\r\n">>)),
     ?_assertEqual({error, bad_request}, first_line(<<"HTTP/1.1 -20 ok\r\n">>)),
     ?_assertMatch({response, {1, 1}, 200, <<"OK">>, _},
                   first_line(<<"HTTP/1.1 200 OK\r\n">>)),
     ?_assertMatch({response, {1, 1}, 204, <<>>, _},
                   first_line(<<"HTTP/1.1 204\r\n">>)),
     ?_assertMatch({response, {1, 1}, 401, _, _},
                   first_line(<<"HTTP/1.1 401.1 Access Denied\r\n">>))].

invalid_content_length_is_an_error_test_() ->
    [?_assertEqual({error, invalid_content_length}, body(cl(<<"-1">>), <<"foo">>)),
     ?_assertEqual({error, invalid_content_length}, body(cl(<<"+0">>), <<"foo">>)),
     ?_assertEqual({error, invalid_content_length}, body(cl(<<"+3">>), <<"foo">>)),
     ?_assertEqual({error, invalid_content_length}, body(cl(<<"abc">>), <<"foo">>)),
     ?_assertEqual({error, invalid_content_length}, body(cl(<<"3, 4">>), <<"foo">>)),
     ?_assertEqual({error, invalid_content_length}, body(cl(<<"">>), <<"foo">>)),
     ?_assertEqual({error, invalid_content_length},
                   body(cl(binary:copy(<<"9">>, 500000)), <<"foo">>)),
     ?_assertEqual({error, invalid_content_length},
                   body(<<"Content-Length: 3\r\nContent-Length: 4\r\n">>, <<"foo">>))].

repeated_content_length_with_one_value_test_() ->
    [?_assertEqual({ok, <<"foo">>, <<>>}, body(cl(<<"3, 3">>), <<"foo">>)),
     ?_assertEqual({ok, <<"foo">>, <<>>},
                   body(<<"Content-Length: 3\r\nContent-Length: 3\r\n">>, <<"foo">>)),
     ?_assertEqual({ok, <<"foo">>, <<"next">>}, body(cl(<<" 3 ">>), <<"foonext">>))].

chunk_size_line_test_() ->
    Chunked = <<"Transfer-Encoding: chunked\r\n">>,
    [?_assertEqual({error, invalid_chunk_size},
                   body(Chunked, <<"5 9\r\nhello\r\n0\r\n\r\n">>)),
     ?_assertEqual({error, invalid_chunk_size},
                   body(Chunked, <<"5\r\nhello\r\n0 9\r\n\r\n">>)),
     ?_assertEqual({error, invalid_chunk_size},
                   body(Chunked, <<"5 anything\r\nhello\r\n0\r\n\r\n">>)),
     ?_assertEqual({error, invalid_chunk_size},
                   body(Chunked, <<";ext\r\nhello\r\n0\r\n\r\n">>)),
     ?_assertEqual({ok, <<"hello">>, <<>>},
                   body(Chunked, <<"5;name=value\r\nhello\r\n0\r\n\r\n">>)),
     ?_assertEqual({ok, <<"hello">>, <<>>},
                   body(Chunked, <<"5 ;name\r\nhello\r\n0 \t;x\r\n\r\n">>)),
     ?_assertEqual({ok, <<"hello">>, <<>>},
                   body(Chunked, <<"5 \r\nhello\r\n0\r\n\r\n">>))].

http10_transfer_encoding_is_read_to_close_test() ->
    Resp = <<"HTTP/1.0 200 OK\r\nTransfer-Encoding: chunked\r\n"
             "Content-Length: 5\r\n\r\n5\r\nhello\r\n0\r\n\r\n">>,
    P = headers_done(Resp),
    %% The chunk framing is not applied and Content-Length is ignored: the
    %% bytes are body until the server closes.
    {ok, Data, _} = hackney_http:execute(P),
    ?assertEqual(<<"5\r\nhello\r\n0\r\n\r\n">>, Data).

faulty_framing_closes_the_connection_test_() ->
    H = fun(L) -> hackney_headers:from_list(L) end,
    TE = {<<"Transfer-Encoding">>, <<"chunked">>},
    CL = {<<"Content-Length">>, <<"5">>},
    KA = {<<"Connection">>, <<"keep-alive">>},
    [?_assert(hackney_keepalive:should_close({1, 1}, H([TE, CL]), false)),
     ?_assert(hackney_keepalive:should_close({1, 0}, H([TE, KA]), false)),
     ?_assertNot(hackney_keepalive:should_close({1, 1}, H([TE]), false)),
     ?_assertNot(hackney_keepalive:should_close({1, 1}, H([CL]), false)),
     ?_assertNot(hackney_keepalive:should_close({1, 0}, H([CL, KA]), false))].

%% Over a connection

framing_test_() ->
    {setup,
     fun() -> {ok, _} = application:ensure_all_started(hackney), ok end,
     fun(_) -> ok end,
     [{"non-numeric status code is an error, not an exit",
       fun non_numeric_status_is_an_error/0},
      {"negative Content-Length is an error, not an exit",
       fun negative_content_length_is_an_error/0},
      {"+0 Content-Length does not leave bytes for the next request",
       ?_test(next_request_gets_its_own_response(
                <<"HTTP/1.1 200 OK\r\nContent-Length: +0\r\n\r\n">>, error))},
      {"non-numeric Content-Length does not leave bytes for the next request",
       ?_test(next_request_gets_its_own_response(
                <<"HTTP/1.1 200 OK\r\nContent-Length: xyz\r\n\r\n">>, error))},
      {"junk after the last chunk size does not leave bytes for the next request",
       ?_test(next_request_gets_its_own_response(
                <<"HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n"
                  "5\r\nhello\r\n0 9\r\n\r\n">>, error))},
      {"Transfer-Encoding next to Content-Length closes the connection",
       ?_test(next_request_gets_its_own_response(
                <<"HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n"
                  "Content-Length: 5\r\n\r\n5\r\nhello\r\n0\r\n\r\n">>,
                {ok, <<"hello">>}))}]}.

non_numeric_status_is_an_error() ->
    {Port, Server} = server([[<<"HTTP/1.1 OK\r\n\r\n">>]]),
    R = (catch hackney:request(get, url(Port), [], <<>>, [{pool, false}, with_body])),
    Server ! stop,
    ?assertEqual({error, bad_request}, R).

negative_content_length_is_an_error() ->
    {Port, Server} = server([[<<"HTTP/1.1 200 OK\r\nContent-Length: -4\r\n\r\nbody">>]]),
    R = (catch hackney:request(get, url(Port), [], <<>>, [{pool, false}, with_body])),
    Server ! stop,
    ?assertEqual({error, invalid_content_length}, R).

%% The first connection answers the first request with `First' followed by a
%% complete forged response, and any later request on it with "WRONG". A
%% second connection answers "GOOD". The second request through a
%% one-connection pool must get "GOOD": neither the forged bytes nor the
%% first connection may answer it.
next_request_gets_its_own_response(First, FirstExpect) ->
    Forged = <<"HTTP/1.1 200 OK\r\nContent-Length: 6\r\n\r\nPOISON">>,
    {Port, Server} = server([[<<First/binary, Forged/binary>>, resp(<<"WRONG">>)],
                             [resp(<<"GOOD">>)]]),
    Pool = list_to_atom("framing_" ++ integer_to_list(erlang:unique_integer([positive]))),
    ok = hackney_pool:start_pool(Pool, [{max_connections, 1}]),
    Opts = [{pool, Pool}, with_body, {recv_timeout, 2000}],
    try
        R1 = hackney:request(get, url(Port), [], <<>>, Opts),
        case FirstExpect of
            error -> ?assertMatch({error, _}, R1);
            {ok, Body1} -> ?assertMatch({ok, 200, _, Body1}, R1)
        end,
        ?assertMatch({ok, 200, _, <<"GOOD">>},
                     hackney:request(get, url(Port), [], <<>>, Opts))
    after
        hackney_pool:stop_pool(Pool),
        Server ! stop
    end.

%% Helpers

first_line(Bin) ->
    hackney_http:execute(hackney_http:parser([response]), Bin).

cl(Value) ->
    <<"Content-Length: ", Value/binary, "\r\n">>.

%% Parse a 200 response with these header lines and this body, and return
%% {ok, Body, Rest} or the parser error.
body(HeaderLines, Body) ->
    P = headers_done(<<"HTTP/1.1 200 OK\r\n", HeaderLines/binary, "\r\n", Body/binary>>),
    read_body(hackney_http:execute(P), <<>>).

read_body({ok, Data, P}, Acc) ->
    read_body(hackney_http:execute(P), <<Acc/binary, Data/binary>>);
read_body({more, P, _}, Acc) ->
    read_body(hackney_http:execute(P, <<>>), Acc);
read_body({done, Rest}, Acc) ->
    {ok, Acc, Rest};
read_body({error, _} = Error, _Acc) ->
    Error.

headers_done(Resp) ->
    {response, _, _, _, P} = hackney_http:execute(hackney_http:parser([response]), Resp),
    skip_headers(hackney_http:execute(P)).

skip_headers({header, _, P}) -> skip_headers(hackney_http:execute(P));
skip_headers({headers_complete, P}) -> P.

resp(Body) ->
    <<"HTTP/1.1 200 OK\r\nContent-Length: ", (integer_to_binary(byte_size(Body)))/binary,
      "\r\n\r\n", Body/binary>>.

%% A server whose Nth accepted connection answers its requests, in order,
%% with the Nth script; past the end of a script it answers the last entry.
server(Scripts) ->
    {ok, L} = gen_tcp:listen(0, [binary, {active, false}, {reuseaddr, true}]),
    {ok, Port} = inet:port(L),
    Pid = spawn(fun() -> accept_loop(L, Scripts, []) end),
    {Port, Pid}.

accept_loop(L, Scripts, Socks) ->
    case gen_tcp:accept(L, 100) of
        {ok, S} ->
            [Script | More] = case Scripts of
                                  [] -> [[resp(<<"EXTRA">>)]];
                                  _ -> Scripts
                              end,
            Pid = spawn(fun() -> serve(S, Script) end),
            ok = gen_tcp:controlling_process(S, Pid),
            accept_loop(L, More, [S | Socks]);
        {error, timeout} ->
            receive
                stop -> [gen_tcp:close(S) || S <- Socks], gen_tcp:close(L)
            after 0 -> accept_loop(L, Scripts, Socks)
            end;
        {error, _} ->
            %% The listener went away with the test process that opened it.
            [gen_tcp:close(S) || S <- Socks]
    end.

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
