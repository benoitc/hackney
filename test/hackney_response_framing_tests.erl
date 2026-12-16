%%% HTTP/1.1 response framing (RFC 9112 sections 4, 6.1, 6.3 and 7.1).
%%%
%%% A malformed status code or Content-Length used to raise inside the
%%% connection process and exit the caller. An invalid Content-Length, junk
%%% after a chunk size, or Transfer-Encoding on HTTP/1.0 or next to a
%%% Content-Length could leave bytes on a pooled connection that the next
%%% request then read as its response.
-module(hackney_response_framing_tests).

-include_lib("eunit/include/eunit.hrl").

-export([log/2]).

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

%% Transfer-Encoding with chunked last (RFC 9112 sections 6.1 and 6.3)

chunked_last_test_() ->
    Wiki = <<"4\r\nWiki\r\n0\r\n\r\n">>,
    [?_assertEqual({ok, <<"Wiki">>, <<>>},
                   body(<<"Transfer-Encoding: gzip, chunked\r\n">>, Wiki)),
     ?_assertEqual({ok, <<"Wiki">>, <<>>},
                   body(<<"Transfer-Encoding: gzip\r\nTransfer-Encoding: chunked\r\n">>, Wiki)),
     ?_assertEqual({ok, <<"Wiki">>, <<>>},
                   body(<<"Transfer-Encoding: Gzip ,  Chunked\r\n">>, Wiki)),
     ?_assertEqual({ok, <<"Wiki">>, <<>>},
                   body(<<"Transfer-Encoding: gzip, chunked\r\nContent-Length: 3\r\n">>, Wiki)),
     ?_assertEqual({error, invalid_transfer_encoding},
                   body(<<"Transfer-Encoding: chunked, chunked\r\n">>, Wiki)),
     ?_assertEqual({error, invalid_transfer_encoding},
                   body(<<"Transfer-Encoding: chunked\r\nTransfer-Encoding: chunked\r\n">>, Wiki)),
     %% chunked not last: the body runs until the server closes.
     ?_assertEqual(close, framing(<<"Transfer-Encoding: chunked, gzip\r\n">>, Wiki)),
     ?_assertEqual(close, framing(<<"Transfer-Encoding: gzip\r\nContent-Length: 4\r\n">>, Wiki)),
     %% Bodies cut before their end, so the parser is still reading them.
     ?_assertEqual(chunked, framing(<<"Transfer-Encoding: gzip, chunked\r\n">>,
                                    <<"4\r\nWiki\r\n">>)),
     ?_assertEqual(length, framing(<<"Content-Length: 10\r\n">>, <<"Wiki">>))].

%% The framing the parser chose for a 200 response with these header lines.
framing(HeaderLines, Body) ->
    P = headers_done(<<"HTTP/1.1 200 OK\r\n", HeaderLines/binary, "\r\n", Body/binary>>),
    {ok, _Data, P2} = hackney_http:execute(P),
    hackney_http:get(P2, body_framing).

chunked_last_wire_test_() ->
    {setup,
     fun() -> {ok, _} = application:ensure_all_started(hackney), ok end,
     fun(_) -> ok end,
     [{"gzip, chunked: with_body dechunks without waiting for the timeout",
       ?_test(prompt(fun(Url) ->
                         {ok, 200, _, Body} = hackney:request(get, Url, [], <<>>, opts()),
                         Body
                     end))},
      {"gzip, chunked: stream_body dechunks without waiting for the timeout",
       ?_test(prompt(fun(Url) ->
                         #{port := Port} = uri_string:parse(Url),
                         {ok, Conn} = hackney:connect(hackney_tcp, "127.0.0.1", Port,
                                                      [{pool, false}, {recv_timeout, 3000}]),
                         {ok, 200, _, Conn} = hackney:send_request(Conn, {get, <<"/">>, [], <<>>}),
                         Body = stream_all(Conn, <<>>),
                         hackney:close(Conn),
                         Body
                     end))},
      {"gzip, chunked: async dechunks without waiting for the timeout",
       ?_test(prompt(fun(Url) ->
                         {ok, Ref} = hackney:request(get, Url, [], <<>>, [async | opts()]),
                         async_all(Ref, <<>>)
                     end))},
      {"HTTP/1.0 with Transfer-Encoding ends at the close, not as cut short",
       fun http10_chunked_ends_at_close/0}]}.

opts() ->
    [{pool, false}, {recv_timeout, 3000}].

%% The server answers with "gzip, chunked" and keeps the connection open: the
%% body must be complete as soon as the last chunk is read.
prompt(Read) ->
    {Port, Server} = server([[<<"HTTP/1.1 200 OK\r\nTransfer-Encoding: gzip, chunked\r\n\r\n"
                                "4\r\nWiki\r\n0\r\n\r\n">>]]),
    try
        T0 = erlang:monotonic_time(millisecond),
        ?assertEqual(<<"Wiki">>, Read(url(Port))),
        ?assert(erlang:monotonic_time(millisecond) - T0 < 1500)
    after
        Server ! stop
    end.

stream_all(Ref, Acc) ->
    case hackney:stream_body(Ref) of
        {ok, Data} -> stream_all(Ref, <<Acc/binary, Data/binary>>);
        done -> Acc
    end.

async_all(Ref, Acc) ->
    receive
        {hackney_response, Ref, {status, _, _}} -> async_all(Ref, Acc);
        {hackney_response, Ref, {headers, _}} -> async_all(Ref, Acc);
        {hackney_response, Ref, done} -> Acc;
        {hackney_response, Ref, Data} when is_binary(Data) ->
            async_all(Ref, <<Acc/binary, Data/binary>>)
    after 5000 -> timeout
    end.

%% An HTTP/1.0 body with Transfer-Encoding is read until the server closes
%% (RFC 9112 6.1): that close ends the body, it does not cut it short.
http10_chunked_ends_at_close() ->
    {ok, L} = gen_tcp:listen(0, [binary, {active, false}, {reuseaddr, true}]),
    {ok, Port} = inet:port(L),
    _ = spawn(fun() ->
        {ok, S} = gen_tcp:accept(L, 5000),
        {ok, _} = gen_tcp:recv(S, 0, 5000),
        ok = gen_tcp:send(S, <<"HTTP/1.0 200 OK\r\nTransfer-Encoding: chunked\r\n\r\nraw">>),
        gen_tcp:close(S)
    end),
    try
        ?assertMatch({ok, 200, _, <<"raw">>},
                     hackney:request(get, url(Port), [], <<>>, opts()))
    after
        gen_tcp:close(L)
    end.

%% Field lines (RFC 9112 section 5)

field_line_test_() ->
    [?_assertEqual({error, invalid_header},
                   header_result(<<"HTTP/1.1 200 OK\r\nX-No-Colon\r\n\r\n">>)),
     ?_assertEqual(ok, header_result(<<"HTTP/1.1 200 OK\r\nX Bad@Name: v\r\n\r\n">>)),
     ?_assertEqual(ok, header_result(<<"HTTP/1.1 200 OK\r\nX-Empty:\r\n\r\n">>))].

header_result(Resp) ->
    {response, _, _, _, P} = hackney_http:execute(hackney_http:parser([response]), Resp),
    all_headers(hackney_http:execute(P)).

all_headers({header, _, P}) -> all_headers(hackney_http:execute(P));
all_headers({headers_complete, _}) -> ok;
all_headers({error, _} = Error) -> Error.

field_line_wire_test_() ->
    {setup,
     fun() -> {ok, _} = application:ensure_all_started(hackney), ok end,
     fun(_) -> ok end,
     [{"a line without a colon fails the response",
       fun no_colon_fails/0},
      {"Transfer-Encoding with a space before the colon is ignored and logged",
       fun spaced_te_ignored_and_logged/0}]}.

no_colon_fails() ->
    {Port, Server} = server([[<<"HTTP/1.1 200 OK\r\nX-No-Colon\r\nContent-Length: 2\r\n\r\nok">>]]),
    try
        ?assertEqual({error, invalid_header},
                     hackney:request(get, url(Port), [], <<>>, opts()))
    after
        Server ! stop
    end.

%% Framed by Content-Length, as curl does, and one warning naming the field.
spaced_te_ignored_and_logged() ->
    ok = logger:add_handler(framing_test_handler, ?MODULE,
                            #{level => warning, config => #{pid => self()}}),
    {Port, Server} = server([[<<"HTTP/1.1 200 OK\r\nTransfer-Encoding : chunked\r\n"
                                "Content-Length: 4\r\n\r\nWiki">>]]),
    try
        ?assertMatch({ok, 200, _, <<"Wiki">>},
                     hackney:request(get, url(Port), [], <<>>, opts())),
        receive
            {log, Text} ->
                ?assertNotEqual(nomatch, binary:match(Text, <<"transfer-encoding">>))
        after 2000 ->
            error(no_warning)
        end
    after
        logger:remove_handler(framing_test_handler),
        Server ! stop
    end.

%% logger handler: forward hackney's warnings to the test process.
log(#{level := warning, msg := Msg, meta := Meta}, #{config := #{pid := Pid}}) ->
    case maps:get(domain, Meta, []) of
        [hackney | _] ->
            Text = case Msg of
                       {Format, Args} when is_list(Args) -> io_lib:format(Format, Args);
                       {string, S} -> S;
                       Other -> io_lib:format("~p", [Other])
                   end,
            Pid ! {log, iolist_to_binary(Text)};
        _ ->
            ok
    end;
log(_Event, _Config) ->
    ok.
