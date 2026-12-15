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

%% Over a connection

framing_test_() ->
    {setup,
     fun() -> {ok, _} = application:ensure_all_started(hackney), ok end,
     fun(_) -> ok end,
     [{"non-numeric status code is an error, not an exit",
       fun non_numeric_status_is_an_error/0}]}.

non_numeric_status_is_an_error() ->
    {Port, Server} = server([[<<"HTTP/1.1 OK\r\n\r\n">>]]),
    R = (catch hackney:request(get, url(Port), [], <<>>, [{pool, false}, with_body])),
    Server ! stop,
    ?assertEqual({error, bad_request}, R).

%% Helpers

first_line(Bin) ->
    hackney_http:execute(hackney_http:parser([response]), Bin).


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
