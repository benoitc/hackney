%%% A buffered HTTP/1.1 request body under a Transfer-Encoding set by the
%%% caller. hackney used to send that header next to a Content-Length it
%%% added, with the body unframed (RFC 9112 6.2: a sender MUST NOT send
%%% Content-Length in a message that contains Transfer-Encoding). The body is
%%% now chunk-framed, chunked is the final coding, and no Content-Length is
%%% sent, as on the streaming path.
-module(hackney_request_te_tests).

-include_lib("eunit/include/eunit.hrl").

request_te_test_() ->
    {setup,
     fun() -> {ok, _} = application:ensure_all_started(hackney), ok end,
     fun(_) -> ok end,
     [{"binary body, sync, no pool",
       ?_test(framed(<<"abc">>, <<"chunked">>, [{pool, false}], sync,
                     <<"chunked">>, <<"3\r\nabc\r\n0\r\n\r\n">>))},
      {"iolist body, sync, pooled",
       ?_test(framed([<<"a">>, "bc"], <<"chunked">>, [], sync,
                     <<"chunked">>, <<"3\r\nabc\r\n0\r\n\r\n">>))},
      {"binary body, async",
       ?_test(framed(<<"abc">>, <<"chunked">>, [{pool, false}], async,
                     <<"chunked">>, <<"3\r\nabc\r\n0\r\n\r\n">>))},
      {"empty body sends only the last chunk",
       ?_test(framed(<<>>, <<"chunked">>, [{pool, false}], sync,
                     <<"chunked">>, <<"0\r\n\r\n">>))},
      {"a coding without chunked gets chunked appended",
       ?_test(framed(<<"abc">>, <<"gzip">>, [{pool, false}], sync,
                     <<"gzip, chunked">>, <<"3\r\nabc\r\n0\r\n\r\n">>))},
      {"chunked before another coding is refused",
       fun chunked_not_last_refused/0}]}.

%% Send Body with this Transfer-Encoding and check the bytes on the wire:
%% the Transfer-Encoding expected, no Content-Length, the body chunk-framed.
framed(Body, TE, Opts, Mode, WantTE, WantBody) ->
    {Port, Server} = server(),
    Url = "http://127.0.0.1:" ++ integer_to_list(Port) ++ "/",
    Headers = [{<<"Transfer-Encoding">>, TE}],
    case Mode of
        sync ->
            ?assertMatch({ok, 200, _, <<"ok">>},
                         hackney:request(post, Url, Headers, Body, [with_body | Opts]));
        async ->
            {ok, Ref} = hackney:request(post, Url, Headers, Body, [async | Opts]),
            ?assertEqual(ok, await_done(Ref))
    end,
    Raw = receive {request, Server, R} -> R after 5000 -> error(no_request) end,
    [Head, Sent] = binary:split(Raw, <<"\r\n\r\n">>),
    Lines = [string:lowercase(L) || L <- binary:split(Head, <<"\r\n">>, [global])],
    ?assertEqual([], [L || L <- Lines, binary:match(L, <<"content-length:">>) =/= nomatch]),
    ?assert(lists:member(<<"transfer-encoding: ", WantTE/binary>>, Lines)),
    ?assertEqual(WantBody, Sent).

%% chunked applied before another coding would be applied twice once the
%% body is chunk-framed: refused before anything is sent, as on the streaming
%% path.
chunked_not_last_refused() ->
    {Port, _Server} = server(),
    ?assertEqual({error, invalid_transfer_encoding},
                 hackney:request(post, "http://127.0.0.1:" ++ integer_to_list(Port) ++ "/",
                                 [{<<"Transfer-Encoding">>, <<"chunked, gzip">>}],
                                 <<"abc">>, [{pool, false}, with_body])).

await_done(Ref) ->
    receive
        {hackney_response, Ref, done} -> ok;
        {hackney_response, Ref, {error, E}} -> {error, E};
        {hackney_response, Ref, _} -> await_done(Ref)
    after 5000 -> timeout
    end.

%% A server that reads one request until its chunked body ends, reports the
%% raw bytes to the test and answers 200 "ok".
server() ->
    Test = self(),
    Pid = spawn(fun() ->
        {ok, L} = gen_tcp:listen(0, [binary, {active, false}, {reuseaddr, true}]),
        {ok, Port} = inet:port(L),
        Test ! {port, self(), Port},
        case gen_tcp:accept(L, 5000) of
            {ok, S} ->
                Raw = read_request(S, <<>>),
                Test ! {request, self(), Raw},
                _ = gen_tcp:send(S, <<"HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok">>),
                receive after 500 -> ok end,
                gen_tcp:close(S);
            {error, _} ->
                ok
        end,
        gen_tcp:close(L)
    end),
    receive {port, Pid, Port} -> {Port, Pid} after 5000 -> error(no_server) end.

%% The request is complete once the body after the header block ends with
%% the last chunk. Looking for the last chunk anywhere is not enough: the
%% header block itself can end with "0\r\n\r\n" (a Host port ending in 0).
read_request(S, Acc) ->
    case complete(Acc) of
        true ->
            Acc;
        false ->
            case gen_tcp:recv(S, 0, 2000) of
                {ok, Data} -> read_request(S, <<Acc/binary, Data/binary>>);
                {error, _} -> Acc
            end
    end.

complete(Acc) ->
    case binary:split(Acc, <<"\r\n\r\n">>) of
        [_Head, Body] when byte_size(Body) >= 5 ->
            binary:part(Body, byte_size(Body) - 5, 5) =:= <<"0\r\n\r\n">>;
        _ ->
            false
    end.
