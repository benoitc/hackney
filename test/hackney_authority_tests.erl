%%% -*- erlang -*-
%%%
%%% This file is part of hackney released under the Apache 2 license.
%%% See the NOTICE for more information.
%%%
%%% @doc The authority a request names, on every protocol.
%%%
%%% A caller that pins an IP (to defeat DNS rebinding) or reaches a virtual
%%% host sets a Host header on a URL whose host is something else. HTTP/1.1
%%% sends that Host. HTTP/2 and HTTP/3 carry the authority in the
%%% :authority pseudo-header instead (RFC 9113 8.3.1, RFC 9114 4.3.1), so
%%% the caller's Host must become :authority, and no host field may go out
%%% next to it. Host is a singleton field (RFC 9110 5.3, RFC 9112 3.2): a
%%% request with two is refused before anything is sent.
-module(hackney_authority_tests).

-include_lib("eunit/include/eunit.hrl").

-define(VHOST, <<"vhost.example">>).

%%====================================================================
%% hackney_headers:host_authority/1
%%====================================================================

host_authority_test_() ->
    [{"no Host header", ?_assertEqual(none, hackney_headers:host_authority([]))},
     {"lowercase binary name",
      ?_assertEqual({ok, ?VHOST},
                    hackney_headers:host_authority([{<<"host">>, ?VHOST}]))},
     {"mixed-case binary name",
      ?_assertEqual({ok, ?VHOST},
                    hackney_headers:host_authority([{<<"Host">>, ?VHOST}]))},
     {"string name and value",
      ?_assertEqual({ok, ?VHOST},
                    hackney_headers:host_authority([{"Host", "vhost.example"}]))},
     {"atom name",
      ?_assertEqual({ok, ?VHOST},
                    hackney_headers:host_authority([{'Host', ?VHOST}]))},
     {"port and IPv6 literal kept",
      ?_assertEqual({ok, <<"[::1]:8443">>},
                    hackney_headers:host_authority([{<<"host">>, <<"[::1]:8443">>}]))},
     {"surrounding whitespace trimmed",
      ?_assertEqual({ok, ?VHOST},
                    hackney_headers:host_authority([{<<"host">>, <<" vhost.example\t">>}]))},
     {"empty value is no authority",
      ?_assertEqual(none, hackney_headers:host_authority([{<<"host">>, <<>>}]))},
     {"blank value is no authority",
      ?_assertEqual(none, hackney_headers:host_authority([{<<"host">>, <<"  ">>}]))},
     {"other headers ignored",
      ?_assertEqual(none, hackney_headers:host_authority([{<<"x-host">>, ?VHOST}]))}
     | [{"rejected: " ++ binary_to_list(Bad),
         ?_assertEqual({error, {invalid_host, Bad}},
                       hackney_headers:host_authority([{<<"host">>, Bad}]))}
        || Bad <- [<<"vhost.example\r\nx-injected: 1">>, <<"vhost.example\n">>,
                   <<"vhost example">>, <<"user@vhost.example">>,
                   <<"vhost.example/path">>, <<"vhost.example?q">>,
                   <<"vhost.example#f">>, <<"v", 0, "host">>,
                   <<"v\x7fhost">>, <<"v", 16#c3, 16#a9, "host">>]]].

duplicate_host_authority_test() ->
    ?assertEqual({error, {invalid_host, duplicate}},
                 hackney_headers:host_authority([{<<"Host">>, ?VHOST},
                                                 {<<"host">>, ?VHOST}])).

%%====================================================================
%% hackney_url:authority/3, the authority without a Host header
%%====================================================================

authority_test_() ->
    [?_assertEqual(<<"example.com">>, hackney_url:authority("example.com", 443, hackney_ssl)),
     ?_assertEqual(<<"example.com">>, hackney_url:authority(<<"example.com">>, 80, hackney_tcp)),
     ?_assertEqual(<<"example.com:8443">>, hackney_url:authority("example.com", 8443, hackney_ssl)),
     ?_assertEqual(<<"example.com:443">>, hackney_url:authority("example.com", 443, hackney_tcp)),
     ?_assertEqual(<<"example.com:80">>, hackney_url:authority("example.com", 80, hackney_ssl)),
     ?_assertEqual(<<"127.0.0.1:8080">>, hackney_url:authority("127.0.0.1", 8080, hackney_tcp)),
     ?_assertEqual(<<"[::1]">>, hackney_url:authority("::1", 443, hackney_ssl)),
     ?_assertEqual(<<"[::1]:8443">>, hackney_url:authority(<<"::1">>, 8443, hackney_ssl)),
     ?_assertEqual(<<"[2001:db8::1]:8080">>,
                   hackney_url:authority("2001:db8::1", 8080, hackney_tcp))].

%%====================================================================
%% HTTP/1.1
%%====================================================================

http1_test_() ->
    {setup,
     fun() -> {ok, _} = application:ensure_all_started(hackney), ok end,
     fun(_) -> ok end,
     [{timeout, 30, {"a Host override is sent once",
                     fun h1_override_sent_once/0}},
      {timeout, 30, {"without an override Host is the URL authority",
                     fun h1_default_host/0}},
      {timeout, 30, {"two Host headers are refused before sending",
                     fun h1_duplicate_refused/0}}]}.

h1_override_sent_once() ->
    with_h1_server(fun(Port) ->
        ?assertEqual([?VHOST], h1_request(Port, [{<<"Host">>, ?VHOST}])),
        ?assertEqual([?VHOST], h1_request(Port, [{<<"host">>, ?VHOST}])),
        ?assertEqual([?VHOST], h1_request(Port, [{"Host", "vhost.example"}]))
    end).

h1_default_host() ->
    with_h1_server(fun(Port) ->
        ?assertEqual([iolist_to_binary(["127.0.0.1:", integer_to_list(Port)])],
                     h1_request(Port, []))
    end).

h1_duplicate_refused() ->
    with_h1_server(fun(Port) ->
        URL = h1_url(Port),
        ?assertEqual({error, {invalid_host, duplicate}},
                     hackney:request(get, URL, [{<<"Host">>, ?VHOST},
                                                {<<"host">>, <<"other.example">>}],
                                     <<>>, [{pool, false}, with_body])),
        receive
            {h1_request, _} = Seen -> error({request_sent, Seen})
        after 200 -> ok
        end
    end).

h1_request(Port, Headers) ->
    {ok, 200, _, <<"ok">>} = hackney:request(get, h1_url(Port), Headers, <<>>,
                                             [{pool, false}, with_body]),
    receive
        {h1_request, Raw} -> h1_hosts(Raw)
    after 5000 -> error(no_request)
    end.

h1_url(Port) ->
    iolist_to_binary(["http://127.0.0.1:", integer_to_list(Port), "/"]).

%% The Host field values of a raw request head, in order.
h1_hosts(Raw) ->
    [_RequestLine | Lines] = binary:split(Raw, <<"\r\n">>, [global, trim_all]),
    [V || Line <- Lines,
          [N, V] <- [binary:split(Line, <<": ">>)],
          hackney_bstr:to_lower(N) =:= <<"host">>].

%% A server that reports the head of each request it reads and answers 200.
with_h1_server(Fun) ->
    flush(h1_request),
    Test = self(),
    {ok, L} = gen_tcp:listen(0, [binary, {active, false}, {reuseaddr, true},
                                 {ip, {127, 0, 0, 1}}]),
    {ok, Port} = inet:port(L),
    Acceptor = spawn_link(fun() -> h1_accept(L, Test) end),
    try
        Fun(Port)
    after
        unlink(Acceptor),
        exit(Acceptor, kill),
        gen_tcp:close(L)
    end.

h1_accept(L, Test) ->
    case gen_tcp:accept(L) of
        {ok, S} ->
            case h1_read_head(S, <<>>) of
                {ok, Head} ->
                    Test ! {h1_request, Head},
                    gen_tcp:send(S, <<"HTTP/1.1 200 OK\r\ncontent-length: 2\r\n"
                                      "connection: close\r\n\r\nok">>);
                closed ->
                    ok
            end,
            gen_tcp:close(S),
            h1_accept(L, Test);
        {error, _} ->
            ok
    end.

h1_read_head(S, Acc) ->
    case binary:match(Acc, <<"\r\n\r\n">>) of
        {Pos, _} ->
            {ok, binary:part(Acc, 0, Pos)};
        nomatch ->
            case gen_tcp:recv(S, 0, 5000) of
                {ok, Data} -> h1_read_head(S, <<Acc/binary, Data/binary>>);
                {error, _} -> closed
            end
    end.

%%====================================================================
%% HTTP/2
%%====================================================================

http2_test_() ->
    {setup,
     fun() ->
         {ok, _} = application:ensure_all_started(hackney),
         {ok, _} = application:ensure_all_started(h2),
         ok
     end,
     fun(_) -> ok end,
     [{timeout, 30, {"a Host override becomes :authority",
                     fun h2_override/0}},
      {timeout, 30, {"a Host override on a streamed body becomes :authority",
                     fun h2_override_streaming/0}},
      {timeout, 30, {"a Host override on send_request/2 becomes :authority",
                     fun h2_override_send_request/0}},
      {timeout, 30, {"without an override :authority is the URL authority",
                     fun h2_default_authority/0}},
      {timeout, 30, {"send_request/2 without Host uses the connection authority",
                     fun h2_send_request_default/0}},
      {timeout, 30, {"an invalid Host is refused before a stream opens",
                     fun h2_invalid_host/0}},
      {timeout, 30, {"two Host headers are refused before a stream opens",
                     fun h2_duplicate_host/0}},
      {timeout, 30, {"requests sharing a connection each carry their own Host",
                     fun h2_shared_connection/0}},
      {timeout, 30, {"a redirect to another host does not carry the override",
                     fun h2_redirect/0}}]}.

h2_override() ->
    with_h2_server(fun(Port) ->
        lists:foreach(
          fun(Name) ->
              {ok, 200, _, _} = hackney:request(get, h2_url(Port, <<"/">>),
                                                [{Name, ?VHOST}], <<>>, h2_opts()),
              assert_authority(?VHOST, h2_seen())
          end, [<<"Host">>, <<"host">>, "Host", 'HOST'])
    end).

h2_override_streaming() ->
    with_h2_server(fun(Port) ->
        {ok, Conn} = hackney:request(post, h2_url(Port, <<"/echo">>),
                                     [{<<"Host">>, ?VHOST}], stream, h2_opts()),
        ok = hackney:send_body(Conn, <<"body">>),
        ok = hackney:finish_send_body(Conn),
        {ok, 200, _, Conn} = hackney:start_response(Conn),
        {ok, <<"body">>} = hackney:body(Conn),
        assert_authority(?VHOST, h2_seen())
    end).

h2_override_send_request() ->
    with_h2_server(fun(Port) ->
        {ok, Conn} = hackney:connect(hackney_ssl, "127.0.0.1", Port, h2_opts()),
        try
            {ok, 200, _, Conn} = hackney:send_request(Conn, {get, <<"/">>,
                                                             [{<<"host">>, ?VHOST}],
                                                             <<>>}),
            _ = hackney:body(Conn),
            assert_authority(?VHOST, h2_seen())
        after
            hackney:close(Conn)
        end
    end).

h2_default_authority() ->
    with_h2_server(fun(Port) ->
        {ok, 200, _, _} = hackney:request(get, h2_url(Port, <<"/">>), [], <<>>,
                                          h2_opts()),
        assert_authority(iolist_to_binary(["127.0.0.1:", integer_to_list(Port)]),
                         h2_seen())
    end).

h2_send_request_default() ->
    with_h2_server(fun(Port) ->
        {ok, Conn} = hackney:connect(hackney_ssl, "127.0.0.1", Port, h2_opts()),
        try
            {ok, 200, _, Conn} = hackney:send_request(Conn, {get, <<"/">>, [], <<>>}),
            _ = hackney:body(Conn),
            assert_authority(iolist_to_binary(["127.0.0.1:", integer_to_list(Port)]),
                             h2_seen())
        after
            hackney:close(Conn)
        end
    end).

h2_invalid_host() ->
    with_h2_server(fun(Port) ->
        Bad = <<"user@vhost.example">>,
        ?assertEqual({error, {invalid_host, Bad}},
                     hackney:request(get, h2_url(Port, <<"/">>),
                                     [{<<"Host">>, Bad}], <<>>, h2_opts())),
        assert_no_request()
    end).

h2_duplicate_host() ->
    with_h2_server(fun(Port) ->
        ?assertEqual({error, {invalid_host, duplicate}},
                     hackney:request(get, h2_url(Port, <<"/">>),
                                     [{<<"Host">>, ?VHOST}, {<<"host">>, ?VHOST}],
                                     <<>>, h2_opts())),
        assert_no_request()
    end).

%% One pooled connection: the second request reuses it, and each stream
%% carries the authority of its own request.
h2_shared_connection() ->
    with_h2_server(fun(Port) ->
        Pool = list_to_atom("hackney_authority_" ++ integer_to_list(Port)),
        ok = hackney_pool:start_pool(Pool, [{max_connections, 1}]),
        Opts = [{pool, Pool} | proplists:delete(pool, h2_opts())],
        try
            {ok, 200, _, _} = hackney:request(get, h2_url(Port, <<"/">>),
                                              [{<<"Host">>, <<"a.example">>}],
                                              <<>>, Opts),
            {SConn1, H1} = h2_seen_conn(),
            {ok, 200, _, _} = hackney:request(get, h2_url(Port, <<"/">>),
                                              [{<<"Host">>, <<"b.example">>}],
                                              <<>>, Opts),
            {SConn2, H2} = h2_seen_conn(),
            ?assertEqual(SConn1, SConn2),
            assert_authority(<<"a.example">>, H1),
            assert_authority(<<"b.example">>, H2)
        after
            _ = hackney_pool:stop_pool(Pool),
            hackney_load_regulation:reset("127.0.0.1", Port)
        end
    end).

h2_redirect() ->
    with_h2_server(fun(Port) ->
        Target = h2_url_host(<<"localhost">>, Port, <<"/">>),
        Goto = <<"/goto?", (uri_string:quote(Target))/binary>>,
        {ok, 200, _, _} = hackney:request(get, h2_url(Port, Goto),
                                          [{<<"Host">>, ?VHOST}], <<>>,
                                          [{follow_redirect, true} | h2_opts()]),
        assert_authority(?VHOST, h2_seen()),
        assert_authority(iolist_to_binary(["localhost:", integer_to_list(Port)]),
                         h2_seen())
    end).

h2_opts() ->
    [{protocols, [http2]}, {pool, false}, with_body, {recv_timeout, 5000},
     {ssl_options, [{insecure, true}, {verify, verify_none}]}].

h2_url(Port, Path) ->
    h2_url_host(<<"127.0.0.1">>, Port, Path).

h2_url_host(Host, Port, Path) ->
    iolist_to_binary(["https://", Host, ":", integer_to_list(Port), Path]).

h2_seen() ->
    {_SConn, Headers} = h2_seen_conn(),
    Headers.

h2_seen_conn() ->
    receive
        {h2_request, SConn, Headers} -> {SConn, Headers}
    after 5000 -> error(no_request)
    end.

assert_no_request() ->
    receive
        {h2_request, _, _} = Seen -> error({request_sent, Seen})
    after 200 -> ok
    end.

%% :authority is the expected value and no host field went out with it.
assert_authority(Expected, Headers) ->
    ?assertEqual([Expected], [V || {<<":authority">>, V} <- Headers]),
    ?assertEqual([], [V || {<<"host">>, V} <- Headers]).

%% An h2 server that reports the header list of each request. /echo reads
%% the body and sends it back; /goto?URL redirects to URL.
with_h2_server(Fun) ->
    flush(h2_request),
    Test = self(),
    Handler = fun(SConn, Sid, _Method, Path, Headers) ->
        Test ! {h2_request, SConn, Headers},
        case Path of
            <<"/echo">> ->
                ok = h2:set_stream_handler(SConn, Sid, self()),
                Body = h2_recv_body(SConn, Sid, <<>>),
                ok = h2:send_response(SConn, Sid, 200, []),
                ok = h2:send_data(SConn, Sid, Body, true);
            <<"/goto?", Location/binary>> ->
                ok = h2:send_response(SConn, Sid, 302,
                                      [{<<"location">>,
                                        uri_string:percent_decode(Location)}]),
                ok = h2:send_data(SConn, Sid, <<>>, true);
            _ ->
                ok = h2:send_response(SConn, Sid, 200, []),
                ok = h2:send_data(SConn, Sid, <<"ok">>, true)
        end
    end,
    Certs = cert_dir(),
    {ok, Server} = h2:start_server(0, #{
        cert => filename:join(Certs, "server.pem"),
        key => filename:join(Certs, "server.key"),
        handler => Handler}),
    try
        Fun(h2:server_port(Server))
    after
        _ = (try h2:stop_server(Server) catch _:_ -> ok end)
    end.

h2_recv_body(SConn, Sid, Acc) ->
    receive
        {h2, SConn, {data, Sid, Data, true}} -> <<Acc/binary, Data/binary>>;
        {h2, SConn, {data, Sid, Data, false}} -> h2_recv_body(SConn, Sid, <<Acc/binary, Data/binary>>)
    after 5000 -> Acc
    end.

%% Drop reports left by an earlier test that failed before reading them.
flush(Tag) ->
    receive
        Msg when element(1, Msg) =:= Tag -> flush(Tag)
    after 0 -> ok
    end.

cert_dir() ->
    BeamDir = filename:dirname(code:which(?MODULE)),
    Root = filename:join([BeamDir, "..", "..", "..", "..", ".."]),
    filename:join([filename:absname(Root), "test", "certs"]).

%%====================================================================
%% HTTP/3
%%====================================================================

http3_test_() ->
    {setup,
     fun() ->
         S1 = hackney_h3_test_server:start(),
         S2 = hackney_h3_test_server:start(),
         {S1, S2}
     end,
     fun({S1, S2}) ->
         hackney_conn_sup:stop_all(),
         hackney_h3_test_server:stop(S1),
         hackney_h3_test_server:stop(S2)
     end,
     fun({S1, S2}) ->
         [{timeout, 30, {Title, fun() -> Test(S1, S2) end}}
          || {Title, Test} <-
                 [{"a Host override becomes :authority", fun h3_override/2},
                  {"a Host override on a streamed body becomes :authority",
                   fun h3_override_streaming/2},
                  {"without an override :authority is the URL authority",
                   fun h3_default_authority/2},
                  {"hackney_h3:request/5 sends a Host override as :authority",
                   fun h3_direct_override/2},
                  {"hackney_h3:request/5 without Host sends host:port",
                   fun h3_direct_default/2},
                  {"an invalid Host is refused", fun h3_invalid_host/2},
                  {"two Host headers are refused", fun h3_duplicate_host/2},
                  {"a redirect to another origin does not carry the override",
                   fun h3_redirect/2},
                  {"hackney_h3 redirect to another origin drops the override",
                   fun h3_direct_redirect/2}]]
     end}.

h3_override(S1, _S2) ->
    lists:foreach(
      fun(Name) ->
          assert_authority(?VHOST, h3_get(S1, <<"/headers">>, [{Name, ?VHOST}]))
      end, [<<"Host">>, <<"host">>, "Host", 'HOST']).

h3_override_streaming(S1, _S2) ->
    URL = hackney_h3_test_server:url(S1, <<"/headers">>),
    {ok, Conn} = hackney:request(post, URL, [{<<"Host">>, ?VHOST}], stream,
                                 hackney_h3_test_server:hackney_opts()),
    ok = hackney:send_body(Conn, <<"body">>),
    ok = hackney:finish_send_body(Conn),
    {ok, 200, _, Conn} = hackney:start_response(Conn),
    {ok, Body} = hackney:body(Conn),
    assert_authority(?VHOST, parse_headers(Body)).

h3_default_authority(S1, _S2) ->
    assert_authority(h3_netloc(S1), h3_get(S1, <<"/headers">>, [])).

h3_direct_override(S1, _S2) ->
    {ok, 200, _, Body} = hackney_h3:request(get, hackney_h3_test_server:url(S1, <<"/headers">>),
                                            [{<<"Host">>, ?VHOST}], <<>>,
                                            hackney_h3_test_server:h3_opts()),
    assert_authority(?VHOST, parse_headers(Body)).

h3_direct_default(S1, _S2) ->
    {ok, 200, _, Body} = hackney_h3:request(get, hackney_h3_test_server:url(S1, <<"/headers">>),
                                            [], <<>>, hackney_h3_test_server:h3_opts()),
    assert_authority(h3_netloc(S1), parse_headers(Body)).

h3_invalid_host(S1, _S2) ->
    Bad = <<"vhost.example/x">>,
    URL = hackney_h3_test_server:url(S1, <<"/headers">>),
    ?assertEqual({error, {invalid_host, Bad}},
                 hackney:request(get, URL, [{<<"host">>, Bad}], <<>>,
                                 hackney_h3_test_server:hackney_opts())),
    ?assertEqual({error, {invalid_host, Bad}},
                 hackney_h3:request(get, URL, [{<<"host">>, Bad}], <<>>,
                                    hackney_h3_test_server:h3_opts())).

h3_duplicate_host(S1, _S2) ->
    URL = hackney_h3_test_server:url(S1, <<"/headers">>),
    Headers = [{<<"Host">>, ?VHOST}, {<<"host">>, <<"other.example">>}],
    ?assertEqual({error, {invalid_host, duplicate}},
                 hackney:request(get, URL, Headers, <<>>,
                                 hackney_h3_test_server:hackney_opts())),
    ?assertEqual({error, {invalid_host, duplicate}},
                 hackney_h3:request(get, URL, Headers, <<>>,
                                    hackney_h3_test_server:h3_opts())).

h3_redirect(S1, S2) ->
    Goto = goto_path(hackney_h3_test_server:url(S2, <<"/headers">>)),
    URL = hackney_h3_test_server:url(S1, Goto),
    {ok, 200, _, Body} = hackney:request(get, URL, [{<<"Host">>, ?VHOST}], <<>>,
                                         [{follow_redirect, true}, with_body
                                          | hackney_h3_test_server:hackney_opts()]),
    assert_authority(h3_netloc(S2), parse_headers(Body)).

h3_direct_redirect(S1, S2) ->
    Goto = goto_path(hackney_h3_test_server:url(S2, <<"/headers">>)),
    URL = hackney_h3_test_server:url(S1, Goto),
    {ok, 200, _, Body} = hackney_h3:request(get, URL, [{<<"Host">>, ?VHOST}], <<>>,
                                            maps:put(follow_redirect, true,
                                                     hackney_h3_test_server:h3_opts())),
    assert_authority(h3_netloc(S2), parse_headers(Body)).

h3_get(Server, Path, Headers) ->
    URL = hackney_h3_test_server:url(Server, Path),
    {ok, 200, _, Body} = hackney:request(get, URL, Headers, <<>>,
                                         [with_body | hackney_h3_test_server:hackney_opts()]),
    parse_headers(Body).

h3_netloc(Server) ->
    iolist_to_binary(["127.0.0.1:", integer_to_list(hackney_h3_test_server:port(Server))]).

goto_path(Target) ->
    <<"/goto?", (uri_string:quote(Target))/binary>>.

parse_headers(Body) ->
    [list_to_tuple(binary:split(Line, <<": ">>))
     || Line <- binary:split(Body, <<"\n">>, [global, trim_all])].
