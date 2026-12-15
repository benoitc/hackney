%%% GHSA-mhr6-xm65-gj7v: hackney started HTTP/2 connections with no limit on
%%% the decoded header list. A header block that adds one Alt-Svc field to
%%% the HPACK dynamic table and refers to it again and again decodes to
%%% megabytes from a few kilobytes, and every Alt-Svc value was then joined
%%% and parsed. Connections now send and enforce a 1 MiB
%%% SETTINGS_MAX_HEADER_LIST_SIZE (RFC 9113 section 6.5.2).
-module(hackney_h2_header_list_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PREFACE, <<"PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n">>).
%% One Alt-Svc value of 3,970 bytes, advertising HTTP/3 first. With its name
%% and the 32-byte overhead it fits the 4,096-byte default HPACK table.
-define(VALUE, iolist_to_binary([<<"h3=\":4433\"">>,
                                 lists:duplicate(360, <<", h2=\":443\"">>)])).

header_list_test_() ->
    {setup,
     fun() -> {ok, _} = application:ensure_all_started(hackney), ok end,
     fun(_) -> ok end,
     [{timeout, 60, {"a header list past 1 MiB fails the request",
                     fun header_list_over_limit_fails/0}},
      {timeout, 60, {"a header list under the limit is read and Alt-Svc recorded",
                     fun header_list_under_limit_works/0}}]}.

%% 400 references to a 4 KB field: about 1.6 MB of decoded headers from a
%% header block of about 4.4 KB.
header_list_over_limit_fails() ->
    {Server, Url} = start_server(400),
    try
        %% h2 resets the stream: the response is past the advertised limit.
        ?assertEqual({error, {stream_error, protocol_error}},
                     hackney:request(get, Url, [], <<>>, opts()))
    after
        exit(Server, kill)
    end.

header_list_under_limit_works() ->
    {Server, Url} = start_server(10),
    try
        ?assertMatch({ok, 200, _, <<"ok">>}, hackney:request(get, Url, [], <<>>, opts())),
        #{port := Port} = uri_string:parse(Url),
        ?assertEqual({ok, h3, 4433}, hackney_altsvc:lookup(<<"localhost">>, Port))
    after
        exit(Server, kill)
    end.

opts() ->
    [{pool, false}, with_body, {recv_timeout, 5000}, {protocols, [http2]},
     {ssl_options, [{insecure, true}, {verify, verify_none}]}].

%% Server

start_server(Refs) ->
    {ok, L} = ssl:listen(0, [{certfile, filename:join(cert_dir(), "server.pem")},
                             {keyfile, filename:join(cert_dir(), "server.key")},
                             {alpn_preferred_protocols, [<<"h2">>]},
                             {versions, ['tlsv1.2', 'tlsv1.3']},
                             {active, false}, {mode, binary}, {reuseaddr, true}]),
    {ok, {_, Port}} = ssl:sockname(L),
    Pid = spawn(fun() -> accept_loop(L, Refs) end),
    ok = ssl:controlling_process(L, Pid),
    {Pid, iolist_to_binary(["https://localhost:", integer_to_list(Port), "/"])}.

accept_loop(L, Refs) ->
    case ssl:transport_accept(L, 30000) of
        {ok, T} ->
            C = spawn(fun() -> receive go -> serve(T, Refs) end end),
            _ = ssl:controlling_process(T, C),
            C ! go,
            accept_loop(L, Refs);
        _ ->
            ok
    end.

serve(T, Refs) ->
    {ok, S} = ssl:handshake(T, 5000),
    {ok, Rest} = recv_preface(S, <<>>),
    ok = ssl:send(S, h2_frame:encode(h2_frame:settings([]))),
    loop(S, Rest, Refs).

recv_preface(S, Acc) when byte_size(Acc) < 24 ->
    {ok, Data} = ssl:recv(S, 0, 5000),
    recv_preface(S, <<Acc/binary, Data/binary>>);
recv_preface(_S, <<Preface:24/binary, Rest/binary>>) when Preface =:= ?PREFACE ->
    {ok, Rest}.

loop(S, Buf, Refs) ->
    case h2_frame:decode(Buf) of
        {ok, {settings, _}, Rest} ->
            ok = ssl:send(S, h2_frame:encode(h2_frame:settings_ack())),
            loop(S, Rest, Refs);
        {ok, {headers, Sid, _Block, _EndStream, _EndHeaders}, Rest} ->
            ok = ssl:send(S, response(Sid, Refs)),
            loop(S, Rest, Refs);
        {ok, _Other, Rest} ->
            loop(S, Rest, Refs);
        {error, _, Rest} ->
            loop(S, Rest, Refs);
        _More ->
            case ssl:recv(S, 0, 10000) of
                {ok, Data} -> loop(S, <<Buf/binary, Data/binary>>, Refs);
                _ -> ok
            end
    end.

%% :status 200 (static index 8), one alt-svc literal added to the dynamic
%% table (it becomes index 62), then Refs indexed references to it, split
%% into HEADERS and CONTINUATION frames; then a DATA frame "ok".
response(Sid, Refs) ->
    Value = ?VALUE,
    Block = iolist_to_binary([16#88, 16#40, 7, <<"alt-svc">>,
                              hpack_int(byte_size(Value), 7), Value,
                              binary:copy(<<16#BE>>, Refs)]),
    [header_frames(Sid, Block, true), frame(0, 1, Sid, <<"ok">>)].

header_frames(Sid, Block, First) when byte_size(Block) =< 16384 ->
    frame(case First of true -> 1; false -> 9 end, 16#4, Sid, Block);
header_frames(Sid, <<Chunk:16384/binary, Rest/binary>>, First) ->
    [frame(case First of true -> 1; false -> 9 end, 0, Sid, Chunk),
     header_frames(Sid, Rest, false)].

frame(Type, Flags, Sid, Payload) ->
    [<<(byte_size(Payload)):24, Type:8, Flags:8, 0:1, Sid:31>>, Payload].

%% RFC 7541 section 5.1, with the H bit 0.
hpack_int(N, Prefix) when N < (1 bsl Prefix) - 1 ->
    <<N:8>>;
hpack_int(N, Prefix) ->
    Max = (1 bsl Prefix) - 1,
    [Max | varint(N - Max)].

varint(N) when N < 128 -> [N];
varint(N) -> [128 + (N band 127) | varint(N bsr 7)].

cert_dir() ->
    filename:join(filename:dirname(code:which(?MODULE)), "certs").
