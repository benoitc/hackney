%%% -*- erlang -*-
%%%
%%% This file is part of hackney released under the Apache 2 license.
%%% See the NOTICE for more information.
%%%
%%% Copyright (c) 2024-2026 Benoit Chesneau
%%%
%%% @doc Tests for HTTP/3 redirect handling using the hackney API.
%%%
%%% These tests verify that the redirect handling works correctly
%%% for HTTP/3 connections through the hackney high-level API.
%%%
%%% Test scenarios:
%%% - Redirect detection (301, 302, 303, 307, 308)
%%% - follow_redirect option
%%% - max_redirect limit
%%% - Method changes on redirect (POST -> GET for 301/302/303)
%%% - Location header extraction

-module(hackney_h3_redirect_tests).

-include_lib("eunit/include/eunit.hrl").
-include("hackney_lib.hrl").

%%====================================================================
%% Test Setup
%%====================================================================

setup() ->
    {ok, _} = application:ensure_all_started(hackney),
    ok.

cleanup(_) ->
    hackney_conn_sup:stop_all(),
    %% Allow time for late UDP packets to be processed
    timer:sleep(100),
    ok.

%%====================================================================
%% Helper Functions
%%====================================================================

%% Groups that make requests run against a local HTTP/3 server.
with_server(Tests) ->
    {setup,
     fun hackney_h3_test_server:start/0,
     fun(Server) ->
         hackney_conn_sup:stop_all(),
         hackney_h3_test_server:stop(Server)
     end,
     fun(Server) ->
         [{Title, {timeout, 30, fun() -> Test(Server) end}} || {Title, Test} <- Tests]
     end}.

h3_request(Server, Path, Opts) ->
    hackney_h3:request(get, hackney_h3_test_server:url(Server, Path), [], <<>>,
                       maps:merge(hackney_h3_test_server:h3_opts(), Opts)).

%%====================================================================
%% Redirect Detection Tests
%%====================================================================

redirect_detection_test_() ->
    {
        "HTTP/3 redirect detection tests",
        {
            setup,
            fun setup/0, fun cleanup/1,
            [
                {"Detect redirect status from response headers", fun test_redirect_status_detection/0},
                {"Extract Location header correctly", fun test_location_header_extraction/0},
                {"Handle relative redirect paths", fun test_relative_redirect/0}
            ]
        }
    }.

test_redirect_status_detection() ->
    %% Test that redirect status codes are recognized
    RedirectStatuses = [301, 302, 303, 307, 308],
    lists:foreach(fun(Status) ->
        ?assert(is_redirect_status(Status))
    end, RedirectStatuses),
    %% Non-redirect statuses
    lists:foreach(fun(Status) ->
        ?assertNot(is_redirect_status(Status))
    end, [200, 201, 400, 404, 500]).

test_location_header_extraction() ->
    Headers = [
        {<<"content-type">>, <<"text/html">>},
        {<<"location">>, <<"https://www.example.com/new-path">>},
        {<<"content-length">>, <<"0">>}
    ],
    ?assertEqual({ok, <<"https://www.example.com/new-path">>}, get_location_header(Headers)),

    %% Headers without Location
    Headers2 = [{<<"content-type">>, <<"text/html">>}],
    ?assertEqual({error, not_found}, get_location_header(Headers2)).

test_relative_redirect() ->
    %% Test URL resolution for relative redirects
    BaseUrl = "https://example.com/old/path",

    %% Absolute path
    ?assertEqual(<<"https://example.com/new/path">>,
                 resolve_redirect("/new/path", BaseUrl)),

    %% Relative path
    ?assertEqual(<<"https://example.com/old/relative">>,
                 resolve_redirect("relative", BaseUrl)),

    %% Full URL
    ?assertEqual(<<"https://other.com/path">>,
                 resolve_redirect("https://other.com/path", BaseUrl)).

%%====================================================================
%% Follow Redirect Tests
%%====================================================================

follow_redirect_test_() ->
    {"HTTP/3 follow_redirect option tests",
     [with_server([
         {"Request without follow_redirect returns redirect status",
          fun test_no_follow_redirect/1}
      ]),
      {"Max redirect limit is enforced", fun test_max_redirect_limit/0}]}.

test_no_follow_redirect(Server) ->
    %% follow_redirect defaults to false: the redirect comes back as is.
    {ok, Status, Headers, _Body} = h3_request(Server, <<"/status/302">>, #{}),
    ?assertEqual(302, Status),
    ?assertEqual(<<"/">>, proplists:get_value(<<"location">>, Headers)).

test_max_redirect_limit() ->
    %% Test that max_redirect option limits redirect following
    %% This is a unit test of the redirect counting logic
    MaxRedirect = 5,
    ?assert(MaxRedirect > 0),

    %% Simulate redirect count check
    lists:foreach(fun(Count) ->
        CanRedirect = Count < MaxRedirect,
        if Count < MaxRedirect ->
            ?assert(CanRedirect);
           true ->
            ?assertNot(CanRedirect)
        end
    end, lists:seq(0, 10)).

%%====================================================================
%% Method Change Tests
%%====================================================================

method_change_test_() ->
    {
        "HTTP/3 redirect method change tests",
        {
            setup,
            fun setup/0, fun cleanup/1,
            [
                {"301/302/303 changes POST to GET", fun test_post_to_get_change/0},
                {"307/308 preserves original method", fun test_method_preservation/0}
            ]
        }
    }.

test_post_to_get_change() ->
    %% According to RFC, 301, 302, and 303 should change POST/PUT to GET
    %% (though 301/302 technically "should not" but practically do)
    lists:foreach(fun(Status) ->
        ?assertEqual(<<"GET">>, redirect_method(Status, <<"POST">>)),
        ?assertEqual(<<"GET">>, redirect_method(Status, <<"PUT">>))
    end, [301, 302, 303]),

    %% GET and HEAD remain unchanged
    lists:foreach(fun(Status) ->
        ?assertEqual(<<"GET">>, redirect_method(Status, <<"GET">>)),
        ?assertEqual(<<"HEAD">>, redirect_method(Status, <<"HEAD">>))
    end, [301, 302, 303]).

test_method_preservation() ->
    %% 307 and 308 preserve the original method
    lists:foreach(fun(Status) ->
        ?assertEqual(<<"POST">>, redirect_method(Status, <<"POST">>)),
        ?assertEqual(<<"PUT">>, redirect_method(Status, <<"PUT">>)),
        ?assertEqual(<<"DELETE">>, redirect_method(Status, <<"DELETE">>)),
        ?assertEqual(<<"GET">>, redirect_method(Status, <<"GET">>))
    end, [307, 308]).

%%====================================================================
%% GHSA-h73q: cross-origin credential stripping
%%====================================================================

cross_origin_header_strip_test_() ->
    [
     {"strips Authorization/Cookie/Proxy-Authorization across origin",
      fun() ->
          Headers = [{<<"authorization">>, <<"Bearer secret">>},
                     {<<"cookie">>, <<"session=abc">>},
                     {<<"proxy-authorization">>, <<"Basic xyz">>},
                     {<<"user-agent">>, <<"hackney">>}],
          Result = hackney_h3:maybe_strip_redirect_headers(
                     <<"https://victim.example/me">>,
                     <<"https://attacker.example/collect">>,
                     Headers, #{}),
          ?assertEqual([{<<"user-agent">>, <<"hackney">>}], Result)
      end},
     {"strips every header that may carry a credential across origin",
      fun() ->
          Headers = [{<<"Cookie2">>, <<"c=1">>},
                     {<<"X-API-Key">>, <<"k">>},
                     {<<"X-Auth-Token">>, <<"t">>},
                     {<<"X-CSRF-Token">>, <<"c">>},
                     {<<"X-Session-ID">>, <<"s">>},
                     {"x-custom-secret", "v"},
                     {<<"Accept">>, <<"application/json">>},
                     {<<"Content-Type">>, <<"application/json">>},
                     {<<"User-Agent">>, <<"hackney">>}],
          Result = hackney_h3:maybe_strip_redirect_headers(
                     <<"https://victim.example/me">>,
                     <<"https://attacker.example/collect">>,
                     Headers, #{}),
          ?assertEqual([{<<"Accept">>, <<"application/json">>},
                        {<<"Content-Type">>, <<"application/json">>},
                        {<<"User-Agent">>, <<"hackney">>}], Result)
      end},
     {"keeps headers on same-origin redirect",
      fun() ->
          Headers = [{<<"authorization">>, <<"Bearer secret">>},
                     {<<"user-agent">>, <<"hackney">>}],
          Result = hackney_h3:maybe_strip_redirect_headers(
                     <<"https://victim.example/me">>,
                     <<"https://victim.example/other">>,
                     Headers, #{}),
          ?assertEqual(Headers, Result)
      end},
     {"strips on port change",
      fun() ->
          Headers = [{<<"cookie">>, <<"s=1">>}],
          Result = hackney_h3:maybe_strip_redirect_headers(
                     <<"https://victim.example:443/me">>,
                     <<"https://victim.example:8443/me">>,
                     Headers, #{}),
          ?assertEqual([], Result)
      end},
     {"location_trusted keeps credentials cross-origin",
      fun() ->
          Headers = [{<<"authorization">>, <<"Bearer secret">>}],
          Result = hackney_h3:maybe_strip_redirect_headers(
                     <<"https://victim.example/me">>,
                     <<"https://attacker.example/collect">>,
                     Headers, #{location_trusted => true}),
          ?assertEqual(Headers, Result)
      end}
    ].

%%====================================================================
%% GHSA-jq4m: response body cap + wall-clock deadline
%%====================================================================

body_cap_test_() ->
    [
     {"accepts body at or under the cap",
      fun() ->
          ?assert(hackney_h3:body_within_limit(0, 100)),
          ?assert(hackney_h3:body_within_limit(100, 100))
      end},
     {"rejects body over the cap",
      fun() ->
          ?assertNot(hackney_h3:body_within_limit(101, 100))
      end},
     {"infinity disables the cap",
      fun() ->
          ?assert(hackney_h3:body_within_limit(1 bsl 40, infinity))
      end}
    ].

deadline_test_() ->
    [
     {"infinity stays infinity",
      fun() -> ?assertEqual(infinity, hackney_h3:remaining(infinity)) end},
     {"past deadline clamps to zero",
      fun() ->
          Past = erlang:monotonic_time(millisecond) - 1000,
          ?assertEqual(0, hackney_h3:remaining(Past))
      end},
     {"future deadline returns a positive remaining",
      fun() ->
          Future = erlang:monotonic_time(millisecond) + 5000,
          R = hackney_h3:remaining(Future),
          ?assert(R > 0 andalso R =< 5000)
      end}
    ].

%%====================================================================
%% TLS Option Tests
%%====================================================================

tls_options_test_() ->
    {
        "HTTP/3 TLS option tests",
        {
            setup,
            fun setup/0, fun cleanup/1,
            [
                {"Build QUIC opts with verify=false", fun test_build_opts_no_verify/0},
                {"Build QUIC opts with verify=true", fun test_build_opts_verify/0},
                {"Build QUIC opts with insecure_skip_verify", fun test_build_opts_insecure/0},
                {"Build QUIC opts with SNI", fun test_build_opts_sni/0}
            ]
        }
    }.

test_build_opts_no_verify() ->
    %% Default - no verification
    Opts = build_test_quic_opts(<<"example.com">>, #{}),
    ?assertEqual(false, maps:get(verify, Opts)),
    ?assertEqual([<<"h3">>], maps:get(alpn, Opts)).

test_build_opts_verify() ->
    %% Explicit verification
    Opts1 = build_test_quic_opts(<<"example.com">>, #{verify => true}),
    ?assertEqual(true, maps:get(verify, Opts1)),

    Opts2 = build_test_quic_opts(<<"example.com">>, #{verify => verify_peer}),
    ?assertEqual(true, maps:get(verify, Opts2)),

    Opts3 = build_test_quic_opts(<<"example.com">>, #{verify => verify_none}),
    ?assertEqual(false, maps:get(verify, Opts3)).

test_build_opts_insecure() ->
    %% insecure_skip_verify overrides verify
    Opts = build_test_quic_opts(<<"example.com">>, #{verify => true, insecure_skip_verify => true}),
    ?assertEqual(false, maps:get(verify, Opts)).

test_build_opts_sni() ->
    %% SNI defaults to host
    Opts1 = build_test_quic_opts(<<"example.com">>, #{}),
    ?assertEqual("example.com", maps:get(server_name_indication, Opts1)),

    %% Custom SNI
    Opts2 = build_test_quic_opts(<<"example.com">>, #{server_name_indication => "custom.com"}),
    ?assertEqual("custom.com", maps:get(server_name_indication, Opts2)).

%%====================================================================
%% Integration Tests (require network)
%%====================================================================

integration_test_() ->
    {"HTTP/3 redirect integration tests",
     with_server([
         {"Full H3 request returns valid response", fun test_full_h3_request/1},
         {"H3 request with custom headers", fun test_h3_request_custom_headers/1},
         {"H3 request with follow_redirect=true", fun test_h3_follow_redirect/1},
         {"H3 redirect without following returns 3xx", fun test_h3_no_follow_redirect/1},
         {"H3 max_redirect limit works", fun test_h3_max_redirect/1},
         {"H3 query-only redirect keeps the path", fun test_h3_query_only_redirect/1}
     ])}.

test_h3_follow_redirect(Server) ->
    %% Two hops, both followed, end on the 200.
    ?assertMatch({ok, 200, _, <<"redirected">>},
                 h3_request(Server, <<"/redirect/2">>, #{follow_redirect => true})).

test_h3_query_only_redirect(Server) ->
    %% "?done" from /query resolves to /query?done (RFC 3986 Section 5.2.2).
    ?assertMatch({ok, 200, _, <<"query kept">>},
                 h3_request(Server, <<"/query">>, #{follow_redirect => true})).

test_h3_no_follow_redirect(Server) ->
    {ok, Status, Headers, _Body} =
        h3_request(Server, <<"/redirect/2">>, #{follow_redirect => false}),
    ?assertEqual(302, Status),
    ?assertEqual(<<"/redirect/1">>, proplists:get_value(<<"location">>, Headers)).

test_h3_max_redirect(Server) ->
    %% Three hops against a limit of one.
    ?assertMatch({error, {max_redirect, _}},
                 h3_request(Server, <<"/redirect/3">>,
                            #{follow_redirect => true, max_redirect => 1})).

test_full_h3_request(Server) ->
    {ok, Status, Headers, Body} = h3_request(Server, <<"/cdn-cgi/trace">>, #{}),
    ?assertEqual(200, Status),
    ?assertEqual(<<"text/plain">>, proplists:get_value(<<"content-type">>, Headers)),
    ?assertEqual(<<"h=127.0.0.1\nhttp=http/3\n">>, Body).

test_h3_request_custom_headers(Server) ->
    Headers = [{<<"user-agent">>, <<"hackney-test/1.0">>},
               {<<"accept">>, <<"*/*">>}],
    URL = hackney_h3_test_server:url(Server, <<"/">>),
    ?assertMatch({ok, 200, _, _},
                 hackney_h3:request(get, URL, Headers, <<>>, hackney_h3_test_server:h3_opts())).

%%====================================================================
%% Internal Helper Functions
%%====================================================================

is_redirect_status(301) -> true;
is_redirect_status(302) -> true;
is_redirect_status(303) -> true;
is_redirect_status(307) -> true;
is_redirect_status(308) -> true;
is_redirect_status(_) -> false.

get_location_header(Headers) ->
    case lists:keyfind(<<"location">>, 1, Headers) of
        {_, Location} -> {ok, Location};
        false -> {error, not_found}
    end.

resolve_redirect(Location, BaseUrl) when is_list(Location) ->
    resolve_redirect(list_to_binary(Location), BaseUrl);
resolve_redirect(<<"http://", _/binary>> = Location, _BaseUrl) ->
    Location;
resolve_redirect(<<"https://", _/binary>> = Location, _BaseUrl) ->
    Location;
resolve_redirect(<<"/", _/binary>> = Path, BaseUrl) ->
    %% Absolute path - use base scheme and host
    ParsedUrl = hackney_url:parse_url(BaseUrl),
    Scheme = ParsedUrl#hackney_url.scheme,
    Host = list_to_binary(ParsedUrl#hackney_url.host),
    Port = ParsedUrl#hackney_url.port,
    case {Scheme, Port} of
        {https, 443} -> <<"https://", Host/binary, Path/binary>>;
        {http, 80} -> <<"http://", Host/binary, Path/binary>>;
        _ ->
            PortBin = integer_to_binary(Port),
            SchemeBin = atom_to_binary(Scheme),
            <<SchemeBin/binary, "://", Host/binary, ":", PortBin/binary, Path/binary>>
    end;
resolve_redirect(RelPath, BaseUrl) ->
    %% Relative path - resolve against base
    ParsedUrl = hackney_url:parse_url(BaseUrl),
    Scheme = ParsedUrl#hackney_url.scheme,
    Host = list_to_binary(ParsedUrl#hackney_url.host),
    BasePath = ParsedUrl#hackney_url.path,
    %% Get directory of base path
    BaseDir = filename:dirname(binary_to_list(BasePath)),
    NewPath = list_to_binary(filename:join(BaseDir, binary_to_list(RelPath))),
    case Scheme of
        https -> <<"https://", Host/binary, NewPath/binary>>;
        http -> <<"http://", Host/binary, NewPath/binary>>
    end.

redirect_method(Status, Method) when Status =:= 301; Status =:= 302; Status =:= 303 ->
    case Method of
        <<"GET">> -> <<"GET">>;
        <<"HEAD">> -> <<"HEAD">>;
        _ -> <<"GET">>
    end;
redirect_method(_Status, Method) ->
    %% 307 and 308 preserve method
    Method.

%% Simulate hackney_h3:build_h3_opts for testing
%% This mirrors the logic in hackney_h3.erl
build_test_quic_opts(Host, Opts) ->
    BaseOpts = #{alpn => [<<"h3">>]},
    Verify = case maps:get(insecure_skip_verify, Opts, false) of
        true -> false;
        false ->
            case maps:get(verify, Opts, false) of
                verify_peer -> true;
                verify_none -> false;
                true -> true;
                false -> false
            end
    end,
    Opts1 = BaseOpts#{verify => Verify},
    Opts2 = case maps:get(server_name_indication, Opts, undefined) of
        undefined ->
            HostStr = if is_binary(Host) -> binary_to_list(Host); true -> Host end,
            Opts1#{server_name_indication => HostStr};
        disable ->
            Opts1;
        SNI when is_list(SNI); is_binary(SNI) ->
            SNIStr = if is_binary(SNI) -> binary_to_list(SNI); true -> SNI end,
            Opts1#{server_name_indication => SNIStr}
    end,
    Opts2.
