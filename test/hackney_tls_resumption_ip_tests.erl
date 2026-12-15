%%% GHSA-5577-x5fw-pp55: on the default TLS config, an https:// request to an
%%% IP literal sends no SNI. OTP's client ticket store binds tickets to the
%%% SNI only, so without one it offered a ticket issued by any server, and a
%%% resumed TLS 1.3 handshake carries no certificate: the check of the
%%% certificate against the IP address never ran. An IP literal host now
%%% always does a full handshake.
%%%
%%% Two servers on 127.0.0.1, both trusted through a test CA that stands in
%%% for certifi: `origin' holds a certificate for IP 127.0.0.1 only,
%%% `other' one for "localhost" only. After talking to `other' by name, a
%%% request to https://127.0.0.1:<other's port> must fail verification.
-module(hackney_tls_resumption_ip_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("public_key/include/public_key.hrl").

-define(KEY, {namedCurve, ?secp256r1}).

resumption_ip_test_() ->
    {setup,
     fun setup/0,
     fun cleanup/1,
     fun(Ctx) ->
         [{timeout, 60, {"an IP literal host is not resumed with another server's ticket",
                         fun() -> ip_host_not_resumed(Ctx) end}},
          {"no automatic tickets without a server name",
           fun no_tickets_without_sni/0}]
     end}.

no_tickets_without_sni() ->
    Tickets = fun(Host) ->
                  proplists:get_value(session_tickets,
                                      hackney_ssl:effective_opts(Host, [], []))
              end,
    ?assertEqual(undefined, Tickets("127.0.0.1")),
    ?assertEqual(undefined, Tickets("::1")),
    ?assertEqual(auto, Tickets("example.com")).

ip_host_not_resumed(#{origin := OriginPort, other := OtherPort}) ->
    Opts = [{pool, false}, with_body, {recv_timeout, 5000}],
    Get = fun(Url) -> hackney:request(get, Url, [], <<>>, Opts) end,
    %% Tickets from `other', reached by its own name: the oldest in the store.
    [?assertMatch({ok, 200, _, <<"other">>},
                  Get(url("localhost", OtherPort))) || _ <- [1, 2, 3]],
    %% A full handshake with the real IP origin, which lets later
    %% connections to 127.0.0.1 try resumption.
    ?assertMatch({ok, 200, _, <<"origin">>}, Get(url("127.0.0.1", OriginPort))),
    %% `other' has no certificate for 127.0.0.1: every attempt must fail.
    [?assertMatch({error, _}, Get(url("127.0.0.1", OtherPort))) || _ <- [1, 2, 3]].

%% Setup

setup() ->
    {ok, _} = application:ensure_all_started(hackney),
    Root = public_key:pkix_test_root_cert("hackney test root",
                                          [{key, ?KEY}, {digest, sha256}]),
    %% As in the report: subject CN 127.0.0.1, subjectAltName IP only.
    Origin = issue(Root, "127.0.0.1", [{iPAddress, <<127, 0, 0, 1>>}]),
    Other = issue(Root, "localhost", [{dNSName, "localhost"}]),
    Saved = use_test_certifi([maps:get(cert, Root)]),
    {OriginL, OriginPort} = server(Origin, <<"origin">>),
    {OtherL, OtherPort} = server(Other, <<"other">>),
    #{origin => OriginPort, other => OtherPort,
      listeners => [OriginL, OtherL], certifi => Saved}.

cleanup(#{listeners := Ls, certifi := Saved}) ->
    [ssl:close(L) || L <- Ls],
    restore_certifi(Saved),
    ok.

%% A server certificate signed by Root, with this CN and subjectAltName.
issue(#{cert := RootDer, key := RootKey}, CN, SAN) ->
    #'OTPCertificate'{tbsCertificate = #'OTPTBSCertificate'{subject = Issuer}} =
        public_key:pkix_decode_cert(RootDer, otp),
    Key = public_key:generate_key(?KEY),
    #'ECPrivateKey'{publicKey = Pub} = Key,
    TBS = #'OTPTBSCertificate'{
             version = v3,
             serialNumber = erlang:unique_integer([positive]),
             signature = #'SignatureAlgorithm'{algorithm = ?'ecdsa-with-SHA256',
                                               parameters = asn1_NOVALUE},
             issuer = Issuer,
             validity = #'Validity'{notBefore = {utcTime, "250101000000Z"},
                                    notAfter = {utcTime, "491231000000Z"}},
             subject = {rdnSequence,
                        [[#'AttributeTypeAndValue'{type = ?'id-at-commonName',
                                                   value = {printableString, CN}}]]},
             subjectPublicKeyInfo =
                 #'OTPSubjectPublicKeyInfo'{
                    algorithm = #'PublicKeyAlgorithm'{algorithm = ?'id-ecPublicKey',
                                                      parameters = ?KEY},
                    subjectPublicKey = #'ECPoint'{point = Pub}},
             extensions = [#'Extension'{extnID = ?'id-ce-subjectAltName',
                                        critical = false, extnValue = SAN}]},
    Der = public_key:pkix_sign(TBS, RootKey),
    [{cert, Der}, {key, {'ECPrivateKey', public_key:der_encode('ECPrivateKey', Key)}}].

server(Config, Body) ->
    {ok, L} = ssl:listen(0, [binary, {active, false}, {reuseaddr, true},
                             {ip, {127, 0, 0, 1}},
                             {cert, proplists:get_value(cert, Config)},
                             {key, proplists:get_value(key, Config)},
                             {versions, ['tlsv1.3']},
                             {session_tickets, stateless}]),
    {ok, {_, Port}} = ssl:sockname(L),
    _ = spawn(fun() -> accept_loop(L, Body) end),
    {L, Port}.

accept_loop(L, Body) ->
    case ssl:transport_accept(L) of
        {ok, T} ->
            _ = spawn(fun() -> serve(T, Body) end),
            accept_loop(L, Body);
        {error, _} ->
            ok
    end.

serve(T, Body) ->
    case ssl:handshake(T, 5000) of
        {ok, S} ->
            case ssl:recv(S, 0, 5000) of
                {ok, _Req} ->
                    ssl:send(S, [<<"HTTP/1.1 200 OK\r\nConnection: close\r\nContent-Length: ">>,
                                 integer_to_binary(byte_size(Body)), <<"\r\n\r\n">>, Body]),
                    %% Stay up long enough for the client to read the tickets.
                    receive after 200 -> ok end;
                _ ->
                    ok
            end,
            ssl:close(S);
        _ ->
            ok
    end.

url(Host, Port) ->
    "https://" ++ Host ++ ":" ++ integer_to_list(Port) ++ "/".

%% The default TLS config trusts certifi:cacerts/0. Swap in a certifi that
%% returns the test roots, and put the real one back afterwards.
use_test_certifi(CACerts) ->
    {certifi, Bin, File} = code:get_object_code(certifi),
    Forms = [{attribute, 1, module, certifi},
             {attribute, 1, export, [{cacerts, 0}, {cacertfile, 0}]},
             {function, 1, cacerts, 0,
              [{clause, 1, [], [], [erl_parse:abstract(CACerts)]}]},
             {function, 1, cacertfile, 0,
              [{clause, 1, [], [], [erl_parse:abstract("")]}]}],
    {ok, certifi, Fake} = compile:forms(Forms),
    _ = code:purge(certifi),
    {module, certifi} = code:load_binary(certifi, "certifi_test", Fake),
    {Bin, File}.

restore_certifi({Bin, File}) ->
    _ = code:purge(certifi),
    {module, certifi} = code:load_binary(certifi, File, Bin),
    _ = code:purge(certifi),
    ok.
