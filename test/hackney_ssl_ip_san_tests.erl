%%% #1079: an https:// request to an IP literal host failed verification when
%%% the certificate names the address in a subjectAltName iPAddress entry,
%%% the standard form (RFC 9110 section 4.3.4, RFC 9525 section 6.4). The
%%% hostname check compared the host with dNSName entries and the subject CN
%%% only. An IP host is now compared with the iPAddress entries first.
-module(hackney_ssl_ip_san_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("public_key/include/public_key.hrl").

-define(KEY, {namedCurve, ?secp256r1}).
-define(V4, {127, 0, 0, 1}).
-define(V6, {0, 0, 0, 0, 0, 0, 0, 1}).

ip_san_test_() ->
    {setup,
     fun() ->
         {ok, _} = application:ensure_all_started(hackney),
         public_key:pkix_test_root_cert("hackney ip san root",
                                        [{key, ?KEY}, {digest, sha256}])
     end,
     fun(_) -> ok end,
     fun(Root) ->
         [{"IP and DNS entries: the IP host matches",
           ?_assertMatch({ok, 200, _, _},
                         get(Root, ?V4, "127.0.0.1",
                             issue(Root, "server", [{iPAddress, <<127, 0, 0, 1>>},
                                                    {dNSName, "localhost"}])))},
          {"only an IP entry, CN another name: the IP host matches",
           ?_assertMatch({ok, 200, _, _},
                         get(Root, ?V4, "127.0.0.1",
                             issue(Root, "server", [{iPAddress, <<127, 0, 0, 1>>}])))},
          {"IPv6 entry: the IPv6 host matches",
           ?_assertMatch({ok, 200, _, _},
                         get(Root, ?V6, "[::1]",
                             issue(Root, "server",
                                   [{iPAddress, <<0:120, 1>>}])))},
          {"another address only: refused",
           ?_assertMatch({error, _},
                         get(Root, ?V4, "127.0.0.1",
                             issue(Root, "server", [{iPAddress, <<127, 0, 0, 2>>}])))},
          {"only a DNS entry: the IP host is refused",
           ?_assertMatch({error, _},
                         get(Root, ?V4, "127.0.0.1",
                             issue(Root, "localhost", [{dNSName, "localhost"}])))},
          {"IP entry and the address as CN, the form that worked before: still accepted",
           ?_assertMatch({ok, 200, _, _},
                         get(Root, ?V4, "127.0.0.1",
                             issue(Root, "127.0.0.1", [{iPAddress, <<127, 0, 0, 1>>}])))},
          {"the default-config check accepts an IP entry too",
           ?_assert(default_check_accepts(
                      issue(Root, "server", [{iPAddress, <<127, 0, 0, 1>>}])))}]
     end}.

%% Serve Config on Ip and request it by HostInUrl, trusting the test root.
get(#{cert := RootDer}, Ip, HostInUrl, Config) ->
    {L, Port} = server(Ip, Config),
    try
        Url = "https://" ++ HostInUrl ++ ":" ++ integer_to_list(Port) ++ "/",
        hackney:request(get, Url, [], <<>>,
                        [{pool, false}, with_body, {recv_timeout, 5000},
                         {ssl_options, [{cacerts, [RootDer]}]}])
    after
        ssl:close(L)
    end.

%% The verify fun the default TLS config uses, on the leaf alone.
default_check_accepts(Config) ->
    Opts = hackney_ssl:check_hostname_opts("127.0.0.1"),
    {VerifyFun, State} = proplists:get_value(verify_fun, Opts),
    Cert = public_key:pkix_decode_cert(proplists:get_value(cert, Config), otp),
    element(1, VerifyFun(Cert, valid_peer, State)) =:= valid.

%% Certificates

%% A server certificate signed by Root with this CN and subjectAltName
%% entries.
issue(#{cert := RootDer, key := RootKey}, CN, SAN) ->
    #'OTPCertificate'{tbsCertificate = #'OTPTBSCertificate'{subject = Issuer}} =
        public_key:pkix_decode_cert(RootDer, otp),
    Key = public_key:generate_key(?KEY),
    #'ECPrivateKey'{publicKey = Pub} = Key,
    Exts = [#'Extension'{extnID = ?'id-ce-subjectAltName',
                         critical = false, extnValue = SAN}],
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
             extensions = Exts},
    Der = public_key:pkix_sign(TBS, RootKey),
    [{cert, Der}, {key, {'ECPrivateKey', public_key:der_encode('ECPrivateKey', Key)}}].

%% Server

server(Ip, Config) ->
    Family = case tuple_size(Ip) of 4 -> inet; 8 -> inet6 end,
    {ok, L} = ssl:listen(0, [Family, binary, {active, false}, {reuseaddr, true},
                             {ip, Ip},
                             {cert, proplists:get_value(cert, Config)},
                             {key, proplists:get_value(key, Config)}]),
    {ok, {_, Port}} = ssl:sockname(L),
    _ = spawn(fun() -> accept(L) end),
    {L, Port}.

accept(L) ->
    case ssl:transport_accept(L, 5000) of
        {ok, T} ->
            case ssl:handshake(T, 5000) of
                {ok, S} ->
                    case ssl:recv(S, 0, 5000) of
                        {ok, _Req} ->
                            ssl:send(S, <<"HTTP/1.1 200 OK\r\nContent-Length: 2\r\n"
                                          "Connection: close\r\n\r\nok">>);
                        _ ->
                            ok
                    end,
                    ssl:close(S);
                _ ->
                    ok
            end;
        _ ->
            ok
    end.
