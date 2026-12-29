# HTTP Guide

This guide covers hackney's HTTP features in depth.

## Request Anatomy

```erlang
hackney:request(Method, URL, Headers, Body, Options) ->
    {ok, StatusCode, RespHeaders, Body} | {error, Reason}
```

Body is always returned directly in the response for consistent behavior across HTTP/1.1, HTTP/2, and HTTP/3.

## Request Bodies

### Binary Body

```erlang
hackney:post(URL,
    [{<<"content-type">>, <<"application/json">>}],
    <<"{\"key\": \"value\"}">>
).
```

hackney sends a body given in full with a `Content-Length`. If you set a
`Transfer-Encoding` header yourself, the body is sent chunked instead, with
chunked as the last coding and no `Content-Length`; a coding list that puts
chunked before another coding fails with
`{error, invalid_transfer_encoding}`.

A method or header name that is empty or holds a space, a tab, a control
byte or, in a header name, a colon is refused before anything is sent, with
`{error, {invalid_method, Method}}` or `{error, {invalid_header_name, Name}}`.
A request with two `Host` headers is refused the same way, with
`{error, {invalid_host, duplicate}}`: servers must reject it (RFC 9112
section 3.2).

### Form-Encoded Body

```erlang
hackney:post(URL, [], {form, [{<<"key">>, <<"value">>}]}).
```

### Multipart Body

Multipart requests are used to upload files and send form data together.

#### Basic File Upload

```erlang
hackney:post(URL, [], {multipart, [
    {<<"field">>, <<"value">>},
    {file, <<"/path/to/file.txt">>}
]}).
```

#### File Upload with Custom Field Name

Use `{file, Path, FieldName, ExtraHeaders}` to specify the form field name:

```erlang
%% Upload file to "attachment" field instead of default "file"
hackney:post(URL, [], {multipart, [
    {file, <<"/path/to/document.pdf">>, <<"attachment">>, []}
]}).
```

#### File Upload with Full Control

For complete control over the Content-Disposition header:

```erlang
Path = <<"/path/to/photo.jpg">>,
FName = hackney_bstr:to_binary(filename:basename(Path)),
Disposition = {<<"form-data">>,
               [{<<"name">>, <<"photo">>},
                {<<"filename">>, FName}]},
hackney:post(URL, [], {multipart, [
    {file, Path, Disposition, []}
]}).
```

#### Mixed File and Text Fields

Combine file uploads with text fields:

```erlang
hackney:post(URL, [], {multipart, [
    {file, <<"/path/to/image.jpg">>, <<"image">>, []},
    {<<"title">>, <<"My Photo">>},
    {<<"description">>, <<"A nice picture">>}
]}).
```

#### Text Fields with Explicit Content-Type

Some servers require explicit content-type for text fields:

```erlang
hackney:post(URL, [], {multipart, [
    {file, <<"/path/to/doc.pdf">>, <<"document">>, []},
    {<<"name">>, <<"Report">>, [{<<"content-type">>, <<"text/plain">>}]}
]}).
```

#### Supported Part Formats

| Format | Description |
|--------|-------------|
| `{file, Path}` | File with auto-generated field name |
| `{file, Path, ExtraHeaders}` | File with extra headers |
| `{file, Path, FieldName, ExtraHeaders}` | File with custom field name |
| `{file, Path, {Disposition, Params}, ExtraHeaders}` | Full control |
| `{Name, Data}` | Text field (Data must be binary) |
| `{Name, Data, ExtraHeaders}` | Text field with headers |
| `{Name, Data, Disposition, ExtraHeaders}` | Text field with full control |

### Streaming Body

```erlang
{ok, Ref} = hackney:post(URL, Headers, stream),
ok = hackney:send_body(Ref, <<"chunk1">>),
ok = hackney:send_body(Ref, <<"chunk2">>),
ok = hackney:finish_send_body(Ref),
{ok, Status, RespHeaders, Ref} = hackney:start_response(Ref).
```

## QUERY Requests

QUERY (RFC 10008) is a safe, idempotent method for read-only operations that
need a request body, for example a structured query too large or too
sensitive for the URL. Use it like a POST: the body travels the same way
over HTTP/1.1, HTTP/2, and HTTP/3.

```erlang
hackney:query(
    URL,
    [{<<"content-type">>, <<"application/json">>}],
    Json,
    Options
).
```

The generic form works too:

```erlang
hackney:request(query, URL, Headers, Body, Options).
```

Every request body format above (binary, form, multipart, streaming) works
with QUERY.

## Response Handling

### Read Full Body

```erlang
%% Body is returned directly
{ok, 200, Headers, Body} = hackney:get(URL).
```

### Automatic Decompression

Hackney can automatically decompress gzip and deflate encoded responses:

```erlang
{ok, 200, Headers, Body} = hackney:get(URL, [], <<>>, [
    {auto_decompress, true}
]).
```

When `auto_decompress` is enabled:
- Adds `Accept-Encoding: gzip, deflate` header to requests
- Automatically decompresses the response body based on `Content-Encoding`
- Supports gzip, deflate, and x-gzip encodings
- Non-compressed responses are returned unchanged
- The decompressed body counts against `max_body_size` (see below)

### Response Body Size Limit

A response body returned whole (`hackney:request/5`, `hackney:body/1`) is
capped at 512 MiB, measured after decompression. Past the cap the request
fails with `{error, body_too_large}` instead of buffering the body in memory.
Set `max_body_size` to change the cap, or `infinity` to disable it; for very
large downloads use the streaming API instead.

```erlang
hackney:get(URL, [], <<>>, [{max_body_size, 10 * 1024 * 1024}]).
```

### Response Header Limits

The header section of an HTTP/1.1 response, trailers included, is capped at
1 MiB and 1000 header fields. Past the size cap the request fails with
`{error, headers_too_large}`; past the count, with
`{error, too_many_headers}`. Set `max_header_size` or `max_headers` to change
them, or `infinity` to disable either. Over HTTP/2 the decoded header list of a
response is limited to 1 MiB for every connection, and a response past it
fails with `{error, {stream_error, protocol_error}}`; over HTTP/3 the limit is
64 KiB.

```erlang
hackney:get(URL, [], <<>>, [{max_header_size, 4 * 1024 * 1024},
                            {max_headers, 5000}]).
```

### Malformed Responses

An HTTP/1.1 response whose framing cannot be trusted fails the request and
closes the connection, so a later request never reads what it left behind.
You get:

| Response | Result |
|----------|--------|
| Status code that is not three digits | `{error, bad_request}` |
| `Content-Length` that is not a plain number (a sign counts), or two different values | `{error, invalid_content_length}` |
| Chunk size followed by anything but whitespace, an extension or the end of the line | `{error, invalid_chunk_size}` |
| Header line without a colon | `{error, invalid_header}` |
| `Transfer-Encoding` with `chunked` applied twice | `{error, invalid_transfer_encoding}` |

A response with both `Transfer-Encoding` and `Content-Length`, or an
HTTP/1.0 response with `Transfer-Encoding`, is still read, but its connection
is not reused. Neither is a connection that receives bytes after a response
is complete.

hackney removes the chunked framing when chunked is the last transfer coding;
another transfer coding, such as `gzip` in `Transfer-Encoding: gzip, chunked`,
is left on the body you receive. A response whose last coding is not chunked
is read until the server closes. A `Transfer-Encoding` or `Content-Length`
written with whitespace before its colon is ignored, as curl does, and logged
as a warning.

### Stream Response Body (Async Mode)

For incremental body streaming, use async mode:

```erlang
{ok, Ref} = hackney:get(URL, [], <<>>, [async]),
stream_loop(Ref).

stream_loop(Ref) ->
    receive
        {hackney_response, Ref, {status, Status, _}} ->
            io:format("Status: ~p~n", [Status]),
            stream_loop(Ref);
        {hackney_response, Ref, {headers, Headers}} ->
            io:format("Headers: ~p~n", [Headers]),
            stream_loop(Ref);
        {hackney_response, Ref, done} ->
            ok;
        {hackney_response, Ref, Chunk} when is_binary(Chunk) ->
            process_chunk(Chunk),
            stream_loop(Ref)
    end.
```

## HTTP/2 Support

Hackney automatically negotiates HTTP/2 for HTTPS connections via ALPN.

Response format is consistent across all protocols - body is always returned directly.

### Automatic HTTP/2

```erlang
%% HTTP/2 used automatically when server supports it
{ok, 200, Headers, Body} = hackney:get(<<"https://nghttp2.org/">>).
```

### Force Protocol

```erlang
%% HTTP/2 only
hackney:get(URL, [], <<>>, [{protocols, [http2]}]).

%% HTTP/1.1 only
hackney:get(URL, [], <<>>, [{protocols, [http1]}]).
```

### Detect Protocol

HTTP/2 responses have lowercase header names:

```erlang
case hd(Headers) of
    {<<"date">>, _} -> http2;
    {<<"Date">>, _} -> http1
end.
```

For details on multiplexing, server push, and architecture, see the [HTTP/2 Guide](http2_guide.md).

## Async Responses

```erlang
{ok, Ref} = hackney:get(URL, [], <<>>, [async]),
receive
    {hackney_response, Ref, {status, Status, _}} -> ok
end,
receive
    {hackney_response, Ref, {headers, Headers}} -> ok
end,
receive
    {hackney_response, Ref, done} -> ok;
    {hackney_response, Ref, Bin} -> ok
end.
```

### Async Once

```erlang
{ok, Ref} = hackney:get(URL, [], <<>>, [{async, once}]),
receive {hackney_response, Ref, Msg} -> ok end,
hackney:stream_next(Ref).  %% Request next message
```

After `done`, a pooled HTTP/1.1 connection goes back to its pool on its own: you do not need to close it. To cancel before `done`, call `hackney:close(Ref)`.

### Stream to Another Process

Use `stream_to` to send async messages to a different process:

```erlang
Receiver = spawn(fun() -> receive_loop() end),
{ok, Ref} = hackney:get(URL, [], <<>>, [
    async,
    {stream_to, Receiver}
]).
```

When `stream_to` is specified:
- The connection is owned by the `stream_to` process, not the caller
- If `stream_to` dies, the connection terminates
- If the original caller dies, the connection continues as long as `stream_to` is alive
- This ensures proper cleanup when the message recipient terminates

## Connection Pooling

### Default Pool

```erlang
hackney:get(URL).  %% Uses default pool
```

### Named Pools

```erlang
hackney_pool:start_pool(my_api, [
    {max_connections, 100},  %% idle connections kept for reuse
    {timeout, 2000}          %% idle time before one is closed, max 2000 ms
]),
hackney:get(URL, [], <<>>, [{pool, my_api}]).
```

### Keeping Idle Connections Longer

A pooled connection idle for more than 2000 ms is closed, whatever `timeout`
you give the pool. If you call a server less often than that, every request
opens a new connection. To keep them longer, raise the ceiling with the
`max_keepalive_timeout` application env before you start the pool:

```erlang
application:set_env(hackney, max_keepalive_timeout, 60000),
hackney_pool:start_pool(poller, [{timeout, 30000}]).
```

Notes:

- The ceiling is read when a pool starts and on `hackney_pool:set_timeout/2`.
  Set it in `sys.config` to have it in place for every pool.
- The default pool takes its `timeout` from the `timeout` application env,
  150000 by default, so raising the ceiling alone keeps its idle connections
  for as long as the ceiling.
- Keep the pool's `timeout` below the server's own idle timeout. Otherwise a
  request can go out on a connection the server is closing at that moment.

### Limiting Concurrent Requests

You need this when a server must not see more than a given number of
requests from you at once. A pool's `max_connections` does not do that; the
`max_per_host` request option does.

`max_connections` is the number of idle connections the pool keeps for
reuse. When every connection is busy, a request still opens a new one, which
closes when the request is done instead of going back to the pool:

```erlang
%% Keeps up to 10 idle connections. Does not cap concurrent requests.
hackney_pool:start_pool(my_api, [{max_connections, 10}]).
```

To cap concurrent requests to a host, pass `max_per_host` with each request.
A request over the cap waits for a free slot for up to `checkout_timeout`
milliseconds (default: `connect_timeout`, 8000 ms), then returns
`{error, checkout_timeout}`. It was never sent, so you can retry it:

```erlang
Opts = [{pool, my_api}, {max_per_host, 10}, {checkout_timeout, 2000}],
case hackney:get(URL, [], <<>>, Opts) of
    {ok, Status, Headers, Body} -> ok;
    {error, checkout_timeout} -> busy   %% 10 requests still running after 2 s
end.
```

Notes:

- The default `max_per_host` is 50.
- The count is per host and port for the whole node: every pool and every
  process sending to `api.example.com:443` shares it. The host is taken as
  written in the URL, case ignored, so a host name and its IP address are
  counted apart.
- Each request checks the count against its own `max_per_host`. Give every
  request to a host the same value: a request with a higher value goes out
  while requests with a lower one wait.
- A request holds its slot until its connection goes back to the pool: once
  you have read the whole body, or called `hackney:close/1`. A connection
  from `hackney:connect/4` holds its slot until you close it. If your process
  dies, its connection closes and the slot is released.
- Requests with `{pool, false}` are not counted and not capped.
- HTTPS/1.1 requests are counted like HTTP ones, with or without
  `ssl_pooling`.
- HTTP/2: the connection takes one slot when it opens and keeps it until it
  closes. Requests sharing it take no slot; the server's stream limit caps
  them instead (see "At the Server's Stream Limit" in the
  [HTTP/2 guide](http2_guide.md)).
- HTTP/3: connections and requests are not counted, and `max_per_host` does
  not apply. The server's stream limit caps requests as for HTTP/2.

### Pooling HTTPS Connections

Only plain TCP connections are pooled by default: an HTTPS request upgrades a
pooled TCP connection and closes the SSL connection after use. Set
`{ssl_pooling, true}` (per request or via the `ssl_pooling` application env)
to also pool HTTPS/1.1 connections, keyed by their TLS options so only
requests with identical `ssl_options` reuse them:

```erlang
hackney:get(URL, [], <<>>, [{ssl_pooling, true}]).
```

Requests on hackney's default TLS config (no `ssl_options`) also use TLS 1.3
session resumption, so a fresh connection to a recently contacted server
skips the full handshake. A host given as an IP address sends no server name
and always does a full handshake, so its certificate is checked every time.
Set the `tls_session_resumption` application env to `false` to disable it.
Requests with custom `ssl_options` never resume: the OTP ticket store is
node-wide and a resumed session skips certificate validation, so it is
reserved for the shared default trust config.

## Manual Connection Management

For fine-grained control, you can create a connection and reuse it for multiple requests. This works for both HTTP/1.1 and HTTP/2.

### Get a Connection

```erlang
%% Connect to a host (returns a connection PID)
{ok, ConnPid} = hackney:connect(hackney_ssl, "example.com", 443, []).

%% Or from a URL
{ok, ConnPid} = hackney:connect(<<"https://example.com">>).
```

### Check the Protocol

```erlang
%% See which protocol was negotiated
Protocol = hackney_conn:get_protocol(ConnPid).  %% http1 | http2 | http3
```

### Send Requests on the Connection

```erlang
%% Send multiple requests on the same connection. send_request returns the
%% connection; read each response before sending the next one.
{ok, 200, Headers1, ConnPid} = hackney:send_request(ConnPid, {get, <<"/api/users">>, [], <<>>}).
{ok, Body1} = hackney:body(ConnPid).

{ok, 201, Headers2, ConnPid} = hackney:send_request(ConnPid, {post, <<"/api/users">>,
    [{<<"content-type">>, <<"application/json">>}],
    <<"{\"name\": \"Alice\"}">>}).
{ok, Body2} = hackney:body(ConnPid).
```

Pull a response in chunks instead of reading it whole:

```erlang
{ok, 200, _Headers, ConnPid} = hackney:send_request(ConnPid, {get, <<"/big">>, [], <<>>}).
stream_loop(ConnPid) ->
    case hackney:stream_body(ConnPid) of
        {ok, Chunk} -> handle(Chunk), stream_loop(ConnPid);
        done        -> ok;
        {error, R}  -> {error, R}
    end.
```

### Close the Connection

```erlang
hackney:close(ConnPid).
```

A connection from a pool stays yours until you close it; it does not go back to the pool after each response. `hackney:close/1` returns it to the pool when it can be reused, and closes it otherwise. A pooled HTTP/2 connection is shared with other callers: `hackney:close/1` only resets your own streams on it.

Before your first request, the connection waits as long as you need. Between two requests, an idle HTTP/1.1 connection is closed once it has been idle for the pool's `keepalive_timeout` (2000 ms unless you raise `max_keepalive_timeout`, see "Keeping Idle Connections Longer"). The next request on it then returns `{error, closed}`; open a new connection:

```erlang
case hackney:send_request(Conn, {get, <<"/next">>, [], <<>>}) of
    {ok, Status, Headers, Conn} -> ok;
    {error, closed} -> {ok, Conn2} = hackney:connect(URL, [{pool, my_api}])
end.
```

### Hand the Connection to Another Process

A connection opened without a pool belongs to the process that opened it and closes when that process exits. To keep it open after that, give it to the process that will use it:

```erlang
ok = hackney_conn:set_owner(ConnPid, NewOwner).
```

### Complete Example

```erlang
%% Reuse a connection for multiple API calls
{ok, Conn} = hackney:connect(hackney_ssl, "api.example.com", 443, []),

%% Check protocol (optional)
case hackney_conn:get_protocol(Conn) of
    http2 -> io:format("Using HTTP/2 multiplexing~n");
    http1 -> io:format("Using HTTP/1.1 keep-alive~n")
end,

%% Make requests, reading each body before the next request
{ok, 200, _, Conn} = hackney:send_request(Conn, {post, <<"/auth">>, [], Credentials}),
{ok, Token} = hackney:body(Conn),
{ok, 200, _, Conn} = hackney:send_request(Conn, {get, <<"/users">>, AuthHeaders, <<>>}),
{ok, Users} = hackney:body(Conn),

%% Clean up
hackney:close(Conn).
```

### HTTP/1.1 vs HTTP/2 Behavior

| Aspect | HTTP/1.1 | HTTP/2 |
|--------|----------|--------|
| Requests | Sequential (one at a time) | Multiplexed (concurrent) |
| Connection | Keep-alive between requests | Single connection, multiple streams |
| Use case | Simple sequential calls | High-throughput parallel calls |

For HTTP/2 multiplexing (parallel requests on one connection), see the [HTTP/2 Guide](http2_guide.md).

## Redirects

```erlang
{ok, 200, Headers, Body} = hackney:get(URL, [], <<>>, [
    {follow_redirect, true},
    {max_redirect, 5}
]).
```

## Proxies

### HTTP Proxy

```erlang
hackney:get(URL, [], <<>>, [
    {proxy, <<"http://proxy:8080">>}
]).
```

### Environment Variables

hackney reads `HTTP_PROXY`, `HTTPS_PROXY`, `NO_PROXY` automatically.

`NO_PROXY` is a comma-separated list. Each entry is one of:

- `*`: bypass the proxy for every host
- a host name such as `example.com` or `.example.com`: matches that host and
  its subdomains
- an IP address such as `127.0.0.1` or `::1`
- a CIDR block such as `10.0.0.0/8` or `fd00::/8`: matches requests whose
  host is an IP address in that block. Host names are not resolved, so
  `http://internal.corp/` is not matched by `10.0.0.0/8` even if it resolves
  to an address in it.

```bash
export NO_PROXY="localhost,.internal.corp,10.0.0.0/8,fd00::/8"
```

## SSL/TLS

### Custom CA Certificate

```erlang
hackney:get(URL, [], <<>>, [
    {ssl_options, [{cacertfile, "/path/to/ca.crt"}]}
]).
```

### Skip Verification

```erlang
hackney:get(URL, [], <<>>, [
    {ssl_options, [{verify, verify_none}]}
]).
```

### SNI

The TLS `server_name_indication` defaults to the request host and is omitted
for IP-literal hosts (RFC 6066); their certificate is checked against its
subjectAltName IP address entries. Set it explicitly to present a different
name; the value drives both the wire SNI and the certificate
hostname-verification target. Use `disable` to suppress SNI without weakening
verification. This applies to HTTP/1.1, HTTP/2 and HTTP/3.

```erlang
hackney:get("https://93.184.216.34", [], <<>>, [
    {ssl_options, [{server_name_indication, "example.com"}]}
]).
```

## Timeouts

```erlang
hackney:get(URL, [], <<>>, [
    {connect_timeout, 5000},
    {recv_timeout, 30000}
]).
```

## Cookies

```erlang
hackney:get(URL, [], <<>>, [{cookie, <<"session=abc">>}]).

%% Parse response cookies
{ok, 200, Headers, _} = hackney:get(URL),
Cookies = hackney:cookies(Headers).
```

## Basic Authentication

```erlang
hackney:get(URL, [], <<>>, [
    {basic_auth, {<<"user">>, <<"pass">>}}
]).
```

## Next Steps

- [HTTP/2 Guide](http2_guide.md) - Multiplexing, server push, architecture
- [WebSocket Guide](websocket_guide.md)
- [Migration Guide](MIGRATION.md)
