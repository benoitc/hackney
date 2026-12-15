---
name: protocol-change-review
description: Run the three required checks (compliance, latest specification, safety) on a hackney change, commit or pull request that touches how requests are written or responses read (HTTP/1.1 parser, headers, chunked bodies, trailers, content coding), redirects, proxies (CONNECT, SOCKS5), cookies, URLs, TLS options, the pool or connection state machine, or the HTTP/2, HTTP/3, WebSocket and WebTransport glue. Use before committing, before opening or merging a PR, when reviewing a contributor PR, and when asked whether code follows a spec.
---

# Protocol change review

hackney talks to servers and proxies it does not control, and many callers
share its pools. A change is done when it matches the spec, the spec is the
current one, and a hostile server cannot use it. Run the three checks below
on each commit; a PR with several commits gets one verdict per commit. The
spec list is in [AGENTS.md](../../../AGENTS.md#specifications).

First decide where the fix belongs. HTTP/2 framing and HPACK are in `h2`,
QUIC, HTTP/3 framing and QPACK in `quic`, WebTransport sessions in
`webtransport`. If the rule is enforced there, the fix goes to that project
and hackney bumps the dependency.

## 1. Compliance

Follow the [rfc-compliance](../rfc-compliance/SKILL.md) skill: fetch the spec
text, check every quoted sentence and the section around it, the requirement
level and the action, and every path that reaches the code: HTTP/1.1, HTTP/2
and HTTP/3; pooled and unpooled; sync, async (`async`, `{async, once}`) and
streamed bodies; direct, CONNECT and SOCKS5 proxies; first request and reused
connection.

Then check the test:

- It fails on master and passes with the change. Use a worktree at the merge
  base, not `git stash`:

```bash
git worktree add ../hackney_base origin/master
cp test/hackney_x_tests.erl ../hackney_base/test/
cd ../hackney_base && rebar3 eunit --module=hackney_x_tests
```

- It asserts the outcome the spec names (the error returned, the bytes on the
  wire, the connection closed rather than reused) and cannot also pass on a
  crash, a timeout or a missing result.

Suites to run (commands in [AGENTS.md](../../../AGENTS.md#required-checks)
and [DEVELOPMENT.md](../../../DEVELOPMENT.md)): `rebar3 eunit`, `rebar3 xref`,
`rebar3 dialyzer`; for pool, load regulation and `hackney_conn` changes the
fault and chaos suites (`hackney_pool_fault_tests`,
`hackney_pool_h2h3_fault_tests`, `hackney_pool_chaos_tests`) and
`hackney_pool_safety_tests`; for HTTP/3 changes `make http3-e2e-test` and
`rebar3 ct --suite=hackney_http3_zero_rtt_SUITE`. Tests that need httpbin
need it running on `127.0.0.1:8000`.

## 2. Latest specification

1. Name the governing document and confirm it is current on
   https://datatracker.ietf.org/doc/rfcNNNN/ ("Obsoleted by", "Updated by"),
   or `https://www.rfc-editor.org/rfc/rfcNNNN.json`. Known replacements:
   RFC 7230 to 7235 by RFC 9110 and RFC 9112, RFC 7540 by RFC 9113,
   RFC 2109 and RFC 2965 by RFC 6265, RFC 8446 by RFC 9846. RFC 9931
   updates RFC 9112.
2. For a draft, check the latest revision on
   `https://datatracker.ietf.org/doc/draft-.../` and read the section in that
   revision.
3. Check for errata on https://www.rfc-editor.org/errata/rfcNNNN.
4. Write the version and the date checked in the PR description.
5. If the latest text disagrees with the code, fix it in the change or say in
   the PR that it is out of scope, and add it under "Pending updates" in
   AGENTS.md. Moving to a new version follows "Keeping the specifications
   current" there.

## 3. Safety

Walk the classes that apply and state which you checked.

- **Request smuggling and injection**: CR, LF or NUL in the method, the
  request target, the CONNECT target, header names and values, cookie values,
  multipart field names; `Content-Length` and `Transfer-Encoding` never both
  sent, never disagreeing with the body; a declared length enforced.
- **Response framing**: conflicting or repeated `Content-Length`, chunk sizes
  that overflow, a response read past its end, leftover bytes making a
  connection unsafe to reuse; a connection reused only when the previous
  response was read to its end and keep-alive allows it.
- **Resource exhaustion**: the status line, header section and trailers
  (`max_header_size`, `max_headers`), the body (`max_body_size`), decompressed
  bodies and WebSocket messages, buffered async messages, the pool (per-host
  and total limits, load regulation slots), connection processes, timers,
  ETS entries and atoms. A server must not grow any of them without a bound
  set by the spec or an option.
- **Hung callers**: every network wait has a deadline (`connect_timeout`,
  `recv_timeout`, `send_timeout`, `checkout_timeout`, the SOCKS5 and CONNECT
  handshakes, TLS handshake); the pool never makes a blocking call into a
  connection outside a `try`, and never waits on one without a bound (see
  `hackney_pool_safety_tests`).
- **Redirects and proxies**: `Authorization`, cookies and proxy credentials
  kept to the origin they belong to; a body resent only where the method and
  status allow; relative references resolved as RFC 3986 says.
- **TLS**: certificate chain and hostname verification, pinned CA, SNI,
  ALPN; `insecure` applied only where it was set, including on reused, pooled,
  proxied and HTTP/3 connections; session resumption never mixing hosts.
- **Isolation**: a pooled or shared HTTP/2 or HTTP/3 connection never
  delivers one caller's response, body or error to another caller.
- **Decoding**: no `binary_to_term/1`, `list_to_atom/1` or similar on data
  from the network.

Never weaken a limit to let a legitimate server pass; exclude that case
precisely. A regression test for an attack drives it over a real connection
(a local server in `test/`) and asserts the bound, the error or the close.

A finding from this check is a bug when its fix is to follow the spec, even
if it is a smuggling, exhaustion or crash vector: public PR, NEWS.md entry
with the spec section, no advisory, no CVE, no attack description. TLS
verification, credential leaks and cross-caller data stay security issues.
See "Specification issues are bugs, not security issues" in AGENTS.md.

## Report

One block per commit, in the PR description or the hand-off:

```
<sha> <subject>
  spec: RFC 9112 §6.3 MUST, quote verified | not found | paraphrased
  latest: RFC 9112 current, updated by RFC 9931 (checked 2026-12-15)
  verdict: compliant | partial (<missing>) | wrong (<why>) | not a spec item
  test: fails before, passes after | does not discriminate | missing
  paths: h1/h2/h3, pooled/unpooled, sync/async/stream, proxy: <covered>
  safety: <classes checked>, <bounds>, no new unbounded state
```

Then list what needs the maintainer's decision: a SHOULD left out, a
deliberate deviation, a spec update that is out of scope, a fix that belongs
in `h2`, `quic` or `webtransport`.
