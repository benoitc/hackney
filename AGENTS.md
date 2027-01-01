# Agents

Instructions for AI coding agents working on hackney. Read this file before
you change anything; it applies to every agent and every change.

## Project Overview

hackney is a pure Erlang HTTP client: HTTP/1.1, HTTP/2 (through the `h2`
dependency), HTTP/3 (through `quic`), WebSocket and WebTransport (through
`webtransport`), with connection pooling, proxies (HTTP CONNECT, SOCKS5) and
redirects. Requires Erlang/OTP 27 or later and rebar3. To find your way
around the source, read [guides/code_map.md](guides/code_map.md).

## First principle: compliance, latest spec, safety

hackney talks to servers and proxies it does not control. Every change to how
a request is written (request line, headers, body, CONNECT target), how a
response is read (status line, headers, chunked bodies, trailers, content
coding), how redirects, proxies, cookies and URLs are handled, or how a
connection or a pool changes state, must pass three checks before it is
called done, committed or opened as a pull request:

1. **Compliance**: the behaviour matches the governing spec section, and a test
   shows the accept and the reject path. The test fails on master without the
   change.
2. **Latest specification**: you checked that the spec you cite is the current
   one (not obsoleted, no newer draft revision that changes the rule), and you
   read the section itself instead of quoting from memory.
3. **Safety**: the change does not open a known abuse class (request
   smuggling, header injection, resource exhaustion, a hung caller, data
   crossing between callers) and every resource a server can grow stays
   bounded.

Use the [protocol-change-review](.agents/skills/protocol-change-review/SKILL.md)
skill to run them. When in doubt whether a change is protocol code, it is.

HTTP/2 framing, HPACK, QUIC, HTTP/3 framing, QPACK and WebTransport sessions
live in the `h2`, `quic` and `webtransport` dependencies. Check first whether
a fix belongs there. If it does, the fix goes to that project and hackney
bumps the dependency.

## Specification issues are bugs, not security issues

A report is a specification issue when the fix is to make hackney do what a
spec it implements says (see [Specifications](#specifications)):

- input accepted, rejected or framed differently from the spec (status line,
  header fields, chunked bodies, trailers, content coding, URLs, cookies,
  SOCKS5 and CONNECT replies, WebSocket frames);
- a request written differently from the spec (request line, header fields,
  `Content-Length` and `Transfer-Encoding`, the CONNECT target);
- a wrong error, close or reset, connection reuse the spec does not allow, or
  a state transition it does not allow;
- redirects, proxies or keep-alive that do not follow the spec;
- a missing or wrong bound that the spec or an option defines
  (`max_header_size`, `max_headers`, `max_body_size`, `recv_timeout`,
  `connect_timeout`, `checkout_timeout`, `send_timeout`, pool limits).

This holds even when the report calls it request smuggling, denial of service
or a remote crash. Treat it as a bug:

- fix it in a public pull request, with a public issue if one is needed;
- describe it in NEWS.md in plain English, citing the spec section;
- do not open a GitHub Security Advisory, request a CVE, embargo the fix,
  give it a severity, or describe how to attack it;
- when it arrived as an advisory, close the advisory as not a vulnerability
  and link the pull request that fixes it.

Only a problem that is not a spec deviation goes through
[SECURITY.md](SECURITY.md): code execution; a TLS peer accepted without the
checks the configuration asks for (certificate chain, hostname, pinned CA, or
`insecure` taking effect where it was not set); hackney weakening TLS below
what the configuration allows; credentials, cookies or request data sent to a
host the caller did not target; one caller's request or response reaching
another caller through a pooled or shared connection. TLS verification and
credential handling stay security issues even where a spec describes the
check. Destination filtering (SSRF) is the caller's job, not hackney's. If
unsure, ask the maintainer before treating anything as a security issue.

## Required Checks

Every change must pass these before committing. CI runs the first four; the
docs build is checked before a release, so keep it clean on every change.

```bash
rebar3 compile              # Must compile cleanly
rebar3 xref                 # Cross-reference analysis must pass
rebar3 eunit                # Unit and integration tests
rebar3 dialyzer             # Type checking must pass
rebar3 ex_doc               # Docs must build: check the exit code
```

When you change `src/hackney_pool.erl`, `src/hackney_load_regulation.erl` or
`src/hackney_conn.erl`, also run the fault and chaos suites described in
[DEVELOPMENT.md](DEVELOPMENT.md#fault-injection-and-chaos-tests):

```bash
rebar3 eunit --module=hackney_pool_fault_tests
rebar3 eunit --module=hackney_pool_h2h3_fault_tests
rebar3 eunit --module=hackney_pool_chaos_tests
```

## Pull Requests

Work on one issue goes in one pull request. Give each change a reviewer has to
look at its own commit, with its tests, rather than opening a pull request per
change. Docs and the NEWS.md entry go in the same pull request. A dependency
bump carries its NEWS.md entry in the same pull request.

- Every bug fix and feature has a test. Show it failing on master.
- Tests go in `test/`. Do not export functions from `src/` only for tests.
- Keep a fix to the bug. Do not change a default, an error value or a message
  inside a bug fix; raise that separately.
- Never relax a limit or a check to make a server pass; exclude the
  legitimate case precisely.
- Descriptions state what was wrong, the fix in a few lines, and breaking
  changes. Reference issues with `Fixes #N`. No test plan, no file-by-file
  walkthrough.
- No `Co-Authored-By`, "Generated with" or similar trailers, in commits or
  pull requests.
- NEWS.md: plain English, what was wrong and what it means for the user,
  the spec section when there is one. No implementation details, no attack
  narratives.
- When a contributor's pull request fixes the bug, merge it as is so the
  authorship stays, then put your own test or tidy-up in a second pull
  request.
- Follow "Write for the person who reads it" in
  [CONTRIBUTING.md](CONTRIBUTING.md#write-for-the-person-who-reads-it): plain
  English, no inflated or pseudo-technical wording, and a person has read the
  change before it is opened.

## Releases

Before a version bump, run the docs-maintainability review and then the
[release-audit](.agents/skills/release-audit/SKILL.md) skill on the commit
you intend to release. The release waits until the audit returns PASS and
the maintainer says go. A release is a pull request that sets the version in
`src/hackney.app.src` and adds the NEWS.md section (and `rebar.lock` for a
dependency bump), then a tag on the merge commit with no `v` prefix (`4.13.3`,
not `v4.13.3`), then a GitHub release carrying that NEWS.md section. The
maintainer publishes to Hex.

## Specifications

The specs hackney implements, at the version the code follows. Where a newer
one exists it is listed under [Pending updates](#pending-updates).
Last checked: 2027-01-01.

### HTTP

| Spec | Scope in hackney | Code |
|---|---|---|
| RFC 9110 HTTP semantics | methods, status codes, header fields, redirects, CONNECT (Section 9.3.6), content coding | `hackney`, `hackney_conn`, `hackney_headers`, `hackney_http_connect` |
| RFC 9112 HTTP/1.1 (updated by RFC 9931) | message framing, chunked transfer coding, trailers, `Content-Length`, connection reuse | `hackney_http`, `hackney_conn`, `hackney_keepalive` |
| RFC 9113 HTTP/2, RFC 7541 HPACK | framing and HPACK in `h2`; hackney maps requests, streams, flow control and GOAWAY onto it | `hackney_conn`, `hackney_h2_stream`, `h2` |
| RFC 9114 HTTP/3, RFC 9204 QPACK | framing and QPACK in `quic`; hackney maps requests, streams and GOAWAY onto it | `hackney_h3`, `hackney_conn`, `quic` |
| RFC 10008 QUERY method | the `query` method, safe and idempotent with a body | `hackney` |
| RFC 7838 Alt-Svc | HTTP/3 discovery from `Alt-Svc` | `hackney_altsvc` |
| RFC 1950, RFC 1952 | `deflate` and `gzip` response decompression | `hackney_conn` |
| RFC 7578, RFC 2046 | `multipart/form-data` bodies | `hackney_multipart` |

### WebSocket and WebTransport

| Spec | Scope in hackney | Code |
|---|---|---|
| RFC 6455 WebSocket | opening handshake, framing, masking, close | `hackney_ws`, `hackney_ws_proto` |
| RFC 7692 permessage-deflate | WebSocket compression | `hackney_ws_proto`, `hackney_deflate` |
| draft-ietf-webtrans-http3-17, draft-ietf-webtrans-http2-16, RFC 9297 capsules | sessions, streams and datagrams in `webtransport`; hackney exposes the `wt_*` API | `hackney_wt`, `webtransport` |

### URLs, cookies, proxies, transport

| Spec | Scope in hackney | Code |
|---|---|---|
| RFC 3986 URI, RFC 5891 IDNA | URL parsing, normalization, relative references on redirects, internationalized host names (through `idna`) | `hackney_url` |
| RFC 6265 cookies | `Set-Cookie` parsing and `Cookie` headers | `hackney_cookie` |
| RFC 1928 SOCKS5, RFC 1929 username/password | SOCKS5 proxy handshake | `hackney_socks5` |
| RFC 8305 Happy Eyeballs v2 | IPv6 and IPv4 address racing, over TCP and UDP | `hackney_happy`, `hackney_h3` |
| RFC 6066 SNI, RFC 9846 TLS 1.3 | server name, ALPN, verification options passed to `ssl` | `hackney_ssl` |

### Keeping the specifications current

A spec changes under the code when an RFC is obsoleted or updated, or a
draft gets a new revision. Check the list:

- before every release;
- when you change a module listed in it, for the specs that module follows;
- when `h2`, `quic` or `webtransport` moves to a newer revision, since
  hackney's mapping onto them may change.

Check an RFC with
`curl -sL https://www.rfc-editor.org/rfc/rfcNNNN.json` (`obsoleted_by`,
`updated_by`) and its errata on https://www.rfc-editor.org/errata/rfcNNNN.
Check a draft's latest revision on
`https://datatracker.ietf.org/doc/draft-.../`. Then set "Last checked"
above.

When a newer version exists, it is its own piece of work, not a side change:

1. Add it under [Pending updates](#pending-updates) with what is known to
   differ.
2. Diff the sections the code relies on, old version against new, and list
   every change: MUST and SHOULD changes, new or removed header fields and
   status codes, removed features.
3. Decide per change: follow it now, or keep the old behaviour and say why
   (for example, servers still sending the old form).
4. Make the change in one pull request, one commit per item, each with a
   test, run through the
   [protocol-change-review](.agents/skills/protocol-change-review/SKILL.md)
   checks.
5. Update the citations in the code it touches, the row in the tables above
   and the "Last checked" date, and remove it from Pending updates. Add a
   NEWS.md entry when behaviour changes, saying which version is now
   followed.

A new RFC number that only renumbers the same text still updates the
citations and the table, with no NEWS.md entry.

### Pending updates

| Spec followed | Newer version | Known to differ |
|---|---|---|
| RFC 7230, RFC 7231 (cited in `hackney`, `hackney_conn`, `hackney_keepalive`, `hackney_altsvc`) | RFC 9110, RFC 9112 (2022) | The code follows the current rules; the comments still cite the obsoleted RFCs. Citations to renumber. |
| RFC 2109 (cited in `hackney_cookie`, `hackney_date`) | RFC 6265 | Citations to check against RFC 6265 before renumbering. |
| RFC 9112 | RFC 9931 (March 2026) updates RFC 9112 | Security considerations for sending data before an `Upgrade` or `CONNECT` succeeds. Not yet checked against `hackney_http_connect` and the WebSocket handshake. |
| RFC 6265 cookies | RFC 10025 (December 2026) obsoletes RFC 6265 | Adds `SameSite` and cookie prefixes, limits the size and lifetime of a cookie, and changes the parsing algorithm (nameless cookies, control characters). Changes are listed in its Appendix A. Not diffed yet (step 2). |
| RFC 8305 Happy Eyeballs v2 | draft-ietf-happy-happyeyeballs-v3-06 | Adds SVCB/HTTPS records and grouping by ALPN. Not diffed yet (step 2). |

A newer version found later goes in this table, with what is known to differ,
and needs the diff in step 2 before any code changes.

## Skills

Task guides for agents live in `.agents/skills/<name>/SKILL.md`; read the one
that matches the task before starting. `.claude/skills` links to the same
directories, so there is one copy.

- [protocol-change-review](.agents/skills/protocol-change-review/SKILL.md):
  the three checks above (compliance, latest spec, safety) for a change, a
  commit or a pull request.
- [rfc-compliance](.agents/skills/rfc-compliance/SKILL.md): check a change or
  pull request against RFC 9110, 9112 and the other specs listed above.
- [release-audit](.agents/skills/release-audit/SKILL.md): the read-only
  audit that gates a release, eight gates ending in PASS or NOT CERTIFIED.
