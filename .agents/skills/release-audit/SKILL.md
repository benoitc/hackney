---
name: release-audit
description: Run the read-only audit that gates a hackney release (version bump, NEWS.md release section, tag, Hex publish). Eight gates on one pinned commit (repository state, current specifications, compliance evidence, resource safety, security properties, dependencies and runtime, required commands, test suites) ending in PASS or NOT CERTIFIED. Use before every release, after the docs-maintainability review, and when asked whether master can be released.
---

# Release audit

This is the audit you run on the commit you intend to release, after the
docs-maintainability review and before the version bump. It checks that the
code follows the current specifications, that no server can grow a resource
or hang a caller without bound, that TLS verification and credential handling
hold, and that every suite passed. It changes nothing: it ends in PASS or NOT
CERTIFIED, and the release waits for PASS and the maintainer's go.

## Rules

- **Read-only.** Change no source, test, documentation, lock or
  configuration file.
- **Pin the commit.** Record `git rev-parse HEAD` before anything else and
  report it. Every result belongs to that SHA. If HEAD moves, start again.
- **Keep untracked files.** No `git clean`, `git stash -u`, `git checkout .`
  or `git add -A`. Crash dumps, PLT files and logs in the tree stay where
  they are. Files a suite writes are reported, not committed.
- **A skipped test is not a pass.** Name the exact blocker: httpbin not
  running, the platform, the error.
- **An unavailable dependency is reported, never skipped silently.** When a
  gate depends on something outside the repository that you cannot reach
  (the datatracker is down, a test server cannot start), say so, and mark the
  gate as passed on recorded evidence or as not run.
- **"Latest patch" means what CI resolves.** The supported OTP releases are
  the ones the matrix in `.github/workflows/erlang.yml` installs, read from
  the CI logs of the audited commit. A local install behind that patch is a
  note in the report, not a failure, when CI ran the latest.
- **Findings follow [AGENTS.md](../../../AGENTS.md#specification-issues-are-bugs-not-security-issues).**
  A spec deviation is a public bug, even when it reads as request smuggling,
  denial of service or a crash: public issue or pull request, NEWS.md entry.
  Only the [SECURITY.md](../../../SECURITY.md) classes go private: code
  execution, TLS peers accepted without the configured checks, TLS weakened
  below the configuration, credentials or request data sent to a host the
  caller did not target, one caller's data reaching another.

## Before you start

Read [AGENTS.md](../../../AGENTS.md) in full, then the
[protocol-change-review](../protocol-change-review/SKILL.md) and
[rfc-compliance](../rfc-compliance/SKILL.md) skills. The gates below use
their checks.

## Gate 1: repository state

```bash
git rev-parse HEAD
git status --short
```

Stop if tracked files are modified and you do not know who changed them and
why. At the end, `git diff --stat` and `git diff --check` must both be empty.

## Gate 2: current specifications

Check every spec in the [Specifications](../../../AGENTS.md#specifications)
tables the way "Keeping the specifications current" describes:

```bash
curl -sL https://www.rfc-editor.org/rfc/rfc9112.json   # obsoleted_by, updated_by
curl -sL "https://datatracker.ietf.org/api/v1/doc/document/draft-ietf-webtrans-http3/?format=json"   # rev
```

- Every RFC: `obsoleted_by`, `updated_by`, and its errata on
  `https://www.rfc-editor.org/errata/rfcNNNN`.
- Every draft: the latest revision on the datatracker, compared with the
  revision in the table.
- Report every newer revision or update. The audit does not edit Pending
  updates; it lists what belongs there.

## Gate 3: compliance evidence

For each area (HTTP/1.1 request writing, response parsing, chunked bodies and
trailers, content coding, keep-alive and connection reuse, redirects, HTTP
CONNECT, SOCKS5, cookies, URLs and IDNA, HTTP/2 mapping, HTTP/3 mapping,
Alt-Svc, WebSocket, WebTransport), give:

- the governing section;
- the code path that implements it;
- a test that accepts the valid case and one that rejects the invalid case;
- the error or close the spec requires, and the test that asserts it.

A rule without a test that tells the right outcome from a crash or a timeout
is UNVERIFIED.

## Gate 4: resource safety

Show a numeric or structural bound, and the option that sets it, for
everything a server or a proxy controls:

- the status line, header section and trailers;
- response bodies, decompressed bodies, WebSocket messages;
- chunk sizes and chunk extensions;
- async message queues and caller mailboxes;
- the pool: connections per host, total connections, load regulation slots,
  waiting callers, idle connections;
- connection processes, timers, ETS entries, atoms;
- every network wait: connect, TLS handshake, proxy handshakes, send, receive,
  checkout.

Run `hackney_pool_safety_tests` and confirm no new unguarded call into
`hackney_conn` from the pool.

## Gate 5: security properties

Check, with the code path and a test for each:

- certificate chain, hostname and IP verification, pinned CA, SNI, on direct,
  pooled, proxied and HTTP/3 connections;
- `insecure` and `verify_none` applied only where the caller set them;
- TLS session resumption and the ALPN memo kept per host;
- `Authorization`, cookies and proxy credentials not sent to another origin
  on a redirect;
- no response, body or error crossing between callers on a pooled or shared
  HTTP/2 or HTTP/3 connection;
- no `binary_to_term/1` or atom creation from network data;
- credentials and cookies kept out of logs, traces and crash reports.

## Gate 6: dependencies and runtime

- Check `rebar.lock` (`quic`, `h2`, `webtransport`, `certifi`, `idna`,
  `mimerl`, `ssl_verify_fun`, `parse_trans`) against current advisories, and
  for each advisory say whether it applies and why.
- Confirm `certifi` carries a current Mozilla bundle.
- Record the runtime:

```bash
cat "$(erl -noshell -eval 'io:format("~s", [filename:join([code:root_dir(), "releases", erlang:system_info(otp_release), "OTP_VERSION"])]), halt().')"
erl -noshell -eval '[application:load(A) || A <- [crypto, public_key, ssl]],
  io:format("ERTS ~s~n~p~n~p~n", [erlang:system_info(version),
    [{A, V} || {A, _, V} <- application:loaded_applications(), lists:member(A, [crypto, public_key, ssl])],
    crypto:info_lib()]), halt().'
```

- Each OTP major in the CI matrix ran at its latest patch (see the rules).

## Gate 7: required commands

All must succeed, and the exit code is what counts:

```bash
rebar3 compile
rebar3 xref
rebar3 eunit
rebar3 dialyzer
rebar3 ex_doc
```

## Gate 8: test suites

Run, and report each result:

- `rebar3 eunit` with httpbin running on `127.0.0.1:8000`;
- the fault and chaos suites, then the soak:

```bash
rebar3 eunit --module=hackney_pool_fault_tests
rebar3 eunit --module=hackney_pool_h2h3_fault_tests
HACKNEY_CHAOS_WORKERS=64 HACKNEY_CHAOS_ROUNDS=2000 \
    rebar3 eunit --module=hackney_pool_chaos_tests
```

- the Common Test suites: `make http3-e2e-test` and
  `rebar3 ct --suite=hackney_http3_zero_rtt_SUITE`;
- the CI checks of the audited commit, for the OTP and platform matrix
  (Linux x86_64 and ARM64, macOS, FreeBSD).

A known failure listed in the last docs-maintainability review (for example a
flaky test seen on the previous release too) is reported as known, with that
evidence, not hidden.

## Decision

Return **PASS** only when:

- no resource a server controls is left without a bound;
- no TLS verification, credential or isolation failure exists;
- no spec deviation is left unexplained;
- the specifications and dependencies were checked as gates 2 and 6 say;
- every gate passed, on direct evidence or on the recorded evidence an
  unavailable dependency allows.

Otherwise return **NOT CERTIFIED** with the findings in priority order. Keep
repository defects apart from deployment and runtime issues, and give each
the file and line and the test evidence.

## Report

```
release audit of <sha> on <date>: PASS | NOT CERTIFIED
gate 1 repository: <status>, diff empty at end
gate 2 specs: <each newer version found, or none>
gate 3 compliance: <areas verified>, UNVERIFIED: <rules>
gate 4 resources: <bounds>, open: <resources>
gate 5 security: <properties checked>, findings: <...>
gate 6 runtime: OTP <x.y.z>, ERTS <v>, crypto <v>, ssl <v>, OpenSSL <v>; advisories: <...>
gate 7 commands: <each, result>
gate 8 suites: <each, result, blocker or recorded evidence>
findings: <priority order, repository or deployment, file:line, test>
```
