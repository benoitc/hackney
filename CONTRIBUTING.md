# Contributing to hackney

This page is for people changing hackney itself. For using the library, start
with [GETTING_STARTED.md](GETTING_STARTED.md). For finding your way around the
source, read [Where Things Live](guides/code_map.md). AI coding agents follow
[AGENTS.md](https://github.com/benoitc/hackney/blob/master/AGENTS.md), which
holds the same rules plus the list of specifications hackney implements.

## Write for the person who reads it

Every issue, pull request and comment is read by a person. Make it easy for
them.

- Read what you send before you send it. You are responsible for every line,
  whether you wrote it or a tool did.
- Use plain English and short sentences. Say what happens, what you
  expected, and how to reproduce it. Explain any term a reader may not know.
- Don't inflate it. No buzzwords, no severity scores, CVSS or CWE labels, no
  "critical" for a bug, no long generated write-ups. If it takes a page to
  explain, cut it down until it doesn't.
- A bug report gives: the hackney and OTP versions (`erl -version`), the
  protocol (HTTP/1.1, HTTP/2, HTTP/3, WebSocket, WebTransport), the options
  you set (pool, proxy, TLS, timeouts), the server or proxy on the other end,
  a minimal reproduction, what you got and what you expected.
- A pull request says what was wrong and why it matters, the fix in a few
  lines, and any breaking change. Link the issue. Don't walk through the diff
  file by file; the reviewer reads the code.
- A fix comes with a test that fails without it.

AI tools are fine to use. Before you open anything, you must have read the
change, run the tests, and be able to answer questions about it yourself.

Maintainers read every issue and pull request before acting on it. We close
without further review:

- text we cannot understand after one request to clarify;
- descriptions that don't match the code or the reproduction;
- reports that cannot be reproduced;
- submissions opened by an automated agent that no person has read.

## Security issues and specification bugs

hackney implements HTTP/1.1, HTTP/2, HTTP/3, WebSocket, WebTransport, URIs,
cookies, SOCKS5, HTTP CONNECT and the other specifications listed in
[AGENTS.md](https://github.com/benoitc/hackney/blob/master/AGENTS.md#specifications).

When the fix is to make hackney do what one of these specifications says, it
is a bug, not a security issue. That includes reports described as request
smuggling, denial of service or a remote crash, when they come from:

- a response accepted, rejected or framed differently from the specification
  (status line, headers, chunked bodies, trailers, content coding);
- a request written differently from the specification (request line,
  headers, `Content-Length` and `Transfer-Encoding`, the CONNECT target);
- a wrong error or close, or a connection reused when it should not be;
- redirects, proxies, cookies or URLs not handled as the specification says;
- a missing timeout or size limit that the specification or an option
  defines.

Report these as a normal bug, in public. Cite the specification section. The
fix goes in a public pull request and in NEWS.md. We don't publish advisories
or request CVEs for them, and advisories filed for them are closed with a link
to the fix.

Only problems that are not a specification deviation go through
[SECURITY.md](https://github.com/benoitc/hackney/blob/master/SECURITY.md):
code execution, a TLS peer accepted without the checks the configuration asks
for (certificate chain, hostname, pinned CA, `insecure` taking effect where it
was not set), hackney weakening TLS below what the configuration allows,
credentials, cookies or request data sent to a host the caller did not target,
or one caller's request or response reaching another caller through a pooled
or shared connection.

hackney does not decide which hosts a URL may reach: destination filtering
(SSRF protection) is the caller's job. Problems in `h2`, `quic` or
`webtransport` go to that project.

## Keeping the specifications current

The specifications hackney follows, and the version of each, are listed in
[AGENTS.md](https://github.com/benoitc/hackney/blob/master/AGENTS.md#specifications),
with the newer versions not yet followed under Pending updates. The list is
checked before every release and when a module it names changes.

Moving to a new RFC or draft revision is its own pull request: first the list
of what changed in the sections the code uses, then one commit per change
with its test. The steps are in
[Keeping the specifications current](https://github.com/benoitc/hackney/blob/master/AGENTS.md#keeping-the-specifications-current).

## Getting Started

1. Fork the repository
2. Clone your fork: `git clone https://github.com/YOUR_USERNAME/hackney.git`
3. Create a branch: `git checkout -b my-feature`
4. Make your changes
5. Run tests: `rebar3 eunit`
6. Push and open a pull request

## Pull Request Guidelines

### Title Format

We use [Conventional Commits](https://www.conventionalcommits.org/) for PR titles:

```
<type>: <description>
```

**Types:**

| Type | Description |
|------|-------------|
| `feat` | New feature |
| `fix` | Bug fix, including a specification bug |
| `docs` | Documentation only |
| `refactor` | Code change that neither fixes a bug nor adds a feature |
| `perf` | Performance improvement |
| `test` | Adding or updating tests |
| `chore` | Maintenance tasks, dependencies |
| `security` | Fix for an issue covered by SECURITY.md |

**Examples:**

- `feat: add HTTP/3 connection pooling`
- `fix: handle timeout in async responses`
- `docs: update WebSocket guide`
- `refactor: simplify connection state machine`
- `perf: reduce memory allocation in header parsing`
- `chore: update certifi`

### Description

Say what was wrong and why it matters, the fix in a few lines, and any
breaking change. Reference the issue with `Fixes #N`. No test plan and no
file-by-file walkthrough.

- Every bug fix and feature has a test in `test/` that fails without the
  change. Do not export functions from `src/` only for tests.
- Keep a fix to the bug: a change of default, error value or message is its
  own pull request.
- Never relax a limit or a check to make a server pass; exclude the
  legitimate case precisely.
- Add a NEWS.md entry in plain English: what was wrong and what it means for
  the user, the specification section when there is one.
- A change to protocol code goes through the three checks in
  [AGENTS.md](https://github.com/benoitc/hackney/blob/master/AGENTS.md#first-principle-compliance-latest-spec-safety):
  compliance, latest specification, safety.

## Development Setup

### Requirements

- Erlang/OTP 27+
- rebar3

### Building

```sh
rebar3 compile
```

### Building with QUIC support

QUIC/HTTP3 support is included automatically via the pure Erlang `quic` dependency - no additional build steps required.

### Running Tests

```sh
# All tests
rebar3 eunit

# Specific test module
rebar3 eunit --module=hackney_conn_tests

# With verbose output
rebar3 eunit --verbose
```

Pool and connection changes also run the fault and chaos suites described in
[DEVELOPMENT.md](DEVELOPMENT.md).

### Before you commit

```sh
rebar3 compile
rebar3 xref
rebar3 eunit
rebar3 dialyzer
rebar3 ex_doc
```

CI runs the first four; check that `rebar3 ex_doc` exits cleanly too.

## Finding Your Way

[Where Things Live](guides/code_map.md) maps each concept to its modules and
tests. The table below tells you where to start for common changes.

| If you want to | Start in | Check with |
|----------------|----------|------------|
| Add a request option | `src/hackney.erl`, then `src/hackney_conn.erl` | `hackney_integration_tests`, plus the HTTP/2 and HTTP/3 tests if the option applies there |
| Change pool or checkout behaviour | `src/hackney_pool.erl`, `src/hackney_load_regulation.erl` | `hackney_pool_tests` and the fault and chaos suites in [DEVELOPMENT.md](DEVELOPMENT.md) |
| Change HTTP/2 or HTTP/3 behaviour | `src/hackney_conn.erl`, `src/hackney_h3.erl`. Check first whether the fix belongs in the `h2` or `quic` dependency | `hackney_http2_*_tests`, `hackney_http3_*_tests`, `hackney_h3_*_tests` |
| Change the HTTP/1.1 parser | `src/hackney_http.erl` | `hackney_http_tests`, `hackney_header_limits_tests`, `hackney_chunk_limit_tests` |
| Add a proxy type or transport | `src/hackney_http_connect.erl`, `src/hackney_socks5.erl`, `src/hackney_tcp.erl` | `hackney_proxy_tests`, `hackney_socks5_tests` |
| Add a function to the public API | `src/hackney.erl` | A test in `test/`, and the matching guide in `guides/` |
| Bump a dependency | `rebar.config`, then `rebar3 upgrade --all` | `rebar3 eunit`, `rebar3 xref`, `rebar3 dialyzer` |

## Code Style

- Follow existing code conventions
- Keep functions short and focused
- Add specs for exported functions
- Update documentation for API changes

## Releases

A release starts with the docs-maintainability review and the
[release-audit](https://github.com/benoitc/hackney/blob/master/.agents/skills/release-audit/SKILL.md)
on the commit to release, and waits for the maintainer's go. Then a pull
request sets the version in `src/hackney.app.src` and adds the NEWS.md
section, a tag goes on the merge commit with no `v` prefix (`4.13.3`), and a
GitHub release carries that NEWS.md section. The maintainer publishes to Hex.

## Questions?

Open an issue or reach out to the maintainers.
