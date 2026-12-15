# Security Policy

## Supported Versions

Security fixes are applied to the latest minor release on the `master` branch,
currently the 4.14.x line.

| Version | Supported |
| ------- | --------- |
| 4.x     | yes       |
| < 4.0   | no        |

## What is a security issue

Private reports are for problems that are not a deviation from a
specification hackney implements: code execution; a TLS peer accepted without
the checks the configuration asks for (certificate chain, hostname, pinned
CA, or `insecure` taking effect where it was not set); hackney weakening TLS
below what the configuration allows; credentials, cookies or request data sent
to a host the caller did not target (on a redirect or through a proxy); one
caller's request or response reaching another caller through a pooled or
shared connection.

## What is a bug

When the fix is to make hackney follow a specification it implements
(HTTP/1.1, HTTP/2, HTTP/3, WebSocket, URIs, cookies, SOCKS5, HTTP CONNECT and
the others listed in [AGENTS.md](AGENTS.md#specifications)), it is a bug, even
when described as denial of service, request smuggling or a remote crash. A
missing timeout or size limit is a bug too. Report it as a public bug and cite
the specification section; see
[Security issues and specification bugs](CONTRIBUTING.md#security-issues-and-specification-bugs).
We don't publish advisories or request CVEs for these, and advisories filed
for them are closed as bugs with a link to the fix.

hackney does not decide which hosts a URL may reach. Filtering destinations
(SSRF protection) is the caller's job, and a way around a caller's filter is
not a hackney vulnerability.

A problem in a dependency (`h2`, `quic`, `webtransport`, `certifi`, `idna`)
goes to that project.

Write the report in plain English, with a minimal reproduction, as described
in [CONTRIBUTING.md](CONTRIBUTING.md#write-for-the-person-who-reads-it).

## Reporting a Vulnerability

Please report suspected vulnerabilities privately through GitHub's
[Private Vulnerability Reporting](https://github.com/benoitc/hackney/security/advisories/new).

Do not open public issues or pull requests for security problems.

When reporting, include:

- A description of the issue and its impact.
- Steps to reproduce, or a proof of concept.
- Affected versions and platform details.
- Any suggested fix or mitigation.

You can expect an initial acknowledgement within 7 days. We will work with
you on a fix and coordinate disclosure once a patched release is available.
Credit will be given in the advisory unless you prefer to remain anonymous.
