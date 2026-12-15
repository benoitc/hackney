---
name: rfc-compliance
description: Check a change, commit or pull request in hackney against the RFCs it claims to follow (RFC 9110, 9112, 9113, 9114, 6455, 7692, 3986, 6265, 1928, 1929, 7838, 10008, drafts). Use when reviewing a PR, before merging a protocol fix, or when asked whether code complies with the spec.
---

# RFC compliance check

Use this to decide whether a change does what the spec says, no more and no less.
It applies to one commit at a time; a PR with several commits gets one verdict per commit.

## 1. Get the spec text

Never quote the RFC from memory. Fetch the plain text once and grep it:

```bash
mkdir -p "$SCRATCH/rfc" && cd "$SCRATCH/rfc"
for r in 9110 9112 9113 9114 9931 6455 7692 3986 6265 1928 1929 7838 10008; do
  [ -f rfc$r.txt ] || curl -sfL https://www.rfc-editor.org/rfc/rfc$r.txt -o rfc$r.txt
done
grep -n "MUST NOT send a Content-Length" rfc9112.txt
```

Drafts (WebTransport, rfc6265bis, Happy Eyeballs v3) come from datatracker.ietf.org; name the draft version you checked.

## 2. Check the claim

For each commit:

1. Find every RFC sentence the commit message or PR body quotes. Confirm it is verbatim and in the section cited.
2. Read the whole section around it, not only the sentence: exceptions, "unless", and the
   matching rule for the other role (client/server, sender/recipient, proxy) are usually a paragraph away.
3. Note the requirement level: MUST / MUST NOT is a fix; SHOULD needs a reason not to;
   MAY is a choice, so the change must say why it is worth it.
4. Check the action matches the text: reject the message, treat it as an error, close the
   connection, do not reuse it, ignore the field, retry or not.
5. Check the code does what the text says on every path that reaches it: HTTP/1.1, HTTP/2
   and HTTP/3; pooled and unpooled; sync, async and streamed bodies; direct, CONNECT and
   SOCKS5 proxies; the first request and a reused connection; after a redirect.
6. Check it does not go further than the spec: rejecting a response the RFC allows breaks
   real servers that send it.

## 3. Check the test

- The test fails on master without the fix and passes with it. Run it both ways.
- It asserts the outcome the spec names (the error, the bytes written, the connection
  closed or not reused), and cannot also pass on a crash, a timeout or a missing result.

## 4. Report

One block per commit:

```
<sha> <subject>
  spec: RFC 9112 §6.1 MUST, quote verified | quote not found | paraphrased
  verdict: compliant | partial (<what is missing>) | wrong (<why>) | not a spec item (<what it is>)
  test: fails before, passes after | does not discriminate | missing
```

Then list anything that needs the maintainer's decision (a SHOULD left out, a deliberate deviation).
