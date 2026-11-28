# Mail in PascalRAL

`RALModuleMailPackage` writes and reads e-mail messages, sends them over SMTP, keeps a
persistent send queue, signs and checks DKIM, and receives mail with an SMTP server. It
needs no third-party library except OpenSSL for TLS, loaded at run time. This file is
the map for whoever changes it; the user guide is the wiki (`email*.md` pages).

## Packages

| package | holds | requires |
|---|---|---|
| `RALModuleMailPackage` (runtime) | every unit of this folder | `PascalRAL`, `RALNetPackage`, `RALCryptoCurvesPackage`, `RALHostingJobQueuePackage` |
| `RALModuleMailDsgn` (design) | `design/RALModuleMailReg`: palette, the `TRALSendMail` action, "Test connection" (client), "Test ports" (server) | `RALModuleMailPackage`, `designide` |

`RALCryptoCurvesPackage` gives Ed25519 to DKIM; `RALHostingJobQueuePackage` gives the
queue its store, workers and retries.

## Units

| unit | what | standards |
|---|---|---|
| `RALMailMIME` | `TRALMailMessage`, addresses, attachments; writing and reading as streams; encoded words, parameters, quoted-printable, dates | RFC 5322, 2045-2049, 2047, 2231, 2392, 6532 |
| `RALSMTPClient` | `TRALSMTPClient`: security modes, SASL, PIPELINING, CHUNKING, SIZE, 8BITMIME, SMTPUTF8 | RFC 5321, 3207, 4954, 2920, 3030, 1870, 6152, 6531, 7677, 7628 |
| `RALDKIM` | `TRALDKIMSigner`, `TRALDKIMVerifier`, canonicalization | RFC 6376, 8463 |
| `RALMailQueue` | `TRALMailQueue` on a `TRALJobQueue` | RFC 5321 4.5.4 (retry) |
| `RALMailTransport` | `TRALMailLink`: the connection, TLS, lines (at most `MaxLineLength`) and counted bytes the three clients share; SASL initial responses | RFC 4616, 7628 |
| `RALIMAPClient` | `TRALIMAPClient`, modified UTF-7 names | RFC 9051, 3501, 2177, 4315, 6851, 7888, 4959 |
| `RALPOP3Client` | `TRALPOP3Client` | RFC 1939, 2449, 2595, 5034 |
| `RALDNS` | `TRALDNSResolver`: UDP with TCP fallback, cache by TTL, the system's servers | RFC 1035 |
| `RALMailVerifier` | `TRALSPFChecker`, DMARC, `TRALMailVerifier` and `Authentication-Results` | RFC 7208, 7489, 8601 |
| `RALSMTPServer` | `TRALSMTPServer` on `TRALSocketLoop`, the connection state machine | RFC 5321, 3207, 4954, 2920, 3030, 1870, 2034, 3848 |
| `RALMailStore` | `TRALMailStore`: mailboxes per user on disk (a file per message, an index with UIDs and flags written to a temporary name and renamed, the changes since in a journal `index.log`) | RFC 9051 2.3 (UIDs) |
| `RALMailServerBase` | `TRALMailServer`/`TRALMailConnection`: what the POP3 and IMAP servers share (ports, TLS, login through the internal route, the connection loop) | |
| `RALPOP3Server` | `TRALPOP3Server` | RFC 1939, 2449, 2595, 5034 |
| `RALIMAPServer` | `TRALIMAPServer` | RFC 9051, 3501, 2177, 4315, 6851, 5161 |
| `RALSMIME` | `TRALSMIME`, CMS SignedData/EnvelopedData/AuthEnvelopedData, the PFX reader, AES, RSA-OAEP and RSAES-PKCS1-v1_5 of its own | RFC 8551, 5652, 5083, 5084, 8017, 7292 |
| `RALOpenPGP` | `TRALOpenPGP`, `TRALPGPKeyRing`, packets and armor, v4 keys (RSA, EdDSA, ECDH Curve25519), SEIPD v1 | RFC 4880, 6637, 3156 (GnuPG 2.4 compatible) |
| `RALMailRestModule` | `TRALMailRestModule`: `POST <Domain>/send` (JSON or form) to a `TRALSMTPClient` or a `TRALMailQueue` | |
| `RALMailActions` | `TRALSendMail`: an action (VCL, FMX, LCL) that sends a copy of its `Message` | |

## Things that are easy to break

- **Bytes, not strings.** Wire text is `RawByteString`. Delphi's `Trim` and
  `UniqueString` have no `RawByteString` version and convert through `string`: the units
  carry their own (`TrimRaw`, `TrimWSP`, `LowerAscii`).
- **The client's pipeline.** MAIL, every RCPT and (without CHUNKING) DATA go in one write;
  the replies are read in that order even when MAIL failed, or the next command reads a
  stale reply. When no recipient is accepted the exception handler sends the RSET: do
  not add one before raising.
- **DKIM in `SendRaw`.** The signature covers the bytes on the wire, so it is computed on
  a signed copy inside `SendRaw` (which then calls itself without the signer), not in
  `Send`. Ed25519-SHA256 signs the SHA-256 of the canonicalized data (RFC 8463 3), not
  the data. The RFC 8463 appendix message must verify with both keys.
- **The queue counts recipients.** A recipient the server took is never sent again:
  when only some fail, a new job carries the rest and the attempts already made (the
  job's own `Attempts` restarts at 1). Delivery is at least once: a process killed
  between the final 250 and the job's completion sends that message again.
- **The server's buffer.** `Serve` reads a 16 KB block and serves it before reading the
  next; reading all that is available first lets a fast client fill memory with a big
  message.
- **The end of DATA** is only `CRLF.CRLF`: a line starts only after CRLF, so a bare LF
  followed by a dot is content (SMTP smuggling).
- **STARTTLS.** Plain text the client sent after the command is dropped before the
  handshake (CVE-2011-0411), and the session starts over (no EHLO, no AUTH). The clients
  drop what came in clear behind the server's go-ahead the same way, and send no
  password or token without TLS unless `AllowPlainAuthWithoutTLS` (SCRAM goes, and the
  login fails unless the server's `v=` comes in a continuation).
- **Envelope paths go into commands as they are**: `SendRaw` and `EnqueueRaw` refuse what
  `RALMailValidAddress` does not accept (CR, LF, `<`, `>`, RFC 5321 syntax).
- **The store's journal.** A delivery, a flag change or an expunge appends lines to
  `index.log` (headed by the index's generation, so an old journal is never replayed
  over a newer index); the index is written whole when the journal is as long as the
  mailbox or the mailbox is opened. Do not go back to writing the index per change: a
  FETCH of a large INBOX was quadratic.
- **Ownership.** `TRALSocketChannel` frees its socket and `TRALTLSChannel` its inner
  channel: a connection frees only the top of the stack.
- **IMAP literals.** An answer line ending in `{n}` is followed by n bytes, then the rest of
  the line: the client stores the literal and leaves a mark in the line for its scanner;
  the body of a FETCH goes straight to the caller's stream instead.
- **Positions in UTF-8 text** are bytes: use `RALMailPos`, never `Pos` on a `string`
  conversion (Delphi counts UTF-16 characters there).
- **S/MIME and OpenPGP keep the base package untouched**: RSA encryption, AES-CBC and the
  PFX reader live in `RALSMIME`, and `RALOpenPGP` builds CFB on `RALAESCBCEncrypt` one block
  at a time (slow for big data; a block-cipher export would speed it up).
- **One store folder, one process**: the POP3 maildrop lock and the index lock live in the
  process.
- **The REST module is an open door if misconfigured.** Only `DefaultFrom` and the
  `AllowedFrom` entries may be authors; header fields from the request are limited to
  `X-*` and `List-*`, and a CR, LF or NUL in any field that becomes a header is a 400
  (header injection). Protect the route with an authentication plugin like any other.
- **One SMTP client per thread.** The REST module takes an idle copy of `Client` per
  request (`Assign`, kept up to eight with their connections), and `TRALSendMail` and the
  queue take one from a `TRALSMTPClientPool` (eight idle at most; the queue one per
  worker): never a copy per system thread id, which outlives its thread.
- **Events run on the server's poll threads.** A slow `OnMessage` holds every
  connection of its thread.

## Upgrading from earlier 2.0 builds

- **A token login is the user its `TokenUserClaim` names**, `email` by default, on the
  SMTP, IMAP and POP3 servers: XOAUTH2 and OAUTHBEARER, and PLAIN, LOGIN or USER/PASS
  with `PasswordIsToken`. The user the client gives (`user=`, `a=`, the login name) must
  be that value byte for byte, and the session and mailbox are that user's; a token
  without the claim, or whose `email_verified` is false, is its `sub`. Earlier builds
  took any user with a valid token, then only the `sub`, which an external identity
  provider issues as an opaque id while standard clients send the e-mail address.
  Mailboxes named after the `sub` of tokens that also carry an `email`: set
  `TokenUserClaim := 'sub'`.
- **`Users` names are case-sensitive** on the three servers, as the mailboxes are:
  `alice=secret` no longer accepts `Alice`. Write each user as its mailbox is named.

## Tests

Local tests (not in the repository) cover the client against a test server, DKIM against
the RFC 8463 vectors, the queue killed in the middle of a batch, and the server against
the RAL client, Python's smtplib and raw sockets (pipelining, smuggling, STARTTLS
injection, 1000 connections, a 100 MB message with constant memory), and the REST module
and the action against the RAL server through the InProc engine.
