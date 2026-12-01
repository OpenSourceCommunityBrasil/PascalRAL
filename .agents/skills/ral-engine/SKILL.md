---
name: ral-engine
description: >
  Adds or changes a PascalRAL transport engine: a server (TRALServer descendant) or a
  client (TRALClientHTTP descendant) over a networking library, with its package,
  registration and icon. Use for "new engine", "support library X", "port the server to
  Y", or when changing src/engine/<name>.
---

# Write an engine

Engines are **subclasses, not adapters**: `TRALIndyServer`, `TRALSynopseServer`,
`TRALfpHttpServer`... descend from `TRALServer`; clients descend from
`TRALClientHTTP` and are picked at run time by `TRALClient.EngineType`. Read an existing
engine of the same kind end to end before starting: `src/engine/indy` (server and
client, both compilers) is the most complete reference.

## Files

- `src/engine/<name>/RAL<Name>Server.pas`, `RAL<Name>Client.pas`, `RAL<Name>Reg.pas`.
- A binding to a C library goes in `src/bindings/<Lib>.pas` and uses **no** RAL unit
  (`MsQuic.pas`, `libsagui.pas`, `nghttp2.pas` are shared with other projects).
- Package `<Name>RAL` in `pkg/Delphi/D130/Engine` (then `pkgversions` for the other
  Delphi folders) and `pkg/Lazarus/Engine`, requiring `PascalRAL` and every runtime
  package of the IDE or library it uses (`ral-packages`), with its icon (`.rc` line + `Assets/src/_gerardcr.bat`,
  `.lrs`).

## Server: what to override

`SetActive`, `SetPort`, `CreateRALSSL`, `IPv6IsImplemented`, and for TLS
`TLSProvisioning`, `GetTLSCertificate`, `SetTLSCertificate` (so `RALSelfSigned` can hand
it a certificate and swap it under a live listener). `GetServerAddress` only when the
library knows better than the OS.

The request path every server must keep, in this order:

1. Create the `TRALRequest`/`TRALResponse` **inside the callback that holds the
   library's buffer**, and free them there: received bodies are borrowed views, not
   copies.
2. Fill method, URL, headers (`rpkHEADER`), query (`rpkQUERY`), form fields
   (`rpkFIELD`), cookies, `ClientInfo` (IP, port, `ConnectionID`), `ContentEncoding`
   and `ContentEncription` **before** the body.
3. Call `ValidateRequest` (the `ppValidate` plugins) before decoding the body; a status
   >= 400 is answered without decoding.
4. Hand the body over with `SetWireBody(...)` and the right `TRALBodyOwnership`
   (`boBorrowed`, `boBorrowedWritable`, `boOwned`, `boCopy`).
5. Call `ProcessCommands`.
6. Take the answer with `TakeWireStream`/`TakeWireString`, then read `ContentType`,
   `ContentEncoding` and `ContentDisposition` (they reflect what was really done).
7. Call `ARequest.Finish` right after taking the answer (concurrency slots and other
   finish handlers).
8. An exception outside `ProcessCommands` answers 500 through the server's error rules
   (`ErrorText`, `OnServerError`, `RaiseError`), never the library's own page.

Also: `Active := False` must return promptly and free the port (wake any thread
blocked in `accept`); call `inherited SetActive` **before** reading `Port` (port 0 is
resolved there), and let `ValidateRequest` decide during `Shutdown` (it answers 503 and
counts the request until `Finish`); `TCP_NODELAY` on (two sends per answer otherwise stall 40 ms);
a HEAD answers the GET's length with no body; a thread created inside a C library
needs `IsMultiThread := True`.

Streaming (`Send` in a handler) - without it the engine is buffered and still correct:

- Answer `SupportsLiveStream` True and build a `TRALStreamWriter` in
  `CreateStreamWriter` from `AResponse.EngineContext`, an object the engine sets before
  `ProcessCommands` (its connection, its library response). `WriteHead` sends status
  and headers (`Transfer-Encoding: chunked`; HTTP/1.0 closes at the end), `WriteRaw`
  writes bytes, `WriteEnd(AAborted)` ends (aborted: close without the last chunk),
  `Alive` checks the peer without writing. `FramesItself` when the library chunks.
- Right after `ProcessCommands`: `if FinishStream(ARequest, AResponse) then Exit`; a pull
  library passes `AWait=False` and keeps pulling from a queue (see Sagui).
- Prove it: first piece before the handler ends, keep-alive after the last chunk,
  HTTP/1.0, a client that leaves is seen, 1 GB at flat memory, `Active := False` with
  open streams returns promptly.

WebSocket (`SupportsWebSocket`) - an engine that can give its connection away:

- Right after `FinishStream`: `vUpgrade := TakeUpgrade(ARequest, AResponse)`; when not
  nil, write `UpgradeHead(AResponse)` on the connection yourself (the library must add
  nothing after it), wrap the connection in a `TRALUpgradeTransport` (a
  `TRALBlockingUpgradeTransport` when the thread can block on it: `WaitReadable`,
  `DoRead`, `DoWrite`, `DoClose` = shutdown, not close), `Run(vUpgrade)`, then
  `vUpgrade.Release`. An event loop pushes with `Feed` and calls `Detached` when it closes.
- Prove it: `.agents/local`-style end-to-end test (echo, 70000 bytes, fragments, deflate,
  groups, 401 from the pipeline, 426, unmasked frame = 1002, keep-alive, 1001 on stop,
  the concurrency slot given back); override `WebSocketAvailable` for a mode that cannot.

Client streaming: override `ReadStreamHead` (status, `ContentType`, `ContentEncoding`
while the body arrives) and write the body into `NewResponseSink(AResponse, ABody)`
when it is not nil, calling its `Finish` after filling the head; an
`ERALStreamCancelled` from the sink is `rteCancelled`. An engine that does neither
hands the body over whole at the end.

## Client: what to override

`EngineName`, `EngineVersion`, `PackageDependency` and `SendUrl(AURL, ARequest,
AResponse, AMethod)` (abstract); the capabilities `SupportsCertPin`, `SupportsHTTP2`,
`SupportsHTTPVersion`, `SupportsKeepAliveInterval`, `SupportsSharedConnection` - class
functions answered **outside** any `{$IFDEF}` (the IDE asks them on Windows) - and
`NewCookieJar` when the library has one (without it `TRALClient.Cookies`, the RAL jar,
serves the engine: nothing to write, and a redirect the library follows calls
`RedirectCookies` per hop).

- Transport failures go through `SetTransportError` (`rteConnect`, `rteTimeout`,
  `rteCertificate`, `rteCancelled`, `rteOther`) with `StatusCode` 0. Never resend a
  non-idempotent request after it was written.
- Certificates: translate the library's callback into `TRALCertInfo` and ask
  `AcceptServerCert`; the rule (event, then pin, then the engine's verdict) lives
  there. When a pin or the event decides, the host name stops mattering.
- The `Cookie` header comes from `TRALParams.CookieHeaderText`; the library must not
  write its own.
- `Accept-Encoding` is always sent; `Content-Encoding` only when the body is
  compressed.

## Registration

`RegisterEngine(TRALXxxClientHTTP)` in the client unit's `initialization` and
`UnregisterEngine` in its `finalization`; the server class is registered on the palette
`RAL - Server` by `RAL<Name>Reg`. A platform-specific engine is declared and
registered on every platform and refuses at run time elsewhere (see `RALOkHttpClient`).

## Prove it

Compile on both compilers and every platform it claims (`ral-check-unit`), build the
package (`ral-build`), then run it against the other engines with a real client and a
third-party one (`curl`): assert on the body, not only the status. A server that lives
inside another program (FastCGI, ISAPI, Apache) is proven by a small host in Pascal
that speaks its protocol (records, an `EXTENSION_CONTROL_BLOCK`), when the web server
itself is not at hand.

Background (Portuguese): wiki
[internos-motores](https://github.com/OpenSourceCommunityBrasil/PascalRAL/wiki/internos-motores).
