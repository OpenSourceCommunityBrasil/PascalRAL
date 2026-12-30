@AGENTS.md

# CLAUDE.md

Guidance for Claude Code in this repository. The rules shared with every coding agent,
the skills (`.agents/skills`), the checking tools (`.agents/tools`) and the local-material
rule are in `AGENTS.md`, imported above. This file holds the architecture and the traps
that are still true; procedures live in the skills.

## What this is

PascalRAL (Pascal Rapid API Library) is an Object Pascal component suite for building
and consuming APIs (HTTP/REST and the protocols below): a library installed into the IDE,
with no `main`, no runnable binary and no test runner here. One `src/` tree targets Delphi XE+ and Lazarus/FPC; packages are
in `pkg/Delphi/D<version>` (`.dpk`/`.dproj`, one folder per Delphi, `D130` the master the
others are generated from by `.agents/tools/pkgversions`) and `pkg/Lazarus` (`.lpk`).

### Folders and packages (2.0)

`.agents/PROJECT_MAP.md` maps every folder to its package and units.

- **One folder belongs to one package.** `src/core`, `common`, `compress`, `crypto` and
  `plugins` are `PascalRAL`; `src/design` is `PascalRALDsgn`; every optional package has
  its own folder. `src/others` holds **only** the submodules (ZSTD, pascal_brotli;
  kxBSON is still registered but nothing uses it since `RALBSON`): a file missing there
  is a submodule not fetched.
- **Design-time units live in a `design/` subfolder**: `lazbuild -B` recompiles, inside
  the design package, every runtime unit it finds in the same folder.
- **Names**: `PascalRAL` + `PascalRALDsgn` (mandatory, the only packages at the root of
  `pkg/Lazarus` and of each `pkg/Delphi/D<version>`); engines `<Engine>RAL` on purpose (an engine must be installed), and
  `UniGUIRALDsgn` for the one whose registration needs `designide`; everything else `RAL<Category><Item>Package` / `...Dsgn`. No unit ends in `Package`,
  `Dsgn` or `RAL`. Registration units are `RAL<item>Reg` (the core's is `RALRegister`).
- **Runtime and design apart**: `...Dsgn` are `{$DESIGNONLY}`; a package whose
  `Register` only calls `RegisterComponents` is run+design and requires `PascalRAL`,
  never `PascalRALDsgn` (that compiles silently and drags `designide.bpl` into apps).
- **Out of the core**: authentication (`RALPluginAuthPackage`; the base classes stay in
  `RALAuthBase`), `RALSelfSigned` (`RALPluginTLSPackage`), storages (`RALStoragePackage`;
  `RALDBTypes` is the deprecated name of `RALStorageTypes`), Web and Swagger.
- `PascalRAL.inc` is included by relative path (`{$I ..\core\PascalRAL.inc}`).
- The files in `pkg/` are the source of truth, edited by hand or by the IDE (skill
  `ral-packages`); in Delphi only the master `pkg/Delphi/D130`, then `pkgversions`
  regenerates the other version folders (`{$LIBSUFFIX}` and the `.dproj`'s `<DllSuffix>`
  with the Embarcadero suffix: the IDE reads only the second and erases the first without it,
  `ProjectVersion`, `compiled\D<version>`, packages the version lacks left out), and
  every runtime package a `.dpk` uses is in its `requires` (the DPM ignores
  `DCC_UsePackage`); `Assets/src/_gerardcr.bat` rebuilds the Delphi `.dcr` from one `.rc`
  per package.

## Build / verify

Verification means compiling the packages (the only CI regenerates `CHANGELOG.md`). The
recipes and their traps are the skills `ral-build` (packages, `msbuild` with a trimmed
`DelphiLibraryPath` and `/p:UsePackages=true`, healthy sizes, installing) and
`ral-check-unit` (a throwaway program or unit on every platform and FPC). Key facts:

- Plain `msbuild` fails with `MSB6003` on a machine with many components (the IDE library
  path overflows the command line); a naive build links Indy/FireDAC **statically** into
  a `.bpl` the IDE then refuses. `bplunits` (`.agents/tools`) lists what a `.bpl` holds.
- Engine, database and compression packages are optional and need their third-party
  library; compression/BSON need `git submodule update --init --recursive`.
- `compiled/` is build output, one subfolder per package, gitignored, never a source.
- Delphi has no CGI package (`Web.CGIApp` is `$DENYPACKAGEUNIT`); Lazarus has `cgiral.lpk`.
- A change in `src/core` means rebuilding and reinstalling every package; shared code
  must compile on every platform the packages claim, not only Win32/Win64.

## Architecture

### Server request pipeline

1. An engine (`src/engine/*`) turns the raw request into `TRALRequest`.
2. `TRALServer.ValidateRequest` runs the `ppValidate` plugins before the body is decoded
   (every engine calls it); a status >= 400 stops there.
3. `TRALServer.ProcessCommands` is two loops: the `ppProcess` plugins by priority until
   one sets `AHandled`, then the modules (the server's own routes first, through an
   internal base module) until one owns the route. Nobody: 404. `OnRequest` fires
   before the plugins, `OnResponse` at the end.
4. The owning module answers the preflight (OPTIONS; 404 when the route does not take
   it), 405 with `Allow` for a method outside `AllowedMethods`, or runs `BeforeExecute`,
   the handler, `AfterExecute`.
5. The engine takes the answer (`TakeWireStream`) and calls `TRALRequest.Finish`.

Handlers (do not invent variants):

```pascal
TRALOnReply    = procedure(ARequest: TRALRequest; AResponse: TRALResponse) of object;
TRALOnReplyGen = procedure(ARequest: TRALRequest; AResponse: TRALResponse);
```

Routes: `Server.CreateRoute('name', Handler, 'description')`, chained `.Allow([...])`,
`.SkipAuth([...])` and `.InGroup('g')`. Answer with `AResponse.Answer(HTTP_OK, 'pong', rctTEXTPLAIN)`;
prefer the constants of `RALConsts`/`RALMIMETypes`. Routes match by path, then method;
a path some route has but not with that method is 405 (`TRALRoutes.AllowedMethodsOf`).
An exception in a handler answers 500 with `ErrorText` (`HideErrorDetails`, default
True, hides the message), then `OnServerError`, or re-raises with `RaiseError`. `ErrorFormat :=
efProblemJSON` turns every error RAL builds (and `AResponse.AnswerError`/`AnswerProblem`)
into RFC 9457 JSON with the `traceId`; `ExceptionMap` maps an exception class (or its
closest ancestor) to a status; `DeveloperMode` adds class, message and stack for
`DeveloperIPs` only.

Routing details (`RALRoutes`):

- **Typed and constrained params**: a `URIParams` item whose `ParamType` is not
  `prtString`/`prtXML`, or that has `MinValue`/`MaxValue`, `MinLength`/`MaxLength`,
  `Values` or `Pattern` (`RALRegex`, whole value), is checked inside `MatchRoute`: a
  value it refuses makes the route not match (another may, else 404). The route text
  may carry it: `:id<int:range(1,9)>`, `:b?` (optional, trailing only), `*rest`
  (wildcard, last segment); `SetRoute` reads it once into `URIParams`, and
  `GetFullRoute` stays clean (`:id`) for Swagger. A repeated param name keeps one param.
- **Route params win** (`TRALParams.AddRouteParam`, `TRALParam.FromRoute`): the value a
  route took from the path replaces the client's query param of that name and is found
  first by `ParamByName`/`Get`/`GetKind` (route params lead every chain of the name
  index), so a header or `?id=` of the same name never shadows what the constraints
  checked. Request segments are matched as they came, never trimmed (`/admin%20` is not
  `/admin`). An engine whose path is already decoded calls `TRALRequest.SetDecodedPath`
  (Indy, Sagui, the CGI variables): `Query :=` would read a `%3F` as a query string.
- **Choice**: lowest weight (10 per extra segment with `AllowURIParams`, 2 per missing
  optional, 1 + 10 per segment a wildcard takes), ties to the first route. From
  `RALRouteTreeAbove` (16) routes a `TRALRouteTree` narrows the candidates; the same
  rule then chooses. Lookups read `TRALRoutes.Live`, a published `TRALRouteSnapshot`
  (routes and tree, read without a lock, replaced ones kept until the collection
  dies; built lazily only while the routes are not `InUse`). Code that walks routes at
  request time walks `Live`, never `Items`. The request path is split once per request
  (`TRALRequest.SetPathSegments`/`TryGetPathSegments`); `Query` goes through
  `FixRoute` first, which resolves `.` and `..` segments (RFC 3986 5.2.4).
- **Groups** (`TRALRouteGroups`, `Server.RouteGroups`, `Module.RouteGroups`): `Prefix`
  (after the module's `Domain`), `SkipAuthMethods`, `Versions`, `Description` (Swagger
  tag), events. Order around a route: module `BeforeExecute`, group and route
  `OnBeforeExecute` (a status >= 400 there ends the request), handler, route and group
  `OnAfterExecute`, module `AfterExecute`. There are no per-route plugins:
  `TRALServerPlugin.IncludePaths`/`ExcludePaths` limit a plugin's validate and process
  phases to paths; an authenticator ignores them (`AppliesTo` is always True).
- **`amQUERY`** sits just before `amUNKNOWN` (the QUIC frame carries the ordinal; an
  older RAL answers it 501). Clients ask `SupportsMethod`; Swagger (OpenAPI 3.1) leaves
  it out.
- **`TRALServer.PathBase`** and **`ApiVersioning`** (path, header, query or media type;
  `ARequest.ApiVersion`; `Deprecation`/`Sunset`) act in `ValidateRequest`, before the
  plugins; `FinishAnswer` puts `PathBase` back on a relative `Location`.
- **Anonymous handlers**: `RALRoutesAnon` (`Server.Get('/x', procedure ...)`), whose whole
  content sits under `RALHasAnonMethods`.

### Plugins (`src/core/RALPlugin.pas`)

- **A server with no plugin still answers** routes, modules, the status page, 404/405.
  Everything that is not routing is a plugin linked to the server (`TRALPlugin.Server`
  or `Server.AddPlugin`). Without plugins a server does not compress or encrypt
  answers, sends no CORS header and enforces no limit. Forms that still stream the old
  server properties (`CompressType`, `CriptoOptions`, `MaxRequestSize`,
  `JSONBodyToParams`, `CORSOptions`, `Security`, `SecurityHeaders`) fail to load.
- **Phases** (only declared ones are called): `ppValidate` (before decoding),
  `ppProcess` (the plugin loop), and three calls between plugins: `ppResolveRoute` (a
  plugin's own route, answered in its `ProcessRequest` with `ARequest.RouteOwner =
  Self`), `ppAuthenticate` (`arAccepted`/`arUnauthorized`/`arForbidden`), `ppAuthResult`
  (react to the verdict; brute force counts there). No post-module phase.
- **The route is resolved once** (`TRALPluginHost.FindRoute`) and kept in the request
  (`ResolvedRoute`/`RouteOwner`, typed `TObject`; `ARequest.Route` is the same route).
- **Priority**, highest first, ties in linking order (`RALPriority*`): forwarded 1000
  (`TRALForwardedPlugin`: the client's address, scheme and host from a trusted proxy,
  before anything judges the address), log 990, trace
  985, method override 975, HTTPS redirect 960, maintenance 955, security headers
  950, limits 900, compression 890, crypto 880, white list 870, black list 860, brute
  force 850, rate limit 845, flood 840, path traversal 830, CORS 700, authentication
  500, JSON body 400, response cache 150, default 100, concurrency 50 (last validator,
  so a refused request takes no slot). A server that judges requests on its socket loop
  (balancer, MQTT broker, mail servers, NgHttp2 with `ExecuteInPollThread`) answers
  `RunsOnEventLoop`: no plugin may wait there (the concurrency gate answers 503 at once).
- **Plugins that need the finished answer** (log, metrics, trace, cache; packages
  `RALPluginObservabilityPackage`, `RALPluginTrafficPackage`, `RALPluginCachePackage`)
  register `TRALRequest.AddFinishHandler` or `TRALResponse.AddWireHandler` (once, at the
  start of `TakeWire*`). `ProcessCommands` clears `ARequest.Params` before the answer
  goes out: copy what the end needs in `ValidateRequest`/`ProcessRequest`. The handler
  is a method of a reference-counted object (`TRALLogSink`, `TRALMetricsRegistry`,
  `TRALTraceCollector`), never of the plugin, which a form may free first. A log line
  is only queued by its request: a thread of the sink writes the console and the file
  (`MaxQueuedSize` 8 MB, past it `DroppedLines`), and the sink writes what is left when
  it goes. The request
  carries `StartTick`, `ResponseStatus`, `BytesSent` (-1 when streamed) and `TraceId`.
  A `ppValidate` answer below 400 does not end the request: a redirect answers in
  `ppProcess` with `AHandled`. The text body of an answer is `Params.SingleBody`, not a
  `ral_body` param. Shared state lives in a `TRALKeyValueStore` (`TRALMemoryStore`,
  `TRALFileStore` for several processes). `TRALMemoryStore` is 16 hash tables keyed by
  `RALKeyedHash` (keys come from clients), entries in write order: past `MaxKeys` (a
  million by default) a new key pushes the oldest out.
- What became what: `TRALLimitsPlugin.MaxRequestSize` (the engines that hold a body
  before RAL sees it - fpHTTP, Sagui, FastCGI, SCGI/uwsgi, XSocket, NgHttp2, MsQuic -
  stop at `RALRequestBodyLimit`: it, else the process-wide `RALMaxRequestBody`, 1 GB,
  so they are bounded with no plugin too; 413, Sagui's library just closes),
  `TRALCompressPlugin.CompressType` (`ctNone` follows the
  client; it owns the 415/406 checks), `TRALCriptoPlugin.Key` (handed to
  `ARequest.Params.CriptoOptions` in `ValidateRequest`, before the engine decodes),
  `TRALJSONBodyPlugin`, `TRALCORSPlugin.Options` (`TRALCORSOptions` in `RALCORS`), one
  plugin per protection (`RALSecurity`), `TRALSecurityHeadersPlugin.Headers`.
- **A refusal can be answered in a scheme's own form**: `TRALAuthServer.AnswerRefusal`
  (default False) is asked of every authenticator, in linking order, before the plain
  401/403 (and the 403 of a missing role); the WS-Security one answers a SOAP fault.
- **Authentication is a plugin** (`TRALAuthServer` descends from `TRALServerPlugin`;
  `Server.Authentication` adds one). The first authenticator in running order asks
  `Host.Authenticate`, which hears all (accepted when any accepts) and then runs
  `ppAuthResult`. Skipped: OPTIONS, methods outside `AllowedMethods`, `SkipAuthMethods`.
  With no authentication plugin nothing is asked. A plugin removes itself **before** its
  free notifications go out, so references are cleared in `PluginRemoved`. Roles of a
  JSON array claim are whole elements (`RALAddRolesOfClaim`: `"IT admin"` is never
  `admin`); a text claim (a scope) is split at blanks and commas.
- **Unlinking under load** (`TRALServer.QuiesceRequests`): a plugin (`RemovePlugin`) or
  a module (`DelSubRoute`) leaves in `BeforeDestruction`, before a descendant frees its
  state, and the call waits for every request `ValidateRequest` let in before it (two
  halves of a gate, the request's finish handler leaves its half; the caller's own
  request and one waiting there too are not waited for; 60 s at most). The linked
  modules are a published snapshot (`TRALModuleSnapshot`). Two requests that unlink
  each other's modules still do not wait for each other.
- **Routes of a running server only grow** (`TRALRoutes.InUse`, set by `SetActive`
  once started and by a module linked to a running server once started; cleared when
  stopping or unlinking): changing or removing a route, its params, rules or groups,
  moving it or changing a module's `Domain` raises `ecRouteInUse`; checked in every
  setter (`TRALBaseRoute.CheckChange`, which a route class calls for its own
  properties). A route added is published whole: when its constructor ends, or at
  `EndUpdate` (the `CreateRoute` helpers open one), so a route set up after
  `CreateRoute` on a running server goes inside `BeginUpdate`/`EndUpdate`.
  `ServerActivating` runs before `InUse` is set (a module may rebuild its routes there),
  and a module linked to a running server is started before requests can reach it.
- **The white list is a pass** (`TRALRequest.Trusted`): black list, brute force and flood
  leave a trusted request alone; path traversal still refuses it. Each protection prunes
  its list at most once a second under one lock (`PruneOnRequest`, `PruneIdle`).
  Brute force, flood and the rate limit's `rkIP` count a client by prefix
  (`RALClientPrefix`, `IPv6Prefix` 64, `IPv4Prefix` 32); brute force and flood keep a
  `TRALAddressTable` (16 locked maps, `MaxEntries` 100000, the one touched longest ago
  goes, in O(1): every change of `LastAccess` touches its entry). Path
  traversal refuses what `FixRoute` cannot resolve (`RALHasDotSegment`: `%2e`, `\`).
- **What brute force counts is the authenticator's to say** (`AttemptOf`: `raaFailed`
  when a secret was checked and refused, `raaPassed` when accepted, `raaNone`
  otherwise). A Bearer only ever passes (nobody guesses a token); a JWT login on the
  token route counts; a flood refusal counts nothing; a 403 stays 403; `OnClientBlock`
  fires once, at `MaxTry`.
- **A phase nobody uses costs nothing**: one list per phase in a `TRALPluginSnapshot`
  read without a lock; a change builds a new snapshot and keeps the old one until the
  host dies.
- **Lifecycle**: `ServerActivating`/`ServerDeactivating`, plugins first then modules
  (stopping: reverse). Engines call `SetActive` before opening the port, so a plugin can
  still change how they open it. An exception while activating keeps the server
  stopped; while stopping it goes to `OnServerError`. A server freed while running
  stops its plugins in `BeforeDestruction`.

### Modules (`TRALModuleRoutes` in `RALServer.pas`)

`TRALDBModule`, `TRALWebModule`, `TRALSwaggerModule` and `TRALSOAPModule` are modules;
a third party's uses the same extension points: `CreateRoute`,
`BeforeExecute`/`AfterExecute`, `RouteClass` + `NewRoute`, `RequestClass`/`ResponseClass`
+ `ExecuteContext`, `HandleException`, `DefaultContentType`, `AnswerUnhandled`,
`ServerActivating`/`ServerDeactivating`. The module's request and response are
**wrappers** holding the core objects (`Core`), built only for routes without a core
handler. An `Answer` added to them is `overload`. Do not publish `Routes` on a module
that creates its routes in the constructor. Lifecycle as for plugins; CGI never fires
it. Skill: `ral-module`.

### Engines are subclasses, not adapters

Servers descend from `TRALServer` (override `SetActive`, `SetPort`, `CreateRALSSL`,
`IPv6IsImplemented`, and the TLS API), clients from `TRALClientHTTP` (`SendUrl`,
`EngineName`, the `Supports*` class functions), picked by `TRALClient.EngineType`. An
engine is `src/engine/<name>` + `RAL<Name>Reg` + package `<Name>RAL` + icons; a C
binding goes to `src/bindings` without RAL units. The contract (skill `ral-engine`):

- Create and free the request **inside the callback that holds the library's buffer**:
  bodies are borrowed views (see "One body").
- Call `ValidateRequest` before decoding, `TakeWire*` then read `ContentType`/
  `ContentEncoding`, then `ARequest.Finish` (concurrency slots and other finish handlers).
- An exception outside `ProcessCommands` answers 500 through the server's error rules,
  never the library's page.
- `Active := False` returns promptly and frees the port; `TCP_NODELAY` on (two sends per
  answer otherwise stall ~40 ms: Indy `UseNagle := False` on the server component, fpHTTP
  in `CreateConnection` and its socket handlers); a HEAD answers the GET's length.
- A thread created inside a C library never ran `BeginThread`: set `IsMultiThread :=
  True` (Sagui, MsQuic), or the memory manager does not lock and the process dies.
- Register on every platform; `Supports*` answer outside `{$IFDEF}` (the IDE asks them on
  Windows). Every registered class is unregistered in `finalization`.

**MsQuic** (`src/engine/msquic`) puts RAL's own length-prefixed frame on QUIC streams:
not HTTP/3, **both ends must be RAL**. `MsQuic.pas` is standalone (no RAL unit) and
shared outside this repo; `QUIC_SETTINGS` must stay 144 bytes in `msquic.h`'s layout
with natural alignment (`{$ALIGN 8}`/`{$PACKRECORDS C}`), and the library is loaded only
by `SetActive(True)`. It needs the **OpenSSL** build of msquic (SChannel has no TLS 1.3 on
Windows 10); binaries are in the `external` branch. On Android it is the same engine,
server and client: the library is `libmsquic.so` deployed to `library\lib\<abi>\`, the
floor is Android 9 (API 28), certificates are files the app deploys, and off Windows
certificate validation is OpenSSL's (msquic's POSIX check is a stub), with Android's
store gathered into one PEM (`DefaultCaFile` replaces the store anywhere). `MsQuicLoad`
reports why a load failed. `PoolCount` sets dispatch threads; its client shares one
QUIC connection between `TRALClient`s (`ShareConnection`): a test that wants a new
handshake turns it off.

**Kwik** (`src/engine/kwik`, Delphi, Android client) speaks the same frame
(`RALQuicFrame`); it covers Android 8 and apps without a native library. agent15 needs
`PlatformMapping` set for Android, and `CERT_JUDGE` turns off both trust and hostname
checks and judges after the handshake. Kwik is LGPL v3. **OkHttp** (`src/engine/okhttp`)
is Delphi-only, client-only, without `.dcr`; `ralokhttp.jar` is rebuilt whenever
`RalOkHttp.java` changes.

**Sagui**: `ThreadPerConnection` (default True) - in pool mode a libmicrohttpd thread
owns its connections and one blocking route stalls the others; the pool size is 0 in
that mode. libsagui's body and upload limits are `RALRequestBodyLimit`, set before
listening: past them the library closes the connection without an answer. Its callbacks
are called from C: nothing may raise out of them (`RaiseError` does nothing here), and
the context of a `Streaming` route is counted by reference (callback and handler
thread). A wire stream that is a `TRALFileStream` (what `TRALWebModule`
answers) goes out by `sg_httpres_sendfile2` (offset and size of the window): the file
reaches the socket by the system's `sendfile` (not over TLS) - ~40x less CPU than
reading it in pieces.

**fpHTTP server** serves one request per connection (`Connection: close` always) through
a worker pool (`TRALfpHttpWorker`); on fcl-web 3.3 the pool sits behind a connection
handler (`RALFPHTTPHANDLER`, conditions by `DECLARED(...)`, not by version), and 3.3's
new limits are set off so it serves what 3.2 served. `MaxConnections` maps to
`MaxLiveConnectionCount`. `SessionTimeout` is the accepted socket's `IOTimeout` (Indy:
the IOHandler's `ReadTimeout`, in `OnConnect`). The body is read by `TRALfpHttpConnection`
(fcl-web's object turned into it, no field added): it grows as bytes arrive, and a
declared length past `MaxRequestSize` is not read; on 3.2 it reaches fcl-web's private
`FBuffer` through a mirror of the fields, checked first. The head is held to
`MaxHeaderSize` (64 KB) and `MaxHeaderCount` (1000 lines), 431 past them: 3.3 applies them
as `MaxLineLength`/`MaxHeaderCount`; on 3.2 (whose line reader has no bound)
`TRALfpHttpConnection.HandleRequest` reads the head into `FBuffer` first and hands a
refused one to fcl-web as a stand-in that `OnCommandProcess` answers (a threadvar says
so), then reads what the client still sends for a while. The constants are not named
`DefaultMaxHeader*`: `DECLARED(DefaultMaxHeaderCount)` is the 3.3 marker. The thread's destructor terminates and waits; `Active := False`
wakes `accept()` itself. fcl-web parses the headers it knows (Host, User-Agent,
Referer...) into fields: they are filed as headers before `ValidateRequest`, as every
engine does. `Active := True` returns only once the port listens: the thread's first
accept round runs with a 1 ms idle timeout, whose idle call (or the first connection
asked about) sets `FListening` and puts the configured timeout back; a port that cannot
be opened raises from `SetActive` and leaves the server stopped. Before that, a client
connecting right after `Active` was refused at once on loopback (the thread polls every
50 ms), which looked like an fcl-net 3.2.2 problem on Windows. fcl-web frees its server
socket only after an accept loop that returned: `TRALfpHttpServerCore.StartServerSocket`
frees it when the loop raises, or `Active` stayed True on a port nobody accepted on and
the `Port` of the stop raised. FPC 3.2's OpenSSL binding (unit `openssl`, fcl-net's TLS)
knows only the 1.0/1.1 names on Windows: `RALfpOpenSSLAvailable` points it at OpenSSL 3
when they do not load, and the server asks it in `SetActive` (`ecOpenSSLNotLoaded`)
instead of loading at the first TLS connection, inside the accept loop.

**fpHTTP client**: `KeepConnection` follows `KeepAlive` per request;
`TRALfpHttpClientCore` replaces fphttpclient's broken resend (it read `Connection:
close` only in the request, and resent a body from its end); a socket the answer closes
is dropped and a kept one is probed (`SocketIdle`) before reuse; a dead socket is
reconnected once inside `SendUrl`, a failed read is resent only for idempotent methods;
the kept socket is dropped when the address changes. `EHTTPClient` with a status above 0
is an HTTP answer, not a transport error. On Windows the handlers' `SetSocket`
(`RALSocketBeforeConnect`, before fcl-net connects) turns fphttpclient's `TInetSocket`
into `TRALfpInetSocket` (no field added), whose connect wait also reads the except set,
where Windows reports a refused connect (fcl-net waited all of `ConnectTimeout`), and
keeps the milliseconds fcl-net 3.2 dropped; to a loopback host it also turns off SYN
retransmission (`SIO_TCP_INITIAL_RTO`), so a closed local port fails at once instead of
after Windows' ~2 s of retries. Linux is untouched.

**Graceful stop and port 0** (core, `RALServer`): every request `ValidateRequest` admits
counts in `ActiveRequests` until its `Finish`. `Shutdown(ATimeout)` sets
`IsShuttingDown` (new requests 503 + `Connection: close` + `Retry-After`, so the health
readiness fails too), waits for the count to reach 0, then `Active := False`;
`OnShutdown` fires at `ssDraining` and `ssStopped`. `Port = 0` asks the system for a free
port in `SetActive` before the engine reads `Port` (`RALFreeTCPPort`), `BoundPort` says
which; stopping puts 0 back.

**FastCGI** (`src/engine/fastcgi`): its own FastCGI 1.0 responder on `RALSocket` (not
fcl-web's `custfcgi`), a thread per connection with the web server, one request at a
time on it (`FCGI_MPXS_CONNS` 0). Without `FCGI_KEEP_CONN` the connection closes when
the request ends, not at `BEGIN_REQUEST`. Streams are live (`STDOUT` records, the writer
frames itself); `ABORT_REQUEST` ends a request whose body has not finished arriving.

**SCGI and uwsgi** (`src/engine/scgi`, `SCGIRAL`; `src/engine/uwsgi`, `UwsgiRAL` requires
it): one request per connection on `TRALGatewayServer`, which reads the descendant's
block of CGI variables (`ReadEnvironment`), judges the request (`ValidateRequest`)
before reading the body, and writes the answer raw with `Content-Length`, or live until
the connection closes; SCGI answers `Status: 200 OK`, uwsgi `HTTP/1.1 200 OK`. Reads of a
fixed size loop over `ReadWait`, which returns what is there (FastCGI read a record split
across TCP segments as a closed connection until this was fixed). `RALHTTPReason` knows
the 1xx-3xx phrases too.

**The three gateway engines trust their peer** (REMOTE_ADDR, HTTPS are the web server's
word): they bind `127.0.0.1` by default and accept only `AllowedPeers` (empty: loopback
only, `RALPeerAllowed`), read when the server starts. The CGI variables are bytes in a
`TRALCGIVariables` (core, `RALRequest`), whose `FillRequest` builds the request for all
three; never `string` (Delphi would decode them through the ANSI page). `Active := False`
waits for every connection thread, however long its handler runs. FastCGI builds records
into one output buffer per connection: a small answer is one send.

**InProc** (`src/engine/inproc`): `TRALInProcServer` registers its `ServerName` while
active; the `InProc` client engine hands `inproc://name/path` straight to it, through
`ValidateRequest`, `ProcessCommands` and `TakeWireStream`, plugins included. A
`BaseURL` with a scheme of its own keeps it (`TRALClient` adds `http://` only where no
`://` is). An unknown name is a transport error (`rteConnect`).

**WebBroker** (`src/engine/webbroker`; FPC's `TRALWebModuleServer`, the ancestor, is the
part without Apache: a CGI or fpHTTPApp hands its requests to `HandleWebRequest`, and no
`httpd24` is linked): one `TRALWebBrokerServer` per library, active
from load to unload (the lifecycle runs once); `TRALWebBrokerModule` is the web module
class. Delphi reads the headers from `ExtractAllHeaders` (13), IIS's `ALL_RAW`, else
known names plus `ExtraHeaders` (Apache before 13); the body is `ReadTotalContent`
(10 Seattle+) plus `ReadClient`, since IIS hands over only the first piece. FPC is
Apache 2.4 only (`custapache24`, `RALApacheStart` in the library's main block; headers
from Apache's table). On FPC 3.0/3.2 `TApacheRequest` leaves method, path and query
empty (every request died with "No REQUEST_METHOD"): `TRALApacheHandler.ProcessRequest`
builds a `TRALApacheRequest` that fills them from `request_rec` (FPC 3.3.1 does it
itself). Apache on Delphi needs `Web.HTTPD24Impl` (not in XE2 here).

**Hosting** (`src/hosting`, `RALHostingPackage`): `TRALServiceHost` speaks the SCM API
itself (no `SvcMgr`), and on Linux is the foreground process of a `Type=notify` unit
(`sd_notify` over the `NOTIFY_SOCKET` datagram socket; SIGTERM/SIGINT stop with
`Shutdown`, SIGHUP is `OnReload`; the handlers only set a flag of their own each and
write() a byte to a pipe of the process the host polls - no lock, no `TEvent` - and a
stop wins over a reload asked with it). As a Windows service the SCM dispatcher has a
thread of its own (`TRALServiceDispatcher`): the server and the events run on the thread
that called `Run`, because an engine thread stopped on another one waits in `Synchronize`
for a main thread that would be sitting in the dispatcher. FPC reads the
environment it started with: libc's `setenv` does not reach `GetEnvironmentVariable`.
`TRALSystemLog` is syslog (journal under systemd) or `ReportEvent`. Errors of these
units and of the new engines are `ERALException` with codes 6400-6407
(`RALErrorCodes`, texts in the three `ralconsts_*`). `TRALConfig` layers
defaults < file (JSON/INI/.env; UTF-8 without a byte order mark, ANSI only with
`FileANSI`) < environment (`RAL_A__B` is `A.B`) < command line
(`--A.B=v`, `--config=`); numbers from JSON go through `RALJSONNumberText` (one short
form with '.', whatever the locale). `TRALScheduler` is a plugin with no phase: it starts in
`ServerActivating` and `ServerDeactivating` (so `Shutdown`) waits for running jobs; its
health check names a job's error only where the server has `HideErrorDetails` off.
`TRALServiceContainer`: a per-request service lives in a scope freed by the request's
finish handler, so asking for one after `Finish` raises; the scope's lock makes threads
of one request share one instance.

**Job queue** (`src/hosting/jobqueue`, `RALHostingJobQueuePackage`; database store in
`db/`, `RALHostingJobQueueDBPackage`): `TRALJobQueue` is a plugin with no phase, like the
scheduler. Delivery is at least once: a claim is a lease (`LeaseTime`) that a keeper thread
renews while the job runs; a lease that ends makes the job claimable again, so a killed
process loses nothing and a handler that must not repeat checks `AJob.Id`. Stores
(`TRALJobStore`): memory (binary heaps of ready and leased jobs by time, then arrival,
and a hash index by Id: a claim is O(log n)); spool folder (`TRALJobFileStore`: data in `data/`, an empty
marker in `ready/`/`leased/`/`dead/` whose name carries time, id, attempts and owner,
and every change of state is one rename - the rename is the claim, so processes share
the folder; `Exclusive` puts leftover leases back at start, and only then are data files
without a marker removed: shared, a marker may be mid-rename when listed; data open
elsewhere sends the job back to `ready/`, missing or damaged data to `dead/`, and Claim
raises 6445/6446 into `OnError`; ids reach a mask and a path, so `Read`/`Requeue` take
only `RALIsJobId`); database (`TRALJobDBStore`:
a claim is one `UPDATE ... WHERE` with the lease token, payload in base64). Times are
Unix milliseconds read straight from the system clock (no time zone conversion), and
`EnqueueAt` turns a local time into a delay. The outcome of a job is written outside
the queue's lock, retried 5 times (a locked SQLite table, a deadlock) before `OnError`.
The keeper extends leases one at a time outside that lock too, under a lock of its own
(`FRenewLock`) that a worker ending a job takes first, so it files the outcome with the
lease the store holds.
Binary goes through `TBytes` (`TRALBase64.Encode(TBytes)`), never through a `StringRAL`
and the ANSI code page: `StringToBytes`/`BytesToString` copy the bytes as they are only
where that page is UTF-8.

### Redis (`src/store/redis`, `src/modules/websocket/redis`)

`RALStoreRedisPackage` (requires `RALNetPackage`): `TRALRedisClient` speaks RESP2 and RESP3 on
RAL's sockets (TLS by `TRALRedisSSL` and the certificate rule of `TRALClient`). A connection
says `HELLO 3` (with `AUTH` and `SETNAME`) and falls back to RESP2 only on a server that does
not know it; a refused login raises. Any thread may call the client: each command takes a
connection from a pool (`PoolSize` idle ones kept) and gives it back; a broken one is freed,
never pooled. A pooled connection is checked before reuse (`Alive`): any poll event on an
idle connection drops it - Windows reports a connection the server killed as a hang-up, not
as readable. A reply `-ERR` raises `ERALRedisReplyError` (the connection stays good);
transport problems are `ERALRedisError`. RESP3 pushes on a command connection are skipped,
attributes are read and dropped. `TRALRedisPipeline` sends N commands in one write
(`MULTI`/`EXEC` with `Transaction`), and a refused command there is an `rrkError` reply, not an
exception. `TRALRedisSubscriber` runs pub/sub on a connection and thread of its own (a
subscribed connection takes no other command), keeps `Channels`/`Patterns` across
reconnections and applies `Subscribe`/`Unsubscribe` from the thread between reads.
`TRALRedisStore` is the `TRALKeyValueStore` in Redis (`KeyPrefix`, default `ral:`):
`Increment` and `Expire` are Lua scripts so they stay atomic for every server, and the TTLs
are the server's (its `Clock` only changes `Current`). `TRALHubRedisBackplane`
(`RALModuleWebSocketRedisPackage`) carries hub events over one Redis channel
(`ChannelPrefix` + the hub's channel); `Subscribed` says when it hears.
**Sentinel** (`RALRedisSentinel`, `TRALRedisSentinel`): the client never speaks to a Sentinel; it only asks
a `TRALRedisTopology` (abstract, in `RALRedisClient`, so the units do not use each other; a Sentinel is
one) where the master and the replicas are, says `Invalidate`, and compares `Generation` (up at each
master switch; the first resolution does not bump it; a connection is labelled with the generation read
*before* resolving and dropped on `Release` when stale). All Sentinel logic - rotation over the list ("last
good" first), single-flight resolve, `SENTINEL replicas` filtered (s_down/o_down/disconnected/priority 0/
link-down > 30 s), the `PSUBSCRIBE *` events thread - lives in the component. Traps: a node is checked with
`ROLE` after connecting (a demoted master still answers on the old address); `-READONLY`/`-LOADING`/
`-MASTERDOWN` are always retried, a drop after the command went out only for read commands
(`RALRedisIsReadCommand`) or `RetryUnsafe`, a batch only when all are reads; the retry is time-based
(`SentinelFailoverTimeout` 15 s, `SentinelRetryDelay` 200 ms), because a count of attempts is shorter than a
real failover; replication is asynchronous, so an acknowledged write can be lost (never hide it; `WAIT` goes
as the last command of a pipeline, there is no `Client.Wait`: with a pool it is not tied to the writing
connection); the Sentinel's credentials are not the nodes' (`Password` of each); an auth failure is
`ERALRedisErrorAuth` (named so `ClassName` still starts with `ERALRedisError`, which the suite checks);
`Scan` stays on the master (the cursor is per node); `TRALRedisStore` reads the master unless
`AllowReplicaReads`; Sentinels announce the address clients must use (`announce-ip`), and one dead Sentinel
of three still elects, two do not. `AddMetrics` gives Prometheus lines for a `TRALMetricsPlugin.OnCollect`
(the Metrics plugin itself was not touched). Tests: orchestrator suite `redissentinel`/`redissentinelfpc`
(fake servers, and real ones with `RAL_SENTINEL`, killing the master with `RAL_SENTINEL_DESTRUTIVO=1`); a
Redis and a Valkey (see `.agents/local/ENVIRONMENT.md`).


### `TRALSynopseServer.Mode`

`smThreads` (default, a thread per kept-alive connection), `smAsync` (mORMot2's event
loop, IOCP/epoll), `smHttpSys` (Windows kernel; the only HTTP/2 server; certificate from
the machine store via `netsh http add sslcert`, URL reserved with `netsh http add
urlacl`; raises off Windows). Assigning `Mode`, `Port` or `PoolCount` on a running server
restarts it. RAL works around three mORMot2 behaviours in `smAsync`
(`TRALAsyncHttpServer`, marked `MORMOT2`): options reset per request, `AcceptEncoding`
kept between requests, no `SO_UPDATE_ACCEPT_CONTEXT`. mORMot2 reports a loopback peer
as '' (`RemoteIPLocalHostAsVoidInServers`, process-wide, never changed by RAL): each mode
asks the address itself, and an address still unknown stays empty, never 127.0.0.1.

### HTTP/2

RAL frames no HTTP/2: the library under an engine does. `TRALClient.HTTPVersion` is
what the client asks (`rhvDefault`, `rhv11`, `rhv2`); `ProtocolVersion`/`Protocol` (one
field, two views) is what ALPN settled, filled by every engine. Asking `rhv2` of an
engine without `SupportsHTTP2` raises. Clients: netHTTP on Windows (version read from
`WINHTTP_OPTION_HTTP_PROTOCOL_USED`, not the status line), OkHttp on Android and
`NgHttp2` everywhere the library is; netHTTP answers `SupportsHTTP2` False on Android,
where it would be ignored. Servers: Synopse `smHttpSys` (version from
`HTTP_REQUEST_FLAG_HTTP2`) and `TRALNgHttp2Server`.

**NgHttp2** (`src/engine/nghttp2`, `NgHttp2RAL`, binding `src/bindings/nghttp2.pas`,
nghttp2 >= 1.59 loaded at run time): HTTP/2 only (h2 by ALPN, h2c by prior knowledge; no
HTTP/1.1, no upgrade). One poll thread of a `TRALSocketLoop` owns a connection and its
nghttp2 session - nothing else may touch the session; requests run on a worker pool (or
on the poll thread with `ExecuteInPollThread`, ~1.8x faster, a slow handler stalls its
thread; nothing waits there: no live writer, so `Send` goes out whole and `Detach` raises)
and hand the answer back through a refcounted link (lock + ready list + `Wake`;
a worker finding the connection gone drops its answer). A body is read in place by the
data provider (deferred while a live writer has nothing, resumed on notify);
`TRALResponse.AddTrailer`/`Trailers` (core) go out as HTTP/2 trailers, which gRPC needs;
an empty body keeps the content type its handler set (a trailers-only gRPC answer). The
client engine shares one connection per scheme/host/port/certificate policy
(`ShareConnection`), a call waits on its own thread and is fed the pieces there. Floods:
nghttp2's reset-rate and CONTINUATION limits are set when the library exports them; a
body past `RALRequestBodyLimit` answers 413 at once (never REFUSED_STREAM, which invites
a resend) and the rest is ignored; `MaxHeaderListSize` (64 KB, RFC 9113 count, on what
HPACK decoded) answers 431 without the plugins. In a C callback named after a C
parameter (`length`), `Length` is the parameter: write `System.Length`. `ClientInfo.ConnectionID` tells
which connection carried a request (http.sys keys it on peer address and port).
`ShareConnection` (default on) shares a transport only between clients that judge
certificates alike (`CertPolicyKey`); netHTTP never shares for a client that judges at
all. Asking h2 caps the netHTTP transport at one connection when it is created, lifted
when an answer reports 1.x (`MatchConnectionCap`). `HTTPVersion` is shown only where
`SupportsHTTP2` and pinned elsewhere. `KeepAliveInterval` (HTTP/2 PING) on netHTTP and
OkHttp, floor applied on assignment (`MinKeepAliveInterval`).

### XSocket and AdvancedHTTP

**XSocket** (`src/engine/xsocket`, `XSocketRAL`, Delphi 11+ only: Delphi-Cross-Socket does
not compile on 10.2-10.4): server and client engine `XSocket` on the library's IOCP/epoll
loop; its units come from the project's search path (`$(crosssocket)`), never from the
package. Requests run on `PoolCount` workers (0 = four per processor) or, with
`ExecuteInIOThread`, on the IO threads (about 20% faster, a blocking handler stalls its
thread). The library only pulls response chunks, so a live stream parks a pump on an IO
thread: at most `IoThreads - 1` live at once, the rest answered whole. HEAD is written raw
with the GET's length and closes the connection; the library closes after a status >= 400;
its `MaxPostDataSize` is `RALRequestBodyLimit` on the bytes received. Bodies stay as they
came, both ways, so RAL's compression and `RALMaxDecompressedSize` are the one rule: the
server sets the body policy (`ICrossHttpServerBodyPolicy`, `APreserveEntity`), the client
`ICrossHttpClientEntity.PreserveResponseEntity`, both by `DECLARED(...)`: a library older
than them (before 2026-10-20) pre-parses forms and multipart, which the engine rebuilds
raw, and inflates gzip/deflate itself, outside that limit (measured both ways against
the library; it needs CnPack's `CnMD5`/`CnSHA1`/`CnSHA2`). The
client verifies no certificate (`SupportsCertPin` False: `svAlways`, a pin or the event
raise `rteCertificate` before sending), follows no redirect and has no response streaming.

**AdvancedHTTP** (`src/engine/advancedhttp`, Lazarus package `advancedhttpral`, FPC 3.3+
only: the unit is empty unless `RALHasAnonMethods`; the library's folder is the build macro
`$(AdvancedHTTPServer)`, else the `ADVANCEDHTTPSERVER` environment variable), **experimental**: on Windows the
library stalls a request that arrives right after an answer on a kept connection, loses
TLS bodies, and crashes on chunked request bodies; one instance per process (its stop flag
is a global); it installs its own SIGINT/SIGTERM handlers and writes to the console.
`TcpNoDelay` sets `TCP_NODELAY` on the accepted socket by reading the library's private
fields, guarded by an `SO_TYPE` check.

### The client

- **`TRALExecBehavior`** decides which thread runs the request: `ebSingleThread`
  (default) runs on the caller and fires the callback before returning; `ebMultiThread`
  starts a `TRALThreadClient` and the callback arrives on the main thread. The callback
  always gets a valid `TRALResponse`, freed after it; the error is in `AException`.
- **`var AResponse` overloads** (`ExecuteSingle`) hand the response to the caller, set
  the variable to nil first, and free it themselves when the call raises.
- `PoolConnection` (default on) keeps engines and their sockets between calls, keyed by
  `scheme://host:port`; `ShareConnection` shares transports; both on is fine. Each thread
  has its own `Request` (a copy of the creator's on first read), told apart by
  `ThreadToken`, never the OS thread id.
- **`MaxResponseSize`** (1 GB, the body as it came, before decoding): an engine receives
  into `NewResponseBody`, which raises past it (Indy, fpHTTP, netHTTP, mORMot2 in pieces,
  NgHttp2; MsQuic aborts the stream); a body a library hands over whole is dropped by
  `TRALClientResponse.SetWireBody` (`WireTooLarge`) and `SendAttempts` fails the call -
  rteOther, 6408 either way. Pieces handed over without `KeepStreamBody` do not count.
- **Resend** (`TRALClientHTTP.BeforeSendUrl`, the single funnel): `TransportError`
  (`rteNone`, `rteConnect`, `rteTimeout`, `rteCertificate`, `rteCancelled`, `rteOther`)
  decides; `StatusCode` is 0 when no answer came. A connect failure tries the next
  `BaseURL` with any method, a timeout only with an idempotent one. The budget is one
  attempt per URL; a 401 with `AutoGetToken` resends once. Test `ErrorCode <> 0`.
  Around that (`SendAttempts`), `Retry` repeats the whole call on a `RetryOn` status
  or, with `RetryTransport`, a transport error (idempotent methods unless
  `RetryNonIdempotent`, never after a streamed piece, honouring `Retry-After`), and
  `CircuitBreaker` fails at once with `rteCircuitOpen` per `scheme://host:port`.
  `RALTraceParentProvider` adds `traceparent` to every call.
- **A client that speaks for many users** (a proxy) sets `KeepCookies := False` (no jar:
  nobody's cookie goes out with another's call) and `MaxRedirects := 0` (every engine then
  hands the 3xx back instead of following it); `Execute` takes any method with an
  `OnReceiveData`. The head of an answer read in pieces carries its headers and cookies at
  the first piece (`ReadStreamHead` files them; `HeadRead` keeps the end of the call from
  filing them again), and `Params.SetCookieLines` keeps each `Set-Cookie` whole (the cookie
  params have only name and value).
- **`RALModuleProxyPackage`** (`src/modules/proxy`): `TRALUpstream` picks a server
  (smooth weighted round robin, least connections, hash ring with FNV-1a + Murmur3
  finalizer for IP and consistent hash, two random choices; backup, sticky cookie,
  passive `MaxFails`/`FailTimeout`, active `HealthCheck` thread) and holds one shared
  `TRALClient` per server; `TRALProxyModule` claims requests in `CanAnswerRoute` through
  an internal route, drops hop-by-hop headers (and those `Connection` names), replaces a
  client's `X-Forwarded-For` (`KeepForwardedChain` appends), relays a 2xx in pieces, makes
  a backend `Location` relative, retries the next server only for idempotent methods with
  nothing sent yet (503 none available, 502 none answered, 504 timeout).
  `TRALUpstream.ConnectTimeout` (5 s) bounds a server that does not answer; a refused
  one fails before it (on Windows ~2 s to another host, at once on loopback).
- **`TRALBalancer`** (`RALBalancer`, same package, which therefore requires
  `RALNetPackage`) is a `TRALServer` with its own listener on `TRALSocketLoop`, no
  engine: `bmHTTP` reads only request line and headers (`ParseHead`, RFC 9112 strict:
  CL+TE, two lengths, obs-fold, a missing Host are 400; 431, 505), streams the body both
  ways reading straight into the other side's buffer (chunked passed through, only
  followed to find the end; an answer framed by the end of the connection goes to an
  HTTP/1.1 client chunked, each read in place behind an eight-digit size, so a cut is a
  missing last chunk - the backend TLS context has `IgnoreUnexpectedEOF` off, so a FIN
  without close_notify is a cut on OpenSSL 3 too), pools backend connections per poll thread
  (`Thread.Context`), tunnels a 101, ends TLS with a context per SNI name, runs the
  server's `ppValidate` plugins on a synthetic `TRALRequest` (kept until the exchange
  ends, so `Finish` frees concurrency slots), and closes after an error answer with a
  lingering close (otherwise the RST drops the answer, always on Windows). `bmTCP`
  passes bytes with half-close and routes TLS by the ClientHello's SNI. Client and
  backend sides are two loop connections on the same thread (`Attach`): never a lock;
  a backend that fails before answering detaches first (`FailNow`) so the client can try
  the next server. Threads route by a `TRALBalancerRouting` copy that `Reload` replaces
  whole and keeps until stop; upstreams that leave use are not freed by it. A test of a
  busy port listens on every address: Windows lets a wildcard bind succeed next to a
  listener on 127.0.0.1. A head has `HeaderTimeout` from its first byte (never renewed)
  and is searched from where the last search stopped; a dot segment is 400, a coding
  before `chunked` 501, `MaxConnections` is 10000; names resolve at start and reload
  and on a thread of their own (`TRALBalancerResolver`), never on a poll thread; a
  backend `Location` is cut by `RALRelativeLocation` (boundary, one leading slash).
  `RALProxyConfig` reads an NGINX subset (unknown directive = error with file:line:col,
  an include loop too) into balancers; `TRALProxyHost.Reload` opens new ports first
  so a failing one changes nothing. The design package `RALModuleProxyDsgn` holds the
  registration and the "Test servers"/"Test port" verbs.
- **`OnBeforeExecute`/`OnAfterExecute`** run per attempt on the calling thread, always
  paired; `ACancel` fails with `rteCancelled`. `CopyProperties` carries them.
- An object that passes a method as a callback calls `DropCallbacks(Self)` in its
  destructor; `Destroy` (`WaitPendingRequests`) cancels the pending requests - a stream
  stops at its next piece, no retry or other `BaseURL` - and waits for their threads
  with no deadline: an engine reads its client until the end. A client freed from its
  own `OnResponse` does not wait for that thread.

### Which server certificate a client accepts

`TRALClient.SSL.Pins` (`fp`, `host=fp`, `host:port=fp`; resolved per connection),
`SSL.Required`, `SSL.Verify` (`svEngine` default, `svAlways`, `svNever`) and
`OnValidateServerCert` live on the client, never on an engine. The rule, in
`TRALClientHTTP.AcceptServerCert`: **the event decides, else the pin, else the engine's
verdict**; with a pin or the event the host name stops mattering (`src/engine/SSL.md`).
Engines only translate their callback into `TRALCertInfo`. `SupportsCertPin`: Indy,
netHTTP on Windows, OkHttp on Android, MsQuic; elsewhere pins raise. A refusal is
`rteCertificate`. Indy and fpHTTP verify nothing by default; their `Trusted` (pin, event
or `svAlways`) adds the host name through OpenSSL's `X509_check_host`/`X509_check_ip_asc`,
Kwik's through `RalKwik.hostMatches`. A redirect to another origin carries no
`Authorization` and only the jar's cookies (`SameOrigin`, `DropCredentials`). Per engine:
Indy `OnVerifyPeer` (leaf trusted only when `AOk and (AError = 0)`); fpHTTP `OnVerifyCertificate`, never `VerifyPeerCert`; mORMot2 resets its TLS
context per connection, ANDs the chain verdict, sets `HostNamesCsv` and
`CASystemStores` on Windows; netHTTP assigns its handler only when the client judges;
MsQuic defers validation and uses OpenSSL off Windows. A redirect never leaves TLS where
TLS is required (`TLSRequired`), on every engine.

### `RALSelfSigned` (`src/plugins/tls`)

`TRALSelfSignedPlugin` acts in `ServerActivating` (no request phase): it leaves a CA
certificate alone, renews an expiring self-signed one, creates one otherwise, and a
watcher thread renews ahead of expiry; without a server it is a generator. The crypto is
Pascal with no library (`RALBigInt`, `RALASN1`, `RALRSA`, `RALX509`, a PKCS#12 writer)
because the certificate must exist before any engine loads OpenSSL. Engines speak one
API (`RALServer.pas`): `TLSProvisioning` (PEM files, PFX, PEM text, Windows store, none),
`GetTLSCertificate`, `SetTLSCertificate`, which swaps the certificate under a live
listener and keeps the replaced one alive until the server stops; Sagui restarts its
listener (open connections drop). http.sys (`RALHttpSysCert`): needs administrator
rights, imports into `LocalMachine\My`, deletes a removed certificate's key file too.
A certificate equal to the plugin's own `.crt` is the plugin's whatever the engine says.

### One body per request, one per response

There is one decoded body per request (server) and per response (client); params read it
without copies and transforms happen at the edge, writing into the stream that goes out.

- **Ownership** (`TRALBodyOwnership`, `RALStream`): `boBorrowed` (the engine's buffer;
  a received body param is a read-only view, writing raises `emStreamReadOnly`),
  `boBorrowedWritable` (Indy's and UniGUI's `PostStream`; AES decrypts in place),
  `boOwned`, `boCopy`. Params: `BorrowStream` next to `AdoptStream`.
- **Engine API** (`TRALHTTPHeaderInfo`): in, `SetWireBody(stream, ownership)`,
  `SetWireBody(RawByteString)`, `SetWireBody(pointer, size)`, after
  `ContentEncoding`/`ContentEncription` are filled; out, `TakeWireStream` or
  `TakeWireString`, then read `ContentType`, `ContentDisposition`, `ContentEncoding`
  (they say what was done). A client request keeps its streams (`WireConsume` False) and
  never compresses a form or multipart.
- `RequestStream`/`RequestText` on a server and `ResponseStream`/`ResponseText` on a
  client are the body that arrived, decoded; on a server `ResponseText` is what the
  handler answered, decoded.
- `Answer(status, stream, type, True)` adopts the stream; `AResponse.BodyStream` writes
  directly; without the flag the stream is copied.
- **Size tiers**: contiguous up to `RALChunkAbove` (8 MB), then `TRALChunkedStream`
  blocks of `RALChunkSize` (1023 KB), then a temp file above `SpoolAbove` (off by
  default). `Param.Content` is not always a `TMemoryStream`.
- Already-compressed types are not compressed again (`RALIsCompressedType`,
  `SkipCompressedTypes`, default on).
- Work buffers are `DEFAULTBUFFERSTREAMSIZE` (64 KB); code must work when data arrives in
  more than one piece (base64, hashes, CRC). `Pointer(S)^`, not `S[1]`, to avoid a copy
  of a shared string on Delphi.

### Response streaming (`RALResponseStream`, `RALSSE`)

- **The first `Send` commits** the response (`Send`, `SendEvent`, `BeginStream`): status
  and headers go out, the body set before it is the first piece. From then on `Answer`,
  `StatusCode`, `AddHeader`, `AddCookie` and `ResponseText` raise `ERALResponseCommitted`
  while the handler runs (`ProcessCommands` unguards when it returns). `OnResponse` fires
  once, at the commit. `SendEvent`/`BeginStream(True)` make the default JSON type
  `text/event-stream` and add `Cache-Control: no-cache` and `X-Accel-Buffering: no`.
- **Channel and writer**: `TRALResponseStream` (ref-counted, `IRALResponseStream`) holds
  the lock, the chunked framing and an optional compressor; each engine gives a
  `TRALStreamWriter` (`WriteHead`, `WriteRaw`, `WriteEnd`, `Alive`, `Flush`; `Chunked`,
  `FramesItself`, `HeadOnly`, `SendTimeout`) through `CreateStreamWriter` and says
  `SupportsLiveStream`. No writer = **buffered**: the pieces go out whole at the end.
  Live: fpHTTP, Indy, Sagui, CGI (FPC), Synopse `smThreads` with a mORMot2 that has
  `BeginChunkedResponse` (`{$IF DECLARED(THttpServerChunkedState)}`; the change is in
  `.agents/MORMOT2_PR_STREAMING.md`). Buffered: Synopse `smAsync`/`smHttpSys`, UniGUI,
  MsQuic, Kwik, Delphi CGI.
- After the handler, the engine calls `FinishStream`: it releases the request
  (`Finish`, the concurrency slot), then ends the stream, or waits while `Detach` holds it
  (SSE pings every `StreamKeepAlive`). `AWait=False` is for a **pull** engine (Sagui:
  libmicrohttpd pulls from a queue; a route marked `Streaming` runs on its own thread,
  the callback waits only for the commit).
- An error after the commit sends `event: error` on SSE, then aborts without the last
  chunk (how HTTP says the body was cut). The cipher refuses a stream (500);
  `TRALConcurrencyPlugin.MaxStreams` is a 503; `Active := False` closes open streams.
- **Compression** only with `TRALCompressPlugin.CompressStreams` (default off): gzip or
  deflate flushed per piece (`TRALStreamCoder`, `CreateStreamEncoder`; window 12 /
  memLevel 5, ~30 KB per open stream; nil before Delphi XE2).
- **Client**: `OnReceiveData` / `OnServerEvent` (and `Get`/`Post` overloads taking one)
  read a 2xx answer in pieces through `TRALClientStreamSink`, which the engine writes
  into instead of its body stream and which reads the head at the first piece
  (`ReadStreamHead`). Decoding is piecewise (`CreateStreamDecoder`; the offer drops zstd
  and brotli), the body is not kept unless `KeepStreamBody`, a call that handed a piece
  over is never resent, `ACancel` fails it with `rteCancelled`, and `RequestTimeout` is
  time without data (mORMot2's client waits a read for its connect timeout). Live: Indy,
  fpHTTP, mORMot2; netHTTP, OkHttp, MsQuic and Kwik hand the body over whole at the end
  (netHTTP exposes no response before `Execute` returns).

### WebSocket (`RALUpgrade`, `src/modules/websocket`)

- **The core only hands the connection over** (`src/core/RALUpgrade.pas`): a route
  handler answers 101 and sets `TRALResponse.Upgrade` (a `TRALUpgradeHandler`, counted
  by reference); after `FinishStream` the engine calls `TakeUpgrade` (it finishes the
  request, so an upgraded connection never holds a concurrency slot), writes
  `UpgradeHead`, wraps its connection in a `TRALUpgradeTransport` (push: `Write` from
  any thread, `Close`, the engine calls `Feed` with what arrives) and calls `Release`
  after `Detached`. `TRALBlockingUpgradeTransport.Run` is the loop of the engines whose
  thread blocks (wait readable, read under the transport's lock - TLS shares one state
  for both directions - feed). `SupportsWebSocket` (class, default False) and
  `WebSocketAvailable` (per mode); a route with `WebSocket` on a server that cannot
  raises in `SetActive` (`ecWebSocketUnsupported`).
- **Engines**: Indy and fpHTTP keep the connection on the thread of its request
  (fpHTTP's pool grows; TLS works, the 101 goes on the socket and a silent
  `TRALfpHttpResponse` stops fcl-web writing after it); mORMot2 `smThreads` the same
  (`TRALThreadHttpServer.Process` keeps the socket in a threadvar; read the bytes
  mORMot2 buffered with `SockInPending(-1)`/`SockInRead(..., False)` - with
  `UseOnlySockIn` True it loops); `smAsync` runs the pipeline in
  `TRALAsyncConnection.DecodeHeaders` for a WebSocket route (`IsWebSocketPath`), sets
  `hrsUpgraded` and feeds `fRd` from `OnRead` (no thread; `AfterWrite` must test
  `hrsUpgraded`, not the handler, or the 101 closes the connection); a refused
  handshake there is mORMot2's rejection with the status, headers dropped. `smHttpSys`,
  Sagui, UniGUI, CGI, MsQuic, Kwik: no WebSocket.
- **Frames are RAL's** (`TRALWSCodec` in `src/net/RALWebSocket.pas`, no I/O): messages
  joined from fragments, control frames between them, UTF-8 checked (1007), close codes
  checked, `MaxMessage` (1009, also after inflating), permessage-deflate without context
  takeover (the server's answer asks it of both sides; a message is compressed alone, so
  nothing is kept between messages). `TRALWebSocketChannel` is the old byte channel of MQTT.
- **The package** (`RALModuleWebSocketPackage`, requires `RALNetPackage`):
  `TRALWebSocketModule` + `TRALWebSocketRoute` (the handshake after the whole pipeline:
  426 for a plain GET, 400, 403 by `AllowedOrigins` - empty is the route's own origin
  behind authentication, any on a public route -, subprotocol by the route's order,
  `OnHandshake`), `TRALWebSocketConnection` (every send, ping, pong and close only
  queues into the connection's outbox, bounded by `MaxQueued`; a process-wide pool
  of writer threads, `RALWSMaxWriters` (64), drains it, one writer per connection at
  a time, one batch per turn; no lock of the connection is held for I/O, only
  `FWriteLock`, which `Detached` takes after the transport closed so the engine
  never frees it under a write. Past the bound a hub send closes with 1008 at once,
  `Send` first waits `SendTimeout` for room - the back-pressure of a producer),
  `TRALWebSocketHub` (broadcast, users, groups; never under the hub's lock, frames
  coded once per kind and shared by reference), one clock thread per process for
  keep-alive pings and close handshakes (`RALWSCloseTimeout`, which also cuts a
  writer stuck on a client past its bound).
  `TRALWebSocketClient` is on RAL's sockets (TLS rule of `TRALClient`, proxies,
  reconnection). Hubs: `TRALHubModule` (JSON protocol in `RALWebSocketHub`'s header,
  `Methods`, `Emit` by scope, `ralhub.js` served by the module), `TRALHubClient`,
  `TRALHubBackplane`; the MQTT one is `RALModuleWebSocketMQTTPackage`.

### Params, compression, cookies

- `TRALParams` holds query, header, body, field, cookie and file params, with a name
  index (the first param of a name wins, a route param before any); received headers
  stay as text until looked up, as the bytes they are (no UTF-16 round trip). The index
  hashes with `RALKeyedHash` (HalfSipHash-2-4, a key drawn per process, A..Z folded as
  `RALSameName`): names a client picks cannot share one chain. A form field without `=`
  is a name with an empty value.
  A name repeated in a query or urlencoded form is one param whose `Values` hold
  every value (`AsString` the last non-empty, as before; `ValuesOf` also joins
  multipart parts); setting the value makes it one, `AssignParamsText` writes them
  all back, and an engine handing decoded pairs files them by `AddReceivedParam`.
  Every engine files a param by where it came from, decoded once. A value derived from
  the token **replaces** what the client sent (`ReplaceParam`). A received multipart
  part's `FileName` is only its last component (`TRALMultipartFormData.RawFilename`
  keeps what was sent); a delimiter counts only at the start of a line.
- `StringToStream`/`StreamToString` move the bytes as they are, never through the
  ANSI code page (`StringToBytes` is the one that converts, by name).
- `AddValue` leaves `rpkNONE`, which is never sent: use `rpkBODY`/`rpkFIELD`.
- A lone `rpkBODY` param travels as the raw body without its name and arrives as
  `ral_body` (`Body`); DBWare relies on that - read with a fallback (by name, then
  `Body`). A lone form field travels as `name=value`. Typed params (`rptDouble`...) keep
  their marker in the `Content-Type` (`TRALParam.MediaType` ignores parameters).
- Header separators differ by engine (`Name: Value` vs `name=value`):
  `FindHeaderNameSeparator` decides from the data. Headers are not URL-decoded. CR, LF and
  NUL are stripped from outgoing header and cookie values (`RALSafeHeaderText`).
- **Compressors, storages, engines and drivers register themselves** in
  `initialization`: an algorithm exists only if its unit is linked; lookups keep the
  class (no `GetClass`); every unit unregisters in `finalization` (the IDE reloads
  packages). The server's `CompressType` wins; `ctNone` follows `Accept-Encoding`
  (RFC 9110: `q=0`, `identity`, 406 only when identity is refused). `Accept-Encoding` is
  always sent; `Content-Encoding` only on a compressed body. `Compress`/`Decompress`
  rewind the stream themselves. `ctDeflate` is raw deflate on both compilers (reading
  accepts zlib too). A coding whose unit is not linked is never written.
- Limits: `TRALLimitsPlugin.MaxRequestSize` (413) is opt-in, but the engines that hold
  a body stop at `RALMaxRequestBody` (1 GB) without it, and a client at
  `MaxResponseSize` (1 GB);
  `TRALBinaryWriter` refuses a size the stream cannot hold. `RALMaxDecompressedSize`
  is on (1 GB, 0 = none): one global every decompression checks, request bodies
  included, which any server inflates by `Content-Encoding` before authentication.
- **Cookies**: a response cookie is an `rpkCOOKIE` param; one named `Set-Cookie` holds a
  whole line (`AddCookie(TRALCookie)`), each on its own header, plain ones get `Path=/`
  and `Expires` from `CookieLife` (minutes). A received cookie is a param named after
  it; `GetRALCookie` reads both shapes. A client's `Cookie` header is built only by
  `TRALParams.CookieHeaderText`: the jar's cookies (one jar per `TRALClient`, engines
  lock it) then the application's, the application winning for a name; the libraries'
  own jars are off.
- **The client's own jar** (`RALCookieJar`, `TRALClient.Cookies`): an engine whose
  library keeps none (`NewCookieJar` nil: fpHTTP, InProc, mORMot2, NgHttp2, MsQuic...)
  uses `TRALCookieJar` while `KeepCookies` is on; Indy and netHTTP keep their own and
  leave it empty. It stores by RFC 6265 section 5 (host-only, `Domain` only when the
  host matches it and is not a single label, `Path` and the default path, `Secure` -
  https, wss, inproc and loopback count as secure -, `Max-Age` over `Expires`, a past
  date or `Max-Age <= 0` deletes, 50 per domain and 3000 in all, oldest out; no public
  suffix list). `SendAttempts` (the funnel) lends the jar's cookies for the URL to the
  request as plain `rpkCOOKIE` params that the application has no cookie of, calls
  `SendUrl`, takes them out again and files the answer's `SetCookieLines` under
  `FJarURL`, the address the answer belongs to; so the engines need no code. An engine
  that follows a redirect inside its library tells the funnel at each hop
  (`RedirectCookies`: files the 3xx's `Set-Cookie`, gives the `Cookie` text of the next
  hop, moves `FJarURL`): fpHTTP does all of it; mORMot2 fixes the header of its hops, so
  it only files and moves. Jar text goes through `TStrings` of `name=value`, so a value
  that is not UTF-8 does not survive. Test: `.agents/local/testes/cookies`.

### Authentication

- Every scheme is a `TRALClient*`/`TRALServer*` pair over `TRALAuthClient`/
  `TRALAuthServer`: Basic and JWT (`RALAuthentication`), Digest (`RALDigest`, RFC 7616,
  stateless HMAC nonce, `stale=true`, replay cache), OAuth2 (`RALOAuth2`: issuing with
  PKCE S256 and token rotation, validating locally, by JWKS or introspection,
  `RouteScopes`). OAuth 1.0a is gone.
- Client contract: `BeforeSendUrl` knows no scheme; `Prepare` (under the authenticator's
  lock, fetches tokens), `SetAuthHeader`, `HandleChallenge` (one resend per call).
  `TRALAuthTransport` reaches the network through the same engine and TLS policy. One
  authenticator is shared by many clients: its state is guarded by
  `TRALAuthClient.Lock`, held across `Prepare`, so N clients fetch **one** token, and
  `SetToken` publishes nothing until it is known good. `GetClaim` reads a claim safely.
- Server: challenges are appended to one `WWW-Authenticate`; `DecodeAuth` runs whenever
  an authentication plugin exists; Indy's own 401 handling is refused
  (`SelectAuthorization`).
- JWT: verified over the token's own bytes; `alg` it does not know is refused; `Leeway`;
  `aud` arrays; RS/ES keys through `RALJWS` (OpenSSL 1.1.1+, loaded on first use).
  The token route: a request posting credentials goes to `OnGetToken` even with a Bearer;
  a Bearer alone renews; **no `OnGetToken`, no token**; an empty `SignSecretKey` answers
  500. Dates go through `RALDateTimeToGMT`. Callbacks are `of object`.
- Secrets are compared in constant time (`RALSameSecret`, `RALSameBytes`).
- **Identity and authorization**: an accepting authenticator fills `ARequest.Identity`
  (Basic/Digest `OnGetRoles`; JWT/OAuth2 `RolesClaim`, read by `RALIdentityFromClaims`).
  After `arAccepted`, `TRALAuthServer.ProcessRequest` asks `RALRouteAuthorized`: route
  (else group) `Roles`, and for a `Policy` the `PolicyPassed` mark that
  `TRALAuthorizationPlugin` sets in `ppAuthResult` - so a policy with no plugin, or an
  unknown name, is 403 (fail closed). With no authenticator nothing is asked.
- JWT `Keys`: the kid of the token picks the key and the key the algorithm (a first
  `Token :=` read only finds the kid); the newest active key signs. `RevocationStore`
  keys are `jwt.jti:<jti>` and `jwt.sub:<sub>` (unix second, `iat <=` revoked), shared
  with `TRALServerOAuth2`; linked, every token gets `jti` and `iat`.
- `TRALOIDCLogin` (priority 600, its own routes, `SkipAuthMethods = [amALL]`) keeps
  state/nonce/PKCE single-use in a `TRALKeyValueStore`; `RALOAuth2Fetch` is the shared
  outbound request (picks a linked client engine, netHTTP first; a failure is status 0,
  never an exception). Its certificate rule is the component's `FetchSSL` (TLS required,
  `svAlways`) and `OnValidateFetchCert`: those requests bring keys and verdicts, so they
  never go unverified by default; no redirect is followed with a secret. Password hashes
  (`RALCryptoPasswordPackage`) and TOTP (`RALOTP`) are pure Pascal; the unit is
  `RALPassword`, never `RALPasswordHash` (a unit named like a function breaks calls).
- **JSON, BSON, errors, libraries** (`src/common`): `RALJson` is RAL's own parser and
  writer on every compiler (no backend, no define); `TRALJSONValue`, `AsInteger`,
  `AsFloat` and `JsonType` remain as the old names. Parsing stops at
  `RALJSONDefaultMaxDepth` (512, `MaxDepth := 0` for none; BSON the same); freeing a
  tree and `ToJSON` never recurse, so no accepted tree can overflow a stack. An
  object above 8 members keeps a hash index of its names (lookups only read: a
  shared tree stays safe to read from many threads). Text becomes a double through
  `RALFloatText.RALParseDouble` (Eisel-Lemire, exact decimal fallback, integers only:
  the same bits on every compiler and FPU mode) in JSON, BSON, `RALTryStrToFloat`,
  YAML, CSV, config, objects, DB params; the RTL reads only what it does not take
  (blanks, INF/NAN, an overflow keeps each caller's old answer). The RTL writers do not
  identify a double: `FloatToStr` is 15 digits, and `FloatToStrF(..., 17)` is wrong on
  Win64 and 15 digits on FPC. `RALBSON` reads and writes BSON
  through `TRALJSON` (canonical mode, the default, gives Int64 and other BSON types as
  extended JSON: `{"$numberLong": "..."}`); `TRALBSONStreamWriter` writes element by
  element into a stream, filling lengths in by seeking back (the BSON storage writes a
  dataset a record at a time, a double as its exact bits: the 17-digit text does not
  come back to the same double on 64-bit RTLs, and the reader still goes through it).
  Errors are `ERALException` (`RALExceptions`)
  with a stable `ErrorCode` from `RALErrorCodes`, and a coded message starts with
  `[RAL <code>]`; a class that must stay below another library's exception (fpHTTP's
  `ERALfpConnectionClosed` is an `EHTTPClient`) keeps a plain message. Shared libraries
  load through `RALDynLibs` (`TRALDynLibs`, one handle per object; `TryBind` leaves a
  missing symbol nil); `RALTLS` keeps its candidate-name loader on top of it.
- Unit names in `uses` keep the file's case (`RALMIMETypes`): FPC on Linux looks for the
  file by the name as written, or in lowercase.
- A Linux-only block tests `RALLinux` **or** `RALLinuxFPC`: FPC on Linux defines only the
  second (`RALOpenSSL` found no libcrypto there while it tested the first).

### Security

- The security lists are on every request: ask a list only when it can answer yes
  (`IsEmpty` without a lock). `TRALStringListSafe` is a map by `RALKeyedHash` (keys as
  `RALSameName`) in the order entries were added or touched, no longer a `TStringList`:
  compound operations hold its `Lock` across the entry methods (`Find`, `Insert`,
  `Touch`, `Delete`, `First`/`Next`); `AddObject` says whether it inserted. A new
  address is not a flood. A verb outside `AllowedMethods` is 405 and
  counts nothing.
- `TRALWebModule`: an empty `DocumentRoot` serves nothing; a relative one is taken from
  the executable's folder; paths with `:`, a byte below 32, a segment ending in a dot or
  blank, a device name in any segment (with any extension: `NUL.tar.gz`, COM0-9 and the
  superscript digits, `CONIN$`) or `~` short names are refused or judged by their long
  name; with a `Domain`, the rest of the path is joined to the Domain's folder and must
  stay under it once resolved (`..\` is a separator to Windows, not to `FixRoute`);
  `BlockedExtensions`, `FollowLinks`, `CacheControl`, ETag/304/Range, `ServePrecompressed`
  (the `.br`/`.gz` copy judged by `FollowLinks` and `MaxFileSize` too), `MaxFileSize`;
  sessions only where a handler asks (`OpenSession`), `SameSite=Lax`, at most
  `MaxSessions` in memory (past it a new browser gets 503; nobody's is dropped).
- `HideErrorDetails` (default True) hides exception text in 500s; `TRALServer.ErrorText`
  is the one rule, also for modules. The error pages name no version of
  RAL or of the engine. The status page (`ShowServerStatus`, `ServerStatus` empty) names
  both on purpose; a `ServerStatus` of one's own hides them, or takes
  `%ralversion%` and `%ralengine%`.
- The AES body cipher is AES-CBC with an IV and an HMAC checked in constant time. The
  key is PBKDF2 of the text by default (`RALCriptoKeyDerivation`, `RALCriptoKeySalt`,
  both process-wide and the same at both ends; `rkdNone` refuses a key shorter than
  the AES size). Each exchange carries `Encription-Nonce` (Unix seconds + random hex,
  `RALCriptoNonce`, one per attempt from `TRALClientHTTP.PrepareCripto`, also on the
  auth transport); the MAC covers `RALCriptoContext` (direction, method, nonce; an
  answer adds its status through `CriptoStatus`) put in `CriptoOptions.AuthData` by
  both ends, never sent. `TRALCriptoPlugin.Required` (default on with a `Key`): 415
  for a body in clear, 406 without `Accept-Encription`, 400 for a nonce outside
  `ReplayWindow` or an encrypted body seen before (`ReplayCacheSize`, two
  generations, the nonce taken only after its MAC passed). `CriptoOptions.Required`
  on the client: an answer below 400 in clear raises `ecCryptAnswerPlain`; errors
  before the cipher (413, 429...) stay plain. The path is not in the MAC (engines
  and proxies spell it differently), and `TRALMethodOverridePlugin` breaks it: send
  the real method.
- Every AES block of RAL (`RALCriptoAES`, `RALAESGCM`, the PKCS#12 writer, the
  WhatsApp ciphers) goes through `RALAESCore`, in constant time: AES-NI where CPUID
  says so and the compiler takes x86 assembler (`RALAsmX86`/`RALAsmX64` in
  `PascalRAL.inc`: Delphi Win32/Win64, FPC i386/x86_64; the AES instructions are
  `db` bytes, only xmm0-5 and registers volatile on both ABIs), else a bitsliced
  Pascal AES after BearSSL's `aes_ct` (Delphi's LLVM targets, ARM). No table is
  indexed by a secret byte. Both paths give standard AES, checked against FIPS-197,
  SP 800-38A/D and OpenSSL; `RALAESAllowHardware := False` forces the Pascal path
  (tests). Loads and stores go byte by byte (no unaligned word access on ARM).
  `TRALCriptoOpenSSL` is the same IV + CBC + HMAC format on OpenSSL's AES, readable
  by `TRALCriptoAES` under `rkdNone` without `AuthData`. GHASH stays bit by bit with
  masks (constant time, and now the cost of GCM).

### The server's own address

`TRALServer.GetServerAddress(rimIPv4 | rimIPv6)` reads `IPConfig` and asks the OS
(`RALNetwork`), never the engine: a fixed bind answers itself, the default bind answers
the source address of the default route (IPv6: the stable address). CGI, Synopse
`smHttpSys` and MsQuic override it.

### DBWare

- `TRALDBConnectionPool` (`RALDBPool`) sits between `TRALDBModule` and the driver; routes
  take a connection with `AcquireDatabase` and release it in a `finally`; off by default.
  Drivers implement `Connect`, `Disconnect`, `IsConnected`, `ResetSession` (FireDAC and
  Zeos roll back; sqldb commits each statement), `TestConnection`, `ValidationSQL`. An
  exhausted pool answers 429. `FetchQuery`/`FetchConnection`/`Dismiss` hand the library's
  own component to application code (`NewNativeQuery` of the driver): `Dismiss` rolls back
  before `Release`, since the `ResetSession` of sqldb would commit what is pending.
  `PoolOptions.ResetFullSession` (off) adds
  `TRALDBBase.ResetFullSession` on release, in the base class by `DatabaseType`:
  PostgreSQL `DISCARD ALL` then the `source = 'session'` settings of `pg_settings` read
  once at the first acquire (`KeepSessionSettings`), Firebird `ALTER SESSION RESET`
  (measured on 5.0, FireDAC and sqldb), both then `OnAfterConnect` again with no request;
  MySQL disconnects (no driver has `COM_RESET_CONNECTION`). PostgreSQL and MySQL untested
  here (no server).
- `OnValidateSQL` is the application's say on wire SQL and on the catalog queries of
  `gettables`/`getfields`; unassigned, `AllowAnySQL` (default False) decides, so a new
  module refuses every client statement (403, `RALDBCheckClientSQL`). The FireDAC DAO has
  the same pair plus `OnValidateApplyUpdates`.
- `CharacterSet` empty = the driver's choice (UTF8 on Firebird).
  `TCustomBufDataset.CreateDataset` opens the dataset: do not open it again.
- The wire: NUMERIC/DECIMAL travel exactly as `sftBCD` (digits as text); dates keep
  milliseconds; a memo is text (UTF-16LE in BIN); a byte off the wire cast to an enum is
  checked first (`RALIsFieldTypeOrdinal`, `ReadEnum`), and a field size too
  (`RALIsFieldSize`: a text up to `RALMaxStringFieldSize`, 1 MB). Raw JSON matches
  members to fields by name. `RALLegacyWire` writes what an
  older RAL reads. `getsqlfields` carries `NativeDriver`, so persistent fields match a
  native load.
- Memtables: `ApplyUpdates` and `ExecSQL` raise on failure; a statement that does not
  affect exactly one row is an error unless `CountUpdatedRecords` is off; persistent
  fields are kept on a native load; the schema is asked once per SQL text.
- **The envelope is version 2** (`TRALDBSQLCache`): a direction byte per param, the
  outputs and the result sets after the first in each answer, `etProc` (SQL holds the
  procedure's name), a transaction flag. Version 1 is read, and answered in kind;
  `RALLegacyWire` writes it and then refuses `etProc` and outputs.
- **Transactions**: `TRALDBBase.StartTransaction`/`Commit`/`Rollback`/`InTransaction`
  (base: `Commit`/`Rollback` do nothing, `StartTransaction` raises). Drivers commit a
  statement unless a transaction `StartTransaction` opened is pending; `ResetSession`
  undoes one left open. `TRALDBModule.AutoCommit` (default True) commits per statement;
  False, or a cache with `Transaction` (the client queue,
  `TRALDBConnection.StartTransaction`/`Commit`), makes the request all or nothing and
  answers the others `emDBRolledBack`. Nothing is kept between requests.
- **Stored procedures**: `ProcOptions.Enabled` adds one route, `<Route>/:ral_procname`
  (removed when off). The catalog is the list (`GetProcInfo`, cached `CatalogLife`
  minutes); `ExecProc` picks the syntax from database and kind; outputs go back in the
  params, rows as result sets (`NextResultSet` on FireDAC). Rules in `CheckProc`
  (`FindProc`: Enabled, the name, `Filter`, catalog, `Schemas` - a qualified name only
  for a listed schema, never a system one when empty; `AcceptProc`: types,
  `OnValidateProc`, its values win). The catalog keeps only answers whose names are all
  the procedure's (at most 1024). The HTTP route hands the catalog the client's names
  and makes `TParams` only of the procedure's params: Delphi's `TParams.Items` looks
  each name up again after every change, cubic in a client-sized list (the envelope
  reads a statement's params inside `BeginUpdate`, `TRALDBSQLCache.ReadParams`).
  A plain HTTP answer is the storage of `Accept`, `ProcOptions.Storage` or JSON; outputs
  are a one-row dataset (`OutputsDataset`, each driver's memtable; JSON when there is
  none); several datasets are `multipart/mixed` (`TRALMultipartEncoder.MediaType`).
  Zeos binds through `ParamByName` (Zeos 8 has `TZParams`, not `TParams`).

### Data API (`RALDBCrudModule`)

`TRALDBCrudModule` links to a `TRALDBModule` (driver and pool) and serves `Resources`
over tables: every SQL is generated with params, and every name of the URL is matched
against the catalog (`RALDBTableInfo`, read from each database's own catalog, so it is
the same through every driver). Filters (`RALDBFilter`): simple syntax and RQL into one
tree (RQL nests at most `RALDBFilterMaxNesting`, 64, groups; `sort()`/`limit()` leave
no node, so inside a group they are a 400). A generated key comes
back with the row: `insert ... returning <keys>` where the dialect has `InsertReturning`
(Firebird, PostgreSQL: never `lastval()`, which a trigger's sequence moves), else the
dialect's `InsertedKeysSQL` (SQLite by `rowid`, MySQL by its auto-increment column and
`last_insert_id()`); a key it cannot tell answers 201 without a body, also when that
read back fails after the row went in (SQLite `WITHOUT ROWID`). Drivers ask MySQL
for `last_insert_id()` only after what may set it (`RALDBMaySetLastId`: INSERT, REPLACE,
LOAD, CALL, a text naming `LAST_INSERT_ID` or holding two statements). A request holds
the resource's catalog (`TRALDBCrudCatalog`, counted) until it ends: a newer one never
frees it. Tenants: column (added to every statement), schema (`search_path`/`USE`,
undone on release; a connection whose undo fails is closed, `ReleaseDatabase(.., True)`)
or database (a pool per tenant, a `TRALDBConnectionPool` descendant; `FLock` is never
taken while a pool's lock is held, and an idle pool is freed outside it once no
request holds it). Swagger asks a route `TRALBaseRoute.OpenAPISchemas` (core, default False); a
`TRALDBCrudRoute` answers with `ResourceSchema` from the catalog (a connection taken
with `AcquireDatabase(nil, nil)`, nothing when it fails), and the IDE verb "Read
columns" is `ReadColumns`. SQLite's catalog reads size and scale from the declared
type (`varchar(60)`); a key column is never null in a schema. Names keep the catalog's
spelling (Firebird's `ID`: the dialect quotes them, and a quoted name is case
sensitive). The URL filters and sorts only by columns `CanFilter` allows (readable,
not `TenantField`); a decimal travels with every digit (`RALDBDecimalText`, ftFMTBcd
params) and a blob as base64 both ways.

### Objects (`src/modules/objects`, `src/modules/controllers`)

`RALModuleObjectsPackage`: the core only gained extension points - `TRALBaseRoute`
`BodyClass`/`ResponseClass`/`OnReplyObject`/`ValidationRules` (`HasCoreHandler` counts
`OnReplyObject`), `CreateObjectRoute`, and the hooks `RALObjectRouteRunner` and
`RALObjectSchemaProvider` (Swagger asks the second; nil = the package is not linked,
and an object route answers 500). Traps:
- `TPersistent.Create` is not virtual: classes created by name go through
  `RALCreateObject` (`TRALObject` and `TComponent` virtually, others through
  `RALObjectFactoryHook`, which `RALObjectRTTI` fills with the RTTI constructor).
- Property order is `GetPropList(..., False)` on both compilers; names go through the
  registry (`RALRegisterPropertyName`), then `RALPropertyNameHook` (attributes), then
  `Naming`. Strings are read with `GetUnicodeStrProp` (FPC) / `GetStrProp` (Delphi).
- Numbers are written by `TRALJSONTextWriter` (15 digits when they read back the same,
  else 17), not by `TRALJSON.ToJSON`; `RALJSONNumberText` gives a parsed number its
  own digits (trailing decimal zeros dropped) and does the same only for an exponent
  (CSV, YAML in `src/common/RALYAML`).
- q values and other decimals parse with a '.' format, never the machine's locale.
- Names are worked out once per class (`RALObjectProps`, a `TRALClassCache`: a snapshot
  read without a lock, rebuilt after `RALRegisterPropertyName` or a new attribute hook);
  the attribute rules and the validation patterns (`RALPatternMatch`, up to
  `RALMaxCachedPatterns`) are compiled once too. Never a lookup per member and request.
- A value is converted before its setter runs (`RALJSONToOrdinal`, `RALTextToOrdinal`,
  `RALJSONToFloat`): one that does not fit the type (1.5, 300 in a `Byte`, an unknown
  enumeration name) raises `ERALObjectJSON` naming the member, never -1 or a cut value.
  A null with `naClear` frees the old object only when nil went straight to a field
  and it is not a component with an owner. A dataset row that raises is cancelled.
- Controllers: among routes of equal weight the first wins, so literal paths are
  registered before `{param}` ones; a generic method may not use an implementation-only
  type (E2506), hence `TRALProxyInvoker` in the interface section. A route keeps its
  `TRttiMethod` (each overload its own route). The object an action returns is freed
  after the answer unless it is the request, the response, the controller, a body it
  was handed, a controller field's value, a component with an owner, or the action has
  `[KeepResult]`; a procedure answers 204 only when it answered nothing itself.
  `[FromPath]` reads only a route param and `[FromQuery]` only the query (no attribute:
  either, then a form field): a header or cookie of the name never stands in
  (`[FromHeader]`, `[FromCookie]` read them).

### XML and SOAP (`src/modules/xml`, `src/modules/soap`)

`RALModuleXMLPackage` (pull reader, writer, DOM with paths, `RALStorageXML`; requires
`RALStoragePackage`) and `RALModuleSOAPPackage` (requires XML). The core only gained
extension points (`DefaultContentType`, `prtXML`, `TRALClientClass`, storage-link
virtuals). The reader counts every entity expansion in `MaxEntityExpansion` each time
it is read (general and parameter entities, a `%` written as `&#37;` included) and DTD
defaults in `MaxAttributes`; what a document declares or binds by name is found through
`TRALXMLNameIndex` (keyed hash), never by a scan. SOAP refuses a DOCTYPE before reading
it (`TRALSOAPReaderOptions.AllowDocType` False; the client the same). The SOAP module
picks the operation in `CanAnswerRoute` from the head of the
envelope, before authentication, and keeps its own routes out of `Operations`;
`Operation.Headers` names a header block by namespace and local name (Clark notation;
a bare name is in the operation's namespace), case sensitive; every
exception becomes a `Fault`. The charset comes from the `Content-Type` header as it
arrived. The WSDL has one binding per style (WS-I). `TRALSOAPClient` descends from
`TRALClient`, sends uncompressed, builds the payload on the caller's thread. FireDAC's
`sfXML` is MSXML (COM): XML save/load are wrapped in `CoInitializeEx`. Loading a storage
into a `TBufDataset` merges the change log (`RALStoragePosted`/`RALStorageLoaded`).
`RALXMLC14N` is Canonical XML 1.0 and exclusive C14N over the DOM, iterative; the
apex of a 1.0 subtree takes its ancestors' `xml:*` (RFC 3076 2.4; libxml2 does not, nor
does it honour `#default` in the PrefixList: check against the RFCs, not against it).
WS-Security (`RALWSSecurity`, `RALWSSecurityAuth`): the envelope is parsed once
(`TRALSOAPEnvelopeInfo.LoadDocument`, shared by the authenticator and the operation), a
header block an authenticator processed whole is marked (`MarkUnderstood(ABlock)`, the
element itself: a `wsse:Security` that also carries a Signature is not) so mustUnderstand
does not fault, a nonce is its decoded bytes (the replay key), and a refusal is answered
as a fault through the core hook
`TRALAuthServer.AnswerRefusal` (every authenticator is asked; none answers: 401/403).

### Protocol Buffers and gRPC (`src/modules/protobuf`, `src/modules/grpc`)

- `RALModuleProtobufPackage`: `tools/ralprotoc` (on `RALProtoSchema` + `RALProtoCodeGen`)
  writes a unit per `.proto` - a class per message on `TRALProtoMessage`, no RTTI; enums are
  `type Integer` plus constants (open enums keep unknown numbers; a constant that would hide
  an RTL name, `HIGH`, gets its enum's name in front); unknown fields are kept and written
  back; JSON is the proto3 mapping, with the well-known types' own forms in `RALProtobufWKT`
  (generated once, then given its JSON by hand). Generated units register their classes
  (`RALProtoFindMessage`, for `Any`). On Delphi `UTF8String + AnsiChar` goes through the
  ANSI page: bytes are appended with `RALProtoAppendByte`. NaN/Infinity come from `Math`,
  never from a division (FPU exception). A map entry is appended as read and the earlier
  ones of a key go in one hashed pass (`DropDuplicateKeys`, from the generated `EndMerge`);
  the reader grows by doubling only the repeated fields inside the message `MergeFrom`
  is reading (its address range: never a local) and cuts them when it ends; the string fields of proto3 and editions are read
  with `ReadVerifiedString` (UTF-8 checked, proto2 not); nested `Any` values share one
  `MaxDepth` (a threadvar of `RALProtobufWKT` and `TRALProtoReader.Depth`; an Any keeps
  the `MaxDepth` of the reader that brought it), and their conversion to JSON holds at
  most `RALProtoMaxNestedAnyBytes` (64 MB: each level keeps its own copy). A change to
  what `RALProtoCodeGen` writes means running `ralprotoc` again on `RALWhatsAppProto`
  and the suite's units, and editing `RALProtobufWKT` by hand.
- `RALModuleGrpcPackage`: `TRALGrpcModule` claims `POST /pkg.Service/Method` of a gRPC
  content type in `CanAnswerRoute` (internal route); gRPC-Web and gRPC-Web text put the
  status in a trailer frame and run on every engine; native gRPC needs trailers
  (`TRALNgHttp2Server`), and an answer with no message puts `grpc-status` in the headers.
  Client and bidi streams are half duplex. `TRALGrpcClient` reads replies through
  `OnReceiveData` (live) and raises `ERALGrpcError` for a status other than OK.
  `MaxMessageSize` (4 MB) bounds a frame and what a gzip one inflates to
  (`RALGrpcGunzip` writes into a sink that refuses past it); an error raised while
  a piece is read is kept by the call, since the engine would only report a
  transport error.

### Templates, JSON-RPC and MCP (`src/modules/web`, `jsonrpc`, `mcp`)

- `RALTemplate` (`RALModuleWebPackage`): `TRALTemplateEngine` finds templates (`AddTemplate`,
  `OnLoadTemplate`, files under `TemplateRoot`) and keeps them compiled per name and
  indentation in a sorted table `Find` reads with no lock (a change publishes a new one);
  a replaced compiled tree is retired, not freed (another thread may be rendering it);
  `WatchFiles` asks a file's date at most once per `WatchInterval` (2 s), since `Find`
  runs for every partial of every item. `TRALMustacheEngine` passes the whole official `mustache/spec` but lambdas;
  the parser works on line tokens (standalone lines, block reindentation). Data views
  (`TRALTemplateData`) borrow the data; `RALTemplateDB` walks a dataset with one record view.
- `TRALViewModule` (`RALViewModule`): routes of `TRALViewRoute` render a template with
  two data items (the module's own - `params`, `htmx`, `csrf_*` - and the route's
  `TRALViewContext`); an HTMX request that is not boosted gets no layout; `Vary:
  HX-Request`. A `TRALTemplateData` bound inside a map is shown through
  `TRALTemplateDataProxy`, so maps nest.
- Web sessions: `wssMemory` keeps the shared object in 16 locked lists (`EndSession` marks
  it ended, the sweep frees it after a minute: another request may hold it); `wssStore`
  and `wssCookie` build one `TRALWebSession` per request (kept by the request's address,
  freed by a finish handler); a store session writes through on every change, a cookie
  session goes out from a wire handler (`AES-256` + HMAC through `TRALHashes`,
  `id.issued.values`), so only `OpenSession` (which has the response) may change it.
- `TRALCSRFPlugin` (`ppProcess`, 650, after the body is decoded so `_csrf` is readable):
  token = 32 hex nonce + `.` + HMAC-SHA256(nonce|session id) in base64url; the cookie
  and the header or field must be equal and valid for the current session.
  `TRALUploadScanPlugin` (`ppProcess`, 450, after authentication) scans params with a
  `FileName` (multipart) and, with `ScanBody`, a raw body; `TRALClamAVScanner` speaks
  clamd `zINSTREAM` over `RALSocket` (hence the web package requires `RALNetPackage`).
- `RALJSONRPC` (`RALModuleJSONRPCPackage`): `TRALJSONRPCDispatcher` answers text with text,
  any transport; `TRALJSONRPCModule` is one POST route (204 for notifications). A batch
  holds at most `MaxBatch` (1000) calls: plugins count it as one request.
  `RALJSONRPCRegisterObject` exposes only what the object's class declares (`AUpTo`
  adds ancestors), never an override of a method the class above the walk has.
- MCP (`RALModuleMCPPackage`, skill `ral-mcp`): only revision 2026-07-28 (stateless). The
  core is `TRALMCPServer.Execute(text, channel, status)`; transports give a
  `TRALMCPChannel` (notifications before the answer, cancellation). `requestState` of
  input requests travels through the client ciphered and signed (`TRALHashes`, AES-256 +
  HMAC) and serves only the same method, name, arguments and caller (`CallerOf`: the
  request's identity; '' on stdio). Tasks belong to their caller, run on a thread of their
  own (at most `MaxTasks`, `MaxTasksPerCaller` for one identified caller), wait for
  `tasks/update` at most `TaskInputTimeout` like a
  retried call, and are freed only once their thread set `Done` (FPC sets
  `TThread.Finished` before `DoTerminate` reads the object). `Publish` sends after
  `FLock` is released (`TRALMCPSubscription.Busy` keeps the listen alive). Without
  `AllowedOrigins`, `TRALMCPModule` lets in only pages of this machine and the origin of
  `ResourceURL`, never the request's Host (DNS rebinding).

### LiveBindings (`src/client/livebindings`, Delphi only)

`RALClientLiveBindingsPackage` (Delphi XE3+, where `TBindSourceAdapter` exists; no Lazarus
package): `TRALJSONBindSourceAdapter` keeps the records as a `TRALJSONArray` and makes its
fields as `TBindSourceAdapterReadWriteField<T>` with readers and writers that read and
replace the member in the current record (`TRALJSONObject.Add` refuses a second member of a
name: `Extract` first). `FieldDefs` gives the fields at design time; otherwise they come from
the data. Test bindings with `TLinkPropertyToField`/`TLinkControlToField`: a raw
`TBindExpression` on a field gives the field object.

### GraphQL (`src/modules/graphql`)

`RALModuleGraphQLPackage`: `TRALGraphQLModule` builds a `TRALGraphQLSchema` from its SDL
(`Schema`, plus what each `TRALGraphQLContributor` adds; `extend type` merges into the
type of its name or becomes it) when the server starts or on the first request, and
retires (never frees) a replaced one. Values are `TRALJSON`: a resolver
(`TRALGraphQLResolve.Return*`) answers JSON and a field without a resolver reads its name
in the parent's JSON. `TRALGraphQLExecution` parses, validates (a subset of the rules),
coerces variables and arguments, executes (non-null propagation through `CompleteValue`'s
boolean; the field name and node are parameters, not fields, because recursion would
overwrite them) and answers `{"data","errors"}`. Introspection is the `__*` SDL added to
every schema, resolved inside the executor from the schema by type name. On FPC the name of
a function alone inside it is its result: a recursive call needs `()`. On Delphi a byte is
appended to a `UTF8String` with `AppendByte`, never `+ AnsiChar`. `db/RALGraphQLDB`
(`TRALGraphQLDBBinding`) reads `RALDBTableInfo` for each table and generates the type and
two `Query` fields whose SQL takes params and catalog names only, over the columns
`Fields`/`HiddenFields` expose (never `select *`), for `Roles`; its entries are handed
to the schema (`Keep`, resolver `Data`), so a request on a retired schema reads its own.

Limits, all before execution: the parser refuses `MaxTokens` (50000) and nesting past
`RALGraphQLMaxNesting` (256); the validation visits each fragment **once** (state and
`TRALGraphQLCost` per fragment: never re-walk a spread, a doubling chain is 2^n), sums
costs saturating in Int64, refuses nesting past the cap with fragments spread (the stack
of every later recursion depends on it) and stops at `MaxErrors` (100). Introspection
stays out of `MaxDepth`/`MaxComplexity` but has its own limits (500 fields, 20 levels,
`__schema` and the `__Type` lists that lead back to types once each) and `Introspection`
turns it off. A resolver's exception text goes through `OnErrorText` (the module's
`ErrorText`); `Fail` answers its text as is.

### SignalR (`src/modules/signalr`)

`RALModuleSignalRPackage`: `TRALSignalRModule` (a `TRALModuleRoutes` with its own
`<Path>/negotiate` route and a `TRALWebSocketRoute` at `<Path>`) speaks ASP.NET Core
SignalR for the official clients: negotiate v0/v1 (a token used once, `TokenLifetime`;
the WebSocket's `OnHandshake` checks `id`), records ended by 0x1E, the handshake
`{"protocol":"json","version":1}`, invocation/completion/stream items/ping/close. Each
connection carries a `TRALSignalRState` in `Data` (`OwnsData`): nothing is sent before
the handshake, and a pinger thread sends `{"type":6}` to the idle ones. Only JSON over
WebSockets; streams run on the connection's thread (a cancel arrives after); the
authenticators never read the `access_token` query: `AccessTokenFromQuery` (default
False) links an internal `TRALSignalRTokenPlugin` (`ppValidate`, priority above the
authentication) that, for the module's WebSocket route only and with no `Authorization`
header, makes `Bearer <access_token>` of the query param, and drops the param. It reads
the query params at validation: every engine files them before `ValidateRequest`. What goes to many
(`Send`, `SendOthers`, pings, the stop's close record) is queued by
`TRALWebSocketHub.SendToList`: one frame shared, never waited for, 1008 past
`MaxQueued`; a reply to the caller (`SendRecord`) waits for room up to `SendTimeout`.

### MQTT (`src/modules/mqtt`)

`RALModuleMQTTPackage` (requires `PascalRAL`, `RALNetPackage` and `RALPluginAuthPackage`): client and
broker for MQTT 3.1.1 and 5.0, MQTT-SN 1.2 and 2.0 (draft) client and gateway, a REST
bridge (`TRALMQTTRestModule`); design in `RALModuleMQTTDsgn`, `TRALMQTTDataSetLink` in the
optional `RALModuleMQTTDBPackage` (requires `RALDBPackage`). RAL's own sockets
(`RALNetPackage` in `src/net`: `RALSocket`, one code for every OS; `RALTLS`, TLS and DTLS
over OpenSSL loaded at run time; `RALWebSocket`; `RALSocketProxy`): no engine involved. The
loop asks each connection what to poll (`PollEvents`, for back pressure) and tells it what
came (`Returned`); `ConnectStart`/`PendingError` connect without waiting (on Windows, no
SYN retry to loopback). A DTLS server context answers a ClientHello with a
HelloVerifyRequest until it brings the HMAC cookie of its address
(`SSL_OP_COOKIE_EXCHANGE`); `TRALTLSContext.DTLSListen` is the stateless door the
MQTT-SN gateway passes a new address through, so nothing is kept for a forged source.
OpenSSL's error queue is cleared before every I/O call (it is per thread, and the poll
threads serve many connections). `RALTLS` keeps client sessions process-wide (`RALTLSSessions`,
keyed by name, host:port and client certificate; TLS 1.3 tickets arrive with the first
read), gives a certificate per SNI name (`AddCertificate`, child contexts switched in the
servername callback), reads a ClientHello without OpenSSL (`RALTLSPeekClientHello`) and
sets `SSL_OP_IGNORE_UNEXPECTED_EOF` on OpenSSL 3 only (0x80 meant something else in
1.1.1) so a missing close_notify is a close on both; it also makes `PeerClosedCleanly`
True for a bare FIN (measured, 3.2.1), so a context that must tell a cut sets
`IgnoreUnexpectedEOF` off and `CheckIO` reads OpenSSL 3's unexpected-EOF error as the
close (`UnexpectedEOFQueued`). SCRAM is pure crypto in
`src/crypto/RALSCRAM` (pacote-base); `RALMQTTAuth` wraps it.
The broker runs on `TRALSocketLoop` (`RALSocketLoop`: an accepting thread, N poll
threads each owning a slice of the connections and woken by a datagram to itself, a
timer; the wake count is cleared only after the waker is drained, or a new connection
waits the 100 ms poll slice; a `Wake` given from a poll thread of the same loop is sent at the end of that thread's pass, one datagram per thread woken, and a thread waking itself only skips its next wait - so `StopThreads` waits for every thread before freeing any; `CPUAffinity` pins poll thread N to processor N); its connection descends from `TRALSocketLoopConnection` and gives the protocol in
`Serve`, `HandleError`, `FlushOutput`, `Stopping`. The net units know nothing of MQTT:
they raise `ERALSocketError`/`ERALTLSError`/
`ERALWebSocketError` (a `CloseCode`), and the broker turns a WebSocket error into the
DISCONNECT reason. `TRALMQTTSSL`/`TRALMQTTProxy` are empty subclasses of the net ones;
published enum values keep their old names (`mtv12`, `mpkHTTP`), which forms stream. `TRALMQTTBroker` is a `TRALServer`:
each CONNECT runs `ValidateRequest`/`ProcessCommands` on an internal route, so the
server's plugins and authenticators judge MQTT logins. The user `Permissions` judge is
`TRALMQTTBrokerClient.User`, what the authentication proved (the authenticator's
`Identity.Name`, the `Users` entry, the SCRAM user), never the declared user name; a
client identifier belongs to the user of its session (`FUserName`; `FClaimable` for one
the journal restored without a user); `%u`/`%c` are one literal level. Handlers read
`AConnection.FSession` under `FLock`: a takeover sets it to nil. An accepted connection
is judged by `ValidateAddress` (a flood counts it again at the CONNECT) and, until its
CONNECT is accepted, held to `MaxConnectSize`, `MaxPendingPerAddress` and
`ConnectTimeout`. A PUBLISH is never a packet object on the way out: the message builds its topic and 5.0 properties once (`PrepareWire`, under the broker's lock) and `QueuePublish` writes each copy straight into the connection's outbox, adding packet id, Message Expiry left and Subscription Identifiers. Only a session that outlives its connection is journaled (`FJournaled`). The journal
(`RALMQTTBrokerStore`) keeps no copy of the state: it replays its own file on a thread to
compact, and a `Sync` swaps the files in one step (`RALMQTTReplaceFile`). The file is
never touched under the broker's lock (on NTFS a write waits for an fsync of the same
file): under it `Flush` only seals the records and gives a ticket; after it, before the
acknowledgement, `Sync(ticket)` writes and fsyncs everything sealed, once for every
thread waiting (group commit; `SyncAll` on the timer). A message is
written once per routing pass (`FJournalData`, reset by `Route` and `SendRetained`):
reusing the record of an earlier pass would point at one a compaction may have dropped.
A connection's outbox holds at most `MaxOutboxSize`: the broker's own messages (QoS 0,
the queue, a PUBREL again) stop at half (`FOutboxBlocked`, `Refill` at a quarter) and the
answers, counted after `FFillEnd`, have the other half; past it 0x97 (`FOverflow`), and a
closing connection reads nothing more; `CloseAfterFlush` gives up after `cCloseLinger` (10 s). The client's certificate rule is
`TRALClient`'s. The MQTT-SN gateway is a `TRALMQTTBrokerExtension` (sessions of the
broker itself; the wake callback runs under the broker's lock): its CONNECT goes through
`LoginClient` (the same judgement as a TCP CONNECT; 1.2 is anonymous, 2.0 PLAIN or
SCRAM; plain UDP passes `ASourceProven` False, so brute force hears nothing), its
session is `AttachSession`'d as the user proved and held (`FAttached`) until
`DetachSession`, a takeover of a held one wakes it (`TakenOver`, counted in
`MaxSessions` by `FTakenOverCount`) and one nobody holds is freed, and QoS -1 is
`ValidateListedAddress` (address lists only) then `PublishAs(QoSMinusOneUser)`, never the
broker's own identity. Ids, users and topics are keyed by `TRALMQTTStringList` (byte
order: Delphi's locale compare made two spellings of an accent one id). Wire text is
`AnsiString`/`StringRAL`, never `string` (UTF-16 on Delphi). Guide and traps:
`src/modules/mqtt/README.md`; every statement of the standards:
`.agents/MQTT_CONFORMANCE.md`; tests: orchestrator suite `mqtt`/`mqttfpc`.

### Mail (`src/modules/mail`)

`RALModuleMailPackage` (requires `PascalRAL`, `RALNetPackage`, `RALCryptoCurvesPackage`,
`RALHostingJobQueuePackage`; design in `RALModuleMailDsgn`): `RALMailMIME` (RFC 5322/MIME
written and read as streams; a received part above `SpoolAbove` goes to a temporary
file; Bcc never written), `TRALSMTPClient` (PIPELINING: MAIL, every RCPT and DATA in one
write; BDAT LAST when CHUNKING; kept connection checked for a pending close before reuse;
`DKIM` signs inside `SendRaw` on a copy), `TRALDKIMSigner`/`TRALDKIMVerifier` (RFC 6376,
RSA-SHA256 and Ed25519-SHA256 of RFC 8463 - Ed25519 signs the SHA-256 of the data; checked
against the RFC 8463 appendix), `TRALIMAPClient`/`TRALPOP3Client` (over `TRALMailLink` of
`RALMailTransport`, as the SMTP client; IMAP literals are read into a byte list and marked in the line, a FETCH body
goes to the caller's stream; `WaitForChanges` is IDLE), `TRALDNSResolver` (`Query` is
virtual: tests serve a fake zone) and `TRALMailVerifier` (SPF RFC 7208, DMARC, DKIM,
`Authentication-Results`), `TRALMailStore` + `TRALPOP3Server`/`TRALIMAPServer` (over
`TRALMailServer` of `RALMailServerBase`; IDLE notices on the next poll pass; a line
ends within the 256 KB read ahead (`InputFull`), and a close after refused input is
`CloseLingering`, or Windows resets the connection and the client loses the reply), `TRALSMIME`
(CMS of its own, base package untouched) and `TRALOpenPGP` (v4 keys with GnuPG 2.4 interop; v6 keys, SEIPD v2 AEAD,
SKESK v6 with Argon2 and post-quantum keys of RFC 9980 - `KeyVersion`/`KeyKind`, `GenerateKey`), `TRALMailQueue` (jobs `ral.mail.send` on a
`TRALJobQueue`: payload = envelope lines + the wire message; each recipient counts on its
own, so a partial failure enqueues a new job for the rest carrying the attempts made;
at-least-once: a kill between the final 250 and the store's update sends again),
`TRALMailRestModule` (`POST <Domain>/send`, JSON or form; authors limited to
`DefaultFrom`/`AllowedFrom`, request headers to `X-*`/`List-*`; a copy of `Client` per
request, or `Queue` and 202) and the action `TRALSendMail` (a copy of `Message` per send,
`Client` copies from a `TRALSMTPClientPool`, at most 8 idle, as the queue's), `TRALSMTPServer` (a `TRALServer` on `TRALSocketLoop` like the MQTT broker: AUTH and each
new connection go through the internal route `smtp/auth`, so the auth, address-list,
brute-force and flood plugins apply; the input is served a 16 KB block at a time, so a
message never sits whole in the buffer; data only ends at CRLF.CRLF (SMTP smuggling);
plain text after STARTTLS is dropped (CVE-2011-0411); a close after refused input is
its own `CloseLingering`, as in the other two; `TRALSocketChannel` owns its
socket - free the channel stack only). Delphi has no `Trim`/`UniqueString` for
`RawByteString`: the units carry their own; positions in UTF-8 text go by bytes
(`RALMailPos`), never `Pos` on a `string` conversion. Tests: `.agents/local/testes/mail`
(local); guide: wiki `email*.md`.

What reads and judges a message works on attacker input: the MIME reader walks parts
with a stack of open boundaries (sorted, binary search), never recursion; each header
block is held to `MaxHeaderSize` (1 MB, `ecMailHeaderTooLarge`); a received `FileName`
is `RALMailSafeFileName` of `RawFileName`; the writer's boundaries start with `=_ral`
(random, never in QP/base64; a text holding it goes QP). S/MIME `Valid` needs
`ChainTrusted` (issuers cA/keyCertSign/pathLen, signer emailProtection; a trusted signer
certificate needs no chain) and `FromMatches`, judged now, not at signingTime; a
constructed OCTET STRING is walked over offsets. OpenPGP applies a self-signature only
once verified (no valid binding: the subkey is dropped; a signing subkey needs its 0x19
back signature), inflates one compressed packet up to `MaxDecompressedSize` (256 MB).
DMARC reads the header block as the reader does; no single From, an address without a
domain, or more than `MaxAuthorDomains` (4) author domains is permerror + reject
(`ShouldReject`), the last without a DNS query. Mail error codes: 6450-6499.

The three servers face clients that break the rules. A login with an authenticator is
the user it proved (`Identity.Name` must equal the name given; a token naming nobody is
refused; XOAUTH2/OAUTHBEARER take the token's user); `Users` is case-sensitive (SASL
does not fold, the store keeps each spelling). Past 1 MB of replies waiting a
connection stops reading; replies that do not move for `SendTimeout` (5 min) close it,
also after a last reply (`CloseAfterFlush`); bytes sent count for `CommandTimeout`,
which an IMAP IDLE obeys too (RFC 2177); a TLS record at a time goes out, since
`SSL_write` reports nothing until all it took is sent. `MaxAuthFailures` (10) per
connection; a line is searched for its end once (`TakeLine`); IMAP LIST matches by
rows after collapsing wildcard runs, SEARCH nests 256 and holds 1000 keys, header
fields unfold in one pass; BDAT outside a transaction is read and dropped (503); the
EHLO name keeps only RFC 5321 bytes; errors to clients go through `ErrorText`.

The three clients face servers that break the rules. `TRALMailLink` takes a line from an
offset (bytes move only when that frees as much), holds it to `MaxLineLength` (16 MB, an
IMAP answer with its in-memory literals too; `ecMailLineTooLong`), labels what it reads
UTF-8 and drops what came in clear with a STARTTLS go-ahead. No PLAIN, LOGIN, USER/PASS
or token without TLS unless `AllowPlainAuthWithoutTLS` (`ecMailAuthNeedsTLS`; SCRAM goes,
and must end with the server's `v=` in a continuation). `SendRaw` and `EnqueueRaw` take
only paths `RALMailValidAddress` accepts (`ecMailBadAddress`); header values lose CR/LF.
The store appends changes to `index.log` (`A`/`F`/`D` lines after `G <generation of the
index>`; a torn last line is ignored) and writes the index whole when the journal holds
as many records as the mailbox, or on open; an IMAP FETCH hands its `\Seen` to the store
once per pump pass. Trap: a cast between AnsiString types keeps the source's code-page
label, so `string(StringRAL(raw))` decodes by the ANSI page on Delphi; copy the bytes into
a `StringRAL` or use `UTF8ToString`.

### Performance rules

- The allocator serialises threads (FastMM4 medium blocks, FPC's heap): allocations per
  request are the figure to watch.
- Delphi copies a string literal assigned to a field, var or Result: per-request names
  come from globals filled once.
- On Delphi every RTL call over a `StringRAL` (`SameText`, `Trim`, `LowerCase`,
  `StringReplace`, `GetEnumName`) converts UTF-8 to UTF-16 and back (warning `W1057`):
  use `RALSameName`, `RALTrim`, `RALPosText` on hot paths. `RALSameName` is `SameText`'s
  own answer (ASCII fold).
- A global cache of managed strings is filled at `initialization` or under a lock, never
  lazily by "whoever asks first".
- `TRALConcurrencyPlugin` caps concurrent requests (503 + `Retry-After`); its slot is
  given back by `TRALRequest.Finish`.
- A work buffer for copying a stream is `RALWorkBufferSize(stream)` bytes, never a fixed
  `DEFAULTBUFFERSTREAMSIZE`: allocating and zeroing 64 KB for a 1 KB body cost ten times
  the copy (12 threads, FPC).
- Phase times: a plugin sets `ARequest.TimePhases` in `ValidateRequest` and the module
  notes `HandlerStartTick`/`HandlerEndTick` around the handler; off, nothing is read
  (`TRALMetricsPlugin.PhaseTimes`).
- Every tuning stays only if the same bench measured a gain (K9: `CPUAffinity` on the
  socket loop and the balancer stayed, ~5% with kept-alive connections;
  `TCP_DEFER_ACCEPT` and a per-thread buffer pool did not).

## Conventions

- **English everywhere**; doc comments short, everything documented, members in the
  standard order (skill `ral-document`; wiki `padrao-codigo`).
- `src/core/PascalRAL.inc` is the only place compiler/OS symbols are defined (`DELPHIXE7UP`,
  `RALWindows`, `RALLinuxFPC`, `NewDelphiAndLazarus`, `HAS_FMX`, `CPU64`...); never
  `CompilerVersion`/`VERxxx`. Capability symbols (`RALHasAnonMethods`,
  `RALHasAttributes`, `RALHasExtRTTI`, `RALHasVirtualInterface`, `RALHasGenerics`)
  guard optional sugar units, which compile empty without them (`.agents/tools/
  capabilities` prints and exercises them). Its IFEND block stays at the top. It also selects the
  language (`LANG_ENUS`, `LANG_ESES`, `LANG_PTBR`) and `RAL_DEBUG`.
- User-facing strings are constants in `src/languages/ralconsts_*.inc` (all three),
  UTF-8 with BOM, edited byte-exact; `RALConsts.pas` stays ASCII and declares
  `{$CODEPAGE UTF8}` under FPC.
- Portable types from `RALTypes`: `StringRAL` (`UTF8String`), `CharRAL`, `IntegerRAL`,
  `Int64RAL`, `UInt64RAL`, `PCharRAL`. FPC needs `@` on method pointers:
  `CreateRoute('x', {$IFDEF FPC}@{$ENDIF}Handler)`. Delphi/FPC differences: skill
  `ral-portability`. On 64-bit Delphi 12 a `TMemoryStream` takes `WriteBuffer` through
  its own `NativeInt` Write: a limit in a descendant's `Write(Longint)` never runs there
  - override both (`TRALWSCappedStream`) or wrap the memory in a `TStream`
  (`TRALPGPInflateStream`).
- A published `default` equals what the constructor sets (one constant in `RALConsts`);
  owned object properties copy what they are given (`RALAssignOwned`); defaults keep the
  old behaviour (limits off).
- Registration: `RAL*Reg` units, with `{$IFDEF FPC} initialization {$I <pkg>.lrs}
  {$ENDIF}`. Palettes (the `cRALTab*` constants of `RALConsts`, never a literal): `RAL - Server`
  (listens on a port), `RAL - Server Plugins` (linked to a server, with a priority),
  `RAL - Client` (consumes a server or service and needs no `TRALClient`),
  `RAL - Client Plugins` (depends on a client, adds resources), `RAL - Modules` (registers
  routes), `RAL - Storage` (parses the context stream into a type), `RAL - Standalone` (the
  rest), `RAL - DAO` (FireDAC helpers for RESTDW2RAL). `.agents/tools/palettecheck` compares
  every `RegisterComponents` with `palette.txt`; update both when a component is added.

## Repo workflow

`2.0` is the next major, `dev` the line it replaces, `master` the release branch.
`CHANGELOG.md` is generated from commit messages: the first keyword of subject and body
picks the section, with `remove` tested before `add` and English keywords only - skill
`ral-commit` and the tool `commitsection`. Commit messages carry **no AI or assistant
attribution**. A change in `src/core` reaches every engine and module: check the
subclasses. `pasdoc.pds` holds hand-maintained `[Files]` and `[IncludeDirectories]`
lists (`Item_N` + `Count`): a new unit is invisible to the docs until it is there.
