# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Added
- **Add FetchQuery, FetchConnection and Dismiss to the database pool, to use the components of the library in your own code** (2026-12-29 – mobius1qwe)

- **Add levels to the log plugin: Log writes messages of the application, Level filters them and the requests; lfText format** (2026-12-29 – mobius1qwe)


### Changed
- **Merge 'origin/dev' into dev** (2026-12-30 – mobius1qwe)

- **Docs: agent files point to the shared local folder** (2026-12-30 – mobius1qwe)

- **Internal: pkgversions checks that every package is in the project groups and writes nothing over a broken master** (2026-12-30 – mobius1qwe)


### Fixed
- **Fix TRALDBFDMemTable missing in the 64-bit Delphi IDE, and Win32 Lazarus projects not finding the Brotli library** (2026-12-31 – mobius1qwe)

- **Fix KwikRAL and OkHttpRAL missing in the 64-bit Delphi IDE: Win64 is now enabled in their packages** (2026-12-31 – mobius1qwe)

- **Fix the compiler warnings and hints of the sources, and three Delphi bugs behind them** (2026-12-30 – mobius1qwe)
  The packages build with no message of ours on Delphi 13 and on Lazarus; what is left
  comes from third-party sources. The bugs were on Delphi only:
  - accents doubled in the roles claim of a token and in the Digest user name
  - the query cut at the wrong place after an accented path
  - a TRALDBConnection placed on a form starting without ModuleRoute and ProcRoute

- **Fix the Delphi 13 packages rewritten by the IDE: iOS platforms, project version and group dependencies are back** (2026-12-30 – mobius1qwe)

- **Fix the Delphi project groups: RALNetPackage, RALStoreRedisPackage and three modules are built with the others in every version** (2026-12-30 – mobius1qwe)

- **Fix: Correção de pacotes para instalação manual Delphi 13** (2026-12-30 – mobius1qwe)

- **Fix the server status page showing only Server OnLine: with ServerStatus empty it names the engine, its version and the RAL version again, as in 1.2, on every engine - MsQuic and the balancer now have a name in Engine - %ralversion% in a ServerStatus of your own becomes the RAL version** (2026-12-30 – mobius1qwe)

- **Fix the Delphi packages losing the version suffix in the IDE (Can't load package PascalRAL.bpl / SaguiRAL.bpl, requires asking for changes on a manual install): the .dproj now carries DllSuffix, the only place the IDE reads it from** (2026-12-29 – mobius1qwe)

- **Fix Windows services hosted by TRALServiceHost never stopping: the server and its events run on the main thread** (2026-12-29 – mobius1qwe)

- **Fix the mORMot2 server ignoring IPConfig.IPv4Bind, and hanging when another thread stops it or its port is taken** (2026-12-29 – mobius1qwe)


## [2.0-RC2] - 2026-12-24

### Security
- **Security: the Pascal AES runs in constant time, on AES-NI where the processor has it and bitsliced elsewhere** (2026-11-29 – tempraturbo)
  The body cipher (TRALCriptoAES), AES-GCM (RALAESGCM) and the PKCS#12 writer
  looked up tables by bytes of the key and the data, which another process on
  the same CPU cache can time. Every AES block of RAL now goes through the new
  unit RALAESCore: AES-NI where CPUID says so and the compiler takes x86
  assembler (Delphi Win32 and Win64, FPC i386 and x86_64; RALAsmX86 and
  RALAsmX64 in PascalRAL.inc), else a bitsliced AES in Pascal that indexes no
  table and branches on nothing secret (Delphi Linux64, Android, ARM). Every
  path gives the bytes of standard AES on every platform and bitness, the same
  as OpenSSL, Java, Go or Python, checked against FIPS-197, SP 800-38A and
  SP 800-38D and against OpenSSL; the wire format and the API of TRALCriptoAES
  and TRALCriptoAESCipher stay, and a body ciphered before reads after.
  It is faster too: AES-NI ciphers 400-900 MB/s in CBC (2-3.8 GB/s
  deciphering) where the tables gave 6-25 MB/s, and the body cipher went from
  6-14 MB/s to 42-77 MB/s, now bounded by its HMAC. RALAESAllowHardware := False
  sends the blocks through the Pascal path (tests); TRALAESKey, RALAESExpandKey
  and the ECB, CBC and CTR routines are the block cipher for other units.

- **Security: TRALDBPoolOptions.ResetFullSession undoes the whole session of a pooled connection between requests** (2026-11-28 – tempraturbo)
  ResetSession only undid a pending transaction, so what a request set in its session (settings, a role, temporary tables, session variables) reached the next request on the same connection, which may be another user's. With ResetFullSession on (off by default, DEFAULTDBRESETFULLSESSION), a connection that goes back to the pool is reset whole: PostgreSQL runs DISCARD ALL and puts back the settings the session held right after connecting (those SET by the driver or OnAfterConnect, read once from pg_settings), Firebird 4.0 or later runs ALTER SESSION RESET, and both fire OnAfterConnect again; MySQL disconnects, so the next use connects anew, since no driver offers COM_RESET_CONNECTION. A reset the database refuses closes the connection.

- **Security: the XSocket engine leaves body coding to RAL, so RALMaxDecompressedSize holds there too** (2026-11-28 – tempraturbo)
  Delphi-Cross-Socket inflated a gzip or deflate request body, and a response body on the client, before RAL saw it: a small body that inflates to gigabytes went past RALMaxDecompressedSize, and the server pre-parsed forms and multipart. With a library that has the body policy (October 2026 on), the server asks for the body as it came (ICrossHttpServerBodyPolicy) and the client for the answer as it came (ICrossHttpClientEntity.PreserveResponseEntity): RAL decodes them as on every other engine. An older library keeps its own decoding. Measured against the library: a gzip body that inflates to 10 MB under a 1 MB limit is now answered as Indy answers it, and a gzip answer past the limit is refused by the client.

- **Security: the balancer sees an https answer cut without close_notify on OpenSSL 3 too** (2026-11-28 – tempraturbo)
  RAL sets SSL_OP_IGNORE_UNEXPECTED_EOF on OpenSSL 3, which takes a FIN without close_notify for close_notify: with OpenSSL 3.2.1, TRALTLSChannel.PeerClosedCleanly answered True for such an end, so an answer of a server behind the balancer framed by the end of the connection and cut on the way (a forged FIN) went on as whole. TRALTLSContext.IgnoreUnexpectedEOF (default True, as before) turns the option off for one context: the end still reads as a close, and PeerClosedCleanly answers False for it. The balancer's context for its servers turns it off.

- **Fix a security issue: an MCP task needs the Roles of its tool on every path, and TaskStore is read outside the server's lock** (2026-11-28 – tempraturbo)
  tasks/get for a task its caller made but whose tool's Roles the request no
  longer had (the same user with a narrower token) fell through to TaskStore and
  answered the stored snapshot with its result, and subscriptions/listen checked
  only the owner. One rule (TaskAllowed: the same caller, with the Roles of the
  tool, which the server must know) now judges tasks/get, tasks/update,
  tasks/cancel, the listen and the snapshot read back from TaskStore, which keeps
  the tool's name next to the snapshot; a refused task is answered as one that
  does not exist, and a task refused in memory never reaches the store. A server
  that shares the store but lacks the tool answers not found.
  tasks/get for an id not in memory read TaskStore (Redis, a file) while holding
  the server's lock, which every MCP call takes: a slow or unreachable store
  stalled the whole process. The lookup in memory stays under the lock; the store
  is read after it is released.

- **security: the health plugin's readiness answer shows the message of a check that raises only where the server shows error details** (2026-11-28 – tempraturbo)
  ReadyPath is public, and an exception text carries hosts, users and paths. A
  check that raises still fails; its output is now the server's ErrorText, the
  generic text under HideErrorDetails (default), as the scheduler's check does.

- **Security: the Teams webhook checks Bot Framework tokens by Microsoft's rules and no longer lets unverified tokens refetch the signing keys** (2026-11-28 – tempraturbo)
  A token without the serviceurl claim was taken with whatever serviceUrl the
  unsigned body named, and the key's endorsements were skipped for the channel id
  "emulator", which the body also chooses. The serviceurl claim is now required and
  must equal the activity's serviceUrl, and the key must be endorsed for the
  activity's channel, whatever it is.
  The key id of a token is read before its signature is checked: stale keys, or
  none loaded, made every such request fetch the keys twice over the network, and
  each fetch kept the previous key list until the channel was freed. The keys are
  now asked for at most once every 5 minutes (30 seconds while none is loaded), one
  fetch at a time that the requests arriving meanwhile wait for, stale keys stay in
  use until the next fetch succeeds, and a replaced list is freed at once.

- **Security: chat downloads stop at the size limit as the file arrives, judge every redirect against the channel's hosts and no longer wait for the channel's other calls** (2026-11-28 – tempraturbo)
  A received file was read whole into memory before MaxDownloadSize was compared,
  the host list was checked only on the first address while the client followed
  redirects anywhere with the token, and every call of a channel waited for the one
  before it, a 100 MB download included. A download now runs on a client of its own
  whose MaxResponseSize is the channel's limit, follows redirects itself (up to
  MaxRedirects, keeping the scheme or going from http up to https), asks the
  channel's host check of each one and sends the credentials only to the first
  origin; this covers the Teams, Slack, Discord, Meta, gateway and Telegram channels.
  The other calls of a channel share its client from any thread at once.

- **Fix a security issue in controllers and RALReadParams: a query, header or cookie of the same name no longer stands in for a path param** (2026-11-28 – tempraturbo)
  A [FromPath] parameter reads only what the route took from the path, so a
  '?outro=99' or a header of the name no longer fills a [FromPath('outro')] the
  path does not have; a [FromQuery] parameter reads only the query, and one with
  no attribute the path or the query and then a form field, never a header or a
  cookie (use [FromHeader]). RALReadParams fills an object from the route's
  params first, so what the route's constraints checked wins over a header or
  cookie that came before it.

- **Fix a security issue in object routes, controllers, MCP tasks and gRPC: the text of an exception no longer reaches the client past the server's ErrorText rule** (2026-11-28 – tempraturbo)
  What a setter raised while a body was read, a controller parameter that failed
  for any reason other than its value, a tool that raised inside an MCP task and
  code of a protobuf message class that raised while decoding all answered the
  exception's own text (driver messages, table names, paths), even with
  HideErrorDetails on. Now RALReadBody, TRALControllerRoute and
  TRALGrpcServerCall show only what RAL itself says about the value that came
  (ERALObjectJSON, the protobuf reader) and pass anything else through the
  server's ErrorText (RALClientErrorText, generic with HideErrorDetails, the
  default); a failed MCP task says "Internal error", as the same call answered at
  once does, and keeps the code and text of an ERALJSONRPCError.

- **Security: the WhatsApp Web channel resends a message only to its own conversation and keeps the connection through malformed nodes** (2026-11-28 – tempraturbo)
  - A retry receipt named the conversation of the message it asks for by its
  recipient attribute whoever sent it, so a contact who knew the id of a message
  sent to someone else could have it encrypted to itself. The attribute counts
  now only when the receipt comes from a device of this account, as whatsmeow
  judges it; elsewhere the conversation is the sender's.
  - The retry counters were one sorted list pruned in alphabetical order, so the
  entry just added could be the one dropped and the cap of retries never held;
  answered retries were counted even for messages not kept. Sent and answered
  retries now live in two bounded stores (4096 keys each, an hour each, the
  oldest going first), only kept messages are counted, and a device gets the
  same one-time prekey in its retries while that prekey is unused.
  - A sender key distribution whose protobuf did not parse, or any node that
  failed, dropped the connection: one reconnection per message from any group
  member. A node is now refused alone (ReceiveFrame) and the message goes on, as
  in whatsmeow; a socket write that fails still drops the connection.
  - Sending held the channel's general lock while writing to the socket, which
  stalled the receive thread for up to SendTimeout; frames now go out under a
  lock of their own (WriteNode).

- **Security: a WhatsApp Web contact can no longer leak a Signal session copy with each malformed message** (2026-11-28 – tempraturbo)
  TRALSignalProtocol decoded the SignalMessage before checking its MAC, and the
  protobuf decoder raises ERALException: the copy of the session tried for an
  'msg' was freed only for ERALWhatsAppError, so 0x33 + a truncated protobuf + 8
  bytes leaked one copy per message (up to the 2000 skipped keys of a chain). Each
  try now frees its copy in a finally, and a protobuf that does not parse in a
  message, a group message or a sender key distribution raises ERALWhatsAppError,
  as Decrypt, GroupDecrypt and GroupProcess say they do.

- **security: MCP tasks and request states serve only the caller that made them** (2026-11-28 – tempraturbo)
  - tasks/get, tasks/update, tasks/cancel and subscriptions/listen found a task
  by its id alone, so whoever learned an id read another user's result,
  answered its input or cancelled it. A task belongs now to the identity of
  the request that made it (scheme and name; on stdio, the one client) and
  still needs the Roles of its tool; any other caller is told it does not
  exist, and its TaskStore key carries a digest of the owner.
  - requestState was only signed: the client could read what the tool kept in
  it and hand it to another call or user within StateLife. It is ciphered and
  signed now (AES-256 with an HMAC, as the body cipher) and serves only the
  call it was made for: the same method, name or URI, arguments and caller.
  It stays in the client because the protocol is stateless; a retry of the
  same call may bring it again.

- **security: the MCP Origin check no longer trusts the Host the request names** (2026-11-28 – tempraturbo)
  Without AllowedOrigins, TRALMCPModule accepted an Origin that named the Host of
  the request. Under DNS rebinding the attacker's page carries its own name in
  both, so it could call the tools of an MCP server on localhost. Without a list,
  only pages of this machine (http or https on localhost, 127.x.x.x or [::1], any
  port) and the origin of ResourceURL pass now, as the Streamable HTTP transport
  asks; a browser page served from another origin needs it in AllowedOrigins. A
  request without Origin (not a browser) passes as before.

- **Fix a security issue in google.protobuf.Any: an Any packed inside another read its value with a nesting count starting again at 0, so a chain of nested Any values ran ToJSON and the JSON reader into unbounded recursion; every level of nested Any values now shares one limit (TRALProtoReader.MaxDepth, 100 by default, through the new Depth and Deepest properties), and a type URL without a slash before the type name is no type, as protobuf reads it** (2026-11-28 – tempraturbo)

- **Fix a security issue in gRPC-Web trailers: CR, LF and NUL in a trailer value become a space, and TRALGrpcServerCall.AddTrailer refuses a name that is not an HTTP token or is grpc-status or grpc-message, so a value taken from a request can no longer write a forged grpc-status line into the trailer frame** (2026-11-28 – tempraturbo)

- **security: the ClamAV scanner sends clamd the whole stream, not only up to its first short read** (2026-11-28 – tempraturbo)
  The INSTREAM loop stopped at the first Read that gave less than ChunkSize, which a
  pipe or a socket stream does before its end: the rest of the file reached no
  scanner and the answer was clean. It now reads until Read gives nothing.

- **security: the 503 of the upload scan names the scanner's failure only with HideErrorDetails off** (2026-11-28 – tempraturbo)
  A scanner that could not check a file put its reason - for clamd, its address,
  its port and the system's error - in the problem the client read. It is the
  client's now only where the server shows error details; OnScanUpload still has it.

- **security: a precompressed copy (.br, .gz) goes through FollowLinks and MaxFileSize like the file it stands for** (2026-11-28 – tempraturbo)
  With ServePrecompressed, 'x.js.br' was served after asking only whether it
  existed: a link there led out of DocumentRoot with FollowLinks off, and its size
  was never compared with MaxFileSize.

- **security: the WebModule refuses every Windows device name, with any extension and in any folder of the path** (2026-11-28 – tempraturbo)
  Only the last extension was dropped before comparing with a list of 22 names, so
  'NUL.tar.gz', 'COM1.a.b', COM0, LPT0, the superscript COM/LPT digits, CONIN$,
  CONOUT$ and CLOCK$ reached the disk as files. The name before the first dot of
  every segment is now compared with the whole reserved list.

- **security: a TRALWebModule with a Domain serves nothing outside the Domain's folder** (2026-11-28 – tempraturbo)
  The Domain was checked on the request's path before Windows resolved it: '\' is
  a separator to Windows and not to FixRoute, so '/static/..\config.ini' passed the
  prefix and ExpandFileName climbed to DocumentRoot\config.ini. The path after the
  Domain is now joined to the Domain's own folder, and the file must stay under
  that folder once resolved.

- **security: postman.json no longer carries the address of the server object, which its _exporter_id gave anyone who could read the collection** (2026-11-28 – tempraturbo)

- **security: WS-Security replay protection keys a nonce by its decoded bytes, and only a wsse:Security block the authenticator checked whole is marked understood** (2026-11-28 – tempraturbo)
  The replay key was the Nonce as written, while the digest is computed over
  its decoded bytes, which the decoder reads through blanks and any padding: a
  captured envelope was accepted again with its nonce spelled another way
  (a space inside, the padding dropped) within MaxAge + ClockSkew. The key is
  now the nonce's bytes in canonical base64, without the user name the digest
  does not cover; a nonce that decodes to nothing counts as missing.
  The authenticator marked every {wsse}Security block understood, so a block
  that also carried a ds:Signature or an xenc:EncryptedKey nobody verified,
  sent with mustUnderstand, was accepted without a fault. It now marks the
  block it read (TRALSOAPEnvelopeInfo.MarkUnderstood(ABlock)) and only when it
  holds one UsernameToken and at most a wsu:Timestamp.

- **security: the RAW format of RALStorageXML keeps for each record only the values it wrote, so a first record of many columns followed by empty ones no longer asks gigabytes of memory before the dataset is built** (2026-11-28 – tempraturbo)
  Every record was sized for every column seen so far: a first record of
  20000 columns and 100000 empty ones (650 KB of XML) asked 2*10^9 values,
  reachable through a SOAP answer or any XML a server loads. Records now keep
  column and text of the fields present, one list for the whole document, and a
  column is found through the index of names instead of a scan (quadratic in
  the number of columns). A field a record writes twice keeps its last value.

- **security: the XML reader bounds parameter entity bombs, DTD attribute defaults and DTD and namespace lookups, and SOAP refuses a DOCTYPE before reading it** (2026-11-28 – tempraturbo)
  A parameter entity referenced between declarations opened its value with no
  cost in MaxEntityExpansion, and a value may name another one through &#37;:
  k references over n levels opened k^n frames, so a 2 KB envelope held a
  thread for hours before SOAP looked at its DOCTYPE. Every expansion now counts
  each time it is read (parameter entities among declarations, their copies
  into a value in an external subset, external parameter entities), so no chain
  of references gets past the limit.
  The defaults an ATTLIST declares count in MaxAttributes like written
  attributes, and both they and the attributes written are matched through an
  index, as are entities and the namespace prefixes in scope (TRALXMLNameIndex,
  keyed by RALKeyedHash). The name table hashes with the same per-process key
  instead of a fixed FNV-1a, and an end tag is compared with the open element in
  place. Win32: 20000 entities 1078 -> 31 ms, 20000 attribute declarations over
  2000 elements 1234 -> 31 ms, 51000 bindings in scope 1469 -> 78 ms, a typical
  2 MB document unchanged (797 -> 780 ms).
  TRALXMLReaderOptions.AllowDocType (default True) refuses <!DOCTYPE before
  reading it. The SOAP module's ReaderOptions (TRALSOAPReaderOptions) and the
  answers the SOAP client reads have it off, as SOAP 1.1 and 1.2 allow no
  document type declaration.

- **security: the SMTP client holds a reply of many lines to MaxLineLength, not only each of its lines** (2026-11-28 – tempraturbo)
  A server sending 250- lines without end made the client keep them all, and
  the reply text grew one concatenation at a time. The lines of one reply
  together are now held to MaxLineLength (16 MB by default; over it the
  connection closes with ecMailLineTooLong, as the IMAP client does for an
  answer), in a buffer that doubles.

- **security: a received attachment's FileName drops the dots and blanks at its end and puts '_' before a Windows device name** (2026-11-28 – tempraturbo)
  Windows opens 'x.exe.' as x.exe, so a filter of extensions saw '.' and let
  it through, and CON, NUL, COM1 or con.txt are devices in every folder, not
  files. RALMailSafeFileName now trims the end and turns a device name (CON,
  PRN, AUX, NUL, CONIN$, CONOUT$, COM and LPT with a digit or a superscript
  one to three, with any extension) into _CON, _con.txt.

- **security: S/MIME compares the signing certificate with every From and Sender of the opened message, a From inside the signed entity included** (2026-11-28 – tempraturbo)
  Open and OpenStream judged only the headers outside the signature, but the
  opened message also takes the header fields of the signed entity, so a
  signer could add a From the certificate does not name and the message still
  came out Valid with that From among its authors. FromMatches is now judged
  on the headers the opened message shows.

- **security: the mail reader opens and closes nested multiparts and reads a header's parameters in linear time, so a message built to nest deep or carry many parameters no longer holds the reader or an IMAP poll thread for seconds to minutes** (2026-11-28 – tempraturbo)
  The open boundaries were a sorted array: each level opened or closed moved
  the slots after it, d levels cost d squared. They are now a hash by
  RALKeyedHash with a count per name and a stack of entries: one lookup per
  boundary line, the same cost at any depth.
  RALMailHeaderParam copied the rest of the value after each parameter and
  joined the RFC 2231 pieces one concatenation at a time. It now walks the
  value with an index and appends the pieces into one buffer, as bytes of
  their charset: on Delphi they went through UTF-16, and a piece that was not
  UTF-8 (iso-8859-1''caf%E9) came out broken. The IMAP server's BODYSTRUCTURE
  reads boundaries through the same function, on its poll thread, and no
  longer converts the header through the ANSI code page first.
  Measured on this machine (FPC 3.2.2 Win64 -O2 / Delphi 12 Win32 -O+), before
  and after:
  - 160 000 nested multiparts, boundaries in decreasing order (10 MB):
  13.4 s / 4.7 s before, 0.55 s / 0.28 s after.
  - RALMailHeaderParam of an 850 KB value: 37.4 s / 50.0 s before,
  0.08 s / 0.02 s after.
  - A message whose 1 MB Content-Type holds 200 000 parameters (inside the
  default MaxHeaderSize): 15.1 s / 68.0 s before, 0.09 s / 0.05 s after.

- **security: the IMAP server answers a command line of more than 256 KB without its end with BYE at once, and the IMAP and POP3 servers' last reply reaches the client before the connection closes** (2026-11-28 – tempraturbo)
  The connection stops reading at 256 KB of unprocessed input, but the IMAP
  server only gave up on a line past 1 MB: a line between the two (a long UID
  STORE or SEARCH, or junk before the login) was neither read nor answered, and
  the client waited until CommandTimeout, 30 minutes by default. The line limit
  is now the read-ahead itself (InputFull), one limit for both.
  Closing with the client's bytes still unread made the system reset the
  connection, and on Windows the client lost the BYE or the -ERR line too long
  on the way. These closes now shut down the sending side after the reply and
  read and drop what the client still sends, for 2 s or 1 MB at most
  (CloseLingering).

- **security: an MQTT-SN session a TCP client takes over is freed, and one another gateway holds is taken over instead of freed under it** (2026-11-28 – tempraturbo)
  A session of an MQTT-SN client that was away (kept for its expiry) left the broker's
  tables when a TCP client took its identifier over, and nobody held it any more: it
  stayed in memory with its queue, out of MaxSessions and MaxSessionsPerUser, so an
  anonymous client could grow the broker without end. It is freed now. A session the
  gateway still holds (FAttached, from AttachSession to DetachSession) leaves the tables
  as before but counts in MaxSessions until DetachSession frees it. And a client of a
  second gateway with Clean Start freed a session the first gateway's client still held
  (a use after free); AttachSession takes such a session over, so its client is told and
  lets it go.

- **security: the MQTT REST bridge treats an HTTP client no authenticator accepted as an anonymous MQTT client, refused where the broker takes no anonymous clients** (2026-11-28 – tempraturbo)
  Without an authenticator on the HTTP server, publish and retained judged the topic as
  the user '' by the Permissions alone, so a broker with AllowAnonymous off (the default)
  or with an authenticator still let anyone who reached the HTTP port publish and read
  where no rule said otherwise. Both routes now ask AllowedWithoutSession, the rule QoS -1
  of the MQTT-SN gateway already followed: an anonymous client only where AllowAnonymous
  is on and the broker has no authenticator, else 403.

- **security: forged UDP datagrams to the MQTT-SN gateway no longer make brute force or flood block the address they name, nor fill the room of new clients** (2026-11-28 – tempraturbo)
  A datagram without a handshake proves no source. A PLAIN login refused on the plain UDP
  port was reported to brute force as a failed login of the source address, so anyone
  could block any address from the whole broker (its TCP connections too) with forged
  CONNECTs; it is not reported any more (LoginClient's ASourceProven, False for plain
  UDP). DTLS, whose cookie proves the source, and SCRAM keep counting. QoS -1 is judged by
  the server's address lists only (ValidateListedAddress): flood and rate limit no longer
  count it. A refused CONNECT keeps no record past the gateway's next pass, so forged
  ones no longer hold the 2 x MaxClients records new clients need.
  Brute force does not protect PLAIN on the plain port: serve password logins on
  DTLSPort or by SCRAM, and set Port to 0 where only DTLS should be served.

- **security: the SMTP client and the mail queue refuse an envelope address that could end its command, and a message writes no line break of a header value** (2026-11-28 – tempraturbo)
  SendRaw wrote MAIL FROM and RCPT TO with the addresses as they came, so a
  recipient typed as "a@b.com>" CR LF "RCPT TO:<victim@x.com" added a recipient of
  the attacker's choice to the pipeline, and the queue's envelope lines took a CR
  LF the same way. Both now check each path against RFC 5321 (with the UTF-8 of
  RFC 6531) through RALMailValidAddress and raise ERALException 6454
  (ecMailBadAddress) before any command or envelope line is written. The message
  writer turns a CR, LF or NUL of a header value, an attachment name, its content
  type or its Content-ID into a space, so a Subject cannot start a field of its own.

- **security: the SMTP, IMAP and POP3 clients refuse a SCRAM login that the server ends without proving it knows the password** (2026-11-28 – tempraturbo)
  The server's signature (v=) was checked only when the server sent it; a 235, a
  tagged OK or a +OK right after the client's proof logged the client in, so anyone
  who answered as the server took the message or the mailbox commands (RFC 5802
  section 5). The login now fails with the server-proof error and the connection
  closes.

- **security: the SMTP client drops what arrived in clear behind the STARTTLS go-ahead, so a reply injected there is not read as the first reply inside TLS** (2026-11-28 – tempraturbo)
  The bytes that came in the same read as the 220 of STARTTLS stayed in the
  client's buffer and answered the EHLO sent over TLS (the client side of
  CVE-2011-0411). The IMAP and POP3 clients already dropped them.

- **security: the SMTP server writes only what RFC 5321 allows of the EHLO name into Received and its reply, and tells a client the text of an exception only with HideErrorDetails off** (2026-11-28 – tempraturbo)
  A bare CR or a NUL in the EHLO argument reached Session.Helo, the 250 reply and
  the Received header the server adds, where some readers take a CR for a line
  break and see a forged header at the server's own trace position. The name is
  now its first word with only letters, digits, '-', '.', '[', ']' and ':'. The
  421 of a failing event, the 451 of a failing OnMessage and the IMAP SERVERBUG
  reply of a store failure follow the server's ErrorText rule (a generic text
  unless HideErrorDetails is off), on one line, instead of the exception message
  with its paths.

- **security: the SMTP server answers 503 to a BDAT outside a mail transaction and keeps no byte of a chunk it refuses** (2026-11-28 – tempraturbo)
  Before EHLO, AUTH or MAIL a BDAT chunk was written to memory and then to a
  temporary file up to MaxMessageSize, and only then refused with 554. A chunk
  with no MAIL or no recipients is now read in step with the client and
  dropped (RFC 3030).

- **security: the SMTP, IMAP and POP3 servers search a command line that arrives in pieces from where the last piece ended, not from its start** (2026-11-28 – tempraturbo)
  Every read searched the whole partial line again for its end: a line of up to
  1 MB sent a few bytes at a time before login cost the IMAP server about 10^11
  comparisons. TRALMailConnection.TakeLine keeps how far the line was searched,
  and the SMTP connection does the same.

- **security: the IMAP server unfolds a header field in linear time, so a received message folded at every few bytes no longer stalls FETCH ENVELOPE, BODYSTRUCTURE and SEARCH** (2026-11-28 – tempraturbo)
  The value was unfolded with a Delete per line break (O(n^2)), after lowering
  the whole header and copying it for each field asked. A field name is now
  compared in place, the value is unfolded in one pass, and SEARCH reads the
  header inside the message without copying it.

- **security: the IMAP server matches a LIST or LSUB pattern without backtracking, so a pattern of many wildcards no longer holds its poll thread** (2026-11-28 – tempraturbo)
  A pattern of a thousand '*' followed by a letter cost about 10^12 steps for
  each mailbox and stopped every connection of the poll thread. Runs of
  wildcards now count as one and the pattern is matched one row of the name at a
  time, which ends as soon as nothing can match.

- **security: the user names of the mail servers' Users are case-sensitive, as the mailboxes are** (2026-11-28 – tempraturbo)
  'Alice' logged in with the password of 'alice' and opened the mailbox of
  'Alice'. SASL names are not case-folded (RFC 4013) and the store keeps each
  spelling apart, so Users of TRALSMTPServer, TRALIMAPServer and TRALPOP3Server
  compare names exactly, also when the list is assigned from another one.

- **security: a login to the SMTP, IMAP and POP3 servers opens only the mailbox of the user the authenticator proved** (2026-11-28 – tempraturbo)
  With PasswordIsToken, XOAUTH2 or OAUTHBEARER a valid token of one user logged in
  as whatever user name the client typed. The user the authenticator fills in
  (Identity.Name: the token's subject, the Basic user) must now be the user who
  logs in; a token that names nobody logs in no one, and XOAUTH2/OAUTHBEARER take
  the token's user as the session's.

- **security: the MQTT broker's journal keeps the user of each session and its QoS 2 identifiers, compacts on a thread of its own and swaps the file in one step** (2026-11-28 – tempraturbo)
  - The user of a persistent session is written with it: after a restart the session is still its user's, so nobody else resumes, takes over or cleans it, and the permissions judge what is queued for it as that user. A journal written before keeps no user and still loads: its sessions belong to the first user who resumes them, as before.
  - The QoS 2 packet identifiers a session received and did not release are part of its state and go to the journal: a PUBLISH sent again with DUP after a restart is acknowledged and not routed a second time. Their release reaches the disk before PUBCOMP.
  - A compaction writes a second file, flushes it and puts it in the place of the journal in one step (MoveFileEx with MOVEFILE_REPLACE_EXISTING and MOVEFILE_WRITE_THROUGH, rename elsewhere): a crash or a failure anywhere leaves a whole journal, and the state in memory is never touched. A journal found only as its '.new' (a swap the old way stopped between delete and rename) is read. The client's session file gets the same swap.
  - The journal keeps no copy of the state: Flush costs what it writes, a compaction starts when the file is four times what the last one left and runs on a thread of its own that replays the file, with only the last bytes written meanwhile copied under the lock. A message for many sessions is written once and each session refers to it.
  1000 persistent sessions away and 400 QoS 1 messages of 100 bytes for all of them: 5247 ms (13.1 ms per message) and a journal of 54 MB before, 206 ms (0.5 ms per message) and 13 MB after. Journals are now 'RALMQB02' files; this version reads the '01' ones and writes them again in the new format, which an older RAL refuses instead of misreading.

- **security: OpenPGP certificates take a user ID, a subkey or a revocation only from a self-signature that verifies** (2026-11-28 – tempraturbo)
  TRALPGPCert.Load took any signature whose issuer subpacket named the
  primary key as a self-signature and applied its flags, expiry or revocation
  unchecked, and added every subkey with or without a binding: anyone could
  append a subkey of their own to Alice's certificate, get messages for
  Alice encrypted to it, and sign as Alice with it; a forged 0x20 revoked the
  key. Following RFC 4880 5.2.4 and 11.1, every certification of a user ID or
  attribute, direct-key signature, subkey binding and revocation made by the
  primary key is now verified over the data it covers; a user ID without a
  valid certification and a subkey without a valid binding are left out with
  their signatures, a certificate with no valid self-signature is not
  imported, and a subkey signs only when its binding carries a primary key
  binding signature (0x19) the subkey made. CheckSignature refuses a
  signature by a key the certificate does not let sign.

- **security: an OpenPGP packet or subpacket length near 2 GB is refused as truncated instead of allocating and reading past the data** (2026-11-28 – tempraturbo)
  RALPGPReadPackets, the signature subpackets and the multiprecision integers
  added the length to the position before comparing it with the data size; a
  4-byte length near 2^31 wrapped the sum below zero, passed the check and led
  to a 2 GB allocation and a read past the end of the buffer in Import or Open.
  The length is now compared with what is left.

- **security: S/MIME reads a constructed OCTET STRING in one pass, at any nesting, without recursion** (2026-11-28 – tempraturbo)
  TRALSMIME.Open and RALCMSVerify/RALCMSDecrypt (the eContent, and the
  encryptedContent before knowing whether the message is for this key)
  recursed once per level of a BER constructed OCTET STRING, copying the rest
  of it at every level, and joined the pieces one by one: a 100 KB message
  with 20000 levels needed about 1 GB and 20000 stack frames, and 100000 small
  pieces copied gigabytes. The pieces are now walked over their offsets, sized
  first and copied once; a piece that is not an OCTET STRING is refused
  (X.690 8.7.3).

- **security: mail boundaries and Message-IDs come from a cryptographic random source, and a text that holds the boundaries' mark goes quoted-printable** (2026-11-28 – tempraturbo)
  They came from Random, a seeded LCG: a reader of one message the server
  wrote (a contact form, POST <Domain>/send) could tell the next boundary and
  send a text whose lines open parts of its own in a message signed with the
  domain's DKIM key. Every boundary now starts with "=_ral", which neither
  quoted-printable nor base64 can hold, and a text holding it is written
  quoted-printable, so no line of a part can be one of its boundaries.

- **security: the mail reader walks nested multiparts without recursion and reads folded headers and encoded words in linear time** (2026-11-28 – tempraturbo)
  A message of a few hundred KB with thousands of nested multipart/mixed
  parts overflowed the stack of whoever read it (the POP3 and IMAP clients,
  TRALSMIME.Open, TRALOpenPGP.Open, an OnMessage), and each line was compared
  with every open boundary. The parts are now walked with a stack of the open
  multiparts, and a line is looked up among them by a binary search.
  A header folded in many short lines copied the whole field at every line,
  RALMailDecodeWords scanned to the end of the text for every "=?" that did not
  close, and the DKIM verifier searched the whole header text again at every
  block it read. Each is one pass now.

- **security: a received mail attachment's FileName is only the last component of the name the sender gave, without control bytes** (2026-11-28 – tempraturbo)
  RawFileName keeps the name as it was sent, as TRALMultipartFormData does for
  a multipart file: an application that saves to Folder + FileName can no
  longer be made to write outside the folder ("..\..\x.bat", "C:x", a NUL).
  RALMailSafeFileName gives the same rule for other names.

- **security: the MQTT client never follows a redirect from TLS to a plain connection** (2026-11-27 – tempraturbo)
  With FollowRedirect, a Server Reference that named a scheme (mqtt://host)
  was followed as it came: from an mqtts:// connection the client went to
  plain TCP and sent its user name and password, or its token, in clear to
  the host the broker named. A redirect from a TLS connection now keeps TLS:
  a Server Reference of mqtt:// or ws:// is not followed and the broker list
  is used instead, and a bare host:port keeps TLS whatever SSL.Enabled says,
  as TRALClient never leaves TLS on a redirect.

- **security: the MQTT-SN gateway judges a DTLS address by the server's lists, bounds its records and lets its sessions go when it stops** (2026-11-27 – tempraturbo)
  - A DTLS address whose ClientHello came back with the cookie is judged by
  the server's address plugins (lists, flood) before the gateway keeps a
  record of it; the plain port already did so at the CONNECT. A blacklisted
  address connected over DTLS before.
  - Records of addresses still connecting, or lost and about to go, are kept
  up to MaxClients again; past that a new address is ignored until some go.
  - When the gateway stops (the broker stops, or the gateway leaves it) every
  session of its clients is detached as when the client is lost, and
  DetachSession drops the wake callback: a will or any message routed to an
  MQTT-SN session while the broker stopped, or after it started again with
  the sessions kept in memory, called a method of the freed gateway thread.

- **security: the MQTT-SN gateway authenticates its clients as the broker authenticates a CONNECT and judges QoS -1 as a configured user** (2026-11-27 – tempraturbo)
  An MQTT-SN CONNECT opened a broker session with no authentication at all,
  under the empty user, and could take any session by its client identifier;
  a QoS -1 publication from any forged UDP source was published as the broker
  itself, $SYS and retained included.
  - TRALMQTTBroker.LoginClient judges a CONNECT of an extension's client as
  HandleConnect judges its own: the server's plugins and authenticators on
  the internal route, Users, AllowAnonymous, then OnConnect (Listener 'udp'
  or 'dtls'). MQTT-SN 1.2 carries no credentials, so its clients are
  anonymous; 2.0 authenticates by PLAIN (RFC 4616, a user name and password
  or a token) or by a SCRAM method of AuthMethods, whose result brute force
  hears (ReportLogin, now public).
  - The session is attached as the user proved; the identifier on a client of
  another address is taken over only by its user, and the one taken over,
  also by a TCP client, gets a DISCONNECT (2.0: Session taken over).
  - A CONNECT on an address ends what its former connection held: the old
  session is detached and no record of an old client identifier is left
  pointing at a client that is freed later (use after free).
  - QoS -1 goes through the address lists and is published by
  TRALMQTTBroker.PublishAs as TRALMQTTSNGateway.QoSMinusOneUser: Permissions
  judge that user; empty is an anonymous client, taken only where the broker
  takes anonymous clients. Never $ topics.
  - TRALMQTTSNClient sends a user name and password of its Authentication
  (TRALMQTTBasicAuth, a token) by PLAIN on 2.0.

- **security: the user names of the MQTT broker's Users stay case-sensitive when the list is assigned from another one** (2026-11-27 – tempraturbo)

- **security: the MQTT REST bridge serves retained messages under a safe type and refuses $ topics** (2026-11-27 – tempraturbo)
  GET retained/<topic> answered with the Content Type the publisher chose, so any MQTT
  client allowed to write a topic could store a text/html page served from the origin of
  the HTTP server (stored XSS). It keeps that type now only for JSON, plain text,
  octet-stream, PNG and JPEG, answers application/octet-stream otherwise, always with
  X-Content-Type-Options: nosniff, and puts the publisher's type in X-MQTT-Content-Type.
  POST publish/<topic> answers 403 for a $ topic, which the broker keeps from its MQTT
  clients too.

- **security: brute force protection of the MQTT broker counts wrong passwords of its Users list and of SCRAM** (2026-11-27 – tempraturbo)
  With no authenticator linked, a password judged against Users never reached the
  ppAuthResult plugins, so TRALBruteForcePlugin linked to the broker blocked nobody.
  The verdict now goes to them, as an authenticator's does, and so does the end of a
  SCRAM exchange; an address the white list trusts is not counted.

- **security: the MQTT broker refuses a will topic with a wildcard or in $ topics, or one its user may not write, and caps the session expiry of a DISCONNECT** (2026-11-27 – tempraturbo)
  A will topic is now checked as a Topic Name at the CONNECT: a wildcard or a $ topic is
  answered 0x90 in 5.0 and closes a 3.1.1 connection, so no will retained under 'a/#'
  makes every subscriber's decoder drop the connection in a loop, and no will forges a
  $SYS value. A will its user may not write is refused with 0x87 at the CONNECT.
  MaxSessionExpiry now holds for the Session Expiry a DISCONNECT asks and for an MQTT-SN
  client, as it did for the CONNECT.

- **security: the MQTT broker judges permissions by the user the authentication proved, binds a client identifier to it and serves a connection taken over no more** (2026-11-27 – tempraturbo)
  Permissions and %u now see TRALMQTTBrokerClient.User: the authenticator's identity (a
  token's subject), the Users entry (now case-sensitive) or the SCRAM user, never the
  user name the CONNECT declares; a declared name that differs is refused with 0x86.
  A client identifier belongs to the user whose session holds it: another user cannot
  resume, take over or clean it (0x85), so its queue never reaches someone else. %u and
  %c stand for one literal level: a value that is empty or holds '+', '#' or '/' leaves
  the rule out (CVE-2017-7650). A connection taken over gets 0x8E and nothing it still
  sends is served; the handlers read the session under the broker's lock and keep copies
  across the SUBACK, so a takeover with Clean Start cannot free what they use. A TCP
  client taking over an MQTT-SN session leaves that one to the gateway, which frees it.
  The REST bridge judges the identity an authenticator accepted, not the Authorization
  header.

- **security: the scheduler's health check shows a job's error text only where the server shows error details** (2026-11-27 – tempraturbo)
  By default (HideErrorDetails) the output says when a job failed, not why: job
  errors carry hosts, users and paths, and health routes are public. The server
  that judges is the health plugin's, else the scheduler's own.

- **security: job stores answer Read and Requeue only for job identifiers** (2026-11-27 – tempraturbo)
  The file store put the id into a file mask and a path, so an id taken from a
  request ('*', part of an id, '..\') could reach another job or a file outside
  the spool folder. RALIsJobId says whether a text is 32 hexadecimal digits; the
  file and database stores answer False for anything else, and the file store
  matches the id field of a marker exactly.

- **Security: the UniGUI engine answers a failure outside the handler with the server's 500, not with the exception's text** (2026-11-27 – tempraturbo)
  An exception in a plugin, in the encoding of the answer or in its write went
  up to UniGUI's Indy server, which answered 500 with the message whatever
  HideErrorDetails said. It is answered as on the Indy engine now: ErrorText,
  then OnServerError, or the exception goes on with RaiseError.

- **Security: the mORMot2 server no longer reports a client of unknown address as 127.0.0.1, nor changes mORMot2's RemoteIPLocalHostAsVoidInServers for the whole process** (2026-11-27 – tempraturbo)
  An empty RemoteIP became 127.0.0.1, so a client whose address mORMot2 did not
  give passed for the local machine to the address lists (a white list with the
  loopback trusted it). The engine set mORMot2's process-wide
  RemoteIPLocalHostAsVoidInServers to False to read the loopback, which changed
  every other mORMot2 server of the process. Each mode now asks the peer's
  address itself where mORMot2 leaves a loopback peer as '': the socket in the
  threads mode, the accepted address in the async mode, the http.sys request.
  An address still unknown stays empty.

- **Security: a tmSchema connection whose reset search_path fails no longer goes back to the pool** (2026-11-27 – tempraturbo)
  The Data API set the tenant's schema on a pooled connection and swallowed a failure
  to undo it, so the next request on that connection - a route of TRALDBModule, the
  GraphQL binding, the job store - read the tables of that tenant. Such a connection is
  now closed instead (TRALDBModule.ReleaseDatabase and TRALDBConnectionPool.Release take
  ABroken), and so is a MySQL one when the DBModule names no database to go back to.

- **Security: the schema of gettables and getfields reaches PostgreSQL as a param** (2026-11-27 – tempraturbo)
  The schema of the query string went into the catalog query between QuotedStr
  quotes, which only doubles a quote: on a PostgreSQL with
  standard_conforming_strings off a backslash escaped it and the text left the
  string (gettables?schema=\' union select ... from pg_shadow--). It is now the
  param :pschema of the query, compared with lower() on the server.

- **Security: the stored procedure route keeps out of the system schemas when ProcOptions.Schemas is empty** (2026-11-27 – tempraturbo)
  With Schemas empty every schema was taken, pg_catalog among them, so POST
  proc/pg_catalog.query_to_xml ran any SQL past OnValidateSQL, and pg_sleep held
  pool connections; MySQL's mysql and sys schemas the same. A call may now name
  its schema (schema.name) only when Schemas lists it, and with Schemas empty a
  procedure the catalog finds in a system schema (pg_*, information_schema,
  mysql, sys, performance_schema) is answered 404; listing the schema reaches it.
  TRALDBProcOptions.ListsSchema tells whether Schemas lists a schema. The rule
  holds for the route and for the RAL datasets (etProc).

- **Security: the Data API refuses filters and sorting on columns a resource does not let read** (2026-11-27 – tempraturbo)
  TRALDBCrudModule checked the names of a filter (name_sw=, rql=starts(...)) and
  of _sort only against the table, so a column of HiddenFields, or one outside
  Fields, could be searched a character at a time: the rows that came back told
  its value. WhereSQL and OrderSQL of TRALDBQuery take a TRALDBColumnAllowed, and
  the module passes TRALDBCrudResource.CanFilter (a column the resource can read,
  never TenantField); a refused column is answered 400 "Unknown field", as one
  the table does not have. DefaultSort, written by the developer, may still name
  any column.

- **Security: the Kwik client's Trusted checks the host name, not only the chain** (2026-11-27 – tempraturbo)
  With a pin or OnValidateServerCert the engine turns agent15's own checks off
  and judges after the handshake; Trusted was the platform's chain verdict
  alone, so a handler answering ACert.Trusted took a valid certificate issued
  for another name. RalKwik now matches the certificate's DNS and IP names
  (RFC 6125); ralkwik.jar is rebuilt. SSL.md and CLAUDE.md describe the host
  name check of every engine.

- **Security: Indy, fpHTTP and netHTTP clients send no token or application cookie to another origin on a redirect, and svAlways checks the host name** (2026-11-27 – tempraturbo)
  A redirect to another scheme, host or port kept the Authorization header and
  the application's cookies; only the jar's cookies for the new origin go now
  (TRALClientHTTP.SameOrigin, DropCredentials). Under svAlways, Indy and fpHTTP
  accepted any certificate a trusted CA issued, for any name; Trusted now
  covers the host name too.

- **Security: Indy and fpHTTP servers close a connection silent for SessionTimeout, and fpHTTP reads the body as it arrives** (2026-11-27 – tempraturbo)
  A client that sent nothing, or a byte now and then, held a thread for ever
  (slowloris): SessionTimeout (30 s) is now the read timeout of every connection
  on both engines. fpHTTP reserved the declared Content-Length before the
  request was judged; it now grows the body as bytes arrive, reads nothing past
  TRALLimitsPlugin.MaxRequestSize (ValidateRequest answers 413), and no longer
  lets fcl-web 3.2 copy more than the declared length into the body. On fcl-web
  3.3 the head keeps generous limits (1000 headers, 64 KB per line) instead of
  none.

- **Security: FastCGI, SCGI and uwsgi listen on 127.0.0.1 and serve only the web servers in AllowedPeers** (2026-11-27 – tempraturbo)
  The web server in front vouches for REMOTE_ADDR and HTTPS, and the port was
  open on every interface, so anyone reaching it could pose as any client. The
  listener now binds 127.0.0.1 unless IPConfig.IPv4Bind says otherwise, and
  AllowedPeers (empty: this machine only; '*' any) is checked on accept.
  Also on these engines:
  - the CGI variables are kept as the bytes that came (TRALCGIVariables), so a
  UTF-8 path or header no longer turns into mojibake on Delphi;
  - a FastCGI PARAMS record with two huge lengths no longer overflows their sum
  and reads outside the buffer;
  - Active := False waits for every connection thread instead of giving up after
  5 s and freeing the server under a running handler;
  - FastCGI writes a whole answer (head, body and the end records) in one send
  instead of three sends per record.

- **Security: header names and Content-Disposition file names lose CR, LF and control characters on every engine** (2026-11-27 – tempraturbo)
  A file name taken from a client (multipart or filename*) went raw into the
  Content-Disposition of the answer, and the FastCGI, SCGI, uwsgi, XSocket and
  in-process engines wrote header names unfiltered, so a CR/LF could split the
  answer.

- **Security: TRALGraphQLDBBinding exposes only the columns Fields and HiddenFields allow, to the Roles it names** (2026-11-27 – tempraturbo)
  Every column of a bound table was a field and a filter, and the query was
  "select *", so a password hash or a token column could be read and searched by
  anyone who reached the endpoint. HiddenFields ("table.column" or "column" for
  every table) leaves a column out of the type, the filters, orderBy and the
  select itself; Fields, when it names columns of a table, exposes only those; a
  hidden key has no field by key; Roles (any of them, comma separated) is asked
  of the request's identity before a list or a row is read, as
  TRALDBCrudModule does for its resources.

- **Security: the text of an exception in a GraphQL resolver follows HideErrorDetails** (2026-11-27 – tempraturbo)
  An exception raised by a resolver (a database error of TRALGraphQLDBBinding,
  with its table, SQL and host) went to the client in "errors" whatever the
  server said. TRALGraphQLModule now gives the execution its ErrorText
  (TRALGraphQLExecution.OnErrorText), so HideErrorDetails answers the generic
  text; TRALGraphQLResolve.Fail still answers its message as it is, and the 500
  of a wrong schema follows the same rule. Variables that are not JSON are a
  request error ("Variables are invalid JSON.") instead of a 500.

- **Security: GraphQL introspection gets limits of its own, and TRALGraphQLModule.Introspection turns it off** (2026-11-27 – tempraturbo)
  Introspection was outside every limit: aliases of __schema repeated the whole
  schema, and fields { type { fields ... } } multiplied it by itself, so one
  request could build gigabytes of JSON. Introspection still stays out of
  MaxDepth and MaxComplexity, so GraphiQL keeps working with tight limits, but
  an operation may now select at most RALGraphQLIntrospectionMaxFields (500)
  introspection fields, RALGraphQLIntrospectionMaxDepth (20) levels of them, and
  __schema, __Type.fields, __Type.inputFields, __Type.interfaces and
  __Type.possibleTypes once each, every spread of a fragment counting (the rules
  of graphql-java's good faith introspection). The GraphiQL introspection
  selects 190 fields 13 levels deep. Introspection (default True) on the module
  and on TRALGraphQLExecution refuses __schema and __type where the schema is not
  public; __typename always answers.

- **Security: GraphQL validates and measures each fragment once, so spreading fragments no longer costs exponential time** (2026-11-27 – tempraturbo)
  The validation walked every spread of a fragment again, and so did the measure
  of MaxDepth and MaxComplexity: a 1.5 KB document whose fragments each spread
  the previous one twice held a thread for hours. Each fragment is now validated
  once and its cost kept (fields, depth and nesting), the cost is summed in Int64
  and saturates instead of wrapping below MaxComplexity, and selection sets
  nested deeper than RALGraphQLMaxNesting once fragments are spread are refused,
  whatever MaxDepth says. Fragments are found by a sorted index, and the
  execution groups fields by response name through one too, so neither grows
  with the square of the document. Response names and fragment names are now
  compared case-sensitively, as the specification says.

- **Security: the GraphQL and RQL parsers refuse documents nested too deep instead of running out of stack** (2026-11-27 – tempraturbo)
  A GraphQL document nested deeper than RALGraphQLMaxNesting (256) levels of
  selection sets, list or object values or list types is a syntax error, and an
  RQL filter nested deeper than RALDBFilterMaxNesting (64) and/or/not groups
  answers ERALDBFilterError. Before, one byte per level ('[' or '{') was enough
  to overflow the thread's stack, which kills the process on FPC.

- **Security: a WebSocket route behind authentication takes only its own origin unless told otherwise** (2026-11-27 – tempraturbo)
  With AllowedOrigins empty any page could open such a route from the browser with the user's cookies (cross-site WebSocket hijacking). Empty now means the route's own origin when the server has authentication and the route does not skip it, any origin on a public route as before, and '*' any origin everywhere. A connection ending (Detached) while its hub is freed no longer uses the freed hub or route: the hub waits for it.

- **Security: the sticky cookie of an upstream no longer reveals the address of its server** (2026-11-27 – tempraturbo)
  Its value was the FNV hash of the server URL, which trying the likely addresses undoes. It is now an HMAC-SHA256 of the URL under Sticky.Secret (empty: a random key of the process), kept in the server once made.

- **Security: access log fields are escaped and /metrics sits behind the server's authentication** (2026-11-27 – tempraturbo)
  TRALLogPlugin wrote the user, the path, Referer and User-Agent raw into common and combined lines, so a value with quotes or a line break forged log lines; quotes, backslashes, control bytes (and blanks in the user) are now written as \xHH, as the balancer and NGINX do. OnLog runs outside the log's lock, so a slow handler stalls only its own request, and FlushInterval (0, as before, writes each line at once) lets lines wait in memory and go to the file in one write. TRALMetricsPlugin answered every client with the routes and their error counts: PublicPath (default False) now decides whether Path skips authentication.

- **Security: SignalR negotiate tokens are bounded and found without a scan** (2026-11-27 – tempraturbo)
  Every negotiate walked all live tokens under one lock, converting each one, and the list had no ceiling: a flood of negotiates made every handshake wait. The tokens now sit in a queue in the order handed out, leaving from its front when used, expired or past MaxPendingTokens (10000, 0 for no limit), and a handshake finds its token by binary search.

- **Security: hub methods no longer send exception texts to clients, and client groups can be refused** (2026-11-27 – tempraturbo)
  An exception in a TRALHubModule method reached the caller as its raw message (SQL, paths, database hosts). DetailedErrors (default False) now decides, as on the SignalR module; a generic text names the method otherwise, and ACall.Fail still goes as written. With ClientGroups, hub.join passes through OnJoin, which may refuse a group, and MaxClientGroups (32, 0 for no limit) bounds how many groups a client joins itself.

- **Security: MQTT over WebSocket answers one ping at a time** (2026-11-27 – tempraturbo)
  TRALWebSocketChannel queued a pong for every ping, so a client that sent pings and read nothing grew the broker's memory as fast as it could upload. While a pong is still unsent the next pings get none, which RFC 6455 5.5.3 allows.

- **Security: the Redis client no longer trusts the lengths and nesting a server replies with** (2026-11-27 – tempraturbo)
  A reply such as '$2147483647' overflowed the length check and copied 2 GB
  from a 16 KB buffer (an access violation), and '*1' repeated a few thousand
  times overflowed the stack: a hostile server, or anyone on a connection
  without TLS, could bring the process down. Lengths and counts are parsed
  strictly, a string above RALRedisMaxBulkSize (512 MB, the server's own
  default) and replies nested deeper than RALRedisMaxDepth (64) are refused with
  ERALRedisError, and a large string is read straight into its result instead of
  growing the read buffer to its size.

- **Security: TRALMethodOverridePlugin no longer takes the method from the query by default** (2026-11-27 – tempraturbo)
  A POST with ?_method=DELETE needs no CORS preflight, so a page of another
  site could post a form that became a DELETE with the user's cookies.
  QueryParam is now empty by default (only X-HTTP-Method-Override, which forces
  a preflight); set it to '_method' with CSRF protection on those routes.
  The rate limit's rkUser counted the Basic user name before anyone checked
  its password, so requests with a victim's name and a wrong password spent
  the victim's quota: the name is now counted with the address it came from.
  Its token bucket no longer holds one lock for every client around the trips
  to the store (Redis): each key takes one of 16 locks.

- **Security: TRALForwardedPlugin takes the host a client names only when told to** (2026-11-27 – tempraturbo)
  X-Forwarded-Host (and host= of Forwarded) became ARequest.Host whenever the
  peer was a trusted proxy, though many proxies pass the client's own value on,
  so a client could choose the host of password-reset links, redirects and
  Swagger. It is now read only with TrustForwardedHost (default False) and only
  when it is a valid host[:port]; TrustForwardedProto (default True) does the
  same for the scheme. When the lists of X-Forwarded-Proto or -Host do not line
  up with X-Forwarded-For, the rightmost value (the nearest proxy's) is taken,
  not the client's leftmost one, and TRALHttpsRedirectPlugin reads the last
  X-Forwarded-Proto too.

- **chore: the address parser of RALSecurity stays private, so it never clashes with RALForwarded's RALParseIP** (2026-11-27 – tempraturbo)

- **Security: a Location from a server behind the proxy can no longer become an open redirect** (2026-11-27 – tempraturbo)
  TRALProxyModule and TRALBalancer made a backend Location relative by cutting
  its origin, so 'http://backend//evil.example/' reached the client as
  '//evil.example/', another host to a browser, and the origin matched without
  a boundary ('http://b:8080' cut 'http://b:80801/x'). RALRelativeLocation
  (RALProxyCore) cuts only at '/', '?', '#' or the end and leaves one leading
  slash. In the same balancer pass: 'Transfer-Encoding: gzip, chunked' is
  answered 501 instead of going on as plain chunked (the backend read gzip as
  the body); the servers of the routes are resolved when the balancer starts or
  reloads and refreshed by a thread of its own, so a slow DNS no longer stalls a
  poll thread every 30 s; and a connection copies the address under the lock
  the refresh writes it with.

- **Security: encoded '..' segments are refused by the balancer and the path traversal plugin** (2026-11-27 – tempraturbo)
  TRALBalancer answers 400 to a target whose path holds a '.' or '..' segment,
  plain, percent-encoded ('%2e%2e', '.%2E') or split by '\' or an encoded slash:
  its plugins judged the path with the segments resolved while a server behind
  could read it otherwise. TRALPathTraversalPlugin looked for '../' in a path
  FixRoute had already resolved, so it almost never fired; it now refuses the
  encoded and backslash forms FixRoute leaves for a module to decode, and counts
  the try toward brute force as before. Both use RALHasDotSegment (RALTools).

- **Security: brute force, flood and rate limit can count a whole IPv6 prefix as one client** (2026-11-27 – tempraturbo)
  A host is given a whole IPv6 /64, and counting each of its addresses let it
  guess passwords or flood without limit by changing address. The brute force
  and flood protections and the rate limit (rkIP) take IPv4Prefix and
  IPv6Prefix: the leading bits of an address that make one client
  (RALClientPrefix). The brute force and flood tables are spread over 16 locked
  lists and bounded by MaxEntries: a new client in a full list takes the place
  of the one seen longest ago, so rotating addresses no longer grows memory or
  makes every insertion slower under one lock.

- **Security: the response cache key is canonical and the cache can be bounded** (2026-11-27 – tempraturbo)
  The key of a cached answer carries the scheme and the host, and every query
  name and value and every Vary header percent-encoded, with the params sorted by
  name: a value holding '&', '=' or '|' no longer stands for other params, and two
  hosts of one server no longer share answers (cache poisoning). A cached route
  may list its KeyParams, so params outside the list do not make new entries.
  TRALResponseCachePlugin.MaxEntries and MaxCacheSize bound what one process
  keeps; past them the oldest answers leave the store.

- **Security: DTLS servers check the client's address with a cookie before the handshake** (2026-11-27 – tempraturbo)
  A DTLS server context now answers a ClientHello with a HelloVerifyRequest
  (RFC 6347 4.2.1) until it comes back with the cookie of its address, an
  HMAC under a secret of the context that lives a minute or two. A forged
  source gets a few bytes instead of the certificate chain, so the MQTT-SN
  gateway is no longer a UDP amplifier. TRALTLSContext.DTLSListen is the
  stateless door: the gateway keeps nothing for an address until its
  ClientHello carries a valid cookie, so forged sources no longer cost a peer
  and an SSL object each.

- **Security: the balancer gives a request head HeaderTimeout from its first byte** (2026-11-27 – tempraturbo)
  A byte now and then no longer keeps a connection open for days (slowloris):
  the deadline of a head starts with its first byte and no read renews it. A
  head that arrives in pieces is searched once, from where the last search
  stopped, on the client and the backend side, and so are the WebSocket
  handshake heads of the MQTT channel and of TRALWebSocketClient.

- **Security: create the self-signed private key readable by its owner only from the first byte** (2026-11-27 – tempraturbo)
  TRALSelfSignedPlugin wrote the .key and the .pfx with the default
  permissions and only then restricted them (POSIX), leaving a moment when
  another local user could open the file and keep it open; on Windows it
  restricted nothing, so a key in the executable's folder or a shared
  Folder took the folder's ACL. Both are now created with O_CREAT|O_EXCL
  and mode 0600 on POSIX (a folder made for them gets 0700), and on Windows
  with a protected DACL of the owner and SYSTEM only. The .crt and the
  fingerprint file are public and keep the folder's rights.

- **Security: give TRALCriptoOpenSSL a random IV and an HMAC, drop its ECB, and document the cache timing of the Pascal AES** (2026-11-27 – tempraturbo)
  TRALCriptoOpenSSL offered AES-ECB and CBC with a fixed IV (16 zero bytes
  unless the IV property was set) and no authentication: equal messages
  ciphered alike and a changed byte went unnoticed. It now writes the format
  of TRALCriptoAES - a random IV per message, the CBC ciphertext and an
  HMAC-SHA256 checked in constant time before anything is decrypted - and a
  TRALCriptoAES under rkdNone without AuthData reads it, and the other way
  round. The ECB values of AESType and the IV property are gone: raw AES
  with an IV of your own is TRALOpenSSL.EncryptAESStream.
  The Pascal AES of RALCriptoAES and RALAESGCM looks up tables by secret
  bytes, which a process sharing the CPU cache can time; the units and the
  guides now say so, and point to TLS or TRALCriptoOpenSSL where neighbours
  are not trusted.

- **Security: refuse a SCRAM server that asks too few or too many iterations, and stop the salt telling which users exist** (2026-11-27 – tempraturbo)
  TRALSCRAMClient took any iteration count the server sent: a fake server
  or a man in the middle asking i=1 got a proof that tests passwords offline
  almost for free, and one asking two billion held the client in PBKDF2. It
  now refuses a count outside MinIterations (4096, RFC 7677) and
  MaxIterations (1 000 000; 0 = no limit). TRALSCRAMServer answered an
  unknown user with a new random salt on every try, while a real user's salt
  stays the same: two tries told whether an account exists. The salt of an
  unknown user is now an HMAC of the name under a key of the process
  (RFC 5802 9).

- **Security: count every guess at an OAuth2 client secret, keep public clients to the code flow, and check JWT iss and aud** (2026-11-27 – tempraturbo)
  TRALServerOAuth2 told the brute force plugin about wrong client secrets
  only on the token endpoint: introspection and revocation take the secret
  too, and now count. A client without a secret (a public one, which
  OnValidateClient was told to accept for authorization_code) was also
  granted client_credentials, introspection and revocation: it now reaches
  OnValidateClient only with a code or a refresh token (RFC 6749 4.4). A
  RouteScopes line that names no route of the server or its modules left
  that route open; the server now refuses to start (ecOAuth2RouteScope).
  TRALServerJWTAuth gets Issuer and Audience: written into the tokens it
  issues and required of every token it checks, so a token of another
  service sharing the key is refused.

- **Security: check the Digest uri against the whole request-target** (2026-11-27 – tempraturbo)
  TRALServerDigest compared only the path of the uri the client signed with
  the path of the request: a man in the middle could change the query string
  (?valor=10 to ?valor=10000) and keep the Authorization header, and with a
  PathBase every Digest login was refused. The uri's query must now hold
  exactly the query params the handler reads, and its path is compared with
  the path as it arrived (TRALRequest.OriginalPath, kept by ValidateRequest
  before PathBase and ApiVersioning rewrite Query).

- **Security: stop a stray quote in WWW-Authenticate looping the client, and a 4-byte DER length passing the bounds check** (2026-11-27 – tempraturbo)
  A '"' or ';' that starts no token made the auth-params reader return the
  same piece forever: a server (or anyone on plain http) answering 401 with
  it froze the Digest client at full CPU while it held the authenticator's
  lock. The reader now skips the byte. In the DER reader a length near 2^31
  made "APos + length" wrap around and pass the check, and the next reads
  went far past the buffer (S/MIME, DKIM, JWKS keys): the length is now
  checked against what is left.

- **Security: tie an OpenID Connect login to the browser that started it** (2026-11-27 – tempraturbo)
  TRALOIDCLogin took any answer that brought a known state, so a link with
  the state of someone else's login logged the victim into that account
  (login CSRF). The login now sets an HttpOnly, SameSite=Lax cookie
  (raloidc_*) whose value the state keeps, and the callback refuses an
  answer without it and clears it. The state is taken by the store's
  Delete, so two answers at once do not both pass, and TRALTOTP spends a
  code through the store's atomic counter for the same reason.
  RALOIDCSafeRedirect refuses control bytes, blanks and a backslash
  anywhere (a browser turns "/<TAB>/evil.com" into "//evil.com") and a
  return longer than 2 KB.

- **Security: require the AES body cipher, bind its MAC to the exchange and derive its key with PBKDF2** (2026-11-27 – tempraturbo)
  The cipher was optional both ways: a man in the middle who stripped
  Accept-Encription got the answer in clear, and one who stripped
  Content-Encription from an answer could hand over a body of his own; a
  captured encrypted body could be sent again days later, or pasted into
  another exchange, and its MAC still matched.
  TRALCriptoPlugin.Required (on with a Key) answers 415 to a body in clear
  and 406 to a request that does not accept the cipher; CriptoOptions.Required
  on the client refuses a success answered in clear (ecCryptAnswerPlain).
  Every encrypted exchange carries Encription-Nonce; the MAC covers the
  direction, the method, the nonce and the status of the answer
  (RALCriptoContext, CriptoOptions.AuthData) and the AES size, so an answer
  belongs to its request only. The plugin refuses a nonce outside
  ReplayWindow (300 s) and an encrypted body it took before, keeping at most
  ReplayCacheSize nonces (1 000 000).
  The key text goes through PBKDF2 by default (RALCriptoKeyDerivation =
  rkdPBKDF2) with a salt each installation can set (RALCriptoKeySalt);
  rkdNone refuses a key shorter than the AES size (ecCryptWeakKey). Both
  ends must be this version. The InProc engine now passes Accept-Encription
  to the server, which answered in clear before.

- **Security: verify the certificate of the OAuth2 and OpenID Connect fetches** (2026-11-27 – tempraturbo)
  The JWK set, the introspection, the discovery document and the token
  endpoint were fetched with a client that left the certificate to the
  engine, and Indy and fpHTTP check none: whoever sat between the server
  and the identity provider could hand over their own keys or an "active"
  verdict. TRALServerOAuth2, TRALOIDCLogin and TRALClientOIDCAuth get
  FetchSSL (https required and svAlways by default; Pins for a self-signed
  issuer) and OnValidateFetchCert. RALOAuth2Fetch prefers the engines that
  verify against the system store, follows no redirect while it carries a
  client secret, and answers status 0 with the reason instead of raising.
  An issuer on plain http now needs FetchSSL.Required := False.

- **Security: a multipart delimiter after 64 KB of content with no line break no longer splits the body** (2026-11-27 – tempraturbo)
  The decoder flushes its 64 KB line buffer when it fills with no line break,
  and then read the bytes after the flush as the start of a line: a part whose
  content ran 65536 bytes straight into "--boundary" CRLF opened a new part
  there, while a strict parser (a proxy, a WAF) saw content. The rest of a line
  a full buffer flushed is content until its CRLF, also while headers are read.

- **Fix security holes in route params, the params name index, authentication by path, role claims and decoded paths** (2026-11-27 – tempraturbo)
  - A header, cookie, field or query param sent with the name of a route param
  no longer shadows it: the value the route checked replaces the query param
  of that name and is found first by ParamByName, Get and GetKind
  (TRALParam.FromRoute). The Data API takes its key from the path only.
  - The params name index hashes names with a key drawn per process
  (HalfSipHash-2-4, RALKeyedHash) and folds only A..Z, so names a client picks
  to share one chain no longer make a form parse quadratic before
  authentication.
  - IncludePaths and ExcludePaths of an authenticator no longer switch
  authentication off on the paths it skips.
  - Roles of a JSON array claim are kept whole: the group "IT admin" no longer
  grants the role admin.
  - An engine that hands a decoded path (Indy, UniGUI, Sagui, the CGI variables
  of FastCGI and SCGI) sets it with TRALRequest.SetDecodedPath: a %3F in the
  path no longer turns into a query string decoded a second time.
  - Request path segments are not trimmed: /admin%20 is not /admin.
  - The client encodes the names of query params as well as their values.
  - The status page and the error pages no longer name the version of RAL or of
  the engine.

- **Security: spooled request bodies are readable by their owner only** (2026-11-27 – tempraturbo)
  TRALTempFileStream creates its file in mode 0600 off Windows. The spool
  folder is the system's temporary one by default, shared by every user, and
  the file was created 0644 there: another local user could read an upload,
  a form with a password or personal data while the request lasted, and for
  good if the process died in the middle.

- **Security: FixRoute resolves dot segments, so '/x/..' and '....//' no longer pass as paths** (2026-11-27 – tempraturbo)
  FixRoute, which every request path goes through, removed the literal text
  '../' in a single pass: '/files/..' passed as it was, and '/a/....//b'
  became '/a/../b'. It now resolves '.' and '..' segments as RFC 3986 5.2.4
  does - '/a/../b' is '/b', nothing goes above '/' - which is also how the
  servers behind a proxy read the path. Dots inside a segment ('a..b') stay.

- **Security: a multipart filename comes without directories, and only a delimiter at the start of a line splits the body** (2026-11-27 – tempraturbo)
  - TRALMultipartFormData.Filename of a received part is only the last
  component of what the sender wrote, with no directory, drive, NTFS stream
  or control byte (RFC 7578 4.2): SaveToFile(Folder + Param.FileName) with
  "../../www/shell.aspx" wrote outside the folder. The text as sent is kept
  in RawFilename.
  - A delimiter is recognized only at the start of a line, followed by blanks
  and its line break (RFC 2046 5.1.1), and nothing after the close
  delimiter is parsed: a content line holding "x--boundary--" ended the body
  there, so a strict proxy and RAL saw different parts.
  - Names and filenames that are not ASCII arrive intact on Delphi, where
  every byte above 127 went through the ANSI code page.

- **Security: a stored dataset can no longer give a field a size that exhausts the client** (2026-11-27 – tempraturbo)
  The BIN, JSON and BSON readers check the size of each field they read off the
  wire, as they check its type: a text up to RALMaxStringFieldSize (1 MB), a
  decimal scale up to 64, never negative (RALIsFieldSize). A memtable reserves a
  text's size in every record, so a small answer from a hostile server, or from
  someone in the middle, declaring a 2 GB text field took the client down.

- **Security: a BSON document can no longer ask for more memory than its own bytes** (2026-11-27 – tempraturbo)
  The reader bounds the root document by what the stream really holds, and with
  it every string and binary length inside: a 20-byte answer declaring a 2 GB
  document and a 2 GB string allocated 2 GB before reading anything. It is
  refused at once now, as a document that lies about its size.

- **Security: a JSON object with many members is no longer parsed in quadratic time** (2026-11-27 – tempraturbo)
  TRALJSONObject keeps its names as UTF-8 in an array and, above eight members,
  a hash index of them, so the duplicate check the parser makes for every key,
  Find, Get and Add take constant time, and Delphi no longer converts every name
  to UTF-16 to compare it. A body of 100,000 keys held a server thread for
  minutes; it now parses in milliseconds.

- **Security: deeply nested JSON no longer overflows the stack when it is freed or written** (2026-11-27 – tempraturbo)
  TRALJSONObject and TRALJSONArray free their values from a list instead of
  recursively, and ToJSON walks the tree with a stack of its own, writing every
  value once into a single buffer. A document of nested brackets, freed after
  a failed parse, brought a thread down; any JSON input reaches it (a Bearer
  token, a request body, a hub message). Strings are escaped straight over
  their UTF-8 bytes, with no trip through UTF-16.

- **Fix security holes in the WhatsApp Web channel, its delivery to linked devices and the reconnect loops that get a number banned** (2026-11-26 – tempraturbo)
  Security: the Noise handshake checks the server's certificate chain against
  WhatsApp's root key; the session (identity, Signal keys and sessions) is sealed in
  the bot's Store with AES-256-GCM under a key derived from the Token, and a logout
  clears every key; media is fetched only over HTTPS from WhatsApp's hosts and up to
  MaxDownloadSize; phone numbers are masked in the log.
  The number: a reconnect waits 2 s doubled up to ReconnectMaxDelay, with jitter, and
  goes back to 2 s only after 5 minutes online; ReconnectLimit connects per
  ReconnectWindow are counted in the Store, across restarts; a ban or a session
  replaced elsewhere is a pause kept in the Store (OnPaused, ClearPause); a logout, an
  outdated client or an expired pairing stops the channel (OnStopped) instead of
  logging in again.
  Delivery: a message is encrypted for every device of the recipient (usync device
  lists) and copied to our own other devices, a group's sender key is renewed when its
  members change, receipts and retry receipts work both ways, a message that arrives
  twice reaches the bot once, keepalive pings find a dead connection, prekeys are
  counted and topped up after login, the QR refs rotate as the phone expects, and the
  client version is read from web.whatsapp.com.
  Threads: a connection thread owns connects and events, the socket's thread never
  waits, the bot's handlers run on Workers (SyncEvents runs the events on the main
  thread), and Stop no longer races the connection.
  Also: replies, edit, revoke, ReactionMessage and OnReaction, MarkRead, media sent and
  received in pieces, calls rejected (RejectCalls), LoginTimeout, and OnTrace, which
  shows every protocol node in and out with the numbers masked. The folder's README.md
  records the whatsmeow and Baileys commits the protocol follows and what to do when
  WhatsApp changes it. RALModuleChatWhatsAppWebDsgn builds on Delphi: its .dcr was
  missing.

- **Add WS-Security UsernameToken to the SOAP server and client, and canonical XML (C14N 1.0 and exclusive)** (2026-11-08 – mobius1qwe)
  Add TRALServerWSSecurityAuth (RALWSSecurityAuth): an authenticator that checks the
  UsernameToken of SOAP envelopes, with the password as text or digest, nonce and creation
  time against replays (ReplayStore for several servers), OnGetPassword, OnValidate and
  OnGetRoles; a refusal is answered as the fault wsse:FailedAuthentication in the version
  of the envelope. TRALSOAPClient gains Security (the UsernameToken of every envelope) and
  OnBuildHeader. The envelope is parsed once for the authenticator and the operation, and
  the wsse:Security block it processed no longer faults on mustUnderstand.
  Add RALXMLC14N: Canonical XML 1.0 and Exclusive XML Canonicalization, with or without
  comments, of a document or a subtree, with the InclusiveNamespaces PrefixList.
  Add TRALAuthServer.AnswerRefusal, so an authentication scheme can answer a refusal in its
  own form; ratWSSecurity in TRALAuthTypes; TRALXMLNode.AttributeValue.

- **Fix a security hole: brotli compression pinned a core on an empty body and leaked 1 KB per body** (2026-10-04 – tempraturbo)
  Both come from pascal_brotli's TBrotliCompressionStream, the same in the
  commit the submodule pins and in its upstream main (54dd744, 04/10/2026).
  Write sizes its output buffer by its input, so on an empty body it had no
  room for the stream header and looped for ever - reachable by any client:
  over HTTP, an empty file the WebModule served to a request taking br, on a
  server with brotli linked and no zstd, never answered, and the server
  burned 5 s of CPU in the next 5 s with no request at all, one core pinned
  for good per such request. And Flush, which the destructor runs, takes a
  GetMemory(1024) it never gives back, so a server answering in brotli lost
  1 KB on every response: 314 KB in 300 compressions on Delphi, 317 KB on
  FPC.
  TRALCompressBrotli.InitCompress drives the brotlilib encoder itself now:
  one instance for the whole body, where the class built one per 64 KB
  piece plus the ones that finished it - an encoder is the costliest thing
  brotli makes, and pieces compressed apart compress worse. What goes out
  is one standard brotli stream, which any decoder reads, the RAL of before
  included - checked on Delphi and FPC, each reading the other's output and
  an older RAL reading both, and against Node's decoder. A failing encoder
  raises emCompressFailed, where a piece could go missing in silence.
  Decompression keeps the class, which frees what it takes.
  Found by the orchestrator's FPC matrix, whose heap check ran with brotli
  for the first time.

- **Fix a security hole: BlockedExtensions served a name ending in a dot on FPC** (2026-10-04 – tempraturbo)
  Windows drops trailing dots and blanks from a name it opens, so x.ini.
  and "x.ini " are x.ini. Delphi's ExpandFileName asks the system and
  judged x.ini; FPC's works on the text, judged a name with no extension
  and served the file BlockedExtensions refused, on fpHTTP and mORMot2
  alike. ResolvePath refuses on Windows a path segment ending in a dot or
  a blank, "." and ".." aside, on both compilers - the way it refuses ':'
  - so x.txt. is a 404 on Delphi too, where it used to serve x.txt.
  Found by the orchestrator's new audit suite.

- **Fix a security hole: forged enum bytes read and jumped outside their tables** (2026-10-04 – tempraturbo)
  Delphi compares an enum of up to 128 members as a signed byte, on Win32
  and Win64 alike, so the range guards the first round of 02/10 put on a
  byte cast to an enum - "Ord(x) > Ord(High(x))" in RALFieldTypeName and
  StorageLinkClassOf - let every ordinal from 128 to 255 through and
  indexed before their tables: RALFieldTypeName(TRALFieldType(250)) was an
  access violation. FPC's four-byte enums kept those guards honest, but
  not the case of TRALDB.RALFieldTypeToFieldType: any value past the last
  member jumped through its table into an access violation there, and
  Win32 took 128 for sftShortInt. The guards compare as Cardinal now, and
  both type mappings check before their case.
  The BIN, JSON and BSON storages and the params of a DBWare request body
  - read on the server before any SQL is validated - check the number with
  RALIsFieldTypeOrdinal before the cast and refuse the stream otherwise,
  and a fieldtype past the last member in a schema JSON becomes ftUnknown.
  The JSON reader cut the number to a byte first, so 256 came back as the
  first type. The other bytes of a request body that become an enum - the
  JSONType, DateTimeFormat and FieldCharCase a storage link sends with its
  properties, the DriverType and ExecType of each DBWare statement - go
  through TRALBinaryWriter.ReadEnum, which refuses one past the last
  member.
  Found by the orchestrator's new audit suite.

- **Security: harden the WebModule and add opt-in protections to the server** (2026-10-04 – tempraturbo)
  - The WebModule answers only the URLs under its Domain. It served every URL,
  taking those another module was meant to answer.
  - TRALWebModule.FollowLinks, True by default as before: False refuses a file
  reached through a symbolic link or a junction below DocumentRoot, which may
  lead out of it.
  - Files go out with X-Content-Type-Options: nosniff, and .mjs, .wasm and
  .woff2 have their proper types so that nosniff does not break them.
  - The session cookie goes out SameSite=Lax, and
  TRALServerJWTAuth.CookieSameSite sets the raltoken cookie's (by default none
  is written, as before). TRALCookieSiteScope starts with cssDefault now, so an
  explicit cssLax is written.
  - TRALServer.HideErrorDetails, off by default: a 500 says "Internal Server
  Error" instead of the exception's message, which from a driver names tables
  and quotes SQL. Every engine, TRALDBModule and the FireDAC DAO answer
  through TRALServer.ErrorText; OnServerError still gets the exception.
  - TRALServer.SecurityHeaders, empty by default: nosniff, X-Frame-Options,
  Referrer-Policy, Strict-Transport-Security under TLS and a deny-all
  Content-Security-Policy on every answer.
  - TRALCriptoOpenSSL refuses an empty key and cuts or zero-pads the key and
  the IV to the cipher's sizes: OpenSSL read past a short key.

- **Fix a security hole: BlockedExtensions served blocked files through NTFS stream names and 8.3 aliases** (2026-10-04 – tempraturbo)
  On Windows /x.ini::$DATA is x.ini itself under a name with no extension, and
  BANCO~1.SQL is banco.sqlite under its short name: both were answered 200 with
  a file BlockedExtensions should have refused, on every engine. A path with ':'
  is refused on Windows, one with a byte below 32 everywhere, and a name with
  '~' is judged by its long name.

- **Fix a security hole: CR, LF and NUL in a header or cookie split the response** (2026-10-03 – tempraturbo)
  A value an application takes from a request and sends back - a query param
  echoed into a header, a file name into Content-Disposition, a cookie - could
  end the header line where the client chose and write headers of its own
  (response splitting), on Indy and mORMot2 alike.
  RALSafeHeaderText turns CR, LF and NUL into a space, as RFC 9110 5.5 asks of
  a recipient. It runs where headers leave: AssignParams/AssignParamsText for
  the header and cookie kinds, the cookie builder every engine shares, Sagui's
  header map, the QUIC frame, the ContentType/ContentDisposition setters, the
  WWW-Authenticate of Indy, fpHTTP and UniGUI, and the netHTTP and OkHttp
  clients, which build their own.
  The cookie builder came with it: Expires is written with RALHTTPDate, which
  does not depend on the locale's time separator, and a plain cookie carries
  Path=/. RALHTTPDate, RALAssignProperties and RALAssignOwned land in RALTools
  here too.

- **Fix security holes in the WebModule: no files without a DocumentRoot, and sessions that work** (2026-10-03 – tempraturbo)
  An empty DocumentRoot served the executable's folder - its .ini files,
  certificates and local database - on a route that skips authentication. It
  serves nothing now, and UseApplicationPathAsRoot brings the old behaviour
  back on purpose. A relative DocumentRoot is taken from the executable's
  folder (it answered 404 to everything), and a folder, a Windows device name
  and an absolute path from the wire are refused. BlockedExtensions lists
  extensions never served, empty by default. The project wizards generate
  DocumentRoot = 'www'.
  Sessions were off. OpenSession finds or creates the browser's session under
  one lock and sends its cookie once, HttpOnly, Secure under TLS; the name is
  24 random bytes, and a name the server does not know is never adopted.
  TRALWebSession locks its objects, DeleteObject honours AFree = False, and
  idle sessions go after TRALWebModule.SessionTimeout, 30 minutes - not
  TRALServer.SessionTimeout, which stays mORMot2's keep-alive.
  A module route with no handler is answered by
  TRALModuleRoutes.AnswerUnhandled; the WebModule used to write its handler
  into the shared route on each request's thread. OnBeforeAnswer fires for a
  file too.

- **Fix security holes in authentication: what brute-force protection counts and the token route** (2026-10-03 – tempraturbo)
  Brute-force protection counted every 401 - no credentials, an expired token -
  but never the token route's, where OnGetToken checks the password, so that one
  could be tried without limit; and any route that answered cleared the count.
  The authentication now says, per request, whether a secret was checked and
  refused (TRALAuthServer.AttemptOf), and TRALServer.CountAttempt blocks or
  clears on that alone. A failed Bearer, a 403 from the application and a flood
  refusal no longer count; a path walking out of the tree still does.
  On the token route, credentials used to lose to a Bearer - the raltoken
  cookie, with UseCookie - so the next user of a shared browser got the
  previous one's token renewed. A request that posts a body is a login now,
  Bearer or not; a Bearer alone renews, and a refused renewal is a 401 that
  also expires the cookie. Whether a body came is the length the client
  declared, so Sagui reports the Content-Length of a form libmicrohttpd parsed
  itself, and the FPC CGI fills ContentSize as the Delphi one does.

- **Fix a security hole in the MsQuic server: an unknown method ran as GET** (2026-10-03 – tempraturbo)
  The method travels in the frame as a byte, and one past the last real method
  became amGET - the GET handler ran, judged by AllowedMethods and
  SkipAuthMethods as a GET nobody sent. It is amUNKNOWN now, answered 501 like
  on every other engine; amALL, which is no method, takes the same path.

- **Fix security holes in redirects off TLS, shared TLS connections and the DAO's ApplyUpdates** (2026-10-03 – tempraturbo)
  Every engine followed redirects on its own, after the checks that refuse a
  plain http URL, and resent the request - token included - in the clear.
  Where TLS is required (SSL.Required, or a pin for the host) the 3xx itself is
  the answer now, on Indy, fpHTTP, netHTTP, mORMot2 and OkHttp, each through
  its own hook.
  mORMot2 opened the TLS connection of a redirect without judging its
  certificate, left HostNamesCsv naming the first host, and left the kept
  socket on the second server. fpHTTP never checked where its kept socket
  pointed, so a request meant for one server could reach another.
  netHTTP no longer shares a transport with a client that judges certificates:
  THTTPClient keeps the verdict on the object, so one request could read
  another's.
  A POST is not written twice: OkHttp marks the body one-shot, and fpHTTP's
  own reconnect after a failed read resends idempotent methods only.
  The DAO's ApplyUpdates runs statements FireDAC builds on the server, which
  OnValidateSQL never saw. OnValidateApplyUpdates decides those, and with
  OnValidateSQL assigned and it not, ApplyUpdates is refused.

- **Fix security holes in forged tokens and storages, pre-auth parsing and unknown methods** (2026-10-03 – tempraturbo)
  Input read off the wire before any authentication met blind casts: a JWT
  header or payload that was not a JSON object, a storage stream with the wrong
  JSON shape or with counts the stream could not hold, a schema answer of the
  wrong type. Each is checked now, and the BIN reader refuses a count larger
  than what is left to read. A reused TRALJWT compared a malformed token's
  signature with the previous token's.
  Cookie, Content-Encoding and Accept-Encoding parsing cut the header from the
  front once per entry, quadratic on input the client controls.
  A method the server does not implement ran the route's GET handler; it is
  answered 501 now.

- **Fix security holes in TLS host checks, the binary reader and query parsing** (2026-10-02 – tempraturbo)
  Certificates:
  - okhttp: the trust judge went along on every call, and with it installed
  no host name was checked, so with no pin and no event a valid
  certificate for ANY host was accepted. It is installed only when the
  application decides (a pin for that host, OnValidateServerCert or
  svNever), and the Trusted it hands over covers the name too.
  - mORMot2 under OpenSSL - always the case on POSIX - checked no host name
  at all: HostNamesCsv, the only field its OpenSSL layer reads for that,
  was never filled. It carries the URL's host now. Trusted is the verdict
  of the whole chain: keeping only the last callback, which is always the
  leaf with ok set, made any certificate trusted, a self-signed one too.
  - Indy: the leaf's Trusted is AOk and (AError = 0). OpenSSL reaches the
  leaf with ok set and an error from higher up retained, so a chain
  ending in the attacker's own CA counted as trusted.
  - src/engine/SSL.md says where Trusted stops at chain and dates: Indy and
  fpHTTP check no host name, so pin those hosts instead.
  Input that comes off the network:
  - TRALParams.AppendParamsText spun at 100% CPU forever on an empty segment
  of a query string or form body ("?&a=1", SEC-01 of the 10/09/2026
  audit), and shifted the rest of the text once per segment. One scan now.
  - RALNormalizeNumber shifted the string once per thousands separator: one
  form field of a million separators cost minutes of a core. One pass.
  - TRALBinaryWriter never looked at how many bytes a fixed-size read
  returned, so at the end of the stream the value was whatever the stack
  held. ReadExact raises emStreamSizeBeyondEnd, and so does ReadSize when
  the stream ends inside the size.
  - A byte cast to an enum is range-checked before it indexes a table: the
  storage format in StorageLinkClassOf and TRALDBSQLCache.CreateStorage,
  the field type in the RALDBTypes name lookups. The type mappings start
  from a default instead of an unassigned result; Firebird and PostgreSQL
  types they do not list (INT128, DECFLOAT, uuid, json) travel as text,
  and Firebird BOOLEAN, TIME/TIMESTAMP WITH TIME ZONE and PostgreSQL
  float4 and time are mapped.
  - TRALDBSQLCache keeps the statement being read in its list from the
  start, so a body that breaks off no longer leaks it.
  TRALSecurity prunes its lists under one lock per list instead of one per
  entry, and at most once a second from the request path
  (ClearExpiredIPsOnRequest): the old walk raced and could raise
  EStringListError out of ValidateRequest. GetBlockClientTry reads the try
  count under the lock, since another request may free the entry.

- **Fix security holes and errors in the MsQuic engine, plus what they exposed elsewhere** (2026-09-20 – tempraturbo)
  MsQuic client: every transport failure carried ErrorCode 0, so a server that
  was down came back as a success - BeforeSendUrl only raises on a non-zero
  code, and SetTransportError itself now refuses a zero. SSL.Pins and
  OnValidateServerCert were ignored in silence: the certificate is judged
  through INDICATE + DEFER + PORTABLE, its SHA-256 computed from the DER, and a
  refusal is rteCertificate. Cookies never left the client and repeated
  Set-Cookie collapsed; the Host header was missing; the idle timeout was the
  ConnectTimeout; a BaseURL without a port went to 4710 instead of 8000; the
  ALPN and the library path were unreachable (class vars DefaultAlpn and
  DefaultLibPath).
  MsQuic server: every peer arrived as 127.0.0.1, so brute-force and flood
  protection counted all clients as one; the listener now keeps the peer's IP
  per connection. Active := False hung until the idle timeout with a client
  still connected (RegistrationShutdown before RegistrationClose). A failure
  inside SetActive left the base believing it was active. PoolCount lets the
  dispatch run on more than one thread, which a route that waits on a database
  needs. PrivateKeyPassword loads a protected key, MaxRequestSize is enforced
  before the bytes are kept, and a refused StreamSend aborts the stream.
  Binding: status codes per platform (HRESULT on Windows, errno on Linux),
  QUIC_FAILED accordingly, and a refusal to load on Apple, where the errno
  numbering differs.
  Elsewhere: a bind that fails in the Indy, Sagui and mORMot2 servers also
  left Active True; a Set-Cookie is a cookie param of the response on every
  engine (TRALParams.AddSetCookie), not only on netHTTP, fpHTTP and OkHttp;
  a pooled engine on the threaded path starts from the client's failover
  index; CopyProperties carries PoolConnection, ShareConnection, HTTPVersion
  and KeepAliveInterval; a thread's Request is swept by its own 30-minute
  timeout and starts as a copy of the creator's; the three memtables report a
  200 they cannot load through OnError instead of raising out of the callback.
  Verified with a 28-case functional program on Delphi x64 and FPC x64 (gzip,
  AES-256, both, multipart, cookies, peer IP, IPv6, pin, event, 413, 3 MB,
  PoolCount, stop time) and the matrix: Indy x Indy 4183/4183, mORMot2 x
  netHTTP 4151/4151.

- **Fix a security hole: the FireDAC DAO served every file next to the executable** (2026-09-17 – tempraturbo)
  TRALFDConnection.SetRALServer attached a TRALWebModule only to register its one
  route. That module also carries a default route that skips authentication and
  serves files, and with an empty DocumentRoot it falls back to the directory of
  the running executable - which was always the case here, since the DAO builds
  the module itself and nothing ever configures it.
  Measured against a bench server whose OnValidate refused every token: a normal
  route answered 401 while GET /config.ini, /SSL/cert.pfx and the .exe itself all
  answered 200 with their contents. Walking out of that directory was already
  blocked, so the reach was that tree and below - where a server usually keeps its
  certificate.
  It now attaches a plain TRALModuleRoutes, which holds only the route it is
  given. TRALWebModule used directly is untouched: set its DocumentRoot.

- **Fix races, unbounded growth and per-request locking in the security lists** (2026-09-10 – tempraturbo)
  TRALSecurity is consulted on every request of every engine, and the lists it
  keeps were locked three times per request to answer nothing: CheckBlockClientIP
  asked Exists on the black and white lists whatever the options said, and
  UnblockClient walked the blocked list on every successful request. All three sit
  behind IsEmpty now, and IsEmpty reads the count without the lock - the answer was
  already stale the instant it returned either way. That cost nothing while Nagle
  held each connection to ten requests a second; at a few thousand a second with
  hundreds of threads it is a convoy.
  BlockClient and CheckFlood checked and then inserted through two separate
  acquisitions. Two threads both found nothing, both built an object, and the
  sorted list's dupIgnore swallowed the second insert without a word: the loser
  leaked and the try counter went back to one, so the attempt that should have
  crossed MaxTry did not. Both hold the lock across the whole sequence now, and so
  does TRALWebModule.CreateSession, where the same gap between drawing the session
  GUID and inserting it handed two clients one session.
  TRALStringListSafe.AddObject reports whether it inserted, which is what makes
  that trap visible at all.
  The blocked list grew forever: BlockClient ran from the 401 and 403 labels
  whatever the options said, nothing read those entries back with
  rsoBruteForceProtection off, and ClearExpiredIPs refused to prune them. Blocking
  follows the option now, pruning follows ExpirationTime, and ClearExpiredIPs runs
  at the top of ValidateRequest instead of the last line, which the 413 and 415
  branches skip by exiting.
  A verb outside AllowedMethods answers 405 and counts nothing. It used to land on
  the 403 label, which counts a failed try and fires OnClientBlock, so three
  preflights locked an address out for the whole ExpirationTime.
  Unchanged on purpose and marked in the code: CheckFlood still counts the first
  request of every address as a flood, because TRALClientList.Create stamps
  LastAccess with Now.

- **Add SSL.Pin, SSL.Required and OnValidateServerCert to the client** (2026-09-08 – tempraturbo)
  A client can now say which server certificate it accepts, with nothing
  installed on the machine: SSL.Pin holds the SHA-256 of the expected
  certificate, OnValidateServerCert takes the decision in code, SSL.Required
  refuses plain http. They live on TRALClient and not on an engine, which is what
  keeps them identical whatever EngineType is set to - each engine only
  translates its own callback into TRALCertInfo, the same record on every
  compiler and platform, and asks TRALClientHTTP.AcceptServerCert, where the
  single rule lives: the event decides, else the pin, else the engine's own
  verdict. Same shape as SetTransportError for the retry rule.
  Defaults are untouched, and that is checked and not assumed: plain http and
  https against a public CA answer 200 on every engine with neither property set.
  In particular Indy and fpHTTP still do not verify certificates at all unless
  one of the two asks for it - enabling that for everyone would break plain HTTPS
  on Windows, where the OpenSSL they load has no certificate store.
  Where an engine cannot produce a fingerprint it refuses the request and names
  itself, instead of comparing something weaker - a security option that quietly
  degrades is worse than one that refuses. That is netHTTP on every platform (the
  RTL's TCertificate carries no fingerprint) and mORMot2 when it falls back to
  SChannel, which never calls the TLS callbacks.
  Four engine details that are easy to get backwards, and are documented in
  CLAUDE.md:
  - netHTTP: on Windows the RTL calls OnValidateServerCertificate from
  SENDING_REQUEST exactly when its own validation PASSED, handing Accepted =
  True so the application may veto a good certificate. The handler is therefore
  hooked up per request and only when asked, and TRALCertInfo.Trusted comes
  from that incoming verdict.
  - mORMot2: IgnoreCertificateErrors maps to SSL_VERIFY_NONE and makes it skip
  the callback entirely; and the TLS context is reset with InitNetTlsContext on
  every connection, because TCrtSocket.Open copies it back into the caller's
  record once connected.
  - mORMot2: the callback fires per chain link with no depth, so the verdict is
  taken after the handshake and before the first byte goes out.
  - fpHTTP: VerifyPeerCert aborts the handshake before its own callback runs, and
  PeerFingerprint returns raw bytes, not hex.
  Exercised against a TLS server with a self-signed certificate and against a
  public HTTPS server: Indy, mORMot2 and netHTTP on Delphi (Win32/Win64), fpHTTP
  and mORMot2 on FPC 3.2.2.

- **Fix brute-force blocking at the first wrong password, and the flood list growing forever** (2026-09-06 – tempraturbo)
  The blocked list is where TRALSecurity counts failed tries, and
  CheckBlockClientIP only tested membership: with rsoBruteForceProtection
  one 401 locked the client out until ExpirationTime, whatever MaxTry
  said. It now blocks from MaxTry failed tries on (below 1 means 1); a
  successful login keeps clearing the counter, and every failure renews
  LastAccess so the expiration counts from the last attempt.
  ClearExpiredIPs, called on every request, also trims the flood list:
  with rsoFloodProtection it gained one entry per distinct source
  address and never lost any. Entries idle for a minute, or ten times
  FloodTimeInterval, go. BlockedCount and FloodCount expose both sizes.

- **add SECURITY.md** (2026-04-20 – Mobius One)
  Updated supported versions and reporting instructions.

- **- Alteração de variável de versionamento pra ser uma string ao invés de concatenação de int  - Remoção de warnings sobre variáveis não utilizadas em diversos métodos no pacote base  + Ajuste de pacote PascalRAL incluindo classes faltantes que estavam sendo importadas implicitamente  * Modificação de atribuição de SetAllowedMethods e SetSkipAuthMethods nas rotas  + Adição de funções isMethodAllowed e isMethodSkipped para facilitar a lógica interna  - Modificação de Options na Types para ser um enumerado próprio da nova classe Security do Server  - Correção de compilação no Delphi da RALDBTypes  + Adição de várias funções na lista ThreadSafe para facilitar o uso  - Utilização de CharInSet na RALTools para resolver warning do Delphi  * Modificação severa no RALServer para incluir 3 options que não eram usados antes: FloodProtection, BruteForceProtection e PathTransversal  * Criação de classe Security como propriedade interna do RALServer para conter todas as definições de segurança  - Removida propriedade BruteForce do server e adicionada à Security  + Novas propriedades para adequar ao uso das Options  * Atualização de Versão para 0.9.4** (2024-03-26 – Mobius One)


### Breaking Changes
- **Breaking change: the Delphi packages move to one folder per Delphi version, pkg/Delphi/D<version>, and each .bpl carries its IDE's suffix (PascalRAL370.bpl in Delphi 13, PascalRAL290.bpl in 12); open the group file of your Delphi's folder** (2026-12-01 – mobius1qwe)
  - pkg/Delphi/D130 is the master, edited by hand or by the Delphi 13 IDE. DXE, DXE2 ... DXE8,
  D100 ... D104, D110 and D120 are generated from it by the Pascal tool .agents/tools/pkgversions,
  whose -check fails when a copy differs from what the master and the version table make.
  - Each .dpk has {$LIBSUFFIX '<n>'} with the Embarcadero suffix written out (160 in XE2 ... 370 in
  13). The package names and the .dcp files keep their plain names, so every requires clause
  and runtime package list of an application stays as it is.
  - Each .dproj has its Delphi's ProjectVersion (20.4 in the master, which the DPM reads as
  Delphi 13) and platforms, and puts the .dcu in compiled\D<version>, so two IDEs on one
  machine never share them.
  - A folder leaves out the packages its Delphi lacks: FireDAC before XE6, LiveBindings before
  XE3, NetHttp before XE8, XSocket before 11, Kwik and OkHttp without Android.
  - IndyRAL requires IndySystem, IndyCore and IndyProtocols: built from the .dproj without its
  DCC_UsePackage (as the DPM builds it), Indy was linked into the .bpl.
  - The deploy entries that pointed at one machine's BPL folder are gone from the .dproj files.

- **Breaking change: SignalR Send and SendOthers only queue, so a client that reads nothing holds up no broadcast and is closed with 1008** (2026-11-29 – tempraturbo)
  TRALSignalRModule.Send and SendOthers wrote to one connection at a time
  with TRALWebSocketConnection.Send, which waits up to the route's
  SendTimeout for room once MaxQueued bytes wait: a client that stopped
  reading held every broadcast, and the clients after it, for that long.
  They now queue through TRALWebSocketHub.SendToList, as the hub's
  Broadcast does: the record with its separator and its WebSocket frame are
  built once and shared, nothing waits, and a client past MaxQueued is
  closed with 1008 (it may reconnect). The keep-alive pings and the close
  record of a stopping server go the same way.
  Replies to the calling connection (completions, stream items) keep
  waiting for room: that is the back-pressure of one connection on its own
  call. TRALWebSocketHub.SendToList is public.

- **Breaking change: WebSocket sends only queue, and writer threads drain each connection's outbox, so a client that reads nothing holds up no broadcast** (2026-11-29 – tempraturbo)
  The hub sent a broadcast to each connection in turn on the caller's thread,
  and a client that read nothing held the call - and every client after it,
  and the keep-alive clock - until SendTimeout. Each connection now has an
  outbox bounded by MaxQueued, written by a pool of writer threads of the
  process (RALWSMaxWriters, 64), one writer per connection at a time; no
  connection or hub lock is held while a frame goes out. Broadcast,
  SendToGroup, SendToUser, SendTo and the hub module's Emit only queue the
  frames (coded once per kind, shared by every connection) and never wait: a
  connection past MaxQueued is closed with 1008, on every engine. Send,
  SendBinary and SendFrames still wait for room, up to SendTimeout, before that.
  Pings, pongs and close frames are queued too, so the clock never writes.
  What changes for applications: the counts and the True of a send mean the
  message was queued, not written; MaxQueued now applies to the engines whose
  writes block (Indy, fpHTTP, mORMot2 smThreads) as it did to smAsync; and a
  hub send to a client past its bound closes it at once instead of waiting
  SendTimeout. Route events still run on the engine's thread. A broadcast of
  128 x 64 KB with a client that reads nothing ahead of four that read: each
  call took up to 3015 ms and the fast clients waited 3015 ms (SendTimeout
  3000) before; now 16 ms and 32 ms (Indy; fpHTTP 3031 ms against 16 ms).

- **Breaking change: a running server's routes only grow: changing or taking out a route in use raises ecRouteInUse** (2026-11-29 – tempraturbo)
  Requests read the routes of a collection with no lock while the server could change
  them: an addition that moved the collection's list, a route freed under a request
  that had matched it, or a path changed while a request was splitting it read freed
  memory. Lookups now read TRALRoutes.Live, a published snapshot of the routes and their
  tree that is never changed once published and is kept until the collection goes.
  While a server runs its routes, and those of each module started on it, are in use
  (TRALRoutes.InUse): a route added reaches the requests whole, as a new snapshot, when
  its constructor ends or at Routes.EndUpdate; changing a route there (path, methods,
  handlers, params, rules, description, its place in the list), freeing it, adding or
  changing a group, or changing a module's Domain raises ERALException ecRouteInUse
  (1078) and leaves everything as it was. A module linked to a running server is started
  before requests can reach it.
  Upgrading: change or take out routes with the server stopped (or restart it). A route
  created with CreateRoute on a running server is live when CreateRoute returns: to chain
  Allow, SkipAuth or InGroup, call it between Routes.BeginUpdate and Routes.EndUpdate.
  Code that walks the routes at request time walks Live, not Items; a route class with
  properties of its own calls CheckChange in their setters.

- **Breaking change: the log plugin holds at most MaxQueuedSize (8 MB) of lines waiting for its thread** (2026-11-28 – tempraturbo)
  With the console paused or the disk stalled, the lines of every request piled up in
  memory without end. Past 8 MB of lines waiting, a line is now counted in DroppedLines
  and not kept; set MaxQueuedSize to 0 for the old unbounded queue.

- **Breaking change: TRALStringListSafe is a hash map in touch order, and Lock no longer hands out a TStringList** (2026-11-28 – tempraturbo)
  The address lists of the protection plugins and the web sessions looked keys up in
  a sorted TStringList:
  every insert shifted half the list and, on Delphi, every lookup converted the key
  to UTF-16, all under the list's lock; a full address table also scanned a whole
  stripe for the oldest entry on each new client. TRALStringListSafe is now a map
  by RALKeyedHash (keys compared as RALSameName), whose entries keep the order they
  were added or touched: finding, adding, removing and evicting the oldest cost the
  same with 200 thousand keys as with ten.
  Upgrading: Lock takes the lock and returns nothing. Code that used the list Lock
  returned calls the entry methods between Lock and Unlock (Find, Insert, Touch,
  Delete, First, Next, Keys, Objects); Get, GetName, GetObject, Remove by index and
  Values are gone, and walking the entries gives the order above, not sorted.
  TRALAddressTable.MakeRoom takes the TRALStringListSafe.

- **Breaking change: the balancer sends an answer its server framed by the end of the connection to an HTTP/1.1 client chunked** (2026-11-28 – tempraturbo)
  Such an answer has no end a client can check, so one cut on the way between the balancer and its server reached the client as a complete answer. An HTTP/1.1 client now gets it with Transfer-Encoding: chunked (the server's Content-Length beside another transfer coding is left out), and a cut reaches it as a missing last chunk; the connection still closes after it. An HTTP/1.0 client reads it until the close, as before.

- **Breaking change: the fpHTTP server answers 431 past MaxHeaderSize (64 KB) or MaxHeaderCount (1000 header lines), on fcl-web 3.2 too** (2026-11-28 – tempraturbo)
  fcl-web 3.2 read a header line until it ended, however long, and any number of them: only the read timeout stopped a line that never ended. The engine now reads the head itself on 3.2 and refuses an oversized head or too many lines with 431, as fcl-web 3.3 does with the same two limits (MaxLineLength, MaxHeaderCount), and lingers so the client reads the answer. Both are published on TRALfpHttpServer and read when it starts; 0 turns a limit off.

- **Breaking change: turning a protobuf Any into JSON stops at RALProtoMaxNestedAnyBytes (64 MB) of nested values held at once** (2026-11-28 – tempraturbo)
  Each Any nested in another keeps its own copy of the bytes inside it, and
  while an Any becomes JSON every level is alive at once: 100 levels of a 4 MB
  message held about 400 MB. The process-wide RALProtoMaxNestedAnyBytes bounds
  the bytes of the nested values one thread holds while it converts an Any;
  past it the conversion raises. Upgrade: an application that converts larger
  nested values raises the limit, or sets it to 0 for no limit.

- **Breaking change: a controller parameter without an attribute no longer reads a header or a cookie of its name, and [FromQuery] no longer reads a form field; [FromCookie] reads a cookie** (2026-11-28 – tempraturbo)
  Since 77649531 a parameter with no source attribute takes the route param or
  the query, then a form field, and never a header or a cookie of the same name
  (which let them stand in for the path); [FromQuery] takes only the query. An
  action such as Get(Token: string) that read a Token header or cookie now gets
  an empty value, and until now no attribute could bring a cookie to a
  parameter. FromCookieAttribute reads a cookie the request carried
  (TRALControllerSource csCookie), and TRALRestProxy sends a [FromCookie]
  argument as a cookie. Upgrade: mark a parameter read from a header with
  [FromHeader], from a cookie with [FromCookie], and drop [FromQuery] from one
  that comes from a form field. The doc comments of the attributes say so.

- **Breaking change: a browser page an MCP server serves under a public name needs its origin in AllowedOrigins or ResourceURL, since the Host of the request no longer lets it in** (2026-11-28 – tempraturbo)
  With AllowedOrigins empty, TRALMCPModule used to let in a page whose Origin
  matched the Host of its own request. Under DNS rebinding the attacker's name is
  both, so that rule was dropped (afd4e149): only pages of this machine and the
  origin of ResourceURL pass. A client page served by the same server on a public
  host (https://app.example.com calling /mcp) now gets 403. Upgrade: list that
  origin in AllowedOrigins, or set ResourceURL to a URL of it. The doc comments
  of AllowedOrigins and ResourceURL and the ral-mcp skill say so, and the skill
  also notes that a task needs the Roles of its tool on every path.

- **Breaking change: an MCP caller runs at most MaxTasksPerCaller tasks at once (32 by default), so that one user cannot take every place of MaxTasks** (2026-11-28 – tempraturbo)
  MaxTasks (256) bounds the tasks of the whole server, each a thread that may
  wait up to TaskInputTimeout for input: one authenticated user could hold all
  of them and deny tasks to everyone else. TRALMCPServer.MaxTasksPerCaller
  bounds the tasks one identified caller (CallerOf: the request's identity) runs
  at once; past it its tools/call that would start one answers -32603 Too many
  tasks with HTTP 429. Anonymous callers cannot be told apart and still meet
  MaxTasks only. Upgrade: a client that runs more than 32 tasks at once under
  one identity raises MaxTasksPerCaller, or sets it to 0 for no limit.

- **Breaking change: TRALChatStore compares keys exactly, case included, as the platforms' ids differ by case: two events or conversations whose ids differ only in case no longer share an entry, and a key looked up in another case than it was stored with is not found** (2026-11-28 – tempraturbo)

- **Breaking change: the outbox of a chat channel holds at most 100000 messages waiting by default (TRALChatBot.MaxQueued, TRALChatOutbox.MaxPending; 0 = no limit), and past it Send, Reply and SendWait raise ERALChatError, so a platform that stops answering cannot fill the memory** (2026-11-28 – tempraturbo)

- **Breaking change: the gateway channel's address list judges the caller the server sees, and its IPHeader property is gone** (2026-11-28 – tempraturbo)
  With IPHeader set, gvIPList took the first address of a header such as
  X-Forwarded-For, which the caller writes itself: behind nginx's default
  proxy_add_x_forwarded_for any client passed the list by sending an allowed address
  first. The list now judges TRALRequest.ClientInfo.IP only: the connection's
  address, or behind a proxy the client's address that a TRALForwardedPlugin linked
  to the server takes from a peer of its TrustedProxies. A form that still streams
  IPHeader fails to load: link a TRALForwardedPlugin to the server instead.

- **Breaking change: the Teams channel sends the bot's token only to the connector hosts of the new ServiceHosts property** (2026-11-28 – tempraturbo)
  The token went with any attachment whose address merely contained
  ".trafficmanager.net" (in the path or the query too), and MediaHosts took every
  *.trafficmanager.net name, which any Azure subscriber can create. ServiceHosts
  (default smba.trafficmanager.net, .botframework.com, .teams.microsoft.com and
  .teams.microsoft.us) names the connectors, matched by whole host or on a label
  boundary: a reply to a serviceUrl elsewhere fails without being sent, and an
  attachment elsewhere is fetched without the token. MediaHosts no longer holds
  .trafficmanager.net and is matched the same way. An application talking to the
  Bot Framework Emulator or a test connector must put its host in ServiceHosts.

- **Breaking change: the WhatsApp Web binary decoder refuses frames nesting past 256 levels or inflating past 64 MB** (2026-11-28 – tempraturbo)
  The node reader was recursive with no bound (three bytes per level in a frame of
  up to 16 MB) and a compressed frame was inflated whole. RALWhatsAppMaxNodeDepth
  (256) and RALWhatsAppMaxInflatedSize (64 MB, checked while inflating) now bound
  them; 0 turns either off (RALMaxDecompressedSize still holds). Real frames nest a
  few levels and stay far below the size.

- **Breaking change: MCP tasks are limited by default** (2026-11-28 – tempraturbo)
  Each task runs on a thread of its own, and a task that waited for input waited
  forever, so a client could start any number of threads and park them.
  TRALMCPServer has three limits now, born on:
  - MaxTasks (256): tasks running at once, the ones waiting for input counted;
  past it, a tools/call that would start one answers -32603 Too many tasks
  with HTTP 503.
  - TaskInputTimeout (600000 ms, 10 minutes): how long a task waits for the
  tasks/update that answers its input requests; then it fails with Input timed
  out.
  - MaxKeptTasks (10000): finished tasks kept for tasks/get, each until TaskTTL
  after it finished; past it the oldest finished task goes first.
  0 turns each one off.

- **Breaking change: the string fields of proto3 and editions messages are refused when they are not well-formed UTF-8, as the protobuf specification asks (bytes is the type for binary); ralprotoc writes ReadVerifiedString for them, google.protobuf types check theirs too, proto2 and fields with features.utf8_validation = NONE take the bytes as they are. Run ralprotoc again so older units check their strings** (2026-11-28 – tempraturbo)

- **Breaking change: gRPC messages compressed with gzip are bounded by MaxMessageSize (4 MB by default) once inflated, in TRALGrpcModule and TRALGrpcClient, and refused with RESOURCE_EXHAUSTED as soon as they pass it; before, only the compressed frame was measured and a few KB could inflate up to RALMaxDecompressedSize. RALGrpcGunzip takes the limit (4 MB by default, 0 for only the process-wide one), and the client reports a message past MaxMessageSize as RESOURCE_EXHAUSTED instead of UNAVAILABLE** (2026-11-28 – tempraturbo)

- **Breaking change: RALJSONRPCRegisterObject exposes only the methods the object's own class declares, so the public methods of framework ancestors (TStringList, TThread, TCustomForm, TControl...) and overrides of them such as AfterConstruction are no longer callable over the network; pass the new AUpTo parameter to expose the methods of your own ancestor classes too** (2026-11-28 – tempraturbo)

- **Breaking change: TRALJSONRPCModule.MaxBatch and TRALJSONRPCDispatcher.MaxBatch are 1000 by default (they were 0, no limit), so one HTTP request can no longer run an unbounded number of calls past the per-request plugins; set MaxBatch to 0 for the old behaviour** (2026-11-28 – tempraturbo)

- **Breaking change: a TRALStatefulModule session starts only when the resource calls StartSession, and MaxSessions never pushes a live one out** (2026-11-28 – tempraturbo)
  Every request without a known cookie got an instance kept as a session, and at
  MaxSessions the session idle the longest was freed: ten thousand anonymous GETs
  replaced every user's state. A request without a session now runs on an instance
  of its own, freed when it ends; a handler that keeps state calls StartSession,
  which keeps the instance, gives it a SessionId and sends the cookie. At
  MaxSessions StartSession answers False and nobody loses a session. Expired
  sessions are freed after the module's lock is left, as constructors are.

- **Breaking change: TRALWebModule keeps at most MaxSessions memory sessions (100000 by default)** (2026-11-28 – tempraturbo)
  Every browser without a cookie whose request reached OpenSession got a session
  kept for SessionTimeout, with no count: a script without cookies filled the
  memory. Past MaxSessions, OpenSession raises ecWebSessionLimit (6438), which a
  route of the module answers 503 with Retry-After; no session alive is given up
  to make room, so the users who have one keep it. 0 turns the limit off.

- **Breaking change: the routes of TRALSwaggerModule go through the server's authentication by default (RequireAuth True), so the route map and the table schemas of DBWare routes reach only a client that logs in; set RequireAuth to False for the public document of 1.x** (2026-11-28 – tempraturbo)
  The document lists every route of every module, those that ask for a login
  included, and the columns ResourceSchema reads from the database catalog
  for the routes of a TRALDBCrudModule. A server with no authentication plugin
  asks nobody, so its document stays open. Forms saved with RequireAuth True
  are unchanged; forms that left it at False (the old default, not stored)
  now load True.

- **Breaking change: the Headers of a SOAP operation name a header block by its namespace and local name, case sensitive, so a mustUnderstand block of another namespace with the same local name faults instead of passing unread** (2026-11-28 – tempraturbo)
  A line of Headers matched any block with that local name, in any namespace
  and in any case (TStrings.IndexOf), while SOAP 1.1 and 1.2 ask a fault for
  a mandatory block nobody processes. A line is now "{namespace}name" (Clark
  notation), or a bare name for a block in the operation's namespace
  (EffectiveNamespace). An application whose operation lists a bare name for
  a block of another namespace writes it as {urn:that-namespace}Name.

- **Breaking change: TRALMailVerifier judges by DMARC a From of at most MaxAuthorDomains author domains, 4 by default, and a From with more is a permerror with a reject disposition decided without a DNS query** (2026-11-28 – tempraturbo)
  Each author domain costs up to two TXT queries (its _dmarc record and its
  organizational domain's), and a single From field of 1 MB holds some 80 000
  domains: a message could make one Verify ask the DNS for every one of them,
  4 s each against a name server that stays silent, on the SMTP server's poll
  thread when Verify runs in OnMessage. RFC 7489 6.6.1 leaves a message of
  several authors to the receiver; past MaxAuthorDomains (1 refuses every From
  of two domains, below 1 counts as 1) the verifier refuses it at once, and the
  domains are collected only up to that number, so their count no longer costs
  a quadratic search either. The judging also stops at the first fail with a
  reject disposition, since no other domain can make the verdict worse.

- **Breaking change: a token login to the SMTP, IMAP and POP3 servers is the user its TokenUserClaim names, the e-mail address by default, and the servers' Users names are case-sensitive** (2026-11-28 – tempraturbo)
  TokenUserClaim (new on TRALSMTPServer and on TRALIMAPServer/TRALPOP3Server
  through TRALMailServer) is the claim of the token's proved identity that
  holds the user of XOAUTH2, OAUTHBEARER and, with PasswordIsToken, PLAIN,
  LOGIN and USER/PASS. The user the client names must be its value byte for
  byte, and the session and mailbox are that user's; a token without the
  claim, or whose email_verified is false, is its subject. The default is
  'email' (RALMailTokenUserClaim): RFC 7628 clients such as Thunderbird and
  Outlook send the account's e-mail address as user= or a=, and identity
  providers (Google, Microsoft, Keycloak, Okta) put that address in the email
  claim while their sub is an opaque id, so such clients were refused with a
  valid token. A login is never any user with any valid token.
  Upgrading from earlier 2.0 builds:
  - Tokens that carry an email whose mailboxes are named after the sub: set
  TokenUserClaim := 'sub' (or empty, which always takes the sub).
  - Users entries match the user name byte for byte, as the mailboxes do:
  alice=secret no longer accepts Alice. Write each user as its mailbox is
  named.
  The notes are in the doc comments of TokenUserClaim and Users and in the
  mail README.

- **Breaking change: an MQTT broker of 2.0 judges clients by the user their authentication proved, so applications that relied on the declared user name, MQTT-SN 1.2, QoS -1 or an open REST bridge must be set up for it** (2026-11-28 – tempraturbo)
  What an application of 1.x must change (the module guide's "Upgrading a broker from
  1.x" and the doc comments of AllowAnonymous, Users, AttachSession and
  QoSMinusOneUser):
  - an unauthenticated client is the user '': rules by the declared name, %u and the
  ownership of client identifiers need an authenticator, Users or an OnConnect that
  accepts the client (its declared name then is its user);
  - MQTT-SN 1.2 clients carry no credentials and are refused unless AllowAnonymous is
  on; QoS -1 needs a QoSMinusOneUser the Permissions allow, or AllowAnonymous;
  - the REST bridge without an HTTP authenticator is an anonymous client (403 unless the
  broker takes those);
  - Users names are case-sensitive;
  - AttachSession takes the user the extension proved, and its overload gives the reason
  of a refusal.

- **Breaking change: the SMTP, IMAP and POP3 clients send no password or token over a connection without TLS unless AllowPlainAuthWithoutTLS is on** (2026-11-28 – tempraturbo)
  With the default msStartTLSIfOffered, anyone on the path who took STARTTLS (STLS)
  out of the server's answer got AUTH PLAIN, LOGIN, USER/PASS or the OAuth2 token in
  clear. Now such a login raises ERALException 6453 (ecMailAuthNeedsTLS) before
  anything is sent, unless the connection runs over TLS or the application turns
  AllowPlainAuthWithoutTLS on (RFC 8314). SCRAM, which sends no secret, still logs
  in without TLS, and a client with no credentials still sends in clear.

- **Breaking change: the SMTP, IMAP and POP3 clients take a line of at most MaxLineLength bytes, 16 MB by default, and read each line from where the last one ended** (2026-11-28 – tempraturbo)
  Every line read moved the rest of the buffer to its start, so after one long line
  each short line cost the whole buffer (a POP3 RETR of 150 thousand lines after a
  2 MB line never ended), and a server sending bytes without a line end made the
  client allocate without bound. The three clients now share TRALMailLink, whose
  buffer keeps an offset, moves bytes only when that frees as much as it moves and
  shrinks back after a long line. A longer line, or an IMAP answer whose line and
  literals kept in memory pass the limit, closes the connection and raises
  ERALException 6452 (ecMailLineTooLong); 0 turns the limit off.

- **Breaking change: an IMAP SEARCH nests at most 256 levels and holds at most 1000 keys, and answers BAD past them, so NOT, OR and parentheses no longer overflow the poll thread's stack** (2026-11-28 – tempraturbo)
  The search keys were parsed, matched and freed by recursion with no bound: a
  line of 250 thousand NOT took down the process. A parenthesized list is also
  read in place now, instead of copying the rest of the line at every level.

- **Breaking change: the SMTP server closes a connection after MaxAuthFailures refused AUTH exchanges, 10 by default** (2026-11-28 – tempraturbo)
  A client could guess passwords on one connection at the speed of the network:
  a refused AUTH only answered 535. TRALSMTPServer.MaxAuthFailures (0 = no limit)
  answers 421 and closes at the limit; IMAP and POP3 closed after 10 failed logins
  already, and the same property, MaxAuthFailures of TRALIMAPServer and
  TRALPOP3Server, now sets their count.

- **Breaking change: the mail servers close a connection whose replies do not move for SendTimeout, 5 minutes by default, and an IMAP IDLE ends after CommandTimeout of silence** (2026-11-28 – tempraturbo)
  A client that sent commands and never read the replies made the SMTP
  server's memory grow without bound, and an IMAP connection with replies
  waiting or in IDLE, or an SMTP one after its timeout reply, never went away.
  The SMTP server now stops reading past 1 MB of replies waiting, as IMAP and
  POP3 did; TRALSMTPServer, TRALIMAPServer and TRALPOP3Server get SendTimeout
  (0 = no limit); bytes sent count as activity for CommandTimeout, so a slow
  download goes on; replies go out one TLS record at a time so that progress
  shows. IDLE follows CommandTimeout (30 minutes by default: RFC 2177 lets the
  server end it then, and clients renew it every 29 minutes).

- **Breaking change: the MQTT broker keeps at most MaxSessions, MaxSessionsPerUser, MaxSubscriptions, MaxRetainedMessages and MaxRetainedSize, and ends a session after MaxSessionExpiry, 7 days by default** (2026-11-28 – tempraturbo)
  Nothing bounded the sessions, the subscriptions of a session or the retained messages, and a session of 3.1.1 without Clean Session or of MQTT-SN 1.2 never expired, so CONNECT and DISCONNECT with new client identifiers, a SUBSCRIBE of millions of filters or retained messages on endless topics filled the memory and the journal.
  - MaxSessions (100 000) and MaxSessionsPerUser (10 000; anonymous clients are one user): a CONNECT that needs one more session is refused with Quota exceeded (0x97; 3.1.1: Server unavailable; MQTT-SN 1.2: Congestion). Raise MaxSessionsPerUser for a fleet that shares one credential.
  - MaxSubscriptions (10 000 per session): a filter past it gets Quota exceeded in the SUBACK (3.1.1: Failure).
  - MaxRetainedMessages (100 000) and MaxRetainedSize (1 GB of topics and contents): a PUBLISH that would keep one more is refused with Quota exceeded (3.1.1 closes, as for any refused PUBLISH); a will past them is delivered and not kept; the application's Publish raises.
  - MaxSessionExpiry is 7 days by default instead of none: it ends the sessions of 3.1.1 and MQTT-SN 1.2 too, and a 5.0 client asking for more is told in the CONNACK.
  Every limit takes 0 for none. AttachSession has an overload that says why it gave no session.

- **Breaking change: the MQTT broker keeps at most MaxOutboxSize bytes encoded for a client that does not read, 16 MB by default** (2026-11-28 – tempraturbo)
  The outbox of a connection grew without end for a client that subscribed and stopped reading (QoS 0 copies, the retained messages of every SUBSCRIBE, the answers). Past MaxOutboxSize a QoS 0 copy is dropped and counted in the Dropped statistic (QoS 0 is at most once); QoS 1 and 2 messages wait in the session's queue, under MaxQueuedMessages, and go on once the client read half of the outbox; a client that keeps sending packets whose answers do not fit gets DISCONNECT Quota exceeded (0x97; on 3.1.1 the connection just closes). Any packet fits in an empty outbox, and 0 turns the limit off. A connection told to close after its last words now closes anyway when the client has not read them in 10 seconds.

- **Breaking change: the MQTT broker takes at most MaxTopicLevels levels in a Topic Name or Filter, 256 by default** (2026-11-28 – tempraturbo)
  A PUBLISH, a will, a SUBSCRIBE (the filter after any $share prefix), the application's Publish and the MQTT-SN gateway's topics with more levels are refused as invalid (Topic Name invalid, Topic Filter invalid), so nobody files chains of thousands of levels in the subscription and retained trees. 0 is the protocol's own limit.

- **Breaking change: ShouldReject refuses a message without exactly one From field DMARC can judge, and DMARC reads the From the message reader shows** (2026-11-28 – tempraturbo)
  DMARC answered none, so the message was delivered, when the From was
  missing, repeated or held several domains, when it was written in a form
  the reader accepts and the verifier did not ("From :", a name folded before
  the colon, a quoted "<ceo@bank>" before the real address), or when it came
  after the first 256 KB of headers - while TRALMailMessage.From showed the
  spoofed author. The verifier now reads the header block as the reader does
  (lines, unfolding, the field name trimmed, the addresses parsed by
  TRALMailAddresses), up to RALMailDefaultMaxHeaderSize; each author domain
  of the single From field is judged and the worst verdict kept (RFC 7489
  6.6.1). No From field, more than one, an address without a domain or a
  header block past the limit is a permerror with a reject disposition, which
  ShouldReject now refuses.

- **Breaking change: TRALOpenPGP inflates at most MaxDecompressedSize bytes, 256 MB by default, and one compressed packet per message** (2026-11-28 – tempraturbo)
  A message of a few KB with deflate inside deflate (a compressed packet
  needs no key of the recipient, even in a message that is only signed)
  inflated to gigabytes in Open, OpenStream, DecryptData or the Verify
  methods. The compressed packet now inflates into a stream that raises
  ERALOpenPGP with ecPGPDecompressLimit (6451) past MaxDecompressedSize, before
  holding the rest; 0 leaves only the process-wide RALMaxDecompressedSize,
  which holds either way. A second compressed packet in a message, nested or
  not, is refused as an invalid packet.

- **Breaking change: S/MIME Valid needs a trusted signer and a From the signing certificate names, and certificates are judged now** (2026-11-28 – tempraturbo)
  TRALSMIMEInfo.Valid was True without TrustedCertificates, so any
  self-signed certificate carried in a message gave a valid signature; it now
  needs ChainTrusted, which needs trusted certificates. The headers outside
  the signature are not signed: Open and OpenStream compare the Sender, or
  every From address, with the certificate's addresses (RFC 8550 3) and say
  so in FromMatches (True when the certificate names none); a mismatch makes
  Valid False with an error, so a good signature resent with another From is
  no longer valid. The certificates were judged at the signingTime the signer
  wrote, which let a key whose certificate had expired keep signing with an
  old date; they are judged now.

- **Breaking change: an S/MIME signer's chain is trusted only through certificates that may issue, and a signer reached through one must be allowed to sign mail** (2026-11-28 – tempraturbo)
  ChainTrusted took any certificate whose subject named the issuer, that was
  in its validity period and whose signature checked - the ones carried in
  the message too - so a holder of an ordinary certificate from a trusted CA
  could issue "ceo@bank.example" with its own key and sign as them: Valid and
  ChainTrusted. Following RFC 5280 6.1 and RFC 8550 4.4, every certificate
  above the signer now needs basicConstraints cA TRUE (a trusted version 1
  root excepted), keyCertSign when it has a keyUsage, and a pathLenConstraint
  that the intermediate certificates below it fit in; the signer needs
  digitalSignature or nonRepudiation when it has a keyUsage and
  emailProtection (or anyExtendedKeyUsage) when it has an extKeyUsage. A
  signer certificate that is itself in TrustedCertificates is trusted as
  before; a certificate made by RALCreateCertificate (extKeyUsage serverAuth)
  can be trusted that way, no longer through a CA.

- **Breaking change: TRALMailMessage reads a header block of at most MaxHeaderSize bytes, 1 MB by default** (2026-11-28 – tempraturbo)
  The message's header block and that of each part are each held to
  MaxHeaderSize when a message is read (each line counted with its line
  break); past it LoadFromStream raises ERALException with ecMailHeaderTooLarge
  (6450, the first code of the mail range 6450-6499) before holding the rest,
  even for one line without a break. 0 turns the limit off. A sender could
  otherwise make every reader of the message (the POP3 and IMAP clients,
  S/MIME, OpenPGP, an OnMessage) hold a header of any size.

- **Breaking change: an MQTT client keeps at most MaxPendingMessages waiting for the main thread, 10000 by default** (2026-11-27 – tempraturbo)
  With SynchronizeEvents, each message became an item queued for the main
  thread with no limit: a main thread held up in a long handler while a busy
  topic arrived made memory grow until it ran out, and each item left the
  pending list by a search and a shift.
  - TRALMQTTClient and TRALMQTTSNClient have MaxPendingMessages (default
  RALMQTTDefaultMaxPendingMessages, 10000; 0 for no limit). While that many
  events and messages wait, a new QoS 0 message is dropped and counted in
  DroppedMessages; a QoS 1 or 2 message is never dropped: its
  acknowledgement waits for the handler (with AckMode amOnReceipt too), so
  the broker's in-flight window holds the rest back.
  - The waiting items are a linked list: one leaves it at once.
  An application whose main thread falls more than 10000 messages behind now
  loses QoS 0 messages instead of memory; raise MaxPendingMessages, or set it
  to 0, for the old behaviour.

- **Breaking change: the MQTT-SN gateway gives a client at most MaxTopics topic ids, 1000 by default, and never two names one id** (2026-11-27 – tempraturbo)
  Each REGISTER of a client and each new topic delivered to it added an entry
  to its table with no limit, and past id 0xFFFE the ids started again at 1
  while still in use, so a PUBLISH by a reused id went to the older topic.
  - TRALMQTTSNGateway.MaxTopics (default RALMQTTSNDefaultMaxTopics, 1000; 0
  for the 65534 an id can be) caps the ids of a client in a session. Past it
  a REGISTER, and a 1.2 SUBSCRIBE to a name, is answered with congestion, a
  2.0 client is sent topic names, and a message a 1.2 client could only get
  by a new id is dropped.
  - Ids are given once per session and never reused; a new session starts the
  table again.
  - The table is indexed both ways (by id, and by a keyed hash of the name
  compared as bytes) instead of two linear searches per message.
  A 1.2 client that uses more than 1000 distinct topic names in one session
  now gets congestion for the next ones; raise MaxTopics for it.

- **Breaking change: MaxQueuedMessages of the MQTT broker holds for MQTT-SN clients too** (2026-11-27 – tempraturbo)
  The MQTT-SN gateway moved every message its broker session kept into the
  client's own queue at each pass, up to ten times a second, so the broker's
  limit (MaxQueuedMessages, 1000 by default) never applied: a client that
  subscribed to '#' and did not answer gathered all the broker's traffic in
  memory, and giving it back when the client was lost took a quadratic time
  under the broker's lock.
  - The gateway takes 32 deliveries at a time (TRALMQTTBroker.TakeQueued has an
  AMax), only when it can send them; the rest waits in the session, where
  MaxQueuedMessages drops the oldest past the limit, as for a TCP client.
  - TakeQueued and ReturnQueued move the queue in one pass.
  An MQTT-SN client that falls more than MaxQueuedMessages behind now loses
  the oldest messages, as a TCP client always did.

- **Breaking change: a stored procedure call that names its schema needs ProcOptions.Schemas to list it** (2026-11-27 – tempraturbo)
  With Schemas empty, 1.x took any schema in the name: POST proc/public.total and a
  RAL dataset calling mydb.total ran. Since the stored procedure route keeps out of
  the system schemas, a qualified name is 404 until Schemas lists its schema, and
  an unqualified one is found by the connection's search path. The rule was put in
  under another heading; this states it in the Schemas doc comment and in the
  migration guide.

- **Breaking change: the MQTT broker judges a connection's address when it accepts it and limits what may wait for a CONNECT** (2026-11-27 – tempraturbo)
  Before its CONNECT a connection ran no plugin: an address on the black list, or blocked
  by brute force, held a slot for 30 s, and a CONNECT of up to MaxPacketSize (16 MB) was
  buffered before any authentication. Now the address plugins (lists, brute force, flood)
  judge each accepted connection, so a flood or rate limit counts a connection at its
  accept and at its CONNECT; MaxConnectSize (256 KB) caps every packet read until the
  CONNECT is accepted, MaxPendingPerAddress (256 per IPv4 address or IPv6 /64) caps the
  connections of one address still waiting for it, and ConnectTimeout (30000 ms, the old
  fixed value) is now a property. 0 turns each limit off.

- **Breaking change: the NgHttp2 server takes at most 64 KB of request headers by default (MaxHeaderListSize)** (2026-11-27 – tempraturbo)
  Every header of a request was kept, with no count and no size: through HPACK
  one byte on the wire can stand for a whole entry of the table, so a few
  streams could make hundreds of MB of header strings. TRALNgHttp2Server.MaxHeaderListSize
  (64 KB as RFC 9113 counts it, name and value and 32 per field; 0 for no limit)
  is announced as SETTINGS_MAX_HEADER_LIST_SIZE and enforced on what HPACK
  decoded: past it nothing more is kept and the request answers 431 at once,
  without its plugins, which would judge it by half of its headers.

- **Breaking change: TRALClient keeps at most 1 GB of an answer by default (MaxResponseSize)** (2026-11-27 – tempraturbo)
  A server that answered a body without end made the client allocate until the
  process died, on every engine. TRALClient.MaxResponseSize (1 GB, 0 for no
  limit) is the largest answer body kept, as it came. The engines that receive
  into TRALClientHTTP.NewResponseBody stop reading there (Indy, fpHTTP, netHTTP,
  mORMot2 in pieces, NgHttp2); MsQuic aborts the stream; for the engines whose
  library hands the body over whole (OkHttp, Kwik, XSocket, InProc, mORMot2's
  Content) TRALClientResponse drops it before decoding. Every one fails the call
  with rteOther and emResponseTooLarge (6408). Pieces handed to OnReceiveData
  without KeepStreamBody are not kept and do not count.

- **Breaking change: the engines that hold a request body before RAL sees it keep at most 1 GB of it by default** (2026-11-27 – tempraturbo)
  RALRequestBodyLimit (RALContent) is the one rule: the MaxRequestSize of the
  server's TRALLimitsPlugin when it sets one, else RALMaxRequestBody, 1 GB by
  default and 0 for no limit. Sagui hands it to libsagui as its body and upload
  limits, in place of the half of the range RAL opened them to; FastCGI counts
  the STDIN records and keeps nothing past it (a body without CONTENT_LENGTH
  included); SCGI and uwsgi refuse a CONTENT_LENGTH above it before reading;
  fpHTTP, NgHttp2 and MsQuic use it where they already read MaxRequestSize, so
  the limit holds with no limits plugin too; XSocket hands it to the library's
  MaxPostDataSize. Past it the answer is 413, except on Sagui, where libsagui
  closes the connection without an answer (a body above MaxRequestSize got a
  413 there before, once the library held all of it).

- **Breaking change: DBWare refuses the client's SQL until OnValidateSQL or AllowAnySQL says which runs** (2026-11-27 – tempraturbo)
  A TRALDBModule dropped on a form ran whatever a client sent to opensql,
  execsql, applyupdates and getsqlfields, with every privilege of the database
  user, and the server has no authentication unless a plugin is linked; gettables
  and getfields gave the whole schema past OnValidateSQL. The default now fails
  closed: with OnValidateSQL not assigned and the new published property
  AllowAnySQL False (the default), those routes answer 403 "SQL from the client
  refused" (ecDBSQLNotAllowed) and nothing reaches the database. AllowAnySQL True,
  one property in the Object Inspector, runs everything as RAL 1.x did.
  OnValidateSQL also sees the catalog query of gettables and getfields.
  A refusal, by the event or by the default, is now a 403 whose reason the
  client reads (it was a 500, hidden by HideErrorDetails), also in the answer of
  each statement of an applyupdates. TRALFDConnection, the FireDAC DAO, gets the
  same AllowAnySQL and answers its refusals 403 too. RALDBCheckClientSQL and
  RALDBSQLRefused (RALDBBase) hold the rule for both.

- **Breaking change: Indy and fpHTTP servers take at most 1000 connections at once by default** (2026-11-27 – tempraturbo)
  Each open connection holds a thread on these two engines, and with no ceiling
  a flood of idle connections exhausted the process. MaxConnections is now
  RALDefaultMaxConnections (1000); 0 still means no limit.

- **Breaking change: GraphQL documents above 50000 tokens are refused and the validation stops after 100 errors** (2026-11-27 – tempraturbo)
  TRALGraphQLModule.MaxTokens and TRALGraphQLExecution.MaxTokens
  (RALGraphQLDefaultMaxTokens, 50000) stop the parser with a syntax error before
  a large document takes memory, and MaxErrors (RALGraphQLDefaultMaxErrors, 100)
  ends the validation with one error more that says so, as graphql-js does.
  Before, 10 MB of "a a a" built millions of selections and as many errors in
  the answer. Both are on by default, as every limit in 2.0; 0 turns either off.
  RALGraphQLParse takes the token limit as an optional parameter (0 for the SDL).

- **Breaking change: TRALBalancer takes at most 10000 client connections at once** (2026-11-27 – tempraturbo)
  MaxConnections is born 10000 (it was no limit), so slow clients can no
  longer exhaust the descriptors of the process. Set it to 0 for no limit.

- **Breaking change: brute force, flood and rate limit count an IPv6 /64 as one client, and keep at most 100000 clients** (2026-11-27 – tempraturbo)
  IPv6Prefix is born 64 on TRALBruteForcePlugin, TRALFloodPlugin and
  TRALRateLimitPlugin (128 counts each address, as before), and MaxEntries is
  born 100000 on the brute force and flood protections (0 for no limit). IPv4
  addresses are still counted one by one (IPv4Prefix 32).

- **Breaking change: the response cache keeps at most 10000 answers and 64 MB per process** (2026-11-27 – tempraturbo)
  TRALResponseCachePlugin.MaxEntries is born 10000 and MaxCacheSize 64 MB, so a
  client sending a fresh query string on every request can no longer grow the
  cache until the process runs out of memory. Set either to 0 for no limit.

- **Breaking change: bound the token introspection and the password hashing a request can cost** (2026-11-27 – tempraturbo)
  With Validation = ovIntrospection every unknown Bearer was a synchronous
  call to the issuer, and 1001 tokens emptied the whole cache. A Bearer
  that is not shaped like one (RFC 6750) is now refused without the call,
  the cache keeps IntrospectionCacheSize answers (10 000; the closest to
  expiring goes) and MaxIntrospections calls (16) wait on the issuer at
  once, the rest refused with wmOAuth2Busy.
  TRALPasswordList hashed (Argon2id, 19 MiB) every Basic request, unknown
  users included: a login accepted is taken again for CacheSeconds (60)
  from an HMAC of it under a key of the list (CacheSize 10 000), and
  MaxConcurrent hashes (16) run at once, the others waiting their turn.
  0 turns each limit off.

- **Breaking change: refuse RSA keys below 1024 or above 16384 bits, and public exponents outside 3 to 2^32-1** (2026-11-27 – tempraturbo)
  A key from outside (a DKIM record, a certificate in a message) sets the
  cost of every check made with it: a 12 000-bit modulus with an exponent
  as long took minutes of CPU per message. TRALRSAKey refuses a modulus
  outside 1024..RALRSAMaxBits (16384 by default, 0 = no ceiling) and an
  exponent that is even, below 3 or above 32 bits (ecRSAKeyBits,
  ecRSAExponentRange).

- **Breaking change: cap the OpenID Connect logins in progress** (2026-11-27 – tempraturbo)
  Anyone can open the login route, and each login waits ten minutes in the
  store with its return path: a client looping on it filled the memory
  store. TRALOIDCLogin.MaxLoginsPerIP (1000 per client address) and
  MaxPendingLogins (100 000 in all) answer 429 past ten minutes' worth;
  0 turns either off.

- **Breaking change: TRALMemoryStore keeps at most MaxKeys keys, a million by default** (2026-11-27 – tempraturbo)
  Past MaxKeys a key written for the first time pushes out the oldest one, so the
  keys a client makes up for rate limits, flood and brute force counters can no
  longer exhaust the memory; a million keys take about 140 MB. MaxKeys = 0 keeps
  every key, as before.

- **Breaking change: TRALServer.HideErrorDetails is True by default** (2026-11-27 – tempraturbo)
  A 500 answers 'Internal Server Error' unless HideErrorDetails is set to False:
  the message of an exception carries table names, file paths and hosts, and it
  went to any client, before authentication too. OnServerError still gets the
  exception, and DeveloperMode still shows it to DeveloperIPs.

- **Breaking change: decompressed data is capped at 1 GB by default** (2026-11-27 – tempraturbo)
  RALMaxDecompressedSize starts at RALDefaultMaxDecompressedSize (1 GB) instead
  of no limit. Every server inflates a request body by its Content-Encoding
  before any authentication, with or without a compression plugin, so a 10 MB
  gzip of zeros grew to 10 GB in memory and took the process down. The ceiling
  covers every decompression of the process (bodies, answers read in pieces,
  gRPC, OpenPGP); 0 still means no limit.

- **Breaking change: JSON and BSON nested deeper than 512 levels are refused by default** (2026-11-27 – tempraturbo)
  TRALJSON.ParseJSON, LoadFromStream and TRALJSONParser now take MaxDepth from
  RALJSONDefaultMaxDepth (512) when the caller gives none, and TRALBSON.Parse,
  Encode and SaveToStream from RALBSONDefaultMaxDepth (the same); the BSON
  storage passes it too. Every JSON input of a server - a Bearer token, a body,
  a hub, JSON-RPC or MCP message - had no ceiling at all. A MaxDepth of 0 still
  means no limit.

- **breaking: authentication, certificates, storage, Web and Swagger are packages of their own** (2026-10-12 – mobius1qwe)
  PascalRAL keeps the server, the client, the core plugins, compression (zlib)
  and the cryptography; it no longer requires dbrtl. Every optional package sits
  in the folder of its category under pkg/<IDE>: Engine, Plugins, Storage,
  Database, Modules, Compression and Wizard.
  - RALPluginAuthPackage: Basic, JWT, Digest and OAuth2. The base classes stay in
  the core, in RALAuthBase; RALAuthentication keeps Basic and JWT and the old
  names of the base types.
  - RALPluginTLSPackage: RALSelfSigned.
  - RALStoragePackage: BIN, JSON and CSV; each format registers its link class
  with RegisterStorageLink.
  - RALModuleWebPackage and RALModuleSwaggerPackage.
  - Runtime and design time are apart: PascalRALDsgn and every ...Dsgn package
  are design-only, and the engines, storages and compressors require PascalRAL,
  not PascalRALDsgn.
  - Package names follow RAL<Category><Item>Package / RAL<Category><Item>Dsgn
  (RALDBFireDACLink is RALDBFireDACPackage + RALDBFireDACDsgn, RALBSONStorage is
  RALStorageBSONPackage, RALZStdCompress is RALCompressZStdPackage, RALWizard is
  RALWizardDsgn); the engines keep <Engine>RAL, PascalRAL and PascalRALDsgn
  keep theirs.

- **breaking: RALDBTypes is RALStorageTypes, and the registration units are RAL<item>Reg** (2026-10-12 – mobius1qwe)
  RALDBTypes still compiles, as a deprecated unit that hands over the types,
  constants and routines of RALStorageTypes. The units that only register
  components follow the package names: RALIndyRegister is RALIndyReg,
  raldbregister is RALDBReg, RALDBFireDACLinkReg is RALDBFireDACReg,
  RALXMLReg is RALModuleXMLReg, RALSOAPReg is RALModuleSOAPReg, and so on.

- **breaking: the sources moved to the 2.0 folders** (2026-10-12 – mobius1qwe)
  src/base and src/utils became src/core, src/common, src/crypto, src/compress,
  src/plugins, src/storage, src/modules, src/bindings and src/design; src/others now
  holds only the submodules. Unit names did not change. A library path set by hand
  must point to the new folders; the installer reads them from the packages.

- **Breaking change: the memtables' ApplyUpdates and ExecSQL raise their failures, as the DAO does** (2026-10-04 – tempraturbo)
  ApplyUpdates sends one UPDATE or DELETE per record, with the old value of
  every column in the WHERE (upWhereAll), and TRALDBModule answers each
  statement's RowsAffected - which nobody read: a record someone else
  changed or deleted since the Open counted as saved, the change gone
  without a word. A statement that affects other than one record is an
  error now (emDBRowsAffected), as FireDAC's CountUpdatedRecords and the DAO
  make it. UpdateOptions.CountUpdatedRecords on the FireDAC memtable, and the
  published CountUpdatedRecords on the Zeos one and on TRALDBBufDataset, turn
  the count off - for an UpdateSQL that runs a procedure or touches several
  rows.
  What breaks: every failure of ApplyUpdates and ExecSQL - that count, a
  driver error, a 500, a 401, the pool's 429, a transport failure - is
  reported through OnError and then raised by the call, as the DAO's
  ApplyUpdatesRemote and ExecSQLRemote raise. It reached OnError alone
  before, or nothing without it, and a 401 went unsaid even with it. Code
  that relied on OnError alone gets the exception too. The dataset stays
  open, unlike the DAO's: changes a transport failure leaves in the cache
  can be sent again.

- **Breaking change: NUMERIC, DECIMAL and milliseconds travel whole** (2026-10-04 – tempraturbo)
  ftBCD and ftFMTBcd went over the wire as a double, so wherever the native
  FireDAC stream was not the path - Zeos and sqldb always, and a FireDAC
  client of a Zeos server or the reverse - 12345678901234.5678 arrived as
  12345678901234.6. They travel as sftBCD now, a member appended to
  TRALFieldType so that no stored ordinal moves: the digits in text, the
  same on every locale (RALBCDToText, RALTextToBCD), in the BIN, BSON and CSV
  storages, as a JSON string in the DBWare JSON and as a JSON number with
  every digit in the RAW one, which third parties read. A decimal field's
  header carries its precision, since Size is its scale; the params of a
  DBWare request go the same way, the memtables rebuild an ftFMTBcd with the
  column's precision and scale, and getsqlfields sends both - it sent the
  scale as Precision and left Scale at 0. NUMERIC and DECIMAL of the
  getfields and gettables catalogs are sftBCD too. FPC's TryStrToBCD reads
  "1,5" as 15, so the readers check the shape of the digits first and refuse
  anything else with emDecimalInvalid.
  Milliseconds went missing in two places. kxBSON writes a BSON date in
  whole seconds, where the spec says milliseconds, so every date of the BSON
  storage lost them; it travels as the TDateTime itself, a double. The
  dtfUnix format of the JSON and CSV storages wrote whole seconds and read
  an integer; it writes three decimals when a value has milliseconds
  (RALDateTimeToUnixText) and reads seconds with or without them
  (RALUnixSecondsToDateTime).
  Against Firebird 5, FireDAC and Zeos servers to FireDAC and Zeos
  memtables, storage and native, the decimal arrives whole on all four
  paths. sqldb hands RAL a NUMERIC with scale up to 4 already rounded: FPC's
  IBConnection reads it into a Currency through a floating-point division, a
  double on Win64. RAL carries what it is handed.
  A RAL from before this reads neither sftBCD, nor a BSON date as a double,
  nor Unix time with decimals: an older client of a newer server misreads
  every NUMERIC column and every such date. RALLegacyWire (RALDBTypes,
  default False) set True writes what an older RAL reads, for a side whose
  peers are older; reading takes both, whatever it says.

- **Breaking change: every engine files a param by where it came from** (2026-10-03 – tempraturbo)
  Code that reads params by kind sees a different answer; ParamByName reads
  the same.
  - Indy and UniGUI took Indy's Params, which mixes the query string with a
  urlencoded form, both already decoded: a form field was rpkQUERY, and the
  parser decoded everything a second time (%2B became a space, %2525 became
  %). They parse QueryParams as rpkQUERY and FormParams as rpkFIELD now, and
  read the cookies from their header.
  - fpHTTP filed fcl-web's known headers (Host, Authorization...) as rpkFIELD,
  so AssignParamsUrl(rpkFIELD) handed back the client's credentials, and
  decoded QueryFields and CookieFields again; the headers are rpkHEADER and
  the cookies come from their header.
  - The CGI engines filed the whole environment as rpkFIELD, so
  ParamByName('path') answered the server's PATH to a client that sent none:
  only HTTP_*, CONTENT_TYPE and CONTENT_LENGTH become params now, as headers
  named the HTTP way, and the cookies are read.

- **Breaking change: CORS lets no origin in by default** (2026-10-03 – tempraturbo)
  CORSOptions.AllowOrigin started as '*', so any web page could call the
  server from a visitor's browser unless someone remembered to close it. It
  starts empty now, which answers no cross-origin caller.
  A form keeps the '*' it was saved with, since streaming always wrote it out.
  A server built in code that relied on it has to set AllowOrigin := '*', or
  name its origins.

- **Breaking change: synchronous calls, a shared connection and the engine pool by default** (2026-09-20 – tempraturbo)
  TRALClient.Get/Post/Put/Patch/Delete with a callback default to
  ebSingleThread: the callback has run when the call returns and the result
  can be read on the next line. A call from a form's event handler blocks the
  UI for the duration - pass ebMultiThread where that matters. TRALFDQuery's
  QueryBehavior follows the same default. ShareConnection and
  PoolConnection.Enabled start True, so the engines that can share a transport
  do, and every engine keeps its connection between requests instead of
  opening one per request from a second thread. TRALSynopseServer.Mode goes
  back to smThreads, which is what every existing form was saved with and the
  mode in which MaxKeepAliveConnections applies.

- **Breaking: JWT callbacks take a method, and a renew keeps the payload expiration** (2026-09-07 – tempraturbo)
  TRALOnTokenJWT - behind TRALServerJWTAuth.OnGetToken and .OnValidate - was the
  only callback in RALAuthentication.pas declared without "of object";
  TRALOnValidate, TRALOnBeforeGetToken, TRALOnResolve and TRALOnGetTokenSecret,
  declared in the same block, all have it. TRALServerBasicAuth.OnValidate already
  took a method while TRALServerJWTAuth.OnValidate, same property name and same
  unit, took a plain procedure. Nothing needed it that way: the library calls both
  directly, with no RTTI in between. What it cost the caller is real - deciding
  who gets a token means reading a database, so the handler wants the object that
  owns the connection, and a plain procedure has no Self. Assigning one now stops
  compiling with E2009; the caller turns the handler into a method. Nothing inside
  src/ assigned them, so it lands entirely downstream.
  The second one is a plain defect. GetToken writes the expiration only when
  FExpSecs > 0, leaving zero to mean "the payload owns the exp" - how an
  application ties a token to something else's lifetime, setting Expiration from
  OnGetToken. RenewToken did the same assignment unguarded, so with
  ExpirationSecs = 0 a renew wrote IncSecond(Now, 0) = Now and handed back a token
  that had already expired, in the same second. Same field, same object, two
  different rules. With a non-zero ExpirationSecs nothing changes.


### Deprecated
- **chore: escape the @ of GraphQL directives in the RALGraphQLAST doc comments (pasdoc read @deprecated as its own tag)** (2026-11-17 – mobius1qwe)

- **Deprecate reading TRALParams.Body and TRALParam.AsStream** (2026-10-04 – tempraturbo)
  Both build an object on every read that the caller has to free:
  TRALParams.Body a list of the body params, TRALParam.AsStream a copy of the
  whole value. An "if Params.Body.Count > 0" leaks a list each time it runs.
  What they do is unchanged.
  FPC warns where either one is read - the directive sits on the getter, so
  assigning AsStream raises no warning. Delphi rejects the directive on a
  property and warns about a getter only inside its own unit, so there the doc
  comments carry the advice. Read Content, or call SaveToStream, instead of
  AsStream; read Count(rpkBODY), IndexKind[i, rpkBODY] or SingleBody instead of
  Body. None of them allocates.


### Added
- **Fix mail queue reporting no pending message while one was changing state; add Pending to the job queue and its stores** (2026-12-23 – mobius1qwe)

- **Add TRALWebModuleServer: a Lazarus CGI, FastCGI or web module program answers with the RAL routes, without Apache** (2026-12-23 – mobius1qwe)
  HandleWebRequest takes the request and the response of the program's own web module. The Lazarus CGI server also answers with the right status text, instead of "500 OK".

- **Add the TRALRedisSentinel icon, palette entry and package files** (2026-12-15 – mobius1qwe)

- **Add TRALRedisSentinel: the Redis client finds the master through Sentinel, survives a failover and reads from replicas** (2026-12-15 – mobius1qwe)
  A Sentinel component asks the Sentinels where the master and the replicas are and follows their events; the client repeats what is safe across a failover and can read from replicas.

- **Redo the palette icons on the seven new bases and rebuild the IDE resources** (2026-12-13 – mobius1qwe)
  74 icons that changed base with the palette reorganization were redone in
  Penpot as instances of the Server/Client/Server Plugin/Client Plugin/Module/
  Standalone/Storage bases (chat channels, client auth and DB helpers on Client
  Plugin Base, hosting/MCP/mail stores on Standalone Base, server auth on Server
  Plugin Base). TRALACMEModule gets its own icon on Module Base, with its
  .rc, .dcr (all Delphi folders) and .lrs; TRALOAuth2Loopback joins the auth
  resources. PNG/BMP exported, .dcr rebuilt with brcc32, .lrs with lazres,
  pkgversions copies and -check clean.

- **Reorganize the component palette into seven tabs** (2026-12-13 – mobius1qwe)
  The tabs are now Server, Server Plugins, Client, Client Plugins, Modules,
  Storage and Standalone (RAL - DAO stays for the FireDAC helpers). Plugins no
  longer share one tab, the clients that need a TRALClient are client plugins,
  and components that register no route leave the Modules tab. The tab names are
  the cRALTab constants of RALConsts, and the new palettecheck tool compares
  every RegisterComponents call with palette.txt.

- **Add RALModuleACMEPackage: ACME module that gets and renews the TLS certificate inside RAL** (2026-12-12 – mobius1qwe)
  TRALACMEModule is a RALModule linked to the Server: it answers the HTTP-01
  challenge on /.well-known/acme-challenge/<token> itself, so no other web server
  is needed. The calls to the CA go through a TRALClient (the engine is the
  user's, EngineType or a linked Client) instead of libcurl, and the keys, the
  JWS signature and the certificate request use the pure Pascal RSA/ASN.1 units
  instead of OpenSSL. A linked TLSPlugin gets the new files and reloads its
  context when a certificate is issued or renewed.

- **Merge origin/dev into dev: RAL 2.0 on dev, native JSON/BSON kept, ACME units brought in** (2026-12-12 – mobius1qwe)
  The 2.0 branch (plugin core, authentication plugins, MQTT, SOAP, WebSocket, new engines, routing modules, the 2.0 folder and package layout) is now on dev.
  Closes #125
  Closes #124
  Closes #122
  Closes #120
  Closes #110
  Closes #109
  Closes #97
  Closes #91
  Closes #90
  Closes #77
  Closes #61
  Closes #23
  Closes #13

- **Swap the TLS certificate in a running listener again and fix the late TLS plugin** (2026-12-10 – mobius1qwe)
  The TLS plugin made every renewal a restart of the listener, so connections being
  made during a renewal were reset. A renewal on a listener that already serves the
  layer now goes through the engine's own swap (Indy, fpHTTP, MsQuic, mORMot2); the
  terminator of Sagui and AdvancedHTTP takes a new TLS context for the connections to
  come (IRALTLSLayer.TLSLayerReload) and keeps the old one for the open ones.
  - TRALServer.SSLEnabled reports the TLS plugin, not the engine's SSL.Enabled that
  is no longer read (cookies, Indy and fpHTTP scheme).
  - TRALServer.Starting tells a plugin added while the server starts from one added
  to a running server: RALSelfSigned restarted nothing in the latter and the
  server kept serving plain http.
  - Indy and fpHTTP ask the handler/core, not SSL.Enabled, whether the listener
  serves TLS.
  - mORMot2 on Windows turns the plugin's PEM files into a PKCS#12 for SChannel.

- **Add own icons for the SSL plugin and the SSL client plugin** (2026-12-07 – mobius1qwe)
  TRALSSLPlugin and TRALSSLClientPlugin had the self-signed icon as a placeholder. Each now has its own bitmap and PNG, a RALPluginSSL.rc for the Delphi .dcr (all Delphi folders) and a rebuilt Lazarus .lrs.

- **Add automatic TLS termination for Sagui and AdvancedHTTP and the client TLS plugin for MQTT, WebSocket, Redis and mail clients** (2026-12-07 – mobius1qwe)

- **Add TRALSSLClientPlugin: the client's own CAs and certificate on Indy, fpHTTP, mORMot2 and NgHttp2, and fix the terminator bind address** (2026-12-07 – mobius1qwe)

- **Add the TLS plugin to the package groups and describe it in the SSL guide** (2026-12-07 – mobius1qwe)

- **Add a TLS terminator that ends TLS with the plugin's profile and forwards plain TCP** (2026-12-07 – mobius1qwe)
  For engines with no TLS of their own and for any TCP protocol: HTTP/1.1, WebSocket and the rest pass untouched.

- **Add the TLS plugin and the server's TLS layer interface** (2026-12-07 – mobius1qwe)
  TRALSSLPlugin (package RALPluginSSLPackage) is one TLS profile for a server: certificate from files or PEM, lowest version and key exchange groups. Linked to a server it is that server's TLS and the engine's own SSL properties are ignored; switched off, the engine serves no HTTPS. NgHttp2 is the first engine to ask it for its context.

- **Add a TLS session over memory buffers, TRALTLSSession, to the network package** (2026-12-07 – mobius1qwe)

- **Add KeyKind, KeyVersion and GenerateKey to TRALOpenPGP to make version 6 and post-quantum keys** (2026-12-06 – mobius1qwe)

- **Add post-quantum keys, signatures and encryption to OpenPGP (RFC 9980: ML-DSA+EdDSA, SLH-DSA, ML-KEM+X25519/X448) and SHA3 hashes** (2026-12-06 – mobius1qwe)

- **Add version 6 key generation to TRALPGPKeyRing (Ed25519 with X25519, Ed448 with X448), the version 6 one-pass signature, and key armor without CRC-24 for version 6** (2026-12-06 – mobius1qwe)

- **Add OpenPGP version 2 encrypted data (AEAD EAX, OCB, GCM), version 6 PKESK and SKESK, native X25519 and X448 session keys, and password encryption with Argon2 to TRALOpenPGP** (2026-12-06 – mobius1qwe)

- **Add OpenPGP v6 keys and signatures (RFC 9580): v6 key parsing and fingerprints, native X25519/X448/Ed25519/Ed448 key material, v6 signatures with salt, AEAD-protected secret keys with Argon2, and the AEAD helpers (EAX, OCB, GCM, SEIPDv2)** (2026-12-06 – mobius1qwe)

- **Add X448 and Ed448 to the curves crypto package** (2026-12-06 – mobius1qwe)

- **Add AES-OCB and AES-EAX AEAD modes to the curves crypto package** (2026-12-06 – mobius1qwe)

- **Add OpenPGP RFC 9980 ML-KEM-768+X25519 encryption subkeys in v4 keys and native Ed25519 keys and signatures** (2026-12-06 – mobius1qwe)

- **Add S/MIME with ML-DSA, SLH-DSA and ML-KEM: CMS signatures by post-quantum keys, KEMRecipientInfo envelopes, RALSMIMEPQC in the mail package** (2026-12-06 – mobius1qwe)

- **Add TLS key exchange Groups and NegotiatedGroup to RALTLS and to the SSL options of its users** (2026-12-06 – mobius1qwe)

- **Add ML-DSA to JOSE and JWT: AKP keys, ML-DSA-44/65/87 tokens and a safe read of a bad signature** (2026-12-06 – mobius1qwe)

- **Add X.509 signature algorithm registry and certificates signed by ML-DSA and SLH-DSA** (2026-12-06 – mobius1qwe)

- **Add post-quantum keys as SubjectPublicKeyInfo and PKCS#8 and register the RALCryptoPQCPackage in the groups, DPM and docs** (2026-12-06 – mobius1qwe)

- **Add SLH-DSA (FIPS 205, all twelve parameter sets, SHA2 and SHAKE) with HashSLH-DSA to RALCryptoPQCPackage** (2026-12-04 – mobius1qwe)

- **Add ML-DSA-44, ML-DSA-65 and ML-DSA-87 (FIPS 204) with HashML-DSA to RALCryptoPQCPackage** (2026-12-04 – mobius1qwe)

- **Add RALCryptoPQCPackage with ML-KEM-512, ML-KEM-768 and ML-KEM-1024 (FIPS 203) in pure Pascal** (2026-12-04 – mobius1qwe)

- **Add SHA-3 (SHA3-224/256/384/512), SHAKE128/256, cSHAKE and KMAC on a Keccak-f[1600] sponge, and the SHA-3 variants in THashType and TRALHashes.GetHash** (2026-12-04 – mobius1qwe)

- **Add Android and Android64 to the DPM specs for Delphi 10.4 to 13 (every package that targets Linux64 except FireDAC, whose mobile FireDAC lacks the MySQL and PostgreSQL drivers)** (2026-12-04 – mobius1qwe)

- **Add the Delphi Package Manager install line to the READMEs (dpm install OpenSourceCommunityBrasil.PascalRAL.Engine.Indy), pointing to the wiki page instalacao-dpm** (2026-12-04 – mobius1qwe)

- **Add the Delphi Package Manager specs: one .dspec per package in pkg/DPM (ids OpenSourceCommunityBrasil.PascalRAL.*), and the dpmcheck tool that checks them against the master packages and packs them** (2026-12-04 – mobius1qwe)
  The Synopse, Zeos, XSocket, uniGUI, Kwik and OkHttp packages stay out of the DPM (their libraries have no DPM package, or no Android build was proven); the Indy engine depends on the IDE's Indy (bundled), from 10 Seattle.

- **Add AccessTokenFromQuery to TRALSignalRModule: the access_token of the query of the hub's WebSocket route becomes an Authorization Bearer header before the authentication** (2026-12-01 – mobius1qwe)

- **Add a cookie jar of RAL's own to the client (TRALCookieJar, TRALClient.Cookies) for the engines whose library keeps none: fpHTTP, InProc, mORMot2 and NgHttp2 now keep the cookies a server sets and send them back, by the rules of RFC 6265** (2026-11-30 – mobius1qwe)

- **Fix the Postman collection of a server created in code: the collection takes the program's name instead of an empty one, and each request its route's description or path instead of the automatic ralroute0** (2026-11-30 – mobius1qwe)

- **Fix the storages failing to load into a plain FPC TBufDataset ("Missing (compatible) underlying dataset"): RALStorageOpen creates it after the field definitions, and opens any other dataset as before** (2026-11-30 – mobius1qwe)

- **Fix the Basic client sending the same refused credentials again after a 401: each wrong password counted twice for TRALBruteForcePlugin, so an address was blocked at half its MaxTry** (2026-11-30 – mobius1qwe)

- **Fix DBWare against real Firebird 3 and MySQL 8 servers** (2026-11-30 – mobius1qwe)
  - the Data API quotes VersionField and TenantField as the catalog spells them, so Firebird (whose quoted names are case sensitive) no longer answers 500 to an insert, an update or a tenant by column;
  - a Firebird column default is its value, not the clause "default 1";
  - MySQL BOOLEAN columns (TINYINT(1)) are read as booleans, as the drivers do;
  - Firebird selectable procedures answer their rows, and Firebird 3 stored functions are found instead of 404;
  - a MySQL procedure that ends in a SELECT answers its rows through FireDAC instead of 204 (OpenOrExecSQL);
  - sqldb no longer turns ':name' into '?' in SQL sent without params (a Firebird CREATE PROCEDURE broke);
  - sqldb talks to MySQL through its 8.0 connector (5.7 before FPC 3.2): the fixed 5.1 one refused the libmysql 8 client;
  - the database job store treats a Firebird deadlock between two workers claiming the same row as a lost race, not an error for OnError.

- **Add every value of a name repeated in a query or a urlencoded form: TRALParam.Values and TRALParams.ValuesOf** (2026-11-29 – tempraturbo)
  a=1&a=2 was one param holding only its last value. It is still one param, and
  ParamByName and AsString still give the last non-empty value, but Values keeps
  them all in order (nothing is allocated for a name that comes once, and the
  list grows by doubling), ValuesOf joins them with the parts of a multipart
  body, AssignParamsText writes them all back and Clone copies them. Every engine
  goes through the same decoder; Sagui, which hands decoded pairs, files them by
  AddReceivedParam. The form formatter fills a list or set property with every
  value, and a controller's [FromQuery] dynamic array receives every value of the
  query.

- **Add TRALJSONArray.Insert, and taking a value out of a TRALJSONArray by its index, without building the array again** (2026-11-28 – tempraturbo)

- **Add RALQRCode, a QR code generator in pure Pascal** (2026-11-26 – tempraturbo)
  TRALQRCode encodes a text in byte mode, versions 1 to 40, at the four error
  correction levels, with the mask the penalty rules choose, and draws it as a 1-bit
  BMP (read by TBitmap on VCL, FMX and LCL), as SVG or as text for a console. It is in
  RALModuleChatWhatsAppWebPackage, so an application can show the WhatsApp Web
  channel's pairing QR without another library.

- **Fix the fpHTTP server starting threads without bound under one-request connections** (2026-11-25 – mobius1qwe)
  The worker pool started a new thread whenever more connections were queued than
  workers waiting, and a worker created but not yet running did not count as
  waiting. With the CPU busy a new thread takes a while to start, so every
  connection accepted meanwhile started one more: on a two-core Windows machine
  one second of one-request connections reached 4454 threads and 7 GB, and the
  process died when the heap failed. The workers still starting now count as
  waiting; the same load peaks at 72 threads and about 100 MB, and serves 25%
  more requests a second.

- **Add the WhatsApp Web channel, WhatsApp without the official API** (2026-11-25 – mobius1qwe)
  A new package RALModuleChatWhatsAppWebPackage (and RALModuleChatWhatsAppWebDsgn):
  the TRALChatWhatsAppWeb channel joins as a linked device of an ordinary WhatsApp
  number, as Baileys and whatsmeow do. It connects to web.whatsapp.com over a
  WebSocket, runs the Noise XX handshake, pairs by QR code or by a phone pairing
  code, encrypts end to end with the Signal protocol, and delivers in the bot's one
  message model. It handles text, media (send and receive), groups (sender keys),
  one-time prekeys, location, contact, reaction, typing and read receipts; the
  session is kept in the bot's Store so a restart does not pair again. The primitives
  are pure Pascal (Curve25519, XEdDSA, AES-GCM/CBC/CTR, HKDF, HMAC, PBKDF2).
  It does not use the official API: it violates WhatsApp's terms and the number can
  be banned, so the sending limits are conservative by default.

- **Add Redis and Valkey: RALStoreRedisPackage with TRALRedisClient (RESP2 and RESP3, ACL login, TLS, a pool any thread shares, pipelines and MULTI/EXEC), TRALRedisSubscriber (pub/sub on a connection of its own, kept across reconnections) and TRALRedisStore, so several servers share sessions, rate limits and revoked tokens; and RALModuleWebSocketRedisPackage with TRALHubRedisBackplane, which carries the events of the hubs between servers over Redis** (2026-11-17 – mobius1qwe)

- **Add Capabilities.MaxListItems to the chat channels: a list longer than the platform takes (WhatsApp 10 rows, Messenger and Instagram 13 quick replies, Discord 25 options, Slack and Telegram 100) now reaches the user as numbered text answered by number, as buttons past MaxButtons already did, instead of failing at the platform** (2026-11-17 – mobius1qwe)

- **Fix the media download check of the Slack, Discord, Teams and gateway chat channels: an address with credentials, such as https://files.slack.com:x@other.host/, passed as a platform host while the download went to the other host** (2026-11-17 – mobius1qwe)
  Every channel now reads the host with RALChatUrlHost, which refuses an address
  carrying user:password@ or a backslash.

- **Add RALModuleChatMetaPackage: TRALChatWhatsApp talks to the official WhatsApp Business Cloud API (text, media, reply buttons and lists, templates, reactions, read marks, delivery statuses) and TRALChatMeta to Messenger and Instagram, both on one Graph API core that checks the X-Hub-Signature-256 of every webhook and answers Meta's verify token** (2026-11-17 – mobius1qwe)
  Graph errors become the outbox's retries: the per-pair limit 131056 waits 4^X
  seconds, throttling waits, the 24-hour window (131047) and an invalid token (190)
  fail at once with the reason. Media is downloaded only from Meta's hosts over
  https. The design package adds the verbs "Test token" and "Webhook settings".

- **Add the list of the client's topic filters to TRALMQTTDataSetLink.Subscription in the Object Inspector; the registration of the component moves to the new design package RALModuleMQTTDBDsgn, so install it next to RALModuleMQTTDBPackage** (2026-11-17 – mobius1qwe)

- **Add the schemas of the TRALDBCrudModule resources to Swagger and the IDE verb "Read columns": each resource shows its record, the columns a request may write and the required ones, read from the database catalog, and the verb fills Fields and KeyFields of every resource from its table** (2026-11-17 – mobius1qwe)
  Swagger asks any route for its schemas through TRALBaseRoute.OpenAPISchemas (a new
  virtual, False by default), so a module's own route class can describe its body
  and answer. The SQLite catalog now reads the size and scale of the declared type.

- **Add TRALMailRestModule and the TRALSendMail action: any RAL server sends e-mail on POST <Domain>/send (JSON or form, with attachments, straight through a TRALSMTPClient or into a TRALMailQueue), and a button, a menu or a route sends the message set in the Object Inspector** (2026-11-17 – mobius1qwe)
  The module answers 200 with the result of each recipient, 202 with the job id
  when a queue is linked, 502 with the SMTP code when the server refuses. Only
  DefaultFrom and the AllowedFrom entries may be the author, request headers are
  limited to X-* and List-*, and a line break in any field that becomes a header
  is refused. OnBeforeSend changes or refuses the message.

- **Add RALClientLiveBindingsPackage (Delphi XE3 and later): TRALJSONBindSourceAdapter shows the JSON a TRALClient gets in VCL and FMX controls through a TAdapterBindSource and the LiveBindings designer, and every change made in the controls goes back to the JSON (ToJSON)** (2026-11-16 – mobius1qwe)
  The fields come from FieldDefs (seen at design time) or from the data, typed as text, integer, float or boolean; RootPath reaches a list inside an object. Lazarus has no LiveBindings: there the DBWare dataset does this.

- **Add RALModuleGraphQLPackage and RALModuleGraphQLDBPackage: TRALGraphQLModule serves GraphQL (schema in SDL, resolvers by type and field, variables, fragments, directives, errors with path, introspection for GraphiQL, depth and cost limits, GET and POST), and TRALGraphQLDBBinding turns DBWare tables into types with list and key fields** (2026-11-16 – mobius1qwe)
  The parser follows the October 2021 specification, extend type included. A field without a resolver reads its name in the JSON its parent resolved. A browser that opens the endpoint gets GraphiQL. Subscriptions are not served yet.

- **Add RALModuleSignalRPackage: TRALSignalRModule lets the official SignalR clients (JavaScript, .NET) connect to a RAL server, call its methods (results, errors, server streams) and receive its calls to everyone, a connection, a user, a group or the others** (2026-11-16 – mobius1qwe)
  It answers negotiate (versions 0 and 1, a token used once) and the JSON hub protocol over WebSockets, sends keep-alive pings, and tells the clients when the server stops so they reconnect. MessagePack, the other transports and client-to-server streams are not served.

- **Add the SCGIRAL and UwsgiRAL engines: TRALSCGIServer and TRALUwsgiServer serve requests nginx (scgi_pass, uwsgi_pass) or Apache hands over, one per connection, with live streams, on TRALGatewayServer, a base for one-request-per-connection gateway protocols** (2026-11-16 – mobius1qwe)
  The CGI variables give path, headers, cookies and client address as on the FastCGI engine; the request is judged before its body is read; a whole answer carries Content-Length. SCGI answers as CGI (Status: 200 OK), uwsgi as HTTP (HTTP/1.1 200 OK). UwsgiRAL requires SCGIRAL. Tested through nginx 1.24 on Linux with both protocols.

- **Add TRALMetricsPlugin.PhaseTimes (the time before the handler, in the handler and after it, per route, in ral_http_request_phase_seconds) and CPUAffinity on TRALBalancer and TRALSocketLoop (each poll thread pinned to one processor, about 5% more requests per second with kept-alive connections), and size the work buffer of a streamed answer by the stream** (2026-11-16 – mobius1qwe)
  Each tuning was measured on the same bench before it stayed. PhaseTimes asks the module, through TRALRequest.TimePhases, to note HandlerStartTick and HandlerEndTick; off, nothing is read. CPUAffinity is off by default and does nothing where the system cannot pin a thread (macOS). TRALResponse.Send, TRALResponseStream.SendStream and the delivery of a body to OnReceiveData allocated 64 KB for every copy: RALWorkBufferSize gives what is left of the stream up to 64 KB (1 KB body: 2.8 us to 0.3 us per copy, 12 threads). TCP_DEFER_ACCEPT and a per-thread buffer pool measured no gain and were left out.

- **Add RALModuleHypermediaPackage: TRALHypermediaPlugin sends the JSON a route answers as HAL, JSON:API or an HTML page (a Mustache template or a page made from the data) when the Accept header asks, with the links listed for each resource, leaving plain JSON and errors as the handler answered them** (2026-11-16 – mobius1qwe)

- **Add RALModuleStatefulPackage: TRALStatefulModule answers the routes of a TRALStatefulResource class on an instance shared by every request, one per user session (a cookie, with expiry and a session limit) or one per request, running the calls to one instance one at a time so its fields keep state without locks** (2026-11-16 – mobius1qwe)

- **Add RALHostingTaskPackage: TRALTask runs work in the background on a pool every task shares, reports OnComplete, OnError or OnCancel (on the main thread with SynchronizeEvents), hands its Output to the task in Next, can be cancelled, and is waited for alone or in groups (WaitFor, WaitAll, WaitAny); anonymous work through FromProc and ContinueWith where the compiler has it** (2026-11-16 – mobius1qwe)

- **Add RALPluginFeatureFlagsPackage: TRALFeatureFlags turns features on or off without a new build, for everyone, for a share of the users that stays the same for each user, for listed users or roles, or between two dates, from the Object Inspector and from the external configuration read again when its file changes; routes listed in a flag answer 404 while it is off, and IsEnabled asks in code** (2026-11-16 – mobius1qwe)

- **Add RALModuleEventBusPackage: TRALEventBus lets parts of an application publish events on topics and others subscribe with the MQTT wildcards, delivered in the publisher's thread or on a pool of threads that keeps each subscriber's order, with subscriptions in the Object Inspector and anonymous handlers where the compiler has them; RALModuleEventBusMQTTPackage bridges the bus and an MQTT client both ways without loops** (2026-11-14 – mobius1qwe)

- **Add chat channels for REST gateways (TRALChatGateway: Evolution API, WPPConnect Server and Z-API profiles or any JSON gateway mapped in the Object Inspector, webhook checked by HMAC, secret header or address list), Discord (interactions signed with Ed25519, gateway, REST v10), Slack (Events API and Socket Mode with the v0 signature, Block Kit, files) and Microsoft Teams (Bot Framework protocol without an SDK, JWT checked against the published keys), conversations in steps built in the Object Inspector (TRALChatFlow) and the bot's sessions in a database table (RALModuleChatDBPackage)** (2026-11-13 – mobius1qwe)

- **Add RALHostingContainerPackage: TRALServiceContainer lists in the Object Inspector which class gives each service, by name or by interface, and how long an instance lives (one for the program, one per request that goes away when the request ends, or one each time); TRALService is the base of a service, RALRegisterService makes a class known, and fields marked [Inject] are filled where the compiler has the RTTI for it** (2026-11-13 – mobius1qwe)

- **Add the Telegram channel (RALModuleChatTelegramPackage): TRALChatTelegram connects TRALChatBot to a Telegram bot by webhook with the secret token checked or by long polling, sends text with formatting, photos, documents, audio, video, location, contacts, polls and inline or reply keyboards, edits and erases messages, answers button presses, downloads received files only from Telegram's servers, and respects Telegram's rate limits and retry_after; IDE verbs test the token and set up the webhook** (2026-11-13 – mobius1qwe)

- **Add OpenPGP to RALModuleMailPackage: TRALOpenPGP signs, encrypts, verifies and decrypts PGP/MIME messages and data with RSA, Ed25519 and Curve25519 keys that GnuPG imports and makes, with a keyring that reads armored or binary keys, passphrase-protected secret keys and key generation** (2026-11-13 – mobius1qwe)

- **Add RALModuleChatPackage, the base for chat bots: TRALChatBot answers messages and commands from any channel with one message model (text with formatting, media, buttons, lists, location) that degrades to what each channel supports, TRALChatWebhookModule receives the platforms' webhooks with signature checks, replay window and deduplication and answers at once while the bot works on a thread pool in order per conversation, and the outgoing queue respects each platform's rate limits and Retry-After; conversation state survives a restart through a journal file** (2026-11-13 – mobius1qwe)

- **Add mailbox serving and S/MIME to RALModuleMailPackage: TRALMailStore keeps mailboxes per user on disk with UIDs and flags that survive a restart, TRALPOP3Server and TRALIMAPServer (IMAP4rev2 and rev1, IDLE, MOVE, UIDPLUS) serve them over TLS with logins checked by the server's authentication plugins, and TRALSMIME signs, encrypts, verifies and decrypts S/MIME 4.0 messages (RSA, AES-CBC and AES-GCM, certificates from PEM or PFX files)** (2026-11-13 – mobius1qwe)

- **Add mailbox reading and the checking of received mail to RALModuleMailPackage: TRALIMAPClient (IMAP4rev2 and rev1, folders, search, flags, copy, move, append, IDLE for new messages) and TRALPOP3Client read a mailbox over TLS with SCRAM, XOAUTH2 or a password, TRALDNSResolver queries DNS over UDP and TCP with a cache, and TRALMailVerifier checks SPF, DKIM and DMARC and writes the Authentication-Results header for TRALSMTPServer** (2026-11-13 – mobius1qwe)

- **Add e-mail (RALModuleMailPackage): TRALMailMessage writes and reads MIME messages as streams, TRALSMTPClient sends over SMTP with STARTTLS or implicit TLS, SCRAM, XOAUTH2 and OAUTHBEARER in two round trips (pipelining and BDAT), TRALMailQueue sends in the background from a spool folder with per-recipient retries, TRALDKIMSigner and TRALDKIMVerifier sign and check DKIM (RSA and Ed25519), and TRALSMTPServer receives mail on ports 25, 587 and 465 with logins checked by the server's authentication plugins** (2026-11-12 – mobius1qwe)

- **Add two server engines on third-party event loops: XSocketRAL (Delphi 11 and later) serves and calls HTTP on Delphi-Cross-Socket with TLS, live streams and handlers on a worker pool or, with ExecuteInIOThread, on the IO threads; the Lazarus package advancedhttpral (FPC 3.3 and later, experimental) serves on AdvancedHTTPServer** (2026-11-12 – mobius1qwe)

- **Add zero-copy file answers to the Sagui engine: a file TRALWebModule serves (or any TRALFileStream answer) now goes from the disk to the socket through libmicrohttpd's sendfile, with Range and ETag unchanged; a 2 GB file costs the server about 40 times less CPU** (2026-11-12 – mobius1qwe)

- **Add the NgHttp2 engine (NgHttp2RAL): TRALNgHttp2Server serves HTTP/2 over TLS (ALPN h2) and h2c with live streams, trailers and the nghttp2 limits against rapid reset and CONTINUATION floods, and the NgHttp2 client engine speaks HTTP/2 sharing one connection between TRALClients** (2026-11-12 – mobius1qwe)

- **Add Protocol Buffers and gRPC: RALModuleProtobufPackage reads proto2, proto3 and edition 2023 files and the new ralprotoc tool writes a Pascal unit per .proto (a class per message without RTTI, open enums, oneof, maps, unknown fields kept, the proto3 JSON mapping and the well-known types); RALModuleGrpcPackage answers gRPC-Web and gRPC-Web text on every engine and native gRPC over HTTP/2 (TRALGrpcModule, generated service bases and clients, TRALGrpcClient), and TRALResponse gains AddTrailer for HTTP/2 trailers** (2026-11-12 – mobius1qwe)

- **Add RALHostingJobQueuePackage: TRALJobQueue runs background jobs that survive a restart, with worker threads, new attempts with a growing wait (RetryAfter for a server's own wait, GiveUp for a permanent error), dead jobs to read, requeue or purge, and leases renewed while a job runs, so a killed process loses no job (delivery at least once); jobs kept in memory or in a spool folder several processes can share (TRALJobFileStore), and RALHostingJobQueueDBPackage keeps them in a database table through a TRALDBModule (TRALJobDBStore) for several machines** (2026-11-12 – mobius1qwe)

- **Fix the CSRF token of a TRALViewModule page whose handler opens or renews the session: Session[] now returns the session opened, renewed or ended in the same request, and the view's own data is built after OnGetContext** (2026-11-11 – mobius1qwe)

- **Add server-side pages to RALModuleWebPackage: TRALViewModule (routes that render a template, HTMX fragments without the layout, TRALHtmx for the HX-* headers), web sessions kept in memory, in a shared TRALKeyValueStore or in a signed and ciphered cookie (RegenerateSession, EndSession), TRALCSRFPlugin, TRALHtmlSanitizer, User-Agent reading and TRALUploadScanPlugin with TRALClamAVScanner; the package now requires RALNetPackage** (2026-11-11 – mobius1qwe)

- **Add RALModuleWebSocketPackage: WebSocket routes with a hub of connections, users and groups, TRALWebSocketClient, and TRALHubModule with its JSON calls and events, the ralhub.js browser client and an MQTT backplane (RALModuleWebSocketMQTTPackage)** (2026-11-11 – mobius1qwe)

- **Add WebSocket upgrades to the server core and to the Indy, fpHTTP and mORMot2 (smThreads, smAsync) engines, with the RFC 6455 frames, fragments, UTF-8 checks and permessage-deflate of TRALWSCodec** (2026-11-11 – mobius1qwe)
  A 101 answer hands the connection to a TRALUpgradeHandler after the whole pipeline ran (plugins, authentication); the request is finished at once, so an upgraded connection holds no concurrency slot. TRALServer.SupportsWebSocket says which engines can; a WebSocket route on any other keeps the server from starting. The fpHTTP engine also waits for the accept loop of fcl-web before it takes a new Port, which raised "Operation not allowed while server is active" right after a stop.

- **Add RALModuleMCPDBPackage: TRALMCPDBTools publishes MCP tools that each run one fixed SQL statement with declared parameters over a TRALDBModule** (2026-11-10 – mobius1qwe)

- **Add TRALDBCrudModule: REST resources over tables with SQL generated from the database catalog, URL filters (simple and RQL), paging, ETag/If-Match, roles and tenants by column, schema or database** (2026-11-10 – mobius1qwe)

- **Add the stdio transport to TRALMCPClient: it starts the MCP server as a child process (Command, Arguments) on FPC and on Delphi for Windows** (2026-11-10 – mobius1qwe)

- **Add the MCP package (Model Context Protocol, revision 2026-07-28): TRALMCPServer with tools, resources, prompts, input requests and tasks over Streamable HTTP or stdio, and TRALMCPClient** (2026-11-10 – mobius1qwe)
  TRALServerOAuth2 gains ResourceMetadata, sent as resource_metadata in its Bearer challenges (RFC 9728). The package groups also list RALCryptoCurvesPackage.

- **Add RALCryptoCurvesPackage: X25519, Ed25519, HKDF and AES-GCM in pure Pascal, checked against the RFC vectors** (2026-11-10 – mobius1qwe)

- **Add the JSON-RPC 2.0 package: TRALJSONRPCModule, TRALJSONRPCClient and a dispatcher any transport can use** (2026-11-10 – mobius1qwe)
  Batches, notifications, declared parameters checked before the handler, and the public methods of an object exposed by extended RTTI on Delphi 2010 and later.

- **Add Mustache templates to the Web module: TRALMustacheEngine with layouts, partials, inheritance and filters, datasets rendered record by record, and HTML, attribute, JavaScript and URL escaping** (2026-11-10 – mobius1qwe)

- **Add hosting: run a server as a Windows service or systemd daemon, FastCGI, ISAPI and Apache module engines, an in-memory engine for tests, layered configuration and a job scheduler** (2026-11-06 – mobius1qwe)
  RALHostingPackage (src/hosting): TRALServiceHost installs, starts and stops the
  same executable as a Windows service (the SCM API, no SvcMgr) or a systemd
  Type=notify daemon (READY, STOPPING, WATCHDOG; SIGTERM stops through Shutdown,
  SIGHUP fires OnReload), or runs it in a console. TRALSystemLog writes to syslog
  (the journal under systemd) or the Event Log, and can take a TRALLogPlugin's
  lines. TRALConfig layers defaults, a JSON, INI or .env file, RAL_ environment
  variables and --Key=value arguments, binds them to published properties and
  reloads only the keys marked reloadable. TRALScheduler runs jobs by cron
  expression (5 or 6 fields, lists, ranges, steps, names, aliases) or interval,
  without overlap, and stops with the server, waiting for running jobs.
  New engines: FastCGIRAL, a FastCGI 1.0 responder of its own on RALSocket for
  nginx and Apache (kept connections, live streams, ABORT_REQUEST, GET_VALUES);
  WebBrokerRAL, an ISAPI extension or Apache 2.4 module on Delphi (WebBroker) and
  an Apache 2.4 module on Lazarus (custapache24), active from load to unload;
  InProcRAL, TRALInProcServer and the InProc client engine, which hand
  inproc://name requests through the whole pipeline without a socket.
  Errors of these units are ERALException with codes 6400-6407, in the three
  languages.

- **feat: Ajustes de CGI, correções de graceful shutdown e merge do último PR** (2026-11-06 – mobius1qwe)

- **Merge pull request #132 from FernandoBanhos/2.0** (2026-11-06 – Mobius One)
  novas implementacoes

- **- implementado RALJSON nativo - implementado RALBSON nativo, com conversor pra RALJSON - reimplementado RALOpenSSL - novo RALExceptions com error code, implemetado em RALErrorCodes - exceptions convertidas para ERALExceptions** (2026-11-06 – Fernando Castelano Banhos)

- **Add objects in the body: a serializer, formatters by Accept, routes that take a validated class, a typed client, controllers by attributes and OpenAPI import** (2026-11-05 – mobius1qwe)
  - RALModuleObjectsPackage: TRALObjectJSON turns published properties into JSON and
  back on every compiler (nested objects, collections, TStrings, streams, datasets,
  registered lists, sets, dates, five naming conventions, converters); formatters
  by Content-Type and Accept (JSON, forms, CSV, YAML, q values, 406, 415).
  - Routes with BodyClass and OnReplyObject (Server.CreateObjectRoute) get the body
  read into the class and checked by ValidationRules: 422 problem+json with the
  errors of each field, 400 for a body that cannot be read. RALAnswerObject answers
  in the format Accept asks; TRALObjectClient calls APIs with objects.
  - Swagger documents BodyClass and ResponseClass in components/schemas with the
  rules as constraints, and serves swagger.yaml.
  - Delphi 2010 and later: attributes ([JSONName], [JSONIgnore], [Required],
  [MaxLength], [Range], [Pattern], [Email]), records, nullables and generic lists
  (RALObjectRTTI); RALModuleControllersPackage turns classes with [Path], [GET],
  [POST]... into routes, and TRALRestProxy makes a client from an interface.
  - tools/ralopenapi writes TRALObject classes and a client from an OpenAPI 3 document.

- **- implementacao de uma classe propria para JSON e BSON - novas funcoes implentadas para RALOpenSSL (nova funcionalidade em breve)** (2026-11-05 – Fernando Castelano Banhos)

- **Add roles and policies per route, OpenID Connect login, JWT revocation and key rotation, password hashing and TOTP** (2026-11-05 – mobius1qwe)
  - Every authenticator fills ARequest.Identity (name, roles, claims): Basic and
  Digest through OnGetRoles, JWT and OAuth2 from RolesClaim. Routes and groups
  ask Roles (any, or all with RequireAllRoles) or a named Policy, judged by the
  new TRALAuthorizationPlugin (roles, claim values, scopes, OnEvaluate); a
  missing role or a failed policy answers 403.
  - TRALServerJWTAuth: Keys (kid, HS secrets or RS/ES PEM keys, NotBefore,
  Retired) to rotate keys without logging anybody out, PublishJWKS, and
  RevocationStore with Revoke and RevokeAllFor, shared with TRALServerOAuth2.
  - RALOIDC: TRALOIDCLogin logs users in through Google, Microsoft Entra ID,
  Keycloak, Auth0, Okta or any OpenID Connect issuer (authorization code with
  PKCE, nonce, id_token checked against the issuer's JWK set) and issues the
  application's own token; TRALClientOIDCAuth runs the device flow and the
  browser flow on desktop programs.
  - RALCryptoPasswordPackage: Argon2id (default), bcrypt, scrypt and PBKDF2 in
  pure Pascal, PHC strings, RALPasswordVerify and RALPasswordNeedsRehash,
  TRALPasswordHasher and TRALPasswordList (TRALServerBasicAuth.Passwords).
  - Core crypto: BLAKE2b, Blowfish, Salsa20 and HOTP/TOTP (RALOTP) with base32
  secrets and the otpauth URI of authenticator apps.

- **Add TRALBalancer, a load balancer with its own listener (HTTP and TCP modes), an NGINX-style configuration with reload, TLS session resumption and a certificate per SNI name, and SCRAM in the core crypto** (2026-11-04 – mobius1qwe)
  - TRALBalancer (RALModuleProxyPackage, which now requires RALNetPackage): HTTP mode
  reads only the request head (RFC 9112 strict: request smuggling refused with 400,
  oversized heads 431), streams bodies both ways with back pressure (chunked passed
  through), keeps backend connections, ends TLS with a certificate per SNI name,
  tunnels WebSocket, runs the server's validate plugins, retries idempotent requests
  without a body on the next server (502/503/504), access log in combined or JSON
  format, statistics in JSON and Prometheus, Reload while running. TCP mode passes
  bytes with half-close and routes TLS it never opens by the SNI name.
  - RALProxyConfig: TRALProxyConfig reads a subset of the NGINX syntax (http, stream,
  upstream, server, location, proxy_pass, TLS, timeouts, include), refusing unknown
  directives with file, line and column; TRALProxyHost starts it and reloads another
  one without closing open connections.
  - RALModuleProxyDsgn: the registration moves to a design package, with the verbs
  "Test servers" (TRALUpstream.TestServers) and "Test port" (TRALBalancer.TestPort).
  - RALTLS: client session resumption (RALTLSSessions, TRALSocketSSL.ResumeSession, on by
  default, used by the MQTT client), several certificates on one listener chosen by SNI
  (AddCertificate, StrictServerName), RALTLSPeekClientHello/RALTLSPeekServerName, a
  non-blocking client handshake; with OpenSSL 3 a peer that closes without close_notify
  is a close again, as with 1.1.1.
  - RALSocket: Peek, ConnectStart/PendingError, and on Windows no SYN retry to a loopback
  address (a closed local port failed only after ~2 s). TRALSocketLoop: PollEvents,
  Returned, Attach and a per-thread Context for the owner.
  - RALSCRAM (PascalRAL): SCRAM-SHA-1/256/512 on both sides, HMAC and PBKDF2, checked
  against the RFC 5802 and 7677 vectors; the MQTT authenticators use it.

- **Add a reverse proxy with load balancing (TRALUpstream, TRALProxyModule) and TRALForwardedPlugin for servers behind a proxy** (2026-11-02 – mobius1qwe)
  - RALPluginForwardedPackage: TRALForwardedPlugin puts the client's address,
  scheme and host from Forwarded (RFC 7239) or X-Forwarded-For/-Proto/-Host in
  the request when the peer is in TrustedProxies (addresses, IPv4/IPv6
  networks, 'loopback', 'private'). The chain is read from the right, past the
  trusted proxies, so a forged entry from the client is not believed; the
  headers of an untrusted peer are taken out. It runs before every plugin, so
  IP lists, brute force, rate limit and log see the real client.
  - RALModuleProxyPackage: TRALUpstream picks a server by smooth weighted round
  robin, least connections, IP hash, consistent hash (path, header or cookie;
  a server that leaves moves only its own keys) or two random choices, with
  backup servers, MaxConnections, sticky cookie, passive failure counting and
  an active health check, and keeps per-server statistics (JSON and
  Prometheus). TRALProxyModule passes the requests a rule matches (path, host,
  StripPrefix) to it from any TRALServer, with the server's plugins in front:
  hop-by-hop headers stay on their hop, X-Forwarded-* and Via are added, the
  answer is relayed in pieces with constant memory, a redirect goes back as it
  came, Set-Cookie lines pass whole, and an idempotent request that reached no
  server goes to the next one.
  - TRALClient: KeepCookies (off for a client that speaks for many users),
  Execute for any method with OnReceiveData, MaxRedirects 0 now hands the 3xx
  back on every engine instead of failing, the head of an answer read in pieces
  carries its headers and cookies at the first piece, and
  Params.SetCookieLines keeps each Set-Cookie line with its attributes.
  - HTTP_GatewayTimeout (504) in RALConsts.

- **Add TRALSocketLoop: the server event loop of RALNetPackage, now running the MQTT broker** (2026-11-01 – mobius1qwe)
  RALSocketLoop holds what a server on RAL's own sockets needs besides its
  protocol: a thread that accepts on the owner's listeners, N poll threads that
  each own a slice of the connections (a new one goes to the least busy, a
  datagram to itself wakes a thread), and a timer. The protocol descends from
  TRALSocketLoopConnection and answers in Serve, HandleError, FlushOutput,
  HasOutput and Stopping. The MQTT broker is its first owner, with the same
  behaviour and the same throughput as with its own threads.

- **Add RALNetPackage: RAL's own sockets, TLS and DTLS, WebSocket and proxy, now shared beyond MQTT** (2026-11-01 – mobius1qwe)
  The socket, TLS, WebSocket and proxy units that came with MQTT moved to src/net
  under general names, so e-mail, a balancer and WebSocket clients can use them:
  RALSocket (TRALSocket, TRALChannel, TRALSocketChannel, TRALLayerChannel,
  RALPoll, RALResolve, RALSocketNow), RALTLS (TRALSocketSSL, TRALTLSContext,
  TRALTLSChannel, TRALDTLSSession), RALWebSocket (TRALWebSocketChannel, with a
  Protocol property for the subprotocol) and RALSocketProxy (TRALSocketProxy).
  They know nothing of MQTT and raise ERALSocketError, ERALTLSError and
  ERALWebSocketError (with the close code the failure calls for).
  RALModuleMQTTPackage requires RALNetPackage. TRALMQTTSSL and TRALMQTTProxy keep
  their names as subclasses, and published values (mtv12, mpkHTTP) keep theirs,
  so MQTT forms load as before; the broker still answers a broken WebSocket frame
  with the matching DISCONNECT reason.

- **Add operation plugins: access log, trace context, metrics, health checks, rate limit, HTTPS redirect, maintenance, method override, response cache, problem details and client retry** (2026-11-01 – mobius1qwe)
  - RALPluginObservabilityPackage: TRALLogPlugin (common, combined and JSON lines,
  file rotation, redacted headers), TRALTracePlugin (W3C traceparent, traceresponse,
  OTLP/HTTP JSON export; a TRALClient called from a handler carries the trace on),
  TRALMetricsPlugin (Prometheus text at /metrics, by method, route pattern and
  status) and TRALHealthPlugin (/health/live and /health/ready with checks).
  - RALPluginTrafficPackage: TRALRateLimitPlugin (fixed window, sliding window and
  token bucket; per IP, user, header or route; per-path rules; 429 with
  Retry-After and the RateLimit headers), TRALHttpsRedirectPlugin (301/308,
  X-Forwarded-Proto, HSTS), TRALMaintenancePlugin (503 with allowed IPs and paths)
  and TRALMethodOverridePlugin (X-HTTP-Method-Override or _method on POST).
  - RALPluginCachePackage: TRALResponseCachePlugin keeps GET/HEAD answers of the
  chosen routes for a TTL, never for requests with credentials unless asked, and
  gives answers a strong ETag with 304 for If-None-Match.
  - TRALMemoryStore and TRALFileStore: key/value stores with expiry and atomic
  increments, shared by plugins; the file store serves several processes.
  - TRALServer.ErrorFormat := efProblemJSON answers the errors RAL builds as RFC
  9457 JSON with the trace id; ExceptionMap gives an exception class its status;
  DeveloperMode shows the exception to DeveloperIPs only. AResponse.AnswerError
  and AnswerProblem answer the same way from a handler.
  - TRALClient.Retry (status list, transport errors, constant, linear or
  exponential waits with jitter, Retry-After; idempotent methods unless told
  otherwise) and TRALClient.CircuitBreaker (rteCircuitOpen per host and port).
  - The request now knows StartTick, ResponseStatus, BytesSent and TraceId when it
  finishes; TRALResponse.AddWireHandler runs once before the body goes out.
  - The fpHTTP server filed the headers fcl-web knows by name (User-Agent, Referer,
  Host) only after ValidateRequest, so validating plugins did not see them; they
  come first now, as on every engine.

- **Add typed and constrained route params, route groups, a route tree, QUERY, API versions, PathBase and RAL's own regular expressions** (2026-11-01 – mobius1qwe)
  - A path param with a type or constraints (:id<int:range(1,9)>, MinValue,
  MaxValue, MinLength, MaxLength, Values, Pattern) is checked when the route is
  matched: a value it refuses makes the route not match. Optional params (:b?)
  and a wildcard (*rest) are new in the route text.
  - RALRegex: regular expressions with the RE2 syntax and linear time (lazy DFA,
  Pike VM), the same on Delphi and FPC; no backreferences or lookaround.
  - From 16 routes the lookup walks a tree of the segments, with the same choice as
  before; the request path is split once per request.
  - Route groups (RouteGroups) with a path prefix, SkipAuthMethods, Versions and
  OnBeforeExecute/OnAfterExecute; routes get the same events. A plugin can be
  limited to paths with IncludePaths/ExcludePaths.
  - The QUERY method on the server and on the Indy, fpHTTP, mORMot2, netHTTP,
  OkHttp, MsQuic and Kwik clients (TRALClient.Query, SupportsMethod).
  - TRALServer.ApiVersioning (path, header, query or media type; ARequest.ApiVersion;
  Sunset headers) and TRALServer.PathBase for a server behind a proxy subpath.
  - RALRoutesAnon: Server.Get('/ping', procedure ...) where the compiler has
  anonymous methods.
  - A route that repeated a param name (/:id/:id) raised EListError when set, and
  the Swagger tags list held an object never created without PostmanTag; both
  are corrected. Swagger leaves QUERY out (OpenAPI 3.1) and tags routes by group.

- **Add capability symbols for anonymous methods, attributes, extended RTTI, TVirtualInterface and generics** (2026-11-01 – mobius1qwe)
  PascalRAL.inc now says what the language and RTL of each compiler offer
  (RALHasAnonMethods, RALHasAttributes, RALHasExtRTTI, RALHasVirtualInterface,
  RALHasGenerics), measured on Delphi XE2, 10, 10.4 and 13 and on FPC 3.2.2, 3.2.3 and
  3.3.1. Optional sugar units sit under them and compile empty elsewhere. The tool
  .agents/tools/capabilities prints the symbols and exercises each one.

- **Add MQTT: client and broker for MQTT 3.1.1 and 5.0, MQTT-SN client and gateway, and a REST bridge** (2026-10-27 – mobius1qwe)
  New packages RALModuleMQTTPackage, RALModuleMQTTDsgn and the optional
  RALModuleMQTTDBPackage (src/modules/mqtt).
  - TRALMQTTClient connects over TCP, TLS, WebSocket and HTTP or SOCKS5 proxies, keeps
  its session across reconnections and program restarts, and signs in with a password,
  SCRAM, a JWT or OAuth2 token, a self-signed JWT or an Azure SAS.
  - TRALMQTTBroker is a TRALServer: the server's plugins and authenticators judge MQTT
  logins. Retained messages, wills, shared subscriptions, permissions, $SYS topics and a
  journal that keeps sessions and queues across restarts.
  - TRALMQTTSNClient and TRALMQTTSNGateway speak MQTT-SN 1.2 and the 2.0 draft over UDP
  and DTLS; MQTT-SN clients become sessions of the RAL broker.
  - TRALMQTTRestModule publishes to the broker and reads it over HTTP.
  - TRALMQTTDataSetLink shows the messages a client receives in any dataset.
  - Actions to connect, disconnect and publish, and the IDE verbs "Test connection"
  and "Test ports".

- **Add response streaming: Send, Server-Sent Events, Detach and reading answers in pieces on the client** (2026-10-26 – mobius1qwe)
  Server: the first Send (or SendEvent, BeginStream) sends status and headers and
  the body goes out in pieces while the handler runs; Detach keeps the stream open
  for other threads, with SSE pings every StreamKeepAlive. Live on fpHTTP, Indy,
  Sagui, CGI (Lazarus) and Synopse smThreads with a mORMot2 that has
  BeginChunkedResponse (.agents/MORMOT2_PR_STREAMING.md); other engines send the
  pieces together at the end. Routes take Streaming, which Swagger and Postman
  show as text/event-stream. TRALConcurrencyPlugin.MaxStreams caps open streams,
  and TRALCompressPlugin.CompressStreams (off by default) compresses them with
  gzip or deflate flushed per piece.
  Client: OnReceiveData and OnServerEvent (and Get/Post overloads taking one)
  receive a 2xx answer as it arrives on Indy, fpHTTP and mORMot2, decoded piece by
  piece; KeepStreamBody keeps the body, ACancel ends the call with rteCancelled,
  and a call that handed a piece over is never sent again. netHTTP, OkHttp and the
  QUIC engines hand the body over at the end.
  Also: TRALClient no longer builds an empty URL when BaseURL gets fewer lines
  after a failover moved the index.

- **Add stored procedures by name, AutoCommit and client-side transactions to DBWare** (2026-10-25 – mobius1qwe)
  TRALDBModule.ProcOptions opens one route, proc/:name, that finds the procedure in
  the database catalog (Firebird, PostgreSQL, MySQL) and calls it with the right
  syntax; any HTTP client posts JSON and gets the rows in the storage its Accept
  names, several datasets as multipart/mixed. Filter, Schemas and OnValidateProc
  narrow it. TRALDBModule.AutoCommit off makes a request all or nothing, and
  TRALDBConnection.StartTransaction/Commit sends queued operations as one request.
  The memtables gain StoredProcName, ExecProc, NextRecordSet and ResultSets, and the
  connection ExecProcRemote. The DBWare envelope is now version 2 (param directions,
  outputs, several result sets); version 1 is still read and answered.
  LibLocation keeps an absolute path as it is.

- **feat: Reforma dos agentes, adição de skills para otimizar consumo de tokens feat: Ajuste dos ícones e arquivos de recurso para versão 2.0** (2026-10-13 – mobius1qwe)

- **feat: Módulo SOAP e funções de XML** (2026-10-12 – mobius1qwe)

- **feat: RALConcurrency para controlar consumo de CPU otimizando processamento de requisições feat: Ícones dos plugins fix: Ajustes diversos de performance no pacote** (2026-10-06 – mobius1qwe)

- **feat: adição de métodos funcionais para facilitar AllowedMethods e SkipAuthMethods** (2026-10-04 – mobius1qwe)

- **Add an index page, HEAD and the file route's documentation to the WebModule** (2026-10-04 – tempraturbo)
  - TRALWebModule.IndexFile, index.html by default, answers the Domain's own
  URL. Without that file in the root, '/' is the server's status page, as
  before.
  - The file route allows HEAD, which a client uses to learn the size or the
  date of a file without downloading it.
  - GetListRoutes lists the file route, with the Domain, while DocumentRoot
  serves something, so the Swagger and Postman exporters document it.

- **Add HTTP caching, byte ranges and files streamed from disk to the WebModule** (2026-10-04 – tempraturbo)
  Every file the WebModule serves carries an ETag (strong for the file's own
  bytes, weak and named after the coding for compressed ones) and a
  Last-Modified; If-None-Match and If-Modified-Since are answered 304 without
  opening the file. A single byte range is answered 206 with Content-Range,
  If-Range is honoured, a range past the end gets 416, and Accept-Ranges and
  Vary: Accept-Encoding say what a client may ask for.
  New published properties on TRALWebModule: CacheControl (one line per
  extension, empty sends none), ServePrecompressed (x.css.br or x.css.gz beside
  x.css goes out as it is, off by default), MaxFileSize and FileCacheTime (0 by
  default: no limit, and the disk asked on every request).
  A file goes out as a TRALFileStream, read from the disk as it is sent; on
  mORMot2 a file of 2 MB or more is handed over by name, and RAL answers the
  Range itself on every engine. The path a URL leads to is worked out once per
  request (TRALRequest.RouteData) and remembered; whether the file is there, its
  size and its date take one system call (RALFileInfo). Sessions sit in 16 lists
  with a lock each.
  Also new: TRALFileStream and TRALBufferStream (RALStream),
  RALIsCompressedMediaType (RALMIMETypes), TRALResponse.ContentEncoded for a body
  coded already, and the 206, 304 and 416 status constants.

- **Add TRALRequest.Route and OutputParams on routes** (2026-10-03 – tempraturbo)
  TRALRequest.Route is the route answering the request, filled by
  ProcessCommands - so by every engine - before OnRequest, and nil when none
  answers. It is declared TCollectionItem and read as
  TRALBaseRoute(ARequest.Route), because RALRoutes uses RALRequest. With it a
  handler reads InputParams in the order the route declares, which the
  params, kept in the order they arrived, do not carry - what RDW's
  DWServerEvents gave by declaring the params of each event.
  TRALBaseRoute.OutputParams is what a route answers with, in order, beside
  InputParams. Copied by Assign, published, and written to a form only when it
  has items, so a form saved by this version still opens in one without the
  property. Swagger and Postman document the inputs only.

- **Add opt-in PBKDF2 key derivation for the AES body cipher** (2026-10-03 – tempraturbo)
  RALCriptoKeyDerivation := rkdPBKDF2 derives the AES key with
  PBKDF2-HMAC-SHA256 (RALPBKDF2SHA256, RFC 8018; 100 000 rounds, salt
  'ral-kdf') instead of using the key's UTF-8 bytes padded with zeros. A short
  key keeps working, but each guess at it costs 100 000 HMACs instead of one
  AES block.
  It is process-wide and off by default, so the wire is unchanged; once on,
  both ends need it, or every body fails its MAC. The last 16 derived keys are
  kept, so only the first message with a key pays for the rounds.
  KeyExpansion no longer pads from one past the end of a key as long as the
  AES size - every derived key is one - which range checks refused.

- **Add the MsQuic server and client on Android** (2026-10-02 – tempraturbo)
  The MsQuic engine runs on Android 9 and later, server and client, in both
  ABIs (arm64-v8a and armeabi-v7a), with the msquic 2.6.1 OpenSSL libraries
  published in the external branch. Verified on a handset: the functional
  program with both ends on the device, a Windows client against the
  device's server over Wi-Fi, and a public CA chain validated through the
  Android store.
  - QUIC_SETTINGS and QUIC_ADDR keep their explicit padding but are no longer
  packed: ARM32 reads 8-byte fields with instructions that fault on an
  unaligned location. The unit pins {$ALIGN 8} / {$PACKRECORDS C} itself.
  - Outside Windows the client asks for USE_TLS_BUILTIN_CERTIFICATE_VALIDATION:
  msquic's POSIX platform check is a stub that refuses every certificate
  and reports SUCCESS under DEFER, so OpenSSL checks the chain and the
  host name instead.
  - On Android the system CA store is gathered into one PEM in the cache
  folder, since OpenSSL 3 cannot look up its old MD5-hashed file names.
  - TRALMsQuicClientHTTP.DefaultCaFile replaces the platform store.
  - MsQuicRAL.dproj lists Android and Android64 again, and
  src/engine/msquic/README.md is the guide for deploying the library.
  Android 9 (API 28) is the floor: the library build needs glob(), and the
  symbol versions that come with it make the dynamic linker refuse the .so
  below that. Kwik stays for Android 8.

- **feat: Função de detectar o IP em que o servidor RAL está rodando fix: Correção de MIMEtypes para Apple** (2026-09-29 – mobius1qwe)

- **feat: plugin de certificado autoassinado para todos os motores com renovação automática** (2026-09-28 – mobius1qwe)

- **feat: ajuste de ícone MsQuicServer para Delphi e Lazarus fix: correção de instalação de brotlicompress no Delphi** (2026-09-28 – mobius1qwe)

- **feat: otimização interna de consumo de memória e fluxo de ciclo de vida do stream interno** (2026-09-27 – mobius1qwe)

- **feat: melhoria de desacoplamento e independência de módulos** (2026-09-26 – mobius1qwe)

- **primeira rodada de bugfix das implementações** (2026-09-26 – mobius1qwe)

- **feat: Refactor do núcleo do server para usar nova estrutura de plugins e módulos feat: Autenticação Digest e OAuth2** (2026-09-26 – mobius1qwe)

- **fix: padronização de código fix: padronização de units para UTF8 fix: correção de instalação XE2 e Seattle 10.0 fix: qualidade do gzip na compressão fix: padronização e correção de ISO8601 com timezone fix: correção de claim duplicado no AddClaim fix: correção de libbrotli static link feat: helper dbware para expor o objeto de conexão** (2026-09-25 – mobius1qwe)

- **Add TRALClientInfo.ConnectionID to tell requests apart by connection** (2026-09-22 – tempraturbo)
  Every server engine now reports which connection carried each request,
  so a server can count requests against connections and see whether a
  client is multiplexing. Zero means the engine cannot tell (CGI, UniGUI).
  Under http.sys the id comes from the peer's address and port:
  HTTP_REQUEST.ConnectionId is per stream under HTTP/2, and RawConnectionId
  is not filled on every Windows. On that engine ClientInfo.Port is now
  filled as well, where it used to be 0.

- **Add a Kwik QUIC client engine for Android** (2026-09-21 – tempraturbo)
  Android has no other way to speak QUIC on a stream of its own. Every official
  stack there is an HTTP client - OkHttp declares Protocol.HTTP_3 and implements
  nothing behind it, Cronet and HttpEngine expose HTTP/3 only - while this
  engine's frame wants a raw bidirectional stream. MsQuic would mean a
  libmsquic.so built with the NDK, a platform its own project does not claim and
  for which nobody publishes a binary. Kwik is QUIC in pure Java: four jars,
  646 KB, one set of files whatever the ABI.
  TRALKwikClientHTTP answers the same surface as TRALMsQuicClientHTTP -
  SupportsCertPin, SupportsSharedConnection and SupportsKeepAliveInterval all
  True, DefaultAlpn, the certificate judged by AcceptServerCert through a
  TJavaLocal, and a connection shared only among clients that judge alike, since
  a reused one has no handshake to judge at. MinKeepAliveInterval is 1000 because
  Kwik takes whole seconds, so the value read back is the value in effect. Off
  Android the class is still declared and registered and refuses at SendUrl, the
  shape RALOkHttpClient uses, so the name still reaches the EngineType editor.
  The wire format now lives in RALQuicFrame, in the runtime package, and the
  MsQuic client and server read it from there. Three copies of one format is how
  two ends stop agreeing: the frame is the contract between them, and a field
  changed in one copy fails silently - no compile error, just answers that never
  arrive. The two engines are wire compatible by construction now.
  What the platform costs: Android 8 / API 26, from java.time in Kwik's builder.
  agent15 reaches for XDH only on the X25519 branch, so secp256r1 - its default -
  keeps the floor off API 33. RAD Studio 12 dexes with D8/R8, so the Java 11
  bytecode of those jars goes through; the old dx could not have read it.
  Kwik is LGPL v3, the first dependency here carrying a relink clause.
  Compiled for Android ARM64 and ARM32, Win32, Win64, Linux64 and the Lazarus
  package. Not yet run against a server.

- **Add a QUIC engine (MsQuic) and a connection pool for TRALClient** (2026-09-20 – tempraturbo)
  The engine puts RAL's own length-prefixed frame straight onto QUIC streams, so
  it is not HTTP/3 and both ends have to be RAL - curl, a browser, a proxy or a
  CDN cannot read it. What the transport gives back is one stream per request, so
  a lost packet delays only its own request instead of the whole connection, and
  a one round-trip handshake where TCP with TLS 1.2 takes three. Measured against
  the mORMot2 engine across a 171 ms link: half the time to open a connection,
  and 100 to 200 devices served at 178-182 us of server CPU per request against
  246-292, over a third of the connections. On loopback and on a LAN HTTP/1.1
  stays ahead, which is the honest summary of when to reach for either.
  The server runs a single dispatch worker on purpose. One, two and four were all
  measured; one wins in every shape, so there is no property to raise it.
  MaxAckDelay stays at the protocol's own 25 ms, and KeepAliveInterval and
  Migration are the two settings worth exposing.
  TRALClient gained two things the engine needed and every engine profits from.
  Each thread now carries its own Request, because the way the client is used -
  fill Request, then call - cannot be made safe by locking when the caller holds
  the object across statements; the thread that built the client keeps the
  original instance, so no existing call site changes. And PoolConnection (off by
  default, with MaxIdle and IdleTimeout) keeps the engine object, and the socket
  it has open, between calls, keyed by destination. That one also settles a
  collapse any client called from more than one thread has always suffered, where
  every request built a connection and threw it away.
  TRALParam keeps a string param as a string and materialises a stream only when
  something asks for one; it used to build a TMemoryStream per param per request.
  RALTools grew RALAtomicInc/RALAtomicDec because AtomicIncrement is Delphi only
  and FPC has no 64-bit interlocked primitive on 32-bit CPUs.
  TRALClientHTTP.BeginSendUrl/EndSendUrl and TRALClient.BeginRequest/EndRequest
  are gone, along with SupportsPipelining: only one engine could ever honour them and
  nothing in the library called them.
  Packages for both IDEs, the palette glyph and the pasdoc file list come with
  it. The library itself - msquic.dll or libmsquic.so.2, the OpenSSL build - is
  only loaded by SetActive(True), so the component can sit on a form on a
  machine that has none of it installed.

- **Add OnValidateSQL to the FireDAC DAO, the hook TRALDBModule already had** (2026-09-17 – tempraturbo)
  The DAO route carries whatever SQL the client sends and hands it straight to the
  driver, so an authenticated caller can run anything the connection user is
  allowed to run. TRALDBModule has had OnValidateSQL since it faced the same
  problem; TRALFDConnection had no equivalent and nowhere to put one.
  CheckSQL mirrors the module's: unassigned means allow, and a False Allow raises
  emDBSQLRejected before the driver is touched. It runs once, over the text read
  from the request - OnReplyQuery built two queries from the same body and
  materialised the string twice, so now it reads once and both share it.

- **Fix the OkHttp hostname check refusing a pinned host after a network change** (2026-09-16 – tempraturbo)
  The engine waives hostname verification when a judge is installed, because with
  a pin the fingerprint is the identity and the name in the certificate is not
  consulted - the same latitude the other engines give their handler. That part
  was right; what it keyed on was not.
  The verifier asked for two things: a judge, AND a per-thread flag saying the
  judge had already approved. That flag is set inside checkServerTrusted, and on
  a RESUMED TLS session the trust manager is never called - the peer identity
  comes from the cached session, validated when that session was created. So the
  flag stayed false, the strict verifier ran, and it refused a host the
  certificate never named, which is the normal case for a pinned certificate.
  Reaching it takes nothing exotic: leave Wi-Fi, come back on mobile data, and
  the next call resumes onto a fresh connection. Measured on Android on
  2026-09-16, as SSLPeerUnverifiedException against a server whose certificate
  lists no address at all.
  Now only the presence of a judge decides, which is what the contract in
  src/engine/SSL.md says. The flag is gone: it promised a guarantee it could not
  give, and leaving it would invite the same mistake again.

- **Add an SSL/TLS manual for every engine, with the certificate commands** (2026-09-16 – tempraturbo)
  It sits next to HTTP2.md and completes it: h2 is only ever negotiated inside a
  TLS handshake, so a server that does not serve https never serves h2 either.
  One openssl command per job - make the certificate, read the fingerprint for
  SSL.Pins, export the .pfx that Windows asks for - and then one section per
  engine, because the four servers want the same three things in four shapes:
  Indy and fpHTTP take file names, Sagui takes the PEM text itself, smHttpSys
  takes none of them and binds the certificate with netsh, and mORMot2 depends on
  which TLS layer it ended up with. The client half covers SSL.Verify, SSL.Pins,
  OnValidateServerCert and SSL.Required, and what each engine needs installed.
  Two things in there cost real time and were written down nowhere. Indy offers
  TLS 1.0 alone by default (DEF_SSLVERSIONS), so a default Indy server and any
  current client never agree on a version - and what surfaces is 12175,
  ERROR_WINHTTP_SECURE_FAILURE, which reads like a certificate problem and is not
  one. And on Windows mORMot2 runs on SChannel, which wants a single .pfx in
  SSL.CertificateFile and ignores SSL.PrivateKeyFile entirely.
  Measured on loopback rather than read off the sources: a RAL server serving the
  certificate this page tells you to make, called by a RAL client, with the pin
  accepting it, a wrong pin refusing it, and the .pfx claim checked by pointing
  PrivateKeyFile at a file that does not exist.

- **Add HTTP/2 keep-alive to netHTTP; fix PoolCount and a number copied from mORMot2** (2026-09-16 – tempraturbo)
  KeepAliveInterval was an OkHttp-only property. It works on netHTTP now, and with
  the same mechanism rather than an imitation of it: WINHTTP_OPTION_HTTP2_KEEPALIVE
  on the WinHTTP session handle, which makes WinHTTP send the PING frames itself.
  Measured with a probe on all three handle types: the option exists on Windows 11
  24H2 (build 26100), only on the session handle, with a buffer of exactly 4 bytes,
  and it refuses anything under 5000 ms; on Windows 10 22H2 (build 19045) it does
  not exist at all. Where it is absent WinHttpSetOption returns False and leaves
  the session untouched - the request still goes out over HTTP/2, just without a
  ping - so nothing checks its result to raise.
  Two differences from OkHttp, both documented on the property: WinHTTP starts
  pinging after that interval of INACTIVITY while OkHttp pings every interval, and
  WinHTTP has that floor while OkHttp has none.
  The floor is therefore per engine, not global: MinKeepAliveInterval is a new
  class function, and the correction happens on ASSIGNMENT, in
  SetKeepAliveInterval. Correcting it inside the engine would leave the Object
  Inspector showing 3000 while the connection used 5000, which is worse than the
  limit. Changing EngineType re-applies it, because a value the previous engine
  could keep may be one the new one cannot.
  The interval also joins the netHTTP pool key. It is a session option, so without
  that two clients asking for different intervals would share a transport and the
  first to arrive would decide for both - the same trap the certificate policy is
  already in the key to avoid.
  The Object Inspector filter now reaches one level down. TRALNestedProperty asks
  the component by the DOTTED name, so one IsPropertyRelevant answers for both
  levels, and it is registered by the base SSL type - which makes it work for every
  engine without a line of design-time code in any of them. First use: the four SSL
  file properties disappear from the mORMot2 server under smHttpSys, where the
  certificate comes from the machine store through netsh and no .pem is ever read.
  TRALSaguiServer.PoolCount now refuses what the layer below cannot keep, as
  MaxConnections already did. It goes to sg_httpsrv_set_thr_pool_size, which takes
  a cuint: -1 did not mean "automatic" there, it meant 4294967295 threads asked of
  libmicrohttpd, and 0 meant a server with nobody to answer. Three samples in the
  examples repository carried exactly that -1 in a form file.
  The async server's "no ceiling" value is no longer copied. mORMot2 writes 7777777
  in its own constructor and exposes no constant for it, so the RAL reads what the
  constructor left instead of duplicating the literal - one source for the number,
  and no silent drift the day mORMot2 changes it.
  Finally, the three units touched by this and the previous commits now use
  RALWindows instead of MSWINDOWS, which is what the rest of the repository does;
  two of them gained the PascalRAL.inc they were missing. Their conditionals were
  checked first: none depends on a define the include brings, so nothing switched
  on by accident.
  src/engine/HTTP2.md is new: the manual of everything HTTP/2 brought in since
  6ac4eb7 - the version type and its two directions, the per-engine capability
  matrix, ShareConnection against HTTPVersion with the measured numbers, the
  http.sys deployment checklist, and what raises against what is quietly ignored.

- **Fix the one-connection cap arriving too late to do anything** (2026-09-15 – tempraturbo)
  The cap that turns HTTP/2 into multiplexing was moved, earlier today, from the
  moment the transport is created to the moment a response confirms h2. The
  reasoning held - asking for h2 is not getting it, and one connection under
  HTTP/1.1 queues concurrent requests - but the timing does not: measured with 20
  threads on a fresh transport, every one of them opens its socket in the first
  burst, before any response exists, and WinHTTP never closes what it already
  pooled. The cap then arrived to a pool of 16 connections and changed nothing.
  So it goes back on at creation, where it was, and MatchConnectionCap now only
  ever takes it OFF - when an answer reports 1.0 or 1.1, contradicting what was
  asked. One burst pays for the wrong guess; from there on it is right. rhvDefault
  does not count as a contradiction: it means the transport could not tell.
  Measured on a bench of 40 clients and 1600 requests against an http.sys server,
  counting connections OPENED rather than peak, at concurrency 2:
  ShareConnection  HTTPVersion   opened   peak     ms
  True             rhv2               1      1   3545
  True             rhv11              2      2   4680
  False            rhv2              59     42  11309
  False            rhv11             53      2   7925
  Which also settles what the two switches each do, since they are routinely
  confused: sharing saves HANDSHAKES (53 opened down to 2 under 1.1, with the peak
  untouched, because each client otherwise has its own WinHTTP session and its own
  pool), and HTTP/2 saves SIMULTANEOUS connections (peak 2 down to 1, holding
  sharing constant). Neither alone does the other's job.

- **docs: HTTP/2, the OkHttp engine and the mORMot2 server modes** (2026-09-15 – tempraturbo)
  Three things a new contributor now hits without warning: HTTP/2 was nowhere in
  the docs, the rule for adding an engine says every engine has a Lazarus package
  and a .dcr and okhttp has neither, and SupportsCertPin was described as if the
  fingerprint were an Indy trait.
  The engine section also gains the reason a platform-specific engine still has to
  register itself everywhere: the EngineType property editor lists what
  RegisterEngine filled in, so an engine wrapped entirely in an IFDEF cannot be
  picked in the IDE at all.

- **Add the OkHttpRAL design package so the engine can be picked in the IDE** (2026-09-15 – tempraturbo)
  The engine list the property editor shows is whatever RegisterEngine filled in,
  and that runs from a unit initialization - so an engine guarded entirely by
  {$IFDEF ANDROID} could never be chosen, because on the IDE platform the unit
  compiled to nothing. The class is now declared and registered everywhere; only
  the implementation stays Android-only. Elsewhere SendUrl refuses with
  emOkHttpAndroidOnly instead of letting an application believe it has a
  transport it does not, the same way an engine without HTTP/2 refuses rhv2.
  The package follows the other engines - requires PascalRALDsgn, contains the
  client and a register unit - minus the .dcr, since this engine puts no
  component on the palette. It is wired into PascalRALComponents.groupproj in the
  four places a package appears there: the project list and the Build, Clean and
  Make targets.

- **Add HTTP/2 to the client, the mORMot2 server and a new OkHttp engine** (2026-09-15 – tempraturbo)
  HTTPVersion asks for it on TRALClient, and ProtocolVersion reports back what
  ALPN actually settled on - on the request as well as on the response, since
  only the server can tell reliably which version a client arrived on. An engine
  that cannot do HTTP/2 raises on the first request instead of falling back in
  silence.
  netHTTP reaches it through WinHTTP on Windows, and gained a shared transport
  pool: the one-client-per-dataset arrangement RAL asks for no longer means one
  TCP connection per dataset. The pool key carries the whole configuration, the
  certificate policy included, so only clients that judge certificates by the
  same rules ever share a transport - and the holder owns the validation handler
  rather than any single client, so one of them being destroyed cannot leave a
  dangling method behind for the next handshake.
  netHTTP also reads the server certificate fingerprint on Windows now, which is
  what SSL.Pins needed in order to work on that engine.
  TRALSynopseServer gained Mode: smThreads is what it always did and stays the
  default, smAsync runs mORMot2's event loop, and smHttpSys hands the sockets to
  the Windows kernel - the only mode that serves HTTP/2, since mORMot2 has no
  HTTP/2 of its own. Fix Accept-Encoding and User-Agent arriving empty on the
  async server, which consumes them into fields of its own instead of leaving
  them in the header list; they are read back from ConnectionHttp.
  The OkHttp engine exists because Android cannot get there any other way:
  TNetHTTPClient lands on HttpURLConnection, whose copy of OkHttp AOSP hands a
  protocol list without h2, so ALPN never offers it. It needs okhttp and a small
  bridge jar in the project - okio and kotlin-stdlib already ship with the RAD
  Studio Android runtime - and it is also the first engine able to honour
  SSL.Pins there, judging the certificate during the handshake, before any of
  the request has been written.

- **Add OnBeforeExecute and OnAfterExecute to the client** (2026-09-12 – tempraturbo)
  Both live in TRALClientHTTP.BeforeSendUrl, the single funnel every engine
  already goes through, so one implementation serves all six engines on Delphi
  and FPC without touching an engine unit.
  They report an attempt, not a call: the BaseURL failover and the 401 resend
  fire the pair again with Attempt one higher, which is the only way a handler
  can see the failover and time the right thing.
  OnBeforeExecute runs after the URL and its TLS policy are settled and before
  any network work, the token fetch included, and may refuse the attempt through
  ACancel/ACancelReason - failing it with the new rteCancelled, appended so every
  existing TRALTransportError value keeps its ordinal and CanSwitchURL's else
  already declines to resend it. OnAfterExecute always pairs with it, the refusal
  included, so a handler may count in one and discount in the other.

- **Speed up the request path; fix StringToBytesUTF8 destroying invalid bytes** (2026-09-10 – tempraturbo)
  The class registries kept only the class NAME and went through GetClass on
  every lookup, and System.Classes.GetClass takes MonitorEnter on the RTL class
  registry - a process-wide lock, taken a handful of times per request because
  GetBestCompress takes one per registered compressor. The registration routines
  already receive the class, so they keep the pointer now: compressors in an
  array indexed by the enum, engines and database drivers in the Objects[] of
  their definition list, storage links cached on first use.
  Name comparison no longer leaves StringRAL. On Delphi SameText has no
  AnsiString overload and converted both sides from UTF-8 to UTF-16 on every
  call - two heap allocations per comparison, in lookups that run once per param
  of every request. RALSameName compares ASCII byte by byte and hands anything
  above 127 back to the RTL, so case equivalence is unchanged. It reaches the
  param and route lookups, IsTyped, DecodeAuth on every engine, the JWT claims,
  multipart part headers, cookies and the storage field lookups.
  StringToBytesUTF8 was calling TEncoding.UTF8.GetBytes over a string that is
  already UTF-8: a full round trip that also substituted U+FFFD for every
  invalid sequence, which is what RALHashBase works around with HMACAsDigest.
  It moves the bytes straight through now, matching BytesToStringUTF8.
  FixRoute walks the string once instead of rebuilding it per pair of slashes,
  HTTP method names and TFieldType names go through memoised tables instead of
  RTTI, and CheckCORS stops building the allowed-method list when OPTIONS is not
  allowed.
  Measured on the mORMot2 sample, 70300 requests per server: 22 to 25 percent
  less CPU per request and 37 to 51 percent more throughput at 50 concurrent
  connections, with p99 latency down by about a third. Behaviour is unchanged -
  an equivalence program compared old and new over every route shape, name,
  verb, encoding header and field type.

- **Turn SSL.Pin into SSL.Pins, resolved per connection** (2026-09-08 – tempraturbo)
  One pin was the wrong shape for the case that actually shows up: an
  application talks to several servers with different characters - some with a
  certificate from a public CA, some self-signed - and only the second kind
  should be pinned. With a single value, pinning one server broke every other
  one, because "a pin is set" was a property of the client instead of a question
  about where it was going.
  SSL.Pins is a list, one line each:
  AB12CD...                  accepted from any host
  192.168.0.11=CD34EF...     accepted only from that host
  10.0.0.7:8443=90FFEE...    only from that host on that port
  [2001:db8::1]:9988=1234... IPv6 goes in brackets
  and the rule is per connection: if any line applies to the host being called,
  only a certificate whose SHA-256 is one of those lines is accepted, even one
  the machine's store trusts; if no line applies, the certificate is validated as
  usual. That is what leaves the public CA servers alone - they need no entry and
  nothing breaks when they renew - and it is also why "this engine cannot pin"
  now raises only when a pin applies to the connection at hand, instead of on
  every call the moment a pin existed anywhere.
  Several lines for the same host all count, which is how a certificate is
  rotated without a window where nothing connects.
  The place and the hash are separated by '=' and not by ':' because both sides
  are full of colons: AB:CD:... as openssl prints a fingerprint, and [::1]:8443
  for an IPv6 host. RALSplitHostPort is the single place that parses either, and
  it is published, so whatever writes this configuration can read it back the
  same way: brackets mean the port comes after ']', a single colon separates a
  port, and more than one colon without brackets means the whole thing is an
  IPv6 address.
  TRALCertInfo also carries Host and Port now - filled by RAL itself, so no
  engine had to change - which is what lets one OnValidateServerCert handler
  serve several servers with policies the list cannot express.
  Matrix run on both compilers: 68 cases on Delphi Win32 and 53 on FPC 3.2.2
  Win64, no failures, including a pin for one host leaving a public CA server
  reachable on the very engine that cannot pin at all.

- **Add SSL.Verify, and report a refused certificate as rteCertificate** (2026-09-08 – tempraturbo)
  Two gaps the certificate work left behind, both found by running the whole
  matrix rather than by reading it.
  SSL.Verify says what the ENGINE does about the certificate, which until now was
  not the same thing everywhere and could not be changed: netHTTP and mORMot2
  validate, Indy and fpHTTP do not verify at all, and the only way to get either
  behaviour was to pick an engine. svEngine (the default) keeps exactly what each
  one already did, so nothing moves for anybody; svAlways turns verification on
  where it is off; svNever accepts anything. It only decides when there is
  neither a pin nor an event - those two, when set, are the decision. Each engine
  implements only the direction it lacks.
  A refused certificate now reports TransportError = rteCertificate on every
  engine, so a caller can tell it apart from a server being down without matching
  message text - which is what it had to do before, since the four engines word
  it differently. The value is last in the enum, so the four that were there keep
  their ordinal, and CanSwitchURL never resends it: its else already declines
  what it does not know.
  Getting that classification right needed one thing per engine, none of them
  guessable:
  - Indy raises EIdOSSLUnderlyingCryptoError when OpenSSL refuses (SSL_ERROR_SSL,
  not the EIdOSSLConnectError the message text suggests), and something
  indistinguishable when our own callback refuses - hence a flag.
  - fpHTTP reports every refusal as a failed connect, so it needs the same flag;
  and svAlways goes through the callback instead of VerifyPeerCert, which
  aborts the handshake before FPC ever calls it and throws the reason away.
  - mORMot2 folds every TLS cause into one formatted message, and the usable
  signal is ENetSock.LastError = nrUnknownError - what ENetSock.Create stores
  when the raise carried no TNetResult, as DoTlsAfter's does, while a real
  transport failure carries nrRefused or nrTimeout. In that engine RAL also
  leaves through SetTransportError instead of raising: a raise inside SendUrl
  is caught by SendUrl's own handler, reclassified as a transport failure, and
  the message replaced by the response body - which was still carrying the
  multipart boundary of the request.
  Matrix run again after the change, certificate (public CA, self-signed) x case
  (no pin, right pin, wrong pin, event accepts, event refuses, svAlways, svNever)
  x engine: 56 cases on Delphi Win32 and 42 on FPC 3.2.2 Win64, no failures, and
  every refusal classified.

- **Fix a response leaked on every request that fails at transport level** (2026-09-08 – tempraturbo)
  ExecuteSingle creates the response and hands it over through the return value,
  which the var-AResponse overloads assign at the call site. When BeforeSendUrl
  raises - and any transport failure makes it raise - that assignment never runs:
  the caller is left with nil, has nothing to free, and the response is orphaned
  along with its params, streams and crypto options. One whole response per failed
  request, which a client polling a server that goes up and down accumulates
  quietly, since the failure is already handled.
  AcquireEngine can raise as well, when the engine class is not registered, and
  the finally ran anyway - freeing an uninitialised pointer.

- **Fix the fpHTTP server thread freed alive, Sagui thread pool set after listen, SQLite busy waits and sqldb library loading under concurrency** (2026-09-07 – tempraturbo)
  All four found by the new connection-pool suite of the orchestrator.
  TRALfpHttpServerThread.Destroy never called inherited, so TThread.Destroy
  never terminated or waited for the thread: a server stopped with
  Active := False and then freed left its accept loop alive on freed memory
  with the port still bound, and the next connection to that port took the
  process down (the access violation once blamed on AcceptIdleTimeout, and
  most likely the Linux process that would not exit). The destructor now
  terminates and waits first, Active := False makes the wake-up GET itself
  so the port is free at once, and connections run on the RAL's own thread
  class so the server is only freed after every handler is gone (fcl-web
  decrements ConnectionCount before the thread leaves the list its
  destructor frees).
  TRALSaguiServer applied PoolCount after sg_httpsrv_listen, where libsagui
  ignores it, so every request was served on one thread.
  Eight concurrent writers on SQLite lost rows to SQLITE_BUSY on the FPC
  drivers: Zeos gets busytimeout=10000 when the user set none, sqldb calls
  sqlite3_busy_timeout after the open. Eight sqldb connections opening at
  once crashed in the non-thread-safe reference counts of sqlite3dyn and
  ibase60dyn: open, close and free are serialized in a unit-level lock,
  queries still run in parallel.

- **Fix response cookies on every engine, JWT client payload, port change on a live server, Indy keep-alive, multipart edge cases; stop copying the received body twice** (2026-09-06 – tempraturbo)
  A response cookie is an rpkCOOKIE param and every engine now builds its
  Set-Cookie lines from TRALResponse.GetParamsCookies: a param named
  Set-Cookie holds a complete cookie text (what AddCookie(TRALCookie)
  stores) and goes out as it is, a plain name=value gets CookieLife.
  mORMot2 wrote every cookie param as a header named after the cookie,
  Indy and fpHTTP turned the Set-Cookie param into a cookie called
  Set-Cookie, so TRALServerJWTAuth.UseCookie never produced a usable
  raltoken. The netHTTP client hands response cookies over as rpkCOOKIE
  params too: WinHTTP keeps Set-Cookie for its jar and does not list it.
  TRALClientJWTAuth.SetToken decodes the payload as base64url, as RFC
  7515 defines the segments. TRALIndyServer.SetPort and
  TRALSaguiServer.SetPort call inherited before reactivating, so the
  rebind uses the new port. Indy treats HTTP/1.1 as persistent unless
  the client says close. The multipart decoder no longer gives an empty
  part a negative size, and the encoder's boundary is random instead of
  the clock. GetSuportedCompress and GetBestCompress call
  CheckCompressDefs first.
  DecodeBody used to copy the engine's stream, decrypt and inflate into
  new ones, copy the last into the body param and hand it back to the
  caller, who kept it next to the param's copy: a 100 MB upload went
  through half a gigabyte. It runs the stages on the caller's stream,
  hands the one it owns to the param without a copy (TRALParam.
  AdoptStream) and returns nil; the client response and the server
  request assemble ResponseStream/RequestStream from the params on demand.

- **Fix JWT time claims, compare secrets in constant time and add OnValidateSQL to TRALDBModule** (2026-09-06 – tempraturbo)
  exp, iat and nbf came from Now (local time) and went through
  DateTimeToUnix, which treats its input as UTC: a token issued at UTC-3
  claimed to expire three hours early, and tokens from other libraries
  were read with the zone offset as the error. The claims now go out via
  RALDateTimeToGMT and come back via the new RALGMTToDateTime, because
  the AInputIsUTC parameter is not available on every supported compiler.
  RALSameSecret replaces "=" on the JWT signature and on the Basic user
  name and password: the plain comparison stops at the first wrong
  character, so the time to refuse grew with the length of the correct
  prefix.
  Every statement opensql, execsql, applyupdates and getsqlfields run
  comes from the client as text. OnValidateSQL fires before the driver
  is touched; a refused statement answers 500 with emDBSQLRejected.
  Unassigned keeps the old behaviour.
  Found by the new test: TRALDBBufDataset never cleared FOpening after
  an Open that failed, so every later Open on the same dataset skipped
  the server and died inside TBufDataset.

- **Fix AES integrity, JWT token issuing and table-name SQL injection** (2026-09-04 – tempraturbo)
  AES: the wire now ends with an HMAC-SHA256 over IV+ciphertext, keyed
  with SHA-256(key || 'ral-mac') and compared in constant time before a
  single block is decrypted. A wrong key or a byte altered on the wire
  raises emCryptInvalidMAC instead of handing back garbage. HMACAsDigest
  of RALHashBase is public for that; RALSameBytes lives in RALTools.
  JWT: the token route renews a valid Bearer with its original claims and
  otherwise only issues through OnGetToken. Without the event it answers
  401 instead of signing whatever JSON the client posted, and RenewToken
  no longer lets the request body rewrite the payload.
  DB module: GetFields rejects a table name that is not an identifier,
  since SQLite and MySQL concatenated it straight into the SQL text.

- **Make AES real CBC with a random IV, and validate the padding on decrypt** (2026-09-04 – tempraturbo)
  RALCriptoAES ciphered block by block with no IV and no chaining while the
  Content-Encription header announced aesNNNcbc_pkcs7. Equal plaintext blocks
  came out as equal ciphertext blocks, and nothing outside RAL could read the
  body as the CBC it claimed to be. The wire format is now a random 16-byte IV
  followed by the ciphertext, PKCS#7 padded; the padding is checked on the way
  in, so a wrong key or an altered body raises instead of handing back garbage.
  An empty body stays empty on both sides, since a GET without content still
  passes through the cipher when the connection is encrypted.
  This changes the wire: a client and a server on opposite sides of this
  commit cannot talk to each other, because the old side reads the IV as the
  first block. Ship both together.
  The IV comes from RandomBytes, which now uses RtlGenRandom on Windows and
  /dev/urandom elsewhere; it used to be Randomize plus Random, reseeded from
  the clock on every call, so two calls in the same millisecond gave the same
  bytes for the nonce, the token id and now the IV.
  The per-buffer thread pool that split every stream among RALCPUCount threads
  is gone. CBC cannot be parallelised on the way in, and it never paid for
  itself anyway: a hundred-byte body spawned seven threads of sixteen bytes and
  a Sleep(1) polling loop. The full Delphi matrix went from 1013 s to 147 s.
  Proven both ways against openssl enc -aes-{128,192,256}-cbc, and by the full
  matrix: 22172 cases, the cross Delphi x FPC suite with AES in both
  directions among them.

- **Keep the auth vars list alive for as long as it is used** (2026-09-02 – tempraturbo)
  BeforeSendUrl created vParams inside the "fetch a token" branch and freed it
  right there, then handed the same variable to SetAuthHeader further down. Worse,
  when a token already existed the branch never ran at all and SetAuthHeader got
  an uninitialised variable.
  Basic and JWT ignore that argument, which is why nothing blew up, but Digest and
  OAuth read it. The list now lives for the whole iteration and is freed once, at
  the end.

- **Stop base64 decoding from writing past the output buffer** (2026-09-02 – tempraturbo)
  DecodeBase64 walks whole groups of four and emitted three bytes for every group,
  valid or not, while GetSizeDecode reserved Round(ASize / 4 * 3) bytes. Any input
  whose length is not a multiple of four therefore overflows: 54 chars in reserves
  40 bytes and writes 42.
  Nothing in RAL hit it because everything here pads its base64 - except a JWT,
  whose segments are base64url with no padding. Decoding a token corrupted the
  heap, which showed up as an access violation inside TRALBase64 and took the
  server on the other end down with it a moment later.
  Now only the valid bytes of the last group are written, and the size calculation
  rounds up instead of to nearest.

- **Feat: Adicionada propriedade LibLocation no DBModule e nos componentes DAC Fix: Limpeza de fonte, ajustes de documentação diversos** (2026-09-01 – mobius1qwe)

- **add connection pool to TRALDBModule** (2026-08-31 – tempraturbo)
  New TRALDBConnectionPool in src/database/RALDBPool.pas keeps open TRALDBBase
  connections and hands them out one request at a time, so the driver no longer
  has to connect and disconnect on every call. Off by default: with
  PoolOptions.Enabled = False the module behaves exactly as it did before.
  Configuration lives in TRALDBModule.PoolOptions - MinSize/MaxSize, WaitTimeout,
  OnExhausted (HTTP 503 or an overflow connection), QueueSize, IdleTimeout,
  MaxLifetime, MaxUses and ValidateOnAcquire.
  TRALDBBase gains the contract the pool needs: Connect, Disconnect, IsConnected,
  ResetSession, TestConnection and ValidationSQL. Each driver implements
  ResetSession according to its own transaction model - FireDAC and Zeos roll back
  a leftover transaction, while SQLDB closes the transaction with
  caCommitRetaining, which is what persists the request now that the driver is
  reused instead of being freed.
  Routes go through AcquireDatabase/ReleaseDatabase, and a pool timeout is
  answered as HTTP 503. String constant emDBPoolTimeout in the three language
  files.

- **fix: .AsInt64 Corrigido pra funcionar feat: novo leitor .AsDateTime e .AsDateTime(FormatSettings) para RALParams** (2026-08-23 – mobius1qwe)

- **- implementado funcao AddMIMEType, para usuario adicionar um novo MIMEType no sistema - Melhoria para busca de uma extensão para Lazarus - Criado vetor com as extensões antes adicionadas em SetDefaultTypes** (2026-07-30 – Fernando Castelano Banhos)

- **feat: capacidade de autenticação via cookie e melhoria de tratamento de cookies** (2026-07-28 – mobius1qwe)

- **feat: Adição de instruções para agentes de IA** (2026-07-13 – mobius1qwe)

- **Feat: Nova conversão de dataset para JSONObject na RALStorageJSON.pas** (2026-04-15 – Mobius One)

- **Feat: Novo tipo de conversão dos params: Int64** (2026-04-15 – Mobius One)

- **fix:  - otimização de RALParams para buscar o separador mais rápido  - ajuste no webmodule para rota genérica  - ajuste no ThreadSafe  - ajuste no RALToken pra evitar o warning de "result might not be defined"** (2026-03-09 – Mobius One)
  feat:
  - nova rota de módulo genérica que aceita métodos independentes
  - novo método SetBody para request e response para substituir o body totalmente com a função.

- **fix:  - ajuste de identação de algumas units.  - Ajuste em MIMETypes para usar a função interna do RAL com todos os tipos definidos no IANA pra corrigir erro no tráfego de arquivos web em alguns sistemas operacionais que não preenchiam corretamente todos os MIMETypes.** (2025-12-29 – Mobius One)
  feat:
  - Criação de função StreamToByteString para evitar if no StreamToString, otimizando o processo.
  chore:
  - Atualização de submodulo pascal_brotli.

- **- implementado classe de conversao para hexadecimal - correção do output de criptografias para string (formato binario)** (2025-12-14 – Fernando Banhos)

- **- implementado controle de input e output nos formato base64 para criptografia - faltando implmentacao input e output no formato hex para criptografia** (2025-12-12 – Fernando Castelano Banhos)

- **- Correção de Bug na Cripto AES (Nativa do RAL) - Implementação de Cripto usando OpenSSL** (2025-12-12 – Fernando Castelano Banhos)

- **feat:  - Capacidade de fazer For .. in no TRALRoutes  - Possibilidade de criar rotas em runtime apenas com métodos não pertencentes a uma classe com o OnReplyGen  - Possibilidade de atribuir métodos diferentes por verbo nas rotas  - Ajuste no Swagger para que ele consiga tratar corretamente o novo modelo de rotas, sem prejudicar o funcionamento de sistemas já existentes** (2025-12-08 – Mobius One)

- **feat:  - Capacidade de executar laços for..in com TRALParams** (2025-11-26 – Mobius One)

- **fix:  - Corrigido AV não mostrando no cliente #117  - Correção preventiva de erros nos clientes na função tratarExcecao  - Correção preventiva de erro em casos de Param Stream vazio** (2025-11-17 – Mobius One)
  feat:
  - Atualização de arquivo de fontes de identidade visual
  Fixed #117

- **feat:  - Novo helper .ToJSON para datasets de forma a facilitar converter o dataset inteiro para json.  - Nova função DataSetToJSON para versões do Delphi que não possuem class helpers.** (2025-09-29 – Mobius One)
  Fixed #114

- **feat: implementação de onServerError para centralizar os erros internos num mesmo método** (2025-08-18 – Mobius One)
  Fixed #111

- **fix: Ajuste de identação fix: Ajuste de versionamento fix: Correções de charset entre Lazarus e Delphi fix: Correções de typecast devido a mudança de charset fix: Correções na criptografia pra adequar ao novo charset fix: Correção de comunicação entre Delphi e Lazarus fix: Prevenção de erros diversos fix: Ajuste de detecção de separador para evitar laço sem necessidade fix: Correção de charset no cliente no Delphi unificando código de tratamento entre Delphi e Lazarus fix: Prevenção de erros através de uma constante EmptyStr para versões que não a possuem fix: Mudança no RALDBConnection para usar verbo POST ao invés do GET para enviar SQL no Body evitando problemas com body no GET fix: Otimização de case agrupando tipos comuns fix: Correção nas criptografias para produzirem o mesmo resultado tanto no Delphi quanto no Lazarus feat: Adição de decrypt e encrypt para stream na RALHashes** (2025-08-01 – Mobius One)

- **- implementado parse authentication para server UNIGUI, para correção de bug de erro de autenticação** (2025-04-15 – Fernando Castelano Banhos)

- **- RALRegister.pas -- implementado para Delphi, adicionar automaticamente as unit RALRequest, RALResponse, RALTypes ao adicionar um componente do tipo RALServer** (2025-01-24 – Fernando Castelano Banhos)
  - RALServer.pas
  -- implementado evento OnBeforeAnswer na class TRALModuleRoutes, para "filtros" antes da chamada do rota

- **- retirada do autocreate das ResponsePages do servidor, para nao ficar dando diferença entre versao compilada versao do conteudo - implmentado no SynopseServer o evento OnTerminate para identificar queda no servidor** (2024-11-27 – Fernando Castelano Banhos)

- **- implementacão em todos os clientes para detectar qualquer exceção** (2024-11-11 – Fernando Castelano Banhos)

- **- RALDBFiredacMemTable.pas, RALDBZeosMemTable.pas, RALDBBufDataset.pas -- implementa First ao dar um Open. Fixed #107** (2024-11-04 – Fernando Castelano Banhos)
  - RALDBStorageBSON.pas
  -- Correção para compilar o pacote no lazarus. Fixed #103
  - RALTools.pas
  -- implementado contador de processadores na funcao RALCPUCount, para delphi Linux. Fixed #101

- **- RALParams.pas -- implementação na função AddParam, protecao para o Delphi contra Resultado sujo (Result := nil)** (2024-11-04 – Fernando Castelano Banhos)
  - RALSaguiServer.pas
  -- correção TRALSaguiStringMap.Add, tem retorno PAnsiChar, logo StringRAL deve ser convertido para AnsiString

- **- nova versao 0.9.10-2 alpha - implementações pedidas por Endrigo, issue #104, relativo a criar eventos no DBModule: OnBeforeConnect, OnAfterConnect, OnErrorConnect e OnErrorQuery** (2024-10-30 – Fernando Castelano Banhos)

- **- implementações de melhorias na conversão de String para Bytes e vice-versa - correção RALJSON_lkJSON.inc, TTlkJSON trocado para TlkJSONbase** (2024-10-28 – Fernando Castelano Banhos)

- **- implementações para flexibilizar o uso de storage no dbware** (2024-10-25 – Fernando Castelano Banhos)

- **- implementação de envio sql com params null** (2024-10-25 – Fernando Castelano Banhos)

- **- Cripto AES - implementado melhoria de performance usando threads - corrigido bug do widestring no TRALBinaryWriter - corrigigo pequeno defeito na procedure OnFormBodyData na TRALParams** (2024-10-09 – Fernando Castelano Banhos)

- **- implementacao de params query** (2024-09-10 – Fernando Castelano Banhos)

- **- Implementação de captura todos custom headers - Adaptações de Compress e Encript** (2024-09-10 – Fernando Castelano Banhos)

- **- Implementado Wizard CGi para Lazarus - Melhoria do Server CGI para Delphi** (2024-09-09 – Fernando Castelano Banhos)

- **- RALRegister.pas -- Correção no nome do arquivo resources do lazarus** (2024-09-09 – Fernando Castelano Banhos)
  - RALCGIServer_FPC.inc
  -- implementacão dos EnvironmentVariable como fields params
  -- melhoria no response
  - RALfpHTTPClient.pas
  -- correção na variavel MaxRedirects (byte)

- **+ Códigos HTTP em constantes  * Ajuste de códigos hardcoded nas units do projeto  * Ajuste de proteção contra adição de param vazio em Params.AddFile** (2024-08-14 – Mobius One)

- *** Ajustes de Redirect nos clientes Lazarus  + AddBody e AddHeader na raiz do cliente para facilitar usabilidade  + Métodos Head e Trace que não estavam presentes  * Forçando TLS 1.0, 1.1 e 1.2 no cliente Indy para resolver erro em chamadas https** (2024-08-05 – Mobius One)

- **- implementado translate na unit ralconsts** (2024-07-25 – Fernando Castelano Banhos)

- **- Mudança na classe TRALHTTPHeaderInfo, create com parametro AOwner, para ser usado no TRALResponse, para responder os StatusCode atraves da propriedade ResponsePages do TRALServer - Constantes no RALConsts modificadas, retiradas page error codes e simplificadas com o uso da unit RALResponsePages** (2024-07-25 – Fernando Castelano Banhos)

- **- RALConsts.pas -- Constantes de Pages convertidas para funcão (RALTools.RALHTTPPageCode), usando as resourcestrings** (2024-07-25 – Fernando Castelano Banhos)
  - RALResponse.pas
  -- Função Answer(AStatusCode) nao altera mais o ResponseText
  - RALServer.pas
  -- implementado FPageCodes no TServer, criando um lista de possiveis StatusCode Response
  - RALTools.pas
  -- implementado funcao RALHTTPPageCode, para formatar RALPageCode com alguns StatusCode pré definidos
  - RALPageCodes.pas
  -- Unit Collection para insert Responses de StatusCode personalizadas

- **-- implementado traducoes para resourcesstrings** (2024-07-24 – Fernando Castelano Banhos)

- **- RALDBFireDAC.pas -- implementado funcao GetFieldTable** (2024-07-22 – Fernando Castelano Banhos)
  - RALDBFiredacMemTable.pas, RALDBZeosMemTable.pas, RALDBBufDataset.pas
  -- implementado protecao para identificar o fields incorreto
  -- implementado protecao para preenchido o Size somente para Fields Strings e Precision para fields Double
  - RALDBModule.pas
  -- separado em funcoes os resultados de Open, ExecSQL e GetInfoFields
  - RALDBSQLCache.pas
  -- correção de memory leak
  - RALDBStorageBIN.pas, RALDBStorageBSON.pas, RALDBStorageJSON.pas
  -- implementado protecao para preenchido o Size somente para Fields Strings e Precision para fields Double

- **- RALParams.pas -- implementação para AssignParamsText, com opcao de UrlEncoded, Synopse nao aceita Param Query sem ser encodado** (2024-07-21 – Fernando Castelano Banhos)

- **- RALDBFiredacMemTable.pas -- implementado resync no resetar o CacheUpdate Interno do FireDAC -- implementado no ApplyUpdates o Error de gravacao no Servidor** (2024-07-21 – Fernando Castelano Banhos)
  - RALDBStorageBIN.pas, RALDBStorageBSON.pas, RALDBStorageCSV.pas, RALDBStorageJSON.pas
  -- correção para Delphi - AddFieldDef
  - RALDBZeosMemTable.pas e RALDBBufDataset.pas
  -- implementado no ApplyUpdates o Error de gravacao no Servidor
  - RALStream.pas
  -- correção de leitura maior que o buffer da stream

- **- RALDBFireDACLinkReg.pas -- adicionado RegisterComponentEditor e RegisterPropertyEditor** (2024-07-21 – Fernando Castelano Banhos)
  - RALDBFiredacMemTable.pas, RALDBZeosMemTable.pas, RALDBBufDataset.pas
  -- removida procedure Open e refeito no SetActive
  - RALDBSQLCache.pas
  -- correção de bug de retorno de SQLCache com Qtd Maior
  - RALDBStorageBIN.pas
  -- correção de write flag do field
  -- implementado na leitura do fields as flags readonly e required
  - RALDBStorageBSON.pas, RALDBStorageCSV.pas, RALDBStorageJSON.pas
  -- implementado na leitura do fields as flags readonly e required
  - RALQueryStructure.pas
  -- removida, foi substituida pela RALDBSQLCache.pas

- **- RALDBFireDACLinkReg.pas -- implementacoes de propertyeditor e componenteditor para TRALDBFDMemTable** (2024-07-21 – Fernando Castelano Banhos)
  - RALDBFiredacMemTable.pas
  -- implementacoes do TRALDBFDMemTable baseadas no TRALDBBufDataset

- **- RALDBZeosLinkReg.pas -- implementado propertyeditor e componenteditor para o componente TRALDBZMemTable** (2024-07-21 – Fernando Castelano Banhos)
  - RALDBZeosMemTable.pas
  -- implementado funcionalidades baseadas nas implementacoes do TRALDBBufDataset
  - RALDBBufDataset.pas
  -- propriedade Connection mudada para RALConnection
  - RALDBSQLDBLinkReg.pas
  -- TRALBufDatasetTables trocado para TRALDBBufDatasetTables
  -- Limpeza de Units não utilizadas

- **- RALClient.pas -- correção para setar o parametro AExecBehavior na funcao ExecuteThread** (2024-07-16 – Fernando Castelano Banhos)
  - RALParams.pas
  -- função EncodeBody qdo tem um parametro e o mesmo ter o nome ral_param, passara se chamar ral_body
  afim do mesmo aparece no Body do Request ou Response
  - RALDBBase.pas, RALDBFireDAC.pas, RALDBZeos.pas, RALDBSQLDB.pas
  -- implementado funcao GetFieldTable para localizar a tabela de um SQL
  - RALDBModule.pas
  -- criado rota GetSQLFields, para converter um SQL em InfoFields
  -- limpeza na funcao GetFields
  - RALDBStorageBIN.pas, RALDBStorageBSON.pas, RALDBStorageJSON.pas
  -- Alteração do nome da funcao FieldProviderFlags para GetFieldProviderFlags
  - RALDBTypes.pas
  -- implementado classes TRALDBInfoField e TRALDBInfoFields
  -- Renoemedo funcao FieldProviderFlags da classe TRALDB para GetFieldProviderFlags
  -- implementado funcao SetFieldProviderFlags
  - RALDBSQLDBLinkReg.pas
  -- implementado classe TRALDBBufDatasetEditor para Editar os Fields e busca-los no Servidor

- **- RALParams.pas -- correções de param = nil** (2024-07-15 – Fernando Castelano Banhos)
  - RALDBModule.pas
  -- implementado ApplyUpdates
  -- adaptações referente a modificações na unit RALDBSQLCache.pas
  - RALDBSQLCache.pas
  -- implementado no response a propriedade Error para uso no ApplyUpdates
  -- implementado no response a propriedades RowsAffected, LastId para uso no ExecSQL
  - RALDBTypes.pas
  -- implementado AssignTo para a classe TRALDBUpdateSQL
  - RALDBZeos.pas
  -- corrigido bug quando Params = nil
  - RALDBBufDataset.pas
  -- criado propriedades RowsAffected e LastId
  -- implementado OnApplyUpdates
  -- correção na função CacheSQL, uso FieldByName quando o field nao existe causa raise
  -- correção na função OnQueryResponse, pegando stream incorreta
  - RALStream.pas
  -- pequena correção pra voltar o position do stream na funcao ReadStream

- **- RALStream.pas -- implementacao nova classe TRALBinaryWriter, facilitando ler e gravar binario em stream** (2024-07-14 – Fernando Castelano Banhos)
  - RALDBSQLCache.pas
  -- adaptações das leituras de escritas de stream com o uso da TRALBinaryWriter

- **- RALAuthentication.pas -- Correção de bug no Delphi, no TRALServerJWTAuth a propriedade AuthRoute não estava abrindo o TCollection de InputParams -- Mudança no Validate do TRALServerBasicAuth, adaptando as implementações do TRALAuthorization** (2024-07-12 – Fernando Castelano Banhos)
  - RALRequest.pas
  -- implementado no TRALAuthorization os objetos das autenticações, facilitando o usuario ler o objeto em suas rotas
  - RALToken.pas
  -- implementado objeto TRALAuthBasic para ser usado no TRALAuthorization

- **- RALRoutes.pas -- Correção de bug para funcionar em Delphi** (2024-07-11 – Fernando Castelano Banhos)
  - RALDBZeosMemTable.pas e RALDBBufDataset.pas
  -- Iniciadas as implementações para o ApplyUpdatesRemote

- **- RALRoutes.pas -- implementado rota relativa (params URI), direto na propriedade Route -- propriedade URIParams servira para completar os parametros adicionados na Route** (2024-07-01 – Fernando Castelano Banhos)
  - RALSwaggerExporter.pas e RALPostmanExporter.pas
  -- alterações devido as implementações do RALRoutes

- **- RALSwaggerModule.pas -- implementado propriedade AllowCORSVerbs para ignorar ou nao a rota OPTIONS** (2024-06-27 – Fernando Castelano Banhos)

- **- RALAuthentication.pas -- AuthToken do JWT - implementando Assign** (2024-06-26 – Fernando Castelano Banhos)
  - RALRoutes.pas
  -- TRALRouteParam e TRALBaseRoute implementados AssignTo

- **- Wizard Lazarus ainda em implementacao** (2024-06-25 – Fernando Castelano Banhos)

- **- RALWEBModule.pas -- Alterações para inicio de testes com o exemplo Mobius** (2024-06-24 – Fernando Castelano Banhos)
  - RALWizard
  -- Implementado StandAlone Application
  -- Implementado Console Application
  -- Iniciado Wizard para Lazarus

- **- RALRoutes.pas -- Criado TRALRouteURIParams apenas para setar a propriedade AllowURIParams** (2024-06-24 – Fernando Castelano Banhos)
  -- Implementado Wizard para Delphi, funcionando para testes

- **- RALRoutes.pas -- Renomeado TRALParamRoute para TRALRouteParam -- Renomeado TRALParamsRoute para TRALRouteParams** (2024-06-22 – Fernando Castelano Banhos)
  - RALCompress.pas, RALCompressBrotli.pas, RALCompressZLib.pas, RALCompressZStd.pas
  -- Renomeado função CheckDependence para CheckDependency
  - RALPostmanExporter.pas
  -- Implementado Params de URI e Params de Input
  - RALSwaggerExporter.pas
  -- Implementado Params de URI e Params de Input

- **- RALRoutes.pas -- Implementado params nas rotas, para efeito em swagger e postman (ainda em implemtacao)** (2024-06-20 – Fernando Castelano Banhos)
  - RALServer.pas
  -- Limpeza em função TRALModuleRoutes.CanAnswerRoute
  - RALAuthentication.pas
  -- Add SetAuthRoute em TRALAuthServer
  - RALSwaggerExporter.pas
  -- Implementado exportação dos parametros da rota
  - RALSwaggerModule.pas
  -- Corrigido Bug no CreateRoutes (Retirado Domain)

- **- RALAuthentication.pas -- Add propriedade AuthRoute no TRALAuthServer, afim de facilitar o roteamento pelo TServer -- TRALServerJWTAuth removido propriedade Route -- TRALServerJWTAuth adaptado com a propriedade AuthRoute -- Adicionado funcao CanAnswerRoute no TRALAuthServer** (2024-05-20 – Fernando Castelano Banhos)
  - RALRoutes.pas
  -- TRALRoute renomeado para TRALBaseRoute, com propriedades publicas e nao publicadas
  -- Recriado TRALRoute, com as propriedade publicadas
  - RALServer.pas
  -- Retirado funcao IsDomain do TRALModuleRoutes
  -- Adaptacoes do TRALServer para identificar um rota de autenticacao
  - RALWEBModule.pas
  -- Retirado funcao IsDomain
  - RALPostmanExporter.pas
  -- Removido função AuthToRoute e convertida para RouteToJSON
  - RALPostmanExporter.pas
  -- Removido função AuthToRoute e convertida para RouteToJSON
  - RALSwaggerExporter.pas
  -- Removido função AuthToRoute e convertida para RouteToJSON
  -- Correções de bugs que nao mostrava o botão "Autorize" quando tinha Authentication
  - RALSwaggerModule.pas
  -- Retirado funcao IsDomain
  - RALToken.pas
  -- Melorias na função IsValidToken

- **- RALServer.pas -- Correção no TRALModuleRoutes para buscar rotas qdo o module nao é IsDomain** (2024-05-13 – Fernando Castelano Banhos)
  - RALPostmanExporter.pas
  -- Implemntação das funcão ExportToStream
  - RALSwaggerExporter.pas
  -- Implementação da versao OpenAPI 3.0
  - RALSwaggerModule.pas
  -- Implementação da rota de swagger dinamica
  -- Possibilidade de baixar o layout Postman via ExternalDocs do Swagger
  - RALDBModule.pas
  -- Melhoria nas rotas criadas

- **- Adicionado Assets das paginas do swagger - Criado SwaggerFile.rc para gerar Resources - Implementado RALSwaggerExporter.pas para exportar json do SwaggerFile - Implementado RALSwaggerModule.pas um modulo web para mostrar a pagina do swagger** (2024-05-12 – Fernando Castelano Banhos)

- **- RALPostmanExporter.pas -- Implementado exportador das funções do server = submodules para Postman** (2024-05-08 – Fernando Castelano Banhos)

- **- Implementado StorageCSV - ainda falta o load from stream - correção de bug de charset no StorageJSON (acentos estava sendo exportados errados)** (2024-05-07 – Fernando Castelano Banhos)

- **- RALRoutes.pas -- Correção de Leak (faltou free FURIParams)** (2024-05-02 – Fernando Castelano Banhos)
  - RALServer.pas
  -- Melhor forma para criar uma TRALRoute (procedure CreateRoute)

- **- RALDBStorage.pas -- Implementado procedure ReadFieldDateTime de um Int64 (UnixDateTime)** (2024-05-01 – Fernando Castelano Banhos)
  - RALDBStorageJSON.pas
  -- Implementado LoadFromStream do TRALDBStorageJSON_RAW

- **- RALTypes.pas -- Adicionado tipo TRALDateTimeFormat;** (2024-05-01 – Fernando Castelano Banhos)
  - RALDBStorageJSON.pas
  -- Renomeado TRALJSONFormat para TRALJSONType
  -- Criado TRALJSONFormatOptions para conversao de datetime
  -- Adicionado propriedade FormatOptions para obter as opcoes do TRALJSONFormatOptions
  - RALDBTypes.pas
  -- Adicionado nova classe TRALDBUpdateSQL, em implementação
  - RALQueryStructure.pas
  -- Criado proteção para Dataset Zeos quando o cliente não tiver habilitado o DEFINE de SaveToStream no ZMemTable
  - RALDBZeos.pas
  -- SaveFromoStream renomeada para SaveToStream
  -- Exportação Nativa refeita para Delphi e Lazarus (SaveToStream)
  -- Função CanExportNative refeita
  - RALDBFireDAC.pas
  -- SaveFromoStream renomeada para SaveToStream
  - RALDBBase.pas
  -- SaveFromoStream renomeada para SaveToStream
  - RALDBZeosMemTable.pas
  -- Refeita procedure OnQueryResponse, para abrir nativo o ZMemTable
  - RALDBBufDataset.pas.pas
  -- Refeita procedure OnQueryResponse, para abrir nativo o TSQLQuery (BufDataset)
  - RALDBSQLDB.pas.pas
  -- SaveFromoStream renomeada para SaveToStream
  -- Exportação Nativa refeita para Lazarus (SaveToStream)

- **- Ajuste de Answer para responder Stream sem necessariamente precisar de um AddFile** (2024-05-01 – Mobius One)

- **- Implementado RALDBBufDataset.pas** (2024-04-29 – Fernando Castelano Banhos)

- **- Implementado RALDBFDMemTable - Registrado TRALDBFDMemTable para instalacao no Delphi - Movido TRALDBOnError para unit RALDBTypes.pas** (2024-04-29 – Fernando Castelano Banhos)

- **- RALDBTypes.pas -- Implementado função ParseSQLParams** (2024-04-28 – Fernando Castelano Banhos)
  - RALDBZeosMemTable.pas
  -- Renomedo classe TRALDBZeosMemTable para TRALDBZMemTable
  - RALDBSQLDB.pas
  -- Corrigido falta de uses RALMIMETypes

- **- RALClient.pas -- Setado valor default ExecBehavior no Create do RALClientMT** (2024-04-28 – Fernando Castelano Banhos)
  - RALDBZeosMemTable.pas
  -- Mudado propriedade Storage para TRALDBStorageLink
  - RALTools.pas
  -- Correção de bug no FixRoute, rota '/' era transformada em ''

- **- RALDBBase.pas -- Função SaveFromStream modificada para melhor adaptação devido alguns Datasets -- Implementado funcão CanExportNative para melhor controle de alguns Datasets** (2024-04-27 – Fernando Castelano Banhos)
  - RALQueryStructure.pas
  -- Modificado função GetQueryClass para detectar a classe por ParentClass
  - RALDBModule.pas
  -- Adaptaçãos para as funcoes SaveFromStream, CanExportNative do RALDBBase
  - RALDBZeosMemTable.pas
  -- Inicio das Implementaçao do RALZeosMemTable

- **- DBStorages (BIN, JSON, BSON) -- Movida as funcoes de ReadFieldXXX e para unit RALDBStorage.pas** (2024-04-27 – Fernando Castelano Banhos)
  - RALBase64.pas
  -- Implementada funcao DecodeAsStream de uma String

- **- DBStorage BIN reformulado - DBStorage JSON reformulado.. ainda não implementado - DBStorage BSON implementado** (2024-04-26 – Fernando Castelano Banhos)

- **- RALRegister.pas -- Implementado PropertyEditor para a propriedade BaseUrl do Cliente -- Implementado PropertyEditor para a propriedade CompressType do Cliente e Servidor** (2024-04-19 – Fernando Castelano Banhos)
  - RALRoutes.pas
  -- Funcao CanResponseRoute renomeada para CanAnswerRoute
  - RALCompress.pas
  -- Implementada funcao GetInstaledList para responder ao PropertyEditor.

- **- RALClient.pas -- Modificado para que o cliente execute a rota até q tenha um StatusCode > 0 ou a quantidade de testes seja > 3** (2024-04-17 – Fernando Castelano Banhos)
  - RALParams.pas
  -- Removido procedures AssignCookies e AssignCookiesText, por se tratar de cookies de Response, foram movidos para o RALResponse
  - RALResponse.pas
  -- Funcoes GetParamsCookies e GetParamsCookiesText, produzem headers de cookie para Response (Set-Cookie)
  - RAL Clientes Engines
  -- Melhora no tratamento de erros nas respostas da requisicao
  -- Implementação de envio de cookies para o servidor
  -- Clientes testados retornando StatusCode 500 e com respostas de texto, funcionando
  - RAL Server Engines
  -- Melhora na Resposta de Cookie para o cliente (Headers Set-Cookie)
  * Header Set-Cookie é unico para cada cookie.

- **- RALParams.pas -- Implementado funcao AssignCookies e AssignCookiesText para headers de Cookie - RALServer.pas -- Adicionado propriedade CookieLife para limitar a "vida" de um cookie** (2024-04-16 – Fernando Castelano Banhos)
  RAL Server Engines
  - Consertado headers de cookies

- **- Adicionado session no RALWebModule - Implementado "path" na resposta do cookie** (2024-04-15 – Fernando Castelano Banhos)

- **- Implementacao da propriedade ContentDispositionInline, para que as respostas RALWebModule seja no diretas no browser** (2024-04-14 – Fernando Castelano Banhos)

- **- Engines Server -- Implementado leitura (request) e escrita (response) de cookies** (2024-04-14 – Fernando Castelano Banhos)
  - RALCustomObjects.pas
  -- Implementado AddCookies, parse para cookie vindo do cliente
  - RALTools.pas
  -- Implementado funcao RALDateTimeToGMT, adaptada para delphi7, delphi novos e lazarus

- **- RALRoutes.pas -- Adaptação do TRALRoute para aceitar Params URI -- Removida propriedade RouteDomain -- Renomeada propriedade RouteName para Route -- Adicionada propriedade Name -- Removida propriedade RouteAddress do TRALRoutes -- Adicionada função CanResponseRoute no TRALRoutes** (2024-04-14 – Fernando Castelano Banhos)
  - RALServer.pas
  -- Adaptações para modificações do TRALRoutes e TRALRoute
  - RALWEBModule.pas
  -- Adaptações para modificações do TRALRoutes e TRALRoute
  -- RALTools.pas
  - Correção de bug - route aceitando path transversal

- **- RALServer -- Correção de header de CORS - RALCompressZLib -- Correção para compilar em Delphi - RALDBStorageJSON -- Implementação de charcase nas keys** (2024-04-11 – Fernando Castelano Banhos)

- **- RALUniGUIServer -- Modificação do SetActive para checar dependencias antes de iniciar - RALfpHTTPClient -- Implementado protecao no OnDestroy do TRALfpHttpServer verificando se está ativo** (2024-04-09 – Fernando Castelano Banhos)

- **- RALServer.pas -- Implementado chekagem de dependencias das bibliotecas (dll, so, dylib) com as classes de compressão instanciadas - RALServer Engines -- Mudanca na forma de Ativar (SetActive) os servidores, deve passar pela checagem primeiro - RALCompress e heranças -- Implementado função para checar se a biblioteca de compressão foi instanciada** (2024-04-09 – Fernando Castelano Banhos)

- **- Implementada nova classe RALCompressBrotli - Melhoria no Compress e Decompress da TParams - RALCompress.pas adaptada para compressão Brotli - Pequenas correções na RALCompressZLib e RALCompressZStd** (2024-04-08 – Fernando Castelano Banhos)

- **-- RALClient.pas - Implementação no ClientMT a possibilidade de controlar o request (Life Cicle), para isso foi adicionada a propriedade RequestLifeCicle --- Se RequestLifeCicle = True o request será clonado pela thread e liberado para ser destruido --- Se RequestLifeCicle = False o request será utilizado pela thread e destruido pela thread** (2024-04-06 – Fernando Castelano Banhos)
  -- Adicionado procedure Clone dos Objetos (TRALRequest, TRALParam, TRALHTTPHeaderInfo)

- **Implementacão do TRALFDQueryMT (com código duplicado da TRALFDQuery para estudos); * Mobius, por favor não remova as units do cabeçalho:-(** (2024-04-05 – Gustavo Souza)

- **Create advanced_issue_labeler.yml** (2024-04-01 – Mobius One)

- **Create issue_labeler.yml** (2024-04-01 – Mobius One)

- **Create config.yml** (2024-04-01 – Mobius One)

- **Create issue_labeler.yml** (2024-04-01 – Mobius One)

- **- Adaptacoes do RALClient para Lazarus e pequenas correções - Clientes Synopse, fpHTTP, netHTTP implementado multithread - Client Indy adaptado para Lazarus - Pequeno bug de compilação do SaguiServer** (2024-03-30 – Fernando Castelano Banhos)

- **- RALAuthentication.pas -- Mudanças em alguns métodos para implementação do clientes multithread - RALClient.pas -- Implementado base para cliente multithread -- Unit totalmente reformulada - RALParams.pas -- Pequenas correções para funcionar o EncodeBody - RALIndyClient.pas -- Implementado cliente multithread -- Unit totalmente reformulada - RALSaguiServer.pas -- Correção de bug no Start do servidor -- Correção de bug no StreamRead - RALThreadSafe.pas -- Revert e limpeza da unit** (2024-03-29 – Fernando Castelano Banhos)

- **- RALParams.pas -- Correção de EncodeBody, quando o Index[0] nao é um Body ou um Field, para resolver foi implementado a IndexKind - RALServer.pas -- Correção da autenticação do ProcessCommands** (2024-03-27 – Fernando Castelano Banhos)

- **- implementacao de lista de bloqueios multi client no RALServer - limpeza nos fontes da unit RALServer.pas - revert na constant RALDefaultPage (%ralengine%)** (2024-03-27 – Fernando Castelano Banhos)

- **-- DBWare - Implementacao da class TRALDB, mapeando os tipo de dados (TRALFieldType) - Adaptação do TRALFieldType para Storage, QueryStructure -- RALTypes.pas - Melhorada constante POSINISTR - Nova constante de DEFAULTBUFFERSTREAMSIZE, definido o tamanho máximo dos buffers - Removida funcao RALLowStr, constante POSINISTR resolve - Adaptações da constante POSINISTR em diversas units - Adaptações da constante DEFAULTBUFFERSTREAMSIZE em diversas units** (2024-03-24 – Fernando Castelano Banhos)

- **- Correção de bug nas definicoes de header Connection nos cliente engines - RALDBStorage -- Iniciando implementação de stream para um dataset - Pequenos ajustes em units para melhor utilização do RAL** (2024-03-19 – Fernando Castelano Banhos)

- **- Correção de Tipo ValidadeResquest para ValidateRequest - Melhorias no DBWare, avanços na implementacao - Nova Unit RALQueryStructure.pas, converte uma estrutura de query (SQL e Params) para BIN ou JSON** (2024-03-18 – Fernando Castelano Banhos)

- **-- Compress - Funcoes pertinentes ao assunto foram movidas para units RALCompress -- RALServer.pas - ProcessCommands mudado para procedure - Implementado procedure ValidadeRequest, um validador de requests (headers) para bloqueio de requisições indevidas antes do processamento de rotas -- Engines Servers - Adaptações das mudanças no RALServer.pas** (2024-03-17 – Fernando Castelano Banhos)

- **- implementação de autenticação para Server Sagui** (2024-03-16 – Fernando Castelano Banhos)

- **- RALParams -- Implementado alguns SetAs faltantes - Correção alguns servers não estavam enviando o ContentDisposition - Melhora na unit RALMultipartCoder** (2024-03-16 – Fernando Castelano Banhos)

- **-- RALSaguiServer.pas - Implementado leitura do RawBody (PayLoad) - Limpeza da unit + encapsulamentos** (2024-03-12 – Fernando Castelano Banhos)

- **Create workflow-issue.yaml** (2024-03-08 – Mobius One)

- **- Limpeza de variaveis redudantes entre TRALClient e TRALResponse - RALResponse -- Implementado TRALServerResponse e TRALClientResponse - Client Engines readaptados para o novo TRALResponse** (2024-03-06 – Fernando Castelano Banhos)

- **- RALCompress desacoplada - Compress ZStd implementada** (2024-03-04 – Fernando Castelano Banhos)

- **- Implementando LoadFromStream para Dataset** (2024-02-29 – Fernando Castelano Banhos)

- **- Adaptações em alguns pacotes para DBWare - Correção de typo na unit RALDBZeos - RALDBWare.pas -- Início da implementacao da função RALParamBinaryToQuery - RALDB.pas -- criada para simplificar funções e conversões de tipos da classe DB - Arquivos de Registro dos DBLink SQLDB e Zeos renomeados para ficar compativel ao pacote do FireDAC** (2023-12-04 – Fernando Castelano Banhos)

- **- RALParams.pas -- Proteção para evitar leak ao processar MultiPart - RALServer.pas -- Correção de otimização de string parameter - RALDatasetStorage.pas -- Implementado LoadFromStream - RALStorage.pas -- Remodelada para funciona com Value tipo TStream -- Implementado função para adicionar Fields tipo Blobs - RALStorageBIN.pas -- Nova Unit para escreve e ler dados binarios, tipo TDataset - RALStorageJSON.pas -- Adicionado Register da Class StorageLink - RALStream.pas -- Otimização na conversão de Stream para String - RALTools.pas -- Implementado funções: OnlyNumbers e RALStringToDateTime -- Excluída função StrIsUTF8** (2023-11-27 – Fernando Castelano Banhos)

- **- Classe TRALStorage criada como base para todos os exportadores - Classe TRALStorageJSON, implementado exportação para JSON - Classe TRALDatasetStorage exportando para um Storage - RALDBBase.pas -- Modificações do DatabaseOutPut para um TStorageLink - RALDBWare.pas -- Modificações do DatabaseOutPut para um TStorageLink -- Readaptações na exportação do OpenSQL** (2023-11-19 – Fernando Castelano Banhos)

- **- Implementação da Classe RALDBLink, para componentizar os Drivers (Zeos, LazSQLDB e FireDAC)** (2023-11-02 – Fernando Castelano Banhos)

- **- Limpeza de units - Implementado Conectores para LazSQL e FireDAC** (2023-11-02 – Fernando Castelano Banhos)

- **- Inicio das implementações para DBWare - RALRoutes.pas -- Adaptação da TRoute para TSubRoutes - RALServer.pas -- Implementado classe TRALSubRoutes** (2023-11-02 – Fernando Castelano Banhos)

- **- Implementação Server CGI** (2023-10-27 – Fernando Castelano Banhos)

- **- Implementação para CreateRoute para uso em modo console** (2023-10-22 – Fernando Castelano Banhos)

- **- Correções de pequenos bugs nas implementações da criptografia** (2023-10-15 – Fernando Castelano Banhos)

- **- RALAuthentication.pas -- EncodeBody do TRALParams foi modificada - RALClient.pas -- Implementado criptografia AES -- Adicionado Stream da ultima resposta como variável - RALConsts.pas -- Adicionado constante SupportedEncriptKind - RALParams.pas -- Adicionado propriedade CompressType -- Adicionado propriedade CriptoOptions - RALRequest.pas -- Adicionado propriedade Stream (conteúdo pós DecodeBody, descomprimida e descriptografada) - RALResponse.pas -- Adicionado propriedade CriptoKey -- Adaptações para as funcionalidades de Criptografia - RALServer.pas -- Adicionado propriedade CriptoOptions - RALTypes.pas -- Modificado tipo TRALCriptoType - RALfpHTTPServer.pas, RALIndyServer.pas, RALSynopseServer.pas -- Adaptações para as funcionalidades de Criptografia - RALfpHTTPClient.pas, RALIndyClient.pas, RALSynopseClient.pas, RALnetHTTPClient.pas -- Adaptações para as funcionalidades de Criptografia - RALCripto.pas -- Implementado Create para TRALCriptoOptions - RALCriptoAES.pas -- Implementado função para gerar S-BOX (encode e decode) - RALCustomObjects.pas -- Adicionado proriedades ContentEncoding e AcceptEncoding, para criptografia - RALTools.pas -- Implementado funções para converter TRALCriptoType para string e vice-versa** (2023-10-15 – Fernando Castelano Banhos)

- **- RALCripto.pas -- Adicionadas mais funções para trabalhar com Bytes - RALCriptoAES.pas -- Implementado Padding PKCS7** (2023-10-09 – Fernando Castelano Banhos)

- **- RALTypes.pas -- Adicionado Tipo TRALCriptoType - RALCripto.pas -- Corrigido no Lazarus, Saida em Bytes maior que o Size do Stream - RALBase64.pas -- Corrigido no Lazarus, Saida em Bytes maior que o Size do Stream - RALCriptoAES.pas -- Implementado Decrypt -- Melhorias nas performances no processamento** (2023-10-09 – Fernando Castelano Banhos)

- **- Inicio das implementações da classe base para Criptografia - Inicio das implementações da classe de Criptografia AES** (2023-10-07 – Fernando Castelano Banhos)

- **- RALServer.pas -- Implementado propriedade FavIcon, para responder /favicon.ico - RALnetHTTPClient.pas -- Bug faltando a unit RALConsts** (2023-09-25 – Fernando Castelano Banhos)

- **- RALJSON_xxx.inc -- Implementado proteção para funções quando a key não existir - RALToken.pas -- Token JWT implementado HS384** (2023-09-12 – Fernando Castelano Banhos)

- **- RALJSON_xxx.inc -- Implementado função ParseJSON de Stream** (2023-09-11 – Fernando Castelano Banhos)

- **- Correção de quebra de linha em vários arquivos - Renomeado função AddText para AddBody - Renomeado função RawBody para Body** (2023-09-10 – Fernando Castelano Banhos)

- **-RALAuthentication.pas -- Implementação do método OnBeforeGetToken para TRALAuthClient - RALClient.pas -- Implementação da funcão AddText, facilitando envio de Texto e JSON - RALRequest.pas -- Implementação da funcão AddText, facilitando envio de Texto e JSON - RALCustomObjects.pas -- Implementação da funcão AddText, facilitando envio de Texto e JSON -- Implementação da funcão RawBody - RALSynopseClient.pas -- Reimplementado devido bug de SendTimeout, ReceiveTimeout** (2023-09-10 – Fernando Castelano Banhos)

- **- Correção da função IsNilOrEmpty - Implementador função de GetClaim para TokenJWT** (2023-09-09 – Fernando Castelano Banhos)

- **- Implementações para Auth Digest** (2023-09-01 – Fernando Castelano Banhos)

- **- Implementações para token Digest - RALJSON - renomeados arquivos RALJSON_xxx.pas para RALJSON_xxx.inc** (2023-08-30 – Fernando Castelano Banhos)

- **- Implementacão da Authentication Digest Client (não concluida)** (2023-08-23 – Fernando Castelano Banhos)

- **- RALAuthentication - Inicio das implementações do OAuth1 - RALClient - Funções de GetToken separadas por tipo - RALConsts - Novo tipos TRALAuthTypes - RALRequest - Adicionado Propriedades Host, Protocol, HttpVersion - Server Engines - Implementado capturar propriedades Host, Protocol, HttpVersion para o request - RALCustomObjects - Nova Função para Adicionar Param Query - RALSHA1 - Novo tipo de Hash - TRALToken - Inicio das implementações do OAuth1** (2023-08-20 – Fernando Castelano Banhos)

- **- RALClient.pas - implementado Connection header (keep-alive ou close) - Clients Engines - implementado envio Connection header (keep-alive ou close) - Server Engines -- Implementado resposta do header Server -- Implementado resposta do header Connection de acordo com o header do Client - RALfpHTTPServer.pas - Adicionado propriedade QueueSize - RALSynopseServer.pas -- Adicionado propriedade QueueSize -- Adicionado propriedade PoolCount** (2023-08-18 – Fernando Castelano Banhos)

- **- RALServer.pas - Correção de AV para AddParamUri quando a rota não existe - RALCustomObjects.pas - Corrigido bug TRALHTTPHeaderInfo, FParams não estava sendo destruído** (2023-08-15 – Fernando Castelano Banhos)

- **- RALAuthentication.pas - adaptação para novas funções do RALParams - RALClient.pas -- adaptação para novas funções do RALParams -- implementado métodos Self result - RALParams.pas -- implementado nova função AddFile - Novo Classe TRALHTTPHeaderInfo implementada no RALReques, RALResponse, RALClient - Revert em RALTypes - removido RALStringList - Cliente (Indy, Synopse, fpHTTP) - readaptados com as modificacoes de Params e Classe TRALHTTPHeaderInfo** (2023-08-14 – Fernando Castelano Banhos)

- **- RALParams.pas - implementado novos métodos de AppendParams e AssignParams para facilitar no motores - RALTypes.pas - adicionando rpkCOOKIE no TRALParamKind - Server (Indy, Synopse, fpHTTP) - readaptados com as funções novas do RALParams.pas** (2023-08-13 – Fernando Castelano Banhos)

- **- RALTypes -- Movida função RALHTTPDecode para unit RALUrlCoder.pas (nova TRALHTTPCoder.DecodeURL) -- Inicio da implementação da TRALStringList para ser usada Headers, Cookies, ParamFields - RALTools -- Novas funcoes RALLowStr, RALHighStr, StrIsUTF8 -- RALUrlCoder - nova classes para codificar e decodificar de URL e HTML** (2023-08-13 – Fernando Castelano Banhos)

- **- Implementado função de SaveToFile para RALParams - Implementado GetMIMEContentExt** (2023-08-11 – Fernando Castelano Banhos)

- *** Ajuste de identação  + Criação de overload de create em autenticação basic  * Rearranjo de tipos internos para RALTypes e mensagens internas para RALConsts  * Ajuste de nomenclatura de params pra tornar mais intuitivo  + Criação de property Body para retornar o body da requisição nos params  * Modificação de assinatura do CreateRoutes para permitir uma forma diferenciada de criação de rotas  - Correção de IFDEFs em PascalRAL.inc  * Ajustes diversos no Synopseserver pra funcionar Synopse com Delphi, não testado em Lazarus  * Ajustes diversos no servidor de teste adicionando funcionalidades de teste** (2023-08-10 – Mobius One)

- **- Mudança na variável $ralengine; para %ralengine% - Mudança no Typo TRALMIMEDecoder para TRALMultipartDecoder - Renomeado RALMimeCoder.pas para RALMultipartCoder.pas - Implementado TRALMultipartEncoder - TRALResponse -> GetResponseStream e GetResponseText podem responder em MultiPart - TRALParams -> DecodeBody processando x-www-form-urlencoded para Fields** (2023-07-30 – Fernando Castelano Banhos)

- **- Implementado objeto para controle de IPv6 - Implementado IPv6 no Server do Synopse** (2023-07-29 – Fernando Castelano Banhos)

- **- Função MethodToRALMethod transferida para o TRALServer, renomeada para HTTPMethodToRALMethod - RALnetHTTPClient implementado métodos faltantes** (2023-07-29 – Fernando Castelano Banhos)

- **- Correção de Typo hcHEAD e hcTRACE para amHEAD e amTRACE - Implementação nos clientes e servers dos métodos faltantes - Nova função na RALTools MethodToRALMethod** (2023-07-29 – Fernando Castelano Banhos)

- **+ Função CreateRoute no Server.** (2023-07-27 – Mobius One)

- **- Mudança de TRALContentTypeHelper para TRALContentType (Delphi apontou erros) - Adicionado metodos de SetServerStatus, SetBlackIPList, SetWhiteIPList (Lazarus apresentada AccessViolation) - Implementado Cliente NetHttp** (2023-07-23 – Fernando Castelano Banhos)

- **- Adicionado funções de AppendParams e AcquireParams no TRALParams - Implementado TRALfpHttpClient - Implementado TRALSynopseClient - TRALMIMEDecoder implementado para leitura de multipart/formdata no TRALParams (DecodeBody)** (2023-07-23 – Fernando Castelano Banhos)

- **- Implementado TRALStringListSafe (RALThreadSafe.pas) - RALServer alterado como trabalhar com TRALStringListSafe nas listas de bloqueios** (2023-07-20 – Fernando Castelano Banhos)

- **- Implementado WhiteIPList no Server (liberando os IPs "localhost")** (2023-07-20 – Fernando Castelano Banhos)

- **- Correção de bug na busca da Route (RouteAddress) - Criado opção de BruteForceProtection para os Server** (2023-07-20 – Fernando Castelano Banhos)

- **- Implementado funções de conversão de Base64 para Base64Url - Adaptado fontes dos Hashes para funcionar com Base64Url - CreateToken JWT fontes adaptados para Base64Url** (2023-07-20 – Fernando Castelano Banhos)

- *** Ajuste de pacotes pra funcionar em todas as plataformas.  - Correção de overload no MimeCoder.  * Ajuste de pacote principal pra incluir todos os arquivos da .bpl.  * Início de implementação de funções de parse de params no server.** (2023-07-19 – Mobius One)

- **- Implementação do Server Synopse Mormot2** (2023-07-18 – Fernando Castelano Banhos)

- **- Implementado Decoder de MIME (body -> form-data)** (2023-07-16 – Fernando Castelano Banhos)

- **- Bug Na Funcao CallQuery do AuthJWTServer - Criado engine fpHTTP para inicio das implementações** (2023-07-16 – Fernando Castelano Banhos)

- **- Implementado JWT Client e Server - Base64 - iniciando base64 for URL** (2023-07-16 – Fernando Castelano Banhos)

- **- Troca dos nome do componente TRALBasicAuth para TRALBasicAuthServer - Troca dos nome do componente TRALJWTAuth para TRALJWTAuthServer - Mudança no nome do objeto TRALAuthClient para TRALAuthorization - Funcao FixRoutes transferida para RALTools - Implementado JWTServer** (2023-07-15 – Fernando Castelano Banhos)

- **- Implementado Auth Basic (Server e Client) - Correção de Abstract Error para RALClient - Liberado JWTAuth para Lazarus - Correções de indentações de fontes (RALRoutes, RALKeyPairs, RALToken)** (2023-07-15 – Fernando Castelano Banhos)

- **- Implementada RALJson.pas com o helpers - Adaptada RALToken.pas para funcionar com os helpers da RALJson.pas** (2023-07-14 – Fernando Castelano Banhos)

- **- RALAuthentication.pas - Criado Identificação nas Autenticações - RALRoutes.pas - Adicionado Authorization no TRALRequest - RALTypes.pas - Adicionando TRALAuthTypes - RALIndyServer.pas - implementado funcao OnParseAuthentication** (2023-07-10 – Fernando Castelano Banhos)

- **- Modificado JWTToken unificando tudo na unit RALToken.pas - Implementado unit RALKeyPairs.pas para tipagem de dados** (2023-07-09 – Fernando Castelano Banhos)

- **- Iniciado as implementações do Token JWT -** (2023-07-09 – Fernando Castelano Banhos)

- **- Unificado funções de Hash para unit RALHashes.pas - Implementado função de HashMD5 - Limpeza nas units RALSHA2_32.pas, RALSHA2_64.pas** (2023-07-09 – Fernando Castelano Banhos)

- **- Renomeado arquivo RALSHA2_256.pas para RALSHA2_32.pas (32 bits) (SHA2_224,SHA2_256) - Implementado RALSHA2_64.pas (64 bits) (SHA2_384,SHA2_512,SHA2_512_224,SHA2_512_256)** (2023-07-08 – Fernando Castelano Banhos)

- **- Melhorias na formatação da unit RALBase64 - Implementado RALHashes para servir de base - Implementado RALSHA2_256** (2023-07-08 – Fernando Castelano Banhos)

- **- Base64 implementada para Delphi e Lazarus** (2023-07-07 – Fernando Castelano Banhos)

- **- Inicio Implementações Cliente Base - Inicio Implementações Cliente Indy** (2023-07-05 – Fernando Castelano Banhos)

- **- Transportado classes TRALRequest, TRALResponse, TRALClientInfo, TRALParams, TRALParam da unit RALServer para RALRoutes - Implementado OnReply nos Routes** (2023-07-04 – Fernando Castelano Banhos)

- **- Adicionado const PosIniStr para futuras plataformas - Troca de .Free para FreeAndNil - Criado e implementado SSL para Indy** (2023-07-04 – Fernando Castelano Banhos)

- **- Implementado acesso por IPv4 e IPv6 no Indy** (2023-07-03 – Fernando Castelano Banhos)

- **- Implementações de Rotas (40%) - Adicionado ServerStatus e ShowServerStatus no Server - Adicionado Tipo CharRAL - Implementações do Indy (30%)** (2023-07-03 – Fernando Castelano Banhos)

- **- Implementado Routes (60%)** (2023-07-03 – Fernando Castelano Banhos)

- **Create FormSuggestionEN.yml** (2023-06-24 – Mobius One)

- **Create FormSuggestionPT.yml** (2023-06-24 – Mobius One)

- **Create FormBugReportEN** (2023-06-24 – Mobius One)

- **Create FormBugReportPT** (2023-06-24 – Mobius One)

- **Create FUNDING.yml** (2023-05-23 – Mobius One)


### Changed
- **Merge 'origin/dev' into dev** (2026-12-23 – mobius1qwe)

- **Document Redis Sentinel in CLAUDE.md, the project map and the server skill** (2026-12-15 – mobius1qwe)

- **Move the engine clients, engine servers and TRALClient icons onto the current Client Base and Server Base** (2026-12-13 – mobius1qwe)

- **Restore the <XML> label of the SOAP client icon on the current Client Base** (2026-12-13 – mobius1qwe)

- **Merge 'origin/dev' into dev** (2026-12-13 – mobius1qwe)

- **Center the palette icon drawings on the real grey area of each base** (2026-12-13 – mobius1qwe)
  The drawings of the icons on Server Plugin, Client Plugin, Module and
  Standalone bases were placed with a wrong model of the base geometry (the
  Module and Standalone bases are rotated, so their grey body is 22x18 centred at
  12,14 and 12,10; Server Plugin 14,12; Client Plugin 10,12). 82 drawings were
  moved by 0.5 to 2.75 px, measured on the leaf bounding boxes including strokes,
  and the symbols of the Client Base icons (WebSocket, Hub, Redis, mail, DNS,
  MQTT) were centred on the white ellipse. All affected PNG/BMP were exported
  again, the .dcr rebuilt with brcc32 and the .lrs with lazres; pkgversions
  -check is clean.

- **Document the seven palette tabs in CLAUDE.md, AGENTS.md and the skills** (2026-12-13 – mobius1qwe)

- **Merge branch '2.0' into dev: RAL 2.0** (2026-12-12 – mobius1qwe)

- **Redraw the component icons on the Penpot base components** (2026-12-07 – mobius1qwe)
  The 125 icons of the plugins, modules, mail, chat, MQTT, storage and
  database packages are now vector drawings over the shared base
  components, exported again to the Delphi .dcr and Lazarus .lrs files.

- **TLS plugin: SNICertificates, ClientCAFile and RequireClientCert; terminator MaxConnections** (2026-12-07 – mobius1qwe)

- **TLS: server https comes from the TLS plugin only, the engine SSL is not read** (2026-12-07 – mobius1qwe)
  TRALSelfSignedPlugin serves its certificate through an own TRALSSLPlugin;
  Indy, fpHTTP, NgHttp2, mORMot2, XSocket, MsQuic, MQTT, mail and the balancer
  ignore SSL.Enabled and the SSL certificate properties. smHttpSys keeps the
  machine store. RALPluginTLSPackage requires RALPluginSSLPackage and RALNetPackage.

- **AdvancedHTTP server takes its HTTPS from the TLS plugin when one is linked** (2026-12-07 – mobius1qwe)

- **Mail servers and the balancer take their TLS from the TLS plugin when one is linked** (2026-12-07 – mobius1qwe)

- **MQTT broker takes its TLS from the TLS plugin when one is linked** (2026-12-07 – mobius1qwe)

- **mORMot2 server takes its HTTPS from the TLS plugin when one is linked** (2026-12-07 – mobius1qwe)

- **Sagui and XSocket servers take their HTTPS from the TLS plugin when one is linked** (2026-12-07 – mobius1qwe)
  The plugin can also hand its certificate as PEM text, read from its files when it holds files.

- **fpHTTP server takes its HTTPS from the TLS plugin when one is linked** (2026-12-07 – mobius1qwe)

- **Indy server takes its HTTPS from the TLS plugin when one is linked** (2026-12-07 – mobius1qwe)
  The plugin's switch rules over the engine's own SSL.Enabled; Indy serves only certificate files, so a plugin holding PEM text is refused with the reason.

- **Limit the Argon2 cost an OpenPGP message or key may ask for to 2 GiB and 16 passes** (2026-12-06 – mobius1qwe)

- **Describe OpenPGP version 6 and post-quantum support in CLAUDE.md** (2026-12-06 – mobius1qwe)

- **The BSON storage writes a dataset record by record, in the same memory whatever its size** (2026-11-28 – tempraturbo)
  The storage built the whole dataset as a TRALJSON tree (an object per cell), encoded
  it into a buffer and copied that: 20 thousand records held 30 MB before the first
  byte went out. TRALBSONStreamWriter (RALBSON) writes BSON element by element straight
  into the stream, filling the lengths in by seeking back (a stream that cannot seek
  gets the document through a buffer), and the storage writes through it: a few KB
  for any number of records, and the same bytes as before.
  A double now goes as its exact bits. The tree wrote it through its 17-digit text,
  which on Win64 and on FPC does not come back to the same double (a third of the
  values on Win64, nearly all on FPC, and MaxDouble raised); -0 is still written as
  +0 and any NaN as the one NaN, as the text form wrote them.

- **Faster chat bot commands: a cmmRegex command compiles its expression once, when Pattern or Match is set, and Channels is read once when it is set, instead of both on every message (20000 messages against 10 regex commands: 2674 ms before, 87 ms now)** (2026-11-28 – tempraturbo)

- **Faster chat bot store with a journal: a change is written under the lock and reaches the disk outside it, one flush for every thread waiting (group commit), so reads never wait for the disk; extending a session writes only its time to live, and a compaction waits for as many writes as there are keys (8 threads: 2181 puts/s and Get waiting up to 554 ms before, 2615 puts/s and no wait now)** (2026-11-28 – tempraturbo)
  The journal carries E lines (key and time to live), which an older RAL skips.

- **Faster chat outbox with many conversations waiting: each conversation keeps its own queue and the next delivery comes from two heaps, instead of every delivery walking the whole queue under the lock Send takes (10000 messages to 10000 chats: 114 s before, 0.3 s now)** (2026-11-28 – tempraturbo)
  Conversations and the limiter's buckets tell chat ids apart by case, as the platforms do (TRALChatKeyList).

- **Faster Discord interactions under load: the tokens waiting for an answer are kept in arrival order and pruned from the head, instead of the whole list being rebuilt one element at a time for each interaction (4000 interactions: 906 ms before, 65 ms now)** (2026-11-28 – tempraturbo)

- **gRPC-Web text bodies are decoded straight into the frame buffer as they arrive, with no allocation per character and no copy of what was held: a 4 MB message in 16 KB pieces reads in 38 ms instead of 820 ms on Delphi, and in 59 ms instead of 1530 ms on FPC** (2026-11-28 – tempraturbo)

- **Faster MQTT broker with a journal: the file is written and flushed to the disk outside the broker's lock, once for every connection waiting (group commit), before the acknowledgements that depend on it** (2026-11-28 – tempraturbo)
  With SessionStore mskFile and SyncWrites, every PUBLISH that wrote for a session away
  and every PUBREL of a persistent session cost an fsync while all connections waited for
  the broker's lock. Under the lock the journal now only seals its records in memory
  (Flush gives a ticket); outside it, Sync writes everything sealed in one write and one
  fsync and returns once the ticket is on the disk, so the threads that waited behind it
  find theirs written. The PUBACK, PUBREC and PUBCOMP still go only after that. The file
  is never touched under the lock, because on NTFS a write waits for an fsync of the same
  file. QoS 0 and the records no acknowledgement waits for reach the file within the
  timer's second. Measured on this machine (4 cores, SyncWrites, QoS 1 to a session
  away): 4 publishers from 1520-1560 to 1925-2070 messages per second, and a publisher
  with no journal record next to them from 380-425 to 710-962.
  A write starts at the end of the last whole record, so one that failed is written
  over, never followed by records the next start would cut off; and a compaction whose
  journal file cannot be opened again after the swap leaves the journal to open it at
  the next Sync instead of raising an access violation.

- **Faster MQTT-SN gateway on long queues: taking a batch of 32 messages from a session's queue, or giving one back, costs the batch, not the whole queue, under the broker's lock** (2026-11-28 – tempraturbo)

- **Faster MQTT broker under load: routing, acknowledgements and retained messages no longer walk every subscriber, message in flight or retained message under the broker's lock** (2026-11-28 – tempraturbo)
  - Route marks the sessions a message already targets, so overlapping subscriptions of one session merge in O(1) instead of a search of every target (O(N^2) per message). 5000 sessions with two overlapping subscriptions: 26.4 ms per message before, 0.75 ms after.
  - Permissions split each rule's filter once, when it is set, and the topic of a message once for all its subscribers; '%u' and '%c' are compared in place, with no copy. With 20 rules: 29.6 ms per message before, 1.5 ms after.
  - Retained messages live in a tree of their topics: a SUBSCRIBE walks only the branches its filter matches. With 100 000 retained messages: 46.5 ms per SUBSCRIBE before, 0.04 ms after.
  - What a session has in flight is a list in order with an index by packet identifier, and the count on the wire is kept as messages come and go; the queue is a ring buffer. A client with Receive Maximum 65535: 20 000 QoS 1 messages it does not acknowledge took 2320 ms before and 177 ms after; their 20 000 PUBACKs in reverse order 2198 ms before and 46 ms after.
  - The 8 KB bitmap of packet identifiers of a session is made at the first identifier.

- **The job queue's keeper extends leases outside the queue's lock, so workers claim and start jobs while a slow store answers** (2026-11-27 – tempraturbo)
  A worker that ends a job while the keeper extends a lease waits for that one
  call, so it files the outcome with the lease the store holds.

- **The memory job store claims, finds and files jobs in O(log n): emptying a queue of n jobs no longer costs n squared under its lock** (2026-11-27 – tempraturbo)
  Ready and leased jobs sit in binary heaps ordered by time and arrival, with a
  hash index by Id and the arrival order for List, so the claim order is the one
  it was: the earliest time first, ties to the job that arrived first.

- **NgHttp2 engine: headers go through as UTF-8 pairs, the worker queue takes in constant time, and the client's DATA frames stop allocating** (2026-11-27 – tempraturbo)
  The server kept each header as a UTF-16 "name=value" line of a TStringList
  and turned it back to UTF-8 with Names and ValueFromIndex, which search for
  the '=' every time; the fields nghttp2 reads grew by one at a time and every
  name went through LowerCase on a string. Headers are UTF-8 name and value
  arrays now, the fields are sized once and the names an answer always carries
  are given once. The worker queue moved its whole list on every take; it moves
  a head now. The client made a stream per DATA frame (up to 16 KB): the poll
  thread and the caller swap two buffers instead.

- **Redis connections and WebSocket reconnections reuse one TLS context** (2026-11-27 – tempraturbo)
  Each pooled Redis connection and each reconnection of TRALWebSocketClient built a TLS context of its own, which on Windows copies the whole ROOT store certificate by certificate. TRALRedisClient now keeps one context for its connections and TRALWebSocketClient keeps the last one, both made again only when the SSL settings change.

- **TRALJSONBodyPlugin reads the body without taking it through UTF-16** (2026-11-27 – tempraturbo)
  Trim and LowerCase of the RTL converted the whole body (megabytes) and the content type to UTF-16 and back on Delphi just to see whether it starts with '{'; RALTrim and RALPosText read the bytes where they are.

- **IP lists and web sessions compare keys without the system locale** (2026-11-27 – tempraturbo)
  TRALStringListSafe, which the white, black, brute force and flood lists and
  the web sessions consult on every request under their lock, now compares as
  RALSameName does - ASCII letters folded, every other character as it is -
  instead of asking the operating system's locale comparison for each step of
  the search. It still ignores the case of 'A' to 'Z'.

- **Storages write and read JSON and CSV with far fewer allocations per value** (2026-11-27 – tempraturbo)
  The JSON writers join each pair in UTF-8 instead of through Format, which on
  Delphi turned every value of every record into UTF-16 and back, and escape a
  text straight from its bytes. JSON, CSV and BIN write a value's bytes where
  they are, with no copy into a TBytes. CSV writes each value straight into the
  stream, doubles quotes in one pass, and reads in blocks with a value buffer
  that doubles; TRALStorageCSV.ReadLine gives the values of a line as an array
  of StringRAL (TRALCSVValues) instead of a TStringList.

- **JSON text with accents is parsed without a round trip through UTF-16** (2026-11-27 – tempraturbo)
  A string token that is not ASCII is checked as UTF-8 where it is and copied,
  and TRALJSON.EncodeUTF8 and DecodeUTF8 check the bytes the same way, instead
  of decoding the text to UTF-16 and encoding it back to learn it was valid.
  The BSON reader and writer go through them for every string.

- **Make the MQTT broker write each PUBLISH from parts the message builds once, with no packet object or copy of the properties per subscriber (0.4 allocations per delivery instead of 7), and keep clean sessions out of its journal** (2026-11-17 – mobius1qwe)

- **Speed up the servers on RAL's socket loop with several I/O threads (MQTT broker, SMTP, POP3 and IMAP servers, balancer, NgHttp2): a thread now wakes each of the others once at the end of its pass instead of once per packet, so the MQTT broker on 12 threads went from 65 to 210 thousand messages per second and a fan-out to 100 subscribers from 135 thousand to 2 million deliveries per second** (2026-11-17 – mobius1qwe)

- **Change the IDE splash and about text to Pascal Rapid API Library** (2026-11-17 – mobius1qwe)

- **Document SCGI, uwsgi, SignalR, GraphQL and LiveBindings in the agent skills** (2026-11-16 – mobius1qwe)

- **Improve TRALMailMessage writing: the text and HTML bodies are checked and copied in one pass over the bytes, so a 100 KB message is written about seven times faster (0.18 ms instead of 1.2 ms) and TRALSMTPClient sends more messages per second** (2026-11-13 – mobius1qwe)

- **Merge branch '2.0' of github.com:OpenSourceCommunityBrasil/PascalRAL into 2.0** (2026-11-06 – mobius1qwe)

- **Merge remote "origin/dev"** (2026-10-24 – mobius1qwe)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2026-10-13 – mobius1qwe)

- **Merge remote-tracking branch 'remotes/origin/dev' into 1.3-plugin** (2026-10-08 – mobius1qwe)

- **Merge remote-tracking branch 'remotes/origin/dev' into 1.3-plugin** (2026-10-05 – mobius1qwe)

- **Merge remote-tracking branch 'origin/dev' into 1.3-plugin** (2026-10-05 – mobius1qwe)

- **Stop counting a client's first request as a flood, and answer 400 to a multipart body with no part** (2026-10-04 – tempraturbo)
  Flood protection measures an interval from a client's second request on. The
  first one measured zero against the stamp of the list entry made for it, so
  with rsoFloodProtection on every client's first request was refused with 403.
  A body declared multipart/form-data that yields no part and has no close
  delimiter - no boundary in the Content-Type, one the body never uses, a first
  part cut short - is answered 400 before any route runs, with
  emMultipartNoPart. It used to reach the route with empty params.
  TRALParams.BodyError says why, and TRALMultipartDecoder reports PartCount and
  Closed. An empty form is still accepted. Sagui cannot tell: libmicrohttpd
  parses multipart itself.

- **Stop copying bodies and repeating work on every request** (2026-10-04 – tempraturbo)
  A body reaches the engine as the param holds it: a file as a TRALFileStream,
  text as a TRALBufferStream over the string, a shared buffer as a twin.
  EncodeBody copied the whole value first - a file included - and a compressor
  then held that copy and its own output at once. TRALParam.OpenFile shares the
  file with writers (fmShareDenyNone), so a later version can be published while
  answers are going out.
  Bytes compressed already - images but SVG, audio, video, archives, web fonts -
  are not compressed again: ProcessCommands leaves the coding off for a lone
  body of such a type, a route's answer included, and a client sends such an
  upload plain.
  The coding picked from Accept-Encoding is matched in place and kept until the
  header or the registered compressors change. The MIME lookup is a hash table,
  which finds an extension with a hyphen or an underscore that the old binary
  search could miss. The CORS Allow-Headers text is kept until the list changes,
  joined with commas as written, where DelimitedText quoted an item holding a
  blank. An ASCII header block skips the UTF-8 to UTF-16 round trip, POSIX keeps
  /dev/urandom open, and route matching returns at once when there are no routes.
  netHTTP, MsQuic and Kwik keep their transport and connection keys until what
  they are made of changes, CertPolicyKey included; netHTTP finds each private
  field by RTTI once per process and takes its pool lock only for a shared h2
  transport that answered 1.x. The QUIC frame takes a 64-bit body length,
  checked against its limit.
  DBWare: the result of opensql, the answer of the SQL cache and what the
  memtables and the DAO read travel without the three copies they used to make;
  100 MB of result peaked near 400 MB on the server.

- **Speed up param parsing, lookups and route matching** (2026-10-03 – tempraturbo)
  - The name index of TRALParams is always on: built with the first param and
  doubled as the list grows, so a name is looked up one way whatever the
  size of the list. A param keeps its hash and its place in a chain kept in
  creation order, so the first param of a name is still the one found; a
  param that gets its name, from ParamName or from Content-Disposition,
  enters the index then, and growing the table only relinks what is there.
  Get and GetKind take the name by const. 20 000 query params went from
  2.3 s to 16 ms.
  - A param parsed or stored costs one hash of its name, and AppendParamsText
  cuts name and value straight from the text: with DecodeURL answering the
  string itself when there is nothing to decode, a query or form param went
  from eight allocations to three.
  - Route matching keeps each route's path split (UpdateSegments) and splits
  the request once: it used to build two TStringLists and parse both paths
  for every route on every request.
  - The multipart decoder copies each line's own bytes instead of converting
  the whole 64 KB buffer per line; EncodeURL, EncodeHTML, DecodeHTML and
  OnlyNumbers build their result in one allocation, and DecodeHTML keeps a
  lone '&' and the text after it.

- **Merge remote-tracking branch 'remotes/origin/dev' into 1.3-plugin** (2026-09-29 – mobius1qwe)

- **Offer each engine package only the platforms it can serve** (2026-09-21 – tempraturbo)
  The three lists said whatever the template they were copied from said. MsQuic
  listed Android, where its library has no binary anybody publishes; OkHttp and
  Kwik listed Windows, Linux and iOS, where neither of them runs at all. What
  the IDE offers as a target should be somewhere the engine works.
  KwikRAL     Android, Android64, Win32
  OkHttpRAL   Android, Android64, Win32
  MsQuicRAL   Win32, Win64, Win64x, Linux64, OSX64, OSXARM64
  Win32 stays on the two Android ones on purpose, and it is not an oversight: a
  design package is loaded by the IDE, which is Win32, so without that target
  the package cannot be built or installed - and then the engine name never
  reaches the EngineType editor, which is the one thing it exists for there.
  macOS on MsQuic is the target, not a promise: MsQuicLoad still refuses to load
  under Darwin, because the status codes there are not the errno values the
  tables translate and misreading every status is worse than saying no. The
  platform is listed for when those tables cover it.
  Also states in CLAUDE.md that four engines share a transport, not three -
  Kwik joined netHTTP, OkHttp and MsQuic and the sentence had not caught up.

- **Merge remote-tracking branch 'remotes/origin/1.2-plugin' into dev** (2026-09-20 – mobius1qwe)

- **Make smAsync the default mode of the mORMot2 server** (2026-09-20 – tempraturbo)
  One thread per kept-alive connection does not scale: six hundred connections
  became six hundred threads, and each stack costs memory before it costs CPU.
  smAsync runs an event loop - IOCP on Windows - and is the mode every
  measurement of this engine was ever taken in.
  The constructor and the property's default directive now carry the same value,
  which is what keeps the Object Inspector honest: streaming skips a property
  whose value equals its default, so the two disagreeing makes the component run
  with one value while the inspector shows another.
  Upgrading: a .dfm saved while smThreads was the default has no Mode line at
  all, for exactly that reason, so those forms start running in smAsync. Anyone
  who picked smAsync deliberately has the line written and sees no difference.

- **Merge remote-tracking branch 'remotes/origin/1.2-plugin' into dev** (2026-09-19 – mobius1qwe)

- **Ship the OkHttp jars with the engine and document wiring a client** (2026-09-15 – tempraturbo)
  The engine names two jars in PackageDependency and neither was in the tree, so
  nobody could use it without hunting them down: okhttp itself now travels with
  the engine, next to the bridge built from the sources beside it. OkHttp is
  Apache 2.0 and is redistributed unmodified, with the attribution in the README.
  The README walks through what a client has to do - copy both jars, declare them
  as JavaReference, link the unit in and set EngineType - and is explicit about
  what this engine is not: Android only, Delphi only, and without a design-time
  package of its own, since a JNI bridge has no meaning on Lazarus/FPC.

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2026-09-08 – mobius1qwe)

- **Merge remote-tracking branch 'origin/dev' into dev** (2026-09-07 – tempraturbo)

- **Merge remote-tracking branch 'origin/dev' into dev** (2026-09-07 – tempraturbo)

- **Rename the Portuguese identifiers and comments introduced since 31/08 to English** (2026-09-06 – tempraturbo)
  PascalRAL is a global project and its sources are in English. The work
  of the last week left 27 Portuguese names behind - locals, fields, a
  parameter, a global and two methods - plus a few comments; all renamed
  with the same meaning: IsSocketError, SocketIsDead, Reconnect,
  FSocketReused, vReusing, vRetry, vAttempt, vStart (fpHTTP and Indy
  clients); vRepeat, vTriedToken, vList, vPending, vMainThread, vAnswer,
  vRemaining (RALClient); ACompressMultipart, vFile, vTail, vDashes,
  vClose, vLast, vSize (RALParams); vEnd (AES, URL coder); vCode, vError
  (netHTTP); gFirebirdPinned (sqldb); PublishRoute (Swagger); vReplace
  (FireDAC memtable). The older tratarExcecao of the fpHTTP and netHTTP
  clients became HandleException in the same pass. Translations of the
  messages in ralconsts_ptbr and ralconsts_eses are on purpose and stay.

- **Make multipart bodies survive the Sagui engine** (2026-09-04 – tempraturbo)
  libsagui hands every multipart body to its upload machinery, and that machinery
  materialises only the parts that name a file. RAL named none of them, so typed
  params, plain bodies and cookies reached the handler empty on a server that
  answered 200 and looked healthy. Every part now carries a filename, falling
  back to its own name.
  The engine also never installed upload callbacks, while
  TRALSaguiUploadMap.AppendToParams already cast the upload handle to TStream -
  a cast that could not be true. The callbacks are here now, each part backed by
  a TMemoryStream, which also spares a temporary file per request.
  A compressed multipart body cannot work on that path at all: libmicrohttpd
  parses the parts before any decompression layer exists. Multipart REQUESTS
  therefore go out uncompressed, and Content-Encoding says so. Responses are
  untouched - what reads those is RAL's own client, which decompresses first - so
  they keep compressing, and the negotiation contract with them is unchanged.
  DecodeBody now decides by the bytes instead of the flag: a body that already
  starts with a delimiter is not inflated. Two TRALParams in one process are both
  born with CompressType = gzip and no header connects them, and senders from
  before this change still send their multipart compressed - a deflate stream
  opens with 0x1F 0x8B and only a plain one opens with two dashes, so both cases
  land right.
  Sagui goes from aborting the run to completing it: 368 cases, and what still
  fails is the AES transport, where an encrypted body is likewise still declared
  multipart. Indy x Indy, mORMot2 x netHTTP and mORMot2 x mORMot2 stay at
  1046/1046.

- **Merge remote-tracking branch 'origin/dev' into dev** (2026-09-02 – tempraturbo)

- **Reconnect instead of retrying on a dead keep-alive socket** (2026-09-02 – tempraturbo)
  KeepConnection is what makes fphttpclient reuse a connection; the header on its
  own does nothing. It was assigned once in the constructor, so a client with
  KeepAlive turned off stopped sending the header while still reusing the socket.
  It now follows Parent.KeepAlive on every request.
  The second half matters more. When the server closes a kept-alive connection the
  next write raises EWriteError, and retrying on the same socket raises it again -
  BeforeSendUrl spent all of its attempts that way and reported failure against a
  server that was answering fine. Clearing KeepConnection in the error path makes
  fphttpclient disconnect, so the retry opens a fresh socket.
  This is what made the JWT flow look broken on fpHTTP: the token request left the
  connection closed and every attempt at the real request died on it.

- **Merge remote-tracking branch 'origin/dev' into dev** (2026-09-02 – tempraturbo)

- **Let the driver choose a connection charset instead of leaving it blank** (2026-09-02 – tempraturbo)
  TRALDBModule built its FireDAC and sqldb connections without any charset, so
  Firebird refused accented text with "Malformed string" - the DBWare stack could
  not store a single accented character, and nothing in the component let anyone
  configure it.
  TRALDBBase gains a CharacterSet property, published on TRALDBModule. Empty no
  longer means "leave it unset": the driver picks, and for Firebird that is UTF8.
  A legacy base in another charset can still point it elsewhere.

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2026-09-02 – tempraturbo)

- **Make ctDeflate mean raw deflate on Delphi too** (2026-09-02 – tempraturbo)
  TRALCompressZLib is written once per compiler and the two halves disagreed.
  Delphi sent ctDeflate through the same branch as gzip, so it framed the stream
  with windowBits 31 - gzip - while the header still announced "deflate". FPC
  writes raw deflate for that format, which is what the wire name means, so gzip
  interoperated across compilers and deflate never did.
  Delphi now maps ctDeflate to windowBits -15 on both compression and
  decompression, matching FPC's skipheader path. For the same input the two
  compilers produce byte-identical output.
  Nobody noticed because deflate carries the lowest CompressWeight and is never
  picked by GetBestCompress while gzip is registered - it only shows up when a
  client asks for it explicitly.

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2026-09-01 – tempraturbo)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2026-09-01 – mobius1qwe)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2026-08-31 – tempraturbo)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2026-08-31 – tempraturbo)

- **pool exhaustion now answers HTTP 429 instead of 503** (2026-08-31 – tempraturbo)
  TRALDBModule.AnswerException maps ERALDBPoolTimeout to 429 Too Many
  Requests, which describes the situation better than 503: the server is
  up, the caller just asked for more concurrent connections than the pool
  allows.
  Along with it: the HTTP_TooManyRequests constant in RALConsts, the
  SError429/SError429Page strings in the three language includes, and the
  matching default response page in TRALResponsePages. The 503 constant,
  strings and page stay untouched.

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2026-08-27 – Fernando Castelano Banhos)

- **- modulo pascal_brotli atualizado** (2026-08-27 – Fernando Castelano Banhos)

- **- Adicionado path para localizar static libs** (2026-08-27 – Fernando Castelano Banhos)

- **- Adicionado search path para static lib** (2026-08-27 – Fernando Castelano Banhos)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2026-08-23 – mobius1qwe)

- **- correção do package ralbrotlicompress, para aceitar statics links - correção do arquivo PascalRAL.inc diretivas RALApple** (2026-08-04 – Fernando Banhos)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2026-07-31 – Fernando Castelano Banhos)

- **- melhorado pesquisa de mimes para MAC - melhorado pesquisa de mimes para Linux** (2026-07-31 – Fernando Castelano Banhos)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2026-07-30 – Fernando Castelano Banhos)

- **Merge remote-tracking branch 'remotes/origin/master' into dev** (2026-07-25 – mobius1qwe)

- **Merge remote-tracking branch 'remotes/origin/master' into dev** (2026-07-24 – mobius1qwe)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2026-07-24 – mobius1qwe)

- **Merge remote-tracking branch 'remotes/origin/master' into dev** (2026-07-21 – mobius1qwe)

- **ai: melhoria de arquivos de agentes com novas instruções** (2026-07-13 – mobius1qwe)

- **refactor: modificação inicial de estrutura de nova versão** (2026-07-13 – mobius1qwe)

- **Merge remote-tracking branch 'remotes/origin/master' into dev** (2026-07-13 – mobius1qwe)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2026-07-13 – mobius1qwe)

- **Update versionin RALConsts** (2026-07-12 – Mobius One)
  Updated version

- **Docs: Update README.md READMEES.md READMEPT.md** (2026-06-25 – mobius1qwe)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2026-06-25 – mobius1qwe)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2026-06-25 – mobius1qwe)

- **docs: Ajuste de pasdoc para versão mais nova do pasdoc** (2026-05-30 – mobius1qwe)

- **docs: Ajuste de arquivo-fonte pasdoc** (2026-04-20 – Mobius One)

- **Merge remote-tracking branch 'remotes/origin/master' into dev** (2026-04-20 – Mobius One)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2026-04-20 – Mobius One)

- **Merge remote-tracking branch 'remotes/origin/master' into dev** (2026-04-20 – Mobius One)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2026-04-18 – Mobius One)

- **Merge pull request #121 from fortesm/dev** (2026-03-18 – Mobius One)
  função aninhada (nested funcion).

- **Apply suggestion from @mobius1qwe** (2026-03-18 – Mobius One)

- **função aninhada (nested funcion). Centraliza criação. Reduz duplicação. Mantém escopo local. Não alterar comportamento. Mantém DRY (Dont Repeat Yourself).** (2026-03-18 – Marcelo Fortes)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2025-12-14 – Fernando Banhos)

- **- correção de typo (erro na digitacao da classe)** (2025-12-14 – Fernando Banhos)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2025-12-12 – Fernando Castelano Banhos)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2025-12-12 – Fernando Castelano Banhos)

- **- correção de saida da cripto para string** (2025-12-12 – Fernando Castelano Banhos)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2025-12-12 – Fernando Castelano Banhos)

- **- correção de merge do git** (2025-12-12 – Fernando Castelano Banhos)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2025-12-08 – Mobius One)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2025-11-29 – Mobius One)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2025-11-26 – Mobius One)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2025-11-23 – Mobius One)

- **Merge remote-tracking branch 'remotes/origin/master' into dev** (2025-10-25 – Mobius One)

- **AV em perda de conexão com o endpoint. Simular, tirar cabo de rede.** (2025-10-03 – ANTONIO GOMES)

- **AV em perda de conexão com o endpoint. Simular, tirar cabo de rede.** (2025-10-03 – ANTONIO GOMES)

- **Update README.md** (2025-09-17 – Mobius One)

- **Merge remote-tracking branch 'remotes/origin/dev'** (2025-09-11 – Mobius One)

- **Merge remote-tracking branch 'remotes/origin/dev'** (2025-08-18 – Mobius One)

- **- Correção de compilação para Lazarus para usar type helper ao invés de record helper  - Mudança do Helper de base64 para RALTypes, por padronização do código  - Ajuste de versionamento** (2025-06-26 – Mobius One)

- **- Correção de parse para params x-www-form-urlencoded cujo value é vazio  - Pequena otimização do parse melhorando um pouco o tempo de resposta dos servers  + Adição de função para devolver os params como um JSONObject: Params.AsJSON** (2025-06-23 – Mobius One)

- **Update config.yml** (2025-06-19 – Mobius One)

- **- Criação de uma classe intermediária para facilitar exportação de criptografia do pacote, RALHashes.pas #78  * Ajuste em todas as classes para trocar RALHashes -> RALHashBase  - Correção de IntegerOverflow nas hashes SHA  * Ajuste de mensagem de erro referente às classes de criptografia e hash  + Tratamento de entrada para evitar Invalid Pointer e Rangecheck Error  - Ajuste de versionamento** (2025-06-14 – Mobius One)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2025-06-14 – Gustavo Souza)

- **- Correção de erros na criptografia;** (2025-06-14 – Gustavo Souza)

- **- Merge Dev -> Master  - Ajuste versionamento** (2025-06-13 – Mobius One)

- **- ajuste no server FPHttp para o max de conexoes permitidas pelo operacional - ajuste no server indy e sagui colocando as procedures para o protected - ajuste no server indy nas propriedades ListenQueue e MaxConnections acessando diretamente no motor** (2025-06-04 – Fernando Castelano Banhos)

- **- Ajuste de versionamento  + Exportação de propriedades para ajuste fino de limites no Indy, FpHttp e Sagui  - Correção de nomenclatura de arquivo de strings pt-br** (2025-06-04 – Mobius One)

- **- melhoria na ordem da propriedade do CompressType - mudança no tipo da propriedade DatabaseLink do TRALDBModule de StringRAL para String** (2025-05-11 – Fernando Castelano Banhos)

- **- mudança no tipo da propriedade EngineType do RALClient de StringRAL para String** (2025-05-11 – Fernando Castelano Banhos)

- **- adicionado compress type ctNone na lista de compressao dos componentes RALServer e RALCliente - correção de AV para descompressão de stream com size = 0** (2025-05-11 – Fernando Castelano Banhos)

- **- ajuste de versionamento** (2025-04-16 – Fernando Castelano Banhos)

- **- melhoria na adição de units requeridas pelo TRALClient, adicionando na unit correta** (2025-04-16 – Fernando Castelano Banhos)

- **- Ajuste de conversões implícitas.  * Ajuste de strings hardcoded para resource permitindo que sejam localizadas.  * Tradução de strings nos recursos.** (2025-03-29 – Mobius One)

- *** Ajuste de versionamento pra permitir controle por diretivas** (2025-03-27 – Mobius One)

- **- Adaptações nas classes Compress para facilitar a expansão futuras, padronizando os fontes como foi feito com as classes TRALClient e TRALDBWare** (2025-03-26 – Fernando Castelano Banhos)

- *** Correção de versionamento** (2025-03-25 – Mobius One)

- **- Correção de erros internos do Sagui com content de tamanho zero ou stream inválido  - Prevenção de erro de compactação em ZLib se caso o conteúdo a ser compactado for zero** (2025-03-25 – Mobius One)

- **-  melhoria na funcao RALCPUCount** (2025-03-21 – Fernando Castelano Banhos)

- **- Correção de Target de pacote pra win32 pra funcionar por padrão com todas as IDEs Delphi.  - Corrigidos package Indy e Synopse.** (2025-03-19 – Mobius One)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2025-03-19 – Mobius One)

- *** Atualização de versão para 0.11.0-2  * Atualização de package sagui pra versão 3.5.2  * Ajuste de wizard e arquivos .dproj para funcionar com Delphi 12.3  * Ajuste de wizard pra funcionar com IDE 64b 12.3  * Ajuste no SynopseServer para encerrar corretamente o socket  * Ajuste de documentação no RALServer** (2025-03-19 – Mobius One)

- **- Removido componentes DBLinks (TRALDBFireDACLink, TRALDBZeosLink, TRALDBSQLDBLink) - Propriedade DatabaseLink do componente TRALDBModule, modificada e adaptada automaticamente aos Drivers - Ajustes no pacote RALDBPackage do Lazarus - Adaptações para o componente TRALDBModule funcione sem os DBLinks** (2025-03-18 – Fernando Castelano Banhos)

- **- correção do Server Sagui para aceitar compressão - correção do Server Sagui para capturar o payload (body) corretamente - correção da descompressão gzip para Delphi** (2025-02-26 – Fernando Castelano Banhos)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2025-02-25 – Fernando Castelano Banhos)

- **+ Criação de ícone para ClientRAL unificado  - Ajuste de arquivos de recurso pra incluir as modificações dos clientes  - Adição de uma condição pra usar o valor direto da ARoute se BaseURL tiver vazio, simplificando chamadas GET** (2025-02-17 – Mobius One)

- **- Adaptações para RALCliente funcionar - Correção de alguns leaks ao clonar RALRequest** (2025-02-14 – Fernando Castelano Banhos)

- **- RALNetHttp e RALDBFiredacDAO adaptado com o novo RALClient - Criado para Delphi e Lazarus funçoes para auto declarar as classes dos Engines   conforme selecionado** (2025-02-13 – Fernando Castelano Banhos)

- **- Unificado RALClienteMT e RALCliente - Mudanças e Adaptações nos clientes Indy, fpHTTP, Synopse - Adaptações das mudanças para a classe TRALDBConnection** (2025-02-13 – Fernando Castelano Banhos)

- **- Correção de compatibilidade de plataformas no pacote BSON em design-time para Delphi  * Atualização de versionamento** (2025-01-24 – Mobius One)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2025-01-24 – Fernando Castelano Banhos)

- **Merge remote-tracking branch 'remotes/origin/dev'** (2025-01-06 – Mobius One)

- **- Removido submodule brookframework.** (2025-01-06 – Mobius One)

- **- Atualização de submodule.  - Removido submodule brookframework.  + Adição de libsagui untracked para instalação do SaguiRAL.** (2025-01-06 – Mobius One)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2024-11-27 – Mobius One)

- **- Atualização de versão para 0.10.0.  - Mudança estrutural dos pacotes movendo pacote Storage para a base do projeto.  - Criação de categoria própria dos Storages, "RAL - Storage" na paleta de componentes.  - Atualização dos caminhos das imagens de ícone dos componentes.  - Ajuste de dependências de pacotes para incluir a mudança de caminho dos Storages.  - Removida dependência do DBPackage pra instalar os Storages que podem ser usados sem depender de DBWare.** (2024-11-27 – Mobius One)

- **- Correção de versionamento** (2024-11-24 – Mobius One)

- **- Conversão de RALMIMETypes para Singleton para reduzir tempo de carga  - Ajuste de coleta de MIMETypes do sistema otimizando a carga** (2024-11-24 – Mobius One)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2024-11-11 – Gustavo Souza)

- **- Correção dos AVs em Exceptions (lifetime);** (2024-11-11 – Gustavo Souza)

- **- correção no indy client, retornando todos os exceptions** (2024-11-11 – Fernando Castelano Banhos)

- **- correçao multipart encode, charset com chars NUL** (2024-11-09 – Fernando Castelano Banhos)

- **-- correção do multipart decode, erro de charset** (2024-11-09 – Fernando Castelano Banhos)

- **- Ajuste de versionamento** (2024-11-06 – Mobius One)

- **+ Pacote Storage BSON para trafegar outro tipo de dados além de binário, JSON ou CSV, para Delphi e Lazarus.  * Ajuste dos pacotes, libpaths e outros ajustes menores no Delphi.  * Atualização do project group no Lazarus pra incluir o pacote BSON.** (2024-11-06 – Mobius One)

- **- correção do CustomDateTimeFormat** (2024-11-04 – Fernando Castelano Banhos)

- *** Ajuste de versionamento** (2024-11-01 – Mobius One)

- **- Atualização de Submódulo ZSTD** (2024-11-01 – Mobius One)

- **- correção para Swagger e Postman Exporter, nao funcionavam no Delphi Linux** (2024-11-01 – Fernando Castelano Banhos)

- **- Cprreção de versionamento** (2024-10-31 – Mobius One)

- **- Correções de instalação no Linux** (2024-10-31 – Mobius One)

- **- Propriedade Storage dos MemTable revertida para TRALDBStorageLink - Adaptações no Server (DBModule) para exportar o resultado conforme storage requisitado pelo Client** (2024-10-30 – Fernando Castelano Banhos)

- **- RALTypes.pas -- Movida TRALStringStream para unit RALStream -- funcoes StringToBytes e BytesToString renomeadas para StringToBytesUTF8 e BytesToStringUTF8** (2024-10-29 – Fernando Castelano Banhos)
  - RALStream.pas
  -- Função StringToStream reformuda, não converte para utf8
  -- Função StringToStreamUTF8, converte uma string para TRALStringStream (utf8)

- **- RALTypes -- novo type UInt64RAL, para alguns delphi mais antigos** (2024-10-28 – Fernando Castelano Banhos)
  - RALHashes.pas, RALMD5.pas, RALSHA2_32.pas, RALSHA2_64.pas, RALBase64.pas, RALStream.pas
  -- adaptações para o nome type UInt64RAL

- **- correção de estouro de "index of bounds", ao usar Delphi e Lazarus** (2024-10-28 – Fernando Castelano Banhos)

- **- Ajuste de versionamento do pacote** (2024-10-27 – Mobius One)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2024-10-25 – Mobius One)

- **- Correção de diretiva em RALTools para compilar para FMX Linux  * pequena otimização em RALDBTypes reduzindo chamadas a Pos  * Atualização de arquivo pasdoc.pds com as novas units desde a última versão.** (2024-10-25 – Mobius One)

- **- correção para FireDAC, assign fields e fields do servidor - melhorias no setactive do Zeos, para não entrar em loop - mudanças na funcao RALFieldTypeToFieldType sftString -> ftWideString e sftMemo -> sftWideMemo** (2024-10-25 – Fernando Castelano Banhos)

- **- correção para nao enviar nulos no updateSQL** (2024-10-25 – Fernando Castelano Banhos)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2024-10-25 – Mobius One)

- **- adicionado novos parametros para conexao dbware com sqlite** (2024-10-24 – Fernando Castelano Banhos)

- **- RALFDMemTable -- Correção de loop ao buscar dados do servidor dbware** (2024-10-23 – Fernando Castelano Banhos)
  - RALDBFiredac
  -- correção para SQLite, stringmode Unicode

- **- PascalRAL.inc -- Adicição de alguns defines para facilitar no desenvolvimento** (2024-10-20 – Fernando Castelano Banhos)
  - RALTypes.pas
  -- adaptações das novas diretivas incluidas no PascalRAL.inc
  - RALDBStorageCSV.pas
  -- adaptações das novas diretivas incluidas no PascalRAL.inc
  -- adicionado propriedade de exportação usando UTF8BOM

- **- RALTypes.pas -- TRALStringStream criado funcoes de WriteString, WriteBytes, WriteStream** (2024-10-20 – Fernando Castelano Banhos)
  - RALDBStorageCSV.pas
  -- WriteStringToStream usando encoding UTF8 para escrever no Stream

- **- Correção de conversão de campos memos para unicode** (2024-10-20 – Fernando Castelano Banhos)

- **- RALRequest.pas -- TRALServerRequest, GetRequestText aplicado conversao de charset** (2024-10-20 – Fernando Castelano Banhos)
  - RALTypes.pas
  -- Correção de TRALStringStream.DataString, Posicionando Stream da Posicao 0
  - RALDBStorageJSON.pas
  -- Conversão de charset na exportação do json para unicode
  - RALDBStorageCSV.pas
  -- Pequenas correções e melhorias

- **- Correçao do ResponseText, agora trazendo o UTF8 convertido** (2024-10-19 – Fernando Castelano Banhos)

- **- Acertos de Charset UTF8 - Correção no RALPostmanExporter.pas, quote na palavra "token"** (2024-10-19 – Fernando Castelano Banhos)

- **- Correção de compilação para Lazarus  + Pacote de grupo de projetos para Lazarus, facilitando instalação.** (2024-10-16 – Mobius One)

- **- Correção de compatibilidade com FireDAC(AnyDAC) para Delphi XE2, contribuição de Endrigo Rodrigues  - Ajuste de dependências de pacotes e plataformas juntamente de dependências para compatibilidade com FireDAC do Delphi XE2** (2024-10-15 – Mobius One)

- **- Ajuste de dependência de pacotes e search paths** (2024-10-15 – Mobius One)

- **- Correção de compatibilidade para Delphi XE2, com auxílio do Endrigo.  - Conversão de units UTF-8 com BOM para sem BOM.** (2024-10-15 – Mobius One)

- *** Ajustes de compatibilide com Delphi XE2, contribuições de Endrigo** (2024-10-14 – Mobius One)

- **- correção de mais defeitos causados pela mudança na StringRAL para widestring - retirado a TRALStringStream e retornado para TStringStream - mudança na funcao StreamToString** (2024-10-11 – Fernando Castelano Banhos)

- **- Ajuste de diretiva FMX pra detectar o FMX em delphis XE3 ou superior  - Ajuste de Wizard Standalone Lazarus para incluir a dependência da LCL** (2024-10-03 – Mobius One)

- **- Correção de Abstract Error em DBConnection** (2024-09-17 – Mobius One)

- **+ cláusula de *.lps em gitignore pra não subir arquivo temporário  * Ajuste no README com ícone novo do Discord e ajuste do texto** (2024-09-14 – Mobius One)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2024-09-11 – Mobius One)

- **- Adição de unit faltante no pacote principal  - Ajuste de dependências de pacotes Lazarus  - Correção de compatibilidade com nova versão do mORMot2  - Correção de uses em templates do wizard  - Reforma para forçar UTF8 internamente nas Streams do componente  - Ajuste de compatibilidade com Delphi 10.0 Seattle** (2024-09-11 – Mobius One)

- **- Adaptação para CGI no Delphi, aceitando compilar em outras plataformas** (2024-09-10 – Fernando Castelano Banhos)

- **- Wizard CGI para Delphi** (2024-09-09 – Fernando Castelano Banhos)

- *** Atualização de arquivo de fontes de ícones** (2024-09-09 – Mobius One)

- **- Pacote CGI Register** (2024-09-09 – Fernando Castelano Banhos)

- **- Novo Pacote CGI** (2024-09-09 – Fernando Castelano Banhos)

- **- separado pacote PascalRAL em dois: PascalRAL e PascalRALDsgn - Pacote CGI remontando** (2024-09-09 – Fernando Castelano Banhos)

- **+ Unit Compress faltante do pacote principal no Lazarus  - Correção de compatibilidade com Delphis anteriores ao 10.1 com o BufferedFileStream** (2024-09-05 – Mobius One)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2024-09-03 – Fernando Castelano Banhos)

- **- RALCriptoAES.pas -- Removido uses Dialogs** (2024-09-03 – Fernando Castelano Banhos)
  - RALCGIServer.pas
  -- CGI remodelado para Delphi e Lazarus

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2024-09-03 – Mobius One)

- **- Correção de path no pacote bson pro Lazarus  - Remoção de dependência da LCL no pacote base para Lazarus** (2024-09-03 – Mobius One)

- **- server fphttp nao mostrada janela de autenticacao basic, quando usuario nao estava autenticado** (2024-09-02 – Fernando Castelano Banhos)

- **-- melhorias na velocidade de criptografia e descriptografia** (2024-08-30 – Fernando Castelano Banhos)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2024-08-27 – Fernando Castelano Banhos)

- **- RALDBZeosMemTable.pas -- corrição da funcao ZeosLoadFromStream, adicionado param TZMemTable** (2024-08-27 – Fernando Castelano Banhos)
  - corrigido criptografia em cliente e servidor

- **+ Arquivo de pacote faltante** (2024-08-26 – Mobius One)

- **+ Arquivos não inclusos no commit anterior** (2024-08-25 – Mobius One)

- **+ Submódulo BSON  + Pacote StorageBSON** (2024-08-25 – Mobius One)

- **- Correção de commit anterior, faltou incluir RALConsts nos uses** (2024-08-16 – Mobius One)

- *** Correção dos códigos HTTP restantes** (2024-08-14 – Mobius One)

- **-- correção para proteger de AV a funcao TRALJSONValue.AsString** (2024-07-25 – Fernando Castelano Banhos)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2024-07-25 – Mobius One)

- **- Remoção de unit inválida em DBPackage** (2024-07-25 – Mobius One)

- **-- correção no carregamento de fielddefs** (2024-07-23 – Fernando Castelano Banhos)

- *** Arquivo de fonte dos ícones novos** (2024-07-23 – Mobius One)

- **+ Ícones dos componentes DBWare novos  * Remodelagem dos ícones para um modelo novo  - Remoção de ícones não utilizados  * Correção dos fontes de ícones para incluir as mudanças  * Correção dos pacotes pra incluir os arquivos novos no Delphi  * Ajuste de descrição dos pacotes Lazarus  * Ajuste de dependências dos pacotes  * Ajuste de pacotes no Lazarus com arquivos novos e ícones novos  - Remoção de groupproj redundante** (2024-07-23 – Mobius One)

- **-- retirado resync do Zeos e Firedac, basta usar sem cacheupdates** (2024-07-21 – Fernando Castelano Banhos)

- **- Correções para funcionar em Delphi - Troca de Tipo QWord para UInt64** (2024-07-16 – Fernando Castelano Banhos)

- **- Limpeza e melhoria das units** (2024-07-16 – Fernando Castelano Banhos)

- **- RALDBBufDataset.pas -- Adicionado propriedade FieldInfo** (2024-07-16 – Fernando Castelano Banhos)
  - RALDBSQLDBLinkReg.pas
  -- Limpeza da unit

- **- Adaptações para compilar em Delphi** (2024-07-14 – Fernando Castelano Banhos)

- **- RALDBSQLCache -- classe criada para substituir TRALQueryStructure** (2024-07-14 – Fernando Castelano Banhos)
  - RALDBBase.pas, RALDBZeos.pas, RALDBSQLDB.pas
  -- renomeado propriedade DriverName para DriverType
  - RALDBModule.pas
  -- adaptacoes para a classe TRALDBSQLCache, substituido a TRALQueryStructure
  - RALDBBufDataset.pas
  -- adaptacoes para a classe TRALDBSQLCache, substituido a TRALQueryStructure
  -- alteração dos metodo OpenRemote para Open
  -- alteração dos metodo ExecSQLRemote para ExecSQL
  -- alteração dos metodo ApplyUpdatesRemote para ApplyUpdates
  - RALClient.pas
  -- diversas funcoes adicionadas parametro AExecBehavior = TRALExecBehavior, afim de trocar a execução pela chamada do metodo
  - RALTypes.pas
  -- Tipo TRALExecBehavior adicionado ebDefault

- **- RALServer.pas -- modificação para ServerStatus aparecer o DefaultPage qdo o mesmo for em vazio** (2024-07-12 – Fernando Castelano Banhos)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2024-07-11 – Fernando Castelano Banhos)

- *** Atualização de versão** (2024-07-11 – Mobius One)

- **- RALSwagger -- adicionado propriedade ShowCustomNames, para mostrar os names das rotas (json: summary) -- adicionado propriedade ServersUrl, para adicionar as urls do servidor** (2024-06-28 – Fernando Castelano Banhos)

- **- Wizard Form - Remodelado com Delphi7, para melhor adaptar a Delphi's Antigos** (2024-06-27 – Fernando Castelano Banhos)

- **- Limpeza nos fontes do Wizard - Correção do OpenDirectroy do Wizard Delphi** (2024-06-26 – Fernando Castelano Banhos)

- **- Packages Wizard prontos** (2024-06-26 – Fernando Castelano Banhos)

- **- Wizard Delphi e Lazarus pronto** (2024-06-26 – Fernando Castelano Banhos)

- **- Lazarus Wizard, ainda em Desenvolvimento - RALWEBModule.pas, correções para Lazarus** (2024-06-25 – Fernando Castelano Banhos)

- **- Correções de IFDEFs** (2024-06-24 – Fernando Castelano Banhos)

- **- Ajuste de pacote RALWizard.dpk.  - Ajustes de IFDEFs internos.  * Ajuste de internacionalização de dizeres no wizard form.** (2024-06-24 – Mobius One)

- **- Adaptações do engine CGI, com as modificações realizadas do RALServer** (2024-06-24 – Fernando Castelano Banhos)

- *** Melhoria de documentação do RALServer** (2024-06-18 – Mobius One)

- **+ Documentação de mais units  * Identação e revisão de documentação existente  * Atualização de versão para 0.9.7  * Conversão de strings hardcoded para constantes na RALConsts** (2024-06-10 – Mobius One)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2024-06-09 – Mobius One)

- **- RALRoutes.pas e RALServer.pas -- Removido ContentType da Rota e Response** (2024-05-27 – Fernando Castelano Banhos)
  - RALDBModule.pas
  -- Criado função GetTables e GetFields

- **- RALRoutes.pas -- Adicionado propriedade ContentType no TRALBaseRoute** (2024-05-20 – Fernando Castelano Banhos)
  - RALServer.pas
  -- Adaptação do ContentType da Route para TRALResponse

- **- RALToken.pas -- Melhorias na funcao TRALJWT.IsValidToken;** (2024-05-20 – Fernando Castelano Banhos)
  - RALRoutes.pas
  -- Movida propriedade Callback do TRALBaseRoute para public

- **- RALParams.pas -- Mudanca na funcao GetAsBoolean e SetAsBoolean** (2024-05-17 – Fernando Castelano Banhos)
  - RALServer.pas
  -- TRALModuleRoutes, nova propriedade Domain
  - RALDBModule.pas, RALDBStorageCSV.pas, RALDBZeosMemTable.pas
  -- Limpeza de variaveis nao utilizadas
  - RALSwaggerExporter.pas e RALSwaggerModule.pas
  - Adicionado propriedades SwaggerFile e PostmanFile, para o caso de um swagger modificado
  - Mudança da propriedade Version para SystemVersion, conflito com o TRALComponent
  - Mudança da propriedade Description para SystemDescription
  - Removido propriedade Route e adapatado com a propriedade Domain do TRALModuleRoutes

- **- RALServer.pas -- Mudança na função CanAnswerRoute do TRALModuleRoutes, para SubModule que nao é domain** (2024-05-17 – Fernando Castelano Banhos)
  - RALDBZeosMemTable.pas
  -- Iniciado o ApplyUpdatesRemote
  - RALSwaggerExporter.pas
  -- Adicionado controle de tag do Postman
  -- Adicionado propriedade TermsOfService e License
  -- Retirado propriedade Host
  -- RALSwaggerModule.pas
  -- Adicionado controle de tag do Postman
  -- Adicionado propriedade TermsOfService e License

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2024-05-13 – Fernando Castelano Banhos)

- **+ ícone do SwaggerModule  * Ajuste dos pacotes para incluir o novo ícone  * Ajuste interno de arquivos de ícones  * Atualização de fontes de ícones** (2024-05-13 – Mobius One)

- **- Novos icones convertidos para svg** (2024-05-13 – Fernando Castelano Banhos)

- **-- Adicionado linhas de favicon do swagger no index** (2024-05-13 – Fernando Castelano Banhos)

- **- remoção dos assets do swagger** (2024-05-12 – Fernando Castelano Banhos)

- **- removidas as rotas SwaggerUI, SwaggerUIBundle e SwaggerUIStandalone, os arquivos serao carregadas diretamente do respositorio do github** (2024-05-12 – Fernando Castelano Banhos)

- **- RALSwaggerModule.pas -- Adaptações para Delphi -- Removido o uso de arquivos resources** (2024-05-12 – Fernando Castelano Banhos)

- **- RALServer.pas -- Adicionado funcionado para validar se o SSL esta habilitado** (2024-05-12 – Fernando Castelano Banhos)
  - RALSwaggerExporter.pas
  -- Adicionado propriedade SwaggerModule e Host
  - RALSwaggerModule.pas
  -- Readaptado como responder somente rotas e arquivos do swagger

- **Merge remote-tracking branch 'remotes/origin/dev'** (2024-05-10 – Mobius One)

- **+ ícones de StorageCSV e StorageXML  * Ajuste de pacotes DBWare para Delphi e Lazarus para incluir o novo componente  * Atualização de ícones Storage para facilitar a distinção entre eles  * Atualização de arquivos de ícones .dcr e .lrs com novo ícone  * Atualização de fontes de ícones** (2024-05-10 – Mobius One)

- **- RALServer.pas -- Adicionado propriedade SubModule, para ler a lista dos sub modulos -- Adicionado funcao GetListRoutes no TRALModuleRoutes** (2024-05-08 – Fernando Castelano Banhos)
  - RALDBStorageCSV.pas
  -- Iniciado o LoadFromStream, ainda nao terminado

- **+ Adição de submódulo brookframework para libsagui  - Ajuste de pacote SaguiRAL no Delphi pra incluir o path da lib externa do libsagui  - Remoção do arquivo libsagui.pas da base do componente para usar da lib externa** (2024-05-03 – Mobius One)

- **- Correção de path em pacote NetHttpRAL e SynopseRAL do Delphi** (2024-05-03 – Mobius One)

- **- Remoção de ícones 16x16  * Atualização de ícones WebModule, DBModule, ícones dos componentes FireDAC e Zeos  * Atualização de arquivos de fontes de ícones dcr e lrs  - Remoção de arquivos de fontes desnecessários  * Atualização de pacotes Delphi e Lazarus das novas units DB  * Correção de import de lrs nas units de registro dos componentes** (2024-05-03 – Mobius One)

- **- RALJSON (.inc) -- Modificação na funcao AsString para nao trazer como a string 'null'** (2024-05-02 – Fernando Castelano Banhos)
  - RALDBStorageJSON.pas
  -- Correção para carregar mais rapido e mostrar no grid

- **- RALDBStorageJSON.pas -- Pequena correção no TRALDBStorageJSON_RAW.ReadFields** (2024-05-01 – Fernando Castelano Banhos)

- **- RALDBStorageJSON.pas -- Correção para procedure ReadRecords do TRALDBStorageJSON_DBWare** (2024-05-01 – Fernando Castelano Banhos)

- **- RALDBStorageJSON.pas -- Pequena Correção no ReadRecords do TRALDBStorageJSON_RAW** (2024-05-01 – Fernando Castelano Banhos)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2024-05-01 – Fernando Castelano Banhos)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2024-05-01 – Mobius One)

- **- Arrumado Pacote RALDBZeos para Delphi** (2024-04-28 – Fernando Castelano Banhos)

- **- RALClient.pas -- Mudança ExecuteThread, quando ebSingleThread dava erros no Lazarus** (2024-04-28 – Fernando Castelano Banhos)
  - RALDBModule.pas
  -- Refeita o modo de responta do ExecSQL
  - RALDBZeosMemTable.pas
  -- Criado event TRALDBOnError para alertar dos exceptions
  - RALDBSQLDB.pas
  -- Correção de units faltando, usadas do SaveFromStream

- **- Unit renomeada para nome maiusculo** (2024-04-27 – Fernando Castelano Banhos)

- **- Unit renomeada para nome maiusculo** (2024-04-27 – Fernando Castelano Banhos)

- **Update Submodules** (2024-04-27 – Mobius One)

- **- RALDBStorage.pas -- Remoneado variaveis FFieldsNames, FFieldsTypes e FFieldsFounds para FFieldNames, FFieldTypes e FFoundFields -- Adicionado TRALDBStorageBSONLink na constante cStorageLinkClass** (2024-04-27 – Fernando Castelano Banhos)
  - RALDBStorageBSON.pas
  -- Renomeado TRALDBStorageBJONLink pra TRALDBStorageBSONLink
  -- Adicionado RegisterClass no initialization

- **- variaveis FFieldsNames, FFieldsTypes e FFieldsFounds movidas para RALDBStorage.pas** (2024-04-27 – Fernando Castelano Banhos)

- **- RALDBStorageBSON -- Correção para fields nulos** (2024-04-27 – Fernando Castelano Banhos)

- **- Storages Exportando e Importando - RALMIMETypes - adicionado rctAPPLICATIONBSON para content-type BSON** (2024-04-26 – Fernando Castelano Banhos)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2024-04-26 – Fernando Castelano Banhos)

- *** Ajuste de dependências de pacotes forçando uso de versão correta** (2024-04-22 – Mobius One)

- **- Correção de tipo (GetInstaledList para GetInstalledList)** (2024-04-22 – Fernando Castelano Banhos)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2024-04-22 – Mobius One)

- **- Conversão de pacotes de compressão de Runtime-only para Runtime + Designtime para permitir modularização da compressão no Delphi.** (2024-04-22 – Mobius One)

- **- Correção da propriedade BaseURL, preenchendo com o StringList Editor clicando em Cancel** (2024-04-22 – Fernando Castelano Banhos)

- **- Correções para instalação do pacote PascalRAL em Lazarus, devido adaptações de properties editors BaseURL e CompressType** (2024-04-22 – Fernando Castelano Banhos)

- **- Ajuste de pacote zstd para Lazarus  + Criação de pacote brotli para Lazarus** (2024-04-22 – Mobius One)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2024-04-21 – Mobius One)

- **- Restauração de arquivos faltantes no ajuste de arquivos internos.  - Correção dos pacotes de compressão no Delphi pra adaptar à nova estrutura de arquivos.** (2024-04-21 – Mobius One)

- *** Atualização de submódulo ZSTD** (2024-04-21 – Mobius One)

- *** Ajuste de submódulos.  - Renomeio de pastas internas e ajuste de arquivos.** (2024-04-21 – Mobius One)

- **- RALRoutes.pas -- Adicionado propriedades de AllowURIParams e URIParams, para melhor controle das rotas** (2024-04-21 – Fernando Castelano Banhos)
  - RALCompressZStd.pas
  -- Removida função ZSTDIsLoaded

- **+ Criação de pasta "external" para as dependências externas, os binários ficarão no branch "externals".  * Atualização de groupproj pra forçar dependência caso instale os pacotes fora de ordem.  - Correção de incompatibilidade com Lazarus, ainda precisa determinar a forma de registrar as propriedades no Lazarus.  * Reorganização de arquivos internamente, migrando RALCompressBrotli.pas e RALCompressZStd.pas pras respectivas dependências externas.** (2024-04-20 – Mobius One)

- **- Correção do ContentDisposition, quando for html deve ser inline** (2024-04-14 – Fernando Castelano Banhos)

- **- RALParams.pas -- Adaptação da funcao AppendParamsUri para verificar se o param name ja existe - RALSynopseServer.pas -- Correção do server detectando todas conexoes como 127.0.0.1** (2024-04-14 – Fernando Castelano Banhos)

- **- RALRoutes.pas -- Aumento do peso para Params URI nao identificados** (2024-04-14 – Fernando Castelano Banhos)
  - RALServer.pas
  -- Correção de Free Notification no TRALModuleRoutes
  -- Melhoria na funcao CanResponseRoute do TRALModuleRoutes

- **- TRALClientInfo -- Adicionado propriedade Porta - RALDBStorage -- Movido propriedade CharCase do RALDBStorageJSON para RALDBStorage - RALIndyServer e RALSynopseServer -- Capturado propriedade porta no ClientInfo -- Resolvido captura de cookies** (2024-04-12 – Fernando Castelano Banhos)

- **- Formato do Json Float e Date em conformidade com padroes JSON** (2024-04-11 – Fernando Castelano Banhos)

- **- Limpeza da unit RALDBStorageJSON** (2024-04-10 – Fernando Castelano Banhos)

- **- DBStorage JSON adaptado para exportar em dois formatos** (2024-04-10 – Fernando Castelano Banhos)

- **Novo tipo TRALExecBehavior; Opção de Single ou Multi Thread no TRALClientMT; Opção de Single ou Multi Thread no TRALFDQuery;** (2024-04-05 – Gustavo Souza)

- **Ajustes para mudanças no client;** (2024-04-05 – Gustavo Souza)

- **-- Correção de propriedade IndexUrl faltante** (2024-04-05 – Fernando Castelano Banhos)

- **- Assets multithread convertidos para SVG - Assets server modificados, adicao de sombra** (2024-04-05 – Fernando Castelano Banhos)
  -- RALClient.pas
  - Modificado a propriedade BaseURL para TStringList
  - Removido a propriedade UseSSL
  - Removido procedure SetConnectTimeout, SetRequestTimeout, SetUseSSL, SetUserAgent do TRALClientHTTP
  - Adicionado propriedade IndexUrl para controlar qual das URLs da lista do BaseURL está ativa
  -- RALResponse.pas
  - Adicionado ErrorCode para capturar o erro de Socket na tentativa de conectar com o servidor
  - Reescrita da procedure Clear para limpar o ErrorCode
  -- Clientes Engines modificados para responder ErrorCode no Response
  -- RALCustomObjects.pas
  - Modificado procedure Clear para um procedure virtual

- *** Atualização de pacotes para Delphi 12.1** (2024-04-02 – Mobius One)

- *** Renomeio e correção de ícones de Brook -> Sagui** (2024-03-31 – Mobius One)

- **+ Ajuste de pacotes pra incluir clientes MT** (2024-03-31 – Mobius One)

- **- RALConsts.pas -- Respostas de HTML, modificadas pro padrao HTML5 - RALIndyServer.pas -- Problema de keep-alive resolvido** (2024-03-31 – Fernando Castelano Banhos)

- **- Correção do SaguiServer para testes de jMeter Lazarus Linux** (2024-03-31 – Fernando Castelano Banhos)

- **- Correção das chamadas do Critical Section; - Correção para subir Exception do IndyClient; - Inclusão do AException na procedure TRALThreadClientResponse; - Correção da criação e da chamada do TRALThreadClient; - Remoção do DoExecute e DoResponse do TRALThreadClient; - Criação do OnTerminateThread; - Alteração da resposta do Execute para o OnTerminateThread; - Detonante! Alucinante!** (2024-03-30 – Gustavo Souza)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2024-03-30 – Mobius One)

- **+ Ícones dos clientes MultiThread  * Ajuste dos fontes de ícones  * Atualização dos arquivos de recurso de ícone** (2024-03-30 – Mobius One)

- **- Adicionando Método OnResponse nas chamadas verbais do cliente multi-thread, ajudando a não clonar o obejto pai** (2024-03-30 – Fernando Castelano Banhos)

- **Melhorias na liberação de memória e multithread; Correção da execução do ExecSQLRemote para drivers que criam parâmetros ao inserir o texto SQL; Correção para retorno de erro no ApplyUpdatesRemote; Remoção de código não necessário; Inserção das quebras de linha que o Mobius tirou :-( ;** (2024-03-25 – Gustavo Souza)

- **- Ajuste de dependências de pacotes** (2024-03-22 – Mobius One)

- **- Início de identação em units DBFireDAC  - Correção de compiler em DBModule (Faltou ;)** (2024-03-19 – Mobius One)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2024-03-16 – Fernando Castelano Banhos)

- **Pequenas correções;** (2024-03-16 – Gustavo Souza)

- **- Ajustes de diretivas de MacOS e POSIX** (2024-03-14 – Mobius One)

- *** Ajuste de Saguiserver para mostrar corretamente o código de versão.  + Mensagem de erro caso não ache a libsagui ou não seja possível carregar.** (2024-03-12 – Mobius One)

- **- Ajustes de IFDEF para Linux e MacOS  - Atualização de versão** (2024-03-12 – Mobius One)

- **- Ajuste de compilação em Lazarus  - Ajuste de pacote sagui no Lazarus** (2024-03-12 – Mobius One)

- **- Setado Engine Sagui sem versão para que a propriedade nao fique em branco** (2024-03-12 – Fernando Castelano Banhos)

- **- Correção da Adaptação do ContentDisposition para Client fpHTTP** (2024-03-12 – Fernando Castelano Banhos)

- **- Correção no processamento de ContentDisposition nos Params - Melhorado e Adaptado os Clients Engines para repassar o valor do ContentDisposition** (2024-03-12 – Fernando Castelano Banhos)

- **- RALParams.pas -- ContentDisposition alterado para inline - RALSaguiServer.pas -- Praticamente finalizado - testes maiores** (2024-03-11 – Fernando Castelano Banhos)

- **- Adicionado ContentDisposition no Request e Response - Modificado EncodeBody e DecodeBody para ContentDisposition - Atualizado Cliente e Server para ContentDisposition** (2024-03-11 – Fernando Castelano Banhos)

- **- Retirado FreeContent dos Response e EncodeBody - Separado Request em Server e Cliente - ContentType e CriptoKey migrados para TRALHTTPHeaderInfo - Engines Server e Clientes funcionais com as atualizações** (2024-03-11 – Fernando Castelano Banhos)

- **-- raldbpackage - Correção dos nomes dos Resourses RALDBStorage -Links -- RALRequest - Adicionado RawStream e RawText (conteudos descriptografas e descomprimidos) -- RALDBSQLDBLinkReg - Corrigido aba de install do componente** (2024-03-11 – Fernando Castelano Banhos)

- **- Correção para Response com apenas um param - Correção do DBZeos para Lazarus** (2024-03-11 – Fernando Castelano Banhos)

- **- Correções de falta de ; em alguns pontos da Params.  * Mudança do Params.Param[Index] para Params.Index[Index]; replicado pra todas as units que o utilizam.  - Ajuste de funções GetAs dos Params para usar valor Def reduzindo código.** (2024-03-11 – Mobius One)

- **Merge branch 'dev'** (2024-03-08 – Mobius One)

- **- Desacoplamento compress** (2024-03-07 – Fernando Castelano Banhos)

- **- Melhorando o compress - desacoplamentos** (2024-03-07 – Fernando Castelano Banhos)

- **- Correção de erros do Decoder do MultiPart** (2024-03-07 – Fernando Castelano Banhos)

- **Correção AsInteger para AsString;** (2024-03-06 – Gustavo Souza)

- **- Correção para exibir o ícone do novo pacote.  - Ajuste nos fontes dos ícones.  - Remoção de arquivos temporários que foram commitados.** (2024-03-06 – Mobius One)

- **- Correção de nomenclatura de pacote RALDBFireDACObjects  + Criação de ícones do novo pacote  * Ajuste de caminhos no fonte para novo pacote  * Ajuste do script de criação de dcr para incluir novo pacote  * Ajuste no groupproj pra incluir novo pacote** (2024-03-06 – Mobius One)

- **Correção de caminho na pkg e uses no pas;** (2024-03-06 – Gustavo Souza)

- **Inclusão do pacote FiredacDAORAL no projeto;** (2024-03-06 – Gustavo Souza)

- **Correção da função Clone;** (2024-03-06 – Gustavo Souza)

- **- Pequena melhoria no Initialize do AES** (2024-03-04 – Fernando Castelano Banhos)

- **- Correção da mudança da funcao SupportedCompressKind movida para classe TCompress** (2024-03-04 – Fernando Castelano Banhos)

- **Finalização do SSL para Indy;** (2024-03-04 – Gustavo Souza)

- **Correções no SSL do Indy; Criação da propriedade Key para uso de certificados criptografados;** (2024-03-04 – Gustavo Souza)

- **- RALIndyServer.pas -- Correção para SSL** (2024-03-04 – Fernando Castelano Banhos)
  - Convertidos assets de icones para SVG

- **- Adaptações do AssignParams para outros motores** (2024-03-04 – Fernando Castelano Banhos)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2024-03-04 – Fernando Castelano Banhos)

- **Correção do separador do cabeçalho;** (2024-03-04 – Gustavo Souza)

- **- Conversoes de String para Stream, passam a usar a unit RALStream** (2024-03-03 – Fernando Castelano Banhos)

- **Merge branch 'dev'** (2024-03-03 – Mobius One)

- *** Separação de DBWare do pacote principal  + Criação de pacote próprio para componentes DBWare: RALDBPackage  + Criação do pacote para Delphi e Lazarus  * Ajuste de dependências dos pacotes DB para incluir esse novo pacote como dependência  - Correção de função Clone em fpHttpClient  * Conversão de verbos HTTP em cliente para virtuais na base** (2024-03-03 – Mobius One)

- *** atualização de fontes de ícones do Figma  * ajuste de Register para incluir alterações do último commit** (2024-02-29 – Mobius One)

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2024-02-29 – Mobius One)

- *** reorganização de arquivos de ícones  - correção de nomenclatura de ícones  * atualização de dcr com os ícones do projeto  * atualização de fontes de ícones com as novas mudanças  * correção de pacotes Delphi e Lazarus com as mudanças** (2024-02-29 – Mobius One)

- **- Criado os StorageLinks para facilitar o multithread** (2024-02-29 – Fernando Castelano Banhos)

- **Revert "- Novo Engine Sagui -> em desenvolvimento"** (2024-02-29 – Mobius One)
  This reverts commit bc86bf8e67609eeb80f8f617da5730e073f11ca7.

- **Merge branch 'dev' of https://github.com/OpenSourceCommunityBrasil/PascalRAL into dev** (2024-02-29 – Fernando Castelano Banhos)

- **- Novo Engine Sagui -> Em Desenvolvimento - Classe Storage refeita, aumento velocidade de exportacao - Adaptação no módulo DBFireDAC para exportacao nativa** (2024-02-29 – Fernando Castelano Banhos)

- **- Ajuste de compressão para Lazarus** (2024-02-28 – Mobius One)

- *** ajuste de clone no SynopseClient que faltou no commit anterior  - correção de velocidade de compressão ZLib** (2024-02-28 – Mobius One)

- **- Correção do método Clone do RALClient para NetHttp, FpHTTP** (2024-02-28 – Mobius One)

- **- Novo Engine Sagui -> em desenvolvimento** (2024-02-28 – Fernando Castelano Banhos)

- **Correção do Clone;** (2024-02-28 – Gustavo Souza)

- **- Correção de AV em Clone do RALClient** (2024-02-28 – Mobius One)

- **- Ajuste no Client para trocar o TRALHTTPHeaderInfo para os tipos especializados** (2024-02-28 – Mobius One)

- **- Correção de função clone para permitir modificar o AOwner do componente** (2024-02-28 – Mobius One)

- **- Correção de Clone para permitir herança  * Ajuste de função Clone nos demais clientes Delphi** (2024-02-28 – Mobius One)

- **+ função Clone no RALClient pra retornar uma cópia do objeto** (2024-02-28 – Mobius One)

- **- Correção de pacotes dev** (2024-02-28 – Mobius One)

- **test** (2024-02-27 – Mobius One)

- **Merge branch 'master' into dev** (2024-02-27 – Mobius One)

- **+ ícones do brook framework  * atualização de script de ícones e fonte dos ícones  * identação do RALSynopseServer** (2024-02-27 – Mobius One)

- **- revert da remoção de arquivos do merge com o master** (2024-02-27 – Mobius One)

- **- Remoção de módulo DBWare do master pro dev  * Ajuste do master para lançamento de versão 1.0** (2024-02-24 – Mobius One)

- **+ ícones dos módulos DBModule e WebModule.  * atualização do fonte dos ícones.** (2024-02-24 – Mobius One)

- **Merge branch 'master' of https://github.com/OpenSourceCommunityBrasil/PascalRAL** (2024-02-24 – Mobius One)

- **- Correção de pacote delphi  - Ajustes de identação  - Ajuste de variáveis primitivas pra usar tipada do projeto** (2024-02-24 – Mobius One)

- **Merge branch 'master' of https://github.com/OpenSourceCommunityBrasil/PascalRAL** (2024-01-19 – Fernando Castelano Banhos)

- **- RALStorage.pas -- Iniciando simplificacao de tipos - RALWEBModule.pas -- Adicionado propriedade Routes para adicao de novas rotas -- Criado Rotas Default** (2024-01-19 – Fernando Castelano Banhos)

- **- Correção de IFDEFs em MIMETypes** (2024-01-19 – Mobius One)

- **- Ajustes em RALServer de tipos primitivos  - Ajustes de ordenação de métodos  + Ajuste de pacotes DBModule e WebModule no pacote principal Lazarus  - Ajuste de Documentação em RALMD5 e MIMETypes  * Ajuste de diretivas em PascalRAL.inc para sistemas operacionais** (2024-01-19 – Mobius One)

- **- Otimização de recursos para responder** (2024-01-19 – Fernando Castelano Banhos)

- **- Renomeadas as classes -- TRALSubRoutes para TRALModuleRoutes -- TRALDBWare para TRALDBModule** (2024-01-19 – Fernando Castelano Banhos)

- **- Modulo de Web criado** (2024-01-18 – Fernando Castelano Banhos)

- **- troca das propriedades Key e Secret para JSONKey e SignSecretKey** (2024-01-18 – Fernando Castelano Banhos)

- **Merge branch 'master' of https://github.com/OpenSourceCommunityBrasil/PascalRAL** (2024-01-18 – git)

- **- RALClient.pas -- conserto da propriedade Key para JSONKey do JWT** (2024-01-18 – git)

- **- comentarios nas units de hashes - RALAuthentication.pas -- troca das propriedades Key e Secret para JSONKEY e SignSecretKey** (2024-01-18 – git)

- **- Correção de content-type faltante  - Mudança de funções de string de Tools pra Types por conter alto grau de IFDEF** (2024-01-12 – Mobius One)

- **- Correção de ContentType em vários pontos em que fazia o Response.Answer** (2024-01-11 – Mobius One)

- **- Documentação de mais 4 units  - Ajustes de nomes de função  - Ajustes de CORS, adicionando nova função e concentrando headers padrão em uma única função  - Ajuste de plataforma em todos os pacotes  - Renomeadas algumas funções em RALServer  - Remoção de funções redundantes** (2024-01-03 – Mobius One)

- **- Correção para uso TBufferedFileStream em Lazarus** (2023-12-22 – Fernando Castelano Banhos)

- **- Adicionado novo package UniGUIServer** (2023-12-21 – Fernando Castelano Banhos)

- **- CRC32 convertido para classe TRALHashes** (2023-12-20 – Fernando Castelano Banhos)

- *** Arquivo-fonte de ícones atualizado** (2023-12-14 – Mobius One)

- **Update FormSuggestionEN.yml** (2023-12-11 – Mobius One)

- **- ícones convertidos do frigma para SVG** (2023-12-08 – Fernando Castelano Banhos)

- **- Ajuste de compilação de pacote Lazarus  - Adição de função START e STOP no servidor** (2023-12-03 – Mobius One)

- **+ Criação de pacotes DBWare  + Criação de pacotes DBLink  * Atualização dos fontes de recursos para incluir novos ícones  - Correção de compilação de RALDBWare e RALStorage  * Atualização de versão dos fontes para 0.9** (2023-12-01 – Mobius One)

- *** Ajustes de otimização recomendados pelo Pascal Analyzer Lite  - Remoção de Sender nas rotas  - Correção de parâmetro inválido em ThreadSafe  - Atualização de strings em RALJSON_Delphi.inc e ThreadSafe para StringRAL** (2023-11-30 – Mobius One)

- **- RALStorage.pas -- Melhoria do tratamento na conversão de String para JSON** (2023-11-27 – Fernando Castelano Banhos)

- **- Novo Engine para UniGUI - RALParams.pas -- Pequenas correções de Typo -- Adicionado função para excluir TRALParam** (2023-11-20 – Fernando Castelano Banhos)

- **- Modificação para as units do package DBWare** (2023-11-19 – Fernando Castelano Banhos)

- **Merge branch 'master' of https://github.com/OpenSourceCommunityBrasil/PascalRAL** (2023-11-10 – Mobius One)

- **- Correção de package do projeto pra incluir units faltantes e modificadas.** (2023-11-10 – Mobius One)

- **- Limpeza na unit RALAuthentication.pas - Adaptações no TRALParam para uso de Streams** (2023-10-29 – Fernando Castelano Banhos)

- **- Retirado tipo TRALOnFastReply para route tipo console** (2023-10-29 – Fernando Castelano Banhos)

- **** (2023-10-29 – Fernando Castelano Banhos)

- **- Correção no SaveToStream, voltando a Position para 0** (2023-10-26 – Fernando Castelano Banhos)

- **- Modificação para o EncodeBody sempre copiar o Stream do Param para um nova Stream** (2023-10-26 – Fernando Castelano Banhos)

- **- Limpeza e identação de fontes em algumas units - RALBase64.pas RALHashes.pas -- Adaptações de TStringStream para TStream** (2023-10-21 – Fernando Castelano Banhos)

- **- Renomeado unit RALCompressLib.pas para RALCompressZLib.pas** (2023-10-15 – Fernando Castelano Banhos)

- *** Ajuste de descrição do pacote Design  - correção de IFDEF em MIMETypes e ajuste para Delphi/Linux  + Métodos Start e Stop no servidor  * Ajustes dos pacotes do Lazarus e Delphi adicionando units faltantes** (2023-10-13 – Mobius One)

- **- Pequenas correções de typo** (2023-10-13 – Fernando Castelano Banhos)

- **- RALRoutes e RALServer.pas -- Adaptações para funcionar no modo CONSOLE - RALTypes.pas -- Adaptações para Testes com Delphi antigos e FRX - RALCripto.pas -- Adaptações trabalhar com Stream (unit RALStream) - RALCriptoAES.pas -- Adaptações para Delphi antigos - RALStream.pas -- Conjunto de funções para trabalhar com Stream** (2023-10-13 – Fernando Castelano Banhos)

- **- Codigo readaptado para funcionar no Delphi** (2023-10-10 – Fernando Castelano Banhos)

- **- RALCriptoAES.pas -- Melhorias de para performance de processamento - RALCripto.pas -- Classe reestruturada** (2023-10-07 – Fernando Castelano Banhos)

- *** Migração de testes para branch 'tests'.** (2023-10-03 – Mobius One)

- **- Melhoria de comentáriop da Types.  - Remoção de TODO em Tools.** (2023-10-03 – Mobius One)

- **- Correção de Tipo amOPTION para amOPTIONS - Correção da função GetAllowMethods da TRALRoute** (2023-10-02 – Fernando Castelano Banhos)

- **- Removida a propriedade AutoGetToken do Cliente e Transferida para AuthenticationClient** (2023-10-01 – Fernando Castelano Banhos)

- **- Alteração do Tipo amOPTION para amOPTIONS** (2023-10-01 – Fernando Castelano Banhos)

- **- Adaptações para funcionalidade CORS** (2023-10-01 – Fernando Castelano Banhos)

- *** Ajuste de TestServer para funcionar com a versão 0.8 em Lazarus e Delphi  - Correção de MimeTypes para Linux** (2023-09-27 – Mobius One)

- **- RALConsts.pas -- Adicionado SupportedCompressKind como padrão dos tipos aceitos - RALTools.pas -- Adicionado funções para converter tipos de Compress aceitos** (2023-09-23 – Fernando Castelano Banhos)

- **- RALRequest.pas -- Propriedade AcceptEncoding enviada para TRALHTTPHeaderInfo -- Propriedade AcceptCompress enviada para TRALHTTPHeaderInfo -- Função HasValidAcceptEncoding enviada para TRALHTTPHeaderInfo** (2023-09-23 – Fernando Castelano Banhos)
  - Retirado compressão 'br' dos Cliente Engines
  - Adicionado AcceptEncoding como header do Response nos Server Engines

- **- RALConsts.pas -- Adicionado pagina de erro RAL415Page - RALRequest.pas -- Criado função HasValidAcceptEncoding, para validar se o AcceptEncoding esta certo - RALCustomObjects.pas -- Criado função HasValidContenEncoding, para validar se o ContenEncoding esta certo - RALCompressLib.pas -- Renomeada classe TRALDeflateCompress para TRALCompressLib** (2023-09-23 – Fernando Castelano Banhos)

- **- Criado Tipo TRALCompressType - Adaptado EncodeBody e DecodeBody para usar TRALCompressType - Propriedade ContentEncoding e ContentCompress do TRALRequest enviadas para TRALHTTPHeaderInfo - Adaptações para os Servers e Clientes para EncodeBody e DecodeBody - Renomeado RALDeflateCompress.pas para RALCompressLib.pas** (2023-09-23 – Fernando Castelano Banhos)

- **- RALClient.pas -- Adicionado propriedade 'Compress' para envio e recebimento comprimidos em deflate - RALParams.pas -- AsString retorno '' mesmo que TRALParam não exista -- AsStream retorna nil mesma que TRALParam não exista -- DecodeBody e EncodeBody adicionado compressão deflate -- OnFormBodyData todos os retornos serão do tipo Body - RALRequest.pas -- Adicionado propriedades ContentEncoding e AcceptEncoding para identificar compress - RALResponse.pas -- Adicionado propriedade Compress para EncodeBody identificar se deve comprimir - RALServer's Engine -- Adicionado propriedades ContentEncoding e AcceptEncoding para identificar compress - RALDeflateCompress.pas -- Novo arquivo para comprimir deflate usando ZLib** (2023-09-23 – Fernando Castelano Banhos)

- *** Atualização pra versão 0.8 com fluxo básico de uso testado e funcionando.  - Correção de pacote lazarus  - Correção de alguns Typos e identação  - Mudança de ContentType padrão para Application/json** (2023-09-22 – Mobius One)

- **Função GetResponseStream nos Clients Engines** (2023-09-21 – Fernando Castelano Banhos)

- **- propriedade SSL removida do TRALServer e transferida para cada Engine Server** (2023-09-18 – Fernando Castelano Banhos)

- **- Adicionado RALResponse nos eventos de OnValidate e OnGetToken** (2023-09-13 – Fernando Castelano Banhos)

- **+ Função AsString em Routes para listar todas as rotas do servidor.** (2023-09-12 – Mobius One)

- **- Correção de Hashes, gerando hash em branco** (2023-09-12 – Fernando Castelano Banhos)

- **- RALRequest.pas -- Correção do propriedade Query, limpando parâmetros de URL - RALRoutes.pas -- Correção no RouteName caso começar com / - RALJSON_Delphi.inc -- Correção de EndLine ';'** (2023-09-12 – Fernando Castelano Banhos)

- **- RALClient.pas -- Correção na função BeforeSendUrl, sobrando um FreeAnNil(vHeader) - RALBase64.pas -- Melhora na função DecodeBase64 - RALJSON_xxx,inc -- Correção do ParseJSON(AStream)** (2023-09-11 – Fernando Castelano Banhos)

- **- RALAuthentication.pas -- Correção do ContentType na geração token JWT - RALClient.pas -- GetURL adicionando parâmetros de Query -- Correção AutoGetToken = false nao inseria Header de Authentication - RALParams.pas -- correção AssignParamsText estava adicionando & no fim - RALSynopseClient.pas -- correção de para receber o resultado dos envios - RALBase64.pas -- correção para Decode de tamanho não múltiplo de 4 - RALJson.pas -- Correção de Diretiva - RALJSON_Delphi.inc -- Função as AsString de Object e Array vinha como nula** (2023-09-11 – Fernando Castelano Banhos)

- **- Correção para instalar em Lazarus** (2023-09-10 – Fernando Castelano Banhos)

- **- Correções de RawBody para Body - RALClient.pas -- Adicionado propriedade AutoGetToken -- Alterado valores ConnectTimeout e RequestTimeout, antes estavam como zero** (2023-09-10 – Fernando Castelano Banhos)

- **- RALAuthentication -- Mudança nas funções GetHeader, recebendo todos parâmetros para adicionar header -- OnValidade do JWTToken melhorada (agora recebe o payload) - RALClient.pas -- Mudança nas funções GetHeader, recebendo todos parâmetros para adicionar header - RALParams.pas -- Mudança na função IsNilOrEmpty -- Adicionado função Size - RALToken.pas -- Melhorada funcão ValidToken do TRALJWT** (2023-09-09 – Fernando Castelano Banhos)

- **+ Ícone em formato .ico  * Correção de erros de compilação do pacote  + Função IsNilOrEmpty nos Params  * Renomeado ParamByName para Get em Params  + Função ParamByName em Request e Response através do ancestral comum na CustomObjects  + Funções Answer em Response para facilitar resposta de arquivos e stream  * Ajustes diversos de identação** (2023-09-06 – Mobius One)

- **+ Adição de ícones de DigestAuth para server e client Delphi e Lazarus.** (2023-08-22 – Mobius One)

- **- correção para HTTPS funcionar** (2023-08-17 – Fernando Castelano Banhos)

- *** Ajustes de identação  + Property Engine adicionada ao servidor  + Property ServerOptions  - Teste de utf8 no delphi que causa AV no motor Synopse** (2023-08-15 – Mobius One)

- **- adicionado bloqueio de tentativas para requisições de path transversal** (2023-08-15 – Fernando Castelano Banhos)

- *** Ajuste de identação  + Tratamento de Path Transversal** (2023-08-15 – Mobius One)

- **- correção de identações** (2023-08-15 – Fernando Castelano Banhos)

- **- RALClient - readaptações de funções de verbos para melhor compreensão - Clientes - Retorno do Servidor para o Response com Body e Headers** (2023-08-14 – Fernando Castelano Banhos)

- *** Ajustes de ícone splash e help para o melhor atual  * Melhoria de código, texto hardcoded movido para Consts  + Ícones com tamanhos diferentes usados para gerar o arquivo .bmp** (2023-08-13 – Mobius One)

- **-** (2023-08-12 – Fernando Castelano Banhos)

- **- RALJSON simplificado e adaptado para D7 ou maior - RALToken adaptado com as mudanças do novo RALJSON - RALClient adaptado com as mudanças do novo RALJSON - RALfpHTTPServer corrigido funcao HTTPMethodToRALMethod - Adicionado novos Types - TRALJSONType** (2023-08-12 – Fernando Castelano Banhos)

- *** Ajuste de posição da informação de versão do componente no splash e no about** (2023-08-12 – Mobius One)

- **- Correção de função RALHTTPDecode** (2023-08-11 – Mobius One)

- *** Otimização de MIMETypes  + Função HTTPDecode  - Correção de diretivas no PascalRAL.inc** (2023-08-11 – Mobius One)

- **+ Função para buscar extensão baseado no contenttype em RALMIMETypes** (2023-08-11 – Mobius One)

- *** Ajuste Layout servidor Lazarus de teste  - Correção de charset no lazarus  - Correção de função .AsString em Params para ser compatível com Lazarus** (2023-08-08 – Mobius One)

- *** Ajuste de ContentType pra incluir charset na resposta** (2023-08-07 – Mobius One)

- **- Correção para Server Indy - encode UTF8** (2023-08-07 – Fernando Castelano Banhos)

- **- Correção de charset para Delphi, encode UTF8** (2023-08-07 – Fernando Castelano Banhos)

- *** Conversão de vários arquivos do projeto para UTF8.  * Removido record Helper de string e modificado constante de MIMETypes pra simplificar o código.  * Ajuste de identação em algumas units.  * Ajuste de layout em servidor de teste para incluir novas funcionalidades de teste.** (2023-08-07 – Mobius One)

- *** Renomeado RespCode para StatusCode  + Função AsString em Params para listar todos os parâmetros  * Ajuste de identação** (2023-08-07 – Mobius One)
  + criação e configuração de rotas em uma classe separada no servidor de testes
  + criação de layout final em ferramenta de testes

- **+ Método sobrecarga para facilitar criação de autenticação básica  * Modificação de classe-base dos clientes para teste de stress  * Mudança de layout de teste de stress para novas funcionalidades do teste  + Classe base para os clientes RAL do Delphi** (2023-08-02 – Mobius One)

- **+ Criação de README multiidiomas** (2023-08-02 – Mobius One)

- **Update README.md** (2023-08-02 – Mobius One)

- **- Corrigido Send do ClientNetHTTP - Removido SetSSL do ClientNetHTTP (sem necessidade)** (2023-08-01 – Fernando Castelano Banhos)

- *** Ajuste de pacote NetHttp pra instalação.** (2023-07-31 – Mobius One)

- *** Ajuste em pacote NetHttpRAL, criação do register.  * Ajuste de uses em projeto principal do Delphi.  * Ajuste de uses no projeto do Lazarus.  * Ajuste de espaçamento.** (2023-07-31 – Mobius One)

- *** Ajustes de pacotes Lazarus  * Ajustes de pacotes Delphi  + Pacote inicial Synopse ainda não funciona, arrumarei no próximo commit  * Mudanças em algumas units migrando RALMethod para a Request saindo da Consts** (2023-07-31 – Mobius One)

- **Merge branch 'master' of https://github.com/OpenSourceCommunityBrasil/PascalRAL** (2023-07-31 – Mobius One)

- **+ Teste de server Lazarus** (2023-07-31 – Mobius One)

- **- Adicionado funcionalidades com Indy para methods de HEAD, OPTION, TRACE** (2023-07-29 – Fernando Castelano Banhos)

- **- Comentado parâmetro automáticos de Header e Payload JWT** (2023-07-28 – Fernando Castelano Banhos)

- **- Melhoria na geração do token JWT - Ajuste de nomenclatura de funções - Correções de identação - Correção de Typo ExpSegs para ExpSecs - Mudança Typo AcquireParams para AssignParams** (2023-07-28 – Fernando Castelano Banhos)

- **- Corrigido erro de criar metodo OnReply para Routes do RALServer - Corrigido erro de AV ao setar um Description no Route** (2023-07-26 – Fernando Castelano Banhos)

- **Merge branch 'master' of https://github.com/OpenSourceCommunityBrasil/PascalRAL** (2023-07-26 – Mobius One)

- **- Commit de arquivos iniciais de ferramentas de testes.** (2023-07-26 – Mobius One)

- **- Novos Eventos TRALOnClientTryBlocked e  TRALOnClientWasBlocked no RALServer - Limpeza de Header, Fields, Files, Content após capturar o request nos Servers (motores)** (2023-07-25 – Fernando Castelano Banhos)

- **- SetStatusServer setando para RALDefaultPage quando o mesmo for vazio** (2023-07-23 – Fernando Castelano Banhos)

- **- Função AcquireParams adicionado separator (padrao "=")** (2023-07-23 – Fernando Castelano Banhos)

- **** (2023-07-22 – Fernando Castelano Banhos)

- **+ Variáveis de timeout no Server e Client.  * Ajuste das classes pra adicionar timeout.  - Correção de typos e espaçamento.** (2023-07-22 – Mobius One)

- *** Ajuste de pacote pra incluir as classes novas: RALRequest.pas, RALResponse.pas, RALParams.pas  * Ajuste de identação  * Ajuste de Response pra incluir nova função de resposta  * Ajuste em todo o fonte pra adaptar à nova função  + Páginas padrão de erro na Consts  * Ajuste para responder página padrão nos erros comuns** (2023-07-21 – Mobius One)

- **- Revert propriedades WhiteIPList e BlackIPList para TStringList** (2023-07-20 – Fernando Castelano Banhos)

- **- Adicionado BlackIPList - Melhoria nas funções de bloqueio de clientes (autenticacao)** (2023-07-20 – Fernando Castelano Banhos)

- **- Renomeado BlockList para BlackList - Melhorias nas funções de bloqueios de BruteForce** (2023-07-20 – Fernando Castelano Banhos)

- **- Resolvido dependencias geradas das units RALRequest, RALResponse e RALParams** (2023-07-20 – Fernando Castelano Banhos)

- **- TRALParams, TRALRequest, TRALResponse transferidos para arquivos separados - TRALRoute refatorado com rota simples** (2023-07-20 – Fernando Castelano Banhos)

- **Merge branch 'master' of https://github.com/OpenSourceCommunityBrasil/PascalRAL** (2023-07-19 – Mobius One)

- **- Conserto de Pacote Synopse para Lazarus** (2023-07-18 – Fernando Castelano Banhos)

- **** (2023-07-18 – Fernando Castelano Banhos)

- *** Atualização de fontes de ícones** (2023-07-17 – Mobius One)

- **- Limpeza de arquivos não usados  * Ajuste de ícones em pacotes do Delphi** (2023-07-17 – Mobius One)

- *** Ajuste de pacote principal no Lazarus  * Atualização de pacote de ícones de autenticação e ajuste do pacote  + Ícones separados entre server e client** (2023-07-17 – Mobius One)

- **+ Adição de arquivo de ícones do fpHttp  * Ajuste de pacote fpHttp para incluir os ícones** (2023-07-17 – Mobius One)

- **- Renomeado arquivo RALlfpHTTPRegister.pas para RALfpHTTPRegister.pas** (2023-07-17 – Fernando Castelano Banhos)

- **- Adicionado variavel Engine para setar o motor do Server (Status Check)** (2023-07-16 – Fernando Castelano Banhos)

- **- Criado Pacote fpHttp para Lazarus** (2023-07-16 – Fernando Castelano Banhos)

- **- Modificado TRALRoute para trabalhar com TStringStream - fpHttpServer 90% finalizado** (2023-07-16 – Fernando Castelano Banhos)

- **- Correções para instalar em Lazarus** (2023-07-16 – Fernando Castelano Banhos)

- **- KeyPairs - Propriedade ficou como read-only - corrigido** (2023-07-16 – Fernando Castelano Banhos)

- **Update README.md** (2023-07-11 – Mobius One)

- **+ Criação dos pacotes para Lazarus  * Ajustes de compilação dos fontes pra instalar no Lazarus  + Adição dos ícones  + Arquivo de recursos Lazarus  + Arquivo de includes pra concentrar as diretivas** (2023-07-10 – Mobius One)

- **+ Adição de ícones de autenticadores  + Adição de pacote design base para Delphi  + Fontes de imagens e assets  * Ajuste interno de tipos, migrando definições de tipo da Base pra Types e da Types pra Consts  * Ajuste do motor Indy com as mudanças** (2023-07-10 – Mobius One)

- **- Modificado ClientIndy (Host e Port) para (BaseURL) - GetJSON e SetJSON do TRALJWTPayload correções de Data para UnixDateTime - Criado Validador de Token JWT** (2023-07-09 – Fernando Castelano Banhos)

- **- Correção de conversao do digest para base64** (2023-07-09 – Fernando Castelano Banhos)

- **- Melhora nas velocidades das funcoes de encode e decode** (2023-07-07 – Fernando Castelano Banhos)

- **** (2023-07-06 – Fernando Castelano Banhos)

- *** Atualização de fontes dos ícones** (2023-07-05 – Mobius One)

- **+ Adição de ícones dos componentes  + Adição de script de geração dos ícones  * Ajustes de descrição dos pacotes  * Ajustes de plataformas disponíveis pro motor Indy** (2023-07-05 – Mobius One)

- *** Reorganização interna dos fontes do Indy** (2023-07-05 – Mobius One)

- **- Adicionado ResponseText e ResponseStream para facilitar Respostas diretas - Melhoria no DisplayName do TRALRoute (melhorando criacao da procedure OnReply pelo Delphi)** (2023-07-04 – Fernando Castelano Banhos)

- **- Reindentação de fontes após CRTL+D - Função VarToBytes formulada usando defines** (2023-07-04 – Fernando Castelano Banhos)

- **+ Classe de MIMETypes  * Substituição de todas as strings hardcoded para o MIMEType correspondente  * Mudança de marcador de posição inicial de string da Consts pra Types  * Ajuste nos fontes do projeto para inserir novas classes  * Ajuste de identação das units  * Mudança de pasta da RALTools** (2023-07-04 – Mobius One)

- **** (2023-07-04 – Fernando Castelano Banhos)

- **- Mudança na nomenclatura do tipo TRALMethod - Melhoria nos Params AsString conversão para Bytes - Criado unit RALTools** (2023-07-04 – Fernando Castelano Banhos)

- **- Mudança dos tipos das variáveis (string e interger) para (StringRAL e IntegerRAL) - Propriedade AllowedMethods e SkipAuthMethods adicionadas no Route - Adicionado novos tipos (TRALMethod, TRALMethods) - Adicionado propriedade Method no TRALRequest** (2023-07-03 – Fernando Castelano Banhos)

- **Update README.md** (2023-07-03 – Mobius One)

- **Update README.md** (2023-07-03 – Mobius One)

- **- Reformatado classes de response e request - Indy (30% completo) -- Funções de Encode e Decode de MultiParts criadas - Indy** (2023-07-03 – Fernando Castelano Banhos)

- **** (2023-07-01 – Fernando Castelano Banhos)

- **Merge branch 'master' of https://github.com/OpenSourceCommunityBrasil/PascalRAL** (2023-06-26 – Mobius One)

- **+ Definições de ClientInfo e outras propriedades do servidor** (2023-06-26 – Mobius One)

- **Update FormSuggestionPT.yml** (2023-06-24 – Mobius One)

- **Update FormSuggestionEN.yml** (2023-06-24 – Mobius One)

- **Update README.md** (2023-06-20 – Mobius One)

- **+ Adição de ícones de componentes  + Criação de classe para definição de tipos básicos  * Ajuste em todos os fontes pra utilizar o tipo básico** (2023-06-12 – Mobius One)

- **Merge branch 'master' of https://github.com/OpenSourceCommunityBrasil/PascalRAL** (2023-06-12 – Mobius One)

- **+ Identidade visual do projeto** (2023-06-12 – Mobius One)

- **Update README.md** (2023-06-12 – Mobius One)

- **Update README.md** (2023-06-12 – Mobius One)

- **Merge branch 'master' of https://github.com/OpenSourceCommunityBrasil/PascalRAL** (2023-06-12 – Mobius One)

- **+ Estrutura básica de arquivos** (2023-06-12 – Mobius One)

- **Update LICENSE** (2023-06-10 – Mobius One)

- **Update FUNDING.yml** (2023-05-23 – Mobius One)

- **Initial commit** (2023-05-23 – Mobius One)


### Fixed
- **Fix access violation when a database pool is freed after failing to start** (2026-12-23 – mobius1qwe)

- **Fix ApplyUpdates failing on calculated and lookup fields and on edits that changed nothing** (2026-12-23 – mobius1qwe)

- **Fix the ACME DPM spec: pack the package's palette icons (.dcr)** (2026-12-13 – mobius1qwe)

- **Fix the SOAP, Redis, WebSocket and Hub client icons: hide the leftover ellipse and use the current Client Base** (2026-12-13 – mobius1qwe)

- **Fix client TLS plugin: the connection key hashes the whole profile, not the PEM lengths** (2026-12-11 – mobius1qwe)

- **Fix self-issued certificates: allow keyCertSign so OpenSSL 1.0.x accepts them as their own anchor** (2026-12-11 – mobius1qwe)

- **Fix client TLS plugin forcing the certificate check when SSL.Verify is svNever (fpHTTP, Indy)** (2026-12-10 – mobius1qwe)

- **Fix mORMot2 on Windows turning the TLS plugin's PEM files into a PKCS#12 when OpenSSL is the engine's TLS: OpenSSL reads them as they are** (2026-12-10 – mobius1qwe)

- **Fix MCP subscriptions/listen losing a change made right after the acknowledgement: the subscription is registered before the acknowledgement is sent** (2026-12-10 – mobius1qwe)

- **AdvancedHTTP: fix the empty var block in SetActive, the library TLS is never used** (2026-12-07 – mobius1qwe)

- **Fix TLS plugin switched off while the server is stopped being ignored on the next start** (2026-12-07 – mobius1qwe)

- **Fix the runtime packages not compiling for Android, iOS and macOS (Delphi 10.4 to 13) and for macOS 32 on XE2: RALTickMicro and the socket clock without clock_gettime on Apple, RALMIMETypes without Macapi.Helpers, MarshaledAString on XE2, the 1.x RALDBTypes.RALLegacyWire alias left out where the LLVM back ends refuse an absolute (set RALStorageTypes.RALLegacyWire there), and the Indy client's host check on a statically linked OpenSSL (iOS devices), which leaves the certificate to OnServerCertificate** (2026-12-04 – mobius1qwe)

- **Fix RALCryptoPasswordPackage, RALPluginAuthPackage, RALHostingPackage and NgHttp2RAL not compiling on Delphi XE2 to 10 Seattle** (2026-12-01 – mobius1qwe)
  RALPassword and RALNgHttp2Server assigned a Char to a UTF8String element, RALConfig used
  CP_UTF8 (declared only in the Windows unit there), and RALOAuth2Fetch passed an untyped nil
  for a method pointer, which those compilers match to no overload.

- **Document the per-version Delphi package folders: the master pkg/Delphi/D130, the pkgversions tool and its -check, and every runtime package in requires** (2026-12-01 – mobius1qwe)
  AGENTS.md, CLAUDE.md, PROJECT_MAP.md and the skills ral-packages, ral-build and ral-engine
  point at pkg/Delphi/D<version>; ral-packages says how a change in the master reaches the other
  folders. bplunits finds the .dpk of a .bpl named with a version suffix (IndyRAL370.bpl), in
  the master folder first.

- **Fix the Apache module (WebBrokerRAL) on FPC 3.0/3.2: fcl-web's TApacheRequest left method, path and query empty and every request killed the Apache child; TRALApacheHandler now fills them from request_rec** (2026-12-01 – mobius1qwe)

- **Fix the Indy, Sagui and uniGUI engines filing the query params after ValidateRequest: a validation plugin (ApiVersioning by query, AccessTokenFromQuery) found none** (2026-12-01 – mobius1qwe)

- **Fix the fpHTTP engine not compiling with the fcl-web of FPC Unleashed, which has the connection handler but not the 3.3 header limits: RAL reads the request head itself only on fcl-web 3.2, where HandleRequest is virtual** (2026-11-30 – mobius1qwe)

- **Fix IndyRAL not compiling with the Indy of Delphi 10 Seattle to 10.4: the host name check reads the certificate through TIdX509's protected field and loads X509_check_host without LoadLibFunction, which that Indy lacks** (2026-11-30 – mobius1qwe)

- **Fix PascalRAL not compiling on Delphi XE2 to 10 Seattle: the body cipher nonce assigned a Char to a UTF8String element** (2026-11-30 – mobius1qwe)

- **Fix the fpHTTP server and client over TLS dying with SIGPIPE on Linux when the peer closes: OpenSSL's write raised it with its default action, ending the process; it is now ignored, as RALTLS does, unless the application installed a handler** (2026-11-30 – mobius1qwe)

- **Fix the MQTT and MQTT-SN clients leaking an exception each time a connection or a subscription is refused: NotifyError takes a reason code and a message, so no throwaway exception is built** (2026-11-30 – mobius1qwe)

- **Fix the double read from a number's text: it is the nearest one, with the same bits on Win32, Win64, FPC and any FPU mode** (2026-11-29 – tempraturbo)
  JSON (AsNumber, and BSON through it), RALTryStrToFloat (params, filters,
  protobuf, templates), the YAML and objects writers' read-back check, CSV,
  TRALConfig, objects, controllers, XML, DB params, route constraints, the rate
  limit state, Redis doubles and the chat channels read decimal text through
  RALFloatText.RALParseDouble: Eisel-Lemire on a 128-bit table of powers of ten,
  built exactly at start-up, and an exact decimal conversion for ties, for more
  than 19 digits and for what the table cannot decide, on integer arithmetic
  only. TryStrToFloat read about a third of 17-digit texts one bit off on Win64,
  missed ties and the subnormal boundaries on FPC and Win32, refused texts past
  255 characters on FPC, and the JSON path built a TFormatSettings per number.
  Text RALParseDouble does not take (blanks, INF, NAN) and an overflow still go
  to the RTL as before.

- **Fix the UniGUIRAL package, which did not compile: its IDE registration moves to the design package UniGUIRALDsgn** (2026-11-29 – tempraturbo)
  RALUniGUIReg uses DesignIntf to hide Port, SessionTimeout and IPConfig,
  and UniGUIRAL required only PascalRAL, so dcc32 stopped at F2613; with
  designide in its requires it would have dragged designide.bpl into the
  applications. UniGUIRAL is now a runtime package with RALUniGUIServer
  that requires uniGUI's uniGUI29Core and uIndy29 instead of linking their
  units; UniGUIRALDsgn ({$DESIGNONLY}, designide + UniGUIRAL) holds
  RALUniGUIReg, under src/engine/unigui/design, and the palette icon. The
  Object Inspector still hides the three properties. Installing the UniGUI
  engine in the IDE takes both packages.
  uniGUI names its packages after the Delphi package version (29 is
  Delphi 12): on another Delphi, rename the two in UniGUIRAL.dpk and .dproj.

- **Fix the fpHTTP server and client over TLS on FPC 3.2 where only OpenSSL 3 is installed** (2026-11-29 – tempraturbo)
  FPC 3.2's OpenSSL binding (fcl-net's unit openssl) knows only the OpenSSL
  1.0 and 1.1 file names on Windows. With only OpenSSL 3 on the machine the
  fpHTTP server came up, its accept loop died at the first TLS connection and
  the port kept listening with nobody accepting, so every client waited for
  the handshake until its timeout; Active := False then raised "Operation not
  allowed while server is active". The fpHTTP client could not open https.
  RALfpOpenSSLAvailable points the binding at the OpenSSL 3 libraries when
  the 1.x ones do not load. The client asks it before each TLS connection,
  and the server in SetActive, which raises ecOpenSSLNotLoaded and leaves the
  server stopped when no OpenSSL loads. An accept loop that raises (a busy
  port too) now frees fcl-web's server socket, so the server stops and starts
  again.

- **Fix every request waiting for the log plugin's console and file: a thread of the log writes them** (2026-11-28 – tempraturbo)
  Each finished request took the log's lock and, inside it, wrote the console and the
  file: every request of the server waited in line for that I/O, and on Windows a
  console paused by a selection (QuickEdit) stopped them all. A request now appends its
  line to a queue and a thread of the log writes the console and the file, as many lines
  as came in one write; what is queued when the plugin goes is written then.
  FlushInterval keeps its meaning (0, the default, writes the lines as soon as they come;
  a value makes them wait at most that long, by a timer now, not until a later line).
  With 8 threads finishing 160 thousand requests into a file, the time a request spends
  in the log went from about 250 to about 55 microseconds, and the run from 6.3 to
  1.9 seconds.
  MaxQueuedSize bounds the bytes waiting (0, no limit, here), and a public counter of
  the plugin says how many lines never reached the console or the file: past that
  bound, or in a write that failed.

- **Fix an editions message's utf8_validation option being ignored by ralprotoc** (2026-11-28 – tempraturbo)
  Only the option of the file and the one of each field turned the UTF-8 check
  of string fields off; the utf8_validation = NONE option written in a message
  was read and then lost. A message now keeps the value
  (TRALProtoMessageDef.UTF8Validation) wherever the option sits in its body, and
  the generator resolves it the editions way: the field, then its message and
  the messages around it, then the file. A field's VERIFY now also wins over a
  NONE above it: TRALProtoFieldDef.UTF8Validation keeps the value the field
  says and replaces UTF8Unchecked. Run ralprotoc again on the .proto files that
  set the option on a message.

- **Fix the value of a protobuf Any being read with the default MaxDepth instead of the one of the reader that brought it** (2026-11-28 – tempraturbo)
  The value of an Any is kept as bytes and read later, apart (ToJSON, Unpack,
  UnpackTo), by a reader of its own that always had MaxDepth 100, whatever the
  application gave the reader of the message around it. TProtoAny now keeps
  the MaxDepth of the reader that read its value and reads it with that one, so
  nested Any values meet the depth the application asked for; an Any packed or
  read from JSON keeps the default.

- **Fix a JSON-RPC object method freeing a TRALJSON parameter twice when it puts the parameter inside the result it returns** (2026-11-28 – tempraturbo)
  RALJSONRPCRegisterObject handed a TRALJSON parameter to the method as a node
  of the request, and copied the returned value only when it was inside the
  request. A method that built its result around a parameter (an object holding
  AValue as a member), or put one parameter inside another, left that node with
  two owners, freed once with the answer and once with the request. A TRALJSON
  parameter is now the method's own copy: the answer keeps the copies its
  result holds, a result inside a copy goes out as a copy of it, and the other
  copies are freed after the call. The doc comment also says how to expose the
  override of a method of one's own base class (AUpTo = that base class).

- **Fix a null with NullAs = naClear freeing a component that another owner holds** (2026-11-28 – tempraturbo)
  A null for an object property written straight to its field freed the object
  the field held. When that object is a component with an owner (a reference to
  something a form or a data module holds), the owner was left with a freed
  component. Such a component is now only unlinked; the rule for any other
  object stays (the field owned it).

- **Fix an AnsiChar or WideChar property read from JSON being cut to its low byte or to half of a character** (2026-11-28 – tempraturbo)
  The object reader gave a char property the first UTF-16 unit of the text it
  got: a character above #255 in an AnsiChar kept only its low byte, a
  character outside the BMP in a WideChar kept half of its surrogate pair, and
  a text of several characters kept the first - the kind of cut value the
  numbers no longer suffer. A char property now takes one character that fits
  its type, or raises ERALObjectJSON with the member's name (emObjectNotChar,
  emObjectOutOfRange); an empty text is still #0.

- **Fix a dataset left in insert mode with a half row when TRALObjectJSON refuses a value of a row** (2026-11-28 – tempraturbo)
  The dataset reader checks every value against its field (1.5 or 300 in an
  integer field, a date that is not one) between Append and Post. A value it
  refused raised with the dataset still in dsInsert and some fields of the row
  already written, so the next Append, Post or CheckBrowseMode of a dataset that
  lives on (a memtable on a form, a dataset shared by a server) stored that row.
  A row that raises, or whose Post fails, is now cancelled before the error goes
  on; the rows read before it stay.

- **Fix freeing an MCP server while a listen still waits for a Publish to its client** (2026-11-28 – tempraturbo)
  The destructor waited at most 2 seconds for the open listens to leave and then
  freed the lock and the lists; a listen held by a Publish sending to a slow
  client (its send has a timeout, often longer) then used freed memory. The
  destructor now waits until every call still running, a listen included, has
  left. The doc comment of TRALMCPChannel.Notify also says that it is called
  from several threads at once, so a third-party channel keeps its writes apart.

- **Fix an MCP task that ends at once being freed before its thread was linked to it** (2026-11-28 – tempraturbo)
  A task's thread started inside its constructor, before DoToolCall linked it to
  the task and read the task's first snapshot. A tool that finished in that gap,
  with a short TaskTTL, let another request prune the task: DoToolCall then wrote
  to a freed object and the thread was never freed. The thread now starts
  suspended; it is linked to its task and started under the server's lock, and
  the snapshot is read before the lock is released.

- **Fix the SMTP server's reply to a line too long, a BDAT without a size or too many unknown commands getting lost as the connection closes** (2026-11-28 – tempraturbo)
  Closing with the client's bytes still unread made the system reset the
  connection, and on Windows the client lost the reply. These closes now shut
  down the sending side after the reply and read and discard what the client
  still sends, for 2 s or 1 MB at most, as the IMAP and POP3 servers do.

- **Fix the LiveBindings adapter cutting integers above 2^31 (Unix times in milliseconds, 64-bit ids) and writing the cut value back: integer fields are Int64 now; inserting a record or taking one out moves it instead of copying every record through text (200 records taken out of 10000: 7.1 s before, under 1 ms now)** (2026-11-28 – tempraturbo)

- **Fix the Discord and Slack channels hanging or crashing when the gateway says Hello again or asks for a reconnection: the heartbeat and reconnection threads belong to the channel, which stops and waits for them before it replaces or frees them** (2026-11-28 – tempraturbo)

- **Fix the Delphi wizard leaking a registry key each time it looked up the projects folder, and GetCurrentProject never finding the active project** (2026-11-28 – tempraturbo)

- **Fix Refresh of the chat webhook module freeing the routes that running requests still use** (2026-11-28 – tempraturbo)
  Refresh, the documented way to take in a channel while the server runs, freed
  every route and hook and made them again in the module's Routes, while other
  threads were matching those routes or running a hook. The routes of the
  channels are now a set built whole and put in place with one write
  (TRALSnapshots): a request keeps the set it found, a replaced set stays until
  the module goes, and the module's Routes stay the application's.

- **Fix a chat channel freed while its outbox still delivers through it** (2026-11-28 – tempraturbo)
  The bot heard of a freed channel only through its free notification, which fires
  after the channel's destructors have freed its HTTP client, rates and
  capabilities, so the outbox thread could still deliver with them, and the bot
  changed its outbox list without its lock. A channel now tells the bots it is
  linked to from BeforeDestruction, before anything is freed: the bot stops the
  channel's outbox, waits for the delivery under way and lets it go, under its
  lock, and makes no outbox for a channel being freed.

- **Fix JSON-RPC methods registered by RALJSONRPCRegisterObject freeing twice a TRALJSON parameter they return: a value of the request (a parameter or what is inside one) is answered as a copy, any other value the method returns is still the answer's** (2026-11-28 – tempraturbo)

- **Fix controller actions freeing twice the object they return when it is their body or a controller field, overloads all running the first one, and actions that answered through the response getting a 204** (2026-11-28 – tempraturbo)
  TRALControllerRoute frees the object an action returns only when nobody else
  owns it: not the request, the response, the controller, a body object it was
  handed, what an object field of the controller holds, a component with an
  owner, nor the result of an action marked [KeepResult]. A route keeps its own
  method, so each overload of a controller method runs itself. A procedure
  answers 204 only when it neither answered through its TRALResponse parameter
  nor streamed. A query, path or header value that is not a value of its
  parameter's type (an unknown enumeration name, 300 for a Byte) is a 400 that
  names the parameter, never an ordinal the type does not have.

- **Fix the object binding writing -1 or a cut value into a number that does not fit, freeing an object a setter kept, and reading CSV and forms wrong** (2026-11-28 – tempraturbo)
  A JSON value is converted before its property's setter runs, and refused with
  ERALObjectJSON naming the member when it does not fit: 1.5 or an object in an
  Integer no longer becomes -1, 4294967297 no longer becomes 1, 300 in a Byte,
  an ordinal outside an enumeration and a number past Int64 are refused, 1e3 is
  1000, and a Cardinal above High(Integer) is read and written whole. The same
  holds for records and arrays (TRALObjectRTTI) and for datasets.
  A null with NullAs = naClear frees the object it replaced only when nil went
  straight to a field; a setter decides what becomes of the object it replaces.
  An object read for a nil property is filled before it is handed to the setter
  and freed when the setter only copied it.
  CSV fields keep their UTF-8 bytes on Delphi (they were appended a character at
  a time through the ANSI code page), and a header that names a column twice is
  refused. A form field that comes more than once is no longer an unreadable
  body: a list or set property takes every value, any other the last one.
  Names are worked out once per class (RALObjectProps) and the validation
  patterns once each (RALPatternMatch, up to RALMaxCachedPatterns), so reading
  1000 objects of 30 properties takes 18 ms instead of 796 ms on Delphi and
  40 ms instead of 295 ms on FPC, and the threads no longer queue on one lock.

- **Fix the WhatsApp Web channel losing the resend a retry receipt asked for** (2026-11-28 – tempraturbo)
  A message was marked seen before it was decrypted, so when decryption failed
  and the channel asked the sender for it again, the resend (same id) was taken
  for a duplicate: it got only its receipt and was lost while the sender saw it
  delivered. The mark is written now only once the message decrypted.

- **Fix the WhatsApp Web binary decoder reading outside the frame for a 32-bit length near 2 GB** (2026-11-28 – tempraturbo)
  GetBytes tested FPos + ACount, which overflows Integer for a binary32 length
  close to MaxInt: the test passed, FPos went negative and the next byte was read
  before the buffer. The length is now compared with what remains of the frame.

- **Fix MCP tasks freed while their thread still used them, and listens that stall every call** (2026-11-28 – tempraturbo)
  - A task is freed only once its thread is done with it, and freeing the server
  waits for its task threads instead of one second. TaskTTL counts from when a
  task finished, so a task that ran longer than it still hands over its result.
  - Every way out of a task's thread files a final state: a TaskStore or a listen
  that fails no longer kills the thread and leaves the task working or waiting
  for input forever, a thread that cannot start leaves no task behind, and a
  task cancelled while it waits for input no longer runs its tool once more.
  - Notifications go out to the listens after the server's lock is released: a
  client that stops reading its listen no longer makes every MCP call wait.

- **Fix the MCP database tools leaking a row when a value fails to read** (2026-11-28 – tempraturbo)
  A row went into the answer only after every value of it was read, so a value
  that raised left the row behind. It goes in first now, and the names of the
  columns are read once per query instead of once per row.

- **Fix MCP stdio cutting messages that hold text outside ASCII** (2026-11-28 – tempraturbo)
  The stdio transport and the stdio client of TRALMCPClient looked for the line
  feed in a UTF-16 copy of the bytes and cut the UTF-8 text at that position, one
  byte off for each character outside ASCII before it, so any accented text broke
  the call on Delphi. The line feed is now looked for in the bytes, and only in
  those not searched yet.

- **Fix the EventBus hanging when a handler unsubscribes while another thread delivers to it** (2026-11-28 – tempraturbo)
  A subscription kept only the last thread that entered its handler, so a handler
  unsubscribing itself waited for its own call forever when another thread had
  delivered meanwhile, and an Unsubscribe from outside could return while another
  thread still ran the handler. Each thread now keeps the calls it is inside of on
  its stack, and the wait counts only the calls of the other threads.

- **Fix protobuf decoding taking quadratic time on map fields, unknown fields and repeated fields: map entries are settled once at the end of the message (the last entry of a key still wins), unknown fields and repeated values grow by doubling, and a packed run is counted and sized once** (2026-11-28 – tempraturbo)
  50 000 map entries decode in milliseconds instead of 15 s on Delphi; on FPC, 4 million repeated int32 or unknown fields take 0.24 s and 0.19 s instead of 1.7 s and 1.1 s. Units written by an older ralprotoc keep working; run ralprotoc again for the gain on maps and repeated strings.

- **Fix JSON-RPC methods registered by RALJSONRPCRegisterObject that take an enumeration other than Boolean: they always answered Invalid params, and now take the name of a value (in any case) or its ordinal** (2026-11-28 – tempraturbo)

- **Fix the template engine taking one global lock and asking the disk for a file's date on every lookup** (2026-11-28 – tempraturbo)
  Every render, and every partial of every item of a list, looked the template up
  under one critical section and, with WatchFiles on, called FileAge there. A
  compiled template is now found in a sorted table read with no lock (published
  whole on each change, the old ones kept until the engine goes, as the compiled
  trees always were), and a file's date is asked at most once per WatchInterval
  (2000 ms by default; 0 asks every time). A list of 1000 items with a file
  partial, 4 threads x 100 renders on Win32: 36 s before, 0.3 to 0.4 s after.

- **Fix the hypermedia plugin choosing HAL, JSON:API or HTML by where the type sits in Accept instead of its RFC 9110 weight** (2026-11-28 – tempraturbo)
  'text/html;q=0, application/json' got the HTML page, and the order of the text beat
  the weights. Each type now weighs the q of the most specific media range that
  matches it (q=0 refuses it, q read with a '.' whatever the locale), the highest
  wins, and the route's JSON stays unless a format outweighs it or the client named
  that format at the same weight; a wildcard alone never rewrites the answer.

- **Fix the hypermedia plugin losing a links object on every request whose route JSON had _links already** (2026-11-28 – tempraturbo)
  The object made for _links was put into a member that existed (a route relaying
  HAL from another API), the JSON object refused it and nothing freed it; the answer
  went out untouched. The route's own _links now stay, gaining only the relations of
  the resource they lack, and a Links list naming a relation twice leaves nothing
  behind either.

- **Fix TRALStatefulModule freeing an instance and its routes under a call still running when the server stops** (2026-11-28 – tempraturbo)
  ServerDeactivating freed every session, the shared instance and the routes made
  from the resource without looking at the calls on them: a handler that took a
  while went on in freed memory and its Release wrote there. Now the calls that
  come while the server stops are answered 503, an instance no call runs on is
  freed at once and one in use by its last call, and the routes stay until the
  server starts again or the module goes.

- **Fix the OpenAPI document of two routes with one path, as Server.Get and Server.Post make: one path item holds the methods of both, nothing is leaked per request, and a method both take no longer answers 500** (2026-11-28 – tempraturbo)
  Only the last method of the second route joined the existing path item; the
  object holding the others was never freed, a method both routes take raised
  a duplicate member (500, the whole paths object leaked), and a route with no
  method to document put an unset pointer in the document. The path item is
  now found or made before the methods, a method already there is left to the
  route that wrote it first, and the paths are freed when a route raises.

- **Fix a TRALSOAPClient freed with Execute(ebMultiThread) calls still running: the calls are cancelled and waited for with no deadline, so no call thread goes on in the freed client** (2026-11-28 – tempraturbo)
  The destructor waited at most ConnectTimeout + RequestTimeout + 1 s, which
  retries and a slow answer outlast, and then freed the client while the call
  thread was still in Send; its OnTerminate later ran on the freed object.
  TRALSOAPClient now overrides TRALClient.WaitPendingRequests (now virtual):
  it sets the protected TRALClient.CancelPending, so the call refuses its
  next attempt (no retry, no other BaseURL) as the client's own request
  threads do, and pumps Synchronize until every call thread ended.

- **Fix XPath paths with a descendant step taking quadratic time on large documents: a node reached from several contexts is kept once through a hash set of the nodes, and a step from one context skips the check** (2026-11-28 – tempraturbo)
  Each node a step matched was looked up in the list of nodes already
  selected (TList.IndexOf), so '//item' over 100000 items made 5*10^9
  comparisons. The set is local to one evaluation, so a document read by
  many threads at once needs no lock. Win32, 30000 items: //item 172 -> 0 ms,
  //a//item 140 -> 0 ms, //*//item (nested contexts) 453 -> 15 ms.

- **Fix QoS 1 and 2 messages a TCP connection had in flight never reaching the MQTT-SN client that resumes its session: they go to the front of the session's queue, in order, for the gateway to deliver** (2026-11-28 – tempraturbo)

- **Fix the MQTT broker publishing the will of a connection taken over at once although its Will Delay had not passed and the session went on [MQTT-3.1.3-9]** (2026-11-28 – tempraturbo)
  A connection taken over now loses its will as any connection lost does: with a Will
  Delay it waits, so the connection that resumes the session (also an MQTT-SN client)
  makes it void, and a session that ends - a Clean Start, its expiry - publishes the will
  that waited [MQTT-3.1.2-8].

- **Fix MaxSessionsPerUser of the MQTT broker not counting a session claimed from an old journal: a user at the limit is refused (0x97) as for a session it would open** (2026-11-28 – tempraturbo)

- **Fix the MQTT REST bridge answering 500 to a client's error: a topic past MaxTopicLevels is 400 Bad Request, a retained message past MaxRetainedMessages or MaxRetainedSize is 507 Insufficient Storage** (2026-11-28 – tempraturbo)

- **Fix MaxSessionExpiry of the MQTT broker not ending the sessions its journal kept: those of 3.1.1 "forever", of an older version or of a higher limit expire after it as well** (2026-11-28 – tempraturbo)

- **Fix MQTT brokers that authenticate clients in OnConnect: a client the handler accepts that nothing else proved has the user name it declared as its user again** (2026-11-28 – tempraturbo)
  Since the user became what the authentication proved, every client such an
  application accepted was the user '': per-user rules stopped matching, %u rules were
  ignored, any client could take the client identifier of any other and the whole fleet
  shared one MaxSessionsPerUser. When OnConnect accepts a client that no authenticator,
  Users entry or enhanced authentication proved and leaves AClient.User empty, the
  declared UserName is now its user: the application judged that name. The MQTT-SN
  gateway's logins go through the same rule (LoginClient).

- **Fix the MQTT broker on Delphi taking two client identifiers that differ only in how an accented letter is written for the same session: identifiers, user names and topics are compared by their bytes** (2026-11-28 – tempraturbo)
  Delphi's sorted TStringList compares with the locale, which takes a precomposed letter
  and the letter with a combining mark for equal strings, so a second client took the
  session of the first. TRALMQTTStringList compares code units on Delphi (and turns
  UseLocale off on FPC) for the sessions, the users' session counts, subscriptions,
  shared groups, the journal's state and the MQTT-SN gateway's clients.

- **Fix the MQTT broker reading a connection it is closing: after a refused CONNECT or AUTH, a DISCONNECT or a takeover nothing more the client sends is served [MQTT-3.1.4-6]** (2026-11-28 – tempraturbo)
  A refused enhanced authentication left the connection reading, so the AUTH packets
  that followed were judged again, counted again by brute force and answered with
  another CONNACK.

- **Fix the MQTT broker closing a client whose queue of QoS 1 and 2 messages is larger than MaxOutboxSize: the broker's own messages fill half of the outbox and its answers keep the other half** (2026-11-28 – tempraturbo)
  Filling the outbox from the queue stopped only once it held MaxOutboxSize, so any
  answer queued after it (a PUBACK, a PUBREL, a PINGRESP) went past the limit and the
  client got DISCONNECT 0x97 although it was reading. Now the messages the broker writes
  of its own accord (QoS 0 copies, the queue, a PUBREL sent again) stop at half of the
  limit and wait until the client read down to a quarter; the answers are counted from
  the last of those messages, against the other half, so 0x97 goes only to a client that
  keeps sending without reading. Any message fits an empty outbox, any answer when no
  other one waits.

- **Fix the SMTP, IMAP and POP3 clients and the mail queue decoding the UTF-8 text of a line by the ANSI code page on Delphi** (2026-11-28 – tempraturbo)
  A line or literal the mail link read was a RawByteString labelled with the ANSI
  page, so a string made of it (an SMTP reply in an exception, a log line) decoded
  its UTF-8 bytes as Windows-1252; the link labels them UTF-8 now. The queue reads
  an envelope recipient with UTF8ToString again: a StringRAL cast of a RawByteString
  keeps its ANSI label, and string() of it decoded the UTF-8 the same way; the
  store reads the subscriptions into a UTF-8 string for that reason.

- **Fix mailbox subscriptions and the answers of the IMAP client losing UTF-8 text through the ANSI code page on Delphi** (2026-11-28 – tempraturbo)
  TRALMailStore saved the subscriptions with TStringList.SaveToFile, which writes
  the ANSI page on Delphi: a mailbox named in Cyrillic or Chinese came back from
  LSUB as question marks. They are written and read as UTF-8 now. The IMAP client
  kept the lines and literals of an answer in TStringList and TStringStream, which
  take bytes through the ANSI page on Delphi (a double-byte page changes them); it
  keeps them as the bytes that came, and FetchSummaries reads the header fields
  from those bytes. The mail queue writes its envelope from the UTF-8 of each
  path, without a trip through UnicodeString.

- **Fix the mail store writing its whole index again for every message it took and every flag change, and the IMAP server marking \Seen one message at a time** (2026-11-28 – tempraturbo)
  A FETCH BODY[] of every unread message of a large INBOX wrote the index (tens of
  bytes per message) once per message, with the mailbox locked on the poll thread:
  quadratic in the mailbox. The store now appends each change to a journal next to
  the index (index.log: a message taken, flags set, messages expunged), stamped
  with the generation of the index it follows, and writes the index whole only when
  the journal holds as many records as the mailbox has messages, or when the
  mailbox is opened again after the journal was written (a last line a crash cut
  short is ignored). SetFlags keeps for the undo only the entries it changes. The
  IMAP server gathers the \Seen of a FETCH and hands them to the store once per
  pass of its output pump. 3000 messages: taking them 10.6 s to 5.7 s, 3000 single
  flag changes 9.6 s to 1.5 s; 10000 single changes take 4.5 s (linear).

- **Fix TRALSendMail keeping an SMTP client and its open connection for every thread that ever sent, and the mail queue for every worker it ever had** (2026-11-28 – tempraturbo)
  The action and the queue kept a copy of Client per system thread id and freed them
  only when Client changed or the component died, so a server sending from its
  request threads piled up clients and sockets (CLOSE_WAIT once the SMTP server timed
  them out). Both now take a copy from a TRALSMTPClientPool and give it back after
  the send: at most 8 idle copies (the queue: one per worker) wait with their
  connection, the others close. Changing the queue's Client also frees its copies.

- **Fix the IMAP server taking the mailbox name of an APPEND sent as a literal for the message, which refused the APPEND as if the mailbox did not exist** (2026-11-28 – tempraturbo)
  RFC 9051 lets the mailbox be any astring, a literal among them, which clients
  use for UTF-8 names with UTF8=ACCEPT. Only the literal after the mailbox is the
  message now.

- **Fix a stack overflow of the MQTT broker on a topic of thousands of levels: the topic tree is walked and freed without recursion** (2026-11-28 – tempraturbo)
  A Topic Name or Filter may have 32 768 levels; matching, subscribing and freeing the tree went one call deeper per level, past the 1 MB stack of a poll thread. Every walk of TRALMQTTTopicTree is now a loop over an explicit stack. Child levels are found in a hash table per level (RALKeyedHash) instead of a TStringList, so Delphi no longer converts every level to UTF-16 to look it up. MatchNames, First and All walk a tree of Topic Names (the retained messages).

- **Fix the MQTT decoder growing the filters of a SUBSCRIBE and the Subscription Identifiers one at a time, quadratic on a large packet** (2026-11-28 – tempraturbo)
  Both now grow by doubling. The broker and the client check a payload of Payload Format 1 as UTF-8 in place (RALMQTTValidBytes) instead of copying it into a string first.

- **Fix the Data API answering 500 after inserting into a SQLite table WITHOUT ROWID** (2026-11-27 – tempraturbo)
  When the body leaves out a key that a DEFAULT fills, the key is read back by the
  rowid, which such a table does not have: the row went in and the client got a
  500, so a retry inserted it twice. A read back that fails now answers 201
  without a body, as any key that cannot be told.

- **Fix an access violation in the Data API on RQL sort() or limit() inside and(), or() or not()** (2026-11-27 – tempraturbo)
  sort() and limit() fill the query and leave no node, so rql=and(sort(id)) put a
  nil child in the group and building the SQL read it: a 500. The parser refuses
  them inside a group with ERALDBFilterError, answered 400 with its message; beside
  a group they work as before.

- **Fix the DBWare envelope taking cubic time to read statements with many params on Delphi** (2026-11-27 – tempraturbo)
  Each param appended made Delphi's TParams look every name up again, so reading a
  statement of 255 params cost 0.2 s, and 100 such statements 23 s of CPU spent on
  the body of opensql, execsql, applyupdates, getsqlfields or a procedure call
  before the SQL was judged. TRALDBSQLCache reads the params of a statement, and
  the outputs of an answer, inside BeginUpdate: those 100 statements now take
  16 ms, 1000 of them 141 ms (Delphi 12, Win32).

- **Fix the MySQL drivers answering 0 as the last insert id after a CALL or LAST_INSERT_ID(expr)** (2026-11-27 – tempraturbo)
  Asking MySQL for last_insert_id() only after an INSERT or REPLACE also lost the id
  of a procedure that inserts (CALL nova_venda(...)), of the sequence idiom UPDATE
  seq SET id = LAST_INSERT_ID(id + 1), of LOAD DATA and of a text holding a second
  statement. The FireDAC, Zeos and sqldb drivers ask after those again; a plain
  UPDATE or SET still costs one trip. RALDBIsInsert is now
  RALDBMaySetLastId.

- **Fix the service host not compiling with FPC for Linux** (2026-11-27 – tempraturbo)
  FPC 3.2 declares FD_CLOEXEC only for the BSDs, not in BaseUnix on Linux, the
  systemd target of TRALServiceHost: the unit stopped at "Identifier not found".
  The host now uses a constant of its own (1, its value on every POSIX system).

- **Fix TRALConfig reading a configuration file without a byte order mark as ANSI: it is UTF-8 unless FileANSI is set** (2026-11-27 – tempraturbo)
  A mark (UTF-8, UTF-16 little or big endian) still decides, on every compiler.
  A list value is split at commas only, so 'Porto Alegre, Paris' is two items.

- **Fix the service host losing a stop asked right before a reload, and its signal handlers taking a lock** (2026-11-27 – tempraturbo)
  SIGTERM/SIGINT and SIGHUP set flags of their own and wake the host with one
  write() to a pipe, which is async-signal-safe (TEvent.SetEvent takes a mutex);
  the host reads the flags before each wait and a stop wins over a reload asked
  with it. The service manager's parameter change and RequestReload ask a reload
  the same way on Windows.

- **Fix the service container using a freed scope when a per-request service is asked for after the request finished** (2026-11-27 – tempraturbo)
  The ask now raises (emContainerRequestFinished). A scope also holds a lock of
  its own while it looks for and makes an instance, so threads of one request
  (threads its handler waits for) get one instance instead of racing on its list.

- **Fix the file job store losing jobs whose data it could not read or whose marker was moving** (2026-11-27 – tempraturbo)
  A job whose data file is open elsewhere (an antivirus, a backup) goes back to
  the ready jobs, one whose data is missing or damaged goes to the dead jobs,
  and Claim raises ecJobDataBusy or ecJobDataDamaged, which the queue passes to
  OnError. Only an exclusive Open clears data files that have no marker: in a
  shared folder another process may be moving the marker while Open looks for it.

- **Fix the NgHttp2 server with ExecuteInPollThread freezing its poll thread on a streamed answer, and its plugins waiting on that thread** (2026-11-27 – tempraturbo)
  With ExecuteInPollThread the handler runs on the poll thread that owns the
  session: a live stream above 1 MB waited for that same thread to drain it (30
  s, then the stream was cut), and a Detach held it for good, with every other
  connection of the thread. On the poll thread the answer has no live writer
  now: a streamed answer goes out whole when the handler returns and Detach
  raises. The server answers RunsOnEventLoop True in that mode, so the
  concurrency gate answers 503 at once instead of waiting there.

- **Fix the NgHttp2 server running a request with the cut part of a body above its size limit, and telling the client it could send it again** (2026-11-27 – tempraturbo)
  Past the limit the stream was reset with REFUSED_STREAM, which tells an HTTP/2
  client the request was not processed and may be retried, but it was not
  marked: when the end of the stream came in the same read the request ran with
  the body cut at the limit, and its size passed the check. The stream is marked
  now and answers 413 at once, without its body; what still comes is ignored.

- **Fix the Sagui engine crashing the process on a Streaming route that answers fast, or on a handler error with RaiseError** (2026-11-27 – tempraturbo)
  A Streaming route's handler thread freed the stream context and its queue
  right after it committed, while the libsagui callback, woken by the commit,
  still had to read them and hand the queue to libmicrohttpd: the context is
  counted by reference now (the callback and the thread). RaiseError no longer
  raises inside the libsagui callback, which is called from C: the 500 is the
  answer and OnServerError still hears it. The stream readers called from C turn
  an exception into a cut body.

- **Fix the FireDAC, Zeos and sqldb drivers asking MySQL for last_insert_id() after every statement** (2026-11-27 – tempraturbo)
  One more trip to the server for each UPDATE, CALL or SET: an ApplyUpdates of 1000
  statements made 2000. They ask only after an INSERT or REPLACE now (RALDBIsInsert,
  which skips blanks and comments), and ExecSQL answers 0 as the last insert id after
  other statements.

- **Fix the Data API answering the wrong record, or 400 after the insert, for a key the database generates** (2026-11-27 – tempraturbo)
  The insert read the key with lastval() on PostgreSQL, the last sequence of the session,
  which a trigger writing an audit row moves; it read one integer only, so a uuid or text
  key from a default found no record, and a composite key half sent answered 400 with the
  row already written. Now every key column comes back with the row: INSERT ... RETURNING
  on Firebird and PostgreSQL (TRALDBDialect.InsertReturning), else the dialect's
  InsertedKeysSQL, by rowid on SQLite and by the auto-increment column and
  last_insert_id() on MySQL, which triggers do not move. A key that cannot be told answers
  201 without a body. LastInsertIdSQL gives way to those two.

- **Fix the Data API reading a freed catalog, locking up in tmDatabase and keeping tmSchema connections** (2026-11-27 – tempraturbo)
  A request now holds the catalog of its resource until it ends (TRALDBCrudCatalog,
  counted): a request that read the catalog again (CatalogLife over, CatalogLife 0,
  ReadColumns, the Swagger schema) freed the one another request was still reading.
  tmDatabase: the tenant pool knows its tenant (no module lock while the pool holds its
  own), and the idle pools are taken out under the module lock, judged by the requests
  that hold them, and freed outside it. A request connecting a tenant (pool lock, then
  module lock) and another looking at the idle pools (module lock, then pool lock)
  waited for each other forever, and every later request of the module with them. The
  idle pools are looked at once a second.
  tmSchema: a failed set search_path or use gives the connection back, and the request
  takes its connection inside its try, so nothing is lost when that fails; an exhausted
  pool answers 429, as on the routes of TRALDBModule; tmSchema over another database
  raises ERALException 6018 (a 500).

- **Fix the Firebird catalog of the Data API failing with "Token unknown" on every table** (2026-11-27 – tempraturbo)
  The catalog query of RALDBTableInfo named one of its columns char_length, a
  reserved word of Firebird, so the query did not parse and TRALDBCrudModule
  and TRALGraphQLDBBinding answered 500 for every Firebird table. The columns of
  the query now have names that are not keywords.

- **Fix the stored procedure route still spending minutes on Delphi when a request carries thousands of names** (2026-11-27 – tempraturbo)
  On Delphi, TParams.Items answers the first param of each item's name, looked
  up again after every change of the list, so a TParams holding the 50000 names
  of a JSON body cost minutes to fill and to walk, whatever the index of names
  did. The route now asks the catalog with the names alone and makes TParams
  only of the params the procedure takes; what else a client sends was never
  bound, and OnValidateProc sees the params of the call, as its comment says.
  CheckProc is FindProc (the name, Filter, the catalog, Schemas) then
  AcceptProc (the catalog's types and OnValidateProc), both protected.

- **Fix the Data API and the GraphQL binding failing on every Firebird table with "Column unknown"** (2026-11-27 – tempraturbo)
  The Firebird catalog gave the column names in lower case, and the dialect
  quotes them; a quoted name is case sensitive in Firebird, so "id" was not the
  column ID of a table made without quotes and every select, insert and update
  of TRALDBCrudModule and TRALGraphQLDBBinding failed. The catalog keeps the
  names, the table's included, as Firebird spells them; the URL still finds a
  column in any case.

- **Fix the Data API answering the first page to _page without _limit, and splitting _in lists at spaces** (2026-11-27 – tempraturbo)
  A list asked with _page alone got the server's page size (MaxPageSize) but no
  offset, so _page=2, 3... answered page 1 again and a client walking to the
  empty page never stopped. The page now counts in the size the list answers,
  the client's _limit or MaxPageSize, also when _limit asked more than
  MaxPageSize; TRALDBQuery.Page keeps the page asked.
  _in and _nin read their list with CommaText, which also splits at spaces:
  city_in=Sao Paulo,Recife looked for Sao, Paulo and Recife. They split at
  commas only now.

- **Fix the Data API storing blob columns as their base64 text and decimals through a Double** (2026-11-27 – tempraturbo)
  TRALDBCrudModule answers a blob (and the Swagger of the resource says
  "format: byte") as base64, but a write passed that text to the column, so the
  column held the base64 characters and the next GET answered the base64 of
  them. RALDBSetParamValue now decodes base64 for ftBlob, ftGraphic, ftBytes and
  ftVarBytes, and answers 400 to text that is not base64.
  NUMERIC and DECIMAL went through a Double both ways, losing every digit past
  the 15th or 16th without a word. A decimal param now takes the digits as they
  came (ftFMTBcd; a number with an exponent still goes as a Double), and a
  decimal field is answered with every digit it holds (RALDBDecimalText). The
  same holds for the arguments and the rows of TRALGraphQLDBBinding.

- **Fix the stored procedure route spending quadratic time on the names a client sends, and its catalog cache growing without end** (2026-11-27 – tempraturbo)
  Each query, form or JSON name was looked up with TParams.FindParam, a walk of
  every param taken so far: a JSON object of 50000 short keys cost over a billion
  text comparisons. The names seen are now kept in a hashed index, the first of a
  name still winning.
  The catalog cache was keyed by the procedure and every name the client sent,
  and Firebird, MySQL and a PostgreSQL function of one signature answer whatever
  the names, so a1=1, a2=1... kept one entry per request until the process
  ended. An answer is kept only when every name sent is a param of the
  procedure, and the cache holds at most 1024 signatures: a full one lets the
  expired go, and all of them when none had expired.

- **Fix opensql and execsql answering an access violation to a request without statements** (2026-11-27 – tempraturbo)
  A DBWare envelope that declared no statement (nine bytes of version 2) reached
  SQLList[0], which is nil, and the access violation went back as a 500 - with
  its memory location when HideErrorDetails was off. opensql, execsql and the
  procedure route now answer such a request 400 "The request carries no
  statement."

- **Fix the fpHTTP client sending an empty Cookie line after the application's cookies** (2026-11-27 – tempraturbo)
  fphttpclient writes a Cookie line for its own list even when it is empty, and
  a server that reads the last Cookie line found none; the line is left out now.

- **Fix the FPC CGI engine leaving the client's IP, port and User-Agent empty** (2026-11-27 – tempraturbo)
  Every plugin that judges by IP saw an empty one, so a black list blocked
  nobody and a rate limit counted every client as one.

- **Fix TRALGraphQLDBBinding freeing the tables of a schema that running requests still read** (2026-11-27 – tempraturbo)
  Reload, a contributor joining or another DBModule rebuilt the schema while
  queries ran, and the binding freed its table entries (with their catalogs)
  under them. The entries are now handed to the schema they were built for,
  which frees them when it goes: TRALGraphQLSchema.Keep owns them, SetResolver
  takes an optional data object and the resolver reads it as
  TRALGraphQLResolve.Data. A request on a replaced schema finishes with the
  tables of that schema.

- **chore: CLAUDE.md notes on the event-loop servers, per-prefix protections, the balancer's head and names, WebSocket origins and DTLS cookies** (2026-11-27 – tempraturbo)

- **Fix the balancer passing on as whole a TLS answer cut before close_notify** (2026-11-27 – tempraturbo)
  An answer framed by the end of the connection was taken as complete whenever the backend's socket closed, so a forged FIN on the way cut a body unseen. TRALTLSChannel.PeerClosedCleanly says whether close_notify came; without it the exchange counts as failed and the client connection is cut. OpenSSL 3, where RAL sets SSL_OP_IGNORE_UNEXPECTED_EOF, reports a missing close_notify as a clean end, so there the check sees it only as OpenSSL does.

- **Fix one slow WebSocket hub holding up the keep-alive clock of every other hub** (2026-11-27 – tempraturbo)
  The clock thread of the process ticked every hub under its own lock, so a ping or close that waited on a client that reads nothing made every route creation and destruction wait too. Each hub is now ticked outside the lock, and removing a hub waits only for its own tick.

- **Fix the accept thread of the socket loop spinning a core while the process is out of descriptors** (2026-11-27 – tempraturbo)
  A failed accept (EMFILE, ENFILE) left the connection queued, so the next poll returned at once; the thread now pauses 20 ms after such a round.

- **Fix proxy configs that include themselves and SOCKS5 fields above 255 bytes** (2026-11-27 – tempraturbo)
  An include that reached its own file again, directly or through a glob, made LoadFromFile and TRALProxyHost.Reload read for ever; the chain of includers is now checked and the loop is an error with file:line:col. A SOCKS5 user name, password or host above 255 bytes went out with its length cut to one byte and the rest read as protocol; it is refused before anything is sent, and the three go out as their UTF-8 bytes, not through the ANSI code page.

- **Fix TRALConcurrencyPlugin freezing the balancer, the MQTT broker and the mail servers** (2026-11-27 – tempraturbo)
  These servers judge requests on the threads of their socket loop, which also
  give the slots back: a request that waited MaxQueueWait for a slot stopped
  every connection of its thread, the ones holding slots included. A server now
  says so (TRALServer.RunsOnEventLoop), and on such a server a full gate answers
  503 with Retry-After at once instead of waiting.

- **Fix JWT key rotation freeing a key in use, a login answer that is not an object crashing the JWT client, and key sets piling up** (2026-11-27 – tempraturbo)
  TRALJWTKeys was walked without a lock while keys were put in at run time,
  and a PEM text that changed freed the loaded key a request might still be
  verifying with: the list is read under its lock, a replaced key is
  retired, and the key is loaded from the text as it was once it finished
  changing. TRALClientJWTAuth cast its login answer to an object before
  looking: an array, a string or a number there read memory it did not own.
  TRALServerOAuth2 (JWKS) and TRALOIDCDiscovery kept every key set they
  replaced, one per minute with an invented kid: the same set read again
  replaces nothing, and only the last 16 are kept. The Digest replay cache
  and TRALOAuth2Store walked all their entries on every call: they look an
  entry up by binary search and prune at most once a second.

- **Fix SHA-1, SHA-256 and MD5 of 512 MiB or more** (2026-11-27 – tempraturbo)
  The last block carried only the low 32 bits of the message length in
  bits, so a digest of 2^32 bits or more did not match FIPS 180-4 or RFC
  1321 (the HMAC of the body cipher on a large upload, a file's hash), and
  one call over 256 MB overflowed the length on Delphi. The whole 64-bit
  length is written now.

- **Fix TRALBSON.Encode refusing a root array nested 512 deep, which ParseJSON accepts by default** (2026-11-27 – tempraturbo)
  The $RALElement document that wraps a root that is not a document counted as
  a level, so the default limit stopped such a root one level short of JSON's.
  It no longer counts, when writing or reading: Parse gives the same array
  back, and 513 levels are still refused.

- **Fix TRALBase64.EncodeAsStream ending in bytes never written when the stream holds less than its Size** (2026-11-27 – tempraturbo)

- **Fix the last multipart part getting lost when the body ends in the close delimiter and a lone LF or CR** (2026-11-27 – tempraturbo)
  Since a delimiter must start a line and end in CRLF, a body ending in
  "--boundary--" and LF (or CR) gave no part at all, where the last part used
  to arrive. At the end of the body the close delimiter may be followed by
  blanks and a lone CR or LF; inside the body nothing changes.

- **Fix route weights, form fields without '=', Latin-1 header bytes and file params read into memory** (2026-11-27 – tempraturbo)
  - A wildcard after a missing optional param no longer weighs less than the
  exact route, which it took over.
  - A form whose first field has no '=' keeps every field; a field without '='
  is a name with an empty value.
  - Header blocks keep their bytes: a Latin-1 value no longer becomes U+FFFD.
  - Cloning a file param of a request opens the same file rather than reading
  it into memory, once per call and per thread.

- **Fix use after free when a client, a stream, a plugin or a module goes away while requests run** (2026-11-27 – tempraturbo)
  - TRALClient.Destroy cancels its pending requests and waits for their threads
  with no deadline: a streamed answer stops at its next piece and no retry or
  other BaseURL is tried, so no thread goes on reading a freed client. A
  client freed from its own OnResponse does not wait for that thread.
  - TRALServer.CloseStreams leaves alone a stream whose last holder let go of it
  (TRALResponseStream.TryHold) rather than holding it again while its
  destructor runs.
  - TRALUpgradeTransport.Close closes the connection once when two threads close
  it at the same time.
  - The stream writer and encoder of the first Send are freed when a wire
  handler or the encoder raises.
  - The linked modules of a server are a published snapshot, and a plugin or a
  module that leaves a running server, freed or unlinked, waits for the
  requests that may still use it (TRALServer.QuiesceRequests).

- **Fix TRALMemoryStore slowing down as clients make up keys** (2026-11-27 – tempraturbo)
  Each of the 16 shards is a hash table keyed per process (RALKeyedHash), its
  entries kept in write order, where a sorted string list was: an insert no
  longer shifts half of the list, pruning unlinks each expired key where it is,
  and on Delphi the keys stay UTF-8.

- **Fix gzip bodies with a file name in the header on FPC** (2026-11-27 – tempraturbo)
  On FPC a whole gzip body was read as if its header were always the 10 bytes
  RAL writes, so one made by the gzip tool (which stores the file name unless
  told not to) or with FEXTRA, FCOMMENT or FHCRC failed with a content check
  error. The header is read now, as the piecewise decoder already did, and a
  stream with no gzip signature is refused.

- **Fix '+' in MQTT topics and URI passwords, and HTML escaping of UTF-8 text** (2026-11-27 – tempraturbo)
  - TRALHTTPCoder.DecodeURL takes APlusIsSpace (True, the form rule, by
  default); a path or the userinfo of a URI keeps '+' (RFC 3986). The MQTT
  REST bridge reads topics with it - the '+' wildcard of casa/+/temp came
  through as a space - and an mqtt:// URI its user name and password.
  - EncodeHTML escapes only & < > " ' and copies every other byte: it took each
  UTF-8 byte for a Latin-1 character, so 'Ola' with an accent displayed as
  mojibake, a space became &nbsp; and '~' became &tilde;. DecodeHTML reads
  numeric references (&#233; &#xE9;) and the HTML 4 Latin-1 and Windows-1252
  names into UTF-8.

- **Fix StringToStream on Delphi: the bytes of the string, not its ANSI conversion** (2026-11-27 – tempraturbo)
  StringToStream is documented as "the bytes of AStr, as they are", and on
  Delphi it converted the text to the ANSI code page first. A compressed,
  encrypted or hexadecimal string came back mangled - TRALCompress.Compress
  and Decompress of a string could not read their own output - and a text
  outside that page lost its characters. Delphi now hands over the same
  UTF-8 bytes FPC always did: the hashes of a text (HashAsString), the binary
  form of the Base64, hexadecimal and cipher string overloads and a multipart
  field set with AsString see UTF-8, as the RFCs that define them expect.

- **Fix hexadecimal decoding of uppercase digits, invalid text and odd lengths** (2026-11-27 – tempraturbo)
  TRALHexadecimal reads 'A' to 'F' as well as 'a' to 'f' (DEADBEEF decoded to
  whatever a register held), raises ERALException (emHexInvalidText) for any
  other character and emHexInvalidLength for a digit with no partner, and keeps
  the digit a read leaves over for the next piece, whatever kind of stream it
  reads. TRALCripto with InputType cotHEX goes through it. DecodeAsStream and
  TRALBase64.EncodeAsStream free the stream they made when they raise, and the
  Base64 encoder no longer loops forever on a stream shorter than its Size.

- **Fix YAML text and numbers: accents kept, every digit kept, keys quoted when they must be** (2026-11-27 – tempraturbo)
  - A quoted YAML scalar keeps its UTF-8 bytes on Delphi ('Numero: 5' with an
  accent came out as mojibake): bytes are copied, not appended as characters
  through the ANSI code page.
  - RALJSONNumberText gives a number its own digits: an integer of any size
  exactly (1234567890123456789 became 1.23456789012346E18), a decimal
  without its trailing zeros (0.30000000000000004 became 0.3). Only an
  exponent goes through a double, 15 digits when they read back the same
  and 17 otherwise, and a value past a double's range stays as written
  instead of -1. TRALConfig and the CSV formatter of objects read it too.
  - A key that plain YAML would read as something else ('@id', '*ref', 'null',
  'true') is quoted, by the same rule as a scalar.

- **Fix datasets that came back different through the BIN, raw JSON and CSV storages** (2026-11-27 – tempraturbo)
  - BIN reads an unsigned 32-bit column (ftLongWord: MySQL INT UNSIGNED,
  PostgreSQL OID) with the 4 bytes it was written with; it took 8 and every
  value after it came out shifted.
  - Raw JSON matches values to fields by name, as RFC 8259 objects have no
  order, and a null or missing member leaves the field null: integers and
  floats came back as -1, texts as '', and dates aborted the load. A value
  that is not of the field's type raises instead of being stored as -1.
  - CSV keeps the line breaks and the blanks at both ends of a text, which RFC
  4180 lets sit inside the quotes.
  - CSV and BSON write field names in FieldCharCase, as BIN and JSON do.
  - Every writer gives back the dataset's controls and bookmark when a field
  raises in the middle, and TRALStorageLink.SaveToStream frees its stream.

- **fix: Atualização de ícone Social Preview** (2026-11-25 – mobius1qwe)

- **Fix the database job queue store losing jobs to SQLite lock errors** (2026-11-25 – mobius1qwe)
  With several workers claiming at once, SQLite answers "database is locked" at
  once when two connections would wait on each other, without the busy timeout,
  and the claim or the completion of a job failed: jobs stayed leased until their
  lease ran out. A statement that meets a SQLite lock is now run again for up to
  five seconds; it changed nothing when it failed.

- **Fix SQLite through FireDAC failing with "database table is locked" between connections** (2026-11-25 – mobius1qwe)
  FireDAC opens SQLite in shared-cache mode by default, where two connections of
  the same process lock whole tables and a writer that meets a lock fails at once
  instead of waiting the busy timeout. The FireDAC link now opens SQLite with
  SharedCache=False, as other drivers do.

- **Fix TCP servers on Windows refusing connections past 200 and spinning on half-closed sockets** (2026-11-25 – mobius1qwe)
  Windows caps a listen backlog given as a number at 200 and refuses every
  connection past it, so the 4096 of RALSocketListenBacklog was 200 there: the
  balancer's upstream refused a burst of 200 simultaneous tunnels. Listen now asks
  with SOMAXCONN_HINT, the only form Windows takes above 200.
  WSAPoll also reports POLLHUP as soon as the peer half-closes, whatever events
  were asked and without POLLIN. A connection that stopped reading after the
  peer's FIN (a TCP tunnel waiting for the other side) woke every poll at once and
  kept the socket loops spinning: 200 tunnels of the balancer took 47 seconds on
  two cores, now 141 ms. A socket that asks for no event stays out of the poll, as
  it does not wake anyone on POSIX, and POLLHUP on a socket that asked to read
  counts as readable, so the read sees the end of the stream.

- **Fix the database job queue store claiming jobs one worker at a time** (2026-11-24 – mobius1qwe)
  Every worker read the same batch of due jobs and tried the first row; the
  others then waited on that row's lock until the winner committed, found it
  taken and moved to the next row, so the claims ran in a line. On a server where
  a commit costs a disk flush (about 30 ms here) four workers did 16 jobs a
  second. Each claim now starts on another row of the batch: 200 jobs in a few
  seconds, through sqldb and FireDAC.

- **Fix the NgHttp2 server losing its GOAWAY when it closes a connection** (2026-11-24 – mobius1qwe)
  After a protocol error, at the end of a session and on the idle timeout the
  server wrote what nghttp2 had queued and closed the socket at once: output the
  channel had not taken yet was lost, and closing with unread input sends RST,
  which can reach the client before the GOAWAY. The connection now closes the way
  the balancer does: it writes everything left, stops sending, and reads and discards
  what the client still sends for up to two seconds (over TLS it closes once the
  output is out). h2spec 6.9.1/2 (window overflow, FLOW_CONTROL_ERROR) now passes
  every run; 145 of 146, the one left being nghttp2's own choice to ignore a
  HEADERS with a lower stream id instead of failing the connection.

- **Fix the build on Lazarus 2.0.12 with FPC 3.2.0, the Lazarus floor** (2026-11-24 – mobius1qwe)
  PascalRALDsgn used TSelectionEditor, which Lazarus 2.0 does not have: there the
  Object Inspector now shows every property, relevant or not. The fpHTTP engine
  overrode TThread.TerminatedSet and used the certificate API of fcl-net from FPC
  3.2.2 (an OnVerifyCertificate that can refuse, the handler's TSSL): on FPC 3.2.0
  the server thread is woken by its destructor, as it already was, and the client
  cannot judge certificates, so a pin is refused before connecting
  (SupportsCertPin is False there), OnValidateServerCert raises, and svAlways is
  OpenSSL's own check. PascalRAL.inc gains RALHasThreadTerminatedSet and
  RALHasFPCertVerify, and the capabilities tool probes both. With Lazarus 2.0 every
  package builds except the ones over Zeos 8 and mORMot2, which do not build on
  FPC 3.2.0 themselves.

- **Fix PostgreSQL in DBWare: a Port refused every sqldb connection, and stored procedures with outputs answered wrong values** (2026-11-24 – mobius1qwe)
  Found running DBWare against a real PostgreSQL 18 server for the first time.
  The sqldb driver passed the port as 'Port', which libpq rejects ("invalid
  connection option"): it now writes 'port' for PostgreSQL, once per connect.
  A PostgreSQL CALL answers its outputs as text whatever format is asked, and
  sqldb reads them as binary, so an INOUT 42 came back as 875692032 (FPC 3.3
  raises instead): on sqldb the call now goes through libpq in text, on the
  connection of the transaction (FPC 3.2.2 and 3.2.3 on), and text outputs are
  converted to the type of their param with ISO dates and '.' decimals. A
  function with OUT params now answers them in the params, as a procedure
  does, instead of an empty params part next to a one-row result set; the
  columns of RETURNS TABLE and SETOF functions stay rows and are no longer
  listed as outputs.

- **Fix the mORMot2 engine for mORMot2 2.4.17934 and later, which did not compile** (2026-11-23 – mobius1qwe)
  mORMot2 changed two things the Synopse engine relies on. From 2.4.16714 every
  thread of its own hands back its log slot itself and the thread events take a
  TThreadAbstract: the engine then passes no OnStart/OnStop (older versions keep
  the empty OnStart and TSynLogFamily.OnThreadEnded). From 2.4.17934 the http.sys
  server lives in mormot.net.server.win and THttpServerRequest.HttpApiRequest is
  gone: the unit is used when mormot.net.server no longer declares
  THttpApiServer, and the raw request (HTTP/2 flag, client IP and port) is
  read from the THttpApiServerRequest object through a class of the same layout.
  Builds against older mORMot2 releases are unchanged.

- **Fix the balancer and the proxy module taking the only server of an upstream out after MaxFails failures: as in nginx, a group of one server is never taken out, so one failed connection no longer refuses every request for FailTimeout ms** (2026-11-23 – mobius1qwe)

- **Fix the inflate limit of WebSocket messages on Delphi 12 and later for Win64: TMemoryStream there has a second Write that WriteBuffer calls, so a permessage-deflate bomb was inflated whole instead of closing the connection with 1009** (2026-11-23 – mobius1qwe)

- **Fix the memory the mORMot2 engine kept for every start of TRALSynopseServer: its worker threads now tell mormot.core.log they ended, so the number and name it keeps for each thread is given back instead of growing with every Active := True (the thread pool of the threads mode also needs mORMot2 to pass OnStart on to it)** (2026-11-23 – mobius1qwe)

- **Fix TRALJSON.ParseJSON of a stream that is not at its start: it parses the whole stream again, as in 1.x, so a DBWare or storage load from a stream left at its end no longer fails with 'Expected a JSON value' (TRALJSON.LoadFromStream still parses only the rest)** (2026-11-23 – mobius1qwe)

- **Fix the Protobuf parser on Delphi before 10.1 and the self-signed certificate plugin and the MCP client on Delphi for Linux, which did not compile there** (2026-11-22 – mobius1qwe)

- **Fix the actions of the mail, MQTT and SOAP packages on Delphi XE2: without System.Actions they linked Vcl.ActnList into the runtime package and the design packages did not build; TRALSendMail, the MQTT actions and TRALSOAPExecute now need Delphi XE3 or Lazarus** (2026-11-22 – mobius1qwe)

- **Fix the Protobuf, Redis, event bus and SOAP client packages on Delphi XE2 to 10 Seattle: a byte appended to a UTF8String, an Int64 for-loop variable and TThread.Current did not compile there** (2026-11-22 – mobius1qwe)

- **Fix the XML storage, SOAP and the GraphQL database binding on Lazarus with FPC 3.2.2, which has no ftShortint, ftByte, ftLongWord, ftExtended or ftSingle; there the 8-bit types read as ftSmallint and an unsigned 32-bit one as ftLargeint** (2026-11-22 – mobius1qwe)

- **Fix DBWare requests that ask for the BSON storage: RALStorageBSON registers its link again, so the server no longer answers 500 with 'No TRALStorageLink found'** (2026-11-22 – mobius1qwe)

- **Fix the access violation when code read AsString, AsInt64, AsNumber or AsBoolean of a JSON member that TRALJSONObject.Get did not find (a DBWare schema without some field, any JSON missing a member): a missing member now reads as null, so AsString is empty and the others raise their coded error** (2026-11-22 – mobius1qwe)

- **Fix the Lazarus package advancedhttpral on any machine but the maintainer's: it named a folder of one machine for the AdvancedHTTPServer sources; they now come from the build macro AdvancedHTTPServer or, without a value, the ADVANCEDHTTPSERVER environment variable** (2026-11-22 – mobius1qwe)

- **Fix the Release and Win64 builds of SynopseRAL and XSocketRAL from the IDE, which found the mORMot2 and Delphi-Cross-Socket units only in the Debug Win32 configuration, and the build of RALCompressBrotliPackage on any machine but the maintainer's, whose folder its search path named** (2026-11-22 – mobius1qwe)

- **Fix the FastCGI engine closing the connection when a record arrived in more than one TCP segment (a request body nginx sends in 64 KB records), and answering a status without its reason phrase, which nginx passed on as "HTTP/1.1 404" with no space after the code** (2026-11-16 – mobius1qwe)
  A record is now read until it is whole. RALHTTPReason also knows the 1xx, 2xx and 3xx phrases, so the problem details title of such a status is filled too.

- **Fix servers on the RAL socket loop (TRALBalancer, MQTT broker, mail servers, NgHttp2) leaving an incoming connection waiting up to 100 ms: a wake that arrived while the poll thread drained its waker was lost, and later wakes sent nothing until the poll slice ran out** (2026-11-16 – mobius1qwe)
  With a connection per request the loop went from 4,500-14,000 to about 50,000 requests per second, and the slowest request from 101 ms to about 5 ms (FPC, Linux, 64 clients). The wake count is now cleared after the drain.

- **Fix TRALChatWebhookModule handing the bot only every other message of a webhook that carries several (the batches of the gateways and of Meta)** (2026-11-13 – mobius1qwe)

- **Fix TRALJobDBStore on SQLite through sqldb: the times of a job read back (when it is due, its lease) came cut to 32 bits, because sqldb reads a column declared integer as 32 bits; its table is now made with bigint columns** (2026-11-13 – mobius1qwe)

- **Fix TRALIMAPClient counting one message too few after deleting (the tagged OK of EXPUNGE was read as one more expunge) and refusing a login when the server repeats its capabilities before the tagged OK** (2026-11-13 – mobius1qwe)

- **Fix RALModuleMailPackage not compiling on Delphi XE2 to 10 Seattle (a character type that was a WideChar there) and two compiler warnings on Delphi 10 and Linux64** (2026-11-13 – mobius1qwe)

- **Fix PascalRAL not compiling on Delphi XE2 to 10 Seattle: RALTypes compared the system code page with CP_UTF8, which those versions declare only in the Windows unit** (2026-11-13 – mobius1qwe)

- **Fix accented display names read short on Delphi: RALMailMIME, TRALSMTPClient and TRALSMTPServer now find positions in UTF-8 text by bytes (RALMailPos), so a name such as "Ana Élén" in From or Cc, or a non-ASCII user name in AUTH PLAIN, is read whole** (2026-11-13 – mobius1qwe)

- **Fix binary data turned into '?' where the system code page is UTF-8 (Linux, macOS, Android): StringToBytes and BytesToString now copy the bytes as they are there, so TRALBase64.Encode(s, True) keeps every byte, and the JWK that TRALOpenSSL builds for an RSA key no longer has a corrupt modulus on FPC for Linux** (2026-11-12 – mobius1qwe)

- **Fix the fpHTTP server on Linux waiting on sockets with select, which breaks past descriptor 1024: WebSocket connections and the live stream check now use poll** (2026-11-11 – mobius1qwe)

- **Fix Mustache standalone lines and block indentation in template inheritance, matching the whole official mustache/spec** (2026-11-10 – mobius1qwe)

- **Fix RALMD5 stopping FPC for 32-bit x86 with "Internal error 200309041" when a project builds the sources at -O2** (2026-11-08 – mobius1qwe)
  Fix: FPC 3.2 for i386 runs out of registers on TRALMD5.Compress with register variables (-O2); the unit now turns them off on that target only. Checked: MD5 test vectors on a Win32 build at -O2.

- **Fix the fpHTTP server refusing connections made right after Active := True** (2026-11-06 – mobius1qwe)
  fcl-web opens the port inside the server thread, which looked at Active only
  every 50 ms, so a client connecting at once was refused (immediately on
  loopback, where the fpHTTP client does not repeat the SYN). Active := True now
  returns once the port listens: the first accept round runs with a 1 ms idle
  timeout and its idle call, or the first connection, confirms it. A port that
  cannot be opened raises from Active := True and leaves the server stopped,
  where before it stayed marked active with nothing listening.

- **Fix the native JSON and BSON units not compiling on Delphi XE2** (2026-11-06 – mobius1qwe)
  UTF8Char does not exist before Delphi XE3; both compilers know the same byte
  character as AnsiChar, which is what the parser reads from a StringRAL.

- **Fix the 2.0 packages after the native JSON and BSON: TLS, the Synopse server and the fpHTTP client compile again, and FPC on Linux finds RALJson** (2026-11-06 – mobius1qwe)
  RALTLS loads libssl and libcrypto through RALDynLibs, since RALExternalsLibraries is gone.
  The Synopse server sees RALExceptions off Windows too. The fpHTTP client's
  closed-connection exception keeps a plain message, as it descends from EHTTPClient.
  Unit names in uses and the RALJson unit header match the file case, which FPC on Linux
  needs to find them. PascalRAL lists RALBSON, RALDynLibs, RALErrorCodes and RALExceptions,
  and RALStorageBSONPackage no longer links kxBSON.

- **Fix FPC on Linux not finding RALMIMETypes when a program reached it through RALClient, RALDBConnection or the wizard projects** (2026-11-05 – mobius1qwe)

- **Fix RS/ES JWT tokens and the OpenSSL cipher failing on FPC for Linux, where libcrypto was never loaded** (2026-11-05 – mobius1qwe)

- **Fix FPC servers running up to 15 times slower when the FPC heap unmapped and mapped memory again on every request** (2026-11-04 – mobius1qwe)
  FPC 3.2 keeps only 4 emptied OS chunks per thread, and a request empties more size classes than that, so a server thread per connection paid an mmap and munmap of up to 256 KB per class on each request; one more byte in a header could cross the line. TRALServer now raises the RTL's MaxKeptOSChunks to RALHeapKeptChunks (16) when it becomes active. Other memory managers (cmem, mORMot2's fpcx64mm) are not touched.

- **Fix the fpHTTP client on Windows waiting all of ConnectTimeout when a connection is refused** (2026-11-03 – mobius1qwe)

- **fix: Correção de defeitos achados no preparo de lançamento da versão 1.2** (2026-10-27 – mobius1qwe)

- **Fix SHA-1 raising a range error when built with range checks on** (2026-10-27 – mobius1qwe)

- **Fix TBufDataset reading 1969 as 2069, ParseJSON failing on FPC and the Indy client ignoring Accept** (2026-10-25 – mobius1qwe)
  The FPC dialect of the XML storage writes the year in four digits, the FPC JSON
  backend links jsonparser, and the Indy client sends the request's Accept instead
  of its own default.

- **fix: Correções de erros detectados em testes** (2026-10-25 – mobius1qwe)

- **Fix: Correção de compatibilidade com Linux** (2026-10-24 – mobius1qwe)

- **fix: Atualização de ícones do pacote: SOAP e memtables fix: correção de instalação no Delphi** (2026-10-15 – mobius1qwe)

- **fix: Correção de AV no RAD do Delphi** (2026-10-13 – mobius1qwe)

- **Fix the Lazarus runtime package unit, which did not list RALConcurrency** (2026-10-10 – mobius1qwe)

- **Fix the Lazarus runtime package build: RALConcurrency included PascalRAL.inc without its relative path** (2026-10-10 – mobius1qwe)

- **fix: Correções de adição de cookie fix: JAR nos clientes fix: Compilação no Delphi seattle** (2026-10-08 – mobius1qwe)

- **fix: Erro de adição de cookie fix: Erro de JAR nos clientes fix: Erro de compilação Delphi seattle** (2026-10-08 – mobius1qwe)

- **fix: arquivo faltante do RALConcurrency.pas** (2026-10-06 – mobius1qwe)

- **fix: Renomeio de plugin TRALSelfSigned para o padrão TRALSelfSignedPlugin** (2026-10-06 – mobius1qwe)

- **fix: Ajuste de ícones para Lazarus** (2026-10-06 – mobius1qwe)

- **Fix the Fields Editor's fields of a FireDAC memtable not matching a native load** (2026-10-04 – tempraturbo)
  The memtables make their design-time fields from getsqlfields, and the
  client reduced the server's type to the RAL one - DATE, TIME and TIMESTAMP
  to ftDateTime, NUMERIC to ftFMTBcd - which is what a RAL storage brings. A
  FireDAC memtable of a FireDAC server loads FireDAC's native stream instead,
  with the server's own types: a NUMERIC carried as ftBCD stopped the load
  (type mismatch, expecting FMTBcd, actual BCD), and a DATE read through its
  TDateTimeField raised EConvertError ('0.0' is not a valid timestamp).
  getsqlfields tells which driver's clients the server answers natively
  (nativedriver: its own driver, when it can export natively), and a memtable
  of that driver builds its defs from the server's type, size and precision.
  An older client ignores the key and an older server leaves it out, so the
  client builds what it always built; the storage path does not change. The
  Zeos memtable follows the same rule for a Zeos server built with stream
  export. A persistent field made before this keeps its old type and has to
  be made again.

- **Fix posting a record with a BLOB column through a memtable on Delphi** (2026-10-04 – tempraturbo)
  The memtables build the UPDATE of a record by asking each field whether
  Value <> OldValue. That is a Variant comparison, and on Delphi a blob's
  Value is a byte array, which the comparison refuses: EVariantTypeCastError
  before the statement was built, so no record with a BLOB column could be
  saved through the FireDAC or the Zeos memtable. FieldChanged compares the
  bytes. FPC hands a blob over as a string and never had the problem.

- **Fix the fpHTTP client losing the type marker of a typed answer** (2026-10-04 – tempraturbo)
  fphttpclient splits its header list at the colon alone, so a value read
  by name keeps the blank after it, and the Content-Type of an answer that
  carries one typed value (application/x-ral-datetime) no longer matched
  its marker: the date read as zero. The engine trims the values it reads by
  name, and TRALParam.MediaType ignores the blanks around the type, which RFC
  9110 allows before the ';' and around a field value, whatever engine or
  peer sent them.
  Found end to end over HTTP by the orchestrator's audit suite.

- **Fix FPC readers cutting two escaped characters in a row in any JSON** (2026-10-04 – tempraturbo)
  FPC 3.2.2's jsonscanner decodes a pair of \u escapes into a String[4]: two
  ideographs are six bytes of UTF-8 and came out as four, and so did an
  accented letter next to one. RAL writes every character past ASCII that
  way, and so does Delphi's JSON, so a column of Chinese text reached every
  FPC reader as garbage - the JSON storages, the schemas of getsqlfields,
  the claims of a JWT. TRALJSON.ParseJSON decodes the escapes into UTF-8
  before fpjson sees the text, a surrogate pair into its one character; what
  a string cannot hold raw - a control character, the quote, the backslash -
  goes through escaped. The stream overload reads the whole stream from its
  start, as the Delphi backend does.
  Found by the typed field cases of the orchestrator's audit suite.

- **Fix DBWare params binding a time as a date and time, and a memo as ANSI** (2026-10-04 – tempraturbo)
  sftDateTime alone cannot tell a date from a time, and the server bound
  every date and time param as both: a time reached a SQLite TIME column as
  '1899-12-30 hh:nn:ss.zzz', which no driver reads back, and the column came
  back null. The size each param travels with, which every reader of before
  ignores for a date, says which one it is (RALDateTimeKind: 1 a date, 2 a
  time, 0 both), and the server builds the param with it.
  AsMemo made every memo param ftMemo, which is ANSI on Delphi: an ideograph
  was bound as '?', stored that way by an ExecSQL and never found by the
  WHERE of an ApplyUpdates, which under upWhereAll compares every column and
  then updated no row, without a word. The param keeps the ftWideMemo the
  reader gives it. Portuguese accents fit CP1252, which is how this stayed
  hidden.
  Found end to end over HTTP by the orchestrator's audit suite, against
  SQLite through FireDAC.

- **Fix memos travelling as the bytes of their field, in an encoding nobody wrote down** (2026-10-04 – tempraturbo)
  TBlobField.SaveToStream gives ANSI for a Delphi ftMemo, UTF-8 for an FPC
  one and UTF-16 for an ftWideMemo on both, and the storages wrote those
  bytes as they came while the readers loaded them into the field they
  built, an ftWideMemo. In BIN only a wide memo survived, so the text of an
  sqldb server or of a Delphi ftMemo arrived as garbage; the JSON writer
  escaped UTF-16 bytes as if they were UTF-8 text; the CSV wrote them in
  base64 and its reader took the base64 for the text.
  A memo is text now. In BIN it is the UTF-16LE of AsWideString, in the
  layout a stream had, so a reader of before still reads the wide memos it
  always read, and every other one as well; in JSON a string, which is how
  the readers always took it; in CSV the text quoted whole, line breaks
  included, as RFC 4180 allows and the reader already followed. The CSV and
  RAW JSON readers, which guess the types, build ftWideString and ftWideMemo
  for text as the others do: an ftString is ANSI on Delphi and lost what
  CP_ACP has no place for.
  Found by the typed field cases of the orchestrator's audit suite.

- **Fix the JSON storages turning nulls into values and big decimals into integers** (2026-10-04 – tempraturbo)
  The DBWare JSON wrote a null field as its type's empty value - 0, an empty
  text, false, 30/12/1899 - so every null came back as a value: the reader
  always skipped a JSON null, and nothing ever wrote one. It writes null
  now, as the RAW JSON did.
  The RAW reader, which has no schema, took a number's type from the double
  it parsed: past 2^53 every double is whole, so a decimal of twenty digits
  was taken for an integer and the first record raised reading it. The text
  of the number decides now.
  Both found by the exact decimal cases of the orchestrator's audit suite.

- **Fix gzip, zlib and deflate sending an empty body as no bytes under their label** (2026-10-04 – tempraturbo)
  TRALCompressZLib.InitCompress returned without writing when the input was
  empty, so an empty answer - an empty file the WebModule serves, a route
  answering an empty stream - went out as nothing under Content-Encoding:
  gzip. Zero bytes are no stream of any of the three, and a strict decoder
  refuses them: Node's zlib answers "unexpected end of file" to each.
  An empty body goes through the compressor like any other now and comes
  out as the stream of nothing - 20, 8 and 2 bytes, the same on both
  compilers - as zstd and brotli always did. Decompress still takes an
  empty body as an empty one, so either side of the change reads the other:
  checked on Delphi and FPC, each reading the other's output and an older
  RAL's, and against Node's decoders.
  Found over HTTP with the same empty file as the brotli hang.

- **Fix the fpHTTP client writing requests into connections the server had closed** (2026-10-04 – tempraturbo)
  fphttpclient 3.2 looks for "Connection: close" only in its own request,
  so a socket the server announced it was closing - fcl-web, this engine's
  own server, closes after every answer and says so - was kept and written
  into, and so was one the server closed while it sat idle: a restart, an
  idle timeout. The read then failed, and a POST is not sent again after a
  failed read, so with 8 threads against an fpHTTP server 72 POSTs in 480
  failed, and the first POST after a server restart failed on every server
  engine.
  The engine lets the socket go after an answer that closes the connection
  (Connection: close, or HTTP/1.0 without keep-alive, RFC 9112 9.3), and
  before reusing a kept socket asks whether it is readable, without
  waiting: an idle HTTP connection has nothing to read, so a readable one
  was closed. The socket handlers the engine already supplies record the
  handle for it - the probe the mORMot2 engine makes with
  SockReceivePending(0).
  Found by the orchestrator's pool suite once its memtables opened in
  parallel again.

- **Fix 404 answers to a verb a route does not take: they are 405 with Allow** (2026-10-04 – tempraturbo)
  TRALRoutes.CanAnswerRoute only finds a route that takes the method -
  several routes may share a path with a verb each since c9050cd - so a
  verb outside AllowedMethods fell through to 404, and the 405 of
  ProcessCommands, Allow and all, was reached by the WebModule's files
  alone. When no route answers, the server asks TRALRoutes.AllowedMethodsOf
  of its own routes and of each module's: a path some route has is 405,
  with what all of its routes take in Allow (RALAllowedMethodsText, which
  GetAllowMethods uses too); only a path no route has is 404. OPTIONS
  keeps the 404 it always got from a route that does not take it. The
  route lookup itself is unchanged: the second pass runs on the way to a
  404 only.

- **Fix HTTP dates, base64, JWT checks, HEAD answers and other defects** (2026-10-04 – tempraturbo)
  - HTTP dates: RALTryHTTPDate reads the IMF date, RFC 850's and asctime's,
  and the forms cookies carry (RFC 6265 5.1.1); HTTPDateTimeToDateTime raises
  EConvertError only for text that holds no date. A cookie's Expires comes
  back in local time, as it is written - it was off by the time zone.
  - Base64 decoding takes input without '=', skips blanks and line breaks, and
  raises EConvertError on any other character, on data after the '=' and on a
  lone character at the end, where it decoded to garbage. A Basic header that
  does not decode is a 401, and so is a JWT that does not parse (a 500 on FPC).
  - JWT signatures are checked over the header and payload exactly as they
  arrived, with the algorithm the header names: a token from another library
  validates. On FPC a claim holding an object or an array is kept as its JSON
  text instead of raising.
  - Request.URL is scheme://host/path, and the CGI engines fill Host and the
  scheme.
  - Asking an engine without IPv6 for it no longer stops the running server.
  - JSON storage escapes field names and writes a character outside the BMP as
  its surrogate pair; CSV quotes a header name holding the separator, a quote
  or a line break.
  - RALInvariantFormat is a variable filled once: typed doubles and currencies
  went out through a TFormatSettings with two fields set.
  - TRALClient tells threads apart by a token of its own, not by the system's
  thread id, which the next thread inherits along with a dead thread's Request.
  - HEAD: Indy sends the GET's Content-Length, and fpHTTP and MsQuic no longer
  send the body.
  - Content-Disposition names the file of an inline answer; a quote or a
  backslash in the name is left out.
  - fpHTTP before FPC 3.3 says Connection: close, since it closes every
  connection.
  - ConnectionID puts the peer's port above the handle on Indy, fpHTTP, Sagui
  and MsQuic, where a hundred connections in a row counted as one; fpHTTP and
  Sagui fill ClientInfo.Port.
  - The WebModule's settings and the CORS header text are published as
  immutable versions (TRALSnapshots), read with no lock while a change
  replaces them.
  - mORMot2 smAsync: the request options and Accept-Encoding are reset for
  every request, and Connection: close ends the connection on Windows
  (SO_UPDATE_ACCEPT_CONTEXT on sockets AcceptEx took). Marked MORMOT2, to go
  when mORMot2 does both.
  - OkHttp closes and forgets a cached client no call used for 10 minutes.
  - Range-check sweep: empty texts in the BIN and JSON storages, the SQL cache
  and the translations; zlib, zstd and brotli work through a fixed 64 KB
  buffer; hashing in pieces kept the first piece; the multipart decoder no
  longer loops over a short stream, frees a part left open, and takes no part
  from a body without a boundary; the AES cipher no longer allocates a log
  list it never wrote.

- **Fix gzip answers to clients that never asked on mORMot2, and DBWare ApplyUpdates of several rows** (2026-10-04 – tempraturbo)
  mORMot2's THttpRequestContext.Reset clears every field of a request but
  AcceptEncoding, and THttpAsyncServer applies hsoHeadersUnfiltered only to the
  first request of a connection object. A request without Accept-Encoding
  inherited the previous one's - on a kept-alive connection in both socket
  modes, and on a recycled connection object in smAsync - and got a gzip answer
  it never asked for. The field is emptied once read.
  TRALBinaryWriter.ReadStream with a size of 0 called CopyFrom with a count of
  0, which copies the whole rest of the source. In a DBWare ApplyUpdates of
  several rows, the first statement with no result stream took the answers of
  the others, and the client raised "Binary stream announces more bytes than it
  holds" after the server had applied every row. A reused SQL cache is emptied
  before it is read, so a shorter answer no longer keeps the tail of a longer one.

- **Fix error answers, cookies, missing compressors and object properties that took the caller's pointer** (2026-10-03 – tempraturbo)
  - An exception outside ProcessCommands - a body that does not decode, a
  response that does not encode - answers 500: Indy sent its own "200 OK"
  page, fpHTTP the response as it stood, mORMot2 on FPC nothing at all; Sagui
  and MsQuic follow the same rule.
  - A JWT with an empty SignSecretKey answers 500 with emJWTNoSecretKey instead
  of "Key must be provided.", and ProcessCommands lets an authenticator's own
  5xx through instead of turning it into 403.
  - Cookies: Indy, UniGUI and fpHTTP send the lines of the shared builder
  whole, each on its own Set-Cookie, and both CGI engines send cookies at
  all; a malformed Expires is ignored (RFC 6265 5.2.1).
  - A compressor whose unit is not linked no longer empties the body:
  EncodeBody sends it as it is, DecodeBody leaves it alone, and
  Content-Encoding only names a coding this build can produce.
  - ResponseText and RequestText are the body as text: reading them ran
  multipart, gzip and AES and rewrote ContentType, and on the client wiped
  the cipher key. mORMot2 reads the wire body through GetResponseEncText.
  - One query parser: SetQuery uses AppendParamsText, and fpHTTP, mORMot2 and
  MsQuic stopped parsing again after it - mORMot2 and MsQuic ran the path
  through the query parser, so /a=b became a param. mORMot2 and MsQuic read
  the cookies from the Cookie header by kind, so ?cookie=... no longer sets
  them.
  - Owned object properties copy what they are given (RALAssignOwned): the six
  option objects of TRALServer, Routes of a module, CriptoOptions of
  TRALClient and TRALParams,
  the params of a route, License of the Swagger module, Payload of the JWT
  client, Authorization and ClientInfo of a request, Params of the three
  memtables and SSLOptions of Indy and fpHTTP. They took the pointer: the
  object the constructor made leaked, and the class freed one its caller
  could free too. A copied route keeps its handlers, TRALSSL can be
  assigned, and an IPConfig with no server keeps IPv6Enabled.
  - Smaller: SetBody clears the body only; a quoted multipart boundary is
  unquoted, and a preamble or epilogue no longer writes through a nil part;
  CORS AllowHeaders := empty no longer repeats the defaults; AppendParamsUri
  takes whole segments; Params.AsString has no trailing separator;
  ParseJSON(TStream) reads the stream from its start; the Digest client
  frees the body it encoded.

- **Fix daylight-saving conversions, persistent memtable fields and builds with range checks** (2026-10-03 – tempraturbo)
  Local time and UTC used the offset in force when the call ran on FPC and
  Delphi XE, an hour off across a daylight-saving change, and Delphi XE2 on
  raised on the hour the clocks skip, so an opensql over a record holding one
  answered 500. On Windows the rules of the date's own year are used now, and
  both compilers settle the skipped and the repeated hour alike, as java.time
  and Python do. This is behind JWT exp, iat and nbf, ISO 8601 dates in JSON
  and the cookie Expires of every engine.
  The FireDAC memtable freed every field on a native load, the persistent ones
  of the Fields Editor too, which belong to the form. Only the fields it made
  for itself go now.
  Sources compiled with range and overflow checks failed in four places:
  RALStream took x[0] of an empty array, so every empty POST on Indy raised and
  Indy answered its own 200 page; the SHA-2 units turned overflow checks on for
  the rest of the unit; FPC refused the SHA-512 constants under -Cr; and the
  fpHTTP server put Windows' SOMAXCONN in a Word. TRALStringStream.WriteStream
  also copies straight across instead of through an array.
  CookieLife is documented in minutes, as every engine uses it.

- **Fix sqldb commits, the DAO waiting for a main thread and the IPv6 a server reports** (2026-10-03 – tempraturbo)
  sqldb left its statements to the commit ResetSession ran after the answer was
  built, so a commit that failed was swallowed while the client read 200, and
  on PostgreSQL one failed statement made every later one fail. ExecSQL commits
  its own statements now, and a failure rolls back.
  The FireDAC DAO loaded an answer through Synchronize, which under the default
  ebSingleThread waited for a main thread that was not coming: a service, a
  console program, or one blocked in TTask.Wait. It loads on the thread that
  delivers the answer, as TFDQuery.Open itself does.
  The server's own IPv6 (rimIPv6) was the temporary one the system prefers as a
  source, which rotates within a day. The stable one of the same interface and
  prefix is answered now, read from the adapter list on Windows and from
  /proc/net/if_inet6 elsewhere.

- **Fix Basic credentials with a plus sign, IP lists set in a form and smaller engine bugs** (2026-10-03 – tempraturbo)
  Header values were URL-decoded like a query string, so the '+' of a Basic
  base64 became a space on every engine, and so did the one in media types such
  as application/ld+json. Query, field and cookie values still decode.
  BlackIPList and WhiteIPList are lists the component keeps. The getters built
  a list on every read that nobody freed, and a list set at design time never
  reached the server.
  Smaller ones: the Lazarus package lists the units lazbuild was compiling in
  implicitly; the FireDAC DAO uses the console wait cursor on Linux, the only
  one FireDAC ships there; ZStd and Brotli unregister on finalization, and a
  class that leaves only takes its own entries; MsQuic reads the whole
  certificate facility as a certificate failure on Windows; the MIME lookup on
  Apple no longer writes into a list other threads search; GetRequestEncStream
  restores compression and cipher in a finally block.

- **Fix query leaks on a failed open, disconnects under the pool's lock and the memtables' next Open** (2026-10-02 – tempraturbo)
  Drivers:
  - A failed Open left its query behind in all three drivers - an unknown
  param, a value that did not convert or a statement the server refused
  cost one query per request, on a connection the pool keeps alive.
  FireDAC builds its queries in one place, which also takes nil params:
  TestConnection passes nil and OpenCompatible dereferenced it, so
  a pool with ValidateOnAcquire failed its test and reconnected on every
  acquire.
  - FireDAC built another driver link over the last one on every reconnect;
  it is built once per driver.
  - GetNativeConnection and NativeConnection hand the connection out
  connected. With the pool off - the default - nothing had configured it,
  so a route got a connection with no driver or database set.
  Pool:
  - Closing a connection is network I/O - a database that went away makes
  it wait out a TCP timeout - and it ran under the pool's lock, with every
  Acquire and Release of every request queued behind it. Expired and
  broken items are set aside under the lock and closed once it is let go
  (FreeDead).
  Memtables:
  - FLoading (FireDAC, Zeos) and FOpening (sqldb) are lowered when
  OpenRemote raises before the request is made - no Client, an engine not
  registered. The next Open used to open the dataset locally and empty,
  with every Post taken for a load and never sent, or die with "Missing
  (compatible) underlying dataset" on sqldb.
  - The Zeos memtable's native load called LoadFromStream with the class as
  Self: an access violation on every native answer when Zeos publishes it
  (ZMEMTABLE_ENABLE_STREAM_EXPORT_IMPORT).
  CLAUDE.md gains a section on what changed from report 5 of the audits.

- **Fix server start from a form, error page labels and the fpHTTP protocol version** (2026-10-02 – tempraturbo)
  TRALServer:
  - A form saved with Active = True reads it first, since it is the first
  published property, so the engine started before Port, IPConfig and SSL
  were read: a server saved with SSL on listened in plain HTTP, and one
  bound to the loopback listened on every interface. The value is kept
  while loading and applied in Loaded.
  - 415 and 406 labelled the plain error page with the client's coding: a
  client that sent br to a server without brotli got a plain page marked
  br, and its decoder failed instead of showing the 415. The page goes out
  unencoded.
  - A 405 carries Allow, as RFC 9110 requires.
  - JSONBodyToParams parsed the body of any request, a 404 or one with no
  token included, one param per member. It only runs when a route will
  answer.
  - RALVERSION_MINOR said 1 while RALVERSION has said 1.2 since 0644bad, so
  RALVERSION_FULL read 10100.
  Engines:
  - fpHTTP took every request for HTTP/1.0 - ProtocolVersion rhv10 and
  Connection: close on all of them - because fcl-web hands the version
  over without its 'HTTP/'.
  - Indy, fpHTTP and Sagui fill HttpVersion with the scheme, HTTPS over TLS,
  instead of copying the 'HTTP' of the request line.
  - Sagui handed the library a zero or negative PoolCount as it came, while
  the property already read the default.
  - MsQuic stops in this order: listener, dispatch pool, connections and
  registration, then the queue's lock. RegistrationClose waits only for
  the connections and then tears down the registration's workers, so a
  server stopped with requests queued closed those streams on workers
  already gone. A stopping pool refuses work and gives the stream back.
  Smaller:
  - The two TRALParams methods that attach a file returned whatever the
  stack held when given an empty name.
  - RALSameName compares bytes above 127 as they are instead of handing them
  to SameText, which folds 'a'..'z' only on both compilers: the same
  answer, without two UTF-8/UTF-16 conversions per call.

- **Fix the client's failover index, token reset and kept engine, and four engine bugs** (2026-10-02 – tempraturbo)
  TRALClient:
  - The failover index was advanced from the callback wrapper, which cast
  Sender to TRALThreadClient. On the synchronous path Sender is the client
  itself, so two integers were read out of the middle of the component and
  one could land in FIndexUrl; on the threaded path a caller's own callback
  skipped it, and the next request went back to the dead server. Whoever
  ran the request advances it now, before any callback.
  - A 401 cleared the token unconditionally. With one authenticator shared
  by several clients, the 401s of requests already in flight arrive after
  one of them has fetched the next token, and each threw that token away:
  every client in turn went back to /gettoken. ResetToken compares the
  Bearer the request carried with the current token, under the
  authenticator's lock, and only then clears it.
  - On a successful attempt made from inside an except block or an
  Application.OnException handler, OnAfterExecute reported the message of
  the exception that block was handling. ExceptObject is read only when
  the attempt is actually unwinding.
  - Changing EngineType from inside a callback freed the kept engine while
  it was still serving the request, and its holder freed it again. A busy
  kept engine is now let go of and closed by its holder, and an engine
  built under the previous EngineType or pooling rule is closed when given
  back instead of entering the pool. A request issued from a callback on
  the thread that holds the kept engine gets a throwaway one.
  - SetAuthToken returned whatever the stack held for an authenticator class
  it does not handle, read as an error code that could abort the request.
  It returns 0.
  Engines:
  - Indy kept the socket after a transport failure. After a read timeout a
  1.1 connection still counts as kept alive, so the late answer was read
  as the answer to the NEXT request on that engine - one query's dataset
  delivered to another, and every reply after it shifted by one. The
  engine outlives the call since 0ebbb89, and with the pool on by default
  it always does; it disconnects after any transport failure now.
  - okhttp never compressed a request body: it set Params.CompressType,
  which RequestStream overwrites from ContentCompress. It sets
  ContentCompress, as every other engine does.
  - Kwik's connection sharing key carries KeepAliveInterval: only the client
  that opens a connection sets its keep-alive, so a client asking for one
  could land on a connection opened without it and wait out RequestTimeout
  on a dead network. MsQuic keys it the same way.
  - MsQuic on Linux and Android: the certificate status codes were 512 off
  (msquic's CERT_ERROR_BASE is ERROR_BASE + 512), so an expired or
  untrusted certificate came back as rteConnect - resent to the next
  BaseURL, and indistinguishable from a server being down - instead of
  rteCertificate.

- **Fix the build on Android, Linux and FPC** (2026-10-02 – tempraturbo)
  Three breaks that only show when compiling for a platform other than
  Win32/Win64:
  - RALnetHTTPClient: CapConnections, MatchConnectionCap and PoolMatchCap sat
  inside {$IFDEF RALWindows} while their declarations did not, so the
  netHTTP engine - the default client on Android - did not compile for
  Android, Linux or macOS (since 6f8238f).
  - RALExternalsLibraries.LoadProc passed a PAnsiChar to the symbol lookup,
  which Delphi's POSIX RTL declares with PChar, so nothing that loads
  OpenSSL through it compiled there.
  - RALOpenSSL and RALCriptoOpenSSL did not compile on FPC: the OpenSSL entry
  points are parameterless procedural variables, which ObjFPC does not call
  when named without (), and LoadProcs called an abstract inherited. Both
  units set {$MODE DELPHI}, RALOpenSSL with the same lines the 1.3 branch
  carries.

- **Fix a race in the field type name cache of RALDBTypes** (2026-09-30 – tempraturbo)
  RALFieldTypeName filled its cache on first use, without a lock. Two
  threads filling it at once could read an empty name or a string already
  freed, and an empty name comes back from RALNameToFieldType as
  ftUnknown: the server then refuses the parameter with "Field '<name>'
  is of an unknown type". It bites on the first DAO requests of a
  process, which a client may well fire in parallel.
  The two tables are now filled at initialization, before any thread
  exists, and only read after that.

- **fix: Correção de thread do sagui com um parâmetro personalizável fix: Connection Close do fpHttp segurando conexão e causando read stream error** (2026-09-26 – mobius1qwe)

- **Fix: Correções de compatibilidade para XE2 e 10.0 Seattle** (2026-09-25 – mobius1qwe)

- **Fix: Linux installation fix** (2026-09-24 – mobius1qwe)

- **Fix HTTPVersion offering a choice the engine cannot make** (2026-09-21 – tempraturbo)
  It was published on every engine, and two of those cannot answer it at all.
  Indy, fpHTTP and mORMot2 speak HTTP/1.1 and nothing else; MsQuic and Kwik are
  below HTTP, where no version is ever requested and none is reported back.
  IsPropertyRelevant now shows the property only where SupportsHTTP2 is True -
  netHTTP and okhttp - which is the only place the answer can be more than one
  thing.
  The half that was a defect and not merely noise is the value. SetEngineType
  left it alone, so an rhv2 chosen under netHTTP survived the switch to Indy and
  turned EVERY request into emHTTP2Unsupported, from a property the engine no
  longer showed. It is settled on the switch now: rhv11 for an engine that
  speaks HTTP and only 1.1, rhvDefault for one that speaks no HTTP - which is
  what the SupportsHTTPVersion class function tells apart. Only netHTTP reads
  Parent.HTTPVersion at all, so pinning it elsewhere changes nothing on the wire.
  The same mistake was hiding three more properties, and it is worth stating on
  its own: a Supports* answered inside {$IFDEF ANDROID} is answered for the
  wrong machine. The Object Inspector asks those class functions on the IDE's
  platform, Windows, while the project targets Android - so okhttp's four all
  said False there and HTTPVersion, ShareConnection and KeepAliveInterval
  vanished from a client that honours every one of them. Kwik inherited the
  shape from okhttp and the same silence with it. The four live outside the
  IFDEF in both engines now and answer what the ENGINE does; only the code they
  describe stays conditional. Same reasoning that keeps the class registered on
  every platform so the IDE can offer it.
  Compiled for Win32 and Android ARM64, and the Lazarus package on FPC.

- **Fix the Kwik engine against a real Android handset** (2026-09-21 – tempraturbo)
  Two defects that only a device could show, both in the Java bridge.
  agent15 asks the JCA for RSASSA-PSS, the JDK's name for it, while Android
  calls the same thing SHA256withRSA/PSS - so every handshake died with "Missing
  RSASSA-PSS support. Did you set PlatformMapping.usePlatformMapping(
  PlatformMapping.Platform.Android)?". That reads like a warning and is in fact
  the whole instruction: the mapping ships inside agent15 and is opt-in. RalKwik
  switches it on from a static block, which is the once-per-process it wants.
  The second hid behind the first. Kwik's customTrustManager() replaces the trust
  manager and leaves agent15's DefaultHostnameVerifier running beside it; only
  noServerCertificateCheck() turns both off, and the builder exposes no way to
  install a verifier of our own - read off the bytecode of
  QuicClientConnectionImpl. So a certificate the application's judge accepts was
  still refused for naming the wrong host, which is the normal case for a self
  signed certificate reached by IP, and is what src/engine/SSL.md says must not
  happen: with a pin or OnValidateServerCert the host name stops mattering.
  CERT_JUDGE now turns both checks off and judges the chain itself, after the
  handshake and before the first byte of the request - the shape the mORMot2
  engine already uses, for the same reason.
  It surfaces as every request failing the moment ShareConnection goes on,
  because that is when the benchmark sample assigns the event.
  The docs that were waiting for the device go with it: the engine README, the
  CLAUDE.md section carrying both traps and what the platform costs (Android 8 /
  API 26, D8/R8 dexing, LGPL v3), the map entry, and RALQuicFrame in pasdoc.pds.

- **Fix TRALMsQuicServer not compiling for Delphi on Linux** (2026-09-21 – tempraturbo)
  Priority := tpHigher has been in the dispatch worker since the engine was
  written, and Delphi has no TThreadPriority on POSIX - Priority is the nice
  value there. So the unit never built for Delphi/Linux at all, while the engine
  documents Linux as one of its platforms. It hid because the client unit
  compiles on its own and nothing in the test matrix pulls the server unit into a
  Delphi/Linux target. FPC keeps the enum on every platform and is untouched.
  Raising a thread above normal on POSIX also wants a privilege a server process
  usually does not have, so skipping it there is right on its own terms and not
  only a way around the type.

- **Fix the MsQuic library load for POSIX clients, Android included** (2026-09-21 – tempraturbo)
  Two halves, and only the second one has anything to do with Android.
  MsQuicLoad now reports why the library would not load - dlerror on POSIX,
  GetLoadErrorStr on FPC, SysErrorMessage on Windows. Linux answered the same
  mute "could not load" whether the library was absent, was the wrong ELF class
  or had a symbol it could not resolve, and those three want three different
  answers from whoever reads the message. TRALMsQuicServer shares the loader, so
  it says the same.
  The name is where Android differs: the loader asked for libmsquic.so.2, which
  cannot exist there, because the packager only carries lib/<abi>/*.so into the
  APK. MSQUIC_LIBRARY is libmsquic.so under that one IFDEF, and it is the only
  platform specific line of the whole change - RALMsQuicClient itself needed
  nothing, so the engine registers and answers EngineType := 'MsQuic' wherever it
  is compiled. The library goes to library\lib\arm64-v8a\ and DefaultLibPath
  stays empty, since that folder is the application's own and is where dlopen
  resolves a plain name.
  That is the RAL side alone. MsQuic does not claim Android: its build
  documentation does not mention the platform and no release carries a binary for
  it, so the library has to be built with the NDK by whoever wants one.
  Compiled for Android ARM64 and ARM32, Linux64, Win32, Win64 and FPC. Both
  Android targets agree QUIC_SETTINGS is 144 bytes, which is what the loader
  guard checks before it accepts the library, and the POSIX status table is
  errno, which bionic numbers like Linux. Not run on a device.

- **Fix an access violation in TRALFDConnection when it has no owner** (2026-09-20 – tempraturbo)
  SetRALServer read Owner.ComponentState to skip the route at design time, so
  a connection built in code with a nil owner died there. The component's own
  ComponentState carries csDesigning on a form at design time just the same.

- **Hallucination fix** (2026-09-19 – mobius1qwe)

- **Fix error messages that came back empty, on token fetch and on DB responses** (2026-09-18 – tempraturbo)
  A token fetch is a request of its own, and with AutoGetToken it is the first
  one every call makes - so a server that is down, slow, or presenting a
  certificate the pin refuses fails THERE, before anything else. Its response was
  local to SetTokenJWT/SetTokenOAuth1/SetTokenDigest and died with them, while
  the caller raised over AResponse.ResponseText, a response nothing had written:
  the exception reached the application with an empty message, which was all the
  user got to see. The three now write the failure into the caller's response
  through SetTransportError, so text, code and TransportError survive the fetch.
  Those loops also ended on Result > 0, while an engine that cannot number a
  failure reports -1 - OkHttp for everything, every engine for a refused
  certificate - so they spent all four attempts against a server already known to
  be unreachable: four connect timeouts before the application heard about the
  first one. SetTokenDigest always read it as Result <> 0; the other two match it
  now.
  On the database side, the message of a failed request was read in four places,
  three of them dereferencing ParamByName('Exception') with no guard - and
  TRALParams.GetParam answers nil for a name that is not there, which is the
  usual case here, since EncodeBody does not put the name of a lone body param on
  the wire. An access violation inside the error path itself. RALDBResponseError,
  in RALDBTypes.pas, is the single reader now: named param, anonymous body, then
  the status through emDBStatusNoMessage - so a response carrying a status and no
  body at all still says something a caller can match on.
  Compiled against every client engine: Indy, netHTTP, OkHttp and Synopse on
  Delphi, plus pascalral, raldbpackage, raldbsqldblink and raldbzeoslink on
  FPC/Lazarus.

- **Fix the OkHttp engine leaking the response body array on every request** (2026-09-16 – tempraturbo)
  ReadResponse read the body through a TJavaArray<Byte> and never freed it. The
  wrapper owns a JNI global reference and the element copy that
  GetByteArrayElements makes, and only its destructor gives them back - so every
  response leaked one reference and one copy of its body. With a client sending
  a heartbeat every couple of seconds, the leak ended only with the process.
  Found while chasing an unrelated native abort on Android; it is not the cause
  of that one, but it is real and it is ours.

- **Fix the HTTP version every engine reports; unify MaxConnections across servers** (2026-09-15 – tempraturbo)
  ProtocolVersion and Protocol were two fields free to disagree, and one of them
  did: the mORMot2 server hardcoded '1.1' on every request, which stopped being
  true the day it learned to serve HTTP/2. They are now two faces of ONE field -
  the enum stores it, the text is a view over it - so filling either fills both.
  The four servers that already parsed the request line get the typed value for
  free, the HTTP/1.1-only clients answer honestly instead of answering nothing,
  and CGI reports at all for the first time. rhv10 exists for that direction
  only: BeforeSendUrl refuses it as a request, since no engine can ask for 1.0.
  On Windows the netHTTP client was under-reporting h2 as well, because the RTL
  fills Version from the status line and an HTTP/2 response has none. It now asks
  WINHTTP_OPTION_HTTP_PROTOCOL_USED on the request handle, through the same
  private field the certificate fingerprint already comes from.
  Two things that were silently wrong:
  - Mode = smHttpSys outside Windows started a smThreads server instead, because
  the branch that builds it lives inside {$IFDEF MSWINDOWS} and the "else"
  caught it. No error, no HTTP/2, and an application convinced otherwise.
  - Asking for h2 capped the transport at one connection whether or not h2 was
  negotiated, and one connection under HTTP/1.1 queues concurrent requests
  instead of running them. The cap now follows the answer, not the request, and
  puts back the value it found.
  The OkHttp engine keyed its shared client by an empty string, so clients with
  different certificate policies shared one ConnectionPool - and a reused TLS
  connection makes no handshake, so a pin that never ran inherited a verdict
  somebody else gave. Both sharing engines now key by CertPolicyKey, which moved
  up to TRALClientHTTP.
  MaxConnections is the same knob under the same name on Indy, fpHTTP, Sagui and
  mORMot2, and 0 means no ceiling on all four. Sagui called it ConnectionLimit:
  the old name still compiles and an old .dfm still loads, through
  DefineProperties. UniGUI and CGI stay out by nature - one has no listener of
  its own, the other no server at all.
  Properties that say nothing about the current configuration now disappear from
  the Object Inspector, in both IDEs. The component decides, in
  TRALComponent.IsPropertyRelevant, so no engine has to link against the IDE.
  Hiding is comfort and never enforcement: a hidden value is ignored, because it
  may be left over from another configuration, and what raises is an explicit
  choice that cannot work.
  Also restores the UTF-8 BOM on RALClient.pas and RALSynopseServer.pas, and the
  accented characters of one Portuguese message.

- **Fix the data race on an authenticator shared by several clients** (2026-09-12 – tempraturbo)
  TRALClient.Authentication takes a FreeNotification and never ownership, so one
  authenticator is meant to be shared - the FireDAC DAO alone needs one client per
  dataset, and all of them want the same token. The only lock around that token was
  TRALClient.LockSession, which is per client and therefore never serialised
  anything the clients actually share.
  Measured with eight clients on one authenticator: eight /gettoken where one was
  enough, and a hammer on SetToken (8 threads x 30000 real JWTs) raised 239768
  exceptions in 240000 writes - access violations writing to 0x8, EInvalidPointer,
  and the payload's own TStringList read while another thread cleared it. After
  the change: one /gettoken, and no exception at all over the same hammer.
  TRALAuthClient now carries the lock and BeforeSendUrl holds it across the whole
  SetAuthToken. It is reentrant on purpose, since SetTokenJWT reads IsAuthenticated
  and assigns Token on the thread that already holds it - Win32 critical sections
  and FPC's recursive pthread mutex both allow that.
  SetToken also stopped clearing FToken as its first statement: every other thread
  read IsAuthenticated = False during the decode and went for a token of its own,
  so a single expiry became one /gettoken per client even when the refresh was
  succeeding. It now publishes only what parsed. Payload stays published for
  configuration and gained GetClaim, which reads one claim under the lock, because
  the object behind it is replaced on every SetToken.

- **Fix the Sagui server dying under load with the memory manager unlocked** (2026-09-10 – tempraturbo)
  Every worker thread of that engine is started inside libsagui/libmicrohttpd
  and enters Pascal through a cdecl callback, so BeginThread never runs and
  IsMultiThread stays False. That flag is what the memory manager reads to
  decide whether to lock at all: LockAllSmallBlockTypes and LockMediumBlocks in
  getmem.inc both open with "if IsMultiThread then", and so does the assembler
  path of FastGetMem. A hundred foreign threads then allocate and free on
  unlocked free lists, the heap corrupts, and the process vanishes with no
  exception and no dialog - it blows up inside a callback invoked from C.
  One request at a time is always fine and a handful of threads usually is too:
  it takes real concurrency for two threads to land in the allocator together.
  Seen at 100 and at 300 JMeter threads, clean at 1.
  Indy, mORMot2 and fpHTTP were never affected, for the same reason Sagui was:
  they all start their workers through TThread, which turns the flag on for the
  whole process.
  DoRequestCallback also initialises vStrMap to nil. The block that first
  assigns it is skipped whenever ValidateRequest already answered 4xx, so a
  raise before the response headers were built handed FreeAndNil whatever the
  stack happened to hold - the same silent death, by a narrower path.

- **Fix the ~40 ms per-request stall on the Indy and fpHTTP engines** (2026-09-10 – tempraturbo)
  Both engines write a response as two sends and left Nagle on, so the second
  one waited for the peer's delayed acknowledgement: a fixed floor of about
  40 ms on every request, and about 10 requests per second on one connection.
  Measured on the Indy sample over a LAN, one thread, 5000 samples: 10 req/s
  before and 1218 after, with the minimum latency going from 41 ms to 0. At
  full concurrency it is still worth 54%.
  TCP_NODELAY now goes on every socket RAL owns: the Indy server and client
  through UseNagle, the fpHTTP server on the accepted socket and the fpHTTP
  client through its socket handler. mORMot2 was already doing it on its own;
  Sagui, netHTTP, UniGUI and CGI give no access to the socket.

- **Fix the mORMot2 client rejecting every certificate on Windows with OpenSSL** (2026-09-08 – tempraturbo)
  Once OpenSSL is loaded, mORMot uses it instead of SChannel - and on Windows
  OpenSSL has no certificate store of its own, so SetupCtx fell back to
  SSL_CTX_set_default_verify_paths, which finds nothing there. The result was
  that no certificate could be verified at all: an https request to a public CA
  failed with "certificate verify failed", while the same client on SChannel, or
  on POSIX, worked.
  The TLS context now fills CASystemStores with mORMot's own default set
  ([scsCA, scsRoot]) on Windows, which makes SetupCtx load the OS roots - cached,
  once per process - instead of looking for files that are not there.
  Windows only on purpose: on POSIX the default verify paths do find
  /etc/ssl/certs, and changing what works buys nothing. SChannel is untouched
  either way, since it ignores the field and uses the OS store by itself.
  Nothing is loosened: this hands OpenSSL the roots the machine already trusts,
  the same ones SChannel uses. A self-signed certificate is still refused unless
  SSL.Pin or OnValidateServerCert says otherwise.
  Measured on the full matrix - compiler x engine x public CA or self-signed x
  with and without pin: exactly one cell changes, mORMot2/OpenSSL against a
  public CA with no pin, from refused to 200. Delphi Win32 goes 39/40 to 40/40
  and FPC 3.2.2 Win64 29/30 to 30/30, with Indy, netHTTP, fpHTTP and
  mORMot2/SChannel identical.

- **fix: Ajustes de autenticação JWT nos eventos** (2026-09-08 – mobius1qwe)

- **Fix the server DAO owning its per-request queries on a shared component** (2026-09-07 – tempraturbo)
  OnReplyQuery runs on the engine's thread pool, but the one or two TFDQuery it
  builds per request were owned by Self - the single TRALFDConnection sitting on
  the application's datamodule. TComponent does not guard the owner's component
  list, so every concurrent request was mutating the same one at once; both
  queries are released in the finally, so nothing depended on that owner. The
  TFDMemTable in TRALFDQuery.ApplyUpdatesRemote had the same shape on the client
  side, per call and released in its own finally.
  OpenRemoteResponse keeps its owner on purpose: the TFDConnection it builds when
  the query has none is never released explicitly and relies on the query to take
  it down.

- **fix: Correção de carga de MIMETypes no Linux** (2026-09-06 – mobius1qwe)

- **fix: Correção de compatibilidade com FPC 3.3.1** (2026-09-06 – mobius1qwe)

- **Fix idle fpHTTP spinning a core, GetBody past the end, GetRoute garbage, empty memtable OnError and raw form encoding** (2026-09-06 – tempraturbo)
  TRALfpHttpServerThread.Execute had nothing in the else of "if
  FParent.Active then FHttp.Active := True", so the thread spun a full
  core whenever the server was alive and inactive. It sleeps 50 ms per
  turn on that path; the activation itself blocks until deactivation.
  GetBody iterated 0..Count and read one param past the list. GetRoute
  (behind Routes.Find[]) left Result uninitialised when nothing matched.
  The three memtables fired OnError with an empty string on every status
  that was not 200 or 500 (401, 404, 429...). The message now starts
  with "HTTP <status>" and carries the body when there is one.
  TRALDBSQLCache.SetStorage called Clone on nil; Storage := nil is legal.
  EncodeBody wrote form fields as name=value escaping only "&": "=",
  "%", "+", spaces and every byte above 127 reached the wire raw and a
  third-party server split the fields wrong. Name and value go through
  EncodeURL now. DecodeURL had to change with it: on Delphi it appended
  CharRAL(byte) to a UTF8String, which converts the byte from the ANSI
  codepage first, so %C3%A7 came back as "Ã§"; it decodes into bytes and
  copies them whole.

- **Fix handler exceptions answering 200, uploads escaping their folder, and gzip shortening its input on FPC** (2026-09-06 – tempraturbo)
  ProcessCommands caught a handler exception and, with neither
  OnServerError nor RaiseError set (the defaults), left the response as
  it started: 200 with an empty body. The Answer(500) sat after the raise
  and never ran. The 500 with the message is set first now; the event
  and RaiseError keep their meaning.
  TRALParam.SaveToFile(folder, name) concatenated the name as it came,
  and it comes from the wire when it is the multipart filename: "..\x"
  and "C:\x" wrote outside the folder. Only the last path component is
  kept, on either separator.
  On FPC, InitDeCompress cut the 8-byte gzip trailer off the caller's
  stream so TDecompressionStream would accept it, and never put it back,
  so a second Decompress of the same stream failed. The trailer is
  restored in a finally.

- **fix: Correções de compatibilidade com XE2** (2026-09-06 – mobius1qwe)

- **Fix wide DAO params, Indy error bodies on FPC, the CSV BOM and leaks on failed transforms** (2026-09-05 – tempraturbo)
  RALDBFiredacDAO stripped the terminator only for varString and sent wide
  params with their length in bytes, so ftWideString reached the database
  as garbage. RALIndyClient enabled hoWantProtocolErrorContent only under
  DELPHI10_1UP, leaving every 4xx/5xx body empty on Lazarus. RALStorageCSV
  passed BytesOf() to an untyped const, writing three bytes of a pointer
  instead of the UTF-8 BOM, which is why the CSV round trip failed only
  sometimes. EncodeBody/DecodeBody and TRALCompress leaked the input or
  output stream when a transform raised. RALDBBase never called
  DoneEngineDefs, and the TStream overloads of the storage props were empty.

- **fix: Correção de nomenclatura de funções em português fix: ExpandFileName já faz a tratativa de LibLocation, revertida alteração fix: Correção de mensagem de erro não informando o storage faltante** (2026-09-04 – mobius1qwe)

- **Fix multipart fields going out as uploads and a plain body mistaken for multipart** (2026-09-04 – tempraturbo)
  Every multipart part had been given a filename, because libmicrohttpd under
  the Sagui engine materialises only the parts that name a file. That was more
  than needed, and it had a cost outside RAL: a server that is not RAL files a
  named part under uploads instead of fields - PHP's $_FILES, Spring's
  MultipartFile, Go's MultipartForm.File - so a RAL client posting an ordinary
  form or a login to such a server had its fields land in the wrong place.
  The decision moves out of the encoder, which no longer invents filenames, and
  into EncodeBody, which knows what each part is: a BODY part with no real
  filename is named after itself (RAL's own envelope - typed params, SQL,
  ParamCount), a FIELD part goes out as a plain form field. Measured rather than
  assumed: a field mixed with a named body part still reaches a Sagui server,
  handed over as a field once the library is processing the multipart; a field
  on its own travels urlencoded. And a browser-style multipart from curl - two
  fields and a file - is echoed whole by a Sagui server.
  ContentTypeDoCorpo, which rebuilds the multipart header from an encrypted
  body's first line, accepted anything that opened with two dashes. An
  encrypted plain text starting with "--", a comment or a command line, would
  have been torn apart as multipart and lost. It now requires the first line to
  be made of RFC 2046 boundary characters and the closing delimiter to be
  present at the tail of the body, which every real multipart carries.
  Both matrices gained a case for each: field and body in one request, and an
  encrypted text beginning with two dashes. Delphi at 1059/1059 on Sagui x Indy
  and Indy x Indy; FPC with no data failure.

- **Fix the Sagui engine reading the crypto key from the wrong place** (2026-09-04 – tempraturbo)
  It took Params.CriptoOptions.Key from CriptoKey, the request's own, which is
  still empty while the request is being built. Indy, fpHTTP and Synopse all take
  it from the server's CriptoOptions, and DecodeBody only decrypts when it has
  both a cipher and a key - so the params ended up naming aes256cbc_pkcs7 with no
  key, and every encrypted request reached the handler still as ciphertext: no
  params, no body, no cookies, on a server answering 200.
  Found by tracing what the engine saw: enc=[aes256cbc_pkcs7] cripto=3 chave=0.
  This is not the whole AES story on that engine - libmicrohttpd still hands the
  ciphertext to its multipart machinery, because the body is announced as
  multipart, and that part is open. It is the half that had to be right either
  way: without the key, nothing downstream could have worked.

- **Fix LibLocation mangling absolute paths; ship the Zeos memtable in the Lazarus package** (2026-09-04 – tempraturbo)
  TRALDBModule.SetLibLocation prefixed the executable folder onto every value,
  so an absolute path became "C:\app\C:\lib\sqlite3.dll" - not a path at all.
  The library then failed to load with the very message it gives when the file
  is missing, which sends the search to the wrong place entirely. Absolute paths
  are now kept as given; relative ones still resolve against the executable,
  which is what the property is for.
  raldbzeoslink also lists RALDBZeosMemTable now. The Delphi package always
  had it and the sibling sqldb package ships RALDBBufDataset the same way, so
  installing the Zeos link package in Lazarus gave you the server driver and no
  client memtable.

- **Fix the Zeos memtable losing rows on load and its native export check** (2026-09-03 – tempraturbo)
  Reading a query through TRALDBZMemTable came back with one record or none,
  and reopening the same query came back empty: the storage load raised
  "Field 'X' cannot be modified" between the Append and the Post of the first
  row, and everything after it was lost.
  - InternalInitFieldDefs no longer copies faReadonly to the client field defs.
  The server sets that flag for every column with no base column - a CAST, a
  SUM, any expression. It describes the SOURCE column, while on a memtable it
  lands on the local buffer this unit has to fill with the answer, and
  TZMemTable enforces read-only on every write. Required is still copied:
  that one is about the data, not about who may write it.
  - CanExportNative had an empty ELSE branch on Delphi with stock ZeosLib,
  where ZMEMTABLE_ENABLE_STREAM_EXPORT_IMPORT is commented out, so it
  returned whatever was left in the result register. A non-zero leftover made
  the server export a native stream the client has no import for.
  - Notification cleared FConnection, inherited from TZAbstractRODataset,
  instead of FRALConnection: freeing the RAL connection left FRALConnection
  dangling and nilled the dataset's own connection.
  - OnQueryResponse calls First only when the load actually opened the dataset.
  It runs inside the thread that dispatches the response, where an exception
  does not reach whoever called Open - it terminates the process.

- **Fix the netHTTP client returning every body still compressed** (2026-09-02 – tempraturbo)
  SendUrl assigned Params.CompressType and the crypto options before appending
  the response headers, so ContentCompress and ContentEncription were still
  empty and both resolved to none. Assigning ResponseStream right afterwards ran
  DecodeBody with that, and the caller got the body exactly as it came off the
  wire - gzipped, and still encrypted when AES was on. The ordering now matches
  the Indy client.
  The status code was always right, which is why it stayed hidden: any check on
  StatusCode alone passes. JWT is what exposed it. SetTokenJWT asks /gettoken,
  gets HTTP 200 with a gzipped token payload, cannot parse it and leaves the
  token empty, so every request afterwards answered 401 with no error reported
  anywhere.
  The test matrix now exercises netHTTP as a third client alongside Indy and
  mORMot2: 5018 cases green over real HTTP against Firebird 5, covering routes,
  DBWare, the FireDAC DAO, cookies, content negotiation and Basic/JWT, with and
  without gzip and AES256.

- **Fix the client resending a timed-out request three times** (2026-09-02 – tempraturbo)
  BeforeSendUrl kept a floor of three attempts even with a single BaseURL, and
  decided whether to try again from StatusCode, which carries nothing useful when
  no HTTP response happened - Indy left -1 there, mORMot2 10061, fpHTTP 0. A 3 s
  timeout therefore took 9 s, and one timed-out POST reached the server three
  times.
  The decision now comes from TRALResponse.TransportError, which every engine
  fills through TRALClientHTTP.SetTransportError: a failure that never reached a
  server may go to the next BaseURL with any method, a failure after the request
  went out only with an idempotent one, and nothing is ever resent to the same
  URL. The budget is BaseURL.Count.
  Along the way:
  - mORMot2 was resending on its own. THttpClientSocket.Request took AsRetry
  False, which lets it reconnect and replay once. It also returns 666 instead
  of raising, so the outcome was never inspected.
  - fpHTTP reports a read timeout and a kept-alive socket the peer had closed
  through the same exception, and only one of the two may be resent. The
  reconnect moved into SendUrl, where the token routines reach it too, and
  tells them apart by elapsed time.
  - FIndexUrl was written back after BeforeSendUrl, which raises on failure, so
  the failover index never survived the call that needed it.
  - A 401 with AutoGetToken discarded the token and gave up; it now retries once
  with a fresh one.
  - ConnectTimeout and RequestTimeout had their published default directives
  swapped against the constructor, so setting 5000 in the Object Inspector
  yielded 30000 at run time.
  - MaxRedirects is published, since the engines each hardcoded a different
  limit.
  Checked against Indy, mORMot2, netHTTP and fpHTTP.

- **fix: ajuste de keepalive pra mORMot2 para versões acima do commit 2.4.15007** (2026-09-02 – mobius1qwe)

- **Rewind the stream inside Compress and Decompress** (2026-09-02 – tempraturbo)
  Callers never rewound. DecodeBody fills its buffer with
  Result.CopyFrom(ASource, ASource.Size), which leaves the position at the end,
  and decompresses from there.
  Only gzip under FPC survived it, and by accident: that branch repositions the
  stream on its own while reading the gzip header and the CRC32 trailer.
  ctDeflate and ctZLib have no header to read, so they started at the end of the
  stream, saw zero bytes and raised Edecompressionerror: buffer error. The fpHTTP
  server swallows the exception, so a compressed request arrived as an HTTP 200
  with no params at all instead of failing loudly.
  Compress and Decompress now normalise the position themselves, which fixes
  every format on both compilers in one place.

- **Fix response compression precedence and Accept-Encoding advertising** (2026-09-02 – tempraturbo)
  The server used to let the client win and kept its own CompressType as a mere
  fallback. It is the other way around: a CompressType set on the server is a
  deployment decision that a client cannot opt out of, and only a server left at
  ctNone follows the client's Accept-Encoding. Since ProcessCommands is the single
  place a response compression is chosen, this covers plain routes, TRALDBModule
  and the FireDAC DAO alike.
  GetAcceptCompress built the encoding list and never assigned its Result, so
  every client advertised an empty Accept-Encoding. No server could honour a
  client preference, and the 415 replies that report the supported set went out
  empty as well.
  Accept-Encoding was also sent only when the client had a CompressType of its
  own. It states what the client is able to read, not what it sends, so it now
  goes out unconditionally in all four engines; Content-Encoding stays behind the
  guard because that one does describe the request body.
  TRALDBModule.AnswerException had its two branches swapped: a plain exception
  answered 429 and a pool timeout answered 408. Back to pool -> 429 and anything
  else -> 500, which is what the client side expects when it reads an error body.
  TRALDBSQLDB enabled the library loader with an empty LibraryName whenever
  LibLocation was unset - the default for every existing user - so sqldb tried to
  load "" and no connection could be opened.

- **Make gzip and AES work on the fpHTTP engine** (2026-09-01 – tempraturbo)
  Three defects, all from reading FPC's TRequest/TResponse.CustomHeaders as a
  list of header lines when it is a name=value list.
  Request side: the server read ContentEncoding and AcceptEncoding from
  ARequest and then overwrote both with Params.Get['Content-Encoding']. FPC
  parses the standard headers into TRequest's own properties and leaves only
  the unknown ones in CustomHeaders, so those lookups found nothing and
  blanked the values just read - ContentCompress stayed ctNone and a gzipped
  body reached the decoder still compressed. The params now only override
  when they actually carry the header.
  Response side: headers went out through
  AssignParams(AResponse.CustomHeaders, rpkHEADER, ': '). TResponse.CustomHeaders
  is a name=value list and FPC emits each entry as Names[i] + ': ' + Values[i],
  so a ready-made 'Name: Value' line left nothing to split on: the whole line
  became the value and every custom header shipped with a stray ': ' prefix
  (': Content-Encription: aes256cbc_pkcs7'). The client never found
  Content-Encription, never decrypted, and handed the encrypted body to the
  multipart decoder. Written with '=' now.
  Error handler: tratarExcecao cleared compression and crypto but not the
  content type, and ResponseText runs the message through DecodeBody - so a
  plain error string was parsed as multipart and died with an access
  violation inside the handler itself, burying the original error under one
  raised by the code meant to report it. It now resets the content type to
  text/plain.
  Verified on Lazarus/FPC 3.2.2 against Firebird 5 over real HTTP: 230 checks
  across the four transport combinations, including the sqldb CRUD path and
  the error path. Delphi re-checked at 1282.

- **fix ebSingleThread being ignored by TRALClient.ExecuteThread** (2026-08-31 – tempraturbo)
  ExecuteThread accepted AExecBehavior but never inspected it: every call
  started a TRALThreadClient and returned at once, so ebSingleThread behaved
  exactly like ebMultiThread. Callers that rely on the response being ready
  when the method returns - TRALDBConnection.ApplyUpdatesRemote and
  ExecSQLRemote, and TRALFDQuery with QueryBehavior = ebSingleThread - read
  their results before the worker thread had answered.
  TRALDBFDMemTable.ExecSQL is the visible case: FRowsAffected and FLastId were
  still stale when ExecSQL returned.
  ebSingleThread now runs the same sequence as TRALThreadClient on the calling
  thread and invokes the callback before returning. The response object handed
  to the callback is always a valid instance, matching the threaded path,
  because handlers such as TRALDBFDMemTable.OnApplyUpdates dereference it
  without a nil check. ebMultiThread is untouched.
  RALDBFiredacDAO also kept vException, a field, across calls: it was only
  cleared in the constructor, so with ebSingleThread a failed request would
  surface its exception on the following call, and the call after that would
  raise an object the RTL had already released. The field is now cleared when
  each remote call starts and detached from the field before the raise.

- **fix outdated unit list in pasdoc.pds** (2026-08-31 – tempraturbo)
  Six units changed folder and pasdoc.pds still pointed at the old paths:
  RALAuthentication is now under src/base/plugins, and RALSwaggerModule,
  RALWebModule, RALExternalsLibraries, RALPostmanExporter and RALSwaggerExporter
  under src/base/modules. Two entries pointed at files that no longer exist, and
  RALDBPool.pas was missing from the list, so the pool never reached the generated
  documentation.
  IncludeDirectories listed src/database/links, which does not exist, and was
  missing src/base/modules, src/base/plugins and src/languages - the last one is
  where RALConsts.pas takes its {$I ralconsts_*.inc} from.

- **Fix: correção de declaração de assinatura de cookie para Delphi** (2026-08-24 – mobius1qwe)

- **fix: otimizações no RALSynopseServer** (2026-08-23 – mobius1qwe)

- **fix: Correção de erro de caminho de arquivo de mensagens do pacote** (2026-07-25 – mobius1qwe)

- **Fix: Access Violation no parse do token JWT** (2026-07-24 – mobius1qwe)

- **Fix: Access Violation no parse do token JWT** (2026-07-24 – mobius1qwe)

- **fix: Correção de link de grupo de suporte do Telegram** (2026-07-21 – mobius1qwe)

- **Fix: Ajuste de instalação em FPC Unleashed** (2026-06-25 – mobius1qwe)

- **fix: Correção de RaiseError sobrescrevendo tratamento interno de erros. Se RaiseError for true, vai sobrescrever o tratamento interno do código do usuário por um código genérico de erro na resposta.** (2026-05-30 – mobius1qwe)

- **Fix: Correção final do AV no DBWare otimizando consumo de memória** (2026-04-20 – Mobius One)
  Fixed #123

- **fix: Ajuste defensivo em GetResponseEncText** (2026-04-18 – Mobius One)

- **Fix: Correção temporária para av no DBWare** (2026-04-18 – Mobius One)

- **fix: Correção de erro de compilação em RALStorageCSV.pas** (2026-04-15 – Mobius One)

- **Fix: Correção de parse de queryParams no request.** (2026-04-15 – Mobius One)

- **fix:  - Correção de instalação do wizard** (2026-03-09 – Mobius One)

- **fix:  - Correção de instalação do wizard** (2026-03-09 – Mobius One)

- **Fix:  - Revert de arquivos incorretos no commit anterior.** (2025-12-29 – Mobius One)

- **fix:  - Correção em RALStream para corrigir erro em compressão** (2025-12-14 – Mobius One)

- **Refactor issue labeler workflow** (2025-11-29 – Mobius One)

- **Refactor issue labeler workflow** (2025-11-29 – Mobius One)

- **fix:  - Correção de compilação para Delphi 10.2 Tokyo, testes pendentes** (2025-11-26 – Mobius One)

- **fix:  - Correção de memoryleak na conversão de StreamToString. #118  - Remoção de redundância do fix anterior.** (2025-11-23 – Mobius One)
  Fixed #118

- **chore: Update Lazarus version options in bug report template EN** (2025-11-14 – Mobius One)

- **Fix:  - README.md banner link** (2025-11-02 – Mobius One)

- **fix: Ajuste de bot de changelog pra branch dev** (2025-10-27 – Mobius One)

- **fix:  - Update submodules** (2025-10-24 – Mobius One)

- **Merge pull request #116 from acgubamg/dev** (2025-10-03 – Mobius One)
  Fixed #115

- **fix: erro de compilação para Lazarus fix: configuração de diretivas para Delphi 13** (2025-08-20 – Mobius One)

- **fix: Correção de parse de www-form-url-encoded para detectar o separador do body diferente do header** (2025-08-11 – Mobius One)

- **fix: Correção de encoding de arquivos do projeto fix: Ajuste de versionamento** (2025-08-08 – Mobius One)

- **- correção de bug (incorrect length check) no Delphi para compressão gzip** (2025-02-25 – Fernando Castelano Banhos)

- **- RALDBStorageJSON.pas, correção de bug de chatset - RALfpHTTPClient.pas, adicionado excecao de readtimeout e connectiontimeout** (2024-11-11 – Fernando Castelano Banhos)

- **- packages raldbpackage.lpk e raldbzeoslink.lpk, altera modo debug para dwarf3 - correção RALDBZeosMemTable.pas, openremote e execsqlremote usando o sqlcache errado** (2024-11-10 – Fernando Castelano Banhos)

- **- correção de bug de param (body) = nil** (2024-11-04 – Fernando Castelano Banhos)

- **- Ajuste de UTF8 na classe de Base64 para corrigir autenticação  - Correção de AV em CriticalSession do ClienteMT Fixed #106** (2024-11-01 – Mobius One)

- *** Ajuste para enviar somente os campos alterados pelo RALDBConnection, contribuição de Endrigo Rodrigues** (2024-10-25 – Mobius One)
  Fixed #100

- **- Correção de ContentDisposition e ContentType no fpHttpServer** (2024-10-09 – Mobius One)
  Fixed #94

- **- Correção de erro #95** (2024-10-09 – Mobius One)
  Fixed #95

- **- correção de bug na funcao GetQueryClass, melhora no loop** (2024-09-10 – Fernando Castelano Banhos)

- **- Reorganização de ícones de componentes (ajuste final)  * Atualização de caminhos de arquivos de ícones  * Melhoria de debug no script gerador de .dcr  + Ícone de componente CGIServer  * Ajuste de versionamento de pacote pascalraldsgn.lpk  * Atualização de dcr e lrs** (2024-09-09 – Mobius One)

- *** Ajuste de identação em algumas Units  - Correção de strings Hardcoded convertendo para constantes.  * Ajuste de IFDEF em SQLCache.** (2024-07-23 – Mobius One)
  Fixed #81

- *** Renomeio de vários arquivos e pastas padronizando o pacote.  * Ajuste dos pacotes Delphi e Lazarus para incluir os arquivos modificados.  * Atualização de documentação pasdoc.** (2024-07-23 – Mobius One)
  Fixed #80
  Fixed #82
  Fixed #83
  Fixed #85

- **- RALJSON_FPC.inc -- correção de bug caso Self = nil** (2024-07-05 – Fernando Castelano Banhos)
  - RALPostmanExporter.pas
  -- correção para não exportar o usuario e senha para o Postman

- *** Atualização de fontes de ícones  * Atualização de arquivos de documentação  * Documentação de alguns fontes  * Alteração de módulo Web incluindo rota padrão '/' para evitar problema de loop infinito** (2024-06-09 – Mobius One)
  Fixed #75

- *** Ajuste de versionamento** (2024-05-10 – Mobius One)
  Fixed #42
  Fixed #44
  Fixed #64
  Fixed #74

- **- Correção de bug para Auth Basic, não aparecia o WWW-Authenticate** (2024-05-10 – Fernando Castelano Banhos)

- **- RALStorageBIN -- Correção de bug para escrita e leitura de Blobs** (2024-04-27 – Fernando Castelano Banhos)
  - RALStorageBSON
  -- Correção de bug para escrita e leitura de Blobs
  -- Reformulado WriteRecords e ReadRecords

- **- RALAuthentication.pas -- Modificação caso a propriedade ExpSecs = 0 o token gerado nao expirará** (2024-04-22 – Fernando Castelano Banhos)
  - RALRequest.pas
  -- Modificação na propriedade Query, faltou um fixroute
  - RALServer.pas
  -- Object TRALCORSOptions, removido propriedade Enabled, redundancia com amOPTIONS da rota
  -- ProcessCommands readaptado para validar autenticacao
  -- ProcessCommands adaptado para responder CORS

- **-- Correção de bug (falta de then)** (2024-04-21 – Fernando Castelano Banhos)

- **- RALRoutes.pas -- Possibilidade de poder a rota responder somente por uma rota completa** (2024-04-17 – Fernando Castelano Banhos)
  - RALWEBModule.pas
  -- Melhoria na CanResponseRoute, localizando somente rotas iguais
  - RALTools.pas
  -- Correção no fix route, retirando a ultima '/'

- **Update advanced_issue_labeler.yml** (2024-04-12 – Mobius One)

- **Update FormBugReportPT.yml** (2024-04-12 – Mobius One)

- **Update FormBugReportEN.yml** (2024-04-12 – Mobius One)

- **- Atualização de Versão  * Ajuste de constantes Hardcoded em Multipart para constantes nomeadas na RALConsts  * Mudança da constante DEFAULTBUFFERSTREAMSIZE da Types pra Consts  * Adição de uses da Consts em units que antes utilizavam somente a Types para a DEFAULTBUFFERSTREAMSIZE  * Mudança de Linebreak Hardcoded (#13#10) para constantes equivalentes  * Definida constante padrão HTTPLineBreak (#13#10) em conformidade com RFC 7578 e RFC 2616  * Documentação da unit RALMultipartCoder e RALMD5** (2024-04-02 – Mobius One)
  Fixed #42
  Fixed #44

- **Update issue_labeler.yml** (2024-04-01 – Mobius One)

- **Update FormBugReportPT.yml** (2024-04-01 – Mobius One)

- **Update FormBugReportEN.yml** (2024-04-01 – Mobius One)

- **Update FormBugReportEN.yml** (2024-04-01 – Mobius One)

- **- Correção de bug do Active para SaguiServer** (2024-03-31 – Fernando Castelano Banhos)

- **Update FormBugReportEN.yml** (2024-03-29 – Mobius One)

- **Update FormBugReportPT.yml** (2024-03-29 – Mobius One)

- **- corrigido bug do Cliente NetHTTP ao preencher headers - RALDBModule medificacao na leitura/identificacao de Header (MimeTypes)** (2024-03-19 – Fernando Castelano Banhos)

- **- corrigido bug de charset no RALMultipartCoder - dbware funcionando opensql para vcl** (2024-03-18 – Fernando Castelano Banhos)

- **- Ajuste de identação em Params e MultipartCoder  + Diretiva de debug no .inc** (2024-03-16 – Mobius One)

- **- Correção de Bug fatal descoberto pelo @tempraturbo de calculo quebra no multipart** (2024-03-15 – Fernando Castelano Banhos)

- **- Corrigido Bug de RTL ao adicionar TRALSaguiServer na tela - Adicionado propriedade LibPath para setar a dll do Sagui** (2024-03-12 – Fernando Castelano Banhos)

- **Update workflow-issue.yaml** (2024-03-08 – Mobius One)

- **Update workflow-issue.yaml** (2024-03-08 – Mobius One)

- **Update workflow-issue.yaml** (2024-03-08 – Mobius One)

- **Update workflow-issue.yaml** (2024-03-08 – Mobius One)

- **Update workflow-issue.yaml** (2024-03-08 – Mobius One)

- **Update workflow-issue.yaml** (2024-03-08 – Mobius One)

- **Update workflow-issue.yaml** (2024-03-08 – Mobius One)

- **Update workflow-issue.yaml** (2024-03-08 – Mobius One)

- **Update workflow-issue.yaml** (2024-03-08 – Mobius One)

- **Update workflow-issue.yaml** (2024-03-08 – Mobius One)

- *** Documentação de mais algumas classes Fixed #45 Fixed #46 Fixed #52** (2024-03-08 – Mobius One)

- *** Documentação de classes  * rearranjo de classes seguindo o padrão de código** (2024-03-07 – Mobius One)
  Fixed #43
  Fixed #46
  Fixed #47
  Fixed #48
  Fixed #49
  Fixed #50
  Fixed #51

- **- Correção de bug - setando Key para SendUrl nos Clients** (2024-03-04 – Fernando Castelano Banhos)

- **- Conserto de bug para headers de motor AssignParams** (2024-03-04 – Fernando Castelano Banhos)

- **- Correção de Bug Cripto AES - Key Empty - Adaptações no database para compilar no Lazarus** (2024-03-03 – Fernando Castelano Banhos)

- **- Correção bug AppendParamsText - não carregava o último parâmetro** (2024-02-23 – Fernando Castelano Banhos)

- **- RALJson.pas -- Correção de Bug $ENDIF - RALServer.pas -- Melhoria para TRALSubRoutes, para identificar a rota - RALWEBModule.pas -- Processamento da rota melhorada** (2024-01-19 – Fernando Castelano Banhos)

- **- Documentação de algumas units  - Ajustes de definições de Diretivas centralizado na PascalRAL.inc  - Ajustes de funções Answer pra versão simplificada só com o StatusCode  - Redução de complexidade ciclomática da nova função Answer  - Limpeza de uses em RALCompressZLib  - Ajustes em units de JSON reduzindo total de IFDEFs** (2024-01-18 – Mobius One)
  Fixed #37
  Fixed #38
  Fixed #40
  Fixed #41

- **- Ajuste de nome de funções em RALCripto  - Correção de novos nomes nas units que as utilizam  + Documentação de novas units** (2024-01-04 – Mobius One)
  Fixed #35
  Fixed #36
  Fixed #39

- **- Revisão e documentação de mais units** (2023-12-29 – Mobius One)
  Fixed #27
  Fixed #28
  Fixed #29

- **- Início de ajustes de documentação  - Ajuste de ordem de pacotes no groupproj  - Correção de descrição do pacote UniGUI  - Otimização de RALStorage reduzindo complexidade ciclomática da função WriteField** (2023-12-28 – Mobius One)
  Fixed #26

- **Update FormBugReportPT.yml** (2023-12-11 – Mobius One)

- **Update FormBugReportEN.yml** (2023-12-11 – Mobius One)

- **- RALBase64.pas -- Aumento do Buffer de Leitura e Escrita do Base64 - RALStream.pas -- Correção de bug na Função SaveStream** (2023-10-29 – Fernando Castelano Banhos)

- **- Limpeza na unit RALUrlCoder.pas - Correção de Bugs no unit RALCGIServerDatamodule para Lazarus** (2023-10-29 – Fernando Castelano Banhos)

- **- Corrigido bug no SaveToStream** (2023-10-26 – Fernando Castelano Banhos)

- **- RALSynopseServer.pas -- Resolvido bug de compressão devido erros de TStringStream - RALCompressZLib.pas -- Compress e Decompress convertidas para TMemoryStream** (2023-10-15 – Fernando Castelano Banhos)

- **- RALParams.pas -- Nova função de SaveToFile - RALMultipartCoder.pas -- Correção bug de processamento de multipart de arquivo maior de 4096 bytes** (2023-09-21 – Fernando Castelano Banhos)

- **- RALAuthentication.pas -- Removido "var" dos RALResponse, desnecessário - RALJSON_xxx.inc -- Bug ao adicionar um jsonelement dentro de um jsonobject ou jsonarray gerava leaks devido o object RAL não ser destruído - RALToken.pas -- Correção do TokenDigest - RALTools.pas -- Função VarToBytes readaptada para funcionar em Lazarus e Delphi -- Função FixRoute melhorada, while do fix path transversal desnecessário** (2023-09-13 – Fernando Castelano Banhos)

- **- Correção de bug ao decodificar um body multipart** (2023-09-12 – Fernando Castelano Banhos)

- **- RALSynopseClient.pas -- Adaptações para melhor funcionamento do KeepAlive - RALJSON_lkJSON.inc -- Correção de bug no ParseJSON(Stream)** (2023-09-11 – Fernando Castelano Banhos)

- **- Bug DecodeAuth Synopse** (2023-09-08 – Fernando Castelano Banhos)

- **- Renomeado funcao ParamByNameAndKind para GetKind - Correção de Bug no DecodeAuth do Synopse** (2023-09-08 – Fernando Castelano Banhos)

- **- RALParams - correção de bug no processamento de Headers e Query - RALServer - WhiteIPList e BlackIPList convertidas para SafeList - Clients HTTP - Limpeza de variável de Response** (2023-08-17 – Fernando Castelano Banhos)

- **- correção de bug na busca de rota parcial** (2023-08-15 – Fernando Castelano Banhos)

- **- correção de bug de busca de rotas parciais** (2023-08-15 – Fernando Castelano Banhos)

- **- Corrigido bug de acesso por path transversal ao server** (2023-08-15 – Fernando Castelano Banhos)

- **- Corrigido pequenos bugs para compilar em Delphi** (2023-08-15 – Fernando Castelano Banhos)

- **- Correções de bugs para rodar no Delphi - RALnetHTTPClient.pas -- Adaptações com as novas funções do RALParams** (2023-08-15 – Fernando Castelano Banhos)

- **- RALTypes.pas - correção de circular reference - RALTools.pas - correção de bug na função RALMethodToHTTPMethod - RALUrlCoder.pas - diversos bugs corrigidos** (2023-08-13 – Fernando Castelano Banhos)

- **+ SSL para Server Indy na Aplicação de testes  + AboutInfo no Splash da IDE e no help  * Bump de versão pra 0.7 representando 70% dos recursos prontos e testados  * Mudança de layout em servidor de testes Delphi** (2023-08-12 – Mobius One)
  Fixed #14

- **- Adicionado Header Connection=close para corrigir bug no Postman** (2023-08-07 – Fernando Castelano Banhos)

- **- Ajustes no MultipartDecoder, bug de Leaks - SynopseServer, modificações para testes de stress - fpHTTPServer removido "Connection=close" para aumentar velocidade em testes de stress** (2023-07-31 – Fernando Castelano Banhos)

- **- EncodeBody do Params, codificando x-www-form-urlencoded - Eventos OnRequest e OnResponse do RALServer mudados de posição para fazer logs - fpHTTPServer corrigido bug ao desativar o servidor - SynopseServer correção de AV (Free) - MultipartEncoder corrigido Result da funcao AsStream** (2023-07-30 – Fernando Castelano Banhos)

- **- Correção no IndyServer para reconhecer método PATCH  * Ajuste de identação  * mudanças em teste de stress reduzindo tamanho de unit principal  * Testes iniciais de concorrência de requisições** (2023-07-28 – Mobius One)

- **- RALClient - correção de Request com Authentication e chamada com Header = nil - Adicionado Evento OnReponse no RALServer - Renomeado Evento OnClienteRequest para OnRequest no RALServer - Melhorando limpeza do Headers no RALIndyClient - Bug no RALIndyServer variável de resposta incorreta** (2023-07-26 – Fernando Castelano Banhos)

- **- Corrigido Bug de DecodeBody (ASource = nil) - Mudança na constante do SetEngine INDY (antes gsIdProductVersion para gsIdVersion)** (2023-07-26 – Fernando Castelano Banhos)

- **- Adicionando Engine nos clients - Adicionando propriedade UserAgent nos clients - Bug de Header no Synopse - corrigido** (2023-07-23 – Fernando Castelano Banhos)

- **- Conserto de Bug no ResponseStream e ResponseText (RALResponse.pas) - IndyServer AppendParams CustomHeader - corrigido - DelimitedText Synopse Server retirado** (2023-07-23 – Fernando Castelano Banhos)

- **- Correção de Bug de bloqueio de clientes** (2023-07-20 – Fernando Castelano Banhos)

- **- Adicionado FileName nas propriedades SSL do TRALfpHttpServer - Correção de Leaks (assim q fechava a aplicação) para TRALfpHttpServer - Bug de Leaks resolvido com FreeContentStream para Indy** (2023-07-18 – Fernando Castelano Banhos)

- **- Correção de bug de duplicidade de Uses** (2023-07-17 – Fernando Castelano Banhos)

- **- Correção de Bug (ao pegar o Item o mesmo era excluído)** (2023-07-16 – Fernando Castelano Banhos)

- **- Correção de pequenos bugs de inheriteds** (2023-07-09 – Fernando Castelano Banhos)

- **- Pequenos Bugs de MultiPart** (2023-07-05 – Fernando Castelano Banhos)

- **- Bug na funcao BytesToString** (2023-07-04 – Fernando Castelano Banhos)

- **Update FormBugReportPT.yml** (2023-06-24 – Mobius One)

- **Update FormBugReportEN.yml** (2023-06-24 – Mobius One)

- **Update FormBugReportEN.yml** (2023-06-24 – Mobius One)

- **Update FormBugReportPT.yml** (2023-06-24 – Mobius One)

- **Update FormBugReportPT.yml** (2023-06-24 – Mobius One)

- **Update FormBugReportEN.yml** (2023-06-24 – Mobius One)

- **Update FormBugReportEN.yml** (2023-06-24 – Mobius One)

- **Rename FormBugReportPT to FormBugReportPT.yml** (2023-06-24 – Mobius One)

- **Update FormBugReportEN.yml** (2023-06-24 – Mobius One)

- **Rename FormBugReportEN to FormBugReportEN.yml** (2023-06-24 – Mobius One)


### Removed
- **Fix gateway engines: read Content-Disposition and drain the body of a refused request** (2026-12-10 – mobius1qwe)
  SCGI, uwsgi and CGI requests ignored HTTP_CONTENT_DISPOSITION. A request refused before its body was read (413) closed the socket over unread bytes, which reset the connection and made NGINX answer 502; the body is now read and dropped, up to 256 MB, before the close.

- **Remove the experimental AdvancedHTTP engine from the Lazarus package group: its package stays, and is opened on its own (it needs FPC 3.3 and the AdvancedHTTPServer library)** (2026-11-30 – mobius1qwe)

- **Fix healthy TLS connections dropped after another one failed on the same thread** (2026-11-27 – tempraturbo)
  OpenSSL keeps its errors per thread and SSL_get_error is only right with that queue empty: a connection that ended badly left errors a poll thread then read as the failure of the next connection it served (balancer, MQTT broker, SMTP). The queue is cleared before every SSL_read, SSL_write, handshake step and SSL_shutdown, and after a close or a want. A certificate given again with AddCertificate under a name already added kept the promise of its comment: the replaced context now lives until its listener's context, instead of being freed under a handshake that may use it.

- **Fix the slow connects to the MQTT broker, the SMTP, POP3 and IMAP servers, the balancer and the FastCGI, SCGI, uwsgi and NgHttp2 engines under a burst of clients: their listening sockets kept only 128 pending connections, and every connection the system dropped waited a second or more to try again** (2026-11-17 – mobius1qwe)
  TRALSocket.Listen now asks for RALSocketListenBacklog (4096) by default; the
  system caps it at its own maximum. 10 000 MQTT clients connecting at once took
  26-28 s before and take 0.8 s now.

- **Add KeepAliveInterval so a dead HTTP/2 peer is noticed in seconds, not minutes** (2026-09-15 – tempraturbo)
  HTTP/2 traded one connection per request for one long-lived connection shared
  by everybody, and took away the only thing that used to reveal a peer that had
  gone: a failing socket. Wi-Fi drops, the phone changes access point, the server
  restarts - TCP says nothing, and the call only fails when RequestTimeout
  expires. Measured on a handset against this server, with the 60 second read
  timeout the application uses, that is a minute of frozen screen for a network
  that died in the first second.
  Set, the engine probes the connection on that interval and drops it the moment
  the peer stops answering, so every call on it fails at once. 0, the default,
  is what every engine did before.
  Only okhttp honours it, with HTTP/2 PING frames, and SupportsKeepAliveInterval
  says so - a new class function alongside SupportsHTTP2 and
  SupportsSharedConnection. WinHTTP exposes no h2 ping: its
  WINHTTP_OPTION_TCP_KEEPALIVE is a different mechanism and is deliberately not
  wired here rather than pretended. The property is named for the intent and not
  for OkHttp's word, so an engine that implements it another way later does not
  make the name a lie.
  The IDE hides it unless the engine supports it AND HTTPVersion is rhv2, because
  what it probes is the idle multiplexed connection that only h2 has - and the
  engine zeroes it for 1.1 anyway, so a value left behind is ignored rather than
  refused, the same rule every hidden property follows.
  The interval is part of the Java side's client cache key: two clients asking
  for different intervals must not land on the same OkHttpClient, or the first to
  arrive would decide for both. That is the same reason the certificate policy is
  in that key.
  Also fixes a re-raise in the bridge's own probe() helper, which called execute()
  with the old argument list.

- **Fix the crash, the lost rows and the ERangeError in the database half** (2026-09-12 – tempraturbo)
  TRALDBModule.OpenSQLResponse took the client's storage link and used it without
  looking: a client that sends none - which is exactly what a dataset with no
  Storage assigned asks for, since CreateStorage leaves it nil for rsfAuto - took
  the whole server down with an access violation on an ordinary select. Only the
  non-native branch reaches it, and that branch is chosen when the client's driver
  differs from the server's, so a client on the other compiler is what finds it
  first. It raises emStorageNotFound now, which is the honest answer: without a
  link the client cannot read that response either, so inventing a format here
  would only move the failure one step.
  Right next to it, CreateStorage asked a nil class reference for its ClassName
  while building the message that says the link was not found, so the message
  itself faulted instead of explaining anything. It reports the storage format
  number, which is what identifies what is missing.
  GetQueryParams read TParam.Size, an Integer, with GetInt64Prop. Assigning that
  back into an Integer is a checked conversion, and range checking is on in every
  Debug build the IDE produces: any query carrying a parameter died there, while
  Release truncated the value silently and worked. GetOrdProp is the right width.
  The three drivers share this cache, so the one line covers FireDAC, Zeos and
  sqldb, and it was verified with range checking on, which is the only way this
  proves anything - Open and ExecSQL, both with parameters.
  The four storages write their rows through TField, and a field the server
  reports as read-only - an aggregate like count(*), a computed column - refused
  the assignment and took the whole record with it: the dataset arrived with the
  right columns and no rows at all. Read-only describes what the server accepts on
  an update; it cannot mean the client may not fill in the row it was just sent.
  TRALStorage lifts it around the record loop and puts it back afterwards, so
  nothing changes for a grid, and BIN, JSON, BSON and CSV all call it - the sweep
  found no fifth place that writes records through fields.
  TRALDBBufDataset cleared the field definitions when the SQL changed and left the
  TField objects of the previous statement behind. The next open kept that
  structure: a one-column select after a select * came back describing the old
  thirteen fields and finding no rows, and a later Post failed on a required field
  the new statement never mentioned. Nothing does this for us - FPC never calls
  DestroyFields, and DefaultFields is already False by then because the dataset
  builds its fields before TDataSet evaluates it - so the fields it created itself
  are dropped by owner, and only while closed. The other two drivers were measured
  rather than assumed: FireDAC and Zeos rebuild the structure on their own and
  were left alone.
  Also in that unit, Dialogs sat in the uses clause without a single call to it.
  An LCL unit there drags the widgetset into every project that touches the
  dataset, and a console server or a service then fails to link, asking for
  WSRegisterControl and the rest of the widgetset registration.
  Checked on both compilers: an FPC client drives a Delphi server end to end -
  events, open, insert, edit, delete, and the error paths in both RaiseErrors
  modes - and the structure and aggregate cases were run again through the Zeos
  driver to be sure the fix landed where the defect was and nowhere else.

- **Make FPC servers stop on Linux: wake mORMot2's accept() before WaitFor, bound the fpHTTP wake-up GET and free the server before dropping its parent** (2026-09-07 – tempraturbo)
  On Linux/FPC Active := False never returned on either engine and the
  process had to be killed. mORMot2 closed the listening socket and waited
  for the server thread, but closing does not wake a blocked accept() there:
  the FPC branch now terminates, closes and makes a touch-and-go connection
  to the port first, as THttpServer.Destroy does; Delphi is untouched. fpHTTP
  depended on a wake-up GET with no timeout, and the thread destructor nilled
  FParent before the server waited for connection threads that still read it.
  fcl-web's AcceptIdleTimeout is deliberately left at 0: with an idle loop the
  faster stop races its connection-thread cleanup on Windows and the FPC
  matrix died with an access violation in the next server.

- **Fix charset on binary types, HS384, client engine reuse and nine smaller bugs; cache the memtable schema and wake the pool by event** (2026-09-06 – tempraturbo)
  The charset was appended to every non-multipart type, so an octet-stream
  went out as text. HS384 never reached the JWT header, and Token := x left
  FToken empty. TRALClient created and freed its engine around every request,
  which is why no engine ever reused a connection: the engine now lives with
  the thread that first used it, the mORMot2 socket is probed before reuse,
  the Indy IOHandler is no longer reset per call, and the fpHTTP client
  reassigns cookies per attempt because fphttpclient drops them on send.
  Memtables ask /getsqlfields once per SQL text, the JSON storage writes
  straight into the stream, and the pool waits on a TEvent instead of a
  5 ms poll. Also: Decompress(string) never ran, two uninitialised results,
  Assign(nil) on params, FillChar over string records, BruteForce := x
  swapped the object, SetPoolCount compared with Port, Indy read the
  response's Content-Disposition, and the mORMot2 keep-alive value was
  uninitialised.

- **Fix the JWT cookie being any cookie, and stop Swagger leaking the spec and loading unchecked assets** (2026-09-06 – tempraturbo)
  TRALServer.DecodeAuth took the first cookie of the header as the
  bearer, whatever its name, so any site cookie ahead of raltoken made a
  logged-in browser fail with 401. It now takes the rpkCOOKIE param named
  exactly raltoken, then the raw header as a fallback. Three engines
  never reached that code, so UseCookie did nothing on them: Sagui had a
  private DecodeAuth without the cookie path (removed, it calls the
  server's, now public), and Indy and fpHTTP parse the Authorization
  header themselves and stopped there - both call DecodeAuth when no
  header was found.
  The Swagger initializer pointed validatorUrl at validator.swagger.io,
  so every browser that opened the page sent the whole swagger.json
  there; it is null now. The three swagger-ui-dist assets carry SRI
  hashes for the pinned version, computed from unpkg and cross-checked
  against jsdelivr. RequireAuth (default False, the old behaviour) makes
  the swagger routes honour the server's Authentication. swagger.json
  also put application/json in Content-Encoding instead of Content-Type.

- **Fix unbounded body, decompression and binary-reader sizes; fix empty responses on Sagui** (2026-09-06 – tempraturbo)
  Three ceilings, defaults reproducing the old behaviour so nothing
  changes for existing users until they opt in:
  - TRALServer.MaxRequestSize (0 = unlimited): ValidateRequest answers
  413 before the body is decompressed, decrypted or split. mORMot2's
  MaximumAllowedContentLength is deliberately not wired to it - it
  resets the socket while the client is still sending, and no client
  ever sees the 413.
  - RALMaxDecompressedSize (0 = unlimited): zlib, zstd and brotli check
  it on every loop turn. A 1 MB gzip of zeros inflated to 1 GB.
  - TRALBinaryWriter refuses a size prefix beyond what the stream still
  holds: nine varint bytes could announce 2^63 and the reader allocated
  it. ReadSize also widens before the shift; "(vByte and 127) shl 28"
  was 32-bit arithmetic, so sizes from 2 GB up wrapped.
  Found on the way: TRALSaguiServer.DoStreamRead answered a nil stream
  with sg_eor(True), the error end, and no Result. Every bodiless answer
  went out as chunked with no terminator and libmicrohttpd dropped the
  connection; WinHTTP rejected the whole response. SetContentType also
  stops turning an empty type into "; charset=utf-8".

- **Fix a late response crashing the process after its dataset or client was freed** (2026-09-05 – tempraturbo)
  Get/Post with a callback run on a TRALThreadClient that nobody tracked:
  freeing the memtable that issued the Open, or the client itself, while
  the request was still on the wire left the thread calling a method of a
  freed object when the answer arrived - an access violation on Delphi and,
  on FPC, the end of the whole process. TRALClient now keeps the live
  request threads: DropCallbacks forgets the callbacks of an object about
  to die (the memtables call it from their destructors) and Destroy waits
  for pending requests, bounded by the connect and request timeouts.

- **Fix Firebird "connection shutdown" on FPC when sqldb shares fbclient with Zeos** (2026-09-05 – tempraturbo)
  ReleaseIBase60 calls fb_shutdown() once sqldb's own reference count drops
  to zero, and with the pool off that happens after every request. The
  shutdown is final for the DLL image, so as soon as anything else in the
  process keeps fbclient loaded - Zeos, an application connection - every
  later attach fails with GDS 335544856. The sqldb driver now keeps one
  reference of its own from the first successful Firebird open until unit
  finalization, the way FireDAC keeps the client library loaded.

- **Fix TRALHashes.Decrypt encrypting and make its string form base64** (2026-09-04 – tempraturbo)
  The Decrypt(string, TRALCriptoType) overload called Encrypt, and the text
  form carried the raw cipher bytes inside a StringRAL, which the UTF-8
  conversion mangles. Encrypt(string) now returns the base64 of the encrypted
  stream and Decrypt(string) expects it; the TStream overloads stay binary.
  Drops the private copy of TRALCriptoType (TCriptoType) and the duplicated
  overloads that existed for it, and treats crNone as a pass-through.

- **Fix the CSV and BSON storages, and the FireDAC memtable rebuilding its fields mid-load** (2026-09-04 – tempraturbo)
  The CSV storage never worked over the wire: its link class was not registered
  (GetStorageClass returned nil and the server died with an access violation at
  address zero, then hid it by reading ClassName of that nil class), ReadRecords
  was an empty procedure, and ReadLine pulled a Char at a time - two bytes on
  Delphi - so UTF-8 sequences were torn apart and the line break never found.
  It now reads bytes, honours the column separator, strips the UTF-8 BOM,
  doubles quotes on write and undoubles on read, and builds format settings on
  top of the machine defaults instead of a bare local record.
  The BSON storage dropped the first record: the array is zero-based and the
  loop started at one.
  TRALDBFDMemTable.InternalInitFieldDefs replaced the FieldDefs a storage had
  just defined, in the middle of the Open that storage triggered. FireDAC ended
  up with a data table built from the storage's defs and TFields built from the
  server's: a CSV that guessed AnsiString(255) got a TWideStringField(60)
  writing UTF-16 into a one-byte column, and the first record read back as
  "aeijao". While a storage is loading, the server schema is only asked for the
  update table.

- **Make encrypted multipart requests survive a server that parses multipart itself** (2026-09-04 – tempraturbo)
  An encrypted request body still announced multipart/form-data. libmicrohttpd,
  under the Sagui engine, handed the ciphertext to its multipart machinery, found
  no parts and dropped the body without an error, so every param sent over the
  AES transport reached the handler empty. The request now travels declared as
  application/octet-stream once it is encrypted, and only then - responses are
  untouched, since what reads those is RAL's own client.
  Nothing goes with the header: the first line of the plaintext is the
  delimiter, so DecodeBody rebuilds "multipart/form-data; boundary=..." from it
  and recognises a multipart body by its bytes whenever there was encryption.
  The decoder is fed that synthesised content type rather than a bare boundary,
  because it sets itself up from ContentType.
  Two things the change exposed had to go with it:
  - the check that keeps a plain multipart from being inflated only applied
  when the header said multipart. With the header now saying octet-stream, the
  server inflated a body that was never deflated and fell over with an access
  violation. The bytes decide on their own now: a delimiter opens with "--", a
  deflate stream with 0x1F 0x8B.
  - all four clients copied Content-Encoding to the transport before encoding
  the body. EncodeBody declines to compress a multipart request, so the header
  promised gzip over bytes that were never compressed. The copy happens after
  RequestStream now, on Indy, netHTTP, fpHTTP and Synopse alike - which also
  makes the header truthful for servers that are not RAL.
  Checked: Sagui x Indy, Sagui x mORMot2 and Sagui x netHTTP at 1046/1046 for
  the first time; Indy x Indy, Indy x netHTTP, mORMot2 x netHTTP and
  mORMot2 x mORMot2 still 1046/1046. On FPC all six server x client pairs run
  with no data failure - only the memory-accounting cases the FPC matrix already
  had.

- **Fix the multipart delimiter and drop charset from the multipart content type** (2026-09-04 – tempraturbo)
  Two spec violations that had been invisible because every parser this code had
  ever met is lenient.
  The body delimiter was twenty-eight dashes plus the boundary, while the header
  declared the boundary alone. RFC 2046 says the delimiter is "--" plus the
  boundary and nothing else. RAL's own decoder finds it with Pos(), a substring
  search that matches "--ralNNN" inside the longer run of dashes, and Indy,
  mORMot2 and fpHTTP all hand the raw body to that same decoder - so nothing ever
  complained.
  SetContentType also appended "; charset=utf-8" to every content type, multipart
  included, which put a parameter after "boundary=". A charset means nothing on a
  multipart container - RFC 2046 puts it on each part - and anything after the
  boundary breaks parsers that read it as the rest of the header value.
  Both surfaced through the Sagui engine, whose libmicrohttpd anchors the
  delimiter at the start of the line and took the boundary as
  "ralNNN; charset=utf-8": it matched nothing and discarded whole request bodies
  without an error. Requests reached the handler with no params, no body and no
  cookies, on a server that answered 200.
  Checked against the engine pairs that already worked - Indy x Indy,
  mORMot2 x netHTTP and Indy x mORMot2 - all still green.

- **Fix the Sagui server dropping the request Content-Disposition and reporting no content size** (2026-09-04 – tempraturbo)
  Indy, fpHTTP and Synopse all read the incoming Content-Disposition and hand it
  to Params.DecodeBody together with the content type; this engine only ever set
  the one on the response, so bodies were decoded with half the information the
  other engines give. ContentSize was likewise hardcoded to zero, telling every
  handler that the request arrived empty no matter what it carried.
  Neither of these is the cause of the multipart bodies that reach a Sagui
  handler empty - that one is still open, and it is not for lack of the flags
  fixed here.

- **Stop opening the buffer dataset twice on every open** (2026-09-02 – tempraturbo)
  TCustomBufDataset.CreateDataset finishes by calling Open, so calling it from
  inside an InternalOpen override re-enters that override. FOpened is already set
  by then, so the nested pass runs inherited InternalOpen and allocates the record
  buffers - and then the outer pass ran inherited InternalOpen again, allocating a
  second set and orphaning the first. One leak per open.
  heaptrc pinned it on those exact two lines. Returning right after CreateDataset
  removes the client-side leak entirely: 231 unfreed blocks down to 183, and what
  the Lazarus suite retains per combination drops by about 1.8 KB each.
  The rest of what heaptrc still reports comes from the sqldb driver, not from
  here.

- **Send the JWT payload as a body param so claims reach the token** (2026-09-02 – tempraturbo)
  The client built the payload JSON and handed it to AddValue without a kind.
  AddValue defaults to rpkNONE and EncodeBody only collects rpkBODY/rpkFIELD, so
  the payload was dropped on the floor: the token request left with
  Content-Length 0, the server issued a token carrying nothing but exp, and any
  OnValidate reading a claim answered 401 against a signature that was perfectly
  valid. Nothing in that symptom points at the request body.
  Every other AddValue caller already passes rpkBODY, two of them by setting Kind
  on the next line. This was the only one that did not.

- **Document typed params and the header separator rule in the file map** (2026-09-01 – tempraturbo)
  Two entries in the navigation section, both for things a reader cannot infer
  from the file names alone.
  Typed params: what TRALParamType and the rctRAL* content types are for, the
  AddParam(name, value, kind, type) shape, that any accessor converts from the
  marker on the way back, that a text param behaves exactly as before, that any
  content write drops the marker, and why MediaType has to ignore parameters
  like '; charset=utf-8'.
  Header separator: engines disagree on the shape of the header list they hand
  over - Indy and Synopse pass 'Name: Value' lines, fpHTTP passes CustomHeaders,
  a name=value list - so FindHeaderNameSeparator decides from the data and not
  from the engine name. Keying it off the engine has already broken headers on
  one engine or the other twice, both times silently.

- **Add typed body params; fix header parsing, Indy cookies and BCD loading** (2026-09-01 – tempraturbo)
  Typed params: a body param can now travel as a raw little-endian value
  tagged with an application/x-ral-* content type, instead of text each side
  parses with its own locale. Adds TRALParamType, the rctRAL* content types,
  SetTyped*/IsTyped/GetTypedVariant on TRALParam and an
  AddParam(name, value, kind, type) overload. Text params keep their exact
  previous behaviour, and a typed value read through a mismatched accessor
  converts instead of handing back raw bytes.
  Header separator: AppendParams keyed it off TStrings.NameValueSeparator,
  a Char defaulting to '=' that is never empty, so the sniffer below was
  unreachable. Engines disagree on the shape of the list they pass - Indy and
  Synopse hand over 'Name: Value' lines, fpHTTP hands over CustomHeaders,
  a name=value list - so FindHeaderNameSeparator now decides from the data:
  whichever of ': ' and '=' comes first in the line wins. On Indy this
  restores every header whose value contained an '=' and every header with
  none, including Content-Encription, whose loss left encrypted bodies
  reaching the multipart decoder undecrypted and the route silently unrun.
  Typed marker on the wire: a lone body param travels with its content type
  as the HTTP Content-Type header, and SetContentType appends
  '; charset=utf-8', so comparing the whole string missed every marker that
  crossed a real connection. TRALParam.MediaType strips the parameters first.
  Indy cookies: the client filled TIdHTTP's CookieManager, which is only
  created inside ProcessCookies - when a response carries cookies - so it was
  nil on the way out and any request with a cookie raised an access
  violation; and once created, Indy emits from the jar by domain and path,
  which a cookie added without them never matches. Cookies now go out as a
  plain Cookie header, the way RALSynopseClient already did.
  Lone named body params: EncodeBody never transmits the name of a single
  body param, so a response carrying one could not be read back by name.
  ExecSQLRemote and ApplyUpdatesRemote always failed on "'' is not a valid
  integer value", and OnError fired with an empty message in the FireDAC,
  sqldb and Zeos drivers. Each now reads by name and falls back to the
  anonymous body, leaving the wire format untouched.
  BCD columns: TRALDBFDMemTable loaded a native FireDAC stream into fields
  InternalInitFieldDefs had already guessed from the RAL type map, where
  ftBCD and ftFMTBcd collapse into sftDouble and come back as ftFloat, so BCD
  bytes were reinterpreted as a double - a NUMERIC(15,4) holding 19.9012 read
  back as 3.939E-313. A native load now drops the guessed defs and takes the
  schema from the stream.
  Verified against Firebird 5 over real HTTP: 1282 checks on Delphi across
  16 combinations of server engine, client engine, compression and AES256
  (Indy and mORMot2), and 131 on Lazarus/FPC 3.2.2 with fpHTTP and sqldb.

- **chore: Update dropdown options in bug report template PT** (2025-11-14 – Mobius One)

- **chore: Update dropdown options in bug report template EN** (2025-11-14 – Mobius One)

- **- RALClient.pas -- Correção para Compilar em Delphi** (2024-07-21 – Fernando Castelano Banhos)
  - RALDBConnection.pas
  -- Implementado funções para gerar SQL de insert, update, delete a partir dos Fields
  - RALDBBufDataset.pas
  -- Adicionado propriedade UpdateMode
  -- Condicoes para CacheSQL a partir de um SQL construido automaticamento pelo Connection

- **- RALClient.pas -- implementado Metodos (Get, Post, Put, Delete, Path) no modo single, onde podemos ter o RALResponse apos a chamada do métido** (2024-07-20 – Fernando Castelano Banhos)
  - RALDBTypes.pas
  -- implementado classe TRALDBInfoTable e TRALDBInfoTables, para ler os JSON do GetTables do TDBModule
  - RALDBZeos.pas
  -- modificações para os fields nao ficarem como readonly e required como false, devido o uso de TZReadOnlyQuery
  - RALDBBufDataset.pas
  -- Diversas funcoes movidas para a class TRALDBConnection
  -- retirada das propriedade client e modulename, movidas para TRALDBConnection
  -- implementado propriedade UpdateTable para ajudar no UpdateSQL
  - RALDBSQLDBLinkReg.pas
  -- implementado a property editor TRALBufDatasetTables, afim de listar as tables do servidor
  - RALSynopseServer.pas
  -- revolvido bug de AV, qdo finalizava a aplicacao
  - RALDBConnection.pas
  -- implementado TRALDBConnection, um conector cliente para se comunicar com o DBModule

- **Delete .github/ISSUE_TEMPLATE/issue_labeler.yml** (2024-04-01 – Mobius One)

- **Delete .github/workflows/workflow-issue.yaml** (2024-03-26 – Mobius One)

- *** reorganização de pacotes em uma estrutura mais escalável e intuitiva  * Ajustes em todos os pacotes com os novos caminhos em Delphi e Lazarus  + Pacote do SaguiRAL que encapsula a libsagui para motor de dados do servidor compatível com Delphi e Lazarus  * Ajustes no motor Sagui removendo as strings Hardcoded e movendo para a RALConsts podendo ser traduzidas  + Arquivo de ícones em recurso para Delphi e Lazarus  * Correção do arquivo de Registro do motor Sagui** (2024-03-12 – Mobius One)

- **- correção de merge com branches/Dev para remover pacotes DBWare  * Melhorias de cliente e função clone  - correção de lentidão de resposta do server** (2024-03-03 – Mobius One)

- **- Ajuste de pacotes adicionando units faltantes Delphi e Lazarus  - Ajuste de pacote SynopseRAL removendo gambi  + Ajuste de dependências no groupproj  * Pequenos ajustes de identação no pacote  + Checkbox pra realizar log no servidor de testes do Delphi  * Ajuste de servidor de testes Lazarus pra ficar semelhante ao Delphi  - Header padrão connection=close removido do motor synopse** (2023-08-17 – Mobius One)

- **- RALParams.pas - implementado adicionar params de URI - RALRoutes.pas - implementado busca de rotas parciais - RALServer.pas - implementado rotas parciais convertidas para paramsURI - RALTools.pas - FixRoute removendo '.' de rotas (segurança)** (2023-08-15 – Fernando Castelano Banhos)

- **- Correção de abstract error ao remover componente Authentication** (2023-07-13 – Fernando Castelano Banhos)

- **Delete FUNDING.yml** (2023-07-03 – Mobius One)

