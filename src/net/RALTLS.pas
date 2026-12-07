{ TLS and DTLS for the protocols on RAL's own sockets (RALNetPackage), over
  OpenSSL (1.1.1 or 3.x) loaded at run time: the same code on every system.
  Client and server, SNI, ALPN, the server name checked against the
  certificate, mutual TLS, and the rule of TRALClient for which certificate is
  accepted: the event decides, else the pin, else the verdict of OpenSSL,
  which covers chain and name. }
unit RALTLS;

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}

{$I ..\core\PascalRAL.inc}

{$IFDEF DELPHIXE3UP}
  {$ZEROBASEDSTRINGS OFF}
{$ENDIF}

interface

uses
  {$IFDEF RALWindows}
  Windows,
  {$ENDIF}
  Classes, SysUtils, SyncObjs,
  RALErrorCodes, RALTypes, RALConsts, RALClient, RALSocket;

type
  /// Lowest TLS version accepted.
  TRALTLSVersion = (
    /// TLS 1.2 (RFC 5246) and above.
    mtv12,
    /// TLS 1.3 (RFC 8446) only.
    mtv13);

  /// Raised when TLS or DTLS fails (library, handshake, certificate files).
  ERALTLSError = class(ERALSocketError);

  { TLS options of a client on RAL's sockets. Verify, Pins and Required work as on
    TRALClient (the same class): with no pin and no event, svEngine and
    svAlways both take the verdict of OpenSSL (chain and host name), svNever
    accepts any certificate }
  TRALSocketSSL = class(TRALClientSSL)
  private
    FALPN: StringRAL;
    FCAFile: StringRAL;
    FCertFile: StringRAL;
    FEnabled: boolean;
    FKeyFile: StringRAL;
    FKeyPassword: StringRAL;
    FGroups: StringRAL;
    FMinVersion: TRALTLSVersion;
    FResumeSession: boolean;
    FServerName: StringRAL;
  public
    constructor Create;

    procedure Assign(ASource: TPersistent); override;
  published
    { ALPN protocols offered, separated by commas; empty offers none (cloud
      MQTT brokers on port 443 want 'mqtt') }
    property ALPN: StringRAL read FALPN write FALPN;
    /// File of CA certificates (PEM) trusted besides the system's.
    property CAFile: StringRAL read FCAFile write FCAFile;
    /// Client certificate (PEM, chain allowed), for mutual TLS.
    property CertFile: StringRAL read FCertFile write FCertFile;
    /// Use TLS.
    property Enabled: boolean read FEnabled write FEnabled default False;
    /// Private key of CertFile (PEM).
    property KeyFile: StringRAL read FKeyFile write FKeyFile;
    /// Password of KeyFile, when it is encrypted.
    property KeyPassword: StringRAL read FKeyPassword write FKeyPassword;
    { Key exchange groups in order of preference, as OpenSSL names them
      ('X25519MLKEM768:X25519'); the hybrid post-quantum ones need OpenSSL 3.5.
      Empty keeps the library's own list. }
    property Groups: StringRAL read FGroups write FGroups;
    /// Lowest TLS version accepted.
    property MinVersion: TRALTLSVersion read FMinVersion write FMinVersion default mtv12;
    { Resume the TLS session of an earlier connection to the same server (by
      name, address and client certificate), so a reconnection skips the full
      handshake. The certificate rule runs again on every connection }
    property ResumeSession: boolean read FResumeSession write FResumeSession default True;
    { Name sent in SNI and checked against the certificate; empty is the host
      connected to }
    property ServerName: StringRAL read FServerName write FServerName;
  end;

  /// What an SSL_CTX is made for.
  TRALTLSRole = (mtrClient, mtrServer);

  TRALDTLSSession = class;

  { An OpenSSL context: one per client connection, one per broker listener.
    Holds the certificate, key and trust settings; channels are made from it }
  TRALTLSContext = class
  private
    FALPN: StringRAL;
    /// CA file whose names a server asks a client certificate of.
    FClientCAFile: StringRAL;
    FContext: Pointer;
    /// DTLS server: the secret the cookies of HelloVerifyRequest are signed with.
    FCookieSecret: TBytes;
    /// Whether the context is DTLS.
    FDatagram: boolean;
    /// The key exchange groups asked for, '' for the library's own.
    FGroups: StringRAL;
    FIgnoreUnexpectedEOF: boolean;
    /// The password of the private key.
    FKeyPassword: AnsiString;
    /// The lowest protocol version accepted.
    FMinVersion: TRALTLSVersion;
    /// The child contexts of AddCertificate, by server name.
    FNamed: TStringList;
    /// Guards FNamed.
    FNamedLock: TCriticalSection;
    /// The context a child belongs to.
    FParent: TRALTLSContext;
    { Children replaced by AddCertificate under a name already added: a
      handshake may still be using one, so they live until this context does }
    FRetired: TList;
    FRole: TRALTLSRole;
    FStrictServerName: boolean;
    /// DTLS server: the session DTLSListen reads ClientHellos with.
    FListener: TRALDTLSSession;
    /// The SSL_VERIFY_* flags.
    FVerifyMode: Integer;

    function GetALPN: StringRAL;
    /// The child context of AServerName, created when new (server only).
    function NewNamed(const AServerName: StringRAL): TRALTLSContext;
    procedure SetGroups(const AValue: StringRAL);
    procedure SetIgnoreUnexpectedEOF(AValue: boolean);
  public
    { A context for ARole; ADatagram makes it DTLS (over UDP, as MQTT-SN).
      Raises when OpenSSL cannot be loaded }
    constructor Create(ARole: TRALTLSRole; ADatagram: boolean = False);
    destructor Destroy; override;

    { Server: another identity on the same listener, handed to clients that ask
      for AServerName in SNI ('*.example.com' covers one level below it). The
      certificate of UseCertificateFiles/UseCertificatePEM stays the one for
      every other name. May be called while the listener runs }
    procedure AddCertificate(const AServerName, ACertFile, AKeyFile: StringRAL;
      const APassword: StringRAL = '');
    /// Server: as AddCertificate, from PEM text.
    procedure AddCertificatePEM(const AServerName, ACertPEM, AKeyPEM: StringRAL);
    /// Server: the context that answers AServerName in SNI; nil for the default.
    function ContextFor(const AServerName: StringRAL): TRALTLSContext;
    { DTLS server, the stateless door of RFC 6347 4.2.1: ADatagram came from
      APeer (its address and port as text). A ClientHello without a valid
      cookie for APeer is answered (AReply, a HelloVerifyRequest smaller than
      the ClientHello) and leaves nothing behind; one with it comes back as a
      session that goes on with the handshake (Feed(nil) answers it). nil for
      anything else. Not thread safe: one thread reads the port }
    function DTLSListen(const ADatagram: TBytes; const APeer: StringRAL;
      out AReply: TBytes): TRALDTLSSession;
    { Whether the OpenSSL loaded knows every group of AGroups (a colon separated
      list as SSL_CTX_set1_groups_list takes: 'X25519MLKEM768:X25519'). }
    class function GroupsAvailable(const AGroups: StringRAL): boolean;
    /// Trusts the CA certificates in AFile (PEM) besides the system's.
    procedure LoadCAFile(const AFile: StringRAL);
    /// Trusts the CA certificates of ACerts (PEM text), besides the others.
    procedure LoadCAPEM(const ACerts: StringRAL);
    /// Trusts the system's CA certificates (the Windows root store included).
    procedure LoadSystemCAs;
    { Server: ask the client for a certificate (mutual TLS); ARequire refuses
      the handshake without one. ACAFile is the CA the client certificates
      must come from }
    procedure RequestClientCertificate(ARequire: boolean; const ACAFile: StringRAL);
    /// Server: names given to AddCertificate, one per line.
    function ServerNames: StringRAL;
    /// Lowest version accepted.
    procedure SetMinVersion(AVersion: TRALTLSVersion);
    { Certificate (with its chain) and key, from files; APassword opens an
      encrypted key }
    procedure UseCertificateFiles(const ACertFile, AKeyFile, APassword: StringRAL);
    /// Certificate (with its chain) and key, from PEM text.
    procedure UseCertificatePEM(const ACertPEM, AKeyPEM: StringRAL);

    { ALPN: the client offers these protocols (comma separated); the server
      picks the first of its own it is offered, or none. A context made by
      AddCertificate answers with the ALPN of the one it was added to }
    property ALPN: StringRAL read GetALPN write FALPN;
    { The key exchange groups, in order of preference, as OpenSSL names them
      ('X25519MLKEM768:X25519:secp256r1'): the hybrid post-quantum ones need
      OpenSSL 3.5 or later. Empty keeps the library's list, which is the default
      of a library new enough to offer them. A group the loaded library does not
      know raises ERALTLSError when set, and the context keeps what it had. }
    property Groups: StringRAL read FGroups write SetGroups;
    /// The SSL_CTX.
    property Handle: Pointer read FContext;
    { An end of the connection without close_notify reads as a close either way;
      True (the default) also counts it as TLS ending cleanly, which is what
      OpenSSL 1.1.1 did and what protocols that frame their own messages want.
      False makes TRALTLSChannel.PeerClosedCleanly answer False for it on
      OpenSSL 3 too, for a peer whose data may end with the connection (the
      balancer's servers). Set before the channels are made }
    property IgnoreUnexpectedEOF: boolean read FIgnoreUnexpectedEOF
      write SetIgnoreUnexpectedEOF;
    /// Client or server.
    property Role: TRALTLSRole read FRole;
    { Server: refuse the handshake (alert unrecognized_name) when the client
      asks in SNI for a name no AddCertificate covers; False hands out the
      default certificate }
    property StrictServerName: boolean read FStrictServerName write FStrictServerName;
  end;

  { TLS over a socket channel. The client handshake waits with a deadline
    (Handshake); the server one advances a step per call (HandshakeStep), for
    the broker's event loop. After it, Read and Write never wait }
  TRALTLSChannel = class(TRALLayerChannel)
  private
    /// The context.
    FContext: TRALTLSContext;
    FDone: boolean;
    FSessionKey: StringRAL;
    /// The SSL object.
    FSSL: Pointer;
    /// What OpenSSL waits for: RALPollIn or RALPollOut.
    FWant: Word;

    { The result of a read or write: bytes, 0 for a close, RALSocketWouldBlock; raises
      for an error. }
    function CheckIO(ARes: Integer; const AWhat: string): IntegerRAL;
  protected
    /// The DER of the peer certificate, or empty.
    function PeerCertificateDER: TBytes;
  public
    { TLS over AInner (a socket channel, already connected), from AContext;
      the context is not owned }
    constructor Create(AInner: TRALChannel; AContext: TRALTLSContext;
      AOwnsInner: boolean = True);
    destructor Destroy; override;

    { Client, for an event loop: sets AServerName (SNI and the name checked, as
      Handshake does) and the session to resume; HandshakeStep then advances }
    procedure BeginHandshake(const AServerName: StringRAL);
    procedure Close; override;
    { Client handshake with AServerName in SNI and as the name the
      certificate must carry (an address literal is checked as such, without
      SNI), within ATimeout milliseconds }
    procedure Handshake(const AServerName: StringRAL; ATimeout: IntegerRAL);
    { One step of the handshake (the server's, or the client's after
      BeginHandshake): True when it finished; False when it needs the socket
      again (WantedEvents says for what). Raises when it failed }
    function HandshakeStep: boolean;
    function HasBuffered: boolean; override;
    { Whether the peer ended TLS with close_notify; after a read gave 0, False
      means the connection was cut (a FIN nobody can tell from a forged one).
      On OpenSSL 3 only under a context with IgnoreUnexpectedEOF off: with it
      on, OpenSSL takes a FIN for close_notify }
    function PeerClosedCleanly: boolean;
    { The server certificate as TRALClient describes it, with Trusted = the
      chain verified and the name matched, and Error saying why not }
    function PeerCertificate: TRALCertInfo;
    function Read(var ABuffer; ACount: IntegerRAL): IntegerRAL; override;
    /// The protocol ALPN settled on, or empty.
    function SelectedALPN: StringRAL;
    /// Server: the name the client asked for in SNI, or empty.
    function ServerName: StringRAL;
    /// The handshake resumed an earlier session instead of a full one.
    function SessionReused: boolean;
    { The key exchange group the handshake settled on ('X25519MLKEM768',
      'X25519'...), empty before the handshake ends or when the library cannot
      say. OpenSSL before 3.2 knows no names for the hybrids: a number then. }
    function NegotiatedGroup: StringRAL;
    /// The TLS version in use ('TLSv1.3').
    function VersionName: StringRAL;
    function WantedEvents: Word; override;
    function Write(const ABuffer; ACount: IntegerRAL): IntegerRAL; override;

    /// The handshake is over.
    property Done: boolean read FDone;
    { Client: key of RALTLSSessions under which the session of this connection
      is kept and an earlier one resumed (RALTLSSessionKey); empty resumes
      nothing. Set before Handshake }
    property SessionKey: StringRAL read FSessionKey write FSessionKey;
  end;

  { The client TLS sessions kept for resumption, by key: one process-wide
    instance, RALTLSSessions. A session arrives after the handshake (TLS 1.2)
    or with the first read after it (TLS 1.3 tickets); the oldest go first
    when MaxEntries is reached }
  TRALTLSSessionCache = class
  private
    /// The sessions by key.
    FItems: TStringList;
    /// Guards FItems.
    FLock: TCriticalSection;
    FMaxEntries: IntegerRAL;
  protected
    /// Sets on ASSL the session kept under AKey; False when there is none.
    function Apply(const AKey: StringRAL; ASSL: Pointer): boolean;
    { Keeps ASession (an SSL_SESSION, owned from now on) under AKey, replacing
      the one there }
    procedure Put(const AKey: StringRAL; ASession: Pointer);
  public
    constructor Create;
    destructor Destroy; override;

    /// Forgets every session.
    procedure Clear;
    /// Sessions kept.
    function Count: IntegerRAL;
    /// Forgets the session of AKey.
    procedure Remove(const AKey: StringRAL);

    /// Most sessions kept (256).
    property MaxEntries: IntegerRAL read FMaxEntries write FMaxEntries;
  end;

  /// What RALTLSPeekClientHello found in the bytes it was given.
  TRALTLSPeekResult = (
    /// A TLS ClientHello so far, not whole yet: read more and ask again.
    tprNeedMore,
    /// A whole ClientHello.
    tprFound,
    /// Not the start of a TLS handshake.
    tprNotTLS);

  /// What a ClientHello asks for.
  TRALTLSClientHello = record
    /// The host name of SNI; empty when the client sent none.
    ServerName: StringRAL;
    /// ALPN protocols offered, separated by commas.
    ALPN: StringRAL;
    /// legacy_version of the ClientHello ($0303 for TLS 1.2 and 1.3).
    Version: Word;
  end;

  /// One application datagram that came out of a DTLS session.
  TRALDTLSPlain = class
  public
    /// The packet, decrypted.
    Data: TBytes;
  end;

  { DTLS (over UDP, as MQTT-SN) on memory: datagrams go in by Feed and come out by
    TakeOutput, so the caller keeps its socket and many sessions can share one
    (a gateway answers every client on a single UDP port). A flight of the
    handshake leaves as one datagram, its records joined, which DTLS allows }
  TRALDTLSSession = class
  private
    /// The context.
    FContext: TRALTLSContext;
    FDone: boolean;
    /// The address of the peer, which its cookie is bound to (server).
    FPeer: StringRAL;
    /// The memory BIO the datagrams received go into.
    FRead: Pointer;
    /// Whether this end is the server.
    FServer: boolean;
    /// The SSL object.
    FSSL: Pointer;
    /// The memory BIO the datagrams to send come from.
    FWrite: Pointer;

    /// Advances the handshake.
    procedure Step;
  public
    { A session of AContext (made with ADatagram); AServer answers a client's
      handshake, otherwise the session starts one for AServerName. APeer, on a
      server, is the client's address and port as text: the cookie of its
      HelloVerifyRequest is bound to it (TRALTLSContext.DTLSListen sets it) }
    constructor Create(AContext: TRALTLSContext; AServer: boolean;
      const AServerName: StringRAL = ''; const APeer: StringRAL = '');
    destructor Destroy; override;

    { Takes a datagram from the peer: handshake records advance the handshake,
      application records come back in APlain (one datagram of the protocol each) }
    procedure Feed(const ADatagram: TBytes; APlain: TList);
    /// The peer's certificate, as for TLS.
    function PeerCertificate: TRALCertInfo;
    /// The datagram for one packet of the application, encrypted.
    function Seal(const APlain: TBytes): TBytes;
    /// What is waiting to go to the peer (handshake, alerts); nil when nothing.
    function TakeOutput: TBytes;
    { Lets DTLS resend a handshake flight that got no answer (call it now and
      then while not Done) }
    procedure Tick;

    /// The handshake is over.
    property Done: boolean read FDone;
  end;

  { TLS over a byte stream the caller owns, with no socket: what arrives from
    the network goes in by Feed, what must be sent comes out of TakeOutput, the
    plain text is read with Read and written with Write. Nothing here waits or
    creates a thread, so an engine with its own event loop (IOCP, epoll), the
    TLS terminator and QUIC's transport share one TLS. Not thread safe: one
    thread at a time per session }
  TRALTLSSession = class
  private
    FClosed: boolean;
    FContext: TRALTLSContext;
    FDone: boolean;
    FPlain: TBytes;
    FPlainPos: Integer;
    FPlainLen: Integer;
    FRead: Pointer;
    FServer: boolean;
    FSSL: Pointer;
    FWrite: Pointer;

    procedure Pull;
    procedure Step;
  public
    { A session of AContext (a stream context, not DTLS); AServer answers a
      client's handshake, otherwise the session starts one for AServerName
      (SNI and the name the certificate must carry; an address literal is
      checked as such, without SNI) }
    constructor Create(AContext: TRALTLSContext; AServer: boolean;
      const AServerName: StringRAL = '');
    destructor Destroy; override;

    /// Plain bytes ready for Read.
    function Available: IntegerRAL;
    { Takes ACount bytes from the peer: the handshake advances, application
      data becomes readable. Raises ERALTLSError when TLS failed }
    procedure Feed(const AData; ACount: IntegerRAL);
    { The key exchange group the handshake settled on, empty before it ends }
    function NegotiatedGroup: StringRAL;
    /// The peer's certificate, as for TLSChannel.
    function PeerCertificate: TRALCertInfo;
    { Moves up to ACount plain bytes into ABuffer; 0 when none is ready (see
      Closed) }
    function Read(var ABuffer; ACount: IntegerRAL): IntegerRAL;
    /// The protocol ALPN settled on, or empty.
    function SelectedALPN: StringRAL;
    /// Server: the name the client asked for in SNI, or empty.
    function ServerName: StringRAL;
    /// The handshake resumed an earlier session.
    function SessionReused: boolean;
    { Starts the close: the close_notify is in TakeOutput afterwards }
    procedure Shutdown;
    { What waits to go to the peer (handshake, alerts, encrypted data); nil
      when nothing }
    function TakeOutput: TBytes;
    /// The TLS version in use ('TLSv1.3').
    function VersionName: StringRAL;
    { Encrypts ACount plain bytes (the cipher text is in TakeOutput); returns
      ACount, or 0 while the handshake is not over }
    function Write(const ABuffer; ACount: IntegerRAL): IntegerRAL;

    /// The peer ended TLS (close_notify).
    property Closed: boolean read FClosed;
    /// The handshake is over.
    property Done: boolean read FDone;
  end;

  /// Decides on a server certificate, with the same signature as TRALClient's event.
  TRALTLSOnValidateCert = TRALOnValidateCert;

{ The certificate rule of TRALClient: AEvent decides when assigned; else a pin
  of ASSL.Pins that applies to AHost:APort must match; else ACert.Trusted
  (svNever: anything). Fills the Host and Port of the certificate }
function RALTLSAcceptCertificate(ASender: TObject; ASSL: TRALClientSSL;
  AEvent: TRALOnValidateCert; var ACert: TRALCertInfo; const AHost: StringRAL;
  APort: IntegerRAL): boolean;
/// True when OpenSSL's libssl and libcrypto can be loaded here.
function RALTLSAvailable: boolean;
{ Reads the ClientHello at the start of ACount bytes of AData (what arrived on
  a connection, or a peek at it) without OpenSSL: the server name asked in
  SNI and the ALPN offered, so a proxy can route TLS it never opens }
function RALTLSPeekClientHello(const AData; ACount: IntegerRAL;
  out AHello: TRALTLSClientHello): TRALTLSPeekResult;
{ Peeks at what waits on ASocket (nothing is consumed: the TLS handshake
  goes on intact) until a whole ClientHello is there or ATimeout milliseconds
  pass; AServerName is the SNI name, empty when there is none. tprNeedMore
  means the time ran out }
function RALTLSPeekServerName(ASocket: TRALSocket; ATimeout: IntegerRAL;
  out AServerName: StringRAL): TRALTLSPeekResult;
/// The client TLS sessions kept for resumption, for the whole process.
function RALTLSSessions: TRALTLSSessionCache;
{ The key of a session in RALTLSSessions: the name checked (SNI), the host
  and port connected to and the client certificate presented, so a session
  is resumed only for the same server and the same identity }
function RALTLSSessionKey(const AServerName, AHost: StringRAL; APort: IntegerRAL;
  const AIdentity: StringRAL = ''): StringRAL;
/// Name and version of the OpenSSL loaded, or why it could not be.
function RALTLSLibraryInfo: StringRAL;

implementation

uses
  {$IF Defined(POSIX) and not Defined(FPC)}
  Posix.Base,
  {$IFEND}
  RALSHA2_32, RALNetwork, RALDynLibs, RALTools;

const
  /// OpenSSL SSL_ERROR_NONE.
  SSL_ERROR_NONE = 0;
  /// OpenSSL SSL_ERROR_SSL.
  SSL_ERROR_SSL = 1;
  /// OpenSSL SSL_ERROR_WANT_READ.
  SSL_ERROR_WANT_READ = 2;
  /// OpenSSL SSL_ERROR_WANT_WRITE.
  SSL_ERROR_WANT_WRITE = 3;
  /// OpenSSL SSL_ERROR_SYSCALL.
  SSL_ERROR_SYSCALL = 5;
  /// OpenSSL SSL_ERROR_ZERO_RETURN.
  SSL_ERROR_ZERO_RETURN = 6;
  /// OpenSSL SSL_VERIFY_NONE.
  SSL_VERIFY_NONE = 0;
  /// OpenSSL SSL_VERIFY_PEER.
  SSL_VERIFY_PEER = 1;
  /// OpenSSL SSL_VERIFY_FAIL_IF_NO_PEER_CERT.
  SSL_VERIFY_FAIL_IF_NO_PEER_CERT = 2;
  /// OpenSSL SSL_FILETYPE_PEM.
  SSL_FILETYPE_PEM = 1;
  /// OpenSSL SSL_CTRL_SET_TLSEXT_HOSTNAME.
  SSL_CTRL_SET_TLSEXT_HOSTNAME = 55;
  /// OpenSSL SSL_CTRL_SET_MIN_PROTO_VERSION.
  SSL_CTRL_SET_MIN_PROTO_VERSION = 123;
  /// OpenSSL SSL_CTRL_SET_GROUPS_LIST.
  SSL_CTRL_SET_GROUPS_LIST = 92;
  /// OpenSSL SSL_CTRL_GET_NEGOTIATED_GROUP.
  SSL_CTRL_GET_NEGOTIATED_GROUP = 134;
  /// OpenSSL SSL_CTRL_MODE.
  SSL_CTRL_MODE = 33;
  /// OpenSSL SSL_MODE_ACCEPT_MOVING_WRITE_BUFFER.
  SSL_MODE_ACCEPT_MOVING_WRITE_BUFFER = $2;
  /// OpenSSL TLSEXT_NAMETYPE_host_name.
  TLSEXT_NAMETYPE_host_name = 0;
  /// OpenSSL SSL_TLSEXT_ERR_OK.
  SSL_TLSEXT_ERR_OK = 0;
  /// OpenSSL SSL_TLSEXT_ERR_ALERT_FATAL.
  SSL_TLSEXT_ERR_ALERT_FATAL = 2;
  /// OpenSSL SSL_TLSEXT_ERR_NOACK.
  SSL_TLSEXT_ERR_NOACK = 3;
  /// OpenSSL SSL_AD_UNRECOGNIZED_NAME.
  SSL_AD_UNRECOGNIZED_NAME = 112;
  /// OpenSSL SSL_CTRL_SET_TLSEXT_SERVERNAME_CB.
  SSL_CTRL_SET_TLSEXT_SERVERNAME_CB = 53;
  /// OpenSSL SSL_CTRL_SET_TLSEXT_SERVERNAME_ARG.
  SSL_CTRL_SET_TLSEXT_SERVERNAME_ARG = 54;
  /// OpenSSL SSL_CTRL_SET_SESS_CACHE_MODE.
  SSL_CTRL_SET_SESS_CACHE_MODE = 44;
  /// OpenSSL SSL_SESS_CACHE_CLIENT.
  SSL_SESS_CACHE_CLIENT = $0001;
  /// OpenSSL SSL_SESS_CACHE_NO_INTERNAL_STORE.
  SSL_SESS_CACHE_NO_INTERNAL_STORE = $0200;
  /// OpenSSL SSL_OP_IGNORE_UNEXPECTED_EOF.
  SSL_OP_IGNORE_UNEXPECTED_EOF = $80;
  /// OpenSSL SSL_OP_COOKIE_EXCHANGE.
  SSL_OP_COOKIE_EXCHANGE = $2000;
  /// OpenSSL TLS1_2_VERSION.
  TLS1_2_VERSION = $0303;
  /// OpenSSL TLS1_3_VERSION.
  TLS1_3_VERSION = $0304;
  /// OpenSSL DTLS1_2_VERSION.
  DTLS1_2_VERSION = $FEFD;
  /// OpenSSL BIO_NOCLOSE.
  BIO_NOCLOSE = 0;
  /// OpenSSL X509_V_OK.
  X509_V_OK = 0;

type
  { one shared library found among candidate names: the first one that loads
    wins and binds its symbols. A missing symbol stays nil, so the caller
    decides which ones it cannot live without. }
  TRALTLSLibrary = class
  private
    /// The file names tried, in order.
    FCandidates: TStringList;
    /// The library loaded.
    FLibrary: IRALDynLibs;
    FLibraryName: string;
    /// The entry points bound, cleared on unload.
    FProcs: TList;

    function GetLibraryHandle: NativeUInt;
  protected
    /// Adds a file name to try.
    procedure AddLibrary(const AName: string);
    /// Loads the first candidate that loads, then binds the entry points.
    procedure LoadLibrary;
    /// Binds AName to AProc; nil when the library lacks it.
    procedure LoadProc(var AProc: Pointer; AName: PAnsiChar);
    /// Binds the entry points of the library.
    procedure LoadProcs; virtual; abstract;
  public
    constructor Create; virtual;
    destructor Destroy; override;

    /// Handle of the library loaded.
    property LibraryHandle: NativeUInt read GetLibraryHandle;
    /// The file loaded.
    property LibraryName: string read FLibraryName;
  end;

  /// The two libraries; libcrypto first, libssl needs it.
  TRALTLSCryptoLib = class(TRALTLSLibrary)
  protected
    procedure LoadProcs; override;
  public
    constructor Create; override;
  end;

  /// libssl, loaded after libcrypto.
  TRALTLSSSLLib = class(TRALTLSLibrary)
  protected
    procedure LoadProcs; override;
  public
    constructor Create; override;
  end;

var
  /// Guards loading the libraries.
  GLock: TCriticalSection;
  /// libcrypto, once loaded.
  GCrypto: TRALTLSCryptoLib;
  /// libssl, once loaded.
  GSSL: TRALTLSSSLLib;
  /// Whether both libraries are loaded.
  GLoaded: boolean;
  /// Why the last load failed.
  GLoadError: string;
  /// The client sessions kept for resumption, process-wide.
  GSessions: TRALTLSSessionCache;

  /// Libssl.
  OPENSSL_init_ssl: function(opts: UInt64; settings: Pointer): Integer; cdecl;
  /// OpenSSL TLS_client_method.
  TLS_client_method: function: Pointer; cdecl;
  /// OpenSSL TLS_server_method.
  TLS_server_method: function: Pointer; cdecl;
  /// OpenSSL DTLS_client_method.
  DTLS_client_method: function: Pointer; cdecl;
  /// OpenSSL DTLS_server_method.
  DTLS_server_method: function: Pointer; cdecl;
  /// OpenSSL SSL_CTX_new.
  SSL_CTX_new: function(meth: Pointer): Pointer; cdecl;
  /// OpenSSL SSL_CTX_free.
  SSL_CTX_free: procedure(ctx: Pointer); cdecl;
  /// OpenSSL SSL_CTX_ctrl.
  SSL_CTX_ctrl: function(ctx: Pointer; cmd: Integer; larg: NativeInt; parg: Pointer): NativeInt; cdecl;
  /// OpenSSL SSL_CTX_set_verify.
  SSL_CTX_set_verify: procedure(ctx: Pointer; mode: Integer; cb: Pointer); cdecl;
  /// OpenSSL SSL_CTX_load_verify_locations.
  SSL_CTX_load_verify_locations: function(ctx: Pointer; CAfile, CApath: PAnsiChar): Integer; cdecl;
  /// OpenSSL SSL_CTX_set_default_verify_paths.
  SSL_CTX_set_default_verify_paths: function(ctx: Pointer): Integer; cdecl;
  /// OpenSSL SSL_CTX_use_certificate_chain_file.
  SSL_CTX_use_certificate_chain_file: function(ctx: Pointer; f: PAnsiChar): Integer; cdecl;
  /// OpenSSL SSL_CTX_use_PrivateKey_file.
  SSL_CTX_use_PrivateKey_file: function(ctx: Pointer; f: PAnsiChar; typ: Integer): Integer; cdecl;
  /// OpenSSL SSL_CTX_use_certificate.
  SSL_CTX_use_certificate: function(ctx: Pointer; x: Pointer): Integer; cdecl;
  /// OpenSSL SSL_CTX_use_PrivateKey.
  SSL_CTX_use_PrivateKey: function(ctx: Pointer; pkey: Pointer): Integer; cdecl;
  /// OpenSSL SSL_CTX_check_private_key.
  SSL_CTX_check_private_key: function(ctx: Pointer): Integer; cdecl;
  /// OpenSSL SSL_CTX_set_default_passwd_cb.
  SSL_CTX_set_default_passwd_cb: procedure(ctx: Pointer; cb: Pointer); cdecl;
  /// OpenSSL SSL_CTX_set_default_passwd_cb_userdata.
  SSL_CTX_set_default_passwd_cb_userdata: procedure(ctx: Pointer; u: Pointer); cdecl;
  /// OpenSSL SSL_CTX_set_alpn_protos.
  SSL_CTX_set_alpn_protos: function(ctx: Pointer; protos: PByte; len: Cardinal): Integer; cdecl;
  /// OpenSSL SSL_CTX_set_alpn_select_cb.
  SSL_CTX_set_alpn_select_cb: procedure(ctx: Pointer; cb: Pointer; arg: Pointer); cdecl;
  /// OpenSSL SSL_CTX_get_cert_store.
  SSL_CTX_get_cert_store: function(ctx: Pointer): Pointer; cdecl;
  /// OpenSSL SSL_CTX_set_client_CA_list.
  SSL_CTX_set_client_CA_list: procedure(ctx: Pointer; list: Pointer); cdecl;
  /// OpenSSL SSL_load_client_CA_file.
  SSL_load_client_CA_file: function(f: PAnsiChar): Pointer; cdecl;
  /// OpenSSL SSL_new.
  SSL_new: function(ctx: Pointer): Pointer; cdecl;
  /// OpenSSL SSL_free.
  SSL_free: procedure(ssl: Pointer); cdecl;
  /// OpenSSL SSL_set_fd.
  SSL_set_fd: function(ssl: Pointer; fd: Integer): Integer; cdecl;
  /// OpenSSL SSL_set_bio.
  SSL_set_bio: procedure(ssl, rbio, wbio: Pointer); cdecl;
  /// OpenSSL SSL_connect.
  SSL_connect: function(ssl: Pointer): Integer; cdecl;
  /// OpenSSL SSL_accept.
  SSL_accept: function(ssl: Pointer): Integer; cdecl;
  /// OpenSSL SSL_read.
  SSL_read: function(ssl: Pointer; buf: Pointer; num: Integer): Integer; cdecl;
  /// OpenSSL SSL_write.
  SSL_write: function(ssl: Pointer; const buf: Pointer; num: Integer): Integer; cdecl;
  /// OpenSSL SSL_get_error.
  SSL_get_error: function(ssl: Pointer; ret: Integer): Integer; cdecl;
  /// OpenSSL SSL_shutdown.
  SSL_shutdown: function(ssl: Pointer): Integer; cdecl;
  /// OpenSSL SSL_pending.
  SSL_pending: function(ssl: Pointer): Integer; cdecl;
  /// OpenSSL SSL_get_shutdown.
  SSL_get_shutdown: function(ssl: Pointer): Integer; cdecl;
  /// OpenSSL SSL_ctrl.
  SSL_ctrl: function(ssl: Pointer; cmd: Integer; larg: NativeInt; parg: Pointer): NativeInt; cdecl;
  /// OpenSSL SSL_set1_host.
  SSL_set1_host: function(ssl: Pointer; hostname: PAnsiChar): Integer; cdecl;
  /// OpenSSL SSL_get0_param.
  SSL_get0_param: function(ssl: Pointer): Pointer; cdecl;
  /// OpenSSL SSL_get_verify_result.
  SSL_get_verify_result: function(ssl: Pointer): NativeInt; cdecl;
  /// OpenSSL SSL_get_peer_certificate.
  SSL_get_peer_certificate: function(ssl: Pointer): Pointer; cdecl;
  /// OpenSSL SSL_get1_peer_certificate.
  SSL_get1_peer_certificate: function(ssl: Pointer): Pointer; cdecl;
  /// OpenSSL SSL_get0_alpn_selected.
  SSL_get0_alpn_selected: procedure(ssl: Pointer; out data: PByte; out len: Cardinal); cdecl;
  /// OpenSSL SSL_get_version.
  SSL_get_version: function(ssl: Pointer): PAnsiChar; cdecl;
  /// OpenSSL SSL_group_to_name (3.2 and later; nil before).
  SSL_group_to_name: function(ssl: Pointer; id: Integer): PAnsiChar; cdecl;
  /// OpenSSL SSL_set_alpn_protos.
  SSL_set_alpn_protos: function(ssl: Pointer; protos: PByte; len: Cardinal): Integer; cdecl;
  /// OpenSSL SSL_set_connect_state.
  SSL_set_connect_state: procedure(ssl: Pointer); cdecl;
  /// OpenSSL SSL_set_accept_state.
  SSL_set_accept_state: procedure(ssl: Pointer); cdecl;
  /// OpenSSL SSL_do_handshake.
  SSL_do_handshake: function(ssl: Pointer): Integer; cdecl;
  /// OpenSSL SSL_CTX_callback_ctrl.
  SSL_CTX_callback_ctrl: function(ctx: Pointer; cmd: Integer; fp: Pointer): NativeInt; cdecl;
  /// OpenSSL SSL_CTX_sess_set_new_cb.
  SSL_CTX_sess_set_new_cb: procedure(ctx: Pointer; cb: Pointer); cdecl;
  /// OpenSSL SSL_get_servername.
  SSL_get_servername: function(ssl: Pointer; typ: Integer): PAnsiChar; cdecl;
  /// OpenSSL SSL_set_SSL_CTX.
  SSL_set_SSL_CTX: function(ssl, ctx: Pointer): Pointer; cdecl;
  /// OpenSSL SSL_set_session.
  SSL_set_session: function(ssl, session: Pointer): Integer; cdecl;
  /// OpenSSL SSL_SESSION_free.
  SSL_SESSION_free: procedure(session: Pointer); cdecl;
  /// OpenSSL SSL_SESSION_is_resumable.
  SSL_SESSION_is_resumable: function(session: Pointer): Integer; cdecl;
  /// OpenSSL SSL_session_reused.
  SSL_session_reused: function(ssl: Pointer): Integer; cdecl;
  /// OpenSSL SSL_set_ex_data.
  SSL_set_ex_data: function(ssl: Pointer; idx: Integer; data: Pointer): Integer; cdecl;
  /// OpenSSL SSL_get_ex_data.
  SSL_get_ex_data: function(ssl: Pointer; idx: Integer): Pointer; cdecl;
  /// OpenSSL SSL_CTX_set_options.
  SSL_CTX_set_options: function(ctx: Pointer; op: UInt64): UInt64; cdecl;
  /// OpenSSL SSL_CTX_clear_options (the 3.0 signature; called only there).
  SSL_CTX_clear_options: function(ctx: Pointer; op: UInt64): UInt64; cdecl;
  /// OpenSSL SSL_CTX_set_cookie_generate_cb.
  SSL_CTX_set_cookie_generate_cb: procedure(ctx: Pointer; cb: Pointer); cdecl;
  /// OpenSSL SSL_CTX_set_cookie_verify_cb.
  SSL_CTX_set_cookie_verify_cb: procedure(ctx: Pointer; cb: Pointer); cdecl;
  /// OpenSSL DTLSv1_listen.
  DTLSv1_listen: function(ssl: Pointer; client: Pointer): Integer; cdecl;

  /// Libcrypto.
  OpenSSL_version: function(t: Integer): PAnsiChar; cdecl;
  /// OpenSSL OPENSSL_version_major.
  OPENSSL_version_major: function: Cardinal; cdecl;
  /// OpenSSL X509_free.
  X509_free: procedure(x: Pointer); cdecl;
  /// OpenSSL i2d_X509.
  i2d_X509: function(x: Pointer; out_: PPointer): Integer; cdecl;
  /// OpenSSL d2i_X509.
  d2i_X509: function(px: PPointer; in_: PPointer; len: Integer): Pointer; cdecl;
  /// OpenSSL X509_get_subject_name.
  X509_get_subject_name: function(x: Pointer): Pointer; cdecl;
  /// OpenSSL X509_get_issuer_name.
  X509_get_issuer_name: function(x: Pointer): Pointer; cdecl;
  /// OpenSSL X509_NAME_oneline.
  X509_NAME_oneline: function(a: Pointer; buf: PAnsiChar; size: Integer): PAnsiChar; cdecl;
  /// OpenSSL X509_get_serialNumber.
  X509_get_serialNumber: function(x: Pointer): Pointer; cdecl;
  /// OpenSSL ASN1_INTEGER_to_BN.
  ASN1_INTEGER_to_BN: function(ai: Pointer; bn: Pointer): Pointer; cdecl;
  /// OpenSSL BN_bn2hex.
  BN_bn2hex: function(a: Pointer): PAnsiChar; cdecl;
  /// OpenSSL BN_free.
  BN_free: procedure(a: Pointer); cdecl;
  /// OpenSSL CRYPTO_free.
  CRYPTO_free: procedure(p: Pointer; f: PAnsiChar; line: Integer); cdecl;
  /// OpenSSL X509_get0_notBefore.
  X509_get0_notBefore: function(x: Pointer): Pointer; cdecl;
  /// OpenSSL X509_get0_notAfter.
  X509_get0_notAfter: function(x: Pointer): Pointer; cdecl;
  /// OpenSSL ASN1_TIME_to_tm.
  ASN1_TIME_to_tm: function(s: Pointer; tm: Pointer): Integer; cdecl;
  /// OpenSSL X509_verify_cert_error_string.
  X509_verify_cert_error_string: function(n: NativeInt): PAnsiChar; cdecl;
  /// OpenSSL X509_STORE_add_cert.
  X509_STORE_add_cert: function(store, x: Pointer): Integer; cdecl;
  /// OpenSSL X509_VERIFY_PARAM_set1_ip_asc.
  X509_VERIFY_PARAM_set1_ip_asc: function(param: Pointer; ipasc: PAnsiChar): Integer; cdecl;
  /// OpenSSL BIO_new_mem_buf.
  BIO_new_mem_buf: function(buf: Pointer; len: Integer): Pointer; cdecl;
  /// OpenSSL BIO_new_dgram.
  BIO_new_dgram: function(fd, close_flag: Integer): Pointer; cdecl;
  /// OpenSSL BIO_new.
  BIO_new: function(typ: Pointer): Pointer; cdecl;
  /// OpenSSL BIO_s_mem.
  BIO_s_mem: function: Pointer; cdecl;
  /// OpenSSL BIO_read.
  BIO_read: function(b: Pointer; data: Pointer; dlen: Integer): Integer; cdecl;
  /// OpenSSL BIO_write.
  BIO_write: function(b: Pointer; const data: Pointer; dlen: Integer): Integer; cdecl;
  /// OpenSSL BIO_ctrl.
  BIO_ctrl: function(b: Pointer; cmd: Integer; larg: NativeInt; parg: Pointer): NativeInt; cdecl;
  /// OpenSSL BIO_free.
  BIO_free: function(bio: Pointer): Integer; cdecl;
  /// OpenSSL PEM_read_bio_X509.
  PEM_read_bio_X509: function(bp: Pointer; x: PPointer; cb, u: Pointer): Pointer; cdecl;
  /// OpenSSL PEM_read_bio_PrivateKey.
  PEM_read_bio_PrivateKey: function(bp: Pointer; x: PPointer; cb, u: Pointer): Pointer; cdecl;
  /// OpenSSL EVP_PKEY_free.
  EVP_PKEY_free: procedure(pkey: Pointer); cdecl;
  /// OpenSSL ERR_get_error.
  ERR_get_error: function: Cardinal; cdecl;
  /// OpenSSL ERR_peek_error.
  ERR_peek_error: function: Cardinal; cdecl;
  /// OpenSSL ERR_error_string_n.
  ERR_error_string_n: procedure(e: Cardinal; buf: PAnsiChar; len: NativeUInt); cdecl;
  /// OpenSSL ERR_clear_error.
  ERR_clear_error: procedure; cdecl;
  /// OpenSSL BIO_ADDR_new.
  BIO_ADDR_new: function: Pointer; cdecl;
  /// OpenSSL BIO_ADDR_free.
  BIO_ADDR_free: procedure(ap: Pointer); cdecl;

{$IFDEF RALWindows}
const
  /// The Windows certificate library.
  cCrypt32 = 'crypt32.dll';

type
  /// Pointer to a TCertContext.
  PCertContext = ^TCertContext;
  /// CERT_CONTEXT (Windows).
  TCertContext = record
    /// The encoding.
    dwCertEncodingType: Cardinal;
    /// The DER.
    pbCertEncoded: PByte;
    /// Bytes of the DER.
    cbCertEncoded: Cardinal;
    /// The parsed certificate.
    pCertInfo: Pointer;
    /// The store it came from.
    hCertStore: Pointer;
  end;

/// The Windows CertOpenSystemStoreW.
function CertOpenSystemStoreW(hProv: NativeUInt; szSubsystemProtocol: PWideChar): Pointer; stdcall;
  external cCrypt32 name 'CertOpenSystemStoreW';
/// The Windows CertEnumCertificatesInStore.
function CertEnumCertificatesInStore(hCertStore: Pointer; pPrevCertContext: PCertContext): PCertContext; stdcall;
  external cCrypt32 name 'CertEnumCertificatesInStore';
/// The Windows CertCloseStore.
function CertCloseStore(hCertStore: Pointer; dwFlags: Cardinal): LongBool; stdcall;
  external cCrypt32 name 'CertCloseStore';
{$ENDIF}

{ TRALTLSLibrary }

constructor TRALTLSLibrary.Create;
begin
  inherited Create;
  FCandidates := TStringList.Create;
  FProcs := TList.Create;
end;

destructor TRALTLSLibrary.Destroy;
var
  vInt: IntegerRAL;
begin
  { nothing may call into the library once it is unloaded }
  for vInt := 0 to Pred(FProcs.Count) do
    PPointer(FProcs.Items[vInt])^ := nil;
  FLibrary := nil;
  FreeAndNil(FProcs);
  FreeAndNil(FCandidates);
  inherited Destroy;
end;

procedure TRALTLSLibrary.AddLibrary(const AName: string);
begin
  FCandidates.Add(AName);
end;

function TRALTLSLibrary.GetLibraryHandle: NativeUInt;
begin
  if FLibrary <> nil then
    Result := FLibrary.Handle
  else
    Result := 0;
end;

procedure TRALTLSLibrary.LoadLibrary;
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to Pred(FCandidates.Count) do
  begin
    try
      FLibrary := TRALDynLibs.Create(FCandidates.Strings[vInt]);
    except
      { not this name (absent or another architecture): try the next one }
      FLibrary := nil;
    end;
    if FLibrary <> nil then
    begin
      FLibraryName := FCandidates.Strings[vInt];
      LoadProcs;
      Break;
    end;
  end;
end;

procedure TRALTLSLibrary.LoadProc(var AProc: Pointer; AName: PAnsiChar);
begin
  FLibrary.TryBind(AProc, AnsiString(AName));
  FProcs.Add(@AProc);
end;

{ TRALTLSCryptoLib }

constructor TRALTLSCryptoLib.Create;
begin
  inherited Create;
  {$IFDEF RALWindows}
    {$IFDEF CPU64}
    AddLibrary('libcrypto-3-x64.dll');
    AddLibrary('libcrypto-1_1-x64.dll');
    {$ELSE}
    AddLibrary('libcrypto-3.dll');
    AddLibrary('libcrypto-1_1.dll');
    {$ENDIF}
  {$ELSE}
    {$IF Defined(DARWIN) or Defined(MACOS) or Defined(IOS)}
    AddLibrary('libcrypto.3.dylib');
    AddLibrary('libcrypto.1.1.dylib');
    AddLibrary('libcrypto.dylib');
    {$ELSE}
    AddLibrary('libcrypto.so.3');
    AddLibrary('libcrypto.so.1.1');
    AddLibrary('libcrypto.so');
    {$IFEND}
  {$ENDIF}
  LoadLibrary;
end;

procedure TRALTLSCryptoLib.LoadProcs;
begin
  LoadProc(@OpenSSL_version, 'OpenSSL_version');
  LoadProc(@OPENSSL_version_major, 'OPENSSL_version_major');
  LoadProc(@X509_free, 'X509_free');
  LoadProc(@i2d_X509, 'i2d_X509');
  LoadProc(@d2i_X509, 'd2i_X509');
  LoadProc(@X509_get_subject_name, 'X509_get_subject_name');
  LoadProc(@X509_get_issuer_name, 'X509_get_issuer_name');
  LoadProc(@X509_NAME_oneline, 'X509_NAME_oneline');
  LoadProc(@X509_get_serialNumber, 'X509_get_serialNumber');
  LoadProc(@ASN1_INTEGER_to_BN, 'ASN1_INTEGER_to_BN');
  LoadProc(@BN_bn2hex, 'BN_bn2hex');
  LoadProc(@BN_free, 'BN_free');
  LoadProc(@CRYPTO_free, 'CRYPTO_free');
  LoadProc(@X509_get0_notBefore, 'X509_get0_notBefore');
  LoadProc(@X509_get0_notAfter, 'X509_get0_notAfter');
  LoadProc(@ASN1_TIME_to_tm, 'ASN1_TIME_to_tm');
  LoadProc(@X509_verify_cert_error_string, 'X509_verify_cert_error_string');
  LoadProc(@X509_STORE_add_cert, 'X509_STORE_add_cert');
  LoadProc(@X509_VERIFY_PARAM_set1_ip_asc, 'X509_VERIFY_PARAM_set1_ip_asc');
  LoadProc(@BIO_new_mem_buf, 'BIO_new_mem_buf');
  LoadProc(@BIO_new_dgram, 'BIO_new_dgram');
  LoadProc(@BIO_new, 'BIO_new');
  LoadProc(@BIO_s_mem, 'BIO_s_mem');
  LoadProc(@BIO_read, 'BIO_read');
  LoadProc(@BIO_write, 'BIO_write');
  LoadProc(@BIO_ctrl, 'BIO_ctrl');
  LoadProc(@BIO_free, 'BIO_free');
  LoadProc(@PEM_read_bio_X509, 'PEM_read_bio_X509');
  LoadProc(@PEM_read_bio_PrivateKey, 'PEM_read_bio_PrivateKey');
  LoadProc(@EVP_PKEY_free, 'EVP_PKEY_free');
  LoadProc(@ERR_get_error, 'ERR_get_error');
  LoadProc(@ERR_peek_error, 'ERR_peek_error');
  LoadProc(@ERR_error_string_n, 'ERR_error_string_n');
  LoadProc(@ERR_clear_error, 'ERR_clear_error');
  LoadProc(@BIO_ADDR_new, 'BIO_ADDR_new');
  LoadProc(@BIO_ADDR_free, 'BIO_ADDR_free');
end;

{ TRALTLSSSLLib }

constructor TRALTLSSSLLib.Create;
begin
  inherited Create;
  {$IFDEF RALWindows}
    {$IFDEF CPU64}
    AddLibrary('libssl-3-x64.dll');
    AddLibrary('libssl-1_1-x64.dll');
    {$ELSE}
    AddLibrary('libssl-3.dll');
    AddLibrary('libssl-1_1.dll');
    {$ENDIF}
  {$ELSE}
    {$IF Defined(DARWIN) or Defined(MACOS) or Defined(IOS)}
    AddLibrary('libssl.3.dylib');
    AddLibrary('libssl.1.1.dylib');
    AddLibrary('libssl.dylib');
    {$ELSE}
    AddLibrary('libssl.so.3');
    AddLibrary('libssl.so.1.1');
    AddLibrary('libssl.so');
    {$IFEND}
  {$ENDIF}
  LoadLibrary;
end;

procedure TRALTLSSSLLib.LoadProcs;
begin
  LoadProc(@OPENSSL_init_ssl, 'OPENSSL_init_ssl');
  LoadProc(@TLS_client_method, 'TLS_client_method');
  LoadProc(@TLS_server_method, 'TLS_server_method');
  LoadProc(@DTLS_client_method, 'DTLS_client_method');
  LoadProc(@DTLS_server_method, 'DTLS_server_method');
  LoadProc(@SSL_CTX_new, 'SSL_CTX_new');
  LoadProc(@SSL_CTX_free, 'SSL_CTX_free');
  LoadProc(@SSL_CTX_ctrl, 'SSL_CTX_ctrl');
  LoadProc(@SSL_CTX_set_verify, 'SSL_CTX_set_verify');
  LoadProc(@SSL_CTX_load_verify_locations, 'SSL_CTX_load_verify_locations');
  LoadProc(@SSL_CTX_set_default_verify_paths, 'SSL_CTX_set_default_verify_paths');
  LoadProc(@SSL_CTX_use_certificate_chain_file, 'SSL_CTX_use_certificate_chain_file');
  LoadProc(@SSL_CTX_use_PrivateKey_file, 'SSL_CTX_use_PrivateKey_file');
  LoadProc(@SSL_CTX_use_certificate, 'SSL_CTX_use_certificate');
  LoadProc(@SSL_CTX_use_PrivateKey, 'SSL_CTX_use_PrivateKey');
  LoadProc(@SSL_CTX_check_private_key, 'SSL_CTX_check_private_key');
  LoadProc(@SSL_CTX_set_default_passwd_cb, 'SSL_CTX_set_default_passwd_cb');
  LoadProc(@SSL_CTX_set_default_passwd_cb_userdata, 'SSL_CTX_set_default_passwd_cb_userdata');
  LoadProc(@SSL_CTX_set_alpn_protos, 'SSL_CTX_set_alpn_protos');
  LoadProc(@SSL_CTX_set_alpn_select_cb, 'SSL_CTX_set_alpn_select_cb');
  LoadProc(@SSL_CTX_get_cert_store, 'SSL_CTX_get_cert_store');
  LoadProc(@SSL_CTX_set_client_CA_list, 'SSL_CTX_set_client_CA_list');
  LoadProc(@SSL_load_client_CA_file, 'SSL_load_client_CA_file');
  LoadProc(@SSL_new, 'SSL_new');
  LoadProc(@SSL_free, 'SSL_free');
  LoadProc(@SSL_set_fd, 'SSL_set_fd');
  LoadProc(@SSL_set_bio, 'SSL_set_bio');
  LoadProc(@SSL_connect, 'SSL_connect');
  LoadProc(@SSL_accept, 'SSL_accept');
  LoadProc(@SSL_read, 'SSL_read');
  LoadProc(@SSL_write, 'SSL_write');
  LoadProc(@SSL_get_error, 'SSL_get_error');
  LoadProc(@SSL_shutdown, 'SSL_shutdown');
  LoadProc(@SSL_pending, 'SSL_pending');
  LoadProc(@SSL_get_shutdown, 'SSL_get_shutdown');
  LoadProc(@SSL_ctrl, 'SSL_ctrl');
  LoadProc(@SSL_set1_host, 'SSL_set1_host');
  LoadProc(@SSL_get0_param, 'SSL_get0_param');
  LoadProc(@SSL_get_verify_result, 'SSL_get_verify_result');
  LoadProc(@SSL_get_peer_certificate, 'SSL_get_peer_certificate');
  LoadProc(@SSL_get1_peer_certificate, 'SSL_get1_peer_certificate');
  LoadProc(@SSL_get0_alpn_selected, 'SSL_get0_alpn_selected');
  LoadProc(@SSL_get_version, 'SSL_get_version');
  LoadProc(@SSL_group_to_name, 'SSL_group_to_name');
  LoadProc(@SSL_set_alpn_protos, 'SSL_set_alpn_protos');
  LoadProc(@SSL_set_connect_state, 'SSL_set_connect_state');
  LoadProc(@SSL_set_accept_state, 'SSL_set_accept_state');
  LoadProc(@SSL_do_handshake, 'SSL_do_handshake');
  LoadProc(@SSL_CTX_callback_ctrl, 'SSL_CTX_callback_ctrl');
  LoadProc(@SSL_CTX_sess_set_new_cb, 'SSL_CTX_sess_set_new_cb');
  LoadProc(@SSL_get_servername, 'SSL_get_servername');
  LoadProc(@SSL_set_SSL_CTX, 'SSL_set_SSL_CTX');
  LoadProc(@SSL_set_session, 'SSL_set_session');
  LoadProc(@SSL_SESSION_free, 'SSL_SESSION_free');
  LoadProc(@SSL_SESSION_is_resumable, 'SSL_SESSION_is_resumable');
  LoadProc(@SSL_session_reused, 'SSL_session_reused');
  LoadProc(@SSL_set_ex_data, 'SSL_set_ex_data');
  LoadProc(@SSL_get_ex_data, 'SSL_get_ex_data');
  LoadProc(@SSL_CTX_set_options, 'SSL_CTX_set_options');
  LoadProc(@SSL_CTX_clear_options, 'SSL_CTX_clear_options');
  LoadProc(@SSL_CTX_set_cookie_generate_cb, 'SSL_CTX_set_cookie_generate_cb');
  LoadProc(@SSL_CTX_set_cookie_verify_cb, 'SSL_CTX_set_cookie_verify_cb');
  LoadProc(@DTLSv1_listen, 'DTLSv1_listen');
end;

{$IFNDEF RALWindows}
const
  /// SIGPIPE.
  cSIGPIPE = 13; // the same on Linux, Android, the BSDs and Apple
  {$IFDEF FPC}
  /// The C library.
  cLibC = 'c';
  {$ELSE}
  /// The C library.
  cLibC = libc;
  {$ENDIF}

/// libc signal.
function sys_signal(ASignal: Integer; AHandler: Pointer): Pointer; cdecl;
  external cLibC name {$IFNDEF FPC}_PU + {$ENDIF}'signal';

{ OpenSSL writes to the socket itself, without MSG_NOSIGNAL: a peer that
  closed would kill the process with SIGPIPE. Ignored here, unless the
  application installed a handler of its own }
procedure IgnoreSIGPIPE;
var
  vOld: Pointer;
begin
  vOld := sys_signal(cSIGPIPE, Pointer(1)); // SIG_IGN
  if (vOld <> nil) and (vOld <> Pointer(1)) then
    sys_signal(cSIGPIPE, vOld);
end;
{$ENDIF}

/// Loads both libraries once; True when everything the code calls is there.
function LoadOpenSSL: boolean;
begin
  GLock.Acquire;
  try
    if not GLoaded then
    begin
      GLoaded := True;
      try
        GCrypto := TRALTLSCryptoLib.Create;
        GSSL := TRALTLSSSLLib.Create;
        if GCrypto.LibraryHandle = 0 then
          GLoadError := emTLSNoLibCrypto
        else if GSSL.LibraryHandle = 0 then
          GLoadError := emTLSNoLibSSL
        { 1.1.1 or later: TLS_client_method and SSL_set1_host came in 1.1.0,
          ASN1_TIME_to_tm in 1.1.1 }
        else if (not Assigned(TLS_client_method)) or (not Assigned(SSL_set1_host)) or
                (not Assigned(ASN1_TIME_to_tm)) then
          GLoadError := emTLSOldOpenSSL
        else
        begin
          // 3.0 renamed it; either one does
          if not Assigned(SSL_get1_peer_certificate) then
            SSL_get1_peer_certificate := SSL_get_peer_certificate;
          if Assigned(OPENSSL_init_ssl) then
            OPENSSL_init_ssl(0, nil);
          {$IFNDEF RALWindows}
          IgnoreSIGPIPE;
          {$ENDIF}
        end;
      except
        on e: Exception do
          GLoadError := e.Message;
      end;
    end;
    Result := GLoadError = '';
  finally
    GLock.Release;
  end;
end;

function RALTLSAvailable: boolean;
begin
  Result := LoadOpenSSL;
end;

function RALTLSLibraryInfo: StringRAL;
begin
  if LoadOpenSSL then
  begin
    if Assigned(OpenSSL_version) then
      Result := StringRAL(OpenSSL_version(0))
    else
      Result := StringRAL(GSSL.LibraryName);
  end
  else
    Result := StringRAL(GLoadError);
end;

{ Whether the error OpenSSL queued first is SSL_R_UNEXPECTED_EOF_WHILE_READING
  (library 20, reason 294; packed as OpenSSL 3 packs it) }
function UnexpectedEOFQueued: boolean;
var
  vCode: Cardinal;
begin
  Result := False;
  if not Assigned(ERR_peek_error) then
    Exit;
  vCode := ERR_peek_error();
  Result := (vCode and $80000000 = 0) and ((vCode shr 23) and $FF = 20) and
    (vCode and $7FFFFF = 294);
end;

/// The errors OpenSSL queued, as text, and the queue emptied.
function OpenSSLErrors: string;
var
  vCode: Cardinal;
  vBuf: array[0..255] of AnsiChar;
begin
  Result := '';
  if not Assigned(ERR_get_error) then
    Exit;
  repeat
    vCode := ERR_get_error();
    if vCode = 0 then
      Break;
    ERR_error_string_n(vCode, @vBuf[0], SizeOf(vBuf));
    if Result <> '' then
      Result := Result + '; ';
    Result := Result + string(AnsiString(PAnsiChar(@vBuf[0])));
  until False;
end;

/// Raises ERALTLSError for AWhat with the OpenSSL error queue.
procedure RaiseTLS(const AWhat: string);
var
  vDetail: string;
begin
  vDetail := OpenSSLErrors;
  if vDetail = '' then
    vDetail := '-';
  raise ERALTLSError.CreateFmt(ecTLSError, [AWhat, vDetail]);
end;

/// ALPN on the wire: each name preceded by its length.
function ALPNWire(const AList: StringRAL): TBytes;
var
  vParts: TStringList;
  vInt, vPos: IntegerRAL;
  vName: AnsiString;
begin
  Result := nil;
  vParts := TStringList.Create;
  try
    vParts.Delimiter := ',';
    vParts.StrictDelimiter := True;
    vParts.DelimitedText := string(AList);
    vPos := 0;
    for vInt := 0 to vParts.Count - 1 do
    begin
      vName := AnsiString(Trim(vParts[vInt]));
      if (vName = '') or (Length(vName) > 255) then
        Continue;
      SetLength(Result, vPos + 1 + Length(vName));
      Result[vPos] := Length(vName);
      Move(vName[1], Result[vPos + 1], Length(vName));
      Inc(vPos, 1 + Length(vName));
    end;
  finally
    vParts.Free;
  end;
end;

/// Gives OpenSSL the key password kept in userdata.
function PasswordCallback(buf: PAnsiChar; size, rwflag: Integer; userdata: Pointer): Integer; cdecl;
var
  vPassword: PAnsiChar;
begin
  vPassword := userdata;
  Result := 0;
  if vPassword = nil then
    Exit;
  while vPassword[Result] <> #0 do
    Inc(Result);
  if Result > size then
    Result := size;
  Move(vPassword^, buf^, Result);
end;

/// Server side of ALPN: the first of the server's protocols the client offered.
function ALPNSelect(ssl: Pointer; out_: PPointer; outlen: PByte; in_: PByte;
  inlen: Cardinal; arg: Pointer): Integer; cdecl;
var
  vMine: TBytes;
  vPos, vOffer: Cardinal;
  vMineLen, vOfferLen: Byte;
begin
  Result := SSL_TLSEXT_ERR_NOACK;
  vMine := ALPNWire(TRALTLSContext(arg).ALPN); // a named context answers its parent's
  vPos := 0;
  while vPos < Cardinal(Length(vMine)) do
  begin
    vMineLen := vMine[vPos];
    vOffer := 0;
    while vOffer < inlen do
    begin
      vOfferLen := in_[vOffer];
      if (vOfferLen = vMineLen) and (vOffer + 1 + vOfferLen <= inlen) and
         CompareMem(@in_[vOffer + 1], @vMine[vPos + 1], vMineLen) then
      begin
        out_^ := @in_[vOffer + 1];
        outlen^ := vOfferLen;
        Result := SSL_TLSEXT_ERR_OK;
        Exit;
      end;
      Inc(vOffer, 1 + vOfferLen);
    end;
    Inc(vPos, 1 + vMineLen);
  end;
end;

{ The cookie of a HelloVerifyRequest for APeer: HMAC-SHA256 of the minute and
  the address under the context's secret, so it proves the client reads at the
  address it claims, and lives a minute or two. AShift picks the minute
  before (-1) }
function DTLSCookie(AContext: TRALTLSContext; const APeer: StringRAL;
  AShift: IntegerRAL): TBytes;
var
  vHash: TRALSHA2_32;
  vMinute: Int64RAL;
begin
  while AContext.FParent <> nil do
    AContext := AContext.FParent;
  vMinute := RALSocketNow div 60000 + AShift;
  vHash := TRALSHA2_32.Create;
  try
    vHash.HMACBegin(AContext.FCookieSecret);
    vHash.HMACUpdate(@vMinute, SizeOf(vMinute));
    if APeer <> '' then
      vHash.HMACUpdate(Pointer(APeer), Length(APeer));
    Result := vHash.HMACEnd;
  finally
    vHash.Free;
  end;
end;

/// OpenSSL asks the cookie for the HelloVerifyRequest of a DTLS session.
function CookieGenerateCallback(ssl: Pointer; cookie: PByte; cookie_len: PCardinal): Integer; cdecl;
var
  vSession: TRALDTLSSession;
  vCookie: TBytes;
begin
  Result := 0;
  try
    vSession := TRALDTLSSession(SSL_get_ex_data(ssl, 0));
    if vSession = nil then
      Exit;
    vCookie := DTLSCookie(vSession.FContext, vSession.FPeer, 0);
    Move(vCookie[0], cookie^, Length(vCookie));
    cookie_len^ := Length(vCookie);
    Result := 1;
  except
    Result := 0; // nothing may unwind through OpenSSL
  end;
end;

/// OpenSSL asks whether the cookie a ClientHello came back with is good.
function CookieVerifyCallback(ssl: Pointer; cookie: PByte; cookie_len: Cardinal): Integer; cdecl;
var
  vSession: TRALDTLSSession;
  vGot: TBytes;
begin
  Result := 0;
  try
    vSession := TRALDTLSSession(SSL_get_ex_data(ssl, 0));
    if (vSession = nil) or (cookie_len = 0) then
      Exit;
    SetLength(vGot, cookie_len);
    Move(cookie^, vGot[0], cookie_len);
    if RALSameBytes(vGot, DTLSCookie(vSession.FContext, vSession.FPeer, 0)) or
       RALSameBytes(vGot, DTLSCookie(vSession.FContext, vSession.FPeer, -1)) then
      Result := 1;
  except
    Result := 0;
  end;
end;

{ server side of SNI: switches the connection to the context added for the
  name asked; arg is the listener's context }
function ServerNameCallback(ssl: Pointer; ad: PInteger; arg: Pointer): Integer; cdecl;
var
  vName: PAnsiChar;
  vChild: TRALTLSContext;
begin
  Result := SSL_TLSEXT_ERR_OK;
  vName := SSL_get_servername(ssl, TLSEXT_NAMETYPE_host_name);
  vChild := nil;
  if vName <> nil then
    vChild := TRALTLSContext(arg).ContextFor(StringRAL(AnsiString(vName)));
  if vChild <> nil then
    SSL_set_SSL_CTX(ssl, vChild.Handle)
  else if TRALTLSContext(arg).StrictServerName then
  begin
    if ad <> nil then
      ad^ := SSL_AD_UNRECOGNIZED_NAME;
    Result := SSL_TLSEXT_ERR_ALERT_FATAL;
  end;
end;

{ client side of resumption: a new session (after the handshake, or a TLS 1.3
  ticket read later) goes to RALTLSSessions under the channel's key. 1 tells
  OpenSSL the session is ours now }
function NewSessionCallback(ssl, session: Pointer): Integer; cdecl;
var
  vChannel: TRALTLSChannel;
begin
  Result := 0;
  vChannel := TRALTLSChannel(SSL_get_ex_data(ssl, 0));
  if (vChannel = nil) or (vChannel.SessionKey = '') then
    Exit;
  RALTLSSessions.Put(vChannel.SessionKey, session);
  Result := 1;
end;

function RALTLSSessions: TRALTLSSessionCache;
begin
  Result := GSessions;
end;

function RALTLSSessionKey(const AServerName, AHost: StringRAL; APort: IntegerRAL;
  const AIdentity: StringRAL): StringRAL;
begin
  Result := StringRAL(LowerCase(string(AServerName))) + '|' +
    StringRAL(LowerCase(string(AHost))) + ':' + StringRAL(IntToStr(APort)) + '|' + AIdentity;
end;

{ TRALTLSSessionCache }

constructor TRALTLSSessionCache.Create;
begin
  inherited Create;
  FItems := TStringList.Create;
  FLock := TCriticalSection.Create;
  FMaxEntries := 256;
end;

destructor TRALTLSSessionCache.Destroy;
begin
  Clear;
  FreeAndNil(FItems);
  FreeAndNil(FLock);
  inherited Destroy;
end;

function TRALTLSSessionCache.Apply(const AKey: StringRAL; ASSL: Pointer): boolean;
var
  vIndex: IntegerRAL;
  vSession: Pointer;
begin
  Result := False;
  FLock.Acquire;
  try
    vIndex := FItems.IndexOf(string(AKey));
    if vIndex < 0 then
      Exit;
    vSession := Pointer(FItems.Objects[vIndex]);
    if Assigned(SSL_SESSION_is_resumable) and (SSL_SESSION_is_resumable(vSession) <> 1) then
    begin
      SSL_SESSION_free(vSession);
      FItems.Delete(vIndex);
      Exit;
    end;
    // SSL_set_session takes its own reference
    Result := SSL_set_session(ASSL, vSession) = 1;
  finally
    FLock.Release;
  end;
end;

procedure TRALTLSSessionCache.Clear;
var
  vInt: IntegerRAL;
begin
  FLock.Acquire;
  try
    for vInt := 0 to FItems.Count - 1 do
      SSL_SESSION_free(Pointer(FItems.Objects[vInt]));
    FItems.Clear;
  finally
    FLock.Release;
  end;
end;

function TRALTLSSessionCache.Count: IntegerRAL;
begin
  FLock.Acquire;
  try
    Result := FItems.Count;
  finally
    FLock.Release;
  end;
end;

procedure TRALTLSSessionCache.Put(const AKey: StringRAL; ASession: Pointer);
var
  vIndex: IntegerRAL;
begin
  FLock.Acquire;
  try
    vIndex := FItems.IndexOf(string(AKey));
    if vIndex >= 0 then
    begin
      SSL_SESSION_free(Pointer(FItems.Objects[vIndex]));
      FItems.Delete(vIndex);
    end;
    while (FMaxEntries > 0) and (FItems.Count >= FMaxEntries) do
    begin
      SSL_SESSION_free(Pointer(FItems.Objects[0]));
      FItems.Delete(0);
    end;
    FItems.AddObject(string(AKey), TObject(ASession));
  finally
    FLock.Release;
  end;
end;

procedure TRALTLSSessionCache.Remove(const AKey: StringRAL);
var
  vIndex: IntegerRAL;
begin
  FLock.Acquire;
  try
    vIndex := FItems.IndexOf(string(AKey));
    if vIndex >= 0 then
    begin
      SSL_SESSION_free(Pointer(FItems.Objects[vIndex]));
      FItems.Delete(vIndex);
    end;
  finally
    FLock.Release;
  end;
end;

function RALTLSPeekClientHello(const AData; ACount: IntegerRAL;
  out AHello: TRALTLSClientHello): TRALTLSPeekResult;
var
  vIn: PByte;
  vHS: TBytes;
  vPos, vRecLen, vTake, vHSLen, vEnd, vExtEnd, vType, vLen, vList, vItem: IntegerRAL;
  vComplete: boolean;

  function B(AIndex: IntegerRAL): Byte;
  begin
    Result := PByte(PAnsiChar(vIn) + AIndex)^;
  end;

  function W(const ABytes: TBytes; AIndex: IntegerRAL): IntegerRAL;
  begin
    Result := (ABytes[AIndex] shl 8) or ABytes[AIndex + 1];
  end;

  function Text(const ABytes: TBytes; AIndex, ALen: IntegerRAL): StringRAL;
  begin
    SetLength(Result, ALen);
    if ALen > 0 then
      Move(ABytes[AIndex], Pointer(Result)^, ALen);
  end;

begin
  AHello.ServerName := '';
  AHello.ALPN := '';
  AHello.Version := 0;
  Result := tprNeedMore;
  vIn := @AData;
  if ACount < 1 then
    Exit;
  // a handshake record of TLS (major version 3)
  if (B(0) <> $16) or ((ACount >= 2) and (B(1) <> 3)) then
  begin
    Result := tprNotTLS;
    Exit;
  end;
  // the handshake bytes, joined from as many records as carry them
  vHS := nil;
  vPos := 0;
  vComplete := True;
  while vPos + 5 <= ACount do
  begin
    if (B(vPos) <> $16) or (B(vPos + 1) <> 3) then
      Break;
    vRecLen := (B(vPos + 3) shl 8) or B(vPos + 4);
    if (vRecLen = 0) or (vRecLen > 16384) then
    begin
      Result := tprNotTLS;
      Exit;
    end;
    vTake := vRecLen;
    if vPos + 5 + vTake > ACount then
    begin
      vTake := ACount - vPos - 5;
      vComplete := False;
    end;
    SetLength(vHS, Length(vHS) + vTake);
    if vTake > 0 then
      Move(PByte(PAnsiChar(vIn) + vPos + 5)^, vHS[Length(vHS) - vTake], vTake);
    Inc(vPos, 5 + vTake);
    if not vComplete then
      Break;
    if (Length(vHS) >= 4) and (Length(vHS) >= 4 + ((vHS[1] shl 16) or (vHS[2] shl 8) or vHS[3])) then
      Break;
  end;
  if Length(vHS) < 4 then
    Exit;
  if vHS[0] <> 1 then // client_hello
  begin
    Result := tprNotTLS;
    Exit;
  end;
  vHSLen := (vHS[1] shl 16) or (vHS[2] shl 8) or vHS[3];
  if Length(vHS) < 4 + vHSLen then
    Exit;
  Result := tprNotTLS;
  vEnd := 4 + vHSLen;
  vPos := 4;
  // legacy_version, random
  if vPos + 2 + 32 > vEnd then
    Exit;
  AHello.Version := W(vHS, vPos);
  Inc(vPos, 34);
  // session id
  if vPos + 1 > vEnd then
    Exit;
  Inc(vPos, 1 + vHS[vPos]);
  // cipher suites
  if vPos + 2 > vEnd then
    Exit;
  Inc(vPos, 2 + W(vHS, vPos));
  // compression methods
  if vPos + 1 > vEnd then
    Exit;
  Inc(vPos, 1 + vHS[vPos]);
  if vPos > vEnd then
    Exit;
  Result := tprFound;
  if vPos + 2 > vEnd then
    Exit; // no extensions
  vExtEnd := vPos + 2 + W(vHS, vPos);
  Inc(vPos, 2);
  if vExtEnd > vEnd then
  begin
    Result := tprNotTLS;
    Exit;
  end;
  while vPos + 4 <= vExtEnd do
  begin
    vType := W(vHS, vPos);
    vLen := W(vHS, vPos + 2);
    Inc(vPos, 4);
    if vPos + vLen > vExtEnd then
    begin
      Result := tprNotTLS;
      Exit;
    end;
    if (vType = 0) and (vLen >= 2) then // server_name
    begin
      vList := vPos + 2;
      while vList + 3 <= vPos + vLen do
      begin
        vItem := W(vHS, vList + 1);
        if vList + 3 + vItem > vPos + vLen then
          Break;
        if vHS[vList] = 0 then // host_name
        begin
          AHello.ServerName := Text(vHS, vList + 3, vItem);
          Break;
        end;
        Inc(vList, 3 + vItem);
      end;
    end
    else if (vType = 16) and (vLen >= 2) then // application_layer_protocol_negotiation
    begin
      vList := vPos + 2;
      while vList + 1 <= vPos + vLen do
      begin
        vItem := vHS[vList];
        if vList + 1 + vItem > vPos + vLen then
          Break;
        if AHello.ALPN <> '' then
          AHello.ALPN := AHello.ALPN + ',';
        AHello.ALPN := AHello.ALPN + Text(vHS, vList + 1, vItem);
        Inc(vList, 1 + vItem);
      end;
    end;
    Inc(vPos, vLen);
  end;
end;

function RALTLSPeekServerName(ASocket: TRALSocket; ATimeout: IntegerRAL;
  out AServerName: StringRAL): TRALTLSPeekResult;
var
  vBuffer: array of Byte;
  vRead, vLast: IntegerRAL;
  vDeadline, vNow: Int64RAL;
  vHello: TRALTLSClientHello;
begin
  AServerName := '';
  SetLength(vBuffer, 16384 + 5);
  vDeadline := RALSocketNow + ATimeout;
  vLast := 0;
  repeat
    vRead := ASocket.Peek(vBuffer[0], Length(vBuffer));
    if vRead = 0 then
    begin
      // closed before a whole ClientHello
      Result := tprNotTLS;
      Exit;
    end;
    if vRead > 0 then
    begin
      Result := RALTLSPeekClientHello(vBuffer[0], vRead, vHello);
      if Result <> tprNeedMore then
      begin
        AServerName := vHello.ServerName;
        Exit;
      end;
      if vRead >= Length(vBuffer) then
      begin
        Result := tprNotTLS; // a ClientHello longer than one record can carry here
        Exit;
      end;
    end;
    Result := tprNeedMore;
    vNow := RALSocketNow;
    if vNow >= vDeadline then
      Exit;
    { the bytes peeked stay readable, so poll says "readable" at once: wait
      for more only when nothing arrived yet, otherwise give the rest a moment }
    if vRead <= vLast then
    begin
      if vRead <= 0 then
        ASocket.WaitFor(RALPollIn, vDeadline - vNow)
      else
        Sleep(1);
    end;
    if vRead > vLast then
      vLast := vRead;
  until False;
end;

function RALTLSAcceptCertificate(ASender: TObject; ASSL: TRALClientSSL;
  AEvent: TRALOnValidateCert; var ACert: TRALCertInfo; const AHost: StringRAL;
  APort: IntegerRAL): boolean;
var
  vInt, vEquals, vPinPort: IntegerRAL;
  vLine, vPinHost, vFingerprint: StringRAL;
  vApplies, vMatches: boolean;
begin
  ACert.Host := AHost;
  ACert.Port := APort;
  if Assigned(AEvent) then
  begin
    Result := AEvent(ASender, ACert);
    Exit;
  end;

  vApplies := False;
  vMatches := False;
  if ASSL <> nil then
    for vInt := 0 to ASSL.Pins.Count - 1 do
    begin
      vLine := StringRAL(ASSL.Pins.Strings[vInt]);
      vEquals := Pos(StringRAL('='), vLine);
      if vEquals > 0 then
      begin
        RALSplitHostPort(Copy(vLine, 1, vEquals - 1), vPinHost, vPinPort);
        if not (SameText(string(vPinHost), string(AHost)) and
                ((vPinPort = 0) or (vPinPort = APort))) then
          Continue;
      end;
      vApplies := True;
      vFingerprint := RALNormalizeFingerprint(Copy(vLine, vEquals + 1, MaxInt));
      if (ACert.Fingerprint <> '') and (vFingerprint = ACert.Fingerprint) then
      begin
        vMatches := True;
        Break;
      end;
    end;

  if vApplies then
    Result := vMatches
  else if (ASSL <> nil) and (ASSL.Verify = svNever) then
    Result := True
  else
    Result := ACert.Trusted;
end;

{ TRALSocketSSL }

constructor TRALSocketSSL.Create;
begin
  inherited Create;
  FMinVersion := mtv12;
  FResumeSession := True;
end;

procedure TRALSocketSSL.Assign(ASource: TPersistent);
var
  vSource: TRALSocketSSL;
begin
  inherited Assign(ASource);
  if ASource is TRALSocketSSL then
  begin
    vSource := TRALSocketSSL(ASource);
    FALPN := vSource.ALPN;
    FCAFile := vSource.CAFile;
    FCertFile := vSource.CertFile;
    FEnabled := vSource.Enabled;
    FKeyFile := vSource.KeyFile;
    FKeyPassword := vSource.KeyPassword;
    FMinVersion := vSource.MinVersion;
    FGroups := vSource.Groups;
    FResumeSession := vSource.ResumeSession;
    FServerName := vSource.ServerName;
  end;
end;

{ TRALTLSContext }

constructor TRALTLSContext.Create(ARole: TRALTLSRole; ADatagram: boolean);
var
  vMethod: Pointer;
begin
  inherited Create;
  FRole := ARole;
  FDatagram := ADatagram;
  if not LoadOpenSSL then
    raise ERALTLSError.Create(GLoadError);
  if ADatagram then
  begin
    if ARole = mtrClient then
      vMethod := DTLS_client_method()
    else
      vMethod := DTLS_server_method();
  end
  else if ARole = mtrClient then
    vMethod := TLS_client_method()
  else
    vMethod := TLS_server_method();
  FContext := SSL_CTX_new(vMethod);
  if FContext = nil then
    RaiseTLS('SSL_CTX_new');
  // the verdict is taken after the handshake, by the rule of TRALClient
  SSL_CTX_set_verify(FContext, SSL_VERIFY_NONE, nil);
  { a write that has to wait is retried from wherever the caller keeps the
    bytes now, not from the address of the first try }
  SSL_CTX_ctrl(FContext, SSL_CTRL_MODE, SSL_MODE_ACCEPT_MOVING_WRITE_BUFFER, nil);
  { OpenSSL 3 reports a peer that closes without close_notify as an error;
    1.1.1 reported a plain end (SSL_ERROR_SYSCALL), which CheckIO reads as a
    close. The same on both: the protocols on top frame their own messages.
    the option exists only from 3.0 on (0x80 meant something else before) }
  SetIgnoreUnexpectedEOF(True);
  SetMinVersion(mtv12);
  SSL_CTX_set_default_passwd_cb(FContext, @PasswordCallback);
  if ARole = mtrServer then
  begin
    SSL_CTX_set_alpn_select_cb(FContext, @ALPNSelect, Self);
    FNamedLock := TCriticalSection.Create;
    { DTLS: a ClientHello is answered with a HelloVerifyRequest until it comes
      back with the cookie of its address (RFC 6347 4.2.1), so a forged source
      gets a few bytes, never the certificate chain }
    if ADatagram and Assigned(SSL_CTX_set_cookie_generate_cb) then
    begin
      FCookieSecret := RandomBytes(32);
      SSL_CTX_set_options(FContext, SSL_OP_COOKIE_EXCHANGE);
      SSL_CTX_set_cookie_generate_cb(FContext, @CookieGenerateCallback);
      SSL_CTX_set_cookie_verify_cb(FContext, @CookieVerifyCallback);
    end;
  end
  else if (not ADatagram) and Assigned(SSL_CTX_sess_set_new_cb) then
  begin
    { the sessions are kept by RALTLSSessions, keyed per server, not inside
      this context (one per connection) }
    SSL_CTX_ctrl(FContext, SSL_CTRL_SET_SESS_CACHE_MODE,
      SSL_SESS_CACHE_CLIENT or SSL_SESS_CACHE_NO_INTERNAL_STORE, nil);
    SSL_CTX_sess_set_new_cb(FContext, @NewSessionCallback);
  end;
end;

destructor TRALTLSContext.Destroy;
var
  vInt: IntegerRAL;
begin
  if FNamed <> nil then
  begin
    for vInt := 0 to FNamed.Count - 1 do
      FNamed.Objects[vInt].Free;
    FreeAndNil(FNamed);
  end;
  if FRetired <> nil then
  begin
    for vInt := 0 to FRetired.Count - 1 do
      TObject(FRetired[vInt]).Free;
    FreeAndNil(FRetired);
  end;
  FreeAndNil(FNamedLock);
  FreeAndNil(FListener);
  if FContext <> nil then
    SSL_CTX_free(FContext);
  inherited Destroy;
end;

function TRALTLSContext.DTLSListen(const ADatagram: TBytes; const APeer: StringRAL;
  out AReply: TBytes): TRALDTLSSession;
var
  vAddress: Pointer;
  vRes: Integer;
begin
  Result := nil;
  AReply := nil;
  if (not FDatagram) or (FRole <> mtrServer) or (not Assigned(DTLSv1_listen)) then
    raise ERALTLSError.CreateFmt(ecTLSError, ['DTLSListen', 'DTLS server only']);
  if ADatagram = nil then
    Exit;
  if FListener = nil then
    FListener := TRALDTLSSession.Create(Self, True, '', APeer)
  else
    FListener.FPeer := APeer;
  BIO_write(FListener.FRead, @ADatagram[0], Length(ADatagram));
  vAddress := BIO_ADDR_new();
  try
    ERR_clear_error;
    vRes := DTLSv1_listen(FListener.FSSL, vAddress);
  finally
    BIO_ADDR_free(vAddress);
  end;
  AReply := FListener.TakeOutput;
  if vRes > 0 then
  begin
    // the ClientHello stays in the session, which carries on from it
    Result := FListener;
    FListener := nil;
  end
  else
  begin
    ERR_clear_error;
    if vRes < 0 then
      FreeAndNil(FListener); // a broken state is not reused
  end;
end;

function TRALTLSContext.GetALPN: StringRAL;
begin
  if FParent <> nil then
    Result := FParent.ALPN
  else
    Result := FALPN;
end;

function TRALTLSContext.NewNamed(const AServerName: StringRAL): TRALTLSContext;
var
  vName: string;
  vIndex: IntegerRAL;
begin
  if FRole <> mtrServer then
    raise ERALTLSError.CreateFmt(ecTLSError, ['AddCertificate', 'server only']);
  vName := LowerCase(Trim(string(AServerName)));
  Result := TRALTLSContext.Create(mtrServer, FDatagram);
  try
    Result.FParent := Self;
    Result.SetMinVersion(FMinVersion);
    if FGroups <> '' then
      Result.SetGroups(FGroups);
    if FVerifyMode <> 0 then
    begin
      // the trust of client certificates is the context's own: copied
      Result.LoadCAFile(FClientCAFile);
      SSL_CTX_set_verify(Result.Handle, FVerifyMode, nil);
    end;
  except
    Result.Free;
    raise;
  end;
  FNamedLock.Acquire;
  try
    if FNamed = nil then
    begin
      FNamed := TStringList.Create;
      FNamed.Sorted := True;
      FNamed.CaseSensitive := True;
      // the first name added turns SNI on for this listener
      SSL_CTX_callback_ctrl(FContext, SSL_CTRL_SET_TLSEXT_SERVERNAME_CB, @ServerNameCallback);
      SSL_CTX_ctrl(FContext, SSL_CTRL_SET_TLSEXT_SERVERNAME_ARG, 0, Self);
    end;
    { a name added again replaces its identity; the old context stays alive
      with the listener, a handshake may be using it }
    vIndex := FNamed.IndexOf(vName);
    if vIndex >= 0 then
    begin
      if FRetired = nil then
        FRetired := TList.Create;
      FRetired.Add(FNamed.Objects[vIndex]);
      FNamed.Objects[vIndex] := Result;
    end
    else
      FNamed.AddObject(vName, Result);
  finally
    FNamedLock.Release;
  end;
end;

procedure TRALTLSContext.AddCertificate(const AServerName, ACertFile,
  AKeyFile: StringRAL; const APassword: StringRAL);
var
  vNamed: TRALTLSContext;
begin
  vNamed := NewNamed(AServerName);
  vNamed.UseCertificateFiles(ACertFile, AKeyFile, APassword);
end;

procedure TRALTLSContext.AddCertificatePEM(const AServerName, ACertPEM,
  AKeyPEM: StringRAL);
var
  vNamed: TRALTLSContext;
begin
  vNamed := NewNamed(AServerName);
  vNamed.UseCertificatePEM(ACertPEM, AKeyPEM);
end;

function TRALTLSContext.ContextFor(const AServerName: StringRAL): TRALTLSContext;
var
  vName: string;
  vIndex, vDot: IntegerRAL;
begin
  Result := nil;
  if (FNamed = nil) or (AServerName = '') then
    Exit;
  vName := LowerCase(string(AServerName));
  FNamedLock.Acquire;
  try
    vIndex := FNamed.IndexOf(vName);
    if vIndex < 0 then
    begin
      // '*.example.com' covers 'a.example.com', not 'a.b.example.com'
      vDot := Pos('.', vName);
      if (vDot > 1) and (vDot < Length(vName)) then
        vIndex := FNamed.IndexOf('*' + Copy(vName, vDot, MaxInt));
    end;
    if vIndex >= 0 then
      Result := TRALTLSContext(FNamed.Objects[vIndex]);
  finally
    FNamedLock.Release;
  end;
end;

function TRALTLSContext.ServerNames: StringRAL;
var
  vInt: IntegerRAL;
begin
  Result := '';
  if FNamed = nil then
    Exit;
  FNamedLock.Acquire;
  try
    for vInt := 0 to FNamed.Count - 1 do
    begin
      if Result <> '' then
        Result := Result + #10;
      Result := Result + StringRAL(FNamed[vInt]);
    end;
  finally
    FNamedLock.Release;
  end;
end;

procedure TRALTLSContext.LoadCAFile(const AFile: StringRAL);
begin
  if AFile = '' then
    Exit;
  if SSL_CTX_load_verify_locations(FContext, PAnsiChar(AnsiString(AFile)), nil) <> 1 then
    RaiseTLS(Format(emTLSFile, [string(AFile)]));
end;

procedure TRALTLSContext.LoadCAPEM(const ACerts: StringRAL);
var
  vBIO, vX509: Pointer;
begin
  if ACerts = '' then
    Exit;
  vBIO := BIO_new_mem_buf(Pointer(ACerts), Length(ACerts));
  if vBIO = nil then
    RaiseTLS(Format(emTLSFile, ['PEM']));
  try
    vX509 := PEM_read_bio_X509(vBIO, nil, nil, nil);
    while vX509 <> nil do
    begin
      X509_STORE_add_cert(SSL_CTX_get_cert_store(FContext), vX509);
      X509_free(vX509);
      vX509 := PEM_read_bio_X509(vBIO, nil, nil, nil);
    end;
    ERR_clear_error; // the end of the text and duplicates are not failures
  finally
    BIO_free(vBIO);
  end;
end;

procedure TRALTLSContext.LoadSystemCAs;
{$IFDEF RALWindows}
var
  vStore: Pointer;
  vCert: PCertContext;
  vData: PByte;
  vX509: Pointer;
  vName: WideString;
{$ENDIF}
begin
  SSL_CTX_set_default_verify_paths(FContext);
  {$IFDEF RALWindows}
  { OpenSSL on Windows knows no store of its own: the system's root
    certificates are copied into the context }
  vName := 'ROOT';
  vStore := CertOpenSystemStoreW(0, PWideChar(vName));
  if vStore = nil then
    Exit;
  try
    vCert := CertEnumCertificatesInStore(vStore, nil);
    while vCert <> nil do
    begin
      vData := vCert^.pbCertEncoded;
      vX509 := d2i_X509(nil, @vData, vCert^.cbCertEncoded);
      if vX509 <> nil then
      begin
        X509_STORE_add_cert(SSL_CTX_get_cert_store(FContext), vX509);
        X509_free(vX509);
      end;
      vCert := CertEnumCertificatesInStore(vStore, vCert);
    end;
    ERR_clear_error; // duplicates already in the store are not a failure
  finally
    CertCloseStore(vStore, 0);
  end;
  {$ELSE}
  {$IF Defined(ANDROID) or Defined(Android32) or Defined(Android64)}
  // the system store of Android: one file per certificate, by hash
  SSL_CTX_load_verify_locations(FContext, nil, '/system/etc/security/cacerts');
  {$IFEND}
  {$ENDIF}
end;

procedure TRALTLSContext.RequestClientCertificate(ARequire: boolean;
  const ACAFile: StringRAL);
var
  vMode: Integer;
begin
  vMode := SSL_VERIFY_PEER;
  if ARequire then
    vMode := vMode or SSL_VERIFY_FAIL_IF_NO_PEER_CERT;
  if ACAFile <> '' then
  begin
    LoadCAFile(ACAFile);
    SSL_CTX_set_client_CA_list(FContext, SSL_load_client_CA_file(PAnsiChar(AnsiString(ACAFile))));
  end;
  SSL_CTX_set_verify(FContext, vMode, nil);
  FVerifyMode := vMode;
  FClientCAFile := ACAFile;
end;

procedure TRALTLSContext.SetIgnoreUnexpectedEOF(AValue: boolean);
begin
  FIgnoreUnexpectedEOF := AValue;
  { OpenSSL 1.1.1 never marks such an end as clean; 3.0 does with the option,
    and without it reports the error CheckIO reads as a close }
  if Assigned(OPENSSL_version_major) and (OPENSSL_version_major() >= 3) then
    if AValue then
    begin
      if Assigned(SSL_CTX_set_options) then
        SSL_CTX_set_options(FContext, SSL_OP_IGNORE_UNEXPECTED_EOF);
    end
    else if Assigned(SSL_CTX_clear_options) then
      SSL_CTX_clear_options(FContext, SSL_OP_IGNORE_UNEXPECTED_EOF);
end;

procedure TRALTLSContext.SetGroups(const AValue: StringRAL);
var
  vList: AnsiString;
begin
  if AValue = '' then
  begin
    FGroups := '';
    Exit;
  end;
  vList := AnsiString(AValue);
  if SSL_CTX_ctrl(FContext, SSL_CTRL_SET_GROUPS_LIST, 0, PAnsiChar(vList)) <> 1 then
  begin
    ERR_clear_error;
    raise ERALTLSError.CreateFmt(ecTLSError, ['Groups',
      'the TLS library does not know one of: ' + string(AValue)]);
  end;
  FGroups := AValue;
end;

class function TRALTLSContext.GroupsAvailable(const AGroups: StringRAL): boolean;
var
  vCtx: TRALTLSContext;
  vList: AnsiString;
begin
  Result := False;
  if (AGroups = '') or not LoadOpenSSL then
    Exit;
  vCtx := TRALTLSContext.Create(mtrClient);
  try
    vList := AnsiString(AGroups);
    Result := SSL_CTX_ctrl(vCtx.FContext, SSL_CTRL_SET_GROUPS_LIST, 0, PAnsiChar(vList)) = 1;
    if not Result then
      ERR_clear_error;
  finally
    vCtx.Free;
  end;
end;

procedure TRALTLSContext.SetMinVersion(AVersion: TRALTLSVersion);
var
  vVersion: NativeInt;
begin
  FMinVersion := AVersion;
  if FDatagram then
    vVersion := DTLS1_2_VERSION
  else if AVersion = mtv13 then
    vVersion := TLS1_3_VERSION
  else
    vVersion := TLS1_2_VERSION;
  SSL_CTX_ctrl(FContext, SSL_CTRL_SET_MIN_PROTO_VERSION, vVersion, nil);
end;

procedure TRALTLSContext.UseCertificateFiles(const ACertFile, AKeyFile,
  APassword: StringRAL);
var
  vKey: StringRAL;
begin
  if ACertFile = '' then
    Exit;
  FKeyPassword := AnsiString(APassword);
  if FKeyPassword <> '' then
    SSL_CTX_set_default_passwd_cb_userdata(FContext, PAnsiChar(FKeyPassword))
  else
    SSL_CTX_set_default_passwd_cb_userdata(FContext, nil);
  if SSL_CTX_use_certificate_chain_file(FContext, PAnsiChar(AnsiString(ACertFile))) <> 1 then
    RaiseTLS(Format(emTLSFile, [string(ACertFile)]));
  vKey := AKeyFile;
  if vKey = '' then
    vKey := ACertFile; // key and certificate in one PEM
  if SSL_CTX_use_PrivateKey_file(FContext, PAnsiChar(AnsiString(vKey)), SSL_FILETYPE_PEM) <> 1 then
    RaiseTLS(Format(emTLSFile, [string(vKey)]));
  if SSL_CTX_check_private_key(FContext) <> 1 then
    RaiseTLS(emTLSKeyMismatch);
end;

procedure TRALTLSContext.UseCertificatePEM(const ACertPEM, AKeyPEM: StringRAL);
var
  vBio: Pointer;
  vCert, vKey: Pointer;
begin
  vBio := BIO_new_mem_buf(Pointer(ACertPEM), Length(ACertPEM));
  try
    vCert := PEM_read_bio_X509(vBio, nil, nil, nil);
    if vCert = nil then
      RaiseTLS('PEM_read_bio_X509');
    try
      if SSL_CTX_use_certificate(FContext, vCert) <> 1 then
        RaiseTLS('SSL_CTX_use_certificate');
    finally
      X509_free(vCert);
    end;
  finally
    BIO_free(vBio);
  end;
  vBio := BIO_new_mem_buf(Pointer(AKeyPEM), Length(AKeyPEM));
  try
    vKey := PEM_read_bio_PrivateKey(vBio, nil, nil, nil);
    if vKey = nil then
      RaiseTLS('PEM_read_bio_PrivateKey');
    try
      if SSL_CTX_use_PrivateKey(FContext, vKey) <> 1 then
        RaiseTLS('SSL_CTX_use_PrivateKey');
    finally
      EVP_PKEY_free(vKey);
    end;
  finally
    BIO_free(vBio);
  end;
  if SSL_CTX_check_private_key(FContext) <> 1 then
    RaiseTLS(emTLSKeyMismatch);
end;

{ TRALTLSChannel }

constructor TRALTLSChannel.Create(AInner: TRALChannel;
  AContext: TRALTLSContext; AOwnsInner: boolean);
var
  vBio: Pointer;
  vWire: TBytes;
begin
  inherited Create(AInner, AOwnsInner);
  FContext := AContext;
  FSSL := SSL_new(AContext.Handle);
  if FSSL = nil then
    RaiseTLS('SSL_new');
  if AContext.FDatagram then
  begin
    // DTLS keeps datagram boundaries: a datagram BIO, not a stream one
    vBio := BIO_new_dgram(Integer(AInner.Socket.Handle), BIO_NOCLOSE);
    if vBio = nil then
      RaiseTLS('BIO_new_dgram');
    SSL_set_bio(FSSL, vBio, vBio);
  end
  else if SSL_set_fd(FSSL, Integer(AInner.Socket.Handle)) <> 1 then
    RaiseTLS('SSL_set_fd');
  // the channel behind the connection, for the session callback
  if Assigned(SSL_set_ex_data) then
    SSL_set_ex_data(FSSL, 0, Self);
  if (AContext.Role = mtrClient) and (AContext.ALPN <> '') then
  begin
    vWire := ALPNWire(AContext.ALPN);
    if vWire <> nil then
      SSL_set_alpn_protos(FSSL, @vWire[0], Length(vWire));
  end;
  FWant := RALPollIn;
end;

destructor TRALTLSChannel.Destroy;
begin
  if FSSL <> nil then
    SSL_free(FSSL);
  inherited Destroy;
end;

function TRALTLSChannel.CheckIO(ARes: Integer; const AWhat: string): IntegerRAL;
var
  vError: Integer;
begin
  vError := SSL_get_error(FSSL, ARes);
  { the queue is the thread's: whatever this connection left in it would be
    read by the next one this poll thread serves }
  if vError <> SSL_ERROR_SSL then
    ERR_clear_error;
  case vError of
    SSL_ERROR_WANT_READ:
    begin
      FWant := RALPollIn;
      Result := RALSocketWouldBlock;
    end;
    SSL_ERROR_WANT_WRITE:
    begin
      FWant := RALPollOut;
      Result := RALSocketWouldBlock;
    end;
    SSL_ERROR_ZERO_RETURN:
      Result := 0; // the peer closed TLS (close_notify)
    SSL_ERROR_SYSCALL:
      // an EOF without close_notify reads as a plain close
      Result := 0;
    SSL_ERROR_SSL:
      { the same EOF on OpenSSL 3 with IgnoreUnexpectedEOF off: a close too,
        one PeerClosedCleanly answers False for }
      if UnexpectedEOFQueued then
      begin
        ERR_clear_error;
        Result := 0;
      end
      else
      begin
        RaiseTLS(AWhat);
        Result := 0;
      end;
  else
    RaiseTLS(AWhat);
    Result := 0;
  end;
end;

procedure TRALTLSChannel.Close;
begin
  if (FSSL <> nil) and FDone then
  try
    ERR_clear_error;
    SSL_shutdown(FSSL); // one close_notify, without waiting for the answer
    ERR_clear_error;
  except
    // the link may already be gone
  end;
  inherited Close;
end;

procedure TRALTLSChannel.BeginHandshake(const AServerName: StringRAL);
var
  vHost: AnsiString;
begin
  vHost := AnsiString(AServerName);
  if (Length(vHost) > 1) and (vHost[1] = '[') then
    vHost := Copy(vHost, 2, Length(vHost) - 2);
  if vHost <> '' then
  begin
    if RALIsIPAddress(StringRAL(vHost), rimIPv4) or RALIsIPAddress(StringRAL(vHost), rimIPv6) then
      // an address is no name for SNI; it is checked against the IP of the certificate
      X509_VERIFY_PARAM_set1_ip_asc(SSL_get0_param(FSSL), PAnsiChar(vHost))
    else
    begin
      SSL_ctrl(FSSL, SSL_CTRL_SET_TLSEXT_HOSTNAME, TLSEXT_NAMETYPE_host_name, PAnsiChar(vHost));
      SSL_set1_host(FSSL, PAnsiChar(vHost));
    end;
  end;
  if FSessionKey <> '' then
    RALTLSSessions.Apply(FSessionKey, FSSL);
  FWant := RALPollOut;
end;

procedure TRALTLSChannel.Handshake(const AServerName: StringRAL; ATimeout: IntegerRAL);
var
  vRes: Integer;
  vDeadline, vNow: Int64RAL;
begin
  BeginHandshake(AServerName);
  vDeadline := RALSocketNow + ATimeout;
  repeat
    ERR_clear_error;
    vRes := SSL_connect(FSSL);
    if vRes = 1 then
      Break;
    if CheckIO(vRes, 'SSL_connect') <> RALSocketWouldBlock then
      raise ERALTLSError.Create(ecTLSClosed);
    vNow := RALSocketNow;
    if vNow >= vDeadline then
      raise ERALTLSError.CreateFmt(ecTLSTimeout, [ATimeout]);
    Socket.WaitFor(FWant, vDeadline - vNow);
  until False;
  FDone := True;
  FWant := RALPollIn;
end;

function TRALTLSChannel.HandshakeStep: boolean;
var
  vRes: Integer;
begin
  Result := FDone;
  if Result then
    Exit;
  ERR_clear_error;
  if FContext.Role = mtrClient then
    vRes := SSL_connect(FSSL)
  else
    vRes := SSL_accept(FSSL);
  if vRes = 1 then
  begin
    FDone := True;
    FWant := RALPollIn;
    Result := True;
    Exit;
  end;
  if CheckIO(vRes, 'handshake') <> RALSocketWouldBlock then
    raise ERALTLSError.Create(ecTLSClosed);
end;

function TRALTLSChannel.PeerClosedCleanly: boolean;
begin
  // SSL_RECEIVED_SHUTDOWN
  Result := Assigned(SSL_get_shutdown) and ((SSL_get_shutdown(FSSL) and 2) <> 0);
end;

function TRALTLSChannel.HasBuffered: boolean;
begin
  Result := FDone and (SSL_pending(FSSL) > 0);
end;

/// The DER of the peer certificate of ASSL, or empty.
function CertificateDER(ASSL: Pointer): TBytes;
var
  vCert: Pointer;
  vLen: Integer;
  vPtr: Pointer;
begin
  Result := nil;
  vCert := SSL_get1_peer_certificate(ASSL);
  if vCert = nil then
    Exit;
  try
    vLen := i2d_X509(vCert, nil);
    if vLen <= 0 then
      Exit;
    SetLength(Result, vLen);
    vPtr := @Result[0];
    i2d_X509(vCert, @vPtr);
  finally
    X509_free(vCert);
  end;
end;

function TRALTLSChannel.PeerCertificateDER: TBytes;
begin
  Result := CertificateDER(FSSL);
end;

/// The peer certificate of ASSL as TRALClient describes it.
function CertificateOf(ASSL: Pointer): TRALCertInfo;
type
  TTm = record
    /// The parts of a struct tm.
    tm_sec, tm_min, tm_hour, tm_mday, tm_mon, tm_year, tm_wday, tm_yday, tm_isdst: Integer;
    /// tm_gmtoff and tm_zone on some systems.
    tm_pad: array[0..7] of Integer; // tm_gmtoff and tm_zone on some systems
  end;
var
  vCert, vBN: Pointer;
  vBuf: array[0..511] of AnsiChar;
  vHex: PAnsiChar;
  vDER: TBytes;
  vSHA: TRALSHA2_32;
  vDigest: TBytes;
  vInt: IntegerRAL;
  vResult: NativeInt;
  vTm: TTm;

  function TmToDate(const ATm: TTm): TDateTime;
  begin
    Result := EncodeDate(ATm.tm_year + 1900, ATm.tm_mon + 1, ATm.tm_mday) +
              EncodeTime(ATm.tm_hour, ATm.tm_min, ATm.tm_sec, 0);
  end;

begin
  Result := RALEmptyCertInfo;
  vDER := CertificateDER(ASSL);
  if vDER <> nil then
  begin
    vSHA := TRALSHA2_32.Create;
    try
      vSHA.HashBegin;
      vSHA.HashUpdate(@vDER[0], Length(vDER));
      vDigest := vSHA.HashEnd;
      Result.Fingerprint := '';
      for vInt := 0 to High(vDigest) do
        Result.Fingerprint := Result.Fingerprint + StringRAL(IntToHex(vDigest[vInt], 2));
    finally
      vSHA.Free;
    end;
  end;
  vCert := SSL_get1_peer_certificate(ASSL);
  if vCert <> nil then
  try
    FillChar(vBuf, SizeOf(vBuf), 0);
    X509_NAME_oneline(X509_get_subject_name(vCert), @vBuf[0], SizeOf(vBuf));
    Result.Subject := StringRAL(AnsiString(PAnsiChar(@vBuf[0])));
    FillChar(vBuf, SizeOf(vBuf), 0);
    X509_NAME_oneline(X509_get_issuer_name(vCert), @vBuf[0], SizeOf(vBuf));
    Result.Issuer := StringRAL(AnsiString(PAnsiChar(@vBuf[0])));
    vBN := ASN1_INTEGER_to_BN(X509_get_serialNumber(vCert), nil);
    if vBN <> nil then
    begin
      vHex := BN_bn2hex(vBN);
      if vHex <> nil then
      begin
        Result.SerialNumber := StringRAL(AnsiString(vHex));
        CRYPTO_free(vHex, nil, 0);
      end;
      BN_free(vBN);
    end;
    FillChar(vTm, SizeOf(vTm), 0);
    if ASN1_TIME_to_tm(X509_get0_notBefore(vCert), @vTm) = 1 then
      Result.NotBefore := TmToDate(vTm);
    FillChar(vTm, SizeOf(vTm), 0);
    if ASN1_TIME_to_tm(X509_get0_notAfter(vCert), @vTm) = 1 then
      Result.NotAfter := TmToDate(vTm);
  finally
    X509_free(vCert);
  end;
  vResult := SSL_get_verify_result(ASSL);
  Result.Trusted := (vResult = X509_V_OK) and (vDER <> nil);
  if vDER = nil then
    Result.Error := StringRAL(emTLSNoCertificate)
  else if vResult <> X509_V_OK then
    Result.Error := StringRAL(AnsiString(X509_verify_cert_error_string(vResult)));
end;

function TRALTLSChannel.PeerCertificate: TRALCertInfo;
begin
  Result := CertificateOf(FSSL);
end;

function TRALTLSChannel.Read(var ABuffer; ACount: IntegerRAL): IntegerRAL;
var
  vRes: Integer;
begin
  if not FDone then
  begin
    Result := RALSocketWouldBlock;
    Exit;
  end;
  ERR_clear_error;
  vRes := SSL_read(FSSL, @ABuffer, ACount);
  if vRes > 0 then
  begin
    FWant := RALPollIn;
    Result := vRes;
  end
  else
    Result := CheckIO(vRes, 'SSL_read');
end;

function TRALTLSChannel.SelectedALPN: StringRAL;
var
  vData: PByte;
  vLen: Cardinal;
begin
  Result := '';
  vData := nil;
  vLen := 0;
  SSL_get0_alpn_selected(FSSL, vData, vLen);
  if (vData <> nil) and (vLen > 0) then
  begin
    SetLength(Result, vLen);
    Move(vData^, Pointer(Result)^, vLen);
  end;
end;

function TRALTLSChannel.ServerName: StringRAL;
var
  vName: PAnsiChar;
begin
  Result := '';
  if not Assigned(SSL_get_servername) then
    Exit;
  vName := SSL_get_servername(FSSL, TLSEXT_NAMETYPE_host_name);
  if vName <> nil then
    Result := StringRAL(AnsiString(vName));
end;

function TRALTLSChannel.SessionReused: boolean;
begin
  Result := FDone and Assigned(SSL_session_reused) and (SSL_session_reused(FSSL) = 1);
end;

function TRALTLSChannel.NegotiatedGroup: StringRAL;
var
  vId: NativeInt;
  vName: PAnsiChar;
begin
  Result := '';
  if not FDone then
    Exit;
  vId := SSL_ctrl(FSSL, SSL_CTRL_GET_NEGOTIATED_GROUP, 0, nil);
  if vId <= 0 then
    Exit;
  if Assigned(SSL_group_to_name) then
  begin
    vName := SSL_group_to_name(FSSL, Integer(vId));
    if vName <> nil then
    begin
      Result := StringRAL(AnsiString(vName));
      Exit;
    end;
  end;
  Result := StringRAL(IntToStr(vId));
end;

function TRALTLSChannel.VersionName: StringRAL;
begin
  Result := StringRAL(AnsiString(SSL_get_version(FSSL)));
end;

function TRALTLSChannel.WantedEvents: Word;
begin
  Result := FWant;
end;

function TRALTLSChannel.Write(const ABuffer; ACount: IntegerRAL): IntegerRAL;
var
  vRes: Integer;
begin
  if not FDone then
  begin
    Result := RALSocketWouldBlock;
    Exit;
  end;
  if ACount = 0 then
  begin
    Result := 0;
    Exit;
  end;
  ERR_clear_error;
  vRes := SSL_write(FSSL, @ABuffer, ACount);
  if vRes > 0 then
    Result := vRes
  else
  begin
    Result := CheckIO(vRes, 'SSL_write');
    if Result = 0 then
      raise ERALSocketError.CreateCode(0, emSocketClosed);
  end;
end;

{ TRALDTLSSession }

const
  /// OpenSSL BIO_CTRL_PENDING.
  BIO_CTRL_PENDING = 10;
  /// OpenSSL SSL_CTRL_SET_MTU.
  SSL_CTRL_SET_MTU = 17;
  /// OpenSSL DTLS_CTRL_HANDLE_TIMEOUT.
  DTLS_CTRL_HANDLE_TIMEOUT = 74;

constructor TRALDTLSSession.Create(AContext: TRALTLSContext; AServer: boolean;
  const AServerName: StringRAL; const APeer: StringRAL);
var
  vHost: AnsiString;
begin
  inherited Create;
  FContext := AContext;
  FServer := AServer;
  FPeer := APeer;
  FSSL := SSL_new(AContext.Handle);
  if FSSL = nil then
    RaiseTLS('SSL_new');
  // the session behind the SSL, for the cookie callbacks
  SSL_set_ex_data(FSSL, 0, Self);
  FRead := BIO_new(BIO_s_mem());
  FWrite := BIO_new(BIO_s_mem());
  SSL_set_bio(FSSL, FRead, FWrite);
  // memory has no MTU to ask: the usual Ethernet payload, less headers
  SSL_ctrl(FSSL, SSL_CTRL_SET_MTU, 1200, nil);
  if AServer then
    SSL_set_accept_state(FSSL)
  else
  begin
    SSL_set_connect_state(FSSL);
    vHost := AnsiString(AServerName);
    if vHost <> '' then
    begin
      if RALIsIPAddress(StringRAL(vHost), rimIPv4) or RALIsIPAddress(StringRAL(vHost), rimIPv6) then
        X509_VERIFY_PARAM_set1_ip_asc(SSL_get0_param(FSSL), PAnsiChar(vHost))
      else
      begin
        SSL_ctrl(FSSL, SSL_CTRL_SET_TLSEXT_HOSTNAME, TLSEXT_NAMETYPE_host_name, PAnsiChar(vHost));
        SSL_set1_host(FSSL, PAnsiChar(vHost));
      end;
    end;
    Step; // the ClientHello
  end;
end;

destructor TRALDTLSSession.Destroy;
begin
  if FSSL <> nil then
    SSL_free(FSSL); // frees both BIOs
  inherited Destroy;
end;

procedure TRALDTLSSession.Step;
var
  vRes, vError: Integer;
begin
  if FDone then
    Exit;
  ERR_clear_error;
  vRes := SSL_do_handshake(FSSL);
  if vRes = 1 then
  begin
    FDone := True;
    Exit;
  end;
  vError := SSL_get_error(FSSL, vRes);
  if (vError <> SSL_ERROR_WANT_READ) and (vError <> SSL_ERROR_WANT_WRITE) then
    RaiseTLS('DTLS');
end;

procedure TRALDTLSSession.Feed(const ADatagram: TBytes; APlain: TList);
var
  vBuf: array[0..65535] of Byte;
  vRes: Integer;
  vData: TRALDTLSPlain;
begin
  if ADatagram <> nil then
    BIO_write(FRead, @ADatagram[0], Length(ADatagram));
  if not FDone then
  begin
    Step;
    if not FDone then
      Exit;
  end;
  repeat
    ERR_clear_error;
    vRes := SSL_read(FSSL, @vBuf[0], SizeOf(vBuf));
    if vRes > 0 then
    begin
      vData := TRALDTLSPlain.Create;
      SetLength(vData.Data, vRes);
      Move(vBuf[0], vData.Data[0], vRes);
      APlain.Add(vData);
    end;
  until vRes <= 0;
  ERR_clear_error;
end;

function TRALDTLSSession.PeerCertificate: TRALCertInfo;
begin
  Result := CertificateOf(FSSL);
end;

function TRALDTLSSession.Seal(const APlain: TBytes): TBytes;
begin
  if (not FDone) or (APlain = nil) then
  begin
    Result := nil;
    Exit;
  end;
  ERR_clear_error;
  if SSL_write(FSSL, @APlain[0], Length(APlain)) <= 0 then
    RaiseTLS('SSL_write');
  Result := TakeOutput;
end;

function TRALDTLSSession.TakeOutput: TBytes;
var
  vPending: NativeInt;
begin
  Result := nil;
  vPending := BIO_ctrl(FWrite, BIO_CTRL_PENDING, 0, nil);
  if vPending <= 0 then
    Exit;
  SetLength(Result, vPending);
  BIO_read(FWrite, @Result[0], vPending);
end;

procedure TRALDTLSSession.Tick;
begin
  if not FDone then
    SSL_ctrl(FSSL, DTLS_CTRL_HANDLE_TIMEOUT, 0, nil);
end;

{ TRALTLSSession }

constructor TRALTLSSession.Create(AContext: TRALTLSContext; AServer: boolean;
  const AServerName: StringRAL);
var
  vHost: AnsiString;
  vWire: TBytes;
begin
  inherited Create;
  FContext := AContext;
  FServer := AServer;
  FSSL := SSL_new(AContext.Handle);
  if FSSL = nil then
    RaiseTLS('SSL_new');
  FRead := BIO_new(BIO_s_mem());
  FWrite := BIO_new(BIO_s_mem());
  SSL_set_bio(FSSL, FRead, FWrite);
  if AServer then
    SSL_set_accept_state(FSSL)
  else
  begin
    SSL_set_connect_state(FSSL);
    if AContext.ALPN <> '' then
    begin
      vWire := ALPNWire(AContext.ALPN);
      if vWire <> nil then
        SSL_set_alpn_protos(FSSL, @vWire[0], Length(vWire));
    end;
    vHost := AnsiString(AServerName);
    if vHost <> '' then
    begin
      if RALIsIPAddress(StringRAL(vHost), rimIPv4) or RALIsIPAddress(StringRAL(vHost), rimIPv6) then
        X509_VERIFY_PARAM_set1_ip_asc(SSL_get0_param(FSSL), PAnsiChar(vHost))
      else
      begin
        SSL_ctrl(FSSL, SSL_CTRL_SET_TLSEXT_HOSTNAME, TLSEXT_NAMETYPE_host_name, PAnsiChar(vHost));
        SSL_set1_host(FSSL, PAnsiChar(vHost));
      end;
    end;
    Step; // the ClientHello
  end;
end;

destructor TRALTLSSession.Destroy;
begin
  if FSSL <> nil then
    SSL_free(FSSL); // frees both BIOs
  inherited Destroy;
end;

function TRALTLSSession.Available: IntegerRAL;
begin
  Result := FPlainLen - FPlainPos;
end;

procedure TRALTLSSession.Step;
var
  vRes, vError: Integer;
begin
  if FDone then
    Exit;
  ERR_clear_error;
  vRes := SSL_do_handshake(FSSL);
  if vRes = 1 then
  begin
    FDone := True;
    Exit;
  end;
  vError := SSL_get_error(FSSL, vRes);
  if (vError <> SSL_ERROR_WANT_READ) and (vError <> SSL_ERROR_WANT_WRITE) then
    RaiseTLS('TLS handshake');
end;

procedure TRALTLSSession.Pull;
var
  vRes, vError: Integer;
begin
  repeat
    if Length(FPlain) - FPlainLen < 16384 then
    begin
      if FPlainPos > 0 then
      begin
        Move(FPlain[FPlainPos], FPlain[0], FPlainLen - FPlainPos);
        Dec(FPlainLen, FPlainPos);
        FPlainPos := 0;
      end;
      if Length(FPlain) - FPlainLen < 16384 then
        SetLength(FPlain, FPlainLen + 65536);
    end;
    ERR_clear_error;
    vRes := SSL_read(FSSL, @FPlain[FPlainLen], Length(FPlain) - FPlainLen);
    if vRes > 0 then
      Inc(FPlainLen, vRes)
    else
    begin
      vError := SSL_get_error(FSSL, vRes);
      case vError of
        SSL_ERROR_WANT_READ, SSL_ERROR_WANT_WRITE: ;
        SSL_ERROR_ZERO_RETURN: FClosed := True;
        SSL_ERROR_SYSCALL: FClosed := True;
      else
        RaiseTLS('TLS read');
      end;
    end;
  until vRes <= 0;
  ERR_clear_error;
end;

procedure TRALTLSSession.Feed(const AData; ACount: IntegerRAL);
begin
  if ACount > 0 then
    BIO_write(FRead, @AData, ACount);
  if not FDone then
  begin
    Step;
    if not FDone then
      Exit;
  end;
  Pull;
end;

function TRALTLSSession.Read(var ABuffer; ACount: IntegerRAL): IntegerRAL;
begin
  Result := FPlainLen - FPlainPos;
  if Result > ACount then
    Result := ACount;
  if Result <= 0 then
  begin
    Result := 0;
    Exit;
  end;
  Move(FPlain[FPlainPos], ABuffer, Result);
  Inc(FPlainPos, Result);
  if FPlainPos = FPlainLen then
  begin
    FPlainPos := 0;
    FPlainLen := 0;
  end;
end;

function TRALTLSSession.Write(const ABuffer; ACount: IntegerRAL): IntegerRAL;
var
  vRes: Integer;
begin
  Result := 0;
  if (not FDone) or (ACount <= 0) then
    Exit;
  ERR_clear_error;
  vRes := SSL_write(FSSL, @ABuffer, ACount);
  if vRes <= 0 then
    RaiseTLS('TLS write');
  Result := vRes;
end;

procedure TRALTLSSession.Shutdown;
begin
  if FDone then
  begin
    ERR_clear_error;
    SSL_shutdown(FSSL);
    ERR_clear_error;
  end;
end;

function TRALTLSSession.TakeOutput: TBytes;
var
  vPending: NativeInt;
begin
  Result := nil;
  vPending := BIO_ctrl(FWrite, BIO_CTRL_PENDING, 0, nil);
  if vPending <= 0 then
    Exit;
  SetLength(Result, vPending);
  BIO_read(FWrite, @Result[0], vPending);
end;

function TRALTLSSession.PeerCertificate: TRALCertInfo;
begin
  Result := CertificateOf(FSSL);
end;

function TRALTLSSession.SelectedALPN: StringRAL;
var
  vData: PByte;
  vLen: Cardinal;
begin
  Result := '';
  vData := nil;
  vLen := 0;
  SSL_get0_alpn_selected(FSSL, vData, vLen);
  if (vData <> nil) and (vLen > 0) then
  begin
    SetLength(Result, vLen);
    Move(vData^, Pointer(Result)^, vLen);
  end;
end;

function TRALTLSSession.ServerName: StringRAL;
var
  vName: PAnsiChar;
begin
  Result := '';
  if not Assigned(SSL_get_servername) then
    Exit;
  vName := SSL_get_servername(FSSL, TLSEXT_NAMETYPE_host_name);
  if vName <> nil then
    Result := StringRAL(AnsiString(vName));
end;

function TRALTLSSession.SessionReused: boolean;
begin
  Result := FDone and Assigned(SSL_session_reused) and (SSL_session_reused(FSSL) = 1);
end;

function TRALTLSSession.NegotiatedGroup: StringRAL;
var
  vId: NativeInt;
  vName: PAnsiChar;
begin
  Result := '';
  if not FDone then
    Exit;
  vId := SSL_ctrl(FSSL, SSL_CTRL_GET_NEGOTIATED_GROUP, 0, nil);
  if vId <= 0 then
    Exit;
  if Assigned(SSL_group_to_name) then
  begin
    vName := SSL_group_to_name(FSSL, Integer(vId));
    if vName <> nil then
    begin
      Result := StringRAL(AnsiString(vName));
      Exit;
    end;
  end;
  Result := StringRAL(IntToStr(vId));
end;

function TRALTLSSession.VersionName: StringRAL;
begin
  Result := StringRAL(AnsiString(SSL_get_version(FSSL)));
end;

initialization
  GLock := TCriticalSection.Create;
  GSessions := TRALTLSSessionCache.Create;

finalization
  FreeAndNil(GSessions);
  FreeAndNil(GSSL);
  FreeAndNil(GCrypto);
  FreeAndNil(GLock);

end.
