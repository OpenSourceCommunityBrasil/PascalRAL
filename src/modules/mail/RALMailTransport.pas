{ The connection the mailbox clients (IMAP, POP3) share: a socket, TLS from the start
  or on request with the client's certificate rule, buffered reading of lines and
  counted bytes, and the SASL initial responses. }
unit RALMailTransport;

{$I ..\..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}

interface

uses
  Classes, SysUtils,
  RALTypes, RALConsts, RALBase64, RALExceptions, RALErrorCodes, RALClient, RALSocket, RALTLS;

const
  { Default MaxLineLength of the mail clients: the longest line (with the literals
    an IMAP answer keeps in memory) a server may send, 16 MB - a SEARCH answer
    of two million UIDs fits. }
  RALMailMaxLineLength = 16 * 1024 * 1024;

type
  /// The exception class a link raises, so each protocol keeps its own.
  ERALMailErrorClass = class of ERALException;

  { One connection of a mail client: written and read on the caller's thread.
    Lines end in CRLF (a bare LF is accepted); what is read past a line stays
    buffered for the next read, and a line is taken from where the last one
    ended (no byte moves per line). }
  TRALMailLink = class
  private
    /// Bytes received: FBuffer[FStart..FCount - 1] are not consumed yet.
    FBuffer: TBytes;
    /// The channel on top: the socket's, or TLS over it.
    FChannel: TRALChannel;
    /// The end of the bytes received in FBuffer.
    FCount: IntegerRAL;
    /// What a failure raises.
    FErrorClass: ERALMailErrorClass;
    /// The host connected to (for the certificate check).
    FHost: StringRAL;
    FMaxLineLength: IntegerRAL;
    /// The component that owns the link (sender of the certificate check).
    FOwner: TObject;
    /// Milliseconds a read may wait.
    FReadTimeout: IntegerRAL;
    /// The socket under the channel.
    FSocket: TRALSocket;
    /// The client's TLS settings.
    FSSL: TRALSocketSSL;
    /// The first byte of FBuffer not consumed yet.
    FStart: IntegerRAL;
    /// The TLS context of the connection, when TLS is on.
    FTLSContext: TRALTLSContext;

    /// Drops the bytes buffered; a buffer a long line grew goes back to its first size.
    procedure Clear;
    /// Raises AMessage as the protocol's error.
    procedure Fail(const AMessage: StringRAL);
    /// Reads more bytes into the buffer; raises on a close or a timeout.
    procedure Fill;
  public
    { A link raising AErrorClass, checking certificates by ASSL's rule with
      AOwner as the sender. }
    constructor Create(AOwner: TObject; ASSL: TRALSocketSSL; AErrorClass: ERALMailErrorClass);
    destructor Destroy; override;

    /// Closes the connection, without a word to the server.
    procedure Close;
    { Whether the server already closed an idle connection (something to read
      before any command was sent): a kept connection is then reopened. }
    function ClosedByServer: Boolean;
    /// Connects to AHost:APort within ATimeout milliseconds.
    procedure Connect(const AHost: StringRAL; APort, ATimeout: IntegerRAL);
    /// Whether a connection is open.
    function Connected: Boolean;
    { Whether something can be read within ATimeout milliseconds, without
      closing the connection when nothing comes (IMAP IDLE waits with it). }
    function Readable(ATimeout: IntegerRAL): Boolean;
    /// Reads ACount bytes into AStream (a literal of IMAP, for example).
    procedure ReadBytes(AStream: TStream; ACount: Int64); overload;
    /// Reads ACount bytes as they are (a literal kept in memory).
    function ReadBytes(ACount: IntegerRAL): RawByteString; overload;
    { Reads one line, without its CRLF; a line longer than MaxLineLength closes the
      connection and raises ecMailLineTooLong. }
    function ReadLine: RawByteString;
    { Starts TLS over the connection and checks the server's certificate; what was
      buffered in clear is dropped. }
    procedure StartTLS(ATimeout: IntegerRAL);
    /// Whether the connection runs over TLS.
    function TLSActive: Boolean;
    /// The TLS version in use ('TLSv1.3'), or empty without TLS.
    function TLSVersion: StringRAL;
    /// Writes ASize bytes of AData.
    procedure Write(const AData; ASize: IntegerRAL); overload;
    /// Writes AText as it is.
    procedure Write(const AText: RawByteString); overload;
    /// Writes the rest of AStream.
    procedure Write(AStream: TStream); overload;

    /// The longest line ReadLine takes, in bytes; 0 = no limit.
    property MaxLineLength: IntegerRAL read FMaxLineLength write FMaxLineLength;
    /// Milliseconds a read waits before it fails.
    property ReadTimeout: IntegerRAL read FReadTimeout write FReadTimeout;
  end;

/// The SASL PLAIN initial response of AUser and APassword, in base64 (RFC 4616).
function RALSASLPlain(const AUser, APassword: StringRAL): StringRAL;
/// The XOAUTH2 initial response of AUser and the access token AToken, in base64.
function RALSASLXOAuth2(const AUser, AToken: StringRAL): StringRAL;
{ The OAUTHBEARER initial response (RFC 7628) of AUser and AToken for AHost:APort,
  in base64. }
function RALSASLOAuthBearer(const AUser, AToken, AHost: StringRAL; APort: IntegerRAL): StringRAL;

implementation

function RALSASLPlain(const AUser, APassword: StringRAL): StringRAL;
begin
  Result := TRALBase64.Encode(#0 + AUser + #0 + APassword);
end;

function RALSASLXOAuth2(const AUser, AToken: StringRAL): StringRAL;
begin
  Result := TRALBase64.Encode('user=' + AUser + #1'auth=Bearer ' + AToken + #1#1);
end;

function RALSASLOAuthBearer(const AUser, AToken, AHost: StringRAL; APort: IntegerRAL): StringRAL;
begin
  Result := TRALBase64.Encode('n,a=' + AUser + ','#1'host=' + AHost + #1'port=' +
    StringRAL(IntToStr(APort)) + #1'auth=Bearer ' + AToken + #1#1);
end;

const
  /// The first size of the read buffer, and the one it shrinks back to.
  cBufferSize = 16384;
  /// A buffer grown past this goes back to cBufferSize once it is empty.
  cShrinkAbove = 65536;
  /// UTF-8's code page (CP_UTF8 is not declared on every compiler of the floor).
  cUTF8 = 65001;

{ TRALMailLink }

constructor TRALMailLink.Create(AOwner: TObject; ASSL: TRALSocketSSL;
  AErrorClass: ERALMailErrorClass);
begin
  inherited Create;
  FOwner := AOwner;
  FSSL := ASSL;
  FErrorClass := AErrorClass;
  FReadTimeout := 60000;
  FMaxLineLength := RALMailMaxLineLength;
  SetLength(FBuffer, cBufferSize);
end;

procedure TRALMailLink.Clear;
begin
  FStart := 0;
  FCount := 0;
  if Length(FBuffer) > cShrinkAbove then
    SetLength(FBuffer, cBufferSize);
end;

destructor TRALMailLink.Destroy;
begin
  Close;
  inherited Destroy;
end;

procedure TRALMailLink.Fail(const AMessage: StringRAL);
begin
  raise FErrorClass.Create(string(AMessage));
end;

procedure TRALMailLink.Close;
begin
  // the TLS channel frees the plain one under it; the socket is the link's
  FreeAndNil(FChannel);
  FreeAndNil(FSocket);
  FreeAndNil(FTLSContext);
  Clear;
end;

procedure TRALMailLink.Connect(const AHost: StringRAL; APort, ATimeout: IntegerRAL);
begin
  Close;
  FHost := AHost;
  FSocket := TRALSocket.Create;
  try
    FSocket.Connect(AHost, APort, ATimeout);
    FChannel := TRALSocketChannel.Create(FSocket, False);
  except
    Close;
    raise;
  end;
end;

function TRALMailLink.Connected: Boolean;
begin
  Result := FChannel <> nil;
end;

function TRALMailLink.ClosedByServer: Boolean;
begin
  Result := Connected and (FStart = FCount) and not FChannel.HasBuffered and
    ((FSocket.WaitFor(RALPollIn, 0) and RALPollIn) <> 0);
end;

procedure TRALMailLink.StartTLS(ATimeout: IntegerRAL);
var
  vTLS: TRALTLSChannel;
  vCert: TRALCertInfo;
  vName: StringRAL;
begin
  FreeAndNil(FTLSContext);
  FTLSContext := TRALTLSContext.Create(mtrClient);
  FTLSContext.SetMinVersion(FSSL.MinVersion);
  FTLSContext.Groups := FSSL.Groups;
  if not FSSL.UseTLSLayer(FTLSContext) then
  begin
    FTLSContext.LoadSystemCAs;
    if FSSL.CAFile <> '' then
      FTLSContext.LoadCAFile(FSSL.CAFile);
    if FSSL.CertFile <> '' then
      FTLSContext.UseCertificateFiles(FSSL.CertFile, FSSL.KeyFile, FSSL.KeyPassword);
  end;
  { what was buffered in clear does not count after the handshake (RFC 3207 4.2,
    2595 4): a reply injected behind the go-ahead is dropped (CVE-2011-0411) }
  Clear;
  vTLS := TRALTLSChannel.Create(FChannel, FTLSContext);
  FChannel := vTLS;
  vName := FSSL.ServerName;
  if vName = '' then
    vName := FHost;
  vTLS.Handshake(vName, ATimeout);
  vCert := vTLS.PeerCertificate;
  if not RALTLSAcceptCertificate(FOwner, FSSL, nil, vCert, FHost, FSocket.PeerPort) then
    Fail(StringRAL(Format(emMailCertRefused, [string(vCert.Error)])));
end;

function TRALMailLink.TLSActive: Boolean;
begin
  Result := FChannel is TRALTLSChannel;
end;

function TRALMailLink.TLSVersion: StringRAL;
begin
  if TLSActive then
    Result := TRALTLSChannel(FChannel).VersionName
  else
    Result := '';
end;

procedure TRALMailLink.Fill;
var
  vRead: IntegerRAL;
begin
  if FChannel = nil then
    Fail(StringRAL(emMailNotConnected));
  if FCount = Length(FBuffer) then
  begin
    { the bytes not consumed go to the front only when that frees as much as it
      moves (each byte moves at most once per line), else the buffer grows }
    if FStart = FCount then
      Clear
    else if FStart >= FCount - FStart then
    begin
      Move(FBuffer[FStart], FBuffer[0], FCount - FStart);
      Dec(FCount, FStart);
      FStart := 0;
    end
    else
      SetLength(FBuffer, Length(FBuffer) * 2);
  end;
  vRead := FChannel.ReadWait(FBuffer[FCount], Length(FBuffer) - FCount, FReadTimeout);
  if vRead <= 0 then
  begin
    Close;
    if vRead = 0 then
      Fail(StringRAL(emMailClosed))
    else
      Fail(StringRAL(emMailTimeout));
  end;
  Inc(FCount, vRead);
end;

function TRALMailLink.ReadLine: RawByteString;
var
  vInt, vScanned, vLength: IntegerRAL;
begin
  Result := '';
  // bytes after FStart already searched for the line end (Fill may move FStart)
  vScanned := 0;
  repeat
    for vInt := FStart + vScanned to FCount - 1 do
      if FBuffer[vInt] = 10 then
      begin
        vLength := vInt - FStart;
        if (vLength > 0) and (FBuffer[vInt - 1] = 13) then
          Dec(vLength);
        SetLength(Result, vLength);
        if vLength > 0 then
        begin
          Move(FBuffer[FStart], Result[1], vLength);
          // mail text is UTF-8: a string made of it decodes it so, not by the ANSI page
          SetCodePage(Result, cUTF8, False);
        end;
        FStart := vInt + 1;
        if FStart = FCount then
          Clear;
        Exit;
      end;
    vScanned := FCount - FStart;
    if (FMaxLineLength > 0) and (vScanned > FMaxLineLength) then
    begin
      // a server sending bytes without an end holds no more memory than this
      Close;
      raise FErrorClass.CreateFmt(ecMailLineTooLong, [FMaxLineLength]);
    end;
    Fill;
  until False;
end;

function TRALMailLink.Readable(ATimeout: IntegerRAL): Boolean;
begin
  Result := Connected and ((FCount > FStart) or FChannel.HasBuffered or
    ((FSocket.WaitFor(RALPollIn, ATimeout) and RALPollIn) <> 0));
end;

procedure TRALMailLink.ReadBytes(AStream: TStream; ACount: Int64);
var
  vTake: IntegerRAL;
begin
  while ACount > 0 do
  begin
    if FStart = FCount then
      Fill;
    vTake := FCount - FStart;
    if vTake > ACount then
      vTake := IntegerRAL(ACount);
    if AStream <> nil then
      AStream.WriteBuffer(FBuffer[FStart], vTake);
    Inc(FStart, vTake);
    Dec(ACount, vTake);
    if FStart = FCount then
      Clear;
  end;
end;

function TRALMailLink.ReadBytes(ACount: IntegerRAL): RawByteString;
var
  vDone, vTake: IntegerRAL;
begin
  Result := '';
  SetLength(Result, ACount);
  if ACount > 0 then
    SetCodePage(Result, cUTF8, False);
  vDone := 0;
  while vDone < ACount do
  begin
    if FStart = FCount then
      Fill;
    vTake := FCount - FStart;
    if vTake > ACount - vDone then
      vTake := ACount - vDone;
    Move(FBuffer[FStart], Result[vDone + 1], vTake);
    Inc(FStart, vTake);
    Inc(vDone, vTake);
    if FStart = FCount then
      Clear;
  end;
end;

procedure TRALMailLink.Write(const AData; ASize: IntegerRAL);
begin
  if FChannel = nil then
    Fail(StringRAL(emMailNotConnected));
  if ASize > 0 then
    FChannel.WriteAll(AData, ASize, FReadTimeout);
end;

procedure TRALMailLink.Write(const AText: RawByteString);
begin
  Write(Pointer(AText)^, Length(AText));
end;

procedure TRALMailLink.Write(AStream: TStream);
var
  vBlock: TBytes;
  vRead: IntegerRAL;
begin
  if FChannel = nil then
    Fail(StringRAL(emMailNotConnected));
  SetLength(vBlock, 65536);
  repeat
    vRead := AStream.Read(vBlock[0], Length(vBlock));
    if vRead > 0 then
      FChannel.WriteAll(vBlock[0], vRead, FReadTimeout);
  until vRead <= 0;
end;

end.
