{ The TLS terminator (PLANO_SSL_UNIFICADO, mode B): it listens on the public
  port, ends TLS there with the profile of a TLS layer and copies the bytes,
  plain, to and from a port of the same machine where an engine without TLS of
  its own (or a toy TCP server) listens. It does not read the protocol, so it
  serves HTTP/1.1, WebSocket and anything else over TCP.

  What the engine behind sees: the terminator's address (127.0.0.1) as the
  peer, and no certificate of the client. Do not trust the loopback in a
  TRALForwardedPlugin when a terminator stands in front: a client could forge
  X-Forwarded-For. A side that ends takes the other down once what it was
  sent has been written (a half-close is not kept). }
unit RALTLSTerminator;

{$I ..\..\core\PascalRAL.inc}

interface

uses
  Classes, SysUtils, SyncObjs,
  RALTypes, RALSocket, RALSocketLoop, RALTLS, RALTLSLayer;

type
  /// The terminator.
  TRALTLSTerminator = class
  private
    FALPN: StringRAL;
    FBackendHost: StringRAL;
    FBackendPort: IntegerRAL;
    FContext: TRALTLSContext;
    { the contexts a reload replaced: connections still use them }
    FRetired: array of TRALTLSContext;
    FContextLock: TCriticalSection;
    FHandshakeTimeout: IntegerRAL;
    FLayer: IRALTLSLayer;
    FListener: TRALSocket;
    FLoop: TRALSocketLoop;
    FMaxConnections: IntegerRAL;
    FPeerLock: TCriticalSection;
    FPeers: TStringList;
    FThreadCount: IntegerRAL;

    procedure Accept(ASocket: TRALSocket; ATag: IntegerRAL);
    procedure ForgetPeer(ALocalPort: IntegerRAL);
    function GetActive: boolean;
    function GetConnectionCount: IntegerRAL;
  public
    /// A terminator that serves the profile of ALayer.
    constructor Create(const ALayer: IRALTLSLayer);
    destructor Destroy; override;

    { The client whose connection the backend side with this local port carries }
    function PeerOf(ABackendPort: IntegerRAL; out AAddress: StringRAL;
      out APort: IntegerRAL): boolean;
    procedure RememberPeer(ALocalPort: IntegerRAL; const AAddress: StringRAL;
      APort: IntegerRAL);
    { Listens on APort of ABindAddress ('' for every address; 0 for a port the
      system picks, which is returned) and forwards to ABackendPort }
    function Start(const ABindAddress: StringRAL; APort,
      ABackendPort: IntegerRAL): IntegerRAL;
    /// Stops accepting, drops the connections and frees the context.
    procedure Stop;
    { A new context of the layer's profile for the connections to come; the
      open ones keep theirs }
    procedure ReloadContext;

    /// Protocols the clients may choose by ALPN, comma separated ('http/1.1').
    property ALPN: StringRAL read FALPN write FALPN;
    /// Active.
    property Active: boolean read GetActive;
    /// Where the plain side goes ('127.0.0.1').
    property BackendHost: StringRAL read FBackendHost write FBackendHost;
    /// Connections open now, both sides counted.
    property ConnectionCount: IntegerRAL read GetConnectionCount;
    /// Milliseconds a client has to finish the handshake and a backend to connect.
    property HandshakeTimeout: IntegerRAL read FHandshakeTimeout write FHandshakeTimeout;
    /// Connections kept at once; a new one is closed beyond it (0 = no limit, 10000 by default).
    property MaxConnections: IntegerRAL read FMaxConnections write FMaxConnections;
    /// Poll threads (0: one per processor).
    property ThreadCount: IntegerRAL read FThreadCount write FThreadCount;
  end;

implementation

uses
  RALExceptions, RALTools;

const
  cChunk = 16384;
  cHighWater = 262144;

type
  TTermState = (tsHandshake, tsConnecting, tsOpen);

  { The client behind a backend connection. }
  TTermPeer = class
    Address: StringRAL;
    Port: IntegerRAL;
  end;

  { One side of a copied connection: the client's (TLS) or the backend's (plain). }
  TTermSide = class(TRALSocketLoopConnection)
  private
    FBackendAddress: TRALSocketAddress;
    FDeadline: Int64RAL;
    FEnded: boolean;
    FIsClient: boolean;
    FLocalPort: IntegerRAL;
    FOwner: TRALTLSTerminator;
    FPeer: TTermSide;
    FPending: TBytes;
    FPendingLen: IntegerRAL;
    FPendingPos: IntegerRAL;
    FState: TTermState;
    FTLS: TRALTLSChannel;

    procedure Append(const AData; ACount: IntegerRAL);
    function Backlog: IntegerRAL;
    procedure OpenBackend;
    procedure PumpIn;
  protected
    procedure Closed; override;
  public
    constructor Create(AOwner: TRALTLSTerminator; ASocket: TRALSocket;
      AClient: boolean);
    destructor Destroy; override;

    function FlushOutput: boolean; override;
    function HasOutput: boolean; override;
    function PollEvents: Word; override;
    procedure Serve(ANow: Int64RAL); override;
  end;

function PeerKey(APort: IntegerRAL): string;
begin
  Result := Format('%.6d', [APort]);
end;

{ TTermSide }

constructor TTermSide.Create(AOwner: TRALTLSTerminator; ASocket: TRALSocket;
  AClient: boolean);
begin
  inherited Create;
  FOwner := AOwner;
  FIsClient := AClient;
  FSocket := ASocket;
  FChannel := TRALSocketChannel.Create(ASocket, False);
  FDeadline := RALSocketNow + AOwner.FHandshakeTimeout;
  if AClient then
  begin
    FTLS := TRALTLSChannel.Create(FChannel, AOwner.FContext);
    FChannel := FTLS;
    FState := tsHandshake;
  end
  else
    FState := tsConnecting;
end;

destructor TTermSide.Destroy;
begin
  FreeAndNil(FChannel);
  FreeAndNil(FSocket);
  inherited Destroy;
end;

procedure TTermSide.Append(const AData; ACount: IntegerRAL);
begin
  if ACount <= 0 then
    Exit;
  if FPendingPos > 0 then
  begin
    if FPendingPos = FPendingLen then
    begin
      FPendingPos := 0;
      FPendingLen := 0;
    end
    else if FPendingPos > Length(FPending) div 2 then
    begin
      Move(FPending[FPendingPos], FPending[0], FPendingLen - FPendingPos);
      Dec(FPendingLen, FPendingPos);
      FPendingPos := 0;
    end;
  end;
  if FPendingLen + ACount > Length(FPending) then
    SetLength(FPending, (FPendingLen + ACount) * 2);
  Move(AData, FPending[FPendingLen], ACount);
  Inc(FPendingLen, ACount);
end;

function TTermSide.Backlog: IntegerRAL;
begin
  Result := FPendingLen - FPendingPos;
end;

procedure TTermSide.Closed;
var
  vPeer: TTermSide;
begin
  if FLocalPort <> 0 then
  begin
    FOwner.ForgetPeer(FLocalPort);
    FLocalPort := 0;
  end;
  try
    if FChannel <> nil then
      FChannel.Close;
  except
    // the link may be gone already
  end;
  vPeer := FPeer;
  if vPeer <> nil then
  begin
    FPeer := nil;
    vPeer.FPeer := nil;
    vPeer.Close;
  end;
end;

function TTermSide.HasOutput: boolean;
begin
  Result := Backlog > 0;
end;

function TTermSide.FlushOutput: boolean;
var
  vRes: IntegerRAL;
  vWasFull: boolean;
begin
  Result := True;
  try
    if FState <> tsOpen then
      Exit;
    vWasFull := Backlog >= cHighWater;
    while Backlog > 0 do
    begin
      vRes := FChannel.Write(FPending[FPendingPos], Backlog);
      if vRes <= 0 then
        Break;
      Inc(FPendingPos, vRes);
    end;
    FChannel.Flush;
    if (FPeer <> nil) and vWasFull and (Backlog < cHighWater) then
      FPeer.Wake;
    if (Backlog = 0) and CloseAfterFlush then
      Close;
  except
    Result := False;
  end;
end;

procedure TTermSide.OpenBackend;
var
  vBackend: TTermSide;
  vSocket: TRALSocket;
begin
  if not RALResolve(FOwner.FBackendHost, FOwner.FBackendPort, mifAny,
    FBackendAddress) then
  begin
    Close;
    Exit;
  end;
  vSocket := TRALSocket.Create;
  try
    vSocket.ConnectStart(FBackendAddress);
  except
    vSocket.Free;
    Close;
    Exit;
  end;
  vBackend := TTermSide.Create(FOwner, vSocket, False);
  vBackend.FLocalPort := vSocket.LocalPort;
  if vBackend.FLocalPort <> 0 then
    FOwner.RememberPeer(vBackend.FLocalPort, FSocket.PeerAddress, FSocket.PeerPort);
  vBackend.FPeer := Self;
  FPeer := vBackend;
  FState := tsOpen;
  Attach(vBackend);
end;

function TTermSide.PollEvents: Word;
begin
  if FState = tsConnecting then
  begin
    Result := RALPollOut;
    Exit;
  end;
  Result := FChannel.WantedEvents;
  if HasOutput then
    Result := Result or RALPollOut;
  { back pressure: no reading while the other side has a backlog; nothing
    after this side ended }
  if FEnded or ((FPeer <> nil) and (FPeer.Backlog >= cHighWater)) then
    Result := Result and not RALPollIn;
  if (Result = 0) and not FEnded then
    Result := RALPollIn;
end;

procedure TTermSide.PumpIn;
var
  vBuf: array[0..cChunk - 1] of Byte;
  vRes: IntegerRAL;
begin
  if FEnded or (FPeer = nil) then
    Exit;
  while FPeer.Backlog < cHighWater do
  begin
    vRes := FChannel.Read(vBuf, cChunk);
    if vRes = RALSocketWouldBlock then
      Break;
    if vRes <= 0 then
    begin
      { this side ended: the other closes once it wrote what it was sent }
      FEnded := True;
      FPeer.CloseAfterFlush := True;
      FPeer.Wake;
      Break;
    end;
    FPeer.Append(vBuf, vRes);
    FPeer.Wake;
  end;
end;

procedure TTermSide.Serve(ANow: Int64RAL);
begin
  case FState of
    tsHandshake:
      begin
        if ANow >= FDeadline then
        begin
          Close;
          Exit;
        end;
        if FTLS.HandshakeStep then
        begin
          FDeadline := 0;
          OpenBackend;
        end;
      end;
    tsConnecting:
      begin
        if (FSocket.PendingError <> 0) or
          ((Returned and (RALPollErr or RALPollHup)) <> 0) then
        begin
          Close;
          Exit;
        end;
        if (Returned and RALPollOut) <> 0 then
          FState := tsOpen
        else if ANow >= FDeadline then
          Close;
      end;
  else
    PumpIn;
  end;
end;

{ TRALTLSTerminator }

constructor TRALTLSTerminator.Create(const ALayer: IRALTLSLayer);
begin
  inherited Create;
  FLayer := ALayer;
  FALPN := 'http/1.1';
  FBackendHost := '127.0.0.1';
  FHandshakeTimeout := 10000;
  FMaxConnections := 10000;
  FContextLock := TCriticalSection.Create;
  FPeerLock := TCriticalSection.Create;
  FPeers := TStringList.Create;
  FPeers.Sorted := True;
end;

destructor TRALTLSTerminator.Destroy;
var
  vIndex: Integer;
begin
  Stop;
  for vIndex := 0 to FPeers.Count - 1 do
    FPeers.Objects[vIndex].Free;
  FreeAndNil(FPeers);
  FreeAndNil(FPeerLock);
  FreeAndNil(FContextLock);
  inherited Destroy;
end;

procedure TRALTLSTerminator.ForgetPeer(ALocalPort: IntegerRAL);
var
  vIndex: Integer;
begin
  FPeerLock.Enter;
  try
    if FPeers.Find(PeerKey(ALocalPort), vIndex) then
    begin
      FPeers.Objects[vIndex].Free;
      FPeers.Delete(vIndex);
    end;
  finally
    FPeerLock.Leave;
  end;
end;

function TRALTLSTerminator.PeerOf(ABackendPort: IntegerRAL; out AAddress: StringRAL;
  out APort: IntegerRAL): boolean;
var
  vIndex: Integer;
begin
  Result := False;
  AAddress := '';
  APort := 0;
  FPeerLock.Enter;
  try
    if FPeers.Find(PeerKey(ABackendPort), vIndex) then
    begin
      AAddress := TTermPeer(FPeers.Objects[vIndex]).Address;
      APort := TTermPeer(FPeers.Objects[vIndex]).Port;
      Result := True;
    end;
  finally
    FPeerLock.Leave;
  end;
end;

procedure TRALTLSTerminator.RememberPeer(ALocalPort: IntegerRAL;
  const AAddress: StringRAL; APort: IntegerRAL);
var
  vIndex: Integer;
  vPeer: TTermPeer;
begin
  FPeerLock.Enter;
  try
    if FPeers.Find(PeerKey(ALocalPort), vIndex) then
    begin
      TTermPeer(FPeers.Objects[vIndex]).Address := AAddress;
      TTermPeer(FPeers.Objects[vIndex]).Port := APort;
    end
    else
    begin
      vPeer := TTermPeer.Create;
      vPeer.Address := AAddress;
      vPeer.Port := APort;
      FPeers.AddObject(PeerKey(ALocalPort), vPeer);
    end;
  finally
    FPeerLock.Leave;
  end;
end;

procedure TRALTLSTerminator.Accept(ASocket: TRALSocket; ATag: IntegerRAL);
var
  vSide: TTermSide;
begin
  if (FMaxConnections > 0) and (FLoop.ConnectionCount >= FMaxConnections) then
  begin
    ASocket.Free;
    Exit;
  end;
  try
    vSide := TTermSide.Create(Self, ASocket, True);
  except
    ASocket.Free;
    Exit;
  end;
  FLoop.Adopt(vSide);
end;

function TRALTLSTerminator.GetActive: boolean;
begin
  Result := FLoop <> nil;
end;

function TRALTLSTerminator.GetConnectionCount: IntegerRAL;
begin
  if FLoop = nil then
    Result := 0
  else
    Result := FLoop.ConnectionCount;
end;

function TRALTLSTerminator.Start(const ABindAddress: StringRAL; APort,
  ABackendPort: IntegerRAL): IntegerRAL;
var
  vThreads: IntegerRAL;
begin
  if FLoop <> nil then
    raise ERALSocketError.Create('The TLS terminator is already running');
  if FLayer = nil then
    raise ERALSocketError.Create('The TLS terminator has no TLS layer');
  FContext := TRALTLSContext(FLayer.CreateNativeContext(FALPN));
  if FContext = nil then
    raise ERALSocketError.Create('The TLS layer is off');
  FBackendPort := ABackendPort;
  FListener := TRALSocket.Create;
  try
    if ABindAddress = '' then
      FListener.Listen('', APort, mifAny)
    else if Pos(':', string(ABindAddress)) > 0 then
      FListener.Listen(ABindAddress, APort, mifIPv6)
    else
      FListener.Listen(ABindAddress, APort, mifIPv4);
  except
    FreeAndNil(FListener);
    FreeAndNil(FContext);
    raise;
  end;
  Result := FListener.LocalPort;
  vThreads := FThreadCount;
  if vThreads <= 0 then
    vThreads := RALCPUCount;
  FLoop := TRALSocketLoop.Create;
  FLoop.OnAccept := {$IFDEF FPC}@{$ENDIF}Accept;
  FLoop.AddListener(FListener, 0);
  FLoop.StartThreads(vThreads);
  FLoop.StartAccepting;
end;

procedure TRALTLSTerminator.ReloadContext;
var
  vNew: TRALTLSContext;
begin
  if (FLayer = nil) or (FContext = nil) then
    Exit;
  vNew := TRALTLSContext(FLayer.CreateNativeContext(FALPN));
  if vNew = nil then
    Exit;
  FContextLock.Acquire;
  try
    SetLength(FRetired, Length(FRetired) + 1);
    FRetired[High(FRetired)] := FContext;
    { one pointer write: a connection reads it once, when it is accepted }
    FContext := vNew;
  finally
    FContextLock.Release;
  end;
end;

procedure TRALTLSTerminator.Stop;
var
  vInt: IntegerRAL;
begin
  if FLoop <> nil then
  begin
    FLoop.StopAccepting;
    FLoop.StopThreads;
    FreeAndNil(FLoop);
  end;
  FreeAndNil(FListener);
  FreeAndNil(FContext);
  for vInt := 0 to High(FRetired) do
    FRetired[vInt].Free;
  SetLength(FRetired, 0);
end;

end.
