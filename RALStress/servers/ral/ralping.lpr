program ralping;

{ A RAL 2.0 ping server to measure RALStress against: GET /ping answers
  "pong" (text/plain). The engine is chosen on the command line; --tls serves
  HTTPS with the certificate given (PEM files, and a PKCS#12 file for
  mORMot2). Only what the F2/F3 proofs need: the reference servers with
  every protocol are F9 (PLANO_STRESS).

  ralping <fphttp|synopse|synopse-async|synopse-httpsys|indy|sagui|nghttp2|msquic> [--port=8000]
          [--tls --cert=c.pem --key=k.pem --pfx=c.pfx --pfxpass=x]
          [--sagui-lib=path] [--lib=path of libnghttp2/libmsquic] [--pool=N]
  nghttp2 without --tls is h2c (prior knowledge); msquic always needs --tls
  (QUIC is TLS 1.3) and speaks the RAL frame (ALPN ralq1), not HTTP/3.
  Stops on SIGTERM/SIGINT (Linux) or Ctrl+C. }

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads, BaseUnix,{$ENDIF}
  {$IFDEF WINDOWS}Windows,{$ENDIF}
  Classes, SysUtils,
  RALServer, RALRequest, RALResponse, RALConsts, RALMIMETypes,
  RALfpHTTPServer, RALSynopseServer, RALIndyServer, RALSaguiServer,
  RALNgHttp2Server, RALMsQuicServer, RALSSLPlugin,
  // TLS of the mORMot2 sockets on Linux is OpenSSL, linked only when named
  {$IFDEF WINDOWS}RALHttpSysCert, RALX509,{$ENDIF}
  mormot.lib.openssl11;

type
  TPing = class
  public
    procedure Ping(ARequest: TRALRequest; AResponse: TRALResponse);
  end;

var
  GStop: boolean = False;

procedure TPing.Ping(ARequest: TRALRequest; AResponse: TRALResponse);
begin
  AResponse.Answer(HTTP_OK, 'pong', rctTEXTPLAIN);
end;

{$IFDEF UNIX}
procedure OnSignal(ASignal: cint); cdecl;
begin
  GStop := True;
end;
{$ENDIF}
{$IFDEF WINDOWS}
function OnCtrl(ACtrl: DWORD): BOOL; stdcall;
begin
  GStop := True;
  Result := True;
end;
{$ENDIF}

function Option(const AName, ADefault: string): string;
var
  vInt: Integer;
begin
  Result := ADefault;
  for vInt := 1 to ParamCount do
    if Pos('--' + AName + '=', ParamStr(vInt)) = 1 then
      Result := Copy(ParamStr(vInt), Length(AName) + 4, MaxInt)
    else if ParamStr(vInt) = '--' + AName then
      Result := '1';
end;

var
  vEngine: string;
  vServer: TRALServer;
  vPing: TPing;
  vCert: TRALTLSCertificate;
  vPlugin: TRALSSLPlugin;
  vTLS: boolean;
begin
  vEngine := LowerCase(ParamStr(1));
  if (vEngine = '') or (vEngine[1] = '-') then
  begin
    WriteLn('usage: ralping <fphttp|synopse|synopse-async|synopse-httpsys|indy|sagui|nghttp2|msquic> [--port=8000] [--tls --cert= --key= --pfx= --pfxpass=]');
    Halt(2);
  end;
  if vEngine = 'fphttp' then
    vServer := TRALfpHttpServer.Create(nil)
  else if (vEngine = 'synopse') or (vEngine = 'synopse-async') or
          (vEngine = 'synopse-httpsys') then
  begin
    vServer := TRALSynopseServer.Create(nil);
    if vEngine = 'synopse-async' then
      TRALSynopseServer(vServer).Mode := smAsync;
    if vEngine = 'synopse-httpsys' then
      TRALSynopseServer(vServer).Mode := smHttpSys;
    if Option('pool', '') <> '' then
      TRALSynopseServer(vServer).PoolCount := StrToInt(Option('pool', '32'));
  end
  else if vEngine = 'nghttp2' then
  begin
    vServer := TRALNgHttp2Server.Create(nil);
    if Option('lib', '') <> '' then
      TRALNgHttp2Server(vServer).LibraryName := Option('lib', '');
  end
  else if vEngine = 'msquic' then
  begin
    vServer := TRALMsQuicServer.Create(nil);
    if Option('lib', '') <> '' then
      TRALMsQuicServer(vServer).LibPath := Option('lib', '');
    if Option('pool', '') <> '' then
      TRALMsQuicServer(vServer).PoolCount := StrToInt(Option('pool', '1'));
  end
  else if vEngine = 'indy' then
    vServer := TRALIndyServer.Create(nil)
  else if vEngine = 'sagui' then
  begin
    vServer := TRALSaguiServer.Create(nil);
    if Option('sagui-lib', '') <> '' then
      TRALSaguiServer(vServer).LibPath := Option('sagui-lib', '');
  end
  else
  begin
    WriteLn('unknown engine: ', vEngine);
    Halt(2);
  end;
  vTLS := False;
  vPing := TPing.Create;
  try
    vServer.Port := StrToInt(Option('port', '8000'));
    vServer.CreateRoute('ping', vPing.Ping);
    if Option('tls', '') <> '' then
    begin
      FillChar(vCert, SizeOf(vCert), 0);
      vCert.CertificateFile := Option('cert', '');
      vCert.PrivateKeyFile := Option('key', '');
      vCert.PfxFile := Option('pfx', '');
      vCert.PfxPassword := Option('pfxpass', '');
      {$IFDEF WINDOWS}
      { http.sys is bound by the thumbprint of the certificate, read from the PFX }
      if (vEngine = 'synopse-httpsys') and (vCert.PfxFile <> '') then
        vCert.CertificateDER := WinPfxCertificate(
          RALReadFileBytes(string(vCert.PfxFile)), vCert.PfxPassword);
      {$ENDIF}
      { --prebound: http.sys serves the certificate "netsh http add sslcert"
        bound to the port, so no file is given and nothing is bound here }
      if Option('prebound', '') <> '' then
        TRALSynopseServer(vServer).SSL.Enabled := True
      else if (vCert.PfxFile = '') and (vCert.CertificateFile <> '') then
      begin
        { 2.0: https comes from the TLS plugin, not from the engine's own SSL }
        vPlugin := TRALSSLPlugin.Create(vServer);
        vPlugin.CertFile := vCert.CertificateFile;
        vPlugin.KeyFile := vCert.PrivateKeyFile;
        vPlugin.Server := vServer;
        vTLS := True;
      end
      else
        vServer.SetTLSCertificate(vCert);
    end;
    vServer.Start;
    WriteLn(Format('ralping %s on port %d%s, pid %d', [vEngine, vServer.Port,
      BoolToStr(vServer.SSLEnabled or vTLS, ' (TLS)', ''), GetProcessID]));
    Flush(Output);
    {$IFDEF UNIX}
    FpSignal(SIGTERM, @OnSignal);
    FpSignal(SIGINT, @OnSignal);
    {$ENDIF}
    {$IFDEF WINDOWS}
    SetConsoleCtrlHandler(@OnCtrl, True);
    {$ENDIF}
    while not GStop do
      Sleep(200);
    vServer.Stop;
  finally
    vServer.Free;
    vPing.Free;
  end;
end.
