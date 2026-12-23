{ RALMigRDWAddress - written by the PascalRAL migrator.

  In REST DataWare the client has the address in three properties, Host, Port and
  TypeRequest; in RAL it is one URL, TRALClient.BaseURL. These class helpers keep the
  code that sets or reads them one by one:

    RESTClientPooler1.Host := edHost.Text;
    RESTClientPooler1.Port := 8082;

  A unit sees them when this one is in its uses. The unit belongs to the project: to
  leave it out, write BaseURL.Text := 'http://host:port' instead. }
unit RALMigRDWAddress;

{$IFDEF FPC}
  {$mode Delphi}{$H+}
{$ENDIF}

interface

uses
  Classes, SysUtils,
  RALClient;

type
  TTypeRequest = (trHttp, trHttps);

  TRALMigRDWClientHelper = class helper for TRALClient
  private
    function GetHost: string;
    function GetPort: Integer;
    function GetTypeRequest: TTypeRequest;
    function GetUseSSL: Boolean;
    procedure SetHost(const AValue: string);
    procedure SetPort(AValue: Integer);
    procedure SetTypeRequest(AValue: TTypeRequest);
    procedure SetUseSSL(AValue: Boolean);
  public
    property Host: string read GetHost write SetHost;
    property Port: Integer read GetPort write SetPort;
    property TypeRequest: TTypeRequest read GetTypeRequest write SetTypeRequest;
    property UseSSL: Boolean read GetUseSSL write SetUseSSL;
  end;

/// Host, port and scheme of a base URL; 127.0.0.1 and 8082 where it has none.
procedure SplitURL(AURL: string; out AHost: string; out APort: Integer; out ASSL: Boolean);
/// http(s)://host:port
function JoinURL(const AHost: string; APort: Integer; ASSL: Boolean): string;

implementation

{ splits 'http://host:port/path' }
procedure SplitURL(AURL: string; out AHost: string; out APort: Integer; out ASSL: Boolean);
var
  vPos: Integer;
begin
  AURL := Trim(AURL);
  ASSL := Pos('https://', LowerCase(AURL)) = 1;
  vPos := Pos('://', AURL);
  if vPos > 0 then
    Delete(AURL, 1, vPos + 2);
  vPos := Pos('/', AURL);
  if vPos > 0 then
    AURL := Copy(AURL, 1, vPos - 1);
  APort := 8082;
  vPos := LastDelimiter(':', AURL);
  if (vPos > 0) and (Pos(']', Copy(AURL, vPos, MaxInt)) = 0) then
  begin
    APort := StrToIntDef(Copy(AURL, vPos + 1, MaxInt), APort);
    AURL := Copy(AURL, 1, vPos - 1);
  end;
  AHost := AURL;
  if AHost = '' then
    AHost := '127.0.0.1';
end;

function JoinURL(const AHost: string; APort: Integer; ASSL: Boolean): string;
begin
  if ASSL then
    Result := 'https://'
  else
    Result := 'http://';
  Result := Result + Trim(AHost) + ':' + IntToStr(APort);
end;

{ TRALMigRDWClientHelper }

function TRALMigRDWClientHelper.GetHost: string;
var
  vPort: Integer;
  vSSL: Boolean;
begin
  SplitURL(BaseURL.Text, Result, vPort, vSSL);
end;

function TRALMigRDWClientHelper.GetPort: Integer;
var
  vHost: string;
  vSSL: Boolean;
begin
  SplitURL(BaseURL.Text, vHost, Result, vSSL);
end;

function TRALMigRDWClientHelper.GetTypeRequest: TTypeRequest;
begin
  if UseSSL then
    Result := trHttps
  else
    Result := trHttp;
end;

function TRALMigRDWClientHelper.GetUseSSL: Boolean;
var
  vHost: string;
  vPort: Integer;
begin
  SplitURL(BaseURL.Text, vHost, vPort, Result);
end;

procedure TRALMigRDWClientHelper.SetHost(const AValue: string);
begin
  BaseURL.Text := JoinURL(AValue, Port, UseSSL);
end;

procedure TRALMigRDWClientHelper.SetPort(AValue: Integer);
begin
  BaseURL.Text := JoinURL(Host, AValue, UseSSL);
end;

procedure TRALMigRDWClientHelper.SetTypeRequest(AValue: TTypeRequest);
begin
  UseSSL := AValue = trHttps;
end;

procedure TRALMigRDWClientHelper.SetUseSSL(AValue: Boolean);
begin
  BaseURL.Text := JoinURL(Host, Port, AValue);
end;

end.
