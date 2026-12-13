{ Registers the mail components and the send action in the IDE, with the verbs
  "Test connection" (SMTP client) and "Test ports" (SMTP server). }
unit RALModuleMailReg;

{$I ..\..\..\core\PascalRAL.inc}

interface

uses
  {$IFDEF FPC}
  LResources, ComponentEditors, Dialogs, ActnList,
  {$ELSE}
  DesignEditors, DesignIntf,
  {$IFDEF DELPHIXE2UP}Vcl.Dialogs,{$ELSE}Dialogs,{$ENDIF}
  {$IFDEF DELPHIXE3UP}System.Actions,{$ENDIF}
  {$ENDIF}
  Classes, SysUtils,
  RALTypes, RALConsts, RALDKIM, RALSMTPClient, RALMailQueue, RALSMTPServer, RALDNS,
  RALMailVerifier, RALIMAPClient, RALPOP3Client, RALSMIME, RALMailStore, RALMailServerBase,
  RALPOP3Server, RALIMAPServer, RALOpenPGP, RALMailRestModule
  {$IF Defined(FPC) or Defined(DELPHIXE3UP)}, RALMailActions{$IFEND};

type
  /// Verb of TRALSMTPClient: tests a copy of its settings; lists what the server offers.
  TRALSMTPClientEditor = class(TComponentEditor)
  public
    procedure ExecuteVerb(AIndex: Integer); override;
    function GetVerb(AIndex: Integer): string; override;
    function GetVerbCount: Integer; override;
  end;

  { Verb of TRALPOP3Server and TRALIMAPServer: whether their ports are free and the
    certificate loads. }
  TRALMailServerEditor = class(TComponentEditor)
  public
    procedure ExecuteVerb(AIndex: Integer); override;
    function GetVerb(AIndex: Integer): string; override;
    function GetVerbCount: Integer; override;
  end;

  /// Verb of TRALSMTPServer: whether its ports are free and its certificate loads.
  TRALSMTPServerEditor = class(TComponentEditor)
  public
    procedure ExecuteVerb(AIndex: Integer); override;
    function GetVerb(AIndex: Integer): string; override;
    function GetVerbCount: Integer; override;
  end;

/// Registers the components and the editors.
procedure Register;

implementation

procedure Register;
begin
  RegisterComponents(cRALTabClient, [TRALSMTPClient, TRALIMAPClient, TRALPOP3Client,
    TRALDNSResolver]);
  RegisterComponents(cRALTabClientPlugins, [TRALMailQueue, TRALDKIMSigner]);
  RegisterComponents(cRALTabStandalone, [TRALSMIME, TRALOpenPGP, TRALDKIMVerifier, TRALMailVerifier,
    TRALMailStore]);
  RegisterComponents(cRALTabServer, [TRALSMTPServer, TRALPOP3Server, TRALIMAPServer]);
  RegisterComponents(cRALTabModules, [TRALMailRestModule]);
  {$IF Defined(FPC) or Defined(DELPHIXE3UP)}
  RegisterActions('RAL', [TRALSendMail], nil);
  {$IFEND}
  RegisterComponentEditor(TRALSMTPClient, TRALSMTPClientEditor);
  RegisterComponentEditor(TRALSMTPServer, TRALSMTPServerEditor);
  RegisterComponentEditor(TRALPOP3Server, TRALMailServerEditor);
  RegisterComponentEditor(TRALIMAPServer, TRALMailServerEditor);
end;

{ TRALSMTPClientEditor }

procedure TRALSMTPClientEditor.ExecuteVerb(AIndex: Integer);
var
  vReport: StringRAL;
begin
  if AIndex <> 0 then
    Exit;
  TRALSMTPClient(Component).TestConnection(vReport);
  ShowMessage(string(vReport));
end;

function TRALSMTPClientEditor.GetVerb(AIndex: Integer): string;
begin
  Result := cmMailTestConnection;
end;

function TRALSMTPClientEditor.GetVerbCount: Integer;
begin
  Result := 1;
end;

{ TRALMailServerEditor }

procedure TRALMailServerEditor.ExecuteVerb(AIndex: Integer);
var
  vReport: StringRAL;
begin
  if AIndex <> 0 then
    Exit;
  TRALMailServer(Component).TestPorts(vReport);
  ShowMessage(string(vReport));
end;

function TRALMailServerEditor.GetVerb(AIndex: Integer): string;
begin
  Result := cmMailTestPorts;
end;

function TRALMailServerEditor.GetVerbCount: Integer;
begin
  Result := 1;
end;

{ TRALSMTPServerEditor }

procedure TRALSMTPServerEditor.ExecuteVerb(AIndex: Integer);
var
  vReport: StringRAL;
begin
  if AIndex <> 0 then
    Exit;
  TRALSMTPServer(Component).TestPorts(vReport);
  ShowMessage(string(vReport));
end;

function TRALSMTPServerEditor.GetVerb(AIndex: Integer): string;
begin
  Result := cmMailTestPorts;
end;

function TRALSMTPServerEditor.GetVerbCount: Integer;
begin
  Result := 1;
end;

{$IFDEF FPC}
initialization
{$I ralmodulemaildsgn.lrs}
{$ENDIF}

end.
