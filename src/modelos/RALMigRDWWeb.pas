{ RALMigRDWWeb - written by the PascalRAL migrator.

  A REST DataWare server inside a web module (CGI, ISAPI, Apache) got each request by
  Command. In RAL the method is HandleWebRequest, of the server that listens on nothing
  (TRALWebBrokerServer in Delphi, TRALWebModuleServer in Lazarus). This class helper keeps
  the call of the web module:

    RESTServiceCGI1.Command(Request, Response, Handled);

  A CGI program is started again for each request: nothing kept in memory reaches the next
  one, and a key of tokens has to be written in TRALServerJWTAuth.SignSecretKey.

  A unit sees the helper when this one is in its uses. The unit belongs to the project: to
  leave it out, call HandleWebRequest(Request, Response) and set Handled to True. }
unit RALMigRDWWeb;

{$IFDEF FPC}
  {$mode Delphi}{$H+}
{$ENDIF}

interface

uses
  {$IFDEF FPC}
  HTTPDefs, RALWebModuleServer;
  {$ELSE}
  {$IF CompilerVersion >= 23}Web.HTTPApp{$ELSE}HTTPApp{$IFEND}, RALWebBrokerServer;
  {$ENDIF}

type
  {$IFDEF FPC}
  TRALMigRDWWebServer = TRALWebModuleServer;
  TRALMigRDWWebRequest = TRequest;
  TRALMigRDWWebResponse = TResponse;
  {$ELSE}
  TRALMigRDWWebServer = TRALWebBrokerServer;
  TRALMigRDWWebRequest = TWebRequest;
  TRALMigRDWWebResponse = TWebResponse;
  {$ENDIF}

  TRALMigRDWWebHelper = class helper for TRALMigRDWWebServer
  public
    /// Answers the request of the web module.
    procedure Command(ARequest: TRALMigRDWWebRequest; AResponse: TRALMigRDWWebResponse;
      var AHandled: Boolean);
  end;

implementation

{ TRALMigRDWWebHelper }

procedure TRALMigRDWWebHelper.Command(ARequest: TRALMigRDWWebRequest;
  AResponse: TRALMigRDWWebResponse; var AHandled: Boolean);
begin
  HandleWebRequest(ARequest, AResponse);
  AHandled := True;
end;

end.
