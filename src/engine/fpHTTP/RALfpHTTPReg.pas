/// Registers the fpHTTP engine in the IDE.
unit RALfpHTTPReg;

interface

uses
  Classes, LResources,
  RALfpHTTPServer, RALfpHTTPClient;

/// Registers the fpHTTP components.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabServer, [TRALfpHttpServer]);
end;

initialization
{$I fpHttpRAL.lrs}

end.
