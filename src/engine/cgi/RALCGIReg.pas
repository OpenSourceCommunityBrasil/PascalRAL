/// Registers the CGI engine in the IDE (Lazarus).
unit RALCGIReg;

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes, SysUtils,
  RALCGIServer;

/// Registers the CGI components.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabServer, [TRALCGIServer]);
end;

{$IFDEF FPC}
initialization
{$I cgiRAL.lrs}
{$ENDIF}

end.

