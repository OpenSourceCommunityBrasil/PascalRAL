unit UObjetoInteiro;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, RALTypes, RALCripto, RALIndyServer;

procedure CopiarCripto(AOrigem: TRALCriptoOptions);
procedure Aplicar(AServer: TRALIndyServer);

implementation

procedure CopiarCripto(AOrigem: TRALCriptoOptions);
begin
end;

{ o objeto inteiro com receptor explicito, como argumento }
procedure Aplicar(AServer: TRALIndyServer);
begin
  CopiarCripto(AServer.CriptoOptions);
end;

end.
