unit UHerdado20;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, RALTypes, RALCripto, RALIndyServer;

type
  { um servidor do usuario: as propriedades sao lidas sem receptor (Self) }
  TMeuPooler = class(TRALIndyServer)
  private
    FChave: string;
  public
    procedure Aplicar;
    procedure Sombra;
  end;

  TOutro = class
  public
    procedure Nada;
  end;

procedure CopiarCripto(AOrigem: TRALCriptoOptions);

implementation

procedure CopiarCripto(AOrigem: TRALCriptoOptions);
begin
end;

procedure TMeuPooler.Aplicar;
begin
  CopiarCripto(CriptoOptions);
  CompressType := ctGZip;
  Port := 8000;
end;

procedure TMeuPooler.Sombra;
var
  CompressType: integer;
begin
  CompressType := 1;
end;

procedure TOutro.Nada;
var
  CriptoOptions: TRALCriptoOptions;
begin
  CopiarCripto(CriptoOptions);
end;

end.
