unit uCli;

interface

uses
  Classes, SysUtils, Forms, RALTypes, RALClient, RALDBConnection, RALRESTDWClientEvents,
  RALRESTDWParams, RALRESTDWTypes, RALRESTDWClientSQL;

type
  TC = class(TForm)
    Cli: TRALClient;
    Con: TRALDBConnection;
    Ce: TRALRESTDWClientEvents;
    QMae: TRALRESTDWClientSQL;
    QFilha: TRALRESTDWClientSQL;
    procedure Chamar(Sender: TObject);
    procedure Erro(ASuccess: Boolean; const AError: StringRAL);
  end;

implementation

{$R *.dfm}

procedure TC.Chamar(Sender: TObject);
var
  vParams: TRALRESTDWParams;
  vErro: string;
begin
  vParams := nil;
  try
    Ce.CreateDWParams('ola', vParams);
    vParams.ItemsString['a'].AsInteger := 1;
    if Ce.SendEvent('ola', vParams, vErro) then
      Caption := vParams.ItemsString['total'].AsString;
  finally
    FreeAndNil(vParams);
  end;
  QMae.RefreshData;
end;

procedure TC.Erro(ASuccess: Boolean; const AError: StringRAL);
begin
  Caption := AError;
end;

end.
