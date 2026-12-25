unit uDM;

interface

uses
  Classes, RALTypes, RALRESTDWServerEvents, RALRESTDWParams, RALRESTDWTypes;

type
  TDM = class(TDataModule)
    ev: TRALRESTDWServerEvents;
    procedure OlaReplyEvent(var AParams: TRALRESTDWParams; const AResult: TStringList);
    procedure OlaAuth(const AParams: TRALRESTDWParams; var ARejected: Boolean;
      var AResultError: string; var AStatusCode: Integer; ARequestHeader: TStringList);
  end;

implementation

{$R *.dfm}

procedure TDM.OlaReplyEvent(var AParams: TRALRESTDWParams; const AResult: TStringList);
begin
  AParams.ItemsString['total'].AsInteger := AParams.ItemsString['a'].AsInteger + 1;
  AResult.Text := 'ok';
end;

procedure TDM.OlaAuth(const AParams: TRALRESTDWParams; var ARejected: Boolean;
  var AResultError: string; var AStatusCode: Integer; ARequestHeader: TStringList);
begin
  ARejected := AParams.ItemsString['a'].AsString = '';
end;

initialization
  // o servidor acha o DataModule pelo nome da classe
  RegisterClass(TDM);

end.
