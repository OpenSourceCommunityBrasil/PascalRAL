unit uSrv;

interface

uses
  Classes, Forms, RALServer, RALIndyServer, RALDBModule, RALRESTDWModule;

type
  TF = class(TForm)
    Srv: TRALIndyServer;
    Dbm: TRALDBModule;
    Rdw: TRALRESTDWModule;
    procedure FormCreate(Sender: TObject);
  end;

implementation

uses
  uDM;

{$R *.dfm}

procedure TF.FormCreate(Sender: TObject);
begin
  Srv.Start;
end;

end.
