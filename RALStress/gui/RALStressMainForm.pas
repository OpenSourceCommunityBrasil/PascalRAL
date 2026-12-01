unit RALStressMainForm;

{ The main form of RALStress: a skeleton until F8 (PLANO_STRESS). }

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Forms, Controls, StdCtrls,
  RALStressTypes;

type
  TfrmStressMain = class(TForm)
    lblVersion: TLabel;
    procedure FormCreate(Sender: TObject);
  end;

var
  frmStressMain: TfrmStressMain;

implementation

{$R *.lfm}

procedure TfrmStressMain.FormCreate(Sender: TObject);
begin
  lblVersion.Caption := 'RALStress ' + cStressVersion;
end;

end.
