program ralstressgui;

{ RALStress, the screen (PLANO_STRESS F8): the same core as the command line. }

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms,
  RALStressMainForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.CreateForm(TfrmStressMain, frmStressMain);
  Application.Run;
end.
