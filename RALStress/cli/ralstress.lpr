program ralstress;

{ RALStress, the command line: a stress test of an HTTP server (ping/pong),
  agnostic of the framework that serves it (PLANO_STRESS). }

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,
  RALSocket,
  RALStressTypes;

begin
  WriteLn('RALStress ', cStressVersion);
  WriteLn('usage: ralstress <url>');
end.
