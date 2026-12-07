{ Makes the load of a configuration: the transport of its protocol. For h2
  the server is asked first (ALPN): one that answers HTTP/1.1 is measured as
  HTTPS/1.1 and the summary says so, since what was negotiated is what was
  measured. Used by the command line and the screen. }
unit RALStressLoads;

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils,
  RALStressTypes, RALStressLoad;

{ The load for AConfig (which may change: h2 falling back to https1); AWarning
  says what changed }
function StressCreateLoad(var AConfig: TStressConfig; out AWarning: string): TStressLoad;

implementation

uses
  RALStressFake, RALStressHttp1, RALStressHttp2, RALStressQuic;

function StressCreateLoad(var AConfig: TStressConfig; out AWarning: string): TStressLoad;
var
  vALPN: string;
begin
  AWarning := '';
  case AConfig.Protocol of
    spFake: Result := TStressFakeLoad.Create(AConfig);
    spH2:
      begin
        try
          vALPN := StressNegotiateALPN(AConfig);
        except
          // the probe of the load says why
          vALPN := 'h2';
        end;
        if vALPN = 'h2' then
          Result := TStressHttp2Load.Create(AConfig)
        else
        begin
          if vALPN = '' then
            vALPN := 'no ALPN';
          AWarning := 'h2 was asked, but the server answered ' + vALPN +
            ' by ALPN: measured as HTTPS/1.1';
          AConfig.Protocol := sp11TLS;
          Result := TStressHttp1Load.Create(AConfig);
        end;
      end;
    spH2C: Result := TStressHttp2Load.Create(AConfig);
    spRALQuic: Result := TStressQuicLoad.Create(AConfig);
    spH3:
      raise EStressConfig.Create(StressProtocolName(AConfig.Protocol) + ': not available yet');
  else
    Result := TStressHttp1Load.Create(AConfig);
  end;
end;

end.
