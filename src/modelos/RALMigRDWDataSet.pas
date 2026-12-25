{ RALMigRDWDataSet - written by the PascalRAL migrator.

  A whole dataset as the value of one param, as LoadFromDataSet and SaveToDataSet of
  a RESTDW2RAL param did: in the binary format of the RAL storage, which keeps the
  fields, their types and the records. Any RAL storage reads it on the other side. }
unit RALMigRDWDataSet;

{$IFDEF FPC}
  {$MODE DELPHI}
  {$H+}
{$ENDIF}

interface

uses
  Classes, SysUtils, DB, RALParams, RALTypes;

/// Puts the records of ADataSet in the param AName of AParams.
procedure RDWAddDataSet(AParams: TRALParams; const AName: string; ADataSet: TDataSet);

{ Fills ADataSet with the records of a param; without the param, or with an empty
  one, ADataSet is left as it is. }
procedure RDWSaveToDataSet(AParam: TRALParam; ADataSet: TDataSet);

implementation

uses
  RALStorageBIN;

procedure RDWAddDataSet(AParams: TRALParams; const AName: string; ADataSet: TDataSet);
var
  vLink: TRALStorageBINLink;
  vStream: TMemoryStream;
begin
  vStream := TMemoryStream.Create;
  try
    vLink := TRALStorageBINLink.Create(nil);
    try
      vLink.SaveToStream(ADataSet, vStream);
    finally
      FreeAndNil(vLink);
    end;
    vStream.Position := 0;
    AParams.AddParam(StringRAL(AName), vStream, rpkBODY);
  finally
    FreeAndNil(vStream);
  end;
end;

procedure RDWSaveToDataSet(AParam: TRALParam; ADataSet: TDataSet);
var
  vLink: TRALStorageBINLink;
  vStream: TMemoryStream;
begin
  if AParam.IsNilOrEmpty then
    Exit;
  vStream := TMemoryStream.Create;
  try
    AParam.SaveToStream(vStream);
    vStream.Position := 0;
    vLink := TRALStorageBINLink.Create(nil);
    try
      vLink.LoadFromStream(ADataSet, vStream);
    finally
      FreeAndNil(vLink);
    end;
  finally
    FreeAndNil(vStream);
  end;
end;

end.
