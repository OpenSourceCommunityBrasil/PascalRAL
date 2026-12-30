/// Register unit for FireDAC wrappers
unit RALDBFireDACReg;

interface

uses
  Classes, SysUtils, VCL.DIalogs,
  DesignEditors, DesignIntf, DSDesign, DB,
  RALExceptions, RALErrorCodes, RALDBFireDAC, RALDBFiredacMemTable, RALStorageTypes,
  RALDBConnection, RALTypes, RALConsts;

type

  /// Component editor of TRALDBFDMemTable: the fields editor.
  TRALDBFDMemTableEditor = Class(TComponentEditor)
  private
    /// Opens the fields editor.
    procedure FieldsEditor;
  public
    procedure ExecuteVerb(AIndex : Integer); override;
    function GetVerb(AIndex : Integer): string; override;
    function GetVerbCount: Integer; override;
  end;

  /// Property editor that lists the tables of the remote database.
  TRALDBFDMemTableTables = class(TStringProperty)
  public
    function GetAttributes: TPropertyAttributes; override;
    procedure GetValues(Proc: TGetStrProc); override;
  end;

/// Registers the FireDAC DBWare components and editors.
procedure register;

implementation

procedure register;
begin
  RegisterComponents(cRALTabClientPlugins, [TRALDBFDMemTable]);

  RegisterComponentEditor(TRALDBFDMemTable, TRALDBFDMemTableEditor);
  RegisterPropertyEditor(TypeInfo(StringRAL), TRALDBFDMemTable, 'UpdateTable', TRALDBFDMemTableTables);
end;

{ TRALDBFDMemTableEditor }

procedure TRALDBFDMemTableEditor.ExecuteVerb(AIndex: Integer);
begin
  case AIndex of
    0 : FieldsEditor;
  end;
end;

procedure TRALDBFDMemTableEditor.FieldsEditor;
var
  vFDDataset : TRALDBFDMemTable;
begin
  vFDDataset := TRALDBFDMemTable(Component);
  if vFDDataset.FieldDefs.Count = 0 then
    vFDDataset.FieldDefs.Updated := False;

  ShowFieldsEditor(Designer, vFDDataset, TDSDesigner);
end;

function TRALDBFDMemTableEditor.GetVerb(AIndex: Integer): string;
begin
  case AIndex of
    0 : Result := 'Fields Edi&tor';
  end;
end;

function TRALDBFDMemTableEditor.GetVerbCount: Integer;
begin
  Result := 1;
end;

{ TRALDBFDMemTableTables }

function TRALDBFDMemTableTables.GetAttributes: TPropertyAttributes;
begin
  Result := [paValueList, paSortList];
end;

procedure TRALDBFDMemTableTables.GetValues(Proc: TGetStrProc);
var
  vFDDataset: TRALDBFDMemTable;
  vTables: TRALDBInfoTables;
  vConnection : TRALDBConnection;
  vInt: IntegerRAL;
begin
  vFDDataset := TRALDBFDMemTable(GetComponent(0));
  vConnection := vFDDataset.RALConnection;
  if vConnection = nil then
    raise ERALException.Create(ecDBConnectionUndefined);

  vTables := vConnection.GetTables;
  try
    if vTables <> nil then begin
      for vInt := 0 to Pred(vTables.Count) do
      begin
        if not vTables.Table[vInt].IsSystem then
          Proc(string(vTables.Table[vInt].Name));
      end;
    end;
  finally
    FreeAndNil(vTables)
  end;
end;

end.
