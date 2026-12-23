{ RALMigRDWFiles - written by the PascalRAL migrator.

  The REST DataWare server also answers the files of a folder, RootPath. In RAL
  that is a TRALWebModule. RDWFiles(Server).RootPath keeps the property your code
  sets: with a folder in it, the server gets a TRALWebModule that serves the folder.

  The folder of the program usually has more than pages in it. BlockedFiles lists
  the extensions that are never served: complete it, or, better, point RootPath to
  a folder that has only what the browser may see. }
unit RALMigRDWFiles;

{$IFDEF FPC}
  {$MODE DELPHI}
  {$H+}
{$ENDIF}

interface

uses
  Classes, SysUtils,
  RALServer, RALWebModule;

const
  /// Extensions RDWFiles does not serve.
  BlockedFiles = '.ini,.cfg,.conf,.config,.env,.log,.bak,.exe,.dll,.so,.bpl,.map,.rsm,' +
    '.fdb,.gdb,.fbk,.gbk,.db,.db3,.sqlite,.sqlite3,.mdb,.accdb,.sql,.pem,.key,.crt,.cer,' +
    '.pfx,.p12,.pas,.dpr,.dfm,.fmx,.lfm,.dproj,.lpr,.lpi';

type
  /// The files one server answers.
  TRALMigRDWFiles = class(TComponent)
  private
    FModule: TRALWebModule;
    FRootPath: string;
    procedure SetRootPath(const AValue: string);
  public
    /// Module that serves the files; nil without a RootPath.
    property Module: TRALWebModule read FModule;
    /// Folder of the files, '/' and '' for none.
    property RootPath: string read FRootPath write SetRootPath;
  end;

/// The files of AServer.
function RDWFiles(AServer: TRALServer): TRALMigRDWFiles;

implementation

function RDWFiles(AServer: TRALServer): TRALMigRDWFiles;
var
  vInt: Integer;
begin
  for vInt := 0 to AServer.ComponentCount - 1 do
    if AServer.Components[vInt] is TRALMigRDWFiles then
    begin
      Result := TRALMigRDWFiles(AServer.Components[vInt]);
      Exit;
    end;
  Result := TRALMigRDWFiles.Create(AServer);
  Result.FRootPath := '/';
end;

{ TRALMigRDWFiles }

procedure TRALMigRDWFiles.SetRootPath(const AValue: string);
var
  vList: TStringList;
begin
  FRootPath := AValue;
  if (AValue = '') or (AValue = '/') or (AValue = '\') then
  begin
    FreeAndNil(FModule);
    Exit;
  end;
  if FModule = nil then
  begin
    FModule := TRALWebModule.Create(Self);
    vList := TStringList.Create;
    try
      vList.CommaText := BlockedFiles;
      FModule.BlockedExtensions := vList;
    finally
      vList.Free;
    end;
    // the server answered '/' by itself, never with a file
    FModule.IndexFile := '';
  end;
  FModule.DocumentRoot := ExpandFileName(AValue);
  FModule.Server := TRALServer(Owner);
end;

end.
