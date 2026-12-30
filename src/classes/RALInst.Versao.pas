/// The installer's own version, independent of the RAL version. It is the only
/// source: the release workflow checks that the tag (instalador-v<version>) and
/// this constant match before compiling, and writes the numbers into the .lpi
/// VersionInfo; the self-update compares the newest release against it.
unit RALInst.Versao;

{$mode ObjFPC}{$H+}

interface

const
  /// Version of this installer
  VersaoInstalador = '1.1.1';

  /// Where the installer releases live: the RAL repository itself, with tags of
  /// their own (RAL uses v1.0, 1.1...; the installer, instalador-v1.1)
  DonoInstalador = 'OpenSourceCommunityBrasil';
  PrefixoTagInstalador = 'instalador-v';
  RepoInstalador = 'PascalRAL';

  /// The programs of a release: the screens, the command line and the project
  /// migrator (PLANO_MIGRADOR.md), all from the same source and tag
  ProgramaCLI = 'ralcli';
  ProgramaInstalador = 'ralinstaller';
  ProgramaMigrador = 'ralmigrator';

  /// '.exe' on Windows, nothing elsewhere
  ExtensaoExecutavel = {$IFDEF MSWINDOWS}'.exe'{$ELSE}''{$ENDIF};

/// Name of this system's binary of a program among the release assets, in the
/// pattern of the project's output file: <program>_<TargetOS>-<TargetCPU>
/// ('ralinstaller_win64-x86_64.exe', 'ralcli_linux-x86_64',
/// 'ralmigrator_darwin-aarch64')
function AssetDestaPlataforma(const APrograma: string = ProgramaInstalador): string;

implementation

function AssetDestaPlataforma(const APrograma: string): string;
begin
  {$IF defined(MSWINDOWS) and defined(CPU64)}
  Result := APrograma + '_win64-x86_64.exe';
  {$ELSEIF defined(MSWINDOWS)}
  Result := APrograma + '_win32-i386.exe';
  {$ELSEIF defined(DARWIN) and defined(CPUAARCH64)}
  Result := APrograma + '_darwin-aarch64';
  {$ELSEIF defined(DARWIN)}
  Result := APrograma + '_darwin-x86_64';
  {$ELSEIF defined(LINUX) and defined(CPUAARCH64)}
  Result := APrograma + '_linux-aarch64';
  {$ELSEIF defined(LINUX) and defined(CPU64)}
  Result := APrograma + '_linux-x86_64';
  {$ELSE}
  Result := APrograma + '_linux-i386';
  {$ENDIF}
end;

end.
