/// The migrator's own version. It is the only source: the window, the command
/// line (ralmigra --versao), the report and the release workflow read it. It
/// changes only in the commit of a release (never per commit): a new module is
/// a minor, a bug fix a release number.
unit RALMig.Versao;

{$mode ObjFPC}{$H+}

interface

const
  /// Version of the migrator, independent of the installer's
  VersaoMigrador = '1.1.0';

implementation

end.
