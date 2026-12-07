{ This file was automatically created by Lazarus. Do not edit!
  This source is only used to compile and install the package.
 }

unit RALPluginSSLPackage;

{$warn 5023 off : no warning about unused units}
interface

uses
  RALSSLPlugin, RALPluginSSLReg, RALTLSTerminator, LazarusPackageIntf;

implementation

procedure Register;
begin
  RegisterUnit('RALPluginSSLReg', @RALPluginSSLReg.Register);
end;

initialization
  RegisterPackage('RALPluginSSLPackage', @Register);
end.
