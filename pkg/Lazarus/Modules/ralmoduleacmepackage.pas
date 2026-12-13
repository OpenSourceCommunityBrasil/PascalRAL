{ This file was automatically created by Lazarus. Do not edit!
  This source is only used to compile and install the package.
 }

unit RALModuleACMEPackage;

{$warn 5023 off : no warning about unused units}
interface

uses
  RALACMECommon, RALACMECrypto, RALACMEHttp, RALACMEModule, RALModuleACMEReg, 
  LazarusPackageIntf;

implementation

procedure Register;
begin
  RegisterUnit('RALModuleACMEReg', @RALModuleACMEReg.Register);
end;

initialization
  RegisterPackage('RALModuleACMEPackage', @Register);
end.
