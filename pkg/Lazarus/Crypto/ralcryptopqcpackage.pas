{ This file was automatically created by Lazarus. Do not edit!
  This source is only used to compile and install the package.
 }

unit RALCryptoPQCPackage;

{$warn 5023 off : no warning about unused units}
interface

uses
  RALMLKEM, RALMLDSA, RALSLHDSA, RALPQCKeys, RALPQCX509, RALPQCJWS, LazarusPackageIntf;

implementation

procedure Register;
begin
end;

initialization
  RegisterPackage('RALCryptoPQCPackage', @Register);
end.
