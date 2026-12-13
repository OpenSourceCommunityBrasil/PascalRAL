/// Facade over the hash and cipher classes: one call, no object to manage.
unit RALHashes;

interface

uses
  Classes, SysUtils, RALTypes, RALSHA2_64, RALSHA2_32, RALSHA3, RALCriptoAES, RALHashBase,
  RALCripto, RALBase64, RALStream;

type
  /// The SHA-2 and SHA-3 variants GetHash computes (SHA-3 added at the end: ordinals stay).
  THashType = (htSHA224, htSHA256, htSHA384, htSHA512, htSHA512_224, htSHA512_256,
    htSHA3_224, htSHA3_256, htSHA3_384, htSHA3_512);

  { The cipher is chosen by TRALCriptoType, the enum TRALCriptoOptions
    publishes.

    String in, string out is base64 of the ciphertext: the raw bytes of an
    AES stream are not text, and pushing them through a StringRAL loses bytes
    on the way (UTF-8 conversion, #0, line endings). So Encrypt(string)
    returns the base64 of the encrypted stream, and Decrypt(string) expects
    exactly that. The TStream overloads stay binary - they are what the
    request body goes through. crNone is a pass-through on both. }
  TRALHashes = class
  private
    /// A memory copy of AInput, rewound (empty for nil), owned by the caller.
    class function CopyOf(AInput: TStream): TStream;
    /// An AES cipher for AAlgorithm and AKey, or nil for crNone.
    class function CreateCipher(const AKey: StringRAL; AAlgorithm: TRALCriptoType): TRALCriptoAES;
  public
    /// Decrypts the base64 that Encrypt(string) returns.
    class function Decrypt(AText, AKey: StringRAL; AAlgorithm: TRALCriptoType): StringRAL; overload;
    /// Decrypts a binary stream into a new one, owned by the caller.
    class function Decrypt(AInput: TStream; AKey: StringRAL; AAlgorithm: TRALCriptoType): TStream; overload;
    /// Encrypts AText and returns the ciphertext in base64.
    class function Encrypt(AText, AKey: StringRAL; AAlgorithm: TRALCriptoType): StringRAL; overload;
    /// Encrypts a stream into a new binary one, owned by the caller.
    class function Encrypt(AInput: TStream; AKey: StringRAL; AAlgorithm: TRALCriptoType): TStream; overload;
    /// Decodes base64 text.
    class function fromBase64(AText: StringRAL): StringRAL;
    /// The HMAC of AText with AKey, in base64, by the SHA-2 variant AHashType.
    class function GetHash(AText, AKey: StringRAL; AHashType: THashType): StringRAL;
    /// Encodes text as base64.
    class function toBase64(AText: StringRAL): StringRAL;
  end;

implementation

{ TRALHashes }

class function TRALHashes.CreateCipher(const AKey: StringRAL;
  AAlgorithm: TRALCriptoType): TRALCriptoAES;
begin
  Result := nil;
  if AAlgorithm = crNone then
    Exit;
  Result := TRALCriptoAES.Create;
  case AAlgorithm of
    crAES128: Result.AESType := tAES128;
    crAES192: Result.AESType := tAES192;
    crAES256: Result.AESType := tAES256;
  end;
  Result.Key := AKey;
end;

class function TRALHashes.CopyOf(AInput: TStream): TStream;
begin
  Result := TMemoryStream.Create;
  if AInput <> nil then
  begin
    AInput.Position := 0;
    Result.CopyFrom(AInput, AInput.Size);
    Result.Position := 0;
  end;
end;

class function TRALHashes.Encrypt(AText, AKey: StringRAL;
  AAlgorithm: TRALCriptoType): StringRAL;
var
  vAES: TRALCriptoAES;
begin
  vAES := CreateCipher(AKey, AAlgorithm);
  if vAES = nil then
    Exit(AText);
  try
    vAES.OutputType := cotBase64;
    Result := vAES.Encrypt(AText);
  finally
    FreeAndNil(vAES);
  end;
end;

class function TRALHashes.Decrypt(AText, AKey: StringRAL;
  AAlgorithm: TRALCriptoType): StringRAL;
var
  vAES: TRALCriptoAES;
begin
  vAES := CreateCipher(AKey, AAlgorithm);
  if vAES = nil then
    Exit(AText);
  try
    vAES.IntputType := cotBase64;
    Result := vAES.Decrypt(AText);
  finally
    FreeAndNil(vAES);
  end;
end;

class function TRALHashes.Encrypt(AInput: TStream; AKey: StringRAL;
  AAlgorithm: TRALCriptoType): TStream;
var
  vAES: TRALCriptoAES;
begin
  vAES := CreateCipher(AKey, AAlgorithm);
  if vAES = nil then
    Exit(CopyOf(AInput));
  try
    Result := vAES.EncryptAsStream(AInput);
  finally
    FreeAndNil(vAES);
  end;
end;

class function TRALHashes.Decrypt(AInput: TStream; AKey: StringRAL;
  AAlgorithm: TRALCriptoType): TStream;
var
  vAES: TRALCriptoAES;
begin
  vAES := CreateCipher(AKey, AAlgorithm);
  if vAES = nil then
    Exit(CopyOf(AInput));
  try
    Result := vAES.DecryptAsStream(AInput);
  finally
    FreeAndNil(vAES);
  end;
end;

class function TRALHashes.fromBase64(AText: StringRAL): StringRAL;
begin
  Result := TRALBase64.Decode(AText);
end;

class function TRALHashes.GetHash(AText, AKey: StringRAL; AHashType: THashType): StringRAL;
var
  Hash32: TRALSHA2_32;
  Hash64: TRALSHA2_64;
  Hash3: TRALSHA3;
begin
  case AHashType of
    htSHA224:
      begin
        Hash32 := TRALSHA2_32.Create;
        try
          Hash32.Version := rsv224;
          Hash32.OutputType := rhotBase64;
          Result := Hash32.HMACAsString(AText, AKey);
        finally
          FreeAndNil(Hash32);
        end;
      end;

    htSHA256:
      begin
        Hash32 := TRALSHA2_32.Create;
        try
          Hash32.Version := rsv256;
          Hash32.OutputType := rhotBase64;
          Result := Hash32.HMACAsString(AText, AKey);
        finally
          FreeAndNil(Hash32);
        end;
      end;

    htSHA384:
      begin
        Hash64 := TRALSHA2_64.Create;
        try
          Hash64.Version := rsv384;
          Hash64.OutputType := rhotBase64;
          Result := Hash64.HMACAsString(AText, AKey);
        finally
          FreeAndNil(Hash64);
        end;
      end;

    htSHA512:
      begin
        Hash64 := TRALSHA2_64.Create;
        try
          Hash64.Version := rsv512;
          Hash64.OutputType := rhotBase64;
          Result := Hash64.HMACAsString(AText, AKey);
        finally
          FreeAndNil(Hash64);
        end;
      end;

    htSHA512_224:
      begin
        Hash64 := TRALSHA2_64.Create;
        try
          Hash64.Version := rsv512_224;
          Hash64.OutputType := rhotBase64;
          Result := Hash64.HMACAsString(AText, AKey);
        finally
          FreeAndNil(Hash64);
        end;
      end;

    htSHA512_256:
      begin
        Hash64 := TRALSHA2_64.Create;
        try
          Hash64.Version := rsv512_256;
          Hash64.OutputType := rhotBase64;
          Result := Hash64.HMACAsString(AText, AKey);
        finally
          FreeAndNil(Hash64);
        end;
      end;

    htSHA3_224:
      begin
        Hash3 := TRALSHA3.Create;
        try
          Hash3.Version := rs3_224;
          Hash3.OutputType := rhotBase64;
          Result := Hash3.HMACAsString(AText, AKey);
        finally
          FreeAndNil(Hash3);
        end;
      end;

    htSHA3_256:
      begin
        Hash3 := TRALSHA3.Create;
        try
          Hash3.Version := rs3_256;
          Hash3.OutputType := rhotBase64;
          Result := Hash3.HMACAsString(AText, AKey);
        finally
          FreeAndNil(Hash3);
        end;
      end;

    htSHA3_384:
      begin
        Hash3 := TRALSHA3.Create;
        try
          Hash3.Version := rs3_384;
          Hash3.OutputType := rhotBase64;
          Result := Hash3.HMACAsString(AText, AKey);
        finally
          FreeAndNil(Hash3);
        end;
      end;

    htSHA3_512:
      begin
        Hash3 := TRALSHA3.Create;
        try
          Hash3.Version := rs3_512;
          Hash3.OutputType := rhotBase64;
          Result := Hash3.HMACAsString(AText, AKey);
        finally
          FreeAndNil(Hash3);
        end;
      end;
  end;
end;

class function TRALHashes.toBase64(AText: StringRAL): StringRAL;
begin
  Result := TRALBase64.Encode(AText);
end;

end.
