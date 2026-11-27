/// AES-CBC with a random IV and an HMAC through OpenSSL's EVP API.
unit RALCriptoOpenSSL;

{ Delphi mode on FPC, for the reason RALOpenSSL gives: the OpenSSL entry points
  are procedural variables, and in ObjFPC "vCTX := EVP_CIPHER_CTX_new" assigns
  the variable instead of calling it }
{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}

{$I ..\core\PascalRAL.inc}

interface

uses
  Classes, SysUtils,
  RALExceptions, RALErrorCodes, RALCripto, RALTypes, RALConsts, RALTools, RALOpenSSL;

type
  /// Key size of the OpenSSL AES cipher (always CBC).
  TRALCriptoOpenSSLTypes = (cotAES128_CBC, cotAES192_CBC, cotAES256_CBC);

  { AES through OpenSSL in the format of TRALCriptoAES: a random IV per message,
    the ciphertext (PKCS#7) and an HMAC-SHA256 over both under SHA-256(key ||
    'ral-mac'), checked in constant time before anything is decrypted. Key is
    the raw key, of exactly the AES size; with the same key, a TRALCriptoAES
    under rkdNone and without AuthData reads what this writes, and the other
    way round. Raw AES with an IV of your own is TRALOpenSSL.EncryptAESStream. }
  TRALCriptoOpenSSL = class(TRALCripto)
  private
    FAESType: TRALCriptoOpenSSLTypes;

    /// The key bytes, refused unless of the AES size.
    function KeyBytes: TBytes;
    /// HMAC-SHA256 of AData under the MAC key of AKey.
    function Mac(const AKey: TBytes; AData: TStream): TBytes;
  protected
    function CanCript: boolean; override;
  public
    constructor Create;

    { The plaintext of AValue (IV, ciphertext, MAC); raises ecCryptInvalidMAC
      for a body altered or under another key. }
    function DecryptAsStream(AValue: TStream): TStream; override;
    /// IV, ciphertext and MAC of AValue, in a new stream owned by the caller.
    function EncryptAsStream(AValue: TStream): TStream; override;
  published
    /// Key size.
    property AESType: TRALCriptoOpenSSLTypes read FAESType write FAESType;
  end;

implementation

uses
  RALHashBase, RALSHA2_32, RALStream;

const
  /// Bytes of the IV ahead of the ciphertext.
  cIVSize = 16;
  /// Bytes of the HMAC-SHA256 after it.
  cMacSize = 32;

{ TRALCriptoOpenSSL }

function TRALCriptoOpenSSL.CanCript: boolean;
begin
  Result := inherited;
  if not TRALOpenSSL.GetInstance.Loaded then begin
    Result := False;
    raise ERALException.Create(ecOpenSSLNotLoaded);
  end;
end;

constructor TRALCriptoOpenSSL.Create;
begin
  inherited;
  TRALOpenSSL.GetInstance;
end;

function TRALCriptoOpenSSL.KeyBytes: TBytes;
const
  cBytes: array[TRALCriptoOpenSSLTypes] of IntegerRAL = (16, 24, 32);
  cBits: array[TRALCriptoOpenSSLTypes] of IntegerRAL = (128, 192, 256);
begin
  Result := StringToBytesUTF8(Key);
  if Length(Result) <> cBytes[FAESType] then
    raise ERALException.CreateFmt(ecAESKeySize, [cBits[FAESType], cBytes[FAESType]]);
end;

function TRALCriptoOpenSSL.Mac(const AKey: TBytes; AData: TStream): TBytes;
var
  vHash: TRALSHA2_32;
  vMacKey, vSalt, vBuf: TBytes;
  vRead: IntegerRAL;
begin
  // the MAC key of TRALCriptoAES: SHA-256(key || 'ral-mac')
  vSalt := StringToBytesUTF8('ral-mac');
  SetLength(vMacKey, Length(AKey) + Length(vSalt));
  Move(AKey[0], vMacKey[0], Length(AKey));
  Move(vSalt[0], vMacKey[Length(AKey)], Length(vSalt));
  vHash := TRALSHA2_32.Create;
  try
    vHash.Version := rsv256;
    vHash.HashBegin;
    vHash.HashUpdate(@vMacKey[0], Length(vMacKey));
    vMacKey := vHash.HashEnd;
    vHash.HMACBegin(vMacKey);
    SetLength(vBuf, RALWorkBufferSize(AData));
    AData.Position := 0;
    repeat
      vRead := AData.Read(vBuf[0], Length(vBuf));
      if vRead > 0 then
        vHash.HMACUpdate(@vBuf[0], vRead);
    until vRead <= 0;
    Result := vHash.HMACEnd;
  finally
    vHash.Free;
  end;
end;

function TRALCriptoOpenSSL.EncryptAsStream(AValue: TStream): TStream;
var
  vKey, vIV, vMac: TBytes;
begin
  vKey := KeyBytes;
  { a new IV per message, sent ahead of the ciphertext: two equal messages
    never cipher alike }
  vIV := RandomBytes(cIVSize);
  AValue.Position := 0;
  Result := TMemoryStream.Create;
  try
    Result.WriteBuffer(vIV[0], cIVSize);
    TRALOpenSSL.GetInstance.EncryptAESStream(AValue, Result, vKey, vIV, aesCBC);
    // encrypt-then-MAC: a byte flipped on the way fails the check
    vMac := Mac(vKey, Result);
    Result.Position := Result.Size;
    Result.WriteBuffer(vMac[0], cMacSize);
    Result.Position := 0;
  except
    Result.Free;
    raise;
  end;
end;

function TRALCriptoOpenSSL.DecryptAsStream(AValue: TStream): TStream;
var
  vKey, vIV, vTag, vMac: TBytes;
  vData, vCipher: TMemoryStream;
  vSize: Int64RAL;
begin
  vKey := KeyBytes;
  vSize := AValue.Size;
  if (vSize < cIVSize + 16 + cMacSize) or ((vSize - cIVSize - cMacSize) mod 16 <> 0) then
    raise ERALException.Create(ecCryptInvalidLength);
  vData := TMemoryStream.Create;
  vCipher := TMemoryStream.Create;
  try
    AValue.Position := 0;
    vData.CopyFrom(AValue, vSize - cMacSize);
    SetLength(vTag, cMacSize);
    AValue.ReadBuffer(vTag[0], cMacSize);
    vMac := Mac(vKey, vData);
    // in constant time, and before a single block is decrypted
    if not RALSameBytes(vMac, vTag) then
      raise ERALException.Create(ecCryptInvalidMAC);
    SetLength(vIV, cIVSize);
    Move(vData.Memory^, vIV[0], cIVSize);
    vData.Position := cIVSize;
    vCipher.CopyFrom(vData, vData.Size - cIVSize);
    vCipher.Position := 0;
    Result := TMemoryStream.Create;
    try
      TRALOpenSSL.GetInstance.DecryptAESStream(vCipher, Result, vKey, vIV, aesCBC);
      Result.Position := 0;
    except
      Result.Free;
      raise;
    end;
  finally
    vCipher.Free;
    vData.Free;
  end;
end;

end.
