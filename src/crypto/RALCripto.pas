/// Unit that stores cryptographic functions used in PascalRAL
unit RALCripto;

interface

uses
  Classes, SysUtils,
  RALExceptions, RALErrorCodes, RALTypes, RALStream, RALBase64, RALConsts, RALHexadecimal;

type

  /// Class for the cryptographic definitions
  TRALCriptoOptions = class(TPersistent)
  private
    FAuthData: StringRAL;
    FAuthStatus: IntegerRAL;
    FCriptType: TRALCriptoType;
    FKey: StringRAL;
    FRequired: boolean;
  protected
    procedure AssignTo(Dest: TPersistent); override;
  public
    constructor Create;

    /// AuthData, with AuthStatus after it when there is one: what the MAC covers.
    function AuthText: StringRAL;

    { What the MAC of the body covers besides IV and ciphertext, which both ends
      compute alone (RALCriptoContext); empty keeps the MAC over the bytes only. }
    property AuthData: StringRAL read FAuthData write FAuthData;
    /// Status of the answer the body belongs to, covered by the MAC; 0 for a request.
    property AuthStatus: IntegerRAL read FAuthStatus write FAuthStatus;
  published
    /// The cipher.
    property CriptType: TRALCriptoType read FCriptType write FCriptType;
    /// The key text both ends share.
    property Key: StringRAL read FKey write FKey;
    { On a client with a cipher: an answer below 400 whose body comes in clear
      fails the call (ecCryptAnswerPlain), as one a man in the middle stripped
      would; an error answer keeps its status and its plain text. }
    property Required: boolean read FRequired write FRequired default True;
  end;

  /// How the input or output of a cipher is written: raw, base64 or hexadecimal.
  TRALCriptoInOutType = (cotNone, cotBase64, cotHEX);

  /// Base class for all crypto functions
  TRALCripto = class
  private
    FIntputType : TRALCriptoInOutType;
    FKey: StringRAL;
    FOutputType : TRALCriptoInOutType;
  protected
    /// Decodes AValue by IntputType, decrypts it and encodes the result by OutputType.
    function BeforeDecrypt(AValue: TStream): TStream;
    /// Decodes AValue by IntputType, encrypts it and encodes the result by OutputType.
    function BeforeEncrypt(AValue: TStream): TStream;
    /// Whether the cipher is ready to run.
    function CanCript : boolean; virtual;
    procedure SetKey(const AValue: StringRAL); virtual;
  public
    constructor Create;

    /// Decrypts a string (raw bytes with ABinary, else UTF-8).
    function Decrypt(const AValue: StringRAL; ABinary : boolean = false): StringRAL; overload;
    /// Decrypts a byte array.
    function Decrypt(AValue: TBytes): StringRAL; overload;
    /// Decrypts a stream.
    function Decrypt(AValue: TStream): StringRAL; overload;
    /// Decrypts a string into bytes.
    function DecryptAsBytes(const AValue: StringRAL): TBytes; overload;
    /// Decrypts a byte array into bytes.
    function DecryptAsBytes(AValue: TBytes): TBytes; overload;
    /// Decrypts a stream into bytes.
    function DecryptAsBytes(AValue: TStream): TBytes; overload;
    /// Decrypts AValue into a new stream, owned by the caller.
    function DecryptAsStream(AValue: TStream): TStream; virtual; abstract;
    /// Encrypts a string (raw bytes with ABinary, else UTF-8).
    function Encrypt(const AValue: StringRAL; ABinary : boolean = false): StringRAL; overload;
    /// Encrypts a byte array.
    function Encrypt(AValue: TBytes): StringRAL; overload;
    /// Encrypts a stream.
    function Encrypt(AValue: TStream): StringRAL; overload;
    /// Encrypts a string into bytes.
    function EncryptAsBytes(const AValue: StringRAL): TBytes; overload;
    /// Encrypts a byte array into bytes.
    function EncryptAsBytes(AValue: TBytes): TBytes; overload;
    /// Encrypts a stream into bytes.
    function EncryptAsBytes(AValue: TStream): TBytes; overload;
    /// Encrypts AValue into a new stream, owned by the caller.
    function EncryptAsStream(AValue: TStream): TStream; virtual; abstract;
  published
    /// How the input is written.
    property IntputType: TRALCriptoInOutType read FIntputType write FIntputType;
    /// The key text.
    property Key: StringRAL read FKey write SetKey;
    /// How the output is written.
    property OutputType: TRALCriptoInOutType read FOutputType write FOutputType;
  end;

const
  /// Header that carries the nonce of an encrypted exchange (RALCriptoNonce).
  RALCriptoNonceHeader = 'Encription-Nonce';
  /// Default TRALCriptoPlugin.ReplayCacheSize: encrypted bodies remembered.
  RALCriptoReplayCacheSize = 1000000;
  /// Default TRALCriptoPlugin.ReplayWindow, in seconds.
  RALCriptoReplayWindow = 300;

{ What the MAC of an encrypted body covers for one exchange: the direction, the
  method and the nonce of the request; the answer adds its status (AuthStatus).
  Both ends build it alone, so a body moved elsewhere fails its MAC. }
function RALCriptoContext(AResponse: boolean; const AMethod, ANonce: StringRAL): StringRAL;
/// A new nonce for an encrypted exchange: Unix seconds, '.', 32 random hex digits.
function RALCriptoNonce: StringRAL;
{ The Unix seconds of ANonce in ATime; False when it does not have the shape
  RALCriptoNonce gives (digits, '.', 16 to 64 hex digits). }
function RALCriptoNonceTime(const ANonce: StringRAL; out ATime: Int64RAL): boolean;

implementation

uses
  DateUtils, RALTools;

function RALCriptoContext(AResponse: boolean; const AMethod, ANonce: StringRAL): StringRAL;
begin
  if AResponse then
    Result := 'ral-body/2|response|' + AMethod + '|' + ANonce
  else
    Result := 'ral-body/2|request|' + AMethod + '|' + ANonce;
end;

function RALCriptoNonce: StringRAL;
const
  cHex: array[0..15] of AnsiChar = '0123456789abcdef';
var
  vBytes: TBytes;
  vInt: IntegerRAL;
  vRandom: StringRAL;
begin
  vBytes := RandomBytes(16);
  SetLength(vRandom, 32);
  for vInt := 0 to 15 do
  begin
    vRandom[POSINISTR + vInt * 2] := CharRAL(cHex[vBytes[vInt] shr 4]);
    vRandom[POSINISTR + vInt * 2 + 1] := CharRAL(cHex[vBytes[vInt] and 15]);
  end;
  Result := StringRAL(IntToStr(DateTimeToUnix(RALDateTimeToGMT(Now)))) + '.' + vRandom;
end;

function RALCriptoNonceTime(const ANonce: StringRAL; out ATime: Int64RAL): boolean;
var
  vDot, vInt: IntegerRAL;
begin
  Result := False;
  ATime := 0;
  vDot := Pos(StringRAL('.'), ANonce);
  if (vDot < 2) or (vDot > 12) or (Length(ANonce) - vDot < 16) or
     (Length(ANonce) - vDot > 64) then
    Exit;
  for vInt := POSINISTR to vDot - 1 do
    if not (ANonce[vInt] in ['0'..'9']) then
      Exit;
  for vInt := vDot + 1 to RALHighStr(ANonce) do
    if not (ANonce[vInt] in ['0'..'9', 'a'..'f', 'A'..'F']) then
      Exit;
  ATime := StrToInt64Def(string(Copy(ANonce, POSINISTR, vDot - POSINISTR)), -1);
  Result := ATime >= 0;
end;

{ TRALCriptoOptions }

procedure TRALCriptoOptions.AssignTo(Dest: TPersistent);
begin
  if Dest is TRALCriptoOptions then
    RALAssignProperties(Self, Dest)
  else
    inherited AssignTo(Dest);
end;

function TRALCriptoOptions.AuthText: StringRAL;
begin
  if (FAuthData = '') or (FAuthStatus <= 0) then
    Result := FAuthData
  else
    Result := FAuthData + '|' + StringRAL(IntToStr(FAuthStatus));
end;

constructor TRALCriptoOptions.Create;
begin
  inherited;
  FKey := '';
  FCriptType := crNone;
  FRequired := True;
end;

{ TRALCripto }

procedure TRALCripto.SetKey(const AValue: StringRAL);
begin
  if FKey = AValue then
    Exit;

  FKey := AValue;
end;

function TRALCripto.Encrypt(const AValue: StringRAL; ABinary : boolean): StringRAL;
var
  vStream: TStream;
begin
  if ABinary then
    vStream := StringToStream(AValue)
  else
    vStream := StringToStreamUTF8(AValue);

  try
    vStream.Position := 0;
    Result := Encrypt(vStream);
  finally
    FreeAndNil(vStream);
  end;
end;

function TRALCripto.Decrypt(const AValue: StringRAL; ABinary : boolean): StringRAL;
var
  vStream: TStream;
begin
  if AValue = '' then
    raise ERALException.Create(ecHMACEmptyText);

  if ABinary then
    vStream := StringToStream(AValue)
  else
    vStream := StringToStreamUTF8(AValue);

  try
    vStream.Position := 0;
    Result := Decrypt(vStream);
  finally
    FreeAndNil(vStream);
  end;
end;

function TRALCripto.Encrypt(AValue: TStream): StringRAL;
var
  vStream: TStream;
begin
  { TODO -cCompatibility : make this work on older Delphi versions }
  vStream := nil;
  try
    vStream := BeforeEncrypt(AValue);
    vStream.Position := 0;

    Result := StreamToByteString(vStream);
  finally
    FreeAndNil(vStream);
  end;
end;

function TRALCripto.BeforeDecrypt(AValue: TStream): TStream;
var
  vStreamInput, vStreamEnc: TStream;
begin
  if not CanCript then
    Exit;

  case FIntputType of
    cotNone: begin
      Result := DecryptAsStream(AValue);
    end;
    cotBase64: begin
      vStreamInput := TRALBase64.DecodeAsStream(AValue);
      try
        Result := DecryptAsStream(vStreamInput);
      finally
        FreeAndNil(vStreamInput);
      end;
    end;
    cotHEX: begin
      vStreamInput := TRALHexadecimal.DecodeAsStream(AValue);
      try
        Result := DecryptAsStream(vStreamInput);
      finally
        FreeAndNil(vStreamInput);
      end;
    end;
  end;

  Result.Position := 0;

  case FOutputType of
    cotBase64: begin
      vStreamEnc := TRALBase64.EncodeAsStream(Result);
      FreeAndNil(Result);
      Result := vStreamEnc;
    end;
    cotHEX: begin
      vStreamEnc := TRALHexadecimal.EncodeAsStream(Result);
      FreeAndNil(Result);
      Result := vStreamEnc;
    end;
  end;
end;

function TRALCripto.BeforeEncrypt(AValue: TStream): TStream;
var
  vStreamInput, vStreamEnc : TStream;
begin
  if not CanCript then
    Exit;

  case FIntputType of
    cotNone : begin
      Result := EncryptAsStream(AValue);
    end;
    cotBase64: begin
      vStreamInput := TRALBase64.DecodeAsStream(AValue);
      try
        Result := EncryptAsStream(vStreamInput);
      finally
        FreeAndNil(vStreamInput);
      end;
    end;
    cotHEX: begin
      vStreamInput := TRALHexadecimal.DecodeAsStream(AValue);
      try
        Result := EncryptAsStream(vStreamInput);
      finally
        FreeAndNil(vStreamInput);
      end;
    end;
  end;

  Result.Position := 0;

  case FOutputType of
    cotBase64: begin
      vStreamEnc := TRALBase64.EncodeAsStream(Result);
      FreeAndNil(Result);
      Result := vStreamEnc;
    end;
    cotHEX: begin
      vStreamEnc := TRALHexadecimal.EncodeAsStream(Result);
      FreeAndNil(Result);
      Result := vStreamEnc;
    end;
  end;
end;

function TRALCripto.CanCript: boolean;
begin
  Result := True;
end;

constructor TRALCripto.Create;
begin
  FOutputType := cotNone;
end;

function TRALCripto.Decrypt(AValue: TStream): StringRAL;
var
  vStream: TStream;
begin
  { TODO -cCompatibility : make this work on older Delphi versions }
  vStream := nil;
  try
    vStream := BeforeDecrypt(AValue);
    vStream.Position := 0;

    Result := StreamToString(vStream);
  finally
    FreeAndNil(vStream);
  end;
end;

function TRALCripto.Encrypt(AValue: TBytes): StringRAL;
var
  vStream: TStream;
begin
  vStream := BytesToStream(AValue);
  try
    Result := Encrypt(vStream);
  finally
    FreeAndNil(vStream);
  end;
end;

function TRALCripto.Decrypt(AValue: TBytes): StringRAL;
var
  vStream: TStream;
begin
  vStream := BytesToStream(AValue);
  try
    Result := Decrypt(vStream);
  finally
    FreeAndNil(vStream);
  end;
end;

function TRALCripto.EncryptAsBytes(const AValue: StringRAL): TBytes;
var
  vStream: TStream;
begin
  vStream := StringToStream(AValue);
  try
    Result := EncryptAsBytes(vStream);
  finally
    FreeAndNil(vStream);
  end;
end;

function TRALCripto.DecryptAsBytes(const AValue: StringRAL): TBytes;
var
  vStream: TStream;
begin
  vStream := StringToStream(AValue);
  try
    Result := DecryptAsBytes(vStream);
  finally
    FreeAndNil(vStream);
  end;
end;

function TRALCripto.EncryptAsBytes(AValue: TStream): TBytes;
var
  vResult: TStream;
begin
  vResult := BeforeEncrypt(AValue);
  try
    Result := StreamToBytes(vResult);
  finally
    FreeAndNil(vResult);
  end;
end;

function TRALCripto.DecryptAsBytes(AValue: TStream): TBytes;
var
  vResult: TStream;
begin
  vResult := BeforeDecrypt(AValue);
  try
    Result := StreamToBytes(vResult);
  finally
    FreeAndNil(vResult);
  end;
end;

function TRALCripto.EncryptAsBytes(AValue: TBytes): TBytes;
var
  vStream: TStream;
begin
  vStream := BytesToStream(AValue);
  try
    Result := EncryptAsBytes(vStream);
  finally
    FreeAndNil(vStream);
  end;
end;

function TRALCripto.DecryptAsBytes(AValue: TBytes): TBytes;
var
  vStream: TStream;
begin
  vStream := BytesToStream(AValue);
  try
    Result := DecryptAsBytes(vStream);
  finally
    FreeAndNil(vStream);
  end;
end;

end.
