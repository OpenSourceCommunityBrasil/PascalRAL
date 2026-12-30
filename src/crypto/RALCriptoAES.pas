{ Unit for AES Criptography functions
  AES-CBC with PKCS#7 padding. The wire format is IV (16 bytes, random per
  message), the ciphertext and an HMAC-SHA256, as the Content-Encription header
  (aesNNNcbc_pkcs7) announces. }
unit RALCriptoAES;

{$I ..\core\PascalRAL.inc}

interface

uses
  Classes, SysUtils,
  RALExceptions, RALErrorCodes, RALCripto, RALTypes, RALConsts, RALTools, RALStream, RALHashBase, RALSHA2_32,
  RALAESCore;

type
  /// The AES key size.
  TRALAESType = (tAES128, tAES192, tAES256);

  /// How the AES key comes out of the text key - see RALCriptoKeyDerivation
  TRALKeyDerivation = (rkdNone, rkdPBKDF2);

  { The block cipher itself, chained in CBC, on RALAESCore (AES-NI or the
    constant-time Pascal AES). One instance carries the chain - the IV, then
    the last ciphertext block - across successive buffers, so a stream is
    ciphered in pieces without breaking it. }
  TRALCriptoAESCipher = class
  private
    FInput: PByte;
    FInputLen: IntegerRAL;
    /// The expanded key the blocks go through.
    FKey: TRALAESKey;
    { What FKey was built from: 0 nothing, 1 WordKeys as encryption sees them
      (the first round key), 2 as decryption sees them (the last one), 3 given
      whole by TRALCriptoAES (both) }
    FKeyFrom: Byte;
    FOutput: PByte;
    FOutputLen: IntegerRAL;
    /// The previous ciphertext block: the CBC chain.
    FPrev: array [0 .. 15] of Byte;
    FWordKeys: PCardinal;
    FWordKeysLen: IntegerRAL;

    /// Takes AKey whole, WordKeys pointing into the copy (AForDecrypt: at its last round key).
    procedure AssignKey(const AKey: TRALAESKey; AForDecrypt: Boolean);
    { Builds FKey from WordKeys when they changed: WordKeysLen words from
      WordKeys up (encryption) or below it (decryption) }
    procedure PrepareKey(AForDecrypt: Boolean);
    procedure SetWordKeys(AValue: PCardinal);
    procedure SetWordKeysLen(AValue: IntegerRAL);
  public
    /// Wipes the key copy.
    destructor Destroy; override;

    /// Decrypts InputLen bytes of Input into Output, in CBC.
    procedure DecryptAES;
    /// Encrypts InputLen bytes of Input into Output, in CBC.
    procedure EncryptAES;
    /// starts the chain: the IV of the message
    procedure SetIV(const AIV: TBytes);

    { The bytes to cipher; whole blocks (a trailing partial block is left
      alone). Input and Output may be the same buffer. }
    property Input: PByte read FInput write FInput;
    /// Bytes at Input.
    property InputLen: IntegerRAL read FInputLen write FInputLen;
    /// Where the result goes.
    property Output: PByte read FOutput write FOutput;
    /// Bytes written to Output.
    property OutputLen: IntegerRAL read FOutputLen write FOutputLen;
    { The round keys as words read from their bytes (FIPS-197 order): the first
      one for EncryptAES, the last one for DecryptAES. }
    property WordKeys: PCardinal read FWordKeys write SetWordKeys;
    /// Words of the expanded key past the one WordKeys points at (4 * rounds).
    property WordKeysLen: IntegerRAL read FWordKeysLen write SetWordKeysLen;
  end;

  { AES Criptography class. Pascal, with no library: its blocks go through
    RALAESCore, AES-NI where the processor has it and a bitsliced
    constant-time AES elsewhere, so a process sharing the CPU cache learns
    nothing by timing it; every path gives the same bytes, which
    TRALCriptoOpenSSL, OpenSSL or any standard AES-CBC reads }
  TRALCriptoAES = class(TRALCripto)
  private
    FAESType: TRALAESType;
    FAuthData: StringRAL;
    /// The expanded key.
    FKey: TRALAESKey;

    { the bytes the cipher and the MAC are keyed from: the text key's own, or
      what RALCriptoKeyDerivation stretches out of it }
    function KeyBytes: TBytes;
  protected
    /// Raises ecCryptEmptyKey when no key was set.
    function CheckKey: boolean;
    { The MAC over AStream[AStart, AEnd) - IV and ciphertext - read in pieces,
      compared in constant time with the 32 bytes at AEnd. Raises when they
      differ; nothing is decrypted before this says yes }
    procedure CheckMac(AStream: TStream; AStart, AEnd: Int64RAL);
    /// a cipher positioned on this key, ready for SetIV
    function CreateCipher(AForDecrypt: boolean): TRALCriptoAESCipher;
    { AStream[AStart, AEnd) holds IV and ciphertext: decrypts it, handing each
      piece of plaintext to AOutput at AWriteAt (-1 = where AOutput is), and
      answers the plaintext size. Shared by DecryptTo and DecryptInPlace }
    function DecryptRange(AStream: TStream; AStart, AEnd: Int64RAL;
      AOutput: TStream; AWriteAt: Int64RAL): Int64RAL;
    /// Expands the key of Key and AESType (RALAESExpandKey).
    procedure KeyExpansion;
    /// HMAC-SHA256 of a whole stream under MacKey
    function Mac(AData: TStream): TBytes;
    { Starts the HMAC of a message under MacKey and, when AuthData is set, the
      key size and AuthData ahead of the IV, length first }
    procedure MacBegin(AHash: TRALSHA2_32);
    /// the HMAC key, derived from the cipher key
    function MacKey: TBytes;
    /// AByte times AMult in GF(2^8).
    class function Multi(AMult: integer; AByte: byte): byte;
    /// AValue times 2 in GF(2^8).
    class function Multi02(AValue: byte): byte;
    /// Key expansion
    function RotWord(AInt: Cardinal): Cardinal;
    procedure SetAESType(AValue: TRALAESType);
    procedure SetKey(const AValue: StringRAL); override;
    /// The S-box applied to each byte of a word, in constant time (RALAESSubWord).
    function SubWord(AInt: Cardinal): Cardinal;
    /// The four bytes of a word, most significant first.
    function WordToBytes(AInt: Cardinal): TBytes;
  public
    constructor Create;

    /// The round key AIndex, in bytes.
    function AESKeys(AIndex: integer): TBytes;
    /// Round keys of the key size (Nr + 1).
    function CountKeys: integer;
    function DecryptAsStream(AValue: TStream): TStream; override;
    { In place: the plaintext overwrites the ciphertext of AStream, which holds
      IV, ciphertext and MAC from AStart. Answers the plaintext size; the
      plaintext is at AStart + 16 - read it through RALStreamSlice. For a stream
      nobody else reads afterwards }
    function DecryptInPlace(AStream: TStream; AStart: Int64RAL = 0): Int64RAL;
    { The plaintext of the whole AInput (IV, ciphertext, MAC), written to
      AOutput. An empty AInput is an empty body, not an error. }
    procedure DecryptTo(AInput, AOutput: TStream);
    function EncryptAsStream(AValue: TStream): TStream; override;
    { In place: AStream holds, from AStart, 16 bytes reserved for the IV and
      then the plaintext; on return it holds IV, ciphertext and MAC there. The
      padding and the MAC make it grow by up to 48 bytes }
    procedure EncryptInPlace(AStream: TStream; AStart: Int64RAL = 0);
    { The four ways the body goes through the cipher. All of them work with
      two buffers of DEFAULTBUFFERSTREAMSIZE and sign with an incremental
      HMAC, so none holds a second copy of the message; the wire format is IV
      (16), ciphertext with PKCS#7 padding, HMAC-SHA256 (32) over AuthData, IV
      and ciphertext. }
    /// IV, ciphertext and MAC of the whole AInput, written to AOutput
    procedure EncryptTo(AInput, AOutput: TStream);
    /// The round keys in hexadecimal, one per line; the caller frees the list.
    function KeysToList: TStringList;

    { What the MAC covers besides IV and ciphertext (RALCriptoContext); both ends
      must set the same. Empty, the MAC is over IV and ciphertext alone. }
    property AuthData: StringRAL read FAuthData write FAuthData;
  published
    /// The key size; assigning it expands the key again.
    property AESType: TRALAESType read FAESType write SetAESType;
  end;

var
  { How every client and server of the process turns CriptoOptions.Key into
    the AES key. rkdPBKDF2, the default, stretches it with PBKDF2-HMAC-SHA256,
    100 000 rounds over RALCriptoKeySalt, worked out once per key and kept:
    every guess at a key costs those rounds. rkdNone uses the key's bytes as
    they are, cut to the AES size, and refuses a shorter one (ecCryptWeakKey):
    for a key of random bytes only. Both ends have to agree, or every body
    fails its MAC; nothing on the wire changes otherwise. }
  RALCriptoKeyDerivation: TRALKeyDerivation = rkdPBKDF2;
  { The PBKDF2 salt of rkdPBKDF2: give each installation its own (both ends the
    same), so a table of common keys made for one serves no other. Set it
    before the first body is ciphered. }
  RALCriptoKeySalt: StringRAL = 'ral-kdf';

implementation

uses
  SyncObjs;

const
  /// PBKDF2 rounds of rkdPBKDF2.
  cKDFRounds = 100000;
  { distinct keys kept derived; past that the list starts over instead of
    growing with a process that keeps changing keys }
  cKDFKept = 16;

type
  /// A key text and the key PBKDF2 derived from it.
  TRALDerivedKey = record
    /// The key text.
    Text: StringRAL;
    /// The salt it was derived with.
    Salt: StringRAL;
    /// The derived key.
    Bytes: TBytes;
  end;

var
  /// The keys derived so far.
  gDerived: array of TRALDerivedKey;
  /// Guards gDerived.
  gDerivedLock: TCriticalSection = nil;

{ PBKDF2 of AKey, cached per key, since a cipher is built for every body.
  Derived outside the lock: two threads meeting a new key may both derive it }
function DerivedKey(const AKey: StringRAL): TBytes;
var
  vInt: IntegerRAL;
  vSalt: StringRAL;
begin
  vSalt := RALCriptoKeySalt;
  gDerivedLock.Enter;
  try
    for vInt := 0 to High(gDerived) do
      if (gDerived[vInt].Text = AKey) and (gDerived[vInt].Salt = vSalt) then
      begin
        { a copy: the callers resize and write into what they get }
        Result := Copy(gDerived[vInt].Bytes, 0, Length(gDerived[vInt].Bytes));
        Exit;
      end;
  finally
    gDerivedLock.Leave;
  end;

  Result := RALPBKDF2SHA256(StringToBytesUTF8(AKey), StringToBytesUTF8(vSalt),
    cKDFRounds, 32);

  gDerivedLock.Enter;
  try
    if Length(gDerived) >= cKDFKept then
      SetLength(gDerived, 0);
    SetLength(gDerived, Length(gDerived) + 1);
    gDerived[High(gDerived)].Text := AKey;
    gDerived[High(gDerived)].Salt := vSalt;
    gDerived[High(gDerived)].Bytes := Result;
  finally
    gDerivedLock.Leave;
  end;
end;

const
  /// Rounds per key size (Nr).
  cNumberRounds: array [TRALAESType] of integer = (10, 12, 14); // nr
  /// Key length in 32-bit words (Nk).
  cKeyLength: array [TRALAESType] of integer = (4, 6, 8); // nk
  /// Block length in 32-bit words (Nb).
  cBlockSize: integer = 4; // nb
  /// Bytes of the HMAC-SHA256 after the ciphertext.
  cMacSize = 32; // HMAC-SHA256

  { TRALCriptoAESCipher }

destructor TRALCriptoAESCipher.Destroy;
begin
  RALAESWipe(FKey);
  inherited;
end;

procedure TRALCriptoAESCipher.AssignKey(const AKey: TRALAESKey; AForDecrypt: Boolean);
begin
  FKey := AKey;
  FKeyFrom := 3;
  FWordKeysLen := cBlockSize * FKey.Rounds;
  if AForDecrypt then
    FWordKeys := PCardinal(@FKey.EncKeys[4 * FWordKeysLen])
  else
    FWordKeys := PCardinal(@FKey.EncKeys[0]);
end;

procedure TRALCriptoAESCipher.PrepareKey(AForDecrypt: Boolean);
var
  vFrom: Byte;
  vStart: PByte;
begin
  if AForDecrypt then
    vFrom := 2
  else
    vFrom := 1;
  if (FKeyFrom = 3) or (FKeyFrom = vFrom) then
    Exit;
  if (FWordKeys = nil) or (FWordKeysLen <= 0) then
    raise ERALException.Create(ecCryptEmptyKey);
  vStart := PByte(FWordKeys);
  if AForDecrypt then
    Dec(vStart, 4 * FWordKeysLen);
  RALAESKeyFromRounds(vStart, FWordKeysLen div cBlockSize, FKey);
  if FKey.Rounds = 0 then
    raise ERALException.Create(ecCryptEmptyKey);
  FKeyFrom := vFrom;
end;

procedure TRALCriptoAESCipher.SetWordKeys(AValue: PCardinal);
begin
  FWordKeys := AValue;
  FKeyFrom := 0;
end;

procedure TRALCriptoAESCipher.SetWordKeysLen(AValue: IntegerRAL);
begin
  FWordKeysLen := AValue;
  FKeyFrom := 0;
end;

procedure TRALCriptoAESCipher.SetIV(const AIV: TBytes);
begin
  FillChar(FPrev[0], 16, 0);
  if Length(AIV) >= 16 then
    Move(AIV[0], FPrev[0], 16);
end;

procedure TRALCriptoAESCipher.EncryptAES;
var
  vBytes: IntegerRAL;
begin
  PrepareKey(False);
  vBytes := (FInputLen div 16) * 16;
  // CBC: each plaintext block is chained with the previous ciphertext block
  // (the IV for the first one); FPrev ends on the last ciphertext block
  RALAESEncryptCBC(FKey, @FPrev[0], FInput, FOutput, vBytes div 16);
  FOutputLen := FInputLen;
  Inc(FInput, vBytes);
  Inc(FOutput, vBytes);
  FInputLen := 0;
end;

procedure TRALCriptoAESCipher.DecryptAES;
var
  vBytes: IntegerRAL;
begin
  PrepareKey(True);
  vBytes := (FInputLen div 16) * 16;
  RALAESDecryptCBC(FKey, @FPrev[0], FInput, FOutput, vBytes div 16);
  FOutputLen := FInputLen;
  Inc(FInput, vBytes);
  Inc(FOutput, vBytes);
  FInputLen := 0;
end;

{ TRALCriptoAES }

function TRALCriptoAES.RotWord(AInt: Cardinal): Cardinal;
var
  vNum: TBytes;
  vByte: byte;
begin
  vNum := WordToBytes(AInt);

  vByte := vNum[0];
  vNum[0] := vNum[1];
  vNum[1] := vNum[2];
  vNum[2] := vNum[3];
  vNum[3] := vByte;

  Move(vNum[0], Result, 4);
end;

function TRALCriptoAES.SubWord(AInt: Cardinal): Cardinal;
begin
  Result := RALAESSubWord(AInt);
end;

function TRALCriptoAES.WordToBytes(AInt: Cardinal): TBytes;
begin
  Result := nil;
  SetLength(Result, 4);
  Move(AInt, Result[0], 4);
end;

function TRALCriptoAES.CreateCipher(AForDecrypt: boolean): TRALCriptoAESCipher;
begin
  Result := TRALCriptoAESCipher.Create;
  // decrypting walks the round keys backwards, from the last one
  Result.AssignKey(FKey, AForDecrypt);
end;

procedure TRALCriptoAES.SetAESType(AValue: TRALAESType);
begin
  if FAESType = AValue then
    Exit;

  FAESType := AValue;
  KeyExpansion;
end;

procedure TRALCriptoAES.SetKey(const AValue: StringRAL);
begin
  inherited SetKey(AValue);
  KeyExpansion;
end;

function TRALCriptoAES.CheckKey: boolean;
begin
  if FKey.Rounds = 0 then
  begin
    raise ERALException.Create(ecCryptEmptyKey);
  end
  else
    Result := True;
end;

procedure TRALCriptoAES.KeyExpansion;
var
  vKey: TBytes;
  vSize: IntegerRAL;
begin
  RALAESWipe(FKey);
  if Length(Key) = 0 then
    Exit;

  { cut to the AES size. A raw key shorter than it is a password, which a
    captured message lets anyone guess at full speed: refused }
  vSize := 4 * cKeyLength[FAESType];
  vKey := KeyBytes;
  if Length(vKey) < vSize then
    raise ERALException.CreateFmt(ecCryptWeakKey, [vSize]);
  RALAESExpandKey(@vKey[0], vSize, FKey);
end;

constructor TRALCriptoAES.Create;
begin
  inherited;
  FAESType := tAES128;
end;

function TRALCriptoAES.KeyBytes: TBytes;
begin
  if RALCriptoKeyDerivation = rkdPBKDF2 then
    Result := DerivedKey(Key)
  else
    Result := StringToBytesUTF8(Key);
end;

function TRALCriptoAES.MacKey: TBytes;
var
  vSha: TRALSHA2_32;
  vBytes, vSalt: TBytes;
  vStream, vDigest: TStream;
begin
  { a key of its own for the MAC, derived from the cipher key: the same bytes
    must not serve two algorithms. SHA-256 of key || 'ral-mac' is easy to
    reproduce outside RAL, which keeps the format readable by third parties }
  vBytes := KeyBytes;
  vSalt := StringToBytesUTF8('ral-mac');
  SetLength(vBytes, Length(vBytes) + Length(vSalt));
  Move(vSalt[0], vBytes[Length(vBytes) - Length(vSalt)], Length(vSalt));

  vSha := TRALSHA2_32.Create;
  vStream := BytesToStream(vBytes);
  try
    vSha.Version := rsv256;
    vSha.OutputType := rhotNone;
    vDigest := vSha.HashAsStream(vStream);
    try
      Result := StreamToBytes(vDigest);
    finally
      vDigest.Free;
    end;
  finally
    vStream.Free;
    vSha.Free;
  end;
end;

procedure TRALCriptoAES.MacBegin(AHash: TRALSHA2_32);
const
  cSizes: array[TRALAESType] of StringRAL = ('aes128', 'aes192', 'aes256');
var
  vBlock: TBytes;
  vLen: IntegerRAL;
begin
  AHash.HMACBegin(MacKey);
  if FAuthData = '' then
    Exit;
  { the length first: no two contexts give the same bytes, and the key size is
    the one announced only if both ends agree on it }
  vBlock := StringToBytesUTF8(cSizes[FAESType] + '|' + FAuthData);
  vLen := Length(vBlock);
  SetLength(vBlock, vLen + 4);
  Move(vBlock[0], vBlock[4], vLen);
  vBlock[0] := Byte(vLen shr 24);
  vBlock[1] := Byte(vLen shr 16);
  vBlock[2] := Byte(vLen shr 8);
  vBlock[3] := Byte(vLen);
  AHash.HMACUpdate(@vBlock[0], Length(vBlock));
end;

function TRALCriptoAES.Mac(AData: TStream): TBytes;
var
  vSha: TRALSHA2_32;
begin
  vSha := TRALSHA2_32.Create;
  try
    vSha.Version := rsv256;
    Result := vSha.HMACAsDigest(AData, MacKey);
  finally
    vSha.Free;
  end;
end;

/// Reads until ACount bytes or the end of the stream: TStream.Read may stop short.
function ReadFull(AStream: TStream; ABuffer: PByte; ACount: IntegerRAL): IntegerRAL;
var
  vRead: IntegerRAL;
begin
  Result := 0;
  while Result < ACount do
  begin
    vRead := AStream.Read((ABuffer + Result)^, ACount - Result);
    if vRead <= 0 then
      Break;
    Inc(Result, vRead);
  end;
end;

/// The size of the working buffers: whole blocks.
function CipherBufferSize: IntegerRAL;
begin
  Result := (DEFAULTBUFFERSTREAMSIZE div 16) * 16;
  if Result < 64 then
    Result := 64;
end;

procedure TRALCriptoAES.EncryptTo(AInput, AOutput: TStream);
var
  vIn, vOut, vIV, vMac: TBytes;
  vRead, vPad, vBufSize: IntegerRAL;
  vLast: boolean;
  vCipher: TRALCriptoAESCipher;
  vHash: TRALSHA2_32;
begin
  CheckKey;
  vBufSize := CipherBufferSize;
  { room for the padding block after a full buffer }
  SetLength(vIn, vBufSize + 16);
  SetLength(vOut, vBufSize + 16);

  { a fresh random IV per message, sent in clear ahead of the ciphertext: two
    equal messages under the same key must not cipher identically. Anyone
    holding the key reads it off the wire; that is how CBC works }
  vIV := RandomBytes(16);
  AOutput.WriteBuffer(vIV[0], 16);

  vHash := TRALSHA2_32.Create;
  vCipher := CreateCipher(False);
  try
    vHash.Version := rsv256;
    MacBegin(vHash);
    vHash.HMACUpdate(@vIV[0], 16);
    vCipher.SetIV(vIV);

    AInput.Position := 0;
    repeat
      vRead := ReadFull(AInput, @vIn[0], vBufSize);
      vLast := vRead < vBufSize;
      if vLast then
      begin
        { PKCS#7: 1 to 16 bytes of the value of their count - a whole block
          when the plaintext already ends on a block }
        vPad := 16 - (vRead mod 16);
        FillChar(vIn[vRead], vPad, vPad);
        Inc(vRead, vPad);
      end;
      vCipher.Input := @vIn[0];
      vCipher.Output := @vOut[0];
      vCipher.InputLen := vRead;
      vCipher.EncryptAES;
      AOutput.WriteBuffer(vOut[0], vRead);
      vHash.HMACUpdate(@vOut[0], vRead);
    until vLast;

    { encrypt-then-MAC: without it a byte flipped on the wire decrypted to
      different text with nobody the wiser }
    vMac := vHash.HMACEnd;
    AOutput.WriteBuffer(vMac[0], Length(vMac));
  finally
    vCipher.Free;
    vHash.Free;
  end;
end;

procedure TRALCriptoAES.EncryptInPlace(AStream: TStream; AStart: Int64RAL);
var
  vIn, vOut, vIV, vMac: TBytes;
  vRead, vPad, vBufSize: IntegerRAL;
  vPos, vEnd: Int64RAL;
  vLast: boolean;
  vCipher: TRALCriptoAESCipher;
  vHash: TRALSHA2_32;
begin
  CheckKey;
  vBufSize := CipherBufferSize;
  SetLength(vIn, vBufSize + 16);
  SetLength(vOut, vBufSize + 16);

  vIV := RandomBytes(16);
  AStream.Position := AStart;
  AStream.WriteBuffer(vIV[0], 16);

  vHash := TRALSHA2_32.Create;
  vCipher := CreateCipher(False);
  try
    vHash.Version := rsv256;
    MacBegin(vHash);
    vHash.HMACUpdate(@vIV[0], 16);
    vCipher.SetIV(vIV);

    { each piece is read, ciphered between the two buffers and written back
      where it came from; the last one grows by its padding }
    vPos := AStart + 16;
    vEnd := AStream.Size;
    repeat
      vRead := vBufSize;
      if vRead > vEnd - vPos then
        vRead := vEnd - vPos;
      AStream.Position := vPos;
      vRead := ReadFull(AStream, @vIn[0], vRead);
      vLast := vPos + vRead >= vEnd;
      if vLast then
      begin
        vPad := 16 - (vRead mod 16);
        FillChar(vIn[vRead], vPad, vPad);
        Inc(vRead, vPad);
      end;
      vCipher.Input := @vIn[0];
      vCipher.Output := @vOut[0];
      vCipher.InputLen := vRead;
      vCipher.EncryptAES;
      AStream.Position := vPos;
      AStream.WriteBuffer(vOut[0], vRead);
      vHash.HMACUpdate(@vOut[0], vRead);
      Inc(vPos, vRead);
    until vLast;

    vMac := vHash.HMACEnd;
    AStream.Position := vPos;
    AStream.WriteBuffer(vMac[0], Length(vMac));
    if AStream.Size > AStream.Position then
      AStream.Size := AStream.Position;
  finally
    vCipher.Free;
    vHash.Free;
  end;
end;

procedure TRALCriptoAES.CheckMac(AStream: TStream; AStart, AEnd: Int64RAL);
var
  vBuf, vMac, vTag: TBytes;
  vRead, vBufSize: IntegerRAL;
  vPos: Int64RAL;
  vHash: TRALSHA2_32;
begin
  vBufSize := CipherBufferSize;
  SetLength(vBuf, vBufSize);
  vHash := TRALSHA2_32.Create;
  try
    vHash.Version := rsv256;
    MacBegin(vHash);
    vPos := AStart;
    AStream.Position := vPos;
    while vPos < AEnd do
    begin
      vRead := vBufSize;
      if vRead > AEnd - vPos then
        vRead := AEnd - vPos;
      vRead := ReadFull(AStream, @vBuf[0], vRead);
      if vRead <= 0 then
        Break;
      vHash.HMACUpdate(@vBuf[0], vRead);
      Inc(vPos, vRead);
    end;
    vMac := vHash.HMACEnd;
  finally
    vHash.Free;
  end;

  SetLength(vTag, cMacSize);
  AStream.Position := AEnd;
  if ReadFull(AStream, @vTag[0], cMacSize) <> cMacSize then
    raise ERALException.Create(ecCryptInvalidLength);
  { in constant time: a body altered on the way, or one under another key,
    stops here }
  if not RALSameBytes(vMac, vTag) then
    raise ERALException.Create(ecCryptInvalidMAC);
end;

function TRALCriptoAES.DecryptRange(AStream: TStream; AStart, AEnd: Int64RAL;
  AOutput: TStream; AWriteAt: Int64RAL): Int64RAL;
var
  vIn, vOut, vIV: TBytes;
  vRead, vKeep, vBufSize, vInt: IntegerRAL;
  vPos: Int64RAL;
  vPad: Byte;
  vLast: boolean;
  vCipher: TRALCriptoAESCipher;
begin
  Result := 0;
  vBufSize := CipherBufferSize;
  SetLength(vIn, vBufSize);
  SetLength(vOut, vBufSize);

  SetLength(vIV, 16);
  AStream.Position := AStart;
  if ReadFull(AStream, @vIV[0], 16) <> 16 then
    raise ERALException.Create(ecCryptInvalidLength);

  vCipher := CreateCipher(True);
  try
    vCipher.SetIV(vIV);
    vPos := AStart + 16;
    repeat
      vRead := vBufSize;
      if vRead > AEnd - vPos then
        vRead := AEnd - vPos;
      AStream.Position := vPos;
      vRead := ReadFull(AStream, @vIn[0], vRead);
      vLast := vPos + vRead >= AEnd;
      vCipher.Input := @vIn[0];
      vCipher.Output := @vOut[0];
      vCipher.InputLen := vRead;
      vCipher.DecryptAES;

      vKeep := vRead;
      if vLast then
      begin
        { PKCS#7: the last byte says how many padding bytes there are, 1 to
          16, and all of them carry that same value. Anything else is a wrong
          key or an altered body, and the honest answer is an error }
        vPad := vOut[vRead - 1];
        if (vPad < 1) or (vPad > 16) or (vPad > vRead) then
          raise ERALException.Create(ecCryptInvalidPadding);
        for vInt := vRead - vPad to vRead - 1 do
          if vOut[vInt] <> vPad then
            raise ERALException.Create(ecCryptInvalidPadding);
        vKeep := vRead - vPad;
      end;

      if vKeep > 0 then
      begin
        if AWriteAt >= 0 then
          AOutput.Position := AWriteAt + Result;
        AOutput.WriteBuffer(vOut[0], vKeep);
      end;
      Inc(Result, vKeep);
      Inc(vPos, vRead);
    until vLast;
  finally
    vCipher.Free;
  end;
end;

procedure TRALCriptoAES.DecryptTo(AInput, AOutput: TStream);
var
  vSize, vEnd: Int64RAL;
begin
  CheckKey;
  vSize := AInput.Size;
  // an empty body is not ciphertext, it is an empty body: a GET without
  // content still passes through here when the connection is encrypted
  if vSize = 0 then
    Exit;
  // IV, at least one block in whole blocks, and the MAC: anything else is
  // not this cipher's output
  if (vSize < 16 + 16 + cMacSize) or ((vSize - 16 - cMacSize) mod 16 <> 0) then
    raise ERALException.Create(ecCryptInvalidLength);

  vEnd := vSize - cMacSize;
  CheckMac(AInput, 0, vEnd);
  DecryptRange(AInput, 0, vEnd, AOutput, -1);
end;

function TRALCriptoAES.DecryptInPlace(AStream: TStream; AStart: Int64RAL): Int64RAL;
var
  vSize, vEnd: Int64RAL;
begin
  CheckKey;
  Result := 0;
  vSize := AStream.Size - AStart;
  if vSize <= 0 then
    Exit;
  if (vSize < 16 + 16 + cMacSize) or ((vSize - 16 - cMacSize) mod 16 <> 0) then
    raise ERALException.Create(ecCryptInvalidLength);

  vEnd := AStream.Size - cMacSize;
  CheckMac(AStream, AStart, vEnd);
  { each plaintext piece lands on the ciphertext it came from, which later
    reads do not need: the reading position is always ahead of the writing }
  Result := DecryptRange(AStream, AStart, vEnd, AStream, AStart + 16);
end;

function TRALCriptoAES.EncryptAsStream(AValue: TStream): TStream;
var
  vBody: TRALBodyStream;
begin
  { through EncryptTo, which holds no second copy of the message }
  vBody := TRALBodyStream.Create(AValue.Size + 64);
  try
    EncryptTo(AValue, vBody);
    Result := vBody.Detach;
  finally
    vBody.Free;
  end;
end;

function TRALCriptoAES.DecryptAsStream(AValue: TStream): TStream;
var
  vBody: TRALBodyStream;
begin
  vBody := TRALBodyStream.Create(AValue.Size);
  try
    DecryptTo(AValue, vBody);
    Result := vBody.Detach;
  finally
    vBody.Free;
  end;
end;

function TRALCriptoAES.AESKeys(AIndex: integer): TBytes;
begin
  if not CheckKey then
    Exit;

  Result := nil;
  if (AIndex >= 0) and (AIndex < CountKeys) then
  begin
    SetLength(Result, 16);
    Move(FKey.EncKeys[16 * AIndex], Result[0], 16);
  end;
end;

function TRALCriptoAES.CountKeys: integer;
begin
  Result := cNumberRounds[FAESType] + 1;
end;

function TRALCriptoAES.KeysToList: TStringList;
var
  vInt1, vInt2: integer;
  vStr: StringRAL;
  vKey: TBytes;
begin
  Result := nil;
  if not CheckKey then
    Exit;

  Result := TStringList.Create;

  for vInt1 := 0 to Pred(CountKeys) do
  begin
    vKey := AESKeys(vInt1);
    vStr := '';
    for vInt2 := 0 to 15 do
    begin
      if vStr <> '' then
        vStr := vStr + ' ';
      vStr := vStr + StringRAL(IntToHex(vKey[vInt2], 2));
    end;
    Result.Add(string(vStr));
  end;
end;

class function TRALCriptoAES.Multi02(AValue: byte): byte;
begin
  Result := (AValue shl 1) xor ((AValue shr 7) * 283);
end;

class function TRALCriptoAES.Multi(AMult: integer; AByte: byte): byte;
var
  vInt1, vInt2: integer;
  vByte, vCalc: byte;
begin
  Result := 0;
  vInt1 := 0;
  while AMult > 0 do
  begin
    vByte := AMult and 1;

    if vByte = 1 then
    begin
      vCalc := AByte;
      for vInt2 := 1 to vInt1 do
        vCalc := Multi02(vCalc);
      Result := Result xor vCalc;
    end;

    AMult := AMult shr 1;
    vInt1 := vInt1 + 1;
  end;
end;

initialization
gDerivedLock := TCriticalSection.Create;

finalization
FreeAndNil(gDerivedLock);

end.
