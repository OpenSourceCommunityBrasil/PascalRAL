/// Class for SHA1 cryptographic definitions
unit RALSHA1;

interface

uses
  Classes, SysUtils,
  RALHashBase, RALTypes, RALTools;

type

  { SHA-1 digest (RFC 3174), for protocols that still require it (WebSocket, WS-
    Security). }
  TRALSHA1 = class(TRALHashBase)
  private
    /// The block being filled.
    FBuffer: array[0..63] of byte;
    /// The running state (H0 to H4).
    FHash: array[0..4] of cardinal;
    /// Size of the digest, in bytes.
    FHashSize: byte;
  protected
    procedure Compress; override;
    function Finalize: TBytes; override;
    function GetBuffer(AIndex: IntegerRAL): Pointer; override;
    function GetBufLength: IntegerRAL; override;
    procedure Initialize; override;
    /// Reverses the byte order of a 32-bit value.
    function Swap(AValue: cardinal): cardinal;
  public
    constructor Create;
  end;

implementation

{ SHA-1 adds modulo 2^32: overflow and range checks (on in many Debug builds;
  FPC checks the result of Inc on a Cardinal) would raise on every block, so
  the whole unit goes without both }
{$Q-}
{$R-}

{ TRALSHA1 }

function TRALSHA1.Swap(AValue: cardinal): cardinal;
begin
  Result := ((AValue and $FF) shl 24) or
            ((AValue and $FF00) shl 8) or
            ((AValue and $FF0000) shr 8) or
            ((AValue and $FF000000) shr 24);
end;

function TRALSHA1.GetBufLength: IntegerRAL;
begin
  Result := 64;
end;

function TRALSHA1.GetBuffer(AIndex: IntegerRAL): Pointer;
begin
  Result := Pointer(@FBuffer[AIndex]);
end;

procedure TRALSHA1.Compress;
const
  K: array[0..3] of cardinal = ($5A827999, $6ED9EBA1, $8F1BBCDC, $CA62C1D6);
var
  A, B, C, D, E: cardinal;
  W: array[0..79] of cardinal;
  i: integer;

  procedure F1(x1, x2, x3: Cardinal; var x4: Cardinal; var x5: Cardinal);
  begin
    case i of
      00..19: Inc(x4,((x1 shl 5) or (x1 shr 27)) + (x2 xor (x5 and (x3 xor x2))) + K[0] + W[i]);
      20..39: Inc(x4,((x1 shl 5) or (x1 shr 27)) + (x5 xor x3 xor x2) + K[1] + W[i]);
      40..59: Inc(x4,((x1 shl 5) or (x1 shr 27)) + ((x5 and x3) or (x2 and (x5 or x3))) + K[2]+ W[i]);
      60..79: Inc(x4,((x1 shl 5) or (x1 shr 27)) + (x5 xor x3 xor x2) + K[3] + W[i]);
    end;
    x5 := (x5 shl 30) or (x5 shr 2);
  end;

begin
  FillChar(W, SizeOf(W), 0);
  Move(FBuffer, W, GetBufLength);
  for i := 0 to 15 do
    W[i] := Swap(W[i]);

  for i := 16 to 79 do
    W[i] := ((W[i - 3] xor W[i - 8] xor W[i - 14] xor W[i - 16]) shl 1) or
      ((W[i - 3] xor W[i - 8] xor W[i - 14] xor W[i - 16]) shr 31);

  A := FHash[0];
  B := FHash[1];
  C := FHash[2];
  D := FHash[3];
  E := FHash[4];

  for i := 0 to 79 do
  begin
    case i mod 5 of
      0: F1(A, D, C, E, B);
      1: F1(E, C, B, D, A);
      2: F1(D, B, A, C, E);
      3: F1(C, A, E, B, D);
      4: F1(B, E, D, A, C);
    end;
  end;

  FHash[0] := FHash[0] + A;
  FHash[1] := FHash[1] + B;
  FHash[2] := FHash[2] + C;
  FHash[3] := FHash[3] + D;
  FHash[4] := FHash[4] + E;

  FillChar(FBuffer, Sizeof(FBuffer), 0);

  inherited Compress;
end;

procedure TRALSHA1.Initialize;
begin
  FHash[0] := $67452301;
  FHash[1] := $EFCDAB89;
  FHash[2] := $98BADCFE;
  FHash[3] := $10325476;
  FHash[4] := $C3D2E1F0;

  FHashSize := 20;
  FillChar(FBuffer, Sizeof(FBuffer), 0);
  inherited Initialize;
end;

function TRALSHA1.Finalize: TBytes;
var
  vIndex: IntegerRAL;
  vLenBit: uint64;
begin
  Result := nil;
  vIndex := GetIndex;
  vLenBit := GetLenBit;

  FBuffer[vIndex] := $80;
  if vIndex >= 56 then
    Compress;

  // the whole 64-bit length, big-endian (FIPS 180-4 5.1.1)
  PCardinal(@FBuffer[56])^ := Swap(cardinal(vLenBit shr 32));
  PCardinal(@FBuffer[60])^ := Swap(cardinal(vLenBit));
  Compress;

  FHash[0] := Swap(FHash[0]);
  FHash[1] := Swap(FHash[1]);
  FHash[2] := Swap(FHash[2]);
  FHash[3] := Swap(FHash[3]);
  FHash[4] := Swap(FHash[4]);

  SetLength(Result, FHashSize);
  Move(FHash, Result[0], FHashSize);

  inherited;
end;

constructor TRALSHA1.Create;
begin
  Initialize;
end;

end.
