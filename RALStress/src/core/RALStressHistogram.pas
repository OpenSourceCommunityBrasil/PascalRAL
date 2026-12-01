{ A log-linear histogram of latencies in microseconds, in the manner of
  HdrHistogram: exact below 256 us, then 128 buckets per power of two, so a
  bucket is at most 1/128 of its value wide and the value given back (the
  middle of the bucket) is within 0.4% of any sample in it. Covers 1 us to
  2^26 us (67 s); longer samples go to the last bucket, and the true maximum
  is kept apart. Percentiles without keeping each sample. Not thread safe:
  each worker owns one and the controller merges them. }
unit RALStressHistogram;

{$MODE DELPHI}{$H+}

interface

const
  /// Values below this are counted exactly, one bucket each.
  cStressHistLinear = 256;
  /// Buckets per power of two above the linear range (precision bits = 7).
  cStressHistSub = 128;
  /// The highest power of two covered (2^26 us = 67 s).
  cStressHistMaxExp = 25;
  /// Number of buckets.
  cStressHistBuckets = cStressHistLinear + (cStressHistMaxExp - 7) * cStressHistSub;

type
  TStressHistogram = class
  private
    FBuckets: array[0..cStressHistBuckets - 1] of Int64;
    FCount: Int64;
    FMax: Int64;
    FMin: Int64;
    FSum: Int64;

    /// The middle value of bucket AIndex.
    class function BucketValue(AIndex: Integer): Int64; static;
  public
    constructor Create;

    /// Counts one sample of AValue microseconds.
    procedure Add(AValue: Int64);
    /// Adds every sample of ASource.
    procedure Merge(ASource: TStressHistogram);
    /// Forgets every sample.
    procedure Clear;
    /// Mean of the samples, exact (us); 0 without samples.
    function Mean: Double;
    { The value at percentile APercent (0-100, nearest rank), within 0.4%;
      the exact maximum for 100; 0 without samples }
    function Percentile(APercent: Double): Int64;

    /// The bucket a value falls in.
    class function IndexOf(AValue: Int64): Integer; static;

    /// Number of samples.
    property Count: Int64 read FCount;
    /// Largest sample, exact (us).
    property Max: Int64 read FMax;
    /// Smallest sample, exact (us).
    property Min: Int64 read FMin;
    /// Sum of the samples (us).
    property Sum: Int64 read FSum;
  end;

implementation

{ TStressHistogram }

constructor TStressHistogram.Create;
begin
  inherited Create;
  Clear;
end;

class function TStressHistogram.IndexOf(AValue: Int64): Integer;
var
  vExp: Integer;
  vValue: UInt64;
begin
  if AValue < cStressHistLinear then
  begin
    if AValue < 0 then
      Result := 0
    else
      Result := AValue;
    Exit;
  end;
  vValue := UInt64(AValue);
  // the highest bit set
  vExp := BsrQWord(vValue);
  if vExp > cStressHistMaxExp then
  begin
    Result := cStressHistBuckets - 1;
    Exit;
  end;
  // the 7 bits below the highest one
  Result := cStressHistLinear + (vExp - 8) * cStressHistSub +
    Integer((vValue shr (vExp - 7)) and (cStressHistSub - 1));
end;

class function TStressHistogram.BucketValue(AIndex: Integer): Int64;
var
  vExp, vSub: Integer;
  vLow, vWidth: Int64;
begin
  if AIndex < cStressHistLinear then
  begin
    Result := AIndex;
    Exit;
  end;
  vExp := (AIndex - cStressHistLinear) div cStressHistSub + 8;
  vSub := (AIndex - cStressHistLinear) mod cStressHistSub;
  vWidth := Int64(1) shl (vExp - 7);
  vLow := (Int64(1) shl vExp) + vSub * vWidth;
  Result := vLow + vWidth div 2;
end;

procedure TStressHistogram.Add(AValue: Int64);
begin
  if AValue < 0 then
    AValue := 0;
  Inc(FBuckets[IndexOf(AValue)]);
  Inc(FCount);
  Inc(FSum, AValue);
  if AValue > FMax then
    FMax := AValue;
  if (FMin < 0) or (AValue < FMin) then
    FMin := AValue;
end;

procedure TStressHistogram.Clear;
begin
  FillChar(FBuckets, SizeOf(FBuckets), 0);
  FCount := 0;
  FSum := 0;
  FMax := 0;
  FMin := -1;
end;

function TStressHistogram.Mean: Double;
begin
  if FCount = 0 then
    Result := 0
  else
    Result := FSum / FCount;
end;

procedure TStressHistogram.Merge(ASource: TStressHistogram);
var
  vInt: Integer;
begin
  if (ASource = nil) or (ASource.FCount = 0) then
    Exit;
  for vInt := 0 to cStressHistBuckets - 1 do
    Inc(FBuckets[vInt], ASource.FBuckets[vInt]);
  Inc(FCount, ASource.FCount);
  Inc(FSum, ASource.FSum);
  if ASource.FMax > FMax then
    FMax := ASource.FMax;
  if (FMin < 0) or ((ASource.FMin >= 0) and (ASource.FMin < FMin)) then
    FMin := ASource.FMin;
end;

function TStressHistogram.Percentile(APercent: Double): Int64;
var
  vRank, vSeen: Int64;
  vInt: Integer;
begin
  Result := 0;
  if FCount = 0 then
    Exit;
  if APercent >= 100 then
  begin
    Result := FMax;
    Exit;
  end;
  // nearest rank: the smallest value with at least APercent of the samples at or below it
  vRank := Trunc(APercent / 100 * FCount + 0.9999999);
  if vRank < 1 then
    vRank := 1;
  vSeen := 0;
  for vInt := 0 to cStressHistBuckets - 1 do
  begin
    Inc(vSeen, FBuckets[vInt]);
    if vSeen >= vRank then
    begin
      Result := BucketValue(vInt);
      // never outside what was seen
      if Result > FMax then
        Result := FMax;
      if Result < FMin then
        Result := FMin;
      Exit;
    end;
  end;
  Result := FMax;
end;

end.
