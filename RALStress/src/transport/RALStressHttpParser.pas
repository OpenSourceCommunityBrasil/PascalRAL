{ The reading of an HTTP/1.x answer, fed with whatever bytes arrive: status,
  the headers that matter (Content-Length, Transfer-Encoding: chunked,
  Connection, Server), the body counted (Content-Length, chunked, or up to
  the close) and its first bytes kept to compare with the body expected.
  1xx answers before the real one are skipped. No allocation per answer
  once the buffers grew. No LCL, no RAL. }
unit RALStressHttpParser;

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils;

type
  TStressParseState = (pstHead, pstBody, pstChunkSize, pstChunkData, pstChunkEnd,
    pstTrailer, pstUntilClose, pstDone, pstError);

  TStressHttpParser = class
  private
    /// The first bytes of the body, FBodyKept of them.
    FBodyBuf: array of AnsiChar;
    FBodyKept: Integer;
    FBodyLength: Int64;
    FBodyLimit: Integer;
    FReceived: Int64;
    FClose: boolean;
    FError: string;
    FHead: AnsiString;
    FHeadLength: Integer;
    FHeadRequest: boolean;
    FKeepHeaders: boolean;
    FLine: AnsiString;
    FRemaining: Int64;
    FServer: string;
    FState: TStressParseState;
    FStatus: Integer;
    FVersion: string;

    /// The head is whole: reads it; False when it is invalid.
    function ParseHead: boolean;
    procedure Fail(const AText: string);
    procedure KeepBody(AData: PAnsiChar; ACount: Integer);
  public
    constructor Create;

    { A new answer is expected. ABodyLimit: bytes of the body to keep for the
      comparison (0: none); AHeadRequest: the request was HEAD (no body) }
    procedure Reset(ABodyLimit: Integer; AHeadRequest: boolean = False);
    { Takes ACount bytes; returns how many it used (less than ACount only
      when the answer ended before them) }
    function Feed(AData: PAnsiChar; ACount: Integer): Integer;
    { The connection closed: an answer that runs up to the close ends here;
      False when the answer was cut }
    function FeedClose: boolean;

    /// The answer is whole.
    function Done: boolean;
    /// The answer is invalid (Error says why).
    function Failed: boolean;
    /// The body kept is exactly AText (and the body is no longer).
    function BodyIs(const AText: AnsiString): boolean;
    /// The first bytes of the body (up to the limit of Reset).
    function Body: AnsiString;

    /// Bytes of the body.
    property BodyLength: Int64 read FBodyLength;
    /// The server closes the connection after this answer.
    property CloseAfter: boolean read FClose;
    /// Bytes fed since Reset.
    property Received: Int64 read FReceived;
    property Error: string read FError;
    { Keep the Server header and the version (the probe); off on the hot
      path }
    property KeepHeaders: boolean read FKeepHeaders write FKeepHeaders;
    property Server: string read FServer;
    property State: TStressParseState read FState;
    property Status: Integer read FStatus;
    /// 'HTTP/1.1'.
    property Version: string read FVersion;
  end;

implementation

const
  cMaxHead = 65536;

{ TStressHttpParser }

constructor TStressHttpParser.Create;
begin
  inherited Create;
  SetLength(FHead, 1024);
  Reset(0);
end;

procedure TStressHttpParser.Reset(ABodyLimit: Integer; AHeadRequest: boolean);
begin
  FState := pstHead;
  FHeadLength := 0;
  FBodyKept := 0;
  FReceived := 0;
  FBodyLength := 0;
  FBodyLimit := ABodyLimit;
  if Length(FBodyBuf) < ABodyLimit then
    SetLength(FBodyBuf, ABodyLimit);
  FHeadRequest := AHeadRequest;
  FClose := False;
  FStatus := 0;
  FError := '';
  FRemaining := 0;
  FLine := '';
end;

function TStressHttpParser.Done: boolean;
begin
  Result := FState = pstDone;
end;

function TStressHttpParser.Failed: boolean;
begin
  Result := FState = pstError;
end;

procedure TStressHttpParser.Fail(const AText: string);
begin
  FState := pstError;
  FError := AText;
end;

procedure TStressHttpParser.KeepBody(AData: PAnsiChar; ACount: Integer);
var
  vKeep: Integer;
begin
  Inc(FBodyLength, ACount);
  vKeep := FBodyLimit - FBodyKept;
  if vKeep <= 0 then
    Exit;
  if vKeep > ACount then
    vKeep := ACount;
  Move(AData^, FBodyBuf[FBodyKept], vKeep);
  Inc(FBodyKept, vKeep);
end;

function TStressHttpParser.BodyIs(const AText: AnsiString): boolean;
begin
  Result := (FBodyKept = Length(AText)) and
    ((FBodyKept = 0) or CompareMem(@FBodyBuf[0], @AText[1], FBodyKept));
end;

function TStressHttpParser.Body: AnsiString;
begin
  SetLength(Result, FBodyKept);
  if FBodyKept > 0 then
    Move(FBodyBuf[0], Result[1], FBodyKept);
end;

{ ASCII lower case of a header name, compared with a lower case constant }
function SameName(AData: PAnsiChar; ALength: Integer; const AName: AnsiString): boolean;
var
  vInt: Integer;
  vChar: AnsiChar;
begin
  Result := False;
  if ALength <> Length(AName) then
    Exit;
  for vInt := 0 to ALength - 1 do
  begin
    vChar := AData[vInt];
    if vChar in ['A'..'Z'] then
      vChar := AnsiChar(Ord(vChar) + 32);
    if vChar <> AName[vInt + 1] then
      Exit;
  end;
  Result := True;
end;

{ AToken (lower case) appears in the ACount bytes at AData, any case }
function HasToken(AData: PAnsiChar; ACount: Integer; const AToken: AnsiString): boolean;
var
  vInt, vLen: Integer;
begin
  vLen := Length(AToken);
  for vInt := 0 to ACount - vLen do
    if SameName(@AData[vInt], vLen, AToken) then
    begin
      Result := True;
      Exit;
    end;
  Result := False;
end;

function TStressHttpParser.ParseHead: boolean;
var
  vPos, vEnd, vLineEnd, vColon, vInt: Integer;
  vName: PAnsiChar;
  vNameLen, vStart, vDigit: Integer;
  vLength: Int64;
  vHasLength, vChunked, vKeepAlive, vClose: boolean;
  vMinor: Integer;
begin
  Result := False;
  vEnd := FHeadLength; // FHead[1..vEnd] ends with CRLF CRLF (or LF LF)
  // status line: HTTP/1.x SSS reason
  vLineEnd := 1;
  while (vLineEnd <= vEnd) and (FHead[vLineEnd] <> #10) do
    Inc(vLineEnd);
  if (vLineEnd < 13) or (Copy(FHead, 1, 7) <> 'HTTP/1.') then
  begin
    Fail('not an HTTP/1.x answer: ' + Copy(string(FHead), 1, 40));
    Exit;
  end;
  vMinor := Ord(FHead[8]) - Ord('0');
  if FKeepHeaders then
    FVersion := string(Copy(FHead, 1, 8));
  FStatus := 0;
  for vInt := 10 to 12 do
  begin
    if not (FHead[vInt] in ['0'..'9']) then
    begin
      Fail('invalid status line');
      Exit;
    end;
    FStatus := FStatus * 10 + Ord(FHead[vInt]) - Ord('0');
  end;
  vHasLength := False;
  vChunked := False;
  vKeepAlive := False;
  vClose := False;
  vLength := 0;
  vPos := vLineEnd + 1;
  while vPos <= vEnd do
  begin
    vLineEnd := vPos;
    while (vLineEnd <= vEnd) and (FHead[vLineEnd] <> #10) do
      Inc(vLineEnd);
    // the line is FHead[vPos..vLineEnd-1], without the CR
    vInt := vLineEnd - 1;
    if (vInt >= vPos) and (FHead[vInt] = #13) then
      Dec(vInt);
    if vInt < vPos then
      Break; // the empty line
    vColon := vPos;
    while (vColon <= vInt) and (FHead[vColon] <> ':') do
      Inc(vColon);
    if vColon <= vInt then
    begin
      vName := @FHead[vPos];
      vNameLen := vColon - vPos;
      // the value without the spaces around it: FHead[vStart..vInt]
      vStart := vColon + 1;
      while (vStart <= vInt) and (FHead[vStart] in [' ', #9]) do
        Inc(vStart);
      while (vInt >= vStart) and (FHead[vInt] in [' ', #9]) do
        Dec(vInt);
      if SameName(vName, vNameLen, 'content-length') then
      begin
        if vStart > vInt then
        begin
          Fail('invalid Content-Length');
          Exit;
        end;
        vLength := 0;
        for vDigit := vStart to vInt do
        begin
          if not (FHead[vDigit] in ['0'..'9']) or (vLength > 100000000000000) then
          begin
            Fail('invalid Content-Length');
            Exit;
          end;
          vLength := vLength * 10 + Ord(FHead[vDigit]) - Ord('0');
        end;
        vHasLength := True;
      end
      else if SameName(vName, vNameLen, 'connection') then
      begin
        if HasToken(@FHead[vStart], vInt - vStart + 1, 'close') then
          vClose := True;
        if HasToken(@FHead[vStart], vInt - vStart + 1, 'keep-alive') then
          vKeepAlive := True;
      end
      else if SameName(vName, vNameLen, 'transfer-encoding') then
        vChunked := HasToken(@FHead[vStart], vInt - vStart + 1, 'chunked')
      else if FKeepHeaders and SameName(vName, vNameLen, 'server') then
        FServer := string(Copy(FHead, vStart, vInt - vStart + 1));
    end;
    vPos := vLineEnd + 1;
  end;
  FClose := vClose or ((vMinor = 0) and not vKeepAlive);
  if (FStatus div 100 = 1) and (FStatus <> 101) then
  begin
    // an interim answer: the real one follows
    Result := True;
    Exit;
  end;
  if FHeadRequest or (FStatus = 204) or (FStatus = 304) then
    FState := pstDone
  else if vChunked then
    FState := pstChunkSize
  else if vHasLength then
  begin
    FRemaining := vLength;
    if vLength = 0 then
      FState := pstDone
    else
      FState := pstBody;
  end
  else
  begin
    // no length: the body runs up to the close
    FState := pstUntilClose;
    FClose := True;
  end;
  Result := True;
end;

function TStressHttpParser.Feed(AData: PAnsiChar; ACount: Integer): Integer;
var
  vUsed, vTake, vInt, vStart: Integer;
  vSize: Int64;
  vLine: AnsiString;
  vChar: AnsiChar;
begin
  vUsed := 0;
  Inc(FReceived, ACount);
  while (vUsed < ACount) and not (FState in [pstDone, pstError]) do
  begin
    case FState of
      pstHead:
        begin
          // copy byte by byte up to the empty line: heads are small
          vStart := vUsed;
          while vUsed < ACount do
          begin
            vChar := AData[vUsed];
            Inc(vUsed);
            Inc(FHeadLength);
            if FHeadLength > Length(FHead) then
            begin
              if FHeadLength > cMaxHead then
              begin
                Fail('head larger than 64 KB');
                Break;
              end;
              SetLength(FHead, Length(FHead) * 2);
            end;
            FHead[FHeadLength] := vChar;
            if (vChar = #10) and (FHeadLength >= 2) and
              ((FHead[FHeadLength - 1] = #10) or
               ((FHeadLength >= 4) and (FHead[FHeadLength - 1] = #13) and
                (FHead[FHeadLength - 2] = #10))) then
            begin
              if ParseHead then
              begin
                FHeadLength := 0;
                if FState = pstHead then
                  Continue; // the 1xx is over, the real answer follows
              end;
              Break;
            end;
          end;
          if vStart = vUsed then
            Break;
        end;
      pstBody:
        begin
          vTake := ACount - vUsed;
          if vTake > FRemaining then
            vTake := FRemaining;
          KeepBody(@AData[vUsed], vTake);
          Inc(vUsed, vTake);
          Dec(FRemaining, vTake);
          if FRemaining = 0 then
            FState := pstDone;
        end;
      pstUntilClose:
        begin
          KeepBody(@AData[vUsed], ACount - vUsed);
          vUsed := ACount;
        end;
      pstChunkSize, pstTrailer:
        begin
          vChar := AData[vUsed];
          Inc(vUsed);
          if vChar <> #10 then
          begin
            if Length(FLine) > 4096 then
            begin
              Fail('chunk line too long');
              Break;
            end;
            FLine := FLine + vChar;
            Continue;
          end;
          vLine := FLine;
          FLine := '';
          if (vLine <> '') and (vLine[Length(vLine)] = #13) then
            SetLength(vLine, Length(vLine) - 1);
          if FState = pstTrailer then
          begin
            if vLine = '' then
              FState := pstDone;
            Continue;
          end;
          // the size, in hex, maybe with extensions after ';'
          vInt := Pos(';', vLine);
          if vInt > 0 then
            SetLength(vLine, vInt - 1);
          vLine := Trim(vLine);
          vSize := StrToInt64Def('$' + string(vLine), -1);
          if (vLine = '') or (vSize < 0) then
          begin
            Fail('invalid chunk size');
            Break;
          end;
          if vSize = 0 then
            FState := pstTrailer
          else
          begin
            FRemaining := vSize;
            FState := pstChunkData;
          end;
        end;
      pstChunkData:
        begin
          vTake := ACount - vUsed;
          if vTake > FRemaining then
            vTake := FRemaining;
          KeepBody(@AData[vUsed], vTake);
          Inc(vUsed, vTake);
          Dec(FRemaining, vTake);
          if FRemaining = 0 then
          begin
            FState := pstChunkEnd;
            FRemaining := 2;
          end;
        end;
      pstChunkEnd:
        begin
          // the CRLF after the data (a bare LF accepted)
          vChar := AData[vUsed];
          Inc(vUsed);
          if vChar = #10 then
            FState := pstChunkSize
          else if vChar <> #13 then
          begin
            Fail('chunk not followed by CRLF');
            Break;
          end;
        end;
    end;
  end;
  Result := vUsed;
end;

function TStressHttpParser.FeedClose: boolean;
begin
  if FState = pstUntilClose then
    FState := pstDone;
  Result := FState = pstDone;
end;

end.
