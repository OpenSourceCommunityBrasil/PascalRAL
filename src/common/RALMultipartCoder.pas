/// Base Class for PascalRAL's Multipart processor
unit RALMultipartCoder;

{$I ..\core\PascalRAL.inc}

interface

uses
  Classes, SysUtils,
  RALTypes, RALMIMETypes, RALStream, RALConsts, RALTools;

type

  {$M+}
  /// Base class for the Multipart object of the request
  TRALMultipartFormData = class
  private
    /// The content of the part.
    FBufferStream: TStream;
    FContentType: StringRAL;
    FDescription: StringRAL;
    FDisposition: StringRAL;
    FFilename: StringRAL;
    FFreeBuffer: boolean;
    FName: StringRAL;
    FRawFilename: StringRAL;
  protected
    function GetBufferStream: TStream;
    function GetBufferString: StringRAL;
    procedure SetBufferStream(AValue: TStream);
    procedure SetBufferString(const AValue: StringRAL);
  public
    constructor Create;
    destructor Destroy; override;

    /// Takes AStream as the content and owns it from now on
    procedure AdoptBuffer(AStream: TStream);
    /// Initializes a File by its AFileName
    procedure OpenFile(const AFileName: StringRAL);
    /// Parse the Header of the Multipart Form
    procedure ProcessHeader(AHeader: StringRAL);
    { Hands the content over: the caller owns it from now on and this part is
      left empty. A copy when this part did not own it - a stream lent by the
      caller of TRALMultipartEncoder.AddStream }
    function ReleaseBuffer: TStream;
    /// Saves the Multipart content to a AFileName in the disk
    procedure SaveToFile(const AFileName: StringRAL);
    /// Saves the Multipart content into an AStream
    procedure SaveToStream(var AStream: TStream);

    /// The content of the part as a stream.
    property AsStream: TStream read GetBufferStream write SetBufferStream;
    /// The content of the part as text.
    property AsString: StringRAL read GetBufferString write SetBufferString;
    /// Whether the content is this part's own, freed with it
    property OwnsBuffer: boolean read FFreeBuffer;
    { The filename parameter exactly as the sender wrote it, directories
      included; Filename is what is safe to use. }
    property RawFilename: StringRAL read FRawFilename;
  published
    /// The Content-Type of the part.
    property ContentType: StringRAL read FContentType write FContentType;
    /// The Content-Description of the part.
    property Description: StringRAL read FDescription write FDescription;
    /// The Content-Disposition type (form-data, attachment).
    property Disposition: StringRAL read FDisposition write FDisposition;
    { The file name of the part, empty for a field. A received one is only its
      last component, with no directory, drive or control byte (RFC 7578 4.2). }
    property Filename: StringRAL read FFilename write FFilename;
    /// The field name of the part.
    property Name: StringRAL read FName write FName;
  end;
  {$M-}

  /// Event fired at the end of the processing of MultipartForm
  TRALMultipartFormDataComplete = procedure(Sender: TObject;
    AFormData: TRALMultipartFormData; var AFreeData: boolean) of object;

  {$M+}
  /// Base class for the object that will parse Multipart from the HTTP Request
  TRALMultipartDecoder = class
  private
    /// Absolute position in the body of the next byte.
    FAbs: Int64RAL;
    FBoundary: StringRAL;
    /// The line being read.
    FBuffer: TBytes;
    FClosed: boolean;
    /// Where the content of the current part starts in the body, or -1.
    FContentStart: Int64RAL;
    /// '--' and the boundary, as a delimiter line starts (RFC 2046 5.1.1).
    FDelimiter: StringRAL;
    /// The parts decoded, when the event does not take them.
    FFormData: TList;
    /// Bytes in FBuffer.
    FIndex: IntegerRAL;
    /// Whether the last byte was a CR.
    FIs13: boolean;
    /// The part being read.
    FItemForm: TRALMultipartFormData;
    /// Whether the buffer holds the rest of a line a full buffer flushed.
    FMidLine: boolean;
    FOnFormDataComplete: TRALMultipartFormDataComplete;
    FPartCount: IntegerRAL;
    /// Whether the parts are windows over the body instead of copies.
    FSliceParts: boolean;
    /// The body the windows are taken from.
    FSliceSource: TStream;
    /// Whether a delimiter was read and the line end after it is awaited.
    FWaitSepEnd: boolean;
  protected
    /// Resets what one body processed leaves behind, before the next one
    procedure BeginBody;
    /// Writes the pending part of the multipart into the stream buffer
    function BurnBuffer: PByte;
    /// destroys the content of the Multipart
    procedure ClearItems;
    /// Ends a body: its last line, and the part it never closed
    procedure EndBody;
    { Method called at the end of each part. ALineStart is where the delimiter
      line that ends it starts: the content ends two bytes before (its CRLF) }
    procedure FinalizeItem(ALineStart: Int64RAL);
    /// Gets an item from the FormData based on the index provided
    function GetFormData(idx: Integer): TRALMultipartFormData;
    { What the line in the buffer is: 0 content or a header, 1 a delimiter, 2
      the close delimiter - each at the start of the line, followed only by
      blanks and its line break (at the end of the body, the close delimiter
      also with no break or a lone CR or LF) }
    function LineDelimiter: IntegerRAL;
    /// Main method that reads the Multipart
    procedure ProcessBuffer(AInput: PByte; AInputLen: IntegerRAL);
    /// Function that separates Multipart by its lines
    function ProcessLine: PByte;
    /// Function that initializes the Multipart buffer
    function ResetBuffer: PByte;
    /// Setter function for Content-type
    procedure SetContentType(AValue: StringRAL);
  public
    constructor Create;
    destructor Destroy; override;

    /// Returns the ammount of items in the Multipart
    function FormDataCount: IntegerRAL;
    /// Processes the Multipart from a Stream input
    procedure ProcessMultiPart(AStream: TStream); overload;
    /// Processes the Multipart from a String input
    procedure ProcessMultiPart(const AString: StringRAL); overload;

    { Whether the last body processed ended with its close delimiter - what
      an empty form, with no part at all, still carries. }
    property Closed: boolean read FClosed;
    /// Gets an item from the FormData based on the index provided
    property FormData[idx: Integer]: TRALMultipartFormData read GetFormData;
    { The parts the last body processed was cut into, including those
      OnFormDataComplete took over. A part the body never closed is not one. }
    property PartCount: IntegerRAL read FPartCount;
  published
    /// The boundary of the body.
    property Boundary: StringRAL read FBoundary write FBoundary;
    /// The Content-Type of the body; assigning it reads the boundary.
    property ContentType: StringRAL write SetContentType;
    /// Fires as each part ends; set AFreeData to False to keep it.
    property OnFormDataComplete: TRALMultipartFormDataComplete read FOnFormDataComplete
      write FOnFormDataComplete;
    { True: each part's content is a window (RALStreamSlice) over the stream
      given to ProcessMultiPart, not a copy - the caller keeps that stream
      alive for as long as the parts are read. The string overload always
      copies }
    property SliceParts: boolean read FSliceParts write FSliceParts;
  end;
  {$M-}

  {$M+}
  /// Base class for the object that will create a Multipart on HTTP response
  TRALMultipartEncoder = class
  private
    FBoundary: StringRAL;
    /// The parts to write.
    FFormData: TList;
    FMediaType: StringRAL;
  protected
    /// Frees every part.
    procedure ClearItems;
    /// The closing delimiter
    function EndDelimiter: StringRAL;
    function GetBoundary: StringRAL;
    function GetContentType: StringRAL;
    /// The delimiter and the headers of one part, up to the blank line
    function PartHeader(AItem: TRALMultipartFormData): StringRAL;
  public
    constructor Create;
    destructor Destroy; override;

    /// Adds a pair of UTF8String to the Multipart
    procedure AddField(const AName: StringRAL; const AValue: StringRAL);
    /// Adds a file into the multipart based on the AFileName
    procedure AddFile(const AName: StringRAL; const AFileName: StringRAL;
      const AContentType: StringRAL = '');
    { Adds AStream as an inline part of a multipart/mixed (MediaType): a body
      part with its own Content-Type, named by AName; taken over when AOwned }
    procedure AddPart(const AName: StringRAL; const AStream: TStream;
      const AContentType: StringRAL; AOwned: boolean);
    /// Adds a Stream into the multipart with the ContentType informed
    procedure AddStream(const AName: StringRAL; const AFileStream: TStream;
      const AFileName: StringRAL = ''; const AContentType: StringRAL = ''); overload;
    { The same, taking AFileStream over when AOwned: it is freed with the
      encoder, or moves into the stream AsConcatStream answers. }
    procedure AddStream(const AName: StringRAL; const AFileStream: TStream;
      const AFileName, AContentType: StringRAL; AOwned: boolean); overload;
    { The multipart as a TRALConcatStream: the headers and each part's stream,
      read in turn, nothing joined. The parts this encoder owns move into it;
      the ones it was lent stay referenced, and must outlive it }
    function AsConcatStream: TStream;
    /// Returns a stream with the content of the Multipart
    function AsStream: TStream;
    /// Gets the ammount of items in the Multipart
    function FormDataCount: IntegerRAL;
    /// Saves the content of the Multipart to an AFileName file
    procedure SaveToFile(const AFileName: StringRAL);
  published
    /// The boundary; one is generated when empty.
    property Boundary: StringRAL read GetBoundary write FBoundary;
    /// The multipart/form-data Content-Type with the boundary.
    property ContentType: StringRAL read GetContentType;
    /// The multipart type ContentType announces: multipart/form-data, or multipart/mixed
    property MediaType: StringRAL read FMediaType write FMediaType;
  end;
  {$M-}

implementation

{ TRALMultipartEncoder }

function TRALMultipartEncoder.GetContentType: StringRAL;
begin
  Result := FMediaType + '; boundary=' + Boundary;
end;

procedure TRALMultipartEncoder.ClearItems;
begin
  while FFormData.Count > 0 do
  begin
    TObject(FFormData.Items[FFormData.Count - 1]).Free;
    FFormData.Delete(FFormData.Count - 1);
  end;
end;

constructor TRALMultipartEncoder.Create;
begin
  inherited;
  FFormData := TList.Create;
  FMediaType := rctMULTIPARTFORMDATA;
end;

destructor TRALMultipartEncoder.Destroy;
begin
  ClearItems;
  FreeAndNil(FFormData);
  inherited Destroy;
end;

function TRALMultipartEncoder.FormDataCount: IntegerRAL;
begin
  Result := FFormData.Count;
end;

procedure TRALMultipartEncoder.AddField(const AName, AValue: StringRAL);
var
  vField: TRALMultipartFormData;
begin
  vField := TRALMultipartFormData.Create;
  vField.Name := AName;
  vField.AsString := AValue;
  vField.ContentType := rctTEXTPLAIN;

  FFormData.Add(vField);
end;

procedure TRALMultipartEncoder.AddStream(const AName: StringRAL;
  const AFileStream: TStream; const AFileName: StringRAL; const AContentType: StringRAL);
var
  vField: TRALMultipartFormData;
begin
  vField := TRALMultipartFormData.Create;
  vField.Name := AName;
  if AFileName <> '' then
    vField.Filename := StringRAL(ExtractFileName(string(AFileName)));
  vField.AsStream := AFileStream;

  if AContentType <> '' then
    vField.ContentType := AContentType
  else
    vField.ContentType := rctAPPLICATIONOCTETSTREAM;

  FFormData.Add(vField);
end;

procedure TRALMultipartEncoder.AddStream(const AName: StringRAL;
  const AFileStream: TStream; const AFileName, AContentType: StringRAL; AOwned: boolean);
begin
  AddStream(AName, AFileStream, AFileName, AContentType);
  if AOwned then
    TRALMultipartFormData(FFormData.Items[FFormData.Count - 1]).AdoptBuffer(AFileStream);
end;

procedure TRALMultipartEncoder.AddPart(const AName: StringRAL; const AStream: TStream;
  const AContentType: StringRAL; AOwned: boolean);
begin
  AddStream(AName, AStream, '', AContentType, AOwned);
  TRALMultipartFormData(FFormData.Items[FFormData.Count - 1]).Disposition := 'inline';
end;

procedure TRALMultipartEncoder.AddFile(const AName, AFileName: StringRAL;
  const AContentType: StringRAL);
var
  vField: TRALMultipartFormData;
begin
  vField := TRALMultipartFormData.Create;
  vField.Name := AName;
  vField.Filename := StringRAL(ExtractFileName(string(AFileName)));
  vField.OpenFile(AFileName);

  if AContentType <> '' then
    vField.ContentType := AContentType
  else
    vField.ContentType := rctAPPLICATIONOCTETSTREAM;

  FFormData.Add(vField);
end;

procedure TRALMultipartEncoder.SaveToFile(const AFileName: StringRAL);
var
  vFile: TStream;
begin
  vFile := AsStream;
  try
    SaveStream(vFile, AFileName);
  finally
    vFile.Free;
  end;
end;

function TRALMultipartEncoder.PartHeader(AItem: TRALMultipartFormData): StringRAL;
begin
  { The delimiter is "--" plus the boundary, and nothing else (RFC 2046), as
    the Content-Type declares it; a strict parser (libmicrohttpd, under Sagui)
    anchors it at the start of the line and drops a body that differs.

    A part names a file only when the caller gave it a filename: whether a
    part looks like a file on the wire is the caller's decision (see
    TRALParams.EncodeBody). }
  if AItem.Filename <> '' then
    Result := StringRAL(Format('--%s' + HTTPLineBreak +
      'Content-Disposition: %s; name="%s"; filename="%s"' + HTTPLineBreak +
      'Content-Type: %s' + HTTPLineBreak + HTTPLineBreak,
      [Boundary, AItem.Disposition, AItem.Name, AItem.Filename, AItem.ContentType]))
  else
    Result := StringRAL(Format('--%s' + HTTPLineBreak +
      'Content-Disposition: %s; name="%s"' + HTTPLineBreak +
      'Content-Type: %s' + HTTPLineBreak + HTTPLineBreak,
      [Boundary, AItem.Disposition, AItem.Name, AItem.ContentType]));
end;

function TRALMultipartEncoder.EndDelimiter: StringRAL;
begin
  Result := StringRAL(Format('--%s--', [Boundary]));
end;

function TRALMultipartEncoder.AsStream: TStream;
var
  vInt: IntegerRAL;
  vItem: TRALMultipartFormData;
begin
  Result := TRALStringStream.Create;
  for vInt := 0 to Pred(FFormData.Count) do
  begin
    vItem := TRALMultipartFormData(FFormData.Items[vInt]);
    TRALStringStream(Result).WriteString(PartHeader(vItem));
    if vItem.AsStream <> nil then
    begin
      vItem.AsStream.Position := 0;
      RALCopyStream(vItem.AsStream, Result, vItem.AsStream.Size);
    end;
    TRALStringStream(Result).WriteString(HTTPLineBreak);
  end;
  TRALStringStream(Result).WriteString(EndDelimiter);
  Result.Position := 0;
end;

function TRALMultipartEncoder.AsConcatStream: TStream;
var
  vInt: IntegerRAL;
  vItem: TRALMultipartFormData;
  vConcat: TRALConcatStream;
  vOwned: boolean;
begin
  vConcat := TRALConcatStream.Create;
  try
    for vInt := 0 to Pred(FFormData.Count) do
    begin
      vItem := TRALMultipartFormData(FFormData.Items[vInt]);
      vConcat.Add(RawByteString(PartHeader(vItem)));
      if vItem.AsStream <> nil then
      begin
        vOwned := vItem.OwnsBuffer;
        if vOwned then
          vConcat.Add(vItem.ReleaseBuffer, True)
        else
          vConcat.Add(vItem.AsStream, False);
      end;
      vConcat.Add(RawByteString(HTTPLineBreak));
    end;
    vConcat.Add(RawByteString(EndDelimiter));
  except
    vConcat.Free;
    raise;
  end;
  Result := vConcat;
end;

function TRALMultipartEncoder.GetBoundary: StringRAL;
var
  vBytes: TBytes;
  vInt: IntegerRAL;
begin
  { random, not the clock: a boundary an attacker can predict lets a crafted
    part value end the multipart early }
  if FBoundary = '' then
  begin
    vBytes := RandomBytes(12);
    FBoundary := 'ral';
    for vInt := 0 to High(vBytes) do
      FBoundary := FBoundary + StringRAL(IntToHex(vBytes[vInt], 2));
  end;
  Result := FBoundary;
end;

{ TRALMultipartFormData }

function TRALMultipartFormData.GetBufferStream: TStream;
begin
  Result := FBufferStream;
end;

function TRALMultipartFormData.GetBufferString: StringRAL;
begin
  Result := StreamToString(FBufferStream);
end;

procedure TRALMultipartFormData.SetBufferString(const AValue: StringRAL);
begin
  if (FBufferStream <> nil) and (FFreeBuffer) then
    FBufferStream.Free;

  FBufferStream := StringToStream(AValue);
  FFreeBuffer := True;
end;

procedure TRALMultipartFormData.SetBufferStream(AValue: TStream);
begin
  if FBufferStream = AValue then
    Exit;

  if (FBufferStream <> nil) and (FFreeBuffer) then
    FBufferStream.Free;

  FBufferStream := AValue;
  FBufferStream.Position := 0;
  FFreeBuffer := False;
end;

constructor TRALMultipartFormData.Create;
begin
  inherited;
  FBufferStream := TMemoryStream.Create;
  FDisposition := 'form-data';
  FDescription := '';
  FName := '';
  FFilename := '';
  FContentType := '';
  FFreeBuffer := True;
end;

destructor TRALMultipartFormData.Destroy;
begin
  if FFreeBuffer then
    FBufferStream.Free;
  inherited Destroy;
end;

{ The last component of a file name a sender gave: after the last '/', '\' or
  ':' (a directory, a drive, an NTFS stream), without control bytes, and empty
  for '.' and '..' }
function SafeFileName(const AName: StringRAL): StringRAL;
var
  vInt, vStart, vOut: IntegerRAL;
begin
  Result := '';
  vStart := POSINISTR;
  for vInt := POSINISTR to RALHighStr(AName) do
    if AName[vInt] in ['/', '\', ':'] then
      vStart := vInt + 1;
  SetLength(Result, RALHighStr(AName) - vStart + 1);
  vOut := POSINISTR - 1;
  for vInt := vStart to RALHighStr(AName) do
    if (Ord(AName[vInt]) >= 32) and (Ord(AName[vInt]) <> 127) then
    begin
      Inc(vOut);
      Result[vOut] := AName[vInt];
    end;
  SetLength(Result, vOut - POSINISTR + 1);
  if (Result = '.') or (Result = '..') then
    Result := '';
end;

procedure TRALMultipartFormData.ProcessHeader(AHeader: StringRAL);
var
  vStr: StringRAL;

  { the bytes are copied as they are: appending a CharRAL to a StringRAL goes
    through the ANSI code page on Delphi and mangles every UTF-8 byte above 127 }
  function GetWord(var AStr: StringRAL): StringRAL;
  var
    vInt, vLen, vOut: Integer;
    vQuoted: boolean;
    vChr: AnsiChar;
  begin
    Result := '';
    vLen := Length(AStr);
    SetLength(Result, vLen);
    vOut := 0;
    vQuoted := False;
    for vInt := 1 to vLen do
    begin
      vChr := AStr[vInt];
      if vChr = '"' then
        vQuoted := not vQuoted
      else if vQuoted or not (vChr in [' ', '=', ';', ':']) then
      begin
        Inc(vOut);
        Result[vOut] := vChr;
      end
      else if vChr in [';', ':', '='] then
      begin
        Delete(AStr, 1, vInt);
        SetLength(Result, vOut);
        Exit;
      end;
    end;
    SetLength(Result, vOut);
    AStr := '';
  end;

  function ProcessVar(const AHeader, AValue: StringRAL): boolean;
  begin
    Result := True;
    if RALSameName(AHeader, 'content-disposition') then
      FDisposition := AValue
    else if RALSameName(AHeader, 'name') then
      FName := AValue
    else if RALSameName(AHeader, 'filename') then
    begin
      FRawFilename := AValue;
      FFilename := SafeFileName(AValue);
    end
    else if RALSameName(AHeader, 'content-description') then
      FDescription := AValue
    else if RALSameName(AHeader, 'content-type') then
      FContentType := AValue
    else
      Result := False;
  end;

begin
  AHeader := RALTrim(AHeader);
  vStr := GetWord(AHeader);
  while (vStr <> '') do
  begin
    ProcessVar(vStr, GetWord(AHeader));
    vStr := GetWord(AHeader);
  end;
end;

procedure TRALMultipartFormData.AdoptBuffer(AStream: TStream);
begin
  if (FBufferStream <> nil) and FFreeBuffer and (FBufferStream <> AStream) then
    FBufferStream.Free;
  FBufferStream := AStream;
  if FBufferStream <> nil then
    FBufferStream.Position := 0;
  FFreeBuffer := True;
end;

function TRALMultipartFormData.ReleaseBuffer: TStream;
begin
  if FFreeBuffer then
  begin
    Result := FBufferStream;
    FBufferStream := nil;
    FFreeBuffer := False;
  end
  else
  begin
    Result := TMemoryStream.Create;
    if FBufferStream <> nil then
    begin
      FBufferStream.Position := 0;
      RALCopyStream(FBufferStream, Result, FBufferStream.Size);
    end;
  end;
  if Result <> nil then
    Result.Position := 0;
end;

procedure TRALMultipartFormData.SaveToFile(const AFileName: StringRAL);
begin
  SaveStream(FBufferStream, AFileName);
end;

procedure TRALMultipartFormData.SaveToStream(var AStream: TStream);
begin
  FBufferStream.Position := 0;
  AStream.Size := 0;

  AStream.CopyFrom(FBufferStream, FBufferStream.Size);

  AStream.Position := 0;
  FBufferStream.Position := 0;
end;

procedure TRALMultipartFormData.OpenFile(const AFileName: StringRAL);
begin
  if (FBufferStream <> nil) and (FFreeBuffer) then
    FBufferStream.Free;

  if FileExists(string(AFileName)) then
    FBufferStream := TFileStream.Create(string(AFileName), fmOpenRead)
  else
    FBufferStream := TMemoryStream.Create;
  FFreeBuffer := True;
end;

{ TRALMultipartDecoder }

function TRALMultipartDecoder.GetFormData(idx: Integer): TRALMultipartFormData;
begin
  Result := nil;
  if (idx >= 0) and (idx < FFormData.Count) then
    Result := TRALMultipartFormData(FFormData.Items[idx]);
end;

procedure TRALMultipartDecoder.FinalizeItem(ALineStart: Int64RAL);
var
  vFreeItem: boolean;
  vEnd: Int64RAL;
begin
  if FItemForm <> nil then
  begin
    if FSliceSource <> nil then
    begin
      { the content is what lies between the blank line after the headers and
        the CRLF before this delimiter }
      if FContentStart < 0 then
        FContentStart := ALineStart;
      vEnd := ALineStart - 2;
      if vEnd < FContentStart then
        vEnd := FContentStart;
      FItemForm.AdoptBuffer(RALStreamSlice(FSliceSource, FContentStart,
        vEnd - FContentStart));
    end
    else
    begin
      // drop the HTTPLineBreak that closes the part; an empty part has none
      if FItemForm.AsStream.Size >= 2 then
        FItemForm.AsStream.Size := FItemForm.AsStream.Size - 2;
    end;
    FItemForm.AsStream.Position := 0;
    Inc(FPartCount);

    vFreeItem := False;
    if Assigned(FOnFormDataComplete) then
      FOnFormDataComplete(Self, FItemForm, vFreeItem);

    if not vFreeItem then
      FFormData.Add(FItemForm)
    else
      FreeAndNil(FItemForm);
  end;
  FItemForm := nil;
end;

procedure TRALMultipartDecoder.SetContentType(AValue: StringRAL);
var
  vInt: IntegerRAL;
begin
  vInt := Pos(StringRAL('boundary'), StringRAL(LowerCase(string(AValue))));
  if vInt > 0 then
  begin
    Delete(AValue, 1, vInt);
    Delete(AValue, 1, Pos(StringRAL('='), AValue));
    vInt := Pos(StringRAL(';'), AValue);
    if vInt > 0 then
      Delete(AValue, vInt, Length(AValue));
    { RFC 2046 lets the boundary travel quoted - boundary="..." is what .NET's
      HttpClient sends - and the quotes are not part of it. A boundary has no
      ';' of its own, so cutting there is safe }
    AValue := RALTrim(AValue);
    if (Length(AValue) >= 2) and (AValue[POSINISTR] = '"') and
       (AValue[RALHighStr(AValue)] = '"') then
      AValue := Copy(AValue, POSINISTR + 1, Length(AValue) - 2);
    FBoundary := AValue;
  end;
end;

procedure TRALMultipartDecoder.ProcessBuffer(AInput: PByte; AInputLen: IntegerRAL);
var
  vBuffer: PByte;
  {$IFDEF RAL_DEBUG}
  vLine: StringRAL;
  {$ENDIF}
begin
  vBuffer := @FBuffer[FIndex];
  while AInputLen > 0 do
  begin
    { counts the byte being read: from here on FAbs - FIndex is where the line
      in the buffer starts, and FAbs is where the next byte is }
    Inc(FAbs);
    vBuffer^ := AInput^;
    Inc(FIndex);
    Inc(vBuffer);

    if AInput^ = 13 then
    begin
      FIs13 := True;
    end
    else if (AInput^ = 10) and (FIs13) then
    begin
      vBuffer := ProcessLine;
      FIs13 := False;
    end
    else
    begin
      FIs13 := False;
    end;

    if FIndex = Length(FBuffer) then
    begin
      {$IFDEF RAL_DEBUG}
      SetLength(vLine, FIndex);
      Move(FBuffer[0], vLine[PosIniStr], FIndex);
      {$ENDIF}
      vBuffer := BurnBuffer;
      FMidLine := True;
    end;
    Dec(AInputLen);
    Inc(AInput);
  end;
end;

function TRALMultipartDecoder.LineDelimiter: IntegerRAL;
var
  vLen, vPos: IntegerRAL;
begin
  Result := 0;
  vLen := Length(FDelimiter);
  if (FIndex < vLen) or not CompareMem(@FBuffer[0], Pointer(FDelimiter), vLen) then
    Exit;
  vPos := vLen;
  if (vPos + 1 < FIndex) and (FBuffer[vPos] = Ord('-')) and (FBuffer[vPos + 1] = Ord('-')) then
  begin
    Result := 2;
    Inc(vPos, 2);
  end;
  // transport padding (RFC 2046 5.1.1): blanks before the line break
  while (vPos < FIndex) and (FBuffer[vPos] in [9, 32]) do
    Inc(vPos);
  if (vPos = FIndex - 2) and (FBuffer[vPos] = 13) and (FBuffer[vPos + 1] = 10) then
  begin
    if Result = 0 then
      Result := 1;
  end
  { the close delimiter may also end the body (EndBody) with no break, or with
    a lone CR or LF: a line ProcessBuffer hands over always ends in CRLF }
  else if (Result <> 2) or (vPos < FIndex - 1) or
    ((vPos < FIndex) and not (FBuffer[vPos] in [10, 13])) then
    Result := 0;
end;

function TRALMultipartDecoder.ProcessLine: PByte;
var
  vLine: StringRAL;
  vLineStart: Int64RAL;
begin
  vLineStart := FAbs - FIndex;
  { a line this long is content, not a delimiter, and so is the rest of one a
    full buffer flushed: it does not start a line; what follows the close
    delimiter is the epilogue, never parsed }
  if (FIndex >= MultipartLineLength) or FMidLine or FClosed then
  begin
    FMidLine := False;
    Result := BurnBuffer;
    Exit;
  end;
  case LineDelimiter of
    2:
      begin
        FinalizeItem(vLineStart);
        FClosed := True;
        Result := ResetBuffer;
      end;
    1:
      begin
        FinalizeItem(vLineStart);
        FItemForm := TRALMultipartFormData.Create;
        FContentStart := -1;
        FWaitSepEnd := True;
        Result := ResetBuffer;
      end;
  else
    if not FWaitSepEnd then
      Result := BurnBuffer
    // the blank line between the headers and the content
    else if (FIndex = 2) and (FBuffer[0] = 13) and (FBuffer[1] = 10) then
    begin
      FWaitSepEnd := False;
      FContentStart := FAbs;
      Result := ResetBuffer;
    end
    else
    begin
      // a header line: its own bytes, no more
      SetLength(vLine, FIndex);
      Move(FBuffer[0], vLine[POSINISTR], FIndex);
      FItemForm.ProcessHeader(vLine);
      Result := ResetBuffer;
    end;
  end;
end;

function TRALMultipartDecoder.BurnBuffer: PByte;
begin
  { windows over the body need nothing written: the content stays where it is }
  if (FIndex > 0) and (FSliceSource = nil) and (FItemForm <> nil) then
    FItemForm.AsStream.Write(FBuffer[0], FIndex);
  Result := ResetBuffer;
end;

function TRALMultipartDecoder.ResetBuffer: PByte;
begin
  FIndex := 0; // FIndex is the end of the data: what lies past it is never read
  Result := @FBuffer[FIndex];
end;

procedure TRALMultipartDecoder.BeginBody;
begin
  FDelimiter := '--' + FBoundary;
  FIndex := 0;
  FAbs := 0;
  FContentStart := -1;
  FWaitSepEnd := False;
  FIs13 := False;
  FMidLine := False;
  FreeAndNil(FItemForm);
  FSliceSource := nil;
  FPartCount := 0;
  FClosed := False;
end;

procedure TRALMultipartDecoder.EndBody;
begin
  if FIndex > 0 then
    ProcessLine;
  // a part the body opened and never closed is not delivered, and is freed
  FreeAndNil(FItemForm);
end;

procedure TRALMultipartDecoder.ClearItems;
begin
  while FFormData.Count > 0 do
  begin
    TObject(FFormData.Items[FFormData.Count - 1]).Free;
    FFormData.Delete(FFormData.Count - 1);
  end;
end;

constructor TRALMultipartDecoder.Create;
begin
  inherited;
  FFormData := TList.Create;
  SetLength(FBuffer, DEFAULTDECODERBUFFERSIZE); //65536
end;

destructor TRALMultipartDecoder.Destroy;
begin
  { an open part is never in FFormData: FinalizeItem hands it over or frees
    it, and lets go of it either way }
  FreeAndNil(FItemForm);
  ClearItems;
  FFormData.Free;
  inherited Destroy;
end;

procedure TRALMultipartDecoder.ProcessMultiPart(AStream: TStream);
var
  vInBuf: array of Byte;
  vBytesRead: IntegerRAL;
  vPosition, vSize: Int64RAL;
begin
  BeginBody;
  { with no boundary nothing can be delimited: an empty one made any line
    holding '--' a delimiter }
  if FBoundary = '' then
    Exit;

  AStream.Position := 0;
  vPosition := 0;
  vSize := AStream.Size;

  if vSize > DEFAULTBUFFERSTREAMSIZE then
    SetLength(vInBuf, DEFAULTBUFFERSTREAMSIZE)
  else
    SetLength(vInBuf, vSize);

  if FSliceParts then
    FSliceSource := AStream
  else
    FSliceSource := nil;
  try
    while vPosition < vSize do
    begin
      { a window reads the parent itself: position it where this piece is }
      AStream.Position := vPosition;
      vBytesRead := AStream.Read(vInBuf[0], Length(vInBuf));
      // a stream that holds less than its Size said: the loop never ended
      if vBytesRead <= 0 then
        Break;
      ProcessBuffer(@vInBuf[0], vBytesRead);
      vPosition := vPosition + vBytesRead;
    end;

    EndBody;
  finally
    FSliceSource := nil;
  end;
end;

procedure TRALMultipartDecoder.ProcessMultiPart(const AString: StringRAL);
var
  vInBuf: array of Byte;
  vBytesRead: IntegerRAL;
  vPosition, vSize: Int64RAL;
begin
  BeginBody;
  if FBoundary = '' then
    Exit;

  vPosition := 0;
  vSize := Length(AString);

  if vSize > DEFAULTBUFFERSTREAMSIZE then
    SetLength(vInBuf, DEFAULTBUFFERSTREAMSIZE)
  else
    SetLength(vInBuf, vSize);

  while vPosition < vSize do
  begin
    vBytesRead := Length(vInBuf);
    if vSize - vPosition < Length(vInBuf) then
      vBytesRead := vSize - vPosition;

    Move(AString[vPosition + PosIniStr], vInBuf[0], vBytesRead);
    ProcessBuffer(@vInBuf[0], vBytesRead);

    vPosition := vPosition + vBytesRead;
  end;

  EndBody;
end;

function TRALMultipartDecoder.FormDataCount: IntegerRAL;
begin
  Result := FFormData.Count;
end;

end.
