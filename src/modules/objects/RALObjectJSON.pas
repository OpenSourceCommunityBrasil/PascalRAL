{ Objects to JSON and back through their published properties (TypInfo), the
  same on every Delphi from XE and on FPC 3.2: simple types, enumerations,
  sets, TDateTime, nested TPersistent, TCollection, TStrings, TStream (base64),
  TDataSet (array of records), lists registered with RegisterListClass and any
  class with a registered converter. Extended RTTI (fields, records, generic
  lists, attributes) is sugar in RALObjectRTTI. }
unit RALObjectJSON;

{$I ..\..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}

interface

uses
  Classes, SysUtils, TypInfo, Variants, DB, SyncObjs,
  RALTypes, RALConsts, RALTools, RALBase64, RALJson;

type
  /// How property names become JSON names.
  TRALObjectNaming = (
    /// As declared (FirstName).
    onAsIs,
    /// firstName.
    onCamel,
    /// first_name.
    onSnake,
    /// first-name.
    onKebab,
    /// firstname.
    onLower);

  /// How enumerations are written.
  TRALObjectEnumAs = (eaName, eaNumber);

  { How TDateTime is written: ISO 8601 with the local offset, ISO 8601 in UTC
    ('Z'), or Unix seconds. }
  TRALObjectDateFormat = (dfISO8601, dfISO8601UTC, dfUnix);

  /// What reading a JSON null into a property does.
  TRALObjectNullAs = (naSkip, naClear);

  /// Settings of the conversion.
  TRALObjectJSONOptions = class(TPersistent)
  private
    FDateFormat: TRALObjectDateFormat;
    FEnumAs: TRALObjectEnumAs;
    FIgnoreUnknown: boolean;
    FMaxDepth: IntegerRAL;
    FNaming: TRALObjectNaming;
    FNullAs: TRALObjectNullAs;
    FSkipDefault: boolean;
    FSkipNil: boolean;
  protected
    procedure AssignTo(Dest: TPersistent); override;
  public
    constructor Create;
  published
    /// How TDateTime is written (any ISO 8601 or a number is read).
    property DateFormat: TRALObjectDateFormat read FDateFormat write FDateFormat default dfISO8601;
    /// Enumerations by name or by ordinal (both are read).
    property EnumAs: TRALObjectEnumAs read FEnumAs write FEnumAs default eaName;
    /// A JSON name no property has is ignored; False raises ERALObjectJSON.
    property IgnoreUnknown: boolean read FIgnoreUnknown write FIgnoreUnknown default True;
    /// Nesting beyond this writes null: a cycle cannot loop forever.
    property MaxDepth: IntegerRAL read FMaxDepth write FMaxDepth default 32;
    /// How property names become JSON names (reading accepts the declared name too).
    property Naming: TRALObjectNaming read FNaming write FNaming default onAsIs;
    /// What a JSON null does to a property.
    property NullAs: TRALObjectNullAs read FNullAs write FNullAs default naSkip;
    /// Ordinal properties equal to their declared default are not written.
    property SkipDefault: boolean read FSkipDefault write FSkipDefault default False;
    /// Object properties that are nil are not written (else null).
    property SkipNil: boolean read FSkipNil write FSkipNil default False;
  end;

  /// The JSON could not be read into the object.
  ERALObjectJSON = class(Exception);

  { Base of the classes the binding creates by name (BodyClass, lists): its
    constructor is virtual, so the class's own Create runs and creates what it
    owns. TPersistent.Create is not virtual; a TPersistent that is not a
    TRALObject (or a TComponent) is created without its constructor. }
  TRALObject = class(TPersistent)
  public
    constructor Create; virtual;
  end;

  /// A TRALObject class.
  TRALObjectClass = class of TRALObject;

  { Values that may be absent, for records and the extended RTTI of
    RALObjectRTTI: HasValue False is written as null, and null is read as
    HasValue False. Plain records, the same on every compiler. }
  TRALNullableInteger = record
    /// False means null.
    HasValue: boolean;
    /// The value, when HasValue.
    Value: Integer;
  end;
  /// A Int64 that may be null (written as JSON null).
  TRALNullableInt64 = record
    /// False means null.
    HasValue: boolean;
    /// The value, when HasValue.
    Value: Int64;
  end;
  /// A Double that may be null (written as JSON null).
  TRALNullableDouble = record
    /// False means null.
    HasValue: boolean;
    /// The value, when HasValue.
    Value: Double;
  end;
  /// A Currency that may be null (written as JSON null).
  TRALNullableCurrency = record
    /// False means null.
    HasValue: boolean;
    /// The value, when HasValue.
    Value: Currency;
  end;
  /// A Boolean that may be null (written as JSON null).
  TRALNullableBoolean = record
    /// False means null.
    HasValue: boolean;
    /// The value, when HasValue.
    Value: boolean;
  end;
  /// A TDateTime that may be null (written as JSON null).
  TRALNullableDateTime = record
    /// False means null.
    HasValue: boolean;
    /// The value, when HasValue.
    Value: TDateTime;
  end;
  /// A StringRAL that may be null (written as JSON null).
  TRALNullableString = record
    /// False means null.
    HasValue: boolean;
    /// The value, when HasValue.
    Value: StringRAL;
  end;

  TRALJSONTextWriter = class;

  { Converts one class to JSON and back; register it with RegisterConverter.
    Write emits one JSON value; Read takes the parsed value. }
  TRALObjectConverter = class
  public
    /// Fills AObj from AValue.
    class procedure Read(AValue: TRALJSONValue; AObj: TObject;
      AOptions: TRALObjectJSONOptions); virtual; abstract;
    /// The JSON schema of the class, for the API documentation ('' = an object).
    class function Schema: StringRAL; virtual;
    /// Writes AObj as one JSON value.
    class procedure Write(AObj: TObject; AWriter: TRALJSONTextWriter;
      AOptions: TRALObjectJSONOptions); virtual; abstract;
  end;

  /// A converter class.
  TRALObjectConverterClass = class of TRALObjectConverter;

  { A JSON writer into a string: values, objects and arrays, with the commas
    and the escapes. }
  TRALJSONTextWriter = class
  private
    /// Text written, with spare room.
    FBuffer: StringRAL;
    /// Per open level: no member written yet.
    FFirst: array of boolean;
    /// Bytes used of FBuffer.
    FLen: IntegerRAL;
    /// A name was written and its value is next.
    FPendingName: boolean;

    /// Appends AText to the buffer.
    procedure Append(const AText: StringRAL);
    /// Writes the comma before a member when one came before.
    procedure Separator;
  public
    constructor Create;

    /// Starts an array.
    procedure BeginArray;
    /// Starts an object.
    procedure BeginObject;
    /// Ends the current array.
    procedure EndArray;
    /// Ends the current object.
    procedure EndObject;
    /// The name of the next member.
    procedure Name(const AName: StringRAL);
    /// The text written so far.
    function Text: StringRAL;
    /// A boolean.
    procedure ValueBoolean(AValue: boolean);
    /// A number, with '.' as decimal separator.
    procedure ValueFloat(AValue: Extended);
    /// An integer.
    procedure ValueInteger(AValue: Int64RAL);
    /// null.
    procedure ValueNull;
    /// JSON text already formed, as it is.
    procedure ValueRaw(const AJSON: StringRAL);
    /// A string, escaped.
    procedure ValueString(const AValue: StringRAL);
  end;

  /// Objects to JSON and back. AOptions nil = the defaults.
  TRALObjectJSON = class
  public
    /// Fills AObj from a parsed JSON value.
    class procedure FromJSON(AJSON: TRALJSONValue; AObj: TObject;
      AOptions: TRALObjectJSONOptions = nil);
    /// Fills AObj from JSON text; raises ERALObjectJSON on text that is not JSON.
    class procedure FromText(const AText: StringRAL; AObj: TObject;
      AOptions: TRALObjectJSONOptions = nil);
    /// APropName as AOptions name it in JSON.
    class function JSONName(const APropName: StringRAL; ANaming: TRALObjectNaming): StringRAL;
    /// AObj as a parsed JSON object (the caller frees it).
    class function ToJSON(AObj: TObject; AOptions: TRALObjectJSONOptions = nil): TRALJSONValue;
    /// AObj as JSON text.
    class function ToText(AObj: TObject; AOptions: TRALObjectJSONOptions = nil): StringRAL;
    /// Writes AObj into AWriter (one value).
    class procedure WriteObject(AObj: TObject; AWriter: TRALJSONTextWriter;
      AOptions: TRALObjectJSONOptions; ADepth: IntegerRAL = 0);
  end;

  /// Builds the object a TRALClassCache keeps for AClass.
  TRALClassCacheFactory = function(AClass: TClass): TObject;

  { One object per class, built once by a factory and then read from any thread
    without a lock: a snapshot sorted by class, replaced whole (under a lock)
    when a class is added. Replaced snapshots and every object built live until
    the cache is freed, since another thread may still read them. }
  TRALClassCache = class
  private
    FAll: TList;
    FFactory: TRALClassCacheFactory;
    FLock: TCriticalSection;
    FRetired: TList;
    FSnapshot: TObject;
  public
    /// A cache whose objects AFactory builds.
    constructor Create(AFactory: TRALClassCacheFactory);
    destructor Destroy; override;

    { Forgets every class, so the next Get builds it again (what a registration
      that changes the result calls); the objects built stay alive. }
    procedure Clear;
    /// The object of AClass, built the first time it is asked; never free it.
    function Get(AClass: TClass): TObject;

    { Held while the factory runs: what the factory reads changes under it
      (it is reentrant, so Clear may be called while holding it). }
    property Lock: TCriticalSection read FLock;
  end;

  { The published properties of a class as the serializer reads and writes
    them (RALObjectProps): declaration order, and the JSON name of each under
    every naming, worked out once per class. Shared by every thread. }
  TRALObjectProps = class
  private
    FCount: IntegerRAL;
    FDeclared: array of StringRAL;
    FIgnored: array of boolean;
    FList: PPropList;
    FNames: array[TRALObjectNaming] of array of StringRAL;

    function GetIgnored(AIndex: IntegerRAL): boolean;
    function GetProp(AIndex: IntegerRAL): PPropInfo;
  public
    /// Reads the properties of AClass and their names.
    constructor Create(AClass: TClass);
    destructor Destroy; override;

    { The index of the property AName names under ANaming - its JSON name, else
      its declared name in any case - or -1; a property left out is never
      found. AHint is where the search starts and where it ended, so members in
      the order of the properties are found at the first try. }
    function Find(const AName: StringRAL; ANaming: TRALObjectNaming;
      var AHint: IntegerRAL): IntegerRAL;
    /// The JSON name of the property AIndex under ANaming.
    function Name(AIndex: IntegerRAL; ANaming: TRALObjectNaming): StringRAL;

    /// How many published properties.
    property Count: IntegerRAL read FCount;
    /// Whether the property AIndex is left out of JSON ([JSONIgnore]).
    property Ignored[AIndex: IntegerRAL]: boolean read GetIgnored;
    /// The property AIndex, in declaration order.
    property Prop[AIndex: IntegerRAL]: PPropInfo read GetProp;
  end;

{ A new object of AClass through the right constructor: TRALObject and
  TComponent (owner nil) virtually, TCollectionItem refused (it needs its
  collection), any other class with TObject.Create. }
function RALCreateObject(AClass: TClass): TObject;
type
  { What the attributes of a property say (RALObjectRTTI sets it where the
    compiler has attributes): its JSON name, or that it is left out. False when
    nothing is said about it. }
  TRALPropertyNameHook = function(AClass: TClass; const APropName: StringRAL;
    out AJSONName: StringRAL; out AIgnore: boolean): boolean;

  { Creates an object of a class that is neither a TRALObject nor a TComponent
    through its own parameterless constructor (RALObjectRTTI sets it where the
    compiler has extended RTTI); nil = it cannot. }
  TRALObjectFactoryHook = function(AClass: TClass): TObject;

  { Writes AObj when its class is one the portable serializer does not know
    (the generic lists of RALObjectRTTI); False = not handled. }
  TRALObjectWriteHook = function(AObj: TObject; AWriter: TRALJSONTextWriter;
    AOptions: TRALObjectJSONOptions; ADepth: IntegerRAL): boolean;
  { Reads AValue into AObj when its class is one the portable serializer does
    not know; False = not handled. }
  TRALObjectReadHook = function(AValue: TRALJSONValue; AObj: TObject;
    AOptions: TRALObjectJSONOptions; ADepth: IntegerRAL): boolean;

var
  /// Consulted for every property written or read; nil without RALObjectRTTI.
  RALPropertyNameHook: TRALPropertyNameHook = nil;
  /// Asked before writing an object of an unknown kind; nil without RALObjectRTTI.
  RALObjectWriteHook: TRALObjectWriteHook = nil;
  /// Asked before reading into an object of an unknown kind; nil without RALObjectRTTI.
  RALObjectReadHook: TRALObjectReadHook = nil;
  /// The constructor finder of RALCreateObject; nil without RALObjectRTTI.
  RALObjectFactoryHook: TRALObjectFactoryHook = nil;

{ The JSON name of the property APropName of AClass (and its descendants),
  whatever the naming: what the importer of OpenAPI writes for names Pascal
  cannot spell, and the portable twin of [JSONName]. }
procedure RALRegisterPropertyName(AClass: TClass; const APropName, AJSONName: StringRAL);
/// Registers AConverter for AClass and its descendants (the closest class wins).
procedure RALRegisterObjectConverter(AClass: TClass; AConverter: TRALObjectConverterClass);
/// Removes the converter of AClass.
procedure RALUnregisterObjectConverter(AClass: TClass);
/// The converter for AClass (or its closest ancestor), or nil.
function RALObjectConverterOf(AClass: TClass): TRALObjectConverterClass;
{ Declares that AListClass (a TObjectList or TList descendant) holds AItemClass
  objects, so it is written as an array and read by creating AItemClass. }
procedure RALRegisterListClass(AListClass, AItemClass: TClass);
/// The item class of a registered list class (or of its closest ancestor), or nil.
function RALListItemClass(AListClass: TClass): TClass;
{ Registers AClass by name for the binding (TRALRoute.BodyClass) and the
  documentation; TPersistent classes are found by GetClass too. }
procedure RALRegisterObjectClass(AClass: TClass);
/// The class registered (or by GetClass) under AName, or nil.
function RALFindObjectClass(const AName: StringRAL): TClass;
/// AText as a JSON string literal, quotes included.
function RALJSONQuote(const AText: StringRAL): StringRAL;
/// The type info of a published property (the same on Delphi and FPC).
function RALPropType(AProp: PPropInfo): PTypeInfo;
{ The published properties of AClass with their JSON names, read once per
  class and shared by every thread; never free the result. }
function RALObjectProps(AClass: TClass): TRALObjectProps;
{ The values the ordinal type AType holds (integer, Int64, char,
  enumeration), from AMin to AMax; a 64-bit unsigned type stops at High(Int64). }
procedure RALOrdinalRange(AType: PTypeInfo; out AMin, AMax: Int64RAL);
{ The ordinal of AType that AText spells: an integer, a number with no
  fraction (1e3), or for an enumeration the name of a value in any case.
  Anything else, or a value out of the range of AType, raises ERALObjectJSON
  with a message that names AName. }
function RALTextToOrdinal(const AText: StringRAL; AType: PTypeInfo;
  const AName: StringRAL): Int64RAL;
{ The ordinal of AType that the JSON number or string AValue holds, as
  RALTextToOrdinal reads it; any other JSON value raises ERALObjectJSON. }
function RALJSONToOrdinal(AValue: TRALJSONValue; AType: PTypeInfo;
  const AName: StringRAL): Int64RAL;
{ The number the JSON number or string (with '.' for the decimals) AValue
  holds; anything else raises ERALObjectJSON with a message that names AName. }
function RALJSONToFloat(AValue: TRALJSONValue; const AName: StringRAL): Double;

implementation

uses
  RALFloatText;

var
  /// Property names registered for JSON, by class and property.
  gNames: TStringList;
  /// Converters registered, by type name.
  gConverters: TStringList;
  /// List classes registered, with their item class.
  gLists: TStringList;
  /// Classes registered for creation by name.
  gClasses: TStringList;
  /// Format settings with "." for the decimals.
  gFormat: TFormatSettings;
  /// The properties of each class, with their JSON names (RALObjectProps).
  gProps: TRALClassCache;
  /// The attribute hook the names in gProps were worked out with.
  gPropsHook: TRALPropertyNameHook = nil;

{ registries keep the class pointer in Objects; the name is only for sorting }

procedure RALRegisterPropertyName(AClass: TClass; const APropName, AJSONName: StringRAL);
begin
  { under the lock the names are worked out with; they are worked out again }
  gProps.Lock.Acquire;
  try
    gNames.Values[AClass.ClassName + '.' + string(APropName)] := string(AJSONName);
    gProps.Clear;
  finally
    gProps.Lock.Release;
  end;
end;

/// The registered JSON name of APropName in AClass or an ancestor, or ''.
function RegisteredName(AClass: TClass; const APropName: StringRAL): StringRAL;
begin
  Result := '';
  if gNames.Count = 0 then
    Exit;
  while AClass <> nil do
  begin
    Result := StringRAL(gNames.Values[AClass.ClassName + '.' + string(APropName)]);
    if Result <> '' then
      Exit;
    AClass := AClass.ClassParent;
  end;
end;

procedure RALRegisterObjectConverter(AClass: TClass; AConverter: TRALObjectConverterClass);
var
  vIdx: IntegerRAL;
begin
  { the class in Objects, the converter's address in the text }
  vIdx := gConverters.IndexOfObject(TObject(AClass));
  if vIdx >= 0 then
    gConverters.Delete(vIdx);
  gConverters.AddObject(IntToStr(NativeInt(AConverter)), TObject(AClass));
end;

procedure RALUnregisterObjectConverter(AClass: TClass);
var
  vIdx: IntegerRAL;
begin
  vIdx := gConverters.IndexOfObject(TObject(AClass));
  if vIdx >= 0 then
    gConverters.Delete(vIdx);
end;

function RALObjectConverterOf(AClass: TClass): TRALObjectConverterClass;
var
  vIdx: IntegerRAL;
  vBest: TClass;
  vCls: TClass;
begin
  Result := nil;
  vBest := nil;
  for vIdx := 0 to gConverters.Count - 1 do
  begin
    vCls := TClass(gConverters.Objects[vIdx]);
    if AClass.InheritsFrom(vCls) and ((vBest = nil) or vCls.InheritsFrom(vBest)) then
    begin
      vBest := vCls;
      Result := TRALObjectConverterClass(NativeInt(StrToInt64(gConverters.Strings[vIdx])));
    end;
  end;
end;

procedure RALRegisterListClass(AListClass, AItemClass: TClass);
var
  vIdx: IntegerRAL;
begin
  vIdx := gLists.IndexOfObject(TObject(AListClass));
  if vIdx >= 0 then
    gLists.Delete(vIdx);
  gLists.AddObject(IntToStr(NativeInt(AItemClass)), TObject(AListClass));
end;

function RALListItemClass(AListClass: TClass): TClass;
var
  vIdx: IntegerRAL;
  vBest, vCls: TClass;
begin
  Result := nil;
  vBest := nil;
  for vIdx := 0 to gLists.Count - 1 do
  begin
    vCls := TClass(gLists.Objects[vIdx]);
    if AListClass.InheritsFrom(vCls) and ((vBest = nil) or vCls.InheritsFrom(vBest)) then
    begin
      vBest := vCls;
      Result := TClass(NativeInt(StrToInt64(gLists.Strings[vIdx])));
    end;
  end;
end;

procedure RALRegisterObjectClass(AClass: TClass);
begin
  if gClasses.IndexOf(AClass.ClassName) < 0 then
    gClasses.AddObject(AClass.ClassName, TObject(AClass));
end;

function RALFindObjectClass(const AName: StringRAL): TClass;
var
  vIdx: IntegerRAL;
begin
  vIdx := gClasses.IndexOf(string(AName));
  if vIdx >= 0 then
    Result := TClass(gClasses.Objects[vIdx])
  else
    Result := GetClass(string(AName));
end;

function RALPropType(AProp: PPropInfo): PTypeInfo;
begin
  {$IFDEF FPC}
  Result := AProp^.PropType;
  {$ELSE}
  Result := AProp^.PropType^;
  {$ENDIF}
end;

{ TRALClassCache }

type
  /// The classes of a TRALClassCache and their objects, sorted by class.
  TRALClassSnapshot = class
  public
    Keys: array of TClass;
    Values: array of TObject;

    /// Whether AClass is in the snapshot; AIndex is where it is or would go.
    function Find(AClass: TClass; out AIndex: IntegerRAL): boolean;
  end;

function TRALClassSnapshot.Find(AClass: TClass; out AIndex: IntegerRAL): boolean;
var
  vLow, vHigh, vMid: IntegerRAL;
begin
  vLow := 0;
  vHigh := Length(Keys) - 1;
  while vLow <= vHigh do
  begin
    vMid := (vLow + vHigh) shr 1;
    if Keys[vMid] = AClass then
    begin
      AIndex := vMid;
      Result := True;
      Exit;
    end;
    if NativeUInt(Keys[vMid]) < NativeUInt(AClass) then
      vLow := vMid + 1
    else
      vHigh := vMid - 1;
  end;
  AIndex := vLow;
  Result := False;
end;

constructor TRALClassCache.Create(AFactory: TRALClassCacheFactory);
begin
  inherited Create;
  FAll := TList.Create;
  FFactory := AFactory;
  FLock := TCriticalSection.Create;
  FRetired := TList.Create;
  FSnapshot := TRALClassSnapshot.Create;
end;

destructor TRALClassCache.Destroy;
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to FAll.Count - 1 do
    TObject(FAll[vInt]).Free;
  for vInt := 0 to FRetired.Count - 1 do
    TObject(FRetired[vInt]).Free;
  FAll.Free;
  FRetired.Free;
  FSnapshot.Free;
  FLock.Free;
  inherited;
end;

procedure TRALClassCache.Clear;
begin
  FLock.Acquire;
  try
    FRetired.Add(FSnapshot);
    FSnapshot := TRALClassSnapshot.Create;
  finally
    FLock.Release;
  end;
end;

function TRALClassCache.Get(AClass: TClass): TObject;
var
  vSnap, vNew: TRALClassSnapshot;
  vIdx, vInt: IntegerRAL;
begin
  vSnap := TRALClassSnapshot(FSnapshot);
  if vSnap.Find(AClass, vIdx) then
  begin
    Result := vSnap.Values[vIdx];
    Exit;
  end;
  FLock.Acquire;
  try
    vSnap := TRALClassSnapshot(FSnapshot);
    if vSnap.Find(AClass, vIdx) then
    begin
      Result := vSnap.Values[vIdx];
      Exit;
    end;
    Result := FFactory(AClass);
    FAll.Add(Result);
    { a new snapshot with AClass at vIdx; readers keep the old one }
    vNew := TRALClassSnapshot.Create;
    SetLength(vNew.Keys, Length(vSnap.Keys) + 1);
    SetLength(vNew.Values, Length(vNew.Keys));
    for vInt := 0 to High(vNew.Keys) do
      if vInt < vIdx then
      begin
        vNew.Keys[vInt] := vSnap.Keys[vInt];
        vNew.Values[vInt] := vSnap.Values[vInt];
      end
      else if vInt > vIdx then
      begin
        vNew.Keys[vInt] := vSnap.Keys[vInt - 1];
        vNew.Values[vInt] := vSnap.Values[vInt - 1];
      end;
    vNew.Keys[vIdx] := AClass;
    vNew.Values[vIdx] := Result;
    FRetired.Add(vSnap);
    FSnapshot := vNew;
  finally
    FLock.Release;
  end;
end;

{ TRALObjectProps }

constructor TRALObjectProps.Create(AClass: TClass);
var
  vInt: IntegerRAL;
  vNaming: TRALObjectNaming;
  vName, vHookName: StringRAL;
  vIgnore: boolean;
begin
  inherited Create;
  FCount := GetPropList(PTypeInfo(AClass.ClassInfo), tkProperties, nil, False);
  if FCount <= 0 then
  begin
    FCount := 0;
    Exit;
  end;
  GetMem(FList, FCount * SizeOf(PPropInfo));
  GetPropList(PTypeInfo(AClass.ClassInfo), tkProperties, FList, False);
  SetLength(FDeclared, FCount);
  SetLength(FIgnored, FCount);
  for vNaming := Low(TRALObjectNaming) to High(TRALObjectNaming) do
    SetLength(FNames[vNaming], FCount);
  for vInt := 0 to FCount - 1 do
  begin
    FDeclared[vInt] := StringRAL(FList^[vInt]^.Name);
    { the registered name, else what the attributes say, else the naming }
    vName := RegisteredName(AClass, FDeclared[vInt]);
    if (vName = '') and Assigned(RALPropertyNameHook) then
    begin
      vHookName := '';
      vIgnore := False;
      if RALPropertyNameHook(AClass, FDeclared[vInt], vHookName, vIgnore) then
      begin
        FIgnored[vInt] := vIgnore;
        vName := vHookName;
      end;
    end;
    for vNaming := Low(TRALObjectNaming) to High(TRALObjectNaming) do
      if vName <> '' then
        FNames[vNaming][vInt] := vName
      else
        FNames[vNaming][vInt] := TRALObjectJSON.JSONName(FDeclared[vInt], vNaming);
  end;
end;

destructor TRALObjectProps.Destroy;
begin
  if FList <> nil then
    FreeMem(FList);
  inherited;
end;

function TRALObjectProps.Find(const AName: StringRAL; ANaming: TRALObjectNaming;
  var AHint: IntegerRAL): IntegerRAL;
var
  vStep: IntegerRAL;
begin
  if (AHint < 0) or (AHint >= FCount) then
    AHint := 0;
  { the JSON names, from the hint around }
  Result := AHint;
  for vStep := 1 to FCount do
  begin
    if (not FIgnored[Result]) and (FNames[ANaming][Result] = AName) then
    begin
      AHint := Result + 1;
      Exit;
    end;
    Inc(Result);
    if Result = FCount then
      Result := 0;
  end;
  { then the declared names, in any case }
  for vStep := 0 to FCount - 1 do
    if (not FIgnored[vStep]) and RALSameName(FDeclared[vStep], AName) then
    begin
      Result := vStep;
      AHint := vStep + 1;
      Exit;
    end;
  Result := -1;
end;

function TRALObjectProps.GetIgnored(AIndex: IntegerRAL): boolean;
begin
  Result := FIgnored[AIndex];
end;

function TRALObjectProps.GetProp(AIndex: IntegerRAL): PPropInfo;
begin
  Result := FList^[AIndex];
end;

function TRALObjectProps.Name(AIndex: IntegerRAL; ANaming: TRALObjectNaming): StringRAL;
begin
  Result := FNames[ANaming][AIndex];
end;

/// Builds the TRALObjectProps of AClass for gProps.
function BuildProps(AClass: TClass): TObject;
begin
  Result := TRALObjectProps.Create(AClass);
end;

function RALObjectProps(AClass: TClass): TRALObjectProps;
begin
  { names worked out with another attribute hook are stale }
  if @gPropsHook <> @RALPropertyNameHook then
  begin
    gProps.Lock.Acquire;
    try
      if @gPropsHook <> @RALPropertyNameHook then
      begin
        gProps.Clear;
        gPropsHook := RALPropertyNameHook;
      end;
    finally
      gProps.Lock.Release;
    end;
  end;
  Result := TRALObjectProps(gProps.Get(AClass));
end;

{ conversions }

/// AText cut to what an error message shows of a client's value.
function Shown(const AText: StringRAL): string;
begin
  if Length(AText) > 64 then
    Result := string(Copy(AText, 1, 64)) + '...'
  else
    Result := string(AText);
end;

procedure RALOrdinalRange(AType: PTypeInfo; out AMin, AMax: Int64RAL);
var
  vData: PTypeData;
begin
  vData := GetTypeData(AType);
  case AType^.Kind of
    tkInt64:
    begin
      AMin := vData^.MinInt64Value;
      AMax := vData^.MaxInt64Value;
      if AMin > AMax then
      begin
        { UInt64 }
        AMin := 0;
        AMax := High(Int64RAL);
      end;
    end;
    {$IFDEF FPC}
    tkQWord:
    begin
      AMin := 0;
      AMax := High(Int64RAL);
    end;
    {$ENDIF}
  else
    if vData^.OrdType = otULong then
    begin
      AMin := Cardinal(vData^.MinValue);
      AMax := Cardinal(vData^.MaxValue);
    end
    else
    begin
      AMin := vData^.MinValue;
      AMax := vData^.MaxValue;
    end;
  end;
end;

function RALTextToOrdinal(const AText: StringRAL; AType: PTypeInfo;
  const AName: StringRAL): Int64RAL;
var
  vFloat: Double;
  vMin, vMax: Int64RAL;
begin
  if not TryStrToInt64(string(AText), Result) then
  begin
    if AType^.Kind = tkEnumeration then
    begin
      Result := GetEnumValue(AType, string(AText));
      if Result < 0 then
        raise ERALObjectJSON.CreateFmt(emObjectNotEnum, [string(AName), Shown(AText),
          string(AType^.Name)]);
      Exit;
    end;
    { a number with no fraction is an integer too (1e3, 2.0) }
    if not (((RALParseDouble(AText, vFloat) = rdpNumber) or
       TryStrToFloat(string(AText), vFloat, gFormat)) and (vFloat >= -9.2e18) and
       (vFloat <= 9.2e18) and (Frac(vFloat) = 0)) then
      raise ERALObjectJSON.CreateFmt(emObjectNotInteger, [string(AName), Shown(AText)]);
    Result := Trunc(vFloat);
  end;
  RALOrdinalRange(AType, vMin, vMax);
  if (Result < vMin) or (Result > vMax) then
    raise ERALObjectJSON.CreateFmt(emObjectOutOfRange, [string(AName), Shown(AText),
      IntToStr(vMin), IntToStr(vMax)]);
end;

function RALJSONToOrdinal(AValue: TRALJSONValue; AType: PTypeInfo;
  const AName: StringRAL): Int64RAL;
begin
  if not (AValue.JsonType in [rjtNumber, rjtString]) then
    raise ERALObjectJSON.CreateFmt(emObjectNotInteger, [string(AName), Shown(AValue.ToJSON)]);
  Result := RALTextToOrdinal(AValue.AsString, AType, AName);
end;

function RALJSONToFloat(AValue: TRALJSONValue; const AName: StringRAL): Double;
var
  vText: StringRAL;
begin
  if AValue.JsonType in [rjtNumber, rjtString] then
  begin
    vText := AValue.AsString;
    if (RALParseDouble(vText, Result) = rdpNumber) or
       TryStrToFloat(string(vText), Result, gFormat) then
      Exit;
  end;
  raise ERALObjectJSON.CreateFmt(emObjectNotNumber, [string(AName), Shown(AValue.ToJSON)]);
end;

function RALJSONQuote(const AText: StringRAL): StringRAL;
const
  cHex: StringRAL = '0123456789abcdef';
var
  vInt, vLen, vOut: IntegerRAL;
  vCode: Byte;
begin
  Result := '';
  vLen := Length(AText);
  SetLength(Result, vLen * 6 + 2);
  vOut := POSINISTR;
  Result[vOut] := '"';
  Inc(vOut);
  for vInt := POSINISTR to POSINISTR + vLen - 1 do
  begin
    vCode := Ord(AText[vInt]);
    case vCode of
      Ord('"'), Ord('\'):
      begin
        Result[vOut] := '\';
        Result[vOut + 1] := AText[vInt];
        Inc(vOut, 2);
      end;
      8, 9, 10, 12, 13:
      begin
        Result[vOut] := '\';
        case vCode of
          8: Result[vOut + 1] := 'b';
          9: Result[vOut + 1] := 't';
          10: Result[vOut + 1] := 'n';
          12: Result[vOut + 1] := 'f';
        else
          Result[vOut + 1] := 'r';
        end;
        Inc(vOut, 2);
      end;
      0..7, 11, 14..31:
      begin
        Result[vOut] := '\';
        Result[vOut + 1] := 'u';
        Result[vOut + 2] := '0';
        Result[vOut + 3] := '0';
        Result[vOut + 4] := cHex[POSINISTR + (vCode shr 4)];
        Result[vOut + 5] := cHex[POSINISTR + (vCode and 15)];
        Inc(vOut, 6);
      end;
    else
      Result[vOut] := AText[vInt];
      Inc(vOut);
    end;
  end;
  Result[vOut] := '"';
  SetLength(Result, vOut - POSINISTR + 1);
end;

{ TRALObject }

constructor TRALObject.Create;
begin
  inherited Create;
end;

function RALCreateObject(AClass: TClass): TObject;
begin
  if AClass.InheritsFrom(TRALObject) then
    Result := TRALObjectClass(AClass).Create
  else if AClass.InheritsFrom(TComponent) then
    Result := TComponentClass(AClass).Create(nil)
  else if AClass.InheritsFrom(TCollectionItem) then
    raise ERALObjectJSON.CreateFmt('%s needs its collection', [AClass.ClassName])
  else
  begin
    Result := nil;
    if Assigned(RALObjectFactoryHook) then
      Result := RALObjectFactoryHook(AClass);
    if Result = nil then
      Result := AClass.Create;
  end;
end;

{ TRALObjectConverter }

class function TRALObjectConverter.Schema: StringRAL;
begin
  Result := '';
end;

{ TRALObjectJSONOptions }

constructor TRALObjectJSONOptions.Create;
begin
  inherited Create;
  FDateFormat := dfISO8601;
  FEnumAs := eaName;
  FIgnoreUnknown := True;
  FMaxDepth := 32;
  FNaming := onAsIs;
  FNullAs := naSkip;
end;

procedure TRALObjectJSONOptions.AssignTo(Dest: TPersistent);
var
  vDest: TRALObjectJSONOptions;
begin
  if not (Dest is TRALObjectJSONOptions) then
  begin
    inherited AssignTo(Dest);
    Exit;
  end;
  vDest := TRALObjectJSONOptions(Dest);
  vDest.DateFormat := FDateFormat;
  vDest.EnumAs := FEnumAs;
  vDest.IgnoreUnknown := FIgnoreUnknown;
  vDest.MaxDepth := FMaxDepth;
  vDest.Naming := FNaming;
  vDest.NullAs := FNullAs;
  vDest.SkipDefault := FSkipDefault;
  vDest.SkipNil := FSkipNil;
end;

{ TRALJSONTextWriter }

constructor TRALJSONTextWriter.Create;
begin
  inherited Create;
  SetLength(FBuffer, 256);
  FLen := 0;
  SetLength(FFirst, 1);
  FFirst[0] := True;
end;

procedure TRALJSONTextWriter.Append(const AText: StringRAL);
var
  vLen: IntegerRAL;
begin
  vLen := Length(AText);
  if vLen = 0 then
    Exit;
  if FLen + vLen > Length(FBuffer) then
  begin
    if Length(FBuffer) * 2 > FLen + vLen then
      SetLength(FBuffer, Length(FBuffer) * 2)
    else
      SetLength(FBuffer, FLen + vLen + 256);
  end;
  Move(Pointer(AText)^, FBuffer[POSINISTR + FLen], vLen);
  Inc(FLen, vLen);
end;

procedure TRALJSONTextWriter.Separator;
begin
  if FPendingName then
  begin
    FPendingName := False;
    Exit;
  end;
  if not FFirst[High(FFirst)] then
    Append(',');
  FFirst[High(FFirst)] := False;
end;

procedure TRALJSONTextWriter.BeginArray;
begin
  Separator;
  Append('[');
  SetLength(FFirst, Length(FFirst) + 1);
  FFirst[High(FFirst)] := True;
end;

procedure TRALJSONTextWriter.BeginObject;
begin
  Separator;
  Append('{');
  SetLength(FFirst, Length(FFirst) + 1);
  FFirst[High(FFirst)] := True;
end;

procedure TRALJSONTextWriter.EndArray;
begin
  SetLength(FFirst, Length(FFirst) - 1);
  Append(']');
end;

procedure TRALJSONTextWriter.EndObject;
begin
  SetLength(FFirst, Length(FFirst) - 1);
  Append('}');
end;

procedure TRALJSONTextWriter.Name(const AName: StringRAL);
begin
  Separator;
  Append(RALJSONQuote(AName));
  Append(':');
  FPendingName := True;
end;

function TRALJSONTextWriter.Text: StringRAL;
begin
  Result := Copy(FBuffer, POSINISTR, FLen);
end;

procedure TRALJSONTextWriter.ValueBoolean(AValue: boolean);
begin
  Separator;
  if AValue then
    Append('true')
  else
    Append('false');
end;

procedure TRALJSONTextWriter.ValueFloat(AValue: Extended);
var
  vText: StringRAL;
  vDouble, vBack: Double;
begin
  Separator;
  if (Frac(AValue) = 0) and (Abs(AValue) < 1E15) then
    Append(StringRAL(IntToStr(Trunc(AValue))))
  else
  begin
    { the shortest of 15 digits when it reads back the same, else all 17 }
    vDouble := AValue;
    vText := StringRAL(FloatToStrF(vDouble, ffGeneral, 15, 0, gFormat));
    if (RALParseDouble(vText, vBack) <> rdpNumber) or (vBack <> vDouble) then
      vText := StringRAL(FloatToStrF(vDouble, ffGeneral, 17, 0, gFormat));
    Append(vText);
  end;
end;

procedure TRALJSONTextWriter.ValueInteger(AValue: Int64RAL);
begin
  Separator;
  Append(StringRAL(IntToStr(AValue)));
end;

procedure TRALJSONTextWriter.ValueNull;
begin
  Separator;
  Append('null');
end;

procedure TRALJSONTextWriter.ValueRaw(const AJSON: StringRAL);
begin
  Separator;
  Append(AJSON);
end;

procedure TRALJSONTextWriter.ValueString(const AValue: StringRAL);
begin
  Separator;
  Append(RALJSONQuote(AValue));
end;

{ helpers }

/// Whether AType is TDateTime, TDate or TTime.
function IsDateType(AType: PTypeInfo): boolean;
begin
  Result := (AType = TypeInfo(TDateTime)) or (AType = TypeInfo(TDate)) or
    (AType = TypeInfo(TTime));
end;

/// Whether AType is a boolean type.
function IsBoolType(AType: PTypeInfo): boolean;
begin
  {$IFDEF FPC}
  Result := AType^.Kind = tkBool;
  {$ELSE}
  Result := (AType^.Kind = tkEnumeration) and (GetTypeData(AType)^.BaseType^ = TypeInfo(Boolean));
  {$ENDIF}
end;

/// Value of the string property AProp of AObj.
function GetText(AObj: TObject; AProp: PPropInfo): StringRAL;
begin
  {$IFDEF FPC}
  Result := UTF8Encode(GetUnicodeStrProp(AObj, AProp));
  {$ELSE}
  Result := UTF8Encode(GetStrProp(AObj, AProp));
  {$ENDIF}
end;

/// Sets the string property AProp of AObj.
procedure SetText(AObj: TObject; AProp: PPropInfo; const AValue: StringRAL);
begin
  {$IFDEF FPC}
  SetUnicodeStrProp(AObj, AProp, UTF8Decode(AValue));
  {$ELSE}
  SetStrProp(AObj, AProp, UTF8ToString(AValue));
  {$ENDIF}
end;

/// UTF-8 to the RTL's string.
function FromUTF8(const AValue: StringRAL): string;
begin
  {$IFDEF FPC}
  Result := string(UTF8Decode(AValue));
  {$ELSE}
  Result := UTF8ToString(AValue);
  {$ENDIF}
end;

/// AValue as text, in the date format of AOptions.
function DateText(AValue: TDateTime; AOptions: TRALObjectJSONOptions): StringRAL;
begin
  case AOptions.DateFormat of
    dfISO8601UTC: Result := RALDateTimeToISO8601(RALDateTimeToGMT(AValue), True);
  else
    Result := RALDateTimeToISO8601(AValue, False);
  end;
end;

{ The date AValue (Unix seconds or ISO 8601 text) holds for the member AName;
  raises ERALObjectJSON otherwise. }
function JSONDate(AValue: TRALJSONValue; const AName: StringRAL): TDateTime;
var
  vText: StringRAL;
begin
  if AValue.JsonType = rjtNumber then
  begin
    Result := RALGMTToDateTime(UnixDateDelta + RALJSONToFloat(AValue, AName) / SecsPerDay);
    Exit;
  end;
  if AValue.JsonType <> rjtString then
    raise ERALObjectJSON.CreateFmt(emObjectNotDate, [string(AName), Shown(AValue.ToJSON)]);
  vText := AValue.AsString;
  if vText = '' then
  begin
    Result := 0;
    Exit;
  end;
  if not RALTryISO8601ToDateTime(vText, Result) then
    raise ERALObjectJSON.CreateFmt(emObjectNotDate, [string(AName), Shown(vText)]);
  { RAL's ISO reader keeps a 'Z' as written: a UTC value goes back to local }
  if vText[RALHighStr(vText)] in ['Z', 'z'] then
    Result := RALGMTToDateTime(Result);
end;

{ TRALObjectJSON }

class function TRALObjectJSON.JSONName(const APropName: StringRAL;
  ANaming: TRALObjectNaming): StringRAL;
var
  vInt: IntegerRAL;
  vChar: AnsiChar;
  vPrevLower, vSep: boolean;
  vSepChar: AnsiChar;
begin
  case ANaming of
    onAsIs: Result := APropName;
    onLower: Result := StringRAL(LowerCase(string(APropName)));
    onCamel:
    begin
      Result := APropName;
      { the leading capitals lowered: ID -> id, URLPath -> urlPath }
      vInt := POSINISTR;
      while (vInt <= RALHighStr(Result)) and (Result[vInt] in ['A'..'Z']) do
      begin
        if (vInt > POSINISTR) and (vInt < RALHighStr(Result)) and
           (Result[vInt + 1] in ['a'..'z']) then
          Break;
        Result[vInt] := AnsiChar(Ord(Result[vInt]) + 32);
        Inc(vInt);
      end;
    end;
  else
    begin
      if ANaming = onSnake then
        vSepChar := '_'
      else
        vSepChar := '-';
      Result := '';
      vPrevLower := False;
      for vInt := POSINISTR to RALHighStr(APropName) do
      begin
        vChar := APropName[vInt];
        vSep := (vChar in ['A'..'Z']) and (vPrevLower or ((vInt < RALHighStr(APropName)) and
          (vInt > POSINISTR) and (APropName[vInt + 1] in ['a'..'z'])));
        if vSep and (Result <> '') and (Result[RALHighStr(Result)] <> vSepChar) then
          Result := Result + StringRAL(vSepChar);
        if vChar in ['A'..'Z'] then
          vChar := AnsiChar(Ord(vChar) + 32);
        Result := Result + StringRAL(vChar);
        vPrevLower := (APropName[vInt] in ['a'..'z', '0'..'9']);
      end;
    end;
  end;
end;

/// Writes AObj as a JSON value: object, list or dataset.
procedure WriteValueOf(AObj: TObject; AWriter: TRALJSONTextWriter;
  AOptions: TRALObjectJSONOptions; ADepth: IntegerRAL); forward;

type
  /// Names, one per field of a dataset.
  TRALFieldNames = array of StringRAL;

/// The JSON names of the fields of ADataSet under ANaming, in field order.
function FieldNames(ADataSet: TDataSet; ANaming: TRALObjectNaming): TRALFieldNames;
var
  vInt: IntegerRAL;
begin
  Result := nil;
  SetLength(Result, ADataSet.FieldCount);
  for vInt := 0 to ADataSet.FieldCount - 1 do
    Result[vInt] := TRALObjectJSON.JSONName(StringRAL(ADataSet.Fields[vInt].FieldName), ANaming);
end;

/// Writes the records of ADataSet as a JSON array.
procedure WriteDataSet(ADataSet: TDataSet; AWriter: TRALJSONTextWriter;
  AOptions: TRALObjectJSONOptions);
var
  vBook: TBookmark;
  vInt: IntegerRAL;
  vField: TField;
  vNames: TRALFieldNames;
begin
  AWriter.BeginArray;
  if ADataSet.Active then
  begin
    ADataSet.DisableControls;
    vBook := ADataSet.GetBookmark;
    try
      vNames := FieldNames(ADataSet, AOptions.Naming);
      ADataSet.First;
      while not ADataSet.Eof do
      begin
        AWriter.BeginObject;
        for vInt := 0 to ADataSet.FieldCount - 1 do
        begin
          vField := ADataSet.Fields[vInt];
          AWriter.Name(vNames[vInt]);
          if vField.IsNull then
            AWriter.ValueNull
          else
            case vField.DataType of
              ftSmallint, ftInteger, ftWord, ftLargeint, ftAutoInc:
                AWriter.ValueInteger(vField.AsLargeInt);
              ftFloat, ftCurrency, ftBCD, ftFMTBcd:
                AWriter.ValueFloat(vField.AsFloat);
              ftBoolean:
                AWriter.ValueBoolean(vField.AsBoolean);
              ftDate, ftTime, ftDateTime, ftTimeStamp:
                AWriter.ValueString(DateText(vField.AsDateTime, AOptions));
              ftBlob, ftGraphic, ftVarBytes, ftBytes:
                AWriter.ValueString(TRALBase64.Encode(vField.AsBytes));
            else
              AWriter.ValueString(UTF8Encode(vField.AsString));
            end;
        end;
        AWriter.EndObject;
        ADataSet.Next;
      end;
      ADataSet.GotoBookmark(vBook);
    finally
      ADataSet.FreeBookmark(vBook);
      ADataSet.EnableControls;
    end;
  end;
  AWriter.EndArray;
end;

/// Writes the published properties of AObj as JSON members.
procedure WriteProps(AObj: TObject; AWriter: TRALJSONTextWriter;
  AOptions: TRALObjectJSONOptions; ADepth: IntegerRAL);
var
  vProps: TRALObjectProps;
  vInt: IntegerRAL;
  vProp: PPropInfo;
  vType: PTypeInfo;
  vName: StringRAL;
  vOrd: Int64RAL;
  vChild: TObject;
  vSet: string;
  vSetList: TStringList;
  vIdx: IntegerRAL;
begin
  AWriter.BeginObject;
  vProps := RALObjectProps(AObj.ClassType);
  for vInt := 0 to vProps.Count - 1 do
  begin
    vProp := vProps.Prop[vInt];
    if (vProp^.GetProc = nil) or vProps.Ignored[vInt] then
      Continue;
    vType := RALPropType(vProp);
    if vType^.Kind in [tkMethod, tkInterface, tkArray, tkRecord, tkDynArray] then
      Continue;
    vName := vProps.Name(vInt, AOptions.Naming);
    case vType^.Kind of
      tkInteger, tkChar, tkWChar, tkEnumeration {$IFDEF FPC}, tkBool{$ENDIF}:
      begin
        vOrd := GetOrdProp(AObj, vProp);
        if AOptions.SkipDefault and (vProp^.Default <> Integer($80000000)) and
           (vOrd = vProp^.Default) then
          Continue;
        { GetOrdProp gives a Cardinal above High(Integer) as negative }
        if GetTypeData(vType)^.OrdType = otULong then
          vOrd := Cardinal(vOrd);
        AWriter.Name(vName);
        if IsBoolType(vType) then
          AWriter.ValueBoolean(vOrd <> 0)
        else if vType^.Kind = tkEnumeration then
        begin
          if AOptions.EnumAs = eaNumber then
            AWriter.ValueInteger(vOrd)
          else
            AWriter.ValueString(StringRAL(GetEnumName(vType, vOrd)));
        end
        else if vType^.Kind in [tkChar, tkWChar] then
          AWriter.ValueString(UTF8Encode(WideString(WideChar(vOrd))))
        else
          AWriter.ValueInteger(vOrd);
      end;
      tkInt64 {$IFDEF FPC}, tkQWord{$ENDIF}:
      begin
        AWriter.Name(vName);
        AWriter.ValueInteger(GetInt64Prop(AObj, vProp));
      end;
      tkFloat:
      begin
        AWriter.Name(vName);
        if IsDateType(vType) then
        begin
          if GetFloatProp(AObj, vProp) = 0 then
            AWriter.ValueNull
          else if AOptions.DateFormat = dfUnix then
            AWriter.ValueInteger(Round((RALDateTimeToGMT(GetFloatProp(AObj, vProp)) -
              UnixDateDelta) * SecsPerDay))
          else
            AWriter.ValueString(DateText(GetFloatProp(AObj, vProp), AOptions));
        end
        else
          AWriter.ValueFloat(GetFloatProp(AObj, vProp));
      end;
      tkSet:
      begin
        AWriter.Name(vName);
        AWriter.BeginArray;
        vSet := GetSetProp(AObj, vProp, False);
        vSetList := TStringList.Create;
        try
          vSetList.CommaText := vSet;
          for vIdx := 0 to vSetList.Count - 1 do
            AWriter.ValueString(StringRAL(Trim(vSetList[vIdx])));
        finally
          vSetList.Free;
        end;
        AWriter.EndArray;
      end;
      tkClass:
      begin
        vChild := GetObjectProp(AObj, vProp);
        if (vChild = nil) and AOptions.SkipNil then
          Continue;
        AWriter.Name(vName);
        if vChild = nil then
          AWriter.ValueNull
        else
          WriteValueOf(vChild, AWriter, AOptions, ADepth + 1);
      end;
      tkVariant:
      begin
        AWriter.Name(vName);
        AWriter.ValueString(StringRAL(VarToStr(GetVariantProp(AObj, vProp))));
      end;
    else
      { the string kinds }
      AWriter.Name(vName);
      AWriter.ValueString(GetText(AObj, vProp));
    end;
  end;
  AWriter.EndObject;
end;

/// Writes AObj as a JSON value: object, list or dataset.
procedure WriteValueOf(AObj: TObject; AWriter: TRALJSONTextWriter;
  AOptions: TRALObjectJSONOptions; ADepth: IntegerRAL);
var
  vConv: TRALObjectConverterClass;
  vInt: IntegerRAL;
  vStream: TStream;
  vBytes: TBytes;
  vPos: Int64RAL;
begin
  if ADepth > AOptions.MaxDepth then
  begin
    AWriter.ValueNull;
    Exit;
  end;
  vConv := RALObjectConverterOf(AObj.ClassType);
  if vConv <> nil then
    vConv.Write(AObj, AWriter, AOptions)
  else if Assigned(RALObjectWriteHook) and RALObjectWriteHook(AObj, AWriter, AOptions, ADepth) then
    Exit
  else if AObj is TCollection then
  begin
    AWriter.BeginArray;
    for vInt := 0 to TCollection(AObj).Count - 1 do
      WriteValueOf(TCollection(AObj).Items[vInt], AWriter, AOptions, ADepth + 1);
    AWriter.EndArray;
  end
  else if AObj is TStrings then
  begin
    AWriter.BeginArray;
    for vInt := 0 to TStrings(AObj).Count - 1 do
      AWriter.ValueString(UTF8Encode(TStrings(AObj)[vInt]));
    AWriter.EndArray;
  end
  else if AObj is TStream then
  begin
    vStream := TStream(AObj);
    vPos := vStream.Position;
    SetLength(vBytes, vStream.Size);
    vStream.Position := 0;
    if Length(vBytes) > 0 then
      vStream.ReadBuffer(vBytes[0], Length(vBytes));
    vStream.Position := vPos;
    AWriter.ValueString(TRALBase64.Encode(vBytes));
  end
  else if AObj is TDataSet then
    WriteDataSet(TDataSet(AObj), AWriter, AOptions)
  else if (AObj is TList) and (RALListItemClass(AObj.ClassType) <> nil) then
  begin
    AWriter.BeginArray;
    for vInt := 0 to TList(AObj).Count - 1 do
      if TList(AObj).Items[vInt] = nil then
        AWriter.ValueNull
      else
        WriteValueOf(TObject(TList(AObj).Items[vInt]), AWriter, AOptions, ADepth + 1);
    AWriter.EndArray;
  end
  else
    WriteProps(AObj, AWriter, AOptions, ADepth);
end;

class procedure TRALObjectJSON.WriteObject(AObj: TObject; AWriter: TRALJSONTextWriter;
  AOptions: TRALObjectJSONOptions; ADepth: IntegerRAL);
var
  vOwned: boolean;
begin
  vOwned := AOptions = nil;
  if vOwned then
    AOptions := TRALObjectJSONOptions.Create;
  try
    if AObj = nil then
      AWriter.ValueNull
    else
      WriteValueOf(AObj, AWriter, AOptions, ADepth);
  finally
    if vOwned then
      AOptions.Free;
  end;
end;

class function TRALObjectJSON.ToText(AObj: TObject; AOptions: TRALObjectJSONOptions): StringRAL;
var
  vWriter: TRALJSONTextWriter;
begin
  vWriter := TRALJSONTextWriter.Create;
  try
    WriteObject(AObj, vWriter, AOptions);
    Result := vWriter.Text;
  finally
    vWriter.Free;
  end;
end;

class function TRALObjectJSON.ToJSON(AObj: TObject; AOptions: TRALObjectJSONOptions): TRALJSONValue;
begin
  Result := TRALJSON.ParseJSON(ToText(AObj, AOptions));
end;

{ reading }

/// Reads AValue into AObj: object, list or dataset.
procedure ReadInto(AValue: TRALJSONValue; AObj: TObject; AOptions: TRALObjectJSONOptions;
  ADepth: IntegerRAL); forward;

/// A new object of AClass, created as RALCreateObject does.
function NewItem(AClass: TClass): TObject;
begin
  Result := RALCreateObject(AClass);
end;

/// Reads the JSON array AValue into ADataSet.
procedure ReadDataSet(AValue: TRALJSONValue; ADataSet: TDataSet;
  AOptions: TRALObjectJSONOptions);
var
  vInt, vMember, vIdx, vHint, vStep: IntegerRAL;
  vRow: TRALJSONObject;
  vField: TField;
  vItem: TRALJSONValue;
  vName: StringRAL;
  vNames, vDeclared: TRALFieldNames;
begin
  if not (AValue is TRALJSONArray) then
    raise ERALObjectJSON.Create(emObjectNeedsArray);
  if not ADataSet.Active then
    ADataSet.Open;
  { the names of the fields once, and each member looked up from where the
    last one was found: rows usually keep the order of the fields }
  vNames := FieldNames(ADataSet, AOptions.Naming);
  SetLength(vDeclared, ADataSet.FieldCount);
  for vIdx := 0 to ADataSet.FieldCount - 1 do
    vDeclared[vIdx] := StringRAL(ADataSet.Fields[vIdx].FieldName);
  vHint := 0;
  for vInt := 0 to TRALJSONArray(AValue).Count - 1 do
  begin
    if not (TRALJSONArray(AValue).Get(vInt) is TRALJSONObject) then
      Continue;
    vRow := TRALJSONObject(TRALJSONArray(AValue).Get(vInt));
    ADataSet.Append;
    try
      for vMember := 0 to vRow.Count - 1 do
      begin
        vName := vRow.GetName(vMember);
        vField := nil;
        for vStep := 0 to High(vNames) do
        begin
          vIdx := (vHint + vStep) mod Length(vNames);
          if (vNames[vIdx] = vName) or RALSameName(vDeclared[vIdx], vName) then
          begin
            vField := ADataSet.Fields[vIdx];
            vHint := vIdx + 1;
            Break;
          end;
        end;
        if vField = nil then
          Continue;
        vItem := vRow.Get(vMember);
        if vItem.IsNull then
          vField.Clear
        else
          case vField.DataType of
            ftSmallint:
              vField.AsInteger := RALJSONToOrdinal(vItem, TypeInfo(SmallInt), vName);
            ftWord:
              vField.AsInteger := RALJSONToOrdinal(vItem, TypeInfo(Word), vName);
            ftInteger, ftAutoInc:
              vField.AsInteger := RALJSONToOrdinal(vItem, TypeInfo(Integer), vName);
            ftLargeint:
              vField.AsLargeInt := RALJSONToOrdinal(vItem, TypeInfo(Int64), vName);
            ftFloat, ftCurrency, ftBCD, ftFMTBcd:
              vField.AsFloat := RALJSONToFloat(vItem, vName);
            ftBoolean:
              vField.AsBoolean := vItem.AsBoolean;
            ftDate, ftTime, ftDateTime, ftTimeStamp:
              vField.AsDateTime := JSONDate(vItem, vName);
            ftBlob, ftGraphic, ftVarBytes, ftBytes:
              vField.AsBytes := TRALBase64.DecodeAsBytes(vItem.AsString);
          else
            vField.AsString := FromUTF8(vItem.AsString);
          end;
      end;
      ADataSet.Post;
    except
      // a value refused (or a Post that fails) leaves no half row in insert mode
      ADataSet.Cancel;
      raise;
    end;
  end;
end;

/// Reads the JSON array AValue into the list AObj.
procedure ReadList(AValue: TRALJSONValue; AObj: TObject; AOptions: TRALObjectJSONOptions;
  ADepth: IntegerRAL);
var
  vInt: IntegerRAL;
  vArr: TRALJSONArray;
  vItem: TObject;
  vClass: TClass;
  vBytes: TBytes;
begin
  if AObj is TStream then
  begin
    vBytes := TRALBase64.DecodeAsBytes(AValue.AsString);
    TStream(AObj).Size := 0;
    if Length(vBytes) > 0 then
      TStream(AObj).WriteBuffer(vBytes[0], Length(vBytes));
    TStream(AObj).Position := 0;
    Exit;
  end;
  if AObj is TDataSet then
  begin
    ReadDataSet(AValue, TDataSet(AObj), AOptions);
    Exit;
  end;
  if not (AValue is TRALJSONArray) then
    raise ERALObjectJSON.Create(emObjectNeedsArray);
  vArr := TRALJSONArray(AValue);
  if AObj is TCollection then
  begin
    TCollection(AObj).BeginUpdate;
    try
      TCollection(AObj).Clear;
      for vInt := 0 to vArr.Count - 1 do
        ReadInto(vArr.Get(vInt), TCollection(AObj).Add, AOptions, ADepth + 1);
    finally
      TCollection(AObj).EndUpdate;
    end;
  end
  else if AObj is TStrings then
  begin
    TStrings(AObj).BeginUpdate;
    try
      TStrings(AObj).Clear;
      for vInt := 0 to vArr.Count - 1 do
        TStrings(AObj).Add(FromUTF8(vArr.Get(vInt).AsString));
    finally
      TStrings(AObj).EndUpdate;
    end;
  end
  else if AObj is TList then
  begin
    vClass := RALListItemClass(AObj.ClassType);
    if vClass = nil then
      raise ERALObjectJSON.CreateFmt('%s: list class not registered', [AObj.ClassName]);
    TList(AObj).Clear;
    for vInt := 0 to vArr.Count - 1 do
    begin
      if vArr.Get(vInt).IsNull then
      begin
        TList(AObj).Add(nil);
        Continue;
      end;
      vItem := NewItem(vClass);
      try
        ReadInto(vArr.Get(vInt), vItem, AOptions, ADepth + 1);
      except
        vItem.Free;
        raise;
      end;
      TList(AObj).Add(vItem);
    end;
  end;
end;

/// Whether AProp is written straight to a field, with no setter method.
function WritesField(AProp: PPropInfo): boolean;
begin
  {$IFDEF FPC}
  Result := ((AProp^.PropProcs shr 2) and 3) = ptField;
  {$ELSE}
  Result := (NativeUInt(AProp^.SetProc) shr (SizeOf(Pointer) * 8 - 8)) = $FF;
  {$ENDIF}
end;

{ The set of AType that the JSON array or comma text AValue names; raises
  ERALObjectJSON naming the member AName when an element is not one. }
function SetOf(AValue: TRALJSONValue; AType: PTypeInfo; const AName: StringRAL): Integer;
var
  vSet: string;
  vIdx: IntegerRAL;
begin
  vSet := '';
  if AValue is TRALJSONArray then
    for vIdx := 0 to TRALJSONArray(AValue).Count - 1 do
    begin
      if vSet <> '' then
        vSet := vSet + ',';
      vSet := vSet + string(TRALJSONArray(AValue).Get(vIdx).AsString);
    end
  else
    vSet := string(AValue.AsString);
  try
    Result := StringToSet(AType, vSet);
  except
    raise ERALObjectJSON.CreateFmt(emObjectNotSet, [string(AName), Shown(StringRAL(vSet))]);
  end;
end;

{ Reads AValue into the object property AProp of AObj. An object it holds is
  filled in place, writable or not; else a new one is filled, handed to the
  setter and freed when the property did not keep it (a setter that copies
  with Assign). A null with naClear writes nil, and the object it replaced is
  freed only when nil went straight to a field and it is not a component with
  an owner (a reference to someone else's): a setter decides what becomes of
  the object it replaces. }
procedure ReadObjectProp(AValue: TRALJSONValue; AObj: TObject; AProp: PPropInfo;
  AOptions: TRALObjectJSONOptions; ADepth: IntegerRAL);
var
  vChild: TObject;
begin
  vChild := GetObjectProp(AObj, AProp);
  if AValue.IsNull then
  begin
    if (AOptions.NullAs = naClear) and (AProp^.SetProc <> nil) and (vChild <> nil) then
    begin
      SetObjectProp(AObj, AProp, nil);
      if WritesField(AProp) and (GetObjectProp(AObj, AProp) <> vChild) and
        not ((vChild is TComponent) and (TComponent(vChild).Owner <> nil)) then
        vChild.Free;
    end;
    Exit;
  end;
  if vChild <> nil then
  begin
    ReadInto(AValue, vChild, AOptions, ADepth + 1);
    Exit;
  end;
  if AProp^.SetProc = nil then
    Exit;
  vChild := NewItem(GetTypeData(RALPropType(AProp))^.ClassType);
  try
    ReadInto(AValue, vChild, AOptions, ADepth + 1);
    SetObjectProp(AObj, AProp, vChild);
  except
    if GetObjectProp(AObj, AProp) <> vChild then
      vChild.Free;
    raise;
  end;
  if GetObjectProp(AObj, AProp) <> vChild then
    vChild.Free;
end;

{ Reads the members of AValue into the published properties of AObj. Each
  value is converted before its setter runs: one that does not fit raises
  ERALObjectJSON naming the member, and what a setter raises goes up as it is. }
procedure ReadProps(AValue: TRALJSONObject; AObj: TObject; AOptions: TRALObjectJSONOptions;
  ADepth: IntegerRAL);
var
  vProps: TRALObjectProps;
  vMember, vIdx, vHint: IntegerRAL;
  vProp: PPropInfo;
  vType: PTypeInfo;
  vItem: TRALJSONValue;
  vName, vText: StringRAL;
  vChars: UnicodeString;
begin
  vProps := RALObjectProps(AObj.ClassType);
  vHint := 0;
  for vMember := 0 to AValue.Count - 1 do
  begin
    vName := AValue.GetName(vMember);
    vIdx := vProps.Find(vName, AOptions.Naming, vHint);
    if vIdx < 0 then
    begin
      if not AOptions.IgnoreUnknown then
        raise ERALObjectJSON.CreateFmt(emObjectUnknownMember, [Shown(vName)]);
      Continue;
    end;
    vProp := vProps.Prop[vIdx];
    vItem := AValue.Get(vMember);
    vType := RALPropType(vProp);
    if vType^.Kind = tkClass then
    begin
      ReadObjectProp(vItem, AObj, vProp, AOptions, ADepth);
      Continue;
    end;
    if vProp^.SetProc = nil then
      Continue;
    if vItem.IsNull then
    begin
      if AOptions.NullAs = naClear then
        case vType^.Kind of
          tkInteger, tkChar, tkWChar, tkEnumeration, tkSet {$IFDEF FPC}, tkBool{$ENDIF}:
            SetOrdProp(AObj, vProp, 0);
          tkInt64 {$IFDEF FPC}, tkQWord{$ENDIF}: SetInt64Prop(AObj, vProp, 0);
          tkFloat: SetFloatProp(AObj, vProp, 0);
          tkVariant: SetVariantProp(AObj, vProp, Null);
        else
          SetText(AObj, vProp, '');
        end;
      Continue;
    end;

    case vType^.Kind of
      tkInteger, tkInt64 {$IFDEF FPC}, tkQWord{$ENDIF}:
        if vType^.Kind = tkInteger then
          SetOrdProp(AObj, vProp, RALJSONToOrdinal(vItem, vType, vName))
        else
          SetInt64Prop(AObj, vProp, RALJSONToOrdinal(vItem, vType, vName));
      tkChar, tkWChar:
      begin
        { one character that fits the type (an AnsiChar up to #255, a
          WideChar one UTF-16 unit), never cut to its first unit or low byte }
        vText := vItem.AsString;
        vChars := UnicodeString(vText);
        if vChars = '' then
          SetOrdProp(AObj, vProp, 0)
        else if Length(vChars) > 1 then
          raise ERALObjectJSON.CreateFmt(emObjectNotChar, [string(vName), Shown(vText)])
        else if (vType^.Kind = tkChar) and (Ord(vChars[1]) > 255) then
          raise ERALObjectJSON.CreateFmt(emObjectOutOfRange, [string(vName), Shown(vText),
            '#0', '#255'])
        else
          SetOrdProp(AObj, vProp, Ord(vChars[1]));
      end;
      tkEnumeration {$IFDEF FPC}, tkBool{$ENDIF}:
        if not IsBoolType(vType) then
          SetOrdProp(AObj, vProp, RALJSONToOrdinal(vItem, vType, vName))
        else if vItem.JsonType = rjtBoolean then
          SetOrdProp(AObj, vProp, Ord(vItem.AsBoolean))
        else
          SetOrdProp(AObj, vProp, Ord(SameText(string(vItem.AsString), 'true') or
            (vItem.AsString = '1')));
      tkFloat:
        if IsDateType(vType) then
          SetFloatProp(AObj, vProp, JSONDate(vItem, vName))
        else
          SetFloatProp(AObj, vProp, RALJSONToFloat(vItem, vName));
      tkSet:
        SetOrdProp(AObj, vProp, SetOf(vItem, vType, vName));
      tkVariant:
        SetVariantProp(AObj, vProp, vItem.AsValue);
    else
      if vItem.JsonType in [rjtObject, rjtArray] then
        SetText(AObj, vProp, vItem.ToJson)
      else
        SetText(AObj, vProp, vItem.AsString);
    end;
  end;
end;

/// Reads AValue into AObj: object, list or dataset.
procedure ReadInto(AValue: TRALJSONValue; AObj: TObject; AOptions: TRALObjectJSONOptions;
  ADepth: IntegerRAL);
var
  vConv: TRALObjectConverterClass;
begin
  if ADepth > AOptions.MaxDepth then
    raise ERALObjectJSON.Create('JSON nested deeper than MaxDepth');
  vConv := RALObjectConverterOf(AObj.ClassType);
  if vConv <> nil then
    vConv.Read(AValue, AObj, AOptions)
  else if Assigned(RALObjectReadHook) and RALObjectReadHook(AValue, AObj, AOptions, ADepth) then
    Exit
  else if (AObj is TCollection) or (AObj is TStrings) or (AObj is TStream) or
          (AObj is TDataSet) or ((AObj is TList) and (RALListItemClass(AObj.ClassType) <> nil)) then
    ReadList(AValue, AObj, AOptions, ADepth)
  else if AValue is TRALJSONObject then
    ReadProps(TRALJSONObject(AValue), AObj, AOptions, ADepth)
  else
    raise ERALObjectJSON.Create(emObjectNeedsObject);
end;

class procedure TRALObjectJSON.FromJSON(AJSON: TRALJSONValue; AObj: TObject;
  AOptions: TRALObjectJSONOptions);
var
  vOwned: boolean;
begin
  vOwned := AOptions = nil;
  if vOwned then
    AOptions := TRALObjectJSONOptions.Create;
  try
    ReadInto(AJSON, AObj, AOptions, 0);
  finally
    if vOwned then
      AOptions.Free;
  end;
end;

class procedure TRALObjectJSON.FromText(const AText: StringRAL; AObj: TObject;
  AOptions: TRALObjectJSONOptions);
var
  vJSON: TRALJSONValue;
begin
  try
    vJSON := TRALJSON.ParseJSON(AText);
  except
    on E: Exception do
      raise ERALObjectJSON.Create('Not JSON: ' + E.Message);
  end;
  if vJSON = nil then
    raise ERALObjectJSON.Create('Not JSON');
  try
    FromJSON(vJSON, AObj, AOptions);
  finally
    vJSON.Free;
  end;
end;

initialization
  gNames := TStringList.Create;
  gConverters := TStringList.Create;
  gLists := TStringList.Create;
  gClasses := TStringList.Create;
  gClasses.Sorted := True;
  gFormat := {$IFDEF FPC}DefaultFormatSettings{$ELSE}FormatSettings{$ENDIF};
  gFormat.DecimalSeparator := '.';
  gFormat.ThousandSeparator := #0;
  gProps := TRALClassCache.Create(BuildProps);

finalization
  FreeAndNil(gProps);
  FreeAndNil(gNames);
  FreeAndNil(gConverters);
  FreeAndNil(gLists);
  FreeAndNil(gClasses);

end.
