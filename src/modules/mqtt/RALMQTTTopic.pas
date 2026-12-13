{ Topic Names and Topic Filters: validation, matching (section 4.7 of both
  standards), shared subscriptions ($share/), and the topic tree the broker
  uses to find the subscribers of a message without walking every
  subscription. }
unit RALMQTTTopic;

{$I ..\..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE OBJFPC}{$H+}
{$ENDIF}
{$IFDEF DELPHIXE3UP}
  {$ZEROBASEDSTRINGS OFF}
{$ENDIF}

interface

uses
  Classes, SysUtils,
  RALTypes, RALMQTTTypes;

type
  /// The levels of a topic, split at '/'.
  TRALMQTTLevels = array of StringRAL;

  TRALMQTTTopicNode = class;
  /// Levels of the topic tree.
  TRALMQTTTopicNodes = array of TRALMQTTTopicNode;

  { One level of the topic tree: the items filed under a text that ends here,
    and the next levels - by name in a hash table, the '+' and '#' wildcards
    apart }
  TRALMQTTTopicNode = class
  private
    { Child levels: a table of 2^n chains (FNextSibling), keyed by FKey; nil
      until the first child }
    FChildren: TRALMQTTTopicNodes;
    /// Children in FChildren.
    FChildCount: IntegerRAL;
    /// Child of the # wildcard.
    FHash: TRALMQTTTopicNode;
    /// Items that end at this level; nil until the first.
    FItems: TList;
    /// RALKeyedHash of FName.
    FKey: Cardinal;
    /// Name of the level.
    FName: StringRAL;
    /// Next child of the same chain of the parent's table.
    FNextSibling: TRALMQTTTopicNode;
    /// Level above; nil for the root.
    FParent: TRALMQTTTopicNode;
    /// Child of the + wildcard.
    FPlus: TRALMQTTTopicNode;

    /// Files AChild in the table (one of a name only).
    procedure AddChild(AChild: TRALMQTTTopicNode);
    /// The child named AName (whose RALKeyedHash is AKey), or nil.
    function FindChild(const AName: StringRAL; AKey: Cardinal): TRALMQTTTopicNode;
    /// No item and no child: the node may go.
    function IsEmpty: boolean;
    /// Takes AChild out of the table.
    procedure RemoveChild(AChild: TRALMQTTTopicNode);
  public
    /// A level AName below AParent.
    constructor Create(AParent: TRALMQTTTopicNode; const AName: StringRAL);
    /// Frees its own lists only: the tree frees the levels, without recursion.
    destructor Destroy; override;
  end;

  { Items filed by the levels of a text: the subscriptions of a broker by their
    filters (Match finds the ones matching a Topic Name), or the retained
    messages by their topics (MatchNames finds the ones a filter matches).
    Add and Remove take any pointer as the item. Every walk is a loop over an
    explicit stack, never a recursion, so a text of 32 768 levels costs memory,
    not the thread's stack. Not thread-safe: the broker holds its own lock
    around it }
  TRALMQTTTopicTree = class
  private
    FCount: IntegerRAL;
    /// Root of the tree.
    FRoot: TRALMQTTTopicNode;

    /// Node of AFilter; ACreate makes the missing levels.
    function FindNode(const AFilter: StringRAL; ACreate: boolean): TRALMQTTTopicNode;
    /// Frees ANode and the empty levels above it.
    procedure Prune(ANode: TRALMQTTTopicNode);
  public
    constructor Create;
    destructor Destroy; override;

    /// Files AItem under AFilter (already validated).
    procedure Add(const AFilter: StringRAL; AItem: Pointer);
    /// Adds every item filed to AList.
    procedure All(AList: TList);
    /// Removes everything.
    procedure Clear;
    /// The first item filed under exactly AName, or nil.
    function First(const AName: StringRAL): Pointer;
    { Adds to AList every item whose filter matches ATopic (a Topic Name), the
      '$' rule included; an item filed under several matching filters comes
      once per filter }
    procedure Match(const ATopic: StringRAL; AList: TList);
    { For a tree of Topic Names: adds to AList every item filed under a name
      AFilter (a Topic Filter) matches, the '$' rule included }
    procedure MatchNames(const AFilter: StringRAL; AList: TList);
    /// Takes AItem out of AFilter; False when it was not there.
    function Remove(const AFilter: StringRAL; AItem: Pointer): boolean;

    /// Items filed.
    property Count: IntegerRAL read FCount;
  end;

{ True when AName can be a Topic Name: 1 to 65 535 bytes of valid UTF-8, no
  wildcard [MQTT-4.7.0-1], [MQTT-4.7.3-1] }
function RALMQTTValidTopicName(const AName: StringRAL): boolean;
{ True when AFilter can be a Topic Filter: '#' only as the last level and
  alone in it, '+' alone in its level [MQTT-4.7.1-1], [MQTT-4.7.1-2]; a
  shared one ($share/name/filter) needs a name without '/', '+' or '#' and a
  filter after it [MQTT-4.8.2-1], [MQTT-4.8.2-2] }
function RALMQTTValidTopicFilter(const AFilter: StringRAL): boolean;
{ True when AFilter matches ATopic. A topic starting with '$' is not matched
  by a filter starting with a wildcard [MQTT-4.7.2-1]. Comparison is byte by
  byte, no normalisation [MQTT-4.7.3-4] }
function RALMQTTTopicMatches(const AFilter, ATopic: StringRAL): boolean;
{ Splits a shared subscription filter: True for '$share/AShareName/AFilter',
  False (and AFilter is the whole text) for any other }
function RALMQTTSplitShared(const AText: StringRAL; out AShareName,
  AFilter: StringRAL): boolean;
/// True when AFilter has '+' or '#'.
function RALMQTTHasWildcard(const AFilter: StringRAL): boolean;
/// The levels of a topic or filter ('a//b' is three, the middle one empty).
procedure RALMQTTSplitLevels(const AText: StringRAL; var ALevels: TRALMQTTLevels;
  out ACount: IntegerRAL);
/// Levels of a topic or filter: its '/' plus one.
function RALMQTTTopicLevels(const AText: StringRAL): IntegerRAL;

implementation

uses
  RALTools;

const
  /// Prefix of a shared subscription.
  cShare: StringRAL = '$share/';

function RALMQTTHasWildcard(const AFilter: StringRAL): boolean;
var
  vInt: IntegerRAL;
begin
  Result := False;
  for vInt := 1 to Length(AFilter) do
    if (AFilter[vInt] = '+') or (AFilter[vInt] = '#') then
    begin
      Result := True;
      Exit;
    end;
end;

function RALMQTTValidTopicName(const AName: StringRAL): boolean;
begin
  Result := (AName <> '') and (Length(AName) <= 65535) and
            (not RALMQTTHasWildcard(AName)) and RALMQTTValidString(AName);
end;

/// Whether AFilter is a valid filter without the $share prefix.
function ValidPlainFilter(const AFilter: StringRAL): boolean;
var
  vInt, vLen: IntegerRAL;
  vChar: AnsiChar;
  vLevelStart: boolean;
begin
  Result := False;
  vLen := Length(AFilter);
  if (vLen = 0) or (vLen > 65535) then
    Exit;
  vLevelStart := True;
  for vInt := 1 to vLen do
  begin
    vChar := AnsiChar(AFilter[vInt]);
    if vChar = '#' then
    begin
      // alone in its level, and that level is the last one
      if (not vLevelStart) or (vInt <> vLen) then
        Exit;
    end
    else if vChar = '+' then
    begin
      if (not vLevelStart) or ((vInt < vLen) and (AFilter[vInt + 1] <> '/')) then
        Exit;
    end;
    vLevelStart := vChar = '/';
  end;
  Result := RALMQTTValidString(AFilter);
end;

function RALMQTTSplitShared(const AText: StringRAL; out AShareName,
  AFilter: StringRAL): boolean;
var
  vRest: StringRAL;
  vPos: IntegerRAL;
begin
  Result := False;
  AShareName := '';
  AFilter := AText;
  if Copy(AText, 1, Length(cShare)) <> cShare then
    Exit;
  vRest := Copy(AText, Length(cShare) + 1, MaxInt);
  vPos := Pos(StringRAL('/'), vRest);
  if vPos <= 0 then
  begin
    // '$share/name' with no filter: the name, and an empty filter
    AShareName := vRest;
    AFilter := '';
    Result := True;
    Exit;
  end;
  AShareName := Copy(vRest, 1, vPos - 1);
  AFilter := Copy(vRest, vPos + 1, MaxInt);
  Result := True;
end;

function RALMQTTValidTopicFilter(const AFilter: StringRAL): boolean;
var
  vShare, vFilter: StringRAL;
begin
  if RALMQTTSplitShared(AFilter, vShare, vFilter) then
    Result := (vShare <> '') and (Pos(StringRAL('+'), vShare) = 0) and
              (Pos(StringRAL('#'), vShare) = 0) and ValidPlainFilter(vFilter) and
              RALMQTTValidString(vShare)
  else
    Result := ValidPlainFilter(AFilter);
end;

procedure RALMQTTSplitLevels(const AText: StringRAL; var ALevels: TRALMQTTLevels;
  out ACount: IntegerRAL);
var
  vStart, vEnd, vLen: IntegerRAL;
begin
  ACount := 0;
  vLen := Length(AText);
  vStart := 1;
  repeat
    vEnd := vStart;
    while (vEnd <= vLen) and (AText[vEnd] <> '/') do
      Inc(vEnd);
    if ACount = Length(ALevels) then
      SetLength(ALevels, ACount * 2 + 8);
    ALevels[ACount] := Copy(AText, vStart, vEnd - vStart);
    Inc(ACount);
    vStart := vEnd + 1;
  until vEnd > vLen;
end;

function RALMQTTTopicLevels(const AText: StringRAL): IntegerRAL;
var
  vInt: IntegerRAL;
begin
  Result := 1;
  for vInt := 1 to Length(AText) do
    if AText[vInt] = '/' then
      Inc(Result);
end;

function RALMQTTTopicMatches(const AFilter, ATopic: StringRAL): boolean;
var
  vFilter, vTopic: TRALMQTTLevels;
  vFCount, vTCount, vInt: IntegerRAL;
begin
  Result := False;
  if (AFilter = '') or (ATopic = '') then
    Exit;
  // the '$' rule: $SYS/... is not reached by '#' or '+/...'
  if (ATopic[1] = '$') and ((AFilter[1] = '#') or (AFilter[1] = '+')) then
    Exit;
  RALMQTTSplitLevels(AFilter, vFilter, vFCount);
  RALMQTTSplitLevels(ATopic, vTopic, vTCount);
  for vInt := 0 to vFCount - 1 do
  begin
    // '#' takes this level and everything below it, the parent level too
    if vFilter[vInt] = '#' then
    begin
      Result := True;
      Exit;
    end;
    if vInt >= vTCount then
      Exit;
    if (vFilter[vInt] <> '+') and (vFilter[vInt] <> vTopic[vInt]) then
      Exit;
  end;
  Result := vFCount = vTCount;
end;

{ TRALMQTTTopicNode }

constructor TRALMQTTTopicNode.Create(AParent: TRALMQTTTopicNode; const AName: StringRAL);
begin
  inherited Create;
  FParent := AParent;
  FName := AName;
  FKey := RALKeyedHash(AName, False);
end;

destructor TRALMQTTTopicNode.Destroy;
begin
  FreeAndNil(FItems);
  inherited Destroy;
end;

procedure TRALMQTTTopicNode.AddChild(AChild: TRALMQTTTopicNode);
var
  vOld: TRALMQTTTopicNodes;
  vInt, vSlot: IntegerRAL;
  vNode, vNext: TRALMQTTTopicNode;
begin
  // the table doubles when it holds as many children as chains
  if FChildCount >= Length(FChildren) then
  begin
    vOld := FChildren;
    FChildren := nil;
    SetLength(FChildren, Length(vOld) * 2 + 4 * Ord(vOld = nil));
    for vInt := 0 to High(vOld) do
    begin
      vNode := vOld[vInt];
      while vNode <> nil do
      begin
        vNext := vNode.FNextSibling;
        vSlot := vNode.FKey and Cardinal(High(FChildren));
        vNode.FNextSibling := FChildren[vSlot];
        FChildren[vSlot] := vNode;
        vNode := vNext;
      end;
    end;
  end;
  vSlot := AChild.FKey and Cardinal(High(FChildren));
  AChild.FNextSibling := FChildren[vSlot];
  FChildren[vSlot] := AChild;
  Inc(FChildCount);
end;

function TRALMQTTTopicNode.FindChild(const AName: StringRAL; AKey: Cardinal): TRALMQTTTopicNode;
begin
  Result := nil;
  if FChildren = nil then
    Exit;
  Result := FChildren[AKey and Cardinal(High(FChildren))];
  // byte by byte, no normalisation [MQTT-4.7.3-4]
  while (Result <> nil) and ((Result.FKey <> AKey) or (Result.FName <> AName)) do
    Result := Result.FNextSibling;
end;

function TRALMQTTTopicNode.IsEmpty: boolean;
begin
  Result := ((FItems = nil) or (FItems.Count = 0)) and (FPlus = nil) and (FHash = nil) and
            (FChildCount = 0);
end;

procedure TRALMQTTTopicNode.RemoveChild(AChild: TRALMQTTTopicNode);
var
  vSlot: IntegerRAL;
  vNode: TRALMQTTTopicNode;
begin
  if FChildren = nil then
    Exit;
  vSlot := AChild.FKey and Cardinal(High(FChildren));
  if FChildren[vSlot] = AChild then
    FChildren[vSlot] := AChild.FNextSibling
  else
  begin
    vNode := FChildren[vSlot];
    while (vNode <> nil) and (vNode.FNextSibling <> AChild) do
      vNode := vNode.FNextSibling;
    if vNode = nil then
      Exit;
    vNode.FNextSibling := AChild.FNextSibling;
  end;
  AChild.FNextSibling := nil;
  Dec(FChildCount);
  if FChildCount = 0 then
    FChildren := nil;
end;

{ TRALMQTTTopicTree }

type
  { A stack of the walks of the tree: nodes with the level each is at (-1:
    every item below it) }
  TRALMQTTTopicStack = record
    Count: IntegerRAL;
    Levels: array of IntegerRAL;
    Nodes: TRALMQTTTopicNodes;
  end;

/// Pushes ANode at ALevel on AStack.
procedure PushNode(var AStack: TRALMQTTTopicStack; ANode: TRALMQTTTopicNode; ALevel: IntegerRAL);
begin
  if AStack.Count = Length(AStack.Nodes) then
  begin
    SetLength(AStack.Nodes, AStack.Count * 2 + 16);
    SetLength(AStack.Levels, AStack.Count * 2 + 16);
  end;
  AStack.Nodes[AStack.Count] := ANode;
  AStack.Levels[AStack.Count] := ALevel;
  Inc(AStack.Count);
end;

/// Pushes every child of ANode at ALevel; ASkipDollar leaves out the '$' names.
procedure PushChildren(var AStack: TRALMQTTTopicStack; ANode: TRALMQTTTopicNode;
  ALevel: IntegerRAL; ASkipDollar: boolean);
var
  vInt: IntegerRAL;
  vChild: TRALMQTTTopicNode;
begin
  for vInt := 0 to High(ANode.FChildren) do
  begin
    vChild := ANode.FChildren[vInt];
    while vChild <> nil do
    begin
      if not (ASkipDollar and (vChild.FName <> '') and (vChild.FName[1] = '$')) then
        PushNode(AStack, vChild, ALevel);
      vChild := vChild.FNextSibling;
    end;
  end;
end;

/// Adds the items of ANode to AList.
procedure AddItems(ANode: TRALMQTTTopicNode; AList: TList);
var
  vInt: IntegerRAL;
begin
  if ANode.FItems <> nil then
    for vInt := 0 to ANode.FItems.Count - 1 do
      AList.Add(ANode.FItems[vInt]);
end;

/// Frees ANode and every level below it, without recursion.
procedure FreeNodes(ANode: TRALMQTTTopicNode);
var
  vStack: TRALMQTTTopicStack;
begin
  vStack.Count := 0;
  PushNode(vStack, ANode, 0);
  while vStack.Count > 0 do
  begin
    Dec(vStack.Count);
    ANode := vStack.Nodes[vStack.Count];
    PushChildren(vStack, ANode, 0, False);
    if ANode.FPlus <> nil then
      PushNode(vStack, ANode.FPlus, 0);
    if ANode.FHash <> nil then
      PushNode(vStack, ANode.FHash, 0);
    ANode.Free;
  end;
end;

constructor TRALMQTTTopicTree.Create;
begin
  inherited Create;
  FRoot := TRALMQTTTopicNode.Create(nil, '');
end;

destructor TRALMQTTTopicTree.Destroy;
begin
  if FRoot <> nil then
    FreeNodes(FRoot);
  FRoot := nil;
  inherited Destroy;
end;

procedure TRALMQTTTopicTree.Add(const AFilter: StringRAL; AItem: Pointer);
var
  vNode: TRALMQTTTopicNode;
begin
  vNode := FindNode(AFilter, True);
  if vNode.FItems = nil then
    vNode.FItems := TList.Create;
  vNode.FItems.Add(AItem);
  Inc(FCount);
end;

procedure TRALMQTTTopicTree.All(AList: TList);
var
  vStack: TRALMQTTTopicStack;
  vNode: TRALMQTTTopicNode;
begin
  vStack.Count := 0;
  PushNode(vStack, FRoot, 0);
  while vStack.Count > 0 do
  begin
    Dec(vStack.Count);
    vNode := vStack.Nodes[vStack.Count];
    AddItems(vNode, AList);
    PushChildren(vStack, vNode, 0, False);
    if vNode.FPlus <> nil then
      PushNode(vStack, vNode.FPlus, 0);
    if vNode.FHash <> nil then
      PushNode(vStack, vNode.FHash, 0);
  end;
end;

procedure TRALMQTTTopicTree.Clear;
begin
  FreeNodes(FRoot);
  FRoot := TRALMQTTTopicNode.Create(nil, '');
  FCount := 0;
end;

function TRALMQTTTopicTree.First(const AName: StringRAL): Pointer;
var
  vNode: TRALMQTTTopicNode;
begin
  Result := nil;
  if AName = '' then
    Exit;
  vNode := FindNode(AName, False);
  if (vNode <> nil) and (vNode.FItems <> nil) and (vNode.FItems.Count > 0) then
    Result := vNode.FItems[0];
end;

function TRALMQTTTopicTree.FindNode(const AFilter: StringRAL;
  ACreate: boolean): TRALMQTTTopicNode;
var
  vStart, vEnd, vLen: IntegerRAL;
  vLevel: StringRAL;
  vNext: TRALMQTTTopicNode;
begin
  Result := FRoot;
  vLen := Length(AFilter);
  vStart := 1;
  while Result <> nil do
  begin
    vEnd := vStart;
    while (vEnd <= vLen) and (AFilter[vEnd] <> '/') do
      Inc(vEnd);
    vLevel := Copy(AFilter, vStart, vEnd - vStart);

    if vLevel = '+' then
    begin
      vNext := Result.FPlus;
      if (vNext = nil) and ACreate then
      begin
        vNext := TRALMQTTTopicNode.Create(Result, vLevel);
        Result.FPlus := vNext;
      end;
    end
    else if vLevel = '#' then
    begin
      vNext := Result.FHash;
      if (vNext = nil) and ACreate then
      begin
        vNext := TRALMQTTTopicNode.Create(Result, vLevel);
        Result.FHash := vNext;
      end;
    end
    else
    begin
      vNext := Result.FindChild(vLevel, RALKeyedHash(vLevel, False));
      if (vNext = nil) and ACreate then
      begin
        vNext := TRALMQTTTopicNode.Create(Result, vLevel);
        Result.AddChild(vNext);
      end;
    end;
    Result := vNext;
    if vEnd > vLen then
      Break;
    vStart := vEnd + 1;
  end;
end;

procedure TRALMQTTTopicTree.Match(const ATopic: StringRAL; AList: TList);
var
  vLevels: TRALMQTTLevels;
  vKeys: array of Cardinal;
  vCount, vLevel, vInt: IntegerRAL;
  vStack: TRALMQTTTopicStack;
  vNode, vChild: TRALMQTTTopicNode;
  vDollar: boolean;
begin
  if ATopic = '' then
    Exit;
  RALMQTTSplitLevels(ATopic, vLevels, vCount);
  SetLength(vKeys, vCount);
  for vInt := 0 to vCount - 1 do
    vKeys[vInt] := RALKeyedHash(vLevels[vInt], False);
  // the '$' rule: $SYS/... is not reached by '#' or '+' at the root
  vDollar := (vLevels[0] <> '') and (vLevels[0][1] = '$');
  vStack.Count := 0;
  PushNode(vStack, FRoot, 0);
  while vStack.Count > 0 do
  begin
    Dec(vStack.Count);
    vNode := vStack.Nodes[vStack.Count];
    vLevel := vStack.Levels[vStack.Count];
    // '#' here matches this level and all below
    if (vNode.FHash <> nil) and not ((vLevel = 0) and vDollar) then
      AddItems(vNode.FHash, AList);
    if vLevel = vCount then
    begin
      AddItems(vNode, AList);
      Continue;
    end;
    // the exact child below the '+' one, so '+' is walked first, as before
    vChild := vNode.FindChild(vLevels[vLevel], vKeys[vLevel]);
    if vChild <> nil then
      PushNode(vStack, vChild, vLevel + 1);
    if (vNode.FPlus <> nil) and not ((vLevel = 0) and vDollar) then
      PushNode(vStack, vNode.FPlus, vLevel + 1);
  end;
end;

procedure TRALMQTTTopicTree.MatchNames(const AFilter: StringRAL; AList: TList);
var
  vLevels: TRALMQTTLevels;
  vCount, vLevel: IntegerRAL;
  vStack: TRALMQTTTopicStack;
  vNode, vChild: TRALMQTTTopicNode;
begin
  if AFilter = '' then
    Exit;
  RALMQTTSplitLevels(AFilter, vLevels, vCount);
  vStack.Count := 0;
  PushNode(vStack, FRoot, 0);
  while vStack.Count > 0 do
  begin
    Dec(vStack.Count);
    vNode := vStack.Nodes[vStack.Count];
    vLevel := vStack.Levels[vStack.Count];
    if vLevel < 0 then
    begin
      // below a '#': everything
      AddItems(vNode, AList);
      PushChildren(vStack, vNode, -1, False);
    end
    else if vLevel = vCount then
      AddItems(vNode, AList)
    else if vLevels[vLevel] = '#' then
    begin
      // this level and all below, the parent too ('a/#' takes 'a'); never a
      // '$' name from the root [MQTT-4.7.2-1]
      if vLevel > 0 then
        AddItems(vNode, AList);
      PushChildren(vStack, vNode, -1, vLevel = 0);
    end
    else if vLevels[vLevel] = '+' then
      PushChildren(vStack, vNode, vLevel + 1, vLevel = 0)
    else
    begin
      vChild := vNode.FindChild(vLevels[vLevel], RALKeyedHash(vLevels[vLevel], False));
      if vChild <> nil then
        PushNode(vStack, vChild, vLevel + 1);
    end;
  end;
end;

procedure TRALMQTTTopicTree.Prune(ANode: TRALMQTTTopicNode);
var
  vParent: TRALMQTTTopicNode;
begin
  // empty branches go, so a broker with changing topics does not grow forever
  while (ANode <> nil) and (ANode <> FRoot) and ANode.IsEmpty do
  begin
    vParent := ANode.FParent;
    if vParent.FPlus = ANode then
      vParent.FPlus := nil
    else if vParent.FHash = ANode then
      vParent.FHash := nil
    else
      vParent.RemoveChild(ANode);
    ANode.Free;
    ANode := vParent;
  end;
end;

function TRALMQTTTopicTree.Remove(const AFilter: StringRAL; AItem: Pointer): boolean;
var
  vNode: TRALMQTTTopicNode;
  vIndex: IntegerRAL;
begin
  Result := False;
  vNode := FindNode(AFilter, False);
  if (vNode = nil) or (vNode.FItems = nil) then
    Exit;
  vIndex := vNode.FItems.IndexOf(AItem);
  if vIndex < 0 then
    Exit;
  vNode.FItems.Delete(vIndex);
  Dec(FCount);
  Prune(vNode);
  Result := True;
end;

end.
