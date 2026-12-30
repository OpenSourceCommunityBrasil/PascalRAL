{ YAML 1.2 written from a parsed JSON value (block style), for the API
  documentation (swagger.yaml) and the YAML formatter of objects. Writing
  only. }
unit RALYAML;

{$I ..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}

interface

uses
  SysUtils,
  RALTypes, RALJson, RALExceptions;

/// A parsed JSON value as YAML 1.2 text (block style, LF line ends).
function RALJSONToYAML(AValue: TRALJSONValue): StringRAL;
{ A JSON number as short text, the same on every JSON backend: the number's
  own digits (an integer of any size exactly, a decimal without its trailing
  zeros: 12.5, never 1.25E+001); only an exponent goes through a double - 15
  digits when they read back the same, else 17 - and one past a double's range
  stays as it was written. }
function RALJSONNumberText(AValue: TRALJSONValue): StringRAL;

implementation

uses
  RALFloatText;

{ The double of a value that is not plain decimal digits, as the shortest text
  that reads back the same, with '.'; False when it is no number a double holds }
function DoubleText(AValue: TRALJSONValue; out AText: StringRAL): boolean;
var
  vValue, vBack: Double;
  vFmt: TFormatSettings;
begin
  Result := False;
  try
    vValue := AValue.AsNumber;
  except
    // not a number, or one past a double's range
    on ERALException do
      Exit;
  end;
  Result := True;
  if (Frac(vValue) = 0) and (Abs(vValue) < 1E15) then
  begin
    AText := StringRAL(IntToStr(Trunc(vValue)));
    Exit;
  end;
  vFmt := {$IFDEF FPC}DefaultFormatSettings{$ELSE}FormatSettings{$ENDIF};
  vFmt.DecimalSeparator := '.';
  vFmt.ThousandSeparator := #0;
  AText := StringRAL(FloatToStrF(vValue, ffGeneral, 15, 0, vFmt));
  if (RALParseDouble(AText, vBack) <> rdpNumber) or (vBack <> vValue) then
    AText := StringRAL(FloatToStrF(vValue, ffGeneral, 17, 0, vFmt));
end;

function RALJSONNumberText(AValue: TRALJSONValue): StringRAL;
var
  vInt, vDot, vLast: IntegerRAL;
  vExponent: boolean;
begin
  if AValue is TRALJSONNumber then
  begin
    { the text the parser checked as a JSON number: its digits are exact }
    Result := TRALJSONNumber(AValue).Value;
    vDot := 0;
    vExponent := False;
    for vInt := POSINISTR to RALHighStr(Result) do
      if Result[vInt] = '.' then
        vDot := vInt
      else if (Result[vInt] = 'e') or (Result[vInt] = 'E') then
        vExponent := True;
    if not vExponent then
    begin
      if vDot > 0 then
      begin
        vLast := RALHighStr(Result);
        while Result[vLast] = '0' do
          Dec(vLast);
        if vLast = vDot then
          Dec(vLast);
        Result := Copy(Result, POSINISTR, vLast - POSINISTR + 1);
      end;
      if Result = '-0' then
        Result := '0';
      Exit;
    end;
  end;
  if not DoubleText(AValue, Result) then
    Result := AValue.AsString;
end;

{ AText as a JSON string literal, which is also a YAML double-quoted scalar: the
  escapes are ASCII, every other byte is copied as it is - appending a byte to
  a StringRAL would go through the ANSI code page on Delphi }
function YAMLQuote(const AText: StringRAL): StringRAL;
const
  cHex: array[0..15] of AnsiChar = '0123456789abcdef';
var
  vInt, vOut, vLen: IntegerRAL;
  vCode: Byte;

  procedure Put(AChr: AnsiChar);
  begin
    Inc(vOut);
    Result[vOut] := AChr;
  end;

begin
  Result := '';
  vLen := 2;
  for vInt := POSINISTR to RALHighStr(AText) do
    case Ord(AText[vInt]) of
      Ord('"'), Ord('\'), 9, 10, 13:
        Inc(vLen, 2);
      0..8, 11, 12, 14..31:
        Inc(vLen, 6);
    else
      Inc(vLen);
    end;
  SetLength(Result, vLen);
  vOut := POSINISTR - 1;
  Put('"');
  for vInt := POSINISTR to RALHighStr(AText) do
  begin
    vCode := Ord(AText[vInt]);
    case vCode of
      Ord('"'), Ord('\'):
        begin
          Put('\');
          Put(AnsiChar(vCode));
        end;
      9:
        begin
          Put('\');
          Put('t');
        end;
      10:
        begin
          Put('\');
          Put('n');
        end;
      13:
        begin
          Put('\');
          Put('r');
        end;
      0..8, 11, 12, 14..31:
        begin
          Put('\');
          Put('u');
          Put('0');
          Put('0');
          Put(cHex[vCode shr 4]);
          Put(cHex[vCode and 15]);
        end;
    else
      Put(AText[vInt]);
    end;
  end;
  Put('"');
end;

{ Whether AText can be written plain, read back as the same text: nothing in it
  could be read as another type or as syntax }
function YAMLPlain(const AText: StringRAL): boolean;
var
  vText: StringRAL;
  vInt: IntegerRAL;
begin
  Result := (AText <> '') and not (AText[POSINISTR] in ['-', '?', ':', ',', '[', ']', '{',
    '}', '#', '&', '*', '!', '|', '>', '''', '"', '%', '@', '`', ' ', '0'..'9', '.', '+']);
  if Result then
    for vInt := POSINISTR to RALHighStr(AText) do
      if (AText[vInt] < ' ') or (AText[vInt] = '#') or ((AText[vInt] = ':') and
         ((vInt = RALHighStr(AText)) or (AText[vInt + 1] = ' '))) then
      begin
        Result := False;
        Break;
      end;
  if Result and (AText[RALHighStr(AText)] = ' ') then
    Result := False;
  if Result then
  begin
    vText := StringRAL(LowerCase(string(AText)));
    Result := (vText <> 'true') and (vText <> 'false') and (vText <> 'null') and
      (vText <> 'yes') and (vText <> 'no') and (vText <> '~');
  end;
end;

{ A key as YAML text: plain when a scalar would be, and quoted also with any ':'
  or blank, or a leading '/' }
function YAMLKey(const AName: StringRAL): StringRAL;
begin
  if YAMLPlain(AName) and (Pos(StringRAL(':'), AName) = 0) and
     (Pos(StringRAL(' '), AName) = 0) and (AName[POSINISTR] <> '/') then
    Result := AName
  else
    Result := YAMLQuote(AName);
end;

/// A scalar as YAML text, quoted when plain text would read as something else.
function YAMLScalar(AValue: TRALJSONValue): StringRAL;
begin
  if AValue.IsNull then
  begin
    Result := 'null';
    Exit;
  end;
  case AValue.JsonType of
    rjtNumber:
      Result := RALJSONNumberText(AValue);
    rjtBoolean:
      Result := StringRAL(LowerCase(string(AValue.ToJson)));
  else
    if YAMLPlain(AValue.AsString) then
      Result := AValue.AsString
    else
      Result := YAMLQuote(AValue.AsString);
  end;
end;

/// Appends AValue to AOut as YAML, nested at AIndent.
procedure YAMLWrite(AValue: TRALJSONValue; const AIndent: StringRAL; var AOut: StringRAL;
  AInlineFirst: boolean);
var
  vInt: IntegerRAL;
  vObj: TRALJSONObject;
  vArr: TRALJSONArray;
  vChild: TRALJSONValue;
  vPrefix: StringRAL;
begin
  if (AValue is TRALJSONObject) and (TRALJSONObject(AValue).Count > 0) then
  begin
    vObj := TRALJSONObject(AValue);
    for vInt := 0 to vObj.Count - 1 do
    begin
      if (vInt > 0) or not AInlineFirst then
        vPrefix := AIndent
      else
        vPrefix := '';
      vChild := vObj.Get(vInt);
      AOut := AOut + vPrefix + YAMLKey(vObj.GetName(vInt)) + ':';
      if ((vChild is TRALJSONObject) and (TRALJSONObject(vChild).Count > 0)) then
      begin
        AOut := AOut + #10;
        YAMLWrite(vChild, AIndent + '  ', AOut, False);
      end
      else if (vChild is TRALJSONArray) and (TRALJSONArray(vChild).Count > 0) then
      begin
        AOut := AOut + #10;
        YAMLWrite(vChild, AIndent, AOut, False);
      end
      else if vChild is TRALJSONObject then
        AOut := AOut + ' {}'#10
      else if vChild is TRALJSONArray then
        AOut := AOut + ' []'#10
      else
        AOut := AOut + ' ' + YAMLScalar(vChild) + #10;
    end;
  end
  else if (AValue is TRALJSONArray) and (TRALJSONArray(AValue).Count > 0) then
  begin
    vArr := TRALJSONArray(AValue);
    for vInt := 0 to vArr.Count - 1 do
    begin
      if (vInt > 0) or not AInlineFirst then
        AOut := AOut + AIndent;
      AOut := AOut + '- ';
      vChild := vArr.Get(vInt);
      if (vChild is TRALJSONObject) and (TRALJSONObject(vChild).Count > 0) then
        YAMLWrite(vChild, AIndent + '  ', AOut, True)
      else if (vChild is TRALJSONArray) and (TRALJSONArray(vChild).Count > 0) then
        YAMLWrite(vChild, AIndent + '  ', AOut, True)
      else if vChild is TRALJSONObject then
        AOut := AOut + '{}'#10
      else if vChild is TRALJSONArray then
        AOut := AOut + '[]'#10
      else
        AOut := AOut + YAMLScalar(vChild) + #10;
    end;
  end
  else if AValue is TRALJSONObject then
    AOut := AOut + AIndent + '{}'#10
  else if AValue is TRALJSONArray then
    AOut := AOut + AIndent + '[]'#10
  else
    AOut := AOut + AIndent + YAMLScalar(AValue) + #10;
end;

function RALJSONToYAML(AValue: TRALJSONValue): StringRAL;
begin
  Result := '';
  if AValue <> nil then
    YAMLWrite(AValue, '', Result, False);
end;

end.
