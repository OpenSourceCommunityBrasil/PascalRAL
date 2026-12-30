/// Class for the Encoder/Decoder mechanism for HTTP URLs
unit RALUrlCoder;

interface

uses
  Classes, SysUtils,
  RALTypes, RALTools;

type

  /// URL (percent) and HTML entity encoding.
  TRALHTTPCoder = class
    { Decodes the character references of AHtml into UTF-8: numeric ones
      (&#233; &#xE9;), the five of XML and the Latin-1 and Windows-1252 names of
      HTML 4 (&eacute; &euro;). Anything else stays as it is. }
    class function DecodeHTML(const AHtml: StringRAL): StringRAL;
    { Decodes the percent escapes of AUrl. APlusIsSpace reads '+' as a space, as
      a form (application/x-www-form-urlencoded) writes it; a path or the
      userinfo of a URI keeps '+' as it is (RFC 3986): pass False. }
    class function DecodeURL(const AUrl: StringRAL;
      APlusIsSpace: boolean = True): StringRAL;
    { Escapes the five characters HTML gives meaning to (& < > " ') as
      references; every other byte, UTF-8 included, is copied as it is. }
    class function EncodeHTML(const AHtml: StringRAL): StringRAL;
    /// Percent-encodes AUrl.
    class function EncodeURL(const AUrl: StringRAL): StringRAL;
  end;

implementation

const
  /// The URL encoding of each byte.
  URLStrTable: array[0..255] of StringRAL = (
    '%00', '%01', '%02', '%03', '%04', '%05', '%06', '%07', '%08',
    '%09', '%0A', '%0B', '%0C', '%0D', '%0E', '%0F', '%10', '%11',
    '%12', '%13', '%14', '%15', '%16', '%17', '%18', '%19', '%1A',
    '%1B', '%1C', '%1D', '%1E', '%1F', '+', '!', '%22', '%23',
    '$', '%25', '%26', '''', '(', ')', '*', '%2B', '%2C', '-', '.',
    '%2F', '0', '1', '2', '3', '4', '5', '6', '7', '8', '9', '%3A',
    '%3B', '%3C', '%3D', '%3E', '%3F', '@', 'A', 'B', 'C', 'D', 'E',
    'F', 'G', 'H', 'I', 'J', 'K', 'L', 'M', 'N', 'O', 'P', 'Q', 'R',
    'S', 'T', 'U', 'V', 'W', 'X', 'Y', 'Z', '%5B', '%5C', '%5D',
    '%5E', '_', '%60', 'a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i',
    'j', 'k', 'l', 'm', 'n', 'o', 'p', 'q', 'r', 's', 't', 'u', 'v',
    'w', 'x', 'y', 'z', '%7B', '%7C', '%7D', '%7E', '%7F', '%80',
    '%81', '%82', '%83', '%84', '%85', '%86', '%87', '%88', '%89',
    '%8A', '%8B', '%8C', '%8D', '%8E', '%8F', '%90', '%91', '%92',
    '%93', '%94', '%95', '%96', '%97', '%98', '%99', '%9A', '%9B',
    '%9C', '%9D', '%9E', '%9F', '%A0', '%A1', '%A2', '%A3', '%A4',
    '%A5', '%A6', '%A7', '%A8', '%A9', '%AA', '%AB', '%AC', '%AD',
    '%AE', '%AF', '%B0', '%B1', '%B2', '%B3', '%B4', '%B5', '%B6',
    '%B7', '%B8', '%B9', '%BA', '%BB', '%BC', '%BD', '%BE', '%BF',
    '%C0', '%C1', '%C2', '%C3', '%C4', '%C5', '%C6', '%C7', '%C8',
    '%C9', '%CA', '%CB', '%CC', '%CD', '%CE', '%CF', '%D0', '%D1',
    '%D2', '%D3', '%D4', '%D5', '%D6', '%D7', '%D8', '%D9', '%DA',
    '%DB', '%DC', '%DD', '%DE', '%DF', '%E0', '%E1', '%E2', '%E3',
    '%E4', '%E5', '%E6', '%E7', '%E8', '%E9', '%EA', '%EB', '%EC',
    '%ED', '%EE', '%EF', '%F0', '%F1', '%F2', '%F3', '%F4', '%F5',
    '%F6', '%F7', '%F8', '%F9', '%FA', '%FB', '%FC', '%FD', '%FE',
    '%FF');

  /// The HTML 4 names of U+00A0 to U+00FF, in order: Latin-1.
  HTMLLatin1Names: array[160..255] of StringRAL = (
    'nbsp', 'iexcl', 'cent', 'pound', 'curren', 'yen', 'brvbar', 'sect',
    'uml', 'copy', 'ordf', 'laquo', 'not', 'shy', 'reg', 'macr', 'deg',
    'plusmn', 'sup2', 'sup3', 'acute', 'micro', 'para', 'middot', 'cedil',
    'sup1', 'ordm', 'raquo', 'frac14', 'frac12', 'frac34', 'iquest',
    'Agrave', 'Aacute', 'Acirc', 'Atilde', 'Auml', 'Aring', 'AElig',
    'Ccedil', 'Egrave', 'Eacute', 'Ecirc', 'Euml', 'Igrave', 'Iacute',
    'Icirc', 'Iuml', 'ETH', 'Ntilde', 'Ograve', 'Oacute', 'Ocirc', 'Otilde',
    'Ouml', 'times', 'Oslash', 'Ugrave', 'Uacute', 'Ucirc', 'Uuml', 'Yacute',
    'THORN', 'szlig', 'agrave', 'aacute', 'acirc', 'atilde', 'auml', 'aring',
    'aelig', 'ccedil', 'egrave', 'eacute', 'ecirc', 'euml', 'igrave',
    'iacute', 'icirc', 'iuml', 'eth', 'ntilde', 'ograve', 'oacute', 'ocirc',
    'otilde', 'ouml', 'divide', 'oslash', 'ugrave', 'uacute', 'ucirc', 'uuml',
    'yacute', 'thorn', 'yuml');

  /// The other names DecodeHTML knows: the five of XML and those of Windows-1252.
  HTMLOtherNames: array[0..31] of StringRAL = (
    'amp', 'lt', 'gt', 'quot', 'apos', 'euro', 'sbquo', 'fnof', 'bdquo',
    'hellip', 'dagger', 'Dagger', 'circ', 'permil', 'Scaron', 'lsaquo',
    'OElig', 'Zcaron', 'lsquo', 'rsquo', 'ldquo', 'rdquo', 'bull', 'ndash',
    'mdash', 'tilde', 'trade', 'scaron', 'rsaquo', 'oelig', 'zcaron', 'Yuml');

  /// The code point of each of HTMLOtherNames.
  HTMLOtherCodes: array[0..31] of Cardinal = (
    38, 60, 62, 34, 39, 8364, 8218, 402, 8222,
    8230, 8224, 8225, 710, 8240, 352, 8249,
    338, 381, 8216, 8217, 8220, 8221, 8226, 8211,
    8212, 732, 8482, 353, 8250, 339, 382, 376);

  { TRALHTTPCoder }

/// The value of a hexadecimal digit, 255 for any other byte.
function HexDigit(AByte: Byte): Byte;
begin
  case AByte of
    Ord('0')..Ord('9'):
      Result := AByte - Ord('0');
    Ord('A')..Ord('F'):
      Result := AByte - Ord('A') + 10;
    Ord('a')..Ord('f'):
      Result := AByte - Ord('a') + 10;
  else
    Result := 255;
  end;
end;

class function TRALHTTPCoder.DecodeURL(const AUrl: StringRAL; APlusIsSpace: boolean): StringRAL;
var
  vSrc, vEnd, vDest: PByte;
  vHigh, vLow: Byte;
  vDecoded: StringRAL;
begin
  { nothing to decode is the common case - a name, a number, a plain word -
    and then the answer is the string itself, not a copy }
  vSrc := PByte(Pointer(AUrl));
  vEnd := vSrc + Length(AUrl);
  while (vSrc < vEnd) and (vSrc^ <> Ord('%')) and
        ((vSrc^ <> Ord('+')) or not APlusIsSpace) do
    Inc(vSrc);
  if vSrc = vEnd then
  begin
    Result := AUrl;
    Exit;
  end;

  { decoded byte by byte straight into a string that can only get shorter:
    "%C3%A7" is the UTF-8 of "ç", and appending CharRAL(#$C3) to a UTF8String
    on Delphi would convert that byte from the ANSI codepage first. A '%' without two
    hexadecimal digits after it stays as it is. Result is written last, after
    AUrl was read whole, because a caller writing "S := DecodeURL(S)" may
    hand both the same variable }
  SetLength(vDecoded, Length(AUrl));
  vDest := PByte(Pointer(vDecoded));
  Move(PByte(Pointer(AUrl))^, vDest^, vSrc - PByte(Pointer(AUrl)));
  Inc(vDest, vSrc - PByte(Pointer(AUrl)));
  while vSrc < vEnd do
  begin
    vDest^ := vSrc^;
    if (vSrc^ = Ord('+')) and APlusIsSpace then
      vDest^ := Ord(' ')
    else if (vSrc^ = Ord('%')) and (vEnd - vSrc > 2) then
    begin
      vHigh := HexDigit(vSrc[1]);
      vLow := HexDigit(vSrc[2]);
      if (vHigh < 16) and (vLow < 16) then
      begin
        vDest^ := (vHigh shl 4) or vLow;
        Inc(vSrc, 2);
      end;
    end;
    Inc(vDest);
    Inc(vSrc);
  end;
  SetLength(vDecoded, vDest - PByte(Pointer(vDecoded)));
  Result := vDecoded;
end;

{ Every byte of AText replaced by its entry of ATable, in one allocation
  (EncodeURL runs over every form field sent) }
function EncodeByTable(const AText: StringRAL; const ATable: array of StringRAL): StringRAL;
var
  vInt, vLen: IntegerRAL;
  vDest: PByte;
begin
  Result := '';
  vLen := 0;
  for vInt := POSINISTR to RALHighStr(AText) do
    Inc(vLen, Length(ATable[Ord(AText[vInt])]));
  SetLength(Result, vLen);
  if vLen = 0 then
    Exit;
  vDest := PByte(Pointer(Result));
  for vInt := POSINISTR to RALHighStr(AText) do
  begin
    vLen := Length(ATable[Ord(AText[vInt])]);
    if vLen > 0 then
    begin
      Move(Pointer(ATable[Ord(AText[vInt])])^, vDest^, vLen);
      Inc(vDest, vLen);
    end;
  end;
end;

class function TRALHTTPCoder.EncodeURL(const AUrl: StringRAL): StringRAL;
begin
  Result := EncodeByTable(AUrl, URLStrTable);
end;

{ The code point the reference AName stands for ('#233', '#xE9', 'eacute' -
  between '&' and ';'), or 0 when it stands for none }
function HTMLReference(const AName: StringRAL): Cardinal;
var
  vInt, vBase: IntegerRAL;
  vDigit: Byte;
begin
  Result := 0;
  if AName = '' then
    Exit;
  if AName[POSINISTR] = '#' then
  begin
    vBase := 10;
    vInt := POSINISTR + 1;
    if (vInt <= RALHighStr(AName)) and (AName[vInt] in ['x', 'X']) then
    begin
      vBase := 16;
      Inc(vInt);
    end;
    if vInt > RALHighStr(AName) then
      Exit;
    while vInt <= RALHighStr(AName) do
    begin
      vDigit := HexDigit(Ord(AName[vInt]));
      if vDigit >= vBase then
      begin
        Result := 0;
        Exit;
      end;
      Result := Result * Cardinal(vBase) + vDigit;
      if Result > $10FFFF then
      begin
        Result := 0;
        Exit;
      end;
      Inc(vInt);
    end;
    if (Result >= $D800) and (Result <= $DFFF) then
      Result := 0;
    Exit;
  end;
  for vInt := Low(HTMLOtherNames) to High(HTMLOtherNames) do
    if AName = HTMLOtherNames[vInt] then
    begin
      Result := HTMLOtherCodes[vInt];
      Exit;
    end;
  for vInt := Low(HTMLLatin1Names) to High(HTMLLatin1Names) do
    if AName = HTMLLatin1Names[vInt] then
    begin
      Result := vInt;
      Exit;
    end;
end;

class function TRALHTTPCoder.DecodeHTML(const AHtml: StringRAL): StringRAL;
var
  vInt, vHigh, vOut, vEnd: IntegerRAL;
  vCode: Cardinal;

  procedure Put(AByte: Cardinal);
  begin
    Result[vOut] := AnsiChar(AByte);
    Inc(vOut);
  end;

begin
  Result := '';
  { One pass into a result that can only shrink: the UTF-8 of a reference is
    never longer than the reference. An '&' that opens no known one is kept }
  SetLength(Result, Length(AHtml));
  vOut := POSINISTR;
  vHigh := RALHighStr(AHtml);
  vInt := POSINISTR;
  while vInt <= vHigh do
  begin
    if AHtml[vInt] = '&' then
    begin
      // the longest reference is '&#x10FFFF;' or a name of a few letters
      vEnd := vInt + 1;
      while (vEnd <= vHigh) and (vEnd - vInt <= 10) and (AHtml[vEnd] <> ';') and
            (AHtml[vEnd] <> '&') do
        Inc(vEnd);
      if (vEnd <= vHigh) and (AHtml[vEnd] = ';') then
      begin
        vCode := HTMLReference(Copy(AHtml, vInt + 1, vEnd - vInt - 1));
        if vCode > 0 then
        begin
          if vCode < $80 then
            Put(vCode)
          else if vCode < $800 then
          begin
            Put($C0 or (vCode shr 6));
            Put($80 or (vCode and $3F));
          end
          else if vCode < $10000 then
          begin
            Put($E0 or (vCode shr 12));
            Put($80 or ((vCode shr 6) and $3F));
            Put($80 or (vCode and $3F));
          end
          else
          begin
            Put($F0 or (vCode shr 18));
            Put($80 or ((vCode shr 12) and $3F));
            Put($80 or ((vCode shr 6) and $3F));
            Put($80 or (vCode and $3F));
          end;
          vInt := vEnd + 1;
          Continue;
        end;
      end;
    end;
    Result[vOut] := AHtml[vInt];
    Inc(vOut);
    Inc(vInt);
  end;
  SetLength(Result, vOut - POSINISTR);
end;

class function TRALHTTPCoder.EncodeHTML(const AHtml: StringRAL): StringRAL;
const
  cAmp: StringRAL = '&amp;';
  cLt: StringRAL = '&lt;';
  cGt: StringRAL = '&gt;';
  cQuot: StringRAL = '&quot;';
  cApos: StringRAL = '&#39;';
var
  vInt, vLen, vOut: IntegerRAL;

  procedure Put(const AText: StringRAL);
  begin
    Move(Pointer(AText)^, Result[vOut], Length(AText));
    Inc(vOut, Length(AText));
  end;

begin
  { the bytes of a UTF-8 text are its own: only markup is escaped, in a string
    sized once }
  vLen := Length(AHtml);
  for vInt := POSINISTR to RALHighStr(AHtml) do
    case AHtml[vInt] of
      '&': Inc(vLen, Length(cAmp) - 1);
      '<': Inc(vLen, Length(cLt) - 1);
      '>': Inc(vLen, Length(cGt) - 1);
      '"': Inc(vLen, Length(cQuot) - 1);
      '''': Inc(vLen, Length(cApos) - 1);
    end;
  if vLen = Length(AHtml) then
  begin
    Result := AHtml;
    Exit;
  end;
  SetLength(Result, vLen);
  vOut := POSINISTR;
  for vInt := POSINISTR to RALHighStr(AHtml) do
    case AHtml[vInt] of
      '&': Put(cAmp);
      '<': Put(cLt);
      '>': Put(cGt);
      '"': Put(cQuot);
      '''': Put(cApos);
    else
      Result[vOut] := AHtml[vInt];
      Inc(vOut);
    end;
end;

end.
