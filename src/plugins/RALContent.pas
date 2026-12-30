{ Plugins of the body of a request and of its response: size limit,
  compression, encryption, and a JSON body as params. }
unit RALContent;

{ A server without them answers as it is asked: no size limit, responses neither
  compressed nor encrypted, a JSON body only in Body. A compressed request body is
  still read by the engines; an encrypted one needs the key of TRALCriptoPlugin. }

interface

uses
  Classes, SysUtils, SyncObjs,
  RALTypes, RALConsts, RALCompress, RALCripto, RALPlugin, RALRequest, RALResponse,
  RALStream;

type

  { Refuses (413) a request body larger than MaxRequestSize, before it is
    decoded. }
  TRALLimitsPlugin = class(TRALPlugin)
  private
    FMaxRequestSize: Int64RAL;
    FSpoolAbove: Int64RAL;

    procedure SetMaxRequestSize(const AValue: Int64RAL);
    procedure SetSpoolAbove(const AValue: Int64RAL);
  protected
    class function DefaultPriority: IntegerRAL; override;
    function Phases: TRALPluginPhases; override;
  public
    procedure ValidateRequest(ARequest: TRALRequest; AResponse: TRALResponse); override;
  published
    { Largest request body accepted, in bytes; zero means no limit here. The
      check runs after the engine has read the body, so it protects the
      handlers and the decoders. The engines that hold a body before RAL sees
      it (fpHTTP, Sagui, FastCGI, XSocket, NgHttp2, MsQuic) also stop keeping
      it past this size while it arrives - or past RALMaxRequestBody when this
      is zero (RALRequestBodyLimit). }
    property MaxRequestSize: Int64RAL read FMaxRequestSize write SetMaxRequestSize
      default 0;
    { A request body larger than this, in bytes, is kept in a temporary file
      instead of memory (RALSpoolFolder, the system's temporary folder by
      default), deleted with the request. 0, the default, never: a body lives
      in memory, in blocks of RALChunkSize above RALChunkAbove.
      Where the engine hands over a body it already holds in memory (mORMot2,
      fpHTTP, Sagui, CGI, QUIC) only what RAL builds from it - the decrypted or
      inflated body - goes to disk; the Indy engine receives into the file from
      the first byte. On Win32 a body of a few hundred MB only fits this way }
    property SpoolAbove: Int64RAL read FSpoolAbove write SetSpoolAbove default 0;
  end;

  { Compresses the responses, and refuses the encodings the server cannot
    read (415) or answer (406). }
  TRALCompressPlugin = class(TRALPlugin)
  private
    FCompressStreams: boolean;
    FCompressType: TRALCompressType;
    FSkipCompressedTypes: boolean;
    FSkipContentTypes: TStrings;

    procedure SetSkipContentTypes(const AValue: TStrings);
  protected
    class function DefaultPriority: IntegerRAL; override;
    function Phases: TRALPluginPhases; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    /// ppProcess: how the response will be compressed
    procedure ProcessRequest(ARequest: TRALRequest; AResponse: TRALResponse;
      var AHandled: boolean); override;
    { ppValidate: 415 for a body in an encoding the server cannot read, 406
      for a client that refuses every encoding the server has. }
    procedure ValidateRequest(ARequest: TRALRequest; AResponse: TRALResponse); override;
  published
    { Compresses streamed responses (Send) too, with gzip or deflate flushed at
      every piece. Before turning it on: small pieces can grow (~5 bytes each);
      each open stream holds ~30 KB of compressor; a proxy or antivirus that
      waits for the whole compressed body holds every piece back; and a secret
      mixed with text an attacker controls leaks through the sizes (BREACH) }
    property CompressStreams: boolean read FCompressStreams write FCompressStreams
      default False;
    { A fixed compression for every response, which the client cannot opt out
      of. ctNone (the default) follows the client's Accept-Encoding, limited
      to what is registered. }
    property CompressType: TRALCompressType read FCompressType write FCompressType
      default ctNone;
    { A response whose type is already compressed - images (not SVG), audio,
      video, zip, gzip, 7z, rar, pdf, fonts - goes out as it is, with no
      Content-Encoding: compressing it again costs CPU and a buffer the size
      of the body, and gains nothing (RALIsCompressedType). Every client reads
      it either way. False compresses everything, as up to 1.2 }
    property SkipCompressedTypes: boolean read FSkipCompressedTypes
      write FSkipCompressedTypes default True;
    { More media types answered uncompressed: 'application/x-foo', or a
      prefix ending in '/' ('model/'). Counted with or without
      SkipCompressedTypes. Set it before the server runs: requests read it. }
    property SkipContentTypes: TStrings read FSkipContentTypes write SetSkipContentTypes;
  end;

  { Reads encrypted request bodies and encrypts the responses of a client
    that asks for it (Accept-Encription), with Key. Every encrypted exchange
    carries a nonce (Encription-Nonce) the MACs of both bodies cover, so a body
    replayed, or moved to another exchange, is refused. }
  TRALCriptoPlugin = class(TRALPlugin)
  private
    FKey: StringRAL;
    /// Guards FNonces.
    FLock: TCriticalSection;
    /// Nonces of the encrypted bodies taken: this generation and the one before.
    FNonces: array[0..1] of TStringList;
    /// When the generation FNonces[0] began.
    FNoncesSince: TDateTime;
    FReplayCacheSize: IntegerRAL;
    FReplayWindow: IntegerRAL;
    FRequired: boolean;

    /// The Encription-Nonce of ARequest when it is well formed and within ReplayWindow.
    function NonceOf(ARequest: TRALRequest): StringRAL;
    { Takes ANonce once: False when it was taken before, or with AFull when the
      cache holds ReplayCacheSize nonces. }
    function TakeNonce(const ANonce: StringRAL; out AFull: boolean): boolean;
  protected
    class function DefaultPriority: IntegerRAL; override;
    function Phases: TRALPluginPhases; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    { ppProcess: the response is encrypted with the cipher the client accepts;
      an encrypted body seen before is 400, a body in clear 415 when Required }
    procedure ProcessRequest(ARequest: TRALRequest; AResponse: TRALResponse;
      var AHandled: boolean); override;
    { ppValidate: hands the key to the request, before the engine decodes the
      body with it; refuses what Required and the nonce do not let in. }
    procedure ValidateRequest(ARequest: TRALRequest; AResponse: TRALResponse); override;
  published
    /// The key shared with the clients. Empty, nothing is encrypted
    property Key: StringRAL read FKey write FKey;
    { Encrypted bodies remembered to refuse a replay, at most; past it a new
      encrypted body is answered 503. Default 1 000 000; 0 = no limit. }
    property ReplayCacheSize: IntegerRAL read FReplayCacheSize write FReplayCacheSize
      default RALCriptoReplayCacheSize;
    { Seconds a nonce's time may differ from the server's clock (the clocks of
      both ends must agree that far); an encrypted body is taken once in it.
      Default 300; 0 checks neither the time nor the replay. }
    property ReplayWindow: IntegerRAL read FReplayWindow write FReplayWindow
      default RALCriptoReplayWindow;
    { With Key: a request with a body in clear is 415 and one that does not
      accept a cipher 406 (OPTIONS excepted), so nothing goes in clear because
      a header was stripped on the way. }
    property Required: boolean read FRequired write FRequired default True;
  end;

  { A request body that is a JSON object also becomes params: each member of
    the first level is an rpkFIELD param, the same as a form field, so
    ParamByName('field') reads a field posted as JSON too (a nested object or
    array arrives as its JSON text). The body stays in Body. A name also
    present in the query string keeps the query's value first, as it does
    for a form. }
  TRALJSONBodyPlugin = class(TRALPlugin)
  protected
    class function DefaultPriority: IntegerRAL; override;
    function Phases: TRALPluginPhases; override;
  public
    procedure ProcessRequest(ARequest: TRALRequest; AResponse: TRALResponse;
      var AHandled: boolean); override;
  end;

const
  /// The ceiling RALMaxRequestBody starts with: 1 GB.
  RALDefaultMaxRequestBody = 1073741824;

var
  { Largest request body, in bytes, an engine keeps while it arrives when no
    TRALLimitsPlugin of the server sets MaxRequestSize: past it the rest is
    dropped and the answer is 413 (Sagui's library closes the connection
    instead). 0 = no limit. Process-wide, like RALMaxDecompressedSize. }
  RALMaxRequestBody: Int64RAL = RALDefaultMaxRequestBody;

{ The most bytes of a request body the engine of AHost keeps while it arrives:
  the MaxRequestSize of its TRALLimitsPlugin when that is set, else
  RALMaxRequestBody; 0 = no limit. Read once per request: FindPlugin walks the
  plugins. }
function RALRequestBodyLimit(AHost: TRALPluginHost): Int64RAL;

implementation

uses
  DateUtils, RALJson, RALTools, RALMIMETypes, RALParams;

function RALRequestBodyLimit(AHost: TRALPluginHost): Int64RAL;
var
  vLimits: TRALServerPlugin;
begin
  Result := RALMaxRequestBody;
  if AHost = nil then
    Exit;
  vLimits := AHost.FindPlugin(TRALLimitsPlugin);
  if (vLimits <> nil) and (TRALLimitsPlugin(vLimits).MaxRequestSize > 0) then
    Result := TRALLimitsPlugin(vLimits).MaxRequestSize;
end;

{ TRALLimitsPlugin }

class function TRALLimitsPlugin.DefaultPriority: IntegerRAL;
begin
  Result := RALPriorityLimits;
end;

function TRALLimitsPlugin.Phases: TRALPluginPhases;
begin
  Result := [ppValidate];
end;

procedure TRALLimitsPlugin.SetMaxRequestSize(const AValue: Int64RAL);
begin
  if AValue < 0 then
    FMaxRequestSize := 0
  else
    FMaxRequestSize := AValue;
end;

procedure TRALLimitsPlugin.SetSpoolAbove(const AValue: Int64RAL);
begin
  { a process killed in the middle of a request leaves its file behind: the
    first plugin that spools sweeps what is older than a day }
  if (AValue > 0) and (FSpoolAbove = 0) and
     not (csDesigning in ComponentState) then
    RALCleanSpoolFolder;
  if AValue < 0 then
    FSpoolAbove := 0
  else
    FSpoolAbove := AValue;
end;

procedure TRALLimitsPlugin.ValidateRequest(ARequest: TRALRequest; AResponse: TRALResponse);
begin
  { on the raw size: the engines only decode the body (decompress, decrypt,
    split the multipart) when this leaves the status below 400 }
  if (FMaxRequestSize > 0) and (ARequest.ContentSize > FMaxRequestSize) then
    AResponse.Answer(HTTP_RequestEntityTooLarge);
  { before the engine decodes: where what RAL builds from the body goes }
  ARequest.Params.SpoolAbove := FSpoolAbove;
end;

{ TRALCompressPlugin }

constructor TRALCompressPlugin.Create(AOwner: TComponent);
begin
  inherited;
  FSkipCompressedTypes := True;
  FSkipContentTypes := TStringList.Create;
end;

destructor TRALCompressPlugin.Destroy;
begin
  FreeAndNil(FSkipContentTypes);
  inherited;
end;

procedure TRALCompressPlugin.SetSkipContentTypes(const AValue: TStrings);
begin
  if AValue = nil then
    FSkipContentTypes.Clear
  else
    FSkipContentTypes.Assign(AValue);
end;

class function TRALCompressPlugin.DefaultPriority: IntegerRAL;
begin
  Result := RALPriorityCompress;
end;

function TRALCompressPlugin.Phases: TRALPluginPhases;
begin
  Result := [ppValidate, ppProcess];
end;

procedure TRALCompressPlugin.ProcessRequest(ARequest: TRALRequest;
  AResponse: TRALResponse; var AHandled: boolean);
begin
  { a fixed CompressType always wins: it is an explicit choice by whoever set up
    the server. With none, the server follows the client, limited to what is
    registered - AcceptCompress only returns a type whose class is in
    CompressDefs, and ctNone when nothing matches }
  if FCompressType <> ctNone then
    AResponse.ContentCompress := FCompressType
  else
    AResponse.ContentCompress := ARequest.AcceptCompress;
  // what a stream may use, should the handler send in pieces
  if FCompressStreams then
    AResponse.StreamCompress := AResponse.ContentCompress
  else
    AResponse.StreamCompress := ctNone;

  { applied when the body is built for the wire, after the handler: only then
    is its type known }
  AResponse.Params.SkipCompressedTypes := FSkipCompressedTypes;
  if FSkipContentTypes.Count > 0 then
    AResponse.Params.SkipCompressTypes := FSkipContentTypes
  else
    AResponse.Params.SkipCompressTypes := nil;
end;

procedure TRALCompressPlugin.ValidateRequest(ARequest: TRALRequest;
  AResponse: TRALResponse);
begin
  if not ARequest.HasValidContentEncoding then
  begin
    { the error page goes out unencoded, so no Content-Encoding on it;
      Accept-Encoding says what this server can read }
    AResponse.Answer(HTTP_UnsupportedMedia);
    AResponse.AcceptEncoding := GetAcceptCompress;
  end
  else if not ARequest.HasValidAcceptEncoding then
  begin
    { 406, not 415: the problem is what the client accepts (it refused identity),
      not the body it sent; the page goes out unencoded }
    AResponse.Answer(HTTP_NotAcceptable);
    AResponse.AcceptEncoding := GetAcceptCompress;
  end;
end;

{ TRALCriptoPlugin }

constructor TRALCriptoPlugin.Create(AOwner: TComponent);
var
  vInt: IntegerRAL;
begin
  inherited;
  FLock := TCriticalSection.Create;
  for vInt := 0 to High(FNonces) do
  begin
    FNonces[vInt] := TStringList.Create;
    FNonces[vInt].Sorted := True;
    FNonces[vInt].CaseSensitive := True;
  end;
  FNoncesSince := Now;
  FReplayCacheSize := RALCriptoReplayCacheSize;
  FReplayWindow := RALCriptoReplayWindow;
  FRequired := True;
end;

destructor TRALCriptoPlugin.Destroy;
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to High(FNonces) do
    FreeAndNil(FNonces[vInt]);
  FreeAndNil(FLock);
  inherited;
end;

class function TRALCriptoPlugin.DefaultPriority: IntegerRAL;
begin
  Result := RALPriorityCripto;
end;

function TRALCriptoPlugin.NonceOf(ARequest: TRALRequest): StringRAL;
var
  vTime, vNow: Int64RAL;
begin
  Result := ARequest.Params.GetKind[RALCriptoNonceHeader, rpkHEADER].AsString;
  if not RALCriptoNonceTime(Result, vTime) then
    Result := ''
  else if FReplayWindow > 0 then
  begin
    vNow := DateTimeToUnix(RALDateTimeToGMT(Now));
    if Abs(vNow - vTime) > FReplayWindow then
      Result := '';
  end;
end;

function TRALCriptoPlugin.Phases: TRALPluginPhases;
begin
  Result := [ppValidate, ppProcess];
end;

procedure TRALCriptoPlugin.ProcessRequest(ARequest: TRALRequest;
  AResponse: TRALResponse; var AHandled: boolean);
var
  vBody, vFull: boolean;
begin
  if FKey = '' then
    Exit;
  AResponse.ContentCripto := ARequest.AcceptCripto;
  AResponse.CriptoKey := FKey;
  { the answer's MAC covers the nonce of this request (ValidateRequest checked
    it): an answer kept from another exchange does not pass for this one }
  if AResponse.ContentCripto <> crNone then
    AResponse.Params.CriptoOptions.AuthData := RALCriptoContext(True,
      RALMethodToHTTPMethod(ARequest.Method),
      ARequest.Params.GetKind[RALCriptoNonceHeader, rpkHEADER].AsString);

  // after the engine decoded it: a body in clear the size did not announce
  vBody := ARequest.Params.Count([rpkBODY, rpkFIELD]) > 0;
  if FRequired and vBody and (ARequest.ContentCripto = crNone) then
  begin
    AResponse.Answer(HTTP_UnsupportedMedia, StringRAL(emCryptBodyRequired), rctTEXTPLAIN);
    AHandled := True;
    Exit;
  end;
  { an encrypted body passed its MAC: the nonce it is bound to is spent, so
    the same bytes sent again are refused }
  if vBody and (ARequest.ContentCripto <> crNone) and (FReplayWindow > 0) and
     not TakeNonce(ARequest.Params.GetKind[RALCriptoNonceHeader, rpkHEADER].AsString,
       vFull) then
  begin
    if vFull then
      AResponse.Answer(HTTP_ServiceUnavailable, StringRAL(emCryptReplayFull), rctTEXTPLAIN)
    else
      AResponse.Answer(HTTP_BadRequest, StringRAL(emCryptReplayed), rctTEXTPLAIN);
    AHandled := True;
  end;
end;

function TRALCriptoPlugin.TakeNonce(const ANonce: StringRAL; out AFull: boolean): boolean;
var
  vList: TStringList;
  vIndex: IntegerRAL;
begin
  AFull := False;
  FLock.Acquire;
  try
    { two generations of twice the window each: a nonce leaves both only after
      its own time has left the window, when NonceOf refuses it anyway }
    if Now > IncSecond(FNoncesSince, 2 * FReplayWindow) then
    begin
      vList := FNonces[1];
      FNonces[1] := FNonces[0];
      vList.Clear;
      FNonces[0] := vList;
      FNoncesSince := Now;
    end;
    Result := not (FNonces[0].Find(string(ANonce), vIndex) or FNonces[1].Find(string(ANonce), vIndex));
    if not Result then
      Exit;
    if (FReplayCacheSize > 0) and
       (FNonces[0].Count + FNonces[1].Count >= FReplayCacheSize) then
    begin
      AFull := True;
      Result := False;
      Exit;
    end;
    FNonces[0].Add(string(ANonce));
  finally
    FLock.Release;
  end;
end;

procedure TRALCriptoPlugin.ValidateRequest(ARequest: TRALRequest;
  AResponse: TRALResponse);
var
  vNonce: StringRAL;
begin
  { the engines decode the body right after ValidateRequest, with the cipher
    the request names (Content-Encription) and this key: without it the body
    reached the handler still as ciphertext }
  ARequest.Params.CriptoOptions.Key := FKey;
  if FKey = '' then
    Exit;
  if FRequired and (ARequest.Method <> amOPTIONS) then
  begin
    if (ARequest.ContentCripto = crNone) and (ARequest.ContentSize > 0) then
    begin
      AResponse.Answer(HTTP_UnsupportedMedia, StringRAL(emCryptBodyRequired), rctTEXTPLAIN);
      Exit;
    end;
    if ARequest.AcceptCripto = crNone then
    begin
      AResponse.Answer(HTTP_NotAcceptable, StringRAL(emCryptAcceptRequired), rctTEXTPLAIN);
      Exit;
    end;
  end;
  if (ARequest.ContentCripto = crNone) and (ARequest.AcceptCripto = crNone) then
    Exit;
  vNonce := NonceOf(ARequest);
  if vNonce = '' then
  begin
    AResponse.Answer(HTTP_BadRequest, StringRAL(emCryptNonceInvalid), rctTEXTPLAIN);
    Exit;
  end;
  // what the client's MAC covers, worked out here as it was there
  ARequest.Params.CriptoOptions.AuthData := RALCriptoContext(False,
    RALMethodToHTTPMethod(ARequest.Method), vNonce);
end;

{ TRALJSONBodyPlugin }

class function TRALJSONBodyPlugin.DefaultPriority: IntegerRAL;
begin
  Result := RALPriorityJSONBody;
end;

function TRALJSONBodyPlugin.Phases: TRALPluginPhases;
begin
  Result := [ppProcess];
end;

procedure TRALJSONBodyPlugin.ProcessRequest(ARequest: TRALRequest;
  AResponse: TRALResponse; var AHandled: boolean);
var
  vText, vName: StringRAL;
  vValue, vMember: TRALJSONValue;
  vObject: TRALJSONObject;
  vInt: IntegerRAL;
begin
  { only when a route will answer: a request for nothing had its whole body
    parsed into params anyway, one AddParam per member - and anyone, without
    a token, can send megabytes of JSON to any URL }
  if Host.FindRoute(ARequest, AResponse) = nil then
    Exit;
  { a body that is not an object, or not JSON at all, is left alone: the route
    still has it in Body, and answering 400 is its call }
  { RALPosText and RALTrim, not the RTL's LowerCase and Trim: on Delphi those
    take the whole body through UTF-16 and back, twice }
  if RALPosText('json', ARequest.ContentType) = 0 then
    Exit;
  vText := RALTrim(ARequest.Body.AsString);
  if (vText = '') or (vText[POSINISTR] <> '{') then
    Exit;

  vValue := nil;
  try
    try
      vValue := TRALJSON.ParseJSON(vText);
    except
      Exit;
    end;
    if not (vValue is TRALJSONObject) then
      Exit;
    vObject := TRALJSONObject(vValue);
    for vInt := 0 to Pred(vObject.Count) do
    begin
      vName := vObject.GetName(vInt);
      vMember := vObject.Get(vInt);
      if (vName = '') or vMember.IsNull then
        Continue;
      { a nested object or array goes as its JSON text. Not through AsString:
        the FPC backend hands that to fpjson, which raises for an object - the
        request died with 500 there, while Delphi's backend answered the JSON }
      if vMember.JsonType in [rjtObject, rjtArray] then
        ARequest.Params.AddParam(vName, vMember.ToJSON, rpkFIELD)
      else
        ARequest.Params.AddParam(vName, vMember.AsString, rpkFIELD);
    end;
  finally
    FreeAndNil(vValue);
  end;
end;

end.
