unit regressiontestcase;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, libpascurl, testhttpserver,
  curl.utils.stringlist, curl.utils.headers_list, curl.utils.cookies_list,
  curl.utils.errors_stack, curl.http.session, curl.http.request.method;

type
  TRegressionTestCase = class(TTestCase)
  private
    FServer : TTestHTTPServer;
    FSession : THTTP.TSession;
    FResolverCalls : Integer;
    function ResolverAllow (AState : Pointer) : Boolean;
    function Fetch (const APath : String) : String;
    function FetchHeaders (const APath : String; const AName : String) : String;
    procedure AssertNoErrors (const AMessage : String; AErrors : TErrorsStack);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestStringListSingleItemNextEnds;
    procedure TestStringListSingleItemForInEnds;
    procedure TestStringListAddAfterExhaustedClear;
    procedure TestStringListForInRestartsAfterBreak;
    procedure TestStringListNestedForIn;
    procedure TestStringListAddIsLinear;
    procedure TestStringListAddToWrappedCurlList;
    procedure TestHeadersListValueWithoutSpace;
    procedure TestCookiesListMalformedEntries;
    procedure TestGetSendsNoUploadBody;
    procedure TestGetAfterCustomMethod;
    procedure TestCustomMethodResetsToDefault;
    procedure TestHeaderKeepsNonAsciiBytes;
    procedure TestHeaderKeepsTabInValue;
    procedure TestResolverCallbackCleared;
    procedure TestResolverCallbackCalled;
    procedure TestSocketCallbacksCleared;
    procedure TestRepeatedGetNoGrowth;
    procedure TestActiveSocketAfterClose;
    procedure TestHeadersAfterRedirectAreFinal;
  end;

implementation

procedure TRegressionTestCase.SetUp;
begin
  FServer := TTestHTTPServer.Create;
  FSession := THTTP.TSession.Create;
  FResolverCalls := 0;
end;

procedure TRegressionTestCase.TearDown;
begin
  FreeAndNil(FSession);
  FreeAndNil(FServer);
end;

function TRegressionTestCase.ResolverAllow (AState : Pointer) : Boolean;
begin
  Inc(FResolverCalls);
  Result := True;
end;

procedure TRegressionTestCase.AssertNoErrors (const AMessage : String;
  AErrors : TErrorsStack);
var
  messages, msg : String;
begin
  messages := '';
  for msg in AErrors do
    messages := messages + msg + '; ';
  AssertEquals(AMessage + ': ' + messages, 0, AErrors.Count);
end;

function TRegressionTestCase.Fetch (const APath : String) : String;
var
  response : THTTP.TResponse;
begin
  FSession.Url := FServer.Url(APath);
  response := FSession.Get;
  try
    AssertNoErrors('request ' + APath, response.Errors);
    Result := response.Content.ToString;
  finally
    response.Free;
  end;
end;

function TRegressionTestCase.FetchHeaders (const APath : String;
  const AName : String) : String;
var
  response : THTTP.TResponse;
begin
  FSession.Url := FServer.Url(APath);
  response := FSession.Get;
  try
    AssertNoErrors('request ' + APath, response.Errors);
    AssertTrue('header ' + AName + ' present', response.HeadersList.Has(AName));
    Result := response.HeadersList.Value(AName);
  finally
    response.Free;
  end;
end;

procedure TRegressionTestCase.TestStringListSingleItemNextEnds;
var
  sl : curl.utils.stringlist.TStringList;
  item : curl.utils.stringlist.TStringList.TOptionalString;
begin
  sl := curl.utils.stringlist.TStringList.Create;
  try
    sl.Add('only');
    item := sl.Next;
    try
      AssertTrue('first is some', item.IsSome);
      AssertEquals('first value', 'only', item.Unwrap);
    finally
      item.Free;
    end;
    item := sl.Next;
    try
      AssertTrue('second is none', item.IsNone);
    finally
      item.Free;
    end;
  finally
    sl.Free;
  end;
end;

procedure TRegressionTestCase.TestStringListSingleItemForInEnds;
var
  sl : curl.utils.stringlist.TStringList;
  val : String;
  count : Integer;
begin
  sl := curl.utils.stringlist.TStringList.Create;
  try
    sl.Add('only');
    count := 0;
    for val in sl do
    begin
      Inc(count);
      AssertEquals('value', 'only', val);
      if count > 10 then
        Fail('enumerator does not stop on a single item list');
    end;
    AssertEquals('count', 1, count);
  finally
    sl.Free;
  end;
end;

procedure TRegressionTestCase.TestStringListAddAfterExhaustedClear;
var
  sl : curl.utils.stringlist.TStringList;
  item : curl.utils.stringlist.TStringList.TOptionalString;
begin
  sl := curl.utils.stringlist.TStringList.Create;
  try
    sl.Add('a');
    sl.Add('b');
    sl.Next.Free;
    sl.Next.Free;
    sl.Clear;
    sl.Add('c');
    item := sl.Next;
    try
      AssertTrue('item after clear is some', item.IsSome);
      AssertEquals('item after clear', 'c', item.Unwrap);
    finally
      item.Free;
    end;
  finally
    sl.Free;
  end;
end;

procedure TRegressionTestCase.TestStringListForInRestartsAfterBreak;
var
  sl : curl.utils.stringlist.TStringList;
  val, all : String;
begin
  sl := curl.utils.stringlist.TStringList.Create;
  try
    sl.Add('1');
    sl.Add('2');
    sl.Add('3');
    for val in sl do
      Break;
    all := '';
    for val in sl do
      all := all + val;
    AssertEquals('second loop sees all items', '123', all);
  finally
    sl.Free;
  end;
end;

procedure TRegressionTestCase.TestStringListNestedForIn;
var
  sl : curl.utils.stringlist.TStringList;
  outer, inner : String;
  count : Integer;
begin
  sl := curl.utils.stringlist.TStringList.Create;
  try
    sl.Add('x');
    sl.Add('y');
    count := 0;
    for outer in sl do
      for inner in sl do
      begin
        Inc(count);
        if count > 10 then
          Fail('nested enumerators share state');
      end;
    AssertEquals('pairs', 4, count);
  finally
    sl.Free;
  end;
end;

procedure TRegressionTestCase.TestStringListAddIsLinear;
const
  COUNT = 100000;
var
  sl : curl.utils.stringlist.TStringList;
  val : String;
  i : Integer;
  start : QWord;
begin
  sl := curl.utils.stringlist.TStringList.Create;
  try
    start := GetTickCount64;
    for i := 1 to COUNT do
      sl.Add(IntToStr(i));
    AssertTrue('100000 adds take under 2 s', GetTickCount64 - start < 2000);
    i := 0;
    for val in sl do
    begin
      Inc(i);
      if val <> IntToStr(i) then
        Fail('order broken at ' + IntToStr(i));
    end;
    AssertEquals('count', COUNT, i);
  finally
    sl.Free;
  end;
end;

procedure TRegressionTestCase.TestStringListAddToWrappedCurlList;
var
  sl : curl.utils.stringlist.TStringList;
  list : pcurl_slist;
  val, all : String;
begin
  list := curl_slist_append(nil, 'a');
  curl_slist_append(list, 'b');
  sl := curl.utils.stringlist.TStringList.Create(list);
  try
    sl.Add('c');
    sl.Add('d');
    all := '';
    for val in sl do
      all := all + val;
    AssertEquals('items', 'abcd', all);
  finally
    sl.Free;
  end;
end;

procedure TRegressionTestCase.TestHeadersListValueWithoutSpace;
var
  headers : THeadersList;
begin
  headers := THeadersList.Create;
  try
    headers.Append('X-Compact:value');
    headers.Append('X-Url: http://host:80/path');
    AssertEquals('compact', 'value', headers.Value('x-compact'));
    AssertEquals('colon in value', 'http://host:80/path',
      headers.Value('X-Url'));
    AssertEquals('missing', '', headers.Value('X-None'));
  finally
    headers.Free;
  end;
end;

procedure TRegressionTestCase.TestCookiesListMalformedEntries;
var
  cookies : TCookiesList;
begin
  cookies := TCookiesList.Create;
  try
    cookies.Append('novalue');
    cookies.Append('k=v=w');
    AssertFalse('entry without = is not a key', cookies.Has('novalue'));
    AssertEquals('value keeps =', 'v=w', cookies.Value('k'));
    AssertEquals('format', 'k=v=w;', cookies.FormatCookie);
  finally
    cookies.Free;
  end;
end;

procedure TRegressionTestCase.TestGetSendsNoUploadBody;
var
  head : String;
begin
  head := Fetch('/echo');
  AssertTrue('GET request line', head.StartsWith('GET /echo HTTP/1.1'));
  AssertEquals('no Content-Length', '', HeaderValue(head, 'Content-Length'));
  AssertEquals('no Transfer-Encoding', '',
    HeaderValue(head, 'Transfer-Encoding'));
  AssertEquals('no Expect', '', HeaderValue(head, 'Expect'));
end;

procedure TRegressionTestCase.TestGetAfterCustomMethod;
begin
  FSession.Request.CustomMethod := 'BREW';
  AssertTrue('GET overrides custom method',
    Fetch('/echo').StartsWith('GET /echo HTTP/1.1'));
end;

procedure TRegressionTestCase.TestCustomMethodResetsToDefault;
begin
  FSession.Request.Method := TMethod.CUSTOM;
  AssertNoErrors('custom method accepted', FSession.Errors);
  AssertTrue('GET after CUSTOM',
    Fetch('/echo').StartsWith('GET /echo HTTP/1.1'));
end;

procedure TRegressionTestCase.TestHeaderKeepsNonAsciiBytes;
begin
  AssertEquals('utf-8 header', 'caf'#$C3#$A9,
    FetchHeaders('/headers/raw', 'X-Utf8'));
end;

procedure TRegressionTestCase.TestHeaderKeepsTabInValue;
begin
  AssertEquals('tab header', 'a'#9'b', FetchHeaders('/headers/raw', 'X-Tab'));
end;

procedure TRegressionTestCase.TestResolverCallbackCleared;
begin
  FSession.Request.ResolverStartCallback := @ResolverAllow;
  FSession.Request.ResolverStartCallback := nil;
  FSession.Url := 'http://localhost:' + IntToStr(FServer.Port) + '/bytes/3';
  with FSession.Get do
  try
    AssertNoErrors('request with cleared resolver callback', Errors);
    AssertEquals('content', 'abc', Content.ToString);
  finally
    Free;
  end;
  AssertEquals('cleared callback not called', 0, FResolverCalls);
end;

procedure TRegressionTestCase.TestResolverCallbackCalled;
begin
  FSession.Request.ResolverStartCallback := @ResolverAllow;
  FSession.Url := 'http://localhost:' + IntToStr(FServer.Port) + '/bytes/3';
  with FSession.Get do
  try
    AssertNoErrors('request with resolver callback', Errors);
    AssertEquals('content', 'abc', Content.ToString);
  finally
    Free;
  end;
  AssertTrue('callback called', FResolverCalls > 0);
end;

procedure TRegressionTestCase.TestSocketCallbacksCleared;
begin
  FSession.Options.Socket.SocketCreatedCallback := nil;
  FSession.Options.Socket.OpenSocketCallback := nil;
  FSession.Options.Socket.CloseSocketCallback := nil;
  AssertEquals('content', 'abcd', Fetch('/bytes/4'));
end;

procedure TRegressionTestCase.TestRepeatedGetNoGrowth;
var
  i : Integer;
  before : PtrUInt;
begin
  Fetch('/headers');
  before := GetFPCHeapStatus.CurrHeapUsed;
  for i := 1 to 20 do
    AssertEquals('content', 'headers', Fetch('/headers'));
  AssertTrue('heap does not grow with repeated requests',
    GetFPCHeapStatus.CurrHeapUsed <= before + 4096);
end;

procedure TRegressionTestCase.TestActiveSocketAfterClose;
begin
  FSession.Url := FServer.Url('/bytes/1');
  with FSession.Get do
  try
    AssertNoErrors('request', Errors);
    AssertTrue('closed connection has no active socket',
      Info.ActiveSocket = curl_socket_t(CURL_SOCKET_BAD));
  finally
    Free;
  end;
end;

procedure TRegressionTestCase.TestHeadersAfterRedirectAreFinal;
begin
  FSession.Redirect.FollowRedirects := True;
  FSession.Url := FServer.Url('/redirect/2');
  with FSession.Get do
  try
    AssertNoErrors('request', Errors);
    AssertEquals('content', 'redirected', Content.ToString);
    AssertFalse('no Location from redirect responses',
      HeadersList.Has('Location'));
    AssertEquals('final status line', '200 OK', HeadersList.Value('HTTP/1.1'));
    AssertEquals('final content length', '10',
      HeadersList.Value('Content-Length'));
  finally
    Free;
  end;
end;

initialization
  RegisterTest(TRegressionTestCase);
end.
