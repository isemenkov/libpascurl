unit httpsessiontestcase;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, libpascurl, testhttpserver,
  curl.http.session, curl.http.request.method, curl.http.auth_methods,
  curl.http.response.status_code, curl.http.response.http_version,
  curl.utils.errors_stack, utils.timeinterval, utils.datasize;

type
  THTTPSessionTestCase = class(TTestCase)
  private
    FServer : TTestHTTPServer;
    FSession : THTTP.TSession;
    procedure AssertNoErrors (const AMessage : String; AErrors : TErrorsStack);
    procedure AssertHasError (const AMessage : String; AErrors : TErrorsStack;
      ACode : CURLcode);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestGetContent;
    procedure TestLargeContent;
    procedure TestEmptyContent;
    procedure TestStatusCode;
    procedure TestFailOnError;
    procedure TestRequestEcho;
    procedure TestUserAgentAndReferer;
    procedure TestRedirectNotFollowed;
    procedure TestRedirectFollowed;
    procedure TestBasicAuth;
    procedure TestBasicAuthMissing;
    procedure TestResponseHeaders;
    procedure TestResponseContentInfo;
    procedure TestHttpVersion;
    procedure TestConnectionInfo;
    procedure TestTimings;
    procedure TestSpeedAndRequestSize;
    procedure TestCookiesReceived;
    procedure TestCookiesSentBack;
    procedure TestSessionReuse;
    procedure TestOptionSettersAccepted;
    procedure TestConnectionRefused;
    procedure TestUnsupportedProtocol;
    procedure TestMalformedUrl;
  end;

implementation

function Micro (AValue : TTimeInterval) : Int64;
begin
  try
    Result := AValue.ToMicroseconds;
  finally
    AValue.Free;
  end;
end;

function Bytes (AValue : TDataSize) : Int64;
begin
  try
    Result := AValue.ToBytes;
  finally
    AValue.Free;
  end;
end;

function Pattern (ALength : Integer) : String;
var
  i : Integer;
begin
  SetLength(Result, ALength);
  for i := 1 to ALength do
    Result[i] := Chr(Ord('a') + ((i - 1) mod 26));
end;

procedure THTTPSessionTestCase.SetUp;
begin
  FServer := TTestHTTPServer.Create;
  FSession := THTTP.TSession.Create;
end;

procedure THTTPSessionTestCase.TearDown;
begin
  FreeAndNil(FSession);
  FreeAndNil(FServer);
end;

procedure THTTPSessionTestCase.AssertNoErrors (const AMessage : String;
  AErrors : TErrorsStack);
var
  messages, msg : String;
begin
  messages := '';
  for msg in AErrors do
    messages := messages + msg + '; ';
  AssertEquals(AMessage + ': ' + messages, 0, AErrors.Count);
end;

procedure THTTPSessionTestCase.AssertHasError (const AMessage : String;
  AErrors : TErrorsStack; ACode : CURLcode);
var
  msg : String;
begin
  for msg in AErrors do
    if msg = ErrorsMessages[ACode] then
      Exit;
  Fail(AMessage + ': expected error "' + ErrorsMessages[ACode] + '"');
end;

procedure THTTPSessionTestCase.TestGetContent;
var
  response : THTTP.TResponse;
begin
  FSession.Url := FServer.Url('/bytes/1000');
  response := FSession.Get;
  try
    AssertNoErrors('get', response.Errors);
    AssertEquals('status', Ord(HTTP_OK), Ord(response.Header.ResponseCode));
    AssertEquals('content', Pattern(1000), response.Content.ToString);
    AssertEquals('buffer length', 1000, Bytes(response.Content.BufferLength));
    AssertEquals('requests', 1, FServer.RequestCount);
  finally
    response.Free;
  end;
end;

procedure THTTPSessionTestCase.TestLargeContent;
var
  response : THTTP.TResponse;
begin
  FSession.Url := FServer.Url('/bytes/1048576');
  response := FSession.Get;
  try
    AssertNoErrors('get', response.Errors);
    AssertEquals('downloaded', 1048576,
      Bytes(response.Content.DownloadedSize));
    AssertEquals('content', Pattern(1048576), response.Content.ToString);
  finally
    response.Free;
  end;
end;

procedure THTTPSessionTestCase.TestEmptyContent;
var
  response : THTTP.TResponse;
begin
  FSession.Url := FServer.Url('/bytes/0');
  response := FSession.Get;
  try
    AssertNoErrors('get', response.Errors);
    AssertEquals('content', '', response.Content.ToString);
  finally
    response.Free;
  end;
end;

procedure THTTPSessionTestCase.TestStatusCode;
var
  response : THTTP.TResponse;
begin
  FSession.Url := FServer.Url('/status/404');
  response := FSession.Get;
  try
    AssertNoErrors('get', response.Errors);
    AssertEquals('status', Ord(HTTP_NOT_FOUND),
      Ord(response.Header.ResponseCode));
    AssertEquals('content', 'status 404', response.Content.ToString);
  finally
    response.Free;
  end;
end;

procedure THTTPSessionTestCase.TestFailOnError;
var
  response : THTTP.TResponse;
begin
  FSession.FailOnError := True;
  FSession.Url := FServer.Url('/status/500');
  response := FSession.Get;
  try
    AssertHasError('fail on error', response.Errors,
      CURLE_HTTP_RETURNED_ERROR);
    AssertEquals('status', Ord(HTTP_INTERNAL_SERVER_ERROR),
      Ord(response.Header.ResponseCode));
  finally
    response.Free;
  end;
end;

procedure THTTPSessionTestCase.TestRequestEcho;
var
  response : THTTP.TResponse;
  content : String;
begin
  FSession.Url := FServer.Url('/echo');
  response := FSession.Get;
  try
    AssertNoErrors('get', response.Errors);
    content := response.Content.ToString;
    AssertTrue('request line: ' + content,
      content.StartsWith('GET /echo HTTP/1.1'#13#10));
    AssertEquals('host', Format('127.0.0.1:%d', [FServer.Port]),
      HeaderValue(content, 'Host'));
    AssertEquals('method', Ord(TMethod.GET), Ord(response.Request.Method));
    AssertEquals('url', FServer.Url('/echo'), response.Request.Url);
  finally
    response.Free;
  end;
end;

procedure THTTPSessionTestCase.TestUserAgentAndReferer;
var
  response : THTTP.TResponse;
  content : String;
begin
  FSession.Options.UserAgent := 'libpascurl-test/1.0';
  FSession.Options.Referer := 'http://referer.test/';
  FSession.Url := FServer.Url('/echo');
  response := FSession.Get;
  try
    AssertNoErrors('get', response.Errors);
    content := response.Content.ToString;
    AssertEquals('user agent', 'libpascurl-test/1.0',
      HeaderValue(content, 'User-Agent'));
    AssertEquals('referer', 'http://referer.test/',
      HeaderValue(content, 'Referer'));
  finally
    response.Free;
  end;
end;

procedure THTTPSessionTestCase.TestRedirectNotFollowed;
var
  response : THTTP.TResponse;
begin
  FSession.Url := FServer.Url('/redirect/2');
  response := FSession.Get;
  try
    AssertNoErrors('get', response.Errors);
    AssertEquals('status', Ord(HTTP_FOUND), Ord(response.Header.ResponseCode));
    AssertEquals('redirect url', FServer.Url('/redirect/1'),
      response.Redirect.Url);
    AssertEquals('redirect count', 0, response.Redirect.Count);
    AssertFalse('is redirected', response.Redirect.IsRedirected);
    AssertEquals('requests', 1, FServer.RequestCount);
  finally
    response.Free;
  end;
end;

procedure THTTPSessionTestCase.TestRedirectFollowed;
var
  response : THTTP.TResponse;
begin
  FSession.Redirect.FollowRedirects := True;
  FSession.Url := FServer.Url('/redirect/3');
  response := FSession.Get;
  try
    AssertNoErrors('get', response.Errors);
    AssertEquals('status', Ord(HTTP_OK), Ord(response.Header.ResponseCode));
    AssertEquals('content', 'redirected', response.Content.ToString);
    AssertEquals('redirect count', 3, response.Redirect.Count);
    AssertTrue('is redirected', response.Redirect.IsRedirected);
    AssertEquals('effective url', FServer.Url('/redirect/0'),
      response.Request.Url);
    AssertEquals('requests', 4, FServer.RequestCount);
  finally
    response.Free;
  end;
end;

procedure THTTPSessionTestCase.TestBasicAuth;
var
  response : THTTP.TResponse;
begin
  FSession.Auth.Username := 'user';
  FSession.Auth.Password := 'pass';
  FSession.Auth.AuthMethod := [AUTH_BASIC];
  FSession.Url := FServer.Url('/auth/basic');
  response := FSession.Get;
  try
    AssertNoErrors('get', response.Errors);
    AssertEquals('status', Ord(HTTP_OK), Ord(response.Header.ResponseCode));
    AssertEquals('content', 'authorized', response.Content.ToString);
  finally
    response.Free;
  end;
end;

procedure THTTPSessionTestCase.TestBasicAuthMissing;
var
  response : THTTP.TResponse;
begin
  FSession.Url := FServer.Url('/auth/basic');
  response := FSession.Get;
  try
    AssertNoErrors('get', response.Errors);
    AssertEquals('status', Ord(HTTP_UNAUTHORIZED),
      Ord(response.Header.ResponseCode));
  finally
    response.Free;
  end;
end;

procedure THTTPSessionTestCase.TestResponseHeaders;
var
  response : THTTP.TResponse;
begin
  FSession.Url := FServer.Url('/headers');
  response := FSession.Get;
  try
    AssertNoErrors('get', response.Errors);
    AssertEquals('status line', '200 OK',
      response.HeadersList.Value('HTTP/1.1'));
    AssertEquals('x-test-one', 'first', response.HeadersList.Value('X-Test-One'));
    AssertEquals('x-test-two', 'second value',
      response.HeadersList.Value('x-test-two'));
    AssertEquals('content-length', '7',
      response.HeadersList.Value('Content-Length'));
    AssertFalse('missing', response.HeadersList.Has('X-Missing'));
    AssertTrue('header size', Bytes(response.Header.Length) > 0);
  finally
    response.Free;
  end;
end;

procedure THTTPSessionTestCase.TestResponseContentInfo;
var
  response : THTTP.TResponse;
begin
  FSession.Url := FServer.Url('/bytes/123');
  response := FSession.Get;
  try
    AssertNoErrors('get', response.Errors);
    AssertEquals('content type', 'text/plain', response.Content.ContentType);
    AssertEquals('header content type', 'text/plain',
      response.Header.ContentType);
    AssertEquals('content length', 123, Bytes(response.Content.ContentLength));
    AssertEquals('downloaded', 123, Bytes(response.Content.DownloadedSize));
  finally
    response.Free;
  end;
end;

procedure THTTPSessionTestCase.TestHttpVersion;
var
  response : THTTP.TResponse;
begin
  FSession.Url := FServer.Url('/bytes/1');
  response := FSession.Get;
  try
    AssertNoErrors('get', response.Errors);
    AssertEquals('version', Ord(HTTP_1_1), Ord(response.Header.HTTPVersion));
  finally
    response.Free;
  end;
end;

procedure THTTPSessionTestCase.TestConnectionInfo;
var
  response : THTTP.TResponse;
begin
  FSession.Url := FServer.Url('/bytes/1');
  response := FSession.Get;
  try
    AssertNoErrors('get', response.Errors);
    AssertEquals('connected ip', '127.0.0.1', response.Info.ConnectedIP);
    AssertEquals('connected port', FServer.Port, response.Info.ConnectedPort);
    AssertEquals('local ip', '127.0.0.1', response.Info.LocalIP);
    AssertTrue('local port', response.Info.LocalPort > 0);
    AssertEquals('connections', 1, response.Info.ConnectionsCount);
  finally
    response.Free;
  end;
end;

procedure THTTPSessionTestCase.TestTimings;
var
  response : THTTP.TResponse;
  total, connect, start : Int64;
begin
  FSession.Url := FServer.Url('/delay/200');
  response := FSession.Get;
  try
    AssertNoErrors('get', response.Errors);
    total := Micro(response.Timeout.Total);
    connect := Micro(response.Timeout.Connect);
    start := Micro(response.Timeout.StartTransfer);
    AssertTrue('total covers server delay', total >= 200000);
    AssertTrue('connect <= start transfer', connect <= start);
    AssertTrue('start transfer <= total', start <= total);
    AssertTrue('name lookup <= connect',
      Micro(response.Timeout.NameLookup) <= connect);
  finally
    response.Free;
  end;
end;

procedure THTTPSessionTestCase.TestSpeedAndRequestSize;
var
  response : THTTP.TResponse;
begin
  FSession.Url := FServer.Url('/bytes/65536');
  response := FSession.Get;
  try
    AssertNoErrors('get', response.Errors);
    AssertTrue('download speed', Bytes(response.Speed.Download) > 0);
    AssertTrue('request size', Bytes(response.Request.Length) > 0);
  finally
    response.Free;
  end;
end;

procedure THTTPSessionTestCase.TestCookiesReceived;
var
  response : THTTP.TResponse;
begin
  FSession.Cookie.StoredFilename := '';
  FSession.Url := FServer.Url('/cookie/set?session=abc123');
  response := FSession.Get;
  try
    AssertNoErrors('get', response.Errors);
    AssertEquals('set-cookie header', 'session=abc123; Path=/',
      response.HeadersList.Value('Set-Cookie'));
    AssertTrue('cookie list', response.CookiesList.Has('session'));
    AssertEquals('cookie value', 'abc123',
      response.CookiesList.Value('session'));
  finally
    response.Free;
  end;
end;

procedure THTTPSessionTestCase.TestCookiesSentBack;
var
  response : THTTP.TResponse;
begin
  FSession.Cookie.StoredFilename := '';
  FSession.Url := FServer.Url('/cookie/set?session=abc123');
  FSession.Get.Free;

  FSession.Url := FServer.Url('/cookie/get');
  response := FSession.Get;
  try
    AssertNoErrors('get', response.Errors);
    AssertEquals('cookie header', 'session=abc123', response.Content.ToString);
  finally
    response.Free;
  end;
end;

procedure THTTPSessionTestCase.TestSessionReuse;
var
  response : THTTP.TResponse;
begin
  FSession.Url := FServer.Url('/headers');
  FSession.Get.Free;

  FSession.Url := FServer.Url('/bytes/5');
  response := FSession.Get;
  try
    AssertNoErrors('second get', response.Errors);
    AssertEquals('content of second request only', 'abcde',
      response.Content.ToString);
    AssertFalse('headers of second request only',
      response.HeadersList.Has('X-Test-One'));
    AssertEquals('content length', '5',
      response.HeadersList.Value('Content-Length'));
  finally
    response.Free;
  end;
end;

procedure THTTPSessionTestCase.TestOptionSettersAccepted;
var
  interval : TTimeInterval;
  response : THTTP.TResponse;
begin
  interval := TTimeInterval.Create;
  try
    interval.Seconds := 60;
    FSession.DNS.CacheTimeout := interval;
    FSession.TCP.KeepAliveIdle := interval;
    FSession.TCP.KeepAliveInterval := interval;
  finally
    interval.Free;
  end;
  FSession.DNS.GlobalCache := False;
  FSession.TCP.NoDelay := True;
  FSession.TCP.KeepAlive := True;
  FSession.Options.AutoReferer := True;
  FSession.Options.TransferEncoding := True;
  FSession.Options.PathAsIs := True;
  FSession.KeepSendingOnError := True;
  FSession.Cookie.NewSession := True;
  FSession.Proxy.HTTPProxyTunnel := False;
  AssertNoErrors('setters', FSession.Errors);

  FSession.Url := FServer.Url('/bytes/3');
  response := FSession.Get;
  try
    AssertNoErrors('get', response.Errors);
    AssertEquals('content', 'abc', response.Content.ToString);
  finally
    response.Free;
  end;
end;

procedure THTTPSessionTestCase.TestConnectionRefused;
var
  url : String;
  response : THTTP.TResponse;
begin
  url := FServer.Url('/');
  FreeAndNil(FServer);

  FSession.Url := url;
  response := FSession.Get;
  try
    AssertHasError('refused', response.Errors, CURLE_COULDNT_CONNECT);
    AssertEquals('status', Ord(HTTP_STATUS_UNKNOWN),
      Ord(response.Header.ResponseCode));
    AssertEquals('content', '', response.Content.ToString);
    AssertFalse('headers', response.HeadersList.Has('Content-Length'));
  finally
    response.Free;
  end;
end;

procedure THTTPSessionTestCase.TestUnsupportedProtocol;
var
  response : THTTP.TResponse;
begin
  FSession.Url := 'ftp://127.0.0.1:1/';
  response := FSession.Get;
  try
    AssertHasError('ftp disallowed', response.Errors,
      CURLE_UNSUPPORTED_PROTOCOL);
  finally
    response.Free;
  end;
end;

procedure THTTPSessionTestCase.TestMalformedUrl;
var
  response : THTTP.TResponse;
begin
  FSession.Url := 'http://';
  response := FSession.Get;
  try
    AssertHasError('malformed', response.Errors, CURLE_URL_MALFORMAT);
  finally
    response.Free;
  end;
end;

initialization
  RegisterTest(THTTPSessionTestCase);
end.
