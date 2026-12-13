unit libpascurltestcase;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, libpascurl, curltestutils;

type
  { Tests for the raw libcurl bindings. Network access is not required, all
    transfers use file:// URLs. }
  TLibPasCURLTestCase = class(TTestCase)
  private
    FContent : String;
    FFileName : String;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestTypeSizes;
    procedure TestStructLayout;
    procedure TestConstantValues;
    procedure TestDeprecatedAliases;
    procedure TestVersionInfo;
    procedure TestEasyOptionApi;
    procedure TestUrlApi;
    procedure TestFileDownload;
    procedure TestGetinfoLongDoesNotOverflow;
    procedure TestOffTOptions;
    procedure TestMultiInterface;
    procedure TestHeaderApi;
    procedure TestWebSocketMeta;
  end;

implementation

type
  { Guards around a value written by curl_easy_getinfo / curl_multi_timeout,
    to detect writes wider than the declared type. }
  TLongCanary = packed record
    Before : Int64;
    Value : curl_long;
    After : Int64;
  end;

const
  GUARD_VALUE = Int64($5A5A5A5A5A5A5A5A);

procedure TLibPasCURLTestCase.SetUp;
var
  i : Integer;
begin
  FContent := '';
  for i := 0 to 999 do
    FContent := FContent + IntToStr(i mod 10);
  FFileName := CreateTempFileWithContent(FContent);
  AssertEquals('curl_global_init', Ord(CURLE_OK),
    Ord(curl_global_init(CURL_GLOBAL_DEFAULT)));
end;

procedure TLibPasCURLTestCase.TearDown;
begin
  DeleteFile(FFileName);
  curl_global_cleanup;
end;

procedure TLibPasCURLTestCase.TestTypeSizes;
begin
  AssertEquals('curl_off_t', 8, SizeOf(curl_off_t));
  AssertEquals('size_t', SizeOf(Pointer), SizeOf(size_t));
  {$IFDEF WINDOWS}
  AssertEquals('long', 4, SizeOf(curl_long));
  {$ELSE}
  AssertEquals('long', SizeOf(Pointer), SizeOf(curl_long));
  {$ENDIF}
  AssertEquals('CURLcode', 4, SizeOf(CURLcode));
  AssertEquals('CURLoption', 4, SizeOf(CURLoption));
  AssertEquals('CURLINFO', 4, SizeOf(CURLINFO));
  AssertEquals('CURLMcode', 4, SizeOf(CURLMcode));
  AssertEquals('CURLversion', 4, SizeOf(CURLversion));
end;

procedure TLibPasCURLTestCase.TestStructLayout;
var
  msg : CURLMsg_rec;
  ver : curl_version_info_data;
  hsts : curl_hstsentry;
begin
  { union in CURLMsg must follow the easy handle directly }
  AssertEquals('CURLMsg.data offset', 2 * SizeOf(Pointer),
    PtrUInt(@msg.result) - PtrUInt(@msg));
  AssertEquals('CURLMsg size', 3 * SizeOf(Pointer), SizeOf(CURLMsg_rec));

  AssertEquals('curl_waitfd size', SizeOf(curl_socket_t) + 4,
    SizeOf(curl_waitfd));

  {$IFDEF CPU64}
  AssertEquals('curl_blob size', 24, SizeOf(curl_blob));
  AssertEquals('curl_header size', 48, SizeOf(curl_header));
  AssertEquals('curl_ws_frame size', 32, SizeOf(curl_ws_frame));
  AssertEquals('curl_index size', 16, SizeOf(curl_index));
  AssertEquals('curl_hstsentry.expire offset', 17,
    PtrUInt(@hsts.expire) - PtrUInt(@hsts));
  {$IFNDEF WINDOWS}
  AssertEquals('curl_httppost size', 112, SizeOf(curl_httppost));
  AssertEquals('curl_version_info_data.libz_version offset', 56,
    PtrUInt(@ver.libz_version) - PtrUInt(@ver));
  AssertEquals('curl_version_info_data size', 216,
    SizeOf(curl_version_info_data));
  {$ENDIF}
  {$ENDIF}
end;

procedure TLibPasCURLTestCase.TestConstantValues;
begin
  AssertEquals(60, Ord(CURLE_PEER_FAILED_VERIFICATION));
  AssertEquals(98, Ord(CURLE_SSL_CLIENTCERT));
  AssertEquals(101, Ord(CURLE_ECH_REQUIRED));
  AssertEquals(102, Ord(CURL_LAST));

  AssertEquals(10305, Ord(CURLOPT_AWS_SIGV4));
  AssertEquals(10318, Ord(CURLOPT_PROTOCOLS_STR));
  AssertEquals(40309, Ord(CURLOPT_CAINFO_BLOB));
  AssertEquals(20312, Ord(CURLOPT_PREREQFUNCTION));
  AssertEquals(10332, Ord(CURLOPT_HTTPSIG_HEADERS));
  AssertEquals(290, Ord(CURLOPT_MAIL_RCPT_ALLOWFAILS));

  AssertEquals($100000 + 60, Ord(CURLINFO_REFERER));
  AssertEquals($600000 + 63, Ord(CURLINFO_XFER_ID));
  AssertEquals($600000 + 71, Ord(CURLINFO_SIZE_DELIVERED));
  AssertEquals(71, Ord(CURLINFO_LASTONE));

  AssertEquals(11, Ord(CURLM_ABORTED_BY_CALLBACK));
  AssertEquals(12, Ord(CURLM_UNRECOVERABLE_POLL));
  AssertEquals(21, Ord(CURLMOPT_QUICK_EXIT));

  AssertEquals(32, Ord(CURLUE_BACKSLASH));
  AssertEquals(11, Ord(CURLVERSION_NOW));
  AssertEquals(14, Ord(CURLSSLBACKEND_RUSTLS));
  AssertEquals(3, Ord(CURLPROXY_HTTPS2));
  AssertEquals(8, Ord(CURLPROXY_HTTPS3));
  AssertEquals(31, Ord(CURL_HTTP_VERSION_3ONLY));
  AssertEquals(7, Ord(CURL_LOCK_DATA_HSTS));

  AssertEquals(10 * 1024 * 1024, CURL_MAX_READ_SIZE);
  AssertEquals(Int64($FFFFFFEF) and not Int64(CURLAUTH_HTTPSIG),
    Int64(CURLAUTH_ANY));
  AssertEquals(Int64($FFFFFFFF), Int64(CURLPROTO_ALL));
  AssertEquals(Int64($FFFFFFFF), Int64(CURLSSH_AUTH_ANY));
end;

procedure TLibPasCURLTestCase.TestDeprecatedAliases;
begin
  AssertTrue(CURLE_SSL_CACERT = CURLE_PEER_FAILED_VERIFICATION);
  AssertTrue(CURLE_TELNET_OPTION_SYNTAX = CURLE_SETOPT_OPTION_SYNTAX);
  AssertTrue(CURLE_LDAP_INVALID_URL = CURLE_OBSOLETE62);
  AssertTrue(CURLE_CONV_FAILED = CURLE_OBSOLETE75);
  AssertTrue(CURLE_CONV_REQD = CURLE_OBSOLETE76);
  AssertTrue(CURLOPT_MAIL_RCPT_ALLLOWFAILS = CURLOPT_MAIL_RCPT_ALLOWFAILS);
  AssertTrue(CURLOPT_FTP_RESPONSE_TIMEOUT = CURLOPT_SERVER_RESPONSE_TIMEOUT);
  AssertTrue(CURLOPT_PROGRESSDATA = CURLOPT_XFERINFODATA);
  AssertTrue(CURLOPT_ENCODING = CURLOPT_ACCEPT_ENCODING);
  AssertEquals(9999, Ord(CURLOPT_OBSOLETE40));
  AssertEquals(9999, Ord(CURLOPT_OBSOLETE72));
end;

procedure TLibPasCURLTestCase.TestVersionInfo;
var
  info : pcurl_version_info_data;
begin
  info := curl_version_info(CURLVERSION_NOW);
  AssertTrue('curl_version_info returned nil', info <> nil);
  AssertTrue('version string', (info^.version <> nil) and
    (StrLen(info^.version) > 0));
  AssertTrue('curl_version must mention the library version',
    Pos(String(info^.version), String(curl_version)) > 0);
  AssertTrue('protocols list', (info^.protocols <> nil) and
    (info^.protocols^ <> nil));
  AssertTrue('version_num matches version string',
    Format('%d.%d.%d', [(info^.version_num shr 16) and $FF,
    (info^.version_num shr 8) and $FF, info^.version_num and $FF]) =
    Copy(String(info^.version), 1, Length(Format('%d.%d.%d',
    [(info^.version_num shr 16) and $FF, (info^.version_num shr 8) and $FF,
    info^.version_num and $FF]))));
  if info^.age >= CURLVERSION_ELEVENTH then
    AssertTrue('feature_names', (info^.feature_names <> nil) and
      (info^.feature_names^ <> nil));
end;

procedure TLibPasCURLTestCase.TestEasyOptionApi;
var
  opt : pcurl_easyoption;
begin
  opt := curl_easy_option_by_name('URL');
  AssertTrue('URL option', opt <> nil);
  AssertTrue('URL option id', opt^.id = CURLOPT_URL);
  AssertTrue('URL option type', opt^.easytype = CURLOT_STRING);

  opt := curl_easy_option_by_id(CURLOPT_PROTOCOLS_STR);
  AssertTrue('PROTOCOLS_STR option', opt <> nil);
  AssertEquals('PROTOCOLS_STR', String(opt^.name));

  opt := curl_easy_option_by_name('MAIL_RCPT_ALLLOWFAILS');
  AssertTrue('alias option', opt <> nil);
  AssertTrue('alias flag', (opt^.flags and CURLOT_FLAG_ALIAS) <> 0);
  AssertTrue('alias id', opt^.id = CURLOPT_MAIL_RCPT_ALLOWFAILS);
end;

procedure TLibPasCURLTestCase.TestUrlApi;
var
  url : PCURLU;
  part : PChar;
begin
  url := curl_url;
  try
    AssertEquals(Ord(CURLUE_OK), Ord(curl_url_set(url, CURLUPART_URL,
      'https://user@example.com:8080/path?q=1#frag', 0)));

    part := nil;
    AssertEquals(Ord(CURLUE_OK), Ord(curl_url_get(url, CURLUPART_HOST,
      @part, 0)));
    AssertEquals('example.com', String(part));
    curl_free(part);

    part := nil;
    AssertEquals(Ord(CURLUE_OK), Ord(curl_url_get(url, CURLUPART_PORT,
      @part, 0)));
    AssertEquals('8080', String(part));
    curl_free(part);

    AssertEquals(Ord(CURLUE_BAD_PORT_NUMBER), Ord(curl_url_set(url,
      CURLUPART_PORT, 'notaport', 0)));
    AssertTrue('curl_url_strerror', StrLen(curl_url_strerror(
      CURLUE_BAD_PORT_NUMBER)) > 0);
  finally
    curl_url_cleanup(url);
  end;
end;

procedure TLibPasCURLTestCase.TestFileDownload;
var
  handle : CURL;
  stream : TStringStream;
  size, xferid : curl_off_t;
  usec : curl_off_t;
begin
  stream := TStringStream.Create('');
  handle := curl_easy_init;
  try
    curl_easy_setopt(handle, CURLOPT_URL, PChar(FileUrl(FFileName)));
    curl_easy_setopt(handle, CURLOPT_WRITEFUNCTION,
      curl_write_callback(@StringStreamWriteCallback));
    curl_easy_setopt(handle, CURLOPT_WRITEDATA, Pointer(stream));

    AssertEquals('perform', Ord(CURLE_OK), Ord(curl_easy_perform(handle)));
    AssertEquals('content', FContent, stream.DataString);

    size := -1;
    AssertEquals(Ord(CURLE_OK), Ord(curl_easy_getinfo(handle,
      CURLINFO_SIZE_DOWNLOAD_T, @size)));
    AssertEquals('downloaded size', Length(FContent), size);

    usec := -1;
    AssertEquals(Ord(CURLE_OK), Ord(curl_easy_getinfo(handle,
      CURLINFO_TOTAL_TIME_T, @usec)));
    AssertTrue('total time', (usec >= 0) and (usec < 60 * 1000000));

    xferid := -1;
    AssertEquals(Ord(CURLE_OK), Ord(curl_easy_getinfo(handle,
      CURLINFO_XFER_ID, @xferid)));
    AssertTrue('transfer id', xferid >= 0);
  finally
    curl_easy_cleanup(handle);
    stream.Free;
  end;
end;

procedure TLibPasCURLTestCase.TestGetinfoLongDoesNotOverflow;
var
  handle : CURL;
  stream : TStringStream;
  canary : TLongCanary;
begin
  stream := TStringStream.Create('');
  handle := curl_easy_init;
  try
    curl_easy_setopt(handle, CURLOPT_URL, PChar(FileUrl(FFileName)));
    curl_easy_setopt(handle, CURLOPT_WRITEFUNCTION,
      curl_write_callback(@StringStreamWriteCallback));
    curl_easy_setopt(handle, CURLOPT_WRITEDATA, Pointer(stream));
    AssertEquals(Ord(CURLE_OK), Ord(curl_easy_perform(handle)));

    canary.Before := GUARD_VALUE;
    canary.Value := -1;
    canary.After := GUARD_VALUE;
    AssertEquals(Ord(CURLE_OK), Ord(curl_easy_getinfo(handle,
      CURLINFO_HEADER_SIZE, @canary.Value)));
    AssertEquals('before guard', GUARD_VALUE, canary.Before);
    AssertEquals('after guard', GUARD_VALUE, canary.After);
    AssertTrue('header size', canary.Value >= 0);
  finally
    curl_easy_cleanup(handle);
    stream.Free;
  end;
end;

procedure TLibPasCURLTestCase.TestOffTOptions;
var
  handle : CURL;
  stream : TStringStream;
begin
  stream := TStringStream.Create('');
  handle := curl_easy_init;
  try
    curl_easy_setopt(handle, CURLOPT_URL, PChar(FileUrl(FFileName)));
    curl_easy_setopt(handle, CURLOPT_WRITEFUNCTION,
      curl_write_callback(@StringStreamWriteCallback));
    curl_easy_setopt(handle, CURLOPT_WRITEDATA, Pointer(stream));

    curl_easy_setopt(handle, CURLOPT_RESUME_FROM_LARGE, curl_off_t(990));
    AssertEquals('resume perform', Ord(CURLE_OK),
      Ord(curl_easy_perform(handle)));
    AssertEquals('resumed content', Copy(FContent, 991, 10),
      stream.DataString);

    stream.Size := 0;
    curl_easy_setopt(handle, CURLOPT_RESUME_FROM_LARGE, curl_off_t(0));
    curl_easy_setopt(handle, CURLOPT_MAXFILESIZE_LARGE, curl_off_t(10));
    AssertEquals('max file size', Ord(CURLE_FILESIZE_EXCEEDED),
      Ord(curl_easy_perform(handle)));
  finally
    curl_easy_cleanup(handle);
    stream.Free;
  end;
end;

procedure TLibPasCURLTestCase.TestMultiInterface;
var
  multi : CURLM;
  handle : CURL;
  handles : pCURL;
  stream : TStringStream;
  running, numfds, queued, guard : Integer;
  msg : pCURLMsg_rec;
  timeout : TLongCanary;
  value : curl_off_t;
begin
  stream := TStringStream.Create('');
  multi := curl_multi_init;
  handle := curl_easy_init;
  try
    curl_easy_setopt(handle, CURLOPT_URL, PChar(FileUrl(FFileName)));
    curl_easy_setopt(handle, CURLOPT_WRITEFUNCTION,
      curl_write_callback(@StringStreamWriteCallback));
    curl_easy_setopt(handle, CURLOPT_WRITEDATA, Pointer(stream));
    AssertEquals(Ord(CURLM_OK), Ord(curl_multi_add_handle(multi, handle)));

    handles := curl_multi_get_handles(multi);
    AssertTrue('handles array', handles <> nil);
    AssertTrue('first handle', handles[0] = handle);
    AssertTrue('array terminator', handles[1] = nil);
    curl_free(handles);

    value := -1;
    AssertEquals(Ord(CURLM_OK), Ord(curl_multi_get_offt(multi,
      CURLMINFO_XFERS_ADDED, @value)));
    AssertEquals('transfers added', 1, value);

    timeout.Before := GUARD_VALUE;
    timeout.After := GUARD_VALUE;
    AssertEquals(Ord(CURLM_OK), Ord(curl_multi_timeout(multi,
      @timeout.Value)));
    AssertEquals('timeout before guard', GUARD_VALUE, timeout.Before);
    AssertEquals('timeout after guard', GUARD_VALUE, timeout.After);

    running := 1;
    guard := 0;
    while (running > 0) and (guard < 1000) do
    begin
      AssertEquals(Ord(CURLM_OK), Ord(curl_multi_perform(multi, @running)));
      if running > 0 then
        AssertEquals(Ord(CURLM_OK), Ord(curl_multi_poll(multi, nil, 0, 100,
          @numfds)));
      Inc(guard);
    end;
    AssertEquals('transfer finished', 0, running);

    msg := curl_multi_info_read(multi, @queued);
    AssertTrue('message', msg <> nil);
    AssertTrue('message kind', msg^.msg = CURLMSG_DONE);
    AssertTrue('message handle', msg^.easy_handle = handle);
    AssertEquals('message result', Ord(CURLE_OK), Ord(msg^.result));
    AssertEquals('content', FContent, stream.DataString);

    AssertEquals(Ord(CURLM_OK), Ord(curl_multi_remove_handle(multi, handle)));
  finally
    curl_easy_cleanup(handle);
    curl_multi_cleanup(multi);
    stream.Free;
  end;
end;

procedure TLibPasCURLTestCase.TestHeaderApi;
var
  handle : CURL;
  stream : TStringStream;
  header : pcurl_header;
  res : CURLHcode;
begin
  stream := TStringStream.Create('');
  handle := curl_easy_init;
  try
    header := nil;
    AssertEquals('no request yet', Ord(CURLHE_NOHEADERS),
      Ord(curl_easy_header(handle, 'Content-Length', 0, CURLH_HEADER, -1,
      @header)));

    curl_easy_setopt(handle, CURLOPT_URL, PChar(FileUrl(FFileName)));
    curl_easy_setopt(handle, CURLOPT_WRITEFUNCTION,
      curl_write_callback(@StringStreamWriteCallback));
    curl_easy_setopt(handle, CURLOPT_WRITEDATA, Pointer(stream));
    curl_easy_setopt(handle, CURLOPT_NOBODY, curl_long(1));
    AssertEquals(Ord(CURLE_OK), Ord(curl_easy_perform(handle)));

    res := curl_easy_header(handle, 'Content-Length', 0, CURLH_HEADER, -1,
      @header);
    if res = CURLHE_OK then
    begin
      AssertTrue('header name', header^.name <> nil);
      AssertEquals('header value', IntToStr(Length(FContent)),
        String(header^.value));
      AssertEquals('header amount', 1, header^.amount);
    end else
      AssertTrue('unexpected header result',
        res in [CURLHE_MISSING, CURLHE_NOHEADERS]);

    AssertTrue('nextheader on bad origin', curl_easy_nextheader(handle,
      0, -1, nil) = nil);
  finally
    curl_easy_cleanup(handle);
    stream.Free;
  end;
end;

procedure TLibPasCURLTestCase.TestWebSocketMeta;
var
  handle : CURL;
begin
  handle := curl_easy_init;
  try
    AssertTrue('ws meta outside websocket transfer',
      curl_ws_meta(handle) = nil);
  finally
    curl_easy_cleanup(handle);
  end;
end;

initialization

  RegisterTest(TLibPasCURLTestCase);

end.
