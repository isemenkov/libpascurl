unit wrappertestcase;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, libpascurl, curltestutils,
  container.memorybuffer, utils.datasize, curl.utils.errors_stack,
  curl.protocol, curl.session.property_module,
  curl.session.property_modules.reader, curl.session.property_modules.writer,
  curl.session.property_modules.protocols, curl.response.property_module,
  curl.response.property_modules.timeout;

type
  { Tests for the object wrapper. All transfers use file:// URLs. }
  TWrapperTestCase = class(TTestCase)
  private
    FHandle : libpascurl.CURL;
    FErrors : TErrorsStack;
    FContent : String;
    FFileName : String;
    FOutFileName : String;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestReaderUpload;
    procedure TestReaderUploadSmallBuffer;
    procedure TestWriterDownload;
    procedure TestWriterBufferSize;
    procedure TestSessionLongOption;
    procedure TestSessionOffTOption;
    procedure TestSessionBooleanOption;
    procedure TestResponseValues;
    procedure TestResponseTimeUnits;
    procedure TestProtocolsString;
    procedure TestProtocolsRestriction;
  end;

implementation

type
  TSessionModuleAccess = class(curl.session.property_module.TPropertyModule);
  TResponseModuleAccess = class(curl.response.property_module.TPropertyModule);
  TTimeoutAccess = class(TModuleTimeout);
  TProtocolsAccess = class(TModuleProtocols);
  TWriterAccess = class(TModuleWriter);

procedure TWrapperTestCase.SetUp;
var
  i : Integer;
begin
  FContent := '';
  for i := 0 to 99999 do
    FContent := FContent + Chr(Ord('a') + (i mod 26));
  FFileName := CreateTempFileWithContent(FContent);
  FOutFileName := FFileName + '.out';

  curl_global_init(CURL_GLOBAL_DEFAULT);
  FHandle := curl_easy_init;
  FErrors := TErrorsStack.Create;
end;

procedure TWrapperTestCase.TearDown;
begin
  curl_easy_cleanup(FHandle);
  FreeAndNil(FErrors);
  DeleteFile(FFileName);
  DeleteFile(FOutFileName);
  curl_global_cleanup;
end;

procedure TWrapperTestCase.TestReaderUpload;
var
  buffer : TMemoryBuffer;
  reader : TModuleReader;
begin
  buffer := TMemoryBuffer.Create;
  buffer.AppendData(FContent[1], Length(FContent));
  reader := TModuleReader.Create(FHandle, @FErrors, @buffer);
  try
    curl_easy_setopt(FHandle, CURLOPT_URL, PChar(FileUrl(FOutFileName)));
    AssertEquals('upload', Ord(CURLE_OK), Ord(curl_easy_perform(FHandle)));
    AssertEquals('uploaded content', FContent, ReadFileContent(FOutFileName));
  finally
    reader.Free;
    buffer.Free;
  end;
end;

procedure TWrapperTestCase.TestReaderUploadSmallBuffer;
var
  buffer : TMemoryBuffer;
  reader : TModuleReader;
begin
  { libcurl asks for at most CURLOPT_UPLOAD_BUFFERSIZE bytes per callback,
    so the reader has to split the data over several calls. }
  buffer := TMemoryBuffer.Create;
  buffer.AppendData(FContent[1], Length(FContent));
  reader := TModuleReader.Create(FHandle, @FErrors, @buffer);
  try
    curl_easy_setopt(FHandle, CURLOPT_UPLOAD_BUFFERSIZE, curl_long(16384));
    curl_easy_setopt(FHandle, CURLOPT_URL, PChar(FileUrl(FOutFileName)));
    AssertEquals('upload', Ord(CURLE_OK), Ord(curl_easy_perform(FHandle)));
    AssertEquals('uploaded content', FContent, ReadFileContent(FOutFileName));
  finally
    reader.Free;
    buffer.Free;
  end;
end;

procedure TWrapperTestCase.TestWriterDownload;
var
  buffer : TMemoryBuffer;
  writer : TModuleWriter;
  data : String;
begin
  buffer := TMemoryBuffer.Create;
  writer := TModuleWriter.Create(FHandle, @FErrors, @buffer);
  try
    curl_easy_setopt(FHandle, CURLOPT_URL, PChar(FileUrl(FFileName)));
    AssertEquals('download', Ord(CURLE_OK), Ord(curl_easy_perform(FHandle)));
    SetString(data, PChar(buffer.GetBufferData), buffer.GetBufferDataSize);
    AssertEquals('downloaded content', FContent, data);
  finally
    writer.Free;
    buffer.Free;
  end;
end;

procedure TWrapperTestCase.TestWriterBufferSize;
var
  buffer : TMemoryBuffer;
  writer : TModuleWriter;
  size : TDataSize;
begin
  buffer := TMemoryBuffer.Create;
  writer := TModuleWriter.Create(FHandle, @FErrors, @buffer);
  size := TDataSize.Create;
  try
    size.Kilobytes := 64;
    TWriterAccess(writer).BufferSize := size;
    AssertEquals('caller value must not be modified', 64 * 1024,
      size.ToBytes);
    AssertEquals('no setopt errors', 0, FErrors.Count);
  finally
    size.Free;
    writer.Free;
    buffer.Free;
  end;
end;

procedure TWrapperTestCase.TestSessionLongOption;
var
  module : TSessionModuleAccess;
  stream : TStringStream;
begin
  stream := TStringStream.Create('');
  module := TSessionModuleAccess.Create(FHandle, @FErrors);
  try
    curl_easy_setopt(FHandle, CURLOPT_URL, PChar(FileUrl(FFileName)));
    curl_easy_setopt(FHandle, CURLOPT_WRITEFUNCTION,
      curl_write_callback(@StringStreamWriteCallback));
    curl_easy_setopt(FHandle, CURLOPT_WRITEDATA, Pointer(stream));
    module.Option(CURLOPT_RESUME_FROM, Longint(Length(FContent) - 5));
    AssertEquals(Ord(CURLE_OK), Ord(curl_easy_perform(FHandle)));
    AssertEquals('resumed content', Copy(FContent, Length(FContent) - 4, 5),
      stream.DataString);
  finally
    module.Free;
    stream.Free;
  end;
end;

procedure TWrapperTestCase.TestSessionOffTOption;
var
  module : TSessionModuleAccess;
  stream : TStringStream;
begin
  stream := TStringStream.Create('');
  module := TSessionModuleAccess.Create(FHandle, @FErrors);
  try
    curl_easy_setopt(FHandle, CURLOPT_URL, PChar(FileUrl(FFileName)));
    curl_easy_setopt(FHandle, CURLOPT_WRITEFUNCTION,
      curl_write_callback(@StringStreamWriteCallback));
    curl_easy_setopt(FHandle, CURLOPT_WRITEDATA, Pointer(stream));
    module.Option(CURLOPT_MAXFILESIZE_LARGE, Int64(100));
    AssertEquals(Ord(CURLE_FILESIZE_EXCEEDED),
      Ord(curl_easy_perform(FHandle)));

    module.Option(CURLOPT_MAXFILESIZE_LARGE, Int64(0));
    module.Option(CURLOPT_RESUME_FROM_LARGE, Int64(Length(FContent) - 3));
    stream.Size := 0;
    AssertEquals(Ord(CURLE_OK), Ord(curl_easy_perform(FHandle)));
    AssertEquals('resumed content', Copy(FContent, Length(FContent) - 2, 3),
      stream.DataString);
  finally
    module.Free;
    stream.Free;
  end;
end;

procedure TWrapperTestCase.TestSessionBooleanOption;
var
  module : TSessionModuleAccess;
  stream : TStringStream;
begin
  stream := TStringStream.Create('');
  module := TSessionModuleAccess.Create(FHandle, @FErrors);
  try
    curl_easy_setopt(FHandle, CURLOPT_URL, PChar(FileUrl(FFileName)));
    curl_easy_setopt(FHandle, CURLOPT_WRITEFUNCTION,
      curl_write_callback(@StringStreamWriteCallback));
    curl_easy_setopt(FHandle, CURLOPT_WRITEDATA, Pointer(stream));
    module.Option(CURLOPT_NOBODY, True);
    AssertEquals(Ord(CURLE_OK), Ord(curl_easy_perform(FHandle)));
    AssertTrue('NOBODY must suppress the content',
      Pos(FContent, stream.DataString) = 0);
  finally
    module.Free;
    stream.Free;
  end;
end;

procedure TWrapperTestCase.TestResponseValues;
var
  module : TResponseModuleAccess;
  stream : TStringStream;
begin
  stream := TStringStream.Create('');
  module := TResponseModuleAccess.Create(FHandle, @FErrors);
  try
    curl_easy_setopt(FHandle, CURLOPT_URL, PChar(FileUrl(FFileName)));
    curl_easy_setopt(FHandle, CURLOPT_WRITEFUNCTION,
      curl_write_callback(@StringStreamWriteCallback));
    curl_easy_setopt(FHandle, CURLOPT_WRITEDATA, Pointer(stream));
    AssertEquals(Ord(CURLE_OK), Ord(curl_easy_perform(FHandle)));

    AssertEquals('downloaded size', Length(FContent),
      module.GetInt64Value(CURLINFO_SIZE_DOWNLOAD, CURLINFO_SIZE_DOWNLOAD_T));
    AssertEquals('effective url', FileUrl(FFileName),
      module.GetStringValue(CURLINFO_EFFECTIVE_URL));
    AssertEquals('redirect count', 0,
      module.GetLongintValue(CURLINFO_REDIRECT_COUNT));
    AssertFalse('condition unmet',
      module.GetBooleanValue(CURLINFO_CONDITION_UNMET));
    AssertEquals('no getinfo errors', 0, FErrors.Count);
  finally
    module.Free;
    stream.Free;
  end;
end;

procedure TWrapperTestCase.TestResponseTimeUnits;
var
  module : TTimeoutAccess;
  stream : TStringStream;
  usec : curl_off_t;
  total : Int64;
begin
  stream := TStringStream.Create('');
  module := TTimeoutAccess.Create(FHandle, @FErrors);
  try
    curl_easy_setopt(FHandle, CURLOPT_URL, PChar(FileUrl(FFileName)));
    curl_easy_setopt(FHandle, CURLOPT_WRITEFUNCTION,
      curl_write_callback(@StringStreamWriteCallback));
    curl_easy_setopt(FHandle, CURLOPT_WRITEDATA, Pointer(stream));
    AssertEquals(Ord(CURLE_OK), Ord(curl_easy_perform(FHandle)));

    usec := 0;
    curl_easy_getinfo(FHandle, CURLINFO_TOTAL_TIME_T, @usec);
    with module.Total do
    try
      total := ToMicroseconds;
    finally
      Free;
    end;
    AssertEquals('total time must be reported in microseconds', usec, total);
  finally
    module.Free;
    stream.Free;
  end;
end;

procedure TWrapperTestCase.TestProtocolsString;
var
  module : TProtocolsAccess;
begin
  module := TProtocolsAccess.Create(FHandle, @FErrors);
  try
    AssertEquals('', module.GetCURLProtocolsString([]));
    AssertEquals('http,https', module.GetCURLProtocolsString([PROTOCOL_HTTP,
      PROTOCOL_HTTPS]));
    AssertEquals('file', module.GetCURLProtocolName(PROTOCOL_FILE));
  finally
    module.Free;
  end;
end;

procedure TWrapperTestCase.TestProtocolsRestriction;
var
  module : TProtocolsAccess;
  stream : TStringStream;
begin
  stream := TStringStream.Create('');
  module := TProtocolsAccess.Create(FHandle, @FErrors);
  try
    curl_easy_setopt(FHandle, CURLOPT_URL, PChar(FileUrl(FFileName)));
    curl_easy_setopt(FHandle, CURLOPT_WRITEFUNCTION,
      curl_write_callback(@StringStreamWriteCallback));
    curl_easy_setopt(FHandle, CURLOPT_WRITEDATA, Pointer(stream));

    module.Allowed := [PROTOCOL_HTTP, PROTOCOL_HTTPS];
    AssertEquals('file:// must be rejected',
      Ord(CURLE_UNSUPPORTED_PROTOCOL), Ord(curl_easy_perform(FHandle)));

    module.Allowed := [PROTOCOL_FILE];
    AssertEquals('file:// must be allowed', Ord(CURLE_OK),
      Ord(curl_easy_perform(FHandle)));
  finally
    module.Free;
    stream.Free;
  end;
end;

initialization

  RegisterTest(TWrapperTestCase);

end.
