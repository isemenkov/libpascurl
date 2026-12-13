program libpascurl_benchmark;

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF} SysUtils, DateUtils, libpascurl,
  curl.utils.stringlist, curl.utils.headers_list, curl.utils.cookies_list,
  curl.utils.errors_stack, curl.http.session, testhttpserver;

type
  TBenchProc = procedure (N : Integer);

var
  OldMM, CountingMM : TMemoryManager;
  AllocCount : QWord = 0;
  Sink : Int64 = 0;
  Server : TTestHTTPServer;

function CountingGetMem(Size : PtrUInt) : Pointer;
begin
  Inc(AllocCount);
  Result := OldMM.GetMem(Size);
end;

function CountingAllocMem(Size : PtrUInt) : Pointer;
begin
  Inc(AllocCount);
  Result := OldMM.AllocMem(Size);
end;

function FilledStringList(N : Integer) : curl.utils.stringlist.TStringList;
var
  i : Integer;
begin
  Result := curl.utils.stringlist.TStringList.Create;
  for i := 1 to N do
    Result.Add('item');
end;

procedure BenchStringListAdd(N : Integer);
begin
  FilledStringList(N).Free;
end;

procedure BenchStringListForIn(N : Integer);
var
  sl : curl.utils.stringlist.TStringList;
  s : String;
begin
  sl := FilledStringList(N);
  for s in sl do
    Inc(Sink, Length(s));
  sl.Free;
end;

procedure BenchStringListNext(N : Integer);
var
  sl : curl.utils.stringlist.TStringList;
  item : curl.utils.stringlist.TStringList.TOptionalString;
  i : Integer;
begin
  sl := FilledStringList(N);
  for i := 1 to N do
  begin
    item := sl.Next;
    Inc(Sink, Length(item.Unwrap));
    item.Free;
  end;
  sl.Free;
end;

procedure BenchHeadersValue(N : Integer);
var
  h : THeadersList;
  i : Integer;
begin
  h := THeadersList.Create;
  for i := 1 to 16 do
    h.Append('X-Header-' + IntToStr(i) + ': value ' + IntToStr(i));
  for i := 1 to N do
    Inc(Sink, Length(h.Value('x-header-16')));
  h.Free;
end;

procedure BenchCookiesFormat(N : Integer);
var
  c : TCookiesList;
  i : Integer;
begin
  c := TCookiesList.Create;
  for i := 1 to 8 do
    c.Append('name' + IntToStr(i) + '=value' + IntToStr(i));
  for i := 1 to N do
    Inc(Sink, Length(c.FormatCookie));
  c.Free;
end;

procedure BenchErrorsStackPush(N : Integer);
var
  e : TErrorsStack;
  i : Integer;
begin
  e := TErrorsStack.Create;
  for i := 1 to N do
    if Odd(i) then
      e.Push(CURLE_OK)
    else
      e.Push(CURLE_COULDNT_CONNECT);
  Inc(Sink, e.Count);
  e.Free;
end;

procedure Request(ASession : THTTP.TSession; const APath : String);
var
  r : THTTP.TResponse;
begin
  ASession.Url := Server.Url(APath);
  r := ASession.Get;
  Inc(Sink, Length(r.Content.ToString) +
    Length(r.HeadersList.Value('X-Test-Two')));
  r.Free;
end;

procedure BenchHTTPGet(N : Integer);
var
  s : THTTP.TSession;
  i : Integer;
begin
  s := THTTP.TSession.Create;
  for i := 1 to N do
    Request(s, '/headers');
  s.Free;
end;

procedure BenchHTTPGetLarge(N : Integer);
var
  s : THTTP.TSession;
  i : Integer;
begin
  s := THTTP.TSession.Create;
  for i := 1 to N do
    Request(s, '/bytes/1048576');
  s.Free;
end;

procedure Run(const AName : String; AProc : TBenchProc; N : Integer);
var
  start : TDateTime;
  ms : Int64;
  allocs : QWord;
  heapBefore, leaked : PtrInt;
begin
  AProc(N div 100 + 1);
  heapBefore := GetFPCHeapStatus.CurrHeapUsed;
  AllocCount := 0;
  start := Now;
  AProc(N);
  ms := MilliSecondsBetween(Now, start);
  allocs := AllocCount;
  leaked := PtrInt(GetFPCHeapStatus.CurrHeapUsed) - heapBefore;
  WriteLn(Format('%-26s %10d %8d %12.1f %10.2f %14d',
    [AName, N, ms, ms * 1e6 / N, allocs / N, leaked]));
end;

var
  Scale : Integer = 1;

begin
  if ParamCount > 0 then
    Scale := StrToIntDef(ParamStr(1), 1);

  Server := TTestHTTPServer.Create;

  GetMemoryManager(OldMM);
  CountingMM := OldMM;
  CountingMM.GetMem := @CountingGetMem;
  CountingMM.AllocMem := @CountingAllocMem;
  SetMemoryManager(CountingMM);

  WriteLn(Format('%-26s %10s %8s %12s %10s %14s',
    ['benchmark', 'n', 'ms', 'ns/op', 'allocs/op', 'leaked bytes']));
  Run('TStringList.Add', @BenchStringListAdd, 1000000 * Scale);
  Run('TStringList for-in', @BenchStringListForIn, 1000000 * Scale);
  Run('TStringList.Next', @BenchStringListNext, 1000000 * Scale);
  Run('THeadersList.Value', @BenchHeadersValue, 200000 * Scale);
  Run('TCookiesList.FormatCookie', @BenchCookiesFormat, 200000 * Scale);
  Run('TErrorsStack.Push', @BenchErrorsStackPush, 1000000 * Scale);
  Run('THTTP GET /headers', @BenchHTTPGet, 500 * Scale);
  Run('THTTP GET 1 MiB', @BenchHTTPGetLarge, 50 * Scale);

  SetMemoryManager(OldMM);
  Server.Free;
  if Sink = 0 then
    WriteLn;
end.
