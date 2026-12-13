unit headerslisttestcase;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, curl.utils.headers_list;

type
  THeadersListTestCase = class(TTestCase)
  private
    FList : THeadersList;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestEmpty;
    procedure TestAppendAndValue;
    procedure TestKeyIsCaseInsensitive;
    procedure TestWhitespaceTrimmed;
    procedure TestColonInValue;
    procedure TestStatusLine;
    procedure TestEmptyValueIsPresent;
    procedure TestFirstDuplicateWins;
    procedure TestClear;
    procedure TestEnumerator;
  end;

implementation

procedure THeadersListTestCase.SetUp;
begin
  FList := THeadersList.Create;
end;

procedure THeadersListTestCase.TearDown;
begin
  FreeAndNil(FList);
end;

procedure THeadersListTestCase.TestEmpty;
begin
  AssertFalse(FList.Has('Content-Type'));
  AssertEquals('', FList.Value('Content-Type'));
end;

procedure THeadersListTestCase.TestAppendAndValue;
begin
  FList.Append('Content-Type: text/plain');
  FList.Append('Content-Length: 42');
  AssertTrue(FList.Has('Content-Type'));
  AssertEquals('text/plain', FList.Value('Content-Type'));
  AssertEquals('42', FList.Value('Content-Length'));
  AssertFalse(FList.Has('Server'));
end;

procedure THeadersListTestCase.TestKeyIsCaseInsensitive;
begin
  FList.Append('Content-Type: text/html');
  AssertTrue(FList.Has('content-type'));
  AssertEquals('text/html', FList.Value('CONTENT-TYPE'));
end;

procedure THeadersListTestCase.TestWhitespaceTrimmed;
begin
  FList.Append('  X-Key   :   some value   ');
  AssertEquals('some value', FList.Value('X-Key'));
end;

procedure THeadersListTestCase.TestColonInValue;
begin
  FList.Append('Location: http://example.com:8080/path');
  AssertEquals('http://example.com:8080/path', FList.Value('Location'));
end;

procedure THeadersListTestCase.TestStatusLine;
begin
  FList.Append('HTTP/1.1 200 OK');
  AssertEquals('200 OK', FList.Value('HTTP/1.1'));
end;

procedure THeadersListTestCase.TestEmptyValueIsPresent;
begin
  FList.Append('X-Empty:');
  AssertTrue(FList.Has('X-Empty'));
  AssertEquals('', FList.Value('X-Empty'));
end;

procedure THeadersListTestCase.TestFirstDuplicateWins;
begin
  FList.Append('Set-Cookie: a=1');
  FList.Append('Set-Cookie: b=2');
  AssertEquals('a=1', FList.Value('Set-Cookie'));
end;

procedure THeadersListTestCase.TestClear;
begin
  FList.Append('Content-Type: text/plain');
  FList.Clear;
  AssertFalse(FList.Has('Content-Type'));
end;

procedure THeadersListTestCase.TestEnumerator;
var
  header : String;
  collected : String;
begin
  collected := '';
  for header in FList do
    collected := collected + header + '|';
  AssertEquals('', collected);

  FList.Append('A: 1');
  FList.Append('B: 2');
  FList.Append('C: 3');
  for header in FList do
    collected := collected + header + '|';
  AssertEquals('A: 1|B: 2|C: 3|', collected);
end;

initialization
  RegisterTest(THeadersListTestCase);
end.
