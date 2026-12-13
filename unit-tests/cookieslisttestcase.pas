unit cookieslisttestcase;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, libpascurl,
  curl.utils.cookies_list;

type
  TCookiesListTestCase = class(TTestCase)
  private
    FList : TCookiesList;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestEmpty;
    procedure TestAppendAndValue;
    procedure TestKeyIsCaseInsensitive;
    procedure TestEqualsInValue;
    procedure TestEmptyValueIsPresent;
    procedure TestFormatCookie;
    procedure TestClear;
    procedure TestEnumerator;
    procedure TestAppendCurlNetscapeList;
  end;

implementation

procedure TCookiesListTestCase.SetUp;
begin
  FList := TCookiesList.Create;
end;

procedure TCookiesListTestCase.TearDown;
begin
  FreeAndNil(FList);
end;

procedure TCookiesListTestCase.TestEmpty;
begin
  AssertFalse(FList.Has('session'));
  AssertEquals('', FList.Value('session'));
  AssertEquals('', FList.FormatCookie);
end;

procedure TCookiesListTestCase.TestAppendAndValue;
begin
  FList.Append('session=abc');
  FList.Append('theme = dark');
  AssertTrue(FList.Has('session'));
  AssertEquals('abc', FList.Value('session'));
  AssertEquals('dark', FList.Value('theme'));
  AssertFalse(FList.Has('missing'));
end;

procedure TCookiesListTestCase.TestKeyIsCaseInsensitive;
begin
  FList.Append('Session=abc');
  AssertTrue(FList.Has('SESSION'));
  AssertEquals('abc', FList.Value('session'));
end;

procedure TCookiesListTestCase.TestEqualsInValue;
begin
  FList.Append('token=a=b==');
  AssertEquals('a=b==', FList.Value('token'));
end;

procedure TCookiesListTestCase.TestEmptyValueIsPresent;
begin
  FList.Append('flag=');
  AssertTrue(FList.Has('flag'));
  AssertEquals('', FList.Value('flag'));
end;

procedure TCookiesListTestCase.TestFormatCookie;
begin
  FList.Append('a=1');
  FList.Append('b=2');
  AssertEquals('a=1;b=2;', FList.FormatCookie);
end;

procedure TCookiesListTestCase.TestClear;
begin
  FList.Append('a=1');
  FList.Clear;
  AssertFalse(FList.Has('a'));
  AssertEquals('', FList.FormatCookie);
end;

procedure TCookiesListTestCase.TestEnumerator;
var
  cookie, collected : String;
begin
  collected := '';
  FList.Append('a=1');
  FList.Append('b=2');
  for cookie in FList do
    collected := collected + cookie + '|';
  AssertEquals('a=1|b=2|', collected);
end;

procedure TCookiesListTestCase.TestAppendCurlNetscapeList;
var
  list : pcurl_slist;
begin
  list := nil;
  list := curl_slist_append(list,
    'example.com'#9'FALSE'#9'/'#9'FALSE'#9'0'#9'session'#9'abc=def');
  list := curl_slist_append(list,
    '#HttpOnly_example.com'#9'FALSE'#9'/'#9'TRUE'#9'0'#9'theme'#9'dark');
  FList.Append(list);

  AssertTrue(FList.Has('session'));
  AssertEquals('abc=def', FList.Value('session'));
  AssertEquals('dark', FList.Value('theme'));
end;

initialization
  RegisterTest(TCookiesListTestCase);
end.
