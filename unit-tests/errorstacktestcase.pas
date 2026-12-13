unit errorstacktestcase;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, libpascurl, utils.errorsstack,
  curl.utils.errors_stack;

type
  { TErrorStackTestCase }
  TErrorStackTestCase = class(TTestCase)
  published
    procedure TestEmptyErrorStack;
    procedure TestErrorStack;
    procedure TestErrorStackEnumerator;
    procedure TestAdditionalErrorBuffer;
    procedure TestNewErrorCodes;
    procedure TestUnknownErrorCode;
  end;

implementation

procedure TErrorStackTestCase.TestEmptyErrorStack;
var
  e : TErrorsStack;
  raised : Boolean;
begin
  e := TErrorsStack.Create;

  AssertTrue('Error stack must be empty', e.Count = 0);

  raised := False;
  try
    e.Pop;
  except
    on EErrorNotExists do
      raised := True;
  end;
  AssertTrue('Pop on empty stack must raise EErrorNotExists', raised);

  FreeAndNil(e);
end;

procedure TErrorStackTestCase.TestErrorStack;
var
  e : TErrorsStack;
begin
  e := TErrorsStack.Create;

  e.Push(CURLE_OK);
  AssertTrue('Error stack must be empty', e.Count = 0);

  e.Push(CURLE_URL_MALFORMAT);
  AssertTrue('Error stack count must be 1', e.Count = 1);
  AssertEquals('Incorrect error text value',
    'The URL was not properly formatted.', e.Pop);
  AssertTrue('Error stack must be empty', e.Count = 0);

  FreeAndNil(e);
end;

procedure TErrorStackTestCase.TestErrorStackEnumerator;
var
  e : TErrorsStack;
  val : String;
  index : Integer;
begin
  e := TErrorsStack.Create;

  e.Push(CURLE_OK);
  e.Push(CURLE_COULDNT_CONNECT);
  e.Push(CURLE_OBSOLETE20);
  e.Push('Test error message');

  AssertEquals('Error stack count', 3, e.Count);

  index := 0;
  for val in e do
  begin
    { the stack enumerates the most recent error first }
    case index of
      0 : AssertEquals('Incorrect custom error message',
        'Test error message', val);
      1 : AssertEquals('Incorrect error message CURLE_OBSOLETE20',
        'These error codes will never be returned.', val);
      2 : AssertEquals('Incorrect error message CURLE_COULDNT_CONNECT',
        'Failed to connect to host or proxy.', val);
    else
      Fail('Impossible value');
    end;
    Inc(index);
  end;
  AssertEquals('Enumerated items', 3, index);

  FreeAndNil(e);
end;

procedure TErrorStackTestCase.TestAdditionalErrorBuffer;
var
  e : TErrorsStack;
  message : PChar;
begin
  e := TErrorsStack.Create;

  e.Push(CURLE_AUTH_ERROR);
  message := 'Error message';
  Move(message^, e.ErrorBuffer^, StrLen(message));
  e.Push(CURLE_OK);

  AssertEquals('Error stack count', 2, e.Count);
  AssertEquals('Incorrect additional error buffer message',
    'Error message', e.Pop);
  AssertEquals('Incorrect error message CURLE_AUTH_ERROR',
    'An authentication function returned an error.', e.Pop);
  AssertTrue('Error buffer must be cleared after push',
    e.ErrorBuffer^ = #0);

  FreeAndNil(e);
end;

procedure TErrorStackTestCase.TestNewErrorCodes;
var
  e : TErrorsStack;
begin
  e := TErrorsStack.Create;

  e.Push(CURLE_SSL_CLIENTCERT);
  e.Push(CURLE_UNRECOVERABLE_POLL);
  e.Push(CURLE_TOO_LARGE);
  e.Push(CURLE_ECH_REQUIRED);

  AssertEquals('Error stack count', 4, e.Count);
  AssertEquals('ECH was attempted but failed.', e.Pop);
  AssertEquals('A value or data field grew larger than allowed.', e.Pop);
  AssertEquals('An internal call to poll() or select() returned error that ' +
    'is not recoverable.', e.Pop);
  AssertEquals('SSL Client Certificate required.', e.Pop);

  FreeAndNil(e);
end;

procedure TErrorStackTestCase.TestUnknownErrorCode;
var
  e : TErrorsStack;
  msg : String;
  code : Integer;
begin
  e := TErrorsStack.Create;
  code := Ord(CURL_LAST) + 50;

  e.Push(CURLcode(code));
  AssertEquals('Unknown code must still produce one message', 1, e.Count);
  msg := e.Pop;
  AssertTrue('Unknown code message must come from curl_easy_strerror',
    msg = String(curl_easy_strerror(CURLcode(code))));

  FreeAndNil(e);
end;

initialization

  RegisterTest(TErrorStackTestCase);

end.
