unit httpenumstestcase;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, libpascurl,
  curl.http.response.status_code, curl.http.response.http_version;

type
  THTTPEnumsTestCase = class(TTestCase)
  published
    procedure TestStatusCodeValues;
    procedure TestHttpVersionMatchesCurl;
  end;

implementation

procedure THTTPEnumsTestCase.TestStatusCodeValues;
begin
  AssertEquals(0, Ord(HTTP_STATUS_UNKNOWN));
  AssertEquals(100, Ord(HTTP_CONTINUE));
  AssertEquals(200, Ord(HTTP_OK));
  AssertEquals(201, Ord(HTTP_CREATED));
  AssertEquals(302, Ord(HTTP_FOUND));
  AssertEquals(401, Ord(HTTP_UNAUTHORIZED));
  AssertEquals(404, Ord(HTTP_NOT_FOUND));
  AssertEquals(500, Ord(HTTP_INTERNAL_SERVER_ERROR));
end;

procedure THTTPEnumsTestCase.TestHttpVersionMatchesCurl;
begin
  AssertEquals(Ord(CURL_HTTP_VERSION_NONE), Ord(HTTP_UKNOWN));
  AssertEquals(Ord(CURL_HTTP_VERSION_1_0), Ord(HTTP_1_0));
  AssertEquals(Ord(CURL_HTTP_VERSION_1_1), Ord(HTTP_1_1));
  AssertEquals(Ord(CURL_HTTP_VERSION_2_0), Ord(HTTP_2_0));
  AssertEquals(Ord(CURL_HTTP_VERSION_2TLS), Ord(HTTP_2_0_TLS));
  AssertEquals(Ord(CURL_HTTP_VERSION_2_PRIOR_KNOWLEDGE),
    Ord(HTTP_2_PRIOR_KNOWEDGE));
  AssertEquals(Ord(CURL_HTTP_VERSION_3), Ord(HTTP_3_0));
end;

initialization
  RegisterTest(THTTPEnumsTestCase);
end.
