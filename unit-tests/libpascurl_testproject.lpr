program libpascurl_testproject;

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF} Classes, consoletestrunner, errorstacktestcase,
  optionaltestcase, resulttestcase, timeintervaltestcase, datasizetestcase,
  stringlisttestcase, libpascurltestcase, wrappertestcase, headerslisttestcase,
  cookieslisttestcase, httpenumstestcase, httpsessiontestcase,
  regressiontestcase;

type
  TLibPasCURLTestRunner = class(TTestRunner)
  end;

var
  Application : TLibPasCURLTestRunner;

begin
  DefaultFormat := fPlain;
  DefaultRunAllTests := True;
  Application := TLibPasCURLTestRunner.Create(nil);
  Application.Initialize;
  Application.Title := 'libpascurl tests';
  Application.Run;
  Application.Free;
end.
