unit curltestutils;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, libpascurl;

{ Create a temporary file with given content and return its path. }
function CreateTempFileWithContent (const AContent : String) : String;

{ Read the whole file content. }
function ReadFileContent (const APath : String) : String;

{ Return file:// URL for local path. }
function FileUrl (const APath : String) : String;

{ Write callback appending received data to a TStringStream passed as
  userdata. }
function StringStreamWriteCallback (buffer : PChar; size : size_t;
  nitems : size_t; outstream : Pointer) : size_t; cdecl;

implementation

function CreateTempFileWithContent (const AContent : String) : String;
var
  stream : TFileStream;
begin
  Result := GetTempFileName(GetTempDir(False), 'libpascurl');
  stream := TFileStream.Create(Result, fmCreate);
  try
    if Length(AContent) > 0 then
      stream.WriteBuffer(AContent[1], Length(AContent));
  finally
    stream.Free;
  end;
end;

function ReadFileContent (const APath : String) : String;
var
  stream : TFileStream;
begin
  Result := '';
  stream := TFileStream.Create(APath, fmOpenRead or fmShareDenyNone);
  try
    SetLength(Result, stream.Size);
    if stream.Size > 0 then
      stream.ReadBuffer(Result[1], stream.Size);
  finally
    stream.Free;
  end;
end;

function FileUrl (const APath : String) : String;
begin
  Result := 'file://' + StringReplace(ExpandFileName(APath), '\', '/',
    [rfReplaceAll]);
  {$IFDEF WINDOWS}
  Result := 'file:///' + StringReplace(ExpandFileName(APath), '\', '/',
    [rfReplaceAll]);
  {$ENDIF}
end;

function StringStreamWriteCallback (buffer : PChar; size : size_t;
  nitems : size_t; outstream : Pointer) : size_t; cdecl;
begin
  TStringStream(outstream).WriteBuffer(buffer^, size * nitems);
  Result := size * nitems;
end;

end.
