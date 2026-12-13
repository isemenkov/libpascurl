unit testhttpserver;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Sockets {$IFDEF UNIX}, BaseUnix{$ENDIF};

type
  TTestHTTPServer = class(TThread)
  private
    FSocket : TSocket;
    FPort : Word;
    FRequestCount : Integer;
    procedure HandleConnection (AClient : TSocket);
    function ReadRequest (AClient : TSocket; out AHead : String;
      out ABody : String) : Boolean;
    procedure SendAll (AClient : TSocket; const AData : String);
    procedure Respond (AClient : TSocket; const AMethod, APath, AHead,
      ABody : String);
  protected
    procedure Execute; override;
  public
    constructor Create;
    destructor Destroy; override;

    function Url (const APath : String) : String;

    property Port : Word read FPort;
    property RequestCount : Integer read FRequestCount;
  end;

function HeaderValue (const AHead, AName : String) : String;

implementation

const
  CRLF = #13#10;
  {$IFDEF LINUX}
  SEND_FLAGS = MSG_NOSIGNAL;
  {$ELSE}
  SEND_FLAGS = 0;
  {$ENDIF}

function HeaderValue (const AHead, AName : String) : String;
var
  lines : TStringList;
  i, p : Integer;
begin
  Result := '';
  lines := TStringList.Create;
  try
    lines.Text := AHead;
    for i := 1 to lines.Count - 1 do
    begin
      p := Pos(':', lines[i]);
      if (p > 0) and SameText(Trim(Copy(lines[i], 1, p - 1)), AName) then
        Exit(Trim(Copy(lines[i], p + 1, MaxInt)));
    end;
  finally
    lines.Free;
  end;
end;

function StatusText (ACode : Integer) : String;
begin
  case ACode of
    200 : Result := 'OK';
    201 : Result := 'Created';
    204 : Result := 'No Content';
    302 : Result := 'Found';
    400 : Result := 'Bad Request';
    401 : Result := 'Unauthorized';
    404 : Result := 'Not Found';
    500 : Result := 'Internal Server Error';
  else
    Result := 'Status';
  end;
end;

constructor TTestHTTPServer.Create;
var
  addr : TInetSockAddr;
  len : TSockLen;
  opt : Integer;
begin
  FSocket := fpSocket(AF_INET, SOCK_STREAM, 0);
  if FSocket = TSocket(-1) then
    raise Exception.Create('test server: socket failed');

  opt := 1;
  fpSetSockOpt(FSocket, SOL_SOCKET, SO_REUSEADDR, @opt, SizeOf(opt));

  FillChar(addr, SizeOf(addr), 0);
  addr.sin_family := AF_INET;
  addr.sin_port := 0;
  addr.sin_addr := StrToNetAddr('127.0.0.1');
  if fpBind(FSocket, @addr, SizeOf(addr)) <> 0 then
    raise Exception.Create('test server: bind failed');
  if fpListen(FSocket, 16) <> 0 then
    raise Exception.Create('test server: listen failed');

  len := SizeOf(addr);
  fpGetSockName(FSocket, @addr, @len);
  FPort := NToHs(addr.sin_port);

  inherited Create(False);
end;

destructor TTestHTTPServer.Destroy;
var
  wake : TSocket;
  addr : TInetSockAddr;
begin
  Terminate;
  wake := fpSocket(AF_INET, SOCK_STREAM, 0);
  FillChar(addr, SizeOf(addr), 0);
  addr.sin_family := AF_INET;
  addr.sin_port := HToNs(FPort);
  addr.sin_addr := StrToNetAddr('127.0.0.1');
  fpConnect(wake, @addr, SizeOf(addr));
  WaitFor;
  CloseSocket(wake);
  CloseSocket(FSocket);
  inherited Destroy;
end;

function TTestHTTPServer.Url (const APath : String) : String;
begin
  Result := Format('http://127.0.0.1:%d%s', [FPort, APath]);
end;

procedure TTestHTTPServer.Execute;
var
  client : TSocket;
begin
  while not Terminated do
  begin
    client := fpAccept(FSocket, nil, nil);
    if client = TSocket(-1) then
      Continue;
    try
      if not Terminated then
        HandleConnection(client);
    finally
      CloseSocket(client);
    end;
  end;
end;

procedure TTestHTTPServer.SendAll (AClient : TSocket; const AData : String);
var
  sent, n : Integer;
begin
  sent := 0;
  while sent < Length(AData) do
  begin
    n := fpSend(AClient, @AData[sent + 1], Length(AData) - sent, SEND_FLAGS);
    if n <= 0 then
      Exit;
    Inc(sent, n);
  end;
end;

function TTestHTTPServer.ReadRequest (AClient : TSocket; out AHead : String;
  out ABody : String) : Boolean;
var
  data : String;
  chunk : array [0 .. 16383] of Char;
  n, headEnd, bodyLen : Integer;
  continueSent : Boolean;
begin
  AHead := '';
  ABody := '';
  data := '';
  headEnd := 0;
  bodyLen := 0;
  continueSent := False;

  repeat
    if headEnd = 0 then
    begin
      headEnd := Pos(CRLF + CRLF, data);
      if headEnd > 0 then
      begin
        AHead := Copy(data, 1, headEnd - 1);
        bodyLen := StrToIntDef(HeaderValue(AHead, 'Content-Length'), 0);
        if (not continueSent) and
          SameText(HeaderValue(AHead, 'Expect'), '100-continue') then
        begin
          SendAll(AClient, 'HTTP/1.1 100 Continue' + CRLF + CRLF);
          continueSent := True;
        end;
      end;
    end;

    if (headEnd > 0) and (Length(data) - (headEnd + 3) >= bodyLen) then
    begin
      ABody := Copy(data, headEnd + 4, bodyLen);
      Exit(True);
    end;

    n := fpRecv(AClient, @chunk[0], SizeOf(chunk), 0);
    if n <= 0 then
      Exit(False);
    SetLength(data, Length(data) + n);
    Move(chunk[0], data[Length(data) - n + 1], n);
  until False;
end;

procedure TTestHTTPServer.HandleConnection (AClient : TSocket);
var
  head, body, requestLine, method, target : String;
  parts : TStringArray;
begin
  if not ReadRequest(AClient, head, body) then
    Exit;
  InterLockedIncrement(FRequestCount);

  requestLine := Copy(head, 1, Pos(CRLF, head + CRLF) - 1);
  parts := requestLine.Split(' ');
  if Length(parts) < 2 then
    Exit;
  method := parts[0];
  target := parts[1];
  Respond(AClient, method, target, head, body);
end;

procedure TTestHTTPServer.Respond (AClient : TSocket; const AMethod, APath,
  AHead, ABody : String);
var
  code, i, n : Integer;
  path, query, content, headers : String;
begin
  code := 200;
  headers := '';
  content := '';
  path := APath;
  query := '';
  if Pos('?', path) > 0 then
  begin
    query := Copy(path, Pos('?', path) + 1, MaxInt);
    path := Copy(path, 1, Pos('?', path) - 1);
  end;

  if path = '/echo' then
    content := AHead + CRLF + CRLF + ABody
  else if path.StartsWith('/status/') then
  begin
    code := StrToIntDef(Copy(path, 9, MaxInt), 500);
    content := 'status ' + IntToStr(code);
  end
  else if path.StartsWith('/redirect/') then
  begin
    n := StrToIntDef(Copy(path, 11, MaxInt), 0);
    if n > 0 then
    begin
      code := 302;
      headers := 'Location: /redirect/' + IntToStr(n - 1) + CRLF;
    end else
      content := 'redirected';
  end
  else if path = '/cookie/set' then
  begin
    headers := 'Set-Cookie: ' + query + '; Path=/' + CRLF;
    content := 'cookie set';
  end
  else if path = '/cookie/get' then
    content := HeaderValue(AHead, 'Cookie')
  else if path.StartsWith('/bytes/') then
  begin
    n := StrToIntDef(Copy(path, 8, MaxInt), 0);
    SetLength(content, n);
    for i := 1 to n do
      content[i] := Chr(Ord('a') + ((i - 1) mod 26));
  end
  else if path.StartsWith('/delay/') then
  begin
    Sleep(StrToIntDef(Copy(path, 8, MaxInt), 0));
    content := 'delayed';
  end
  else if path = '/auth/basic' then
  begin
    if HeaderValue(AHead, 'Authorization') = 'Basic dXNlcjpwYXNz' then
      content := 'authorized'
    else
    begin
      code := 401;
      headers := 'WWW-Authenticate: Basic realm="test"' + CRLF;
      content := 'unauthorized';
    end;
  end
  else if path = '/headers' then
  begin
    headers := 'X-Test-One: first' + CRLF + 'X-Test-Two: second value' + CRLF;
    content := 'headers';
  end
  else if path = '/headers/raw' then
  begin
    headers := 'X-Utf8: caf'#$C3#$A9 + CRLF + 'X-Tab: a'#9'b' + CRLF;
    content := 'raw headers';
  end
  else
  begin
    code := 404;
    content := 'not found';
  end;

  if AMethod = 'HEAD' then
    content := '';
  SendAll(AClient, Format('HTTP/1.1 %d %s', [code, StatusText(code)]) + CRLF
    + 'Content-Type: text/plain' + CRLF + headers
    + 'Content-Length: ' + IntToStr(Length(content)) + CRLF
    + 'Connection: close' + CRLF + CRLF + content);
end;

end.
