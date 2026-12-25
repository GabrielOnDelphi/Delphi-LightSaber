unit Test.LightCore.Win.Download;

{=============================================================================================================
   2026.10.07
   Unit tests for LightCore.Win.Download.pas
   Tests HTTP download functionality using WinINet API.

   The HTTP tests talk to TLocalHttpServer (declared in Test.LightCore.Download), a small HTTP server on
   127.0.0.1 that the test starts itself, so they check the exact content and the request without the Internet.
   Only TestDownloadBytes_HttpsUrl needs the Internet (TLocalHttpServer has no TLS). Its skip leg runs only
   when an independent TCP probe also fails to reach the host.
=============================================================================================================}

interface
{$IFDEF MSWINDOWS}

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  Winapi.Windows,
  LightCore.Win.Download;

type
  [TestFixture]
  TTestDownloadWinInet = class
  private
    FTestDir: string;
    procedure CleanupTestDir;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { DownloadAsString Tests }
    [Test]
    procedure TestDownloadAsString_ValidUrl;

    [Test]
    procedure TestDownloadAsString_InvalidUrl_ReturnsEmpty;

    [Test]
    procedure TestDownloadAsString_EmptyUrl_ReturnsEmpty;

    [Test]
    procedure TestDownloadAsString_MalformedUrl_ReturnsEmpty;

    [Test]
    procedure TestDownloadAsString_Utf8Body;

    [Test]
    procedure TestDownloadAsString_NotUtf8_KeepsEveryByte;

    [Test]
    procedure TestDownloadAsString_Http404_ReturnsEmpty;

    { DownloadBytes Tests }
    [Test]
    procedure TestDownloadBytes_ValidUrl_ReturnsSuccess;

    [Test]
    procedure TestDownloadBytes_InvalidUrl_ReturnsError;

    [Test]
    procedure TestDownloadBytes_EmptyUrl_ReturnsError;

    [Test]
    procedure TestDownloadBytes_WithReferer;

    [Test]
    procedure TestDownloadBytes_Http404_ReturnsStatus;

    [Test]
    procedure TestDownloadBytes_SendsOneUserAgent;

    { DownloadToFile Tests }
    [Test]
    procedure TestDownloadToFile_ValidUrl_CreatesFile;

    [Test]
    procedure TestDownloadToFile_InvalidUrl_NoFileCreated;

    [Test]
    procedure TestDownloadToFile_Http404_NoFileCreated;

    [Test]
    procedure TestDownloadToFile_InvalidDirectory_RaisesException;

    { SSL Tests }
    [Test]
    procedure TestDownloadBytes_HttpsUrl;

    { Edge Cases }
    [Test]
    procedure TestDownloadBytes_UrlWithQueryParams;

    [Test]
    procedure TestDownloadBytes_UrlWithPort;
  end;
{$ENDIF}

implementation
{$IFDEF MSWINDOWS}

uses
  System.Types, System.Net.Socket,
  Test.LightCore.Download, Test.RunFolder;

CONST
  RunPrefix = 'TestLcWinDownload';

  { The page a 404 answer carries. DownloadBytes must not return it as the downloaded file. }
  NOT_FOUND_BODY = 'Not found page';

TYPE
  { An HTTP/1.1 server on 127.0.0.1, on a free port, that answers every request with the same raw bytes:
    status line, headers and body. TLocalHttpServer always answers "200 OK", so a 404 or a body that is
    not UTF-8 needs this one. Read Requests only after Stop. }
  TRawHttpServer = class
  strict private
    FListener: TSocket;
    FThread: TThread;
    FResponse: TBytes;
    FRequests: string;
    procedure Serve;
    procedure AnswerClient(Client: TSocket);
  public
    constructor Create(CONST Response: TBytes);
    destructor Destroy; override;
    function  Url(CONST Path: string = '/'): string;
    procedure Stop;                                  { Raises if the server thread died on an exception }
    property  Requests: string read FRequests;
  end;


{ Status line, the headers a client needs, then the body }
function HttpResponse(CONST StatusLine: string; CONST Body: TBytes): TBytes;
begin
  Result:= TEncoding.ASCII.GetBytes(StatusLine + #13#10
         + 'Content-Type: text/html' + #13#10
         + 'Content-Length: ' + IntToStr(Length(Body)) + #13#10
         + 'Connection: close' + #13#10
         + #13#10) + Body;
end;


constructor TRawHttpServer.Create(CONST Response: TBytes);
begin
  inherited Create;
  FResponse:= Response;
  FListener:= TSocket.Create(TSocketType.TCP);
  FListener.Listen('127.0.0.1', '', 0);   { Port 0 = the OS picks a free port }

  FThread:= TThread.CreateAnonymousThread(Serve);
  FThread.FreeOnTerminate:= FALSE;
  FThread.Start;
end;


destructor TRawHttpServer.Destroy;
begin
  if FThread <> NIL then
    begin
      FThread.Terminate;
      FThread.WaitFor;
      FreeAndNil(FThread);
    end;

  { A listening TSocket counts as Connected, so TSocket.Destroy would call shutdown() on it, which raises WSAENOTCONN. ForceClosed skips shutdown(). }
  if FListener <> NIL then
    begin
      FListener.Close(TRUE);
      FreeAndNil(FListener);
    end;
  inherited;
end;


function TRawHttpServer.Url(CONST Path: string = '/'): string;
begin
  Result:= 'http://127.0.0.1:' + IntToStr(FListener.LocalPort) + Path;
end;


{ Runs in the server thread }
procedure TRawHttpServer.Serve;
VAR
  Client: TSocket;
begin
  while NOT TThread.CheckTerminated do
    begin
      Client:= FListener.Accept(50);   { NIL after 50 ms without a connection }
      if Client <> NIL then
        try
          AnswerClient(Client);
        finally
          FreeAndNil(Client);
        end;
    end;
end;


{ Reads the request head (up to the empty line), sends the response, closes the connection }
procedure TRawHttpServer.AnswerClient(Client: TSocket);
VAR
  Buffer: TBytes;
  Count: Integer;
  Head: string;
begin
  SetLength(Buffer, 4096);
  Head:= '';
  repeat
    if TSocket.Select(TFDSet.Create(Client), NIL, NIL, 5000 * 1000) <> TWaitResult.wrSignaled   { Microseconds }
    then raise ESocketError.Create('TRawHttpServer: no request within 5 s. Received so far: ' + Head);
    { The explicit [] selects the "var Buf; Count; Flags" overload; see TLocalHttpServer.AnswerClient in Test.LightCore.Download }
    Count:= Client.Receive(Buffer[0], Length(Buffer), []);
    if Count > 0
    then Head:= Head + TEncoding.ASCII.GetString(Buffer, 0, Count);
  until (Count <= 0) OR (Pos(#13#10#13#10, Head) > 0);

  FRequests:= FRequests + Head;
  Client.Send(FResponse);
  { ForceClosed: skip shutdown(), which raises WSAENOTCONN when the client has already closed its side. closesocket still sends the pending data. }
  Client.Close(TRUE);
end;


procedure TRawHttpServer.Stop;
VAR
  ErrorText: string;
begin
  if FThread = NIL then EXIT;

  FThread.Terminate;
  FThread.WaitFor;
  ErrorText:= '';
  if FThread.FatalException <> NIL
  then ErrorText:= FThread.FatalException.ClassName + ': ' + Exception(FThread.FatalException).Message;
  FreeAndNil(FThread);

  if ErrorText <> ''
  then raise Exception.Create('TRawHttpServer: the server thread failed. ' + ErrorText);
end;


function NotFoundResponse: TBytes;
begin
  Result:= HttpResponse('HTTP/1.1 404 Not Found', TEncoding.ASCII.GetBytes(NOT_FOUND_BODY));
end;


procedure TTestDownloadWinInet.Setup;
begin
  FTestDir:= NewRunFolder(RunPrefix);
end;


procedure TTestDownloadWinInet.TearDown;
begin
  CleanupTestDir;
end;


procedure TTestDownloadWinInet.CleanupTestDir;
begin
  DeleteRunFolder(FTestDir, RunPrefix);
  FTestDir:= '';
end;


{ DownloadAsString Tests }

procedure TTestDownloadWinInet.TestDownloadAsString_ValidUrl;
var
  Server: TLocalHttpServer;
  Content: string;
begin
  Server:= TLocalHttpServer.Create(LOCAL_TEST_BODY);
  try
    Content:= DownloadAsString(Server.Url('/page.html'));
    Server.Stop;
  finally
    FreeAndNil(Server);
  end;

  Assert.AreEqual(LOCAL_TEST_BODY, Content, 'DownloadAsString must return the exact body');
end;


procedure TTestDownloadWinInet.TestDownloadAsString_InvalidUrl_ReturnsEmpty;
var
  Content: string;
begin
  { Invalid domain should return empty string (silent failure) }
  Content:= DownloadAsString('http://this.domain.does.not.exist.invalid/');
  Assert.AreEqual('', Content, 'Invalid URL should return empty string');
end;


procedure TTestDownloadWinInet.TestDownloadAsString_EmptyUrl_ReturnsEmpty;
var
  Content: string;
begin
  Content:= DownloadAsString('');
  Assert.AreEqual('', Content, 'Empty URL should return empty string');
end;


procedure TTestDownloadWinInet.TestDownloadAsString_MalformedUrl_ReturnsEmpty;
var
  Content: string;
begin
  Content:= DownloadAsString('not-a-valid-url');
  Assert.AreEqual('', Content, 'Malformed URL should return empty string');
end;


{ TLocalHttpServer sends the body as UTF-8 and says so in its Content-Type. The letters are outside ASCII and outside every single ANSI code page together (u-umlaut, sharp s, euro sign, a-breve), so a decoder that is not UTF-8 changes at least one of them. }
procedure TTestDownloadWinInet.TestDownloadAsString_Utf8Body;
CONST
  BODY = 'Gr' + #$00FC + #$00DF + 'e ' + #$20AC + ' ' + #$0103;
var
  Server: TLocalHttpServer;
  Content: string;
begin
  Server:= TLocalHttpServer.Create(BODY);
  try
    Content:= DownloadAsString(Server.Url('/utf8.html'));
    Server.Stop;
  finally
    FreeAndNil(Server);
  end;

  Assert.AreEqual(BODY, Content, 'A UTF-8 page must be decoded as UTF-8');
end;


{ The bytes are "Gruesse" written in Latin-1 ($FC = u-umlaut, $DF = sharp s): $FC can never start a UTF-8 sequence. Such a page must still come back with one character per byte, and without the U+FFFD replacement character. }
procedure TTestDownloadWinInet.TestDownloadAsString_NotUtf8_KeepsEveryByte;
var
  Server: TRawHttpServer;
  Body: TBytes;
  Content: string;
begin
  Body:= TBytes.Create($47, $72, $FC, $DF, $65);
  Server:= TRawHttpServer.Create(HttpResponse('HTTP/1.1 200 OK', Body));
  try
    Content:= DownloadAsString(Server.Url('/latin1.html'));
    Server.Stop;
  finally
    FreeAndNil(Server);
  end;

  Assert.AreEqual(Integer(Length(Body)), Integer(Length(Content)), 'One character per byte. Got: ' + Content);
  Assert.AreEqual(0, Pos(#$FFFD, Content), 'No replacement character. Got: ' + Content);
  Assert.AreEqual('Gr', Copy(Content, 1, 2), 'The ASCII bytes must stay as they are');
  Assert.AreEqual('e', Copy(Content, 5, 1), 'The ASCII bytes must stay as they are');
end;


procedure TTestDownloadWinInet.TestDownloadAsString_Http404_ReturnsEmpty;
var
  Server: TRawHttpServer;
  Content: string;
begin
  Server:= TRawHttpServer.Create(NotFoundResponse);
  try
    Content:= DownloadAsString(Server.Url('/missing.html'));
    Server.Stop;
  finally
    FreeAndNil(Server);
  end;

  Assert.AreEqual('', Content, 'A 404 answer is a failed download, so DownloadAsString must return an empty string');
end;


{ DownloadBytes Tests }

procedure TTestDownloadWinInet.TestDownloadBytes_ValidUrl_ReturnsSuccess;
var
  Server: TLocalHttpServer;
  Data: TBytes;
  ErrorCode: Cardinal;
begin
  Server:= TLocalHttpServer.Create(LOCAL_TEST_BODY);
  try
    ErrorCode:= DownloadBytes(Server.Url, '', Data);
    Server.Stop;

    Assert.AreEqual(Cardinal(ERROR_SUCCESS), ErrorCode, 'Should return ERROR_SUCCESS');
    Assert.AreEqual(LOCAL_TEST_BODY, TEncoding.UTF8.GetString(Data), 'DownloadBytes must return the exact body');
    Assert.IsTrue(Pos('GET / HTTP/1.1', Server.Requests) = 1, 'A download without PostData must send a GET for "/". Request: ' + Server.Requests);
  finally
    FreeAndNil(Server);
  end;
end;


procedure TTestDownloadWinInet.TestDownloadBytes_InvalidUrl_ReturnsError;
var
  Data: TBytes;
  ErrorCode: Cardinal;
begin
  ErrorCode:= DownloadBytes('http://this.domain.does.not.exist.invalid/', '', Data);

  { Should return an error code (not ERROR_SUCCESS) }
  Assert.AreNotEqual(Cardinal(ERROR_SUCCESS), ErrorCode, 'Invalid URL should return error code');
end;


procedure TTestDownloadWinInet.TestDownloadBytes_EmptyUrl_ReturnsError;
var
  Data: TBytes;
  ErrorCode: Cardinal;
begin
  { The guard for an empty or blank URL returns ERROR_INTERNET_UNRECOGNIZED_SCHEME = INTERNET_ERROR_BASE + 6 = 12000 + 6 (c:\Delphi\Delphi 13\source\rtl\win\Winapi.WinInet.pas:2426, :2438) before WinINet is called }
  ErrorCode:= DownloadBytes('', '', Data);
  Assert.AreEqual(Cardinal(12006), ErrorCode, 'Empty URL must return ERROR_INTERNET_UNRECOGNIZED_SCHEME');
  Assert.AreEqual(0, Integer(Length(Data)), 'A failed download must return no data');

  ErrorCode:= DownloadBytes('   ', '', Data);
  Assert.AreEqual(Cardinal(12006), ErrorCode, 'A blank URL must return ERROR_INTERNET_UNRECOGNIZED_SCHEME');
  Assert.AreEqual(0, Integer(Length(Data)), 'A failed download must return no data');
end;


procedure TTestDownloadWinInet.TestDownloadBytes_WithReferer;
var
  Server: TLocalHttpServer;
  Data: TBytes;
  ErrorCode: Cardinal;
begin
  Server:= TLocalHttpServer.Create(LOCAL_TEST_BODY);
  try
    ErrorCode:= DownloadBytes(Server.Url, 'http://google.com/', Data);
    Server.Stop;

    Assert.AreEqual(Cardinal(ERROR_SUCCESS), ErrorCode);
    Assert.AreEqual(LOCAL_TEST_BODY, TEncoding.UTF8.GetString(Data));
    Assert.IsTrue(Pos(#13#10'Referer: http://google.com/'#13#10, Server.Requests) > 0, 'The request must carry the referer. Request: ' + Server.Requests);
  finally
    FreeAndNil(Server);
  end;
end;


{ The server answers 404 with an error page. DownloadBytes returns the HTTP status in place of ERROR_SUCCESS, and no data. }
procedure TTestDownloadWinInet.TestDownloadBytes_Http404_ReturnsStatus;
var
  Server: TRawHttpServer;
  Data: TBytes;
  ErrorCode: Cardinal;
begin
  Server:= TRawHttpServer.Create(NotFoundResponse);
  try
    ErrorCode:= DownloadBytes(Server.Url('/missing.html'), '', Data);
    Server.Stop;

    Assert.IsTrue(Pos('GET /missing.html HTTP/1.1', Server.Requests) = 1, 'The request must reach the server. Request: ' + Server.Requests);
  finally
    FreeAndNil(Server);
  end;

  Assert.AreEqual(Cardinal(404), ErrorCode, 'A 404 answer must return the HTTP status 404');
  Assert.AreEqual(0, Integer(Length(Data)), 'The error page must not be returned as the downloaded data');
end;


{ InternetOpen gets no agent string, so the only User-Agent of the request is the one DownloadBytes adds as a header }
procedure TTestDownloadWinInet.TestDownloadBytes_SendsOneUserAgent;
var
  Server: TLocalHttpServer;
  Data: TBytes;
  ErrorCode: Cardinal;
  Requests: string;
  First: Integer;
begin
  Server:= TLocalHttpServer.Create(LOCAL_TEST_BODY);
  try
    ErrorCode:= DownloadBytes(Server.Url, '', Data);
    Server.Stop;
    Requests:= Server.Requests;
  finally
    FreeAndNil(Server);
  end;

  Assert.AreEqual(Cardinal(ERROR_SUCCESS), ErrorCode);
  First:= Pos(#13#10'User-Agent: ', Requests);
  Assert.IsTrue(First > 0, 'The request must carry a User-Agent. Request: ' + Requests);
  Assert.AreEqual(0, Pos(#13#10'User-Agent: ', Requests, First + 1), 'The request must carry exactly one User-Agent. Request: ' + Requests);
  Assert.IsTrue(Pos(#13#10'User-Agent: Mozilla/5.0 ', Requests) > 0, 'The User-Agent must be the browser string DownloadBytes adds. Request: ' + Requests);
end;


{ DownloadToFile Tests }

procedure TTestDownloadWinInet.TestDownloadToFile_ValidUrl_CreatesFile;
var
  Server: TLocalHttpServer;
  FilePath: string;
  ErrorCode: Cardinal;
begin
  FilePath:= TPath.Combine(FTestDir, 'download.html');
  Server:= TLocalHttpServer.Create(LOCAL_TEST_BODY);
  try
    ErrorCode:= DownloadToFile(Server.Url('/download.html'), '', FilePath);
    Server.Stop;
  finally
    FreeAndNil(Server);
  end;

  Assert.AreEqual(Cardinal(ERROR_SUCCESS), ErrorCode);
  Assert.IsTrue(FileExists(FilePath), 'File should have been created');
  Assert.AreEqual(LOCAL_TEST_BODY, TFile.ReadAllText(FilePath, TEncoding.UTF8), 'The file must hold the exact body');
end;


procedure TTestDownloadWinInet.TestDownloadToFile_InvalidUrl_NoFileCreated;
var
  FilePath: string;
  ErrorCode: Cardinal;
begin
  FilePath:= TPath.Combine(FTestDir, 'invalid.txt');
  ErrorCode:= DownloadToFile('http://this.domain.does.not.exist.invalid/', '', FilePath);

  { Should return error and not create file }
  Assert.AreNotEqual(Cardinal(ERROR_SUCCESS), ErrorCode);
  Assert.IsFalse(FileExists(FilePath), 'File should not be created on download error');
end;


procedure TTestDownloadWinInet.TestDownloadToFile_Http404_NoFileCreated;
var
  Server: TRawHttpServer;
  FilePath: string;
  ErrorCode: Cardinal;
begin
  FilePath:= TPath.Combine(FTestDir, 'missing.html');
  Server:= TRawHttpServer.Create(NotFoundResponse);
  try
    ErrorCode:= DownloadToFile(Server.Url('/missing.html'), '', FilePath);
    Server.Stop;
  finally
    FreeAndNil(Server);
  end;

  Assert.AreEqual(Cardinal(404), ErrorCode, 'A 404 answer must return the HTTP status 404');
  Assert.IsFalse(FileExists(FilePath), 'The error page must not be saved as the downloaded file');
end;


procedure TTestDownloadWinInet.TestDownloadToFile_InvalidDirectory_RaisesException;
var
  FilePath: string;
begin
  { Use an invalid directory path that cannot be created }
  FilePath:= '\\?\InvalidPath\<>:"/\|?*\file.txt';

  Assert.WillRaise(
    procedure
    begin
      DownloadToFile('http://example.com/', '', FilePath);
    end,
    Exception,
    'Should raise exception for invalid directory');
end;


{ SSL Tests }

{ TLocalHttpServer has no TLS, so this one test still needs the Internet. When the download fails, an
  independent TCP probe (System.Net.Socket, not WinINet) decides: the skip runs only if the probe cannot reach
  example.com:443 either. If the probe connects and the download fails, the download code is broken. }
procedure TTestDownloadWinInet.TestDownloadBytes_HttpsUrl;
var
  Data: TBytes;
  ErrorCode: Cardinal;
  ProbeError: string;
begin
  ErrorCode:= DownloadBytes('https://example.com/', '', Data, '', TRUE);

  if (ErrorCode <> ERROR_SUCCESS) AND NOT CanConnect('example.com', 443, ProbeError) then
    begin
      Assert.AreEqual(0, Integer(Length(Data)), 'A failed download must return no data');
      Assert.Pass('No network for this EXE. DownloadBytes error ' + IntToStr(ErrorCode) + '; probe: ' + ProbeError);
    end;

  Assert.AreEqual(Cardinal(ERROR_SUCCESS), ErrorCode, 'example.com:443 is reachable, so the HTTPS download must succeed');
  Assert.IsTrue(Pos('Example Domain', TEncoding.UTF8.GetString(Data)) > 0, 'Should download the example.com page over HTTPS');
end;


{ Edge Cases }

procedure TTestDownloadWinInet.TestDownloadBytes_UrlWithQueryParams;
var
  Server: TLocalHttpServer;
  Data: TBytes;
  ErrorCode: Cardinal;
begin
  Server:= TLocalHttpServer.Create(LOCAL_TEST_BODY);
  try
    ErrorCode:= DownloadBytes(Server.Url('/img.php?param=value&other=123'), '', Data);
    Server.Stop;

    Assert.AreEqual(Cardinal(ERROR_SUCCESS), ErrorCode);
    Assert.AreEqual(LOCAL_TEST_BODY, TEncoding.UTF8.GetString(Data));
    Assert.IsTrue(Pos('GET /img.php?param=value&other=123 HTTP/1.1', Server.Requests) = 1, 'The request must keep the query parameters. Request: ' + Server.Requests);
  finally
    FreeAndNil(Server);
  end;
end;


procedure TTestDownloadWinInet.TestDownloadBytes_UrlWithPort;
var
  Server: TLocalHttpServer;
  Data: TBytes;
  ErrorCode: Cardinal;
begin
  { Server.Url always carries an explicit port that is neither 80 nor 443, so the download only reaches the server when DownloadBytes uses the port from the URL }
  Server:= TLocalHttpServer.Create(LOCAL_TEST_BODY);
  try
    ErrorCode:= DownloadBytes(Server.Url, '', Data);
    Server.Stop;
  finally
    FreeAndNil(Server);
  end;

  Assert.AreEqual(Cardinal(ERROR_SUCCESS), ErrorCode);
  Assert.AreEqual(LOCAL_TEST_BODY, TEncoding.UTF8.GetString(Data), 'Should download data from the explicit port');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestDownloadWinInet);

{$ENDIF}

end.
