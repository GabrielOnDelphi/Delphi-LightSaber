unit Test.LightCore.Download;

{=============================================================================================================
   2026.12.25
   Unit tests for LightCore.Download.pas
   Tests HTTP download functionality

   The download tests talk to TLocalHttpServer, a small HTTP server on 127.0.0.1 that the test starts itself,
   so they check the exact content without the Internet and fail when the download code is broken.
   TLocalHttpServer and CanConnect are also used by Test.LightCore.Win.Download.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  System.SyncObjs,
  System.Net.Socket,
  System.Net.URLClient,
  LightCore.Download;

CONST
  { The body TLocalHttpServer sends. ASCII only, so every decoder reads it the same way. }
  LOCAL_TEST_BODY = 'LightSaber download test' + #13#10 + 'Second line 0123456789';

TYPE
  { The whole answer (status line, headers, empty line, body) to a request with this head }
  TServerAnswer = reference to function(CONST RequestHead: string): string;

  { An HTTP/1.1 server on 127.0.0.1, on a free port, that answers every request with the same body and
    records the head of every request it received. One background thread accepts the connections. }
  TLocalHttpServer = class
  strict private
    FListener: TSocket;
    FThread: TThread;
    FResponse: TBytes;
    FRequests: string;
    FHeld: TArray<TSocket>;                          { The connections kept open because of HoldPath }
    FHeldCount: Integer;
    procedure Serve;
    function  AnswerClient(Client: TSocket): Boolean;
  public
    Answer: TServerAnswer;                           { Set it before the first request. NIL = the fixed answer of the constructor }
    HoldPath: string;                                { Set it before the first request. A request whose path starts with it gets its answer (which may be empty or cut), then the connection stays open and silent until the server is freed: a dead server }
    constructor Create(CONST Body: string); overload;
    constructor Create(CONST Body: TBytes); overload;   { Raw bytes, sent as they are: for binary bodies such as a JPEG }
    constructor Create(CONST Body: TBytes; CONST StatusLine: string); overload;   { StatusLine example: 'HTTP/1.1 404 Not Found' }
    destructor Destroy; override;
    function  Url(CONST Path: string = '/'): string;
    procedure Stop;                                  { Raises if the server thread died on an exception }
    property  Requests: string read FRequests;       { Every request head received. Read it only after Stop. }
    property  HeldCount: Integer read FHeldCount;    { How many connections are held because of HoldPath. May be read while the server runs }
  end;

{ TRUE if this EXE can open a TCP connection to Host:Port. A probe that uses neither WinINet nor THTTPClient. }
function CanConnect(CONST Host: string; Port: Word; OUT ErrorText: string): Boolean;


TYPE
  [TestFixture]
  TTestDownload = class
  private
    FTestDir: string;
    procedure CleanupTestDir;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { RHttpOptions Tests }
    [Test]
    procedure TestHttpOptions_Reset;

    [Test]
    procedure TestHttpOptions_DefaultValues;

    { Download Tests }
    [Test]
    procedure TestDownloadAsString_ValidUrl;

    [Test]
    procedure TestDownloadAsString_InvalidUrl;

    [Test]
    procedure TestDownloadToFile_ValidUrl;

    [Test]
    procedure TestDownloadToFile_InvalidUrl;

    { A 404 answer with an HTML body must not be saved: the ciUpdater news download depends on it }
    [Test]
    procedure TestDownloadToFile_Http404_NoFileCreated;

    [Test]
    procedure TestDownloadToStream_ValidUrl;

    [Test]
    procedure TestDownloadAsString_SimpleOverload;

    [Test]
    procedure TestDownloadWithCustomOptions;

    [Test]
    procedure TestDownloadAsString_SimpleOverload_InvalidUrl;

    [Test]
    procedure TestDownloadAsString_SendsAccept;

    [Test]
    procedure TestDownloadToStream_SendsAccept;

    { DownloadImageToFile: a soft 404 (an HTML page sent with HTTP 200) must be rejected at any size }
    [Test]
    procedure TestDownloadImage_HtmlPageOver25KB_Rejected;

    [Test]
    procedure TestDownloadImage_HtmlPageWithBomOver25KB_Rejected;

    [Test]
    procedure TestDownloadImage_HtmlPageUnder25KB_Rejected;

    [Test]
    procedure TestDownloadImage_JpegOver25KB_Accepted;

    [Test]
    procedure TestDownloadImage_HtmlPage_LogsWarningWithoutPopUp;

    [Test]
    procedure TestDownloadImage_Http404_LogsWarningWithoutPopUp;

    [Test]
    procedure TestDownload_ConnectionRefused;

    { ProbeUrl }
    [Test]
    procedure TestProbeUrl_Found_AsksWithHead;

    [Test]
    procedure TestProbeUrl_HeadRefused_AsksWithGet;

    [Test]
    procedure TestProbeUrl_SendsAccept;

    [Test]
    procedure TestProbeUrl_NotFound;

    [Test]
    procedure TestProbeUrl_Redirects;

    [Test]
    procedure TestProbeUrl_RedirectLoop;

    [Test]
    procedure TestProbeUrl_NoAnswer;

    [Test]
    procedure TestProbeUrl_SpaceAndEscape;

    { TDownloadCancel. The server is silent and the time limit of the request is 5 s, so a call that returns within MAX_CANCEL_MS was ended by the cancel }
    [Test]
    procedure TestCancel_WaitingForTheAnswer;

    [Test]
    procedure TestCancel_ReadingTheBody;

    [Test]
    procedure TestCancel_WhileConnecting;

    [Test]
    procedure TestCancel_AfterRedirect;

    [Test]
    procedure TestCancel_DownloadAsString;

    [Test]
    procedure TestCancel_DownloadImage_NoFileNoLogLine;

    [Test]
    procedure TestCancel_ProbeUrl;

    [Test]
    procedure TestCancel_BeforeTheStart_SendsNothing;

    [Test]
    procedure TestCancel_ManyDownloadsInPoolThreads;

    [Test]
    procedure TestCancel_AtAnyMoment;

    [Test]
    procedure TestCancel_NotUsed_SameResults;

    { IsHtmlPageFile }
    [Test]
    procedure TestIsHtmlPageFile_SvgIsNotHtml;

    [Test]
    procedure TestIsHtmlPageFile_TextBeforeFirstTag;

    [Test]
    procedure TestIsHtmlPageFile_EmptyFile;
  end;

implementation

USES
  System.Threading, System.Diagnostics,
  LightCore.AppData, LightCore.LogRam, LightCore.LogTypes,
  Test.RunFolder;

CONST
  RunPrefix = 'TestLcDownload';

  { The size of the home page hdwallpapers.in sends with HTTP 200 for a dead image URL (BioniX T408) }
  SOFT404_PAGE_SIZE = 31611;


TYPE
  { Counts the pop-up requests of AppDataCore.RamLog. Registered last, so it is the newest observer: the one PopUpWindow calls, and no real log window opens }
  TDownloadPopUpCounter = class(TInterfacedObject, ILogObserver)
  public
    PopUps: Integer;
    procedure Populate;
    procedure PopUpWindow;
  end;

procedure TDownloadPopUpCounter.Populate;
begin
end;

procedure TDownloadPopUpCounter.PopUpWindow;
begin
  Inc(PopUps);
end;


{ An HTML page of exactly Size bytes: Prefix, then a home-page head, then filler, then the closing tags }
function makeHtmlPage(CONST Prefix: TBytes; CONST TagLine: string; Size: Integer): TBytes;
VAR
  Head, Tail, Filler: TBytes;
begin
  Head:= Prefix + TEncoding.ASCII.GetBytes(TagLine + #13#10'<head><title>HD Wallpapers | Ultra HD 4K Wallpapers</title></head>'#13#10'<body>'#13#10);
  Tail:= TEncoding.ASCII.GetBytes(#13#10'</body>'#13#10'</html>'#13#10);
  Assert.IsTrue(Size > Length(Head) + Length(Tail), 'makeHtmlPage: Size too small');
  SetLength(Filler, Size - Length(Head) - Length(Tail));
  FillChar(Filler[0], Length(Filler), Ord('x'));
  Result:= Head + Filler + Tail;
end;


{ Size bytes that start like a JFIF file (FF D8 FF E0) and end with the JPEG end marker (FF D9).
  The text '<html' sits at offset 5000, far past the head, as it could inside an EXIF or XMP comment. }
function makeJpegBytes(Size: Integer): TBytes;
CONST
  HtmlTag: array[0..4] of Byte = (Ord('<'), Ord('h'), Ord('t'), Ord('m'), Ord('l'));
VAR
  i: Integer;
begin
  Assert.IsTrue(Size > 6000, 'makeJpegBytes: Size too small');
  SetLength(Result, Size);
  for i:= 0 to Size-1 do
    Result[i]:= Byte(i MOD 251);
  Result[0]:= $FF;  Result[1]:= $D8;  Result[2]:= $FF;  Result[3]:= $E0;
  Move(HtmlTag[0], Result[5000], Length(HtmlTag));
  Result[Size-2]:= $FF;  Result[Size-1]:= $D9;
end;


{ Serves Body from the local test server and passes its URL to DownloadImageToFile }
function downloadImage(CONST Body: TBytes; CONST LocalPath: string; OUT DownloadedSize: Int64): Boolean;
VAR
  Server: TLocalHttpServer;
begin
  Server:= TLocalHttpServer.Create(Body);
  try
    Result:= DownloadImageToFile(Server.Url('/walls/dead_image.jpg'), LocalPath, DownloadedSize);
    Server.Stop;
  finally
    FreeAndNil(Server);
  end;
end;


{-------------------------------------------------------------------------------------------------------------
   TLocalHttpServer
-------------------------------------------------------------------------------------------------------------}
constructor TLocalHttpServer.Create(CONST Body: string);
begin
  Create(TEncoding.UTF8.GetBytes(Body));
end;


constructor TLocalHttpServer.Create(CONST Body: TBytes);
begin
  Create(Body, 'HTTP/1.1 200 OK');
end;


constructor TLocalHttpServer.Create(CONST Body: TBytes; CONST StatusLine: string);
VAR
  BodyBytes: TBytes;
  Head: string;
begin
  inherited Create;
  BodyBytes:= Body;
  Head:= StatusLine + #13#10
       + 'Content-Type: text/plain; charset=utf-8' + #13#10
       + 'Content-Length: ' + IntToStr(Length(BodyBytes)) + #13#10
       + 'Connection: close' + #13#10
       + #13#10;
  FResponse:= TEncoding.ASCII.GetBytes(Head) + BodyBytes;

  FListener:= TSocket.Create(TSocketType.TCP);
  FListener.Listen('127.0.0.1', '', 0);   { Port 0 = the OS picks a free port }

  FThread:= TThread.CreateAnonymousThread(Serve);
  FThread.FreeOnTerminate:= FALSE;
  FThread.Start;
end;


destructor TLocalHttpServer.Destroy;
begin
  if FThread <> NIL then
    begin
      FThread.Terminate;
      FThread.WaitFor;
      FreeAndNil(FThread);
    end;

  for VAR i:= 0 to High(FHeld) do
    begin
      FHeld[i].Close(TRUE);
      FreeAndNil(FHeld[i]);
    end;

  { A listening TSocket counts as Connected, so TSocket.Destroy would call shutdown() on it, which raises WSAENOTCONN. ForceClosed skips shutdown(). }
  if FListener <> NIL then
    begin
      FListener.Close(TRUE);
      FreeAndNil(FListener);
    end;
  inherited;
end;


function TLocalHttpServer.Url(CONST Path: string = '/'): string;
begin
  Result:= 'http://127.0.0.1:' + IntToStr(FListener.LocalPort) + Path;
end;


{ Runs in the server thread }
procedure TLocalHttpServer.Serve;
VAR
  Client: TSocket;
begin
  while NOT TThread.CheckTerminated do
    begin
      Client:= FListener.Accept(50);   { NIL after 50 ms without a connection }
      if Client <> NIL then
        try
          if AnswerClient(Client) then
            begin
              FHeld:= FHeld + [Client];
              Client:= NIL;
              TInterlocked.Increment(FHeldCount);
            end;
        finally
          FreeAndNil(Client);
        end;
    end;
end;


{ Reads the request head (up to the empty line), sends the response, closes the connection. TRUE = HoldPath: the connection is still open }
function TLocalHttpServer.AnswerClient(Client: TSocket): Boolean;
VAR
  Buffer, Response: TBytes;
  Count: Integer;
  Head: string;
begin
  SetLength(Buffer, 4096);
  Head:= '';
  repeat
    if TSocket.Select(TFDSet.Create(Client), NIL, NIL, 5000 * 1000) <> TWaitResult.wrSignaled   { Microseconds }
    then raise ESocketError.Create('TLocalHttpServer: no request within 5 s. Received so far: ' + Head);
    { The explicit [] matters: without it the call binds to the "var Bytes: array of Byte; Offset; Count" overload (Buffer[0] as a 1-byte array, Offset 4096), which returns a negative count and reads nothing (measured) }
    Count:= Client.Receive(Buffer[0], Length(Buffer), []);
    if Count > 0
    then Head:= Head + TEncoding.ASCII.GetString(Buffer, 0, Count);
  until (Count <= 0) OR (Pos(#13#10#13#10, Head) > 0);

  FRequests:= FRequests + Head;
  if Assigned(Answer)
  then Response:= TEncoding.ASCII.GetBytes(Answer(Head))
  else Response:= FResponse;
  if Length(Response) > 0
  then Client.Send(Response);

  Result:= (HoldPath <> '') AND (Pos(' ' + HoldPath, Head) > 0);
  if Result then EXIT;

  { ForceClosed: skip shutdown(), which raises WSAENOTCONN when the client has already closed its side. closesocket still sends the pending data. }
  Client.Close(TRUE);
end;


procedure TLocalHttpServer.Stop;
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
  then raise Exception.Create('TLocalHttpServer: the server thread failed. ' + ErrorText);
end;




function CanConnect(CONST Host: string; Port: Word; OUT ErrorText: string): Boolean;
VAR
  Sock: TSocket;
begin
  Result:= FALSE;
  ErrorText:= '';
  Sock:= TSocket.Create(TSocketType.TCP);
  try
    try
      Sock.Connect(Host, '', '', Port);
      Sock.Close(TRUE);
      Result:= TRUE;
    except
      on E: ESocketError do
        begin
          { The failure is the answer of the probe: it is returned, not hidden }
          ErrorText:= E.ClassName + ': ' + E.Message;
        end;
    end;
  finally
    FreeAndNil(Sock);
  end;
end;




{-------------------------------------------------------------------------------------------------------------
   TTestDownload
-------------------------------------------------------------------------------------------------------------}
procedure TTestDownload.Setup;
begin
  FTestDir:= NewRunFolder(RunPrefix);
end;


procedure TTestDownload.TearDown;
begin
  CleanupTestDir;
end;


procedure TTestDownload.CleanupTestDir;
begin
  DeleteRunFolder(FTestDir, RunPrefix);
  FTestDir:= '';
end;


{ RHttpOptions Tests }

procedure TTestDownload.TestHttpOptions_Reset;
var
  Options: RHttpOptions;
begin
  { Every field holds a value that a caller might set and that differs from its default }
  Options.UserAgent        := 'Custom';
  Options.HandleRedirects  := FALSE;
  Options.MaxRedirects     := 3;
  Options.AllowCookies     := TRUE;
  Options.ResponseTimeout  := 1000;
  Options.ConnectionTimeout:= 2000;

  { Reset should restore defaults }
  Options.Reset;

  Assert.AreEqual('DelphiApp/1.0 (MyApp HttpDownloader; +http://www.example.com)', Options.UserAgent);
  Assert.IsTrue(Options.HandleRedirects, 'HandleRedirects');
  Assert.AreEqual(10, Options.MaxRedirects, 'MaxRedirects');
  Assert.IsFalse(Options.AllowCookies, 'AllowCookies');
  Assert.AreEqual(60000, Options.ResponseTimeout, 'ResponseTimeout');
  Assert.AreEqual(60000, Options.ConnectionTimeout, 'ConnectionTimeout');
end;

procedure TTestDownload.TestHttpOptions_DefaultValues;
var
  Options: RHttpOptions;
begin
  { A zeroed record: '', FALSE and 0 everywhere. AllowCookies defaults to FALSE, so it starts at TRUE. }
  Options:= Default(RHttpOptions);
  Options.AllowCookies:= TRUE;

  Options.Reset;

  Assert.AreEqual(USER_AGENT_STRING, Options.UserAgent);
  Assert.IsFalse(Options.AllowCookies);
  Assert.IsTrue(Options.HandleRedirects);
  Assert.AreEqual(10, Options.MaxRedirects);
  Assert.AreEqual(60000, Options.ConnectionTimeout);
  Assert.AreEqual(60000, Options.ResponseTimeout);
end;


{ Download Tests }

procedure TTestDownload.TestDownloadAsString_ValidUrl;
var
  Server: TLocalHttpServer;
  Content, ErrorMsg: string;
begin
  Server:= TLocalHttpServer.Create(LOCAL_TEST_BODY);
  try
    Content:= DownloadAsString(Server.Url('/page.html'), ErrorMsg);
    Server.Stop;
  finally
    FreeAndNil(Server);
  end;

  Assert.AreEqual('', ErrorMsg);
  Assert.AreEqual(LOCAL_TEST_BODY, Content, 'DownloadAsString must return the exact body');
end;

procedure TTestDownload.TestDownloadAsString_InvalidUrl;
var Content, ErrorMsg: string;
begin
  Content:= DownloadAsString('https://this.domain.does.not.exist.invalid/', ErrorMsg);

  { Should fail with an error }
  Assert.IsNotEmpty(ErrorMsg);
  Assert.AreEqual('', Content);
end;

procedure TTestDownload.TestDownloadToFile_ValidUrl;
var
  Server: TLocalHttpServer;
  FilePath, ErrorMsg: string;
begin
  FilePath:= TPath.Combine(FTestDir, 'download.html');
  Server:= TLocalHttpServer.Create(LOCAL_TEST_BODY);
  try
    DownloadToFile(Server.Url('/download.html'), FilePath, ErrorMsg);
    Server.Stop;
  finally
    FreeAndNil(Server);
  end;

  Assert.AreEqual('', ErrorMsg);
  Assert.IsTrue(FileExists(FilePath), 'File should have been created');
  Assert.AreEqual(LOCAL_TEST_BODY, TFile.ReadAllText(FilePath, TEncoding.UTF8), 'The file must hold the exact body');
end;

procedure TTestDownload.TestDownloadToFile_InvalidUrl;
var
  FilePath, ErrorMsg: string;
begin
  FilePath:= TPath.Combine(FTestDir, 'invalid.txt');
  DownloadToFile('https://this.domain.does.not.exist.invalid/', FilePath, ErrorMsg);

  { Should fail with an error }
  Assert.IsNotEmpty(ErrorMsg);
  Assert.IsFalse(FileExists(FilePath), 'File should not be created on error');
end;

procedure TTestDownload.TestDownloadToFile_Http404_NoFileCreated;
var
  Server: TLocalHttpServer;
  FilePath, ErrorMsg: string;
begin
  FilePath:= TPath.Combine(FTestDir, 'OnlineNews.ini');
  Server:= TLocalHttpServer.Create(TEncoding.ASCII.GetBytes('<!DOCTYPE html><html><body>Not Found</body></html>'), 'HTTP/1.1 404 Not Found');
  try
    DownloadToFile(Server.Url('/NewsMissing.ini'), FilePath, ErrorMsg);
    Server.Stop;
  finally
    FreeAndNil(Server);
  end;

  Assert.AreEqual('HTTP error 404: Not Found', ErrorMsg);
  Assert.IsFalse(FileExists(FilePath), 'The 404 page must not be saved as the file');
end;

procedure TTestDownload.TestDownloadToStream_ValidUrl;
var
  Server: TLocalHttpServer;
  Stream: TMemoryStream;
  ErrorMsg: string;
  Bytes: TBytes;
begin
  Stream:= NIL;
  Server:= TLocalHttpServer.Create(LOCAL_TEST_BODY);
  try
    try
      Stream:= DownloadToStream(Server.Url, ErrorMsg);
      Server.Stop;

      Assert.AreEqual('', ErrorMsg);
      Assert.IsNotNull(Stream, 'DownloadToStream must return a stream on success');
      SetLength(Bytes, Stream.Size);
      Stream.Position:= 0;
      Stream.ReadBuffer(Bytes, Length(Bytes));
      Assert.AreEqual(LOCAL_TEST_BODY, TEncoding.UTF8.GetString(Bytes), 'The stream must hold the exact body');
    finally
      FreeAndNil(Stream);
    end;
  finally
    FreeAndNil(Server);
  end;
end;

procedure TTestDownload.TestDownloadAsString_SimpleOverload;
var
  Server: TLocalHttpServer;
  Content: string;
begin
  Server:= TLocalHttpServer.Create(LOCAL_TEST_BODY);
  try
    Content:= DownloadAsString(Server.Url);
    Server.Stop;
  finally
    FreeAndNil(Server);
  end;

  Assert.AreEqual(LOCAL_TEST_BODY, Content, 'The simple overload must return the exact body');
end;

procedure TTestDownload.TestDownloadAsString_SimpleOverload_InvalidUrl;
var
  Content: string;
begin
  { Simple overload should return empty string on error, not raise exception }
  Content:= DownloadAsString('https://this.domain.does.not.exist.invalid/');
  Assert.AreEqual('', Content, 'Should return empty string on error');
end;

procedure TTestDownload.TestDownloadWithCustomOptions;
var
  Server: TLocalHttpServer;
  Content, ErrorMsg: string;
  Options: RHttpOptions;
begin
  Options.Reset;
  Options.ConnectionTimeout:= 30000;
  Options.ResponseTimeout:= 30000;
  Options.UserAgent:= 'TestAgent/1.0';

  Server:= TLocalHttpServer.Create(LOCAL_TEST_BODY);
  try
    Content:= DownloadAsString(Server.Url, ErrorMsg, nil, @Options);
    Server.Stop;

    Assert.AreEqual('', ErrorMsg);
    Assert.AreEqual(LOCAL_TEST_BODY, Content);
    Assert.IsTrue(Pos(#13#10'User-Agent: TestAgent/1.0'#13#10, Server.Requests) > 0, 'The request must carry the custom user agent. Request: ' + Server.Requests);
  finally
    FreeAndNil(Server);
  end;
end;




{ DownloadImageToFile }

procedure TTestDownload.TestDownloadImage_HtmlPageOver25KB_Rejected;
VAR
  FilePath: string;
  Size: Int64;
begin
  FilePath:= TPath.Combine(FTestDir, 'soft404.jpg');
  Assert.IsFalse(downloadImage(makeHtmlPage(NIL, '<!DOCTYPE html>'#13#10'<html lang="en">', SOFT404_PAGE_SIZE), FilePath, Size),
                 'A 31611-byte HTML page was accepted as an image');
  Assert.AreEqual(Int64(-1), Size, 'DownloadedSize must be -1 on failure');
  Assert.IsFalse(FileExists(FilePath), 'The rejected HTML page must be deleted');
end;


{ UTF-8 BOM, then blank lines and spaces, then <html> without a DOCTYPE }
procedure TTestDownload.TestDownloadImage_HtmlPageWithBomOver25KB_Rejected;
VAR
  FilePath: string;
  Size: Int64;
begin
  FilePath:= TPath.Combine(FTestDir, 'soft404bom.jpg');
  Assert.IsFalse(downloadImage(makeHtmlPage(TBytes.Create($EF, $BB, $BF, 13, 10, 32, 32, 9), '<HTML>', 40000), FilePath, Size),
                 'A 40000-byte HTML page with a BOM was accepted as an image');
  Assert.AreEqual(Int64(-1), Size, 'DownloadedSize must be -1 on failure');
  Assert.IsFalse(FileExists(FilePath), 'The rejected HTML page must be deleted');
end;


procedure TTestDownload.TestDownloadImage_HtmlPageUnder25KB_Rejected;
VAR
  FilePath: string;
  Size: Int64;
begin
  FilePath:= TPath.Combine(FTestDir, 'small404.jpg');
  Assert.IsFalse(downloadImage(makeHtmlPage(NIL, '<!doctype html>'#13#10'<html>', 3000), FilePath, Size),
                 'A 3000-byte HTML page was accepted as an image');
  Assert.AreEqual(Int64(-1), Size, 'DownloadedSize must be -1 on failure');
  Assert.IsFalse(FileExists(FilePath), 'The rejected HTML page must be deleted');
end;


{ Control: a JPEG over 25 KB is kept, even with the text '<html' inside its body }
procedure TTestDownload.TestDownloadImage_JpegOver25KB_Accepted;
VAR
  FilePath: string;
  Size: Int64;
  Jpeg: TBytes;
begin
  FilePath:= TPath.Combine(FTestDir, 'photo.jpg');
  Jpeg:= makeJpegBytes(SOFT404_PAGE_SIZE);
  Assert.IsTrue(downloadImage(Jpeg, FilePath, Size), 'A 31611-byte JPEG was rejected');
  Assert.AreEqual(Int64(SOFT404_PAGE_SIZE), Size, 'DownloadedSize');
  Assert.IsTrue(FileExists(FilePath), 'The JPEG must stay on disk');
  VAR Saved:= TFile.ReadAllBytes(FilePath);
  Assert.AreEqual(Integer(Length(Jpeg)), Integer(Length(Saved)), 'Saved file length');
  Assert.AreEqualMemory(@Jpeg[0], @Saved[0], Length(Jpeg), 'The file must hold the exact bytes sent');
end;


{ A web page sent instead of an image is a fault of the website, not of the program:
  one warning line, and the log window does not pop up although ShowLogOnError is TRUE.
  The LogWarn at the end proves the counter sees a pop-up. }
procedure TTestDownload.TestDownloadImage_HtmlPage_LogsWarningWithoutPopUp;
VAR
  Counter: TDownloadPopUpCounter;
  CounterRef: ILogObserver;
  OldShow, Accepted: Boolean;
  WarnsBefore, ErrorsBefore: Integer;
  Size: Int64;
begin
  Assert.IsNotNull(AppDataCore, 'Precondition: the runner created AppDataCore');
  Assert.IsNotNull(AppDataCore.RamLog, 'Precondition: AppDataCore has its log');

  Counter:= TDownloadPopUpCounter.Create;
  CounterRef:= Counter;
  OldShow:= AppDataCore.ShowLogOnError;
  AppDataCore.RamLog.RegisterLogObserver(CounterRef);
  try
    AppDataCore.ShowLogOnError:= TRUE;
    WarnsBefore := AppDataCore.RamLog.Count(TRUE, lvWarnings);   { Warnings and errors }
    ErrorsBefore:= AppDataCore.RamLog.Count(TRUE, lvErrors);

    Accepted:= downloadImage(makeHtmlPage(NIL, '<!DOCTYPE html>'#13#10'<html lang="en">', SOFT404_PAGE_SIZE), TPath.Combine(FTestDir, 'soft404.jpg'), Size);

    Assert.IsFalse(Accepted, 'Precondition: the HTML page is rejected');
    Assert.AreEqual(WarnsBefore+ 1, AppDataCore.RamLog.Count(TRUE, lvWarnings), 'One line at warning level or above');
    Assert.AreEqual(ErrorsBefore, AppDataCore.RamLog.Count(TRUE, lvErrors), 'A web page sent instead of an image must not log an error');
    Assert.AreEqual(0, Counter.PopUps, 'A web page sent instead of an image must not pop up the log window');

    TAppDataCore.LogWarn('TestDownloadImage_HtmlPage control');
    Assert.AreEqual(1, Counter.PopUps, 'Control: a plain LogWarn pops up the log window');
  finally
    AppDataCore.RamLog.UnregisterLogObserver(CounterRef);
    AppDataCore.ShowLogOnError:= OldShow;
  end;
end;


{ A dead picture URL (HTTP 404) is not a fault of the program:
  one warning line, and the log window does not pop up although ShowLogOnError is TRUE.
  The LogWarn at the end proves the counter sees a pop-up. }
procedure TTestDownload.TestDownloadImage_Http404_LogsWarningWithoutPopUp;
VAR
  Server: TLocalHttpServer;
  Counter: TDownloadPopUpCounter;
  CounterRef: ILogObserver;
  OldShow, Accepted: Boolean;
  WarnsBefore, ErrorsBefore: Integer;
  Size: Int64;
  FilePath: string;
begin
  Assert.IsNotNull(AppDataCore, 'Precondition: the runner created AppDataCore');
  Assert.IsNotNull(AppDataCore.RamLog, 'Precondition: AppDataCore has its log');

  FilePath:= TPath.Combine(FTestDir, 'dead_image.jpg');
  Counter:= TDownloadPopUpCounter.Create;
  CounterRef:= Counter;
  OldShow:= AppDataCore.ShowLogOnError;
  AppDataCore.RamLog.RegisterLogObserver(CounterRef);
  try
    AppDataCore.ShowLogOnError:= TRUE;
    WarnsBefore := AppDataCore.RamLog.Count(TRUE, lvWarnings);   { Warnings and errors }
    ErrorsBefore:= AppDataCore.RamLog.Count(TRUE, lvErrors);

    Server:= TLocalHttpServer.Create(TEncoding.ASCII.GetBytes('Not Found'), 'HTTP/1.1 404 Not Found');
    try
      Accepted:= DownloadImageToFile(Server.Url('/walls/dead_image.jpg'), FilePath, Size);
      Server.Stop;
    finally
      FreeAndNil(Server);
    end;

    Assert.IsFalse(Accepted, 'Precondition: a 404 answer is a failed download');
    Assert.AreEqual(Int64(-1), Size, 'DownloadedSize must be -1 on failure');
    Assert.IsFalse(FileExists(FilePath), 'A failed download must not leave a file');
    Assert.AreEqual(WarnsBefore+ 1, AppDataCore.RamLog.Count(TRUE, lvWarnings), 'One line at warning level or above');
    Assert.AreEqual(ErrorsBefore, AppDataCore.RamLog.Count(TRUE, lvErrors), 'A dead picture URL must not log an error');
    Assert.AreEqual(0, Counter.PopUps, 'A dead picture URL must not pop up the log window');

    TAppDataCore.LogWarn('TestDownloadImage_Http404 control');
    Assert.AreEqual(1, Counter.PopUps, 'Control: a plain LogWarn pops up the log window');
  finally
    AppDataCore.RamLog.UnregisterLogObserver(CounterRef);
    AppDataCore.ShowLogOnError:= OldShow;
  end;
end;


{ Run it alone and look for Tests_LightCore_MemoryManager_EventLog.txt beside the EXE: FastMM names there a string that the HTTP client loses; the leak check of DUnitX does not see it }
procedure TTestDownload.TestDownload_ConnectionRefused;
VAR
  Server: TLocalHttpServer;
  Stream: TMemoryStream;
  Address, ErrorMsg: string;
begin
  Server:= TLocalHttpServer.Create('');
  try
    Address:= Server.Url('/found');
  finally
    FreeAndNil(Server);                 { Nobody listens on this port any more }
  end;
  Assert.AreEqual('', DownloadAsString(Address, ErrorMsg));
  Assert.Contains(ErrorMsg, '(12029)', FALSE, 'DownloadAsString names the error: ' + ErrorMsg);

  Stream:= DownloadToStream(Address, ErrorMsg);
  try
    Assert.IsNull(Stream, 'No stream on an error');
    Assert.Contains(ErrorMsg, '(12029)', FALSE, 'DownloadToStream names the error: ' + ErrorMsg);
  finally
    FreeAndNil(Stream);
  end;
end;


{ The answers of the local server for the ProbeUrl tests, chosen by the path of the request }
function probeAnswer(CONST Head: string): string;

  function answerWith(CONST StatusLine, Headers: string): string;
  begin
    Result:= 'HTTP/1.1 ' + StatusLine + #13#10 + Headers + 'Content-Length: 0'#13#10'Connection: close'#13#10#13#10;
  end;

begin
  if Pos(' /found ', Head) > 0
  then EXIT(answerWith('200 OK', ''));
  if Pos('GET /onlyget ', Head) > 0
  then EXIT(answerWith('200 OK', ''));
  if Pos('HEAD /onlyget ', Head) > 0
  then EXIT(answerWith('405 Method Not Allowed', ''));
  if Pos('GET /head404 ', Head) > 0
  then EXIT(answerWith('200 OK', ''));
  if Pos(' /loginmoved ', Head) > 0
  then EXIT(answerWith('302 Found', 'Location: /moved'#13#10));
  if Pos(' /moved ', Head) > 0
  then EXIT(answerWith('301 Moved Permanently', 'Location: /moved2'#13#10));
  if Pos(' /moved2 ', Head) > 0
  then EXIT(answerWith('308 Permanent Redirect', 'Location: /found'#13#10));
  if Pos(' /movedlogin ', Head) > 0
  then EXIT(answerWith('301 Moved Permanently', 'Location: /login'#13#10));
  if Pos(' /login ', Head) > 0
  then EXIT(answerWith('302 Found', 'Location: /found'#13#10));
  if Pos(' /loop ', Head) > 0
  then EXIT(answerWith('302 Found', 'Location: /loop'#13#10));
  Result:= answerWith('404 Not Found', '');
end;


procedure TTestDownload.TestProbeUrl_Found_AsksWithHead;
VAR
  Server: TLocalHttpServer;
  Probe: RUrlProbe;
begin
  Server:= TLocalHttpServer.Create('');
  try
    Server.Answer:= probeAnswer;
    Probe:= ProbeUrl(Server.Url('/found'));
    Server.Stop;
    Assert.AreEqual(200, Probe.Status, Probe.ErrorMsg);
    Assert.AreEqual('', Probe.MovedTo);
    Assert.IsTrue(Probe.Error = peNone);
    Assert.IsTrue(Pos('HEAD /found ', Server.Requests) = 1, 'The first request is a HEAD: ' + Server.Requests);
    Assert.AreEqual(0, Pos('GET ', Server.Requests), 'HEAD was answered, so no GET: ' + Server.Requests);
  finally
    FreeAndNil(Server);
  end;
end;


procedure TTestDownload.TestProbeUrl_HeadRefused_AsksWithGet;
VAR
  Server: TLocalHttpServer;
  Probe: RUrlProbe;
begin
  Server:= TLocalHttpServer.Create('');
  try
    Server.Answer:= probeAnswer;
    Probe:= ProbeUrl(Server.Url('/onlyget'));
    Assert.AreEqual(200, Probe.Status, 'The page exists, only HEAD is refused');
    Probe:= ProbeUrl(Server.Url('/head404'));
    Assert.AreEqual(200, Probe.Status, 'HEAD says 404, GET finds the page: only GET counts');
    Server.Stop;
    Assert.Contains(Server.Requests, 'Range: bytes=0-0', 'The GET asks for one byte: ' + Server.Requests);
  finally
    FreeAndNil(Server);
  end;
end;


{ The answers of the firewall of microchip.com: 403 to every HEAD, 403 to a GET without an Accept header }
function firewallAnswer(CONST Head: string): string;
begin
  if (Pos('GET ', Head) = 1) AND (Pos(#13#10'Accept: ', Head) > 0)
  then Result:= 'HTTP/1.1 200 OK'#13#10'Content-Length: 4'#13#10'Connection: close'#13#10#13#10'page'
  else Result:= 'HTTP/1.1 403 Forbidden'#13#10'Content-Length: 0'#13#10'Connection: close'#13#10#13#10;
end;


{ How many Accept headers the requests hold, and all of them with this value }
function countAccept(CONST Requests, Value: string): Integer;
VAR
  Line: string;
begin
  Result:= 0;
  for Line in Requests.Split([#13#10]) do
    if Line.StartsWith('Accept:', TRUE) then
      begin
        Assert.AreEqual('Accept: ' + Value, Line);
        Inc(Result);
      end;
end;


procedure TTestDownload.TestProbeUrl_SendsAccept;
VAR
  Server: TLocalHttpServer;
  Probe: RUrlProbe;
begin
  Server:= TLocalHttpServer.Create('');
  try
    Server.Answer:= firewallAnswer;
    Probe:= ProbeUrl(Server.Url('/firewall'));
    Server.Stop;
    Assert.AreEqual(200, Probe.Status, 'The firewall refuses a request without Accept: ' + Server.Requests);
    Assert.AreEqual(2, countAccept(Server.Requests, '*/*'), 'One Accept in the HEAD and one in the GET: ' + Server.Requests);
  finally
    FreeAndNil(Server);
  end;
end;


procedure TTestDownload.TestDownloadAsString_SendsAccept;
VAR
  Server: TLocalHttpServer;
  Headers: TNetHeaders;
  Content, ErrorMsg: string;
begin
  Server:= TLocalHttpServer.Create('');
  try
    Server.Answer:= firewallAnswer;
    Content:= DownloadAsString(Server.Url('/firewall'), ErrorMsg);
    Server.Stop;
    Assert.AreEqual('', ErrorMsg);
    Assert.AreEqual('page', Content);
    Assert.AreEqual(1, countAccept(Server.Requests, '*/*'), Server.Requests);
  finally
    FreeAndNil(Server);
  end;

  { # The Accept of the caller goes out alone }
  Headers:= [TNetHeader.Create('Accept', 'image/webp')];
  Server:= TLocalHttpServer.Create('');
  try
    Server.Answer:= firewallAnswer;
    DownloadAsString(Server.Url('/firewall'), ErrorMsg, Headers);
    Server.Stop;
    Assert.AreEqual(1, countAccept(Server.Requests, 'image/webp'), Server.Requests);
  finally
    FreeAndNil(Server);
  end;
end;


procedure TTestDownload.TestDownloadToStream_SendsAccept;
VAR
  Server: TLocalHttpServer;
  Headers: TNetHeaders;
  Stream: TMemoryStream;
  ErrorMsg: string;
begin
  Server:= TLocalHttpServer.Create('');
  try
    Server.Answer:= firewallAnswer;
    Stream:= DownloadToStream(Server.Url('/firewall'), ErrorMsg);
    try
      Server.Stop;
      Assert.AreEqual('', ErrorMsg);
      Assert.IsNotNull(Stream);
      Assert.AreEqual(Int64(4), Stream.Size, 'The body is "page"');
      Assert.AreEqual(1, countAccept(Server.Requests, '*/*'), Server.Requests);
    finally
      FreeAndNil(Stream);
    end;
  finally
    FreeAndNil(Server);
  end;

  { # The Accept of the caller goes out alone }
  Headers:= [TNetHeader.Create('Accept', 'image/webp')];
  Server:= TLocalHttpServer.Create('');
  try
    Server.Answer:= firewallAnswer;
    Stream:= DownloadToStream(Server.Url('/firewall'), ErrorMsg, Headers);
    FreeAndNil(Stream);
    Server.Stop;
    Assert.AreEqual(1, countAccept(Server.Requests, 'image/webp'), Server.Requests);
  finally
    FreeAndNil(Server);
  end;
end;


procedure TTestDownload.TestProbeUrl_NotFound;
VAR
  Server: TLocalHttpServer;
  Probe: RUrlProbe;
begin
  Server:= TLocalHttpServer.Create('');
  try
    Server.Answer:= probeAnswer;
    Probe:= ProbeUrl(Server.Url('/nothing'));
    Assert.AreEqual(404, Probe.Status, Probe.ErrorMsg);
    Assert.IsTrue(Probe.Error = peNone, 'A 404 is an answer');
  finally
    FreeAndNil(Server);
  end;
end;


procedure TTestDownload.TestProbeUrl_Redirects;
VAR
  Server: TLocalHttpServer;
  Probe: RUrlProbe;
begin
  Server:= TLocalHttpServer.Create('');
  try
    Server.Answer:= probeAnswer;

    Probe:= ProbeUrl(Server.Url('/moved'));
    Assert.AreEqual(200, Probe.Status, Probe.ErrorMsg);
    Assert.AreEqual(Server.Url('/found'), Probe.FinalUrl);
    Assert.AreEqual(Server.Url('/found'), Probe.MovedTo, '301, then 308: moved for good to the last address');

    Probe:= ProbeUrl(Server.Url('/login'));
    Assert.AreEqual(Server.Url('/found'), Probe.FinalUrl);
    Assert.AreEqual('', Probe.MovedTo, '302 is temporary');

    Probe:= ProbeUrl(Server.Url('/movedlogin'));
    Assert.AreEqual(Server.Url('/found'), Probe.FinalUrl);
    Assert.AreEqual(Server.Url('/login'), Probe.MovedTo, '301, then 302: the permanent part ends before the 302');

    Probe:= ProbeUrl(Server.Url('/loginmoved'));
    Assert.AreEqual(Server.Url('/found'), Probe.FinalUrl);
    Assert.AreEqual('', Probe.MovedTo, '302, then 301: the first address did not move for good');
  finally
    FreeAndNil(Server);
  end;
end;


procedure TTestDownload.TestProbeUrl_RedirectLoop;
VAR
  Server: TLocalHttpServer;
  Probe: RUrlProbe;
  Options: RHttpOptions;
begin
  Options.Reset;
  Options.MaxRedirects:= 3;
  Server:= TLocalHttpServer.Create('');
  try
    Server.Answer:= probeAnswer;
    Probe:= ProbeUrl(Server.Url('/loop'), @Options);
    Assert.AreEqual(302, Probe.Status, 'The probe ends on the redirect');
    Assert.AreEqual('More than 3 redirects', Probe.ErrorMsg);
    Server.Stop;
    Assert.AreEqual(4, Integer(Length(Server.Requests.Split(['HEAD /loop ']))) - 1, 'The first request and 3 redirects: ' + Server.Requests);
  finally
    FreeAndNil(Server);
  end;
end;


{ The address comes from a web page: a space must go out escaped, an escape that is there already must not be escaped twice ('%2520' is another file) }
procedure TTestDownload.TestProbeUrl_SpaceAndEscape;
VAR Server: TLocalHttpServer;
begin
  Server:= TLocalHttpServer.Create('');
  try
    Server.Answer:= probeAnswer;
    ProbeUrl(Server.Url('/a b.html'));
    ProbeUrl(Server.Url('/c%20d.html'));
    ProbeUrl(Server.Url('/e?q=f g'));
    ProbeUrl(Server.Url('/h?q=i%20j+k&l=m%2Cn'));
    Server.Stop;
    Assert.Contains(Server.Requests, 'HEAD /a%20b.html HTTP'           , FALSE, Server.Requests);
    Assert.Contains(Server.Requests, 'HEAD /c%20d.html HTTP'           , FALSE, Server.Requests);
    Assert.Contains(Server.Requests, 'HEAD /e?q=f%20g HTTP'            , FALSE, Server.Requests);
    Assert.Contains(Server.Requests, 'HEAD /h?q=i%20j+k&l=m%2Cn HTTP'  , FALSE, Server.Requests);
  finally
    FreeAndNil(Server);
  end;
end;


procedure TTestDownload.TestProbeUrl_NoAnswer;
VAR
  Server: TLocalHttpServer;
  Address: string;
  Probe: RUrlProbe;
begin
  Server:= TLocalHttpServer.Create('');
  try
    Address:= Server.Url('/found');
  finally
    FreeAndNil(Server);                 { Nobody listens on this port any more }
  end;
  Probe:= ProbeUrl(Address);
  Assert.AreEqual(0, Probe.Status);
  Assert.IsTrue(Probe.Error = peNoConnection, 'A refused connection: ' + Probe.ErrorMsg);

  Probe:= ProbeUrl('http://this.domain.does.not.exist.invalid/');      { The same answer with and without Internet: RFC 6761 reserves .invalid, so no server has such a name }
  Assert.IsTrue(Probe.Error = peNameNotFound, 'An unknown name: ' + Probe.ErrorMsg);

  Probe:= ProbeUrl('http://');
  Assert.AreEqual(0, Probe.Status, 'An address with no host does not raise');
  Assert.IsTrue(Probe.Error = peOther, 'An address with no host is an error, and no refused connection');
end;


{-------------------------------------------------------------------------------------------------------------
   TDownloadCancel
-------------------------------------------------------------------------------------------------------------}
CONST
  CANCEL_TIME_LIMIT = 5000;    { Time limits of the requests, ms }
  MAX_CANCEL_MS     = 2000;    { A cancelled call must return within this time }
  CANCEL_TEXT       = 'Download cancelled';


{ /hold/silent: no answer at all. /hold/body: the head and the first 1000 of 100000 bytes. /moved: a redirect to /hold/silent }
function deadServerAnswer(CONST Head: string): string;
begin
  if Pos(' /hold/body', Head) > 0
  then EXIT('HTTP/1.1 200 OK'#13#10'Content-Length: 100000'#13#10#13#10 + StringOfChar('x', 1000));
  if Pos(' /moved', Head) > 0
  then EXIT('HTTP/1.1 302 Found'#13#10'Location: /hold/silent'#13#10'Content-Length: 0'#13#10'Connection: close'#13#10#13#10);
  Result:= '';
end;


function newDeadServer: TLocalHttpServer;
begin
  Result:= TLocalHttpServer.Create('');
  Result.Answer  := deadServerAnswer;
  Result.HoldPath:= '/hold/';
end;


function cancelOptions: RHttpOptions;
begin
  Result.Reset;
  Result.ConnectionTimeout:= CANCEL_TIME_LIMIT;
  Result.ResponseTimeout  := CANCEL_TIME_LIMIT;
end;


{ Runs Call in a thread, cancels when the server holds the connection, and returns the milliseconds from the cancel to the end of Call }
function cancelDuring(Server: TLocalHttpServer; Cancel: TDownloadCancel; CONST Call: TProc): Int64;
VAR
  Thread: TThread;
  Watch: TStopwatch;
  ErrorText: string;
begin
  ErrorText:= '';
  Thread:= TThread.CreateAnonymousThread(Call);
  try
    Thread.FreeOnTerminate:= FALSE;
    Thread.Start;

    Watch:= TStopwatch.StartNew;
    while (Server.HeldCount = 0) AND NOT Thread.Finished AND (Watch.ElapsedMilliseconds < 4000) do
      Sleep(5);
    Sleep(150);                          { The client now waits for data that never comes }
    if Server.HeldCount = 0
    then ErrorText:= 'Setup: the request never reached the server'
    else
      if Thread.Finished
      then ErrorText:= 'Setup: the call ended before the cancel';

    Watch:= TStopwatch.StartNew;
    Cancel.Cancel;
    Thread.WaitFor;
    Result:= Watch.ElapsedMilliseconds;

    if Thread.FatalException <> NIL
    then ErrorText:= 'The call raised: ' + Exception(Thread.FatalException).Message;
  finally
    FreeAndNil(Thread);
  end;
  Assert.AreEqual('', ErrorText);
end;


{ Cancels DownloadToStream on this path of the dead server }
procedure cancelStream(CONST Path: string);
VAR
  Server: TLocalHttpServer;
  Cancel: TDownloadCancel;
  Stream: TMemoryStream;
  Options: RHttpOptions;
  Address, ErrorMsg: string;
  Elapsed: Int64;
begin
  Stream := NIL;
  Options:= cancelOptions;
  Cancel := TDownloadCancel.Create;
  Server := newDeadServer;
  try
    Address:= Server.Url(Path);
    Elapsed:= cancelDuring(Server, Cancel,
      procedure
      begin
        Stream:= DownloadToStream(Address, ErrorMsg, NIL, @Options, Cancel);
      end);
    Assert.IsTrue(Elapsed < MAX_CANCEL_MS, 'The download ended only ' + IntToStr(Elapsed) + ' ms after the cancel');
    Assert.IsNull(Stream, 'A cancelled download gives no stream');
    Assert.AreEqual(CANCEL_TEXT, ErrorMsg);
  finally
    FreeAndNil(Stream);
    FreeAndNil(Server);
    FreeAndNil(Cancel);
  end;
end;


procedure TTestDownload.TestCancel_WaitingForTheAnswer;
begin
  cancelStream('/hold/silent');
end;


procedure TTestDownload.TestCancel_ReadingTheBody;
begin
  cancelStream('/hold/body');
end;


{ Nobody listens on the port, and Windows then repeats the connection for about 2 seconds before it gives up. Without a cancel the call lasts that long }
procedure TTestDownload.TestCancel_WhileConnecting;
VAR
  Server: TLocalHttpServer;
  Cancel: TDownloadCancel;
  Options: RHttpOptions;
  Thread: TThread;
  Watch: TStopwatch;
  Address, ErrorMsg: string;
  WasConnecting: Boolean;
  Elapsed: Int64;
begin
  Server:= TLocalHttpServer.Create('');
  Address:= Server.Url;
  FreeAndNil(Server);                    { The port is closed now }

  Options:= cancelOptions;
  Cancel := TDownloadCancel.Create;
  try
    Thread:= TThread.CreateAnonymousThread(
      procedure
      VAR Stream: TMemoryStream;
      begin
        Stream:= DownloadToStream(Address, ErrorMsg, NIL, @Options, Cancel);
        FreeAndNil(Stream);
      end);
    try
      Thread.FreeOnTerminate:= FALSE;
      Thread.Start;
      Sleep(200);
      WasConnecting:= NOT Thread.Finished;
      Watch:= TStopwatch.StartNew;
      Cancel.Cancel;
      Thread.WaitFor;
      Elapsed:= Watch.ElapsedMilliseconds;
    finally
      FreeAndNil(Thread);
    end;
  finally
    FreeAndNil(Cancel);
  end;
  Assert.IsTrue(WasConnecting, 'Setup: the call ended before the cancel: ' + ErrorMsg);
  Assert.IsTrue(Elapsed < 700, 'The download ended only ' + IntToStr(Elapsed) + ' ms after the cancel');
  Assert.AreEqual(CANCEL_TEXT, ErrorMsg);
end;


{ The client makes a new request for the address of the redirect: the cancel must reach that one }
procedure TTestDownload.TestCancel_AfterRedirect;
begin
  cancelStream('/moved');
end;


procedure TTestDownload.TestCancel_DownloadAsString;
VAR
  Server: TLocalHttpServer;
  Cancel: TDownloadCancel;
  Options: RHttpOptions;
  Content, ErrorMsg: string;
  Elapsed: Int64;
begin
  Options:= cancelOptions;
  Cancel := TDownloadCancel.Create;
  Server := newDeadServer;
  try
    Elapsed:= cancelDuring(Server, Cancel,
      procedure
      begin
        Content:= DownloadAsString(Server.Url('/hold/body'), ErrorMsg, NIL, @Options, Cancel);
      end);
    Assert.IsTrue(Elapsed < MAX_CANCEL_MS, 'The download ended only ' + IntToStr(Elapsed) + ' ms after the cancel');
    Assert.AreEqual('', Content);
    Assert.AreEqual(CANCEL_TEXT, ErrorMsg);
  finally
    FreeAndNil(Server);
    FreeAndNil(Cancel);
  end;
end;


{ The user stopped it, so the log gets no 'Failed to download' }
procedure TTestDownload.TestCancel_DownloadImage_NoFileNoLogLine;
VAR
  Server: TLocalHttpServer;
  Cancel: TDownloadCancel;
  FilePath: string;
  Accepted: Boolean;
  Size, Elapsed: Int64;
  WarnsBefore: Integer;
begin
  Accepted:= TRUE;
  Size    := 0;
  FilePath:= TPath.Combine(FTestDir, 'cancelled.jpg');
  WarnsBefore:= AppDataCore.RamLog.Count(TRUE, lvWarnings);
  Cancel:= TDownloadCancel.Create;
  Server:= newDeadServer;
  try
    Elapsed:= cancelDuring(Server, Cancel,
      procedure
      begin
        Accepted:= DownloadImageCancelable(Server.Url('/hold/body'), FilePath, Size, Cancel);
      end);
    Assert.IsTrue(Elapsed < MAX_CANCEL_MS, 'The download ended only ' + IntToStr(Elapsed) + ' ms after the cancel');
    Assert.IsFalse(Accepted);
    Assert.AreEqual(Int64(-1), Size, 'DownloadedSize must be -1 on failure');
    Assert.IsFalse(FileExists(FilePath), 'A cancelled download saves no file');
    Assert.AreEqual(WarnsBefore, AppDataCore.RamLog.Count(TRUE, lvWarnings), 'A cancel is not a warning');
  finally
    FreeAndNil(Server);
    FreeAndNil(Cancel);
  end;
end;


{ The HEAD is cancelled: no GET may follow }
procedure TTestDownload.TestCancel_ProbeUrl;
VAR
  Server: TLocalHttpServer;
  Cancel: TDownloadCancel;
  Options: RHttpOptions;
  Probe: RUrlProbe;
  Elapsed: Int64;
begin
  Options:= cancelOptions;
  Cancel := TDownloadCancel.Create;
  Server := newDeadServer;
  try
    Elapsed:= cancelDuring(Server, Cancel,
      procedure
      begin
        Probe:= ProbeUrl(Server.Url('/hold/silent'), @Options, Cancel);
      end);
    Server.Stop;
    Assert.IsTrue(Elapsed < MAX_CANCEL_MS, 'The probe ended only ' + IntToStr(Elapsed) + ' ms after the cancel');
    Assert.AreEqual(0, Probe.Status);
    Assert.IsTrue(Probe.Error = peCancelled, 'Error: ' + IntToStr(Ord(Probe.Error)) + ' ' + Probe.ErrorMsg);
    Assert.AreEqual(0, Pos('GET ', Server.Requests), Server.Requests);
  finally
    FreeAndNil(Server);
    FreeAndNil(Cancel);
  end;
end;


procedure TTestDownload.TestCancel_BeforeTheStart_SendsNothing;
VAR
  Server: TLocalHttpServer;
  Cancel: TDownloadCancel;
  Stream: TMemoryStream;
  Probe: RUrlProbe;
  ErrorMsg: string;
begin
  Stream:= NIL;
  Cancel:= TDownloadCancel.Create;
  Server:= TLocalHttpServer.Create(LOCAL_TEST_BODY);
  try
    Assert.IsFalse(Cancel.Cancelled);
    Cancel.Cancel;
    Assert.IsTrue(Cancel.Cancelled);
    Stream:= DownloadToStream(Server.Url, ErrorMsg, NIL, NIL, Cancel);
    Probe := ProbeUrl(Server.Url, NIL, Cancel);
    Server.Stop;
    Assert.AreEqual('', Server.Requests, 'No request may leave after the cancel');
    Assert.IsNull(Stream);
    Assert.AreEqual(CANCEL_TEXT, ErrorMsg);
    Assert.IsTrue(Probe.Error = peCancelled);
  finally
    FreeAndNil(Stream);
    FreeAndNil(Server);
    FreeAndNil(Cancel);
  end;
end;


{ Each download blocks a pool thread, so its request must not wait for a second one. More downloads than processors, all with one cancel object:
  all must reach the server, and all must end }
procedure TTestDownload.TestCancel_ManyDownloadsInPoolThreads;
VAR
  Server: TLocalHttpServer;
  Cancel: TDownloadCancel;
  Options: RHttpOptions;
  Tasks: TArray<ITask>;
  Watch: TStopwatch;
  Address: string;
  i, Held, CancelledCount: Integer;
  AllDone: Boolean;
begin
  CancelledCount:= 0;
  Options:= cancelOptions;
  Options.ConnectionTimeout:= 30000;
  Options.ResponseTimeout  := 30000;
  Cancel := TDownloadCancel.Create;
  Server := newDeadServer;
  try
    Address:= Server.Url('/hold/silent');
    SetLength(Tasks, TThread.ProcessorCount + 4);
    for i:= 0 to High(Tasks) do
      Tasks[i]:= TTask.Run(
        procedure
        VAR
          Msg: string;
          Stream: TMemoryStream;
        begin
          Stream:= DownloadToStream(Address, Msg, NIL, @Options, Cancel);
          FreeAndNil(Stream);
          if Msg = CANCEL_TEXT
          then TInterlocked.Increment(CancelledCount);
        end);

    Watch:= TStopwatch.StartNew;
    while (Server.HeldCount < Length(Tasks)) AND (Watch.ElapsedMilliseconds < 20000) do
      Sleep(10);
    Held:= Server.HeldCount;

    Cancel.Cancel;
    AllDone:= TTask.WaitForAll(Tasks, MAX_CANCEL_MS);
    if NOT AllDone
    then TTask.WaitForAll(Tasks, 90000);          { They still use Cancel and Options }

    Assert.AreEqual(Integer(Length(Tasks)), Held, 'Every request must reach the server while the others wait');
    Assert.IsTrue(AllDone, 'Not all downloads ended within ' + IntToStr(MAX_CANCEL_MS) + ' ms');
    Assert.AreEqual(Integer(Length(Tasks)), CancelledCount);
  finally
    FreeAndNil(Server);
    FreeAndNil(Cancel);
  end;
end;


{ Cancels a download Delay ms after its start. /moved ends in silence, so it can end only by the cancel or by its time limit }
procedure cancelAfter(CONST Address: string; Delay: Integer);
VAR
  Cancel: TDownloadCancel;
  Options: RHttpOptions;
  Watch: TStopwatch;
  LAddress, ErrorMsg: string;
  Thread: TThread;
  Elapsed: Int64;
begin
  LAddress:= Address;
  Options := cancelOptions;
  Cancel  := TDownloadCancel.Create;
  try
    Thread:= TThread.CreateAnonymousThread(
      procedure
      VAR Stream: TMemoryStream;
      begin
        Stream:= DownloadToStream(LAddress, ErrorMsg, NIL, @Options, Cancel);
        FreeAndNil(Stream);
      end);
    try
      Thread.FreeOnTerminate:= FALSE;
      Thread.Start;
      Sleep(Delay);
      Watch:= TStopwatch.StartNew;
      Cancel.Cancel;
      Thread.WaitFor;
      Elapsed:= Watch.ElapsedMilliseconds;
    finally
      FreeAndNil(Thread);
    end;
  finally
    FreeAndNil(Cancel);
  end;
  Assert.IsTrue(Elapsed < MAX_CANCEL_MS, 'Cancel after ' + IntToStr(Delay) + ' ms: the download ended only ' + IntToStr(Elapsed) + ' ms later');
  Assert.AreEqual(CANCEL_TEXT, ErrorMsg, 'Cancel after ' + IntToStr(Delay) + ' ms');
end;


{ The cancel comes 0 to 49 ms after the start, so it also hits moments between the phases (start, connect, redirect, wait) }
procedure TTestDownload.TestCancel_AtAnyMoment;
VAR
  Server: TLocalHttpServer;
  i: Integer;
begin
  Server:= newDeadServer;
  try
    for i:= 0 to 49 do
      cancelAfter(Server.Url('/moved'), i);
  finally
    FreeAndNil(Server);
  end;
end;


{ With a cancel object that is never cancelled, the answers are the same as without one }
procedure TTestDownload.TestCancel_NotUsed_SameResults;
VAR
  Server: TLocalHttpServer;
  Cancel: TDownloadCancel;
  Probe: RUrlProbe;
  FilePath, Address, ErrorMsg: string;
  Size: Int64;
  Jpeg: TBytes;
begin
  FilePath:= TPath.Combine(FTestDir, 'photo.jpg');
  Jpeg    := makeJpegBytes(SOFT404_PAGE_SIZE);
  Cancel  := TDownloadCancel.Create;
  try
    Server:= TLocalHttpServer.Create(Jpeg);
    try
      Assert.IsTrue(DownloadImageCancelable(Server.Url('/photo.jpg'), FilePath, Size, Cancel));
      Assert.AreEqual(Int64(SOFT404_PAGE_SIZE), Size);
      VAR Saved:= TFile.ReadAllBytes(FilePath);
      Assert.AreEqual(Integer(Length(Jpeg)), Integer(Length(Saved)));
      Assert.AreEqualMemory(@Jpeg[0], @Saved[0], Length(Jpeg), 'The file must hold the exact bytes sent');
    finally
      FreeAndNil(Server);
    end;

    Server:= TLocalHttpServer.Create('');
    try
      Server.Answer:= probeAnswer;
      Probe:= ProbeUrl(Server.Url('/moved'), NIL, Cancel);
      Assert.AreEqual(200, Probe.Status, Probe.ErrorMsg);
      Assert.AreEqual(Server.Url('/found'), Probe.MovedTo);
      Probe:= ProbeUrl(Server.Url('/onlyget'), NIL, Cancel);
      Assert.AreEqual(200, Probe.Status, 'HEAD refused, then GET');
      Assert.AreEqual('', DownloadAsString(Server.Url('/nothing'), ErrorMsg, NIL, NIL, Cancel));
      Assert.AreEqual('HTTP error 404: Not Found', ErrorMsg);
      Address:= Server.Url('/found');
    finally
      FreeAndNil(Server);                 { Nobody listens on this port any more }
    end;

    DownloadAsString(Address, ErrorMsg, NIL, NIL, Cancel);
    Assert.Contains(ErrorMsg, '(12029)', FALSE, 'A refused connection keeps its error: ' + ErrorMsg);
    Probe:= ProbeUrl(Address, NIL, Cancel);
    Assert.IsTrue(Probe.Error = peNoConnection, Probe.ErrorMsg);
  finally
    FreeAndNil(Cancel);
  end;
end;


{ IsHtmlPageFile }

{ An SVG starts with '<' too, but holds neither <html nor <!doctype html }
procedure TTestDownload.TestIsHtmlPageFile_SvgIsNotHtml;
VAR FilePath: string;
begin
  FilePath:= TPath.Combine(FTestDir, 'image.svg');
  TFile.WriteAllText(FilePath, '<?xml version="1.0" encoding="UTF-8"?>'#13#10'<svg xmlns="http://www.w3.org/2000/svg" width="10" height="10"><rect width="10" height="10"/></svg>', TEncoding.ASCII);
  Assert.IsFalse(IsHtmlPageFile(FilePath), 'An SVG file is not an HTML page');
end;


{ The first byte after the white space must be '<' }
procedure TTestDownload.TestIsHtmlPageFile_TextBeforeFirstTag;
VAR FilePath: string;
begin
  FilePath:= TPath.Combine(FTestDir, 'notes.txt');
  TFile.WriteAllText(FilePath, 'Notes about the tag <html> and <!DOCTYPE html>', TEncoding.ASCII);
  Assert.IsFalse(IsHtmlPageFile(FilePath), 'A text that only mentions the tags is not an HTML page');

  TFile.WriteAllText(FilePath, '  '#13#10'<!DOCTYPE html><html></html>', TEncoding.ASCII);
  Assert.IsTrue(IsHtmlPageFile(FilePath), 'White space before the first tag is allowed');
end;


procedure TTestDownload.TestIsHtmlPageFile_EmptyFile;
VAR FilePath: string;
begin
  FilePath:= TPath.Combine(FTestDir, 'empty.jpg');
  TFile.WriteAllBytes(FilePath, NIL);
  Assert.IsFalse(IsHtmlPageFile(FilePath), 'An empty file is not an HTML page');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestDownload);

end.
