unit Test.LightCore.Download;

{=============================================================================================================
   2026.12.07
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
  { An HTTP/1.1 server on 127.0.0.1, on a free port, that answers every request with the same body and
    records the head of every request it received. One background thread accepts the connections. }
  TLocalHttpServer = class
  strict private
    FListener: TSocket;
    FThread: TThread;
    FResponse: TBytes;
    FRequests: string;
    procedure Serve;
    procedure AnswerClient(Client: TSocket);
  public
    constructor Create(CONST Body: string); overload;
    constructor Create(CONST Body: TBytes); overload;   { Raw bytes, sent as they are: for binary bodies such as a JPEG }
    constructor Create(CONST Body: TBytes; CONST StatusLine: string); overload;   { StatusLine example: 'HTTP/1.1 404 Not Found' }
    destructor Destroy; override;
    function  Url(CONST Path: string = '/'): string;
    procedure Stop;                                  { Raises if the server thread died on an exception }
    property  Requests: string read FRequests;       { Every request head received. Read it only after Stop. }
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
          AnswerClient(Client);
        finally
          FreeAndNil(Client);
        end;
    end;
end;


{ Reads the request head (up to the empty line), sends the response, closes the connection }
procedure TLocalHttpServer.AnswerClient(Client: TSocket);
VAR
  Buffer: TBytes;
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
  Client.Send(FResponse);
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
  Assert.AreEqual(Length(Jpeg), Length(Saved), 'Saved file length');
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
