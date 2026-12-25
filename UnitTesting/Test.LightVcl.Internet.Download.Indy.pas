unit Test.LightVcl.Internet.Download.Indy;

{=============================================================================================================
   Unit tests for LightVcl.Internet.Download.Indy.pas
   Tests the Indy-based file download functionality.

   Note: Full integration tests require network access.
   These tests focus on parameter validation, thread class creation, and error handling.

   IMPORTANT: These tests require the OpenSSL DLLs (libeay32.dll & ssleay32.dll) for HTTPS tests.

   Includes TestInsight support: define TESTINSIGHT in project options.
=============================================================================================================}

interface

uses
  LightCore.IO,
  DUnitX.TestFramework,
  System.SysUtils,
  System.IOUtils,
  System.Classes;

type
  [TestFixture]
  TTestDownloadIndy = class
  private
    FTempDir: string;
    function GetTempFile(const Extension: string = '.tmp'): string;
    function countFiles: Integer;      { The files in FTempDir, subfolders not counted }
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { DownloadFile Parameter Validation Tests }
    [Test]
    procedure TestDownloadFile_EmptyURL;

    [Test]
    procedure TestDownloadFile_EmptyDestination;

    [Test]
    procedure TestDownloadFile_EmptyRefererAllowed;

    { DownloadThread Parameter Validation Tests }
    [Test]
    procedure TestDownloadThread_EmptyURL;

    [Test]
    procedure TestDownloadThread_EmptyDestination;

    { DownloadThread2 Parameter Validation Tests }
    [Test]
    procedure TestDownloadThread2_EmptyURL;

    [Test]
    procedure TestDownloadThread2_EmptyDestination;

    { TSendThread Tests }
    [Test]
    procedure TestTSendThread_Create;

    [Test]
    procedure TestTSendThread_CreateDestroy;

    { Invalid URL Tests - These require network access }
    [Test]
    procedure TestDownloadFile_InvalidURL_ReturnsFalse;

    [Test]
    procedure TestDownloadThread_InvalidURL_ReturnsFalse;

    [Test]
    procedure TestDownloadFile_InvalidURL_KeepsOldFile;

    [Test]
    procedure TestDownloadThread2_InvalidURL_KeepsOldFile;

    { Downloads from a local server }
    [Test]
    procedure TestDownloadFile_ReplacesOldFile;

    [Test]
    procedure TestDownloadFile_ExistingAntiFreeze;

    [Test]
    procedure TestDownloadFile_IncompleteBody_KeepsOldFile;

    [Test]
    procedure TestDownloadThread_IncompleteBody_KeepsOldFile;

    [Test]
    procedure TestDownloadThread2_IncompleteBody_KeepsOldFile;

    [Test]
    procedure TestDownloadFile_RedirectLoop_ReturnsFalse;

    [Test]
    procedure TestDownloadFile_KeepsPartFileOfUser;

    [Test]
    procedure TestDownloadFile_RelativePath_CurrentFolderChanges;

    [Test]
    procedure TestDownloadFile_MissingFolder_ReturnsFalse;
  end;

implementation

uses
  System.SyncObjs,
  System.Net.Socket,
  vcl.IdAntiFreeze,
  LightVcl.Internet.Download.Indy,
  Test.RunFolder;

CONST
  RunPrefix = 'TestVclDownloadIndy';


TYPE
  { An HTTP server on 127.0.0.1, on a free port, that sends the same bytes to every request and then closes the connection.
    TLocalHttpServer of Test.LightCore.Download does the same, but that unit registers its own fixture, and two of its tests need the AppDataCore object, which Tests_LightVcl.Internet.dpr does not create. }
  TAnswerServer = class
  strict private
    FListener: TSocket;
    FThread: TThread;
    FAnswer: TBytes;
    procedure serve;
    procedure answerClient(Client: TSocket);
  public
    BeforeAnswer: TProc;                       { Runs in the server thread, after the request arrived. Set it before the first request }
    constructor Create(CONST Answer: string);  { The whole answer: status line, headers, empty line, body. ASCII only }
    destructor Destroy; override;
    function  Url: string;
    procedure Stop;                            { Raises if the server thread died on an exception }
  end;


constructor TAnswerServer.Create(CONST Answer: string);
begin
  inherited Create;
  FAnswer:= TEncoding.ASCII.GetBytes(Answer);

  FListener:= TSocket.Create(TSocketType.TCP);
  FListener.Listen('127.0.0.1', '', 0);        { Port 0 = the OS picks a free port }

  FThread:= TThread.CreateAnonymousThread(serve);
  FThread.FreeOnTerminate:= FALSE;
  FThread.Start;
end;


destructor TAnswerServer.Destroy;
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


function TAnswerServer.Url: string;
begin
  Result:= 'http://127.0.0.1:' + IntToStr(FListener.LocalPort) + '/file.bin';
end;


{ Runs in the server thread }
procedure TAnswerServer.serve;
VAR
  Client: TSocket;
begin
  while NOT TThread.CheckTerminated do
    begin
      Client:= FListener.Accept(50);           { NIL after 50 ms without a connection }
      if Client <> NIL then
        TRY
          answerClient(Client);
        FINALLY
          FreeAndNil(Client);
        END;
    end;
end;


{ Reads the request head (up to the empty line), sends the answer, closes the connection }
procedure TAnswerServer.answerClient(Client: TSocket);
VAR
  Buffer: TBytes;
  Count: Integer;
  Head: string;
begin
  SetLength(Buffer, 4096);
  Head:= '';
  REPEAT
    if TSocket.Select(TFDSet.Create(Client), NIL, NIL, 5000 * 1000) <> TWaitResult.wrSignaled   { Microseconds }
    then raise ESocketError.Create('TAnswerServer: no request within 5 s. Received so far: ' + Head);
    { The explicit [] matters: without it the call binds to the "var Bytes: array of Byte; Offset; Count" overload, which reads nothing }
    Count:= Client.Receive(Buffer[0], Length(Buffer), []);
    if Count > 0
    then Head:= Head + TEncoding.ASCII.GetString(Buffer, 0, Count);
  UNTIL (Count <= 0) OR (Pos(#13#10#13#10, Head) > 0);

  if Assigned(BeforeAnswer)
  then BeforeAnswer();

  Client.Send(FAnswer);
  { ForceClosed: skip shutdown(), which raises WSAENOTCONN when the client has already closed its side. closesocket still sends the pending data. }
  Client.Close(TRUE);
end;


procedure TAnswerServer.Stop;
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
  then raise Exception.Create('TAnswerServer: the server thread failed. ' + ErrorText);
end;



{ FTempDir is <temp>\TestVclDownloadIndy_<GUID>\ (Test.RunFolder), deleted in TearDown }
procedure TTestDownloadIndy.Setup;
begin
  FTempDir:= NewRunFolder(RunPrefix);
end;


procedure TTestDownloadIndy.TearDown;
begin
  DeleteRunFolder(FTempDir, RunPrefix);
  FTempDir:= '';
end;


function TTestDownloadIndy.GetTempFile(const Extension: string): string;
begin
  Result:= TPath.Combine(FTempDir, TGUID.NewGuid.ToString + Extension);
end;


{ DownloadFile Parameter Validation Tests }

procedure TTestDownloadIndy.TestDownloadFile_EmptyURL;
var
  ErrorMsg: string;
begin
  Assert.WillRaise(
    procedure
    begin
      DownloadFile('', '', GetTempFile, ErrorMsg);
    end,
    EAssertionFailed,
    'Should raise assertion for empty URL');
end;


procedure TTestDownloadIndy.TestDownloadFile_EmptyDestination;
var
  ErrorMsg: string;
begin
  Assert.WillRaise(
    procedure
    begin
      DownloadFile('https://example.com/file.txt', '', '', ErrorMsg);
    end,
    EAssertionFailed,
    'Should raise assertion for empty destination');
end;


procedure TTestDownloadIndy.TestDownloadFile_EmptyRefererAllowed;
var
  ErrorMsg: string;
  TempFile: string;
begin
  // Empty referer should be allowed (it's optional)
  TempFile:= GetTempFile('.txt');

  // This will fail due to network issues but should NOT raise assertion
  Assert.WillNotRaise(
    procedure
    begin
      DownloadFile('https://invalid-test-url-12345.com/file.txt', '', TempFile, ErrorMsg);
    end,
    EAssertionFailed,
    'Empty referer should be allowed');
end;


{ DownloadThread Parameter Validation Tests }

procedure TTestDownloadIndy.TestDownloadThread_EmptyURL;
var
  ErrorMsg: string;
begin
  Assert.WillRaise(
    procedure
    begin
      DownloadThread('', GetTempFile, ErrorMsg);
    end,
    EAssertionFailed,
    'Should raise assertion for empty URL');
end;


procedure TTestDownloadIndy.TestDownloadThread_EmptyDestination;
var
  ErrorMsg: string;
begin
  Assert.WillRaise(
    procedure
    begin
      DownloadThread('https://example.com/file.txt', '', ErrorMsg);
    end,
    EAssertionFailed,
    'Should raise assertion for empty destination');
end;


{ DownloadThread2 Parameter Validation Tests }

procedure TTestDownloadIndy.TestDownloadThread2_EmptyURL;
var
  ErrorMsg: string;
begin
  Assert.WillRaise(
    procedure
    begin
      DownloadThread2('', GetTempFile, ErrorMsg);
    end,
    EAssertionFailed,
    'Should raise assertion for empty URL');
end;


procedure TTestDownloadIndy.TestDownloadThread2_EmptyDestination;
var
  ErrorMsg: string;
begin
  Assert.WillRaise(
    procedure
    begin
      DownloadThread2('https://example.com/file.txt', '', ErrorMsg);
    end,
    EAssertionFailed,
    'Should raise assertion for empty destination');
end;


{ TSendThread Tests }

{ The caller sets URL and DestFile before Start, so the constructor must create the thread suspended.
  TThread.AfterConstruction resumes a thread created with Create(FALSE), which clears Suspended
  (c:\Delphi\Delphi 13\source\rtl\common\System.Classes.pas, TThread.AfterConstruction and TThread.InternalStart). }
procedure TTestDownloadIndy.TestTSendThread_Create;
var
  Thread: TSendThread;
begin
  Thread:= TSendThread.Create;
  TRY
    Assert.IsTrue(Thread.Handle <> 0, 'The constructor must create the OS thread');
    Assert.IsTrue(Thread.Suspended, 'The thread must wait for Start');
    Assert.IsFalse(Thread.FreeOnTerminate, 'The caller frees the thread itself');
  FINALLY
    FreeAndNil(Thread);
  END;
end;


procedure TTestDownloadIndy.TestTSendThread_CreateDestroy;
begin
  // Test that create/destroy cycle works without memory leaks
  Assert.WillNotRaiseAny(
    procedure
    var
      Thread: TSendThread;
    begin
      Thread:= TSendThread.Create;
      Thread.URL:= 'https://example.com';
      Thread.DestFile:= 'C:\test.txt';
      FreeAndNil(Thread);
    end,
    'Create/Destroy cycle should work without errors');
end;


{ Invalid URL Tests

  The URL points at port 1 of the loopback address, where nothing listens: the request fails on this PC, with no
  DNS lookup and no traffic leaving it. Plain http, so a missing OpenSSL DLL is not the cause either: TIdSSLIOHandlerSocketOpenSSL
  ignores it in pass-through mode (c:\Delphi\Delphi 13\source\Indy10\Protocols\IdSSLOpenSSL.pas:2789-2790).
  The connect fails with an Indy socket error: 10061 (connection refused), or 10013 when a firewall blocks the EXE. }
CONST
  UnreachableURL = 'http://127.0.0.1:1/file.txt';

procedure TTestDownloadIndy.TestDownloadFile_InvalidURL_ReturnsFalse;
var
  ErrorMsg: string;
  Result: Boolean;
  TempFile: string;
begin
  TempFile:= GetTempFile('.txt');

  // An invalid/unreachable URL should return False with an error message
  Result:= DownloadFile(UnreachableURL, '', TempFile, ErrorMsg);

  Assert.IsFalse(Result, 'Should return False for invalid URL');
  Assert.AreEqual(1, Pos('Socket Error #', ErrorMsg), 'ErrorMsg must carry the socket error of the failed connect. Got: ' + ErrorMsg);
  Assert.AreEqual(' (-1)', Copy(ErrorMsg, Length(ErrorMsg) - 4, 5), 'No HTTP response arrived, so the response code in ErrorMsg is -1. Got: ' + ErrorMsg);
  Assert.IsTrue(NOT FileExists(TempFile) OR (LightCore.IO.GetFileSize(TempFile) = 0), 'Nothing may be written to the destination file');
end;


procedure TTestDownloadIndy.TestDownloadThread_InvalidURL_ReturnsFalse;
var
  ErrorMsg: string;
  Result: Boolean;
  TempFile: string;
begin
  TempFile:= GetTempFile('.txt');

  // An invalid/unreachable URL should return False with an error message
  Result:= DownloadThread(UnreachableURL, TempFile, ErrorMsg);

  Assert.IsFalse(Result, 'Should return False for invalid URL');
  Assert.AreEqual(1, Pos('Socket Error #', ErrorMsg), 'ErrorMsg must carry the socket error of the failed connect. Got: ' + ErrorMsg);
  Assert.AreEqual(' (-1)', Copy(ErrorMsg, Length(ErrorMsg) - 4, 5), 'No HTTP response arrived, so the response code in ErrorMsg is -1. Got: ' + ErrorMsg);
  Assert.IsFalse(FileExists(TempFile), 'DownloadThread saves the file only after a successful Get');
end;


{ Downloads from a local server (TAnswerServer) }
CONST
  OldContent = 'content of the older file';
  NewContent = 'content of the new file 0123456789';

  { Announces 1000 bytes, sends 7, then the server closes the connection }
  IncompleteAnswer = 'HTTP/1.1 200 OK'#13#10'Content-Type: application/octet-stream'#13#10'Content-Length: 1000'#13#10'Connection: close'#13#10#13#10'partial';

  { Redirects to itself, for ever }
  RedirectAnswer = 'HTTP/1.1 302 Found'#13#10'Location: /file.bin'#13#10'Content-Length: 0'#13#10'Connection: close'#13#10#13#10;


{ A complete answer with NewContent as the body }
function goodAnswer: string;
begin
  Result:= 'HTTP/1.1 200 OK'#13#10'Content-Type: application/octet-stream'#13#10'Content-Length: ' + IntToStr(Length(NewContent)) + #13#10'Connection: close'#13#10#13#10 + NewContent;
end;


function TTestDownloadIndy.countFiles: Integer;
begin
  Result:= Integer(Length(TDirectory.GetFiles(FTempDir)));
end;


{ No byte arrives, so FALSE is the easy part: the test is about the older file, which must not be emptied before the download succeeded }
procedure TTestDownloadIndy.TestDownloadFile_InvalidURL_KeepsOldFile;
var
  ErrorMsg, DestFile: string;
  Success: Boolean;
begin
  DestFile:= GetTempFile('.bin');
  TFile.WriteAllText(DestFile, OldContent);

  Success:= DownloadFile(UnreachableURL, '', DestFile, ErrorMsg);

  Assert.IsFalse(Success, 'Nothing listens at the URL');
  Assert.AreEqual(OldContent, TFile.ReadAllText(DestFile), 'A failed download must not touch the older file');
  Assert.AreEqual(1, countFiles, 'A failed download must leave no partial file');
end;


procedure TTestDownloadIndy.TestDownloadThread2_InvalidURL_KeepsOldFile;
var
  ErrorMsg, DestFile: string;
  Success: Boolean;
begin
  DestFile:= GetTempFile('.bin');
  TFile.WriteAllText(DestFile, OldContent);

  Success:= DownloadThread2(UnreachableURL, DestFile, ErrorMsg);

  Assert.IsFalse(Success, 'Nothing listens at the URL');
  Assert.AreEqual(OldContent, TFile.ReadAllText(DestFile), 'A failed download must not touch the older file');
  Assert.AreEqual(1, countFiles, 'A failed download must leave no partial file');
end;


procedure TTestDownloadIndy.TestDownloadFile_ReplacesOldFile;
var
  Server: TAnswerServer;
  ErrorMsg, DestFile: string;
  Success: Boolean;
begin
  DestFile:= GetTempFile('.txt');
  TFile.WriteAllText(DestFile, OldContent);

  Server:= TAnswerServer.Create(goodAnswer);
  TRY
    Success:= DownloadFile(Server.Url, '', DestFile, ErrorMsg);
    Server.Stop;
  FINALLY
    FreeAndNil(Server);
  END;

  Assert.IsTrue(Success, 'The download must succeed. ErrorMsg: ' + ErrorMsg);
  Assert.AreEqual('', ErrorMsg);
  Assert.AreEqual(NewContent, TFile.ReadAllText(DestFile), 'The new file must replace the older one');
  Assert.AreEqual(1, countFiles, 'The temporary file must be gone');
end;


{ An application may have only one TIdAntiFreeze. DownloadFile must work in an application that already has one on a form }
procedure TTestDownloadIndy.TestDownloadFile_ExistingAntiFreeze;
var
  AntiFreeze: TIdAntiFreeze;
  Server: TAnswerServer;
  ErrorMsg, DestFile: string;
  Success: Boolean;
begin
  DestFile:= GetTempFile('.txt');
  Server:= NIL;
  AntiFreeze:= TIdAntiFreeze.Create(NIL);
  TRY
    Server:= TAnswerServer.Create(goodAnswer);
    Success:= DownloadFile(Server.Url, '', DestFile, ErrorMsg);
    Server.Stop;
  FINALLY
    FreeAndNil(Server);
    FreeAndNil(AntiFreeze);
  END;

  Assert.IsTrue(Success, 'The download must succeed. ErrorMsg: ' + ErrorMsg);
  Assert.AreEqual(NewContent, TFile.ReadAllText(DestFile));
end;


procedure TTestDownloadIndy.TestDownloadFile_IncompleteBody_KeepsOldFile;
var
  Server: TAnswerServer;
  ErrorMsg, DestFile: string;
  Success: Boolean;
begin
  DestFile:= GetTempFile('.bin');
  TFile.WriteAllText(DestFile, OldContent);

  Server:= TAnswerServer.Create(IncompleteAnswer);
  TRY
    Success:= DownloadFile(Server.Url, '', DestFile, ErrorMsg);
    Server.Stop;
  FINALLY
    FreeAndNil(Server);
  END;

  Assert.IsFalse(Success, 'Only 7 of 1000 bytes arrived');
  Assert.AreEqual('Download incomplete: 7 of 1000 bytes received (200)', ErrorMsg);
  Assert.AreEqual(OldContent, TFile.ReadAllText(DestFile), 'A failed download must not touch the older file');
  Assert.AreEqual(1, countFiles, 'A failed download must leave no partial file');
end;


procedure TTestDownloadIndy.TestDownloadThread_IncompleteBody_KeepsOldFile;
var
  Server: TAnswerServer;
  ErrorMsg, DestFile: string;
  Success: Boolean;
begin
  DestFile:= GetTempFile('.bin');
  TFile.WriteAllText(DestFile, OldContent);

  Server:= TAnswerServer.Create(IncompleteAnswer);
  TRY
    Success:= DownloadThread(Server.Url, DestFile, ErrorMsg);
    Server.Stop;
  FINALLY
    FreeAndNil(Server);
  END;

  Assert.IsFalse(Success, 'Only 7 of 1000 bytes arrived');
  Assert.AreEqual('Download incomplete: 7 of 1000 bytes received (200)', ErrorMsg);
  Assert.AreEqual(OldContent, TFile.ReadAllText(DestFile), 'A failed download must not touch the older file');
end;


procedure TTestDownloadIndy.TestDownloadThread2_IncompleteBody_KeepsOldFile;
var
  Server: TAnswerServer;
  ErrorMsg, DestFile: string;
  Success: Boolean;
begin
  DestFile:= GetTempFile('.bin');
  TFile.WriteAllText(DestFile, OldContent);

  Server:= TAnswerServer.Create(IncompleteAnswer);
  TRY
    Success:= DownloadThread2(Server.Url, DestFile, ErrorMsg);
    Server.Stop;
  FINALLY
    FreeAndNil(Server);
  END;

  Assert.IsFalse(Success, 'Only 7 of 1000 bytes arrived');
  Assert.AreEqual('Download incomplete: 7 of 1000 bytes received (200)', ErrorMsg);
  Assert.AreEqual(OldContent, TFile.ReadAllText(DestFile), 'A failed download must not touch the older file');
  Assert.AreEqual(1, countFiles, 'A failed download must leave no partial file');
end;


{ Indy gives up after RedirectMaximum redirects and returns from Get without an exception }
procedure TTestDownloadIndy.TestDownloadFile_RedirectLoop_ReturnsFalse;
var
  Server: TAnswerServer;
  ErrorMsg, DestFile: string;
  Success: Boolean;
begin
  DestFile:= GetTempFile('.bin');

  Server:= TAnswerServer.Create(RedirectAnswer);
  TRY
    Success:= DownloadFile(Server.Url, '', DestFile, ErrorMsg);
    Server.Stop;
  FINALLY
    FreeAndNil(Server);
  END;

  Assert.IsFalse(Success, 'The file never arrived');
  Assert.AreEqual(' (302)', Copy(ErrorMsg, Length(ErrorMsg) - 5, 6), 'Got: ' + ErrorMsg);
  Assert.AreEqual(0, countFiles, 'No file may be written');
end;


{ <DestFile>.part can be the unfinished download of another program }
procedure TTestDownloadIndy.TestDownloadFile_KeepsPartFileOfUser;
var
  Server: TAnswerServer;
  ErrorMsg, DestFile: string;
  Success: Boolean;
begin
  DestFile:= GetTempFile('.bin');
  TFile.WriteAllText(DestFile + '.part', OldContent);

  Server:= TAnswerServer.Create(goodAnswer);
  TRY
    Success:= DownloadFile(Server.Url, '', DestFile, ErrorMsg);
    Server.Stop;
  FINALLY
    FreeAndNil(Server);
  END;

  Assert.IsTrue(Success, 'The download must succeed. ErrorMsg: ' + ErrorMsg);
  Assert.AreEqual(NewContent, TFile.ReadAllText(DestFile));
  Assert.IsTrue(FileExists(DestFile + '.part'), 'The .part file of the user must stay');
  Assert.AreEqual(OldContent, TFile.ReadAllText(DestFile + '.part'), 'The .part file of the user must keep its content');
end;


{ The current folder changes while the download runs, as a file dialog can do.
  The file must land in the folder that was current when DownloadFile was called. }
procedure TTestDownloadIndy.TestDownloadFile_RelativePath_CurrentFolderChanges;
var
  Server: TAnswerServer;
  ErrorMsg, StartFolder, OtherFolder: string;
  Success: Boolean;
begin
  StartFolder:= GetCurrentDir;
  OtherFolder:= TPath.Combine(FTempDir, 'Other');
  Assert.IsTrue(CreateDir(OtherFolder), 'Precondition: the second folder exists');

  Server:= TAnswerServer.Create(goodAnswer);
  TRY
    Server.BeforeAnswer:= procedure
      begin
        SetCurrentDir(OtherFolder);
      end;
    Assert.IsTrue(SetCurrentDir(FTempDir), 'Precondition: the current folder is the run folder');
    Success:= DownloadFile(Server.Url, '', 'relative.bin', ErrorMsg);
    Server.Stop;
  FINALLY
    SetCurrentDir(StartFolder);        { Before TearDown: Windows cannot delete the current folder }
    FreeAndNil(Server);
  END;

  Assert.IsTrue(Success, 'The download must succeed. ErrorMsg: ' + ErrorMsg);
  Assert.AreEqual(NewContent, TFile.ReadAllText(TPath.Combine(FTempDir, 'relative.bin')));
  Assert.AreEqual(1, countFiles, 'The temporary file must be gone');
end;


{ DownloadFile promises FALSE and a text in ErrorMsg, not an exception }
procedure TTestDownloadIndy.TestDownloadFile_MissingFolder_ReturnsFalse;
var
  ErrorMsg: string;
  Success: Boolean;
begin
  Success:= DownloadFile(UnreachableURL, '', TPath.Combine(FTempDir, 'NoSuchFolder\file.bin'), ErrorMsg);

  Assert.IsFalse(Success, 'The file cannot be created');
  Assert.AreEqual(1, Pos('Failed to create file: ', ErrorMsg), 'Got: ' + ErrorMsg);
end;


initialization
  TDUnitX.RegisterTestFixture(TTestDownloadIndy);

end.
