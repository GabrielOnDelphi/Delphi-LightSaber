unit Test.DirectoryWatch;

{=============================================================================================================
   KEEP: Unit tests for External\DirectoryWatch.pas

   TDirectoryWatch watches a folder in a thread of its own. The thread posts its results to a window of the
   thread that created the object, so each test pumps the messages of its own thread (pumpMessages).

   Every test watches a run folder of its own (Test.RunFolder) that TearDown deletes.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.Classes,
  System.SysUtils,
  DirectoryWatch;

type
  [TestFixture]
  TTestDirectoryWatch = class
  private
    FTestFolder: string;
    FErrors: Integer;
    FNotifications: Integer;
    FNames: TStringList;            { The file name of each notification, in the order they came }
    procedure countError(const Sender: TObject; const ErrorCode: Integer; const ErrorMessage: string);
    procedure countNotification(const Sender: TObject; const Action: TWatchAction; const FileName: string);
    procedure pumpMessages(Duration: Integer);
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    [Test]
    procedure WindowsRefusesTheCall_OneErrorOnly;

    [Test]
    procedure NewFile_IsReported;

    [Test]
    procedure TooManyChanges_NoStaleNames_AndTheWatchGoesOn;
  end;

implementation

uses
  Winapi.Windows,
  Winapi.Messages,
  System.IOUtils,
  System.Rtti,
  System.Diagnostics,
  Test.RunFolder;

CONST
  WatchPrefix = 'TestDirectoryWatch';


procedure TTestDirectoryWatch.Setup;
begin
  FTestFolder:= NewRunFolder(WatchPrefix);
  FErrors:= 0;
  FNotifications:= 0;
  FNames:= TStringList.Create;
end;


procedure TTestDirectoryWatch.TearDown;
begin
  FreeAndNil(FNames);
  DeleteRunFolder(FTestFolder, WatchPrefix);
  FTestFolder:= '';
end;


procedure TTestDirectoryWatch.countError(const Sender: TObject; const ErrorCode: Integer; const ErrorMessage: string);
begin
  Inc(FErrors);
end;


procedure TTestDirectoryWatch.countNotification(const Sender: TObject; const Action: TWatchAction; const FileName: string);
begin
  Inc(FNotifications);
  FNames.Add(FileName);
end;


{ The watcher thread posts its results to a window of this thread.
  Not Application.ProcessMessages: that one returns only when the queue is empty, and a thread in an endless loop keeps it full. }
procedure TTestDirectoryWatch.pumpMessages(Duration: Integer);
VAR
  Watch: TStopwatch;
  Msg: TMsg;
begin
  Watch:= TStopwatch.StartNew;
  WHILE Watch.ElapsedMilliseconds < Duration DO
    if PeekMessage(Msg, 0, 0, 0, PM_REMOVE)
    then DispatchMessage(Msg)
    else Sleep(5);
end;


{ With no filter, Windows refuses ReadDirectoryChangesW each time (ERROR_INVALID_PARAMETER).
  It refuses it each time for a folder that is deleted between two calls too, but a test cannot hit that moment. }
procedure TTestDirectoryWatch.WindowsRefusesTheCall_OneErrorOnly;
VAR Watcher: TDirectoryWatch;
begin
  Watcher:= TDirectoryWatch.Create;
  TRY
    Watcher.Directory   := FTestFolder;
    Watcher.WatchOptions:= [];
    Watcher.OnError     := countError;
    Watcher.Start;
    pumpMessages(300);
    Assert.AreEqual(1, FErrors, 'The thread must stop after the error');
  FINALLY
    FreeAndNil(Watcher);
  END;
end;


procedure TTestDirectoryWatch.NewFile_IsReported;
VAR Watcher: TDirectoryWatch;
begin
  Watcher:= TDirectoryWatch.Create;
  TRY
    Watcher.Directory:= FTestFolder;
    Watcher.OnError  := countError;
    Watcher.OnNotify := countNotification;
    Watcher.Start;
    pumpMessages(100);
    TFile.WriteAllText(FTestFolder + 'new.txt', 'x');
    pumpMessages(300);
    Assert.IsTrue(FNotifications > 0, 'The new file must be reported');
    Assert.AreEqual(0, FErrors);
  FINALLY
    FreeAndNil(Watcher);
  END;
end;


{ The thread stands still while 200 files are made, and the buffer has room for a few of them only: Windows then drops
  the changes and answers with 0 bytes. The buffer still holds the names of the answer before, which must not be reported again. }
procedure TTestDirectoryWatch.TooManyChanges_NoStaleNames_AndTheWatchGoesOn;
CONST
  FileCount = 200;
VAR
  Watcher: TDirectoryWatch;
  Sorted: TStringList;
  Handle: THandle;
  ThreadHandle: THandle;
  Context: TRttiContext;
  i: Integer;
begin
  Sorted:= TStringList.Create;
  Watcher:= TDirectoryWatch.Create;
  TRY
    Watcher.Directory   := FTestFolder;
    Watcher.BufferSize  := 1;
    Watcher.WatchOptions:= [woFileName];           { Then each new file gives one notification }
    Watcher.OnError     := countError;
    Watcher.OnNotify    := countNotification;
    Watcher.Start;
    pumpMessages(100);

    ThreadHandle:= (Context.GetType(TDirectoryWatch).GetField('FWatchThread').GetValue(Watcher).AsObject as TThread).Handle;
    Assert.IsTrue(SuspendThread(ThreadHandle) <> DWORD(-1), 'Precondition: the thread stands still');
    TRY
     for i:= 1 to FileCount do
      begin
       Handle:= FileCreate(FTestFolder + 'A file with a long name, so that few records fit into the buffer ' + IntToStr(i));
       Assert.IsTrue(Handle <> INVALID_HANDLE_VALUE, 'Precondition: the file is made');
       FileClose(Handle);
      end;
    FINALLY
      ResumeThread(ThreadHandle);
    END;
    pumpMessages(500);
    Assert.IsTrue(FErrors > 0, 'Precondition: the buffer overflowed');

    Sorted.Assign(FNames);
    Sorted.Sort;
    for i:= 1 to Sorted.Count- 1 do
      Assert.AreNotEqual(Sorted[i- 1], Sorted[i], 'Reported twice, so it was read from an old buffer');

    FNames.Clear;
    TFile.WriteAllText(FTestFolder + 'last.txt', 'x');
    pumpMessages(300);
    Assert.IsTrue(FNames.IndexOf('last.txt') >= 0, 'The watcher must go on after the overflow');
  FINALLY
    FreeAndNil(Watcher);
    FreeAndNil(Sorted);
  END;
end;


initialization
  TDUnitX.RegisterTestFixture(TTestDirectoryWatch);

end.
