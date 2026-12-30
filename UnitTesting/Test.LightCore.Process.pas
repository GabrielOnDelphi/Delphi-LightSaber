unit Test.LightCore.Process;

{=============================================================================================================
   Unit tests for LightCore.Process.pas
   Tests process query and termination functions using TlHelp32 API.
   The tests of ProcessExePath, RunningExePaths and ProcessStartTime use the same dummy processes as KillProcess.

   Note:
     - These tests interact with real system processes.
     - ProcessRunning tests use commonly available Windows processes (explorer.exe, csrss.exe).
     - KillProcess is tested against a dummy process to avoid killing important processes.
       The dummy is a copy of sort.exe with a name made of a new GUID, in a run folder of its own,
       so KillProcess can match no other process. It waits for input on a pipe that the test keeps open.
       A test that needs two processes of one name puts two copies in the subfolders A and B of its run folder.
     - The whole fixture is compiled only when MSWINDOWS is defined, because off Windows LightCore.Process declares nothing.
=============================================================================================================}

interface

{$IFDEF MSWINDOWS}
uses
  DUnitX.TestFramework,
  System.SysUtils,
  Winapi.Windows,
  LightCore.Process;

type
  [TestFixture]
  TTestProcess = class
  public
    { ProcessRunning tests }
    [Test]
    procedure Test_ProcessRunning_EmptyParam_RaisesException;

    [Test]
    procedure Test_ProcessRunning_NonExistentProcess_ReturnsFalse;

    [Test]
    procedure Test_ProcessRunning_ExplorerProcess_ReturnsTrue;

    [Test]
    procedure Test_ProcessRunning_CaseInsensitive;

    [Test]
    procedure Test_ProcessRunning_WithFullPath_ExtractsFilename;

    [Test]
    procedure Test_ProcessRunning_CurrentProcess_ReturnsTrue;

    { KillProcess tests }
    [Test]
    procedure Test_KillProcess_EmptyParam_RaisesException;

    [Test]
    procedure Test_KillProcess_NonExistentProcess_ReturnsTrue;

    [Test]
    procedure Test_KillProcess_ProtectedProcess_ReturnsFalse;

    [Test]
    procedure Test_KillProcess_FullPath_KillsTheProcess;

    [Test]
    procedure Test_KillProcess_FullPath_SparesSameNameInOtherFolder;

    [Test]
    procedure Test_KillProcess_BareName_KillsAllOfThatName;

    { ProcessExePath tests }
    [Test]
    procedure Test_ProcessExePath_OwnProcess;

    [Test]
    procedure Test_ProcessExePath_AnotherProcess;

    [Test]
    procedure Test_ProcessExePath_NoProcess_IsEmpty;

    [Test]
    procedure Test_ProcessExePath_EndedProcess_IsEmpty;

    { RunningExePaths tests }
    [Test]
    procedure Test_RunningExePaths_EachProcessOfThatName;

    [Test]
    procedure Test_RunningExePaths_NothingFound;

    [Test]
    procedure Test_RunningExePaths_PathRefused_GivesTheName;

    { ProcessStartTime tests }
    [Test]
    procedure Test_ProcessStartTime_IsTheLocalTimeOfTheStart;

    [Test]
    procedure Test_ProcessStartTime_EndedProcess_ReturnsFalse;

    [Test]
    procedure Test_ProcessStartTime_NoProcess_ReturnsFalse;

    [Test]
    procedure Test_ProcessQueries_LeakNoHandle;
  end;
{$ENDIF}

implementation
{$IFDEF MSWINDOWS}

USES
  System.DateUtils, Test.RunFolder;

CONST
  KillPrefix = 'TestLcProcessKill';


{ ProcessRunning tests }

procedure TTestProcess.Test_ProcessRunning_EmptyParam_RaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      ProcessRunning('');
    end,
    Exception);
end;


procedure TTestProcess.Test_ProcessRunning_NonExistentProcess_ReturnsFalse;
begin
  { A randomly named process should not exist }
  Assert.IsFalse(ProcessRunning('ThisProcessDefinitelyDoesNotExist_12345.exe'));
end;


procedure TTestProcess.Test_ProcessRunning_ExplorerProcess_ReturnsTrue;
begin
  { explorer.exe is almost always running on Windows desktop systems }
  Assert.IsTrue(ProcessRunning('explorer.exe'),
    'explorer.exe should be running on a Windows desktop system');
end;


procedure TTestProcess.Test_ProcessRunning_CaseInsensitive;
begin
  { Test case insensitivity - explorer.exe should match regardless of case }
  Assert.IsTrue(ProcessRunning('EXPLORER.EXE'),
    'ProcessRunning should be case-insensitive');
  Assert.IsTrue(ProcessRunning('Explorer.Exe'),
    'ProcessRunning should be case-insensitive');
end;


procedure TTestProcess.Test_ProcessRunning_WithFullPath_ExtractsFilename;
begin
  { Even when passing a full path, only the filename should be matched }
  Assert.IsTrue(ProcessRunning('C:\Windows\explorer.exe'),
    'Should find explorer.exe when full path is provided');
  Assert.IsTrue(ProcessRunning('D:\FakePath\explorer.exe'),
    'Should find explorer.exe even with non-existent path prefix');
end;


procedure TTestProcess.Test_ProcessRunning_CurrentProcess_ReturnsTrue;
VAR
  CurrentExeName: string;
begin
  { The test runner process itself should be running }
  CurrentExeName:= ExtractFileName(ParamStr(0));
  Assert.IsTrue(ProcessRunning(CurrentExeName),
    'Current process should be detected as running: ' + CurrentExeName);
end;


{ KillProcess tests }

procedure TTestProcess.Test_KillProcess_EmptyParam_RaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      KillProcess('');
    end,
    Exception);
end;


procedure TTestProcess.Test_KillProcess_NonExistentProcess_ReturnsTrue;
begin
  { Killing a non-existent process should return True (nothing to kill = success) }
  Assert.IsTrue(KillProcess('ThisProcessDefinitelyDoesNotExist_12345.exe'),
    'KillProcess should return True when no matching processes exist');
end;


procedure TTestProcess.Test_KillProcess_ProtectedProcess_ReturnsFalse;
begin
  { Attempting to kill a protected system process (like csrss.exe) should fail.
    Note: This test may behave differently depending on elevation level.
    On most systems, csrss.exe cannot be terminated without special privileges. }
  if ProcessRunning('csrss.exe')
  then Assert.IsFalse(KillProcess('csrss.exe'),
         'KillProcess should fail for protected system processes (csrss.exe)')
  else Assert.Pass('csrss.exe not found - skipping protected process test');
end;


{ Dummy processes for the KillProcess tests }

{ A name no other process has }
function newDummyName: string;
VAR Guid: TGUID;
begin
  CreateGUID(Guid);
  Result:= 'LsKill_' + Copy(GUIDToString(Guid), 2, 36) + '.exe';
end;


{ Copies sort.exe to Folder under DummyName and returns the full path. A 32-bit test EXE gets the 32-bit sort.exe through file system redirection. }
function copyDummy(CONST Folder, DummyName: string): string;
VAR SysDir: array[0..MAX_PATH] of Char;
begin
  Assert.IsTrue(GetSystemDirectory(SysDir, Length(SysDir)) > 0, 'Fixture: GetSystemDirectory failed');
  Assert.IsTrue(ForceDirectories(Folder), 'Fixture: cannot create '+ Folder);
  Result:= IncludeTrailingPathDelimiter(Folder) + DummyName;
  Assert.IsTrue(CopyFile(PChar(IncludeTrailingPathDelimiter(SysDir) + 'sort.exe'), PChar(Result), TRUE), 'Fixture: cannot copy sort.exe. '+ SysErrorMessage(GetLastError));
end;


{ The pipe that feeds the dummies. sort.exe reads its standard input up to the end, and the test keeps the write end open, so a dummy waits until it is killed. }
procedure openDummyPipe(out PipeRead, PipeWrite: THandle);
VAR PipeAttr: TSecurityAttributes;
begin
  PipeAttr.nLength:= SizeOf(PipeAttr);
  PipeAttr.lpSecurityDescriptor:= NIL;
  PipeAttr.bInheritHandle:= TRUE;
  Assert.IsTrue(CreatePipe(PipeRead, PipeWrite, @PipeAttr, 0), 'Fixture: CreatePipe failed');
  Assert.IsTrue(SetHandleInformation(PipeWrite, HANDLE_FLAG_INHERIT, 0), 'Fixture: SetHandleInformation failed');
end;


{ ProcInfo must be zeroed by the caller, so endDummy can tell whether a process was started }
procedure startDummy(CONST ExePath: string; PipeRead: THandle; VAR ProcInfo: TProcessInformation);
VAR
  StartInfo: TStartupInfo;
  CmdLine: string;
begin
  StartInfo:= Default(TStartupInfo);
  StartInfo.cb:= SizeOf(StartInfo);
  StartInfo.dwFlags:= STARTF_USESTDHANDLES;
  StartInfo.hStdInput:= PipeRead;
  CmdLine:= '"' + ExePath + '"';
  UniqueString(CmdLine);   { CreateProcessW may write to the command line buffer }
  Assert.IsTrue(CreateProcess(NIL, PChar(CmdLine), NIL, NIL, TRUE, CREATE_NO_WINDOW, NIL, PChar(ExtractFilePath(ExePath)), StartInfo, ProcInfo),
                'Fixture: cannot start the dummy process. '+ SysErrorMessage(GetLastError));
  Assert.IsTrue(WaitForSingleObject(ProcInfo.hProcess, 300) = WAIT_TIMEOUT, 'Fixture: the dummy process ended by itself');
end;


function dummyRuns(CONST ProcInfo: TProcessInformation; WaitMs: Cardinal): Boolean;
begin
  Result:= WaitForSingleObject(ProcInfo.hProcess, WaitMs) = WAIT_TIMEOUT;
end;


{ Ends our own dummy only, through our own handle }
procedure endDummy(VAR ProcInfo: TProcessInformation);
begin
  if ProcInfo.hProcess = 0 then EXIT;
  if dummyRuns(ProcInfo, 0)
  then TerminateProcess(ProcInfo.hProcess, 1);
  WaitForSingleObject(ProcInfo.hProcess, 5000);
  CloseHandle(ProcInfo.hThread);
  CloseHandle(ProcInfo.hProcess);
  ProcInfo:= Default(TProcessInformation);
end;


procedure closeDummyPipe(PipeRead, PipeWrite: THandle);
begin
  if PipeWrite <> 0 then CloseHandle(PipeWrite);
  if PipeRead  <> 0 then CloseHandle(PipeRead);
end;


{ Given a full path, KillProcess must still find the process: Process32First/Next give the file name only }
procedure TTestProcess.Test_KillProcess_FullPath_KillsTheProcess;
VAR
  Folder, ExePath: string;
  PipeRead, PipeWrite: THandle;
  ProcInfo: TProcessInformation;
begin
  PipeRead := 0;
  PipeWrite:= 0;
  ProcInfo := Default(TProcessInformation);
  Folder:= NewRunFolder(KillPrefix);
  TRY
    ExePath:= copyDummy(Folder, newDummyName);
    openDummyPipe(PipeRead, PipeWrite);
    startDummy(ExePath, PipeRead, ProcInfo);

    Assert.IsTrue(KillProcess(ExePath), 'KillProcess should report success');
    Assert.IsFalse(dummyRuns(ProcInfo, 5000), 'KillProcess, given a full path, must end the process');
  FINALLY
    endDummy(ProcInfo);
    closeDummyPipe(PipeRead, PipeWrite);
    DeleteRunFolder(Folder, KillPrefix);
  END;
end;


{ Two copies of the same EXE in two folders. A full path names one EXE, so the copy in the other folder must survive. }
procedure TTestProcess.Test_KillProcess_FullPath_SparesSameNameInOtherFolder;
VAR
  Folder, DummyName, PathA, PathB: string;
  PipeRead, PipeWrite: THandle;
  ProcA, ProcB: TProcessInformation;
begin
  PipeRead := 0;
  PipeWrite:= 0;
  ProcA:= Default(TProcessInformation);
  ProcB:= Default(TProcessInformation);
  Folder:= NewRunFolder(KillPrefix);
  TRY
    DummyName:= newDummyName;
    PathA:= copyDummy(Folder + 'A', DummyName);
    PathB:= copyDummy(Folder + 'B', DummyName);
    openDummyPipe(PipeRead, PipeWrite);
    startDummy(PathA, PipeRead, ProcA);
    startDummy(PathB, PipeRead, ProcB);

    Assert.IsTrue(KillProcess(PathA), 'KillProcess should report success');
    Assert.IsFalse(dummyRuns(ProcA, 5000), 'The process started from the given path must end');
    Assert.IsTrue (dummyRuns(ProcB, 300), 'The process of the same name in another folder must still run');
  FINALLY
    endDummy(ProcA);
    endDummy(ProcB);
    closeDummyPipe(PipeRead, PipeWrite);
    DeleteRunFolder(Folder, KillPrefix);
  END;
end;


{ A bare file name, without a path, still matches every process of that name }
procedure TTestProcess.Test_KillProcess_BareName_KillsAllOfThatName;
VAR
  Folder, DummyName: string;
  PipeRead, PipeWrite: THandle;
  ProcA, ProcB: TProcessInformation;
begin
  PipeRead := 0;
  PipeWrite:= 0;
  ProcA:= Default(TProcessInformation);
  ProcB:= Default(TProcessInformation);
  Folder:= NewRunFolder(KillPrefix);
  TRY
    DummyName:= newDummyName;
    openDummyPipe(PipeRead, PipeWrite);
    startDummy(copyDummy(Folder + 'A', DummyName), PipeRead, ProcA);
    startDummy(copyDummy(Folder + 'B', DummyName), PipeRead, ProcB);

    Assert.IsTrue(KillProcess(DummyName), 'KillProcess should report success');
    Assert.IsFalse(dummyRuns(ProcA, 5000), 'The first process of that name must end');
    Assert.IsFalse(dummyRuns(ProcB, 5000), 'The second process of that name must end');
  FINALLY
    endDummy(ProcA);
    endDummy(ProcB);
    closeDummyPipe(PipeRead, PipeWrite);
    DeleteRunFolder(Folder, KillPrefix);
  END;
end;


{ ProcessExePath tests }

procedure TTestProcess.Test_ProcessExePath_OwnProcess;
begin
  Assert.AreEqual(LowerCase(ParamStr(0)), LowerCase(ProcessExePath(GetCurrentProcessId)));
end;


procedure TTestProcess.Test_ProcessExePath_AnotherProcess;
VAR
  Folder, ExePath: string;
  PipeRead, PipeWrite: THandle;
  ProcInfo: TProcessInformation;
begin
  PipeRead := 0;
  PipeWrite:= 0;
  ProcInfo := Default(TProcessInformation);
  Folder:= NewRunFolder(KillPrefix);
  TRY
    ExePath:= copyDummy(Folder, newDummyName);
    openDummyPipe(PipeRead, PipeWrite);
    startDummy(ExePath, PipeRead, ProcInfo);
    Assert.AreEqual(LowerCase(ExePath), LowerCase(ProcessExePath(ProcInfo.dwProcessId)));
  FINALLY
    endDummy(ProcInfo);
    closeDummyPipe(PipeRead, PipeWrite);
    DeleteRunFolder(Folder, KillPrefix);
  END;
end;


{ 0 = the idle process of Windows, which nobody can open }
procedure TTestProcess.Test_ProcessExePath_NoProcess_IsEmpty;
begin
  Assert.AreEqual('', ProcessExePath(0), 'process 0');
  Assert.AreEqual('', ProcessExePath($FFFFFFF0), 'no process has this ID');
end;


{ The test holds a handle of the dummy, so Windows still opens the process after its end }
procedure TTestProcess.Test_ProcessExePath_EndedProcess_IsEmpty;
VAR
  Folder: string;
  PipeRead, PipeWrite, Probe: THandle;
  ProcInfo: TProcessInformation;
begin
  PipeRead := 0;
  PipeWrite:= 0;
  ProcInfo := Default(TProcessInformation);
  Folder:= NewRunFolder(KillPrefix);
  TRY
    openDummyPipe(PipeRead, PipeWrite);
    startDummy(copyDummy(Folder, newDummyName), PipeRead, ProcInfo);
    TerminateProcess(ProcInfo.hProcess, 1);
    Assert.IsFalse(dummyRuns(ProcInfo, 5000), 'Fixture: the dummy still runs');
    Probe:= OpenProcess(SYNCHRONIZE, FALSE, ProcInfo.dwProcessId);
    Assert.IsTrue(Probe <> 0, 'Fixture: the ended process can still be opened');
    CloseHandle(Probe);

    Assert.AreEqual('', ProcessExePath(ProcInfo.dwProcessId));
  FINALLY
    endDummy(ProcInfo);
    closeDummyPipe(PipeRead, PipeWrite);
    DeleteRunFolder(Folder, KillPrefix);
  END;
end;


{ RunningExePaths tests }

function countOf(CONST Path: string; CONST Paths: TArray<string>): Integer;
VAR s: string;
begin
  Result:= 0;
  for s in Paths do
    if SameText(s, Path)
    then Inc(Result);
end;


procedure TTestProcess.Test_RunningExePaths_EachProcessOfThatName;
VAR
  Folder, DummyName, PathA, PathB: string;
  PipeRead, PipeWrite: THandle;
  ProcA, ProcB: TProcessInformation;
  Found: TArray<string>;
begin
  PipeRead := 0;
  PipeWrite:= 0;
  ProcA:= Default(TProcessInformation);
  ProcB:= Default(TProcessInformation);
  Folder:= NewRunFolder(KillPrefix);
  TRY
    DummyName:= newDummyName;
    PathA:= copyDummy(IncludeTrailingPathDelimiter(Folder) + 'A', DummyName);
    PathB:= copyDummy(IncludeTrailingPathDelimiter(Folder) + 'B', DummyName);
    openDummyPipe(PipeRead, PipeWrite);
    startDummy(PathA, PipeRead, ProcA);
    startDummy(PathB, PipeRead, ProcB);

    Found:= RunningExePaths(UpperCase(DummyName));
    Assert.AreEqual<Integer>(2, Length(Found), 'the two dummies and nothing else');
    Assert.AreEqual(1, countOf(PathA, Found), 'A');
    Assert.AreEqual(1, countOf(PathB, Found), 'B');
    Assert.AreEqual<Integer>(2, Length(RunningExePaths('D:\Any folder\' + DummyName)), 'a folder in the name does not count');
  FINALLY
    endDummy(ProcA);
    endDummy(ProcB);
    closeDummyPipe(PipeRead, PipeWrite);
    DeleteRunFolder(Folder, KillPrefix);
  END;
end;


procedure TTestProcess.Test_RunningExePaths_NothingFound;
begin
  Assert.AreEqual<Integer>(0, Length(RunningExePaths(newDummyName)), 'no process has this name');
  Assert.AreEqual<Integer>(0, Length(RunningExePaths('')), 'no name');
end;


{ Windows lists the idle process, ID 0, under this name, and nobody can open it }
procedure TTestProcess.Test_RunningExePaths_PathRefused_GivesTheName;
CONST IDLE = '[System Process]';
VAR Found: TArray<string>;
begin
  Found:= RunningExePaths(IDLE);
  Assert.AreEqual<Integer>(1, Length(Found));
  Assert.AreEqual(IDLE, Found[0]);
end;


{ ProcessStartTime tests }

{ On a PC whose clock runs on UTC this test cannot see a missing conversion to local time }
procedure TTestProcess.Test_ProcessStartTime_IsTheLocalTimeOfTheStart;
VAR
  Folder: string;
  PipeRead, PipeWrite: THandle;
  ProcInfo: TProcessInformation;
  Before, After, StartedAt: TDateTime;
begin
  PipeRead := 0;
  PipeWrite:= 0;
  ProcInfo := Default(TProcessInformation);
  Folder:= NewRunFolder(KillPrefix);
  TRY
    openDummyPipe(PipeRead, PipeWrite);
    Before:= IncMilliSecond(Now, -50);                 { The clock of Now goes in steps of about 16 ms }
    startDummy(copyDummy(Folder, newDummyName), PipeRead, ProcInfo);
    After:= IncMilliSecond(Now, 50);
    Assert.IsTrue(ProcessStartTime(ProcInfo.dwProcessId, StartedAt));
    Assert.IsTrue((StartedAt >= Before) AND (StartedAt <= After), DateTimeToStr(StartedAt) + ' is not between ' + DateTimeToStr(Before) + ' and ' + DateTimeToStr(After));
  FINALLY
    endDummy(ProcInfo);
    closeDummyPipe(PipeRead, PipeWrite);
    DeleteRunFolder(Folder, KillPrefix);
  END;
end;


{ The test holds a handle of the dummy, so Windows still opens the process after its end }
procedure TTestProcess.Test_ProcessStartTime_EndedProcess_ReturnsFalse;
VAR
  Folder: string;
  PipeRead, PipeWrite, Probe: THandle;
  ProcInfo: TProcessInformation;
  StartedAt: TDateTime;
begin
  PipeRead := 0;
  PipeWrite:= 0;
  ProcInfo := Default(TProcessInformation);
  Folder:= NewRunFolder(KillPrefix);
  TRY
    openDummyPipe(PipeRead, PipeWrite);
    startDummy(copyDummy(Folder, newDummyName), PipeRead, ProcInfo);
    TerminateProcess(ProcInfo.hProcess, 1);
    Assert.IsFalse(dummyRuns(ProcInfo, 5000), 'Fixture: the dummy still runs');
    Probe:= OpenProcess(SYNCHRONIZE, FALSE, ProcInfo.dwProcessId);
    Assert.IsTrue(Probe <> 0, 'Fixture: the ended process can still be opened');
    CloseHandle(Probe);

    StartedAt:= 1;
    Assert.IsFalse(ProcessStartTime(ProcInfo.dwProcessId, StartedAt));
    Assert.IsTrue(StartedAt = 0, 'no time');
  FINALLY
    endDummy(ProcInfo);
    closeDummyPipe(PipeRead, PipeWrite);
    DeleteRunFolder(Folder, KillPrefix);
  END;
end;


procedure TTestProcess.Test_ProcessStartTime_NoProcess_ReturnsFalse;
VAR StartedAt: TDateTime;
begin
  StartedAt:= 1;
  Assert.IsFalse(ProcessStartTime(0, StartedAt), 'process 0');
  Assert.IsTrue(StartedAt = 0, 'no time');
  Assert.IsFalse(ProcessStartTime($FFFFFFF0, StartedAt), 'no process has this ID');
end;


procedure TTestProcess.Test_ProcessQueries_LeakNoHandle;
CONST ROUNDS = 20;
VAR
  Before, After: DWORD;
  StartedAt: TDateTime;
  i: Integer;
begin
  RunningExePaths('explorer.exe');
  Assert.IsTrue(GetProcessHandleCount(GetCurrentProcess, Before));
  for i:= 1 to ROUNDS do
   begin
    ProcessExePath(GetCurrentProcessId);
    ProcessStartTime(GetCurrentProcessId, StartedAt);
    RunningExePaths('no such program.exe');
   end;
  Assert.IsTrue(GetProcessHandleCount(GetCurrentProcess, After));
  Assert.IsTrue(Integer(After) - Integer(Before) < ROUNDS div 2, IntToStr(Integer(After) - Integer(Before)) + ' handles more after ' + IntToStr(ROUNDS) + ' rounds');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestProcess);
{$ENDIF}

end.
