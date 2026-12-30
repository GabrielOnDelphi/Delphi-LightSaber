UNIT Test.LightCore.Win.RunProgram;

{=============================================================================================================
   Unit tests for LightCore.Win.RunProgram.pas
   The program that is started is this test EXE itself (Test.ChildProgram.pas), or cmd.exe and whoami.exe of Windows. None shows a window.
=============================================================================================================}

INTERFACE
{$IFDEF MSWINDOWS}

USES
  Winapi.Windows, System.SysUtils, System.Classes, System.IOUtils,
  DUnitX.TestFramework, Test.RunFolder, Test.ChildProgram,
  LightCore.Win.RunProgram, LightCore.Win.EnvironmentVar;

TYPE
  ECancelTest = class(Exception);

  [TestFixture]
  TTestRunProgram = class
  private
    FFolder: string;          { Ends with a backslash }
    function  runSelf(CONST Job: string; TimeoutMs: Cardinal= 20000): TRunResult;
    function  startReport(CONST WorkFolder, Environment: string; Flags: Cardinal; WindowState: Integer): TArray<string>;
  public
    [Setup]    procedure Setup;
    [TearDown] procedure TearDown;

    { RunAndCapture }
    [Test] procedure TestRun_ReadsTheOutput;
    [Test] procedure TestRun_ReadsTheErrorOutput;
    [Test] procedure TestRun_GivesTheExitCode;
    [Test] procedure TestRun_OutputIsUtf8_BytesAreAsWritten;
    [Test] procedure TestRun_OtherCodePage_BytesAreAsWritten;
    [Test] procedure TestRun_LongOutput_IsComplete;
    [Test] procedure TestRun_InputIsEmpty;
    [Test] procedure TestRun_HasNoPartInOurConsole;
    [Test] procedure TestRun_WindowIsHidden;
    [Test] procedure TestRun_Timeout_EndsTheChild;
    [Test] procedure TestRun_Timeout_EndsTheWholeTree;
    [Test] procedure TestRun_Timeout_AlsoWhenTheChildWritesWithoutAPause;
    [Test] procedure TestRun_Cancel_EndsTheChild;
    [Test] procedure TestRun_ExceptionInCancelled_EndsTheChild;
    [Test] procedure TestRun_KilledCaller_EndsTheChild;
    [Test] procedure TestRun_NormalEnd_LeavesWhatTheChildStarted;
    [Test] procedure TestRun_WorkFolder;
    [Test] procedure TestRun_WorkFolder_RootOfADrive;
    [Test] procedure TestRun_Environment_GivenOrInherited;
    [Test] procedure TestRun_MissingExe;
    [Test] procedure TestRun_NoProgram_SaysWhy;
    [Test] procedure TestRun_ExeWithoutFolder;
    [Test] procedure TestRun_SpaceInTheExePath;
    [Test] procedure TestRun_StartsTheFileItChecked;
    [Test] procedure TestRun_LeaksNoHandle;

    { StartCmdLine }
    [Test] procedure TestStart_FolderAndEnvironmentAndFlags;
    [Test] procedure TestStart_NothingGiven_IsInherited;
    [Test]
    [TestCase('Hidden'   , '0')]        { SW_HIDE }
    [TestCase('Minimized', '7')]        { SW_SHOWMINNOACTIVE }
    procedure TestStart_WindowState(WindowState: Integer);
    [Test] procedure TestStart_DoesNotWait;
    [Test] procedure TestStart_NoProgram_IsFalse;
    [Test] procedure TestStart_LiteralCmdLine;
    [Test] procedure TestStart_LeaksNoHandle;
  end;

{$ENDIF}


IMPLEMENTATION
{$IFDEF MSWINDOWS}

CONST
  RunPrefix = 'RunProgram';
  HANDLE_ROUNDS = 10;
  START_MS = 10000;           { How long a child may need to start on a busy PC }


procedure TTestRunProgram.Setup;
begin
  FFolder:= IncludeTrailingPathDelimiter(NewRunFolder(RunPrefix));
end;


procedure TTestRunProgram.TearDown;
begin
  DeleteRunFolder(FFolder, RunPrefix);
end;


function TTestRunProgram.runSelf(CONST Job: string; TimeoutMs: Cardinal= 20000): TRunResult;
begin
  Result:= RunAndCapture(ParamStr(0), ChildArgs(Job), '', TimeoutMs);
  Assert.IsTrue(Result.Started, Result.Error);
end;


function cmdExe: string;
begin
  Result:= System.SysUtils.GetEnvironmentVariable('ComSpec');
end;


function handleCount: Integer;
VAR Count: DWORD;
begin
  Assert.IsTrue(GetProcessHandleCount(GetCurrentProcess, Count));
  Result:= Count;
end;


{ An empty value removes the variable }
procedure setVariable(CONST Name, Value: string);
begin
  if Value = ''
  then SetEnvironmentVariable(PChar(Name), NIL)
  else SetEnvironmentVariable(PChar(Name), PChar(Value));
end;


{--------------------------------------------------------------------------------------------------
   RunAndCapture
--------------------------------------------------------------------------------------------------}
procedure TTestRunProgram.TestRun_ReadsTheOutput;
VAR Run: TRunResult;
begin
  Run:= runSelf('echo "two words"');
  Assert.AreEqual('two words'#13#10, Run.Output);
  Assert.AreEqual<Cardinal>(0, Run.ExitCode);
  Assert.IsFalse(Run.TimedOut, 'TimedOut');
  Assert.IsFalse(Run.Cancelled, 'Cancelled');
  Assert.AreEqual('', Run.Error);
end;


procedure TTestRunProgram.TestRun_ReadsTheErrorOutput;
begin
  Assert.AreEqual('fault'#13#10, runSelf('stderr fault').Output);
end;


procedure TTestRunProgram.TestRun_GivesTheExitCode;
begin
  Assert.AreEqual<Cardinal>(7, runSelf('exit 7').ExitCode);
end;


{ $C3 $BC = u with two dots in UTF-8 }
procedure TTestRunProgram.TestRun_OutputIsUtf8_BytesAreAsWritten;
VAR Run: TRunResult;
begin
  Run:= runSelf('bytes 4DC3BC21');
  Assert.AreEqual('M'#$FC'!', Run.Output);
  Assert.AreEqual<TBytes>([$4D, $C3, $BC, $21], Run.Bytes);
end;


{ $81 = u with two dots in the OEM code page 850, and no valid UTF-8 }
procedure TTestRunProgram.TestRun_OtherCodePage_BytesAreAsWritten;
begin
  Assert.AreEqual<TBytes>([$4D, $81, $21], runSelf('bytes 4D8121').Bytes);
end;


{ Much more than the pipe holds, and more than one round of reading }
procedure TTestRunProgram.TestRun_LongOutput_IsComplete;
CONST COUNT = 3000000;
VAR
  Run: TRunResult;
  i, Wrong: Integer;
begin
  Run:= runSelf('fill ' + IntToStr(COUNT));
  Assert.IsFalse(Run.TimedOut);
  Assert.AreEqual<Integer>(COUNT, Length(Run.Bytes));
  Wrong:= 0;
  for i:= 0 to COUNT - 1 do
    if Run.Bytes[i] <> Ord('a') + i mod 26
    then Inc(Wrong);
  Assert.AreEqual(0, Wrong, 'bytes in the wrong place');
end;


{ ReadFile fails on a missing handle, and waits on a pipe or a console; only an input at its end gives TRUE and 0 bytes }
procedure TTestRunProgram.TestRun_InputIsEmpty;
VAR Run: TRunResult;
begin
  Run:= runSelf('input', 5000);
  Assert.IsFalse(Run.TimedOut, 'it waits for input');
  Assert.AreEqual('read=True bytes=0', Trim(Run.Output));
end;


{ With CREATE_NO_WINDOW the child has a console of its own without a window. Without the flag it would use ours; with CREATE_NEW_CONSOLE its console would have a window. }
procedure TTestRunProgram.TestRun_HasNoPartInOurConsole;
begin
  Assert.AreEqual('1 0', Trim(runSelf('console').Output), 'the number of processes that use the console of the child, and its window');
end;


{ For a program with a window of its own: the state that its first ShowWindow uses }
procedure TTestRunProgram.TestRun_WindowIsHidden;
VAR Report: TArray<string>;
begin
  runSelf('report "' + FFolder + 'report.txt"');
  Report:= TFile.ReadAllText(FFolder + 'report.txt').Split(['|']);
  Assert.AreEqual<Integer>(4, Length(Report), 'the parts of the report');
  Assert.AreEqual('0', Report[2], 'SW_HIDE');
end;


procedure TTestRunProgram.TestRun_Timeout_EndsTheChild;
VAR
  Run: TRunResult;
  Name: string;
  Seen: Boolean;
begin
  Seen:= FALSE;
  Name:= NewChildName;
  Run:= RunAndCapture(ParamStr(0), ChildArgs('wait ' + Name + ' 15000'), '', 2500, '',
    function: Boolean
    begin
      Seen:= Seen OR ChildRuns(Name);
      Result:= FALSE;
    end);
  Assert.IsTrue(Seen, 'the child ran');
  Assert.IsTrue(Run.TimedOut, 'TimedOut');
  Assert.IsFalse(Run.Cancelled, 'Cancelled');
  Assert.AreEqual('timed out after 2500 ms', Run.Error);
  Assert.AreEqual<Cardinal>(1, Run.ExitCode, 'a child that still runs gives 259 (STILL_ACTIVE)');
  Assert.IsFalse(ChildRuns(Name), 'the child still runs');
  Assert.IsTrue((Run.DurationMs >= 2500) AND (Run.DurationMs < 8000), 'it took ' + IntToStr(Run.DurationMs) + ' ms');
end;


{ cmd.exe starts the child, as a .cmd file starts the real program }
procedure TTestRunProgram.TestRun_Timeout_EndsTheWholeTree;
VAR
  Run: TRunResult;
  Name: string;
  Seen: Boolean;
begin
  Seen:= FALSE;
  Name:= NewChildName;
  Run:= RunAndCapture(cmdExe, '/d /s /c ""' + ParamStr(0) + '" ' + ChildArgs('wait ' + Name + ' 15000') + '"', '', 2500, '',
    function: Boolean
    begin
      Seen:= Seen OR ChildRuns(Name);
      Result:= FALSE;
    end);
  Assert.IsTrue(Seen, 'the grandchild ran: ' + Run.Output + Run.Error);
  Assert.IsTrue(Run.TimedOut, 'TimedOut');
  Assert.IsTrue(WaitForChild(Name, FALSE, 1000), 'the grandchild still runs');
end;


{ The child writes for 6 s and ends by itself then }
procedure TTestRunProgram.TestRun_Timeout_AlsoWhenTheChildWritesWithoutAPause;
VAR Run: TRunResult;
begin
  Run:= runSelf('flood 6000', 1500);
  Assert.IsTrue(Length(Run.Bytes) > 0, 'it wrote something');
  Assert.IsTrue(Run.TimedOut, 'TimedOut');
  Assert.IsTrue(Run.DurationMs < 4500, 'it took ' + IntToStr(Run.DurationMs) + ' ms');
end;


procedure TTestRunProgram.TestRun_Cancel_EndsTheChild;
VAR
  Run: TRunResult;
  Name: string;
begin
  Name:= NewChildName;
  Run:= RunAndCapture(ParamStr(0), ChildArgs('wait ' + Name + ' 15000'), '', 14000, '',
    function: Boolean
    begin
      Result:= ChildRuns(Name);
    end);
  Assert.IsTrue(Run.Cancelled, 'Cancelled');
  Assert.IsFalse(Run.TimedOut, 'TimedOut');
  Assert.AreEqual('cancelled', Run.Error);
  Assert.AreEqual<Cardinal>(1, Run.ExitCode);
  Assert.IsFalse(ChildRuns(Name), 'the child still runs');
end;


procedure TTestRunProgram.TestRun_ExceptionInCancelled_EndsTheChild;
VAR Name: string;
begin
  Name:= NewChildName;
  Assert.WillRaise(
    procedure
    begin
      RunAndCapture(ParamStr(0), ChildArgs('wait ' + Name + ' 15000'), '', 14000, '',
        function: Boolean
        begin
          if ChildRuns(Name)
          then raise ECancelTest.Create('stop');
          Result:= FALSE;
        end);
    end,
    ECancelTest);
  Assert.IsTrue(WaitForChild(Name, FALSE, 3000), 'the child still runs');
end;


{ This EXE as a second program waits for its child with RunAndCapture. It is killed, so nothing of its own code runs any more. }
procedure TTestRunProgram.TestRun_KilledCaller_EndsTheChild;
VAR
  Startup: TStartupInfo;
  Info: TProcessInformation;
  CmdLine, Name: string;
begin
  Name:= NewChildName;
  Startup:= Default(TStartupInfo);
  Startup.cb:= SizeOf(Startup);
  CmdLine:= '"' + ParamStr(0) + '" ' + ChildArgs('capture ' + Name);
  UniqueString(CmdLine);
  Assert.IsTrue(CreateProcess(NIL, PChar(CmdLine), NIL, NIL, FALSE, CREATE_NO_WINDOW, NIL, NIL, Startup, Info), 'the second program did not start');
  TRY
    Assert.IsTrue(WaitForChild(Name, TRUE, START_MS), 'the child of the second program runs');
    Assert.IsTrue(TerminateProcess(Info.hProcess, 1));
    Assert.IsTrue(WaitForChild(Name, FALSE, 3000), 'the child still runs 3 s after its caller was killed');
  FINALLY
    TerminateProcess(Info.hProcess, 1);
    CloseHandle(Info.hThread);
    CloseHandle(Info.hProcess);
  END;
end;


{ A program may start another one that goes on after it, such as its updater }
procedure TTestRunProgram.TestRun_NormalEnd_LeavesWhatTheChildStarted;
VAR
  Run: TRunResult;
  Name: string;
begin
  Name:= NewChildName;
  Run:= RunAndCapture(cmdExe, '/d /s /c "start "" /b "' + ParamStr(0) + '" ' + ChildArgs('wait ' + Name + ' 4000') + '"', '', 3500);
  Assert.IsFalse(Run.TimedOut, 'cmd.exe ended by itself');
  Assert.IsTrue(WaitForChild(Name, TRUE, 3000), 'the program that the child started was ended');
  Sleep(300);                                           { Time for a late end of the job }
  Assert.IsTrue(ChildRuns(Name), 'the program that the child started was ended a moment later');
  Assert.IsTrue(WaitForChild(Name, FALSE, START_MS), 'it ends by itself');
end;


procedure TTestRunProgram.TestRun_WorkFolder;
begin
  Assert.AreEqual(ExcludeTrailingPathDelimiter(FFolder), Trim(RunAndCapture(cmdExe, '/d /c cd', '', 20000, FFolder).Output), 'given');
  Assert.AreEqual(LowerCase(ExtractFileDir(cmdExe)), LowerCase(Trim(RunAndCapture(cmdExe, '/d /c cd', '', 20000).Output)), 'the folder of the EXE');
end;


{ The current folder lies on the same drive, because "C:" without a backslash would mean that folder }
procedure TTestRunProgram.TestRun_WorkFolder_RootOfADrive;
VAR Root, OldDir, Output: string;
begin
  Root:= IncludeTrailingPathDelimiter(ExtractFileDrive(FFolder));
  OldDir:= GetCurrentDir;
  TRY
    Assert.IsTrue(SetCurrentDir(FFolder), 'Fixture: cannot enter the folder');
    Output:= RunAndCapture(cmdExe, '/d /c cd', '', 20000, Root).Output;
  FINALLY
    SetCurrentDir(OldDir);
  END;
  Assert.AreEqual(Root, Trim(Output));
end;


procedure TTestRunProgram.TestRun_Environment_GivenOrInherited;
CONST
  OURS  = 'LIGHTSABER_TEST_OURS';
  GIVEN = 'LIGHTSABER_TEST_GIVEN';
VAR Block: string;
begin
  TRY
    setVariable(GIVEN, 'g');
    Block:= EnvironmentBlock;
    setVariable(GIVEN, '');
    setVariable(OURS, 'o');
    Assert.AreEqual(GIVEN + '=[]'#13#10 + OURS + '=[o]', Trim(runSelf('env ' + GIVEN + ' ' + OURS).Output), 'inherited');
    Assert.AreEqual(GIVEN + '=[g]'#13#10 + OURS + '=[]', Trim(RunAndCapture(ParamStr(0), ChildArgs('env ' + GIVEN + ' ' + OURS), Block, 20000).Output), 'given');
  FINALLY
    setVariable(GIVEN, '');
    setVariable(OURS, '');
  END;
end;


procedure TTestRunProgram.TestRun_MissingExe;
VAR Run: TRunResult;
begin
  Run:= RunAndCapture(FFolder + 'no such.exe', '', '', 1000);
  Assert.IsFalse(Run.Started);
  Assert.AreEqual('file not found: ' + FFolder + 'no such.exe', Run.Error);
end;


{ An empty file with the name of a program. With any text in it, 64-bit Windows gives another error, 216. }
procedure TTestRunProgram.TestRun_NoProgram_SaysWhy;
VAR Run: TRunResult;
begin
  TFile.WriteAllBytes(FFolder + 'empty.exe', NIL);
  Run:= RunAndCapture(FFolder + 'empty.exe', '', '', 1000);
  Assert.IsFalse(Run.Started);
  Assert.AreEqual('CreateProcess failed: ' + SysErrorMessage(ERROR_BAD_EXE_FORMAT), Run.Error);
end;


{ CreateProcessW refuses an empty text as the folder of the child (ERROR_INVALID_NAME, 123) }
procedure TTestRunProgram.TestRun_ExeWithoutFolder;
VAR
  Run: TRunResult;
  OldDir: string;
begin
  OldDir:= GetCurrentDir;
  TRY
    Assert.IsTrue(SetCurrentDir(ExtractFileDir(ParamStr(0))), 'cannot enter the folder of the test EXE');
    Run:= RunAndCapture(ExtractFileName(ParamStr(0)), ChildArgs('echo yes'), '', 20000);
  FINALLY
    SetCurrentDir(OldDir);
  END;
  Assert.AreEqual('yes', Trim(Run.Output), Run.Error);
end;


{ Without quotes around the path, CreateProcessW would first start "two.exe", here a copy of whoami.exe, which prints the user }
procedure TTestRunProgram.TestRun_SpaceInTheExePath;
VAR
  Run: TRunResult;
  Exe: string;
begin
  Exe:= FFolder + 'two words\copy of cmd.exe';
  Assert.IsTrue(ForceDirectories(ExtractFileDir(Exe)));
  Assert.IsTrue(CopyFile(PChar(cmdExe), PChar(Exe), TRUE), 'cannot copy cmd.exe');
  Assert.IsTrue(CopyFile(PChar(System.SysUtils.GetEnvironmentVariable('SystemRoot') + '\System32\whoami.exe'), PChar(FFolder + 'two.exe'), TRUE), 'cannot copy whoami.exe');
  Run:= RunAndCapture(Exe, '/d /c echo yes', '', 20000);
  Assert.AreEqual('yes', Trim(Run.Output), Run.Error);
end;


{ Two programs with one name: this test EXE in its own folder, and a copy of whoami.exe of Windows, renamed, in the current folder.
  FileExists checks the one in the current folder. CreateProcessW, given the bare name, looks in the folder of the calling program first
  (https://learn.microsoft.com/en-us/windows/win32/api/processthreadsapi/nf-processthreadsapi-createprocessw, lpCommandLine), so it would start this test EXE. }
procedure TTestRunProgram.TestRun_StartsTheFileItChecked;
VAR
  Run: TRunResult;
  OldDir, OtherExe: string;
begin
  OtherExe:= FFolder + ExtractFileName(ParamStr(0));
  Assert.IsTrue(CopyFile(PChar(System.SysUtils.GetEnvironmentVariable('SystemRoot') + '\System32\whoami.exe'), PChar(OtherExe), TRUE), 'cannot copy whoami.exe');
  OldDir:= GetCurrentDir;
  TRY
    Assert.IsTrue(SetCurrentDir(ExtractFileDir(OtherExe)), 'cannot enter the folder of the copy');
    Run:= RunAndCapture(ExtractFileName(OtherExe), ChildArgs('exit 7'), '', 20000);
  FINALLY
    SetCurrentDir(OldDir);
  END;
  Assert.IsTrue(Run.Started, Run.Error);
  Assert.AreEqual<Cardinal>(1, Run.ExitCode, 'whoami refuses the unknown switch with exit code 1; the test EXE would give 7');
end;


procedure TTestRunProgram.TestRun_LeaksNoHandle;
VAR Before, i: Integer;
begin
  Assert.IsTrue(RunAndCapture(cmdExe, '/d /c exit', '', 20000).Started, 'the first run');       { The first call may open something that stays open }
  Before:= handleCount;
  for i:= 1 to HANDLE_ROUNDS do
    Assert.IsTrue(RunAndCapture(cmdExe, '/d /c exit', '', 20000).Started, 'it started');
  Assert.IsTrue(handleCount - Before < HANDLE_ROUNDS div 2, IntToStr(handleCount - Before) + ' handles more after ' + IntToStr(HANDLE_ROUNDS) + ' runs');
end;


{--------------------------------------------------------------------------------------------------
   StartCmdLine
--------------------------------------------------------------------------------------------------}

{ Folder, variable, window state and priority, as the child saw them }
function TTestRunProgram.startReport(CONST WorkFolder, Environment: string; Flags: Cardinal; WindowState: Integer): TArray<string>;
VAR
  FileName: string;
  Start: UInt64;
begin
  FileName:= FFolder + 'report.txt';
  Assert.IsTrue(StartCmdLine('"' + ParamStr(0) + '" ' + ChildArgs('report "' + FileName + '"'), WorkFolder, Environment, Flags, WindowState), 'it started');
  Start:= GetTickCount64;
  while NOT FileExists(FileName) AND (GetTickCount64 - Start < START_MS) do
    Sleep(20);
  Assert.IsTrue(FileExists(FileName), 'the child wrote no report');
  Result:= TFile.ReadAllText(FileName).Split(['|']);
  Assert.AreEqual<Integer>(4, Length(Result), 'the parts of the report');
end;


procedure TTestRunProgram.TestStart_FolderAndEnvironmentAndFlags;
VAR
  Block: string;
  Report: TArray<string>;
begin
  setVariable(REPORT_VARIABLE, 'g'#$141);               { Lost when Windows reads the block as ANSI }
  TRY
    Block:= EnvironmentBlock;
  FINALLY
    setVariable(REPORT_VARIABLE, '');
  END;
  Report:= startReport(ExcludeTrailingPathDelimiter(FFolder), Block, CREATE_NO_WINDOW OR BELOW_NORMAL_PRIORITY_CLASS, WINDOW_AS_USUAL);
  Assert.AreEqual(ExcludeTrailingPathDelimiter(FFolder), Report[0], 'the folder');
  Assert.AreEqual('g'#$141, Report[1], 'the variable');
  Assert.AreEqual(IntToStr(BELOW_NORMAL_PRIORITY_CLASS), Report[3], 'the flags');
end;


{ The current folder is not the folder of the EXE here, so a child that got the folder of its EXE is seen }
procedure TTestRunProgram.TestStart_NothingGiven_IsInherited;
VAR
  OldDir: string;
  Report: TArray<string>;
begin
  OldDir:= GetCurrentDir;
  setVariable(REPORT_VARIABLE, 'ours');
  TRY
    Assert.IsTrue(SetCurrentDir(FFolder), 'Fixture: cannot enter the folder');
    Report:= startReport('', '', CREATE_NO_WINDOW, WINDOW_AS_USUAL);
  FINALLY
    SetCurrentDir(OldDir);
    setVariable(REPORT_VARIABLE, '');
  END;
  Assert.AreEqual(ExcludeTrailingPathDelimiter(FFolder), Report[0], 'the folder');
  Assert.AreEqual('ours', Report[1], 'the variable');
  Assert.AreEqual('as usual', Report[2], 'the window');
end;


procedure TTestRunProgram.TestStart_WindowState(WindowState: Integer);
begin
  Assert.AreEqual(IntToStr(WindowState), startReport('', '', CREATE_NO_WINDOW, WindowState)[2]);
end;


procedure TTestRunProgram.TestStart_DoesNotWait;
VAR Name: string;
begin
  Name:= NewChildName;
  Assert.IsTrue(StartCmdLine('"' + ParamStr(0) + '" ' + ChildArgs('wait ' + Name + ' 2000'), '', '', CREATE_NO_WINDOW));
  Assert.IsTrue(WaitForChild(Name, TRUE, START_MS), 'the child runs, and we go on');
  Assert.IsTrue(WaitForChild(Name, FALSE, START_MS), 'it ends by itself');
end;


procedure TTestRunProgram.TestStart_NoProgram_IsFalse;
begin
  Assert.IsFalse(StartCmdLine('"' + FFolder + 'no such.exe"', '', '', CREATE_NO_WINDOW));
end;


{ The text of a literal lies in read-only memory, and CreateProcessW may write into the command line }
procedure TTestRunProgram.TestStart_LiteralCmdLine;
begin
  Assert.IsTrue(StartCmdLine('cmd.exe /d /c exit', '', '', CREATE_NO_WINDOW));
end;


procedure TTestRunProgram.TestStart_LeaksNoHandle;
VAR Before, i: Integer;
begin
  StartCmdLine('"' + cmdExe + '" /d /c exit', '', '', CREATE_NO_WINDOW);
  Before:= handleCount;
  for i:= 1 to HANDLE_ROUNDS do
    Assert.IsTrue(StartCmdLine('"' + cmdExe + '" /d /c exit', '', '', CREATE_NO_WINDOW));
  Assert.IsTrue(handleCount - Before < HANDLE_ROUNDS div 2, IntToStr(handleCount - Before) + ' handles more after ' + IntToStr(HANDLE_ROUNDS) + ' starts');
end;


INITIALIZATION
  TDUnitX.RegisterTestFixture(TTestRunProgram);
{$ENDIF}

end.
