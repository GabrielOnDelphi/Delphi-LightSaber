unit Test.LightVcl.Common.ExecuteProc;

{=============================================================================================================
   Unit tests for LightVcl.Common.ExecuteProc.pas
   Tests process execution functions using CreateProcess API.

   Note: These tests execute real processes (cmd.exe, notepad.exe).
   Some tests are designed to complete quickly to avoid long test runs.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  Winapi.Windows,
  LightVcl.Common.ExecuteProc;

type
  [TestFixture]
  TTestExecuteProc = class
  public
    { ExecuteProc tests }
    [Test]
    procedure Test_ExecuteProc_EmptyPath;

    [Test]
    procedure Test_ExecuteProc_InvalidPath;

    [Test]
    procedure Test_ExecuteProc_ValidPath;

    [Test]
    procedure Test_ExecuteProc_PathWithSpace_RunsTheNamedFile;

    [Test]
    [TestCase('Path alone',             '')]
    [TestCase('With a parameter',       ' /x')]
    [TestCase('Parameter is a program', ' C:\Other\App.exe')]
    procedure Test_ExecuteProc_MissingToolWithSpace_StartsNothing(const Params: string);

    [Test]
    procedure Test_ExecuteProc_PathWithSpaceAndParams_RunsTheNamedFile;

    [Test]
    [TestCase('Path without spaces',      '%SYS%\cmd.exe /c exit')]
    [TestCase('Path without extension',   '%SYS%\cmd /c exit C:\Other\App.exe')]
    [TestCase('Path already in quotes',   '"%SYS%\cmd.exe" /c exit')]
    [TestCase('Name found by Windows',    'cmd /c exit C:\Other\App.exe')]
    procedure Test_ExecuteProc_CommandLine_StillRuns(const CmdLine: string);

    { ExecuteAndWait tests }
    [Test]
    procedure Test_ExecuteAndWait_EmptyPath;

    [Test]
    procedure Test_ExecuteAndWait_SimpleCommand;

    [Test]
    procedure Test_ExecuteAndWait_WithParams;

    [Test]
    procedure Test_ExecuteAndWait_ExitCode;

    [Test]
    procedure Test_ExecuteAndWait_TimeLimitHoldsWhileMessagesArrive;

    { ExecuteAndGetOut tests }
    [Test]
    procedure Test_ExecuteAndGetOut_EmptyCommand;

    [Test]
    procedure Test_ExecuteAndGetOut_Echo;

    [Test]
    procedure Test_ExecuteAndGetOut_Dir;

    [Test]
    procedure Test_ExecuteAndGetOut_MultiLineOutput;

    [Test]
    procedure Test_ExecuteAndGetOut_WorkingDir;

    [Test]
    procedure Test_ExecuteAndGetOut_Utf16Program;

    { ExecuteAndGetOutDyn tests }
    [Test]
    procedure Test_ExecuteAndGetOutDyn_EmptyCommand;

    [Test]
    procedure Test_ExecuteAndGetOutDyn_Echo;

    [Test]
    procedure Test_ExecuteAndGetOutDyn_CallbackReceivesOutput;
  end;

implementation

uses
  System.IOUtils,
  Test.RunFolder;

CONST
  RunPrefix = 'TestVclExecuteProc';


{ ExecuteProc tests }

procedure TTestExecuteProc.Test_ExecuteProc_EmptyPath;
begin
  { ExecuteProc raises on empty ExeFile (guard added in the 2026.01 hardening) }
  Assert.WillRaise(
    procedure
    begin
      ExecuteProc('');
    end,
    Exception);
end;


procedure TTestExecuteProc.Test_ExecuteProc_InvalidPath;
begin
  { Non-existent executable should fail }
  Assert.IsFalse(ExecuteProc('C:\NonExistent\Invalid.exe'));
end;


procedure TTestExecuteProc.Test_ExecuteProc_ValidPath;
VAR
  Success: Boolean;
begin
  { Launch a simple Windows command that exits immediately }
  Success:= ExecuteProc('cmd.exe /c exit', SW_HIDE);
  Assert.IsTrue(Success, 'Should successfully launch cmd.exe');
end;


{ For the path '...\My Tools\Tool.exe' without quotes, CreateProcess tries '...\My.exe' first.
  My.exe is a text file here, so CreateProcess fails when it picks that file, and nothing foreign can run.
  Tool.exe is a copy of hostname.exe: it prints one line into its hidden console and ends by itself. }
procedure TTestExecuteProc.Test_ExecuteProc_PathWithSpace_RunsTheNamedFile;
VAR
  RunFolder, Source, Tool: string;
  Success: Boolean;
  i: Integer;
begin
  Source:= System.SysUtils.GetEnvironmentVariable('WINDIR') + '\System32\hostname.exe';   { Qualified: Winapi.Windows also exports GetEnvironmentVariable }
  Assert.IsTrue(FileExists(Source), 'Precondition: ' + Source);

  RunFolder:= NewRunFolder(RunPrefix);
  TRY
    Tool:= RunFolder + 'My Tools\Tool.exe';
    ForceDirectories(ExtractFilePath(Tool));
    TFile.Copy(Source, Tool);
    TFile.WriteAllText(RunFolder + 'My.exe', 'This is a text file');
    Assert.IsTrue(FileExists(Tool), 'Precondition: ' + Tool);

    Success:= ExecuteProc(Tool, SW_HIDE);

    { Windows does not delete the file of a running program: wait until Tool.exe has ended, so that the run folder can be deleted }
    for i:= 1 to 100 do
      begin
        DeleteFileInFolder(Tool, RunFolder);
        if NOT FileExists(Tool) then Break;
        Sleep(50);
      end;
  FINALLY
    DeleteRunFolder(RunFolder, RunPrefix);
  END;

  Assert.IsTrue(Success, 'ExecuteProc must run the file it was given, not a file named like the part before the space');
end;


{ Windows does not delete the file of a running program: wait until the program has ended, so that the run folder can be deleted }
procedure DeleteWhenEnded(const ExeFile, RunFolder: string);
VAR i: Integer;
begin
  for i:= 1 to 100 do
    begin
      DeleteFileInFolder(ExeFile, RunFolder);
      if NOT FileExists(ExeFile) then Break;
      Sleep(50);
    end;
end;


{ '...\My Tools\Tool.exe' does not exist, but '...\My.exe' does: a copy of hostname.exe, which prints one line into its hidden console and ends by itself.
  Without quotes around the path, CreateProcess starts My.exe. }
procedure TTestExecuteProc.Test_ExecuteProc_MissingToolWithSpace_StartsNothing(const Params: string);
VAR
  RunFolder: string;
  Started: Boolean;
begin
  RunFolder:= NewRunFolder(RunPrefix);
  TRY
    TFile.Copy(System.SysUtils.GetEnvironmentVariable('WINDIR') + '\System32\hostname.exe', RunFolder + 'My.exe');
    Started:= ExecuteProc(RunFolder + 'My Tools\Tool.exe' + Params, SW_HIDE);
    DeleteWhenEnded(RunFolder + 'My.exe', RunFolder);
  FINALLY
    DeleteRunFolder(RunFolder, RunPrefix);
  END;

  Assert.IsFalse(Started, 'The tool is missing, so nothing may start');
end;


{ My.exe is a text file, so CreateProcess fails when it picks that file }
procedure TTestExecuteProc.Test_ExecuteProc_PathWithSpaceAndParams_RunsTheNamedFile;
VAR
  RunFolder, Tool: string;
  Success: Boolean;
begin
  RunFolder:= NewRunFolder(RunPrefix);
  TRY
    Tool:= RunFolder + 'My Tools\Tool.exe';
    ForceDirectories(ExtractFilePath(Tool));
    TFile.Copy(System.SysUtils.GetEnvironmentVariable('WINDIR') + '\System32\hostname.exe', Tool);
    TFile.WriteAllText(RunFolder + 'My.exe', 'This is a text file');
    Success:= ExecuteProc(Tool + ' /x', SW_HIDE);
    DeleteWhenEnded(Tool, RunFolder);
  FINALLY
    DeleteRunFolder(RunFolder, RunPrefix);
  END;

  Assert.IsTrue(Success, 'ExecuteProc must run the file it was given, not a file named like the part before the space');
end;


{ Command lines that worked before the quotes were added. In the second and fourth the only '.exe' belongs to a parameter. }
procedure TTestExecuteProc.Test_ExecuteProc_CommandLine_StillRuns(const CmdLine: string);
begin
  Assert.IsTrue(ExecuteProc(StringReplace(CmdLine, '%SYS%', System.SysUtils.GetEnvironmentVariable('WINDIR') + '\System32', []), SW_HIDE));
end;


{ ExecuteAndWait tests }

procedure TTestExecuteProc.Test_ExecuteAndWait_EmptyPath;
begin
  { ExecuteAndWait raises on empty ExeFile (guard added in the 2026.01 hardening) }
  Assert.WillRaise(
    procedure
    begin
      ExecuteAndWait('');
    end,
    Exception);
end;


procedure TTestExecuteProc.Test_ExecuteAndWait_SimpleCommand;
VAR
  ExitCode: Cardinal;
begin
  { cmd.exe /c exit returns immediately with exit code 0 }
  ExitCode:= ExecuteAndWait('cmd.exe', '/c exit', TRUE, 5000);
  Assert.AreEqual(Cardinal(0), ExitCode);
end;


procedure TTestExecuteProc.Test_ExecuteAndWait_WithParams;
VAR
  ExitCode: Cardinal;
begin
  { Test with explicit parameters }
  ExitCode:= ExecuteAndWait('cmd.exe', '/c echo test', TRUE, 5000);
  Assert.AreEqual(Cardinal(0), ExitCode);
end;


procedure TTestExecuteProc.Test_ExecuteAndWait_ExitCode;
VAR
  ExitCode: Cardinal;
begin
  { cmd.exe /c exit 42 should return exit code 42 }
  ExitCode:= ExecuteAndWait('cmd.exe', '/c exit 42', TRUE, 5000);
  Assert.AreEqual(Cardinal(42), ExitCode);
end;


{ The timer posts a WM_TIMER message to this thread every 50 ms, and each message interrupts the wait.
  The command runs about 4 seconds (ping -n 5 on the loopback address), the limit is half a second. No window is needed: the timer belongs to the thread. }
procedure TTestExecuteProc.Test_ExecuteAndWait_TimeLimitHoldsWhileMessagesArrive;
CONST
  StillActive = 259;     { STILL_ACTIVE: https://learn.microsoft.com/en-us/windows/win32/api/processthreadsapi/nf-processthreadsapi-getexitcodeprocess }
VAR
  ExitCode: Cardinal;
  TimerID: UIntPtr;
  StartTick, ElapsedMs: UInt64;
begin
  TimerID:= SetTimer(0, 0, 50, NIL);
  Assert.IsTrue(TimerID <> 0, 'Precondition: SetTimer');
  TRY
    StartTick:= GetTickCount64;
    ExitCode := ExecuteAndWait('cmd.exe', '/c ping -n 5 127.0.0.1 >nul', TRUE, 500);
    ElapsedMs:= GetTickCount64 - StartTick;
  FINALLY
    KillTimer(0, TimerID);
  END;

  Assert.IsTrue(ElapsedMs >= 450, 'The wait must last until the limit. Elapsed: ' + IntToStr(ElapsedMs) + ' ms');
  Assert.IsTrue(ElapsedMs < 2500, 'The wait must end at the limit of 500 ms, also while messages arrive. Elapsed: ' + IntToStr(ElapsedMs) + ' ms');
  Assert.AreEqual(Cardinal(StillActive), ExitCode, 'The program still runs');
end;


{ ExecuteAndGetOut tests }

procedure TTestExecuteProc.Test_ExecuteAndGetOut_EmptyCommand;
begin
  { ExecuteAndGetOut raises on empty CmdLine (guard added in the 2026.01 hardening) }
  Assert.WillRaise(
    procedure
    begin
      ExecuteAndGetOut('');
    end,
    Exception);
end;


procedure TTestExecuteProc.Test_ExecuteAndGetOut_Echo;
VAR
  Output: string;
begin
  Output:= ExecuteAndGetOut('echo Hello World');
  Assert.IsTrue(Output.Trim.Contains('Hello World'), 'Output should contain "Hello World"');
end;


procedure TTestExecuteProc.Test_ExecuteAndGetOut_Dir;
VAR
  Output: string;
begin
  { dir should produce some output }
  Output:= ExecuteAndGetOut('dir /b', 'C:\Windows');
  Assert.IsTrue(Length(Output) > 0, 'dir command should produce output');
  Assert.IsTrue(Output.Contains('System32') or Output.Contains('system32'),
    'Windows directory should contain System32');
end;


procedure TTestExecuteProc.Test_ExecuteAndGetOut_MultiLineOutput;
VAR
  Output: string;
  LineCount: Integer;
begin
  { echo with multiple lines }
  Output:= ExecuteAndGetOut('echo Line1 & echo Line2 & echo Line3');
  LineCount:= 0;
  if Output.Contains('Line1') then Inc(LineCount);
  if Output.Contains('Line2') then Inc(LineCount);
  if Output.Contains('Line3') then Inc(LineCount);
  Assert.AreEqual(3, LineCount, 'Should capture all three lines');
end;


procedure TTestExecuteProc.Test_ExecuteAndGetOut_WorkingDir;
VAR
  Output: string;
begin
  { cd should return current directory }
  Output:= ExecuteAndGetOut('cd', 'C:\Windows');
  Assert.IsTrue(Output.ToUpper.Contains('WINDOWS'), 'Working directory should be Windows');
end;


{ cmd.exe /U writes the output of its own commands to a pipe as UTF-16, without a byte order mark, as sfc.exe does }
procedure TTestExecuteProc.Test_ExecuteAndGetOut_Utf16Program;
begin
  Assert.AreEqual('Gr'#$00F6#$00DF'e'#13#10, ExecuteAndGetOut('cmd.exe /U /C echo Gr'#$00F6#$00DF'e'));
end;


{ ExecuteAndGetOutDyn tests }

procedure TTestExecuteProc.Test_ExecuteAndGetOutDyn_EmptyCommand;
begin
  { ExecuteAndGetOutDyn raises on empty CmdLine (guard added in the 2026.01 hardening) }
  Assert.WillRaise(
    procedure
    begin
      ExecuteAndGetOutDyn('', NIL, FALSE, TRUE, 100);
    end,
    Exception);
end;


procedure TTestExecuteProc.Test_ExecuteAndGetOutDyn_Echo;
VAR
  ReceivedOutput: string;
begin
  ReceivedOutput:= '';

  ExecuteAndGetOutDyn('cmd.exe /c echo TestOutput',
    procedure(Text: string)
    begin
      ReceivedOutput:= ReceivedOutput + Text;
    end,
    FALSE, TRUE, 100);

  Assert.IsTrue(ReceivedOutput.Contains('TestOutput'),
    'Callback should receive echo output');
end;


procedure TTestExecuteProc.Test_ExecuteAndGetOutDyn_CallbackReceivesOutput;
VAR
  CallbackCount: Integer;
begin
  CallbackCount:= 0;

  ExecuteAndGetOutDyn('cmd.exe /c echo Line1 & echo Line2',
    procedure(Text: string)
    begin
      Inc(CallbackCount);
    end,
    FALSE, TRUE, 100);

  Assert.IsTrue(CallbackCount >= 1, 'Callback should be called at least once');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestExecuteProc);

end.
