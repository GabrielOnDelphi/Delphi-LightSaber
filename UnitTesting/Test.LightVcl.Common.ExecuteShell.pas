unit Test.LightVcl.Common.ExecuteShell;

{=============================================================================================================
   Unit tests for LightVcl.Common.ExecuteShell.pas
   Tests ShellExecute-based process execution functions.

   Note: These tests execute real processes.
   ExecuteSendEmail is not tested, and ExecuteURL only with a text that it refuses, because they open external apps.
   Everything launched by default is hidden (cmd.exe with SW_HIDE) or is a raise-path, so
   the suite can run unattended. The one test that would open a VISIBLE window
   (Test_ExecuteExplorerSelect_ValidFile) is behind the INTERACTIVE_TESTS define.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.IOUtils,
  Winapi.Windows,
  LightVcl.Common.ExecuteShell;

type
  [TestFixture]
  TTestExecuteFile = class
  private
    FTestDir: string;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { ExecuteFile tests }
    [Test]
    procedure Test_ExecuteFile_EmptyPath;

    [Test]
    procedure Test_ExecuteFile_InvalidPath;

    [Test]
    procedure Test_ExecuteFile_ValidPath;

    [Test]
    procedure Test_ExecuteFile_NoErrorMsg;

    { ExecuteFileEx tests }
    [Test]
    procedure Test_ExecuteFileEx_EmptyPath;

    [Test]
    procedure Test_ExecuteFileEx_ValidPath;

    { ExecuteFileAndWait tests }
    [Test]
    procedure Test_ExecuteFileAndWait_EmptyPath;

    [Test]
    procedure Test_ExecuteFileAndWait_SimpleCommand;

    [Test]
    procedure Test_ExecuteFileAndWait_TimeLimitHoldsWhileMessagesArrive;

    [Test]
    procedure Test_ExecuteURL_RefusedTextIsLogged;

    { ExecuteAsAdmin tests - limited due to UAC }
    [Test]
    procedure Test_ExecuteAsAdmin_EmptyPath;

    { ExecuteExplorerSelect tests }
    [Test]
    procedure Test_ExecuteExplorerSelect_EmptyPath;

    [Test]
    procedure Test_ExecuteExplorerSelect_NonExistentFile;

    [Test]
    procedure Test_ExecuteExplorerSelect_Folder_Raises;

    [Test]
    procedure Test_ExecuteExplorerSelect_RelativeName_False;

    [Test]
    procedure Test_ExecuteExplorerSelect_ValidFile;
  end;

  { StartFile, with wscript.exe of Windows. It has no window, and runs a small script that writes its current folder and its parameter into a file. }
  [TestFixture]
  TTestStartFile = class
  private
    FFolder: string;
    function answerOf(const StartFolder: string): string;
  public
    [Setup]    procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure ParametersAndStartFolder_AreGiven;
    [Test] procedure NoStartFolder_TheCurrentFolder;
    [Test] procedure MissingStartFolder_StartsAnyway;
    [Test] procedure MissingFile_GivesTheReasonOfWindows;
  end;

implementation

uses
  System.Classes, System.StrUtils,
  LightCore.AppData, LightCore.LogTypes,
  Test.RunFolder;

CONST
  RunPrefix = 'TestVclExecuteFile';


{ FTestDir is <temp>\TestVclExecuteFile_<GUID>\ (Test.RunFolder), deleted in TearDown }
procedure TTestExecuteFile.Setup;
begin
  FTestDir:= NewRunFolder(RunPrefix);
end;


procedure TTestExecuteFile.TearDown;
begin
  DeleteRunFolder(FTestDir, RunPrefix);
  FTestDir:= '';
end;


{ Full path to cmd.exe. The Execute* functions raise when the file does not exist,
  so the relative 'cmd.exe' (resolved by the shell, not by FileExists) cannot be used anymore. }
function CmdExePath: string;
begin
  Result:= System.SysUtils.GetEnvironmentVariable('ComSpec');   { Qualified: Winapi.Windows also exports GetEnvironmentVariable }
end;


{ ExecuteFile tests }

procedure TTestExecuteFile.Test_ExecuteFile_EmptyPath;
begin
  { ExecuteFile raises on a non-existing file (guard added in the 2026.01 hardening) }
  Assert.WillRaise(
    procedure
    begin
      ExecuteFile('');
    end,
    Exception);
end;


procedure TTestExecuteFile.Test_ExecuteFile_InvalidPath;
begin
  Assert.WillRaise(
    procedure
    begin
      ExecuteFile('C:\NonExistent\Invalid.exe', '');
    end,
    Exception);
end;


procedure TTestExecuteFile.Test_ExecuteFile_ValidPath;
VAR
  Success: Boolean;
begin
  { Execute cmd.exe with immediate exit }
  Success:= ExecuteFile(CmdExePath, '/c exit', SW_HIDE);
  Assert.IsTrue(Success, 'Should successfully execute cmd.exe');
end;


{ ExecuteFile reports a failure only through AppDataCore's error log. A launch that works must add no error line there. }
procedure TTestExecuteFile.Test_ExecuteFile_NoErrorMsg;
VAR
  ErrorsBefore: Integer;
  Success: Boolean;
begin
  Assert.IsNotNull(AppDataCore, 'The test runner creates AppData');
  ErrorsBefore:= AppDataCore.RamLog.Count(TRUE, lvErrors);

  Success:= ExecuteFile(CmdExePath, '/c exit', SW_HIDE);

  Assert.IsTrue(Success, 'Should successfully execute cmd.exe');
  Assert.AreEqual(ErrorsBefore, AppDataCore.RamLog.Count(TRUE, lvErrors), 'A successful launch must log no error');
end;


{ ExecuteFileEx tests }

procedure TTestExecuteFile.Test_ExecuteFileEx_EmptyPath;
begin
  Assert.WillRaise(
    procedure
    begin
      ExecuteFileEx('');
    end,
    Exception);
end;


procedure TTestExecuteFile.Test_ExecuteFileEx_ValidPath;
VAR
  Success: Boolean;
begin
  Success:= ExecuteFileEx(CmdExePath, '/c exit', SW_HIDE);
  Assert.IsTrue(Success, 'Should successfully execute cmd.exe via ShellExecuteEx');
end;


{ ExecuteFileAndWait tests }

procedure TTestExecuteFile.Test_ExecuteFileAndWait_EmptyPath;
begin
  Assert.WillRaise(
    procedure
    begin
      ExecuteFileAndWait('');
    end,
    Exception);
end;


{ The command needs about 1 second (ping -n 2 waits 1 s between its two echoes, on the loopback address only),
  then writes a file. When ExecuteFileAndWait returns, the file must exist: the routine really waited for the end. }
procedure TTestExecuteFile.Test_ExecuteFileAndWait_SimpleCommand;
VAR
  Success: Boolean;
  DoneFile: string;
  StartTick, ElapsedMs: UInt64;
begin
  DoneFile:= TPath.Combine(FTestDir, 'done.txt');

  StartTick:= GetTickCount64;
  Success:= ExecuteFileAndWait(CmdExePath, '/c ping -n 2 127.0.0.1 >nul & echo done>"' + DoneFile + '"', TRUE, 10000);
  ElapsedMs:= GetTickCount64 - StartTick;

  Assert.IsTrue(Success, 'Should successfully execute and wait for cmd.exe');
  Assert.IsTrue(FileExists(DoneFile), 'The command writes its file at its very end, so the file must exist when the wait is over');
  Assert.IsTrue(ElapsedMs >= 800, 'The command runs about 1 s, so the wait must take that long. Elapsed: ' + IntToStr(ElapsedMs) + ' ms');
  Assert.IsTrue(ElapsedMs < 10000, 'The wait must end with the process, before WaitTime. Elapsed: ' + IntToStr(ElapsedMs) + ' ms');
end;


{ The timer posts a WM_TIMER message to this thread every 50 ms, and each message interrupts the wait.
  The command runs about 4 seconds (ping -n 5 on the loopback address), the limit is half a second. No window is needed: the timer belongs to the thread. }
procedure TTestExecuteFile.Test_ExecuteFileAndWait_TimeLimitHoldsWhileMessagesArrive;
VAR
  Success: Boolean;
  TimerID: UIntPtr;
  StartTick, ElapsedMs: UInt64;
begin
  TimerID:= SetTimer(0, 0, 50, NIL);
  Assert.IsTrue(TimerID <> 0, 'Precondition: SetTimer');
  TRY
    StartTick:= GetTickCount64;
    Success:= ExecuteFileAndWait(CmdExePath, '/c ping -n 5 127.0.0.1 >nul', TRUE, 500);
    ElapsedMs:= GetTickCount64 - StartTick;
  FINALLY
    KillTimer(0, TimerID);
  END;

  Assert.IsTrue(Success, 'A wait that times out still returns TRUE');
  Assert.IsTrue(ElapsedMs >= 450, 'The wait must last until the limit. Elapsed: ' + IntToStr(ElapsedMs) + ' ms');
  Assert.IsTrue(ElapsedMs < 2500, 'The wait must end at the limit of 500 ms, also while messages arrive. Elapsed: ' + IntToStr(ElapsedMs) + ' ms');
end;


{ ExecuteAsAdmin tests }

procedure TTestExecuteFile.Test_ExecuteAsAdmin_EmptyPath;
begin
  Assert.WillRaise(
    procedure
    begin
      ExecuteAsAdmin('');
    end,
    Exception);
end;

{ Note: Cannot test ExecuteAsAdmin with valid path as it triggers UAC dialog }


{ ExecuteExplorerSelect tests }

procedure TTestExecuteFile.Test_ExecuteExplorerSelect_EmptyPath;
begin
  Assert.WillRaise(
    procedure
    begin
      ExecuteExplorerSelect('');
    end,
    Exception);
end;


procedure TTestExecuteFile.Test_ExecuteExplorerSelect_NonExistentFile;
begin
  { Covers the FileExists guard with a NON-empty path. Test_..._EmptyPath alone does not:
    '' would be rejected by the shell further down even if the guard were removed,
    so only a well-formed path to a missing file proves the guard itself still fires. }
  Assert.WillRaise(
    procedure
    begin
      ExecuteExplorerSelect(TPath.Combine(FTestDir, 'no-such-file.txt'));
    end,
    Exception);
end;


{ Only a file can be selected. FTestDir exists }
procedure TTestExecuteFile.Test_ExecuteExplorerSelect_Folder_Raises;
begin
  Assert.IsTrue(DirectoryExists(FTestDir), 'Precondition: the folder exists');
  Assert.WillRaiseWithMessage(
    procedure
    begin
      ExecuteExplorerSelect(FTestDir);
    end,
    Exception, 'ExecuteExplorerSelect: file not found: ' + FTestDir);
end;


{ The file exists, but the shell cannot read a name without its folder. The answer is FALSE, and no window opens }
procedure TTestExecuteFile.Test_ExecuteExplorerSelect_RelativeName_False;
VAR
  OldDir: string;
begin
  TFile.WriteAllText(TPath.Combine(FTestDir, 'relative.txt'), 'test');
  OldDir:= GetCurrentDir;
  Assert.IsTrue(SetCurrentDir(FTestDir), 'Precondition: cannot enter '+ FTestDir);
  TRY
    Assert.IsTrue(FileExists('relative.txt'), 'Precondition: the file is found by its relative name');
    Assert.IsFalse(ExecuteExplorerSelect('relative.txt'));
  FINALLY
    SetCurrentDir(OldDir);   { TearDown cannot delete the current directory }
  END;
end;


procedure TTestExecuteFile.Test_ExecuteExplorerSelect_ValidFile;
{$IFDEF INTERACTIVE_TESTS}
VAR
  TestFile: string;
  Success: Boolean;
{$ENDIF}
begin
  { OPT-IN: this one opens a real Explorer window.

    ExecuteExplorerSelect ends in SHOpenFolderAndSelectItems, so there is no way to reach
    its success path without a window appearing - and that window ACTIVATES itself. During
    an unattended run it steals the keyboard focus from whatever is being typed elsewhere,
    and TearDown then deletes the very folder it is left showing. Same reasoning as the
    ExecuteAsAdmin note above (UAC dialog), which is already excluded for its side effect.

    The raise-path is still covered unconditionally by the two tests above.

    To run it deliberately, compile the test project with the define:
      AgentBuild.exe Tests_LightVcl.Common.dproj --define=INTERACTIVE_TESTS }
  {$IFDEF INTERACTIVE_TESTS}
  TestFile:= TPath.Combine(FTestDir, 'testfile.txt');
  TFile.WriteAllText(TestFile, 'test');

  Success:= ExecuteExplorerSelect(TestFile);
  Assert.IsTrue(Success, 'Should successfully select file in Explorer');
  {$ELSE}
  Assert.Pass('Skipped: opens a real Explorer window and steals keyboard focus. Compile with INTERACTIVE_TESTS to run it.');
  {$ENDIF}
end;


{ The name does not exist, so this test starts nothing even when ExecuteURL does not refuse it }
procedure TTestExecuteFile.Test_ExecuteURL_RefusedTextIsLogged;
CONST
  NoProgram = 'LightSaber-no-such-program.qqq';
VAR
  Before: Integer;
begin
  Before:= AppDataCore.RamLog.Count(TRUE, lvWarnings);
  ExecuteURL(NoProgram);
  Assert.AreEqual(Before + 1, AppDataCore.RamLog.Count(TRUE, lvWarnings), 'One warning in the log');
end;


{ TTestStartFile }

CONST
  START_SCRIPT = 'var files = new ActiveXObject("Scripting.FileSystemObject"); var out = files.CreateTextFile(WScript.Arguments(0));' + sLineBreak
               + 'out.Write(new ActiveXObject("WScript.Shell").CurrentDirectory + "|" + WScript.Arguments(1) + "|end"); out.Close();';


procedure TTestStartFile.Setup;
begin
  FFolder:= TPath.Combine(TPath.GetTempPath, 'LightStartFile_' + TGUID.NewGuid.ToString);
  TDirectory.CreateDirectory(FFolder);
  TFile.WriteAllText(FFolder + '\write.js', START_SCRIPT);
end;


procedure TTestStartFile.TearDown;
CONST FILES: array[0..1] of string = ('\write.js', '\answer.txt');
VAR Name: string;
begin
  for Name in FILES do
    if StartsText(IncludeTrailingPathDelimiter(TPath.GetTempPath) + 'LightStartFile_', FFolder) AND FileExists(FFolder + Name)
    then System.SysUtils.DeleteFile(FFolder + Name);
  RemoveDir(FFolder);                  { Removes only an empty folder }
end;


{ Starts the script and returns what it wrote }
function TTestStartFile.answerOf(const StartFolder: string): string;
VAR
  Pid: Cardinal;
  Limit: UInt64;
begin
  Pid:= 0;
  Assert.AreEqual('', StartFile(GetEnvironmentVariable('WINDIR') + '\System32\wscript.exe',
                                '//B "' + FFolder + '\write.js" "' + FFolder + '\answer.txt" "two words"', StartFolder, 0, Pid));
  Assert.IsTrue(Pid > 0, 'no process id');
  Result:= '';
  Limit:= GetTickCount64 + 20000;
  while NOT EndsStr('|end', Result) AND (GetTickCount64 < Limit) do
   begin
    Sleep(50);
    TRY
      if FileExists(FFolder + '\answer.txt')
      then Result:= TFile.ReadAllText(FFolder + '\answer.txt');
    EXCEPT
      on EInOutError do Result:= '';   { The script still writes }
      on EFOpenError do Result:= '';
    END;
   end;
end;


procedure TTestStartFile.ParametersAndStartFolder_AreGiven;
begin
  Assert.AreEqual(FFolder + '|two words|end', answerOf(FFolder));
end;


procedure TTestStartFile.NoStartFolder_TheCurrentFolder;
VAR Old: string;
begin
  Old:= GetCurrentDir;
  Assert.IsTrue(SetCurrentDir(FFolder));
  TRY
    Assert.AreEqual(FFolder + '|two words|end', answerOf(''));
  FINALLY
    SetCurrentDir(Old);
  END;
end;


procedure TTestStartFile.MissingStartFolder_StartsAnyway;
begin
  Assert.EndsWith('|two words|end', answerOf('C:\No such folder'));
end;


procedure TTestStartFile.MissingFile_GivesTheReasonOfWindows;
VAR
  Fault: string;
  Pid: Cardinal;
begin
  Pid:= 7;
  Fault:= StartFile('C:\No such folder\No such file.exe', '', '', 0, Pid);
  Assert.IsTrue((Fault = Trim(SysErrorMessage(ERROR_FILE_NOT_FOUND))) OR (Fault = Trim(SysErrorMessage(ERROR_PATH_NOT_FOUND))), Fault);
  Assert.AreEqual<Cardinal>(0, Pid);
end;


initialization
  TDUnitX.RegisterTestFixture(TTestExecuteFile);
  TDUnitX.RegisterTestFixture(TTestStartFile);

end.
