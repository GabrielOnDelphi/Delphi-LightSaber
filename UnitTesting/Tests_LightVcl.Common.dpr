program Tests_LightVcl.Common;

{=====================================================
When TESTINSIGHT is defined:
  - Test output is redirected to the TestInsight panel inside the Delphi IDE
  - Console output is suppressed or minimal

When TESTINSIGHT is not defined:
  - Test results are written to the console/stdout
  - Useful for command-line builds, CI/CD pipelines, or when running tests outside the IDE
=====================================================}

{$IFNDEF TESTINSIGHT}
{$APPTYPE CONSOLE}
{$ENDIF}

{$STRONGLINKTYPES ON}

uses
  {$IFDEF DEBUG}
  FastMM4,  { Must be the first unit: FastMM4 does not install once another unit has allocated memory }
  {$ENDIF}
  System.SysUtils,
  Vcl.Forms,
  {$IFDEF TESTINSIGHT}
  TestInsight.DUnitX,
  {$ELSE}
  DUnitX.Loggers.Console,
  DUnitX.Loggers.Xml.NUnit,
  {$ENDIF }
  DUnitX.TestFramework,
  Test.RunnerChecks in 'Test.RunnerChecks.pas',
  LightCore.AppData,
  LightVcl.Visual.AppData in '..\FrameVCL\LightVcl.Visual.AppData.pas',
  Test.LightVcl.Common.CenterControl in 'Test.LightVcl.Common.CenterControl.pas',
  Test.LightVcl.Common.Debugger in 'Test.LightVcl.Common.Debugger.pas',
  Test.LightVcl.Common.Dialogs in 'Test.LightVcl.Common.Dialogs.pas',
  Test.LightVcl.Common.EllipsisText in 'Test.LightVcl.Common.EllipsisText.pas',
  Test.HiddenDesktop in 'Test.HiddenDesktop.pas',
  Test.LightVcl.Common.DropFiles in 'Test.LightVcl.Common.DropFiles.pas',
  LightVcl.Common.DropFiles in '..\FrameVCL\LightVcl.Common.DropFiles.pas',
  LightVcl.Common.CenterControl in '..\FrameVCL\LightVcl.Common.CenterControl.pas',
  LightVcl.Common.Debugger in '..\FrameVCL\LightVcl.Common.Debugger.pas',
  LightVcl.Common.Dialogs in '..\FrameVCL\LightVcl.Common.Dialogs.pas',
  LightVcl.Common.EllipsisText in '..\FrameVCL\LightVcl.Common.EllipsisText.pas',
  Test.LightVcl.Common.IO in 'Test.LightVcl.Common.IO.pas',
  Test.LightVcl.Common.IO.RecycleItem in 'Test.LightVcl.Common.IO.RecycleItem.pas',
  Test.LightVcl.Common.ExecuteProc in 'Test.LightVcl.Common.ExecuteProc.pas',
  LightVcl.Common.ExecuteProc in '..\FrameVCL\LightVcl.Common.ExecuteProc.pas',
  Test.LightVcl.Common.ExecuteShell in 'Test.LightVcl.Common.ExecuteShell.pas',
  LightVcl.Common.ExecuteShell in '..\FrameVCL\LightVcl.Common.ExecuteShell.pas',
  Test.LightVcl.Common.IniFile in 'Test.LightVcl.Common.IniFile.pas',
  LightVcl.Common.IniFile in '..\FrameVCL\LightVcl.Common.IniFile.pas',
  Test.LightVcl.Common.Clipboard in 'Test.LightVcl.Common.Clipboard.pas',
  LightVcl.Common.Clipboard in '..\FrameVCL\LightVcl.Common.Clipboard.pas',
  LightVcl.Common.System in '..\FrameVCL\LightVcl.Common.System.pas',
  Test.LightVcl.Common.PopUp in 'Test.LightVcl.Common.PopUp.pas',
  LightVcl.Common.PopUp in '..\FrameVCL\LightVcl.Common.PopUp.pas',
  Test.LightVcl.Common.Window in 'Test.LightVcl.Common.Window.pas',
  LightVcl.Common.Window in '..\FrameVCL\LightVcl.Common.Window.pas',
  Test.LightVcl.Common.WinVersion in 'Test.LightVcl.Common.WinVersion.pas',
  LightVcl.Common.WinVersion in '..\FrameVCL\LightVcl.Common.WinVersion.pas',
  Test.LightVcl.Common.VclUtils in 'Test.LightVcl.Common.VclUtils.pas',
  LightVcl.Common.VclUtils in '..\FrameVCL\LightVcl.Common.VclUtils.pas',
  Test.LightVcl.Common.Hw.PowerUtils in 'Test.LightVcl.Common.Hw.PowerUtils.pas',
  LightVcl.Common.Hw.PowerUtils in '..\FrameVCL\LightVcl.Common.Hw.PowerUtils.pas',
  Test.LightVcl.Common.CursorGuard in 'Test.LightVcl.Common.CursorGuard.pas',
  LightVcl.Common.CursorGuard in '..\FrameVCL\LightVcl.Common.CursorGuard.pas',
  Test.LightVcl.Common.LogViewer in 'Test.LightVcl.Common.LogViewer.pas',
  LightVcl.Common.LogViewer in '..\FrameVCL\LightVcl.Common.LogViewer.pas',
  Test.LightVcl.Common.LogFilter in 'Test.LightVcl.Common.LogFilter.pas',
  LightVcl.Common.LogFilter in '..\FrameVCL\LightVcl.Common.LogFilter.pas',
  Test.LightVcl.Common.Shell in 'Test.LightVcl.Common.Shell.pas',
  LightVcl.Common.Shell in '..\FrameVCL\LightVcl.Common.Shell.pas',
  Test.LightVcl.Common.SystemTime in 'Test.LightVcl.Common.SystemTime.pas',
  LightVcl.Common.SystemTime in '..\FrameVCL\LightVcl.Common.SystemTime.pas',
  Test.MonitorHelper in 'Test.MonitorHelper.pas',
  MonitorHelper in '..\External\MonitorHelper.pas',
  Test.LightVcl.Common.WindowMetrics in 'Test.LightVcl.Common.WindowMetrics.pas',
  LightVcl.Common.WindowMetrics in '..\FrameVCL\LightVcl.Common.WindowMetrics.pas',
  Test.LightVcl.Common.Hw.CpuMonitor in 'Test.LightVcl.Common.Hw.CpuMonitor.pas',
  LightVcl.Common.Hw.CpuMonitor in '..\FrameVCL\LightVcl.Common.Hw.CpuMonitor.pas',
  Test.LightVcl.Common.MemoInputBox in 'Test.LightVcl.Common.MemoInputBox.pas',
  LightVcl.Common.MemoInputBox in '..\FrameVCL\LightVcl.Common.MemoInputBox.pas',
  Test.LightVcl.Common.Reports in 'Test.LightVcl.Common.Reports.pas',
  LightVcl.Common.Reports in '..\FrameVCL\LightVcl.Common.Reports.pas',
  Test.LightVcl.Common.KeybShortcuts in 'Test.LightVcl.Common.KeybShortcuts.pas',
  LightVcl.Common.KeybShortcuts in '..\FrameVCL\LightVcl.Common.KeybShortcuts.pas',
  Test.LightVcl.Common.SystemSecurity in 'Test.LightVcl.Common.SystemSecurity.pas',
  LightVcl.Common.SystemSecurity in '..\FrameVCL\LightVcl.Common.SystemSecurity.pas';

{$IFNDEF TESTINSIGHT}
var
  runner: ITestRunner;
  results: IRunResults;
  logger: ITestLogger;
  nunitLogger: ITestLogger;
{$ENDIF}

begin
  {$IFDEF DEBUG}
  FastMM4.SuppressMessageBoxes:= TRUE;  { Leaks and heap errors go only to <exe>_MemoryManager_EventLog.txt; a message box would stop the unattended run }
  {$IFNDEF TESTINSIGHT}
  if FastMM4.FastMM_GetInstallationState = FastMM4.mmisInstalled
  then System.Writeln('FastMM4 ', FastMM4.FastMMVersion, ': installed')
  else System.Writeln('FastMM4: NOT INSTALLED (FastMM_FullDebugMode.dll not found, or FastMM4 is not the first unit) - leaks and heap errors go undetected');
  {$ENDIF}
  {$ENDIF}
  Application.Initialize;
  ReportMemoryLeaksOnShutdown := True;

  // Initialize AppData for tests that require it
  AppData:= TAppData.Create('LightVclCommonTests');
  TAppDataCore.Unattended:= TRUE;  { Nobody is at the keyboard: MesajGeneric returns 0 at once instead
                                     of putting a modal box on screen, and ShowModal/Show are bypassed.
                                     Without it one library routine that reports a failure with a box
                                     stops the whole run dead until somebody clicks it. }
  TRY

{$IFDEF TESTINSIGHT}
  TestInsight.DUnitX.RunRegisteredTests;
{$ELSE}
  try
    // Check command line options
    TDUnitX.CheckCommandLine;

    // This runner's tests read no fixture folder. Add one here when a test starts to read sample files from disk.
    FixturesMissing([]);

    // Create the test runner
    runner:= TDUnitX.CreateRunner;

    // Add loggers
    logger:= TDUnitXConsoleLogger.Create(True);
    runner.AddLogger(logger);

    // Generate NUnit compatible XML results
    nunitLogger:= TDUnitXXMLNUnitFileLogger.Create(TDUnitX.Options.XMLOutputFile);
    runner.AddLogger(nunitLogger);

    { A [Test] with zero Assert calls is a fake test per CLAUDE.md "Fake Test Prevention", so the runner enforces it }
    runner.FailsOnNoAsserts:= TRUE;

    // Run tests
    results:= runner.Execute;
    if not results.AllPassed then
      System.ExitCode:= EXIT_ERRORS;

    {$IFNDEF CI}
    // Wait for input if running interactively
    if TDUnitX.Options.ExitBehavior = TDUnitXExitBehavior.Pause then
    begin
      System.Write('Press ENTER to continue...');
      System.Readln;
    end;
    {$ENDIF}
  except
    on E: Exception do
      begin
        System.Writeln(E.ClassName, ': ', E.Message);
        if System.ExitCode = EXIT_OK
        then System.ExitCode:= EXIT_ERRORS;   { An exception of the runner itself (no test registered, a crash in a logger) must not end the run with exit code 0. A bad option keeps the EXIT_OPTIONS_ERROR that CheckCommandLine set. }
      end;
  end;
{$ENDIF}
  FINALLY
    FreeAndNil(AppData);
  END;
end.
