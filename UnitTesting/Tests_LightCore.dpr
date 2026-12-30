program Tests_LightCore;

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
  {$IFDEF TESTINSIGHT}
  TestInsight.DUnitX,
  {$ELSE}
  DUnitX.Loggers.Console,
  DUnitX.Loggers.Xml.NUnit,
  DUnitX.CommandLine.Options,
  {$ENDIF }
  DUnitX.TestFramework,
  {$IFDEF DEBUG}
  Test.LeakCount in 'Test.LeakCount.pas',
  {$ENDIF}
  Test.RunnerChecks in 'Test.RunnerChecks.pas',
  {$IFDEF MSWINDOWS}
  Test.ChildProgram in 'Test.ChildProgram.pas',
  {$ENDIF}
  { Test units - existing }
  Test.LightCore.EncodeCRC in 'Test.LightCore.EncodeCRC.pas',
  Test.LightCore.EncodeXOR in 'Test.LightCore.EncodeXOR.pas',
  Test.LightCore.StringList in 'Test.LightCore.StringList.pas',
  Test.LightCore.Internet in 'Test.LightCore.Internet.pas',
  Test.LightCore.Internet.CommonWebDown in 'Test.LightCore.Internet.CommonWebDown.pas',
  Test.LightCore.Internet.Email in 'Test.LightCore.Internet.Email.pas',
  Test.LightCore.Internet.Ftp in 'Test.LightCore.Internet.Ftp.pas',
  Test.LightCore.StreamFile in 'Test.LightCore.StreamFile.pas',
  Test.LightCore.StreamMem in 'Test.LightCore.StreamMem.pas',
  Test.LightCore.Binary in 'Test.LightCore.Binary.pas',
  Test.LightCore.Math in 'Test.LightCore.Math.pas',
  Test.LightCore.Time in 'Test.LightCore.Time.pas',
  Test.LightCore.HTML in 'Test.LightCore.HTML.pas',
  Test.LightCore.Internet.HTMLImg in 'Test.LightCore.Internet.HTMLImg.pas',
  Test.LightCore.Types in 'Test.LightCore.Types.pas',
  Test.LightCore.TextFile in 'Test.LightCore.TextFile.pas',
  Test.LightCore.StrBuilder in 'Test.LightCore.StrBuilder.pas',
  Test.LightCore.StreamBuff in 'Test.LightCore.StreamBuff.pas',
  { Test units - new }
  Test.LightCore.Core in 'Test.LightCore.Core.pas',
  Test.LightCore.VersionText in 'Test.LightCore.VersionText.pas',
  Test.LightCore.RecordFile in 'Test.LightCore.RecordFile.pas',
  Test.LightCore.JobThread in 'Test.LightCore.JobThread.pas',
  Test.LightCore.ColorList in 'Test.LightCore.ColorList.pas',
  Test.LightCore.SortTable in 'Test.LightCore.SortTable.pas',
  Test.LightCore.AppData in 'Test.LightCore.AppData.pas',
  Test.LightCore.AppSettings in 'Test.LightCore.AppSettings.pas',
  Test.LightCore.INIFile in 'Test.LightCore.INIFile.pas',
  Test.LightCore.INIFileMem in 'Test.LightCore.INIFileMem.pas',
  Test.LightCore.INIFileQuick in 'Test.LightCore.INIFileQuick.pas',
  Test.LightCore.Json in 'Test.LightCore.Json.pas',
  Test.LightCore.MRU in 'Test.LightCore.MRU.pas',
  Test.LightCore.IO in 'Test.LightCore.IO.pas',
  Test.LightCore.IO.DeleteGuard in 'Test.LightCore.IO.DeleteGuard.pas',
  Test.LightCore.IO.RecycleCheck in 'Test.LightCore.IO.RecycleCheck.pas',
  Test.LightCore.EncodeMime in 'Test.LightCore.EncodeMime.pas',
  Test.LightCore.Download in 'Test.LightCore.Download.pas',
  Test.LightCore.Download.Thread in 'Test.LightCore.Download.Thread.pas',
  Test.LightCore.LogTypes in 'Test.LightCore.LogTypes.pas',
  Test.LightCore.LogLinesS in 'Test.LightCore.LogLinesS.pas',
  Test.LightCore.LogLinesM in 'Test.LightCore.LogLinesM.pas',
  Test.LightCore.LogRam in 'Test.LightCore.LogRam.pas',
  Test.LightCore.LogFile in 'Test.LightCore.LogFile.pas',
  Test.LightCore.Debugger in 'Test.LightCore.Debugger.pas',
  Test.LightCore.CmdLine in 'Test.LightCore.CmdLine.pas',
  Test.ciUpdaterRec in 'Test.ciUpdaterRec.pas',
  Test.LightCore.IOPlatformFile in 'Test.LightCore.IOPlatformFile.pas',
  Test.LightCore.Pascal in 'Test.LightCore.Pascal.pas',
  Test.LightCore.Platform in 'Test.LightCore.Platform.pas',
  Test.LightCore.Reports in 'Test.LightCore.Reports.pas',
  Test.LightCore.RttiSetToString in 'Test.LightCore.RttiSetToString.pas',
  Test.LightCore.SearchResult in 'Test.LightCore.SearchResult.pas',
  Test.LightCore.StringListA in 'Test.LightCore.StringListA.pas',
  Test.LightCore.WrapString in 'Test.LightCore.WrapString.pas',
  Test.LightCore.CompilerVersions in 'Test.LightCore.CompilerVersions.pas',
  Test.LightCore.CamUtils in 'Test.LightCore.CamUtils.pas',
  Test.LightCore.Graph.Loader.Resolution in 'Test.LightCore.Graph.Loader.Resolution.pas',
  Test.LightCore.Graph.Loader.WBC in 'Test.LightCore.Graph.Loader.WBC.pas',
  Test.LightCore.Graph.ResizeParams in 'Test.LightCore.Graph.ResizeParams.pas',
  Test.LightCore.Graph.BkgColorParams in 'Test.LightCore.Graph.BkgColorParams.pas',
  Test.LightCore.Graph.RainDropParams in 'Test.LightCore.Graph.RainDropParams.pas',
  Test.LightCore.WinVersion in 'Test.LightCore.WinVersion.pas',
  Test.LightCore.SvgShapes in 'Test.LightCore.SvgShapes.pas',
  Test.LightCore.FramePacer in 'Test.LightCore.FramePacer.pas',
  Test.LightCore.NoticeQueue in 'Test.LightCore.NoticeQueue.pas',
  {$IFDEF MSWINDOWS}
  Test.LightCore.Process in 'Test.LightCore.Process.pas',
  Test.LightCore.MutexSingleInstance in 'Test.LightCore.MutexSingleInstance.pas',
  Test.LightCore.Hw.CpuUsageProcess in 'Test.LightCore.Hw.CpuUsageProcess.pas',
  Test.LightCore.Hw.ProcessCpuMonitor in 'Test.LightCore.Hw.ProcessCpuMonitor.pas',
  Test.LightCore.Hw.ProcessDiskMonitor in 'Test.LightCore.Hw.ProcessDiskMonitor.pas',
  Test.LightCore.ExeVersion in 'Test.LightCore.ExeVersion.pas',
  Test.LightCore.Sound in 'Test.LightCore.Sound.pas',
  Test.LightCore.Win.Sound in 'Test.LightCore.Win.Sound.pas',
  Test.LightCore.Win.Registry in 'Test.LightCore.Win.Registry.pas',
  Test.LightCore.Keyboard in 'Test.LightCore.Keyboard.pas',
  Test.LightCore.EnvironmentVar in 'Test.LightCore.EnvironmentVar.pas',
  Test.LightCore.Win.EnvironmentVar in 'Test.LightCore.Win.EnvironmentVar.pas',
  Test.LightCore.Win.Download in 'Test.LightCore.Win.Download.pas',
  Test.LightCore.SystemPermissions in 'Test.LightCore.SystemPermissions.pas',
  Test.LightCore.Win.SystemPermissions in 'Test.LightCore.Win.SystemPermissions.pas',
  Test.LightCore.Win.WinVersionApi in 'Test.LightCore.Win.WinVersionApi.pas',
  Test.LightCore.Win.Window in 'Test.LightCore.Win.Window.pas',
  Test.LightCore.System in 'Test.LightCore.System.pas',
  Test.LightCore.Win.System in 'Test.LightCore.Win.System.pas',
  Test.LightCore.Win.IO in 'Test.LightCore.Win.IO.pas',
  Test.LightCore.Shell in 'Test.LightCore.Shell.pas',
  Test.LightCore.Win.Shell in 'Test.LightCore.Win.Shell.pas',
  Test.LightCore.SystemTime in 'Test.LightCore.SystemTime.pas',
  Test.LightCore.Win.SystemTime in 'Test.LightCore.Win.SystemTime.pas',
  Test.LightCore.Win.IniEncoding in 'Test.LightCore.Win.IniEncoding.pas',
  Test.LightCore.Win.NumberIcon in 'Test.LightCore.Win.NumberIcon.pas',
  Test.LightCore.Win.ShellIcon in 'Test.LightCore.Win.ShellIcon.pas',
  Test.LightCore.Win.FrameTimer in 'Test.LightCore.Win.FrameTimer.pas',
  Test.LightCore.Win.DPAPI in 'Test.LightCore.Win.DPAPI.pas',
  Test.LightCore.Win.RunProgram in 'Test.LightCore.Win.RunProgram.pas',
  Test.LightCore.Win.FolderId in 'Test.LightCore.Win.FolderId.pas',
  Test.LightCore.SystemConsole in 'Test.LightCore.SystemConsole.pas',
  {$ENDIF}
  { Source units }
  LightCore in '..\LightCore.pas',
  LightCore.Types in '..\LightCore.Types.pas',
  LightCore.EncodeCRC in '..\LightCore.EncodeCRC.pas',
  LightCore.EncodeXOR in '..\LightCore.EncodeXOR.pas',
  LightCore.StringList in '..\LightCore.StringList.pas',
  LightCore.Internet in '..\LightCore.Internet.pas',
  LightCore.Internet.CommonWebDown in '..\LightCore.Internet.CommonWebDown.pas',
  LightCore.Internet.Email in '..\LightCore.Internet.Email.pas',
  LightCore.Internet.Ftp in '..\LightCore.Internet.Ftp.pas',
  LightCore.StreamFile in '..\LightCore.StreamFile.pas',
  LightCore.Binary in '..\LightCore.Binary.pas',
  LightCore.IO in '..\LightCore.IO.pas',
  LightCore.HTML in '..\LightCore.HTML.pas',
  LightCore.Internet.HTMLImg in '..\LightCore.Internet.HTMLImg.pas',
  LightCore.Download in '..\LightCore.Download.pas',
  LightCore.Download.Thread in '..\LightCore.Download.Thread.pas',
  {$IFDEF MSWINDOWS}
  LightCore.Win.Download in '..\LightCore.Win.Download.pas',
  {$ENDIF}
  LightCore.StreamMem in '..\LightCore.StreamMem.pas',
  LightCore.Math in '..\LightCore.Math.pas',
  LightCore.Time in '..\LightCore.Time.pas',
  LightCore.TextFile in '..\LightCore.TextFile.pas',
  LightCore.StrBuilder in '..\LightCore.StrBuilder.pas',
  LightCore.StreamBuff in '..\LightCore.StreamBuff.pas',
  LightCore.AppData in '..\LightCore.AppData.pas',
  LightCore.AppSettings in '..\LightCore.AppSettings.pas',
  LightCore.GuiSettings in '..\LightCore.GuiSettings.pas',
  LightCore.INIFile in '..\LightCore.INIFile.pas',
  LightCore.INIFileMem in '..\LightCore.INIFileMem.pas',
  LightCore.INIFileQuick in '..\LightCore.INIFileQuick.pas',
  LightCore.Json in '..\LightCore.Json.pas',
  LightCore.MRU in '..\LightCore.MRU.pas',
  LightCore.EncodeMime in '..\LightCore.EncodeMime.pas',
  LightCore.LogTypes in '..\LightCore.LogTypes.pas',
  LightCore.LogLinesAbstract in '..\LightCore.LogLinesAbstract.pas',
  LightCore.LogLinesS in '..\LightCore.LogLinesS.pas',
  LightCore.LogLinesM in '..\LightCore.LogLinesM.pas',
  LightCore.LogRam in '..\LightCore.LogRam.pas',
  LightCore.LogFile in '..\LightCore.LogFile.pas',
  LightCore.CompilerVersions in '..\LightCore.CompilerVersions.pas',
  LightCore.Debugger in '..\LightCore.Debugger.pas',
  LightCore.CmdLine in '..\LightCore.CmdLine.pas',
  LightCore.Platform in '..\LightCore.Platform.pas',
  LightCore.IOPlatformFile in '..\LightCore.IOPlatformFile.pas',
  LightCore.Pascal in '..\LightCore.Pascal.pas',
  LightCore.Reports in '..\LightCore.Reports.pas',
  LightCore.RttiSetToString in '..\LightCore.RttiSetToString.pas',
  LightCore.SearchResult in '..\LightCore.SearchResult.pas',
  LightCore.StringListA in '..\LightCore.StringListA.pas',
  LightCore.WrapString in '..\LightCore.WrapString.pas',
  LightCore.CamUtils in '..\LightCore.CamUtils.pas',
  LightCore.Graph.Loader.Resolution in '..\LightCore.Graph.Loader.Resolution.pas',
  LightCore.Graph.Loader.WBC in '..\LightCore.Graph.Loader.WBC.pas',
  LightCore.Graph.ResizeParams in '..\LightCore.Graph.ResizeParams.pas',
  LightCore.Graph.BkgColorParams in '..\LightCore.Graph.BkgColorParams.pas',
  LightCore.Graph.RainDropParams in '..\LightCore.Graph.RainDropParams.pas',
  LightCore.WinVersion in '..\LightCore.WinVersion.pas',
  LightCore.System in '..\LightCore.System.pas',
  LightCore.Shell in '..\LightCore.Shell.pas',
  LightCore.SvgShapes in '..\LightCore.SvgShapes.pas',
  LightCore.FramePacer in '..\LightCore.FramePacer.pas',
  LightCore.NoticeQueue in '..\LightCore.NoticeQueue.pas',
  {$IFDEF MSWINDOWS}
  LightCore.Win.WinVersionApi in '..\LightCore.Win.WinVersionApi.pas',
  LightCore.Win.Window in '..\LightCore.Win.Window.pas',
  LightCore.Win.System in '..\LightCore.Win.System.pas',
  LightCore.Win.IO in '..\LightCore.Win.IO.pas',
  LightCore.Win.Shell in '..\LightCore.Win.Shell.pas',
  LightCore.SystemTime in '..\LightCore.SystemTime.pas',
  LightCore.Win.SystemTime in '..\LightCore.Win.SystemTime.pas',
  LightCore.Win.IniEncoding in '..\LightCore.Win.IniEncoding.pas',
  LightCore.Win.NumberIcon in '..\LightCore.Win.NumberIcon.pas',
  LightCore.Win.ShellIcon in '..\LightCore.Win.ShellIcon.pas',
  LightCore.Win.FrameTimer in '..\LightCore.Win.FrameTimer.pas',
  LightCore.Win.DPAPI in '..\LightCore.Win.DPAPI.pas',
  LightCore.Win.RunProgram in '..\LightCore.Win.RunProgram.pas',
  LightCore.Win.FolderId in '..\LightCore.Win.FolderId.pas',
  LightCore.SystemConsole in '..\LightCore.SystemConsole.pas',
  {$ENDIF}
  LightCore.Process in '..\LightCore.Process.pas',
  LightCore.MutexSingleInstance in '..\LightCore.MutexSingleInstance.pas',
  LightCore.Hw.CpuUsageProcess in '..\LightCore.Hw.CpuUsageProcess.pas',
  LightCore.Hw.ProcessCpuMonitor in '..\LightCore.Hw.ProcessCpuMonitor.pas',
  LightCore.Hw.ProcessDiskMonitor in '..\LightCore.Hw.ProcessDiskMonitor.pas',
  LightCore.ExeVersion in '..\LightCore.ExeVersion.pas',
  LightCore.VersionText in '..\LightCore.VersionText.pas',
  LightCore.RecordFile in '..\LightCore.RecordFile.pas',
  LightCore.JobThread in '..\LightCore.JobThread.pas',
  LightCore.ColorList in '..\LightCore.ColorList.pas',
  LightCore.SortTable in '..\LightCore.SortTable.pas',
  LightCore.Sound in '..\LightCore.Sound.pas',
  {$IFDEF MSWINDOWS}
  LightCore.Win.Sound in '..\LightCore.Win.Sound.pas',
  LightCore.Win.Registry in '..\LightCore.Win.Registry.pas',
  {$ENDIF}
  LightCore.Keyboard in '..\LightCore.Keyboard.pas',
  LightCore.EnvironmentVar in '..\LightCore.EnvironmentVar.pas',
  {$IFDEF MSWINDOWS}
  LightCore.Win.EnvironmentVar in '..\LightCore.Win.EnvironmentVar.pas',
  {$ENDIF}
  LightCore.SystemPermissions in '..\LightCore.SystemPermissions.pas',
  {$IFDEF MSWINDOWS}
  LightCore.Win.SystemPermissions in '..\LightCore.Win.SystemPermissions.pas',
  {$ENDIF}
  ciUpdaterRec in '..\ciUpdaterRec.pas';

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
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  if RunAsChild then EXIT;              { A test started this EXE as the program that it watches. Before the first Writeln, because the test reads the output }
  {$ENDIF}
  {$IFDEF DEBUG}
  {$IFNDEF TESTINSIGHT}
  if FastMM4.FastMM_GetInstallationState = FastMM4.mmisInstalled
  then System.Writeln('FastMM4 ', FastMM4.FastMMVersion, ': installed')
  else System.Writeln('FastMM4: NOT INSTALLED (FastMM_FullDebugMode.dll not found, or FastMM4 is not the first unit) - leaks and heap errors go undetected');
  {$ENDIF}
  {$ENDIF}
  ReportMemoryLeaksOnShutdown:= True;

  { Initialize AppDataCore - required by TLightStream and other units that use logging }
  AppDataCore:= TAppDataCore.Create('LightCoreTests');
  {$IFNDEF TESTINSIGHT}
  if TAppDataCore.Unattended
  then System.Writeln('Unattended: set by the command line');   { The only proof that TAppDataCore.Create reads the real command line: the unit tests pass their own parameters }
  {$ENDIF}
  TAppDataCore.Unattended:= TRUE;  { Nobody is at the keyboard: MesajGeneric returns 0 at once instead
                                     of putting a modal box on screen, and ShowModal/Show are bypassed.
                                     Without it one library routine that reports a failure with a box
                                     stops the whole run dead until somebody clicks it. }
  TRY

{$IFDEF TESTINSIGHT}
    TestInsight.DUnitX.RunRegisteredTests;
{$ELSE}
    try
      { DUnitX refuses an option it does not know. This one is read by TAppDataCore.Create, so here it does nothing }
      TOptionsRegistry.RegisterOption<Boolean>(SwitchUnattended.Substring(2), '', 'Show no LightSaber message box (always on in this program)',
        procedure(Value: Boolean)
        begin
        end).HasValue:= FALSE;

      // Check command line options
      TDUnitX.CheckCommandLine;

      // This runner's tests read no fixture folder. Add one here when a test starts to read sample files from disk.
      FixturesMissing([]);

      {$IFDEF DEBUG}
      { Off by default: with it on, a test that leaves bytes allocated is reported as leaked instead of passed }
      if System.SysUtils.GetEnvironmentVariable('LIGHTSABER_LEAKCOUNT') = '1' then
       begin
         RegisterLeakCounter;
         System.Writeln('Leak count per test: ON (LIGHTSABER_LEAKCOUNT=1)');
       end;
      {$ENDIF}

      // Create the test runner
      runner := TDUnitX.CreateRunner;

      // Add loggers
      logger := TDUnitXConsoleLogger.Create(True);
      runner.AddLogger(logger);

      // Generate NUnit compatible XML results
      nunitLogger := TDUnitXXMLNUnitFileLogger.Create(TDUnitX.Options.XMLOutputFile);
      runner.AddLogger(nunitLogger);

      runner.FailsOnNoAsserts := TRUE;

      // Run tests
      results := runner.Execute;
      if not results.AllPassed then
        System.ExitCode := EXIT_ERRORS;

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
    FreeAndNil(AppDataCore);
  END;
end.
