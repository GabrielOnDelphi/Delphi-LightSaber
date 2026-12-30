program Tests_LightVcl.Visual;

{=====================================================
   Tests for units in the LightVcl.Visual.dpk package.
   This package contains VCL visual controls and the TAppData class.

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
  Test.HiddenDesktop in 'Test.HiddenDesktop.pas',
  { Source units }
  LightCore.AppData,
  LightVcl.Visual.AppData in '..\FrameVCL\LightVcl.Visual.AppData.pas',
  LightVcl.Visual.AppDataForm in '..\FrameVCL\LightVcl.Visual.AppDataForm.pas',
  LightVcl.Visual.LogForm in '..\FrameVCL\LightVcl.Visual.LogForm.pas',
  LightVcl.Visual.ActivityIndicator in '..\FrameVCL\LightVcl.Visual.ActivityIndicator.pas',
  LightVcl.Graph.Util in '..\FrameVCL\LightVcl.Graph.Util.pas',
  { Test units }
  Test.LightVcl.Visual.AppData in 'Test.LightVcl.Visual.AppData.pas',
  Test.LightVcl.Visual.AppDataForm in 'Test.LightVcl.Visual.AppDataForm.pas',
  Test.LightVcl.Visual.LogForm in 'Test.LightVcl.Visual.LogForm.pas',
  Test.LightVcl.Visual.ActivityIndicator in 'Test.LightVcl.Visual.ActivityIndicator.pas',
  LightVcl.Visual.CalendarCanvas in '..\FrameVCL\LightVcl.Visual.CalendarCanvas.pas',
  Test.LightVcl.Visual.CalendarCanvas in 'Test.LightVcl.Visual.CalendarCanvas.pas',
  LightVcl.Visual.CheckBox in '..\FrameVCL\LightVcl.Visual.CheckBox.pas',
  Test.LightVcl.Visual.CheckBox in 'Test.LightVcl.Visual.CheckBox.pas',
  LightVcl.Visual.RadioButton in '..\FrameVCL\LightVcl.Visual.RadioButton.pas',
  Test.LightVcl.Visual.RadioButton in 'Test.LightVcl.Visual.RadioButton.pas',
  LightVcl.Visual.Edit in '..\FrameVCL\LightVcl.Visual.Edit.pas',
  LightVcl.Visual.LabelEdit in '..\FrameVCL\LightVcl.Visual.LabelEdit.pas',
  Test.LightVcl.Visual.Edit in 'Test.LightVcl.Visual.Edit.pas',
  LightVcl.Visual.ListBox in '..\FrameVCL\LightVcl.Visual.ListBox.pas',
  Test.LightVcl.Visual.ListBox in 'Test.LightVcl.Visual.ListBox.pas',
  LightVcl.Visual.Memo in '..\FrameVCL\LightVcl.Visual.Memo.pas',
  Test.LightVcl.Visual.Memo in 'Test.LightVcl.Visual.Memo.pas',
  LightVcl.Visual.MinimalPathLabel in '..\FrameVCL\LightVcl.Visual.MinimalPathLabel.pas',
  Test.LightVcl.Visual.MinimalPathLabel in 'Test.LightVcl.Visual.MinimalPathLabel.pas',
  LightVcl.Visual.Panel in '..\FrameVCL\LightVcl.Visual.Panel.pas',
  Test.LightVcl.Visual.Panel in 'Test.LightVcl.Visual.Panel.pas',
  LightVcl.Visual.FreeDiskSpace in '..\FrameVCL\LightVcl.Visual.FreeDiskSpace.pas',
  Test.LightVcl.Visual.FreeDiskSpace in 'Test.LightVcl.Visual.FreeDiskSpace.pas',
  LightCore.NoticeQueue in '..\LightCore.NoticeQueue.pas',
  LightVcl.Visual.StatusBarSlide in '..\FrameVCL\LightVcl.Visual.StatusBarSlide.pas',
  Test.LightVcl.Visual.StatusBarSlide in 'Test.LightVcl.Visual.StatusBarSlide.pas',
  LightVcl.Visual.PathEdit in '..\FrameVCL\LightVcl.Visual.PathEdit.pas',
  Test.LightVcl.Visual.PathEdit in 'Test.LightVcl.Visual.PathEdit.pas',
  LightVcl.Visual.RichEdit in '..\FrameVCL\LightVcl.Visual.RichEdit.pas',
  Test.LightVcl.Visual.RichEdit in 'Test.LightVcl.Visual.RichEdit.pas',
  LightVcl.Visual.RichEditResize in '..\FrameVCL\LightVcl.Visual.RichEditResize.pas',
  Test.LightVcl.Visual.RichEditResize in 'Test.LightVcl.Visual.RichEditResize.pas',
  LightVcl.Visual.RichLog in '..\FrameVCL\LightVcl.Visual.RichLog.pas',
  Test.LightVcl.Visual.RichLog in 'Test.LightVcl.Visual.RichLog.pas',
  LightVcl.Visual.RichLogTrack in '..\FrameVCL\LightVcl.Visual.RichLogTrack.pas',
  Test.LightVcl.Visual.RichLogTrack in 'Test.LightVcl.Visual.RichLogTrack.pas',
  LightVcl.Visual.RichLogUtils in '..\FrameVCL\LightVcl.Visual.RichLogUtils.pas',
  Test.LightVcl.Visual.RichLogUtils in 'Test.LightVcl.Visual.RichLogUtils.pas',
  LightVcl.Visual.Timer in '..\FrameVCL\LightVcl.Visual.Timer.pas',
  Test.LightVcl.Visual.Timer in 'Test.LightVcl.Visual.Timer.pas',
  LightVcl.Visual.ThumbViewerM in '..\FrameVCL\LightVcl.Visual.ThumbViewerM.pas',
  Test.LightVcl.Visual.ThumbViewerM in 'Test.LightVcl.Visual.ThumbViewerM.pas',
  LightCore.SvgShapes in '..\LightCore.SvgShapes.pas',
  LightVcl.Visual.SvgSpeedButton in '..\FrameVCL\LightVcl.Visual.SvgSpeedButton.pas',
  Test.LightVcl.Visual.SvgSpeedButton in 'Test.LightVcl.Visual.SvgSpeedButton.pas',
  LightVcl.Visual.SvgGlowButton in '..\FrameVCL\LightVcl.Visual.SvgGlowButton.pas',
  Test.LightVcl.Visual.SvgGlowButton in 'Test.LightVcl.Visual.SvgGlowButton.pas',
  LightVcl.Visual.ModalFrame in '..\FrameVCL\LightVcl.Visual.ModalFrame.pas',
  Test.LightVcl.Visual.ModalFrame in 'Test.LightVcl.Visual.ModalFrame.pas',
  LightVcl.Visual.SpinEdit in '..\FrameVCL\LightVcl.Visual.SpinEdit.pas',
  Test.LightVcl.Visual.SpinEdit in 'Test.LightVcl.Visual.SpinEdit.pas',
  LightVcl.Visual.StringGrid in '..\FrameVCL\LightVcl.Visual.StringGrid.pas',
  Test.LightVcl.Visual.StringGrid in 'Test.LightVcl.Visual.StringGrid.pas',
  LightVcl.Visual.TrackBar in '..\FrameVCL\LightVcl.Visual.TrackBar.pas',
  Test.LightVcl.Visual.TrackBar in 'Test.LightVcl.Visual.TrackBar.pas',
  LightVcl.Visual.Splitter in '..\FrameVCL\LightVcl.Visual.Splitter.pas',
  Test.LightVcl.Visual.Splitter in 'Test.LightVcl.Visual.Splitter.pas',
  LightVcl.Visual.MsgDispatcher in '..\FrameVCL\LightVcl.Visual.MsgDispatcher.pas',
  Test.LightVcl.Visual.MsgDispatcher in 'Test.LightVcl.Visual.MsgDispatcher.pas',
  LightCore.Math in '..\LightCore.Math.pas',
  LightCore.SortTable in '..\LightCore.SortTable.pas',
  LightVcl.Visual.SortTableGrid in '..\FrameVCL\LightVcl.Visual.SortTableGrid.pas',
  Test.LightVcl.Visual.SortTableGrid in 'Test.LightVcl.Visual.SortTableGrid.pas',
  LightVcl.Visual.SlideClock in '..\FrameVCL\LightVcl.Visual.SlideClock.pas',
  Test.LightVcl.Visual.SlideClock in 'Test.LightVcl.Visual.SlideClock.pas';

{$R *.res}   { The version resource that MSBuild builds from VerInfo_* in the .dproj; Test.LightVcl.Visual.AppData reads it }

{$IFNDEF TESTINSIGHT}
var
  runner: ITestRunner;
  results: IRunResults;
  logger: ITestLogger;
  nunitLogger: ITestLogger;
{$ENDIF}

var
  MainForm: TForm;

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
  ReportMemoryLeaksOnShutdown:= True;

  // Initialize AppData for tests that require it
  AppData:= TAppData.Create('LightVclVisualTests');
  TAppDataCore.Unattended:= TRUE;  { Nobody is at the keyboard: MesajGeneric returns 0 at once instead
                                     of putting a modal box on screen, and ShowModal/Show are bypassed.
                                     Without it one library routine that reports a failure with a box
                                     stops the whole run dead until somebody clicks it. }
  TRY

  // Create a dummy main form - required by AppData methods that access MainForm
  Application.CreateForm(TForm, MainForm);
  MainForm.Visible:= FALSE;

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
    FreeAndNil(MainForm);
    AppData.Free;    // DON'T use FreeAndNil — it nils the variable before the destructor runs, but form destructors (e.g. TfrmRamLog.SaveSettings) still need AppData during teardown. Same pattern as in LightVcl.Visual.AppData.pas finalization.
    AppData:= NIL;
  END;
end.
