program Tests_LightVcl.Forms;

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
  Test.HiddenDesktop in 'Test.HiddenDesktop.pas',
  LightCore.AppData,
  LightVcl.Visual.AppData in '..\FrameVCL\LightVcl.Visual.AppData.pas',
  Test.FormAbout in 'Test.FormAbout.pas',
  Test.FormAsyncMessage in 'Test.FormAsyncMessage.pas',
  Test.FormEmailComposer in 'Test.FormEmailComposer.pas',
  Test.FormEmailServer in 'Test.FormEmailServer.pas',
  Test.FormPower in 'Test.FormPower.pas',
  Test.FormProxyList in 'Test.FormProxyList.pas',
  Test.FormReminder in 'Test.FormReminder.pas',
  Test.FormRichLog in 'Test.FormRichLog.pas',
  Test.FormSettingsBase in 'Test.FormSettingsBase.pas',
  Test.FormSkinsDisk in 'Test.FormSkinsDisk.pas',
  Test.FormSkinsRes in 'Test.FormSkinsRes.pas',
  Test.FormSplashScreen in 'Test.FormSplashScreen.pas',
  Test.FormTranslatorIniEditor in 'Test.FormTranslatorIniEditor.pas',
  Test.FormTranslEditorBaseline in 'Test.FormTranslEditorBaseline.pas',
  Test.FormTranslSelector in 'Test.FormTranslSelector.pas',
  Test.FormUpdaterNotifier in 'Test.FormUpdaterNotifier.pas',
  Test.FormUpdaterRecEditor in 'Test.FormUpdaterRecEditor.pas',
  Test.FormUpdaterSettings in 'Test.FormUpdaterSettings.pas',
  Test.FormUniversalEula in 'Test.FormUniversalEula.pas',
  Test.FrameExplorer in 'Test.FrameExplorer.pas',
  Test.LightVcl.Common.Translate in 'Test.LightVcl.Common.Translate.pas',
  LightVcl.Common.IO in '..\FrameVCL\LightVcl.Common.IO.pas',
  FormAbout in '..\FrameVCL\FormAbout.pas',
  FormAsyncMessage in '..\FrameVCL\FormAsyncMessage.pas',
  FormEmailComposer in '..\FrameVCL\FormEmailComposer.pas',
  FormEmailServer in '..\FrameVCL\FormEmailServer.pas',
  FormPower in '..\FrameVCL\FormPower.pas',
  FormProxyList in '..\FrameVCL\FormProxyList.pas',
  FormReminder in '..\FrameVCL\FormReminder.pas',
  FormRichLog in '..\FrameVCL\FormRichLog.pas',
  FormSettingsBase in '..\FrameVCL\FormSettingsBase.pas' {frmSettingsBase},
  FormSkinsDisk in '..\FrameVCL\FormSkinsDisk.pas',
  FormSkinsRes in '..\FrameVCL\FormSkinsRes.pas',
  FormSplashScreen in '..\FrameVCL\FormSplashScreen.pas',
  FormTranslSelector in '..\FrameVCL\AutoTranslator\FormTranslSelector.pas',
  FormUpdaterNotifier in '..\FrameVCL\FormUpdaterNotifier.pas' {FrmUpdater},
  FormUpdaterRecEditor in '..\FrameVCL\FormUpdaterRecEditor.pas' {frmRecEditor},
  FormUpdaterSettings in '..\FrameVCL\FormUpdaterSettings.pas' {frmUpdaterSettings},
  ciUpdater in '..\ciUpdater.pas',
  ciUpdaterRec in '..\ciUpdaterRec.pas',
  FormUniversalEula in '..\FrameVCL\FormUniversalEula.pas',
  FrameExplorer in '..\FrameVCL\FrameExplorer.pas',
  LightVcl.Common.Translate in '..\FrameVCL\LightVcl.Common.Translate.pas';

{$IFNDEF TESTINSIGHT}
var
  runner: ITestRunner;
  results: IRunResults;
  logger: ITestLogger;
  nunitLogger: ITestLogger;
  MissingFixtures: Boolean;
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
  ReportMemoryLeaksOnShutdown := True;

  // Initialize AppData for tests that require it (e.g., FormAbout tests)
  AppData:= TAppData.Create('LightVclFormsTests');
  TAppData.Unattended:= TRUE;  // Nobody at the keyboard: bypass ShowModal/Show
  TRY

  // Create a dummy main form - required by AppData.CreateFormHidden.
  // Owned by Application, which frees it at shutdown. Do NOT free it here: Test.FormSkinsDisk frees
  // and recreates the main form to reach the "Application.MainForm = NIL" state that the skin
  // ordering guard needs, which would leave this variable dangling.
  Application.CreateForm(TForm, MainForm);
  MainForm.Visible:= FALSE;

{$IFDEF TESTINSIGHT}
  TestInsight.DUnitX.RunRegisteredTests;
{$ELSE}
  try
    // Check command line options
    TDUnitX.CheckCommandLine;

    // The fixtures this runner's tests read, relative to the EXE folder. Test.FormSkinsDisk copies this real style into the app's Skins folder.
    MissingFixtures:= FixturesMissing(['..\Demo\VCL\Template App 3 Full\System\Skins\CyanDusk.vsf']);

    // Create the test runner
    runner := TDUnitX.CreateRunner;

    // Add loggers
    logger := TDUnitXConsoleLogger.Create(True);
    runner.AddLogger(logger);

    // Generate NUnit compatible XML results
    nunitLogger := TDUnitXXMLNUnitFileLogger.Create(TDUnitX.Options.XMLOutputFile);
    runner.AddLogger(nunitLogger);

    { A [Test] with zero Assert calls is a fake test per CLAUDE.md "Fake Test Prevention", so the runner enforces it }
    runner.FailsOnNoAsserts := TRUE;

    // Run tests
    results := runner.Execute;
    if not results.AllPassed then
      System.ExitCode := EXIT_ERRORS;
    if MissingFixtures AND NOT AllowMissingFixtures
    then System.ExitCode:= EXIT_FIXTURES_MISSING;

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
