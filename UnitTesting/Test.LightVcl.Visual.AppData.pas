unit Test.LightVcl.Visual.AppData;

{=============================================================================================================
   2026.11.22
   Unit tests for LightVcl.Visual.AppData.pas
   Tests TAppData - VCL-specific application data management, form creation, version info, etc.

   Note: Some tests require a running VCL application context.
   Includes TestInsight support: define TESTINSIGHT in project options.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  Test.HiddenDesktop,
  System.SysUtils,
  System.IOUtils,
  System.Classes,
  Winapi.Windows,
  Winapi.Messages,
  Vcl.Forms,
  Vcl.Controls,
  LightCore.AppData,
  LightVcl.Visual.AppData;

type
  { A form whose window class carries AppData.SingleInstClassName, as a single-instance main form does }
  TSingleInstForm = class(TForm)
  protected
    procedure CreateParams(VAR Params: TCreateParams); override;
  end;

  { Gives the fixture access to the protected TAppData.mainWindowHook }
  TAppDataHookAccess = class(TAppData);

  [TestFixture]
  TTestAppDataVcl = class
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { Version Info Tests }
    [Test]
    procedure TestGetVersionInfo;

    [Test]
    procedure TestGetVersionInfo_NoBuildNo;

    [Test]
    procedure TestGetVersionInfo_WithBuildNo;

    [Test]
    procedure TestGetVersionInfoV;

    [Test]
    procedure TestGetVersionInfoV_HasPrefix;

    [Test]
    procedure TestGetVersionInfoMajor;

    [Test]
    procedure TestGetVersionInfoMinor;

    { FormLog Tests }
    [Test]
    procedure TestFormLogExists;
    [Test]
    procedure TestFormLogRead_DoesNotShowIt;
    { No "FormLog is not the main form" test: TAppData.getGlobalLog asserts it itself on every read. }

    { Font Tests }
    [Test]
    procedure TestFont_AppliesToExistingForms;
    [Test]
    procedure TestFont_KeepsNoReferenceToTheGivenFont;

    { Hint Tests }
    [Test]
    procedure TestHintType_Off;

    [Test]
    procedure TestHintType_Tooltips;

    [Test]
    procedure TestHintType_StatusBar;

    [Test]
    procedure TestHintType_ReachesExistingForms;

    [Test]
    procedure TestHideHint_SetGet;

    { Single Instance Tests }
    [Test]
    procedure TestInstanceRunning;

    [Test]
    procedure TestSingleInstClassName_NotEmpty;

    [Test]
    procedure TestSetSingleInstanceName;

    { App Control Tests }
    [Test]
    procedure TestMinimize;

    [Test]
    procedure TestRestoreMessage_LeavesAFormThatIsHiddenOnPurpose;

    [WindowTest]
    procedure TestRestore;

    { Startup Tests }
    [Test]
    procedure TestRunSelfAtStartUp_Disable;

    { Uninstaller Registry Tests }
    [Test]
    procedure TestReadAppDataFolder_Empty;

    [Test]
    procedure TestReadInstallationFolder_Empty;

    { RegisterUninstaller's decision (UninstallEntryAction) }
    [Test]
    procedure TestUninstallEntry_InstalledWithUninstaller_Writes;
    [Test]
    procedure TestUninstallEntry_InstalledWithoutUninstaller_Leaves;
    [Test]
    procedure TestUninstallEntry_RunningFromSource_Removes;
    [Test]
    procedure TestUninstallEntry_OptedOut_RemovesEvenBesideAnUninstaller;
    [Test]
    procedure TestUninstallEntry_OptedOut_RemovesWithoutUninstaller;
    [Test]
    procedure TestUninstallEntry_DefaultIsOptedIn;

    { The batch text of SelfDelete }
    [Test]
    procedure TestSelfDeleteBatch_ProtectedFolder_DeletesOnlyTheExe;
    [Test]
    procedure TestSelfDeleteBatch_OwnTempFolder_DeletesTheFolder;
    [Test]
    procedure TestSelfDeleteBatch_FolderNotAsked;

    { RaiseIfStillInitializing Tests }
    [Test]
    procedure TestRaiseIfStillInitializing_NotInitializing;

    [Test]
    procedure TestRaiseIfStillInitializing_WhenInitializing;
  end;

implementation

uses
  System.Win.Registry,
  Vcl.Graphics,
  LightVcl.Visual.LogForm;


procedure TTestAppDataVcl.Setup;
begin
  // Tests expect AppData to already be created by the test runner
end;

procedure TTestAppDataVcl.TearDown;
begin
  // Reset state if needed
  if AppData <> NIL
  then AppData.StartMinim:= FALSE;
end;


procedure TSingleInstForm.CreateParams(VAR Params: TCreateParams);
begin
  inherited CreateParams(Params);
  AppData.SetSingleInstanceName(Params);
end;


{ Version Info Tests
  This unit is linked by more than one test EXE, so the expected version is read from the running EXE itself.
  The routines under test go through LightCore.ExeVersion, which calls GetFileVersionInfo + VerQueryValue. The tests do not:
  they read the raw RT_VERSION resource of the EXE module and find VS_FIXEDFILEINFO by its signature.
  Tests_LightVcl.Visual.dproj gives its EXE the version 1.2.3.4 (four different numbers, so a routine that returns
  the wrong field fails), linked by the $R *.res line in Tests_LightVcl.Visual.dpr. That EXE must always take the real leg. }
CONST
  VersionedTestExe = 'Tests_LightVcl.Visual.exe';

{ Reads the four fields of VS_FIXEDFILEINFO of the running EXE. Returns FALSE when the EXE has no version resource.
  Layout: the DWORD signature $FEEF04BD, then dwStrucVersion, dwFileVersionMS (Major, Minor), dwFileVersionLS (Release, Build).
  https://learn.microsoft.com/en-us/windows/win32/api/verrsrc/ns-verrsrc-vs_fixedfileinfo }
function ReadExeVersion(OUT Major, Minor, Release, Build: Word): Boolean;
CONST
  FixedInfoSignature: Cardinal = $FEEF04BD;
  VersionResourceID = 1;   { The one VS_VERSION_INFO resource of a module }
VAR
  Stream: TResourceStream;
  Bytes: TBytes;
  Offset: Integer;
  Signature, VersionMS, VersionLS: Cardinal;
begin
  Major:= 0; Minor:= 0; Release:= 0; Build:= 0;
  if FindResource(MainInstance, MakeIntResource(VersionResourceID), RT_VERSION) = 0
  then EXIT(FALSE);

  Stream:= TResourceStream.CreateFromID(MainInstance, VersionResourceID, RT_VERSION);
  try
    SetLength(Bytes, Stream.Size);
    Stream.ReadBuffer(Bytes, Length(Bytes));
  finally
    FreeAndNil(Stream);
  end;

  { The structure is DWORD-aligned inside the resource }
  Offset:= 0;
  while Offset + 16 <= Length(Bytes) do
    begin
      Move(Bytes[Offset], Signature, SizeOf(Signature));
      if Signature = FixedInfoSignature then
        begin
          Move(Bytes[Offset + 8],  VersionMS, SizeOf(VersionMS));
          Move(Bytes[Offset + 12], VersionLS, SizeOf(VersionLS));
          Major  := HiWord(VersionMS);
          Minor  := LoWord(VersionMS);
          Release:= HiWord(VersionLS);
          Build  := LoWord(VersionLS);
          EXIT(TRUE);
        end;
      Inc(Offset, 4);
    end;
  Result:= FALSE;
end;

{ The text TAppData.GetVersionInfo must return for the running EXE. 'N/A' for an EXE without a version resource,
  which is refused in VersionedTestExe. }
function ExpectedVersionText(ShowBuildNo: Boolean): string;
VAR Major, Minor, Release, Build: Word;
begin
  if NOT ReadExeVersion(Major, Minor, Release, Build) then
    begin
      Assert.IsFalse(SameText(ExtractFileName(ParamStr(0)), VersionedTestExe), VersionedTestExe + ' must carry a version resource ($R *.res in its .dpr, VerInfo_* in its .dproj)');
      EXIT('N/A');
    end;

  Result:= IntToStr(Major)+ '.'+ IntToStr(Minor)+ '.'+ IntToStr(Release);
  if ShowBuildNo
  then Result:= Result+ '.'+ IntToStr(Build);
end;

{ Reads the version of the running EXE, or skips the test when the EXE has no version resource.
  The skip is refused in Tests_LightVcl.Visual.exe, which has one. }
procedure RequireExeVersion(OUT Major, Minor, Release, Build: Word);
begin
  if ReadExeVersion(Major, Minor, Release, Build)
  then EXIT;

  if SameText(ExtractFileName(ParamStr(0)), VersionedTestExe)
  then Assert.Fail(VersionedTestExe + ' must carry a version resource ($R *.res in its .dpr, VerInfo_* in its .dproj)')
  else Assert.Pass('No version resource in ' + ExtractFileName(ParamStr(0)));
end;

{ Called with no parameter: the default must be "no build number" }
procedure TTestAppDataVcl.TestGetVersionInfo;
begin
  Assert.AreEqual(ExpectedVersionText(FALSE), TAppData.GetVersionInfo, 'Version without build number, or N/A without a version resource');
end;

procedure TTestAppDataVcl.TestGetVersionInfo_NoBuildNo;
VAR Major, Minor, Release, Build: Word;
begin
  RequireExeVersion(Major, Minor, Release, Build);
  Assert.AreEqual(IntToStr(Major)+ '.'+ IntToStr(Minor)+ '.'+ IntToStr(Release), TAppData.GetVersionInfo(False), 'Version without build number');
end;

procedure TTestAppDataVcl.TestGetVersionInfo_WithBuildNo;
VAR Major, Minor, Release, Build: Word;
begin
  RequireExeVersion(Major, Minor, Release, Build);
  Assert.AreEqual(IntToStr(Major)+ '.'+ IntToStr(Minor)+ '.'+ IntToStr(Release)+ '.'+ IntToStr(Build), TAppData.GetVersionInfo(True), 'Version with build number');
end;

{ The leading space is part of the format: callers write AppName + GetVersionInfoV }
procedure TTestAppDataVcl.TestGetVersionInfoV;
begin
  Assert.AreEqual(' v'+ ExpectedVersionText(FALSE), TAppData.GetVersionInfoV, 'A space, a "v", then the version without build number');
end;

procedure TTestAppDataVcl.TestGetVersionInfoV_HasPrefix;
var
  Version: string;
begin
  Version:= TAppData.GetVersionInfoV;
  Assert.IsTrue(Pos('v', Version) > 0, 'GetVersionInfoV should contain "v" prefix');
end;

procedure TTestAppDataVcl.TestGetVersionInfoMajor;
VAR Major, Minor, Release, Build: Word;
begin
  RequireExeVersion(Major, Minor, Release, Build);
  Assert.AreEqual(Integer(Major), Integer(AppData.GetVersionInfoMajor), 'Major version');
end;

procedure TTestAppDataVcl.TestGetVersionInfoMinor;
VAR Major, Minor, Release, Build: Word;
begin
  RequireExeVersion(Major, Minor, Release, Build);
  Assert.AreEqual(Integer(Minor), Integer(AppData.GetVersionInfoMinor), 'Minor version');
end;


{ FormLog Tests }

procedure TTestAppDataVcl.TestFormLogExists;
begin
  // Accessing FormLog creates it if needed
  Assert.IsNotNull(AppData.FormLog, 'FormLog should be created on access');
end;


{ Only an explicit FormLog.Show shows the log form: no read of the property does, the first or a later one.
  Hide first, because an error logged by another test may have shown it (ShowLogOnError). }
procedure TTestAppDataVcl.TestFormLogRead_DoesNotShowIt;
var
  Log: TfrmRamLog;
begin
  Log:= AppData.FormLog;
  Log.Hide;
  Assert.IsTrue(AppData.FormLog = Log, 'Every read must give the same form');
  Assert.IsTrue(AppData.FormLog = Log, 'Every read must give the same form');
  Assert.IsFalse(Log.Visible, 'A read of FormLog must not show the log form');
end;


{ Font Tests }

{ setFont stores the first font; from the second assignment on it also copies the font to every existing form.
  The main form's font is used, because setGuiProperties gives AppData exactly that font in a real program, and it lives until the runner ends. }
procedure TTestAppDataVcl.TestFont_AppliesToExistingForms;
var
  Form: TForm;
  MainFont: TFont;
begin
  Assert.IsNotNull(Application.MainForm, 'The test runner must create a main form');
  MainFont:= Application.MainForm.Font;

  AppData.Font:= MainFont;   { First assignment (or a repeat, if another test ran first) }
  Assert.AreSame(TObject(MainFont), TObject(AppData.Font),'AppData.Font must hold the font it was given');

  Form:= TForm.CreateNew(NIL);
  try
    Form.Font.Size:= MainFont.Size + 7;
    AppData.Font:= MainFont;   { Second assignment: must reach the existing form }
    Assert.AreEqual(MainFont.Size, Form.Font.Size, 'An existing form must get the AppData font');
  finally
    FreeAndNil(Form);
  end;
end;


{ The caller may free its font right after the assignment: a settings window does it when it closes.
  So AppData.Font must never be the object that the caller gave, and a font that the main form gets directly must be visible in AppData.Font too. }
procedure TTestAppDataVcl.TestFont_KeepsNoReferenceToTheGivenFont;
var
  Given, Original: TFont;
begin
  Assert.IsNotNull(Application.MainForm, 'The test runner must create a main form');
  AppData.Font:= Application.MainForm.Font;   { A first assignment, if no other test made one }

  Original:= TFont.Create;
  Given:= TFont.Create;
  try
    Original.Assign(Application.MainForm.Font);
    Given.Assign(Original);
    Given.Name:= 'Georgia';
    Given.Size:= Original.Size + 3;

    AppData.Font:= Given;
    Assert.AreNotSame(TObject(Given), TObject(AppData.Font), 'AppData.Font must not be the object of the caller');
    FreeAndNil(Given);

    Assert.AreEqual('Georgia', AppData.Font.Name, 'The name of the chosen font');
    Assert.AreEqual(Original.Size + 3, AppData.Font.Size, 'The size of the chosen font');

    Application.MainForm.Font.Size:= Original.Size + 5;
    Assert.AreEqual(Original.Size + 5, AppData.Font.Size, 'AppData.Font must follow the font of the main form');
  finally
    AppData.Font:= Original;
    FreeAndNil(Given);
    FreeAndNil(Original);
  end;
end;


{ Hint Tests }

procedure TTestAppDataVcl.TestHintType_Off;
begin
  AppData.HintType:= htOff;
  Assert.AreEqual(htOff, AppData.HintType);
  Assert.IsFalse(Application.ShowHint, 'ShowHint should be FALSE when HintType is htOff');
end;

procedure TTestAppDataVcl.TestHintType_Tooltips;
begin
  AppData.HintType:= htOff;
  Assert.IsFalse(Application.ShowHint, 'Precondition: htOff turns ShowHint off');

  AppData.HintType:= htTooltips;
  Assert.AreEqual(htTooltips, AppData.HintType);
  Assert.IsTrue(Application.ShowHint, 'ShowHint should be TRUE when HintType is htTooltips');
end;

procedure TTestAppDataVcl.TestHintType_StatusBar;
begin
  AppData.HintType:= htOff;
  Assert.IsFalse(Application.ShowHint, 'Precondition: htOff turns ShowHint off');

  AppData.HintType:= htStatBar;
  Assert.AreEqual(htStatBar, AppData.HintType);
  Assert.IsTrue(Application.ShowHint, 'ShowHint should be TRUE when HintType is htStatBar');
end;

{ A form that already exists must follow HintType. Its controls inherit ShowHint from it, so a form left at FALSE shows no tooltip even with Application.ShowHint = TRUE (the BioniX bug of 2026.09). The test runner's main form is created before the tests run. }
procedure TTestAppDataVcl.TestHintType_ReachesExistingForms;
begin
  Assert.IsNotNull(Application.MainForm, 'The test runner must create a main form');

  AppData.HintType:= htOff;
  Assert.IsFalse(Application.MainForm.ShowHint, 'An existing form must get ShowHint = FALSE when HintType is htOff');

  AppData.HintType:= htTooltips;
  Assert.IsTrue(Application.MainForm.ShowHint, 'An existing form must get ShowHint = TRUE back when HintType is htTooltips');
end;

procedure TTestAppDataVcl.TestHideHint_SetGet;
begin
  AppData.HideHint:= 3000;
  Assert.AreEqual(3000, AppData.HideHint);
  Assert.AreEqual(3000, Application.HintHidePause, 'HintHidePause should match HideHint');
end;


{ Single Instance Tests }

{ The runner's main form is a plain TForm, so no window carries SingleInstClassName until the test creates one }
procedure TTestAppDataVcl.TestInstanceRunning;
var
  Form: TSingleInstForm;
begin
  Assert.IsFalse(AppData.InstanceRunning, 'No window with the single-instance class name exists yet');

  Form:= TSingleInstForm.CreateNew(NIL);
  try
    Form.HandleNeeded;
    Assert.IsTrue(AppData.InstanceRunning, 'A window with the single-instance class name exists now');
  finally
    FreeAndNil(Form);
  end;

  Assert.IsFalse(AppData.InstanceRunning, 'The window was destroyed');
end;

{ Both runners that link this unit (Tests_LightVcl.Visual.dpr and BioniX's Tests_BioniX.dpr) create AppData with an empty
  WindowClassName, and then TAppDataCore.Create must fall back to the app name }
procedure TTestAppDataVcl.TestSingleInstClassName_NotEmpty;
begin
  Assert.IsNotEmpty(AppData.AppName, 'Precondition: the runner gave AppData a name');
  Assert.AreEqual(AppData.AppName, AppData.SingleInstClassName, 'Without a window class name, the class name must be the app name');
end;

procedure TTestAppDataVcl.TestSetSingleInstanceName;
var
  Params: TCreateParams;
begin
  FillChar(Params, SizeOf(Params), 0);
  AppData.SetSingleInstanceName(Params);
  Assert.AreEqual(AppData.SingleInstClassName, string(Params.WinClassName));
end;


{ App Control Tests }

procedure TTestAppDataVcl.TestMinimize;
begin
  // Just verify it doesn't raise an exception
  // (Actual minimize may not be visible in test environment)
  AppData.Minimize;
  Assert.IsTrue(AppData.StartMinim, 'StartMinim should be TRUE after Minimize');
end;

{ Only a form that TAppData.Run kept hidden may be shown by the hook. This runner never calls Run, so its hidden main form must stay hidden.
  The other half needs Application.Run, so no unit test can reach it: it was tested with a program started with StartMinim=1. }
procedure TTestAppDataVcl.TestRestoreMessage_LeavesAFormThatIsHiddenOnPurpose;
var
  Msg: TMessage;
begin
  Assert.IsNotNull(Application.MainForm, 'The test runner must create a main form');
  Assert.IsFalse(Application.MainForm.Visible, 'Precondition: the main form of the runner is hidden');
  Msg:= Default(TMessage);
  Msg.Msg:= WM_SYSCOMMAND;
  Msg.WParam:= SC_RESTORE;
  Assert.IsFalse(TAppDataHookAccess(AppData).mainWindowHook(Msg), 'The application window must still handle the message');
  Assert.IsFalse(Application.MainForm.Visible, 'The hidden main form must stay hidden');
end;


procedure TTestAppDataVcl.TestRestore;
begin
  // Restore requires MainForm to exist
  if Application.MainForm <> NIL then
  begin
    AppData.StartMinim:= TRUE;
    TRY
      AppData.Restore;
      Assert.IsFalse(AppData.StartMinim, 'StartMinim should be FALSE after Restore');
      Assert.IsTrue(Application.MainForm.Visible, 'Restore must show the main form');
    FINALLY
      Application.MainForm.Visible:= FALSE;   { The runner hides it. Left visible, it breaks TestScrollToBottom of Test.LightVcl.Visual.RichEdit }
    END;
  end
  else
    Assert.Pass('Skipped: MainForm not available');
end;


{ Startup Tests }

{ Disabling is safe: it only deletes the value of this EXE under HKCU\...\Run, which the test runner never writes }
procedure TTestAppDataVcl.TestRunSelfAtStartUp_Disable;
var
  Reg: TRegistry;
begin
  Assert.IsTrue(AppData.RunSelfAtStartUp(False), 'HKCU\Software\Microsoft\Windows\CurrentVersion\Run must open');

  Reg:= TRegistry.Create(KEY_READ);
  try
    Reg.RootKey:= HKEY_CURRENT_USER;
    Assert.IsTrue(Reg.OpenKeyReadOnly('\Software\Microsoft\Windows\CurrentVersion\Run'), 'The Run key must exist');
    Assert.IsFalse(Reg.ValueExists(TPath.GetFileNameWithoutExtension(ParamStr(0))), 'No autostart value may remain for this EXE');
    Reg.CloseKey;
  finally
    FreeAndNil(Reg);
  end;
end;


{ Uninstaller Registry Tests }

{ The uninstaller reads two values from HKCU\Software\CubicDesign\<AppName>: 'App data path' and 'Install path'
  (TAppData.writeAppDataFolder / writeInstallationFolder write them). The tests write both values for a unique test
  app name, so a routine that reads the wrong key or the wrong value name fails, then delete the test key. }
CONST
  UninstallerKey  = '\Software\CubicDesign\';
  TestAppDataPath = 'C:\LightSaberTest\AppData\';
  TestInstallPath = 'C:\LightSaberTest\Install\';

function WriteUninstallerValues: string;
VAR Reg: TRegistry;
begin
  Result:= 'LightSaberTest_' + TGUID.NewGuid.ToString;
  Reg:= TRegistry.Create(KEY_READ OR KEY_WRITE);
  try
    Reg.RootKey:= HKEY_CURRENT_USER;
    Assert.IsTrue(Reg.OpenKey(UninstallerKey + Result, TRUE), 'Precondition: the test key must be created');
    Reg.WriteString('App data path', TestAppDataPath);
    Reg.WriteString('Install path',  TestInstallPath);
    Reg.CloseKey;
  finally
    FreeAndNil(Reg);
  end;
end;

procedure DeleteUninstallerValues(CONST TestApp: string);
VAR Reg: TRegistry;
begin
  Reg:= TRegistry.Create(KEY_ALL_ACCESS);
  try
    Reg.RootKey:= HKEY_CURRENT_USER;
    Reg.DeleteKey(UninstallerKey + TestApp);
  finally
    FreeAndNil(Reg);
  end;
end;

procedure TTestAppDataVcl.TestReadAppDataFolder_Empty;
var
  TestApp: string;
begin
  Assert.AreEqual('', AppData.ReadAppDataFolder('NonExistentAppXYZ123'), 'Non-existent app should return empty path');

  TestApp:= WriteUninstallerValues;
  try
    Assert.AreEqual(TestAppDataPath, AppData.ReadAppDataFolder(TestApp), 'Must read the "App data path" value of the app''s key');
  finally
    DeleteUninstallerValues(TestApp);
  end;
end;

procedure TTestAppDataVcl.TestReadInstallationFolder_Empty;
var
  TestApp: string;
begin
  Assert.AreEqual('', AppData.ReadInstallationFolder('NonExistentAppXYZ123'), 'Non-existent app should return empty path');

  TestApp:= WriteUninstallerValues;
  try
    Assert.AreEqual(TestInstallPath, AppData.ReadInstallationFolder(TestApp), 'Must read the "Install path" value of the app''s key');
  finally
    DeleteUninstallerValues(TestApp);
  end;
end;


{ RegisterUninstaller's decision, every case. RegisterUninstaller itself cannot be tested from here: this test EXE
  sits beside its .dpr, so RunningHome is TRUE and the routine always takes the "remove" branch.
  The expected answers come from the rules, not from the code:
  - an installed program with System\Uninstall.exe beside it gets its entry;
  - a program that ships no uninstaller (a small tool, the uninstaller's own Temp copy) touches nothing;
  - a run from the source folder removes the entry, so Windows never offers to uninstall the source folder;
  - a program that set RegistersUninstaller = FALSE (a screensaver inside another product's folder) never gets an entry,
    and loses the one an older build wrote. }
procedure TTestAppDataVcl.TestUninstallEntry_InstalledWithUninstaller_Writes;
begin
  Assert.AreEqual(Ord(ueWrite), Ord(TAppData.UninstallEntryAction(FALSE, TRUE, TRUE)));
end;

procedure TTestAppDataVcl.TestUninstallEntry_InstalledWithoutUninstaller_Leaves;
begin
  Assert.AreEqual(Ord(ueLeave), Ord(TAppData.UninstallEntryAction(FALSE, TRUE, FALSE)));
end;

procedure TTestAppDataVcl.TestUninstallEntry_RunningFromSource_Removes;
begin
  Assert.AreEqual(Ord(ueRemove), Ord(TAppData.UninstallEntryAction(TRUE, TRUE,  TRUE)),  'Source folder with an Uninstall.exe');
  Assert.AreEqual(Ord(ueRemove), Ord(TAppData.UninstallEntryAction(TRUE, TRUE,  FALSE)), 'Source folder without an Uninstall.exe');
  Assert.AreEqual(Ord(ueRemove), Ord(TAppData.UninstallEntryAction(TRUE, FALSE, TRUE)),  'Source folder, opted out');
end;

{ The screensaver case: bionixss.scr sits in the BioniX folder, beside System\Uninstall.exe of BioniX }
procedure TTestAppDataVcl.TestUninstallEntry_OptedOut_RemovesEvenBesideAnUninstaller;
begin
  Assert.AreEqual(Ord(ueRemove), Ord(TAppData.UninstallEntryAction(FALSE, FALSE, TRUE)), 'An opted-out program must never write an entry, even beside an Uninstall.exe');
end;

procedure TTestAppDataVcl.TestUninstallEntry_OptedOut_RemovesWithoutUninstaller;
begin
  Assert.AreEqual(Ord(ueRemove), Ord(TAppData.UninstallEntryAction(FALSE, FALSE, FALSE)), 'An opted-out program must remove the entry an older build wrote');
end;

{ Every other LightSaber program must keep its behaviour: the switch starts TRUE }
procedure TTestAppDataVcl.TestUninstallEntry_DefaultIsOptedIn;
begin
  Assert.IsTrue(AppData.RegistersUninstaller, 'RegistersUninstaller must be TRUE unless the DPR sets it to FALSE');
end;


 
 



{ In the test runner Initializing stays TRUE: the startup sequence that calls EndInitialization never runs, and this
  fixture has no way to set it back to TRUE (FInitializing is protected; only a descendant class can write it, as
  Test.LightVcl.Visual.AppDataForm does), so ending the initialization here would break the rest of the run. The guard is "(AppData <> NIL) AND AppData.Initializing", so the
  not-raising path is reached through its other half: no AppData. AppData is put back before anything else runs. }
procedure TTestAppDataVcl.TestRaiseIfStillInitializing_NotInitializing;
var
  SavedAppData: TAppData;
begin
  Assert.IsTrue(TAppData.Initializing, 'Precondition: the runner is still initializing');

  SavedAppData:= AppData;
  AppData:= NIL;
  try
    Assert.WillNotRaiseAny(
      procedure
      begin
        TAppData.RaiseIfStillInitializing;
      end,
      'With no AppData there is no application that is still initializing');
  finally
    AppData:= SavedAppData;
  end;

  Assert.WillRaise(
    procedure
    begin
      TAppData.RaiseIfStillInitializing;
    end, Exception, 'With AppData back, the guard must raise again');
end;


{ These tests only read the text of the batch file. No test may call SelfDelete: it deletes the running EXE and ends the program }
procedure TTestAppDataVcl.TestSelfDeleteBatch_ProtectedFolder_DeletesOnlyTheExe;
CONST
  Protected: array[0..2] of string = ('C:\Windows\', 'C:\', 'C:\Projects\');
var
  Folder, Batch, Refusal: string;
begin
  for Folder in Protected do
   begin
    Batch:= TAppData.SelfDeleteBatch(Folder, TRUE, Refusal);
    Assert.IsTrue(Pos('rd /s', Batch) = 0,     Folder + ': the folder must not be deleted');
    Assert.IsTrue(Pos('del "%~1"', Batch) > 0, Folder + ': the EXE is still deleted');
    Assert.AreNotEqual('', Refusal,            Folder + ': the reason goes into the log');
   end;
end;


{ The folder in which an uninstaller runs: a folder of its own inside the Temp folder }
procedure TTestAppDataVcl.TestSelfDeleteBatch_OwnTempFolder_DeletesTheFolder;
var
  Batch, Refusal: string;
begin
  Batch:= TAppData.SelfDeleteBatch(IncludeTrailingPathDelimiter(TPath.GetTempPath) + 'My program\', TRUE, Refusal);
  Assert.IsTrue(Pos('rd /s /q "%~2"', Batch) > 0, 'The folder is deleted');
  Assert.IsTrue(Pos('del "%~1"', Batch) > 0, 'The EXE is deleted');
  Assert.AreEqual('', Refusal);
end;


procedure TTestAppDataVcl.TestSelfDeleteBatch_FolderNotAsked;
var
  Batch, Refusal: string;
begin
  Batch:= TAppData.SelfDeleteBatch('C:\Windows\', FALSE, Refusal);
  Assert.IsTrue(Pos('rd /s', Batch) = 0);
  Assert.AreEqual('', Refusal, 'Nobody asked to delete the folder, so nothing is refused');
end;


procedure TTestAppDataVcl.TestRaiseIfStillInitializing_WhenInitializing;
begin
  { In the test runner, Initializing is TRUE because we only call TAppData.Create
    without completing the full app startup. Verify the method raises as expected. }
  Assert.IsTrue(TAppData.Initializing, 'In test runner, Initializing should be TRUE');
  Assert.WillRaise(
    procedure
    begin
      TAppData.RaiseIfStillInitializing;
    end, Exception);
end;


initialization
  TDUnitX.RegisterTestFixture(TTestAppDataVcl);

end.
