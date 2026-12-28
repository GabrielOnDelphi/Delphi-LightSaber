unit Test.FormReminder;

{=============================================================================================================
   Unit tests for FormReminder.pas
   Tests TfrmReminder - the countdown timer/reminder form.

   Note: These tests focus on form creation, timer logic, and event handling.
   System operations (sleep, shutdown, file execution) are not tested
   to avoid side effects during automated testing.

   Includes TestInsight support: define TESTINSIGHT in project options.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  Vcl.Forms,
  Vcl.Controls,
  Vcl.StdCtrls,
  Vcl.ExtCtrls,
  Vcl.Graphics;

type
  [TestFixture]
  TTestFormReminder = class
  private
    FTestForm: TObject;
    FAdvanceCount: Integer;
    FTimeUpCount: Integer;
    procedure CleanupForm;
    procedure OnAdvanceHandler(Sender: TObject);
    procedure OnTimeUpHandler(Sender: TObject);
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { Constants Tests }
    [Test]
    procedure TestConstant_TimerActiveColor;

    [Test]
    procedure TestConstant_ReminderTextX;

    [Test]
    procedure TestConstant_ReminderTextY;

    [Test]
    procedure TestConstant_ReminderFontName;

    [Test]
    procedure TestConstant_ReminderFontSize;

    { Form Creation Tests }
    [Test]
    procedure TestFormClassExists;

    [Test]
    procedure TestFormCreate_Succeeds;

    [Test]
    procedure TestFormCreate_WithNilOwner;

    { Component Tests }
    [Test]
    procedure TestFormHasTimer;

    [Test]
    procedure TestFormHasStartButton;

    [Test]
    procedure TestFormHasStopButton;

    [Test]
    procedure TestFormHasResetButton;

    [Test]
    procedure TestFormHasRunButton;

    [Test]
    procedure TestFormHasTimeSpinEdit;

    [Test]
    procedure TestFormHasPathEdit;

    [Test]
    procedure TestFormHasMakeNoiseCheckbox;

    [Test]
    procedure TestFormHasRunOnceCheckbox;

    [Test]
    procedure TestFormHasRunFileRadio;

    [Test]
    procedure TestFormHasSleepRadio;

    [Test]
    procedure TestFormHasShutdownRadio;

    [Test]
    procedure TestFormHasExecuteGroupBox;

    [Test]
    procedure TestFormHasTimerGroupBox;

    { TimeLeft Property Tests }
    [Test]
    procedure TestTimeLeft_DefaultValue;

    [Test]
    procedure TestTimeLeft_CanBeSet;

    [Test]
    procedure TestTimeLeft_CanBeRead;

    { Initialize Tests }
    [Test]
    procedure TestInitialize_SetsOnTimeUp;

    [Test]
    procedure TestInitialize_SetsOnAdvance;

    [Test]
    procedure TestInitialize_AcceptsNilHandlers;

    { Timer Start/Stop Tests }
    [Test]
    procedure TestBtnStartClick_EnablesTimer;

    [Test]
    procedure TestBtnStopClick_DisablesTimer;

    [Test]
    procedure TestBtnResetClick_ResetsTimeLeft;

    { SpinTimeChange Tests }
    [Test]
    procedure TestSpnTimeChange_UpdatesTimeLeft;

    [Test]
    procedure TestSpnTimeChange_ConvertsMinutesToSeconds;

    { UpdateDisplay Tests }
    [Test]
    procedure TestUpdateDisplay_WhenTimerEnabled;

    [Test]
    procedure TestUpdateDisplay_WhenTimerDisabled;

    { Radio Button Tests }
    [Test]
    procedure TestRadRunFileClick_EnablesExecuteGroup;

    [Test]
    procedure TestRadSleepClick_DisablesExecuteGroup;

    { Event Handling Tests }
    [Test]
    procedure TestOnAdvance_CalledDuringTimerTick;

    [Test]
    procedure TestOnTimeUp_CalledWhenTimeReachesZero;

    { FormDestroy Tests }
    [Test]
    procedure TestFormDestroy_DisablesTimer;

    { Button Click Tests }
    [Test]
    procedure TestBtnRunClick_NoExceptionWithEmptyPath;

    [Test]
    procedure TestBtnRunClick_RaisesOnMissingFile;

    { Layout Tests }
    [Test]
    procedure TestBtnRun_CaptionFitsInButton;

    [Test]
    procedure TestLblInterval_TextFitsInTimerGroup;

    [Test]
    procedure TestSpnTime_DoesNotCoverTheLabel;

    [Test]
    procedure TestEdtPath_TextIsNotCut;

    { Missing file Tests }
    [Test]
    procedure TestTimeUp_MissingFile_DoesNotRaise_RepeatGoesOn;

    { Saved settings Tests }
    [Test]
    procedure TestSettings_AreRemembered_TimerStaysOff;

  end;

implementation

uses
  System.StrUtils,
  LightCore.AppData,
  LightVcl.Visual.AppData,
  FormReminder;

CONST
  RunPrefix = 'LightSaberTest_';   { The AppName of the saved settings test starts with it, and so does the name of its folder }

type
  { Gives the fixture write access to the protected class vars TAppDataCore.FAppName and FInitializing }
  TAppDataCoreAccess = class(TAppDataCore);

  { Gives the fixture access to the protected method DoShow }
  TReminderAccess = class(TfrmReminder);


{ BioniX creates the window with TfrmReminder.Create and Initialize, hides it at each close and frees it at the end.
  The window is opened and closed twice: the settings of the second opening must be on disk.
  No window appears: DoShow is what the VCL calls when a form is shown, CloseQuery is what it calls when the user closes it.
  AppName gets a value unique to the run, so the INI file goes into a folder that only this test created.
  Initializing stays TRUE in a test runner, and a TLightForm saves nothing while it is TRUE, so the test ends it for its own duration. }
procedure TTestFormReminder.TestSettings_AreRemembered_TimerStaysOff;
CONST
  SomeFile = 'C:\Some folder\Wake up.mp3';
VAR
  OldAppName, Folder, IniPath: string;
  WasInitializing: Boolean;
  Form, Reloaded: TfrmReminder;
begin
  OldAppName     := TAppDataCore.AppName;
  WasInitializing:= TAppDataCore.Initializing;
  Folder  := '';
  IniPath := '';
  Form    := NIL;
  Reloaded:= NIL;
  TAppDataCoreAccess.FAppName:= RunPrefix+ StringReplace(StringReplace(TGUID.NewGuid.ToString, '{', '', []), '}', '', []);
  TRY
    VAR RunFolder:= IncludeTrailingPathDelimiter(TAppDataCore.AppDataFolder);
    Assert.IsFalse(DirectoryExists(RunFolder), 'Precondition: the folder of the run must not exist yet: '+ RunFolder);
    Assert.IsTrue(ForceDirectories(RunFolder), 'Precondition: the test must be able to create its folder: '+ RunFolder);
    Folder := RunFolder;   { Set only now: the cleanup deletes only inside a folder that this run created }
    IniPath:= TAppDataCore.IniFile;
    Assert.IsTrue(StartsText(Folder, IniPath), 'Precondition: the INI file must lie in the folder of the run: '+ IniPath);
    TAppDataCoreAccess.FInitializing:= FALSE;

    Form:= TfrmReminder.Create(NIL);
    Form.Initialize(NIL, NIL);
    Assert.AreEqual(60, Form.spnTime.Value, 'With no saved settings the interval keeps its default');
    Assert.IsTrue(Form.radSleep.Checked   , 'With no saved settings the action keeps its default');

    { First session. The form is freed before the next one is created: a second live form gets the name frmReminder_1, and so another section in the INI file }
    TReminderAccess(Form).DoShow;
    Form.spnTime.Value:= 25;
    Form.radShutDown.Checked:= TRUE;
    Assert.IsTrue(Form.CloseQuery, 'Precondition: the window accepts the close');
    FreeAndNil(Form);

    { Second session, after "Shutdown computer": the PC must not go off by itself }
    Form:= TfrmReminder.Create(NIL);
    Form.Initialize(NIL, NIL);
    Assert.AreEqual(25, Form.spnTime.Value , 'The interval must be remembered');
    Assert.IsTrue (Form.radShutDown.Checked, 'The action "Shutdown computer" must be remembered');
    Assert.IsFalse(Form.radSleep.Checked   , 'Only one action can be active');
    Assert.IsFalse(Form.Timer.Enabled      , 'The countdown must not start by itself');

    { The user opens and closes the window twice in this session }
    TReminderAccess(Form).DoShow;
    Form.spnTime.Value:= 12;
    Assert.IsTrue(Form.CloseQuery, 'Precondition: the window accepts the first close');
    TReminderAccess(Form).DoShow;
    Form.spnTime.Value:= 7;
    Form.radRunFile.Checked:= TRUE;
    Form.edtPath.Path:= SomeFile;
    Form.chkMakeNoise.Checked:= FALSE;
    Form.chkRunOnce.Checked:= FALSE;
    Assert.IsTrue(Form.CloseQuery, 'Precondition: the window accepts the second close');
    FreeAndNil(Form);

    { Third session }
    Reloaded:= TfrmReminder.Create(NIL);
    Reloaded.Initialize(NIL, NIL);
    Assert.AreEqual(7, Reloaded.spnTime.Value      , 'The second close must save the interval');
    Assert.IsTrue (Reloaded.radRunFile.Checked     , 'The action "Execute a file" must be remembered');
    Assert.IsFalse(Reloaded.radShutDown.Checked    , 'Only one action can be active');
    Assert.AreEqual(SomeFile, Reloaded.edtPath.Path, 'The file must be remembered');
    Assert.IsTrue (Reloaded.grpExecute.Enabled     , 'The file box must be usable when "Execute a file" is active');
    Assert.IsFalse(Reloaded.chkMakeNoise.Checked   , '"Make beep" must be remembered');
    Assert.IsFalse(Reloaded.chkRunOnce.Checked     , '"Run only once" must be remembered');
    Assert.IsFalse(Reloaded.Timer.Enabled          , 'The countdown must not start by itself');
  FINALLY
    { Freed before AppName comes back: a form that was not saved yet saves itself when it is freed }
    FreeAndNil(Reloaded);
    FreeAndNil(Form);
    TAppDataCoreAccess.FInitializing:= WasInitializing;
    TAppDataCoreAccess.FAppName:= OldAppName;

    { Deletes only the INI file and the folder of this run: the folder name must carry the prefix of this test }
    if (Folder <> '')
    AND (Pos(PathDelim+ RunPrefix, Folder) > 0) then
      begin
        if FileExists(IniPath)
        AND StartsText(Folder, IniPath)
        then System.SysUtils.DeleteFile(IniPath);
        RemoveDir(Folder);    { Removes the folder only when it is empty, so nothing the test did not write can go }
      end;
  END;
end;


{ The timer calls TimerTimer with no try..except on the way, so an exception here reaches the user as a crash box, at each interval in repeat mode.
  The preconditions keep this PC on: radSleep is checked in the DFM, and a tick with radSleep or radShutDown checked would put the PC to sleep or shut it down. }
procedure TTestFormReminder.TestTimeUp_MissingFile_DoesNotRaise_RepeatGoesOn;
var
  Form: TfrmReminder;
  MissingFile: string;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;
  Form.Initialize(NIL, OnTimeUpHandler);

  MissingFile:= 'C:\NonExistent_' + TGUID.NewGuid.ToString + '\File.txt';
  Assert.IsFalse(FileExists(MissingFile), 'Precondition: the file must not exist');

  Form.edtPath.Path:= MissingFile;
  Form.chkMakeNoise.Checked:= FALSE;
  Form.chkRunOnce.Checked  := FALSE;    { Repeat mode }
  Form.radRunFile.Checked  := TRUE;
  Form.radSleep.Checked    := FALSE;
  Form.radShutDown.Checked := FALSE;
  Form.spnTime.Value       := 5;
  Form.Timer.Enabled       := TRUE;
  Form.TimeLeft            := 1;        { The next tick reaches zero }

  Assert.IsTrue (Form.radRunFile.Checked , 'Precondition: the action is "Execute a file"');
  Assert.IsFalse(Form.radSleep.Checked   , 'Precondition: the tick must not put the PC to sleep');
  Assert.IsFalse(Form.radShutDown.Checked, 'Precondition: the tick must not shut down the PC');
  Assert.IsTrue (TAppDataCore.Unattended , 'Precondition: no message box, it would block the run');

  Assert.WillNotRaise(
    procedure
    begin
      Form.TimerTimer(Form);
    end);

  Assert.AreEqual(1, FTimeUpCount, 'OnTimeUp must be called');
  Assert.IsTrue(Form.Timer.Enabled, 'In repeat mode the timer must go on after a missing file');
  Assert.AreEqual(300, Form.TimeLeft, 'The next cycle must start with the whole interval');
end;


procedure TTestFormReminder.Setup;
begin
  Assert.IsNotNull(AppData, 'AppData must be initialized before running tests');
  FTestForm:= NIL;
  FAdvanceCount:= 0;
  FTimeUpCount:= 0;
end;


procedure TTestFormReminder.TearDown;
begin
  CleanupForm;
end;


procedure TTestFormReminder.CleanupForm;
var
  Form: TfrmReminder;
begin
  if FTestForm <> NIL then
    begin
      Form:= TfrmReminder(FTestForm);
      Form.Timer.Enabled:= FALSE;  // Ensure timer is stopped
      FreeAndNil(Form);
      FTestForm:= NIL;
    end;
end;


procedure TTestFormReminder.OnAdvanceHandler(Sender: TObject);
begin
  Inc(FAdvanceCount);
end;


procedure TTestFormReminder.OnTimeUpHandler(Sender: TObject);
begin
  Inc(FTimeUpCount);
end;


{ Constants Tests }

procedure TTestFormReminder.TestConstant_TimerActiveColor;
begin
  Assert.AreEqual(Cardinal($00C6E7C6), Cardinal(TIMER_ACTIVE_COLOR),
    'TIMER_ACTIVE_COLOR should be light green');
end;


procedure TTestFormReminder.TestConstant_ReminderTextX;
begin
  Assert.AreEqual(10, REMINDER_TEXT_X, 'REMINDER_TEXT_X should be 10');
end;


procedure TTestFormReminder.TestConstant_ReminderTextY;
begin
  Assert.AreEqual(10, REMINDER_TEXT_Y, 'REMINDER_TEXT_Y should be 10');
end;


procedure TTestFormReminder.TestConstant_ReminderFontName;
begin
  Assert.AreEqual('Segoe UI', REMINDER_FONT_NAME, 'REMINDER_FONT_NAME should be Segoe UI');
end;


procedure TTestFormReminder.TestConstant_ReminderFontSize;
begin
  Assert.AreEqual(30, REMINDER_FONT_SIZE, 'REMINDER_FONT_SIZE should be 30');
end;


{ Form Creation Tests }

procedure TTestFormReminder.TestFormClassExists;
begin
  Assert.IsNotNull(TfrmReminder, 'TfrmReminder class should exist');
end;


procedure TTestFormReminder.TestFormCreate_Succeeds;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form, 'Form creation should succeed');
end;


procedure TTestFormReminder.TestFormCreate_WithNilOwner;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Assert.IsNull(Form.Owner, 'Owner should be nil when created with nil');
end;


{ Component Tests }

procedure TTestFormReminder.TestFormHasTimer;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.Timer, 'Form should have Timer');
  Assert.IsTrue(Form.Timer is TTimer, 'Timer should be a TTimer');
end;


procedure TTestFormReminder.TestFormHasStartButton;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.btnStart, 'Form should have btnStart');
end;


procedure TTestFormReminder.TestFormHasStopButton;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.btnStop, 'Form should have btnStop');
end;


procedure TTestFormReminder.TestFormHasResetButton;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.btnReset, 'Form should have btnReset');
end;


procedure TTestFormReminder.TestFormHasRunButton;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.btnRun, 'Form should have btnRun');
end;


procedure TTestFormReminder.TestFormHasTimeSpinEdit;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.spnTime, 'Form should have spnTime');
end;


procedure TTestFormReminder.TestFormHasPathEdit;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.edtPath, 'Form should have edtPath');
end;


procedure TTestFormReminder.TestFormHasMakeNoiseCheckbox;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.chkMakeNoise, 'Form should have chkMakeNoise');
end;


procedure TTestFormReminder.TestFormHasRunOnceCheckbox;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.chkRunOnce, 'Form should have chkRunOnce');
end;


procedure TTestFormReminder.TestFormHasRunFileRadio;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.radRunFile, 'Form should have radRunFile');
end;


procedure TTestFormReminder.TestFormHasSleepRadio;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.radSleep, 'Form should have radSleep');
end;


procedure TTestFormReminder.TestFormHasShutdownRadio;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.radShutDown, 'Form should have radShutDown');
end;


procedure TTestFormReminder.TestFormHasExecuteGroupBox;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.grpExecute, 'Form should have grpExecute');
end;


procedure TTestFormReminder.TestFormHasTimerGroupBox;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.grpTimer, 'Form should have grpTimer');
end;


{ TimeLeft Property Tests }

procedure TTestFormReminder.TestTimeLeft_DefaultValue;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Assert.AreEqual(MaxInt, Form.TimeLeft, 'TimeLeft should default to MaxInt');
end;


procedure TTestFormReminder.TestTimeLeft_CanBeSet;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Form.TimeLeft:= 300;

  Assert.AreEqual(300, Form.TimeLeft, 'TimeLeft should be settable');
end;


procedure TTestFormReminder.TestTimeLeft_CanBeRead;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Form.TimeLeft:= 120;

  Assert.AreEqual(120, Form.TimeLeft, 'TimeLeft should be readable');
end;


{ Initialize Tests }

procedure TTestFormReminder.TestInitialize_SetsOnTimeUp;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Form.Initialize(NIL, OnTimeUpHandler);

  Assert.IsTrue(Assigned(Form.OnTimeUp), 'OnTimeUp should be assigned after Initialize');
end;


procedure TTestFormReminder.TestInitialize_SetsOnAdvance;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Form.Initialize(OnAdvanceHandler, NIL);

  Assert.IsTrue(Assigned(Form.OnAdvance), 'OnAdvance should be assigned after Initialize');
end;


procedure TTestFormReminder.TestInitialize_AcceptsNilHandlers;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  { Initialize should accept nil handlers }
  Assert.WillNotRaise(
    procedure
    begin
      Form.Initialize(NIL, NIL);
    end);
end;


{ Timer Start/Stop Tests }

procedure TTestFormReminder.TestBtnStartClick_EnablesTimer;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Form.Timer.Enabled:= FALSE;
  Form.btnStartClick(Form);

  Assert.IsTrue(Form.Timer.Enabled, 'btnStartClick should enable the timer');
end;


procedure TTestFormReminder.TestBtnStopClick_DisablesTimer;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Form.Timer.Enabled:= TRUE;
  Form.btnStopClick(Form);

  Assert.IsFalse(Form.Timer.Enabled, 'btnStopClick should disable the timer');
end;


procedure TTestFormReminder.TestBtnResetClick_ResetsTimeLeft;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Form.spnTime.Value:= 5;  // 5 minutes
  Form.TimeLeft:= 10;  // Some arbitrary value
  Form.btnResetClick(Form);

  Assert.AreEqual(300, Form.TimeLeft, 'btnResetClick should reset TimeLeft to spnTime * 60');
end;


{ SpinTimeChange Tests }

procedure TTestFormReminder.TestSpnTimeChange_UpdatesTimeLeft;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Form.spnTime.Value:= 10;
  Form.spnTimeChange(Form);

  Assert.AreEqual(600, Form.TimeLeft, 'spnTimeChange should update TimeLeft');
end;


procedure TTestFormReminder.TestSpnTimeChange_ConvertsMinutesToSeconds;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Form.spnTime.Value:= 1;  // 1 minute
  Form.spnTimeChange(Form);

  Assert.AreEqual(60, Form.TimeLeft, 'spnTimeChange should convert minutes to seconds');
end;


{ UpdateDisplay Tests }

procedure TTestFormReminder.TestUpdateDisplay_WhenTimerEnabled;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Form.Timer.Enabled:= TRUE;
  Form.TimeLeft:= 120;

  // Trigger display update via spnTimeChange (which calls UpdateDisplay)
  Form.spnTime.Value:= 2;
  Form.spnTimeChange(Form);

  Assert.IsTrue(Pos('Reminder in', Form.Caption) > 0,
    'Caption should show "Reminder in" when timer is enabled');
end;


procedure TTestFormReminder.TestUpdateDisplay_WhenTimerDisabled;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Form.Timer.Enabled:= FALSE;
  Form.btnStopClick(Form);

  Assert.AreEqual('Timer disabled!', Form.Caption,
    'Caption should show "Timer disabled!" when timer is disabled');
end;


{ Radio Button Tests }

procedure TTestFormReminder.TestRadRunFileClick_EnablesExecuteGroup;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Form.radRunFile.Checked:= TRUE;
  Form.radRunFileClick(Form);

  Assert.IsTrue(Form.grpExecute.Enabled,
    'Execute group should be enabled when Run File is selected');
end;


procedure TTestFormReminder.TestRadSleepClick_DisablesExecuteGroup;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Form.radRunFile.Checked:= FALSE;
  Form.radSleep.Checked:= TRUE;
  Form.radSleepClick(Form);

  Assert.IsFalse(Form.grpExecute.Enabled,
    'Execute group should be disabled when Sleep is selected');
end;


{ Event Handling Tests }

procedure TTestFormReminder.TestOnAdvance_CalledDuringTimerTick;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  FAdvanceCount:= 0;
  Form.Initialize(OnAdvanceHandler, NIL);
  Form.spnTime.Value:= 1;
  Form.TimeLeft:= 60;  // More than 0 so TimesUp is not triggered

  // Simulate timer tick
  Form.TimerTimer(Form);

  Assert.AreEqual(1, FAdvanceCount, 'OnAdvance should be called during timer tick');
end;


procedure TTestFormReminder.TestOnTimeUp_CalledWhenTimeReachesZero;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  FTimeUpCount:= 0;
  Form.Initialize(NIL, OnTimeUpHandler);
  Form.spnTime.Value:= 1;
  Form.TimeLeft:= 1;  // Will reach 0 after one tick
  Form.chkRunOnce.Checked:= TRUE;  // Prevent repeat
  Form.chkMakeNoise.Checked:= FALSE;  // No sound
  Form.radRunFile.Checked:= FALSE;
  Form.radSleep.Checked:= FALSE;
  Form.radShutDown.Checked:= FALSE;

  // Simulate timer tick - should trigger TimesUp
  Form.TimerTimer(Form);

  Assert.AreEqual(1, FTimeUpCount, 'OnTimeUp should be called when time reaches zero');
end;


{ FormDestroy Tests }

procedure TTestFormReminder.TestFormDestroy_DisablesTimer;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Form.Timer.Enabled:= TRUE;
  Form.FormDestroy(Form);

  Assert.IsFalse(Form.Timer.Enabled, 'FormDestroy should disable the timer');
end;


{ Button Click Tests }

procedure TTestFormReminder.TestBtnRunClick_NoExceptionWithEmptyPath;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Form.edtPath.Path:= '';

  { btnRunClick should not raise exception with empty path }
  Assert.WillNotRaise(
    procedure
    begin
      Form.btnRunClick(Form);
    end);
end;


procedure TTestFormReminder.TestBtnRunClick_RaisesOnMissingFile;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Form.edtPath.Path:= 'C:\NonExistent\File.txt';

  { btnRunClick delegates to ExecuteFile, which raises on a missing file (LightVcl.Common.ExecuteShell) }
  Assert.WillRaise(
    procedure
    begin
      Form.btnRunClick(Form);
    end,
    Exception);
end;


{ Layout Tests }

{ The text is measured in the font that the button has at run time: the form has ParentFont = True, so the font is Application.DefaultFont, not the font of the DFM designer.
  The Finnish caption is the longest one in the language files of BioniX. }
procedure TTestFormReminder.TestBtnRun_CaptionFitsInButton;
const
  TextMargin      = 8;                   { Room for the button frame, left and right together, at 96 PPI }
  LongestCaption  = 'Juokse nyt pois';
var
  Form: TfrmReminder;
  Bmp: TBitmap;
  Needed, NeededLongest: Integer;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Bmp:= TBitmap.Create;
  try
    Bmp.Canvas.Font:= Form.btnRun.Font;
    Needed       := Bmp.Canvas.TextWidth(Form.btnRun.Caption) + TextMargin;
    NeededLongest:= Bmp.Canvas.TextWidth(LongestCaption)      + TextMargin;
  finally
    FreeAndNil(Bmp);
  end;

  Assert.IsTrue(Needed <= Form.btnRun.Width, 'The caption of btnRun needs ' + IntToStr(Needed) + ' px, the button has ' + IntToStr(Form.btnRun.Width));
  Assert.IsTrue(NeededLongest <= Form.btnRun.Width, 'The longest translation needs ' + IntToStr(NeededLongest) + ' px, the button has ' + IntToStr(Form.btnRun.Width));
end;


{ The label is inside grpTimer, which cuts what does not fit: the s of "minutes" was lost.
  The Portuguese text is the longest one in the language files of BioniX. }
procedure TTestFormReminder.TestLblInterval_TextFitsInTimerGroup;
const
  FrameMargin = 4;                       { Frame of the group box at the right, at 96 PPI }
  LongestText = 'Vou lembrar-me disso daqui a alguns minutos.';
var
  Form: TfrmReminder;

  procedure checkFits;
  begin
    Assert.IsTrue(Form.lblInterval.Left + Form.lblInterval.Width + FrameMargin <= Form.grpTimer.Width,
      'The text "' + Form.lblInterval.Caption + '" ends at ' + IntToStr(Form.lblInterval.Left + Form.lblInterval.Width) + ' px, the group box is ' + IntToStr(Form.grpTimer.Width) + ' px wide');
  end;

begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  checkFits;
  Form.lblInterval.Caption:= LongestText;      { AutoSize gives the label its new width }
  checkFits;
end;


{ The number box once stood over spaces typed into the text, so a translation ran under it. }
procedure TTestFormReminder.TestSpnTime_DoesNotCoverTheLabel;
var
  Form: TfrmReminder;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;

  Assert.AreEqual(0, Pos('  ', Form.lblInterval.Caption), 'No padding spaces in the caption');
  Assert.IsTrue(Form.spnTime.Left >= Form.lblInterval.Left + Form.lblInterval.Width, 'The number box covers the label');

  Form.lblInterval.Caption:= 'Vou lembrar-me disso daqui a alguns minutos.';
  Form.FormCreate(Form);                       { Places the box again, as after a translation }
  Assert.IsTrue(Form.spnTime.Left >= Form.lblInterval.Left + Form.lblInterval.Width, 'The number box covers a long translation');
  Assert.IsTrue(Form.spnTime.Left + Form.spnTime.Width <= Form.grpTimer.Width, 'The number box leaves the group box');
end;


{ The edit box fills the path control. With a path control that is too low, the lower part of the text was cut. }
procedure TTestFormReminder.TestEdtPath_TextIsNotCut;
var
  Form: TfrmReminder;
  Edit: TControl;
  Bmp: TBitmap;
  Needed, i: Integer;
begin
  Form:= TfrmReminder.Create(NIL);
  FTestForm:= Form;
  Form.HandleNeeded;
  Form.edtPath.HandleNeeded;                   { Aligns the controls inside the path control }

  Edit:= NIL;
  for i:= 0 to Form.edtPath.ControlCount - 1 do
    if Form.edtPath.Controls[i] is TCustomEdit
    then Edit:= Form.edtPath.Controls[i];
  Assert.IsNotNull(Edit, 'edtPath has no edit box');

  Bmp:= TBitmap.Create;
  try
    Bmp.Canvas.Font:= Form.edtPath.Font;
    Needed:= Bmp.Canvas.TextHeight('Wgj') + 2; { 2 = border, top and bottom }
  finally
    FreeAndNil(Bmp);
  end;

  Assert.IsTrue(Needed <= Edit.Height, 'The text needs ' + IntToStr(Needed) + ' px, the edit box is ' + IntToStr(Edit.Height) + ' px high');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestFormReminder);

end.
