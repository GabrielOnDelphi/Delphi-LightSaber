unit Test.LightFmx.Common.AppData.Form;

{=============================================================================================================
   Unit tests for LightFmx.Common.AppData.Form.pas
   Tests TLightForm - FMX form with auto-save/load capabilities.

   Note: Form creation and GUI tests are limited because FMX requires a running Application.
         These tests focus on the testable non-GUI functionality.

   Includes TestInsight support: define TESTINSIGHT in project options.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  LightCore.AppData;

type
  [TestFixture]
  TTestLightForm = class
  private
    FOldUnattended: Boolean;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { CloseOnEscape Property Tests }
    [Test]
    procedure TestCloseOnEscape_DefaultValue;

    { FFormSaved Flag Tests }
    [Test]
    procedure TestSaved_InitialValue;

    { MainFormCaption Tests }
    [Test]
    procedure TestMainFormCaption_ExactText;

    [Test]
    procedure TestMainFormCaption_EmptyCaption;

    [Test]
    procedure TestMainFormCaption_WithCaption;
  end;

  { A save that raised (FormPreRelease or SaveForm) is tried again by the next close of the user only, never by the
    automatic saves: TAppData.Destroy (it calls saveBeforeExit) and the destructor of the form (TLightForm.saveBeforeExit).
    In FMX the close of the user reaches saveBeforeExit through Close -> DoClose. }
  [TestFixture]
  TTestLightFormFailedSave = class
  private
    FWasInitializing: Boolean;
    FCaughtClass: ExceptClass;    { The class of the exception that reached Application.OnException }
    procedure CatchException(Sender: TObject; E: Exception);
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestFailedSave_RetriedByNextUserClose_NotByAutomaticSave;

    [Test]
    procedure TestFailedSave_NotRetriedByDestructor;

    [Test]
    procedure TestFailedSave_ModalForm_RetriedByNextClose;
  end;

  { A form that is only hidden on close can be shown and closed again. Each close runs FormPreRelease and saves it }
  [TestFixture]
  TTestLightFormReopened = class
  private
    FWasInitializing: Boolean;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestSecondClose_SavesTheNewPosition_PreReleaseRunsEachTime;

    [Test]
    procedure TestReopenedForm_ProgramEnds_SavedOnceMore;

    [Test]
    procedure TestReopenedForm_Destroyed_SavesTheNewPosition;

    [Test]
    procedure TestClosedForm_NotReopened_NotSavedAgain;

    [Test]
    procedure TestSecondClose_AutoStateNone_NotSaved;

    [Test]
    procedure TestSecondClose_SaveFails_RetriedOnlyByTheNextClose;
  end;

implementation

uses
  System.UITypes,
  FMX.Forms,
  LightFmx.Common.AppData,
  LightFmx.Common.AppData.Form;

type
  TLightFormCracker = class(TLightForm);   { Protected-member access for the tests (FFormSaved) }

  { Gives the fixture write access to the protected class var TAppDataCore.FInitializing.
    saveBeforeExit does nothing while Initializing is TRUE, and a console test runner may never run the queued step that ends it. }
  TAppDataCoreAccess = class(TAppDataCore);

  ETestSaveFailed = class(Exception);

  { Counts the calls of FormPreRelease, the step that TLightForm.saveBeforeExit runs before it saves the form }
  TPreReleaseTestForm = class(TLightForm)
  public
    PreReleaseCount: Integer;
    RaiseInPreRelease: Boolean;      { TRUE: FormPreRelease counts the call, then raises }
    procedure FormPreRelease; override;
  end;


  { Records what SaveForm would write, and writes nothing }
  TSaveCountForm = class(TPreReleaseTestForm)
  public
    RaiseInSave: Boolean;
    procedure SaveForm; override;
    procedure Reopen;
  end;

VAR
  SaveCount: Integer;       { Not fields of the form: one test reads them after the form is freed }
  SavedLeft: Integer;


procedure TSaveCountForm.SaveForm;
begin
  Inc(SaveCount);
  if RaiseInSave
  then RAISE ETestSaveFailed.Create('TSaveCountForm: SaveForm failed on purpose');
  SavedLeft:= Left;
end;


{ What Show does, without a window on screen }
procedure TSaveCountForm.Reopen;
begin
  DoShow;
end;


procedure TPreReleaseTestForm.FormPreRelease;
begin
  inherited;
  Inc(PreReleaseCount);
  if RaiseInPreRelease
  then RAISE ETestSaveFailed.Create('TPreReleaseTestForm: FormPreRelease failed on purpose');
end;


{ TTestLightForm }

procedure TTestLightForm.Setup;
begin
  FOldUnattended:= TAppDataCore.Unattended;
  TAppDataCore.Unattended:= True;  // Prevent modal dialogs during tests
end;

procedure TTestLightForm.TearDown;
begin
  TAppDataCore.Unattended:= FOldUnattended;
end;


{ CloseOnEscape Property Tests }

procedure TTestLightForm.TestCloseOnEscape_DefaultValue;
var
  Form: TLightForm;
begin
  // Note: This test requires AppData to be initialized
  if AppData = NIL then
  begin
    Assert.Pass('AppData not available - skipping form creation test');
    EXIT;
  end;

  Form:= TLightForm.Create(NIL, asNone);
  try
    // Default value of CloseOnEscape should be False (not initialized)
    Assert.IsFalse(Form.CloseOnEscape, 'CloseOnEscape default should be False');
  finally
    Form.Free;
  end;
end;


{ FFormSaved Flag Tests }

procedure TTestLightForm.TestSaved_InitialValue;
var
  Form: TLightForm;
begin
  if AppData = NIL then
  begin
    Assert.Pass('AppData not available - skipping form creation test');
    EXIT;
  end;

  Form:= TLightForm.Create(NIL, asNone);
  try
    Assert.IsFalse(TLightFormCracker(Form).FFormSaved, 'FFormSaved should be False after creation');
  finally
    Form.Free;
  end;
end;


{ MainFormCaption Tests }

procedure TTestLightForm.TestMainFormCaption_ExactText;
var
  Form: TLightForm;
  Expected: string;
begin
  if AppData = NIL then
  begin
    Assert.Pass('AppData not available - skipping form test');
    EXIT;
  end;

  { "AppName - caption", then one tag per active mode }
  Expected:= AppData.AppName + ' - Exact';
  if AppData.RunningHome    then Expected:= Expected + ' [Running home]';
  if AppData.BetaTesterMode then Expected:= Expected + ' [BetaTesterMode]';
  {$IFDEF DEBUG}
  Expected:= Expected + ' [Debug]';
  {$ENDIF}

  Form:= TLightForm.Create(NIL, asNone);
  try
    Form.MainFormCaption('Exact');
    Assert.AreEqual(Expected, Form.Caption, 'MainFormCaption must build the exact caption');
  finally
    FreeAndNil(Form);
  end;
end;

{ The tags MainFormCaption appends after the caption, one per active mode, read from AppData's own flags }
function ExpectedCaptionTags: string;
begin
  Result:= '';
  if AppData.RunningHome    then Result:= Result + ' [Running home]';
  if AppData.BetaTesterMode then Result:= Result + ' [BetaTesterMode]';
  {$IFDEF DEBUG}
  Result:= Result + ' [Debug]';
  {$ENDIF}
end;


procedure TTestLightForm.TestMainFormCaption_EmptyCaption;
var
  Form: TLightForm;
begin
  if AppData = NIL then
  begin
    Assert.Pass('AppData not available - skipping form test');
    EXIT;
  end;

  Form:= TLightForm.Create(NIL, asNone);
  try
    Form.MainFormCaption('');

    // When caption is empty, just AppName is shown, with no ' - ' separator, then the tags
    Assert.AreEqual(AppData.AppName + ExpectedCaptionTags, Form.Caption,
      'An empty caption gives the AppName and the tags only');
  finally
    FreeAndNil(Form);
  end;
end;

procedure TTestLightForm.TestMainFormCaption_WithCaption;
var
  Form: TLightForm;
begin
  if AppData = NIL then
  begin
    Assert.Pass('AppData not available - skipping form test');
    EXIT;
  end;

  Form:= TLightForm.Create(NIL, asNone);
  try
    Form.MainFormCaption('Test Caption');

    // AppName, the separator, the custom caption, then the tags - in this order
    Assert.AreEqual(AppData.AppName + ' - Test Caption' + ExpectedCaptionTags, Form.Caption,
      'Caption must be "AppName - caption" followed by the tags');
  finally
    FreeAndNil(Form);
  end;
end;


{ TTestLightFormReopened }

procedure TTestLightFormReopened.Setup;
begin
  Assert.IsNotNull(AppData, 'Precondition: the test runner created AppData');
  FWasInitializing:= TAppDataCore.Initializing;
  TAppDataCoreAccess.FInitializing:= FALSE;
  SaveCount:= 0;
  SavedLeft:= -1;
end;


procedure TTestLightFormReopened.TearDown;
begin
  TAppDataCoreAccess.FInitializing:= FWasInitializing;
end;


procedure TTestLightFormReopened.TestSecondClose_SavesTheNewPosition_PreReleaseRunsEachTime;
VAR Form: TSaveCountForm;
begin
  Form:= TSaveCountForm.Create(NIL, asPosOnly);
  TRY
    Form.Left:= 120;
    Form.Close;
    Assert.AreEqual(120, SavedLeft, 'First close');
    Form.Reopen;
    Form.Left:= 240;
    Form.Close;
    Assert.AreEqual(2, SaveCount, 'Each close saves the form');
    Assert.AreEqual(240, SavedLeft, 'Second close');
    Assert.AreEqual(2, Form.PreReleaseCount, 'FormPreRelease runs before each save');
  FINALLY
    FreeAndNil(Form);
  END;
end;


{ TAppData.Destroy calls saveBeforeExit for every form }
procedure TTestLightFormReopened.TestReopenedForm_ProgramEnds_SavedOnceMore;
VAR Form: TSaveCountForm;
begin
  Form:= TSaveCountForm.Create(NIL, asPosOnly);
  TRY
    Form.Close;
    Form.Reopen;
    Form.saveBeforeExit;
    Assert.AreEqual(2, SaveCount, 'The open form is saved when the program ends');
    Form.saveBeforeExit;
    Assert.AreEqual(2, SaveCount, 'Told twice: saved once');
    Assert.AreEqual(2, Form.PreReleaseCount, 'FormPreRelease runs before each save');
  FINALLY
    FreeAndNil(Form);
  END;
end;


procedure TTestLightFormReopened.TestReopenedForm_Destroyed_SavesTheNewPosition;
VAR Form: TSaveCountForm;
begin
  Form:= TSaveCountForm.Create(NIL, asPosOnly);
  TRY
    Form.Close;
    Form.Reopen;
    Form.Left:= 240;
  FINALLY
    FreeAndNil(Form);
  END;
  Assert.AreEqual(2, SaveCount);
  Assert.AreEqual(240, SavedLeft);
end;


procedure TTestLightFormReopened.TestClosedForm_NotReopened_NotSavedAgain;
VAR Form: TSaveCountForm;
begin
  Form:= TSaveCountForm.Create(NIL, asPosOnly);
  TRY
    Form.Close;
    Form.saveBeforeExit;
    Assert.AreEqual(1, SaveCount, 'Nobody opened the form again, so there is nothing new to save');
  FINALLY
    FreeAndNil(Form);
  END;
  Assert.AreEqual(1, SaveCount, 'The destructor saves nothing new either');
end;


procedure TTestLightFormReopened.TestSecondClose_AutoStateNone_NotSaved;
VAR Form: TSaveCountForm;
begin
  Form:= TSaveCountForm.Create(NIL, asNone);
  TRY
    Form.Close;
    Form.Reopen;
    Form.Close;
    Assert.AreEqual(0, SaveCount, 'A form with AutoState asNone is never saved');
  FINALLY
    FreeAndNil(Form);
  END;
end;


procedure TTestLightFormReopened.TestSecondClose_SaveFails_RetriedOnlyByTheNextClose;
VAR Form: TSaveCountForm;
begin
  Form:= TSaveCountForm.Create(NIL, asPosOnly);
  TRY
    Form.Close;
    Form.Reopen;
    Form.RaiseInSave:= TRUE;
    Assert.WillRaise(
      procedure
      begin
        Form.Close;
      end, ETestSaveFailed, 'The failed save reaches the caller of Close');
    Form.saveBeforeExit;
    Assert.AreEqual(2, SaveCount, 'Only a close of the user tries a failed save again');

    Form.RaiseInSave:= FALSE;
    Form.Close;
    Assert.AreEqual(3, SaveCount, 'The next close tries again');
    Assert.AreEqual(3, Form.PreReleaseCount, 'FormPreRelease runs before each save');
  FINALLY
    Form.RaiseInSave:= FALSE;
    FreeAndNil(Form);
  END;
end;


{ TTestLightFormFailedSave }

procedure TTestLightFormFailedSave.Setup;
begin
  Assert.IsNotNull(AppData, 'Precondition: the test runner created AppData');
  FWasInitializing:= TAppDataCore.Initializing;
  TAppDataCoreAccess.FInitializing:= FALSE;
end;


procedure TTestLightFormFailedSave.TearDown;
begin
  TAppDataCoreAccess.FInitializing:= FWasInitializing;
end;


procedure TTestLightFormFailedSave.TestFailedSave_RetriedByNextUserClose_NotByAutomaticSave;
var Form: TPreReleaseTestForm;
begin
  Form:= TPreReleaseTestForm.Create(NIL, asNone);
  TRY
    Form.RaiseInPreRelease:= TRUE;
    Assert.WillRaise(
      procedure
      begin
        Form.Close;
      end, ETestSaveFailed, 'The failed save reaches the caller of Close');
    Assert.AreEqual(1, Form.PreReleaseCount, 'The first close of the user tried the save');

    Form.saveBeforeExit;   { What TAppData.Destroy calls for every form that is still open }
    Assert.AreEqual(1, Form.PreReleaseCount, 'The automatic save must not try a save that failed again');

    Form.RaiseInPreRelease:= FALSE;
    Form.Close;
    Assert.AreEqual(2, Form.PreReleaseCount, 'The next close of the user must try the failed save again (the old code marked the form as saved after the failure)');

    Form.saveBeforeExit;
    Assert.AreEqual(2, Form.PreReleaseCount, 'Once the save worked, the automatic save has nothing to do');
  FINALLY
    Form.RaiseInPreRelease:= FALSE;   { The destructor must not raise if a failed assert left the save undone }
    FreeAndNil(Form);
  END;
end;


{ A save that keeps failing must not raise again inside the destructor }
procedure TTestLightFormFailedSave.TestFailedSave_NotRetriedByDestructor;
var Form: TPreReleaseTestForm;
begin
  Form:= TPreReleaseTestForm.Create(NIL, asNone);
  Form.RaiseInPreRelease:= TRUE;   { Stays TRUE while the form is freed }
  Assert.WillRaise(
    procedure
    begin
      Form.Close;
    end, ETestSaveFailed, 'The failed save reaches the caller of Close');
  Assert.AreEqual(1, Form.PreReleaseCount, 'The close of the user tried the save');

  Assert.WillNotRaise(
    procedure
    begin
      FreeAndNil(Form);
    end, NIL, 'The destructor must not try a failed save again');
end;


procedure TTestLightFormFailedSave.CatchException(Sender: TObject; E: Exception);
begin
  FCaughtClass:= ExceptClass(E.ClassType);
end;


{ A modal form closes through CloseModal, not through Close: the modal loop (TPlatformWin.ShowWindowModal in FMX.Platform.Win.pas) calls CloseModal when ModalResult is set.
  CloseModal (FMX.Forms.pas) runs CloseQuery and DoClose, catches a raise, sets ModalResult:= mrNone (the form stays open) and passes the exception to Application.HandleException.
  The test calls CloseModal directly: a real ShowModal puts a window on screen, and no test in this folder may do that.
  Application.OnException catches the exception, so HandleException shows no message box. }
procedure TTestLightFormFailedSave.TestFailedSave_ModalForm_RetriedByNextClose;
var
  Form: TPreReleaseTestForm;
  OldOnException: TExceptionEvent;
begin
  OldOnException:= Application.OnException;
  Application.OnException:= CatchException;
  Form:= TPreReleaseTestForm.Create(NIL, asNone);
  TRY
    FCaughtClass:= NIL;
    Form.RaiseInPreRelease:= TRUE;
    Form.ModalResult:= mrOk;     { What the user's OK button does; the modal loop then calls CloseModal }
    Form.CloseModal;
    Assert.AreEqual(1, Form.PreReleaseCount, 'The first modal close tried the save');
    Assert.IsTrue(FCaughtClass = ETestSaveFailed, 'CloseModal passes the failed save to Application.HandleException');
    Assert.AreEqual(Integer(mrNone), Integer(Form.ModalResult), 'After the failed save the modal form stays open (ModalResult = mrNone)');

    Form.saveBeforeExit;   { What TAppData.Destroy calls for every form that is still open }
    Assert.AreEqual(1, Form.PreReleaseCount, 'The automatic save must not try a save that failed again');

    FCaughtClass:= NIL;
    Form.RaiseInPreRelease:= FALSE;
    Form.ModalResult:= mrOk;
    Form.CloseModal;
    Assert.AreEqual(2, Form.PreReleaseCount, 'The next modal close must try the failed save again');
    Assert.IsTrue(FCaughtClass = NIL, 'The save worked, so no exception reached Application.HandleException');
    Assert.AreEqual(Integer(mrOk), Integer(Form.ModalResult), 'After the save worked the modal form closes (ModalResult kept)');
  FINALLY
    Application.OnException:= OldOnException;
    Form.RaiseInPreRelease:= FALSE;   { The destructor must not raise if a failed assert left the save undone }
    FreeAndNil(Form);
  END;
end;


initialization
  TDUnitX.RegisterTestFixture(TTestLightForm);
  TDUnitX.RegisterTestFixture(TTestLightFormFailedSave);
  TDUnitX.RegisterTestFixture(TTestLightFormReopened);

end.
