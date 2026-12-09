unit Test.LightVcl.Visual.AppDataForm;
{ KEEP: permanent regression tests, linked by UnitTesting\Tests_LightVcl.Visual.dpr }
{=============================================================================================================
   2026.12.03
   Unit tests for LightVcl.Visual.AppDataForm.pas
   Tests when TLightForm runs FormPreRelease (its save step) while Windows ends the session.

   Windows first ASKS every window (WM_QUERYENDSESSION), then TELLS every window the outcome (WM_ENDSESSION,
   wParam TRUE = the session ends, FALSE = the logoff was canceled).
   Source: https://learn.microsoft.com/en-us/windows/win32/shutdown/wm-queryendsession
           https://learn.microsoft.com/en-us/windows/win32/shutdown/wm-endsession
   The tests send these two messages with Perform. No real logoff runs, and no window comes on screen.
   A console test runner has no application window (Application.Handle is 0), so the window hook that TAppData
   puts on it is called directly. That Application.HookMainWindow registers the hook is not tested here.

   In a test runner TAppData.Initializing stays TRUE, and saveBeforeExit does nothing while it is TRUE.
   So Setup ends the initialization through a descendant class and TearDown puts the old value back.

   A save that raised (FormPreRelease or SaveForm) is tried again by the next close of the user only, never by
   SaveAllForms or the destructor (TLightForm.FSaveFailed).

   TTestLightFormIniFile checks that a form whose AutoState is above asNone writes its INI file at saveBeforeExit.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  Winapi.Windows,
  Winapi.Messages,
  Vcl.Forms,
  Vcl.Controls,
  LightCore.AppData,
  LightVcl.Visual.AppData,
  LightVcl.Visual.AppDataForm;

type
  { Counts the calls of FormPreRelease, the step that TLightForm.saveBeforeExit runs before it saves the form }
  TSessionTestForm = class(TLightForm)
  public
    PreReleaseCount: Integer;
    Sibling: TSessionTestForm;       { AskSibling asks this form too, as an MDI main form asks its children }
    RaiseInPreRelease: Boolean;      { TRUE: FormPreRelease counts the call, then raises }
    procedure FormPreRelease; override;
    procedure VetoClose(Sender: TObject; VAR CanClose: Boolean);
    procedure AskSibling(Sender: TObject; VAR CanClose: Boolean);
  end;

  [TestFixture]
  TTestLightFormEndSession = class
  private
    FForm: TSessionTestForm;
    FOther: TSessionTestForm;
    FWasInitializing: Boolean;
    function newForm: TSessionTestForm;
    function tellApplicationWindow(MsgID: Cardinal; WParam: WPARAM): Boolean;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestQueryEndSession_DoesNotPreRelease;

    [Test]
    procedure TestQueryEndSession_Vetoed_AnswersNo;

    [Test]
    procedure TestQueryEndSession_FormAskedInsideAnotherQuery_DoesNotPreRelease;

    [Test]
    procedure TestCanceledLogoff_FormStaysLive_RealCloseSavesOnce;

    [Test]
    procedure TestEndSessionFalse_Alone_DoesNotPreRelease;

    [Test]
    procedure TestSessionEnds_PreReleasesExactlyOnce;

    [Test]
    procedure TestSessionEnds_SavesEveryLightForm;

    [Test]
    procedure TestSessionEnds_ApplicationWindowTold_SavesEveryLightForm;

    [Test]
    procedure TestApplicationWindow_OtherMessages_SaveNothing;

    [Test]
    procedure TestCloseQuery_OutsideSessionQuery_PreReleases;

    [Test]
    procedure TestCloseQuery_Vetoed_OutsideSessionQuery_DoesNotPreRelease;

    [Test]
    procedure TestWhileInitializing_NothingPreReleases_LaterCloseStillSaves;

    [Test]
    procedure TestSessionEnds_NoAppData_SavesOnlyTheFormThatWasTold;

    [Test]
    procedure TestSaveAllForms_OneFormRaises_TheOthersAreStillSaved;

    [Test]
    procedure TestFailedSave_RetriedByNextUserClose_NotBySaveAllForms;

    [Test]
    procedure TestFailedSave_NotRetriedByDestructor;
  end;

  { A TLightForm whose AutoState is above asNone writes its INI file when saveBeforeExit runs.
    The INI file lies in a folder named after AppName (TAppDataCore.IniFile). Setup gives AppName a value unique to the
    run, so the form writes into a folder that only this test created, never into the INI file of the test runner. }
  [TestFixture]
  TTestLightFormIniFile = class
  private
    FWasInitializing: Boolean;
    FOldAppName: string;
    FIniFolder: string;      { The folder this test created, with a trailing path delimiter }
    FIniPath: string;
    procedure savePosition(CONST FormName: string);
    function  newFormNotDesigned(CONST FormName: string): TSessionTestForm;
    procedure checkRestored(Form: TSessionTestForm);
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestSaveBeforeExit_PosOnly_WritesTheIniFile;

    [Test]
    procedure TestLoadForm_DfmPositionNotDesigned_RestoresSavedPosition;

    [Test]
    procedure TestUnitLoadForm_DfmPositionNotDesigned_RestoresSavedPosition;
  end;

implementation

uses
  System.StrUtils, System.IniFiles,
  LightVcl.Visual.INIFile;

CONST
  RunPrefix = 'LightSaberTest_';   { The AppName of TTestLightFormIniFile starts with it, and so does the name of its folder }

type
  { Gives the fixture write access to the protected class var TAppDataCore.FInitializing }
  TAppDataCoreAccess = class(TAppDataCore);

  { Gives the fixture access to the protected TAppData.mainWindowHook }
  TAppDataAccess = class(TAppData);


{ TSessionTestForm }

procedure TSessionTestForm.FormPreRelease;
begin
  Inc(PreReleaseCount);
  if RaiseInPreRelease
  then RAISE EInvalidOperation.Create('TSessionTestForm: FormPreRelease failed on purpose');
end;


procedure TSessionTestForm.VetoClose(Sender: TObject; VAR CanClose: Boolean);
begin
  CanClose:= FALSE;
end;


procedure TSessionTestForm.AskSibling(Sender: TObject; VAR CanClose: Boolean);
begin
  CanClose:= Sibling.CloseQuery;
end;


{ TTestLightFormEndSession }

{ CreateNew: the form has no DFM. AutoState asNone: saveBeforeExit runs FormPreRelease but writes no INI file. }
function TTestLightFormEndSession.newForm: TSessionTestForm;
begin
  Result:= TSessionTestForm.CreateNew(NIL);
  Result.AutoState:= asNone;
end;


procedure TTestLightFormEndSession.Setup;
begin
  FWasInitializing:= TAppDataCore.Initializing;
  TAppDataCoreAccess.FInitializing:= FALSE;
  FForm := newForm;
  FOther:= newForm;
end;


procedure TTestLightFormEndSession.TearDown;
begin
  { A form that a failed test left unsaved is saved by its destructor. It must not raise there: an exception from
    TearDown would hide the assertion that failed. }
  FForm.RaiseInPreRelease := FALSE;
  FOther.RaiseInPreRelease:= FALSE;
  FreeAndNil(FOther);
  FreeAndNil(FForm);
  TAppDataCoreAccess.FInitializing:= FWasInitializing;
end;


{ Hands one message to the window hook that TAppData puts on the application window, as TApplication.WndProc does
  with every message before it handles the message itself. Returns the answer of the hook (TRUE = message swallowed). }
function TTestLightFormEndSession.tellApplicationWindow(MsgID: Cardinal; WParam: WPARAM): Boolean;
var Msg: TMessage;
begin
  Assert.IsNotNull(AppData, 'Precondition: the test runner created AppData');
  Msg:= Default(TMessage);
  Msg.Msg:= MsgID;
  Msg.WParam:= WParam;
  Result:= TAppDataAccess(AppData).mainWindowHook(Msg);
end;


procedure TTestLightFormEndSession.TestQueryEndSession_DoesNotPreRelease;
begin
  Assert.AreEqual<NativeInt>(1, FForm.Perform(WM_QUERYENDSESSION, 0, 0), 'The form must allow the session to end');
  Assert.AreEqual(0, FForm.PreReleaseCount, 'Windows only asked. The logoff can still be canceled, so FormPreRelease must not run yet');
end;


procedure TTestLightFormEndSession.TestQueryEndSession_Vetoed_AnswersNo;
begin
  FForm.OnCloseQuery:= FForm.VetoClose;
  Assert.AreEqual<NativeInt>(0, FForm.Perform(WM_QUERYENDSESSION, 0, 0), 'OnCloseQuery refused, so the form must refuse the end of the session');
  Assert.AreEqual(0, FForm.PreReleaseCount, 'A refused close must not run FormPreRelease');
end;


{ An MDI main form asks each MDI child (TCustomForm.CloseQuery) while it answers its own WM_QUERYENDSESSION.
  The child gets no WM_QUERYENDSESSION of its own, so it must still know that the question is only a question. }
procedure TTestLightFormEndSession.TestQueryEndSession_FormAskedInsideAnotherQuery_DoesNotPreRelease;
begin
  FForm.Sibling:= FOther;
  FForm.OnCloseQuery:= FForm.AskSibling;
  Assert.AreEqual<NativeInt>(1, FForm.Perform(WM_QUERYENDSESSION, 0, 0), 'Both forms allow the close');
  Assert.AreEqual(0, FOther.PreReleaseCount, 'A form asked from inside the session query of another form must not run FormPreRelease');
  Assert.AreEqual(0, FForm.PreReleaseCount, 'The form that got the query must not run FormPreRelease');
end;


procedure TTestLightFormEndSession.TestCanceledLogoff_FormStaysLive_RealCloseSavesOnce;
begin
  FForm.Perform(WM_QUERYENDSESSION, 0, 0);
  FForm.Perform(WM_ENDSESSION, 0, 0);          { wParam FALSE: the logoff was canceled }
  Assert.AreEqual(0, FForm.PreReleaseCount, 'After a canceled logoff the form lives on: FormPreRelease must not have run');

  Assert.IsTrue(FForm.CloseQuery, 'The later, real close is allowed');
  Assert.AreEqual(1, FForm.PreReleaseCount, 'The real close after a canceled logoff must run FormPreRelease once');
end;


procedure TTestLightFormEndSession.TestEndSessionFalse_Alone_DoesNotPreRelease;
begin
  FForm.Perform(WM_ENDSESSION, 0, 0);
  Assert.AreEqual(0, FForm.PreReleaseCount, 'WM_ENDSESSION with wParam FALSE says the session does NOT end');
end;


procedure TTestLightFormEndSession.TestSessionEnds_PreReleasesExactlyOnce;
begin
  FForm.Perform(WM_QUERYENDSESSION, 0, 0);
  FForm.Perform(WM_ENDSESSION, 1, 0);          { wParam TRUE: the session ends }
  Assert.AreEqual(1, FForm.PreReleaseCount, 'The session ends: FormPreRelease must run');

  FForm.Perform(WM_ENDSESSION, 1, 0);
  FForm.CloseQuery;
  Assert.AreEqual(1, FForm.PreReleaseCount, 'FormPreRelease runs once only, however often the form is told or asked again');
end;


{ The application window handles WM_ENDSESSION with Halt. When it gets the message before the other forms do, they are
  never told. So the first form that hears that the session ends saves every TLightForm, while all of them are alive. }
procedure TTestLightFormEndSession.TestSessionEnds_SavesEveryLightForm;
begin
  FForm.Perform(WM_ENDSESSION, 1, 0);
  Assert.AreEqual(1, FForm.PreReleaseCount,  'The form that was told');
  Assert.AreEqual(1, FOther.PreReleaseCount, 'A form that was not told yet must be saved too');
end;


{ The same, with the application window as the first window that is told: no form got a message. }
procedure TTestLightFormEndSession.TestSessionEnds_ApplicationWindowTold_SavesEveryLightForm;
begin
  Assert.IsFalse(tellApplicationWindow(WM_ENDSESSION, 1), 'The hook must not swallow WM_ENDSESSION: the application window still has to handle it');
  Assert.AreEqual(1, FForm.PreReleaseCount,  'First form: saved when the application window is told that the session ends');
  Assert.AreEqual(1, FOther.PreReleaseCount, 'Second form: saved when the application window is told that the session ends');

  tellApplicationWindow(WM_ENDSESSION, 1);
  Assert.AreEqual(1, FForm.PreReleaseCount, 'Told twice: FormPreRelease still runs once only');
end;


procedure TTestLightFormEndSession.TestApplicationWindow_OtherMessages_SaveNothing;
begin
  Assert.IsFalse(tellApplicationWindow(WM_ENDSESSION, 0), 'The hook swallows nothing');             { wParam FALSE: the logoff was canceled }
  Assert.AreEqual(0, FForm.PreReleaseCount, 'A canceled logoff must not run FormPreRelease');

  Assert.IsFalse(tellApplicationWindow(WM_QUERYENDSESSION, 1), 'The hook swallows nothing');
  Assert.AreEqual(0, FForm.PreReleaseCount, 'Windows only asked: FormPreRelease must not run');

  Assert.IsFalse(tellApplicationWindow(WM_ACTIVATEAPP, 1), 'The hook swallows nothing');
  Assert.AreEqual(0, FForm.PreReleaseCount,  'A message that has nothing to do with the end of the session');
  Assert.AreEqual(0, FOther.PreReleaseCount, 'The second form was not saved either');
end;


procedure TTestLightFormEndSession.TestCloseQuery_OutsideSessionQuery_PreReleases;
begin
  Assert.IsTrue(FForm.CloseQuery, 'Nothing refuses the close');
  Assert.AreEqual(1, FForm.PreReleaseCount, 'An ordinary close (not a session query) runs FormPreRelease at once');
end;


{ No session query here, so only the refusal of OnCloseQuery can keep FormPreRelease from running. }
procedure TTestLightFormEndSession.TestCloseQuery_Vetoed_OutsideSessionQuery_DoesNotPreRelease;
begin
  FForm.OnCloseQuery:= FForm.VetoClose;
  Assert.IsFalse(FForm.CloseQuery, 'OnCloseQuery refused the close');
  Assert.AreEqual(0, FForm.PreReleaseCount, 'A refused ordinary close leaves the form open: FormPreRelease must not run');
end;


{ While the program still starts up (Initializing TRUE) no form is saved, and the form is not marked as saved either:
  the first close after the start-up still saves it. }
procedure TTestLightFormEndSession.TestWhileInitializing_NothingPreReleases_LaterCloseStillSaves;
begin
  TAppDataCoreAccess.FInitializing:= TRUE;
  Assert.IsTrue(FForm.CloseQuery, 'Nothing refuses the close');
  FForm.Perform(WM_ENDSESSION, 1, 0);
  tellApplicationWindow(WM_ENDSESSION, 1);
  Assert.AreEqual(0, FForm.PreReleaseCount,  'Still initializing: FormPreRelease must not run');
  Assert.AreEqual(0, FOther.PreReleaseCount, 'Still initializing: the second form neither');

  TAppDataCoreAccess.FInitializing:= FALSE;
  Assert.IsTrue(FForm.CloseQuery, 'Nothing refuses the close');
  Assert.AreEqual(1, FForm.PreReleaseCount, 'The attempts made during the start-up must not mark the form as saved');
end;


{ A form can outlive AppData (the test runner frees its forms after the finalization of LightVcl.Visual.AppData).
  Then nobody can walk the other forms, and the form that is told saves itself. }
procedure TTestLightFormEndSession.TestSessionEnds_NoAppData_SavesOnlyTheFormThatWasTold;
var Saved: TAppData;
begin
  Saved:= AppData;
  AppData:= NIL;
  TRY
    FForm.Perform(WM_ENDSESSION, 1, 0);
  FINALLY
    AppData:= Saved;
  END;
  Assert.AreEqual(1, FForm.PreReleaseCount,  'The form that was told saves itself');
  Assert.AreEqual(0, FOther.PreReleaseCount, 'Without AppData the other forms are not reached');
end;


{ SaveAllForms walks Screen.Forms from the last to the first. Each form fails once, so the failing form is once
  before and once after the healthy one in that walk. }
procedure TTestLightFormEndSession.TestSaveAllForms_OneFormRaises_TheOthersAreStillSaved;
var Third: TSessionTestForm;
begin
  Third:= newForm;
  TRY
    FForm.RaiseInPreRelease:= TRUE;
    Third.RaiseInPreRelease:= TRUE;
    Assert.WillNotRaise(
      procedure
      begin
        AppData.SaveAllForms;
      end, NIL, 'A failing form must not stop SaveAllForms');
    Assert.AreEqual(1, FForm.PreReleaseCount,  'The first failing form was tried');
    Assert.AreEqual(1, Third.PreReleaseCount,  'The second failing form was tried');
    Assert.AreEqual(1, FOther.PreReleaseCount, 'The healthy form between two failing ones must be saved');

    AppData.SaveAllForms;
    Assert.AreEqual(1, FForm.PreReleaseCount,  'A form whose FormPreRelease failed is not tried a second time');
    Assert.AreEqual(1, FOther.PreReleaseCount, 'The healthy form is saved once only');
  FINALLY
    Third.RaiseInPreRelease:= FALSE;   { See TearDown }
    FreeAndNil(Third);
  END;
end;


{ A save that raised during a close of the user does not mark the form as saved: the next close of the user tries again.
  The automatic save of SaveAllForms (Windows ends the session) does not try a failed save again. }
procedure TTestLightFormEndSession.TestFailedSave_RetriedByNextUserClose_NotBySaveAllForms;
begin
  FForm.RaiseInPreRelease:= TRUE;
  Assert.WillRaise(
    procedure
    begin
      FForm.CloseQuery;
    end, EInvalidOperation, 'The failed save reaches the caller of the close');
  Assert.AreEqual(1, FForm.PreReleaseCount, 'The first close of the user tried the save');

  AppData.SaveAllForms;
  Assert.AreEqual(1, FForm.PreReleaseCount, 'SaveAllForms must not try a save that failed again');

  FForm.RaiseInPreRelease:= FALSE;
  Assert.IsTrue(FForm.CloseQuery, 'Nothing refuses the second close');
  Assert.AreEqual(2, FForm.PreReleaseCount, 'The next close of the user must try the failed save again (the old code marked the form as saved after the failure)');

  FForm.CloseQuery;
  AppData.SaveAllForms;
  Assert.AreEqual(2, FForm.PreReleaseCount, 'Once the save worked, the form is saved once only');
end;


{ A save that keeps failing must not raise again inside the destructor }
procedure TTestLightFormEndSession.TestFailedSave_NotRetriedByDestructor;
var Failing: TSessionTestForm;
begin
  Failing:= newForm;
  Failing.RaiseInPreRelease:= TRUE;   { Stays TRUE while the form is freed }
  Assert.WillRaise(
    procedure
    begin
      Failing.CloseQuery;
    end, EInvalidOperation, 'The failed save reaches the caller of the close');
  Assert.AreEqual(1, Failing.PreReleaseCount, 'The close of the user tried the save');

  Assert.WillNotRaise(
    procedure
    begin
      FreeAndNil(Failing);
    end, NIL, 'The destructor must not try a failed save again');
end;


{ TTestLightFormIniFile }

procedure TTestLightFormIniFile.Setup;
begin
  FWasInitializing:= TAppDataCore.Initializing;
  FOldAppName:= TAppDataCore.AppName;
  TAppDataCoreAccess.FInitializing:= FALSE;
  TAppDataCoreAccess.FAppName:= RunPrefix+ StringReplace(StringReplace(TGUID.NewGuid.ToString, '{', '', []), '}', '', []);

  VAR Folder:= IncludeTrailingPathDelimiter(TAppDataCore.AppDataFolder);
  FIniPath:= TAppDataCore.IniFile;
  Assert.IsFalse(DirectoryExists(Folder), 'Precondition: the folder of the run must not exist yet: '+ Folder);
  Assert.IsTrue(ForceDirectories(Folder), 'Precondition: the test must be able to create its folder: '+ Folder);
  FIniFolder:= Folder;   { Set only now: TearDown deletes only inside a folder that this run created }
end;


{ Puts the old AppName back, then deletes only the INI file and the folder of this run: each full path must start with
  that folder, and the folder name must carry the prefix of this test. }
procedure TTestLightFormIniFile.TearDown;
begin
  TAppDataCoreAccess.FAppName:= FOldAppName;
  TAppDataCoreAccess.FInitializing:= FWasInitializing;

  if (FIniFolder = '')
  OR (Pos(PathDelim+ RunPrefix, FIniFolder) = 0)
  then EXIT;

  if FileExists(FIniPath)
  AND StartsText(FIniFolder, FIniPath)
  then System.SysUtils.DeleteFile(FIniPath);

  if DirectoryExists(FIniFolder)
  then RemoveDir(FIniFolder);    { Removes the folder only when it is empty, so nothing the test did not write can go }
  FIniFolder:= '';
end;


procedure TTestLightFormIniFile.TestSaveBeforeExit_PosOnly_WritesTheIniFile;
CONST
  FormName = 'LightFormIniTest';
var
  Form: TSessionTestForm;
  Ini: TMemIniFile;
begin
  Assert.IsTrue(StartsText(FIniFolder, FIniPath), 'Precondition: the INI file must lie in the folder of the run: '+ FIniPath);
  Assert.IsFalse(FileExists(FIniPath), 'Precondition: the INI file must not exist before the save');

  Form:= TSessionTestForm.CreateNew(NIL);
  TRY
    Form.Name:= FormName;              { The INI section is named after the form }
    Form.AutoState:= asPosOnly;
    Form.saveBeforeExit;
    Assert.AreEqual(1, Form.PreReleaseCount, 'saveBeforeExit runs FormPreRelease');
  FINALLY
    FreeAndNil(Form);
  END;

  Assert.IsTrue(FileExists(FIniPath), 'A form with AutoState asPosOnly must write its INI file at saveBeforeExit: '+ FIniPath);
  Ini:= TMemIniFile.Create(FIniPath);
  TRY
    Assert.IsTrue(Ini.SectionExists(FormName), 'The INI file must hold the section of the form');
    Assert.IsTrue(Ini.ReadInteger(FormName, 'Width', -1) > 0, 'The section must hold the width of the form');
  FINALLY
    FreeAndNil(Ini);
  END;
end;


CONST
  PositionFormName = 'LightFormPositionTest';

{ A first form, poDesigned, saves its position into the INI file of the run }
procedure TTestLightFormIniFile.savePosition(CONST FormName: string);
var
  Form: TSessionTestForm;
begin
  Form:= TSessionTestForm.CreateNew(NIL);
  TRY
    Form.Name:= FormName;
    Form.Position:= poDesigned;
    Form.SetBounds(120, 96, 320, 240);   { Multiples of 24: the INI holds 96-DPI values, so these come back unchanged at 120, 144 and 192 PPI too }
    Form.AutoState:= asPosOnly;
    Form.SaveForm;
  FINALLY
    FreeAndNil(Form);
  END;
  Assert.IsTrue(FileExists(FIniPath), 'Precondition: the first form wrote the INI file: '+ FIniPath);
end;


{ A second form with the same name, whose Position is not poDesigned, as a DFM can set it }
function TTestLightFormIniFile.newFormNotDesigned(CONST FormName: string): TSessionTestForm;
begin
  Result:= TSessionTestForm.CreateNew(NIL);
  Result.Name:= FormName;
  Result.Position:= poDefault;
  Result.SetBounds(0, 0, 320, 240);
  Result.AutoState:= asPosOnly;
end;


procedure TTestLightFormIniFile.checkRestored(Form: TSessionTestForm);
begin
  Assert.AreEqual(Ord(poDesigned), Ord(Form.Position), 'LoadForm must switch the form to poDesigned, or the saved position is lost when the form is shown');
  Assert.AreEqual(120, Form.Left, 'Left must come back from the INI file');
  Assert.AreEqual(96,  Form.Top,  'Top must come back from the INI file');
end;


{ AppData creates a form through the one-parameter virtual constructor (Application.CreateForm and TFormClass.Create in
  LightVcl.Visual.AppData.pas), so the two-parameter TLightForm.Create, which sets poDesigned, does not run, and the
  Position of the DFM reaches LoadForm. CreateNew does not run it either; the test sets Position as a DFM would. }
procedure TTestLightFormIniFile.TestLoadForm_DfmPositionNotDesigned_RestoresSavedPosition;
var
  Form: TSessionTestForm;
begin
  savePosition(PositionFormName);

  Form:= newFormNotDesigned(PositionFormName);
  TRY
    Form.LoadForm;
    checkRestored(Form);
  FINALLY
    FreeAndNil(Form);
  END;
end;


{ The same for the unit-level LoadForm of LightVcl.Visual.INIFile, which applications call for a form that AppData did not create }
procedure TTestLightFormIniFile.TestUnitLoadForm_DfmPositionNotDesigned_RestoresSavedPosition;
var
  Form: TSessionTestForm;
begin
  savePosition(PositionFormName);

  Form:= newFormNotDesigned(PositionFormName);
  TRY
    LightVcl.Visual.INIFile.LoadForm(Form);
    checkRestored(Form);
  FINALLY
    FreeAndNil(Form);
  END;
end;


initialization
  TDUnitX.RegisterTestFixture(TTestLightFormEndSession);
  TDUnitX.RegisterTestFixture(TTestLightFormIniFile);

end.
