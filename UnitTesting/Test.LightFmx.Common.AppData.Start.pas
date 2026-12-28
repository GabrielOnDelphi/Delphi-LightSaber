unit Test.LightFmx.Common.AppData.Start;
{ KEEP: permanent test unit, linked by Tests_LightFmx.dpr. }

{=============================================================================================================
   Unit tests for LightFmx.Common.AppData.pas: what happens when FMX creates the forms that the DPR queued.

   These tests call Application.RealCreateForms, which Application.Run calls in a real program.
   After that call FMX creates every form at once and never queues again, for the rest of the process.
   So this fixture must be the LAST one in the uses clause of Tests_LightFmx.dpr, and its first test must stay first.

   The log window is really shown only when the tests run on a hidden Windows desktop
   (c:\AI\Tools\GUI driving\Start-HiddenDesktop.ps1). On the desktop of the user, Unattended keeps it invisible.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  FMX.Forms,
  LightCore.AppData;

type
  [TestFixture]
  TTestFmxAppDataStart = class
  private
    FOldUnattended: Boolean;
    FOldShowLog: Boolean;
    FMainForm: TForm;       { Never shown. While it is the main form, RealCreateForms does not show a form of its own choice }
    procedure createQueuedForms;
    function  findLogForm: TCommonCustomForm;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { Must stay the first test: see the unit header }
    [Test]
    procedure TestCreateForm_ThreeFormsBeforeRun_EachGetsItsOwnAutoState;

    [Test]
    procedure TestWarning_OpensTheLogWindow_NeverOpenedBefore;

    [Test]
    procedure TestWarning_FromThread_OpensTheLogWindow;

    [Test]
    procedure TestWarning_ShowLogOnErrorOff_OpensNothing;

    [Test]
    procedure TestWarning_BeforeTheMainForm_OpensNothing;
  end;

implementation

uses
  {$IFDEF MSWINDOWS}
  Winapi.Windows,
  {$ENDIF}
  LightFmx.Common.LogForm,
  LightFmx.Common.AppData, LightFmx.Common.AppData.Form;

type
  { One class per waiting form. When FMX creates a queued form, it redirects the variable of every other queued form of the SAME class to this one
    (TApplication.CreateForm, 'RegItem.Reference := @Reference', FMX.Forms.pas), so the variables of the others would stay NIL. }
  TStartFormA = class(TLightForm);
  TStartFormB = class(TLightForm);
  TStartFormC = class(TLightForm);

VAR
  Queued1, Queued2, Queued3: TLightForm;    { Global: FMX keeps their addresses until it creates the forms }


{ TRUE when a window of this program would appear on the screen of the user }
function onDesktopOfUser: Boolean;
{$IFDEF MSWINDOWS}
VAR
  Name: array[0..255] of Char;
  Needed: DWORD;
begin
  FillChar(Name, SizeOf(Name), 0);
  Result:= NOT GetUserObjectInformation(GetThreadDesktop(GetCurrentThreadId), UOI_NAME, @Name, SizeOf(Name) - SizeOf(Char), Needed)
           OR SameText(PChar(@Name), 'Default');
end;
{$ELSE}
begin
  Result:= TRUE;
end;
{$ENDIF}


procedure TTestFmxAppDataStart.Setup;
begin
  FOldUnattended:= TAppDataCore.Unattended;
  FOldShowLog   := AppData.ShowLogOnError;
  TAppDataCore.Unattended:= onDesktopOfUser;
  AppData.ShowLogOnError:= TRUE;

  FMainForm:= TForm.CreateNew(NIL);
  Application.MainForm:= FMainForm;
end;


procedure TTestFmxAppDataStart.TearDown;
VAR LogForm: TCommonCustomForm;
begin
  LogForm:= findLogForm;
  if LogForm <> NIL
  then LogForm.Hide;           { TLightForm.Destroy asserts that nobody frees a visible form }
  FreeAndNil(LogForm);

  Application.MainForm:= NIL;
  FreeAndNil(FMainForm);

  AppData.ShowLogOnError:= FOldShowLog;
  TAppDataCore.Unattended:= FOldUnattended;
end;


procedure TTestFmxAppDataStart.createQueuedForms;
begin
  if NOT Application.IsRealCreateFormsCalled
  then Application.RealCreateForms;
end;


{ Not AppData.FormLog: reading that property creates the form }
function TTestFmxAppDataStart.findLogForm: TCommonCustomForm;
VAR i: Integer;
begin
  Result:= NIL;
  for i:= 0 to Screen.FormCount - 1 do
    if Screen.Forms[i] is TfrmRamLog
    then EXIT(Screen.Forms[i]);
end;


{ Three forms wait in the queue of FMX; a fourth one, of the class of the second, has an owner, so it is created at once.
  The fourth must not take or delete the entry of a waiting form, and each waiting form must get the AutoState it was queued with. }
procedure TTestFmxAppDataStart.TestCreateForm_ThreeFormsBeforeRun_EachGetsItsOwnAutoState;
VAR
  Owner: TComponent;
  Owned: TLightForm;
begin
  Assert.IsFalse(Application.IsRealCreateFormsCalled, 'Precondition: FMX still queues the forms. See the unit header');

  Queued1:= NIL;
  Queued2:= NIL;
  Queued3:= NIL;
  AppData.CreateForm(TStartFormA, Queued1, asFull);
  AppData.CreateForm(TStartFormB, Queued2, asPosOnly);
  AppData.CreateForm(TStartFormC, Queued3, asNone);
  Assert.IsTrue((Queued1 = NIL) AND (Queued2 = NIL) AND (Queued3 = NIL), 'Before Run the forms only wait in the queue');

  Owner:= TComponent.Create(NIL);
  TRY
    Owned:= NIL;
    AppData.CreateForm(TStartFormB, Owned, asNone, Owner);
    Assert.IsNotNull(Owned, 'A form with an owner is created at once');
    Assert.AreEqual(Ord(asNone), Ord(Owned.AutoState), 'The form with an owner must not take the entry of a waiting form');
  FINALLY
    FreeAndNil(Owner);
  END;

  createQueuedForms;
  TRY
    Assert.IsNotNull(Queued1, 'First form');
    Assert.IsNotNull(Queued2, 'Second form');
    Assert.IsNotNull(Queued3, 'Third form');
    Assert.AreEqual(Ord(asFull),    Ord(Queued1.AutoState), 'AutoState of the first form');
    Assert.AreEqual(Ord(asPosOnly), Ord(Queued2.AutoState), 'AutoState of the second form');
    Assert.AreEqual(Ord(asNone),    Ord(Queued3.AutoState), 'AutoState of the third form');
  FINALLY
    FreeAndNil(Queued3);
    FreeAndNil(Queued2);
    FreeAndNil(Queued1);
  END;
end;


procedure TTestFmxAppDataStart.TestWarning_OpensTheLogWindow_NeverOpenedBefore;
VAR LogForm: TCommonCustomForm;
begin
  createQueuedForms;
  Assert.IsNull(findLogForm, 'Precondition: nobody opened the log window yet');

  TAppDataCore.LogWarn('Test warning');

  LogForm:= findLogForm;
  Assert.IsNotNull(LogForm, 'The warning must create the log window');
  Assert.AreEqual(NOT TAppDataCore.Unattended, LogForm.Visible, 'The log window is shown, except when nobody is at the keyboard (Unattended)');

  TAppDataCore.LogWarn('Second warning');
  Assert.IsTrue(findLogForm = LogForm, 'The second warning uses the same window');
end;


{ A form must be created in the main thread, so the window opens when the main thread runs its queue }
procedure TTestFmxAppDataStart.TestWarning_FromThread_OpensTheLogWindow;
VAR Worker: TThread;
begin
  createQueuedForms;

  Worker:= TThread.CreateAnonymousThread(
    procedure
    begin
      TAppDataCore.LogWarn('Test warning from a thread');
    end);
  Worker.FreeOnTerminate:= FALSE;
  TRY
    Worker.Start;
    Worker.WaitFor;
  FINALLY
    FreeAndNil(Worker);
  END;
  CheckSynchronize;

  Assert.IsNotNull(findLogForm, 'A warning of a thread must create the log window too');
end;


procedure TTestFmxAppDataStart.TestWarning_ShowLogOnErrorOff_OpensNothing;
begin
  createQueuedForms;
  AppData.ShowLogOnError:= FALSE;

  TAppDataCore.LogWarn('Test warning');

  Assert.IsNull(findLogForm, 'With ShowLogOnError off a warning opens nothing');
end;


{ The first form that FMX creates becomes the main form, and the log window must never be that one }
procedure TTestFmxAppDataStart.TestWarning_BeforeTheMainForm_OpensNothing;
begin
  createQueuedForms;
  Application.MainForm:= NIL;

  TAppDataCore.LogWarn('Test warning');

  Assert.IsNull(findLogForm, 'Without a main form a warning opens nothing');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestFmxAppDataStart);

end.
