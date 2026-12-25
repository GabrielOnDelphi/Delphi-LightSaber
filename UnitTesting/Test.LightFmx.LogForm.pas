unit Test.LightFmx.LogForm;

{=============================================================================================================
   2026.01.31
   Unit tests for LightFmx.Common.LogForm.pas
   Tests the FMX log form window functionality.

   Note: Full GUI testing requires FMX application context.
   These tests focus on form creation and basic state management.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  System.UITypes,        { TCloseAction (System.UITypes.pas:109) — FMX does not redeclare it the way Vcl.Forms does. }
  FMX.Forms,
  LightCore.LogTypes;

type
  [TestFixture]
  TTestFmxLogForm = class
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { Form Creation Tests }
    [Test]
    procedure TestFormCreate_LogViewerAssigned;

    [Test]
    procedure TestFormCreate_LogFilterAssigned;

    { Close Behavior Tests }
    [Test]
    procedure TestFormClose_HidesInsteadOfClose;

    { Layout Tests }
    [Test]
    procedure TestCheckBoxes_FitTheirText;

    [Test]
    procedure TestCheckBoxes_DoNotCoverTheFilter;
  end;

implementation

uses
  FMX.StdCtrls,
  LightFmx.Visual.CheckBox,
  LightCore.AppData,           { TAutoState / asNone }
  LightFmx.Common.LogForm,
  LightFmx.Common.AppData;


procedure TTestFmxLogForm.Setup;
begin
  // Note: AppData must be initialized before creating the log form
  // This is typically done by the application startup
end;


procedure TTestFmxLogForm.TearDown;
begin
  // Cleanup handled by individual tests
end;


{ Form Creation Tests }

procedure TTestFmxLogForm.TestFormCreate_LogViewerAssigned;
var
  Form: TfrmRamLog;
begin
  // Skip test if AppData is not initialized
  if AppData = NIL then
    Assert.Pass('Test skipped: AppData not initialized');

  { asNone, and never the plain TComponent constructor: TfrmRamLog descends from TLightForm, whose Loaded
    raises unless AutoState was set BEFORE streaming - "Form was not created via AppData.CreateForm()!".
    Applies to every TfrmRamLog.Create below too. }
  Form:= TfrmRamLog.Create(NIL, asNone);
  try
    Assert.IsNotNull(Form.LogViewer, 'LogViewer should be assigned');
    Assert.IsNotNull(Form.LogViewer.RamLog, 'LogViewer.RamLog should be assigned');
  finally
    FreeAndNil(Form);
  end;
end;


procedure TTestFmxLogForm.TestFormCreate_LogFilterAssigned;
var
  Form: TfrmRamLog;
begin
  if AppData = NIL then
    Assert.Pass('Test skipped: AppData not initialized');

  Form:= TfrmRamLog.Create(NIL, asNone);
  try
    Assert.IsNotNull(Form.LogFilter, 'LogFilter should be assigned');
  finally
    FreeAndNil(Form);
  end;
end;


{ Close Behavior Tests }

procedure TTestFmxLogForm.TestFormClose_HidesInsteadOfClose;
var
  Form: TfrmRamLog;
  CloseAction: TCloseAction;
begin
  if AppData = NIL then
    Assert.Pass('Test skipped: AppData not initialized');

  Form:= TfrmRamLog.Create(NIL, asNone);
  try
    CloseAction:= TCloseAction.caNone;
    Form.FormClose(Form, CloseAction);
    Assert.AreEqual(TCloseAction.caHide, CloseAction, 'Form should hide on close, not destroy');
  finally
    FreeAndNil(Form);
  end;
end;


{ Layout Tests }

procedure TTestFmxLogForm.TestCheckBoxes_FitTheirText;

  procedure checkOne(CheckBox: TCheckBox);
  VAR
    OldWidth: Single;
  begin
    Assert.IsTrue(CheckBox is TLightCheckBox, CheckBox.Name + ' must be a TLightCheckBox');
    Assert.IsTrue(TLightCheckBox(CheckBox).AutoSize, CheckBox.Name + ' must have AutoSize');

    CheckBox.ApplyStyleLookup;
    OldWidth:= CheckBox.Width;
    CheckBox.Text:= CheckBox.Text + ' and a longer translation';
    Assert.IsTrue(CheckBox.Width > OldWidth + 50, CheckBox.Name + ' must grow with its text');
  end;

var
  Form: TfrmRamLog;
begin
  Form:= TfrmRamLog.Create(NIL, asNone);
  try
    checkOne(Form.chkShowDate);
    checkOne(Form.chkShowTime);
    checkOne(Form.chkLogOnError);
    checkOne(Form.chkScrollDown);
  finally
    FreeAndNil(Form);
  end;
end;


procedure TTestFmxLogForm.TestCheckBoxes_DoNotCoverTheFilter;
var
  Form: TfrmRamLog;
begin
  Form:= TfrmRamLog.Create(NIL, asNone);
  try
    Form.chkShowDate.ApplyStyleLookup;
    Form.chkShowTime.ApplyStyleLookup;
    Form.chkLogOnError.ApplyStyleLookup;
    Form.chkScrollDown.ApplyStyleLookup;

    { # The order from left to right }
    Assert.IsTrue(Form.chkShowDate.BoundsRect.Right   <= Form.chkShowTime.Position.X,   'Show date must end before Show time');
    Assert.IsTrue(Form.chkShowTime.BoundsRect.Right   <= Form.chkLogOnError.Position.X, 'Show time must end before Show log on error');
    Assert.IsTrue(Form.chkLogOnError.BoundsRect.Right <= Form.chkScrollDown.Position.X, 'Show log on error must end before Scroll down');

    Assert.IsTrue(Form.chkScrollDown.BoundsRect.Right <= Form.LogFilter.Position.X,
      'Scroll down ends at ' + FloatToStr(Form.chkScrollDown.BoundsRect.Right) + ', the filter starts at ' + FloatToStr(Form.LogFilter.Position.X));
  finally
    FreeAndNil(Form);
  end;
end;


initialization
  TDUnitX.RegisterTestFixture(TTestFmxLogForm);

end.
