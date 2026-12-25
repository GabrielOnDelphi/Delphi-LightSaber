unit Test.LightVcl.Graph.RainDropParamEditorForm;

{=============================================================================================================
   Unit tests for LightVcl.Graph.RainDropParamEditorForm.pas
   Tests how the RainDrop editor form moves values between the RRaindropParams record and its controls.

   The tests create the form, but never show it.
   Each test sets Form.Params right after it creates the form: every control writes into that record when it changes, and OnDestroy asserts that it is set.
   Includes TestInsight support: define TESTINSIGHT in project options.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  Vcl.Forms,
  LightCore.Graph.RainDropParams;

type
  [TestFixture]
  TTestRainDropParamEditor = class
  private
    FParams: RRaindropParams;
    FAppError: string;                 { The exception that Application got, see TestDestroy_HostFreedFirst_NoError }
    procedure appException(Sender: TObject; E: Exception);
  public
    [Setup]
    procedure Setup;

    [Test]
    procedure TestGuiFromObject_ShowsTheRecord;

    [Test]
    procedure TestGuiFromObject_KeepsTheRecord;

    [Test]
    procedure TestControlChange_WritesIntoTheRecord;

    [Test]
    procedure TestTypedValue_TooSmall_IsLimited;

    [Test]
    procedure TestTypedValue_TooBig_IsLimited;

    [Test]
    procedure TestReset_WritesTheDefaults;

    [Test]
    procedure TestDestroy_HostFreedFirst_NoError;
  end;

implementation

uses
  LightVcl.Graph.RainDropParamEditorForm;


{ Every value is inside the limits of its control, and none is the default of RRaindropParams.Reset or the value of the DFM }
procedure TTestRainDropParamEditor.Setup;
begin
  FParams.Reset;
  FParams.TargetFPS      := 37;
  FParams.WaveAplitude   := 7;
  FParams.WaveTravelDist := 333;
  FParams.DropInterval   := 444;
  FParams.Damping        := 41;
  FParams.AdvancedMode   := TRUE;
  FParams.MouseDrops     := TRUE;
  FParams.MouseDropInterv:= 555;
end;


procedure TTestRainDropParamEditor.TestGuiFromObject_ShowsTheRecord;
var
  Form: TfrmRainEditor;
begin
  Application.CreateForm(TfrmRainEditor, Form);
  try
    Form.Params:= @FParams;
    Form.GuiFromObject;

    Assert.AreEqual(37,  Form.spnTargetFPS.Value, 'TargetFPS');
    Assert.AreEqual(7,   Form.trkWaveAmp.Position, 'WaveAplitude');
    Assert.AreEqual(333, Form.trkTravelDist.Position, 'WaveTravelDist');
    Assert.AreEqual(444, Form.trkDropInterv.Position, 'DropInterval');
    Assert.AreEqual(41,  Form.trkDamping.Position, 'Damping');
    Assert.AreEqual(555, Form.spnMouseInterv.Value, 'MouseDropInterv');
    Assert.IsTrue(Form.chkMouseDrops.Checked, 'MouseDrops');
    Assert.IsTrue(Form.grpAdvanced.Visible, 'AdvancedMode');
  finally
    FreeAndNil(Form);
  end;
end;


{ Filling the controls fires their OnChange. That must not write the values of the controls that are not filled yet into the record }
procedure TTestRainDropParamEditor.TestGuiFromObject_KeepsTheRecord;
var
  Form: TfrmRainEditor;
begin
  Application.CreateForm(TfrmRainEditor, Form);
  try
    Form.Params:= @FParams;
    Form.GuiFromObject;

    Assert.AreEqual(37,  FParams.TargetFPS, 'TargetFPS');
    Assert.AreEqual(7,   FParams.WaveAplitude, 'WaveAplitude');
    Assert.AreEqual(333, FParams.WaveTravelDist, 'WaveTravelDist');
    Assert.AreEqual(444, FParams.DropInterval, 'DropInterval');
    Assert.AreEqual(41,  Integer(FParams.Damping), 'Damping');
    Assert.AreEqual(555, FParams.MouseDropInterv, 'MouseDropInterv');
    Assert.IsTrue(FParams.MouseDrops, 'MouseDrops');
    Assert.IsTrue(FParams.AdvancedMode, 'AdvancedMode');
  finally
    FreeAndNil(Form);
  end;
end;


{ The guard of GuiFromObject must be off again afterwards }
procedure TTestRainDropParamEditor.TestControlChange_WritesIntoTheRecord;
var
  Form: TfrmRainEditor;
begin
  Application.CreateForm(TfrmRainEditor, Form);
  try
    Form.Params:= @FParams;
    Form.GuiFromObject;
    Form.trkDamping.Position:= 22;
    Form.spnTargetFPS.Value := 55;

    Assert.AreEqual(22,  Integer(FParams.Damping), 'Damping');
    Assert.AreEqual(55,  FParams.TargetFPS, 'TargetFPS');
    Assert.AreEqual(333, FParams.WaveTravelDist, 'A control that did not change');
  finally
    FreeAndNil(Form);
  end;
end;


{ A typed text, before the box loses the focus. BioniX divides by TargetFPS and gives MouseDropInterv to a timer }
procedure TTestRainDropParamEditor.TestTypedValue_TooSmall_IsLimited;
var
  Form: TfrmRainEditor;
begin
  Application.CreateForm(TfrmRainEditor, Form);
  try
    Form.Params:= @FParams;
    Form.GuiFromObject;
    Form.spnTargetFPS.Text  := '0';
    Form.spnMouseInterv.Text:= '-5';
    Form.btnOkClick(Form.btnOk);

    Assert.AreEqual(1,  FParams.TargetFPS, 'MinValue of spnTargetFPS');
    Assert.AreEqual(10, FParams.MouseDropInterv, 'MinValue of spnMouseInterv');
  finally
    FreeAndNil(Form);
  end;
end;


procedure TTestRainDropParamEditor.TestTypedValue_TooBig_IsLimited;
var
  Form: TfrmRainEditor;
begin
  Application.CreateForm(TfrmRainEditor, Form);
  try
    Form.Params:= @FParams;
    Form.GuiFromObject;
    Form.spnTargetFPS.Text  := '999';
    Form.spnMouseInterv.Text:= '99999';
    Form.btnOkClick(Form.btnOk);

    Assert.AreEqual(100,  FParams.TargetFPS, 'MaxValue of spnTargetFPS');
    Assert.AreEqual(1000, FParams.MouseDropInterv, 'MaxValue of spnMouseInterv');
  finally
    FreeAndNil(Form);
  end;
end;


procedure TTestRainDropParamEditor.TestReset_WritesTheDefaults;
var
  Form: TfrmRainEditor;
begin
  Application.CreateForm(TfrmRainEditor, Form);
  try
    Form.Params:= @FParams;
    Form.GuiFromObject;
    Form.btnResetClick(Form.btnReset);

    Assert.AreEqual(24,  FParams.TargetFPS, 'TargetFPS');
    Assert.AreEqual(24,  Form.spnTargetFPS.Value, 'TargetFPS on the form');
    Assert.AreEqual(150, FParams.DropInterval, 'DropInterval');
    Assert.AreEqual(150, Form.trkDropInterv.Position, 'DropInterval on the form');
    Assert.IsTrue(FParams.AdvancedMode, 'Reset keeps the Advanced group as the user has it');
  finally
    FreeAndNil(Form);
  end;
end;


procedure TTestRainDropParamEditor.appException(Sender: TObject; E: Exception);
begin
  FAppError:= E.ClassName+ ': '+ E.Message;
end;


{ A program can move Container into a form of its own. When that form is freed first, it frees Container too.
  TCustomForm.DoDestroy sends an exception of OnDestroy to Application.HandleException, so it is caught here through Application.OnException. }
procedure TTestRainDropParamEditor.TestDestroy_HostFreedFirst_NoError;
var
  Host: TForm;
  Editor: TfrmRainEditor;
  OldHandler: TExceptionEvent;
begin
  FAppError:= '';
  Editor:= NIL;
  OldHandler:= Application.OnException;
  Application.OnException:= appException;
  Host:= TForm.CreateNew(NIL);         { Never shown }
  try
    Application.CreateForm(TfrmRainEditor, Editor);
    Editor.Params:= @FParams;
    Editor.Container.Parent:= Host;

    FreeAndNil(Host);
    Assert.IsTrue(Editor.Container = NIL, 'Precondition: the host freed Container');
    FreeAndNil(Editor);
    Assert.AreEqual('', FAppError, 'The editor raised in OnDestroy');
  finally
    FreeAndNil(Editor);
    FreeAndNil(Host);
    Application.OnException:= OldHandler;
  end;
end;


initialization
  TDUnitX.RegisterTestFixture(TTestRainDropParamEditor);

end.
