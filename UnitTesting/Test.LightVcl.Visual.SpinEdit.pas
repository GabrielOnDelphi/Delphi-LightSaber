unit Test.LightVcl.Visual.SpinEdit;

{=============================================================================================================
   Unit tests for LightVcl.Visual.SpinEdit.pas
   Tests the input validation of TCubicSpinEdit.Change: a typed value outside MinValue..MaxValue
   paints the box orange and does NOT fire OnChange. MinValue = MaxValue (both 0 by default) means "no range".
   The value is typed through Text, because TSpinEdit.GetValue reads the text and does not clamp it.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  Winapi.Windows,
  Vcl.Controls,
  Vcl.Forms,
  Vcl.Graphics,
  Vcl.ExtCtrls,
  LightCore.Colors,
  LightVcl.Visual.SpinEdit,
  LightVcl.Visual.SpinEditDelayed;

type
  [TestFixture]
  TTestCubicSpinEditRange = class
  private
    FForm: TForm;
    FSpin: TCubicSpinEdit;
    FOnChangeCount: Integer;
    procedure OnChangeHandler(Sender: TObject);
    procedure TypeText(const aMin, aMax: Integer; const aText: string);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    { MinValue is 0: the common case (an "amount" box) }
    [Test]
    procedure Test_MinZero_BelowMin_NoOnChange;
    [Test]
    procedure Test_MinZero_AboveMax_NoOnChange;
    [Test]
    procedure Test_MinZero_InRange_FiresOnChange;

    { MaxValue is 0 }
    [Test]
    procedure Test_MaxZero_AboveMax_NoOnChange;

    { Both limits set, none 0 }
    [Test]
    procedure Test_BothSet_BelowMin_NoOnChange;

    { No range }
    [Test]
    procedure Test_NoRange_AnyValue_FiresOnChange;
  end;


  { TSpinEdit.WMSize never lets the spin edit get shorter than its font needs (Vcl.Samples.Spin.pas:528-537).
    A TCubicSpinEditSplit panel shorter than that cuts the bottom of the spin edit, because Windows clips a child window to its parent.
    Seen: the default panel height (22) and C:\Projects\LightSaber\FrameVCL\FormPower.dfm (23) against 24 px for Segoe UI 9 at 96 DPI. }
  [TestFixture]
  TTestCubicSpinEditSplitHeight = class
  public
    [Test]
    [TestCase('Default height', '0')]
    [TestCase('Height 23, as in FormPower.dfm', '23')]
    procedure TestSpinEditNotCut(PanelHeight: Integer);
  end;


  { A form that goes to a monitor with a larger scale and comes back must show its number boxes with their old height }
  [TestFixture]
  TTestSpinEditScaling = class
  private
    function heightAfterRoundTrips(Split: Boolean; StartHeight: Integer; OUT HeightBefore: Integer): Integer;
  public
    [Test]
    [TestCase('Split, default height', 'True,0')]
    [TestCase('Split, height 23', 'True,23')]
    [TestCase('Split, taller than its font needs', 'True,40')]
    [TestCase('Plain, default height', 'False,0')]
    [TestCase('Plain, height 27', 'False,27')]
    procedure TestHeightComesBack(Split: Boolean; StartHeight: Integer);
  end;


  { TCubicSpinEditD (LightVcl.Visual.SpinEditDelayed.pas) fires OnChanged some time after the last change.
    The tests call the timer event themselves, so they do not wait }
  [TestFixture]
  TTestSpinEditDelayed = class
  private
    FForm: TForm;
    FSpin: TCubicSpinEditD;
    FReported: Integer;
    procedure OnChangedHandler(Sender: TObject);
    function  delayTimer(Spin: TCubicSpinEditD): TTimer;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestNoChange_TimerIsOff;
    [Test]
    procedure TestLoadedFromDfm_TimerIsOff;
    [Test]
    procedure TestChange_StartsTimer;

    [Test]
    [TestCase('Below a MinValue of 0', '0,100,-5,0')]
    [TestCase('Above a MaxValue of 0', '-10,0,5,0')]
    [TestCase('Above MaxValue', '0,100,250,100')]
    [TestCase('Below MinValue', '5,100,1,5')]
    [TestCase('In range', '0,100,40,40')]
    [TestCase('No range', '0,0,-5,-5')]
    [TestCase('No range and a large value', '0,0,50000,50000')]
    [TestCase('Only MinValue is set', '1,0,50,50')]
    [TestCase('Only a negative MaxValue is set', '0,-1,-50,-50')]
    procedure TestReportedValue(aMin, aMax, Typed, Expected: Integer);
  end;


implementation


procedure TTestCubicSpinEditRange.OnChangeHandler(Sender: TObject);
begin
  Inc(FOnChangeCount);
end;


procedure TTestCubicSpinEditRange.Setup;
begin
  FForm:= TForm.CreateNew(NIL);
  FSpin:= TCubicSpinEdit.Create(FForm);
  FSpin.Parent:= FForm;
  FSpin.OnChange:= OnChangeHandler;
  FOnChangeCount:= 0;
end;


procedure TTestCubicSpinEditRange.TearDown;
begin
  FreeAndNil(FForm);   { Owns FSpin }
end;


{ Sets the range, then types aText. The counter counts only the OnChange calls of the typed text. }
procedure TTestCubicSpinEditRange.TypeText(const aMin, aMax: Integer; const aText: string);
begin
  FSpin.MinValue:= aMin;
  FSpin.MaxValue:= aMax;
  FOnChangeCount:= 0;
  FSpin.Text:= aText;
end;


procedure TTestCubicSpinEditRange.Test_MinZero_BelowMin_NoOnChange;
begin
  TypeText(0, 60, '-5');
  Assert.AreEqual(0, FOnChangeCount, '-5 is below MinValue 0: OnChange must not fire');
  Assert.AreEqual(Integer(clOrange), Integer(FSpin.Color), 'An out-of-range value paints the box orange');
end;


procedure TTestCubicSpinEditRange.Test_MinZero_AboveMax_NoOnChange;
begin
  TypeText(0, 60, '75');
  Assert.AreEqual(0, FOnChangeCount, '75 is above MaxValue 60: OnChange must not fire');
  Assert.AreEqual(Integer(clOrange), Integer(FSpin.Color));
end;


procedure TTestCubicSpinEditRange.Test_MinZero_InRange_FiresOnChange;
begin
  TypeText(0, 60, '30');
  Assert.IsTrue(FOnChangeCount > 0, '30 is inside 0..60: OnChange must fire');
  Assert.AreEqual(Integer(clWindow), Integer(FSpin.Color));
end;


procedure TTestCubicSpinEditRange.Test_MaxZero_AboveMax_NoOnChange;
begin
  TypeText(-10, 0, '5');
  Assert.AreEqual(0, FOnChangeCount, '5 is above MaxValue 0: OnChange must not fire');
end;


procedure TTestCubicSpinEditRange.Test_BothSet_BelowMin_NoOnChange;
begin
  TypeText(1, 10, '-3');
  Assert.AreEqual(0, FOnChangeCount, '-3 is below MinValue 1: OnChange must not fire');
end;


procedure TTestCubicSpinEditRange.Test_NoRange_AnyValue_FiresOnChange;
begin
  TypeText(0, 0, '-5');
  Assert.IsTrue(FOnChangeCount > 0, 'MinValue = MaxValue = 0 means no range: OnChange must fire');
  Assert.AreEqual(Integer(clWindow), Integer(FSpin.Color));
end;


{ PanelHeight 0 keeps the height the constructor sets. }
procedure TTestCubicSpinEditSplitHeight.TestSpinEditNotCut(PanelHeight: Integer);
var
  Form: TForm;
  Split: TCubicSpinEditSplit;
  SpinBottom: Integer;
begin
  Form:= TForm.CreateNew(NIL);
  try
    Split:= TCubicSpinEditSplit.Create(Form);
    Split.Parent:= Form;
    if PanelHeight > 0
    then Split.Height:= PanelHeight;
    Split.Spin.HandleNeeded;   { The spin edit measures its height in CreateWnd (TCustomEdit.UpdateHeight) }

    SpinBottom:= Split.Spin.Top + Split.Spin.Height;
    Assert.IsTrue(SpinBottom <= Split.ClientHeight,
      'The spin edit ends at ' + IntToStr(SpinBottom) + ' px, below the panel client height of ' + IntToStr(Split.ClientHeight) + ' px, so its bottom is cut');
  finally
    FreeAndNil(Form);   { Owns Split }
  end;
end;


{ Scales the form to 150 % and back, three times. The font of the boxes comes from the form, as in every program }
function TTestSpinEditScaling.heightAfterRoundTrips(Split: Boolean; StartHeight: Integer; OUT HeightBefore: Integer): Integer;
var
  Form: TForm;
  Box: TWinControl;
  i, StartPPI: Integer;
begin
  Form:= TForm.CreateNew(NIL);
  try
    Form.Font.Name:= 'Tahoma';
    Form.Font.Size:= 8;
    if Split
    then Box:= TCubicSpinEditSplit.Create(Form)
    else Box:= TCubicSpinEdit.Create(Form);
    Box.Parent:= Form;
    if StartHeight > 0
    then Box.Height:= StartHeight;
    Form.HandleNeeded;
    Box.HandleNeeded;
    if Split
    then TCubicSpinEditSplit(Box).Spin.HandleNeeded;

    HeightBefore:= Box.Height;
    StartPPI:= Form.CurrentPPI;
    for i:= 1 to 3 do
     begin
      Form.ScaleForPPI(MulDiv(StartPPI, 3, 2));
      Assert.IsTrue(Box.Height > HeightBefore, 'The box must be taller at 150 %');
      Form.ScaleForPPI(StartPPI);
     end;
    Result:= Box.Height;

    if Split
    then Assert.IsTrue(TCubicSpinEditSplit(Box).Spin.Top + TCubicSpinEditSplit(Box).Spin.Height <= Box.ClientHeight, 'The panel cuts the spin edit');
  finally
    FreeAndNil(Form);   { Owns Box }
  end;
end;


procedure TTestSpinEditScaling.TestHeightComesBack(Split: Boolean; StartHeight: Integer);
var HeightBefore, HeightAfter: Integer;
begin
  HeightAfter:= heightAfterRoundTrips(Split, StartHeight, HeightBefore);
  Assert.IsTrue(Abs(HeightAfter - HeightBefore) <= 1, 'Height before: ' + IntToStr(HeightBefore) + ', after three round trips: ' + IntToStr(HeightAfter));   { 1 pixel: the rounding of the VCL }
end;


procedure TTestSpinEditDelayed.OnChangedHandler(Sender: TObject);
begin
  FReported:= FSpin.Value;
end;


procedure TTestSpinEditDelayed.Setup;
begin
  FForm:= TForm.CreateNew(NIL);
  FSpin:= TCubicSpinEditD.Create(FForm);
  FSpin.Parent:= FForm;
  FSpin.OnChanged:= OnChangedHandler;
  FReported:= -999;
end;


procedure TTestSpinEditDelayed.TearDown;
begin
  FreeAndNil(FForm);   { Owns FSpin }
end;


{ The timer is a private field, but the spin edit owns it }
function TTestSpinEditDelayed.delayTimer(Spin: TCubicSpinEditD): TTimer;
var i: Integer;
begin
  Result:= NIL;
  for i:= 0 to Spin.ComponentCount-1 do
    if Spin.Components[i] is TTimer
    then Result:= TTimer(Spin.Components[i]);
  Assert.IsNotNull(Result, 'The spin edit owns no timer');
end;


procedure TTestSpinEditDelayed.TestNoChange_TimerIsOff;
begin
  Assert.IsFalse(delayTimer(FSpin).Enabled, 'Nobody changed the value: OnChanged must not be on its way');
end;


procedure TTestSpinEditDelayed.TestLoadedFromDfm_TimerIsOff;
var
  Stream: TMemoryStream;
  Loaded: TCubicSpinEditD;
begin
  Stream:= TMemoryStream.Create;
  try
    FSpin.OnChanged:= NIL;   { The method of a test class cannot be written to a DFM }
    FSpin.Value:= 7;
    Stream.WriteComponent(FSpin);
    Stream.Position:= 0;

    Loaded:= TCubicSpinEditD.Create(FForm);
    Loaded.Parent:= FForm;
    Stream.ReadComponent(Loaded);
    Assert.AreEqual(7, Loaded.Value, 'Precondition: the value was read');
    Assert.IsFalse(delayTimer(Loaded).Enabled, 'Reading the DFM is not a change made by the user');
  finally
    FreeAndNil(Stream);
  end;
end;


procedure TTestSpinEditDelayed.TestChange_StartsTimer;
begin
  FSpin.Text:= '3';
  Assert.IsTrue(delayTimer(FSpin).Enabled);
end;


procedure TTestSpinEditDelayed.TestReportedValue(aMin, aMax, Typed, Expected: Integer);
var DelayTmr: TTimer;
begin
  FSpin.MinValue:= aMin;
  FSpin.MaxValue:= aMax;
  FSpin.Text:= IntToStr(Typed);

  DelayTmr:= delayTimer(FSpin);
  DelayTmr.OnTimer(DelayTmr);
  Assert.AreEqual(Expected, FReported);
end;


initialization
  TDUnitX.RegisterTestFixture(TTestSpinEditDelayed);
  TDUnitX.RegisterTestFixture(TTestSpinEditScaling);
  TDUnitX.RegisterTestFixture(TTestCubicSpinEditRange);
  TDUnitX.RegisterTestFixture(TTestCubicSpinEditSplitHeight);

end.
