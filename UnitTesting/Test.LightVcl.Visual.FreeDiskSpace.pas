unit Test.LightVcl.Visual.FreeDiskSpace;

{=============================================================================================================
   Unit tests for LightVcl.Visual.FreeDiskSpace.pas
   TFreeDiskSpace: a scroll box with one label and one progress bar per drive.

   The tests need at least one drive with a disk in it; drive C: always has one.

   Also holds the tests of five controls that have no test unit of their own:
     LightVcl.Visual.FloatSpinEdit.pas, GraphChart.pas, CaptionedThumb.pas, GradientPanel.pas, GroupBox.pas
   No test shows a window: the forms are created but never shown.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  Winapi.Windows,
  System.SysUtils,
  System.Classes,
  System.TypInfo,
  Vcl.Graphics,
  Vcl.Controls,
  Vcl.StdCtrls,
  Vcl.ComCtrls,
  Vcl.Forms,
  LightVcl.Visual.FreeDiskSpace,
  LightVcl.Visual.FloatSpinEdit,
  LightVcl.Visual.GraphChart,
  LightVcl.Visual.CaptionedThumb,
  LightVcl.Visual.GradientPanel,
  LightVcl.Visual.GroupBox;

type
  [TestFixture]
  TTestFloatSpinEdit = class
  private
    Form: TForm;
    Spin: TLightFloatSpinEdit;
    ChangeCount: Integer;
    function  innerEdit: TEdit;
    procedure checkValue(Expected: Double; CONST Msg: string);
    procedure spinChanged(Sender: TObject);
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestTyping_NegativeFraction;

    [Test]
    procedure TestTyping_ReplaceLastDecimal;

    [Test]
    procedure TestTyping_InvalidCharsAreRemoved;

    [Test]
    procedure TestExit_EmptyTextShowsTheValue;

    [Test]
    procedure TestExit_ValueIsClamped;

    [Test]
    procedure TestEnabled_AfterWindowWasCreatedDisabled;

    [Test]
    procedure TestDfm_NonDefaultValuesAreStored;

    [Test]
    procedure TestReal2Str;
  end;


  [TestFixture]
  TTestGraphChart = class
  private
    Chart: TFastQChart;
    procedure fillSerie(Serie: TSerie);
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestDrawChart_NoDataPoints;

    [Test]
    procedure TestDrawChart_SecondSerieEmpty;

    [Test]
    procedure TestDrawChart_ControlSmallerThanMargins;

    [Test]
    procedure TestDrawChart_LastXLabelIsDrawn;

    [Test]
    procedure TestDrawChart_WiskerWithoutSecondMatrix;

    [Test]
    procedure TestScale_96And192;

    [Test]
    procedure TestScale_LegendInside;
  end;


  [TestFixture]
  TTestCaptionedThumb = class
  private
    EnterCount, LeaveCount: Integer;
    procedure mouseEntered(Sender: TObject);
    procedure mouseLeft   (Sender: TObject);
  public
    [Test]
    procedure TestMouseEvents;

    [Test]
    procedure TestCreateThumbnail_MissingFileLeavesNoControl;
  end;


  [TestFixture]
  TTestPaintedControls = class
  public
    [Test]
    procedure TestGradPanel_SystemColor;

    [Test]
    procedure TestGroupBox_BoldCaptionKeepsItalic;
  end;


  [TestFixture]
  TTestFreeDiskSpace = class
  private
    function firstProgressBar(Box: TFreeDiskSpace): TProgressBar;
  public
    [Test]
    procedure TestCreate_ProgressBarLayoutAt96;

    [Test]
    procedure TestHiDpi_ProgressBarScalesAt144;
  end;


implementation

type
  TFastQChartAccess = class(TFastQChart);   { Opens the protected GraphRect and TextHeight }


function TTestFreeDiskSpace.firstProgressBar(Box: TFreeDiskSpace): TProgressBar;
begin
  for VAR i:= 0 to Box.ControlCount - 1 do
    if Box.Controls[i] is TProgressBar
    then EXIT(TProgressBar(Box.Controls[i]));
  Result:= NIL;
end;


{ The design values of the first progress bar on a 96 PPI form: Left 20, Height 14, Width 270 }
procedure TTestFreeDiskSpace.TestCreate_ProgressBarLayoutAt96;
VAR
  Form: TForm;
  Box: TFreeDiskSpace;
  Bar: TProgressBar;
begin
  Form:= TForm.CreateNew(NIL);
  try
    Box:= TFreeDiskSpace.Create(Form);
    Box.Parent:= Form;
    Box.HandleNeeded;
    Assert.IsTrue(Box.DriveCount > 0, 'Precondition: at least one drive (C:) was found');

    Bar:= firstProgressBar(Box);
    Assert.IsNotNull(Bar, 'Precondition: the first drive has a progress bar');
    Assert.AreEqual('Left=20 Height=14 Width=270',
                    'Left=' + IntToStr(Bar.Left) + ' Height=' + IntToStr(Bar.Height) + ' Width=' + IntToStr(Bar.Width));
  finally
    FreeAndNil(Form);
  end;
end;


{ A form that opens at 150 % (144 PPI). VCL scales the form and every child it holds before any window exists
  (here: ScaleForPPI on a form without a window, then TControl.SetParent scales the box and its children to the form's PPI).
  A size written in CreateWnd would land after that scaling and stay at its 96 PPI value. }
procedure TTestFreeDiskSpace.TestHiDpi_ProgressBarScalesAt144;
CONST
  PPI = 144;
VAR
  Form: TForm;
  Box: TFreeDiskSpace;
  Bar: TProgressBar;
begin
  Form:= TForm.CreateNew(NIL);
  try
    Form.ScaleForPPI(PPI);
    Box:= TFreeDiskSpace.Create(Form);
    Box.Parent:= Form;
    Assert.AreEqual(PPI, Box.CurrentPPI, 'Precondition: the box was scaled to 144 PPI before the window exists');

    Box.HandleNeeded;
    Bar:= firstProgressBar(Box);
    Assert.IsNotNull(Bar, 'Precondition: the first drive has a progress bar');

    { Left 20 -> 30, Height 14 -> 21, Width 270 -> 405 (TControl.ChangeScale scales the right edge: MulDiv(20 + 270) - MulDiv(20)). One string, so a failure shows all numbers }
    Assert.AreEqual(
      'Left=' + IntToStr(MulDiv(20, PPI, 96)) + ' Height=' + IntToStr(MulDiv(14, PPI, 96)) + ' Width=' + IntToStr(MulDiv(20 + 270, PPI, 96) - MulDiv(20, PPI, 96)),
      'Left=' + IntToStr(Bar.Left)            + ' Height=' + IntToStr(Bar.Height)          + ' Width=' + IntToStr(Bar.Width),
      'Progress bar at 144 PPI');
  finally
    FreeAndNil(Form);
  end;
end;



{-------------------------------------------------------------------------------------------------------------
   Helpers
-------------------------------------------------------------------------------------------------------------}

{ The pixels of the bitmap as a string, so two bitmaps can be compared }
function bitmapBytes(BMP: TBitmap): TBytes;
VAR
  Stream: TBytesStream;
begin
  Stream:= TBytesStream.Create;
  try
    BMP.SaveToStream(Stream);
    Result:= Copy(Stream.Bytes, 0, Stream.Size);
  finally
    FreeAndNil(Stream);
  end;
end;


function sameBytes(CONST A, B: TBytes): Boolean;
begin
  Result:= (Length(A) = Length(B)) AND CompareMem(Pointer(A), Pointer(B), Length(A));
end;


{ The control as it paints itself. Its window is created but not shown. The caller frees the bitmap }
function paintControl(Control: TWinControl): TBitmap;
begin
  Result:= TBitmap.Create;
  try
    Result.PixelFormat:= pf24bit;
    Result.SetSize(Control.Width, Control.Height);
    Result.Canvas.Lock;                        { TWinControl.MainWndProc calls FreeMemoryContexts, which frees the DC of every bitmap canvas that is not locked. The rest of PaintTo would then draw nowhere }
    try
      Control.PaintTo(Result.Canvas.Handle, 0, 0);
    finally
      Result.Canvas.Unlock;
    end;
  except
    FreeAndNil(Result);
    raise;
  end;
end;



{-------------------------------------------------------------------------------------------------------------
   TLightFloatSpinEdit
-------------------------------------------------------------------------------------------------------------}

procedure TTestFloatSpinEdit.Setup;
begin
  Form:= TForm.CreateNew(NIL);
  Spin:= TLightFloatSpinEdit.Create(Form);     { MinValue -10, MaxValue 10, Decimals 2 }
  Spin.Parent:= Form;
  Spin.OnChange:= spinChanged;
  ChangeCount:= 0;
end;


procedure TTestFloatSpinEdit.TearDown;
begin
  FreeAndNil(Form);        { Also frees Spin }
end;


procedure TTestFloatSpinEdit.spinChanged(Sender: TObject);
begin
  Inc(ChangeCount);
end;


function TTestFloatSpinEdit.innerEdit: TEdit;
begin
  for VAR i:= 0 to Spin.ControlCount - 1 do
    if Spin.Controls[i] is TEdit
    then EXIT(TEdit(Spin.Controls[i]));
  Result:= NIL;
  Assert.Fail('TLightFloatSpinEdit has no edit box');
end;


procedure TTestFloatSpinEdit.checkValue(Expected: Double; CONST Msg: string);
begin
  Assert.IsTrue(Abs(Spin.Value - Expected) < 1E-9, Msg + '. Expected ' + FloatToStr(Expected) + ', got ' + FloatToStr(Spin.Value));
end;


{ The user replaces 3.7 with -0.5, one key after the other. Each key is added to the text that the control shows at that moment }
procedure TTestFloatSpinEdit.TestTyping_NegativeFraction;
begin
  Spin.Value:= 3.7;
  innerEdit.Text:= '-';
  innerEdit.Text:= innerEdit.Text + '0';
  innerEdit.Text:= innerEdit.Text + FormatSettings.DecimalSeparator;
  innerEdit.Text:= innerEdit.Text + '5';
  checkValue(-0.5, 'Typed -0.5');
end;


{ The user deletes the last digit of 0.5 and types 7 }
procedure TTestFloatSpinEdit.TestTyping_ReplaceLastDecimal;
begin
  Spin.Value:= 0.5;
  Assert.AreEqual('0' + FormatSettings.DecimalSeparator + '5', innerEdit.Text, 'Precondition');

  innerEdit.Text:= '0' + FormatSettings.DecimalSeparator;    { Backspace }
  ChangeCount:= 0;
  innerEdit.Text:= innerEdit.Text + '7';
  checkValue(0.7, 'Changed 0.5 to 0.7');
  Assert.AreEqual(1, ChangeCount, 'One change of the value triggers OnChange once');
end;


procedure TTestFloatSpinEdit.TestTyping_InvalidCharsAreRemoved;
begin
  innerEdit.Text:= '7 abc';         { Pasted }
  checkValue(7, 'The letters are ignored');
  Assert.AreEqual('7', innerEdit.Text, 'The letters are removed from the text');
end;


procedure TTestFloatSpinEdit.TestExit_EmptyTextShowsTheValue;
begin
  Spin.Value:= 5;
  innerEdit.Text:= '';
  ChangeCount:= 0;
  Spin.Perform(CM_EXIT, 0, 0);      { Sent by the form when the control loses the focus }
  checkValue(5, 'An empty text does not change the value');
  Assert.AreEqual('5', innerEdit.Text, 'The text shows the value again');
  Assert.AreEqual(0, ChangeCount, 'The value did not change, so no OnChange');
end;


procedure TTestFloatSpinEdit.TestExit_ValueIsClamped;
begin
  innerEdit.Text:= '500';
  Spin.Perform(CM_EXIT, 0, 0);
  checkValue(10, 'The value is limited to MaxValue');
  Assert.AreEqual('10', innerEdit.Text);
end;


{ Enabled=FALSE in the DFM: the window is created with WS_DISABLED. Enabled:= TRUE must enable the window, not only the edit box inside it }
procedure TTestFloatSpinEdit.TestEnabled_AfterWindowWasCreatedDisabled;
begin
  Spin.Enabled:= FALSE;
  Spin.HandleNeeded;
  Assert.IsFalse(IsWindowEnabled(Spin.Handle), 'Precondition: the window was created disabled');

  Spin.Enabled:= TRUE;
  Assert.IsTrue(IsWindowEnabled(Spin.Handle), 'The window is enabled');
  Assert.IsTrue(innerEdit.Enabled, 'The edit box is enabled');

  Spin.Enabled:= FALSE;
  Assert.IsFalse(IsWindowEnabled(Spin.Handle), 'The window is disabled again');
end;


{ IsDefaultPropertyValue is what TWriter asks before it leaves a property out of the DFM.
  A value that is left out must be the one that the constructor sets, or the form loads another value than the one set in the IDE }
procedure TTestFloatSpinEdit.TestDfm_NonDefaultValuesAreStored;
begin
  Spin.MinValue:= 0;
  Assert.IsFalse(IsDefaultPropertyValue(Spin, GetPropInfo(Spin, 'MinValue'), NIL), 'MinValue=0 must be stored (the constructor sets -10)');

  Spin.MaxValue:= 0;
  Assert.IsFalse(IsDefaultPropertyValue(Spin, GetPropInfo(Spin, 'MaxValue'), NIL), 'MaxValue=0 must be stored (the constructor sets 10)');

  Spin.Decimals:= 1;
  Assert.IsFalse(IsDefaultPropertyValue(Spin, GetPropInfo(Spin, 'Decimals'), NIL), 'Decimals=1 must be stored (the constructor sets 2)');
end;


procedure TTestFloatSpinEdit.TestReal2Str;
begin
  Assert.AreEqual('3', LightVcl.Visual.FloatSpinEdit.Real2Str(3.0, 2), 'The zeros after the separator are hidden');
  Assert.AreEqual('100', LightVcl.Visual.FloatSpinEdit.Real2Str(100, 2), 'The zeros before the separator stay');
  Assert.AreEqual('-2' + FormatSettings.DecimalSeparator + '25', LightVcl.Visual.FloatSpinEdit.Real2Str(-2.25, 2));

  { More than 16 digits before the separator: FloatToStrF answers in the scientific format, which has no separator here }
  Assert.AreEqual('1E17', LightVcl.Visual.FloatSpinEdit.Real2Str(1E17, 2));
end;



{-------------------------------------------------------------------------------------------------------------
   TFastQChart
-------------------------------------------------------------------------------------------------------------}

procedure TTestGraphChart.Setup;
begin
  Chart:= TFastQChart.Create(NIL);
  Chart.SetBounds(0, 0, 400, 300);
end;


procedure TTestGraphChart.TearDown;
begin
  FreeAndNil(Chart);
end;


procedure TTestGraphChart.fillSerie(Serie: TSerie);
begin
  for VAR i:= 0 to High(Serie.DataPoints) do
    Serie.DataPoints[i]:= 10 + i;
end;


{ CreateSerie makes a serie without data points when TotalDataPoints is not specified }
procedure TTestGraphChart.TestDrawChart_NoDataPoints;
begin
  Chart.CreateSerie('Empty', clRed);
  Chart.DrawChart;       { Must not divide by the length of the X axis (0 data points). Delphi masks floating point exceptions, so the scale would be INF, and the first tick position that is computed from it raises a range check error }
  Assert.AreEqual(400, Chart.Picture.Bitmap.Width, 'The empty chart was drawn');
end;


procedure TTestGraphChart.TestDrawChart_SecondSerieEmpty;
VAR
  OneSerie, WithEmpty: TBytes;
begin
  Chart.DrawLegend:= FALSE;           { The legend shows the name of the empty serie too }
  fillSerie(Chart.CreateSerie('Data', clRed, [plConnLines], 4));
  Chart.DrawChart;
  Chart.DrawChart;                    { Drawn twice, so both compared pictures start with a used canvas (pen, brush, font) }
  OneSerie:= bitmapBytes(Chart.Picture.Bitmap);

  Chart.CreateSerie('Empty', clBlue);
  Chart.DrawChart;
  WithEmpty:= bitmapBytes(Chart.Picture.Bitmap);
  Assert.IsTrue(sameBytes(OneSerie, WithEmpty), 'An empty serie draws nothing');
end;


{ The width of the graph is negative here, and the zebra loops count on a positive scale }
procedure TTestGraphChart.TestDrawChart_ControlSmallerThanMargins;
begin
  fillSerie(Chart.CreateSerie('Data', clRed, [plConnLines], 4));
  Chart.Zebra:= TRUE;
  Chart.Width:= 5;
  Chart.DrawChart;
  Assert.AreEqual(5, Chart.Picture.Bitmap.Width);
end;


procedure TTestGraphChart.TestDrawChart_LastXLabelIsDrawn;
VAR
  NoLabel, WithLabel: TBytes;
begin
  fillSerie(Chart.CreateSerie('Data', clRed, [plConnLines], 4));
  Chart.XAxis.TickEvery:= 1;
  Chart.XAxis.ShowTickValues:= FALSE;
  SetLength(Chart.XAxis.Labels, 4);              { One label for each data point }
  Chart.DrawChart;
  Chart.DrawChart;                               { Drawn twice, so both compared pictures start with a used canvas (pen, brush, font) }
  NoLabel:= bitmapBytes(Chart.Picture.Bitmap);

  Chart.XAxis.Labels[3]:= 'Last';
  Chart.DrawChart;
  WithLabel:= bitmapBytes(Chart.Picture.Bitmap);
  Assert.IsFalse(sameBytes(NoLabel, WithLabel), 'The label of the last data point is drawn');
end;


procedure TTestGraphChart.TestDrawChart_WiskerWithoutSecondMatrix;
VAR
  ErrorMsg: string;
begin
  fillSerie(Chart.CreateSerie('Data', clRed, [plWisker], 4));     { DataPoints2 is not filled }
  ErrorMsg:= '';
  try
    Chart.DrawChart;
  except
    on E: Exception do ErrorMsg:= E.Message;
  end;
  Assert.IsTrue(Pos('plWisker', ErrorMsg) > 0, 'The error names the cause. Got: ' + ErrorMsg);
end;


{ At 100 % (96 PPI) the graph starts at YAxis.PixSize - LabelSpacing = 20 and 5, ends 5 before the right edge, and ends 12 + 5 + 15 before the bottom.
  At 200 % the control is twice as big, and so is each of these distances. The public properties keep their 96 PPI values. }
procedure TTestGraphChart.TestScale_96And192;
VAR
  TextAt96: Integer;
begin
  Chart.DrawLegend:= FALSE;
  fillSerie(Chart.CreateSerie('Data', clRed, [plConnLines, plDots, plDotValues], 4));
  Chart.DrawChart;
  Assert.AreEqual(20,  TFastQChartAccess(Chart).GraphRect.Left);
  Assert.AreEqual(5,   TFastQChartAccess(Chart).GraphRect.Top);
  Assert.AreEqual(395, TFastQChartAccess(Chart).GraphRect.Right);
  Assert.AreEqual(268, TFastQChartAccess(Chart).GraphRect.Bottom);
  TextAt96:= TFastQChartAccess(Chart).TextHeight;

  Chart.ScaleForPPI(192);
  Assert.AreEqual(800, Chart.Width, 'Precondition: the control was scaled');
  Assert.AreEqual(40,  TFastQChartAccess(Chart).GraphRect.Left,   'Left at 200 %');
  Assert.AreEqual(10,  TFastQChartAccess(Chart).GraphRect.Top,    'Top at 200 %');
  Assert.AreEqual(790, TFastQChartAccess(Chart).GraphRect.Right,  'Right at 200 %');
  Assert.AreEqual(536, TFastQChartAccess(Chart).GraphRect.Bottom, 'Bottom at 200 %');
  Assert.IsTrue(TFastQChartAccess(Chart).TextHeight >= 2*TextAt96 - 3, 'The text grows too. At 96 PPI: ' + IntToStr(TextAt96) + ', at 192 PPI: ' + IntToStr(TFastQChartAccess(Chart).TextHeight));
  Assert.AreEqual(5, Chart.LabelSpacing, 'The property keeps its 96 PPI value');

  Chart.ScaleForPPI(96);
  Assert.AreEqual(268, TFastQChartAccess(Chart).GraphRect.Bottom, 'Back on a 100 % monitor');
end;


{ The legend box starts 20 pixels right of the graph and 20 pixels below the top, at 96 PPI }
procedure TTestGraphChart.TestScale_LegendInside;
begin
  Chart.LegendInside:= TRUE;
  fillSerie(Chart.CreateSerie('Data', clRed, [plConnLines], 4));
  Chart.DrawChart;
  Assert.AreEqual(40, Chart.LegendRect.Left);
  Assert.AreEqual(20, Chart.LegendRect.Top);

  Chart.ScaleForPPI(192);
  Assert.AreEqual(80, Chart.LegendRect.Left, 'Left at 200 %');
  Assert.AreEqual(40, Chart.LegendRect.Top,  'Top at 200 %');
end;



{-------------------------------------------------------------------------------------------------------------
   TLightCaptionThumbnail
-------------------------------------------------------------------------------------------------------------}

procedure TTestCaptionedThumb.mouseEntered(Sender: TObject);
begin
  Inc(EnterCount);
end;


procedure TTestCaptionedThumb.mouseLeft(Sender: TObject);
begin
  Inc(LeaveCount);
end;


procedure TTestCaptionedThumb.TestMouseEvents;
VAR
  Thumb: TLightCaptionThumbnail;
begin
  EnterCount:= 0;
  LeaveCount:= 0;
  Thumb:= TLightCaptionThumbnail.Create(NIL);
  try
    Thumb.OnMouseEnter:= mouseEntered;
    Thumb.OnMouseLeave:= mouseLeft;
    Thumb.Perform(CM_MOUSEENTER, 0, 0);
    Thumb.Perform(CM_MOUSELEAVE, 0, 0);
    Assert.AreEqual(1, EnterCount, 'OnMouseEnter');
    Assert.AreEqual(1, LeaveCount, 'OnMouseLeave');
  finally
    FreeAndNil(Thumb);
  end;
end;


procedure TTestCaptionedThumb.TestCreateThumbnail_MissingFileLeavesNoControl;
VAR
  Form: TForm;
  Raised: Boolean;
begin
  Form:= TForm.CreateNew(NIL);
  try
    Raised:= FALSE;
    try
      CreateThumbnail(Form, Form, ExtractFilePath(ParamStr(0)) + 'No such file 5A1F3C.bmp');
    except
      on EFOpenError do Raised:= TRUE;
    end;
    Assert.IsTrue(Raised, 'The caller is told that the file cannot be opened');
    Assert.AreEqual(0, Form.ControlCount, 'No empty thumbnail stays on the form');
  finally
    FreeAndNil(Form);
  end;
end;



{-------------------------------------------------------------------------------------------------------------
   TGradPanel, TCubicGroupBox
-------------------------------------------------------------------------------------------------------------}

{ Both ends of the gradient have the same system color, so the middle of the panel has it too }
procedure TTestPaintedControls.TestGradPanel_SystemColor;
VAR
  Form: TForm;
  Panel: TGradPanel;
  BMP: TBitmap;
begin
  BMP:= NIL;
  Form:= TForm.CreateNew(NIL);
  try
    Panel:= TGradPanel.Create(Form);
    Panel.Parent:= Form;
    Panel.SetBounds(0, 0, 100, 60);
    Panel.Color1:= clBtnFace;
    Panel.Color2:= clBtnFace;
    BMP:= paintControl(Panel);
    Assert.AreEqual(IntToHex(ColorToRGB(clBtnFace), 8), IntToHex(ColorToRGB(BMP.Canvas.Pixels[50, 30]), 8), 'Colour in the middle of the panel');
  finally
    FreeAndNil(BMP);
    FreeAndNil(Form);
  end;
end;


procedure TTestPaintedControls.TestGroupBox_BoldCaptionKeepsItalic;
VAR
  Form: TForm;
  Box: TCubicGroupBox;
  Normal, Italic: TBitmap;
begin
  Normal:= NIL;
  Italic:= NIL;
  Form:= TForm.CreateNew(NIL);
  try
    Box:= TCubicGroupBox.Create(Form);
    Box.Parent:= Form;
    Box.SetBounds(0, 0, 200, 80);
    Box.Caption:= 'Illumination';
    Normal:= paintControl(Box);

    Box.Font.Style:= [fsItalic];
    Italic:= paintControl(Box);
    Assert.IsFalse(sameBytes(bitmapBytes(Normal), bitmapBytes(Italic)), 'The bold caption is also italic');
  finally
    FreeAndNil(Normal);
    FreeAndNil(Italic);
    FreeAndNil(Form);
  end;
end;


initialization
  TDUnitX.RegisterTestFixture(TTestFreeDiskSpace);
  TDUnitX.RegisterTestFixture(TTestFloatSpinEdit);
  TDUnitX.RegisterTestFixture(TTestGraphChart);
  TDUnitX.RegisterTestFixture(TTestCaptionedThumb);
  TDUnitX.RegisterTestFixture(TTestPaintedControls);

end.
