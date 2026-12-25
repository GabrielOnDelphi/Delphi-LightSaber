unit Test.LightVcl.Visual.LogForm;

{=============================================================================================================
   2026.12.23
   Unit tests for LightVcl.Visual.LogForm.pas
   The bottom panel of the log window: no control may cover another one, at any Windows scale.
   The scale is simulated with ScaleForPPI. No form is shown.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  LightVcl.Visual.LogForm;

type
  [TestFixture]
  TTestLogForm = class
  private
    FForm: TfrmRamLog;
    procedure checkBottomPanel(const When: string);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestBottomPanel_NoOverlapAt100;

    { T166: in a window that is too narrow for its font, the text "Verbosity" covered the end of "Scroll down" }
    [Test]
    [TestCase('11 points', '11')]
    [TestCase('12 points', '12')]
    procedure TestBottomPanel_NoOverlapWithBiggerFont(FontSize: Integer);
    [Test]
    procedure TestBottomPanel_NoOverlapInNarrowWindow;

    [Test]
    [TestCase('150 percent', '144')]
    [TestCase('200 percent', '192')]
    procedure TestBottomPanel_NoOverlapAfterScaleAndBack(PPI: Integer);
  end;

implementation

uses
  Vcl.Controls,
  LightCore.AppData,
  LightCore.LogTypes;


{ Created as AppData does it: the constructor, then FormPostInitialize, which adds the log viewer and the verbosity filter }
procedure TTestLogForm.Setup;
var i: Integer;
begin
  FForm:= TfrmRamLog.Create(NIL, asNone);
  FForm.FormPostInitialize;
  FForm.HandleNeeded;
  for i:= 0 to FForm.pnlBottom.ControlCount - 1 do     { VCL aligns the children only of a control that has a window }
    if FForm.pnlBottom.Controls[i] is TWinControl
    then TWinControl(FForm.pnlBottom.Controls[i]).HandleNeeded;
  FForm.Log.Verbosity:= lvWarnings;                    { A long level name: the widest label of the filter }
end;


procedure TTestLogForm.TearDown;
begin
  FreeAndNil(FForm);
end;


{ From left to right: every control starts at or after the end of the previous one }
procedure TTestLogForm.checkBottomPanel(const When: string);
var
  Bounds: string;
  Edge: Integer;

  procedure next(C: TControl; X: Integer);
  begin
    Bounds:= Bounds + ' ' + C.ClassName + ' ' + IntToStr(X) + '..' + IntToStr(X + C.Width) + ';';
    Assert.IsTrue(X >= Edge, When + ': ' + C.ClassName + ' starts at ' + IntToStr(X) + ', before ' + IntToStr(Edge) + '. Panel ' + IntToStr(FForm.pnlBottom.Width) + ':' + Bounds);
    Edge:= X + C.Width;
  end;

begin
  Edge:= 0;
  Bounds:= '';
  next(FForm.chkShowDate,   FForm.chkShowDate.Left);
  next(FForm.chkShowTime,   FForm.chkShowTime.Left);
  next(FForm.chkLogOnError, FForm.chkLogOnError.Left);
  next(FForm.chkScrollDown, FForm.chkScrollDown.Left);
  next(FForm.LogFilter.Controls[0], FForm.LogFilter.Left + FForm.LogFilter.Controls[0].Left);   { The label "Verbosity: ..." }
  next(FForm.LogFilter.TrackBar,    FForm.LogFilter.Left + FForm.LogFilter.TrackBar.Left);
  next(FForm.btnClear,      FForm.btnClear.Left);
  Assert.IsTrue(Edge <= FForm.pnlBottom.Width, When + ': btnClear ends outside the panel.' + Bounds);
end;


procedure TTestLogForm.TestBottomPanel_NoOverlapAt100;
begin
  checkBottomPanel('at the start');
end;


{ AppData.FormLog takes the font of the main form, which can be bigger than the font of the DFM }
procedure TTestLogForm.TestBottomPanel_NoOverlapWithBiggerFont(FontSize: Integer);
begin
  FForm.Font.Size:= FontSize;
  checkBottomPanel(IntToStr(FontSize) + ' points');
  FForm.ScaleForPPI(192);
  checkBottomPanel(IntToStr(FontSize) + ' points, at 192 PPI');
  FForm.ScaleForPPI(96);
  checkBottomPanel(IntToStr(FontSize) + ' points, back at 96 PPI');
end;


procedure TTestLogForm.TestBottomPanel_NoOverlapInNarrowWindow;
begin
  FForm.Width:= 300;
  checkBottomPanel('narrow');
end;


procedure TTestLogForm.TestBottomPanel_NoOverlapAfterScaleAndBack(PPI: Integer);
begin
  FForm.ScaleForPPI(PPI);
  checkBottomPanel('at ' + IntToStr(PPI) + ' PPI');
  FForm.ScaleForPPI(96);
  checkBottomPanel('back at 96 PPI');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestLogForm);

end.
