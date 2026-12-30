unit Test.LightVcl.Visual.ActivityIndicator;

{=============================================================================================================
   2026.10.07
   Unit tests for LightVcl.Visual.ActivityIndicator.pas
   Tests TActivityIndicatorC.DrawFrame - the only routine the LightSaber class adds to the VCL TActivityIndicator.
   When stopped it outlines a red triangle (DrawTriangle with a border of 8 pixels, less in a small control); when animating it calls the VCL drawing.

   The control is painted into a bitmap with PaintTo, then pixels are read.
   Also tests the taskbar progress of TLightCountDown (LightVcl.Visual.CountDown.pas), which has no test unit of its own.
   Includes TestInsight support: define TESTINSIGHT in project options.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Types,
  System.Classes,
  Vcl.Forms,
  Vcl.Controls,
  Vcl.Graphics,
  Vcl.Taskbar,
  Vcl.WinXCtrls,
  LightVcl.Visual.ActivityIndicator,
  LightVcl.Visual.CountDown;

type
  [TestFixture]
  TTestActivityIndicatorC = class
  private
    FForm: TForm;
    FIndicator: TActivityIndicatorC;
    function PaintIndicator(FillColor: TColor = clWhite): TBitmap;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestDrawFrameWhenNotAnimating;

    [Test]
    procedure TestDrawFrameWhenNotAnimating_PaintsBackground;

    { The triangle covers half of the width of a small control, and keeps its border of 8 pixels in a large one }
    [Test]
    [TestCase('16 pixels', '16,4')]
    [TestCase('20 pixels', '20,5')]
    [TestCase('32 pixels', '32,8')]
    [TestCase('64 pixels', '64,8')]
    procedure TestTriangleFitsTheSize(Size, Border: Integer);

    [Test]
    procedure TestDrawFrameWhenAnimating;
  end;


  { TLightCountDown (LightVcl.Visual.CountDown.pas) drives a TActivityIndicatorC and a TTaskbar.
    The form never gets a window handle, so nothing reaches the taskbar of Windows. }
  [TestFixture]
  TTestLightCountDownTaskbar = class
  private
    FForm: TForm;
    FTaskbar: TTaskbar;
    FCountDown: TLightCountDown;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestTick_TaskbarAssignedAfterStartValue_ShowsProgress;

    [Test]
    procedure TestResume_TaskbarAssignedAfterStartValue_ShowsProgress;
  end;

implementation

CONST
  IndicatorSize = 50;
  BorderDistance = 8;   { The border of the triangle in a control of 32 pixels or more }


procedure TTestActivityIndicatorC.Setup;
begin
  FForm:= TForm.CreateNew(NIL);
  FForm.Width:= 400;
  FForm.Height:= 300;
  FForm.Visible:= FALSE;

  FIndicator:= TActivityIndicatorC.Create(FForm);
  FIndicator.Parent:= FForm;
  FIndicator.Width:= IndicatorSize;
  FIndicator.Height:= IndicatorSize;
end;


procedure TTestActivityIndicatorC.TearDown;
begin
  FreeAndNil(FIndicator);
  FreeAndNil(FForm);
end;


{ Paints the indicator into a bitmap of the same size, filled with FillColor. The caller frees the bitmap. }
function TTestActivityIndicatorC.PaintIndicator(FillColor: TColor = clWhite): TBitmap;
begin
  FForm.HandleNeeded;
  FIndicator.HandleNeeded;   { DrawFrame draws the triangle only when HandleAllocated }

  Result:= TBitmap.Create;
  Result.PixelFormat:= pf24bit;
  Result.SetSize(FIndicator.Width, FIndicator.Height);   { The VCL sizes the control from IndicatorSize, not from the Width/Height set in Setup }
  Result.Canvas.Brush.Color:= FillColor;
  Result.Canvas.FillRect(Rect(0, 0, Result.Width, Result.Height));

  FIndicator.PaintTo(Result.Canvas, 0, 0);   { WM_PAINT -> Paint -> DrawFrame. This overload locks the canvas, so the VCL cannot free its DC during the paint }
end;


{ The left edge of the triangle runs from (8,8) to (8,Height-8). Its middle must be red.
  The top-right corner lies outside the triangle and must not be red. }
procedure TTestActivityIndicatorC.TestDrawFrameWhenNotAnimating;
var
  BMP: TBitmap;
begin
  FIndicator.Animate:= FALSE;
  BMP:= PaintIndicator;
  try
    Assert.IsTrue(BMP.Height > 2 * BorderDistance, 'Precondition: the control is high enough for a triangle. Height: ' + IntToStr(BMP.Height));
    Assert.AreEqual(Integer(clRed), Integer(BMP.Canvas.Pixels[BorderDistance, BMP.Height DIV 2]), 'The left edge of the triangle must be red');
    Assert.AreNotEqual(Integer(clRed), Integer(BMP.Canvas.Pixels[BMP.Width - 2, 1]), 'A pixel outside the triangle must not be red');
  finally
    FreeAndNil(BMP);
  end;
end;


{ The lime bitmap stands for the last frame of the animation, which is still on screen when the animation stops.
  The control does not paint at WM_ERASEBKGND, so DrawFrame itself must cover the whole area before it draws the triangle. }
procedure TTestActivityIndicatorC.TestDrawFrameWhenNotAnimating_PaintsBackground;
var
  BMP: TBitmap;
begin
  FIndicator.Animate:= FALSE;
  BMP:= PaintIndicator(clLime);
  try
    Assert.AreNotEqual(Integer(clLime), Integer(BMP.Canvas.Pixels[BMP.Width - 2, 1]), 'Outside the triangle the old picture must be painted over');
    Assert.AreNotEqual(Integer(clLime), Integer(BMP.Canvas.Pixels[BorderDistance + 4, BMP.Height DIV 2]), 'Inside the triangle the old picture must be painted over');
    Assert.AreEqual(Integer(clRed), Integer(BMP.Canvas.Pixels[BorderDistance, BMP.Height DIV 2]), 'The triangle is drawn on top of the background');
  finally
    FreeAndNil(BMP);
  end;
end;


procedure TTestActivityIndicatorC.TestTriangleFitsTheSize(Size, Border: Integer);
var
  BMP: TBitmap;
  x, y, Left, Right: Integer;
begin
  FIndicator.IndicatorSize:= aisCustom;      { Any other size ignores SetBounds }
  FIndicator.SetBounds(0, 0, Size, Size);
  FIndicator.Animate:= FALSE;
  BMP:= PaintIndicator;
  try
    Assert.AreEqual(Size, BMP.Width, 'Precondition: the size of the control');
    Left := MaxInt;
    Right:= -1;
    for y:= 0 to BMP.Height-1 do
      for x:= 0 to BMP.Width-1 do
        if BMP.Canvas.Pixels[x, y] = clRed then
          begin
            if x < Left  then Left := x;
            if x > Right then Right:= x;
          end;
    Assert.AreEqual(Border, Left, 'The left edge of the triangle');
    Assert.AreEqual(Size - Border, Right, 'The tip of the triangle');
  finally
    FreeAndNil(BMP);
  end;
end;


{ When animating, DrawFrame calls the VCL drawing, which draws no red triangle. }
procedure TTestActivityIndicatorC.TestDrawFrameWhenAnimating;
var
  BMP: TBitmap;
begin
  FIndicator.Animate:= TRUE;
  try
    BMP:= PaintIndicator;
    try
      Assert.AreNotEqual(Integer(clRed), Integer(BMP.Canvas.Pixels[BorderDistance, BMP.Height DIV 2]),'No red triangle may be drawn while animating');
    finally
      FreeAndNil(BMP);
    end;
  finally
    FIndicator.Animate:= FALSE;
  end;
end;




{ The owner of the Taskbar must be a form: the setters of TTaskbar read Owner.ComponentState }
procedure TTestLightCountDownTaskbar.Setup;
begin
  FForm:= TForm.CreateNew(NIL);
  FTaskbar:= TTaskbar.Create(FForm);
  FCountDown:= TLightCountDown.Create(NIL);
  FCountDown.StartValue:= 20000;      { 20 seconds. One Tick takes 1 second }
end;


procedure TTestLightCountDownTaskbar.TearDown;
begin
  FreeAndNil(FCountDown);
  FreeAndNil(FTaskbar);
  FreeAndNil(FForm);
end;


{ The maximum of a new TTaskbar is 0, and TTaskbar cuts its progress to the maximum.
  setStartValue sets the maximum, but only for a Taskbar that is already there. }
procedure TTestLightCountDownTaskbar.TestTick_TaskbarAssignedAfterStartValue_ShowsProgress;
begin
  FCountDown.Taskbar:= FTaskbar;
  FCountDown.Start;
  FCountDown.Tick;
  FCountDown.Tick;
  FCountDown.Tick;

  Assert.AreEqual(17000, Integer(FCountDown.TimeLeft), 'Precondition: three ticks were counted');
  Assert.AreEqual(3,  Integer(FTaskbar.ProgressValue),    'Three seconds have passed');
  Assert.AreEqual(20, Integer(FTaskbar.ProgressMaxValue), 'The maximum is StartValue in seconds');
end;


{ The Taskbar comes after the ticks, so only Resume can set the maximum. }
procedure TTestLightCountDownTaskbar.TestResume_TaskbarAssignedAfterStartValue_ShowsProgress;
begin
  FCountDown.Start;
  FCountDown.Tick;
  FCountDown.Tick;
  FCountDown.Tick;
  FCountDown.Stop;
  FCountDown.Taskbar:= FTaskbar;

  Assert.IsTrue(FCountDown.Resume, 'Precondition: the countdown was running when Stop was called');
  Assert.AreEqual(3,  Integer(FTaskbar.ProgressValue),    'Three seconds had passed before Stop');
  Assert.AreEqual(20, Integer(FTaskbar.ProgressMaxValue), 'The maximum is StartValue in seconds');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestActivityIndicatorC);
  TDUnitX.RegisterTestFixture(TTestLightCountDownTaskbar);

end.
