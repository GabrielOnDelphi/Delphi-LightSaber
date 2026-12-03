unit Test.LightVcl.Graph.FX.Rotate;

{=============================================================================================================
   2026.07.03
   Unit tests for LightVcl.Graph.FX.Rotate.pas
   Tests bitmap rotation functions and RSpatialParams record.
   The direction tests pin the contract: positive degrees = CLOCKWISE (GDI+ convention).

   The MapsEveryPixel tests check a quarter turn pixel by pixel, for positive, negative and over-360 angles.
   The KeepsImageCentredAndWhole tests check any other angle: the rotated image must sit in the middle of the
   grown bitmap, with nothing cut off.

   Includes TestInsight support: define TESTINSIGHT in project options.

   Note: Tests for RotateExif and RotateBitmapJanFX require CCRExif to be defined.
   Tests for RotateBitmapGR32 require GR32 to be defined.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Types,
  System.Math,
  WinApi.Windows,
  Vcl.Graphics;

type
  [TestFixture]
  TTestGraphRotate = class
  private
    FBitmap: TBitmap;
    FRunFolder: string;
    procedure FillBitmapWithColor(BMP: TBitmap; Color: TColor);
    function GetPixelAt(BMP: TBitmap; X, Y: Integer): TColor;
    procedure PrepareMarkedBitmap;
    procedure AssertPixelIsRed (X, Y: Integer; CONST Msg: string);
    procedure AssertPixelIsBlue(X, Y: Integer; CONST Msg: string);
    function  numberedColor(X, Y: Integer): TColor;
    procedure checkQuarterTurns(Degs: Single; QuarterTurns: Integer);
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { Direction tests: positive degrees = CLOCKWISE. Red band on TOP, blue band on LEFT before the rotation. }
    [Test]
    procedure TestRotateGDI_90_IsClockwise;

    [Test]
    procedure TestRotateGDI_270_IsCounterClockwise;

    [Test]
    procedure TestRotateGDI_180_FlipsBothEdges;

    [Test]
    procedure TestRotateGDI_LeavesNoCanvasDC;

    { Quarter turns, pixel by pixel. Degrees, then the number of clockwise quarter turns they equal. }
    [Test]
    [TestCase('90',   '90,1')]
    [TestCase('180',  '180,2')]
    [TestCase('270',  '270,3')]
    [TestCase('-90',  '-90,3')]
    [TestCase('-180', '-180,2')]
    [TestCase('-270', '-270,1')]
    [TestCase('450',  '450,1')]
    procedure TestRotateGDI_QuarterTurn_MapsEveryPixel(Degs, QuarterTurns: Integer);

    [Test]
    procedure TestRotateGDI_Minus90_IsCounterClockwise;

    { Any angle: the image stays in the middle and whole }
    [Test]
    [TestCase('45',   '45')]
    [TestCase('-45',  '-45')]
    [TestCase('30',   '30')]
    [TestCase('135',  '135')]
    [TestCase('200',  '200')]
    [TestCase('300',  '300')]
    [TestCase('-90',  '-90')]
    [TestCase('-200', '-200')]
    procedure TestRotateGDI_AnyAngle_KeepsImageCentredAndWhole(Degs: Integer);

    [Test]
    procedure TestRotateGDI_NoAdjustSize_KeepsCentre;

    [Test]
    procedure TestRotateDispatcher_90_IsClockwise;

    [Test]
    procedure TestRotateDispatcher_270_IsCounterClockwise;

    { RotateBitmap Tests - Main function }
    [Test]
    procedure TestRotateBitmap_NilBitmap;

    [Test]
    procedure TestRotateBitmap_ZeroDegrees;

    [Test]
    procedure TestRotateBitmap_90Degrees;

    [Test]
    procedure TestRotateBitmap_180Degrees;

    [Test]
    procedure TestRotateBitmap_270Degrees;

    [Test]
    procedure TestRotateBitmap_45Degrees_AdjustSize;

    [Test]
    procedure TestRotateBitmap_45Degrees_NoAdjustSize;

    { RotateBitmapGDI Tests }
    [Test]
    procedure TestRotateBitmapGDI_NilBitmap;

    [Test]
    procedure TestRotateBitmapGDI_BasicCall;

    [Test]
    procedure TestRotateBitmapGDI_90Degrees_AdjustSize;

    [Test]
    procedure TestRotateBitmapGDI_90Degrees_NoAdjustSize;

    [Test]
    procedure TestRotateBitmapGDI_WithBackgroundColor;

    { RotateBitmapSWT Tests }
    [Test]
    procedure TestRotateBitmapSWT_NilBitmap;

    [Test]
    procedure TestRotateBitmapSWT_BasicCall;

    [Test]
    procedure TestRotateBitmapSWT_90Degrees_AdjustSize;

    { RotateBitmapPLG Tests }
    [Test]
    procedure TestRotateBitmapPLG_NilBitmap;

    [Test]
    procedure TestRotateBitmapPLG_BasicCall;

    [Test]
    procedure TestRotateBitmapPLG_90Degrees_AdjustSize;

    { RotateBitmapBLT Tests }
    [Test]
    procedure TestRotateBitmapBLT_NilBitmap;

    [Test]
    procedure TestRotateBitmapBLT_BasicCall;

    [Test]
    procedure TestRotateBitmapBLT_90Degrees;

    { TRotateSense Tests }
    [Test]
    procedure TestTRotateSense_Values;

    { RSpatialParams Tests }
    [Test]
    procedure TestRSpatialParams_Reset;

    [Test]
    procedure TestRSpatialParams_Reset_DefaultFlip;

    [Test]
    procedure TestRSpatialParams_Reset_DefaultMirror;

    [Test]
    procedure TestRSpatialParams_Reset_DefaultRotation;

    { RSpatialParams Stream Tests }
    [Test]
    procedure TestRSpatialParams_WriteReadStream;

    [Test]
    procedure TestRSpatialParams_WriteReadStream_AllRotations;

    [Test]
    procedure TestRSpatialParams_ReadStream_InvalidRotation;

    { Rotation Dimension Tests }
    [Test]
    procedure TestRotation_90Degrees_SwapsDimensions;

    [Test]
    procedure TestRotation_180Degrees_PreservesDimensions;

    [Test]
    procedure TestRotation_45Degrees_IncreasesDimensions;
  end;

implementation

uses
  LightVcl.Graph.FX.Rotate, LightCore.StreamBuff,
  Test.RunFolder;

CONST
  RunPrefix = 'TestVclGraphRotate';


procedure TTestGraphRotate.Setup;
begin
  FBitmap:= TBitmap.Create;
  FBitmap.Width:= 100;
  FBitmap.Height:= 80;
  FBitmap.PixelFormat:= pf24bit;
  FillBitmapWithColor(FBitmap, clWhite);
  FRunFolder:= NewRunFolder(RunPrefix);   { The stream tests write their files here }
end;


procedure TTestGraphRotate.TearDown;
begin
  FreeAndNil(FBitmap);
  DeleteRunFolder(FRunFolder, RunPrefix);
  FRunFolder:= '';
end;


procedure TTestGraphRotate.FillBitmapWithColor(BMP: TBitmap; Color: TColor);
begin
  BMP.Canvas.Brush.Color:= Color;
  BMP.Canvas.FillRect(Rect(0, 0, BMP.Width, BMP.Height));
end;


function TTestGraphRotate.GetPixelAt(BMP: TBitmap; X, Y: Integer): TColor;
begin
  Result:= BMP.Canvas.Pixels[X, Y];
end;


{ 100x80, white. 10px red band on the TOP edge, 10px blue band on the LEFT edge.
  The blue band paints over the red band in the shared corner - all samples stay far from corners. }
procedure TTestGraphRotate.PrepareMarkedBitmap;
begin
  FillBitmapWithColor(FBitmap, clWhite);

  FBitmap.Canvas.Brush.Color:= clRed;
  FBitmap.Canvas.FillRect(Rect(0, 0, 100, 10));

  FBitmap.Canvas.Brush.Color:= clBlue;
  FBitmap.Canvas.FillRect(Rect(0, 0, 10, 80));
end;


CONST
  ChannelTolerance = 60;   { GDI+/GR32 interpolation shifts band-center colors slightly; the direction check only needs "clearly red/blue" }

procedure TTestGraphRotate.AssertPixelIsRed(X, Y: Integer; CONST Msg: string);
VAR RGB: Cardinal;
begin
  RGB:= ColorToRGB(GetPixelAt(FBitmap, X, Y));
  Assert.IsTrue((GetRValue(RGB) > 255 - ChannelTolerance)
            AND (GetGValue(RGB) < ChannelTolerance)
            AND (GetBValue(RGB) < ChannelTolerance),
    Msg+ ' - pixel at '+ IntToStr(X)+ ','+ IntToStr(Y)+ ' is not red (RGB='+ IntToHex(RGB, 6)+ ')');
end;


procedure TTestGraphRotate.AssertPixelIsBlue(X, Y: Integer; CONST Msg: string);
VAR RGB: Cardinal;
begin
  RGB:= ColorToRGB(GetPixelAt(FBitmap, X, Y));
  Assert.IsTrue((GetBValue(RGB) > 255 - ChannelTolerance)
            AND (GetRValue(RGB) < ChannelTolerance)
            AND (GetGValue(RGB) < ChannelTolerance),
    Msg+ ' - pixel at '+ IntToStr(X)+ ','+ IntToStr(Y)+ ' is not blue (RGB='+ IntToHex(RGB, 6)+ ')');
end;


{ Direction tests }

{ 90 clockwise: TOP band -> RIGHT edge, LEFT band -> TOP edge. 100x80 -> 80x100. }
procedure TTestGraphRotate.TestRotateGDI_90_IsClockwise;
begin
  PrepareMarkedBitmap;
  RotateBitmapGDI(FBitmap, 90, TRUE, clWhite);

  Assert.AreEqual(80,  FBitmap.Width,  'AdjustSize: width must become the old height');
  Assert.AreEqual(100, FBitmap.Height, 'AdjustSize: height must become the old width');
  AssertPixelIsRed (75, 50, '90 CW: old TOP band must be on the RIGHT edge');
  AssertPixelIsBlue(40,  5, '90 CW: old LEFT band must be on the TOP edge');
end;


{ 270 clockwise = 90 counterclockwise: TOP band -> LEFT edge, LEFT band -> BOTTOM edge. }
procedure TTestGraphRotate.TestRotateGDI_270_IsCounterClockwise;
begin
  PrepareMarkedBitmap;
  RotateBitmapGDI(FBitmap, 270, TRUE, clWhite);

  Assert.AreEqual(80,  FBitmap.Width,  'AdjustSize: width must become the old height');
  Assert.AreEqual(100, FBitmap.Height, 'AdjustSize: height must become the old width');
  AssertPixelIsRed ( 5, 50, '270 (90 CCW): old TOP band must be on the LEFT edge');
  AssertPixelIsBlue(40, 95, '270 (90 CCW): old LEFT band must be on the BOTTOM edge');
end;


{ 180: TOP band -> BOTTOM edge, LEFT band -> RIGHT edge. Size unchanged. }
{ Thread safety: the main thread's Vcl.Graphics.FreeMemoryContexts frees the DC of every TBitmapCanvas in its list.
  A worker that frees a bitmap whose canvas still owns a DC races with it (FastMM, 2026-10-05: TBitmapCanvas modified after free).
  RotateBitmapGDI runs on the BioniX thumbnail worker (ExtractThumbnailJpg -> RotateExif), so it must leave no canvas DC. }
procedure TTestGraphRotate.TestRotateGDI_LeavesNoCanvasDC;
VAR BMP: TBitmap;
begin
  BMP:= TBitmap.Create;
  TRY
    BMP.PixelFormat:= pf24bit;
    BMP.SetSize(60, 40);
    RotateBitmapGDI(BMP, 90);
    Assert.AreEqual(40, BMP.Width, 'Rotated by 90 degrees: width and height swap');
    Assert.IsFalse(BMP.Canvas.HandleAllocated, 'RotateBitmapGDI must not leave a DC on the canvas');
  FINALLY
    FreeAndNil(BMP);
  END;
end;


procedure TTestGraphRotate.TestRotateGDI_180_FlipsBothEdges;
begin
  PrepareMarkedBitmap;
  RotateBitmapGDI(FBitmap, 180, TRUE, clWhite);

  Assert.AreEqual(100, FBitmap.Width,  '180: width must stay');
  Assert.AreEqual(80,  FBitmap.Height, '180: height must stay');
  AssertPixelIsRed (50, 75, '180: old TOP band must be on the BOTTOM edge');
  AssertPixelIsBlue(95, 40, '180: old LEFT band must be on the RIGHT edge');
end;


{ Every pixel of the small test bitmap gets a colour of its own, and none is black (the background of these tests). }
function TTestGraphRotate.numberedColor(X, Y: Integer): TColor;
begin
  Result:= RGB(20 + X*30, 20 + Y*40, 200);
end;


{ Rotates a 7x5 bitmap in which every pixel has its own colour, then checks where each pixel went.
  QuarterTurns = the number of CLOCKWISE quarter turns that Degs equals:
    1: source (x,y) goes to (H-1-y, x)      2: to (W-1-x, H-1-y)      3: to (y, W-1-x)
  An image that lands one pixel off, or a row that is cut, fails here; the band tests above do not see it. }
procedure TTestGraphRotate.checkQuarterTurns(Degs: Single; QuarterTurns: Integer);
CONST
  W = 7;
  H = 5;
  Tolerance = 3;   { per colour channel: GDI+ interpolates, and Sin/Cos of a quarter turn are not exactly 0 and 1 }
VAR
  BMP: TBitmap;
  x, y, tx, ty: Integer;
  Expected, Actual: Cardinal;
  Where: string;
begin
  BMP:= TBitmap.Create;
  TRY
    BMP.PixelFormat:= pf24bit;
    BMP.SetSize(W, H);
    for y:= 0 to H-1 do
      for x:= 0 to W-1 do
        BMP.Canvas.Pixels[x, y]:= numberedColor(x, y);

    RotateBitmapGDI(BMP, Degs, TRUE, clBlack);

    if Odd(QuarterTurns) then
      begin
        Assert.AreEqual(H, BMP.Width,  'A quarter turn swaps width and height (width)');
        Assert.AreEqual(W, BMP.Height, 'A quarter turn swaps width and height (height)');
      end
    else
      begin
        Assert.AreEqual(W, BMP.Width,  'A half turn keeps the width');
        Assert.AreEqual(H, BMP.Height, 'A half turn keeps the height');
      end;

    for y:= 0 to H-1 do
      for x:= 0 to W-1 do
        begin
          case QuarterTurns of
            1: begin tx:= H-1-y;  ty:= x;      end;
            2: begin tx:= W-1-x;  ty:= H-1-y;  end;
           else
               begin tx:= y;      ty:= W-1-x;  end;
          end;
          Expected:= ColorToRGB(numberedColor(x, y));
          Actual  := ColorToRGB(BMP.Canvas.Pixels[tx, ty]);
          Where:= FloatToStr(Degs)+ ' degrees: source pixel '+ IntToStr(x)+ ','+ IntToStr(y)+ ' must be at '+ IntToStr(tx)+ ','+ IntToStr(ty)
                + ' (expected RGB '+ IntToHex(Expected, 6)+ ', found '+ IntToHex(Actual, 6)+ ')';
          Assert.IsTrue((Abs(GetRValue(Expected) - GetRValue(Actual)) <= Tolerance)
                    AND (Abs(GetGValue(Expected) - GetGValue(Actual)) <= Tolerance)
                    AND (Abs(GetBValue(Expected) - GetBValue(Actual)) <= Tolerance), Where);
        end;
  FINALLY
    FreeAndNil(BMP);
  END;
end;


procedure TTestGraphRotate.TestRotateGDI_QuarterTurn_MapsEveryPixel(Degs, QuarterTurns: Integer);
begin
  checkQuarterTurns(Degs, QuarterTurns);
end;


{ -90 is the same turn as 270: TOP band -> LEFT edge, LEFT band -> BOTTOM edge. }
procedure TTestGraphRotate.TestRotateGDI_Minus90_IsCounterClockwise;
begin
  PrepareMarkedBitmap;
  RotateBitmapGDI(FBitmap, -90, TRUE, clWhite);

  Assert.AreEqual(80,  FBitmap.Width,  'AdjustSize: width must become the old height');
  Assert.AreEqual(100, FBitmap.Height, 'AdjustSize: height must become the old width');
  AssertPixelIsRed ( 5, 50, '-90 (90 CCW): old TOP band must be on the LEFT edge');
  AssertPixelIsBlue(40, 95, '-90 (90 CCW): old LEFT band must be on the BOTTOM edge');
end;


{ A 100x80 blue image on a white background, rotated with AdjustSize.
  Whole: the blue area is still 100 x 80 = 8000 pixels (a rotation keeps the area; 5% for the smoothed edges).
  Centred: the middle of the blue pixels is the middle of the grown bitmap.
  An image that is drawn shifted loses a part outside the bitmap, so its area drops and its middle moves.
  Size: the bitmap grows to the box around the rotated image, 100*|cos|+80*|sin| by 100*|sin|+80*|cos|.
  Direction and angle: a 20x20 lime block in the top left corner of the image, 40 pixels left of and 30 above the
  middle, must land where a clockwise turn (y points down) by Degs puts it. }
procedure TTestGraphRotate.TestRotateGDI_AnyAngle_KeepsImageCentredAndWhole(Degs: Integer);
CONST
  SourceArea = 100 * 80;
  MarkDX = -40;     { Middle of the lime block (9.5, 9.5) minus the middle of the image (49.5, 39.5) }
  MarkDY = -30;
VAR
  x, y, Count, MarkCount: Integer;
  SumX, SumY, MarkSumX, MarkSumY: Int64;
  RGB: Cardinal;
  MidX, MidY, C, S: Double;
begin
  Assert.AreEqual(100, FBitmap.Width,  'Precondition: the fixture bitmap is 100 wide');
  Assert.AreEqual(80,  FBitmap.Height, 'Precondition: the fixture bitmap is 80 high');
  FillBitmapWithColor(FBitmap, clBlue);
  FBitmap.Canvas.Brush.Color:= clLime;
  FBitmap.Canvas.FillRect(Rect(0, 0, 20, 20));
  RotateBitmapGDI(FBitmap, Degs, TRUE, clWhite);

  C:= Cos(DegToRad(Degs));
  S:= Sin(DegToRad(Degs));
  Assert.IsTrue(Abs(FBitmap.Width  - (100 * Abs(C) + 80 * Abs(S))) <= 1,
    IntToStr(Degs)+ ' degrees: wrong width '+ IntToStr(FBitmap.Width)+ ', expected '+ FormatFloat('0.0', 100 * Abs(C) + 80 * Abs(S)));
  Assert.IsTrue(Abs(FBitmap.Height - (100 * Abs(S) + 80 * Abs(C))) <= 1,
    IntToStr(Degs)+ ' degrees: wrong height '+ IntToStr(FBitmap.Height)+ ', expected '+ FormatFloat('0.0', 100 * Abs(S) + 80 * Abs(C)));

  Count:= 0;
  SumX:= 0;
  SumY:= 0;
  MarkCount:= 0;
  MarkSumX:= 0;
  MarkSumY:= 0;
  for y:= 0 to FBitmap.Height-1 do
    for x:= 0 to FBitmap.Width-1 do
      begin
        RGB:= ColorToRGB(FBitmap.Canvas.Pixels[x, y]);
        if GetRValue(RGB) < 128 then    { blue and lime have no red, the white background has all of it }
          begin
            Inc(Count);
            Inc(SumX, x);
            Inc(SumY, y);
            if (GetGValue(RGB) > 128) AND (GetBValue(RGB) < 128) then   { lime }
              begin
                Inc(MarkCount);
                Inc(MarkSumX, x);
                Inc(MarkSumY, y);
              end;
          end;
      end;

  Assert.IsTrue(Count > 0, IntToStr(Degs)+ ' degrees: no pixel of the image is left in the bitmap');
  Assert.IsTrue(Abs(MarkCount - 400) <= 60, IntToStr(Degs)+ ' degrees: the lime block of 400 pixels must still be whole, found '+ IntToStr(MarkCount));
  Assert.IsTrue(Abs(MarkSumX / MarkCount - ((FBitmap.Width  - 1) / 2 + MarkDX * C - MarkDY * S)) <= 2.0,
    IntToStr(Degs)+ ' degrees: the lime block is at x='+ FormatFloat('0.0', MarkSumX / MarkCount)+ ', a clockwise turn puts it at x='+ FormatFloat('0.0', (FBitmap.Width - 1) / 2 + MarkDX * C - MarkDY * S));
  Assert.IsTrue(Abs(MarkSumY / MarkCount - ((FBitmap.Height - 1) / 2 + MarkDX * S + MarkDY * C)) <= 2.0,
    IntToStr(Degs)+ ' degrees: the lime block is at y='+ FormatFloat('0.0', MarkSumY / MarkCount)+ ', a clockwise turn puts it at y='+ FormatFloat('0.0', (FBitmap.Height - 1) / 2 + MarkDX * S + MarkDY * C));
  Assert.IsTrue(Abs(Count - SourceArea) <= SourceArea * 0.05,
    IntToStr(Degs)+ ' degrees: the rotated image must keep its area of '+ IntToStr(SourceArea)+ ' pixels, found '+ IntToStr(Count)+ ' (a smaller area means a part was cut off)');

  MidX:= SumX / Count;
  MidY:= SumY / Count;
  Assert.IsTrue(Abs(MidX - (FBitmap.Width - 1) / 2) <= 1.0,
    IntToStr(Degs)+ ' degrees: the image is not centred horizontally: its middle is at x='+ FormatFloat('0.0', MidX)+ ' in a bitmap '+ IntToStr(FBitmap.Width)+ ' wide');
  Assert.IsTrue(Abs(MidY - (FBitmap.Height - 1) / 2) <= 1.0,
    IntToStr(Degs)+ ' degrees: the image is not centred vertically: its middle is at y='+ FormatFloat('0.0', MidY)+ ' in a bitmap '+ IntToStr(FBitmap.Height)+ ' high');
end;


{ Without AdjustSize the bitmap keeps its size and the image turns around its own middle:
  a 9x9 red block in the middle of a 101x81 white bitmap must still be in the middle after 45 degrees. }
procedure TTestGraphRotate.TestRotateGDI_NoAdjustSize_KeepsCentre;
VAR
  BMP: TBitmap;
  x, y, Count: Integer;
  SumX, SumY: Int64;
  RGB: Cardinal;
begin
  BMP:= TBitmap.Create;
  TRY
    BMP.PixelFormat:= pf24bit;
    BMP.SetSize(101, 81);
    FillBitmapWithColor(BMP, clWhite);
    BMP.Canvas.Brush.Color:= clRed;
    BMP.Canvas.FillRect(Rect(46, 36, 55, 45));   { 9x9, its middle pixel is 50,40 = the middle pixel of the bitmap }

    RotateBitmapGDI(BMP, 45, FALSE, clYellow);

    Assert.AreEqual(101, BMP.Width,  'Width must not change without AdjustSize');
    Assert.AreEqual(81,  BMP.Height, 'Height must not change without AdjustSize');

    { The corner 0,0 is 64 pixels from the middle, so after 45 degrees no part of the image (half width 50.5) covers it }
    RGB:= ColorToRGB(BMP.Canvas.Pixels[0, 0]);
    Assert.IsTrue((GetRValue(RGB) > 200) AND (GetGValue(RGB) > 200) AND (GetBValue(RGB) < 60),
      'The image was turned, so the corner 0,0 must show the background colour (yellow), found RGB '+ IntToHex(RGB, 6));

    Count:= 0;
    SumX:= 0;
    SumY:= 0;
    for y:= 0 to BMP.Height-1 do
      for x:= 0 to BMP.Width-1 do
        begin
          RGB:= ColorToRGB(BMP.Canvas.Pixels[x, y]);
          if GetGValue(RGB) < 128 then   { red has no green, white has all of it }
            begin
              Inc(Count);
              Inc(SumX, x);
              Inc(SumY, y);
            end;
        end;

    Assert.IsTrue((Count > 40) AND (Count < 120), 'The red block, and nothing else without green, must still be in the bitmap (found '+ IntToStr(Count)+ ' red pixels, the block has 81)');
    Assert.IsTrue(Abs(SumX / Count - 50) <= 1.0, 'The block must stay in the middle: its middle is at x='+ FormatFloat('0.0', SumX / Count)+ ', expected 50');
    Assert.IsTrue(Abs(SumY / Count - 40) <= 1.0, 'The block must stay in the middle: its middle is at y='+ FormatFloat('0.0', SumY / Count)+ ', expected 40');
  FINALLY
    FreeAndNil(BMP);
  END;
end;


{ The dispatcher (GR32 when available, otherwise GDI) must honor the same direction contract. }
procedure TTestGraphRotate.TestRotateDispatcher_90_IsClockwise;
begin
  PrepareMarkedBitmap;
  RotateBitmap(FBitmap, 90, TRUE, clWhite);

  Assert.AreEqual(80,  FBitmap.Width,  'AdjustSize: width must become the old height');
  Assert.AreEqual(100, FBitmap.Height, 'AdjustSize: height must become the old width');
  AssertPixelIsRed (75, 50, 'Dispatcher 90 CW: old TOP band must be on the RIGHT edge');
  AssertPixelIsBlue(40,  5, 'Dispatcher 90 CW: old LEFT band must be on the TOP edge');
end;


procedure TTestGraphRotate.TestRotateDispatcher_270_IsCounterClockwise;
begin
  PrepareMarkedBitmap;
  RotateBitmap(FBitmap, 270, TRUE, clWhite);

  Assert.AreEqual(80,  FBitmap.Width,  'AdjustSize: width must become the old height');
  Assert.AreEqual(100, FBitmap.Height, 'AdjustSize: height must become the old width');
  AssertPixelIsRed ( 5, 50, 'Dispatcher 270 (90 CCW): old TOP band must be on the LEFT edge');
  AssertPixelIsBlue(40, 95, 'Dispatcher 270 (90 CCW): old LEFT band must be on the BOTTOM edge');
end;


{ RotateBitmap Tests }

procedure TTestGraphRotate.TestRotateBitmap_NilBitmap;
begin
  Assert.WillRaise(
    procedure
    begin
      RotateBitmap(NIL, 90);
    end,
    EAssertionFailed);
end;


procedure TTestGraphRotate.TestRotateBitmap_ZeroDegrees;
VAR
  OrigWidth, OrigHeight: Integer;
begin
  OrigWidth:= FBitmap.Width;
  OrigHeight:= FBitmap.Height;

  RotateBitmap(FBitmap, 0);

  { Zero degrees should not change the bitmap }
  Assert.AreEqual(OrigWidth, FBitmap.Width, 'Width should not change');
  Assert.AreEqual(OrigHeight, FBitmap.Height, 'Height should not change');
end;


procedure TTestGraphRotate.TestRotateBitmap_90Degrees;
begin
  Assert.WillNotRaise(
    procedure
    begin
      RotateBitmap(FBitmap, 90);
    end);
end;


procedure TTestGraphRotate.TestRotateBitmap_180Degrees;
begin
  Assert.WillNotRaise(
    procedure
    begin
      RotateBitmap(FBitmap, 180);
    end);
end;


procedure TTestGraphRotate.TestRotateBitmap_270Degrees;
begin
  Assert.WillNotRaise(
    procedure
    begin
      RotateBitmap(FBitmap, 270);
    end);
end;


procedure TTestGraphRotate.TestRotateBitmap_45Degrees_AdjustSize;
begin
  Assert.WillNotRaise(
    procedure
    begin
      RotateBitmap(FBitmap, 45, TRUE);
    end);
end;


procedure TTestGraphRotate.TestRotateBitmap_45Degrees_NoAdjustSize;
VAR
  OrigWidth, OrigHeight: Integer;
begin
  OrigWidth:= FBitmap.Width;
  OrigHeight:= FBitmap.Height;

  RotateBitmap(FBitmap, 45, FALSE);

  { With AdjustSize=FALSE, dimensions should remain the same }
  Assert.AreEqual(OrigWidth, FBitmap.Width, 'Width should not change');
  Assert.AreEqual(OrigHeight, FBitmap.Height, 'Height should not change');
end;


{ RotateBitmapGDI Tests }

procedure TTestGraphRotate.TestRotateBitmapGDI_NilBitmap;
begin
  Assert.WillRaise(
    procedure
    begin
      RotateBitmapGDI(NIL, 90);
    end,
    EAssertionFailed);
end;


procedure TTestGraphRotate.TestRotateBitmapGDI_BasicCall;
begin
  Assert.WillNotRaise(
    procedure
    begin
      RotateBitmapGDI(FBitmap, 45);
    end);
end;


procedure TTestGraphRotate.TestRotateBitmapGDI_90Degrees_AdjustSize;
VAR
  OrigWidth, OrigHeight: Integer;
begin
  OrigWidth:= FBitmap.Width;
  OrigHeight:= FBitmap.Height;

  RotateBitmapGDI(FBitmap, 90, TRUE);

  { 90 degree rotation with AdjustSize should swap dimensions }
  Assert.AreEqual(OrigHeight, FBitmap.Width, 'Width should equal original height');
  Assert.AreEqual(OrigWidth, FBitmap.Height, 'Height should equal original width');
end;


procedure TTestGraphRotate.TestRotateBitmapGDI_90Degrees_NoAdjustSize;
VAR
  OrigWidth, OrigHeight: Integer;
begin
  OrigWidth:= FBitmap.Width;
  OrigHeight:= FBitmap.Height;

  RotateBitmapGDI(FBitmap, 90, FALSE);

  { With AdjustSize=FALSE, dimensions should remain the same }
  Assert.AreEqual(OrigWidth, FBitmap.Width, 'Width should not change');
  Assert.AreEqual(OrigHeight, FBitmap.Height, 'Height should not change');
end;


procedure TTestGraphRotate.TestRotateBitmapGDI_WithBackgroundColor;
begin
  Assert.WillNotRaise(
    procedure
    begin
      RotateBitmapGDI(FBitmap, 45, TRUE, clBlue);
    end);
end;


{ RotateBitmapSWT Tests }

procedure TTestGraphRotate.TestRotateBitmapSWT_NilBitmap;
begin
  Assert.WillRaise(
    procedure
    begin
      {$WARNINGS OFF}
      RotateBitmapSWT(NIL, DegToRad(90));
      {$WARNINGS ON}
    end,
    EAssertionFailed);
end;


procedure TTestGraphRotate.TestRotateBitmapSWT_BasicCall;
begin
  Assert.WillNotRaise(
    procedure
    begin
      {$WARNINGS OFF}
      RotateBitmapSWT(FBitmap, DegToRad(45));
      {$WARNINGS ON}
    end);
end;


procedure TTestGraphRotate.TestRotateBitmapSWT_90Degrees_AdjustSize;
begin
  Assert.WillNotRaise(
    procedure
    begin
      {$WARNINGS OFF}
      RotateBitmapSWT(FBitmap, DegToRad(90), TRUE);
      {$WARNINGS ON}
    end);
end;


{ RotateBitmapPLG Tests }

procedure TTestGraphRotate.TestRotateBitmapPLG_NilBitmap;
begin
  Assert.WillRaise(
    procedure
    begin
      {$WARNINGS OFF}
      RotateBitmapPLG(NIL, DegToRad(90));
      {$WARNINGS ON}
    end,
    EAssertionFailed);
end;


procedure TTestGraphRotate.TestRotateBitmapPLG_BasicCall;
begin
  Assert.WillNotRaise(
    procedure
    begin
      {$WARNINGS OFF}
      RotateBitmapPLG(FBitmap, DegToRad(45));
      {$WARNINGS ON}
    end);
end;


procedure TTestGraphRotate.TestRotateBitmapPLG_90Degrees_AdjustSize;
begin
  Assert.WillNotRaise(
    procedure
    begin
      {$WARNINGS OFF}
      RotateBitmapPLG(FBitmap, DegToRad(90), TRUE);
      {$WARNINGS ON}
    end);
end;


{ RotateBitmapBLT Tests }

procedure TTestGraphRotate.TestRotateBitmapBLT_NilBitmap;
begin
  Assert.WillRaise(
    procedure
    begin
      RotateBitmapBLT(NIL, DegToRad(90), 100, 80);
    end,
    EAssertionFailed);
end;


procedure TTestGraphRotate.TestRotateBitmapBLT_BasicCall;
begin
  Assert.WillNotRaise(
    procedure
    begin
      RotateBitmapBLT(FBitmap, DegToRad(45), 100, 80);
    end);
end;


procedure TTestGraphRotate.TestRotateBitmapBLT_90Degrees;
begin
  Assert.WillNotRaise(
    procedure
    begin
      RotateBitmapBLT(FBitmap, DegToRad(90), 100, 80);
    end);
end;


{ TRotateSense Tests }

procedure TTestGraphRotate.TestTRotateSense_Values;
begin
  { Verify enum values are correctly defined }
  Assert.AreEqual(0, Ord(rtNone), 'rtNone should be 0');
  Assert.AreEqual(1, Ord(rtLeft), 'rtLeft should be 1');
  Assert.AreEqual(2, Ord(rtRight), 'rtRight should be 2');
  Assert.AreEqual(3, Ord(rtExif), 'rtExif should be 3');
end;


{ RSpatialParams Tests }

procedure TTestGraphRotate.TestRSpatialParams_Reset;
VAR
  Params: RSpatialParams;
begin
  { Set some values first }
  Params.Flip:= TRUE;
  Params.Mirror:= TRUE;
  Params.Rotation:= rtLeft;

  { Reset should restore defaults }
  Params.Reset;

  Assert.IsFalse(Params.Flip, 'Flip should be FALSE after Reset');
  Assert.IsFalse(Params.Mirror, 'Mirror should be FALSE after Reset');
  Assert.AreEqual(rtExif, Params.Rotation, 'Rotation should be rtExif after Reset');
end;


procedure TTestGraphRotate.TestRSpatialParams_Reset_DefaultFlip;
VAR
  Params: RSpatialParams;
begin
  Params.Reset;
  Assert.IsFalse(Params.Flip, 'Default Flip should be FALSE');
end;


procedure TTestGraphRotate.TestRSpatialParams_Reset_DefaultMirror;
VAR
  Params: RSpatialParams;
begin
  Params.Reset;
  Assert.IsFalse(Params.Mirror, 'Default Mirror should be FALSE');
end;


procedure TTestGraphRotate.TestRSpatialParams_Reset_DefaultRotation;
VAR
  Params: RSpatialParams;
begin
  Params.Reset;
  Assert.AreEqual(rtExif, Params.Rotation, 'Default Rotation should be rtExif');
end;


{ RSpatialParams Stream Tests }

procedure TTestGraphRotate.TestRSpatialParams_WriteReadStream;
VAR
  WriteParams, ReadParams: RSpatialParams;
  TempFile: string;
  Stream: TLightStream;
begin
  TempFile:= FRunFolder + 'TestSpatialParams.tmp';

  WriteParams.Flip:= TRUE;
  WriteParams.Mirror:= TRUE;
  WriteParams.Rotation:= rtRight;

  { Write to stream }
  Stream:= TLightStream.CreateWrite(TempFile);
  TRY
    WriteParams.WriteToStream(Stream);
  FINALLY
    FreeAndNil(Stream);
  END;

  { Read from stream }
  Stream:= TLightStream.CreateRead(TempFile);
  TRY
    ReadParams.ReadFromStream(Stream);
  FINALLY
    FreeAndNil(Stream);
  END;

  { Verify values }
  Assert.AreEqual(WriteParams.Flip, ReadParams.Flip, 'Flip should match');
  Assert.AreEqual(WriteParams.Mirror, ReadParams.Mirror, 'Mirror should match');
  Assert.AreEqual(WriteParams.Rotation, ReadParams.Rotation, 'Rotation should match');

  DeleteFileInFolder(TempFile, FRunFolder);
end;


procedure TTestGraphRotate.TestRSpatialParams_WriteReadStream_AllRotations;
VAR
  WriteParams, ReadParams: RSpatialParams;
  TempFile: string;
  Stream: TLightStream;
  Rot: TRotateSense;
begin
  TempFile:= FRunFolder + 'TestSpatialParamsRot.tmp';

  { Test all rotation values }
  for Rot:= Low(TRotateSense) to High(TRotateSense) do
   begin
    WriteParams.Reset;
    WriteParams.Rotation:= Rot;

    Stream:= TLightStream.CreateWrite(TempFile);
    TRY
      WriteParams.WriteToStream(Stream);
    FINALLY
      FreeAndNil(Stream);
    END;

    Stream:= TLightStream.CreateRead(TempFile);
    TRY
      ReadParams.ReadFromStream(Stream);
    FINALLY
      FreeAndNil(Stream);
    END;

    Assert.AreEqual(Rot, ReadParams.Rotation, 'Rotation ' + IntToStr(Ord(Rot)) + ' should match');
   end;

  DeleteFileInFolder(TempFile, FRunFolder);
end;


procedure TTestGraphRotate.TestRSpatialParams_ReadStream_InvalidRotation;
VAR
  ReadParams: RSpatialParams;
  TempFile: string;
  Stream: TLightStream;
begin
  TempFile:= FRunFolder + 'TestSpatialParamsInv.tmp';

  { Write invalid rotation value directly }
  Stream:= TLightStream.CreateWrite(TempFile);
  TRY
    Stream.WriteBoolean(FALSE);  { Flip }
    Stream.WriteBoolean(FALSE);  { Mirror }
    Stream.WriteByte(255);       { Invalid rotation value }
    Stream.WritePaddingValidation;   { ReadFromStream ends with ReadPaddingValidation, so the padding must carry the signature }
  FINALLY
    FreeAndNil(Stream);
  END;

  { Read should handle invalid value gracefully }
  Stream:= TLightStream.CreateRead(TempFile);
  TRY
    ReadParams.ReadFromStream(Stream);
  FINALLY
    FreeAndNil(Stream);
  END;

  { Invalid value should default to rtNone }
  Assert.AreEqual(rtNone, ReadParams.Rotation, 'Invalid rotation should default to rtNone');

  DeleteFileInFolder(TempFile, FRunFolder);
end;


{ Rotation Dimension Tests }

procedure TTestGraphRotate.TestRotation_90Degrees_SwapsDimensions;
VAR
  OrigWidth, OrigHeight: Integer;
begin
  OrigWidth:= FBitmap.Width;
  OrigHeight:= FBitmap.Height;

  RotateBitmapGDI(FBitmap, 90, TRUE);

  { 90 degree rotation should swap width and height }
  Assert.AreEqual(OrigHeight, FBitmap.Width, 'Width should equal original height after 90 degree rotation');
  Assert.AreEqual(OrigWidth, FBitmap.Height, 'Height should equal original width after 90 degree rotation');
end;


procedure TTestGraphRotate.TestRotation_180Degrees_PreservesDimensions;
VAR
  OrigWidth, OrigHeight: Integer;
begin
  OrigWidth:= FBitmap.Width;
  OrigHeight:= FBitmap.Height;

  RotateBitmapGDI(FBitmap, 180, TRUE);

  { 180 degree rotation should preserve dimensions }
  Assert.AreEqual(OrigWidth, FBitmap.Width, 'Width should be preserved after 180 degree rotation');
  Assert.AreEqual(OrigHeight, FBitmap.Height, 'Height should be preserved after 180 degree rotation');
end;


procedure TTestGraphRotate.TestRotation_45Degrees_IncreasesDimensions;
VAR
  OrigWidth, OrigHeight: Integer;
begin
  OrigWidth:= FBitmap.Width;
  OrigHeight:= FBitmap.Height;

  RotateBitmapGDI(FBitmap, 45, TRUE);

  { 45 degree rotation with AdjustSize should increase dimensions to fit rotated image }
  Assert.IsTrue(FBitmap.Width > OrigWidth, 'Width should increase after 45 degree rotation');
  Assert.IsTrue(FBitmap.Height > OrigHeight, 'Height should increase after 45 degree rotation');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestGraphRotate);

end.
