unit Test.LightVcl.Graph.BkgColor;

{=============================================================================================================
   Unit tests for LightVcl.Graph.BkgColor
   Tests bitmap border effects: fading, color detection, border removal.

   Includes TestInsight support: define TESTINSIGHT in project options.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  Winapi.Windows,      { RGB }
  Vcl.Graphics;

type
  [TestFixture]
  TTestBkgColor = class
  private
    FTestBitmap: TBitmap;
    function CreateSolidColorBitmap(Width, Height: Integer; Color: TColor): TBitmap;
    function CreateBitmapWithBlackBorder(Width, Height: Integer; BorderWidth: Integer; InnerColor: TColor): TBitmap;
    /// No test needs a gradient yet, and an uncalled private method is compiler hint H2219.
    /// Bring both halves back when a test for a non-uniform background is written.
    /// function CreateGradientBitmap(Width, Height: Integer): TBitmap;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { LineIsBlack Tests }
    [Test]
    procedure TestLineIsBlack_BlackLine;

    [Test]
    procedure TestLineIsBlack_WhiteLine;

    [Test]
    procedure TestLineIsBlack_NearBlackLine;

    [Test]
    procedure TestLineIsBlack_InvalidRow;

    [Test]
    procedure TestLineIsBlack_NilBitmap;

    { HasBlackBorder Tests }
    [Test]
    procedure TestHasBlackBorder_WithBlackBorder;

    [Test]
    procedure TestHasBlackBorder_WithoutBlackBorder;

    [Test]
    procedure TestHasBlackBorder_NilBitmap;

    { RemoveBorder Tests }
    [Test]
    procedure TestRemoveBorder_ReducesSize;

    [Test]
    procedure TestRemoveBorder_NilBitmap;

    { ApplyBorderRectOut Tests }
    [Test]
    procedure TestApplyBorderRectOut_IncreasesSize;

    [Test]
    procedure TestApplyBorderRectOut_ZeroBorder;

    [Test]
    procedure TestApplyBorderRectOut_NilBitmap;

    { ApplyBorderRectIn Tests }
    [Test]
    procedure TestApplyBorderRectIn_SameSize;

    [Test]
    procedure TestApplyBorderRectIn_ZeroBorder;

    [Test]
    procedure TestApplyBorderRectIn_NilBitmap;

    { GetBorderDominantColor Tests }
    [Test]
    procedure TestGetBorderDominantColor_SolidColor;

    [Test]
    procedure TestGetBorderDominantColor_TooSmallImage;

    [Test]
    procedure TestGetBorderDominantColor_NilBitmap;

    [Test]
    procedure TestGetBorderDominantColor_AllBorders;

    { FadeBorder Tests }
    [Test]
    procedure TestFadeBorder_PictureTallerThanOutput_FillsSideBands;

    [Test]
    procedure TestFadeBorder_PictureTallerThanOutput_Fade;

    [Test]
    procedure TestFadeBorder_PictureLargerOnBothAxes_IsCentered;

    [Test]
    procedure TestFadeBorder_Rectangles_NoOutline;

    [Test]
    procedure TestFadeBorder_Triangles_TwoSides_NoBlackLine;

    [Test]
    procedure TestFadeBorder_PictureUnder12Pixels_IsDrawn;

    [Test]
    procedure TestFadeBorder_NegativeNeighborDist_IsTreatedAsZero;
  end;


implementation

uses
  LightVcl.Graph.BkgColor,
  LightCore.Graph.BkgColorParams;


{ Helper Methods }

{ Paints one 1-pixel side of BMP in Color }
procedure PaintSide(BMP: TBitmap; Side: TBorderType; Color: TColor);
VAR R: TRect;
begin
  R:= Rect(0, 0, 0, 0);
  case Side of
    btTop   : R:= Rect(0, 0, BMP.Width, 1);
    btBottom: R:= Rect(0, BMP.Height- 1, BMP.Width, BMP.Height);
    btLeft  : R:= Rect(0, 0, 1, BMP.Height);
    btRight : R:= Rect(BMP.Width- 1, 0, BMP.Width, BMP.Height);
  end;
  BMP.Canvas.Brush.Color:= Color;
  BMP.Canvas.FillRect(R);
end;


{ Counts the pixels of BMP that are exactly black }
function CountBlackPixels(BMP: TBitmap): Integer;
VAR X, Y: Integer;
begin
  Result:= 0;
  for Y:= 0 to BMP.Height- 1 do
    for X:= 0 to BMP.Width- 1 do
      if BMP.Canvas.Pixels[X, Y] = clBlack
      then Inc(Result);
end;


function TTestBkgColor.CreateSolidColorBitmap(Width, Height: Integer; Color: TColor): TBitmap;
begin
  Result:= TBitmap.Create;
  Result.SetSize(Width, Height);
  Result.PixelFormat:= pf24bit;
  Result.Canvas.Brush.Color:= Color;
  Result.Canvas.FillRect(Rect(0, 0, Width, Height));
end;


function TTestBkgColor.CreateBitmapWithBlackBorder(Width, Height: Integer; BorderWidth: Integer; InnerColor: TColor): TBitmap;
begin
  Result:= TBitmap.Create;
  Result.SetSize(Width, Height);
  Result.PixelFormat:= pf24bit;

  { Fill with black first }
  Result.Canvas.Brush.Color:= clBlack;
  Result.Canvas.FillRect(Rect(0, 0, Width, Height));

  { Fill inner area with different color }
  Result.Canvas.Brush.Color:= InnerColor;
  Result.Canvas.FillRect(Rect(BorderWidth, BorderWidth, Width - BorderWidth, Height - BorderWidth));
end;


/// function TTestBkgColor.CreateGradientBitmap(Width, Height: Integer): TBitmap;
/// VAR
///   x, y: Integer;
/// begin
///   Result:= TBitmap.Create;
///   Result.SetSize(Width, Height);
///   Result.PixelFormat:= pf24bit;
///
///   { Create a simple gradient from black at top to white at bottom }
///   for y:= 0 to Height - 1 do
///     for x:= 0 to Width - 1 do
///       Result.Canvas.Pixels[x, y]:= RGB(
///         (y * 255) div Height,
///         (y * 255) div Height,
///         (y * 255) div Height
///       );
/// end;


procedure TTestBkgColor.Setup;
begin
  FTestBitmap:= NIL;
end;


procedure TTestBkgColor.TearDown;
begin
  FreeAndNil(FTestBitmap);
end;


{ LineIsBlack Tests }

procedure TTestBkgColor.TestLineIsBlack_BlackLine;
begin
  FTestBitmap:= CreateSolidColorBitmap(100, 50, clBlack);
  Assert.IsTrue(LineIsBlack(FTestBitmap, 0, 3), 'First line of black bitmap should be black');
  Assert.IsTrue(LineIsBlack(FTestBitmap, 25, 3), 'Middle line of black bitmap should be black');
  Assert.IsTrue(LineIsBlack(FTestBitmap, 49, 3), 'Last line of black bitmap should be black');
end;


procedure TTestBkgColor.TestLineIsBlack_WhiteLine;
begin
  FTestBitmap:= CreateSolidColorBitmap(100, 50, clWhite);
  Assert.IsFalse(LineIsBlack(FTestBitmap, 0, 3), 'White line should not be detected as black');
  Assert.IsFalse(LineIsBlack(FTestBitmap, 25, 3), 'White line should not be detected as black');
end;


procedure TTestBkgColor.TestLineIsBlack_NearBlackLine;
begin
  { Create a bitmap with very dark gray (near black) }
  FTestBitmap:= CreateSolidColorBitmap(100, 50, RGB(2, 2, 2));
  Assert.IsTrue(LineIsBlack(FTestBitmap, 0, 3), 'Near-black line should be detected as black with tolerance 3');

  { Create with slightly brighter gray }
  FreeAndNil(FTestBitmap);
  FTestBitmap:= CreateSolidColorBitmap(100, 50, RGB(10, 10, 10));
  Assert.IsFalse(LineIsBlack(FTestBitmap, 0, 3), 'Brighter gray should not be detected as black with tolerance 3');
  Assert.IsTrue(LineIsBlack(FTestBitmap, 0, 15), 'Brighter gray should be detected as black with higher tolerance');
end;


procedure TTestBkgColor.TestLineIsBlack_InvalidRow;
begin
  FTestBitmap:= CreateSolidColorBitmap(100, 50, clBlack);

  Assert.WillRaise(
    procedure
    begin
      LineIsBlack(FTestBitmap, -1, 3);
    end,
    Exception,
    'Should raise exception for negative row'
  );

  Assert.WillRaise(
    procedure
    begin
      LineIsBlack(FTestBitmap, 50, 3);  { Height is 50, so valid rows are 0-49 }
    end,
    Exception,
    'Should raise exception for row >= Height'
  );
end;


procedure TTestBkgColor.TestLineIsBlack_NilBitmap;
begin
  Assert.WillRaise(
    procedure
    begin
      LineIsBlack(NIL, 0, 3);
    end,
    Exception,
    'Should raise exception for nil bitmap'
  );
end;


{ HasBlackBorder Tests }

procedure TTestBkgColor.TestHasBlackBorder_WithBlackBorder;
CONST
  SideName: array[TBorderType] of string = ('top', 'bottom', 'left', 'right');
VAR
  Side: TBorderType;
begin
  { Create bitmap with 1-pixel black border and white interior }
  FTestBitmap:= CreateBitmapWithBlackBorder(100, 100, 1, clWhite);
  Assert.IsTrue(HasBlackBorder(FTestBitmap, 5), 'Should detect black border');

  { HasBlackBorder is TRUE only if all four sides are black, so one white side must make it FALSE.
    The repainted side also whitens one corner pixel of each neighbouring side. That side then averages 255 DIV 100 = 2,
    under the tolerance 5, so it still counts as black. }
  for Side:= Low(TBorderType) to High(TBorderType) do
    begin
      FreeAndNil(FTestBitmap);
      FTestBitmap:= CreateBitmapWithBlackBorder(100, 100, 1, clWhite);
      PaintSide(FTestBitmap, Side, clWhite);
      Assert.IsFalse(HasBlackBorder(FTestBitmap, 5), 'Three sides are black but the ' + SideName[Side] + ' side is white');
    end;
end;


procedure TTestBkgColor.TestHasBlackBorder_WithoutBlackBorder;
begin
  { Solid white bitmap - no black border }
  FTestBitmap:= CreateSolidColorBitmap(100, 100, clWhite);
  Assert.IsFalse(HasBlackBorder(FTestBitmap, 5), 'Should not detect black border on white image');

  { Solid red bitmap }
  FreeAndNil(FTestBitmap);
  FTestBitmap:= CreateSolidColorBitmap(100, 100, clRed);
  Assert.IsFalse(HasBlackBorder(FTestBitmap, 5), 'Should not detect black border on red image');
end;


procedure TTestBkgColor.TestHasBlackBorder_NilBitmap;
begin
  Assert.WillRaise(
    procedure
    begin
      HasBlackBorder(NIL, 5);
    end,
    Exception,
    'Should raise exception for nil bitmap'
  );
end;


{ RemoveBorder Tests }

procedure TTestBkgColor.TestRemoveBorder_ReducesSize;
VAR
  OrigWidth, OrigHeight: Integer;
begin
  FTestBitmap:= CreateBitmapWithBlackBorder(100, 80, 1, clWhite);
  { Mark the two corners of the interior, just inside the border }
  FTestBitmap.Canvas.Pixels[1, 1]  := clRed;
  FTestBitmap.Canvas.Pixels[98, 78]:= clLime;
  OrigWidth:= FTestBitmap.Width;
  OrigHeight:= FTestBitmap.Height;

  RemoveBorder(FTestBitmap);

  { RemoveBorder crops 1 pixel from each side }
  Assert.AreEqual(OrigWidth - 2, FTestBitmap.Width, 'Width should decrease by 2');
  Assert.AreEqual(OrigHeight - 2, FTestBitmap.Height, 'Height should decrease by 2');
  { The interior moves up and left by one pixel }
  Assert.AreEqual(Integer(clRed),  Integer(FTestBitmap.Canvas.Pixels[0, 0]),   'Interior (1, 1) becomes (0, 0)');
  Assert.AreEqual(Integer(clLime), Integer(FTestBitmap.Canvas.Pixels[97, 77]), 'Interior (98, 78) becomes (97, 77)');
  Assert.AreEqual(0, CountBlackPixels(FTestBitmap), 'No pixel of the black border may remain');
end;


procedure TTestBkgColor.TestRemoveBorder_NilBitmap;
begin
  Assert.WillRaise(
    procedure
    begin
      RemoveBorder(NIL);
    end,
    Exception,
    'Should raise exception for nil bitmap'
  );
end;


{ ApplyBorderRectOut Tests }

procedure TTestBkgColor.TestApplyBorderRectOut_IncreasesSize;
VAR
  OrigWidth, OrigHeight: Integer;
  BorderSize: Integer;
begin
  FTestBitmap:= CreateSolidColorBitmap(100, 80, clBlue);
  { Mark two pixels of the original, one pixel inside its edge }
  FTestBitmap.Canvas.Pixels[1, 1]  := clRed;
  FTestBitmap.Canvas.Pixels[98, 78]:= clLime;
  OrigWidth:= FTestBitmap.Width;
  OrigHeight:= FTestBitmap.Height;
  BorderSize:= 10;

  ApplyBorderRectOut(FTestBitmap, BorderSize, clWhite, FALSE);

  { Size should increase by 2*BorderSize in each dimension }
  Assert.AreEqual(OrigWidth + (BorderSize * 2), FTestBitmap.Width, 'Width should increase by 2*BorderSize');
  Assert.AreEqual(OrigHeight + (BorderSize * 2), FTestBitmap.Height, 'Height should increase by 2*BorderSize');

  { The 10-pixel band around the original has FrameColor }
  Assert.AreEqual(Integer(clWhite), Integer(FTestBitmap.Canvas.Pixels[0, 0]),    'Outer corner: FrameColor');
  Assert.AreEqual(Integer(clWhite), Integer(FTestBitmap.Canvas.Pixels[9, 50]),   'Left band: FrameColor');
  Assert.AreEqual(Integer(clWhite), Integer(FTestBitmap.Canvas.Pixels[110, 50]), 'Right band: FrameColor');
  Assert.AreEqual(Integer(clWhite), Integer(FTestBitmap.Canvas.Pixels[60, 90]),  'Bottom band: FrameColor');
  Assert.AreEqual(Integer(clWhite), Integer(FTestBitmap.Canvas.Pixels[119, 99]), 'Far outer corner: FrameColor');

  { The original is copied to X 10..109, Y 10..89. Its outermost pixels become the inner frame, in
    DarkenColor(clWhite, 40) = RGB(102, 102, 102): Round(255 * 40 / 100) = 102 (LightVcl.Graph.Util.DarkenColor) }
  Assert.AreEqual(Integer($00666666), Integer(FTestBitmap.Canvas.Pixels[10, 10]),  'Inner frame, top-left corner');
  Assert.AreEqual(Integer($00666666), Integer(FTestBitmap.Canvas.Pixels[109, 89]), 'Inner frame, bottom-right corner');
  Assert.AreEqual(Integer($00666666), Integer(FTestBitmap.Canvas.Pixels[10, 50]),  'Inner frame, left side');
  Assert.AreEqual(Integer($00666666), Integer(FTestBitmap.Canvas.Pixels[60, 10]),  'Inner frame, top side');

  { Inside the inner frame the original stays, shifted by BorderSize }
  Assert.AreEqual(Integer(clRed),  Integer(FTestBitmap.Canvas.Pixels[11, 11]),  'Original (1, 1) moves to (11, 11)');
  Assert.AreEqual(Integer(clLime), Integer(FTestBitmap.Canvas.Pixels[108, 88]), 'Original (98, 78) moves to (108, 88)');
  Assert.AreEqual(Integer(clBlue), Integer(FTestBitmap.Canvas.Pixels[60, 50]),  'Original (50, 40) moves to (60, 50)');
end;


procedure TTestBkgColor.TestApplyBorderRectOut_ZeroBorder;
VAR
  OrigWidth, OrigHeight: Integer;
begin
  FTestBitmap:= CreateSolidColorBitmap(100, 80, clBlue);
  OrigWidth:= FTestBitmap.Width;
  OrigHeight:= FTestBitmap.Height;

  ApplyBorderRectOut(FTestBitmap, 0, clWhite, FALSE);

  { Size should remain unchanged with zero border }
  Assert.AreEqual(OrigWidth, FTestBitmap.Width, 'Width should remain unchanged');
  Assert.AreEqual(OrigHeight, FTestBitmap.Height, 'Height should remain unchanged');

  { A zero border leaves the picture as it was. Without the early exit the routine would still draw the darkened inner frame on the edge pixels. }
  Assert.AreEqual(Integer(clBlue), Integer(FTestBitmap.Canvas.Pixels[0, 0]),   'Corner must stay blue');
  Assert.AreEqual(Integer(clBlue), Integer(FTestBitmap.Canvas.Pixels[99, 79]), 'Far corner must stay blue');
  Assert.AreEqual(Integer(clBlue), Integer(FTestBitmap.Canvas.Pixels[50, 0]),  'Top edge must stay blue');
  Assert.AreEqual(Integer(clBlue), Integer(FTestBitmap.Canvas.Pixels[0, 40]),  'Left edge must stay blue');
end;


procedure TTestBkgColor.TestApplyBorderRectOut_NilBitmap;
begin
  Assert.WillRaise(
    procedure
    begin
      ApplyBorderRectOut(NIL, 10, clWhite, FALSE);
    end,
    Exception,
    'Should raise exception for nil bitmap'
  );
end;


{ ApplyBorderRectIn Tests }

procedure TTestBkgColor.TestApplyBorderRectIn_SameSize;
VAR
  OrigWidth, OrigHeight: Integer;
begin
  FTestBitmap:= CreateSolidColorBitmap(100, 80, clBlue);
  OrigWidth:= FTestBitmap.Width;
  OrigHeight:= FTestBitmap.Height;

  ApplyBorderRectIn(FTestBitmap, 5, clRed);

  { Size should remain unchanged - border is drawn inside }
  Assert.AreEqual(OrigWidth, FTestBitmap.Width, 'Width should remain unchanged');
  Assert.AreEqual(OrigHeight, FTestBitmap.Height, 'Height should remain unchanged');

  { The 5-pixel border is red on all four edges; the pixel just inside it stays blue }
  Assert.AreEqual(Integer(clRed),  Integer(FTestBitmap.Canvas.Pixels[0, 40]),  'Left edge must be red');
  Assert.AreEqual(Integer(clRed),  Integer(FTestBitmap.Canvas.Pixels[4, 40]),  'Column 4 is inside a 5-pixel border');
  Assert.AreEqual(Integer(clRed),  Integer(FTestBitmap.Canvas.Pixels[50, 0]),  'Top edge must be red');
  Assert.AreEqual(Integer(clRed),  Integer(FTestBitmap.Canvas.Pixels[99, 40]), 'Right edge must be red');
  Assert.AreEqual(Integer(clRed),  Integer(FTestBitmap.Canvas.Pixels[50, 79]), 'Bottom edge must be red');
  Assert.AreEqual(Integer(clBlue), Integer(FTestBitmap.Canvas.Pixels[5, 40]),  'Column 5 is outside the border');
  Assert.AreEqual(Integer(clBlue), Integer(FTestBitmap.Canvas.Pixels[50, 40]), 'Center must stay blue');
end;


procedure TTestBkgColor.TestApplyBorderRectIn_ZeroBorder;
VAR
  OrigWidth, OrigHeight: Integer;
begin
  FTestBitmap:= CreateSolidColorBitmap(100, 80, clBlue);
  OrigWidth:= FTestBitmap.Width;
  OrigHeight:= FTestBitmap.Height;

  ApplyBorderRectIn(FTestBitmap, 0, clRed);

  { No change with zero border }
  Assert.AreEqual(OrigWidth, FTestBitmap.Width, 'Width should remain unchanged');
  Assert.AreEqual(OrigHeight, FTestBitmap.Height, 'Height should remain unchanged');
  Assert.AreEqual(Integer(clBlue), Integer(FTestBitmap.Canvas.Pixels[0, 0]),   'A zero border must not paint the corner');
  Assert.AreEqual(Integer(clBlue), Integer(FTestBitmap.Canvas.Pixels[99, 79]), 'A zero border must not paint the far corner');
end;


procedure TTestBkgColor.TestApplyBorderRectIn_NilBitmap;
begin
  Assert.WillRaise(
    procedure
    begin
      ApplyBorderRectIn(NIL, 10, clWhite);
    end,
    Exception,
    'Should raise exception for nil bitmap'
  );
end;


{ GetBorderDominantColor Tests }

procedure TTestBkgColor.TestGetBorderDominantColor_SolidColor;
VAR
  DominantColor: TColor;
begin
  FTestBitmap:= CreateSolidColorBitmap(100, 100, clRed);

  DominantColor:= GetBorderDominantColor(FTestBitmap, btTop, 8);
  Assert.AreEqual(Integer(clRed), Integer(DominantColor), 'Top border should be red');

  DominantColor:= GetBorderDominantColor(FTestBitmap, btBottom, 8);
  Assert.AreEqual(Integer(clRed), Integer(DominantColor), 'Bottom border should be red');

  DominantColor:= GetBorderDominantColor(FTestBitmap, btLeft, 8);
  Assert.AreEqual(Integer(clRed), Integer(DominantColor), 'Left border should be red');

  DominantColor:= GetBorderDominantColor(FTestBitmap, btRight, 8);
  Assert.AreEqual(Integer(clRed), Integer(DominantColor), 'Right border should be red');

  { Each side in its own color, so a side that samples the wrong row or column gives a wrong answer.
    Left and right are painted last: they are red and lime over their whole length, while top and bottom keep
    98 of their 100 pixels in their own color. }
  FreeAndNil(FTestBitmap);
  FTestBitmap:= CreateSolidColorBitmap(100, 100, clWhite);
  PaintSide(FTestBitmap, btTop,    clBlue);
  PaintSide(FTestBitmap, btBottom, clYellow);
  PaintSide(FTestBitmap, btLeft,   clRed);
  PaintSide(FTestBitmap, btRight,  clLime);

  Assert.AreEqual(Integer(clBlue),   Integer(GetBorderDominantColor(FTestBitmap, btTop,    8)), 'Top border is blue');
  Assert.AreEqual(Integer(clYellow), Integer(GetBorderDominantColor(FTestBitmap, btBottom, 8)), 'Bottom border is yellow');
  Assert.AreEqual(Integer(clRed),    Integer(GetBorderDominantColor(FTestBitmap, btLeft,   8)), 'Left border is red');
  Assert.AreEqual(Integer(clLime),   Integer(GetBorderDominantColor(FTestBitmap, btRight,  8)), 'Right border is lime');
end;


procedure TTestBkgColor.TestGetBorderDominantColor_TooSmallImage;
VAR
  DominantColor: TColor;
begin
  { Image smaller than 4x4 should return -1 }
  FTestBitmap:= CreateSolidColorBitmap(3, 3, clRed);
  DominantColor:= GetBorderDominantColor(FTestBitmap, btTop, 8);
  Assert.AreEqual(-1, Integer(DominantColor), 'Should return -1 for too small image');
end;


procedure TTestBkgColor.TestGetBorderDominantColor_NilBitmap;
begin
  Assert.WillRaise(
    procedure
    begin
      GetBorderDominantColor(NIL, btTop, 8);
    end,
    Exception,
    'Should raise exception for nil bitmap'
  );
end;


procedure TTestBkgColor.TestGetBorderDominantColor_AllBorders;
VAR
  DominantColor: TColor;
begin
  { Create bitmap with different colored borders }
  FTestBitmap:= TBitmap.Create;
  FTestBitmap.SetSize(100, 100);
  FTestBitmap.PixelFormat:= pf24bit;

  { Fill with white }
  FTestBitmap.Canvas.Brush.Color:= clWhite;
  FTestBitmap.Canvas.FillRect(Rect(0, 0, 100, 100));

  { Draw colored borders }
  FTestBitmap.Canvas.Pen.Color:= clRed;
  FTestBitmap.Canvas.MoveTo(0, 0);
  FTestBitmap.Canvas.LineTo(100, 0);  { Top = Red }

  FTestBitmap.Canvas.Pen.Color:= clBlue;
  FTestBitmap.Canvas.MoveTo(0, 99);
  FTestBitmap.Canvas.LineTo(100, 99);  { Bottom = Blue }

  { Test detection }
  DominantColor:= GetBorderDominantColor(FTestBitmap, btTop, 8);
  Assert.AreEqual(Integer(clRed), Integer(DominantColor), 'Top border should be red');

  DominantColor:= GetBorderDominantColor(FTestBitmap, btBottom, 8);
  Assert.AreEqual(Integer(clBlue), Integer(DominantColor), 'Bottom border should be blue');
end;


{ FadeBorder Tests }

{ Counts the pixels of BMP that do not have exactly this color }
function CountOtherPixels(BMP: TBitmap; Color: TColor): Integer;
VAR X, Y: Integer;
begin
  Result:= 0;
  for Y:= 0 to BMP.Height- 1 do
    for X:= 0 to BMP.Width- 1 do
      if BMP.Canvas.Pixels[X, Y] <> Color
      then Inc(Result);
end;


function UserColorParams(Color: TColor; FillType: TFillType): RBkgColorParams;
begin
  Result.Reset;
  Result.EffectShape:= esOneColor;
  Result.EffectColor:= ecUserColor;
  Result.Color      := Color;
  Result.FillType   := FillType;
end;


{ A 1080x1920 picture on a 1920x1080 monitor, in small. OutBMP holds the previous wallpaper (red). }
procedure TTestBkgColor.TestFadeBorder_PictureTallerThanOutput_FillsSideBands;
VAR OutBMP: TBitmap;
begin
  FTestBitmap:= CreateSolidColorBitmap(20, 50, clBlue);
  OutBMP:= CreateSolidColorBitmap(40, 30, clRed);
  TRY
    FadeBorder(FTestBitmap, OutBMP, UserColorParams(clLime, ftSolid), [btLeft, btRight]);

    Assert.AreEqual(Integer(clLime), Integer(OutBMP.Canvas.Pixels[0,  0]),  'Left band, top');
    Assert.AreEqual(Integer(clLime), Integer(OutBMP.Canvas.Pixels[9,  15]), 'Left band, beside the picture');
    Assert.AreEqual(Integer(clLime), Integer(OutBMP.Canvas.Pixels[30, 15]), 'Right band, beside the picture');
    Assert.AreEqual(Integer(clLime), Integer(OutBMP.Canvas.Pixels[39, 29]), 'Right band, bottom');
    Assert.AreEqual(Integer(clBlue), Integer(OutBMP.Canvas.Pixels[10, 0]),  'Picture, top left');
    Assert.AreEqual(Integer(clBlue), Integer(OutBMP.Canvas.Pixels[29, 29]), 'Picture, bottom right');
  FINALLY
    FreeAndNil(OutBMP);
  END;
end;


procedure TTestBkgColor.TestFadeBorder_PictureTallerThanOutput_Fade;
VAR OutBMP: TBitmap;
begin
  FTestBitmap:= CreateSolidColorBitmap(20, 50, clBlue);
  OutBMP:= CreateSolidColorBitmap(40, 30, clRed);
  TRY
    FadeBorder(FTestBitmap, OutBMP, UserColorParams(clLime, ftFade), [btLeft, btRight]);

    Assert.AreNotEqual(Integer(clRed), Integer(OutBMP.Canvas.Pixels[0,  15]), 'The left band still shows the previous wallpaper');
    Assert.AreNotEqual(Integer(clRed), Integer(OutBMP.Canvas.Pixels[39, 15]), 'The right band still shows the previous wallpaper');
    Assert.AreEqual(Integer(clBlue), Integer(OutBMP.Canvas.Pixels[20, 15]), 'Picture, center');
  FINALLY
    FreeAndNil(OutBMP);
  END;
end;


procedure TTestBkgColor.TestFadeBorder_PictureLargerOnBothAxes_IsCentered;
VAR OutBMP: TBitmap;
begin
  FTestBitmap:= CreateSolidColorBitmap(60, 50, clBlue);
  FTestBitmap.Canvas.Pixels[10, 10]:= clYellow;     { (60-40)/2, (50-30)/2: the first visible pixel }
  OutBMP:= CreateSolidColorBitmap(40, 30, clRed);
  TRY
    FadeBorder(FTestBitmap, OutBMP, UserColorParams(clLime, ftFade), [btTop, btBottom, btLeft, btRight]);

    Assert.AreEqual(Integer(clYellow), Integer(OutBMP.Canvas.Pixels[0, 0]), 'The picture must be centered');
    Assert.AreEqual(1, CountOtherPixels(OutBMP, clBlue), 'Only the marked pixel may differ from the picture color');
  FINALLY
    FreeAndNil(OutBMP);
  END;
end;


{ The bands take the color of the picture, so the whole output must have one color }
procedure TTestBkgColor.TestFadeBorder_Rectangles_NoOutline;
VAR
  OutBMP: TBitmap;
  Params: RBkgColorParams;
begin
  Params.Reset;
  Params.EffectShape:= esRectangles;
  Params.EffectColor:= ecAutoDetBorder;
  Params.FillType   := ftSolid;

  FTestBitmap:= CreateSolidColorBitmap(20, 20, clYellow);
  OutBMP:= CreateSolidColorBitmap(60, 40, clRed);
  TRY
    OutBMP.Canvas.Pen.Color:= clBlack;
    FadeBorder(FTestBitmap, OutBMP, Params, [btTop, btBottom, btLeft, btRight]);
    Assert.AreEqual(0, CountOtherPixels(OutBMP, clYellow), 'An outline was drawn around the colored halves');
  FINALLY
    FreeAndNil(OutBMP);
  END;
end;


procedure TTestBkgColor.TestFadeBorder_Triangles_TwoSides_NoBlackLine;
VAR
  OutBMP: TBitmap;
  Params: RBkgColorParams;
begin
  Params.Reset;
  Params.EffectShape:= esTriangles;
  Params.EffectColor:= ecAutoDetBorder;
  Params.FillType   := ftSolid;

  OutBMP:= CreateSolidColorBitmap(60, 40, clRed);
  TRY
    { Bands left and right }
    FTestBitmap:= CreateSolidColorBitmap(20, 40, clYellow);
    FadeBorder(FTestBitmap, OutBMP, Params, [btLeft, btRight]);
    Assert.AreEqual(0, CountOtherPixels(OutBMP, clYellow), 'Bands left and right');

    { Bands top and bottom }
    FreeAndNil(FTestBitmap);
    FTestBitmap:= CreateSolidColorBitmap(60, 20, clLime);
    FadeBorder(FTestBitmap, OutBMP, Params, [btTop, btBottom]);
    Assert.AreEqual(0, CountOtherPixels(OutBMP, clLime), 'Bands top and bottom');
  FINALLY
    FreeAndNil(OutBMP);
  END;
end;


procedure TTestBkgColor.TestFadeBorder_PictureUnder12Pixels_IsDrawn;
VAR OutBMP: TBitmap;
begin
  FTestBitmap:= CreateSolidColorBitmap(20, 8, clLime);
  OutBMP:= CreateSolidColorBitmap(60, 40, clRed);
  TRY
    FadeBorder(FTestBitmap, OutBMP, UserColorParams(clBlue, ftFade), [btTop, btBottom, btLeft, btRight]);

    Assert.AreEqual(Integer(clLime), Integer(OutBMP.Canvas.Pixels[30, 20]), 'The picture must be drawn');
    Assert.AreEqual(20*8, CountOtherPixels(OutBMP, clBlue), 'All pixels outside of the picture must have the background color');
  FINALLY
    FreeAndNil(OutBMP);
  END;
end;


procedure TTestBkgColor.TestFadeBorder_NegativeNeighborDist_IsTreatedAsZero;
VAR
  OutBMP, Expected: TBitmap;
  Params: RBkgColorParams;
  X, Y, Differences: Integer;
begin
  FTestBitmap:= CreateSolidColorBitmap(20, 20, clBlue);
  Params:= UserColorParams(clLime, ftFade);
  Expected:= NIL;
  OutBMP:= CreateSolidColorBitmap(60, 40, clRed);
  TRY
    Expected:= CreateSolidColorBitmap(60, 40, clRed);
    Params.NeighborDist:= 0;
    FadeBorder(FTestBitmap, Expected, Params, [btTop, btBottom, btLeft, btRight]);

    Params.NeighborDist:= -5;
    FadeBorder(FTestBitmap, OutBMP, Params, [btTop, btBottom, btLeft, btRight]);

    Differences:= 0;
    for Y:= 0 to OutBMP.Height- 1 do
      for X:= 0 to OutBMP.Width- 1 do
        if OutBMP.Canvas.Pixels[X, Y] <> Expected.Canvas.Pixels[X, Y]
        then Inc(Differences);
    Assert.AreEqual(0, Differences, 'A negative distance must give the picture of distance 0');
  FINALLY
    FreeAndNil(Expected);
    FreeAndNil(OutBMP);
  END;
end;


initialization
  TDUnitX.RegisterTestFixture(TTestBkgColor);

end.
