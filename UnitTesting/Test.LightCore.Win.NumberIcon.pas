UNIT Test.LightCore.Win.NumberIcon;

{=============================================================================================================
   Unit tests for LightCore.Win.NumberIcon.pas

   The digits look like this: see EXPECTED in TestLayoutDigits_EveryCellOfEachDigit.
   The lit cells per digit below were counted by hand in that table, row by row:
     0: 2+2+2+2+2+2+2 = 14     1: 1+2+1+1+1+1+3 = 10     2: 2+2+1+1+1+1+4 = 12     3: 3+1+1+2+1+1+3 = 12
     4: 1+2+2+2+4+1+1 = 13     5: 4+1+3+1+1+2+2 = 14     6: 2+1+1+3+2+2+2 = 13     7: 4+1+1+1+1+1+1 = 10
     8: 2+2+2+2+2+2+2 = 14     9: 2+2+2+3+1+1+2 = 13

   Where a text sits on the 16x16 grid (rule of the same unit): the digits are 4 cells wide with 1 cell between them,
   centred, 7 rows high from row 4.
     "7"   is 4 cells wide: columns 6..9. Its top row is "####": row 4, columns 6..9.
     "100" is 14 cells wide: columns 1..14. The top row of "1" is "..#.": row 4, column 3.
           The second row of the last "0" is "#..#": row 5, columns 11 and 14.
   Every free cell that touches a lit cell (also diagonally) is outline.
=============================================================================================================}

INTERFACE
{$IFDEF MSWINDOWS}

USES
  Winapi.Windows, System.SysUtils, System.Math,
  DUnitX.TestFramework,
  LightCore.Win.NumberIcon;

TYPE
  [TestFixture]
  TTestNumberIcon = class
  private
    function glyphCells(CONST Txt: string): Integer;
    function iconPixel(Icon: HICON; X, Y: Integer; out Size: Integer): Cardinal;
  public
    [Test]
    [TestCase('Digit 0', '0,14')]
    [TestCase('Digit 1', '1,10')]
    [TestCase('Digit 2', '2,12')]
    [TestCase('Digit 3', '3,12')]
    [TestCase('Digit 4', '4,13')]
    [TestCase('Digit 5', '5,14')]
    [TestCase('Digit 6', '6,13')]
    [TestCase('Digit 7', '7,10')]
    [TestCase('Digit 8', '8,14')]
    [TestCase('Digit 9', '9,13')]
    procedure TestLayoutDigits_LitCellsOfEachDigit(CONST Digit: string; Expected: Integer);
    [Test] procedure TestLayoutDigits_EveryCellOfEachDigit;
    [Test] procedure TestLayoutDigits_OneDigit_Centred;
    [Test] procedure TestLayoutDigits_ThreeDigits_FillTheWidth;
    [Test] procedure TestLayoutDigits_OutlineAroundLitCells;
    [Test] procedure TestLayoutDigits_OutlineIsEveryNeighbourOfALitCell;
    [Test]
    [TestCase('Empty', '')]
    [TestCase('Four digits', '1000')]
    [TestCase('A letter', '4x')]
    [TestCase('A percent sign', '42%')]
    procedure TestLayoutDigits_BadText_Raises(CONST Txt: string);
    [Test] procedure TestMakeNumberIcon_HasTheSmallIconSize;
    [Test] procedure TestMakeNumberIcon_EachSize_PixelsOfTheScaledGrid;
    [Test] procedure TestMakeNumberIcon_BackgroundHasTheColour;
    [Test] procedure TestMakeNumberIcon_DigitIsWhite;
    [Test] procedure TestMakeNumberIcon_DigitHasTheColourAskedFor;
    [Test] procedure TestMakeNumberIcon_ManyIcons_LeakNoGdiObject;
  end;

{$ENDIF}


IMPLEMENTATION
{$IFDEF MSWINDOWS}


function TTestNumberIcon.glyphCells(CONST Txt: string): Integer;
VAR
  Cells: TIconCellGrid;
  Row, Col: Integer;
begin
  Cells:= LayoutDigits(Txt);
  Result:= 0;
  for Row:= 0 to ICON_GRID - 1 do
    for Col:= 0 to ICON_GRID - 1 do
      if Cells[Row, Col] = tcGlyph
      then Inc(Result);
end;


{ The colour of one pixel of the icon as $00RRGGBB, and the icon's width in pixels }
function TTestNumberIcon.iconPixel(Icon: HICON; X, Y: Integer; out Size: Integer): Cardinal;
VAR
  Info: TIconInfo;
  Bmp: Winapi.Windows.TBitmap;
  Bmi: TBitmapInfo;
  Pixels: TArray<Cardinal>;
  DC: HDC;
begin
  Result:= 0;
  Size:= 0;
  if NOT GetIconInfo(Icon, Info) then EXIT;
  TRY
    if GetObject(Info.hbmColor, SizeOf(Bmp), @Bmp) = 0 then EXIT;
    Size:= Bmp.bmWidth;
    SetLength(Pixels, Bmp.bmWidth * Bmp.bmHeight);
    FillChar(Bmi, SizeOf(Bmi), 0);
    Bmi.bmiHeader.biSize       := SizeOf(TBitmapInfoHeader);
    Bmi.bmiHeader.biWidth      := Bmp.bmWidth;
    Bmi.bmiHeader.biHeight     := -Bmp.bmHeight;     { Top-down: pixel (X, Y) is at index Y * width + X }
    Bmi.bmiHeader.biPlanes     := 1;
    Bmi.bmiHeader.biBitCount   := 32;
    Bmi.bmiHeader.biCompression:= BI_RGB;
    DC:= GetDC(0);
    TRY
      if GetDIBits(DC, Info.hbmColor, 0, Bmp.bmHeight, @Pixels[0], Bmi, DIB_RGB_COLORS) = 0 then EXIT;
    FINALLY
      ReleaseDC(0, DC);
    END;
    Result:= Pixels[Y * Bmp.bmWidth + X];       { With the alpha byte: $FF = opaque }
  FINALLY
    DeleteObject(Info.hbmColor);
    DeleteObject(Info.hbmMask);
  END;
end;


procedure TTestNumberIcon.TestLayoutDigits_LitCellsOfEachDigit(CONST Digit: string; Expected: Integer);
begin
  Assert.AreEqual(Expected, glyphCells(Digit));
end;


{ Every cell of each digit, not only how many are lit: two swapped rows keep the count.
  One digit sits in rows 4..10, columns 6..9 of the 16 x 16 grid. }
procedure TTestNumberIcon.TestLayoutDigits_EveryCellOfEachDigit;
CONST
  EXPECTED: array['0'..'9', 0..6] of string = (
    ('.##.', '#..#', '#..#', '#..#', '#..#', '#..#', '.##.'),
    ('..#.', '.##.', '..#.', '..#.', '..#.', '..#.', '.###'),
    ('.##.', '#..#', '...#', '..#.', '.#..', '#...', '####'),
    ('###.', '...#', '...#', '.##.', '...#', '...#', '###.'),
    ('..#.', '.##.', '#.#.', '#.#.', '####', '..#.', '..#.'),
    ('####', '#...', '###.', '...#', '...#', '#..#', '.##.'),
    ('.##.', '#...', '#...', '###.', '#..#', '#..#', '.##.'),
    ('####', '...#', '..#.', '..#.', '.#..', '.#..', '.#..'),
    ('.##.', '#..#', '#..#', '.##.', '#..#', '#..#', '.##.'),
    ('.##.', '#..#', '#..#', '.###', '...#', '...#', '.##.'));
VAR
  Cells: TIconCellGrid;
  Digit: Char;
  Row, Col: Integer;
  Lit: Boolean;
begin
  for Digit:= '0' to '9' do
   begin
    Cells:= LayoutDigits(Digit);
    for Row:= 0 to 6 do
      for Col:= 0 to 3 do
       begin
        Lit:= EXPECTED[Digit, Row][Col + 1] = '#';
        Assert.AreEqual(Lit, Cells[Row + 4, Col + 6] = tcGlyph,
                        'digit ' + Digit + ', glyph row ' + IntToStr(Row) + ', column ' + IntToStr(Col));
       end;
   end;
end;


procedure TTestNumberIcon.TestLayoutDigits_OneDigit_Centred;
VAR
  Cells: TIconCellGrid;
  Col: Integer;
begin
  Cells:= LayoutDigits('7');
  for Col:= 6 to 9 do
    Assert.AreEqual(Ord(tcGlyph), Ord(Cells[4, Col]), 'top row of the 7, column ' + IntToStr(Col));
  Assert.AreEqual(Ord(tcNone), Ord(Cells[0, 0]));
  Assert.AreEqual(Ord(tcNone), Ord(Cells[4, 3]), 'left of the digit and its outline');
  Assert.AreEqual(Ord(tcNone), Ord(Cells[12, 8]), 'below the digit and its outline');
end;


{ "100": 10 + 14 + 14 = 38 lit cells, from column 1 to column 14 }
procedure TTestNumberIcon.TestLayoutDigits_ThreeDigits_FillTheWidth;
VAR Cells: TIconCellGrid;
begin
  Cells:= LayoutDigits('100');
  Assert.AreEqual(38, glyphCells('100'));
  Assert.AreEqual(Ord(tcGlyph), Ord(Cells[4, 3]),  'top of the 1');
  Assert.AreEqual(Ord(tcGlyph), Ord(Cells[5, 11]), 'left side of the last 0');
  Assert.AreEqual(Ord(tcGlyph), Ord(Cells[5, 14]), 'right side of the last 0');
end;


{ All 256 cells: outline when one of the 8 neighbours is lit, else empty }
procedure TTestNumberIcon.TestLayoutDigits_OutlineIsEveryNeighbourOfALitCell;
VAR
  Cells: TIconCellGrid;
  Txt: string;
  Row, Col, R, C: Integer;
  Expected: TIconCell;
begin
  for Txt in TArray<string>.Create('0', '1', '2', '3', '4', '5', '6', '7', '8', '9', '100') do
   begin
    Cells:= LayoutDigits(Txt);
    for Row:= 0 to ICON_GRID - 1 do
      for Col:= 0 to ICON_GRID - 1 do
       begin
        if Cells[Row, Col] = tcGlyph then Continue;
        Expected:= tcNone;
        for R:= Max(Row - 1, 0) to Min(Row + 1, ICON_GRID - 1) do
          for C:= Max(Col - 1, 0) to Min(Col + 1, ICON_GRID - 1) do
            if Cells[R, C] = tcGlyph
            then Expected:= tcOutline;
        Assert.AreEqual(Ord(Expected), Ord(Cells[Row, Col]), Txt + ', row ' + IntToStr(Row) + ', column ' + IntToStr(Col));
       end;
   end;
end;


procedure TTestNumberIcon.TestLayoutDigits_OutlineAroundLitCells;
VAR Cells: TIconCellGrid;
begin
  Cells:= LayoutDigits('100');
  Assert.AreEqual(Ord(tcOutline), Ord(Cells[5, 15]), 'right of the last 0: the last column of the grid');
  Assert.AreEqual(Ord(tcOutline), Ord(Cells[3, 3]),  'above the top of the 1');
  Assert.AreEqual(Ord(tcOutline), Ord(Cells[4, 2]),  'left of the top of the 1');
  Assert.AreEqual(Ord(tcNone),    Ord(Cells[2, 3]),  'two cells above the 1');
  { (3,2) and (3,4) touch only the top cell of the 1 (4,3), and only diagonally: (4,2) and (4,4) are free }
  Assert.AreEqual(Ord(tcOutline), Ord(Cells[3, 2]),  'diagonal: above-left of the top of the 1');
  Assert.AreEqual(Ord(tcOutline), Ord(Cells[3, 4]),  'diagonal: above-right of the top of the 1');
end;


{ A caller keeps its old icon when the number cannot be drawn: it relies on the exception }
procedure TTestNumberIcon.TestLayoutDigits_BadText_Raises(CONST Txt: string);
begin
  Assert.WillRaise(procedure begin LayoutDigits(Txt); end, EArgumentException);
end;


procedure TTestNumberIcon.TestMakeNumberIcon_HasTheSmallIconSize;
VAR
  Icon: HICON;
  Size: Integer;
begin
  Icon:= MakeNumberIcon(30, 180, 60, '42');
  TRY
    Assert.AreNotEqual<NativeUInt>(0, Icon, 'no icon was made');
    iconPixel(Icon, 0, 0, Size);
    Assert.AreEqual(GetSystemMetrics(SM_CXSMICON), Size);
  FINALLY
    DestroyIcon(Icon);
  END;
end;


{ The top-left pixel belongs to grid cell (0, 0), which no text reaches: it shows the colour asked for }
{ The icon at 100%, 150% and 200% (16, 24, 32 pixels). Pixel P shows grid cell P x 16 div Size, worked out by hand:
  the "7" has its top row lit in cells (row 4, columns 6..9); cell (4, 5) is its outline.
    16: cell (4,7) at pixel (7,4);   cell (4,5) at pixel (5,4)
    24: cell (4,7) starts at (11,6)  [11 x 16 div 24 = 7, 6 x 16 div 24 = 4]; cell (4,5) at (8,6)  [8 x 16 div 24 = 5]
    32: cell (4,7) starts at (14,8);  cell (4,5) at (11,8)  [11 x 16 div 32 = 5] }
procedure TTestNumberIcon.TestMakeNumberIcon_EachSize_PixelsOfTheScaledGrid;
CONST
  SIZES : array[0..2] of Integer = (16, 24, 32);
  WHITE_X: array[0..2] of Integer = ( 7, 11, 14);
  WHITE_Y: array[0..2] of Integer = ( 4,  6,  8);
  BLACK_X: array[0..2] of Integer = ( 5,  8, 11);
  BLACK_Y: array[0..2] of Integer = ( 4,  6,  8);
VAR
  Icon: HICON;
  i, Width: Integer;
begin
  for i:= 0 to High(SIZES) do
   begin
    Icon:= MakeNumberIcon(210, 40, 40, '7', SIZES[i]);
    TRY
      Assert.AreNotEqual<NativeUInt>(0, Icon, 'no icon was made at ' + IntToStr(SIZES[i]));
      Assert.AreEqual<Cardinal>($FFD22828, iconPixel(Icon, 0, 0, Width), 'background at ' + IntToStr(SIZES[i]));
      Assert.AreEqual(SIZES[i], Width, 'icon width');
      Assert.AreEqual<Cardinal>($FFFFFFFF, iconPixel(Icon, WHITE_X[i], WHITE_Y[i], Width), 'digit at ' + IntToStr(SIZES[i]));
      Assert.AreEqual<Cardinal>($FF000000, iconPixel(Icon, BLACK_X[i], BLACK_Y[i], Width), 'outline at ' + IntToStr(SIZES[i]));
    FINALLY
      DestroyIcon(Icon);
    END;
   end;
end;


procedure TTestNumberIcon.TestMakeNumberIcon_BackgroundHasTheColour;
VAR
  Icon: HICON;
  Size: Integer;
begin
  Icon:= MakeNumberIcon(30, 180, 60, '100');
  TRY
    Assert.AreNotEqual<NativeUInt>(0, Icon, 'no icon was made');
    Assert.AreEqual<Cardinal>($FF1EB43C, iconPixel(Icon, 0, 0, Size));   { 30 = $1E, 180 = $B4, 60 = $3C }
  FINALLY
    DestroyIcon(Icon);
  END;
end;


{ "7": its top row is lit at grid row 4, columns 6..9. The first pixel of cell (row 4, column 7) is white.
  A pixel P shows cell P * 16 div size, so the first pixel of cell C is the smallest P with P * 16 >= C * size. }
procedure TTestNumberIcon.TestMakeNumberIcon_DigitIsWhite;
VAR
  Icon: HICON;
  Size, X, Y: Integer;
begin
  Size:= GetSystemMetrics(SM_CXSMICON);
  X:= (7 * Size + ICON_GRID - 1) div ICON_GRID;
  Y:= (4 * Size + ICON_GRID - 1) div ICON_GRID;

  Icon:= MakeNumberIcon(210, 40, 40, '7');
  TRY
    Assert.AreNotEqual<NativeUInt>(0, Icon, 'no icon was made');
    Assert.AreEqual<Cardinal>($FFFFFFFF, iconPixel(Icon, X, Y, Size));
  FINALLY
    DestroyIcon(Icon);
  END;
end;


{ Three different parts, so that a swap of red and blue is seen. The pixels: see TestMakeNumberIcon_EachSize_PixelsOfTheScaledGrid. }
procedure TTestNumberIcon.TestMakeNumberIcon_DigitHasTheColourAskedFor;
VAR
  Icon: HICON;
  Width: Integer;
begin
  Icon:= MakeNumberIcon(210, 40, 40, '7', 16, RGB(1, 2, 3));
  TRY
    Assert.AreEqual<Cardinal>($FF010203, iconPixel(Icon, 7, 4, Width), 'digit');
    Assert.AreEqual<Cardinal>($FF000000, iconPixel(Icon, 5, 4, Width), 'the outline stays black');
    Assert.AreEqual<Cardinal>($FFD22828, iconPixel(Icon, 0, 0, Width), 'background');
  FINALLY
    DestroyIcon(Icon);
  END;
end;


{ Every icon made and destroyed must leave no bitmap or device context behind: the tray icon is rebuilt for years.
  A leak of one GDI object per icon would show as 300 here; a few objects of the test run itself are allowed. }
procedure TTestNumberIcon.TestMakeNumberIcon_ManyIcons_LeakNoGdiObject;
CONST
  ICON_COUNT = 300;
  ALLOWED    = 5;
VAR
  Icon: HICON;
  Before, After: Cardinal;
  i: Integer;
begin
  Icon:= MakeNumberIcon(128, 128, 128, '1');    { The first call may load something that stays loaded }
  Assert.AreNotEqual<NativeUInt>(0, Icon, 'no icon was made');
  DestroyIcon(Icon);

  Before:= GetGuiResources(GetCurrentProcess, GR_GDIOBJECTS);
  for i:= 1 to ICON_COUNT do
   begin
    Icon:= MakeNumberIcon(230, 120, 20, IntToStr(i mod 101));
    DestroyIcon(Icon);
   end;
  After:= GetGuiResources(GetCurrentProcess, GR_GDIOBJECTS);

  Assert.IsTrue(After <= Before + ALLOWED, 'GDI objects before: ' + IntToStr(Before) + ', after: ' + IntToStr(After));
end;


INITIALIZATION
  TDUnitX.RegisterTestFixture(TTestNumberIcon);
{$ENDIF}

end.
