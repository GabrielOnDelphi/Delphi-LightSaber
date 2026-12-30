UNIT LightCore.Win.NumberIcon;

{$IFNDEF MSWINDOWS}
  {$MESSAGE FATAL 'LightCore.Win.NumberIcon is Windows-only. Its package LightCore.Win builds for Win32 and Win64 only.'}
{$ENDIF}

{=============================================================================================================
   2026.12.30
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   An icon that shows a number: a square of one colour with 1 to 3 digits on it. Made for the tray icon of a program (a percent, a count).
   Plain Win32 (CreateDIBSection, CreateIconIndirect), no VCL.

   The digits are white with a black outline, so they read on every colour. A caller can give them another colour; the outline stays black.
   They come from a 4x7 pixel font laid on a 16x16 grid: "100" is 3 x 4 + 2 gaps = 14 cells, plus one outline cell on each side = 16, the whole icon width.
   The icon is built at SM_CXSMICON pixels (16 at 100%, 24 at 150%, 32 at 200%) and the grid is scaled to it.

   Who owns the icon: the caller of MakeNumberIcon.
   Hand it to a TIcon (TIcon.Handle:= ...), which destroys it when the TIcon takes another image or is freed, or call DestroyIcon.

   Windows-only unit, package LightCore.Win: an HICON exists on no other platform. A build for Android, macOS or iOS stops at the top of this unit with a fatal compiler message.
=============================================================================================================}

INTERFACE

USES
  Winapi.Windows;

CONST
  ICON_GRID = 16;    { The layout grid; one cell = one pixel at 100% }
  WHITE_DIGITS = TColorRef($FFFFFF);

TYPE
  TIconCell     = (tcNone, tcOutline, tcGlyph);
  TIconCellGrid = array[0..ICON_GRID - 1, 0..ICON_GRID - 1] of TIconCell;   { [Row, Column] }

{ Txt (1 to 3 digits) centred on the 16x16 grid, with a one-cell outline around every lit cell }
function LayoutDigits(CONST Txt: string): TIconCellGrid;

{ A new icon of SM_CXSMICON pixels: a square of the colour Red, Green, Blue with the digits of Txt on it.
  Raises EOSError when Windows cannot make it. }
function MakeNumberIcon(Red, Green, Blue: Byte; CONST Txt: string): HICON; overload;

{ The same at Size x Size pixels (at least ICON_GRID), with digits of the colour DigitColor.
  For a program that is not DPI-aware: SM_CXSMICON is always 16 there. }
function MakeNumberIcon(Red, Green, Blue: Byte; CONST Txt: string; Size: Integer; DigitColor: TColorRef= WHITE_DIGITS): HICON; overload;


IMPLEMENTATION

USES
  System.SysUtils;

CONST
  GLYPH_W = 4;
  GLYPH_H = 7;
  MAX_DIGITS = 3;    { 3 digits and their outline fill the 16 cells }
  { One string per row, '#' = lit }
  DIGITS: array['0'..'9', 0..GLYPH_H - 1] of string = (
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


function LayoutDigits(CONST Txt: string): TIconCellGrid;
VAR
  Width, Left, Top: Integer;
  i, Row, Col, X, Y, dX, dY: Integer;
begin
  if (Length(Txt) < 1) OR (Length(Txt) > MAX_DIGITS)
  then raise EArgumentException.Create('LayoutDigits: 1 to 3 digits expected, got "' + Txt + '"');

  FillChar(Result, SizeOf(Result), 0);
  Width:= Length(Txt) * GLYPH_W + (Length(Txt) - 1);
  Left := (ICON_GRID - Width) div 2;
  Top  := (ICON_GRID - GLYPH_H) div 2;

  for i:= 1 to Length(Txt) do
   begin
    if NOT CharInSet(Txt[i], ['0'..'9'])
    then raise EArgumentException.Create('LayoutDigits: not a digit: "' + Txt + '"');

    for Row:= 0 to GLYPH_H - 1 do
      for Col:= 0 to GLYPH_W - 1 do
        if DIGITS[Txt[i], Row][Col + 1] = '#' then
         begin
          X:= Left + (i - 1) * (GLYPH_W + 1) + Col;
          Y:= Top + Row;
          Result[Y, X]:= tcGlyph;
          for dY:= -1 to 1 do
            for dX:= -1 to 1 do
              if  (Y + dY >= 0) AND (Y + dY < ICON_GRID)
              AND (X + dX >= 0) AND (X + dX < ICON_GRID)
              AND (Result[Y + dY, X + dX] = tcNone)
              then Result[Y + dY, X + dX]:= tcOutline;
         end;
   end;
end;


function MakeNumberIcon(Red, Green, Blue: Byte; CONST Txt: string): HICON;
begin
  Result:= MakeNumberIcon(Red, Green, Blue, Txt, GetSystemMetrics(SM_CXSMICON));
end;


function MakeNumberIcon(Red, Green, Blue: Byte; CONST Txt: string; Size: Integer; DigitColor: TColorRef= WHITE_DIGITS): HICON;
CONST
  OPAQUE = Cardinal($FF000000);
VAR
  Bmi: TBitmapInfo;
  Bits: Pointer;
  Pixel: PCardinal;
  BmpColor, BmpMask: HBITMAP;
  DC: HDC;
  Cells: TIconCellGrid;
  Mask: TBytes;
  Info: TIconInfo;
  Background, Digit: Cardinal;
  X, Y: Integer;
begin
  Cells:= LayoutDigits(Txt);     { Raises on a bad text, before any GDI object exists }
  if Size < ICON_GRID then Size:= ICON_GRID;

  { # Colour bitmap: 32 bits, top-down, so the pixels are written directly }
  FillChar(Bmi, SizeOf(Bmi), 0);
  Bmi.bmiHeader.biSize       := SizeOf(TBitmapInfoHeader);
  Bmi.bmiHeader.biWidth      := Size;
  Bmi.bmiHeader.biHeight     := -Size;
  Bmi.bmiHeader.biPlanes     := 1;
  Bmi.bmiHeader.biBitCount   := 32;
  Bmi.bmiHeader.biCompression:= BI_RGB;
  Bits:= NIL;
  DC:= GetDC(0);
  BmpColor:= CreateDIBSection(DC, Bmi, DIB_RGB_COLORS, Bits, 0, 0);
  ReleaseDC(0, DC);
  if (BmpColor = 0) OR (Bits = NIL) then
   begin
    if BmpColor <> 0 then DeleteObject(BmpColor);
    RaiseLastOSError;
   end;

  { # Pixels: pixel P takes grid cell P * 16 div Size, so at 24 pixels some cells are 1 pixel wide and some 2 }
  Background:= OPAQUE OR (Cardinal(Red) shl 16) OR (Cardinal(Green) shl 8) OR Blue;
  Digit     := OPAQUE OR (Cardinal(GetRValue(DigitColor)) shl 16) OR (Cardinal(GetGValue(DigitColor)) shl 8) OR GetBValue(DigitColor);    { A TColorRef is $BBGGRR, a pixel $AARRGGBB }
  Pixel:= Bits;
  for Y:= 0 to Size - 1 do
    for X:= 0 to Size - 1 do
     begin
      case Cells[Y * ICON_GRID div Size, X * ICON_GRID div Size] of
        tcGlyph  : Pixel^:= Digit;
        tcOutline: Pixel^:= OPAQUE;        { Black }
      else
        Pixel^:= Background;
      end;
      Inc(Pixel);
     end;

  { # Mask: all zeros = every pixel opaque. The rows of CreateBitmap are WORD-aligned. }
  SetLength(Mask, ((Size + 15) div 16) * 2 * Size);
  BmpMask:= CreateBitmap(Size, Size, 1, 1, @Mask[0]);

  Info.fIcon   := TRUE;
  Info.xHotspot:= 0;
  Info.yHotspot:= 0;
  Info.hbmMask := BmpMask;
  Info.hbmColor:= BmpColor;
  Result:= CreateIconIndirect(Info);     { Copies both bitmaps }

  DeleteObject(BmpColor);
  DeleteObject(BmpMask);
  if Result = 0 then RaiseLastOSError;
end;


end.
