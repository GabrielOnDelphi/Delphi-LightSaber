UNIT LightVcl.Graph.Util;

{=============================================================================================================
   Gabriel Moraru
   2026.06.10
   www.GabrielMoraru.com
   Github.com/GabrielOnDelphi/Delphi-LightSaber/blob/main/System/Copyright.txt
--------------------------------------------------------------------------------------------------------------

 Features:
   * Replace color
   * Lighten/darken color
   * Split color to RGB
   * Antialised line
   * Capture control canvas to BMP
   * Themes and styles

 External dependencies:
   * None

 Why is the canvas hidden?
    https://stackoverflow.com/questions/65050463/why-canvas-is-hidden-in-all-vcl-controls

 Also exists (Windows.pas):
    function GetRValue(rgb: DWORD): Byte;
    function GetGValue(rgb: DWORD): Byte;
    function GetBValue(rgb: DWORD): Byte;

 Also check Embarcadero's GraphUtil.pas

 Speed test for ScanLine
    SpeedTest: ScanLine vs Pixels[]
    http://ksymeon.blogspot.com.es/2010/02/getdibits-vs-scanline-vs-pixels-in.html
    Scanline is 140x faster than Pixels!!!

 TESTER:
    c:\Projects\Testers\cGraphUtil ReplaceColor\
--------------------------------------------------------------------------------------------------}

INTERFACE

USES
   Winapi.Windows,
   System.SysUtils, System.Classes, System.Types, System.Math,
   Vcl.Graphics, Vcl.Controls, Vcl.Themes, Vcl.GraphUtil;

TYPE

  { Scan line for pf24 images }
  TRGB24 = packed record
    B, G, R: Byte;
  end;
  TRGB24Array = packed array[0..MaxInt div SizeOf(TRGB24)-1] of TRGB24;
  PRGB24Array = ^TRGB24Array;


  { Scan line for pf32 images
    Also see System.SysUtils.PByteArray }
  TRGB32 = packed record
    B, G, R, A: Byte;
  end;
  TRGB32Array = packed array[0..MaxInt div SizeOf(TRGB32)-1] of TRGB32;  // some use MaxInt instead of MaxWord
  PRGB32Array = ^TRGB32Array;


  { We give this to a function that want to paint a text on screen. Instead of providing 4 parameters, we provide just this record (that we pre-fill) }
  TTextWithAttrib= record
    Text     : string;
    TextColor: TColor;
    BkgColor : TColor;
    FontSize : Integer;
  end;


{-------------------------------------------------------------------------------------------------------------
   Color
-------------------------------------------------------------------------------------------------------------}
 function  DarkenColor         (aColor: TColor; Percent: Byte): TColor;                           {  make a color more dark or light. Percent arata la cat la suta din luminozitate sa pun noua valoare. O= totally dark, 100= unchanged }
 function  LightenColor        (aColor: TColor; Percent: Byte): TColor;

 function  ChangeBrightness    (aSource: TColor; Change: Integer): TColor;
 function  ChangeColor         (aSourceColor, aDestClr: TColor; Change: Integer): TColor;         { Change Source color towards Destination. Change is in 'percents'. }

 function  SimilarColor        (Color1, Color2: TColor; Tolerance: Integer): Boolean;             { Checks is two colors are similar }
 function  ComplementaryColor  (aColor: TColor): TColor;

 { Color conversion }
 function  ColorToHtml         (aColor: TColor): string;
 function  HtmlToColor         (aColor: string): TColor;

 { Color split }
 function  RGB2Color           (R,G,B: Integer): Cardinal; deprecated 'Use WinApi.Windows.RGB instead.'  { !!!!! uses WinApi.Windows.RGB(R,G,B) }
 //function  RGB2Gray          (aColor: TColor) : TColor;  see RGB2Gray.pas            { If you want to convert a colored image into same gray scaled, then you must convert the color of the each pixel by the next schema }
 procedure SplitColor2RGB      (aColor: TColor; OUT R,G,B: Byte);
 function  Integer2Color       (i: Integer): TColor;                                              { Tries to make a color from an integer. The color are 'lighted' in this order: BGR.   }

 { Color blend }
 function  BlendColors         (Color1, Color2: TColor; A: Byte): TColor;                         { Mixing two colors.     Usage  NewColor:= Blend(Color1, Color2, blending level 0 to 100). 0 = fully Color2, 100 = fully Color1.    Source: http://rmklever.com/?cat=6 }
 function  CombinePixels       (Pixels: PByte; Weights: PInteger; Size: Cardinal): Integer;       { x86: SSE2 assembly. Win64: pure Pascal twin - same result, not vectorised. }
 function  MixColors           (FG, BG: TColor; BlendPower: Byte): TColor;                        { 0 = fully BG, 255 = fully FG }

 procedure ReplaceColor        (BMP: TBitmap; OldColor, NewColor: TColor);  overload;
 procedure ReplaceColor        (BMP: TBitmap; OldColor, NewColor: TColor; ToleranceR, ToleranceG, ToleranceB: Byte);  overload;

 function  GetAverageColor     (BMP: TBitmap; Fast: Boolean): TColor;
 function  GetAverageColorPf8  (BMP: TBitmap): Byte;                                                { TO BE DELETED - duplicate of LightVcl.Graph.UtilGray.GetAverageColorPf8 }

{-------------------------------------------------------------------------------------------------------------
   Lines
-------------------------------------------------------------------------------------------------------------}
 procedure AntialisedLine(Canvas: TCanvas; CONST AX1, AY1, AX2, AY2: Real; Color: TColor);
 procedure DrawPolygon   (Canvas: TCanvas; Color: TColor; const Points: array of integer);

{-------------------------------------------------------------------------------------------------------------
   Draw glyphs
-------------------------------------------------------------------------------------------------------------}
 procedure DrawTriangle (Canvas: TCanvas; Width, Height, BorderDistance: Integer);  { Draw a triangle (like a Play button) the that fits into the specified control }
 procedure DrawBorder   (Control: TWinControl);                                     { Draw red frame arround the specified control }
 procedure DrawCheck    (Canvas: TCanvas; Location : TPoint; Size: Integer; Shadow: Boolean = True);     deprecated 'Call directly VCLGhraphUtil instead.' { Draws checkmarks of any Size at Location with/out a shadow. }
 procedure DrawChevron  (Canvas: TCanvas; Direction: TScrollDirection; Location: TPoint; Size: Integer); deprecated 'Call directly VCLGhraphUtil instead.' { Draws arrows that look like ">" which can point in any TScrollDirection }
 procedure DrawArrow    (Canvas: TCanvas; Direction: TScrollDirection; Location: TPoint; Size: Integer); deprecated 'Call directly VCLGhraphUtil instead.' { Draws a solid triangular arrow that can point in any TScrollDirection }

 //Moved here to eliminate dependencies
 // c:\Projekte\CommonLib\Dependencies\code_that_depends_on_ext_lib.pas
 //procedure DrawCheck  (Canvas: TCanvas; Location : TPoint; Size: Integer; Shadow: Boolean = True);     deprecated 'Call directly VCLGhraphUtil instead.' { Draws checkmarks of any Size at Location with/out a shadow. }
 //procedure DrawChevron(Canvas: TCanvas; Direction: TScrollDirection; Location: TPoint; Size: Integer); deprecated 'Call directly VCLGhraphUtil instead.' { Draws arrows that look like ">" which can point in any TScrollDirection }
 //procedure DrawArrow  (Canvas: TCanvas; Direction: TScrollDirection; Location: TPoint; Size: Integer); deprecated 'Call directly VCLGhraphUtil instead.' { Draws a solid triangular arrow that can point in any TScrollDirection }

{-------------------------------------------------------------------------------------------------------------
   Themes
-------------------------------------------------------------------------------------------------------------}
 function  WindowsThemesEnabled: Boolean;
 function  VclStylesEnabled: Boolean;

 function  ThemeColorBkg: TColor;
 function  ThemeColorHilight: TColor;
 function  ThemeColorButtonFace: TColor;
 function  ThemeGetPanelElementColor(Elem: TElementColor): TColor;  { Use it like this: cl:= ThemeGetPanelElementColor; if cl= clNone then UseDefaultColor }

{-------------------------------------------------------------------------------------------------------------
   Utils
-------------------------------------------------------------------------------------------------------------}
 function  GetDeviceColorDepth: Integer;


IMPLEMENTATION

USES
   LightVcl.Graph.UtilGray, LightCore.Colors;






{--------------------------------------------------------------------------------------------------
   Shape Drawing Routines
--------------------------------------------------------------------------------------------------}
{ Draw a triangle (like a Play button) the that fits into the specified control }
procedure DrawTriangle(Canvas: TCanvas; Width, Height, BorderDistance: Integer);
VAR
   Vertices: array[0..2] of TPoint;     { You can do the same with less code using open array parameters. See LU RD's answer:  https://stackoverflow.com/questions/9999166/delphi-image-canvas-paint-an-area-triangle-rectangle-polygons }
begin
  vertices[0] := Point(BorderDistance, BorderDistance);
  vertices[2] := Point(Width - BorderDistance, Height DIV 2);
  vertices[1] := Point(BorderDistance, Height - BorderDistance);//ClientHeight = 32

  Canvas.Polygon(Vertices);
end;


procedure DrawPolygon(Canvas: TCanvas; Color: TColor; const Points: array of integer);
var
  arr: array of TPoint;
  i: Integer;
begin
  SetLength(arr, Length(Points) div 2);
  for i := 0 to High(arr) DO arr[i] := Point(Points[2*i], Points[2*i+1]);

  Canvas.Pen.Color := Color;
  Canvas.Polygon(arr);
end;


{ Draws a red border (3 pixels thick) around the specified control on its parent's canvas.
  The control must have a valid Parent. }
procedure DrawBorder(Control: TWinControl);
VAR
   r: TRect;
   i: Integer;
   aCanvas: TCanvas;
   ParentControl: TWinControl;
   DC: HDC;
begin
 Assert(Control <> NIL, 'DrawBorder: Control cannot be nil');
 ParentControl:= Control.Parent;
 Assert(ParentControl <> NIL, 'DrawBorder: Control.Parent cannot be nil');

 { Not GetWindowDC: Control.Left/Top count from the client area of the parent, not from its title bar and border.
   Not GetDC: forms and panels have WS_CLIPCHILDREN, so their DC does not paint over a child control, and the whole frame lies on the control.
   TSplitter.AllocateLineDC (Vcl.ExtCtrls) gets its DC in the same way }
 DC:= GetDCEx(ParentControl.Handle, 0, DCX_CACHE OR DCX_CLIPSIBLINGS);
 if DC = 0 then RaiseLastOSError;
 aCanvas:= NIL;
 TRY
  aCanvas:= TCanvas.Create; { This could be done also without creating a canvas. Just pass the canvas of a control (if you are "inside" the control) }
  aCanvas.Handle:= DC;
  r:= Rect(Control.Left, Control.Top, Control.Left+ Control.Width, Control.Top+ Control.Height);
  for i:= 1 to 3 do
    begin
     InflateRect(r, -1, -1);
     aCanvas.Brush.Color:= clRed;
     aCanvas.Brush.Style:= bsSolid;
     aCanvas.FrameRect(r);
    end;
 FINALLY
   FreeAndNil(aCanvas);
   ReleaseDC(ParentControl.Handle, DC);   { TCanvas does not own the DC we gave it }
 END;
end;



procedure DrawArrow(Canvas: TCanvas; Direction: TScrollDirection; Location: TPoint; Size: Integer);
begin
 VCL.GraphUtil.DrawArrow(Canvas, Direction, Location, Size);
end;


procedure DrawChevron(Canvas: TCanvas; Direction: TScrollDirection; Location: TPoint; Size: Integer);
begin
 VCL.GraphUtil.DrawChevron(Canvas, Direction, Location, Size);
end;


procedure DrawCheck(Canvas: TCanvas; Location: TPoint; Size: Integer; Shadow: Boolean = True);
begin
 VCL.GraphUtil.DrawCheck(Canvas, Location, Size, Shadow);
end;













{--------------------------------------------------------------------------------------------------
   ANTI-ALIASED LINE (Xiaolin Wu's algorithm)
   Draws a smooth, anti-aliased line by blending pixel colors based on coverage.
   Uses Canvas.Pixels[] which is slow - for performance-critical code, use ScanLine instead.
   FASTER METHOD HERE: http://stackoverflow.com/questions/3613130/simple-anti-aliasing-function-for-delphi-7
--------------------------------------------------------------------------------------------------}
procedure AntialisedLine(Canvas: TCanvas; CONST AX1, AY1, AX2, AY2: Real; Color: TColor);
VAR Swapped: boolean;

  { Save/restore the range-check state instead of blindly switching it back ON:
    the old unconditional $R+ directive here forced range checking on the REST of this unit even in Release builds where the project compiles with $R- }
  {$IFOPT R+}{$DEFINE UTIL_RANGECHECKS_ON}{$ENDIF}
  {$R-}
  procedure plot(const x, y, c: real);
  VAR resclr: TColor;
  begin
    if swapped
    then resclr := Canvas.Pixels[round(y), round(x)]
    else resclr := Canvas.Pixels[round(x), round(y)];
    resclr := RGB(round(GetRValue(resclr) * (1-c) + GetRValue(Color) * c),
                  round(GetGValue(resclr) * (1-c) + GetGValue(Color) * c),
                  round(GetBValue(resclr) * (1-c) + GetBValue(Color) * c));
    if swapped
    then Canvas.Pixels[round(y), round(x)] := resclr
    else Canvas.Pixels[round(x), round(y)] := resclr;
  end;
  {$IFDEF UTIL_RANGECHECKS_ON}{$R+}{$ENDIF}

  { The part of x above floor(x), always 0..1. Not System.Frac: that one is negative for a negative x (Frac(-0.25) = -0.25),
    so a line that enters the canvas from above or from the left got a wrong color in the first row or column }
  function fpart(const x: real): real; inline;
  begin
   fpart := x - floor(x);
  end;

  function rfrac(const x: real): real; inline;
  begin
   rfrac := 1 - fpart(x);
  end;

  procedure swap(var a, b: real);
  VAR tmp: real;
  begin
    tmp := a;
    a := b;
    b := tmp;
  end;

VAR
  x1, x2, y1, y2, dx, dy, gradient, xend, yend, xgap, xpxl1, ypxl1,
  xpxl2, ypxl2, intery: real;
  x: integer;

begin
  Color := ColorToRGB(Color);    { plot splits it into R, G, B }
  x1 := AX1;
  x2 := AX2;
  y1 := AY1;
  y2 := AY2;

  dx := x2 - x1;
  dy := y2 - y1;
  swapped := abs(dx) < abs(dy);

  if swapped then
   begin
    swap(x1, y1);
    swap(x2, y2);
    swap(dx, dy);
   end;

  if x2 < x1 then
   begin
    swap(x1, x2);
    swap(y1, y2);
   end;

  if Dx=0
  then gradient:= dy
  else gradient:= dy / dx;

  xend  := round(x1);
  yend  := y1 + gradient * (xend - x1);
  xgap  := rfrac(x1 + 0.5);
  xpxl1 := xend;
  ypxl1 := floor(yend);
  plot(xpxl1, ypxl1, rfrac(yend) * xgap);
  plot(xpxl1, ypxl1 + 1, fpart(yend) * xgap);
  intery := yend + gradient;

  xend  := round(x2);
  yend  := y2 + gradient * (xend - x2);
  xgap  := fpart(x2 + 0.5);
  xpxl2 := xend;
  ypxl2 := floor(yend);
  plot(xpxl2, ypxl2, rfrac(yend) * xgap);
  plot(xpxl2, ypxl2 + 1, fpart(yend) * xgap);

  for x := round(xpxl1) + 1 to round(xpxl2) - 1 do
   begin
    plot(x, floor(intery), rfrac(intery));
    plot(x, floor(intery) + 1, fpart(intery));
    intery:= intery + gradient;
   end;
end;




 










{--------------------------------------------------------------------------------------------------
                                    COLORS
--------------------------------------------------------------------------------------------------}
{see:
  VclGraphUtil.GetHighLightColor
  VclGraphUtil.GetShadowColor  }

{ Checks if two colors are similar within a given tolerance for each RGB channel.
  Handles system colors (clWindow, clBtnFace, etc.) by converting them to RGB first.
  ToDo: Use a better perceptual algorithm: https://en.wikipedia.org/wiki/Color_difference }
function SimilarColor(Color1, Color2: TColor; Tolerance: Integer): Boolean;
VAR
   R1, R2, G1, G2, B1, B2: Byte;
   c1, c2: TColor;
begin
 { Convert system colors to RGB values }
 c1:= ColorToRGB(Color1);
 c2:= ColorToRGB(Color2);

 R1:= Byte(c1);
 G1:= Byte(c1 shr  8);
 B1:= Byte(c1 shr 16);

 R2:= Byte(c2);
 G2:= Byte(c2 shr  8);
 B2:= Byte(c2 shr 16);

 { <= and not <. With the strict < the routine returned FALSE for EVERY pair when Tolerance is 0,
   because abs(0) < 0 is false - so a colour was not even similar to itself. Found 2026-09-04 by
   Test.LightVcl.Graph.Util.TestSimilarColor_ExactMatch, a test no project had ever run.
   Tolerance now means "a difference of at most this much is still similar", which is how its
   one caller reads it - GetBorderDominantColor (LightVcl.Graph.BkgColor.pas:732) groups border
   pixels into buckets of similar colour and its default Tolerance is 8. }
 Result:= (abs(R1-R2) <= Tolerance) AND (abs(G1-G2) <= Tolerance) AND (abs(B1-B2) <= Tolerance);
end;



function DarkenColor(aColor: TColor; Percent: Byte): TColor;                                       { Make a color more dark or light. Percent arata la cat la suta din luminozitate sa pun noua valoare. O= totally dark, 100= unchanged. See also:   http://www.delphi3000.com/articles/article_2310.asp?SK=   }
var R, G, B: Byte;
begin
  aColor:= ColorToRGB(aColor);                                                                     {  GetRValue which accepts cardinals. However, TColor is integer. So I need a conversion else I get e RangeCheckError one line below.       See this: http://stackoverflow.com/questions/9809687/windows-getrvalue-accepts-cardinals-but-tcolor-is-integer}
  R := GetRValue(aColor);
  G := GetGValue(aColor);
  B := GetBValue(aColor);
  R := Round(R* Percent/100);
  G := Round(G* Percent/100);
  B := Round(B* Percent/100);
  Result := RGB(R, G, B);
end;



function LightenColor(aColor: TColor; Percent: Byte): TColor;                                      { Make a color more dark or light. Percent arata la cat la suta din luminozitate sa pun noua valoare. O= totally light, 100= unchanged  }
var R, G, B: Byte;
begin
  aColor:= ColorToRGB(aColor);                                                                     {  GetRValue which accepts cardinals. However, TColor is integer. So I need a conversion else I get e RangeCheckError one line below.       See this: http://stackoverflow.com/questions/9809687/windows-getrvalue-accepts-cardinals-but-tcolor-is-integer}
  R := GetRValue(aColor);
  G := GetGValue(aColor);
  B := GetBValue(aColor);
  { One Round per channel. The old code rounded the two terms SEPARATELY - for a 255 channel both
    halves could round up (e.g. Percent=50: Round(127.5)+Round(127.5)=256), overflowing the Byte:
    ERangeError under $R+, channel wrapped to 0 (black) under $R-. The exact sum never exceeds 255. }
  R := Round((R*Percent + 255*(100-Percent)) / 100);
  G := Round((G*Percent + 255*(100-Percent)) / 100);
  B := Round((B*Percent + 255*(100-Percent)) / 100);
  Result := RGB(R, G, B);
end;




TYPE
  TRGBColor = packed record
      case Boolean of
        TRUE:  (Color: LongInt);
        FALSE: (r: Byte;
                g: Byte;
                b: Byte;
                a: Byte;);
  end;

{ Change brightness. Change is in 'value' not in 'percents'. }
function ChangeBrightness(aSource: TColor; Change: Integer): TColor;
VAR
   Source: TRGBColor;
begin
  Source.Color := ColorToRGB(aSource);

  Source.r := Min(Max(Source.r + Change, 0), 255);
  Source.g := Min(Max(Source.g + Change, 0), 255);
  Source.b := Min(Max(Source.b + Change, 0), 255);  // We use Min/Max to ensure RGB remains in the 0-255 range.

  Result   := Source.Color;
end;



{ Change Source color towards Destination. Change is in 'percents'. }
function ChangeColor(aSourceColor, aDestClr: TColor; Change: Integer): TColor;
VAR
    Source, Dest: TRGBColor;
begin
  Source.Color := ColorToRGB(aSourceColor);
  Dest.Color   := ColorToRGB(aDestClr);

  Source.b := Min(Max (Source.b - Round(Change * (Source.b - Dest.b) / 100), 0), 255);
  Source.g := Min(Max (Source.g - Round(Change * (Source.g - Dest.g) / 100), 0), 255);
  Source.r := Min(Max (Source.r - Round(Change * (Source.r - Dest.r) / 100), 0), 255);

  Result := Source.Color;
end;







function ColorToHtml(aColor: TColor): string;  { This is total equivalent with Vcl.GraphUtil.ColorToWebColorStr. But they use a different approach }
begin
  aColor := ColorToRGB(aColor) AND $FFFFFF;    { Exactly 6 hex digits, or the Copy positions below slice the wrong bytes. System colors (clBtnFace etc.) are negative; TBitmap.TransparentColor sets $02 in the top byte }
  Result := IntToHex(aColor, 6);
  Result := system.COPY(Result, 5, 2) + system.COPY(Result, 3, 2) + system.COPY(Result, 1, 2);     { The caler will have to add '#' in from of it to get a valid HTML color }
end;



{ Converts an HTML color string to TColor.
  Accepts both '#RRGGBB' and 'RRGGBB' formats (with or without leading #).
  Example: HtmlToColor('#D1D2D9') or HtmlToColor('D1D2D9')
  Note: This is equivalent to Vcl.GraphUtil.WebColorStrToColor }
function HtmlToColor(aColor: string): TColor;
VAR
   Offset: Integer;
begin
  { Handle optional leading # }
  if (Length(aColor) > 0) AND (aColor[1] = '#')
  then Offset:= 1
  else Offset:= 0;

  { Convert from RGB to BGR (TColor format) }
  Result:= StringToColor('$' +
    system.COPY(aColor, Offset + 5, 2) +   { Blue }
    system.COPY(aColor, Offset + 3, 2) +   { Green }
    system.COPY(aColor, Offset + 1, 2));   { Red }
end;



function ComplementaryColor(aColor: TColor) : TColor;
begin
 Result:= $FFFFFF XOR (ColorToRGB(aColor) AND $FFFFFF);
end;



{ Mixing two colors. Usage: NewColor:= BlendColors(Color1, Color2, blending level 0 to 100).
  A=0 returns Color2, A=100 returns Color1.    Source: http://rmklever.com/?cat=6
  Note: 'x div 255' replaces the original 'x shr 8'. Delphi SHR is a LOGICAL shift, so for v1 < v2
  the negative intermediate became a huge positive number: ERangeError under $R+ (this unit used to
  force $R+ from AntialisedLine onward), garbage-then-truncate under $R-. DIV is exact and also
  reaches the endpoints (the shr-256 approximation could never return pure Color1). }
function BlendColors(Color1, Color2: TColor; A: Byte): TColor;
var
  c1, c2: LongInt;
  r, g, b, v1, v2: byte;
begin
  A:= Round(2.55 * A);
  c1 := ColorToRGB(Color1);
  c2 := ColorToRGB(Color2);
  v1:= Byte(c1);
  v2:= Byte(c2);
  r:= v2 + A * (v1 - v2) div 255;
  v1:= Byte(c1 shr 8);
  v2:= Byte(c2 shr 8);
  g:= v2 + A * (v1 - v2) div 255;
  v1:= Byte(c1 shr 16);
  v2:= Byte(c2 shr 16);
  b:= v2 + A * (v1 - v2) div 255;
  Result := (b shl 16) + (g shl 8) + r;
end;



procedure SplitColor2RGB(aColor: TColor; OUT R,G,B: Byte);   { Or like this: http://www.delphi3000.com/articles/article_624.asp?SK=          }
begin                                                        //BackgndColor:= $0164FF; {BGR - Rosu maxim, fara Albastru - CAZ API}            FrmBX.WallpaperObj.BackgndColor:= $0002ff;     {RGB - Rosu maxim, fara Albastru;  i= 16737281 - CAZ DELPHI}
 aColor:= ColorToRGB(aColor);                                {  GetRValue which accepts cardinals. However, TColor is integer. So I need a conversion else I get e RangeCheckError one line below.       See this: http://stackoverflow.com/questions/9809687/windows-getrvalue-accepts-cardinals-but-tcolor-is-integer}
 R := GetRValue (aColor);                                    {red}
 G := GetGValue (aColor);                                    {green}
 B := GetBValue (aColor);                                    {blue}
end;

{ old code. give range check errors. need to disable range check?
procedure SplitColor2RGB_(aColor: TColor; VAR R,G,B: Byte);
VAR i: longint;
begin
  i:= ColorToRGB(culoare);
  R:=  i AND $0000FF;
  G:= (i shr 8) AND $0000FF;
  B:= (i shr 8) shr 8;
end; }



function RGB2Color(R,G,B: Integer): Cardinal;                                                { uses WinApi.Windows.RGB(R,G,B) }
begin
 Result:= WinApi.Windows.RGB(R,G,B);
end;


function Integer2Color(i: Integer): TColor;     { Tries to make a color from an integer. The color are 'lighted' in this order: BGR.   }
VAR R, G, B: Byte;
begin
 if i < 0 then i:= 0;

 if i > 65535
 then
  begin
   r:= (i div 65536) mod 256;
   g:= 255;
   b:= 255;
  end
 else

 if i > 255
 then
  begin
   r:= 0;
   g:= (i mod 65536) div 256;
   b:= 255;
  end
 else

  begin
   r:= 0;
   g:= 0;
   b:= i;
  end;

 Result:= WinApi.Windows.RGB(R,G,B);
end;




{ Replaces all pixels matching OldColor with NewColor (exact match).
  Converts bitmap to pf24bit if not already.
  Tester: c:\Projects\Testers\gr cGraphicsTester\Tester.dpr }
procedure ReplaceColor(BMP: TBitmap; OldColor, NewColor: TColor);
VAR
   x, y: Integer;
   R,G,B: Byte;
   R_,G_,B_: Byte;
   aPixel: PRGBTriple;
   RowStart: PRGBTriple;
begin
 Assert(BMP <> NIL, 'ReplaceColor: Bitmap cannot be nil');

 SplitColor2RGB(OldColor, R,  G,  B);     { Accepts system colors too }
 SplitColor2RGB(NewColor, R_, G_, B_);

 BMP.PixelFormat := pf24bit;
 for y := 0 to BMP.Height - 1 do
  begin
   RowStart := BMP.ScanLine[y];  { Get scanline once per row for efficiency }
   for x := 0 to BMP.Width - 1 do
    begin
      aPixel := RowStart;
      Inc(aPixel, x);
      if  (aPixel^.rgbtRed   = R)
      AND (aPixel^.rgbtGreen = G)
      AND (aPixel^.rgbtBlue  = B) then
       begin
        aPixel^.rgbtRed   := R_;
        aPixel^.rgbtGreen := G_;
        aPixel^.rgbtBlue  := B_;
       end;
    end;
  end;
end;


{ Replaces all pixels within tolerance of OldColor with NewColor.
  Each RGB channel has its own tolerance value: a difference of at most this much still matches (as in SimilarColor), so 0 = exact match.
  Converts bitmap to pf24bit if not already. }
procedure ReplaceColor(BMP: TBitmap; OldColor, NewColor: TColor; ToleranceR, ToleranceG, ToleranceB: Byte);
VAR
   x, y: Integer;
   R,G,B: Byte;
   R_,G_,B_: Byte;
   aPixel: PRGBTriple;
   RowStart: PRGBTriple;
begin
 Assert(BMP <> NIL, 'ReplaceColor: Bitmap cannot be nil');

 SplitColor2RGB(OldColor, R,  G,  B);     { Accepts system colors too }
 SplitColor2RGB(NewColor, R_, G_, B_);

 BMP.PixelFormat := pf24bit;
 for y := 0 to BMP.Height - 1 do
  begin
   RowStart := BMP.ScanLine[y];  { Get scanline once per row for efficiency }
   for x := 0 to BMP.Width - 1 do
    begin
      aPixel := RowStart;
      Inc(aPixel, x);
      if  (abs(aPixel^.rgbtRed  - R)<= ToleranceR)
      AND (abs(aPixel^.rgbtGreen- G)<= ToleranceG)
      AND (abs(aPixel^.rgbtBlue - B)<= ToleranceB) then
       begin
        aPixel^.rgbtRed   := R_;
        aPixel^.rgbtGreen := G_;
        aPixel^.rgbtBlue  := B_;
       end;
    end;
  end;
end;



{--------------------------------------------------------------------------------------------------
   AVERAGE COLOR
   If Fast is true, only odd lines are read (skipping even lines), making it ~2x faster.

   Note: This computes the arithmetic mean of pixel colors. It does NOT find the DOMINANT color!
   For large white images, we use UInt64 to avoid overflow (255 * 4M pixels would overflow Cardinal).
   Source: http://www.delphigroups.info/2/fd/205241.html
--------------------------------------------------------------------------------------------------}
//ToDo: make a function that determines the average color using only the margins of the image, not also the center.
function GetAverageColor(Bmp: TBitmap; Fast: Boolean): TColor;
VAR
   X, Y: Integer;
   PixelCount: Cardinal;
   RowCount: Integer;
   r,g,b: uint64;
   Row: PRGB24Array;
begin
 r:= 0;
 g:= 0;
 b:= 0;
 Assert(Bmp <> NIL, 'GetAverageColor: Bitmap cannot be nil');
 Assert(Bmp.PixelFormat = pf24bit, 'GetAverageColor: Bitmap must be pf24bit');

 { Handle empty bitmap }
 if (Bmp.Width = 0) OR (Bmp.Height = 0)
 then EXIT(0);

 RowCount:= 0;
 for y := 0 to bmp.Height-1 do
  begin
   if Fast AND (y mod 2 = 0) AND (bmp.Height > 1) then Continue;  { Skip even rows when Fast mode. A bitmap of one row has only an even row: skip nothing, or the average is black }
   Inc(RowCount);
   row := bmp.ScanLine[y];
   for x := 0 to bmp.Width -1 do
    begin
     r := r + row[x].R;
     g := g + row[x].G;
     b := b + row[x].B;
    end;
  end;

 { Calculate actual pixel count based on rows processed }
 PixelCount := Cardinal(RowCount) * Cardinal(bmp.Width);
 if PixelCount = 0
 then EXIT(0);

 r := r div PixelCount;
 g := g div PixelCount;
 b := b div PixelCount;
 Result:= WinApi.Windows.RGB(r,g,b);
end;


{=====================================================================================================================
   TO BE DELETED - DUPLICATE
   This is a copy of LightVcl.Graph.UtilGray.GetAverageColorPf8. Call that one directly.
   The body in UtilGray stays: it rounds the mean to the nearest value, so (1+1+1+0)/4 gives 1, where a truncating mean gives 0.
=====================================================================================================================}
function GetAverageColorPf8(Bmp: TBitmap): Byte;
begin
 Result:= LightVcl.Graph.UtilGray.GetAverageColorPf8(Bmp);
end;



{$IFDEF CPUx86}
{ Optimized x86 assembly version of GetAverageColor.
  Processes 4 pixels per loop iteration for better performance.
  WARNING: This function has limited testing - use GetAverageColor for production.
  Source: http://www.delphigroups.info/2/fd/205241.html }
function GetAverageColor_asm(Bmp: TBitmap): TColor;
var
  Y, W: Integer;
  P: PRGBTriple;
  r, g, b: Integer;
  PixelCount: Integer;
begin
 Assert(Bmp <> NIL, 'GetAverageColor_asm: Bitmap cannot be nil');
 bmp.pixelformat := pf24bit;

 { Handle empty bitmap }
 if (Bmp.Width = 0) OR (Bmp.Height = 0)
 then EXIT(0);

 r := 0;
 g := 0;
 b := 0;
 W := Bmp.Width;
 for y := 0 to Bmp.Height-1 do
  begin
   P := Bmp.ScanLine[y];
   asm
     mov     ecx, W
     and     ecx, ecx
     jz      @end
     push    ebx
     push    esi
     push    edi

     mov     edi, ecx

     mov     ebx, b
     mov     ecx, g
     mov     edx, r

     mov     esi, P

   @Next:
     movzx   eax, BYTE PTR [esi]
     add     ebx, eax
     movzx   eax, BYTE PTR [esi]+1
     add     ecx, eax
     movzx   eax, BYTE PTR [esi]+2
     add     edx, eax

     dec     edi
     jz      @finis

     movzx   eax, BYTE PTR [esi]+3
     add     ebx, eax
     movzx   eax, BYTE PTR [esi]+4
     add     ecx, eax
     movzx   eax, BYTE PTR [esi]+5
     add     edx, eax

     dec     edi
     jz      @finis

     movzx   eax, BYTE PTR [esi]+6
     add     ebx, eax
     movzx   eax, BYTE PTR [esi]+7
     add     ecx, eax
     movzx   eax, BYTE PTR [esi]+8
     add     edx, eax

     dec     edi
     jz      @finis

     movzx   eax, BYTE PTR [esi]+9
     add     ebx, eax
     movzx   eax, BYTE PTR [esi]+10
     add     ecx, eax
     movzx   eax, BYTE PTR [esi]+11
     add     edx, eax

     add     esi, TYPE TRGBTriple * 4
     dec     edi
     jnz     @Next

   @finis:
     mov     b, ebx
     mov     g, ecx
     mov     r, edx

     pop     edi
     pop     esi
     pop     ebx
   @end:
  end;
 end;

 { Calculate the average and return the result }
 PixelCount:= Bmp.Height * Bmp.Width;
 r := r div PixelCount;
 g := g div PixelCount;
 b := b div PixelCount;
 Result:= WinApi.Windows.RGB(r, g, b);
end;
{$ENDIF}





{ Mix the R, G and B channels of two colors separately.
  BlendPower: 0 = fully BG, 255 = fully FG.
  Source: http://rmklever.com
  Single implementation for all platforms. The former x86 variant (LightCore.Math.MixBytes asm) and
  this one both used the shr-8 approximation, which never reached the FG endpoint (255 gave 254) and,
  because Delphi SHR is a logical shift, blew up on negative intermediates under $R+. DIV 255 is exact. }
function MixColors(FG, BG: TColor; BlendPower: Byte): TColor;
VAR
  c1, c2: LongInt;
  r, g, b, v1, v2: byte;
begin
  c1 := ColorToRGB(FG);
  c2 := ColorToRGB(BG);
  v1 := Byte(c1);
  v2 := Byte(c2);
  r  := v2 + BlendPower * (v1 - v2) div 255;
  v1 := Byte(c1 shr 8);
  v2 := Byte(c2 shr 8);
  g  := v2 + BlendPower * (v1 - v2) div 255;
  v1 := Byte(c1 shr 16);
  v2 := Byte(c2 shr 16);
  b  := v2 + BlendPower * (v1 - v2) div 255;
  Result := (b shl 16) + (g shl 8) + r;
end;




{$IF Defined(CPUX86)}
{ http://stackoverflow.com/questions/10126198/how-to-optimize-this-delphi-function-with-sse2 }
function CombinePixels(Pixels: PByte; Weights: PInteger; Size: Cardinal): Integer;
//x86, register calling convention - three parameters in EAX, EDX, ECX
const
  Precision: Single = 1.0;
  MaxByte: Single = 255.0;
asm
  pxor XMM6, XMM6           // zero const
  pxor XMM4, XMM4           // zero accum

  test ecx, ecx             // Size = 0: LOOP would decrement ECX past zero and run 2^32 times (access violation)
  jz @@done

@@cycle:
  movd XMM1, [eax]          // load color data
  movss XMM3, [edx]         // load weight

  punpcklbw XMM1, XMM6      // bytes to words
  shufps XMM3, XMM3, 0      // 4 x weight
  punpcklwd XMM1, XMM6      // words to ints
  cvtdq2ps XMM2, XMM3       // ints to singles
  cvtdq2ps XMM0, XMM1       // ints to singles

  mulps XMM0, XMM2          // data * weight
  addps XMM4, XMM0          // accum  = accum + data * weight

  add eax, 4                // inc pointers
  add edx, 4
  loop @@cycle

@@done:
  movss XMM5, Precision
  shufps XMM5, XMM5, 0      // 4 x precision constant

  divps XMM4, XMM5          // accum/precision

  movss XMM5, MaxByte
  shufps XMM5, XMM5, 0
  minps XMM4, XMM5          // limit to 255 before cvtps2dq, which turns a value over MaxInt into a negative number (packed as 0)

  cvtps2dq XMM2, XMM4       // rounding singles to ints
  packssdw XMM2, XMM2       // ints to ShortInts
  packuswb XMM2, XMM2       // ShortInts to bytes

  movd eax, XMM2            // result
end;
{$ELSE}
{ Win64 twin of the SSE2 routine above. Same contract: for each of the 4 byte channels accumulate
  Sum(channel[i] * Weights[i]) over Size pixels, round, clamp to a byte, pack the 4 bytes into the
  Integer result. Size = 0 gives 0.
  One deliberate difference from the x86 version: the asm divides the accumulator by Precision = 1.0,
  which is arithmetically a no-op. Dropped. }
function CombinePixels(Pixels: PByte; Weights: PInteger; Size: Cardinal): Integer;
VAR
  Accum: array[0..3] of Single;
  Bytes: array[0..3] of Byte;
  Pixel: PByte;
  Weight: PInteger;
  W, Product: Single;
  i: Cardinal;
  c: Integer;
begin
 for c:= 0 to 3 DO Accum[c]:= 0;

 Pixel := Pixels;
 Weight:= Weights;
 for i:= 1 to Size DO
  begin
   W:= Weight^;                                                                                    { Widen to float BEFORE multiplying, exactly as the asm's cvtdq2ps does. Multiplying Byte*Integer first would differ from the asm on large weights, and would raise EIntOverflow under integer-overflow checking, which the Debug configs enable. }
   for c:= 0 to 3 DO
    begin
     Product := Pixel[c] * W;                                                                      { PByte has POINTERMATH on, so Pixel[c] indexes the 4 channel bytes }
     Accum[c]:= Accum[c] + Product;                                                                { Two statements: the product is rounded to Single before the addition, as mulps + addps do }
    end;
   Inc(Pixel, 4);
   Inc(Weight);
  end;

 { Limit BEFORE rounding, as the asm does (minps): Round of a value over MaxInt does not fit in an Integer }
 for c:= 0 to 3 DO
   if Accum[c] >= 255
   then Bytes[c]:= 255
   else
     if Accum[c] <= 0
     then Bytes[c]:= 0
     else Bytes[c]:= Round(Accum[c]);                                                              { Round is round-half-to-even, matching SSE cvtps2dq's default rounding mode }

 Result:= PInteger(@Bytes)^;
end;
{$ENDIF}







{--------------------------------------------------------------------------------------------------
   THEMES / SKINS
--------------------------------------------------------------------------------------------------}
function WindowsThemesEnabled: Boolean;
begin
 Result:= Vcl.Themes.TStyleManager.Enabled;    // Returns true  when no skin is loaded
 //Result:= TStyleManager.IsCustomStyleActive; // Returns false when no skin ('Windows') is loaded and true when a skin ('Aqua graphite') is loaded
 //Result:= TStyleManager.ActiveStyle.Enabled; // Returns true  when no skin is loaded
end;


function VclStylesEnabled: Boolean;
begin
 Result:= TStyleManager.IsCustomStyleActive;         // Returns false when no skin ('Windows') is loaded and true when a skin ('Aqua graphite') is loaded
end;


function ThemeColorBkg: TColor;
begin
 Result:= TStyleManager.ActiveStyle.GetSystemColor(clBackground);
end;


function ThemeColorHilight: TColor;
begin
 Result:= TStyleManager.ActiveStyle.GetSystemColor(clHighlight);
end;


function ThemeColorButtonFace: TColor;    { Works also with TPanel }
begin
 Result:= TStyleManager.ActiveStyle.GetSystemColor(clBtnFace);
end;


{ Get misc colors used to paint a TPanel (but can be used as template for other controls also!)
  Use it like this: cl:= ThemeGetPanelElementColor(ecFillColor); if cl= clNone then UseDefaultColor  }
function ThemeGetPanelElementColor(Elem: TElementColor): TColor;
VAR
  LStyle: TCustomStyleServices;
  LDetails: TThemedElementDetails;
begin
  Result:= clNone;                                                    //No themes: the caller uses its default color
  LStyle := StyleServices;
  if LStyle.Enabled
  then
    begin
      LDetails := LStyle.GetElementDetails(tpPanelBackground);        //Example tpPanelBevel  tpPanelBackground
      if NOT LStyle.GetElementColor(LDetails, Elem, Result)           //Example: ecFillColor ecBorderColor ecEdgeDkShadowColor
      then Result:= clNone;                                           //The style does not define this color
    end
end;



{--------------------------------------------------------------------------------------------------
   UTILS
--------------------------------------------------------------------------------------------------}
function GetDeviceColorDepth: Integer;
VAR dc: THandle;
begin
 dc:= GetDC( 0 );
 TRY
   Result := GetDeviceCaps( dc, BITSPIXEL ) * GetDeviceCaps( dc, PLANES );
 FINALLY
   ReleaseDC( 0, dc );
 END;
end;





end.
