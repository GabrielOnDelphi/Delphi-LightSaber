UNIT LightVcl.Graph.Alpha;

{=============================================================================================================
   Gabriel Moraru
   2026.01.30
--------------------------------------------------------------------------------------------------------------
   Alpha Blend

   Alpha blending functions for combining bitmaps with transparency effects.

   Key functions:
     - AlphaBlendBitmaps: Blend SmallBitmap onto MainBitmap with adjustable opacity (0-100%)
     - TransparencyBlend: Overlay SmallBitmap onto MainBitmap using a specific color as transparent
     - GetTransparentBitmapFromImagelist: Extract bitmap from TImageList preserving alpha channel

   Notes:
     - Most functions require pf24bit pixel format for scanline-based operations
     - Windows bitmaps store pixels in BGR order (Blue, Green, Red), not RGB

   See also:
     - Vcl.GraphUtil.DrawTransparentBitmap for WinAPI-based alpha blending
     - TImageList transparency: https://stackoverflow.com/questions/7050683
---------------------------------------------------------------------------------------------------}

INTERFACE

USES
   Winapi.CommCtrl, Winapi.Windows, System.SysUtils, Vcl.Graphics, Vcl.GraphUtil, Vcl.Controls, Vcl.ImgList;

 { Transparency }
 procedure AlphaBlendBitmaps (Source: TBitmap; Destination: TCanvas; DestRect: TRect; Opacity: Byte);   overload;
 procedure AlphaBlendBitmaps (MainBitmap, SmallBitmap: TBitmap; CONST Transparency, x, y: Integer);     overload;              { Transparency for SmallBitmap is between 0% and 100%. The SmallBitmap image MUST be smaller than MainBitmap. XY are the coordinates where the small image will be blend in the main image }

 function  TransparencyBlend (MainBitmap, SmallBitmap: TBitmap; CONST TransparentColor: TColor; CONST x, y: Integer): TBitmap; { Mix two images. Pixels of 'TransparentColor' color in the SmallBitmap are 100% transparent. The SmallBitmap image MUST be smaller than MainBitmap. XY are the coordinates where the small image will be blend in the main image }

 { From Vcl.GraphUtil }
 procedure DrawTransparentBitmap(Source: TBitmap; Destination: TCanvas; DestRect: TRect; Opacity: Byte);                    overload; deprecated 'Call Vcl.GraphUtil.DrawTransparentBitmap directly!';
 procedure DrawTransparentBitmap(Source: TBitmap; SourceRect: TRect; Destination: TCanvas; DestRect: TRect; Opacity: Byte); overload; deprecated 'Call Vcl.GraphUtil.DrawTransparentBitmap directly!';

 procedure GetTransparentBitmapFromImagelist(ImageList: TImageList; Index:integer; Bitmap: TBitmap);

IMPLEMENTATION

USES
   LightVcl.Graph.Bitmap, LightVcl.Graph.Util;




 





{-------------------------------------------------------------------------------------------------------------
   ALPHA BLEND
-------------------------------------------------------------------------------------------------------------}

procedure DrawTransparentBitmap(Source: TBitmap; Destination: TCanvas; DestRect: TRect; Opacity: Byte);
begin
 // Placeholder. Call Vcl.GraphUtil.DrawTransparentBitmap directly!
 Vcl.GraphUtil.DrawTransparentBitmap(Source,Destination,DestRect,Opacity);
end;


procedure DrawTransparentBitmap(Source: TBitmap; SourceRect: TRect; Destination: TCanvas; DestRect: TRect; Opacity: Byte);
begin
 // Placeholder. Call Vcl.GraphUtil.DrawTransparentBitmap directly!
 Vcl.GraphUtil.DrawTransparentBitmap(Source,SourceRect,Destination,DestRect,Opacity);
end;



{ This is WinApi based }
procedure AlphaBlendBitmaps(Source: TBitmap; Destination: TCanvas; DestRect: TRect; Opacity: Byte);
begin
  if Source = NIL
  then raise Exception.Create('AlphaBlendBitmaps: Source parameter cannot be nil');

  if Destination = NIL
  then raise Exception.Create('AlphaBlendBitmaps: Destination parameter cannot be nil');

  Vcl.GraphUtil.DrawTransparentBitmap(Source, Destination, DestRect, Opacity);
end;


{ Pure Pascal alpha blending (no WinAPI).

  Parameters:
    MainBitmap   - Modified in place
    Transparency - Opacity of MainBitmap: 0% = SmallBitmap fully visible, 100% = MainBitmap fully visible

  Constraints:
    - Both bitmaps must be pf24bit (or MainBitmap will be converted)
    - SmallBitmap should fit within MainBitmap bounds at position (x, y)
    - x, y must be non-negative

  You can shift the x coordinate for R and G pixels to obtain stereoscopic images }
procedure AlphaBlendBitmaps(MainBitmap, SmallBitmap: TBitmap; CONST Transparency, x, y: Integer);
VAR
   Col, DestCol: Integer;
   BlendRatio, BlendRatioMin, Row: Integer;
   ScanLine1, ScanLine2: PRGB24Array;
   MaxCol: Integer;
begin
 if MainBitmap = NIL
 then raise Exception.Create('AlphaBlendBitmaps: MainBitmap parameter cannot be nil');

 if SmallBitmap = NIL
 then raise Exception.Create('AlphaBlendBitmaps: SmallBitmap parameter cannot be nil');

 if SmallBitmap.PixelFormat <> pf24bit
 then raise Exception.Create('AlphaBlendBitmaps: SmallBitmap must be pf24bit');

 if (x < 0) OR (y < 0)
 then raise Exception.Create('AlphaBlendBitmaps: x and y must be non-negative');

 MainBitmap.PixelFormat:= pf24bit;

 { Blend ratio: 256-based fixed point for fast integer math }
 BlendRatio    := Round((Transparency / 100) * 256);
 BlendRatioMin := 256 - BlendRatio;

 { Calculate max column to prevent writing beyond MainBitmap width }
 MaxCol:= MainBitmap.Width - x;
 if MaxCol > SmallBitmap.Width
 then MaxCol:= SmallBitmap.Width;

 { Mix scanlines }
 for Row:= y to MainBitmap.Height-1 DO
  begin
   if Row >= SmallBitmap.Height + y
   then Break;  { No more rows to blend }

   ScanLine1:= MainBitmap.Scanline[Row];
   ScanLine2:= SmallBitmap.Scanline[Row-y];

   for Col:= 0 to MaxCol-1 DO
    begin
     DestCol:= Col + x;
     ScanLine1[DestCol].R:= (BlendRatio * Scanline1[DestCol].R + BlendRatioMin * Scanline2[Col].R) SHR 8;
     ScanLine1[DestCol].G:= (BlendRatio * Scanline1[DestCol].G + BlendRatioMin * Scanline2[Col].G) SHR 8;
     ScanLine1[DestCol].B:= (BlendRatio * Scanline1[DestCol].B + BlendRatioMin * Scanline2[Col].B) SHR 8;
    end;
  end;
end;



{ Color-key transparency blend (similar to "green screen" effect).

  Returns a new bitmap containing the blended result. The caller must free it.

  Constraints:
    - Both bitmaps must be pf24bit
    - x, y must be non-negative

  Also see: How to paint on a Canvas with Transparency?
  http://stackoverflow.com/questions/10342603/how-to-paint-on-a-canvas-with-transparency-and-opacity }
function TransparencyBlend(MainBitmap, SmallBitmap: TBitmap; CONST TransparentColor: TColor; CONST x, y: Integer): TBitmap;
VAR
   Row, Col, DestCol, MaxWidth, MaxHeight, MaxCol: Integer;
   ScanLine2, OutLine: PRGB24Array;
   PixelColor, KeyColor: TColor;
begin
 if MainBitmap = NIL
 then raise Exception.Create('TransparencyBlend: MainBitmap parameter cannot be nil');

 if SmallBitmap = NIL
 then raise Exception.Create('TransparencyBlend: SmallBitmap parameter cannot be nil');

 if MainBitmap.PixelFormat <> pf24bit
 then raise Exception.Create('TransparencyBlend: MainBitmap must be pf24bit');

 if SmallBitmap.PixelFormat <> pf24bit
 then raise Exception.Create('TransparencyBlend: SmallBitmap must be pf24bit');

 if (x < 0) OR (y < 0)
 then raise Exception.Create('TransparencyBlend: x and y must be non-negative');

 { A pixel is a plain $00BBGGRR. A system color (clBtnFace) is negative, and TBitmap.TransparentColor returns its color with $02 in the top byte }
 if (TransparentColor = clNone) OR (TransparentColor = clDefault)
 then KeyColor:= clNone   { These two are not colors (cut to 24 bits they become white and black). No pixel can have the value clNone, so nothing is transparent }
 else KeyColor:= ColorToRGB(TransparentColor) AND $FFFFFF;

 MaxWidth := MainBitmap.Width;
 MaxHeight:= MainBitmap.Height;

 { Create output image as copy of MainBitmap }
 Result:= CreateBitmap(MaxWidth, MaxHeight, pf24bit);
 TRY
   Result.Assign(MainBitmap);

   { Calculate max column to prevent writing beyond output width }
   MaxCol:= MaxWidth - x;
   if MaxCol > SmallBitmap.Width
   then MaxCol:= SmallBitmap.Width;

   { Overlay non-transparent pixels }
   for Row:= y to MaxHeight-1 DO
    begin
     if Row >= SmallBitmap.Height + y
     then Break;  { No more rows to process }

     OutLine  := Result.ScanLine[Row];
     ScanLine2:= SmallBitmap.Scanline[Row-y];

     for Col:= 0 to MaxCol-1 DO
      begin
       { Build TColor from BGR scanline data - note: RGB() expects R,G,B order }
       PixelColor:= RGB(Scanline2[Col].R, Scanline2[Col].G, Scanline2[Col].B);

       if PixelColor <> KeyColor then
        begin
         DestCol:= Col + x;
         OutLine[DestCol]:= Scanline2[Col];
        end;
      end;
    end;
 EXCEPT
   FreeAndNil(Result);   { We only free the result in case of failure }
   RAISE;
 END;
end;





{ TImageList.GetBitmap fails to preserve the transparency, so we need our own utility }
{ The memory of each scanline is cleared separately, to avoid overwriting unintended parts of the bitmap. }
procedure GetTransparentBitmapFromImagelist(ImageList: TImageList; Index: Integer; Bitmap: TBitmap);
var
  i: Integer;
  ScanLinePtr: PByteArray;
begin
  if ImageList = NIL
  then raise Exception.Create('GetTransparentBitmapFromImagelist: ImageList parameter cannot be nil');

  if Bitmap = NIL
  then raise Exception.Create('GetTransparentBitmapFromImagelist: Bitmap parameter cannot be nil');

  if (Index < 0) OR (Index >= ImageList.Count)
  then raise Exception.Create('GetTransparentBitmapFromImagelist: Index out of range');

  { Set bitmap size and format }
  Bitmap.SetSize(ImageList.Width, ImageList.Height);
  Bitmap.PixelFormat := pf32bit;

  if ImageList.ColorDepth = cd32Bit
  then
    begin
      Bitmap.Transparent := False;
      Bitmap.AlphaFormat := afDefined;
    end
  else
    Bitmap.Transparent := True;

  // Clear the bitmap to fully transparent (0 alpha)
  for i := 0 to Bitmap.Height - 1 do
  begin
    ScanLinePtr := Bitmap.ScanLine[i];
    FillChar(ScanLinePtr^, Bitmap.Width * 4, 0);  // 4 bytes per pixel (BGRA)
  end;

  ImageList_Draw(ImageList.Handle, Index, Bitmap.Canvas.Handle, 0, 0, ILD_TRANSPARENT);
end;


end.


