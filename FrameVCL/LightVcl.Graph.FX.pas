UNIT LightVcl.Graph.FX;

{=============================================================================================================
   2026.06.10
   www.GabrielMoraru.com
   Github.com/GabrielOnDelphi/Delphi-LightSaber/blob/main/System/Copyright.txt
--------------------------------------------------------------------------------------------------------------
  Graphic effects:
    * Crop image
    * Tile image
    * Flip/Mirror image

  Record types for tile and enhance parameters with stream serialization.

  External dependencies:
    * LightCore.StreamBuff
    * LightVcl.Graph.Bitmap
---------------------------------------------------------------------------------------------------}

INTERFACE

USES
   Winapi.Windows, System.SysUtils, Vcl.Graphics, LightCore.StreamBuff;

TYPE
  RTileType = record
    Horizon : Boolean;
    Vertical: Boolean;
    OneRow  : Boolean;
  end;

  PTileParams= ^RTileParams;          { Parameters for the 'Tile' routine }
  RTileParams = record
    TileType      : RTileType;
    TileAuto      : Boolean;          { False = No tile, True = Auto Tile (small images will be tiled. If wallpaper's height at least 40% of desktop's height, then 'Perfect Tile' effect will be applied (see the manual for details)). }
    TileThreshold : Integer; {%}      { Any image with an area higher or equal with desktop's size is considered 'normal'. Any image with area between 99% and this value is considered 'small' and it will be stretched to fill the desktop. Any image below this value is considered 'tiny' (to small to be stretched). }
    BlurBackdrop  : Boolean;          { Center image on a blurred enlarged copy of itself (like YouTube vertical video background) }
    procedure Reset;
    procedure WriteToStream (Stream: TLightStream);
    procedure ReadFromStream(Stream: TLightStream);
  end;

 PEnhanceParams = ^REnhanceParams;    { Parameters for the 'Enhance' routine }
 REnhanceParams= record
    Smooth     : Boolean;
    Darkness   : ShortInt;            {-128..127}
    Brightness : Smallint;            {-32768..32767}
    Contrast   : Smallint;
    Saturation : Smallint;
    procedure Reset;
    procedure WriteToStream (Stream: TLightStream);
    procedure ReadFromStream(Stream: TLightStream);
   end;

 { Crop }
 procedure CropBitmap        (BMP: TBitmap; X, Y, W, H: Integer);       overload;                 { XYWH are crop coordinates }
 procedure CropBitmap        (BMP: TBitmap; W, H: Integer);             overload;                 { The image is centered before crop (crop edges in equal proportions) }
 procedure CropBitmap        (BMP: TBitmap; CONST MasterBMP: TBitmap);  overload;                 { Crop the 'BMP' to fit into the MasterBMP }

 { Tile }
 function  TileBitmap        (BMP: TBitmap; CONST OutWidth, OutHeight: Integer): TBitmap;
 procedure TileBitmapMirror  (BMP: TBitmap; CONST OutWidth, OutHeight: Integer; TileType: RTileType); { Use a mirror effect for every odd image }

 { Mirror }
 procedure FlipDown          (Bmp: TBitmap);       { 16ms }
 procedure FlipRight         (Bmp: TBitmap);       { 18ms }

 

IMPLEMENTATION

USES
   LightVcl.Graph.Bitmap, LightVcl.Graph.Util;




{---------------------------------------------------------------------------------------------------
   CROP
---------------------------------------------------------------------------------------------------}

procedure CropBitmap(BMP: TBitmap; X, Y, W, H: Integer);                                        { XYWH are crop coordinates }
begin
 Assert(BMP <> NIL, 'CropBitmap: BMP is nil');
 Assert(W > 0, 'CropBitmap: W must be > 0');
 Assert(H > 0, 'CropBitmap: H must be > 0');
 Assert(X >= 0, 'CropBitmap: X must be >= 0');
 Assert(Y >= 0, 'CropBitmap: Y must be >= 0');

 if BMP.Width < W
 then W:= BMP.Width;
 if BMP.Height < H
 then H:= BMP.Height;

 BitBlt(BMP.Canvas.Handle, 0, 0, W, H, BMP.Canvas.Handle, X, Y, SRCCOPY);
 BMP.Width := W;
 BMP.Height:= H;
end;



{ The image is centered before crop (crop edges in equal proportions) }
procedure CropBitmap(BMP: TBitmap; W, H: Integer);
VAR HalfX, HalfY: Integer;
begin
 Assert(BMP <> NIL, 'CropBitmap: BMP is nil');
 Assert(W > 0, 'CropBitmap: W must be > 0');
 Assert(H > 0, 'CropBitmap: H must be > 0');

 HalfX:= (BMP.Width  - W) DIV 2;
 HalfY:= (BMP.Height - H) DIV 2;

 if HalfX < 0
 then HalfX:= 0;
 if HalfY < 0
 then HalfY:= 0;

 CropBitmap(BMP, HalfX, HalfY, W, H);
end;



{ Crop the 'BMP' to fit into the MasterBMP dimensions. Centers the image before cropping. }
procedure CropBitmap(BMP: TBitmap; CONST MasterBMP: TBitmap);
VAR HalfX, HalfY: Integer;
begin
 Assert(BMP <> NIL, 'CropBitmap: BMP is nil');
 Assert(MasterBMP <> NIL, 'CropBitmap: MasterBMP is nil');
 Assert(MasterBMP.Width > 0, 'CropBitmap: MasterBMP.Width must be > 0');
 Assert(MasterBMP.Height > 0, 'CropBitmap: MasterBMP.Height must be > 0');

 HalfX:= (BMP.Width  - MasterBMP.Width)  DIV 2;
 HalfY:= (BMP.Height - MasterBMP.Height) DIV 2;

 if HalfX < 0
 then HalfX:= 0;
 if HalfY < 0
 then HalfY:= 0;

 CropBitmap(BMP, HalfX, HalfY, MasterBMP.Width, MasterBMP.Height);
end;








{---------------------------------------------------------------------------------------------------
   TILE
---------------------------------------------------------------------------------------------------}
{ Tiles the source BMP to fill the specified output dimensions.
  Returns a NEW bitmap that caller must free. }
function TileBitmap(BMP: TBitmap; CONST OutWidth, OutHeight: Integer): TBitmap;
VAR
   TileX, TileY: Integer;
begin
 Assert(BMP <> NIL, 'TileBitmap: BMP is nil');
 Assert(BMP.Width > 0, 'TileBitmap: BMP.Width must be > 0');
 Assert(BMP.Height > 0, 'TileBitmap: BMP.Height must be > 0');
 Assert(OutWidth > 0, 'TileBitmap: OutWidth must be > 0');
 Assert(OutHeight > 0, 'TileBitmap: OutHeight must be > 0');

 { Create bitmap and set its size }
 Result:= CreateBitmap(OutWidth, OutHeight);
 Assert(Result <> NIL, 'TileBitmap: Failed to create output bitmap');

 TRY
   for TileX:= 0 TO (OutWidth div BMP.Width) do
     for TileY:= 0 TO (OutHeight div BMP.Height) do
       Result.Canvas.Draw(TileX * BMP.Width, TileY * BMP.Height, BMP);
 EXCEPT
   FreeAndNil(Result);
   RAISE;
 END;
end;



{ Tiles the source BMP with optional mirror effect for seamless patterns.
  Use TileType to control horizontal, vertical, or both mirror directions.
  Modifies BMP in-place with the tiled result. }
procedure TileBitmapMirror(BMP: TBitmap; CONST OutWidth, OutHeight: Integer; TileType: RTileType);
VAR
   w, h, iCol, iRow: Integer;
   OutputBMP, MirrorBMP, MirrorDownBMP, DoubleMirror: TBitmap;

   procedure StitchBitmap(CurrBitmap: TBitmap);
   begin
     OutputBMP.Canvas.Draw(iCol * w, iRow * h, CurrBitmap);
   end;

begin
 Assert(BMP <> NIL, 'TileBitmapMirror: BMP is nil');
 Assert(BMP.Width > 0, 'TileBitmapMirror: BMP.Width must be > 0');
 Assert(BMP.Height > 0, 'TileBitmapMirror: BMP.Height must be > 0');
 Assert(OutWidth > 0, 'TileBitmapMirror: OutWidth must be > 0');
 Assert(OutHeight > 0, 'TileBitmapMirror: OutHeight must be > 0');

 MirrorBMP    := NIL;
 MirrorDownBMP:= NIL;
 DoubleMirror := NIL;

 OutputBMP:= CreateBitmap(OutWidth, OutHeight);
 Assert(OutputBMP <> NIL, 'TileBitmapMirror: Failed to create output bitmap');
 TRY
  w:= BMP.Width;
  h:= BMP.Height;

  { Flip image horizontally }
  if TileType.Horizon then
   begin
    MirrorBMP:= TBitmap.Create;
    MirrorBMP.Assign(BMP);               { Make a copy of input image }
    FlipRight (MirrorBMP);
   end;

  { Flip image vertically (head down) }
  if TileType.Vertical then
   begin
    MirrorDownBMP:= TBitmap.Create;
    MirrorDownBMP.Assign(BMP);
    FlipDown (MirrorDownBMP);
   end;

  { Flip image vertically and horizontally }
  if TileType.Vertical
  AND TileType.Horizon then
   begin
    DoubleMirror:= TBitmap.Create;
    DoubleMirror.Assign(BMP);
    FlipDown  (DoubleMirror);
    FlipRight (DoubleMirror);
   end;


 if TileType.OneRow
 then
  { Flip only horizontally }
  for iCol:= 0 TO (OutWidth div w) DO
     if (iCol mod 2 = 0)                                                        { Even columns }
     then OutputBMP.Canvas.Draw (iCol* w, (OutHeight - h) DIV 2, BMP)
     else
        if TileType.Horizon
        then OutputBMP.Canvas.Draw (iCol* w, (OutHeight - h) DIV 2, MirrorBMP)  { Apply mirrored BMP }
        else OutputBMP.Canvas.Draw (iCol* w, (OutHeight - h) DIV 2, BMP)        { Apply normal BMP }

 else
  { Flip horizontally & also vertically }
  for iRow:= 0 TO (OutHeight div h) DO
   for iCol:= 0 TO (OutWidth div w) DO
      if (iRow mod 2 = 0)                                                       { Even rows }
      then
          if (iCol mod 2 = 0)                                                   { Even columns }
          then StitchBitmap(BMP)
          else
             if TileType.Horizon
             then StitchBitmap(MirrorBMP)                                       { Apply mirrored BMP }
             else StitchBitmap(BMP)                                             { Apply normal BMP }
      else                                                                      { Odd rows }
          if (iCol mod 2 = 0)                                                   { Even columns }
          then
             if TileType.Vertical
             then StitchBitmap(MirrorDownBMP)
             else StitchBitmap(BMP)
          else
             if TileType.Horizon AND TileType.Vertical
             then StitchBitmap(DoubleMirror)
             else
               if TileType.Horizon
               then StitchBitmap(MirrorBMP)
               else
                 if TileType.Vertical
                 then StitchBitmap(MirrorDownBMP)
                 else StitchBitmap(BMP);

   BMP.Assign(OutputBMP);
 FINALLY
   FreeAndNil(MirrorDownBMP);
   FreeAndNil(MirrorBMP);
   FreeAndNil(DoubleMirror);
   FreeAndNil(OutputBMP);
 END;
end;










{-------------------------------------------------------------------------------------------------------------
   MIRROR

     Tester: c:\Projects\Testers\gr Rotate, flip tester\RotateTester.dpr
-------------------------------------------------------------------------------------------------------------}

{ Flips the bitmap vertically (upside down). Modifies in-place.
  The previous one-line `Bmp.Canvas.CopyRect(...same canvas..., Rect(0,dy,dx,0))` produced no
  flip in practice. TCanvas.CopyRect calls StretchBlt; per MSDN, opposite signs in src vs dst
  height should mirror Y, but MSDN is silent on overlapping same-DC src/dst — empirically GDI
  does not flip in that case. Swap the scanlines instead, to sidestep the unspecified path.
  See: https://learn.microsoft.com/en-us/windows/win32/api/wingdi/nf-wingdi-stretchblt

  The rows are swapped inside Bmp, because an 8-bit bitmap must keep its palette: assigning pf8bit to the PixelFormat of a second
  bitmap gives that one the halftone palette (TBitmap.SetPixelFormat), so the copied pixels would show other colors. }
procedure FlipDown(Bmp: TBitmap);
var
   y, dy, RowBytes: Integer;
   Row: TBytes;
   Upper, Lower: PByte;
begin
 Assert(Bmp <> NIL, 'FlipDown: Bmp is nil');
 if (Bmp.Width = 0) OR (Bmp.Height = 0) then EXIT;
 if Bmp.Height = 1 then EXIT;          { Single-row bitmap — vertical flip is a no-op }

 Bmp.HandleType:= bmDIB;               { For a DDB, each access to ScanLine makes a new copy of the pixels and frees the previous one (TBitmap.FreeImage, TBitmap.DIBNeeded) }
 dy:= Bmp.Height;
 { Row stride from the address delta of two consecutive scanlines. Safe because Height >= 2 here. }
 RowBytes:= Abs(NativeInt(Bmp.ScanLine[0]) - NativeInt(Bmp.ScanLine[1]));
 SetLength(Row, RowBytes);
 for y:= 0 to (dy DIV 2) - 1 DO
  begin
   Upper:= Bmp.ScanLine[y];
   Lower:= Bmp.ScanLine[dy - 1 - y];
   Move(Upper^ , Row[0], RowBytes);
   Move(Lower^ , Upper^, RowBytes);
   Move(Row[0] , Lower^, RowBytes);
  end;
 Bmp.Modified:= TRUE;                  { Fires OnChange. Writing through ScanLine does not do it }
end;



{ Flips the bitmap horizontally (mirror left-right). Modifies in-place. See FlipDown re: same-DC
  StretchBlt overlap. Uses 32-bit scanlines for speed. }
procedure FlipRight(Bmp: TBitmap);
var
   x, y, dx, dy: Integer;
   SrcRow, DstRow: PRGB32Array;
   Temp: TBitmap;
   OrigFormat: TPixelFormat;
begin
 Assert(Bmp <> NIL, 'FlipRight: Bmp is nil');
 if (Bmp.Width = 0) OR (Bmp.Height = 0) then EXIT;
 dx:= Bmp.Width;
 dy:= Bmp.Height;
 OrigFormat:= Bmp.PixelFormat;

 Temp:= TBitmap.Create;
 TRY
   Temp.PixelFormat:= pf32bit;
   Temp.SetSize(dx, dy);
   { Force 32-bit on source for the copy so scanline strides match; restore the original format afterwards. }
   Bmp.PixelFormat:= pf32bit;
   for y:= 0 to dy - 1 DO
    begin
     SrcRow:= Bmp.ScanLine[y];
     DstRow:= Temp.ScanLine[y];
     for x:= 0 to dx - 1 DO
       DstRow[x]:= SrcRow[dx - 1 - x];
    end;
   Bmp.Assign(Temp);
   { Restore the caller's pixel format (Assign made it pf32bit), but only where the 32-bit round-trip is lossless (pf32bit needs no restore).
     Paletted formats (pf1/4/8bit) stay pf32bit: TBitmap.SetPixelFormat re-quantizes them through a system/halftone palette (Vcl.Graphics.pas), degrading colors.
     pfCustom raises EInvalidGraphic on assignment; pfDevice would convert the DIB to a DDB. }
   if OrigFormat in [pf15bit, pf16bit, pf24bit]
   then Bmp.PixelFormat:= OrigFormat;
 FINALLY
   FreeAndNil(Temp);
 END;
end;






{-------------------------------------------------------------------------------------------------------------
   TILE
-------------------------------------------------------------------------------------------------------------}

procedure RTileParams.Reset;
begin
 TileAuto          := TRUE;                    { Auto-tile is the wallpaper-app default; setting FALSE here was a regression (see TestRTileParams_Reset). }
 TileType.Vertical := FALSE;
 TileType.Horizon  := TRUE;
 TileType.OneRow   := TRUE;
 TileThreshold     := 40;{%}                  { Any image with an area higher or equal with desktop's size is considered 'normal'. Any image with are between 99% and this value is considered 'small' and it will be stretched to fill the desktop. Any image below this value is considered 'tiny' (to small to be stretched). }
 BlurBackdrop      := TRUE;
end;


procedure RTileParams.WriteToStream(Stream: TLightStream);
CONST TILE_SENTINEL = -1;                     { Version marker: distinguishes new format from old (4 packed booleans can never equal $FFFFFFFF) }
begin
 Stream.WriteInteger (TILE_SENTINEL);
 Stream.WriteBoolean (TileAuto);
 Stream.WriteBoolean (TileType.Horizon);
 Stream.WriteBoolean (TileType.OneRow);
 Stream.WriteBoolean (TileType.Vertical);
 Stream.WriteInteger (TileThreshold);
 Stream.WriteBoolean (BlurBackdrop);
 Stream.WritePaddingValidation(59);           { 4+4+4+1+59 = 72 bytes total (same as old format) }
end;


procedure RTileParams.ReadFromStream(Stream: TLightStream);
CONST TILE_SENTINEL = -1;
VAR FirstInt: Integer;
begin
 FirstInt:= Stream.ReadInteger;

 if FirstInt = TILE_SENTINEL then
   begin
     { New versioned format (v2) }
     TileAuto         := Stream.ReadBoolean;
     TileType.Horizon := Stream.ReadBoolean;
     TileType.OneRow  := Stream.ReadBoolean;
     TileType.Vertical:= Stream.ReadBoolean;
     TileThreshold    := Stream.ReadInteger;
     BlurBackdrop     := Stream.ReadBoolean;
                         Stream.ReadPaddingValidation(59);
   end
 else
   begin
     { Old format: first 4 bytes were 4 individual booleans (little-endian) }
     TileAuto         := (FirstInt AND $FF) <> 0;
     TileType.Horizon := ((FirstInt SHR 8) AND $FF) <> 0;
     TileType.OneRow  := ((FirstInt SHR 16) AND $FF) <> 0;
     TileType.Vertical:= ((FirstInt SHR 24) AND $FF) <> 0;
     TileThreshold    := Stream.ReadInteger;
     BlurBackdrop     := FALSE;
                         Stream.ReadPaddingValidation;    { 64 bytes default }
   end;

 { GetImageScale (LightVcl.Graph.Bitmap.pas) raises from 100 % up }
 if TileThreshold > 99
 then TileThreshold:= 99;
end;







{-------------------------------------------------------------------------------------------------------------
   ENHANCE
-------------------------------------------------------------------------------------------------------------}

procedure REnhanceParams.Reset;
begin
 Smooth     := FALSE;
 Darkness   := 0;
 Brightness := 0;
 Contrast   := 0;
 Saturation := 255;
end;


procedure REnhanceParams.WriteToStream(Stream: TLightStream);
begin
 Stream.WriteSmallInt (Brightness);
 Stream.WriteSmallInt (Contrast);
 Stream.WriteSmallInt (Saturation);
 Stream.WriteShortInt (Darkness);
 Stream.WriteBoolean  (Smooth);
 Stream.WritePaddingValidation;
end;


procedure REnhanceParams.ReadFromStream(Stream: TLightStream);
begin
 Brightness := Stream.ReadSmallInt;
 Contrast   := Stream.ReadSmallInt;
 Saturation := Stream.ReadSmallInt;
 Darkness   := Stream.ReadShortInt;
 Smooth     := Stream.ReadBoolean;
 Stream.ReadPaddingValidation;
end;


end.
