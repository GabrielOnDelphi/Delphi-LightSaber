UNIT LightVcl.Graph.ResizeWinGDI;

{=============================================================================================================
   Gabriel Moraru
   2026.01.30
   www.GabrielMoraru.com
   Github.com/GabrielOnDelphi/Delphi-LightSaber/blob/main/System/Copyright.txt
--------------------------------------------------------------------------------------------------------------
   Image resizer using Windows GDI+ API.

   Quality: High quality bicubic interpolation with pixel offset and smoothing.
   Performance: Slower than StretchBlt but produces smoother results for some images.
   Requirements: GDI+ (available on Windows XP and later).

   Tester: c:\Projects\LightSaber ImageResampler Test\ResamplerTester.dpr
--------------------------------------------------------------------------------------------------}

INTERFACE

USES
  Winapi.Windows,
  System.SysUtils, Vcl.Graphics;

{ Resizes Source bitmap to OutWidth x OutHeight and stores result in Dest.
  Uses GDI+ high quality interpolation. Both Source and Dest must be valid bitmaps.
  Dest will be resized and its contents replaced. }
procedure ResizeBitmapGDI(Source, Dest: TBitmap; OutWidth, OutHeight: Integer);


IMPLEMENTATION

USES
  GDIPAPI,
  GDIPOBJ;


{ Resizes a bitmap using GDI+ high quality interpolation.
  Source: Input bitmap to resize.
  Dest: Output bitmap that will receive the resized image.
  OutWidth/OutHeight: Target dimensions (must be > 0). }
procedure ResizeBitmapGDI(Source, Dest: TBitmap; OutWidth, OutHeight: Integer);
var
  GpSrc, GpDst: TGPBitmap;
  Graphics: TGPGraphics;
  Attributes: TGPImageAttributes;
  HBmp: HBITMAP;
begin
  Assert(Source <> NIL, 'ResizeBitmapGDI: Source bitmap cannot be nil');
  Assert(Dest <> NIL, 'ResizeBitmapGDI: Dest bitmap cannot be nil');
  Assert(OutWidth > 0, 'ResizeBitmapGDI: OutWidth must be > 0');
  Assert(OutHeight > 0, 'ResizeBitmapGDI: OutHeight must be > 0');

  GpSrc:= NIL;
  GpDst:= NIL;
  Graphics:= NIL;
  Attributes:= NIL;

  TRY
    { Create GDI+ bitmap from source VCL bitmap handle }
    GpSrc:= TGPBitmap.Create(Source.Handle, 0);

    { Create destination GDI+ bitmap with target dimensions }
    GpDst:= TGPBitmap.Create(OutWidth, OutHeight);

    { Create graphics context for drawing }
    Graphics:= TGPGraphics.Create(GpDst);

    { Configure for highest quality output }
    Graphics.SetInterpolationMode(InterpolationModeHighQuality);
    Graphics.SetPixelOffsetMode(PixelOffsetModeHighQuality);
    Graphics.SetSmoothingMode(SmoothingModeHighQuality);

    { At the edges the interpolation also reads pixels outside of the source. By default these are transparent, so the
      edges of the result get dark: a white 50x50 picture enlarged to 400x400 had 141 instead of 255 in its first column (measured).
      TileFlipXY mirrors the picture there, and the edges keep their color. }
    Attributes:= TGPImageAttributes.Create;
    Attributes.SetWrapMode(WrapModeTileFlipXY);

    { Draw scaled image }
    if Graphics.DrawImage(GpSrc, MakeRect(0, 0, OutWidth, OutHeight), 0, 0, Source.Width, Source.Height, UnitPixel, Attributes) <> Ok
    then RAISE Exception.Create('ResizeBitmapGDI: GDI+ DrawImage failed.');   { Else the caller gets a black picture that looks like a valid result }

    { Convert back to VCL bitmap }
    if GpDst.GetHBITMAP(0, HBmp) <> Ok
    then RAISE Exception.Create('ResizeBitmapGDI: GDI+ GetHBITMAP failed.');  { On failure HBmp stays uninitialized - assigning that garbage to Dest.Handle would be undefined behavior }
    Dest.Handle:= HBmp;
  FINALLY
    FreeAndNil(Attributes);
    FreeAndNil(Graphics);
    FreeAndNil(GpDst);
    FreeAndNil(GpSrc);
  END;
end;


end.



