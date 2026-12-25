UNIT LightVcl.Graph.FX.Rotate;

{=============================================================================================================
   2026.12.24
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
  Rotate an image at a specified angle.

  I M P O R T A N T
     This unit holds several rotation functions, collected for testing and comparison.
     For production use, prefer LightVcl.Graph.FX.RotateGr32 (when GR32 is available) or RotateBitmapGDI.

--------------------------------------------------------------------------------------------------------------

  Source: http://stackoverflow.com/questions/10633400/rotate-bitmap-by-real-angle

  Also see:
     Fastest possible, but quality not so great: c:\Projects-3rd_Packages\Third party packages\_Out\_TEMPORARY EXCLUDED (Don't delete them yet!)\Rotate Image VCL - COOL\RotImg.pas
     Fade image to white: https://stackoverflow.com/questions/13701685/fade-an-image-using-gdi-i-e-change-only-the-alpha-channel-of-a-tgpgraphic
     Alternative using WIC: https://www.delphipraxis.net/199843-gdi-bilddrehung-mit-transparenz.html

  AdjustSize parameter:
    True : The bitmap size will be adjusted to hold the entire rotated image
    False: The bitmap size remains the same; the rotated image will be cropped

  Tester:
      c:\Projects\Testers\gr Rotate, flip tester\RotateTester.dpr
==================================================================================================}

INTERFACE
USES
  winapi.Windows, System.Types, system.SysUtils, Vcl.Graphics, System.Math, LightCore.StreamBuff,
  GDIPAPI, GDIPOBJ,  //GdiPlus; >= Delphi2009
  janFX, CCR.Exif;   { CCR Exif library can be found here: Github.com/exilon/ccr-exif }

TYPE
 TRotateSense = (rtNone, rtLeft, rtRight, rtExif);

 PSpatialParams= ^RSpatialParams;
 RSpatialParams = record
    Flip  : Boolean;
    Mirror: Boolean;
    Rotation: TRotateSense;
    procedure Reset;
    procedure WriteToStream  (Stream: TLightStream);
    procedure ReadFromStream (Stream: TLightStream);
 end;

 procedure RotateExif        (BMP: TBitmap; Exif: TExifData);
 procedure RotateBitmap      (BMP: TBitmap; Degs: Single; AdjustSize: Boolean= TRUE; BkColor: TColor = clNone);
 {}
 procedure RotateBitmapGDI   (BMP: TBitmap; Degs: Single; AdjustSize: Boolean= TRUE; BkColor: TColor = clNone); { Uses GDI+ }
 procedure RotateBitmapSWT   (BMP: TBitmap; Rads: Single; AdjustSize: Boolean= TRUE; BkColor: TColor = clNone); deprecated 'Use LightVcl.Graph.FX.RotateBitmap'; { No antialiasing }
 procedure RotateBitmapJanFX (BMP: TBitmap; Degs: Single;                            BkColor: TColor = clNone); deprecated 'Use LightVcl.Graph.FX.RotateBitmap'; { This is slow even if I rotate the image at right angles (90, 180, 270) }
 procedure RotateBitmapPLG   (BMP: TBitmap; Rads: Single; AdjustSize: Boolean= TRUE; BkColor: TColor = clNone); deprecated 'Use LightVcl.Graph.FX.RotateBitmap'; { 39ms. No antialiasing }
 procedure RotateBitmapBLT   (BMP: TBitmap; Rads: Single; lWidth, lHeight: Longint);  // Worst!


IMPLEMENTATION
USES
   {$IFDEF GR32}
   LightVcl.Graph.FX.RotateGr32, {$ENDIF}
   LightVcl.Graph.FX, LightVcl.Graph.Bitmap;





{ Autorotate image based on its EXIF orientation tag.
  The name of a TTiffOrientation value says on which visual side the first row (first word) and the first column (second word) of the stored picture belong.
  Four of the eight values are mirrored pictures: they need a flip, alone or after a quarter turn.
  See PropertyTagOrientation: https://learn.microsoft.com/en-us/windows/win32/gdiplus/-gdiplus-constant-property-item-descriptions }
procedure RotateExif(BMP: TBitmap; Exif: TExifData);
begin
 Assert(BMP <> NIL, 'RotateExif: BMP cannot be NIL');
 Assert(Exif <> NIL, 'RotateExif: Exif cannot be NIL');

 case Exif.Orientation of                               { toUndefined and toTopLeft (the normal orientation) need no change }
   toTopRight   : FlipRight(BMP);                       { 2 }
   toBottomRight: RotateBitmap(BMP, 180);               { 3 }
   toBottomLeft : FlipDown(BMP);                        { 4 }
   toLeftTop    :                                       { 5 }
     begin
      RotateBitmap(BMP, 90, TRUE);
      FlipRight(BMP);
     end;
   toRightTop   : RotateBitmap(BMP, 90, TRUE);          { 6 }
   toRightBottom:                                       { 7 }
     begin
      RotateBitmap(BMP, 270, TRUE);
      FlipRight(BMP);
     end;
   toLeftBottom : RotateBitmap(BMP, 270, TRUE);         { 8 }
 end;
end;


{ TRUE when the turned picture fills the whole bitmap, so no empty corner is left: 0, 90, 180 and 270 degrees, in both directions.
  Exception: a picture that is not a square, turned by 90 or 270 degrees in a bitmap that keeps its size.
  QuarterTurns is the number of clockwise quarter turns: 0 to 3 }
function fillsBitmap(BMP: TBitmap; Degs: Single; AdjustSize: Boolean; OUT QuarterTurns: Integer): Boolean;
begin
 QuarterTurns:= 0;
 Degs:= FMod(Degs, 360);
 if Frac(Degs / 90) <> 0 then EXIT(FALSE);

 QuarterTurns:= (Round(Degs / 90) + 4) MOD 4;
 Result:= AdjustSize OR NOT Odd(QuarterTurns) OR (BMP.Width = BMP.Height);
end;


{ Copies one pixel }
procedure copyPixel(Src, Dst: PByte; BytesPerPixel: Integer); inline;
begin
 case BytesPerPixel of
   2: PWord(Dst)^:= PWord(Src)^;
   3: begin
        PWord(Dst)^:= PWord(Src)^;
        Dst[2]:= Src[2];
      end;
 else
   PCardinal(Dst)^:= PCardinal(Src)^;
 end;
end;


{ Rotates the picture by 180 degrees in its own memory. BMP is a DIB of 2, 3 or 4 bytes per pixel }
procedure rotate180(BMP: TBitmap; BytesPerPixel: Integer);
VAR
  x, y, Count: Integer;
  Pixel: Cardinal;
  Upper, Lower: PByte;
begin
 for y:= 0 to (BMP.Height-1) DIV 2 do
  begin
   Upper:= BMP.ScanLine[y];                                        { runs from the first pixel of this row to the right }
   Lower:= BMP.ScanLine[BMP.Height-1-y];
   Inc(Lower, (BMP.Width-1)* BytesPerPixel);                       { runs from the last pixel of the opposite row to the left }
   Count:= BMP.Width;
   if y = BMP.Height-1-y then Count:= Count DIV 2;                 { the middle row changes places with itself }

   for x:= 1 to Count do
    begin
     copyPixel(Upper, PByte(@Pixel), BytesPerPixel);
     copyPixel(Lower, Upper, BytesPerPixel);
     copyPixel(PByte(@Pixel), Lower, BytesPerPixel);
     Inc(Upper, BytesPerPixel);
     Dec(Lower, BytesPerPixel);
    end;
  end;
end;


{ Rotates the picture by 90 or 270 degrees clockwise. Needs the memory of one more picture. BMP is a DIB of 2, 3 or 4 bytes per pixel }
procedure rotate90(BMP: TBitmap; Clockwise: Boolean; BytesPerPixel: Integer);
CONST
  TileSize = 64;    { A row of the source becomes a column of the result. The copy goes tile by tile, so that it stays in the CPU cache }
VAR
  Turned: TBitmap;
  W, H, x, y, TileX, TileY, SrcRowBytes, DstRowBytes, DstStep: Integer;
  SrcTop, DstTop, Src, Dst: PByte;
begin
 W:= BMP.Width;
 H:= BMP.Height;
 Turned:= TBitmap.Create;
 TRY
   Turned.PixelFormat:= BMP.PixelFormat;                           { Before SetSize: a bitmap without a format is not a DIB }
   Turned.SetSize(H, W);
   Turned.AlphaFormat:= BMP.AlphaFormat;                           { Before the copy: TBitmap.SetAlphaFormat multiplies the pixels with their alpha }

   { TBitmap always stores the last row first (TBitmap.GetScanLine), so the next row is at a lower address }
   SrcTop:= BMP.ScanLine[0];
   DstTop:= Turned.ScanLine[0];
   SrcRowBytes:= BytesPerScanline(W, BytesPerPixel* 8, 32);
   DstRowBytes:= BytesPerScanline(H, BytesPerPixel* 8, 32);
   if Clockwise
   then DstStep:= -DstRowBytes
   else DstStep:=  DstRowBytes;

   TileY:= 0;
   while TileY < H do
    begin
     TileX:= 0;
     while TileX < W do
      begin
       for y:= TileY to Min(TileY + TileSize, H) - 1 do
        begin
         Src:= SrcTop;
         Dec(Src, y* SrcRowBytes);
         Inc(Src, TileX* BytesPerPixel);

         Dst:= DstTop;
         if Clockwise then                                         { x,y goes to H-1-y,x }
          begin
           Dec(Dst, TileX* DstRowBytes);
           Inc(Dst, (H-1-y)* BytesPerPixel);
          end
         else                                                      { x,y goes to y,W-1-x }
          begin
           Dec(Dst, (W-1-TileX)* DstRowBytes);
           Inc(Dst, y* BytesPerPixel);
          end;

         for x:= TileX to Min(TileX + TileSize, W) - 1 do
          begin
           copyPixel(Src, Dst, BytesPerPixel);
           Inc(Src, BytesPerPixel);
           Inc(Dst, DstStep);
          end;
        end;
       Inc(TileX, TileSize);
      end;
     Inc(TileY, TileSize);
    end;

   { Assign takes these from Turned too, and BMP must keep its own.
     With tmAuto, TransparentColor is read from the canvas, and a new bitmap has tmAuto already }
   if BMP.TransparentMode = tmFixed
   then Turned.TransparentColor:= BMP.TransparentColor AND $FFFFFF; { TBitmap.GetTransparentColor adds $02000000 }
   Turned.Transparent:= BMP.Transparent;
   BMP.Assign(Turned);                                            { No copy: both share one picture, and Turned is freed now }
 FINALLY
   FreeAndNil(Turned);
 END;
end;


{ Rotates the picture by 90, 180 or 270 degrees clockwise. It moves whole pixels, so each pixel keeps its exact bytes, and what was opaque stays opaque.
  Memory: 180 degrees needs no second picture, 90 and 270 degrees need one. So a 108 megapixel photo fits into a 32-bit program. GDI+ RotateFlip and DrawImage need about three more.
  Raises EOutOfResources when the memory is not enough. BMP is then not changed.
  Uses no canvas. Runs on the BioniX thumbnail worker (ExtractThumbnailJpg -> RotateExif): see LightVcl.Graph.Bitmap.ReleaseCanvasDC }
procedure rotateRightAngle(BMP: TBitmap; QuarterTurns: Integer);
VAR BytesPerPixel: Integer;
begin
 if (QuarterTurns = 0) OR (BMP.Width = 0) OR (BMP.Height = 0) then EXIT;

 BMP.HandleType:= bmDIB;                                           { ScanLine of a DDB returns a copy of the pixels }
 case BMP.PixelFormat of
   pf1bit, pf4bit, pf8bit: BMP.PixelFormat:= pf24bit;
   pfCustom              : BMP.PixelFormat:= pf32bit;
 end;
 case BMP.PixelFormat of
   pf15bit, pf16bit: BytesPerPixel:= 2;
   pf24bit         : BytesPerPixel:= 3;
 else
   BytesPerPixel:= 4;
 end;

 if BMP.Handle = 0 then RaiseLastOSError;                          { Reading Handle frees the DC of the canvas (TBitmap.GetHandle) }
 if QuarterTurns = 2
 then rotate180(BMP, BytesPerPixel)
 else rotate90(BMP, QuarterTurns = 1, BytesPerPixel);

 BMP.Modified:= TRUE;                                              { Fires OnChange. Writing through ScanLine does not do it }
end;


{ Main rotation function. Selects the best available algorithm.
  With GR32 defined, a picture that leaves empty corners comes back transparent (BMP.Transparent = TRUE). }
procedure RotateBitmap(BMP: TBitmap; Degs: Single; AdjustSize: Boolean= TRUE; BkColor: TColor = clNone);
VAR QuarterTurns: Integer;
begin
 Assert(BMP <> NIL, 'RotateBitmap: BMP cannot be NIL');
 if fillsBitmap(BMP, Degs, AdjustSize, QuarterTurns)
 then rotateRightAngle(BMP, QuarterTurns)
 else
   {$IFDEF GR32}
     RotateBitmapGR32(Bmp, Degs, AdjustSize, BkColor, TRUE, 13);
   {$ELSE}
     RotateBitmapGDI(Bmp, Degs, AdjustSize, BkColor);
   {$ENDIF}
end;





{ GDI+ reports a failure only through its status. Without this check, a photo that is too large for the memory comes back as an empty picture, with no error }
procedure checkGdiPlus(Status: TStatus; CONST Step: string);
begin
  if Status <> Ok
  then raise Exception.Create('RotateBitmapGDI: '+ Step+ ' failed, GDI+ status '+ IntToStr(Ord(Status))+ ' (3 = out of memory)');
end;


{ Based on GDI+, except for 90, 180 and 270 degrees: see rotateRightAngle.
  Raises an exception when the picture cannot be rotated, for example when a very large photo does not fit into the memory of a 32-bit program.
  BMP can be empty after that: do not save it over the original file. }
procedure RotateBitmapGDI(BMP: TBitmap; Degs: Single; AdjustSize: Boolean= TRUE; BkColor: TColor = clNone);
var
  Tmp: TGPBitmap;
  Matrix: TGPMatrix;
  C, S: Extended;
  NewSize: TSize;
  Graphs: TGPGraphics;
  DC: HDC;
  OldBitmap: HGDIOBJ;
  QuarterTurns: Integer;
begin
  Assert(Bmp <> NIL, 'RotateBitmapGDI: BMP cannot be NIL');
  if fillsBitmap(BMP, Degs, AdjustSize, QuarterTurns) then
   begin
    rotateRightAngle(BMP, QuarterTurns);
    EXIT;
   end;
  Degs:= FMod(Degs, 360);   { Whole turns change nothing }

  { GDI+ draws into an 8-bit DC with only a few of its colors. Measured: 32 of the 256 grays of a gray picture are left (a gray JPEG is a pf8bit bitmap) }
  if Bmp.PixelFormat in [pf1bit, pf4bit, pf8bit]
  then Bmp.PixelFormat:= pf24bit;

  Tmp := TGPBitmap.Create(Bmp.Handle, Bmp.Palette);   { The image as it is now. Bmp itself is resized and cleared below, then Tmp is drawn into it }
  Matrix := TGPMatrix.Create;
  TRY
    checkGdiPlus(Tmp.GetLastStatus, 'the copy of the picture');

    if AdjustSize then
    begin
      C := Cos(DegToRad(Degs));
      S := Sin(DegToRad(Degs));
      NewSize.cx := Round(Bmp.Width * Abs(C) + Bmp.Height * Abs(S));
      NewSize.cy := Round(Bmp.Width * Abs(S) + Bmp.Height * Abs(C));
      Bmp.Width  := NewSize.cx;
      Bmp.Height := NewSize.cy;
    end;

    { TGPMatrix puts each new step before the steps it already holds (MatrixOrderPrepend, the default), so a point is
      first rotated around the origin and then moved to the centre of Bmp. The image is drawn with its own centre on
      the origin (see DrawImage below), so its centre lands on the centre of Bmp at every angle: negative, above 360,
      and with or without AdjustSize. }
    Matrix.Translate(Bmp.Width / 2, Bmp.Height / 2);
    Matrix.Rotate(Degs);

    { GDI+ draws through a private DC, not through Bmp.Canvas, so no canvas DC is left behind.
      Runs on the BioniX thumbnail worker (ExtractThumbnailJpg -> RotateExif): see LightVcl.Graph.Bitmap.ReleaseCanvasDC.
      Bmp.Handle frees any existing canvas DC first (TBitmap.GetHandle starts with "FreeContext;"). }
    DC:= CreateCompatibleDC(0);
    if DC = 0 then RaiseLastOSError;
    TRY
      OldBitmap:= SelectObject(DC, Bmp.Handle);
      if OldBitmap = 0 then RaiseLastOSError;
      TRY
        Graphs:= TGPGraphics.Create(DC);
        TRY
          Graphs.Clear(ColorRefToARGB(ColorToRGB(BkColor)));
          {
            https://stackoverflow.com/questions/41274112/how-to-draw-tgpgraphics-contents-onto-a-canvas
            Graphs.SetCompositingMode(CompositingModeSourceCopy);
            Graphs.SetInterpolationMode(InterpolationModeHighQualityBicubic);
            Graphs.SetPixelOffsetMode(PixelOffsetModeHighQuality);
            Graphs.SetSmoothingMode(SmoothingModeHighQuality);  }
          //tmp.Save(getappdir + '2post.bmp', nil, nil);
          Graphs.SetTransform(Matrix);
          checkGdiPlus(Graphs.DrawImage(Tmp, -Integer(Tmp.GetWidth) / 2, -Integer(Tmp.GetHeight) / 2), 'drawing');   { The centre of the image goes on the origin, the point the matrix rotates around }
          //Graphs.DrawImage(Tmp, Top.recta);  //DiffW, DiffH);
        FINALLY
          FreeAndNil(Graphs);
        END;
        GdiFlush;   { Bmp is a DIB section: GDI must finish before anybody reads its bits }
      FINALLY
        SelectObject(DC, OldBitmap);
      END;
    FINALLY
      DeleteDC(DC);
    END;
  finally
    FreeAndNil(Matrix);
    FreeAndNil(Tmp);
  end;

  Bmp.Modified:= TRUE;   { Fires OnChange. Drawing through a private DC does not do it }
end;

{      if AdjustSize
      then
       begin
        DiffW:= 0;
        DiffH:= 0;
       end
      else
       begin
        DiffW:= Bmp.Width  - Integer(Tmp.GetWidth);
        DiffH:= Bmp.Height - Integer(Tmp.GetHeight);
       end;}
 {
 Procedure TwndMS.FormClick(Sender: TObject);
  Var
     GP  : TGPImage;
     GPGR: TGPGraphics;
 Begin
  GP:= TGPImage.Create('C:\LazLogo Blue.png', True);
   Try
	GP.RotateFlip(Rotate180FlipNone);
	GPGR:= TGPGraphics.Create(wndMS.Canvas.Handle);
	 Try
	  GPGR.DrawImage(GP, 0, 0);
	 Finally
	  GPGR.Free;
	 End;
   Finally
	GP.Free;
   End;
 End;   }

(*
 if code above doesn't work, try this:
 graphics := TGPGraphics.Create(DC);
 Image:= TGPImage.Create('..\GrapeBunch.bmp');
 LMatrix:= TGPMatrix.Create(1, 0, 0, 1,100, 200); //Change the X and Y //coordinates with respect to <'le of rotation.
 graphics.SetTransform(LMatrix);
 graphics.RotateTransform(270); //Pass the angle of rotation
 graphics.DrawImage(Image,0,0,Image.GetWidth,Image.GetHeight);
 Image.Free;
 graphics.Free;

 or

 Image:= TGPImage.Create('Image1.bmp');
 ....
 gr.RotateTransform(30);//rotate 30 degrees
 gr.DrawImage(image, x, y);//draw image at x,y
 There are several overloaded version of DrawImage(), one of which will
 allow you to scale and/or skew the image
*)





procedure RotateBitmapJanFX(BMP: TBitmap; Degs: Single; BkColor: TColor = clNone);
VAR BMPOut: TBitmap;
begin
 Assert(BMP <> NIL, 'RotateBitmapJanFX: BMP cannot be NIL');
 BMPOut:= TBitmap.Create;
 TRY
  BMP.PixelFormat   := pf24bit;                    { Otherwise SmoothRotate won't work }
  BMPOut.PixelFormat:= pf24bit;

  SetLargeSize(BMPOut, BMP.Height, BMP.Width);
  LightVcl.Graph.Bitmap.FillBitmap(BMPOut, BkColor);

  janFX.SmoothRotate(BMP, BMPOut, BMPOut.Width div 2, BMPOut.Height div 2, Degs);

  SetLargeSize(BMP, BMPOut.Width, BMPOut.Height);
  BMP.Assign(BMPout);
 FINALLY
  FreeAndNil(BMPOut);
 end;
end;



{ SetWorldTransform doc: https://msdn.microsoft.com/en-us/library/dd145104(v=vs.85).aspx
  This function uses radians, not degrees. No antialiasing. }
procedure RotateBitmapSWT(Bmp: TBitmap; Rads: Single; AdjustSize: Boolean= TRUE; BkColor: TColor = clNone);
VAR
  C: Single;
  S: Single;
  XForm: TXForm;
  Tmp: TBitmap;
begin
  Assert(Bmp <> NIL, 'RotateBitmapSWT: BMP cannot be NIL');
  C := Cos(Rads);
  S := Sin(Rads);
  XForm.eM11 := C;
  XForm.eM12 := S;
  XForm.eM21 := -S;
  XForm.eM22 := C;
  Tmp := TBitmap.Create;
  try
    Tmp.TransparentColor := Bmp.TransparentColor;
    Tmp.TransparentMode := Bmp.TransparentMode;
    Tmp.Transparent := Bmp.Transparent;
    Tmp.Canvas.Brush.Color := BkColor;
    if AdjustSize then
     begin
      Tmp.Width := Round(Bmp.Width * Abs(C) + Bmp.Height * Abs(S));
      Tmp.Height:= Round(Bmp.Width * Abs(S) + Bmp.Height * Abs(C));
      XForm.eDx := (Tmp.Width  - Bmp.Width * C + Bmp.Height * S) / 2;
      XForm.eDy := (Tmp.Height - Bmp.Width * S - Bmp.Height * C) / 2;
     end
    else
     begin
      Tmp.Width := Bmp.Width;
      Tmp.Height:= Bmp.Height;
      XForm.eDx := (Bmp.Width  - Bmp.Width * C + Bmp.Height * S) / 2;
      XForm.eDy := (Bmp.Height - Bmp.Width * S - Bmp.Height * C) / 2;
     end;
    SetGraphicsMode(Tmp.Canvas.Handle, GM_ADVANCED);
    SetWorldTransform(Tmp.Canvas.Handle, XForm);

    { The size must be Bmp's, not Tmp's. BitBlt clips on the destination DC only (https://learn.microsoft.com/en-us/windows/win32/api/wingdi/nf-wingdi-bitblt), so a rectangle larger than the source bitmap is read past its edge instead of being cut down. With AdjustSize Tmp is the larger of the two. }
    BitBlt(Tmp.Canvas.Handle, 0, 0, Bmp.Width, Bmp.Height, Bmp.Canvas.Handle, 0, 0, SRCCOPY);
    Bmp.Assign(Tmp);
  finally
    FreeAndNil(Tmp);
  end;
end;



{ Uses PlgBlt for rotation.
  This function uses radians, not degrees. No antialiasing. }
procedure RotateBitmapPLG(Bmp: TBitmap; Rads: Single; AdjustSize: Boolean= TRUE; BkColor: TColor = clNone);
var
  C: Single;
  S: Single;
  Tmp: TBitmap;
  OffsetX: Single;
  OffsetY: Single;
  Points: array[0..2] of TPoint;
begin
  Assert(Bmp <> NIL, 'RotateBitmapPLG: BMP cannot be NIL');
  C := Cos(Rads);
  S := Sin(Rads);
  Tmp := TBitmap.Create;
  TRY
    Tmp.TransparentColor := Bmp.TransparentColor;
    Tmp.TransparentMode := Bmp.TransparentMode;
    Tmp.Transparent := Bmp.Transparent;
    Tmp.Canvas.Brush.Color := BkColor;
    if AdjustSize then
     begin
      Tmp.Width := Round(Bmp.Width * Abs(C) + Bmp.Height * Abs(S));
      Tmp.Height := Round(Bmp.Width * Abs(S) + Bmp.Height * Abs(C));
      OffsetX := (Tmp.Width - Bmp.Width * C + Bmp.Height * S) / 2;
      OffsetY := (Tmp.Height - Bmp.Width * S - Bmp.Height * C) / 2;
     end
    else
     begin
      Tmp.Width := Bmp.Width;
      Tmp.Height := Bmp.Height;
      OffsetX := (Bmp.Width - Bmp.Width * C + Bmp.Height * S) / 2;
      OffsetY := (Bmp.Height - Bmp.Width * S - Bmp.Height * C) / 2;
     end;
    Points[0].X := Round(OffsetX);
    Points[0].Y := Round(OffsetY);
    Points[1].X := Round(OffsetX + Bmp.Width * C);
    Points[1].Y := Round(OffsetY + Bmp.Width * S);
    Points[2].X := Round(OffsetX - Bmp.Height * S);
    Points[2].Y := Round(OffsetY + Bmp.Height * C);
    PlgBlt(Tmp.Canvas.Handle, Points, Bmp.Canvas.Handle, 0, 0, Bmp.Width, Bmp.Height, 0, 0, 0);
    Bmp.Assign(Tmp);
  FINALLY
    FreeAndNil(Tmp);
  end;
end;



 {
//https://forum.lazarus.freepascal.org/index.php?topic=38426.0
  function RotateLazarus(FileName: string): TBitmap; // support png also
  Var
      BGRAout, BGRAin: TBGRABitmap;
 Begin
  Result:= TBitmap.Create;
  PIC:= TPicture.Create;
   Try
	PIC.LoadFromFile(FileName);
 
	BGRAout:= TBGRABitmap.Create(PIC.Width, PIC.Height, BGRAPixelTransparent);
	 Try
	  BGRAin:= TBGRABitmap.Create(PIC.Bitmap);
	   Try
		BGRAout.PutImageAngle(PIC.Width, PIC.Height, BGRAin, 180, rfBestQuality);
	   Finally
		BGRAin.Free;
	   End;
	  PIC.Assign(BGRAout);
	 Finally
	  BGRAout.Free;
	 End;
	Result.Assign(PIC);
   Finally
	PIC.Free;
   End;
 End;  }



{ Pixel-by-pixel rotation using BitBlt.
  Warning: Very slow and produces poor quality results.
  This function uses radians. lWidth and lHeight are passed but ignored - the bitmap dimensions are used.
  Source: http://www.delphi-central.com/tutorials/RotateBitmapBitBlt.aspx }
procedure RotateBitmapBLT(BMP: TBitmap; Rads: Single; lWidth, lHeight: Longint);
var
 I: Longint;
 J: Longint;
 hNewBitmapDC: HDC;
 hNewBitmap: HBITMAP;
 hOldBitmap: HBITMAP;
 lSine: Extended;
 lCosine: Extended;
 X1, X2, X3: Longint;
 Y1, Y2, Y3: Longint;
 lMinX, lMaxX: Longint;
 lMinY, lMaxY: Longint;
 lNewWidth: Longint;
 lNewHeight: Longint;
 lSourceX: Longint;
 lSourceY: Longint;
 hBitmapDC: HDC;
 SrcWidth, SrcHeight: Integer;
begin
 Assert(BMP <> NIL, 'RotateBitmapBLT: BMP cannot be NIL');

 { Use actual bitmap dimensions instead of parameters }
 SrcWidth:= BMP.Width;
 SrcHeight:= BMP.Height;

 hBitmapDC:= BMP.Canvas.Handle;
 hNewBitmapDC:= CreateCompatibleDC(hBitmapDC);
 TRY
   lSine:= Sin(Rads);
   lCosine:= Cos(Rads);

   { Compute the size of the new bitmap being created }
   X1:= Round(-SrcHeight * lSine);
   Y1:= Round(SrcHeight * lCosine);
   X2:= Round(SrcWidth * lCosine - SrcHeight * lSine);
   Y2:= Round(SrcHeight * lCosine + SrcWidth * lSine);
   X3:= Round(SrcWidth * lCosine);
   Y3:= Round(SrcWidth * lSine);

   { Figure out the max/min size of the new bitmap }
   lMinX:= Min(0, Min(X1, Min(X2, X3)));
   lMinY:= Min(0, Min(Y1, Min(Y2, Y3)));
   lMaxX:= Max(X1, Max(X2, X3));
   lMaxY:= Max(Y1, Max(Y2, Y3));

   lNewWidth:= lMaxX - lMinX;
   lNewHeight:= lMaxY - lMinY;

   hNewBitmap:= CreateCompatibleBitmap(hBitmapDC, lNewWidth, lNewHeight);
   TRY
     hOldBitmap:= SelectObject(hNewBitmapDC, hNewBitmap);

     { Loop through and translate each pixel to its new location }
     for I:= 0 to lNewHeight-1 do
       for J:= 0 to lNewWidth-1 do
        begin
         lSourceX:= Round((J + lMinX) * lCosine + (I + lMinY) * lSine);
         lSourceY:= Round((I + lMinY) * lCosine - (J + lMinX) * lSine);
         if (lSourceX >= 0) AND (lSourceX < SrcWidth) AND (lSourceY >= 0) AND (lSourceY < SrcHeight)
         then BitBlt(hNewBitmapDC, J, I, 1, 1, hBitmapDC, lSourceX, lSourceY, SRCCOPY);
        end;

     { Copy result back to input bitmap }
     BMP.Width:= lNewWidth;
     BMP.Height:= lNewHeight;
     BitBlt(BMP.Canvas.Handle, 0, 0, lNewWidth, lNewHeight, hNewBitmapDC, 0, 0, SRCCOPY);

     SelectObject(hNewBitmapDC, hOldBitmap);
   FINALLY
     DeleteObject(hNewBitmap);
   END;
 FINALLY
   DeleteDC(hNewBitmapDC);
 END;
end;






(*
{-------------------------------------------------------------------------------------------------------------
   ROTATE ClockWise
   Angles: 90, 180, 270
-------------------------------------------------------------------------------------------------------------}

{ 36 ms }
procedure Rotate90(Bmp: TBitmap);        { Source http://stackoverflow.com/questions/10546582/rotate-timage-in-delphi }
VAR
  x,y:integer;
  p: array[0..2] of TPoint;
  OutBmp: TBitmap;
begin
 x:= Bmp.Width;
 y:= Bmp.Height;

 OutBmp:= TBitmap.Create;
 TRY
  OutBmp.Width := y;   { Flip resolution }
  OutBmp.Height:= x;

  p[0].X:= y;
  p[0].Y:= 0;
  p[1].X:= y;
  p[1].Y:= x;
  p[2].X:= 0;
  p[2].Y:= 0;

  PlgBlt(OutBmp.Canvas.Handle, p, Bmp.Canvas.Handle, 0,0,x,y,0,0,0);
  Bmp.Assign(OutBmp);
 FINALLY
  FreeAndNil(OutBmp);
 END;
end;



{ 16ms }
procedure Rotate180(Bmp: TBitmap);     { Source: http://www.delphipraxis.net/111932-bild-um-angegebene-90%B0-180%B0-270%B0-drehen.html }
var dx, dy : integer;
begin
 dx:= Bmp.Width;
 dy:= Bmp.Height;
 Bmp.Canvas.CopyRect(Rect(0,0,dx,dy), Bmp.Canvas,Rect(dx,dy,0,0));
end;



{ 39ms }
procedure Rotate270(Bmp: TBitmap);  { I also tried this but it takes 350ms: http://www.efg2.com/Lab/ImageProcessing/FlipReverseRotate.htm }
begin
 RotateBitmapPLG(Bmp, DegToRad(270), TRUE, clPurple);
end;
*)








{ RSpatialParams }
procedure RSpatialParams.Reset;
begin
 Flip    := FALSE;     { Flip the wallpaper. Useful when the image is "concentrated" on the left side and hidden by desktop icons, while the right side of the desktop is free of icons. }
 Mirror  := FALSE;
 Rotation:= rtExif;    { Auto rotate }
end;


procedure RSpatialParams.WriteToStream(Stream: TLightStream);
begin
 Stream.WriteBoolean (Flip);
 Stream.WriteBoolean (Mirror);
 Stream.WriteByte    (Ord(Rotation));
 Stream.WritePaddingValidation;
end;


procedure RSpatialParams.ReadFromStream(Stream: TLightStream);
VAR RotByte: Byte;
begin
 Flip   := Stream.ReadBoolean;
 Mirror := Stream.ReadBoolean;
 RotByte:= Stream.ReadByte;
 if Integer(RotByte) > Ord(High(TRotateSense))
 then Rotation:= rtNone   { Invalid value - default to rtNone }
 else Rotation:= TRotateSense(RotByte);
 Stream.ReadPaddingValidation;
end;


end.

