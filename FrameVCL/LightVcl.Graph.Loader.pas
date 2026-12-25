UNIT LightVcl.Graph.Loader;

{=============================================================================================================
   2026.12.07
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
  Helps you load common file formats (GIF, JPG, BMP, PNG, WB1, RainDrop, JPG2K) from disk.
  LoadGraph is the main function.
  The functions will not fail if the input image is corrupted. Instead it will simply output the error to the log.
  This is useful if we want to process thousands of images at batch because we don't want to stop everytime we encounter a broken image.

  Speed
    The functions support WIC which is much faster that the classic VCL loading functions
    (for example for JPG, WIC is at least 8x faster than Delphi's JPG decoding function).

  External dependencies:
     * Jpeg2000 lib
     Undefine Jpg2000 if you don't want to download and compile those libraries. In this case, some functionality will not be available.

  TESTER:
     c:\Projects\Testers\gr LoadGraph\
     c:\Projects\LightSaber ImageResampler Test\
-------------------------------------------------------------------------------------------------------------}

{PNG: see this: http://talkdelphi.blogspot.com/2009_03_01_archive.html }
{todo: is it possible to extract the EXIF information from a jpeg file without loading the file in memory? }

{ OpenJpeg2000 statically links 32-bit COFF objects and has no 64-bit build, so JPEG 2000 is
  unavailable on Win64. The Jpg2000-conditional branches below already degrade gracefully:
  LoadGraph logs the reason and returns NIL, exactly as for any unsupported image. }
{$IFNDEF CPUX86}
  {$UNDEF Jpg2000}
{$ENDIF}

INTERFACE

USES
   Winapi.Wincodec, System.SysUtils, System.Math, System.Types, System.Classes,
   Vcl.Graphics, Vcl.Imaging.Jpeg, Vcl.Imaging.PngImage, Vcl.ExtCtrls, Vcl.Imaging.GIFImg,
   CCR.Exif;

CONST
   DelphiJpgQuality = 70; { Average image quality. Seems that 70 is indeed the best value }


{-------------------------------------------------------------------------------------------------------------
   MAIN FUNCTION
-------------------------------------------------------------------------------------------------------------}
 function  LoadGraph     (CONST FileName: string; ExifRotate: Boolean = True; UseWic: Boolean = True): TBitmap;  overload;
 function  LoadGraph     (CONST FileName: string; OUT FrameCount: Cardinal): TBitmap; overload;
 procedure LoadGraphToImg(CONST FileName: string; Image: TImage; ExifRotate: Boolean = True; UseWic: Boolean = TRUE);

{-------------------------------------------------------------------------------------------------------------
   VCL LOADERS
-------------------------------------------------------------------------------------------------------------}
 function  LoadFromResource    (CONST RsrcName: string): TJPEGImage;                                   { Load an image from a resource file }
 function  LoadTPicture        (CONST FileName: string): TPicture;                                     { Based on TPicture. Better than LoadGraph. }
 procedure LoadToTImage        (CONST FileName: string; ExifRotate: Boolean; Image: TImage);           { Loads a file directly into a TImage component }


{-------------------------------------------------------------------------------------------------------------
   SPECIFIC LOADERS
   These functions are based on VCL (which is slower than WIC)
-------------------------------------------------------------------------------------------------------------}
 {$IFDEF Jpg2000}
 function  LoadJ2K (CONST FileName: string): TBitmap; {$ENDIF}
 function  LoadJpg (CONST FileName: string; Scale: TJPEGScale= jsFullSize): TBitmap;
 function  LoadPNG (CONST FileName: string): TBitmap;                           overload;
 function  LoadGIF (CONST FileName: string): TBitmap;                           overload;  { Load GIF and convert it to BMP }
 function  LoadGIF (CONST FileName: string; OUT FrameCount: Cardinal): TBitmap; overload;
 procedure ReleaseGifCanvasDCs(GIF: TGIFImage);                                   { Thread safety: frees the canvas DCs that GIF.Bitmap creates. LoadGIF calls it }
 function  LoadWB1 (CONST FileName: string): TBitmap;
 function  LoadICO (CONST FileName: string): TBitmap;
 function  LoadEMF (CONST FileName: string): TBitmap;
 function  LoadBMP (CONST FileName: string): TBitmap;                                      { Loads a BMP and suppress error messages }

 // JPG THUMBNAIL LOADER
 function  ExtractThumbnailJpg(CONST FileName: string; ThumbWidth, ThumbHeight: integer; OUT ResolutionX, ResolutionY: Integer): TBitmap;                   { Extracts from a JPEG image using scaling. The scale is automatically chosen based on the original image size and required thumb size } { Old name: LoadJpgThumbnail }
 function  ExtractThumbnail   (CONST FileName: string; ThumbWidth: integer; OUT ResolutionX, ResolutionY: Integer; OUT FrameCount: Cardinal): TBitmap; overload; { Extracts the thumbnail from a gif, avi, jpg, png, etc file }
 function  ExtractThumbnail   (CONST FileName: string; ThumbWidth: Integer): TBitmap;   overload;

 function  loadGraphWic       (CONST FileName: string): TBitmap;                            { Supports: GIF, PNG, JPG. Use LoadGraph instead }

{-------------------------------------------------------------------------------------------------------------
   GRAY LOADERS
-------------------------------------------------------------------------------------------------------------}
 function  LoadGraphAsGrayScale(FileName: string): TBitmap;       overload;
 procedure LoadGraphAsGrayScale(FileName: string; BMP: TBitmap);  overload;


{-------------------------------------------------------------------------------------------------------------
   Image format utils
   DetectGraphSignature lives in LightCore.Graphics (RTL-only) — re-export here for back-compat.
-------------------------------------------------------------------------------------------------------------}
 function  CheckValidImage     (CONST FileName: string): Boolean;
 function  GetExif             (CONST FileName: string): TExifData;


IMPLEMENTATION

USES
   {$IFDEF Jpg2000}OpenJpeg2000Bitmap,{$ENDIF}
   Winapi.ActiveX,
   FastJpegDecHelper,
   LightVcl.Graph.Resize, LightCore.Graph.Loader.Resolution, LightVcl.Graph.UtilGray,
   LightVcl.Graph.Loader.WB1, LightVcl.Graph.RainShelter, LightCore.IO, LightCore.Graphics, LightVcl.Common.IO, LightVcl.Graph.FX.Rotate,
   LightCore.AppData, LightCore.LogTypes, LightVcl.Graph.GrabAviFrame, LightVcl.Graph.Bitmap;




{-------------------------------------------------------------------------------------------------------------
  IMAGE LOADERS

  Load image based on signature and not on file extension.
  Supported formats: GIF, JPG (+Exif), BMP, PNG, J2K, WB1

  Missing file and corrupt file are two different scenarios and the loaders answer them differently:
    * File NOT THERE   -> raises EFileNotFoundException. The caller asked for something that does not exist.
    * File there but BAD -> returns NIL and writes a line in the log. Guaranteed not to crash.
      The errors seen most often are EInvalidGraphic (JPEG error #53) and EReadError (Stream read error).
  A caller that prefers NIL to an exception must test FileExists itself first. TBkgImgLoader.ProcessFile
  (LightVcl.Graph.Loader.Thread.pas) does exactly that.

  The log line of a BAD file (logLoadFailure):
    * The file is not a valid image (EInvalidGraphic and its descendants: the WIC decoder, EJPEG, GIFException)
      -> a warning that never pops up the log window. A web page saved as .jpg is the user's data, not a fault of the program.
    * Anything else (locked file, no access, out of memory) -> an error, which pops up the log window when ShowLogOnError is TRUE.
-------------------------------------------------------------------------------------------------------------}


procedure logLoadFailure(E: Exception; CONST FileName: string);
begin
  if E is EInvalidGraphic
  then AppDataCore.LogWarn (E.ClassName+': '+ E.Message + ' - '+ FileName, laNever)
  else AppDataCore.LogError(E.ClassName+': '+ E.Message + ' - '+ FileName);
end;



{-------------------------------------------------------------------------------------------------------------
   LOAD WIC
-------------------------------------------------------------------------------------------------------------}

{ Uses Vcl.Graphics.TWICImage
  At least 8x faster than Delphi's JPG function
  Formats:
    Should work with: BMP, GIF, ICO, JPEG, PNG, TIF and Windows Media Photo
    Tested with animated GIF, PNG, JPG.
    Fails with JPEG2K, WB1
  Source: https://stackoverflow.com/questions/53382075/jpeg-to-bmp-conversion-takes-unreasonable-amount-of-time/53387410#53387410 }
function loadGraphWic(CONST FileName: string): TBitmap;   //Todo: test with BMP
VAR
   wic: TWICImage;
   NeedCoUninit: Boolean;
begin
  Result:= NIL;
  if NOT FileExists(FileName)
  then raise EFileNotFoundException.Create('Cannot load image. File not found: ' + FileName);

  { TWICImage uses IWICImagingFactory (COM). Worker threads (TParallel.For, TTask.Run)
    don't have COM initialized, causing silent failures or crashes on PNG/GIF/TIF files.
    CoInitialize returns S_OK or S_FALSE (both success, both need matching CoUninitialize). }
  NeedCoUninit:= Succeeded(CoInitialize(NIL));
  TRY
    wic := TWICImage.Create;
    TRY

      TRY
        wic.LoadFromFile(FileName);
      EXCEPT
        on E: Exception do
         begin
          { Don't crash on invalid images. Show the problem in log }
          logLoadFailure(E, FileName);
          EXIT(NIL);
         end;
      END;

      Result := TBitmap.Create;
      TRY
        Result.Assign(wic);
      EXCEPT
        on E: Exception do
         begin
          logLoadFailure(E, FileName);
          FreeAndNil(Result);
         end;
      END;

    FINALLY
      FreeAndNil(wic);
    END;
  FINALLY
    if NeedCoUninit
    then CoUninitialize;
  END;
end;



//ToDo: open JPG in Wic and in JpegDecHelper. which one is faster?
function GetExif(CONST FileName: string): TExifData;
begin
 if NOT FileExists(FileName)
 then raise EFileNotFoundException.Create('Cannot load image. File not found: ' + FileName);

 // Prevents this issue: Cannot open file "D:\FTP\imageWilkinDriveway.jpg". The process cannot access the file because it is being used by another process.
 // The check is better to be done in LoadGraph: if (Result <> NIL) AND ExifRotate then
 // Delete this check here as soon as it is confirmed that check works!

 Result:= TExifData.Create;
 TRY
   Result.LoadFromGraphic(FileName);
 EXCEPT
   on E: Exception do     //todo 1: trap only specific exceptions
    begin
     FreeAndNil(Result);
     logLoadFailure(E, FileName);
    end;
 END;
end;


{-------------------------------------------------------------------------------------------------------------
  MAIN LOADER

  Supports:
     GIF, PNG, JPG, JPEG2K, BMP, WB1, TIF and Windows Media Photo

  Speed:
     Fast
     The only library better is \Third party packages\JpegTurbo\ but I have to deliver a DLL.

  Decoders:
     JPG: via AsmJpegDec wich is VERY fast compared with Delphi and WIC but it is not working with all jpeg images. In this case we fall back to WIC or the standard LoadGraph loader (WIC).
     GIF: via WIC
     PNG: via WIC

  Warning:
     Looks like WIC will convert all images to pf32. I tried it with a 8bit (grayscale) bitmap and it converted the image to pf32.
-------------------------------------------------------------------------------------------------------------}
function LoadGraph(CONST FileName: string; ExifRotate: Boolean = True; UseWic: Boolean = TRUE): TBitmap;
//todo 1: CAN I LOAD THE JPEG WITH WIC AND THEN REOPEN IT AND CHECK IF THERE IS EXIF INSIDE?
VAR Signature: Integer;
begin
  if NOT FileExists(FileName)
  then raise EFileNotFoundException.Create('Cannot load image. File not found: ' + FileName);

  TRY
   { Detect image by signature, not by extension }
   Signature:= DetectGraphSignature(FileName);
  EXCEPT
   on E: Exception do
    begin
     logLoadFailure(E, FileName);
     EXIT(NIL);       { Do not crash on failure }
    end;
  END;

  { Create the right type of loader }
  case Signature of
    { BMP}
    1 : Result:= LoadBMP(FileName); { Don't use WIC to load BMP files! For misterious reasons, WIC is terrible slow when loading bmp files! }
    { PNG}
    2 : if UseWic
        then Result:= loadGraphWic(FileName)
        else Result:= LoadPNG(FileName);
    { GIF}
    3 : if UseWic
        then Result:= loadGraphWic(FileName)
        else Result:= LoadGIF(FileName);
    { JPG}
    4 : begin
           Result:= FastJpegDecHelper.FastJpgDecode(FileName);
           if Result = NIL then { Not all jpegs are supported by JpegDecHelper. In this case we fall back to WIC or the standard LoadGraph loader (WIC). }
         {ToDo 1: is JpegDecHelper indeed faster than WIC? }
           if UseWic
           then Result:= loadGraphWic(FileName)
           else Result:= LoadJpg(FileName);

         { Support for  EXIF Jpegs }
         if (Result <> NIL) AND ExifRotate then
          begin
            VAR ExifData:= GetExif(FileName);
            if ExifData <> NIL then    { GetExif returns NIL if the file has no EXIF or the parser failed. RotateExif asserts non-NIL. }
             TRY
               TRY
                 LightVcl.Graph.FX.Rotate.RotateExif(Result, ExifData);
               EXCEPT
                 on E: Exception do      { No memory for the rotated copy of a large photo. Result can be half done }
                  begin
                   logLoadFailure(E, FileName);
                   FreeAndNil(Result);
                  end;
               END;
             FINALLY
               FreeAndNil(ExifData);
             END;
          end;
        end;

    { Jpeg2000 }
    {$IFDEF Jpg2000}
      5 : Result:= LoadJ2K(FileName);
    {$ELSE}
      5 : begin
            { Unit contract: never crash a batch operation. Log and return NIL like every other unsupported/corrupted-image path. }
            AppDataCore.LogError('Jpeg2000 not supported in this build (Jpg2000 not defined) - '+ FileName);
            Result:= NIL;
          end;
    {$ENDIF}

    { WB1}
    6 : Result:= LoadWB1(FileName);

    { RainDrop }
    7 : TRY
          Result:= TRainShelter.LoadBitmap(FileName);
          if Result = NIL        { No RainDrop header, or another version of it. TRainShelter does not raise and does not always log }
          then AppDataCore.LogWarn('LoadGraph: not a RainDrop file, or an unknown version of it - '+ FileName, laNever);
        EXCEPT
          on E: Exception do     { LoadBitmap raises on a damaged or cut file }
           begin
            logLoadFailure(E, FileName);
            Result:= NIL;
           end;
        END;
   else
     Result:= loadGraphWic(FileName);   { TIF or something else? }
  end;
end;


{ Use it for animated files }
function LoadGraph(CONST FileName: string; OUT FrameCount: Cardinal): TBitmap;                  { FrameCount is 0 in case of error (gif cannot be decoded) OR if the image is not a gif, 1 for static gifs, and >1 for animated gifs }
VAR Signature: Integer;
begin
 FrameCount:= 0;
 if NOT FileExists(FileName)
 then raise EFileNotFoundException.Create('Cannot load image. File not found: ' + FileName);

 TRY
   Signature:= DetectGraphSignature(FileName);                                                        { Detect image by signature, not by extension }
 EXCEPT
   on E: Exception do
    begin
     { A file that exists but cannot be read (locked, no access): log and return NIL, as the first overload does }
     logLoadFailure(E, FileName);
     EXIT(NIL);
    end;
 END;

 if Signature = 3
 then Result:= LoadGIF(FileName, FrameCount)
 else Result:= LoadGraph  (FileName, True);
end;



procedure LoadGraphToImg(CONST FileName: string; Image: TImage; ExifRotate: Boolean = True; UseWic: Boolean = TRUE);
begin
    Assert(Image <> NIL, 'LoadGraphToImg: Image is NIL');
    VAR BMP:= LoadGraph(FileName, ExifRotate, UseWic);
    TRY
      if BMP <> NIL
      then Image.Picture.Assign(BMP);
    FINALLY
      FreeAndNil(BMP);
    END;
end;


function LoadGraphAsGrayScale(FileName: string): TBitmap;
begin
  Result:= LoadGraph(FileName, FALSE, TRUE);
  if Result = NIL then EXIT;     { Image was corrupted or unsupported - LoadGraph already logged it }

  TRY
    if NOT HasGrayscalePalette(Result)
    then LightVcl.Graph.UtilGray.ConvertToGrayscale(Result);
  EXCEPT
    on E: Exception do
     begin
       logLoadFailure(E, FileName);
       FreeAndNil(Result);
     end;
  END;
end;


procedure LoadGraphAsGrayScale(FileName: string; BMP: TBitmap);
begin
  Assert(BMP <> NIL);
  VAR Temp:= LoadGraph(FileName, FALSE, TRUE);
  if Temp = NIL then EXIT;       { Image was corrupted or unsupported - leave BMP untouched }

  TRY
    if NOT HasGrayscalePalette(Temp)
    then LightVcl.Graph.UtilGray.ConvertToGrayscale(Temp);
    BMP.Assign(Temp);
  FINALLY
    FreeAndNil(Temp);
  END;
end;



(*
{ Same as the 'standard' LoadGraph but it uses the special LoadJpg function for JPGs in order to retrieve the EXIF information.
  Use it when you need exif info from JPEG files, but there could also be other files there. }
function LoadGraph(CONST FileName: string; OUT ExifData: TExifData): TBitmap;
VAR Signature: Integer;
begin
 if NOT FileExists(FileName)
 then raise EFileNotFoundException.Create('Cannot load image. File not found: ' + FileName);
 Signature:= DetectGraphSignature(FileName);                                     { Detect image by signature, not by extension }

 if Signature = 4
 then
  begin
   Result:= LoadJpgBorland(FileName, ExifRotate, jsFullSize);
   { Support for EXIF Jpegs }
   if ExifRotate then
    begin
     ExifData:= GetExif(FileName);
     cGraphics.RotateExif(Result, ExifData);
    end;
  end
 else
    Result:= LoadGraph(FileName, True);
end;
*)






{--------------------------------------------------------------------------------------------------
   VCL LOADERS
   note: TImage.LoadFromFile supports JPG2K (confirm that)
--------------------------------------------------------------------------------------------------}

{ Loads a file directly into a TImage component }
procedure LoadToTImage(CONST FileName: string; ExifRotate: Boolean; Image: TImage);
VAR BMP: TBitmap;
begin
 Assert(Image <> NIL, 'LoadToTImage: Image is NIL');
 BMP:= LoadGraph(FileName, ExifRotate);
 TRY
   if BMP <> NIL
   then Image.Picture.Bitmap.Assign(BMP);
 FINALLY
   FreeAndNil(BMP);
 end;
end;



{ Uses TPicture's facilities to load the image.
  Does not support Jpg2K.
  Takes less RAM than LoadGraph but it is slower. }
function LoadTPicture(CONST FileName: string): TPicture;
begin
 if NOT FileExists(FileName)
 then raise EFileNotFoundException.Create('Cannot load image. File not found: ' + FileName);
 Result:= TPicture.Create;
 TRY
   Result.LoadFromFile(FileName);
 EXCEPT
   on E: Exception do     //todo 1: trap only specific exceptions
    begin
     logLoadFailure(E, FileName);
     FreeAndNil(Result);    { Don't crash on invalid images }
    end;
 end;
end;



{ Load a JPG image from a resource file }
function LoadFromResource(CONST RsrcName: string): TJPEGImage;
VAR
   Stream: TStream;
begin
 Result := TJPEGImage.Create;
 TRY
  Stream := TResourceStream.Create(HInstance, RsrcName, RT_RCDATA);
  TRY
    Result.LoadFromStream(Stream);
  FINALLY
    FreeAndNil(Stream);
  END;

 EXCEPT
  FreeAndNil(Result);
  RAISE;
 END;
end;




{--------------------------------------------------------------------------------------------------
   LOAD THUMBANAIL
--------------------------------------------------------------------------------------------------}

{ Extracts the thumbnail from a gif, avi, jpg, png, etc file. Very fast!
  If the file is animated it extracts the frame from the middle of the animation.

  The scale is automatically chosen based on the original image size and required thumb size.
  The higher the scaling factor, the faster the loading time.

  Exif:
     The image will be automatically rotated according to the EXIF data

  Parameters:
     ThumbWidth is the desired size of the thumbnail. Small images will actually be resized up if they are smaller than ThumbWidth.
     ResolutionX, ResolutionY returns the ORIGINAL resolution (before thumbnail)
     Log can be NIL

  Result:
     Returns the thumbnail or NIL in case of failure.
} // old name: LoadJpgThumbnail
function ExtractThumbnailJpg(CONST FileName: string; ThumbWidth, ThumbHeight: Integer; OUT ResolutionX, ResolutionY: Integer): TBitmap;
VAR
   JpgLoader: TJpegImageEx;

  { SizeDecrease = how many times the picture is larger than the thumbnail }
  procedure setScale(SizeDecrease: Double);
  begin
   case trunc(SizeDecrease) of
     0..1: JpgLoader.Scale:= jsFullSize;
     2..3: JpgLoader.Scale:= jsHalf;
     4..7: JpgLoader.Scale:= jsQuarter;
   else
     JpgLoader.Scale:= jsEighth;
   end;
  end;

begin
 if NOT FileExists(FileName)
 then raise EFileNotFoundException.Create('Cannot load image. File not found: ' + FileName);

 JpgLoader:= TJpegImageEx.Create;
 TRY
   // Autodetect the best Scale factor
   LightCore.Graph.Loader.Resolution.GetImageRes(FileName, ResolutionX, ResolutionY);
   if (ResolutionX < 0) OR  (ResolutionY < 0)  then EXIT(NIL);

   if ThumbHeight= -1
   then setScale(ResolutionX/ThumbWidth)
   else setScale(min(ResolutionX/ThumbWidth, ResolutionY/ThumbHeight));

   TRY
     JpgLoader.LoadFromFile(FileName);
   EXCEPT
     on E: Exception do  { Don't crash on invalid images }   //todo: trap only specific exceptions
      begin
       logLoadFailure(E, FileName);
       EXIT(NIL);
      end;
   END;

   { A photo that RotateExif turns by 90 degrees: its height becomes the width of the thumbnail. The picture is decoded later (Result.Assign), so the new scale costs nothing }
   if (ThumbHeight= -1)
   AND (JpgLoader.ExifData.Orientation in [toLeftTop, toRightTop, toRightBottom, toLeftBottom])
   then setScale(ResolutionY/ThumbWidth);

   // We don't want small or huge images
   if (JpgLoader.Width <= 0) or (JpgLoader.Width  > 32768)
   or (JpgLoader.Height<= 0) or (JpgLoader.Height > 32768)
   then Exit(NIL);

   // We have the thumbnail but it might not have the EXACT size we specified in the ExtractThumbnailJpg so we resize one more time
   Result:= TBitmap.Create;
   TRY
     Result.HandleType:= bmDIB;
     Result.Assign(JpgLoader);  // This is where the (decoding) time is actually wasted.

     // Rotate EXIF
     LightVcl.Graph.FX.Rotate.RotateExif(Result, JpgLoader.ExifData);

     { The height comes from the picture as it is now: ResolutionX and ResolutionY are the size before the EXIF rotation, so a portrait photo would get the height of a landscape one }
     if ThumbHeight= -1
     then StretchProport(Result, ThumbWidth)
     else StretchProport(Result, ThumbWidth, ThumbHeight);   { Pure fit. SmartStretch's auto-detect mode would return up to 10% more than the box }
   EXCEPT
     on E: Exception do      { Don't crash on invalid images }   //todo: trap only specific exceptions
      begin
       logLoadFailure(E, FileName);
       FreeAndNil(Result);
      end;
   END;

 FINALLY
   FreeAndNil(JpgLoader);
 end;
end;


{-------------------------------------------------------------------------------
   Like ExtractThumbnailJpg, but for any format, and the Height is ignored:
   the thumbnail is proportionally stretched to fit the size given by ThumbWidth.

   Called on Playlist.DrawCell or Playlist.Click
-------------------------------------------------------------------------------}
function ExtractThumbnail(const FileName: string; ThumbWidth: integer; OUT ResolutionX, ResolutionY: Integer; OUT FrameCount: Cardinal): TBitmap;
begin
 if NOT FileExists(FileName)
 then raise EFileNotFoundException.Create('Cannot load image. File not found: ' + FileName);
 FrameCount:= 1;   // 1 for: jpeg, png, normal gif, bmp

 if IsVideo(FileName)    // Show placeholder
 then
   begin
    Result:= LightVcl.Graph.GrabAviFrame.GetVideoPlayerLogo;
    FrameCount:= 2;   { 2 means "animated". The video is not opened here, so its real frame count is unknown. Every real video has more than one frame, so 2 is right for all of them: keep it }
   end
 else
   if IsGIF(FileName)                          // Load first frame (works for both static and animated GIFs)
   then Result:= LoadGIF(FileName, FrameCount)
   else
     if IsJpg(FileName)
     then
       begin
        Result:= ExtractThumbnailJpg(FileName, ThumbWidth, -1, ResolutionX, ResolutionY); // This will do "RotateEXIF"
        if Result <> NIL
        then EXIT;     // Jpegs are special because a thumbnail was already generated for them by ExtractThumbnailJpg. So, we do no further processing

        { The extension says JPEG but the JPEG decoder refused the bytes. The file can be another format
          with a wrong extension (a PNG named .jpg). LoadGraph picks the decoder by the file signature;
          a file it cannot read either gives NIL, and the block below sets FrameCount 0. }
        Result:= LoadGraph(FileName, TRUE);
       end
     else
       Result:= LoadGraph(FileName, TRUE);

 { GET RESOLUTION }
 if  (Result<> NIL)
 AND (Result.Height > 0)
 AND (Result.Width  > 0)
 then
   begin
     // Get resolution before we resize !!!
     ResolutionX:= Result.Width;
     ResolutionY:= Result.Height;

     // Resize
     TRY
       StretchProport(Result, ThumbWidth);
     EXCEPT
       on E: Exception do      { A thumbnail that is too large (a very tall, narrow picture) or no memory }
        begin
         logLoadFailure(E, FileName);
         FreeAndNil(Result);
        end;
     END;
   end;

 if (Result = NIL)
 OR (Result.Height < 1)
 OR (Result.Width  < 1)
 then
   begin
     ResolutionX:= -1;
     ResolutionY:= -1;
     FrameCount:= 0;     { 0 = extraction error in ConvertGIF. 1= static gif/jpg. >1= animated gif }
   end;
end;


{ Like the ExtractThumbnail overload above, but it does not return the original image resolution }
function ExtractThumbnail(CONST FileName: string; ThumbWidth: Integer): TBitmap;
VAR ResolutionX, ResolutionY: Integer;
    FrameCount: Cardinal;
begin
 Result:= ExtractThumbnail(FileName, ThumbWidth, ResolutionX, ResolutionY, FrameCount);
end;







{---------------------------------------------------------------------------------------------------
   LOAD JPG
----------------------------------------------------------------------------------------------------
   Speed:
      This function is too slow. Use WIC instead. A 1.44MB jpeg file takes 4.2 seconds to load.
   Thumbnail:
      The function can load the JPEG at a reduced scale with 'Scale'
   Exif:
       The image is automatically rotated if RotateExif is true.
       The Exif data is output to ExifData. You MUST free the object after using the function!
---------------------------------------------------------------------------------------------------}

function LoadJpg(CONST FileName: string; Scale: TJPEGScale = jsFullSize): TBitmap;
VAR
   JPG: TJpegImage;
begin
 if NOT FileExists(FileName)
 then raise EFileNotFoundException.Create('Cannot load image. File not found: ' + FileName);

 JPG:= TJpegImage.Create;
 TRY
   TRY
     JPG.Scale:= Scale;           // jsFullSize, jsHalf, jsQuarter, jsEighth
     JPG.LoadFromFile(FileName);
   EXCEPT
     on E: Exception do  { Don't crash on invalid images }   //todo: trap only specific exceptions
      begin
       logLoadFailure(E, FileName);
       FreeAndNil(JPG);
       EXIT(NIL);
      end;
   END;

   // We don't want small or huge images
   if (JPG.Width <= 0) or (JPG.Width  > 32768)
   or (JPG.Height<= 0) or (JPG.Height > 32768)
   then Exit(NIL);

   Result:= TBitmap.Create;
   TRY
     Result.PixelFormat:= pf24bit;  //? necessary or is default 24?
     Result.HandleType := bmDIB;
     Result.Assign(JPG);  // This takes 4 sec
   EXCEPT
     on E: Exception do  { Don't crash on invalid images }   //todo: trap only specific exceptions
      begin
       logLoadFailure(E, FileName);
       FreeAndNil(Result);
      end;
   end;

 FINALLY
   FreeAndNil(JPG);
 end;
end;







{$IFDEF Jpg2000}
function LoadJ2K(CONST FileName: string): TBitmap;
VAR JP2: TJpeg2000Bitmap;
begin
 if NOT FileExists(FileName)
 then raise EFileNotFoundException.Create('Cannot load image. File not found: ' + FileName);

 JP2:= TJpeg2000Bitmap.Create;
 TRY

   TRY
     // JP2.Scale:= Scale;           // jsFullSize, jsHalf, jsQuarter, jsEighth
     JP2.LoadFromFile(FileName);
   EXCEPT
     on E: Exception do  { Don't crash on invalid images }   //todo: trap only specific exceptions
      begin
       logLoadFailure(E, FileName);
       FreeAndNil(JP2);
       EXIT(NIL);
      end;
   end;

   if (JP2.Width <= 0) or (JP2.Width  > 32768)
   or (JP2.Height<= 0) or (JP2.Height > 32768)
   then Exit(NIL);

   Result:= TBitmap.Create;
   TRY
     Result.Assign(JP2)
   EXCEPT
     on E: Exception do  { Don't crash on invalid images }   //todo: trap only specific exceptions
      begin
       logLoadFailure(E, FileName);
       FreeAndNil(Result);
      end;
   end;

 FINALLY
   FreeAndNil(JP2);
 end;
end;
{$ENDIF}





{--------------------------------------------------------------------------------------------------
   LOAD GIF
--------------------------------------------------------------------------------------------------}

function LoadGIF(CONST FileName: string): TBitmap;           { Load GIF and convert it to BMP }
var Dummy: Cardinal;
begin
 Result:= LoadGIF(FileName, Dummy);
end;


{ When the first frame is transparent or smaller than the GIF, TGIFImage.GetBitmap draws it on GIF.Bitmap.Canvas, and the
  draw also gives Images[0].Bitmap.Canvas a DC. LoadGIF frees the GIF on the BioniX thumbnail worker, and a worker must
  not free a canvas that owns a DC (see LightVcl.Graph.Bitmap.ReleaseCanvasDC), so this frees both DCs under the canvas lock.
  Call it BEFORE assigning GIF to another TBitmap: after the Assign the two share one image, and ReleaseCanvasDC would copy it.
  Known limit: the draw inside GetBitmap itself runs without the canvas lock, because the VCL creates GIF.Bitmap there. }
procedure ReleaseGifCanvasDCs(GIF: TGIFImage);

  procedure ReleaseDC(BMP: TBitmap);
  begin
    BMP.Canvas.Lock;
    TRY
      { No DC = nothing to free. The test also skips the copy that ReleaseCanvasDC makes of a shared image:
        when the first frame is opaque and full size, GetBitmap shares Images[0].Bitmap's image with GIF.Bitmap }
      if BMP.Canvas.HandleAllocated
      then ReleaseCanvasDC(BMP);
    FINALLY
      BMP.Canvas.Unlock;
    END;
  end;

begin
  if GIF = NIL
  then raise Exception.Create('ReleaseGifCanvasDCs: GIF parameter cannot be nil');

  if GIF.Bitmap = NIL then EXIT;   { Empty GIF }
  ReleaseDC(GIF.Bitmap);

  if (GIF.Images.Count > 0) AND (GIF.Images[0].Bitmap <> NIL)   { TGIFFrame.GetBitmap returns NIL for an empty frame }
  then ReleaseDC(GIF.Images[0].Bitmap);
end;


{ Load GIF and convert it to BMP.
  It also returns the number of frames }
function LoadGIF(CONST FileName: string; OUT FrameCount: Cardinal): TBitmap;
VAR GIF: TGIFImage;
begin
 if NOT FileExists(FileName)
 then raise EFileNotFoundException.Create('Cannot load image. File not found: ' + FileName);

 Result:= NIL;
 FrameCount:= 0;   { 0 means error. Do not change this value. bxWallpaper relies on it to detect if the frame count was extracted (FrameCount>0) or not (FrameCount= 0) }

 GIF:= TGIFImage.Create;
 TRY

   TRY
     GIF.LoadFromFile(FileName);    { This takes ~12sec for a 50MB GIF }
   EXCEPT
     on E: Exception do  { Don't crash on invalid images }   //todo: trap only specific exceptions
      begin
       logLoadFailure(E, FileName);
       FreeAndNil(GIF);
       EXIT(NIL);
      end;
   END;

   // We don't want small or huge images
   if (gif.Width <= 0) or (gif.Width  > 32768)
   or (gif.Height<= 0) or (gif.Height > 32768)
   then Exit(NIL);

   Result:= TBitmap.Create;
   TRY
     ReleaseGifCanvasDCs(GIF);      { Runs on the BioniX thumbnail worker. Must come before the Assign }
     Result.Assign(GIF);
     FrameCount:= Gif.Images.Count; { This returns 1 for static images }
   EXCEPT
     on E: Exception do  { Don't crash on invalid images }   //todo: trap only specific exceptions
      begin
       logLoadFailure(E, FileName);
       FreeAndNil(Result);
      end;
   end;

 FINALLY
   FreeAndNil(GIF);
 end;
end;






{--------------------------------------------------------------------------------------------------
   LOAD PNG
--------------------------------------------------------------------------------------------------}
TYPE
  TPNGObject= class(TPNGImage);

function LoadPNG(CONST FileName: string): TBitmap;
VAR PNG: TPNGObject;
begin
 if NOT FileExists(FileName)
 then raise EFileNotFoundException.Create('Cannot load image. File not found: ' + FileName);

 PNG:= TPNGObject.Create;
 TRY

   TRY
     PNG.LoadFromFile(FileName);
   EXCEPT
     on E: Exception do  { Don't crash on invalid images }   //todo: trap only specific exceptions
      begin
       logLoadFailure(E, FileName);
       FreeAndNil(PNG);
       EXIT(NIL);
      end;
   end;

   // We don't want small or huge images
   if (PNG.Width <= 0) or (PNG.Width  > 32768)
   or (PNG.Height<= 0) or (PNG.Height > 32768)
   then Exit(NIL);

   Result:= TBitmap.Create;
   TRY
     { TPngImage.AssignTo draws the picture through Result.Canvas, so the canvas DC stays behind (c:\Delphi\Delphi 13\source\vcl\Vcl.Imaging.pngimage.pas).
       Can run on a worker thread: see LightVcl.Graph.Bitmap.ReleaseCanvasDC. }
     Result.Canvas.Lock;
     TRY
       TRY
         Result.Assign(PNG);
       FINALLY
         ReleaseCanvasDC(Result);
       END;
     FINALLY
       Result.Canvas.Unlock;
     END;
   EXCEPT
     on E: Exception do  { Don't crash on invalid images }   //todo: trap only specific exceptions
      begin
       logLoadFailure(E, FileName);
       FreeAndNil(Result);
      end;
   end;

 FINALLY
   FreeAndNil(PNG);
 end;
end;


(*procedure LoadPNG(CONST FileName: string; BMP: TBitmap);   { The BMP object must exist }
VAR PNG: TPNGObject;
begin
 if not fileexists(FileName) then raise__;
 PNG:= TPNGObject.Create;
 TRY
  TRY

   TRY
     PNG.LoadFromFile(FileName);
   except_
     EXIT(NIL);    { Don't crash on invalid images }
   end;

   { if (PNG.Width < 1) OR (PNG.Width >= 32768)
     OR (PNG.Height< 1) OR (PNG.Height >= 32768)
     then EXIT(NIL); }
   BMP.Assign(PNG)

   EXCEPT
     on E: Exception do  { Don't crash on invalid images }   //todo: trap only specific exceptions
      begin
       logLoadFailure(E, FileName);
       FreeAndNil(Result_);
      end;
   END;
 FINALLY
   FreeAndNil(PNG);
 end;
end; *)




{-------------------------------------------------------------------------------------------------------------
   LOAD OTHERS
-------------------------------------------------------------------------------------------------------------}
{ Loads a BMP and suppress error messages }
function LoadBMP(CONST FileName: string): TBitmap;
begin
  if NOT FileExists(FileName)
  then raise EFileNotFoundException.Create('Cannot load image. File not found: ' + FileName);

  Result:= TBitmap.Create;
  TRY
    Result.LoadFromFile(FileName);
   EXCEPT
     on E: Exception do  { Don't crash on invalid images }   //todo: trap only specific exceptions
      begin
       logLoadFailure(E, FileName);
       FreeAndNil(Result);
       EXIT(NIL);
      end;
   end;

  if (Result.Width< 1)
  OR (Result.Height< 1)
  then FreeAndNil(Result);
end;


function LoadEMF(CONST FileName: string): TBitmap;                                          { Converts an Enhanced Metafile (EMF) to BMP }
VAR Metafile: TMetafile;
begin
  if NOT FileExists(FileName)
  then raise EFileNotFoundException.Create('Cannot load image. File not found: ' + FileName);
  Result:= NIL;

  Metafile := TMetaFile.Create;
  TRY

    TRY
      Metafile.LoadFromFile(FileName);
    EXCEPT
      on E: Exception do  { Don't crash on invalid images }   //todo: trap only specific exceptions
       begin
        logLoadFailure(E, FileName);
        EXIT(NIL);
       end;
    END;

    Result:= TBitmap.Create;
    TRY
      Result.Height:= Metafile.Height;
      Result.Width := Metafile.Width;
      Result.Canvas.Lock;   { Can run on a worker thread: see LightVcl.Graph.Bitmap.ReleaseCanvasDC }
      TRY
        TRY
          Result.Canvas.Draw(0, 0, Metafile);
        FINALLY
          ReleaseCanvasDC(Result);
        END;
      FINALLY
        Result.Canvas.Unlock;
      END;
    EXCEPT
      on E: Exception do  { Don't crash on invalid images }   //todo: trap only specific exceptions
       begin
        logLoadFailure(E, FileName);
        FreeAndNil(Result);
       end;
    END;

  FINALLY
    FreeAndNil(Metafile);
  END;
end;


function LoadWB1(CONST FileName: string): TBitmap;
VAR WB1: LightVcl.Graph.Loader.WB1.TWb1Obj;
begin
 if NOT FileExists(FileName)
 then raise EFileNotFoundException.Create('Cannot load image. File not found: ' + FileName);

 WB1:= TWb1Obj.Create;
 TRY

   TRY
     if NOT WB1.LoadFromFile(FileName) then
      begin
       AppDataCore.LogWarn('LoadWB1: not a WB1 file - '+ FileName, laNever);
       EXIT(NIL);
      end;
   EXCEPT
     on E: Exception do  { Don't crash on invalid images }   //todo: trap only specific exceptions
      begin
       logLoadFailure(E, FileName);
       FreeAndNil(WB1);
       EXIT(NIL);
      end;
   end;

   // We don't want small or huge images
   if (WB1.InternalJPG.Width <= 0) or (WB1.InternalJPG.Width  > 32768)
   or (WB1.InternalJPG.Height<= 0) or (WB1.InternalJPG.Height > 32768)
   then Exit(NIL);

   Result:= TBitmap.Create;
   TRY
     Result.Assign(WB1.InternalJPG)
   EXCEPT
     on E: Exception do  { Don't crash on invalid images }   //todo: trap only specific exceptions
      begin
       logLoadFailure(E, FileName);
       FreeAndNil(Result);
      end;
   end;

 FINALLY
   FreeAndNil(WB1);
 end;
end;


function LoadICO(CONST FileName: string): TBitmap;
VAR ICO1: TIcon;
begin
 if NOT FileExists(FileName)
 then raise EFileNotFoundException.Create('Cannot load image. File not found: ' + FileName);
 Result:= NIL;

 ICO1:= TIcon.Create;
 TRY

   TRY
     ICO1.LoadFromFile(FileName);
   EXCEPT
     on E: Exception do  { Don't crash on invalid images }   //todo: trap only specific exceptions
      begin
       logLoadFailure(E, FileName);
       FreeAndNil(ICO1);
       EXIT(NIL);
      end;
   end;

   Result:= TBitmap.Create;
   TRY
     { TIcon.AssignTo draws the icon through Result.Canvas. For an icon with an alpha channel its last step is a
       GetDIBits on Result.Canvas.Handle, so the canvas DC stays behind (c:\Delphi\Delphi 13\source\vcl\Vcl.Graphics.pas).
       Can run on a worker thread: see LightVcl.Graph.Bitmap.ReleaseCanvasDC. }
     Result.Canvas.Lock;
     TRY
       TRY
         Result.Assign(ICO1);
       FINALLY
         ReleaseCanvasDC(Result);
       END;
     FINALLY
       Result.Canvas.Unlock;
     END;
   EXCEPT
     on E: Exception do  { Don't crash on invalid images }   //todo: trap only specific exceptions
      begin
       logLoadFailure(E, FileName);
       FreeAndNil(Result);
      end;
   end;

 FINALLY
   FreeAndNil(ICO1);
 end;
end;






{-------------------------------------------------------------------------------------------------------------
   CheckValidImage
-------------------------------------------------------------------------------------------------------------}
function CheckValidImage (CONST FileName: string): Boolean;
VAR BMP: TBitmap;
begin
  BMP:= LoadGraph(FileName, True);
  Result := BMP <> NIL;
  FreeAndNil(BMP);
end;


{ Not tested!
  Also see: http://smatters.com/dcraw/  }
function DetectGraphSignatureWIC(const WIC: TWICImage): string;
begin
  Assert(WIC <> NIL, 'DetectGraphSignatureWIC: WIC is NIL');
  Result:= '';

  case WIC.ImageFormat of
    wifBmp     : Result := 'Bitmap';
    wifPng     : Result := 'PNG';
    wifJpeg    : Result := 'JPEG';
    wifGif     : Result := 'GIF';
    wifTiff    : Result := 'TIFF';
    wifWMPhoto : Result := 'JPEG XR';
    wifOther   :
    begin
      if GUIDToString(WIC.EncoderContainerFormat) = GUIDToString(GUID_ContainerFormatIco)
      then Result := 'Icon'
      else Result := 'other';
    end;
  end;
end;



end.
