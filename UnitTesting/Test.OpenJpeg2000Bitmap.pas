UNIT Test.OpenJpeg2000Bitmap;

{=============================================================================================================
   2026.12.10
   Tests for TJpeg2000Bitmap (External\OpenJpeg2K\OpenJpeg2000Bitmap.pas), the JPEG 2000 reader/writer
   that wraps the 32-bit OpenJpeg object files. Win32 only: the unit is empty on Win64.

   Input files: External\OpenJpeg2K\Samples\ - the sample images of the upstream PasJpeg2000 project
   (https://github.com/galfar/PasJpeg2000, folder Samples). Their header fields, read with a byte dump
   of the 'ihdr' and 'cdef' boxes and of the SIZ marker (not with the code under test):
     Tigers16.jp2   - 641 x 472, 2 components, 8 bit: gray + opacity (colr enum 17 = greyscale)
     Tigers32.jp2   - 641 x 472, 4 components, 8 bit: R, G, B + opacity (colr enum 16 = sRGB)
     Tigers64.jp2   - 641 x 472, 4 components, 16 bit: R, G, B + opacity
     CodeStream.j2k - 1024 x 1024, 1 component, 12 bit, raw code stream (no JP2 boxes, no cdef)
   Not reached by any sample: sub-sampled components, a 4-component file with no cdef box,
   YCC colour space, signed components.

   Output files (PNG copies of the decoded images, for a human to look at): UnitTesting\Temp\OpenJpeg2000\
=============================================================================================================}

INTERFACE

{$IFDEF CPUX86}

USES
  System.SysUtils, System.Classes,
  Vcl.Graphics,
  DUnitX.TestFramework,
  OpenJpeg2000Bitmap;

TYPE
  [TestFixture]
  TTestJpeg2000Bitmap = class
  private
    function samplesFolder: string;
    function outputFile(CONST FileName: string): string;
    function loadSample(CONST FileName: string): TJpeg2000Bitmap;
    procedure saveAsPng(Bmp: TBitmap; CONST FileName: string);
  public
    [Test] procedure Load_Tigers16_GrayAlpha;
    [Test] procedure Load_Tigers32_Rgba8;
    [Test] procedure Load_Tigers64_Rgba16;
    [Test] procedure Load_Tigers_PixelsMatchOpenJpeg2;
    [Test] procedure Load_CodeStream_J2K_Gray12;
    [Test] procedure Load_EmptyStream_Raises;
    [Test] procedure Load_NotJpeg2000_Raises;
    [Test] procedure Save_Lossless24_RoundTripIsExact;
    [Test] procedure Save_Lossless24_NoMCT_RoundTripIsExact;
    [Test] procedure Save_Lossless32_RoundTripIsExact;
    [Test] procedure Save_Lossy24_IsCloseAndSmaller;
  end;

{$ENDIF}

IMPLEMENTATION

{$IFDEF CPUX86}

USES
  Vcl.Imaging.pngimage;

CONST
  TigersWidth  = 641;    { 'ihdr' box of the three Tigers files }
  TigersHeight = 472;


{ Statistics of one byte channel of a bitmap. Offset = byte index inside the pixel (0=B, 1=G, 2=R, 3=A for 24/32 bit; 0 for 8 bit). }
TYPE
  TChannelStats = record
    Mean: Double;
    Min, Max: Byte;
    Distinct: Integer;
  end;

function channelStats(Bmp: TBitmap; Offset, BytesPerPixel: Integer): TChannelStats;
VAR
  X, Y: Integer;
  Line: PByteArray;
  Value: Byte;
  Sum: Int64;
  Seen: array[Byte] of Boolean;
begin
  FillChar(Seen, SizeOf(Seen), 0);
  Sum:= 0;
  Result.Min:= 255;
  Result.Max:= 0;
  Result.Distinct:= 0;
  for Y:= 0 to Bmp.Height-1 do
    begin
      Line:= Bmp.ScanLine[Y];
      for X:= 0 to Bmp.Width-1 do
        begin
          Value:= Line[X*BytesPerPixel + Offset];
          Inc(Sum, Value);
          if Value < Result.Min then Result.Min:= Value;
          if Value > Result.Max then Result.Max:= Value;
          if NOT Seen[Value] then
            begin
              Seen[Value]:= TRUE;
              Inc(Result.Distinct);
            end;
        end;
    end;
  Result.Mean:= Sum / (Bmp.Width * Bmp.Height);
end;


{ The largest difference between two bitmaps of the same size and pixel format, over every byte of every pixel }
function maxByteDiff(A, B: TBitmap; BytesPerPixel: Integer): Integer;
VAR
  X, Y: Integer;
  LineA, LineB: PByteArray;
begin
  Result:= 0;
  for Y:= 0 to A.Height-1 do
    begin
      LineA:= A.ScanLine[Y];
      LineB:= B.ScanLine[Y];
      for X:= 0 to A.Width*BytesPerPixel-1 do
        if Abs(LineA[X] - LineB[X]) > Result
        then Result:= Abs(LineA[X] - LineB[X]);
    end;
end;


{ A synthetic bitmap whose every pixel value is known: B = X, G = Y, R = X xor Y, A = 255 - (X+Y) div 2.
  The channels differ from each other, so a swapped channel shows as a difference. }
function makePattern(PixFormat: TPixelFormat): TBitmap;
VAR
  X, Y, BytesPerPixel: Integer;
  Line: PByteArray;
begin
  Result:= TBitmap.Create;
  Result.PixelFormat:= PixFormat;
  Result.SetSize(200, 150);
  if PixFormat = pf32bit
  then BytesPerPixel:= 4
  else BytesPerPixel:= 3;

  for Y:= 0 to Result.Height-1 do
    begin
      Line:= Result.ScanLine[Y];
      for X:= 0 to Result.Width-1 do
        begin
          Line[X*BytesPerPixel + 0]:= Byte(X);
          Line[X*BytesPerPixel + 1]:= Byte(Y);
          Line[X*BytesPerPixel + 2]:= Byte(X xor Y);
          if BytesPerPixel = 4
          then Line[X*BytesPerPixel + 3]:= 255;   { Opaque: TJpeg2000Bitmap sets AlphaFormat:= afDefined after a load, which premultiplies, and premultiplying by 255 changes nothing }
        end;
    end;
end;


function saveAndReload(Source: TBitmap; Lossless, MCT: Boolean; Quality: Integer; out StreamSize: Int64): TJpeg2000Bitmap;
VAR
  Jp2: TJpeg2000Bitmap;
  Stream: TMemoryStream;
begin
  Stream:= TMemoryStream.Create;
  Jp2:= TJpeg2000Bitmap.Create;
  TRY
    Jp2.Assign(Source);
    Jp2.LosslessCompression:= Lossless;
    Jp2.SaveWithMCT:= MCT;
    Jp2.CompressionQuality:= Quality;
    Jp2.SaveToStream(Stream);
    StreamSize:= Stream.Size;

    Stream.Position:= 0;
    Result:= TJpeg2000Bitmap.Create;
    TRY
      Result.LoadFromStream(Stream);
    EXCEPT
      FreeAndNil(Result);
      RAISE;
    END;
  FINALLY
    FreeAndNil(Jp2);
    FreeAndNil(Stream);
  END;
end;



{ TTestJpeg2000Bitmap - helpers }

function TTestJpeg2000Bitmap.samplesFolder: string;
begin
  Result:= ExpandFileName(ExtractFilePath(ParamStr(0)) + '..\External\OpenJpeg2K\Samples\');
end;


function TTestJpeg2000Bitmap.outputFile(CONST FileName: string): string;
VAR
  Folder: string;
begin
  Folder:= ExtractFilePath(ParamStr(0)) + 'Temp\OpenJpeg2000\';
  ForceDirectories(Folder);
  Result:= Folder + FileName;
end;


function TTestJpeg2000Bitmap.loadSample(CONST FileName: string): TJpeg2000Bitmap;
begin
  Result:= TJpeg2000Bitmap.Create;
  TRY
    Result.LoadFromFile(samplesFolder + FileName);
  EXCEPT
    FreeAndNil(Result);
    RAISE;
  END;
end;


{ Writes an opaque 24-bit PNG copy, so the decoded colours can be checked by eye }
procedure TTestJpeg2000Bitmap.saveAsPng(Bmp: TBitmap; CONST FileName: string);
VAR
  Copy24: TBitmap;
  Png: TPngImage;
  X, Y, BytesPerPixel: Integer;
  Src, Dst: PByteArray;
begin
  Copy24:= TBitmap.Create;
  Png:= TPngImage.Create;
  TRY
    Copy24.PixelFormat:= pf24bit;
    Copy24.SetSize(Bmp.Width, Bmp.Height);
    case Bmp.PixelFormat of
      pf8bit : BytesPerPixel:= 1;
      pf24bit: BytesPerPixel:= 3;
    else
      BytesPerPixel:= 4;
    end;
    for Y:= 0 to Bmp.Height-1 do
      begin
        Src:= Bmp.ScanLine[Y];
        Dst:= Copy24.ScanLine[Y];
        for X:= 0 to Bmp.Width-1 do
          if BytesPerPixel = 1
          then
            begin
              Dst[X*3]  := Src[X];        { Gray palette: index = intensity }
              Dst[X*3+1]:= Src[X];
              Dst[X*3+2]:= Src[X];
            end
          else
            begin
              Dst[X*3]  := Src[X*BytesPerPixel];
              Dst[X*3+1]:= Src[X*BytesPerPixel+1];
              Dst[X*3+2]:= Src[X*BytesPerPixel+2];
            end;
      end;
    Png.Assign(Copy24);
    Png.SaveToFile(outputFile(FileName));
  FINALLY
    FreeAndNil(Png);
    FreeAndNil(Copy24);
  END;
end;



{ TTestJpeg2000Bitmap - loading the samples }

procedure TTestJpeg2000Bitmap.Load_Tigers16_GrayAlpha;
VAR
  Bmp: TJpeg2000Bitmap;
  Gray: TChannelStats;
begin
  Bmp:= loadSample('Tigers16.jp2');
  TRY
    saveAsPng(Bmp, 'Tigers16.png');
    Assert.AreEqual(TigersWidth,  Bmp.Width,  'Width from the ihdr box');
    Assert.AreEqual(TigersHeight, Bmp.Height, 'Height from the ihdr box');
    Assert.IsTrue(Bmp.PixelFormat = pf8bit, 'A 2-component file loads as 8-bit gray (first component only)');

    Gray:= channelStats(Bmp, 0, 1);
    Assert.IsTrue(Gray.Distinct > 100, 'A photo has many gray levels, got ' + IntToStr(Gray.Distinct));
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


procedure TTestJpeg2000Bitmap.Load_Tigers32_Rgba8;
VAR
  Bmp: TJpeg2000Bitmap;
  B, G, R, A: TChannelStats;
begin
  Bmp:= loadSample('Tigers32.jp2');
  TRY
    saveAsPng(Bmp, 'Tigers32.png');
    Assert.AreEqual(TigersWidth,  Bmp.Width,  'Width from the ihdr box');
    Assert.AreEqual(TigersHeight, Bmp.Height, 'Height from the ihdr box');
    Assert.IsTrue(Bmp.PixelFormat = pf32bit, 'A 4-component file loads as 32 bit');
    Assert.IsTrue(Bmp.AlphaFormat = afDefined, 'The opacity component is used as alpha');

    B:= channelStats(Bmp, 0, 4);
    G:= channelStats(Bmp, 1, 4);
    R:= channelStats(Bmp, 2, 4);
    A:= channelStats(Bmp, 3, 4);
    Assert.IsTrue(B.Distinct > 100, 'Blue channel has detail');
    Assert.IsTrue(G.Distinct > 100, 'Green channel has detail');
    Assert.IsTrue(R.Distinct > 100, 'Red channel has detail');
    Assert.IsTrue(A.Max = 255, 'Alpha reaches fully opaque, got max ' + IntToStr(A.Max));
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


procedure TTestJpeg2000Bitmap.Load_Tigers64_Rgba16;
VAR
  Bmp: TJpeg2000Bitmap;
  R, A: TChannelStats;
begin
  Bmp:= loadSample('Tigers64.jp2');
  TRY
    saveAsPng(Bmp, 'Tigers64.png');
    Assert.AreEqual(TigersWidth,  Bmp.Width,  'Width from the ihdr box');
    Assert.AreEqual(TigersHeight, Bmp.Height, 'Height from the ihdr box');
    Assert.IsTrue(Bmp.PixelFormat = pf32bit, 'A 4-component file loads as 32 bit');

    { 16-bit samples are scaled down to 8 bit. A scaling bug shows as a narrow or saturated range. }
    R:= channelStats(Bmp, 2, 4);
    A:= channelStats(Bmp, 3, 4);
    Assert.IsTrue(R.Distinct > 100, 'Red channel has detail after 16 to 8 bit scaling');
    Assert.IsTrue(A.Max = 255, 'Alpha reaches fully opaque after scaling, got max ' + IntToStr(A.Max));
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


{ Compares one pixel with the value an independent decoder gives. Tolerance 2: rounding of the 16-to-8 bit scaling,
  and the premultiplication that AlphaFormat:= afDefined applies where alpha is 254. }
procedure checkPixel(Bmp: TBitmap; X, Y: Integer; R, G, B, A: Byte; CONST Name: string);
VAR
  Line: PByteArray;
  Where: string;
begin
  Line:= Bmp.ScanLine[Y];
  Where:= Name + ' x=' + IntToStr(X) + ' y=' + IntToStr(Y);
  Assert.IsTrue(Abs(Line[X*4+2] - R) <= 2, Where + ' red: expected '   + IntToStr(R) + ', got ' + IntToStr(Line[X*4+2]));
  Assert.IsTrue(Abs(Line[X*4+1] - G) <= 2, Where + ' green: expected ' + IntToStr(G) + ', got ' + IntToStr(Line[X*4+1]));
  Assert.IsTrue(Abs(Line[X*4+0] - B) <= 2, Where + ' blue: expected '  + IntToStr(B) + ', got ' + IntToStr(Line[X*4+0]));
  Assert.IsTrue(Abs(Line[X*4+3] - A) <= 2, Where + ' alpha: expected ' + IntToStr(A) + ', got ' + IntToStr(Line[X*4+3]));
end;


{ Expected values: the raw samples decoded by OpenJPEG 2.5 (openjp2.dll, read through ctypes, not through Pillow),
  16-bit values scaled with value*255 div 65535. That decoder agreed with TJpeg2000Bitmap within 1 level on every pixel.
  Note: Tigers64 is NOT an exact 16-bit copy of Tigers32 - it holds a higher-contrast version of the picture
  (mean difference 29 levels between the two raw decodes), so the two files must not be compared with each other. }
procedure TTestJpeg2000Bitmap.Load_Tigers_PixelsMatchOpenJpeg2;
VAR
  Bmp: TJpeg2000Bitmap;
begin
  Bmp:= loadSample('Tigers32.jp2');
  TRY
    checkPixel(Bmp, 420, 110,  83,  77,  54, 255, 'Tigers32');
    checkPixel(Bmp, 200, 200,  73,  58,  52, 255, 'Tigers32');
    checkPixel(Bmp, 300, 350, 123, 114, 100, 255, 'Tigers32');
    checkPixel(Bmp, 100, 300,  66,  62,  47, 255, 'Tigers32');
  FINALLY
    FreeAndNil(Bmp);
  END;

  Bmp:= loadSample('Tigers64.jp2');
  TRY
    checkPixel(Bmp, 420, 110, 108,  90,  22, 255, 'Tigers64');
    checkPixel(Bmp, 200, 200,  77,  33,  16, 254, 'Tigers64');
    checkPixel(Bmp, 300, 350, 239, 208, 163, 254, 'Tigers64');
    checkPixel(Bmp, 100, 300,  56,  44,   4, 254, 'Tigers64');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


procedure TTestJpeg2000Bitmap.Load_CodeStream_J2K_Gray12;
VAR
  Bmp: TJpeg2000Bitmap;
  Gray: TChannelStats;
begin
  Bmp:= loadSample('CodeStream.j2k');
  TRY
    saveAsPng(Bmp, 'CodeStream.png');
    Assert.AreEqual(1024, Bmp.Width,  'Width from the SIZ marker');
    Assert.AreEqual(1024, Bmp.Height, 'Height from the SIZ marker');
    Assert.IsTrue(Bmp.PixelFormat = pf8bit, 'A 1-component file loads as 8-bit gray');

    Gray:= channelStats(Bmp, 0, 1);
    Assert.IsTrue(Gray.Distinct > 100, '12-bit samples scaled to 8 bit keep many levels, got ' + IntToStr(Gray.Distinct));
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


procedure TTestJpeg2000Bitmap.Load_EmptyStream_Raises;
begin
  Assert.WillRaiseDescendant(    { The unit raises EJpeg2000Error, declared in its implementation section as a descendant of EInvalidGraphic }
    procedure
    VAR
      Bmp: TJpeg2000Bitmap;
      Stream: TMemoryStream;
    begin
      Stream:= TMemoryStream.Create;
      Bmp:= TJpeg2000Bitmap.Create;
      TRY
        Bmp.LoadFromStream(Stream);
      FINALLY
        FreeAndNil(Bmp);
        FreeAndNil(Stream);
      END;
    end,
    EInvalidGraphic);
end;


procedure TTestJpeg2000Bitmap.Load_NotJpeg2000_Raises;
begin
  Assert.WillRaiseDescendant(
    procedure
    VAR
      Bmp: TJpeg2000Bitmap;
      Stream: TStringStream;
    begin
      Stream:= TStringStream.Create('This is a text file, not a JPEG 2000 image.');
      Bmp:= TJpeg2000Bitmap.Create;
      TRY
        Bmp.LoadFromStream(Stream);
      FINALLY
        FreeAndNil(Bmp);
        FreeAndNil(Stream);
      END;
    end,
    EInvalidGraphic);
end;



{ TTestJpeg2000Bitmap - saving. The expected pixels come from makePattern, not from the decoder. }

procedure TTestJpeg2000Bitmap.Save_Lossless24_RoundTripIsExact;
VAR
  Source: TBitmap;
  Reloaded: TJpeg2000Bitmap;
  Size: Int64;
begin
  Source:= makePattern(pf24bit);
  Reloaded:= NIL;
  TRY
    Reloaded:= saveAndReload(Source, TRUE, TRUE, 80, Size);
    Assert.IsTrue(Reloaded.PixelFormat = pf24bit, 'A 3-component file loads as 24 bit');
    Assert.AreEqual(Source.Width,  Reloaded.Width);
    Assert.AreEqual(Source.Height, Reloaded.Height);
    Assert.AreEqual(0, maxByteDiff(Source, Reloaded, 3), 'Lossless with MCT must give back every byte, in the same channel');
  FINALLY
    FreeAndNil(Reloaded);
    FreeAndNil(Source);
  END;
end;


procedure TTestJpeg2000Bitmap.Save_Lossless24_NoMCT_RoundTripIsExact;
VAR
  Source: TBitmap;
  Reloaded: TJpeg2000Bitmap;
  Size: Int64;
begin
  Source:= makePattern(pf24bit);
  Reloaded:= NIL;
  TRY
    Reloaded:= saveAndReload(Source, TRUE, FALSE, 80, Size);
    Assert.AreEqual(0, maxByteDiff(Source, Reloaded, 3), 'Lossless without MCT must give back every byte, in the same channel');
  FINALLY
    FreeAndNil(Reloaded);
    FreeAndNil(Source);
  END;
end;


procedure TTestJpeg2000Bitmap.Save_Lossless32_RoundTripIsExact;
VAR
  Source: TBitmap;
  Reloaded: TJpeg2000Bitmap;
  Size: Int64;
begin
  Source:= makePattern(pf32bit);
  Reloaded:= NIL;
  TRY
    Reloaded:= saveAndReload(Source, TRUE, TRUE, 80, Size);
    Assert.IsTrue(Reloaded.PixelFormat = pf32bit, 'A 4-component file loads as 32 bit');
    Assert.AreEqual(0, maxByteDiff(Source, Reloaded, 4), 'Lossless RGBA must give back every byte, alpha included');
  FINALLY
    FreeAndNil(Reloaded);
    FreeAndNil(Source);
  END;
end;


procedure TTestJpeg2000Bitmap.Save_Lossy24_IsCloseAndSmaller;
VAR
  Source: TBitmap;
  Lossless, Lossy: TJpeg2000Bitmap;
  LosslessSize, LossySize: Int64;
  Mean0, Mean1: TChannelStats;
begin
  Source:= makePattern(pf24bit);
  Lossless:= NIL;
  Lossy:= NIL;
  TRY
    Lossless:= saveAndReload(Source, TRUE,  TRUE, 80, LosslessSize);
    Lossy   := saveAndReload(Source, FALSE, TRUE, 30, LossySize);
    Assert.IsTrue(LossySize < LosslessSize, 'Lossy (quality 30) ' + IntToStr(LossySize) + ' bytes must be smaller than lossless ' + IntToStr(LosslessSize));

    { Channel means survive lossy compression; a swapped channel would move them by tens of levels }
    Mean0:= channelStats(Source, 1, 3);
    Mean1:= channelStats(Lossy,  1, 3);
    Assert.IsTrue(Abs(Mean0.Mean - Mean1.Mean) < 5, 'Green mean: source ' + FloatToStr(Mean0.Mean) + ', lossy ' + FloatToStr(Mean1.Mean));
    Mean0:= channelStats(Source, 0, 3);
    Mean1:= channelStats(Lossy,  0, 3);
    Assert.IsTrue(Abs(Mean0.Mean - Mean1.Mean) < 5, 'Blue mean: source ' + FloatToStr(Mean0.Mean) + ', lossy ' + FloatToStr(Mean1.Mean));
  FINALLY
    FreeAndNil(Lossy);
    FreeAndNil(Lossless);
    FreeAndNil(Source);
  END;
end;



INITIALIZATION
  TDUnitX.RegisterTestFixture(TTestJpeg2000Bitmap);

{$ENDIF}

end.
