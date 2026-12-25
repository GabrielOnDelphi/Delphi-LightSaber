unit Test.LightVcl.Graph.Loader;

{=============================================================================================================
   Unit tests for LightVcl.Graph.Loader.pas
   Tests image loading functions for various formats (BMP, PNG, GIF, JPG, etc.)

   Note: These tests require actual image files on disk to fully test loading functionality.
   Some tests create temporary test files, others test parameter validation and error handling.

   Includes TestInsight support: define TESTINSIGHT in project options.
=============================================================================================================}

interface

uses
  LightCore.IO,
  DUnitX.TestFramework,
  System.SysUtils,
  System.IOUtils,
  System.Classes,
  Winapi.Windows,      { Before Vcl.Graphics: both declare TBitmap, and the tests mean the VCL one }
  Vcl.Graphics,
  Vcl.ExtCtrls;

type
  [TestFixture]
  TTestGraphLoader = class
  private
    FTempDir: string;
    FTempBmpFile: string;
    FTempPngFile: string;
    FTempJpgFile: string;
    FTempGifFile: string;
    procedure CreateTempBmpFile;
    procedure CreateTempPngFile;
    procedure CreateTempJpgFile;
    procedure CreateTempGifFile;
    procedure AssertPixel(BMP: TBitmap; X, Y: Integer; Expected: TColor; Tolerance: Integer; const Msg: string);
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { LoadGraph Tests }
    [Test]
    procedure TestLoadGraph_NonExistentFile;

    [Test]
    procedure TestLoadGraph_ValidBmpFile;

    [Test]
    procedure TestLoadGraph_ValidPngFile;

    [Test]
    procedure TestLoadGraph_ValidJpgFile;

    [Test]
    procedure TestLoadGraph_ReturnsNilForInvalidFile;

    { LoadGraph with FrameCount Tests }
    [Test]
    procedure TestLoadGraph_FrameCount_NonExistentFile;

    [Test]
    procedure TestLoadGraph_FrameCount_StaticImage;

    [Test]
    procedure TestLoadGraph_FrameCount_LockedFile_ReturnsNil;

    { LoadGraphToImg Tests }
    [Test]
    procedure TestLoadGraphToImg_NilImage;

    [Test]
    procedure TestLoadGraphToImg_ValidCall;

    { LoadToTImage Tests }
    [Test]
    procedure TestLoadToTImage_NilImage;

    { LoadBMP Tests }
    [Test]
    procedure TestLoadBMP_NonExistentFile;

    [Test]
    procedure TestLoadBMP_ValidFile;

    { LoadPNG Tests }
    [Test]
    procedure TestLoadPNG_NonExistentFile;

    [Test]
    procedure TestLoadPNG_ValidFile;

    { LoadJpg Tests }
    [Test]
    procedure TestLoadJpg_NonExistentFile;

    [Test]
    procedure TestLoadJpg_ValidFile;

    [Test]
    procedure TestLoadJpg_WithScale;

    { LoadGIF Tests }
    [Test]
    procedure TestLoadGIF_NonExistentFile;

    [Test]
    procedure TestLoadGIF_ValidFile;

    [Test]
    procedure TestLoadGIF_FrameCount;

    [Test]
    procedure TestReleaseGifCanvasDCs_TransparentFirstFrame;

    { loadGraphWic Tests }
    [Test]
    procedure TestLoadGraphWic_NonExistentFile;

    [Test]
    procedure TestLoadGraphWic_ValidPngFile;

    { LoadGraphAsGrayScale Tests }
    [Test]
    procedure TestLoadGraphAsGrayScale_ValidFile;

    [Test]
    procedure TestLoadGraphAsGrayScale_WithBMP_NilBMP;

    [Test]
    procedure TestLoadGraphAsGrayScale_CorruptFileReturnsNil;     { Regression: must not raise EAssertionFailed when LoadGraph returns NIL }

    [Test]
    procedure TestLoadGraphAsGrayScale_BMP_CorruptFileLeavesBMPUntouched;  { Regression: must not crash when LoadGraph returns NIL }

    [Test]
    procedure TestLoadGraph_PngBytesWithJpgExtension;     { Regression: PNG content named *.jpg must load (was rejected with NIL) }

    { DetectGraphSignature Tests }
    [Test]
    procedure TestDetectGraphSignature_BmpFile;

    [Test]
    procedure TestDetectGraphSignature_PngFile;

    [Test]
    procedure TestDetectGraphSignature_JpgFile;

    [Test]
    procedure TestDetectGraphSignature_GifFile;

    { CheckValidImage Tests }
    [Test]
    procedure TestCheckValidImage_ValidFile;

    [Test]
    procedure TestCheckValidImage_InvalidFile;

    { LoadTPicture Tests }
    [Test]
    procedure TestLoadTPicture_NonExistentFile;

    [Test]
    procedure TestLoadTPicture_ValidFile;

    { ExtractThumbnail Tests }
    [Test]
    procedure TestExtractThumbnail_NonExistentFile;

    [Test]
    procedure TestExtractThumbnail_ValidFile;

    [Test]
    procedure TestExtractThumbnailJpg_StaysInsideBox;

    [Test]
    procedure TestExtractThumbnailJpg_ResultHasNoCanvasDC;
    [Test]
    procedure TestExtractThumbnailJpg_ExifRotatedPhoto_KeepsTheWidth;

    { The number is the value of the EXIF tag Orientation: 3 = half turn, 6 and 8 = quarter turns }
    [Test]
    [TestCase('6', '6')]
    [TestCase('8', '8')]
    [TestCase('3', '3')]
    procedure TestLoadGraph_108MegapixelPhoto_IsRotated(Orientation: Integer);

    { The number is the value of the EXIF tag Orientation. 5 to 8 swap width and height }
    [Test]
    [TestCase('5', '5')]
    [TestCase('6', '6')]
    [TestCase('7', '7')]
    [TestCase('8', '8')]
    procedure TestExtractThumbnailJpg_ExifRotatedPhoto_KeepsTheDetails(Orientation: Integer);

    [Test]
    procedure TestExtractThumbnail_VeryWideBmp;

    [Test]
    procedure TestExtractThumbnail_VeryWideJpg;

    [Test]
    procedure TestExtractThumbnail_WideJpg_KeepsTheWidth;

    { Damaged RainDrop and WB1 files }
    [Test]
    procedure TestLoadGraph_CutRainDropFile_ReturnsNil;

    [Test]
    procedure TestLoadGraph_NotARainDropFile_LogsWarning;

    [Test]
    procedure TestLoadWB1_WrongSignature_LogsWarning;

    { Canvas DC of LoadPNG }
    [Test]
    procedure TestLoadPNG_LeavesNoCanvasDC;

    { LoadICO / LoadEMF Tests }
    [Test]
    procedure TestLoadICO_LoadsPixels_AndLeavesNoCanvasDC;

    [Test]
    procedure TestLoadICO_AlphaIcon_LeavesNoCanvasDC;

    [Test]
    procedure TestLoadICO_NonExistentFile;

    [Test]
    procedure TestLoadEMF_LoadsPixels_AndLeavesNoCanvasDC;

    [Test]
    procedure TestLoadEMF_NonExistentFile;

    [Test]
    procedure TestLoadEMF_NotSquare_KeepsWidthAndHeightApart;

    [Test]
    procedure TestLoadICO_CorruptFile_ReturnsNil;

    [Test]
    procedure TestLoadEMF_CorruptFile_ReturnsNil;

    { Log level of a load failure }
    [Test]
    procedure TestLoadGraph_HtmlNamedJpg_LogsWarningWithoutPopUp;

    [Test]
    procedure TestLoadGraph_LockedFile_LogsError;
  end;

implementation

uses
  Vcl.Imaging.Jpeg,
  Vcl.Imaging.PngImage,
  Vcl.Imaging.GIFImg,
  CCR.Exif,
  LightCore.Graphics,
  LightVcl.Graph.Loader,
  LightVcl.Graph.RainShelter,
  LightCore.AppData, LightCore.LogRam, LightCore.LogTypes,
  Test.RunFolder;

CONST
  RunPrefix = 'TestVclGraphLoader';

TYPE
  { Counts the pop-up requests of AppDataCore.RamLog. Registered last, so it is the newest observer: the one PopUpWindow calls, and no real log window opens }
  TLoaderPopUpCounter = class(TInterfacedObject, ILogObserver)
  public
    PopUps: Integer;
    procedure Populate;
    procedure PopUpWindow;
  end;

procedure TLoaderPopUpCounter.Populate;
begin
end;

procedure TLoaderPopUpCounter.PopUpWindow;
begin
  Inc(PopUps);
end;


procedure TTestGraphLoader.Setup;
begin
  FTempDir:= NewRunFolder(RunPrefix);
  FTempBmpFile:= '';
  FTempPngFile:= '';
  FTempJpgFile:= '';
  FTempGifFile:= '';
end;


procedure TTestGraphLoader.TearDown;
begin
  DeleteRunFolder(FTempDir, RunPrefix);
  FTempDir:= '';
end;


{ Compares the R, G and B of one pixel with Expected. Tolerance is the largest difference allowed per channel (0 = exact; a JPEG needs a few units). }
procedure TTestGraphLoader.AssertPixel(BMP: TBitmap; X, Y: Integer; Expected: TColor; Tolerance: Integer; const Msg: string);
var
  Actual, Exp: Integer;
begin
  Actual:= ColorToRGB(BMP.Canvas.Pixels[X, Y]);
  Exp:= ColorToRGB(Expected);
  Assert.AreEqual(Double(Exp AND $FF),          Double(Actual AND $FF),          Double(Tolerance), Msg + ' (red channel)');
  Assert.AreEqual(Double((Exp SHR 8) AND $FF),  Double((Actual SHR 8) AND $FF),  Double(Tolerance), Msg + ' (green channel)');
  Assert.AreEqual(Double((Exp SHR 16) AND $FF), Double((Actual SHR 16) AND $FF), Double(Tolerance), Msg + ' (blue channel)');
end;


{ The test images have a 50x50 block of a second colour in the top-left corner, so a pixel test also catches a blank, mirrored or flipped result. }
procedure TTestGraphLoader.CreateTempBmpFile;
var
  Bmp: TBitmap;
begin
  FTempBmpFile:= TPath.Combine(FTempDir, 'test.bmp');
  Bmp:= TBitmap.Create;
  TRY
    Bmp.Width:= 100;
    Bmp.Height:= 100;
    Bmp.PixelFormat:= pf24bit;
    Bmp.Canvas.Brush.Color:= clRed;
    Bmp.Canvas.FillRect(Rect(0, 0, 100, 100));
    Bmp.Canvas.Brush.Color:= clBlue;
    Bmp.Canvas.FillRect(Rect(0, 0, 50, 50));
    Bmp.SaveToFile(FTempBmpFile);
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


procedure TTestGraphLoader.CreateTempPngFile;
var
  Png: TPngImage;
begin
  { Use CreateBlank as a CONSTRUCTOR. The pattern  TPngImage.Create + Png.CreateBlank()  leaks
    because CreateBlank's body re-invokes Create, overwriting fCanvas + fChunkList. }
  FTempPngFile:= TPath.Combine(FTempDir, 'test.png');
  Png:= TPngImage.CreateBlank(COLOR_RGB, 8, 100, 100);
  TRY
    Png.Canvas.Brush.Color:= clBlue;
    Png.Canvas.FillRect(Rect(0, 0, 100, 100));
    Png.Canvas.Brush.Color:= clYellow;
    Png.Canvas.FillRect(Rect(0, 0, 50, 50));
    Png.SaveToFile(FTempPngFile);
  FINALLY
    FreeAndNil(Png);
  END;
end;


procedure TTestGraphLoader.CreateTempJpgFile;
var
  Bmp: TBitmap;
  Jpg: TJPEGImage;
begin
  FTempJpgFile:= TPath.Combine(FTempDir, 'test.jpg');
  Bmp:= TBitmap.Create;
  TRY
    Bmp.Width:= 100;
    Bmp.Height:= 100;
    Bmp.PixelFormat:= pf24bit;
    Bmp.Canvas.Brush.Color:= clGreen;
    Bmp.Canvas.FillRect(Rect(0, 0, 100, 100));
    Bmp.Canvas.Brush.Color:= clWhite;
    Bmp.Canvas.FillRect(Rect(0, 0, 50, 50));

    Jpg:= TJPEGImage.Create;
    TRY
      Jpg.Assign(Bmp);
      Jpg.SaveToFile(FTempJpgFile);
    FINALLY
      FreeAndNil(Jpg);
    END;
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


{ Paint the bitmap BEFORE handing it to the GIF, and free it afterwards.

  The old body did "Gif.Add(TBitmap.Create)" and then painted through Gif.Images[0].Bitmap. Both
  halves were wrong, and both were proven against the Delphi 13 RTL source
  (c:\Delphi\Delphi 13\source\vcl\Vcl.Imaging.GIFImg.pas):
    - TGIFImage.Add (line 11337) COPIES its source - its TGraphic branch is "Result.Assign(Source)"
      - so it never takes ownership and the bitmap was leaked. One TBitmap per call, 3 calls.
    - the bitmap passed in had no size, so the new frame was Empty, and TGIFFrame.GetBitmap returns
      NIL for an empty frame (line 7290: "if (Result <> nil) or (Empty) then Exit"). Writing
      Images[0].Bitmap.Width was therefore a read of address 0.
  Measured 2026-09-04: 3 tests errored with an access violation and the run leaked 3 TBitmap +
  3 TBitmapImage. }
procedure TTestGraphLoader.CreateTempGifFile;
var
  Gif: TGIFImage;
  Bmp: TBitmap;
begin
  FTempGifFile:= TPath.Combine(FTempDir, 'test.gif');
  Gif:= TGIFImage.Create;
  TRY
    Bmp:= TBitmap.Create;
    TRY
      Bmp.SetSize(100, 100);
      Bmp.PixelFormat:= pf24bit;
      Bmp.Canvas.Brush.Color:= clYellow;
      Bmp.Canvas.FillRect(Rect(0, 0, 100, 100));
      Bmp.Canvas.Brush.Color:= clNavy;
      Bmp.Canvas.FillRect(Rect(0, 0, 50, 50));
      Gif.Add(Bmp);              { copies Bmp - we still own it }
    FINALLY
      FreeAndNil(Bmp);
    END;
    Gif.SaveToFile(FTempGifFile);
  FINALLY
    FreeAndNil(Gif);
  END;
end;


{ LoadGraph Tests }

procedure TTestGraphLoader.TestLoadGraph_NonExistentFile;
begin
  Assert.WillRaise(
    procedure
    begin
      LoadGraph('C:\NonExistent\Path\file.bmp');
    end,
    EFileNotFoundException);
end;


procedure TTestGraphLoader.TestLoadGraph_ValidBmpFile;
var
  Bmp: TBitmap;
begin
  CreateTempBmpFile;

  Bmp:= LoadGraph(FTempBmpFile);
  TRY
    Assert.IsNotNull(Bmp, 'LoadGraph should return a bitmap for valid BMP file');
    Assert.AreEqual(100, Bmp.Width, 'Width should be 100');
    Assert.AreEqual(100, Bmp.Height, 'Height should be 100');
    AssertPixel(Bmp, 10, 10, clBlue, 0, 'Top-left block must be blue');
    AssertPixel(Bmp, 75, 75, clRed,  0, 'Bottom-right must be red');
    AssertPixel(Bmp, 75, 10, clRed,  0, 'Top-right must be red');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


procedure TTestGraphLoader.TestLoadGraph_ValidPngFile;
var
  Bmp: TBitmap;
begin
  CreateTempPngFile;

  Bmp:= LoadGraph(FTempPngFile);
  TRY
    Assert.IsNotNull(Bmp, 'LoadGraph should return a bitmap for valid PNG file');
    Assert.AreEqual(100, Bmp.Width, 'Width should be 100');
    Assert.AreEqual(100, Bmp.Height, 'Height should be 100');
    AssertPixel(Bmp, 10, 10, clYellow, 0, 'Top-left block must be yellow');
    AssertPixel(Bmp, 75, 75, clBlue,   0, 'Bottom-right must be blue');
    AssertPixel(Bmp, 10, 75, clBlue,   0, 'Bottom-left must be blue');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


procedure TTestGraphLoader.TestLoadGraph_ValidJpgFile;
var
  Bmp: TBitmap;
begin
  CreateTempJpgFile;

  Bmp:= LoadGraph(FTempJpgFile);
  TRY
    Assert.IsNotNull(Bmp, 'LoadGraph should return a bitmap for valid JPG file');
    Assert.AreEqual(100, Bmp.Width, 'Width should be 100');
    Assert.AreEqual(100, Bmp.Height, 'Height should be 100');
    { JPEG is lossy: a few units of error per channel, far from the block edge }
    AssertPixel(Bmp, 10, 10, clWhite, 8, 'Top-left block must be white');
    AssertPixel(Bmp, 75, 75, clGreen, 8, 'Bottom-right must be green');
    AssertPixel(Bmp, 75, 10, clGreen, 8, 'Top-right must be green');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


procedure TTestGraphLoader.TestLoadGraph_ReturnsNilForInvalidFile;
var
  Bmp: TBitmap;
  InvalidFile: string;
  Stream: TFileStream;
begin
  // Create a file with invalid image data
  InvalidFile:= TPath.Combine(FTempDir, 'invalid.bmp');
  Stream:= TFileStream.Create(InvalidFile, fmCreate);
  TRY
    Stream.WriteBuffer('INVALID DATA', 12);
  FINALLY
    FreeAndNil(Stream);
  END;

  TRY
    Bmp:= LoadGraph(InvalidFile);
    TRY
      // Should return NIL for invalid image
      Assert.IsNull(Bmp, 'LoadGraph should return NIL for invalid image data');
    FINALLY
      FreeAndNil(Bmp);
    END;
  FINALLY
    DeleteFileInFolder(InvalidFile, FTempDir);
  END;
end;


{ LoadGraph with FrameCount Tests }

procedure TTestGraphLoader.TestLoadGraph_FrameCount_NonExistentFile;
var
  FrameCount: Cardinal;
begin
  Assert.WillRaise(
    procedure
    begin
      LoadGraph('C:\NonExistent\Path\file.gif', FrameCount);
    end,
    EFileNotFoundException);
end;


procedure TTestGraphLoader.TestLoadGraph_FrameCount_StaticImage;
var
  Bmp: TBitmap;
  FrameCount: Cardinal;
begin
  CreateTempBmpFile;

  Bmp:= LoadGraph(FTempBmpFile, FrameCount);
  TRY
    Assert.IsNotNull(Bmp, 'Should load the bitmap');
    Assert.AreEqual(Cardinal(0), FrameCount, 'FrameCount should be 0 for non-GIF');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


{ A file that exists but cannot be opened (another handle holds it with no sharing) must be logged and answered with NIL,
  as the first LoadGraph overload does, not raise out of the signature detection. }
procedure TTestGraphLoader.TestLoadGraph_FrameCount_LockedFile_ReturnsNil;
var
  Bmp: TBitmap;
  FrameCount: Cardinal;
  Lock: TFileStream;
  GotBitmap: Boolean;
begin
  CreateTempBmpFile;
  FrameCount:= 77;   { Sentinel: the OUT parameter must be set to 0 also on failure }
  Bmp:= NIL;

  Lock:= TFileStream.Create(FTempBmpFile, fmOpenReadWrite OR fmShareExclusive);
  TRY
    Bmp:= LoadGraph(FTempBmpFile, FrameCount);
    GotBitmap:= Bmp <> NIL;
  FINALLY
    FreeAndNil(Lock);
    FreeAndNil(Bmp);
  END;

  Assert.IsFalse(GotBitmap, 'A locked file gives NIL');
  Assert.AreEqual(Cardinal(0), FrameCount, 'FrameCount is 0 on failure');
end;


{ LoadGraphToImg Tests }

procedure TTestGraphLoader.TestLoadGraphToImg_NilImage;
begin
  CreateTempBmpFile;

  Assert.WillRaise(
    procedure
    begin
      LoadGraphToImg(FTempBmpFile, NIL);
    end,
    EAssertionFailed);
end;


procedure TTestGraphLoader.TestLoadGraphToImg_ValidCall;
var
  Image: TImage;
begin
  CreateTempBmpFile;

  Image:= TImage.Create(NIL);
  TRY
    Assert.WillNotRaise(
      procedure
      begin
        LoadGraphToImg(FTempBmpFile, Image);
      end);

    { TPicture.GetBitmap creates an empty bitmap on demand, so a NIL test proves nothing: check what was loaded }
    Assert.AreEqual(100, Image.Picture.Width,  'Image must hold the 100x100 test bitmap');
    Assert.AreEqual(100, Image.Picture.Height, 'Image must hold the 100x100 test bitmap');
    Assert.AreEqual(Integer(clRed), Integer(Image.Picture.Bitmap.Canvas.Pixels[50, 50]), 'Image must hold the red test bitmap');
  FINALLY
    FreeAndNil(Image);
  END;
end;


{ LoadToTImage Tests }

procedure TTestGraphLoader.TestLoadToTImage_NilImage;
begin
  CreateTempBmpFile;

  Assert.WillRaise(
    procedure
    begin
      LoadToTImage(FTempBmpFile, True, NIL);
    end,
    EAssertionFailed);
end;


{ LoadBMP Tests }

procedure TTestGraphLoader.TestLoadBMP_NonExistentFile;
begin
  Assert.WillRaise(
    procedure
    begin
      LoadBMP('C:\NonExistent\Path\file.bmp');
    end,
    EFileNotFoundException);
end;


procedure TTestGraphLoader.TestLoadBMP_ValidFile;
var
  Bmp: TBitmap;
begin
  CreateTempBmpFile;

  Bmp:= LoadBMP(FTempBmpFile);
  TRY
    Assert.IsNotNull(Bmp, 'LoadBMP should return a bitmap');
    Assert.AreEqual(100, Bmp.Width, 'Width should be 100');
    Assert.AreEqual(100, Bmp.Height, 'Height should be 100');
    AssertPixel(Bmp, 10, 10, clBlue, 0, 'Top-left block must be blue');
    AssertPixel(Bmp, 75, 75, clRed,  0, 'Bottom-right must be red');
    AssertPixel(Bmp, 10, 75, clRed,  0, 'Bottom-left must be red');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


{ LoadPNG Tests }

procedure TTestGraphLoader.TestLoadPNG_NonExistentFile;
begin
  Assert.WillRaise(
    procedure
    begin
      LoadPNG('C:\NonExistent\Path\file.png');
    end,
    EFileNotFoundException);
end;


procedure TTestGraphLoader.TestLoadPNG_ValidFile;
var
  Bmp: TBitmap;
begin
  CreateTempPngFile;

  Bmp:= LoadPNG(FTempPngFile);
  TRY
    Assert.IsNotNull(Bmp, 'LoadPNG should return a bitmap');
    Assert.AreEqual(100, Bmp.Width, 'Width should be 100');
    Assert.AreEqual(100, Bmp.Height, 'Height should be 100');
    AssertPixel(Bmp, 10, 10, clYellow, 0, 'Top-left block must be yellow');
    AssertPixel(Bmp, 75, 75, clBlue,   0, 'Bottom-right must be blue');
    AssertPixel(Bmp, 75, 10, clBlue,   0, 'Top-right must be blue');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


{ LoadJpg Tests }

procedure TTestGraphLoader.TestLoadJpg_NonExistentFile;
begin
  Assert.WillRaise(
    procedure
    begin
      LoadJpg('C:\NonExistent\Path\file.jpg');
    end,
    EFileNotFoundException);
end;


procedure TTestGraphLoader.TestLoadJpg_ValidFile;
var
  Bmp: TBitmap;
begin
  CreateTempJpgFile;

  Bmp:= LoadJpg(FTempJpgFile);
  TRY
    Assert.IsNotNull(Bmp, 'LoadJpg should return a bitmap');
    Assert.AreEqual(100, Bmp.Width, 'Width should be 100');
    Assert.AreEqual(100, Bmp.Height, 'Height should be 100');
    { JPEG is lossy: a few units of error per channel, far from the block edge }
    AssertPixel(Bmp, 10, 10, clWhite, 8, 'Top-left block must be white');
    AssertPixel(Bmp, 75, 75, clGreen, 8, 'Bottom-right must be green');
    AssertPixel(Bmp, 10, 75, clGreen, 8, 'Bottom-left must be green');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


procedure TTestGraphLoader.TestLoadJpg_WithScale;
var
  Bmp: TBitmap;
begin
  CreateTempJpgFile;

  Bmp:= LoadJpg(FTempJpgFile, jsHalf);
  TRY
    Assert.IsNotNull(Bmp, 'LoadJpg should return a bitmap');
    Assert.AreEqual(50, Bmp.Width,  'jsHalf must halve the 100x100 JPEG');
    Assert.AreEqual(50, Bmp.Height, 'jsHalf must halve the 100x100 JPEG');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


{ LoadGIF Tests }

procedure TTestGraphLoader.TestLoadGIF_NonExistentFile;
begin
  Assert.WillRaise(
    procedure
    begin
      LoadGIF('C:\NonExistent\Path\file.gif');
    end,
    EFileNotFoundException);
end;


procedure TTestGraphLoader.TestLoadGIF_ValidFile;
var
  Bmp: TBitmap;
begin
  CreateTempGifFile;

  Bmp:= LoadGIF(FTempGifFile);
  TRY
    Assert.IsNotNull(Bmp, 'LoadGIF should return a bitmap');
    Assert.AreEqual(100, Bmp.Width,  'Width should be 100');
    Assert.AreEqual(100, Bmp.Height, 'Height should be 100');
    AssertPixel(Bmp, 10, 10, clNavy,   0, 'Top-left block must be navy');
    AssertPixel(Bmp, 75, 75, clYellow, 0, 'Bottom-right must be yellow');
    AssertPixel(Bmp, 75, 10, clYellow, 0, 'Top-right must be yellow');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


procedure TTestGraphLoader.TestLoadGIF_FrameCount;
var
  Bmp: TBitmap;
  FrameCount: Cardinal;
begin
  CreateTempGifFile;

  Bmp:= LoadGIF(FTempGifFile, FrameCount);
  TRY
    Assert.IsNotNull(Bmp, 'LoadGIF should return a bitmap');
    Assert.AreEqual(Cardinal(1), FrameCount, 'A GIF with one frame must report FrameCount = 1');
    AssertPixel(Bmp, 10, 10, clNavy,   0, 'The first frame must be loaded: top-left block navy');
    AssertPixel(Bmp, 75, 75, clYellow, 0, 'The first frame must be loaded: bottom-right yellow');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


{ LoadGIF frees its TGIFImage on the BioniX thumbnail worker. When the first frame is transparent, TGIFImage.GetBitmap
  draws it, which gives a canvas DC to GIF.Bitmap and to Images[0].Bitmap (see LightVcl.Graph.Bitmap.ReleaseCanvasDC
  for why a worker must not free a canvas that owns a DC). ReleaseGifCanvasDCs must free both DCs.
  TGIFFrame.Transparent is "(GCE <> nil) and (GCE.Transparent)", and the TGIFGraphicControlExtension constructor
  registers itself as the frame's GCE; the frame owns and frees it. }
procedure TTestGraphLoader.TestReleaseGifCanvasDCs_TransparentFirstFrame;
var
  Gif: TGIFImage;
  Bmp: TBitmap;
  GCE: TGIFGraphicControlExtension;
begin
  Gif:= TGIFImage.Create;
  TRY
    Bmp:= TBitmap.Create;
    TRY
      Bmp.SetSize(40, 30);
      Bmp.PixelFormat:= pf24bit;
      Bmp.Canvas.Brush.Color:= clYellow;
      Bmp.Canvas.FillRect(Rect(0, 0, 40, 30));
      Gif.Add(Bmp);              { copies Bmp - we still own it }
    FINALLY
      FreeAndNil(Bmp);
    END;

    GCE:= TGIFGraphicControlExtension.Create(Gif.Images[0]);
    GCE.Transparent:= TRUE;
    Assert.IsTrue(Gif.Images[0].Transparent, 'Precondition: the first frame must be transparent');

    Assert.IsNotNull(Gif.Bitmap, 'Precondition: GIF.Bitmap must exist');
    Assert.IsTrue(Gif.Bitmap.Canvas.HandleAllocated, 'Precondition: TGIFImage.GetBitmap must have drawn the first frame on a canvas');

    ReleaseGifCanvasDCs(Gif);

    Assert.IsFalse(Gif.Bitmap.Canvas.HandleAllocated, 'GIF.Bitmap.Canvas must not hold a DC after ReleaseGifCanvasDCs');
    Assert.IsFalse(Gif.Images[0].Bitmap.Canvas.HandleAllocated, 'Images[0].Bitmap.Canvas must not hold a DC after ReleaseGifCanvasDCs');
  FINALLY
    FreeAndNil(Gif);
  END;
end;


{ loadGraphWic Tests }

procedure TTestGraphLoader.TestLoadGraphWic_NonExistentFile;
begin
  Assert.WillRaise(
    procedure
    begin
      loadGraphWic('C:\NonExistent\Path\file.png');
    end,
    EFileNotFoundException);
end;


procedure TTestGraphLoader.TestLoadGraphWic_ValidPngFile;
var
  Bmp: TBitmap;
begin
  CreateTempPngFile;

  Bmp:= loadGraphWic(FTempPngFile);
  TRY
    Assert.IsNotNull(Bmp, 'loadGraphWic should return a bitmap');
    Assert.AreEqual(100, Bmp.Width, 'Width should be 100');
    Assert.AreEqual(100, Bmp.Height, 'Height should be 100');
    AssertPixel(Bmp, 10, 10, clYellow, 0, 'Top-left block must be yellow');
    AssertPixel(Bmp, 75, 75, clBlue,   0, 'Bottom-right must be blue');
    AssertPixel(Bmp, 10, 75, clBlue,   0, 'Bottom-left must be blue');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


{ LoadGraphAsGrayScale Tests }

procedure TTestGraphLoader.TestLoadGraphAsGrayScale_ValidFile;
var
  Bmp: TBitmap;
  Pixel: Integer;
begin
  CreateTempBmpFile;   { Pure red }

  Bmp:= LoadGraphAsGrayScale(FTempBmpFile);
  TRY
    Assert.IsNotNull(Bmp, 'LoadGraphAsGrayScale should return a bitmap');
    Assert.AreEqual(100, Bmp.Width, 'Width should be 100');

    Pixel:= ColorToRGB(Bmp.Canvas.Pixels[50, 50]);
    Assert.AreEqual(Pixel AND $FF, (Pixel SHR 8) AND $FF, 'A gray pixel has R = G');
    Assert.AreEqual(Pixel AND $FF, (Pixel SHR 16) AND $FF, 'A gray pixel has R = B');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


procedure TTestGraphLoader.TestLoadGraphAsGrayScale_WithBMP_NilBMP;
begin
  CreateTempBmpFile;

  Assert.WillRaise(
    procedure
    begin
      LoadGraphAsGrayScale(FTempBmpFile, NIL);
    end,
    EAssertionFailed);
end;


procedure TTestGraphLoader.TestLoadGraphAsGrayScale_CorruptFileReturnsNil;
var
  Bmp: TBitmap;
  CorruptFile: string;
  Stream: TFileStream;
begin
  { Reproduces the bug: a corrupt file makes LoadGraph return NIL, then
    HasGrayscalePalette(NIL) used to fire its assertion. Now LoadGraphAsGrayScale
    must early-out and return NIL without raising. }
  CorruptFile:= TPath.Combine(FTempDir, 'corrupt.bmp');
  Stream:= TFileStream.Create(CorruptFile, fmCreate);
  TRY
    Stream.WriteBuffer('NOT A REAL BMP', 14);
  FINALLY
    FreeAndNil(Stream);
  END;

  TRY
    Bmp:= NIL;
    Assert.WillNotRaiseAny(
      procedure
      begin
        Bmp:= LoadGraphAsGrayScale(CorruptFile);
      end,
      'LoadGraphAsGrayScale must not raise on a corrupt file');
    Assert.IsNull(Bmp, 'Result should be NIL when input is unreadable');
  FINALLY
    FreeAndNil(Bmp);
    DeleteFileInFolder(CorruptFile, FTempDir);
  END;
end;


procedure TTestGraphLoader.TestLoadGraph_PngBytesWithJpgExtension;
var
  Bmp: TBitmap;
  Png: TPngImage;
  MislabeledFile: string;
begin
  { Save real PNG bytes to a *.jpg path. The old loader rejected this with EXIT(NIL).
    Now the signature-based dispatch should recognize PNG and load it. }
  MislabeledFile:= TPath.Combine(FTempDir, 'pretendsToBeJpg.jpg');
  Png:= TPngImage.CreateBlank(COLOR_RGB, 8, 60, 40);   { CreateBlank is a constructor — see CreateTempPngFile note }
  TRY
    Png.Canvas.Brush.Color:= clLime;
    Png.Canvas.FillRect(Rect(0, 0, 60, 40));
    Png.SaveToFile(MislabeledFile);
  FINALLY
    FreeAndNil(Png);
  END;

  TRY
    Bmp:= LoadGraph(MislabeledFile);
    TRY
      Assert.IsNotNull(Bmp, 'PNG bytes with .jpg extension should load (signature wins over extension)');
      Assert.AreEqual(60, Bmp.Width, 'Width should match the PNG content');
      Assert.AreEqual(40, Bmp.Height, 'Height should match the PNG content');
    FINALLY
      FreeAndNil(Bmp);
    END;
  FINALLY
    DeleteFileInFolder(MislabeledFile, FTempDir);
  END;
end;


procedure TTestGraphLoader.TestLoadGraphAsGrayScale_BMP_CorruptFileLeavesBMPUntouched;
var
  BMP: TBitmap;
  CorruptFile: string;
  Stream: TFileStream;
begin
  { Reproduces the bug: corrupt input made HasGrayscalePalette(NIL) fire,
    then BMP.Assign(NIL) cleared the destination. Now the destination must be left untouched. }
  CorruptFile:= TPath.Combine(FTempDir, 'corrupt2.bmp');
  Stream:= TFileStream.Create(CorruptFile, fmCreate);
  TRY
    Stream.WriteBuffer('NOT A REAL BMP', 14);
  FINALLY
    FreeAndNil(Stream);
  END;

  BMP:= TBitmap.Create;
  TRY
    BMP.SetSize(50, 50);                { Pre-existing dimensions and content to verify they survive }
    BMP.PixelFormat:= pf24bit;
    BMP.Canvas.Brush.Color:= clFuchsia;
    BMP.Canvas.FillRect(Rect(0, 0, 50, 50));

    Assert.WillNotRaiseAny(
      procedure
      begin
        LoadGraphAsGrayScale(CorruptFile, BMP);
      end,
      'LoadGraphAsGrayScale(BMP) must not raise on a corrupt file');

    Assert.AreEqual(50, BMP.Width, 'BMP dimensions should survive a failed load');
    Assert.AreEqual(50, BMP.Height, 'BMP dimensions should survive a failed load');
    Assert.AreEqual(Ord(pf24bit), Ord(BMP.PixelFormat), 'BMP pixel format should survive a failed load');
    AssertPixel(BMP, 25, 25, clFuchsia, 0, 'BMP content should survive a failed load');
  FINALLY
    FreeAndNil(BMP);
    DeleteFileInFolder(CorruptFile, FTempDir);
  END;
end;


{ DetectGraphSignature Tests }

procedure TTestGraphLoader.TestDetectGraphSignature_BmpFile;
var
  Signature: Integer;
begin
  CreateTempBmpFile;

  Signature:= DetectGraphSignature(FTempBmpFile);

  Assert.AreEqual(1, Signature, 'BMP signature should be 1');
end;


procedure TTestGraphLoader.TestDetectGraphSignature_PngFile;
var
  Signature: Integer;
begin
  CreateTempPngFile;

  Signature:= DetectGraphSignature(FTempPngFile);

  Assert.AreEqual(2, Signature, 'PNG signature should be 2');
end;


procedure TTestGraphLoader.TestDetectGraphSignature_JpgFile;
var
  Signature: Integer;
begin
  CreateTempJpgFile;

  Signature:= DetectGraphSignature(FTempJpgFile);

  Assert.AreEqual(4, Signature, 'JPG signature should be 4');
end;


procedure TTestGraphLoader.TestDetectGraphSignature_GifFile;
var
  Signature: Integer;
begin
  CreateTempGifFile;

  Signature:= DetectGraphSignature(FTempGifFile);

  Assert.AreEqual(3, Signature, 'GIF signature should be 3');
end;


{ CheckValidImage Tests }

procedure TTestGraphLoader.TestCheckValidImage_ValidFile;
var
  IsValid: Boolean;
begin
  CreateTempBmpFile;

  IsValid:= CheckValidImage(FTempBmpFile);

  Assert.IsTrue(IsValid, 'Valid BMP file should return True');
end;


procedure TTestGraphLoader.TestCheckValidImage_InvalidFile;
var
  IsValid: Boolean;
  InvalidFile: string;
  Stream: TFileStream;
begin
  InvalidFile:= TPath.Combine(FTempDir, 'invalid.dat');
  Stream:= TFileStream.Create(InvalidFile, fmCreate);
  TRY
    Stream.WriteBuffer('NOT AN IMAGE', 12);
  FINALLY
    FreeAndNil(Stream);
  END;

  TRY
    IsValid:= CheckValidImage(InvalidFile);
    Assert.IsFalse(IsValid, 'Invalid file should return False');
  FINALLY
    DeleteFileInFolder(InvalidFile, FTempDir);
  END;
end;


{ LoadTPicture Tests }

procedure TTestGraphLoader.TestLoadTPicture_NonExistentFile;
begin
  Assert.WillRaise(
    procedure
    begin
      LoadTPicture('C:\NonExistent\Path\file.bmp');
    end,
    EFileNotFoundException);
end;


procedure TTestGraphLoader.TestLoadTPicture_ValidFile;
var
  Pic: TPicture;
begin
  CreateTempBmpFile;

  Pic:= LoadTPicture(FTempBmpFile);
  TRY
    Assert.IsNotNull(Pic, 'LoadTPicture should return a picture');
    Assert.IsNotNull(Pic.Graphic, 'Picture should have a graphic');
    Assert.IsTrue(Pic.Graphic is TBitmap, 'A .bmp file must load as TBitmap, not ' + Pic.Graphic.ClassName);
    Assert.AreEqual(100, Pic.Width,  'Width should be 100');
    Assert.AreEqual(100, Pic.Height, 'Height should be 100');
    AssertPixel(Pic.Bitmap, 10, 10, clBlue, 0, 'Top-left block must be blue');
    AssertPixel(Pic.Bitmap, 75, 75, clRed,  0, 'Bottom-right must be red');
  FINALLY
    FreeAndNil(Pic);
  END;
end;


{ ExtractThumbnail Tests }

procedure TTestGraphLoader.TestExtractThumbnail_NonExistentFile;
begin
  Assert.WillRaise(
    procedure
    begin
      ExtractThumbnail('C:\NonExistent\Path\file.jpg', 100);
    end,
    EFileNotFoundException);
end;


procedure TTestGraphLoader.TestExtractThumbnail_ValidFile;
var
  Bmp: TBitmap;
begin
  CreateTempBmpFile;

  Bmp:= ExtractThumbnail(FTempBmpFile, 50);
  TRY
    Assert.IsNotNull(Bmp, 'ExtractThumbnail should return a bitmap');
    Assert.AreEqual(50, Bmp.Width,  'The 100x100 BMP must be scaled to the thumbnail width');
    Assert.AreEqual(50, Bmp.Height, 'The height must keep the 1:1 aspect ratio');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


{ A 400x300 JPEG into a 100x100 box must come out 100x75.
  The auto-detect resize mode (the default of RResizeParams.Reset) returns 110x83 here, because it adds FitTolerance (10%) after falling back to Fit. }
procedure TTestGraphLoader.TestExtractThumbnailJpg_StaysInsideBox;
var
  Bmp: TBitmap;
  Jpg: TJPEGImage;
  ResX, ResY: Integer;
begin
  FTempJpgFile:= TPath.Combine(FTempDir, 'test400x300.jpg');
  Bmp:= TBitmap.Create;
  TRY
    Bmp.PixelFormat:= pf24bit;
    Bmp.SetSize(400, 300);
    Bmp.Canvas.Brush.Color:= clGreen;
    Bmp.Canvas.FillRect(Rect(0, 0, 400, 300));
    Jpg:= TJPEGImage.Create;
    TRY
      Jpg.Assign(Bmp);
      Jpg.SaveToFile(FTempJpgFile);
    FINALLY
      FreeAndNil(Jpg);
    END;
  FINALLY
    FreeAndNil(Bmp);
  END;

  Bmp:= ExtractThumbnailJpg(FTempJpgFile, 100, 100, ResX, ResY);
  TRY
    Assert.IsNotNull(Bmp, 'ExtractThumbnailJpg should return a bitmap');
    Assert.AreEqual(400, ResX, 'ResolutionX must be the original width');
    Assert.AreEqual(300, ResY, 'ResolutionY must be the original height');
    Assert.AreEqual(100, Bmp.Width,  'Thumbnail width');
    Assert.AreEqual(75,  Bmp.Height, 'Thumbnail height');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


{ A camera saves a portrait photo as a landscape picture plus an EXIF orientation. The thumbnail must have the asked width after the rotation. }
procedure TTestGraphLoader.TestExtractThumbnailJpg_ExifRotatedPhoto_KeepsTheWidth;
var
  Bmp: TBitmap;
  Jpg: TJpegImageEx;
  ResX, ResY: Integer;
begin
  FTempJpgFile:= TPath.Combine(FTempDir, 'testExif400x300.jpg');
  Bmp:= TBitmap.Create;
  TRY
    Bmp.PixelFormat:= pf24bit;
    Bmp.SetSize(400, 300);
    Bmp.Canvas.Brush.Color:= clGreen;
    Bmp.Canvas.FillRect(Rect(0, 0, 400, 300));
    Jpg:= TJpegImageEx.Create;
    TRY
      Jpg.Assign(Bmp);
      Jpg.ExifData.Orientation:= toRightTop;      { Rotate by 90 degrees to show it }
      Jpg.SaveToFile(FTempJpgFile);
    FINALLY
      FreeAndNil(Jpg);
    END;
  FINALLY
    FreeAndNil(Bmp);
  END;

  Bmp:= ExtractThumbnailJpg(FTempJpgFile, 90, -1, ResX, ResY);
  TRY
    Assert.IsNotNull(Bmp, 'ExtractThumbnailJpg should return a bitmap');
    Assert.AreEqual(90,  Bmp.Width,  'Thumbnail width');
    Assert.AreEqual(120, Bmp.Height, 'Thumbnail height');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


{ The photo of a 108 megapixel phone, held upright: a 12000x9000 picture plus an EXIF orientation. It must load in a 32-bit program.
  The stored picture is blue with a red band of 1000 rows on top }
procedure TTestGraphLoader.TestLoadGraph_108MegapixelPhoto_IsRotated(Orientation: Integer);
const
  W = 12000;
  H = 9000;
var
  Bmp: TBitmap;
  Jpg: TJpegImageEx;
  RedX, RedY, x, y: Integer;
begin
  FTempJpgFile:= TPath.Combine(FTempDir, 'test108MP.jpg');
  Jpg:= TJpegImageEx.Create;
  TRY
    Bmp:= TBitmap.Create;
    TRY
      Bmp.PixelFormat:= pf24bit;
      Bmp.SetSize(W, H);
      Bmp.Canvas.Brush.Color:= clBlue;
      Bmp.Canvas.FillRect(Rect(0, 0, W, H));
      Bmp.Canvas.Brush.Color:= clRed;
      Bmp.Canvas.FillRect(Rect(0, 0, W, 1000));
      Jpg.Assign(Bmp);
      Jpg.Compress;
    FINALLY
      FreeAndNil(Bmp);
    END;
    Jpg.ExifData.Orientation:= TExifOrientation(Orientation);
    Jpg.SaveToFile(FTempJpgFile);
  FINALLY
    FreeAndNil(Jpg);
  END;

  Bmp:= LoadGraph(FTempJpgFile);
  TRY
    Assert.IsNotNull(Bmp, 'LoadGraph gives NIL when the photo cannot be rotated');
    x:= Bmp.Width  DIV 2;
    y:= Bmp.Height DIV 2;
    RedX:= x;
    RedY:= y;
    case Orientation of
      3: RedY:= Bmp.Height - 500;    { half turn: the band is at the bottom }
      6: RedX:= Bmp.Width  - 500;    { quarter turn clockwise: on the right }
      8: RedX:= 500;                 { quarter turn counterclockwise: on the left }
    end;
    if Orientation = 3
    then Assert.AreEqual(W, Bmp.Width, 'Width after a half turn')
    else Assert.AreEqual(H, Bmp.Width, 'Width after a quarter turn');
    Assert.IsTrue(GetRValue(ColorToRGB(Bmp.Canvas.Pixels[RedX, RedY])) > 200, 'The red band is not where the turn puts it');
    Assert.IsTrue(GetBValue(ColorToRGB(Bmp.Canvas.Pixels[x, y])) > 200, 'The middle must be blue');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


{ The JPEG decoder can shrink the photo while it decodes. The scale must come from the side that becomes the width of the thumbnail.
  The photo is 1600x200 with stripes of 4 black and 4 white columns. The thumbnail is 190 wide and comes from the 200 side, so the decoder must not shrink.
  Computed from the 1600 side, the scale is 1:8: the decoder makes one pixel of each 8 columns, and the stripes become an even gray. }
procedure TTestGraphLoader.TestExtractThumbnailJpg_ExifRotatedPhoto_KeepsTheDetails(Orientation: Integer);
const
  W = 1600;
  H = 200;
var
  Bmp: TBitmap;
  Jpg: TJpegImageEx;
  ResX, ResY, x, y, Gray, Darkest, Brightest: Integer;
begin
  FTempJpgFile:= TPath.Combine(FTempDir, 'testExifStripes.jpg');
  Bmp:= TBitmap.Create;
  TRY
    Bmp.PixelFormat:= pf24bit;
    Bmp.SetSize(W, H);
    for x:= 0 to W-1 do
     begin
      if (x DIV 4) MOD 2 = 0
      then Bmp.Canvas.Brush.Color:= clBlack
      else Bmp.Canvas.Brush.Color:= clWhite;
      Bmp.Canvas.FillRect(Rect(x, 0, x+1, H));
     end;
    Jpg:= TJpegImageEx.Create;
    TRY
      Jpg.Assign(Bmp);
      Jpg.ExifData.Orientation:= TExifOrientation(Orientation);
      Jpg.SaveToFile(FTempJpgFile);
    FINALLY
      FreeAndNil(Jpg);
    END;
  FINALLY
    FreeAndNil(Bmp);
  END;

  Bmp:= ExtractThumbnailJpg(FTempJpgFile, 190, -1, ResX, ResY);
  TRY
    Assert.IsNotNull(Bmp, 'ExtractThumbnailJpg should return a bitmap');
    Assert.AreEqual(190,  Bmp.Width,  'Thumbnail width');
    Assert.AreEqual(1520, Bmp.Height, 'Thumbnail height');
    Assert.IsFalse(Bmp.Canvas.HandleAllocated, 'The thumbnail must not carry a canvas DC');   { Before Pixels, which makes one }

    { The stripes are horizontal now: one column in the middle crosses them }
    Darkest:= 255;
    Brightest:= 0;
    for y:= 700 to 800 do
     begin
      Gray:= GetGValue(ColorToRGB(Bmp.Canvas.Pixels[95, y]));
      if Gray < Darkest   then Darkest:= Gray;
      if Gray > Brightest then Brightest:= Gray;
     end;
    Assert.IsTrue(Brightest- Darkest > 150, 'The stripes must be visible: darkest '+ IntToStr(Darkest)+ ', brightest '+ IntToStr(Brightest));
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


{ The thumbnail is freed on the BioniX thumbnail worker, so it must come back with no canvas DC. }
procedure TTestGraphLoader.TestExtractThumbnailJpg_ResultHasNoCanvasDC;
var
  Bmp: TBitmap;
  ResX, ResY: Integer;
begin
  CreateTempJpgFile;   { 100x100 }

  Bmp:= ExtractThumbnailJpg(FTempJpgFile, 40, 40, ResX, ResY);
  TRY
    Assert.IsNotNull(Bmp, 'ExtractThumbnailJpg should return a bitmap');
    Assert.AreEqual(40, Bmp.Width, 'Thumbnail width');
    Assert.IsFalse(Bmp.Canvas.HandleAllocated, 'The thumbnail must not carry a canvas DC');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


{ Writes a green JPEG or BMP (by the extension) of the given size }
procedure WriteGreenPicture(const FileName: string; W, H: Integer);
var
  Bmp: TBitmap;
  Jpg: TJPEGImage;
begin
  Bmp:= TBitmap.Create;
  TRY
    Bmp.PixelFormat:= pf24bit;
    Bmp.SetSize(W, H);
    Bmp.Canvas.Brush.Color:= clGreen;
    Bmp.Canvas.FillRect(Rect(0, 0, W, H));
    if SameText(ExtractFileExt(FileName), '.bmp')
    then Bmp.SaveToFile(FileName)
    else
     begin
      Jpg:= TJPEGImage.Create;
      TRY
        Jpg.Assign(Bmp);
        Jpg.SaveToFile(FileName);
      FINALLY
        FreeAndNil(Jpg);
      END;
     end;
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


{ 2000x5 at width 128: the height is 5 * 128 / 2000 = 0.32. The thumbnail must be 1 pixel high, not refused }
procedure TTestGraphLoader.TestExtractThumbnail_VeryWideBmp;
var
  Bmp: TBitmap;
  WideFile: string;
  ResX, ResY: Integer;
  FrameCount: Cardinal;
begin
  WideFile:= TPath.Combine(FTempDir, 'wide.bmp');
  WriteGreenPicture(WideFile, 2000, 5);

  Bmp:= ExtractThumbnail(WideFile, 128, ResX, ResY, FrameCount);
  TRY
    Assert.IsNotNull(Bmp, 'A very wide picture is a valid picture');
    Assert.AreEqual(128, Bmp.Width,  'Thumbnail width');
    Assert.AreEqual(1,   Bmp.Height, 'Thumbnail height');
    Assert.AreEqual(2000, ResX, 'ResolutionX must be the original width');
    Assert.AreEqual(5,    ResY, 'ResolutionY must be the original height');
    Assert.AreEqual(Cardinal(1), FrameCount, 'FrameCount of a static picture');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


{ 4000x5 at width 128: the JPEG decoder shrinks it to 500x1 first, and 1 * 128 / 500 = 0.26 }
procedure TTestGraphLoader.TestExtractThumbnail_VeryWideJpg;
var
  Bmp: TBitmap;
  WideFile: string;
  ResX, ResY: Integer;
  FrameCount: Cardinal;
begin
  WideFile:= TPath.Combine(FTempDir, 'wide.jpg');
  WriteGreenPicture(WideFile, 4000, 5);

  Bmp:= ExtractThumbnail(WideFile, 128, ResX, ResY, FrameCount);
  TRY
    Assert.IsNotNull(Bmp, 'A very wide picture is a valid picture');
    Assert.AreEqual(128, Bmp.Width,  'Thumbnail width');
    Assert.AreEqual(1,   Bmp.Height, 'Thumbnail height');
    Assert.AreEqual(4000, ResX, 'ResolutionX must be the original width');
    Assert.AreEqual(5,    ResY, 'ResolutionY must be the original height');
    Assert.AreEqual(Cardinal(1), FrameCount, 'FrameCount of a static picture');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


{ 4000x104 at width 400: decoded as 500x13, so the height is 10.4. Fitting the picture into a 400x10 box would make it only 385 wide }
procedure TTestGraphLoader.TestExtractThumbnail_WideJpg_KeepsTheWidth;
var
  Bmp: TBitmap;
  WideFile: string;
begin
  WideFile:= TPath.Combine(FTempDir, 'panorama.jpg');
  WriteGreenPicture(WideFile, 4000, 104);

  Bmp:= ExtractThumbnail(WideFile, 400);
  TRY
    Assert.IsNotNull(Bmp, 'ExtractThumbnail should return a bitmap');
    Assert.AreEqual(400, Bmp.Width,  'The thumbnail must have the asked width');
    Assert.AreEqual(10,  Bmp.Height, 'Thumbnail height');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


{ TRainShelter raises on a cut file. LoadGraph must log it and return NIL, as for every other damaged picture }
procedure TTestGraphLoader.TestLoadGraph_CutRainDropFile_ReturnsNil;
var
  Shelter: TRainShelter;
  Mask, Bmp: TBitmap;
  RainFile: string;
  Bytes: TBytes;
begin
  RainFile:= TPath.Combine(FTempDir, 'test' + RainDrop);
  Shelter:= TRainShelter.Create;
  Mask:= TBitmap.Create;
  TRY
    Mask.PixelFormat:= pf24bit;
    Mask.SetSize(40, 30);
    Mask.Canvas.Brush.Color:= clWhite;
    Mask.Canvas.FillRect(Rect(0, 0, 40, 30));
    Shelter.OrigImage:= TBitmap.Create;            { Shelter owns it }
    Shelter.OrigImage.Assign(Mask);
    Shelter.Params.Reset;
    Shelter.SaveToFile(RainFile, Mask);
  FINALLY
    FreeAndNil(Mask);
    FreeAndNil(Shelter);
  END;

  Bmp:= LoadGraph(RainFile);
  TRY
    Assert.IsNotNull(Bmp, 'Precondition: the whole file loads');
    Assert.AreEqual(40, Bmp.Width, 'Precondition: the whole file loads');
  FINALLY
    FreeAndNil(Bmp);
  END;

  { The file ends with one byte per pixel (40 x 30 = 1200). Cut inside that block }
  Bytes:= TFile.ReadAllBytes(RainFile);
  SetLength(Bytes, Length(Bytes) - 100);
  TFile.WriteAllBytes(RainFile, Bytes);
  Assert.WillRaise(procedure begin TRainShelter.LoadBitmap(RainFile).Free; end, EReadError, 'Precondition: TRainShelter raises on the cut file');

  Bmp:= LoadGraph(RainFile);
  TRY
    Assert.IsNull(Bmp, 'A cut RainDrop file');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


{ Here TRainShelter does not raise: it finds no RainDrop header and returns NIL without a log line }
procedure TTestGraphLoader.TestLoadGraph_NotARainDropFile_LogsWarning;
var
  Bmp: TBitmap;
  RainFile: string;
  WarnsBefore, ErrorsBefore: Integer;
begin
  Assert.IsNotNull(AppDataCore, 'Precondition: the runner created AppDataCore');
  RainFile:= TPath.Combine(FTempDir, 'garbage' + RainDrop);
  TFile.WriteAllText(RainFile, 'This text is not a RainDrop file. It is longer than the header of the old format.');

  WarnsBefore := AppDataCore.RamLog.Count(TRUE, lvWarnings);   { Warnings and errors }
  ErrorsBefore:= AppDataCore.RamLog.Count(TRUE, lvErrors);
  Bmp:= LoadGraph(RainFile);
  TRY
    Assert.IsNull(Bmp, 'Text in a .RainDrop file');
  FINALLY
    FreeAndNil(Bmp);
  END;
  Assert.AreEqual(WarnsBefore+ 1, AppDataCore.RamLog.Count(TRUE, lvWarnings), 'The refused file must leave one warning in the log');
  Assert.AreEqual(ErrorsBefore, AppDataCore.RamLog.Count(TRUE, lvErrors), 'A file that is not an image must not log an error');
end;


procedure TTestGraphLoader.TestLoadWB1_WrongSignature_LogsWarning;
var
  Bmp: TBitmap;
  WB1File: string;
  WarnsBefore, ErrorsBefore: Integer;
begin
  Assert.IsNotNull(AppDataCore, 'Precondition: the runner created AppDataCore');
  WB1File:= TPath.Combine(FTempDir, 'garbage.wb1');
  TFile.WriteAllText(WB1File, 'This text is not a WebShots picture. It is longer than the signature of 8 bytes.');

  WarnsBefore := AppDataCore.RamLog.Count(TRUE, lvWarnings);   { Warnings and errors }
  ErrorsBefore:= AppDataCore.RamLog.Count(TRUE, lvErrors);
  Bmp:= LoadWB1(WB1File);
  TRY
    Assert.IsNull(Bmp, 'Text in a .wb1 file');
  FINALLY
    FreeAndNil(Bmp);
  END;
  Assert.AreEqual(WarnsBefore+ 1, AppDataCore.RamLog.Count(TRUE, lvWarnings), 'The refused file must leave one warning in the log');
  Assert.AreEqual(ErrorsBefore, AppDataCore.RamLog.Count(TRUE, lvErrors), 'A file that is not an image must not log an error');
end;


{ LoadPNG can run on a worker thread, so its bitmap must come back with no canvas DC (why: LightVcl.Graph.Bitmap.ReleaseCanvasDC) }
procedure TTestGraphLoader.TestLoadPNG_LeavesNoCanvasDC;
var
  Png: TPngImage;
  Plain, Bmp: TBitmap;
begin
  CreateTempPngFile;

  Png:= TPngImage.Create;
  Plain:= TBitmap.Create;
  TRY
    Png.LoadFromFile(FTempPngFile);
    Plain.Assign(Png);
    Assert.IsTrue(Plain.Canvas.HandleAllocated, 'Precondition: a plain TBitmap.Assign of a PNG leaves the canvas DC behind. If it does not, this test proves nothing');
  FINALLY
    FreeAndNil(Plain);
    FreeAndNil(Png);
  END;

  Bmp:= LoadPNG(FTempPngFile);
  TRY
    Assert.IsNotNull(Bmp, 'LoadPNG should return a bitmap');
    Assert.IsFalse(Bmp.Canvas.HandleAllocated, 'The bitmap of LoadPNG must not carry a canvas DC');
    Assert.AreEqual(0, Bmp.Canvas.LockCount, 'LoadPNG must give the canvas lock back');
    AssertPixel(Bmp, 10, 10, clYellow, 0, 'Releasing the DC must lose no pixel');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


{ LoadICO / LoadEMF Tests

  Both return a bitmap that a worker thread may free, so the bitmap must come back with no canvas DC
  (why: LightVcl.Graph.Bitmap.ReleaseCanvasDC). The pixel checks prove that releasing the DC lost nothing. }

{ 32x32 icon: red, with a 16x16 blue block in the top-left corner, fully opaque. }
procedure TTestGraphLoader.TestLoadICO_LoadsPixels_AndLeavesNoCanvasDC;
var
  Color, Mask, Bmp: TBitmap;
  Info: TIconInfo;
  Ico: TIcon;
  IcoFile: string;
begin
  IcoFile:= TPath.Combine(FTempDir, 'test.ico');
  Color:= TBitmap.Create;
  Mask := TBitmap.Create;
  Ico  := TIcon.Create;
  TRY
    Color.PixelFormat:= pf24bit;
    Color.SetSize(32, 32);
    Color.Canvas.Brush.Color:= clRed;
    Color.Canvas.FillRect(Rect(0, 0, 32, 32));
    Color.Canvas.Brush.Color:= clBlue;
    Color.Canvas.FillRect(Rect(0, 0, 16, 16));

    Mask.Monochrome:= TRUE;
    Mask.SetSize(32, 32);
    Mask.Canvas.Brush.Color:= clBlack;           { a black mask pixel = an opaque icon pixel }
    Mask.Canvas.FillRect(Rect(0, 0, 32, 32));

    Info.fIcon   := TRUE;
    Info.xHotspot:= 0;
    Info.yHotspot:= 0;
    Info.hbmMask := Mask.Handle;
    Info.hbmColor:= Color.Handle;
    Ico.Handle:= CreateIconIndirect(Info);
    Assert.AreNotEqual<HICON>(0, Ico.Handle, 'Precondition: Windows made the test icon');
    Ico.SaveToFile(IcoFile);
  FINALLY
    FreeAndNil(Ico);
    FreeAndNil(Mask);
    FreeAndNil(Color);
  END;

  Bmp:= LoadICO(IcoFile);
  TRY
    Assert.IsNotNull(Bmp, 'LoadICO should return a bitmap');
    Assert.IsFalse(Bmp.Canvas.HandleAllocated, 'The bitmap of LoadICO must not carry a canvas DC');
    Assert.AreEqual(0, Bmp.Canvas.LockCount, 'LoadICO must give the canvas lock back');
    Assert.AreEqual(32, Bmp.Width,  'Icon width');
    Assert.AreEqual(32, Bmp.Height, 'Icon height');
    AssertPixel(Bmp,  8,  8, clBlue, 0, 'LoadICO top-left block');
    AssertPixel(Bmp, 24, 24, clRed,  0, 'LoadICO body');
    AssertPixel(Bmp, 24,  8, clRed,  0, 'LoadICO top-right (a mirrored load would be blue)');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


{ 32x32 icon with an alpha channel: the left half opaque blue, the right half fully transparent.
  TIcon.AssignTo leaves the canvas DC behind only for an icon with an alpha channel (for the others its last step reads
  Bmp.Handle, which frees the DC). So the test first shows, on a plain bitmap, that this icon is of that kind. }
procedure TTestGraphLoader.TestLoadICO_AlphaIcon_LeavesNoCanvasDC;
type
  TQuadRow = array[0..31] of TRGBQuad;
  PQuadRow = ^TQuadRow;
var
  Color, Mask, Plain, Bmp: TBitmap;
  Info: TIconInfo;
  Ico: TIcon;
  IcoFile: string;
  Row: PQuadRow;
  x, y: Integer;
begin
  IcoFile:= TPath.Combine(FTempDir, 'alpha.ico');
  Color:= TBitmap.Create;
  Mask := TBitmap.Create;
  Ico  := TIcon.Create;
  TRY
    Color.PixelFormat:= pf32bit;
    Color.SetSize(32, 32);
    for y:= 0 to 31 do
     begin
      Row:= Color.ScanLine[y];
      for x:= 0 to 31 do
       begin
        Row^[x]:= Default(TRGBQuad);              { transparent black }
        if x < 16 then
         begin
          Row^[x].rgbBlue    := 255;
          Row^[x].rgbReserved:= 255;              { opaque }
         end;
       end;
     end;

    Mask.Monochrome:= TRUE;
    Mask.SetSize(32, 32);
    Mask.Canvas.Brush.Color:= clBlack;
    Mask.Canvas.FillRect(Rect(0, 0, 32, 32));

    Info.fIcon   := TRUE;
    Info.xHotspot:= 0;
    Info.yHotspot:= 0;
    Info.hbmMask := Mask.Handle;
    Info.hbmColor:= Color.Handle;
    Ico.Handle:= CreateIconIndirect(Info);
    Assert.AreNotEqual<HICON>(0, Ico.Handle, 'Precondition: Windows made the test icon');
    Ico.SaveToFile(IcoFile);
  FINALLY
    FreeAndNil(Ico);
    FreeAndNil(Mask);
    FreeAndNil(Color);
  END;

  Ico  := TIcon.Create;
  Plain:= TBitmap.Create;
  TRY
    Ico.LoadFromFile(IcoFile);
    Plain.Assign(Ico);
    Assert.IsTrue(Plain.Canvas.HandleAllocated, 'Precondition: a plain TBitmap.Assign of this icon leaves the canvas DC behind. If it does not, the icon lost its alpha channel and this test proves nothing');
  FINALLY
    FreeAndNil(Plain);
    FreeAndNil(Ico);
  END;

  Bmp:= LoadICO(IcoFile);
  TRY
    Assert.IsNotNull(Bmp, 'LoadICO should return a bitmap');
    Assert.IsFalse(Bmp.Canvas.HandleAllocated, 'The bitmap of LoadICO must not carry a canvas DC, also for an icon with an alpha channel');
    Assert.AreEqual(32, Bmp.Width,  'Icon width');
    Assert.AreEqual(32, Bmp.Height, 'Icon height');
    Assert.AreEqual(pf32bit, Bmp.PixelFormat, 'An icon is loaded as a 32-bit bitmap');
    Row:= Bmp.ScanLine[8];
    Assert.AreEqual(255, Integer(Row^[8].rgbReserved),  'Opaque half: alpha');
    Assert.AreEqual(255, Integer(Row^[8].rgbBlue),      'Opaque half: blue');
    Assert.AreEqual(0,   Integer(Row^[8].rgbRed),       'Opaque half: red');
    Assert.AreEqual(0,   Integer(Row^[24].rgbReserved), 'Transparent half: alpha (255 here would mean a mirrored or flattened load)');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


procedure TTestGraphLoader.TestLoadICO_NonExistentFile;
begin
  Assert.WillRaise(
    procedure
    begin
      LoadICO(TPath.Combine(FTempDir, 'missing.ico'));
    end,
    EFileNotFoundException, 'A missing file must raise EFileNotFoundException');
end;


{ 100x100 metafile: yellow, with a 50x50 navy block in the top-left corner. }
procedure TTestGraphLoader.TestLoadEMF_LoadsPixels_AndLeavesNoCanvasDC;
var
  Metafile: TMetafile;
  MetaCanvas: TMetafileCanvas;
  Bmp: TBitmap;
  EmfFile: string;
begin
  EmfFile:= TPath.Combine(FTempDir, 'test.emf');
  Metafile:= TMetafile.Create;
  TRY
    Metafile.Enhanced:= TRUE;
    Metafile.SetSize(100, 100);
    MetaCanvas:= TMetafileCanvas.Create(Metafile, 0);
    TRY
      MetaCanvas.Pen.Style:= psClear;
      MetaCanvas.Brush.Color:= clYellow;
      MetaCanvas.FillRect(Rect(0, 0, 100, 100));
      MetaCanvas.Brush.Color:= clNavy;
      MetaCanvas.FillRect(Rect(0, 0, 50, 50));
    FINALLY
      FreeAndNil(MetaCanvas);     { Freeing the canvas writes the drawing into the metafile }
    END;
    Metafile.SaveToFile(EmfFile);
  FINALLY
    FreeAndNil(Metafile);
  END;

  Bmp:= LoadEMF(EmfFile);
  TRY
    Assert.IsNotNull(Bmp, 'LoadEMF should return a bitmap');
    Assert.IsFalse(Bmp.Canvas.HandleAllocated, 'The bitmap of LoadEMF must not carry a canvas DC');
    Assert.AreEqual(100, Bmp.Width,  'Metafile width');
    Assert.AreEqual(100, Bmp.Height, 'Metafile height');
    AssertPixel(Bmp, 20, 20, clNavy,   0, 'LoadEMF top-left block');
    AssertPixel(Bmp, 80, 80, clYellow, 0, 'LoadEMF body');
    AssertPixel(Bmp, 80, 20, clYellow, 0, 'LoadEMF top-right (a mirrored load would be navy)');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


procedure TTestGraphLoader.TestLoadEMF_NonExistentFile;
begin
  Assert.WillRaise(
    procedure
    begin
      LoadEMF(TPath.Combine(FTempDir, 'missing.emf'));
    end,
    EFileNotFoundException, 'A missing file must raise EFileNotFoundException');
end;


{ 120x40 metafile: yellow, with a navy block 30 wide over the full height at the left.
  A load that swaps width and height gives 40x120, where the pixel (100, 20) does not exist. }
procedure TTestGraphLoader.TestLoadEMF_NotSquare_KeepsWidthAndHeightApart;
var
  Metafile: TMetafile;
  MetaCanvas: TMetafileCanvas;
  Bmp: TBitmap;
  EmfFile: string;
begin
  EmfFile:= TPath.Combine(FTempDir, 'wide.emf');
  Metafile:= TMetafile.Create;
  TRY
    Metafile.Enhanced:= TRUE;
    Metafile.SetSize(120, 40);
    MetaCanvas:= TMetafileCanvas.Create(Metafile, 0);
    TRY
      MetaCanvas.Pen.Style:= psClear;
      MetaCanvas.Brush.Color:= clYellow;
      MetaCanvas.FillRect(Rect(0, 0, 120, 40));
      MetaCanvas.Brush.Color:= clNavy;
      MetaCanvas.FillRect(Rect(0, 0, 30, 40));
    FINALLY
      FreeAndNil(MetaCanvas);     { Freeing the canvas writes the drawing into the metafile }
    END;
    Metafile.SaveToFile(EmfFile);
  FINALLY
    FreeAndNil(Metafile);
  END;

  Bmp:= LoadEMF(EmfFile);
  TRY
    Assert.IsNotNull(Bmp, 'LoadEMF should return a bitmap');
    Assert.AreEqual(120, Bmp.Width,  'Metafile width');
    Assert.AreEqual(40,  Bmp.Height, 'Metafile height');
    Assert.AreEqual(0, Bmp.Canvas.LockCount, 'LoadEMF must give the canvas lock back');
    Assert.IsFalse(Bmp.Canvas.HandleAllocated, 'The bitmap of LoadEMF must not carry a canvas DC');
    AssertPixel(Bmp,  10, 35, clNavy,   0, 'Left block, near the bottom');
    AssertPixel(Bmp, 100, 20, clYellow, 0, 'Body, far right');
    AssertPixel(Bmp,  40,  5, clYellow, 0, 'Body, just right of the block');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


{ A file with the .ico name that holds no icon: LoadICO logs the error and returns NIL, it never raises }
procedure TTestGraphLoader.TestLoadICO_CorruptFile_ReturnsNil;
var
  Bmp: TBitmap;
  IcoFile: string;
begin
  IcoFile:= TPath.Combine(FTempDir, 'garbage.ico');
  TFile.WriteAllText(IcoFile, 'This text is not an icon. It is longer than an icon header, so the reader gets past the size check.');
  Bmp:= LoadICO(IcoFile);
  TRY
    Assert.IsNull(Bmp, 'Text in an .ico file');
  FINALLY
    FreeAndNil(Bmp);
  END;

  { A true icon header (reserved 0, type 1, 1 image) with nothing after it }
  IcoFile:= TPath.Combine(FTempDir, 'truncated.ico');
  TFile.WriteAllBytes(IcoFile, TBytes.Create(0, 0, 1, 0, 1, 0));
  Bmp:= LoadICO(IcoFile);
  TRY
    Assert.IsNull(Bmp, 'An icon header with no image behind it');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


{ A file with the .emf name that holds no metafile: LoadEMF logs the error and returns NIL, it never raises }
procedure TTestGraphLoader.TestLoadEMF_CorruptFile_ReturnsNil;
var
  Bmp: TBitmap;
  EmfFile: string;
begin
  EmfFile:= TPath.Combine(FTempDir, 'garbage.emf');
  TFile.WriteAllText(EmfFile, 'This text is not a metafile. It is made longer than the 88 bytes of an enhanced metafile header, so the reader has a whole header to judge.');
  Bmp:= LoadEMF(EmfFile);
  TRY
    Assert.IsNull(Bmp, 'Text in an .emf file');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;




{ Log level of a load failure }

{ A web page saved as .jpg (a soft 404 from a wallpaper site) is the user's data, not a fault of the program:
  one warning line, and the log window does not pop up although ShowLogOnError is TRUE }
procedure TTestGraphLoader.TestLoadGraph_HtmlNamedJpg_LogsWarningWithoutPopUp;
VAR
  Counter: TLoaderPopUpCounter;
  CounterRef: ILogObserver;
  OldShow, GotBitmap: Boolean;
  WarnsBefore, ErrorsBefore: Integer;
  HtmlFile: string;
  Bmp: TBitmap;
begin
  Assert.IsNotNull(AppDataCore, 'Precondition: the runner created AppDataCore');
  Assert.IsNotNull(AppDataCore.RamLog, 'Precondition: AppDataCore has its log');

  HtmlFile:= TPath.Combine(FTempDir, 'soft404.jpg');
  TFile.WriteAllText(HtmlFile, '<!DOCTYPE html>'#13#10'<html lang="en"><head><title>HD Wallpapers</title></head>'#13#10
                             + '<body><p>' + StringOfChar('x', 30000) + '</p></body></html>', TEncoding.ASCII);

  Counter:= TLoaderPopUpCounter.Create;
  CounterRef:= Counter;
  OldShow:= AppDataCore.ShowLogOnError;
  AppDataCore.RamLog.RegisterLogObserver(CounterRef);
  try
    AppDataCore.ShowLogOnError:= TRUE;
    WarnsBefore := AppDataCore.RamLog.Count(TRUE, lvWarnings);   { Warnings and errors }
    ErrorsBefore:= AppDataCore.RamLog.Count(TRUE, lvErrors);

    Bmp:= LoadGraph(HtmlFile);
    GotBitmap:= Bmp <> NIL;
    FreeAndNil(Bmp);

    Assert.IsFalse(GotBitmap, 'An HTML page is not an image');
    Assert.AreEqual(WarnsBefore+ 1, AppDataCore.RamLog.Count(TRUE, lvWarnings), 'One line at warning level or above');
    Assert.AreEqual(ErrorsBefore, AppDataCore.RamLog.Count(TRUE, lvErrors), 'A file that is not an image must not log an error');
    Assert.AreEqual(0, Counter.PopUps, 'A file that is not an image must not pop up the log window');
  finally
    AppDataCore.RamLog.UnregisterLogObserver(CounterRef);
    AppDataCore.ShowLogOnError:= OldShow;
  end;
end;


{ Control: a file that cannot be opened (another handle holds it with no sharing) is a real I/O failure and stays an error }
procedure TTestGraphLoader.TestLoadGraph_LockedFile_LogsError;
VAR
  Counter: TLoaderPopUpCounter;
  CounterRef: ILogObserver;
  OldShow, GotBitmap: Boolean;
  ErrorsBefore, WarnsBefore: Integer;
  Lock: TFileStream;
  Bmp: TBitmap;
begin
  Assert.IsNotNull(AppDataCore, 'Precondition: the runner created AppDataCore');
  CreateTempBmpFile;

  Counter:= TLoaderPopUpCounter.Create;
  CounterRef:= Counter;
  OldShow:= AppDataCore.ShowLogOnError;
  AppDataCore.RamLog.RegisterLogObserver(CounterRef);
  try
    AppDataCore.ShowLogOnError:= TRUE;
    ErrorsBefore:= AppDataCore.RamLog.Count(TRUE, lvErrors);
    WarnsBefore := AppDataCore.RamLog.Count(TRUE, lvWarnings);   { Warnings and errors }

    Lock:= TFileStream.Create(FTempBmpFile, fmOpenReadWrite OR fmShareExclusive);
    TRY
      Bmp:= LoadGraph(FTempBmpFile);
      GotBitmap:= Bmp <> NIL;
      FreeAndNil(Bmp);
    FINALLY
      FreeAndNil(Lock);
    END;

    Assert.IsFalse(GotBitmap, 'A locked file gives NIL');
    { Exactly one: DetectGraphFormatBySig (LightCore.Graphics) only raises; LoadGraph catches the exception and logs it }
    Assert.AreEqual(ErrorsBefore+ 1, AppDataCore.RamLog.Count(TRUE, lvErrors), 'A locked file must log exactly one error');
    Assert.AreEqual(WarnsBefore+ 1, AppDataCore.RamLog.Count(TRUE, lvWarnings), 'A locked file must log one line at warning level or above: the error, no warning');
    Assert.IsTrue(Counter.PopUps > 0, 'An error pops up the log window when ShowLogOnError is TRUE');
  finally
    AppDataCore.RamLog.UnregisterLogObserver(CounterRef);
    AppDataCore.ShowLogOnError:= OldShow;
  end;
end;


initialization
  TDUnitX.RegisterTestFixture(TTestGraphLoader);

end.
