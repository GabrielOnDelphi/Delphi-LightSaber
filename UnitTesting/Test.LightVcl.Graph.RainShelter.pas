unit Test.LightVcl.Graph.RainShelter;

{=============================================================================================================
   Unit tests for LightVcl.Graph.RainShelter.pas (the RRaindropParams record in LightCore.Graph.RainDropParams.pas is tested in Test.LightCore.Graph.RainDropParams.pas)
   The unit these tests were written against, LightVcl.Graph.Loader.RainDrop.pas, no longer
   exists: it was split into those two. The routine IsRainDrop is now called IsRainShelter
   (LightVcl.Graph.RainShelter.pas:67) and does the same thing - it compares the file
   extension against the constant RainDrop.
   Tests the RainDrop file format and the TRainShelter class.

   Includes TestInsight support: define TESTINSIGHT in project options.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  Vcl.Graphics;

type
  [TestFixture]
  TTestRainDrop = class
  private
    FTestDir: string;
    FTestFile: string;
    FTestBitmap: TBitmap;
    function CreateTestBitmap(Width, Height: Integer): TBitmap;
    function CreateTestMaskBitmap(Width, Height: Integer): TBitmap;
    procedure writeOldFile(Version: Word; MapBytes: Integer; WithParams: Boolean= FALSE);
    procedure writeLisaShelterFile(Version: Word);
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { IsRainShelter Tests }
    [Test]
    procedure TestIsRainShelter_ValidExtension;

    [Test]
    procedure TestIsRainShelter_InvalidExtension;

    [Test]
    procedure TestIsRainShelter_CaseInsensitive;

    [Test]
    procedure TestIsRainShelter_EmptyString;

    { TRainShelter Tests }

    [Test]
    procedure TestRainShelter_SaveLoad_RoundTrip;

    [Test]
    procedure TestRainShelter_SaveLoad_Params;

    [Test]
    procedure TestRainShelter_SaveLoad_PixelMap;

    [Test]
    procedure TestRainShelter_LoadFromFile_InvalidFile;

    [Test]
    procedure TestRainShelter_Save_ChangesExtension;

    [Test]
    procedure TestRainShelter_Clear_ResetsPixelMap;

    { The old format: header 'Shelter', version 1 }
    [Test]
    procedure TestRainShelter_OldFormat_Loads;

    [Test]
    procedure TestRainShelter_OldFormat_KeepsItsParams;

    [Test]
    procedure TestRainShelter_OldFormat_SavesInTheCurrentFormat;

    [Test]
    procedure TestRainShelter_OldFormat_UnknownVersion_ReturnsFalse;

    [Test]
    procedure TestRainShelter_OldFormat_CutFile_Raises;

    { The format between the old one and the current one: 'LiSa', then signature 'Shelter', version 1 or 3 }
    [Test]
    [TestCase('Version 1', '1')]
    [TestCase('Version 3', '3')]
    procedure TestRainShelter_LisaShelter_Loads(Version: Integer);

    [Test]
    procedure TestRainShelter_LisaShelter_UnknownVersion_ReturnsFalse;

    { TRainShelter.LoadBitmap Tests - this class method replaced the standalone LoadRainShelter routine when the unit was split }
    [Test]
    procedure TestLoadRainShelter_ValidFile;

    [Test]
    procedure TestLoadRainShelter_InvalidFile;
  end;


implementation

uses
  Vcl.Imaging.jpeg,
  LightVcl.Graph.RainShelter,
  LightCore.Graph.RainDropParams,
  LightCore.IO,              { RainDrop - the '.RainDrop' file extension constant, LightCore.IO.pas:138 }
  Test.RunFolder;

CONST
  RunPrefix = 'TestVclRainShelter';


{ Helper Methods }

function TTestRainDrop.CreateTestBitmap(Width, Height: Integer): TBitmap;
begin
  Result:= TBitmap.Create;
  Result.SetSize(Width, Height);
  Result.PixelFormat:= pf24bit;
  Result.Canvas.Brush.Color:= clBlue;
  Result.Canvas.FillRect(Rect(0, 0, Width, Height));
end;


function TTestRainDrop.CreateTestMaskBitmap(Width, Height: Integer): TBitmap;
VAR
  x, y: Integer;
begin
  Result:= TBitmap.Create;
  Result.SetSize(Width, Height);
  Result.PixelFormat:= pf24bit;
  Result.Canvas.Brush.Color:= clWhite;
  Result.Canvas.FillRect(Rect(0, 0, Width, Height));

  { Add some pink pixels to mark water drop positions }
  for x:= 0 to Width-1 do
    for y:= 0 to Height-1 do
      if ((x + y) mod 10 = 0)
      then Result.Canvas.Pixels[x, y]:= clFuchsia;
end;


procedure TTestRainDrop.Setup;
begin
  FTestDir:= NewRunFolder(RunPrefix);
  FTestFile:= TPath.Combine(FTestDir, 'RainDropTest_' + IntToStr(Random(MaxInt)) + RainDrop);
  FTestBitmap:= NIL;
end;


procedure TTestRainDrop.TearDown;
begin
  FreeAndNil(FTestBitmap);
  DeleteRunFolder(FTestDir, RunPrefix);
  FTestDir:= '';
end;


{ IsRainShelter Tests }

procedure TTestRainDrop.TestIsRainShelter_ValidExtension;
begin
  Assert.IsTrue(IsRainShelter('test.RainDrop'), 'Should recognize .RainDrop extension');
  Assert.IsTrue(IsRainShelter('c:\path\to\file.RainDrop'), 'Should recognize full path with .RainDrop');
end;


procedure TTestRainDrop.TestIsRainShelter_InvalidExtension;
begin
  Assert.IsFalse(IsRainShelter('test.jpg'), 'Should not recognize .jpg');
  Assert.IsFalse(IsRainShelter('test.png'), 'Should not recognize .png');
  Assert.IsFalse(IsRainShelter('test.bmp'), 'Should not recognize .bmp');
  Assert.IsFalse(IsRainShelter('test.txt'), 'Should not recognize .txt');
end;


procedure TTestRainDrop.TestIsRainShelter_CaseInsensitive;
begin
  Assert.IsTrue(IsRainShelter('test.RAINDROP'), 'Should be case-insensitive (upper)');
  Assert.IsTrue(IsRainShelter('test.raindrop'), 'Should be case-insensitive (lower)');
  Assert.IsTrue(IsRainShelter('test.RaInDrOp'), 'Should be case-insensitive (mixed)');
end;


procedure TTestRainDrop.TestIsRainShelter_EmptyString;
begin
  Assert.IsFalse(IsRainShelter(''), 'Empty string should return false');
end;


{ TRainShelter Tests }

procedure TTestRainDrop.TestRainShelter_SaveLoad_RoundTrip;
VAR
  WriteShelter, ReadShelter: TRainShelter;
  Mask: TBitmap;
begin
  WriteShelter:= TRainShelter.Create;
  ReadShelter:= TRainShelter.Create;
  Mask:= NIL;
  TRY
    { Setup write shelter }
    WriteShelter.OrigImage:= CreateTestBitmap(100, 100);
    WriteShelter.Params.Reset;
    WriteShelter.Params.TargetFPS:= 30;
    Mask:= CreateTestMaskBitmap(100, 100);

    { Save }
    WriteShelter.SaveToFile(FTestFile, Mask);

    Assert.IsTrue(TFile.Exists(FTestFile), 'File should exist after save');

    { Load }
    Assert.IsTrue(ReadShelter.LoadFromFile(FTestFile), 'LoadFromFile should return true');
    Assert.IsNotNull(ReadShelter.OrigImage, 'OrigImage should not be nil after load');
    Assert.AreEqual(100, ReadShelter.OrigImage.Width, 'Image width mismatch');
    Assert.AreEqual(100, ReadShelter.OrigImage.Height, 'Image height mismatch');
  FINALLY
    FreeAndNil(Mask);
    FreeAndNil(WriteShelter);
    FreeAndNil(ReadShelter);
  END;
end;


procedure TTestRainDrop.TestRainShelter_SaveLoad_Params;
VAR
  WriteShelter, ReadShelter: TRainShelter;
  Mask: TBitmap;
begin
  WriteShelter:= TRainShelter.Create;
  ReadShelter:= TRainShelter.Create;
  Mask:= NIL;
  TRY
    { Setup write shelter with specific params }
    WriteShelter.OrigImage:= CreateTestBitmap(50, 50);
    WriteShelter.Params.TargetFPS:= 60;
    WriteShelter.Params.Damping:= 25;
    WriteShelter.Params.WaveAplitude:= 3;
    WriteShelter.Params.WaveTravelDist:= 200;
    WriteShelter.Params.DropInterval:= 75;
    Mask:= CreateTestMaskBitmap(50, 50);

    { Save and load }
    WriteShelter.SaveToFile(FTestFile, Mask);
    ReadShelter.LoadFromFile(FTestFile);

    { Verify params }
    Assert.AreEqual(WriteShelter.Params.TargetFPS, ReadShelter.Params.TargetFPS, 'TargetFPS mismatch');
    Assert.AreEqual(WriteShelter.Params.Damping, ReadShelter.Params.Damping, 'Damping mismatch');
    Assert.AreEqual(WriteShelter.Params.WaveAplitude, ReadShelter.Params.WaveAplitude, 'WaveAplitude mismatch');
    Assert.AreEqual(WriteShelter.Params.WaveTravelDist, ReadShelter.Params.WaveTravelDist, 'WaveTravelDist mismatch');
    Assert.AreEqual(WriteShelter.Params.DropInterval, ReadShelter.Params.DropInterval, 'DropInterval mismatch');
  FINALLY
    FreeAndNil(Mask);
    FreeAndNil(WriteShelter);
    FreeAndNil(ReadShelter);
  END;
end;


procedure TTestRainDrop.TestRainShelter_SaveLoad_PixelMap;
VAR
  WriteShelter, ReadShelter: TRainShelter;
  Mask: TBitmap;
  x, y: Integer;
  ExpectedPixel: Boolean;
begin
  WriteShelter:= TRainShelter.Create;
  ReadShelter:= TRainShelter.Create;
  Mask:= NIL;
  TRY
    { Setup with 20x20 image for faster test }
    WriteShelter.OrigImage:= CreateTestBitmap(20, 20);
    WriteShelter.Params.Reset;
    Mask:= CreateTestMaskBitmap(20, 20);

    { Save and load }
    WriteShelter.SaveToFile(FTestFile, Mask);
    ReadShelter.LoadFromFile(FTestFile);

    { Verify pixel map dimensions }
    Assert.AreEqual(20, Length(ReadShelter.PixelMap), 'PixelMap width mismatch');
    Assert.AreEqual(20, Length(ReadShelter.PixelMap[0]), 'PixelMap height mismatch');

    { Verify pixel map values match the mask (pink pixels = true) }
    for x:= 0 to 19 do
      for y:= 0 to 19 do
        begin
          ExpectedPixel:= ((x + y) mod 10 = 0);  { Same pattern as CreateTestMaskBitmap }
          Assert.AreEqual(ExpectedPixel, ReadShelter.PixelMap[x, y],
            Format('PixelMap[%d,%d] mismatch', [x, y]));
        end;
  FINALLY
    FreeAndNil(Mask);
    FreeAndNil(WriteShelter);
    FreeAndNil(ReadShelter);
  END;
end;


procedure TTestRainDrop.TestRainShelter_LoadFromFile_InvalidFile;
VAR
  Shelter: TRainShelter;
  TempFile: string;
  Stream: TFileStream;
begin
  Shelter:= TRainShelter.Create;
  TempFile:= TPath.Combine(FTestDir, 'InvalidRainDrop_' + IntToStr(Random(MaxInt)) + RainDrop);
  TRY
    { Create an invalid file (just random data) }
    Stream:= TFileStream.Create(TempFile, fmCreate);
    TRY
      Stream.WriteData(Integer(12345));
      Stream.WriteData(Integer(67890));
    FINALLY
      FreeAndNil(Stream);
    END;

    { Try to load - should return false, not crash }
    Assert.IsFalse(Shelter.LoadFromFile(TempFile), 'LoadFromFile should return false for invalid file');
    Assert.IsTrue(Shelter.OrigImage = NIL, 'OrigImage should remain nil for invalid file');
  FINALLY
    FreeAndNil(Shelter);
    DeleteFileInFolder(TempFile, FTestDir);
  END;
end;


procedure TTestRainDrop.TestRainShelter_Save_ChangesExtension;
VAR
  Shelter: TRainShelter;
  Mask: TBitmap;
  JpgFileName, ExpectedRainDropFile: string;
begin
  Shelter:= TRainShelter.Create;
  Mask:= NIL;
  JpgFileName:= TPath.Combine(FTestDir, 'TestImage_' + IntToStr(Random(MaxInt)) + '.jpg');
  ExpectedRainDropFile:= ChangeFileExt(JpgFileName, RainDrop);
  TRY
    { Setup shelter with a .jpg filename }
    Shelter.OrigImage:= CreateTestBitmap(50, 50);
    Shelter.FileName:= JpgFileName;  { Not a RainDrop extension }
    Shelter.Params.Reset;
    Mask:= CreateTestMaskBitmap(50, 50);

    { Call Save (not SaveToFile) - should change extension }
    Shelter.Save(Mask);

    { Verify it created a .RainDrop file }
    Assert.IsTrue(TFile.Exists(ExpectedRainDropFile), 'Save should create .RainDrop file');
    Assert.IsFalse(TFile.Exists(JpgFileName), 'Original .jpg should not be created');
  FINALLY
    FreeAndNil(Mask);
    FreeAndNil(Shelter);
    DeleteFileInFolder(ExpectedRainDropFile, FTestDir);
    DeleteFileInFolder(JpgFileName, FTestDir);
  END;
end;


procedure TTestRainDrop.TestRainShelter_Clear_ResetsPixelMap;
VAR
  Shelter: TRainShelter;
  Mask: TBitmap;
  Stream: TFileStream;
  InvalidFile: string;
begin
  Shelter:= TRainShelter.Create;
  Mask:= NIL;
  InvalidFile:= TPath.Combine(FTestDir, 'InvalidRainDrop_' + IntToStr(Random(MaxInt)) + RainDrop);
  TRY
    { Setup and save a shelter with pixel map data }
    Shelter.OrigImage:= CreateTestBitmap(20, 20);
    Shelter.Params.Reset;
    Mask:= CreateTestMaskBitmap(20, 20);
    Shelter.SaveToFile(FTestFile, Mask);

    { Load the file - this populates PixelMap }
    Shelter.LoadFromFile(FTestFile);
    Assert.AreEqual(20, Length(Shelter.PixelMap), 'PixelMap should be populated after load');

    { LoadFromFile calls Clear first. An invalid file stops right after the header check,
      so only Clear can empty what the valid load left behind. }
    Stream:= TFileStream.Create(InvalidFile, fmCreate);
    TRY
      Stream.WriteData(Integer(12345));
      Stream.WriteData(Integer(67890));
    FINALLY
      FreeAndNil(Stream);
    END;

    Assert.IsFalse(Shelter.LoadFromFile(InvalidFile), 'The invalid file must not load');
    Assert.AreEqual(0, Length(Shelter.PixelMap), 'Clear must empty the PixelMap of the previous load');
    Assert.IsTrue(Shelter.OrigImage = NIL, 'Clear must free the OrigImage of the previous load');
  FINALLY
    FreeAndNil(Mask);
    FreeAndNil(Shelter);
    DeleteFileInFolder(InvalidFile, FTestDir);
  END;
end;


{ THE OLD FORMAT }

CONST
  OldW = 30;
  OldH = 20;

{ Writes FTestFile byte for byte as the old program did: 'Shelter', version, width, height, 1024 bytes, size of the JPG, JPG,
  marker $50505050, one byte per pixel, column by column (255 = water). Here column 3 is water from line 5 down.
  WithParams = as the later builds wrote it: the length of 'Shelter' (Cardinal) comes first, and the 1024 bytes, all zero in the oldest files,
  begin with Damping, TargetFPS, WaveAplitude, WaveTravelDist, DropInterval. }
procedure TTestRainDrop.writeOldFile(Version: Word; MapBytes: Integer; WithParams: Boolean= FALSE);
CONST
  Signature: AnsiString = 'Shelter';
  OldParams: array[0..4] of Integer = (33, 40, 3, 70, 220);
VAR
  Stream: TFileStream;
  Jpg: TJPEGImage;
  JpgStream: TMemoryStream;
  Zeros, Map: TBytes;
  y: Integer;
begin
  SetLength(Zeros, 1024);
  if WithParams
  then Move(OldParams[0], Zeros[0], SizeOf(OldParams));
  SetLength(Map, OldW* OldH);
  for y:= 5 to OldH- 1 do
    Map[3* OldH+ y]:= 255;

  FreeAndNil(FTestBitmap);
  FTestBitmap:= CreateTestBitmap(OldW, OldH);
  JpgStream:= NIL;
  Stream:= NIL;
  Jpg:= TJPEGImage.Create;
  TRY
    JpgStream:= TMemoryStream.Create;
    Jpg.Assign(FTestBitmap);
    Jpg.SaveToStream(JpgStream);

    Stream:= TFileStream.Create(FTestFile, fmCreate);
    if WithParams
    then Stream.WriteData(Cardinal(7));
    Stream.WriteBuffer(Signature[1], 7);
    Stream.WriteData(Version);
    Stream.WriteData(Cardinal(OldW));
    Stream.WriteData(Cardinal(OldH));
    Stream.WriteBuffer(Zeros[0], Length(Zeros));
    Stream.WriteData(Integer(JpgStream.Size));
    Stream.CopyFrom(JpgStream, 0);
    Stream.WriteData(Cardinal($50505050));
    Stream.WriteBuffer(Map[0], MapBytes);
  FINALLY
    FreeAndNil(Stream);
    FreeAndNil(JpgStream);
    FreeAndNil(Jpg);
  END;
end;


procedure TTestRainDrop.TestRainShelter_OldFormat_Loads;
VAR
  Shelter: TRainShelter;
  x, y: Integer;
begin
  writeOldFile(1, OldW* OldH);
  Shelter:= TRainShelter.Create;
  TRY
    Shelter.Params.Reset;
    Shelter.Params.TargetFPS:= 60;       { Left from another file: must not survive the load }
    Assert.IsTrue(Shelter.LoadFromFile(FTestFile), 'The old file must load');
    Assert.AreEqual(OldW, Shelter.OrigImage.Width);
    Assert.AreEqual(OldH, Shelter.OrigImage.Height);
    Assert.AreEqual(24, Shelter.Params.TargetFPS, 'This old file holds no parameters: the defaults count');
    for x:= 0 to OldW- 1 do
      for y:= 0 to OldH- 1 do
        Assert.AreEqual((x = 3) AND (y >= 5), Shelter.PixelMap[x, y], 'PixelMap '+ IntToStr(x)+ ','+ IntToStr(y));
  FINALLY
    FreeAndNil(Shelter);
  END;
end;


procedure TTestRainDrop.TestRainShelter_OldFormat_KeepsItsParams;
VAR Shelter: TRainShelter;
begin
  writeOldFile(1, OldW* OldH, TRUE);
  Shelter:= TRainShelter.Create;
  TRY
    Assert.IsTrue(Shelter.LoadFromFile(FTestFile), 'The old file must load');
    Assert.AreEqual(33 , Integer(Shelter.Params.Damping), 'Damping');
    Assert.AreEqual(40 , Shelter.Params.TargetFPS, 'TargetFPS');
    Assert.AreEqual(3  , Shelter.Params.WaveAplitude, 'WaveAplitude');
    Assert.AreEqual(70 , Shelter.Params.WaveTravelDist, 'WaveTravelDist');
    Assert.AreEqual(220, Shelter.Params.DropInterval, 'DropInterval');
    Assert.AreEqual(100, Shelter.Params.MouseDropInterv, 'Not in the old file: the default');
    Assert.IsTrue(Shelter.PixelMap[3, 5], 'The map must still be in place');
  FINALLY
    FreeAndNil(Shelter);
  END;
end;


procedure TTestRainDrop.TestRainShelter_OldFormat_SavesInTheCurrentFormat;
VAR
  Shelter: TRainShelter;
  Mask: TBitmap;
  Bytes: TBytes;
begin
  writeOldFile(1, OldW* OldH);
  Mask:= NIL;
  Shelter:= TRainShelter.Create;
  TRY
    Assert.IsTrue(Shelter.LoadFromFile(FTestFile), 'Precondition: the old file loads');
    Mask:= CreateTestMaskBitmap(OldW, OldH);
    Shelter.Save(Mask);

    Bytes:= TFile.ReadAllBytes(FTestFile);
    Assert.AreEqual('LiSa', TEncoding.ANSI.GetString(Bytes, 0, 4), 'Saving uses the current format');
    Assert.IsTrue(Shelter.LoadFromFile(FTestFile), 'The saved file must load');
    Assert.IsTrue(Shelter.PixelMap[0, 10], 'The map of the new mask');
    Assert.IsFalse(Shelter.PixelMap[3, 6], 'The map of the old file must be gone');
  FINALLY
    FreeAndNil(Mask);
    FreeAndNil(Shelter);
  END;
end;


procedure TTestRainDrop.TestRainShelter_OldFormat_UnknownVersion_ReturnsFalse;
VAR Shelter: TRainShelter;
begin
  writeOldFile(2, OldW* OldH);
  Shelter:= TRainShelter.Create;
  TRY
    Assert.IsFalse(Shelter.LoadFromFile(FTestFile));
    Assert.IsTrue(Shelter.OrigImage = NIL, 'No picture from a file it cannot read');
  FINALLY
    FreeAndNil(Shelter);
  END;
end;


{ The same as a cut file in the current format }
procedure TTestRainDrop.TestRainShelter_OldFormat_CutFile_Raises;
VAR Shelter: TRainShelter;
begin
  writeOldFile(1, OldW* OldH- 10);
  Shelter:= TRainShelter.Create;
  TRY
    Assert.WillRaise(procedure begin Shelter.LoadFromFile(FTestFile); end, EReadError);
  FINALLY
    FreeAndNil(Shelter);
  END;
end;


{ Writes FTestFile byte for byte as TRainShelter.SaveToFile did when its signature was 'Shelter' and the stream header already began with 'LiSa'
  (LightVcl.Graph.Loader.RainDrop.pas in the git commits 9933f982, version 1, and 1f642f18, version 3).
  The end of the file (size of the JPG, JPG, marker, map) is the same as in the oldest format, so it is taken from writeOldFile. }
procedure TTestRainDrop.writeLisaShelterFile(Version: Word);
CONST
  Magic    : AnsiString = 'LiSa';
  Signature: AnsiString = 'Shelter';
  Padding  : AnsiString = '<##LightSaber - Pattern of exactly 64 bytes for safety check.##>';
  OldParams: array[0..4] of Integer = (33, 40, 3, 70, 220);
  TailStart= 7+ 2+ 4+ 4+ 1024;       { 'Shelter', version, width, height, 1024 bytes }
VAR
  Stream: TFileStream;
  Bytes: TBytes;
begin
  writeOldFile(1, OldW* OldH);
  Bytes:= TFile.ReadAllBytes(FTestFile);

  Stream:= TFileStream.Create(FTestFile, fmCreate);
  TRY
    Stream.WriteBuffer(Magic[1], 4);
    Stream.WriteData(Cardinal(7));
    Stream.WriteBuffer(Signature[1], 7);
    Stream.WriteData(Version);
    Stream.WriteData(Cardinal(OldW));
    Stream.WriteData(Cardinal(OldH));
    Stream.WriteBuffer(OldParams[0], SizeOf(OldParams));
    Stream.WriteBuffer(Padding[1], 64);        { The end of the parameters }
    Stream.WriteBuffer(Padding[1], 64);        { The end of the header }
    Stream.WriteBuffer(Bytes[TailStart], Length(Bytes)- TailStart);
  FINALLY
    FreeAndNil(Stream);
  END;
end;


procedure TTestRainDrop.TestRainShelter_LisaShelter_Loads(Version: Integer);
VAR
  Shelter: TRainShelter;
  x, y: Integer;
begin
  writeLisaShelterFile(Version);
  Shelter:= TRainShelter.Create;
  TRY
    Assert.IsTrue(Shelter.LoadFromFile(FTestFile), 'The file must load');
    Assert.AreEqual(OldW, Shelter.OrigImage.Width);
    Assert.AreEqual(OldH, Shelter.OrigImage.Height);
    Assert.AreEqual(33 , Integer(Shelter.Params.Damping), 'Damping');
    Assert.AreEqual(40 , Shelter.Params.TargetFPS, 'TargetFPS');
    Assert.AreEqual(3  , Shelter.Params.WaveAplitude, 'WaveAplitude');
    Assert.AreEqual(70 , Shelter.Params.WaveTravelDist, 'WaveTravelDist');
    Assert.AreEqual(220, Shelter.Params.DropInterval, 'DropInterval');
    Assert.AreEqual(100, Shelter.Params.MouseDropInterv, 'Not in this file: the default');
    for x:= 0 to OldW- 1 do
      for y:= 0 to OldH- 1 do
        Assert.AreEqual((x = 3) AND (y >= 5), Shelter.PixelMap[x, y], 'PixelMap '+ IntToStr(x)+ ','+ IntToStr(y));
  FINALLY
    FreeAndNil(Shelter);
  END;
end;


procedure TTestRainDrop.TestRainShelter_LisaShelter_UnknownVersion_ReturnsFalse;
VAR Shelter: TRainShelter;
begin
  writeLisaShelterFile(2);
  Shelter:= TRainShelter.Create;
  TRY
    Assert.IsFalse(Shelter.LoadFromFile(FTestFile));
    Assert.IsTrue(Shelter.OrigImage = NIL, 'No picture from a file it cannot read');
  FINALLY
    FreeAndNil(Shelter);
  END;
end;


{ TRainShelter.LoadBitmap Tests - this class method replaced the standalone LoadRainShelter routine when the unit was split }

procedure TTestRainDrop.TestLoadRainShelter_ValidFile;
VAR
  Shelter: TRainShelter;
  Mask: TBitmap;
  LoadedBitmap: TBitmap;
begin
  Shelter:= TRainShelter.Create;
  Mask:= NIL;
  LoadedBitmap:= NIL;
  TRY
    { Create and save a valid RainDrop file }
    Shelter.OrigImage:= CreateTestBitmap(80, 60);
    Shelter.Params.Reset;
    Mask:= CreateTestMaskBitmap(80, 60);
    Shelter.SaveToFile(FTestFile, Mask);
    FreeAndNil(Shelter);

    { Use the TRainShelter.LoadBitmap class method }
    LoadedBitmap:= TRainShelter.LoadBitmap(FTestFile);

    Assert.IsNotNull(LoadedBitmap, 'TRainShelter.LoadBitmap should return a bitmap');
    Assert.AreEqual(80, LoadedBitmap.Width, 'Width mismatch');
    Assert.AreEqual(60, LoadedBitmap.Height, 'Height mismatch');
  FINALLY
    FreeAndNil(Mask);
    FreeAndNil(Shelter);
    FreeAndNil(LoadedBitmap);
  END;
end;


procedure TTestRainDrop.TestLoadRainShelter_InvalidFile;
VAR
  LoadedBitmap: TBitmap;
  TempFile: string;
  Stream: TFileStream;
begin
  TempFile:= TPath.Combine(FTestDir, 'InvalidRainDrop2_' + IntToStr(Random(MaxInt)) + RainDrop);
  LoadedBitmap:= NIL;
  TRY
    { Create an invalid file }
    Stream:= TFileStream.Create(TempFile, fmCreate);
    TRY
      Stream.WriteData(Integer(99999));
    FINALLY
      FreeAndNil(Stream);
    END;

    { LoadBitmap should return NIL for invalid files }
    LoadedBitmap:= TRainShelter.LoadBitmap(TempFile);
    Assert.IsTrue(LoadedBitmap = NIL, 'TRainShelter.LoadBitmap should return NIL for invalid file');
  FINALLY
    FreeAndNil(LoadedBitmap);
    DeleteFileInFolder(TempFile, FTestDir);
  END;
end;


initialization
  TDUnitX.RegisterTestFixture(TTestRainDrop);

end.
