unit Test.LightCore.TextFile;

{=============================================================================================================
   Unit tests for LightCore.TextFile
   Tests file read/write, UTF8/ANSI handling, BOM operations
=============================================================================================================}

interface

uses
  LightCore.IO,
  DUnitX.TestFramework,
  System.SysUtils,
  System.IOUtils,
  System.Classes;

type
  [TestFixture]
  TTestLightCoreTextFile = class
  private
    FTestFolder: string;
    FTestFile: string;
    procedure CleanupTestFiles;
    procedure checkBytes(CONST Expected: TBytes);
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { String Write/Read Tests }
    [Test]
    procedure TestStringToFile_AndReadBack;

    [Test]
    procedure TestStringToFile_Overwrite;

    [Test]
    procedure TestStringToFile_Append;

    [Test]
    procedure TestStringFromFile_Empty;

    [Test]
    procedure TestStringFromFileExists_FileExists;

    [Test]
    procedure TestStringFromFileExists_FileNotExists;

    [Test]
    procedure TestStringFromFileTSL;

    { ANSI Tests }
    [Test]
    procedure TestStringToFileA_AndReadBack;

    [Test]
    procedure TestStringFromFileStart;

    { Line Operations Tests }
    [Test]
    procedure TestFirstLineFromFile;

    [Test]
    procedure TestCountLines_SingleLine;

    [Test]
    procedure TestCountLines_MultipleLines;

    [Test]
    procedure TestCountLines_EmptyFile;

    [Test]
    procedure TestCountCharAppearance_AcrossChunks;

    [Test]
    procedure TestCountCharAppearance_StopAt;

    { UTF8/BOM Tests }
    [Test]
    procedure TestFileHasBOM_WithBOM;

    [Test]
    procedure TestFileHasBOM_WithoutBOM;

    [Test]
    procedure TestContainsUnicodeChars_True;

    [Test]
    procedure TestContainsUnicodeChars_False;

    [Test]
    procedure TestForceAddBOM;

    [Test]
    procedure TestForceRemoveBOM;

    [Test]
    procedure TestForceAddBOM_KeepsTextAndBackup;

    { ConvertToAnsi Tests }
    [Test]
    procedure TestConvertToAnsi_WithBOM;

    [Test]
    procedure TestConvertToAnsi_WithoutBOM;

    [Test]
    procedure TestConvertToAnsi_AnsiFileStays;

    [Test]
    procedure TestConvertToAnsi_EmptyFile;

    { IsValidUtf8 Tests }
    [Test]
    procedure TestIsValidUtf8_SequenceAcrossChunks;

    [Test]
    procedure TestIsValidUtf8_Invalid;

    { Encoding Detection Tests }
    [Test]
    procedure TestDetectFileEncoding_UTF8;

    [Test]
    procedure TestDetectFileEncoding_ANSI;

    { Random File Generation Tests }
    [Test]
    procedure TestGenerateRandomTextFile;
  end;

implementation

uses
  LightCore.TextFile, Test.RunFolder;

CONST
  RunPrefix = 'TestLcTextFile';

procedure TTestLightCoreTextFile.Setup;
begin
  FTestFolder:= NewRunFolder(RunPrefix);
  FTestFile:= TPath.Combine(FTestFolder, 'TestFile.txt');
end;

procedure TTestLightCoreTextFile.TearDown;
begin
  CleanupTestFiles;
end;

procedure TTestLightCoreTextFile.CleanupTestFiles;
begin
  DeleteRunFolder(FTestFolder, RunPrefix);
  FTestFolder:= '';
end;

{ String Write/Read Tests }

procedure TTestLightCoreTextFile.TestStringToFile_AndReadBack;
var
  Content, ReadContent: string;
begin
  Content:= 'Hello, World!';
  StringToFile(FTestFile, Content, woOverwrite);
  ReadContent:= StringFromFile(FTestFile);
  Assert.AreEqual(Content, ReadContent);
end;

procedure TTestLightCoreTextFile.TestStringToFile_Overwrite;
var
  Content1, Content2, ReadContent: string;
begin
  Content1:= 'First content';
  Content2:= 'Second content';

  StringToFile(FTestFile, Content1, woOverwrite);
  StringToFile(FTestFile, Content2, woOverwrite);
  ReadContent:= StringFromFile(FTestFile);

  Assert.AreEqual(Content2, ReadContent);
end;

procedure TTestLightCoreTextFile.TestStringToFile_Append;
var
  Content1, Content2, ReadContent: string;
begin
  Content1:= 'First ';
  Content2:= 'Second';

  StringToFile(FTestFile, Content1, woOverwrite, wpOff);
  StringToFile(FTestFile, Content2, woAppend, wpOff);
  ReadContent:= StringFromFile(FTestFile);

  Assert.AreEqual('First Second', ReadContent);
end;

procedure TTestLightCoreTextFile.TestStringFromFile_Empty;
var
  ReadContent: string;
begin
  StringToFile(FTestFile, '', woOverwrite, wpOff);
  ReadContent:= StringFromFile(FTestFile);
  Assert.AreEqual('', ReadContent);
end;

procedure TTestLightCoreTextFile.TestStringFromFileExists_FileExists;
var
  Content, ReadContent: string;
begin
  Content:= 'Test content';
  StringToFile(FTestFile, Content, woOverwrite, wpOff);
  ReadContent:= StringFromFileExists(FTestFile);
  Assert.AreEqual(Content, ReadContent);
end;

procedure TTestLightCoreTextFile.TestStringFromFileExists_FileNotExists;
var
  ReadContent: string;
begin
  ReadContent:= StringFromFileExists(TPath.Combine(FTestFolder, 'NonExistent.txt'));
  Assert.AreEqual('', ReadContent);
end;

procedure TTestLightCoreTextFile.TestStringFromFileTSL;
var
  TSL: TStringList;
begin
  StringToFile(FTestFile, 'Line1'#13#10'Line2'#13#10'Line3', woOverwrite, wpOff);
  TSL:= StringFromFileTSL(FTestFile);
  try
    Assert.AreEqual(3, TSL.Count);
    Assert.AreEqual('Line1', TSL[0]);
    Assert.AreEqual('Line2', TSL[1]);
    Assert.AreEqual('Line3', TSL[2]);
  finally
    TSL.Free;
  end;
end;

{ ANSI Tests }

procedure TTestLightCoreTextFile.TestStringToFileA_AndReadBack;
var
  Content: AnsiString;
  ReadContent: AnsiString;
begin
  Content:= 'ANSI Content';
  StringToFileA(FTestFile, Content, woOverwrite);
  ReadContent:= StringFromFileA(FTestFile);
  Assert.AreEqual(Content, ReadContent);
end;

procedure TTestLightCoreTextFile.TestStringFromFileStart;
var
  Content: AnsiString;
  ReadContent: AnsiString;
begin
  Content:= 'Hello World, this is a longer text';
  StringToFileA(FTestFile, Content, woOverwrite);
  ReadContent:= StringFromFileStart(FTestFile, 5);
  Assert.AreEqual(AnsiString('Hello'), ReadContent);
end;

{ Line Operations Tests }

procedure TTestLightCoreTextFile.TestFirstLineFromFile;
var
  FirstLine: string;
begin
  StringToFile(FTestFile, 'First Line'#13#10'Second Line', woOverwrite, wpOff);
  FirstLine:= FirstLineFromFile(FTestFile);
  Assert.AreEqual('First Line', FirstLine);
end;

procedure TTestLightCoreTextFile.TestCountLines_SingleLine;
var
  Count: Int64;
begin
  StringToFile(FTestFile, 'Single line without newline', woOverwrite, wpOff);
  Count:= CountLines(FTestFile);
  Assert.AreEqual(Int64(1), Count);
end;

procedure TTestLightCoreTextFile.TestCountLines_MultipleLines;
var
  Count: Int64;
begin
  StringToFile(FTestFile, 'Line1'#10'Line2'#10'Line3', woOverwrite, wpOff);
  Count:= CountLines(FTestFile);
  Assert.AreEqual(Int64(3), Count);
end;

procedure TTestLightCoreTextFile.TestCountLines_EmptyFile;
var
  Count: Int64;
begin
  StringToFile(FTestFile, '', woOverwrite, wpOff);
  Count:= CountLines(FTestFile);
  Assert.AreEqual(Int64(0), Count);
end;

{ 70000 bytes with '>' at byte offsets 0, 65535, 65536 and 69999. CountCharAppearance reads 64 KB chunks, so the two middle ones sit on both sides of the first chunk boundary }
procedure WriteCharCountFile(CONST FileName: string);
var
  S: AnsiString;
begin
  S:= StringOfChar(AnsiChar('A'), 70000);
  S[1]:= '>';
  S[65536]:= '>';
  S[65537]:= '>';
  S[70000]:= '>';
  StringToFileA(FileName, S, woOverwrite);
end;

procedure TTestLightCoreTextFile.TestCountCharAppearance_AcrossChunks;
begin
  WriteCharCountFile(FTestFile);
  Assert.AreEqual(Int64(4), CountCharAppearance(FTestFile, '>'), 'every > in the file, in both chunks');
  Assert.AreEqual(Int64(0), CountCharAppearance(FTestFile, 'Z'), 'a byte that is not in the file');
end;

procedure TTestLightCoreTextFile.TestCountCharAppearance_StopAt;
begin
  WriteCharCountFile(FTestFile);
  Assert.AreEqual(Int64(2), CountCharAppearance(FTestFile, '>', 2),  'stops at the second >');
  Assert.AreEqual(Int64(4), CountCharAppearance(FTestFile, '>', 10), 'fewer than StopAt: returns the full count');
  Assert.AreEqual(Int64(4), CountCharAppearance(FTestFile, '>', 0),  'StopAt 0: counts all');
end;

{ UTF8/BOM Tests }

procedure TTestLightCoreTextFile.TestFileHasBOM_WithBOM;
var
  FS: TFileStream;
begin
  { Create file with BOM }
  FS:= TFileStream.Create(FTestFile, fmCreate);
  try
    FS.WriteBuffer([$EF, $BB, $BF], 3);  { UTF-8 BOM }
    FS.WriteBuffer(AnsiString('Test')[1], 4);
  finally
    FS.Free;
  end;

  Assert.IsTrue(FileHasBOM(FTestFile));
end;

procedure TTestLightCoreTextFile.TestFileHasBOM_WithoutBOM;
begin
  StringToFile(FTestFile, 'No BOM here', woOverwrite, wpOff);
  Assert.IsFalse(FileHasBOM(FTestFile));
end;

procedure TTestLightCoreTextFile.TestContainsUnicodeChars_True;
begin
  Assert.IsTrue(ContainsUnicodeChars('Hello é'));
  Assert.IsTrue(ContainsUnicodeChars('Привет'));
  Assert.IsTrue(ContainsUnicodeChars('日本語'));
end;

procedure TTestLightCoreTextFile.TestContainsUnicodeChars_False;
begin
  Assert.IsFalse(ContainsUnicodeChars('Hello'));
  Assert.IsFalse(ContainsUnicodeChars('ABC123'));
  Assert.IsFalse(ContainsUnicodeChars(''));
end;

procedure TTestLightCoreTextFile.TestForceAddBOM;
var
  Result: Boolean;
begin
  { Create file without BOM }
  StringToFile(FTestFile, 'Test content', woOverwrite, wpOff);
  Assert.IsFalse(FileHasBOM(FTestFile));

  { Add BOM }
  Result:= ForceAddBOM(FTestFile);
  Assert.IsTrue(Result, 'ForceAddBOM should return True when BOM was added');
  Assert.IsTrue(FileHasBOM(FTestFile), 'File should now have BOM');
end;

procedure TTestLightCoreTextFile.TestForceRemoveBOM;
var
  Result: Boolean;
begin
  { Create file with BOM }
  StringToFile(FTestFile, 'Test content', woOverwrite, wpOn);
  Assert.IsTrue(FileHasBOM(FTestFile));

  { Remove BOM }
  Result:= ForceRemoveBOM(FTestFile);
  Assert.IsTrue(Result, 'ForceRemoveBOM should return True when BOM was removed');
  Assert.IsFalse(FileHasBOM(FTestFile), 'File should no longer have BOM');
end;

procedure TTestLightCoreTextFile.TestForceAddBOM_KeepsTextAndBackup;
begin
  TFile.WriteAllBytes(FTestFile, [$41, $C3, $A9]);
  Assert.IsTrue(ForceAddBOM(FTestFile));
  checkBytes([$EF, $BB, $BF, $41, $C3, $A9]);
  Assert.AreEqual(Int64(3), TFile.GetSize(FTestFile + '.bak'), 'The backup holds the old file');
  Assert.IsFalse(TFile.Exists(FTestFile + '.temp'), 'No temporary file stays');
end;


{ ConvertToAnsi Tests. The expected bytes are those of Windows-1252; $E9 is the letter é also in Windows-1250 }

procedure TTestLightCoreTextFile.checkBytes(CONST Expected: TBytes);
VAR
  Found: TBytes;
  i: Integer;
begin
  Found:= TFile.ReadAllBytes(FTestFile);
  Assert.AreEqual(Integer(Length(Expected)), Integer(Length(Found)), 'Size of the file');
  for i:= 0 to High(Expected) do
    Assert.AreEqual(Integer(Expected[i]), Integer(Found[i]), 'Byte ' + IntToStr(i));
end;

procedure TTestLightCoreTextFile.TestConvertToAnsi_WithBOM;
begin
  TFile.WriteAllBytes(FTestFile, [$EF, $BB, $BF, $63, $61, $66, $C3, $A9, $0D, $0A]);
  Assert.IsTrue(ConvertToAnsi(FTestFile));
  checkBytes([$63, $61, $66, $E9, $0D, $0A]);
  Assert.AreEqual(Int64(10), TFile.GetSize(FTestFile + '.bak'), 'The backup holds the old file');
  Assert.IsFalse(TFile.Exists(FTestFile + '.temp'), 'No temporary file stays');
end;

procedure TTestLightCoreTextFile.TestConvertToAnsi_WithoutBOM;
begin
  TFile.WriteAllBytes(FTestFile, [$63, $61, $66, $C3, $A9]);
  Assert.IsTrue(ConvertToAnsi(FTestFile));
  checkBytes([$63, $61, $66, $E9]);
end;

procedure TTestLightCoreTextFile.TestConvertToAnsi_AnsiFileStays;
begin
  TFile.WriteAllBytes(FTestFile, [$63, $61, $66, $E9]);
  Assert.IsFalse(ConvertToAnsi(FTestFile));
  checkBytes([$63, $61, $66, $E9]);
  Assert.IsFalse(TFile.Exists(FTestFile + '.bak'), 'Nothing changed, so no backup');
end;

procedure TTestLightCoreTextFile.TestConvertToAnsi_EmptyFile;
begin
  TFile.WriteAllBytes(FTestFile, []);
  Assert.IsTrue(ConvertToAnsi(FTestFile));
  checkBytes([]);
end;


{ IsValidUtf8 Tests }

{ The routine reads blocks of 8192 bytes. Here the two bytes of one letter stand on both sides of the border }
procedure TTestLightCoreTextFile.TestIsValidUtf8_SequenceAcrossChunks;
VAR
  Bytes: TBytes;
  i: Integer;
begin
  SetLength(Bytes, 8193);
  for i:= 0 to High(Bytes) do
    Bytes[i]:= $41;
  Bytes[8191]:= $C3;
  Bytes[8192]:= $A9;
  TFile.WriteAllBytes(FTestFile, Bytes);
  Assert.IsTrue(IsValidUtf8File(FTestFile));

  Bytes[8192]:= $41;
  TFile.WriteAllBytes(FTestFile, Bytes);
  Assert.IsFalse(IsValidUtf8File(FTestFile), 'The second byte does not continue the letter');
end;

procedure TTestLightCoreTextFile.TestIsValidUtf8_Invalid;
begin
  TFile.WriteAllBytes(FTestFile, [$41, $E2, $82]);
  Assert.IsFalse(IsValidUtf8File(FTestFile), 'The last letter is cut');
  TFile.WriteAllBytes(FTestFile, [$41, $FF, $41]);
  Assert.IsFalse(IsValidUtf8File(FTestFile), '$FF starts no letter');
  TFile.WriteAllBytes(FTestFile, [$41, $E2, $82, $AC]);
  Assert.IsTrue(IsValidUtf8File(FTestFile), 'The euro sign');
end;

{ Encoding Detection Tests }

procedure TTestLightCoreTextFile.TestDetectFileEncoding_UTF8;
var
  Enc: TEncoding;
begin
  StringToFile(FTestFile, 'UTF8 content with BOM', woOverwrite, wpOn);
  Enc:= DetectFileEncoding(FTestFile);
  Assert.AreEqual(TEncoding.UTF8, Enc);
end;

procedure TTestLightCoreTextFile.TestDetectFileEncoding_ANSI;
var
  Enc: TEncoding;
begin
  { Write pure ASCII content without BOM - should be detected as ANSI }
  StringToFileA(FTestFile, 'Pure ASCII content', woOverwrite);
  Enc:= DetectFileEncoding(FTestFile);
  { Note: Pure ASCII is valid UTF-8, so this might return UTF8 }
  Assert.IsTrue((Enc = TEncoding.ANSI) OR (Enc = TEncoding.UTF8));
end;

{ Random File Generation Tests }

procedure TTestLightCoreTextFile.TestGenerateRandomTextFile;
var
  Lines: Int64;
begin
  GenerateRandomTextFile(FTestFile, 100);
  Assert.IsTrue(FileExists(FTestFile));
  Lines:= CountLines(FTestFile);
  Assert.AreEqual(Int64(100), Lines);
end;


initialization
  TDUnitX.RegisterTestFixture(TTestLightCoreTextFile);

end.
