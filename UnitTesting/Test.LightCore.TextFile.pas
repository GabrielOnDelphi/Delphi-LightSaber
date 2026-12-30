unit Test.LightCore.TextFile;

{=============================================================================================================
   Unit tests for LightCore.TextFile
   Tests file read/write, UTF8/ANSI handling, BOM operations
=============================================================================================================}

interface

uses
  {$IFDEF MSWINDOWS} Winapi.Windows, {$ENDIF}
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

    [Test]
    [TestCase('Overlong, 2 bytes, U+0000',   'C080')]
    [TestCase('Overlong, 2 bytes, U+007F',   'C1BF')]
    [TestCase('Overlong, 3 bytes, U+0000',   'E08080')]
    [TestCase('Overlong, 3 bytes, U+07FF',   'E09FBF')]
    [TestCase('Overlong, 4 bytes, U+0000',   'F0808080')]
    [TestCase('Overlong, 4 bytes, U+FFFF',   'F08FBFBF')]
    [TestCase('Surrogate U+D800',            'EDA080')]
    [TestCase('Surrogate U+DFFF',            'EDBFBF')]
    [TestCase('Too high, U+110000',          'F4908080')]
    [TestCase('Too high, U+140000',          'F5808080')]
    [TestCase('Too high, U+1FFFFF',          'F7BFBFBF')]
    procedure TestIsValidUtf8_ForbiddenCode(CONST Hex: string);

    [Test]
    [TestCase('U+0080',   'C280')]
    [TestCase('U+07FF',   'DFBF')]
    [TestCase('U+0800',   'E0A080')]
    [TestCase('U+D7FF',   'ED9FBF')]
    [TestCase('U+E000',   'EE8080')]
    [TestCase('U+FFFF',   'EFBFBF')]
    [TestCase('U+10000',  'F0908080')]
    [TestCase('U+10FFFF', 'F48FBFBF')]
    procedure TestIsValidUtf8_BorderCode(CONST Hex: string);

    [Test]
    procedure TestIsValidUtf8_ForbiddenCodeAcrossChunks;

    {$IFDEF MSWINDOWS}
    { Append to a file that another program has open }
    [Test]
    procedure TestStringToFile_AppendWhileRead;

    [Test]
    procedure TestStringToFileA_AppendWhileRead;

    [Test]
    [TestCase('fmShareExclusive', '16')]
    [TestCase('fmShareDenyWrite', '32')]
    [TestCase('fmShareDenyRead',  '48')]
    procedure TestStringToFile_AppendReaderForbids(ShareMode: Integer);

    [Test]
    procedure TestStringToFile_AppendWhileWritten;
    {$ENDIF}

    { Encoding Detection Tests }
    [Test]
    procedure TestDetectFileEncoding_UTF8;

    [Test]
    procedure TestDetectFileEncoding_ANSI;

    { Random File Generation Tests }
    [Test]
    procedure TestGenerateRandomTextFile;
  end;

type
  { Read a file that other programs write }
  [TestFixture]
  TTestLoadTextFile = class
  private
    FFolder: string;
    function newFile(CONST Bytes: TBytes): string;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test] procedure TestLastLineIsClosed;
    [Test] procedure TestLastLineIsClosed_WhileAnotherProgramWrites;
    [Test] procedure TestSameBytes;
    {$IFDEF MSWINDOWS}
    [Test] procedure TestBytesToText_Utf8WithAndWithoutBom;
    [Test] procedure TestBytesToText_InvalidUtf8_GivesReplacementCharacter;
    [Test] procedure TestBytesToText_Utf16LittleEndian;
    [Test] procedure TestBytesToText_Utf16BigEndian;
    [Test] procedure TestBytesToText_EmptyAndBomOnly;
    [Test] procedure TestTryLoadTextFile_ReadsWholeFile;
    [Test] procedure TestTryLoadTextFile_EmptyFile;
    [Test] procedure TestTryLoadTextFile_BadBytes_FileIsStillRead;
    [Test] procedure TestTryLoadTextFile_MissingFile;
    [Test] procedure TestTryLoadTextFile_SizeLimit;
    [Test] procedure TestTryLoadTextFile_WhileAnotherProgramWrites;
    [Test] procedure TestTryReadTextHandle_FileGotShorter;
    [Test] procedure TestTryLoadTextFile_LockedBytes_ReadFails;
    {$ENDIF}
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

{ Hex: the bytes of one letter. The letter A stands before and after it }
function isValidLetter(CONST Hex: string): Boolean;
VAR
  Bytes: TBytes;
  Stream: TBytesStream;
  i: Integer;
begin
  SetLength(Bytes, Length(Hex) DIV 2 + 2);
  Bytes[0]:= $41;
  for i:= 1 to Length(Hex) DIV 2 do
    Bytes[i]:= StrToInt('$' + Copy(Hex, i * 2 - 1, 2));
  Bytes[High(Bytes)]:= $41;

  Stream:= TBytesStream.Create(Bytes);
  TRY
    Result:= IsValidUtf8Stream(Stream);
  FINALLY
    FreeAndNil(Stream);
  END;
end;

{ The expected answers come from the table in RFC 3629, section 4: https://www.rfc-editor.org/rfc/rfc3629 }
procedure TTestLightCoreTextFile.TestIsValidUtf8_ForbiddenCode(CONST Hex: string);
begin
  Assert.IsFalse(isValidLetter(Hex), Hex + ' is not UTF-8');
end;

{ The first and the last code on each side of a forbidden range }
procedure TTestLightCoreTextFile.TestIsValidUtf8_BorderCode(CONST Hex: string);
begin
  Assert.IsTrue(isValidLetter(Hex), Hex + ' is valid UTF-8');
end;

{ The first byte of the letter is the last byte of the first block of 8192 bytes }
procedure TTestLightCoreTextFile.TestIsValidUtf8_ForbiddenCodeAcrossChunks;
VAR
  Bytes: TBytes;
  i: Integer;
begin
  SetLength(Bytes, 8194);
  for i:= 0 to High(Bytes) do
    Bytes[i]:= $41;
  Bytes[8191]:= $ED;
  Bytes[8192]:= $A0;
  Bytes[8193]:= $80;
  TFile.WriteAllBytes(FTestFile, Bytes);
  Assert.IsFalse(IsValidUtf8File(FTestFile), 'A surrogate');

  Bytes[8192]:= $9F;
  TFile.WriteAllBytes(FTestFile, Bytes);
  Assert.IsTrue(IsValidUtf8File(FTestFile), 'U+D7C0');
end;


{$IFDEF MSWINDOWS}
{ Append to a file that another program has open.
  Windows checks the sharing mode for each open handle, so a second handle in the same process acts as another program }

procedure TTestLightCoreTextFile.TestStringToFile_AppendWhileRead;
VAR Reader: TFileStream;
begin
  StringToFile(FTestFile, 'First ', woOverwrite, wpOff);
  Reader:= TFileStream.Create(FTestFile, fmOpenRead OR fmShareDenyNone);
  TRY
    StringToFile(FTestFile, 'Second', woAppend, wpOff);
    Assert.AreEqual(Int64(12), Reader.Size, 'The reader sees the new text');
  FINALLY
    FreeAndNil(Reader);
  END;
  Assert.AreEqual('First Second', StringFromFile(FTestFile));
end;

procedure TTestLightCoreTextFile.TestStringToFileA_AppendWhileRead;
VAR Reader: TFileStream;
begin
  StringToFileA(FTestFile, AnsiString('First '), woOverwrite);
  Reader:= TFileStream.Create(FTestFile, fmOpenRead OR fmShareDenyNone);
  TRY
    StringToFileA(FTestFile, AnsiString('Second'), woAppend);
  FINALLY
    FreeAndNil(Reader);
  END;
  Assert.AreEqual(AnsiString('First Second'), StringFromFileA(FTestFile));
end;

{ The reader itself forbids the write, so no sharing mode of StringToFile can help }
procedure TTestLightCoreTextFile.TestStringToFile_AppendReaderForbids(ShareMode: Integer);
VAR Reader: TFileStream;
begin
  StringToFile(FTestFile, 'First ', woOverwrite, wpOff);
  Reader:= TFileStream.Create(FTestFile, fmOpenRead OR ShareMode);
  TRY
    Assert.WillRaise(
      procedure
      begin
        StringToFile(FTestFile, 'Second', woAppend, wpOff);
      end, EFOpenError);
  FINALLY
    FreeAndNil(Reader);
  END;
  Assert.AreEqual('First ', StringFromFile(FTestFile), 'The file did not change');
end;

{ Two programs that append at the same time would overwrite each other's text }
procedure TTestLightCoreTextFile.TestStringToFile_AppendWhileWritten;
VAR Writer: TFileStream;
begin
  StringToFile(FTestFile, 'First ', woOverwrite, wpOff);
  Writer:= TFileStream.Create(FTestFile, fmOpenWrite OR fmShareDenyNone);
  TRY
    Assert.WillRaise(
      procedure
      begin
        StringToFile(FTestFile, 'Second', woAppend, wpOff);
      end, EFOpenError);
  FINALLY
    FreeAndNil(Writer);
  END;
end;
{$ENDIF}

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


{ Read a file that other programs write }

procedure TTestLoadTextFile.Setup;
begin
  FFolder:= NewRunFolder(RunPrefix);
end;


procedure TTestLoadTextFile.TearDown;
begin
  DeleteRunFolder(FFolder, RunPrefix);
end;


function TTestLoadTextFile.newFile(CONST Bytes: TBytes): string;
begin
  Result:= FFolder + 'Load.txt';
  TFile.WriteAllBytes(Result, Bytes);
end;


procedure TTestLoadTextFile.TestLastLineIsClosed;
begin
  Assert.IsTrue (LastLineIsClosed(FFolder + 'no such file.txt'), 'no file');
  Assert.IsTrue (LastLineIsClosed(newFile(NIL)), 'an empty file');
  Assert.IsTrue (LastLineIsClosed(newFile(BytesOf('one'#10))), 'LF');
  Assert.IsTrue (LastLineIsClosed(newFile(BytesOf('one'#13#10))), 'CRLF');
  Assert.IsFalse(LastLineIsClosed(newFile(BytesOf('one'#10'two'))), 'the last line is open');
  Assert.IsFalse(LastLineIsClosed(newFile(BytesOf('x'))), 'one byte');
end;


procedure TTestLoadTextFile.TestLastLineIsClosed_WhileAnotherProgramWrites;
VAR Writer: TFileStream;
begin
  Writer:= TFileStream.Create(newFile(BytesOf('one'#10)), fmOpenReadWrite OR fmShareDenyNone);
  TRY
    Assert.IsTrue(LastLineIsClosed(Writer.FileName));
  FINALLY
    FreeAndNil(Writer);
  END;
end;


procedure TTestLoadTextFile.TestSameBytes;
begin
  Assert.IsTrue (SameBytes(NIL, NIL));
  Assert.IsTrue (SameBytes([1, 2, 3], [1, 2, 3]));
  Assert.IsFalse(SameBytes([1, 2, 3], [1, 2, 4]), 'the last byte');
  Assert.IsFalse(SameBytes([1, 2, 3], [9, 2, 3]), 'the first byte');
  Assert.IsFalse(SameBytes([1, 2, 3], [1, 2]), 'shorter');
  Assert.IsFalse(SameBytes(NIL, [0]));
end;


{$IFDEF MSWINDOWS}
procedure TTestLoadTextFile.TestBytesToText_Utf8WithAndWithoutBom;
VAR Bad: Boolean;
begin
  Assert.AreEqual('caf' + #$E9, BytesToText([$63, $61, $66, $C3, $A9], Bad));
  Assert.IsFalse(Bad);
  Assert.AreEqual('AB', BytesToText([$EF, $BB, $BF, $41, $42], Bad), 'the byte-order mark is not part of the text');
  Assert.IsFalse(Bad);
end;


procedure TTestLoadTextFile.TestBytesToText_InvalidUtf8_GivesReplacementCharacter;
VAR Bad: Boolean;
begin
  Assert.AreEqual('caf' + #$FFFD + '!', BytesToText([$63, $61, $66, $E9, $21], Bad), 'a lone $E9 byte is not UTF-8');
  Assert.IsTrue(Bad);
  Assert.AreEqual('a' + #$FFFD + 'b', BytesToText([$EF, $BB, $BF, $61, $FF, $62], Bad), 'after a byte-order mark');
  Assert.IsTrue(Bad);
end;


{ The odd last byte has no partner and is ignored }
procedure TTestLoadTextFile.TestBytesToText_Utf16LittleEndian;
VAR Bad: Boolean;
begin
  Assert.AreEqual('AB', BytesToText([$FF, $FE, $41, $00, $42, $00], Bad));
  Assert.IsFalse(Bad);
  Assert.AreEqual('A', BytesToText([$FF, $FE, $41, $00, $42], Bad), 'an odd last byte');
  Assert.AreEqual('', BytesToText([$FF, $FE, $41], Bad), 'the mark and one byte');
end;


{ U+00E9 (e with acute accent): read as little-endian it would become U+E900 }
procedure TTestLoadTextFile.TestBytesToText_Utf16BigEndian;
VAR Bad: Boolean;
begin
  Assert.AreEqual('A' + #$00E9 + 'B', BytesToText([$FE, $FF, $00, $41, $00, $E9, $00, $42], Bad));
  Assert.IsFalse(Bad);
end;


procedure TTestLoadTextFile.TestBytesToText_EmptyAndBomOnly;
VAR Bad: Boolean;
begin
  Assert.AreEqual('', BytesToText(NIL, Bad));
  Assert.IsFalse(Bad);
  Assert.AreEqual('', BytesToText([$EF, $BB, $BF], Bad), 'UTF-8 mark only');
  Assert.AreEqual('', BytesToText([$FF, $FE], Bad), 'UTF-16 mark only');
  Assert.IsFalse(Bad);
end;


procedure TTestLoadTextFile.TestTryLoadTextFile_ReadsWholeFile;
VAR Content: TTextFileContent;
begin
  Assert.IsTrue(TryLoadTextFile(newFile([$41, $0D, $0A, $42]), Content));
  Assert.IsTrue(Content.Status = tfsOk);
  Assert.AreEqual('A'#13#10'B', Content.Text, 'line ends as they are in the file');
  Assert.AreEqual(Int64(4), Content.Size);
  Assert.AreEqual('', Content.ErrorText);
end;


procedure TTestLoadTextFile.TestTryLoadTextFile_EmptyFile;
VAR Content: TTextFileContent;
begin
  Assert.IsTrue(TryLoadTextFile(newFile(NIL), Content), 'an empty file is no error');
  Assert.AreEqual('', Content.Text);
end;


procedure TTestLoadTextFile.TestTryLoadTextFile_BadBytes_FileIsStillRead;
VAR Content: TTextFileContent;
begin
  Assert.IsTrue(TryLoadTextFile(newFile([$61, $FF, $62]), Content));
  Assert.IsTrue(Content.BadBytes);
  Assert.AreEqual('a' + #$FFFD + 'b', Content.Text);
end;


procedure TTestLoadTextFile.TestTryLoadTextFile_MissingFile;
VAR Content: TTextFileContent;
begin
  Assert.IsFalse(TryLoadTextFile(FFolder + 'no such file.txt', Content));
  Assert.IsTrue(Content.Status = tfsOpenFailed);
  Assert.AreEqual(Cardinal(ERROR_FILE_NOT_FOUND), Content.OsError);
  Assert.StartsWith('Cannot open the file: ', Content.ErrorText);
end;


procedure TTestLoadTextFile.TestTryLoadTextFile_SizeLimit;
VAR
  FileName: string;
  Content: TTextFileContent;
begin
  FileName:= newFile([$31, $32, $33, $34, $35]);
  Assert.IsTrue(TryLoadTextFile(FileName, Content, 5), 'exactly the limit');
  Assert.AreEqual('12345', Content.Text);

  Assert.IsFalse(TryLoadTextFile(FileName, Content, 4), 'one byte more than the limit');
  Assert.IsTrue(Content.Status = tfsTooBig);
  Assert.AreEqual('', Content.Text);
  Assert.AreEqual('The file is too big: 5 bytes', Content.ErrorText);
end;


{ What the routine is for: StringFromFile fails here }
procedure TTestLoadTextFile.TestTryLoadTextFile_WhileAnotherProgramWrites;
VAR
  Writer: TFileStream;
  Content: TTextFileContent;
begin
  Writer:= TFileStream.Create(newFile([$41, $42]), fmOpenReadWrite OR fmShareDenyNone);
  TRY
    Assert.IsTrue(TryLoadTextFile(Writer.FileName, Content), Content.ErrorText);
    Assert.AreEqual('AB', Content.Text);
  FINALLY
    FreeAndNil(Writer);
  END;
end;


{ The caller expects 10 bytes and the file ends after 3: what a program sees that is shortening the file at the same moment }
procedure TTestLoadTextFile.TestTryReadTextHandle_FileGotShorter;
VAR
  Handle: THandle;
  Content: TTextFileContent;
begin
  Handle:= FileOpen(newFile([$41, $42, $43]), fmOpenRead OR fmShareDenyNone);
  Assert.IsTrue(Handle <> INVALID_HANDLE_VALUE);
  TRY
    Assert.IsFalse(TryReadTextHandle(Handle, 10, Content));
  FINALLY
    FileClose(Handle);
  END;
  Assert.IsTrue(Content.Status = tfsShrank);
  Assert.AreEqual('', Content.Text, 'never half a text');
  Assert.AreEqual('Cannot read the file: it got shorter while it was read', Content.ErrorText);
end;


{ The file opens, but another handle holds a lock on its bytes, so the read itself fails }
procedure TTestLoadTextFile.TestTryLoadTextFile_LockedBytes_ReadFails;
VAR
  FileName: string;
  Handle: THandle;
  Content: TTextFileContent;
begin
  FileName:= newFile([$41, $42, $43]);
  Handle:= FileOpen(FileName, fmOpenReadWrite OR fmShareDenyNone);
  Assert.IsTrue(Handle <> INVALID_HANDLE_VALUE);
  TRY
    Assert.IsTrue(LockFile(Handle, 0, 0, 3, 0), 'cannot lock the bytes');
    TRY
      Assert.IsFalse(TryLoadTextFile(FileName, Content));
      Assert.IsTrue(Content.Status = tfsReadFailed);
      Assert.AreEqual(Cardinal(ERROR_LOCK_VIOLATION), Content.OsError);
      Assert.StartsWith('Cannot read the file: ', Content.ErrorText);
    FINALLY
      UnlockFile(Handle, 0, 0, 3, 0);
    END;
  FINALLY
    FileClose(Handle);
  END;
end;
{$ENDIF}


initialization
  TDUnitX.RegisterTestFixture(TTestLightCoreTextFile);
  TDUnitX.RegisterTestFixture(TTestLoadTextFile);

end.
