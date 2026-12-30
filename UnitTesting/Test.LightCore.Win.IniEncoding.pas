UNIT Test.LightCore.Win.IniEncoding;

{=============================================================================================================
   Unit tests for LightCore.Win.IniEncoding.pas: an INI file becomes UTF-16 once, and no letter and no old file is lost.
   Each test writes files of its own into a new folder (Test.RunFolder) and uses a mutex name of its own.
   The old files are written as raw bytes, and the code page is given, so the tests do not depend on the Windows of this PC.
   The letters: #$FC = u with two dots (byte $FC in code page 1252, bytes $C3 $BC in UTF-8), #$141 = Polish L with a stroke (byte $A3 in code page 1250), #$3B1 = Greek alpha.
=============================================================================================================}

INTERFACE
{$IFDEF MSWINDOWS}

USES
  Winapi.Windows, System.SysUtils, System.Classes, System.IniFiles,
  DUnitX.TestFramework, Test.RunFolder,
  LightCore.Win.IniEncoding;

TYPE
  [TestFixture]
  TTestIniEncoding = class
  private
    FRunFolder: string;
    FFolder: string;         { FRunFolder without the last backslash }
    FFile  : string;
    FMutex : string;
    procedure put(CONST Bytes: TBytes);
    function  get(CONST FileName: string): TBytes;
    function  backupName(CONST Number: string= ''): string;
    function  value(CONST Key: string): string;
    function  files: Integer;
    procedure checkStart(CONST Bytes: TBytes);
    procedure checkFailed(CONST Conversion: TIniConversion; CONST Old: TBytes; CONST Reason: string);
  public
    [Setup]    procedure Setup;
    [TearDown] procedure TearDown;

    { A new file, read and written by the INI classes }
    [Test] procedure TestUtf16File_KeepsEveryLetter_TIniFileEx;
    [Test] procedure TestUtf16File_TMemIniFile_ReadsTheSame;

    { Read an old file }
    [Test] procedure TestAscii_Converted;
    [Test] procedure TestAnsi1252_Converted;
    [Test] procedure TestAnsi1250_Converted;
    [Test] procedure TestDefaultCodePage_IsTheOneOfWindows;
    [Test] procedure TestUtf8_NoMark_Converted;
    [Test] procedure TestUtf8_WithMark_Converted_MarkNotInTheText;
    [Test] procedure TestUtf8_WithMark_AnsiLine_BothRight;
    [Test] procedure TestUtf16BigEndian_Converted;
    [Test] procedure TestUtf8Line_InAnsiFile_BothRight;
    [Test] procedure TestTwoByteCodePage_ShortWord_IsNotTakenForUtf8;
    [Test] procedure TestEmptyFile_GetsTheMark;
    [Test] procedure TestLineEnds_StayAsTheyAre;
    [Test] procedure TestLineEnds_AnsiFile_StayAsTheyAre;

    { The rules }
    [Test] procedure TestBackup_HasTheOldBytes;
    [Test] procedure TestBackup_OldOneStays_NextGetsANumber;
    [Test] procedure TestUtf16_IsNotTouched;
    [Test] procedure TestSecondConversion_DoesNothing;
    [Test] procedure TestNoFile_MakesNothing;
    [Test] procedure TestZeroCharacters_Refused;
    [Test] procedure TestReadOnlyFile_StaysAsItWas;
    [Test] procedure TestFileInUse_StaysAsItWas_OneBackupAfterTwoTries;
    [Test] procedure TestTempFileBlocked_StaysAsItWas;
    [Test] procedure TestEightAtTheSameTime_OneConverts;
    [Test] procedure TestMutexHeld_ConversionWaits;

    { The first start }
    [Test] procedure TestNewIni_KeepsGreek;
    [Test] procedure TestNewIni_ExistingFile_IsNotTouched;
    [Test] procedure TestIniFileOfApp_IsBelowRoaming;
    [Test] procedure TestIniFileOfApp_IsTheFileOfAppData;
  end;

{$ENDIF}


IMPLEMENTATION
{$IFDEF MSWINDOWS}

USES
  System.IOUtils, System.StrUtils, LightCore.INIFile, LightCore.AppData;

CONST
  RunPrefix= 'IniEncoding';
  CP_WEST  = 1252;
  CP_POLISH= 1250;
  CP_JAPAN = 932;
  GREEK    = 'D:\'#$3B1#$3B2#$3B3;
  GERMAN   = 'D:\M'#$FC'ller';
  ACCESS_DENIED = 'Code: 5.';       { ERROR_ACCESS_DENIED in the message of RaiseLastOSError }


procedure TTestIniEncoding.Setup;
begin
  FRunFolder:= NewDeleteTestFolder(RunPrefix);
  FFolder:= ExcludeTrailingPathDelimiter(FRunFolder);
  FMutex := 'Local\LightSaberTest.' + ExtractFileName(FFolder);
  FFile:= FFolder + '\Test.ini';
end;


procedure TTestIniEncoding.TearDown;
begin
  if FileExists(FFile)
  then FileSetReadOnly(FFile, FALSE);
  DeleteDeleteTestFolder(FRunFolder, RunPrefix);
end;


procedure TTestIniEncoding.put(CONST Bytes: TBytes);
begin
  TFile.WriteAllBytes(FFile, Bytes);
end;


function TTestIniEncoding.get(CONST FileName: string): TBytes;
begin
  Result:= TFile.ReadAllBytes(FileName);
end;


function TTestIniEncoding.backupName(CONST Number: string= ''): string;
begin
  Result:= FFolder + '\Test - before UTF-16' + Number + '.ini';
end;


{ As a program reads it }
function TTestIniEncoding.value(CONST Key: string): string;
VAR Ini: TIniFile;
begin
  Ini:= TIniFile.Create(FFile);
  TRY
    Result:= Ini.ReadString('Open', Key, '<missing>');
  FINALLY
    FreeAndNil(Ini);
  END;
end;


function TTestIniEncoding.files: Integer;
begin
  Result:= Length(TDirectory.GetFiles(FFolder));
end;


procedure TTestIniEncoding.checkStart(CONST Bytes: TBytes);
VAR i: Integer;
begin
  for i:= 0 to High(Bytes) do
    Assert.AreEqual(Integer(Bytes[i]), Integer(get(FFile)[i]), 'byte ' + IntToStr(i));
end;


procedure TTestIniEncoding.checkFailed(CONST Conversion: TIniConversion; CONST Old: TBytes; CONST Reason: string);
begin
  Assert.AreEqual(Ord(isFailed), Ord(Conversion.State), 'State');
  Assert.IsTrue(ContainsText(Conversion.Problem, Reason), 'Problem: ' + Conversion.Problem);
  Assert.AreEqual<TBytes>(Old, get(FFile), 'the old file');
  Assert.IsFalse(FileExists(FFile + '.utf16'), 'no rest of the new file');
end;


{ # A new file, read and written by the INI classes }

procedure TTestIniEncoding.TestUtf16File_KeepsEveryLetter_TIniFileEx;
VAR Ini: TIniFileEx;
begin
  Assert.IsTrue(MakeUtf16Ini(FFile));
  Ini:= TIniFileEx.Create('Open', FFile);
  TRY
    Ini.Write('Greek', GREEK);
    Ini.Write('Long', StringOfChar(#$141, 5000));
    Assert.AreEqual(GREEK, Ini.Read('Greek', ''));
    Assert.AreEqual(StringOfChar(#$141, 5000), Ini.Read('Long', ''));
  FINALLY
    FreeAndNil(Ini);
  END;
  checkStart([$FF, $FE]);
end;


procedure TTestIniEncoding.TestUtf16File_TMemIniFile_ReadsTheSame;
VAR
  Ini: TIniFile;
  Mem: TMemIniFile;
begin
  Assert.IsTrue(MakeUtf16Ini(FFile));
  Ini:= TIniFile.Create(FFile);
  TRY
    Ini.WriteString('Open', 'Editor', GREEK);
  FINALLY
    FreeAndNil(Ini);
  END;
  Mem:= TMemIniFile.Create(FFile);
  TRY
    Assert.AreEqual(GREEK, Mem.ReadString('Open', 'Editor', ''));
  FINALLY
    FreeAndNil(Mem);
  END;
end;


{ # Read an old file }

procedure TTestIniEncoding.TestAscii_Converted;
begin
  put(BytesOf('[Open]'#13#10'Editor=C:\Demo\App.exe'#13#10));
  Assert.AreEqual(Ord(isConverted), Ord(ConvertIniToUtf16(FFile, FMutex).State));
  checkStart([$FF, $FE, Ord('['), 0, Ord('O'), 0]);
  Assert.AreEqual('C:\Demo\App.exe', value('Editor'));
end;


procedure TTestIniEncoding.TestAnsi1252_Converted;
begin
  put(BytesOf('[Open]'#13#10'Editor=D:\M') + [$FC] + BytesOf('ller'#13#10));
  Assert.AreEqual(Ord(isConverted), Ord(ConvertIniToUtf16(FFile, FMutex, CP_WEST).State));
  Assert.AreEqual(GERMAN, value('Editor'));
end;


procedure TTestIniEncoding.TestAnsi1250_Converted;
begin
  put(BytesOf('[Open]'#13#10'Editor=D:\') + [$A3] + BytesOf('x'#13#10));
  Assert.AreEqual(Ord(isConverted), Ord(ConvertIniToUtf16(FFile, FMutex, CP_POLISH).State));
  Assert.AreEqual('D:\'#$141'x', value('Editor'));
end;


procedure TTestIniEncoding.TestUtf8_NoMark_Converted;
begin
  put(BytesOf('[Open]'#13#10'Editor=D:\M') + [$C3, $BC] + BytesOf('ller'#13#10));
  Assert.AreEqual(Ord(isConverted), Ord(ConvertIniToUtf16(FFile, FMutex, CP_WEST).State));
  Assert.AreEqual(GERMAN, value('Editor'));
end;


procedure TTestIniEncoding.TestUtf8_WithMark_Converted_MarkNotInTheText;
begin
  put([$EF, $BB, $BF] + BytesOf('[Open]'#13#10'Editor=D:\M') + [$C3, $BC] + BytesOf('ller'#13#10));
  Assert.AreEqual(Ord(isConverted), Ord(ConvertIniToUtf16(FFile, FMutex, CP_WEST).State));
  Assert.AreEqual(GERMAN, value('Editor'), 'the first section is found');
  checkStart([$FF, $FE, Ord('['), 0]);
end;


{ The mark says UTF-8, but the byte $FC of the second line is not valid there: the file is read line by line }
procedure TTestIniEncoding.TestUtf8_WithMark_AnsiLine_BothRight;
begin
  put([$EF, $BB, $BF] + BytesOf('[Open]'#13#10'Utf8=D:\M') + [$C3, $BC] + BytesOf('ller'#13#10'Ansi=D:\M') + [$FC] + BytesOf('ller'#13#10));
  Assert.AreEqual(Ord(isConverted), Ord(ConvertIniToUtf16(FFile, FMutex, CP_WEST).State));
  Assert.AreEqual(GERMAN, value('Utf8'), 'the line in UTF-8');
  Assert.AreEqual(GERMAN, value('Ansi'), 'the line in ANSI');
  checkStart([$FF, $FE, Ord('['), 0]);
end;


procedure TTestIniEncoding.TestUtf16BigEndian_Converted;
begin
  put([$FE, $FF] + TEncoding.BigEndianUnicode.GetBytes('[Open]'#13#10'Editor=' + GREEK + #13#10));
  Assert.AreEqual(Ord(isConverted), Ord(ConvertIniToUtf16(FFile, FMutex, CP_WEST).State));
  Assert.AreEqual(GREEK, value('Editor'));
end;


procedure TTestIniEncoding.TestUtf8Line_InAnsiFile_BothRight;
begin
  put(BytesOf('[Open]'#13#10'Utf8=D:\M') + [$C3, $BC] + BytesOf('ller'#13#10'Ansi=D:\M') + [$FC] + BytesOf('ller'));
  Assert.AreEqual(Ord(isConverted), Ord(ConvertIniToUtf16(FFile, FMutex, CP_WEST).State));
  Assert.AreEqual(GERMAN, value('Utf8'), 'the line in UTF-8');
  Assert.AreEqual(GERMAN, value('Ansi'), 'the last line, without a line end');
end;


{ $C2 $B1 are two half-width Katakana in code page 932 (U+FF82, U+FF71) and also valid UTF-8. $82 $A0 (Hiragana A, U+3042) makes the file invalid as UTF-8. }
procedure TTestIniEncoding.TestTwoByteCodePage_ShortWord_IsNotTakenForUtf8;
begin
  put(BytesOf('[Open]'#13#10'Kana=') + [$C2, $B1] + BytesOf(#13#10'Other=') + [$82, $A0] + BytesOf(#13#10));
  Assert.AreEqual(Ord(isConverted), Ord(ConvertIniToUtf16(FFile, FMutex, CP_JAPAN).State));
  Assert.AreEqual(string(#$FF82#$FF71), value('Kana'));
  Assert.AreEqual(string(#$3042), value('Other'));
end;


procedure TTestIniEncoding.TestEmptyFile_GetsTheMark;
begin
  put(NIL);
  Assert.AreEqual(Ord(isConverted), Ord(ConvertIniToUtf16(FFile, FMutex).State));
  Assert.AreEqual<TBytes>([$FF, $FE], get(FFile));
end;


procedure TTestIniEncoding.TestLineEnds_StayAsTheyAre;
begin
  put(BytesOf('[A]'#10'x=1'#13#10#13#10'; note'#10));
  ConvertIniToUtf16(FFile, FMutex);
  Assert.AreEqual('[A]'#10'x=1'#13#10#13#10'; note'#10, TEncoding.Unicode.GetString(get(FFile), 2, Length(get(FFile)) - 2));
end;


{ The byte $FC sends the file through the reading line by line }
procedure TTestIniEncoding.TestLineEnds_AnsiFile_StayAsTheyAre;
begin
  put(BytesOf('[A]'#10'x=1'#13#10#13#10'; ') + [$FC] + BytesOf(#10));
  ConvertIniToUtf16(FFile, FMutex, CP_WEST);
  Assert.AreEqual('[A]'#10'x=1'#13#10#13#10'; '#$FC#10, TEncoding.Unicode.GetString(get(FFile), 2, Length(get(FFile)) - 2));
end;


{ As a program calls it. The expected value is what Windows itself reads from the old file. }
procedure TTestIniEncoding.TestDefaultCodePage_IsTheOneOfWindows;
VAR Before: string;
begin
  put(BytesOf('[Open]'#13#10'Editor=D:\M') + [$FC] + BytesOf('ller'#13#10));
  Before:= value('Editor');
  Assert.AreEqual(Ord(isConverted), Ord(ConvertIniToUtf16(FFile, FMutex).State));
  Assert.AreEqual(Before, value('Editor'));
end;


{ # The rules }

procedure TTestIniEncoding.TestBackup_HasTheOldBytes;
VAR
  Old: TBytes;
  Conversion: TIniConversion;
begin
  Old:= BytesOf('[Open]'#13#10'Editor=D:\M') + [$FC] + BytesOf('ller'#13#10);
  put(Old);
  Conversion:= ConvertIniToUtf16(FFile, FMutex, CP_WEST);
  Assert.AreEqual(backupName, Conversion.Backup);
  Assert.AreEqual<TBytes>(Old, get(backupName));
  Assert.AreEqual(2, files, 'the INI file and its copy, nothing else');
end;


procedure TTestIniEncoding.TestBackup_OldOneStays_NextGetsANumber;
begin
  TFile.WriteAllBytes(backupName, BytesOf('first'));
  put(BytesOf('[Open]'));
  Assert.AreEqual(backupName(' (2)'), ConvertIniToUtf16(FFile, FMutex).Backup);
  Assert.AreEqual<TBytes>(BytesOf('first'),  get(backupName));
  Assert.AreEqual<TBytes>(BytesOf('[Open]'), get(backupName(' (2)')));
end;


procedure TTestIniEncoding.TestUtf16_IsNotTouched;
VAR
  Old: TBytes;
  Before: TDateTime;
begin
  Old:= [$FF, $FE] + TEncoding.Unicode.GetBytes('[Open]'#13#10'Editor=' + GREEK);
  put(Old);
  TFile.SetLastWriteTime(FFile, EncodeDate(2020, 1, 2));
  Before:= TFile.GetLastWriteTime(FFile);
  Assert.AreEqual(Ord(isUtf16), Ord(ConvertIniToUtf16(FFile, FMutex).State));
  Assert.AreEqual<TBytes>(Old, get(FFile));
  Assert.AreEqual(Before, TFile.GetLastWriteTime(FFile));
  Assert.AreEqual(1, files, 'no copy');
end;


procedure TTestIniEncoding.TestSecondConversion_DoesNothing;
begin
  put(BytesOf('[Open]'));
  Assert.AreEqual(Ord(isConverted), Ord(ConvertIniToUtf16(FFile, FMutex).State));
  Assert.AreEqual(Ord(isUtf16),     Ord(ConvertIniToUtf16(FFile, FMutex).State));
  Assert.AreEqual(2, files);
end;


procedure TTestIniEncoding.TestNoFile_MakesNothing;
begin
  Assert.AreEqual(Ord(isNoFile), Ord(ConvertIniToUtf16(FFile, FMutex).State));
  Assert.AreEqual(0, files, 'TAppData knows the first start by the missing file');
end;


procedure TTestIniEncoding.TestZeroCharacters_Refused;
VAR Old: TBytes;
begin
  Old:= TEncoding.Unicode.GetBytes('[Open]');      { UTF-16 without a mark }
  put(Old);
  checkFailed(ConvertIniToUtf16(FFile, FMutex), Old, 'zero characters');
end;


procedure TTestIniEncoding.TestReadOnlyFile_StaysAsItWas;
VAR Old: TBytes;
begin
  Old:= BytesOf('[Open]');
  put(Old);
  FileSetReadOnly(FFile, TRUE);
  checkFailed(ConvertIniToUtf16(FFile, FMutex), Old, ACCESS_DENIED);
end;


procedure TTestIniEncoding.TestFileInUse_StaysAsItWas_OneBackupAfterTwoTries;
VAR
  Old: TBytes;
  Stream: TFileStream;
  First, Second: TIniConversion;
begin
  Old:= BytesOf('[Open]');
  put(Old);
  Stream:= TFileStream.Create(FFile, fmOpenRead OR fmShareDenyWrite);
  TRY
    First := ConvertIniToUtf16(FFile, FMutex);
    Second:= ConvertIniToUtf16(FFile, FMutex);
  FINALLY
    FreeAndNil(Stream);
  END;
  checkFailed(First,  Old, ACCESS_DENIED);
  checkFailed(Second, Old, ACCESS_DENIED);
  Assert.AreEqual(2, files, 'the INI file and one copy');
  Assert.AreEqual(Ord(isConverted), Ord(ConvertIniToUtf16(FFile, FMutex).State), 'the next start converts it');
end;


procedure TTestIniEncoding.TestTempFileBlocked_StaysAsItWas;
VAR Old: TBytes;
begin
  Old:= BytesOf('[Open]');
  put(Old);
  TDirectory.CreateDirectory(FFile + '.utf16');    { A folder with the name of the new file: it cannot be written }
  checkFailed(ConvertIniToUtf16(FFile, FMutex), Old, FFile + '.utf16');
end;


procedure TTestIniEncoding.TestEightAtTheSameTime_OneConverts;
VAR
  States: array[0..7] of TIniState;
  Threads: array[0..7] of TThread;
  Go: THandle;
  i, Converted: Integer;

  function make(Index: Integer): TThread;
  begin
    Result:= TThread.CreateAnonymousThread(
      procedure
      begin
        WaitForSingleObject(Go, INFINITE);
        States[Index]:= ConvertIniToUtf16(FFile, FMutex, CP_WEST).State;
      end);
    Result.FreeOnTerminate:= FALSE;
  end;

begin
  put(BytesOf('[Open]'#13#10'Editor=D:\M') + [$FC] + BytesOf('ller'#13#10));
  Go:= CreateEvent(NIL, TRUE, FALSE, NIL);
  TRY
    for i:= 0 to High(Threads) do
     begin
      Threads[i]:= make(i);
      Threads[i].Start;
     end;
    SetEvent(Go);
    for i:= 0 to High(Threads) do
     begin
      Threads[i].WaitFor;
      FreeAndNil(Threads[i]);
     end;
  FINALLY
    CloseHandle(Go);
  END;

  Converted:= 0;
  for i:= 0 to High(States) do
    if States[i] = isConverted
    then Inc(Converted)
    else Assert.AreEqual(Ord(isUtf16), Ord(States[i]), 'the others find it converted');
  Assert.AreEqual(1, Converted);
  Assert.AreEqual(GERMAN, value('Editor'));
  Assert.AreEqual(2, files);
end;


{ The mutex of the test stands for another copy of the program that converts at this moment }
procedure TTestIniEncoding.TestMutexHeld_ConversionWaits;
VAR
  Mutex: THandle;
  Second: TThread;
  State: TIniState;
  Old: TBytes;
begin
  Old:= BytesOf('[Open]'#13#10'Editor=x'#13#10);
  put(Old);
  State:= isNoFile;
  Mutex:= CreateMutex(NIL, TRUE, PChar(FMutex));
  TRY
    Second:= TThread.CreateAnonymousThread(
      procedure
      begin
        State:= ConvertIniToUtf16(FFile, FMutex).State;
      end);
    Second.FreeOnTerminate:= FALSE;
    TRY
      Second.Start;
      TRY
        Assert.AreEqual(Cardinal(WAIT_TIMEOUT), WaitForSingleObject(Second.Handle, 300), 'it waits');
        Assert.AreEqual<TBytes>(Old, get(FFile), 'the file while it waits');
      FINALLY
        ReleaseMutex(Mutex);
      END;
      Second.WaitFor;
    FINALLY
      FreeAndNil(Second);
    END;
  FINALLY
    CloseHandle(Mutex);
  END;
  Assert.AreEqual(Ord(isConverted), Ord(State), 'after the release');
end;


{ # The first start }

procedure TTestIniEncoding.TestNewIni_KeepsGreek;
VAR Ini: TIniFile;
begin
  Assert.IsTrue(MakeUtf16Ini(FFile));
  Assert.AreEqual<TBytes>([$FF, $FE], get(FFile));
  Ini:= TIniFile.Create(FFile);
  TRY
    Ini.WriteString('Open', 'Editor', GREEK);
  FINALLY
    FreeAndNil(Ini);
  END;
  Assert.AreEqual(GREEK, value('Editor'));
end;


procedure TTestIniEncoding.TestNewIni_ExistingFile_IsNotTouched;
begin
  put(BytesOf('[Open]'));
  Assert.IsFalse(MakeUtf16Ini(FFile));
  Assert.AreEqual<TBytes>(BytesOf('[Open]'), get(FFile));
end;


procedure TTestIniEncoding.TestIniFileOfApp_IsBelowRoaming;
begin
  Assert.AreEqual(GetEnvironmentVariable('APPDATA') + '\Demo App\Demo App.ini', IniFileOfApp('Demo App'));
end;


{ The two routines stand in two units and must not drift apart }
procedure TTestIniEncoding.TestIniFileOfApp_IsTheFileOfAppData;
begin
  Assert.AreEqual(TAppDataCore.IniFile, IniFileOfApp(TAppDataCore.AppName));
end;


INITIALIZATION
  TDUnitX.RegisterTestFixture(TTestIniEncoding);
{$ENDIF}

end.
