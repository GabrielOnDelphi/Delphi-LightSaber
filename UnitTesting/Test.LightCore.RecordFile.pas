UNIT Test.LightCore.RecordFile;

{=============================================================================================================
   Unit tests for LightCore.RecordFile.pas
   What is saved comes back. A missing, damaged or cut file and a file of another version are ignored without an exception. Only changed values are written.
   Each test writes only inside a folder of its own (Test.RunFolder), which it deletes at its end.
=============================================================================================================}

INTERFACE

USES
  DUnitX.TestFramework,
  System.SysUtils, System.Classes, System.IOUtils, System.DateUtils, System.Hash,
  Test.RunFolder, LightCore.RecordFile;

TYPE
  TSampleKind = (skOne, skTwo, skThree);

  TSampleItem = record
    Name : string;
    Lines: TArray<string>;
  end;

  TSampleReading = record
    Count: Integer;
    Big  : Int64;
    Cost : Double;
    When : TDateTime;
    Kind : TSampleKind;
    Known: Boolean;
    Text : string;
    Items: TArray<TSampleItem>;
  end;

  { The reading of "another version of the program": one more field }
  TNewerReading = record
    Count: Integer;
    Big  : Int64;
    Cost : Double;
    When : TDateTime;
    Kind : TSampleKind;
    Known: Boolean;
    Text : string;
    Items: TArray<TSampleItem>;
    Added: Integer;
  end;

  { The same fields, but the enumeration has a new value in the middle: the number of skThree does not mean skThree any more }
  TMovedKind = (mkOne, mkTwo, mkNew, mkThree);

  TMovedReading = record
    Count: Integer;
    Big  : Int64;
    Cost : Double;
    When : TDateTime;
    Kind : TMovedKind;
    Known: Boolean;
    Text : string;
    Items: TArray<TSampleItem>;
  end;

  { Its size is the same in a Win32 and in a Win64 program }
  TFixedReading = record
    A: Integer;
    B: Word;
  end;

  TObjectReading = record
    Owner: TObject;
  end;

  { A field of a set or a static array type without a name has no RTTI }
  TSampleKinds  = set of TSampleKind;
  TThreeNumbers = array[0..2] of Integer;

  { The kinds of field that TSampleReading does not have }
  TOtherFields = record
    Kinds  : TSampleKinds;
    Numbers: TThreeNumbers;
    Letter : Char;
  end;

  TNoRttiReading = record
    Numbers: array[0..2] of Integer;
  end;

  { After the header (12 bytes) and the time (8 bytes) the file holds the count at byte 20, then the items }
  TListReading = record
    Items: TArray<Integer>;
  end;

  [TestFixture]
  TTestRecordFile = class
  private
    FRoot   : string;
    FFile   : string;
    FReading: TRecordFile;
    function  sample: TSampleReading;
    procedure saveSample;
    procedure checkIgnored(CONST What: string);
    procedure checkBadFields(CONST Bytes: TBytes; CONST Reason: string);
  public
    [Setup]    procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure TestSaved_ComesBack;
    [Test] procedure TestMissing_IsNoReadingAndNoProblem;
    [Test] procedure TestEmpty_IsIgnored;
    [Test] procedure TestCutAnywhere_IsIgnored;
    [Test] procedure TestOneByteChanged_IsIgnored;
    [Test] procedure TestOtherVersion_IsIgnored;
    [Test] procedure TestOtherEnumeration_IsIgnored;
    [Test] procedure TestLocked_IsIgnoredAndKept;
    [Test] procedure TestReadingFromTheFuture_IsIgnored;
    [Test] procedure TestDamaged_IsReplacedByTheNextSave;
    [Test] procedure TestLocked_IsReadWhenItIsFreeAgain;
    [Test] procedure TestLocked_ThenDamaged_LetsTheCallerWrite;
    [Test] procedure TestSameReading_IsNotWrittenAgain;
    [Test] procedure TestSameReading_AfterLoad_IsNotWrittenAgain;
    [Test] procedure TestChangedKeyOnly_DecidesTheWrite;
    [Test] procedure TestSaveTime_WritesTheNewTimeOnce;
    [Test] procedure TestSaveTime_OtherValues_NextSaveWrites;
    [Test] procedure TestFolderMissing_SaysSoAndTriesAgain;
    [Test] procedure TestOtherMagic_IsIgnored;
    [Test] procedure TestFileFormat_IsFixed;
    [Test] procedure TestObjectField_IsRefused;
    [Test] procedure TestFieldWithoutRtti_IsRefused;
    [Test] procedure TestSetArrayAndChar_ComeBack;
    [Test] procedure TestSetKey_AfterLoad_DecidesTheWrite;
    [Test] procedure TestTmpCannotBeWritten_OldFileIsWhole;
    [Test] procedure TestRightChecksumButBadFields_IsIgnored;
  end;


IMPLEMENTATION

CONST
  RunPrefix = 'RecordFile';
  MAGIC     = $04030201;           { The bytes 1, 2, 3, 4 at the start of the file }


procedure TTestRecordFile.Setup;
begin
  FRoot   := NewDeleteTestFolder(RunPrefix);
  FFile   := FRoot + 'reading.bin';
  FReading:= TRecordFile.Create(FFile, MAGIC);
end;


procedure TTestRecordFile.TearDown;
begin
  FreeAndNil(FReading);
  DeleteDeleteTestFolder(FRoot, RunPrefix);
end;


function TTestRecordFile.sample: TSampleReading;
begin
  Result:= Default(TSampleReading);
  Result.Count:= -7;
  Result.Big  := 5_000_000_000;
  Result.Cost := 412.18;
  Result.When := EncodeDateTime(2026, 12, 20, 20, 0, 0, 0);
  Result.Kind := skThree;
  Result.Known:= TRUE;
  Result.Text := 'M' + #$00FC + 'nchen';
  SetLength(Result.Items, 2);
  Result.Items[0].Name := 'first';
  Result.Items[0].Lines:= ['a', '', 'c'];
  Result.Items[1].Name := '';
end;


procedure TTestRecordFile.saveSample;
begin
  FReading.Save<TSampleReading>(sample, IncHour(Now, -1));
  Assert.AreEqual('', FReading.Problem);
end;


{ Load answers FALSE, says why, and hands out nothing of the file }
procedure TTestRecordFile.checkIgnored(CONST What: string);
VAR
  Value: TSampleReading;
  ReadAt: TDateTime;
begin
  Assert.IsFalse(FReading.Load<TSampleReading>(Value, ReadAt), What);
  Assert.AreNotEqual('', FReading.Problem, What + ': a line for the log');
  Assert.AreEqual(0, Value.Count, What);
  Assert.AreEqual('', Value.Text, What);
end;


procedure TTestRecordFile.TestSaved_ComesBack;
VAR
  Value: TSampleReading;
  ReadAt, SavedAt: TDateTime;
begin
  SavedAt:= IncHour(Now, -1);
  FReading.Save<TSampleReading>(sample, SavedAt);

  Assert.IsTrue(FReading.Load<TSampleReading>(Value, ReadAt), FReading.Problem);
  Assert.AreEqual(Double(SavedAt), Double(ReadAt), 1E-9);
  Assert.AreEqual(-7, Value.Count);
  Assert.AreEqual(Int64(5_000_000_000), Value.Big);
  Assert.AreEqual(Double(412.18), Value.Cost, 1E-9);
  Assert.AreEqual('2026-12-20 20:00', FormatDateTime('yyyy"-"mm"-"dd hh":"nn', Value.When));
  Assert.IsTrue(Value.Kind = skThree);
  Assert.IsTrue(Value.Known);
  Assert.AreEqual('M' + #$00FC + 'nchen', Value.Text);
  Assert.AreEqual(2, Integer(Length(Value.Items)));
  Assert.AreEqual('first', Value.Items[0].Name);
  Assert.AreEqual('a,,c', string.Join(',', Value.Items[0].Lines));
  Assert.AreEqual('', Value.Items[1].Name);
  Assert.AreEqual(0, Integer(Length(Value.Items[1].Lines)));
end;


procedure TTestRecordFile.TestMissing_IsNoReadingAndNoProblem;
VAR
  Value: TSampleReading;
  ReadAt: TDateTime;
begin
  Assert.IsFalse(FReading.Load<TSampleReading>(Value, ReadAt));
  Assert.AreEqual('', FReading.Problem, 'the first start is no fault');
end;


procedure TTestRecordFile.TestEmpty_IsIgnored;
begin
  TFile.WriteAllBytes(FFile, NIL);
  checkIgnored('0 bytes');
end;


procedure TTestRecordFile.TestCutAnywhere_IsIgnored;
VAR
  Bytes: TBytes;
  Size: Integer;
begin
  saveSample;
  Bytes:= TFile.ReadAllBytes(FFile);
  Assert.IsTrue(Length(Bytes) > 60);
  for Size:= 0 to Length(Bytes) - 1 do
   begin
    TFile.WriteAllBytes(FFile, Copy(Bytes, 0, Size));
    checkIgnored(IntToStr(Size) + ' bytes left');
   end;
end;


procedure TTestRecordFile.TestOneByteChanged_IsIgnored;
VAR
  Bytes, Bad: TBytes;
  i: Integer;
begin
  saveSample;
  Bytes:= TFile.ReadAllBytes(FFile);
  for i:= 0 to High(Bytes) do
   begin
    Bad:= Copy(Bytes);
    Bad[i]:= Bad[i] XOR $FF;
    TFile.WriteAllBytes(FFile, Bad);
    checkIgnored('byte ' + IntToStr(i));
   end;
end;


procedure TTestRecordFile.TestOtherVersion_IsIgnored;
VAR
  Newer: TNewerReading;
  ReadAt: TDateTime;
begin
  saveSample;
  Assert.IsFalse(FReading.Load<TNewerReading>(Newer, ReadAt), 'an older file for a newer program');
  Assert.IsTrue(Pos('another version', FReading.Problem) > 0, FReading.Problem);

  Newer.Text:= 'newer';
  FReading.Save<TNewerReading>(Newer, IncHour(Now, -1));
  checkIgnored('a newer file for an older program');
end;


procedure TTestRecordFile.TestOtherEnumeration_IsIgnored;
VAR
  Moved: TMovedReading;
  ReadAt: TDateTime;
begin
  saveSample;
  Assert.IsFalse(FReading.Load<TMovedReading>(Moved, ReadAt));
  Assert.IsTrue(Pos('another version', FReading.Problem) > 0, FReading.Problem);
end;


{ Another program, an antivirus for example, holds the file }
procedure TTestRecordFile.TestLocked_IsIgnoredAndKept;
VAR
  Lock: TFileStream;
  Changed, Value: TSampleReading;
  ReadAt: TDateTime;
begin
  saveSample;
  Changed:= sample;
  Changed.Count:= 99;
  Lock:= TFileStream.Create(FFile, fmOpenRead OR fmShareExclusive);
  TRY
    checkIgnored('locked');
    FReading.Save<TSampleReading>(Changed, IncHour(Now, -1));
    Assert.AreNotEqual('', FReading.Problem, 'the file could not be replaced');
  FINALLY
    FreeAndNil(Lock);
  END;
  Assert.IsTrue(FReading.Load<TSampleReading>(Value, ReadAt), FReading.Problem);
  Assert.AreEqual(-7, Value.Count, 'the old file is whole');
end;


{ The clock of the PC was wrong when the file was written, or is wrong now: "last read" would name a time to come }
procedure TTestRecordFile.TestReadingFromTheFuture_IsIgnored;
begin
  FReading.Save<TSampleReading>(sample, IncHour(Now, 2));
  checkIgnored('2 hours from now');
end;


procedure TTestRecordFile.TestDamaged_IsReplacedByTheNextSave;
VAR
  Value: TSampleReading;
  ReadAt: TDateTime;
begin
  TFile.WriteAllBytes(FFile, TEncoding.UTF8.GetBytes(StringOfChar('x', 500)));
  checkIgnored('not our file');
  saveSample;
  Assert.IsTrue(FReading.Load<TSampleReading>(Value, ReadAt), FReading.Problem);
  Assert.AreEqual(-7, Value.Count);
end;


{ A file that was only locked must not be written over }
procedure TTestRecordFile.TestLocked_IsReadWhenItIsFreeAgain;
VAR
  Value: TSampleReading;
  ReadAt: TDateTime;
  Holder: TFileStream;
begin
  Assert.IsFalse(FReading.Load<TSampleReading>(Value, ReadAt));
  Assert.IsTrue(FReading.ReadLocked<TSampleReading>(Value), 'no file: nothing to lose');
  saveSample;
  Holder:= TFileStream.Create(FFile, fmOpenRead OR fmShareExclusive);
  TRY
    Assert.IsFalse(FReading.Load<TSampleReading>(Value, ReadAt));
    Value.Count:= 99;
    Assert.IsFalse(FReading.ReadLocked<TSampleReading>(Value), 'still locked');
    Assert.AreEqual(99, Value.Count, 'the value of the caller stays');
  FINALLY
    FreeAndNil(Holder);
  END;
  Assert.IsTrue(FReading.ReadLocked<TSampleReading>(Value), FReading.Problem);
  Assert.AreEqual(-7, Value.Count, 'the content of the file');
  Value.Count:= 5;
  Assert.IsTrue(FReading.ReadLocked<TSampleReading>(Value));
  Assert.AreEqual(5, Value.Count, 'it is read only once');
end;


procedure TTestRecordFile.TestLocked_ThenDamaged_LetsTheCallerWrite;
VAR
  Value: TSampleReading;
  ReadAt: TDateTime;
  Holder: TFileStream;
begin
  TFile.WriteAllBytes(FFile, TEncoding.UTF8.GetBytes(StringOfChar('x', 500)));
  Holder:= TFileStream.Create(FFile, fmOpenRead OR fmShareExclusive);
  TRY
    Assert.IsFalse(FReading.Load<TSampleReading>(Value, ReadAt));
    Assert.IsFalse(FReading.ReadLocked<TSampleReading>(Value));
  FINALLY
    FreeAndNil(Holder);
  END;
  Value.Count:= 99;
  Assert.IsTrue(FReading.ReadLocked<TSampleReading>(Value), 'a damaged file can be replaced');
  Assert.AreEqual(99, Value.Count);
end;


procedure TTestRecordFile.TestSameReading_IsNotWrittenAgain;
VAR
  Before: Integer;
  Changed: TSampleReading;
begin
  saveSample;
  Before:= TRecordFile.WriteCount;
  saveSample;
  Assert.AreEqual(Before, TRecordFile.WriteCount, 'the same values');

  Changed:= sample;
  Changed.Items[1].Name:= 'x';
  FReading.Save<TSampleReading>(Changed, Now);
  Assert.AreEqual(Before + 1, TRecordFile.WriteCount, 'one text deep inside changed');
end;


procedure TTestRecordFile.TestSameReading_AfterLoad_IsNotWrittenAgain;
VAR
  Value: TSampleReading;
  ReadAt: TDateTime;
  Before: Integer;
begin
  saveSample;
  FreeAndNil(FReading);
  FReading:= TRecordFile.Create(FFile, MAGIC);
  Assert.IsTrue(FReading.Load<TSampleReading>(Value, ReadAt));
  Before:= TRecordFile.WriteCount;
  FReading.Save<TSampleReading>(sample, Now);
  Assert.AreEqual(Before, TRecordFile.WriteCount);
end;


procedure TTestRecordFile.TestChangedKeyOnly_DecidesTheWrite;
VAR
  Value, Key: TSampleReading;
  ReadAt: TDateTime;
  Before: Integer;
begin
  Value:= sample;
  Key  := sample;
  Key.Text:= '';
  FReading.Save<TSampleReading>(Value, Key, Now);
  Before:= TRecordFile.WriteCount;
  Value.Text:= '1 min later';
  FReading.Save<TSampleReading>(Value, Key, Now);
  Assert.AreEqual(Before, TRecordFile.WriteCount, 'the key did not change');
  Key.Count:= 8;
  FReading.Save<TSampleReading>(Value, Key, Now);
  Assert.AreEqual(Before + 1, TRecordFile.WriteCount, 'the key changed');

  Assert.IsTrue(FReading.Load<TSampleReading>(Value, ReadAt), FReading.Problem);
  Assert.AreEqual('1 min later', Value.Text, 'the file holds the values, not the key');
  Assert.AreEqual(-7, Value.Count, 'the file holds the values, not the key');
end;


{ The next start of a program: without SetKey the file would be written again, because Load took all values as the key }
procedure TTestRecordFile.TestSetKey_AfterLoad_DecidesTheWrite;
VAR
  Value, Key: TSampleReading;
  ReadAt: TDateTime;
  Before: Integer;
begin
  Key:= sample;
  Key.Text:= '';
  FReading.Save<TSampleReading>(sample, Key, IncHour(Now, -1));
  FreeAndNil(FReading);
  FReading:= TRecordFile.Create(FFile, MAGIC);
  Assert.IsTrue(FReading.Load<TSampleReading>(Value, ReadAt), FReading.Problem);
  FReading.SetKey<TSampleReading>(Key);

  Before:= TRecordFile.WriteCount;
  Value.Text:= '1 min later';
  FReading.Save<TSampleReading>(Value, Key, Now);
  Assert.AreEqual(Before, TRecordFile.WriteCount, 'only the part outside the key changed');
end;


{ A folder has the name of the .tmp file. A save that wrote straight into the real file would succeed here }
procedure TTestRecordFile.TestTmpCannotBeWritten_OldFileIsWhole;
VAR
  Changed, Value: TSampleReading;
  ReadAt: TDateTime;
begin
  saveSample;
  Assert.IsTrue(CreateDir(FFile + '.tmp'));
  Changed:= sample;
  Changed.Count:= 99;
  FReading.Save<TSampleReading>(Changed, IncHour(Now, -1));
  Assert.IsTrue(Pos('.tmp cannot be written', FReading.Problem) > 0, FReading.Problem);
  Assert.IsTrue(FReading.Load<TSampleReading>(Value, ReadAt), FReading.Problem);
  Assert.AreEqual(-7, Value.Count);
end;


{ Bytes: a file with bad fields. Its checksum is made right, so only the check of the fields can refuse it }
procedure TTestRecordFile.checkBadFields(CONST Bytes: TBytes; CONST Reason: string);
VAR
  Value: TListReading;
  ReadAt: TDateTime;
begin
  PCardinal(@Bytes[8])^:= Cardinal(THashFNV1a32.GetHashValue(Bytes[12], Length(Bytes) - 12));
  TFile.WriteAllBytes(FFile, Bytes);
  Assert.IsFalse(FReading.Load<TListReading>(Value, ReadAt), Reason);
  Assert.IsTrue(Pos(Reason, FReading.Problem) > 0, Reason + ' expected: ' + FReading.Problem);
  Assert.AreEqual<Integer>(0, Length(Value.Items), Reason);
end;


procedure TTestRecordFile.TestRightChecksumButBadFields_IsIgnored;
VAR
  List: TListReading;
  Good, Bad: TBytes;
begin
  List.Items:= [10, 20, 30];
  FReading.Save<TListReading>(List, 1.5);
  Good:= TFile.ReadAllBytes(FFile);
  Assert.AreEqual<Integer>(12 + 8 + 4 + 3 * 4, Length(Good));

  Bad:= Copy(Good);
  PInteger(@Bad[20])^:= -1;
  checkBadFields(Bad, 'bad count -1');

  Bad:= Copy(Good);
  PInteger(@Bad[20])^:= MaxInt;
  checkBadFields(Bad, 'bad count 2147483647');

  checkBadFields(Good + [0], 'it is too long');
  checkBadFields(Copy(Good, 0, Length(Good) - 1), 'it ends too early');
end;


procedure TTestRecordFile.TestSetArrayAndChar_ComeBack;
VAR
  Saved, Value: TOtherFields;
  ReadAt: TDateTime;
begin
  Saved.Kinds     := [skOne, skThree];
  Saved.Numbers[0]:= 11;
  Saved.Numbers[1]:= -22;
  Saved.Numbers[2]:= 33;
  Saved.Letter    := #$0141;
  FReading.Save<TOtherFields>(Saved, 1.5);
  Assert.IsTrue(FReading.Load<TOtherFields>(Value, ReadAt), FReading.Problem);
  Assert.IsTrue(Value.Kinds = [skOne, skThree], 'the set');
  Assert.AreEqual(11,  Value.Numbers[0]);
  Assert.AreEqual(-22, Value.Numbers[1]);
  Assert.AreEqual(33,  Value.Numbers[2]);
  Assert.AreEqual(#$0141, string(Value.Letter));
end;


{ Such a field would be lost without a word }
procedure TTestRecordFile.TestFieldWithoutRtti_IsRefused;
VAR Value: TNoRttiReading;
begin
  Value:= Default(TNoRttiReading);
  Assert.WillRaise(procedure begin FReading.Save<TNoRttiReading>(Value, 1.5); end, EInvalidOpException);
  Assert.IsFalse(FileExists(FFile));
end;


{ At the close of the program: the values were confirmed later than the file says }
procedure TTestRecordFile.TestSaveTime_WritesTheNewTimeOnce;
VAR
  Value: TSampleReading;
  ReadAt, Later: TDateTime;
  Before: Integer;
begin
  saveSample;
  Later := IncMinute(Now, -1);
  Before:= TRecordFile.WriteCount;
  FReading.SaveTime<TSampleReading>(sample, Later);
  FReading.SaveTime<TSampleReading>(sample, Later);
  Assert.AreEqual(Before + 1, TRecordFile.WriteCount, 'the second call has nothing new');
  Assert.IsTrue(FReading.Load<TSampleReading>(Value, ReadAt), FReading.Problem);
  Assert.AreEqual(Double(Later), Double(ReadAt), 1E-9);
end;


{ The file holds the values of SaveTime, so the ones of the first Save are new again }
procedure TTestRecordFile.TestSaveTime_OtherValues_NextSaveWrites;
VAR
  Other, Value: TSampleReading;
  ReadAt: TDateTime;
begin
  saveSample;
  Other:= sample;
  Other.Count:= 99;
  FReading.SaveTime<TSampleReading>(Other, IncMinute(Now, -2));
  FReading.Save<TSampleReading>(sample, IncMinute(Now, -1));
  Assert.IsTrue(FReading.Load<TSampleReading>(Value, ReadAt), FReading.Problem);
  Assert.AreEqual(-7, Value.Count, 'the file kept the values of SaveTime');
end;


procedure TTestRecordFile.TestFolderMissing_SaysSoAndTriesAgain;
VAR
  Value: TSampleReading;
  ReadAt: TDateTime;
begin
  FreeAndNil(FReading);
  FReading:= TRecordFile.Create(FRoot + 'later\reading.bin', MAGIC);
  FReading.Save<TSampleReading>(sample, IncHour(Now, -1));
  Assert.AreNotEqual('', FReading.Problem);

  TDirectory.CreateDirectory(FRoot + 'later');
  saveSample;
  Assert.IsTrue(FReading.Load<TSampleReading>(Value, ReadAt), 'the same values, but the first save failed');
end;


procedure TTestRecordFile.TestOtherMagic_IsIgnored;
VAR
  Other: TRecordFile;
  Value: TSampleReading;
  ReadAt: TDateTime;
begin
  saveSample;
  Other:= TRecordFile.Create(FFile, MAGIC + 1);
  TRY
    Assert.IsFalse(Other.Load<TSampleReading>(Value, ReadAt), 'the file of another program');
    Assert.IsTrue(Pos('bad header', Other.Problem) > 0, Other.Problem);
  FINALLY
    FreeAndNil(Other);
  END;
end;


{ A change here makes the files of all users unreadable.
  The two hashes were computed outside Delphi with the published FNV-1a 32 bit algorithm (seed $811C9DC5, prime $01000193, http://www.isthe.com/chongo/tech/comp/fnv/):
    the layout: the UTF-16 bytes of the text "14:8(A=1:4)(B=1:2)", where 14 = tkRecord and 1 = tkInteger;
    the content: the 14 bytes after the header.
  The time 1.5 is 1899-12-31 12:00, as a Double: 00 00 00 00 00 00 F8 3F. }
procedure TTestRecordFile.TestFileFormat_IsFixed;
VAR
  Fixed: TFixedReading;
  Expected: TBytes;
begin
  Fixed.A:= $0A0B0C0D;
  Fixed.B:= $0E0F;
  FReading.Save<TFixedReading>(Fixed, 1.5);
  Assert.AreEqual('', FReading.Problem);
  Expected:= [1, 2, 3, 4,
              $17, $CF, $C6, $BF,
              $C5, $A9, $59, $D6,
              0, 0, 0, 0, 0, 0, $F8, $3F,
              $0D, $0C, $0B, $0A,
              $0F, $0E];
  Assert.AreEqual<TBytes>(Expected, TFile.ReadAllBytes(FFile));
end;


{ An address on disk means nothing at the next start }
procedure TTestRecordFile.TestObjectField_IsRefused;
VAR Value: TObjectReading;
begin
  Value.Owner:= NIL;
  Assert.WillRaise(procedure begin FReading.Save<TObjectReading>(Value, 1.5); end, EInvalidOpException);
  Assert.IsFalse(FileExists(FFile));
end;


INITIALIZATION
  TDUnitX.RegisterTestFixture(TTestRecordFile);
end.
