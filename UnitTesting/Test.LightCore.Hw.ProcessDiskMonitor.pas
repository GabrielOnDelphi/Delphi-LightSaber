unit Test.LightCore.Hw.ProcessDiskMonitor;

{=============================================================================================================
   Unit tests for LightCore.Hw.ProcessDiskMonitor.pas

   TTestDiskSums - made-up readings, made-up Windows buffers, and the process list of this PC. Writes only small files.
   TTestDiskLive - this test process writes 200 MB to a file and 200 MB to a pipe. Run it as rarely as possible: the file goes to a real disk.

   All expected values are literals. The times are FILETIME values: steps of 100 nanoseconds since 1601, UTC.
   The offsets of the made-up Windows buffer come from the table in
   C:\Projects\BioniX\ToDo\T442 - Top 5 disk writers\Plan and findings - disk writes on the wallpaper.md (taken from ntexapi.h of https://github.com/winsiderss/phnt).

   The whole fixture is compiled only when MSWINDOWS is defined, because off Windows LightCore.Hw.ProcessDiskMonitor declares nothing.
=============================================================================================================}

interface

{$IFDEF MSWINDOWS}
uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  Winapi.Windows,
  LightCore.Hw.ProcessDiskMonitor;

type
  { One program in the made-up answer of Windows }
  RFakeEntry = record
    PID: Cardinal;
    CreateTime: Int64;
    Name: string;
    Threads: Integer;
    Bytes: Int64;
    HasExtraBlock: Boolean;
  end;

  { Gives the monitor a made-up answer of Windows }
  TFakeMonitor = class(TProcessDiskMonitor)
  private
    procedure writeCardinal(Offset: Integer; Value: Cardinal);
    procedure writeInt64(Offset: Integer; Value: Int64);
    procedure writeAddress(Offset: Integer; Value: NativeUInt);
  protected
    function queryWindows: Boolean; override;
  public
    Entries: array of RFakeEntry;
    CallFails: Boolean;
    CutBytes: Integer;        { Windows "returns" this many bytes less than the entries need }
    procedure AddEntry(PID: Cardinal; CONST Name: string; Bytes: Int64; HasExtraBlock: Boolean);
  end;

  [TestFixture]
  TTestDiskSums = class
  private
    FMonitor: TProcessDiskMonitor;
    FFolder: string;
    FFile: string;
    procedure readEveryMinute(FromMinute, ToMinute: Integer; CONST Items: TProcessCounters);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    { This PC }
    [Test]
    procedure Sample_ThisPC_IsAvailable;
    [Test]
    procedure ReadProcesses_ThisProcess_HasItsNumberNameAndCreateTime;

    { Made-up answers of Windows }
    [Test]
    procedure ReadProcesses_MadeUpBuffer_ReadsEveryField;
    [Test]
    procedure Sample_NoExtraBlock_IsNotAvailable;
    [Test]
    procedure Sample_WindowsCallFails_IsNotAvailable_ThenRecovers;
    [Test]
    procedure Sample_TwoOddEntries_AreSkipped;
    [Test]
    procedure Sample_CutBuffer_DoesNotReadPastTheEnd;

    { Difference per program }
    [Test]
    procedure AddReading_First_ListsNothing;
    [Test]
    procedure AddReading_OldProgramFirstSeen_OnlySetsStartValue;
    [Test]
    procedure AddReading_ProgramStartedAfterPreviousReading_CountsInFull;
    [Test]
    procedure AddReading_SameNumberOtherCreateTime_IsAnotherProgram;
    [Test]
    procedure AddReading_LowerCounter_AddsNothingAndIsTheNewStart;
    [Test]
    procedure AddReading_CallerReusesItsArray_DifferenceIsRight;
    [Test]
    procedure AddReading_CountsReadings;

    { Top lists }
    [Test]
    procedure TopLists_SameName_AddedUpIgnoringCase;
    [Test]
    procedure TopLists_SevenPrograms_FiveBiggestFirst;
    [Test]
    procedure TopLists_EqualBytes_OrderedByName;
    [Test]
    procedure TopLists_ExcludeName_HidesProgram;

    { Periods }
    [Test]
    procedure TopShort_EntryLeavesAfter10Minutes;
    [Test]
    procedure TopLong_EntryLeavesAfter12Hours;
    [Test]
    procedure Covered_GrowsToThePeriodLength;

    { Gaps and clock }
    [Test]
    procedure Gap_60Seconds_IsNoGap;
    [Test]
    procedure Gap_61Seconds_OnlyLongListGetsTheDifference;
    [Test]
    procedure Gap_12Hours_KeepsTheDifference;
    [Test]
    procedure Gap_Over12Hours_StartsAgain;
    [Test]
    procedure ClockBack_3Hours_DropsTheFuture;
    [Test]
    procedure ClockBack_BeforeTheStart_CoversNothing;
    [Test]
    procedure ClockBack_After13Hours_CoversOnlyWhatIsKept;
    [Test]
    procedure ClockBack_7Seconds_KeepsCounting;
    [Test]
    procedure ClockBack_20Hours_StartsAgain;

    { History file }
    [Test]
    procedure SaveLoad_GivesSameLongList;
    [Test]
    procedure SaveLoad_BigFile_GivesSameLongList;
    [Test]
    procedure Load_ProgramStillRunning_AddsToLongListOnly;
    [Test]
    procedure Load_RestartWithin60Seconds_AddsToLongListOnly;
    [Test]
    procedure Load_After13Hours_DropsTheDifference;
    [Test]
    procedure Save_DropsWhatIsOlderThan12Hours;
    [Test]
    procedure Save_3Days_FileDoesNotGrow;
    [Test]
    procedure Save_BeforeFirstReading_KeepsTheOldFile;
    [Test]
    procedure Save_FolderMissing_ReturnsFalse_NextSaveWorks;
    [Test]
    procedure Load_MissingFile_IsNormal;
    [Test]
    procedure Load_EmptyFile_StartsEmpty;
    [Test]
    procedure Load_OneByteChanged_StartsEmpty;
    [Test]
    procedure Load_CutFile_StartsEmpty;
    [Test]
    procedure Load_UnknownVersion_StartsEmpty;
  end;

  [TestFixture]
  TTestDiskLive = class
  public
    [Test]
    procedure File200MB_ShowsAbout200MB;
    [Test]
    procedure Pipe200MB_ShowsLessThan5MB;
  end;
{$ENDIF}

implementation
{$IFDEF MSWINDOWS}

uses
  LightCore.EncodeCRC;

CONST
  SEC    = Int64(10000000);               { 1 second in FILETIME steps }
  MINUTE = Int64(600000000);
  HOUR   = Int64(36000000000);
  T0     = Int64(134422458000000000);     { A day in December 2026. Divides by 10 minutes without a rest, so every test knows where a minute and a block of 10 minutes start }
  OLD    = T0 - HOUR;                     { CreateTime of a program that runs since before the first reading }
  MB     = Int64(1024*1024);
  UNICODE_NAME = 'M'#$00FC'ller '#$6587;  { A German and a Chinese letter }


function Prog(PID: Cardinal; CONST Name: string; Bytes: Int64; CreateTime: Int64 = OLD): RProcessCounter;
begin
  Result.PID:= PID;
  Result.CreateTime:= CreateTime;
  Result.Name:= Name;
  Result.BytesWritten:= Bytes;
end;


{ Bytes of a program in a top list. -1 = not in the list }
function BytesOf(CONST List: TDiskWriters; CONST Name: string): Int64;
VAR i: Integer;
begin
  Result:= -1;
  for i:= 0 to High(List) do
    if List[i].Name = Name
    then EXIT(List[i].Bytes);
end;


{ The whole list as text, such as 'chrome=30 svchost=10' }
function AsText(CONST List: TDiskWriters): string;
VAR i: Integer;
begin
  Result:= '';
  for i:= 0 to High(List) do
    begin
      if i > 0 then Result:= Result+ ' ';
      Result:= Result+ List[i].Name+ '='+ IntToStr(List[i].Bytes);
    end;
end;


{ A new folder below the temporary folder, for one test }
function MakeTestFolder: string;
begin
  Result:= IncludeTrailingPathDelimiter(TPath.GetTempPath)+ 'Test ProcessDiskMonitor '+ TGUID.NewGuid.ToString+ '\';
  ForceDirectories(Result);
end;


{ Deletes the files of the test folder and the folder itself. Does not look into subfolders: the tests make none, so RemoveDir would refuse }
procedure RemoveTestFolder(CONST Folder: string);
VAR FileName: string;
begin
  Assert.IsTrue(Folder.StartsWith(IncludeTrailingPathDelimiter(TPath.GetTempPath)+ 'Test ProcessDiskMonitor {'), 'Not a folder of this test: '+ Folder);
  for FileName in TDirectory.GetFiles(Folder) do
    if FileName.StartsWith(Folder)
    then System.SysUtils.DeleteFile(FileName);
  RemoveDir(Folder);
end;


{ Own name as the top lists show it }
function OwnName: string;
begin
  Result:= ChangeFileExt(ExtractFileName(ParamStr(0)), '');
end;




{-------------------------------------------------------------------------------------------------------------
   TFakeMonitor
-------------------------------------------------------------------------------------------------------------}
CONST
  {$IFDEF WIN64}
  FAKE_NAME_ADDRESS = 64;
  FAKE_PID          = 80;
  FAKE_FIRST_THREAD = 256;
  FAKE_THREAD_SIZE  = 80;
  FAKE_EXTRA_SIZE   = 368;
  {$ELSE}
  FAKE_NAME_ADDRESS = 60;
  FAKE_PID          = 68;
  FAKE_FIRST_THREAD = 184;
  FAKE_THREAD_SIZE  = 64;
  FAKE_EXTRA_SIZE   = 216;
  {$ENDIF}


procedure TFakeMonitor.writeCardinal(Offset: Integer; Value: Cardinal);
begin
  Move(Value, FBuffer[Offset], SizeOf(Value));
end;


procedure TFakeMonitor.writeInt64(Offset: Integer; Value: Int64);
begin
  Move(Value, FBuffer[Offset], SizeOf(Value));
end;


procedure TFakeMonitor.writeAddress(Offset: Integer; Value: NativeUInt);
begin
  Move(Value, FBuffer[Offset], SizeOf(Value));
end;


procedure TFakeMonitor.AddEntry(PID: Cardinal; CONST Name: string; Bytes: Int64; HasExtraBlock: Boolean);
begin
  SetLength(Entries, Length(Entries)+ 1);
  Entries[High(Entries)].PID:= PID;
  Entries[High(Entries)].CreateTime:= OLD+ PID;
  Entries[High(Entries)].Name:= Name;
  Entries[High(Entries)].Threads:= 1+ Length(Entries);    { Another number of threads in every entry }
  Entries[High(Entries)].Bytes:= Bytes;
  Entries[High(Entries)].HasExtraBlock:= HasExtraBlock;
end;


function TFakeMonitor.queryWindows: Boolean;
VAR
  i, Start, Extra, NameStart, NameBytes, Next: Integer;
begin
  if CallFails then EXIT(FALSE);

  FBuffer:= NIL;
  SetLength(FBuffer, 64*1024);     { SetLength fills a new array with zeroes }
  Start:= 0;
  for i:= 0 to High(Entries) do
    begin
      Extra:= Start+ FAKE_FIRST_THREAD+ Entries[i].Threads* FAKE_THREAD_SIZE;
      NameStart:= Extra;
      if Entries[i].HasExtraBlock then
        begin
          writeInt64(Extra  , 999999);                  { BytesRead: must never be reported }
          writeInt64(Extra+8, Entries[i].Bytes);
          NameStart:= Extra+ FAKE_EXTRA_SIZE;
        end;

      NameBytes:= Length(Entries[i].Name)* 2;
      if NameBytes > 0 then
        begin
          Move(Entries[i].Name[1], FBuffer[NameStart], NameBytes);
          writeAddress(Start+ FAKE_NAME_ADDRESS, NativeUInt(@FBuffer[NameStart]));
        end;
      Next:= (NameStart+ NameBytes+ 2+ 7) AND NOT 7;    { Windows starts every entry at a multiple of 8 }

      writeCardinal(Start+  4, Entries[i].Threads);
      writeInt64   (Start+ 32, Entries[i].CreateTime);
      writeCardinal(Start+ 56, NameBytes);
      writeAddress (Start+ FAKE_PID, Entries[i].PID);
      if i < High(Entries)
      then writeCardinal(Start, Next- Start);
      Start:= Next;
    end;
  FBufferUsed:= Start- CutBytes;
  Result:= TRUE;
end;




{-------------------------------------------------------------------------------------------------------------
   TTestDiskSums
-------------------------------------------------------------------------------------------------------------}
procedure TTestDiskSums.Setup;
begin
  FMonitor:= TProcessDiskMonitor.Create;
  FFolder:= MakeTestFolder;
  FFile:= FFolder+ 'History.bin';
end;


procedure TTestDiskSums.TearDown;
begin
  FreeAndNil(FMonitor);
  RemoveTestFolder(FFolder);
end;


{ The same reading once a minute: T0+FromMinute, ..., T0+ToMinute }
procedure TTestDiskSums.readEveryMinute(FromMinute, ToMinute: Integer; CONST Items: TProcessCounters);
VAR i: Integer;
begin
  for i:= FromMinute to ToMinute do
    FMonitor.AddReading(Items, T0+ i*MINUTE);
end;


procedure TTestDiskSums.Sample_ThisPC_IsAvailable;
begin
  Assert.IsTrue(FMonitor.State = dmNotMeasured, 'Before the first reading');
  Assert.IsFalse(FMonitor.Available);

  Assert.IsTrue(FMonitor.Sample, 'Sample must succeed on this PC');
  Assert.IsTrue(FMonitor.State = dmAvailable, 'After the first reading');
  Assert.IsTrue(FMonitor.Available);
  Assert.AreEqual(1, FMonitor.ReadingCount);
end;


procedure TTestDiskSums.ReadProcesses_ThisProcess_HasItsNumberNameAndCreateTime;
VAR
  Items: TProcessCounters;
  ReadingTime: Int64;
  i, Found: Integer;
  SystemBytes: Int64;
  CreateTime, ExitTime, KernelTime, UserTime: TFileTime;
begin
  Assert.IsTrue(FMonitor.ReadProcesses(Items, ReadingTime));
  Assert.IsTrue(Length(Items) > 20, 'Windows always runs more than 20 programs, got '+ IntToStr(Length(Items)));

  Found:= -1;
  SystemBytes:= -1;
  for i:= 0 to High(Items) do
    begin
      Assert.IsTrue(Items[i].PID <> 0, 'Process number 0 must be skipped');
      if Items[i].PID = GetCurrentProcessId
      then Found:= i;
      if (Items[i].PID = 4) AND (Items[i].Name = 'System')      { Windows itself always has the process number 4 }
      then SystemBytes:= Items[i].BytesWritten;
    end;
  Assert.IsTrue(SystemBytes > 0, 'The process System is missing, or its counter is 0');
  Assert.IsTrue(Found >= 0, 'This process is missing');

  Assert.IsTrue(GetProcessTimes(GetCurrentProcess, CreateTime, ExitTime, KernelTime, UserTime));
  Assert.AreEqual(ExtractFileName(ParamStr(0)), Items[Found].Name);
  Assert.AreEqual<Int64>((Int64(CreateTime.dwHighDateTime) shl 32) OR CreateTime.dwLowDateTime, Items[Found].CreateTime);
  Assert.IsTrue(ReadingTime > Items[Found].CreateTime, 'The reading is later than the start of this process');
  Assert.IsTrue(ReadingTime < Items[Found].CreateTime+ HOUR, 'This test process is younger than 1 hour, so both times use the same clock');
end;


procedure TTestDiskSums.ReadProcesses_MadeUpBuffer_ReadsEveryField;
VAR
  Fake: TFakeMonitor;
  Items: TProcessCounters;
  ReadingTime: Int64;
begin
  Fake:= TFakeMonitor.Create;
  TRY
    Fake.AddEntry(0  , ''         , 0            , FALSE);   { The idle process has no name and no written bytes }
    Fake.AddEntry(4  , 'System'   , 5000000000000, TRUE);
    Fake.AddEntry(712, 'a.exe'    , 0            , TRUE);
    Fake.AddEntry(99999, 'long name.exe', 77     , TRUE);
    Assert.IsTrue(Fake.ReadProcesses(Items, ReadingTime));
    Assert.AreEqual(3, Integer(Length(Items)));

    Assert.AreEqual<Cardinal>(4, Items[0].PID);
    Assert.AreEqual('System', Items[0].Name);
    Assert.AreEqual<Int64>(5000000000000, Items[0].BytesWritten);
    Assert.AreEqual<Int64>(OLD+ 4, Items[0].CreateTime);

    Assert.AreEqual<Cardinal>(712, Items[1].PID);
    Assert.AreEqual('a.exe', Items[1].Name);
    Assert.AreEqual<Int64>(0, Items[1].BytesWritten);

    Assert.AreEqual<Cardinal>(99999, Items[2].PID);
    Assert.AreEqual('long name.exe', Items[2].Name);
    Assert.AreEqual<Int64>(77, Items[2].BytesWritten);
    Assert.AreEqual<Int64>(OLD+ 99999, Items[2].CreateTime);
  FINALLY
    FreeAndNil(Fake);
  END;
end;


{ A Windows without the extra block: the name starts where the block should start }
procedure TTestDiskSums.Sample_NoExtraBlock_IsNotAvailable;
VAR
  Fake: TFakeMonitor;
  i: Integer;
begin
  Fake:= TFakeMonitor.Create;
  TRY
    for i:= 1 to 20 do
      Fake.AddEntry(i*4, 'p'+ IntToStr(i)+ '.exe', 0, FALSE);
    Assert.IsFalse(Fake.Sample);
    Assert.IsTrue(Fake.State = dmNotAvailable, 'Must differ from "not measured yet"');
    Assert.IsFalse(Fake.Available);
    Assert.AreEqual(0, Fake.ReadingCount);
    Assert.AreEqual('', AsText(Fake.TopLong));

    { Most entries without the block: the one good entry may be a chance hit }
    Fake.Entries:= NIL;
    Fake.AddEntry(100, 'a.exe', 10, TRUE);
    for i:= 1 to 5 do
      Fake.AddEntry(200+ i*4, 'p'+ IntToStr(i)+ '.exe', 0, FALSE);
    Assert.IsTrue(Fake.Sample, '1 good entry and 5 without the block');
    Assert.AreEqual(1, Fake.ReadingCount);

    Fake.AddEntry(300, 'p6.exe', 0, FALSE);
    Assert.IsFalse(Fake.Sample, '1 good entry and 6 without the block');
    Assert.IsTrue(Fake.State = dmNotAvailable);
    Assert.AreEqual(1, Fake.ReadingCount);
  FINALLY
    FreeAndNil(Fake);
  END;
end;


procedure TTestDiskSums.Sample_WindowsCallFails_IsNotAvailable_ThenRecovers;
VAR Fake: TFakeMonitor;
begin
  Fake:= TFakeMonitor.Create;
  TRY
    Fake.AddEntry(100, 'a.exe', 1000, TRUE);
    Assert.IsTrue(Fake.Sample);
    Fake.Entries[0].Bytes:= 1600;
    Assert.IsTrue(Fake.Sample);
    Assert.AreEqual('a=600', AsText(Fake.TopShort));

    Fake.CallFails:= TRUE;
    Assert.IsFalse(Fake.Sample);
    Assert.IsTrue(Fake.State = dmNotAvailable);
    Assert.AreEqual(2, Fake.ReadingCount, 'A failed reading does not count');
    Assert.AreEqual('', AsText(Fake.TopShort));
    Assert.AreEqual('', AsText(Fake.TopLong));

    Fake.CallFails:= FALSE;
    Fake.Entries[0].Bytes:= 1650;
    Assert.IsTrue(Fake.Sample);
    Assert.IsTrue(Fake.Available);
    Assert.AreEqual('a=650', AsText(Fake.TopShort), 'The sums survive a failed reading');
    Assert.AreEqual('a=650', AsText(Fake.TopLong));
  FINALLY
    FreeAndNil(Fake);
  END;
end;


procedure TTestDiskSums.Sample_TwoOddEntries_AreSkipped;
VAR
  Fake: TFakeMonitor;
  Items: TProcessCounters;
  ReadingTime: Int64;
begin
  Fake:= TFakeMonitor.Create;
  TRY
    Fake.AddEntry(100, 'a.exe'   , 10, TRUE);
    Fake.AddEntry(104, 'odd1.exe', 20, FALSE);
    Fake.AddEntry(108, ''        , 30, TRUE);
    Fake.AddEntry(112, 'b.exe'   , 40, TRUE);
    Assert.IsTrue(Fake.ReadProcesses(Items, ReadingTime));
    Assert.AreEqual(2, Integer(Length(Items)));
    Assert.AreEqual('a.exe', Items[0].Name);
    Assert.AreEqual('b.exe', Items[1].Name);
    Assert.AreEqual<Int64>(40, Items[1].BytesWritten);
  FINALLY
    FreeAndNil(Fake);
  END;
end;


{ First case: the last entry starts inside the returned bytes but its fixed part does not fit any more.
  Second case: only the name of the last entry is cut. 'b.exe' needs 10 bytes, and Windows rounds its end up to 16: 6 bytes less still hold the name, 7 bytes less do not. }
procedure TTestDiskSums.Sample_CutBuffer_DoesNotReadPastTheEnd;
VAR
  Fake: TFakeMonitor;
  Items: TProcessCounters;
  ReadingTime: Int64;
begin
  Fake:= TFakeMonitor.Create;
  TRY
    Fake.AddEntry(100, 'a.exe', 10, TRUE);
    Fake.AddEntry(104, 'b.exe', 20, TRUE);
    Fake.CutBytes:= 3* FAKE_THREAD_SIZE+ FAKE_EXTRA_SIZE+ 16+ 8;    { 3 threads, the extra block, the name, and 8 bytes of the fixed part of the entry of b.exe }
    Assert.IsFalse(Fake.Sample);
    Assert.IsTrue(Fake.State = dmNotAvailable);

    Fake.CutBytes:= 6;
    Assert.IsTrue(Fake.ReadProcesses(Items, ReadingTime));
    Assert.AreEqual(2, Integer(Length(Items)), 'The whole name of b.exe is there');
    Assert.AreEqual('b.exe', Items[1].Name);

    Fake.CutBytes:= 7;
    Assert.IsTrue(Fake.ReadProcesses(Items, ReadingTime), 'One entry without a name is skipped');
    Assert.AreEqual(1, Integer(Length(Items)), 'The name of b.exe ends behind the returned bytes');
    Assert.AreEqual('a.exe', Items[0].Name);
  FINALLY
    FreeAndNil(Fake);
  END;
end;


procedure TTestDiskSums.AddReading_First_ListsNothing;
begin
  FMonitor.AddReading([Prog(1, 'a.exe', 5000), Prog(2, 'b.exe', 7000, T0- SEC)], T0);
  Assert.IsTrue(FMonitor.Available);
  Assert.AreEqual('', AsText(FMonitor.TopShort));
  Assert.AreEqual('', AsText(FMonitor.TopLong));
end;


procedure TTestDiskSums.AddReading_OldProgramFirstSeen_OnlySetsStartValue;
begin
  FMonitor.AddReading([Prog(1, 'a.exe', 10)], T0);
  FMonitor.AddReading([Prog(1, 'a.exe', 10), Prog(2, 'b.exe', 9000, T0)], T0+ 5*SEC);    { b started at the previous reading, not after it }
  Assert.AreEqual('', AsText(FMonitor.TopShort));

  FMonitor.AddReading([Prog(1, 'a.exe', 10), Prog(2, 'b.exe', 9030, T0)], T0+ 10*SEC);
  Assert.AreEqual('b=30', AsText(FMonitor.TopShort));
  Assert.AreEqual('b=30', AsText(FMonitor.TopLong));
end;


procedure TTestDiskSums.AddReading_ProgramStartedAfterPreviousReading_CountsInFull;
begin
  FMonitor.AddReading([Prog(1, 'a.exe', 10)], T0);
  FMonitor.AddReading([Prog(1, 'a.exe', 10), Prog(2, 'b.exe', 9000, T0+ 1)], T0+ 5*SEC);
  Assert.AreEqual('b=9000', AsText(FMonitor.TopShort));
  Assert.AreEqual('b=9000', AsText(FMonitor.TopLong));
end;


procedure TTestDiskSums.AddReading_SameNumberOtherCreateTime_IsAnotherProgram;
begin
  FMonitor.AddReading([Prog(8, 'a.exe', 1000), Prog(9, 'c.exe', 1000)], T0);
  FMonitor.AddReading([Prog(8, 'b.exe', 1700, T0+ 2*SEC), Prog(9, 'c.exe', 5000, OLD- 1)], T0+ 5*SEC);
  Assert.AreEqual('b=1700', AsText(FMonitor.TopLong), 'b counts in full, not 1700-1000. c is another, old program: start value only');
end;


procedure TTestDiskSums.AddReading_LowerCounter_AddsNothingAndIsTheNewStart;
begin
  FMonitor.AddReading([Prog(1, 'a.exe', 1000)], T0);
  FMonitor.AddReading([Prog(1, 'a.exe',  400)], T0+  5*SEC);
  Assert.AreEqual('', AsText(FMonitor.TopLong));
  FMonitor.AddReading([Prog(1, 'a.exe',  450)], T0+ 10*SEC);
  Assert.AreEqual('a=50', AsText(FMonitor.TopLong));
end;


{ An array is shared by reference, so a monitor that only keeps the reference would compare the new counters with themselves }
procedure TTestDiskSums.AddReading_CallerReusesItsArray_DifferenceIsRight;
VAR Items: TProcessCounters;
begin
  SetLength(Items, 1);
  Items[0]:= Prog(1, 'a.exe', 100);
  FMonitor.AddReading(Items, T0);
  Items[0].BytesWritten:= 175;
  FMonitor.AddReading(Items, T0+ 5*SEC);
  Assert.AreEqual('a=75', AsText(FMonitor.TopShort));
end;


procedure TTestDiskSums.AddReading_CountsReadings;
begin
  Assert.AreEqual(0, FMonitor.ReadingCount);
  FMonitor.AddReading([Prog(1, 'a.exe', 100)], T0);
  FMonitor.AddReading([Prog(1, 'a.exe', 100)], T0+ 5*SEC);
  FMonitor.AddReading([], T0+ 10*SEC);
  Assert.AreEqual(3, FMonitor.ReadingCount);
end;


procedure TTestDiskSums.TopLists_SameName_AddedUpIgnoringCase;
begin
  FMonitor.AddReading([Prog(1, 'chrome.exe',  0), Prog(2, 'CHROME.EXE',  0), Prog(3, 'b.exe',  0)], T0);
  FMonitor.AddReading([Prog(1, 'chrome.exe', 10), Prog(2, 'CHROME.EXE', 25), Prog(3, 'b.exe', 20)], T0+ 5*SEC);
  Assert.AreEqual('chrome=35 b=20', AsText(FMonitor.TopShort));
  Assert.AreEqual('chrome=35 b=20', AsText(FMonitor.TopLong));
end;


procedure TTestDiskSums.TopLists_SevenPrograms_FiveBiggestFirst;
begin
  FMonitor.AddReading([Prog(1, 'a.exe',  0), Prog(2, 'b.exe',  0), Prog(3, 'c.exe',  0), Prog(4, 'd.exe', 0), Prog(5, 'e.exe',  0), Prog(6, 'f.exe',  0), Prog(7, 'System', 0)], T0);
  FMonitor.AddReading([Prog(1, 'a.exe', 30), Prog(2, 'b.exe', 70), Prog(3, 'c.exe', 10), Prog(4, 'd.exe', 0), Prog(5, 'e.exe', 50), Prog(6, 'f.exe', 20), Prog(7, 'System', 60)], T0+ 5*SEC);
  Assert.AreEqual('b=70 System=60 e=50 a=30 f=20', AsText(FMonitor.TopShort));
  Assert.AreEqual('b=70 System=60 e=50 a=30 f=20', AsText(FMonitor.TopLong));
end;


{ Six programs with the same number of bytes, fed from z to a. The order ignores the case, and the sixth name is the one that does not fit }
procedure TTestDiskSums.TopLists_EqualBytes_OrderedByName;
begin
  FMonitor.AddReading([Prog(1, 'f.exe',  0), Prog(2, 'e.exe',  0), Prog(3, 'D.exe',  0), Prog(4, 'c.exe',  0), Prog(5, 'B.exe',  0), Prog(6, 'a.exe',  0)], T0);
  FMonitor.AddReading([Prog(1, 'f.exe', 10), Prog(2, 'e.exe', 10), Prog(3, 'D.exe', 10), Prog(4, 'c.exe', 10), Prog(5, 'B.exe', 10), Prog(6, 'a.exe', 10)], T0+ 5*SEC);
  Assert.AreEqual('a=10 B=10 c=10 D=10 e=10', AsText(FMonitor.TopShort));
  Assert.AreEqual('a=10 B=10 c=10 D=10 e=10', AsText(FMonitor.TopLong));
end;


procedure TTestDiskSums.TopLists_ExcludeName_HidesProgram;
begin
  FMonitor.AddReading([Prog(1, 'a.exe', 0), Prog(2, 'b.exe', 0)], T0);
  FMonitor.AddReading([Prog(1, 'a.exe', 9), Prog(2, 'b.exe', 5)], T0+ 5*SEC);
  FMonitor.ExcludeName:= 'A.EXE';
  Assert.AreEqual('b=5', AsText(FMonitor.TopShort));
  Assert.AreEqual('b=5', AsText(FMonitor.TopLong));
  FMonitor.ExcludeName:= 'a';
  Assert.AreEqual('b=5', AsText(FMonitor.TopLong));
  FMonitor.ExcludeName:= '';
  Assert.AreEqual('a=9 b=5', AsText(FMonitor.TopLong), 'The sums hold the excluded program too');
end;


procedure TTestDiskSums.TopShort_EntryLeavesAfter10Minutes;
VAR Items: TProcessCounters;
begin
  FMonitor.AddReading([Prog(1, 'a.exe', 0)], T0);
  Items:= [Prog(1, 'a.exe', 1000)];
  FMonitor.AddReading(Items, T0+ 5*SEC);
  readEveryMinute(1, 9, Items);
  Assert.AreEqual('a=1000', AsText(FMonitor.TopShort), 'After 9 minutes');

  FMonitor.AddReading([Prog(1, 'a.exe', 1007)], T0+ 9*MINUTE+ 50*SEC);
  Assert.AreEqual('a=1007', AsText(FMonitor.TopShort), 'After 9 minutes and 45 seconds');

  { The first minute leaves exactly 10 minutes after it started, the tenth minute exactly 19 minutes after T0 }
  readEveryMinute(10, 10, [Prog(1, 'a.exe', 1007)]);
  Assert.AreEqual('a=7', AsText(FMonitor.TopShort), 'After 10 minutes');
  readEveryMinute(11, 18, [Prog(1, 'a.exe', 1007)]);
  Assert.AreEqual('a=7', AsText(FMonitor.TopShort), 'After 18 minutes');
  readEveryMinute(19, 19, [Prog(1, 'a.exe', 1007)]);
  Assert.AreEqual('', AsText(FMonitor.TopShort), 'After 19 minutes');
  Assert.AreEqual('a=1007', AsText(FMonitor.TopLong));
end;


{ 1000 bytes in the first block of 10 minutes, 500 in the block that starts at minute 60. Each block leaves exactly 12 hours after it started }
procedure TTestDiskSums.TopLong_EntryLeavesAfter12Hours;
begin
  FMonitor.AddReading([Prog(1, 'a.exe', 0)], T0);
  readEveryMinute(1, 60, [Prog(1, 'a.exe', 1000)]);
  readEveryMinute(61, 12*60- 1, [Prog(1, 'a.exe', 1500)]);
  Assert.AreEqual('a=1500', AsText(FMonitor.TopLong), 'After 11 hours and 59 minutes');
  readEveryMinute(12*60, 12*60, [Prog(1, 'a.exe', 1500)]);
  Assert.AreEqual('a=500', AsText(FMonitor.TopLong), 'After 12 hours');
  readEveryMinute(12*60+ 1, 13*60- 1, [Prog(1, 'a.exe', 1500)]);
  Assert.AreEqual('a=500', AsText(FMonitor.TopLong), 'After 12 hours and 59 minutes');
  readEveryMinute(13*60, 13*60, [Prog(1, 'a.exe', 1500)]);
  Assert.AreEqual('', AsText(FMonitor.TopLong), 'After 13 hours');
end;


procedure TTestDiskSums.Covered_GrowsToThePeriodLength;
begin
  Assert.AreEqual(0, FMonitor.CoveredShort, 'Before the first reading');
  Assert.AreEqual(0, FMonitor.CoveredLong);

  FMonitor.AddReading([], T0+ 30*SEC);
  FMonitor.AddReading([], T0+ 30*SEC+ 59*SEC);
  Assert.AreEqual(0, FMonitor.CoveredShort, '59 seconds');
  Assert.AreEqual(0, FMonitor.CoveredLong);
  readEveryMinute(2, 10, []);
  Assert.AreEqual(9, FMonitor.CoveredShort, '9.5 minutes');
  Assert.AreEqual(9, FMonitor.CoveredLong);
  readEveryMinute(11, 12*60, []);
  Assert.AreEqual(10 , FMonitor.CoveredShort, '719.5 minutes');
  Assert.AreEqual(719, FMonitor.CoveredLong);
  readEveryMinute(12*60+ 1, 15*60, []);
  Assert.AreEqual(10 , FMonitor.CoveredShort, '15 hours');
  Assert.AreEqual(720, FMonitor.CoveredLong);
end;


procedure TTestDiskSums.Gap_60Seconds_IsNoGap;
begin
  FMonitor.AddReading([Prog(1, 'a.exe',  0)], T0);
  FMonitor.AddReading([Prog(1, 'a.exe', 80)], T0+ 60*SEC);
  Assert.AreEqual('a=80', AsText(FMonitor.TopShort));
  Assert.AreEqual(1, FMonitor.CoveredShort);
end;


procedure TTestDiskSums.Gap_61Seconds_OnlyLongListGetsTheDifference;
begin
  FMonitor.AddReading([Prog(1, 'a.exe',   0)], T0);
  readEveryMinute(1, 4, [Prog(1, 'a.exe', 100)]);
  Assert.AreEqual('a=100', AsText(FMonitor.TopShort));
  Assert.AreEqual(4, FMonitor.CoveredShort);

  FMonitor.AddReading([Prog(1, 'a.exe', 130), Prog(2, 'new.exe', 7, T0+ 4*MINUTE+ SEC)], T0+ 4*MINUTE+ 61*SEC);
  Assert.AreEqual('', AsText(FMonitor.TopShort), 'The 10-minute period starts again from zero');
  Assert.AreEqual(0, FMonitor.CoveredShort);
  Assert.AreEqual('a=130 new=7', AsText(FMonitor.TopLong));
  Assert.AreEqual(5, FMonitor.CoveredLong);

  FMonitor.AddReading([Prog(1, 'a.exe', 131), Prog(2, 'new.exe', 7, T0+ 4*MINUTE+ SEC)], T0+ 5*MINUTE+ 61*SEC);
  Assert.AreEqual('a=1', AsText(FMonitor.TopShort));
  Assert.AreEqual(1, FMonitor.CoveredShort);
end;


procedure TTestDiskSums.Gap_12Hours_KeepsTheDifference;
begin
  FMonitor.AddReading([Prog(1, 'a.exe',  0)], T0);
  FMonitor.AddReading([Prog(1, 'a.exe', 40)], T0+ 12*HOUR);
  Assert.AreEqual('', AsText(FMonitor.TopShort));
  Assert.AreEqual('a=40', AsText(FMonitor.TopLong));
  Assert.AreEqual(720, FMonitor.CoveredLong);
end;


procedure TTestDiskSums.Gap_Over12Hours_StartsAgain;
begin
  FMonitor.AddReading([Prog(1, 'a.exe',  0)], T0);
  FMonitor.AddReading([Prog(1, 'a.exe', 40)], T0+ 5*SEC);
  FMonitor.AddReading([Prog(1, 'a.exe', 90), Prog(2, 'new.exe', 7, T0+ HOUR)], T0+ 12*HOUR+ 6*SEC);
  Assert.AreEqual('', AsText(FMonitor.TopShort));
  Assert.AreEqual('', AsText(FMonitor.TopLong));
  Assert.AreEqual(0, FMonitor.CoveredShort);
  Assert.AreEqual(0, FMonitor.CoveredLong);

  FMonitor.AddReading([Prog(1, 'a.exe', 93)], T0+ 12*HOUR+ 66*SEC);
  Assert.AreEqual('a=3', AsText(FMonitor.TopShort), 'Counts again after the new start');
  Assert.AreEqual('a=3', AsText(FMonitor.TopLong));
  Assert.AreEqual(1, FMonitor.CoveredLong);
end;


procedure TTestDiskSums.ClockBack_3Hours_DropsTheFuture;
begin
  FMonitor.AddReading([Prog(1, 'a.exe', 0)], T0);
  readEveryMinute(1, 239, [Prog(1, 'a.exe', 1000)]);
  readEveryMinute(240, 240, [Prog(1, 'a.exe', 1500)]);
  Assert.AreEqual('a=1500', AsText(FMonitor.TopLong));

  FMonitor.AddReading([Prog(1, 'a.exe', 1570)], T0+ HOUR);
  Assert.AreEqual('a=1070', AsText(FMonitor.TopLong), 'The 500 bytes of hour 4 now lie in the future');
  Assert.AreEqual('', AsText(FMonitor.TopShort));
  Assert.AreEqual(60, FMonitor.CoveredLong);
  Assert.AreEqual(0, FMonitor.CoveredShort);
end;


{ The start of the 12-hour period cannot lie behind the last reading }
procedure TTestDiskSums.ClockBack_BeforeTheStart_CoversNothing;
begin
  FMonitor.AddReading([], T0);
  FMonitor.AddReading([], T0- HOUR);
  Assert.AreEqual(0, FMonitor.CoveredLong);
  Assert.AreEqual(0, FMonitor.CoveredShort);
end;


{ After 13 hours the first hour is gone. 3 hours back, at hour 10, the list holds the hours 1 to 10: 9 hours }
procedure TTestDiskSums.ClockBack_After13Hours_CoversOnlyWhatIsKept;
begin
  readEveryMinute(0, 13*60, []);
  Assert.AreEqual(720, FMonitor.CoveredLong, 'Precondition: more than 12 hours of readings');
  FMonitor.AddReading([], T0+ 10*HOUR);
  Assert.AreEqual(540, FMonitor.CoveredLong);
end;


procedure TTestDiskSums.ClockBack_7Seconds_KeepsCounting;
begin
  FMonitor.AddReading([Prog(1, 'a.exe',    0)], T0);
  FMonitor.AddReading([Prog(1, 'a.exe',  200)], T0+ 30*SEC);
  FMonitor.AddReading([Prog(1, 'a.exe', 1200)], T0+ 65*SEC);
  FMonitor.AddReading([Prog(1, 'a.exe', 1230)], T0+ 58*SEC);
  Assert.AreEqual('a=230', AsText(FMonitor.TopShort), 'The sum of the second minute now lies in the future');
  Assert.AreEqual('a=1230', AsText(FMonitor.TopLong));
  Assert.AreEqual(0, FMonitor.CoveredShort);
end;


procedure TTestDiskSums.ClockBack_20Hours_StartsAgain;
begin
  FMonitor.AddReading([Prog(1, 'a.exe',   0)], T0);
  FMonitor.AddReading([Prog(1, 'a.exe', 200)], T0+ 5*SEC);
  FMonitor.AddReading([Prog(1, 'a.exe', 300)], T0- 20*HOUR);
  Assert.AreEqual('', AsText(FMonitor.TopLong));
  Assert.AreEqual(0, FMonitor.CoveredLong);
  FMonitor.AddReading([Prog(1, 'a.exe', 310)], T0- 20*HOUR+ 5*SEC);
  Assert.AreEqual('a=10', AsText(FMonitor.TopLong));
  Assert.AreEqual('a=10', AsText(FMonitor.TopShort));
end;


procedure TTestDiskSums.SaveLoad_GivesSameLongList;
VAR Loaded: TProcessDiskMonitor;
begin
  FMonitor.AddReading([Prog(1, 'a.exe', 0), Prog(2, UNICODE_NAME+ '.exe', 0), Prog(3, 'c.exe', 0)], T0);
  readEveryMinute(1, 30, [Prog(1, 'a.exe', 1000), Prog(2, UNICODE_NAME+ '.exe', 5000000000000), Prog(3, 'c.exe', 0)]);
  readEveryMinute(31, 185, [Prog(1, 'a.exe', 1234), Prog(2, UNICODE_NAME+ '.exe', 5000000000000), Prog(3, 'c.exe', 0)]);
  Assert.IsTrue(FMonitor.SaveHistory(FFile));

  Loaded:= TProcessDiskMonitor.Create;
  TRY
    Assert.IsTrue(Loaded.LoadHistory(FFile));
    Assert.AreEqual(UNICODE_NAME+ '=5000000000000 a=1234', AsText(Loaded.TopLong));
    Assert.AreEqual(185, Loaded.CoveredLong);
    Assert.AreEqual('', AsText(Loaded.TopShort), 'The 10-minute sums are not saved');
    Assert.AreEqual(0, Loaded.CoveredShort);
    Assert.AreEqual(0, Loaded.ReadingCount);
    Assert.IsTrue(Loaded.State = dmNotMeasured, 'A loaded history is no reading');

    { The blocks of 10 minutes kept their place: the first one leaves 12 hours after it was written, not 12 hours after the load }
    Loaded.AddReading([], T0+ 12*HOUR+ 10*MINUTE);
    Assert.AreEqual('a=234', AsText(Loaded.TopLong));
  FINALLY
    FreeAndNil(Loaded);
  END;
end;


{ 200 programs that write in every block of 10 minutes make a file of several write buffers of the stream (32 KB each).
  Program number k writes k*1000 bytes per block, so 72 blocks hold k*72000. }
procedure TTestDiskSums.SaveLoad_BigFile_GivesSameLongList;
CONST EXPECTED = 'p200=14400000 p199=14328000 p198=14256000 p197=14184000 p196=14112000';
VAR
  Loaded: TProcessDiskMonitor;
  Items: TProcessCounters;
  i, k: Integer;
begin
  SetLength(Items, 200);
  for i:= 0 to 719 do
    begin
      for k:= 1 to 200 do
        Items[k-1]:= Prog(k, 'p'+ IntToStr(k)+ '.exe', Int64((i+ 9) div 10)* k* 1000);      { Grows at the minutes 1, 11, 21, ..., 711 }
      FMonitor.AddReading(Items, T0+ i*MINUTE);
    end;
  Assert.AreEqual(EXPECTED, AsText(FMonitor.TopLong));
  Assert.IsTrue(FMonitor.SaveHistory(FFile));
  Assert.IsTrue(TFile.GetSize(FFile) > 100*1024, 'The test needs a file of several buffers, got '+ IntToStr(TFile.GetSize(FFile)));

  Loaded:= TProcessDiskMonitor.Create;
  TRY
    Assert.IsTrue(Loaded.LoadHistory(FFile));
    Assert.AreEqual(EXPECTED, AsText(Loaded.TopLong));
    Assert.AreEqual(719, Loaded.CoveredLong);

    { Every saved counter is there: each program adds exactly 1 byte }
    for k:= 0 to 199 do
      Items[k].BytesWritten:= Items[k].BytesWritten+ 1;
    Loaded.AddReading(Items, T0+ 719*MINUTE+ 5*SEC);
    Assert.AreEqual('p200=14400001 p199=14328001 p198=14256001 p197=14184001 p196=14112001', AsText(Loaded.TopLong));
  FINALLY
    FreeAndNil(Loaded);
  END;
end;


procedure TTestDiskSums.Load_ProgramStillRunning_AddsToLongListOnly;
VAR Loaded: TProcessDiskMonitor;
begin
  FMonitor.AddReading([Prog(1, 'a.exe',   0), Prog(2, 'b.exe', 500)], T0);
  FMonitor.AddReading([Prog(1, 'a.exe', 100), Prog(2, 'b.exe', 500)], T0+ 5*SEC);
  Assert.IsTrue(FMonitor.SaveHistory(FFile));

  Loaded:= TProcessDiskMonitor.Create;
  TRY
    Assert.IsTrue(Loaded.LoadHistory(FFile));
    Loaded.AddReading([Prog(1, 'a.exe', 130), Prog(2, 'b.exe', 520), Prog(3, 'new.exe', 7, T0+ HOUR), Prog(4, 'old.exe', 9000)], T0+ 3*HOUR);
    Assert.AreEqual('a=130 b=20 new=7', AsText(Loaded.TopLong), 'old.exe was not in the saved reading and is not new: start value only');
    Assert.AreEqual('', AsText(Loaded.TopShort));
    Assert.AreEqual(180, Loaded.CoveredLong, 'Counts from the first reading before the restart');
    Assert.AreEqual(0, Loaded.CoveredShort);
    Assert.AreEqual(1, Loaded.ReadingCount);
  FINALLY
    FreeAndNil(Loaded);
  END;
end;


procedure TTestDiskSums.Load_RestartWithin60Seconds_AddsToLongListOnly;
VAR Loaded: TProcessDiskMonitor;
begin
  FMonitor.AddReading([Prog(1, 'a.exe', 0)], T0);
  FMonitor.AddReading([Prog(1, 'a.exe', 100)], T0+ 5*SEC);
  Assert.IsTrue(FMonitor.SaveHistory(FFile));

  Loaded:= TProcessDiskMonitor.Create;
  TRY
    Assert.IsTrue(Loaded.LoadHistory(FFile));
    Loaded.AddReading([Prog(1, 'a.exe', 130)], T0+ 25*SEC);
    Assert.AreEqual('a=130', AsText(Loaded.TopLong));
    Assert.AreEqual('', AsText(Loaded.TopShort));
    Loaded.AddReading([Prog(1, 'a.exe', 132)], T0+ 30*SEC);
    Assert.AreEqual('a=2', AsText(Loaded.TopShort));
  FINALLY
    FreeAndNil(Loaded);
  END;
end;


procedure TTestDiskSums.Load_After13Hours_DropsTheDifference;
VAR Loaded: TProcessDiskMonitor;
begin
  FMonitor.AddReading([Prog(1, 'a.exe', 0)], T0);
  FMonitor.AddReading([Prog(1, 'a.exe', 100)], T0+ 5*SEC);
  Assert.IsTrue(FMonitor.SaveHistory(FFile));

  Loaded:= TProcessDiskMonitor.Create;
  TRY
    Assert.IsTrue(Loaded.LoadHistory(FFile));
    Loaded.AddReading([Prog(1, 'a.exe', 130)], T0+ 13*HOUR);
    Assert.AreEqual('', AsText(Loaded.TopLong));
    Assert.AreEqual(0, Loaded.CoveredLong);
  FINALLY
    FreeAndNil(Loaded);
  END;
end;


procedure TTestDiskSums.Save_DropsWhatIsOlderThan12Hours;
VAR
  Loaded: TProcessDiskMonitor;
  Content: string;
begin
  FMonitor.AddReading([Prog(1, 'oldwriter.exe', 0), Prog(2, 'b.exe', 0)], T0);
  readEveryMinute(1, 11*60, [Prog(1, 'oldwriter.exe', 1000), Prog(2, 'b.exe', 0)]);
  Assert.IsTrue(FMonitor.SaveHistory(FFile));
  Content:= TEncoding.ANSI.GetString(TFile.ReadAllBytes(FFile));
  Assert.IsTrue(Pos('oldwriter', Content) > 0, 'After 11 hours the old program must still be in the file');

  readEveryMinute(11*60+ 1, 13*60, [Prog(1, 'oldwriter.exe', 1000), Prog(2, 'b.exe', 300)]);
  Assert.IsTrue(FMonitor.SaveHistory(FFile));
  Content:= TEncoding.ANSI.GetString(TFile.ReadAllBytes(FFile));
  Assert.AreEqual(0, Pos('oldwriter', Content), 'After 13 hours nothing of it may be in the file');

  Loaded:= TProcessDiskMonitor.Create;
  TRY
    Assert.IsTrue(Loaded.LoadHistory(FFile));
    Assert.AreEqual('b=300', AsText(Loaded.TopLong));
  FINALLY
    FreeAndNil(Loaded);
  END;
end;


{ Two programs write all the time. Every hour an installer with a new name and a new process number runs for 10 minutes: such programs would pile up in the file if the old ones stayed. }
procedure TTestDiskSums.Save_3Days_FileDoesNotGrow;
VAR
  i, Installer: Integer;
  Items: TProcessCounters;
  SizeDay1, SizeDay3: Int64;
begin
  SizeDay1:= 0;
  for i:= 0 to 3*24*60 do
    begin
      Installer:= 1000+ i div 60;
      Items:= [Prog(1, 'a.exe', Int64(i)*1000), Prog(2, 'b.exe', Int64(i)*700)];
      if i mod 60 < 10
      then Items:= Items+ [Prog(Installer, 'setup'+ IntToStr(Installer)+ '.exe', (i mod 60)*50, T0+ Int64(Installer- 1000)*HOUR)];
      FMonitor.AddReading(Items, T0+ i*MINUTE);
      if i mod 5 = 0
      then Assert.IsTrue(FMonitor.SaveHistory(FFile));
      if i = 24*60
      then SizeDay1:= TFile.GetSize(FFile);
    end;
  SizeDay3:= TFile.GetSize(FFile);

  Assert.IsTrue(SizeDay1 > 100, 'The file must hold data, got '+ IntToStr(SizeDay1));
  Assert.AreEqual<Int64>(SizeDay1, SizeDay3, 'Same load, same size');
  Assert.AreEqual(1, Integer(Length(TDirectory.GetFiles(FFolder))), 'One file only, no temporary file left');
  Assert.AreEqual<Int64>(-1, BytesOf(FMonitor.TopLong, 'setup1000'), 'The first installer left the list');
  Assert.IsTrue(BytesOf(FMonitor.TopLong, 'a') > 700000, 'a writes 1000 bytes per minute, so 12 hours hold more than 700000');
  Assert.IsTrue(BytesOf(FMonitor.TopLong, 'a') <= 720000, 'and never more than 720000');
end;


procedure TTestDiskSums.Save_BeforeFirstReading_KeepsTheOldFile;
VAR Empty: TProcessDiskMonitor;
begin
  FMonitor.AddReading([Prog(1, 'a.exe', 0)], T0);
  FMonitor.AddReading([Prog(1, 'a.exe', 100)], T0+ 5*SEC);
  Assert.IsTrue(FMonitor.SaveHistory(FFile));

  Empty:= TProcessDiskMonitor.Create;
  TRY
    Assert.IsFalse(Empty.SaveHistory(FFile), 'Nothing to save');
    Assert.IsTrue(Empty.LoadHistory(FFile), 'The old file must still be there');
    Assert.AreEqual('a=100', AsText(Empty.TopLong));
  FINALLY
    FreeAndNil(Empty);
  END;
end;


procedure TTestDiskSums.Save_FolderMissing_ReturnsFalse_NextSaveWorks;
begin
  FMonitor.AddReading([Prog(1, 'a.exe', 0)], T0);
  FMonitor.AddReading([Prog(1, 'a.exe', 100)], T0+ 5*SEC);
  Assert.IsFalse(FMonitor.SaveHistory(FFolder+ 'No such folder\History.bin'));
  Assert.IsTrue(FMonitor.SaveHistory(FFile));
  Assert.IsTrue(FileExists(FFile));
  Assert.AreEqual('a=100', AsText(FMonitor.TopLong), 'A failed save changes no sum');
end;


procedure TTestDiskSums.Load_MissingFile_IsNormal;
begin
  Assert.IsFalse(FMonitor.LoadHistory(FFile));
  Assert.AreEqual('', AsText(FMonitor.TopLong));
  FMonitor.AddReading([Prog(1, 'a.exe', 100)], T0);
  FMonitor.AddReading([Prog(1, 'a.exe', 105)], T0+ 5*SEC);
  Assert.AreEqual('a=5', AsText(FMonitor.TopShort), 'Works as a new monitor');
end;


procedure TTestDiskSums.Load_EmptyFile_StartsEmpty;
begin
  TFile.WriteAllBytes(FFile, NIL);
  Assert.IsFalse(FMonitor.LoadHistory(FFile));
  Assert.AreEqual('', AsText(FMonitor.TopLong));
  Assert.AreEqual(0, FMonitor.CoveredLong);
end;


{ Every byte of the file, one at a time: a changed counter must not give a wrong number }
procedure TTestDiskSums.Load_OneByteChanged_StartsEmpty;
VAR
  Data: TBytes;
  i, Accepted: Integer;
begin
  FMonitor.AddReading([Prog(1, 'a.exe', 0), Prog(2, 'b.exe', 0)], T0);
  FMonitor.AddReading([Prog(1, 'a.exe', 100), Prog(2, 'b.exe', 50)], T0+ 5*SEC);
  Assert.IsTrue(FMonitor.SaveHistory(FFile));
  Data:= TFile.ReadAllBytes(FFile);
  Assert.IsTrue(Length(Data) > 100);

  Accepted:= 0;
  for i:= 0 to High(Data) do
    begin
      Data[i]:= Data[i] XOR $10;
      TFile.WriteAllBytes(FFile, Data);
      if FMonitor.LoadHistory(FFile) OR (AsText(FMonitor.TopLong) <> '') OR (FMonitor.CoveredLong <> 0)
      then Inc(Accepted);
      Data[i]:= Data[i] XOR $10;
    end;
  Assert.AreEqual(0, Accepted, 'Damaged files that were accepted');

  TFile.WriteAllBytes(FFile, Data);
  Assert.IsTrue(FMonitor.LoadHistory(FFile), 'The repaired file loads again');
  Assert.AreEqual('a=100 b=50', AsText(FMonitor.TopLong));
end;


procedure TTestDiskSums.Load_CutFile_StartsEmpty;
VAR
  Data: TBytes;
  Len, Accepted: Integer;
begin
  FMonitor.AddReading([Prog(1, 'a.exe', 0)], T0);
  FMonitor.AddReading([Prog(1, 'a.exe', 100)], T0+ 5*SEC);
  Assert.IsTrue(FMonitor.SaveHistory(FFile));
  Data:= TFile.ReadAllBytes(FFile);

  Accepted:= 0;
  for Len:= Length(Data)- 1 downto 1 do
    begin
      TFile.WriteAllBytes(FFile, Copy(Data, 0, Len));
      if FMonitor.LoadHistory(FFile) OR (AsText(FMonitor.TopLong) <> '')
      then Inc(Accepted);
    end;
  Assert.AreEqual(0, Accepted, 'Cut files that were accepted');
end;


{ The header: 4 bytes magic number, 4 bytes length of the signature, the signature 'DiskWritesHistory' (17 bytes), 2 bytes version. So the version stands at byte 25.
  The last 4 bytes are the CRC32 of everything before them. }
procedure TTestDiskSums.Load_UnknownVersion_StartsEmpty;
VAR Data: TBytes;

  procedure writeWithVersion(Version: Byte);
  VAR Crc: Cardinal;
  begin
    Data[25]:= Version;
    Crc:= CRC32(Copy(Data, 0, Length(Data)- 4));
    Move(Crc, Data[Length(Data)- 4], 4);
    TFile.WriteAllBytes(FFile, Data);
  end;

begin
  FMonitor.AddReading([Prog(1, 'a.exe', 0)], T0);
  FMonitor.AddReading([Prog(1, 'a.exe', 100)], T0+ 5*SEC);
  Assert.IsTrue(FMonitor.SaveHistory(FFile));
  Data:= TFile.ReadAllBytes(FFile);
  Assert.AreEqual(1, Integer(Data[25]), 'The version of the file format');

  writeWithVersion(2);
  Assert.IsFalse(FMonitor.LoadHistory(FFile));
  Assert.AreEqual('', AsText(FMonitor.TopLong));

  writeWithVersion(1);
  Assert.IsTrue(FMonitor.LoadHistory(FFile), 'Only the version made the difference');
  Assert.AreEqual('a=100', AsText(FMonitor.TopLong));
end;




{-------------------------------------------------------------------------------------------------------------
   TTestDiskLive
-------------------------------------------------------------------------------------------------------------}
procedure TTestDiskLive.File200MB_ShowsAbout200MB;
VAR
  Monitor: TProcessDiskMonitor;
  Folder: string;
  Stream: TFileStream;
  Block: TBytes;
  i: Integer;
  Shown: Int64;
begin
  Folder:= MakeTestFolder;
  Monitor:= TProcessDiskMonitor.Create;
  TRY
    Assert.IsTrue(Monitor.Sample);
    Assert.AreEqual<Int64>(-1, BytesOf(Monitor.TopShort, OwnName), 'The first reading lists nothing');

    SetLength(Block, MB);
    for i:= 0 to High(Block) do
      Block[i]:= Byte(i* 7);
    Stream:= TFileStream.Create(Folder+ '200 MB.bin', fmCreate);
    TRY
      for i:= 1 to 200 do
        Stream.WriteBuffer(Block[0], Length(Block));
    FINALLY
      FreeAndNil(Stream);
    END;

    for i:= 1 to 10 do
      begin
        Sleep(500);
        Assert.IsTrue(Monitor.Sample);
        Shown:= BytesOf(Monitor.TopShort, OwnName);
        if Shown >= 195*MB then BREAK;
      end;

    Sleep(1000);      { A counter that still grows must not pass the upper limit later }
    Assert.IsTrue(Monitor.Sample);
    Shown:= BytesOf(Monitor.TopShort, OwnName);
    Assert.IsTrue((Shown >= 195*MB) AND (Shown <= 215*MB), '200 MB written to a file, but the 10-minute list shows '+ IntToStr(Shown)+ ' bytes');
    Assert.AreEqual<Int64>(Shown, BytesOf(Monitor.TopLong, OwnName), 'The 12-hour list holds the same bytes');
    System.Writeln('200 MB (209715200 bytes) to a file: the list shows '+ IntToStr(Shown));
  FINALLY
    FreeAndNil(Monitor);
    RemoveTestFolder(Folder);
  END;
end;


{ Counter of this process in a fresh reading }
function OwnCounter(Monitor: TProcessDiskMonitor): Int64;
VAR
  Items: TProcessCounters;
  ReadingTime: Int64;
  i: Integer;
begin
  Result:= -1;
  Assert.IsTrue(Monitor.ReadProcesses(Items, ReadingTime));
  for i:= 0 to High(Items) do
    if Items[i].PID = GetCurrentProcessId
    then EXIT(Items[i].BytesWritten);
end;


procedure TTestDiskLive.Pipe200MB_ShowsLessThan5MB;
VAR
  Monitor: TProcessDiskMonitor;
  Reader: TThread;
  ReadEnd, WriteEnd: THandle;
  Received, Before, After: Int64;
  Block: TBytes;
  Written: Cardinal;
  i: Integer;
begin
  Received:= 0;
  SetLength(Block, MB);
  Monitor:= TProcessDiskMonitor.Create;
  TRY
    Before:= OwnCounter(Monitor);
    Assert.IsTrue(Before >= 0, 'This process is missing from the reading');

    Assert.IsTrue(CreatePipe(ReadEnd, WriteEnd, NIL, 1024*1024));
    Reader:= TThread.CreateAnonymousThread(
      procedure
      VAR
        Buffer: TBytes;
        Count: Cardinal;
      begin
        SetLength(Buffer, 1024*1024);
        while ReadFile(ReadEnd, Buffer[0], Length(Buffer), Count, NIL) AND (Count > 0) do
          Received:= Received+ Count;
      end);
    Reader.FreeOnTerminate:= FALSE;
    TRY
      Reader.Start;
      TRY
        for i:= 1 to 200 do
          Assert.IsTrue(WriteFile(WriteEnd, Block[0], Length(Block), Written, NIL));
      FINALLY
        CloseHandle(WriteEnd);     { Ends the loop of the reader }
        Reader.WaitFor;
        CloseHandle(ReadEnd);
      END;
    FINALLY
      FreeAndNil(Reader);
    END;
    Assert.AreEqual<Int64>(200*MB, Received, 'The pipe must have carried 200 MB');

    Sleep(1500);                   { The counter of a file write is complete 1 second after the write }
    After:= OwnCounter(Monitor);
    Assert.IsTrue(After >= Before);
    Assert.IsTrue(After- Before < 5*MB, '200 MB through a pipe show as '+ IntToStr(After- Before)+ ' bytes written');
    System.Writeln('200 MB through a pipe: the counter grew by '+ IntToStr(After- Before));
  FINALLY
    FreeAndNil(Monitor);
  END;
end;


initialization
  TDUnitX.RegisterTestFixture(TTestDiskSums);
  TDUnitX.RegisterTestFixture(TTestDiskLive);
{$ENDIF}

end.
