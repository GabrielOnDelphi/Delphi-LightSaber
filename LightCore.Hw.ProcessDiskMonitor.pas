UNIT LightCore.Hw.ProcessDiskMonitor;

{=============================================================================================================
   2026.12.20
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Reports the programs that wrote most to the disk: the top 5 of the last 10 minutes and the top 5 of the last 12 hours.
   Only writes to disks count (all disks together). Writes to pipes and to the network do not.
   Works without administrator rights.

   Usage:
      Mon:= TProcessDiskMonitor.Create;
      Mon.LoadHistory(FileName);              // Optional. Before the first Sample
      ...
      Mon.Sample;                             // From a timer of the caller, every READ_INTERVAL_MS
      if Mon.Available then
        for Writer in Mon.TopShort do         // The last 10 minutes. TopLong: the last 12 hours
          WriteLn(Writer.Name, ' ', Writer.Bytes);
      ...
      Mon.SaveHistory(FileName);              // From time to time and at exit
      FreeAndNil(Mon);

   The source:
     NtQuerySystemInformation, class 5 (SystemProcessInformation), lists all running programs in one call.
     After the threads of each program stands a block that Microsoft does not document, SYSTEM_PROCESS_INFORMATION_EXTENSION. It starts with the disk counters of the program: BytesRead, BytesWritten.
     The layout comes from ntexapi.h of https://github.com/winsiderss/phnt and was checked on Windows 11 build 26300: 200 MB written to a file show as 200 MB, 200 MB written to a pipe show as nothing (Test.LightCore.Hw.ProcessDiskMonitor.pas, TTestDiskLive).
     When Windows does not give this block, State is dmNotAvailable and the lists are empty.
     GetProcessIoCounters is not used: it counts a pipe as a write.

   How the bytes are added up:
     - Windows gives one counter per program, which starts at 0 when the program starts. Every reading adds the difference to the previous reading.
     - Same program = same process number and same CreateTime.
     - A program first seen that started after the previous reading counts in full. Any other program first seen only sets its start value.
     - Programs with the same name are added up (all chrome.exe together).
     - Lost: what a program writes between the last reading that saw it and its end, and a program that starts and ends between two readings.

   The two periods:
     - One sum per program and minute for the last 10 minutes, one per program and 10 minutes for the last 12 hours.
       The block that is filled now counts as one of them, so a list really covers 9 to 10 minutes, or 11 hours 50 minutes to 12 hours. Bytes count from the reading that found them, not from the moment they were written: after a gap (see below) the 12-hour list can hold bytes that are older than 12 hours.
     - CoveredShort and CoveredLong tell how many minutes have passed since the measuring started, up to the length of the period.
     - A gap of more than 60 seconds between two readings (the program was closed, the PC slept): nobody knows when inside the gap the bytes were written. The difference goes only into the 12-hour sums, into the block of the new reading, and the 10-minute period starts again.
       The first reading after LoadHistory is treated the same way, however short the gap was.
     - A gap of more than 12 hours: the difference is dropped and both periods start again.
     - The clock jumped backwards: the sums that now lie in the future are dropped. The limits of 60 seconds and 12 hours hold for a jump backwards too.

   The process "System" (Windows itself):
     Its CreateTime is not 0. It is the start of the PC (read from 64-bit code on one PC, during one run of Windows: 3 seconds after the processes "Secure System" and "Registry", just before smss.exe, the first normal program).
     So after a restart of the PC "System" is another program by the rule above. It started after the previous reading, so its counter counts in full, as for every program started since.

   Times:
     Int64, in the units of CreateTime: steps of 100 nanoseconds since 1601, UTC. So a change to summer time moves nothing.

   Notes:
     - Not thread safe. Use it from one thread.
     - The offsets are those of the program, not of Windows: a 32-bit program gets the 32-bit column on a 64-bit Windows too.

   Also see:
     * LightCore.Hw.ProcessCpuMonitor.pas     - the programs that use most CPU and RAM

   The counters come from a Windows call, so the whole unit is declared inside a MSWINDOWS conditional - interface and implementation both. Off Windows an empty list would read as "nobody writes", which is a silent wrong answer, so a call written in an Android, macOS or iOS build fails to compile instead.
=============================================================================================================}

INTERFACE
{$IFDEF MSWINDOWS}

USES
  System.SysUtils;

CONST
  { How often the caller should call Sample.
    Measured from 32-bit code (Debug build) with about 310 programs: one Sample needs 1.6 ms of processor time, nearly all of it inside Windows. Every 5 seconds that is 0.03 % of one processor core.
    A longer interval misses more programs that live only for a short time, such as a compiler. }
  READ_INTERVAL_MS = 5000;

  SHORT_MINUTES    = 10;     { Length of the short period }
  LONG_HOURS       = 12;     { Length of the long period. A change needs a new HISTORY_VERSION }
  LONG_SLOT_MINUTES= 10;     { The long period has one sum per this many minutes. A change needs a new HISTORY_VERSION }
  GAP_SECONDS      = 60;     { More time than this between two readings is a gap }

  SHORT_SLOTS      = SHORT_MINUTES;                          { One sum per minute }
  LONG_SLOTS       = LONG_HOURS * 60 div LONG_SLOT_MINUTES;

TYPE
  { What Windows says about one running program }
  RProcessCounter = record
    PID: Cardinal;
    CreateTime: Int64;
    Name: string;             { As Windows gives it, with .exe }
    BytesWritten: Int64;      { Since the program started }
  end;
  TProcessCounters = array of RProcessCounter;

  { One line of a top list }
  RDiskWriter = record
    Name: string;             { Without .exe }
    Bytes: Int64;
  end;
  TDiskWriters = array of RDiskWriter;

  TDiskMonitorState = (
    dmNotMeasured,            { No reading yet }
    dmAvailable,              { The last reading succeeded }
    dmNotAvailable);          { The last reading failed: this Windows does not give the numbers }


  TProcessDiskMonitor = class
  private
    type
      { The sums of one program name. The sum of block S stands at index S mod <number of blocks>. Block S = time div <length of a block>. }
      RProgram = record
        Name: string;         { Without .exe }
        Short: array[0..SHORT_SLOTS-1] of Int64;
        Long : array[0..LONG_SLOTS-1 ] of Int64;
      end;
      TPrograms = array of RProgram;
    var
      FPrograms    : TPrograms;
      FCounters    : TProcessCounters;     { The previous reading }
      FLastReading : Int64;                { Time of the previous reading, maybe from the history file. 0 = none }
      FShortStart  : Int64;                { Since when the 10-minute sums are measured. 0 = not measured since Create or LoadHistory }
      FLongStart   : Int64;
      FReadingCount: Integer;
      FState       : TDiskMonitorState;
      FReadError   : string;               { Why the last reading failed }
    function  bufferCardinal(Offset: Int64): Cardinal;
    function  bufferInt64   (Offset: Int64): Int64;
    function  bufferAddress (Offset: Int64): NativeUInt;
    function  readEntry(Offset, EndOffset: Int64; OUT Item: RProcessCounter): Boolean;
    procedure clear;
    procedure clearShort;
    procedure clearPassedSlots(NewTime: Int64);
    procedure removeEmptyPrograms;
    procedure addBytes(CONST ExeName: string; Bytes, Time: Int64; ToShort: Boolean);
    procedure addDifferences(CONST Items: TProcessCounters; Time: Int64; ToShort: Boolean);
    function  topList(LongPeriod: Boolean): TDiskWriters;
    function  historySizeLimit: Int64;
  protected
    FBuffer    : TBytes;                   { The answer of Windows }
    FBufferUsed: Int64;                    { Bytes of FBuffer that Windows filled }
    function queryWindows: Boolean; virtual;
  public
    ExcludeName: string;                   { Program to hide from both lists (e.g. 'MyApp.exe'). Case-insensitive, with or without .exe. Its bytes are added up nevertheless, so it can be changed at any time }

    { Measure }
    function  Sample: Boolean;                                                                       { ReadProcesses + AddReading. Returns FALSE if Windows does not give the numbers }
    function  ReadProcesses(OUT Items: TProcessCounters; OUT ReadingTime: Int64): Boolean;           { Reads the counters of all running programs. Changes no sum }
    procedure AddReading(CONST Items: TProcessCounters; ReadingTime: Int64);                         { Does all the sums. Never asks a clock, so a test can feed it with made-up readings }

    { Results }
    function  TopShort: TDiskWriters;                                                                { The last 10 minutes. At most TOP_N programs, the biggest writer first, only programs that wrote something }
    function  TopLong : TDiskWriters;                                                                { The last 12 hours }
    function  CoveredShort: Integer;                                                                 { Minutes really covered by TopShort: 0..10 }
    function  CoveredLong : Integer;                                                                 { Minutes really covered by TopLong: 0..720. Counts from the first reading in the history, also across a restart of the program }
    function  Available: Boolean;
    property  State: TDiskMonitorState read FState;
    property  ReadingCount: Integer    read FReadingCount;                                           { Successful readings. Changes only when there is something new to show }

    { History file }
    function  LoadHistory(CONST FileName: string): Boolean;
    function  SaveHistory(CONST FileName: string): Boolean;
  end;

{$ENDIF}

IMPLEMENTATION
{$IFDEF MSWINDOWS}

USES
  Winapi.Windows, System.Classes, System.Math,
  LightCore.Types, LightCore.LogTypes, LightCore.IO, LightCore.EncodeCRC, LightCore.StreamBuff, LightCore.AppData, LightCore.Hw.ProcessCpuMonitor;

CONST
  TICKS_PER_SECOND = Int64(10000000);
  TICKS_PER_MINUTE = 60* TICKS_PER_SECOND;
  TICKS_SHORT_SLOT = TICKS_PER_MINUTE;
  TICKS_LONG_SLOT  = LONG_SLOT_MINUTES* TICKS_PER_MINUTE;
  TICKS_LONG       = LONG_HOURS* 60* TICKS_PER_MINUTE;

  { Windows }
  SystemProcessInformation    = 5;
  STATUS_INFO_LENGTH_MISMATCH = LongInt($C0000004);

  { Offsets in one entry of SystemProcessInformation. The same in 32 and 64-bit programs: }
  OFS_NEXT_ENTRY   = 0;        { Cardinal. 0 = last entry }
  OFS_THREAD_COUNT = 4;        { Cardinal }
  OFS_CREATE_TIME  = 32;       { Int64 }
  OFS_NAME_BYTES   = 56;       { Word }
  { Different: }
  {$IFDEF WIN64}
  OFS_NAME_ADDRESS = 64;
  OFS_PID          = 80;
  OFS_FIRST_THREAD = 256;
  THREAD_SIZE      = 80;
  {$ELSE}
  OFS_NAME_ADDRESS = 60;
  OFS_PID          = 68;
  OFS_FIRST_THREAD = 184;
  THREAD_SIZE      = 64;
  {$ENDIF}

  { The extra block stands between the last thread and the name }
  OFS_BYTES_WRITTEN= 8;        { Int64 }
  EXTRA_MIN_SIZE   = 40;       { Size of the disk counters at the start of the block. Less room than this before the name: there is no extra block }
  MAX_ODD_ENTRIES  = 5;        { Entries without a name or without the extra block. A few are skipped, more mean that this Windows has another layout }

  { History file }
  HISTORY_SIGNATURE= 'DiskWritesHistory';
  HISTORY_VERSION  = 1;
  COUNTER_FILE_SIZE= 20;       { Bytes of one counter in the file }
  PROGRAM_MIN_SIZE = 5;        { Bytes of a program with an empty name and no sum in the file }
  CRC32_RESIDUE    = $2144DF1C;{ The CRC32 of any data followed by its own CRC32 }


function NtQuerySystemInformation(InfoClass: Cardinal; Buffer: Pointer; BufferSize: Cardinal; OUT ReturnedSize: Cardinal): LongInt; stdcall; external 'ntdll.dll';


function StripExe(CONST ExeName: string): string;
begin
  Result:= ExeName;
  if (Length(Result) > 4) AND SameText(Copy(Result, Length(Result)- 3, 4), '.exe')
  then SetLength(Result, Length(Result)- 4);
end;


function SumOf(CONST Slots: array of Int64): Int64;
VAR i: Integer;
begin
  Result:= 0;
  for i:= 0 to High(Slots) do
    Result:= Result+ Slots[i];
end;




{-------------------------------------------------------------------------------------------------------------
   READ WINDOWS
-------------------------------------------------------------------------------------------------------------}

{ Lets Windows fill FBuffer. Virtual: a test puts a made-up answer there. }
function TProcessDiskMonitor.queryWindows: Boolean;
CONST
  START_SIZE = 1024*1024;
  SPARE_SIZE = 64*1024;        { New programs can start between two calls }
  MAX_TRIES  = 10;
VAR
  Status: LongInt;
  Returned: Cardinal;
  Attempt: Integer;
begin
  if Length(FBuffer) = 0
  then SetLength(FBuffer, START_SIZE);

  for Attempt:= 1 to MAX_TRIES do
    begin
      Returned:= 0;
      Status:= NtQuerySystemInformation(SystemProcessInformation, @FBuffer[0], Length(FBuffer), Returned);
      if Status <> STATUS_INFO_LENGTH_MISMATCH then BREAK;
      SetLength(FBuffer, Max(Int64(Returned), Length(FBuffer))+ SPARE_SIZE);
    end;

  Result:= Status >= 0;        { Negative = error }
  if Result
  then FBufferUsed:= Min(Int64(Returned), Length(FBuffer))
  else FReadError:= 'NtQuerySystemInformation returned '+ IntToHex(Status, 8);
end;


{ These three do not check the offset. The caller does }
function TProcessDiskMonitor.bufferCardinal(Offset: Int64): Cardinal;
begin
  Move(FBuffer[Offset], Result, SizeOf(Result));
end;


function TProcessDiskMonitor.bufferInt64(Offset: Int64): Int64;
begin
  Move(FBuffer[Offset], Result, SizeOf(Result));
end;


function TProcessDiskMonitor.bufferAddress(Offset: Int64): NativeUInt;
begin
  Move(FBuffer[Offset], Result, SizeOf(Result));
end;


{ Reads the entry between the two offsets. The caller has checked that the fixed part of the entry lies inside the buffer.
  Returns FALSE if the entry has no name or no extra block. }
function TProcessDiskMonitor.readEntry(Offset, EndOffset: Int64; OUT Item: RProcessCounter): Boolean;
VAR
  Extra, NameOffset: Int64;
  NameBytes: Word;
begin
  Item.PID:= Cardinal(bufferAddress(Offset+ OFS_PID));
  Item.CreateTime:= bufferInt64(Offset+ OFS_CREATE_TIME);

  Move(FBuffer[Offset+ OFS_NAME_BYTES], NameBytes, SizeOf(NameBytes));
  NameOffset:= Int64(bufferAddress(Offset+ OFS_NAME_ADDRESS))- Int64(NativeUInt(@FBuffer[0]));
  Extra:= Offset+ OFS_FIRST_THREAD+ Int64(bufferCardinal(Offset+ OFS_THREAD_COUNT))* THREAD_SIZE;

  { Name + extra block inside the entry, the block before the name }
  if (NameBytes < SizeOf(Char))
  OR (NameOffset+ NameBytes > EndOffset)
  OR (NameOffset- Extra < EXTRA_MIN_SIZE)
  then EXIT(FALSE);

  Item.BytesWritten:= bufferInt64(Extra+ OFS_BYTES_WRITTEN);
  SetLength(Item.Name, NameBytes div SizeOf(Char));
  Move(FBuffer[NameOffset], Item.Name[1], Length(Item.Name)* SizeOf(Char));
  Result:= Item.BytesWritten >= 0;
end;


function TProcessDiskMonitor.ReadProcesses(OUT Items: TProcessCounters; OUT ReadingTime: Int64): Boolean;
VAR
  Offset, EndOffset: Int64;
  NextEntry: Cardinal;
  Count, Odd: Integer;
  Now_: TFileTime;
begin
  Items:= NIL;

  { Before the question to Windows: a program that starts between the two lines is in this reading, or it starts after ReadingTime and counts in full at the next one }
  GetSystemTimeAsFileTime(Now_);
  ReadingTime:= (Int64(Now_.dwHighDateTime) shl 32) OR Now_.dwLowDateTime;

  if NOT queryWindows then EXIT(FALSE);

  SetLength(Items, 512);
  Count:= 0;
  Odd:= 0;
  Offset:= 0;
  REPEAT
    if Offset+ OFS_FIRST_THREAD > FBufferUsed then
      begin
        FReadError:= 'the list of programs is cut off';
        Items:= NIL;
        EXIT(FALSE);
      end;

    NextEntry:= bufferCardinal(Offset+ OFS_NEXT_ENTRY);
    if NextEntry = 0
    then EndOffset:= FBufferUsed
    else EndOffset:= Min(Offset+ NextEntry, FBufferUsed);

    if bufferAddress(Offset+ OFS_PID) <> 0 then      { Process number 0 is the idle time of the processor }
      begin
        if Count = Length(Items)
        then SetLength(Items, Count+ 256);
        if readEntry(Offset, EndOffset, Items[Count])
        then Inc(Count)
        else Inc(Odd);
      end;

    Offset:= Offset+ NextEntry;
  UNTIL NextEntry = 0;
  SetLength(Items, Count);

  Result:= (Count > 0) AND (Odd <= MAX_ODD_ENTRIES);
  if NOT Result then
    begin
      FReadError:= 'the disk counters are missing for '+ IntToStr(Odd)+ ' of '+ IntToStr(Count+ Odd)+ ' programs';
      Items:= NIL;
    end;
end;


function TProcessDiskMonitor.Sample: Boolean;
VAR
  Items: TProcessCounters;
  ReadingTime: Int64;
begin
  Result:= ReadProcesses(Items, ReadingTime);
  if Result
  then AddReading(Items, ReadingTime)
  else
    begin
      if FState <> dmNotAvailable      { Once, not at every reading }
      then AppDataCore.LogWarn('Disk writes per program are not available: '+ FReadError, laNever);
      FState:= dmNotAvailable;
    end;
end;




{-------------------------------------------------------------------------------------------------------------
   SUMS
-------------------------------------------------------------------------------------------------------------}

{ Forgets all sums and counters }
procedure TProcessDiskMonitor.clear;
begin
  FPrograms:= NIL;
  FCounters:= NIL;
  FLastReading:= 0;
  FShortStart:= 0;
  FLongStart:= 0;
end;


procedure TProcessDiskMonitor.clearShort;
VAR i: Integer;
begin
  for i:= 0 to High(FPrograms) do
    FillChar(FPrograms[i].Short, SizeOf(FPrograms[i].Short), 0);
end;


{ Empties the blocks between the previous reading and NewTime.
  Forward, these places still hold the blocks that are now too old. Backwards, they hold the blocks that now lie in the future. }
procedure TProcessDiskMonitor.clearPassedSlots(NewTime: Int64);
VAR
  i: Integer;
  Slot, First, Last: Int64;
begin
  First:= Min(FLastReading, NewTime) div TICKS_SHORT_SLOT+ 1;
  Last := Max(FLastReading, NewTime) div TICKS_SHORT_SLOT;
  Last := Min(Last, First+ SHORT_SLOTS- 1);     { All places are empty after one round }
  Slot := First;
  while Slot <= Last do
    begin
      for i:= 0 to High(FPrograms) do
        FPrograms[i].Short[Slot mod SHORT_SLOTS]:= 0;
      Inc(Slot);
    end;

  First:= Min(FLastReading, NewTime) div TICKS_LONG_SLOT+ 1;
  Last := Max(FLastReading, NewTime) div TICKS_LONG_SLOT;
  Last := Min(Last, First+ LONG_SLOTS- 1);
  Slot := First;
  while Slot <= Last do
    begin
      for i:= 0 to High(FPrograms) do
        FPrograms[i].Long[Slot mod LONG_SLOTS]:= 0;
      Inc(Slot);
    end;
end;


{ Keeps the table and the history file small: an installer that ran once would stay for ever }
procedure TProcessDiskMonitor.removeEmptyPrograms;
VAR i, Kept: Integer;
begin
  Kept:= 0;
  for i:= 0 to High(FPrograms) do
    if (SumOf(FPrograms[i].Long) > 0) OR (SumOf(FPrograms[i].Short) > 0) then
      begin
        if Kept < i
        then FPrograms[Kept]:= FPrograms[i];
        Inc(Kept);
      end;
  SetLength(FPrograms, Kept);
end;


procedure TProcessDiskMonitor.addBytes(CONST ExeName: string; Bytes, Time: Int64; ToShort: Boolean);
VAR
  i, Found, Slot: Integer;
  Name: string;
begin
  Name:= StripExe(ExeName);
  Found:= -1;
  for i:= 0 to High(FPrograms) do
    if SameText(FPrograms[i].Name, Name) then
      begin
        Found:= i;
        BREAK;
      end;

  if Found < 0 then
    begin
      Found:= Length(FPrograms);
      SetLength(FPrograms, Found+ 1);      { Fills the new sums with zeroes }
      FPrograms[Found].Name:= Name;
    end;

  Slot:= (Time div TICKS_LONG_SLOT) mod LONG_SLOTS;
  FPrograms[Found].Long[Slot]:= FPrograms[Found].Long[Slot]+ Bytes;
  if ToShort then
    begin
      Slot:= (Time div TICKS_SHORT_SLOT) mod SHORT_SLOTS;
      FPrograms[Found].Short[Slot]:= FPrograms[Found].Short[Slot]+ Bytes;
    end;
end;


{ Adds the difference between the previous reading and Items }
procedure TProcessDiskMonitor.addDifferences(CONST Items: TProcessCounters; Time: Int64; ToShort: Boolean);
VAR
  i, j, Previous, NextPlace: Integer;
  Bytes: Int64;
begin
  NextPlace:= 0;
  for i:= 0 to High(Items) do
    begin
      { Windows keeps the order of the programs, so the search starts behind the last hit and nearly always ends at its first step }
      Previous:= -1;
      for j:= 0 to High(FCounters) do
        begin
          if NextPlace > High(FCounters) then NextPlace:= 0;
          if (FCounters[NextPlace].PID = Items[i].PID) AND (FCounters[NextPlace].CreateTime = Items[i].CreateTime)
          then Previous:= NextPlace;
          Inc(NextPlace);
          if Previous >= 0 then BREAK;
        end;

      if Previous >= 0
      then Bytes:= Items[i].BytesWritten- FCounters[Previous].BytesWritten
      else
        if Items[i].CreateTime > FLastReading
        then Bytes:= Items[i].BytesWritten
        else Bytes:= 0;

      if Bytes > 0
      then addBytes(Items[i].Name, Bytes, Time, ToShort);
    end;
end;


procedure TProcessDiskMonitor.AddReading(CONST Items: TProcessCounters; ReadingTime: Int64);
VAR
  Distance: Int64;
  IsGap: Boolean;
begin
  Assert(ReadingTime > 0, 'TProcessDiskMonitor.AddReading: no time');
  Distance:= Abs(ReadingTime- FLastReading);

  if (FLastReading = 0) OR (Distance > TICKS_LONG) then
    begin
      { Start, or start again }
      clear;
      FShortStart:= ReadingTime;
      FLongStart := ReadingTime;
    end
  else
    begin
      clearPassedSlots(ReadingTime);

      { What is older than the period is gone, so the covered time cannot start before it. This matters only if the clock jumps backwards. }
      FLongStart:= Max(FLongStart, FLastReading- TICKS_LONG);
      FLongStart:= Min(FLongStart, ReadingTime);

      IsGap:= (Distance > GAP_SECONDS* TICKS_PER_SECOND) OR (FShortStart = 0);
      if IsGap then
        begin
          clearShort;
          FShortStart:= ReadingTime;
        end;
      FShortStart:= Min(FShortStart, ReadingTime);

      addDifferences(Items, ReadingTime, NOT IsGap);
      removeEmptyPrograms;
    end;

  FCounters:= Copy(Items);       { A copy: the caller may use its array again }
  FLastReading:= ReadingTime;
  FState:= dmAvailable;
  Inc(FReadingCount);
end;




{-------------------------------------------------------------------------------------------------------------
   RESULTS
-------------------------------------------------------------------------------------------------------------}
function TProcessDiskMonitor.topList(LongPeriod: Boolean): TDiskWriters;
VAR
  i, Place: Integer;
  Writer: RDiskWriter;
  Hidden: string;
begin
  Result:= NIL;
  if FState = dmNotAvailable then EXIT;

  Hidden:= StripExe(ExcludeName);
  for i:= 0 to High(FPrograms) do
    begin
      Writer.Name:= FPrograms[i].Name;
      if (Hidden <> '') AND SameText(Writer.Name, Hidden) then Continue;

      if LongPeriod
      then Writer.Bytes:= SumOf(FPrograms[i].Long)
      else Writer.Bytes:= SumOf(FPrograms[i].Short);
      if Writer.Bytes <= 0 then Continue;

      { Insert it at its place. Programs with the same number of bytes stand in the order of their names, so that they do not change places between two readings }
      Place:= Length(Result);
      while (Place > 0)
        AND ((Result[Place-1].Bytes < Writer.Bytes) OR ((Result[Place-1].Bytes = Writer.Bytes) AND (CompareText(Result[Place-1].Name, Writer.Name) > 0))) do
        Dec(Place);
      if Place < TOP_N then
        begin
          Insert(Writer, Result, Place);
          if Length(Result) > TOP_N
          then SetLength(Result, TOP_N);
        end;
    end;
end;


function TProcessDiskMonitor.TopShort: TDiskWriters;
begin
  Result:= topList(FALSE);
end;


function TProcessDiskMonitor.TopLong: TDiskWriters;
begin
  Result:= topList(TRUE);
end;


function TProcessDiskMonitor.CoveredShort: Integer;
begin
  if FShortStart = 0
  then Result:= 0
  else Result:= Min((FLastReading- FShortStart) div TICKS_PER_MINUTE, SHORT_MINUTES);
end;


function TProcessDiskMonitor.CoveredLong: Integer;
begin
  Result:= Min((FLastReading- FLongStart) div TICKS_PER_MINUTE, LONG_HOURS* 60);
end;


function TProcessDiskMonitor.Available: Boolean;
begin
  Result:= FState = dmAvailable;
end;




{-------------------------------------------------------------------------------------------------------------
   HISTORY FILE

   Header (signature, version)
   Int64    start of the 12-hour period
   Int64    time of the last reading
   Integer  number of counters
              Cardinal process number, Int64 CreateTime, Int64 bytes written
   Integer  number of programs
              string   name
              Byte     number of sums above 0
                Byte     age of the block: 0 = the block of the last reading
                Int64    bytes
   Cardinal CRC32 of everything above
-------------------------------------------------------------------------------------------------------------}

{ The file never needs more bytes than this }
function TProcessDiskMonitor.historySizeLimit: Int64;
VAR i: Integer;
begin
  Result:= 256+ Int64(Length(FCounters))* COUNTER_FILE_SIZE;
  for i:= 0 to High(FPrograms) do
    Result:= Result+ 4+ Length(FPrograms[i].Name)* 3+ 1+ LONG_SLOTS* 9;     { UTF-8 needs at most 3 bytes per Char }
end;


{ Replaces the whole file. Nothing in it is older than 12 hours, because AddReading drops older sums.
  Returns FALSE if there is nothing to save (no reading yet), or if the file cannot be written. Then the old file stays as it was, the reason is in the log, and the next call tries again. }
function TProcessDiskMonitor.SaveHistory(CONST FileName: string): Boolean;
VAR
  Stream: TLightStream;
  TempName: string;
  i, Age: Integer;
  LastSlot, Bytes: Int64;
  SumCount: Byte;
begin
  if FLastReading = 0 then EXIT(FALSE);

  TempName:= FileName+ '.tmp';
  LastSlot:= FLastReading div TICKS_LONG_SLOT;
  TRY
    Stream:= TLightStream.CreateWrite(TempName);
    TRY
      { Reserve the room first, so that a full disk fails here. A failure later, with data in the write buffer, would make the destructor of the stream raise before it closes the file, and the next save could not open it }
      Stream.Size:= historySizeLimit;
      Stream.Position:= 0;

      Stream.WriteHeader(HISTORY_SIGNATURE, HISTORY_VERSION);
      Stream.WriteInt64(FLongStart);
      Stream.WriteInt64(FLastReading);

      Stream.WriteInteger(Length(FCounters));
      for i:= 0 to High(FCounters) do
        begin
          Stream.WriteCardinal(FCounters[i].PID);
          Stream.WriteInt64(FCounters[i].CreateTime);
          Stream.WriteInt64(FCounters[i].BytesWritten);
        end;

      Stream.WriteInteger(Length(FPrograms));
      for i:= 0 to High(FPrograms) do
        begin
          SumCount:= 0;
          for Age:= 0 to LONG_SLOTS- 1 do
            if FPrograms[i].Long[(LastSlot- Age) mod LONG_SLOTS] > 0
            then Inc(SumCount);

          Stream.WriteString(FPrograms[i].Name);
          Stream.WriteByte(SumCount);
          for Age:= 0 to LONG_SLOTS- 1 do
            begin
              Bytes:= FPrograms[i].Long[(LastSlot- Age) mod LONG_SLOTS];
              if Bytes > 0 then
                begin
                  Stream.WriteByte(Age);
                  Stream.WriteInt64(Bytes);
                end;
            end;
        end;

      Stream.Size:= Stream.Position;      { Give back the room that was not needed }
      Stream.Position:= 0;
      Stream.WriteCardinal(CRC32Stream(Stream));
      Stream.FlushBuffer;
    FINALLY
      FreeAndNil(Stream);
    END;

    Result:= AtomicReplaceFile(TempName, FileName);
    if NOT Result
    then AppDataCore.LogWarn('Cannot replace the history of disk writes: '+ FileName, laNever);
  EXCEPT
    on E: EStreamError do                 { The file cannot be created or written }
      begin
        AppDataCore.LogWarn('Cannot save the history of disk writes: '+ FileName+ '. '+ E.Message, laNever);
        Result:= FALSE;
      end;
    on E: EOSError do                     { No room on the disk: setting the size failed }
      begin
        AppDataCore.LogWarn('Cannot save the history of disk writes: '+ FileName+ '. '+ E.Message, laNever);
        Result:= FALSE;
      end;
  END;
end;


{ Call it before the first Sample. Until then TopLong and CoveredLong show the state at the time of the save.
  Forgets everything measured so far. Returns FALSE if there is no file (normal at the first start), or if it is damaged or has an unknown version (the reason is in the log). Then the sums start empty. }
function TProcessDiskMonitor.LoadHistory(CONST FileName: string): Boolean;
VAR
  Stream: TLightStream;
  Counters: TProcessCounters;
  Programs: TPrograms;
  LongStart, LastReading, LastSlot, Bytes: Int64;
  Version: Word;
  i, j: Integer;
  Age: Byte;

  { Reads a number of items and checks that so many can still follow. A damaged number could ask for gigabytes }
  function readCount(MinItemSize: Integer): Integer;
  begin
    Result:= Stream.ReadInteger;
    if (Result < 0) OR (Int64(Result)* MinItemSize > Stream.Size- Stream.Position)
    then RAISE EStreamDataError.Create('Invalid number of items: '+ IntToStr(Result));
  end;

begin
  clear;
  if NOT FileExists(FileName) then EXIT(FALSE);

  TRY
    Stream:= TLightStream.CreateRead(FileName);
    TRY
      { Any damage shows here, before ReadHeader, which would report it as an error in the log window }
      if CRC32Stream(Stream) <> CRC32_RESIDUE
      then RAISE EStreamDataError.Create('The file is damaged');

      Stream.Position:= 0;
      Version:= Stream.ReadHeader(HISTORY_SIGNATURE);
      if Version <> HISTORY_VERSION
      then RAISE EStreamDataError.Create('Unknown version: '+ IntToStr(Version));

      LongStart  := Stream.ReadInt64;
      LastReading:= Stream.ReadInt64;
      if (LongStart <= 0) OR (LongStart > LastReading)
      then RAISE EStreamDataError.Create('Invalid time');
      LastSlot:= LastReading div TICKS_LONG_SLOT;

      SetLength(Counters, readCount(COUNTER_FILE_SIZE));
      for i:= 0 to High(Counters) do
        begin
          Counters[i].PID         := Stream.ReadCardinal;
          Counters[i].CreateTime  := Stream.ReadInt64;
          Counters[i].BytesWritten:= Stream.ReadInt64;
        end;

      SetLength(Programs, readCount(PROGRAM_MIN_SIZE));
      for i:= 0 to High(Programs) do
        begin
          Programs[i].Name:= Stream.ReadString;
          for j:= 1 to Stream.ReadByte do
            begin
              Age  := Stream.ReadByte;
              Bytes:= Stream.ReadInt64;
              if (Age >= LONG_SLOTS) OR (Bytes <= 0)
              then RAISE EStreamDataError.Create('Invalid sum');
              Programs[i].Long[(LastSlot- Age) mod LONG_SLOTS]:= Bytes;
            end;
        end;
    FINALLY
      FreeAndNil(Stream);
    END;

    { Only now, when the whole file was read without an error }
    FCounters   := Counters;
    FPrograms   := Programs;
    FLongStart  := LongStart;
    FLastReading:= LastReading;
    Result:= TRUE;
  EXCEPT
    on E: EStreamError do      { Cannot open it, cannot read it, EStreamDataError }
      begin
        AppDataCore.LogWarn('The history of disk writes starts empty. Cannot load '+ FileName+ '. '+ E.Message, laNever);
        Result:= FALSE;
      end;
  END;
end;

{$ENDIF}

end.
