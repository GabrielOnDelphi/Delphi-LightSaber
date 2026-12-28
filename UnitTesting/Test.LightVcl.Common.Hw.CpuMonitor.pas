unit Test.LightVcl.Common.Hw.CpuMonitor;

{=============================================================================================================
   Unit tests for LightVcl.Common.Hw.CpuMonitor.pas
   Tests the INI persistence of TPowerSettings (LoadFromIni / SaveToIni).
   Each test uses its own INI file in a run folder of its own (Test.RunFolder), deleted in TearDown.

   TTestCpuMonitor checks that TCpuMonitor.Usage (the load of the whole system, 0..100) does not miss work done in
   short bursts with sleeps between them, the pattern that GetProcessTimes gets wrong on Windows 11 (header of
   LightCore.Hw.CpuUsageProcess.pas). The test makes such a load itself and knows its true size from the CPU cycles of
   its own process. Other programs may run during the test: the expected value holds their load too.
   It also checks a counter that runs backwards and a failed query of the idle cycles (Usage returns -1).
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.Classes, System.IniFiles,
  LightCore.INIFile, LightVcl.Common.Hw.CpuMonitor;

type
  [TestFixture]
  TTestCpuMonitor = class
  public
    [Test]
    procedure Usage_FirstCall_ReturnsZero_ThenARealValue;
    [Test]
    procedure Usage_ShortBursts_AreNotMissed;
    [Test]
    procedure Usage_CounterRanBackwards_StartsANewInterval;
    [Test]
    procedure Usage_QueryFails_ReturnsMinusOne_NextCallIsReal;
  end;


  [TestFixture]
  TTestPowerSettingsIni = class
  private
    FRunFolder: string;
    FIniPath: string;
    procedure setNonDefaults(Settings: TPowerSettings);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure SaveLoad_RoundTrip_KeepsUserValues;
    [Test]
    procedure Load_MissingKeys_GivesDefaults;
    [Test]
    procedure Save_WritesDocumentedKeyNames;
    [Test]
    procedure Load_ThresholdOutOfRange_IsClamped;
  end;


implementation

USES
  Winapi.Windows, System.Math, System.Diagnostics,
  LightCore.Hw.CpuUsageProcess,
  Test.RunFolder;

CONST
  TestSection = 'TestSection';
  RunPrefix   = 'TestPowerSettings';

  BURST_MS     = 2;      { Each worker spins this long, then sleeps }
  WINDOW_MS    = 2000;   { TPowerSettings reads TCpuMonitor.Usage every 2 seconds }
  WINDOW_COUNT = 3;

TYPE
  { One worker of the load. Short-burst load: spins BURST_MS, calls Sleep(1), and again, until the window is over.
    Full load (FullLoad TRUE, set before Start): spins without a sleep until the window is over. }
  TBurstThread = class(TThread)
  protected
    procedure Execute; override;
  public
    FullLoad: Boolean;
  end;


procedure TBurstThread.Execute;
VAR
  Window, Burst: TStopwatch;
begin
  Window:= TStopwatch.StartNew;
  while Window.ElapsedMilliseconds < WINDOW_MS do
    begin
      Burst:= TStopwatch.StartNew;
      REPEAT
      UNTIL Burst.Elapsed.TotalMilliseconds >= BURST_MS;
      if NOT FullLoad
      then Sleep(1);
    end;
end;


function FileTimeMs(CONST FT: TFileTime): Double;
begin
  Result:= (UInt64(FT.dwHighDateTime) shl 32 + FT.dwLowDateTime) / 10000;   { 100 ns units }
end;


TYPE
  { One reading of every counter the test compares. Each counts up from the start of Windows or of this process. }
  RCounters = record
    IdleCycles: UInt64;   { CPU cycles of the idle threads of all processors (QueryIdleProcessorCycleTime) }
    OwnCycles : UInt64;   { CPU cycles of this process (QueryProcessCycleTime) }
    Stamp     : UInt64;   { The time-stamp counter, the clock both cycle counts use }
    SysIdleMs : Double;   { GetSystemTimes: idle time, summed over all processors }
    SysTotalMs: Double;   { GetSystemTimes: kernel + user time (the kernel time holds the idle time), summed over all processors }
    OwnTimeMs : Double;   { GetProcessTimes of this process: kernel + user }
    procedure Read;
  end;


procedure RCounters.Read;
VAR
  Buffer: array[0..255] of UInt64;   { Room for 256 processors (a processor group holds at most 64); the entries Windows does not fill stay 0 }
  Len: Cardinal;
  i: Integer;
  IdleFT, KernelFT, UserFT, CreationFT, ExitFT: TFileTime;
begin
  FillChar(Buffer, SizeOf(Buffer), 0);
  Len:= SizeOf(Buffer);
  if NOT QueryIdleProcessorCycleTime(Len, Buffer[0])
  then RaiseLastOSError;
  IdleCycles:= 0;
  for i:= Low(Buffer) to High(Buffer) do
    IdleCycles:= IdleCycles + Buffer[i];

  if NOT QueryProcessCycleTime(GetCurrentProcess, OwnCycles)
  then RaiseLastOSError;
  Stamp:= ReadTimeStampCounter;

  if NOT GetSystemTimes(IdleFT, KernelFT, UserFT)
  then RaiseLastOSError;
  SysIdleMs := FileTimeMs(IdleFT);
  SysTotalMs:= FileTimeMs(KernelFT) + FileTimeMs(UserFT);

  if NOT GetProcessTimes(GetCurrentProcess, CreationFT, ExitFT, KernelFT, UserFT)
  then RaiseLastOSError;
  OwnTimeMs:= FileTimeMs(KernelFT) + FileTimeMs(UserFT);
end;


{-------------------------------------------------------------------------------------------------------------
   TTestCpuMonitor
--------------------------------------------------------------------------------------------------------------}

procedure TTestCpuMonitor.Usage_FirstCall_ReturnsZero_ThenARealValue;
VAR
  Monitor: TCpuMonitor;
  Second, Floor: Integer;
  Watch: TStopwatch;
begin
  Monitor:= Default(TCpuMonitor);
  Assert.AreEqual(0, Monitor.Usage, 'The first call only stores the baseline');
  Assert.AreEqual(0, Monitor.Average, 'No sample yet, so the average is 0');

  { This thread keeps one processor busy between the two calls, so the load is at least 100 / CPUCount. Half of that is asked for. }
  Watch:= TStopwatch.StartNew;
  REPEAT
  UNTIL Watch.ElapsedMilliseconds >= 300;
  Second:= Monitor.Usage;
  Floor:= Max(1, 100 div (2 * CPUCount));
  Assert.IsTrue((Second >= Floor) AND (Second <= 100), 'One busy processor of '+ IntToStr(CPUCount)+ ': Usage must read between '+ IntToStr(Floor)+ ' and 100, got '+ IntToStr(Second));
  Assert.AreEqual(Second, Monitor.Average, 'With one sample the average is that sample');
end;


TYPE
  { The private fields of TCpuMonitor, in the same order. Through it the test writes a baseline from the future, which
    is what a counter that ran backwards looks like to Usage, and puts a failing query in place of Windows. }
  RMonitorBaseline = record
    PrevIdle : UInt64;
    PrevStamp: UInt64;
    QueryIdle: TIdleCycleQuery;
    History  : array[0..CPU_HISTORY_SIZE-1] of Integer;
    Count    : Integer;
    Index    : Integer;
  end;
  PMonitorBaseline = ^RMonitorBaseline;


{ The private fields can change. A copy of a different size means the copy above no longer matches. }
procedure assertSameLayout;
begin
  Assert.AreEqual<Integer>(SizeOf(RMonitorBaseline), SizeOf(TCpuMonitor), 'Precondition: RMonitorBaseline must copy the private fields of TCpuMonitor');
end;


{ The query fails as Windows would report it (FALSE), and leaves a count in the buffer far above the real one.
  A Usage that used the buffer of a failed query would store that count as its baseline. }
function failingQuery(VAR BufferLength: Cardinal; VAR ProcessorIdleCycleTime: UInt64): Boolean;
begin
  ProcessorIdleCycleTime:= High(UInt64) div 2;
  Result:= FALSE;
end;


procedure TTestCpuMonitor.Usage_QueryFails_ReturnsMinusOne_NextCallIsReal;
VAR
  Monitor: TCpuMonitor;
  Floor, Value: Integer;
  Watch: TStopwatch;
begin
  assertSameLayout;
  Floor:= Max(1, 100 div (2 * CPUCount));
  Monitor:= Default(TCpuMonitor);
  Assert.AreEqual(0, Monitor.Usage, 'The first call only stores the baseline');

  PMonitorBaseline(@Monitor).QueryIdle:= failingQuery;
  Assert.AreEqual(-1, Monitor.Usage, 'QueryIdleProcessorCycleTime failed: Usage must return -1');
  Assert.AreEqual(0, Monitor.Average, 'A failed call stores no sample');

  { # Windows answers again }
  PMonitorBaseline(@Monitor).QueryIdle:= NIL;
  Watch:= TStopwatch.StartNew;
  REPEAT
  UNTIL Watch.ElapsedMilliseconds >= 300;    { This thread keeps one processor busy, so the load is at least 100 / CPUCount }
  Value:= Monitor.Usage;
  Assert.IsTrue((Value >= Floor) AND (Value <= 100), 'The call after the failed one must be measured from the baseline of the first call, so it reads between '+ IntToStr(Floor)+ ' and 100, got '+ IntToStr(Value));
  Assert.AreEqual(Value, Monitor.Average, 'The good call stores its sample');
end;


procedure TTestCpuMonitor.Usage_CounterRanBackwards_StartsANewInterval;
VAR
  Monitor: TCpuMonitor;
  Floor: Integer;

  procedure keepBusy;
  VAR Watch: TStopwatch;
  begin
    Watch:= TStopwatch.StartNew;
    REPEAT
    UNTIL Watch.ElapsedMilliseconds >= 300;
  end;

  { After a rejected interval the next one must be measured from the real counters again }
  procedure checkNextIntervalIsReal(CONST Which: string);
  VAR Value: Integer;
  begin
    keepBusy;
    Value:= Monitor.Usage;
    Assert.IsTrue((Value >= Floor) AND (Value <= 100), Which+ ': the interval after it must read between '+ IntToStr(Floor)+ ' and 100, got '+ IntToStr(Value));
  end;

begin
  assertSameLayout;
  Floor:= Max(1, 100 div (2 * CPUCount));
  Monitor:= Default(TCpuMonitor);
  Assert.AreEqual(0, Monitor.Usage, 'The first call only stores the baseline');

  { # The time-stamp counter ran backwards }
  PMonitorBaseline(@Monitor).PrevStamp:= High(UInt64);
  Assert.AreEqual(0, Monitor.Usage, 'Stamp below the stored one: no usable interval, so 0');
  Assert.AreEqual(0, Monitor.Average, 'A rejected interval stores no sample');
  checkNextIntervalIsReal('Time-stamp counter ran backwards');

  { # The idle cycle count ran backwards }
  PMonitorBaseline(@Monitor).PrevIdle:= High(UInt64);
  Assert.AreEqual(0, Monitor.Usage, 'Idle cycles below the stored ones: no usable interval, so 0');
  checkNextIntervalIsReal('Idle cycle count ran backwards');
end;


TYPE
  { The numbers of one window of WINDOW_MS. All are shares of all processor time in that window, in percent. }
  RWindow = record
    Usage    : Integer;   { TCpuMonitor.Usage }
    OwnCycles: Double;    { This process by its CPU cycles (QueryProcessCycleTime), the count that sees short bursts }
    OwnTimes : Double;    { This process by GetProcessTimes, the count that misses them }
    SysTimes : Double;    { The busy share of the whole system by GetSystemTimes }
    IdleRef  : Double;    { The busy share of the whole system by the idle-thread cycles (printed only) }
    Line     : string;    { All of the above as text }
  end;


{ Runs one worker per processor for one window and reads every counter before and after it.
  The window of the monitor lies inside the window of the counters, and the workers run inside both. }
function measureWindow(VAR Monitor: TCpuMonitor; FullLoad: Boolean; CONST Name: string): RWindow;
VAR
  Workers: array of TBurstThread;
  Before, After: RCounters;
  i: Integer;
  Stamps, SysMs: Double;
begin
  SetLength(Workers, CPUCount);
  for i:= 0 to High(Workers) do
    begin
      Workers[i]:= TBurstThread.Create(TRUE);
      Workers[i].FullLoad:= FullLoad;
    end;

  Before.Read;
  Monitor.Usage;                        { start the window of the monitor here }
  for i:= 0 to High(Workers) do
    Workers[i].Start;
  for i:= 0 to High(Workers) do
    Workers[i].WaitFor;
  Result.Usage:= Monitor.Usage;
  After.Read;

  for i:= 0 to High(Workers) do
    FreeAndNil(Workers[i]);

  Assert.IsTrue((After.Stamp > Before.Stamp) AND (After.SysTotalMs > Before.SysTotalMs),
    'Precondition: the counters must not run backwards');
  Stamps:= CPUCount * 1.0 * (After.Stamp - Before.Stamp);
  SysMs := After.SysTotalMs - Before.SysTotalMs;

  Result.OwnCycles:= 100 * (After.OwnCycles - Before.OwnCycles) / Stamps;
  Result.OwnTimes := 100 * (After.OwnTimeMs - Before.OwnTimeMs) / SysMs;
  Result.SysTimes := 100 * (1 - (After.SysIdleMs - Before.SysIdleMs) / SysMs);
  Result.IdleRef  := 100 * (1 - (After.IdleCycles - Before.IdleCycles) / Stamps);

  Result.Line:= Name+ ' ('+ IntToStr(CPUCount)+ ' processors): this process: cycles '+ FormatFloat('0.0', Result.OwnCycles)
              + '%, GetProcessTimes '+ FormatFloat('0.0', Result.OwnTimes)
              + '%; whole system: GetSystemTimes '+ FormatFloat('0.0', Result.SysTimes)
              + '%, idle cycles '+ FormatFloat('0.0', Result.IdleRef)+ '%; TCpuMonitor.Usage '+ IntToStr(Result.Usage)+ '%';
  if IsConsole
  then System.Writeln(Result.Line);
end;


{ One worker per processor works in 2 ms bursts with a Sleep(1) between them, for three windows of 2 seconds.
  A fourth window follows in which every worker spins without a sleep.

  The checks hold whatever other programs do during the test, also on a fully loaded computer:
    - The whole system is never less busy than this one process. So Usage must not read below the share of this
      process, taken from its CPU cycles (QueryProcessCycleTime), the count that sees short bursts.
      GetSystemTimes fails this check in a window in which it misses the bursts: it then reads lower than this
      process alone uses. Each line printed shows what GetSystemTimes read in that window.
    - With every processor spinning, Usage must read 90 or more.
    - Usage must not read far above GetSystemTimes in every burst window. GetSystemTimes is lumpy (it was seen 12
      points off in one window), so the margin is wide and one window that agrees is enough. This check catches a
      Usage that always reads high; on a computer that is busy anyway it proves nothing.
  All windows are measured and printed first, then judged. }
procedure TTestCpuMonitor.Usage_ShortBursts_AreNotMissed;
CONST
  MAX_BELOW_OWN = 2;     { Rounding of Usage to a whole percent, and counters that are not read at the same instant }
  MIN_OWN       = 3;     { The bursts use about 13% on an idle 12-processor computer; under full load of other programs the workers still get a part of it }
  MAX_ABOVE_SYS = 25;
  MIN_FULL_LOAD = 90;
VAR
  Monitor: TCpuMonitor;
  w: Integer;
  Bursts: array[1..WINDOW_COUNT] of RWindow;
  Full: RWindow;
  SmallestAbove: Double;
begin
  Monitor:= Default(TCpuMonitor);
  Monitor.Usage;   { baseline }

  for w:= 1 to WINDOW_COUNT do
    Bursts[w]:= measureWindow(Monitor, FALSE, 'Burst window '+ IntToStr(w));
  Full:= measureWindow(Monitor, TRUE, 'Full-load window');

  SmallestAbove:= MaxDouble;
  for w:= 1 to WINDOW_COUNT do
    begin
      Assert.IsTrue(Bursts[w].Usage >= 0, 'TCpuMonitor.Usage failed. '+ Bursts[w].Line);
      Assert.IsTrue(Bursts[w].OwnCycles > MIN_OWN, 'Precondition: the bursts of this process must use more than '+ IntToStr(MIN_OWN)+ '% of all processor time. '+ Bursts[w].Line);
      Assert.IsTrue(Bursts[w].Usage >= Bursts[w].OwnCycles - MAX_BELOW_OWN,
        'TCpuMonitor.Usage misses work done in short bursts: it reads lower than this process alone uses. '+ Bursts[w].Line);
      SmallestAbove:= Min(SmallestAbove, Bursts[w].Usage - Bursts[w].SysTimes);
    end;
  Assert.IsTrue(SmallestAbove <= MAX_ABOVE_SYS,
    'TCpuMonitor.Usage reads more than '+ IntToStr(MAX_ABOVE_SYS)+ ' points above GetSystemTimes in every burst window. '+ Bursts[1].Line);

  Assert.IsTrue(Full.OwnCycles > 50, 'Precondition: with every worker spinning, this process must use more than half of all processor time. '+ Full.Line);
  Assert.IsTrue(Full.Usage >= MIN_FULL_LOAD,
    'With every processor spinning TCpuMonitor.Usage must read '+ IntToStr(MIN_FULL_LOAD)+ ' or more. '+ Full.Line);
end;


procedure TTestPowerSettingsIni.Setup;
begin
  FRunFolder:= NewRunFolder(RunPrefix);
  FIniPath:= FRunFolder + 'PowerSettings.ini';
end;


procedure TTestPowerSettingsIni.TearDown;
begin
  DeleteRunFolder(FRunFolder, RunPrefix);
  FRunFolder:= '';
end;


{ Values that differ from the defaults (TRUE, FALSE, 80), so a load that does nothing is caught. }
procedure TTestPowerSettingsIni.setNonDefaults(Settings: TPowerSettings);
begin
  Settings.CheckBatteries   := FALSE;
  Settings.NotifyPowerChange:= TRUE;
  Settings.HighCpuThreshold := 50;
end;


procedure TTestPowerSettingsIni.SaveLoad_RoundTrip_KeepsUserValues;
begin
  VAR Saved:= TPowerSettings.Create;
  TRY
    setNonDefaults(Saved);
    VAR Ini:= TIniFileEx.Create(TestSection, FIniPath);
    TRY
      Saved.SaveToIni(Ini);
    FINALLY
      FreeAndNil(Ini);
    END;
  FINALLY
    FreeAndNil(Saved);
  END;

  VAR Loaded:= TPowerSettings.Create;   { Starts with the defaults TRUE, FALSE, 80 }
  TRY
    VAR Ini:= TIniFileEx.Create(TestSection, FIniPath);
    TRY
      Loaded.LoadFromIni(Ini);
    FINALLY
      FreeAndNil(Ini);
    END;
    Assert.IsFalse(Loaded.CheckBatteries,    'CheckBatteries not read back');
    Assert.IsTrue (Loaded.NotifyPowerChange, 'NotifyPowerChange not read back');
    Assert.AreEqual(50, Loaded.HighCpuThreshold, 'HighCpuThreshold not read back');
  FINALLY
    FreeAndNil(Loaded);
  END;
end;


procedure TTestPowerSettingsIni.Load_MissingKeys_GivesDefaults;
begin
  Assert.IsFalse(FileExists(FIniPath), 'The test INI must not exist yet');

  VAR Settings:= TPowerSettings.Create;
  TRY
    setNonDefaults(Settings);
    VAR Ini:= TIniFileEx.Create(TestSection, FIniPath);
    TRY
      Settings.LoadFromIni(Ini);
    FINALLY
      FreeAndNil(Ini);
    END;
    Assert.IsTrue (Settings.CheckBatteries,    'Missing key must give the default TRUE');
    Assert.IsFalse(Settings.NotifyPowerChange, 'Missing key must give the default FALSE');
    Assert.AreEqual(80, Settings.HighCpuThreshold, 'Missing key must give the default 80');
  FINALLY
    FreeAndNil(Settings);
  END;
end;


{ BioniX and other programs depend on these key names: a rename would lose every user's settings. }
procedure TTestPowerSettingsIni.Save_WritesDocumentedKeyNames;
begin
  VAR Settings:= TPowerSettings.Create;
  TRY
    setNonDefaults(Settings);
    VAR Ini:= TIniFileEx.Create(TestSection, FIniPath);
    TRY
      Settings.SaveToIni(Ini);
    FINALLY
      FreeAndNil(Ini);
    END;
  FINALLY
    FreeAndNil(Settings);
  END;

  VAR Raw:= TMemIniFile.Create(FIniPath);
  TRY
    Assert.AreEqual(50, Raw.ReadInteger(TestSection, 'PowerSettings.HighCpuThreshold', -1));
    Assert.IsFalse(Raw.ReadBool(TestSection, 'PowerSettings.CheckBatteries', TRUE));
    Assert.IsTrue (Raw.ReadBool(TestSection, 'PowerSettings.NotifyPowerChange', FALSE));
  FINALLY
    FreeAndNil(Raw);
  END;
end;


{ The INI is user-editable. The GUI spin box allows 2..101 (FormPower.dfm); 101 disables the CPU check.
  A threshold of 0 would make CpuIsBusy TRUE for ever, so the wallpaper would never change. }
procedure TTestPowerSettingsIni.Load_ThresholdOutOfRange_IsClamped;

  function loadThreshold(Value: Integer): Integer;
  begin
    VAR Raw:= TMemIniFile.Create(FIniPath);
    TRY
      Raw.WriteInteger(TestSection, 'PowerSettings.HighCpuThreshold', Value);
      Raw.UpdateFile;
    FINALLY
      FreeAndNil(Raw);
    END;

    VAR Settings:= TPowerSettings.Create;
    TRY
      VAR Ini:= TIniFileEx.Create(TestSection, FIniPath);
      TRY
        Settings.LoadFromIni(Ini);
      FINALLY
        FreeAndNil(Ini);
      END;
      Result:= Settings.HighCpuThreshold;
    FINALLY
      FreeAndNil(Settings);
    END;
  end;

begin
  Assert.AreEqual(2,   loadThreshold(0),    'Below the GUI minimum must clamp to 2');
  Assert.AreEqual(101, loadThreshold(500),  'Above the GUI maximum must clamp to 101');
  Assert.AreEqual(101, loadThreshold(101),  '101 (check disabled) must stay 101');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestPowerSettingsIni);
  TDUnitX.RegisterTestFixture(TTestCpuMonitor);

end.
