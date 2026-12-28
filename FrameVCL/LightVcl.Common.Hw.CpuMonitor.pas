UNIT LightVcl.Common.Hw.CpuMonitor;

{-------------------------------------------------------------------------------------------------------------
  CPU usage monitor and power-aware wallpaper change gating.

  TCpuMonitor:
    Lightweight record that measures the CPU usage of the whole system (0..100).
    How: the CPU cycles that the idle threads used since the last call (QueryIdleProcessorCycleTime), divided by the
    ticks of the processor's time-stamp counter in the same time, for all processors. What is not idle is busy.
    Both numbers count the same clock; the reasoning is in the header of LightCore.Hw.CpuUsageProcess.pas.
    On a system with more than 64 processors it measures the processor group of the calling thread
    (https://learn.microsoft.com/en-us/windows/win32/api/realtimeapiset/nf-realtimeapiset-queryidleprocessorcycletime).
    [UNVERIFIED] on Windows on ARM, where an x86/x64 program runs emulated.

    Why not GetSystemTimes:
      It has the fault that GetProcessTimes has on Windows 11 (header of LightCore.Hw.CpuUsageProcess.pas): it misses,
      in lumps, work done in short bursts. Measured on Windows 11 with 12 processors, a load of 2 ms bursts that
      used 12.8% of all processor time, three windows of 2 seconds: GetSystemTimes read 8.3%, 15.4% and 16.9%
      for the whole system, the idle cycles 15.8%, 15.9% and 15.4%.
      The test Usage_ShortBursts_AreNotMissed (UnitTesting\Test.LightVcl.Common.Hw.CpuMonitor.pas) repeats the measurement.

  TPowerSettings:
    Class that owns a TCpuMonitor + TTimer. 
    Automatically samples CPU every 2 seconds.
    CpuIsBusy returns TRUE when the system is too busy (or on battery).
    LoadFromIni/SaveToIni persist the three user settings (keys 'PowerSettings.*'). The owner calls them; the class never does.

    Requirements: Windows Vista+ (QueryIdleProcessorCycleTime).
    
  See also:
    https://github.com/habanada/NativeStack
--------------------------------------------------------------------------------------------------------------}

INTERFACE

USES
  System.Classes, Vcl.ExtCtrls, LightCore.INIFile;

CONST
  CPU_HISTORY_SIZE = 10;     { Rolling window size for Average. At 2-second intervals this gives a 20-second window. }

TYPE
  { The shape of QueryIdleProcessorCycleTime (Winapi.Windows). Returns FALSE when the query failed. }
  TIdleCycleQuery = reference to function(VAR BufferLength: Cardinal; VAR ProcessorIdleCycleTime: UInt64): Boolean;

  TCpuMonitor = record
  private
    FPrevIdle: UInt64;       { CPU cycles of the idle threads of all processors, at the last call }
    FPrevStamp: UInt64;      { The processor's time-stamp counter at the last call. 0 = no call yet }
    FQueryIdle: TIdleCycleQuery;  { NIL = ask Windows. A unit test puts a failing query here, because Windows never fails it on demand. A managed type, so a record declared as a local variable starts with NIL here too }
    FHistory: array[0..CPU_HISTORY_SIZE-1] of Integer;
    FCount: Integer;         { Number of samples collected so far (0..CPU_HISTORY_SIZE) }
    FIndex: Integer;         { Next write position in ring buffer }
    function queryIdle(VAR BufferLength: Cardinal; VAR ProcessorIdleCycleTime: UInt64): Boolean;
  public
    function Usage: Integer;     { Collect a sample and return current CPU usage (0..100). Returns -1 on API error. }
    function Average: Integer;   { Rolling average of last CPU_HISTORY_SIZE samples (0..100). Returns 0 if no data. }
  end;


  TPowerSettings = class
  private
    FTimer: TTimer;
    FCpuMon: TCpuMonitor;
    procedure OnTimer(Sender: TObject);
  public
    CheckBatteries   : Boolean;  { Prevent wallpaper changes when on battery }
    NotifyPowerChange: Boolean;  { Show power change notifications }
    HighCpuThreshold : Integer;  { Maximum CPU usage threshold (percentage). Wallpaper changes blocked above this. }
    LastCpuUsage     : Integer;  { Updated automatically every 2 seconds by the internal timer }

    constructor Create;
    destructor Destroy; override;
    procedure Reset;
    procedure LoadFromIni(IniFile: TIniFileEx);  { A missing key gives the default of Reset. Does not touch LastCpuUsage. }
    procedure SaveToIni  (IniFile: TIniFileEx);
    function CpuIsBusy: Boolean; { Returns TRUE when CPU >= HighCpuThreshold or on battery. Meaning: wallpaper change should be skipped. }
    function BusyReason: string; { Why CpuIsBusy is TRUE, in words for the user. '' when it is FALSE. }
  end;


IMPLEMENTATION

USES
  System.SysUtils, System.Math, Winapi.Windows, LightCore.Hw.CpuUsageProcess, LightVcl.Common.Hw.PowerUtils;


{-------------------------------------------------------------------------------------------------------------
   TCpuMonitor
--------------------------------------------------------------------------------------------------------------}

function TCpuMonitor.queryIdle(VAR BufferLength: Cardinal; VAR ProcessorIdleCycleTime: UInt64): Boolean;
begin
  if Assigned(FQueryIdle)
  then Result:= FQueryIdle(BufferLength, ProcessorIdleCycleTime)
  else Result:= QueryIdleProcessorCycleTime(BufferLength, ProcessorIdleCycleTime);
end;


function TCpuMonitor.Usage: Integer;
var
  IdleOfProcessor: array[0..63] of UInt64;   { One entry per processor. A processor group holds at most 64 processors }
  Len: Cardinal;
  i: Integer;
  Idle, Stamp: UInt64;
  IdleDelta, StampDelta: Double;
begin
  FillChar(IdleOfProcessor, SizeOf(IdleOfProcessor), 0);   { Windows fills one entry per processor; the others must stay 0, because all of them are summed }
  Len:= SizeOf(IdleOfProcessor);
  if NOT queryIdle(Len, IdleOfProcessor[0])
  then EXIT(-1);
  Stamp:= ReadTimeStampCounter;

  Idle:= 0;
  for i:= Low(IdleOfProcessor) to High(IdleOfProcessor) do
    Idle:= Idle + IdleOfProcessor[i];

  { First call: store baseline, return 0.
    The same when a counter ran backwards (a time-stamp counter that differs between processors): the unsigned
    subtractions below would wrap, so a new interval starts. }
  if (FPrevStamp = 0) OR (Stamp <= FPrevStamp) OR (Idle < FPrevIdle) then
    begin
      FPrevIdle := Idle;
      FPrevStamp:= Stamp;
      EXIT(0);
    end;

  IdleDelta := Idle  - FPrevIdle;
  StampDelta:= Stamp - FPrevStamp;
  FPrevIdle := Idle;
  FPrevStamp:= Stamp;

  { CPU% = 100 - idle%. Every processor could have used StampDelta cycles in this interval. }
  Result:= Round(100 * (1 - IdleDelta / (StampDelta * CPUCount)));

  if Result < 0   then Result:= 0;
  if Result > 100  then Result:= 100;

  { Store in ring buffer for Average }
  FHistory[FIndex]:= Result;
  FIndex:= (FIndex + 1) mod CPU_HISTORY_SIZE;
  if FCount < CPU_HISTORY_SIZE
  then Inc(FCount);
end;


function TCpuMonitor.Average: Integer;
var
  i, Sum: Integer;
begin
  if FCount = 0
  then EXIT(0);

  Sum:= 0;
  for i:= 0 to FCount - 1 do
    Sum:= Sum + FHistory[i];

  Result:= Sum div FCount;
end;



{-------------------------------------------------------------------------------------------------------------
   TPowerSettings
--------------------------------------------------------------------------------------------------------------}

constructor TPowerSettings.Create;
begin
  inherited Create;
  Reset;

  FTimer:= TTimer.Create(NIL);
  FTimer.Interval:= 2000;  { Sample CPU every 2 seconds }
  FTimer.OnTimer:= OnTimer;
  FTimer.Enabled:= TRUE;
end;


destructor TPowerSettings.Destroy;
begin
  FreeAndNil(FTimer);
  inherited Destroy;
end;


procedure TPowerSettings.Reset;
begin
  CheckBatteries   := TRUE;
  NotifyPowerChange:= FALSE;
  HighCpuThreshold := 80;
  LastCpuUsage     := 0;
end;


{ The keys go into the section the caller gave to IniFile's constructor.
  HighCpuThreshold is clamped to the range of the spin box in FormPower.dfm (2..101; 101 disables the check):
  the INI is user-editable, and a threshold of 0 would make CpuIsBusy TRUE for ever. }
procedure TPowerSettings.LoadFromIni(IniFile: TIniFileEx);
begin
  Assert(IniFile <> NIL, 'TPowerSettings.LoadFromIni: IniFile is nil');
  CheckBatteries   := IniFile.Read('PowerSettings.CheckBatteries',    TRUE);
  NotifyPowerChange:= IniFile.Read('PowerSettings.NotifyPowerChange', FALSE);
  HighCpuThreshold := EnsureRange(IniFile.Read('PowerSettings.HighCpuThreshold', 80), 2, 101);
end;


procedure TPowerSettings.SaveToIni(IniFile: TIniFileEx);
begin
  Assert(IniFile <> NIL, 'TPowerSettings.SaveToIni: IniFile is nil');
  IniFile.Write('PowerSettings.CheckBatteries',    CheckBatteries);
  IniFile.Write('PowerSettings.NotifyPowerChange', NotifyPowerChange);
  IniFile.Write('PowerSettings.HighCpuThreshold',  HighCpuThreshold);
end;


procedure TPowerSettings.OnTimer(Sender: TObject);
var CpuUsage: Integer;
begin
  CpuUsage:= FCpuMon.Usage;
  if CpuUsage >= 0
  then LastCpuUsage:= CpuUsage;
end;


{ Returns TRUE when it is NOT appropriate to change wallpaper:
    - CPU usage is at or above the configured HighCpuThreshold threshold
    - Computer is running on batteries (when battery check is enabled) }
function TPowerSettings.CpuIsBusy: Boolean;
begin
  Result:= BusyReason <> '';
end;


function TPowerSettings.BusyReason: string;
begin
  if LastCpuUsage >= HighCpuThreshold
  then EXIT('The processor is busy: its load is '+ IntToStr(LastCpuUsage)+ '%, and the power settings allow a wallpaper change only below '+ IntToStr(HighCpuThreshold)+ '%.');

  if CheckBatteries AND (PowerStatus <= pwTypeBat)
  then EXIT('The computer runs on battery, and the power settings allow no wallpaper change on battery.');

  Result:= '';
end;


END.
