UNIT LightCore.LogRam;

{=============================================================================================================
   2026.11.25
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------

   A simple but effective log (non-visual).
   Its data can be displayed by observers (such as TLogViewer in LightVcl.Common.LogViewer.pas or LightFmx.Common.LogViewer.pas), but it can also work alone without being connected to an observer.
   Several observers can show the same log: TAppData (VCL) attaches the hidden log window to AppData.RamLog, and a TLogViewer on the main form can attach to it too.
   It can easily hold up to 1 million entries. Being a good citizen, when it reaches this number it saves existing data to disk (OverflowFile, one file per log) and then clears it from RAM.
   Two options, both off by default, for a program that runs for months (a server):
     RingSize        keeps only the newest N lines in RAM, dropping the oldest a chunk at a time (no overflow file).
     CreateDailyFile also writes every line to a text file per day (LightCore.LogFile.pas).

   Verbosity:
     Supports several verbosity levels (verbose, info, warnings, errors, etc)

   Thread Safety:
     The MultiThreaded parameter in Create determines whether the underlying Lines storage is thread-safe.
     When MultiThreaded=TRUE:
       - Individual Add/Clear/Count operations are thread-safe (via TLogLinesMultiThreaded MREWS lock)
       - Observer registration/access is serialized via FObserverLock
       - Auto-save (overflow + periodic) is serialized via FAutoSaveLock to prevent concurrent writes to the same file (which would fail with sharing violations)
       - Observer notifications are synchronized to the main thread via TThread.Queue
       - GetAsText holds the read lock for the entire walk via Lines.ForEachLocked

     Observer lifetime contract: see the comment above the ILogObserver declaration.

   Tester:
     LightSaber\Demo\VCL\Demo LightLog\
     LightSaber\Demo\FMX\Demo LightLog\
=============================================================================================================}

INTERFACE

USES
   System.SysUtils, System.DateUtils, System.Classes, System.SyncObjs,
   LightCore.LogLinesAbstract, LightCore.LogLinesS, LightCore.LogLinesM, LightCore.LogTypes, LightCore.StreamBuff, LightCore.LogFile;

TYPE
  { Observer lifetime contract (CRITICAL):
      ILogObserver is typically implemented by a TComponent descendant (e.g., TLogViewer).
      TComponent's _AddRef/_Release return -1 — interface references do NOT keep the observer alive.
      The observer MUST:
        1. Call UnregisterLogObserver(Self) before its destructor returns (the overload with a parameter: the parameterless one would also detach the other observers of the log), AND
        2. Set a guard flag (e.g., FFormDestroying) and check it in Populate/PopUpWindow so any TThread.Queue closures already posted bail out instead of touching a freed object.
      See FFormDestroying in LightFmx.Common.LogViewer / LightVcl.Common.LogViewer.

    Populate cache-replacement contract (CRITICAL for the overflow-save path and the ring drop):
      Populate is called from CheckAndSaveToDisk (freeAfterRefresh) RIGHT BEFORE the snapshot or the dropped lines are freed.
      The overflow path correctness depends on Populate REPLACING any cached PLogLine pointers (e.g., the FVisibleLines slice in TLogViewer) with fresh pointers from the live FRamLog.Lines, SYNCHRONOUSLY before it returns.
      If an implementation defers cache rebuild to a later message-loop tick or to an async paint event, the snapshot will be disposed while the viewer is still holding pointers into it — use-after-free.
      The reference implementation, TLogViewer.Populate in LightFmx.Common.LogViewer, does this synchronously through setUpRows (SetLength(FVisibleLines, ...) + GetFilteredSlice), which is the pattern any new viewer implementation should follow. }
  ILogObserver = interface
    ['{A1B2C3D4-E5F6-4321-8765-9876543210AB}']
    procedure Populate;
    procedure PopUpWindow;
  end;

  { A copy of the observer list, oldest first, taken under FObserverLock (see TRamLog.GetObservers).
    A copy and not the field itself: a closure queued to the main thread walks it after Register/Unregister may have changed the field, and possibly after TRamLog is gone. }
  TLogObservers = array of ILogObserver;

  { Coalescing flag for cross-thread observer notifications.

    Why this exists:
      A worker thread emitting thousands of log messages would otherwise post one TThread.Queue closure per message, flooding the main-thread queue and forcing the visual log to repaint N times.
      The flag lets the first emitter post a single repaint while subsequent emitters silently skip (the pending repaint will pick up their entries when it eventually runs).

    Why it lives on the heap behind an interface (not as a TRamLog field):
      The queued closure must NOT capture Self.
      TRamLog may be destroyed while a queued closure is still in the main-thread queue, so the closure relies only on captured locals.
      If the flag were a Self field, resetting it from the closure would be use-after-free.
      An interface gives the closure its own refcount on the flag's storage, independent of TRamLog's lifetime. }
  INotifyCoalesceFlag = interface
    ['{B2C3D4E5-F6A7-4321-8765-9876543210CD}']
    function  TryAcquire: Boolean;   { Atomic 0->1 transition. TRUE = caller won and must queue the repaint; FALSE = a repaint is already pending, skip. }
    procedure Release;               { Atomic reset to 0. Called from inside the queued closure on the main thread, BEFORE Populate, so emissions during paint can re-queue. }
  end;

  TRamLog = class(TObject)
   private
     FLines        : TAbstractLogLines;  // Backing storage exposed via the read-only Lines property below. Allocated in Create; freed in Destroy.
     FLogObservers : TLogObservers;      // GUI elements that observe this log, oldest first. Never holds the same observer twice.
     FObserverLock : TCriticalSection;   // Serializes FLogObservers register/unregister/read in MT mode
     FAutoSaveLock : TCriticalSection;   // Serializes overflow+periodic disk saves (prevents file sharing violations)
     FLastSaveTime : TDateTime;
     FSaveInterval : Integer;            // Interval in seconds between periodic disk saves. Default 60s. Tunable via SaveInterval property.
     FMaxEntries   : Integer;            // Maximum number of entries before overflow-save+clear. Default 1_000_000. Tunable via MaxEntries property.
     FNotifyFlag   : INotifyCoalesceFlag; // Coalesces background-thread observer notifications. See INotifyCoalesceFlag for full rationale. Written only by the constructor; read concurrently by every Add path.
     FOverflowCount: Integer;            // Overflow saves done by this log so far. Changed only under FAutoSaveLock.
     FRingSize     : Integer;            // 0 = off. See the RingSize property.
     FDailyFile    : TLogDailyFile;      // NIL = off. See CreateDailyFile.
     class var
       FLogsCreated: Integer;            // TRamLog objects created so far in this process. Gives each log its default OverflowName. Changed only through TInterlocked.
     const
       StreamSign         = 'TRamLog';   { Header signature for binary save/load. Unit-private — accessed by SaveSnapshotToFile in the same unit. }
     procedure setMaxEntries  (Value: Integer);
     procedure setSaveInterval(Value: Integer);
     procedure setRingSize    (Value: Integer);
     procedure addLine(CONST Msg: string; Level: TLogVerbLvl; Bold, Show: Boolean);
   protected
     function prepareString(CONST Msg: string): string;
     procedure CheckAndSaveToDisk;
     procedure tryRingDrop;         { Helper for CheckAndSaveToDisk; assumes FAutoSaveLock is held. }
     procedure tryOverflowSave;     { Helper for CheckAndSaveToDisk; assumes FAutoSaveLock is held. }
     procedure tryPeriodicSave;     { Helper for CheckAndSaveToDisk; assumes FAutoSaveLock is held. }
     procedure freeAfterRefresh(VAR Removed: TAbstractLogLines);   { Frees lines that left the log, after every observer refreshed }
     function GetObserver: ILogObserver;    { Thread-safe read of the NEWEST observer (the one PopUpWindow shows). NIL if none. }
     function GetObservers: TLogObservers;  { Thread-safe copy of every observer, oldest first. Empty if none. }
   public
     const
       DefaultMaxEntries  = 1000000;     // Default value for FMaxEntries — used in constructor and exposed for callers that want to compare/restore.
       DefaultSaveInterval= 60;          // Default value for FSaveInterval (seconds).
     var
       ShowOnError: Boolean; // Automatically show the visual log form when warnings/errors are added to the log. This way the user is informed about the problems.
       OnNoViewer: TThreadMethod; // Called instead of PopUpWindow when a warning/error must show a window, but no observer is registered. The handler can create the window. It runs in the thread that logged the message, so it must switch to the main thread by itself.
       PeriodicSave: Boolean; // TRUE = every SaveInterval seconds the log is saved to AppDataFolder\PeriodicLogSave.logbin. FALSE by default: that file belongs to the application log, so only TAppDataCore sets it (for AppDataCore.RamLog). A second log saving there would overwrite the application log's save.
       OverflowName: string;  // File name (no folder, no extension) of this log's overflow save, in AppDataFolder. Default 'LargeLogSave_<N>', N = the creation number of this log in the process; TAppDataCore sets 'LargeLogSave' for AppDataCore.RamLog. Every log needs its own name, or one log's overflow save overwrites another's.
     constructor Create(aShowOnError: Boolean; Observer: ILogObserver; MultiThreaded: Boolean= FALSE);
     destructor Destroy;  override;
     procedure Clear;

     function Count(Filtered: Boolean; Filter: TLogVerbLvl): Integer;

     procedure AddBold    (CONST Msg: string);
     procedure AddMsg     (CONST Msg: string; Bold: Boolean = FALSE);
     procedure AddMsgInt  (CONST Msg: string; i: Integer; Bold: Boolean = FALSE);
     procedure AddEmptyRow;

     procedure AddDebug   (CONST Msg: string; Bold: Boolean = FALSE);
     procedure AddVerb    (CONST Msg: string; Bold: Boolean = FALSE);
     procedure AddHint    (CONST Msg: string; Bold: Boolean = FALSE);
     procedure AddInfo    (CONST Msg: string; Bold: Boolean = FALSE);     { Default level }
     procedure AddImpo    (CONST Msg: string; Bold: Boolean = FALSE);
     { PopUp = laNever: the log window does not pop up, whatever ShowOnError says.
       For a caller that shows its own message box about the same failure: the user gets one window, not two. }
     procedure AddWarn    (CONST Msg: string; Bold: Boolean = FALSE; PopUp: TLogAutoPop= laAuto);
     procedure AddError   (CONST Msg: string; Bold: Boolean = FALSE; PopUp: TLogAutoPop= laAuto);
     {}
     function  GetAsText: string;
     procedure SaveAsText  (CONST FullPath: string);
     {}
     function  LoadFromStream(Stream: TLightStream): Boolean;
     procedure SaveToStream  (Stream: TLightStream);

     procedure SaveToFile  (CONST FullPath: string);
     function  LoadFromFile(CONST FullPath: string): Boolean;
     function  OverflowFile(Part: Integer): string;   { Full path of this log's overflow save number Part (1 = the first). }

    // OBSERVER
    procedure RegisterLogObserver  (Observer: ILogObserver);
    procedure UnregisterLogObserver(Observer: ILogObserver); overload;   { Detaches this observer only. The one a viewer calls for itself. }
    procedure UnregisterLogObserver; overload;                           { Detaches EVERY observer, e.g. to stop all repaints during a burst of Add calls. }
    procedure NotifyLogObserver;
    procedure NotifyLogObserverAndShow;

    procedure PopUpWindow;

    { Read-only access to the underlying line storage.
      It is read-only because replacing the storage from outside would leak the previous instance and break the thread-safety guarantees set up in Create.
      Callers may freely call Lines.Count / Lines[i] / Lines.GetFilteredSlice / etc., but they cannot replace the storage object — use Clear or LoadFromFile for that. }
    property Lines: TAbstractLogLines read FLines;

    { Tunable thresholds — sane defaults set in the constructor; override at any time.
      MaxEntries  : maximum number of in-RAM entries before the next AddXxx triggers an overflow save (to OverflowFile) and clears RAM.
                    Lower this on memory-constrained devices; raise it if you want to keep more history in RAM for GetAsText/SaveAsText operations.
      SaveInterval: seconds between periodic crash-recovery saves to PeriodicLogSave.logbin. Only a log with PeriodicSave = TRUE saves.
                    Lower for tighter durability; raise to reduce disk traffic.
      Setters Assert a positive value — zero or negative would trigger the corresponding save-and-clear on every Add, which is almost certainly a caller mistake. }
    property MaxEntries  : Integer read FMaxEntries   write setMaxEntries;
    property SaveInterval: Integer read FSaveInterval write setSaveInterval;

    { RING (off by default)
      0 = off: the log grows up to MaxEntries, then saves itself to an overflow file and empties itself.
      N > 0 = the log keeps about the newest N lines: when an Add takes it past N, the oldest lines are dropped, a chunk of N div 10 at a time, so the count stays between N - N div 10 and N.
              No overflow file is written while the ring is on. Keep N below MaxEntries.
      The dropped lines are disposed only after every observer refreshed (see freeAfterRefresh), so a view that caches PLogLine pointers stays safe.
      A drop bumps Lines.ResetCount and Lines.DroppedCount. A new value applies at the next Add. }
    property RingSize: Integer read FRingSize write setRingSize;

    { DAILY TEXT FILE (off by default)
      CreateDailyFile makes every line of this log also go to a text file, one file per day, in Folder, named Prefix + yyyy-mm-dd + '.log'.
      The Add* routines only put the line into a buffer; the owner must call DailyFile.Flush from a timer every TLogDailyFile.FlushSeconds seconds. The destructor writes the rest.
      A failed write adds one warning line to this log. Details and limits: LightCore.LogFile.pas.
      Call it once, from the main thread, before other threads add lines. }
    function CreateDailyFile(CONST Folder, Prefix: string): TLogDailyFile;
    property DailyFile: TLogDailyFile read FDailyFile;   { NIL until CreateDailyFile }
  end;


IMPLEMENTATION

USES
  {$IFDEF MSWINDOWS} Winapi.Windows, {$ENDIF}
  LightCore, LightCore.TextFile, LightCore.AppData, LightCore.StrBuilder;

CONST
  CurrentVersion = 5;

  { Hard ceiling on a single stored message, in UTF-16 chars.
    The binary READER (RLogLine.ReadFromStream_v5 in LightCore.LogLinesAbstract) rejects any message whose UTF-8 length exceeds MaxLogMsgBytes = 16 MB, but WriteString is unbounded — a longer message would produce a .logbin that can never be loaded back (every LoadFromFile raises 'String too large'), silently poisoning the crash-recovery files.
    Worst-case UTF-16 -> UTF-8 expansion is 3 bytes per code unit, so 4M chars <= 12 MB — comfortably under the reader's 16 MB ceiling. }
  MaxLogMsgChars = 4*1024*1024;


{ Trace channel for save-path failures.
  Cannot use AppDataCore.LogError here -- that recurses through TRamLog.AddXxx, potentially re-entering CheckAndSaveToDisk and causing infinite recursion if disk I/O is failing.

  Platform routing:
    Windows: OutputDebugString — visible in DebugView/IDE Event Log.
    POSIX  : Writeln(ErrOutput) — goes to stderr, visible in Console.app (macOS), logcat for stdout/stderr-bridged Android, or the terminal on desktop Linux.
             Wrapped in try..except because ErrOutput may be unavailable in a GUI app with no console attached; we prefer silent loss of the trace over crashing the save path. }
procedure TraceSaveError(const Msg: string);
begin
  {$IFDEF MSWINDOWS}
  OutputDebugString(PChar('TRamLog: ' + Msg));
  {$ELSE}
  try
    Writeln(ErrOutput, 'TRamLog: ', Msg);
  except
    { No console / closed handle / etc. — swallow; this is best-effort diagnostics. }
  end;
  {$ENDIF}
end;


type
  { Concrete INotifyCoalesceFlag.

    State machine:
      0 (idle)   -> TryAcquire by any thread -> 1 (queued).  Winner posts a closure.
      1 (queued) -> TryAcquire by anybody    -> stays 1.     Loser skips; the already-
                                                             queued closure represents them.
      1 (queued) -> Release from closure     -> 0 (idle).    Done before Populate.

    Why a lock-free CAS instead of a TCriticalSection:
      The hot path is "every background-thread Add".
      A critical section would serialize all emitters on every call; CAS is a single LOCK CMPXCHG and lets all emitters proceed in parallel — only the (rare) winner does extra work.

    Why TInterlocked (not direct AtomicCmpExchange):
      Project style — TInterlocked is the documented public API.
      The intrinsic call compiles to the same instruction.

    Lifetime:
      Held by both TRamLog (via FNotifyFlag) and any in-flight closure (via captured LFlag local).
      When TRamLog is destroyed before the closure runs, the field is auto-released and the closure's local keeps the object alive until it finishes. }
  TNotifyCoalesceFlag = class(TInterfacedObject, INotifyCoalesceFlag)
  private
    FState: Integer;   { 0 = idle, 1 = repaint queued or running. Manipulated only via TInterlocked. }
  public
    function  TryAcquire: Boolean;
    procedure Release;
  end;

{ Atomic 0->1.
  CompareExchange returns the OLD value of FState; old=0 means we won the race and must queue.
  Old=1 means another thread already queued — skip. }
function TNotifyCoalesceFlag.TryAcquire: Boolean;
begin
  Result:= TInterlocked.CompareExchange(FState, 1, 0) = 0;
end;

{ Atomic 1->0 (or 0->0; idempotent). }
procedure TNotifyCoalesceFlag.Release;
begin
  TInterlocked.Exchange(FState, 0);
end;


{ Calls Populate on Observers[From] .. Observers[High].
  Each call runs in the FINALLY of the one before it, so every observer is refreshed even when an earlier Populate raises; the exception still reaches the caller.
  The overflow path depends on this: it frees the snapshot right after, and an observer skipped here would keep PLogLine pointers into freed memory.
  A plain routine, not a TRamLog method: queued closures call it after TRamLog may be gone. }
procedure PopulateEach(CONST Observers: TLogObservers; From: Integer);
begin
  if From > High(Observers) then EXIT;
  TRY
    Observers[From].Populate;
  FINALLY
    PopulateEach(Observers, From + 1);
  END;
end;


{ Saves a snapshot list (typically from SnapshotAndClear) to disk.
  Used by the overflow path so we save the snapshot — not the live list — and avoid the data-loss window between SaveToFile and a subsequent Clear.
  The snapshot is owned by the caller; this routine only reads from it. }
procedure SaveSnapshotToFile(Snapshot: TAbstractLogLines; const FullPath: string); forward;


{-------------------------------------------------------------------------------------------------------------
   CONSTRUCTOR / DESTRUCTOR

   Parameters:
     aShowOnError  - When TRUE, automatically shows the window of the newest observer (if one is registered) when warnings/errors are logged
     Observer      - Optional GUI observer (like TLogViewer) that displays log entries. Can be NIL. More can be added later with RegisterLogObserver.
     MultiThreaded - When TRUE, uses TLogLinesMultiThreaded with MREWS locking for thread-safe operations.
                     When FALSE (default), uses TLogLinesSingleThreaded without locking overhead.
-------------------------------------------------------------------------------------------------------------}
constructor TRamLog.Create(aShowOnError: Boolean; Observer: ILogObserver; MultiThreaded: Boolean= FALSE);
begin
  inherited Create;

  ShowOnError:= aShowOnError;
  FSaveInterval:= DefaultSaveInterval;
  FMaxEntries  := DefaultMaxEntries;
  FLastSaveTime:= Now;
  OverflowName := 'LargeLogSave_' + IntToStr(TInterlocked.Increment(FLogsCreated));

  FObserverLock:=TCriticalSection.Create;
  FAutoSaveLock:= TCriticalSection.Create;
  FNotifyFlag  := TNotifyCoalesceFlag.Create;   { Never reassigned. Auto-released in Destroy via interface refcount. }

  if MultiThreaded
  then FLines:= TLogLinesMultiThreaded.Create
  else FLines:= TLogLinesSingleThreaded.Create;

  if Observer <> NIL
  then RegisterLogObserver(Observer);
end;


destructor TRamLog.Destroy;
begin
  { The daily file goes first: its last flush must not report an error into a log that is half gone }
  if Assigned(FDailyFile) then
    begin
      FDailyFile.OnWriteError:= NIL;
      FreeAndNil(FDailyFile);   { Writes the rest of the buffer }
    end;

  { Already-queued TThread.Queue closures captured the interface locally (see NotifyLogObserver/PopUpWindow) and will still fire — they rely on the observer's own lifetime guard (e.g., FFormDestroying in TLogViewer).
    See "Observer lifetime contract" above the ILogObserver declaration. }
  if Assigned(FObserverLock) then
    begin
      FObserverLock.Enter;
      try
        FLogObservers:= NIL;
      finally
        FObserverLock.Leave;
      end;
    end;

  FreeAndNil(FLines);
  FreeAndNil(FObserverLock);
  FreeAndNil(FAutoSaveLock);
  inherited;
end;


procedure TRamLog.Clear;
begin
  Lines.Clear;
  NotifyLogObserver;
end;




{-------------------------------------------------------------------------------------------------------------
   STUFF
-------------------------------------------------------------------------------------------------------------}

{ Filtered=True: Returns count of lines meeting the verbosity threshold.
  Uses Lines.CountFiltered which is thread-safe (holds lock during iteration). }
function TRamLog.Count(Filtered: Boolean; Filter: TLogVerbLvl): Integer;
begin
  if Filtered
  then Result:= Lines.CountFiltered(Filter)
  else Result:= Lines.Count;
end;


{ No lock taken: a stale read by CheckAndSaveToDisk on the next Add is harmless (worst case: one extra or skipped save under FAutoSaveLock serialization). }
procedure TRamLog.setMaxEntries(Value: Integer);
begin
  Assert(Value > 0, 'TRamLog.MaxEntries must be > 0. A non-positive value would trigger an overflow save on every Add.');
  FMaxEntries:= Value;
end;

procedure TRamLog.setSaveInterval(Value: Integer);
begin
  Assert(Value > 0, 'TRamLog.SaveInterval must be > 0 (seconds). A non-positive value would trigger a periodic save on every Add.');
  FSaveInterval:= Value;
end;

{ No lock taken, like setMaxEntries: the next Add reads the new value. }
procedure TRamLog.setRingSize(Value: Integer);
begin
  Assert(Value >= 0, 'TRamLog.RingSize must be >= 0 (0 = off).');
  FRingSize:= Value;
end;


function TRamLog.CreateDailyFile(CONST Folder, Prefix: string): TLogDailyFile;
begin
  Assert(FDailyFile = NIL, 'TRamLog.CreateDailyFile: called twice');
  FDailyFile:= TLogDailyFile.Create(Folder, Prefix);
  FDailyFile.OnWriteError:= procedure(CONST Msg: string)
                            begin
                              AddWarn(Msg);
                            end;
  Result:= FDailyFile;
end;


{-------------------------------------------------------------------------------------------------------------
   OBSERVER METHODS

   Several observers can watch one log (the hidden log window of TAppData plus a TLogViewer on the main form, for example).
     - Populate goes to EVERY observer, so each viewer shows the current lines.
     - PopUpWindow goes to the NEWEST observer only: one window popping up is enough to inform the user.
       The newest one is the viewer the program attached last, typically a viewer on the main form, attached after TAppData attached its hidden log window.
       When the newest one unregisters, the one before it gets the pop-ups again.

   Thread safety:
     FLogObservers is a dynamic array of interfaces.
     Changing/reading it in MT mode without a lock can race with concurrent _AddRef/_Release and with the reallocation done by SetLength.
     FObserverLock serializes all access. Code that walks the list outside the lock walks a copy (GetObservers), never the field.
-------------------------------------------------------------------------------------------------------------}

{ Thread-safe read of the newest observer. Returns NIL if no observer is registered.
  The returned interface holds an _AddRef on the observer's iface slot, but for a TComponent that is a no-op — the observer's true lifetime is owned by its parent. }
function TRamLog.GetObserver: ILogObserver;
begin
  FObserverLock.Enter;
  try
    if Length(FLogObservers) = 0
    then Result:= NIL
    else Result:= FLogObservers[High(FLogObservers)];
  finally
    FObserverLock.Leave;
  end;
end;


{ Thread-safe copy of every registered observer, oldest first. Empty if none.
  Copy, not a second reference to the same array: UnregisterLogObserver(Observer) shifts the elements of the field in place, and that must not change an array a caller (or a queued closure) is walking. }
function TRamLog.GetObservers: TLogObservers;
begin
  FObserverLock.Enter;
  try
    Result:= Copy(FLogObservers);
  finally
    FObserverLock.Leave;
  end;
end;


{ Adds a GUI observer (like TLogViewer) to the observers of this log.
  Registering an observer that is already registered changes nothing: a second entry would make it Populate twice per change.

  IMPORTANT: The caller (typically a TComponent) is responsible for calling UnregisterLogObserver(Self) in its destructor — interface refcounting does NOT manage the observer's lifetime. }
procedure TRamLog.RegisterLogObserver(Observer: ILogObserver);
VAR i: Integer;
begin
  Assert(Observer <> NIL, 'RegisterLogObserver: Observer cannot be nil. Call UnregisterLogObserver to detach.');
  FObserverLock.Enter;
  try
    for i:= 0 to High(FLogObservers) do
      if FLogObservers[i] = Observer
      then EXIT;

    SetLength(FLogObservers, Length(FLogObservers) + 1);
    FLogObservers[High(FLogObservers)]:= Observer;
  finally
    FObserverLock.Leave;
  end;
end;


{ Detaches one observer and leaves the others attached.
  Does nothing if the observer is not registered: a viewer whose entry was already removed by the parameterless overload still calls this from its destructor. }
procedure TRamLog.UnregisterLogObserver(Observer: ILogObserver);
VAR i, j: Integer;
begin
  FObserverLock.Enter;
  try
    for i:= 0 to High(FLogObservers) do
      if FLogObservers[i] = Observer then
        begin
          for j:= i to High(FLogObservers) - 1 do
            FLogObservers[j]:= FLogObservers[j + 1];
          SetLength(FLogObservers, Length(FLogObservers) - 1);
          EXIT;   { RegisterLogObserver never adds the same observer twice }
        end;
  finally
    FObserverLock.Leave;
  end;
end;


{ Detaches EVERY observer. }
procedure TRamLog.UnregisterLogObserver;
begin
  FObserverLock.Enter;
  try
    FLogObservers:= NIL;
  finally
    FObserverLock.Leave;
  end;
end;


{ Notify every registered observer that the log has changed.
  From the main thread this calls Populate directly.
  From a background thread it posts a closure to the main thread via TThread.Queue, and a burst of messages collapses into a single repaint via INotifyCoalesceFlag.
  The captured ILogObserver references do NOT extend the observers' lifetime: an observer is typically a TComponent (TLogViewer) whose _AddRef is a no-op, so it must guard itself against late callbacks - see "Observer lifetime contract" above the ILogObserver declaration. }
procedure TRamLog.NotifyLogObserver;
VAR
  LObservers: TLogObservers;
  LFlag     : INotifyCoalesceFlag;
begin
  LObservers:= GetObservers;
  if Length(LObservers) = 0 then EXIT;

  if TThread.CurrentThread.ThreadID = MainThreadID
  then PopulateEach(LObservers, 0)                   { Direct call: no queue, no closure, no coalescing needed }
  else
    begin
      { Cross-thread path.
        Both LObservers and LFlag are captured by the closure.
        Critically, the closure references ONLY these locals — it does NOT touch any field of Self.
        That keeps the closure safe to run after TRamLog is destroyed (see INotifyCoalesceFlag declaration for full rationale). }
      LFlag:= FNotifyFlag;
      if LFlag.TryAcquire   { Won the 0->1 race? Then we are the one repaint for this burst. }
      then TThread.Queue(NIL, procedure
        begin
          { Release BEFORE Populate so any Add() that fires while Populate is running will see state=0, win its own TryAcquire, and schedule a follow-up repaint that captures the new entries.
            Releasing AFTER Populate would silently drop those mid-paint entries from the visual. }
          LFlag.Release;
          PopulateEach(LObservers, 0);
        end);
    end;
end;


{ Convenience for the warning/error paths.
  OnNoViewer is called here and not in PopUpWindow, because its handler ends with a call to PopUpWindow. }
procedure TRamLog.NotifyLogObserverAndShow;
begin
  NotifyLogObserver;
  if NOT ShowOnError then EXIT;

  if Assigned(OnNoViewer) AND (GetObserver = NIL)
  then OnNoViewer
  else PopUpWindow;
end;


{ Shows the window of the NEWEST observer only - see "OBSERVER METHODS" above for why not all of them. }
procedure TRamLog.PopUpWindow;
VAR LObserver: ILogObserver;
begin
  LObserver:= GetObserver;
  if NOT Assigned(LObserver) then EXIT;

  if TThread.CurrentThread.ThreadID = MainThreadID
  then LObserver.PopUpWindow
  else TThread.Queue(NIL, procedure begin LObserver.PopUpWindow; end);
end;








{-------------------------------------------------------------------------------------------------------------
   ADD GENERIC MESSAGE
-------------------------------------------------------------------------------------------------------------}

{ Kept as a distinct entry point for readability ("AddBold" telegraphs intent more clearly than "AddInfo with a Boolean") and for backward compatibility with existing callers. }
procedure TRamLog.AddBold(CONST Msg: string);
begin
  AddInfo(Msg, TRUE);
end;


{ Every Add* ends here. Show = also call PopUpWindow when ShowOnError is TRUE (warnings and errors). }
procedure TRamLog.addLine(CONST Msg: string; Level: TLogVerbLvl; Bold, Show: Boolean);
VAR Prepared: string;
begin
  Prepared:= PrepareString(Msg);
  Lines.AddNewLine(Prepared, Level, Bold);
  if FDailyFile <> NIL
  then FDailyFile.Add(Now, Prepared);   { Into a buffer only: no disk access here }
  CheckAndSaveToDisk;

  if Show
  then NotifyLogObserverAndShow
  else NotifyLogObserver;
end;


procedure TRamLog.AddMsg(CONST Msg: string; Bold: Boolean = FALSE);
begin
  addLine(Msg, lvInfos, Bold, FALSE);
end;


procedure TRamLog.AddMsgInt(CONST Msg: string; i: Integer; Bold: Boolean = FALSE);
begin
  addLine(Msg + IntToStr(i), lvInfos, Bold, FALSE);
end;


procedure TRamLog.AddEmptyRow;
begin
  AddMsg('');
end;



{-------------------------------------------------------------------------------------------------------------
   ADD MESSAGE BY VERBOSITY
-------------------------------------------------------------------------------------------------------------}
procedure TRamLog.AddDebug(CONST Msg: string; Bold: Boolean = FALSE);       { Relevance 0 }
begin
  addLine(Msg, lvDebug, Bold, FALSE);
end;


procedure TRamLog.AddVerb(CONST Msg: string; Bold: Boolean = FALSE);        { Relevance 1 }
begin
  addLine(Msg, lvVerbose, Bold, FALSE);
end;


procedure TRamLog.AddHint(CONST Msg: string; Bold: Boolean = FALSE);        { Relevance 2 }
begin
  addLine(Msg, lvHints, Bold, FALSE);
end;


procedure TRamLog.AddInfo(CONST Msg: string; Bold: Boolean = FALSE);        { Relevance 3 }
begin
  addLine(Msg, lvInfos, Bold, FALSE);
end;


procedure TRamLog.AddImpo(CONST Msg: string; Bold: Boolean = FALSE);        { Relevance 4 }
begin
  addLine(Msg, lvImportant, Bold, FALSE);
end;


procedure TRamLog.AddWarn(CONST Msg: string; Bold: Boolean = FALSE; PopUp: TLogAutoPop= laAuto);        { Relevance 5 }
begin
  addLine(Msg, lvWarnings, Bold, PopUp = laAuto);
end;


procedure TRamLog.AddError(CONST Msg: string; Bold: Boolean = FALSE; PopUp: TLogAutoPop= laAuto);       { Relevance 6 }
begin
  addLine(Msg, lvErrors, Bold, PopUp = laAuto);
end;


{-------------------------------------------------------------------------------------------------------------
   CHECK AND SAVE TO DISK

   Auto-save triggers:
     0. Ring (RingSize > 0): past RingSize lines the oldest are dropped (tryRingDrop) and no overflow save happens.
     1. When log exceeds MaxEntries (default 1 million; tunable via MaxEntries property) - saves to OverflowFile (a new numbered file per overflow) and clears RAM.
     2. When FSaveInterval seconds have passed since last save (default 60s; tunable via SaveInterval property) - saves to PeriodicLogSave.logbin. Only when PeriodicSave is TRUE (the application log).

   Concurrency model (MT mode):
     FAutoSaveLock.TryEnter ensures only ONE thread runs the save logic at a time.
     Other threads skip the save and let entries accumulate briefly until the next call.
     This prevents:
       - Concurrent writes to the same file (TLightStream.CreateWrite uses dwShareMode=0, which makes overlapping CreateFileW calls fail with ERROR_SHARING_VIOLATION)
       - Multiple threads each calling SnapshotAndClear (data integrity)

   Exception handling (project rule: log+reraise, never silently swallow):
     Disk-full / permission / sharing failures are common, expected failure modes for a backup save — they get logged via TraceSaveError and swallowed so the calling AddXxx returns normally.
     Unknown exception classes are re-raised per project rules — they may indicate real bugs (AV, EOutOfMemory, etc.) that must surface.
-------------------------------------------------------------------------------------------------------------}
procedure TRamLog.CheckAndSaveToDisk;
begin
  if NOT FAutoSaveLock.TryEnter then EXIT;   { Another thread is already saving — skip. }
  TRY
    tryRingDrop;
    tryOverflowSave;
    tryPeriodicSave;
  FINALLY
    FAutoSaveLock.Leave;
  END;
end;


{ Overflow save: atomic snapshot+clear, then write the snapshot to disk.
  Caller (CheckAndSaveToDisk) holds FAutoSaveLock for the duration.

  Observer pointer cache:
    TLogViewer caches PLogLine pointers in its FVisibleLines (populated by GetFilteredSlice during Populate).
    Those pointers are owned by Self.Lines until SnapshotAndClear transfers them to Snapshot.
    If we freed Snapshot before the queued Populate ran, a paint between Free and Populate would dereference disposed memory.
    We hand Snapshot ownership to the queued closure so disposal happens AFTER Populate has refreshed the observer's pointer cache with fresh pointers from the (now empty / refilled) live list.
    EVERY observer caches its own pointers, so every one of them is refreshed (PopulateEach) before the snapshot is freed.

  Closure capture rules: capture LObservers and LFlag as locals; never reference Self from inside the closure (TRamLog may be destroyed before the closure fires).
  See INotifyCoalesceFlag declaration for full rationale. }
procedure TRamLog.tryOverflowSave;
VAR
  Snapshot: TAbstractLogLines;
begin
  if FRingSize > 0 then EXIT;          { The ring keeps the count below MaxEntries by dropping lines; no overflow file }
  if Lines.Count <= FMaxEntries then EXIT;

  Snapshot:= Lines.SnapshotAndClear;   { Atomic — no data can be added between capture and clear }
  Inc(FOverflowCount);                 { Each overflow gets its own file, so a second overflow never overwrites the first }
  TRY
    TRY
      SaveSnapshotToFile(Snapshot, OverflowFile(FOverflowCount));
    EXCEPT
      on E: EFCreateError do TraceSaveError('Overflow save (file create) failed: ' + E.Message);
      on E: EWriteError   do TraceSaveError('Overflow save (write) failed: '       + E.Message);
      on E: EStreamError  do TraceSaveError('Overflow save (stream) failed: '      + E.Message);
      on E: Exception     do
        begin
          TraceSaveError('Overflow save (unexpected ' + E.ClassName + '): ' + E.Message);
          RAISE;   { Re-raise unknown exception types per project policy }
        end;
    END;
  FINALLY
    freeAfterRefresh(Snapshot);        { Also when an unknown exception is re-raised: the lines left the log either way }
  END;
end;


{ Ring: past RingSize lines, drop the oldest ones, a chunk of RingSize div 10 at a time, so a flood of lines drops once per chunk and not once per line. }
procedure TRamLog.tryRingDrop;
VAR
  Size, Excess: Integer;
  Dropped: TAbstractLogLines;
begin
  Size:= FRingSize;                    { One read: the setter may run on another thread }
  if Size <= 0 then EXIT;

  Excess:= Lines.Count - Size;
  if Excess <= 0 then EXIT;

  Dropped:= Lines.DropOldest(Excess + Size div 10);
  freeAfterRefresh(Dropped);
end;


{ Frees Removed (lines that already left Lines, through SnapshotAndClear or DropOldest) only after every observer refreshed.
  Why: TLogViewer (FMX) and other views cache PLogLine pointers between two refreshes; freeing first would leave them pointing into freed records.

  On the main thread the observers refresh at once, then Removed is freed.
  On another thread a closure is queued that refreshes them, then frees Removed. Removed is set to NIL before the closure is queued: if TThread.Queue raises, the lines leak instead of being freed twice.

  Two queued branches:
    Won the coalesce flag: this closure is the one repaint of the burst, so it releases the flag first (see NotifyLogObserver).
    Lost it: another repaint closure was ACQUIRED, but it may not be IN the queue yet: the winner sets the flag and only then calls TThread.Queue, and it can be preempted between the two steps.
      A bare "free" closure queued now could run BEFORE the winner's Populate, so this closure refreshes every observer ITSELF, then frees, and leaves the flag to the winner.
      The extra Populate is harmless: a drop or an overflow happens once per many adds.
  Closure capture rules: capture locals only; never reference Self (TRamLog may be destroyed before the closure fires). }
procedure TRamLog.freeAfterRefresh(VAR Removed: TAbstractLogLines);
VAR
  LObservers: TLogObservers;
  LFlag     : INotifyCoalesceFlag;
  LRemoved  : TAbstractLogLines;
begin
  if Removed = NIL then EXIT;

  LObservers:= GetObservers;
  if Length(LObservers) = 0 then
    begin
      FreeAndNil(Removed);             { Nobody caches its pointers }
      EXIT;
    end;

  if TThread.CurrentThread.ThreadID = MainThreadID then
    begin
      TRY
        PopulateEach(LObservers, 0);   { Synchronous: every cache is refreshed before the free }
      FINALLY
        FreeAndNil(Removed);
      END;
      EXIT;
    end;

  LRemoved:= Removed;
  Removed:= NIL;
  LFlag:= FNotifyFlag;
  if LFlag.TryAcquire
  then TThread.Queue(NIL, procedure
         begin
           LFlag.Release;
           TRY
             PopulateEach(LObservers, 0);
           FINALLY
             FreeAndNil(LRemoved);     { After Populate refreshed the pointer cache of every observer }
           END;
         end)
  else TThread.Queue(NIL, procedure
         begin
           TRY
             PopulateEach(LObservers, 0);
           FINALLY
             FreeAndNil(LRemoved);
           END;
         end);
end;


{ Periodic save: dumps current state for crash recovery (no clear).
  Caller (CheckAndSaveToDisk) holds FAutoSaveLock for the duration.
  FLastSaveTime is intentionally not locked — worst case is an extra save or a skipped interval, both harmless under FAutoSaveLock serialization. }
procedure TRamLog.tryPeriodicSave;
begin
  if NOT PeriodicSave then EXIT;
  if SecondsBetween(Now, FLastSaveTime) < FSaveInterval then EXIT;

  TRY
    SaveToFile(TAppDataCore.AppDataFolder + 'PeriodicLogSave.logbin');
    FLastSaveTime:= Now;
  EXCEPT
    on E: EFCreateError do TraceSaveError('Periodic save (file create) failed: ' + E.Message);
    on E: EWriteError   do TraceSaveError('Periodic save (write) failed: '       + E.Message);
    on E: EStreamError  do TraceSaveError('Periodic save (stream) failed: '      + E.Message);
    on E: Exception     do
      begin
        TraceSaveError('Periodic save (unexpected ' + E.ClassName + '): ' + E.Message);
        RAISE;   { Re-raise unknown exception types per project policy }
      end;
  END;
end;


{-------------------------------------------------------------------------------------------------------------
   TEXT
-------------------------------------------------------------------------------------------------------------}

{ Returns all log lines as a single string, separated by CRLF.

  Performance:
    Uses TCStringBuilder.AddString (bulk Move + doubling growth) for amortized O(N) cost.
    Building Result via repeated `Result := Result + X` would be O(N^2): each concat allocates a fresh string and copies the entire accumulated content, so a 1M-line log would be effectively unfinishable.

  CRLF placement:
    We emit CRLF *before* every line except the first instead of *after* every line plus a trailing trim.
    Saves one full-string copy (RemoveLastEnter) at the end.

  Thread Safety:
    Walks via Lines.ForEachLocked, which holds the read lock for the entire iteration.
    The result is consistent even if other threads are calling AddXxx concurrently.
    Background Add* calls block briefly behind the read lock; keep the resulting string short-lived if you call GetAsText on a hot path.

    No separate Lines.Count call.
    Pre-sizing the builder would require a second lock acquisition for a value that may be stale by the time ForEachLocked starts walking.
    TCStringBuilder's default 10000-char initial capacity plus doubling growth handles arbitrary sizes — the savings of a perfect pre-size are not worth the extra lock round-trip. }
function TRamLog.GetAsText: string;
VAR
  SB: TCStringBuilder;
  First: Boolean;
begin
  SB:= TCStringBuilder.Create;   { Default capacity; doubling growth absorbs any size. }
  TRY
    First:= TRUE;
    Lines.ForEachLocked(procedure (Line: PLogLine)
      begin
        if First
        then First:= FALSE
        else SB.AddEnter;
        SB.AddString(Line.Msg);
      end);
    Result:= SB.AsText;
  FINALLY
    FreeAndNil(SB);
  END;
end;



{ Prepares a message string for storage: only caps its length.
  Line breaks are kept: one entry may hold a multi-line message, with one level, one time and one bold flag.
  TRichLog draws it on several lines.
  A view that shows one row per entry (the VCL and FMX TLogViewer grids) puts it on one line at draw time, with LightCore.FlattenLineBreaks. }
function TRamLog.prepareString(CONST Msg: string): string;
begin
  Result:= Msg;

  { Cap the stored length so the binary save stays loadable — see MaxLogMsgChars. }
  if Length(Result) > MaxLogMsgChars then
    begin
      SetLength(Result, MaxLogMsgChars);
      { Don't cut a surrogate pair in half — drop a trailing lone high surrogate. }
      if (Result[MaxLogMsgChars] >= #$D800) and (Result[MaxLogMsgChars] <= #$DBFF)
      then SetLength(Result, MaxLogMsgChars-1);
      Result:= Result + ' [truncated]';
    end;
end;








{-------------------------------------------------------------------------------------------------------------
    I/O
-------------------------------------------------------------------------------------------------------------}
procedure TRamLog.SaveAsText(CONST FullPath: string);
begin
  StringToFile(FullPath, GetAsText, woOverwrite, wpAuto);
end;



{ Loads log data from a stream.
  Returns FALSE if the stream has an incompatible version or invalid signature.

  IMPORTANT: This method clears any existing entries before loading, so the resulting state is the loaded data only — symmetric with LoadFromFile.
  If you want to append loaded entries to an existing list, call Lines.ReadFromStream directly.

  Stream format (nested structure):
    TRamLog header ('TRamLog', CurrentVersion)
      TLogLines header ('TLogLines', CurVer)
        [Log line records...]
      TLogLines padding
    TRamLog padding }
function TRamLog.LoadFromStream(Stream: TLightStream): Boolean;
VAR StreamVer: Word;
begin
  StreamVer:= Stream.ReadHeader(StreamSign);
  Result:= StreamVer = CurrentVersion;
  if Result then
    begin
      Lines.Clear;                         { Replace, not append — matches LoadFromFile }
      Lines.ReadFromStream(Stream);
      Stream.ReadPaddingValidation;
    end;
end;


{ Saves all log data to a stream in binary format.
  See LoadFromStream for stream format documentation. }
procedure TRamLog.SaveToStream(Stream: TLightStream);
begin
  Stream.WriteHeader(StreamSign, CurrentVersion);
  Lines.WriteToStream(Stream);
  Stream.WritePaddingValidation;
end;


{ Mirrors the TRamLog stream format (TRamLog.StreamSign header + nested TLogLines block).
  Uses TRamLog.StreamSign directly so a future rename of the signature stays in one place. }
procedure SaveSnapshotToFile(Snapshot: TAbstractLogLines; const FullPath: string);
begin
  Assert(Snapshot <> NIL, 'SaveSnapshotToFile: Snapshot cannot be nil');

  VAR Stream:= TLightStream.CreateWrite(FullPath);
  TRY
    Stream.WriteHeader(TRamLog.StreamSign, CurrentVersion);
    Snapshot.WriteToStream(Stream);
    Stream.WritePaddingValidation;
  FINALLY
    FreeAndNil(Stream);
  END;
end;


{ Loads log data from a binary file.
  Returns TRUE on success, FALSE if file doesn't exist or has incompatible format.
  Validates the header BEFORE clearing existing entries.
  If the file is missing or has the wrong signature/version, the existing in-memory log is left untouched. }
function TRamLog.LoadFromFile(const FullPath: string): Boolean;
VAR
  StreamVer: Word;
begin
  Result:= FALSE;
  if NOT FileExists(FullPath) then EXIT;

  VAR Stream:= TLightStream.CreateRead(FullPath);
  TRY
    StreamVer:= Stream.ReadHeader(StreamSign);
    if StreamVer <> CurrentVersion then EXIT;   { Bad signature/version — leave existing in-memory log untouched. }

    FLines.Clear;                          { Replace, not append — matches LoadFromStream. }
    FLines.ReadFromStream(Stream);
    Stream.ReadPaddingValidation;
    Result:= TRUE;
  FINALLY
    FreeAndNil(Stream);
  END;

  if Result then NotifyLogObserver;
end;


{ Part 1 is AppDataFolder\<OverflowName>.logbin; part N > 1 is AppDataFolder\<OverflowName> (N).logbin.
  The numbers start again at 1 in each run, so a new run overwrites the files of the previous run. }
function TRamLog.OverflowFile(Part: Integer): string;
begin
  Assert(Part > 0, 'TRamLog.OverflowFile: Part starts at 1');
  Assert(OverflowName <> '', 'TRamLog.OverflowName cannot be empty');
  if Part = 1
  then Result:= TAppDataCore.AppDataFolder + OverflowName + '.logbin'
  else Result:= TAppDataCore.AppDataFolder + OverflowName + ' (' + IntToStr(Part) + ').logbin';
end;


{ Saves all log data to a binary file. Creates the file if it doesn't exist. }
procedure TRamLog.SaveToFile(const FullPath: string);
begin
 VAR Stream:= TLightStream.CreateWrite(FullPath);
 TRY
   SaveToStream(Stream);
 FINALLY
   FreeAndNil(Stream);
 END;
end;


end.
