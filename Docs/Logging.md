# LightSaber Logging

Source of truth for the LightSaber logging subsystem. Code-level invariants live in `LightCore.LogRam.pas` and the LogLines units; this file is the architectural overview a caller needs before touching any of it.

## Architecture (3 layers)

```
TRamLog                         (LightCore.LogRam.pas)        - non-visual log
  |
  +-- Lines: TAbstractLogLines  (LightCore.LogLinesAbstract.pas) - storage abstraction
  |     |
  |     +-- TLogLinesSingleThreaded  (LightCore.LogLinesS.pas)   - lock-free
  |     +-- TLogLinesMultiThreaded   (LightCore.LogLinesM.pas)   - MREWS-locked
  |
  +-- ILogObserver              - GUI viewer attaches here
        |
        +-- TLogViewer (VCL)    (FrameVCL/LightVcl.Common.LogViewer.pas)
        +-- TLogViewer (FMX)    (FrameFMX/LightFmx.Common.LogViewer.pas)
        +-- TRichLog   (VCL)    (FrameVCL/LightVcl.Visual.RichLog.pas)
```

`TRamLog` holds the messages and broadcasts changes to every registered observer. The visual viewers implement `ILogObserver` and render the data on demand.

## Which view to use

Both VCL views draw the same `TRamLog`, filter by the same levels and are used the same way (`RamLog`, `AssignExternalRamLog`, `FormDestroying`, `Verbosity`, `Clear`, `CopyAll`, `SaveAsRtf`).
The choice is a question of looks only:

| | `TLogViewer` | `TRichLog` |
|---|---|---|
| Shape | a grid, one row per entry | a `TRichEdit`, coloured rich text |
| A multi-line entry | one row: the line breaks are drawn as spaces | several lines, never word-wrapped. An entry taller than the page is cut at the bottom of the page |
| Mouse selection and Ctrl+C | one row (`CopyCurLine`) | free selection, but only of the entries on screen. Each arriving line redraws the page and loses the selection |
| Scroll bars | a private vertical bar | a private vertical bar, plus a horizontal bar that is always shown |
| `CopyAll` / `SaveAsRtf` | the whole log, every level | the whole log, every level |
| Verbosity type | `TLogVerbLvl` | `TLogVerb` (no Debug level; its lowest position, `lvrVerbose`, also shows `lvDebug` entries) |

Both scroll virtually: the control holds only the entries that fit on screen, and its scrollbar pages through the `TRamLog`.
So a log of a million entries costs the RAM of the `TRamLog` only.

`Clear` empties the `TRamLog` the view shows, also an external one such as `AppData.RamLog`.

Text written into a `TRichLog` past its log (`Log.Text:= ...`, `Log.Lines.Add`, `Log.Lines.LoadFromFile`) is not supported: it disappears at the next redraw. Write through the `Add*` methods.
Text stored in the DFM (`Lines.Strings`) becomes the first entry of the log.
`TRichLog.LoadFromFile` replaces the log with one Info entry per text line; it does not parse RTF.

## Several observers on one log

One `TRamLog` can have several observers. The usual case: VCL `TAppData.CreateMainForm` attaches its hidden log window (`TfrmRamLog`) to `AppData.RamLog`, and a `TLogViewer` on the main form then calls `AssignExternalRamLog(AppData.RamLog)` too.

- `Populate` goes to EVERY observer, so each viewer shows the current lines.
- `PopUpWindow` (warnings/errors with `ShowOnError=TRUE`) goes to the NEWEST observer only: one window popping up is enough. When the newest one unregisters, the one before it gets the pop-ups again.
- No observer registered: a warning or an error with `ShowOnError=TRUE` calls the event `OnNoViewer` instead. `TAppDataCore` connects it to its virtual `PopUpLogWindow`; the FMX `TAppData` creates the log window there, at the first warning after the main form exists.
- `RegisterLogObserver` adds an observer; registering the same observer twice changes nothing.
- `UnregisterLogObserver(Observer)` detaches that observer only. The parameterless `UnregisterLogObserver` detaches EVERY observer (for example to add a million lines without repaints, as `Demo\VCL\Demo LightLog` does).

## Quick start

The canonical entry point is `AppData.RamLog`:

```pascal
uses LightCore.AppData;            // for AppDataCore
// or LightFmx.Common.AppData;     // FMX

AppData.RamLog.AddInfo('Job started');
AppData.RamLog.AddWarn('Cache miss');
AppData.RamLog.AddError('Disk full');     // Auto-pops the log window if ShowOnError=TRUE
```

Verbosity levels (lowest → highest):
`lvDebug` → `lvVerbose` → `lvHints` → `lvInfos` → `lvImportant` → `lvWarnings` → `lvErrors`.

`Add*` methods map 1:1 to those levels. `AddInfo` is the default. `AddWarn` and `AddError` additionally call `NotifyLogObserverAndShow` — if `ShowOnError=TRUE` the visual log window pops up.

## Single-threaded vs Multi-threaded mode

Selected at construction time:

```pascal
RamLog := TRamLog.Create(ShowOnError, Observer, MultiThreaded);
```

| Mode | Storage class | Locking | Use when |
|---|---|---|---|
| `MultiThreaded=FALSE` (default) | `TLogLinesSingleThreaded` | None (lock hooks are no-ops) | All logging happens on the main thread |
| `MultiThreaded=TRUE` | `TLogLinesMultiThreaded` | MREWS read/write | Workers/threads call `Add*` directly |

The `AppData` constructor accepts the same flag and creates `RamLog` with the matching mode.

In MT mode every individual operation (`Add`, `Count`, filtered iteration) is internally synchronized. **Iterating manually with `for i := 0 to Lines.Count-1 do Lines[i]` is still NOT atomic** — use the bulk methods `CountFiltered`, `Row2FilteredRow`, `GetFilteredSlice`, `ForEachLocked`, or `WriteToStream`, all of which hold the lock for the entire walk.

`ForEachLocked(proc(Line: PLogLine))` is the simplest option for a full walk. Used by `TRamLog.GetAsText` and `TLogViewer.SaveAsRtf`. Keep the callback short — it runs under the read lock, so background `Add*` calls block for its duration.

## Observer lifetime contract (CRITICAL)

`ILogObserver` is typically implemented by a `TComponent` descendant (`TLogViewer`). `TComponent._AddRef` returns -1 — interface references do **not** keep the observer alive. The observer **must**:

1. Call `RamLog.UnregisterLogObserver(Self)` before its destructor returns - the overload with a parameter, because the parameterless one would also detach the other observers of the log, **and**
2. Set a destruction-guard flag (e.g. `FFormDestroying`) and check it in `Populate` / `PopUpWindow` so any `TThread.Queue` closures still in flight bail out instead of touching freed memory.

`TLogViewer` already does both. If you write a custom observer, you must too — otherwise a worker thread emitting a log message during shutdown will dereference a freed object.

## Auto-save (overflow + periodic)

`TRamLog` writes to disk on its own. Two triggers, controlled by tunable properties:

| Property | Default | Triggers when... | Output file |
|---|---|---|---|
| `MaxEntries` | 1,000,000 | `Lines.Count > MaxEntries` on any `Add*` | `OverflowFile(N)`: `AppDataFolder\<OverflowName>.logbin`, then `<OverflowName> (2).logbin`, ... (then RAM is cleared) |
| `SaveInterval` | 60 seconds | seconds-since-last-save ≥ `SaveInterval`, and only when `PeriodicSave` is TRUE | `AppDataFolder\PeriodicLogSave.logbin` (RAM kept) |

Both properties have `Assert` guards (must be `> 0`).

**The periodic save belongs to the application log only.** `PeriodicSave` (a public Boolean field) is FALSE in every new `TRamLog`; `TAppDataCore.Create` sets it TRUE for `AppDataCore.RamLog`. A second log (one per tool form, a private preview log) would otherwise write the same file, and the last log to save would overwrite the application log's save. 

**The overflow save runs for every log, each to its own file.** It also empties the RAM, so switching it off would lose the lines.
- `OverflowName` (a public string field) is the file name without folder and extension. `TAppDataCore.Create` sets `LargeLogSave` for `AppDataCore.RamLog`, so the application log still writes `LargeLogSave.logbin`. Every other log gets `LargeLogSave_<N>` in its constructor, where N is the creation number of that log in the process (1, 2, 3, ...). A caller that wants a name that stays the same from run to run sets `OverflowName` itself.
- Each overflow of the same log writes a new numbered file: the first `<OverflowName>.logbin`, the second `<OverflowName> (2).logbin`, and so on. Numbered files, not one appended file: `LoadFromFile` reads one header and one block of lines, so a second block appended to the same file could never be read back.
- The numbers start again at 1 in each run, so a new run overwrites the files of the previous run, as before.
- Nothing deletes older parts: a log that overflows K times in one run leaves K files on disk.
- `OverflowFile(Part)` returns the full path of overflow number `Part`.

The overflow path uses `SnapshotAndClear` under exclusive lock, so no entries are lost between snapshot and clear. The periodic path is best-effort — disk-full / sharing / permission errors are logged via `OutputDebugString` (Windows) or `stderr` (POSIX) and swallowed; unknown exception classes are re-raised.

**Snapshot-dispose deferral (custom observers, take note):** when overflow fires from a worker thread, `CheckAndSaveToDisk` writes the snapshot to disk and then queues a closure that runs `Populate` *and only then* disposes the snapshot. This protects observers that cache `PLogLine` pointers (e.g. `FVisibleLines` of the FMX `TLogViewer`, and `TRichLog`; the VCL `TLogViewer` keeps copies of its rows, see "TLogViewer (VCL and FMX)") — by the time the snapshot's records are freed, `Populate` has already refreshed those caches with new pointers from the (empty) live list. If you write a custom observer that caches `PLogLine` between Populate calls, the framework guarantees those pointers stay valid until your next Populate runs.

If you don't want any disk activity, raise `MaxEntries` to a huge number and `SaveInterval` to `MaxInt`.

## The ring (`RingSize`, off by default)

A program that runs for weeks (a server) wants the newest lines in RAM, not one overflow file after another.
- `RingSize = 0` (the default): the log grows to `MaxEntries`, then saves an overflow file and empties itself, as above.
- `RingSize = N > 0`: when an `Add*` takes the log past N lines, the oldest lines are dropped: the excess plus `N div 10`, so the count stays between `N - N div 10` and N and a drop does not come at every line. No overflow file is written while the ring is on. Keep N below `MaxEntries`.
- A drop bumps `Lines.ResetCount`, and `Lines.DroppedCount(Level)` counts the dropped lines per level, so a viewer can keep its place.
- The dropped records are freed only after every observer's `Populate` ran (the same deferral as the overflow snapshot above), so a view that caches `PLogLine` pointers stays safe.
- A new value applies at the next `Add*`.

`Lines.ReadPage(var Page: RLogPage)` is the read a viewer uses with the ring: it copies the rows on screen under one read lock, and moves `TopRow` back by the lines dropped since the last read (`DroppedSeen`), so a view that is scrolled up keeps showing the same lines. With `Follow = TRUE` it returns the newest page.

## The daily text file (`CreateDailyFile`, off by default)

`TRamLog.CreateDailyFile(Folder, Prefix)` makes every line of the log also go to a text file, one file per day: `Folder\<Prefix>yyyy-mm-dd.log`, one line per entry, `hh:nn:ss  <message>`, a multi-line message flattened to one line. The writer is `TLogDailyFile` (`LightCore.LogFile.pas`).
- `Add*` only puts the line into a buffer (`MaxPending` lines, default 20,000; past it the lines are only counted, and the next flush writes one line that says how many were not written). The owner calls `DailyFile.Flush` from a timer every `TLogDailyFile.FlushSeconds` (5) seconds, on the main thread. The destructor of the log writes the rest.
- `MaxFileMB` (default 100): when the file of a day reaches it, one closing line is written and nothing more that day. A restart counts the real size of the file.
- `DaysToKeep` (default 30, today included): older files of this prefix are deleted when the value is set and at each day change.
- `Active` (default TRUE once created): FALSE makes `Add` ignore the lines; what is already in the buffer is still written by the next flush.
- A crash loses the lines of at most one flush interval.
- A failed write adds one warning line to the log (`OnWriteError`), once per failure streak.
- Call `CreateDailyFile` once, from the main thread, before other threads add lines.

## Coalesced cross-thread notifications

Worker threads emitting thousands of messages would otherwise post one `TThread.Queue` closure per message and force the visual log to repaint N times. Instead, the first emitter posts a single repaint via an atomic flag (`INotifyCoalesceFlag`); subsequent emitters in the same burst silently skip. The flag is released **before** `Populate` runs, so any `Add` arriving mid-paint can re-queue a fresh repaint and not be lost.

The coalesce flag lives behind an interface (not a `TRamLog` field) on purpose: queued closures must not capture `Self`, since `TRamLog` is allowed to be destroyed while a closure is still pending in the main-thread queue.

## Verbosity levels and colors

`TLogVerbLvl` is defined in `LightCore.LogTypes.pas`. Both viewers map levels to colors via `Verbosity2Color(Verbosity, IsDark)`. VCL detects the theme via `IsLightStyleColor(clWindow)`; FMX uses `IsDarkStyle` from `LightFmx.Common.Styles.pas` (cached in `FIsDarkCache`, refreshed once per `setUpRows`).

| Level | Method | Light theme | Dark theme |
|---|---|---|---|
| `lvDebug` | `AddDebug` | gray (#909090) | gray (#909090) |
| `lvVerbose` | `AddVerb` | silver (#808080) | light gray (#B0B0B0) |
| `lvHints` | `AddHint` | gray (#707070) | silver (#C0C0C0) |
| `lvInfos` | `AddInfo` | black | white |
| `lvImportant` | `AddImpo` | dark orange | light orange |
| `lvWarnings` | `AddWarn` | orange | orange |
| `lvErrors` | `AddError` | red | red |

`AddBold`, `AddMsg`, `AddMsgInt`, `AddEmptyRow` are convenience helpers that all post at `lvInfos` (with `AddBold` setting the bold flag).

The visual viewer's verbosity property filters which levels are displayed — messages still get added to the underlying `TRamLog`, they just don't appear on screen until the filter is lowered.

## Persistence

| Method | What it does |
|---|---|
| `LoadFromFile` / `SaveToFile` | Binary format (`.logbin`); preferred |
| `LoadFromStream` / `SaveToStream` | Same format on an open `TLightStream` |
| `GetAsText` / `SaveAsText` | Plain text dump, entries separated by CRLF. An entry that holds line breaks gives several text lines |
| `Clear` | Empty in-RAM list and notify observer |

Stream format version is currently 5 — see the `Stream Format (Version 5)` block in `LightCore.LogLinesAbstract.pas`. Backward compatibility for binary loading is a project rule; never change the on-disk layout without bumping the version and providing a v4-or-older reader.

## TRamLog public API summary

```pascal
constructor Create(aShowOnError: Boolean; Observer: ILogObserver; MultiThreaded: Boolean = FALSE);

// Add by verbosity level
procedure AddDebug   (CONST Msg: string);
procedure AddVerb    (CONST Msg: string);
procedure AddHint    (CONST Msg: string);
procedure AddInfo    (CONST Msg: string);    // default
procedure AddImpo    (CONST Msg: string);
procedure AddWarn    (CONST Msg: string; Bold: Boolean = FALSE; PopUp: TLogAutoPop = laAuto);  // laAuto: pops the window when ShowOnError is TRUE
procedure AddError   (CONST Msg: string; Bold: Boolean = FALSE; PopUp: TLogAutoPop = laAuto);  // laNever: never pops the window (ShowOnError ignored)
// laNever is for code that shows its own message box about the same failure: one window, never two.
// Second use: a broken or missing picture from a file or a website is not a fault of the program.
// LoadGraph (a file that is not a valid image) and DownloadImageToFile (the server sent an HTML page instead of an image, or the download failed: 404, no Internet) log a warning with laNever.
// TAppDataCore.LogWarn / LogError take the same PopUp parameter; MessageErrorLog (VCL and FMX) uses LogError(..., laNever).
// TLogAutoPop is declared in LightCore.LogTypes.pas.

// Convenience
procedure AddBold    (CONST Msg: string);
procedure AddMsg     (CONST Msg: string);
procedure AddMsgInt  (CONST Msg: string; i: Integer);
procedure AddEmptyRow;

// Tunable thresholds
property MaxEntries  : Integer;   // default 1,000,000
property SaveInterval: Integer;   // default 60 (seconds)
property RingSize    : Integer;   // default 0 = off; see "The ring"

// Daily text file (see "The daily text file")
function  CreateDailyFile(CONST Folder, Prefix: string): TLogDailyFile;
property  DailyFile: TLogDailyFile;   // NIL until CreateDailyFile

// Lifecycle
property ShowOnError : Boolean;
procedure Clear;
function  Count(Filtered: Boolean; Filter: TLogVerbLvl): Integer;

// I/O
function  GetAsText: string;
procedure SaveAsText  (CONST FullPath: string);
function  LoadFromFile(CONST FullPath: string): Boolean;
procedure SaveToFile  (CONST FullPath: string);

// Observer (several allowed; see "Several observers on one log")
procedure RegisterLogObserver  (Observer: ILogObserver);
procedure UnregisterLogObserver(Observer: ILogObserver); overload;   // this observer only
procedure UnregisterLogObserver; overload;                           // every observer
procedure NotifyLogObserver;
procedure NotifyLogObserverAndShow;
procedure PopUpWindow;
OnNoViewer: TThreadMethod;   // called instead of PopUpWindow when no observer is registered; runs in the thread that logged the message
```

## TLogViewer (VCL and FMX)

Drop a `TLogViewer` on a form and it just works — it creates its own internal `TRamLog`. To attach it to the application-wide `AppData.RamLog` instead:

```pascal
// VCL
LogViewer.AssignExternalRamLog(AppData.RamLog);

// FMX
LogViewer.ObserveAppDataLog;
```

Both layers ship a pre-built form (`TfrmRamLog` in `LightVcl.Visual.LogForm.pas` / `LightFmx.Common.LogForm.pas`) that hosts the viewer. The FMX `AppData.FormLog` property is lazy-created on first access; the VCL equivalent is created the same way through `CreateForm`.

User actions exposed by the viewer:

- Clipboard: `CopyAll`, `CopyVisible`, `CopyCurLine`
- Export (VCL only): `SaveAsRtf`
- Toggle date/time columns: `ShowDate`, `ShowTime`
- Filter level: `Verbosity` (writes the property → re-populates)

**Following the newest line (both viewers, the default).**
While the bottom of the log is in view, the viewer shows each new line (it "follows").
Scroll up and it stays on the lines you read, also when the ring drops older lines; scroll back to the bottom and it follows again.
`AutoScroll = FALSE` (VCL) never follows. The read-only property `Following` tells which state the viewer is in.

**VCL only, all off or unchanged by default:**
- `RefreshInterval` (milliseconds, default 0): 0 redraws at every new line; above 0 the viewer redraws at most once per interval, from a timer. A server with many lines per second sets it (ProteusServer: 250).
- `TimeFormat` (default `hh:nn`): the `FormatDateTime` format of the time column (`ShowTime`).
- Read-only, for tests and Autopilot `read_property`: `LineCount` (lines that pass the filter), `TopRow` (the filtered line in the first row), `Following`, `VisibleText` (the rows on screen as text).
- `Grid` (public): the grid inside the viewer, to give it the focus with `Form.ActiveControl`.
- The VCL viewer keeps copies of the rows on screen (`Lines.ReadPage`), not pointers into the log.

### Line breaks inside an entry

`TRamLog` keeps the line breaks of a message: one `Add*` call is one entry, with one level, one time and one bold flag, however many lines its text has.
The grids flatten the breaks at draw time with `LightCore.FlattenLineBreaks` (CRLF, CR, LF, U+2028 and U+2029 become one space each), so a grid row stays one line.
`CopyVisible`, `CopyCurLine`, `CopyAll` and `SaveAsRtf` copy the message as stored, so a multi-line entry gives several lines there.
The `.logbin` format did not change (`WriteString` keeps the breaks); an older program that loads a newer file shows the raw breaks in its grid.

## Demos

Working examples:

```
Demo\VCL\Demo LightLog\VCL_Demo_Log.dpr
Demo\FMX\Demo LightLog\FMX_Demo_Log.dpr
```

(Note: some unit headers reference the path as `LightSaber\Demo\LightLog\` — that is stale; the demos live under `Demo\VCL\` and `Demo\FMX\`.)

## Pitfalls and traps

### `Stream.ReadString(N)` is NOT a fixed-length read

After 2026-05-05, `TLightStream.ReadString` accepts an optional `SafetyLimit` parameter. So `Stream.ReadString(10)` now compiles but means *"read a length-prefixed string with a 10-byte ceiling"*, **not** *"read 10 bytes"*. For a no-length raw read use `ReadStringCnt(N)` / `ReadStringACnt(N)`. Two demo files were already affected (now fixed); see `LightCore.StreamBuff.pas` interface comments for the full convention.

When loading binary log files, log messages can be very long (stack traces, JSON payloads). The log loader passes `MaxLogMsgBytes = 16 MB` explicitly to `ReadString` — don't lower it unless you also re-encode existing `.logbin` files.

### Messages longer than 4M chars are truncated on the way in

`TRamLog.prepareString` caps every stored message at `MaxLogMsgChars` = 4M UTF-16 chars, then appends ` [truncated]`. If the cut would split a surrogate pair, the trailing lone high surrogate is dropped first.

The cap exists because the two sides of the binary format disagree: `WriteString` is unbounded, but the reader (`RLogLine.ReadFromStream_v5`) rejects any message whose UTF-8 length exceeds `MaxLogMsgBytes` = 16 MB. One oversized message would therefore produce a `.logbin` that raises *'String too large'* on every `LoadFromFile` — silently poisoning the crash-recovery files. Worst-case UTF-16 to UTF-8 expansion is 3 bytes per code unit, so 4M chars is at most 12 MB, comfortably under the reader's ceiling.

Consequence for callers: a log entry is not always byte-identical to the string you passed to `AddInfo`. Never use `RamLog` as a transport for data you need back verbatim.

### Observer "Populate" can fire after the observer is freed

If you implement a custom `ILogObserver` and forget the destruction guard described above, expect a hard-to-reproduce AV during shutdown. The framework provides hooks (`UnregisterLogObserver(Self)`, `FormDestroying`); use them.

### MaxEntries silently clears RAM

When the in-memory log crosses `MaxEntries` (default 1M), `TRamLog` saves the snapshot to `OverflowFile(N)` (`LargeLogSave.logbin` for the application log) and **empties the in-RAM list**. If your code reads `RamLog.Lines` after each `Add` expecting to see all history, it won't. Either lower `MaxEntries` deliberately, or load the overflow files (`OverflowFile(1)`, `OverflowFile(2)`, ...) for older entries.

### Locked-walk methods block writers

`GetAsText`, `SaveAsRtf`, `WriteToStream`, and any caller of `ForEachLocked` hold the MREWS read lock for the entire iteration. In MT mode this means background-thread `Add*` calls block until the walk finishes. For a 1M-line log this can be hundreds of milliseconds. If a worker thread is on a tight deadline, prefer `GetFilteredSlice` (returns up to a fixed number of pointers per call) over a full-log walk.

`SaveAsRtf` works around this by snapshotting message values (not pointers) under the lock, then doing the slow TRichEdit work outside it. Callers writing similar long-running exports should follow the same pattern.

## Related units

- `LightCore.LogTypes.pas` — `TLogVerbLvl` enum, `Verbosity2String`, `DefaultVerbosity`
- `LightCore.LogRam.pas` — `TRamLog`, `ILogObserver`, `TLogObservers`, `INotifyCoalesceFlag`
- `LightCore.LogLinesAbstract.pas` — `TAbstractLogLines`, `RLogLine`
- `LightCore.LogLinesS.pas` — single-threaded storage
- `LightCore.LogLinesM.pas` — multi-threaded storage (MREWS)
- `FrameVCL\LightVcl.Common.LogViewer.pas` — VCL viewer
- `FrameFMX\LightFmx.Common.LogViewer.pas` — FMX viewer
- `FrameVCL\LightVcl.Visual.LogForm.pas` — VCL host form `TfrmRamLog`
- `FrameFMX\LightFmx.Common.LogForm.pas` — FMX host form `TfrmRamLog`
