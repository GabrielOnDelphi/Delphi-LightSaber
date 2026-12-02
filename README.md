# Delphi-LightSaber


![Delphi Library](https://raw.githubusercontent.com/GabrielOnDelphi/Delphi-LightSaber/main/Docs/Lightsaber%20logo.png)

## Description 

A comprehensive general-purpose Delphi library with over 15 years of development.

Main purpose: 
* Designed as a lightweight replacement for the mammoth Jedi library.
* Designed to eliminate boiler plate code:

Bird-eye view:
* Mature code, established before the AI-slop era.
* Simple, crystal clear, non-obfuscated, fully commented and curated code.
* No (direct) external dependencies.
* VCL and FMX.
* Clean architecture.
* Modernly packaged (DPK).
* Low bloat, low build time (under 3 seconds).
* Production-ready. Heavily tested; Used in complex commercial apps.
* Ready for commercial products (integration with Proteus License Manager).

_________________

## What you can do with this library 

There are a gazillion of cool things this library can do for you. Here are only a very few examples, and all from the Core/Base library (I am not even touching the higher-level libraries):
 - Save your GUI state (checkboxes, radio buttons, edit boxes, etc.) to disk and then restore it when the application starts. All this with only 3 lines of code.
 - Automatically translate your GUI to multiple languages via DeepL (no extra lines of code).
 - Logging - Send color-coded messages to a log. The log will automatically pop up on errors, so the user can take action.
 - AppData - A dramatically improved TApplication object that gives you lots and lots and lots of goodies such as "RunningHome", "RunningFirstTime", "BetaTesterMode", "UserPath", "LastUsedFolder"
 - "AppData.SingleInstance" - prevent your program from running as multiple instances in a computer and pass the command line parameters to the already running instance.
 - Uninstaller - The application writes itself in Windows "Add remove programs" so the user can uninstall it.
 - App control: Restore, Restart, SelfDelete (useful for the uninstaller), RunSelfAtWinStartUp, HideFromTaskbar...
 - etc etc etc

_________________

## How to start?

With less than 5 lines of code you get: 

* skins, 
* auto-updater, 
* uninstaller, 
* error-logging, 
* GUI auto-language translator, 
* GUI self-save/restore, 
* customizable About box, 
* etc

Start with: 
 Demo\VCL\Template App Minimal\VCL_TemplateMicro.dpr


## Tip 
Click the 'Watch' button if you want to get notified about updates.
[More libraries like this](https://gabrielmoraru.com/my-delphi-code)

_________________

## Quality Standards 

This library follows strictly the following programming standards:
 - Zero tolerance for global variables
 - Zero tolerance for compiler hints and warnings
 - Zero tolerance for swallowed exceptions
 - Zero tolerance for memory leaks
 - Zero tolerance Application.ProcessMessages  
 - No "use after free" 
 - Avoid multithreading whenever possible
 - Avoid "magic values" 
 - Avoid bloatware (generics, for example)  
 - Consistent code formatting - most of the formatting respects the Embarcadero recommendations. A noticeable exception is if/then/else.
 - Consistent file naming.

_________________

## Library structure 

The library is organized into packages grouped by framework and functionality:

```
Layer 1: LightCore.dpk                           (Foundation - platform agnostic, RTL only)
    |
    +---> LightCore.Win                          (Windows-only foundation: registry, WinInet download, privileges; Win32 + Win64)
    |         |
    +---------+---> LightVcl.Common              (VCL utilities)
    |         |
    |         +---> Layer 3: LightVcl.Internet   (Downloads, email, HTML)
    |         |
    |         +---> Layer 4: LightVcl.Graphics   (Image processing, GDI, effects)
    |         |
    |         +---> Layer 5: LightVcl.Visual     (80+ visual components)
    |
    +---> LightFmxCommon                         (FMX utilities)
              |
              +---> Layer 3: LightFmxVisual      (FMX visual components)
```

Each layer depends only on layers above it. LightCore has no external dependencies.

![](https://raw.githubusercontent.com/GabrielOnDelphi/Delphi-LightSaber/main/Docs/Library%20architecture.png)

If you only need one library (for example, the Core library), you can of course delete the rest of the libraries.
More about my libraries [here](https://gabrielmoraru.com/publications-citations/).

**Directory Structure**

```
/LightCore*.pas          # Core RTL library (the real member lists are the contains clauses of LightCore.dpk and LightCore.Win.dpk)
/LightCore.Win.*.pas     # Windows-only core units (package LightCore.Win)
/FrameVCL/               # VCL-specific packages and units 
/FrameFMX/               # FMX cross-platform packages and units  
/Demo/                   # Demo applications  
  /Core/                 # Core library demos  
  /VCL/                  # VCL demos and templates  
  /FMX/                  # FMX demos and templates  
/UnitTesting/            # DUnitX test projects 
/External/               # Optional 3rd-party libraries  
/HardwareID/             # Hardware identification utilities
/System/                 # Copyright, EULA, credits
/Docs/                   # Architecture diagrams, logo
```

**Packages**

| Package | File | Description |
|---------|------|-------------|
| Core | `LightCore.dpk` | Platform-agnostic RTL (string manipulation, file I/O, logging, binary ops, streams, encoding) |
| Core Windows | `LightCore.Win.dpk` | Windows-only routines whose declaration needs Windows (registry, WinInet download, environment variables in the registry, system sounds, privileges). Win32 + Win64 only; never required by the FMX packages |
| VCL Common | `FrameVCL/LightVcl.Common.dpk` | Windows utilities (registry, shell, dialogs, system info) |
| VCL Internet | `FrameVCL/LightVcl.Internet.dpk` | Downloads (Indy, WinInet), email, HTML utilities |
| VCL Graphics | `FrameVCL/LightVcl.Graphics.dpk` | Image processing, GDI, GIF, resize, effects |
| VCL Visual | `FrameVCL/LightVcl.Visual.dpk` | 80+ visual components, AppData, TrayIcon, StringGrid, etc. |
| FMX Common | `FrameFMX/LightFmxCommon.dpk` | FMX utilities, AppData, styles, dialogs |
| FMX Visual | `FrameFMX/LightFmxVisual.dpk` | FMX visual controls (AnimatedMemo, SearchListBox, SpinBox, etc.) |
| External | `External/LightExternal.dpk` | Optional 3rd-party library wrappers |

Group project files:
 - `LightSaberVCL.groupproj` - All VCL packages
 - `LightSaberFMX.groupproj` - All FMX packages

_________________

## Installation 

 - **Minimum Delphi version:** 12.3+ (requires the `$(Auto)` compiler directive)

**VCL projects:** Double-click `LightSaberVCL.groupproj` to load it in Delphi.
**FMX projects:** Double-click `LightSaberFMX.groupproj` to load it in Delphi.
**Core only:** Open `LightCore.dpk` if you only need the RTL part of the library.

In Project Manager, right-click on the group (top) and select "Build all" in the popup menu. If you want to install also the visual components, right click on them and choose "Install".
That's it.

By the grace of the `$(Auto)` compiler directive, the madness of "one package per Delphi version" is gone now.
(If you use an older Delphi edition that does not support the `$(Auto)` directive, just delete it and recompile.)

The packages need no 3rd party library outside this repository.
Graphics32 (GR32) and PasJpeg2000 (Jpg2000) are optional: they are switched on by conditional defines in your own project (see External Dependencies below).

_________________

## AppData Architecture (3-layer system) 

The AppData system replaces the standard Delphi application lifecycle with a more powerful, cross-platform alternative.

*Layer 1: TAppDataCore* (`LightCore.AppData.pas`) - Platform-agnostic base
- Cross-platform path management (AppData folder, Documents, System folders)
- INI file handling for application settings
- Logging system (`TRamLog`) with severity levels (Verb, Hint, Info, Warn, Error)
- Single instance detection via `SingleInstClassName`
- First-run detection via `RunningFirstTime` property
- BetaTester mode detection
- Command-line parameter handling
- Settings: `AutoStartUp`, `StartMinim`, `Minimize2Tray`, `Opacity`, `HintType`

*Layer 2: TAppData* (`LightFmx.Common.AppData.pas` / `LightVcl.Visual.AppData.pas`) - Framework-specific
- Extends TAppDataCore
- Form creation management via `CreateMainForm`/`CreateForm`
- AutoState queue system for form restoration (`asPosOnly`, `asFull`, `asNone`)
- Visual log window (`TfrmRamLog`) - auto-created on demand
- Platform-specific startup registration (Windows Registry, macOS LaunchAgents, Linux autostart)
- Application control: `Run()`, `Minimize()`, `Restore()` (both frameworks); `Restart()`, `SelfDelete()` (VCL only)
- Dialog helpers: `PromptToSaveFile`, `PromptToLoadFile` (VCL only)
- `ShowModal(Form)` — shows form modally; auto-centers on main form if `AutoState = asNone`
- Global instance: `AppData` (freed in FINALIZATION)

*Layer 3: TLightForm* (`LightFmx.Common.AppData.Form.pas` / `LightVcl.Visual.AppDataForm.pas`) - Self-saving forms
- Base class for all application forms (instead of TForm)
- Auto-saves form position/size/state to INI file on close
- Auto-restores position/size/state on load
- `AutoState` property controls save/restore behavior
- Mobile toolbar support (back/next buttons for Android/iOS)
- `FormPreRelease` - guaranteed single-call cleanup event
- `CloseOnEscape` property
- Event order: `Loaded` → `FormCreate` → `FormPreRelease` → `SaveForm`

*Initialization Pattern:*

```pascal
begin
  AppData:= TAppData.Create('AppName', 'UniqueWindowClassName', MultiThreaded);
  Application.MainFormOnTaskbar:= TRUE;   // VCL only, optional. RTL default FALSE. Set it BEFORE CreateMainForm
  AppData.CreateMainForm(TMainForm, MainForm, asPosOnly);
  AppData.CreateForm(TSecondForm, SecondForm, asFull);
  AppData.Run;  // Starts the message loop; Initializing flips FALSE once the forms finish loading
end.
```

AppData replaces `Application.Initialize` and `Application.CreateForm` — it manages the entire lifecycle, queuing forms and providing consistent cross-platform behavior with automatic save/restore.

*Key Properties:*
- `AppData.Initializing`: TRUE during startup, set to FALSE by `TAppDataCore.EndInitialization` once the forms are fully loaded (deferred via the message queue; `Run()` only starts the message loop) — prevents saving corrupted state during initialization
- `AppData.RunningHome`: TRUE if .dpr file exists (development mode)
- `AppData.RunningFirstTime`: TRUE if INI file doesn't exist yet
- `AppDataCore.AppName`: Central identifier used for INI filename, AppData folder name, etc.

*Path Helpers:*
- `AppDataFolder()`: User+App specific (e.g., `C:\Users\Name\AppData\Roaming\AppName\`)
- `AppFolder()`: Where EXE resides (on mobile: Documents folder)
- `IniFile()`: `AppDataFolder + AppName + '.ini'`
- Cross-platform: handles Windows/macOS/iOS/Android differences automatically

*Form AutoState System:*
- `asNone`: No auto-save/restore; `ShowModal` auto-centers these forms on the main form
- `asPosOnly`: Save/restore position only (Left, Top)
- `asFull`: Save/restore position + all GUI controls (checkboxes, etc.)
- `asUndefined`: Error — must be set via `CreateForm` (or the `Create(AOwner, aAutoState)` constructor)


### AppData Key Features 

*GUI State Persistence*

Save/restore entire form state with two lines of code:
```pascal
// In FormDestroy
SaveForm(Self);

// After form creation
LoadForm(Self);
```
A full demo app that demonstrates how to save/load the GUI with just two lines of code can be found here: [github.com/GabrielOnDelphi/Dephi-GUI-AutoSave](https://github.com/GabrielOnDelphi/Dephi-GUI-AutoSave)

*Auto-Translation*

```pascal
Translator := TTranslator.Create;
Translator.LoadLastTranslation;  // Shows language dialog on first run
```
Mark controls that shouldn't be translated with `Tag=128`.

*Application Data*

```pascal
uses LightVcl.Visual.AppData;  // or LightFmx.Common.AppData

AppData.RunningFirstTime  // True on first launch
AppData.AppDataFolder     // User's AppData path
AppData.LastUsedFolder    // Last folder user selected
```

*Logging*

```pascal
uses LightCore.AppData;            // VCL: AppDataCore.RamLog
// or LightFmx.Common.AppData;     // FMX: AppData.RamLog

AppData.RamLog.AddInfo ('Message');     // Standard message
AppData.RamLog.AddError('Error text');  // Error (auto-pops the log window)
```

Full architecture, threading model, observer lifetime contract, and auto-save behavior: see [Docs/Logging.md](Docs/Logging.md).
Options for a program that runs for weeks, all off by default: `RamLog.RingSize` keeps only the newest lines in RAM, and `RamLog.CreateDailyFile` writes every line to one text file per day (`LightCore.LogFile.pas`). Both `TLogViewer` versions follow the newest line while the bottom is in view, and stay put while scrolled up.

*Exception logger (every-raise capture for post-mortem diagnostics)*

```pascal
uses LightCore.ExceptionLogger;

begin
  InstallExceptionLogger('MyApp-Exceptions.log');     // very first line in begin..end, before AppData.Create
  AppData:= TAppData.Create(...);
  ...
end.
```

Hooks `System.RaiseExceptObjProc` and appends one tab-separated line per Pascal raise (UTC timestamp + thread ID + class name + message) to `TPath.GetDocumentsPath \ <filename>`. Captures even caught-and-rethrown exceptions because it fires *before* `try/except` matches. Cross-platform; especially useful on Android where logcat often shows nothing app-side. Pull on Android with `adb shell run-as <package> cat files/<filename>`.

________________

## File Naming Convention 

Unit naming follows the pattern: `Light<Framework>.<Layer>.<Feature>.pas`

| Prefix                | Description |
|-----------------------|-------------|
| `LightCore.*`         | Core RTL (cross-platform) |
| `LightVcl.Common.*`   | VCL utilities |
| `LightVcl.Internet.*` | VCL Internet |
| `LightVcl.Graphics.*` | VCL image processing |
| `LightVcl.Visual.*`   | VCL visual components |
| `LightFmx.Common.*`   | FMX utilities |
| `LightFmx.Visual.*`   | FMX visual components |


### Main units (showing only units in the Core library)

**LightCore.pas**
  Over 200 functions for:
- String manipulation (string conversions, sub-string detection, word manipulation, cut, copy, split, wrap, etc.)
- Programmer's helper
- Form manipulation
- Advanced/easy message boxes
- DateTime utilities
- etc etc etc etc etc etc etc

**LightCore.IO.pas**
  Super useful functions for file/folder/disk manipulation:
- Copy files
- File/Folder Exists
- Get special Windows folders (My Documents, etc.)
- Prompt the user to select a file/folder
- List specified files (.jpg for ex) in a folder and all its sub-folders
- Increment the numbers in a filename (good for incremental backups)
- Append strings to file name
- Read text from files to a string variable
- Compare files
- Merge files
- Sort lines in a file
- Drive manipulation (IsDiskInDrive, etc)
- etc

**LightCore.AppData.pas**
Application-wide functions:
- Get application's %AppData% folder (the folder where you save temporary, app-related and ini files)
- Get application's command line parameters
- Detect if the application is running for the first time on a computer
- Application self-restart
- Application self-delete
- etc

**LightCore.StreamBuff.pas**
Extends TBufferedFileStream.
This class adds new functionality that does not exist in Delphi's original stream classes:
- Read/WriteBoolean
- Read/WriteString (Ansi/Unicode)
- Read/WriteInteger
- Read/WriteCardinal
- Read/WriteDate
- Read/Write mac files (inverted byte endianness)
- etc
It may be used as a drop-in replacement for TFileStream.

**LightCore.Binary.pas**
- String to hex, hex to string conversions (and many others)
- Binary numbers (endianness) swapping
- Data serialization
- Bit manipulation (set bit, etc)
- Reverse bits
- Endianness
- etc

**LightCore.INIFile.pas**
Features:
- Extends the capabilities of TIniFile
- Functions for easily accessing the application's default INI file


### Demo Applications 

Demo apps in `/Demo/` serve as both tests and documentation:

| Category | Demo | Description |
|----------|------|-------------|
| Core | DemoLightCore | Main core functionality showcase |
| Core | Demo_Binary1/2/3 | Binary serialization examples |
| Core | Demo_ccIO | File I/O operations |
| Core | Demo_FileStream | Stream buffer usage |
| Core | Demo_Internet | Internet functionality |
| VCL | VCL_Demo_VisualControls | All 80+ VCL components |
| VCL | VCL_Demo_SaveGUI | GUI state autosave |
| VCL | VCL_Demo_Log | Logging framework |
| VCL | VCL_Demo_SystemReport | System information report |
| VCL | VCL_Demo_WinVers | Windows version detection |
| VCL | VCL_Demo_CreationOrder | Form creation order demo |
| VCL | VCL_Demo_cGraphText | Graphics text rendering |
| VCL | VCL_TemplateFull/Simple/Micro | App templates (full, simple, minimal) |
| VCL | VCL_Uninstaller | Universal uninstaller template |
| FMX | FMX_Demo_Log | FMX logging |
| FMX | FMX_Demo_MessageBoxes | Message box variants |
| FMX | FMX_Demo_SearchBoxes | Search and filter controls |
| FMX | FMX_Demo_Styles | FMX styles |
| FMX | FMX_Demo_AnimatedTextMemo | Animated text memo control |
| FMX | FMX_Demo_AutoSizeRect | Auto-sizing rectangle |
| FMX | FMX_Demo_ScreenCapture | Screen capture (TfrmScreenCapture) |
| FMX | FMX_Demo_SkinSelector | Skin selector dialog |
| FMX | FMX_Demos | Mixed control showcase (LightPanel, ColorPalette, etc.) |
| FMX | FMX_MinimalApp | FMX app templates (3 variants) |

_________________

### Unit Tests 

The `UnitTesting/` folder contains DUnitX-based unit tests with TestInsight support (163 test units across 8 test projects).

Whole-suite run, 2026-08-11 (Win32 Debug, every project built and executed): **2703 of 2715 pass, 0 leaked.**

| Test Project | Tests Package | Status |
|--------------|---------------|--------|
| `Tests_LightCore.dpr` | `LightCore.dpk` | 1138/1138 |
| `Tests_LightVcl.Common.dpr` | `LightVcl.Common.dpk` | 441/453 — 12 environment-dependent, see CLAUDE.md |
| `Tests_LightVcl.Forms.dpr` | `LightVcl.Visual.dpk` (forms) | 379/379 |
| `Tests_LightVcl.Graphics.dpr` | `LightVcl.Graphics.dpk` | 277/277 |
| `Tests_LightVcl.Internet.dpr` | `LightVcl.Internet.dpk` | 5/5 |
| `Tests_LightVcl.Visual.dpr` | `LightVcl.Visual.dpk` (components) | 48/48 |
| `Tests_LightVcl.Translator.dpr` | Translator | 59/59 — the LIVE one is `FrameVCL\AutoTranslator\UnitTesting\` |
| `Tests_LightFmx.dpr` | FMX packages | 356/356 |

⚠ **There are TWO `Tests_LightVcl.Translator` projects.** The live one is `FrameVCL\AutoTranslator\UnitTesting\`. The copy in `UnitTesting\` is a stale leftover from the AutoTranslator move: it still points at `..\FrameVCL\LightVcl.Common.TranslatorAPI.pas` and other paths that no longer exist, so it cannot build. Build the AutoTranslator one.

`Tests_LightFmx.dpr` links all 21 `Test.LightFmx*.pas` units on disk. It linked only 6 of them until 2026-08-09; wiring the other 15 added 254 tests that had never executed.

**Running Tests**

1. Open the test project in Delphi
2. With TestInsight (recommended): Define `TESTINSIGHT` in project options, run from IDE
3. Without TestInsight: Build and run as console application

Build each `UnitTesting\Tests_*.dproj` via the light-compiler agent, then run the test EXE. (The old `Build_Tests_*.cmd` wrappers were deleted 2026-07-26.)

_________________

## Platform Support 

| Platform | VCL | FMX |
|----------|-----|-----|
| Win32/Win64 | Full | Full |
| Android64 | N/A | Full |
| macOS/OSXARM64 | N/A | Partial |
| iOS | N/A | Not tested |

_________________

## External Dependencies 

Some parts (especially the graphic part) of LightSaber depend on these external libraries:

- PasJpeg2000
- jpegdec
- Graphics32

These dependencies are disabled by default, so LightSaber compiles without them.
The package `LightVcl.Graphics` does not contain the two units that always need Graphics32: `LightVcl.Graph.ResizeGr32.pas` and `LightVcl.Graph.FX.RotateGr32.pas`.
To enable the support for the above-mentioned features, install the libraries (Graphics32: github.com/graphics32/graphics32, PasJpeg2000: github.com/galfar/PasJpeg2000), add these "defines" to your project's settings: `Jpg2000;GR32`, and compile the LightSaber units from source (put `FrameVCL\` on your project's search path).
The "Conditional defines" field is located in Project Options: Right-click your project, and choose "Project options -> Delphi compiler -> All configurations -> Conditional defines".

_________________

## Pricing 

This library is freeware (see included copyright notice).
I don't ask for money, not even donations for this library, but you can help me by spreading the word.

This library will be expanded if it gets enough stars:
 - Click the 'Star' button (top-right corner) if you like this library.
 - More than 100 files are waiting to be cured and added.

![Stars keep it alive](Docs/star_bringer.jpg)

Details in System\Copyright.txt

_________________

## Documentation 

The code is nicely documented. Each method has a comment on top of it.
Some units have FULL documentation at the top and code/usage examples.
Complex classes have testing code that can be used also as demo (example of usage) programs. Check the `/Demo/` folder.
I also started a new video channel. I will post a new video every time this library collects 100 stars.
https://www.youtube.com/watch?v=a9nZiDXYmIo

All documentation is in English.

_________________


### Important Notice (April 2025): Git History Rewrite 

Due to a Claude "accident" all commit hashes have changed.
If you cloned or forked this repository before April 5, 2025, Git will report **"Unable to merge unrelated histories"** when you try to pull.
To fix this, run these commands in your local clone:

```bash
git fetch origin
git reset --hard origin/main
```

**Warning:** This will discard any local commits you made on top of the old history. If you have local changes you want to keep, back them up first:

```bash
# 1. Back up your local changes (adjust the number to match your local commits)
git format-patch -N main --stdout > my-local-changes.patch

# 2. Reset to the new history
git fetch origin
git reset --hard origin/main

# 3. Re-apply your changes
git am my-local-changes.patch
```
_________________


[More like this](https://gabrielmoraru.com/my-delphi-code)
