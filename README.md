# Delphi-LightSaber


![Delphi Library](https://raw.githubusercontent.com/GabrielOnDelphi/Delphi-LightSaber/main/Docs/Lightsaber%20logo.png)

**A free library that writes the boring part of your application for you.**

Every application you ship needs the same things: save the settings, log the errors, translate the GUI, update itself, uninstall cleanly.
LightSaber gives you all of them, so you write only the code that makes your program special.

## Why LightSaber

* **Mature.** Started about 15 years before the AI era, so its foundation was established long before AI slop.
* **Production-ready.** Used in complex commercial apps. Over 2,700 unit tests.
* **Light.** A lightweight replacement for the mammoth Jedi library. Low bloat. The VCL part builds in under 4 seconds.
* **Readable.** Simple, crystal clear, non-obfuscated, fully commented and curated code. Clean architecture.
* **Easy to install.** No (direct) external dependencies. Modern packages (DPK).
* **VCL and FMX.**
* **Ready for commercial products.** Integration with the Proteus License Manager.

_________________

## Buil a complete commercial application with only 3 lines

With these 3 lines:

```pascal
begin
  AppData:= TAppData.Create('My App');
  AppData.CreateMainForm(TfrmMain, asFull);
  AppData.Run; 
end.  
```

You get: 

| Feature | What it does | Code you write |
|---------|--------------|----------------|
| GUI status | Forms remember their position & the state of every control | 0 lines |
| Live translation | Translates your GUI, live, to multiple languages via DeepL. | 0 lines |
| Uninstaller | The application writes itself into the Windows "Add or remove programs" list, so the user can uninstall it. | 0 lines |
| GUI state | Saves your GUI state (form position, checkboxes, radio buttons, edit boxes, etc.) and restores it when the app restarts. | 0 lines |
| Logging | Sends color-coded messages to a log. The log pops up automatically on errors. | 0 lines |

With a few extra lines of code:

| Feature | What it does | Code you write |
|---------|--------------|----------------|
| File association | Your application starts when the user double-clicks a file of your type in Explorer. | 1 line |
| Shortcuts | Creates a shortcut to your application on the desktop and in the Start menu. | 1 line |
| Splash screen, EULA, About box | Shows a splash screen at start, and the license agreement at the first run. | 1 line |
| Skins | The user picks a skin (VCL style). The app loads it again at the next start. | 2 lines |
| Single instance | Prevents your program from running as multiple instances. Passes the command line parameters to the instance that already runs. | 3 lines |
| Auto-updater and news | Checks your website for a new version or for news, and shows it to the user. | 4 lines |

All the boilerplate code that you need to deliver your application to your customers is gone.
But this is only about 3% from what the library can do for you! 

The library expends existing Delphi classes and VCL components 
 - TAppData - A dramatically improved TApplication object. Implements lots of goodies such as `RunningHome`, `RunningFirstTime`, `BetaTesterMode`, `UserPath`, `LastUsedFolder`, `Restore`, `Restart`, `SelfDelete` (used by the uninstaller), `RunSelfAtStartUp`, `HideFromTaskbar`...
 - Memory strams - Write binary files to disk like a pro.
 - TIniFile - extent TIniFile to support more data formats. Plus the application get an INI file of its own. No more boiler plate to write your own settings to INI files.
 
What else can you do with a single line of code?
 - Download file/webpages
 - Open/resize/rotate/etc popular image formats
 - Shadows
 - Support for Jpeg 2000
 - Extract frames from GIF files
 - Calendar components 
 - High precision timers
 - Report PC/hardware details
 - Email support

## Quick start

1. Open LightSaberAll.groupproj in IDE, and choose "Build all", then right click the packages and press "Install".
2. Run the demos in: `Demo\` folder (see list of demo applications below).

Alternativelly ask the AI to help you get started. Ask the AI: "what this library can do for me?"

_________________

## Installation (details)

**VCL projects:** Double-click `LightSaberVCL.groupproj` to load it in Delphi.  
**FMX projects:** Double-click `LightSaberFMX.groupproj` to load it in Delphi.  
**Core only:** Open `LightCore.dpk` if you only need the RTL part of the library.  

In Project Manager, right-click on the group (top) and select "Build all" in the popup menu. 
If you also want to install the visual components, right-click them and choose "Install".
That's it.

**Minimum Delphi version:** 12.3+ (requires the `$(Auto)` compiler directive)
By the grace of the `$(Auto)` compiler directive, the madness of "one package per Delphi version" is gone now.
(If you use an older Delphi edition that does not support the `$(Auto)` directive, just delete it and recompile.)

The packages need no 3rd party library outside this repository.
Graphics32 (GR32) is optional: it is switched on by conditional defines in your own project (see External Dependencies below).


Like it?
Click the 'Star' button (top-right corner), and the 'Watch' button to get notified about updates.
[More libraries like this](https://gabrielmoraru.com/my-delphi-code)

_________________

## Quality Standards 

This library strictly follows these programming standards:
 - Zero tolerance for global variables
 - Zero tolerance for compiler hints and warnings
 - Zero tolerance for swallowed exceptions
 - Zero tolerance for memory leaks
 - Zero tolerance for `Application.ProcessMessages`  
 - No "use after free" 
 - Avoid multithreading whenever possible
 - Avoid "magic values" 
 - Avoid bloatware (generics, for example)  
 - Consistent code formatting - most of the formatting respects the Embarcadero recommendations. A notable exception is if/then/else.
 - Consistent file naming.

_________________

## Library structure 

The library is organized into packages grouped by framework and functionality.
Each layer depends only on layers above it.
LightCore has no external dependencies.

![](https://raw.githubusercontent.com/GabrielOnDelphi/Delphi-LightSaber/main/Docs/Library%20architecture.png)

If you only need one library (for example, the Core library), you can of course delete the rest of the libraries.
More about my libraries [here](https://gabrielmoraru.com/publications-citations/).

**Directory Structure**

```
/LightCore*.pas          # Core RTL library (the real member lists are the contains clauses of LightCore.dpk and LightCore.Win.dpk)
/LightCore.Win.*.pas     # Windows-only core units (package LightCore.Win)
/ciUpdater*.pas          # Program updater (package LightVcl.Internet)
/FrameVCL/               # VCL-specific packages and units 
/FrameFMX/               # FMX cross-platform packages and units  
/Demo/                   # Demo applications  
  /Core/                 # Core library demos  
  /VCL/                  # VCL demos and templates  
  /FMX/                  # FMX demos and templates  
  /Console/              # Console app template
  /DUnitX/               # DUnitX test project template
  /Conditionals and Platform detection/   # VCL and FMX platform detection demos
/UnitTesting/            # DUnitX test projects 
/External/               # Optional 3rd-party libraries  
/IDE Experts/            # IDE expert (open file)
/System/                 # Copyright, EULA, credits
/Docs/                   # Architecture diagrams, logo
```

**Packages**

| Package | File | Description |
|---------|------|-------------|
| Core | `LightCore.dpk` | Platform-agnostic RTL (string manipulation, file I/O, logging, binary ops, streams, encoding) |
| Core Windows | `LightCore.Win.dpk` | Windows-only routines whose declaration needs Windows (registry, WinInet download, environment variables in the registry, system sounds, privileges). Win32 + Win64 only; never required by the FMX packages |
| VCL Common | `FrameVCL/LightVcl.Common.dpk` | Windows utilities (shell, dialogs, system info, INI files, log viewer) |
| VCL Internet | `FrameVCL/LightVcl.Internet.dpk` | Downloads (Indy), email, HTML utilities, program updater (`ciUpdater`) |
| VCL Graphics | `FrameVCL/LightVcl.Graphics.dpk` | Image processing, GDI, GIF, resize, effects |
| VCL Visual | `FrameVCL/LightVcl.Visual.dpk` | 50+ visual components, AppData, TrayIcon, StringGrid, etc. |
| FMX Common | `FrameFMX/LightFmxCommon.dpk` | FMX utilities, AppData, styles, dialogs |
| FMX Visual | `FrameFMX/LightFmxVisual.dpk` | FMX visual controls (AnimatedMemo, SearchListBox, SpinBox, etc.) |
| External | `External/LightExternal.dpk` | Optional 3rd-party library wrappers |

Group project files:
 - `LightSaberVCL.groupproj` - All VCL packages
 - `LightSaberFMX.groupproj` - LightCore, all FMX packages and 2 FMX demos
 - `LightSaberAll.groupproj` - All 9 packages in build order, plus 2 VCL template apps

_________________

## AppData Architecture (3-layer system) 

The AppData system replaces the standard Delphi application lifecycle with a more powerful, cross-platform alternative.

*Layer 1: TAppDataCore* (`LightCore.AppData.pas`) - Platform-agnostic base
- Cross-platform path management (AppData folder, Documents, System folders)
- INI file handling for application settings
- Logging system (`TRamLog`) with severity levels (Debug, Verbose, Hint, Info, Important, Warning, Error)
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
- Platform-specific startup registration (Windows Registry, macOS LaunchAgents; Linux autostart code is present, but the packages do not enable the Linux64 platform)
- Application control: `Run()`, `Minimize()`, `Restore()` (both frameworks); `Restart()`, `SelfDelete()` (VCL only)
- Dialog helpers: `PromptToSaveFile`, `PromptToLoadFile` (VCL only)
- `ShowModal(Form)` (FMX only) - shows form modally; auto-centers on main form if `AutoState = asNone`.
  VCL: `CreateFormModal`, `CreateFormModalCentered`
- Global instance: `AppData` (freed in FINALIZATION)

*Layer 3: TLightForm* (`LightFmx.Common.AppData.Form.pas` / `LightVcl.Visual.AppDataForm.pas`) - Self-saving forms
- Base class for all application forms (instead of TForm)
- Auto-saves form position/size/state to INI file on close
- Auto-restores position/size/state on load
- `AutoState` property controls save/restore behavior
- Mobile toolbar support (back/next buttons for Android/iOS; FMX only)
- `FormPreRelease` - guaranteed single-call cleanup event
- `CloseOnEscape` property
- Event order: `Loaded` → `FormCreate` → `FormPreRelease` → `SaveForm`

*Initialization Pattern:*

```pascal
begin
  AppData:= TAppData.Create('AppName', 'UniqueWindowClassName', MultiThreaded);
//Application.MainFormOnTaskbar:= FALSE;  // VCL only, optional. Only for a tray app. TAppData.Create already set it to TRUE, so set FALSE after it and BEFORE CreateMainForm
  AppData.CreateMainForm(TMainForm, MainForm, asPosOnly);
  AppData.CreateForm(TSecondForm, SecondForm, asFull);         // FMX. In VCL the 3rd parameter is Show: CreateForm(TSecondForm, SecondForm, TRUE, asFull)
  AppData.Run;  // Starts the message loop; Initializing flips FALSE once the forms finish loading
end.
```

AppData replaces `Application.Initialize` and `Application.CreateForm` - it manages the entire lifecycle, queuing forms and providing consistent cross-platform behavior with automatic save/restore.

*Key Properties:*
- `AppData.Initializing`: TRUE during startup, set to FALSE by `TAppDataCore.EndInitialization` once the forms are fully loaded (deferred via the message queue; `Run()` only starts the message loop).
  It prevents saving corrupted state during initialization
- `AppData.RunningHome`: TRUE if the .dpr file or a `RunningHome` marker file sits next to the EXE (development mode)
- `AppData.RunningFirstTime`: TRUE if INI file doesn't exist yet
- `AppDataCore.AppName`: Central identifier used for INI filename, AppData folder name, etc.

*Path Helpers:*
- `AppDataFolder()`: User+App specific (e.g., `C:\Users\Name\AppData\Roaming\AppName\`)
- `AppFolder()`: Where EXE resides (on mobile: Documents folder)
- `IniFile()`: `AppDataFolder + AppName + '.ini'`
- Cross-platform: handles Windows/macOS/iOS/Android differences automatically

*Form AutoState System:*
- `asNone`: No auto-save/restore; `ShowModal` (FMX) auto-centers these forms on the main form
- `asPosOnly`: Save/restore position, size and window state (no child controls)
- `asFull`: Save/restore position + all GUI controls (checkboxes, etc.)
- `asUndefined`: Error - must be set via `CreateForm` (or the `Create(AOwner, aAutoState)` constructor)


### AppData Key Features 

*GUI State Persistence*

Save/restore entire form state with two lines of code:
```pascal
// In FormDestroy
SaveForm(Self);

// After form creation
LoadForm(Self);
```
A full demo app that demonstrates how to save/load the GUI with just two lines of code can be found here: [github.com/GabrielOnDelphi/Delphi-GUI-AutoSave](https://github.com/GabrielOnDelphi/Delphi-GUI-AutoSave)

*Auto-Translation*

No code needed in VCL: `TAppData.Create` creates `AppData.Translator` and loads the last used language.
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
uses LightVcl.Visual.AppData;      // or LightFmx.Common.AppData

AppData.RamLog.AddInfo ('Message');     // Standard message
AppData.RamLog.AddError('Error text');  // Error (auto-pops the log window)

// Framework-neutral code: uses LightCore.AppData, then AppDataCore.RamLog.AddInfo('Message')
```

Full architecture, threading model, observer lifetime contract, and auto-save behavior: see [Docs/Logging.md](Docs/Logging.md).
Options for a program that runs for weeks, all off by default: `RamLog.RingSize` keeps only the newest lines in RAM, and `RamLog.CreateDailyFile` writes every line to one text file per day (`LightCore.LogFile.pas`).
Both `TLogViewer` versions follow the newest line while the bottom is in view, and stay put while scrolled up.

*Exception logger (every-raise capture for post-mortem diagnostics)*

```pascal
uses LightCore.ExceptionLogger;

begin
  InstallExceptionLogger('MyApp-Exceptions.log');     // very first line in begin..end, before AppData.Create
  AppData:= TAppData.Create(...);
  ...
end.
```

Hooks `System.RaiseExceptObjProc` and appends one tab-separated line per Pascal raise (UTC timestamp + thread ID + class name + message) to `TPath.GetDocumentsPath \ <filename>`.
Captures even caught-and-rethrown exceptions because it fires *before* `try..except` matches.
Cross-platform; especially useful on Android where logcat often shows nothing app-side.
Pull on Android with `adb shell run-as <package> cat files/<filename>`.

________________

## File Naming Convention 

Unit naming follows the pattern: `Light<Framework>.<Layer>.<Feature>.pas`

| Prefix                | Description |
|-----------------------|-------------|
| `LightCore.*`         | Core RTL (cross-platform) |
| `LightCore.Win.*`     | Windows-only core units |
| `LightVcl.Common.*`   | VCL utilities |
| `LightVcl.Internet.*` | VCL Internet |
| `LightVcl.Graph.*`    | VCL image processing (package `LightVcl.Graphics`) |
| `LightVcl.Visual.*`   | VCL visual components |
| `LightFmx.Common.*`   | FMX utilities |
| `LightFmx.Visual.*`   | FMX visual components |


### Main units (showing only units in the Core library)

**LightCore.pas**
  Over 130 functions for:
- String manipulation (string conversions, sub-string detection, word manipulation, cut, copy, split, wrap, etc.)
- Programmer's helper
- DateTime utilities
- etc etc etc etc etc etc etc

**LightCore.IO.pas**
  Super useful functions for file/folder/disk manipulation:
- Copy files
- File/Folder Exists
- Get special folders (My Documents, etc.)
- List specified files (.jpg for ex) in a folder and all its sub-folders
- Increment the numbers in a filename (good for incremental backups)
- Append strings to file name
- Compare files
- Merge files
- etc

Read text from files to a string variable: `LightCore.TextFile.pas`.
Drive manipulation (`DiskInDrive`, etc.) and the other special Windows folders: `LightCore.Win.IO.pas`.
Prompt the user to select a file (`PromptToLoadFile`, `PromptToSaveFile`): `LightVcl.Common.IO.pas`.
Message boxes (`MessageInfo`, `MesajYesNo`, etc.): `LightVcl.Common.Dialogs.pas`.
Form manipulation (`CenterForm`, etc.): `LightVcl.Common.CenterControl.pas` and `LightFmx.Common.CenterControl.pas`.

**LightCore.AppData.pas**
Application-wide functions:
- Get application's %AppData% folder (the folder where you save temporary, app-related and ini files)
- Get application's command line parameters
- Detect if the application is running for the first time on a computer
- etc

Application self-restart and self-delete (`Restart`, `SelfDelete`) are in the VCL `TAppData` (`LightVcl.Visual.AppData.pas`).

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
- Hex and binary text conversions (`HexToInt`, `SerializeCardinal`, `IntToBin`, `BinToInt`, and many others)
- Binary numbers (endianness) swapping
- Data serialization
- Bit manipulation (set bit, etc)
- Reverse bits
- Endianness
- etc

**LightCore.INIFile.pas**
Features:
- Extends the capabilities of TIniFile (`TIniFileEx`: Read/Write overloads, dates, fonts)

The application's own INI file: `TIniFileApp` in `LightVcl.Common.IniFile.pas` and `LightFmx.Common.IniFile.pas`.


### Demo Applications 

Demo apps in `/Demo/` serve as both tests and documentation:

| Category | Demo | Description |
|----------|------|-------------|
| Core | DemoLightCore | Console demo of fuzzy string similarity |
| Core | Demo_Binary1/2/3 | Binary serialization examples |
| Core | Demo_ccIO | File I/O operations |
| Core | Demo_FileStream | Stream buffer usage |
| Core | Demo_Internet | Internet functionality |
| VCL | VCL_Demo_VisualControls | All 50+ VCL components |
| VCL | VCL_Demo_SaveGUI | GUI state autosave |
| VCL | VCL_Demo_Log | Logging framework |
| VCL | VCL_Demo_SystemReport | System information report |
| VCL | VCL_Demo_WinVers | Windows version detection |
| VCL | VCL_Demo_CreationOrder | Form creation order demo |
| VCL | VCL_Demo_cGraphText | Graphics text rendering |
| VCL | VCL_TemplateFull/Simple/Micro | App templates (full, simple, minimal) |
| VCL | VCL_Uninstaller | Universal uninstaller template |
| VCL | UpdateDemo | Program updater and news (`ciUpdater`) |
| VCL | VCL_Demo_AutoTranslator | GUI translator (in `FrameVCL\AutoTranslator\Demo\`) |
| VCL, FMX | VCL_Demo_PlatformDetection, FMX_Demo_PlatformDetection | Conditionals and platform detection |
| Console | ConsoleTemplate | Console app template |
| DUnitX | DUnitxTemplate | DUnitX test project template |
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

The `UnitTesting/` folder contains DUnitX-based unit tests with TestInsight support (7 test projects that link 200 test units, plus the stale `Tests_LightVcl.Translator` copy described below).
The translator tests sit in `FrameVCL\AutoTranslator\UnitTesting\` (2 test projects that link 5 test units).

Whole-suite run, 2026-08-11 (Win32 Debug, every project built and executed): **2703 of 2715 pass, 0 leaked.**

| Test Project | Tests Package | Status |
|--------------|---------------|--------|
| `Tests_LightCore.dpr` | `LightCore.dpk` | 1138/1138 |
| `Tests_LightVcl.Common.dpr` | `LightVcl.Common.dpk` | 441/453 - 12 depend on the environment |
| `Tests_LightVcl.Forms.dpr` | `LightVcl.Visual.dpk` (forms) | 379/379 |
| `Tests_LightVcl.Graphics.dpr` | `LightVcl.Graphics.dpk` | 277/277 |
| `Tests_LightVcl.Internet.dpr` | `LightVcl.Internet.dpk` | 5/5 |
| `Tests_LightVcl.Visual.dpr` | `LightVcl.Visual.dpk` (components) | 48/48 |
| `Tests_LightVcl.Translator.dpr` | Translator | 59/59 - the LIVE one is `FrameVCL\AutoTranslator\UnitTesting\` |
| `Tests_LightFmx.dpr` | FMX packages | 356/356 |

⚠ **There are TWO `Tests_LightVcl.Translator` projects.**
The live one is `FrameVCL\AutoTranslator\UnitTesting\`.
The copy in `UnitTesting\` is a stale leftover from the AutoTranslator move: it still points at `..\FrameVCL\LightVcl.Common.TranslatorAPI.pas` and other paths that no longer exist, so it cannot build.
Build the AutoTranslator one.

`Tests_LightFmx.dpr` links all 21 `Test.LightFmx*.pas` units on disk.
It linked only 6 of them until 2026-08-09; wiring the other 15 added 254 tests that had never executed.

**Running Tests**

1. Open the test project in Delphi
2. With TestInsight (recommended): Define `TESTINSIGHT` in project options, run from IDE
3. Without TestInsight: Build and run as console application

Build each `UnitTesting\Tests_*.dproj`, then run the test EXE. (The old `Build_Tests_*.cmd` wrappers were deleted 2026-07-26.)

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

- jpegdec
- Graphics32

These dependencies are disabled by default, so LightSaber compiles without them.
The package `LightVcl.Graphics` does not contain the two units that always need Graphics32: `LightVcl.Graph.ResizeGr32.pas` and `LightVcl.Graph.FX.RotateGr32.pas`.
To enable the support for the above-mentioned features, install the library (Graphics32: github.com/graphics32/graphics32), add this "define" to your project's settings: `GR32`, and compile the LightSaber units from source (put `FrameVCL\` on your project's search path).
The "Conditional defines" field is located in Project Options: Right-click your project, and choose "Project options -> Delphi compiler -> All configurations -> Conditional defines".

_________________

## Pricing 

This library is freeware (see included copyright notice).
I don't ask for money, not even donations for this library, but you can help me by spreading the word.

This library will be expanded if it gets enough stars:
 - Click the 'Star' button (top-right corner) if you like this library.
 - More than 100 files are waiting to be curated and added.

![Stars keep it alive](Docs/star_bringer.jpg)

Details in System\Copyright.txt

_________________

## Documentation 

The code is nicely documented.
Each method has a comment on top of it.
Some units have FULL documentation at the top and code/usage examples.
Complex classes have testing code that can be used also as demo (example of usage) programs.
Check the `/Demo/` folder.
I also started a new video channel. I will post a new video every time this library collects 100 stars.
https://www.youtube.com/watch?v=a9nZiDXYmIo


_________________


[More like this](https://gabrielmoraru.com/my-delphi-code)
