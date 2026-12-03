# HiDPI in a VCL program - facts and traps

What a VCL program needs to look right when Windows runs at 150 % or 200 %, and on two monitors with different scales.
Each fact has its proof, a proof level, and, where code can show the fault, a search pattern that finds it.

## How to read this file

- **PPI** (pixels per inch) is what VCL calls the scale; Windows calls it DPI.
  96 PPI is 100 %, 120 is 125 %, 144 is 150 %, 192 is 200 %.
- **Scaling a form** means that VCL multiplies the position and size of the form and of every control on it by new PPI / old PPI.
- **Per-monitor v2** is the DPI mode in which Windows tells each window the PPI of its own monitor, and the program scales itself (section 1).
- **Line numbers** are from the Delphi 13 source (`source\vcl\` and `bin\` in the Delphi folder). An update can move a line, so each proof also names the routine.
  LightSaber paths are relative to the root of this repository.
- **Proof levels:**

| Level | Meaning |
|---|---|
| Source | read in the Delphi 13 source; never run |
| Microsoft | a sentence of a Microsoft page, quoted with its URL; never run here |
| Simulated | measured on one 96 PPI monitor, after `TCustomForm.ScaleForPPI` scaled the form to 144 or 192 (section 10 says what that shows and what it hides) |
| Measured | measured on a real Windows, one monitor at 96 PPI |
| Never run | a fix written from the source, never opened at 144 or 192 |
| `[UNVERIFIED]` | no source settles it |

- **Search:** a regular expression for the Grep tool (or `rg`) over `*.pas`, `*.dfm` or `*.dproj`. A hit is a place to read, not a fault: the text around it decides.

## The limit of the evidence

Every Simulated and Measured fact comes from one VCL program of about 30 forms, built with Delphi 13, run on Windows 11 (version 10.0.26300) with one monitor at 96 PPI.
Nothing ran on a real 150 % or 200 % monitor.
Nothing ran on two monitors with different scales.
So for anything above 96 PPI, Simulated is the best proof in this file.

## 1. The DPI mode of the process

### 1.1 The mode in the manifest comes from `AppDPIAwarenessMode` in the `.dproj`

- The build writes the manifest from the `.dproj` element `<AppDPIAwarenessMode>`: `bin\CodeGear.Common.Targets:1290` passes `DPIAwarenessMode="$(AppDPIAwarenessMode)"`, and `bin\default_app.manifest` holds the placeholder `$(asmv3_application)` that the build fills. Source.
- The value the IDE writes for per-monitor v2 is `PerMonitorV2`. An exe built with it carries `<dpiAware>true/pm</dpiAware>` and `<dpiAwareness>PerMonitorV2</dpiAwareness>`; built with `system`, it carries `true` and `system`. Measured (the bytes of the exe).
- What a `.dproj` without the element produces: `[UNVERIFIED]`. Read the manifest inside the built exe instead.
- Microsoft, https://learn.microsoft.com/en-us/windows/win32/sbscs/application-manifests : "The minimum version of the operating system that supports the dpiAwareness element is Windows 10, version 1607. For versions that support the dpiAwareness element, the dpiAwareness overrides the dpiAware element."
- What each mode gives, Microsoft, https://learn.microsoft.com/en-us/windows/win32/hidpi/high-dpi-desktop-application-development-on-windows :
  - System: "All displays have the same DPI (the DPI of the primary display at the time the current user session was started)"; on a change of scale, "Bitmap-stretching (blurry)".
  - Per-Monitor V2, from "Windows 10 Creators Update (1703)": "Top-level and child HWNDs are notified of DPI change", "The application seeing the raw pixels of each display", "Automatic non-client area (window caption, scroll bars, etc.) DPI scaling by Windows".
  - "If an application does not resize itself for the new DPI, the application UI will appear too small or too large".
- Search: `<AppDPIAwarenessMode>` in `*.dproj`. A `.dproj` can set it in more than one `PropertyGroup` (the base, a platform, a configuration): read each, then read the manifest inside the built exe, which is what Windows uses.

### 1.2 A parent window of another process can reset the mode of the whole process

- Microsoft, same page, section "Forced reset of process-wide DPI awareness": "If you attempt to create a child-parent relationship that breaks this rule, the DPI awareness of the entire process can be reset."
  The trigger: "A CreateWindow call where the passed in parent window is of a different DPI awareness mode than the calling thread", or "A SetParent call where the two windows are associated with different DPI awareness modes."
  The table, column "Windows 10 (1703 and later)": "CreateWindow (Cross-Proc)" gives "Forced reset (of caller's process)"; "SetParent (Cross-Proc)" gives "Forced reset (of child window's process)".
- Measured: a program with a `system` manifest called `CreateWindowEx` with `WS_CHILD` and Explorer's `Progman` window as the parent.
  The mode of the process, read before and after that call: `system`, then `per-monitor`.
  Explorer itself was per-monitor (`GetProcessDpiAwareness` = 2); other programs on the same PC stayed system-aware (= 1), so Windows honours a `system` manifest and the reset came from the call.
  After the reset, every window of the program that was probed (the application window, the main form, and the form placed under `Progman`) reported per-monitor v2.
- With a `PerMonitorV2` manifest, the same program reported per-monitor before the call. Measured.
- The `SetParent` path (`ParentWindow:= <handle of a window of another process>`) was not run: `[UNVERIFIED]` beyond Microsoft's table.
- So a program that puts a window into a window of another process (the desktop, Explorer, another program) can lose the mode of its manifest.
  Microsoft says only "Forced reset", not to which mode. Measured in one case: the reset gave the mode of the parent's process (Explorer, per-monitor). That it always gives the parent's mode: `[UNVERIFIED]`.
- Search: `CreateWindowEx\w*\(|SetParent\(|ParentWindow\s*:=` in `*.pas`, then check where the parent handle comes from (`FindWindow`, `FindWindowEx`, a handle passed in).

### 1.3 A child window has the mode of its parent

- Microsoft, https://learn.microsoft.com/en-us/windows/win32/hidpi/high-dpi-improvements-for-desktop-applications : "When a window is created, its DPI awareness is defined as the DPI awareness of the calling thread at that time."
  The same page says child windows "will always have the same DPI awareness mode as their parent window".
- The exception, Microsoft, https://learn.microsoft.com/en-us/windows/win32/api/winuser/nf-winuser-setthreaddpihostingbehavior : "DPI_HOSTING_BEHAVIOR enables a mixed content hosting behavior, which allows parent windows created in the thread to host child windows with a different DPI_AWARENESS_CONTEXT value."

### 1.4 Code that needs physical pixels can switch its thread

- Per-monitor v2 sees "the raw pixels of each display" (section 1.1). In another mode, a routine that must measure physical pixels (the size of the desktop, a monitor rectangle) can switch its thread with `SetThreadDpiAwarenessContext`, read, and switch back.
- Microsoft, https://learn.microsoft.com/en-us/windows/win32/api/winuser/nf-winuser-setthreaddpiawarenesscontext : "Minimum supported client Windows 10, version 1607"; "If the dpiContext is invalid, the thread will not be updated and the return value will be NULL." So a nil result tells the caller to try another context.

## 2. When VCL scales a form and its controls

### 2.1 A DFM form is scaled once, while its DFM is loaded, before `OnCreate`

- `TCustomForm.Loaded` (`Vcl.Forms.pas:5574-5575`): `if Scaled then ScaleForCurrentDPI`. `TCustomForm.ScaleForCurrentDPI` calls `ScaleForPPI(GetCurrentPPIScreen)` (`:5881`). `OnCreate` runs later, from `TCustomForm.AfterConstruction` (`DoCreate`, `:5419`). Source.
- `TWinControl.GetCurrentPPIScreen` (`Vcl.Controls.pas:13220-13238`) returns the PPI of the monitor of the control's window. It reads `Handle`, which creates the window. Source.
  On two monitors the window may not yet stand where it will be shown (`poScreenCenter` moves it later), so the PPI read can be that of another monitor: `[UNVERIFIED]`, never run on two monitors.
- `Scaled` is True by default (`Vcl.Forms.pas:1170`, `default True`), so a DFM without a `Scaled` line is scaled. A DFM without a `PixelsPerInch` line was saved at 96 PPI (`TCustomForm.DoWritePixelsPerInch`, `:5918-5921`). Source.
- Search: `^\s*Scaled\s*=\s*False` in `*.dfm` (a form VCL never scales: deliberate only for a window that must keep physical pixels, section 9); `^\s*PixelsPerInch\s*=` in `*.dfm` (a value other than 96 is a form saved at another PPI).

### 2.2 A number set in code after `Parent :=` stays a 96 PPI number

- A new control starts at 96 PPI: `TControl.Create` (`Vcl.Controls.pas:5983`) sets `FCurrentPPI := Winapi.Windows.USER_DEFAULT_SCREEN_DPI;`. Source.
- It is scaled when it gets its parent: `TControl.SetParent` (`:6788-6797`) calls `ScaleForPPI(GetParentCurrentDpi)` when the control is not being loaded from a DFM. Source.
- So a number set BEFORE `Parent :=` is scaled by VCL.
  A number set AFTER `Parent :=`, or set on a DFM control in `OnCreate`, `OnShow` or later, is not scaled: at 150 % it is 2/3 of the size it should be. Source.
- The fix: pass the 96 PPI number through `Control.ScaleValue`, after `Parent :=`.
  `TControl.ScaleValue` (`Vcl.Controls.pas:9194-9197`) is `MulDiv(Value, Round(FScaleFactor * 100), 100)`, and `FScaleFactor` takes the parent's scale in that same `ScaleForPPI` call (`:6692`). At 96 PPI it returns its input. Source.
  Simulated, for the fix: a panel created in code after `ScaleForPPI(144)`, its numbers set after `Parent :=` through `ScaleValue`, came out 26 and 27 px (17 and 18 x 1.5).
- Trap: `ScaleValue` on a number set before `Parent :=` scales it twice: `SetParent` scales it once (`:6797`), `ScaleValue` multiplies it again (`:9196`). Source.
  A line that mixes a number with a value that is already scaled, such as `SetBounds(10, 10, ClientWidth - 20, ...)`, needs its own reading: neither "leave it" nor `ScaleValue` is right for every part.
- Trap: a control created while the DFM loads (in the constructor of a component that sits in the DFM) is scaled with the form, so its numbers need no `ScaleValue`: `TWinControl.ScaleControlsForDpi` (`Vcl.Controls.pas:13203-13213`) scales every child the form holds at that moment. Source.
- Search, in `*.pas`:
  - `\b(Left|Top|Width|Height|ClientWidth|ClientHeight)\s*:=\s*-?\d+`
  - `SetBounds\(\s*-?\d+`
  - `Constraints\.(Min|Max)(Width|Height)\s*:=\s*\d+`
  - `\b(DefaultColWidth|DefaultRowHeight|ItemHeight|ButtonHeight|ButtonWidth|Indent)\s*:=\s*\d+`
  - `Font\.Height\s*:=\s*-?\d+` (a font height in pixels; `Font.Size` is in points and is safe)
  For each hit: is it set after `Parent :=` or after the DFM load, and is it already a scaled value?
  What these patterns cannot find, because the number is not a literal on the line: a named constant (`Width := DefaultW`), a number added to another value (`Top := Height - lblX.Height + 2`), a pixel size passed as a parameter (`DrawGlyph(Btn, 11)`). Read the code that builds controls at run time for these.

### 2.3 A form made with `CreateNew` is not scaled when it is created

- `TCustomForm.CreateNew` (`Vcl.Forms.pas:5468-5472`) calls only `InitializeNewForm`, which sets `FPixelsPerInch := Screen.DefaultPixelsPerInch` (`:5449`).
  Its controls get the form as parent, and `TControl.GetParentCurrentDpi` (`Vcl.Controls.pas:6636-6642`) then returns the form's 96, so `SetParent` scales nothing. Source.
  Later paths that do scale it: a `WM_DPICHANGED` (a move to a monitor with another scale) rescales any `Scaled` form, however it was made (`TCustomForm.WMDpiChanged`, `Vcl.Forms.pas:9312-9316`, section 9); an MDI parent scales its MDI children with itself (`:5801`); `TCustomForm.SetParent(nil)` on a form with a window calls `ScaleForCurrentDPI` (`:6311-6312`). Source.
- `TCustomForm.CreateScaledNew` (`:5474-5487`) scales the EMPTY form inside its constructor. Every number set after it then needs `ScaleValue`.
- The way used instead: keep `CreateNew`, set every number at 96 PPI, then call `Form.ScaleForCurrentDPI` once, before `Show` or `ShowModal`. VCL then multiplies every number once, as for a DFM form.
  At 96 PPI the call changes nothing: with the same PPI, `TCustomForm.ScaleForPPIRect` takes its `else` branch, which only sets the client size back to `FClientWidth` / `FClientHeight` when they are above 0 (`:5813-5814`), and on a `CreateNew` form they stay 0 (see the trap below). Source. Never run: the forms built this way were not opened at 144 or 192.
- Trap, Source only: set the size of such a form with `ClientWidth` / `ClientHeight`, not `Width` / `Height`.
  `Width :=` adds `sfWidth` to `ScalingFlags` (`TControl.SetWidth`, `Vcl.Controls.pas:6350-6356`), and with that flag `ScaleForPPIRect` scales the private `FClientWidth` (`Vcl.Forms.pas:5757-5761`), which a `CreateNew` form never filled (it stays 0), so the form keeps its 96 size while its controls grow.
  `ClientWidth :=` goes through `SetBounds` and adds no flag (`TControl.SetClientSize`, `Vcl.Controls.pas:6751-6758`).
- A form embedded in another control (its `Parent` set) and without a window is skipped by `ScaleForPPIRect` (`Vcl.Forms.pas:5703-5705`). The fix used: `Form.HandleNeeded`, then `Form.ScaleForPPI(Form.Parent.CurrentPPI)`. Never run.
- Search: `\.CreateNew\(|CreateScaledNew\(` in `*.pas`.

## 3. Reading the PPI of a control

| Value | What it returns | Proof |
|---|---|---|
| `Form.PixelsPerInch` | the PPI VCL last scaled the form to: set by `ScaleForPPIRect` (`Vcl.Forms.pas:5803`) and `WMDpiChanged` (`:9318`) | Source; Simulated: 144 after `ScaleForPPI(144)` |
| `Control.Font.PixelsPerInch` | the PPI of the font; `TFont.ChangeScale` sets it when VCL scales the control (`Vcl.Graphics.pas:2578-2581`); a `Font.Assign` can change it (section 5) | Source; Simulated only indirectly: the check-box fix below reads it and gave the right widths at 144 and 192 |
| `M` of `TChangeScaleMessage` | the new PPI. `ScaleForPPIRect` sends the message (`Vcl.Forms.pas:5719`) before it sets `FPixelsPerInch` (`:5803`), so inside a listener `PixelsPerInch` is still the old value. A `ScaleBy(M, D)` call gives a ratio, not a PPI | Source |
| `Control.CurrentPPI` | once the control has a window (on a `Scaled` form, Windows 10 1607 or later), `GetDPIforWindow(Handle)`, the PPI Windows reports; otherwise VCL's own field (`TControl.GetCurrentPPI`, `Vcl.Controls.pas:6622-6633`) | Source; Simulated: stays 96 after `ScaleForPPI(144)` |
| `Screen.PixelsPerInch` | read once, in `TScreen.Create`, from the screen DC (`Vcl.Forms.pas:10956-10958`): one number for the whole run, which does not follow a window to another monitor | Source |
| `GetDeviceCaps(GetDC(0), LOGPIXELSX)` | the same screen DC; a fresh `TFont` takes its PPI from it too (`ScreenLogPixels`, `Vcl.Graphics.pas:11384-11386`, `:2555`) | Source |

- The screen DC gives one value for every monitor. Microsoft, https://learn.microsoft.com/en-us/windows/win32/api/wingdi/nf-wingdi-getdevicecaps : "LOGPIXELSX Number of pixels per logical inch along the screen width. In a system with multiple display monitors, this value is the same for all monitors."
  That this one value is the system DPI (the PPI of the main monitor at sign-in) in a per-monitor v2 process: `[UNVERIFIED]`; on a PC with one monitor the two cannot differ.
- `CurrentPPI` is right after a real change of monitor, because Windows reports the new PPI (`Vcl.Controls.pas:6628`, `GetDPIforWindow(Handle)`). Source.
  It is wrong only under a simulated scale: `ScaleForPPI` changes VCL's numbers, not what Windows reports. A test that reads `CurrentPPI` after `ScaleForPPI(144)` cannot pass. Simulated.
- LightSaber's form restore saves positions and sizes at 96 PPI: `TIniFileApp.WriteCtrlPos` uses `MulDiv(Value, 96, Ctrl.CurrentPPI)` (`FrameVCL\LightVcl.Common.IniFile.pas:248-251`).
  So a form closed while a simulation holds it at 144 saves its 1.5 x size as a 96 size. Restore the saved settings after a simulated check.
- The desktop DC in a measuring routine gives one PPI for every control. Simulated: `TLightCheckBox` and `TLightRadioButton` with `AutoSize` measured their box with `GetDeviceCaps(<desktop DC>, LOGPIXELSX)`; at 144 each was 7-8 px too narrow, at 192 16 px, and the end of the text was cut (48 controls on 14 forms).
  Fixed: `DPI:= Font.PixelsPerInch` (`FrameVCL\LightVcl.Visual.CheckBox.pas:124-126`, `FrameVCL\LightVcl.Visual.RadioButton.pas:119-121`). After the fix the layout check listed none of them.
  On one real monitor whose PPI equals the system DPI both ways should give the same width, so the fault needs a window whose PPI differs from the system DPI: `[UNVERIFIED]`, it rests on the unverified half of the screen DC fact above, and was never run at 150 %.
- A correct use of `Screen.PixelsPerInch`: turning a number that Windows gave at the system DPI into a 96 PPI number.
  `TRichLog.Create` (`FrameVCL\LightVcl.Visual.RichLog.pas:416-419`) sets the width of its scroll bar to `MulDiv(Self.GetSystemMetrics(SM_CXVSCROLL), USER_DEFAULT_SCREEN_DPI, Screen.PixelsPerInch)`: with no window yet, `GetSystemMetrics` answers at the system DPI, and VCL scales the scroll bar later with its parent.
  That plain `GetSystemMetrics` answers at the system DPI: Microsoft, https://learn.microsoft.com/en-us/windows/win32/hidpi/high-dpi-desktop-application-development-on-windows : "many Win32 APIs do not have any DPI or display context so they will only return values relative to the System DPI", and its table pairs "GetSystemMetrics" with the DPI-aware "GetSystemMetricsForDpi". Never run above 96.
- LightSaber trap, removed: `GetDPI` in `FrameVCL\LightVcl.Graph.Desktop.pas` returned `Screen.PixelsPerInch`, the one number of the whole run, not the PPI of a monitor or a control. Only its unit tests called it, so the routine was deleted.
- Search: `Screen\.PixelsPerInch|LOGPIXELS[XY]|GetDpiForSystem|\bGetDPI\b|\.CurrentPPI\b` in `*.pas`.

## 4. System metrics

- Microsoft, https://learn.microsoft.com/en-us/windows/win32/api/winuser/nf-winuser-getsystemmetrics : "This API is not DPI aware, and should not be used if the calling thread is per-monitor DPI aware. For the DPI-aware version of this API, see GetSystemMetricsForDPI."
- `TControl.GetSystemMetrics(nIndex)` (`Vcl.Controls.pas:9151-9154`, public and virtual, `:2090`) calls the routine `GetSystemMetricsForWindow` (`:3531-3538`).
  That routine calls `GetSystemMetricsForDPI(nIndex, GetDPIForWindow(AHandle))` only when the control has a window and the window is per-monitor v2 (`CheckPerMonitorV2SupportForWindow`, `:3525-3529`); otherwise it calls plain `GetSystemMetrics`. Source.
  So before the control has a window, `Control.GetSystemMetrics` gives the plain value too.
- Inside a method of a `TControl` descendant, a bare `GetSystemMetrics(...)` binds to the class's own method, not to `Winapi.Windows.GetSystemMetrics`.
  Embarcadero, https://docwiki.embarcadero.com/RADStudio/Athens/en/Declarations_and_Statements_(Delphi) : the class scope "also includes descendants of the class and the blocks of all methods in the class and its descendants", and "the inner declaration takes precedence over the outer one". No compiler probe was run.
  In a plain routine (no class), the bare name is the Windows routine: write `Control.GetSystemMetrics(...)`.
- Only the size metrics matter (`SM_CX...`, `SM_CY...`); a yes/no metric such as `SM_REMOTESESSION` has no size, so it cannot depend on the PPI. Reasoning from the Microsoft quote above; never run.
- Search: `\bGetSystemMetrics\s*\(\s*SM_C[XY]` in `*.pas`. For each hit: is it inside a method of a control, and does that control have a window at that moment?

## 5. Fonts

- `TFont.Assign` when the two fonts have different `PixelsPerInch` (`Vcl.Graphics.pas:2641-2656`). Source only:
  - The target becomes "DPI-related" when the source is (`:2643-2644`); VCL marks a font DPI-related when it scales it (`TFont.ChangeScale`, `:2581`).
  - Only when neither font is DPI-related, or the source is a screen font, does the target keep its own PPI and take the point size (`:2646-2647`, `:2655-2656`): the pixel height is then calculated at the target's PPI.
  - In every other case the target takes the source's `PixelsPerInch` and its font resource (`:2649`, `:2652`): the same point size, the same pixel height, and `Font.PixelsPerInch` then reports the source's PPI, not the PPI of the control that owns the target font.
  - So `Control.Font:= OtherForm.Font` between forms at different PPI can leave a control with a font sized for the other form until VCL scales it again. Never run.
- `Canvas.Font:= Control.Font` gives the canvas the control's PPI and pixel height when VCL has scaled the control (the case above), so a text measured on that canvas has the control's size. This is what the check-box fix of section 3 relies on.
- A top-level form with `ParentFont = True` still gets its font scaled at run time: `ScaleForPPIRect` calls `Font.ChangeScale` in the `ParentFont` branch when `Parent = nil` (`Vcl.Forms.pas:5794-5797`). Source; `[UNVERIFIED]` by a run above 96.
  Embarcadero's warning, https://docwiki.embarcadero.com/RADStudio/Athens/en/High_DPI : "When designing forms that will run at High DPI, do not turn ParentFont to True for a form." It stands in the section about the form designer.
- A text drawn into a bitmap with `Font.Size` (points) gets its pixel height from the PPI of the bitmap's canvas font. Measured at 96: the canvas font of a fresh `TBitmap` had `PixelsPerInch` 96, `Size` 9 = `Height` -12.
  A fresh `TFont` takes `ScreenLogPixels` (`Vcl.Graphics.pas:2555`), so that text follows the screen DC, not the monitor of any window. `[UNVERIFIED]` above 96.
- Search: `Font\.Height\s*:=\s*-?\d+`, `\.Font\s*:=`, `Font\.Assign\(` in `*.pas`.

## 6. Image lists and toolbars

- A plain `TImageList` never changes its size for a PPI: `TCustomImageList.SetScaled` (`Vcl.ImgList.pas:405-411`) only stores the flag and calls `Change`. Source; Simulated: 16 px pictures stayed 16 px at 144.
- `TCustomImageList.SetSize` (`:737-753`) calls `Clear` (`:747`) when the size changes: a resize empties the list. Source. Every picture must then be drawn again (from SVG, for example) or copied out before the resize.
- `TVirtualImageList` follows its form: it subscribes to `TChangeScaleMessage` (`Vcl.VirtualImageList.pas:546`), and `TVirtualImageList.DPIChangedMessageHandler` (`:961-976`) resizes it when the message comes from its `Owner`, with `FScaling` True around `SetSize`. Source.
- The way used for a plain `TImageList`, Simulated (16 px pictures became 24 at 144 and 32 at 192):
  - one display list per top-level form, owned by that form, because two forms on monitors with different scales need two sizes;
  - the form subscribes to `TChangeScaleMessage`, ignores a message whose `Sender` is not the form itself, and rebuilds its list at `MulDiv(16, M, 96)`;
  - `FormCreate` builds the list at the form's `PixelsPerInch`, because a form loaded on a scaled monitor is already scaled before `OnCreate` (section 2.1);
  - `FormDestroy` unsubscribes first.
- `TChangeScaleMessage` arrives before VCL scales the controls: `ScaleForPPIRect` sends it (`Vcl.Forms.pas:5719`) before `ScaleControlsForDpi` (`:5723`). Source.
- Trap, the toolbar scaled twice: `TToolBar.ImageListChange` (`Vcl.ComCtrls.pas:25106-25111`) rebuilds the buttons when its image list changes, unless the list's `Scaling` is True.
  The rebuild reads back the button size Windows allows (`GetButtonSize`, `:24385-24386`), larger for larger pictures. Then `TToolBar.ChangeScale` multiplies that raised size again (`:25505-25506`).
  Simulated: `ButtonHeight` 24 at 96 became 45 at 144 (expected 36), and 30 back at 96; after a trip 144, 192, 96 it was 57, 76 and 38.
  Fix: set the list's `Scaling` to True while the `TChangeScaleMessage` listener rebuilds it, as `TVirtualImageList` does. The property `Scaling` is read-only and the field `FScaling` is protected (`Vcl.ImgList.pas:124`, `:196`), so an access class sets it. After the fix: 24, 36, 48, and 24 back at 96.
- Trap: `TToolBar.SetImages` (`Vcl.ComCtrls.pas:25119-25151`) rebuilds the buttons without reading `Scaling`.
  So when a toolbar moves to a form at another PPI, assign `Images` AFTER `Parent :=`. Simulated: 45 when assigned before, 36 after.
- Search: `:\s*TImageList\b` in `*.pas` and `*.dfm`; `\.SetSize\(`; `\bImages\s*:=`; `TChangeScaleMessage`.

## 7. Traps of single controls

- `TToggleSwitch` with `AutoSize`: `TCustomToggleSwitch.ChangeScale` (`Vcl.WinXCtrls.pas:1512-1521`) scales the switch after the inherited call and never sizes the control again, so its state text ("Off") is cut or gone at 144 and 192.
  Simulated: width 81 at 144 with a 75 px switch ("Off" gone). Fix: a descendant whose `ChangeScale` calls `inherited`, then `AdjustBounds`: 103 at 144, 136 at 192, 73 back at 96.
  Which `AdjustBounds` call inside the inherited `ChangeScale` used the old switch width: `[UNVERIFIED]`, inferred from the widths.
- `TCustomGrid.ChangeScale` writes the fields `FDefaultColWidth` and `FDefaultRowHeight` (`Vcl.Grids.pas:1784`, `:1793`), so the setters `SetDefaultColWidth` and `SetDefaultRowHeight` do not run. Code that copies `DefaultColWidth` somewhere else is not told about a scale. Source.
  A grid that holds widths per column is different: `ChangeScale` assigns `ColWidths[I]` (`:1791`), and that setter calls `ColWidthsChanged` (`TCustomGrid.SetColWidths`, `:4948`). Source.
  And a user setting written into `DefaultColWidth` at start replaces the scaled DFM value with an unscaled one. Source (the order of section 2.1).
- An `AutoSize` panel resizes itself only while it is showing: `TWinControl.AlignControls` calls `DoAdjustSize` only `if Showing` (`Vcl.Controls.pas:10047-10048`, `:10065-10066`).
  So a hidden panel keeps its width while its children grow; a layout check reports them outside it, and they fit once the panel is shown. Simulated.
- `TWinControl.AlignControl` exits when the control has no window (`Vcl.Controls.pas:10073`). A layout check of a hidden form must create the windows first. Source.
- `TPageControl.ChangeActivePage` sets `Visible` to False on the sheet it leaves (`Vcl.ComCtrls.pas:6917`, `:6926`). A check that skips hidden controls must not count an inactive tab sheet as hidden. Source.
- `TRadioButton` unchecks only the radio buttons that have the same `Parent` (`TRadioButton.SetChecked`, local `TurnSiblingsOff`, `Vcl.StdCtrls.pas:7017-7031`). Moving one radio button into a panel takes it out of its group. Source.
- A caption padded with spaces to leave room for a control placed over the gap ("Don't accept images smaller than [spaces] KB", a number box over the spaces): the text and the control do not grow alike, so they overlap at 144 and 192, and in a translation at any PPI.
  Fix used: the parts as separate controls in a `TPanel` (`BevelOuter = bvNone`, children `Align = alLeft`, labels `AutoSize` with `Layout = tlCenter`). For a radio button (which must keep its parent, see above): the radio text ends before the control, and a separate label holds the rest. Simulated: no overlap at 144 and 192.
  Search: `[^\s'] {3,}[^\s']` in `*.dfm` (a gap of 3 or more spaces inside a text). It also finds a caption with an apostrophe (the DFM writes it as `'Don'#39't ...'`), and a caption that the DFM splits over two lines when the whole gap stands on one of them.
- Search: `:\s*TToggleSwitch\b` in `*.dfm` and `*.pas` (the `TToggleSwitch` trap at the top of this section); for each hit, is `AutoSize` True?

## 8. `ScaleForPPI` on a form whose size was set at run time

- Assigning `Width` or `Height` at run time adds `sfWidth` / `sfHeight` to `ScalingFlags` (`TControl.SetWidth`, `TControl.SetHeight`, `Vcl.Controls.pas:6350-6364`).
  LightSaber's form restore assigns them on every start of a resizable form with a saved size (`TIniFileApp.ReadCtrlPos`, `FrameVCL\LightVcl.Common.IniFile.pas:369-370`, `:375`). Source.
- Two lines of the VCL source clear these flags: `TCustomForm.ScaleForCurrentDPI` (`ScalingFlags := []`, `Vcl.Forms.pas:5883`) and `TControl.ChangeScale` (`FScalingFlags := []`, `Vcl.Controls.pas:6725`).
  `TCustomForm.ChangeScale` (`Vcl.Forms.pas:6059-6088`) replaces the second without calling it, so for a form only `ScaleForCurrentDPI` clears them, at each call: from `Loaded`, `CreateScaledNew`, `SetParent(nil)` (`:5575`, `:5484`, `:6312`) or user code. Flags set after the load stay until the next such call. Source.
- With a flag set, `ScaleForPPIRect` without a rectangle (the path of `ScaleForPPI`) scales the private `FClientWidth` / `FClientHeight` (`:5742-5762`).
  These hold the DFM client size, because `TCustomForm.SetClientWidth` writes them only while the DFM is read or in the designer (`:6231-6243`).
  So `ScaleForPPI` scales the DFM size, not the current size. Simulated: a form 617 px wide became 1093 at 144 (the DFM client width 719 x 1.5, plus the frame), and 733 back at 96 (the DFM size).
- `ScaleForPPI` with the PPI the form already has takes the `else` branch (`:5813-5814`), which sets the client size back to `FClientWidth` / `FClientHeight`: the form jumps to its DFM size. Simulated.
- Without `sfWidth` / `sfHeight`, a form with `AutoScroll` or a scroll bar range gets no client size scaled (`:5764`; `IsClientSizeStored` is `not IsFormSizeStored`, `:6100-6108`), except an MDI child with `AutoScroll`, which is scaled. With a flag set, the branch above (`:5742`) runs first, whatever `AutoScroll` is. Source.
- A real change of monitor is not affected: `TCustomForm.WMDpiChanged` passes the rectangle Windows suggests (`ScaleForPPIRect(Message.YDpi, Message.ScaledRect)`, `:9316`), and that rectangle goes to `SetBounds` (`:5784`). Source.
- The way used in the simulating code: do nothing when the PPI is the same; otherwise save the client size, remove `sfWidth` and `sfHeight` (protected: an access class), call `ScaleForPPI`, then set the client size to `MulDiv(saved, NewPPI, OldPPI)`. Simulated: client width 603, 905 at 144, 603 back at 96.
- Each scale rounds the child controls (`MulDiv`): a scale up and down lost 2 px of width, and a check after five earlier scalings in one run found one fault more than the same check on a fresh start. Simulated.
- Windows keeps a window about as large as the screen at most: at 192 on a 1200 px high screen the height was cut, and the way back to 96 started from the cut size. Simulated.
- Search: `\.ScaleForPPI\(` in `*.pas`.

## 9. `WM_DPICHANGED`, and windows that must not scale

- `TCustomForm.WMDpiChanged` (`Vcl.Forms.pas:9302-9320`) rescales a `Scaled` form to `Message.YDpi`, in the rectangle Windows suggests, then sets `PixelsPerInch`. Source.
  It has no test for a top-level window: a `Scaled` form that is the child of another window is rescaled too, if Windows sends it the message. Whether Windows sends `WM_DPICHANGED` to such a child window: `[UNVERIFIED]`.
  A form with `Scaled = False` is not rescaled (`:9304`, `:9312`).
- The form events around it: `OnBeforeMonitorDpiChanged` and `OnAfterMonitorDpiChanged` (called at `:9314` and `:9319`). Source.
- Microsoft, https://learn.microsoft.com/en-us/windows/win32/hidpi/wm-dpichanged : "It may be received on certain DPI changes if your top-level window or process is running as DPI unaware or system DPI aware, but in those situations it can be safely ignored." VCL does not ignore it.
- No VCL control handles `WM_DPICHANGED_AFTERPARENT`. The only VCL line that names it (Grep of `source\vcl\`) is `TCustomRichEdit.WMSetFont` (`Vcl.ComCtrls.pas:15940-15943`), which sends it to the rich edit's own window after a font change. Source.
  Microsoft, https://learn.microsoft.com/en-us/windows/win32/hidpi/wm-dpichanged-afterparent : "This message is only sent when the top-level window has a DPI awareness context of PMv2." and "There is no default handling of this message in DefWindowProc."
- A window that must keep physical pixels (a window behind the desktop icons, a bitmap the size of a monitor) gets `Scaled = False`: VCL then scales it neither at load nor on `WM_DPICHANGED`. Simulated: `ScaleForPPI(144)` on such a form left `PixelsPerInch` at 96 and the size unchanged.
- Search: `WM_DPICHANGED|OnAfterMonitorDpiChanged|OnBeforeMonitorDpiChanged` in `*.pas`.
  Also read every form that the search of section 1.2 finds (a window placed into a window of another process): such a form usually must keep physical pixels, so check that its DFM has `Scaled = False`.

## 10. Seeing 144 and 192 PPI on a 96 PPI monitor

- `TControl.ScaleForPPI` is public (`Vcl.Controls.pas:2031`). `Form.ScaleForPPI(144)` gives the client layout VCL makes at 150 %. Use the size-keeping way of section 8.
- What it does not show:
  - the caption bar and the frame: Windows draws them at the monitor's PPI (measured: the frame stayed 14 px wide and 55 px high);
  - the menu bar text, scroll bars, system metrics, theme parts, and the real look of the fonts;
  - `CurrentPPI`, which stays 96 (section 3).
- It multiplies every number a control holds at that moment, so it cannot show the fault of section 2.2: a number set in code after `Parent :=` is scaled by the simulation like any other.
  The proof of section 2.2 is the order of creation, or a control created after the simulated scale.
- A form that exists only inside a modal call (built with `CreateNew` and shown with `ShowModal`) cannot be reached by a simulation started before it exists.
- The layout check that found the faults of this file looks at each form at 96, 144 and 192 PPI and lists:
  - a control more than 2 px outside its parent's client area (a parent of type `TScrollBox` is skipped);
  - two visible siblings that overlap by more than 2 x 2 px (two `TTabSheet` siblings are skipped);
  - a label without `AutoSize` whose text is wider (with `WordWrap`, taller) than the label;
  - a check box, radio button or button whose text plus box (17 px at 96) or margins (8 px) is wider than the control.
  It measures the text with `GetTextExtentPoint32` / `DrawText` on a screen DC, with the control's own `Font.Handle`.
  Before it measures, it creates the windows of every control (section 7) and calls `Realign` from the form down.
  A fault already present at 96 is listed as old; only the new ones at 144 and 192 are HiDPI faults.
  A control inside a hidden parent is listed but not counted; an inactive tab sheet does not count as hidden (section 7).
- Run such a check on a fresh start of the program (section 8, rounding), from the form's current size (section 8), and restore the saved settings afterwards (section 3, `WriteCtrlPos`).
