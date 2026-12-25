UNIT LightVcl.Visual.AppDataForm;

{=============================================================================================================
   2026.12.25
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Motivation - Where to initialize own code?

      VCL forms offer no good place where to execute your initialization/finalization code.
      OnCreate is too early, and OnShow may never be called (or called too late) or called multiple times.

      TLightForm, in conjunction with TAppData, gives you two methods that are guaranteed to run:
      TMyForm = class(TLightForm)
          protected
            procedure FormPostInitialize; override; // Called after the main form was fully initialized.
            procedure FormPreRelease;     override;
         end;



   How to use it

      Change the declaration of your form from TForm to TLightForm.
      Optionally, if you want to execute your own initialization code, override FormPostInitialize (don't forget to call inherited).

      uses LightVcl.Visual.AppDataForm;
      Type
        TYourForm = class(TLightForm)
        protected
        public
          procedure FormPostInitialize;  override;    // Optional
        end;

       procedure TYourForm.FormPostInitialize;
       begin
         inherited FormPostInitialize;

         // Initialize your own code here
       end;

--------------------------------------------------------------------------------------------------------------

  Extra features

      FormPreRelease

         Optionally you can use the FormPreRelease event to execute your code on application shutdown.
         Unlike other events, FormPreRelease is guaranteed to be called once and only once!
         Exception: when FormPreRelease (or SaveForm) raises, the close is canceled and the form stays open. The next close of the user runs FormPreRelease again, so write it to survive a second call after a failed first one.

         Execution order: FormPreRelease -> FormClose -> FormDestroy

      Self saving forms

         Using SaveForm/LoadForm, a form can save its status (including checkboxes/radio buttons/etc on it) to disk on shutdown and resume exactly from where it left on application startup.

         LoadForm is automatically called by TAppData.CreateForm(). Therefore, you must create all your forms with this method.
         The TLightForm.SaveForm is called automatically every time the form closes. A form that is only hidden on close can be shown and closed again: SaveForm then runs again, FormPreRelease does not.

         Override SaveForm/LoadForm if you want to do your own loading/saving (in this case, don't call inherited)!

      Borrowed controls

         To show a control of another form on this form, call BorrowControl(OtherForm.Panel, NewParent) instead of setting Panel.Parent.
         The control goes back to its own form automatically, before this form's OnDestroy runs.
         Setting Parent directly crashes at shutdown when OnDestroy frees the other form. See BorrowControl in the implementation.

=============================================================================================================}

INTERFACE

USES
  Winapi.Windows, Winapi.Messages,
  System.SysUtils, System.Classes, System.IniFiles, Vcl.Controls, Vcl.Forms,
  LightCore.AppData, LightVcl.Common.Dialogs, LightVcl.Common.CenterControl, LightVcl.Common.IniFile;

CONST
  WM_POSTINIT = WM_APP + 745;   // LEGACY trigger for the post-init step. Nothing in LightSaber posts it any more (see SchedulePostInitialize); kept public because an application might. Both routes run RunPostInitialize, and it executes only once.
  {$IFDEF AUTOPILOT}
  WM_AUTOPILOT_UNGATE = WM_APP + 746;   // Posted by TLightForm.DoShow to drop WS_EX_NOACTIVATE once the window is on screen. See TLightForm.CreateParams.
  {$ENDIF}

TYPE
  TLightForm = class(TForm)
  private type
    TBorrowedControl = record
      Control: TControl;       { A control of another form, shown on this form }
      Home   : TWinControl;    { Its parent before BorrowControl moved it: it goes back there before this form is destroyed }
    end;
  private
    FBorrowed: array of TBorrowedControl;   { Filled by BorrowControl, emptied by returnBorrowedControls. Notification drops an entry whose control or home is freed. }
    FCloseOnEscape: Boolean;
    FAutoSaveForm: TAutoState;
    FPreReleaseRuns: Boolean;    { TRUE while FormPreRelease runs, until saveAtShutdown saves the form in the middle of it }
    FPreReleaseDone: Boolean;    { TRUE once FormPreRelease and the SaveForm after it have worked. FFormSaved becomes FALSE again when the form is shown or closed again, this one never: a descendant counts on "once" }
    FPostInitDone: Boolean;      { RunPostInitialize must execute exactly once, no matter which of the two triggers arrives (the queued entry, or a legacy WM_POSTINIT posted by an application). }
    class VAR FQueryEndSessionDepth: Integer;   { Above 0 while a TLightForm answers WM_QUERYENDSESSION. One counter for all forms: an MDI main form calls the CloseQuery of each child from inside its own answer. }
    procedure WMPostInit(var Msg: TMessage); message WM_POSTINIT;
    procedure QueuedPostInitialize;   { Deferred from SchedulePostInitialize via ForceQueue. A NAMED method (not an anonymous block) so DoDestroy can cancel the pending entry with TThread.RemoveQueuedEvents - which matches on the method. An anonymous TThreadProcedure cannot be removed, and the entry holds Self, so a form freed before the queue drains would be dereferenced (use-after-free). }
    procedure RunPostInitialize;
    procedure returnBorrowedControls;
  protected
    FFormSaved: Boolean;         { TRUE once saveBeforeExit has FULLY run (set only after FormPreRelease and SaveForm returned without an exception). The next show or close of the form sets it back to FALSE, so the form is saved again; FormPreRelease does not run again then (FPreReleaseDone). FFormSaved is always FALSE while FormPreRelease runs, so it cannot gate one-time cleanup there: when SaveForm raises after FormPreRelease returned, FFormSaved stays FALSE and the next close of the user runs FormPreRelease again. So an override of FormPreRelease only saves; it frees its objects in Destroy. }
    FSavingInProgress: Boolean; { TRUE while saveBeforeExit works — separate reentrancy guard so a second Close arriving while FormPreRelease/SaveForm pump messages (e.g. a confirmation dialog) cannot re-enter and run FormPreRelease twice. Cannot reuse FFormSaved for this: it must stay FALSE until FormPreRelease returns (see above). }
    FSaveFailed: Boolean;       { TRUE after FormPreRelease or SaveForm raised. The automatic calls (SaveAllForms, DoDestroy) then do not try again, so a save that keeps failing cannot raise inside a destructor. A close of the user (CloseQuery) clears it and tries again. }
    procedure Loaded; override;
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;

    procedure DoShow; override;

    {$IFDEF AUTOPILOT}
    procedure CreateParams(VAR Params: TCreateParams); override;   // Autopilot builds only: bring the startup window up WITHOUT taking the keyboard focus. See the implementation.
    procedure SetZOrder(TopMost: Boolean); override;   // Autopilot builds only: BringToFront must not activate while the startup gate is up
    procedure WMAutopilotUnGate(VAR Msg: TMessage); message WM_AUTOPILOT_UNGATE;
    {$ENDIF}

    procedure DoDestroy; override;
    procedure DoClose(VAR Action: TCloseAction); override;
    procedure CMDialogKey(VAR Msg: TCMDialogKey); message CM_DIALOGKEY;   { Escape closes the form when CloseOnEscape is TRUE. See the implementation. }
    procedure WMQueryEndSession(VAR Msg: TWMQueryEndSession); message WM_QUERYENDSESSION;  { Windows only asks whether the session may end: the form answers, but saves nothing and does not run FormPreRelease, because the logoff can still be canceled. }
    procedure WMEndSession(VAR Msg: TWMEndSession); message WM_ENDSESSION;  { Windows logoff/shutdown: saves every form of the program, but only when Msg.EndSession is TRUE (a canceled logoff must not save). }
  public
    constructor Create(AOwner: TComponent; AutoSaveForm: TAutoState); reintroduce; overload; virtual;
    function  CloseQuery: boolean; override;

    procedure SchedulePostInitialize;        // Queue FormPostInitialize to run once the message loop is pumping. Called by TAppData.CreateMainForm. See the implementation for why this is NOT a posted window message.
    procedure FormPostInitialize; virtual;   // Takes place after the form was fully created
    procedure FormPreRelease; virtual;       // Takes place before the form is destroyed. Called once, unless it or SaveForm raises: then the next close of the user calls it again. So an override only saves here and frees its objects in Destroy.
    procedure saveAtShutdown;                // As saveBeforeExit, but also saves a form whose FormPreRelease still runs, for example while it shows a question. Called by TAppData.SaveAllForms.
    procedure saveBeforeExit;                // Idempotent (FFormSaved guard). Public so TAppData.Destroy can save all still-open forms while AppData is alive — Application-owned forms are otherwise destroyed AFTER AppData's finalization (in Vcl.Forms' finalization).

    procedure LoadForm; virtual;
    procedure SaveForm; virtual;

    procedure MainFormCaption(const Caption: string);
    procedure BorrowControl(Control: TControl; NewParent: TWinControl);   // Show a control of another form on this form. It goes back to its own form before this form is destroyed. See the implementation.
  published
    property AutoState: TAutoState   read FAutoSaveForm   write FAutoSaveForm;
    property CloseOnEscape: Boolean  read FCloseOnEscape  write FCloseOnEscape;    // Close this form when the Esc key is pressed
  end;


IMPLEMENTATION
USES
  Vcl.StdCtrls,
  LightVcl.Visual.AppData, LightVcl.Visual.INIFile;


constructor TLightForm.Create(AOwner: TComponent; AutoSaveForm: TAutoState);
begin
  inherited Create(AOwner);

  ScreenSnap:= TRUE;
  Position  := poDesigned;  // Without this we cannot restore form's position on screen!
  Showhint  := TRUE;
  FFormSaved:= FALSE;
  FSavingInProgress:= FALSE;
  FSaveFailed:= FALSE;

  FAutoSaveForm := AutoSaveForm; // Default value. Can be overriden by AppData.CreateForm
end;


{ Centers the form on the main form's monitor after DFM streaming completes.
  This provides a sensible default position for all TLightForm descendants.
  For forms created via AppData.CreateForm, LoadForm will override this with the saved position. }
procedure TLightForm.Loaded;
begin
  inherited;
  if (Application.MainForm <> NIL) 
  AND (Self <> Application.MainForm)
  then CenterFormOnMainFormMonitor(Self);
end;


{$IFDEF AUTOPILOT}
{ AUTOPILOT builds only.
  Not reachable in Release - the symbol is set in the Debug configuration only.

  Problem: Claude launches the app and drives it over the Autopilot bridge while the user keeps typing somewhere else.
  A normal startup ACTIVATES the new window, so his next keystrokes land in our app.

  WS_EX_NOACTIVATE is the only thing that stops it, and it must be present on the handle BEFORE the window is first shown - which is why this sits in CreateParams and not in the bridge: TAppData.CreateMainForm shows the form itself, and StartBridge only runs after CreateMainForm returns, when the focus is already gone.

  The flag makes the window unusable BY HAND (Microsoft: "does not become the foreground window when the user clicks it"), so UnGateStartupWindows takes it back off at the very end of the post-init step.
  That is the whole add/remove dance: set at handle creation, cleared when startup is over.

  Deliberately NOT adding WS_EX_APPWINDOW next to it.
  Microsoft says a WS_EX_NOACTIVATE window stays off the taskbar "by default", but TCustomForm.CreateParams already sets WS_EX_APPWINDOW when the form owns the taskbar button; forcing it here would give a MainFormOnTaskbar=FALSE app a SECOND taskbar button beside the TApplication one.
  https://learn.microsoft.com/en-us/windows/win32/winmsg/extended-window-styles }


{ Is the startup gate still up?

  NOT simply AppData.Initializing.
  RunPostInitialize calls EndInitialization BEFORE FormPostInitialize, so any window a form opens from its own startup code is created with Initializing already FALSE and would be left ungated - a splash screen, a first-run wizard, an EULA box.
  (Not measured on a real splash: the template's never showed during these runs. The reasoning is from the call order, which IS verified - see RunPostInitialize below.)

  So the gate's lifetime is read off the main form's own window instead: it carries WS_EX_NOACTIVATE from its CreateParams until UnGateStartupWindows clears it, which is the exact span we want.
  No flag variable to keep in sync, and nothing global. }
function StartupGateActive: Boolean;
begin
  if (AppData <> NIL) AND AppData.Initializing
  then EXIT(TRUE);                        // the main form's own handle is being created; MainForm is still NIL

  Result:= (Application.MainForm <> NIL)
       AND Application.MainForm.HandleAllocated
       AND ((GetWindowLong(Application.MainForm.Handle, GWL_EXSTYLE) AND WS_EX_NOACTIVATE) <> 0);
end;


procedure TLightForm.CreateParams(VAR Params: TCreateParams);
begin
  inherited CreateParams(Params);

  if NOT StartupGateActive then EXIT;

  Params.ExStyle:= Params.ExStyle OR WS_EX_NOACTIVATE;

  { The forms are not the whole story.
    With MainFormOnTaskbar=FALSE the TApplication proxy window owns the taskbar button, and TCustomForm.CreateParams has just stripped WS_EX_TOOLWINDOW off it (Vcl.Forms.pas) - so it is a plain, activatable window, and THAT is what takes the foreground.
    Measured on Demo\VCL\Template App Full: both forms came up with WS_EX_NOACTIVATE and the app still stole the focus, through TApplication (exstyle 0x00040100).

    The RTL only protects that window in the OTHER configuration: TApplication.CreateForm and TApplication.UpdateVisible both add WS_EX_NOACTIVATE to it, but each guards on MainFormOnTaskBar (both in Vcl.Forms.pas).
    So we add it exactly where the RTL does not, and UnGateStartupWindows clears it again under the same condition - never touching the flag the RTL owns. }
  if NOT Application.MainFormOnTaskbar
  AND (Application.Handle <> 0)
  then SetWindowLong(Application.Handle, GWL_EXSTYLE, GetWindowLong(Application.Handle, GWL_EXSTYLE) OR WS_EX_NOACTIVATE);
end;


{ The gate has a hole that WS_EX_NOACTIVATE cannot plug on its own, so this closes it.

  TCustomForm.Show ends in BringToFront, and TWinControl.SetZOrder raises the window with SetWindowPos(WindowHandle, HWND_TOP, 0,0,0,0, SWP_NOMOVE + SWP_NOSIZE) - note the MISSING SWP_NOACTIVATE (TWinControl.SetZOrder in Vcl.Controls.pas).
  That is a request to ACTIVATE, and measurement says it goes straight through WS_EX_NOACTIVATE: startup code that calls MainForm.Show a SECOND time - the LightSaber template does, from LateInitialization - took the foreground with every window correctly gated.

  While the gate is up we simply do not raise.
  Nothing is lost: the window is already on top from its own show, and the raise is restored the moment startup ends.
  Only the TopMost direction is skipped; SendToBack still works. }
procedure TLightForm.SetZOrder(TopMost: Boolean);
begin
  if TopMost
  AND StartupGateActive then EXIT;

  inherited SetZOrder(TopMost);
end;


{ Lifts the gate off every window that could be carrying it, and off the TApplication proxy.

  The gate lasts for the WHOLE initialization, not just until the first show, and that is a measured requirement rather than caution.
  Demo\VCL\Template App Full calls MainForm.Show a second time from LateInitialization (uInitialization.pas), and TCustomForm.Show ends in BringToFront -> SetZOrder -> SetWindowPos WITHOUT SWP_NOACTIVATE (TWinControl.SetZOrder in Vcl.Controls.pas), which activates.
  Ungating at the first show let exactly that call steal the focus back - measured, FOCUS: STOLEN, with the harness naming TMainForm as the thief.
  The SetZOrder override above is the other half of that answer.

  Only TLightForm instances are touched - they are the only ones CreateParams gates.
  A form that deliberately wants WS_EX_NOACTIVATE for its own reasons is left alone.

  Nothing here can rescue an app that calls SetForegroundWindow (TApplication.BringToFront does, in Vcl.Forms.pas).
  Microsoft documents that as the sanctioned way to activate a WS_EX_NOACTIVATE window, so it wins over any ex-style.
  That is an app-level decision, not something the gate can undo. }
procedure UnGateStartupWindows;
VAR i: Integer;
begin
  for i:= 0 to Screen.FormCount-1 do
    if (Screen.Forms[i] is TLightForm)
    AND Screen.Forms[i].HandleAllocated
    then SetWindowLong(Screen.Forms[i].Handle, GWL_EXSTYLE, GetWindowLong(Screen.Forms[i].Handle, GWL_EXSTYLE) AND NOT WS_EX_NOACTIVATE);

  { Undo the TApplication half under exactly the condition that added it, and never otherwise: with MainFormOnTaskbar=TRUE the flag on that window belongs to the RTL, which puts it there on purpose and expects it to stay.
    With FALSE the taskbar button IS that window, and a WS_EX_NOACTIVATE window does not come to the front when clicked - leaving it on would kill the taskbar button. }
  if NOT Application.MainFormOnTaskbar
  AND (Application.Handle <> 0)
  then SetWindowLong(Application.Handle, GWL_EXSTYLE, GetWindowLong(Application.Handle, GWL_EXSTYLE) AND NOT WS_EX_NOACTIVATE);
end;


{ Put the startup window directly BELOW the window the user is working in, without activating it.

  WHY THIS EXISTS. The show itself puts the window on top.
  A form is not shown by TWinControl.CMShowingChanged (the one that passes SWP_NOZORDER): TCustomForm.CMShowingChanged replaces it without calling inherited, and shows the window with ShowWindow(Handle, SW_SHOWNORMAL) (TCustomForm.CMShowingChanged in Vcl.Forms.pas). That show raises the window to the top of the non-topmost stack.
  The SetZOrder override above blocks only the SECOND raise, the BringToFront at the end of TCustomForm.Show.
  So the window comes up OVER whatever the user was working in - it just does not take the keyboard.

  This is why the placement runs AFTER the show, at the end of RunPostInitialize, and not earlier.
  Measured 2026-10-06: the same placement done in DoShow, while the window was still hidden, did work at that moment, but the show then raised the window again - it landed two positions ABOVE the user's window on 6 of 6 launches.
  Evidence: c:\Projects\Projects AI\Autopilot for Delphi\Issues\No focus steal\COUNTER-ANALYSIS - z-order fix 2026-10-06.md

  Measured 2026-09-01 on Demo\VCL\Template App Full, with charmap.exe freshly launched and holding the foreground: the window landed TWO positions ABOVE the active window on 5 of 5 launches, with the foreground correctly left alone every time.
  Harness: Autopilot for Delphi\Issues\No focus steal\Measure-LaunchPlacement.ps1.

  That is the whole reported complaint, and it also explains the "and it STAYS on top" half: clicking a window that is ALREADY active moves nothing in the z-order, so the user cannot get their own window back above ours without first clicking ours and then clicking back.

  SetWindowPos's hWndInsertAfter is documented as "a handle to the window to PRECEDE the positioned window in the Z order", so passing the foreground window puts us directly beneath it.
  SWP_NOACTIVATE leaves the keyboard where it is, which is the entire point of the gate.
  https://learn.microsoft.com/en-us/windows/win32/api/winuser/nf-winuser-setwindowpos }
{ Is this window the desktop or the taskbar?
  Those are the two anchors that must never be used - see the comment at the call site in PlaceBeneathForegroundWindow. }
function IsDesktopOrTaskbar(AWnd: HWND): Boolean;
VAR
  Buf: array[0..63] of Char;   // not named ClassName: that would shadow TObject.ClassName
  Cls: String;
begin
  if GetClassName(AWnd, Buf, Length(Buf)) <= 0 then EXIT(FALSE);

  Cls:= PChar(@Buf[0]);   // GetClassName null-terminates, so the PChar assignment stops at the null

  Result:= SameText(Cls, 'Progman')          // the desktop
        OR SameText(Cls, 'WorkerW')          // the desktop again, when a wallpaper host is present
        OR SameText(Cls, 'Shell_TrayWnd');   // the taskbar
end;


procedure PlaceBeneathForegroundWindow(AForm: TCustomForm);
VAR
  Fg: HWND;
  FgProcId: DWORD;
begin
  if (AForm = NIL) OR NOT AForm.HandleAllocated then EXIT;

  { Never place a form that is itself TOPMOST (the program set "stay on top" in FormPostInitialize).
    SetWindowPos with a non-topmost window as hWndInsertAfter removes WS_EX_TOPMOST from our form: measured in Pixel Ruler, topmost FALSE with the AUTOPILOT define, TRUE without it. }
  if (GetWindowLong(AForm.Handle, GWL_EXSTYLE) AND WS_EX_TOPMOST) <> 0 then EXIT;

  { Never place while a debugger runs the program.
    F9 starts the program under the IDE debugger, and the foreground window is then the IDE itself, so the placement put the program BEHIND the IDE: Gabriel saw only a taskbar button on 2026-10-06 (Debug build, maximized IDE).
    Ctrl+Shift+F9 (Run Without Debugging) attaches no debugger, so there the window is still placed beneath the IDE - Gabriel accepted that. }
  if IsDebuggerPresent then EXIT;

  Fg:= GetForegroundWindow;
  if (Fg = 0) OR (Fg = AForm.Handle) then EXIT;      // nothing to anchor to, or it is already us

  { Never anchor to one of our OWN windows.
    A splash screen, a first-run wizard or a second form of this same application is not "the window the user was working in"; inserting beneath one would push the main form under our own startup furniture. }
  FgProcId:= 0;
  GetWindowThreadProcessId(Fg, FgProcId);
  if FgProcId = GetCurrentProcessId then EXIT;

  { Never anchor to a TOPMOST window.
    Microsoft says a window becomes topmost either through HWND_TOPMOST or "by setting a window's position in the Z order so that it is above any existing topmost windows" - and slotting in directly beneath ONE topmost window does place us above every other topmost window.
    That would pin the application over everything, the exact opposite of what this procedure is for. }
  if (GetWindowLong(Fg, GWL_EXSTYLE) AND WS_EX_TOPMOST) <> 0 then EXIT;

  { Never anchor to the DESKTOP or the TASKBAR.
    This is the guard that keeps the cure from becoming the other half of the disease.
    The desktop sits at the very bottom of the z-order, so inserting beneath it would bury the application behind every open window - which is the SECOND defect recorded in "No focus steal.md": the same unchanged exe once came up at z=22 of 25, hidden behind everything.
    Trading "on top of the user's window" for "invisible" is not a fix.

    It is not a hypothetical case either: with no other program in front - the app started from a bare desktop, or from a shortcut after the user clicked the wallpaper - GetForegroundWindow returns the desktop, and that was observed during this investigation.
    'Progman' and 'WorkerW' are the two desktop window classes; 'Shell_TrayWnd' is the taskbar.
    When the anchor is one of these there is no "user window" to sit under, so leaving the placement alone is the right answer. }
  if IsDesktopOrTaskbar(Fg) then EXIT;

  SetWindowPos(AForm.Handle, Fg, 0, 0, 0, 0, SWP_NOMOVE OR SWP_NOSIZE OR SWP_NOACTIVATE);
end;


{$ENDIF}


{ Two jobs.

  A form that is only hidden on close (caHide) was saved by that close. Shown again, it can be moved and changed, so it must be saved once more.

  AUTOPILOT builds only: safety net for a window still carrying the gate after startup is over - a form whose handle was made during startup but which is first shown much later.
  TfrmRamLog is exactly that: created by getGlobalLog, shown only when someone asks for the log.

  Silent while the gate is up: during startup the flag must stay, and UnGateStartupWindows is what lifts it.
  The posted message lands one pass of the message loop later, when the window is already up. }
procedure TLightForm.DoShow;
begin
  inherited DoShow;

  FFormSaved:= FALSE;

  {$IFDEF AUTOPILOT}
  if HandleAllocated
  AND ((GetWindowLong(Handle, GWL_EXSTYLE) AND WS_EX_NOACTIVATE) <> 0)
  AND NOT StartupGateActive
  then PostMessage(Handle, WM_AUTOPILOT_UNGATE, 0, 0);
  {$ENDIF}
end;


{$IFDEF AUTOPILOT}
procedure TLightForm.WMAutopilotUnGate(var Msg: TMessage);
begin
  { Clears the WHOLE gate, not just this window's own flag.
    DoShow posts this message only once startup is over, so anything still carrying the flag at this point is a leftover - the TApplication proxy included.
    CreateParams gates that proxy, but the normal path that clears it (RunPostInitialize) requires the MAIN form to be a TLightForm.
    An application whose main form is a plain TForm would never reach that path, and a proxy left with WS_EX_NOACTIVATE has a dead taskbar button. }
  UnGateStartupWindows;
end;
{$ENDIF}


{ Queue the post-init step so it runs once the message loop is pumping.
  Called by TAppData.CreateMainForm.

  TThread.ForceQueue - NOT PostMessage(WM_POSTINIT).
  A posted message belongs to a window HANDLE, and the VCL recreates the main form's handle for several ordinary reasons: applying a VCL style, Application.MainFormOnTaskbar changing (TApplication.SetMainFormOnTaskBar does FMainForm.Perform(CM_RECREATEWND) - Vcl.Forms.pas), or any other RecreateWnd.
  The recreation DISCARDS the queued message, so FormPostInitialize never fired and the app came up half-initialized with nothing raised.

  A ForceQueue entry lives in the RTL queue, which no window owns, so no handle change can lose it.
  It is drained by CheckSynchronize, which TApplication pumps two independent ways: WM_NULL in TApplication.WndProc (Vcl.Forms.pas, woken by TApplication.WakeMainThread) and again in TApplication.Idle.
  This is also what the FMX twin already does - see LightFmx.Common.AppData.Form.pas, TLightForm.Loaded. }
procedure TLightForm.SchedulePostInitialize;
begin
  TThread.ForceQueue(NIL, QueuedPostInitialize);
end;


procedure TLightForm.QueuedPostInitialize;
begin
  RunPostInitialize;
end;


{ Legacy entry point - see the WM_POSTINIT declaration. }
procedure TLightForm.WMPostInit(var Msg: TMessage);
begin
  RunPostInitialize;
end;


{ Runs the user initialization code, deferred until the message loop pumps: by now the form has fully settled (all pending WM_SIZE/layout messages processed) before user code that might itself pump messages (e.g. a modal dialog). }
procedure TLightForm.RunPostInitialize;
begin
  if FPostInitDone then EXIT;   // Two triggers exist (queued entry + legacy WM_POSTINIT). EndInitialization and the user's code must run once.
  FPostInitDone:= TRUE;

  {$IFDEF AUTOPILOT}
  { try..finally, not a posted message: FormPostInitialize is allowed to pump (a modal dialog), and a posted ungate would then be handled in the MIDDLE of it - lifting the gate while startup is still running, which is the bug this whole block exists to avoid.
    The finally also guarantees that a raise inside FormPostInitialize cannot leave the windows unclickable. }
  try
  {$ENDIF}

  if Self = Application.MainForm
  then AppData.EndInitialization;

  // Run user initialization code
  FormPostInitialize;

  { Note: Do NOT reset StartMinim here.
    The Minimize/Restore methods manage this flag at runtime, and FormPreRelease re-syncs it before SaveSettings.
    Resetting it here caused a bug: SaveSettings would persist FALSE even when the user's "Start minimized" checkbox was checked, so the early minimize in CreateMainForm would not fire on next startup. }

  if AppData.Translator <> NIL
  then AppData.Translator.LoadTranslation(Self);

  {$IFDEF AUTOPILOT}
  finally
    if Self = Application.MainForm then
      begin
        UnGateStartupWindows;                  // startup is over - hand the windows back to the mouse
        PlaceBeneathForegroundWindow(Self);    // ...and put it where it belongs: under the user's window
      end;
  end;
  {$ENDIF}
end;


procedure TLightForm.FormPostInitialize;
begin
  // This can be overridden by the user to implement initialization after the form is ready
end;


{ Windows asks every top-level window whether the session may end. The answer comes from the VCL handler, which
  returns CloseQuery (TCustomForm.WMQueryEndSession in c:\Delphi\Delphi 13\source\vcl\Vcl.Forms.pas).
  The user, or another program, can still cancel the logoff after this question. So CloseQuery must not save while
  the counter is above 0: the form lives on after a canceled logoff, and FormPreRelease would have freed its objects.
  The save comes with WM_ENDSESSION (WMEndSession below, and TAppData.mainWindowHook).
  AppData.SessionEnding is set before OnCloseQuery runs, so the form can skip its question there. When this form refuses, the session does not end. }
procedure TLightForm.WMQueryEndSession(var Msg: TWMQueryEndSession);
begin
  Inc(FQueryEndSessionDepth);
  if AppData <> NIL
  then AppData.SessionEnding:= TRUE;
  TRY
    inherited;
  FINALLY
    Dec(FQueryEndSessionDepth);
    if (Msg.Result = 0) AND (AppData <> NIL)
    then AppData.SessionEnding:= FALSE;
  END;
end;


procedure TLightForm.WMEndSession(var Msg: TWMEndSession);
begin
  if AppData <> NIL
  then AppData.SessionEnding:= Msg.EndSession;

  if Msg.EndSession then           { Only save when the session is really ending. On a canceled logoff (EndSession=FALSE) saveBeforeExit would set FFormSaved=TRUE and suppress the real save on the later close. }
    if AppData <> NIL
    then AppData.SaveAllForms      { All forms, not only this one: when the application window gets its WM_ENDSESSION, the VCL halts the program, and the forms that were not told yet never get the message }
    else saveBeforeExit;
  inherited;
end;

procedure TLightForm.DoDestroy;
begin
  TThread.RemoveQueuedEvents(QueuedPostInitialize);   { Cancel the entry queued by SchedulePostInitialize, if it did not run yet (form freed before the message queue drained) - it holds Self. Same guard as the FMX twin. }
  returnBorrowedControls;   { Before inherited, which runs OnDestroy: OnDestroy may free the forms that own the borrowed controls. Before saveBeforeExit, so a save that raises cannot skip it. }
  saveBeforeExit;
  inherited;
end;


{-----------------------------------------------------------------------------------------------------------------------
   BORROWED CONTROLS

   BorrowControl shows a control of another form on this form: BorrowControl(frmSecondary.chkUpload, tabReceiver).
   Use it instead of setting Parent directly: returnBorrowedControls gives the control back to its old parent before this form is destroyed.

   Why the control must go back.
   The other form owns the control and frees it.
   When this form's OnDestroy frees the other form, the control dies while it still sits on this form, and ActiveControl may still point into it.
   During destruction this form is csDestroying, and TCustomForm.DefocusControl exits at once in that state (Vcl.Forms.pas), so nobody clears ActiveControl.
   A tab sheet destroyed later calls TPageControl.ChangeActivePage, which reads ActiveControl and calls ContainsControl on it (Vcl.ComCtrls.pas): an access violation on a freed object.
   Details: c:\Delphi KB\DelphiQuirks.md, section "A control borrowed from another form must go back before that form is freed".
-----------------------------------------------------------------------------------------------------------------------}
procedure TLightForm.BorrowControl(Control: TControl; NewParent: TWinControl);
VAR
  i: Integer;
  Borrowed: TBorrowedControl;
begin
  Assert(Control <> NIL, 'BorrowControl: Control is NIL!');
  Assert(NOT (Control is TCustomForm), 'BorrowControl: Control is a whole form! Borrow a panel of that form instead.');   { A form usually has no parent, so giving it back means Parent:= NIL, which turns it into a top-level window again at shutdown }
  Assert(NewParent <> NIL, 'BorrowControl: NewParent is NIL!');
  Assert(NOT (csDestroying in ComponentState), 'BorrowControl: this form is being destroyed!');
  Assert(GetParentForm(NewParent, FALSE) = Self, 'BorrowControl: NewParent must be a control of this form!');

  { A second borrow of the same control keeps its first home }
  for i:= 0 to High(FBorrowed) do
    if FBorrowed[i].Control = Control then
      begin
        Control.Parent:= NewParent;
        EXIT;
      end;

  Borrowed.Control:= Control;
  Borrowed.Home   := Control.Parent;
  Control.FreeNotification(Self);
  if Borrowed.Home <> NIL
  then Borrowed.Home.FreeNotification(Self);
  FBorrowed:= FBorrowed + [Borrowed];

  Control.Parent:= NewParent;
end;


{ Called by DoDestroy. ActiveControl is cleared first, because this form is csDestroying and nothing else clears it (see BORROWED CONTROLS above). }
procedure TLightForm.returnBorrowedControls;
VAR
  i: Integer;
  Control: TControl;
begin
  for i:= High(FBorrowed) downto 0 do
    begin
      Control:= FBorrowed[i].Control;

      if (ActiveControl <> NIL)
      AND ((ActiveControl = Control)
           OR ((Control is TWinControl) AND TWinControl(Control).ContainsControl(ActiveControl)))
      then ActiveControl:= NIL;

      Control.Parent:= FBorrowed[i].Home;
    end;

  FBorrowed:= NIL;
end;


{ Drops a borrowed control from the list when the control, or its home, is freed. }
procedure TLightForm.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited Notification(AComponent, Operation);

  if Operation = opRemove then
    for VAR i:= High(FBorrowed) downto 0 do
      if (FBorrowed[i].Control = AComponent)
      OR (FBorrowed[i].Home    = AComponent)
      then Delete(FBorrowed, i, 1);
end;

procedure TLightForm.DoClose(var Action: TCloseAction);
begin
  inherited DoClose(Action);
  if Action = TCloseAction.caFree then saveBeforeExit;
end;


function TLightForm.CloseQuery: Boolean;
begin
  { Ask FIRST (inherited fires OnCloseQuery), save only if the close is allowed.
    The old order (save first) broke vetoed closes: OnCloseQuery returning CanClose=FALSE left FFormSaved=TRUE and FormPreRelease already executed on a still-live form — so the user kept working, but the LATER real close saved nothing (stale INI) and the "guaranteed once, before release" contract of FormPreRelease was violated. }
  Result:= inherited CloseQuery;
  if Result
  AND (FQueryEndSessionDepth = 0) then  { Not while Windows only asks whether the session may end: see WMQueryEndSession }
   begin
    FSaveFailed:= FALSE;                { The user closes again after a failed save: try once more }
    FFormSaved := FALSE;                { Closed before, and maybe changed since: save again. Not only in DoShow: a form that is minimized on close is not shown again }
    saveBeforeExit;
   end;
end;


{ Runs FormPreRelease and saves the form, once. Called again it saves only a form that was shown or closed after its last save, without FormPreRelease.
  A save that raised is tried again only by the next close of the user (FSaveFailed).

  Tech details: It is enough to put SaveBeforeExit in these two places only: OnCloseQueryand & OnDestroy.
  Details: https://groups.google.com/forum/#!msg/borland.public.delphi.objectpascal/82AG0_kHonU/ft53lAjxWRMJ }
procedure TLightForm.saveBeforeExit;
begin
  if NOT FFormSaved
  AND NOT FSavingInProgress   // Reentrancy guard - see the field's declaration comment.
  AND NOT FSaveFailed         // A failed save is tried again only by a close of the user - see the field's declaration comment.
  AND NOT AppData.Initializing then
  begin
    FSavingInProgress:= TRUE;
    try
      try
        if NOT FPreReleaseDone then
         begin
          FPreReleaseRuns:= TRUE;
          try
            FormPreRelease;
          finally
            FPreReleaseRuns:= FALSE;
          end;
         end;

        if AutoState > asNone  // Give the user the option not to save the form
        then SaveForm;
        FPreReleaseDone:= TRUE; // Only here: when SaveForm raises, the next close of the user runs FormPreRelease again
        FFormSaved:= TRUE;      // Only here: after an exception the form is not saved, and the next close of the user saves it
      except
        FSaveFailed:= TRUE;
        RAISE;
      end;
    finally
      FSavingInProgress:= FALSE;
    end;
  end;
end;


{ Windows can end the session while FormPreRelease shows a question. When the application window is told first, TApplication.WndProc calls Halt,
  so FormPreRelease never returns and saveBeforeExit never reaches SaveForm.
  FormPreRelease must not start a second time inside itself, but the form can be saved at once.
  When FormPreRelease does return, saveBeforeExit saves the form again, with its last values. }
procedure TLightForm.saveAtShutdown;
begin
  if FPreReleaseRuns then
    begin
      FPreReleaseRuns:= FALSE;     { Every form that gets WM_ENDSESSION calls SaveAllForms: save here only once }
      if AutoState > asNone
      then SaveForm;
    end
  else saveBeforeExit;
end;


{ Called once, when FPreReleaseDone = False. Called again, at the next close of the user, only after it or SaveForm raised (see saveBeforeExit) }
procedure TLightForm.FormPreRelease;
begin
  // A descendant saves its own data here. Not guaranteed once: after a failed SaveForm the next close runs it again, so free objects in Destroy, not here.
end;


{ CloseOnEscape: Escape closes the form (a modal form returns mrCancel).

  Escape reaches the form as CM_DIALOGKEY, so the form's KeyPreview and OnKeyPress stay the application's own.
  TWinControl.CNKeyDown (Vcl.Controls.pas) sends CM_DIALOGKEY for Escape to the parent form of the focused control, or to the form itself when no control has the focus.
  It does not send it when the focused control wants the key itself (WM_GETDLGCODE answers DLGC_WANTALLKEYS, for example a TMemo with WantReturns), so Escape does not close the form from such a control.

  inherited first: TCustomForm.CMDialogKey broadcasts the message to the controls, so a button with Cancel = TRUE takes Escape before we do (TCustomButton.CMDialogKey in Vcl.StdCtrls.pas). }
procedure TLightForm.CMDialogKey(VAR Msg: TCMDialogKey);
begin
  inherited;

  if (Msg.Result = 0)
  AND CloseOnEscape
  AND (Msg.CharCode = VK_ESCAPE)
  AND (KeyDataToShiftState(Msg.KeyData) = []) then
    begin
      Close;
      Msg.Result:= 1;
    end;
end;








{$IFDEF DEBUG}
{ Scan for TRadioButtons with TabStop=True that are not Checked.
  This is a common source of bugs: when the form is shown, Windows gives focus to the first TabStop control.
  If that's a radio button, it gets automatically checked, overriding whatever was set in code.
  See: "The Hidden Dangers of TRadioButton.TabStop" }
procedure ScanForDangerousTabStops(aParent: TWinControl);
begin
  for var i:= 0 to aParent.ControlCount-1 do
   begin
     if (aParent.Controls[i] is TRadioButton)
     AND TRadioButton(aParent.Controls[i]).TabStop
     AND NOT TRadioButton(aParent.Controls[i]).Checked
     then AppData.LogWarn(aParent.Controls[i].Name+ ' on '+ aParent.Controls[i].GetParentComponent.Name+ ' has TabStop=True but is not Checked!');

     if aParent.Controls[i] is TWinControl
     then ScanForDangerousTabStops(TWinControl(aParent.Controls[i]));
   end;
end;
{$ENDIF}


{-----------------------------------------------------------------------------------------------------------------------
   MAIN

   Load/Save all controls on this form to their initial state.

   Parameters:
         OnlyFormPos=False  ->  Save all supported controls on this form
         OnlyFormPos=True   ->  It will only save the position of the form (only Left/Top, no width/height/WndState)


   Also see LoadForm/SaveForm in LightVcl.Visual.INIFile.pas
-----------------------------------------------------------------------------------------------------------------------}

procedure TLightForm.SaveForm;
VAR
   IniFile: TIniFileVCL;
begin
  if TAppDataCore.Initializing
  AND (Self= Application.MainForm) then
   begin
     if TAppDataCore.RunningHome
     then MessageError('Closing application while still initializing!');
     Exit; // We don't save anything if the start up was improper!
   end;

  {$IFDEF DEBUG}
  ScanForDangerousTabStops(Self);
  {$ENDIF}

  IniFile:= TIniFileVCL.Create(Self.Name);
  TRY
   TRY
     IniFile.SaveForm(Self, AutoState);
   EXCEPT
     ON EIniFileException DO
       if AppData <> NIL
       then AppData.LogWarn('Cannot save INI file: '+ IniFile.FileName);
   END;
  FINALLY
    FreeAndNil(IniFile);
  END;
end;



{ Override this method if you want to do your own loading from INI file. In this case, don't call inherited!

  LoadForm also does:
    * Set the font for all forms to be the same as the font of the MainForm.
    * If the form is out of screen, LoadForm will also bring the form back to screen. }
procedure TLightForm.LoadForm;
begin
  { Sets poDesigned (AppData creates forms through the one-parameter virtual constructor, so the DFM Position is still in place here), loads the INI file and brings the form back to screen.
    Qualified: the bare name is this method. }
  LightVcl.Visual.INIFile.LoadForm(Self);

  { Set font for secondary forms }
  {moved to TAppData.setGuiProperties
  if Self <> Application.MainForm
  then Self.Font:= AppData.Font;  }
end;


procedure TLightForm.MainFormCaption(CONST Caption: string);
begin
  Assert(Application.MainForm <> NIL, 'MainFormCaption called before the main form exists!');

  { GetVersionInfoV returns the version with a leading space already (LightVcl.Visual.AppData.pas), so no separator is added here. Until 2026.09.22 one was, and every main form showed two spaces in its title bar }
  if Caption= ''
  then Application.MainForm.Caption:= appData.AppName+ appData.GetVersionInfoV
  else Application.MainForm.Caption:= appData.AppName+ appData.GetVersionInfoV+ ' - ' + Caption;
  //todo: show debug release modes as in fmx
end;


end.
