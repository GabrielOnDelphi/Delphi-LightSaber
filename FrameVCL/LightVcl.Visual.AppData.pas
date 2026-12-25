UNIT LightVcl.Visual.AppData;

{=============================================================================================================
   2026.12.03
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   FEATURES

     TAppData
       - Get application's version.
       - Log error messages to a special window that pops up when you send warnings and errors to it.
         The Log window (TfrmRamLog) is automatically created (hidden) and destroyed.
       - Easily create new forms and set its font to be the same as main forms' font.
       - Change the font for all running forms.
       - Basic support for Uninstaller (The Uninstaller can find out where the app was installed).
       - Basic support for licensing (trial period) system. See Proteus for details.
       - Translation engine (multi-language GUI).
       - etc, etc
 ____________________________________________________________________________________________________________

   HOW TO USE IT

     Use the template:
         c:\Projects\LightSaber\Demo\VCL\Template App Simple\VCL_TemplateSimple.dpr

     Or use something like this:
       uses
         FastMM4,
         LightCore.INIFile,
         LightVcl.Visual.AppData,
         LightVcl.Visual.AppDataForm in 'LightVcl.Visual.AppDataForm.pas',
         MainForm in 'MainForm.pas' {frmMain);   // Deliberately closed with a round paren, not a curly brace - see the warning further down, right before this comment block's real closing line.
       begin
         AppData:= TAppData.Create('MyAppName', '', MultiThreaded);
         Application.MainFormOnTaskbar:= FALSE;                      // Optional. Only for an app that must NOT own a taskbar button (tray apps). TAppData.Create already set it to TRUE. See below.
         AppData.CreateMainForm(TMainForm, MainForm, asFull);
         AppData.CreateForm(TSecondFrom, frmSecond);                 // Secondary form (optional)
         AppData.Run;
       end.

     DPR file
        In the DPR file these lines of code are not necessary anymore and we MUST remove them.
           Application.Title := 'x';
           MainForm.Show;

 ____________________________________________________________________________________________________________

   DOCUMENTATION

     The APPDATA global var
        Create the AppData object as soon as the application starts!
        AppData frees itself.


     OnFormCreate
        See LightVcl.Visual.AppDataForm.FormPostInitialize()


     Application.MainFormOnTaskbar
        Application-wide, not per-form.
        TAppData.Create sets it to TRUE. The RTL default is FALSE.
           TRUE   ->  The taskbar button belongs to the main form and shows its caption.
           FALSE  ->  The taskbar button belongs to the hidden TApplication window and shows Application.Title.

        Where to change it
           An app that needs FALSE sets it in the DPR AFTER TAppData.Create (a FALSE written before Create is overwritten) and BEFORE CreateMainForm.
           CreateMainForm never writes it.
           Setting it after CreateMainForm makes TApplication.SetMainFormOnTaskBar recreate the main form's window handle (FMainForm.Perform(CM_RECREATEWND), in Vcl.Forms.pas): visible flicker and a focus dance, nothing worse.
           The recreated handle cannot lose your startup code,
           because TLightForm.SchedulePostInitialize queues the post-init step with TThread.ForceQueue, which belongs to no window.

        What TRUE costs: the main form owns every other form
           With TRUE, TCustomForm.CreateParams (Vcl.Forms.pas) makes the main form the Windows owner of every secondary form whose PopupMode is pmNone (the default).
           PopupMode = pmExplicit without a PopupParent ends at the main form too.
           Windows rules for an owned window (https://learn.microsoft.com/en-us/windows/win32/winmsg/window-features#owned-windows):
             - it is always above its owner in the z-order, so the main form can never cover a secondary form;
             - it is hidden when its owner is minimized.
           With FALSE the owner is the hidden TApplication window, so the main form and the secondary forms can cover each other.
           When a secondary form must stay on top on purpose, make it modal or use fsStayOnTop.

        [AERO]
           Windows Aero effects (live taskbar thumbnails, Windows Flip, Windows Flip 3D) work only with TRUE [UNVERIFIED].

        [TCoolTrayIcon]
           Needs FALSE, otherwise its 'Start minimized' option does not work.
           TCoolTrayIcon.PutIconOnlyInTray asserts it (External\TrayIcon\CoolTrayIcon.pas).

        Details
           https://stackoverflow.com/questions/66720721/
           https://stackoverflow.com/questions/14587456/how-can-i-stop-my-application-showing-on-the-taskbar


     Application.ShowMainForm
        Application-wide, not per-form. RTL default: TRUE. Set it in the DPR before CreateMainForm.
        CreateMainForm READS it to decide whether to show the form, and never writes it.
        It is ignored if StartMinim is TRUE, in which case the app starts minimized.
        FALSE prevents form flicker during skin loading, and lets a TCoolTrayIcon app start minimized to the systray.


     AppData.Initializing (read-only)
        When the application starts, this flag is set to True.
        It is automatically set to False after the MAIN FORM is fully loaded.
        Usage:
          Used by SaveForm in LightVcl.Common.IniFile.pas/LightVcl.Visual.INIFile.pas (and a few other places) to signal not to save the form if the application has crashed while still in the initialization phase.
          You can use it also personally, to avoid executing some of your code during the initialization stages.


     Known issues
           If you are creating copies of the same form, the second, third, etc will get a dynamic name.
           This means that they will not be stored/loaded properly from the INI file (because of the dynamic name).

   WARNING ABOUT THIS COMMENT BLOCK
      Curly-brace comments do not nest in Delphi. This whole block is one comment, opened at the
      top of the file and closed by the line right below this paragraph. The sample 'uses' clause
      above intentionally writes MainForm's IDE hint as an unmatched open-paren pair, not a matched
      curly-brace pair - a real closing brace there would end this comment early, and everything
      from that point down to the real closing line below would be handed to the compiler as code.
      Do not "correct" that pair to use a curly brace on both sides.

=============================================================================================================}

//ToDo: don't create the LogForm when application starts. Created when needed

INTERFACE

USES
  Winapi.Windows, Winapi.Messages, Winapi.ShellAPI,
  System.Win.Registry, System.SysUtils, System.Classes, System.IOUtils, System.UITypes, System.Types,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.Consts,
  LightCore.AppData, LightVcl.Visual.LogForm, LightVcl.Common.Translate;


TYPE
  { What RegisterUninstaller does with the Windows uninstall entry ("Apps & features") of this program }
  TUninstallEntryAction = (ueRemove,    { Delete the entry }
                           ueLeave,     { Touch nothing }
                           ueWrite);    { Write the entry and the two folders the uninstaller reads }

  TAppData= class(TAppDataCore)
  private
    FFont: TFont;               // Not owned: the font object of the main form, or NIL before CreateMainForm. See setFont
    FFormLog: TfrmRamLog;       // Create the Log form globally (to be used by the entire Application).
    CopyDataID: DWORD;          // For SingleInstance. This is a unique message ID for our applications. Used when we send the command line to the first running instance via WM_COPYDATA
    procedure setGuiProperties(Form: TForm);
    procedure applyOpacity(Form: TForm);
    procedure setFont(aFont: TFont);
    function getGlobalLog: TfrmRamLog;

    // Installer
    procedure writeAppDataFolder;
    procedure writeInstallationFolder;
  protected
    procedure setHintType(const aHintType: THintType); override;
    procedure setHideHint(const Value: Integer); override;
    procedure setOpacity(const Value: Integer); override;
    function  mainWindowHook(VAR Msg: TMessage): Boolean;   // Saves every form when Windows tells the application window that the session ends. Protected, not private: a unit test calls it through a descendant class, because a console test runner has no application window.

    // Installer
    procedure RegisterUninstaller;
  public
    Translator: TTranslator;
    { TRUE by default: CreateMainForm writes the Windows uninstall entry of this program (RegisterUninstaller).
      Set it to FALSE in the DPR, before CreateMainForm, in a program that is shipped inside the install folder of another product, such as a screensaver:
      its entry would carry its own name but start the uninstaller of that product. FALSE also removes the entry that an older build wrote. }
    RegistersUninstaller: Boolean;
    { TRUE from the moment Windows asks whether the session may end (WM_QUERYENDSESSION), FALSE again when the logoff is canceled.
      A form reads it in OnCloseQuery and in FormPreRelease, to skip its questions while Windows logs off or shuts down. Only TAppData and TLightForm write it. }
    SessionEnding: Boolean;
   {--------------------------------------------------------------------------------------------------
      INIT
   --------------------------------------------------------------------------------------------------}
    constructor Create(CONST aAppName: string; CONST WindowClassName: string= ''; MultiThreaded: Boolean= FALSE); override;
    destructor Destroy; override;     // This is called automatically by the "Finalization" section. We need to call it as late as possible.
    procedure Run;
    procedure SaveAllForms;           // Runs FormPreRelease and SaveForm of every TLightForm that is still alive and not saved yet. A form is saved only once, so a second call does nothing.

   {--------------------------------------------------------------------------------------------------
      App Single Instance
   --------------------------------------------------------------------------------------------------}
    procedure ResurrectInstance(CONST CommandLine: string);
    function  InstanceRunning: Boolean;
    procedure SetSingleInstanceName(var Params: TCreateParams);
    function  ExtractData(VAR Msg: TWMCopyData; OUT FirstInstance: string): Boolean;

   {--------------------------------------------------------------------------------------------------
      Dialog boxes
   --------------------------------------------------------------------------------------------------}
   function PromptToSaveFile (VAR FileName: string; CONST Filter: string = ''; CONST DefaultExt: string= ''; CONST Title: string= ''): Boolean;
   function PromptToLoadFile (VAR FileName: string; CONST Filter: string = '';                               CONST Title: string= ''): Boolean;
   function PromptForFileName(VAR FileName: string; SaveDialog: Boolean; CONST Filter: string = ''; CONST DefaultExt: string= ''; CONST Title: string= ''; CONST InitialDir: string = ''): Boolean;

   {--------------------------------------------------------------------------------------------------
      App Control
   --------------------------------------------------------------------------------------------------}
    procedure Restore;
    procedure Restart;
    procedure SelfDelete(AlsoRemoveFolder: Boolean = FALSE);
    class function SelfDeleteBatch(CONST ExeFolder: string; AlsoRemoveFolder: Boolean; OUT Refusal: string): string; static;
    procedure Minimize; override;

    function  RunFileAtStartUp(CONST FilePath: string; Active: Boolean; CONST Params: string= ''): Boolean;
    function  RunSelfAtStartUp(Active: Boolean; CONST Params: string= ''): Boolean;

    class procedure RaiseIfStillInitializing;

   {--------------------------------------------------------------------------------------------------
      Installer
   --------------------------------------------------------------------------------------------------}
    function  ReadAppDataFolder(CONST UninstalledApp: string): string;  //used by Uninstaller App
    function  ReadInstallationFolder(CONST UninstalledApp: string): string;
    class function UninstallEntryAction(RunningFromSource, RegistersEntry, UninstallerShipped: Boolean): TUninstallEntryAction; static;

   {--------------------------------------------------------------------------------------------------
      FORMS
   --------------------------------------------------------------------------------------------------}
    { Two Application-wide flags are set in the DPR BEFORE these - see the unit header }
    procedure CreateMainForm  (aClass: TFormClass;                AutoState: TAutoState= asPosOnly); overload;
    procedure CreateMainForm  (aClass: TFormClass; OUT Reference; AutoState: TAutoState= asPosOnly); overload;

    procedure CreateForm      (aClass: TFormClass; OUT Reference; Show: Boolean= TRUE; AutoState: TAutoState= asPosOnly; Owner: TWinControl = NIL; Parented: Boolean= FALSE; CreateBeforeMainForm: Boolean= FALSE);
    procedure CreateFormHidden(aClass: TFormClass; OUT Reference;                      AutoState: TAutoState= asPosOnly; ParentWnd: TWinControl = NIL);

    procedure CreateFormModal (aClass: TFormClass; OUT Reference;                      AutoState: TAutoState= asPosOnly; ParentWnd: TWinControl= NIL); overload;   // Do I need this?
    procedure CreateFormModal (aClass: TFormClass;                                     AutoState: TAutoState= asPosOnly; ParentWnd: TWinControl= NIL); overload;
    procedure CreateFormModalCentered(aClass: TFormClass);

    procedure SetMaxPriority;
    procedure HideFromTaskbar;

    {-------------------------------------------------------------------------------------------------
      App Version
   --------------------------------------------------------------------------------------------------}
    class function GetVersionInfo(ShowBuildNo: Boolean= False): string;
    class function GetVersionInfoV: string;               // Returns version without Build number. Example: v1.0.0
    function  GetVersionInfoMajor: Word;
    function  GetVersionInfoMinor: Word;

   {--------------------------------------------------------------------------------------------------
      Others
   --------------------------------------------------------------------------------------------------}
    property FormLog: TfrmRamLog read getGlobalLog;
    property Font: TFont read FFont write setFont;
  end;


VAR
   AppData: TAppData;    // This obj is automatically freed on app shutdown (via FINALIZATION)


IMPLEMENTATION

USES
  LightCore.IO,
  LightCore.WinVersion, LightCore.ExeVersion, LightVcl.Common.CenterControl, LightVcl.Visual.AppDataForm, LightCore.Win.Registry;


{ Warning: We cannot use Application.CreateForm here because this will make the Log the main form! }
constructor TAppData.Create(CONST aAppName: string; CONST WindowClassName: string= ''; MultiThreaded: Boolean= FALSE);
begin
  Assert(AppData = NIL, 'AppData already created! Only one instance allowed (Singleton).');
  inherited Create(aAppName, WindowClassName, MultiThreaded);
  AppDataCore:= Self;                             // This sets the other variable to self. The non-visual code uses it.
  Application.Initialize;                         // Note: Emba: Although Initialize is the first method called in the main project source code, it is not the first code that is executed in a GUI application. For example, in Delphi, the application first executes the initialization section of all the units used by the Application. in modern Delphi (non-.NET), you can remove Application.Initialize without breaking your program. The method is almost empty and no longer plays a critical role in setting up the VCL or application environment. Its historical purpose was to initialize COM and CORBA, but since those are no longer used, the method is effectively redundant.

  { Single instance } { Register a unique message ID for this applications. Used when we send the command line to the first running instance via WM_COPYDATA. We can do this only once per app so the best place is the Initialization section. However, since AppData is created only once, we can also do it here, in the constructor. https://stackoverflow.com/questions/35516347/sendmessagewm-copydata-record-string }
  CopyDataID:= RegisterWindowMessage('LightSaberCopyDataID');

  RegistersUninstaller:= TRUE;

  { App stuff }
  Application.MainFormOnTaskbar   := TRUE;       // See the unit header
  Application.Title               := aAppName;
  Application.HintColor           := $c0c090;
  Application.HintShortPause      := 40;         // Specifies the time period to wait before bringing up a hint if another hint has already been shown. Windows' default is 50 ms
  Application.UpdateFormatSettings:= FALSE;      // more http://www.delphi3000.com/articles/article_4462.asp?SK=

  { VCL: DefaultFont specifies the default font used by the application. All newly created forms use DefaultFont if the ParentFont property is set to True.
    Changing DefaultFont later at run-time will trigger an update for all forms that use the parent font.
    However, we cannot use it becuase it applies only to forms that are controlled by TApplication. But TFormLoglog is not controlled by TApplication (we want to manually release it as late as possible).
    Now we take the font from the main form (whatwever the user sets there). So Application.DefaultFont isn't doing anything here!
    The font of the MainForm is saved in TIniFileVCL.WriteComp }
  Application.DefaultFont.Name    := 'Segoe UI';
  Application.DefaultFont.Size    := 10;
  Application.ShowHint := HintType > htOff;       // The inherited constructor already loaded HintType. This line used to force TRUE, which left Application.ShowHint out of step with HintType.

  { Translator }
  //ToDo 5: create it only if necessary - If this app uses translations; we could look for the 'Lang' folder. If it exists and it is not empty then we create the object.
  //ToDo 5: there are no forms here. So LoadLastTranslation won't do much here (but it will choose the current lang). maybe I should do that in the constructor!
  doLogVerb('Starting translator...');
  Translator:= TTranslator.Create(Self);
  if NOT RunningHome
  then Translator.LoadLastTranslation;           // Load last language and apply it to all existing forms

  Application.HookMainWindow(mainWindowHook);     // Does nothing in a program without an application window (a console test runner)

  { All done }
  doLogVerb(AppName+ GetVersionInfoV+ ' started.');
end;


{ Window hook of the application window (Application.HookMainWindow).
  Windows tells every top-level window of the program that the session ends (WM_ENDSESSION). When the application
  window is told before a form, TApplication.WndProc calls Halt inside that message
  (c:\Delphi\Delphi 13\source\vcl\Vcl.Forms.pas), so that form never gets its own WM_ENDSESSION and would be saved only
  while the forms are destroyed, when other forms may be gone already. A window hook runs before that code, so the
  forms are saved here, while all of them are alive.
  Keeps SessionEnding up to date too. WM_ENDSESSION sets it as well as WM_QUERYENDSESSION, so it is right even when no question came before.
  Returns FALSE: the application window still handles the message. }
function TAppData.mainWindowHook(VAR Msg: TMessage): Boolean;
begin
  Result:= FALSE;
  case Msg.Msg of
    WM_QUERYENDSESSION: SessionEnding:= TRUE;
    WM_ENDSESSION:
      begin
        SessionEnding:= Msg.WParam <> 0;               // WParam = 0: the logoff was canceled, the program lives on
        if SessionEnding
        then SaveAllForms;
      end;
  end;
end;


{ saveAtShutdown runs FormPreRelease, which may free other forms, so Screen.Forms can shrink during the loop.
  That is why the index is checked again at each step, and why the log line does not read Screen.Forms[i] after the save. }
procedure TAppData.SaveAllForms;
VAR
  i: Integer;
  FormID: string;
begin
  if Screen = NIL then EXIT;

  for i:= Screen.FormCount - 1 downto 0 do
    if (i < Screen.FormCount)
    AND (Screen.Forms[i] is TLightForm) then
     begin
      FormID:= Screen.Forms[i].Name+ ' ('+ Screen.Forms[i].ClassName+ ')';
      try
        TLightForm(Screen.Forms[i]).saveAtShutdown;
      except
        { Isolate one bad form's FormPreRelease/SaveForm from the REST of this loop and from the code that
          follows in the caller: in TAppData.Destroy that is FreeAndNil(FFormLog/Translator) and inherited Destroy
          -> SaveSettings/FreeAndNil(RamLog), and an unguarded raise here would skip all of that for a reason
          unrelated to this one form. RamLog is still alive at this point, so logging (not reraising) is the correct boundary. }
        on E: Exception
        do doLogError('TAppData.SaveAllForms: saveBeforeExit failed for '+ FormID+ ': '+ E.ClassName+ ' - '+ E.Message);
      end;
     end;
end;


destructor TAppData.Destroy;
begin
  if Application <> NIL
  then Application.UnhookMainWindow(mainWindowHook);

  { Save all still-alive TLightForms NOW, while AppData (and its RamLog) are fully functional.
    Reason: this destructor runs from this unit's FINALIZATION, and in ONE of the two shutdown paths the
    Application-owned forms are destroyed LATER than that. The two paths are written out in full in the
    SHUTDOWN ORDER comment at the FINALIZATION of this unit; short version: an app that called
    Application.Run has already lost its forms by now, because DoneApplication runs as an exit procedure
    and the RTL runs those before it finalizes any unit. But a DUnitX test runner, a console tool or a DLL
    never calls Application.Run, so its forms are destroyed after us, in the finalization of Vcl.Forms.
    In that second path a form that was never closed (e.g. created via CreateFormHidden) would run its
    FormPreRelease/SaveForm in a dead context: the AppData var is already NIL and AppDataCore was nilled
    by our finalization - TIniFileApp.WriteComp asserts on it.
    Saving here makes the late destruction a no-op: after a save that worked, the FFormSaved guard stops the destructor of
    the form from saving again; after a save that raised (here or at an earlier close), the FSaveFailed guard stops it from
    trying again (TLightForm.saveBeforeExit).
    'AppData = Self' guard: Destroy also runs when a constructor RAISES (e.g. erroneous second
    TAppData creation). The global var does not point to that half-built instance, so we must not
    let it prematurely save/pre-release the forms of the healthy running instance. }
  if AppData = Self
  then SaveAllForms;

  FreeAndNil(FFormLog);
  FreeAndNil(Translator);
  inherited Destroy;
end;


procedure TAppData.Run;
begin
  // Initializing stays TRUE until the queued post-init step of the MainForm (TLightForm.RunPostInitialize) calls EndInitialization, just BEFORE FormPostInitialize runs.

  // Later, we ignore Application.ShowMainForm in CreateMainForm() if "StartMinim" is true. StartMinim remmbers application's last state (it was minimized or not)
  if StartMinim
  then Minimize;

  Application.Run;
end;



{-------------------------------------------------------------------------------------------------------------
   CREATE FORMS

   Form creation follows this sequence:
     1. Create log form (hidden) to catch startup errors
     2. Create main form via Application.CreateForm
     3. Load form state from INI (position, size, controls)
     4. Apply global font and GUI properties
     5. Show form
     6. SchedulePostInitialize (TThread.ForceQueue - deferred until the message loop runs)
     7. FormPostInitialize (user code, via the queued entry)
     8. LoadTranslation + EndInitialization (same queued entry)

   Note: Application.ShowMainForm is ignored if StartMinim is true (app starts minimized).
-------------------------------------------------------------------------------------------------------------}

{ Creates the main form without returning a reference.
  Use when you don't need to access the form variable directly. }
procedure TAppData.CreateMainForm(aClass: TFormClass; AutoState: TAutoState= asPosOnly);
begin
  VAR Reference: TForm;
  CreateMainForm(aClass, Reference, AutoState);
end;


{ Creates the application's main form with full initialization.

  Parameters:
    aClass            - The form class to instantiate (must descend from TForm)
    Reference         - Output parameter receiving the created form instance
    AutoState         - Controls INI file persistence: asNone/asPosOnly/asFull

  The form goes through:
  creation 
   -> LoadForm
    -> SetGuiProperties
     -> Show
      -> SchedulePostInitialize
       -> [message loop starts]
        -> FormPostInitialize
         -> LoadTranslation
          -> EndInitialization }
procedure TAppData.CreateMainForm(aClass: TFormClass; OUT Reference; AutoState: TAutoState= asPosOnly);
begin
  Assert(Vcl.Dialogs.UseLatestCommonDialogs= TRUE);      { This is true anyway by default, but I check it to remember myself about it. Details: http://stackoverflow.com/questions/7944416/tfileopendialog-requires-windows-vista-or-later }
  Assert(Application.MainForm = NIL, 'MainForm already exists!');
  Assert(Font = NIL,                 'AppData.Font already assigned!');

  // Create the log BEFORE we create the main form so we can log possible problems.
  getGlobalLog;

  { Create form }
  { WARNING: with Application.ShowMainForm = FALSE, an error box at startup can get lost, and the DPR then waits in it for ever while the program looks alive.
    The case: an exception inside a window procedure (a paint, an owner-draw) before Application.Run.
    The VCL catches it (TWinControl.MainWndProc -> Application.HandleException) and shows it with Application.MessageBox, whose owner is the active window or else the hidden TApplication window (Vcl.Forms.pas: TApplication.MessageBox, TApplication.GetActiveFormHandle).
    The box itself is visible (WS_VISIBLE, on screen), but its owner is hidden, so the box gets no taskbar button (https://learn.microsoft.com/en-us/windows/win32/shell/taskbar), and with the main form hidden the program has no taskbar button at all.
    Once another window covers the box, nothing leads back to it. With ShowMainForm = TRUE the taskbar button of the main form brings the box back.
    Measured with a test app in every combination of ShowMainForm and MainFormOnTaskbar, started normal, hidden, minimized and without focus.
    DnaBaser hit it on Win64 (an ERangeError in a combo owner-draw).
    If startup hangs with no dialog in sight, list every window of the process and read the Static child of the #32770 box, which holds the error text: c:\AI\Tools\GUI driving\Find-ProcessWindows.ps1 -Process <name> -Details }
  Application.CreateForm(aClass, Reference);

  { Load form size and position
    Load form font
    Repair position on desktop

    Limitation: At this point we can only load "standard" Delphi components. Loading of Light components can only be done in LightVcl.Visual.INIFile.pas -> TIniFileVCL. Work around: The user can override the TLightForm.FormPostInitialize and use the OnBeforeRelease event to insert his own code. }
  if TForm(Reference) is TLightForm then
    begin
      TLightForm(Reference).AutoState:= AutoState;
      if AutoState <> asNone
      then TLightForm(Reference).LoadForm; // Load the font
    end;

  // Font, opacity
  SetGuiProperties(TForm(Reference));

  // Ignore Application.ShowMainForm if "StartMinim" is active
  if StartMinim
  then Application.Minimize
  else
    if Application.ShowMainForm
    then TForm(Reference).Show;

  { Defer initialization until the message loop is running.
    This prevents modal dialogs during FormPostInitialize from pumping messages that resize the form before it has fully settled. }
  if TObject(Reference) is TLightForm then
    begin
      // Show app name. Must be before FormPostInitialize because the user could put his own caption there.
      TLightForm(Reference).MainFormCaption('');
      TLightForm(Reference).SchedulePostInitialize;
    end;

  RegisterUninstaller;   // At every start, not only the first: the entry must follow a moved install folder, and a run from the source folder must remove an entry left by an older build
end;


{ Creates a secondary (non-main) form with optional parenting and auto-save.

  Parameters:
    aClass              - The form class to create
    Reference           - Output: the created form instance
    Show                - Show form after creation
    AutoState           - INI persistence level (asNone/asPosOnly/asFull)
    Owner               - Owner component (NIL = Application owns it)
    Parented            - If TRUE, embeds form as child control of Owner
    CreateBeforeMainForm- Special case for log form; allows creation before main form

  Note: Forms created with Owner <> NIL are owned by that component and will be
  freed when the owner is freed. }
procedure TAppData.CreateForm(aClass: TFormClass; OUT Reference; Show: Boolean= TRUE; AutoState: TAutoState= asPosOnly; Owner: TWinControl= NIL; Parented: Boolean= FALSE; CreateBeforeMainForm: Boolean= FALSE);
begin
  if CreateBeforeMainForm
  then
    begin
      // We allow the Log form to be created before the main form.
      if (aClass = TfrmRamLog)
      then TForm(Reference):= aClass.Create(NIL) // AppData will release the logform on Finalize
      else
        if (Owner = NIL)
        then TForm(Reference):= aClass.Create(Application)  // Owned by Application. But we cannot use Application.CreateForm here because then, this form will be the main form!
        else TForm(Reference):= aClass.Create(Owner);       // Owned by Owner
      //ToDo 4: For the case where the frmLog is created before the MainForm: copy the frmLog.Font from the MainForm AFTER the main MainForm created.
    end
  else
    begin
      if Application.MainForm = NIL
      then RAISE Exception.Create('Probably you forgot to create the main form with AppData.CreateMainForm!');

      if aClass = TfrmRamLog
      then TForm(Reference):= aClass.Create(NIL)              // Log form: always NIL owner — AppData manages its lifetime
      else
        if Owner = NIL
        then Application.CreateForm(aClass, Reference)        // Owned by Application
        else TForm(Reference):= aClass.Create(Owner);         // Owned by Owner
    end;

  // Center form in the Owner
  if (Owner <> NIL)
  AND Parented then
    begin
      TForm(Reference).Parent:= Owner;
      CenterChild(TForm(Reference), Owner);
    end;

  // Font, snap, alpha
  setGuiProperties(TForm(Reference));

  // Load form settings/position
  if TForm(Reference) is TLightForm then
    begin

     { Load form size and position
       Load form font
       Repair position on desktop }

     TLightForm(Reference).AutoState:= AutoState;
     if autostate <> asNone
     then TLightForm(Reference).LoadForm;
    end;

  if Show
  then TForm(Reference).Show;

  { Window fully constructed. Now we can let user run its own initialization process. }
  if TComponent(Reference).InheritsFrom(TLightForm)
  then TLightForm(Reference).FormPostInitialize;

  // Translator
  if Translator <> NIL
  then Translator.LoadTranslation(TForm(Reference));
end;



{ Create secondary form }
procedure TAppData.CreateFormHidden(aClass: TFormClass; OUT Reference; AutoState: TAutoState= asPosOnly; ParentWnd: TWinControl= NIL);
begin
  CreateForm(aClass, Reference, FALSE, AutoState, ParentWnd);
end;


{ Create secondary form }
procedure TAppData.CreateFormModal(aClass: TFormClass; AutoState: TAutoState= asPosOnly; ParentWnd: TWinControl= NIL);
VAR Reference: TForm;
begin
  CreateForm(aClass, Reference, FALSE, AutoState, ParentWnd);
  if NOT Unattended
  then Reference.ShowModal;
end;



{ Centers a form in the middle of the monitor where the main form already is }
procedure TAppData.CreateFormModalCentered(aClass: TFormClass);
VAR Reference: TForm;
begin
  CreateForm(aClass, Reference, FALSE, asNone);
  CenterFormOnMainFormMonitor(Reference);
  if NOT Unattended                { Same bypass as the CreateFormModal overloads - with nobody at the keyboard, ShowModal blocks for ever }
  then Reference.ShowModal;
end;


{ Create secondary modal form with reference.
  Useful when you need access to the form after ShowModal returns (e.g., to read result values). }
procedure TAppData.CreateFormModal(aClass: TFormClass; OUT Reference; AutoState: TAutoState= asPosOnly; ParentWnd: TWinControl= NIL);
begin
  CreateForm(aClass, Reference, FALSE, AutoState, ParentWnd);
  if NOT Unattended
  then TForm(Reference).ShowModal;
end;


{ Returns the global log form, creating it on first access (lazy initialization).

  The log form is a singleton managed by AppData:
  - Created hidden on first access
  - Connected to RamLog for message display
  - Destroyed in AppData.Destroy (not by Application)
  - A read never shows it: call FormLog.Show to show it

  Thread safety: This method is NOT thread-safe. Call from main thread only. }
function TAppData.getGlobalLog: TfrmRamLog;
begin
  Assert(RamLog <> NIL, 'RamLog not created!');

  if FFormLog = NIL
  then
    begin
      VAR CreateBeforeMainForm:= Application.MainForm = NIL;
      CreateForm(TfrmRamLog, FFormLog, FALSE, asPosOnly, NIL, FALSE, CreateBeforeMainForm);
      Assert(FFormLog.Log <> NIL);
      FFormLog.Log.AssignExternalRamLog(RamLog);   // Connect the RamLog with the visual log. FormLog will display data from AppData's RAM log

      // Set font
      if Application.MainForm <> NIL
      then FFormLog.Font:= Application.MainForm.Font;   // If the frmLog is created before the MainForm, copy the frmLog.Font from the MainForm AFTER the main MainForm created.
    end;

  Result:= FFormLog;
  Assert(Application.MainForm <> FFormLog, 'Sanity check! The Log should not be the MainForm!'); { Make sure this is not the first form created }
end;


{ Note:
  In FMX the forms don't have a hint.
  Hints are supported on Windows and macOS only.
  Info: Setting ShowHint for the application to False disables all Help Hints, regardless of the value of the ShowHint properties for individual controls.
  Application.ShowHint = Global setting. Applies also to actions.
  https://docwiki.embarcadero.com/RADStudio/Athens/en/Using_Hints_to_Show_Contextual_Help_in_a_FireMonkey_Application }
procedure TAppData.setHintType(const aHintType: THintType);
begin
  FHintType:= aHintType;
  Application.ShowHint:= aHintType > htOff;

  { A control shows its hint only when Application.ShowHint is TRUE AND its own ShowHint is TRUE. Controls inherit ShowHint from their form (ParentShowHint), and setGuiProperties sets Form.ShowHint from HintType when the form is created.
    So a change made at run time must also reach the forms that already exist. Without this, BioniX's "Show hints as tooltips" checkbox could not bring the tooltips back (2026.09). }
  for VAR i:= 0 to Screen.FormCount - 1 DO
    Screen.Forms[i].ShowHint:= aHintType > htOff;
end;









{--------------------------------------------------------------------------------------------------
   APPLICATION CONTROL
      WIN START UP
--------------------------------------------------------------------------------------------------}
{ Run the specified application at Windows startup.
  Params (optional) is appended after the quoted path, for example '--autostart'. }
function TAppData.RunFileAtStartUp(CONST FilePath: string; Active: Boolean; CONST Params: string): Boolean;
VAR
  Reg: TRegistry;
  Command: string;
begin
 Command:= '"'+ FilePath + '"';
 if Params <> ''
 then Command:= Command+ ' '+ Params;

 Result:= FALSE;
 TRY
  Reg:= TRegistry.Create;
  TRY
   Reg.LazyWrite:= TRUE;
   Reg.RootKey:= HKEY_CURRENT_USER;                                                   { This is set by default by the constructor }
   if Reg.OpenKey('\Software\Microsoft\Windows\CurrentVersion\Run', TRUE) then
     begin
      if Active
      then Reg.WriteString(ExtractOnlyName(FilePath), Command)             { I got once an error here: ERegistryexception-Failed to set data for 'App-Name2'. Probably cause by an anti-virus }
      else Reg.DeleteValue(ExtractOnlyName(FilePath));
      Reg.CloseKey;
      Result:= TRUE;
     end;
  FINALLY
    FreeAndNil(Reg);
  END;
 except
   Result:= FALSE;                                                                    { To catch possible issues caused by antivirus programs that won't let the program write to 'autorun' section }
 END;
end;


{ Run THIS application at Windows startup }
function TAppData.RunSelfAtStartUp(Active: Boolean; CONST Params: string): Boolean;
begin
  Result:= RunFileAtStartUp(ParamStr(0), Active, Params);
end;



{--------------------------------------------------------------------------------------------------
   APPLICATION CONTROL
        LOW LEVEL
--------------------------------------------------------------------------------------------------}
procedure TAppData.Restart;
begin
  VAR PAppName:= PChar(Application.ExeName);
  Winapi.ShellAPI.ShellExecute({Handle} 0, 'open', PAppName, nil, nil, SW_SHOWNORMAL);   { Handle does not work here. It must be 0. }
  Application.Terminate;
end;


{ The text of the BAT that SelfDelete runs. Refusal says why the folder may not be deleted ('' = it may, or nobody asked): the BAT then deletes only the EXE }
class function TAppData.SelfDeleteBatch(CONST ExeFolder: string; AlsoRemoveFolder: Boolean; OUT Refusal: string): string;
CONST
  BatDelExe    = 'if not exist "%~1" goto delete_bat' + sLineBreak +
                 'set tries=0' + sLineBreak +
                 ':delete_exe' + sLineBreak +
                 'del "%~1"' + sLineBreak +
                 'if not exist "%~1" goto exe_deleted' + sLineBreak +
                 'set /a tries+=1' + sLineBreak +
                 'if %tries% geq 60 goto delete_bat' + sLineBreak +
                 '"%SystemRoot%\System32\timeout.exe" /t 2 /nobreak >nul' + sLineBreak +    { Full path: CMD looks in the current directory first, and that can be the Temp folder }
                 'goto delete_exe' + sLineBreak +
                 ':exe_deleted' + sLineBreak;
  BatDelFolder = 'rd /s /q "%~2"' + sLineBreak;
  BatDelSelf   = ':delete_bat' + sLineBreak + 'del "%~f0"';
begin
  Refusal:= '';
  if AlsoRemoveFolder
  then Refusal:= FolderDeleteRefusal(ExeFolder);

  if AlsoRemoveFolder AND (Refusal = '')
  then Result:= BatDelExe + BatDelFolder + BatDelSelf
  else Result:= BatDelExe + BatDelSelf;
end;


{ This is a bit dirty! It creates a BAT that deletes the EXE. Some antiviruses might block this behavior?

  AlsoRemoveFolder removes the folder the EXE lives in as well, with everything still in it, and NOT to the Recycle Bin.
  It is FALSE by default, so every existing caller keeps deleting only the EXE. Pass TRUE only from a program that runs
  from a folder of its own: the DNA Baser v6 uninstaller copies itself into %TEMP%\<AppName>\, and its INI and its
  'portable.marker' stayed there after every uninstall (added 2026.09.22).
  A folder that FolderDeleteRefusal protects (Windows, Program Files, a user profile, the root of a drive) is never removed: then only the EXE is deleted, and the log says why.

  The BAT holds no path. CMD reads a BAT in the OEM code page and SaveToFile writes the ANSI one, so a path with an accented letter
  (the Temp folder holds the user name) would not be found. The paths are arguments of the BAT instead, because CreateProcess passes them as Unicode:
     %1 = the EXE, %2 = the folder of the EXE, %0 = the BAT itself

  The EXE can be deleted only after this program ends, so the BAT tries again after a pause of 1 to 2 seconds.
  It gives up after 60 tries (a write-protected EXE, or one that another program holds open): then it leaves the EXE and the folder in place, and deletes only itself.
  It also deletes only itself when it does not find the EXE at its start. That is the proof that the paths arrived right, needed before 'rd /s /q':
  CMD expands a folder name such as '%OS%' in its command line, and %2 is then another folder. }
procedure TAppData.SelfDelete(AlsoRemoveFolder: Boolean = FALSE);
VAR
 List    : TStringList;
 Refusal : string;
 PI      : TProcessInformation;
 SI      : TStartupInfo;
 BatPath : string;
 CmdLine : string;
 TempDir : string;
 CurDir  : PChar;
begin
  BatPath := TPath.Combine(TPath.GetTempPath, ChangeFileExt(ExeShortName, '.BAT'));
  List := TStringList.Create;
  TRY
    List.Text := SelfDeleteBatch(ExtractFilePath(Application.ExeName), AlsoRemoveFolder, Refusal);
    List.SaveToFile(BatPath);
  FINALLY
    FreeAndNil(List);
  END;

  if Refusal <> '' then
   begin
    doLogWarn('SelfDelete: the folder of the program is not deleted, only the program. ' + Refusal);
    AlsoRemoveFolder:= FALSE;
   end;

  FillChar(SI, SizeOf(SI), 0);
  SI.dwFlags := STARTF_USESHOWWINDOW;
  SI.wShowWindow := SW_HIDE;

  { CMD inherits the current directory of this process, which is the folder to remove - and 'rd' cannot remove the current
    directory of a running process. So the child is started in the Temp folder instead. TempDir must be a variable: a PChar
    taken from a function result would point at a string that is already freed when CreateProcess reads it }
  TempDir:= TPath.GetTempPath;
  if AlsoRemoveFolder
  then CurDir:= PChar(TempDir)
  else CurDir:= NIL;

  // Batch files must be run through the command interpreter (CreateProcess doc), and BatPath must be
  // quoted: the temp path contains the user name, and an unquoted 'C:\Users\John Smith\...\App.BAT'
  // is split at the space — CreateProcess fails silently and the EXE is never deleted.
  // With /s CMD removes only the outer pair of quotes and keeps the quotes around each path.
  CmdLine:= 'cmd.exe /s /c ""'+ BatPath+ '" "'+ Application.ExeName+ '" "'+ ExcludeTrailingPathDelimiter(ExtractFilePath(Application.ExeName))+ '""';
  if CreateProcess( NIL, PChar(CmdLine), NIL, NIL, False, IDLE_PRIORITY_CLASS, NIL, CurDir, SI, PI) then
   begin
     CloseHandle(PI.hThread);
     CloseHandle(PI.hProcess);
   end;

  Application.Terminate;                                                                            { This is mandatory }
end;


{ Set this process to maximum priority. Usefull when measuring time }
procedure TAppData.SetMaxPriority;
begin
  SetPriorityClass(GetCurrentProcess, REALTIME_PRIORITY_CLASS); //  https://stackoverflow.com/questions/13631644/setthreadpriority-and-setpriorityclass
end;


{--------------------------------------------------------------------------------------------------
   APPLICATION CONTROL
        WND STATE
--------------------------------------------------------------------------------------------------}
procedure TAppData.Minimize;
begin
  Application.Minimize;
  StartMinim:= TRUE;
end;


{ Bring the application back to screen (if minimized, in background, hidden).
  Sets Visible to TRUE, restores from minimized state, and brings to front.
  A window that was maximized before it was minimized comes back maximized. }
procedure TAppData.Restore;
VAR
  Placement: TWindowPlacement;
  WasMaximized: Boolean;
begin
  Assert(Application.MainForm <> NIL, 'MainForm not created! Call CreateMainForm first.');

  Placement.length:= SizeOf(Placement);
  WasMaximized:= IsIconic(Application.MainForm.Handle)
             AND GetWindowPlacement(Application.MainForm.Handle, @Placement)
             AND ((Placement.flags AND WPF_RESTORETOMAXIMIZED) <> 0);

  Application.MainForm.Visible:= TRUE;
  if Application.MainForm.WindowState = wsMinimized
  then Application.MainForm.WindowState:= TWindowState.wsNormal;

  { Use Restore to restore the application to its previous size before it was minimized.
    Note: Don't confuse the Restore method, which restores the entire application, with restoring a form or window to its original size. }
  Application.Restore;
  if WasMaximized
  then Application.MainForm.WindowState:= wsMaximized;     { After Application.Restore, which can bring the window to its normal size }
  SetForegroundWindow(Application.MainForm.Handle);
  Application.BringToFront;
  StartMinim:= FALSE;
end;


{ Hides Application's TaskBar Button
  Source: http://stackoverflow.com/questions/14811935/how-to-hide-an-application-from-taskbar-in-windows-7
  It hides the TApplication window, which owns the taskbar button only when Application.MainFormOnTaskbar is FALSE - see the unit header. }
procedure TAppData.HideFromTaskbar;
begin
 ShowWindow(Application.Handle, SW_HIDE);
 //ShowWindow(MainForm.Handle, SW_HIDE);     //this also hides the form from the screen
{ Code below not working in Win7 !!!
  ShowWindow(Application.Handle, SW_HIDE);
  SetWindowLongPtr(Application.Handle, GWL_EXSTYLE, GetWindowLongPtr(Application.Handle, GWL_EXSTYLE) OR WS_EX_TOOLWINDOW);}      { getWindowLongPtr, not getWindowLong_, for 64 bit compatibility. Details: http://docwiki.embarcadero.com/RADStudio/Seattle/en/Converting_32-bit_Delphi_Applications_to_64-bit_Windows }
end;



{-------------------------------------------------------------------------------------------------------------
   OTHERS
-------------------------------------------------------------------------------------------------------------}
{ Apply this font to all existing forms. Forms created later get it in setGuiProperties.
  FFont never points to aFont, because the caller may free aFont right after this call: the font of a TFontDialog dies with its settings window.
  FFont points to the font of the main form, which got a copy of aFont. So it also follows a program that changes the font of its main form directly, and the scale of the monitor of the main form. }
procedure TAppData.setFont(aFont: TFont);
begin
  Assert(Application.MainForm <> NIL, 'AppData.Font needs a main form!');

  if (FFont <> NIL)
  OR (aFont <> Application.MainForm.Font) then     // The first call comes from setGuiProperties, with the font of the main form: nothing to apply
    // Note: FormCount also counts invisible forms and forms created TFrom.Create(Nil).
    for VAR i:= 0 to Screen.FormCount - 1 DO       // FormCount => forms currently displayed on the screen. CustomFormCount = as FormCount but also includes the property pages
      Screen.Forms[i].Font:= aFont;

  FFont:= Application.MainForm.Font;
end;


procedure TAppData.setGuiProperties(Form: TForm);
begin
  { Show the "Initializing form X" progress ONLY on the main form (and only it).
    MainFormCaption always targets Application.MainForm, so calling it for any other form is wrong: for a secondary form created at runtime it permanently clobbered the main window title (never restored).
    For the Log form (created in CreateMainForm BEFORE the main form) Application.MainForm is still NIL - not a crash (VCL Caption writes route through TControl.Perform, which is nil-guarded, so the write was a silent no-op) but pointless. The guard skips it. }
  if (Form is TLightForm)
  AND (Form = Application.MainForm)
  then TLightForm(Form).MainFormCaption('Initializing form '+ Form.Name);

  Form.ShowHint:= HintType > htOff;
  Form.ParentFont:= TRUE;

  if Form = Application.MainForm
  then
    // TAppData (self) takes the font of the main form and to apply it later to all existing and all future windows.
    Self.Font:= Form.Font
  else
    // We set the same font for secondary forms
    if Self.Font <> nil
    then Form.Font:= Self.Font;

  // Fix issues with snap to edge of the screen
  if LightCore.WinVersion.IsWindows8Up
  then Form.SnapBuffer:= 4;

  applyOpacity(Form);
end;


procedure TAppData.applyOpacity(Form: TForm);
begin
  Form.AlphaBlendValue:= Opacity;
  Form.AlphaBlend:= Opacity < 255;
end;


{ Apply the new opacity to all existing forms. Future forms get it in setGuiProperties.
  The splash screen (FormSplashScreen.pas) is skipped: its timer fades it in and out through AlphaBlendValue. It is recognized by its name, which FormSplashScreen.pas asserts. }
procedure TAppData.setOpacity(const Value: Integer);
begin
  inherited;
  for VAR i:= 0 to Screen.FormCount - 1 DO
    if Screen.Forms[i].Name <> 'frmSplash'
    then applyOpacity(Screen.Forms[i]);
end;





{--------------------------------------------------------------------------------------------------
   VERSION INFO
--------------------------------------------------------------------------------------------------}

function TAppData.GetVersionInfoMajor: Word;
VAR Version: TFileVersion;
begin
  if GetVersionInfoFile(Application.ExeName, Version)
  then Result:= Version.Major
  else Result:= 0;
end;


function TAppData.GetVersionInfoMinor: Word;
VAR Version: TFileVersion;
begin
  if GetVersionInfoFile(Application.ExeName, Version)
  then Result:= Version.Minor
  else Result:= 0;
end;


{ Returns version with/without build number.
  Example: 1.0.0 for 1.0.0.999
  See also: CheckWin32Version }
class function TAppData.GetVersionInfo(ShowBuildNo: Boolean= False): string;
VAR Version: TFileVersion;
begin
  if LightCore.ExeVersion.GetVersionInfoFile(Application.ExeName, Version)
  then
     begin
      Result:= IntToStr(Version.Major)+'.'+ IntToStr(Version.Minor)+'.'+ IntToStr(Version.Release);
      if ShowBuildNo
      then Result:= Result+ '.'+ IntToStr(Version.Build);
     end
  else Result:= 'N/A';
end;


{ Returns version without build number. Example: v1.0.0.
  Automatically adds the v in front of the number. }
class function TAppData.GetVersionInfoV: string;
begin
  Result:= ' v'+ GetVersionInfo(False);
end;





{-------------------------------------------------------------------------------------------------------------
   SINGLE INSTANCE
--------------------------------------------------------------------------------------------------------------
   This allows us to detect if an instance of this program is already running.
   If so, we can send the command line of the second instance to the first instance, and shutdown the second instance.

   Scenario:
     We have a music player playing and MP3 file. We want of course only one player playing music. Who wants otherwise (unless you like to listen to Yes).
     The user double clicks a new MP3 file to listen it. A new instance will start.
     This new instance will detect that an instance is already running and pass the MP3 file name to the already existing instance (via a CopyData message) and shutdown itself.
     The existing instance would have to process the received message accordingly (stop current MP3 file and load the new one).

   USAGE:
     In DPR write:
      AppData:= TAppData.Create('MyCoolAppName', SingleInstClassName);

      if AppData.InstanceRunning
      then TAppData.ResurectInstance(ParamStr(1))
      else
       begin
        Application.Initialize;
        Application.CreateForm(TMainForm, MainForm);
        Application.Run;
       end;

     In MainForm:
       procedure TMainFrom.CreateParams(var Params: TCreateParams);
       begin
         inherited;
         AppData.SetSingleInstanceName(Params);
       end;

     Check BioniX/Baser for a full example.

  UNIQUE ID:
     SingleInstClassName is a constant representing your application name/ID. This string must be unique.
     We use it in InstanceRunning to detect if the the application is already running, by looking to a form with this Class Name.

  Receiver:
     Application's main form needs to implement WMCopyData.
     Warning: We should never use PostMessage() with the WM_COPYDATA message because the data that is passed to the receiving application is only valid during the call. Finally, be aware that the call to SendMessage will not return untill the message is processed.

     Recommendation:
       1. The receiver procedure should also restore (bring to front) that instance.
       2. We should close this second instance after we sent the message to the first instance.

  Links:
     https://stackoverflow.com/questions/35516347/sendmessagewm-copydata-record-string
     https://stackoverflow.com/questions/8688078/preventing-multiple-instances-but-also-handle-the-command-line-parameters
     https://stackoverflow.com/questions/23031208/delphi-passing-running-parameters-to-other-instance-via-wm-copydata-gives-wrong
     https://github.com/delphidabbler/articles/blob/master/article-13-pt2.pdf

  Alternative implementation:
     LightCore.MutexSingleInstance.pas

  I would have loved to have all the code in a single procedure but unfortunately this is not possible. Three procedures are required.
-------------------------------------------------------------------------------------------------------------}

{ Returns TRUE if another instance of this application is already running.
  Detection is based on finding a window with the SingleInstClassName. }
function TAppData.InstanceRunning: Boolean;
begin
  Result:= WinApi.Windows.FindWindow(PWideChar(SingleInstClassName), NIL) > 0;
end;


{ Sends command line data to the first (already running) instance via WM_COPYDATA.
  Call this from the second instance before terminating.
  The first instance should handle WM_COPYDATA in its main form. }
procedure TAppData.ResurrectInstance(CONST CommandLine: string);
VAR
   Window: HWND;
   DataToSend: TCopyDataStruct;
begin
  { Prepare the data you want to send }
  DataToSend.dwData := CopyDataID;  // Registered unique ID for LightSaber apps
  DataToSend.cbData := Length(CommandLine) * SizeOf(Char);
  DataToSend.lpData := PChar(CommandLine);

  Window:= WinApi.Windows.FindWindow(PWideChar(SingleInstClassName), NIL);    // This is a copy of FindTopWindowByClass in LightCore.Win.Window.pas
  SendMessage(Window, WM_COPYDATA, 0, LPARAM(@DataToSend));
  { Winapi.Windows.ShowWindow(Window, SW_SHOWNORMAL); Winapi.Windows.SetForegroundWindow(Window);   }
end;


{ Give a unique name to our form.
  We need to call this in TMainForm.CreateParams(var Params: TCreateParams)  }
procedure TAppData.SetSingleInstanceName(VAR Params: TCreateParams);
begin
  { Params.WinClassName is array[0..255] of Char (Vcl.Controls). StrLCopy copies at most 255 chars
    + the null terminator, so an over-long SingleInstClassName is truncated instead of overflowing
    the record. (StrCopy has NO length limit — it copies until the source's #0.) }
  System.SysUtils.StrLCopy(Params.WinClassName, PChar(SingleInstClassName), High(Params.WinClassName));
  //Hint: This would work if WindowClassName would be a constant: Params.WinClassName:= WindowClassName
end;


{ Extract the data (from the Msg) that was sent to us by the second instance.

  Returns True if the message was a LightSaber single-instance ping (matching CopyDataID)
  AND it carried a non-empty payload (so FirstInstance is populated).

  When the message matches CopyDataID:
    - Always calls Restore (brings the first instance back to foreground).
    - Always sets Msg.Result:= 2006 (acknowledges per MS WM_COPYDATA contract:
      a handled message must return a non-zero result). This is done regardless of
      cbData so a "raise the first instance" ping with no command line still gets
      a proper ack instead of falling through to DefWindowProc with Result=0.
    - Populates FirstInstance only when cbData > 0.
    - Return value distinguishes "ours with payload" (TRUE) from "ours, payload-less"
      (FALSE). Callers wanting to distinguish "ours" from "foreign" should test
      Msg.Result <> 0 after the call.

  Foreign WM_COPYDATA (different dwData) is untouched: FirstInstance stays empty,
  Msg.Result stays 0, callers should call `inherited` so DefWindowProc handles it. }
function TAppData.ExtractData(VAR Msg: TWMCopyData; OUT FirstInstance: string): Boolean;
begin
 FirstInstance:= '';
 Result:= FALSE;
 if Msg.CopyDataStruct.dwData = CopyDataID then          { Only react on this specific message }
   begin
    Msg.Result:= 2006;                                   { Always acknowledge - even if payload is empty. Required by WM_COPYDATA contract. }
    if Msg.CopyDataStruct.cbData > 0 then                { Do we receive an empty string? }
      begin
        SetString(FirstInstance, PChar(Msg.CopyDataStruct.lpData), Msg.CopyDataStruct.cbData div SizeOf(Char)); { We need a true copy of the data before it disappear }
        Result:= TRUE;
      end;
    Restore;
   end;
end;



{-------------------------------------------------------------------------------------------------------------
   Prompt To Save/Load File
   Remembers the last used folder.
   Example: PromptToSaveFile(s, LightCore.IO.JPGFtl, 'txt');

   Note:
      These functions are also duplicated in LightVcl.Common.IO.pas.
      The difference is that there, those functions cannot read/write the LastUsedFolder var so the app cannot remmeber last use folder.

   Note:
      Extensions longer than three characters are not supported! Do not include the dot (.)
-------------------------------------------------------------------------------------------------------------}
function TAppData.PromptToSaveFile(VAR FileName: string; CONST Filter: string = ''; CONST DefaultExt: string= ''; CONST Title: string= ''): Boolean;
VAR InitialDir: string;
begin
 if FileName > '' then
   if IsFolder(FileName)
   then InitialDir:= FileName
   else InitialDir:= ExtractFilePath(FileName);

 Result:= PromptForFileName(FileName, TRUE, Filter, DefaultExt, Title, InitialDir);
end;


Function TAppData.PromptToLoadFile(VAR FileName: string; CONST Filter: string = ''; CONST Title: string= ''): Boolean;
VAR InitialDir: string;
begin
 if FileName > '' then
   if IsFolder(FileName)
   then InitialDir:= FileName
   else InitialDir:= ExtractFilePath(FileName);

 Result:= PromptForFileName(FileName, FALSE, Filter, '', Title, InitialDir);
end;


{ Shows a file open/save dialog and returns the selected filename.
  Based on Vcl.Dialogs.PromptForFileName with these enhancements:
  - Remembers last used folder in LastUsedFolder property
  - Opens in LastUsedFolder when no InitialDir is specified
  - Always enables sizing and hidden files

  Parameters:
    FileName   - Input: initial filename; Output: selected filename
    SaveDialog - TRUE for save dialog, FALSE for open dialog
    Filter     - File type filter (e.g., 'Text files|*.txt|All files|*.*')
    DefaultExt - Extension added if user doesn't specify one (max 3 chars, no dot)
    Title      - Dialog title
    InitialDir - Starting directory (empty = use LastUsedFolder)

  Returns TRUE if user selected a file, FALSE if cancelled. }
Function TAppData.PromptForFileName(VAR FileName: string; SaveDialog: Boolean; CONST Filter: string = ''; CONST DefaultExt: string= ''; CONST Title: string= ''; CONST InitialDir: string = ''): Boolean;
VAR
  Dialog: TOpenDialog;
  IsFolderName: Boolean;
begin
  if SaveDialog
  then Dialog := TSaveDialog.Create(NIL)
  else Dialog := TOpenDialog.Create(NIL);
  TRY
    { Options }
    Dialog.Options := Dialog.Options + [ofEnableSizing, ofForceShowHidden];
    if SaveDialog
    then Dialog.Options := Dialog.Options + [ofOverwritePrompt]
    else Dialog.Options := Dialog.Options + [ofFileMustExist];

    Dialog.Title := Title;
    Dialog.DefaultExt := DefaultExt;

    if Filter = ''
    then Dialog.Filter := Vcl.Consts.sDefaultFilter
    else Dialog.Filter := Filter;

    { A folder goes into InitialDir, never into Dialog.FileName: the classic dialog refuses a file name that ends in a backslash and shows nothing, which looks like Cancel.
      Details: PromptForFileName in LightVcl.Common.IO.pas }
    IsFolderName:= (FileName <> '') AND (IsFolder(FileName) OR (ExtractFileName(FileName) = ''));

    if InitialDir <> ''
    then Dialog.InitialDir:= InitialDir
    else
      if IsFolderName
      then Dialog.InitialDir:= FileName
      else Dialog.InitialDir:= Self.LastUsedFolder;  // Falls back to My Documents when never set (getLastUsedFolder)

    if NOT IsFolderName
    then Dialog.FileName := FileName;

    Result := Dialog.Execute;

    if Result then
      begin
        FileName:= Dialog.FileName;
        // Remember last used folder
        Self.LastUsedFolder:= ExtractFilePath(FileName);
      end;
  FINALLY
    FreeAndNil(Dialog);
  END;
end;






{-------------------------------------------------------------------------------------------------------------
   OTHERS
-------------------------------------------------------------------------------------------------------------}
procedure TAppData.setHideHint(const Value: Integer);
begin
  inherited;
  Application.HintHidePause:= Value;       // Specifies the time interval to wait before hiding the Help Hint if the mouse has not moved from the control or menu item. Windows' default is 2500 ms
end;


{ Raises an exception if the application is still in initialization phase.
  Use this to guard code that requires full initialization. }
class procedure TAppData.RaiseIfStillInitializing;
CONST
   AppStillInitializingMsg = 'Application not properly initialized.'+sLineBreak + sLineBreak+ 'PLEASE REPORT the steps necessary to reproduce this bug and restart the application.';
begin
  if (AppData <> NIL) AND AppData.Initializing
  then RAISE Exception.Create(AppStillInitializingMsg);
end;







{--------------------------------------------------------------------------------------------------
   UNINSTALLER
---------------------------------------------------------------------------------------------------
   READ/WRITE folders to registry
   This is used by the Uninstaller.
   See c:\Projects\LightSaber\Demo\VCL\Template Universal Uninstaller\VCL_Uninstaller.dpr
--------------------------------------------------------------------------------------------------}
CONST
   UninstallerRegKey: string= 'Software\CubicDesign\';

procedure TAppData.writeAppDataFolder;                                           { Called by the original app }
begin
  RegWriteString(HKEY_CURRENT_USER, UninstallerRegKey+ AppName, 'App data path', AppDataFolder);                                                                                                                              {Old name: WriteAppGlobalData }
end;


function TAppData.ReadAppDataFolder(CONST UninstalledApp: string): string;       { Called by the uninstaller }
begin
  Result:= RegReadString(HKEY_CURRENT_USER, UninstallerRegKey+ UninstalledApp, 'App data path');
end;


{------------------------
   Instalation Folder
------------------------}
procedure TAppData.writeInstallationFolder;                                      { Called by the original app }                                                                                                                                       {Old name: WriteAppGlobalData }
begin
  RegWriteString(HKEY_CURRENT_USER, UninstallerRegKey+ AppName, 'Install path', AppFolder);
end;


function TAppData.ReadInstallationFolder(CONST UninstalledApp: string): string;  { Called by the uninstaller }
begin
  Result:= RegReadString(HKEY_CURRENT_USER, UninstallerRegKey+ UninstalledApp, 'Install path');
end;


{ Called by CreateMainForm at every start.
  Writes the Windows uninstall entry ("Apps & features") and the two folders the uninstaller reads.
  Does nothing when the program ships no uninstaller: a small tool, or the uninstaller itself running from its Temp copy.
  A run from the source folder (RunningHome) is not an installation. The source folder can hold System\Uninstall.exe too, so an entry written from there would give Windows an Uninstall button that deletes the SOURCE folder. Remove the entry instead.
  A program that set RegistersUninstaller = FALSE (a screensaver inside another product's folder) never writes the entry, and removes the one an older build wrote.
  The decision itself is UninstallEntryAction. }
procedure TAppData.RegisterUninstaller;
CONST
  UninstallKey = 'SOFTWARE\Microsoft\Windows\CurrentVersion\Uninstall\';
  UninstallerExe = 'Uninstall.exe';
begin
  case UninstallEntryAction(RunningHome, RegistersUninstaller, FileExists(AppSysDir+ UninstallerExe)) of
    ueRemove:
      if RegDeleteKey(HKEY_CURRENT_USER, UninstallKey+ AppName) then
        if RunningHome
        then doLogInfo('Running from the source folder: the Windows uninstall entry was removed. An installed copy registers it.')
        else doLogInfo('This program has no Windows uninstall entry of its own (RegistersUninstaller = FALSE): the entry an older build wrote was removed.');
    ueLeave: ;
    ueWrite:
      begin
        RegWriteString(HKEY_CURRENT_USER, UninstallKey+ AppName, 'DisplayName', AppName);
        RegWriteString(HKEY_CURRENT_USER, UninstallKey+ AppName, 'UninstallString', AppSysDir+ UninstallerExe);
        writeAppDataFolder;
        writeInstallationFolder;
      end;
  end;
end;


{ The decision of RegisterUninstaller, without the registry, so a test can check every case.
  RunningFromSource: RunningHome. RegistersEntry: RegistersUninstaller. UninstallerShipped: System\Uninstall.exe exists beside the program. }
class function TAppData.UninstallEntryAction(RunningFromSource, RegistersEntry, UninstallerShipped: Boolean): TUninstallEntryAction;
begin
  if RunningFromSource  then EXIT(ueRemove);
  if NOT RegistersEntry then EXIT(ueRemove);
  if UninstallerShipped then EXIT(ueWrite);
  Result:= ueLeave;
end;







INITIALIZATION
// Hint: We could create AppData here but the Initialization sections are executed in random order.

FINALIZATION
{ SHUTDOWN ORDER - are the Application-owned forms destroyed before or after this finalization?
  It depends on ONE thing: whether the project called Application.Run.

  CASE 1 - a normal GUI app, Application.Run was called: the forms die BEFORE we get here.
    TApplication.Run registers the shutdown procedure as an EXIT PROCEDURE - AddExitProc(DoneApplication),
    in Vcl.Forms.pas. The RTL runs the whole exit-procedure chain BEFORE it finalizes any unit:
    _Halt0 in System.pas has the 'while ExitProc <> nil do P;' loop first and reaches FinalizeUnits
    only after it. DoneApplication (Vcl.Forms.pas) calls Application.DestroyComponents,
    which frees every component Application owns - all the forms. AppData is still fully alive at that moment.

  CASE 2 - Application.Run was NEVER called (a DUnitX test runner, a console tool, a DLL, or an app that
  aborts during startup): the forms die AFTER we get here.
    AddExitProc never ran, so the only remaining call to DoneApplication is the one in the finalization of
    Vcl.Forms. That finalization runs after ours, because this unit USES Vcl.Forms:
    a unit is initialized after everything it uses, and finalized in the reverse order. Those forms then run
    their destructors with AppData already freed.

  Case 2 is what TAppData.Destroy saves the forms for, and what the AppDataCore:= NIL below protects against.

  Both cases were MEASURED, not reasoned about, with a test program that creates a hidden form owned by
  Application and traces the order (c:\AI\Temp\ShutdownOrder\, 2026-09-04). Case 1: the form
  is destroyed before this finalization and sees AppData alive. Case 2: it is destroyed after, and sees
  AppData = NIL.

  Do NOT try to repair case 2 by calling Application.DestroyComponents here to kill the forms early. It
  was tried and measured: it destroys them at the right moment, but the program then dies at the end of
  shutdown with runtime error 217. In a case-1 app it does nothing at all, because Application owns
  nothing by the time we get here.
  The reason it crashes: Application owns a THintWindow, created by Application.ShowHint:= TRUE, which
  this very unit sets in TAppData.Create when HintType is not htOff (TApplication.SetShowHint in Vcl.Forms.pas does FHintWindow:= HintWindowClass.Create(Self)).
  DestroyComponents frees it, but the TApplication.FHintWindow field is not cleared by that and is left
  dangling. Later DoneApplication runs ShowHint:= FALSE, and TApplication.SetShowHint frees the same
  object a second time. In case 1 the order is reversed - DoneApplication clears
  the field first - which is why the same call is harmless there. }
begin
  AppData.Free;   // DON'T use FreeAndNil here: FreeAndNil nils the variable BEFORE it runs the destructor, and TAppData.Destroy reads it - the 'AppData = Self' guard, plus saveBeforeExit -> TIniFileApp.WriteComp, which needs AppDataCore.
  AppData:= NIL;
  AppDataCore:= NIL;  // SAME object as AppData (assigned in TAppData.Create). The Free above left both variables pointing at a DEAD object, so without this line every 'if AppDataCore <> NIL' guard in LightCore (StreamBuff, Download, IniFile, ...) passes on a DANGLING pointer - for anything that still runs after this point: the finalizations of the units below us, and the late form destructors of case 2.
end;


end.
