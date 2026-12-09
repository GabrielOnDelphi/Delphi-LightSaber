UNIT FormMain;

{=============================================================================================================
   2026.10.06
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Use this as a template when you start a new commercial application
--------------------------------------------------------------------------------------------------------------
   Application that implements the following features:
     About box
     EULA box
     News and Updates box
     Settings box
      * User-selectable skins
      * User-selectable font
      * User-defined data folder (where the app saves its files)
      * User-defined Window opacity (alpha transparency)
     GUI self-translation services
     GUI saves/loads its state from disk
     GUI minimizable to taskbar or to system tray
     Splash screen
     Trial protection (via the private Proteus library - compiled only when PROTEUS is defined)
     Event log
     Only one instance - prevents the user to start more than one instance of this app
     Accepts Drag and Drop.
     Create startmenu/desktop shortcut (on first run)
     Associates itself with its own file extension (app starts when the user double clicks a '.LightSaber' file in Explorer
=============================================================================================================}

INTERFACE

USES
  WinApi.Windows, WinApi.Messages, System.SysUtils, System.Classes, System.Actions,
  Vcl.Menus, Vcl.AppEvnts, Vcl.StdCtrls, Vcl.ComCtrls, Vcl.Forms, Vcl.Controls, Vcl.ExtCtrls, Vcl.ActnList, Vcl.Graphics,
  CoolTrayIcon,           {Delete this line if you don't have CoolTrayIcon library}
  {$IFDEF PROTEUS} cpProteus, cpProteusIO, {$ENDIF}
  LightCore.AppData, LightVcl.Visual.AppData, LightVcl.Common.SystemTime, LightVcl.Common.Clipboard, LightVcl.Visual.PathEdit, LightVcl.Visual.StatusBar, LightCore.GuiSettings, LightVcl.Visual.AppDataForm, LightCore, LightCore.Time;

TYPE
  TMainForm = class(TLightForm)
    actAbout    : TAction;
    actEnterKey : TAction;
    Actions     : TActionList;
    actLanguage : TAction;
    actSettings : TAction;
    actShowLog  : TAction;
    actUpdater  : TAction;
    AppEvents   : TApplicationEvents;
    btnProgress : TButton;
    btnShowLog  : TButton;
    Button1     : TButton;
    Button2     : TButton;
    Button3     : TButton;
    Button4     : TButton;
    Button5     : TButton;
    Button6     : TButton;
    Button7     : TButton;
    Button8     : TButton;
    Button9     : TButton;
    Button10    : TButton;
    Button11    : TButton;
    Button12    : TButton;
    MainMenu    : TMainMenu;
    mmo         : TMemo;
    mnuAbout    : TMenuItem;
    mnuEnterKey : TMenuItem;
    mnuFile     : TMenuItem;
    mnuInfo     : TMenuItem;
    mnuLanguage : TMenuItem;
    mnuSettings : TMenuItem;
    mnuUpdates  : TMenuItem;
    N1          : TMenuItem;
    pgCtrl      : TPageControl;
    pnlRight    : TPanel;
    tabLog      : TTabSheet;
    tabMain     : TTabSheet;
    tabProgress : TTabSheet;
    TrayIcon    : TCoolTrayIcon;
    btnStart    : TButton;
    StatBar     : TStatusBar;
    procedure actAboutExecute    (Sender: TObject);
    procedure actEnterKeyExecute (Sender: TObject);
    procedure actLanguageExecute (Sender: TObject);
    procedure actSettingsExecute (Sender: TObject);
    procedure actUpdaterExecute  (Sender: TObject);
    procedure AppEventsMinimize  (Sender: TObject);
    procedure btnProgressClick   (Sender: TObject);
    procedure btnSTARTClick      (Sender: TObject);
    procedure Button5Click       (Sender: TObject);
    procedure Button6Click       (Sender: TObject);
    procedure Button7Click       (Sender: TObject);
    procedure Button8Click       (Sender: TObject);
    procedure Button9Click       (Sender: TObject);
    procedure Button10Click      (Sender: TObject);
    procedure Button11Click      (Sender: TObject);
    procedure Button12Click      (Sender: TObject);
    procedure CanShowHint        (Sender: TObject);
    procedure FormClose          (Sender: TObject; var Action: TCloseAction);
    procedure TrayIconClick      (Sender: TObject);
    procedure actShowLogExecute  (Sender: TObject);
    procedure FormCreate         (Sender: TObject);
  protected
  private
    procedure WMDropFiles(VAR Msg: TWMDropFiles); message WM_DROPFILES;   { Demo: shows the dropped file in the title bar. Dropping is enabled in uInitialization via DragAcceptFiles. }
  public
    {$IFDEF PROTEUS}
    Proteus: TProteus;                       { Created in FormCreate, not in the DFM: a DFM object cannot sit inside an IFDEF }
    {$ENDIF}
    procedure FormPostInitialize; override;  { Called after the main form was fully created }
    procedure FormPreRelease; override;
    destructor Destroy; override;
    procedure FontSizeChanged;
 end;

VAR
   MainForm: TMainForm;
   GuiSettings: TGuiSettings;

IMPLEMENTATION {$R *.dfm}

USES
   WinApi.ShellApi,
   ciUpdater,
   LightVcl.Common.Translate,
   LightVcl.Visual.INIFile,
   LightVcl.Common.System,
   FormAbout,
   {$IFDEF PROTEUS} cpProteusAbout, {$ENDIF}
   FormSettings,
   FormTranslSelector,
   FormUpdaterNotifier,
   uInitialization;



{--------------------------------------------------------------------------------------------------
   APP START/CLOSE
--------------------------------------------------------------------------------------------------}
procedure TMainForm.FormCreate(Sender: TObject);
begin
  // Too early to do initialization here!
  // Initialization code is better done in LateInitialize which takes place AFTER the form was properly constructed!

  {$IFDEF AUTOPILOT}
  { The ONE exception to the rule above: this must be set before the form is shown for the first time, and
    the first show happens inside AppData.CreateMainForm - long before LateInitialization runs.
    TCoolTrayIcon calls SetForegroundWindow on every show of its owner form. Windows documents that call as
    the way to activate even a WS_EX_NOACTIVATE window, so it walks straight through the Autopilot startup
    gate in TLightForm and takes the keyboard away from whatever the user is typing in.
    Debug/Autopilot builds only - a Release build never reaches this line, so the shipped app is unchanged. }
  TrayIcon.FocusFormOnShow:= FALSE;
  {$ENDIF}

  { # Trial/License }
  {$IFDEF PROTEUS}
  { Same values the DFM object carried. uInitialization.LateInitialization overwrites the product fields. }
  Proteus:= TProteus.Create(Self);   // Owner frees it
  Proteus.ProductSecret:= 'MagicIngredient';
  Proteus.ProductVers  := 0;
  Proteus.ProductName  := 'My product';
  Proteus.RegKeyPath   := '\SOFTWARE\Microsoft\Windows\CurrentVersion\Defrag64\';
  {$ELSE}
  { No license library: hide the 'Enter key' menu item and button, and block its shortcut }
  actEnterKey.Visible:= FALSE;
  actEnterKey.Enabled:= FALSE;
  {$ENDIF}
end;


procedure TMainForm.FormPostInitialize;
begin
  inherited FormPostInitialize;

  uInitialization.LateInitialization;
  //btnStartClick(self);
  //actShowLogExecute(Self);    //temp
  // No Show here, deliberately. AppData.CreateMainForm already shows the main form
  // (LightVcl.Visual.AppData.pas:407-411), and the header of that same unit states the rule:
  // "In the DPR file these lines of code are not necessary anymore and you MUST remove them.
  // Application.Title := 'x'; MainForm.Show;". Template App Minimal already follows it.
end;



{--------------------------------------------------------------------------------------------------
 CLOSE
--------------------------------------------------------------------------------------------------}

procedure TMainForm.FormClose(Sender: TObject; var Action: TCloseAction);
begin
  Action:= caFree;
end;


{ Demo: accept files dropped from Windows Explorer.
  Dropping is enabled in uInitialization: DragAcceptFiles(MainForm.Handle, True). }
procedure TMainForm.WMDropFiles(VAR Msg: TWMDropFiles);
VAR
  i, Amount: Integer;
  FileName: array[0..MAX_PATH] of Char;
begin
  inherited;
  TRY
    Amount:= DragQueryFile(Msg.Drop, $FFFFFFFF, FileName, MAX_PATH);
    for i:= 0 to Amount-1 do
     begin
       DragQueryFile(Msg.Drop, i, FileName, MAX_PATH);
       Caption:= FileName;   // Demo: show the last dropped file in the title bar
     end;
  FINALLY
    DragFinish(Msg.Drop);
  END;
end;


{ Saves only, frees nothing: it can run twice.
  When it or SaveForm raises, the form stays open and the next close of the user calls it again (TLightForm.saveBeforeExit).
  So the open form must still find GuiSettings and Updater (actSettingsExecute, actUpdaterExecute), and the second call must find GuiSettings too.
  The two objects are freed in Destroy. }
procedure TMainForm.FormPreRelease;
begin
  inherited FormPreRelease;
  if GuiSettings <> NIL      { NIL if the program closes before uInitialization.LateInitialization created it }
  then GuiSettings.Save;
end;


{ Frees what uInitialization.LateInitialization created.
  After inherited: TLightForm.DoDestroy (called by inherited) may still run FormPreRelease, which uses GuiSettings.
  An application that called Application.Run destroys its forms before the finalization of LightVcl.Visual.AppData frees AppData,
  so the destructor of TUpdater can still save its settings to the INI file (see the comment in TAppData.Destroy). }
destructor TMainForm.Destroy;
begin
  inherited Destroy;
  FreeAndNil(GuiSettings);
  FreeAndNil(Updater);       { Its destructor saves the updater settings }
end;




{--------------------------------------------------------------------------------------------------
   MAIN
--------------------------------------------------------------------------------------------------}
procedure TMainForm.btnSTARTClick(Sender: TObject);
begin
  LightVcl.Common.System.CursorBusy;
  TRY
    Caption:= 'Started...';
    //actShowLogExecute(Sender);
    Application.DefaultFont.Size:= 11;
  FINALLY
    CursorNotBusy;
  END;
end;







{-------------------------------------------------------------------------------------------------------------
   STUFF
-------------------------------------------------------------------------------------------------------------}

{ Calculates the size of GUI after the user applies new font. Needs to be called manually. }
{ToDo: intercept the FontSizeChange msg }
procedure TMainForm.FontSizeChanged;
begin
  StatBar.Height:= Canvas.TextHeight('pT|')+ 8;
end;





{-------------------------------------------------------------------------------------------------------------
   MENUS
-------------------------------------------------------------------------------------------------------------}
procedure TMainForm.actAboutExecute(Sender: TObject);
begin
  {$IFDEF PROTEUS}
  cpProteusAbout.ShowAboutBox(Proteus, TRUE, TRUE);   // Fills the About box's license UI from Proteus
  {$ELSE}
  TfrmAboutApp.CreateFormModal(TRUE, TRUE);
  {$ENDIF}
end;


procedure TMainForm.actEnterKeyExecute(Sender: TObject);
begin
  {$IFDEF PROTEUS}
  Proteus.ShowEnterKeyBox;
  {$ENDIF}
end;


procedure TMainForm.actLanguageExecute(Sender: TObject);
begin
  TfrmTranslSelector.ShowAsModal;
end;


procedure TMainForm.actSettingsExecute(Sender: TObject);
begin
  TfrmSettings.CreateFormModal(GuiSettings);
  TrayIcon.MinimizeToTray:= AppData.Minimize2Tray;
end;


procedure TMainForm.actUpdaterExecute(Sender: TObject);
begin
  AppData.CreateFormModal(TFrmUpdater);
end;


procedure TMainForm.TrayIconClick(Sender: TObject);
begin
  TrayIcon.PutIconOnlyInTask;
end;


procedure TMainForm.AppEventsMinimize(Sender: TObject);
begin
 if AppData.Minimize2Tray
 then TrayIcon.PutIconOnlyInTray;
end;

 
procedure TMainForm.CanShowHint(Sender: TObject);
begin
  Application.ShowHint:= AppData.HintType <> htOff;
  if AppData.HintType = htStatBar
  then StatBar.SimpleText := GetLongHint(Application.Hint);
end; 



{-------------------------------------------------------------------------------------------------------------
   LOG
-------------------------------------------------------------------------------------------------------------}
procedure TMainForm.actShowLogExecute(Sender: TObject);
begin
  AppData.PopUpLogWindow;
end;



procedure TMainForm.Button5Click(Sender: TObject);
begin
  AppData.LogHint ('LogHint');
end;

procedure TMainForm.Button6Click(Sender: TObject);
begin
  AppData.LogInfo ('LogInfo');
end;

procedure TMainForm.Button7Click(Sender: TObject);
begin
  AppData.LogVerb ('LogVerb');
end;

procedure TMainForm.Button8Click(Sender: TObject);
begin
  AppData.LogImpo ('LogImpo');
end;

procedure TMainForm.Button9Click(Sender: TObject);
begin
  AppData.LogWarn ('LogWarn');
end;

procedure TMainForm.Button11Click(Sender: TObject);
begin
  AppData.LogError('LogError');
end;

procedure TMainForm.Button12Click(Sender: TObject);
begin
  AppData.LogBold ('LogBold');   ///nu merge
end;

procedure TMainForm.Button10Click(Sender: TObject);
begin
  AppData.LogEmptyRow;
end;






procedure TMainForm.btnProgressClick(Sender: TObject);
begin
 {
 USES Vcl.TaskBar
 Taskbar.ProgressState:= TTaskBarProgressState(2);
 for i:= 1 to 100 DO
  begin
   Taskbar.ProgressValue:=  Taskbar.ProgressValue+ 1;
   DelayEx(40);
  end;
 Taskbar.ProgressState:= TTaskBarProgressState(0);

 fastmm4.RegisterExpectedMemoryLeak(Taskbar); }
end;





end.
