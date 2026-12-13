UNIT FormMain;

{=============================================================================================================
   2026.10.06
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Use this as a template when you start a new commercial application
--------------------------------------------------------------------------------------------------------------

=============================================================================================================}

INTERFACE

USES
  WinApi.ShellApi, WinApi.Windows, WinApi.Messages, System.SysUtils, System.Classes, System.Actions,
  Vcl.Menus, Vcl.AppEvnts, Vcl.StdCtrls, Vcl.ComCtrls, Vcl.Forms, Vcl.Controls, Vcl.ExtCtrls, Vcl.ActnList, Vcl.Graphics, CoolTrayIcon,
  {$IFDEF PROTEUS} cpProteus, cpProteusIO, {$ENDIF}
  LightCore.AppData, LightVcl.Visual.AppData, LightVcl.Common.SystemTime, LightVcl.Common.Clipboard, LightVcl.Visual.PathEdit, LightVcl.Visual.StatusBar, LightCore.GuiSettings, LightVcl.Visual.AppDataForm, LightCore, LightCore.Time,
  FrameLogDemo, Vcl.Samples.Spin, LightVcl.Visual.SpinEdit, LightVcl.Visual.CheckBox,
  LightVcl.Visual.RadioButton;

TYPE
  TfrmMain = class(TLightForm)
    actAbout     : TAction;
    actEnterKey  : TAction;
    Actions      : TActionList;
    actLanguage  : TAction;
    actSettings  : TAction;
    actSkins     : TAction;
    actUpdater   : TAction;
    AppEvents    : TApplicationEvents;
    btnStart     : TButton;
    chkBox1      : TLightCheckBox;
    chkBox2      : TLightCheckBox;
    FrameLog     : TFrameLog;
    MainMenu     : TMainMenu;
    mmo          : TMemo;
    mnuAbout     : TMenuItem;
    mnuEnterKey  : TMenuItem;
    mnuFile      : TMenuItem;
    mnuInfo      : TMenuItem;
    mnuLanguage  : TMenuItem;
    mnuSettings  : TMenuItem;
    mnuSkins     : TMenuItem;
    mnuUpdates   : TMenuItem;
    N1           : TMenuItem;
    pgCtrl       : TPageControl;
    pnlRight     : TPanel;
    RadioButton1 : TLightRadioButton;
    RadioButton2 : TLightRadioButton;
    Settings1    : TMenuItem;
    StatBar      : TStatusBar;
    tabLog       : TTabSheet;
    tabMain      : TTabSheet;
    TrayIcon     : TCoolTrayIcon;
    procedure actAboutExecute    (Sender: TObject);
    procedure actEnterKeyExecute (Sender: TObject);
    procedure actLanguageExecute (Sender: TObject);
    procedure actSettingsExecute (Sender: TObject);
    procedure actUpdaterExecute  (Sender: TObject);
    procedure AppEventsMinimize  (Sender: TObject);
    procedure btnSTARTClick      (Sender: TObject);
    procedure CanShowHint        (Sender: TObject);
    procedure FormClose          (Sender: TObject; var Action: TCloseAction);
    procedure TrayIconClick      (Sender: TObject);
    procedure FormCreate         (Sender: TObject);
    procedure actSkinsExecute    (Sender: TObject);
  protected
  private
    procedure WMDropFiles(VAR Msg: TWMDropFiles); message WM_DROPFILES;   { Demo: shows the dropped file in the title bar. Dropping is enabled in CreateWnd }
    procedure WMCopyData (VAR Msg: TWMCopyData);  message WM_COPYDATA;    { Single instance: receives the command line of a second instance }
  protected
    procedure CreateParams(VAR Params: TCreateParams); override;
    procedure CreateWnd; override;
  public
    {$IFDEF PROTEUS}
    Proteus: TProteus;                       { Created in FormCreate, not in the DFM: a DFM object cannot sit inside an IFDEF }
    {$ENDIF}
    procedure FormPostInitialize; override;  { Called after the main form was fully created }
    procedure FormPreRelease; override;
    destructor Destroy; override;
 end;

VAR
   frmMain: TfrmMain;
   GuiSettings: TGuiSettings;

IMPLEMENTATION {$R *.dfm}

USES
   uInitialization, ciUpdater,
   LightVcl.Common.Translate, LightVcl.Visual.INIFile, LightVcl.Common.System,
   {$IFDEF PROTEUS} cpProteusAbout, {$ENDIF}
   FormAbout, FormSkinsDisk, FormSettings, FormTranslSelector, FormUpdaterNotifier;



{--------------------------------------------------------------------------------------------------
   APP START/CLOSE
--------------------------------------------------------------------------------------------------}
procedure TfrmMain.FormCreate(Sender: TObject);
begin
  // Too early to do initialization here!
  // Initialization code is better done in LateInitialize which takes place AFTER the form was properly constructed!

  {$IFDEF AUTOPILOT}
  { This line breaks the rule above on purpose: it cannot wait for LateInitialization.
    TCoolTrayIcon calls SetForegroundWindow every time this form is shown.
    That call takes the keyboard away from the program the user is typing in.
    The Autopilot startup gate in TLightForm (the WS_EX_NOACTIVATE style) cannot stop it,
    because Microsoft documents SetForegroundWindow as the way to activate even a WS_EX_NOACTIVATE window.
    AppData.CreateMainForm shows the form for the first time, long before LateInitialization runs,
    so the switch must be set here, before that first show.
    Side effect: restoring the window from the tray no longer brings it to the front either.
    AUTOPILOT is defined only in the Debug build, so a Release build keeps the normal behavior. }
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


procedure TfrmMain.FormPostInitialize;
begin
  inherited FormPostInitialize;
  uInitialization.LateInitialization;
end;



{ Single instance: the window class name is how a second instance finds this one (TAppData.InstanceRunning) }
procedure TfrmMain.CreateParams(VAR Params: TCreateParams);
begin
  inherited;
  AppData.SetSingleInstanceName(Params);
end;


{ Here and not in LateInitialization: applying a skin recreates the window handle, and the new handle does not accept dropped files until DragAcceptFiles is called for it again }
procedure TfrmMain.CreateWnd;
begin
  inherited;
  DragAcceptFiles(Handle, TRUE);
end;


{--------------------------------------------------------------------------------------------------
 CLOSE
--------------------------------------------------------------------------------------------------}

procedure TfrmMain.FormClose(Sender: TObject; var Action: TCloseAction);
begin
  Action:= caFree;
end;


{ It can run twice.
  When it or SaveForm raises, the form stays open and the next close of the user calls it again (TLightForm.saveBeforeExit).
  So the open form must still find GuiSettings and Updater (actSettingsExecute, actUpdaterExecute), and the second call must find GuiSettings too.
  The two objects are freed in Destroy. }
procedure TfrmMain.FormPreRelease;
begin
  inherited FormPreRelease;
  if GuiSettings <> NIL      { NIL if the program closes before uInitialization.LateInitialization created it }
  then GuiSettings.Save;
end;


{ Frees what uInitialization.LateInitialization created.
  After inherited: TLightForm.DoDestroy (called by inherited) may still run FormPreRelease, which uses GuiSettings.
  An application that called Application.Run destroys its forms before the finalization of LightVcl.Visual.AppData frees AppData,
  so the destructor of TUpdater can still save its settings to the INI file (see the comment in TAppData.Destroy). }
destructor TfrmMain.Destroy;
begin
  inherited Destroy;
  FreeAndNil(GuiSettings);
  FreeAndNil(Updater);       { Its destructor saves the updater settings }
end;




{--------------------------------------------------------------------------------------------------
   MAIN
--------------------------------------------------------------------------------------------------}
procedure TfrmMain.btnSTARTClick(Sender: TObject);
begin
  LightVcl.Common.System.CursorBusy;
  TRY
    Caption:= 'Started...';
    Application.DefaultFont.Size:= 11;
  FINALLY
    CursorNotBusy;
  END;
end;


{ Single instance: a second instance of this app sent us its command line and closed. ExtractData already brought this window to front. }
procedure TfrmMain.WMCopyData(VAR Msg: TWMCopyData);
VAR FileName: string;
begin
  if AppData.ExtractData(Msg, FileName)
  then Caption:= FileName   // Demo: show the file that the user opened (double click on a '.LightSaber' file)
  else
    if Msg.Result = 0       // Not our message
    then inherited;
end;


{ Demo: accept files dropped from Windows Explorer }
procedure TfrmMain.WMDropFiles(VAR Msg: TWMDropFiles);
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








{-------------------------------------------------------------------------------------------------------------
   MENUS
-------------------------------------------------------------------------------------------------------------}
procedure TfrmMain.actAboutExecute(Sender: TObject);
begin
  {$IFDEF PROTEUS}
  cpProteusAbout.ShowAboutBox(Proteus, TRUE, TRUE);   // Fills the About box's license UI from Proteus
  {$ELSE}
  TfrmAboutApp.CreateFormModal(TRUE, TRUE);
  {$ENDIF}
end;


procedure TfrmMain.actEnterKeyExecute(Sender: TObject);
begin
  {$IFDEF PROTEUS}
  Proteus.ShowEnterKeyBox;
  {$ENDIF}
end;


procedure TfrmMain.actLanguageExecute(Sender: TObject);
begin
  TfrmTranslSelector.ShowAsModal;
end;


procedure TfrmMain.actSettingsExecute(Sender: TObject);
begin
  TfrmSettings.CreateFormModal(GuiSettings);
  TrayIcon.MinimizeToTray:= AppData.Minimize2Tray;
end;


procedure TfrmMain.actUpdaterExecute(Sender: TObject);
begin
  AppData.CreateFormModal(TFrmUpdater);
end;


procedure TfrmMain.TrayIconClick(Sender: TObject);
begin
  TrayIcon.PutIconOnlyInTask;
end;


procedure TfrmMain.AppEventsMinimize(Sender: TObject);
begin
 if AppData.Minimize2Tray
 then TrayIcon.PutIconOnlyInTray;
end;

 
procedure TfrmMain.CanShowHint(Sender: TObject);
begin
  Application.ShowHint:= AppData.HintType <> htOff;
  if AppData.HintType = htStatBar
  then StatBar.SimpleText := GetLongHint(Application.Hint);
end;



procedure TfrmMain.actSkinsExecute(Sender: TObject);
begin
  TFormStyleDisk.ShowAsModal;
end;

end.
