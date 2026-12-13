UNIT FormSkinsDisk;

{=============================================================================================================
   2026.12.01
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   UNIVERSAL VCL STYLE LOADER (from disk)

   Loads VCL style files (.vsf) from AppSysDir\Skins\ and shows a visual selector dialog.
   LoadLastStyle MUST run before AppData.CreateMainForm - it RAISES otherwise.
   This dialog saves the choice and asks the user to restart.
   Exception, for beta testers only: when the file AppSysDir\BetaAllowChangeSkin exists, the style is applied
   without a restart, as soon as no modal form is open (TSkinApplier). Applied while the dialog is still open,
   it crashes the main menu (BUG 5).

   Ordering contract, the RTL trace behind it, the 5 known VCL bugs, INI key history and the consumer list:
     Docs\Skins-VCL.md
=============================================================================================================}

INTERFACE
{$DENYPACKAGEUNIT ON} {Prevents unit from being placed in a package. https://docwiki.embarcadero.com/RADStudio/Alexandria/en/Packages_(Delphi)#Naming_packages }

USES
  Winapi.Windows, System.SysUtils, System.Classes, System.UITypes,
  Vcl.StdCtrls, Vcl.Controls, Vcl.ExtCtrls, Vcl.Forms, Vcl.Themes,  {Vcl.Themes, Vcl.Styles MUST be present in the DPR file (before the Forms.pas) or at least here }
  LightVcl.Visual.AppDataForm;

TYPE
  TFormStyleDisk = class(TLightForm)
    lBox: TListBox;
    lblTop: TLabel;
    pnlBottom: TPanel;
    pnlBtm: TPanel;
    btnOK: TButton;
    btnSkinEditor: TButton;
    lblMoreSkinsTrial: TLabel;
    procedure FormCreate  (Sender: TObject);
    procedure lBoxClick   (Sender: TObject);
    procedure lblTopClick (Sender: TObject);
    procedure btnStyleEditorClick(Sender: TObject);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
    procedure btnOKClick(Sender: TObject);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
  private
    FOnDefaultstyle: TNotifyEvent;
    procedure PopulateStyles;
    procedure applyStyleLive(const DiskShortName: string);
  public
    procedure FormPreRelease; override;
    class procedure ShowAsModal; static;
  published
    property OnDefaultstyle: TNotifyEvent read FOnDefaultstyle write FOnDefaultstyle;    { Event handler called when default Windows theme is selected. }
  end;


CONST
   wwwSkinDesinger = 'https://www.bionixwallpaper.com/downloads/Skin_Designer/index.html';
   DefWinTheme     = 'Windows default theme';
   IniKeyStyle     = 'LastStyle';
   IniKeyStyleOld  = 'LastSkin';   { Pre-2026-02-23 key. Read-only fallback so INIs written before the rename still migrate forward. Docs\Skins-VCL.md }
   BetaLiveSkinFile= 'BetaAllowChangeSkin';  { Marker file in AppSysDir. When it exists, the chosen style is applied without a restart (beta testers only). }

{ Loads the last used style from INI. Call during app initialization.
  DefaultStyle: style filename used on first run (e.g. 'Graphite Green.vsf'). Empty string = default Windows theme.
  WARNING: must be called BEFORE AppData.CreateMainForm - it RAISES otherwise, in every build config. Docs\Skins-VCL.md }
procedure LoadLastStyle(const DefaultStyle: string= '');

{ The style the app is currently configured to use (filename, or DefWinTheme). Read-only view of the unit state. }
function CurrentStyle: string;



IMPLEMENTATION {$R *.dfm}

USES
   LightCore.Colors, LightCore.INIFileQuick, LightCore.AppData, LightVcl.Visual.AppData, LightVcl.Common.ExecuteShell,
   System.IOUtils, Vcl.AppEvnts, LightCore.IO, LightCore, LightVcl.Common.Dialogs;

TYPE
  { Applies the chosen skin later, from the main message loop (BUG 5 in Docs\Skins-VCL.md).
    A live skin change gives every form a new window, and the form frees its style hooks with the old one (TStyleEngine.DoRemoveControl).
    The selector is modal. When a main menu item opened it, the menu bar hook of the main form is still on the call stack:
    TMainMenuBarStyleHook.TrackMenuFromItem calls the OnClick of the item, and ProcessMenuLoop dispatches a queued call.
    That hook then goes on in freed memory when the selector closes: an access violation, or a write into a foreign block. }
  TSkinApplier = class(TComponent)
  private
    FEvents: TApplicationEvents;
    FPendingSkin: string;
    procedure appIdle(Sender: TObject; var Done: Boolean);
  public
    constructor Create(AOwner: TComponent); override;
    procedure Schedule(const DiskShortName: string);
  end;

CONST
  SkinApplierName = 'LightSkinApplier';

VAR
  { Unit variable, not a class var: LoadLastStyle runs before any form instance exists.
    Holds a short filename (not a full path) so the INI survives the app folder being moved. }
  CurrentStyleName: string;



{-----------------------------------------------------------------------------------------------------------------------
   UTILS
-----------------------------------------------------------------------------------------------------------------------}
function CurrentStyle: string;
begin
  Result:= CurrentStyleName;
end;


function GetStyleDir: string;
begin
  Result:= AppData.AppSysDir+ 'Skins\';
end;


{ Loads and applies a style from the styles directory.
  DiskShortName: style filename without path (e.g. 'MyStyle.vsf').
  Returns TRUE if the style was loaded and applied. }
function LoadstyleFromFile(const DiskShortName: string): Boolean;
var
  FullPath: string;
  Style: TStyleInfo;
begin
  FullPath:= GetStyleDir + DiskShortName;

  if NOT FileExists(FullPath)
  then EXIT(FALSE);

  try
    if NOT TStyleManager.IsValidStyle(FullPath, Style) then
    begin
      TAppDataCore.LogError('LoadStyleFromFile: not a valid VCL style: ' + FullPath);
      MessageError('Style is not valid: ' + FullPath);
      EXIT(FALSE);
    end;

    { TrySetStyle succeeds if the style is already loaded. If not, load it from file first. }
    if NOT TStyleManager.TrySetStyle(Style.Name, FALSE) then
    begin
      TStyleManager.LoadFromFile(FullPath);
      TStyleManager.SetStyle(Style.Name);
    end;
    Result:= TRUE;
  except
    { Log+show, then swallow. Cannot reraise: the caller (LoadLastStyle) runs in the DPR before
      Application.Run, where an unhandled exception aborts startup - and with ShowMainForm=FALSE
      its error box is invisible (Docs\Skins-VCL.md). IsValidStyle opens a TFileStream, so a locked
      or truncated file raises here. The app continues with the default Windows theme. }
    on E: Exception do
    begin
      TAppDataCore.LogError('LoadStyleFromFile [' + DiskShortName + ']: ' + E.ClassName + ' - ' + E.Message);
      MessageError('Error loading style: ' + E.Message);
      EXIT(FALSE);
    end;
  end;
end;


procedure LoadLastStyle(const DefaultStyle: string= '');
begin
  { Ordering guard. Applying a style with a live main form gives the form a new window handle. That frees the
    style hook of the form (an AV when menu code of that hook is still running, BUG 5) and silently unregisters DragAcceptFiles.
    (It also used to swallow the queued WM_POSTINIT; that one is fixed at the source since 2026-08-20 -
    see TLightForm.SchedulePostInitialize - but the two reasons above still stand.)
    Unconditional on purpose - the contract is "before CreateMainForm",
    not "before CreateMainForm if a style happens to be configured". RAISE, not Assert: assertions are
    compiled out in Release. Full reasoning: Docs\Skins-VCL.md }
  if Application.MainForm <> NIL
  then RAISE Exception.Create('LoadLastStyle must be called BEFORE AppData.CreateMainForm. Calling it later frees the style hook of the main form (a crash in its main menu), replaces the form handle, and can suppress FormPostInitialize.');

  { Current key first, then the pre-2026-02-23 one, then the caller's default. We only ever WRITE
    IniKeyStyle, so an old INI migrates forward on the first save. }
  CurrentStyleName:= LightCore.INIFileQuick.ReadString(IniKeyStyle, '');

  if CurrentStyleName = ''
  then CurrentStyleName:= LightCore.INIFileQuick.ReadString(IniKeyStyleOld, '');

  if CurrentStyleName = ''
  then CurrentStyleName:= DefaultStyle;

  if (CurrentStyleName <> '') AND (CurrentStyleName <> DefWinTheme)
  then LoadStyleFromFile(CurrentStyleName);
end;



{-----------------------------------------------------------------------------------------------------------------------
   SHOW FORM
-----------------------------------------------------------------------------------------------------------------------}

class procedure TFormStyleDisk.ShowAsModal;
begin
  AppData.CreateFormModal(TFormStyleDisk);
end;




{-----------------------------------------------------------------------------------------------------------------------
   FORM LIFECYCLE
-----------------------------------------------------------------------------------------------------------------------}

procedure TFormStyleDisk.FormCreate(Sender: TObject);
begin
  PopulateStyles;
  lblTop.Hint:= 'Style files are located in ' + GetStyleDir;
end;


procedure TFormStyleDisk.FormClose(Sender: TObject; var Action: TCloseAction);
begin
  Action:= TCloseAction.caFree;
end;


procedure TFormStyleDisk.FormPreRelease;
begin
  inherited;

  { Skip save if startup was improper (Initializing still TRUE). }
  if NOT AppData.Initializing
  then LightCore.INIFileQuick.WriteString(IniKeyStyle, CurrentStyleName);
end;


procedure TFormStyleDisk.btnOKClick(Sender: TObject);
begin
  Close;
end;


{ Closes form on Enter or Escape key }
procedure TFormStyleDisk.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  if (Key = vkEscape) or (Key = vkReturn) then Close;
end;



{-----------------------------------------------------------------------------------------------------------------------
   STYLE LIST POPULATION
-----------------------------------------------------------------------------------------------------------------------}

{ Clicking the label refreshes the style list }
procedure TFormStyleDisk.lblTopClick(Sender: TObject);
begin
  PopulateStyles;
end;


{ Fills the listbox with available styles from the styles directory }
procedure TFormStyleDisk.PopulateStyles;
var
  s, FullFileName: string;
begin
  lBox.Clear;
  lBox.Items.Add(DefWinTheme);  { First item is the default Windows theme }
  lblTop.Hint:= GetStyleDir;

  if NOT DirectoryExists(GetStyleDir) then
  begin
    lblTop.Caption:= 'The styles directory could not be located! ' + GetStyleDir + CRLF +
                     'Add styles then click here to refresh the list.';
    lblTop.Color:= clRedBright;
    lblTop.Transparent:= FALSE;
    EXIT;
  end;

  { Display all *.vsf files }
  for FullFileName in TDirectory.GetFiles(GetstyleDir, '*.vsf') do
  begin
    s:= ExtractFileName(FullFileName);
    lBox.Items.Add(s);
  end;

  { Select the user's current choice. Match on CurrentStyleName, NOT on TStyleManager.ActiveStyle.Name:
    the list holds .vsf FILENAMES ('CyanDusk.vsf') while ActiveStyle.Name is the style's internal name
    ('Cyan Dusk'), so the old lookup never matched and nothing was ever preselected.
    Assigning ItemIndex does not fire OnClick - it only sends LB_SETCURSEL (Vcl.StdCtrls.pas:7564-7573). }
  lBox.ItemIndex:= lBox.Items.IndexOf(CurrentStyleName);
  if lBox.ItemIndex < 0
  then lBox.ItemIndex:= 0;   { Windows default theme }
end;


{ TRUE when the file is a VCL style that can be loaded. IsValidStyle only reads the file; it does not register or apply the style. }
function styleFileIsValid(const DiskShortName: string): Boolean;
VAR Info: TStyleInfo;
begin
  TRY
    Result:= FileExists(GetStyleDir + DiskShortName)
         AND TStyleManager.IsValidStyle(GetStyleDir + DiskShortName, Info);
  EXCEPT
    { IsValidStyle opens a TFileStream (Vcl.Themes.pas, TStyleManager.IsValidStyle): a locked file raises EFileStreamError, a truncated one EReadError }
    on E: EStreamError do
     begin
      AppDataCore.LogError('styleFileIsValid [' + DiskShortName + ']: ' + E.ClassName + ' - ' + E.Message);
      Result:= FALSE;
     end;
  END;
end;


constructor TSkinApplier.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FEvents:= TApplicationEvents.Create(Self);
end;


procedure TSkinApplier.Schedule(const DiskShortName: string);
begin
  FPendingSkin:= DiskShortName;
  FEvents.OnIdle:= appIdle;
end;


{ TApplication.Idle is called by TApplication.HandleMessage, never by the message loop of the VCL menu bar hook
  (TMainMenuBarStyleHook.ProcessMenuLoop). A modal form runs HandleMessage too, with hook code below it on the stack,
  so the skin waits while one is open. With ModalLevel = 0 the caller is the loop of TApplication.Run. }
procedure TSkinApplier.appIdle(Sender: TObject; var Done: Boolean);
VAR Skin: string;
begin
  if Application.ModalLevel > 0 then EXIT;

  FEvents.OnIdle:= NIL;
  Skin:= FPendingSkin;
  FPendingSkin:= '';

  AppDataCore.LogWarn('Beta: applying skin live, without a restart: ' + Skin);
  if Skin = DefWinTheme
  then TStyleManager.SetStyle(TStyleManager.SystemStyleName)
  else LoadStyleFromFile(Skin);   { LoadStyleFromFile logs and shows its own error }
end;


{ One applier per application, owned by Application. }
function skinApplier: TSkinApplier;
begin
  Result:= Application.FindComponent(SkinApplierName) as TSkinApplier;
  if Result = NIL then
   begin
    Result:= TSkinApplier.Create(Application);
    Result.Name:= SkinApplierName;
   end;
end;


{ Beta testers only (the BetaLiveSkinFile marker). SetStyle is not called here: TSkinApplier calls it when no modal form is open. }
procedure TFormStyleDisk.applyStyleLive(const DiskShortName: string);
begin
  skinApplier.Schedule(DiskShortName);
  MesajGeneric('Beta tester mode: the new skin is applied without a restart, as soon as every dialog window is closed.');
end;


{ Persists the chosen skin and asks for a restart. Never calls SetStyle: a SetStyle while this dialog is open frees the
  style hook of the main form under the menu code that opened the dialog (BUG 5 in Docs\Skins-VCL.md).
  Beta testers get the skin without a restart, later (applyStyleLive).
  A file that is not a valid style is never saved: the current skin stays the one used at the next start. }
procedure TFormStyleDisk.lBoxClick(Sender: TObject);
VAR NewStyleName: string;
begin
  if lBox.ItemIndex < 0 then EXIT;

  NewStyleName:= lBox.Items[lBox.ItemIndex];
  if NewStyleName = CurrentStyleName
  then EXIT;

  if (NewStyleName <> DefWinTheme)
  AND NOT styleFileIsValid(NewStyleName) then
   begin
    AppDataCore.LogWarn('lBoxClick: not a valid VCL style: ' + GetStyleDir + NewStyleName);
    lBox.ItemIndex:= lBox.Items.IndexOf(CurrentStyleName);
    if lBox.ItemIndex < 0
    then lBox.ItemIndex:= 0;
    MessageWarning('This file is not a valid skin: ' + NewStyleName + CRLF + 'Your current skin was kept.');
    EXIT;
   end;

  CurrentStyleName:= NewStyleName;
  LightCore.INIFileQuick.WriteString(IniKeyStyle, CurrentStyleName);

  if FileExists(AppData.AppSysDir + BetaLiveSkinFile)
  then applyStyleLive(CurrentStyleName)
  else MesajGeneric('The new skin will be applied the next time you start ' + Application.Title + '.' + CRLF + CRLF +
                    'Close and reopen the application to see the change.');
end;


{ Opens local style editor if available, otherwise opens web-based designer }
procedure TFormStyleDisk.btnStyleEditorClick(Sender: TObject);
begin
  if FileExists(Appdata.AppSysDir + 'StyleDesigner.exe')
  then ExecuteFile(Appdata.AppSysDir + 'StyleDesigner.exe')
  else ExecuteURL(wwwSkinDesinger);
end;


end.
