UNIT FormSkinsRes;

{=============================================================================================================
   2026.12.01
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   UNIVERSAL VCL SKIN LOADER (from resources)

   Loads VCL styles linked into the EXE via an $R directive on the .vsf and shows a visual selector dialog.
   Unlike FormSkinsDisk (which reads .vsf files from disk) this unit stores the style NAME, not a filename.
   It has NO "before CreateMainForm" guard and DOES apply styles live - a different contract on purpose.
   Live means: without a restart, as soon as no modal form is open (TResSkinApplier). A non-modal selector
   shows the new skin at once; a modal one shows it when it closes.

   Why the two units must not be unified, the z-order fix, and the known VCL bugs:
     Docs\Skins-VCL.md
=============================================================================================================}

INTERFACE
{$DENYPACKAGEUNIT ON} {Prevents unit from being placed in a package. https://docwiki.embarcadero.com/RADStudio/Alexandria/en/Packages_(Delphi)#Naming_packages }

USES
  Winapi.Windows, System.SysUtils, System.Classes,
  Vcl.StdCtrls, Vcl.Controls, Vcl.ExtCtrls, Vcl.Forms,
  Vcl.Themes, Vcl.Styles,  {Vcl.Themes, Vcl.Styles MUST be present in the DPR file (before the Forms.pas) or at least here }
  LightVcl.Visual.AppDataForm;

TYPE
  TfrmSkinRes = class(TLightForm)
    lBox: TListBox;
    lblTop: TLabel;
    pnlBottom: TPanel;
    pnlBtm: TPanel;
    btnOK: TButton;
    btnSkinEditor: TButton;
    lblMoreSkinsTrial: TLabel;
    procedure FormCreate  (Sender: TObject);
    procedure FormDestroy (Sender: TObject);
    procedure lBoxClick   (Sender: TObject);
    procedure lblTopClick (Sender: TObject);
    procedure btnSkinEditorClick(Sender: TObject);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
    procedure btnOKClick(Sender: TObject);
    procedure FormKeyPress(Sender: TObject; var Key: Char);
  private
    FOnDefaultStyle: TNotifyEvent;
    procedure PopulateStyles;
    procedure ReassertZOrder;
  public
    procedure FormPreRelease; override;
    class procedure ShowAsModal; static;
    { Shows the skin selector form. Modal=TRUE for modal dialog, FALSE for non-modal. }
    class procedure CreateForm(Modal: Boolean; Notify: TNotifyEvent= NIL); static;
  published
    property OnDefaultStyle: TNotifyEvent read FOnDefaultStyle write FOnDefaultStyle;    { Event handler called when default Windows theme is selected. }
  end;

CONST
  wwwSkinDesinger = 'https://www.bionixwallpaper.com/downloads/Skin_Designer/index.html';
  DefWinTheme     = 'Windows default theme';
  IniKeySkin      = 'LastSkin';   { This unit's LIVE key, holding a style NAME. Not the same as FormSkinsDisk's legacy 'LastSkin', which held a .vsf filename. Docs\Skins-VCL.md }

{ Loads the last used skin from INI. Call during app initialization.
  DefaultStyle: style NAME used on first run (e.g. 'Carbon', not 'Carbon.vsf'). Empty string = default Windows theme. }
procedure LoadLastStyle(const DefaultStyle: string= '');

{ The style the app is currently configured to use (style name, or DefWinTheme). Read-only view of the unit state. }
function CurrentStyle: string;



IMPLEMENTATION {$R *.dfm}

USES
  LightVcl.Common.ExecuteShell,
  LightCore.AppData,
  LightVcl.Visual.AppData,
  LightVcl.Visual.INIFile,
  LightVcl.Common. Translate,
  LightCore.INIFileQuick,
  Vcl.AppEvnts;

TYPE
  { Applies the chosen skin later, from the main message loop (BUG 5 in Docs\Skins-VCL.md).
    A live skin change gives every form a new window, and the form frees its style hooks with the old one (TStyleEngine.DoRemoveControl).
    When a main menu item opened a modal selector, the menu bar hook of the main form is still on the call stack and
    goes on in freed memory when the selector closes. The twin of this class, for skins on disk: TSkinApplier in FormSkinsDisk.pas. }
  TResSkinApplier = class(TComponent)
  private
    FEvents: TApplicationEvents;
    FPendingSkin: string;
    procedure appIdle(Sender: TObject; var Done: Boolean);
  public
    constructor Create(AOwner: TComponent); override;
    procedure Schedule(const StyleName: string);
  end;

CONST
  SkinApplierName = 'LightResSkinApplier';

VAR
  { Unit variable, not a class var: LoadLastStyle runs before any form instance exists. Holds the style NAME. }
  CurrentStyleName: string;



{-----------------------------------------------------------------------------------------------------------------------
   SKIN LOADING
-----------------------------------------------------------------------------------------------------------------------}
function CurrentStyle: string;
begin
  Result:= CurrentStyleName;
end;


procedure LoadLastStyle(const DefaultStyle: string= '');
begin
  CurrentStyleName:= LightCore.INIFileQuick.ReadString(IniKeySkin, DefaultStyle);

  if CurrentStyleName = ''
  then CurrentStyleName:= DefaultStyle;

  { TrySetStyle, not SetStyle: SetStyle raises ECustomStyleException when the INI-saved style is no longer
    linked into this build of the EXE, killing startup before any form exists. TrySetStyle keeps the default theme. }
  if (CurrentStyleName <> '') AND (CurrentStyleName <> DefWinTheme)
  then TStyleManager.TrySetStyle(CurrentStyleName, FALSE);
end;



{-----------------------------------------------------------------------------------------------------------------------
   SHOW FORM
-----------------------------------------------------------------------------------------------------------------------}

class procedure TfrmSkinRes.ShowAsModal;
begin
  AppData.CreateFormModal(TfrmSkinRes);
end;


{ Modal: TRUE for modal dialog, FALSE for non-modal.
  Non-modal is safer - after a live style change the modal form can lose its modal attribute (BUG 1 in Docs\Skins-VCL.md). }
class procedure TfrmSkinRes.CreateForm(Modal: Boolean; Notify: TNotifyEvent= NIL);
var
  frmEditor: TfrmSkinRes;
begin
  AppData.CreateFormHidden(TfrmSkinRes, frmEditor);
  frmEditor.OnDefaultStyle:= Notify;

  if Modal
  then frmEditor.ShowModal
  else frmEditor.Show;
end;


{-----------------------------------------------------------------------------------------------------------------------
   FORM LIFECYCLE
-----------------------------------------------------------------------------------------------------------------------}

procedure TfrmSkinRes.FormCreate(Sender: TObject);
begin
  PopulateStyles;
end;


procedure TfrmSkinRes.FormDestroy(Sender: TObject);
begin
  { The chosen skin is persisted in FormPreRelease (guaranteed single call, see TLightForm.saveBeforeExit).
    The form layout is saved automatically by TLightForm. Nothing else to clean up here. }
end;


procedure TfrmSkinRes.FormClose(Sender: TObject; var Action: TCloseAction);
begin
  Action:= TCloseAction.caFree;
end;


procedure TfrmSkinRes.FormPreRelease;
begin
  inherited;

  { Skip save if startup was improper (Initializing still TRUE). }
  if NOT AppData.Initializing
  then LightCore.INIFileQuick.WriteString(IniKeySkin, CurrentStyleName);
end;


procedure TfrmSkinRes.btnOKClick(Sender: TObject);
begin
  Close;
end;


{ Closes form on Enter or Escape key }
procedure TfrmSkinRes.FormKeyPress(Sender: TObject; var Key: Char);
begin
  if Key = #13 then Close;  // Enter
  if Key = #27 then Close;  // Escape
end;



{-----------------------------------------------------------------------------------------------------------------------
   STYLE LIST POPULATION
-----------------------------------------------------------------------------------------------------------------------}

{ Clicking the label refreshes the style list }
procedure TfrmSkinRes.lblTopClick(Sender: TObject);
begin
  PopulateStyles;
end;


{ Fills the listbox with the styles linked into the executable. Styles loaded from disk at runtime are not listed here.
  TStyleManager.StyleNames already includes 'Windows', so the default theme needs no separate entry. }
procedure TfrmSkinRes.PopulateStyles;
var
  StyleName: string;
begin
  lBox.Clear;

  for StyleName in TStyleManager.StyleNames do
    lBox.Items.Add(StyleName);

  { Select the currently active style in the list }
  lBox.ItemIndex:= lBox.Items.IndexOf(TStyleManager.ActiveStyle.Name);
end;


{ SetStyle recreates every form's window handle, which can drop the selector behind another form.
  TOPMOST + NOTOPMOST forces Windows to recompute z-order (BUG 1 in Docs\Skins-VCL.md). }
procedure TfrmSkinRes.ReassertZOrder;
begin
  SetWindowPos(Handle, HWND_TOPMOST,    0, 0, 0, 0, SWP_NOMOVE or SWP_NOSIZE);
  SetWindowPos(Handle, HWND_NOTOPMOST,  0, 0, 0, 0, SWP_NOMOVE or SWP_NOSIZE);
  SetForegroundWindow(Handle);
end;


constructor TResSkinApplier.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FEvents:= TApplicationEvents.Create(Self);
end;


procedure TResSkinApplier.Schedule(const StyleName: string);
begin
  FPendingSkin:= StyleName;
  FEvents.OnIdle:= appIdle;
end;


{ TApplication.Idle is called by TApplication.HandleMessage, never by the message loop of the VCL menu bar hook
  (TMainMenuBarStyleHook.ProcessMenuLoop). A modal form runs HandleMessage too, with hook code below it on the stack,
  so the skin waits while one is open. With ModalLevel = 0 the caller is the loop of TApplication.Run. }
procedure TResSkinApplier.appIdle(Sender: TObject; var Done: Boolean);
VAR
  Skin: string;
  i: Integer;
begin
  if Application.ModalLevel > 0 then EXIT;

  FEvents.OnIdle:= NIL;
  Skin:= FPendingSkin;
  FPendingSkin:= '';

  if Skin = DefWinTheme
  then TStyleManager.SetStyle(TStyleManager.SystemStyleName)
  else TStyleManager.SetStyle(Skin);

  { A non-modal selector is still open }
  for i:= 0 to Screen.CustomFormCount-1 do
    if Screen.CustomForms[i] is TfrmSkinRes
    then TfrmSkinRes(Screen.CustomForms[i]).ReassertZOrder;
end;


{ One applier per application, owned by Application. }
function skinApplier: TResSkinApplier;
begin
  Result:= Application.FindComponent(SkinApplierName) as TResSkinApplier;
  if Result = NIL then
   begin
    Result:= TResSkinApplier.Create(Application);
    Result.Name:= SkinApplierName;
   end;
end;


{ Records the selected style. SetStyle is not called here: TResSkinApplier calls it when no modal form is open.
  This unit was deliberately NOT converted to FormSkinsDisk's save-and-restart model - see Docs\Skins-VCL.md before changing it either way. }
procedure TfrmSkinRes.lBoxClick(Sender: TObject);
begin
  if lBox.ItemIndex < 0 then EXIT;

  CurrentStyleName:= lBox.Items[lBox.ItemIndex];
  skinApplier.Schedule(CurrentStyleName);

  if Application.ModalLevel > 0
  then lblTop.Caption:= 'The skin is applied when this window is closed';

  { The list holds TStyleManager.StyleNames, where the default theme is named SystemStyleName ('Windows'), not DefWinTheme }
  if ((CurrentStyleName = DefWinTheme) OR (CurrentStyleName = TStyleManager.SystemStyleName))
  AND Assigned(FOnDefaultStyle)
  then FOnDefaultStyle(Self);
end;


{ Opens local style editor if available, otherwise opens web-based designer }
procedure TfrmSkinRes.btnSkinEditorClick(Sender: TObject);
begin
  if FileExists(Appdata.AppSysDir + 'StyleDesigner.exe')
  then ExecuteFile(Appdata.AppSysDir + 'StyleDesigner.exe')
  else ExecuteURL(wwwSkinDesinger);
end;


end.
