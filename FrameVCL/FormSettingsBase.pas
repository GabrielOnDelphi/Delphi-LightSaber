UNIT FormSettingsBase;

{=============================================================================================================
   2026.12.20
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   ANCESTOR FORM for the Settings form of an application (visual form inheritance).
   An application does not copy this form. It inherits from it:
      TfrmSettings = class(TfrmSettingsBase)
   with an 'inherited' DFM that holds only what the application adds.
   A fix made here reaches every application at its next build.

   The three generic tabs live here. Every control on them reads or writes a property of AppData:
     System    - start at Windows start-up (the close writes or removes the Run entry in the registry), start minimized, minimize to tray, show log on error, desktop shortcut, data folder, "Generate crash" (beta testers only)
     Help      - hints off / as tooltips / in status bar, hide the hint after N ms
     Interface - skins, font, opacity

   HOW A DESCENDANT ADDS ITS OWN SETTINGS
     1. In the designer: add a TTabSheet to the inherited pgCtrl and drop its controls on it.
     2. Override GuiFromObject and ObjectFromGUI: call inherited (which handles the AppData controls), then handle its own controls.
     3. Its own settings object (usually a descendant of TAppSettings, LightCore.AppSettings.pas):
        the application owns it, because the settings must exist even when the form is closed.
        The base form knows nothing of it. The descendant keeps a reference in a field of its own and
        declares its own CreateFormModal, which receives the object and passes it to the form before the form reads it:
           class procedure TfrmSettings.CreateFormModal(aGuiSettings: TGuiSettings);
           VAR frmSettings: TfrmSettings;
           begin
             Assert(aGuiSettings <> NIL);
             frmSettings:= CreateHidden as TfrmSettings;
             frmSettings.GuiSettings:= aGuiSettings;
             frmSettings.ShowSettingsModal;      // GuiFromObject, then ShowModal
           end;
        A descendant without a settings object of its own calls the inherited CreateFormModal (no parameters).
        It creates the class it is called on, so TfrmSettings.CreateFormModal creates a TfrmSettings.
     Example descendant: Demo\VCL\Template App 3 Full\FormSettings.pas

   HOW A DESCENDANT REMOVES A GENERIC CONTROL OR TAB
     It cannot delete an inherited component. It hides it: TabVisible:= FALSE on a tab, Visible:= FALSE on a control.

   RULE FOR THIS FORM: add controls, never rename or delete one. To retire a control, hide it.
     Why: a descendant DFM refers to the inherited components by name ('inherited chkAutoStartUp').
     Deleting, renaming, reparenting or even resizing a component here breaks every descendant DFM that sets a property of it.
     Delphi-PRAXiS thread 3534 "Delphi 10.4 deleting controls/components on ancient form causing AVs on inherited forms":
     access violations in the inherited forms until each one was opened in the designer and saved.
     A delete that must happen is done outside the IDE: first remove the 'inherited <name>' block from every descendant .dfm.
     Keep the component names as they are: the application copies of the old template form use the same names,
     so an application migrates by deleting its copied lines.

   IDE facts (measured in Delphi 13):
     - The designer opens a descendant when this unit is found only through the search path; the .dpr does not have to list it.
       Listing it in the .dpr is harmless.
     - A TTabSheet added in the descendant to the inherited pgCtrl works, and the saved descendant DFM holds only its own lines.
     - The IDE may write redundant copies of inherited properties into a descendant DFM: check the .dfm diff before each commit.
     - Delphi 13.1 on a 150 % monitor may change the size and font of a newly inherited form when the designer saves it (RSS-5135).
       Only the designer is affected, not the running program.

   Never auto-create this form or its descendant: it is created on demand by CreateFormModal.

   DON'T ADD IT TO ANY DPK! Applications compile it from source, like FormAbout.pas.
=============================================================================================================}

INTERFACE
{$DENYPACKAGEUNIT ON} {Prevents unit from being placed in a package. https://docwiki.embarcadero.com/RADStudio/Alexandria/en/Packages_(Delphi)#Naming_packages }

USES
  WinApi.Windows, WinApi.Messages,
  System.SysUtils, System.Classes,
  Vcl.StdCtrls, Vcl.ComCtrls, Vcl.Forms, Vcl.Controls, Vcl.Samples.Spin, Vcl.Dialogs, Vcl.ExtCtrls,
  LightVcl.Visual.INIFile, LightVcl.Visual.PathEdit, LightVcl.Visual.RadioButton, LightVcl.Visual.CheckBox, LightVcl.Visual.SpinEdit,
  LightCore.AppData, LightVcl.Visual.AppData, LightVcl.Visual.AppDataForm;

TYPE
  TfrmSettingsBase = class(TLightForm)
    FontDialog         : TFontDialog;
    pgCtrl             : TPageControl;
    tabSystem          : TTabSheet;
    tabHelp            : TTabSheet;
    tabInterface       : TTabSheet;
    btnCrash           : TButton;
    btnDesktopShortcut : TButton;
    btnFont            : TButton;
    btnSkins           : TButton;
    chkAutoStartUp     : TLightCheckBox;
    chkStartMinim      : TLightCheckBox;
    chkTrayIcon        : TLightCheckBox;
    chkLogOnError      : TCheckBox;
    GroupBox1          : TGroupBox;
    GroupHelp          : TGroupBox;
    grpSystem          : TGroupBox;
    lblHintHide        : TLabel;
    Path               : TlightPathEdit;
    radHintsOff        : TLightRadioButton;
    radHintsStatBar    : TLightRadioButton;
    radHintsTooltips   : TLightRadioButton;
    spnHideHint        : TSpinEdit;
    spnOpacity         : TCubicSpinEditSplit;
    procedure btnCrashClick           (Sender: TObject);
    procedure btnDesktopShortcutClick (Sender: TObject);
    procedure btnFontClick            (Sender: TObject);
    procedure btnSkinsClick           (Sender: TObject);
    procedure FontDialogApply         (Sender: TObject; Wnd: HWND);
    procedure FormAfterMonitorDpiChanged(Sender: TObject; OldDPI, NewDPI: Integer);
    procedure FormClose               (Sender: TObject; var Action: TCloseAction);
    procedure spnHideHintChange       (Sender: TObject);
    procedure spnOpacity2Change       (Sender: TObject);
  private
    procedure keepOpacity;
  protected
    procedure GuiFromObject; virtual;   // Fills the controls. A descendant overrides it, calls inherited, then fills its own controls.
    procedure ObjectFromGUI; virtual;   // Saves the controls. A descendant overrides it, calls inherited, then saves its own controls.

    class function CreateHidden: TfrmSettingsBase;   // Creates the class it is called on, hidden. For a descendant that must pass its own settings object before ShowSettingsModal.
    procedure ShowSettingsModal;                      // GuiFromObject, then ShowModal. The form frees itself on close (caFree).
  public
    procedure FormPostInitialize; override;
    procedure FormPreRelease; override;               // Saves the settings (ObjectFromGUI). Also runs on Esc and on the X button.
    class procedure CreateFormModal;                  // Creates the class it is called on and shows it modal
 end;


IMPLEMENTATION {$R *.dfm}

USES
   LightCore.INIFile, LightCore.Debugger, LightVcl.Common.Debugger, LightVcl.Common.Translate, LightVcl.Common.Dialogs, FormSkinsDisk, LightCore.Win.Shell;


{ The box shows a percent; AppData.Opacity and the INI file hold 50..255. 20 % = 51, the lowest whole percent that is not below 50. }
function opacityToPercent(Opacity: Integer): Integer;
begin
  Result:= Round(Opacity * 100 / 255);
end;


function percentToOpacity(Percent: Integer): Integer;
begin
  Result:= Round(Percent * 255 / 100);
end;



{--------------------------------------------------------------------------------------------------
   CONSTRUCTOR
--------------------------------------------------------------------------------------------------}
{ Self is the class this method is called on. So TfrmSettings.CreateHidden creates a TfrmSettings. }
class function TfrmSettingsBase.CreateHidden: TfrmSettingsBase;
begin
  TAppData.RaiseIfStillInitializing;
  AppData.CreateFormHidden(Self, Result);
end;


class procedure TfrmSettingsBase.CreateFormModal;
begin
  CreateHidden.ShowSettingsModal;
end;


procedure TfrmSettingsBase.ShowSettingsModal;
begin
  GuiFromObject;
  ShowModal;    { Closed by mrOk/mrCancel. Set to caFree. }
end;


procedure TfrmSettingsBase.FormPostInitialize;
begin
  inherited FormPostInitialize;
  CloseOnEscape:= TRUE;    { Set in code, not in the DFM: TLightForm is not registered with the IDE designer (no RegisterCustomModule), so a DFM line for it may stop the designer [UNVERIFIED] }
  FontDialog.Font.Assign(Font);
  btnCrash.Visible:= AppData.BetaTesterMode;
end;


procedure TfrmSettingsBase.FormPreRelease;
begin
  inherited;
  ObjectFromGUI;
end;




{ The window moved to a monitor with another Windows scale.
  To a smaller one, a spin edit stays too high: TSpinEdit.WMSize (Vcl.Samples.Spin.pas) raises it to the height of its font, and at that moment the font still has the old size.
  With Height = 0 the same WMSize gives it the height of its font now. Without a window there is no WMSize, and its height is already right. }
procedure TfrmSettingsBase.FormAfterMonitorDpiChanged(Sender: TObject; OldDPI, NewDPI: Integer);
begin
 if spnHideHint.HandleAllocated
 then spnHideHint.Height:= 0;
 spnOpacity.Height:= spnHideHint.Height;        { A panel with a spin edit of the same font. Not 0: its two labels would stay 0 pixels high }
end;


{--------------------------------------------------------------------------------------------------
 CLOSE
--------------------------------------------------------------------------------------------------}
{ Esc closes the form: CloseOnEscape is set in FormPostInitialize (TLightForm.CMDialogKey). Like the X button, the close saves the settings (FormPreRelease). }
procedure TfrmSettingsBase.FormClose(Sender: TObject; var Action: TCloseAction);
begin
 Action := caFree;
end;




{--------------------------------------------------------------------------------------------------
   GUI <-> AppData
--------------------------------------------------------------------------------------------------}
procedure TfrmSettingsBase.GuiFromObject;
begin
 Path            .Path    := AppData.UserPath;
 spnOpacity      .Value   := opacityToPercent(AppData.Opacity);
 chkAutoStartUp  .Checked := AppData.autoStartUp;
 chkStartMinim   .Checked := AppData.StartMinim;
 chkTrayIcon     .Checked := AppData.Minimize2Tray;
 radHintsOff     .Checked := AppData.HintType = htOff;
 radHintsTooltips.Checked := AppData.HintType = htTooltips;
 radHintsStatBar .Checked := AppData.HintType = htStatBar;
 spnHideHint     .Value   := AppData.HideHint;
 chkLogOnError   .Checked := AppData.RamLog.ShowonError;
end;


procedure TfrmSettingsBase.ObjectFromGUI;
begin
 AppData.UserPath      := Path.Path;
 keepOpacity;
 AppData.StartMinim    := chkStartMinim .Checked;
 AppData.Minimize2Tray := chkTrayIcon   .Checked;
 AppData.HideHint      := spnHideHint   .Value;
 AppData.ShowLogOnError:= chkLogOnError .Checked;     // through AppData, not RamLog: the setter passes it to RamLog and TAppDataCore.SaveSettings stores it

 if radHintsOff     .Checked then AppData.HintType := htOff else
 if radHintsTooltips.Checked then AppData.HintType := htTooltips else
 if radHintsStatBar .Checked then AppData.HintType := htStatBar
   else RAISE Exception.Create('Undefined HintType!');

 { AppData.AutoStartUp is only the stored Boolean. The Run entry in the registry is written or removed here, and only when the user changed the box }
 if chkAutoStartUp.Checked <> AppData.AutoStartUp then
   if AppData.RunSelfAtStartUp(chkAutoStartUp.Checked)     { HKCU\Software\Microsoft\Windows\CurrentVersion\Run }
   then AppData.AutoStartUp:= chkAutoStartUp.Checked
   else MessageWarning('Windows did not let the program change its start-up entry.');
end;




{--------------------------------------------------------------------------------------------------
   SETTINGS
--------------------------------------------------------------------------------------------------}
procedure TfrmSettingsBase.spnHideHintChange(Sender: TObject);
begin
  Application.HintHidePause:= spnHideHint.Value;                                 // Specifies the time interval to wait before hiding the Help Hint if the mouse has not moved from the control or menu item. Windows' default is 2500 ms
end;


procedure TfrmSettingsBase.btnDesktopShortcutClick(Sender: TObject);
begin
  LightCore.Win.Shell.CreateShortcut(AppData.AppName, TRUE);
end;


procedure TfrmSettingsBase.btnSkinsClick(Sender: TObject);
begin
  TFormStyleDisk.ShowAsModal;
end;


procedure TfrmSettingsBase.spnOpacity2Change(Sender: TObject);
begin
  keepOpacity;
end;


{ A percent that still stands for the stored value writes nothing: 253 shows as 99 %, and 99 % would store 252 }
procedure TfrmSettingsBase.keepOpacity;
begin
  if spnOpacity.Value <> opacityToPercent(AppData.Opacity)
  then AppData.Opacity:= percentToOpacity(spnOpacity.Value);   // The setter applies it to all open forms
end;




{--------------------------------------------------------------------------------------------------
   FONTS
--------------------------------------------------------------------------------------------------}
procedure TfrmSettingsBase.FontDialogApply(Sender: TObject; Wnd: HWND);
begin
  AppData.Font:= FontDialog.Font; // Apply this font to all existing forms.
end;


{ The button OK. Not in FontDialog.OnClose: TFontDialog.Execute stores the chosen font only after OnClose (Vcl.Dialogs.pas). }
procedure TfrmSettingsBase.btnFontClick(Sender: TObject);
begin
  FontDialog.Font:= AppData.Font;
  if FontDialog.Execute(Self.Handle)
  then AppData.Font:= FontDialog.Font;
end;




{-------------------------------------------------------------------------------------------------------------
   STUFF
-------------------------------------------------------------------------------------------------------------}
procedure TfrmSettingsBase.btnCrashClick(Sender: TObject);
begin
  GenerateCrashNIL;
end;


end.
