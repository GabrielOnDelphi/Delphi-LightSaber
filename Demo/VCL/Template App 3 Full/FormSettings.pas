UNIT FormSettings;

{=============================================================================================================
   2026.12.13
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   The Settings form of this application.
   It inherits the generic tabs (System, Help, Interface) from TfrmSettingsBase in FrameVCL\FormSettingsBase.pas
   and adds one tab of its own, "User defined", bound to TGuiSettings (LightCore.GuiSettings.pas).

   Your own application:
     - copy this small unit, not the base form
     - replace the "User defined" tab and TGuiSettings with your own tab and your own TAppSettings descendant
     - never rename or delete an inherited control: hide it instead (rule in the header of FormSettingsBase.pas)
=============================================================================================================}

INTERFACE
{$DENYPACKAGEUNIT ON} {Prevents unit from being placed in a package. https://docwiki.embarcadero.com/RADStudio/Alexandria/en/Packages_(Delphi)#Naming_packages }

USES
  System.SysUtils, System.Classes,
  Vcl.StdCtrls, Vcl.ComCtrls, Vcl.Forms, Vcl.Controls, Vcl.Samples.Spin,
  LightCore.GuiSettings, FormSettingsBase, Vcl.Dialogs, Vcl.ExtCtrls, LightVcl.Visual.SpinEdit,
  LightVcl.Visual.RadioButton, LightVcl.Visual.PathEdit, LightVcl.Visual.CheckBox;

TYPE
  TfrmSettings = class(TfrmSettingsBase)
    tabUserDefined     : TTabSheet;
    grpUser            : TGroupBox;
    Label1             : TLabel;
    chkUser            : TCheckBox;
    spnUser            : TSpinEdit;
  private
    GuiSettings: TGuiSettings;    // Not owned. GUI Settings are created separatedly from the form because we want to access them even if the form is not running.
  protected
    procedure GuiFromObject; override;
    procedure ObjectFromGUI; override;
  public
    class procedure CreateFormModal(aGuiSettings: TGuiSettings);
 end;


IMPLEMENTATION {$R *.dfm}



{--------------------------------------------------------------------------------------------------
   CONSTRUCTOR
--------------------------------------------------------------------------------------------------}
class procedure TfrmSettings.CreateFormModal(aGuiSettings: TGuiSettings);
VAR frmSettings: TfrmSettings;
begin
 Assert(aGuiSettings <> NIL);

 frmSettings:= CreateHidden as TfrmSettings;
 frmSettings.GuiSettings:= aGuiSettings;
 frmSettings.ShowSettingsModal;    { Closed by mrOk/mrCancel. Set to caFree. }
end;




{--------------------------------------------------------------------------------------------------
   GUI <-> GuiSettings
--------------------------------------------------------------------------------------------------}
procedure TfrmSettings.GuiFromObject;
begin
 inherited GuiFromObject;   // The AppData controls

 Assert(GuiSettings <> NIL);
 chkUser.Checked:= GuiSettings.bUser;   // Replace this with your own code
 spnUser.Value  := GuiSettings.iUser;   // Replace this with your own code
end;


procedure TfrmSettings.ObjectFromGUI;
begin
 inherited ObjectFromGUI;   // The AppData controls

 Assert(GuiSettings <> NIL);
 GuiSettings.bUser:= chkUser.Checked;   // Replace this with your own code
 GuiSettings.iUser:= spnUser.Value;     // Replace this with your own code
end;


end.
