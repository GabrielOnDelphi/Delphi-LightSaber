unit FormUpdaterSettings;
{-------------------------------------------------------------------------------------------------------------
   GUI for changing TUpdater settings

   2022-01-29
   THIS FORM IS USED BY MULTIPLE PROGRAMS.
   Do not localize it for a specific program! Instead link to this OR create a copy in project's dir.

   CubicCommonControls\Demo\LightUpdater\Tester_Updater.dpr
-------------------------------------------------------------------------------------------------------------}

INTERFACE
{$DENYPACKAGEUNIT ON} {Prevents unit from being placed in a package. https://docwiki.embarcadero.com/RADStudio/Alexandria/en/Packages_(Delphi)#Naming_packages }

USES
  Winapi.Windows, System.Classes, Vcl.Controls, Vcl.Forms, LightVcl.Visual.AppDataForm,Vcl.StdCtrls, Vcl.Samples.Spin, LightVcl.Visual.SpinEdit, LightVcl.Visual.CheckBox, Vcl.ExtCtrls,
  ciUpdater;

TYPE
  TfrmUpdaterSettings = class(TLightForm)
    btnTestInternet    : TButton;
    chkForceNewsFound  : TLightCheckBox;
    chkConnectFail     : TLightCheckBox;
    GroupBox1          : TGroupBox;
    grpInterval        : TGroupBox;
    lblHours           : TLabel;
    Container          : TPanel;
    spnHours           : TCubicSpinEdit;
    lblPrivacy         : TLabel;
    cmbWhen            : TComboBox;
    chkEveryStart      : TLabel;
    pnlBtm: TPanel;
    btnOK: TButton;
    btnApply: TButton;
    procedure btnApplyClick        (Sender: TObject);
    procedure btnTestInternetClick (Sender: TObject);
    procedure cmbWhenChange        (Sender: TObject);
    procedure FormClose            (Sender: TObject; var Action: TCloseAction);
    procedure FormCreate           (Sender: TObject);
    procedure FormDestroy          (Sender: TObject);
    procedure FormKeyPress         (Sender: TObject; var Key: Char);
  private
    procedure GuiFromObject;
    procedure ObjectFromGUI;
    procedure UpdateVisibility;
  public
    procedure Apply;
    class function CreateParented(Container: TWinControl): TfrmUpdaterSettings; static;
    class procedure CreateModal; static;
  end;

IMPLEMENTATION {$R *.dfm}

USES
   System.Math, LightCore, LightVcl.Common.Dialogs, LightCore.AppData, LightVcl.Visual.AppData
, LightCore.Internet; //, LightVcl.Visual.INIFile;



{--------------------------------------------------------------------------------------------------
   CREATE/DESTROY
--------------------------------------------------------------------------------------------------}

// Show in a container (parented)
class function TfrmUpdaterSettings.CreateParented(Container: TWinControl): TfrmUpdaterSettings;
begin
  TAppData.RaiseIfStillInitializing;
  AppData.CreateFormHidden(TfrmUpdaterSettings, Result);
  { Not Result.Container.Parent:= Container. The host form must be a TLightForm: it gives Container back to Result before the host is destroyed }
  (GetParentForm(Container, FALSE) as TLightForm).BorrowControl(Result.Container, Container);
  Result.btnApply.Visible:= TRUE;
  Result.btnOK.Visible:= FALSE;
  Result.Align:= alClient;
end;



// Show as form
class procedure TfrmUpdaterSettings.CreateModal;
begin
  TAppData.RaiseIfStillInitializing;
  AppData.CreateFormModal(TfrmUpdaterSettings);
end;



procedure TfrmUpdaterSettings.FormCreate(Sender: TObject);
begin
  Assert(Updater <> NIL, 'Updater not created! Create the global Updater before showing this form.');

  chkForceNewsFound.Visible:= AppData.BetaTesterMode;   { BT }
  Assert(cmbWhen.Items.Count = Ord(High(TCheckWhen))+1, 'cmbWhen.Count <> TCheckWhen');

  GuiFromObject;

  { Clear the debug flag for non-BetaTesters. Must run AFTER GuiFromObject, otherwise GuiFromObject
    immediately overwrites Checked with the persisted Updater.ForceNewsFound - a TRUE left over from
    a beta session would then survive invisibly (the checkbox is hidden) and ObjectFromGUI would write
    it straight back on Apply, so the updater would claim "news found" forever.

    LIMIT worth knowing before you add a call site: this only holds while the form is created with
    asPosOnly. LoadForm runs AFTER FormCreate (LightVcl.Visual.AppData.pas:461-463), so creating this
    form with asFull would restore chkForceNewsFound from the INI right over the reset below and the
    bug would be back. Every current call site - CreateParented, CreateModal, FormUpdaterNotifier.pas
    and the tests - uses the asPosOnly default. If that ever has to change, move this reset into
    FormPostInitialize, which runs after LoadForm. }
  if NOT chkForceNewsFound.Visible
  then chkForceNewsFound.Checked:= FALSE;
end;


procedure TfrmUpdaterSettings.FormClose(Sender: TObject; var Action: TCloseAction);
begin
  Action:= caFree;
end;


procedure TfrmUpdaterSettings.FormDestroy(Sender: TObject);
begin
  { Reparent the Container back onto Self before Apply.
    If CreateParented was used, Container.Parent points to the host control; reparenting must
    happen before Apply so the form's saved children still belong to it on destroy. }
  if Container.Parent <> Self
  then Container.Parent:= Self;

  { Guard against the host app freeing Updater before this form (shutdown-order hazard) -
    same protection as TFrmUpdater.FormDestroy in FormUpdaterNotifier. }
  if Updater <> NIL
  then Apply;
  //SaveForm(Self); now called automatically
end;







procedure TfrmUpdaterSettings.GuiFromObject;
begin
  //Caption:= IntToStr(length(TCheckWhen));
  cmbWhen.ItemIndex         := Ord(Updater.When);
  spnHours.Value            := Updater.CheckEvery;
  chkForceNewsFound.Checked := Updater.ForceNewsFound;
  chkConnectFail.Checked    := Updater.ShowConnectFail;

  UpdateVisibility;
end;


procedure TfrmUpdaterSettings.ObjectFromGUI;
begin
 Updater.When            := TCheckWhen(cmbWhen.ItemIndex);
 Updater.CheckEvery      := EnsureRange(spnHours.Value, spnHours.MinValue, spnHours.MaxValue);   { Value returns the text as typed. TSpinEdit corrects it only when the focus leaves the box, and Enter closes this form before that }
 Updater.ForceNewsFound  := chkForceNewsFound.Checked;
 Updater.ShowConnectFail := chkConnectFail.Checked;
end;



{--------------------------------------------------------------------------------------------------
   BUTTONS
--------------------------------------------------------------------------------------------------}
procedure TfrmUpdaterSettings.btnTestInternetClick(Sender: TObject);
begin
 Caption:= 'Checking.......';
 Update;
 Refresh;
 Caption:= ProgramConnect2InternetS;
 MessageInfo(Caption);
end;


procedure TfrmUpdaterSettings.UpdateVisibility;
begin
 spnHours.Enabled:= TCheckWhen(cmbWhen.ItemIndex) = cwHours;
 lblHours.Enabled:= TCheckWhen(cmbWhen.ItemIndex) = cwHours;

 if TCheckWhen(cmbWhen.ItemIndex) = cwNever then
  begin
    lblPrivacy.Visible:= TRUE;
    if spnHours.Value> 24
    then spnHours.Value:= 24;    { We set the standard value (if the user disabled the updater) }
  end
 else
   lblPrivacy.Visible:= FALSE;   { FMX twin parity: without this the privacy label stayed visible forever once cwNever had been selected }
end;


procedure TfrmUpdaterSettings.cmbWhenChange(Sender: TObject);
begin
 UpdateVisibility;

 if TCheckWhen(cmbWhen.ItemIndex) = cwNever
 then MessageWarning('Are you really really sure you want to disable the updater?' + CRLF + 'You will miss not only information about new features and discounts, but also information about critical updates!');
end;


procedure TfrmUpdaterSettings.FormKeyPress(Sender: TObject; var Key: Char);
begin
  if Key = #13 then Close;     { Enter  }
  if Key = #27 then Close;     { Escape }
end;



{--------------------------------------------------------------------------------------------------
   APPLY SETTINGS
--------------------------------------------------------------------------------------------------}
procedure TfrmUpdaterSettings.Apply;
begin
  UpdateVisibility;
  ObjectFromGUI;
  Updater.Save;
end;


procedure TfrmUpdaterSettings.btnApplyClick(Sender: TObject);
begin
  Apply;
end;




end.
