UNIT FormEmailServer;

{=============================================================================================================
   2026.04.21
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   SMTP SERVER SETTINGS FORM

   A universal form for configuring SMTP email server settings.
   Used by FormEmailComposer and other email-sending applications.

   USAGE:
     frmSmtpSettings:= TfrmSmtpSettings.Create(ParentForm);
     frmSmtpSettings.Initialize;  // REQUIRED - decrypts saved password
     frmSmtpSettings.Show;

   FEATURES:
     - Configurable SMTP host, port, username, password
     - TLS/SSL options (None, Implicit, Explicit, Required)
     - Gmail defaults preset
     - Password visibility toggle
     - Password encryption in INI file (XOR-based)

   SECURITY NOTE:
     Password is stored with simple XOR encoding - not cryptographically secure.
     Consider using stronger encryption for production applications.

   RATE LIMITS:
     Hostinger: max 60 emails/minute, 3000 emails/day
=============================================================================================================}

INTERFACE
{$DENYPACKAGEUNIT ON}  // Prevents unit from being placed in a package

{Hostinger: the max PHP emails per minute is 60 and your limit for emails per day is 3000 ? = 1 email at 24 sec  }

USES
  System.SysUtils, System.Classes, Vcl.Controls, Vcl.Forms, LightVcl.Visual.AppDataForm,Vcl.StdCtrls, Vcl.Samples.Spin, Vcl.ExtCtrls,
  IdSMTP, IdExplicitTLSClientServerBase, Vcl.ComCtrls, LightVcl.Visual.RadioButton, Vcl.Mask;

CONST
  DEFAULT_SMTP_HOST = 'smtp.Gmail.com';
  DEFAULT_SMTP_PORT = 587;

TYPE
  TfrmSmtpSettings = class(TLightForm)
    btnGMailDef   : TButton;
    btnShowPassword: TButton;  // Toggle password visibility
    edtPsw        : TLabeledEdit;
    edtUserName   : TLabeledEdit;
    grpSettings   : TGroupBox;
    grpTLS        : TGroupBox;  // TLS settings group
    lblPort       : TLabel;
    ledHost       : TLabeledEdit;
    radTslExpl    : TLightRadioButton;
    radTslImplic  : TLightRadioButton;
    radTslNone    : TLightRadioButton;
    radTslRequire : TLightRadioButton;
    spnPort       : TSpinEdit;
    inetAllowLessSecure: TLabel;
    procedure btnShowPasswordClick(Sender: TObject);
    procedure inetAllowLessSecureClick(Sender: TObject);
    procedure btnGMailDefClick    (Sender: TObject);
    procedure FormCreate          (Sender: TObject);
  private
    FInitialized: Boolean;
    function GetTLSMode: TIdUseTLS;
  public
    procedure SaveForm; override;
    procedure UseExternalMailer(SMTP: TIdSMTP);
    procedure UseInternalMailer(SMTP: TIdSMTP);
    function  IsValid(SMTP: TIdSMTP): Boolean;
    procedure Initialize;
  end;


IMPLEMENTATION {$R *.dfm}

USES
  LightCore.AppData, LightCore.EncodeXOR, LightVcl.Visual.INIFile, LightVcl.Common.ExecuteShell;

CONST
  AppPasswordURL = 'https://support.google.com/mail/answer/185833';   { Google: "Sign in with app passwords". An app password needs 2-Step Verification }


{ Form creation - initialization is deferred to Initialize method }
procedure TfrmSmtpSettings.FormCreate(Sender: TObject);
begin
  // Initialization is done in Initialize method after INI loading
end;


procedure TfrmSmtpSettings.inetAllowLessSecureClick(Sender: TObject);
begin
  ExecuteURL(AppPasswordURL);
end;


{ Initializes the form after creation: loads the saved settings, then decrypts the password.
  IMPORTANT: Must be called after the form is created (see USAGE in the unit header).

  Persistence: this form is documented to be created MANUALLY (TfrmSmtpSettings.Create), not via
  AppData.CreateForm. A manually-created TLightForm has AutoState=asUndefined, so AppData never calls
  LoadForm and saveBeforeExit never calls SaveForm - the SMTP settings were silently NOT persisted.
  Fix: when AutoState is still asUndefined we self-manage persistence (asFull + LoadForm). Instances
  created via AppData.CreateForm keep their AppData-assigned AutoState and are not loaded twice. }
procedure TfrmSmtpSettings.Initialize;
begin
  if AutoState = asUndefined then
    begin
      AutoState:= asFull;
      LoadForm;               // Loads host/port/user + the ENCODED password from the INI file
    end;

  edtPsw.Text:= SimpleDecode(edtPsw.Text);
  FInitialized:= TRUE;
end;


{ Writes the password ENCODED to the INI file, then puts the plain password back into edtPsw.
  The encoding must not be in FormPreRelease, because the save step can run more than once on the same open form:
  when SaveForm raises, the form stays open and the next close of the user runs FormPreRelease and SaveForm again (TLightForm.saveBeforeExit).
  An encode there would encode the password twice, and would leave the encoded text in edtPsw of a form that stays alive (closed with caHide), so UseExternalMailer would send the wrong password.
  Not initialized: edtPsw still holds the password as loaded (encoded), so it is saved as it is. }
procedure TfrmSmtpSettings.SaveForm;
begin
  if NOT FInitialized then
    begin
      inherited SaveForm;
      EXIT;
    end;

  VAR PlainPsw:= edtPsw.Text;
  edtPsw.Text:= SimpleEncode(PlainPsw);
  try
    inherited SaveForm;
  finally
    edtPsw.Text:= PlainPsw;
  end;
end;


{ Returns the TLS mode based on which radio button is selected }
function TfrmSmtpSettings.GetTLSMode: TIdUseTLS;
begin
  if radTslImplic.Checked
  then Result:= utUseImplicitTLS
  else
    if radTslExpl.Checked
    then Result:= utUseExplicitTLS
    else
      if radTslRequire.Checked
      then Result:= utUseRequireTLS
      else Result:= utNoTLSSupport;  // Default if none selected
end;


{ Validates that SMTP settings are properly configured.
  Returns True if all required fields are filled and valid. }
function TfrmSmtpSettings.IsValid(SMTP: TIdSMTP): Boolean;
begin
  Assert(SMTP <> NIL, 'SMTP component cannot be nil');

  Result:= (Trim(SMTP.UserName) <> '') and
           (Trim(SMTP.UserName) <> 'YourAddress@Gmail.com') and  // Not the placeholder
           (Trim(SMTP.Password) <> '') and
           (Trim(SMTP.Host) <> '') and
           (SMTP.Port > 0) and
           (radTslNone.Checked or radTslImplic.Checked or radTslExpl.Checked or radTslRequire.Checked);
end;



{--------------------------------------------------------------------------------------------------
   SMTP CONFIGURATION
--------------------------------------------------------------------------------------------------}

{ Configures SMTP component with user-specified external server settings.
  Disconnects any existing connection before applying new settings. }
procedure TfrmSmtpSettings.UseExternalMailer(SMTP: TIdSMTP);
begin
  Assert(SMTP <> NIL, 'SMTP component cannot be nil');
  Assert(FInitialized, 'Initialize must be called before UseExternalMailer (password still encoded)');

  // Disconnect if already connected
  if SMTP.Connected
  then SMTP.Disconnect;

  // Apply settings from form
  SMTP.UseTLS:= GetTLSMode;
  SMTP.Password:= edtPsw.Text;
  SMTP.Username:= edtUserName.Text;
  SMTP.Port:= spnPort.Value;
  SMTP.Host:= ledHost.Text;
end;


{ Configures SMTP component with internal/default mailer settings.
  Note: Internal credentials should be configured externally for security. }
procedure TfrmSmtpSettings.UseInternalMailer(SMTP: TIdSMTP);
begin
  Assert(SMTP <> NIL, 'SMTP component cannot be nil');
  Assert(FInitialized, 'Initialize must be called before UseInternalMailer');

  // Disconnect if already connected
  if SMTP.Connected
  then SMTP.Disconnect;

  SMTP.UseTLS:= utUseExplicitTLS;
  SMTP.Password:= '';  // Should be configured via external secure method
  SMTP.Username:= '';  // Should be configured via external secure method
  SMTP.Port:= DEFAULT_SMTP_PORT;
  SMTP.Host:= DEFAULT_SMTP_HOST;
end;


{ Fills in default Gmail SMTP settings as a starting point.
  User still needs to enter their own credentials. }
procedure TfrmSmtpSettings.btnGMailDefClick(Sender: TObject);
begin
  ledHost.Text := DEFAULT_SMTP_HOST;
  spnPort.Value:= DEFAULT_SMTP_PORT;
  edtUserName.Text:= 'YourAddress@Gmail.com';  // Placeholder - user must change
  radTslExpl.Checked:= TRUE;
  inetAllowLessSecure.Visible:= TRUE;
end;





{--------------------------------------------------------------------------------------------------
   UI HELPERS
--------------------------------------------------------------------------------------------------}

{ Toggles password visibility between hidden (asterisks) and visible (plain text) }
procedure TfrmSmtpSettings.btnShowPasswordClick(Sender: TObject);
begin
  if edtPsw.PasswordChar = #0
  then edtPsw.PasswordChar:= '*'
  else edtPsw.PasswordChar:= #0;
end;


end.
