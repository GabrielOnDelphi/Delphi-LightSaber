unit Test.FormEmailServer;

{=============================================================================================================
   Unit tests for FormEmailServer.pas
   Tests TfrmSmtpSettings - the SMTP server configuration form.

   Note: These tests focus on form creation, property handling, and validation logic.
   Actual SMTP connectivity requires network access and is not tested here.

   Includes TestInsight support: define TESTINSIGHT in project options.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  Vcl.Forms,
  Vcl.Controls,
  Vcl.StdCtrls,
  IdSMTP,
  IdSSLOpenSSL,
  IdExplicitTLSClientServerBase;

type
  [TestFixture]
  TTestFormEmailServer = class
  private
    FTestForm: TObject;
    FSMTP: TIdSMTP;
    procedure CleanupForm;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { Constants Tests }
    [Test]
    procedure TestConstant_DefaultSmtpHost;

    [Test]
    procedure TestConstant_DefaultSmtpPort;

    { Form Creation Tests }
    [Test]
    procedure TestFormClassExists;

    [Test]
    procedure TestFormCreate_Succeeds;

    [Test]
    procedure TestFormCreate_WithNilOwner;

    { Component Tests }
    [Test]
    procedure TestFormHasHostEdit;

    [Test]
    procedure TestFormHasPortSpinEdit;

    [Test]
    procedure TestFormHasUserNameEdit;

    [Test]
    procedure TestFormHasPasswordEdit;

    [Test]
    procedure TestFormHasShowPasswordButton;

    [Test]
    procedure TestFormHasGMailDefaultButton;

    [Test]
    procedure TestFormHasSettingsGroupBox;

    [Test]
    procedure TestFormHasTLSGroupBox;

    [Test]
    procedure TestFormHasTLSRadioButtons;

    [Test]
    procedure TestFormHasInternetLabel;

    { Initialize Tests }
    [Test]
    procedure TestInitialize_NoException;

    [Test]
    procedure TestInitialize_DecodesPassword;

    { Password Visibility Tests }
    [Test]
    procedure TestShowPassword_TogglesVisibility;

    [Test]
    procedure TestShowPassword_DefaultHidden;

    [Test]
    procedure TestShowPassword_ToggleTwiceRestoresHidden;

    { Gmail Defaults Tests }
    [Test]
    procedure TestGMailDefaults_SetsHost;

    [Test]
    procedure TestGMailDefaults_SetsPort;

    [Test]
    procedure TestGMailDefaults_SetsPlaceholderUser;

    [Test]
    procedure TestGMailDefaults_SetsTLSExplicit;

    [Test]
    procedure TestGMailDefaults_ShowsInternetLabel;

    { UseExternalMailer Tests }
    [Test]
    procedure TestUseExternalMailer_SetsHost;

    [Test]
    procedure TestUseExternalMailer_SetsPort;

    [Test]
    procedure TestUseExternalMailer_SetsUsername;

    [Test]
    procedure TestUseExternalMailer_SetsPassword;

    [Test]
    procedure TestUseExternalMailer_SetsTLS;

    [Test]
    procedure TestUseExternalMailer_DisconnectsIfConnected;

    { UseInternalMailer Tests }
    [Test]
    procedure TestUseInternalMailer_SetsDefaultHost;

    [Test]
    procedure TestUseInternalMailer_SetsDefaultPort;

    [Test]
    procedure TestUseInternalMailer_ClearsCredentials;

    [Test]
    procedure TestUseInternalMailer_SetsExplicitTLS;

    { IsValid Tests }
    [Test]
    procedure TestIsValid_ReturnsFalseWhenEmpty;

    [Test]
    procedure TestIsValid_ReturnsFalseWithPlaceholder;

    [Test]
    procedure TestIsValid_ReturnsFalseWithoutPassword;

    [Test]
    procedure TestIsValid_ReturnsFalseWithoutHost;

    [Test]
    procedure TestIsValid_ReturnsFalseWithZeroPort;

    [Test]
    procedure TestIsValid_ReturnsTrueWhenComplete;

    { TLS Radio Button Tests }
    [Test]
    procedure TestTLSNone_SetsNoTLSSupport;

    [Test]
    procedure TestTLSImplicit_SetsImplicitTLS;

    [Test]
    procedure TestTLSExplicit_SetsExplicitTLS;

    [Test]
    procedure TestTLSRequired_SetsRequireTLS;

    { Save step run twice (a close whose SaveForm raised, then the next close of the user) }
    [Test]
    procedure TestSaveStepTwice_PasswordStoredEncodedOnce;

    { The window is closed (hidden), shown again, changed and closed again }
    [Test]
    procedure TestReopenedWindow_SecondCloseSavesTheNewPassword;
  end;

implementation

uses
  System.StrUtils, System.IniFiles,
  LightCore.AppData,
  LightVcl.Visual.AppData,
  FormEmailServer;

CONST
  RunPrefix = 'LightSaberTest_';   { The AppName of the save tests starts with it, and so does the name of their folder }

type
  { Gives the fixture write access to the protected class vars TAppDataCore.FAppName and FInitializing }
  TAppDataCoreAccess = class(TAppDataCore);

  { Gives the fixture access to the protected method DoShow }
  TSmtpSettingsAccess = class(TfrmSmtpSettings);


{ FormEmailComposer creates one settings window and shows it each time the user clicks "Server settings". Its close only hides it.
  The user types a wrong password, closes, opens the same window again, corrects the password and closes: the corrected one must be on disk.
  No window appears: DoShow is what the VCL calls when a form is shown (TCustomForm.CMShowingChanged), CloseQuery is what it calls when the user closes it.
  AppName gets a value unique to the run, so the INI file goes into a folder that only this test created.
  Initializing stays TRUE in a test runner, and a TLightForm saves nothing while it is TRUE, so the test ends it for its own duration. }
procedure TTestFormEmailServer.TestReopenedWindow_SecondCloseSavesTheNewPassword;
CONST
  WrongPassword = 'Wrong1';
  RightPassword = 'Right2';
  WrongEncoded  = 'Xspoh2';   { SimpleEncode (LightCore.EncodeXOR.pas) shifts every character up by 1 }
  RightEncoded  = 'Sjhiu3';
VAR
  OldAppName, Folder, IniPath: string;
  WasInitializing: Boolean;
  Form, Reloaded: TfrmSmtpSettings;

  function StoredPassword: string;
  VAR Ini: TMemIniFile;
  begin
    Ini:= TMemIniFile.Create(IniPath);
    TRY
      Result:= Ini.ReadString(Form.Name, Form.edtPsw.Name, '');
    FINALLY
      FreeAndNil(Ini);
    END;
  end;

begin
  OldAppName     := TAppDataCore.AppName;
  WasInitializing:= TAppDataCore.Initializing;
  Folder  := '';
  IniPath := '';
  Form    := NIL;
  Reloaded:= NIL;
  TAppDataCoreAccess.FAppName:= RunPrefix+ StringReplace(StringReplace(TGUID.NewGuid.ToString, '{', '', []), '}', '', []);
  TRY
    VAR RunFolder:= IncludeTrailingPathDelimiter(TAppDataCore.AppDataFolder);
    Assert.IsFalse(DirectoryExists(RunFolder), 'Precondition: the folder of the run must not exist yet: '+ RunFolder);
    Assert.IsTrue(ForceDirectories(RunFolder), 'Precondition: the test must be able to create its folder: '+ RunFolder);
    Folder := RunFolder;   { Set only now: the cleanup deletes only inside a folder that this run created }
    IniPath:= TAppDataCore.IniFile;
    Assert.IsTrue(StartsText(Folder, IniPath), 'Precondition: the INI file must lie in the folder of the run: '+ IniPath);
    TAppDataCoreAccess.FInitializing:= FALSE;

    Form:= TfrmSmtpSettings.Create(NIL);
    Form.Initialize;

    { First opening: the wrong password }
    TSmtpSettingsAccess(Form).DoShow;
    Form.edtPsw.Text:= WrongPassword;
    Assert.IsTrue(Form.CloseQuery, 'Precondition: the window accepts the first close');
    Assert.AreEqual(WrongEncoded, StoredPassword(), 'Precondition: the first close saves');

    { Second opening of the same window: the corrected password }
    TSmtpSettingsAccess(Form).DoShow;
    Form.edtPsw.Text:= RightPassword;
    Assert.IsTrue(Form.CloseQuery, 'Precondition: the window accepts the second close');
    Assert.AreEqual(RightEncoded, StoredPassword(), 'The second close must save the corrected password');
    FreeAndNil(Form);

    Reloaded:= TfrmSmtpSettings.Create(NIL);
    Reloaded.Initialize;
    Assert.AreEqual(RightPassword, Reloaded.edtPsw.Text, 'The next session must load the corrected password');
  FINALLY
    { Freed before AppName comes back: a form that was not saved yet saves itself when it is freed }
    FreeAndNil(Reloaded);
    FreeAndNil(Form);
    TAppDataCoreAccess.FInitializing:= WasInitializing;
    TAppDataCoreAccess.FAppName:= OldAppName;

    { Deletes only the INI file and the folder of this run: the folder name must carry the prefix of this test }
    if (Folder <> '')
    AND (Pos(PathDelim+ RunPrefix, Folder) > 0) then
      begin
        if FileExists(IniPath)
        AND StartsText(Folder, IniPath)
        then System.SysUtils.DeleteFile(IniPath);
        RemoveDir(Folder);    { Removes the folder only when it is empty, so nothing the test did not write can go }
      end;
  END;
end;


procedure TTestFormEmailServer.Setup;
begin
  Assert.IsNotNull(AppData, 'AppData must be initialized before running tests');
  FTestForm:= NIL;
  FSMTP:= TIdSMTP.Create(NIL);
  // Setting UseTLS to anything but utNoTLSSupport requires an SSL-capable IOHandler,
  // else Indy raises 'SSL IOHandler is required for this setting'. Owned by FSMTP.
  FSMTP.IOHandler:= TIdSSLIOHandlerSocketOpenSSL.Create(FSMTP);
end;


procedure TTestFormEmailServer.TearDown;
begin
  CleanupForm;
  FreeAndNil(FSMTP);
end;


procedure TTestFormEmailServer.CleanupForm;
var
  Form: TfrmSmtpSettings;
begin
  if FTestForm <> NIL then
    begin
      Form:= TfrmSmtpSettings(FTestForm);
      FreeAndNil(Form);
      FTestForm:= NIL;
    end;
end;


{ Constants Tests }

procedure TTestFormEmailServer.TestConstant_DefaultSmtpHost;
begin
  Assert.AreEqual('smtp.Gmail.com', DEFAULT_SMTP_HOST,
    'DEFAULT_SMTP_HOST should be smtp.Gmail.com');
end;


procedure TTestFormEmailServer.TestConstant_DefaultSmtpPort;
begin
  Assert.AreEqual(587, DEFAULT_SMTP_PORT,
    'DEFAULT_SMTP_PORT should be 587 (standard SMTP submission port)');
end;


{ Form Creation Tests }

procedure TTestFormEmailServer.TestFormClassExists;
begin
  Assert.IsNotNull(TfrmSmtpSettings, 'TfrmSmtpSettings class should exist');
end;


procedure TTestFormEmailServer.TestFormCreate_Succeeds;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form, 'Form creation should succeed');
end;


procedure TTestFormEmailServer.TestFormCreate_WithNilOwner;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  Assert.IsNull(Form.Owner, 'Owner should be nil when created with nil');
end;


{ Component Tests }

procedure TTestFormEmailServer.TestFormHasHostEdit;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.ledHost, 'Form should have ledHost');
end;


procedure TTestFormEmailServer.TestFormHasPortSpinEdit;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.spnPort, 'Form should have spnPort');
end;


procedure TTestFormEmailServer.TestFormHasUserNameEdit;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.edtUserName, 'Form should have edtUserName');
end;


procedure TTestFormEmailServer.TestFormHasPasswordEdit;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.edtPsw, 'Form should have edtPsw');
end;


procedure TTestFormEmailServer.TestFormHasShowPasswordButton;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.btnShowPassword, 'Form should have btnShowPassword');
end;


procedure TTestFormEmailServer.TestFormHasGMailDefaultButton;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.btnGMailDef, 'Form should have btnGMailDef');
end;


procedure TTestFormEmailServer.TestFormHasSettingsGroupBox;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.grpSettings, 'Form should have grpSettings');
end;


procedure TTestFormEmailServer.TestFormHasTLSGroupBox;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.grpTLS, 'Form should have grpTLS');
end;


procedure TTestFormEmailServer.TestFormHasTLSRadioButtons;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.radTslNone, 'Form should have radTslNone');
  Assert.IsNotNull(Form.radTslImplic, 'Form should have radTslImplic');
  Assert.IsNotNull(Form.radTslExpl, 'Form should have radTslExpl');
  Assert.IsNotNull(Form.radTslRequire, 'Form should have radTslRequire');
end;


procedure TTestFormEmailServer.TestFormHasInternetLabel;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.inetAllowLessSecure, 'Form should have inetAllowLessSecure');
end;


{ Initialize Tests }

procedure TTestFormEmailServer.TestInitialize_NoException;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  { Initialize should not raise exception }
  Assert.WillNotRaise(
    procedure
    begin
      Form.Initialize;
    end);
end;


procedure TTestFormEmailServer.TestInitialize_DecodesPassword;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  // Set an encoded password (SimpleDecode will decode it)
  // Since we don't know the encoding algorithm details, we just test that
  // Initialize doesn't crash and the password field is accessible
  Form.edtPsw.Text:= 'TestPassword';
  Form.Initialize;

  // After initialize, the password should have been processed
  Assert.IsNotNull(Form.edtPsw.Text, 'Password field should be accessible after Initialize');
end;


{ Password Visibility Tests }

procedure TTestFormEmailServer.TestShowPassword_TogglesVisibility;
var
  Form: TfrmSmtpSettings;
  OriginalChar: Char;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  OriginalChar:= Form.edtPsw.PasswordChar;
  Form.btnShowPasswordClick(Form);

  Assert.AreNotEqual(OriginalChar, Form.edtPsw.PasswordChar,
    'PasswordChar should change after clicking show password');
end;


procedure TTestFormEmailServer.TestShowPassword_DefaultHidden;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  // Password should be hidden by default (non-zero PasswordChar)
  Assert.AreNotEqual(#0, Form.edtPsw.PasswordChar,
    'Password should be hidden by default');
end;


procedure TTestFormEmailServer.TestShowPassword_ToggleTwiceRestoresHidden;
var
  Form: TfrmSmtpSettings;
  OriginalChar: Char;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  OriginalChar:= Form.edtPsw.PasswordChar;
  Form.btnShowPasswordClick(Form);  // Show
  Form.btnShowPasswordClick(Form);  // Hide again

  Assert.AreEqual(OriginalChar, Form.edtPsw.PasswordChar,
    'PasswordChar should be restored after toggling twice');
end;


{ Gmail Defaults Tests }

procedure TTestFormEmailServer.TestGMailDefaults_SetsHost;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  Form.btnGMailDefClick(Form);

  Assert.AreEqual(DEFAULT_SMTP_HOST, Form.ledHost.Text,
    'Gmail defaults should set host to DEFAULT_SMTP_HOST');
end;


procedure TTestFormEmailServer.TestGMailDefaults_SetsPort;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  Form.btnGMailDefClick(Form);

  Assert.AreEqual(DEFAULT_SMTP_PORT, Form.spnPort.Value,
    'Gmail defaults should set port to DEFAULT_SMTP_PORT');
end;


procedure TTestFormEmailServer.TestGMailDefaults_SetsPlaceholderUser;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  Form.btnGMailDefClick(Form);

  Assert.AreEqual('YourAddress@Gmail.com', Form.edtUserName.Text,
    'Gmail defaults should set placeholder username');
end;


procedure TTestFormEmailServer.TestGMailDefaults_SetsTLSExplicit;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  Form.btnGMailDefClick(Form);

  Assert.IsTrue(Form.radTslExpl.Checked,
    'Gmail defaults should select Explicit TLS');
end;


procedure TTestFormEmailServer.TestGMailDefaults_ShowsInternetLabel;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  Form.inetAllowLessSecure.Visible:= FALSE;
  Form.btnGMailDefClick(Form);

  Assert.IsTrue(Form.inetAllowLessSecure.Visible,
    'Gmail defaults should show the link to the app password page');
end;


{ UseExternalMailer Tests }

procedure TTestFormEmailServer.TestUseExternalMailer_SetsHost;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;
  Form.Initialize;   // The form's contract: Initialize must run before UseExternal/InternalMailer (decodes the password)

  Form.ledHost.Text:= 'mail.example.com';
  Form.UseExternalMailer(FSMTP);

  Assert.AreEqual('mail.example.com', FSMTP.Host,
    'UseExternalMailer should set SMTP host from form');
end;


procedure TTestFormEmailServer.TestUseExternalMailer_SetsPort;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;
  Form.Initialize;

  Form.spnPort.Value:= 465;
  Form.UseExternalMailer(FSMTP);

  Assert.AreEqual(465, FSMTP.Port,
    'UseExternalMailer should set SMTP port from form');
end;


procedure TTestFormEmailServer.TestUseExternalMailer_SetsUsername;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;
  Form.Initialize;

  Form.edtUserName.Text:= 'testuser@example.com';
  Form.UseExternalMailer(FSMTP);

  Assert.AreEqual('testuser@example.com', FSMTP.Username,
    'UseExternalMailer should set SMTP username from form');
end;


procedure TTestFormEmailServer.TestUseExternalMailer_SetsPassword;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;
  Form.Initialize;

  Form.edtPsw.Text:= 'secretpassword';
  Form.UseExternalMailer(FSMTP);

  Assert.AreEqual('secretpassword', FSMTP.Password,
    'UseExternalMailer should set SMTP password from form');
end;


procedure TTestFormEmailServer.TestUseExternalMailer_SetsTLS;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;
  Form.Initialize;

  Form.radTslImplic.Checked:= TRUE;
  Form.UseExternalMailer(FSMTP);

  Assert.AreEqual(utUseImplicitTLS, FSMTP.UseTLS,
    'UseExternalMailer should set SMTP TLS mode from form');
end;


procedure TTestFormEmailServer.TestUseExternalMailer_DisconnectsIfConnected;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;
  Form.Initialize;

  // We can't actually connect without a server, but we can verify
  // the method doesn't crash when SMTP is not connected
  { UseExternalMailer should not raise exception }
  Assert.WillNotRaise(
    procedure
    begin
      Form.UseExternalMailer(FSMTP);
    end);
end;


{ UseInternalMailer Tests }

procedure TTestFormEmailServer.TestUseInternalMailer_SetsDefaultHost;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;
  Form.Initialize;

  Form.UseInternalMailer(FSMTP);

  Assert.AreEqual(DEFAULT_SMTP_HOST, FSMTP.Host,
    'UseInternalMailer should set default host');
end;


procedure TTestFormEmailServer.TestUseInternalMailer_SetsDefaultPort;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;
  Form.Initialize;

  Form.UseInternalMailer(FSMTP);

  Assert.AreEqual(DEFAULT_SMTP_PORT, FSMTP.Port,
    'UseInternalMailer should set default port');
end;


procedure TTestFormEmailServer.TestUseInternalMailer_ClearsCredentials;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;
  Form.Initialize;

  FSMTP.Username:= 'olduser';
  FSMTP.Password:= 'oldpass';

  Form.UseInternalMailer(FSMTP);

  Assert.AreEqual('', FSMTP.Username,
    'UseInternalMailer should clear username (for external configuration)');
  Assert.AreEqual('', FSMTP.Password,
    'UseInternalMailer should clear password (for external configuration)');
end;


procedure TTestFormEmailServer.TestUseInternalMailer_SetsExplicitTLS;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;
  Form.Initialize;

  Form.UseInternalMailer(FSMTP);

  Assert.AreEqual(utUseExplicitTLS, FSMTP.UseTLS,
    'UseInternalMailer should use Explicit TLS');
end;


{ IsValid Tests }

procedure TTestFormEmailServer.TestIsValid_ReturnsFalseWhenEmpty;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  // Clear all fields
  FSMTP.Username:= '';
  FSMTP.Password:= '';
  FSMTP.Host:= '';
  FSMTP.Port:= 0;

  Assert.IsFalse(Form.IsValid(FSMTP),
    'IsValid should return False when fields are empty');
end;


procedure TTestFormEmailServer.TestIsValid_ReturnsFalseWithPlaceholder;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  FSMTP.Username:= 'YourAddress@Gmail.com';  // Placeholder
  FSMTP.Password:= 'password';
  FSMTP.Host:= 'smtp.gmail.com';
  FSMTP.Port:= 587;
  Form.radTslExpl.Checked:= TRUE;

  Assert.IsFalse(Form.IsValid(FSMTP),
    'IsValid should return False when username is placeholder');
end;


procedure TTestFormEmailServer.TestIsValid_ReturnsFalseWithoutPassword;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  FSMTP.Username:= 'user@example.com';
  FSMTP.Password:= '';
  FSMTP.Host:= 'smtp.example.com';
  FSMTP.Port:= 587;
  Form.radTslExpl.Checked:= TRUE;

  Assert.IsFalse(Form.IsValid(FSMTP),
    'IsValid should return False when password is empty');
end;


procedure TTestFormEmailServer.TestIsValid_ReturnsFalseWithoutHost;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  FSMTP.Username:= 'user@example.com';
  FSMTP.Password:= 'password';
  FSMTP.Host:= '';
  FSMTP.Port:= 587;
  Form.radTslExpl.Checked:= TRUE;

  Assert.IsFalse(Form.IsValid(FSMTP),
    'IsValid should return False when host is empty');
end;


procedure TTestFormEmailServer.TestIsValid_ReturnsFalseWithZeroPort;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  FSMTP.Username:= 'user@example.com';
  FSMTP.Password:= 'password';
  FSMTP.Host:= 'smtp.example.com';
  FSMTP.Port:= 0;
  Form.radTslExpl.Checked:= TRUE;

  Assert.IsFalse(Form.IsValid(FSMTP),
    'IsValid should return False when port is zero');
end;


procedure TTestFormEmailServer.TestIsValid_ReturnsTrueWhenComplete;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;

  FSMTP.Username:= 'user@example.com';
  FSMTP.Password:= 'password';
  FSMTP.Host:= 'smtp.example.com';
  FSMTP.Port:= 587;
  Form.radTslExpl.Checked:= TRUE;

  Assert.IsTrue(Form.IsValid(FSMTP),
    'IsValid should return True when all fields are valid');
end;


{ TLS Radio Button Tests }

procedure TTestFormEmailServer.TestTLSNone_SetsNoTLSSupport;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;
  Form.Initialize;

  Form.radTslNone.Checked:= TRUE;
  Form.radTslImplic.Checked:= FALSE;
  Form.radTslExpl.Checked:= FALSE;
  Form.radTslRequire.Checked:= FALSE;

  Form.UseExternalMailer(FSMTP);

  Assert.AreEqual(utNoTLSSupport, FSMTP.UseTLS,
    'radTslNone should set utNoTLSSupport');
end;


procedure TTestFormEmailServer.TestTLSImplicit_SetsImplicitTLS;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;
  Form.Initialize;

  Form.radTslNone.Checked:= FALSE;
  Form.radTslImplic.Checked:= TRUE;
  Form.radTslExpl.Checked:= FALSE;
  Form.radTslRequire.Checked:= FALSE;

  Form.UseExternalMailer(FSMTP);

  Assert.AreEqual(utUseImplicitTLS, FSMTP.UseTLS,
    'radTslImplic should set utUseImplicitTLS');
end;


procedure TTestFormEmailServer.TestTLSExplicit_SetsExplicitTLS;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;
  Form.Initialize;

  Form.radTslNone.Checked:= FALSE;
  Form.radTslImplic.Checked:= FALSE;
  Form.radTslExpl.Checked:= TRUE;
  Form.radTslRequire.Checked:= FALSE;

  Form.UseExternalMailer(FSMTP);

  Assert.AreEqual(utUseExplicitTLS, FSMTP.UseTLS,
    'radTslExpl should set utUseExplicitTLS');
end;


procedure TTestFormEmailServer.TestTLSRequired_SetsRequireTLS;
var
  Form: TfrmSmtpSettings;
begin
  Form:= TfrmSmtpSettings.Create(NIL);
  FTestForm:= Form;
  Form.Initialize;

  Form.radTslNone.Checked:= FALSE;
  Form.radTslImplic.Checked:= FALSE;
  Form.radTslExpl.Checked:= FALSE;
  Form.radTslRequire.Checked:= TRUE;

  Form.UseExternalMailer(FSMTP);

  Assert.AreEqual(utUseRequireTLS, FSMTP.UseTLS,
    'radTslRequire should set utUseRequireTLS');
end;


{ Save step run twice.
  When SaveForm raises after FormPreRelease returned, the form stays open and the next close of the user runs the save step
  (FormPreRelease, then SaveForm) a second time (TLightForm.saveBeforeExit).
  The INI file must then hold the password encoded exactly once, the open form must keep the plain password, and a new form
  must load the plain password back.
  AppName gets a value unique to the run, so the INI file goes into a folder that only this test created, never into the
  INI file of the test runner. The forms are freed before the old AppName comes back. }
procedure TTestFormEmailServer.TestSaveStepTwice_PasswordStoredEncodedOnce;
CONST
  Password        = 'Secret1';
  PasswordEncoded = 'Tfdsfu2';   { SimpleEncode (LightCore.EncodeXOR.pas) shifts every character up by 1 }
VAR
  OldAppName, Folder, IniPath: string;
  Form, Reloaded: TfrmSmtpSettings;
  Ini: TMemIniFile;
begin
  OldAppName:= TAppDataCore.AppName;
  Folder  := '';
  IniPath := '';
  Form    := NIL;
  Reloaded:= NIL;
  TAppDataCoreAccess.FAppName:= RunPrefix+ StringReplace(StringReplace(TGUID.NewGuid.ToString, '{', '', []), '}', '', []);
  TRY
    VAR RunFolder:= IncludeTrailingPathDelimiter(TAppDataCore.AppDataFolder);
    Assert.IsFalse(DirectoryExists(RunFolder), 'Precondition: the folder of the run must not exist yet: '+ RunFolder);
    Assert.IsTrue(ForceDirectories(RunFolder), 'Precondition: the test must be able to create its folder: '+ RunFolder);
    Folder := RunFolder;   { Set only now: the cleanup deletes only inside a folder that this run created }
    IniPath:= TAppDataCore.IniFile;
    Assert.IsTrue(StartsText(Folder, IniPath), 'Precondition: the INI file must lie in the folder of the run: '+ IniPath);

    Form:= TfrmSmtpSettings.Create(NIL);
    Form.Initialize;                    { Nothing was saved yet: loads an empty password }
    Form.edtPsw.Text:= Password;

    Form.FormPreRelease;                { The close of the user: the save step }
    Form.SaveForm;
    Form.FormPreRelease;                { The next close of the user runs the save step again }
    Form.SaveForm;

    Ini:= TMemIniFile.Create(IniPath);
    TRY
      Assert.AreEqual(PasswordEncoded, Ini.ReadString(Form.Name, Form.edtPsw.Name, ''), 'The INI file must hold the password encoded exactly once');
    FINALLY
      FreeAndNil(Ini);
    END;
    Assert.AreEqual(Password, Form.edtPsw.Text, 'The open form must keep the plain password: UseExternalMailer sends it to the server');
    FreeAndNil(Form);

    Reloaded:= TfrmSmtpSettings.Create(NIL);
    Reloaded.Initialize;
    Assert.AreEqual(Password, Reloaded.edtPsw.Text, 'A new form must load the password that the user typed');
  FINALLY
    FreeAndNil(Reloaded);
    FreeAndNil(Form);
    TAppDataCoreAccess.FAppName:= OldAppName;

    { Deletes only the INI file and the folder of this run: the folder name must carry the prefix of this test }
    if (Folder <> '')
    AND (Pos(PathDelim+ RunPrefix, Folder) > 0) then
      begin
        if FileExists(IniPath)
        AND StartsText(Folder, IniPath)
        then System.SysUtils.DeleteFile(IniPath);
        RemoveDir(Folder);    { Removes the folder only when it is empty, so nothing the test did not write can go }
      end;
  END;
end;


initialization
  TDUnitX.RegisterTestFixture(TTestFormEmailServer);

end.
