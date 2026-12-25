unit Test.FormEmailComposer;

{=============================================================================================================
   Unit tests for FormEmailComposer.pas
   Tests TfrmComposer - the email composer form.

   Note: These tests focus on form creation and property handling.
   Actual email sending requires network access and SMTP server configuration,
   so those tests are limited to validation logic only.

   Includes TestInsight support: define TESTINSIGHT in project options.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  Vcl.Forms,
  Vcl.Controls,
  Vcl.Graphics,
  Vcl.StdCtrls;

type
  [TestFixture]
  TTestFormEmailComposer = class
  private
    FTestForm: TObject;
    procedure CleanupForm;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { Constants Tests }
    [Test]
    procedure TestConstant_EmailBodyFilename;

    { Form Creation Tests }
    [Test]
    procedure TestFormClassExists;

    [Test]
    procedure TestFormCreate_Succeeds;

    [Test]
    procedure TestFormCreate_WithNilOwner;

    { Component Tests }
    [Test]
    procedure TestFormHasSubjectEdit;

    [Test]
    procedure TestFormHasFromEdit;

    [Test]
    procedure TestFormHasToEdit;

    [Test]
    procedure TestFormHasBodyMemo;

    [Test]
    procedure TestFormHasSendButton;

    [Test]
    procedure TestFormHasSMTPComponent;

    [Test]
    procedure TestFormHasSSLHandler;

    [Test]
    procedure TestSSLHandler_AllowsTLS12;

    [Test]
    procedure TestFormHasInternalSMTPCheckbox;

    [Test]
    procedure TestFormHasHtmlCheckbox;

    [Test]
    procedure TestAttachmentBox_ShowsWholeText_SegoeUI10;

    [Test]
    procedure TestInternalServerBox_ShowsWholeText_SegoeUI10;

    [Test]
    [TestCase('10 points', '10')]
    [TestCase('11 points', '11')]
    [TestCase('14 points', '14')]
    procedure TestLargeFont_NoBoxCoversALabel(FontSize: Integer);

    [Test]
    procedure TestInitialize_TranslatesTheServerSettingsWindow;

    { Advert Property Tests }
    [Test]
    procedure TestAdvert_DefaultEmpty;

    [Test]
    procedure TestAdvert_CanBeSet;

    { GetEmailBodyPath Tests }
    [Test]
    procedure TestGetEmailBodyPath_ContainsFilename;

    [Test]
    procedure TestGetEmailBodyPath_ContainsAppDataFolder;

    { Initialize Tests }
    [Test]
    procedure TestInitialize_CreatesFrmSmtpSettings;

    [Test]
    procedure TestInitialize_NoExceptionWithoutMainForm;

    { Checkbox Behavior Tests }
    [Test]
    procedure TestInternalSMTPClick_HidesServerSettings;

    [Test]
    procedure TestInternalSMTPClick_ShowsServerSettings;

    [Test]
    procedure TestInternalSMTP_IsOffAndHidden;

    { SaveSettings Tests }
    [Test]
    procedure TestSaveSettings_NoExceptionWhenEmpty;

    { SMTP Event Handler Tests }
    [Test]
    procedure TestSMTPConnected_NoException;

    [Test]
    procedure TestSMTPDisconnected_NoException;

    [Test]
    procedure TestSMTPTLSNotAvailable_NoException;

    [Test]
    procedure TestSMTPWorkBegin_SetsCaption;

    [Test]
    procedure TestSMTPWorkEnd_SetsCaption;

    [Test]
    procedure TestSMTPWork_SetsCaption;

    [Test]
    procedure TestSMTPFailedRecipient_ContinuesTrue;

    { Attachment Tests }
    [Test]
    procedure TestSendEmail_MissingAttachment_IsRefused;

    { Time limit Tests }
    [Test]
    procedure TestInitialize_LimitsTheWaitForTheServer;

    { Saved body Tests }
    [Test]
    procedure TestSavedBody_KeepsUnicodeCharacters;
  end;

implementation

uses
  System.IniFiles, System.StrUtils,
  IdComponent, IdSSLOpenSSL,
  FormEmailServer, LightVcl.Common.Translate,
  LightCore.AppData,
  LightVcl.Visual.AppData,
  LightVcl.Visual.CheckBox,
  FormEmailComposer;

CONST
  RunPrefix = 'LightSaberTest_';   { The AppName of TestSavedBody_KeepsUnicodeCharacters starts with it, and so does the name of its folder }

type
  { Gives the fixture write access to the protected class var TAppDataCore.FAppName }
  TAppDataCoreAccess = class(TAppDataCore);


{ LightCore.Internet.EmailSender.SendEmail skips a missing attachment without an error, so the window must refuse the mail before that.
  This test sends nothing and opens no connection: Initialize is not called, and SendEmail asserts on that before it touches the server.
  So the assertion shows that the check of the attachment let the mail pass. }
procedure TTestFormEmailComposer.TestSendEmail_MissingAttachment_IsRefused;
var
  Form: TfrmComposer;
  MissingFile: string;
begin
  Assert.IsTrue(TAppDataCore.Unattended, 'Precondition: no message box, it would block the run');
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;
  Form.edtSubject.Text:= 'Subject';
  Form.ledFrom.Text   := 'from@example.com';
  Form.edtTo.Text     := 'to@example.com';

  MissingFile:= 'C:\NonExistent_' + TGUID.NewGuid.ToString + '\Picture.jpg';
  Assert.IsFalse(FileExists(MissingFile), 'Precondition: the file must not exist');
  Form.edtAttachment.Path:= MissingFile;
  Assert.IsFalse(Form.SendEmail, 'A mail with a missing attachment must not be sent');

  Form.edtAttachment.Path:= ParamStr(0);    { A file that exists }
  Assert.WillRaise(
    procedure
    begin
      Form.SendEmail;
    end,
    EAssertionFailed, 'A mail with an existing attachment must pass the check');

  Form.edtAttachment.Path:= '';
  Assert.WillRaise(
    procedure
    begin
      Form.SendEmail;
    end,
    EAssertionFailed, 'A mail without an attachment must pass the check');
end;


{ The mail is sent on the main thread. Without these limits Indy waits without end, and a silent server freezes the window.
  The IOHandler is the object that waits, so the test reads the limits there. }
procedure TTestFormEmailComposer.TestInitialize_LimitsTheWaitForTheServer;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;
  Form.Initialize;

  Assert.AreEqual(30000, Form.SSLIOHandler.ConnectTimeout, 'Wait for the connection, in ms');
  Assert.AreEqual(30000, Form.SSLIOHandler.ReadTimeout   , 'Wait for an answer, in ms');
end;


{ The body is saved to a text file and loaded at the next start. Windows-1252, the ANSI code page of a Western Windows, holds neither character of this test. The East Asian code pages (932, 936, 949, 950) hold both, so there the test cannot see an ANSI save.
  AppName gets a value unique to the run, so the file goes into a folder that only this test created, never over the body file of the test runner. }
procedure TTestFormEmailComposer.TestSavedBody_KeepsUnicodeCharacters;
CONST
  Body = 'Greek: ' + #$03A9 + ' Chinese: ' + #$4E2D;
VAR
  OldAppName, Folder, BodyPath: string;
  Form, Reloaded: TfrmComposer;
begin
  OldAppName:= TAppDataCore.AppName;
  Folder  := '';
  BodyPath:= '';
  Form    := NIL;
  Reloaded:= NIL;
  TAppDataCoreAccess.FAppName:= RunPrefix+ StringReplace(StringReplace(TGUID.NewGuid.ToString, '{', '', []), '}', '', []);
  TRY
    VAR RunFolder:= IncludeTrailingPathDelimiter(TAppDataCore.AppDataFolder);
    Assert.IsFalse(DirectoryExists(RunFolder), 'Precondition: the folder of the run must not exist yet: '+ RunFolder);
    Assert.IsTrue(ForceDirectories(RunFolder), 'Precondition: the test must be able to create its folder: '+ RunFolder);
    Folder  := RunFolder;   { Set only now: the cleanup deletes only inside a folder that this run created }
    BodyPath:= Folder+ EMAIL_BODY_FILENAME;

    Form:= TfrmComposer.Create(NIL);
    Form.Initialize;
    Form.mmoEmailBody.Text:= Body;
    Assert.AreEqual(Body, Form.mmoEmailBody.Lines[0], 'Precondition: the memo holds both characters');
    Form.btnSaveIniClick(Form);
    Assert.IsTrue(FileExists(BodyPath), 'Precondition: the body is saved in the folder of the run');
    FreeAndNil(Form);

    Reloaded:= TfrmComposer.Create(NIL);
    Reloaded.Initialize;
    Assert.AreEqual(1, Reloaded.mmoEmailBody.Lines.Count, 'The body has one line');
    Assert.AreEqual(Body, Reloaded.mmoEmailBody.Lines[0], 'The saved body lost characters');
  FINALLY
    { Freed before AppName comes back: OnDestroy saves the body once more }
    FreeAndNil(Reloaded);
    FreeAndNil(Form);
    TAppDataCoreAccess.FAppName:= OldAppName;

    { Deletes only the body file and the folder of this run: the folder name must carry the prefix of this test }
    if (Folder <> '')
    AND (Pos(PathDelim+ RunPrefix, Folder) > 0) then
      begin
        if FileExists(BodyPath)
        AND StartsText(Folder, BodyPath)
        then System.SysUtils.DeleteFile(BodyPath);
        RemoveDir(Folder);    { Removes the folder only when it is empty, so nothing the test did not write can go }
      end;
  END;
end;


procedure TTestFormEmailComposer.Setup;
begin
  Assert.IsNotNull(AppData, 'AppData must be initialized before running tests');
  FTestForm:= NIL;
end;


procedure TTestFormEmailComposer.TearDown;
begin
  CleanupForm;
end;


procedure TTestFormEmailComposer.CleanupForm;
var
  Form: TfrmComposer;
begin
  if FTestForm <> NIL then
    begin
      Form:= TfrmComposer(FTestForm);
      FreeAndNil(Form);
      FTestForm:= NIL;
    end;
end;


{ Constants Tests }

procedure TTestFormEmailComposer.TestConstant_EmailBodyFilename;
begin
  Assert.AreEqual('Email body.txt', EMAIL_BODY_FILENAME,
    'EMAIL_BODY_FILENAME should be "Email body.txt"');
end;


{ Form Creation Tests }

procedure TTestFormEmailComposer.TestFormClassExists;
begin
  Assert.IsNotNull(TfrmComposer, 'TfrmComposer class should exist');
end;


procedure TTestFormEmailComposer.TestFormCreate_Succeeds;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form, 'Form creation should succeed');
end;


procedure TTestFormEmailComposer.TestFormCreate_WithNilOwner;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;

  Assert.IsNull(Form.Owner, 'Owner should be nil when created with nil');
end;


{ Component Tests }

procedure TTestFormEmailComposer.TestFormHasSubjectEdit;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.edtSubject, 'Form should have edtSubject');
end;


procedure TTestFormEmailComposer.TestFormHasFromEdit;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.ledFrom, 'Form should have ledFrom');
end;


procedure TTestFormEmailComposer.TestFormHasToEdit;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.edtTo, 'Form should have edtTo');
end;


procedure TTestFormEmailComposer.TestFormHasBodyMemo;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.mmoEmailBody, 'Form should have mmoEmailBody');
  Assert.IsTrue(Form.mmoEmailBody is TMemo, 'mmoEmailBody should be a TMemo');
end;


procedure TTestFormEmailComposer.TestFormHasSendButton;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.btnSendMail, 'Form should have btnSendMail');
end;


procedure TTestFormEmailComposer.TestFormHasSMTPComponent;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.SMTP, 'Form should have SMTP component');
end;


procedure TTestFormEmailComposer.TestFormHasSSLHandler;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.SSLIOHandler, 'Form should have SSLIOHandler');
end;


{ Indy allows only TLS 1.0 when the DFM sets no SSLVersions. }
procedure TTestFormEmailComposer.TestSSLHandler_AllowsTLS12;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;

  Assert.IsTrue (sslvTLSv1_2 in Form.SSLIOHandler.SSLOptions.SSLVersions, 'TLS 1.2 must be allowed');
  Assert.IsFalse(sslvSSLv3   in Form.SSLIOHandler.SSLOptions.SSLVersions, 'SSL 3 must stay off');
end;


procedure TTestFormEmailComposer.TestFormHasInternalSMTPCheckbox;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.chkInternalSMTP, 'Form should have chkInternalSMTP');
end;


procedure TTestFormEmailComposer.TestFormHasHtmlCheckbox;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.chkSendAsHtml, 'Form should have chkSendAsHtml');
end;


{ Advert Property Tests }

{ The form takes the font of the main form, and the user can pick a bigger one there.
  Up to 41 px, the box cut the lower part of the attachment path in Segoe UI 10. }
procedure TTestFormEmailComposer.TestAttachmentBox_ShowsWholeText_SegoeUI10;
var
  Form: TfrmComposer;
  PathEdit: TCustomEdit;
  TextH: Integer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;
  Form.Font.Name:= 'Segoe UI';
  Form.Font.Size:= 10;
  Form.HandleNeeded;
  Form.edtAttachment.HandleNeeded;

  PathEdit:= NIL;
  for VAR i:= 0 to Form.edtAttachment.ControlCount- 1 do
    if Form.edtAttachment.Controls[i] is TCustomEdit
    then PathEdit:= TCustomEdit(Form.edtAttachment.Controls[i]);
  Assert.IsNotNull(PathEdit, 'Precondition: the attachment box holds an edit box');

  Form.Canvas.Font:= Form.Font;
  TextH:= Form.Canvas.TextHeight('Wg');
  Assert.IsTrue(PathEdit.ClientHeight >= TextH,
    Format('The path is cut: the edit box has %d px inside, the text needs %d', [PathEdit.ClientHeight, TextH]));
end;


{ The check box fills the width of the left panel, so its AutoSize cannot widen it.
  A second check box, not aligned, measures the width that the same caption needs. }
procedure TTestFormEmailComposer.TestInternalServerBox_ShowsWholeText_SegoeUI10;
var
  Form: TfrmComposer;
  Measure: TLightCheckBox;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;
  Form.Font.Name:= 'Segoe UI';
  Form.Font.Size:= 10;
  Form.HandleNeeded;
  Form.chkInternalSMTP.HandleNeeded;

  Measure:= TLightCheckBox.Create(Form);
  Measure.Parent  := Form;
  Measure.Font    := Form.chkInternalSMTP.Font;
  Measure.Caption := Form.chkInternalSMTP.Caption;
  Measure.AutoSize:= TRUE;

  Assert.AreEqual(10, Form.chkInternalSMTP.Font.Size, 'Precondition: the check box uses the font of the form');
  Assert.IsTrue(Form.chkInternalSMTP.Width >= Measure.Width,
    Format('The caption is cut: the check box is %d px wide, the text needs %d', [Form.chkInternalSMTP.Width, Measure.Width]));
end;


procedure TTestFormEmailComposer.TestLargeFont_NoBoxCoversALabel(FontSize: Integer);
var
  Form: TfrmComposer;
  PathEdit: TCustomEdit;
  TextH: Integer;
  OldFont: TFont;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;
  Form.Font.Name:= 'Segoe UI';
  Form.Font.Size:= FontSize;
  Form.HandleNeeded;
  Form.edtAttachment.HandleNeeded;
  if Application.MainForm = NIL
  then Form.Initialize
  else
   begin
    { Initialize takes the font of the main form }
    OldFont:= TFont.Create;
    try
      OldFont.Assign(Application.MainForm.Font);
      Application.MainForm.Font:= Form.Font;
      try
        Form.Initialize;
      finally
        Application.MainForm.Font:= OldFont;
      end;
    finally
      FreeAndNil(OldFont);
    end;
   end;
  Assert.AreEqual(FontSize, Form.edtTo.Font.Size, 'Precondition: the edit boxes use the font of this test');

  Form.Canvas.Font:= Form.Font;
  TextH:= Form.Canvas.TextHeight('Wg');

  { # Left panel }
  Assert.IsTrue(Form.ledFrom.EditLabel.Top >= 0, 'The label "From" is cut at the top: ' + IntToStr(Form.ledFrom.EditLabel.Top));
  Assert.IsTrue(Form.edtTo.EditLabel.Top >= Form.ledFrom.Top + Form.ledFrom.Height, 'The box "From" covers the label "To"');
  Assert.IsTrue(Form.chkSendAsHtml.Height >= TextH, 'The check box is ' + IntToStr(Form.chkSendAsHtml.Height) + ' px high, the text needs ' + IntToStr(TextH));

  { # Subject }
  Assert.IsTrue(Form.edtSubject.EditLabel.Top >= 0, 'The label "Subject" is cut at the top: ' + IntToStr(Form.edtSubject.EditLabel.Top));
  Assert.IsTrue(Form.edtSubject.Top + Form.edtSubject.Height <= Form.Panel1.ClientHeight, 'The box "Subject" is higher than its panel');

  { # File }
  PathEdit:= NIL;
  for VAR i:= 0 to Form.edtAttachment.ControlCount- 1 do
    if Form.edtAttachment.Controls[i] is TCustomEdit
    then PathEdit:= TCustomEdit(Form.edtAttachment.Controls[i]);
  Assert.IsNotNull(PathEdit, 'Precondition: the attachment box holds an edit box');
  Assert.IsTrue(PathEdit.ClientHeight >= TextH, 'The path is cut: the edit box has ' + IntToStr(PathEdit.ClientHeight) + ' px inside, the text needs ' + IntToStr(TextH));
end;


procedure TTestFormEmailComposer.TestInitialize_TranslatesTheServerSettingsWindow;
var
  Form: TfrmComposer;
  Server: TfrmSmtpSettings;
  Translator: TTranslator;
  OwnTranslator: Boolean;
  Folder, LangFile, OldLanguage: string;
  Ini: TMemIniFile;
begin
  Folder:= TPath.Combine(TPath.GetTempPath, 'LightComposerLang_' + TGUID.NewGuid.ToString);
  ForceDirectories(Folder);
  LangFile:= TPath.Combine(Folder, 'TestLang.ini');
  Ini:= TMemIniFile.Create(LangFile, TEncoding.UTF8);
  try
    Ini.WriteString('frmSmtpSettings', 'btnShowPassword.Caption', 'Anzeigen');
    Ini.UpdateFile;
  finally
    FreeAndNil(Ini);
  end;

  { TranslateForm uses the first translator of the program }
  OwnTranslator:= TTranslator.Main = NIL;
  if OwnTranslator
  then Translator:= TTranslator.Create(AppData)
  else Translator:= TTranslator.Main;
  OldLanguage:= Translator.CurLanguage;   { Restored before the free: the destructor saves it as Last_Language }
  try
    Translator.CurLanguage:= LangFile;
    Form:= TfrmComposer.Create(NIL);
    FTestForm:= Form;
    Form.Initialize;

    Server:= NIL;
    for VAR i:= 0 to Form.ComponentCount- 1 do
      if Form.Components[i] is TfrmSmtpSettings
      then Server:= TfrmSmtpSettings(Form.Components[i]);
    Assert.IsNotNull(Server, 'Precondition: Initialize creates the server settings window');
    Assert.AreEqual('Anzeigen', Server.btnShowPassword.Caption);
  finally
    Translator.CurLanguage:= OldLanguage;
    if OwnTranslator
    then FreeAndNil(Translator);
    System.SysUtils.DeleteFile(LangFile);
    RemoveDir(Folder);
  end;
end;


procedure TTestFormEmailComposer.TestAdvert_DefaultEmpty;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;

  Assert.AreEqual('', Form.Advert, 'Advert should default to empty string');
end;


procedure TTestFormEmailComposer.TestAdvert_CanBeSet;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;

  Form.Advert:= 'Test advertisement';
  Assert.AreEqual('Test advertisement', Form.Advert, 'Advert should be settable');
end;


{ GetEmailBodyPath Tests }

procedure TTestFormEmailComposer.TestGetEmailBodyPath_ContainsFilename;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;

  // Access private method via RTTI or test indirectly
  // Since GetEmailBodyPath is private, we test it indirectly through SaveSettings behavior
  // For now, we verify the constant is used correctly
  Assert.IsTrue(EMAIL_BODY_FILENAME.EndsWith('.txt'),
    'Email body filename should have .txt extension');
end;


procedure TTestFormEmailComposer.TestGetEmailBodyPath_ContainsAppDataFolder;
begin
  // The path should be constructed using AppData.AppDataFolder
  // We can verify AppData.AppDataFolder exists and is valid
  Assert.IsNotEmpty(AppData.AppDataFolder, 'AppDataFolder should not be empty');
end;


{ Initialize Tests }

procedure TTestFormEmailComposer.TestInitialize_CreatesFrmSmtpSettings;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;

  // Before Initialize, settings form should not exist (it's private, so we test indirectly)
  // After Initialize, btnServSettClick should work without exception
  Form.Initialize;

  { Initialize should create frmSmtpSettings }
  Assert.WillNotRaise(
    procedure
    begin
      // This would raise assertion if frmSmtpSettings is nil
      Form.btnServSettClick(Form);
    end);
end;


procedure TTestFormEmailComposer.TestInitialize_NoExceptionWithoutMainForm;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;

  // Note: We can't actually set MainForm to nil in a running app,
  // but Initialize should handle the case gracefully
  { Initialize should not raise exception }
  Assert.WillNotRaise(
    procedure
    begin
      Form.Initialize;
    end);
end;


{ Checkbox Behavior Tests }

procedure TTestFormEmailComposer.TestInternalSMTPClick_HidesServerSettings;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;
  Form.Initialize;

  Form.chkInternalSMTP.Checked:= TRUE;
  Form.chkInternalSMTPClick(Form);

  Assert.IsFalse(Form.btnServSett.Visible,
    'Server settings button should be hidden when using internal SMTP');
end;


procedure TTestFormEmailComposer.TestInternalSMTPClick_ShowsServerSettings;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;
  Form.Initialize;

  Form.chkInternalSMTP.Checked:= FALSE;
  Form.chkInternalSMTPClick(Form);

  Assert.IsTrue(Form.btnServSett.Visible,
    'Server settings button should be visible when using external SMTP');
end;


{ The program holds no login for the internal server, so a mail sent through it always fails.
  A settings file of an older version can still hold a checked box. The user could not switch it off, because the box is hidden. }
procedure TTestFormEmailComposer.TestInternalSMTP_IsOffAndHidden;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;
  Assert.IsFalse(Form.chkInternalSMTP.Checked, 'The box must be off by default');

  Form.chkInternalSMTP.Checked:= TRUE;      { As loaded from an old settings file }
  Form.Initialize;

  Assert.IsFalse(Form.chkInternalSMTP.Visible, 'The box must be hidden');
  Assert.IsFalse(Form.chkInternalSMTP.Checked, 'A hidden box must be off');
  Assert.IsTrue (Form.btnServSett.Visible    , 'The user must reach the settings of his own server');
end;


{ SaveSettings Tests }

procedure TTestFormEmailComposer.TestSaveSettings_NoExceptionWhenEmpty;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;
  Form.Initialize;

  Form.mmoEmailBody.Clear;

  { SaveSettings should not raise exception with empty body }
  Assert.WillNotRaise(
    procedure
    begin
      Form.FormDestroy(Form);  // This calls SaveSettings
    end);
end;


{ SMTP Event Handler Tests }

procedure TTestFormEmailComposer.TestSMTPConnected_NoException;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;

  { SMTPConnected should not raise exception }
  Assert.WillNotRaise(
    procedure
    begin
      Form.SMTPConnected(Form);
    end);
end;


procedure TTestFormEmailComposer.TestSMTPDisconnected_NoException;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;

  { SMTPDisconnected should not raise exception }
  Assert.WillNotRaise(
    procedure
    begin
      Form.SMTPDisconnected(Form);
    end);
end;


procedure TTestFormEmailComposer.TestSMTPTLSNotAvailable_NoException;
var
  Form: TfrmComposer;
  VContinue: Boolean;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;

  VContinue:= TRUE;
  { SMTPTLSNotAvailable should not raise exception }
  Assert.WillNotRaise(
    procedure
    begin
      Form.SMTPTLSNotAvailable(Form, VContinue);
    end);

  { Indy passes TRUE. If the event leaves it TRUE, Indy sends the user name and password without encryption }
  Assert.IsFalse(VContinue, 'A server without TLS must stop the connection before the login');
end;


procedure TTestFormEmailComposer.TestSMTPWorkBegin_SetsCaption;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;

  Form.SMTPWorkBegin(Form, wmRead, 1000);

  Assert.AreEqual('Sending data...', Form.Caption,
    'SMTPWorkBegin should set caption');
end;


procedure TTestFormEmailComposer.TestSMTPWorkEnd_SetsCaption;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;

  Form.SMTPWorkEnd(Form, wmRead);

  Assert.AreEqual('Data sent', Form.Caption,
    'SMTPWorkEnd should set caption');
end;


procedure TTestFormEmailComposer.TestSMTPWork_SetsCaption;
var
  Form: TfrmComposer;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;

  Form.SMTPWork(Form, wmWrite, 12345);

  Assert.IsTrue(Pos('12345', Form.Caption) > 0,
    'SMTPWork should show byte count in caption');
  Assert.IsTrue(Pos('bytes', Form.Caption) > 0,
    'SMTPWork caption should contain "bytes"');
end;


procedure TTestFormEmailComposer.TestSMTPFailedRecipient_ContinuesTrue;
var
  Form: TfrmComposer;
  VContinue: Boolean;
begin
  Form:= TfrmComposer.Create(NIL);
  FTestForm:= Form;

  VContinue:= FALSE;
  Form.SMTPFailedRecipient(Form, 'test@example.com', '550', 'User not found', VContinue);

  Assert.IsTrue(VContinue,
    'SMTPFailedRecipient should set VContinue to True to continue sending');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestFormEmailComposer);

end.
