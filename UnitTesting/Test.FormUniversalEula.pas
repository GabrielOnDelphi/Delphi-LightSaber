unit Test.FormUniversalEula;

{=============================================================================================================
   Unit tests for FormUniversalEula.pas
   Tests TfrmEULA - the End User License Agreement form.

   Note: These tests focus on form creation, component existence, and basic behavior.
   Full modal testing is limited since ShowModal blocks execution.

   Includes TestInsight support: define TESTINSIGHT in project options.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  Winapi.Windows,
  Vcl.Forms,
  Vcl.Controls,
  Vcl.StdCtrls;

type
  [TestFixture]
  TTestFormUniversalEula = class
  private
    FTestForm: TObject;
    procedure CleanupForm;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { Form Creation Tests }
    [Test]
    procedure TestFormClassExists;

    [Test]
    procedure TestFormCreate_Succeeds;

    [Test]
    procedure TestFormCreate_WithNilOwner;

    { Component Tests }
    [Test]
    procedure TestFormHasOKButton;

    [Test]
    procedure TestFormHasLicenseMemo;

    { Button Tests }
    [Test]
    procedure TestOKButton_IsButton;

    [Test]
    procedure TestOKButton_HasClickHandler;

    [Test]
    procedure TestOKButton_CaptionIsOK;

    [Test]
    procedure TestOKButton_IsDefault;

    [Test]
    procedure TestOKButton_HasModalResult;

    { Memo Tests }
    [Test]
    procedure TestLicenseMemo_IsMemo;

    [Test]
    procedure TestLicenseMemo_IsReadOnly;

    [Test]
    procedure TestLicenseMemo_HasScrollBars;

    [Test]
    procedure TestLicenseMemo_HasContent;

    [Test]
    procedure TestLicenseMemo_AlignIsClient;

    { Form Attribute Tests }
    [Test]
    procedure TestFormName_IsFrmEULA;

    [Test]
    procedure TestFormStyle_IsStayOnTop;

    [Test]
    procedure TestFormBorderStyle_IsDialog;

    [Test]
    procedure TestFormAlphaBlend_IsEnabled;

    [Test]
    procedure TestFormKeyPreview_IsEnabled;

    [Test]
    procedure TestFormPosition_IsPoDesigned;

    [Test]
    procedure TestFormCaption_IsLicenseAgreement;

    [Test]
    procedure TestFormBorderIcons_IsEmpty;

    { Event Handler Tests }
    [Test]
    procedure TestFormClose_SetsCaFree;

    [Test]
    procedure TestFormKeyDown_HasHandler;

    [Test]
    procedure TestBtnOKClick_NoException;

    { KeyDown Tests }
    [Test]
    procedure TestFormKeyDown_EscapeCloses;

    [Test]
    procedure TestFormKeyDown_EnterCloses;

    [Test]
    procedure TestFormKeyDown_OtherKeyNoClose;

    { Visibility Tests }
    [Test]
    procedure TestFormVisible_IsFalseByDefault;

    { Accept mode (AskToAccept) }
    [Test]
    procedure NormalMode_HasOneButtonAndAcceptsNothing;

    [Test]
    procedure AcceptMode_ShowsBothButtons;

    [Test]
    procedure AcceptMode_OnlyTheAcceptButtonAccepts;

    [Test]
    procedure MustAskAgain_OnlyAfterAQuestionWithoutYes;

    [Test]
    procedure AskToAccept_UnattendedGoesOnAndSavesNothing;

    { Which text was accepted. No form is created in these tests }
    [Test]
    procedure TextMark_IsTheSha256OfTheWords;

    [Test]
    procedure IsOtherText_NewWordsAsk;

    [Test]
    procedure IsOtherText_SameTextDoesNotAsk;

    [Test]
    [TestCase('Unix line ends',       'Line one#10Line two#10#10End')]
    [TestCase('Old Mac line ends',    'Line one#13Line two#13#13End')]
    [TestCase('No empty line',        'Line one#13#10Line two#13#10End')]
    [TestCase('Empty line at the end','Line one#13#10Line two#13#10#13#10End#13#10')]
    [TestCase('Byte order mark',      '#BOMLine one#13#10Line two#13#10#13#10End')]
    procedure IsOtherText_LineEndsDoNotAsk(CONST Coded: string);

    [Test]
    procedure IsOtherText_FileEncodingDoesNotAsk;

    [Test]
    procedure IsOtherText_AcceptedWithoutMarkAsks;

    [Test]
    procedure TextHasChanged_FileThatChanges;

    [Test]
    procedure TextHasChanged_NeverAskedOrRefusedIsNotAChange;

    [Test]
    procedure TextHasChanged_LockedFileDoesNotAskOrRaise;

    [Test]
    procedure RefusedNewText_AsksAgainButIsNoNewUser;

    [Test]
    procedure SaveNo_WithoutRememberIsAsBefore;
  end;

implementation

uses
  System.IOUtils,
  LightCore.AppData,
  LightCore.IniFile,
  LightVcl.Visual.AppData,
  FormUniversalEula;


procedure TTestFormUniversalEula.Setup;
begin
  Assert.IsNotNull(AppData, 'AppData must be initialized before running tests');
  FTestForm:= NIL;
end;


procedure TTestFormUniversalEula.TearDown;
begin
  CleanupForm;
end;


procedure TTestFormUniversalEula.CleanupForm;
var
  Form: TfrmEULA;
begin
  if FTestForm <> NIL then
  begin
    Form:= TfrmEULA(FTestForm);
    FreeAndNil(Form);
    FTestForm:= NIL;
  end;
end;


{ Form Creation Tests }

procedure TTestFormUniversalEula.TestFormClassExists;
begin
  Assert.IsNotNull(TfrmEULA, 'TfrmEULA class should exist');
end;


procedure TTestFormUniversalEula.TestFormCreate_Succeeds;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form, 'Form creation should succeed');
end;


procedure TTestFormUniversalEula.TestFormCreate_WithNilOwner;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Assert.IsNull(Form.Owner, 'Owner should be nil when created with nil');
end;


{ Component Tests }

procedure TTestFormUniversalEula.TestFormHasOKButton;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.btnOK, 'Form should have btnOK component');
end;


procedure TTestFormUniversalEula.TestFormHasLicenseMemo;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Assert.IsNotNull(Form.mmoLicense, 'Form should have mmoLicense component');
end;


{ Button Tests }

procedure TTestFormUniversalEula.TestOKButton_IsButton;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Assert.IsTrue(Form.btnOK is TButton, 'btnOK should be a TButton');
end;


procedure TTestFormUniversalEula.TestOKButton_HasClickHandler;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Assert.IsTrue(Assigned(Form.btnOK.OnClick),
    'btnOK should have OnClick handler assigned');
end;


procedure TTestFormUniversalEula.TestOKButton_CaptionIsOK;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Assert.AreEqual('OK', Form.btnOK.Caption,
    'btnOK caption should be "OK"');
end;


procedure TTestFormUniversalEula.TestOKButton_IsDefault;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Assert.IsTrue(Form.btnOK.Default,
    'btnOK should be the default button');
end;


procedure TTestFormUniversalEula.TestOKButton_HasModalResult;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Assert.AreEqual(mrOk, Form.btnOK.ModalResult,
    'btnOK should have ModalResult = mrOk');
end;


{ Memo Tests }

procedure TTestFormUniversalEula.TestLicenseMemo_IsMemo;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Assert.IsTrue(Form.mmoLicense is TMemo, 'mmoLicense should be a TMemo');
end;


procedure TTestFormUniversalEula.TestLicenseMemo_IsReadOnly;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Assert.IsTrue(Form.mmoLicense.ReadOnly,
    'License memo should be read-only');
end;


procedure TTestFormUniversalEula.TestLicenseMemo_HasScrollBars;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Assert.AreEqual(ssBoth, Form.mmoLicense.ScrollBars,
    'License memo should have both scrollbars');
end;


procedure TTestFormUniversalEula.TestLicenseMemo_HasContent;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Assert.IsTrue(Form.mmoLicense.Lines.Count > 0,
    'License memo should have default content');
end;


procedure TTestFormUniversalEula.TestLicenseMemo_AlignIsClient;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Assert.AreEqual(alClient, Form.mmoLicense.Align,
    'License memo should align to client');
end;


{ Form Attribute Tests }

procedure TTestFormUniversalEula.TestFormName_IsFrmEULA;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Assert.AreEqual('frmEULA', Form.Name,
    'Form name must be "frmEULA"');
end;


procedure TTestFormUniversalEula.TestFormStyle_IsStayOnTop;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Assert.AreEqual(fsStayOnTop, Form.FormStyle,
    'FormStyle must be fsStayOnTop for EULA visibility');
end;


procedure TTestFormUniversalEula.TestFormBorderStyle_IsDialog;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Assert.AreEqual(bsDialog, Form.BorderStyle,
    'BorderStyle should be bsDialog');
end;


procedure TTestFormUniversalEula.TestFormAlphaBlend_IsEnabled;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Assert.IsTrue(Form.AlphaBlend,
    'AlphaBlend should be enabled');
end;


procedure TTestFormUniversalEula.TestFormKeyPreview_IsEnabled;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Assert.IsTrue(Form.KeyPreview,
    'KeyPreview should be enabled for keyboard handling');
end;


procedure TTestFormUniversalEula.TestFormPosition_IsPoDesigned;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  { TLightForm needs poDesigned so a saved position can be restored;
    centering happens in code (TLightForm.Loaded), not via poScreenCenter }
  Assert.AreEqual(poDesigned, Form.Position,
    'Form position should be poDesigned (TLightForm restores/centers in code)');
end;


procedure TTestFormUniversalEula.TestFormCaption_IsLicenseAgreement;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Assert.AreEqual('License agreement', Form.Caption,
    'Form caption should be "License agreement"');
end;


procedure TTestFormUniversalEula.TestFormBorderIcons_IsEmpty;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Assert.IsTrue(Byte(Form.BorderIcons) = 0,
    'BorderIcons should be empty (no close button)');
end;


{ Event Handler Tests }

procedure TTestFormUniversalEula.TestFormClose_SetsCaFree;
var
  Form: TfrmEULA;
  Action: TCloseAction;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Action:= caNone;
  Form.FormClose(Form, Action);

  Assert.AreEqual(caFree, Action, 'FormClose should set Action to caFree');
end;


procedure TTestFormUniversalEula.TestFormKeyDown_HasHandler;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Assert.IsTrue(Assigned(Form.OnKeyDown),
    'Form should have OnKeyDown handler assigned');
end;


procedure TTestFormUniversalEula.TestBtnOKClick_NoException;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  { btnOKClick should not raise exception }
  Assert.WillNotRaise(
    procedure
    begin
      Form.btnOKClick(Form);
    end);
end;


{ KeyDown Tests }

procedure TTestFormUniversalEula.TestFormKeyDown_EscapeCloses;
var
  Form: TfrmEULA;
  Key: Word;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Key:= VK_ESCAPE;

  { FormKeyDown with Escape should not raise exception }
  Assert.WillNotRaise(
    procedure
    begin
      Form.FormKeyDown(Form, Key, []);
    end);
end;


procedure TTestFormUniversalEula.TestFormKeyDown_EnterCloses;
var
  Form: TfrmEULA;
  Key: Word;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Key:= VK_RETURN;

  { FormKeyDown with Enter should not raise exception }
  Assert.WillNotRaise(
    procedure
    begin
      Form.FormKeyDown(Form, Key, []);
    end);
end;


procedure TTestFormUniversalEula.TestFormKeyDown_OtherKeyNoClose;
var
  Form: TfrmEULA;
  Key: Word;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Key:= Ord('A');

  { FormKeyDown with other key should not raise exception }
  Assert.WillNotRaise(
    procedure
    begin
      Form.FormKeyDown(Form, Key, []);
    end);
end;


{ Visibility Tests }

procedure TTestFormUniversalEula.TestFormVisible_IsFalseByDefault;
var
  Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Assert.IsFalse(Form.Visible,
    'Form Visible must be False by default for ShowModal to work');
end;


{ Accept mode }

procedure TTestFormUniversalEula.NormalMode_HasOneButtonAndAcceptsNothing;
VAR Form: TfrmEULA;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;

  Assert.IsFalse(Form.btnDecline.Visible, 'A program that calls ShowAsModal must not see the second button');
  Form.btnOK.Click;
  Assert.IsFalse(Form.Accepted);
end;


procedure TTestFormUniversalEula.AcceptMode_ShowsBothButtons;
VAR
  Form: TfrmEULA;
  MemoHeight: Integer;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;
  Form.HandleNeeded;
  MemoHeight:= Form.mmoLicense.Height;

  Form.SetAcceptMode;
  Assert.AreEqual('I accept', Form.btnOK.Caption);
  Assert.IsTrue(Form.btnDecline.Visible);
  Assert.IsFalse(Form.btnOK.Default, 'Enter must not accept');
  Assert.IsTrue(Form.ActiveControl = Form.mmoLicense, 'The focus must not be on a button');
  Assert.IsTrue(Form.mmoLicense.WordWrap, 'No line may be cut');
  Assert.IsTrue(Form.btnDecline.Top >= Form.btnOK.Top + Form.btnOK.Height, 'The button that says no is the lower one');
  Assert.AreEqual(MemoHeight, Form.mmoLicense.Height, 'The text keeps its height');
end;


procedure TTestFormUniversalEula.AcceptMode_OnlyTheAcceptButtonAccepts;
VAR
  Form: TfrmEULA;
  Key: Word;
begin
  Form:= TfrmEULA.Create(NIL);
  FTestForm:= Form;
  Form.SetAcceptMode;

  Key:= VK_ESCAPE;
  Form.FormKeyDown(Form, Key, []);
  Assert.IsFalse(Form.Accepted, 'Escape');

  Key:= VK_RETURN;
  Form.FormKeyDown(Form, Key, []);
  Assert.IsFalse(Form.Accepted, 'Enter');

  Form.btnDecline.Click;
  Assert.IsFalse(Form.Accepted, 'The button that says no');

  Form.btnOK.Click;
  Assert.IsTrue(Form.Accepted, 'I accept');
end;


procedure deleteAnswer;
VAR Ini: TIniFileEx;
begin
  Ini:= TIniFileEx.Create('License agreement', TAppDataCore.IniFile);
  TRY
    Ini.EraseSection('License agreement');
  FINALLY
    FreeAndNil(Ini);
  END;
end;


procedure TTestFormUniversalEula.MustAskAgain_OnlyAfterAQuestionWithoutYes;
begin
  deleteAnswer;
  TRY
    Assert.IsFalse(TfrmEULA.MustAskAgain, 'Never asked: a user of an older version is not stopped');
    TfrmEULA.SaveAnswer(FALSE);
    Assert.IsTrue(TfrmEULA.MustAskAgain, 'Asked, no yes');
    TfrmEULA.SaveAnswer(TRUE);
    Assert.IsFalse(TfrmEULA.MustAskAgain, 'Accepted');
  FINALLY
    deleteAnswer;
  END;
end;


procedure TTestFormUniversalEula.AskToAccept_UnattendedGoesOnAndSavesNothing;
VAR Before: Boolean;
begin
  deleteAnswer;
  Before:= TAppDataCore.Unattended;
  TAppDataCore.Unattended:= TRUE;
  TRY
    Assert.IsTrue(TfrmEULA.AskToAccept);
    Assert.IsFalse(TfrmEULA.MustAskAgain, 'Nobody was asked, so nothing may be saved');
  FINALLY
    TAppDataCore.Unattended:= Before;
  END;
end;


{ Which text was accepted }

CONST
  OLD_TEXT = 'Line one'#13#10'Line two'#13#10#13#10'End';
  NEW_TEXT = 'Line one'#13#10'Line 2'#13#10#13#10'End';


procedure acceptText(CONST Text: string);
begin
  deleteAnswer;
  TfrmEULA.SaveMark(Text);
  TfrmEULA.SaveAnswer(TRUE);
end;


{ The expected value: printf 'Line one Line two End' | sha256sum }
procedure TTestFormUniversalEula.TextMark_IsTheSha256OfTheWords;
begin
  Assert.AreEqual('bf18786fa55c67e7a1762948edc6871035519e0fb1b9f8bb12ba98a59490df12', LowerCase(TfrmEULA.TextMark(OLD_TEXT)));
end;


procedure TTestFormUniversalEula.IsOtherText_NewWordsAsk;
begin
  acceptText(OLD_TEXT);
  TRY
    Assert.IsTrue(TfrmEULA.IsOtherText(NEW_TEXT));
  FINALLY
    deleteAnswer;
  END;
end;


procedure TTestFormUniversalEula.IsOtherText_SameTextDoesNotAsk;
begin
  acceptText(OLD_TEXT);
  TRY
    Assert.IsFalse(TfrmEULA.IsOtherText(OLD_TEXT));
  FINALLY
    deleteAnswer;
  END;
end;


procedure TTestFormUniversalEula.IsOtherText_LineEndsDoNotAsk(CONST Coded: string);
VAR Text: string;
begin
  Text:= StringReplace(Coded, '#BOM', #$FEFF, []);
  Text:= StringReplace(Text,  '#13',  #13,    [rfReplaceAll]);
  Text:= StringReplace(Text,  '#10',  #10,    [rfReplaceAll]);
  acceptText(OLD_TEXT);
  TRY
    Assert.AreNotEqual(OLD_TEXT, Text, 'The test must compare two different strings');
    Assert.IsFalse(TfrmEULA.IsOtherText(Text));
  FINALLY
    deleteAnswer;
  END;
end;


{ The file that holds the agreement of the test program. Never overwrites one that is there }
function newEulaFile: string;
begin
  Result:= TAppDataCore.AppSysDir + 'Eula.txt';
  Assert.IsFalse(FileExists(Result), 'Not a file of this test: ' + Result);
  ForceDirectories(ExtractFilePath(Result));
end;


procedure TTestFormUniversalEula.IsOtherText_FileEncodingDoesNotAsk;
CONST WORDS = 'Haftungsbeschr'#$00E4'nkt'#13#10'End';
VAR FileName: string;

  procedure check(Encoding: TEncoding; CONST Hint: string);
  begin
    TFile.WriteAllText(FileName, WORDS, Encoding);
    Assert.IsFalse(TfrmEULA.TextHasChanged, Hint);
  end;

VAR NoBom: TEncoding;
begin
  FileName:= newEulaFile;
  NoBom:= TUTF8Encoding.Create(FALSE);
  acceptText(WORDS);
  TRY
    check(TEncoding.UTF8,    'UTF-8 with a byte order mark');
    check(NoBom,             'UTF-8 without one');
    check(TEncoding.Unicode, 'UTF-16');
    check(TEncoding.ANSI,    'ANSI');
    TFile.WriteAllText(FileName, WORDS + ' new', TEncoding.ANSI);
    Assert.IsTrue(TfrmEULA.TextHasChanged, 'New words');
  FINALLY
    FreeAndNil(NoBom);
    System.SysUtils.DeleteFile(FileName);
    deleteAnswer;
  END;
end;


procedure TTestFormUniversalEula.IsOtherText_AcceptedWithoutMarkAsks;
begin
  deleteAnswer;
  TfrmEULA.SaveAnswer(TRUE);
  TRY
    Assert.IsTrue(TfrmEULA.IsOtherText(OLD_TEXT), 'Nobody knows which text this user accepted');
    Assert.IsFalse(TfrmEULA.MustAskAgain, 'He is no new user');
  FINALLY
    deleteAnswer;
  END;
end;


procedure TTestFormUniversalEula.TextHasChanged_FileThatChanges;
VAR FileName: string;
begin
  FileName:= newEulaFile;
  acceptText(OLD_TEXT);
  TRY
    TFile.WriteAllText(FileName, OLD_TEXT);
    Assert.IsFalse(TfrmEULA.TextHasChanged, 'The accepted text');
    TFile.WriteAllText(FileName, NEW_TEXT);
    Assert.IsTrue(TfrmEULA.TextHasChanged, 'A new text');
    acceptText(NEW_TEXT);
    Assert.IsFalse(TfrmEULA.TextHasChanged, 'The new text was accepted');
    TFile.WriteAllText(FileName, '');
    Assert.IsFalse(TfrmEULA.TextHasChanged, 'An empty file: there is nothing to accept');
  FINALLY
    System.SysUtils.DeleteFile(FileName);
    deleteAnswer;
  END;
end;


procedure TTestFormUniversalEula.TextHasChanged_NeverAskedOrRefusedIsNotAChange;
VAR FileName: string;
begin
  FileName:= newEulaFile;
  TRY
    TFile.WriteAllText(FileName, NEW_TEXT);
    deleteAnswer;
    Assert.IsFalse(TfrmEULA.TextHasChanged, 'Never asked');
    TfrmEULA.SaveAnswer(FALSE);
    Assert.IsFalse(TfrmEULA.TextHasChanged, 'Asked, no yes: MustAskAgain handles it');
    TfrmEULA.SaveAnswer(TRUE);
    Assert.IsTrue(TfrmEULA.TextHasChanged, 'Accepted, without a mark');
  FINALLY
    System.SysUtils.DeleteFile(FileName);
    deleteAnswer;
  END;
end;


procedure TTestFormUniversalEula.TextHasChanged_LockedFileDoesNotAskOrRaise;
VAR
  FileName: string;
  Lock: TFileStream;
begin
  FileName:= newEulaFile;
  acceptText(OLD_TEXT);
  TRY
    TFile.WriteAllText(FileName, NEW_TEXT);
    Lock:= TFileStream.Create(FileName, fmOpenRead OR fmShareExclusive);
    TRY
      Assert.IsFalse(TfrmEULA.TextHasChanged, 'The file cannot be read');
    FINALLY
      FreeAndNil(Lock);
    END;
    Assert.IsTrue(TfrmEULA.TextHasChanged, 'The file can be read again');
  FINALLY
    System.SysUtils.DeleteFile(FileName);
    deleteAnswer;
  END;
end;


procedure TTestFormUniversalEula.RefusedNewText_AsksAgainButIsNoNewUser;
begin
  acceptText(OLD_TEXT);
  TRY
    TfrmEULA.SaveNoBeforeQuestion(TRUE);
    Assert.IsFalse(TfrmEULA.MustAskAgain, 'A new user would lose settings: the program shows him all windows of the first start');
    Assert.IsTrue(TfrmEULA.IsOtherText(NEW_TEXT), 'The next start asks again');

    deleteAnswer;
    TfrmEULA.SaveNoBeforeQuestion(TRUE);
    Assert.IsTrue(TfrmEULA.MustAskAgain, 'A new user who did not accept');
  FINALLY
    deleteAnswer;
  END;
end;


procedure TTestFormUniversalEula.SaveNo_WithoutRememberIsAsBefore;
begin
  acceptText(OLD_TEXT);
  TRY
    TfrmEULA.SaveNoBeforeQuestion(FALSE);
    Assert.IsTrue(TfrmEULA.MustAskAgain);
  FINALLY
    deleteAnswer;
  END;
end;


initialization
  TDUnitX.RegisterTestFixture(TTestFormUniversalEula);

end.
