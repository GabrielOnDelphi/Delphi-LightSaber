UNIT Test.LightVcl.Common.Translate;

{=============================================================================================================
   Unit tests for LightVcl.Common.Translate.pas
   TTranslator.LoadTranslation must translate the two label texts (Caption1, Caption2) of a TCubicSpinEditSplit.
   The language file is written into a folder this test creates under %TEMP%, and only that folder is deleted.
   Linked by Tests_LightVcl.Forms.dpr (Tests_LightVcl.Translator.dpr names a TranslatorAPI unit that no longer exists, so it does not build).
=============================================================================================================}

INTERFACE

USES
  DUnitX.TestFramework,
  System.SysUtils, System.Classes, System.IniFiles,
  Vcl.Forms;

TYPE
  [TestFixture]
  TTestTranslatorSpinEditSplit = class
  private
    FFolder: string;
    procedure deleteInsideFolder(CONST FileName: string);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestLoadTranslation_TranslatesCaption1AndCaption2;

    { TCubicLabelEdit descends from TCustomLabeledEdit, not from TLabeledEdit }
    [Test]
    procedure TestLoadTranslation_TranslatesTheLabelOfACubicLabelEdit;

    { T127: a form that has no section in the language file stayed untranslated without a word }
    [Test]
    procedure TestLoadTranslation_NoSection_LogsOneLine;
    [Test]
    procedure TestLoadTranslation_SectionPresent_LogsNothing;
  end;


IMPLEMENTATION

USES
  LightVcl.Visual.AppData, LightVcl.Common.Translate, LightVcl.Visual.SpinEdit, LightVcl.Visual.LabelEdit;

CONST
  FormName = 'frmTranslSpinTest';
  BoxName  = 'spnTest';


procedure TTestTranslatorSpinEditSplit.Setup;
begin
  FFolder:= IncludeTrailingPathDelimiter(GetEnvironmentVariable('TEMP')) + 'LightTranslTest_' + TGUID.NewGuid.ToString + PathDelim;
  if NOT ForceDirectories(FFolder)
  then raise Exception.Create('Setup: cannot create ' + FFolder);
end;


{ Deletes a file only when its full path starts with the folder this run created }
procedure TTestTranslatorSpinEditSplit.deleteInsideFolder(CONST FileName: string);
begin
  if (FFolder <> '') AND (Pos('LightTranslTest_', FFolder) > 0) AND SameText(Copy(FileName, 1, Length(FFolder)), FFolder)
  then System.SysUtils.DeleteFile(FileName);
end;


procedure TTestTranslatorSpinEditSplit.TearDown;
begin
  deleteInsideFolder(FFolder + 'TestLang.ini');
  if Pos('LightTranslTest_', FFolder) > 0
  then RemoveDir(FFolder);
end;


procedure TTestTranslatorSpinEditSplit.TestLoadTranslation_TranslatesCaption1AndCaption2;
VAR
  LangFile, OldLanguage: string;
  Ini: TMemIniFile;
  Translator: TTranslator;
  Form: TForm;
  Box: TCubicSpinEditSplit;
begin
  { # Language file with the two label texts of the box }
  LangFile:= FFolder + 'TestLang.ini';
  Ini:= TMemIniFile.Create(LangFile, TEncoding.UTF8);
  TRY
    Ini.WriteString(FormName, BoxName + '.Caption1', 'Fensterdeckkraft');
    Ini.WriteString(FormName, BoxName + '.Caption2', 'von 255');
    Ini.UpdateFile;
  FINALLY
    FreeAndNil(Ini);
  END;

  Translator:= TTranslator.Create(AppData);
  OldLanguage:= Translator.CurLanguage;   { Restored before the free: the destructor saves it as Last_Language }
  TRY
    Form:= TForm.CreateNew(NIL);
    TRY
      Form.Name:= FormName;
      Box:= TCubicSpinEditSplit.Create(Form);
      Box.Name  := BoxName;
      Box.Parent:= Form;
      Box.Caption1:= 'Window opacity';
      Box.Caption2:= 'of 255';

      Translator.CurLanguage:= LangFile;
      Translator.LoadTranslation(Form);

      Assert.AreEqual('Fensterdeckkraft', Box.Caption1, 'Caption1 must come from the language file');
      Assert.AreEqual('von 255',          Box.Caption2, 'Caption2 must come from the language file');
    FINALLY
      FreeAndNil(Form);
    END;
  FINALLY
    Translator.CurLanguage:= OldLanguage;
    FreeAndNil(Translator);
  END;
end;


procedure TTestTranslatorSpinEditSplit.TestLoadTranslation_TranslatesTheLabelOfACubicLabelEdit;
VAR
  LangFile, OldLanguage: string;
  Ini: TMemIniFile;
  Translator: TTranslator;
  Form: TForm;
  Edit: TCubicLabelEdit;
begin
  LangFile:= FFolder + 'TestLang.ini';
  Ini:= TMemIniFile.Create(LangFile, TEncoding.UTF8);
  TRY
    Ini.WriteString(FormName, 'edtTest.SubLabel.Caption', 'Text anzeigen');
    Ini.UpdateFile;
  FINALLY
    FreeAndNil(Ini);
  END;

  Translator:= TTranslator.Create(AppData);
  OldLanguage:= Translator.CurLanguage;   { Restored before the free: the destructor saves it as Last_Language }
  TRY
    Form:= TForm.CreateNew(NIL);
    TRY
      Form.Name:= FormName;
      Edit:= TCubicLabelEdit.Create(Form);
      Edit.Name  := 'edtTest';
      Edit.Parent:= Form;
      Edit.EditLabel.Caption:= 'Show text';

      Translator.CurLanguage:= LangFile;
      Translator.LoadTranslation(Form);
      Assert.AreEqual('Text anzeigen', Edit.EditLabel.Caption);
    FINALLY
      FreeAndNil(Form);
    END;
  FINALLY
    Translator.CurLanguage:= OldLanguage;
    FreeAndNil(Translator);
  END;
end;


{ How many times Text stands in the log of the program }
function CountInLog(CONST Text: string): Integer;
VAR
  Log: string;
  Position: Integer;
begin
  Result:= 0;
  Log:= AppData.RamLog.GetAsText;
  Position:= Pos(Text, Log);
  while Position > 0 do
    begin
      Inc(Result);
      Position:= Pos(Text, Log, Position + Length(Text));
    end;
end;


{ Writes a language file whose only section is SectionName, then translates the form NameOfForm three times:
  once by a live switch of the language and twice alone, as AppData.CreateForm does.
  Returns the number of log lines that name the form. The name is unique, so lines of other tests do not count. }
function LinesLoggedFor(CONST LangFile, SectionName, NameOfForm: string): Integer;
VAR
  OldLanguage: string;
  Ini: TMemIniFile;
  Translator: TTranslator;
  Form: TForm;
begin
  Ini:= TMemIniFile.Create(LangFile, TEncoding.UTF8);
  TRY
    Ini.WriteString(SectionName, 'btnOK.Caption', 'Gut');
    Ini.UpdateFile;
  FINALLY
    FreeAndNil(Ini);
  END;

  Translator:= TTranslator.Create(AppData);
  OldLanguage:= Translator.CurLanguage;   { Restored before the free: the destructor saves it as Last_Language }
  TRY
    Form:= TForm.CreateNew(NIL);
    TRY
      Form.Name:= NameOfForm;
      Translator.CurLanguage:= LangFile;
      Translator.LoadTranslation(Form);
      Translator.LoadTranslation(Form);
      Result:= CountInLog('[' + NameOfForm + ']');
    FINALLY
      FreeAndNil(Form);
    END;
  FINALLY
    Translator.CurLanguage:= OldLanguage;
    FreeAndNil(Translator);
  END;
end;


procedure TTestTranslatorSpinEditSplit.TestLoadTranslation_NoSection_LogsOneLine;
begin
  Assert.AreEqual(1, LinesLoggedFor(FFolder + 'TestLang.ini', 'MainForm', 'frmNoSectionT127'), 'One log line for the form, however often it is translated');
  Assert.IsTrue(CountInLog('TestLang.ini') > 0, 'The line must name the language file');
end;


procedure TTestTranslatorSpinEditSplit.TestLoadTranslation_SectionPresent_LogsNothing;
begin
  Assert.AreEqual(0, LinesLoggedFor(FFolder + 'TestLang.ini', 'frmHasSectionT127', 'frmHasSectionT127'));
end;


initialization
  TDUnitX.RegisterTestFixture(TTestTranslatorSpinEditSplit);
end.
