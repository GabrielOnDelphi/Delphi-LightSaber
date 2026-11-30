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
  end;


IMPLEMENTATION

USES
  LightVcl.Visual.AppData, LightVcl.Common.Translate, LightVcl.Visual.SpinEdit;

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


initialization
  TDUnitX.RegisterTestFixture(TTestTranslatorSpinEditSplit);
end.
