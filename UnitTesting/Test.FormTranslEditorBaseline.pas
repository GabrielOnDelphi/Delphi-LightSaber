unit Test.FormTranslEditorBaseline;

{=============================================================================================================
   Unit tests for FrameVCL\AutoTranslator\FormTranslEditor.pas - the window that creates a translation.

   Covers one decision: may a missing English.ini be made from the texts that are on screen now?
   Only while English is in use. With German on screen, the German texts would become the "English" of the program.

   No window is created: the decision is a class function.
   All files live in a folder of the run (Test.RunFolder), deleted in TearDown.

   Not in Test.FormTranslEditor.pas: that unit is old, names controls the form does not have, and does not compile.
=============================================================================================================}

INTERFACE

USES
  DUnitX.TestFramework,
  FormTranslEditor;

TYPE
  { Opens the protected decision }
  TTranslEditorProbe = class(TfrmTranslEditor)
  public
    class function MayCreateEnglish(CONST EnglishFile: string): Boolean; static;
    class function Refusal(CONST TargetFile: string): string; static;
    class function MustAsk(CONST TargetFile: string; Overwrite: Boolean): Boolean; static;
  end;

  [TestFixture]
  TTestFormTranslEditorBaseline = class
  private
    FFolder: string;
    FEnglishFile: string;
    FGermanFile: string;
    FOldLanguage: string;
    FOldAuthors: string;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    [Test]
    procedure Test_EnglishMissing_GermanInUse_IsNotCreated;

    [Test]
    procedure Test_EnglishMissing_EnglishInUse_IsCreated;

    [Test]
    procedure Test_EnglishExists_IsNotCreated;

    { May a translation be made from the texts on screen? }
    [Test]
    procedure Test_NewFrench_GermanInUse_IsRefused;

    [Test]
    procedure Test_NewFrench_GermanInUse_EnglishMissing_NamesTheFile;

    [Test]
    procedure Test_NewFrench_EnglishInUse_IsAllowed;

    [Test]
    procedure Test_UpdateGerman_GermanInUse_IsAllowed;

    { Must the window ask "Overwrite?" ? }
    [Test]
    procedure Test_AsksOverwrite_OnlyWithTheOption;
  end;


IMPLEMENTATION

USES
  System.SysUtils,
  LightCore.TextFile,
  LightVcl.Visual.AppData,
  LightVcl.Common.Translate,
  Test.RunFolder;

CONST
  RunPrefix = 'TestFormTranslEditorBaseline';
  LangText  = '[Authors]' + #13#10 + 'Name=Test author' + #13#10;


class function TTranslEditorProbe.MayCreateEnglish(CONST EnglishFile: string): Boolean;
begin
  Result:= needsEnglishBaseline(EnglishFile);
end;


class function TTranslEditorProbe.Refusal(CONST TargetFile: string): string;
begin
  Result:= wrongSourceLanguage(TargetFile);
end;


class function TTranslEditorProbe.MustAsk(CONST TargetFile: string; Overwrite: Boolean): Boolean;
begin
  Result:= mustAskOverwrite(TargetFile, Overwrite);
end;


procedure TTestFormTranslEditorBaseline.Setup;
begin
  Assert.IsNotNull(AppData.Translator, 'Precondition: the program has a translator');
  FOldLanguage:= AppData.Translator.CurLanguage;
  FOldAuthors := AppData.Translator.Authors;

  FFolder     := NewRunFolder(RunPrefix);
  FEnglishFile:= FFolder + 'English.ini';
  FGermanFile := FFolder + 'German.ini';
  StringToFile(FGermanFile, LangText, woOverwrite, wpOn);
end;


{ The translator is global: the next test must find the language it had }
procedure TTestFormTranslEditorBaseline.TearDown;
begin
  if FOldLanguage <> '' then
    begin
      AppData.Translator.CurLanguage:= FOldLanguage;
      AppData.Translator.Authors:= FOldAuthors;
    end;
  DeleteRunFolder(FFolder, RunPrefix);
end;


procedure TTestFormTranslEditorBaseline.Test_EnglishMissing_GermanInUse_IsNotCreated;
begin
  AppData.Translator.CurLanguage:= FGermanFile;
  Assert.AreEqual('German.ini', AppData.Translator.CurLanguageName, 'Precondition: German is in use');

  Assert.IsFalse(TTranslEditorProbe.MayCreateEnglish(FEnglishFile), 'The screen shows German, so its texts must not become English.ini');
end;


procedure TTestFormTranslEditorBaseline.Test_EnglishMissing_EnglishInUse_IsCreated;
begin
  AppData.Translator.CurLanguage:= FEnglishFile;   { A first run: English is in use and its file does not exist yet }
  Assert.AreEqual('English.ini', AppData.Translator.CurLanguageName, 'Precondition: English is in use');

  Assert.IsTrue(TTranslEditorProbe.MayCreateEnglish(FEnglishFile), 'The screen shows English, so English.ini can be made from it');
end;


procedure TTestFormTranslEditorBaseline.Test_EnglishExists_IsNotCreated;
begin
  StringToFile(FEnglishFile, LangText, woOverwrite, wpOn);
  AppData.Translator.CurLanguage:= FEnglishFile;

  Assert.IsFalse(TTranslEditorProbe.MayCreateEnglish(FEnglishFile), 'An existing English.ini must never be replaced');
end;


procedure TTestFormTranslEditorBaseline.Test_NewFrench_GermanInUse_IsRefused;
begin
  StringToFile(FEnglishFile, LangText, woOverwrite, wpOn);
  AppData.Translator.CurLanguage:= FGermanFile;

  Assert.Contains(TTranslEditorProbe.Refusal(FFolder + 'French.ini') , 'Switch the program to English', 'French must not be made from German texts');
  Assert.Contains(TTranslEditorProbe.Refusal(FEnglishFile)           , 'Switch the program to English', 'English must not be made from German texts');
end;


{ The language selector lists only files that exist, so without English.ini the user cannot switch to English }
procedure TTestFormTranslEditorBaseline.Test_NewFrench_GermanInUse_EnglishMissing_NamesTheFile;
begin
  AppData.Translator.CurLanguage:= FGermanFile;

  Assert.Contains(TTranslEditorProbe.Refusal(FFolder + 'French.ini'), FEnglishFile, 'The message must name the missing file');
end;


procedure TTestFormTranslEditorBaseline.Test_NewFrench_EnglishInUse_IsAllowed;
begin
  AppData.Translator.CurLanguage:= FEnglishFile;

  Assert.AreEqual('', TTranslEditorProbe.Refusal(FFolder + 'French.ini'));
end;


{ The screen shows German with the texts that are not translated yet in English: the right source for an update of German.ini }
procedure TTestFormTranslEditorBaseline.Test_UpdateGerman_GermanInUse_IsAllowed;
begin
  AppData.Translator.CurLanguage:= FGermanFile;

  Assert.AreEqual('', TTranslEditorProbe.Refusal(FGermanFile));
end;


procedure TTestFormTranslEditorBaseline.Test_AsksOverwrite_OnlyWithTheOption;
begin
  Assert.IsTrue (TTranslEditorProbe.MustAsk(FGermanFile, TRUE)            , 'The existing file will be replaced');
  Assert.IsFalse(TTranslEditorProbe.MustAsk(FGermanFile, FALSE)           , 'Option off: nothing is replaced');
  Assert.IsFalse(TTranslEditorProbe.MustAsk(FFolder + 'French.ini', TRUE) , 'A new file replaces nothing');
end;


INITIALIZATION
  TDUnitX.RegisterTestFixture(TTestFormTranslEditorBaseline);

end.
