unit Test.LightVcl.Translate;

{=============================================================================================================
   Unit tests for LightVcl.Common.Translate.pas
   Tests TTranslator - RTTI-based translation system for VCL applications.

   Includes TestInsight support: define TESTINSIGHT in project options.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.IOUtils,
  System.IniFiles,
  Vcl.Forms,
  Vcl.Menus,
  Vcl.StdCtrls,
  Vcl.ExtCtrls,
  LightCore.AppData,
  LightVcl.Common.Translate;

type
  [TestFixture]
  TTestTranslator = class
  private
    FTestLangFolder: string;
    FTestForm: TForm;
    FTestLabel: TLabel;
    FEventFired: Boolean;
    procedure CreateTestLanguageFile(const FileName, LabelHint: string);
    procedure createLangFileAt(const FullPath, LabelHint: string);
    function  prepareLangFolder(const LangFolder: string; const OwnFiles: array of string): Boolean;
    procedure deleteLangFile(const LangFolder, FullPath: string);
    function  warningLogged(FromIndex: Integer; const Text: string): Boolean;
    function  nextStartAfterLockedStart(const UserChoice: string): string;
    procedure CleanupTestFiles;
    procedure DoEventHandler(Sender: TObject);
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { Constructor Tests }
    [Test]
    procedure TestCreate_WithValidAppData;

    [Test]
    procedure TestCreate_WithNilAppData_RaisesException;

    { Path Tests }
    [Test]
    procedure TestGetLangFolder;

    [Test]
    procedure TestGetLangFolder_EndsWithBackslash;

    [Test]
    procedure TestDefaultLang;

    [Test]
    procedure TestDefaultLang_ContainsEnglish;

    { CurLanguage Property Tests }
    [Test]
    procedure TestCurLanguageName;

    [Test]
    procedure TestCurLanguage_SetGet;

    [Test]
    procedure TestCurLanguage_RequiresFullPath;

    { DontTranslate Constant Tests }
    [Test]
    procedure TestDontTranslateConstant;

    [Test]
    procedure TestDontTranslateConstant_IsBitwise;

    { trs Function Tests }
    [Test]
    procedure TestTrs_ReturnsInputString;

    [Test]
    procedure TestTrs_EmptyString;

    [Test]
    procedure TestTrs_UnicodeString;

    { DontSaveEmpty Property Tests }
    [Test]
    procedure TestDontSaveEmpty_DefaultTrue;

    { Authors Property Tests }
    [Test]
    procedure TestAuthors_CanBeSet;

    { LoadTranslation Tests }
    [Test]
    procedure TestLoadTranslation_NonExistentFile;

    [Test]
    procedure TestLoadTranslation_FormWithDontTranslateTag;

    [Test]
    procedure TestLoadTranslation_AppliesTranslation;

    [Test]
    procedure TestLoadTranslation_ControlInsideFrame;

    { The section [Texts] }
    [Test]
    procedure TestTexts_TitleControlAndList;
    [Test]
    procedure TestTexts_NextLanguageWithoutText_BackToEnglish;
    [Test]
    procedure TestTexts_TitleWithFileName_StaysAsItIs;
    [Test]
    procedure TestTexts_Trs_EqualSignSpacesAndEnter;
    [Test]
    procedure TestTexts_Trs_EnterAtTheEnd_NotDoubled;
    [Test]
    procedure TestTexts_SpacesAround_BackToEnglish;
    [Test]
    procedure TestTexts_MenuHotkey_BackToEnglish;
    [Test]
    procedure TestTexts_ListInPanelWithoutParent_DoesNotRaise;
    [Test]
    procedure TestTexts_KeysThatDifferOnlyInCase;

    [Test]
    procedure TestSaveTranslation_ControlInsideFrame;

    { SaveTranslation Tests }
    [Test]
    procedure TestSaveTranslation_CreatesFile;

    [Test]
    procedure TestSaveTranslation_OverwriteTrue;

    [Test]
    procedure TestSaveTranslation_OverwriteTrue_KeepsTexts;

    [Test]
    procedure TestSaveTranslation_CreatesLangFolder;

    [Test]
    procedure TestSaveTranslation_OverwriteFalse_KeepsTranslations;

    [Test]
    procedure TestSaveTranslation_OverwriteFalse_AnsiFileBecomesUtf8;

    { Encoding of the language file }
    [Test]
    procedure TestLoadTranslation_Utf8WithoutBom;

    [Test]
    procedure TestLoadTranslation_AnsiFile;

    [Test]
    procedure TestLoadTranslation_OtherEncodings;

    [Test]
    procedure TestSaveTranslation_OverwriteFalse_Utf16AndEmptyFile;

    { LoadDefaultTranslation Tests }
    [Test]
    procedure TestLoadDefaultTranslation;

    { LoadLastTranslation Tests - a language file that exists but cannot be read must not raise at start-up }
    [Test]
    procedure TestLoadLastTranslation_LockedFile_FallsBackToDefault;

    [Test]
    procedure TestLoadLastTranslation_LockedDefault_KeepsDesignText;

    [Test]
    procedure TestLoadLastTranslation_InvalidUtf8_FallsBackToDefault;

    [Test]
    procedure TestLoadLastTranslation_LockedFile_KeepsChoiceForNextStart;

    [Test]
    procedure TestLoadLastTranslation_LockedFile_NewChoiceIsSaved;

    { OnTranslationLoaded Event Tests }
    [Test]
    procedure TestOnTranslationLoaded_EventFires;

    { ParseCtrlsWithAction Tests }
    [Test]
    procedure TestParseCtrlsWithAction_DefaultFalse;
  end;

implementation

uses
  System.Classes,
  LightCore.IO, LightCore.LogTypes,
  LightVcl.Visual.AppData;


procedure TTestTranslator.Setup;
begin
  // Create test form with controls
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Name:= 'TestForm';
  FTestForm.Caption:= 'Test Form Caption';

  FTestLabel:= TLabel.Create(FTestForm);
  FTestLabel.Parent:= FTestForm;
  FTestLabel.Name:= 'lblTest';
  FTestLabel.Hint:= 'Original Hint';

  FTestLangFolder:= TAppDataCore.AppDataFolder(TRUE) + 'Lang\';
  ForceDirectoriesE(FTestLangFolder);
end;


procedure TTestTranslator.TearDown;
begin
  CleanupTestFiles;
  FreeAndNil(FTestForm);  // This also frees FTestLabel
end;


procedure TTestTranslator.CreateTestLanguageFile(const FileName, LabelHint: string);
var
  Ini: TMemIniFile;
begin
  ForceDirectoriesE(FTestLangFolder);
  Ini:= TMemIniFile.Create(FTestLangFolder + FileName, TEncoding.UTF8);
  TRY
    Ini.WriteString('Authors', 'Name', 'TestAuthor');
    Ini.WriteString('TestForm', 'lblTest.Hint', LabelHint);
    Ini.UpdateFile;
  FINALLY
    FreeAndNil(Ini);
  END;
end;


procedure TTestTranslator.CleanupTestFiles;
begin
  // Clean up test language files
  if DirectoryExists(FTestLangFolder)
  then
    begin
      if FileExists(FTestLangFolder + 'TestLang.ini')
      then DeleteFile(FTestLangFolder + 'TestLang.ini');

      if FileExists(FTestLangFolder + 'English.ini')
      then DeleteFile(FTestLangFolder + 'English.ini');
    end;
end;


{ Writes a language file at a full path. The LoadLastTranslation tests need the files in TTranslator.GetLangFolder (beside the EXE), not in FTestLangFolder (the AppData folder): the constructor builds CurLanguage from GetLangFolder. }
procedure TTestTranslator.createLangFileAt(const FullPath, LabelHint: string);
begin
  ForceDirectoriesE(ExtractFilePath(FullPath));
  VAR Ini:= TMemIniFile.Create(FullPath, TEncoding.UTF8);
  TRY
    Ini.WriteString('Authors', 'Name', 'TestAuthor');
    Ini.WriteString('TestForm', 'lblTest.Hint', LabelHint);
    Ini.UpdateFile;
  FINALLY
    FreeAndNil(Ini);
  END;
end;


{ Checks that none of the files the test will write exist yet, so the test deletes only its own files.
  Returns TRUE when the language folder does not exist yet: the test then removes it at the end (RemoveDir removes only an empty folder). }
function TTestTranslator.prepareLangFolder(const LangFolder: string; const OwnFiles: array of string): Boolean;
begin
  for VAR FullPath in OwnFiles do
    Assert.IsFalse(FileExists(FullPath), 'The test would overwrite and delete a file it did not create: '+ FullPath);
  Result:= NOT DirectoryExists(LangFolder);
end;


{ Deletes a file that a test wrote, and only when it lies inside the language folder of the test EXE }
procedure TTestTranslator.deleteLangFile(const LangFolder, FullPath: string);
begin
  Assert.IsTrue(SameText(ExtractFilePath(FullPath), LangFolder), 'Refusing to delete a file outside the test language folder: '+ FullPath);
  if FileExists(FullPath)
  then DeleteFile(FullPath);
end;


{ TRUE when the application log received, at or after line FromIndex, a warning that contains Text }
function TTestTranslator.warningLogged(FromIndex: Integer; const Text: string): Boolean;
begin
  Assert.IsNotNull(AppDataCore, 'The test runner must create AppData');
  VAR Lines:= AppDataCore.RamLog.Lines;
  for VAR i:= FromIndex to Lines.Count - 1 do
    if (Lines[i].Level = lvWarnings)
    AND (Pos(Text, Lines[i].Msg) > 0)
    then EXIT(TRUE);
  Result:= FALSE;
end;


{ Constructor Tests }

procedure TTestTranslator.TestCreate_WithValidAppData;
var
  Trans: TTranslator;
begin
  Trans:= TTranslator.Create(AppDataCore);
  TRY
    Assert.IsNotNull(Trans, 'TTranslator should be created successfully');
  FINALLY
    FreeAndNil(Trans);
  END;
end;


procedure TTestTranslator.TestCreate_WithNilAppData_RaisesException;
begin
  Assert.WillRaiseAny(
    procedure
    var
      Trans: TTranslator;
    begin
      Trans:= TTranslator.Create(NIL);
      FreeAndNil(Trans);
    end
  );
end;


{ Path Tests }

procedure TTestTranslator.TestGetLangFolder;
var
  Trans: TTranslator;
  Folder: string;
begin
  Trans:= TTranslator.Create(AppDataCore);
  TRY
    Folder:= Trans.GetLangFolder;
    Assert.IsNotEmpty(Folder, 'GetLangFolder should return non-empty string');
    Assert.Contains(Folder, 'Lang', 'GetLangFolder should contain "Lang"');
  FINALLY
    FreeAndNil(Trans);
  END;
end;


procedure TTestTranslator.TestGetLangFolder_EndsWithBackslash;
var
  Trans: TTranslator;
  Folder: string;
begin
  Trans:= TTranslator.Create(AppDataCore);
  TRY
    Folder:= Trans.GetLangFolder;
    Assert.AreEqual('\', Folder[Length(Folder)], 'GetLangFolder should end with backslash');
  FINALLY
    FreeAndNil(Trans);
  END;
end;


procedure TTestTranslator.TestDefaultLang;
var
  Trans: TTranslator;
begin
  Trans:= TTranslator.Create(AppDataCore);
  TRY
    Assert.AreEqual('English.ini', Trans.DefaultLang, 'DefaultLang should return English.ini');
  FINALLY
    FreeAndNil(Trans);
  END;
end;


procedure TTestTranslator.TestDefaultLang_ContainsEnglish;
var
  Trans: TTranslator;
begin
  Trans:= TTranslator.Create(AppDataCore);
  TRY
    Assert.Contains(Trans.DefaultLang, 'English', 'DefaultLang should contain English');
  FINALLY
    FreeAndNil(Trans);
  END;
end;


{ CurLanguage Property Tests }

procedure TTestTranslator.TestCurLanguageName;
var
  Trans: TTranslator;
begin
  Trans:= TTranslator.Create(AppDataCore);
  TRY
    // CurLanguageName returns just the filename portion
    Assert.IsNotEmpty(Trans.CurLanguageName, 'CurLanguageName should return non-empty string');
    Assert.AreEqual(0, Pos(PathDelim, Trans.CurLanguageName), 'CurLanguageName should not contain path delimiter');
  FINALLY
    FreeAndNil(Trans);
  END;
end;


procedure TTestTranslator.TestCurLanguage_SetGet;
var
  Trans: TTranslator;
  TestPath: string;
begin
  Trans:= TTranslator.Create(AppDataCore);
  TRY
    CreateTestLanguageFile('TestLang.ini', 'Test Hint');
    TestPath:= FTestLangFolder + 'TestLang.ini';

    Trans.CurLanguage:= TestPath;
    Assert.AreEqual(TestPath, Trans.CurLanguage, 'CurLanguage getter should return full path');
    Assert.AreEqual('TestLang.ini', Trans.CurLanguageName, 'CurLanguageName should return just filename');
  FINALLY
    FreeAndNil(Trans);
  END;
end;


procedure TTestTranslator.TestCurLanguage_RequiresFullPath;
var
  Trans: TTranslator;
begin
  Trans:= TTranslator.Create(AppDataCore);
  TRY
    Assert.WillRaise(
      procedure
      begin
        Trans.CurLanguage:= 'JustFilename.ini';  // No path - should raise assertion
      end
    );
  FINALLY
    FreeAndNil(Trans);
  END;
end;


{ DontTranslate Constant Tests }

procedure TTestTranslator.TestDontTranslateConstant;
begin
  Assert.AreEqual(128, DontTranslate, 'DontTranslate should equal 128');
end;


procedure TTestTranslator.TestDontTranslateConstant_IsBitwise;
begin
  // 128 is binary 10000000, which is suitable for bitwise operations
  Assert.AreEqual(1 shl 7, DontTranslate, 'DontTranslate should be bit 7 (128)');
end;


{ trs Function Tests }

procedure TTestTranslator.TestTrs_ReturnsInputString;
var
  Input, Output: string;
begin
  Input:= 'Hello World';
  Output:= trs(Input);
  Assert.AreEqual(Input, Output, 'trs should return input string unchanged (placeholder)');
end;


procedure TTestTranslator.TestTrs_EmptyString;
begin
  Assert.AreEqual('', trs(''), 'trs should handle empty string');
end;


procedure TTestTranslator.TestTrs_UnicodeString;
var
  Unicode: string;
begin
  Unicode:= 'Привет Мир 你好世界';
  Assert.AreEqual(Unicode, trs(Unicode), 'trs should handle Unicode strings');
end;


{ DontSaveEmpty Property Tests }

procedure TTestTranslator.TestDontSaveEmpty_DefaultTrue;
var
  Trans: TTranslator;
begin
  Trans:= TTranslator.Create(AppDataCore);
  TRY
    Assert.IsTrue(Trans.DontSaveEmpty, 'DontSaveEmpty should default to True');
  FINALLY
    FreeAndNil(Trans);
  END;
end;


{ Authors Property Tests }

procedure TTestTranslator.TestAuthors_CanBeSet;
var
  Trans: TTranslator;
begin
  Trans:= TTranslator.Create(AppDataCore);
  TRY
    Trans.Authors:= 'Test Author';
    Assert.AreEqual('Test Author', Trans.Authors, 'Authors property should be settable');
  FINALLY
    FreeAndNil(Trans);
  END;
end;


{ LoadTranslation Tests }

procedure TTestTranslator.TestLoadTranslation_NonExistentFile;
var
  Trans: TTranslator;
begin
  Trans:= TTranslator.Create(AppDataCore);
  TRY
    // Set a non-existent language file path
    Trans.CurLanguage:= FTestLangFolder + 'NonExistent.ini';
    FTestLabel.Hint:= 'Original Hint';

    // LoadTranslation should handle non-existent file gracefully and leave properties unchanged
    Trans.LoadTranslation(FTestForm, TRUE);

    Assert.AreEqual('Original Hint', FTestLabel.Hint, 'A non-existent translation file must leave properties unchanged');
  FINALLY
    FreeAndNil(Trans);
  END;
end;


procedure TTestTranslator.TestLoadTranslation_FormWithDontTranslateTag;
var
  Trans: TTranslator;
begin
  Trans:= TTranslator.Create(AppDataCore);
  TRY
    CreateTestLanguageFile('TestLang.ini', 'Translated Hint');
    Trans.CurLanguage:= FTestLangFolder + 'TestLang.ini';

    FTestForm.Tag:= DontTranslate;
    FTestLabel.Hint:= 'Original Hint';

    Trans.LoadTranslation(FTestForm, TRUE);

    // Hint should remain unchanged because form has DontTranslate tag
    Assert.AreEqual('Original Hint', FTestLabel.Hint, 'Controls on DontTranslate forms should not be translated');
  FINALLY
    FTestForm.Tag:= 0;  // Reset
    FreeAndNil(Trans);
  END;
end;


procedure TTestTranslator.TestLoadTranslation_AppliesTranslation;
var
  Trans: TTranslator;
begin
  Trans:= TTranslator.Create(AppDataCore);
  TRY
    CreateTestLanguageFile('TestLang.ini', 'Translated Hint');
    Trans.CurLanguage:= FTestLangFolder + 'TestLang.ini';

    FTestLabel.Hint:= 'Original Hint';

    Trans.LoadTranslation(FTestForm, TRUE);

    Assert.AreEqual('Translated Hint', FTestLabel.Hint, 'Translation should be applied to label hint');
  FINALLY
    FreeAndNil(Trans);
  END;
end;


{ A control dropped on a TFrame is owned by the frame, not by the form, so it is not in Form.Components.
  Its key in the INI file is <FrameName>.<ControlName>.<Property>, in the section of the host form. }
function createFrameWithButton(Form: TForm): TButton;
begin
  VAR Frame:= TFrame.Create(Form);    // Owner frees it
  Frame.Name:= 'fraTest';
  Frame.Parent:= Form;

  Result:= TButton.Create(Frame);     // Owned by the frame, like a button from a frame DFM
  Result.Name:= 'btnInFrame';
  Result.Parent:= Frame;
  Result.Caption:= 'Original Caption';
end;


procedure TTestTranslator.TestLoadTranslation_ControlInsideFrame;
var
  Trans: TTranslator;
begin
  VAR Button:= createFrameWithButton(FTestForm);

  VAR Ini:= TMemIniFile.Create(FTestLangFolder + 'TestLang.ini', TEncoding.UTF8);
  TRY
    Ini.WriteString('TestForm', 'fraTest.btnInFrame.Caption', 'Translated Caption');
    Ini.UpdateFile;
  FINALLY
    FreeAndNil(Ini);
  END;

  Trans:= TTranslator.Create(AppDataCore);
  TRY
    Trans.CurLanguage:= FTestLangFolder + 'TestLang.ini';
    Trans.LoadTranslation(FTestForm, TRUE);
    Assert.AreEqual('Translated Caption', Button.Caption, 'A control inside a frame must be translated');
  FINALLY
    FreeAndNil(Trans);
  END;
end;


{ Writes a language file that has only the section [Texts]. Lines: 'key=translation' }
procedure writeTexts(CONST FileName: string; CONST Lines: array of string);
begin
  TFile.WriteAllText(FileName, '[Texts]'+ sLineBreak+ string.Join(sLineBreak, Lines), TEncoding.UTF8);
end;


{ A button inside a panel, both made by code and without a name, and a drop-down list with the second line selected }
procedure addCodeControls(Form: TForm; OUT Button: TButton; OUT Combo: TComboBox);
begin
  VAR Panel:= TPanel.Create(Form);
  Panel.Parent:= Form;
  Button:= TButton.Create(Panel);
  Button.Parent := Panel;
  Button.Caption:= 'Apply';

  Combo:= TComboBox.Create(Form);
  Combo.Parent:= Form;
  Combo.Style := csDropDownList;
  Combo.Items.Add('Snow');
  Combo.Items.Add('Rain');
  Combo.ItemIndex:= 1;
end;


procedure TTestTranslator.TestTexts_TitleControlAndList;
var
  Trans: TTranslator;
  Button: TButton;
  Combo: TComboBox;
begin
  addCodeControls(FTestForm, Button, Combo);
  FTestForm.Caption:= 'Settings';
  writeTexts(FTestLangFolder + 'TestLang.ini', ['Settings=Einstellungen', 'Apply=Anwenden', 'Snow=Schnee', 'Rain=Regen']);

  Trans:= TTranslator.Create(AppDataCore);
  TRY
    Trans.CurLanguage:= FTestLangFolder + 'TestLang.ini';
    Trans.LoadTranslation(FTestForm);
    Assert.AreEqual('Einstellungen', FTestForm.Caption, 'The window title');
    Assert.AreEqual('Anwenden', Button.Caption, 'A button that code made inside a panel');
    Assert.AreEqual('Schnee', Combo.Items[0]);
    Assert.AreEqual('Regen',  Combo.Items[1]);
    Assert.AreEqual(1, Combo.ItemIndex, 'The selected line must stay selected');
  FINALLY
    FreeAndNil(Trans);
  END;
end;


procedure TTestTranslator.TestTexts_NextLanguageWithoutText_BackToEnglish;
var
  Trans: TTranslator;
  Button: TButton;
  Combo: TComboBox;
begin
  addCodeControls(FTestForm, Button, Combo);
  FTestForm.Caption:= 'Settings';
  writeTexts(FTestLangFolder + 'TestLang.ini', ['Settings=Einstellungen', 'Apply=Anwenden', 'Rain=Regen']);

  Trans:= TTranslator.Create(AppDataCore);
  TRY
    Trans.CurLanguage:= FTestLangFolder + 'TestLang.ini';
    Trans.LoadTranslation(FTestForm);
    Assert.AreEqual('Einstellungen', FTestForm.Caption, 'Setup: the form must be translated');

    writeTexts(FTestLangFolder + 'TestLang2.ini', ['Apply=Toepassen']);
    Trans.CurLanguage:= FTestLangFolder + 'TestLang2.ini';
    Trans.LoadTranslation(FTestForm);
    Assert.AreEqual('Settings',  FTestForm.Caption, 'No translation in the new language: English');
    Assert.AreEqual('Rain',      Combo.Items[1]);
    Assert.AreEqual('Toepassen', Button.Caption, 'From one language to the next one');
  FINALLY
    FreeAndNil(Trans);
    TFile.Delete(FTestLangFolder + 'TestLang2.ini');     { Made by this test }
  END;
end;


procedure TTestTranslator.TestTexts_TitleWithFileName_StaysAsItIs;
var
  Trans: TTranslator;
begin
  FTestForm.Caption:= 'Settings of Rain.jpg';
  writeTexts(FTestLangFolder + 'TestLang.ini', ['Settings=Einstellungen', 'Rain=Regen']);

  Trans:= TTranslator.Create(AppDataCore);
  TRY
    Trans.CurLanguage:= FTestLangFolder + 'TestLang.ini';
    Trans.LoadTranslation(FTestForm);
    Assert.AreEqual('Settings of Rain.jpg', FTestForm.Caption);
  FINALLY
    FreeAndNil(Trans);
  END;
end;


procedure TTestTranslator.TestTexts_Trs_EqualSignSpacesAndEnter;
var
  Trans: TTranslator;
begin
  writeTexts(FTestLangFolder + 'TestLang.ini', ['0 ~ off=0 = aus', 'files=Dateien', 'One CRLF two=Eins CRLF zwei']);

  Trans:= TTranslator.Create(AppDataCore);
  TRY
    Trans.CurLanguage:= FTestLangFolder + 'TestLang.ini';
    Trans.LoadTranslation(FTestForm);
    Assert.AreEqual('0 = aus',  Trans.Text('0 = off'));
    Assert.AreEqual(' Dateien', Trans.Text(' files'), 'The space before the text must stay');
    Assert.AreEqual('Eins'#13#10'zwei', Trans.Text('One'#13#10'two').Replace(' ', ''));
    Assert.AreEqual('Unknown text', Trans.Text('Unknown text'));
  FINALLY
    FreeAndNil(Trans);
  END;
end;


procedure TTestTranslator.TestTexts_Trs_EnterAtTheEnd_NotDoubled;
var
  Trans: TTranslator;
begin
  writeTexts(FTestLangFolder + 'TestLang.ini', ['Stop CRLF=Halt CRLF']);

  Trans:= TTranslator.Create(AppDataCore);
  TRY
    Trans.CurLanguage:= FTestLangFolder + 'TestLang.ini';
    Assert.AreEqual('Halt'#13#10, Trans.Text('Stop'#13#10));
  FINALLY
    FreeAndNil(Trans);
  END;
end;


procedure TTestTranslator.TestTexts_SpacesAround_BackToEnglish;
var
  Trans: TTranslator;
begin
  FTestLabel.Caption:= ' files ';
  writeTexts(FTestLangFolder + 'TestLang.ini', ['files=Dateien']);

  Trans:= TTranslator.Create(AppDataCore);
  TRY
    Trans.CurLanguage:= FTestLangFolder + 'TestLang.ini';
    Assert.AreEqual(' Dateien ', FTestLabel.Caption, 'Setup: the label must be translated');

    writeTexts(FTestLangFolder + 'TestLang2.ini', ['Apply=Toepassen']);
    Trans.CurLanguage:= FTestLangFolder + 'TestLang2.ini';
    Assert.AreEqual(' files ', FTestLabel.Caption);
  FINALLY
    FreeAndNil(Trans);
    TFile.Delete(FTestLangFolder + 'TestLang2.ini');     { Made by this test }
  END;
end;


{ The VCL puts a '&' into the captions of a menu by itself (AutoHotkeys) }
procedure TTestTranslator.TestTexts_MenuHotkey_BackToEnglish;
var
  Trans: TTranslator;
  Menu: TPopupMenu;
  Item: TMenuItem;
begin
  Menu:= TPopupMenu.Create(FTestForm);
  Item:= TMenuItem.Create(Menu);
  Item.Caption:= 'Settings';
  Menu.Items.Add(Item);
  Menu.Items.RethinkHotkeys;
  Assert.AreEqual('&Settings', Item.Caption, 'Setup: the VCL must add the hotkey');
  writeTexts(FTestLangFolder + 'TestLang.ini', ['Settings=Einstellungen']);

  Trans:= TTranslator.Create(AppDataCore);
  TRY
    Trans.CurLanguage:= FTestLangFolder + 'TestLang.ini';
    Assert.AreEqual('Einstellungen', StripHotkey(Item.Caption), 'To German');
    Menu.Items.RethinkHotkeys;

    writeTexts(FTestLangFolder + 'TestLang2.ini', ['Apply=Toepassen']);
    Trans.CurLanguage:= FTestLangFolder + 'TestLang2.ini';
    Assert.AreEqual('Settings', StripHotkey(Item.Caption), 'Back to English');
  FINALLY
    FreeAndNil(Trans);
    if FileExists(FTestLangFolder + 'TestLang2.ini')
    then TFile.Delete(FTestLangFolder + 'TestLang2.ini');     { Made by this test }
  END;
end;


{ The lines of a TComboBox live in its window, and a window needs a form at the top of its parents }
procedure TTestTranslator.TestTexts_ListInPanelWithoutParent_DoesNotRaise;
var
  Trans: TTranslator;
  Panel: TPanel;
  Combo: TComboBox;
begin
  Panel:= TPanel.Create(FTestForm);
  Combo:= TComboBox.Create(FTestForm);
  Combo.Parent:= Panel;
  Combo.Style := csDropDownList;
  FTestLabel.Caption:= 'Apply';
  writeTexts(FTestLangFolder + 'TestLang.ini', ['Apply=Anwenden']);

  Trans:= TTranslator.Create(AppDataCore);
  TRY
    Trans.CurLanguage:= FTestLangFolder + 'TestLang.ini';
    Assert.AreEqual('Anwenden', FTestLabel.Caption);
  FINALLY
    FreeAndNil(Trans);
  END;
end;


procedure TTestTranslator.TestTexts_KeysThatDifferOnlyInCase;
var
  Trans: TTranslator;
begin
  VAR TestFile:= FTestLangFolder + 'TestLang.ini';
  writeTexts(TestFile, ['Open=Offen', 'open=geoeffnet']);

  Trans:= TTranslator.Create(AppDataCore);
  TRY
    Trans.CurLanguage:= TestFile;
    Assert.AreEqual('Offen',     Trans.Text('Open'));
    Assert.AreEqual('geoeffnet', Trans.Text('open'));

    Trans.SaveTranslation(TestFile, TRUE);
    Assert.Contains(TFile.ReadAllText(TestFile), 'Open=Offen',     FALSE);
    Assert.Contains(TFile.ReadAllText(TestFile), 'open=geoeffnet', FALSE);
  FINALLY
    FreeAndNil(Trans);
  END;
end;


procedure TTestTranslator.TestSaveTranslation_ControlInsideFrame;
var
  Trans: TTranslator;
begin
  createFrameWithButton(FTestForm);
  VAR TestFile:= FTestLangFolder + 'TestLang.ini';

  Trans:= TTranslator.Create(AppDataCore);
  TRY
    Trans.SaveTranslation(TestFile, TRUE);

    VAR Ini:= TMemIniFile.Create(TestFile);
    TRY
      Assert.AreEqual('Original Caption', Ini.ReadString('TestForm', 'fraTest.btnInFrame.Caption', ''), 'A control inside a frame must be saved');
    FINALLY
      FreeAndNil(Ini);
    END;
  FINALLY
    FreeAndNil(Trans);
  END;
end;


{ SaveTranslation Tests }

procedure TTestTranslator.TestSaveTranslation_CreatesFile;
var
  Trans: TTranslator;
  TestFile: string;
begin
  Trans:= TTranslator.Create(AppDataCore);
  TRY
    TestFile:= FTestLangFolder + 'TestSave.ini';
    if FileExists(TestFile)
    then DeleteFile(TestFile);

    Trans.SaveTranslation(TestFile, TRUE);

    Assert.IsTrue(FileExists(TestFile), 'SaveTranslation should create file');

    // Cleanup
    DeleteFile(TestFile);
  FINALLY
    FreeAndNil(Trans);
  END;
end;


procedure TTestTranslator.TestSaveTranslation_OverwriteTrue;
var
  Trans: TTranslator;
  TestFile: string;
begin
  Trans:= TTranslator.Create(AppDataCore);
  TRY
    TestFile:= FTestLangFolder + 'TestOverwrite.ini';

    // Create initial file with some content
    CreateTestLanguageFile('TestOverwrite.ini', 'Initial Value');

    Trans.Authors:= 'NewAuthor';
    Trans.SaveTranslation(TestFile, TRUE);

    // File should be overwritten
    var Ini:= TMemIniFile.Create(TestFile);
    TRY
      Assert.AreEqual('NewAuthor', Ini.ReadString('Authors', 'Name', ''), 'File should be overwritten');
    FINALLY
      FreeAndNil(Ini);
    END;

    // Cleanup
    DeleteFile(TestFile);
  FINALLY
    FreeAndNil(Trans);
  END;
end;


{ Nobody can make the section [Texts] again from the forms: it is written by hand }
procedure TTestTranslator.TestSaveTranslation_OverwriteTrue_KeepsTexts;
var
  Trans: TTranslator;
  Lines: TStringList;
begin
  VAR TestFile:= FTestLangFolder + 'TestLang.ini';
  TFile.WriteAllText(TestFile,
    '[TestForm]'+                  sLineBreak+
    'lblTest.Hint=Old Hint'+       sLineBreak+
    '[OldForm]'+                   sLineBreak+
    'lblOld.Hint=Old'+             sLineBreak+
    '[Texts]'+                     sLineBreak+
    'Apply=Anwenden'+              sLineBreak+
    'Size~=Gr'#$00F6#$00DF'e = '#$0416, TEncoding.UTF8);

  Trans:= TTranslator.Create(AppDataCore);
  Lines:= TStringList.Create;
  TRY
    Trans.SaveTranslation(TestFile, TRUE);

    VAR Ini:= TMemIniFile.Create(TestFile);
    TRY
      Ini.ReadSectionValues('Texts', Lines);
      Assert.AreEqual(2, Lines.Count, 'Lines in the section [Texts]');
      Assert.AreEqual('Apply=Anwenden', Lines[0]);
      Assert.AreEqual('Size~=Gr'#$00F6#$00DF'e = '#$0416, Lines[1]);
      Assert.AreEqual('Original Hint', Ini.ReadString('TestForm', 'lblTest.Hint', ''), 'The sections of the forms are still made new');
      Assert.IsFalse(Ini.SectionExists('OldForm'), 'The section of a form that is gone is still removed');
    FINALLY
      FreeAndNil(Ini);
    END;
  FINALLY
    FreeAndNil(Lines);
    FreeAndNil(Trans);
  END;
end;


procedure TTestTranslator.TestSaveTranslation_CreatesLangFolder;
var
  Trans: TTranslator;
  LangFolder, TestFile: string;
begin
  Trans:= TTranslator.Create(AppDataCore);
  TRY
    LangFolder:= Trans.GetLangFolder;
    TestFile:= LangFolder + 'TestSave.ini';

    // Ensure Lang folder doesn't exist (to test that SaveTranslation creates it)
    if FileExists(TestFile)
    then DeleteFile(TestFile);
    if DirectoryExists(LangFolder)
    then RemoveDir(LangFolder);

    // SaveTranslation should create the Lang folder
    Trans.SaveTranslation(TestFile, TRUE);

    Assert.IsTrue(DirectoryExists(LangFolder), 'SaveTranslation should create Lang folder');
    Assert.IsTrue(FileExists(TestFile), 'SaveTranslation should create the INI file');

    // Cleanup
    DeleteFile(TestFile);
  FINALLY
    FreeAndNil(Trans);
  END;
end;


{ Overwrite = FALSE adds the missing texts to the file. The work of the translator must survive. }
procedure TTestTranslator.TestSaveTranslation_OverwriteFalse_KeepsTranslations;
var
  Trans: TTranslator;
  Button: TButton;
  Edit: TLabeledEdit;
begin
  Button:= TButton.Create(FTestForm);          { A control that is newer than the language file }
  Button.Parent := FTestForm;
  Button.Name   := 'btnNew';
  Button.Caption:= 'New Caption';

  Edit:= TLabeledEdit.Create(FTestForm);       { A control whose line in the file has no text }
  Edit.Parent:= FTestForm;
  Edit.Name  := 'edtEmpty';
  Edit.Hint  := 'Edit Hint';

  VAR TestFile:= FTestLangFolder + 'TestLang.ini';
  TFile.WriteAllText(TestFile,
    '[Authors]'+                    sLineBreak+
    'Name=Old Author'+              sLineBreak+
    '[TestForm]'+                   sLineBreak+
    'lblTest.Hint=Translated Hint'+ sLineBreak+
    'edtEmpty.Hint='+               sLineBreak+
    '[Texts]'+                      sLineBreak+
    'Apply=Anwenden', TEncoding.UTF8);

  Trans:= TTranslator.Create(AppDataCore);
  TRY
    Trans.Authors:= '';
    Trans.SaveTranslation(TestFile, FALSE);

    VAR Ini:= TMemIniFile.Create(TestFile);
    TRY
      Assert.AreEqual('Translated Hint', Ini.ReadString('TestForm', 'lblTest.Hint', ''),   'An existing translation must not be replaced by the text of the form');
      Assert.AreEqual('New Caption',     Ini.ReadString('TestForm', 'btnNew.Caption', ''), 'A missing text must be added');
      Assert.AreEqual('Edit Hint',       Ini.ReadString('TestForm', 'edtEmpty.Hint', ''),  'A line without a text must be filled');
      Assert.AreEqual('Old Author',      Ini.ReadString('Authors', 'Name', ''),            'An empty Authors must not remove the author of the existing translation');
      Assert.AreEqual('Anwenden',        Ini.ReadString('Texts', 'Apply', ''),             'The section [Texts] must stay');
    FINALLY
      FreeAndNil(Ini);
    END;

    { A second translator adds his name }
    Trans.Authors:= 'Old Author, New Author';
    Trans.SaveTranslation(TestFile, FALSE);
    Ini:= TMemIniFile.Create(TestFile);
    TRY
      Assert.AreEqual('Old Author, New Author', Ini.ReadString('Authors', 'Name', ''),          'A name that was entered must be written');
      Assert.AreEqual('Translated Hint',        Ini.ReadString('TestForm', 'lblTest.Hint', ''), 'The translation must stay also in the second save');
    FINALLY
      FreeAndNil(Ini);
    END;

    { The next save with Overwrite = TRUE replaces everything again }
    Trans.SaveTranslation(TestFile, TRUE);
    Ini:= TMemIniFile.Create(TestFile);
    TRY
      Assert.AreEqual('Original Hint', Ini.ReadString('TestForm', 'lblTest.Hint', ''), 'Overwrite = TRUE writes the text of the form');
    FINALLY
      FreeAndNil(Ini);
    END;
  FINALLY
    FreeAndNil(Trans);
  END;
end;


{ Writes a language file with the given encoding and no BOM }
procedure writeWithoutBom(CONST FileName, LabelHint: string; Encoding: TEncoding);
begin
  TFile.WriteAllBytes(FileName, Encoding.GetBytes(
    '[Authors]'+                sLineBreak+
    'Name=TestAuthor'+          sLineBreak+
    '[TestForm]'+               sLineBreak+
    'lblTest.Hint='+ LabelHint+ sLineBreak+
    '[Texts]'+                  sLineBreak+
    'Settings='+ LabelHint));
end;


{ An old ANSI file gets new lines. The file must not hold two encodings: the old lines are converted too. }
procedure TTestTranslator.TestSaveTranslation_OverwriteFalse_AnsiFileBecomesUtf8;
CONST
  AnsiHint = 'Espa'#$00F1'ol';        { n with tilde }
  NewText  = #$0416#$4F60;            { A Cyrillic and a Chinese letter: no ANSI code page of Windows has both }
var
  Trans: TTranslator;
  Button: TButton;
  Bytes: TBytes;
  FileText: string;
begin
  Assert.AreEqual(AnsiHint, TEncoding.ANSI.GetString(TEncoding.ANSI.GetBytes(AnsiHint)), 'Precondition: the ANSI code page of this PC has the letter');
  VAR TestFile:= FTestLangFolder + 'TestLang.ini';
  writeWithoutBom(TestFile, AnsiHint, TEncoding.ANSI);

  Button:= TButton.Create(FTestForm);
  Button.Parent := FTestForm;
  Button.Name   := 'btnNew';
  Button.Caption:= NewText;

  Trans:= TTranslator.Create(AppDataCore);
  TRY
    Trans.SaveTranslation(TestFile, FALSE);
  FINALLY
    FreeAndNil(Trans);
  END;

  Bytes:= TFile.ReadAllBytes(TestFile);
  Assert.IsTrue((Length(Bytes) > 3) AND (Bytes[0] = $EF) AND (Bytes[1] = $BB) AND (Bytes[2] = $BF), 'The file must start with the BOM of UTF-8');
  FileText:= TEncoding.UTF8.GetString(Bytes, 3, Length(Bytes) - 3);      { Raises when one line is still ANSI }
  Assert.IsTrue(Pos('lblTest.Hint='  + AnsiHint, FileText) > 0, 'The old translation must be converted to UTF-8');
  Assert.IsTrue(Pos('btnNew.Caption='+ NewText,  FileText) > 0, 'The new text must be in the file');
end;


procedure TTestTranslator.TestLoadTranslation_Utf8WithoutBom;
CONST
  Hint = 'Gr'#$00F6#$00DF'e '#$0416#$4F60;      { Letters of two, two, two and three bytes in UTF-8 }
var
  Trans: TTranslator;
begin
  writeWithoutBom(FTestLangFolder + 'TestLang.ini', Hint, TEncoding.UTF8);

  Trans:= TTranslator.Create(AppDataCore);
  TRY
    Trans.CurLanguage:= FTestLangFolder + 'TestLang.ini';     { Loads all live forms }
    Assert.AreEqual(Hint, FTestLabel.Hint, 'LoadTranslation for all forms');
    Assert.AreEqual(Hint, Trans.Text('Settings'), 'The section [Texts]');

    FTestLabel.Hint:= 'Original Hint';
    Trans.LoadTranslation(FTestForm);
    Assert.AreEqual(Hint, FTestLabel.Hint, 'LoadTranslation for one form');
  FINALLY
    FreeAndNil(Trans);
  END;
end;


procedure TTestTranslator.TestLoadTranslation_AnsiFile;
CONST
  Hint = 'Espa'#$00F1'ol';
var
  Trans: TTranslator;
begin
  Assert.AreEqual(Hint, TEncoding.ANSI.GetString(TEncoding.ANSI.GetBytes(Hint)), 'Precondition: the ANSI code page of this PC has the letter');
  writeWithoutBom(FTestLangFolder + 'TestLang.ini', Hint, TEncoding.ANSI);

  Trans:= TTranslator.Create(AppDataCore);
  TRY
    Trans.CurLanguage:= FTestLangFolder + 'TestLang.ini';
    Assert.AreEqual(Hint, FTestLabel.Hint, 'LoadTranslation for all forms');

    FTestLabel.Hint:= 'Original Hint';
    Trans.LoadTranslation(FTestForm);
    Assert.AreEqual(Hint, FTestLabel.Hint, 'LoadTranslation for one form');
  FINALLY
    FreeAndNil(Trans);
  END;
end;


{ The same with the BOM of the encoding at the start }
procedure writeWithBom(CONST FileName, LabelHint: string; Encoding: TEncoding);
begin
  writeWithoutBom(FileName, LabelHint, Encoding);
  TFile.WriteAllBytes(FileName, Encoding.GetPreamble + TFile.ReadAllBytes(FileName));
end;


{ The files that must load as TMemIniFile loads them by itself }
procedure TTestTranslator.TestLoadTranslation_OtherEncodings;
CONST
  Ascii = 'Settings page';
  Hint  = 'Gr'#$00F6#$00DF'e '#$0416#$4F60;
var
  Trans: TTranslator;
  TestFile: string;
begin
  TestFile:= FTestLangFolder + 'TestLang.ini';
  Trans:= TTranslator.Create(AppDataCore);
  TRY
    writeWithoutBom(TestFile, Ascii, TEncoding.ASCII);
    Trans.CurLanguage:= TestFile;
    Assert.AreEqual(Ascii, FTestLabel.Hint, 'Plain ASCII');

    writeWithBom(TestFile, Hint, TEncoding.UTF8);
    Trans.CurLanguage:= TestFile;
    Assert.AreEqual(Hint, FTestLabel.Hint, 'UTF-8 with a BOM');

    FTestLabel.Hint:= 'Original Hint';
    writeWithBom(TestFile, Hint, TEncoding.Unicode);
    Trans.CurLanguage:= TestFile;
    Assert.AreEqual(Hint, FTestLabel.Hint, 'UTF-16, low byte first');

    FTestLabel.Hint:= 'Original Hint';
    writeWithBom(TestFile, Hint, TEncoding.BigEndianUnicode);
    Trans.CurLanguage:= TestFile;
    Assert.AreEqual(Hint, FTestLabel.Hint, 'UTF-16, high byte first');

    FTestLabel.Hint:= 'Original Hint';
    TFile.WriteAllBytes(TestFile, NIL);
    Trans.CurLanguage:= TestFile;
    Assert.AreEqual('Original Hint', FTestLabel.Hint, 'An empty file changes nothing');

    TFile.WriteAllBytes(TestFile, TEncoding.UTF8.GetPreamble);
    Trans.CurLanguage:= TestFile;
    Assert.AreEqual('Original Hint', FTestLabel.Hint, 'A file with only a BOM changes nothing');
  FINALLY
    FreeAndNil(Trans);
  END;
end;


{ The file that comes out has one encoding: UTF-8 with a BOM }
procedure TTestTranslator.TestSaveTranslation_OverwriteFalse_Utf16AndEmptyFile;
CONST
  Hint = 'Gr'#$00F6#$00DF'e '#$0416#$4F60;
var
  Trans: TTranslator;
  TestFile, FileText: string;

  function readUtf8: string;
  var Bytes: TBytes;
  begin
    Bytes:= TFile.ReadAllBytes(TestFile);
    Assert.IsTrue((Length(Bytes) > 3) AND (Bytes[0] = $EF) AND (Bytes[1] = $BB) AND (Bytes[2] = $BF), 'The file must start with the BOM of UTF-8');
    Result:= TEncoding.UTF8.GetString(Bytes, 3, Length(Bytes) - 3);
  end;

begin
  TestFile:= FTestLangFolder + 'TestLang.ini';
  Trans:= TTranslator.Create(AppDataCore);
  TRY
    writeWithBom(TestFile, Hint, TEncoding.Unicode);
    Trans.SaveTranslation(TestFile, FALSE);
    FileText:= readUtf8;
    Assert.IsTrue(Pos('lblTest.Hint='+ Hint, FileText) > 0, 'The translation of the UTF-16 file must stay: '+ FileText);

    TFile.WriteAllBytes(TestFile, NIL);
    Trans.SaveTranslation(TestFile, FALSE);
    FileText:= readUtf8;
    Assert.IsTrue(Pos('lblTest.Hint=Original Hint', FileText) > 0, 'An empty file gets the text of the form: '+ FileText);
  FINALLY
    FreeAndNil(Trans);
  END;
end;


{ LoadDefaultTranslation Tests }

procedure TTestTranslator.TestLoadDefaultTranslation;
var
  Trans: TTranslator;
begin
  Trans:= TTranslator.Create(AppDataCore);
  TRY
    CreateTestLanguageFile('English.ini', 'English Hint');

    Trans.LoadDefaultTranslation;

    Assert.Contains(Trans.CurLanguage, 'English.ini', 'LoadDefaultTranslation should set CurLanguage to English.ini');
    Assert.Contains(Trans.CurLanguage, 'Lang', 'LoadDefaultTranslation should include Lang folder in path');
  FINALLY
    FreeAndNil(Trans);
  END;
end;


{ LoadLastTranslation Tests
  TAppData.Create calls LoadLastTranslation before AppData.Run, where no handler catches an exception.
  The language file is locked with fmShareExclusive, so TMemIniFile.Create raises EFOpenError on it.
  A translator reads the last language from the application INI in its constructor, and writes it in its destructor:
  the first translator below writes it, the second one starts on it, as a program does on its next start.
  Saved is created first and freed last, so its destructor writes back the Last_Language that was there before the test. }

procedure TTestTranslator.TestLoadLastTranslation_LockedFile_FallsBackToDefault;
VAR
  Saved, First, Trans: TTranslator;
  LangFolder, LockedPath, EnglishPath: string;
  Lock: TFileStream;
  LogStart: Integer;
  OwnFolder: Boolean;
begin
  Saved:= TTranslator.Create(AppDataCore);
  TRY
    LangFolder := Saved.GetLangFolder;
    LockedPath := LangFolder + 'T156Locked.ini';
    EnglishPath:= LangFolder + Saved.DefaultLang;
    OwnFolder:= prepareLangFolder(LangFolder, [LockedPath, EnglishPath]);
    createLangFileAt(LockedPath,  'Locked Hint');
    createLangFileAt(EnglishPath, 'English Hint');
    TRY
      First:= TTranslator.Create(AppDataCore);
      TRY
        First.CurLanguage:= LockedPath;
        Assert.AreEqual('Locked Hint', FTestLabel.Hint, 'Precondition: the language that will be locked was applied');
      FINALLY
        FreeAndNil(First);
      END;

      Lock:= TFileStream.Create(LockedPath, fmOpenRead OR fmShareExclusive);
      TRY
        Trans:= TTranslator.Create(AppDataCore);
        TRY
          Assert.AreEqual('T156Locked.ini', Trans.CurLanguageName, 'Precondition: the translator starts on the locked file');
          LogStart:= AppDataCore.RamLog.Lines.Count;

          Assert.WillNotRaise(
            procedure
            begin
              Trans.LoadLastTranslation;
            end, NIL, 'LoadLastTranslation must not raise on a language file that cannot be read');   { NIL, not Exception: WillNotRaise fails only on that exact class, so Exception would let EFOpenError pass }

          Assert.AreEqual(Saved.DefaultLang, Trans.CurLanguageName, 'The translator must fall back to the default language');
          Assert.AreEqual('English Hint', FTestLabel.Hint, 'The default language must be applied to the live forms');
          Assert.IsTrue(warningLogged(LogStart, 'T156Locked.ini'), 'A warning naming the unreadable file must be logged');
        FINALLY
          FreeAndNil(Trans);
        END;
      FINALLY
        FreeAndNil(Lock);
      END;
    FINALLY
      deleteLangFile(LangFolder, LockedPath);
      deleteLangFile(LangFolder, EnglishPath);
      if OwnFolder
      then RemoveDir(LangFolder);
    END;
  FINALLY
    FreeAndNil(Saved);
  END;
end;


{ The default file itself cannot be read. Last_Language is English.ini on most installations, so this is the common case.
  Then the forms keep their design-time text, and TAppData.CreateForm, which calls LoadTranslation(Form) before AppData.Run, must not raise either. }
procedure TTestTranslator.TestLoadLastTranslation_LockedDefault_KeepsDesignText;
VAR
  Saved, First, Trans: TTranslator;
  LangFolder, EnglishPath: string;
  Lock: TFileStream;
  LogStart: Integer;
  OwnFolder: Boolean;
begin
  Saved:= TTranslator.Create(AppDataCore);
  TRY
    LangFolder := Saved.GetLangFolder;
    EnglishPath:= LangFolder + Saved.DefaultLang;
    OwnFolder:= prepareLangFolder(LangFolder, [EnglishPath]);
    createLangFileAt(EnglishPath, 'English Hint');
    TRY
      First:= TTranslator.Create(AppDataCore);
      TRY
        First.CurLanguage:= EnglishPath;
      FINALLY
        FreeAndNil(First);
      END;
      FTestLabel.Hint:= 'Original Hint';   { Undo what First applied: this test checks that nothing is applied }

      Lock:= TFileStream.Create(EnglishPath, fmOpenRead OR fmShareExclusive);
      TRY
        Trans:= TTranslator.Create(AppDataCore);
        TRY
          Assert.AreEqual(Saved.DefaultLang, Trans.CurLanguageName, 'Precondition: the translator starts on the locked default file');
          LogStart:= AppDataCore.RamLog.Lines.Count;

          Assert.WillNotRaise(
            procedure
            begin
              Trans.LoadLastTranslation;
            end, NIL, 'LoadLastTranslation must not raise when the default language file cannot be read');

          Assert.WillNotRaise(
            procedure
            begin
              Trans.LoadTranslation(FTestForm);
            end, NIL, 'LoadTranslation(Form) must not raise when the language file cannot be read');

          Assert.AreEqual(Saved.DefaultLang, Trans.CurLanguageName, 'The language must stay the default one');
          Assert.AreEqual('Original Hint', FTestLabel.Hint, 'The form must keep its design-time text');
          Assert.IsTrue(warningLogged(LogStart, Saved.DefaultLang), 'A warning naming the unreadable file must be logged');
        FINALLY
          FreeAndNil(Trans);
        END;
      FINALLY
        FreeAndNil(Lock);
      END;
    FINALLY
      deleteLangFile(LangFolder, EnglishPath);
      if OwnFolder
      then RemoveDir(LangFolder);
    END;
  FINALLY
    FreeAndNil(Saved);
  END;
end;


{ Simulates one start of a program whose last language file is locked, then returns the language the NEXT start reads from the application INI.
  A first translator saves T156Locked.ini as Last_Language. A second one starts on it while it is locked, falls back to English, and is freed: its destructor writes Last_Language.
  UserChoice <> '': the user picks that language (a file name in the language folder) after the fallback, before shutdown. }
function TTestTranslator.nextStartAfterLockedStart(const UserChoice: string): string;
VAR
  Saved, First, Trans, Next: TTranslator;
  LangFolder, LockedPath, EnglishPath: string;
  Lock: TFileStream;
  OwnFolder: Boolean;
begin
  Saved:= TTranslator.Create(AppDataCore);
  TRY
    LangFolder := Saved.GetLangFolder;
    LockedPath := LangFolder + 'T156Locked.ini';
    EnglishPath:= LangFolder + Saved.DefaultLang;
    OwnFolder:= prepareLangFolder(LangFolder, [LockedPath, EnglishPath]);
    createLangFileAt(LockedPath,  'Locked Hint');
    createLangFileAt(EnglishPath, 'English Hint');
    TRY
      First:= TTranslator.Create(AppDataCore);
      TRY
        First.CurLanguage:= LockedPath;
      FINALLY
        FreeAndNil(First);
      END;

      Lock:= TFileStream.Create(LockedPath, fmOpenRead OR fmShareExclusive);
      TRY
        Trans:= TTranslator.Create(AppDataCore);
        TRY
          Trans.LoadLastTranslation;
          Assert.AreEqual(Saved.DefaultLang, Trans.CurLanguageName, 'Precondition: this start fell back to the default language');
          if UserChoice <> ''
          then Trans.CurLanguage:= LangFolder + UserChoice;
        FINALLY
          FreeAndNil(Trans);
        END;
      FINALLY
        FreeAndNil(Lock);
      END;

      Next:= TTranslator.Create(AppDataCore);
      TRY
        Result:= Next.CurLanguageName;
      FINALLY
        FreeAndNil(Next);
      END;
    FINALLY
      deleteLangFile(LangFolder, LockedPath);
      deleteLangFile(LangFolder, EnglishPath);
      if OwnFolder
      then RemoveDir(LangFolder);
    END;
  FINALLY
    FreeAndNil(Saved);
  END;
end;


{ A file that could not be read for one start (an antivirus scan locked it) must not cost the user the language they chose }
procedure TTestTranslator.TestLoadLastTranslation_LockedFile_KeepsChoiceForNextStart;
begin
  Assert.AreEqual('T156Locked.ini', nextStartAfterLockedStart(''), 'The next start must try the language the user chose, not the fallback');
end;


{ A language the user picks after the fallback is a new choice, and it is the one saved }
procedure TTestTranslator.TestLoadLastTranslation_LockedFile_NewChoiceIsSaved;
begin
  Assert.AreEqual('English.ini', nextStartAfterLockedStart('English.ini'), 'A language picked after the fallback must be saved');
end;


{ A damaged file: a UTF-8 BOM followed by bytes that are not valid UTF-8. TMemIniFile.Create detects the BOM and decodes with TEncoding.UTF8,
  which is created with MB_ERR_INVALID_CHARS (TUTF8Encoding.Create in System.SysUtils), so it raises instead of replacing the bytes.
  No English.ini exists here, so the fallback reads nothing and the forms keep their text. }
procedure TTestTranslator.TestLoadLastTranslation_InvalidUtf8_FallsBackToDefault;
CONST
  BadBytes: array[0..4] of Byte = ($EF, $BB, $BF, $FF, $FF);   { UTF-8 BOM, then two bytes that never occur in UTF-8 }
VAR
  Saved, First, Trans: TTranslator;
  LangFolder, BadPath, EnglishPath: string;
  LogStart: Integer;
  OwnFolder: Boolean;
begin
  Saved:= TTranslator.Create(AppDataCore);
  TRY
    LangFolder := Saved.GetLangFolder;
    BadPath    := LangFolder + 'T156BadUtf8.ini';
    EnglishPath:= LangFolder + Saved.DefaultLang;
    OwnFolder:= prepareLangFolder(LangFolder, [BadPath, EnglishPath]);
    createLangFileAt(BadPath, 'Valid Hint');
    TRY
      First:= TTranslator.Create(AppDataCore);
      TRY
        First.CurLanguage:= BadPath;     { The file is still valid here; the setter reads it }
      FINALLY
        FreeAndNil(First);
      END;

      VAR Stream:= TFileStream.Create(BadPath, fmCreate);
      TRY
        Stream.WriteBuffer(BadBytes, Length(BadBytes));
      FINALLY
        FreeAndNil(Stream);
      END;

      Trans:= TTranslator.Create(AppDataCore);
      TRY
        Assert.AreEqual('T156BadUtf8.ini', Trans.CurLanguageName, 'Precondition: the translator starts on the damaged file');
        LogStart:= AppDataCore.RamLog.Lines.Count;

        Assert.WillNotRaise(
          procedure
          begin
            Trans.LoadLastTranslation;
          end, NIL, 'LoadLastTranslation must not raise on a language file that is not valid UTF-8');

        Assert.AreEqual(Saved.DefaultLang, Trans.CurLanguageName, 'The translator must fall back to the default language');
        Assert.IsTrue(warningLogged(LogStart, 'EEncodingError'), 'The warning must name the exception class EEncodingError');
      FINALLY
        FreeAndNil(Trans);
      END;
    FINALLY
      deleteLangFile(LangFolder, BadPath);
      deleteLangFile(LangFolder, EnglishPath);
      if OwnFolder
      then RemoveDir(LangFolder);
    END;
  FINALLY
    FreeAndNil(Saved);
  END;
end;


{ OnTranslationLoaded Event Tests }

procedure TTestTranslator.DoEventHandler(Sender: TObject);
begin
  FEventFired:= TRUE;
end;

procedure TTestTranslator.TestOnTranslationLoaded_EventFires;
var
  Trans: TTranslator;
begin
  FEventFired:= FALSE;

  Trans:= TTranslator.Create(AppDataCore);
  TRY
    CreateTestLanguageFile('TestLang.ini', 'Test Hint');
    Trans.CurLanguage:= FTestLangFolder + 'TestLang.ini';
    Trans.OnTranslationLoaded:= DoEventHandler;

    Trans.LoadTranslation(TRUE);

    Assert.IsTrue(FEventFired, 'OnTranslationLoaded event should fire after LoadTranslation');
  FINALLY
    FreeAndNil(Trans);
  END;
end;


{ ParseCtrlsWithAction Tests }

procedure TTestTranslator.TestParseCtrlsWithAction_DefaultFalse;
var
  Trans: TTranslator;
begin
  Trans:= TTranslator.Create(AppDataCore);
  TRY
    Assert.IsFalse(Trans.ParseCtrlsWithAction, 'ParseCtrlsWithAction should default to False');
  FINALLY
    FreeAndNil(Trans);
  END;
end;


initialization
  TDUnitX.RegisterTestFixture(TTestTranslator);

end.
