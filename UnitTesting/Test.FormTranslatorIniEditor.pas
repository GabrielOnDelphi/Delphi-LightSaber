unit Test.FormTranslatorIniEditor;

{=============================================================================================================
   Unit tests for FrameVCL\AutoTranslator\FormTranslatorIniEditor.pas - the text editor for one language file.

   Covers the two ways a user could lose translation work:
     - closing the window with unsaved text
     - saving an old text over a file that was written after the window read it

   Nobody is at the keyboard (TAppData.Unattended is TRUE), so each question of the form gets no answer.
   The form must then keep the text and must not write.

   The windows are created but never shown. ShowEditor is not called: it shows the window.
   All files live in a folder of the run (Test.RunFolder), deleted in TearDown.
=============================================================================================================}

INTERFACE

USES
  DUnitX.TestFramework,
  FormTranslatorIniEditor;

TYPE
  [TestFixture]
  TTestFormTranslatorIniEditor = class
  private
    FFolder  : string;
    FLangFile: string;
    FFormA   : TfrmTranslatorIniEditor;
    FFormB   : TfrmTranslatorIniEditor;
    function  openEditor: TfrmTranslatorIniEditor;
    procedure typeText(Form: TfrmTranslatorIniEditor; CONST Text: string);
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { Closing the window }
    [Test]
    procedure Test_Close_UnsavedText_StaysOpen;

    [Test]
    procedure Test_Close_NothingChanged_Closes;

    [Test]
    procedure Test_Close_AfterSave_Closes;

    [Test]
    procedure Test_WindowsShutdown_UnsavedText_IsNotBlocked;

    [Test]
    procedure Test_Freed_UnsavedText_IsKeptInACopy;

    [Test]
    procedure Test_Freed_SavedText_LeavesNoCopy;

    { Two windows on one file }
    [Test]
    procedure Test_Save_FileChangedMeanwhile_KeepsTheNewFile;

    [Test]
    procedure Test_Apply_FileChangedMeanwhile_KeepsFileAndLanguage;

    [Test]
    procedure Test_Save_Twice_WritesBothTimes;

    [Test]
    procedure Test_Save_FileDeletedMeanwhile_WritesItAgain;
  end;


IMPLEMENTATION

USES
  Winapi.Messages,
  System.SysUtils,
  LightCore.TextFile,
  LightVcl.Visual.AppData,
  Test.RunFolder;

CONST
  RunPrefix = 'TestFormTranslatorIniEditor';
  CopyExt    = '.unsaved';
  TextOnDisk = '[frmMain]' + #13#10 + 'btnOK.Caption=Gut' + #13#10;
  TextOfA    = '[frmMain]' + #13#10 + 'btnOK.Caption=Text of window A' + #13#10;
  TextOfB    = '[frmMain]' + #13#10 + 'btnOK.Caption=Text of window B' + #13#10;


procedure TTestFormTranslatorIniEditor.Setup;
begin
  Assert.IsTrue(TAppData.Unattended, 'Precondition: a question of the form must not stop the run');
  FFolder  := NewRunFolder(RunPrefix);
  FLangFile:= FFolder + 'German.ini';
  StringToFile(FLangFile, TextOnDisk, woOverwrite, wpOn);
end;


procedure TTestFormTranslatorIniEditor.TearDown;
begin
  FreeAndNil(FFormA);
  FreeAndNil(FFormB);
  DeleteRunFolder(FFolder, RunPrefix);
end;


{ The memo gets its window handle before the load, so Windows itself keeps the "modified" flag }
function TTestFormTranslatorIniEditor.openEditor: TfrmTranslatorIniEditor;
begin
  Result:= TfrmTranslatorIniEditor.Create(NIL);
  Result.mmoLangEditor.HandleNeeded;
  Result.LoadFile(FLangFile);
end;


{ Replaces the text as a user would. A text that a program puts in a memo clears the flag, typing sets it. }
procedure TTestFormTranslatorIniEditor.typeText(Form: TfrmTranslatorIniEditor; CONST Text: string);
begin
  Form.mmoLangEditor.Text:= Text;
  Form.mmoLangEditor.Modified:= TRUE;
end;




{-------------------------------------------------------------------------------------------------------------
   CLOSING THE WINDOW
-------------------------------------------------------------------------------------------------------------}

procedure TTestFormTranslatorIniEditor.Test_Close_UnsavedText_StaysOpen;
begin
  FFormA:= openEditor;
  typeText(FFormA, TextOfA);

  Assert.IsFalse(FFormA.CloseQuery, 'A window with unsaved text must not close without an answer of the user');
  Assert.AreEqual(TextOfA, FFormA.mmoLangEditor.Text, 'The unsaved text must stay in the window');
  Assert.AreEqual(TextOnDisk, StringFromFile(FLangFile), 'Without an answer nothing is written');
end;


procedure TTestFormTranslatorIniEditor.Test_Close_NothingChanged_Closes;
begin
  FFormA:= openEditor;

  Assert.AreEqual(TextOnDisk, FFormA.mmoLangEditor.Text, 'Precondition: the file is loaded');
  Assert.IsTrue(FFormA.CloseQuery, 'Nothing was typed, so the window closes without a question');
end;


procedure TTestFormTranslatorIniEditor.Test_Close_AfterSave_Closes;
begin
  FFormA:= openEditor;
  typeText(FFormA, TextOfA);
  FFormA.btnSaveEditorClick(NIL);

  Assert.AreEqual(TextOfA, StringFromFile(FLangFile), 'Save must write the text');
  Assert.IsTrue(FFormA.CloseQuery, 'The text is saved, so the window closes without a question');
end;


{ Windows sends WM_QUERYENDSESSION before a log-off and before a shutdown. The answer 0 would stop it. }
procedure TTestFormTranslatorIniEditor.Test_WindowsShutdown_UnsavedText_IsNotBlocked;
begin
  FFormA:= openEditor;
  typeText(FFormA, TextOfA);

  Assert.AreEqual(1, Integer(FFormA.Perform(WM_QUERYENDSESSION, 0, 0)), 'Unsaved text must not hold up the shutdown of Windows');
end;


{ When the program ends, the VCL frees the window without asking CloseQuery }
procedure TTestFormTranslatorIniEditor.Test_Freed_UnsavedText_IsKeptInACopy;
begin
  FFormA:= openEditor;
  typeText(FFormA, TextOfA);
  FreeAndNil(FFormA);

  Assert.IsTrue(FileExists(FLangFile + CopyExt), 'The unsaved text must be kept in a copy');
  Assert.AreEqual(TextOfA, StringFromFile(FLangFile + CopyExt), 'The text of the copy');
  Assert.AreEqual(TextOnDisk, StringFromFile(FLangFile), 'The language file itself must not change');
end;


procedure TTestFormTranslatorIniEditor.Test_Freed_SavedText_LeavesNoCopy;
begin
  FFormA:= openEditor;
  typeText(FFormA, TextOfA);
  FFormA.btnSaveEditorClick(NIL);
  FreeAndNil(FFormA);

  Assert.AreEqual(TextOfA, StringFromFile(FLangFile), 'Precondition: the text is saved');
  Assert.IsFalse(FileExists(FLangFile + CopyExt), 'Saved text needs no copy');
end;




{-------------------------------------------------------------------------------------------------------------
   TWO WINDOWS ON ONE FILE
-------------------------------------------------------------------------------------------------------------}

procedure TTestFormTranslatorIniEditor.Test_Save_FileChangedMeanwhile_KeepsTheNewFile;
begin
  FFormA:= openEditor;
  FFormB:= openEditor;
  typeText(FFormB, TextOfB);
  FFormB.btnSaveEditorClick(NIL);
  Assert.AreEqual(TextOfB, StringFromFile(FLangFile), 'Precondition: window B wrote the file');

  typeText(FFormA, TextOfA);
  FFormA.btnSaveEditorClick(NIL);

  Assert.AreEqual(TextOfB, StringFromFile(FLangFile), 'Window A must not write its text over the newer file');
  Assert.AreEqual(TextOfA, FFormA.mmoLangEditor.Text, 'The text of window A must stay in the window');
  Assert.IsTrue(FFormA.mmoLangEditor.Modified, 'The text of window A is still not saved');
end;


{ Apply saves first and then makes the file the language of the program. When it does not save, the language must not change. }
procedure TTestFormTranslatorIniEditor.Test_Apply_FileChangedMeanwhile_KeepsFileAndLanguage;
VAR
  OldLanguage, OldAuthors, NewLanguage: string;
begin
  Assert.IsNotNull(AppData.Translator, 'Precondition: the program has a translator');
  FFormA:= openEditor;
  StringToFile(FLangFile, TextOfB, woOverwrite, wpOn);
  typeText(FFormA, TextOfA);

  OldLanguage:= AppData.Translator.CurLanguage;
  OldAuthors := AppData.Translator.Authors;
  TRY
    FFormA.btnApplyEditsClick(NIL);
    NewLanguage:= AppData.Translator.CurLanguage;
  FINALLY
    if AppData.Translator.CurLanguage <> OldLanguage
    then AppData.Translator.CurLanguage:= OldLanguage;
    AppData.Translator.Authors:= OldAuthors;
  END;

  Assert.AreEqual(TextOfB, StringFromFile(FLangFile), 'Apply must not write over the newer file');
  Assert.AreEqual(OldLanguage, NewLanguage, 'The language must stay when the file was not saved');
end;


{ The window's own save must not look like a change made by somebody else }
procedure TTestFormTranslatorIniEditor.Test_Save_Twice_WritesBothTimes;
begin
  FFormA:= openEditor;
  typeText(FFormA, TextOfA);
  FFormA.btnSaveEditorClick(NIL);
  Assert.AreEqual(TextOfA, StringFromFile(FLangFile), 'First save');

  typeText(FFormA, TextOfB);
  FFormA.btnSaveEditorClick(NIL);
  Assert.AreEqual(TextOfB, StringFromFile(FLangFile), 'Second save');
end;


procedure TTestFormTranslatorIniEditor.Test_Save_FileDeletedMeanwhile_WritesItAgain;
begin
  FFormA:= openEditor;
  DeleteFileInFolder(FLangFile, FFolder);
  Assert.IsFalse(FileExists(FLangFile), 'Precondition: the file is gone');

  typeText(FFormA, TextOfA);
  FFormA.btnSaveEditorClick(NIL);

  Assert.IsTrue(FileExists(FLangFile), 'There is nothing to overwrite, so the text is saved');
  Assert.AreEqual(TextOfA, StringFromFile(FLangFile), 'The saved text');
end;


INITIALIZATION
  TDUnitX.RegisterTestFixture(TTestFormTranslatorIniEditor);

end.
