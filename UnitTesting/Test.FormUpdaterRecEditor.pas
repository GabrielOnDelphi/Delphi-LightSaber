unit Test.FormUpdaterRecEditor;

{=============================================================================================================
   Unit tests for FrameVCL\FormUpdaterRecEditor.pas - the editor of the online news file.

   Covers where the button Save writes after a load that failed.
   The other half of that fault, the button Load followed by Cancel, needs the file dialog on screen, so it has no test.

   All files live in a folder of the run (Test.RunFolder), deleted in TearDown.
   TfrmRecEditor.CreateFormModal is not called: it shows the window.
=============================================================================================================}

INTERFACE

USES
  DUnitX.TestFramework,
  FormUpdaterRecEditor;

TYPE
  { Opens the protected routine that loads without a file dialog }
  TRecEditorProbe = class(TfrmRecEditor)
  public
    procedure Load(CONST FileName: string);
    function  SaveTarget: string;
  end;

  [TestFixture]
  TTestFormUpdaterRecEditor = class
  private
    FFolder: string;
    FForm: TRecEditorProbe;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    [Test]
    procedure Test_FailedLoad_SaveStaysOnTheLoadedFile;
  end;


IMPLEMENTATION

USES
  System.SysUtils,
  LightCore.TextFile,
  LightVcl.Visual.AppData,
  ciUpdaterRec,
  Test.RunFolder;

CONST
  RunPrefix   = 'TestFormUpdaterRecEditor';
  ForeignText = '[Settings]' + #13#10 + 'Color=Red' + #13#10;


procedure TRecEditorProbe.Load(CONST FileName: string);
begin
  LoadFromFile(FileName);
end;


function TRecEditorProbe.SaveTarget: string;
begin
  Result:= FName;
end;


procedure TTestFormUpdaterRecEditor.Setup;
begin
  FFolder:= NewRunFolder(RunPrefix);
end;


procedure TTestFormUpdaterRecEditor.TearDown;
begin
  FreeAndNil(FForm);
  DeleteRunFolder(FFolder, RunPrefix);
end;


{ The editor shows file A, the user picks an INI file that is not a news file, the editor says so and still shows A.
  Save must write into A, never into the foreign file. }
procedure TTestFormUpdaterRecEditor.Test_FailedLoad_SaveStaysOnTheLoadedFile;
VAR
  News: RNews;
  NewsFile, ForeignFile: string;
begin
  NewsFile   := FFolder + 'News.ini';
  ForeignFile:= FFolder + 'Foreign.ini';

  News.Clear;
  News.NewsID      := 5;
  News.NewsHeadline:= 'Old headline';
  News.SaveTo(NewsFile);
  StringToFile(ForeignFile, ForeignText);

  AppData.CreateFormHidden(TRecEditorProbe, FForm);
  FForm.Load(NewsFile);
  Assert.AreEqual('Old headline', FForm.edtHeadline.Text, 'Precondition: the news file must be loaded');

  FForm.Load(ForeignFile);
  Assert.AreEqual(NewsFile, FForm.SaveTarget, 'A failed load must not change the file that Save writes');   { Before the Save below, so a red run writes nothing outside this folder }

  FForm.edtHeadline.Text:= 'New headline';
  FForm.btnSaveClick(NIL);

  Assert.AreEqual(ForeignText, StringFromFile(ForeignFile), 'The foreign file must stay as it was');
  Assert.IsTrue(News.LoadFrom(NewsFile), 'The news file must still be valid');
  Assert.AreEqual('New headline', News.NewsHeadline, 'The change must be saved in the news file');
end;


INITIALIZATION
  TDUnitX.RegisterTestFixture(TTestFormUpdaterRecEditor);

end.
