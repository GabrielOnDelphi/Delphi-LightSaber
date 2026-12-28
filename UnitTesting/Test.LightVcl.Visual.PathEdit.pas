unit Test.LightVcl.Visual.PathEdit;

{=============================================================================================================
   Unit tests for LightVcl.Visual.PathEdit.pas
   Tests the TlightPathEdit component - a file/folder path editor with browse functionality.

   Includes TestInsight support: define TESTINSIGHT in project options.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  Vcl.Controls,
  Vcl.Graphics,
  Vcl.ExtCtrls,
  Vcl.Forms,
  LightVcl.Visual.PathEdit;

const
  GreekApply = #$0395#$03C6#$03B1#$03C1#$03BC#$03BF#$03B3#$03AE;    { 'Apply' in Greek.ini of BioniX }

type
  [TestFixture]
  TTesTlightPathEdit = class
  private
    FForm: TForm;
    FRunFolder: string;     { With the trailing backslash }
    FTestFolder: string;    { The same folder without it: the tests compare paths against this shape }
    FTestFile: string;
    function ChildControl(Owner: TComponent; CONST aName: string): TControl;
    function EditBox(PathEdit: TlightPathEdit): TButtonedEdit;
    procedure DirectoryChange(Sender: TObject);
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { Constructor Tests }
    [Test]
    procedure TestCreate_DefaultInputType;

    [Test]
    procedure TestCreate_DefaultShowCreateBtn;

    [Test]
    procedure TestCreate_DefaultShowOpenSrc;

    [Test]
    procedure TestCreate_DefaultShowApplyBtn;

    [Test]
    procedure TestCreate_DefaultDimensions;

    [Test]
    procedure TestHiDpi_EditMarginsScaleAt144;

    [Test]
    [TestCase('German100', 'Anwenden,96')]
    [TestCase('German150', 'Anwenden,144')]
    [TestCase('Greek100' , GreekApply + ',96')]
    procedure TestButtons_GrowWithTheTranslation(CONST Translation: string; PPI: Integer);

    [Test]
    procedure TestDefaultHeight_TextIsNotCut;

    { Path Property Tests - Folder Mode }
    [Test]
    procedure TestPath_SetValidFolder;

    [Test]
    procedure TestPath_SetInvalidFolder;

    [Test]
    procedure TestPath_EmptyString;

    [Test]
    procedure TestPath_TrailsFolder;

    { Path Property Tests - File Mode }
    [Test]
    procedure TestPath_FileMode_SetValidFile;

    [Test]
    procedure TestPath_FileMode_SetInvalidFile;

    { PathHasValidChars Tests }
    [Test]
    procedure TestPathHasValidChars_EmptyPath;

    [Test]
    procedure TestPathHasValidChars_ValidPath;

    [Test]
    procedure TestPathHasValidChars_TooLongPath;

    { PathIsValid Tests }
    [Test]
    procedure TestPathIsValid_ExistingFolder;

    [Test]
    procedure TestPathIsValid_NonExistingFolder;

    [Test]
    procedure TestPathIsValid_EmptyPath;

    { InputType Tests }
    [Test]
    procedure TestInputType_SwitchToFile;

    [Test]
    procedure TestInputType_SwitchToFolder;

    [Test]
    procedure TestColor_StyleDoesNotHideIt;

    { Button Visibility Tests }
    [Test]
    procedure TestShowCreateBtn_True;

    [Test]
    procedure TestShowCreateBtn_False;

    [Test]
    procedure TestShowOpenSrc_True;

    [Test]
    procedure TestShowOpenSrc_False;

    [Test]
    procedure TestShowApplyBtn_True;

    [Test]
    procedure TestShowApplyBtn_False;

    { IsReadOnly Tests }
    [Test]
    procedure TestIsReadOnly_True;

    [Test]
    procedure TestIsReadOnly_False;

    { Enabled Tests }
    [Test]
    procedure TestEnabled_False;

    [Test]
    procedure TestEnabled_True;

    { GetFiles Tests }
    [Test]
    procedure TestGetFiles_ListsMatchingFiles;

    { Typing in the edit box }
    [Test]
    [TestCase('Folder', 'itFolder')]
    [TestCase('File', 'itFile')]
    procedure TestOnlySpaces_IsEmptyPath(InputType: TInputType);

    [Test]
    procedure TestEnter_ExistingFileInUse;

    [Test]
    procedure TestLinkedDirectory_KeepsOnChange_WhenItRaises;

    { Network paths }
    [Test]
    procedure TestNetwork_OnlineFolder_TurnsGreenAndSyncsTheLists;
    [Test]
    procedure TestNetwork_MissingFolder_TurnsRed;
    [Test]
    procedure TestNetwork_ClickDoesNotEnableApplyAgain;
    [Test]
    procedure TestNetwork_NoCreateBeforeTheShareAnswers;
    [Test]
    [TestCase('Folder', 'itFolder')]
    [TestCase('File', 'itFile')]
    procedure TestNetwork_MissingShare_CreateStaysDisabled(InputType: TInputType);
    [Test]
    procedure TestNetwork_ReadyAnswerIsDroppedWhenTheTextChanges;
    [Test]
    procedure TestNetwork_OfflineServer_NeverFreezes;
    [Test]
    [TestCase('Normal',   '')]
    [TestCase('Extended', '\\?\')]
    procedure TestLocalPath_IsCheckedAtOnce(CONST Prefix: string);
  end;

implementation

uses
  Winapi.Windows,
  Winapi.Messages,
  Vcl.FileCtrl,
  Vcl.StdCtrls,
  LightCore.Colors,
  LightCore.IO,
  Test.RunFolder;

CONST
  RunPrefix = 'TestVclPathEdit';

TYPE
  { Raises while it changes its folder, as TDirectoryListBox does for a folder that exists but cannot be opened.
    No real folder is refused on every account, so the failure is made here. }
  TFailingDirList = class(TDirectoryListBox)
  protected
    procedure Change; override;
  public
    Fail: Boolean;
  end;


procedure TFailingDirList.Change;
begin
  if Fail
  then raise EInOutError.Create('Access denied');
  inherited;
end;


procedure TTesTlightPathEdit.Setup;
begin
  FForm:= TForm.CreateNew(nil);
  FForm.Width:= 800;
  FForm.Height:= 600;

  { Create a temp folder for testing }
  FRunFolder:= NewRunFolder(RunPrefix);
  FTestFolder:= ExcludeTrailingPathDelimiter(FRunFolder);

  { Create a temp file for testing }
  FTestFile:= TPath.Combine(FTestFolder, 'TestFile.txt');
  TFile.WriteAllText(FTestFile, 'Test content');
end;


procedure TTesTlightPathEdit.TearDown;
begin
  FreeAndNil(FForm);
  DeleteRunFolder(FRunFolder, RunPrefix);
  FRunFolder:= '';
end;


{ The buttons and the edit box are private fields; TlightPathEdit owns them and gives each a Name }
function TTesTlightPathEdit.ChildControl(Owner: TComponent; CONST aName: string): TControl;
begin
  Result:= Owner.FindComponent(aName) as TControl;
  Assert.IsNotNull(Result, 'Child control not found: ' + aName);
end;


function TTesTlightPathEdit.EditBox(PathEdit: TlightPathEdit): TButtonedEdit;
begin
  Result:= ChildControl(PathEdit, 'PathEdit') as TButtonedEdit;
end;


{ Constructor Tests }


procedure TTesTlightPathEdit.TestCreate_DefaultInputType;
var
  PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  try
    Assert.AreEqual(Ord(itFolder), Ord(PathEdit.InputType), 'Default InputType should be itFolder');
  finally
    FreeAndNil(PathEdit);
  end;
end;


procedure TTesTlightPathEdit.TestCreate_DefaultShowCreateBtn;
var
  PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  try
    Assert.IsTrue(PathEdit.ShowCreateBtn, 'ShowCreateBtn should be TRUE by default');
  finally
    FreeAndNil(PathEdit);
  end;
end;


procedure TTesTlightPathEdit.TestCreate_DefaultShowOpenSrc;
var
  PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  try
    Assert.IsTrue(PathEdit.ShowOpenSrc, 'ShowOpenSrc should be TRUE by default');
  finally
    FreeAndNil(PathEdit);
  end;
end;


procedure TTesTlightPathEdit.TestCreate_DefaultShowApplyBtn;
var
  PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  try
    Assert.IsFalse(PathEdit.ShowApplyBtn, 'ShowApplyBtn should be FALSE by default');
  finally
    FreeAndNil(PathEdit);
  end;
end;


procedure TTesTlightPathEdit.TestCreate_DefaultDimensions;
var
  PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  try
    Assert.AreEqual(49, PathEdit.Height, 'Default Height should be 49');
    Assert.AreEqual(350, PathEdit.Width, 'Default Width should be 350');
  finally
    FreeAndNil(PathEdit);
  end;
end;


{ The translator sets the caption after the control was created.
  Segoe UI 10 is the default font of the application. The frame of a button needs a few pixels at each side of the text }
procedure TTesTlightPathEdit.TestButtons_GrowWithTheTranslation(CONST Translation: string; PPI: Integer);
CONST
  FrameBothSides = 10;       { At 100 % }
VAR
  Form: TForm;
  PathEdit: TlightPathEdit;
  OldWidth: Integer;

  procedure checkButton(CONST aName: string);
  VAR
    Btn: TButton;
    Bmp: Vcl.Graphics.TBitmap;      { Winapi.Windows has a TBitmap too }
    Needed: Integer;
  begin
    Btn:= ChildControl(PathEdit, aName) as TButton;
    OldWidth:= Btn.Width;
    Btn.Caption:= Translation;

    Bmp:= Vcl.Graphics.TBitmap.Create;
    try
      Bmp.Canvas.Font:= Btn.Font;
      Needed:= Bmp.Canvas.TextWidth(Translation) + MulDiv(FrameBothSides, PPI, 96);
    finally
      FreeAndNil(Bmp);
    end;
    Assert.IsTrue(Btn.Width >= Needed, aName + ' is ' + IntToStr(Btn.Width) + ' pixels wide, "' + Translation + '" needs ' + IntToStr(Needed));

    Btn.Caption:= 'OK';
    Assert.IsTrue(Btn.Width <= OldWidth, aName + ' must go back to its own width for a short text');
  end;

begin
  Form:= TForm.CreateNew(NIL);
  try
    Form.Font.Name:= 'Segoe UI';
    Form.Font.Size:= 10;
    Form.ScaleForPPI(PPI);
    PathEdit:= TlightPathEdit.Create(Form);
    PathEdit.Parent:= Form;
    PathEdit.ShowApplyBtn:= TRUE;
    PathEdit.HandleNeeded;

    checkButton('ButtonApply');
    checkButton('ButtonCreate');
  finally
    FreeAndNil(Form);
  end;
end;


{ A form that opens at 150 % (144 PPI). VCL scales the form and every child it holds before any window exists
  (here: ScaleForPPI on a form without a window, then TControl.SetParent scales the path edit and its children to the form's PPI).
  Margins set in TlightPathEdit.CreateWnd would land after that and stay at their 96 PPI values (3, 2, 1, 1). }
procedure TTesTlightPathEdit.TestHiDpi_EditMarginsScaleAt144;
CONST
  PPI = 144;
VAR
  Form: TForm;
  PathEdit: TlightPathEdit;
  Edit: TButtonedEdit;
begin
  Form:= TForm.CreateNew(NIL);
  try
    Form.ScaleForPPI(PPI);
    PathEdit:= TlightPathEdit.Create(Form);
    PathEdit.Parent:= Form;
    Edit:= EditBox(PathEdit);
    Assert.AreEqual(PPI, Edit.CurrentPPI, 'Precondition: the edit box was scaled to 144 PPI before the window exists');

    PathEdit.HandleNeeded;   { Runs TlightPathEdit.CreateWnd }
    Assert.AreEqual(PPI, Form.PixelsPerInch, 'Precondition: creating the window did not scale the form back');

    { One string, so a failure shows all four numbers }
    Assert.AreEqual(
      'L=' + IntToStr(MulDiv(3, PPI, 96)) + ' T=' + IntToStr(MulDiv(2, PPI, 96)) + ' R=' + IntToStr(MulDiv(1, PPI, 96)) + ' B=' + IntToStr(MulDiv(1, PPI, 96)),
      'L=' + IntToStr(Edit.Margins.Left)  + ' T=' + IntToStr(Edit.Margins.Top)   + ' R=' + IntToStr(Edit.Margins.Right)  + ' B=' + IntToStr(Edit.Margins.Bottom),
      'Edit box margins at 144 PPI (T139)');

    Assert.AreEqual(24, Edit.Images.Width, 'The 16 pixel folder icon at 150 %');
    Assert.AreEqual(2, Edit.Images.Count, 'The closed and the open folder');
  finally
    FreeAndNil(Form);
  end;
end;


{ A path control dropped on a new form, with the font of the application }
procedure TTesTlightPathEdit.TestDefaultHeight_TextIsNotCut;
VAR
  PathEdit: TlightPathEdit;
  Edit: TButtonedEdit;
  Bmp: Vcl.Graphics.TBitmap;
  Needed: Integer;
begin
  FForm.Font:= Application.DefaultFont;
  PathEdit:= TlightPathEdit.Create(FForm);   { Freed by FForm }
  PathEdit.Parent:= FForm;
  PathEdit.HandleNeeded;                     { Aligns the controls inside the path control }
  Edit:= EditBox(PathEdit);

  Bmp:= Vcl.Graphics.TBitmap.Create;
  try
    Bmp.Canvas.Font:= PathEdit.Font;
    Needed:= Bmp.Canvas.TextHeight('Wgj');
  finally
    FreeAndNil(Bmp);
  end;

  Assert.IsTrue(Needed <= Edit.ClientHeight, 'The text needs ' + IntToStr(Needed) + ' px, the edit box is ' + IntToStr(Edit.ClientHeight) + ' px high inside its border');
end;


{ Path Property Tests - Folder Mode }

procedure TTesTlightPathEdit.TestPath_SetValidFolder;
var
  PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.Path:= FTestFolder;
    Assert.IsTrue(PathEdit.Path.StartsWith(FTestFolder), 'Path should contain the set folder');
  finally
    FreeAndNil(PathEdit);
  end;
end;


procedure TTesTlightPathEdit.TestPath_SetInvalidFolder;
var
  PathEdit: TlightPathEdit;
  InvalidPath: string;
begin
  InvalidPath:= 'Z:\NonExistent\Path\That\Does\Not\Exist\';
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.Path:= InvalidPath;
    { Path should still be set even if folder doesn't exist }
    Assert.IsTrue(PathEdit.Path.Contains('NonExistent'), 'Path should be set even for invalid folder');
  finally
    FreeAndNil(PathEdit);
  end;
end;


procedure TTesTlightPathEdit.TestPath_EmptyString;
var
  PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.Path:= FTestFolder;
    Assert.AreEqual(FTestFolder + '\', PathEdit.Path, 'Precondition: the folder path must be set first');

    PathEdit.Path:= '';
    Assert.AreEqual('', PathEdit.Path, 'Setting an empty path must clear the path');
    Assert.AreEqual('', EditBox(PathEdit).Text, 'Setting an empty path must clear the edit box');
  finally
    FreeAndNil(PathEdit);
  end;
end;


procedure TTesTlightPathEdit.TestPath_TrailsFolder;
var
  PathEdit: TlightPathEdit;
  PathWithoutTrail: string;
begin
  PathWithoutTrail:= 'C:\TestFolder';
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.InputType:= itFolder;
    PathEdit.Path:= PathWithoutTrail;
    Assert.IsTrue(PathEdit.Path.EndsWith('\'), 'Folder path should be trailed');
  finally
    FreeAndNil(PathEdit);
  end;
end;


{ Path Property Tests - File Mode }

procedure TTesTlightPathEdit.TestPath_FileMode_SetValidFile;
var
  PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.InputType:= itFile;
    PathEdit.Path:= FTestFile;
    Assert.AreEqual(FTestFile, PathEdit.Path, 'File path should be set exactly');
  finally
    FreeAndNil(PathEdit);
  end;
end;


procedure TTesTlightPathEdit.TestPath_FileMode_SetInvalidFile;
var
  PathEdit: TlightPathEdit;
  InvalidFile: string;
begin
  InvalidFile:= 'Z:\NonExistent\File.txt';
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.InputType:= itFile;
    PathEdit.Path:= InvalidFile;
    Assert.AreEqual(InvalidFile, PathEdit.Path, 'File path should be set even for non-existent file');
  finally
    FreeAndNil(PathEdit);
  end;
end;


{ PathHasValidChars Tests }

procedure TTesTlightPathEdit.TestPathHasValidChars_EmptyPath;
var
  PathEdit: TlightPathEdit;
  ErrMsg: string;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.Path:= '';
    ErrMsg:= PathEdit.PathHasValidChars;
    Assert.AreEqual('The path is empty!', ErrMsg, 'Empty path must return the empty-path message');
  finally
    FreeAndNil(PathEdit);
  end;
end;


procedure TTesTlightPathEdit.TestPathHasValidChars_ValidPath;
var
  PathEdit: TlightPathEdit;
  ErrMsg: string;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.Path:= FTestFolder;
    ErrMsg:= PathEdit.PathHasValidChars;
    Assert.AreEqual('', ErrMsg, 'Valid path should return empty string (no error)');
  finally
    FreeAndNil(PathEdit);
  end;
end;


procedure TTesTlightPathEdit.TestPathHasValidChars_TooLongPath;
var
  PathEdit: TlightPathEdit;
  LongPath: string;
  ErrMsg: string;
begin
  LongPath:= 'C:\' + StringOfChar('A', 300) + '\';
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.Path:= LongPath;
    ErrMsg:= PathEdit.PathHasValidChars;
    Assert.IsTrue(ErrMsg.Contains('too long'), 'Too long path should return error about length');
  finally
    FreeAndNil(PathEdit);
  end;
end;


{ PathIsValid Tests }

procedure TTesTlightPathEdit.TestPathIsValid_ExistingFolder;
var
  PathEdit: TlightPathEdit;
  ErrMsg: string;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.Path:= FTestFolder;
    ErrMsg:= PathEdit.PathIsValid;
    Assert.AreEqual('', ErrMsg, 'Existing folder should be valid');
  finally
    FreeAndNil(PathEdit);
  end;
end;


procedure TTesTlightPathEdit.TestPathIsValid_NonExistingFolder;
var
  PathEdit: TlightPathEdit;
  ErrMsg: string;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.Path:= 'C:\NonExistent_Folder_12345\';
    ErrMsg:= PathEdit.PathIsValid;
    Assert.IsTrue(ErrMsg.Contains('does not exist'), 'Non-existing folder should return error');
  finally
    FreeAndNil(PathEdit);
  end;
end;


procedure TTesTlightPathEdit.TestPathIsValid_EmptyPath;
var
  PathEdit: TlightPathEdit;
  ErrMsg: string;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.Path:= '';
    ErrMsg:= PathEdit.PathIsValid;
    Assert.AreEqual('The path is empty!', ErrMsg, 'Empty path must return the empty-path message, not a "does not exist" one');
  finally
    FreeAndNil(PathEdit);
  end;
end;


{ InputType Tests }

procedure TTesTlightPathEdit.TestInputType_SwitchToFile;
var
  PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.Caption:= 'Folder';
    PathEdit.Path:= FTestFolder;
    Assert.AreEqual(clGreenWashed, EditBox(PathEdit).Color, 'Precondition: an existing folder must be green in folder mode');

    PathEdit.InputType:= itFile;
    Assert.AreEqual(Ord(itFile), Ord(PathEdit.InputType), 'InputType should be itFile');

    { The switch must re-check the path: a folder path is not an existing file }
    Assert.AreEqual(clRedFade, EditBox(PathEdit).Color, 'A folder path must turn red in file mode');
    Assert.AreEqual('Browse for a file', EditBox(PathEdit).RightButton.Hint, 'Browse button hint');
    Assert.AreEqual('Locate this file in Windows Explorer', ChildControl(PathEdit, 'ButtonExplore').Hint, 'Explore button hint');
    Assert.AreEqual('File', PathEdit.Caption, 'The default caption must follow the input type');
  finally
    FreeAndNil(PathEdit);
  end;
end;


{ With seClient in StyleElements, a VCL style paints the edit box in the color of the style and ignores Color.
  With seFont, the light text of a dark style lies on the light red. }
procedure TTesTlightPathEdit.TestColor_StyleDoesNotHideIt;
var
  PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    Assert.IsTrue([seFont, seClient] <= EditBox(PathEdit).StyleElements, 'Precondition: the style paints the empty edit box');

    PathEdit.Path:= FTestFolder;
    Assert.AreEqual(clGreenWashed, EditBox(PathEdit).Color, 'Precondition: an existing folder is green');
    Assert.IsTrue([seFont, seClient] * EditBox(PathEdit).StyleElements = [], 'The style must not paint over the green');

    PathEdit.InputType:= itFile;
    Assert.AreEqual(clRedFade, EditBox(PathEdit).Color, 'Precondition: a folder is red in file mode');
    Assert.IsTrue([seFont, seClient] * EditBox(PathEdit).StyleElements = [], 'The style must not paint over the red');

    PathEdit.Path:= '';
    Assert.AreEqual(clWindow, EditBox(PathEdit).Color, 'An empty path has the normal color');
    Assert.IsTrue([seFont, seClient] <= EditBox(PathEdit).StyleElements, 'The style must paint the empty edit box again');
  finally
    FreeAndNil(PathEdit);
  end;
end;


procedure TTesTlightPathEdit.TestInputType_SwitchToFolder;
var
  PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.Caption:= 'File';
    PathEdit.InputType:= itFile;
    PathEdit.Path:= FTestFile;
    Assert.AreEqual(clGreenWashed, EditBox(PathEdit).Color, 'Precondition: an existing file must be green in file mode');
    Assert.AreEqual('Browse for a file', EditBox(PathEdit).RightButton.Hint, 'Precondition: file-mode hint');

    PathEdit.InputType:= itFolder;
    Assert.AreEqual(Ord(itFolder), Ord(PathEdit.InputType), 'InputType should be itFolder');

    { The switch must re-check the path: a file path is not an existing folder }
    Assert.AreEqual(clRedFade, EditBox(PathEdit).Color, 'A file path must turn red in folder mode');
    Assert.AreEqual('Browse for a folder', EditBox(PathEdit).RightButton.Hint, 'Browse button hint');
    Assert.AreEqual('Locate this folder in Windows Explorer', ChildControl(PathEdit, 'ButtonExplore').Hint, 'Explore button hint');
    Assert.AreEqual('Folder', PathEdit.Caption, 'The default caption must follow the input type');
  finally
    FreeAndNil(PathEdit);
  end;
end;


{ Button Visibility Tests }

procedure TTesTlightPathEdit.TestShowCreateBtn_True;
var
  PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.ShowCreateBtn:= FALSE;   { Default is TRUE, so go through FALSE first }
    Assert.IsFalse(ChildControl(PathEdit, 'ButtonCreate').Visible, 'Precondition: the Create button must be hidden');
    PathEdit.ShowCreateBtn:= TRUE;
    Assert.IsTrue(PathEdit.ShowCreateBtn, 'ShowCreateBtn should be TRUE');
    Assert.IsTrue(ChildControl(PathEdit, 'ButtonCreate').Visible, 'The Create button must be visible');
  finally
    FreeAndNil(PathEdit);
  end;
end;


procedure TTesTlightPathEdit.TestShowCreateBtn_False;
var
  PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.ShowCreateBtn:= TRUE;
    Assert.IsTrue(ChildControl(PathEdit, 'ButtonCreate').Visible, 'Precondition: the Create button must be visible');
    PathEdit.ShowCreateBtn:= FALSE;
    Assert.IsFalse(PathEdit.ShowCreateBtn, 'ShowCreateBtn should be FALSE');
    Assert.IsFalse(ChildControl(PathEdit, 'ButtonCreate').Visible, 'The Create button must be hidden');
  finally
    FreeAndNil(PathEdit);
  end;
end;


procedure TTesTlightPathEdit.TestShowOpenSrc_True;
var
  PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.ShowOpenSrc:= FALSE;     { Default is TRUE, so go through FALSE first }
    Assert.IsFalse(ChildControl(PathEdit, 'ButtonExplore').Visible, 'Precondition: the Explore button must be hidden');
    PathEdit.ShowOpenSrc:= TRUE;
    Assert.IsTrue(PathEdit.ShowOpenSrc, 'ShowOpenSrc should be TRUE');
    Assert.IsTrue(ChildControl(PathEdit, 'ButtonExplore').Visible, 'The Explore button must be visible');
  finally
    FreeAndNil(PathEdit);
  end;
end;


procedure TTesTlightPathEdit.TestShowOpenSrc_False;
var
  PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.ShowOpenSrc:= TRUE;
    Assert.IsTrue(ChildControl(PathEdit, 'ButtonExplore').Visible, 'Precondition: the Explore button must be visible');
    PathEdit.ShowOpenSrc:= FALSE;
    Assert.IsFalse(PathEdit.ShowOpenSrc, 'ShowOpenSrc should be FALSE');
    Assert.IsFalse(ChildControl(PathEdit, 'ButtonExplore').Visible, 'The Explore button must be hidden');
  finally
    FreeAndNil(PathEdit);
  end;
end;


procedure TTesTlightPathEdit.TestShowApplyBtn_True;
var
  PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.ShowApplyBtn:= FALSE;
    Assert.IsFalse(ChildControl(PathEdit, 'ButtonApply').Visible, 'Precondition: the Apply button must be hidden');
    PathEdit.ShowApplyBtn:= TRUE;
    Assert.IsTrue(PathEdit.ShowApplyBtn, 'ShowApplyBtn should be TRUE');
    Assert.IsTrue(ChildControl(PathEdit, 'ButtonApply').Visible, 'The Apply button must be visible');
  finally
    FreeAndNil(PathEdit);
  end;
end;


procedure TTesTlightPathEdit.TestShowApplyBtn_False;
var
  PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.ShowApplyBtn:= TRUE;     { Default is FALSE, so go through TRUE first }
    Assert.IsTrue(ChildControl(PathEdit, 'ButtonApply').Visible, 'Precondition: the Apply button must be visible');
    PathEdit.ShowApplyBtn:= FALSE;
    Assert.IsFalse(PathEdit.ShowApplyBtn, 'ShowApplyBtn should be FALSE');
    Assert.IsFalse(ChildControl(PathEdit, 'ButtonApply').Visible, 'The Apply button must be hidden');
  finally
    FreeAndNil(PathEdit);
  end;
end;


{ IsReadOnly Tests }

procedure TTesTlightPathEdit.TestIsReadOnly_True;
var
  PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.IsReadOnly:= TRUE;
    Assert.IsTrue(PathEdit.IsReadOnly, 'IsReadOnly should be TRUE');
  finally
    FreeAndNil(PathEdit);
  end;
end;


procedure TTesTlightPathEdit.TestIsReadOnly_False;
var
  PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.IsReadOnly:= TRUE;
    Assert.IsTrue(EditBox(PathEdit).ReadOnly, 'Precondition: the edit box must be read-only');
    PathEdit.IsReadOnly:= FALSE;
    Assert.IsFalse(PathEdit.IsReadOnly, 'IsReadOnly should be FALSE');
    Assert.IsFalse(EditBox(PathEdit).ReadOnly, 'The edit box must no longer be read-only');
  finally
    FreeAndNil(PathEdit);
  end;
end;


{ Enabled Tests }

procedure TTesTlightPathEdit.TestEnabled_False;
var
  PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.Enabled:= FALSE;
    Assert.IsFalse(PathEdit.Enabled, 'Enabled should be FALSE');
    { SetEnabled must pass the state to the children; the VCL does not do that by itself }
    Assert.IsFalse(ChildControl(PathEdit, 'PathEdit').Enabled,       'The edit box must be disabled');
    Assert.IsFalse(ChildControl(PathEdit, 'ButtonExplore').Enabled,  'The Explore button must be disabled');
  finally
    FreeAndNil(PathEdit);
  end;
end;


procedure TTesTlightPathEdit.TestEnabled_True;
var
  PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.Enabled:= FALSE;
    PathEdit.Enabled:= TRUE;
    Assert.IsTrue(PathEdit.Enabled, 'Enabled should be TRUE');
    Assert.IsTrue(ChildControl(PathEdit, 'PathEdit').Enabled,       'The edit box must be enabled again');
    Assert.IsTrue(ChildControl(PathEdit, 'ButtonExplore').Enabled,  'The Explore button must be enabled again');
  finally
    FreeAndNil(PathEdit);
  end;
end;


{ GetFiles Tests }

procedure TTesTlightPathEdit.TestGetFiles_ListsMatchingFiles;
var
  PathEdit: TlightPathEdit;
  Files: TStringList;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  try
    PathEdit.Path:= FTestFolder;
    TFile.WriteAllText(TPath.Combine(FTestFolder, 'Other.dat'), 'x');   { Must be filtered out by the mask }
    Files:= PathEdit.GetFiles('*.txt', True, False, nil);
    try
      Assert.AreEqual(1, Files.Count, 'Only the one .txt file must be listed');
      Assert.AreEqual(FTestFile, Files[0], 'GetFiles must return the full path of the file in Path');
    finally
      FreeAndNil(Files);
    end;
  finally
    FreeAndNil(PathEdit);
  end;
end;


{ Typing in the edit box }

{ One space typed into the empty box }
procedure TTesTlightPathEdit.TestOnlySpaces_IsEmptyPath(InputType: TInputType);
var
  PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  PathEdit.InputType:= InputType;

  Assert.WillNotRaiseAny(
    procedure
    begin
      EditBox(PathEdit).Text:= ' ';
    end);
  Assert.AreEqual('The path is empty!', PathEdit.PathHasValidChars);
  Assert.IsFalse(ChildControl(PathEdit, 'ButtonCreate').Enabled, 'Nothing to create');
end;


{ Enter presses the Create button. The file exists, and the test holds it open as another program would }
procedure TTesTlightPathEdit.TestEnter_ExistingFileInUse;
var
  PathEdit: TlightPathEdit;
  Lock: TFileStream;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  PathEdit.InputType:= itFile;
  PathEdit.Path:= FTestFile;
  Assert.IsTrue(ChildControl(PathEdit, 'ButtonCreate').Enabled, 'Precondition: Enter presses the Create button only when it is enabled');

  Lock:= TFileStream.Create(FTestFile, fmOpenRead or fmShareExclusive);
  try
    Assert.WillNotRaiseAny(
      procedure
      var
        Key: Char;
      begin
        Key:= #13;
        EditBox(PathEdit).OnKeyPress(EditBox(PathEdit), Key);
      end);
  finally
    FreeAndNil(Lock);
  end;
  Assert.AreEqual('Test content', TFile.ReadAllText(FTestFile), 'The file must not change');
end;


procedure TTesTlightPathEdit.DirectoryChange(Sender: TObject);
begin
  { Only its address is needed }
end;


{ The linked list box raises while it goes to the new folder. Its OnChange must survive that }
procedure TTesTlightPathEdit.TestLinkedDirectory_KeepsOnChange_WhenItRaises;
var
  PathEdit: TlightPathEdit;
  DirList: TFailingDirList;
  SavedDir: string;
begin
  SavedDir:= GetCurrentDir;       { TDirectoryListBox changes the current folder of the process }
  try
    DirList:= TFailingDirList.Create(FForm);    { Starts in the current folder, so FTestFolder is a change }
    DirList.Parent:= FForm;
    DirList.OnChange:= DirectoryChange;

    PathEdit:= TlightPathEdit.Create(FForm);
    PathEdit.Parent:= FForm;
    PathEdit.Directory:= DirList;

    DirList.Fail:= TRUE;
    Assert.WillRaise(
      procedure
      begin
        PathEdit.Path:= FTestFolder;
      end, EInOutError, 'Precondition: the list box must raise');
    Assert.IsTrue(Assigned(DirList.OnChange), 'OnChange of the linked list box was lost');
  finally
    SetCurrentDir(SavedDir);
  end;
end;


{ Network paths }

CONST
  AnswerTimeout = 10000;                       { ms }
  WindowsGivesUp= 30000;                       { ms. After that no question about offlineFolder still runs. Measured: 11000 }

{ Dispatches the messages of the test thread (the box uses a TTimer) until Condition is TRUE or TimeoutMs runs out }
function PumpUntil(CONST Condition: TFunc<Boolean>; TimeoutMs: Cardinal): Boolean;
VAR
  StartTime: UInt64;
  Msg: TMsg;
begin
  StartTime:= GetTickCount64;
  REPEAT
    while PeekMessage(Msg, 0, 0, 0, PM_REMOVE) DO
     begin
      TranslateMessage(Msg);
      DispatchMessage(Msg);
     end;
    if Condition() then EXIT(TRUE);
    Sleep(10);
  UNTIL GetTickCount64- StartTime > TimeoutMs;
  Result:= Condition();
end;


procedure PumpFor(TimeoutMs: Cardinal);
begin
  PumpUntil(function: Boolean
            begin
              Result:= FALSE;
            end, TimeoutMs);
end;


{ An address of TEST-NET-1 (RFC 5737), which no computer has.
  A new one for each run: Windows remembers for a while that a server is off, and then it answers at once. }
function offlineFolder: string;
begin
  Result:= '\\192.0.2.'+ IntToStr(1+ (GetTickCount64 div 1000) mod 254)+ '\Share\Folder\';
end;


{ The administrative share of this PC shows a local folder as a network path. Windows gives it only to an administrator }
function ShareOf(CONST LocalPath: string): string;
begin
  Result:= '\\localhost\'+ LocalPath[1]+ '$'+ Copy(LocalPath, 3, MaxInt);
end;


procedure TTesTlightPathEdit.TestNetwork_OnlineFolder_TurnsGreenAndSyncsTheLists;
var
  PathEdit: TlightPathEdit;
  Files: TFileListBox;
  Folder, SavedDir: string;
begin
  Folder:= ShareOf(FRunFolder);
  if NOT DirectoryExists(Folder)
  then Assert.Pass('No administrative share on this PC - skipped');

  SavedDir:= GetCurrentDir;       { TFileListBox changes the current folder of the process }
  try
    Files:= TFileListBox.Create(FForm);
    Files.Parent:= FForm;
    PathEdit:= TlightPathEdit.Create(FForm);
    PathEdit.Parent:= FForm;
    PathEdit.FileListBox:= Files;
    PathEdit.Path:= Folder;

    Assert.IsFalse(ChildControl(PathEdit, 'ButtonApply').Enabled, 'No answer yet, so nothing to apply');
    Assert.IsTrue(PumpUntil(function: Boolean
                            begin
                              Result:= EditBox(PathEdit).Color = clGreenWashed;
                            end, AnswerTimeout), 'The network folder exists, but the box is not green');
    Assert.IsTrue(ChildControl(PathEdit, 'ButtonApply').Enabled,  'Apply');
    Assert.IsTrue(ChildControl(PathEdit, 'ButtonCreate').Enabled, 'Create');
    Assert.AreEqual(1, Files.Items.Count, 'The linked list box does not show the file of the network folder');
    Assert.AreEqual(ExtractFileName(FTestFile), Files.Items[0]);
  finally
    SetCurrentDir(SavedDir);
  end;
end;


procedure TTesTlightPathEdit.TestNetwork_MissingFolder_TurnsRed;
var PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  PathEdit.Path:= ShareOf(FRunFolder)+ 'NoSuchFolder';

  Assert.IsTrue(PumpUntil(function: Boolean
                          begin
                            Result:= EditBox(PathEdit).Color = clRedFade;
                          end, AnswerTimeout), 'The network folder does not exist, but the box is not red');
  Assert.IsFalse(ChildControl(PathEdit, 'ButtonApply').Enabled, 'Apply');
  if DirectoryExists(ShareOf(FRunFolder))
  then Assert.IsTrue(ChildControl(PathEdit, 'ButtonCreate').Enabled, 'The share is there, so the folder can be created');
end;


{ Apply disables itself when it is pressed. A click in the box checks the color again, and must not enable Apply }
procedure TTesTlightPathEdit.TestNetwork_ClickDoesNotEnableApplyAgain;
var PathEdit: TlightPathEdit;
begin
  if NOT DirectoryExists(ShareOf(FRunFolder))
  then Assert.Pass('No administrative share on this PC - skipped');

  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  PathEdit.Path:= ShareOf(FRunFolder);
  Assert.IsTrue(PumpUntil(function: Boolean
                          begin
                            Result:= ChildControl(PathEdit, 'ButtonApply').Enabled;
                          end, AnswerTimeout), 'Precondition: Apply is enabled for a new path');

  (ChildControl(PathEdit, 'ButtonApply') as TButton).Click;
  EditBox(PathEdit).Color:= clWindow;       { To see when the next answer comes }
  EditBox(PathEdit).OnClick(NIL);
  Assert.IsTrue(PumpUntil(function: Boolean
                          begin
                            Result:= EditBox(PathEdit).Color = clGreenWashed;
                          end, AnswerTimeout), 'The click did not check the color again');
  Assert.IsFalse(ChildControl(PathEdit, 'ButtonApply').Enabled, 'The click enabled Apply again, but the path did not change');
end;


{ Enter in the box presses Create when Create is enabled, and Create waits for the server on the main thread }
procedure TTesTlightPathEdit.TestNetwork_NoCreateBeforeTheShareAnswers;
var PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  PathEdit.Path:= FTestFolder;
  Assert.IsTrue(ChildControl(PathEdit, 'ButtonCreate').Enabled, 'Precondition: Create is enabled for a local folder');

  PathEdit.Path:= ShareOf(FRunFolder)+ 'NoSuchFolder';
  Assert.IsFalse(ChildControl(PathEdit, 'ButtonCreate').Enabled, 'No answer yet');
end;


{ A server that is off gives the same answer: the root of the share does not exist }
procedure TTesTlightPathEdit.TestNetwork_MissingShare_CreateStaysDisabled(InputType: TInputType);
var PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  PathEdit.InputType:= InputType;
  PathEdit.Path:= '\\localhost\NoSuchShare_T285\Name';
  Assert.IsTrue(PumpUntil(function: Boolean
                          begin
                            Result:= EditBox(PathEdit).Color = clRedFade;
                          end, AnswerTimeout), 'The share does not exist, but the box is not red');
  Assert.IsFalse(ChildControl(PathEdit, 'ButtonCreate').Enabled, 'No folder can be created on a share that is not there');
end;


{ The question runs, its answer is ready, but the timer did not read it yet when the text changes }
procedure TTesTlightPathEdit.TestNetwork_ReadyAnswerIsDroppedWhenTheTextChanges;
var PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  PathEdit.Path:= ShareOf(FRunFolder)+ 'NoSuchFolder';
  PumpFor(550);                       { The question starts 500 ms after the change, the first look comes 100 ms later }
  Sleep(300);                         { The answer comes, nobody reads it }

  PathEdit.Path:= FTestFolder;
  Assert.AreEqual(ColorToString(clGreenWashed), ColorToString(EditBox(PathEdit).Color), 'A local folder is checked at once');
  PumpFor(1000);
  Assert.AreEqual(ColorToString(clGreenWashed), ColorToString(EditBox(PathEdit).Color), 'The answer of the old path changed the color of the new one');
  Assert.IsTrue(ChildControl(PathEdit, 'ButtonApply').Enabled, 'The answer of the old path disabled Apply');
end;


{ One long test, because each question about offlineFolder keeps a thread busy for 11 seconds, and it must end before the test program does }
procedure TTesTlightPathEdit.TestNetwork_OfflineServer_NeverFreezes;
var
  PathEdit, Freed: TlightPathEdit;
  StartTime, Elapsed: UInt64;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  Freed:= TlightPathEdit.Create(FForm);
  Freed.Parent:= FForm;

  StartTime:= GetTickCount64;
  PathEdit.Path:= offlineFolder;
  Freed.Path   := PathEdit.Path;
  PumpFor(1000);                      { Both questions run now }
  EditBox(PathEdit).OnClick(NIL);     { A click asks again }
  FreeAndNil(Freed);                  { The dialog closes before the answer }
  Elapsed:= GetTickCount64- StartTime;

  Assert.IsTrue(Elapsed < 3000, 'The box froze its window for '+ IntToStr(Elapsed)+ ' ms');
  Assert.AreEqual(ColorToString(clWindow), ColorToString(EditBox(PathEdit).Color), 'No answer yet: neutral color');

  PumpFor(1000);                      { The question of the click runs too }
  PathEdit.Path:= FTestFolder;
  PumpFor(WindowsGivesUp);
  Assert.AreEqual(ColorToString(clGreenWashed), ColorToString(EditBox(PathEdit).Color), 'The late answer of the old path changed the color of the new one');
end;


procedure TTesTlightPathEdit.TestLocalPath_IsCheckedAtOnce(CONST Prefix: string);
var PathEdit: TlightPathEdit;
begin
  PathEdit:= TlightPathEdit.Create(FForm);
  PathEdit.Parent:= FForm;
  PathEdit.Path:= Prefix+ FTestFolder;
  Assert.AreEqual(ColorToString(clGreenWashed), ColorToString(EditBox(PathEdit).Color), 'The folder exists');
  PathEdit.Path:= Prefix+ FTestFolder+ '\NoSuchFolder';
  Assert.AreEqual(ColorToString(clRedFade), ColorToString(EditBox(PathEdit).Color), 'The folder does not exist');
end;


initialization
  TDUnitX.RegisterTestFixture(TTesTlightPathEdit);

end.
