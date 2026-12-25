unit Test.LightVcl.Visual.ListBox;

{=============================================================================================================
   2026.10.08
   Unit tests for LightVcl.Visual.ListBox.pas
   Tests TCubicListBox enhanced listbox functionality.
   Also tests the list controls that have no test unit of their own:
     TLightDownSearch (LightVcl.Visual.DropDownSearch.pas), TLightFileList (LightVcl.Visual.FileListBox.pas),
     TLightDirListBox (LightVcl.Visual.DirectoryListBox.pas), TLightComboBox (LightVcl.Visual.ComboBox.pas), TCubicValueListEditor (LightVcl.Visual.LstEditor.pas).
   No form is ever shown.

   Includes TestInsight support: define TESTINSIGHT in project options.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  System.Types,
  Vcl.Controls,
  Vcl.Forms,
  Vcl.StdCtrls,
  LightVcl.Visual.ListBox,
  LightVcl.Visual.ComboBox,
  LightVcl.Visual.DropDownSearch,
  LightVcl.Visual.FileListBox,
  LightVcl.Visual.DirectoryListBox,
  LightVcl.Visual.Memo,
  LightVcl.Visual.LstEditor;

type
  { Simple test object for testing object associations }
  TTestData = class
  public
    Value: Integer;
    constructor Create(AValue: Integer);
  end;

  { Writes its name into a log when it is freed }
  TFreeSpy = class
  private
    FLog: TStrings;
    FName: string;
  public
    constructor Create(aLog: TStrings; CONST aName: string);
    destructor Destroy; override;
  end;

  [TestFixture]
  TTestCubicListBox = class
  private
    FListBox: TCubicListBox;
    FForm: TForm;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { DeleteFirst Tests }
    [Test]
    procedure TestDeleteFirst_DeletesCorrectItems;

    [Test]
    procedure TestDeleteFirst_WithZeroCount;

    [Test]
    procedure TestDeleteFirst_MoreThanAvailable;

    [Test]
    procedure TestDeleteFirst_EmptyList;

    { SwapItems Tests }
    [Test]
    procedure TestSwapItems_SwapsStrings;

    [Test]
    procedure TestSwapItems_SwapsObjects;

    { Selection Tests }
    [Test]
    procedure TestSelectedItem_ReturnsCorrectItem;

    [Test]
    procedure TestSelectedItem_EmptyList;

    [Test]
    procedure TestSelectedItemI_ReturnsIndex;

    [Test]
    procedure TestSelectedItemI_NoSelection;

    [Test]
    procedure TestSelectedItemForce_ForcesSelection;

    [Test]
    procedure TestSelectedItems_MultipleSelection;

    [Test]
    procedure TestSelCountEx_CountsSelected;

    [Test]
    procedure TestSelCountEx_NoSelection;

    { Select methods }
    [Test]
    procedure TestSelectItemSafe_ValidIndex;

    [Test]
    procedure TestSelectItemSafe_NegativeIndex;

    [Test]
    procedure TestSelectItemSafe_OutOfBoundsIndex;

    [Test]
    procedure TestSelectItemSafe_EmptyList;

    [Test]
    procedure TestSelectItem_ByObject;

    [Test]
    procedure TestSelectFirstItem;

    [Test]
    procedure TestSelectLastItem;

    [Test]
    procedure TestSelectNext;

    [Test]
    procedure TestDeselectAll;

    { MoveUp/MoveDown Tests }
    [Test]
    procedure TestMoveUp_MovesItem;

    [Test]
    procedure TestMoveUp_AtTop;

    [Test]
    procedure TestMoveDown_MovesItem;

    [Test]
    procedure TestMoveDown_AtBottom;

    [Test]
    procedure TestMoveUp_PreservesObjects;

    { Remove Tests }
    [Test]
    procedure TestRemoveDuplicates_RemovesDupes;

    [Test]
    procedure TestRemoveDuplicates_CaseInsensitive;

    [Test]
    procedure TestRemoveDuplicates_NoDupes;

    [Test]
    procedure TestRemoveEmptyLines_RemovesEmpty;

    [Test]
    procedure TestRemoveEmptyLines_NoEmpty;

    [Test]
    procedure TestRemoveLongLines_RemovesLong;

    [Test]
    procedure TestTrim_TrimsWhitespace;

    { FindItem Tests }
    [Test]
    procedure TestFindItem_Found;

    [Test]
    procedure TestFindItem_NotFound;

    [Test]
    procedure TestFindItem_CaseInsensitive;

    { MoveItemsTo Tests }
    [Test]
    procedure TestMoveItemsTo_MovesItems;

    [Test]
    procedure TestMoveItemsTo_PreservesObjects;

    [Test]
    procedure TestMoveItemsTo_ZeroCount;

    [Test]
    procedure TestMoveItemsTo_MoreThanAvailable;

    { DeleteSelected Tests }
    [Test]
    procedure TestDeleteSelected_DeletesSelected;

    [Test]
    procedure TestDeleteSelected_FreesObjects;

    [Test]
    procedure TestDeleteSelected_MultipleSelected;

    { I/O Tests - these require file system }
    [Test]
    procedure TestLoadFromFile_NonExistent;

    { AddLimit Tests }
    [Test]
    procedure TestAddLimit_LimitsItems;

    { NeedScrollBar Tests }
    [Test]
    procedure TestNeedScrollBar_MeasuresWithFontOfControl;

    { Selection of a moved item }
    [Test]
    procedure TestMoveUp_MultiSelect_KeepsSelection;
  end;


  { TLightDownSearch. The words are 'Abba', 'Big Queen' and 'Queen', each with its own object. }
  [TestFixture]
  TTestLightDownSearch = class
  private
    FForm: TForm;
    FSearch: TLightDownSearch;
    FObjBig, FObjQueen: TTestData;
    FEndSearchObj: TObject;
    FEndSearchCount: Integer;
    procedure EndSearchHandler(Sender: TObject; SelectedItem: TObject);
    function  dropDownList: TCubicListBox;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestSelection_BeforeTyping;
    [Test]
    procedure TestArrowDown_BeforeTyping;
    [Test]
    procedure TestEscape_BeforeTyping;
    [Test]
    procedure TestTextBeforeParent;
    [Test]
    procedure TestClickSecondItem_ReturnsItsObject;
    [Test]
    procedure TestExactText_SelectsThatItem;
    [Test]
    procedure TestArrowAfterClick_StartsAtClickedItem;
    [Test]
    procedure TestTextSetByCode_ListStaysClosed;
  end;


  { TLightFileList and TLightDirListBox. No test of this fixture deletes a file through the control: TTestLightFileListDelete does. }
  [TestFixture]
  TTestLightFileLists = class
  private
    FForm: TForm;
    FFileList: TLightFileList;
    FRunFolder: string;
    FOldCurDir: string;
    procedure makeFile(CONST ShortName: string);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestMask_BeforeParent;
    [Test]
    procedure TestUpdate_KeepsSelectedFile;
    [Test]
    procedure TestDeleteSelectedAndFocus_NoSelection;
    [Test]
    procedure TestDeleteSelectedAndFocus_SelectsNextItem;
    [Test]
    procedure TestHintShow_FileUnderMouse;
    [Test]
    procedure TestDirListBox_ShowHiddenBeforeParent;
  end;


  { Answers the question of the Delete key without a box on screen, and keeps its text }
  TAskedFileList = class(TLightFileList)
  protected
    function confirmDelete(CONST Question: string): Boolean; override;
  public
    Answer: Boolean;
    AskCount: Integer;
    LastQuestion: string;
  end;


  { TLightFileList.DeleteCurrentFile and the Delete key. The files a.txt to d.txt lie in a folder of this run under C:\test delete\, and they go to the Recycle Bin.
    For one file Windows asks, so there DelShowConfirm is off, and the answer "No" and a failed delete are not tested: both show a dialog of Windows.
    For several files the control itself asks, through confirmDelete. }
  [TestFixture]
  TTestLightFileListDelete = class
  private
    FForm: TForm;
    FFileList: TAskedFileList;
    FRunFolder: string;
    FOldCurDir: string;
    FSelectInHandler: string;
    FBeforeCount: Integer;
    FAfterCount: Integer;
    procedure selectMany(CONST Positions: array of Integer);
    procedure pressDelete;
    procedure BeforeDeleteHandler(Sender: TObject);
    procedure AfterDeleteHandler(Sender: TObject);
    function  onDisk: string;
    function  inList: string;
    function  selectedOnes: string;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestSingleSelect;
    [Test]
    procedure TestLastFile;
    [Test]
    procedure TestMultiSelect_OnlyFocusedFile;
    [Test]
    procedure TestHandlerSelectsOtherFile;
    [Test]
    procedure TestDeleteKey_DeletesAllSelected;
    [Test]
    procedure TestDeleteKey_AsksOnceWithTheNumber;
    [Test]
    procedure TestDeleteKey_AnswerNo;
    [Test]
    procedure TestDeleteKey_SelectedFileWithoutFocus;
    [Test]
    procedure TestDeleteKey_LastFiles;
  end;


  { A property whose constructor value is not the default of the VCL parent class: old DFM files must load as before, and each value must survive a save.
    An old DFM has no line for such a property when its value was the old default. }
  [TestFixture]
  TTestDfmDefaults = class
  private
    FForm: TForm;
    function  dfmText(Component: TComponent): string;
    procedure readDfm(Component: TComponent; CONST aText: string);
    function  newMemo: TLightMemo;
    function  newCombo: TLightComboBox;
    function  newSearch: TLightDownSearch;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestOldDfm_WithoutTheLine;
    [Test]
    procedure TestOldDfm_WithTheLine;
    [Test]
    procedure TestMemo_HideSelectionIsSaved;
    [Test]
    procedure TestComboBox_StyleIsSaved;
    [Test]
    procedure TestDownSearch_AlignWithMarginsIsSaved;
  end;


  { TLightComboBox }
  [TestFixture]
  TTestLightComboBox = class
  private
    FForm: TForm;
    FCombo: TLightComboBox;
    FDrawCount: Integer;
    procedure DrawItemHandler(Control: TWinControl; Index: Integer; Rect: TRect; State: TOwnerDrawState);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestDrawItem_CallsOnDrawItem;
  end;


  { TCubicValueListEditor }
  [TestFixture]
  TTestCubicValueListEditor = class
  private
    FForm: TForm;
    FEditor: TCubicValueListEditor;
    FRunFolder: string;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestSaveLoad_RoundTrip;
    [Test]
    procedure TestLoad_DuplicateKeysWithKeyUnique;
    [Test]
    procedure TestLoad_MissingFileKeepsRows;
    [Test]
    procedure TestLoad_DamagedFileKeepsRows;
  end;

implementation

uses
  Winapi.Windows,      { VK_DOWN, VK_ESCAPE }
  System.IOUtils,
  Vcl.Graphics,        { After Winapi.Windows: both declare TBitmap }
  Vcl.ValEdit,         { keyUnique }
  Test.RunFolder;

const
  FileListPrefix = 'TestVclFileLists';
  FileListDeletePrefix= 'TestVclFileListDelete';
  ValueEditPrefix= 'TestVclValueListEditor';

type
  TLightDownSearchAccess = class(TLightDownSearch);   { Opens the protected KeyDown }

const
  FormHint = 'The hint of the form designer';


{ TTestData }

constructor TTestData.Create(AValue: Integer);
begin
  inherited Create;
  Value:= AValue;
end;


{ TFreeSpy }

constructor TFreeSpy.Create(aLog: TStrings; CONST aName: string);
begin
  inherited Create;
  FLog:= aLog;
  FName:= aName;
end;

destructor TFreeSpy.Destroy;
begin
  FLog.Add(FName);
  inherited Destroy;
end;


{ TTestCubicListBox }

procedure TTestCubicListBox.Setup;
begin
  FForm:= TForm.Create(nil);
  FForm.Width:= 400;
  FForm.Height:= 400;

  FListBox:= TCubicListBox.Create(FForm);
  FListBox.Parent:= FForm;
  FListBox.Left:= 10;
  FListBox.Top:= 10;
  FListBox.Width:= 200;
  FListBox.Height:= 200;
  FListBox.ItemHeight:= 20;
end;


procedure TTestCubicListBox.TearDown;
begin
  FreeAndNil(FListBox);
  FreeAndNil(FForm);
end;


{ DeleteFirst Tests }

procedure TTestCubicListBox.TestDeleteFirst_DeletesCorrectItems;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');
  FListBox.Items.Add('Third');
  FListBox.Items.Add('Fourth');

  FListBox.DeleteFirst(2);

  Assert.AreEqual(2, FListBox.Items.Count);
  Assert.AreEqual('Third', FListBox.Items[0]);
  Assert.AreEqual('Fourth', FListBox.Items[1]);
end;


procedure TTestCubicListBox.TestDeleteFirst_WithZeroCount;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');

  FListBox.DeleteFirst(0);

  Assert.AreEqual(2, FListBox.Items.Count);
end;


procedure TTestCubicListBox.TestDeleteFirst_MoreThanAvailable;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');

  FListBox.DeleteFirst(10);

  Assert.AreEqual(0, FListBox.Items.Count);
end;


procedure TTestCubicListBox.TestDeleteFirst_EmptyList;
begin
  FListBox.DeleteFirst(5);
  Assert.AreEqual(0, FListBox.Items.Count);
end;


{ SwapItems Tests }

procedure TTestCubicListBox.TestSwapItems_SwapsStrings;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');
  FListBox.Items.Add('Third');

  FListBox.SwapItems(0, 2);

  Assert.AreEqual('Third', FListBox.Items[0]);
  Assert.AreEqual('Second', FListBox.Items[1]);
  Assert.AreEqual('First', FListBox.Items[2]);
end;


procedure TTestCubicListBox.TestSwapItems_SwapsObjects;
var
  Obj1, Obj2: TTestData;
begin
  Obj1:= TTestData.Create(100);
  Obj2:= TTestData.Create(200);

  FListBox.Items.AddObject('First', Obj1);
  FListBox.Items.AddObject('Second', Obj2);

  FListBox.SwapItems(0, 1);

  Assert.AreEqual('Second', FListBox.Items[0]);
  Assert.AreEqual('First', FListBox.Items[1]);
  Assert.AreEqual(200, TTestData(FListBox.Items.Objects[0]).Value);
  Assert.AreEqual(100, TTestData(FListBox.Items.Objects[1]).Value);

  Obj1.Free;
  Obj2.Free;
end;


{ Selection Tests }

procedure TTestCubicListBox.TestSelectedItem_ReturnsCorrectItem;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');
  FListBox.Items.Add('Third');

  FListBox.ItemIndex:= 1;
  FListBox.Selected[1]:= TRUE;

  Assert.AreEqual('Second', FListBox.SelectedItem);
end;


procedure TTestCubicListBox.TestSelectedItem_EmptyList;
begin
  Assert.AreEqual('', FListBox.SelectedItem);
end;


procedure TTestCubicListBox.TestSelectedItemI_ReturnsIndex;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');
  FListBox.Items.Add('Third');

  FListBox.Selected[2]:= TRUE;

  Assert.AreEqual(2, FListBox.SelectedItemI);
end;


procedure TTestCubicListBox.TestSelectedItemI_NoSelection;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');

  Assert.AreEqual(-1, FListBox.SelectedItemI);
end;


procedure TTestCubicListBox.TestSelectedItemForce_ForcesSelection;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');

  // No selection initially
  Assert.AreEqual('First', FListBox.SelectedItemForce);
  Assert.IsTrue(FListBox.Selected[0]);
end;


procedure TTestCubicListBox.TestSelectedItems_MultipleSelection;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');
  FListBox.Items.Add('Third');

  FListBox.Selected[0]:= TRUE;
  FListBox.Selected[2]:= TRUE;

  var Result:= FListBox.SelectedItems;
  Assert.IsTrue(Pos('First', Result) > 0);
  Assert.IsTrue(Pos('Third', Result) > 0);
  Assert.IsFalse(Pos('Second', Result) > 0);
end;


procedure TTestCubicListBox.TestSelCountEx_CountsSelected;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');
  FListBox.Items.Add('Third');

  FListBox.Selected[0]:= TRUE;
  FListBox.Selected[2]:= TRUE;

  Assert.AreEqual(2, FListBox.SelCountEx);
end;


procedure TTestCubicListBox.TestSelCountEx_NoSelection;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');

  Assert.AreEqual(0, FListBox.SelCountEx);
end;


{ Select methods }

procedure TTestCubicListBox.TestSelectItemSafe_ValidIndex;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');
  FListBox.Items.Add('Third');

  FListBox.SelectItemSafe(1);

  Assert.AreEqual(1, FListBox.ItemIndex);
  Assert.IsTrue(FListBox.Selected[1]);
end;


procedure TTestCubicListBox.TestSelectItemSafe_NegativeIndex;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');

  FListBox.SelectItemSafe(-5);

  Assert.AreEqual(0, FListBox.ItemIndex);
end;


procedure TTestCubicListBox.TestSelectItemSafe_OutOfBoundsIndex;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');

  FListBox.SelectItemSafe(100);

  Assert.AreEqual(1, FListBox.ItemIndex);  // Should select last item
end;


procedure TTestCubicListBox.TestSelectItemSafe_EmptyList;
begin
  // Should not crash
  FListBox.SelectItemSafe(5);
  Assert.AreEqual(-1, FListBox.ItemIndex);
end;


procedure TTestCubicListBox.TestSelectItem_ByObject;
var
  Obj: TTestData;
begin
  Obj:= TTestData.Create(42);

  FListBox.Items.Add('First');
  FListBox.Items.AddObject('Second', Obj);
  FListBox.Items.Add('Third');

  FListBox.SelectItem(Obj);

  Assert.AreEqual(1, FListBox.ItemIndex);
  Assert.IsTrue(FListBox.Selected[1]);

  Obj.Free;
end;


procedure TTestCubicListBox.TestSelectFirstItem;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');
  FListBox.Items.Add('Third');

  FListBox.SelectFirstItem;

  Assert.AreEqual(0, FListBox.ItemIndex);
  Assert.IsTrue(FListBox.Selected[0]);
end;


procedure TTestCubicListBox.TestSelectLastItem;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');
  FListBox.Items.Add('Third');

  FListBox.SelectLastItem;

  Assert.AreEqual(2, FListBox.ItemIndex);
  Assert.IsTrue(FListBox.Selected[2]);
end;


procedure TTestCubicListBox.TestSelectNext;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');
  FListBox.Items.Add('Third');

  FListBox.ItemIndex:= 0;
  FListBox.SelectNext;

  Assert.AreEqual(1, FListBox.ItemIndex);
  Assert.IsTrue(FListBox.Selected[1]);
end;


procedure TTestCubicListBox.TestDeselectAll;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');
  FListBox.Items.Add('Third');

  FListBox.Selected[0]:= TRUE;
  FListBox.Selected[1]:= TRUE;
  FListBox.Selected[2]:= TRUE;

  FListBox.DeselectAll;

  Assert.IsFalse(FListBox.Selected[0]);
  Assert.IsFalse(FListBox.Selected[1]);
  Assert.IsFalse(FListBox.Selected[2]);
end;


{ MoveUp/MoveDown Tests }

procedure TTestCubicListBox.TestMoveUp_MovesItem;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');
  FListBox.Items.Add('Third');

  FListBox.ItemIndex:= 2;
  FListBox.MoveUp;

  Assert.AreEqual('First', FListBox.Items[0]);
  Assert.AreEqual('Third', FListBox.Items[1]);
  Assert.AreEqual('Second', FListBox.Items[2]);
  Assert.AreEqual(1, FListBox.ItemIndex);
end;


procedure TTestCubicListBox.TestMoveUp_AtTop;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');

  FListBox.ItemIndex:= 0;
  FListBox.MoveUp;  // Should do nothing

  Assert.AreEqual('First', FListBox.Items[0]);
  Assert.AreEqual('Second', FListBox.Items[1]);
end;


procedure TTestCubicListBox.TestMoveDown_MovesItem;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');
  FListBox.Items.Add('Third');

  FListBox.ItemIndex:= 0;
  FListBox.MoveDown;

  Assert.AreEqual('Second', FListBox.Items[0]);
  Assert.AreEqual('First', FListBox.Items[1]);
  Assert.AreEqual('Third', FListBox.Items[2]);
  Assert.AreEqual(1, FListBox.ItemIndex);
end;


procedure TTestCubicListBox.TestMoveDown_AtBottom;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');

  FListBox.ItemIndex:= 1;
  FListBox.MoveDown;  // Should do nothing

  Assert.AreEqual('First', FListBox.Items[0]);
  Assert.AreEqual('Second', FListBox.Items[1]);
end;


procedure TTestCubicListBox.TestMoveUp_PreservesObjects;
var
  Obj1, Obj2: TTestData;
begin
  Obj1:= TTestData.Create(100);
  Obj2:= TTestData.Create(200);

  FListBox.Items.AddObject('First', Obj1);
  FListBox.Items.AddObject('Second', Obj2);

  FListBox.ItemIndex:= 1;
  FListBox.MoveUp;

  Assert.AreEqual('Second', FListBox.Items[0]);
  Assert.AreEqual(200, TTestData(FListBox.Items.Objects[0]).Value);
  Assert.AreEqual('First', FListBox.Items[1]);
  Assert.AreEqual(100, TTestData(FListBox.Items.Objects[1]).Value);

  Obj1.Free;
  Obj2.Free;
end;


{ Remove Tests }

procedure TTestCubicListBox.TestRemoveDuplicates_RemovesDupes;
begin
  FListBox.Items.Add('Apple');
  FListBox.Items.Add('Banana');
  FListBox.Items.Add('Apple');
  FListBox.Items.Add('Cherry');
  FListBox.Items.Add('banana');

  var Removed:= FListBox.RemoveDuplicates;

  { The first occurrence stays, in its place; the later copy is the one removed }
  Assert.AreEqual(2, Removed);
  Assert.AreEqual(3, FListBox.Items.Count);
  Assert.AreEqual('Apple',  FListBox.Items[0]);
  Assert.AreEqual('Banana', FListBox.Items[1]);
  Assert.AreEqual('Cherry', FListBox.Items[2]);
end;


procedure TTestCubicListBox.TestRemoveDuplicates_CaseInsensitive;
begin
  FListBox.Items.Add('Test');
  FListBox.Items.Add('TEST');
  FListBox.Items.Add('test');

  var Removed:= FListBox.RemoveDuplicates;

  { The first occurrence survives with its own spelling }
  Assert.AreEqual(2, Removed);
  Assert.AreEqual(1, FListBox.Items.Count);
  Assert.AreEqual('Test', FListBox.Items[0], 'The first spelling must survive');
end;


procedure TTestCubicListBox.TestRemoveDuplicates_NoDupes;
begin
  FListBox.Items.Add('Apple');
  FListBox.Items.Add('Banana');
  FListBox.Items.Add('Cherry');

  var Removed:= FListBox.RemoveDuplicates;

  Assert.AreEqual(0, Removed);
  Assert.AreEqual(3, FListBox.Items.Count);
end;


procedure TTestCubicListBox.TestRemoveEmptyLines_RemovesEmpty;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('');
  FListBox.Items.Add('Second');
  FListBox.Items.Add(' ');
  FListBox.Items.Add('Third');

  var Removed:= FListBox.RemoveEmptyLines;

  Assert.AreEqual(2, Removed);
  Assert.AreEqual(3, FListBox.Items.Count);
  Assert.AreEqual('First',  FListBox.Items[0]);
  Assert.AreEqual('Second', FListBox.Items[1]);
  Assert.AreEqual('Third',  FListBox.Items[2]);
end;


procedure TTestCubicListBox.TestRemoveEmptyLines_NoEmpty;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');

  var Removed:= FListBox.RemoveEmptyLines;

  Assert.AreEqual(0, Removed);
end;


procedure TTestCubicListBox.TestRemoveLongLines_RemovesLong;
begin
  FListBox.Items.Add('Short');
  FListBox.Items.Add('This is a very long line that exceeds the limit');
  FListBox.Items.Add('OK');

  var Removed:= FListBox.RemoveLongLines(10);

  Assert.AreEqual(1, Removed);
  Assert.AreEqual(2, FListBox.Items.Count);
  Assert.AreEqual('Short', FListBox.Items[0]);
  Assert.AreEqual('OK', FListBox.Items[1]);
end;


procedure TTestCubicListBox.TestTrim_TrimsWhitespace;
begin
  FListBox.Items.Add('  First  ');
  FListBox.Items.Add('Second');
  FListBox.Items.Add('  Third');

  FListBox.Trim;

  Assert.AreEqual('First', FListBox.Items[0]);
  Assert.AreEqual('Second', FListBox.Items[1]);
  Assert.AreEqual('Third', FListBox.Items[2]);
end;


{ FindItem Tests }

procedure TTestCubicListBox.TestFindItem_Found;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');
  FListBox.Items.Add('Third');

  Assert.AreEqual(1, FListBox.FindItem('Second'));
end;


procedure TTestCubicListBox.TestFindItem_NotFound;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');

  Assert.AreEqual(-1, FListBox.FindItem('NotThere'));
end;


procedure TTestCubicListBox.TestFindItem_CaseInsensitive;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');

  Assert.AreEqual(1, FListBox.FindItem('SECOND'));
  Assert.AreEqual(1, FListBox.FindItem('second'));
end;


{ MoveItemsTo Tests }

procedure TTestCubicListBox.TestMoveItemsTo_MovesItems;
var
  TargetListBox: TCubicListBox;
begin
  TargetListBox:= TCubicListBox.Create(FForm);
  TargetListBox.Parent:= FForm;
  try
    FListBox.Items.Add('First');
    FListBox.Items.Add('Second');
    FListBox.Items.Add('Third');

    FListBox.MoveItemsTo(TargetListBox, 2);

    Assert.AreEqual(1, FListBox.Items.Count);
    Assert.AreEqual('Third', FListBox.Items[0]);

    Assert.AreEqual(2, TargetListBox.Items.Count);
    Assert.AreEqual('First', TargetListBox.Items[0]);
    Assert.AreEqual('Second', TargetListBox.Items[1]);
  finally
    FreeAndNil(TargetListBox);
  end;
end;


procedure TTestCubicListBox.TestMoveItemsTo_PreservesObjects;
var
  TargetListBox: TCubicListBox;
  Obj1, Obj2: TTestData;
begin
  TargetListBox:= TCubicListBox.Create(FForm);
  TargetListBox.Parent:= FForm;

  Obj1:= TTestData.Create(100);
  Obj2:= TTestData.Create(200);

  try
    FListBox.Items.AddObject('First', Obj1);
    FListBox.Items.AddObject('Second', Obj2);

    FListBox.MoveItemsTo(TargetListBox, 1);

    Assert.AreEqual(1, TargetListBox.Items.Count);
    Assert.AreEqual('First', TargetListBox.Items[0]);
    Assert.AreEqual(100, TTestData(TargetListBox.Items.Objects[0]).Value);
  finally
    FreeAndNil(TargetListBox);
    Obj1.Free;
    Obj2.Free;
  end;
end;


procedure TTestCubicListBox.TestMoveItemsTo_ZeroCount;
var
  TargetListBox: TCubicListBox;
begin
  TargetListBox:= TCubicListBox.Create(FForm);
  TargetListBox.Parent:= FForm;
  try
    FListBox.Items.Add('First');
    FListBox.Items.Add('Second');

    FListBox.MoveItemsTo(TargetListBox, 0);

    Assert.AreEqual(2, FListBox.Items.Count);
    Assert.AreEqual(0, TargetListBox.Items.Count);
  finally
    FreeAndNil(TargetListBox);
  end;
end;


procedure TTestCubicListBox.TestMoveItemsTo_MoreThanAvailable;
var
  TargetListBox: TCubicListBox;
begin
  TargetListBox:= TCubicListBox.Create(FForm);
  TargetListBox.Parent:= FForm;
  try
    FListBox.Items.Add('First');
    FListBox.Items.Add('Second');

    FListBox.MoveItemsTo(TargetListBox, 10);

    Assert.AreEqual(0, FListBox.Items.Count);
    Assert.AreEqual(2, TargetListBox.Items.Count);
  finally
    FreeAndNil(TargetListBox);
  end;
end;


{ DeleteSelected Tests }

procedure TTestCubicListBox.TestDeleteSelected_DeletesSelected;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');
  FListBox.Items.Add('Third');

  FListBox.Selected[1]:= TRUE;
  FListBox.DeleteSelected;

  Assert.AreEqual(2, FListBox.Items.Count);
  Assert.AreEqual('First', FListBox.Items[0]);
  Assert.AreEqual('Third', FListBox.Items[1]);
end;


procedure TTestCubicListBox.TestDeleteSelected_FreesObjects;
var
  FreeLog: TStringList;
  FirstObj: TFreeSpy;
begin
  FreeLog:= TStringList.Create;
  FirstObj:= TFreeSpy.Create(FreeLog, 'First');   { Not selected: freed below by the test }
  try
    FListBox.Items.AddObject('First', FirstObj);
    FListBox.Items.AddObject('Second', TFreeSpy.Create(FreeLog, 'Second'));
    FListBox.Items.Add('Third');

    FListBox.Selected[1]:= TRUE;
    FListBox.DeleteSelected(TRUE);  // FreeObject = TRUE

    Assert.AreEqual(2, FListBox.Items.Count);
    Assert.AreEqual('Second', FreeLog.CommaText, 'DeleteSelected(TRUE) must free the object of the deleted item, and only that one');
  finally
    FreeAndNil(FirstObj);
    FreeAndNil(FreeLog);
  end;
end;


procedure TTestCubicListBox.TestDeleteSelected_MultipleSelected;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');
  FListBox.Items.Add('Third');
  FListBox.Items.Add('Fourth');

  FListBox.Selected[1]:= TRUE;
  FListBox.Selected[3]:= TRUE;
  FListBox.DeleteSelected;

  Assert.AreEqual(2, FListBox.Items.Count);
  Assert.AreEqual('First', FListBox.Items[0]);
  Assert.AreEqual('Third', FListBox.Items[1]);
end;


{ I/O Tests }

procedure TTestCubicListBox.TestLoadFromFile_NonExistent;
begin
  // Should not crash when file doesn't exist
  FListBox.LoadFromFile('C:\NonExistentFile_12345.txt');
  Assert.AreEqual(0, FListBox.Items.Count);
end;


{ AddLimit Tests }

procedure TTestCubicListBox.TestAddLimit_LimitsItems;
var
  Rows, FirstKept: Integer;
begin
  for var i:= 1 to 20 do
    FListBox.AddLimit('Item ' + IntToStr(i));

  { The number of whole rows the client area holds, read from the VCL and not from VisibleItems.
    For a lbStandard list with a handle, ItemHeight is the height Windows gives a row, not the 20 set in Setup
    (c:\Delphi\Delphi 13\source\vcl\Vcl.StdCtrls.pas:7594-7604). }
  Assert.IsTrue(FListBox.ItemHeight > 0, 'Test prerequisite: the rows must have a height');
  Rows:= FListBox.ClientHeight div FListBox.ItemHeight;
  Assert.IsTrue((Rows > 1) AND (Rows < 20), 'Test prerequisite: 20 lines must not fit, so AddLimit must drop some. Rows=' + IntToStr(Rows));

  { After each AddLimit the list holds at most the rows the client area shows, so after 20 lines it is full and ends with the newest line }
  Assert.AreEqual(Rows, FListBox.Items.Count, 'AddLimit must keep exactly as many lines as the client area shows');
  FirstKept:= 20 - Rows + 1;
  for var i:= 0 to FListBox.Items.Count - 1 do
    Assert.AreEqual('Item ' + IntToStr(FirstKept + i), FListBox.Items[i], 'The oldest lines are dropped, the newest are kept in order');
  Assert.AreEqual('Item 20', FListBox.Items[FListBox.Items.Count - 1], 'The newest line must be the last one');
end;


{ NeedScrollBar Tests }

{ The expected width comes from a bitmap canvas with the same font, not from the control }
procedure TTestCubicListBox.TestNeedScrollBar_MeasuresWithFontOfControl;
const
  Item = 'A long line of text';
var
  BMP: TBitmap;
  SmallWidth, BigWidth: Integer;
begin
  BMP:= TBitmap.Create;
  try
    SmallWidth:= BMP.Canvas.TextWidth(Item);
    FListBox.Font.Height:= -60;
    BMP.Canvas.Font:= FListBox.Font;
    BigWidth:= BMP.Canvas.TextWidth(Item);
  finally
    FreeAndNil(BMP);
  end;
  Assert.IsTrue(BigWidth > 2 * SmallWidth, 'Test prerequisite: the font of the control must be much bigger than the default font of a canvas');

  FListBox.Items.Add(Item);
  FListBox.NeedScrollBar;

  Assert.IsTrue(FListBox.ScrollWidth >= BigWidth, 'The scroll width must hold the item in the font of the control. ScrollWidth: ' + IntToStr(FListBox.ScrollWidth) + ', item: ' + IntToStr(BigWidth));
end;




{ MultiSelect is on by default }
procedure TTestCubicListBox.TestMoveUp_MultiSelect_KeepsSelection;
begin
  FListBox.Items.Add('First');
  FListBox.Items.Add('Second');
  FListBox.Items.Add('Third');
  FListBox.Selected[2]:= TRUE;
  FListBox.ItemIndex:= 2;

  FListBox.MoveUp;

  Assert.AreEqual('Third', FListBox.Items[1], 'Test prerequisite: the item moved');
  Assert.IsTrue (FListBox.Selected[1], 'The moved item must stay selected');
  Assert.IsFalse(FListBox.Selected[2], 'The other item was not selected');
  Assert.AreEqual(1, FListBox.ItemIndex, 'The focus rectangle follows the moved item');
end;




{ TTestLightDownSearch }

procedure TTestLightDownSearch.Setup;
var
  Words: TStringList;
begin
  FEndSearchObj:= nil;
  FEndSearchCount:= 0;
  FObjBig  := TTestData.Create(1);
  FObjQueen:= TTestData.Create(2);

  FForm:= TForm.Create(nil);
  FForm.Width:= 400;
  FForm.Height:= 400;

  FSearch:= TLightDownSearch.Create(FForm);
  FSearch.Parent:= FForm;
  FSearch.OnEndSearch:= EndSearchHandler;

  Words:= TStringList.Create;
  try
    Words.Add('Abba');
    Words.AddObject('Big Queen', FObjBig);
    Words.AddObject('Queen', FObjQueen);
    FSearch.PopulateDictionary(Words);
  finally
    FreeAndNil(Words);
  end;
end;


procedure TTestLightDownSearch.TearDown;
begin
  FreeAndNil(FSearch);
  FreeAndNil(FForm);
  FreeAndNil(FObjBig);
  FreeAndNil(FObjQueen);
end;


procedure TTestLightDownSearch.EndSearchHandler(Sender: TObject; SelectedItem: TObject);
begin
  Inc(FEndSearchCount);
  FEndSearchObj:= SelectedItem;
end;


{ The control puts its list on the form when the user types }
function TTestLightDownSearch.dropDownList: TCubicListBox;
var
  i: Integer;
begin
  for i:= 0 to FForm.ControlCount - 1 do
    if FForm.Controls[i] is TCubicListBox
    then EXIT(TCubicListBox(FForm.Controls[i]));
  Result:= nil;
  Assert.Fail('Test prerequisite: the drop-down list must be on the form');
end;


procedure TTestLightDownSearch.TestSelection_BeforeTyping;
begin
  Assert.IsNull(FSearch.SelectedObject, 'Nothing is selected before the list was opened');
  Assert.AreEqual('', FSearch.SelectedString);
end;


{ The user tabs into the control and presses Down before typing anything }
procedure TTestLightDownSearch.TestArrowDown_BeforeTyping;
var
  Key: Word;
begin
  Key:= VK_DOWN;
  TLightDownSearchAccess(FSearch).KeyDown(Key, []);
  Assert.AreEqual(3, dropDownList.Items.Count, 'The list must offer all words');
  Assert.IsTrue(FSearch.Text <> '', 'The arrow must put a word into the box');
  Assert.AreEqual(string(FSearch.Text), FSearch.SelectedString, 'The word in the box must be the selected one');
end;


procedure TTestLightDownSearch.TestEscape_BeforeTyping;
var
  Key: Word;
begin
  Key:= VK_ESCAPE;
  TLightDownSearchAccess(FSearch).KeyDown(Key, []);
  Assert.AreEqual(0, Integer(Key), 'The control handles Escape');
  Assert.AreEqual('', string(FSearch.Text));
end;


procedure TTestLightDownSearch.TestTextBeforeParent;
var
  Search: TLightDownSearch;
begin
  Search:= TLightDownSearch.Create(nil);
  try
    Search.Text:= 'Queen';
    Assert.AreEqual('Queen', string(Search.Text));
    Assert.IsNull(Search.SelectedObject);
  finally
    FreeAndNil(Search);
  end;
end;


{ Both 'Big Queen' and 'Queen' contain the text. The user clicks the second one. }
procedure TTestLightDownSearch.TestClickSecondItem_ReturnsItsObject;
var
  List: TCubicListBox;
begin
  FSearch.Text:= 'que';
  List:= dropDownList;
  Assert.AreEqual(2, List.Items.Count, 'Test prerequisite: two words contain the text');
  Assert.AreEqual('Queen', List.Items[1], 'Test prerequisite: the second word');

  { What the VCL does for a mouse click on the item }
  List.ItemIndex:= 1;
  List.OnClick(List);

  Assert.AreEqual(1, FEndSearchCount, 'OnEndSearch must fire once');
  Assert.AreEqual('Queen', string(FSearch.Text));
  Assert.IsTrue(FEndSearchObj = FObjQueen, 'OnEndSearch must give the object of the clicked item');
  Assert.IsTrue(FSearch.SelectedObject = FObjQueen, 'SelectedObject must be the object of the clicked item');
  Assert.AreEqual('Queen', FSearch.SelectedString);
end;


procedure TTestLightDownSearch.TestExactText_SelectsThatItem;
begin
  FSearch.Text:= 'Queen';
  Assert.AreEqual(2, dropDownList.Items.Count, 'Test prerequisite: two words contain the text');
  Assert.AreEqual('Queen', FSearch.SelectedString, 'The word equal to the text must be selected, not the first word that contains it');

  FSearch.Text:= 'que';
  Assert.AreEqual('Big Queen', FSearch.SelectedString, 'No word is equal to the text: the first match is selected');
end;




{ The arrows reached 'Queen', then the user clicked 'Abba'. The next Down goes to the item below 'Abba'. }
procedure TTestLightDownSearch.TestArrowAfterClick_StartsAtClickedItem;
var
  Key: Word;
  List: TCubicListBox;
begin
  Key:= VK_DOWN;
  TLightDownSearchAccess(FSearch).KeyDown(Key, []);
  Key:= VK_DOWN;
  TLightDownSearchAccess(FSearch).KeyDown(Key, []);
  Assert.AreEqual('Queen', string(FSearch.Text), 'Test prerequisite: the arrows went from the first to the third word');

  List:= dropDownList;
  List.ItemIndex:= 0;
  List.OnClick(List);
  Assert.AreEqual('Abba', string(FSearch.Text), 'Test prerequisite: the click');

  Key:= VK_DOWN;
  TLightDownSearchAccess(FSearch).KeyDown(Key, []);
  Assert.AreEqual('Big Queen', string(FSearch.Text));
end;


{ The control does not have the focus, so nothing would close the list again }
procedure TTestLightDownSearch.TestTextSetByCode_ListStaysClosed;
begin
  FSearch.Text:= 'que';
  Assert.AreEqual(2, dropDownList.Items.Count, 'The list is filtered');
  Assert.IsFalse(dropDownList.Visible, 'The list must not open');
end;




{ TTestLightFileLists }

procedure TTestLightFileLists.Setup;
begin
  FOldCurDir:= GetCurrentDir;      { TFileListBox.SetDirectory changes the current folder of the process }
  FRunFolder:= NewRunFolder(FileListPrefix);
  makeFile('a.txt');
  makeFile('b.txt');
  makeFile('c.txt');

  FForm:= TForm.Create(nil);
  FFileList:= TLightFileList.Create(FForm);
  FFileList.Parent:= FForm;
  FFileList.Directory:= FRunFolder;
end;


procedure TTestLightFileLists.TearDown;
begin
  FreeAndNil(FFileList);
  FreeAndNil(FForm);
  SetCurrentDir(FOldCurDir);       { Windows does not delete the current folder of a process }
  DeleteRunFolder(FRunFolder, FileListPrefix);
  FRunFolder:= '';
end;


procedure TTestLightFileLists.makeFile(CONST ShortName: string);
begin
  TFile.WriteAllText(FRunFolder + ShortName, 'x');
end;


procedure TTestLightFileLists.TestMask_BeforeParent;
var
  List: TLightFileList;
begin
  List:= TLightFileList.Create(nil);
  try
    List.Mask:= '*.txt';
    Assert.AreEqual('*.txt', List.Mask);
    Assert.IsFalse(List.HandleAllocated, 'Setting the mask must not create the window');
  finally
    FreeAndNil(List);
  end;
end;


procedure TTestLightFileLists.TestUpdate_KeepsSelectedFile;
begin
  Assert.AreEqual(3, FFileList.Items.Count, 'Test prerequisite: the three files');
  FFileList.SelectItem('b.txt');
  Assert.AreEqual(1, FFileList.ItemIndex, 'Test prerequisite: b.txt is the second file');

  makeFile('a0.txt');
  FFileList.Update;

  Assert.AreEqual(4, FFileList.Items.Count, 'Update must read the folder again');
  Assert.AreEqual('b.txt', FFileList.SelectedItem, 'The same file must stay selected');
end;


procedure TTestLightFileLists.TestDeleteSelectedAndFocus_NoSelection;
begin
  FFileList.ItemIndex:= -1;
  FFileList.DeleteSelectedAndFocus;
  Assert.AreEqual(3, FFileList.Items.Count, 'Nothing is selected, so nothing goes');
end;


procedure TTestLightFileLists.TestDeleteSelectedAndFocus_SelectsNextItem;
begin
  FFileList.SelectItem('b.txt');
  FFileList.DeleteSelectedAndFocus;
  Assert.AreEqual(2, FFileList.Items.Count);
  Assert.AreEqual('c.txt', FFileList.SelectedItem, 'The next file must be selected');
  Assert.IsTrue(FileExists(FRunFolder + 'b.txt'), 'DeleteSelectedAndFocus removes the item only, never the file');
end;


{ The VCL sends CM_HINTSHOW right before it shows a hint. HintStr then holds the Hint of the control }
procedure TTestLightFileLists.TestHintShow_FileUnderMouse;
var
  Info: Vcl.Controls.THintInfo;      { Vcl.Forms has a deprecated type with this name }
begin
  FFileList.Hint:= FormHint;

  Info:= Default(Vcl.Controls.THintInfo);
  Info.HintStr:= FormHint;
  Info.CursorPos:= Point(5, 5);
  FFileList.Perform(CM_HINTSHOW, 0, LPARAM(@Info));
  Assert.AreEqual('a.txt', Info.HintStr, 'Over a file the hint is the name of the file');

  Info:= Default(Vcl.Controls.THintInfo);
  Info.HintStr:= FormHint;
  Info.CursorPos:= Point(5, FFileList.ItemHeight * FFileList.Items.Count + 5);
  FFileList.Perform(CM_HINTSHOW, 0, LPARAM(@Info));
  Assert.AreEqual(FormHint, Info.HintStr, 'Below the last file the control shows its own hint');
  Assert.AreEqual(FormHint, FFileList.Hint, 'The property never changes');
end;


procedure TTestLightFileLists.TestDirListBox_ShowHiddenBeforeParent;
var
  List: TLightDirListBox;
begin
  List:= TLightDirListBox.Create(nil);
  try
    List.ShowHidden:= FALSE;
    List.ShowSystem:= FALSE;
    Assert.IsFalse(List.ShowHidden);
    Assert.IsFalse(List.ShowSystem);
    Assert.IsFalse(List.HandleAllocated, 'The two properties must not create the window');
  finally
    FreeAndNil(List);
  end;
end;




{ TTestLightFileListDelete }

procedure TTestLightFileListDelete.Setup;
var
  c: Char;
begin
  FSelectInHandler:= '';
  FBeforeCount:= 0;
  FAfterCount:= 0;
  FOldCurDir:= GetCurrentDir;      { TFileListBox.SetDirectory changes the current folder of the process }
  FRunFolder:= NewDeleteTestFolder(FileListDeletePrefix);
  for c:= 'a' to 'd' do
    TFile.WriteAllText(FRunFolder + c + '.txt', 'x');

  FForm:= TForm.Create(nil);
  FFileList:= TAskedFileList.Create(FForm);
  FFileList.Parent:= FForm;
  FFileList.DelShowConfirm:= FALSE;
  FFileList.OnBeforeDelete:= BeforeDeleteHandler;
  FFileList.OnAfterDelete := AfterDeleteHandler;
  FFileList.Directory:= FRunFolder;
  Assert.AreEqual('a b c d', inList, 'Test prerequisite: the list shows the four files of this run and no other');
end;


procedure TTestLightFileListDelete.TearDown;
begin
  FreeAndNil(FFileList);
  FreeAndNil(FForm);
  SetCurrentDir(FOldCurDir);       { Windows does not delete the current folder of a process }
  DeleteDeleteTestFolder(FRunFolder, FileListDeletePrefix);
  FRunFolder:= '';
end;


function TAskedFileList.confirmDelete(CONST Question: string): Boolean;
begin
  Inc(AskCount);
  LastQuestion:= Question;
  Result:= Answer;
end;


{ Turns MultiSelect on and selects the files at Positions. The last one gets the focus rectangle }
procedure TTestLightFileListDelete.selectMany(CONST Positions: array of Integer);
var
  Pos: Integer;
begin
  FFileList.MultiSelect:= TRUE;
  FFileList.HandleNeeded;          { MultiSelect destroys the window, and on a form that is not shown the VCL does not create it again }
  Assert.AreEqual('a b c d', inList, 'Test prerequisite: the four files');
  for Pos in Positions do
    FFileList.Selected[Pos]:= TRUE;
  Assert.AreEqual(Positions[High(Positions)], FFileList.ItemIndex, 'Test prerequisite: the focus rectangle');
end;


{ The user releases the Delete key }
procedure TTestLightFileListDelete.pressDelete;
var
  Key: Word;
begin
  Key:= VK_DELETE;
  FFileList.KeyUp(Key, []);
end;


procedure TTestLightFileListDelete.BeforeDeleteHandler(Sender: TObject);
begin
  Inc(FBeforeCount);
  if FSelectInHandler <> ''
  then FFileList.SelectItem(FSelectInHandler);
end;


procedure TTestLightFileListDelete.AfterDeleteHandler(Sender: TObject);
begin
  Inc(FAfterCount);
end;


{ The files that are still in the folder, as 'a b c d' }
function TTestLightFileListDelete.onDisk: string;
var
  c: Char;
begin
  Result:= '';
  for c:= 'a' to 'd' do
    if FileExists(FRunFolder + c + '.txt')
    then Result:= Result + ' ' + c;
  Result:= Trim(Result);
end;


{ The files that the control shows, in the same form }
function TTestLightFileListDelete.inList: string;
var
  i: Integer;
begin
  Result:= '';
  for i:= 0 to FFileList.Items.Count - 1 do
    Result:= Result + ' ' + ChangeFileExt(FFileList.Items[i], '');
  Result:= Trim(Result);
end;


{ The files that are selected in the control, in the same form }
function TTestLightFileListDelete.selectedOnes: string;
var
  i: Integer;
begin
  Result:= '';
  for i:= 0 to FFileList.Items.Count - 1 do
    if FFileList.Selected[i]
    then Result:= Result + ' ' + ChangeFileExt(FFileList.Items[i], '');
  Result:= Trim(Result);
end;


procedure TTestLightFileListDelete.TestSingleSelect;
begin
  FFileList.SelectItem('b.txt');
  FFileList.DeleteCurrentFile;

  Assert.AreEqual('a c d', onDisk, 'Only the selected file is deleted');
  Assert.AreEqual('a c d', inList);
  Assert.AreEqual('c', selectedOnes, 'The next file is selected');
  Assert.AreEqual(1, FAfterCount, 'OnAfterDelete');
end;


procedure TTestLightFileListDelete.TestLastFile;
begin
  FFileList.SelectItem('d.txt');
  FFileList.DeleteCurrentFile;

  Assert.AreEqual('a b c', onDisk);
  Assert.AreEqual('a b c', inList);
  Assert.AreEqual('c', selectedOnes, 'There is no next file, so the one above is selected');
end;


{ a, b and c are selected, the focus rectangle is on c. d was never selected, so no call may delete it. }
procedure TTestLightFileListDelete.TestMultiSelect_OnlyFocusedFile;
begin
  FFileList.MultiSelect:= TRUE;
  FFileList.HandleNeeded;          { MultiSelect destroys the window, and on a form that is not shown the VCL does not create it again }
  Assert.AreEqual('a b c d', inList, 'Test prerequisite: the four files');
  FFileList.Selected[0]:= TRUE;
  FFileList.Selected[1]:= TRUE;
  FFileList.Selected[2]:= TRUE;
  Assert.AreEqual(2, FFileList.ItemIndex, 'Test prerequisite: the focus rectangle is on c.txt');

  FFileList.DeleteCurrentFile;
  Assert.AreEqual('a b d', onDisk, 'Only the file with the focus rectangle is deleted');
  Assert.AreEqual('a b d', inList, 'The files that are still on disk stay in the list');
  Assert.AreEqual('a b', selectedOnes, 'The other selected files stay selected, the next file does not become selected');
  Assert.AreEqual(0, FFileList.ItemIndex, 'The focus rectangle goes to the first file that is still selected');

  FFileList.DeleteCurrentFile;
  FFileList.DeleteCurrentFile;
  Assert.AreEqual('d', onDisk, 'Three calls remove the three selected files');
  Assert.AreEqual('d', inList);
end;


{ The program moves the selection to a.txt in OnBeforeDelete }
procedure TTestLightFileListDelete.TestHandlerSelectsOtherFile;
begin
  FFileList.SelectItem('c.txt');
  FSelectInHandler:= 'a.txt';
  FFileList.DeleteCurrentFile;

  Assert.AreEqual('b c d', onDisk, 'The file that is selected after the event is deleted');
  Assert.AreEqual('b c d', inList, 'The same file goes from the list');
  Assert.AreEqual('b', selectedOnes, 'The file below the deleted one is selected');
end;


procedure TTestLightFileListDelete.TestDeleteKey_DeletesAllSelected;
begin
  selectMany([0, 1, 3]);
  pressDelete;

  Assert.AreEqual('c', onDisk, 'One press of Delete recycles every selected file');
  Assert.AreEqual('c', inList);
  Assert.AreEqual('c', selectedOnes, 'The file that is left gets the selection');
  Assert.AreEqual(1, FBeforeCount, 'OnBeforeDelete runs once');
  Assert.AreEqual(1, FAfterCount,  'OnAfterDelete runs once');
  Assert.AreEqual(0, FFileList.AskCount, 'DelShowConfirm is off: no question');
end;


procedure TTestLightFileListDelete.TestDeleteKey_AsksOnceWithTheNumber;
begin
  FFileList.DelShowConfirm:= TRUE;
  FFileList.Answer:= TRUE;
  selectMany([0, 1, 3]);
  pressDelete;

  Assert.AreEqual(1, FFileList.AskCount, 'One question for all files');
  Assert.IsTrue(Pos('3', FFileList.LastQuestion) > 0, 'The question names the number of files. Got: ' + FFileList.LastQuestion);
  Assert.IsTrue(Pos('Recycle Bin', FFileList.LastQuestion) > 0, 'The question says where the files go. Got: ' + FFileList.LastQuestion);
  Assert.AreEqual('c', onDisk);
end;


procedure TTestLightFileListDelete.TestDeleteKey_AnswerNo;
begin
  FFileList.DelShowConfirm:= TRUE;
  FFileList.Answer:= FALSE;
  selectMany([0, 1]);
  pressDelete;

  Assert.AreEqual(1, FFileList.AskCount, 'The user was asked');
  Assert.AreEqual('a b c d', onDisk, 'The answer No deletes nothing');
  Assert.AreEqual('a b c d', inList);
  Assert.AreEqual('a b', selectedOnes, 'The selection stays');
  Assert.AreEqual(0, FAfterCount, 'Nothing was deleted, so no OnAfterDelete');
end;


{ Ctrl+click on a selected file deselects it, and the focus rectangle stays on it. b is selected, d has the focus rectangle }
procedure TTestLightFileListDelete.TestDeleteKey_SelectedFileWithoutFocus;
begin
  selectMany([1, 3]);
  FFileList.Selected[3]:= FALSE;
  Assert.AreEqual('b', selectedOnes, 'Test prerequisite');
  Assert.AreEqual(3, FFileList.ItemIndex, 'Test prerequisite: the focus rectangle is on d.txt');
  pressDelete;

  Assert.AreEqual('a c d', onDisk, 'The selected file is deleted, not the one with the focus rectangle');
  Assert.AreEqual('a c d', inList);
  Assert.AreEqual('c', selectedOnes, 'The file below the deleted one is selected');
end;


procedure TTestLightFileListDelete.TestDeleteKey_LastFiles;
begin
  selectMany([2, 3]);
  pressDelete;

  Assert.AreEqual('a b', onDisk);
  Assert.AreEqual('b', selectedOnes, 'There is no file below, so the last one is selected');
end;




{ TTestDfmDefaults }

procedure TTestDfmDefaults.Setup;
begin
  FForm:= TForm.Create(nil);
end;


procedure TTestDfmDefaults.TearDown;
begin
  FreeAndNil(FForm);               { Frees the controls too }
end;


function TTestDfmDefaults.newMemo: TLightMemo;
begin
  Result:= TLightMemo.Create(FForm);
  Result.Parent:= FForm;
end;


function TTestDfmDefaults.newCombo: TLightComboBox;
begin
  Result:= TLightComboBox.Create(FForm);
  Result.Parent:= FForm;
end;


function TTestDfmDefaults.newSearch: TLightDownSearch;
begin
  Result:= TLightDownSearch.Create(FForm);
  Result.Parent:= FForm;
end;


{ The text that the IDE writes into the DFM for this control }
function TTestDfmDefaults.dfmText(Component: TComponent): string;
var
  Bin: TMemoryStream;
  Txt: TStringStream;
begin
  Bin:= TMemoryStream.Create;
  try
    Txt:= TStringStream.Create;
    try
      Bin.WriteComponent(Component);
      Bin.Position:= 0;
      ObjectBinaryToText(Bin, Txt);
      Result:= Txt.DataString;
    finally
      FreeAndNil(Txt);
    end;
  finally
    FreeAndNil(Bin);
  end;
end;


{ Loads the control from DFM text, as a form does: after its constructor }
procedure TTestDfmDefaults.readDfm(Component: TComponent; CONST aText: string);
var
  Bin: TMemoryStream;
  Txt: TStringStream;
begin
  Bin:= TMemoryStream.Create;
  try
    Txt:= TStringStream.Create(aText);
    try
      ObjectTextToBinary(Txt, Bin);
      Bin.Position:= 0;
      Bin.ReadComponent(Component);
    finally
      FreeAndNil(Txt);
    end;
  finally
    FreeAndNil(Bin);
  end;
end;


procedure TTestDfmDefaults.TestOldDfm_WithoutTheLine;
var
  Memo: TLightMemo;
  Combo: TLightComboBox;
  Search: TLightDownSearch;
begin
  Memo:= newMemo;
  readDfm(Memo, 'object mmo: TLightMemo'#13#10'  Tag = 7'#13#10'end'#13#10);
  Assert.AreEqual(7, Integer(Memo.Tag), 'Test prerequisite: the text was loaded');
  Assert.IsFalse(Memo.HideSelection, 'TLightMemo loads the value of the constructor');

  Combo:= newCombo;
  readDfm(Combo, 'object cmb: TLightComboBox'#13#10'  Tag = 7'#13#10'end'#13#10);
  Assert.AreEqual(7, Integer(Combo.Tag), 'Test prerequisite: the text was loaded');
  Assert.IsTrue(Combo.Style = csOwnerDrawFixed, 'TLightComboBox loads the value of the constructor');

  Search:= newSearch;
  readDfm(Search, 'object sbx: TLightDownSearch'#13#10'  Tag = 7'#13#10'end'#13#10);
  Assert.AreEqual(7, Integer(Search.Tag), 'Test prerequisite: the text was loaded');
  Assert.IsTrue(Search.AlignWithMargins, 'TLightDownSearch loads the value of the constructor');
end;


{ The old DFM files hold these three lines: the values that the constructors set were not the default then }
procedure TTestDfmDefaults.TestOldDfm_WithTheLine;
var
  Memo: TLightMemo;
  Combo: TLightComboBox;
  Search: TLightDownSearch;
begin
  Memo:= newMemo;
  Memo.HideSelection:= TRUE;
  readDfm(Memo, 'object mmo: TLightMemo'#13#10'  HideSelection = False'#13#10'end'#13#10);
  Assert.IsFalse(Memo.HideSelection);

  Combo:= newCombo;
  Combo.Style:= csDropDown;
  readDfm(Combo, 'object cmb: TLightComboBox'#13#10'  Style = csOwnerDrawFixed'#13#10'end'#13#10);
  Assert.IsTrue(Combo.Style = csOwnerDrawFixed);

  Search:= newSearch;
  Search.AlignWithMargins:= FALSE;
  readDfm(Search, 'object sbx: TLightDownSearch'#13#10'  AlignWithMargins = True'#13#10'end'#13#10);
  Assert.IsTrue(Search.AlignWithMargins);
end;


procedure TTestDfmDefaults.TestMemo_HideSelectionIsSaved;
var
  Designed, Loaded: TLightMemo;
begin
  Designed:= newMemo;
  Designed.HideSelection:= TRUE;
  Loaded:= newMemo;
  readDfm(Loaded, dfmText(Designed));
  Assert.IsTrue(Loaded.HideSelection, 'TRUE chosen in the IDE');
end;


procedure TTestDfmDefaults.TestComboBox_StyleIsSaved;
var
  Designed, Loaded: TLightComboBox;
begin
  Designed:= newCombo;
  Designed.Style:= csDropDown;
  Loaded:= newCombo;
  readDfm(Loaded, dfmText(Designed));
  Assert.IsTrue(Loaded.Style = csDropDown, 'csDropDown chosen in the IDE');
end;


procedure TTestDfmDefaults.TestDownSearch_AlignWithMarginsIsSaved;
var
  Designed, Loaded: TLightDownSearch;
begin
  Designed:= newSearch;
  Designed.AlignWithMargins:= FALSE;
  Loaded:= newSearch;
  readDfm(Loaded, dfmText(Designed));
  Assert.IsFalse(Loaded.AlignWithMargins, 'FALSE chosen in the IDE');
end;




{ TTestLightComboBox }

procedure TTestLightComboBox.Setup;
begin
  FDrawCount:= 0;
  FForm:= TForm.Create(nil);
  FCombo:= TLightComboBox.Create(FForm);
  FCombo.Parent:= FForm;
  FCombo.Items.Add('First');
end;


procedure TTestLightComboBox.TearDown;
begin
  FreeAndNil(FCombo);
  FreeAndNil(FForm);
end;


procedure TTestLightComboBox.DrawItemHandler(Control: TWinControl; Index: Integer; Rect: TRect; State: TOwnerDrawState);
begin
  Inc(FDrawCount);
end;


procedure TTestLightComboBox.TestDrawItem_CallsOnDrawItem;
begin
  FCombo.OnDrawItem:= DrawItemHandler;
  FCombo.DrawItem(0, Rect(0, 0, 50, 20), []);
  Assert.AreEqual(1, FDrawCount, 'The program draws the item in OnDrawItem');
end;




{ TTestCubicValueListEditor }

procedure TTestCubicValueListEditor.Setup;
begin
  FRunFolder:= NewRunFolder(ValueEditPrefix);
  FForm:= TForm.Create(nil);
  FEditor:= TCubicValueListEditor.Create(FForm);
  FEditor.Parent:= FForm;
  FEditor.InsertRow('key1', 'value1', TRUE);
  FEditor.InsertRow('key2', 'value2', TRUE);
end;


procedure TTestCubicValueListEditor.TearDown;
begin
  FreeAndNil(FEditor);
  FreeAndNil(FForm);
  DeleteRunFolder(FRunFolder, ValueEditPrefix);
  FRunFolder:= '';
end;


procedure TTestCubicValueListEditor.TestSaveLoad_RoundTrip;
var
  FileName: string;
begin
  FileName:= FRunFolder + 'table.txt';
  FEditor.SaveToFile(FileName);
  FEditor.ClearAllRows;
  Assert.AreEqual('', FEditor.Cells[0, 1], 'Test prerequisite: the table is empty');

  FEditor.LoadFromFile(FileName);

  Assert.AreEqual(3, FEditor.RowCount, 'The header and two rows');
  Assert.AreEqual('key1',   FEditor.Cells[0, 1]);
  Assert.AreEqual('value1', FEditor.Cells[1, 1]);
  Assert.AreEqual('key2',   FEditor.Cells[0, 2]);
  Assert.AreEqual('value2', FEditor.Cells[1, 2]);
end;


procedure TTestCubicValueListEditor.TestLoad_DuplicateKeysWithKeyUnique;
var
  FileName: string;
begin
  FileName:= FRunFolder + 'duplicates.txt';
  FEditor.Cells[0, 2]:= 'key1';    { keyUnique is off by default, so two rows may hold the same key }
  FEditor.SaveToFile(FileName);

  FEditor.ClearAllRows;
  FEditor.KeyOptions:= [keyUnique];
  FEditor.LoadFromFile(FileName);

  Assert.AreEqual('key1',   FEditor.Cells[0, 1]);
  Assert.AreEqual('key1',   FEditor.Cells[0, 2]);
  Assert.AreEqual('value2', FEditor.Cells[1, 2]);
  Assert.IsTrue(FEditor.KeyOptions = [keyUnique], 'The options must be restored');
end;


procedure TTestCubicValueListEditor.TestLoad_MissingFileKeepsRows;
begin
  Assert.WillRaise(
    procedure
    begin
      FEditor.LoadFromFile(FRunFolder + 'missing.txt');
    end);
  Assert.AreEqual(3, FEditor.RowCount, 'The rows must stay when the file cannot be read');
  Assert.AreEqual('key1',   FEditor.Cells[0, 1]);
  Assert.AreEqual('value2', FEditor.Cells[1, 2]);
end;


procedure TTestCubicValueListEditor.TestLoad_DamagedFileKeepsRows;
begin
  { The first line promises five rows, the file holds one }
  TFile.WriteAllText(FRunFolder + 'damaged.txt', '5'#13#10'2'#13#10'key'#13#10'value'#13#10);
  Assert.WillRaise(
    procedure
    begin
      FEditor.LoadFromFile(FRunFolder + 'damaged.txt');
    end);
  Assert.AreEqual(3, FEditor.RowCount, 'The rows must stay when the file is damaged');
  Assert.AreEqual('key1',   FEditor.Cells[0, 1]);
  Assert.AreEqual('value2', FEditor.Cells[1, 2]);
end;


initialization
  TDUnitX.RegisterTestFixture(TTestCubicListBox);
  TDUnitX.RegisterTestFixture(TTestLightDownSearch);
  TDUnitX.RegisterTestFixture(TTestLightFileLists);
  TDUnitX.RegisterTestFixture(TTestLightFileListDelete);
  TDUnitX.RegisterTestFixture(TTestDfmDefaults);
  TDUnitX.RegisterTestFixture(TTestLightComboBox);
  TDUnitX.RegisterTestFixture(TTestCubicValueListEditor);

end.
