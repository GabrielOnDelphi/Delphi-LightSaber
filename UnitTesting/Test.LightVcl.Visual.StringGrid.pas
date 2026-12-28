unit Test.LightVcl.Visual.StringGrid;

{=============================================================================================================
   2026.12.03
   Unit tests for LightVcl.Visual.StringGrid.pas

   TTestEnhStrGridPaste tests TEnhStrGrid.PasteText, the routine behind PasteFromClipboard, with literal text.
   No test writes to the clipboard: the clipboard belongs to the person at the computer.
   The two Ctrl+V tests let the grid read it, but no test shows or logs what it holds.
   The grid sits on a form that is never shown, so no window comes on screen.

   TTestEnhStrGridBehavior tests what TEnhStrGrid and its ancestor TBaseStrGrid do with rows, sizes, sorting and searching.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  Vcl.Forms,
  Vcl.Graphics,
  Vcl.Controls,
  Vcl.Grids,
  LightVcl.Visual.StringGridBase,
  LightVcl.Visual.StringGrid;

type
  [TestFixture]
  TTestEnhStrGridPaste = class
  private
    FForm: TForm;
    FGrid: TEnhStrGrid;
    procedure paste(CONST Text: string);
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestPasteText_TabsAndLineEnds;

    [Test]
    procedure TestPasteText_StartsAtTheSelection;

    [Test]
    procedure TestPasteText_RowSelect_StartsAtTheFirstColumn;

    [Test]
    procedure TestPasteText_LastLineWithoutLineEnd;

    [Test]
    procedure TestPasteText_LineFeedOnly;

    [Test]
    procedure TestPasteText_MoreCellsThanTheGrid_RestIsDropped;

    [Test]
    procedure TestPasteText_EmptyString_ChangesNothing;

    [Test]
    procedure TestCtrlV_EditingOff_ChangesNothing;

    [Test]
    procedure TestCtrlV_EditingOn_WritesTheCell;
  end;


  [TestFixture]
  TTestEnhStrGridBehavior = class
  private
    FForm: TForm;
    FGrid: TEnhStrGrid;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestSizes_SurviveTheCreationOfTheWindow;

    [Test]
    procedure TestClear_OldTextAndObjectsDoNotComeBack;

    [Test]
    procedure TestAddRowAndFocus_OldObjectDoesNotComeBack;

    [Test]
    procedure TestDeleteCurrentRow_ForceKeepHeaders_KeepsTheHeader;

    [Test]
    procedure TestFindNext_VisitsEveryRowThenStartsAgain;

    [Test]
    procedure TestFindNext_OneDataRow_DoesNotRaise;

    [Test]
    procedure TestFindNext_NotFound_CursorDoesNotMove;

    [Test]
    procedure TestSortColumn_SetsTheSortDirection;

    [Test]
    procedure TestMouseOnSortPos_AfterHorizontalScroll;

    [Test]
    procedure TestResizeToFitAll_FillsTheGridExactly;

    [Test]
    procedure TestSizesFromFont_BeforeTheFirstPainting;

    [Test]
    procedure TestGetContentAsHTML_EscapesTheText;
  end;

implementation

type
  { Reaches the protected TEnhStrGrid.PasteText }
  TEnhStrGridAccess = class(TEnhStrGrid);


{ A 3 x 3 grid with no fixed rows or columns, so every cell can be selected }
procedure TTestEnhStrGridPaste.Setup;
begin
  FForm:= TForm.CreateNew(NIL);
  FGrid:= TEnhStrGrid.Create(FForm);
  FGrid.Parent:= FForm;
  FGrid.FixedCols:= 0;
  FGrid.FixedRows:= 0;
  FGrid.ColCount:= 3;
  FGrid.RowCount:= 3;
  FGrid.Col:= 0;
  FGrid.Row:= 0;
end;


procedure TTestEnhStrGridPaste.TearDown;
begin
  FreeAndNil(FGrid);
  FreeAndNil(FForm);
end;


procedure TTestEnhStrGridPaste.paste(CONST Text: string);
begin
  TEnhStrGridAccess(FGrid).PasteText(Text);
end;


{ A text that the clipboard of the user cannot hold, so every paste changes it }
CONST
  Sentinel = 'TTestEnhStrGridPaste sentinel';

procedure TTestEnhStrGridPaste.TestCtrlV_EditingOff_ChangesNothing;
var
  Key: Word;
begin
  Assert.IsFalse(goEditing in FGrid.Options, 'Precondition: a new grid cannot be edited');
  FGrid.Cells[0, 0]:= Sentinel;
  Key:= Ord('V');
  TEnhStrGridAccess(FGrid).KeyDown(Key, [ssCtrl]);
  Assert.IsTrue(FGrid.Cells[0, 0] = Sentinel, 'Ctrl+V must not write into a grid that the user cannot edit');   { IsTrue, not AreEqual: a failure must not print the clipboard }
end;


procedure TTestEnhStrGridPaste.TestCtrlV_EditingOn_WritesTheCell;
var
  Key: Word;
begin
  FGrid.Options:= FGrid.Options - [goRowSelect] + [goEditing];
  FGrid.Cells[0, 0]:= Sentinel;
  Key:= Ord('V');
  TEnhStrGridAccess(FGrid).KeyDown(Key, [ssCtrl]);
  Assert.IsFalse(FGrid.Cells[0, 0] = Sentinel, 'Ctrl+V writes the text of the clipboard into the cell');
end;


procedure TTestEnhStrGridPaste.TestPasteText_TabsAndLineEnds;
begin
  paste('a'#9'b'#9'c'#13#10'd'#9'e'#9'f'#13#10);

  Assert.AreEqual('a', FGrid.Cells[0, 0]);
  Assert.AreEqual('b', FGrid.Cells[1, 0]);
  Assert.AreEqual('c', FGrid.Cells[2, 0]);
  Assert.AreEqual('d', FGrid.Cells[0, 1]);
  Assert.AreEqual('e', FGrid.Cells[1, 1]);
  Assert.AreEqual('f', FGrid.Cells[2, 1]);
  Assert.AreEqual('',  FGrid.Cells[0, 2], 'The text has two lines: the third row stays empty');
end;


{ TBaseStrGrid turns goRowSelect on, and then the selection is the whole row, from its first column.
  Without it the selection is the one cell at Col, Row. }
procedure TTestEnhStrGridPaste.TestPasteText_StartsAtTheSelection;
begin
  FGrid.Options:= FGrid.Options - [goRowSelect];
  FGrid.Col:= 1;
  FGrid.Row:= 1;

  paste('x'#9'y'#13#10);

  Assert.AreEqual('x', FGrid.Cells[1, 1], 'The first cell of the text goes into the selected cell');
  Assert.AreEqual('y', FGrid.Cells[2, 1]);
  Assert.AreEqual('',  FGrid.Cells[0, 1], 'Left of the selection nothing changes');
  Assert.AreEqual('',  FGrid.Cells[1, 0], 'Above the selection nothing changes');
end;


procedure TTestEnhStrGridPaste.TestPasteText_RowSelect_StartsAtTheFirstColumn;
begin
  Assert.IsTrue(goRowSelect in FGrid.Options, 'Precondition: TBaseStrGrid selects whole rows');
  FGrid.Col:= 2;
  FGrid.Row:= 1;

  paste('x'#13#10);

  Assert.AreEqual('x', FGrid.Cells[0, 1], 'The selection is the whole row, so the text starts in its first column');
  Assert.AreEqual('',  FGrid.Cells[2, 1]);
end;


{ Text copied from an editor often has no line end after its last line }
procedure TTestEnhStrGridPaste.TestPasteText_LastLineWithoutLineEnd;
begin
  paste('a'#9'b'#13#10'c'#9'd');

  Assert.AreEqual('a', FGrid.Cells[0, 0]);
  Assert.AreEqual('b', FGrid.Cells[1, 0]);
  Assert.AreEqual('c', FGrid.Cells[0, 1], 'The last line must be pasted even without a line end');
  Assert.AreEqual('d', FGrid.Cells[1, 1], 'The last line must be pasted even without a line end');
end;


{ Text from a Unix program ends its lines with a line feed alone }
procedure TTestEnhStrGridPaste.TestPasteText_LineFeedOnly;
begin
  paste('a'#9'b'#10'c'#9'd'#10);

  Assert.AreEqual('a', FGrid.Cells[0, 0]);
  Assert.AreEqual('b', FGrid.Cells[1, 0]);
  Assert.AreEqual('c', FGrid.Cells[0, 1], 'A line feed alone ends a line too');
  Assert.AreEqual('d', FGrid.Cells[1, 1], 'A line feed alone ends a line too');
end;


{ TStringGrid.SetCells (Vcl.Grids.pas) does not raise for a cell outside ColCount/RowCount: it stores the text where nobody sees it.
  So the test reads those cells: they must stay empty. }
procedure TTestEnhStrGridPaste.TestPasteText_MoreCellsThanTheGrid_RestIsDropped;
begin
  FGrid.ColCount:= 2;
  FGrid.RowCount:= 2;

  paste('a'#9'b'#9'c'#13#10'd'#9'e'#9'f'#13#10'g'#9'h'#13#10);

  Assert.AreEqual('a', FGrid.Cells[0, 0]);
  Assert.AreEqual('b', FGrid.Cells[1, 0]);
  Assert.AreEqual('d', FGrid.Cells[0, 1]);
  Assert.AreEqual('e', FGrid.Cells[1, 1]);
  Assert.AreEqual('',  FGrid.Cells[2, 0], 'A third column does not exist: "c" must be dropped');
  Assert.AreEqual('',  FGrid.Cells[2, 1], 'A third column does not exist: "f" must be dropped');
  Assert.AreEqual('',  FGrid.Cells[0, 2], 'A third row does not exist: "g" must be dropped');
end;


procedure TTestEnhStrGridPaste.TestPasteText_EmptyString_ChangesNothing;
begin
  FGrid.Cells[0, 0]:= 'keep';

  paste('');

  Assert.AreEqual('keep', FGrid.Cells[0, 0], 'Pasting nothing must not clear a cell');
  Assert.AreEqual('',     FGrid.Cells[1, 0]);
end;




{ TTestEnhStrGridBehavior }

{ Three columns, one header row, three data rows }
procedure TTestEnhStrGridBehavior.Setup;
begin
  FForm:= TForm.CreateNew(NIL);
  FGrid:= TEnhStrGrid.Create(FForm);
  FGrid.Parent:= FForm;
  FGrid.FixedCols:= 0;
  FGrid.ColCount:= 3;
  FGrid.RowCount:= 4;
  FGrid.FixedRows:= 1;
end;


procedure TTestEnhStrGridBehavior.TearDown;
begin
  FreeAndNil(FGrid);
  FreeAndNil(FForm);
end;


{ A DFM sets these values before the window of the grid exists }
procedure TTestEnhStrGridBehavior.TestSizes_SurviveTheCreationOfTheWindow;
begin
  FGrid.DefaultRowHeight:= 32;
  FGrid.DefaultColWidth := 90;
  FGrid.ColWidths[1]    := 123;
  FGrid.RowHeights[0]   := 45;
  Assert.IsFalse(FGrid.HandleAllocated, 'Precondition: no window yet');

  FGrid.HandleNeeded;

  Assert.AreEqual(32,  FGrid.DefaultRowHeight, 'DefaultRowHeight');
  Assert.AreEqual(90,  FGrid.DefaultColWidth,  'DefaultColWidth');
  Assert.AreEqual(123, FGrid.ColWidths[1],     'Width of one column');
  Assert.AreEqual(45,  FGrid.RowHeights[0],    'Height of the header');
end;


procedure TTestEnhStrGridBehavior.TestClear_OldTextAndObjectsDoNotComeBack;
begin
  FGrid.Cells  [0, 0]:= 'header';
  FGrid.Cells  [1, 2]:= 'old text';
  FGrid.Objects[0, 2]:= FForm;

  FGrid.Clear;
  Assert.AreEqual(1, FGrid.RowCount, 'Clear keeps only the header');
  FGrid.RowCount:= 4;

  Assert.AreEqual('header', FGrid.Cells[0, 0], 'Clear keeps the header text');
  Assert.AreEqual('', FGrid.Cells[1, 2], 'The text of a cleared row came back');
  Assert.IsTrue(FGrid.Objects[0, 2] = NIL, 'The object of a cleared row came back');
end;


procedure TTestEnhStrGridBehavior.TestAddRowAndFocus_OldObjectDoesNotComeBack;
begin
  FGrid.Cells  [1, 3]:= 'old text';
  FGrid.Objects[0, 3]:= FForm;
  FGrid.RowCount:= 3;                 { TStringGrid keeps the text and the object of the removed row }

  FGrid.AddRowAndFocus;

  Assert.AreEqual(4, FGrid.RowCount);
  Assert.AreEqual(3, FGrid.Row, 'The cursor stands on the new row');
  Assert.AreEqual('', FGrid.Cells[1, 3]);
  Assert.IsTrue(FGrid.Objects[0, 3] = NIL, 'The object of the removed row came back');
end;


{ With only the header left, the cursor stands on row 0 }
procedure TTestEnhStrGridBehavior.TestDeleteCurrentRow_ForceKeepHeaders_KeepsTheHeader;
begin
  FGrid.Cells[0, 0]:= 'header';
  FGrid.RowCount:= 1;
  Assert.AreEqual(0, FGrid.Row, 'Precondition: the cursor is on the header row');

  FGrid.ForceKeepHeaders:= TRUE;
  FGrid.DeleteCurrentRow;
  Assert.AreEqual('header', FGrid.Cells[0, 0]);

  FGrid.ForceKeepHeaders:= FALSE;
  FGrid.DeleteCurrentRow;
  Assert.AreEqual('', FGrid.Cells[0, 0], 'Without ForceKeepHeaders the row is emptied');
end;


procedure TTestEnhStrGridBehavior.TestFindNext_VisitsEveryRowThenStartsAgain;
begin
  Assert.IsTrue(goRowSelect in FGrid.Options, 'Precondition: TBaseStrGrid selects whole rows');
  FGrid.Cells[2, 1]:= 'abc';
  FGrid.Cells[0, 3]:= 'xABCx';
  FGrid.Row:= 1;

  Assert.IsTrue(FGrid.FindNext('abc', FALSE));
  Assert.AreEqual(3, FGrid.Row, 'The next row with the text');

  Assert.IsTrue(FGrid.FindNext('abc', FALSE));
  Assert.AreEqual(1, FGrid.Row, 'After the last row the search starts from the beginning');

  Assert.IsTrue(FGrid.FindNext('abc', TRUE));
  Assert.AreEqual(1, FGrid.Row, 'Case sensitive: only row 1 has the text');
end;


procedure TTestEnhStrGridBehavior.TestFindNext_OneDataRow_DoesNotRaise;
begin
  FGrid.Options := FGrid.Options - [goRowSelect];
  FGrid.RowCount:= 2;
  FGrid.Cells[0, 1]:= 'abc';
  FGrid.Row:= 1;
  FGrid.Col:= 2;                      { The last cell of the grid }

  Assert.IsTrue(FGrid.FindNext('abc', FALSE));
  Assert.AreEqual(1, FGrid.Row);
  Assert.AreEqual(0, FGrid.Col);
end;


procedure TTestEnhStrGridBehavior.TestFindNext_NotFound_CursorDoesNotMove;
begin
  FGrid.Options:= FGrid.Options - [goRowSelect];
  FGrid.Cells[0, 0]:= 'abc';          { The header is not searched }
  FGrid.Row:= 3;
  FGrid.Col:= 2;

  Assert.IsFalse(FGrid.FindNext('abc', FALSE));
  Assert.AreEqual(3, FGrid.Row);
  Assert.AreEqual(2, FGrid.Col);
end;


{ DrawChevron draws the arrow of the sorted column from SortDirection. The first sort is Z..A, the second A..Z }
procedure TTestEnhStrGridBehavior.TestSortColumn_SetsTheSortDirection;
begin
  FGrid.Cells[0, 1]:= 'b';
  FGrid.Cells[0, 2]:= 'a';
  FGrid.Cells[0, 3]:= 'c';

  FGrid.SortColumn(0);
  Assert.AreEqual('c', FGrid.Cells[0, 1]);
  Assert.IsTrue(TEnhStrGridAccess(FGrid).SortDirection = sdZA, 'Z..A');

  FGrid.SortColumn(0);
  Assert.AreEqual('a', FGrid.Cells[0, 1]);
  Assert.IsTrue(TEnhStrGridAccess(FGrid).SortDirection = sdAZ, 'A..Z');
end;


{ Column 3 is the first visible column, so its header starts at the left edge of the grid }
procedure TTestEnhStrGridBehavior.TestMouseOnSortPos_AfterHorizontalScroll;
begin
  FGrid.Width:= 200;
  FGrid.ColCount:= 6;
  FGrid.DefaultColWidth:= 80;
  FGrid.HandleNeeded;
  FGrid.LeftCol:= 3;

  Assert.IsTrue (TEnhStrGridAccess(FGrid).MouseOnSortPos(40, 3), 'The middle of the header cell');
  Assert.IsFalse(TEnhStrGridAccess(FGrid).MouseOnSortPos(78, 3), 'Near the border the user resizes the column');
end;


{ Every column is followed by one grid line. The last column must end at the right edge of the grid: more shows a horizontal scroll bar. }
procedure TTestEnhStrGridBehavior.TestResizeToFitAll_FillsTheGridExactly;
VAR
  i, Total: Integer;
begin
  FGrid.Width:= 500;
  for i:= 0 to FGrid.ColCount-1 do
    FGrid.Cells[i, 0]:= 'Head';
  FGrid.HandleNeeded;

  FGrid.ResizeToFitAll;

  Total:= 0;
  for i:= 0 to FGrid.ColCount-1 do
    Total:= Total + FGrid.ColWidths[i] + FGrid.ActualGridLineWidth;
  Assert.AreEqual(FGrid.ClientWidth, Total);
end;


{ The grid was never painted, so its canvas still has the default font. The expected sizes are measured on a bitmap }
procedure TTestEnhStrGridBehavior.TestSizesFromFont_BeforeTheFirstPainting;
VAR
  BMP: TBitmap;
begin
  FGrid.HandleNeeded;
  FGrid.Font.Name:= 'Arial';
  FGrid.Font.Size:= 20;
  FGrid.Cells[0, 0]:= 'Header';     { Between MinColWidth and MaxColWidth }
  BMP:= TBitmap.Create;
  TRY
    BMP.Canvas.Font:= FGrid.Font;
    Assert.AreEqual(BMP.Canvas.TextWidth('Header') + 2*FGrid.TextSpacing, FGrid.ResizeColHeader(0), 'Width of the header');

    FGrid.Font.Size:= 40;
    BMP.Canvas.Font:= FGrid.Font;
    FGrid.AutoRowHeight:= TRUE;
    Assert.AreEqual(BMP.Canvas.TextHeight('X') + 5, FGrid.DefaultRowHeight, 'Row height');
  FINALLY
    FreeAndNil(BMP);
  END;
end;


procedure TTestEnhStrGridBehavior.TestGetContentAsHTML_EscapesTheText;
VAR
  Html: string;
begin
  FGrid.Cells[0, 1]:= '<b>a & b</b>';
  Html:= FGrid.GetContentAsHTML(100);
  Assert.IsTrue(Pos('<td>&lt;b&gt;a &amp; b&lt;/b&gt;</td>', Html) > 0, Html);
end;


initialization
  TDUnitX.RegisterTestFixture(TTestEnhStrGridPaste);
  TDUnitX.RegisterTestFixture(TTestEnhStrGridBehavior);

end.
