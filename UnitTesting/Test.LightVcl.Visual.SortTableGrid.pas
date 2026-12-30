UNIT Test.LightVcl.Visual.SortTableGrid;

{=============================================================================================================
   2026.12.29
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Tests of LightVcl.Visual.SortTableGrid: which record stands in which grid row, the click on a header, the remembered sort.
   The grid sits on a form that is never shown. A click is sent as the mouse messages of Windows, so the VCL code of the
   grid runs too.
   The INI file lies in a folder of its own in the temp folder, made in Setup and removed in TearDown.
=============================================================================================================}

INTERFACE

USES
  System.SysUtils, System.Classes, System.Types, System.IOUtils, System.IniFiles,
  Winapi.Windows, Winapi.Messages, System.UITypes,
  Vcl.Controls, Vcl.Forms, Vcl.ExtCtrls, Vcl.Grids, Vcl.Graphics,
  DUnitX.TestFramework,
  LightCore.SortTable, LightVcl.Visual.SortTableGrid;

TYPE
  [TestFixture]
  TTestSortTableGrid = class
  private
    FFolder: string;
    FForm : TForm;
    FGrid : TStringGrid;
    FTable: TSortTableGrid;
    FInk: TColor;          { What drawLargeCell gives to DrawLarge }
    FBold: Boolean;
    FFirstX: Integer;      { The first column of the last cell of countPixels that had the colour; -1 = none }
    FEvents: string;       { What the row events reported: "sel id-a, click id-a, " }
    function  usedWidth: Integer;
    function  iniFile: string;
    procedure newGrid;
    function  scaledPanel: TPanel;
    procedure freeGrid;
    procedure rowSelected(Sender: TObject; CONST RowId: string);
    procedure rowClicked (Sender: TObject; CONST RowId: string);
    procedure rowMenu(Sender: TObject; CONST RowId: string);
    procedure sorted(Sender: TObject);
    function  redAlpha   (Sender: TObject; CONST RowId: string): TColor;    { Red for the record id-a }
    procedure click(Col, Row: Integer; Double: Boolean = FALSE);
    procedure dragBorder(Col, NewX: Integer);
    function  halfVisibleRow(OUT Where: TPoint): Integer;
    function  names: string;
    function  asksHint(X, Y: Integer; OUT Area: TRect): Boolean;
    procedure drawLargeCell(Sender: TObject; ACol, ARow: LongInt; Rect: TRect; State: TGridDrawState);
    function  countPixels(Col, Row: Integer; Color: TColor): Integer;
    procedure drawColoredCell(Sender: TObject; ACol, ARow: LongInt; Rect: TRect; State: TGridDrawState);
    procedure drawCell(Sender: TObject; ACol, ARow: LongInt; Rect: TRect; State: TGridDrawState);
  public
    [Setup]    procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Show_DefaultSort_ArrowInHeader;
    [Test] procedure HeaderClick_Sorts_SecondClickTurns;
    [Test] procedure HeaderDoubleClick_IsTwoClicks;
    [Test] procedure BorderDoubleClick_DoesNotSort;
    [Test] procedure BorderDoubleClick_RightSide_DoesNotSort;
    [Test] procedure RowMapping_AfterSort_IsTheRowOnScreen;
    [Test] procedure Refill_KeepsRecordWhenItMoves;
    [Test] procedure Refill_KeepsTopRowAndWidths;
    [Test] procedure Refill_RecordGone_SameGridRow;
    [Test] procedure Refill_RecordGone_MiddleRow;
    [Test] procedure Refill_RecordMoves_TopRowStays;
    [Test] procedure OtherTable_StartsAtTheTop;
    [Test] procedure Sort_NoRowPicked_FirstRowSelected;
    [Test] procedure Sort_NoRowPicked_AfterFirstRecordMoved;
    [Test] procedure Sort_PickedRow_StaysSelectedAndInView;
    [Test] procedure Sort_PickedRow_SameRowNumber_InView;
    [Test] procedure Remembered_PerTable_AfterRestart;
    [Test] procedure Remembered_TickColumn_AfterRestart;
    [Test] procedure Remembered_ColumnGone_DefaultSort;
    [Test] procedure EmptyTable_NothingSelected;
    [Test] procedure RowEvents_ClickOnOtherAndSameRow;
    [Test] procedure RowEvents_DoubleClick_CountsOnce;
    [Test] procedure RowEvents_PressAndReleaseOnOtherRow;
    [Test] procedure HalfVisibleRow_Click_SelectsThatRow;
    [Test] procedure HalfVisibleRow_DoubleClick_SelectsThatRow;
    [Test] procedure HalfVisibleRow_LongPress_SelectsThatRow;
    [Test] procedure RowMenu_OnlySelectsAndTells;
    [Test] procedure RowMenu_NotOnHeaderOrBelow;
    [Test] procedure RowColor_SelectedRow_HasItsOwnFill;
    [Test] procedure RowEvents_Keyboard;
    [Test] procedure RowEvents_CtrlDown_KeepsSelection;
    [Test] procedure RowEvents_NotForRefillSortOrHeader;
    [Test] procedure Sorted_OncePerClickOnAHeader;
    [Test] procedure StartAfresh_FitsWidthsKeepsSort;
    [Test] procedure CutText_GetsTheFreeWidth;
    [Test] procedure SameName_OtherColumns_MeasuredAgain;
    [Test] procedure Resize_ColumnsFollow;
    [Test] procedure Resize_DraggedColumnStays;
    [Test] procedure Drag_NarrowerThanTheTitle_TitleStaysWhole;
    [Test] procedure Drag_Wider_StaysAsDragged;
    [Test] procedure Drag_TableWithItsOwnWidths_NoLeastWidth;
    [Test] procedure Resize_CompleteTexts_NoGap;
    [Test] procedure NewScale_MeasuredAgain;
    [Test] procedure RowColor_FollowsTheRecordWhenSorted;
    [Test] procedure NormalRow_OnNavy_IsPaintedInWhite;
    [Test] procedure Header_WindowsTheme_IsReadable;
    [Test] procedure RowColor_NoEvent_NothingDrawn;
    [Test] procedure Hint_HeaderOnly_NoneOverTheRows;
    [Test] procedure Hint_OtherTables_Everywhere;
    [Test] procedure Drag_RowsMoveBeforeTheRelease;
    [Test] procedure Large_Off_GivesTheOldLookBack;
    [Test] procedure Large_ScaleChangedMeanwhile_RowHeightFollows;
    [Test] procedure Large_ScaledParent_RowHeightComesBack;
    [Test] procedure Large_ScaledParent_ScaledBackMeanwhile;
    [Test] procedure Large_ScaledParent_WidthsAndFontComeBack;
    [Test] procedure DrawLarge_Mark_HasItsOwnColour;
    [Test] procedure DrawLarge_SelectedRow_PickedFill;
    [Test] procedure DrawLarge_HeaderInkAndLine;
    [Test] procedure DrawLarge_NoValue_MutedInk;
    [Test] procedure DrawLarge_InkOfTheCaller;
    [Test] procedure DrawLarge_BoldOfTheCaller;
    [Test] procedure DrawLarge_AmountsAtTheRight;
    [Test] procedure MaxWidths_LimitsTheLargeColumn;
    [Test] procedure Large_OneLongTextDoesNotWidenTheColumn;
    [Test] procedure Select_NoEvent_UnknownIdIgnored;
    [Test] procedure SelectTop_FirstRowOnScreen;
    [Test] procedure MeasureAgain_DropsTheDraggedWidth;
    [Test] procedure Destroy_GivesTheGridBack;
  end;


IMPLEMENTATION

CONST
  UP   = ' ' + #$25B2;
  DOWN = ' ' + #$25BC;


{ Three records: Beta 10, Alpha 9, Gamma 100. As texts "10" < "100" < "9". Sorted by N, highest first: Gamma, Beta, Alpha. }
function threeRows(BetaValue: Integer = 10): TSortTable;
begin
  Result:= Default(TSortTable);
  Result.Columns:= ['NAME', 'N'];
  Result.DefaultSort:= TTableSort.Create('N', TRUE);
  Result.AddRow('id-b', [TextCell('Beta'),  NumberCell(BetaValue, IntToStr(BetaValue))]);
  Result.AddRow('id-a', [TextCell('Alpha'), NumberCell(9,   '9')]);
  Result.AddRow('id-g', [TextCell('Gamma'), NumberCell(100, '100')]);
end;


{ Records 1..Count, named "r001" and so on, the value equal to the number. The highest value stands on top. }
function manyRows(Count: Integer): TSortTable;
VAR i: Integer;
begin
  Result:= Default(TSortTable);
  Result.Columns:= ['NAME', 'N'];
  Result.DefaultSort:= TTableSort.Create('N', TRUE);
  for i:= 1 to Count do
    Result.AddRow('id' + IntToStr(i), [TextCell('r' + i.ToString.PadLeft(3, '0')), NumberCell(i, IntToStr(i))]);
end;


{ Sets the Ctrl and Shift state that GetKeyState gives this thread; the real keyboard is not touched.
  WM_KEYDOWN carries no Ctrl or Shift state: the VCL asks GetKeyState for it (KeyDataToShiftState), so a key that somebody holds during the run would reach the grid. }
procedure setModifierKeys(CtrlDown: Boolean);
VAR Keys: TKeyboardState;
begin
  FillChar(Keys, SizeOf(Keys), 0);
  if CtrlDown
  then Keys[VK_CONTROL]:= $80;
  if NOT SetKeyboardState(Keys) then RaiseLastOSError;
end;


{ The message that Windows, and the scroll bar of a skin, send while the button is down. Both looks change the options of the grid. }
procedure TTestSortTableGrid.Drag_RowsMoveBeforeTheRelease;
VAR Large: Boolean;
begin
  FGrid.Options:= FGrid.Options + [goThumbTracking];
  FTable.Show('Many', manyRows(500));
  for Large:= FALSE to TRUE do
   begin
    FTable.Large:= Large;
    FGrid.TopRow:= 1;
    SendMessage(FGrid.Handle, WM_VSCROLL, MakeWParam(SB_THUMBTRACK, 64), 0);      { The scroll range of a grid is 0..127 (TCustomGrid.UpdateScrollRange) }
    Assert.IsTrue(Abs(FGrid.TopRow - 250) < 12, 'top row ' + IntToStr(FGrid.TopRow));
   end;
end;


procedure TTestSortTableGrid.Setup;
begin
  setModifierKeys(FALSE);
  FFolder:= IncludeTrailingPathDelimiter(TPath.GetTempPath) + 'SortTableGrid_' + TGUID.NewGuid.ToString + '\';
  ForceDirectories(FFolder);
  newGrid;
end;


procedure TTestSortTableGrid.TearDown;
begin
  freeGrid;
  Assert.IsTrue(iniFile.StartsWith(FFolder) AND FFolder.Contains('SortTableGrid_'), 'Only the file this test made');
  System.SysUtils.DeleteFile(iniFile);
  RemoveDir(FFolder);          { Removes only an empty folder }
end;


function TTestSortTableGrid.iniFile: string;
begin
  Result:= FFolder + 'Sort.ini';
end;


{ About 8 rows fit below the header: 200 pixels, rows of 22 }
procedure TTestSortTableGrid.newGrid;
begin
  FForm:= TForm.CreateNew(NIL);
  FGrid:= TStringGrid.Create(FForm);
  FGrid.Parent:= FForm;
  FGrid.SetBounds(0, 0, 500, 200);
  FGrid.FixedCols:= 0;
  FGrid.DefaultRowHeight:= 22;
  FGrid.Enabled:= FALSE;             { TCustomGrid.MouseDown focuses an enabled grid, which raises on a form that is not shown. Perform reaches a disabled grid too. }
  FGrid.Options:= [goFixedVertLine, goFixedHorzLine, goColSizing, goRowSelect];
  FTable:= TSortTableGrid.Create(FGrid, iniFile);
  FTable.OnRowSelected:= rowSelected;
  FTable.OnRowClicked := rowClicked;
  FEvents:= '';
  FInk := clNone;
  FBold:= FALSE;
end;


procedure TTestSortTableGrid.rowSelected(Sender: TObject; CONST RowId: string);
begin
  FEvents:= FEvents + 'sel ' + RowId + ', ';
end;


procedure TTestSortTableGrid.rowClicked(Sender: TObject; CONST RowId: string);
begin
  FEvents:= FEvents + 'click ' + RowId + ', ';
end;


procedure TTestSortTableGrid.freeGrid;
begin
  FreeAndNil(FTable);
  FreeAndNil(FForm);
end;


procedure TTestSortTableGrid.click(Col, Row: Integer; Double: Boolean = FALSE);
VAR
  Cell: TRect;
  Where: LPARAM;
begin
  Cell:= FGrid.CellRect(Col, Row);
  Assert.IsFalse(Cell.IsEmpty, 'The cell to click is on screen');
  Where:= MakeLParam(Cell.CenterPoint.X, Cell.CenterPoint.Y);
  FGrid.Perform(WM_MOUSEMOVE,   0,          Where);
  FGrid.Perform(WM_LBUTTONDOWN, MK_LBUTTON, Where);
  FGrid.Perform(WM_LBUTTONUP,   0,          Where);
  if Double then
   begin
    FGrid.Perform(WM_LBUTTONDBLCLK, MK_LBUTTON, Where);
    FGrid.Perform(WM_LBUTTONUP,     0,          Where);
   end;
end;


{ The first column from the first row below the header to the last: "Gamma,Beta,Alpha" }
function TTestSortTableGrid.names: string;
VAR Row: Integer;
begin
  Result:= FGrid.Cells[0, 1];
  for Row:= 2 to FGrid.RowCount - 1 do
    Result:= Result + ',' + FGrid.Cells[0, Row];
end;


procedure TTestSortTableGrid.Show_DefaultSort_ArrowInHeader;
begin
  FTable.Show('T', threeRows);
  Assert.AreEqual('Gamma,Beta,Alpha', names);
  Assert.AreEqual('NAME',     FGrid.Cells[0, 0]);
  Assert.AreEqual('N' + DOWN, FGrid.Cells[1, 0]);
  Assert.AreEqual(1, FGrid.Row);
end;


procedure TTestSortTableGrid.HeaderClick_Sorts_SecondClickTurns;
begin
  FTable.Show('T', threeRows);
  click(0, 0);
  Assert.AreEqual('Alpha,Beta,Gamma', names);
  Assert.AreEqual('NAME' + UP, FGrid.Cells[0, 0]);
  Assert.AreEqual('N',         FGrid.Cells[1, 0]);

  click(0, 0);
  Assert.AreEqual('Gamma,Beta,Alpha', names);
  Assert.AreEqual('NAME' + DOWN, FGrid.Cells[0, 0]);

  click(1, 0);
  Assert.AreEqual('Gamma,Beta,Alpha', names, 'A number column starts with the highest value');
  click(1, 0);
  Assert.AreEqual('Alpha,Beta,Gamma', names, '9, 10, 100');
  Assert.AreEqual('N' + UP, FGrid.Cells[1, 0]);
end;


{ Two quick clicks: up, then down }
procedure TTestSortTableGrid.HeaderDoubleClick_IsTwoClicks;
begin
  FTable.Show('T', threeRows);
  click(0, 0, TRUE);
  Assert.AreEqual('NAME' + DOWN, FGrid.Cells[0, 0]);
  Assert.AreEqual('Gamma,Beta,Alpha', names);
end;


{ The border between two headers resizes a column: neither a click nor a double click there sorts }
procedure TTestSortTableGrid.BorderDoubleClick_DoesNotSort;
VAR
  Cell: TRect;
  Where: LPARAM;
begin
  FTable.Show('T', threeRows);
  Cell := FGrid.CellRect(0, 0);
  Where:= MakeLParam(Cell.Right - 1, Cell.CenterPoint.Y);
  FGrid.Perform(WM_MOUSEMOVE,     0,          Where);
  FGrid.Perform(WM_LBUTTONDOWN,   MK_LBUTTON, Where);
  FGrid.Perform(WM_LBUTTONUP,     0,          Where);
  FGrid.Perform(WM_LBUTTONDBLCLK, MK_LBUTTON, Where);
  FGrid.Perform(WM_LBUTTONUP,     0,          Where);
  Assert.AreEqual('NAME',     FGrid.Cells[0, 0]);
  Assert.AreEqual('N' + DOWN, FGrid.Cells[1, 0]);
end;


{ The same on the other side of the border: the first pixels of the header N }
procedure TTestSortTableGrid.BorderDoubleClick_RightSide_DoesNotSort;
VAR Where: LPARAM;
begin
  FTable.Show('T', threeRows);
  Where:= MakeLParam(FGrid.CellRect(1, 0).Left + 2, FGrid.CellRect(1, 0).CenterPoint.Y);
  FGrid.Perform(WM_MOUSEMOVE,     0,          Where);
  FGrid.Perform(WM_LBUTTONDOWN,   MK_LBUTTON, Where);
  FGrid.Perform(WM_LBUTTONUP,     0,          Where);
  FGrid.Perform(WM_LBUTTONDBLCLK, MK_LBUTTON, Where);
  FGrid.Perform(WM_LBUTTONUP,     0,          Where);
  Assert.AreEqual('NAME',     FGrid.Cells[0, 0]);
  Assert.AreEqual('N' + DOWN, FGrid.Cells[1, 0]);
end;


{ For each grid row: the id and the index of the class belong to the name that the grid shows in this row.
  Sorted by name: Alpha (index 1), Beta (0), Gamma (2). }
procedure TTestSortTableGrid.RowMapping_AfterSort_IsTheRowOnScreen;
VAR T: TSortTable;
begin
  T:= threeRows;
  FTable.Show('T', T);
  click(0, 0);
  Assert.AreEqual(-1, FTable.IndexOfRow(0), 'the header');
  Assert.AreEqual(1,  FTable.IndexOfRow(1), 'Alpha');
  Assert.AreEqual(0,  FTable.IndexOfRow(2), 'Beta');
  Assert.AreEqual(2,  FTable.IndexOfRow(3), 'Gamma');
  Assert.AreEqual(-1, FTable.IndexOfRow(4), 'below the last row');
  Assert.AreEqual('id-a', FTable.IdOfRow(1));
  Assert.AreEqual('',     FTable.IdOfRow(4));

  click(0, 1);
  Assert.AreEqual('Alpha', FGrid.Cells[0, FGrid.Row]);
  Assert.AreEqual('id-a',  FTable.SelectedId);
  Assert.AreEqual(1,       FTable.SelectedIndex);
  click(0, 2);
  Assert.AreEqual('Beta', FGrid.Cells[0, FGrid.Row]);
  Assert.AreEqual('id-b', FTable.SelectedId);
  Assert.AreEqual(0,      FTable.SelectedIndex);
  click(0, 3);
  Assert.AreEqual('Gamma', FGrid.Cells[0, FGrid.Row]);
  Assert.AreEqual('id-g',  FTable.SelectedId);
  Assert.AreEqual(2,       FTable.SelectedIndex);
end;


{ Beta is selected in grid row 2. The next scan gives it 500, so it moves to grid row 1 and stays selected. }
procedure TTestSortTableGrid.Refill_KeepsRecordWhenItMoves;
begin
  FTable.Show('T', threeRows);
  click(0, 2);
  Assert.AreEqual('id-b', FTable.SelectedId);

  FTable.Show('T', threeRows(500));
  Assert.AreEqual('Beta,Gamma,Alpha', names);
  Assert.AreEqual('id-b', FTable.SelectedId);
  Assert.AreEqual(1, FGrid.Row);
end;


{ Scrolled to grid row 20 while grid row 3 is selected: both stay, and so do a column width and the sort of the user }
procedure TTestSortTableGrid.Refill_KeepsTopRowAndWidths;
begin
  FTable.Show('T', manyRows(50));
  click(1, 0);                      { N, lowest first: record 1 in grid row 1 }
  click(0, 3);
  FGrid.ColWidths[0]:= 133;
  FGrid.TopRow:= 20;

  FTable.Show('T', manyRows(50));
  Assert.AreEqual(20,    FGrid.TopRow);
  Assert.AreEqual('id3', FTable.SelectedId);
  Assert.AreEqual(133,   FGrid.ColWidths[0]);
  Assert.AreEqual('r001', FGrid.Cells[0, 1]);
  Assert.AreEqual('N' + UP, FGrid.Cells[1, 0]);
end;


{ Record 1 stands last, in grid row 50. The next table has 40 other records: the last grid row is the nearest one. }
procedure TTestSortTableGrid.Refill_RecordGone_SameGridRow;
VAR
  T: TSortTable;
  i: Integer;
begin
  FTable.Show('T', manyRows(50));
  FGrid.Row:= 50;
  Assert.AreEqual('id1', FTable.SelectedId);

  T:= manyRows(40);
  for i:= 0 to High(T.RowIds) do
    T.RowIds[i]:= 'new' + IntToStr(i + 1);
  FTable.Show('T', T);
  Assert.AreEqual(40, FGrid.Row);
  Assert.AreEqual('new1', FTable.SelectedId);
end;


{ The selected record is gone and its grid row still exists: this grid row stays selected, not the first or the last }
procedure TTestSortTableGrid.Refill_RecordGone_MiddleRow;
VAR
  T: TSortTable;
  i: Integer;
begin
  FTable.Show('T', manyRows(50));
  FGrid.Row:= 7;
  T:= manyRows(50);
  for i:= 0 to High(T.RowIds) do
    T.RowIds[i]:= 'new' + IntToStr(i + 1);
  FTable.Show('T', T);
  Assert.AreEqual(7, FGrid.Row);
  Assert.AreEqual('new44', FTable.SelectedId);
end;


{ Record 3 gets the value 45.5 and moves from grid row 3 to 45. The VCL scrolls to it; the user's scroll position comes back. }
procedure TTestSortTableGrid.Refill_RecordMoves_TopRowStays;
VAR T: TSortTable;
begin
  FTable.Show('T', manyRows(50));
  click(1, 0);
  click(0, 3);
  FGrid.TopRow:= 20;

  T:= manyRows(50);
  T.Keys[2][1].Number:= 45.5;
  FTable.Show('T', T);
  Assert.AreEqual(45,    FGrid.Row);
  Assert.AreEqual('id3', FTable.SelectedId);
  Assert.AreEqual(20,    FGrid.TopRow);
end;


{ Table T is scrolled down with a row the user selected. Table U starts at its top, and nobody selected a row in it. }
procedure TTestSortTableGrid.OtherTable_StartsAtTheTop;
begin
  FTable.Show('T', manyRows(50));
  FGrid.Row:= 30;
  FTable.Show('U', manyRows(50));
  Assert.AreEqual(1, FGrid.Row);
  Assert.AreEqual(1, FGrid.TopRow);
  Assert.AreEqual('id50', FTable.SelectedId);

  click(1, 0);
  Assert.AreEqual('id1', FTable.SelectedId, 'The selection of T is no selection in U');
end;


{ A refill moves the first record, and the class moves the selection with it. That is no choice of the user:
  a click on a header still selects the new first row. }
procedure TTestSortTableGrid.Sort_NoRowPicked_AfterFirstRecordMoved;
VAR T: TSortTable;
begin
  FTable.Show('T', manyRows(50));
  T:= manyRows(50);
  T.Keys[49][1].Number:= 30.5;
  FTable.Show('T', T);
  Assert.AreEqual('id50', FTable.SelectedId);
  Assert.AreEqual(20, FGrid.Row);

  click(1, 0);
  Assert.AreEqual('id1', FTable.SelectedId);
  Assert.AreEqual(1, FGrid.Row);
end;


{ Record 26 of 51 stands in grid row 26 in both directions. The VCL does not scroll when the row number stays the same. }
procedure TTestSortTableGrid.Sort_PickedRow_SameRowNumber_InView;
begin
  FTable.Show('T', manyRows(51));
  FGrid.Row:= 26;
  Assert.AreEqual('id26', FTable.SelectedId);
  click(1, 0);
  Assert.AreEqual('id26', FTable.SelectedId);
  Assert.AreEqual(26, FGrid.Row);
  Assert.IsTrue(FGrid.TopRow <= 26, 'Not scrolled past it');
  Assert.IsTrue(FGrid.TopRow + FGrid.VisibleRowCount > 26, 'In view');
end;


{ The first row is selected because nobody selected another: after the sort the user sees the new first row, not the
  record that moved to the end }
procedure TTestSortTableGrid.Sort_NoRowPicked_FirstRowSelected;
begin
  FTable.Show('T', manyRows(50));
  Assert.AreEqual('id50', FTable.SelectedId);
  click(1, 0);
  Assert.AreEqual(1,     FGrid.TopRow);
  Assert.AreEqual('id1', FTable.SelectedId);
end;


{ Record 48 stands in grid row 3. With the lowest value first it stands in grid row 48, far below the last row on screen. }
procedure TTestSortTableGrid.Sort_PickedRow_StaysSelectedAndInView;
begin
  FTable.Show('T', manyRows(50));
  click(0, 3);
  Assert.AreEqual('id48', FTable.SelectedId);

  click(1, 0);
  Assert.AreEqual('id48', FTable.SelectedId);
  Assert.AreEqual(48, FGrid.Row);
  Assert.IsTrue(FGrid.TopRow <= 48, 'Not scrolled past it');
  Assert.IsTrue(FGrid.TopRow + FGrid.VisibleRowCount > 48, 'In view');

  click(1, 0);
  Assert.AreEqual(3, FGrid.Row);
  Assert.AreEqual(1, FGrid.TopRow);
end;


{ Table T is sorted by name, table U by its number, lowest first. After a restart each one comes back with its own sort.
  Between the two, the change of table on one grid brings back the sort of T too. }
procedure TTestSortTableGrid.Remembered_PerTable_AfterRestart;
VAR Ini: TMemIniFile;
begin
  FTable.Show('T', threeRows);
  click(0, 0);
  FTable.Show('U', threeRows);
  Assert.AreEqual('N' + DOWN, FGrid.Cells[1, 0], 'U has no sort of its own yet');
  click(1, 0);
  FTable.Show('T', threeRows);
  Assert.AreEqual('NAME' + UP, FGrid.Cells[0, 0]);

  { The place in the INI file: a new name would lose the sort that the user saved }
  Ini:= TMemIniFile.Create(iniFile);
  TRY
    Assert.AreEqual('asc NAME', Ini.ReadString('Table sort', 'T', ''));
  FINALLY
    FreeAndNil(Ini);
  END;

  freeGrid;
  newGrid;
  FTable.Show('T', threeRows);
  Assert.AreEqual('NAME' + UP, FGrid.Cells[0, 0]);
  Assert.AreEqual('Alpha,Beta,Gamma', names);
  FTable.Show('U', threeRows);
  Assert.AreEqual('N' + UP, FGrid.Cells[1, 0]);
  Assert.AreEqual('NAME',   FGrid.Cells[0, 0]);
end;


{ The column of the check boxes has one blank as its name, so the saved text ends with a blank }
procedure TTestSortTableGrid.Remembered_TickColumn_AfterRestart;
VAR T: TSortTable;
begin
  T:= threeRows;
  T.Columns[0]:= ' ';
  FTable.Show('T', T);
  click(0, 0);
  Assert.AreEqual(' ' + UP, FGrid.Cells[0, 0]);
  freeGrid;
  newGrid;
  FTable.Show('T', T);
  Assert.AreEqual(' ' + UP, FGrid.Cells[0, 0], 'after the restart');
end;


{ The next version of the program renamed the column NAME: the table opens with its default sort }
procedure TTestSortTableGrid.Remembered_ColumnGone_DefaultSort;
VAR T: TSortTable;
begin
  FTable.Show('T', threeRows);
  click(0, 0);
  freeGrid;
  newGrid;

  T:= threeRows;
  T.Columns[0]:= 'TITLE';
  FTable.Show('T', T);
  Assert.AreEqual('TITLE',    FGrid.Cells[0, 0]);
  Assert.AreEqual('N' + DOWN, FGrid.Cells[1, 0]);
  Assert.AreEqual('Gamma,Beta,Alpha', names);
end;


{ The header row and one empty row. A click on the header must not fail. }
procedure TTestSortTableGrid.EmptyTable_NothingSelected;
VAR T: TSortTable;
begin
  FTable.Show('T', threeRows);
  T:= Default(TSortTable);
  T.Columns:= ['NAME', 'N'];
  FTable.Show('T', T);
  Assert.AreEqual(2,  FGrid.RowCount);
  Assert.AreEqual('', names);
  Assert.AreEqual('', FTable.SelectedId);
  Assert.AreEqual(-1, FTable.SelectedIndex);
  click(0, 0);
  Assert.AreEqual('', FTable.SelectedId);

  FTable.Show('T', threeRows);
  Assert.AreEqual('id-a', FTable.SelectedId, 'Sorted by name, first row');
end;


{ On screen: Gamma, Beta, Alpha }
procedure TTestSortTableGrid.RowEvents_ClickOnOtherAndSameRow;
begin
  FTable.Show('T', threeRows);
  click(0, 2);
  Assert.AreEqual('sel id-b, click id-b, ', FEvents);
  FEvents:= '';
  click(1, 2);
  Assert.AreEqual('click id-b, ', FEvents, 'The selected row again');
  Assert.AreEqual(1, FTable.ClickedCol);
  Assert.AreEqual(FGrid.CellRect(1, 2).CenterPoint.X, FTable.ClickedAt.X);
  Assert.AreEqual(FGrid.CellRect(1, 2).CenterPoint.Y, FTable.ClickedAt.Y);
end;


procedure TTestSortTableGrid.RowEvents_DoubleClick_CountsOnce;
begin
  FTable.Show('T', threeRows);
  click(0, 3, TRUE);
  Assert.AreEqual('sel id-a, click id-a, ', FEvents);
end;


procedure TTestSortTableGrid.RowEvents_PressAndReleaseOnOtherRow;
VAR Down, Up: TPoint;
begin
  FTable.Show('T', threeRows);
  Down:= FGrid.CellRect(0, 1).CenterPoint;
  Up  := FGrid.CellRect(0, 3).CenterPoint;
  FGrid.Perform(WM_LBUTTONDOWN, MK_LBUTTON, MakeLParam(Down.X, Down.Y));
  FGrid.Perform(WM_LBUTTONUP,   0,          MakeLParam(Up.X, Up.Y));
  Assert.DoesNotContain(FEvents, 'click');
  Assert.AreEqual('id-a', FTable.SelectedId, 'The grid itself moves the selection with the mouse');
end;


{ The last row on screen, of which only the upper part shows. Where: a point in that part. }
function TTestSortTableGrid.halfVisibleRow(OUT Where: TPoint): Integer;
VAR Cell: TRect;
begin
  FTable.Show('Many', manyRows(50));
  Result:= FGrid.TopRow + FGrid.VisibleRowCount;
  Cell  := FGrid.CellRect(0, Result);
  Where := Point(Cell.Left + 10, Cell.Top + 3);
  Assert.IsTrue((Cell.Top > 0) AND (Where.Y < FGrid.ClientHeight) AND (Cell.Top + FGrid.RowHeights[Result] > FGrid.ClientHeight), 'the row must be cut by the lower border');
end;


{ The press scrolls the grid, so another row lies under the mouse when the button goes up }
procedure TTestSortTableGrid.HalfVisibleRow_Click_SelectsThatRow;
VAR
  Row: Integer;
  Id: string;
  Where: TPoint;
begin
  Row:= halfVisibleRow(Where);
  Id := FTable.IdOfRow(Row);
  FGrid.Perform(WM_LBUTTONDOWN, MK_LBUTTON, MakeLParam(Where.X, Where.Y));
  FGrid.Perform(WM_LBUTTONUP,   0,          MakeLParam(Where.X, Where.Y));
  Assert.IsTrue(FGrid.TopRow > 1, 'the grid must scroll, else this test proves nothing');
  Assert.AreEqual(Id, FTable.SelectedId);
  Assert.AreEqual('sel ' + Id + ', click ' + Id + ', ', FEvents);
  Assert.IsTrue(FGrid.CellRect(0, Row).Contains(FTable.ClickedAt), 'ClickedAt lies in the row where it stands now');

  { # The next click, on a row that shows completely }
  FEvents:= '';
  click(0, FGrid.TopRow);
  Assert.AreEqual(FTable.IdOfRow(FGrid.TopRow), FTable.SelectedId);
end;


procedure TTestSortTableGrid.HalfVisibleRow_DoubleClick_SelectsThatRow;
VAR
  Id: string;
  Where: TPoint;
begin
  halfVisibleRow(Where);
  Id:= FTable.IdOfRow(FGrid.TopRow + FGrid.VisibleRowCount);
  FGrid.Perform(WM_LBUTTONDOWN,   MK_LBUTTON, MakeLParam(Where.X, Where.Y));
  FGrid.Perform(WM_LBUTTONUP,     0,          MakeLParam(Where.X, Where.Y));
  FGrid.Perform(WM_LBUTTONDBLCLK, MK_LBUTTON, MakeLParam(Where.X, Where.Y));
  FGrid.Perform(WM_LBUTTONUP,     0,          MakeLParam(Where.X, Where.Y));
  Assert.AreEqual(Id, FTable.SelectedId);
  Assert.AreEqual('sel ' + Id + ', click ' + Id + ', ', FEvents);
end;


{ While the button is down, the timer of TCustomGrid selects one row more each time the mouse stands below the last complete row }
procedure TTestSortTableGrid.HalfVisibleRow_LongPress_SelectsThatRow;
VAR
  Id: string;
  Where: TPoint;
  i: Integer;
begin
  halfVisibleRow(Where);
  Id:= FTable.IdOfRow(FGrid.TopRow + FGrid.VisibleRowCount);
  FGrid.Perform(WM_LBUTTONDOWN, MK_LBUTTON, MakeLParam(Where.X, Where.Y));
  for i:= 1 to 3 do
   begin
    FGrid.Perform(WM_TIMER, 1, 0);
    FGrid.Perform(WM_MOUSEMOVE, MK_LBUTTON, MakeLParam(Where.X + i, Where.Y));
   end;
  FGrid.Perform(WM_LBUTTONUP, 0, MakeLParam(Where.X, Where.Y));
  Assert.AreEqual(Id, FTable.SelectedId);
end;


procedure TTestSortTableGrid.RowEvents_Keyboard;
begin
  FTable.Show('T', threeRows);
  FGrid.Perform(WM_KEYDOWN, VK_DOWN, 0);
  FGrid.Perform(WM_KEYDOWN, VK_DOWN, 0);
  FGrid.Perform(WM_KEYDOWN, VK_DOWN, 0);
  Assert.AreEqual('sel id-b, sel id-a, ', FEvents, 'The third key finds no row below');
end;


{ Ctrl + Down scrolls the grid and keeps the selection (TCustomGrid.KeyDown), so no record gets selected }
procedure TTestSortTableGrid.RowEvents_CtrlDown_KeepsSelection;
begin
  FTable.Show('T', manyRows(50));
  setModifierKeys(TRUE);
  TRY
    FGrid.Perform(WM_KEYDOWN, VK_DOWN, 0);
    FGrid.Perform(WM_KEYDOWN, VK_DOWN, 0);
    FGrid.Perform(WM_KEYDOWN, VK_DOWN, 0);
  FINALLY
    setModifierKeys(FALSE);
  END;
  Assert.AreEqual('', FEvents);
  Assert.AreEqual(1, FGrid.Row);
  Assert.AreEqual(4, FGrid.TopRow, 'the keys scrolled the grid');

  FGrid.TopRow:= 1;
  FGrid.Perform(WM_KEYDOWN, VK_DOWN, 0);
  Assert.AreEqual('sel id49, ', FEvents, 'Without Ctrl the same key selects the next record');
end;


procedure TTestSortTableGrid.rowMenu(Sender: TObject; CONST RowId: string);
begin
  FEvents:= FEvents + 'menu ' + RowId + ', ';
end;


{ Rows on screen: Gamma, Beta, Alpha }
procedure TTestSortTableGrid.RowMenu_OnlySelectsAndTells;
VAR Where: TPoint;
begin
  FTable.OnRowMenu:= rowMenu;
  FTable.Show('T', threeRows);
  Where:= FGrid.CellRect(0, 3).CenterPoint;
  FGrid.Perform(WM_RBUTTONDOWN, MK_RBUTTON, MakeLParam(Where.X, Where.Y));
  FGrid.Perform(WM_RBUTTONUP,   0,          MakeLParam(Where.X, Where.Y));
  Assert.AreEqual('menu id-a, ', FEvents, 'neither OnRowSelected nor OnRowClicked');
  Assert.AreEqual('id-a', FTable.SelectedId);
  Assert.AreEqual(Where.Y, FTable.ClickedAt.Y);
end;


procedure TTestSortTableGrid.RowMenu_NotOnHeaderOrBelow;
VAR Where: TPoint;
begin
  FTable.OnRowMenu:= rowMenu;
  FTable.Show('T', threeRows);
  Where:= FGrid.CellRect(0, 0).CenterPoint;
  FGrid.Perform(WM_RBUTTONDOWN, MK_RBUTTON, MakeLParam(Where.X, Where.Y));
  FGrid.Perform(WM_RBUTTONDOWN, MK_RBUTTON, MakeLParam(Where.X, FGrid.CellRect(0, 3).Bottom + 20));
  Assert.AreEqual('', FEvents);
  Assert.AreEqual('id-g', FTable.SelectedId, 'Gamma, the first row, stays selected');
end;


{ The default dark blue of a marked row, #20385A; TColor is $BBGGRR }
procedure TTestSortTableGrid.RowColor_SelectedRow_HasItsOwnFill;
begin
  FTable.OnRowColor:= redAlpha;
  FGrid.OnDrawCell:= drawColoredCell;
  FGrid.DefaultDrawing:= FALSE;
  FGrid.DefaultRowHeight:= 40;
  FGrid.Font.Height:= -20;
  FTable.Show('T', threeRows);
  FTable.Select('id-a');
  Assert.IsTrue(countPixels(0, 3, $5A3820) > 100, 'the fill of the selected row');
  Assert.IsTrue(countPixels(0, 3, clRed) > 5, 'its text');
  FTable.Select('id-g');
  Assert.AreEqual(0, countPixels(0, 3, $5A3820), 'not selected');
  Assert.IsTrue(countPixels(0, 3, clRed) > 5, 'the text of the row that is not selected');
end;


procedure TTestSortTableGrid.drawColoredCell(Sender: TObject; ACol, ARow: LongInt; Rect: TRect; State: TGridDrawState);
begin
  FTable.DrawColored(ACol, ARow, Rect, gdSelected in State);
end;


procedure TTestSortTableGrid.sorted(Sender: TObject);
begin
  FEvents:= FEvents + 'sorted ' + FTable.IdOfRow(1) + ', ';
end;


procedure TTestSortTableGrid.Sorted_OncePerClickOnAHeader;
begin
  FTable.OnSorted:= sorted;
  FTable.Show('T', threeRows);
  FTable.Show('T', threeRows(500));
  FTable.Show('Other', manyRows(30));
  FTable.Show('T', threeRows);
  Assert.AreEqual('', FEvents, 'not for Show');
  click(0, 0);
  click(0, 0);
  Assert.AreEqual('sorted id-a, sorted id-g, ', FEvents, 'the rows stand at their new places');
end;


procedure TTestSortTableGrid.RowEvents_NotForRefillSortOrHeader;
begin
  FTable.Show('T', threeRows);
  FTable.Show('T', threeRows(500));
  FTable.Show('Other', manyRows(30));
  FTable.Show('T', threeRows);
  click(0, 0);
  click(0, 0, TRUE);
  Assert.AreEqual('', FEvents);
end;


{ The same table name with other rows }
procedure TTestSortTableGrid.StartAfresh_FitsWidthsKeepsSort;
VAR T: TSortTable;
begin
  FTable.Show('Same', threeRows);
  click(0, 0);
  Assert.AreEqual('NAME' + UP, FGrid.Cells[0, 0]);
  T:= threeRows;
  T.AddRow('id-w', [TextCell(StringOfChar('W', 200)), NumberCell(1, '1')]);
  FTable.Show('Same', T);
  Assert.IsTrue(FGrid.ColWidths[0] < 1000, 'A refill keeps the width');
  FGrid.Row:= 3;
  FTable.StartAfresh;
  FTable.Show('Same', T);
  Assert.IsTrue(FGrid.ColWidths[0] > 1000, 'Fitted again');
  Assert.AreEqual('NAME' + UP, FGrid.Cells[0, 0], 'The sort of the user');
  Assert.AreEqual(1, FGrid.Row);
end;


{ The room that the columns and their lines take }
function TTestSortTableGrid.usedWidth: Integer;
VAR Col: Integer;
begin
  Result:= 0;
  for Col:= 0 to FGrid.ColCount - 1 do
    Result:= Result + FGrid.ColWidths[Col] + FGrid.GridLineWidth;
end;


{ One column of long texts between short ones, as a list of jobs }
function jobRows(CONST Job: string): TSortTable;
begin
  Result:= Default(TSortTable);
  Result.Columns:= ['PRI', 'JOB', 'N', 'LIST'];
  Result.DefaultSort:= TTableSort.Create('N', TRUE);
  Result.FitToGrid:= TRUE;
  Result.AddRow('id-1', [TextCell('P1'), TextCell(Job),     NumberCell(1, '1'), TextCell('list.txt')]);
  Result.AddRow('id-2', [TextCell('P2'), TextCell('Short'), NumberCell(2, '2'), TextCell('list.txt')]);
end;


procedure TTestSortTableGrid.CutText_GetsTheFreeWidth;
VAR T: TSortTable;
begin
  T:= threeRows;
  T.AddRow('id-w', [TextCell(StringOfChar('W', 200)), NumberCell(1, '1')]);
  FTable.Show('Wide', T);
  Assert.IsTrue(FGrid.ColWidths[0] > 1000, 'Not fitted: as wide as the text');
  T.FitToGrid:= TRUE;
  FTable.Show('Fitted', T);
  Assert.AreEqual(FGrid.ClientWidth, usedWidth);
  Assert.IsTrue(FGrid.ColWidths[1] < FGrid.ScaleValue(60), 'A narrow column keeps its own width');
end;


{ More columns and then fewer, under one name }
procedure TTestSortTableGrid.SameName_OtherColumns_MeasuredAgain;
VAR Few: TSortTable;
begin
  Few:= threeRows;
  Few.FitToGrid:= TRUE;
  FTable.Show('Q', Few);
  FTable.Select('id-a');
  FTable.Show('Q', jobRows(StringOfChar('W', 200)));
  Assert.AreEqual(4, FGrid.ColCount);
  Assert.AreEqual(FGrid.ClientWidth, usedWidth, 'more columns');

  FTable.Show('Q', Few);
  Assert.AreEqual(2, FGrid.ColCount);
  Assert.AreEqual('Gamma,Beta,Alpha', names);
end;


procedure TTestSortTableGrid.Resize_ColumnsFollow;
VAR Pri, List: Integer;
begin
  FTable.Show('Q', jobRows(StringOfChar('W', 200)));
  Pri := FGrid.ColWidths[0];
  List:= FGrid.ColWidths[3];
  FGrid.Width:= 1300;
  Assert.AreEqual(FGrid.ClientWidth, usedWidth, 'wider');
  FGrid.Width:= 420;
  Assert.AreEqual(FGrid.ClientWidth, usedWidth, 'narrower');
  Assert.AreEqual(Pri,  FGrid.ColWidths[0]);
  Assert.AreEqual(List, FGrid.ColWidths[3]);
end;


procedure TTestSortTableGrid.Resize_DraggedColumnStays;
begin
  FTable.Show('Q', jobRows(StringOfChar('W', 200)));
  FGrid.ColWidths[3]:= 133;
  FGrid.Width:= 900;
  Assert.AreEqual(133, FGrid.ColWidths[3]);
  Assert.AreEqual(FGrid.ClientWidth, usedWidth);
  FGrid.Width:= 700;
  Assert.AreEqual(133, FGrid.ColWidths[3], 'after a second resize');
  Assert.AreEqual(FGrid.ClientWidth, usedWidth);

  FGrid.ColWidths[1]:= 900;       { More than its share of the grid }
  FGrid.Width:= 600;
  Assert.AreEqual(900, FGrid.ColWidths[1], 'dragged wider than the grid');
end;


{ With the mouse, from the right border of the header of column Col to the place NewX }
procedure TTestSortTableGrid.dragBorder(Col, NewX: Integer);
VAR Cell: TRect;
begin
  Cell:= FGrid.CellRect(Col, 0);
  FGrid.Perform(WM_LBUTTONDOWN, MK_LBUTTON, MakeLParam(Cell.Right, 5));
  FGrid.Perform(WM_MOUSEMOVE,   MK_LBUTTON, MakeLParam(NewX, 5));
  FGrid.Perform(WM_LBUTTONUP,   0,          MakeLParam(NewX, 5));
end;


procedure TTestSortTableGrid.Drag_NarrowerThanTheTitle_TitleStaysWhole;
VAR
  Large: Boolean;
  TitleW: Integer;
begin
  for Large:= FALSE to TRUE do
   begin
    FTable.Large:= Large;
    FTable.Show('Q' + BoolToStr(Large, TRUE), jobRows(StringOfChar('W', 200)));
    dragBorder(0, 170);
    Assert.IsTrue(Abs(FGrid.ColWidths[0] - 170) <= 2, 'the drag takes the border: ' + IntToStr(FGrid.ColWidths[0]));
    dragBorder(0, 8);
    FGrid.Canvas.Font:= FGrid.Font;
    TitleW:= FGrid.Canvas.TextWidth('PRI ' + #$25BC);
    Assert.IsTrue(FGrid.ColWidths[0] > TitleW, 'large=' + BoolToStr(Large, TRUE) + ': column ' + IntToStr(FGrid.ColWidths[0]) + ', title ' + IntToStr(TitleW));
    Assert.IsTrue(FGrid.ColWidths[0] < TitleW + 30, 'not wider than the title needs');
   end;
end;


procedure TTestSortTableGrid.Drag_Wider_StaysAsDragged;
begin
  FTable.Show('Q', jobRows(StringOfChar('W', 200)));
  dragBorder(0, 170);
  Assert.IsTrue(Abs(FGrid.ColWidths[0] - 170) <= 2, 'width ' + IntToStr(FGrid.ColWidths[0]));
  Assert.AreEqual(FGrid.ClientWidth, usedWidth, 'the others share the rest at once');
end;


procedure TTestSortTableGrid.Drag_TableWithItsOwnWidths_NoLeastWidth;
VAR Table: TSortTable;
begin
  Table:= jobRows('A job');
  Table.FitToGrid:= FALSE;
  FTable.Show('Q', Table);
  dragBorder(0, 8);
  Assert.IsTrue(FGrid.ColWidths[0] < 14, 'width ' + IntToStr(FGrid.ColWidths[0]));
end;


procedure TTestSortTableGrid.Resize_CompleteTexts_NoGap;
VAR Used: Integer;
begin
  FTable.Show('Q', jobRows('A job'));
  Used:= usedWidth;
  Assert.IsTrue(Used < FGrid.ClientWidth);
  FGrid.Width:= 1300;
  Assert.AreEqual(Used, usedWidth);
end;


{ A new scale changes the font and the column widths; the user dragged none of them }
procedure TTestSortTableGrid.NewScale_MeasuredAgain;
VAR Pri: Integer;
begin
  FGrid.ScaleForPPI(96);
  FTable.Show('Q', jobRows(StringOfChar('W', 200)));
  Pri:= FGrid.ColWidths[0];
  FGrid.ScaleForPPI(192);
  FTable.FitWidth;
  Assert.IsTrue(FGrid.ColWidths[0] > Pri, 'the short column has the new scale');
  FGrid.Width:= 1500;
  Assert.AreEqual(FGrid.ClientWidth, usedWidth);
end;


function TTestSortTableGrid.redAlpha(Sender: TObject; CONST RowId: string): TColor;
begin
  if RowId = 'id-a'
  then Result:= clRed
  else Result:= clNone;
end;


{ By N, highest first: Gamma, Beta, Alpha. After a click on NAME: Alpha, Beta, Gamma. }
procedure TTestSortTableGrid.RowColor_FollowsTheRecordWhenSorted;
begin
  FTable.OnRowColor:= redAlpha;
  FTable.Show('T', threeRows);
  Assert.AreEqual(Integer(clNone), Integer(FTable.RowColor(0)), 'the header');
  Assert.AreEqual(Integer(clNone), Integer(FTable.RowColor(1)), 'Gamma');
  Assert.AreEqual(Integer(clRed),  Integer(FTable.RowColor(3)), 'Alpha');
  Assert.AreEqual(Integer(clNone), Integer(FTable.RowColor(4)), 'below the last row');

  click(0, 0);
  Assert.AreEqual(Integer(clRed),  Integer(FTable.RowColor(1)), 'Alpha moved to the top');
  Assert.AreEqual(Integer(clNone), Integer(FTable.RowColor(3)), 'Gamma');
  Assert.IsTrue (FTable.DrawColored(0, 1, FGrid.CellRect(0, 1), FALSE));
  Assert.IsFalse(FTable.DrawColored(0, 3, FGrid.CellRect(0, 3), FALSE));
end;


{ Paints the grid on navy with the style of the test program, whose table text is black, and looks at the row below the selected one }
procedure TTestSortTableGrid.NormalRow_OnNavy_IsPaintedInWhite;
CONST NAVY = TColor($392216);
VAR
  Picture: Vcl.Graphics.TBitmap;
  Cell: TRect;
  X, Y, White, Dark: Integer;
begin
  FreeAndNil(FTable);
  FGrid.Color:= NAVY;
  FGrid.Font.Height:= -18;
  FGrid.Font.Style := [fsBold];                   { Thick letters, so that some pixels have the pure colour }
  FGrid.StyleElements:= [seFont, seBorder];       { The skin does not paint the background, but it still gives the text colour }
  FTable:= TSortTableGrid.Create(FGrid, iniFile);
  FTable.Show('T', threeRows);
  Picture:= Vcl.Graphics.TBitmap.Create;
  TRY
    Picture.SetSize(FGrid.Width, FGrid.Height);
    FGrid.PaintTo(Picture.Canvas, 0, 0);
    Cell := FGrid.CellRect(0, 2);
    White:= 0;
    Dark := 0;
    for Y:= Cell.Top + 2 to Cell.Bottom - 3 do
      for X:= Cell.Left + 2 to Cell.Right - 3 do
       begin
        if Picture.Canvas.Pixels[X, Y] = clWhite then Inc(White);
        if Picture.Canvas.Pixels[X, Y] = clBlack then Inc(Dark);
       end;
    Assert.AreEqual(Integer(NAVY), Integer(Picture.Canvas.Pixels[Cell.Right - 3, Cell.Top + 2]), 'the background');
    Assert.AreEqual(0, Dark, 'black pixels on the navy background');
    Assert.IsTrue(White > 5, 'white pixels of the text: ' + IntToStr(White));
  FINALLY
    FreeAndNil(Picture);
  END;
end;


procedure TTestSortTableGrid.drawCell(Sender: TObject; ACol, ARow: LongInt; Rect: TRect; State: TGridDrawState);
begin
  FTable.DrawHeader(ACol, ARow, Rect, State);
end;


{ The test program has the Windows theme: a light header, and no text colour for it. The white text of the rows must not get there. }
procedure TTestSortTableGrid.Header_WindowsTheme_IsReadable;
VAR
  Picture: Vcl.Graphics.TBitmap;
  Cell: TRect;
  X, Y, Light, Dark: Integer;
begin
  FreeAndNil(FTable);
  FGrid.Color:= TColor($392216);
  FTable:= TSortTableGrid.Create(FGrid, iniFile);
  FTable.Show('T', threeRows);
  FGrid.OnDrawCell:= drawCell;
  Picture:= Vcl.Graphics.TBitmap.Create;
  TRY
    Picture.SetSize(FGrid.Width, FGrid.Height);
    FGrid.PaintTo(Picture.Canvas, 0, 0);
    Cell := FGrid.CellRect(0, 0);
    Light:= 0;
    Dark := 0;
    for Y:= Cell.Top + 2 to Cell.Bottom - 3 do
      for X:= Cell.Left + 2 to Cell.Right - 3 do
       begin
        if Picture.Canvas.Pixels[X, Y] AND $FF > $D0 then Inc(Light);
        if Picture.Canvas.Pixels[X, Y] AND $FF < $30 then Inc(Dark);
       end;
    Assert.IsTrue(Light > Dark, 'the light header: ' + IntToStr(Light) + ' light, ' + IntToStr(Dark) + ' dark pixels');
    Assert.IsTrue(Dark > 5, 'dark pixels of the text: ' + IntToStr(Dark));
  FINALLY
    FreeAndNil(Picture);
  END;
end;


{ The message with which the VCL asks a control for its hint (TApplication.ActivateHint). TRUE: the hint shows, and it stays while the mouse is inside Area. }
function TTestSortTableGrid.asksHint(X, Y: Integer; OUT Area: TRect): Boolean;
VAR Info: Vcl.Controls.THintInfo;
begin
  Info:= Default(Vcl.Controls.THintInfo);
  Info.HintControl:= FGrid;
  Info.HintStr    := FGrid.Hint;
  Info.CursorPos  := Point(X, Y);
  Info.CursorRect := FGrid.ClientRect;
  Result:= FGrid.Perform(CM_HINTSHOW, 0, LPARAM(@Info)) = 0;
  Area  := Info.CursorRect;
end;


{ Else the hint covers the rows that the user wants to read }
procedure TTestSortTableGrid.Hint_HeaderOnly_NoneOverTheRows;
VAR
  Row, HeaderH: Integer;
  Area: TRect;
begin
  FTable.Show('Many', manyRows(50));
  FTable.HintOnHeaderOnly:= TRUE;
  FGrid.Hint:= 'Click a column header to sort the table';
  for Row:= 1 to 5 do
    Assert.IsFalse(asksHint(10, FGrid.CellRect(0, Row).CenterPoint.Y, Area), 'row ' + IntToStr(Row));
  HeaderH:= FGrid.RowHeights[0];
  Assert.IsTrue (asksHint(10, HeaderH div 2, Area), 'the header');
  Assert.IsTrue (Area.Contains(Point(10, HeaderH div 2)));
  Assert.IsFalse(Area.Contains(Point(10, FGrid.CellRect(0, 1).CenterPoint.Y)), 'the hint of the header goes away when the mouse moves down to a row');
  Assert.IsTrue (asksHint(FGrid.ClientWidth - 3, HeaderH div 2, Area), 'right of the last column');

  FGrid.TopRow:= 20;
  Assert.IsFalse(asksHint(10, FGrid.CellRect(0, 22).CenterPoint.Y, Area), 'after a scroll');
  Assert.IsTrue (asksHint(10, HeaderH div 2, Area), 'the header after a scroll');
  FGrid.Hint:= 'Another text, as after a resize';
  FGrid.Width:= 300;
  FTable.Show('Many', manyRows(3));
  FGrid.TopRow:= 1;                  { The refill keeps the scroll position }
  Assert.IsFalse(FGrid.CellRect(0, 1).IsEmpty, 'row 1 is on screen');
  Assert.IsFalse(asksHint(10, FGrid.CellRect(0, 1).CenterPoint.Y, Area), 'after a resize and a refill');
  Assert.IsFalse(asksHint(10, FGrid.CellRect(0, 3).Bottom + 10, Area), 'below the last row');
end;


procedure TTestSortTableGrid.Hint_OtherTables_Everywhere;
VAR Area: TRect;
begin
  FTable.Show('T', threeRows);
  Assert.IsTrue(asksHint(10, FGrid.CellRect(0, 0).CenterPoint.Y, Area), 'the header');
  Assert.IsTrue(asksHint(10, FGrid.CellRect(0, 2).CenterPoint.Y, Area), 'a row');
  Assert.IsTrue(Area = FGrid.ClientRect);
  FTable.HintOnHeaderOnly:= TRUE;
  FTable.HintOnHeaderOnly:= FALSE;
  Assert.IsTrue(asksHint(10, FGrid.CellRect(0, 2).CenterPoint.Y, Area), 'the next table in the same grid');
end;


procedure TTestSortTableGrid.RowColor_NoEvent_NothingDrawn;
begin
  FTable.Show('T', threeRows);
  Assert.AreEqual(Integer(clNone), Integer(FTable.RowColor(1)));
  Assert.IsFalse(FTable.DrawColored(0, 1, FGrid.CellRect(0, 1), FALSE));
end;


{ A grid with rows of 30, no vertical lines and wider lines: not the numbers that a new grid has }
procedure TTestSortTableGrid.Large_Off_GivesTheOldLookBack;
begin
  FGrid.DefaultRowHeight:= 30;
  FGrid.GridLineWidth:= 2;
  FGrid.Options:= FGrid.Options - [goFixedVertLine];
  FTable.Show('T', threeRows);
  FTable.Large:= TRUE;
  Assert.AreEqual(FGrid.ScaleValue(26), FGrid.DefaultRowHeight);
  Assert.AreEqual(0, FGrid.GridLineWidth);
  Assert.IsFalse(FGrid.DefaultDrawing);
  Assert.IsFalse(goFixedHorzLine in FGrid.Options);

  FTable.Large:= FALSE;
  Assert.AreEqual(30, FGrid.DefaultRowHeight);
  Assert.AreEqual(2,  FGrid.GridLineWidth);
  Assert.IsTrue (FGrid.DefaultDrawing);
  Assert.IsTrue (goFixedHorzLine in FGrid.Options);
  Assert.IsFalse(goFixedVertLine in FGrid.Options, 'the grid had none');
end;


{ 22 pixels at 96 PPI are 44 at 192 }
procedure TTestSortTableGrid.Large_ScaleChangedMeanwhile_RowHeightFollows;
begin
  FGrid.ScaleForPPI(96);
  FGrid.DefaultRowHeight:= 22;
  FTable.Show('T', threeRows);
  FTable.Large:= TRUE;
  FGrid.ScaleForPPI(192);
  FTable.Large:= FALSE;
  Assert.AreEqual(44, FGrid.DefaultRowHeight);
end;


{ Puts the grid on a panel and scales the panel to 150 % of the scale of the monitor.
  With a window handle CurrentPPI gives the scale of the monitor, whatever ScaleForPPI did, so the grid must have one. }
function TTestSortTableGrid.scaledPanel: TPanel;
VAR Monitor: Integer;
begin
  Result:= TPanel.Create(FForm);
  Result.Parent:= FForm;
  Result.SetBounds(0, 0, 600, 300);
  FGrid.Parent:= Result;
  FGrid.HandleNeeded;
  Monitor:= FGrid.CurrentPPI;
  Result.ScaleForPPI(Monitor * 3 div 2);
  Assert.AreEqual(Monitor, FGrid.CurrentPPI, 'the scale of the monitor');
  Assert.AreEqual(150, MulDiv(FGrid.ScaleValue(1000), 96, Monitor * 10), 'the scale of the grid');
end;


{ 31 pixels at 150 % are no whole number at 100 %: the height must come back exactly, each time }
procedure TTestSortTableGrid.Large_ScaledParent_RowHeightComesBack;
VAR i: Integer;
begin
  scaledPanel;
  FTable.Show('T', threeRows);
  Assert.AreEqual(33, FGrid.DefaultRowHeight, 'the VCL scaled the 22 pixels');
  FTable.Large:= TRUE;
  Assert.AreEqual(FGrid.ScaleValue(26), FGrid.DefaultRowHeight);
  FTable.Large:= FALSE;
  Assert.AreEqual(33, FGrid.DefaultRowHeight);

  FGrid.DefaultRowHeight:= 31;
  for i:= 1 to 3 do
   begin
    FTable.Large:= TRUE;
    FTable.Large:= FALSE;
    Assert.AreEqual(31, FGrid.DefaultRowHeight);
   end;
end;


procedure TTestSortTableGrid.Large_ScaledParent_ScaledBackMeanwhile;
VAR Panel: TPanel;
begin
  Panel:= scaledPanel;
  FTable.Show('T', threeRows);
  FTable.Large:= TRUE;
  Panel.ScaleForPPI(FGrid.CurrentPPI);
  FTable.Large:= FALSE;
  Assert.AreEqual(22, FGrid.DefaultRowHeight);
end;


{ Both kinds of table: one that keeps its widths and one that fills the grid }
procedure TTestSortTableGrid.Large_ScaledParent_WidthsAndFontComeBack;
VAR
  Fit: Boolean;
  FontH: Integer;
  Before: string;
  Data: TSortTable;

  function widths: string;
  VAR Col: Integer;
  begin
    Result:= '';
    for Col:= 0 to FGrid.ColCount - 1 do
      Result:= Result + IntToStr(FGrid.ColWidths[Col]) + ' ';
  end;

begin
  scaledPanel;
  FontH:= FGrid.Font.Height;
  for Fit:= FALSE to TRUE do
   begin
    Data:= threeRows;
    Data.FitToGrid:= Fit;
    FTable.Show('T', Data);
    Before:= widths;
    FTable.Large:= TRUE;
    FTable.Large:= FALSE;
    Assert.AreEqual(Before, widths, 'FitToGrid = ' + BoolToStr(Fit, TRUE));
    Assert.AreEqual(FontH, FGrid.Font.Height);
   end;
end;


procedure TTestSortTableGrid.drawLargeCell(Sender: TObject; ACol, ARow: LongInt; Rect: TRect; State: TGridDrawState);
begin
  FTable.DrawLarge(ACol, ARow, Rect, gdSelected in State, FInk, FBold);
end;


{ How many pixels of the cell have exactly this colour }
function TTestSortTableGrid.countPixels(Col, Row: Integer; Color: TColor): Integer;
VAR
  Picture: Vcl.Graphics.TBitmap;
  Cell: TRect;
  X, Y: Integer;
begin
  Result := 0;
  FFirstX:= -1;
  FGrid.BorderStyle:= bsNone;          { PaintTo moves the cells by the width of the border }
  Picture:= Vcl.Graphics.TBitmap.Create;
  TRY
    Picture.SetSize(FGrid.Width, FGrid.Height);
    FGrid.PaintTo(Picture.Canvas, 0, 0);
    Cell:= FGrid.CellRect(Col, Row);
    for Y:= Cell.Top to Cell.Bottom - 1 do
      for X:= Cell.Left to Cell.Right - 1 do
        if Picture.Canvas.Pixels[X, Y] = Color then
         begin
          Inc(Result);
          if (FFirstX < 0) OR (X - Cell.Left < FFirstX)
          then FFirstX:= X - Cell.Left;
         end;
  FINALLY
    FreeAndNil(Picture);
  END;
end;


{ Bold signs at a large size, so that some pixels have the pure colour }
procedure TTestSortTableGrid.DrawLarge_Mark_HasItsOwnColour;
VAR T: TSortTable;
begin
  T:= threeRows;
  T.Rows[0][0]:= 'HHH#HHH';
  FGrid.Font.Size := 14;
  FGrid.Font.Style:= [fsBold];
  FGrid.OnDrawCell:= drawLargeCell;
  FTable.TextInk:= clLime;
  FTable.MarkInk:= clFuchsia;
  FTable.Show('T', T);
  FTable.Large:= TRUE;
  Assert.AreEqual(0, countPixels(0, 2, clFuchsia), 'no sign set');
  Assert.IsTrue(countPixels(0, 2, clLime) > 5, 'the normal text');

  FTable.Mark:= '#';
  Assert.IsTrue(countPixels(0, 2, clFuchsia) > 5, 'from the sign on');
  Assert.IsTrue(countPixels(0, 2, clLime) > 5, 'before the sign');
  Assert.AreEqual(0, countPixels(0, 3, clFuchsia), 'a text without the sign');
end;


procedure TTestSortTableGrid.DrawLarge_SelectedRow_PickedFill;
begin
  FGrid.OnDrawCell := drawLargeCell;
  FTable.PickedFill:= clTeal;
  FTable.RowLine   := clRed;
  FTable.Show('T', threeRows);
  FTable.Large:= TRUE;
  Assert.IsTrue(countPixels(0, 1, clTeal) > 100, 'the selected row');
  Assert.AreEqual(0, countPixels(0, 2, clTeal), 'another row');
  Assert.AreEqual(FGrid.ColWidths[0], countPixels(0, 2, clRed), 'one line below the row');
end;


{ Row 1 is the selected one, row 4 has no value in its second column }
function inkRows: TSortTable;
begin
  Result:= threeRows;
  Result.AddRow('id-n', [TextCell('HHH'), NoValueCell('HHH')]);
end;


procedure TTestSortTableGrid.DrawLarge_HeaderInkAndLine;
begin
  FGrid.Font.Height:= -24;
  FGrid.Font.Style := [fsBold];
  FGrid.OnDrawCell := drawLargeCell;
  FTable.HeaderInk := clLime;
  FTable.HeaderLine:= clBlue;
  FTable.Show('T', inkRows);
  FTable.Large:= TRUE;
  Assert.IsTrue(countPixels(0, 0, clLime) > 5, 'the text');
  Assert.AreEqual(FGrid.ColWidths[0], countPixels(0, 0, clBlue), 'one line below the header');
  Assert.AreEqual(0, countPixels(0, 2, clLime) + countPixels(0, 2, clBlue), 'a row');
end;


procedure TTestSortTableGrid.DrawLarge_NoValue_MutedInk;
begin
  FGrid.Font.Height:= -20;
  FGrid.Font.Style := [fsBold];
  FGrid.OnDrawCell := drawLargeCell;
  FTable.MutedInk:= clFuchsia;
  FTable.Show('T', inkRows);
  FTable.Large:= TRUE;
  Assert.IsTrue(countPixels(1, 4, clFuchsia) > 5, 'no value');
  Assert.AreEqual(0, countPixels(0, 4, clFuchsia), 'the text beside it');
end;


procedure TTestSortTableGrid.DrawLarge_InkOfTheCaller;
begin
  FGrid.Font.Height:= -20;
  FGrid.Font.Style := [fsBold];
  FGrid.OnDrawCell := drawLargeCell;
  FTable.TextInk:= clLime;
  FTable.Show('T', inkRows);
  FTable.Large:= TRUE;
  FInk:= clAqua;
  Assert.IsTrue(countPixels(0, 4, clAqua) > 5);
  Assert.AreEqual(0, countPixels(0, 4, clLime), 'the normal ink');
end;


{ Bold letters leave less of the background }
procedure TTestSortTableGrid.DrawLarge_BoldOfTheCaller;
VAR Free: Integer;
begin
  FGrid.Font.Height:= -20;
  FGrid.OnDrawCell := drawLargeCell;
  FTable.Show('T', inkRows);
  FTable.Large:= TRUE;
  Free:= countPixels(0, 4, ColorToRGB(FGrid.Color));
  Assert.IsTrue(Free > 100, 'the background');
  FBold:= TRUE;
  Assert.IsTrue(countPixels(0, 4, ColorToRGB(FGrid.Color)) < Free);
end;


{ "9" and "100" in one column: at the right, the short one starts later. "Alpha" and "HHH" both start at the left. }
procedure TTestSortTableGrid.DrawLarge_AmountsAtTheRight;
VAR Long: Integer;
begin
  FGrid.Font.Height:= -20;
  FGrid.Font.Style := [fsBold];
  FGrid.OnDrawCell := drawLargeCell;
  FTable.TextInk:= clLime;
  FTable.Show('T', threeRows);
  FTable.Large:= TRUE;
  Assert.IsTrue(countPixels(1, 1, clLime) > 5, '100');
  Long:= FFirstX;
  Assert.IsTrue(countPixels(1, 3, clLime) > 5, '9');
  Assert.IsTrue(FFirstX > Long + 10, '100 starts at ' + IntToStr(Long) + ', 9 at ' + IntToStr(FFirstX));
  Assert.IsTrue(countPixels(0, 3, clLime) > 5, 'Alpha');
  Assert.IsTrue(FFirstX < 15, 'a text starts at the left: ' + IntToStr(FFirstX));
end;


{ 20 short names and one of 200 letters. The second column asks for more, so the free width goes there. }
procedure TTestSortTableGrid.Large_OneLongTextDoesNotWidenTheColumn;
VAR
  T: TSortTable;
  i: Integer;
begin
  T:= Default(TSortTable);
  T.Columns:= ['NAME', 'JOB'];
  T.DefaultSort:= TTableSort.Create('JOB', FALSE);
  for i:= 1 to 20 do
    T.AddRow('id' + IntToStr(i), [TextCell('ab'), TextCell(StringOfChar('W', 20))]);
  T.AddRow('long', [TextCell(StringOfChar('W', 200)), TextCell(StringOfChar('W', 20))]);
  FGrid.Width:= 1300;
  FTable.Large:= TRUE;
  FTable.Show('T', T);
  Assert.IsTrue(FGrid.ColWidths[0] < FGrid.ScaleValue(150), 'width ' + IntToStr(FGrid.ColWidths[0]));
end;


procedure TTestSortTableGrid.Select_NoEvent_UnknownIdIgnored;
begin
  FTable.Show('T', threeRows);
  FTable.Select('id-a');
  Assert.AreEqual('id-a', FTable.SelectedId);
  FTable.Select('nobody');
  Assert.AreEqual('id-a', FTable.SelectedId, 'an unknown id');
  Assert.AreEqual('', FEvents);
end;


{ On screen: Gamma, Beta, Alpha. Built: Beta, Alpha, Gamma. }
procedure TTestSortTableGrid.SelectTop_FirstRowOnScreen;
begin
  FTable.Show('T', threeRows);
  FTable.Select('id-a');
  FTable.SelectTop;
  Assert.AreEqual('id-g', FTable.SelectedId);
  Assert.AreEqual('', FEvents);
end;


procedure TTestSortTableGrid.MeasureAgain_DropsTheDraggedWidth;
VAR Fitted: Integer;
begin
  FTable.Show('T', threeRows);
  Fitted:= FGrid.ColWidths[0];
  FGrid.ColWidths[0]:= 300;
  FTable.MeasureAgain;
  Assert.AreEqual(Fitted, FGrid.ColWidths[0]);
end;


{ The grid lives longer than the object: a handler that stays would run in freed memory }
procedure TTestSortTableGrid.Destroy_GivesTheGridBack;
VAR Proc: TWndMethod;
begin
  FTable.Show('T', threeRows);
  FreeAndNil(FTable);
  Proc:= FGrid.WindowProc;
  Assert.IsTrue(TMethod(Proc).Data = Pointer(FGrid), 'WindowProc');
  Assert.IsFalse(Assigned(FGrid.OnFixedCellClick), 'OnFixedCellClick');
  Assert.IsFalse(Assigned(FGrid.OnMouseDown),  'OnMouseDown');
  Assert.IsFalse(Assigned(FGrid.OnMouseUp),    'OnMouseUp');
  Assert.IsFalse(Assigned(FGrid.OnClick),      'OnClick');
  Assert.IsFalse(Assigned(FGrid.OnSelectCell), 'OnSelectCell');
  click(0, 0);
  Assert.AreEqual('Gamma,Beta,Alpha', names);
end;


{ 60 pixels, plus the free space that the unit puts around the text: far below the width of 200 letters W }
procedure TTestSortTableGrid.MaxWidths_LimitsTheLargeColumn;
VAR T: TSortTable;
begin
  T:= jobRows(StringOfChar('W', 200));
  T.AddRow('id-3', [TextCell('P3'), TextCell(StringOfChar('W', 200)), NumberCell(3, '3'), TextCell(StringOfChar('W', 200))]);
  T.MaxWidths:= [0, 60];
  FTable.Large:= TRUE;
  FGrid.Width:= 1300;
  FTable.Show('Q', T);
  Assert.IsTrue(FGrid.ColWidths[1] < FGrid.ScaleValue(90),  'limited: ' + IntToStr(FGrid.ColWidths[1]));
  Assert.IsTrue(FGrid.ColWidths[3] > FGrid.ScaleValue(500), 'not limited: ' + IntToStr(FGrid.ColWidths[3]));
end;


INITIALIZATION
  TDUnitX.RegisterTestFixture(TTestSortTableGrid);
end.
