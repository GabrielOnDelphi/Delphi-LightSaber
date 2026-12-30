UNIT LightVcl.Visual.SortTableGrid;

{=============================================================================================================
   2026.12.30
   www.GabrielMoraru.com
   Github.com/GabrielOnDelphi/Delphi-LightSaber/blob/main/System/Copyright.txt
--------------------------------------------------------------------------------------------------------------
   TSortTableGrid - shows a TSortTable (LightCore.SortTable) in a TStringGrid that the user sorts by a click on a header.
   It is no component: the form creates it for a grid of its own and gives each table a name.

   Use, for any grid with one fixed row and no fixed column:
     FTable:= TSortTableGrid.Create(gridTasks, TAppDataCore.IniFile);   in the form's start-up code
     FTable.Show('Tasks', TasksTable(...));                            each time the data changes: the same call fills and refills
     FTable.SelectedId                                                 for an action on the selected row
     FreeAndNil(FTable);                                               in the form's Destroy, before inherited
   One grid can show several tables in turn, each with a name of its own.
   A TSortTableGrid takes over the grid's OnFixedCellClick, OnMouseDown, OnMouseUp, OnClick, OnSelectCell, OnResize and WindowProc.

   Row events, only for what the user does, never for a refill or a sort:
     OnRowSelected - another record got selected, with the mouse or the keyboard.
     OnRowClicked  - a row was pressed and released with the left button, also the row that is selected already. ClickedCol tells the column.
                     The second click of a double click does not count, so a double click opens a file once.
     A press on a row that the lower border cuts scrolls the grid, and then another row lies under the mouse.
     TCustomGrid would select that row on the release, and one more with each tick of its timer. So such a press ends the selecting (gridMouseDown), and all events name the pressed row.
     OnRowMenu     - a row was pressed with the right button. It is selected already, without OnRowSelected and OnRowClicked: the owner only opens its menu at ClickedAt.
   OnSorted - the user sorted by a click on a header: the rows stand at other places.

   Colour of a row: OnRowColor gives the ink of a record; clNone = as every row. Such a row is bold, also while it is selected: the colour is the message, and the fill PickedFill marks the selected one.
     The form calls DrawColored first in the OnDrawCell of the grid. Asked per record and not per grid row, because a sort moves the rows.
   Colour of one cell, only in the large look: the form gives DrawLarge the ink; IdOfRow tells it which record the row shows.

   Colour of the normal text: Create takes it away from the skin and derives it from the background of the grid (BestContrastColor).
     The header has the colours of the skin. The Windows theme ("Windows default theme") names no text colour for it, so the VCL would write it in the colour of the rows, which can be white on white:
     the form calls DrawHeader in the OnDrawCell of the grid, which draws the header in that case.

   Header: a click sorts by that column, the next click turns the direction.
   A quick second click arrives as a double click, which TCustomGrid.MouseDown does not count as a click on a fixed cell, so gridMouseDown counts it.
   The arrow in the header shows the column and the direction.
   Each column is wide enough for the arrow from the start.

   Large look (Large = TRUE): higher rows, a thin line below each row, amounts at the right, drawn by DrawLarge.
     Its colours are fields (TextInk, PickedFill and so on). Their defaults are made for a dark blue grid: set them for another background.
     Large = FALSE gives the grid back the row height, the lines and the DefaultDrawing it had before.
     Mark: the text of a cell from this sign on is drawn in MarkInk. The default '' = no sign.

   Column widths: the columns of a table with FitToGrid, and of every table in the large look, share the width of the grid.
     They follow each resize of the grid. A column that the user dragged keeps its width until the next new table; the others share the rest.
     It never gets narrower than its title with the arrow (FLeast): the title is the only place to take hold of the column.

   Hint: with HintOnHeaderOnly, the hint of the grid shows only over the header row, and goes away when the mouse leaves that row.
     The VCL asks the grid for its hint with CM_HINTSHOW (TApplication.ActivateHint, Vcl.Forms.pas), and gridWindowProc answers.
     An empty Hint would not do: the VCL then shows the hint of the parent.

   Memory: every click writes the column and the direction into the section [Table sort] of the INI file, one line per table name.
   The name of the section and the names of the tables must not change between versions, or the user loses the remembered sorts.
   Show reads this line when the table changes.
   A table that has no line there uses its own TSortTable.DefaultSort.

   Selection: an action must use SelectedId or SelectedIndex, never the grid's Row: the grid shows the rows in the sorted order.
     A refill keeps the selected record and the scroll position, also when the record moved to another row.
     A click on a header shows the top of the table.
     A record that the user selected stays selected and in view; as long as the user selected none, the first row is the selected one.

   Tests: UnitTesting\Test.LightVcl.Visual.SortTableGrid.pas
=============================================================================================================}

INTERFACE

USES
  Winapi.Messages, System.Classes, System.SysUtils, System.Types, System.UITypes, Vcl.Controls, Vcl.Graphics, Vcl.Grids,
  LightCore.SortTable;

TYPE
  TRowEvent = procedure(Sender: TObject; CONST RowId: string) of object;
  TRowColorEvent = function(Sender: TObject; CONST RowId: string): TColor of object;

  TSortTableGrid = class
  private
    FGrid   : TStringGrid;
    FIniFile: string;
    FName   : string;             { The table on screen; '' = none yet }
    FTable  : TSortTable;
    FSort   : TTableSort;
    FOrder  : TArray<Integer>;    { FOrder[R - 1] = the index into FTable.Rows of the grid row R }
    FFilling: Boolean;            { This class moves the selection, not the user }
    FPicked : Boolean;            { The user selected a row of this table }
    FLastId : string;             { The record that was selected when the grid last changed or fired OnRowSelected }
    FPressed: string;             { The record under the last press of the left button; '' = none }
    FPressTop: Integer;           { TopRow before that press }
    FUnder   : string;            { The record under the mouse after that press: another one than FPressed when the press scrolled the grid }
    FScrolled: Integer;           { So many pixels }
    FLarge  : Boolean;
    FNatural: TArray<Integer>;    { The width that each column asks for; that of a dragged column is the user's }
    FSet    : TArray<Integer>;    { The widths that this class gave the columns: a column with another width was dragged }
    FLeast  : TArray<Integer>;    { The width that the title with the arrow needs: a dragged column gets no narrower }
    FDragged: TArray<Boolean>;
    FFitting: Boolean;            { This class sets the column widths. That can bring or take a scroll bar, which is a resize. }
    FFontH  : Integer;            { Font.Height at the time of measureColumns: another one means another scale }
    FRight  : TArray<Boolean>;    { The columns of amounts }
    FOldProc: TWndMethod;         { The WindowProc of the grid before this object }
    FNormalRow    : Integer;      { The look of the grid before Large. DefaultRowHeight, at the scale FNormalScale }
    FNormalScale  : Integer;      { ScaleValue(100) at that time: the scale can change while Large is on }
    FNormalLine   : Integer;      { GridLineWidth }
    FNormalOptions: TGridOptions;
    FNormalDrawing: Boolean;      { DefaultDrawing }
    procedure gridWindowProc(VAR Msg: TMessage);
    procedure setLarge(Value: Boolean);
    procedure measureColumns;
    procedure setColWidth(Col, Width: Integer);
    procedure gridResize        (Sender: TObject);
    procedure gridFixedCellClick(Sender: TObject; ACol, ARow: Integer);
    procedure gridMouseDown     (Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
    procedure gridMouseUp       (Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
    procedure gridClick         (Sender: TObject);
    procedure gridSelectCell    (Sender: TObject; ACol, ARow: Integer; VAR CanSelect: Boolean);
    procedure sortBy(Col: Integer);
    procedure fill(NewTable: Boolean);
    procedure selectRow(CONST RowId: string; IfGone: Integer);
    function  headerText(Col: Integer): string;
    function  idAt(X, Y: Integer): string;
  public
    OnRowSelected: TRowEvent;
    OnRowClicked : TRowEvent;
    OnRowMenu    : TRowEvent;
    OnRowColor   : TRowColorEvent;
    OnSorted     : TNotifyEvent;
    HintOnHeaderOnly: Boolean;    { For a table whose rows the user reads with the mouse over them: no hint covers them. See the unit header. }
    ClickedCol   : Integer;       { The column of the last OnRowClicked }
    ClickedAt    : TPoint;        { Its place in the grid, for a button that the form draws inside a cell; also the place of the last OnRowMenu }
    Mark       : string;          { Large look: the text of a cell from this sign on is drawn in MarkInk. '' = no sign }
    MarkInk    : TColor;
    TextInk    : TColor;          { Large look: the normal text }
    MutedInk   : TColor;          { Large look: a cell with no value }
    HeaderInk  : TColor;          { Large look }
    HeaderLine : TColor;          { Large look: the line below the header }
    RowLine    : TColor;          { Large look: the line below a row }
    PickedFill : TColor;          { The selected row, in the large look and in DrawColored }
    { IniFile: full path of the INI file that remembers the sort of each table }
    constructor Create(Grid: TStringGrid; CONST IniFile: string);
    destructor Destroy; override;
    { Fills the grid. TableName: how the INI file names this table; it must not change between versions. }
    procedure Show(CONST TableName: string; CONST Table: TSortTable);
    { The next Show counts as another table, also under the same name: new column widths, first row. The user's sort stays. }
    procedure StartAfresh;
    function RowColor(GridRow: Integer): TColor;    { clNone: the row has no colour of its own }
    function DrawColored(ACol, ARow: Integer; CONST Cell: TRect; Selected: Boolean): Boolean;    { FALSE: nothing drawn, the row has no colour }
    procedure DrawHeader(ACol, ARow: Integer; CONST Cell: TRect; State: TGridDrawState);    { Draws nothing for another row, in the large look, or when the skin gave the header its text colour }
    function SelectedIndex: Integer;   { The selected row as an index into the Rows of the table given to Show; -1 when it has no rows }
    function SelectedId: string;       { Its RowId; '' when the table has no rows }
    procedure Select(CONST RowId: string);    { No event. Nothing happens when the table has no such row. }
    procedure SelectTop;                      { No event. The row that the sort puts first. }

    { The look of the enlarged panel: higher rows, a thin line below each row and no vertical one, amounts at the right.
      The owner of the grid calls DrawLarge for every cell from OnDrawCell. }
    property  Large: Boolean read FLarge write setLarge;
    procedure MeasureAgain;          { For texts that came after Show and are much longer than the old ones. Drops the widths that the user set. }
    procedure FitWidth;              { Runs by itself after a resize of the grid; the owner calls it when only the scroll bar came or went }
    { Ink: clNone = the normal text colour. The text from Mark on has the colour MarkInk. }
    procedure DrawLarge(ACol, ARow: Integer; CONST Cell: TRect; Selected: Boolean; Ink: TColor; Bold: Boolean = FALSE);
    function  IdOfRow(GridRow: Integer): string;     { '' = no record in this row of the grid }
    function  IndexOfRow(GridRow: Integer): Integer; { The same as an index into the Rows of the table given to Show; -1 = no record }
  end;


IMPLEMENTATION

USES
  Winapi.Windows, System.Math, System.Generics.Collections, Vcl.Themes,
  LightCore.INIFile,
  LightVcl.Visual.SvgSpeedButton;     { BestContrastColor }

TYPE
  TGridAccess = class(TStringGrid);    { For OnResize, which TStringGrid does not publish }

CONST
  INI_SECTION = 'Table sort';
  ARROW_UP    = ' ' + #$25B2;    { Lowest value on top }
  ARROW_DOWN  = ' ' + #$25BC;
  CELL_PAD    = 16;              { Pixels at 96 PPI around the text of a cell }
  TEXT_LEFT   = 6;               { Where TStringGrid starts the text of a cell, at 96 PPI }
  LARGE_ROW   = 26;              { Row height of the large look, at 96 PPI }
  LEAST_TEXT  = 60;              { The least width of a text column }
  BORDER_ZONE = 5;               { A double click this near to the border of two headers is not a click on a header: there the grid resizes the column (TCustomGrid.CalcSizingState takes 3 to 4 pixels on each side, at any scale) }


constructor TSortTableGrid.Create(Grid: TStringGrid; CONST IniFile: string);
begin
  inherited Create;
  Assert(Grid <> NIL, 'TSortTableGrid: no grid');
  Assert((Grid.FixedRows = 1) AND (Grid.FixedCols = 0), 'TSortTableGrid: the grid must have one fixed row and no fixed column');
  FGrid   := Grid;
  FIniFile:= IniFile;

  MarkInk   := TColor($23A6F5);      { TColor is $BBGGRR }
  TextInk   := TColor($FCEEE8);
  MutedInk  := TColor($BB957F);
  HeaderInk := TColor($BB957F);
  HeaderLine:= TColor($66442F);
  RowLine   := TColor($483020);
  PickedFill:= TColor($5A3820);

  FGrid.StyleElements:= FGrid.StyleElements - [seFont];      { Else TCustomGrid.DrawCellBackground writes in the text colour of the skin on our own background }
  FGrid.Font.Color:= BestContrastColor(FGrid.Color);
  FGrid.Options:= FGrid.Options + [goFixedRowClick, goFixedHotTrack];
  FGrid.OnFixedCellClick:= gridFixedCellClick;
  FGrid.OnMouseDown     := gridMouseDown;
  FGrid.OnMouseUp       := gridMouseUp;
  FGrid.OnClick         := gridClick;
  FGrid.OnSelectCell    := gridSelectCell;
  TGridAccess(FGrid).OnResize:= gridResize;
  FOldProc:= FGrid.WindowProc;
  FGrid.WindowProc:= gridWindowProc;
end;


destructor TSortTableGrid.Destroy;
begin
  FGrid.OnFixedCellClick:= NIL;    { The grid lives longer than this object }
  FGrid.OnMouseDown     := NIL;
  FGrid.OnMouseUp       := NIL;
  FGrid.OnClick         := NIL;
  FGrid.OnSelectCell    := NIL;
  TGridAccess(FGrid).OnResize:= NIL;
  FGrid.WindowProc:= FOldProc;
  inherited;
end;


procedure TSortTableGrid.gridWindowProc(VAR Msg: TMessage);
VAR
  Info: PHintInfo;
  Header: TRect;
begin
  if Msg.Msg = WM_LBUTTONDOWN then      { Before the grid scrolls }
   begin
    FPressed := idAt(TWMMouse(Msg).XPos, TWMMouse(Msg).YPos);
    FPressTop:= FGrid.TopRow;
    FUnder   := '';
   end;
  FOldProc(Msg);
  if (Msg.Msg <> CM_HINTSHOW) OR NOT HintOnHeaderOnly then EXIT;
  Info  := TCMHintShow(Msg).HintInfo;
  Header:= Rect(0, 0, FGrid.ClientWidth, FGrid.RowHeights[0]);
  if Header.Contains(Info.CursorPos)
  then Info.CursorRect:= Header      { The VCL asks again when the mouse leaves this area }
  else Msg.Result:= 1;               { No hint }
end;


procedure TSortTableGrid.StartAfresh;
begin
  FName:= '';
end;


procedure TSortTableGrid.Show(CONST TableName: string; CONST Table: TSortTable);
VAR
  Ini: TIniFileEx;
  NewTable: Boolean;
  OldId: string;
  OldRow, OldTop: Integer;
begin
  Assert(TableName <> '', 'TSortTableGrid.Show: the table needs a name');
  NewTable:= TableName <> FName;
  OldId := SelectedId;
  OldRow:= FGrid.Row;
  OldTop:= FGrid.TopRow;

  FTable:= Table;
  if NewTable then
   begin
    FName  := TableName;
    FPicked:= FALSE;
    Ini:= TIniFileEx.Create(INI_SECTION, FIniFile);
    TRY
      FSort:= TTableSort.FromText(Ini.Read(FName, ''));
    FINALLY
      FreeAndNil(Ini);
    END;
   end;
  if FTable.ColumnIndex(FSort.Column) < 0      { None remembered, or this version has no such column }
  then FSort:= FTable.DefaultSort;

  FFilling:= TRUE;
  TRY
    fill(NewTable);
    if NewTable then
     begin
      FGrid.Row   := 1;
      FGrid.TopRow:= 1;
     end
    else
     begin
      selectRow(OldId, OldRow);
      FGrid.TopRow:= EnsureRange(OldTop, 1, FGrid.RowCount - 1);    { After Row, which scrolls the selected row into view }
     end;
  FINALLY
    FFilling:= FALSE;
    FLastId := SelectedId;
  END;
end;


{ One grid row per table row, in the sorted order, below the header row.
  NewTable: each column gets as wide as its widest text; else the widths stay, because the user may have changed them. }
procedure TSortTableGrid.fill(NewTable: Boolean);
VAR
  Col, Row: Integer;
  Text: string;
begin
  FOrder:= FTable.SortedRows(FSort);
  FGrid.ColCount:= Length(FTable.Columns);
  FGrid.RowCount:= Max(Length(FOrder), 1) + 1;       { A fixed row needs one more row below it }

  for Col:= 0 to High(FTable.Columns) do
   begin
    FGrid.Cells[Col, 0]:= headerText(Col);
    for Row:= 0 to High(FOrder) do
     begin
      Text:= FTable.Rows[FOrder[Row]][Col];
      if FGrid.Cells[Col, Row + 1] <> Text
      then FGrid.Cells[Col, Row + 1]:= Text;     { A write repaints the cell, and most cells stay the same when Show fills an open table again }
     end;
    if Length(FOrder) = 0
    then FGrid.Cells[Col, 1]:= '';
   end;

  SetLength(FRight, Length(FTable.Columns));
  for Col:= 0 to High(FRight) do
    FRight[Col]:= FTable.RightAligned(Col);
  if NewTable OR (Length(FSet) <> Length(FTable.Columns))     { Other columns under the same name: the old widths do not fit }
  then measureColumns
  else FitWidth;              { Other rows can bring or take the scroll bar }

  if Assigned(OnRowColor)
  then FGrid.Invalidate;      { A row can change its colour while the text of a cell stays, and then TStringGrid does not paint that cell }
end;


{ Each column gets as wide as its widest text. In the large look a column asks for the width that 90 % of its texts need, so that one long name does not take the width of all others. }
procedure TSortTableGrid.measureColumns;
VAR
  Col, Row, Width, HeaderW: Integer;
  Widths: TArray<Integer>;
begin
  FFitting:= TRUE;
  FGrid.Canvas.Font:= FGrid.Font;
  FFontH:= FGrid.Font.Height;
  SetLength(FNatural, Length(FTable.Columns));
  SetLength(FSet,     Length(FTable.Columns));
  SetLength(FLeast,   Length(FTable.Columns));
  FDragged:= NIL;
  SetLength(FDragged, Length(FTable.Columns));
  SetLength(Widths, Length(FOrder));
  for Col:= 0 to High(FTable.Columns) do
   begin
    FGrid.Canvas.Font.Style:= FGrid.Font.Style;
    HeaderW:= FGrid.Canvas.TextWidth(FTable.Columns[Col] + ARROW_DOWN);
    Width  := HeaderW;
    if FLarge
    then FLeast[Col]:= HeaderW + 2 * FGrid.ScaleValue(TEXT_LEFT) + FGrid.ScaleValue(4)
    else FLeast[Col]:= HeaderW + FGrid.ScaleValue(CELL_PAD);
    for Row:= 0 to High(FOrder) do
     begin
      if RowColor(Row + 1) = clNone
      then FGrid.Canvas.Font.Style:= FGrid.Font.Style
      else FGrid.Canvas.Font.Style:= FGrid.Font.Style + [fsBold];
      Widths[Row]:= FGrid.Canvas.TextWidth(FTable.Rows[FOrder[Row]][Col]);
      Width:= Max(Width, Widths[Row]);
     end;
    if FLarge then
     begin
      FNatural[Col]:= Width;
      if (Length(Widths) > 0) AND NOT FRight[Col] then
       begin
        TArray.Sort<Integer>(Widths);
        FNatural[Col]:= Widths[High(Widths) - Length(Widths) div 10];
       end;
      if (Col <= High(FTable.MaxWidths)) AND (FTable.MaxWidths[Col] > 0)
      then FNatural[Col]:= Min(FNatural[Col], FGrid.ScaleValue(FTable.MaxWidths[Col]));
      FNatural[Col]:= Max(FNatural[Col], HeaderW) + 2 * FGrid.ScaleValue(TEXT_LEFT) + FGrid.ScaleValue(4);
     end;
    Width:= Width + FGrid.ScaleValue(CELL_PAD);
    if NOT FLarge
    then FNatural[Col]:= Width;
    setColWidth(Col, Width);
   end;
  FGrid.Canvas.Font.Style:= FGrid.Font.Style;
  FFitting:= FALSE;
  FitWidth;
end;


procedure TSortTableGrid.MeasureAgain;
begin
  if FName <> ''
  then measureColumns;
end;


procedure TSortTableGrid.setLarge(Value: Boolean);
begin
  if Value = FLarge then EXIT;
  FLarge:= Value;
  if Value then
   begin
    FNormalRow    := FGrid.DefaultRowHeight;
    FNormalScale  := FGrid.ScaleValue(100);        { Not CurrentPPI: that is the scale of the monitor, also when ScaleForPPI gave a parent of the grid another one }
    FNormalLine   := FGrid.GridLineWidth;
    FNormalOptions:= FGrid.Options;
    FNormalDrawing:= FGrid.DefaultDrawing;
    FGrid.DefaultDrawing:= FALSE;
    FGrid.Options:= FGrid.Options - [goFixedVertLine, goFixedHorzLine];
    FGrid.GridLineWidth   := 0;
    FGrid.DefaultRowHeight:= FGrid.ScaleValue(LARGE_ROW);
   end
  else
   begin
    FGrid.DefaultDrawing:= FNormalDrawing;
    FGrid.Options:= FGrid.Options + FNormalOptions * [goFixedVertLine, goFixedHorzLine];
    FGrid.GridLineWidth   := FNormalLine;
    FGrid.DefaultRowHeight:= MulDiv(FNormalRow, FGrid.ScaleValue(100), FNormalScale);
   end;
  if FName <> ''
  then measureColumns;
end;


procedure TSortTableGrid.FitWidth;
VAR
  Col, Total, ClientW: Integer;
  IsText: TArray<Boolean>;
  Widths: TArray<Integer>;
begin
  if (FName = '') OR NOT (FLarge OR FTable.FitToGrid) then EXIT;
  if FGrid.Font.Height <> FFontH then
   begin
    measureColumns;           { It calls FitWidth }
    EXIT;
   end;

  SetLength(IsText, Length(FRight));
  for Col:= 0 to High(FRight) do
   begin
    if FGrid.ColWidths[Col] <> FSet[Col] then
     begin
      FDragged[Col]:= TRUE;
      FNatural[Col]:= Max(FGrid.ColWidths[Col], FLeast[Col]);
     end;
    IsText[Col]:= NOT FRight[Col] AND NOT FDragged[Col];
   end;

  FFitting:= TRUE;
  TRY
    for VAR Pass:= 1 to 2 do      { The horizontal scroll bar that goes can take the vertical one with it }
     begin
      ClientW:= FGrid.ClientWidth;
      Total  := ClientW - Length(FRight) * FGrid.GridLineWidth;
      if FLarge
      then Widths:= FitColumns(FNatural, IsText, Total, FGrid.ScaleValue(LEAST_TEXT))
      else Widths:= ShareWidth(FNatural, IsText, Total, FGrid.ScaleValue(LEAST_TEXT));
      for Col:= 0 to High(Widths) do
        setColWidth(Col, Widths[Col]);
      if FGrid.ClientWidth = ClientW then BREAK;
     end;
  FINALLY
    FFitting:= FALSE;
  END;
end;


procedure TSortTableGrid.setColWidth(Col, Width: Integer);
begin
  FSet[Col]:= Width;
  if FGrid.ColWidths[Col] <> Width
  then FGrid.ColWidths[Col]:= Width;
end;


procedure TSortTableGrid.gridResize(Sender: TObject);
begin
  if NOT FFitting AND NOT FFilling
  then FitWidth;
end;


function TSortTableGrid.IndexOfRow(GridRow: Integer): Integer;
begin
  if (GridRow >= 1) AND (GridRow <= Length(FOrder))
  then Result:= FOrder[GridRow - 1]
  else Result:= -1;
end;


function TSortTableGrid.IdOfRow(GridRow: Integer): string;
VAR Index: Integer;
begin
  Index:= IndexOfRow(GridRow);
  if Index >= 0
  then Result:= FTable.RowIds[Index]
  else Result:= '';
end;


procedure TSortTableGrid.DrawLarge(ACol, ARow: Integer; CONST Cell: TRect; Selected: Boolean; Ink: TColor; Bold: Boolean = FALSE);
VAR
  C: TCanvas;
  Box, Rest: TRect;
  Text, Head: string;
  Split: Integer;
  Format: TTextFormat;
  RowInk: TColor;
begin
  C  := FGrid.Canvas;
  Box:= Cell;
  C.Font := FGrid.Font;
  C.Brush.Style:= bsSolid;
  C.Brush.Color:= FGrid.Color;
  if Selected AND (ARow > 0) AND (Length(FOrder) > 0)
  then C.Brush.Color:= PickedFill;
  C.FillRect(Box);

  { # The line below the row }
  if ARow = 0
  then C.Pen.Color:= HeaderLine
  else C.Pen.Color:= RowLine;
  if (ARow = 0) OR (ARow <= Length(FOrder)) then
   begin
    C.MoveTo(Box.Left,  Box.Bottom - 1);
    C.LineTo(Box.Right, Box.Bottom - 1);
   end;

  { # The text }
  Text:= FGrid.Cells[ACol, ARow];
  if (Text = '') OR (ACol > High(FRight)) then EXIT;
  Box.Inflate(-FGrid.ScaleValue(TEXT_LEFT), 0);
  Format:= [tfSingleLine, tfVerticalCenter, tfNoPrefix, tfEndEllipsis];
  if FRight[ACol]
  then Include(Format, tfRight);
  C.Brush.Style:= bsClear;
  if ARow = 0 then
   begin
    C.Font.Height:= MulDiv(FGrid.Font.Height, 11, 13);
    C.Font.Color := HeaderInk;
    SetTextCharacterExtra(C.Handle, FGrid.ScaleValue(1));
    if FRight[ACol] then
     begin                   { DrawText does not count the extra pixels when it aligns at the right }
      Box.Offset(-Length(Text) * FGrid.ScaleValue(1), 0);
      Include(Format, tfNoClip);
     end;
    C.TextRect(Box, Text, Format);
    SetTextCharacterExtra(C.Handle, 0);
    EXIT;
   end;

  C.Font.Color:= TextInk;
  if Bold
  then C.Font.Style:= C.Font.Style + [fsBold];
  if Ink <> clNone
  then C.Font.Color:= Ink
  else
   begin
    RowInk:= RowColor(ARow);
    if RowInk <> clNone then
     begin
      C.Font.Color:= RowInk;
      C.Font.Style:= C.Font.Style + [fsBold];
     end
    else
      if (ARow <= Length(FOrder)) AND (FTable.Keys[FOrder[ARow - 1]][ACol].Kind = skNone)
      then C.Font.Color:= MutedInk;
   end;
  Split:= Pos(Mark, Text);
  if Split > 1 then
   begin
    Rest:= Box;
    Inc(Rest.Left, C.TextWidth(Copy(Text, 1, Split - 1)));
    Box.Right:= Min(Box.Right, Rest.Left);
    Head:= Copy(Text, 1, Split - 1);
    C.TextRect(Box, Head, Format - [tfEndEllipsis]);
    C.Font.Color:= MarkInk;
    Text:= Copy(Text, Split, MaxInt);
    Box := Rest;
   end;
  C.TextRect(Box, Text, Format);
end;


procedure TSortTableGrid.SelectTop;
begin
  if Length(FOrder) > 0
  then Select(FTable.RowIds[FOrder[0]]);
end;


procedure TSortTableGrid.Select(CONST RowId: string);
begin
  if FTable.RowIndex(RowId) < 0 then EXIT;
  FFilling:= TRUE;
  TRY
    selectRow(RowId, 1);
  FINALLY
    FFilling:= FALSE;
    FLastId := SelectedId;
  END;
end;


function TSortTableGrid.RowColor(GridRow: Integer): TColor;
VAR Index: Integer;
begin
  Index:= IndexOfRow(GridRow);
  if Assigned(OnRowColor) AND (Index >= 0)
  then Result:= OnRowColor(Self, FTable.RowIds[Index])
  else Result:= clNone;
end;


function TSortTableGrid.DrawColored(ACol, ARow: Integer; CONST Cell: TRect; Selected: Boolean): Boolean;
VAR
  Ink: TColor;
  Box: TRect;
  Text: string;
begin
  Ink:= RowColor(ARow);
  Result:= Ink <> clNone;
  if NOT Result then EXIT;

  Box := Cell;
  Text:= FGrid.Cells[ACol, ARow];
  if Selected
  then FGrid.Canvas.Brush.Color:= PickedFill
  else FGrid.Canvas.Brush.Color:= FGrid.Color;
  FGrid.Canvas.FillRect(Box);
  FGrid.Canvas.Font      := FGrid.Font;
  FGrid.Canvas.Font.Color:= Ink;
  FGrid.Canvas.Font.Style:= FGrid.Font.Style + [fsBold];
  Inc(Box.Left, FGrid.ScaleValue(TEXT_LEFT));
  FGrid.Canvas.TextRect(Box, Box.Left, Box.Top + (Box.Height - FGrid.Canvas.TextHeight(Text)) div 2, Text);
end;


{ The same fill as TCustomGrid.DrawCellBackground, then the text in the Windows colour that belongs to it }
procedure TSortTableGrid.DrawHeader(ACol, ARow: Integer; CONST Cell: TRect; State: TGridDrawState);
VAR
  Part: TThemedGrid;
  Details: TThemedElementDetails;
  Ink: TColor;
  Box: TRect;
  Text: string;
begin
  if (ARow <> 0) OR FLarge then EXIT;
  Part:= tgFixedCellNormal;
  if gdHotTrack in State then Part:= tgFixedCellHot;
  if gdPressed  in State then Part:= tgFixedCellPressed;
  Details:= StyleServices(FGrid).GetElementDetails(Part);
  if StyleServices(FGrid).GetElementColor(Details, ecTextColor, Ink) AND (Ink <> clNone) then EXIT;

  Box:= Cell;
  Box.BottomRight:= Box.BottomRight + Point(1, 1);
  StyleServices(FGrid).DrawElement(FGrid.Canvas.Handle, Details, Box, Cell);
  Box := Cell;
  Text:= FGrid.Cells[ACol, 0];
  FGrid.Canvas.Font       := FGrid.Font;
  FGrid.Canvas.Font.Color := clWindowText;
  FGrid.Canvas.Brush.Style:= bsClear;
  Inc(Box.Left, FGrid.ScaleValue(TEXT_LEFT));
  FGrid.Canvas.TextRect(Box, Box.Left, Box.Top + (Box.Height - FGrid.Canvas.TextHeight(Text)) div 2, Text);
end;


function TSortTableGrid.headerText(Col: Integer): string;
begin
  Result:= FTable.Columns[Col];
  if Result <> FSort.Column then EXIT;
  if FSort.Descending
  then Result:= Result + ARROW_DOWN
  else Result:= Result + ARROW_UP;
end;


{ Selects the grid row that shows the record RowId now; when the table has it no more, the grid row IfGone }
procedure TSortTableGrid.selectRow(CONST RowId: string; IfGone: Integer);
VAR Row, Index: Integer;
begin
  Index:= FTable.RowIndex(RowId);
  if Index >= 0 then
    for Row:= 0 to High(FOrder) do
      if FOrder[Row] = Index then
       begin
        FGrid.Row:= Row + 1;
        EXIT;
       end;
  FGrid.Row:= EnsureRange(IfGone, 1, FGrid.RowCount - 1);
end;


function TSortTableGrid.SelectedIndex: Integer;
begin
  Result:= IndexOfRow(FGrid.Row);
end;


function TSortTableGrid.SelectedId: string;
begin
  Result:= IdOfRow(FGrid.Row);
end;


procedure TSortTableGrid.sortBy(Col: Integer);
VAR
  Ini: TIniFileEx;
  OldId, Text: string;
begin
  if (FName = '') OR (Col < 0) OR (Col > High(FTable.Columns)) then EXIT;
  OldId:= SelectedId;
  FSort:= FTable.NextSort(FSort, Col);

  FFilling:= TRUE;
  TRY
    fill(FALSE);
    FGrid.TopRow:= 1;
    if FPicked
    then selectRow(OldId, 1)
    else FGrid.Row:= 1;
    { Setting Row scrolls only when the number changes }
    if FGrid.Row >= FGrid.TopRow + FGrid.VisibleRowCount
    then FGrid.TopRow:= Max(1, FGrid.Row - FGrid.VisibleRowCount + 1);
  FINALLY
    FFilling:= FALSE;
    FLastId := SelectedId;
  END;
  if Assigned(OnSorted)
  then OnSorted(Self);

  { Last: when the file cannot be written, this raises, and the table on screen is sorted all the same }
  Text:= FSort.ToText;
  if (Text <> '') AND (Text[Length(Text)] = ' ')      { The column of the check boxes has one blank as its name. Windows cuts it at the end of a value, and takes the quotes off when it reads the value. }
  then Text:= '"' + Text + '"';
  Ini:= TIniFileEx.Create(INI_SECTION, FIniFile);
  TRY
    Ini.Write(FName, Text);
  FINALLY
    FreeAndNil(Ini);
  END;
end;


procedure TSortTableGrid.gridFixedCellClick(Sender: TObject; ACol, ARow: Integer);
begin
  if ARow = 0
  then sortBy(ACol);
end;


{ Counts the second click of a double click on a header, because TCustomGrid.MouseDown does not count it as a click on a fixed cell }
procedure TSortTableGrid.gridMouseDown(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
VAR
  Col, Row: Integer;
  Cell: TRect;
  Id: string;
begin
  if (Button <> mbLeft) OR (ssDouble in Shift)
  then FPressed:= '';
  if (Button = mbRight) AND Assigned(OnRowMenu) then
   begin
    Id:= idAt(X, Y);
    if Id = '' then EXIT;
    Select(Id);
    ClickedAt:= Point(X, Y);
    OnRowMenu(Self, Id);
   end;
  if Button <> mbLeft then EXIT;
  if NOT (ssDouble in Shift) then
   begin
    FScrolled:= 0;
    for Row:= FPressTop to FGrid.TopRow - 1 do
      Inc(FScrolled, FGrid.RowHeights[Row] + FGrid.GridLineWidth);
    if FScrolled > 0 then
     begin
      TGridAccess(FGrid).FGridState:= TGridState.gsNormal;
      KillTimer(FGrid.Handle, 1);          { The timer of TCustomGrid.MouseDown }
     end;
    FUnder:= idAt(X, Y);
    EXIT;
   end;
  FGrid.MouseToCell(X, Y, Col, Row);
  if (Row <> 0) OR (Col < 0) then EXIT;
  Cell:= FGrid.CellRect(Col, Row);
  if (X >= Cell.Left + BORDER_ZONE) AND (X < Cell.Right - BORDER_ZONE)
  then sortBy(Col);
end;


{ The record of the grid row under the point X, Y; '' on the header or below the last row }
function TSortTableGrid.idAt(X, Y: Integer): string;
VAR Col, Row: Integer;
begin
  FGrid.MouseToCell(X, Y, Col, Row);
  Result:= IdOfRow(Row);
end;


procedure TSortTableGrid.gridMouseUp(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
VAR
  Id: string;
  Row: Integer;
begin
  if Button <> mbLeft then EXIT;
  FitWidth;                          { The user can have dragged the border of a column. TCustomGrid.MouseUp set its width already. }
  if FScrolled > 0
  then gridClick(Sender);            { gridMouseDown ended the state gsSelecting, so TCustomGrid.MouseUp calls no Click }
  Id:= FPressed;
  FPressed:= '';
  if (Id = '') OR (FUnder <> idAt(X, Y)) OR NOT Assigned(OnRowClicked) then EXIT;
  FGrid.MouseToCell(X, Y, ClickedCol, Row);
  ClickedAt:= Point(X, Y - FScrolled);     { Its row moved up }
  OnRowClicked(Self, Id);
end;


{ TCustomGrid calls Click on every move of the selected cell, also on one made by code, and again when the button goes up }
procedure TSortTableGrid.gridClick(Sender: TObject);
VAR Id: string;
begin
  if FFilling then EXIT;
  Id:= SelectedId;
  if (Id = '') OR (Id = FLastId) then EXIT;
  FLastId:= Id;
  if Assigned(OnRowSelected)
  then OnRowSelected(Self, Id);
end;


procedure TSortTableGrid.gridSelectCell(Sender: TObject; ACol, ARow: Integer; VAR CanSelect: Boolean);
begin
  if NOT FFilling
  then FPicked:= TRUE;
end;


end.
