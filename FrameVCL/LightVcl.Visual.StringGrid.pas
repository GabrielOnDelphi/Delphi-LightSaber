UNIT LightVcl.Visual.StringGrid;

{=============================================================================================================
   2026.12.25
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------

  See this: http://www.delphiforfun.org/Programs/Delphi_Techniques/GridSort.htm

  IMPORTANT. BUG:
    There is a bug in TStringGrid. The first line is broken when goRowSelect and goEditing are both true. Details: http://stackoverflow.com/questions/24163773/very-odd-behavior-with-tstringgrid-how-to-fix-it


  Capabilities:

    OnEndEdit             Allows the user to easily implement a custom grid editor
    Highlight string      Highlight all cells that contain the specified string
    Sort
    Mouse sort             Sort by column when the user Shift+Click on grid's header
    MouseEditHeader       Toggle action. make to top row fixed or normal row every time the user Alt+Click on grid

    I/O:
      Save to disk
      Copy content as CSV
      Copy content to/from clipboard

=============================================================================================================}

INTERFACE

USES
   Winapi.Windows, Winapi.Messages, System.SysUtils, System.Classes,
   Vcl.Grids, Vcl.Graphics, Vcl.Controls, Vcl.Clipbrd,
   LightVcl.Visual.StringGridBase, LightCore, LightVcl.Common.Dialogs;


TYPE
  //TSortDirection = (sdUp, sdDown);
  TMouseSortType= (msNoSort, msSortClick, msSortShiftClick);
  TCellEvent = procedure (Sender: TObject; ACol, ARow: Longint) of object;

TYPE
  TEnhStrGrid= class(TBaseStrGrid)
   private
    Ascending          : Boolean;                                                                       { Sorting order }
    FMouseSrtShift     : Boolean;
    FMouseSort         : TMouseSortType;
    FMouseSwitch       : Boolean;
    FForceKeepHdr      : Boolean;
    EditorPrevMode     : Boolean;
    EditorPrevRow      : LongInt;
    EditorPrevCol      : LongInt;
    FHighlight         : string;
    FCenterCols        : Boolean;
    {EVENTS}
    FOnSort            : TCellEvent;
    FEndEdit           : TCellEvent;
    FOnUserChangedCell : TSetEditEvent;
    procedure setHighlight       (CONST Value: string);
   protected
    procedure WndProc(VAR Message: TMessage); override;
    procedure DrawCell(ACol, ARow: Longint; ARect: TRect; AState: TGridDrawState); override;
    { SORT }
    function  MouseOnSortPos     (MouseX, MouseColumn: Integer): Boolean;                               { Helper for Sort. If the mouse is between two cells the user wants to resize the cell, not to sort it }
    procedure NaturalSort        (SortCol: Integer);                                                    { Sorts numbers the way a human reads them: 1, 2, 10 - not 1, 10, 2 }
    procedure FastSort           (SortCol: Integer; CaseSensitive: Boolean);
    { CONTENT }
    procedure PasteText          (CONST Text: string);                                                  { Puts tab-delimited text into the grid, from the top-left cell of the selection on. What does not fit in the grid is dropped. Called by PasteFromClipboard. }
   public
    Delimiter: Char;                                                                                    { Delimiter between fields. Used when saving the file to disk }
    Tag1,Tag2,Tag3,Tag4,Tag5: string;                                                                   { User defined data to be stored when the grid is saved to disk }
    CenteredColumns: array of Boolean;                                                                  { Indexed in 0. Set its length to 0 to disable this feature. If enabled, the length of this matrix MUST be identical with the number of columns. Set an element to true, to center the text in the corresponding column. Has no effect if CenterAllColumns is true. }

    constructor Create (AOwner: TComponent);     override;
    procedure   DeleteRow (ARow: Longint);       override;
    procedure   DeleteCurrentRow;                override;
    procedure   KeyDown (VAR Key: Word; Shift: TShiftState); override;

    { SORT }
    procedure SortColumn   (CONST ColumnToSort: Integer);
    procedure SwapRowText(i, j: Integer);
    procedure ReverseOrder;                                                                             { Swap ROWS (and data/objects associated with those rows) }

    { LOAD/SAVE }
    procedure Save;
    procedure SaveAsCsv          (CONST aFileName: string; CONST Delimiter: Char= ',');                 { Save the entire content to disk (including header cells) as CSV. The difference between this and SaveToFile is that SaveToFile also saves binary info (the size of the grid) }
    procedure SaveToFile         (CONST aFileName: string);
    function  LoadFromFile       (CONST aFileName: string): Boolean;
    function  LoadHeaderWidths   (CONST aFileName: string): Boolean;
    procedure SaveHeaderWidths   (CONST aFileName: string);

    { CONTENT }
    function  GetContentAsHTML   (Truncate: Integer): string;                       overload;
    function  GetContentAsHTML   (Rectangle: TRect; SplitEvery: Integer) : string;  overload;
    function  GetContent         (Rectangle: TRect; Delimiter: Char= ','): string;
    function  GetAllContent      (Delimiter: Char= ','): string;
    function  GetSelectionContent(Delimiter: Char= ','): string;                                        { Returns the content of the selected cells. The cells are separated by 'Delimiter' }
    procedure CopySel2Clipboard  (Delimiter: Char= Tab);
    procedure CopyColumn;
    procedure PasteFromClipboard;
    procedure ImportColumnFromClpbrd;                                                                   { Put the clipboard content into the grid, at the current Column, starting at the current Row. }
    {$IFDEF AllowCSV}
    procedure ImportCSV(CsvBody: AnsiString; Separator: Char= ',');  {$ENDIF AllowCSV}

    { STUFF }
    function  WholeGridRect: TRect;
    procedure ToggleHeader;                                                                             { Make the top horizontal header visible/invisible }
    procedure Help;                                                                                     { how to use this grid }
    procedure MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    procedure ExpandCenteredColumns;
    { EDITOR }
    procedure EndEdit (ACol, ARow: Longint);                                                                            { Does not fire if goAlwaysShowEditor is in Options: EditorMode never goes back to FALSE, and WndProc only calls EndEdit when it does }
   published
    property  ForceKeepHeaders  : Boolean        read FForceKeepHdr   Write FForceKeepHdr        default FALSE;         { If true, row 0 is protected: neither the Delete key nor DeleteRow/DeleteSelectedRows/DeleteCurrentRow can empty or remove it. Meant for a grid whose FixedRows ToggleHeader can set to 0 }
    property  OnEndEdit         : TCellEvent     read FEndEdit        write FEndEdit;
    { MOUSE }
    property MouseEditHeader    : Boolean        read FMouseSwitch    Write FMouseSwitch         default FALSE;         { [toggle action] make to top row fixed or normal row every time the user Alt+Click on grid }
    { TEXT }
    property HighlightString    : string         read FHighlight      Write SetHighlight;                               { Highlight all cells that contain the specified string }
    property CenterAllColumns   : Boolean        read FCenterCols     Write FCenterCols          default TRUE;          { There are 2 options to center the text: set CenterAllColumns to true to center ALL cells or use the CenteredColumns matrix to define specific cells that will be centered }
    { SORT }
    property MouseSort          : TMouseSortType read FMouseSort      Write FMouseSort           default msNoSort;      { msSortClick: Allows sort by column when the user clicks on grid's header.  msSortShiftClick: The user needs to press Shift in order to sort. MouseSort needs to be enabled also. }
    property OnSort             : TCellEvent     read FOnSort         write FOnSort;
    {}
    property DrawingStyle default gdsGradient;                                                                          { MUST match the constructor, otherwise gdsThemed chosen in the Object Inspector is not written to the DFM and is lost at run time }
   end;


procedure Register;

IMPLEMENTATION {$R *.res}

USES LightCore.Colors, LightCore.TextFile, LightVcl.Common.Clipboard;



constructor TEnhStrGrid.Create(AOwner: TComponent);
begin
 inherited Create(AOwner);                                                                         // Note: Don't set 'Parent:= Owner' in constructor. Details: http://stackoverflow.com/questions/6403217/how-to-set-a-tcustomcontrols-parent-in-create

 Ascending        := TRUE;
 FMouseSort       := msNoSort;
 FMouseSrtShift   := TRUE;
 FMouseSwitch     := FALSE;
 FForceKeepHdr    := FALSE;
 SortedCol        := -1;                                                                           { Reset 'Sort' sign in header }
 FHighlight       := '';
 Delimiter        := chr(255);
 {COLORS}
 FCenterCols      := TRUE;
 DrawingStyle     := gdsGradient;                                                                  { gdsGradient looks better than gdsThemed }
 {EDITOR}
 EditorPrevMode   := FALSE;                                                                        { Related to OnEndEdit }
 EditorPrevRow    := Row;                                                                          { Related to OnEndEdit }
 EditorPrevCol    := Col;
 SetLength(CenteredColumns, 0);
end;


{ ToggleHeader (and MouseEditHeader, which calls it on Alt+Click) sets FixedRows to 0. The top row then becomes an ordinary row: it can be selected, and every FixedRows test in the ancestor stops protecting it.
  ForceKeepHeaders is the switch for "row 0 is my header whatever FixedRows says", so it is guarded here, on the one routine every delete path goes through.
  The ancestor clears Rows[ARow] before it tests RowCount, so without this the row would lose its text even where it survives as a row. }
procedure TEnhStrGrid.DeleteRow(ARow: Longint);
begin
  if FForceKeepHdr AND (ARow = 0) then EXIT;
  inherited DeleteRow(ARow);
end;


{ With 2 rows or fewer the ancestor does not call DeleteRow: it empties the current row itself }
procedure TEnhStrGrid.DeleteCurrentRow;
begin
  if FForceKeepHdr AND (Row = 0) then EXIT;
  inherited DeleteCurrentRow;
end;


{ The other half of ForceKeepHeaders. With DelKeyDeleteRows FALSE the ancestor's Delete key handler does not call DeleteRow at all - it writes '' into the current cell, and it only skips a row below FixedRows, which is no protection once ToggleHeader has set FixedRows to 0.
  Only that one branch is blocked: a Delete that deletes whole rows still runs, and DeleteRow above drops row 0 out of it. }
procedure TEnhStrGrid.KeyDown(VAR Key: Word; Shift: TShiftState);
begin
  if FForceKeepHdr AND (Key = VK_DELETE) AND NOT DelKeyDeleteRows AND (Row = 0) then EXIT;
  inherited KeyDown(Key, Shift);
end;





{--------------------------------------------------------------------------------------------------
                                   DRAW CELL
--------------------------------------------------------------------------------------------------}
procedure TEnhStrGrid.DrawCell(aCol, aRow: Longint; aRect: TRect; aState: TGridDrawState);
VAR
    CellText: string;
    xStart: Integer;
begin
 if (csCreating in ControlState)
 OR NOT DefaultDrawing then
  begin
   inherited;
   EXIT;
  end;

 { SHOW 'SORTED' GLYPH }
 if (aRow= 0) AND (aCol= SortedCol)
 then
   begin
    Canvas.Font.Color:= ColorTextEnabled;

    { Draw text }
    Canvas.TextRect(ARect, ARect.Left+10, ARect.Top + (ARect.Height - Canvas.TextHeight(Cells[ACol, ARow])) div 2, Cells[ACol, ARow]);
    { Draw box }
    Canvas.Brush.Color:= clOrangeGray;
    Canvas.Rectangle(ARect.Left+1, 2, ARect.Left+8, DefaultRowHeight-2);
    Canvas.Brush.Color:= Color;

    DrawChevron(ARect.Left, ARect.Top);
   end
 else
  begin
   {
   if Enabled then
     if  ARow = row // (gdFocused in AState)
     then Canvas.Font.Color:= CursorTextColor
     else Canvas.Font.Color:= ColorTextEnabled
   else Canvas.Font.Color:= ColorTextDisabled; }

   { HIGHLIGHT TEXT }                                                                                                   { Highlight the cell if it contains this text }
   if  (FHighlight<> '')
   AND (Cells[ACol,ARow]= FHighlight)
   then Canvas.Brush.Color:= TColor($C0A0A0);

   CellText := Cells[ACol, ARow];
   Canvas.Font.Color:= ColorTextEnabled;

   if CellText = ''
   then inherited DrawCell(ACol, ARow, ARect, AState)
   else
     if CenterAllColumns
     OR
       (NOT CenterAllColumns                                                                                             { CenterAllColumns is not in use but... }
        AND (ACol < Length(CenteredColumns))                                                                             { ...but the CenteredColumns is. Bounds check: the array is documented to match ColCount but the user may have set it shorter }
        AND CenteredColumns[ACol] )                                                                                      { If this column was marked for centering }
     then
      { Center text }
      begin
       //DON'T CALL THIS because it will draw the text twice      inherited; x                                   { Call inherited in order to draw cell's background (important if the caller set previously the brush/font/pen to something like: Grid.Canvas.Brush.Color:= clGreen) }

       if Length(CellText) > MaxTextInCellBug
       then CellText:= system.COPY(CellText, 1, MaxTextInCellBug)+ '...';     { Work around this bug: http://stackoverflow.com/questions/30574585/tstringgrid-cannot-display-very-long-6k-strings }

       Assert((Length(CenteredColumns) <= 0)
          OR ((Length(CenteredColumns) > 0) AND (Length(CenteredColumns) = ColCount)), 'CenteredColumns array <> ColCount');      { Check the CenteredColumns matrix }

       xStart:= (ARect.Width - Canvas.TextWidth(CellText)) DIV 2;
       if xStart< 0 then xStart:= 0;

       Canvas.TextRect(ARect, ARect.Left+xStart, ARect.Top + (ARect.Height - Canvas.TextHeight(CellText)) div 2, CellText);  // I tried to use Drawtext but it won't work because it will ignore all Canvas settings (color, font, etc) that I set for this cell: DrawText(Canvas.Handle, PChar(CellText), Length(CellText), TempRect, DT_CENTER);
      end
     else
       inherited DrawCell(ACol, ARow, ARect, AState);
  end;
end;



{--------------------------------------------------------------------------------------------------
                                MOUSE EVENTS
--------------------------------------------------------------------------------------------------}
procedure TEnhStrGrid.MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var ACol, ARow: Integer;
begin
 inherited;
 MouseToCell(X, Y, ACol, ARow);

 { Check sort conditions }
 if  (Button= mbLeft)
 AND (ARow= 0)
 AND (FixedRows> 0)
 AND MouseOnSortPos(x, ACol)
 then
  begin
   { Sort Event }
   if (MouseSort  = msSortClick)
   OR ((MouseSort = msSortShiftClick) AND (ssShift in Shift)) then
     if Assigned(FOnSort)
     then FOnSort(Self, aCol, aRow)  // In this event the user will call SortColumn(aCol), NaturalSort or his own sort routine
     else SortColumn(aCol);
  end;

 { Toggle header }
 if MouseEditHeader
 AND (ssAlt in Shift)
 then ToggleHeader;

 { The user performed a Control-Click? Then duplicate current row }
 if MouseDuplicateLine
 AND (ssCtrl in Shift) then
  begin
   InsertRow(Row);
   Rows[Row]:= Rows[Row- 1];
  end;
end;



{--------------------------------------------------------------------------------------------------
                                    ON END EDIT
--------------------------------------------------------------------------------------------------}
procedure TEnhStrGrid.EndEdit(ACol, ARow: Integer);
begin
 Cells[ACol, ARow]:= StringReplace(Cells[ACol, ARow], CRLFw, ' ', [rfReplaceAll]);                  { Replace ENTERs with space - This Grid cannot draw a text on multiple rows so the enter character will be rendered as 2 squares. }
 if Assigned(FEndEdit)
 then FEndEdit(Self, EditorPrevCol, EditorPrevRow);
end;



procedure TEnhStrGrid.WndProc(var Message: TMessage);                                              { Related to OnEndEdit }
begin
 inherited;
 If EditorPrevMode Then
 Begin
   If NOT EditorMode then
   Begin
     EditorPrevMode:= EditorMode;
     EndEdit(EditorPrevCol, EditorPrevRow);
   End;
   EditorPrevRow := Row;
   EditorPrevCol := Col;
 End;
 EditorPrevMode := EditorMode;
end;



{--------------------------------------------------------------------------------------------------
                              LOAD / SAVE
--------------------------------------------------------------------------------------------------}

procedure TEnhStrGrid.Save;
begin
 SaveToFile(FileName);
end;


procedure TEnhStrGrid.SaveToFile(CONST aFileName: string);         { Save content of the entire grid (header & cells) as ANSI. It uses 255 as Delimiter instead of Enter }
VAR cl, CurRow: Integer;
    Body: string;
begin
 Body:= '';
 FileName:= aFileName;

 { Write magic no, version, comment }
 Body:= Body+ 'CBC' + Delimiter;                                                                   { Magic number (Cubic) }
 Body:= Body+ '0003'+ Delimiter;                                                                   {  File version }
 Body:= Body+ Tag1  + Delimiter;                                                                   { store user defined data }
 Body:= Body+ Tag2  + Delimiter;                                                                   { store user defined data }
 Body:= Body+ Tag3  + Delimiter;                                                                   { store user defined data }
 Body:= Body+ Tag4  + Delimiter;                                                                   { store user defined data }
 Body:= Body+ Tag5  + Delimiter;                                                                   { store user defined data }

 { Write RowCount/ColCount }
 Body:= Body+ IntToStr(RowCount)+ Delimiter;                                                            { Row7 }
 Body:= Body+ IntToStr(ColCount)+ Delimiter;                                                            { Row8 }

 { Write column width }
 for cl:= 0 TO ColCount-1
  DO Body:= Body+ IntToStr(ColWidths[cl])+ Delimiter;

 { Write cell content }
 for CurRow:= 0 to RowCount-1 DO
  for Cl:= 0 TO ColCount-1 DO
    Body:= Body+ ReplaceCharF(Cells[Cl, CurRow], Delimiter, ' ')+ Delimiter;                       { Make sure the user didn't used the Delimiter in the text he entered into the grid }

 StringToFile(aFileName, Body, woOverwrite, wpAuto);
end;


function TEnhStrGrid.LoadFromFile(CONST aFileName: string): Boolean;  { It uses 255 as Delimiter instead of Enter }
VAR
   TslLine: Integer;
   TSL: TStringList;

  function LoadV2: Boolean;                                                                        { There are no programs that are using this version distributed on Internet. CAN BE DELETED }
  CONST MetaSize= 5;
  VAR Cl, CurRow: Integer;
  begin
   Result:= TRUE;
   if TSL.Count < MetaSize then EXIT(FALSE);                                                       { Truncated file - header incomplete }

   { Restore number of cells }
   RowCount:= StrToInt(TSL[3]);
   ColCount:= StrToIntDef(TSL[4], 1);
   FixFixedRow;

   { Restore cells width }
   if TSL.Count < MetaSize+ ColCount then EXIT(FALSE);                                             { Truncated file - width data incomplete }
   for Cl:= 0 TO ColCount-1
    DO ColWidths[Cl]:= StrToIntDef(TSL[Cl+MetaSize], 40);                                          { +MetaSize because the first MetaSize lines are the file header, not column widths }

   { Restore cell content }
   for CurRow:= 0 to RowCount-1 DO
    for Cl:= 0 TO ColCount-1 DO
     begin
      TslLine:= Cl+ ((CurRow * ColCount)+ (MetaSize+ ColCount));                                   { +ColCount in order to skip over 'column width' data }
      if TslLine>= TSL.Count then EXIT(FALSE);
      Cells[Cl, CurRow]:= TSL[TslLine];
     end;
  end;

  function LoadV3: Boolean;
  CONST MetaSize= 9;
  VAR Cl, CurRow: Integer;
  begin
   Result:= TRUE;
   if TSL.Count < MetaSize then EXIT(FALSE);                                                       { Truncated file - header incomplete }

   { Restore number of cells }
   Tag1:= TSL[2];
   Tag2:= TSL[3];
   Tag3:= TSL[4];
   Tag4:= TSL[5];
   Tag5:= TSL[6];

   RowCount:= StrToInt(TSL[7]);
   ColCount:= StrToIntDef(TSL[8], 1);
   FixFixedRow;

   { Restore cells width }
   if TSL.Count < MetaSize+ ColCount then EXIT(FALSE);                                             { Truncated file - width data incomplete }
   for Cl:= 0 TO ColCount-1
    DO ColWidths[Cl]:= StrToIntDef(TSL[Cl+MetaSize], 40);                                          { +MetaSize because the first 9 lines are the file header (magic number, version, Tag1..Tag5, RowCount, ColCount), not column widths }

   { Restore cell content }
   for CurRow:= 0 to RowCount-1 DO
    for Cl:= 0 TO ColCount-1 DO
     begin
      TslLine:= Cl+ ((CurRow * ColCount)+ (MetaSize+ ColCount));                                   { +ColCount in order to skip over 'column width' data }
      if TslLine>= TSL.Count then EXIT(FALSE);
      Cells[Cl, CurRow]:= TSL[TslLine];
     end;
  end;

begin
 Clear;
 FileName:= aFileName;

 Result:= FileExists(FileName, TRUE);
 if NOT Result then EXIT;

 TSL:= TStringList.Create;
 TRY
   TSL.LoadFromFile(FileName);

   { Convert delimiter to ENTER in order to have multiple lines in TSL }
   TSL.Delimiter      := Delimiter;
   TSL.StrictDelimiter:= TRUE;                                                                     { Fixes Delphi bug in which spaces were considered delimiters: http://jedqc.blogspot.com.es/2005/12/d2006-new-strictdelimiter-property.html }
   TSL.QuoteChar      := #0;                                                                       { SaveToFile never quotes, so disable quote processing. Otherwise a cell starting with a double-quote derails the parser (TStrings.SetDelimitedText only skips quote handling when QuoteChar=#0) }
   TSL.DelimitedText  := TSL.Text;

   { Validate minimum data }
   if TSL.Count < 2 then EXIT(FALSE);

   { Check magic number }
   if TSL[0]<> 'CBC' then EXIT(FALSE);

   { Check version }
   if TSL[1]= '0002'
   then Result:= LoadV2
   else
     if TSL[1]= '0003'
     then Result:= LoadV3
     else EXIT(FALSE);

 FINALLY
   FreeAndNil(TSL);
 END;
end;




procedure TEnhStrGrid.SaveAsCsv (CONST aFileName: string; CONST Delimiter: Char= ',');
VAR
   CsvContent: string;
begin
 CsvContent:= GetAllContent(Delimiter);
 StringToFile(aFileName, CsvContent, woOverwrite, wpAuto);
end;



procedure TEnhStrGrid.SaveHeaderWidths(CONST aFileName: string);         { Save only the column widths. The first row holds the text 'Column widths', the second holds ColCount, then comes one width per row }
VAR cl: Integer;
    Body: string;
begin
 Body:= 'Column widths'+ CRLFw;
 Body:= Body+ IntToStr(ColCount)+ CRLFw;    { Write ColCount }

 { Write column width }
 for cl:= 0 TO ColCount-1
  DO Body:= Body+ IntToStr(ColWidths[cl])+ CRLFw;
 StringToFile(aFileName, Body, woOverwrite, wpOff);
end;



{ Loads column widths from a file. File format: Line0=comment, Line1=ColCount, Lines2+=widths }
function TEnhStrGrid.LoadHeaderWidths(CONST aFileName: string): Boolean;
VAR
   TSL: TStringList;
   Cl, ColCnt: Integer;
begin
 Result:= FileExists(aFileName, TRUE);
 if NOT Result then EXIT;

 TSL:= StringFromFileTSL(aFileName);
 TRY
   if TSL.Count < 2 then EXIT(FALSE);                                { File too short - missing header }
   ColCnt:= StrToIntDef(TSL[1], -1);
   if ColCnt = -1        then EXIT(FALSE);                           { 'ColumnCount' invalid }
   if ColCount <> ColCnt then EXIT(FALSE);                           { 'ColumnCount' from file doesn't match the actual ColumnCount }
   if TSL.Count < ColCount + 2 then EXIT(FALSE);                     { File too short - missing width data }

   { Restore column widths. TSL[2] is width of column 0, TSL[3] is width of column 1, etc. }
   for Cl:= 0 TO ColCount-1 DO
    ColWidths[Cl]:= StrToIntDef(TSL[Cl+2], 40);
 FINALLY
   FreeAndNil(TSL);
 END;
end;



{--------------------------------------------------------------------------------------------------
   CONTENT
--------------------------------------------------------------------------------------------------}
function TEnhStrGrid.WholeGridRect: TRect;
begin
 Result.Left:= 0;
 Result.Top := 0;
 Result.Bottom:= RowCount-1;
 Result.Right := ColCount-1;
end;


function TEnhStrGrid.GetContent (Rectangle: TRect; Delimiter: Char= ','): string;                  { Returns the content of the cells inside Rectangle. The cells are separated by 'Delimiter' }
VAR
   cl, rw: Integer;

  function GetCellSafe: string;
  begin
    Result:= Cells[cl, rw];
    { If the chosen Delimiter already exists in our text it will break the CSV format, so replace it with a semicolon (;) }
    if Delimiter= ';'                                  { If the delimiter IS the semicolon, swap to a comma instead }
    then ReplaceChar(Result, Delimiter, ',')
    else ReplaceChar(Result, Delimiter, ';');
  end;

begin
  Result := '';
  for rw := Rectangle.Top to Rectangle.Bottom DO
    for cl:= Rectangle.Left to Rectangle.Right DO
      if cl = Rectangle.Right
      then Result:= Result + GetCellSafe + CRLFw               { Don't put a delimiter after the last column. Put an ENTER instead }
      else Result:= Result + GetCellSafe + Delimiter;
end;



function TEnhStrGrid.GetSelectionContent(Delimiter: Char= ','): string;
begin
  Result:= GetContent(Rect(Selection.Left, Selection.Top, Selection.Right, Selection.Bottom), Delimiter);
end;



function TEnhStrGrid.GetAllContent(Delimiter: Char= ','): string;                                  { Returns the content of the whole grid. The cells are separated by 'Delimiter' }
begin
 Result:= GetContent(WholeGridRect, Delimiter);
end;



procedure TEnhStrGrid.ImportColumnFromClpbrd;
VAR CurRow: Integer;
    TSL: TStringList;
begin
 TSL:= TStringList.Create;
 TRY
  TSL.Text:= StringFromClipboard;

  { Make sure I have enough rows in Grid. The paste loop below writes rows Row..Row+TSL.Count-1 }
  if RowCount < Row+ TSL.Count
  then RowCount:= Row+ TSL.Count;

  { Store cell content }
  for CurRow:= 0 to TSL.Count-1
   DO Cells[Col, Row+CurRow]:= TSL[CurRow];
 FINALLY
   FreeAndNil(TSL);
 END;
end;

{$IFDEF AllowCSV}
procedure TEnhStrGrid.ImportCSV(CsvBody: AnsiString; Separator: Char= ',');
VAR
   CSV: TCSVFile;
   Rw: Integer;
   Cl: Integer;
begin
 Assert(CsvBody > '');

 CSV:= LoadCsvFromString(CsvBody, Separator);
 TRY
   //del CSV.Separator:= AnsiChar(Separator);

   RowCount:= CSV.RowCount;
   ColCount:= CSV.FieldCount;

   CSV.First;
   for Rw:= 0 to RowCount-1 DO
    begin
     for Cl:= 0 to ColCount-1
      DO Cells[Cl, Rw]:= CSV.Fields[Cl];

     if NOT CSV.EOF then CSV.Next;
    end;

 FINALLY
  FreeAndNil(CSV);
 END;
end;
{$ENDIF AllowCSV}


{EXAMPLE

function LoadCsvFromString(CONST S: string): TCSVFile;

begin
 Assert(s > '');
 Stream:= TStream.Create;
 TRY
  Stream.Write(@s, Length(s)* SizeOf(s[1]));
  Result:= TCSVFile.Create(Stream);
 FINALLY
  FreeAndNil(Stream);           <------ don't free it. still on use!
 END;
end;
}



procedure TEnhStrGrid.CopyColumn;  { Copy current column to clipboard }
VAR s: string;
    rw: Integer;
begin
 s:= '';
 for rw:= 0 to RowCount-1
  DO s:= s+ Cells[Col, rw]+ CRLFw;

 ClipBoard.AsText := s;
end;



procedure TEnhStrGrid.CopySel2Clipboard(Delimiter: Char= Tab);
begin
 ClipBoard.AsText := GetSelectionContent(delimiter);
end;


{ Pastes tab-delimited text from clipboard into the grid starting at current selection. }
procedure TEnhStrGrid.PasteFromClipboard;
begin
 PasteText(ClipBoard.AsText);
end;


{ One line of Text is one row, Tab separates the cells.
  TStrings.SetTextStr (System.Classes.pas) ends a line at CR+LF, at CR alone and at LF alone, and keeps a last line that has no line end.
  A cell right of the last column or below the last row is dropped: TStringGrid.SetCells (Vcl.Grids.pas) would store it where nobody sees it. }
procedure TEnhStrGrid.PasteText(CONST Text: string);
VAR
  Lines: TStringList;
  Line: string;
  i, TabPos, C, R: Integer;
begin
 Lines:= TStringList.Create;
 TRY
   Lines.Text:= Text;
   for i:= 0 to Lines.Count-1 do
    begin
     R:= Selection.Top + i;
     if R >= RowCount then Break;

     Line:= Lines[i];
     C:= Selection.Left;
     REPEAT
       TabPos:= Pos(Tab, Line);
       if C < ColCount then
         if TabPos > 0
         then Cells[C, R]:= System.Copy(Line, 1, TabPos - 1)
         else Cells[C, R]:= Line;
       if TabPos > 0
       then System.Delete(Line, 1, TabPos);
       Inc(C);
     UNTIL TabPos = 0;
    end;
 FINALLY
   FreeAndNil(Lines);
 END;
end;


function TEnhStrGrid.GetContentAsHTML(Rectangle: TRect; SplitEvery: Integer): string;              { SplitEvery = insert a space every N characters, so the browser can wrap a long cell }
VAR
   s: string;
   cl, lin: Integer;
begin
  Result := '<table width="'+IntToStr(Width)+'" border="1" align="center">' + CRLFw;

  for lin := Rectangle.Top to Rectangle.Bottom DO
   begin
    Result:= Result+ '<tr>'+CRLFw;
    for cl:= Rectangle.Left to Rectangle.Right DO
     begin
      s:= Cells[cl, lin];
      if Length(s) > SplitEvery
      then s:= InsertCharEvery(' ', s, SplitEvery);                                              { If the string is too long, add spaces so the browser can wrap it }

      if lin = 0
      then Result:= Result + '  <th width="'+IntToStr(ColWidths[cl])+'" scope="col">'+ s + '</th>' + CRLFw
      else Result:= Result + '  <td>'                                                + s + '</td>' + CRLFw;
     end;
    Result:= Result+ '</tr>' + CRLFw;
   end;
  Result:= Result+ '</table>';
end;


function TEnhStrGrid.GetContentAsHTML(Truncate: Integer): string;
begin
 Result:= GetContentAsHTML(WholeGridRect, Truncate);
end;



{--------------------------------------------------------------------------------------------------
                                  SORT
--------------------------------------------------------------------------------------------------}

{ This is a helper function for Sort. It checks whether the mouse has the right coordinates.
  If the mouse is between two cells it means the user wants to resize the cell, not to sort it. }
function TEnhStrGrid.MouseOnSortPos(MouseX, MouseColumn: Integer): Boolean;
CONST
   Trigger= 8;                                                                                                 { The user has to click 8 pixels inside the header (left/right) in order to sort the grid. Otherwise the click will be ignored (no sorting will take place). This is needed in order to prevent conflict between the 'Resize column' function and 'Sort' function }
VAR
   R: TRect;
begin
 R:= CellRect(MouseColumn, 0);                      { The header cell on screen: CellRect takes the horizontal scroll, the grid lines and right-to-left into account. MouseUp calls us only when row 0 is a fixed row, so it is never scrolled out }

 Result:= (MouseX > R.Left + Trigger)               { Cell start }
      AND (MouseX < R.Right- Trigger);              { Cell end }
end;


Procedure TEnhStrGrid.SortColumn(CONST ColumnToSort: Integer);
Begin
 Cursor:= crHourglass;
 TRY
  { Close editor }
  if  Editormode
  AND (goAlwaysShowEditor in Options)
  AND (Assigned(FOnUserChangedCell))
  then FOnUserChangedCell(Self, Col, Row, Cells[col, row]);

  SortedCol:= ColumnToSort;
  BeginUpdate;

  { Sort }
  NaturalSort(SortedCol);

  { Reverse sort }
  Ascending:= NOT Ascending;
  if Ascending
  then SortDirection:= sdAZ                         { DrawChevron reads it }
  else
   begin
    SortDirection:= sdZA;
    ReverseOrder;
   end;
 FINALLY
  Cursor:= crDefault;
  EndUpdate;
 END;
end;


{ Sorts the grid by text comparison. This doesn't sort numbers correctly - e.g. sorts as: 15, 150, 16
  For correct numeric sorting use NaturalSort instead.
  See: http://www.delphiforfun.org/Programs/Delphi_Techniques/GridSort.htm }
procedure TEnhStrGrid.FastSort(SortCol: Integer; CaseSensitive: Boolean);
VAR
   I, J: Integer;
begin
  if CaseSensitive
  then
   begin
    for I := FixedRows to RowCount - 2 do                                                          { Skip header row; -2 because last row has no next row }
      for J:= I + 1 to RowCount - 1 do                                                             { Compare with all subsequent rows }
       if CompareStr(Cells[SortCol, I], Cells[SortCol, J]) > 0
       then SwapRowText(j, i);                                                                     { Swap rows }
   end
  else
    for I := FixedRows to RowCount - 2 do
     for J := I + 1 to RowCount- 1 do
       if CompareText(Cells[SortCol, I], Cells[SortCol, J]) > 0
       then SwapRowText(j, i);
end;


{ Natural sort using Windows StrCmpLogicalW - correctly sorts numbers (e.g. 1, 2, 10 instead of 1, 10, 2) }
procedure TEnhStrGrid.NaturalSort(SortCol: Integer);
VAR
   I, J: Integer;
begin
 for I := FixedRows to RowCount - 2 do                                                             { Skip header row; -2 because last row has no next row }
  for J:= I + 1 to RowCount - 1 do                                                                 { Compare with all subsequent rows }
   if StrCmpLogicalW(PChar(Cells[SortCol, I]), PChar(Cells[SortCol, J])) > 0
   then SwapRowText(j, i);                                                                         { Swap rows }
end;


{Slow because it converts text to int. To be used on columns that contain ONLY numbers
procedure TEnhStrGrid.NaturalSort(iFrom, iTo, SortCol: Integer);                                              { In this procedure the algorithm expects numbers on that colum and not text
VAR I, J: Integer;
    P: Integer;
begin
 REPEAT
  I := iFrom;
  J := iTo;
  P := StrToInt(Cells[SortCol, (iFrom + iTo) shr 1]);

  REPEAT
    while StrToInt(Cells[SortCol, I])< P DO Inc(I);
    while StrToInt(Cells[SortCol, J])> P DO Dec(J);

    if I <= J then
      begin
       if I <> J
       then SwapRowText( I, J );
       Inc(I);
       Dec(J);
      end;
  UNTIL I > J;

  if iFrom< J
  then NaturalSort(iFrom, J, SortCol);
  iFrom:= I;
 UNTIL I >= iTo;
end; }



procedure TEnhStrGrid.ReverseOrder;
VAR I, J: Integer;
begin
 if RowCount <= 1 then EXIT;
 I:= FixedRows;
 J:= RowCount - 1;
 while I < J do
  begin
   SwapRowText(I, J);
   Inc(I);
   Dec(J);
  end;
end;




{--------------------------------------------------------------------------------------------------
   OTHER
--------------------------------------------------------------------------------------------------}
procedure TEnhStrGrid.SwapRowText(i, j: Integer);                                                  { Swap row i with row j: the cell text AND the objects attached to those cells. TStrings.Exchange swaps Strings and Objects together, and TStringGridStrings in Vcl.Grids does not override it. }
VAR k: Integer;
Begin
 for k:= 0 to ColCount-1
  DO Cols[k].Exchange(i, j);
end;


{procedure TEnhStrGrid.SwapRows(R1, R2: Integer);
VAR Temp: TObject;
begin

 Assert(R1>= FixedRows);
 Assert(R2>= FixedRows);
 Assert(R2< rowCount);

 Temp:= Items[R1];
 FItems[R1]:= FItems[R2];
 FItems[R2]:= Temp;
end; }


procedure TEnhStrGrid.Help;
begin
 if Assigned(FOnSort)
 AND (MouseSort= msSortShiftClick)
 then MessageInfo('Press SHIFT while clicking the top row to sort the grid.');
end;


procedure TEnhStrGrid.ToggleHeader;
begin
 if FixedRows= 0
 then FixedRows:= 1
 else FixedRows:= 0;
end;


procedure TEnhStrGrid.SetHighlight(CONST Value: string);
begin
 if FHighlight<> Value then
  begin
   FHighlight:= Value;
   InvalidateGrid;
  end;
end;



Procedure TEnhStrGrid.ExpandCenteredColumns;
Begin
 SetLength(CenteredColumns, ColCount);
End;








procedure Register;
begin
  RegisterComponents('LightSaber VCL', [TEnhStrGrid]);
end;


end.
