UNIT LightCore.SortTable;

{=============================================================================================================
   2026.12.29
   www.GabrielMoraru.com
   Github.com/GabrielOnDelphi/Delphi-LightSaber/blob/main/System/Copyright.txt
--------------------------------------------------------------------------------------------------------------
   TSortTable - a table that the user can sort by any column.
   It knows no VCL, no FMX and no file.
   LightVcl.Visual.SortTableGrid shows such a table in a TStringGrid, handles the click on a header and remembers the sort.
   Tests: UnitTesting\Test.LightCore.SortTable.pas

   A cell has two parts: the text on screen and the value it stands for (TSortKey). The sort compares the values only:
   "505.8 M" and "91.5 M" compare as 505,800,000 and 91,500,000, and a date compares as a TDateTime.

   How to build a table: set Columns, then call AddRow once per row, with one cell per column:
     NumberCell   - a number or a TDateTime, with its text
     TextCell     - a text, compared without case in the order of Windows
     NoValueCell  - a value that is not known ("-")
   RowId names the record of a row (a session id, a folder).
   It must differ from row to row: the selection follows it when the rows change their places.

   The order:
     - A cell with no value stands below every cell with one, in both directions.
     - Rows with equal values keep the order in which the table was built, in both directions.
     - The first PinnedRows rows stay on top, whatever the sort (a row of totals).
   A column of numbers starts with the highest value, a column of texts with A (NextSort).
=============================================================================================================}

INTERFACE

USES
  System.SysUtils;

TYPE
  TSortKeyKind = (skNone,       { No value is known }
                  skNumber,
                  skText);

  TSortKey = record
    Kind: TSortKeyKind;
    Number: Double;             { skNumber. An Int64 is exact up to 2^53. }
    Text: string;               { skText }
  end;

  TTableCell = record
    Text: string;               { What the grid shows }
    Key: TSortKey;              { What the sort compares }
  end;

  { By which column a table is sorted.
    The column is kept by its header text, not by its number: a remembered sort survives a new column in front of it. }
  TTableSort = record
    Column: string;             { '' = not sorted: the order in which the table was built }
    Descending: Boolean;
    constructor Create(CONST AColumn: string; ADescending: Boolean);
    function  ToText: string;                                        { "desc COST"; '' when not sorted }
    class function FromText(CONST Text: string): TTableSort; static; { Not sorted when Text is none of ToText's }
  end;

  TSortTableRow = TArray<string>;

  TSortTable = record
    Columns: TArray<string>;            { The header row }
    Rows: TArray<TSortTableRow>;          { The texts, one per column, in the order in which the table was built }
    Keys: TArray<TArray<TSortKey>>;     { The values, same indexes as Rows }
    RowIds: TArray<string>;             { One per row }
    PinnedRows: Integer;                { The first rows that no sort moves }
    DefaultSort: TTableSort;            { The sort until the user clicks a header }
    FitToGrid: Boolean;                 { For a table with long texts: its columns share the width of the grid, at every width. FALSE = each column as wide as its widest text. }
    MaxWidths: TArray<Integer>;         { The most that each column asks for in the large look of TSortTableGrid, in pixels at 96 PPI; 0 = no limit. Empty = no limits. }
    procedure AddRow(CONST RowId: string; CONST Cells: array of TTableCell);
    function  FreeId(CONST RowId: string): string;                   { RowId; when a row has it already, RowId with a number behind it }
    function  ColumnIndex(CONST Column: string): Integer;            { -1 when the table has no such column }
    function  RowIndex(CONST RowId: string): Integer;                { Into Rows; -1 when the table has no such row }
    function  RightAligned(Col: Integer): Boolean;                   { TRUE for a column of amounts ("118.1 M", "~410", "12 days"). A date, "P1" and "T12" are no amounts. }
    function  SortedRows(CONST Sort: TTableSort): TArray<Integer>;   { SortedRows[i] = the index into Rows of the row that stands at place i }
    function  NextSort(CONST Sort: TTableSort; Col: Integer): TTableSort;   { The sort after a click on the header of column Col }
  end;


function NumberCell (CONST Value: Double; CONST Text: string): TTableCell;
function TextCell   (CONST Text: string): TTableCell;
function NoValueCell(CONST Text: string): TTableCell;
function TextOrNone (CONST Text: string): TTableCell;    { A text of one line; an empty one stands below every other, in both directions }

{ The widths of the columns of a table that is Total wide. Natural: the width that each column asks for.
  A column of amounts gets what it asks for. The text columns share the rest: a short one gets what it asks for, the long ones get equal parts, but at least Least.
  Width that nobody asks for goes to the longest text column. }
function FitColumns(CONST Natural: TArray<Integer>; CONST IsText: TArray<Boolean>; Total, Least: Integer): TArray<Integer>;

{ The same, but width that nobody asks for stays free: when all texts fit, each column gets what it asks for, so that no gap opens between two columns }
function ShareWidth(CONST Natural: TArray<Integer>; CONST IsText: TArray<Boolean>; Total, Least: Integer): TArray<Integer>;


IMPLEMENTATION

USES
  LightCore, System.StrUtils, System.Generics.Collections, System.Generics.Defaults, System.Math;

CONST
  ASC_PREFIX  = 'asc ';
  DESC_PREFIX = 'desc ';


function NumberCell(CONST Value: Double; CONST Text: string): TTableCell;
begin
  Result:= Default(TTableCell);
  Result.Text      := Text;
  Result.Key.Kind  := skNumber;
  Result.Key.Number:= Value;
end;


function TextCell(CONST Text: string): TTableCell;
begin
  Result:= Default(TTableCell);
  Result.Text    := Text;
  Result.Key.Kind:= skText;
  Result.Key.Text:= Text;
end;


function NoValueCell(CONST Text: string): TTableCell;
begin
  Result:= Default(TTableCell);
  Result.Text:= Text;
end;


{ A line break would show as a box in a grid cell }
function TextOrNone(CONST Text: string): TTableCell;
VAR Line: string;
begin
  Line:= Trim(FlattenLineBreaks(Text));
  if Line = ''
  then Result:= NoValueCell('')
  else Result:= TextCell(Line);
end;


{ TTableSort }

constructor TTableSort.Create(CONST AColumn: string; ADescending: Boolean);
begin
  Column    := AColumn;
  Descending:= ADescending;
end;


function TTableSort.ToText: string;
begin
  if Column = '' then EXIT('');
  if Descending
  then Result:= DESC_PREFIX + Column
  else Result:= ASC_PREFIX  + Column;
end;


class function TTableSort.FromText(CONST Text: string): TTableSort;
begin
  if StartsStr(DESC_PREFIX, Text)
  then EXIT(TTableSort.Create(Copy(Text, Length(DESC_PREFIX) + 1, MaxInt), TRUE));
  if StartsStr(ASC_PREFIX, Text)
  then EXIT(TTableSort.Create(Copy(Text, Length(ASC_PREFIX)  + 1, MaxInt), FALSE));
  Result:= Default(TTableSort);
end;


{ TSortTable }

procedure TSortTable.AddRow(CONST RowId: string; CONST Cells: array of TTableCell);
VAR Row, Col: Integer;
begin
  Assert(Length(Cells) = Length(Columns), 'TSortTable.AddRow: one cell per column');
  Row:= Length(Rows);
  SetLength(Rows,   Row + 1);
  SetLength(Keys,   Row + 1);
  SetLength(RowIds, Row + 1);
  RowIds[Row]:= RowId;
  SetLength(Rows[Row], Length(Cells));
  SetLength(Keys[Row], Length(Cells));
  for Col:= 0 to High(Cells) do
   begin
    Rows[Row][Col]:= Cells[Col].Text;
    Keys[Row][Col]:= Cells[Col].Key;
   end;
end;


function TSortTable.FreeId(CONST RowId: string): string;
VAR Number: Integer;
begin
  Result:= RowId;
  Number:= 1;
  while RowIndex(Result) >= 0 do
   begin
    Inc(Number);
    Result:= RowId + ' #' + IntToStr(Number);
   end;
end;


function TSortTable.ColumnIndex(CONST Column: string): Integer;
VAR i: Integer;
begin
  for i:= 0 to High(Columns) do
    if Columns[i] = Column then EXIT(i);
  Result:= -1;
end;


function TSortTable.RowIndex(CONST RowId: string): Integer;
VAR i: Integer;
begin
  for i:= 0 to High(RowIds) do
    if RowIds[i] = RowId then EXIT(i);
  Result:= -1;
end;


{ < 0 when A stands above B.
  A cell with no value stands last in both directions.
  In a column that mixes numbers and texts the numbers come first when the sort is ascending. }
function compareKeys(CONST A, B: TSortKey; Descending: Boolean): Integer;
begin
  if (A.Kind = skNone) OR (B.Kind = skNone)
  then EXIT(Ord(A.Kind = skNone) - Ord(B.Kind = skNone));

  if A.Kind <> B.Kind
  then Result:= Ord(A.Kind) - Ord(B.Kind)
  else
    if A.Kind = skNumber
    then Result:= CompareValue(A.Number, B.Number)
    else Result:= AnsiCompareText(A.Text, B.Text);

  if Descending
  then Result:= -Result;
end;


function TSortTable.SortedRows(CONST Sort: TTableSort): TArray<Integer>;
VAR
  i, Col, Pinned: Integer;
  Descending: Boolean;
  RowKeys: TArray<TArray<TSortKey>>;     { An anonymous method of a record cannot capture Self }
begin
  SetLength(Result, Length(Rows));
  for i:= 0 to High(Result) do
    Result[i]:= i;

  Col:= ColumnIndex(Sort.Column);
  Pinned:= EnsureRange(PinnedRows, 0, Length(Rows));
  if (Col < 0) OR (Length(Rows) - Pinned < 2) then EXIT;

  RowKeys:= Keys;
  Descending:= Sort.Descending;
  TArray.Sort<Integer>(Result, TComparer<Integer>.Construct(
    function(CONST A, B: Integer): Integer
    begin
      Result:= compareKeys(RowKeys[A][Col], RowKeys[B][Col], Descending);
      if Result = 0
      then Result:= A - B;      { Equal values keep the built order. TArray.Sort alone does not promise that. }
    end),
    Pinned, Length(Rows) - Pinned);
end;


function FitColumns(CONST Natural: TArray<Integer>; CONST IsText: TArray<Boolean>; Total, Least: Integer): TArray<Integer>;
VAR
  Col, Rest, Open, Share, Longest: Integer;
  Done: TArray<Boolean>;
  Changed: Boolean;
begin
  Result := Copy(Natural);
  Rest   := Total;
  Open   := 0;
  Longest:= -1;
  SetLength(Done, Length(Natural));
  for Col:= 0 to High(Natural) do
    if IsText[Col] then
     begin
      Inc(Open);
      if (Longest < 0) OR (Natural[Col] > Natural[Longest])
      then Longest:= Col;
     end
    else
     begin
      Done[Col]:= TRUE;
      Rest:= Rest - Natural[Col];
     end;

  repeat
    Changed:= FALSE;
    for Col:= 0 to High(Natural) do
      if NOT Done[Col] AND (Natural[Col] <= Rest div Open) then
       begin
        Done[Col]:= TRUE;
        Changed  := TRUE;
        Rest:= Rest - Natural[Col];
        Dec(Open);
       end;
  until NOT Changed;

  if Open > 0 then
   begin
    Share:= Rest div Open;
    if Share < Least
    then Share:= Least;
    for Col:= 0 to High(Natural) do
      if NOT Done[Col]
      then Result[Col]:= Share;
   end
  else
    if (Longest >= 0) AND (Rest > 0)
    then Result[Longest]:= Result[Longest] + Rest;
end;


function ShareWidth(CONST Natural: TArray<Integer>; CONST IsText: TArray<Boolean>; Total, Least: Integer): TArray<Integer>;
begin
  if SumInt(Natural) <= Total
  then Result:= Copy(Natural)
  else Result:= FitColumns(Natural, IsText, Total, Least);
end;


function TSortTable.RightAligned(Col: Integer): Boolean;
VAR
  Row: Integer;
  Text: string;
begin
  Result:= FALSE;
  for Row:= 0 to High(Rows) do
    case Keys[Row][Col].Kind of
      skText: EXIT(FALSE);
      skNumber:
       begin
        Text:= Rows[Row][Col];
        if EndsStr('...', Text) then      { "Counting...": the amount is on its way }
         begin
          Result:= TRUE;
          Continue;
         end;
        Result:= (Text <> '') AND CharInSet(Text[1], ['0'..'9', '~', '<', '$', '-', '+'])
             AND NOT ((Length(Text) >= 10) AND (Text[5] = '-') AND (Text[8] = '-'));      { 2026-12-24 }
        if NOT Result then EXIT;
       end;
    end;
end;


function TSortTable.NextSort(CONST Sort: TTableSort; Col: Integer): TTableSort;
VAR Row: Integer;
begin
  if Columns[Col] = Sort.Column
  then EXIT(TTableSort.Create(Sort.Column, NOT Sort.Descending));

  Result:= TTableSort.Create(Columns[Col], FALSE);
  for Row:= Max(PinnedRows, 0) to High(Keys) do       { A pinned row of totals can hold a text in a column of numbers }
    if Keys[Row][Col].Kind <> skNone then
     begin
      Result.Descending:= Keys[Row][Col].Kind = skNumber;
      EXIT;
     end;
end;


end.
