UNIT Test.LightCore.SortTable;

{=============================================================================================================
   2026.12.29
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Tests of LightCore.SortTable: the order of a sorted table.
   Every row is named by one letter (its RowId), and an order is written as the letters from top to bottom.
   The texts are chosen so that a comparison of the texts gives another order than a comparison of the values.
=============================================================================================================}

INTERFACE

USES
  System.SysUtils, System.DateUtils,
  DUnitX.TestFramework,
  LightCore.SortTable;

TYPE
  [TestFixture]
  TTestSortTable = class
  public
    [Test] procedure Numbers_ByValue_NotByText;
    [Test] procedure Dates_ByTime;
    [Test] procedure Texts_WithoutCase;
    [Test] procedure Texts_CaseIgnored_WindowsOrder;
    [Test] procedure NoValue_LastInBothDirections;
    [Test] procedure EqualValues_KeepBuiltOrder_InBothDirections;
    [Test] procedure PinnedRows_StayOnTop;
    [Test] procedure NoSortOrUnknownColumn_BuiltOrder;
    [Test] procedure EmptyAndOneRow;
    [Test] procedure FromText_PrefixCountsLetterCase;
    [Test] procedure NextSort_FirstClick_NumbersDown_TextsUp;
    [Test] procedure NextSort_PinnedTextRow_NumbersDown;
    [Test] procedure NextSort_SecondClick_TurnsDirection;
    [Test] procedure SortText_RoundTrip;
    [Test] procedure SortText_Unknown_NotSorted;
    [Test] procedure RowAndColumnIndex;
    [Test] procedure RightAligned_OnlyAmounts;
    [Test] procedure FitColumns_FreeWidthToLongestText;
    [Test] procedure FitColumns_LongTextsShare;
    [Test] procedure FitColumns_ShortColumnFreesRoomForAnother;
    [Test] procedure NumbersAndTexts_NumbersFirst;
    [Test] procedure FitColumns_TooNarrow_Least;
    [Test] procedure ShareWidth_CutTextGetsTheRest;
    [Test] procedure ShareWidth_AllFit_NothingAdded;
    [Test] procedure RightAligned_NumberOnItsWay;
    [Test] procedure TextOrNone_OneLine_EmptyLast;
    [Test] procedure FreeId_NumberBehindATakenOne;
  end;


IMPLEMENTATION


{ The row ids from top to bottom }
function order(CONST Table: TSortTable; CONST Column: string; Descending: Boolean): string;
VAR Row: Integer;
begin
  Result:= '';
  for Row in Table.SortedRows(TTableSort.Create(Column, Descending)) do
    Result:= Result + Table.RowIds[Row];
end;


function newTable(CONST Columns: TArray<string>): TSortTable;
begin
  Result:= Default(TSortTable);
  Result.Columns:= Columns;
end;


{ SIZE: 91.5 M < 505.8 M < 1,200.0 M, but as texts "1,200" < "505.8" < "91.5".
  COST: $9.00 < $313.54 < $1,784.73, but as texts "$1,784" < "$313" < "$9.00". }
procedure TTestSortTable.Numbers_ByValue_NotByText;
VAR T: TSortTable;
begin
  T:= newTable(['SIZE', 'COST']);
  T.AddRow('A', [NumberCell(505_800_000,   '505.8 M'),   NumberCell(9,       '$9.00')]);
  T.AddRow('B', [NumberCell(1_200_000_000, '1,200.0 M'), NumberCell(313.54,  '$313.54')]);
  T.AddRow('C', [NumberCell(91_500_000,    '91.5 M'),    NumberCell(1784.73, '$1,784.73')]);

  Assert.AreEqual('CAB', order(T, 'SIZE', FALSE));
  Assert.AreEqual('BAC', order(T, 'SIZE', TRUE));
  Assert.AreEqual('ABC', order(T, 'COST',   FALSE));
  Assert.AreEqual('CBA', order(T, 'COST',   TRUE));
end;


{ The texts are in the German order (day first), so a comparison of the texts gives A, B, C. By time: B (2025), C, A. }
procedure TTestSortTable.Dates_ByTime;
VAR T: TSortTable;
begin
  T:= newTable(['WHEN']);
  T.AddRow('A', [NumberCell(EncodeDateTime(2026, 12,  1, 8, 0, 0, 0), '01.12.2026')]);
  T.AddRow('B', [NumberCell(EncodeDateTime(2025,  6, 15, 8, 0, 0, 0), '15.06.2025')]);
  T.AddRow('C', [NumberCell(EncodeDateTime(2026,  3, 20, 8, 0, 0, 0), '20.03.2026')]);

  Assert.AreEqual('BCA', order(T, 'WHEN', FALSE));
  Assert.AreEqual('ACB', order(T, 'WHEN', TRUE));
end;


{ With case, "Zeta" (Z = 90) stands before "alpha" (a = 97) }
procedure TTestSortTable.Texts_WithoutCase;
VAR T: TSortTable;
begin
  T:= newTable(['NAME']);
  T.AddRow('A', [TextCell('Zeta')]);
  T.AddRow('B', [TextCell('alpha')]);
  T.AddRow('C', [TextCell('Beta')]);

  Assert.AreEqual('BCA', order(T, 'NAME', FALSE));
  Assert.AreEqual('ACB', order(T, 'NAME', TRUE));
end;


{ "abc" and "ABC" are equal, so they keep the built order in both directions. The E acute (#$C9) stands with the E, before Z. }
procedure TTestSortTable.Texts_CaseIgnored_WindowsOrder;
VAR T: TSortTable;
begin
  T:= newTable(['NAME']);
  T.AddRow('A', [TextCell('abc')]);
  T.AddRow('B', [TextCell('ABC')]);
  T.AddRow('C', [TextCell('Zeta')]);
  T.AddRow('D', [TextCell(#$C9 + 'tage')]);

  Assert.AreEqual('ABDC', order(T, 'NAME', FALSE));
  Assert.AreEqual('CDAB', order(T, 'NAME', TRUE));
end;


procedure TTestSortTable.NoValue_LastInBothDirections;
VAR T: TSortTable;
begin
  T:= newTable(['COST']);
  T.AddRow('A', [NoValueCell('-')]);
  T.AddRow('B', [NumberCell(5,  '$5.00')]);
  T.AddRow('C', [NoValueCell('-')]);
  T.AddRow('D', [NumberCell(-1, '-$1.00')]);

  Assert.AreEqual('DBAC', order(T, 'COST', FALSE));
  Assert.AreEqual('BDAC', order(T, 'COST', TRUE));
end;


{ 40 rows, the values 0 and 1 in turn, so the zeros are the even indexes and the ones the odd ones. More rows than the 16
  up to which a quick sort could end in an insertion sort, which would keep the order by itself. }
procedure TTestSortTable.EqualValues_KeepBuiltOrder_InBothDirections;
CONST
  ROWS = 40;
VAR
  T: TSortTable;
  Up, Down: TArray<Integer>;
  i: Integer;
begin
  T:= newTable(['N']);
  for i:= 0 to ROWS - 1 do
    T.AddRow(IntToStr(i), [NumberCell(i mod 2, IntToStr(i mod 2))]);

  Up  := T.SortedRows(TTableSort.Create('N', FALSE));
  Down:= T.SortedRows(TTableSort.Create('N', TRUE));
  Assert.AreEqual(ROWS, Length(Up));
  Assert.AreEqual(ROWS, Length(Down));
  for i:= 0 to ROWS div 2 - 1 do
   begin
    Assert.AreEqual(2 * i,     Up[i],                 'Up, the zeros');
    Assert.AreEqual(2 * i + 1, Up[ROWS div 2 + i],    'Up, the ones');
    Assert.AreEqual(2 * i + 1, Down[i],               'Down, the ones');
    Assert.AreEqual(2 * i,     Down[ROWS div 2 + i],  'Down, the zeros');
   end;
end;


{ A is the row of totals: its 50 is neither the lowest nor, in the second column, the highest value }
procedure TTestSortTable.PinnedRows_StayOnTop;
VAR T: TSortTable;
begin
  T:= newTable(['N']);
  T.PinnedRows:= 1;
  T.AddRow('A', [NumberCell(50, '50')]);
  T.AddRow('B', [NumberCell(90, '90')]);
  T.AddRow('C', [NumberCell(10, '10')]);
  T.AddRow('D', [NumberCell(70, '70')]);

  Assert.AreEqual('ACDB', order(T, 'N', FALSE));
  Assert.AreEqual('ABDC', order(T, 'N', TRUE));

  T.PinnedRows:= 9;
  Assert.AreEqual('ABCD', order(T, 'N', TRUE), 'More pinned rows than rows');
end;


procedure TTestSortTable.NoSortOrUnknownColumn_BuiltOrder;
VAR T: TSortTable;
begin
  T:= newTable(['N']);
  T.AddRow('B', [NumberCell(2, '2')]);
  T.AddRow('A', [NumberCell(1, '1')]);
  T.AddRow('C', [NumberCell(3, '3')]);

  Assert.AreEqual('BAC', order(T, '', TRUE));
  Assert.AreEqual('BAC', order(T, 'GONE', FALSE));
end;


procedure TTestSortTable.EmptyAndOneRow;
VAR T: TSortTable;
begin
  T:= newTable(['N']);
  Assert.AreEqual(0, Length(T.SortedRows(TTableSort.Create('N', TRUE))));
  T.AddRow('A', [NumberCell(1, '1')]);
  Assert.AreEqual('A', order(T, 'N', TRUE));
end;


procedure TTestSortTable.FromText_PrefixCountsLetterCase;
begin
  Assert.AreEqual('COST', TTableSort.FromText('desc COST').Column);
  Assert.IsTrue(TTableSort.FromText('desc COST').Descending);
  Assert.AreEqual('COST', TTableSort.FromText('asc COST').Column);
  Assert.IsFalse(TTableSort.FromText('asc COST').Descending);
  Assert.AreEqual('', TTableSort.FromText('DESC COST').Column, 'capitals: not a text of ToText');
  Assert.AreEqual('', TTableSort.FromText('').Column);
end;


{ The first row of COST has no value: the next one says that it is a column of numbers. EMPTY has no value at all. }
procedure TTestSortTable.NextSort_FirstClick_NumbersDown_TextsUp;
VAR
  T: TSortTable;
  S: TTableSort;
begin
  T:= newTable(['NAME', 'COST', 'EMPTY']);
  T.AddRow('A', [TextCell('x'), NoValueCell('-'),       NoValueCell('-')]);
  T.AddRow('B', [TextCell('y'), NumberCell(1, '$1.00'), NoValueCell('-')]);

  S:= T.NextSort(Default(TTableSort), 0);
  Assert.AreEqual('NAME', S.Column);
  Assert.IsFalse(S.Descending, 'Texts start with A');

  S:= T.NextSort(S, 1);
  Assert.AreEqual('COST', S.Column);
  Assert.IsTrue(S.Descending, 'Numbers start with the highest');

  S:= T.NextSort(S, 2);
  Assert.AreEqual('EMPTY', S.Column);
  Assert.IsFalse(S.Descending);
end;


{ A pinned row of totals has a text where the rows below it have a number: it does not decide the direction }
procedure TTestSortTable.NextSort_PinnedTextRow_NumbersDown;
VAR
  T: TSortTable;
  S: TTableSort;
begin
  T:= newTable(['MONTH', 'COST']);
  T.AddRow('All', [TextCell('All months'),   NumberCell(3, '$3.00')]);
  T.AddRow('Nov', [NumberCell(11, '2026-11'), NumberCell(1, '$1.00')]);
  T.AddRow('Dec', [NumberCell(12, '2026-12'), NumberCell(2, '$2.00')]);
  T.PinnedRows:= 1;

  S:= T.NextSort(TTableSort.Create('COST', TRUE), 0);
  Assert.AreEqual('MONTH', S.Column);
  Assert.IsTrue(S.Descending, 'The newest month first');
end;


procedure TTestSortTable.NextSort_SecondClick_TurnsDirection;
VAR
  T: TSortTable;
  S: TTableSort;
begin
  T:= newTable(['NAME', 'COST']);
  T.AddRow('A', [TextCell('x'), NumberCell(1, '$1.00')]);

  S:= T.NextSort(TTableSort.Create('COST', TRUE), 1);
  Assert.AreEqual('COST', S.Column);
  Assert.IsFalse(S.Descending, 'Second click');
  S:= T.NextSort(S, 1);
  Assert.IsTrue(S.Descending, 'Third click');
end;


procedure TTestSortTable.SortText_RoundTrip;
VAR S: TTableSort;
begin
  Assert.AreEqual('desc SHOP''S COST (EST.)', TTableSort.Create('SHOP''S COST (EST.)', TRUE).ToText);
  Assert.AreEqual('asc LAST USED',                 TTableSort.Create('LAST USED', FALSE).ToText);
  Assert.AreEqual('',                              Default(TTableSort).ToText);

  S:= TTableSort.FromText('desc SHOP''S COST (EST.)');
  Assert.AreEqual('SHOP''S COST (EST.)', S.Column);
  Assert.IsTrue(S.Descending);
  S:= TTableSort.FromText('asc LAST USED');
  Assert.AreEqual('LAST USED', S.Column);
  Assert.IsFalse(S.Descending);
end;


procedure TTestSortTable.SortText_Unknown_NotSorted;
begin
  Assert.AreEqual('', TTableSort.FromText('').Column);
  Assert.AreEqual('', TTableSort.FromText('COST').Column);
  Assert.AreEqual('', TTableSort.FromText('desc').Column);
end;


procedure TTestSortTable.RowAndColumnIndex;
VAR T: TSortTable;
begin
  T:= newTable(['NAME', 'COST']);
  T.AddRow('A', [TextCell('x'), NumberCell(1, '$1.00')]);
  T.AddRow('B', [TextCell('y'), NumberCell(2, '$2.00')]);

  Assert.AreEqual(1,  T.ColumnIndex('COST'));
  Assert.AreEqual(-1, T.ColumnIndex('GONE'));
  Assert.AreEqual(1,  T.RowIndex('B'));
  Assert.AreEqual(-1, T.RowIndex(''));
  Assert.AreEqual('y|$2.00', string.Join('|', T.Rows[1]));
end;


procedure TTestSortTable.RightAligned_OnlyAmounts;
VAR T: TSortTable;
begin
  T:= newTable(['PRI', 'ID', 'DAY', 'SIZE', 'START', 'NAME', 'RUN', 'EMPTY', 'COST', 'LOSS', 'PLUS', 'WAIT']);
  T.AddRow('A', [NumberCell(1, 'P1'), NumberCell(12, 'T12'), NumberCell(1, '2026-12-24'), NumberCell(1, '118.1 M'), NumberCell(410, '~410'), TextCell('7zip'), NoValueCell('own window'), NoValueCell(''), NumberCell(5, '$5.00'), NumberCell(-1, '-$1.00'), NumberCell(3, '+3'), NumberCell(0, 'Counting...')]);
  T.AddRow('B', [NumberCell(2, 'P2'), NumberCell(3, 'T3'), NumberCell(2, '2026-12-23'), NumberCell(2, '<0.1 M'), NoValueCell('-'), TextCell('9'), NumberCell(5, '~5.1 K'), NoValueCell(''), NumberCell(6, '$6.00'), NumberCell(-2, '-$2.00'), NumberCell(4, '+4'), NumberCell(0, 'Counting...')]);
  Assert.IsFalse(T.RightAligned(0), 'P1 is a name');
  Assert.IsFalse(T.RightAligned(1), 'T12 is a name');
  Assert.IsFalse(T.RightAligned(2), 'a date');
  Assert.IsTrue (T.RightAligned(3), '118.1 M');
  Assert.IsTrue (T.RightAligned(4), '~410, and a cell with no value');
  Assert.IsFalse(T.RightAligned(5), 'a text that starts with a digit');
  Assert.IsTrue (T.RightAligned(6), 'own window, then ~5.1 K');
  Assert.IsFalse(T.RightAligned(7), 'no value at all');
  Assert.IsTrue (T.RightAligned(8), '$5.00');
  Assert.IsTrue (T.RightAligned(9), '-$1.00');
  Assert.IsTrue (T.RightAligned(10), '+3');
  Assert.IsTrue (T.RightAligned(11), 'every amount is on its way');
end;


procedure TTestSortTable.FitColumns_FreeWidthToLongestText;
VAR W: TArray<Integer>;
begin
  W:= FitColumns([50, 80, 200], [TRUE, FALSE, TRUE], 500, 40);
  Assert.AreEqual(50,  W[0]);
  Assert.AreEqual(80,  W[1]);
  Assert.AreEqual(370, W[2]);
end;


{ 600 - 100 = 500 for the texts: 60 for the short one, 220 for each long one }
procedure TTestSortTable.FitColumns_LongTextsShare;
VAR W: TArray<Integer>;
begin
  W:= FitColumns([900, 100, 60, 400], [TRUE, FALSE, TRUE, TRUE], 600, 40);
  Assert.AreEqual(220, W[0]);
  Assert.AreEqual(100, W[1]);
  Assert.AreEqual(60,  W[2]);
  Assert.AreEqual(220, W[3]);
end;


{ 170 does not fit into a third of 500. The column of 60 leaves 440 for two, and then 170 fits into the half. }
procedure TTestSortTable.FitColumns_ShortColumnFreesRoomForAnother;
VAR W: TArray<Integer>;
begin
  W:= FitColumns([170, 60, 900], [TRUE, TRUE, TRUE], 500, 40);
  Assert.AreEqual(170, W[0]);
  Assert.AreEqual(60,  W[1]);
  Assert.AreEqual(270, W[2]);
end;


procedure TTestSortTable.NumbersAndTexts_NumbersFirst;
VAR T: TSortTable;
begin
  T:= newTable(['N']);
  T.AddRow('A', [TextCell('1')]);
  T.AddRow('B', [NumberCell(5, '5')]);
  Assert.AreEqual('BA', order(T, 'N', FALSE));
  Assert.AreEqual('AB', order(T, 'N', TRUE));
end;


procedure TTestSortTable.FitColumns_TooNarrow_Least;
VAR W: TArray<Integer>;
begin
  W:= FitColumns([300, 100], [TRUE, FALSE], 110, 40);
  Assert.AreEqual(40,  W[0]);
  Assert.AreEqual(100, W[1]);
end;


{ 1000 - 50 - 100 - 30 = 820 for the long text }
procedure TTestSortTable.ShareWidth_CutTextGetsTheRest;
VAR W: TArray<Integer>;
begin
  W:= ShareWidth([50, 2000, 100, 30], [TRUE, TRUE, TRUE, FALSE], 1000, 40);
  Assert.AreEqual(50,  W[0]);
  Assert.AreEqual(820, W[1]);
  Assert.AreEqual(100, W[2]);
  Assert.AreEqual(30,  W[3]);
end;


procedure TTestSortTable.ShareWidth_AllFit_NothingAdded;
VAR W: TArray<Integer>;
begin
  W:= ShareWidth([50, 80, 200], [TRUE, FALSE, TRUE], 500, 40);
  Assert.AreEqual(50,  W[0]);
  Assert.AreEqual(80,  W[1]);
  Assert.AreEqual(200, W[2]);
end;


{ "Counting..." stands where a number will be. Alone it makes no column of amounts out of a column of names. }
procedure TTestSortTable.RightAligned_NumberOnItsWay;
VAR T: TSortTable;
begin
  T:= newTable(['LEFT', 'ID']);
  T.AddRow('A', [NumberCell(5, '5 min'),       NumberCell(1, 'Counting...')]);
  T.AddRow('B', [NumberCell(0, 'Counting...'), NumberCell(12, 'T12')]);
  Assert.IsTrue (T.RightAligned(0), '5 min, then Counting...');
  Assert.IsFalse(T.RightAligned(1), 'Counting..., then T12');
end;


procedure TTestSortTable.TextOrNone_OneLine_EmptyLast;
VAR T: TSortTable;
begin
  Assert.AreEqual('one two three', TextOrNone('  one'#13#10'two'#10'three'#13#10).Text);
  T:= newTable(['NOTE']);
  T.AddRow('A', [TextOrNone(' '#13#10)]);
  T.AddRow('B', [TextOrNone('x')]);
  T.AddRow('C', [TextOrNone('a')]);
  Assert.AreEqual('',    T.Rows[0][0]);
  Assert.AreEqual('CBA', order(T, 'NOTE', FALSE));
  Assert.AreEqual('BCA', order(T, 'NOTE', TRUE));
end;


procedure TTestSortTable.FreeId_NumberBehindATakenOne;
VAR T: TSortTable;
begin
  T:= newTable(['N']);
  Assert.AreEqual('A', T.FreeId('A'));
  T.AddRow('A',    [NumberCell(1, '1')]);
  Assert.AreEqual('A #2', T.FreeId('A'));
  T.AddRow('A #2', [NumberCell(1, '1')]);
  Assert.AreEqual('A #3', T.FreeId('A'));
end;


INITIALIZATION
  TDUnitX.RegisterTestFixture(TTestSortTable);
end.
