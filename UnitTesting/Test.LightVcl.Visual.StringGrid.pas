unit Test.LightVcl.Visual.StringGrid;

{=============================================================================================================
   2026.12.03
   Unit tests for LightVcl.Visual.StringGrid.pas

   TTestEnhStrGridPaste tests TEnhStrGrid.PasteText, the routine behind PasteFromClipboard, with literal text.
   No test touches the clipboard: the clipboard belongs to the person at the computer.
   The grid sits on a form that is never shown, so no window comes on screen.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  Vcl.Forms,
  Vcl.Controls,
  Vcl.Grids,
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


initialization
  TDUnitX.RegisterTestFixture(TTestEnhStrGridPaste);

end.
