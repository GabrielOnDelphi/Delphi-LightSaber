unit Test.LightVcl.Visual.Memo;

{=============================================================================================================
   2026.10.07
   Unit tests for LightVcl.Visual.Memo.pas (TLightMemo)

   Note: TLightMemo is a VCL control that requires a parent window handle for many operations.
   Tests that require GUI context are marked with [Category('GUI')].
   These tests create a temporary form to host the memo control.

   Includes TestInsight support: define TESTINSIGHT in project options.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  Test.HiddenDesktop,
  System.SysUtils,
  System.Classes,
  Winapi.Messages,     { EM_GETFIRSTVISIBLELINE }
  Vcl.Controls,        { alClient }
  Vcl.Graphics,
  Vcl.Forms,
  Vcl.StdCtrls,
  LightVcl.Visual.Memo;

type
  [TestFixture]
  TTesTLightMemo = class
  private
    FForm: TForm;
    FMemo: TLightMemo;
    procedure SetupMemo;
    procedure TeardownMemo;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    { Basic Tests }
    [Test]
    procedure TestDefaultSearchOptions;

    [Test]
    procedure TestEmptyHint_VisibleMemo;

    [Test]
    procedure TestDefaultTypeMode;

    { AddString/AddInteger Tests }
    [Test]
    [Category('GUI')]
    procedure TestAddString;

    [Test]
    [Category('GUI')]
    procedure TestAddInteger;

    [Test]
    [Category('GUI')]
    procedure TestAddEntry;

    { Line Operations Tests }
    [Test]
    [Category('GUI')]
    procedure TestSortLines;

    [Test]
    [Category('GUI')]
    procedure TestSwapLines;

    [Test]
    [Category('GUI')]
    procedure TestSwapLines_SameIndex;

    [Test]
    [Category('GUI')]
    procedure TestSwapLines_OutOfBounds;

    [Test]
    [Category('GUI')]
    procedure TestRemoveEmptyLines;

    [Test]
    [Category('GUI')]
    procedure TestRemoveEmptyLinesEx;

    [Test]
    [Category('GUI')]
    procedure TestRemoveDuplicates;

    [Test]
    [Category('GUI')]
    procedure TestRemoveDuplicates_NoDuplicates;

    [Test]
    [Category('GUI')]
    procedure TestRemoveLines_PartialMatch;

    [Test]
    [Category('GUI')]
    procedure TestRemoveLines_ExactMatch;

    [Test]
    [Category('GUI')]
    procedure TestKeepLines;

    [Test]
    [Category('GUI')]
    procedure TestKeepFirstLines;

    [Test]
    [Category('GUI')]
    procedure TestKeepFirstLines_ZeroOrNegative;

    [Test]
    [Category('GUI')]
    procedure TestTrim;

    [Test]
    [Category('GUI')]
    procedure TestFindLine;

    [Test]
    [Category('GUI')]
    procedure TestFindLine_NotFound;

    { Count Tests }
    [Test]
    [Category('GUI')]
    procedure TestCountNonEmptyLines;

    [Test]
    [Category('GUI')]
    procedure TestCountWords;

    [Test]
    [Category('GUI')]
    procedure TestCountWords_Empty;

    { Selection Tests }
    [Test]
    [Category('GUI')]
    procedure TestSelectLine;

    [Test]
    [Category('GUI')]
    procedure TestSelectLine_OutOfBounds;

    [Test]
    [Category('GUI')]
    procedure TestSelectLine_ByText;

    [Test]
    [Category('GUI')]
    procedure TestRemoveSelection;

    { Search Tests }
    [Test]
    [Category('GUI')]
    procedure TestSearch_Found;

    [Test]
    [Category('GUI')]
    procedure TestSearch_NotFound;

    [Test]
    [Category('GUI')]
    procedure TestSearch_CaseInsensitive;

    [Test]
    [Category('GUI')]
    procedure TestSearch_Wrap;

    { Scroll Tests }
    [Test]
    [Category('GUI')]
    procedure TestScrollAtEnd;

    [Test]
    [Category('GUI')]
    procedure TestScrollAtTop;

    { CenterInView Tests }
    [Test]
    [Category('GUI')]
    procedure TestCenterInView_OutOfBounds;

    { CurrentLine Tests }
    [Test]
    [Category('GUI')]
    procedure TestCurrentLine;

    { Randomize Tests }
    [Test]
    [Category('GUI')]
    procedure TestRandomize;
  end;


  { Keys, and lines that WordWrap breaks into several rows. The form is never shown. }
  [TestFixture]
  TTestLightMemoHidden = class
  private
    FForm: TForm;
    FMemo: TLightMemo;
    procedure setWrappedText(CONST aText: string);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestCtrlA_SelectsAll;
    [Test]
    procedure TestAltGrA_SelectsNothing;

    [Test]
    procedure TestOverwrite_ReplacesNextChar;
    [Test]
    procedure TestOverwrite_BackspaceDeletesPreviousChar;
    [Test]
    procedure TestOverwrite_EndOfLineKeepsLineBreak;

    [Test]
    procedure TestLineUp_FollowsTheLine;
    [Test]
    procedure TestLineDown_FollowsTheLine;
    [Test]
    procedure TestLineUpDown_AtTheEnds;
    [Test]
    procedure TestLineUpDown_WrappedLineStaysWhole;
    [Test]
    procedure TestRandomize_WrappedLineStaysWhole;
    [Test]
    procedure TestKeepFirstLines_WrappedLineStaysWhole;
    [Test]
    procedure TestRemoveLines_LastLineLeavesLineBreak;

    [Test]
    procedure TestSortLines_WrappedLineStaysWhole;
    [Test]
    procedure TestTrim_WrappedLineStaysWhole;
    [Test]
    procedure TestRemoveDuplicates_WrappedLineStaysWhole;
    [Test]
    procedure TestRemoveLines_WrappedLineIsRemovedWhole;
    [Test]
    procedure TestRemoveLines_AllLines;
    [Test]
    procedure TestKeepLines_WrappedLineStaysWhole;
    [Test]
    procedure TestCountNonEmptyLines_WrappedLineCountsOnce;
  end;


  { EmptyHint. The form is never shown: PaintTo makes a picture of the memo. }
  [TestFixture]
  TTestLightMemoEmptyHint = class
  private
    FForm: TForm;
    FMemo: TLightMemo;
    FRepaints: Integer;                                   { How often the memo asked for a repaint }
    function firstColumn(Color: TColor): Integer;         { The first column with a pixel of this colour; -1 = none }
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test]
    procedure TestEmptyHint_OnlyWhileEmpty;
    [Test]
    procedure TestEmptyHint_StandsWhereTheTextStands;
    [Test]
    procedure TestEmptyHint_TypingRepaints;
    [Test]
    procedure TestEmptyHint_NewValueRepaints;
    [Test]
    procedure TestEmptyHint_FocusRepaints;
    [Test]
    procedure TestEmptyHint_DefaultsAreNotStored;
  end;

implementation

uses
  Winapi.Windows,      { SetKeyboardState }
  System.UITypes,
  System.TypInfo;

type
  TLightMemoAccess = class(TLightMemo);   { Opens the protected KeyDown }

  TMemoProbe = class(TLightMemo)
  public
    Repaints: PInteger;                   { Invalidate runs in the constructor too, before this is set }
    procedure Invalidate; override;
  end;

const
  LongLine = 'needle one two three four five six seven eight nine ten eleven twelve thirteen fourteen fifteen';   { Too long for one row of the 100 pixel memo of TTestLightMemoHidden }

{ TTesTLightMemo }

procedure TTesTLightMemo.Setup;
begin
  // Basic setup - GUI-dependent tests will call SetupMemo
end;

procedure TTesTLightMemo.TearDown;
begin
  TeardownMemo;
end;

procedure TTesTLightMemo.SetupMemo;
begin
  if FForm = nil then
  begin
    FForm:= TForm.Create(nil);
    FForm.Width:= 400;
    FForm.Height:= 300;

    FMemo:= TLightMemo.Create(FForm);
    FMemo.Parent:= FForm;
    FMemo.Align:= alClient;

    FForm.Show;
    Application.ProcessMessages;
  end;
end;

procedure TTesTLightMemo.TeardownMemo;
begin
  if FForm <> nil then
  begin
    FreeAndNil(FMemo);
    FreeAndNil(FForm);
  end;
end;


{ Basic Tests }

{ Windows paints a visible memo itself (WM_PAINT with no DC). TTestLightMemoEmptyHint covers only PaintTo, which hands over a DC. }
procedure TTesTLightMemo.TestEmptyHint_VisibleMemo;

  function redPixels: Integer;
  var
    DC: HDC;
    X, Y: Integer;
  begin
    Result:= 0;
    FMemo.Update;
    DC:= GetDC(FMemo.Handle);
    try
      for Y:= 0 to 40 do
        for X:= 0 to 120 do
          if GetPixel(DC, X, Y) = COLORREF(clRed)
          then Inc(Result);
    finally
      ReleaseDC(FMemo.Handle, DC);
    end;
  end;

begin
  SetupMemo;
  FMemo.StyleElements:= [];
  FMemo.Color:= clWhite;
  FMemo.Font.Name  := 'Arial';
  FMemo.Font.Height:= -27;
  FMemo.Font.Style := [fsBold];
  FMemo.Text:= '';
  FMemo.EmptyHintColor:= clRed;
  Assert.AreEqual(0, redPixels, 'no hint set');
  FMemo.EmptyHint:= 'HHH';
  Assert.IsTrue(redPixels > 5, 'the hint');
  FMemo.Perform(WM_CHAR, Ord('a'), 0);
  Assert.AreEqual(0, redPixels, 'gone after the first letter');
end;


procedure TTesTLightMemo.TestDefaultSearchOptions;
var
  Memo: TLightMemo;
begin
  Memo:= TLightMemo.Create(nil);
  try
    Assert.IsTrue(soIgnoreCase in Memo.SearchOptions, 'soIgnoreCase should be default');
    Assert.IsTrue(soWrap in Memo.SearchOptions, 'soWrap should be default');
    Assert.IsFalse(soFromStart in Memo.SearchOptions, 'soFromStart should not be default');
  finally
    FreeAndNil(Memo);
  end;
end;

procedure TTesTLightMemo.TestDefaultTypeMode;
var
  Memo: TLightMemo;
begin
  Memo:= TLightMemo.Create(nil);
  try
    Assert.AreEqual(tmInsert, Memo.TypeMode, 'Default TypeMode should be tmInsert');
  finally
    FreeAndNil(Memo);
  end;
end;


{ AddString/AddInteger Tests }

procedure TTesTLightMemo.TestAddString;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.AddString('Hello');
  FMemo.AddString('World');
  Assert.AreEqual(2, FMemo.Lines.Count);
  Assert.AreEqual('Hello', FMemo.Lines[0]);
  Assert.AreEqual('World', FMemo.Lines[1]);
end;

procedure TTesTLightMemo.TestAddInteger;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.AddInteger(42);
  FMemo.AddInteger(-10);
  Assert.AreEqual(2, FMemo.Lines.Count);
  Assert.AreEqual('42', FMemo.Lines[0]);
  Assert.AreEqual('-10', FMemo.Lines[1]);
end;

procedure TTesTLightMemo.TestAddEntry;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.AddEntry('Count: ', 5);
  Assert.AreEqual(1, FMemo.Lines.Count);
  Assert.AreEqual('Count: 5', FMemo.Lines[0]);
end;


{ Line Operations Tests }

procedure TTesTLightMemo.TestSortLines;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('Zebra');
  FMemo.Lines.Add('Apple');
  FMemo.Lines.Add('Mango');
  FMemo.SortLines;
  Assert.AreEqual('Apple', FMemo.Lines[0]);
  Assert.AreEqual('Mango', FMemo.Lines[1]);
  Assert.AreEqual('Zebra', FMemo.Lines[2]);
end;

procedure TTesTLightMemo.TestSwapLines;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('First');
  FMemo.Lines.Add('Second');
  FMemo.Lines.Add('Third');
  FMemo.SwapLines(0, 2);
  Assert.AreEqual('Third', FMemo.Lines[0]);
  Assert.AreEqual('Second', FMemo.Lines[1]);
  Assert.AreEqual('First', FMemo.Lines[2]);
end;

procedure TTesTLightMemo.TestSwapLines_SameIndex;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('First');
  FMemo.Lines.Add('Second');
  FMemo.SwapLines(0, 0);  // Should do nothing
  Assert.AreEqual('First', FMemo.Lines[0]);
  Assert.AreEqual('Second', FMemo.Lines[1]);
end;

procedure TTesTLightMemo.TestSwapLines_OutOfBounds;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('First');
  FMemo.Lines.Add('Second');
  FMemo.SwapLines(-1, 0);  // Should do nothing - negative index
  FMemo.SwapLines(0, 100); // Should do nothing - index too large
  Assert.AreEqual('First', FMemo.Lines[0]);
  Assert.AreEqual('Second', FMemo.Lines[1]);
end;

procedure TTesTLightMemo.TestRemoveEmptyLines;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('First');
  FMemo.Lines.Add('');
  FMemo.Lines.Add('Second');
  FMemo.Lines.Add('');
  FMemo.Lines.Add('');
  FMemo.Lines.Add('Third');
  FMemo.RemoveEmptyLines;
  Assert.AreEqual(3, FMemo.Lines.Count);
  Assert.AreEqual('First', FMemo.Lines[0]);
  Assert.AreEqual('Second', FMemo.Lines[1]);
  Assert.AreEqual('Third', FMemo.Lines[2]);
end;

procedure TTesTLightMemo.TestRemoveEmptyLinesEx;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('First');
  FMemo.Lines.Add('   ');          // Whitespace only - should be removed after trim
  FMemo.Lines.Add('Second');
  FMemo.Lines.Add('');
  FMemo.RemoveEmptyLinesEx;
  Assert.AreEqual(2, FMemo.Lines.Count);
  Assert.AreEqual('First', FMemo.Lines[0]);
  Assert.AreEqual('Second', FMemo.Lines[1]);
end;

procedure TTesTLightMemo.TestRemoveDuplicates;
var
  Removed: Integer;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('Apple');
  FMemo.Lines.Add('Banana');
  FMemo.Lines.Add('apple');         // Duplicate (case-insensitive)
  FMemo.Lines.Add('Cherry');
  FMemo.Lines.Add('BANANA');        // Duplicate (case-insensitive)
  Removed:= FMemo.RemoveDuplicates;
  Assert.AreEqual(2, Removed);
  Assert.AreEqual(3, FMemo.Lines.Count);
end;

procedure TTesTLightMemo.TestRemoveDuplicates_NoDuplicates;
var
  Removed: Integer;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('Apple');
  FMemo.Lines.Add('Banana');
  FMemo.Lines.Add('Cherry');
  Removed:= FMemo.RemoveDuplicates;
  Assert.AreEqual(0, Removed);
  Assert.AreEqual(3, FMemo.Lines.Count);
end;

procedure TTesTLightMemo.TestRemoveLines_PartialMatch;
var
  Removed: Integer;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('Hello World');
  FMemo.Lines.Add('Goodbye World');
  FMemo.Lines.Add('Hello There');
  FMemo.Lines.Add('Something Else');
  Removed:= FMemo.RemoveLines('Hello', True);
  Assert.AreEqual(2, Removed);
  Assert.AreEqual(2, FMemo.Lines.Count);
  Assert.AreEqual('Goodbye World', FMemo.Lines[0]);
  Assert.AreEqual('Something Else', FMemo.Lines[1]);
end;

procedure TTesTLightMemo.TestRemoveLines_ExactMatch;
var
  Removed: Integer;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('Hello');
  FMemo.Lines.Add('Hello World');
  FMemo.Lines.Add('hello');           // Case-insensitive match
  FMemo.Lines.Add('Something Else');
  Removed:= FMemo.RemoveLines('Hello', False);
  Assert.AreEqual(2, Removed);
  Assert.AreEqual(2, FMemo.Lines.Count);
end;

procedure TTesTLightMemo.TestKeepLines;
var
  Removed: Integer;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('Apple Pie');
  FMemo.Lines.Add('Banana Split');
  FMemo.Lines.Add('Apple Crisp');
  FMemo.Lines.Add('Cherry Tart');
  Removed:= FMemo.KeepLines('Apple');
  Assert.AreEqual(2, Removed);
  Assert.AreEqual(2, FMemo.Lines.Count);
  Assert.AreEqual('Apple Pie', FMemo.Lines[0]);
  Assert.AreEqual('Apple Crisp', FMemo.Lines[1]);
end;

procedure TTesTLightMemo.TestKeepFirstLines;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('Line 1');
  FMemo.Lines.Add('Line 2');
  FMemo.Lines.Add('Line 3');
  FMemo.Lines.Add('Line 4');
  FMemo.Lines.Add('Line 5');
  FMemo.KeepFirstLines(3);
  Assert.AreEqual(3, FMemo.Lines.Count);
  Assert.AreEqual('Line 1', FMemo.Lines[0]);
  Assert.AreEqual('Line 2', FMemo.Lines[1]);
  Assert.AreEqual('Line 3', FMemo.Lines[2]);
end;

procedure TTesTLightMemo.TestKeepFirstLines_ZeroOrNegative;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('Line 1');
  FMemo.Lines.Add('Line 2');
  FMemo.KeepFirstLines(0);   // Should do nothing
  Assert.AreEqual(2, FMemo.Lines.Count);
  FMemo.KeepFirstLines(-5);  // Should do nothing
  Assert.AreEqual(2, FMemo.Lines.Count);
end;

procedure TTesTLightMemo.TestTrim;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('  Leading spaces');
  FMemo.Lines.Add('Trailing spaces  ');
  FMemo.Lines.Add('  Both sides  ');
  FMemo.Trim;
  Assert.AreEqual('Leading spaces', FMemo.Lines[0]);
  Assert.AreEqual('Trailing spaces', FMemo.Lines[1]);
  Assert.AreEqual('Both sides', FMemo.Lines[2]);
end;

procedure TTesTLightMemo.TestFindLine;
var
  Index: Integer;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('First');
  FMemo.Lines.Add('Second');
  FMemo.Lines.Add('Third');
  Index:= FMemo.FindLine('Second');
  Assert.AreEqual(1, Index);
  // Case-insensitive
  Index:= FMemo.FindLine('THIRD');
  Assert.AreEqual(2, Index);
end;

procedure TTesTLightMemo.TestFindLine_NotFound;
var
  Index: Integer;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('First');
  FMemo.Lines.Add('Second');
  Index:= FMemo.FindLine('NotHere');
  Assert.AreEqual(-1, Index);
end;


{ Count Tests }

procedure TTesTLightMemo.TestCountNonEmptyLines;
var
  Count: Integer;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('First');
  FMemo.Lines.Add('');
  FMemo.Lines.Add('Second');
  FMemo.Lines.Add('');
  FMemo.Lines.Add('Third');
  Count:= FMemo.CountNonEmptyLines;
  Assert.AreEqual(3, Count);
end;

procedure TTesTLightMemo.TestCountWords;
var
  Count: Integer;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('Hello World');
  FMemo.Lines.Add('This is a test');
  Count:= FMemo.CountWords;
  Assert.AreEqual(6, Count);
end;

procedure TTesTLightMemo.TestCountWords_Empty;
var
  Count: Integer;
begin
  SetupMemo;
  FMemo.Clear;
  Count:= FMemo.CountWords;
  Assert.AreEqual(0, Count);
end;


{ Selection Tests }

procedure TTesTLightMemo.TestSelectLine;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('First');
  FMemo.Lines.Add('Second');
  FMemo.Lines.Add('Third');
  FMemo.SelectLine(1);
  Assert.AreEqual('Second', FMemo.SelText);
end;

procedure TTesTLightMemo.TestSelectLine_OutOfBounds;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('First');
  FMemo.Lines.Add('Second');
  FMemo.SelectLine(-1);  // Should do nothing
  Assert.AreEqual(0, FMemo.SelLength);
  FMemo.SelectLine(100); // Should do nothing
  Assert.AreEqual(0, FMemo.SelLength);
end;

procedure TTesTLightMemo.TestSelectLine_ByText;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('Apple');
  FMemo.Lines.Add('Banana');
  FMemo.Lines.Add('Cherry');
  FMemo.SelectLine('Banana');
  Assert.AreEqual('Banana', FMemo.SelText);
end;

procedure TTesTLightMemo.TestRemoveSelection;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('Hello World');
  FMemo.SelStart:= 0;
  FMemo.SelLength:= 5;
  FMemo.RemoveSelection;
  Assert.AreEqual(0, FMemo.SelStart);
  Assert.AreEqual(0, FMemo.SelLength);
end;


{ Search Tests }

procedure TTesTLightMemo.TestSearch_Found;
var
  Found: Boolean;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('Hello World');
  FMemo.Lines.Add('Goodbye World');
  FMemo.SearchOptions:= [soFromStart];
  Found:= FMemo.Search('World');
  Assert.IsTrue(Found);
  Assert.AreEqual('World', FMemo.SelText);
end;

procedure TTesTLightMemo.TestSearch_NotFound;
var
  Found: Boolean;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('Hello World');
  FMemo.SearchOptions:= [soFromStart];
  Found:= FMemo.Search('NotHere');
  Assert.IsFalse(Found);
end;

procedure TTesTLightMemo.TestSearch_CaseInsensitive;
var
  Found: Boolean;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('Hello World');
  FMemo.SearchOptions:= [soIgnoreCase, soFromStart];
  Found:= FMemo.Search('WORLD');
  Assert.IsTrue(Found);
  Assert.AreEqual('World', FMemo.SelText);
end;

procedure TTesTLightMemo.TestSearch_Wrap;
var
  Found: Boolean;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('First Hello');
  FMemo.Lines.Add('Second Hello');
  FMemo.SearchOptions:= [soWrap];

  // Move cursor past first occurrence
  FMemo.SelStart:= 20;
  FMemo.SelLength:= 0;

  // Search should wrap to beginning
  Found:= FMemo.Search('First');
  Assert.IsTrue(Found);
end;


{ Scroll Tests }

procedure TTesTLightMemo.TestScrollAtEnd;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('Line 1');
  FMemo.Lines.Add('Line 2');
  FMemo.Lines.Add('Line 3');
  FMemo.ScrollAtEnd;
  Assert.AreEqual(Length(FMemo.Text), FMemo.SelStart);
end;

procedure TTesTLightMemo.TestScrollAtTop;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('Line 1');
  FMemo.Lines.Add('Line 2');
  FMemo.Lines.Add('Line 3');
  FMemo.SelStart:= 10;
  FMemo.ScrollAtTop;
  Assert.AreEqual(0, FMemo.SelStart);
end;


{ CenterInView Tests }

{ An out-of-bounds line number must leave the scroll position alone }
procedure TTesTLightMemo.TestCenterInView_OutOfBounds;
CONST
  LineCount = 200;
var
  i, FirstVisible: Integer;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.BeginUpdate;
  try
    for i:= 0 to LineCount - 1 do
      FMemo.Lines.Add('Line ' + IntToStr(i));
  finally
    FMemo.Lines.EndUpdate;
  end;

  FMemo.CenterInView(LineCount DIV 2);
  FirstVisible:= Integer(FMemo.Perform(EM_GETFIRSTVISIBLELINE, 0, 0));
  Assert.IsTrue(FirstVisible > 0, 'Precondition: CenterInView(100) must scroll away from the top');

  FMemo.CenterInView(-1);
  Assert.AreEqual(FirstVisible, Integer(FMemo.Perform(EM_GETFIRSTVISIBLELINE, 0, 0)), 'CenterInView(-1) must not scroll');

  FMemo.CenterInView(LineCount);
  Assert.AreEqual(FirstVisible, Integer(FMemo.Perform(EM_GETFIRSTVISIBLELINE, 0, 0)), 'CenterInView(Lines.Count) must not scroll');
end;


{ CurrentLine Tests }

procedure TTesTLightMemo.TestCurrentLine;
begin
  SetupMemo;
  FMemo.Clear;
  FMemo.Lines.Add('Line 1');
  FMemo.Lines.Add('Line 2');
  FMemo.Lines.Add('Line 3');
  FMemo.SelStart:= 0;
  Assert.AreEqual(0, FMemo.CurrentLine);
end;


{ Randomize Tests }

procedure TTesTLightMemo.TestRandomize;
var
  OriginalLines: TStringList;
  i: Integer;
  Changed: Boolean;
begin
  SetupMemo;
  FMemo.Clear;
  for i:= 1 to 20 do
    FMemo.Lines.Add('Line ' + IntToStr(i));

  OriginalLines:= TStringList.Create;
  try
    OriginalLines.Assign(FMemo.Lines);

    // Randomize multiple times to ensure at least one change
    System.Randomize;
    FMemo.Randomize;

    // Check that at least one line has moved (very unlikely all stay in place)
    Changed:= False;
    for i:= 0 to FMemo.Lines.Count - 1 do
      if FMemo.Lines[i] <> OriginalLines[i] then
      begin
        Changed:= True;
        Break;
      end;

    // With 20 lines, probability of no change is extremely low
    Assert.IsTrue(Changed or (FMemo.Lines.Count <= 1), 'Randomize should shuffle lines');
    Assert.AreEqual(20, FMemo.Lines.Count, 'Line count should remain the same');
  finally
    FreeAndNil(OriginalLines);
  end;
end;


{ TTestLightMemoHidden }

procedure TTestLightMemoHidden.Setup;
begin
  FForm:= TForm.Create(nil);
  FForm.Width:= 400;
  FForm.Height:= 300;

  FMemo:= TLightMemo.Create(FForm);
  FMemo.Parent:= FForm;
  FMemo.SetBounds(0, 0, 100, 200);
  FMemo.HandleNeeded;
end;


procedure TTestLightMemoHidden.TearDown;
begin
  FreeAndNil(FMemo);
  FreeAndNil(FForm);
end;


procedure TTestLightMemoHidden.setWrappedText(CONST aText: string);
begin
  FMemo.WordWrap:= TRUE;
  FMemo.Text:= aText;
  Assert.IsTrue(FMemo.Perform(EM_GETLINECOUNT, 0, 0) > 4, 'Test prerequisite: the long line must be wrapped');
end;


{ Keys }

procedure TTestLightMemoHidden.TestCtrlA_SelectsAll;
var
  Key: Word;
begin
  FMemo.Text:= 'one two';
  FMemo.SelStart:= 3;
  Key:= Ord('A');
  TLightMemoAccess(FMemo).KeyDown(Key, [ssCtrl]);
  Assert.AreEqual(7, FMemo.SelLength, 'Ctrl+A selects the whole text');
end;


{ Windows reports AltGr as Ctrl+Alt. On a Polish keyboard AltGr+A types a letter, and the letter would replace the selected text.
  Shift holds no ssAlt then: the VCL reads it from bit 29 of the message, which is always 0 in WM_KEYDOWN. So the test presses Alt in the key table of this thread. }
procedure TTestLightMemoHidden.TestAltGrA_SelectsNothing;
var
  Key: Word;
  OldKeys, Keys: TKeyboardState;
begin
  FMemo.Text:= 'one two';
  FMemo.SelStart:= 3;
  Key:= Ord('A');

  Assert.IsTrue(GetKeyboardState(OldKeys), 'Test prerequisite: read the key table');
  Keys:= OldKeys;
  Keys[VK_MENU]:= $80;
  Assert.IsTrue(SetKeyboardState(Keys), 'Test prerequisite: press Alt');
  try
    TLightMemoAccess(FMemo).KeyDown(Key, [ssCtrl]);
  finally
    SetKeyboardState(OldKeys);
  end;

  Assert.AreEqual(0, FMemo.SelLength, 'AltGr+A must not select the text');
  Assert.AreEqual(3, FMemo.SelStart, 'AltGr+A must not move the caret');
end;


procedure TTestLightMemoHidden.TestOverwrite_ReplacesNextChar;
begin
  FMemo.Text:= 'abcd';
  FMemo.TypeMode:= tmOverwrite;
  FMemo.SelStart:= 1;
  FMemo.Perform(WM_CHAR, Ord('X'), 0);
  Assert.AreEqual('aXcd', string(FMemo.Text));
end;


procedure TTestLightMemoHidden.TestOverwrite_BackspaceDeletesPreviousChar;
begin
  FMemo.Text:= 'abcd';
  FMemo.TypeMode:= tmOverwrite;
  FMemo.SelStart:= 2;
  FMemo.Perform(WM_CHAR, 8, 0);
  Assert.AreEqual('acd', string(FMemo.Text), 'Backspace deletes the character before the caret, also in overwrite mode');
end;


procedure TTestLightMemoHidden.TestOverwrite_EndOfLineKeepsLineBreak;
begin
  FMemo.Text:= 'ab'#13#10'cd';
  FMemo.TypeMode:= tmOverwrite;
  FMemo.SelStart:= 2;
  FMemo.Perform(WM_CHAR, Ord('X'), 0);
  Assert.AreEqual('abX'#13#10'cd', string(FMemo.Text), 'Typing at the end of a line must not join it with the next line');
end;


{ Move lines }

procedure TTestLightMemoHidden.TestLineUp_FollowsTheLine;
begin
  FMemo.Text:= 'a'#13#10'b'#13#10'c'#13#10'd';
  FMemo.SelStart:= 9;      { On 'd' }
  FMemo.LineUp;
  Assert.AreEqual('a'#13#10'b'#13#10'd'#13#10'c', string(FMemo.Text));
  FMemo.LineUp;
  Assert.AreEqual('a'#13#10'd'#13#10'b'#13#10'c', string(FMemo.Text), 'The second LineUp must move the same line');
end;


procedure TTestLightMemoHidden.TestLineDown_FollowsTheLine;
begin
  FMemo.Text:= 'a'#13#10'b'#13#10'c'#13#10'd';
  FMemo.SelStart:= 0;      { On 'a' }
  FMemo.LineDown;
  Assert.AreEqual('b'#13#10'a'#13#10'c'#13#10'd', string(FMemo.Text));
  FMemo.LineDown;
  Assert.AreEqual('b'#13#10'c'#13#10'a'#13#10'd', string(FMemo.Text), 'The second LineDown must move the same line');
end;


procedure TTestLightMemoHidden.TestLineUpDown_AtTheEnds;
const
  Lines = 'a'#13#10'b'#13#10;
begin
  FMemo.Text:= Lines;
  FMemo.SelStart:= 0;
  FMemo.LineUp;
  Assert.AreEqual(Lines, string(FMemo.Text), 'The first line cannot go up');

  FMemo.SelStart:= 3;      { On 'b'. The empty row below it is not a line }
  FMemo.LineDown;
  Assert.AreEqual(Lines, string(FMemo.Text), 'The last line cannot go down');

  FMemo.SelStart:= 6;      { After the last line break }
  FMemo.LineUp;
  Assert.AreEqual(Lines, string(FMemo.Text), 'There is no line to move after the last line break');
end;


procedure TTestLightMemoHidden.TestLineUpDown_WrappedLineStaysWhole;
begin
  setWrappedText('abc'#13#10 + LongLine + #13#10'def');
  FMemo.SelStart:= 5 + 40;      { In the middle of the long line, not on its first row }
  Assert.IsTrue(FMemo.CurrentLine > 1, 'Test prerequisite: the caret is not on the first row of the long line');

  FMemo.LineUp;
  Assert.AreEqual(LongLine + #13#10'abc'#13#10'def', string(FMemo.Text));
  FMemo.LineDown;
  Assert.AreEqual('abc'#13#10 + LongLine + #13#10'def', string(FMemo.Text));
  FMemo.LineDown;
  Assert.AreEqual('abc'#13#10'def'#13#10 + LongLine, string(FMemo.Text));
end;


procedure TTestLightMemoHidden.TestRandomize_WrappedLineStaysWhole;
var
  s: string;
begin
  setWrappedText(LongLine + #13#10'abc');
  FMemo.Randomize;
  s:= FMemo.Text;
  Assert.IsTrue((s = LongLine + #13#10'abc'#13#10) or (s = 'abc'#13#10 + LongLine + #13#10), 'Only the order of the two lines may change: ' + s);
end;


procedure TTestLightMemoHidden.TestKeepFirstLines_WrappedLineStaysWhole;
begin
  setWrappedText(LongLine + #13#10'abc'#13#10'def');
  FMemo.KeepFirstLines(2);
  Assert.AreEqual(LongLine + #13#10'abc', string(FMemo.Text));
end;


{ As after SortLines and Trim: the text ends with a line break }
procedure TTestLightMemoHidden.TestRemoveLines_LastLineLeavesLineBreak;
begin
  FMemo.Text:= 'abc'#13#10'bad';
  Assert.AreEqual(1, FMemo.RemoveLines('bad', TRUE));
  Assert.AreEqual('abc'#13#10, string(FMemo.Text), 'The last line was removed');

  FMemo.Text:= 'bad'#13#10'abc';
  Assert.AreEqual(1, FMemo.RemoveLines('bad', TRUE));
  Assert.AreEqual('abc'#13#10, string(FMemo.Text), 'The first line was removed');

  FMemo.Text:= 'abc';
  Assert.AreEqual(0, FMemo.RemoveLines('bad', TRUE));
  Assert.AreEqual('abc', string(FMemo.Text), 'Nothing was removed, so the text stays as it was');
end;


{ Wrapped lines }

procedure TTestLightMemoHidden.TestSortLines_WrappedLineStaysWhole;
begin
  setWrappedText(LongLine + #13#10'abc');
  FMemo.SortLines;
  Assert.AreEqual('abc'#13#10 + LongLine + #13#10, string(FMemo.Text));
end;


procedure TTestLightMemoHidden.TestTrim_WrappedLineStaysWhole;
begin
  setWrappedText('  ' + LongLine + '  '#13#10' abc ');
  FMemo.Trim;
  Assert.AreEqual(LongLine + #13#10'abc'#13#10, string(FMemo.Text));
end;


procedure TTestLightMemoHidden.TestRemoveDuplicates_WrappedLineStaysWhole;
begin
  setWrappedText(LongLine + #13#10'abc'#13#10'ABC');
  Assert.AreEqual(1, FMemo.RemoveDuplicates);
  Assert.AreEqual(LongLine + #13#10'abc'#13#10, string(FMemo.Text));
end;


procedure TTestLightMemoHidden.TestRemoveLines_WrappedLineIsRemovedWhole;
begin
  setWrappedText('abc'#13#10 + LongLine + #13#10'def');
  Assert.AreEqual(1, FMemo.RemoveLines('needle', TRUE), 'One line holds the word');
  Assert.AreEqual('abc'#13#10'def'#13#10, string(FMemo.Text), 'The whole line must go, not only its first row');

  setWrappedText('abc'#13#10 + LongLine + #13#10'def');
  Assert.AreEqual(1, FMemo.RemoveLines(LongLine, FALSE), 'The exact match must see the whole line');
  Assert.AreEqual('abc'#13#10'def'#13#10, string(FMemo.Text));
end;


procedure TTestLightMemoHidden.TestRemoveLines_AllLines;
begin
  FMemo.Text:= 'abc'#13#10'abcd';
  Assert.AreEqual(2, FMemo.RemoveLines('abc', TRUE));
  Assert.AreEqual('', string(FMemo.Text));
end;


procedure TTestLightMemoHidden.TestKeepLines_WrappedLineStaysWhole;
begin
  setWrappedText('abc'#13#10 + LongLine + #13#10'def');
  Assert.AreEqual(2, FMemo.KeepLines('needle'));
  Assert.AreEqual(LongLine + #13#10, string(FMemo.Text), 'The whole line must stay, not only its first row');
end;


procedure TTestLightMemoHidden.TestCountNonEmptyLines_WrappedLineCountsOnce;
begin
  setWrappedText('abc'#13#10#13#10 + LongLine);
  Assert.AreEqual(2, FMemo.CountNonEmptyLines);
end;



{ TTestLightMemoEmptyHint }

procedure TMemoProbe.Invalidate;
begin
  inherited;
  if Repaints <> NIL
  then Inc(Repaints^);
end;


procedure TTestLightMemoEmptyHint.Setup;
var Probe: TMemoProbe;
begin
  FForm:= TForm.CreateNew(nil);
  Probe:= TMemoProbe.Create(FForm);
  Probe.Repaints:= @FRepaints;
  FMemo:= Probe;
  FMemo.Parent:= FForm;
  FMemo.BorderStyle:= bsNone;
  FMemo.StyleElements:= [];
  FMemo.Color:= clWhite;
  FMemo.Font.Name := 'Arial';
  FMemo.Font.Height:= -27;             { Pixels: a size in points grows with the scale of the screen }
  FMemo.Font.Style:= [fsBold];
  FMemo.Font.Color:= clBlue;
  FMemo.SetBounds(0, 0, 200, 100);
  FMemo.HandleNeeded;
  FRepaints:= 0;
end;


procedure TTestLightMemoEmptyHint.TearDown;
begin
  FreeAndNil(FForm);
end;


function TTestLightMemoEmptyHint.firstColumn(Color: TColor): Integer;
var
  Bmp: Vcl.Graphics.TBitmap;
  X, Y: Integer;
begin
  Bmp:= Vcl.Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat:= pf24bit;
    Bmp.SetSize(FMemo.Width, FMemo.Height);
    FMemo.PaintTo(Bmp.Canvas, 0, 0);
    for X:= 0 to Bmp.Width - 1 do
      for Y:= 0 to Bmp.Height - 1 do
        if Bmp.Canvas.Pixels[X, Y] = Color then EXIT(X);
    Result:= -1;
  finally
    FreeAndNil(Bmp);
  end;
end;


procedure TTestLightMemoEmptyHint.TestEmptyHint_OnlyWhileEmpty;
begin
  FMemo.EmptyHintColor:= clRed;
  Assert.AreEqual(-1, firstColumn(clRed), 'no hint set');
  FMemo.EmptyHint:= 'HHH';
  Assert.IsTrue(firstColumn(clRed) >= 0, 'the hint, in its colour');
  FMemo.Text:= 'x';
  Assert.AreEqual(-1, firstColumn(clRed), 'the memo holds a text');
  FMemo.Text:= '';
  Assert.IsTrue(firstColumn(clRed) >= 0, 'empty again');
end;


{ EM_POSFROMCHAR tells where Windows puts the first character: a hidden memo does not paint its text.
  The stem of the H begins 1 to 4 pixels right of that place at this font size. }
procedure TTestLightMemoEmptyHint.TestEmptyHint_StandsWhereTheTextStands;

  procedure check(CONST Name: string; OUT TextX: Integer);
  var HintX: Integer;
  begin
    FMemo.Text:= '';
    HintX:= firstColumn(clRed);
    FMemo.Text:= 'HHH';
    TextX:= SmallInt(LoWord(FMemo.Perform(EM_POSFROMCHAR, 0, 0)));
    Assert.IsTrue((HintX > TextX) AND (HintX <= TextX + 4), Name + ': hint at ' + IntToStr(HintX) + ', text at ' + IntToStr(TextX));
  end;

var X, WithMargin: Integer;
begin
  FMemo.EmptyHintColor:= clRed;
  FMemo.EmptyHint:= 'HHH';
  check('no margin', X);
  FMemo.SetMargins(60, 0, 0);
  check('margin', WithMargin);
  Assert.IsTrue(WithMargin >= X + 50, 'the margin moved the text: ' + IntToStr(WithMargin));
end;


{ The first character and the last deletion change the picture; the characters between them do not }
procedure TTestLightMemoEmptyHint.TestEmptyHint_TypingRepaints;
begin
  FMemo.EmptyHint:= 'HHH';
  firstColumn(clRed);
  FRepaints:= 0;
  FMemo.Perform(WM_CHAR, Ord('a'), 0);
  Assert.AreEqual('a', FMemo.Text);
  Assert.IsTrue(FRepaints > 0, 'the first character');

  firstColumn(clRed);
  FRepaints:= 0;
  FMemo.Perform(WM_CHAR, Ord('b'), 0);
  Assert.AreEqual(0, FRepaints, 'the second character');

  FMemo.Perform(WM_CHAR, 8, 0);
  Assert.AreEqual(0, FRepaints, 'one character is left');
  FMemo.Perform(WM_CHAR, 8, 0);
  Assert.AreEqual('', FMemo.Text);
  Assert.IsTrue(FRepaints > 0, 'the last character is gone');
end;


procedure TTestLightMemoEmptyHint.TestEmptyHint_NewValueRepaints;
begin
  FMemo.EmptyHint:= 'HHH';
  Assert.IsTrue(FRepaints > 0, 'a new hint');
  FRepaints:= 0;
  FMemo.EmptyHint:= 'HHH';
  Assert.AreEqual(0, FRepaints, 'the same hint');
  FMemo.EmptyHintColor:= clRed;
  Assert.IsTrue(FRepaints > 0, 'a new colour');
end;


procedure TTestLightMemoEmptyHint.TestEmptyHint_FocusRepaints;
begin
  FMemo.Perform(WM_SETFOCUS, 0, 0);
  FRepaints:= 0;
  FMemo.Perform(WM_SETFOCUS, 0, 0);
  Assert.AreEqual(0, FRepaints, 'no hint, no repaint');
  FMemo.EmptyHint:= 'HHH';
  FRepaints:= 0;
  FMemo.Perform(WM_SETFOCUS, 0, 0);
  Assert.IsTrue(FRepaints > 0, 'with a hint');
end;


{ Old forms stay as they are: a memo that does not use the hint writes neither property into its DFM }
procedure TTestLightMemoEmptyHint.TestEmptyHint_DefaultsAreNotStored;

  function dfmText: string;
  var
    Binary: TMemoryStream;
    Text: TStringStream;
  begin
    Binary:= TMemoryStream.Create;
    Text:= TStringStream.Create;
    try
      Binary.WriteComponent(FMemo);
      Binary.Position:= 0;
      ObjectBinaryToText(Binary, Text);
      Result:= Text.DataString;
    finally
      FreeAndNil(Text);
      FreeAndNil(Binary);
    end;
  end;

begin
  Assert.IsFalse(dfmText.Contains('EmptyHint'), 'the DFM of a memo without a hint');
  Assert.AreEqual('', FMemo.EmptyHint);
  Assert.IsTrue(IsPublishedProp(FMemo, 'EmptyHint'));
  Assert.AreEqual(Integer(clGrayText), GetPropInfo(FMemo, 'EmptyHintColor').Default, 'the default in the class');
  Assert.AreEqual(Integer(clGrayText), Integer(FMemo.EmptyHintColor), 'the value after Create');

  FMemo.EmptyHint:= 'HHH';
  FMemo.EmptyHintColor:= clRed;
  Assert.IsTrue(dfmText.Contains('EmptyHint = ''HHH'''), 'a hint is written');
  Assert.IsTrue(dfmText.Contains('EmptyHintColor = clRed'), 'a colour is written');
end;


initialization
  if OnHiddenDesktop
  then TDUnitX.RegisterTestFixture(TTesTLightMemo);   { Shows a window }
  TDUnitX.RegisterTestFixture(TTestLightMemoHidden);
  TDUnitX.RegisterTestFixture(TTestLightMemoEmptyHint);

end.
