unit Test.LightCore.WrapString;

{=============================================================================================================
   Unit tests for LightCore.WrapString
   Tests string wrapping and truncation utilities

   Requires: TESTINSIGHT compiler directive for TestInsight integration
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils;

type
  [TestFixture]
  TTestWrapString = class
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { WrapStringForced Tests }
    [Test]
    procedure TestWrapStringForced_Basic;

    [Test]
    procedure TestWrapStringForced_ShortString;

    [Test]
    procedure TestWrapStringForced_ExactLength;

    [Test]
    procedure TestWrapStringForced_Empty;

    [Test]
    procedure TestWrapStringForced_SingleChar;

    [Test]
    procedure TestWrapStringForced_MultipleWraps;

    { WrapStringForcedA Tests }
    [Test]
    procedure TestWrapStringForcedA_Basic;

    { TruncateToWord Tests }
    [Test]
    procedure TestTruncateToWord_Basic;

    [Test]
    procedure TestTruncateToWord_ExactBoundary;

    [Test]
    procedure TestTruncateToWord_NoSpaces;

    [Test]
    procedure TestTruncateToWord_Empty;

    [Test]
    procedure TestTruncateToWord_ShortString;

    [Test]
    procedure TestTruncateToWord_KeepsEveryWordThatFits;

    [Test]
    procedure TestTruncateToWord_OtherSeparators;

    { ShortenString Tests }
    [Test]
    procedure TestShortenString_CutsTheMiddle;

    [Test]
    procedure TestShortenString_FitsAlready_Unchanged;

    [Test]
    procedure TestShortenString_MaxLengthBelow4_KeepsTheStart;

    { CollapseAndTruncate Tests }
    [Test]
    procedure TestCollapseAndTruncate_CollapsesWhiteSpace;

    [Test]
    procedure TestCollapseAndTruncate_CutsAtTheEnd;

    [Test]
    procedure TestCollapseAndTruncate_NeverSplitsASurrogatePair;

    { UnWrapString Tests }
    [Test]
    procedure TestUnWrapString_Basic;

    [Test]
    procedure TestUnWrapString_WithTabs;

    [Test]
    procedure TestUnWrapString_Empty;

    { UnwrapText Tests }
    [Test]
    procedure TestUnwrapText_Basic;

    [Test]
    procedure TestUnwrapText_WithSeparators;

    [Test]
    procedure TestUnwrapText_RemoveExtraEnters;

    [Test]
    procedure TestUnwrapText_AddExtraSpace;

    [Test]
    procedure TestUnwrapText_OnlyParagraphBreaks;

    [Test]
    procedure TestUnwrapText_OnlySeparators;

    [Test]
    procedure TestUnwrapText_ShortString;

    [Test]
    procedure TestUnwrapText_BreakAtSecondChar;

    [Test]
    procedure TestUnwrapText_BreakAtFirstChar;

    [Test]
    procedure TestUnwrapText_ShrinksBelowThreeChars;
  end;

implementation

uses
  LightCore,
  LightCore.WrapString;


procedure TTestWrapString.Setup;
begin
  { No setup needed }
end;


procedure TTestWrapString.TearDown;
begin
  { No teardown needed }
end;


{ WrapStringForced Tests }

procedure TTestWrapString.TestWrapStringForced_Basic;
var
  Input, Output: string;
begin
  Input:= 'ABCDEFGHIJ';
  Output:= WrapStringForced(Input, 5);
  { Should wrap at position 5 }
  Assert.IsTrue(Pos(CRLF, Output) > 0, 'Should contain line break');
  Assert.AreEqual(5, Pos(CRLF, Output) - 1, 'First line should be 5 chars');
end;


procedure TTestWrapString.TestWrapStringForced_ShortString;
var
  Input, Output: string;
begin
  Input:= 'ABC';
  Output:= WrapStringForced(Input, 10);
  Assert.AreEqual('ABC', Output, 'Short string should not be wrapped');
end;


procedure TTestWrapString.TestWrapStringForced_ExactLength;
var
  Input, Output: string;
begin
  Input:= 'ABCDE';
  Output:= WrapStringForced(Input, 5);
  { Exactly 5 chars - should have line break at end }
  Assert.AreEqual('ABCDE' + CRLF, Output);
end;


procedure TTestWrapString.TestWrapStringForced_Empty;
var
  Output: string;
begin
  Output:= WrapStringForced('', 10);
  Assert.AreEqual('', Output);
end;


procedure TTestWrapString.TestWrapStringForced_SingleChar;
var
  Output: string;
begin
  Output:= WrapStringForced('X', 10);
  Assert.AreEqual('X', Output);
end;


procedure TTestWrapString.TestWrapStringForced_MultipleWraps;
var
  Input, Output: string;
  Lines: Integer;
begin
  Input:= 'ABCDEFGHIJKLMNOPQRSTUVWXYZ';  { 26 chars }
  Output:= WrapStringForced(Input, 10);
  { 26 chars / 10 = 2 full lines + 6 remainder }
  Lines:= 1;
  for var i:= 1 to Length(Output) do
    if Output[i] = #10
    then Inc(Lines);
  Assert.AreEqual(3, Lines, 'Should have 3 lines (2 breaks + final segment)');
end;


{ WrapStringForcedA Tests }

procedure TTestWrapString.TestWrapStringForcedA_Basic;
var
  Input, Output: AnsiString;
begin
  Input:= 'ABCDEFGHIJ';
  Output:= WrapStringForcedA(Input, 5);
  { A CRLF after every 5th character, the last one included (as TestWrapStringForced_ExactLength shows) }
  Assert.AreEqual(AnsiString('ABCDE'#13#10'FGHIJ'#13#10), Output, 'The break must come after every 5 characters');
end;


{ TruncateToWord Tests }

procedure TTestWrapString.TestTruncateToWord_Basic;
var
  Input, Output: string;
begin
  Input:= 'Hello World Test';
  Output:= TruncateToWord(Input, 13);
  { The cut falls inside 'Test', so the result ends after the last whole word. The RTL WrapText keeps the space at the end
    of the line it breaks (c:\Delphi\Delphi 13\source\rtl\sys\System.SysUtils.pas:26939). A hard cut would give 'Hello World T'. }
  Assert.AreEqual('Hello World ', Output, 'Truncation must stop at a word boundary');
end;


procedure TTestWrapString.TestTruncateToWord_ExactBoundary;
var
  Input, Output: string;
begin
  Input:= 'Hello World';
  Output:= TruncateToWord(Input, 100);
  Assert.AreEqual('Hello World', Output, 'Should return full string when under limit');

  { MaxChars = Length: the whole text fits }
  Assert.AreEqual('Hello World', TruncateToWord(Input, 11), 'A text exactly MaxChars long must stay whole');

  { MaxChars = Length - 1: the last word no longer fits and is dropped whole (a hard cut would give 'Hello Worl') }
  Assert.AreEqual('Hello ', TruncateToWord(Input, 10), 'One character too long must drop the last word');
end;


procedure TTestWrapString.TestTruncateToWord_NoSpaces;
var
  Input, Output: string;
begin
  Input:= 'ABCDEFGHIJKLMNOP';
  Output:= TruncateToWord(Input, 10);
  Assert.AreEqual('ABCDEFGHIJ', Output, 'Should hard truncate the first 10 characters when no word boundary');
end;


procedure TTestWrapString.TestTruncateToWord_Empty;
var
  Output: string;
begin
  Output:= TruncateToWord('', 10);
  Assert.AreEqual('', Output);
end;


procedure TTestWrapString.TestTruncateToWord_ShortString;
var
  Output: string;
begin
  Output:= TruncateToWord('Hi', 100);
  Assert.AreEqual('Hi', Output);
end;


procedure TTestWrapString.TestTruncateToWord_KeepsEveryWordThatFits;
begin
  { 'Hello World' is exactly 11 characters and a space follows it, so both words fit.
    The RTL WrapText breaks a line that reaches MaxCol at the space before it, so a WrapText-based body returned 'Hello '. }
  Assert.AreEqual('Hello World', TruncateToWord('Hello World Test', 11), 'A word that ends exactly at MaxChars must be kept');

  { One character more: the separator after 'World' fits too and stays }
  Assert.AreEqual('Hello World ', TruncateToWord('Hello World Test', 12));

  { Zero or negative MaxChars: nothing fits }
  Assert.AreEqual('', TruncateToWord('Hello World', 0));
  Assert.AreEqual('', TruncateToWord('Hello World', -5));
end;


procedure TTestWrapString.TestTruncateToWord_OtherSeparators;
begin
  { A tab after the cut ends the word, like a space }
  Assert.AreEqual('Hello', TruncateToWord('Hello'#9'World', 5));

  { A hyphen is a break point; it stays with the first part }
  Assert.AreEqual('well-', TruncateToWord('well-known fact', 7));

  { A line break inside the kept text is not removed }
  Assert.AreEqual('Hello'#13#10'World', TruncateToWord('Hello'#13#10'World', 100));
  Assert.AreEqual('Hello'#13#10, TruncateToWord('Hello'#13#10'World', 9));

  { A cut between the CR and the LF of one line break must not keep a lone CR }
  Assert.AreEqual('Hello', TruncateToWord('Hello'#13#10'World', 6));
end;


{ UnWrapString Tests }

procedure TTestWrapString.TestUnWrapString_Basic;
var
  Input, Output: string;
begin
  Input:= 'Line1' + CRLF + 'Line2' + CRLF + 'Line3';
  Output:= UnWrapString(Input);
  Assert.AreEqual('Line1Line2Line3', Output);
end;


procedure TTestWrapString.TestUnWrapString_WithTabs;
var
  Input, Output: string;
begin
  Input:= 'A' + Tab + 'B' + Tab + 'C';
  Output:= UnWrapString(Input);
  Assert.AreEqual('A B C', Output);
end;


procedure TTestWrapString.TestUnWrapString_Empty;
var
  Output: string;
begin
  Output:= UnWrapString('');
  Assert.AreEqual('', Output);
end;


{ UnwrapText Tests }

procedure TTestWrapString.TestUnwrapText_Basic;
var
  Input, Output: string;
begin
  Input:= 'Line1' + CRLF + 'Line2';
  Output:= UnwrapText(Input, '.', False, False);
  { Without separators at line end, lines should be joined, every character kept (the last one included) }
  Assert.AreEqual('Line1Line2', Output, 'Lines should be joined');
end;


procedure TTestWrapString.TestUnwrapText_WithSeparators;
var
  Input, Output: string;
begin
  Input:= 'Sentence.' + CRLF + 'Next';
  Output:= UnwrapText(Input, '.', False, False);
  { Period before line break should preserve the break }
  Assert.IsTrue(Pos(CRLF, Output) > 0, 'Line break after period should be kept');
end;


procedure TTestWrapString.TestUnwrapText_RemoveExtraEnters;
var
  Input, Output: string;
begin
  Input:= 'Line1' + CRLF + CRLF + CRLF + CRLF + 'Line2';
  { '#enter' makes a line break a separator, so a break that follows another break is kept.
    Without RemoveExtraEnters the result would be 'Line1' + 3 x CRLF + 'Line2'. The 4 breaks
    collapse to 2, the first is joined (it follows '1'), the second is kept. }
  Output:= UnwrapText(Input, '#enter', True, False);
  Assert.AreEqual('Line1' + CRLF + 'Line2', Output, 'RemoveExtraEnters must collapse the empty lines');
end;


procedure TTestWrapString.TestUnwrapText_OnlyParagraphBreaks;
begin
  { With '#enter' a line break is a separator, so each break that follows a break is kept }
  Assert.AreEqual(CRLF + CRLF + CRLF, UnwrapText(CRLF + CRLF + CRLF, '#enter', False, False), 'Breaks only, #enter is a separator: unchanged');
  Assert.AreEqual(CRLF + CRLF,        UnwrapText(CRLF + CRLF + CRLF, '#enter', True,  False), 'RemoveExtraEnters: 3 breaks become 2');
  { No separator: the breaks after the first one are joined away }
  Assert.AreEqual(CRLF,               UnwrapText(CRLF + CRLF + CRLF, '',       False, False), 'Breaks only, no separator');
end;


procedure TTestWrapString.TestUnwrapText_OnlySeparators;
begin
  Assert.AreEqual('...',  UnwrapText('...',  '.', False, False), 'Separators only, no line break: unchanged');
  Assert.AreEqual('.' + CRLF + '.' + CRLF + '.', UnwrapText('.' + CRLF + '.' + CRLF + '.', '.', False, False), 'Every break follows a separator: all kept');
  Assert.AreEqual('..' + CRLF + '..', UnwrapText('..' + CRLF + '..', '.', False, True), 'A kept break gets no extra space');
end;


procedure TTestWrapString.TestUnwrapText_AddExtraSpace;
var
  Input, Output: string;
begin
  Input:= 'Word1' + CRLF + 'Word2';
  Output:= UnwrapText(Input, '', False, True);
  Assert.IsTrue(Pos(' ', Output) > 0, 'Should add space when joining lines');
end;


procedure TTestWrapString.TestUnwrapText_ShortString;
var
  Output: string;
begin
  Output:= UnwrapText('AB', '.', False, False);
  Assert.AreEqual('AB', Output);

  Output:= UnwrapText('A', '.', False, False);
  Assert.AreEqual('A', Output);

  Output:= UnwrapText('', '.', False, False);
  Assert.AreEqual('', Output);
end;


{ A line of one character is unwrapped like any other line }
procedure TTestWrapString.TestUnwrapText_BreakAtSecondChar;
begin
  Assert.AreEqual('ab',          UnwrapText('a' + CRLF + 'b', '',  False, False), 'Break at character 2: joined');
  Assert.AreEqual('a b',         UnwrapText('a' + CRLF + 'b', '',  False, True),  'Break at character 2: joined with a space');
  Assert.AreEqual('.' + CRLF + 'b', UnwrapText('.' + CRLF + 'b', '.', False, False), 'Break at character 2 after a separator: kept');
  Assert.AreEqual('a',           UnwrapText('a' + CRLF,       '',  False, False), 'Break at character 2, end of text: removed');
end;


{ A break at the start of the text has no line before it to join, so it stays whole }
procedure TTestWrapString.TestUnwrapText_BreakAtFirstChar;
begin
  Assert.AreEqual(CRLF + 'ab',   UnwrapText(CRLF + 'ab',              '', False, False), 'Leading break: kept');
  Assert.AreEqual(CRLF + 'ab',   UnwrapText(CRLF + 'ab',              '', False, True),  'Leading break: kept, no space before the text');
  Assert.AreEqual(CRLF + 'ab',   UnwrapText(CRLF + 'a' + CRLF + 'b',  '', False, False), 'Leading break kept, the next one joined');
  Assert.AreEqual(CRLF + 'a',    UnwrapText(CRLF + CRLF + 'a',        '', False, False), 'Second break follows a break, no separator: joined');
end;


{ The text can get shorter than 3 characters after the first length check: 4 spaces become 1 }
procedure TTestWrapString.TestUnwrapText_ShrinksBelowThreeChars;
begin
  Assert.AreEqual(' ',  UnwrapText('    ',  '', False, False), '4 spaces collapse to 1');
  Assert.AreEqual('a ', UnwrapText('a    ', '', False, False), 'Letter + 4 spaces collapse to 2 characters');
  Assert.AreEqual(CRLF + CRLF, UnwrapText(CRLF + CRLF + CRLF, '#enter', True, False), '3 breaks collapse to 2, both kept');
end;


{ ShortenString Tests }

procedure TTestWrapString.TestShortenString_CutsTheMiddle;
begin
  { MaxLength 10: 3 characters from the start, '..', 4 from the end }
  Assert.AreEqual('123..WXYZ', ShortenString('1234567890ABCDEFGHIJKLMNOPQRSTUVWXYZ', 10));
  { MaxLength 24: 10 characters from the start, '..', 11 from the end }
  Assert.AreEqual('\\server\s.. sunset.jpg', ShortenString('\\server\share\a very long folder name\picture of the sunset.jpg', 24));
  { MaxLength 4: no character from the start, '..', 1 from the end }
  Assert.AreEqual('..o', ShortenString('Hello', 4));
end;


procedure TTestWrapString.TestShortenString_FitsAlready_Unchanged;
begin
  Assert.AreEqual('Hello', ShortenString('Hello', 5));
  Assert.AreEqual('Hello', ShortenString('Hello', 100));
  Assert.AreEqual('',      ShortenString('', 3));
  Assert.AreEqual('ab',    ShortenString('ab', 2));
end;


{ Below 4 there is no room for a character on each side of the '..': the text is cut, not replaced by '..' }
procedure TTestWrapString.TestShortenString_MaxLengthBelow4_KeepsTheStart;
begin
  Assert.AreEqual('Hel', ShortenString('Hello', 3));
  Assert.AreEqual('He',  ShortenString('Hello', 2));
  Assert.AreEqual('H',   ShortenString('Hello', 1));
  Assert.AreEqual('',    ShortenString('Hello', 0));
  Assert.AreEqual('',    ShortenString('Hello', -5));
end;


{ CollapseAndTruncate Tests }

procedure TTestWrapString.TestCollapseAndTruncate_CollapsesWhiteSpace;
begin
  Assert.AreEqual('first line second line third', CollapseAndTruncate('  first line'#13#10#9'  second   line'#10'third '#13#10, 100));
  Assert.AreEqual('',  CollapseAndTruncate(' '#9#13#10' ', 100), 'Only white space');
  Assert.AreEqual('',  CollapseAndTruncate('', 100));
  Assert.AreEqual('a', CollapseAndTruncate('a', 1), 'A text that fits gets no dots');
end;


procedure TTestWrapString.TestCollapseAndTruncate_CutsAtTheEnd;
begin
  Assert.AreEqual('Hello Wor...', CollapseAndTruncate('Hello World Test', 9));
  Assert.AreEqual('Hello World Test', CollapseAndTruncate('Hello World Test', 16), 'Exactly MaxChars long: not cut');
  { The white space is collapsed before the text is measured: 'a b c' is 5 long, so nothing is cut at 5 }
  Assert.AreEqual('a b c', CollapseAndTruncate('a     b'#13#10#13#10'c', 5));
  Assert.AreEqual('a b...', CollapseAndTruncate('a     b'#13#10#13#10'c', 3));
  Assert.AreEqual('...', CollapseAndTruncate('Hello', 0));
end;


{ U+1F600 is the surrogate pair D83D DE00. A cut after the high half would leave half a character. }
procedure TTestWrapString.TestCollapseAndTruncate_NeverSplitsASurrogatePair;
CONST
  Smile = #$D83D#$DE00;
begin
  Assert.AreEqual('ab...',         CollapseAndTruncate('ab'+ Smile+ 'cd', 3), 'The cut falls inside the pair: the whole pair goes');
  Assert.AreEqual('ab'+ Smile+ '...', CollapseAndTruncate('ab'+ Smile+ 'cd', 4), 'The cut falls after the pair: the pair stays');
  Assert.AreEqual('ab...',         CollapseAndTruncate('ab'+ Smile+ 'cd', 2));
end;


initialization
  TDUnitX.RegisterTestFixture(TTestWrapString);

end.
