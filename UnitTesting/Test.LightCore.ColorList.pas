UNIT Test.LightCore.ColorList;

{=============================================================================================================
   2026.12.30
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Tests of LightCore.ColorList: the names, the strict reading of a colour, and what each wrong line does.
=============================================================================================================}

INTERFACE

USES
  System.SysUtils, System.UITypes,
  DUnitX.TestFramework,
  LightCore.ColorList;

TYPE
  [TestFixture]
  TTestColorList = class
  private
    FList: TColorList;
    procedure read(CONST Lines: array of string);
    function  value(CONST Name: string): string;
    procedure oneProblem(CONST Part: string);
  public
    [Setup]    procedure Setup;
    [TearDown] procedure TearDown;

    [Test]
    [TestCase('Red',            '#FF0000,FALSE,TRUE,4294901760')]
    [TestCase('Small letters',  '#0c14ae,FALSE,TRUE,4278981806')]
    [TestCase('Transparent',    '#800000FF,TRUE,TRUE,2147483903')]
    [TestCase('Six when 8 may', '#000001,TRUE,TRUE,4278190081')]
    [TestCase('Eight refused',  '#FF0000FF,FALSE,FALSE,0')]
    [TestCase('No sign',        'FF0000,FALSE,FALSE,0')]
    [TestCase('Too short',      '#FF000,FALSE,FALSE,0')]
    [TestCase('Seven',          '#FF00000,TRUE,FALSE,0')]
    [TestCase('No digit',       '#FF00G0,FALSE,FALSE,0')]
    [TestCase('Dollar',         '#$F0000,FALSE,FALSE,0')]
    [TestCase('Empty',          ',FALSE,FALSE,0')]
    procedure HexIsReadStrictly(CONST Text: string; AllowAlpha, Good: Boolean; Expected: Int64);
    [Test] procedure ColorBecomesText;
    [Test] procedure ColorBecomesTColor;

    [Test] procedure LineChangesItsColor;
    [Test] procedure CommentAndCaseDoNotMatter;
    [Test] procedure SwitchedOffLineGivesTheDefault;
    [Test] procedure NameNotInTheFileIsReportedOnce;
    [Test] procedure WrongValueGivesTheDefault;
    [Test] procedure TransparencyOnlyWhereAllowed;
    [Test] procedure UnknownNameIsReported;
    [Test] procedure LineWithoutEqualSignIsReported;
    [Test] procedure NameTwiceTheLastCounts;
    [Test] procedure ReadAgainForgetsTheOldValues;
    [Test] procedure FirstFileHasNoEffect;
    [Test] procedure FirstFileWorksWhenALineIsSwitchedOn;
  end;


IMPLEMENTATION


procedure TTestColorList.Setup;
begin
  FList:= TColorList.Create;
  FList.Add('Main',   'Frame', $FF112233, 'Around a panel');
  FList.Add('Main',   'Glass', $80445566, 'Can be transparent', TRUE);
  FList.Add('Charts', 'Bar',   $FF0000AA, '');
end;


procedure TTestColorList.TearDown;
begin
  FreeAndNil(FList);
end;


procedure TTestColorList.read(CONST Lines: array of string);
begin
  FList.Read(string.Join(#13#10, Lines));
end;


function TTestColorList.value(CONST Name: string): string;
begin
  Result:= AlphaColorToHex(FList[FList.IndexOf(Name)].Value, TRUE);
end;


procedure TTestColorList.oneProblem(CONST Part: string);
begin
  Assert.AreEqual(1, Integer(Length(FList.Problems)), string.Join(' / ', FList.Problems));
  Assert.Contains(FList.Problems[0], Part);
end;


procedure TTestColorList.HexIsReadStrictly(CONST Text: string; AllowAlpha, Good: Boolean; Expected: Int64);
VAR Color: TAlphaColor;
begin
  Assert.AreEqual(Good, TryHexToAlphaColor(Text, AllowAlpha, Color));
  Assert.AreEqual(Expected, Int64(Color));
end;


procedure TTestColorList.ColorBecomesText;
begin
  Assert.AreEqual('#0C1424',   AlphaColorToHex($FF0C1424));
  Assert.AreEqual('#000C1424', AlphaColorToHex($000C1424, TRUE));
end;


procedure TTestColorList.ColorBecomesTColor;
begin
  Assert.AreEqual($332211, Integer(AlphaColorToBgr($FF112233)));
  Assert.AreEqual($332211, Integer(AlphaColorToBgr($00112233)));
end;


procedure TTestColorList.LineChangesItsColor;
begin
  read(['[Main]', 'Frame = #010203', 'Glass=#40010203', ';Bar = #0000AA']);
  Assert.AreEqual('#FF010203', value('Frame'));
  Assert.AreEqual('#40010203', value('Glass'));
  Assert.AreEqual('#FF0000AA', value('Bar'));
  Assert.IsTrue(FList.AnyChanged);
  Assert.IsFalse(FList[2].Changed);
  Assert.AreEqual(0, Integer(Length(FList.Problems)));
end;


procedure TTestColorList.CommentAndCaseDoNotMatter;
begin
  read(['  frame =#010203 ; my = blue', ';Glass = x', ';Bar = x']);
  Assert.AreEqual('#FF010203', value('Frame'));
  Assert.AreEqual(0, Integer(Length(FList.Problems)));
end;


procedure TTestColorList.SwitchedOffLineGivesTheDefault;
begin
  read([';Frame = #010203', '; Glass = #010203', ';Bar = #010203']);
  Assert.IsFalse(FList.AnyChanged);
  Assert.AreEqual(0, Integer(Length(FList.Problems)));
end;


procedure TTestColorList.NameNotInTheFileIsReportedOnce;
begin
  read([';Frame = #112233']);
  Assert.IsFalse(FList.AnyChanged);
  oneProblem('Glass, Bar');
end;


procedure TTestColorList.WrongValueGivesTheDefault;
begin
  read(['Frame = red', ';Glass = x', ';Bar = x']);
  Assert.AreEqual('#FF112233', value('Frame'));
  oneProblem('Line 1 (Frame = red)');
end;


procedure TTestColorList.TransparencyOnlyWhereAllowed;
begin
  read([';Glass = x', 'Frame = #80010203', ';Bar = x']);
  Assert.AreEqual('#FF112233', value('Frame'));
  oneProblem('Line 2');
end;


procedure TTestColorList.UnknownNameIsReported;
begin
  read([';Frame = x', ';Glass = x', ';Bar = x', 'Fram = #010203']);
  Assert.IsFalse(FList.AnyChanged);
  oneProblem('Line 4 (Fram = #010203): there is no colour');
end;


procedure TTestColorList.LineWithoutEqualSignIsReported;
begin
  read(['Hello', ';Frame = x', ';Glass = x', ';Bar = x']);
  oneProblem('Line 1 (Hello)');
end;


procedure TTestColorList.NameTwiceTheLastCounts;
begin
  read(['Frame = #010203', 'FRAME = #040506', ';Glass = x', ';Bar = x']);
  Assert.AreEqual('#FF040506', value('Frame'));
  oneProblem('Line 2');
end;


procedure TTestColorList.ReadAgainForgetsTheOldValues;
begin
  read(['Frame = red', 'Bar = #010203']);
  read([';Frame = x', ';Glass = x', ';Bar = x']);
  Assert.IsFalse(FList.AnyChanged);
  Assert.AreEqual(0, Integer(Length(FList.Problems)));
end;


procedure TTestColorList.FirstFileHasNoEffect;
VAR Text: string;
begin
  Text:= FList.FileText('My colours' + #13#10 + 'Second line');
  Assert.StartsWith('; My colours' + sLineBreak + '; Second line' + sLineBreak, Text);
  Assert.Contains(Text, '[Charts]' + sLineBreak + ';Bar = #0000AA' + sLineBreak);
  Assert.Contains(Text, ';Glass = #80445566');
  FList.Read(Text);
  Assert.IsFalse(FList.AnyChanged);
  Assert.AreEqual(0, Integer(Length(FList.Problems)), 'Every name is there');
end;


procedure TTestColorList.FirstFileWorksWhenALineIsSwitchedOn;
begin
  FList.Read(FList.FileText('Head').Replace(';Frame = #112233', 'Frame = #998877'));
  Assert.AreEqual('#FF998877', value('Frame'));
  Assert.AreEqual(0, Integer(Length(FList.Problems)));
end;


INITIALIZATION
  TDUnitX.RegisterTestFixture(TTestColorList);

end.
