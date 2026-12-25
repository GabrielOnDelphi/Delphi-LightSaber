unit Test.LightCore.SystemConsole;

{=============================================================================================================
   Unit tests for LightCore.SystemConsole.pas
   Tests the console attribute that SetConsoleColor writes for each colour it knows, and the conversion of console output to text.

   The expected attributes are the colour numbers of the Windows console colour table
   (https://learn.microsoft.com/en-us/windows-server/administration/windows-commands/color):
   4 = Red (dark), 9 = Light blue, 10 = Light green, 11 = Light aqua, 12 = Light red, 13 = Light purple, 7 = White.
   The bits of each number: 1 = blue, 2 = green, 4 = red, 8 = intensified
   (https://learn.microsoft.com/en-us/windows/console/console-screen-buffers, "Character Attributes").

   The whole fixture is compiled only when MSWINDOWS is defined, because off Windows the tested routines are not declared.
=============================================================================================================}

interface

{$IFDEF MSWINDOWS}
uses
  DUnitX.TestFramework,
  System.UITypes;

type
  [TestFixture]
  TTestSystemConsole = class
  public
    [Test]
    procedure TestAttribute_Maroon_IsDarkRed;

    [Test]
    procedure TestAttribute_BrightColours;

    [Test]
    procedure TestAttribute_Unsupported_IsWhite;

    { ConsoleOutputToStr tests }
    [Test]
    [TestCase('Latin, no line break',      '41004200,4142')]
    [TestCase('Byte order mark',           'FFFE4100,41')]
    [TestCase('Chinese with a line break', '2D4E87650D000A00,4E2D 6587 0D 0A')]
    [TestCase('Odd last byte',             '4100420043,4142')]
    [TestCase('OEM code page',             '3230300D0A,3230300D0A')]
    [TestCase('OEM with one stray zero',   '61620063646566,616263646566')]
    [TestCase('OEM and UTF-16 mixed',      '61620D0A63006400,61620D0A6364')]
    [TestCase('Mixed, more UTF-16 than OEM', '61620D0A630064006500,61620D0A636465')]
    [TestCase('One stray zero, odd place', '610062636465,6162636465')]
    [TestCase('Only zeros',                '00000000,')]
    [TestCase('Line break of sfc.exe',     '0D000D000A005900,0D0D0A59')]
    [TestCase('One byte',                  '41,41')]
    [TestCase('Nothing',                   ',')]
    procedure Test_ConsoleOutputToStr(CONST BytesHex, ExpectedHex: string);

    { TConsoleDecoder tests }
    [Test]
    [TestCase('Latin',              '47007200F600DF0065000D000A00')]
    [TestCase('Byte order mark',    'FFFE2D4E87650D000A00')]
    [TestCase('Pair of surrogates', '61003DD800DE62000D000A00')]
    [TestCase('OEM',                '4772812065')]
    [TestCase('OEM with a zero',    '477200812065')]
    procedure Test_ConsoleDecoder_EverySplit_SameText(CONST BytesHex: string);
    [Test]
    procedure Test_ConsoleDecoder_KeepsHalfACharacter;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}
uses
  System.SysUtils,
  LightCore.SystemConsole;


{ TColors.Maroon is $000080, a dark red: console colour 4 "Red", without the intensity bit. Colour 14 would be light yellow. }
procedure TTestSystemConsole.TestAttribute_Maroon_IsDarkRed;
begin
  Assert.AreEqual(Integer(4), Integer(ConsoleColorAttribute(TColors.Maroon)), 'TColors.Maroon must give console colour 4 (dark red)');
end;


{ Red, Blue and Aqua are full-intensity TColors, so they get the light shade (intensity bit set).
  Green ($008000) and Purple ($800080) also get the light shade, which SetConsoleColor uses for both. }
procedure TTestSystemConsole.TestAttribute_BrightColours;
begin
  Assert.AreEqual(Integer(12), Integer(ConsoleColorAttribute(TColors.Red)),    'TColors.Red must give console colour 12 (light red)');
  Assert.AreEqual(Integer(9),  Integer(ConsoleColorAttribute(TColors.Blue)),   'TColors.Blue must give console colour 9 (light blue)');
  Assert.AreEqual(Integer(11), Integer(ConsoleColorAttribute(TColors.Aqua)),   'TColors.Aqua must give console colour 11 (light aqua)');
  Assert.AreEqual(Integer(10), Integer(ConsoleColorAttribute(TColors.Green)),  'TColors.Green must give console colour 10 (light green)');
  Assert.AreEqual(Integer(13), Integer(ConsoleColorAttribute(TColors.Purple)), 'TColors.Purple must give console colour 13 (light purple)');
end;


procedure TTestSystemConsole.TestAttribute_Unsupported_IsWhite;
begin
  Assert.AreEqual(Integer(7), Integer(ConsoleColorAttribute(TColors.Black)),  'An unsupported colour must give console colour 7 (white)');
  Assert.AreEqual(Integer(7), Integer(ConsoleColorAttribute(TColors.Yellow)), 'An unsupported colour must give console colour 7 (white)');
end;


function hexToBytes(CONST Hex: string): TBytes;
VAR i: Integer;
begin
  SetLength(Result, Length(Hex) DIV 2);
  for i:= 0 to High(Result) do
    Result[i]:= StrToInt('$'+ Copy(Hex, i*2+1, 2));
end;


{ The output arrives in two pieces, cut at every possible place, and byte by byte }
procedure TTestSystemConsole.Test_ConsoleDecoder_EverySplit_SameText(CONST BytesHex: string);
VAR
  Bytes: TBytes;
  Whole, Text: string;
  Cut, i: Integer;
  Decoder: TConsoleDecoder;
begin
  Bytes:= hexToBytes(BytesHex);
  Whole:= ConsoleOutputToStr(Bytes);
  Assert.IsTrue(Length(Whole) >= 4, 'Precondition');

  for Cut:= 0 to Length(Bytes) do
    begin
      Decoder:= TConsoleDecoder.Create;
      TRY
        Text:= Decoder.Add(Copy(Bytes, 0, Cut));
        Text:= Text+ Decoder.Add(Copy(Bytes, Cut, MaxInt));
        Text:= Text+ Decoder.Finish;
        Assert.AreEqual(Whole, Text, FALSE, 'Cut after byte '+ IntToStr(Cut));
      FINALLY
        FreeAndNil(Decoder);
      END;
    end;

  Decoder:= TConsoleDecoder.Create;
  TRY
    Text:= '';
    for i:= 0 to High(Bytes) do
      Text:= Text+ Decoder.Add(Copy(Bytes, i, 1));
    Assert.AreEqual(Whole, Text+ Decoder.Finish, FALSE, 'Byte by byte');
  FINALLY
    FreeAndNil(Decoder);
  END;
end;


procedure TTestSystemConsole.Test_ConsoleDecoder_KeepsHalfACharacter;
VAR Decoder: TConsoleDecoder;
begin
  Decoder:= TConsoleDecoder.Create;
  TRY
    Assert.AreEqual('a', Decoder.Add(hexToBytes('61003D')), 'One byte of the next character');
    Assert.AreEqual('',  Decoder.Add(hexToBytes('D8')),     'The first half of a pair');
    Assert.AreEqual(#$D83D#$DE00, Decoder.Add(hexToBytes('00DE')), FALSE, 'The whole pair');
    Assert.AreEqual('',  Decoder.Finish);
  FINALLY
    FreeAndNil(Decoder);
  END;
end;


{ BytesHex   : what the program wrote, byte by byte.
  ExpectedHex: the characters. With spaces each group is one character, else every two digits are one. }
procedure TTestSystemConsole.Test_ConsoleOutputToStr(CONST BytesHex, ExpectedHex: string);
VAR
  Bytes: TBytes;
  Expected, Group: string;
  i: Integer;
begin
  SetLength(Bytes, Length(BytesHex) DIV 2);
  for i:= 0 to High(Bytes) do
    Bytes[i]:= StrToInt('$'+ Copy(BytesHex, i*2+1, 2));

  Expected:= '';
  if Pos(' ', ExpectedHex) > 0
  then
    for Group in ExpectedHex.Split([' ']) do
      Expected:= Expected+ Char(StrToInt('$'+ Group))
  else
    for i:= 0 to Length(ExpectedHex) DIV 2 - 1 do
      Expected:= Expected+ Char(StrToInt('$'+ Copy(ExpectedHex, i*2+1, 2)));

  Assert.AreEqual(Expected, ConsoleOutputToStr(Bytes));
end;


initialization
  TDUnitX.RegisterTestFixture(TTestSystemConsole);
{$ENDIF}

end.
