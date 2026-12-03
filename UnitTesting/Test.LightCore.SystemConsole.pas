unit Test.LightCore.SystemConsole;

{=============================================================================================================
   Unit tests for LightCore.SystemConsole.pas
   Tests the console attribute that SetConsoleColor writes for each colour it knows.

   The expected attributes are the colour numbers of the Windows console colour table
   (https://learn.microsoft.com/en-us/windows-server/administration/windows-commands/color):
   4 = Red (dark), 9 = Light blue, 10 = Light green, 11 = Light aqua, 12 = Light red, 13 = Light purple, 7 = White.
   The bits of each number: 1 = blue, 2 = green, 4 = red, 8 = intensified
   (https://learn.microsoft.com/en-us/windows/console/console-screen-buffers, "Character Attributes").

   The whole fixture is compiled only when MSWINDOWS is defined, because off Windows ConsoleColorAttribute is not declared.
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
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}
uses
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


initialization
  TDUnitX.RegisterTestFixture(TTestSystemConsole);
{$ENDIF}

end.
