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

    [Test]
    procedure TestReadStdInput_Pipe;

    [Test]
    procedure TestReadStdInput_LongFile;

    [Test]
    procedure TestWriteStdOutput_Utf8NoMark;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}
uses
  Winapi.Windows,
  System.SysUtils,
  System.Classes,
  LightCore.SystemConsole,
  Test.RunFolder;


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


{ Standard input and output. The tests put a handle of their own in place of the real one for a moment }

procedure TTestSystemConsole.TestReadStdInput_Pipe;
VAR
  ReadEnd, WriteEnd, Old: THandle;
  Bytes, Got: TBytes;
  Written: DWORD;
begin
  Bytes:= TEncoding.UTF8.GetBytes('one'#13#10#$00E9);
  Assert.IsTrue(CreatePipe(ReadEnd, WriteEnd, NIL, 0), 'Precondition: a pipe');
  TRY
    TRY
      Assert.IsTrue(WriteFile(WriteEnd, Bytes[0], Length(Bytes), Written, NIL), 'Precondition: the pipe takes the bytes');
    FINALLY
      CloseHandle(WriteEnd);                         { The end of the input }
    END;
    Old:= GetStdHandle(STD_INPUT_HANDLE);
    SetStdHandle(STD_INPUT_HANDLE, ReadEnd);
    TRY
      Got:= ReadStdInput;
    FINALLY
      SetStdHandle(STD_INPUT_HANDLE, Old);
    END;
  FINALLY
    CloseHandle(ReadEnd);
  END;
  Assert.AreEqual('one'#13#10#$00E9, TEncoding.UTF8.GetString(Got), FALSE);
end;


{ More than one buffer of 64 KB }
procedure TTestSystemConsole.TestReadStdInput_LongFile;
VAR
  Folder: string;
  Source: TFileStream;
  Old: THandle;
  Bytes, Got: TBytes;
  i: Integer;
begin
  SetLength(Bytes, 150000);
  for i:= 0 to High(Bytes) do
    Bytes[i]:= i MOD 251;
  Folder:= NewDeleteTestFolder('StdInput');
  TRY
    Source:= TFileStream.Create(Folder + 'input.bin', fmCreate);
    TRY
      Source.WriteBuffer(Bytes, Length(Bytes));
      Source.Position:= 0;
      Old:= GetStdHandle(STD_INPUT_HANDLE);
      SetStdHandle(STD_INPUT_HANDLE, Source.Handle);
      TRY
        Got:= ReadStdInput;
      FINALLY
        SetStdHandle(STD_INPUT_HANDLE, Old);
      END;
    FINALLY
      FreeAndNil(Source);
    END;
  FINALLY
    DeleteDeleteTestFolder(Folder, 'StdInput');
  END;
  Assert.AreEqual(150000, Integer(Length(Got)));
  Assert.IsTrue(CompareMem(@Bytes[0], @Got[0], Length(Bytes)), 'the same bytes in the same order');
end;


procedure TTestSystemConsole.TestWriteStdOutput_Utf8NoMark;
VAR
  Folder: string;
  Target: TFileStream;
  Old: THandle;
  Got: TBytes;
begin
  Folder:= NewDeleteTestFolder('StdOutput');
  TRY
    Target:= TFileStream.Create(Folder + 'output.txt', fmCreate);
    TRY
      Old:= GetStdHandle(STD_OUTPUT_HANDLE);
      SetStdHandle(STD_OUTPUT_HANDLE, Target.Handle);
      TRY
        WriteStdOutput(#$00E9#10);
        WriteStdOutput('');
        WriteStdOutput(#$20AC);
      FINALLY
        SetStdHandle(STD_OUTPUT_HANDLE, Old);
      END;
      Target.Position:= 0;
      SetLength(Got, Target.Size);
      Target.ReadBuffer(Got, Length(Got));
    FINALLY
      FreeAndNil(Target);
    END;
  FINALLY
    DeleteDeleteTestFolder(Folder, 'StdOutput');
  END;
  Assert.AreEqual(6, Integer(Length(Got)));
  Assert.AreEqual('C3A90AE282AC', IntToHex(Got[0], 2) + IntToHex(Got[1], 2) + IntToHex(Got[2], 2) + IntToHex(Got[3], 2) + IntToHex(Got[4], 2) + IntToHex(Got[5], 2));
end;


initialization
  TDUnitX.RegisterTestFixture(TTestSystemConsole);
{$ENDIF}

end.
