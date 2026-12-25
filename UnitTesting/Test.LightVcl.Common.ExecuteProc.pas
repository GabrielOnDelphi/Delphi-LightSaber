unit Test.LightVcl.Common.ExecuteProc;

{=============================================================================================================
   Unit tests for LightVcl.Common.ExecuteProc.pas
   Tests process execution functions using CreateProcess API.

   Note: These tests execute real processes (cmd.exe, notepad.exe).
   Some tests are designed to complete quickly to avoid long test runs.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  Winapi.Windows,
  LightVcl.Common.ExecuteProc;

type
  [TestFixture]
  TTestExecuteProc = class
  public
    { ExecuteProc tests }
    [Test]
    procedure Test_ExecuteProc_EmptyPath;

    [Test]
    procedure Test_ExecuteProc_InvalidPath;

    [Test]
    procedure Test_ExecuteProc_ValidPath;

    [Test]
    procedure Test_ExecuteProc_PathWithSpace_RunsTheNamedFile;

    { ExecuteAndWait tests }
    [Test]
    procedure Test_ExecuteAndWait_EmptyPath;

    [Test]
    procedure Test_ExecuteAndWait_SimpleCommand;

    [Test]
    procedure Test_ExecuteAndWait_WithParams;

    [Test]
    procedure Test_ExecuteAndWait_ExitCode;

    [Test]
    procedure Test_ExecuteAndWait_TimeLimitHoldsWhileMessagesArrive;

    { ExecuteAndGetOut tests }
    [Test]
    procedure Test_ExecuteAndGetOut_EmptyCommand;

    [Test]
    procedure Test_ExecuteAndGetOut_Echo;

    [Test]
    procedure Test_ExecuteAndGetOut_Dir;

    [Test]
    procedure Test_ExecuteAndGetOut_MultiLineOutput;

    [Test]
    procedure Test_ExecuteAndGetOut_WorkingDir;

    [Test]
    procedure Test_ExecuteAndGetOut_Utf16Program;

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
    [Test]
    [TestCase('Whole',                      '83418341,0')]
    [TestCase('First byte alone',           '834183,1')]
    [TestCase('Second byte looks as first', '8383,0')]
    [TestCase('Latin',                      '4142,0')]
    [TestCase('Empty',                      ',0')]
    procedure Test_IncompleteCharBytes_Japanese(CONST BytesHex: string; Expected: Integer);

    { ExecuteAndGetOutDyn tests }
    [Test]
    procedure Test_ExecuteAndGetOutDyn_EmptyCommand;

    [Test]
    procedure Test_ExecuteAndGetOutDyn_Echo;

    [Test]
    procedure Test_ExecuteAndGetOutDyn_CallbackReceivesOutput;
    [Test]
    procedure Test_ExecuteAndGetOutDyn_Utf16Program;
  end;

implementation

uses
  System.IOUtils,
  Test.RunFolder;

CONST
  RunPrefix = 'TestVclExecuteProc';


{ ExecuteProc tests }

procedure TTestExecuteProc.Test_ExecuteProc_EmptyPath;
begin
  { ExecuteProc raises on empty ExeFile (guard added in the 2026.01 hardening) }
  Assert.WillRaise(
    procedure
    begin
      ExecuteProc('');
    end,
    Exception);
end;


procedure TTestExecuteProc.Test_ExecuteProc_InvalidPath;
begin
  { Non-existent executable should fail }
  Assert.IsFalse(ExecuteProc('C:\NonExistent\Invalid.exe'));
end;


procedure TTestExecuteProc.Test_ExecuteProc_ValidPath;
VAR
  Success: Boolean;
begin
  { Launch a simple Windows command that exits immediately }
  Success:= ExecuteProc('cmd.exe /c exit', SW_HIDE);
  Assert.IsTrue(Success, 'Should successfully launch cmd.exe');
end;


{ For the path '...\My Tools\Tool.exe' without quotes, CreateProcess tries '...\My.exe' first.
  My.exe is a text file here, so CreateProcess fails when it picks that file, and nothing foreign can run.
  Tool.exe is a copy of hostname.exe: it prints one line into its hidden console and ends by itself. }
procedure TTestExecuteProc.Test_ExecuteProc_PathWithSpace_RunsTheNamedFile;
VAR
  RunFolder, Source, Tool: string;
  Success: Boolean;
  i: Integer;
begin
  Source:= System.SysUtils.GetEnvironmentVariable('WINDIR') + '\System32\hostname.exe';   { Qualified: Winapi.Windows also exports GetEnvironmentVariable }
  Assert.IsTrue(FileExists(Source), 'Precondition: ' + Source);

  RunFolder:= NewRunFolder(RunPrefix);
  TRY
    Tool:= RunFolder + 'My Tools\Tool.exe';
    ForceDirectories(ExtractFilePath(Tool));
    TFile.Copy(Source, Tool);
    TFile.WriteAllText(RunFolder + 'My.exe', 'This is a text file');
    Assert.IsTrue(FileExists(Tool), 'Precondition: ' + Tool);

    Success:= ExecuteProc(Tool, SW_HIDE);

    { Windows does not delete the file of a running program: wait until Tool.exe has ended, so that the run folder can be deleted }
    for i:= 1 to 100 do
      begin
        DeleteFileInFolder(Tool, RunFolder);
        if NOT FileExists(Tool) then Break;
        Sleep(50);
      end;
  FINALLY
    DeleteRunFolder(RunFolder, RunPrefix);
  END;

  Assert.IsTrue(Success, 'ExecuteProc must run the file it was given, not a file named like the part before the space');
end;


{ ExecuteAndWait tests }

procedure TTestExecuteProc.Test_ExecuteAndWait_EmptyPath;
begin
  { ExecuteAndWait raises on empty ExeFile (guard added in the 2026.01 hardening) }
  Assert.WillRaise(
    procedure
    begin
      ExecuteAndWait('');
    end,
    Exception);
end;


procedure TTestExecuteProc.Test_ExecuteAndWait_SimpleCommand;
VAR
  ExitCode: Cardinal;
begin
  { cmd.exe /c exit returns immediately with exit code 0 }
  ExitCode:= ExecuteAndWait('cmd.exe', '/c exit', TRUE, 5000);
  Assert.AreEqual(Cardinal(0), ExitCode);
end;


procedure TTestExecuteProc.Test_ExecuteAndWait_WithParams;
VAR
  ExitCode: Cardinal;
begin
  { Test with explicit parameters }
  ExitCode:= ExecuteAndWait('cmd.exe', '/c echo test', TRUE, 5000);
  Assert.AreEqual(Cardinal(0), ExitCode);
end;


procedure TTestExecuteProc.Test_ExecuteAndWait_ExitCode;
VAR
  ExitCode: Cardinal;
begin
  { cmd.exe /c exit 42 should return exit code 42 }
  ExitCode:= ExecuteAndWait('cmd.exe', '/c exit 42', TRUE, 5000);
  Assert.AreEqual(Cardinal(42), ExitCode);
end;


{ The timer posts a WM_TIMER message to this thread every 50 ms, and each message interrupts the wait.
  The command runs about 4 seconds (ping -n 5 on the loopback address), the limit is half a second. No window is needed: the timer belongs to the thread. }
procedure TTestExecuteProc.Test_ExecuteAndWait_TimeLimitHoldsWhileMessagesArrive;
CONST
  StillActive = 259;     { STILL_ACTIVE: https://learn.microsoft.com/en-us/windows/win32/api/processthreadsapi/nf-processthreadsapi-getexitcodeprocess }
VAR
  ExitCode: Cardinal;
  TimerID: UIntPtr;
  StartTick, ElapsedMs: UInt64;
begin
  TimerID:= SetTimer(0, 0, 50, NIL);
  Assert.IsTrue(TimerID <> 0, 'Precondition: SetTimer');
  TRY
    StartTick:= GetTickCount64;
    ExitCode := ExecuteAndWait('cmd.exe', '/c ping -n 5 127.0.0.1 >nul', TRUE, 500);
    ElapsedMs:= GetTickCount64 - StartTick;
  FINALLY
    KillTimer(0, TimerID);
  END;

  Assert.IsTrue(ElapsedMs >= 450, 'The wait must last until the limit. Elapsed: ' + IntToStr(ElapsedMs) + ' ms');
  Assert.IsTrue(ElapsedMs < 2500, 'The wait must end at the limit of 500 ms, also while messages arrive. Elapsed: ' + IntToStr(ElapsedMs) + ' ms');
  Assert.AreEqual(Cardinal(StillActive), ExitCode, 'The program still runs');
end;


{ ExecuteAndGetOut tests }

procedure TTestExecuteProc.Test_ExecuteAndGetOut_EmptyCommand;
begin
  { ExecuteAndGetOut raises on empty CmdLine (guard added in the 2026.01 hardening) }
  Assert.WillRaise(
    procedure
    begin
      ExecuteAndGetOut('');
    end,
    Exception);
end;


procedure TTestExecuteProc.Test_ExecuteAndGetOut_Echo;
VAR
  Output: string;
begin
  Output:= ExecuteAndGetOut('echo Hello World');
  Assert.IsTrue(Output.Trim.Contains('Hello World'), 'Output should contain "Hello World"');
end;


procedure TTestExecuteProc.Test_ExecuteAndGetOut_Dir;
VAR
  Output: string;
begin
  { dir should produce some output }
  Output:= ExecuteAndGetOut('dir /b', 'C:\Windows');
  Assert.IsTrue(Length(Output) > 0, 'dir command should produce output');
  Assert.IsTrue(Output.Contains('System32') or Output.Contains('system32'),
    'Windows directory should contain System32');
end;


procedure TTestExecuteProc.Test_ExecuteAndGetOut_MultiLineOutput;
VAR
  Output: string;
  LineCount: Integer;
begin
  { echo with multiple lines }
  Output:= ExecuteAndGetOut('echo Line1 & echo Line2 & echo Line3');
  LineCount:= 0;
  if Output.Contains('Line1') then Inc(LineCount);
  if Output.Contains('Line2') then Inc(LineCount);
  if Output.Contains('Line3') then Inc(LineCount);
  Assert.AreEqual(3, LineCount, 'Should capture all three lines');
end;


procedure TTestExecuteProc.Test_ExecuteAndGetOut_WorkingDir;
VAR
  Output: string;
begin
  { cd should return current directory }
  Output:= ExecuteAndGetOut('cd', 'C:\Windows');
  Assert.IsTrue(Output.ToUpper.Contains('WINDOWS'), 'Working directory should be Windows');
end;


{ cmd.exe /U writes the output of its own commands to a pipe as UTF-16, without a byte order mark, as sfc.exe does }
procedure TTestExecuteProc.Test_ExecuteAndGetOut_Utf16Program;
begin
  Assert.AreEqual('Gr'#$00F6#$00DF'e'#13#10, ExecuteAndGetOut('cmd.exe /U /C echo Gr'#$00F6#$00DF'e'));
end;


function hexToBytes(CONST Hex: string): TBytes;
VAR i: Integer;
begin
  SetLength(Result, Length(Hex) DIV 2);
  for i:= 0 to High(Result) do
    Result[i]:= StrToInt('$'+ Copy(Hex, i*2+1, 2));
end;


{ The output arrives in two pieces, cut at every possible place, and byte by byte }
procedure TTestExecuteProc.Test_ConsoleDecoder_EverySplit_SameText(CONST BytesHex: string);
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


procedure TTestExecuteProc.Test_ConsoleDecoder_KeepsHalfACharacter;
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


{ Code page 932: the bytes $81-$9F and $E0-$FC start a character of two bytes }
procedure TTestExecuteProc.Test_IncompleteCharBytes_Japanese(CONST BytesHex: string; Expected: Integer);
begin
  Assert.AreEqual(Expected, IncompleteCharBytes(hexToBytes(BytesHex), FALSE, 932));
end;


{ BytesHex   : what the program wrote, byte by byte.
  ExpectedHex: the characters. With spaces each group is one character, else every two digits are one. }
procedure TTestExecuteProc.Test_ConsoleOutputToStr(CONST BytesHex, ExpectedHex: string);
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


{ ExecuteAndGetOutDyn tests }

procedure TTestExecuteProc.Test_ExecuteAndGetOutDyn_EmptyCommand;
begin
  { ExecuteAndGetOutDyn raises on empty CmdLine (guard added in the 2026.01 hardening) }
  Assert.WillRaise(
    procedure
    begin
      ExecuteAndGetOutDyn('', NIL, FALSE, TRUE, 100);
    end,
    Exception);
end;


procedure TTestExecuteProc.Test_ExecuteAndGetOutDyn_Echo;
VAR
  ReceivedOutput: string;
begin
  ReceivedOutput:= '';

  ExecuteAndGetOutDyn('cmd.exe /c echo TestOutput',
    procedure(Text: string)
    begin
      ReceivedOutput:= ReceivedOutput + Text;
    end,
    FALSE, TRUE, 100);

  Assert.IsTrue(ReceivedOutput.Contains('TestOutput'),
    'Callback should receive echo output');
end;


{ cmd.exe /U writes UTF-16 without a byte order mark. The first command waits, so the text comes in more than one piece }
procedure TTestExecuteProc.Test_ExecuteAndGetOutDyn_Utf16Program;
VAR Received: string;
begin
  Received:= '';
  ExecuteAndGetOutDyn('cmd.exe /U /C "echo Gr'#$00F6#$00DF'e&ping -n 2 127.0.0.1 >nul&echo '#$4E2D#$6587'"',
    procedure(Text: string)
    begin
      Received:= Received + Text;
    end,
    FALSE, TRUE, 100);
  Assert.AreEqual('Gr'#$00F6#$00DF'e'#13#10#$4E2D#$6587#13#10, Received, FALSE);
end;


procedure TTestExecuteProc.Test_ExecuteAndGetOutDyn_CallbackReceivesOutput;
VAR
  CallbackCount: Integer;
begin
  CallbackCount:= 0;

  ExecuteAndGetOutDyn('cmd.exe /c echo Line1 & echo Line2',
    procedure(Text: string)
    begin
      Inc(CallbackCount);
    end,
    FALSE, TRUE, 100);

  Assert.IsTrue(CallbackCount >= 1, 'Callback should be called at least once');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestExecuteProc);

end.
