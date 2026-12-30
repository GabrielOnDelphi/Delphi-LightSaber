unit Test.LightCore.Win.EnvironmentVar;

{=============================================================================================================
   Unit tests for LightCore.Win.EnvironmentVar.pas
   Tests environment variable read/write operations, string expansion, the search through PATH and the environment block.

   Note: Some tests modify user environment variables. These are cleaned up in TearDown.
   Machine-level tests are skipped unless running with admin privileges.

   The tests of ListEnvironmentVars are in Test.LightCore.EnvironmentVar.pas.
=============================================================================================================}

interface
{$IFDEF MSWINDOWS}

uses
  DUnitX.TestFramework,
  System.SysUtils,
  Winapi.Windows,
  LightCore.Win.EnvironmentVar;

type
  [TestFixture]
  TTestWinEnvironmentVar = class
  private
    CONST TEST_VAR_NAME = 'LIGHTSABER_TEST_VAR';
    CONST TEST_VAR_VALUE = 'TestValue123';
    procedure RemoveTestVar;
  public
    [TearDown]
    procedure TearDown;

    { ExpandEnvironmentStrings tests }
    [Test]
    procedure Test_ExpandEnvironmentStrings_EmptyString;

    [Test]
    procedure Test_ExpandEnvironmentStrings_NoVars;

    [Test]
    procedure Test_ExpandEnvironmentStrings_SingleVar;

    [Test]
    procedure Test_ExpandEnvironmentStrings_MultipleVars;

    [Test]
    procedure Test_ExpandEnvironmentStrings_NonExistentVar;

    [Test]
    procedure Test_ExpandEnvironmentStrings_NestedPath;

    { GetEnvironmentVars (single variable) tests }
    [Test]
    procedure Test_GetEnvironmentVars_EmptyName;

    [Test]
    procedure Test_GetEnvironmentVars_NonExistent;

    [Test]
    procedure Test_GetEnvironmentVars_ExistingUserVar;

    [Test]
    procedure Test_GetEnvironmentVars_ExpandsReference;

    { SetEnvironmentVars tests }
    [Test]
    procedure Test_SetEnvironmentVars_EmptyName;

    [Test]
    procedure Test_SetEnvironmentVars_UserVar;

    [Test]
    procedure Test_SetEnvironmentVars_UpdatesProcessEnv;

    [Test]
    procedure Test_SetEnvironmentVars_ReadBack;

    [Test]
    procedure Test_SetEnvironmentVars_ReferenceStaysExpandable;

    { Round-trip tests }
    [Test]
    procedure Test_SetAndGet_RoundTrip;

    [Test]
    procedure Test_SetAndGet_SpecialChars;

    [Test]
    procedure Test_SetAndGet_EmptyValue;

    [Test]
    procedure Test_SetAndGet_LongValue;

    { FindProgramOnPath tests }
    [Test]
    procedure Test_FindProgramOnPath_InAPathFolder;

    [Test]
    procedure Test_FindProgramOnPath_ExtensionsOfPathExt;

    [Test]
    procedure Test_FindProgramOnPath_FileWithoutExtension_IsSkipped;

    [Test]
    procedure Test_FindProgramOnPath_FirstFolderWins;

    [Test]
    procedure Test_FindProgramOnPath_CurrentFolderIsNotSearched;

    [Test]
    procedure Test_FindProgramOnPath_NotFound;

    { Environment block tests }
    [Test]
    procedure Test_EnvironmentBlock_HoldsTheVariablesOfThisProcess;

    [Test]
    procedure Test_FreshEnvironmentBlock_HoldsNothingOfThisProcess;

    [Test]
    procedure Test_EnvironmentBlockToList;

    [Test]
    procedure Test_FreshEnvironmentBlock_LeaksNothing;
  end;
{$ENDIF}

implementation
{$IFDEF MSWINDOWS}

uses
  Winapi.PsAPI, System.Classes, System.IOUtils, Test.RunFolder, LightCore.EnvironmentVar, System.Win.Registry;


procedure TTestWinEnvironmentVar.TearDown;
begin
  RemoveTestVar;
end;


{ Deletes the test variable from HKCU\Environment and from the process environment }
procedure TTestWinEnvironmentVar.RemoveTestVar;
VAR
  Reg: TRegistry;
begin
  { KEY_READ is needed too: ValueExists calls RegQueryValueEx (c:\Delphi\Delphi 13\source\rtl\common\System.Win.Registry.pas:893 -> :555), which needs KEY_QUERY_VALUE, and KEY_WRITE alone lacks it (c:\Delphi\Delphi 13\source\rtl\win\Winapi.Windows.pas:3702) }
  Reg:= TRegistry.Create(KEY_READ OR KEY_WRITE);
  TRY
    Reg.RootKey:= HKEY_CURRENT_USER;
    if Reg.OpenKey('Environment', False) then
      begin
        if Reg.ValueExists(TEST_VAR_NAME)
        then Reg.DeleteValue(TEST_VAR_NAME);
      end;
  FINALLY
    FreeAndNil(Reg);
  END;

  { Also clear from process environment }
  SetEnvironmentVariable(PChar(TEST_VAR_NAME), NIL);
end;


{ ExpandEnvironmentStrings tests }

procedure TTestWinEnvironmentVar.Test_ExpandEnvironmentStrings_EmptyString;
begin
  Assert.AreEqual('', ExpandEnvironmentStrings(''));
end;


procedure TTestWinEnvironmentVar.Test_ExpandEnvironmentStrings_NoVars;
begin
  Assert.AreEqual('Hello World', ExpandEnvironmentStrings('Hello World'));
  Assert.AreEqual('C:\Temp\File.txt', ExpandEnvironmentStrings('C:\Temp\File.txt'));
end;


procedure TTestWinEnvironmentVar.Test_ExpandEnvironmentStrings_SingleVar;
VAR
  Expanded: string;
begin
  { The expected value is read from the process environment through the RTL, not through the WinAPI expansion }
  Assert.IsNotEmpty(System.SysUtils.GetEnvironmentVariable('TEMP'), 'Precondition: the TEMP environment variable');
  Expanded:= ExpandEnvironmentStrings('%TEMP%');
  Assert.AreEqual(System.SysUtils.GetEnvironmentVariable('TEMP'), Expanded, '%TEMP% must expand to the TEMP variable');
end;


procedure TTestWinEnvironmentVar.Test_ExpandEnvironmentStrings_MultipleVars;
VAR
  Expanded: string;
begin
  { Test multiple variables in one string }
  Assert.IsNotEmpty(System.SysUtils.GetEnvironmentVariable('TEMP'), 'Precondition: the TEMP environment variable');
  Assert.IsNotEmpty(System.SysUtils.GetEnvironmentVariable('USERNAME'), 'Precondition: the USERNAME environment variable');
  Expanded:= ExpandEnvironmentStrings('%TEMP%\%USERNAME%');
  Assert.AreEqual(System.SysUtils.GetEnvironmentVariable('TEMP') + '\' + System.SysUtils.GetEnvironmentVariable('USERNAME'), Expanded, 'Both variables must expand, and the text between them must stay');
end;


procedure TTestWinEnvironmentVar.Test_ExpandEnvironmentStrings_NonExistentVar;
VAR
  Expanded: string;
begin
  { Non-existent variables should remain as-is }
  Expanded:= ExpandEnvironmentStrings('%NONEXISTENT_VAR_12345%');
  Assert.AreEqual('%NONEXISTENT_VAR_12345%', Expanded);
end;


procedure TTestWinEnvironmentVar.Test_ExpandEnvironmentStrings_NestedPath;
VAR
  Expanded: string;
begin
  Assert.IsNotEmpty(System.SysUtils.GetEnvironmentVariable('USERPROFILE'), 'Precondition: the USERPROFILE environment variable');
  Expanded:= ExpandEnvironmentStrings('%USERPROFILE%\Documents\Test');
  Assert.AreEqual(System.SysUtils.GetEnvironmentVariable('USERPROFILE') + '\Documents\Test', Expanded, 'The variable must expand and the path suffix must stay');
end;


{ GetEnvironmentVars (single variable) tests }

procedure TTestWinEnvironmentVar.Test_GetEnvironmentVars_EmptyName;
begin
  Assert.AreEqual('', GetEnvironmentVars('', True));
  Assert.AreEqual('', GetEnvironmentVars('', False));
end;


procedure TTestWinEnvironmentVar.Test_GetEnvironmentVars_NonExistent;
begin
  Assert.AreEqual('', GetEnvironmentVars('NONEXISTENT_VAR_XYZZY_12345', True));
end;


procedure TTestWinEnvironmentVar.Test_GetEnvironmentVars_ExistingUserVar;
VAR
  Value: string;
begin
  { First set a known value }
  SetEnvironmentVars(TEST_VAR_NAME, TEST_VAR_VALUE, True);

  { Now read it back }
  Value:= GetEnvironmentVars(TEST_VAR_NAME, True);
  Assert.AreEqual(TEST_VAR_VALUE, Value);
end;


{ A user variable stored as REG_EXPAND_SZ, like the user's Path, holds references such as %SystemRoot%. The value is written straight into the registry (not into the process environment), so the test also proves GetEnvironmentVars reads the registry. TearDown deletes it. }
procedure TTestWinEnvironmentVar.Test_GetEnvironmentVars_ExpandsReference;
VAR
  Reg: TRegistry;
begin
  Reg:= TRegistry.Create(KEY_WRITE);
  TRY
    Reg.RootKey:= HKEY_CURRENT_USER;
    Assert.IsTrue(Reg.OpenKey('Environment', False), 'Could not open HKCU\Environment');
    Reg.WriteExpandString(TEST_VAR_NAME, '%SystemRoot%\LightSaberTest');
  FINALLY
    FreeAndNil(Reg);
  END;

  Assert.AreEqual(System.SysUtils.GetEnvironmentVariable('SystemRoot') +'\LightSaberTest', GetEnvironmentVars(TEST_VAR_NAME, True), 'The %SystemRoot% reference must be expanded');
end;


{ SetEnvironmentVars tests }

procedure TTestWinEnvironmentVar.Test_SetEnvironmentVars_EmptyName;
begin
  Assert.IsFalse(SetEnvironmentVars('', 'SomeValue', True));
end;


procedure TTestWinEnvironmentVar.Test_SetEnvironmentVars_UserVar;
VAR
  Success: Boolean;
  Reg: TRegistry;
begin
  RemoveTestVar;
  Reg:= TRegistry.Create(KEY_READ);
  TRY
    Reg.RootKey:= HKEY_CURRENT_USER;
    Assert.IsTrue(Reg.OpenKeyReadOnly('Environment'), 'Could not open HKCU\Environment');
    Assert.IsFalse(Reg.ValueExists(TEST_VAR_NAME), 'Precondition: the variable is not in HKCU\Environment');
    Assert.AreEqual('', System.SysUtils.GetEnvironmentVariable(TEST_VAR_NAME), 'Precondition: the variable is not in the process environment');

    Success:= SetEnvironmentVars(TEST_VAR_NAME, TEST_VAR_VALUE, True);
    Assert.IsTrue(Success, 'SetEnvironmentVars should succeed for user variable');

    { Both places it writes, read back without GetEnvironmentVars: the process environment and HKCU\Environment as a REG_SZ value }
    Assert.AreEqual(TEST_VAR_VALUE, System.SysUtils.GetEnvironmentVariable(TEST_VAR_NAME), 'The process environment must hold the value');
    Assert.IsTrue(Reg.GetDataType(TEST_VAR_NAME) = rdString, 'The value must be a REG_SZ');
    Assert.AreEqual(TEST_VAR_VALUE, Reg.ReadString(TEST_VAR_NAME), 'HKCU\Environment must hold the value');
  FINALLY
    FreeAndNil(Reg);
  END;
end;


procedure TTestWinEnvironmentVar.Test_SetEnvironmentVars_UpdatesProcessEnv;
VAR
  Buffer: array[0..255] of Char;
  Len: DWORD;
begin
  { Set environment variable }
  SetEnvironmentVars(TEST_VAR_NAME, TEST_VAR_VALUE, True);

  { Verify it's in the process environment }
  Len:= Winapi.Windows.GetEnvironmentVariable(PChar(TEST_VAR_NAME), Buffer, Length(Buffer));
  Assert.IsTrue(Len > 0, 'Variable should be in process environment');
  Assert.AreEqual(TEST_VAR_VALUE, string(Buffer));
end;


procedure TTestWinEnvironmentVar.Test_SetEnvironmentVars_ReadBack;
VAR
  Reg: TRegistry;
  Value: string;
begin
  { Set via our function }
  SetEnvironmentVars(TEST_VAR_NAME, TEST_VAR_VALUE, True);

  { Read directly from registry to verify }
  Reg:= TRegistry.Create(KEY_READ);
  TRY
    Reg.RootKey:= HKEY_CURRENT_USER;
    if Reg.OpenKeyReadOnly('Environment') then
      begin
        Value:= Reg.ReadString(TEST_VAR_NAME);
        Assert.AreEqual(TEST_VAR_VALUE, Value, 'Value should be in registry');
      end
    else
      Assert.Fail('Could not open Environment key');
  FINALLY
    FreeAndNil(Reg);
  END;
end;


{ A value with a %reference% must be stored as REG_EXPAND_SZ, the type Windows itself gives TEMP and TMP in HKCU\Environment and Path in HKLM:
  only a REG_EXPAND_SZ holds "unexpanded references to environment variables" (https://learn.microsoft.com/en-us/windows/win32/sysinfo/registry-value-types).
  GetEnvironmentVars expands every type, so the type is read straight from the registry. }
procedure TTestWinEnvironmentVar.Test_SetEnvironmentVars_ReferenceStaysExpandable;
CONST
  RAW_VALUE = '%SystemRoot%\LightSaberTest';
VAR
  Reg: TRegistry;
begin
  Assert.IsNotEmpty(System.SysUtils.GetEnvironmentVariable('SystemRoot'), 'Precondition: the SystemRoot environment variable');
  Assert.IsTrue(SetEnvironmentVars(TEST_VAR_NAME, RAW_VALUE, True), 'SetEnvironmentVars should succeed for a user variable');

  Reg:= TRegistry.Create(KEY_READ);
  TRY
    Reg.RootKey:= HKEY_CURRENT_USER;
    Assert.IsTrue(Reg.OpenKeyReadOnly('Environment'), 'Could not open HKCU\Environment');
    Assert.IsTrue(Reg.GetDataType(TEST_VAR_NAME) = rdExpandString, 'A value with a %reference% must be a REG_EXPAND_SZ');
    Assert.AreEqual(RAW_VALUE, Reg.ReadString(TEST_VAR_NAME), 'The registry must keep the reference unexpanded');
  FINALLY
    FreeAndNil(Reg);
  END;

  Assert.AreEqual(System.SysUtils.GetEnvironmentVariable('SystemRoot') + '\LightSaberTest', System.SysUtils.GetEnvironmentVariable(TEST_VAR_NAME), 'The process environment must hold the expanded value');
end;


{ Round-trip tests }

procedure TTestWinEnvironmentVar.Test_SetAndGet_RoundTrip;
VAR
  Value: string;
begin
  Assert.IsTrue(SetEnvironmentVars(TEST_VAR_NAME, TEST_VAR_VALUE, True));
  Value:= GetEnvironmentVars(TEST_VAR_NAME, True);
  Assert.AreEqual(TEST_VAR_VALUE, Value);
end;


procedure TTestWinEnvironmentVar.Test_SetAndGet_SpecialChars;
CONST
  SPECIAL_VALUE = 'Path with spaces & special=chars; "quotes"';
VAR
  Value: string;
begin
  Assert.IsTrue(SetEnvironmentVars(TEST_VAR_NAME, SPECIAL_VALUE, True));
  Value:= GetEnvironmentVars(TEST_VAR_NAME, True);
  Assert.AreEqual(SPECIAL_VALUE, Value);
end;


procedure TTestWinEnvironmentVar.Test_SetAndGet_EmptyValue;
VAR
  Value: string;
begin
  { Set non-empty first, then set empty }
  SetEnvironmentVars(TEST_VAR_NAME, TEST_VAR_VALUE, True);
  Assert.IsTrue(SetEnvironmentVars(TEST_VAR_NAME, '', True));

  Value:= GetEnvironmentVars(TEST_VAR_NAME, True);
  Assert.AreEqual('', Value);
end;


procedure TTestWinEnvironmentVar.Test_SetAndGet_LongValue;
VAR
  LongValue: string;
  Value: string;
  i: Integer;
begin
  { Create a long value (1000 chars) }
  LongValue:= '';
  for i:= 1 to 100 do
    LongValue:= LongValue + '0123456789';

  Assert.IsTrue(SetEnvironmentVars(TEST_VAR_NAME, LongValue, True));
  Value:= GetEnvironmentVars(TEST_VAR_NAME, True);
  Assert.AreEqual(LongValue, Value);
end;


{ FindProgramOnPath tests }

CONST
  RunPrefix = 'EnvironmentVar';

{ An empty value removes the variable }
procedure setVariable(CONST Name, Value: string);
begin
  if Value = ''
  then SetEnvironmentVariable(PChar(Name), NIL)
  else SetEnvironmentVariable(PChar(Name), PChar(Value));
end;


{ FindProgramOnPath only looks for the file, so a text file with an .exe name is enough }
function putFile(CONST Folder, FileName: string): string;
begin
  Assert.IsTrue(ForceDirectories(Folder));
  Result:= IncludeTrailingPathDelimiter(Folder) + FileName;
  TFile.WriteAllText(Result, 'x');
end;


{ The program lies in the last folder of PATH, so the search must walk the whole list }
procedure TTestWinEnvironmentVar.Test_FindProgramOnPath_InAPathFolder;
VAR Folder, OldPath, Expected: string;
begin
  OldPath:= System.SysUtils.GetEnvironmentVariable('PATH');
  Folder:= IncludeTrailingPathDelimiter(NewRunFolder(RunPrefix));
  TRY
    Expected:= putFile(Folder + 'On path', 'ls-onpath-7f3a.exe');
    Assert.AreEqual('', FindProgramOnPath('ls-onpath-7f3a.exe'), 'its folder is not in PATH yet');

    setVariable('PATH', OldPath + ';' + Folder + 'On path');
    Assert.AreEqual(Expected, FindProgramOnPath('ls-onpath-7f3a.exe'));

    setVariable('PATH', '"' + Folder + 'On path\"');
    Assert.AreEqual(Expected, FindProgramOnPath('ls-onpath-7f3a.exe'), 'a folder in quotes');
  FINALLY
    setVariable('PATH', OldPath);
    DeleteRunFolder(Folder, RunPrefix);
  END;
end;


procedure TTestWinEnvironmentVar.Test_FindProgramOnPath_ExtensionsOfPathExt;
VAR Folder, OldPath, OldPathExt, ExeFile, OtherFile, DottedFile: string;
begin
  OldPath:= System.SysUtils.GetEnvironmentVariable('PATH');
  OldPathExt:= System.SysUtils.GetEnvironmentVariable('PATHEXT');
  Folder:= IncludeTrailingPathDelimiter(NewRunFolder(RunPrefix));
  TRY
    ExeFile   := putFile(Folder, 'ls-onpath-8b2c.exe');
    OtherFile := putFile(Folder, 'ls-onpath-8b2c.d7f');
    DottedFile:= putFile(Folder, 'ls-onpath3.11.exe');
    setVariable('PATH', Folder);

    setVariable('PATHEXT', '.COM;.EXE;.D7F');
    Assert.AreEqual(LowerCase(ExeFile), LowerCase(FindProgramOnPath('ls-onpath-8b2c')), 'the first extension that fits');
    Assert.AreEqual(LowerCase(DottedFile), LowerCase(FindProgramOnPath('ls-onpath3.11')), 'the part behind the dot is no extension');
    setVariable('PATHEXT', '.D7F;.EXE');
    Assert.AreEqual(LowerCase(OtherFile), LowerCase(FindProgramOnPath('ls-onpath-8b2c')), 'in the order of PATHEXT');
    setVariable('PATHEXT', '');
    Assert.AreEqual(LowerCase(ExeFile), LowerCase(FindProgramOnPath('ls-onpath-8b2c')), 'without PATHEXT: the usual extensions');
  FINALLY
    setVariable('PATH', OldPath);
    setVariable('PATHEXT', OldPathExt);
    DeleteRunFolder(Folder, RunPrefix);
  END;
end;


{ npm puts such a pair into one folder: "tool" for a Unix shell beside "tool.cmd" for Windows }
procedure TTestWinEnvironmentVar.Test_FindProgramOnPath_FileWithoutExtension_IsSkipped;
VAR Folder, OldPath, OldPathExt, Expected: string;
begin
  OldPath:= System.SysUtils.GetEnvironmentVariable('PATH');
  OldPathExt:= System.SysUtils.GetEnvironmentVariable('PATHEXT');
  Folder:= IncludeTrailingPathDelimiter(NewRunFolder(RunPrefix));
  TRY
    putFile(Folder, 'ls-onpath-4a6e');
    Expected:= putFile(Folder, 'ls-onpath-4a6e.exe');
    setVariable('PATH', Folder);
    setVariable('PATHEXT', '.COM;.EXE');
    Assert.AreEqual(LowerCase(Expected), LowerCase(FindProgramOnPath('ls-onpath-4a6e')));
    setVariable('PATHEXT', ';.EXE');
    Assert.AreEqual(LowerCase(Expected), LowerCase(FindProgramOnPath('ls-onpath-4a6e')), 'an empty entry in PATHEXT');
  FINALLY
    setVariable('PATH', OldPath);
    setVariable('PATHEXT', OldPathExt);
    DeleteRunFolder(Folder, RunPrefix);
  END;
end;


procedure TTestWinEnvironmentVar.Test_FindProgramOnPath_FirstFolderWins;
VAR Folder, OldPath, Expected: string;
begin
  OldPath:= System.SysUtils.GetEnvironmentVariable('PATH');
  Folder:= IncludeTrailingPathDelimiter(NewRunFolder(RunPrefix));
  TRY
    putFile(Folder + 'A', 'ls-onpath-7f3a.exe');
    Expected:= putFile(Folder + 'B', 'ls-onpath-7f3a.exe');
    setVariable('PATH', Folder + 'empty;' + Folder + 'B;' + Folder + 'A');
    Assert.AreEqual(Expected, FindProgramOnPath('ls-onpath-7f3a.exe'));
  FINALLY
    setVariable('PATH', OldPath);
    DeleteRunFolder(Folder, RunPrefix);
  END;
end;


{ An empty entry and a "." in PATH would also lead to the current folder }
procedure TTestWinEnvironmentVar.Test_FindProgramOnPath_CurrentFolderIsNotSearched;
VAR Folder, OldPath, OldFolder: string;
begin
  OldPath:= System.SysUtils.GetEnvironmentVariable('PATH');
  OldFolder:= GetCurrentDir;
  Folder:= IncludeTrailingPathDelimiter(NewRunFolder(RunPrefix));
  TRY
    putFile(Folder, 'ls-current-5e1d.exe');
    Assert.IsTrue(SetCurrentDir(Folder));
    Assert.IsTrue(FileExists('ls-current-5e1d.exe'), 'the current folder holds the program');
    Assert.AreEqual('', FindProgramOnPath('ls-current-5e1d.exe'), 'with extension');
    Assert.AreEqual('', FindProgramOnPath('ls-current-5e1d'), 'without extension');
    setVariable('PATH', '.;;.\..\' + ExtractFileName(ExcludeTrailingPathDelimiter(Folder)) + ';' + OldPath);
    Assert.AreEqual('', FindProgramOnPath('ls-current-5e1d.exe'), 'a relative and an empty entry of PATH');
  FINALLY
    setVariable('PATH', OldPath);
    SetCurrentDir(OldFolder);
    DeleteRunFolder(Folder, RunPrefix);
  END;
end;


procedure TTestWinEnvironmentVar.Test_FindProgramOnPath_NotFound;
begin
  Assert.AreEqual('', FindProgramOnPath('no such program 7f3a.exe'));
  Assert.AreEqual('', FindProgramOnPath('no such program 7f3a'), 'without extension');
  Assert.AreEqual('', FindProgramOnPath(''));
end;


{ Environment block tests }

{ ListEnvironmentVars reads the same block in another way, with the entries that start with "=" }
procedure TTestWinEnvironmentVar.Test_EnvironmentBlock_HoldsTheVariablesOfThisProcess;
VAR
  All: TStringList;
  Expected, Entry: string;
begin
  setVariable(TEST_VAR_NAME, 'a=b '#$141);
  setVariable('=Z:', 'Z:\ls test');
  All:= TStringList.Create;
  TRY
    Assert.IsTrue(ListEnvironmentVars(All));
    Assert.IsTrue(All.IndexOf(TEST_VAR_NAME + '=a=b '#$141) >= 0, 'Fixture: the variable');
    Assert.IsTrue(All.IndexOf('=Z:=Z:\ls test') >= 0, 'Fixture: the entry of the drive');
    Expected:= '';
    for Entry in All do
      Expected:= Expected + Entry + #0;
    Assert.IsTrue(Expected + #0 = EnvironmentBlock, 'each entry closed by #0, the block by one more');
  FINALLY
    FreeAndNil(All);
    setVariable('=Z:', '');
    setVariable(TEST_VAR_NAME, '');
  END;
end;


procedure TTestWinEnvironmentVar.Test_FreshEnvironmentBlock_HoldsNothingOfThisProcess;
CONST OWN_VAR = 'LIGHTSABER_TEST_FRESH';               { No test writes this one into the registry }
VAR
  Block: string;
  List: TStringList;
begin
  setVariable(OWN_VAR, 'x');
  TRY
    Block:= FreshEnvironmentBlock;
  FINALLY
    setVariable(OWN_VAR, '');
  END;
  Assert.IsTrue(Block.EndsWith(#0#0), 'the end of the block');
  List:= EnvironmentBlockToList(Block);
  TRY
    Assert.AreEqual(-1, List.IndexOfName(OWN_VAR), 'a variable that only this process has');
    Assert.AreEqual(System.SysUtils.GetEnvironmentVariable('USERPROFILE'), List.Values['USERPROFILE'], 'the user');
    Assert.IsTrue(List.IndexOfName('SystemRoot') >= 0, 'SystemRoot');
    Assert.IsTrue(List.IndexOfName('Path') >= 0, 'Path');
  FINALLY
    FreeAndNil(List);
  END;
end;


procedure TTestWinEnvironmentVar.Test_EnvironmentBlockToList;

  procedure check(CONST Expected, Block: string);
  VAR List: TStringList;
  begin
    List:= EnvironmentBlockToList(Block);
    TRY
      Assert.AreEqual(Expected, string.Join('|', List.ToStringArray));
    FINALLY
      FreeAndNil(List);
    END;
  end;

begin
  check('A=1|B=|C=x=y', '=C:=C:\Demo'#0'A=1'#0'B='#0'C=x=y'#0#0);
  check('A=1', 'A=1'#0#0'D=4'#0);                      { Nothing after the end of the block }
  check('A=1', 'A=1');
  check('', #0#0);
  check('', '');
end;


{ The memory that this process has for itself, in bytes. The block comes from Windows, so FastMM does not see it. }
function privateMemory: Int64;
VAR Counters: TProcessMemoryCounters;
begin
  Counters:= Default(TProcessMemoryCounters);
  Counters.cb:= SizeOf(Counters);
  Assert.IsTrue(GetProcessMemoryInfo(GetCurrentProcess, @Counters, SizeOf(Counters)), 'Fixture: GetProcessMemoryInfo failed');
  Result:= Counters.PagefileUsage;
end;


procedure TTestWinEnvironmentVar.Test_FreshEnvironmentBlock_LeaksNothing;
CONST ROUNDS = 300;
VAR
  Before, After: DWORD;
  MemoryBefore, Growth, BlockSize: Int64;
  i: Integer;
begin
  for i:= 1 to 20 do                                   { The first calls may open something that stays open }
    BlockSize:= Length(FreshEnvironmentBlock) * SizeOf(Char);
  Assert.IsTrue(BlockSize > 1000, 'Fixture: the block is too small to see a leak');
  MemoryBefore:= privateMemory;
  Assert.IsTrue(GetProcessHandleCount(GetCurrentProcess, Before));
  for i:= 1 to ROUNDS do
    FreshEnvironmentBlock;
  Assert.IsTrue(GetProcessHandleCount(GetCurrentProcess, After));
  Growth:= privateMemory - MemoryBefore;
  Assert.IsTrue(Integer(After) - Integer(Before) < ROUNDS div 2, IntToStr(Integer(After) - Integer(Before)) + ' handles more after ' + IntToStr(ROUNDS) + ' calls');
  Assert.IsTrue(Growth < ROUNDS * BlockSize div 2, IntToStr(Growth) + ' bytes more after ' + IntToStr(ROUNDS) + ' calls, each block has ' + IntToStr(BlockSize));
end;


initialization
  TDUnitX.RegisterTestFixture(TTestWinEnvironmentVar);
{$ENDIF}

end.
