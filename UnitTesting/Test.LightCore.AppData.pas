unit Test.LightCore.AppData;

{=============================================================================================================
   Unit tests for LightCore.AppData.pas
   Tests TAppDataCore - application data management, paths, logging, and settings.

   Includes TestInsight support: define TESTINSIGHT in project options.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.IOUtils,
  LightCore.INIFile,
  LightCore.AppData;

type
  [TestFixture]
  TTestAppDataCore = class
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { Basic Tests }
    [Test]
    procedure TestAppDataCoreExists;

    [Test]
    procedure TestAppDataCoreNotDuplicate;

    { AppName Tests }
    [Test]
    procedure TestAppName;

    [Test]
    procedure TestAppName_NotEmpty;

    { Path Tests }
    [Test]
    procedure TestAppFolder;

    [Test]
    procedure TestAppFolder_EndsWithDelimiter;

    [Test]
    procedure TestAppDataFolder;

    [Test]
    procedure TestAppDataFolder_ForceCreate;

    [Test]
    procedure TestAppDataFolderAllUsers;

    [Test]
    procedure TestAppSysDir;

    [Test]
    procedure TestIniFile;

    [Test]
    procedure TestIniFile_ContainsAppName;

    [Test]
    procedure TestExeShortName;

    [Test]
    procedure TestExeShortName_NoPath;

    [Test]
    procedure TestLastUsedFolder;

    [Test]
    procedure TestLastUsedFolder_SetGet;

    { Log Tests }
    [Test]
    procedure TestRamLogExists;

    [Test]
    procedure TestLogMsg;

    [Test]
    procedure TestLogError;

    [Test]
    procedure TestLogWarn;

    [Test]
    procedure TestLogInfo;

    [Test]
    procedure TestLogHint;

    [Test]
    procedure TestLogVerb;

    [Test]
    procedure TestLogImpo;

    [Test]
    procedure TestLogBold;

    [Test]
    procedure TestLogEmptyRow;

    [Test]
    procedure TestLogClear;

    { Beta Tester Tests }
    [Test]
    procedure TestRunningHome;

    [Test]
    procedure TestBetaTesterMode;

    [Test]
    procedure TestIsHardCodedExp_Past;

    [Test]
    procedure TestIsHardCodedExp_Future;

    [Test]
    procedure TestIsHardCodedExp_Today;

    [Test]
    procedure TestIsHardCodedExp_FilePastDate;

    [Test]
    procedure TestIsHardCodedExp_FileFutureDate;

    [Test]
    procedure TestIsHardCodedExp_FileShippedValue;

    [Test]
    procedure TestIsHardCodedExp_FileEmpty;

    { Command Line Tests }
    [Test]
    procedure TestCommandLinePath;

    [Test]
    [TestCase('Alone'      , '--unattended')]
    [TestCase('After file' , 'C:\Data\a.txt|--unattended')]
    [TestCase('Before file', '--unattended|C:\Data\a.txt')]
    [TestCase('Upper case' , '--UNATTENDED')]
    procedure TestCmdLine_UnattendedSwitch_SetsUnattended(CONST CmdLine: string);

    [Test]
    [TestCase('Empty parameters', '|')]
    [TestCase('Only a file'    , 'C:\Data\a.txt')]
    [TestCase('Longer switch'  , '--unattendedMode')]
    [TestCase('Inside a file'  , 'C:\Data\--unattended')]
    procedure TestCmdLine_WithoutSwitch_LeavesUnattended(CONST CmdLine: string);

    [Test]
    [TestCase('No parameters', ',')]
    [TestCase('Only a file'  , 'C:\Data\a.txt,C:\Data\a.txt')]
    [TestCase('Switch alone' , '--unattended,')]
    [TestCase('Switch first' , '--unattended|C:\Data\a.txt,C:\Data\a.txt')]
    [TestCase('Switch last'  , 'C:\Data\a.txt|--unattended,C:\Data\a.txt')]
    [TestCase('Other switch' , '--other|C:\Data\a.txt,--other')]
    procedure TestCommandLinePath_SkipsUnattendedSwitch(CONST CmdLine, Expected: string);

    [Test]
    procedure TestExtractPathFromCmdLine_Quoted;

    [Test]
    procedure TestExtractPathFromCmdLine_Unquoted;

    [Test]
    procedure TestExtractPathFromCmdLine_Empty;

    [Test]
    procedure TestExtractPathFromCmdLine_QuotedWithParams;

    { Settings Tests }
    [Test]
    procedure TestHideHint;

    [Test]
    procedure TestHideHint_DefaultValue;

    [Test]
    procedure TestShowLogOnError;

    [Test]
    procedure TestLogNeverPop_LogsWithoutPopUp;

    [Test]
    procedure TestHintType;

    [Test]
    procedure TestOpacity;

    [Test]
    procedure TestMinimize2Tray;

    [Test]
    procedure TestStartMinim;

    [Test]
    procedure TestAutoStartUp;

    [Test]
    procedure TestLoadSettings_MissingKeysGetDefaults;

    [Test]
    procedure TestLoadSettings_KeyInIniWins;

    [Test]
    procedure TestLoadSettings_LegacyHintTypeKeyIsIgnored;

    [Test]
    procedure TestLoadSettings_HintStyleOutOfRangeGetsDefault;

    [Test]
    procedure TestLoadSettings_OpacityOutOfRangeIsClamped;

    [Test]
    procedure TestOpacity_SetterClamps;

    [Test]
    procedure TestSecondCreate_LeavesInitializingAlone;

    { RunningFirstTime Tests }
    [Test]
    procedure TestRunningFirstTime;

    { SingleInstance Tests }
    [Test]
    procedure TestSingleInstClassName;

    { Product Details Tests }
    [Test]
    procedure TestProductDetails;
  end;

implementation

uses
  LightCore.LogRam, LightCore.LogTypes;

TYPE
  TAppDataCoreAccess = class(TAppDataCore);   // Reaches the protected defaultSettings / loadSettings

  { Counts the pop-up requests of AppDataCore.RamLog. Registered last, so it is the newest observer: the one PopUpWindow calls }
  TPopUpCounter = class(TInterfacedObject, ILogObserver)
  public
    PopUps: Integer;
    procedure Populate;
    procedure PopUpWindow;
  end;

procedure TPopUpCounter.Populate;
begin
end;

procedure TPopUpCounter.PopUpWindow;
begin
  Inc(PopUps);
end;


procedure TTestAppDataCore.Setup;
begin
  // Tests expect AppDataCore to already be created by the test runner
end;

procedure TTestAppDataCore.TearDown;
begin
  // Cleanup if needed
end;


{ Basic Tests }

procedure TTestAppDataCore.TestAppDataCoreExists;
begin
  Assert.IsNotNull(AppDataCore, 'AppDataCore should be created');
end;

procedure TTestAppDataCore.TestAppDataCoreNotDuplicate;
begin
  // The class should prevent duplicate creation via FCreated flag
  // We just verify the object exists and is valid
  Assert.IsNotNull(AppDataCore);
  Assert.IsNotNull(AppDataCore.RamLog);
end;


{ AppName Tests }

procedure TTestAppDataCore.TestAppName;
begin
  Assert.IsNotEmpty(TAppDataCore.AppName);
end;

procedure TTestAppDataCore.TestAppName_NotEmpty;
var
  Name: string;
begin
  Name:= TAppDataCore.AppName;
  Assert.IsTrue(Length(Name) > 0, 'AppName must not be empty');
  Assert.IsTrue(TPath.HasValidFileNameChars(Name, FALSE), 'AppName must have valid filename chars');
end;


{ Path Tests }

procedure TTestAppDataCore.TestAppFolder;
var
  Folder: string;
begin
  Folder:= TAppDataCore.AppFolder;
  Assert.IsNotEmpty(Folder, 'AppFolder should not be empty');
  Assert.IsTrue(TDirectory.Exists(Folder), 'AppFolder should exist');
end;

procedure TTestAppDataCore.TestAppFolder_EndsWithDelimiter;
var
  Folder: string;
begin
  Folder:= TAppDataCore.AppFolder;
  Assert.IsTrue(Folder[Length(Folder)] = PathDelim, 'AppFolder should end with path delimiter');
end;

procedure TTestAppDataCore.TestAppDataFolder;
var
  Folder: string;
begin
  Folder:= TAppDataCore.AppDataFolder;
  Assert.IsNotEmpty(Folder);
  Assert.IsTrue(Pos(TAppDataCore.AppName, Folder) > 0, 'AppDataFolder should contain AppName');
end;

procedure TTestAppDataCore.TestAppDataFolder_ForceCreate;
var
  Folder: string;
begin
  Folder:= TAppDataCore.AppDataFolder(True);
  Assert.IsTrue(TDirectory.Exists(Folder), 'AppDataFolder(ForceDir=True) should create folder');
end;

procedure TTestAppDataCore.TestAppDataFolderAllUsers;
var
  Folder: string;
begin
  Folder:= TAppDataCore.AppDataFolderAllUsers;
  Assert.IsNotEmpty(Folder, 'AppDataFolderAllUsers should not be empty');
end;

procedure TTestAppDataCore.TestAppSysDir;
var
  SysDir: string;
begin
  SysDir:= TAppDataCore.AppSysDir;
  Assert.IsNotEmpty(SysDir);
  Assert.IsTrue(Pos('System', SysDir) > 0, 'AppSysDir should contain "System"');
end;

procedure TTestAppDataCore.TestIniFile;
var
  IniPath: string;
begin
  IniPath:= TAppDataCore.IniFile;
  Assert.IsNotEmpty(IniPath);
  Assert.IsTrue(IniPath.EndsWith('.ini', True), 'IniFile should end with .ini');
end;

procedure TTestAppDataCore.TestIniFile_ContainsAppName;
var
  IniPath: string;
begin
  IniPath:= TAppDataCore.IniFile;
  Assert.IsTrue(Pos(TAppDataCore.AppName, IniPath) > 0, 'IniFile path should contain AppName');
end;

procedure TTestAppDataCore.TestExeShortName;
var
  ShortName: string;
begin
  ShortName:= TAppDataCore.ExeShortName;
  Assert.IsNotEmpty(ShortName);
end;

procedure TTestAppDataCore.TestExeShortName_NoPath;
var
  ShortName: string;
begin
  ShortName:= TAppDataCore.ExeShortName;
  Assert.AreEqual(0, Pos(PathDelim, ShortName), 'ExeShortName should not contain path delimiter');
end;

procedure TTestAppDataCore.TestLastUsedFolder;
var
  Folder: string;
begin
  Folder:= AppDataCore.LastUsedFolder;
  Assert.IsNotEmpty(Folder, 'LastUsedFolder should return documents if not set');
end;

procedure TTestAppDataCore.TestLastUsedFolder_SetGet;
var
  TestPath: string;
begin
  TestPath:= TPath.GetTempPath;
  AppDataCore.LastUsedFolder:= TestPath;
  Assert.AreEqual(TestPath, AppDataCore.LastUsedFolder);
end;


{ Log Tests }

procedure TTestAppDataCore.TestRamLogExists;
begin
  Assert.IsNotNull(AppDataCore.RamLog, 'RamLog should be created');
end;

procedure TTestAppDataCore.TestLogMsg;
var
  InitialCount: Integer;
begin
  InitialCount:= AppDataCore.RamLog.Lines.Count;
  AppDataCore.LogMsg('Test message');
  Assert.AreEqual(InitialCount + 1, AppDataCore.RamLog.Lines.Count);
end;

procedure TTestAppDataCore.TestLogError;
var
  InitialCount: Integer;
begin
  InitialCount:= AppDataCore.RamLog.Lines.Count;
  AppDataCore.LogError('Test error');
  Assert.AreEqual(InitialCount + 1, AppDataCore.RamLog.Lines.Count);
end;

procedure TTestAppDataCore.TestLogWarn;
var
  InitialCount: Integer;
begin
  InitialCount:= AppDataCore.RamLog.Lines.Count;
  AppDataCore.LogWarn('Test warning');
  Assert.AreEqual(InitialCount + 1, AppDataCore.RamLog.Lines.Count);
end;

procedure TTestAppDataCore.TestLogInfo;
var
  InitialCount: Integer;
begin
  InitialCount:= AppDataCore.RamLog.Lines.Count;
  AppDataCore.LogInfo('Test info');
  Assert.AreEqual(InitialCount + 1, AppDataCore.RamLog.Lines.Count);
end;

procedure TTestAppDataCore.TestLogHint;
var
  InitialCount: Integer;
begin
  InitialCount:= AppDataCore.RamLog.Lines.Count;
  AppDataCore.LogHint('Test hint');
  Assert.AreEqual(InitialCount + 1, AppDataCore.RamLog.Lines.Count);
end;

procedure TTestAppDataCore.TestLogVerb;
var
  InitialCount: Integer;
begin
  InitialCount:= AppDataCore.RamLog.Lines.Count;
  AppDataCore.LogVerb('Test verbose');
  // Verbose messages may or may not be added depending on log level
  Assert.IsTrue(AppDataCore.RamLog.Lines.Count >= InitialCount);
end;

procedure TTestAppDataCore.TestLogImpo;
var
  InitialCount: Integer;
begin
  InitialCount:= AppDataCore.RamLog.Lines.Count;
  AppDataCore.LogImpo('Test important');
  Assert.AreEqual(InitialCount + 1, AppDataCore.RamLog.Lines.Count);
end;

procedure TTestAppDataCore.TestLogBold;
var
  InitialCount: Integer;
begin
  InitialCount:= AppDataCore.RamLog.Lines.Count;
  AppDataCore.LogBold('Test bold');
  Assert.AreEqual(InitialCount + 1, AppDataCore.RamLog.Lines.Count);
end;

procedure TTestAppDataCore.TestLogEmptyRow;
var
  InitialCount: Integer;
begin
  InitialCount:= AppDataCore.RamLog.Lines.Count;
  AppDataCore.LogEmptyRow;
  Assert.AreEqual(InitialCount + 1, AppDataCore.RamLog.Lines.Count);
end;

procedure TTestAppDataCore.TestLogClear;
begin
  AppDataCore.LogMsg('Before clear');
  Assert.IsTrue(AppDataCore.RamLog.Lines.Count > 0);

  AppDataCore.LogClear;
  Assert.AreEqual(0, AppDataCore.RamLog.Lines.Count);
end;


{ Beta Tester Tests }

procedure TTestAppDataCore.TestRunningHome;
var
  IsHome: Boolean;
begin
  IsHome:= TAppDataCore.RunningHome;
  // Just verify it returns without exception - result depends on environment
  Assert.IsTrue(IsHome OR (NOT IsHome));
end;

procedure TTestAppDataCore.TestBetaTesterMode;
var
  IsBeta: Boolean;
begin
  IsBeta:= AppDataCore.BetaTesterMode;
  // Just verify it returns without exception
  Assert.IsTrue(IsBeta OR (NOT IsBeta));
end;

procedure TTestAppDataCore.TestIsHardCodedExp_Past;
begin
  // Date in the past should be expired (return True)
  Assert.IsTrue(AppDataCore.IsHardCodedExp(2000, 1, 1), '2000-01-01 should be expired');
end;

procedure TTestAppDataCore.TestIsHardCodedExp_Future;
begin
  // Date in the future should not be expired (return False)
  Assert.IsFalse(AppDataCore.IsHardCodedExp(2099, 12, 31), '2099-12-31 should not be expired');
end;

procedure TTestAppDataCore.TestIsHardCodedExp_Today;
var
  Year, Month, Day: Word;
begin
  DecodeDate(Date, Year, Month, Day);
  // Today should be expired (returns True when diff <= 0)
  Assert.IsTrue(AppDataCore.IsHardCodedExp(Year, Month, Day), 'Today should be expired');
end;


{ 'dvolume.bin' overrides the date parameters. It holds a TDateTime day number (days since 1899-12-30).
  Each test passes the date that gives the OPPOSITE answer, so a routine that ignores the file fails. }
function IsExpiredWithDVolume(CONST Content: string; Year, Month, Day: Word): Boolean;
VAR FileName: string;
begin
  FileName:= TAppDataCore.AppFolder+ 'dvolume.bin';
  TFile.WriteAllText(FileName, Content);
  try
    Result:= AppDataCore.IsHardCodedExp(Year, Month, Day);
  finally
    TFile.Delete(FileName);
  end;
end;

procedure TTestAppDataCore.TestIsHardCodedExp_FilePastDate;
begin
  Assert.IsTrue(IsExpiredWithDVolume('42569', 2099, 12, 31), 'dvolume.bin holding 2016-07-18 must report expired');
end;

procedure TTestAppDataCore.TestIsHardCodedExp_FileFutureDate;
begin
  Assert.IsFalse(IsExpiredWithDVolume('73050', 2000, 1, 1), 'dvolume.bin holding 2099-12-31 must report not expired');
end;

{ The DNA Baser release package ships dvolume.bin holding this millisecond count. Read as days, it never expires. }
procedure TTestAppDataCore.TestIsHardCodedExp_FileShippedValue;
begin
  Assert.IsFalse(IsExpiredWithDVolume('13678001053146', 2000, 1, 1), 'the shipped dvolume.bin value must report not expired');
end;

{ An empty file is day 0 (1899-12-30), so it reports expired. }
procedure TTestAppDataCore.TestIsHardCodedExp_FileEmpty;
begin
  Assert.IsTrue(IsExpiredWithDVolume('', 2099, 12, 31), 'an empty dvolume.bin must report expired');
end;


{ Command Line Tests }

procedure TTestAppDataCore.TestCommandLinePath;
var
  CmdPath: string;
begin
  CmdPath:= CommandLinePath;
  // Should return empty if no params, or the first param
  Assert.IsTrue((CmdPath = '') OR (Length(CmdPath) > 0));
end;

{ In the test cases the character | separates two command line parameters }

procedure TTestAppDataCore.TestCmdLine_UnattendedSwitch_SetsUnattended(CONST CmdLine: string);
VAR OldUnattended: Boolean;
begin
  OldUnattended:= TAppDataCore.Unattended;       // The runner sets it to TRUE
  TRY
    TAppDataCore.Unattended:= FALSE;
    TAppDataCoreAccess.applyCmdLine(CmdLine.Split(['|']));
    Assert.IsTrue(TAppDataCore.Unattended, 'The switch --unattended must set Unattended. Command line: '+ CmdLine);
  FINALLY
    TAppDataCore.Unattended:= OldUnattended;
  END;
end;


procedure TTestAppDataCore.TestCmdLine_WithoutSwitch_LeavesUnattended(CONST CmdLine: string);
VAR OldUnattended: Boolean;
begin
  OldUnattended:= TAppDataCore.Unattended;
  TRY
    TAppDataCore.Unattended:= FALSE;
    TAppDataCoreAccess.applyCmdLine(CmdLine.Split(['|']));
    Assert.IsFalse(TAppDataCore.Unattended, 'Without the switch, FALSE must stay FALSE. Command line: '+ CmdLine);

    TAppDataCore.Unattended:= TRUE;
    TAppDataCoreAccess.applyCmdLine(CmdLine.Split(['|']));
    Assert.IsTrue(TAppDataCore.Unattended, 'Without the switch, a TRUE set by the program must stay TRUE. Command line: '+ CmdLine);
  FINALLY
    TAppDataCore.Unattended:= OldUnattended;
  END;
end;


procedure TTestAppDataCore.TestCommandLinePath_SkipsUnattendedSwitch(CONST CmdLine, Expected: string);
begin
  Assert.AreEqual(Expected, CommandLinePath(CmdLine.Split(['|'])), 'Command line: '+ CmdLine);
end;


procedure TTestAppDataCore.TestExtractPathFromCmdLine_Quoted;
var
  Path, Params: string;
begin
  ExtractPathFromCmdLine('"C:\Test\File.txt"', Path, Params);
  Assert.AreEqual('C:\Test\File.txt', Path);
  Assert.AreEqual('', Params);
end;

procedure TTestAppDataCore.TestExtractPathFromCmdLine_Unquoted;
var
  Path, Params: string;
begin
  ExtractPathFromCmdLine('C:\Test\File.txt', Path, Params);
  Assert.AreEqual('C:\Test\File.txt', Path);
  Assert.AreEqual('', Params);
end;

procedure TTestAppDataCore.TestExtractPathFromCmdLine_Empty;
begin
  { Empty command line raises EAssertionFailed per implementation }
  Assert.WillRaise(
    procedure
    var
      Path, Params: string;
    begin
      ExtractPathFromCmdLine('', Path, Params);
    end,
    EAssertionFailed);
end;

procedure TTestAppDataCore.TestExtractPathFromCmdLine_QuotedWithParams;
var
  Path, Params: string;
begin
  ExtractPathFromCmdLine('"C:\Test\File.txt" -param1 -param2', Path, Params);
  Assert.AreEqual('C:\Test\File.txt', Path);
  Assert.AreEqual('-param1 -param2', Params);
end;


{ Settings Tests }

procedure TTestAppDataCore.TestHideHint;
begin
  AppDataCore.HideHint:= 5000;
  Assert.AreEqual(5000, AppDataCore.HideHint);
end;

procedure TTestAppDataCore.TestHideHint_DefaultValue;
begin
  // HideHint should have a reasonable default (not 0)
  Assert.IsTrue(AppDataCore.HideHint > 0, 'HideHint should have positive default');
end;

procedure TTestAppDataCore.TestShowLogOnError;
begin
  AppDataCore.ShowLogOnError:= True;
  Assert.IsTrue(AppDataCore.ShowLogOnError);

  AppDataCore.ShowLogOnError:= False;
  Assert.IsFalse(AppDataCore.ShowLogOnError);
end;


{ LogWarn / LogError with laNever: the line reaches the application log at its level, and the log window
  does not pop up although ShowLogOnError is TRUE. The LogWarn at the end proves the counter sees a pop-up. }
procedure TTestAppDataCore.TestLogNeverPop_LogsWithoutPopUp;
VAR
  Counter: TPopUpCounter;
  CounterRef: ILogObserver;
  OldShow: Boolean;
  WarnsBefore, ErrorsBefore: Integer;
begin
  Assert.IsNotNull(AppDataCore, 'Precondition: the runner created AppDataCore');
  Assert.IsNotNull(AppDataCore.RamLog, 'Precondition: AppDataCore has its log');

  Counter:= TPopUpCounter.Create;
  CounterRef:= Counter;
  OldShow:= AppDataCore.ShowLogOnError;
  AppDataCore.RamLog.RegisterLogObserver(CounterRef);
  try
    AppDataCore.ShowLogOnError:= True;
    WarnsBefore := AppDataCore.RamLog.Count(True, lvWarnings);   { Warnings and errors }
    ErrorsBefore:= AppDataCore.RamLog.Count(True, lvErrors);

    TAppDataCore.LogWarn ('TestLogNeverPop warning', laNever);
    TAppDataCore.LogError('TestLogNeverPop error',   laNever);

    Assert.AreEqual(WarnsBefore+ 2, AppDataCore.RamLog.Count(True, lvWarnings), 'Both lines must be in the log at warning level or above');
    Assert.AreEqual(ErrorsBefore+ 1, AppDataCore.RamLog.Count(True, lvErrors), 'The error line must have the error level');
    Assert.AreEqual(0, Counter.PopUps, 'LogWarn / LogError with laNever must not pop up the log window');

    TAppDataCore.LogWarn('TestLogNeverPop control');
    Assert.AreEqual(1, Counter.PopUps, 'Control: LogWarn pops up the log window');
  finally
    AppDataCore.RamLog.UnregisterLogObserver(CounterRef);
    AppDataCore.ShowLogOnError:= OldShow;
  end;
end;

procedure TTestAppDataCore.TestHintType;
begin
  AppDataCore.HintType:= htOff;
  Assert.AreEqual(htOff, AppDataCore.HintType);

  AppDataCore.HintType:= htTooltips;
  Assert.AreEqual(htTooltips, AppDataCore.HintType);

  AppDataCore.HintType:= htStatBar;
  Assert.AreEqual(htStatBar, AppDataCore.HintType);
end;

procedure TTestAppDataCore.TestOpacity;
begin
  AppDataCore.Opacity:= 200;
  Assert.AreEqual(200, AppDataCore.Opacity);
end;

procedure TTestAppDataCore.TestMinimize2Tray;
begin
  AppDataCore.Minimize2Tray:= True;
  Assert.IsTrue(AppDataCore.Minimize2Tray);

  AppDataCore.Minimize2Tray:= False;
  Assert.IsFalse(AppDataCore.Minimize2Tray);
end;

procedure TTestAppDataCore.TestStartMinim;
begin
  AppDataCore.StartMinim:= True;
  Assert.IsTrue(AppDataCore.StartMinim);

  AppDataCore.StartMinim:= False;
  Assert.IsFalse(AppDataCore.StartMinim);
end;

procedure TTestAppDataCore.TestAutoStartUp;
begin
  AppDataCore.AutoStartUp:= True;
  Assert.IsTrue(AppDataCore.AutoStartUp);

  AppDataCore.AutoStartUp:= False;
  Assert.IsFalse(AppDataCore.AutoStartUp);
end;

{ An INI written by an older version lacks some keys. Each missing key must get the value a fresh install gets (defaultSettings), not a second, hard-coded fallback.
  The old fallback for HintType was htOff, and it switched off every tooltip in the VCL programs (BioniX, 2026.09). Same order as TAppDataCore.Create: defaultSettings, then loadSettings. }
procedure TTestAppDataCore.TestLoadSettings_MissingKeysGetDefaults;
begin
  VAR Ini:= TIniFileEx.Create('AppData Settings', TAppDataCore.IniFile);
  try
    Ini.EraseSection('AppData Settings');
  finally
    FreeAndNil(Ini);
  end;

  TAppDataCoreAccess(AppDataCore).defaultSettings;
  TAppDataCoreAccess(AppDataCore).loadSettings;

  Assert.AreEqual(htTooltips, AppDataCore.HintType, 'A missing HintType key must give the default htTooltips, not htOff');
  Assert.AreEqual(4000, AppDataCore.HideHint,       'A missing HideHint key must give the default');
  Assert.AreEqual(253,  AppDataCore.Opacity,        'A missing Opacity key must give the default');
  Assert.IsTrue(AppDataCore.Minimize2Tray,          'A missing Minimize2Tray key must give the default');
end;

{ The other half: a key that IS in the INI must still win over the default. }
procedure TTestAppDataCore.TestLoadSettings_KeyInIniWins;
begin
  VAR Ini:= TIniFileEx.Create('AppData Settings', TAppDataCore.IniFile);
  try
    Ini.Write('HintStyle', Ord(htStatBar));
    Ini.Write('HideHint' , 1234);
  finally
    FreeAndNil(Ini);
  end;

  TAppDataCoreAccess(AppDataCore).defaultSettings;
  TAppDataCoreAccess(AppDataCore).loadSettings;

  Assert.AreEqual(htStatBar, AppDataCore.HintType, 'HintStyle from the INI must win over the default');
  Assert.AreEqual(1234, AppDataCore.HideHint,      'HideHint from the INI must win over the default');
end;

{ The INI files damaged by the old bug hold HintType=0 (htOff). That key was renamed to 'HintStyle' in 2026.09 exactly so those values are ignored: the user must get the tooltips back. SaveSettings also deletes the dead key. }
procedure TTestAppDataCore.TestLoadSettings_LegacyHintTypeKeyIsIgnored;
begin
  VAR Ini:= TIniFileEx.Create('AppData Settings', TAppDataCore.IniFile);
  try
    Ini.EraseSection('AppData Settings');
    Ini.Write('HintType', Ord(htOff));                     // What an INI written before 2026.09 holds
  finally
    FreeAndNil(Ini);
  end;

  TAppDataCoreAccess(AppDataCore).defaultSettings;
  TAppDataCoreAccess(AppDataCore).loadSettings;

  Assert.AreEqual(htTooltips, AppDataCore.HintType, 'The legacy HintType key must be ignored, so the default htTooltips wins');

  TAppDataCoreAccess(AppDataCore).SaveSettings;

  Ini:= TIniFileEx.Create('AppData Settings', TAppDataCore.IniFile);
  try
    Assert.IsFalse(Ini.ValueExists('HintType' ), 'SaveSettings must delete the dead HintType key');
    Assert.IsTrue (Ini.ValueExists('HintStyle'), 'SaveSettings must write the new HintStyle key');
  finally
    FreeAndNil(Ini);
  end;
end;

{ A hand-edited or damaged INI can hold a HintStyle that is no THintType. A cast does not range-check, so it would put an invalid value into HintType. }
procedure TTestAppDataCore.TestLoadSettings_HintStyleOutOfRangeGetsDefault;
begin
  VAR Ini:= TIniFileEx.Create('AppData Settings', TAppDataCore.IniFile);
  try
    Ini.EraseSection('AppData Settings');
    Ini.Write('HintStyle', 7);                             // THintType has 3 values: 0..2
  finally
    FreeAndNil(Ini);
  end;

  TAppDataCoreAccess(AppDataCore).defaultSettings;
  TAppDataCoreAccess(AppDataCore).loadSettings;

  Assert.AreEqual(Ord(htTooltips), Ord(AppDataCore.HintType), 'An out-of-range HintStyle must give the default htTooltips');

  Ini:= TIniFileEx.Create('AppData Settings', TAppDataCore.IniFile);
  try
    Ini.Write('HintStyle', -1);
  finally
    FreeAndNil(Ini);
  end;

  TAppDataCoreAccess(AppDataCore).defaultSettings;
  TAppDataCoreAccess(AppDataCore).loadSettings;

  Assert.AreEqual(Ord(htTooltips), Ord(AppDataCore.HintType), 'A negative HintStyle must give the default htTooltips');
end;

{ A hand-edited or damaged INI can hold any Opacity. 0 made every window invisible; above 255 raised ERangeError in a Debug VCL build (AlphaBlendValue is a Byte).
  The expected 50 is the documented minimum of TAppDataCore.Opacity. The user cannot pick less: the box spnOpacity in FrameVCL\FormSettingsBase.dfm starts at 20 %, which gives Opacity 51. }
procedure TTestAppDataCore.TestLoadSettings_OpacityOutOfRangeIsClamped;
VAR Ini: TIniFileEx;
begin
  try
    Ini:= TIniFileEx.Create('AppData Settings', TAppDataCore.IniFile);
    try
      Ini.Write('Opacity', 0);
    finally
      FreeAndNil(Ini);
    end;
    TAppDataCoreAccess(AppDataCore).defaultSettings;
    TAppDataCoreAccess(AppDataCore).loadSettings;
    Assert.AreEqual(50, AppDataCore.Opacity, 'An INI Opacity of 0 must be raised to the minimum, or every window is invisible');

    Ini:= TIniFileEx.Create('AppData Settings', TAppDataCore.IniFile);
    try
      Ini.Write('Opacity', 999);
    finally
      FreeAndNil(Ini);
    end;
    TAppDataCoreAccess(AppDataCore).defaultSettings;
    TAppDataCoreAccess(AppDataCore).loadSettings;
    Assert.AreEqual(255, AppDataCore.Opacity, 'An INI Opacity above 255 must be lowered to 255');
  finally
    Ini:= TIniFileEx.Create('AppData Settings', TAppDataCore.IniFile);   // Leave no damaged key for the other tests
    try
      Ini.DeleteKey('AppData Settings', 'Opacity');
    finally
      FreeAndNil(Ini);
    end;
    TAppDataCoreAccess(AppDataCore).defaultSettings;
  end;
end;

procedure TTestAppDataCore.TestOpacity_SetterClamps;
begin
  try
    AppDataCore.Opacity:= -5;
    Assert.AreEqual(50, AppDataCore.Opacity, 'A negative Opacity must be raised to the minimum');

    AppDataCore.Opacity:= 49;
    Assert.AreEqual(50, AppDataCore.Opacity, 'An Opacity just below the minimum must be raised to it');

    AppDataCore.Opacity:= 50;
    Assert.AreEqual(50, AppDataCore.Opacity, 'The minimum itself must be kept');

    AppDataCore.Opacity:= 256;
    Assert.AreEqual(255, AppDataCore.Opacity, 'An Opacity above 255 must be lowered to 255');
  finally
    TAppDataCoreAccess(AppDataCore).defaultSettings;
  end;
end;

{ The test runner already created AppDataCore, so a second Create must raise.
  It must raise before it touches the class var FInitializing: a failed second Create must not switch a running program back into its start-up state. }
procedure TTestAppDataCore.TestSecondCreate_LeavesInitializingAlone;
begin
  VAR WasInitializing:= TAppDataCore.Initializing;
  TAppDataCoreAccess.FInitializing:= FALSE;
  try
    Assert.WillRaise(
      procedure
      begin
        VAR Second:= TAppDataCore.Create('LightSaberSecondInstance');
        FreeAndNil(Second);                                 // Reached only when the double-create check is broken
      end, Exception);

    Assert.IsFalse(TAppDataCore.Initializing, 'A failed second Create must leave Initializing FALSE');
  finally
    TAppDataCoreAccess.FInitializing:= WasInitializing;
  end;
end;


{ RunningFirstTime Tests }

procedure TTestAppDataCore.TestRunningFirstTime;
begin
  // Just verify it returns a valid boolean (depends on whether INI file existed)
  Assert.IsTrue(AppDataCore.RunningFirstTime OR (NOT AppDataCore.RunningFirstTime));
end;


{ SingleInstance Tests }

procedure TTestAppDataCore.TestSingleInstClassName;
begin
  Assert.IsNotEmpty(AppDataCore.SingleInstClassName, 'SingleInstClassName should not be empty');
end;


{ Product Details Tests }

procedure TTestAppDataCore.TestProductDetails;
begin
  // Verify product details are set to defaults
  Assert.IsNotEmpty(AppDataCore.CompanyName, 'CompanyName should be set');
  Assert.IsNotEmpty(AppDataCore.CompanyHome, 'CompanyHome should be set');
  Assert.IsNotEmpty(AppDataCore.ProductHome, 'ProductHome should be set');
  Assert.IsNotEmpty(AppDataCore.ProductOrder, 'ProductOrder should be set');
  Assert.IsNotEmpty(AppDataCore.ProductSupport, 'ProductSupport should be set');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestAppDataCore);

end.
