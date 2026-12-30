unit Test.LightCore.Win.Shell;

{=============================================================================================================
   Unit tests for LightCore.Win.Shell.pas
   Tests Windows Shell utility functions for file associations, shortcuts and the uninstaller entry.

   Note: Many functions modify system state (registry, shortcuts) and cannot be fully tested without
   side effects. Tests focus on parameter validation and read-only operations where possible.

   The AssociationReset and context menu tests write to the registry, but only under HKEY_CURRENT_USER\Software\Classes,
   and only under key names that exist for this test (the 'lstest195' and 'lstest_t28' extensions and TestGuidStr).
   AddContextMenu and RemoveContextMenu work through HKEY_CLASSES_ROOT.
   A key CREATED there lands in HKEY_LOCAL_MACHINE\Software\Classes,
   but a value written to a key that already exists under HKEY_CURRENT_USER\Software\Classes stays there (https://learn.microsoft.com/en-us/windows/win32/sysinfo/hkey-classes-root-key).
   So each test first creates, under HKEY_CURRENT_USER, every key the routine opens, and the routine only writes values.
   The tests named '_MappedRoot' go further: RegOverridePredefKey maps HKEY_CLASSES_ROOT, for this process only, to the test key
   HKEY_CURRENT_USER\Software\Classes\lstest_t28_hkcr (https://learn.microsoft.com/en-us/windows/win32/api/winreg/nf-winreg-regoverridepredefkey).
   There the routine may create keys, and a key created in the wrong place lands below that test key, where the test sees it and TearDown deletes it.
   The mapping is undone right after the call, and again in TearDown.
   Not tested, because each writes to a fixed real place that the caller cannot choose:
     DeleteStartMenuShortcut (the Start menu), AssociateSelf_ShellMenu (the menu of every file, '*\Shell'),
     RestoreOriginalSCF_Association (the real '.scf' association), RemoveShowDesktopFile and RestoreShowDesktopFile (the real Quick Launch folder).
=============================================================================================================}

interface
{$IFDEF MSWINDOWS}

{$IFOPT C-}
  {$MESSAGE FATAL 'Test.LightCore.Win.Shell needs assertions compiled in. Without them its tests really write file associations, shortcuts and uninstall entries, and one tries to delete HKEY_CURRENT_USER\Software\Classes with all its sub-keys.'}
{$ENDIF}

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  Winapi.ActiveX,
  LightCore.Win.Shell;

type
  [TestFixture]
  TTestShell = class
  private
    FTestDir: string;
    FTestLnkFile: string;
    FOwnedKeys: TStringList;   { Keys under HKCU\Software\Classes that did not exist when the test began. TearDown deletes exactly these. }
    FRootMapped: Boolean;      { TRUE while HKEY_CLASSES_ROOT is mapped to the test key MappedRoot }
    procedure claimKey(CONST Key: string);
    procedure createKey(CONST Key, DefaultValue: string);
    procedure deleteOwnedKeys;
    procedure mapClassesRoot;
    procedure unmapClassesRoot;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { Link tests. A fake answers for Windows. Only the last test asks the real one. No link is opened }
    [Test] procedure Test_HasLinkHandler_NoProgram;
    [Test] procedure Test_HasLinkHandler_AppPackage_NameButNoExe;
    [Test] procedure Test_HasLinkHandler_ExeIsThere;
    [Test] procedure Test_HasLinkHandler_ExeIsGone;
    [Test] procedure Test_HasLinkHandler_OtherFault_IsTrue;
    [Test] procedure Test_HasLinkHandler_AsksForTheScheme;
    [Test] procedure Test_AskWindows_HttpsHasAProgram_AMadeUpSchemeHasNone;

    { File Association tests }
    [Test]
    procedure Test_AssociateWith_EmptyExtension;

    [Test]
    procedure Test_AssociateWith_InvalidExtension_NoDot;

    [Test]
    procedure Test_AssociateWith_InvalidExtension_Wildcard;

    [Test]
    procedure Test_AssociationReset_EmptyExtension;

    [Test]
    procedure Test_AssociationReset_InvalidExtension_NoDot;

    [Test]
    procedure Test_AssociationReset_RemovesOnlyWhatAssociateWithWrote;

    [Test]
    procedure Test_AssociationReset_LeavesNoEmptyKey;

    [Test]
    procedure Test_AssociationReset_ValueOfOtherProgram_Kept;

    [Test]
    procedure Test_AssociationReset_OtherFileType_Kept;

    [Test]
    procedure Test_AssociationReset_OtherProgram_Kept;

    { Shortcut tests }
    [Test]
    procedure Test_CreateShortcutEx_EmptyName;

    [Test]
    procedure Test_CreateShortcutEx_EmptyTarget;

    [Test]
    procedure Test_ExtractPathFromLnkFile_EmptyPath;

    [Test]
    procedure Test_ExtractPathFromLnkFile_InvalidPath;

    [Test]
    procedure Test_CreateShortcut_SendTo_EmptyName;

    [Test]
    procedure Test_CreateShortcut_WritesTheTarget;

    [Test]
    procedure Test_CreateShortcut_FolderMissing_IsLogged;

    [Test]
    procedure Test_DeleteDesktopShortcut_EmptyName;

    [Test]
    procedure Test_DeleteStartMenuShortcut_EmptyName;

    { Installer tests }
    [Test]
    procedure Test_AddUninstaller_EmptyPath;

    [Test]
    procedure Test_AddUninstaller_EmptyProductName;

    { Context menu tests }
    [Test]
    procedure Test_AddContextMenu_String_WritesCommand;

    [Test]
    procedure Test_AddContextMenu_String_UnknownExtension_ReturnsFalse;

    [Test]
    procedure Test_AddContextMenu_Guid_WritesHandlerAndClsid;

    [Test]
    procedure Test_AddContextMenu_Guid_UnknownExtension_WritesNothing;

    [Test]
    procedure Test_RemoveContextMenu_DeletesHandlerAndClsid;

    [Test]
    procedure Test_RemoveContextMenu_UnknownExtension_KeepsClsid;

    { Context menu tests with HKEY_CLASSES_ROOT mapped to a test key }
    [Test]
    procedure Test_AddContextMenu_String_NoShellKey_MappedRoot;

    [Test]
    procedure Test_AddContextMenu_String_FirstUse_MappedRoot;

    [Test]
    procedure Test_AddContextMenu_Guid_MissingTypeKey_MappedRoot;

    [Test]
    procedure Test_AddContextMenu_Guid_EmptyType_MappedRoot;

    [Test]
    procedure Test_AddContextMenu_Guid_FirstUse_MappedRoot;
  end;
{$ENDIF}

implementation
{$IFDEF MSWINDOWS}

USES
  Winapi.Windows,
  Winapi.ShlObj,
  System.Win.Registry,
  LightCore.AppData, LightCore.LogTypes, LightCore.Win.IO,
  Test.RunFolder;

CONST
  RunPrefix = 'TestLcWinShell';

  { Registry names that exist only for these tests. Every key path below is relative to ClassesPath. }
  ClassesPath = '\Software\Classes\';
  CtxExt      = '.lstest_t28_ctxmenu';
  CtxType     = 'lstest_t28_ctxmenu_file';
  MissingExt  = '.lstest_t28_missing';
  AssocExt    = '.lstest195';
  AssocType   = 'lstest195_file';                    { The name that AssociateWith gives to the file type of AssocExt }
  TestCommand = 'LightSaberTestT28';
  TestGuidStr = '{5B1D0C7E-2F8A-4E61-9C3B-7A2D4E8F1B06}';
  ClsidKey    = 'CLSID\' + TestGuidStr;              { A Win32 process sees HKCU\Software\Classes\Wow6432Node\CLSID here (WOW64 redirection) }
  TestDllPath = 'C:\lstest_t28\NoSuchShellExt.dll';  { Only a string written to the registry. No such file exists. }
  MappedRoot  = 'lstest_t28_hkcr';                   { HKEY_CLASSES_ROOT is mapped to HKCU\Software\Classes\MappedRoot during a '_MappedRoot' test }


{ TRUE only for the top-level test keys. The guard keeps a recursive delete away from any other key under HKCU\Software\Classes. }
function isTestKey(CONST Key: string): Boolean;
begin
  Result:= (Key = CtxExt) OR (Key = CtxType) OR (Key = MissingExt) OR (Key = AssocExt) OR (Key = AssocType) OR (Key = ClsidKey) OR (Key = MappedRoot);
end;


function keyExistsIn(RootKey: HKEY; CONST Key: string): Boolean;
VAR Reg: TRegistry;
begin
  Reg:= TRegistry.Create(KEY_READ);
  TRY
    Reg.RootKey:= RootKey;
    if RootKey = HKEY_CLASSES_ROOT
    then Result:= Reg.KeyExists('\'+ Key)
    else Result:= Reg.KeyExists(ClassesPath + Key);
  FINALLY
    FreeAndNil(Reg);
  END;
end;


function hkcuKeyExists(CONST Key: string): Boolean;
begin
  Result:= keyExistsIn(HKEY_CURRENT_USER, Key);
end;


{ Reads a string value from HKCU\Software\Classes, never from the merged HKCR view, so a value that landed elsewhere is not found }
function readHkcuString(CONST Key, ValueName: string): string;
VAR Reg: TRegistry;
begin
  Reg:= TRegistry.Create(KEY_READ);
  TRY
    Reg.RootKey:= HKEY_CURRENT_USER;
    Assert.IsTrue(Reg.OpenKeyReadOnly(ClassesPath + Key), 'Cannot open HKCU'+ ClassesPath + Key);
    Result:= Reg.ReadString(ValueName);
  FINALLY
    FreeAndNil(Reg);
  END;
end;


{ Fails when the key already exists, in HKCU or in the merged HKCR view (which includes HKLM), so a test never overwrites a key it did not make }
procedure TTestShell.claimKey(CONST Key: string);
begin
  Assert.IsTrue(isTestKey(Key), 'Not a test key: '+ Key);
  Assert.IsFalse(hkcuKeyExists(Key), 'The test key already exists in HKCU'+ ClassesPath + Key +'. Remove it by hand, then run again.');
  Assert.IsFalse(keyExistsIn(HKEY_CLASSES_ROOT, Key), 'The test key already exists in HKEY_CLASSES_ROOT\'+ Key +'. Remove it by hand, then run again.');
  FOwnedKeys.Add(Key);
end;


{ Creates Key (and its parents) under HKCU\Software\Classes. Key must lie below a claimed key. }
procedure TTestShell.createKey(CONST Key, DefaultValue: string);
VAR
  Reg: TRegistry;
  Top: string;
begin
  if Copy(Key, 1, Length(ClsidKey)) = ClsidKey
  then Top:= ClsidKey
  else
    if Pos('\', Key) > 0
    then Top:= Copy(Key, 1, Pos('\', Key) - 1)
    else Top:= Key;
  Assert.IsTrue(FOwnedKeys.IndexOf(Top) >= 0, 'createKey: '+ Key +' is not below a key this test claimed');

  Reg:= TRegistry.Create;
  TRY
    Reg.RootKey:= HKEY_CURRENT_USER;
    Assert.IsTrue(Reg.OpenKey(ClassesPath + Key, TRUE), 'Cannot create HKCU'+ ClassesPath + Key);
    if DefaultValue <> ''
    then Reg.WriteString('', DefaultValue);
  FINALLY
    FreeAndNil(Reg);
  END;
end;


procedure TTestShell.deleteOwnedKeys;
VAR Reg: TRegistry;
begin
  Reg:= TRegistry.Create;
  TRY
    Reg.RootKey:= HKEY_CURRENT_USER;
    for VAR Key in FOwnedKeys do
     begin
       Assert.IsTrue(isTestKey(Key), 'deleteOwnedKeys refuses to delete '+ Key);
       if Reg.KeyExists(ClassesPath + Key)
       then Assert.IsTrue(Reg.DeleteKey(ClassesPath + Key), 'Cannot delete HKCU'+ ClassesPath + Key);
     end;
    FOwnedKeys.Clear;
  FINALLY
    FreeAndNil(Reg);
  END;
end;


{ Maps HKEY_CLASSES_ROOT, for this process only, to HKCU\Software\Classes\MappedRoot. The test must have claimed and created MappedRoot. }
procedure TTestShell.mapClassesRoot;
VAR
  Key: HKEY;
  Ret: Longint;
begin
  Assert.IsTrue(FOwnedKeys.IndexOf(MappedRoot) >= 0, 'mapClassesRoot: the test did not claim '+ MappedRoot);
  Ret:= RegOpenKeyEx(HKEY_CURRENT_USER, PChar('Software\Classes\'+ MappedRoot), 0, KEY_ALL_ACCESS, Key);
  Assert.IsTrue(Ret = ERROR_SUCCESS, 'mapClassesRoot: cannot open HKCU'+ ClassesPath + MappedRoot +'. Error '+ IntToStr(Ret));
  TRY
    Ret:= RegOverridePredefKey(HKEY_CLASSES_ROOT, Key);
    Assert.IsTrue(Ret = ERROR_SUCCESS, 'RegOverridePredefKey failed. Error '+ IntToStr(Ret));
    FRootMapped:= TRUE;
  FINALLY
    RegCloseKey(Key);   { The system keeps its own reference to the mapped key }
  END;
end;


procedure TTestShell.unmapClassesRoot;
VAR Ret: Longint;
begin
  if NOT FRootMapped then EXIT;
  FRootMapped:= FALSE;
  Ret:= RegOverridePredefKey(HKEY_CLASSES_ROOT, 0);
  Assert.IsTrue(Ret = ERROR_SUCCESS, 'Cannot restore HKEY_CLASSES_ROOT. Error '+ IntToStr(Ret));
end;


procedure TTestShell.Setup;
begin
  CoInitialize(nil);
  FRootMapped:= FALSE;
  FOwnedKeys:= TStringList.Create;
  FTestDir:= NewRunFolder(RunPrefix);
  FTestLnkFile:= TPath.Combine(FTestDir, 'test.lnk');
end;


procedure TTestShell.TearDown;
begin
  TRY
    unmapClassesRoot;
    deleteOwnedKeys;
  FINALLY
    FreeAndNil(FOwnedKeys);
    DeleteRunFolder(FTestDir, RunPrefix);
    FTestDir:= '';
    CoUninitialize;
  END;
end;


{ File Association tests }

procedure TTestShell.Test_AssociateWith_EmptyExtension;
begin
  Assert.WillRaise(
    procedure begin AssociateWith('', 'TestApp', FALSE, FALSE); end,
    EAssertionFailed,
    'Empty extension should raise assertion'
  );
end;


procedure TTestShell.Test_AssociateWith_InvalidExtension_NoDot;
begin
  Assert.WillRaise(
    procedure begin AssociateWith('txt', 'TestApp', FALSE, FALSE); end,
    EAssertionFailed,
    'Extension without dot should raise assertion'
  );
end;


procedure TTestShell.Test_AssociateWith_InvalidExtension_Wildcard;
begin
  Assert.WillRaise(
    procedure begin AssociateWith('.*', 'TestApp', FALSE, FALSE); end,
    EAssertionFailed,
    'Extension with wildcard should raise assertion'
  );
end;


procedure TTestShell.Test_AssociationReset_EmptyExtension;
begin
  Assert.WillRaise(
    procedure begin AssociationReset('', FALSE); end,
    EAssertionFailed,
    'Empty extension should raise assertion'
  );
end;


procedure TTestShell.Test_AssociationReset_InvalidExtension_NoDot;
begin
  Assert.WillRaise(
    procedure begin AssociationReset('txt', FALSE); end,
    EAssertionFailed,
    'Extension without dot should raise assertion'
  );
end;


procedure TTestShell.Test_AssociationReset_RemovesOnlyWhatAssociateWithWrote;
begin
  claimKey(AssocExt);
  claimKey(AssocType);
  createKey(AssocExt + '\OpenWithProgids', '');                      { Other programs register themselves here }
  Assert.IsTrue(AssociateWith(AssocExt, 'LightSaber test', FALSE, FALSE), 'Fixture: AssociateWith failed');
  Assert.AreEqual(AssocType, readHkcuString(AssocExt, ''), 'Fixture: file type');

  Assert.IsTrue(AssociationReset(AssocExt, FALSE), 'Our own association must be removed');
  Assert.IsFalse(hkcuKeyExists(AssocType), 'The file type key must not stay behind');
  Assert.IsTrue(hkcuKeyExists(AssocExt + '\OpenWithProgids'), 'What other programs wrote under the extension must stay');
  Assert.AreEqual('', readHkcuString(AssocExt, ''), 'The extension must not point to the deleted file type');
end;


procedure TTestShell.Test_AssociationReset_LeavesNoEmptyKey;
begin
  claimKey(AssocExt);
  claimKey(AssocType);
  Assert.IsTrue(AssociateWith(AssocExt, 'LightSaber test', FALSE, FALSE), 'Fixture: AssociateWith failed');

  Assert.IsTrue(AssociationReset(AssocExt, FALSE), 'Our own association must be removed');
  Assert.IsFalse(hkcuKeyExists(AssocType), 'The file type key must not stay behind');
  Assert.IsFalse(hkcuKeyExists(AssocExt), 'An empty extension key must not stay behind');
end;


procedure TTestShell.Test_AssociationReset_ValueOfOtherProgram_Kept;
VAR Reg: TRegistry;
begin
  claimKey(AssocExt);
  claimKey(AssocType);
  Assert.IsTrue(AssociateWith(AssocExt, 'LightSaber test', FALSE, FALSE), 'Fixture: AssociateWith failed');
  Reg:= TRegistry.Create;
  TRY
    Assert.IsTrue(Reg.OpenKey(ClassesPath + AssocExt, FALSE), 'Fixture: cannot open the extension key');
    Reg.WriteString('PerceivedType', 'text');
  FINALLY
    FreeAndNil(Reg);
  END;

  Assert.IsTrue(AssociationReset(AssocExt, FALSE), 'Our own association must be removed');
  Assert.AreEqual('text', readHkcuString(AssocExt, 'PerceivedType'), 'A value that AssociateWith did not write must stay');
end;


procedure TTestShell.Test_AssociationReset_OtherFileType_Kept;
begin
  claimKey(AssocExt);
  createKey(AssocExt, 'OtherProgram.Document');

  Assert.IsFalse(AssociationReset(AssocExt, FALSE), 'Nothing of ours to remove');
  Assert.IsTrue(hkcuKeyExists(AssocExt), 'The association of another program must stay');
  Assert.AreEqual('OtherProgram.Document', readHkcuString(AssocExt, ''));
end;


{ Another program that calls AssociateWith uses the same file type name. Only the command tells whose it is }
procedure TTestShell.Test_AssociationReset_OtherProgram_Kept;
begin
  claimKey(AssocExt);
  claimKey(AssocType);
  createKey(AssocExt, AssocType);
  createKey(AssocType + '\shell\open\command', '"C:\lstest195\Other.exe" "%L"');

  Assert.IsFalse(AssociationReset(AssocExt, FALSE), 'Nothing of ours to remove');
  Assert.IsTrue(hkcuKeyExists(AssocExt), 'The extension key of another program must stay');
  Assert.AreEqual(AssocType, readHkcuString(AssocExt, ''));
  Assert.IsTrue(hkcuKeyExists(AssocType + '\shell\open\command'), 'The file type key of another program must stay');
end;


{ Shortcut tests }

procedure TTestShell.Test_CreateShortcutEx_EmptyName;
begin
  Assert.WillRaise(
    procedure begin CreateShortcutEx('', ParamStr(0), TRUE); end,
    EAssertionFailed,
    'Empty shortcut name should raise assertion'
  );
end;


procedure TTestShell.Test_CreateShortcutEx_EmptyTarget;
begin
  Assert.WillRaise(
    procedure begin CreateShortcutEx('TestShortcut', '', TRUE); end,
    EAssertionFailed,
    'Empty target should raise assertion'
  );
end;


procedure TTestShell.Test_ExtractPathFromLnkFile_EmptyPath;
VAR
  Path: string;
begin
  Path:= ExtractPathFromLnkFile('');
  Assert.AreEqual('', Path, 'Empty lnk path should return empty string');
end;


procedure TTestShell.Test_ExtractPathFromLnkFile_InvalidPath;
VAR
  Path: string;
begin
  Path:= ExtractPathFromLnkFile('C:\NonExistent\Invalid.lnk');
  Assert.AreEqual('', Path, 'Invalid lnk path should return empty string');
end;


procedure TTestShell.Test_CreateShortcut_SendTo_EmptyName;
begin
  Assert.WillRaise(
    procedure begin CreateShortcut_SendTo(''); end,
    EAssertionFailed,
    'Empty shortcut name should raise assertion'
  );
end;


{ The routines choose the folder of the shortcut (Desktop, SendTo). A name that starts with a relative path brings the file into the test folder }
procedure TTestShell.Test_CreateShortcut_WritesTheTarget;
VAR
  Target, Found: string;
begin
  Target:= TPath.Combine(FTestDir, 'Target.txt');
  TFile.WriteAllText(Target, 'x');

  CreateShortcutEx(ExtractRelativePath(GetDesktopFolder, TPath.Combine(FTestDir, 'Ex')), Target, TRUE);
  Found:= ExtractPathFromLnkFile(TPath.Combine(FTestDir, 'Ex.lnk'));        { Windows may return the folder as a short name (TESTLC~1) }
  Assert.EndsWith('\Target.txt', Found);
  Assert.IsTrue(FileExists(Found), Found);

  CreateShortcut_SendTo(ExtractRelativePath(IncludeTrailingPathDelimiter(GetSpecialFolder(CSIDL_SENDTO)), TPath.Combine(FTestDir, 'To')));
  Found:= ExtractPathFromLnkFile(TPath.Combine(FTestDir, 'To.lnk'));        { This program, also possible as a short name }
  Assert.AreEqual('.exe', ExtractFileExt(Found), TRUE);
  Assert.IsTrue(FileExists(Found), Found);
end;


procedure TTestShell.Test_CreateShortcut_FolderMissing_IsLogged;
VAR
  Before: Integer;
begin
  Before:= AppDataCore.RamLog.Count(TRUE, lvErrors);
  CreateShortcutEx('lstest no such folder\x', ParamStr(0), TRUE);     { Writes nothing: the folder does not exist }
  Assert.AreEqual(Before + 1, AppDataCore.RamLog.Count(TRUE, lvErrors));
end;


procedure TTestShell.Test_DeleteDesktopShortcut_EmptyName;
begin
  Assert.WillRaise(
    procedure begin DeleteDesktopShortcut(''); end,
    EAssertionFailed,
    'Empty shortcut name should raise assertion'
  );
end;


procedure TTestShell.Test_DeleteStartMenuShortcut_EmptyName;
begin
  Assert.WillRaise(
    procedure begin DeleteStartMenuShortcut(''); end,
    EAssertionFailed,
    'Empty shortcut name should raise assertion'
  );
end;


{ Installer tests }

procedure TTestShell.Test_AddUninstaller_EmptyPath;
begin
  Assert.WillRaise(
    procedure begin AddUninstaller('', 'TestProduct'); end,
    EAssertionFailed,
    'Empty path should raise assertion'
  );
end;


procedure TTestShell.Test_AddUninstaller_EmptyProductName;
begin
  Assert.WillRaise(
    procedure begin AddUninstaller('C:\Test\Uninstall.exe', ''); end,
    EAssertionFailed,
    'Empty product name should raise assertion'
  );
end;


{ Context menu tests }

procedure TTestShell.Test_AddContextMenu_String_WritesCommand;
CONST
  CommandKey = CtxType + '\shell\' + TestCommand;
VAR
  ExePath: string;
begin
  claimKey(CtxExt);
  claimKey(CtxType);
  createKey(CtxExt, CtxType);
  createKey(CommandKey + '\command', '');
  { Without '<type>\shell' the routine would create the command key below the extension key }
  Assert.IsTrue(hkcuKeyExists(CtxType + '\shell'), 'Fixture: the shell key is missing');

  Assert.IsTrue(AddContextMenu(TestCommand, CtxExt), 'AddContextMenu should report success for a known extension');

  ExePath:= GetModuleName(HInstance);
  Assert.AreEqual('&LightSaberTestT28', readHkcuString(CommandKey, ''), 'Menu caption');
  Assert.AreEqual('"' + ExePath + '" "%1"', readHkcuString(CommandKey + '\command', ''), 'Menu command');
  Assert.IsFalse(keyExistsIn(HKEY_LOCAL_MACHINE, CtxType), 'Nothing may land in HKLM\Software\Classes');
end;


procedure TTestShell.Test_AddContextMenu_String_UnknownExtension_ReturnsFalse;
begin
  claimKey(MissingExt);

  Assert.IsFalse(AddContextMenu(TestCommand, MissingExt), 'An extension Windows does not know must give FALSE');
  Assert.IsFalse(hkcuKeyExists(MissingExt), 'The unknown extension must not be created');
end;


procedure TTestShell.Test_AddContextMenu_Guid_WritesHandlerAndClsid;
CONST
  HandlerKey = CtxType + '\shellex\ContextMenuHandlers\' + TestCommand;
begin
  claimKey(CtxExt);
  claimKey(CtxType);
  claimKey(ClsidKey);
  createKey(CtxExt, CtxType);
  createKey(HandlerKey, '');
  createKey(ClsidKey + '\InprocServer32', '');
  { Without '<type>' the routine would create 'shellex\...' at the root of HKEY_CLASSES_ROOT }
  Assert.IsTrue(hkcuKeyExists(CtxType), 'Fixture: the file type key is missing');

  AddContextMenu(StringToGUID(TestGuidStr), TestDllPath, CtxExt, TestCommand);

  Assert.AreEqual('{5B1D0C7E-2F8A-4E61-9C3B-7A2D4E8F1B06}', readHkcuString(HandlerKey, ''), 'Handler GUID');
  Assert.AreEqual('LightSaberTestT28', readHkcuString(ClsidKey, ''), 'CLSID caption');
  Assert.AreEqual('C:\lstest_t28\NoSuchShellExt.dll', readHkcuString(ClsidKey + '\InprocServer32', ''), 'DLL path');
  Assert.AreEqual('Apartment', readHkcuString(ClsidKey + '\InprocServer32', 'ThreadingModel'), 'Threading model');
  Assert.IsFalse(keyExistsIn(HKEY_LOCAL_MACHINE, CtxType), 'Nothing may land in HKLM\Software\Classes');
end;


procedure TTestShell.Test_AddContextMenu_Guid_UnknownExtension_WritesNothing;
begin
  claimKey(MissingExt);
  claimKey(ClsidKey);

  AddContextMenu(StringToGUID(TestGuidStr), TestDllPath, MissingExt, TestCommand);

  Assert.IsFalse(hkcuKeyExists(ClsidKey), 'No CLSID may be registered for an unknown extension');
  Assert.IsFalse(hkcuKeyExists(MissingExt), 'The unknown extension must not be created');
end;


procedure TTestShell.Test_RemoveContextMenu_DeletesHandlerAndClsid;
CONST
  HandlersKey = CtxType + '\shellex\ContextMenuHandlers';
begin
  claimKey(CtxExt);
  claimKey(CtxType);
  claimKey(ClsidKey);
  createKey(CtxExt, CtxType);
  createKey(HandlersKey + '\' + TestCommand, TestGuidStr);
  createKey(ClsidKey + '\InprocServer32', TestDllPath);
  Assert.IsTrue(hkcuKeyExists(HandlersKey + '\' + TestCommand), 'Fixture: the handler key is missing');
  Assert.IsTrue(hkcuKeyExists(ClsidKey + '\InprocServer32'), 'Fixture: the CLSID key is missing');

  RemoveContextMenu(StringToGUID(TestGuidStr), CtxExt, TestCommand);

  Assert.IsFalse(hkcuKeyExists(HandlersKey + '\' + TestCommand), 'The handler key must be deleted');
  Assert.IsFalse(hkcuKeyExists(ClsidKey), 'The CLSID key must be deleted, with its sub-keys');
  Assert.IsTrue (hkcuKeyExists(HandlersKey), 'Only the handler is removed, not its parent');
  Assert.IsTrue (hkcuKeyExists(CtxExt), 'The extension key must stay');
end;


procedure TTestShell.Test_RemoveContextMenu_UnknownExtension_KeepsClsid;
begin
  claimKey(MissingExt);
  claimKey(ClsidKey);
  createKey(ClsidKey + '\InprocServer32', TestDllPath);

  RemoveContextMenu(StringToGUID(TestGuidStr), MissingExt, TestCommand);

  Assert.IsTrue(hkcuKeyExists(ClsidKey + '\InprocServer32'), 'For an unknown extension nothing may be deleted, not even the CLSID');
end;


{ Context menu tests with HKEY_CLASSES_ROOT mapped to HKCU\Software\Classes\MappedRoot.
  Every key path below is relative to ClassesPath. }

{ The file type exists but has no 'shell' key: no command may be created, least of all below the extension key }
procedure TTestShell.Test_AddContextMenu_String_NoShellKey_MappedRoot;
VAR Added: Boolean;
begin
  claimKey(MappedRoot);
  createKey(MappedRoot + '\' + CtxExt, CtxType);
  createKey(MappedRoot + '\' + CtxType, '');
  Assert.IsFalse(hkcuKeyExists(MappedRoot + '\' + CtxType + '\shell'), 'Fixture: the shell key must be missing');

  mapClassesRoot;
  TRY
    Added:= AddContextMenu(TestCommand, CtxExt);
  FINALLY
    unmapClassesRoot;
  END;

  Assert.IsFalse(hkcuKeyExists(MappedRoot + '\' + CtxExt + '\' + TestCommand), 'The command key must not be created below the extension key');
  Assert.IsFalse(Added, 'Without a shell key no menu entry is added, so the result must be FALSE');
end;


{ The file type has a 'shell' key but no entry of ours yet: the routine creates the command keys }
procedure TTestShell.Test_AddContextMenu_String_FirstUse_MappedRoot;
CONST
  CommandKey = MappedRoot + '\' + CtxType + '\shell\' + TestCommand;
VAR Added: Boolean;
begin
  claimKey(MappedRoot);
  createKey(MappedRoot + '\' + CtxExt, CtxType);
  createKey(MappedRoot + '\' + CtxType + '\shell', '');
  Assert.IsFalse(hkcuKeyExists(CommandKey), 'Fixture: the command key must not exist yet');

  mapClassesRoot;
  TRY
    Added:= AddContextMenu(TestCommand, CtxExt);
  FINALLY
    unmapClassesRoot;
  END;

  Assert.IsTrue(Added, 'AddContextMenu should report success');
  Assert.AreEqual('&LightSaberTestT28', readHkcuString(CommandKey, ''), 'Menu caption');
  Assert.AreEqual('"' + GetModuleName(HInstance) + '" "%1"', readHkcuString(CommandKey + '\command', ''), 'Menu command');
end;


{ The extension names a file type whose key does not exist: nothing may be written, least of all at the root }
procedure TTestShell.Test_AddContextMenu_Guid_MissingTypeKey_MappedRoot;
begin
  claimKey(MappedRoot);
  createKey(MappedRoot + '\' + CtxExt, CtxType);
  Assert.IsFalse(hkcuKeyExists(MappedRoot + '\' + CtxType), 'Fixture: the file type key must be missing');

  mapClassesRoot;
  TRY
    AddContextMenu(StringToGUID(TestGuidStr), TestDllPath, CtxExt, TestCommand);
  FINALLY
    unmapClassesRoot;
  END;

  Assert.IsFalse(hkcuKeyExists(MappedRoot + '\shellex'), 'No shellex key may be created at the root of HKEY_CLASSES_ROOT');
  Assert.IsFalse(hkcuKeyExists(MappedRoot + '\CLSID'), 'No CLSID may be registered when the file type key is missing');
end;


{ The extension key has no default value, so it names no file type: nothing may be written at the root }
procedure TTestShell.Test_AddContextMenu_Guid_EmptyType_MappedRoot;
begin
  claimKey(MappedRoot);
  createKey(MappedRoot + '\' + CtxExt, '');
  Assert.AreEqual('', readHkcuString(MappedRoot + '\' + CtxExt, ''), 'Fixture: the extension must name no file type');

  mapClassesRoot;
  TRY
    AddContextMenu(StringToGUID(TestGuidStr), TestDllPath, CtxExt, TestCommand);
  FINALLY
    unmapClassesRoot;
  END;

  Assert.IsFalse(hkcuKeyExists(MappedRoot + '\shellex'), 'No shellex key may be created at the root of HKEY_CLASSES_ROOT');
  Assert.IsFalse(hkcuKeyExists(MappedRoot + '\CLSID'), 'No CLSID may be registered when the extension names no file type');
end;


{ The file type key exists, with nothing of ours below it: the routine creates the handler and the CLSID keys }
procedure TTestShell.Test_AddContextMenu_Guid_FirstUse_MappedRoot;
CONST
  HandlerKey = MappedRoot + '\' + CtxType + '\shellex\ContextMenuHandlers\' + TestCommand;
  MappedClsid = MappedRoot + '\CLSID\' + TestGuidStr;
begin
  claimKey(MappedRoot);
  createKey(MappedRoot + '\' + CtxExt, CtxType);
  createKey(MappedRoot + '\' + CtxType, '');
  Assert.IsFalse(hkcuKeyExists(MappedRoot + '\' + CtxType + '\shellex'), 'Fixture: the shellex key must not exist yet');

  mapClassesRoot;
  TRY
    AddContextMenu(StringToGUID(TestGuidStr), TestDllPath, CtxExt, TestCommand);
  FINALLY
    unmapClassesRoot;
  END;

  Assert.AreEqual('{5B1D0C7E-2F8A-4E61-9C3B-7A2D4E8F1B06}', readHkcuString(HandlerKey, ''), 'Handler GUID');
  Assert.AreEqual('LightSaberTestT28', readHkcuString(MappedClsid, ''), 'CLSID caption');
  Assert.AreEqual('C:\lstest_t28\NoSuchShellExt.dll', readHkcuString(MappedClsid + '\InprocServer32', ''), 'DLL path');
  Assert.AreEqual('Apartment', readHkcuString(MappedClsid + '\InprocServer32', 'ThreadingModel'), 'Threading model');
end;


{ Link tests }

CONST
  FACT_EXE  = 2;                      { ASSOCSTR_EXECUTABLE and ASSOCSTR_FRIENDLYAPPNAME: https://learn.microsoft.com/en-us/windows/win32/api/shlwapi/ne-shlwapi-assocstr }
  FACT_NAME = 4;


{ Windows answers with this name and this EXE; '' = "no association" }
function fakeWindows(CONST Name, Exe: string): TAssocQuery;
begin
  Result:= function(CONST Scheme: string; Fact: Cardinal; OUT Answer: string): HRESULT
    begin
      Answer:= '';
      case Fact of
        FACT_NAME: Answer:= Name;
        FACT_EXE : Answer:= Exe;
      end;
      if Answer = ''
      then Result:= HRESULT($80070483)
      else Result:= S_OK;
    end;
end;


procedure TTestShell.Test_HasLinkHandler_NoProgram;
begin
  Assert.IsFalse(HasLinkHandler('demo', fakeWindows('', '')));
end;


procedure TTestShell.Test_HasLinkHandler_AppPackage_NameButNoExe;
begin
  Assert.IsTrue(HasLinkHandler('demo', fakeWindows('Demo', '')));
end;


procedure TTestShell.Test_HasLinkHandler_ExeIsThere;
begin
  Assert.IsTrue(HasLinkHandler('demo', fakeWindows('Demo', ParamStr(0))));
end;


procedure TTestShell.Test_HasLinkHandler_ExeIsGone;
begin
  Assert.IsFalse(HasLinkHandler('demo', fakeWindows('Demo', FTestDir + '\gone\demo.exe')));
end;


procedure TTestShell.Test_HasLinkHandler_OtherFault_IsTrue;
begin
  Assert.IsTrue(HasLinkHandler('demo',
    function(CONST Scheme: string; Fact: Cardinal; OUT Answer: string): HRESULT
    begin
      Answer:= '';
      Result:= E_FAIL;
    end), 'an unknown answer must not stop the caller');
end;


procedure TTestShell.Test_HasLinkHandler_AsksForTheScheme;
VAR Asked: string;
begin
  Asked:= '';
  HasLinkHandler('demo',
    function(CONST Scheme: string; Fact: Cardinal; OUT Answer: string): HRESULT
    begin
      Asked := Asked + Scheme + ' ' + IntToStr(Fact) + ',';
      Answer:= ParamStr(0);
      Result:= S_OK;
    end);
  Assert.AreEqual('demo 4,demo 2,', Asked, 'the name first, then the EXE');
end;


procedure TTestShell.Test_AskWindows_HttpsHasAProgram_AMadeUpSchemeHasNone;
VAR ExeFile, Name: string;
begin
  Assert.AreEqual(S_OK, AskWindows('https', FACT_NAME, Name));
  Assert.AreNotEqual('', Name);
  Assert.AreEqual(S_OK, AskWindows('https', FACT_EXE, ExeFile));
  Assert.AreNotEqual(ExeFile, Name, 'two questions, two answers');
  Assert.IsTrue (FileExists(ExeFile), 'the answer of Windows arrives: ' + ExeFile);
  Assert.IsTrue (HasLinkHandler('https', AskWindows), 'every PC has a browser');
  Assert.IsFalse(HasLinkHandler('lightsaber-no-such-scheme', AskWindows));
end;


initialization
  TDUnitX.RegisterTestFixture(TTestShell);
{$ENDIF}

end.
