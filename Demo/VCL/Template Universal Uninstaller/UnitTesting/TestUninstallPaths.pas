UNIT TestUninstallPaths;
{--------------------------------------------------------------------------------------------------
  2026.12.27
  Tests of UninstallPaths.pas, the rules what the uninstaller may delete.
  After you set the constants of UninstallPaths.pas for a product, change the names in these tests too.

  The real folders of this PC go only to FolderRefusal, InstallFolderProblem, HasProductName, ConfirmationText and SettingsBelongHere, which delete nothing.
  RecycleContent and RecycleInstallation get only a folder that the test made under C:\test delete\.
--------------------------------------------------------------------------------------------------}

INTERFACE

USES
  Winapi.Windows, System.SysUtils, System.Classes, DUnitX.TestFramework;

TYPE
  [TestFixture]
  TTestUninstallPaths = class
  private
    FFolder: string;                  { C:\test delete\Uninstaller_<GUID>\ }
    procedure writeFile(CONST Name: string);
    procedure writeInstallation;
    procedure writeWrongInstallation;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    [TestCase('Default folder',      'C:\Light Template')]
    [TestCase('Default, backslash',  'C:\Light Template\')]
    [TestCase('Program Files',       'C:\Program Files (x86)\Light Template')]
    [TestCase('Deeper',              'C:\Tools\Desktop\Light')]
    [TestCase('Existing, under root', 'C:\test delete')]       { Setup made it. Only a folder that exists reaches the rule of RecycleItem against folders under a drive root }
    procedure FolderRefusal_NormalInstallation_IsAccepted(CONST Folder: string);

    [Test]
    [TestCase('Empty',               '')]
    [TestCase('Blank',               ' ')]
    [TestCase('Backslash',           '\')]
    [TestCase('Dot',                 '.')]
    [TestCase('No drive',            'Light Template')]
    [TestCase('Drive letter',        'C:')]
    [TestCase('Drive relative',      'C:Light Template')]
    [TestCase('Drive root',          'C:\')]
    [TestCase('Another drive root',  'D:\')]
    [TestCase('Root by dots',        'C:\Light Template\..')]
    [TestCase('Windows by dots',     'C:\Light Template\..\Windows')]
    [TestCase('Windows',             'C:\Windows')]
    [TestCase('Windows, lower case', 'c:\windows\')]
    [TestCase('System32',            'C:\Windows\System32')]
    [TestCase('Windows, D:',         'D:\Windows')]
    [TestCase('Users',               'C:\Users')]
    [TestCase('Program Files',       'C:\Program Files')]
    [TestCase('Program Files x86',   'C:\Program Files (x86)')]
    [TestCase('Program Files short', 'C:\PROGRA~1')]
    [TestCase('ProgramData',         'C:\ProgramData')]
    [TestCase('Recycle Bin',         'C:\$Recycle.Bin')]
    [TestCase('Wildcard',            'C:\*')]
    [TestCase('Stream name',         'C:\Light::$INDEX_ALLOCATION')]
    [TestCase('Long path prefix',    '\\?\C:\Light Template')]
    [TestCase('Network share',       '\\Server\Share')]
    procedure FolderRefusal_ProtectedPath_IsRefused(CONST Folder: string);

    [Test]
    [TestCase('Profile',       'USERPROFILE')]
    [TestCase('Roaming',       'APPDATA')]
    [TestCase('Local',         'LOCALAPPDATA')]
    [TestCase('Windows',       'SystemRoot')]
    [TestCase('Program Files', 'ProgramFiles')]
    [TestCase('ProgramData',   'ProgramData')]
    [TestCase('Public',        'PUBLIC')]
    procedure FolderRefusal_RealFolderOfThisPC_IsRefused(CONST Variable: string);

    [Test]
    [TestCase('Documents', 'Documents')]
    [TestCase('Desktop',   'Desktop')]
    [TestCase('Pictures',  'Pictures')]
    procedure FolderRefusal_FolderOfTheUser_IsRefused(CONST Name: string);

    [Test]
    procedure InstallFolderProblem_Installation_IsAccepted;
    [Test]
    [TestCase('No program',     'VCL_TemplateFull.exe')]
    [TestCase('No uninstaller', 'System\Uninstall.exe')]
    procedure InstallFolderProblem_FileMissing_IsRefused(CONST Missing: string);
    [Test]
    [TestCase('Project file', 'VCL_TemplateFull.dpr')]
    [TestCase('Unit',         'MainForm.pas')]
    [TestCase('IDE history',  '__history\x.txt')]
    procedure InstallFolderProblem_SourceFolder_IsRefused(CONST SourceFile: string);
    [Test]
    procedure InstallFolderProblem_NoFolder_IsRefused;

    [Test]
    [TestCase('Default folder',        'C:\Light Template,True')]
    [TestCase('Default, backslash',    'C:\Light Template\,True')]
    [TestCase('Lower case',            'c:\light template\,True')]
    [TestCase('Upper case',            'D:\LIGHT,True')]
    [TestCase('With a version',        'D:\Light 16,True')]
    [TestCase('Program Files',         'C:\Program Files (x86)\Light Template,True')]
    [TestCase('Dots back to Light',   'D:\Games\..\Light,True')]
    [TestCase('Another name',          'D:\Games,False')]
    [TestCase('Below Light',          'D:\Light\Games,False')]
    [TestCase('Below, backslash',      'D:\Light\Games\,False')]
    [TestCase('Light not in front',   'C:\My Light,False')]
    [TestCase('Only the first letters', 'C:\Lig,False')]
    [TestCase('Dots away from Light', 'C:\Light Template\..\Games,False')]
    [TestCase('Drive root',            'C:\,False')]
    [TestCase('Empty',                 ',False')]
    procedure HasProductName_Cases(CONST Folder: string; Expected: Boolean);
    [Test]
    procedure HasProductName_ShortName_TheLongNameCounts;

    [Test]
    [TestCase('What Light writes',   '"C:\Light Template\VCL_TemplateFull.exe",True')]
    [TestCase('Other letter case',    '"c:\light template\vcl_templatefull.EXE",True')]
    [TestCase('Another installation', '"D:\Light\VCL_TemplateFull.exe",False')]
    [TestCase('With a parameter',     '"C:\Light Template\VCL_TemplateFull.exe" --mine,False')]
    [TestCase('Another program',      '"C:\Light Template\Other.exe",False')]
    [TestCase('Empty',                ',False')]
    procedure IsOurStartUpCommand_OnlyTheExactCommand(CONST Command: string; Expected: Boolean);
    [Test]
    procedure IsOurStartUpCommand_NoInstallFolder_IsFalse;

    [Test]
    [TestCase('Here',              'C:\Light Template\,True')]
    [TestCase('No entry',          ',True')]
    [TestCase('That folder gone',  'C:\No such folder 7431\,True')]
    [TestCase('Lives elsewhere',   'C:\Windows\,False')]
    procedure SettingsBelongHere_Cases(CONST Registered: string; Expected: Boolean);

    [Test]
    procedure ConfirmationText_NamesEveryFolder;
    [Test]
    procedure ConfirmationText_SettingsKept_SaysNothingAboutThem;
    [Test]
    procedure ConfirmationText_OtherFolderName_SaysTheFolderStays;

    [Test]
    procedure RecycleContent_FolderIsGone_NeighbourStays;
    [Test]
    procedure RecycleInstallation_Installation_FolderIsGone;
    [Test]
    procedure RecycleInstallation_NotAnInstallation_DeletesNothing;
    [Test]
    procedure RecycleInstallation_OtherFolderName_DeletesNothing;
  end;


IMPLEMENTATION

USES
  UninstallPaths;

CONST
  TestRoot = 'C:\test delete\';
  App      = 'Light App\';           { Holds the installation of a test, under a name that may be deleted }
  Wrong    = 'Li ght Games\';        { Holds an installation under a name that may not be deleted. Windows leaves the space out of the short name, so that one starts with LIGHT }


procedure TTestUninstallPaths.Setup;
begin
  FFolder:= TestRoot+ 'Uninstaller_'+ TGUID.NewGuid.ToString.Trim(['{', '}'])+ '\';
  Assert.IsFalse(DirectoryExists(FFolder), 'Setup: the folder of this run must be new');
  Assert.IsTrue(ForceDirectories(FFolder), 'Setup: cannot create '+ FFolder);
end;


{ Deletes the files that the tests write, by their names, and folders only when they are empty }
procedure TTestUninstallPaths.TearDown;
CONST
  Files  : array[0..9] of string = (App+ 'VCL_TemplateFull.exe', App+ 'System\Uninstall.exe', App+ 'VCL_TemplateFull.dpr', App+ 'MainForm.pas', App+ '__history\x.txt', App+ 'Lang\German.ini',
                                    Wrong+ 'VCL_TemplateFull.exe', Wrong+ 'System\Uninstall.exe', Wrong+ 'Other program.txt', 'Neighbour\keep.txt');
  Folders: array[0..7] of string = (App+ 'System', App+ '__history', App+ 'Lang', App, Wrong+ 'System', Wrong, 'Neighbour', '');
VAR Name: string;
begin
  if NOT FFolder.StartsWith(TestRoot+ 'Uninstaller_') then EXIT;
  for Name in Files do
    if FileExists(FFolder+ Name) then System.SysUtils.DeleteFile(FFolder+ Name);
  for Name in Folders do
    if DirectoryExists(FFolder+ Name) then RemoveDir(ExcludeTrailingPathDelimiter(FFolder+ Name));
end;


procedure TTestUninstallPaths.writeFile(CONST Name: string);
VAR Stream: TFileStream;
begin
  ForceDirectories(ExtractFilePath(FFolder+ Name));
  Stream:= TFileStream.Create(FFolder+ Name, fmCreate);
  FreeAndNil(Stream);
end;


procedure TTestUninstallPaths.writeInstallation;
begin
  writeFile(App+ 'VCL_TemplateFull.exe');
  writeFile(App+ 'System\Uninstall.exe');
  writeFile(App+ 'Lang\German.ini');
end;


{ A complete installation in a folder with another name, which also holds a file of another program }
procedure TTestUninstallPaths.writeWrongInstallation;
begin
  writeFile(Wrong+ 'VCL_TemplateFull.exe');
  writeFile(Wrong+ 'System\Uninstall.exe');
  writeFile(Wrong+ 'Other program.txt');
  Assert.AreEqual('', InstallFolderProblem(FFolder+ Wrong), 'Setup: only the name may be wrong');
end;


procedure TTestUninstallPaths.FolderRefusal_NormalInstallation_IsAccepted(CONST Folder: string);
begin
  Assert.AreEqual('', FolderRefusal(Folder), Folder);
end;


procedure TTestUninstallPaths.FolderRefusal_ProtectedPath_IsRefused(CONST Folder: string);
begin
  Assert.AreNotEqual('', FolderRefusal(Folder), 'Must be refused: '+ Folder);
end;


procedure TTestUninstallPaths.FolderRefusal_RealFolderOfThisPC_IsRefused(CONST Variable: string);
VAR Folder: string;
begin
  Folder:= GetEnvironmentVariable(Variable);
  Assert.AreNotEqual('', Folder, 'Setup: Windows does not know '+ Variable);
  Assert.AreNotEqual('', FolderRefusal(Folder), 'Must be refused: '+ Folder);
end;


procedure TTestUninstallPaths.FolderRefusal_FolderOfTheUser_IsRefused(CONST Name: string);
VAR Folder: string;
begin
  Folder:= GetEnvironmentVariable('USERPROFILE')+ '\'+ Name;
  Assert.AreNotEqual('', FolderRefusal(Folder), 'Must be refused: '+ Folder);
end;


procedure TTestUninstallPaths.InstallFolderProblem_Installation_IsAccepted;
begin
  writeInstallation;
  Assert.AreEqual('', InstallFolderProblem(FFolder+ App));
end;


procedure TTestUninstallPaths.InstallFolderProblem_FileMissing_IsRefused(CONST Missing: string);
begin
  writeInstallation;
  Assert.IsTrue(System.SysUtils.DeleteFile(FFolder+ App+ Missing), 'Setup: cannot remove '+ Missing);
  Assert.Contains(InstallFolderProblem(FFolder+ App), Missing+ ' is missing');
end;


procedure TTestUninstallPaths.InstallFolderProblem_SourceFolder_IsRefused(CONST SourceFile: string);
begin
  writeInstallation;
  writeFile(App+ SourceFile);
  Assert.Contains(InstallFolderProblem(FFolder+ App), 'development folder');
end;


procedure TTestUninstallPaths.InstallFolderProblem_NoFolder_IsRefused;
begin
  Assert.AreNotEqual('', InstallFolderProblem(''), 'Empty');
  Assert.Contains(InstallFolderProblem(FFolder+ App), 'does not exist');
end;


procedure TTestUninstallPaths.HasProductName_Cases(CONST Folder: string; Expected: Boolean);
begin
  Assert.AreEqual(Expected, HasProductName(Folder), Folder);
end;


procedure TTestUninstallPaths.HasProductName_ShortName_TheLongNameCounts;
VAR
  ShortPath: string;
  Size: Cardinal;
begin
  writeWrongInstallation;
  SetLength(ShortPath, MAX_PATH);
  Size:= GetShortPathName(PChar(ExcludeTrailingPathDelimiter(FFolder+ Wrong)), PChar(ShortPath), Length(ShortPath));
  Assert.IsTrue((Size > 0) AND (Size < MAX_PATH), 'Setup: GetShortPathName failed');
  SetLength(ShortPath, Size);
  Assert.StartsWith('LIGHT', ExtractFileName(ShortPath), 'Setup: this drive makes no short names, so this test cannot run here');

  Assert.IsFalse(HasProductName(ShortPath), ShortPath);
end;


procedure TTestUninstallPaths.IsOurStartUpCommand_OnlyTheExactCommand(CONST Command: string; Expected: Boolean);
begin
  Assert.AreEqual(Expected, IsOurStartUpCommand(Command, 'C:\Light Template\'), Command);
end;


procedure TTestUninstallPaths.IsOurStartUpCommand_NoInstallFolder_IsFalse;
begin
  Assert.IsFalse(IsOurStartUpCommand('"VCL_TemplateFull.exe"', ''));
  Assert.IsFalse(IsOurStartUpCommand('"\VCL_TemplateFull.exe"', ''));
end;


procedure TTestUninstallPaths.SettingsBelongHere_Cases(CONST Registered: string; Expected: Boolean);
begin
  Assert.AreEqual(Expected, SettingsBelongHere(Registered, 'C:\Light Template'));
end;


procedure TTestUninstallPaths.ConfirmationText_NamesEveryFolder;
VAR Text: string;
begin
  Text:= ConfirmationText('C:\Light Template\', 'C:\Settings\New\');
  Assert.Contains(Text, 'The program folder, with everything in it');
  Assert.DoesNotContain(Text, 'by hand');
  Assert.Contains(Text, 'C:\Light Template\');
  Assert.Contains(Text, 'C:\Settings\New\');
  Assert.Contains(Text, 'Press No and copy it first');
  Assert.DoesNotContain(Text, 'CRLF');
  Assert.Contains(Text, 'Recycle Bin');
end;


procedure TTestUninstallPaths.ConfirmationText_SettingsKept_SaysNothingAboutThem;
begin
  Assert.DoesNotContain(ConfirmationText('C:\Light Template\', ''), 'settings folder');
end;


procedure TTestUninstallPaths.ConfirmationText_OtherFolderName_SaysTheFolderStays;
VAR Text: string;
begin
  Text:= ConfirmationText('D:\Games\', 'C:\Settings\New\');
  Assert.DoesNotContain(Text, 'with everything in it');
  Assert.Contains(Text, 'NOT deleted');
  Assert.Contains(Text, 'by hand');
  Assert.Contains(Text, 'D:\Games\');
  Assert.Contains(Text, 'C:\Settings\New\');
  Assert.Contains(Text, 'start-up list');
end;


procedure TTestUninstallPaths.RecycleContent_FolderIsGone_NeighbourStays;
begin
  writeInstallation;
  writeFile('Neighbour\keep.txt');
  Assert.IsTrue(RecycleContent(FFolder+ App), 'RecycleContent');
  Assert.IsFalse(DirectoryExists(FFolder+ App), 'The folder is still there');
  Assert.IsTrue(FileExists(FFolder+ 'Neighbour\keep.txt'), 'The folder beside it was touched');
end;


procedure TTestUninstallPaths.RecycleInstallation_Installation_FolderIsGone;
begin
  writeInstallation;
  writeFile('Neighbour\keep.txt');
  Assert.IsTrue(RecycleInstallation(FFolder+ App), 'RecycleInstallation');
  Assert.IsFalse(DirectoryExists(FFolder+ App), 'The folder is still there');
  Assert.IsTrue(FileExists(FFolder+ 'Neighbour\keep.txt'), 'The folder beside it was touched');
end;


procedure TTestUninstallPaths.RecycleInstallation_NotAnInstallation_DeletesNothing;
begin
  writeFile(App+ 'Lang\German.ini');
  Assert.IsFalse(RecycleInstallation(FFolder+ App));
  Assert.IsTrue(FileExists(FFolder+ App+ 'Lang\German.ini'));
end;


procedure TTestUninstallPaths.RecycleInstallation_OtherFolderName_DeletesNothing;
begin
  writeWrongInstallation;
  writeFile('Neighbour\keep.txt');
  Assert.IsFalse(RecycleInstallation(FFolder+ Wrong), 'RecycleInstallation');
  Assert.IsTrue(FileExists(FFolder+ Wrong+ 'VCL_TemplateFull.exe'), 'The program is gone');
  Assert.IsTrue(FileExists(FFolder+ Wrong+ 'System\Uninstall.exe'), 'The uninstaller is gone');
  Assert.IsTrue(FileExists(FFolder+ Wrong+ 'Other program.txt'), 'The file of another program is gone');
  Assert.IsTrue(FileExists(FFolder+ 'Neighbour\keep.txt'), 'The folder beside it was touched');
end;


INITIALIZATION
  TDUnitX.RegisterTestFixture(TTestUninstallPaths);

end.
