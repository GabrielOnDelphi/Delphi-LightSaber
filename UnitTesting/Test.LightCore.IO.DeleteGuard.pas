unit Test.LightCore.IO.DeleteGuard;

{=============================================================================================================
   2026.11.15
   Unit tests for the delete guard of LightCore.IO.pas: FolderDeleteRefusal, CheckFolderDeletable,
   DeleteFolder and EmptyDirectory (refused paths, junctions removed as links),
   MoveFolder / MoveFolderRel, which delete the source after the copy (a destination inside the source),
   and ReplaceFolder, which deletes the old destination after the move. More tests of ReplaceFolder: Test.LightVcl.Common.IO.pas.

   THESE TESTS DELETE FILES. Who may start them, and what must be checked first: C:\Projects\.claude\rules\delphi-code.md, section "Unit Testing".
   The fixture is registered only when the runner gets the switch --delete-tests:
     C:\Projects\LightSaber\UnitTesting\Tests_LightCore.exe --delete-tests --run:Test.LightCore.IO.DeleteGuard
   Without the switch, a plain run, Run-Tests.ps1 and --run:Test.LightCore.IO never see this fixture.

   How the tests stay safe even when the guard is broken:
   - A protected folder that exists (the drive root, the Windows folder, the real profile) goes ONLY to
     FolderDeleteRefusal and CheckFolderDeletable, which delete nothing.
   - DeleteFolder, EmptyDirectory and MoveFolder get only '' and protected-shaped paths that do NOT exist,
     or paths inside FRoot, so a broken guard deletes nothing outside FRoot and the test turns red.
   - Every path a test deletes lies inside FRoot, a folder the test made in this run under C:\test delete\ (TestDeleteRoot),
     and is checked against FRoot before the delete. TearDown removes only the names it made, never recursively.
     C:\test delete\ holds nothing else, and the guard refuses the folder itself: it sits directly under a drive root.
   - The target of every junction a test makes lies inside FRoot. No test makes a subst drive.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  DUnitX.CommandLine.Options,
  Winapi.Windows,
  System.SysUtils,
  System.Classes,
  System.StrUtils,
  System.IOUtils,
  LightCore.IO;

type
  [TestFixture]
  TTestDeleteGuard = class
  private
    FRoot: string;       { The throwaway folder of this run. Everything a test deletes is inside it }
    FTarget: string;     { FRoot\Target - the folder the junctions point to }
    FKeep: string;       { FRoot\Target\keep.txt - must survive every delete }
    FVictim: string;     { FRoot\Victim - the folder that DeleteFolder / EmptyDirectory get }
    FLink: string;       { FRoot\Victim\link - a junction to FTarget }
    FRootLink: string;   { FRoot\RootLink - a junction to FTarget, given to the routines as the folder itself }
    FLongTrees: TArray<string>;   { The trees with paths over MAX_PATH that this test made, in the plain form. TearDown removes them first, in this order }
    procedure buildOver260Tree(Letter: Char; out Mid, Long, Deep: string);
    procedure removeLongTree(CONST Folder: string);
    procedure buildTarget;
    procedure buildPlainVictim;
    procedure buildTwoNamesOfOneFile(CONST InnerContent: string; out Dest: string);
    procedure buildVictim;
    procedure assertInsideRoot(CONST Path: string);
    procedure waitGone(CONST Path: string);
    function  missingProtectedPaths: TArray<string>;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    { FolderDeleteRefusal and CheckFolderDeletable delete nothing, so they may see real protected folders }
    [Test]
    procedure FolderDeleteRefusal_EmptyPath_Refused;
    [Test]
    procedure FolderDeleteRefusal_RealProtectedFolders_Refused;
    [Test]
    procedure FolderDeleteRefusal_MissingProtectedShapes_Refused;
    [Test]
    procedure FolderDeleteRefusal_OrdinaryFolders_Accepted;
    [Test]
    procedure CheckFolderDeletable_DriveRoot_RaisesAndNamesPath;
    [Test]
    procedure CheckFolderDeletable_OwnFolder_DeletesNothing;

    { The routines that delete: protected paths that do not exist only }
    [Test]
    procedure DeleteFolder_ProtectedPaths_RaiseBeforeAnyFileCall;
    [Test]
    procedure EmptyDirectory_ProtectedPaths_RaiseBeforeAnyFileCall;

    { Junctions, inside FRoot only }
    [Test]
    procedure DeleteFolder_JunctionInside_RemovesLinkKeepsTarget;
    [Test]
    procedure EmptyDirectory_JunctionInside_RemovesLinkKeepsTarget;
    [Test]
    procedure DeleteFolder_FolderIsJunction_RemovesOnlyTheLink;
    [Test]
    procedure EmptyDirectory_FolderIsJunction_Raises;
    [Test]
    procedure DeleteFolder_BrokenJunction_RemovesTheLink;

    { MoveFolder deletes the source after the copy, inside FRoot only }
    [Test]
    procedure MoveFolder_IntoOwnSubfolder_RaisesKeepsSource;
    [Test]
    procedure MoveFolder_IntoParent_SubfolderWithSameName_RaisesKeepsSource;
    [Test]
    procedure MoveFolder_DestinationHoldsJunctionIntoSource_RaisesKeepsSource;
    [Test]
    procedure MoveFolder_JunctionHeldOpenIntoSource_RaisesKeepsSource;
    [Test]
    procedure MoveFolder_DestinationIsJunctionHeldOpen_RaisesKeepsSource;
    [Test]
    procedure MoveFolder_IntoExistingFolder_MergesAndDeletesSource;
    [Test]
    procedure MoveFolder_SubfolderEndsInSpace_RaisesKeepsFile;
    [Test]
    procedure MoveFolder_DestinationHoldsHardLinkIntoSource_RaisesKeepsSource;
    [Test]
    procedure MoveFolder_DestinationHoldsHardLinkElsewhere_Moves;
    [Test]
    procedure MoveFolder_TwoDestinationNamesOfOneFile_ContentsDiffer_RaisesKeepsSource;
    [Test]
    procedure MoveFolder_TwoDestinationNamesOfOneFile_ContentsEqual_Moves;
    [Test]
    procedure MoveFolderSlow_TwoDestinationNamesOfOneFile_ContentsDiffer_RaisesKeepsSource;
    [Test]
    procedure MoveFolder_TwoDestinationNamesOfOneFolder_RaisesKeepsSource;
    [Test]
    procedure MoveFolder_DestinationHoldsJunctionElsewhere_Moves;
    [Test]
    procedure MoveFolder_SourceJunctionHeldOpen_RaisesKeepsSource;
    [Test]
    procedure MoveFolder_BrokenJunctionInSource_Moves;
    [Test]
    procedure MoveFolderSlow_IntoParent_SubfolderWithSameName_RaisesKeepsSource;

    { Paths over MAX_PATH (260 characters), inside FRoot only (T155) }
    [Test]
    procedure DeleteFolder_Over260Subfolder_DeletesAll;
    [Test]
    procedure DeleteFolder_Over260Root_DeletesIt;
    [Test]
    procedure EmptyDirectory_Over260Subfolder_EmptiesFolder;
    [Test]
    procedure EmptyDirectory_Over260Root_EmptiesFolder;
    [Test]
    procedure MoveFolder_Over260Subfolder_MovesAll;
    [Test]
    procedure MoveFolder_IntoSourceThroughJunctionPast260_RaisesKeepsSource;

    [Test]
    procedure ReplaceFolder_TakesThePlace;
    [Test]
    procedure ReplaceFolder_JunctionToDestination_RaisesKeepsBoth;
  end;


implementation


CONST
  DeleteTestsSwitch = 'delete-tests';
  TestDeleteRoot    = 'C:\test delete\';   { Every run makes its own folder in here, never in the Temp folder or in a user profile }


{ The system drive as 'C:'. }
function systemDrive: string;
begin
  Result:= GetEnvironmentVariable('SystemDrive');
  if Result = ''
  then Result:= 'C:';
end;


{ The root of a drive letter that Windows does not use now ('Q:\'), or '' when all are used. }
function freeDriveRoot: string;
VAR
  Used: DWORD;
  Letter: Char;
begin
  Used:= Winapi.Windows.GetLogicalDrives;   { LightCore.IO has a GetLogicalDrives of its own, which returns the drive names }
  for Letter:= 'Z' downto 'D' do
    if (Used AND (DWORD(1) shl (Ord(Letter) - Ord('A')))) = 0
    then EXIT(Letter + ':\');
  Result:= '';
end;


function isReparsePoint(CONST Path: string): Boolean;
VAR Attr: DWORD;
begin
  Attr:= GetFileAttributes(PChar(Path));
  Result:= (Attr <> INVALID_FILE_ATTRIBUTES) AND ((Attr AND FILE_ATTRIBUTE_REPARSE_POINT) <> 0);
end;


{ Makes the junction Link -> Target with "mklink /J", which needs no administrator rights. TRUE when cmd.exe ends with exit code 0. }
function makeJunction(CONST Link, Target: string): Boolean;
VAR
  StartInfo: TStartupInfo;
  ProcInfo: TProcessInformation;
  CmdLine: string;
  ProcExit: DWORD;
begin
  CmdLine:= 'cmd.exe /c mklink /J "'+ Link+ '" "'+ Target+ '"';
  UniqueString(CmdLine);   { CreateProcessW may write into the command-line buffer }
  FillChar(StartInfo, SizeOf(StartInfo), 0);
  StartInfo.cb:= SizeOf(StartInfo);
  if NOT CreateProcess(NIL, PChar(CmdLine), NIL, NIL, FALSE, CREATE_NO_WINDOW, NIL, NIL, StartInfo, ProcInfo)
  then EXIT(FALSE);
  TRY
    WaitForSingleObject(ProcInfo.hProcess, 10000);
    Result:= GetExitCodeProcess(ProcInfo.hProcess, ProcExit) AND (ProcExit = 0);
  FINALLY
    CloseHandle(ProcInfo.hThread);
    CloseHandle(ProcInfo.hProcess);
  END;
end;




{ # Setup }

procedure TTestDeleteGuard.Setup;
begin
  FRoot    := TestDeleteRoot + 'DeleteGuard_'+ TGUID.NewGuid.ToString;
  FTarget  := TPath.Combine(FRoot, 'Target');
  FKeep    := TPath.Combine(FTarget, 'keep.txt');
  FVictim  := TPath.Combine(FRoot, 'Victim');
  FLink    := TPath.Combine(FVictim, 'link');
  FRootLink:= TPath.Combine(FRoot, 'RootLink');
  FLongTrees:= NIL;

  Assert.IsTrue(StartsText(TestDeleteRoot, FRoot), 'Setup: the test folder must lie in '+ TestDeleteRoot+ ': '+ FRoot);
  Assert.AreNotEqual('', FolderDeleteRefusal(TestDeleteRoot), 'Setup: the guard must refuse '+ TestDeleteRoot+ ' itself, a folder directly under a drive root');
  Assert.IsFalse(DirectoryExists(FRoot), 'Setup: the test folder must be new: '+ FRoot);
  Assert.IsTrue(System.SysUtils.ForceDirectories(FRoot), 'Setup: cannot create '+ FRoot);
  Assert.AreEqual('', FolderDeleteRefusal(FRoot), 'Setup: the test folder itself must be deletable: '+ FRoot);
end;


{ Removes only the names this fixture made, deepest first, and never recursively:
  RemoveDir fails on a folder that is not empty and removes a junction as a link, so nothing outside FRoot can go. }
procedure TTestDeleteGuard.TearDown;

  function inside(CONST Path: string): Boolean;
  begin
    Result:= StartsText(IncludeTrailingPathDelimiter(FRoot), Path);
  end;

  procedure removeFile(CONST Path: string);
  begin
    if inside(Path) AND FileExists(Path)
    then System.SysUtils.DeleteFile(Path);
  end;

  procedure removeDir(CONST Path: string);
  begin
    if inside(Path) OR SameText(Path, FRoot)
    then System.SysUtils.RemoveDir(Path);
  end;

VAR Tree: string;
begin
  if FRoot = '' then EXIT;
  for Tree in FLongTrees do
    removeLongTree(Tree);
  removeFile(TPath.Combine(FVictim, 'Backup\Sub\inner.txt'));   { what a broken MoveFolder copies into FVictim\Backup }
  removeFile(TPath.Combine(FVictim, 'Backup\plain.txt'));
  removeDir (TPath.Combine(FVictim, 'Backup\Sub'));
  removeDir (TPath.Combine(FVictim, 'Backup'));
  removeFile(TPath.Combine(FRoot, 'Dest\Sub\inner.txt'));       { through a junction this is FVictim\Other\inner.txt }
  removeFile(TPath.Combine(FRoot, 'Dest\Sub\old.txt'));
  removeDir (TPath.Combine(FRoot, 'Dest\Sub'));                 { a junction to FVictim\Other: the link goes first }
  removeDir (TPath.Combine(FRoot, 'Dest\Other'));
  removeDir (TPath.Combine(FRoot, 'Dest\Space'));
  removeFile(TPath.Combine(FRoot, 'Dest\link\keep.txt'));       { a copy, when MoveFolder could read the junction FVictim\link }
  removeDir (TPath.Combine(FRoot, 'Dest\link'));
  removeFile(TPath.Combine(FRoot, 'Dest\plain.txt'));           { in two tests a hard link: this name goes, the file stays under its other name }
  removeDir (TPath.Combine(FRoot, 'Dest'));
  removeFile(TPath.Combine(FVictim, 'Other\inner.txt'));
  removeDir (TPath.Combine(FVictim, 'Other'));
  removeFile(TPath.Combine(FVictim, 'Sub\inner.txt'));
  removeFile(TPath.Combine(FVictim, 'plain.txt'));
  removeFile(TPath.Combine(FVictim, 'Victim\nested.txt'));
  removeDir (TPath.Combine(FVictim, 'Victim'));
  removeDir (FLink);
  removeDir (TPath.Combine(FVictim, 'Sub'));
  removeDir (FVictim);
  removeDir (FRootLink);
  removeFile(FKeep);
  removeDir (FTarget);
  removeDir (FRoot);
end;


{ Removes a tree with paths over MAX_PATH, through the \\?\ form, deepest first. A junction is removed as a link and never entered.
  Refuses a folder outside FRoot. TearDown calls it, because its RemoveDir cannot reach such paths. }
procedure TTestDeleteGuard.removeLongTree(CONST Folder: string);
VAR
  SR: TSearchRec;
  Ext, Entry: string;
begin
  Assert.IsTrue(StartsText(IncludeTrailingPathDelimiter(FRoot), Folder), 'removeLongTree: refused, the folder is outside '+ FRoot+ ': '+ Folder);
  Ext:= '\\?\'+ Folder;
  if FindFirst(Ext+ '\*', faAnyFile, SR) = 0 then
    try
      repeat
        if (SR.Name = '.') OR (SR.Name = '..') then Continue;
        Entry:= Folder+ '\'+ SR.Name;
        if (Cardinal(SR.Attr) AND FILE_ATTRIBUTE_REPARSE_POINT) <> 0
        then System.SysUtils.RemoveDir('\\?\'+ Entry)          { a junction: the link goes, its target is not entered }
        else
          if (SR.Attr AND faDirectory) <> 0
          then removeLongTree(Entry)
          else System.SysUtils.DeleteFile('\\?\'+ Entry);
      until FindNext(SR) <> 0;
    finally
      System.SysUtils.FindClose(SR);
    end;
  System.SysUtils.RemoveDir(Ext);
end;


{ FRoot\<Letter...>\LLL...\deep\ : Mid has 200 characters, Long 300, Deep is below Long.
  Long\inside.txt (5 bytes) and Deep\deeper.txt (7 bytes). Everything is made through the \\?\ form.
  The last check proves that this test program cannot reach Long in the plain form; without that, these tests prove nothing. }
procedure TTestDeleteGuard.buildOver260Tree(Letter: Char; out Mid, Long, Deep: string);

  procedure writeFile(CONST FileName, Content: string);
  VAR
    Stream: TFileStream;
    Bytes: TBytes;
  begin
    Bytes:= TEncoding.ASCII.GetBytes(Content);
    Stream:= TFileStream.Create('\\?\'+ FileName, fmCreate);
    try
      Stream.WriteBuffer(Bytes, Length(Bytes));
    finally
      FreeAndNil(Stream);
    end;
  end;

begin
  Mid := FRoot+ '\'+ StringOfChar(Letter, 200 - Length(FRoot) - 1);
  Long:= Mid+ '\'+ StringOfChar('L', 99);
  Deep:= Long+ '\deep';
  Assert.AreEqual(300, Integer(Length(Long)), 'Test data: the length of the long subfolder path');
  FLongTrees:= FLongTrees + [Mid];
  Assert.IsTrue(System.SysUtils.CreateDir('\\?\'+ Mid),  'Precondition: cannot create '+ Mid);
  Assert.IsTrue(System.SysUtils.CreateDir('\\?\'+ Long), 'Precondition: cannot create '+ Long);
  Assert.IsTrue(System.SysUtils.CreateDir('\\?\'+ Deep), 'Precondition: cannot create '+ Deep);
  writeFile(Long+ '\inside.txt', 'AAAAA');
  writeFile(Deep+ '\deeper.txt', 'BBBBBBB');
  Assert.IsFalse(System.SysUtils.DirectoryExists(Long), 'Precondition: this test program must not reach a path over MAX_PATH in the plain form');
end;


{ FRoot\Target\keep.txt }
procedure TTestDeleteGuard.buildTarget;
begin
  Assert.IsTrue(System.SysUtils.ForceDirectories(FTarget), 'Precondition: cannot create '+ FTarget);
  TFile.WriteAllText(FKeep, 'must survive');
  Assert.IsTrue(FileExists(FKeep), 'Precondition: '+ FKeep+ ' must exist');
end;


{ FRoot\Victim with a file and a subfolder with a file. No junction }
procedure TTestDeleteGuard.buildPlainVictim;
begin
  Assert.IsTrue(System.SysUtils.ForceDirectories(TPath.Combine(FVictim, 'Sub')), 'Precondition: cannot create '+ FVictim);
  TFile.WriteAllText(TPath.Combine(FVictim, 'plain.txt'), 'test file');
  TFile.WriteAllText(TPath.Combine(FVictim, 'Sub\inner.txt'), 'test file');
  Assert.IsTrue(FileExists(TPath.Combine(FVictim, 'Sub\inner.txt')), 'Precondition: the files of '+ FVictim+ ' must exist');
end;


{ FRoot\Victim with a file, a subfolder with a file, and the junction FRoot\Victim\link -> FRoot\Target }
procedure TTestDeleteGuard.buildVictim;
begin
  buildTarget;
  buildPlainVictim;

  Assert.IsTrue(makeJunction(FLink, FTarget), 'Precondition: mklink /J must create the junction '+ FLink);
  Assert.IsTrue(isReparsePoint(FLink), 'Precondition: '+ FLink+ ' must be a junction');
  Assert.IsTrue(FileExists(TPath.Combine(FLink, 'keep.txt')), 'Precondition: the target file must be visible through the junction');
end;


procedure TTestDeleteGuard.assertInsideRoot(CONST Path: string);
begin
  Assert.IsTrue(StartsText(IncludeTrailingPathDelimiter(FRoot), ExpandFileName(Path)), 'A test deletes only inside its own folder '+ FRoot+ ', not '+ Path);
end;


{ RemoveDirectory can return before the folder is gone (another process may hold a handle). Waits up to 3 seconds. }
procedure TTestDeleteGuard.waitGone(CONST Path: string);
VAR i: Integer;
begin
  for i:= 1 to 300 do
   begin
    if NOT DirectoryExists(Path) then EXIT;
    Sleep(10);
   end;
end;


{ Protected-shaped paths that do not exist: a free drive root, a top-level folder, a user profile.
  A broken guard gets FALSE from DirectoryExists on them, so it deletes nothing. }
function TTestDeleteGuard.missingProtectedPaths: TArray<string>;
VAR
  Profile, NoSuch: string;
begin
  Profile:= GetEnvironmentVariable('USERPROFILE');
  Assert.IsNotEmpty(Profile, 'Precondition: USERPROFILE must be set');
  Assert.IsNotEmpty(freeDriveRoot, 'Precondition: a free drive letter');
  NoSuch:= 'ZZ-NoSuch-'+ TGUID.NewGuid.ToString;

  Result:= [freeDriveRoot,                                                    { a drive root }
            systemDrive + '\'+ NoSuch,                                        { a folder directly under a drive root }
            TPath.Combine(ExtractFileDir(Profile), NoSuch),                   { a user profile }
            TPath.Combine(Profile, NoSuch)];                                  { a folder directly inside a user profile }
end;




{ # FolderDeleteRefusal, CheckFolderDeletable }

procedure TTestDeleteGuard.FolderDeleteRefusal_EmptyPath_Refused;
begin
  Assert.AreNotEqual('', FolderDeleteRefusal(''),    'An empty path must be refused');
  Assert.AreNotEqual('', FolderDeleteRefusal('   '), 'A path of spaces must be refused');
end;


procedure TTestDeleteGuard.FolderDeleteRefusal_RealProtectedFolders_Refused;
VAR
  Profile, P: string;
  Paths: TArray<string>;
begin
  Profile:= GetEnvironmentVariable('USERPROFILE');
  Assert.IsNotEmpty(Profile, 'Precondition: USERPROFILE must be set');

  Paths:= [systemDrive + '\',                                     { the drive root }
           '\\?\'+ systemDrive + '\',                             { the drive root, long-path prefix }
           '\\localhost\'+ systemDrive[1] + '$',                  { the drive root, as an administrative share }
           '\\server\share',                                      { a share root }
           '\\server\share\Folder',                               { a folder directly under a share root }
           systemDrive + '\Projects',                             { a folder directly under a drive root }
           GetEnvironmentVariable('SystemRoot'),                  { the Windows folder }
           GetEnvironmentVariable('ProgramFiles'),
           GetEnvironmentVariable('ProgramData'),
           ExtractFileDir(Profile),                               { the Users folder }
           Profile,                                               { the user profile }
           Profile + '\',                                         { the same, trailing backslash }
           TPath.Combine(Profile, 'Documents'),                   { a folder directly inside the profile }
           TPath.Combine(Profile, 'AppData')];
  for P in Paths do
    Assert.AreNotEqual('', FolderDeleteRefusal(P), 'FolderDeleteRefusal must refuse "'+ P+ '"');
end;


procedure TTestDeleteGuard.FolderDeleteRefusal_MissingProtectedShapes_Refused;
VAR P: string;
begin
  for P in missingProtectedPaths do
    Assert.AreNotEqual('', FolderDeleteRefusal(P), 'FolderDeleteRefusal must refuse a path that does not exist too: "'+ P+ '"');
end;


{ The guard must not refuse what the callers really delete: a folder in Temp, a cache in AppData, a folder inside the Windows folder }
procedure TTestDeleteGuard.FolderDeleteRefusal_OrdinaryFolders_Accepted;
VAR Profile: string;
begin
  Profile:= GetEnvironmentVariable('USERPROFILE');
  Assert.IsNotEmpty(Profile, 'Precondition: USERPROFILE must be set');

  Assert.AreEqual('', FolderDeleteRefusal(FRoot), 'The test folder must be accepted');
  Assert.AreEqual('', FolderDeleteRefusal(TPath.Combine(TPath.GetTempPath, 'ZZ-NoSuch')), 'A folder in the Temp folder must be accepted');
  Assert.AreEqual('', FolderDeleteRefusal(FVictim), 'A folder that does not exist yet, inside the test folder, must be accepted');
  Assert.AreEqual('', FolderDeleteRefusal(TPath.Combine(Profile, 'AppData\Roaming\ZZ-SomeApp\Thumbs')), 'A cache folder in AppData must be accepted');
  Assert.AreEqual('', FolderDeleteRefusal(TPath.Combine(GetEnvironmentVariable('SystemRoot'), 'Temp\ZZ-NoSuch')), 'A folder INSIDE the Windows folder is not refused');
end;


procedure TTestDeleteGuard.CheckFolderDeletable_DriveRoot_RaisesAndNamesPath;
VAR
  Root, Msg: string;
begin
  Root:= systemDrive + '\';
  Msg:= '';
  TRY
    CheckFolderDeletable(Root);
  EXCEPT
    on E: EProtectedFolder do Msg:= E.Message;
  END;
  Assert.AreNotEqual('', Msg, 'CheckFolderDeletable must raise EProtectedFolder on '+ Root);
  Assert.IsTrue(Pos(Root, Msg) > 0, 'The message must name the refused path. Message: '+ Msg);
end;


procedure TTestDeleteGuard.CheckFolderDeletable_OwnFolder_DeletesNothing;
begin
  buildTarget;
  CheckFolderDeletable(FTarget);   { must not raise }
  Assert.IsTrue(FileExists(FKeep), 'CheckFolderDeletable must delete nothing');
end;




{ # DeleteFolder, EmptyDirectory: refused paths }

procedure TTestDeleteGuard.DeleteFolder_ProtectedPaths_RaiseBeforeAnyFileCall;
VAR P: string;
begin
  Assert.AreEqual('', ExpandFileName(''), 'Precondition: an empty path must expand to an empty path, not to the current folder');
  Assert.WillRaise(procedure begin DeleteFolder(''); end, EProtectedFolder, 'DeleteFolder must refuse an empty path');

  for P in missingProtectedPaths do
   begin
    Assert.IsFalse(DirectoryExists(P), 'Precondition: '+ P+ ' must not exist');
    Assert.WillRaise(procedure begin DeleteFolder(P); end, EProtectedFolder, 'DeleteFolder must refuse "'+ P+ '" even though it does not exist');
   end;
end;


procedure TTestDeleteGuard.EmptyDirectory_ProtectedPaths_RaiseBeforeAnyFileCall;
VAR P: string;
begin
  Assert.AreEqual('', ExpandFileName(''), 'Precondition: an empty path must expand to an empty path, not to the current folder');
  Assert.WillRaise(procedure begin EmptyDirectory(''); end, EProtectedFolder, 'EmptyDirectory must refuse an empty path');

  for P in missingProtectedPaths do
   begin
    Assert.IsFalse(DirectoryExists(P), 'Precondition: '+ P+ ' must not exist');
    Assert.WillRaise(procedure begin EmptyDirectory(P); end, EProtectedFolder, 'EmptyDirectory must refuse "'+ P+ '" even though it does not exist');
   end;
end;




{ # DeleteFolder, EmptyDirectory: junctions }

procedure TTestDeleteGuard.DeleteFolder_JunctionInside_RemovesLinkKeepsTarget;
begin
  buildVictim;
  assertInsideRoot(FVictim);

  DeleteFolder(FVictim);
  waitGone(FVictim);

  Assert.IsFalse(DirectoryExists(FVictim), 'DeleteFolder must remove the folder');
  Assert.IsTrue(FileExists(FKeep), 'The file of the junction target must survive: '+ FKeep);
end;


procedure TTestDeleteGuard.EmptyDirectory_JunctionInside_RemovesLinkKeepsTarget;
begin
  buildVictim;
  assertInsideRoot(FVictim);

  EmptyDirectory(FVictim);

  Assert.IsTrue(DirectoryExists(FVictim), 'EmptyDirectory must leave the folder in place');
  Assert.IsTrue(TDirectory.IsEmpty(FVictim), 'EmptyDirectory must leave the folder empty');
  Assert.IsTrue(FileExists(FKeep), 'The file of the junction target must survive: '+ FKeep);
end;


procedure TTestDeleteGuard.DeleteFolder_FolderIsJunction_RemovesOnlyTheLink;
begin
  buildTarget;
  Assert.IsTrue(makeJunction(FRootLink, FTarget), 'Precondition: mklink /J must create the junction '+ FRootLink);
  Assert.IsTrue(isReparsePoint(FRootLink), 'Precondition: '+ FRootLink+ ' must be a junction');
  assertInsideRoot(FRootLink);

  DeleteFolder(FRootLink);
  waitGone(FRootLink);

  Assert.IsFalse(isReparsePoint(FRootLink), 'DeleteFolder must remove the junction');
  Assert.IsTrue(FileExists(FKeep), 'The file of the junction target must survive: '+ FKeep);
end;


procedure TTestDeleteGuard.EmptyDirectory_FolderIsJunction_Raises;
begin
  buildTarget;
  Assert.IsTrue(makeJunction(FRootLink, FTarget), 'Precondition: mklink /J must create the junction '+ FRootLink);
  Assert.IsTrue(isReparsePoint(FRootLink), 'Precondition: '+ FRootLink+ ' must be a junction');
  assertInsideRoot(FRootLink);

  Assert.WillRaise(procedure begin EmptyDirectory(FRootLink); end, EProtectedFolder, 'EmptyDirectory must refuse a folder that is itself a junction');

  Assert.IsTrue(FileExists(FKeep), 'The file of the junction target must survive: '+ FKeep);
  Assert.IsTrue(isReparsePoint(FRootLink), 'The refused junction must stay in place');
end;


{ A junction whose target is gone: DirectoryExists with FollowLink TRUE opens the target, fails, and answers FALSE.
  DeleteFolder must still remove the link }
procedure TTestDeleteGuard.DeleteFolder_BrokenJunction_RemovesTheLink;
begin
  Assert.IsTrue(System.SysUtils.ForceDirectories(FTarget), 'Precondition: cannot create '+ FTarget);
  Assert.IsTrue(makeJunction(FRootLink, FTarget), 'Precondition: mklink /J must create the junction '+ FRootLink);
  assertInsideRoot(FTarget);
  Assert.IsTrue(System.SysUtils.RemoveDir(FTarget), 'Precondition: cannot remove the empty target '+ FTarget);   { RemoveDir fails on a folder that is not empty }
  Assert.IsTrue(isReparsePoint(FRootLink), 'Precondition: '+ FRootLink+ ' must be a junction');
  Assert.IsFalse(System.SysUtils.DirectoryExists(FRootLink, TRUE), 'Precondition: the target of '+ FRootLink+ ' must be gone');
  assertInsideRoot(FRootLink);

  DeleteFolder(FRootLink);

  Assert.IsFalse(isReparsePoint(FRootLink), 'DeleteFolder must remove a junction whose target is gone: '+ FRootLink);
end;




{ # MoveFolder: a destination inside the source }

{ MoveFolder copies first, then deletes the source. A destination inside the source is deleted with it, so every file would be lost }
procedure TTestDeleteGuard.MoveFolder_IntoOwnSubfolder_RaisesKeepsSource;
VAR Plain, Inner, Backup: string;
begin
  buildPlainVictim;
  Plain := TPath.Combine(FVictim, 'plain.txt');
  Inner := TPath.Combine(FVictim, 'Sub\inner.txt');
  Backup:= TPath.Combine(FVictim, 'Backup');
  assertInsideRoot(FVictim);
  assertInsideRoot(Backup);

  Assert.WillRaise(procedure begin MoveFolder(FVictim, Backup, TRUE); end, Exception, 'MoveFolder must refuse a destination inside the source');
  Assert.IsTrue(FileExists(Plain), 'MoveFolder: the source file must survive: '+ Plain);
  Assert.IsTrue(FileExists(Inner), 'MoveFolder: the source file must survive: '+ Inner);
  Assert.IsFalse(DirectoryExists(Backup), 'MoveFolder: nothing must be copied before the refusal: '+ Backup);

  { MoveFolderRel builds the same destination: <parent of FVictim>\Victim\Backup }
  Assert.WillRaise(procedure begin MoveFolderRel(FVictim, 'Victim\Backup', TRUE); end, Exception, 'MoveFolderRel must refuse a destination inside the source');
  Assert.IsTrue(FileExists(Plain), 'MoveFolderRel: the source file must survive: '+ Plain);
  Assert.IsFalse(DirectoryExists(Backup), 'MoveFolderRel: nothing must be copied before the refusal: '+ Backup);
end;


{ FRoot\Victim moved to FRoot: the copy of FRoot\Victim\Victim is FRoot\Victim, the source itself, which MoveFolder then deletes }
procedure TTestDeleteGuard.MoveFolder_IntoParent_SubfolderWithSameName_RaisesKeepsSource;
VAR Nested, Refusal: string;
begin
  Nested:= TPath.Combine(FVictim, 'Victim\nested.txt');
  assertInsideRoot(FVictim);
  assertInsideRoot(Nested);
  Assert.IsTrue(System.SysUtils.ForceDirectories(TPath.Combine(FVictim, 'Victim')), 'Precondition: cannot create the folder of '+ Nested);
  TFile.WriteAllText(Nested, 'must survive');

  Refusal:= '';
  try
    MoveFolder(FVictim, FRoot, TRUE);
  except
    on E: Exception do Refusal:= E.Message;
  end;
  Assert.IsTrue(FileExists(Nested), 'MoveFolder: the source file must survive: '+ Nested);
  Assert.IsTrue(ContainsText(Refusal, 'would lie inside the source folder'), 'MoveFolder must refuse before it copies. Got: "'+ Refusal+ '"');
end;


{ FRoot\Dest\Sub is a junction to FRoot\Victim\Other, so the copy of Victim\Sub\inner.txt would be Victim\Other\inner.txt, inside the source that MoveFolder deletes.
  The junction and its target lie inside FRoot }
procedure TTestDeleteGuard.MoveFolder_DestinationHoldsJunctionIntoSource_RaisesKeepsSource;
VAR Inner, Other, Dest, Link, Refusal: string;
begin
  buildPlainVictim;
  Inner:= TPath.Combine(FVictim, 'Sub\inner.txt');
  Other:= TPath.Combine(FVictim, 'Other');
  Dest := TPath.Combine(FRoot, 'Dest');
  Link := TPath.Combine(Dest, 'Sub');
  assertInsideRoot(FVictim);
  assertInsideRoot(Other);
  assertInsideRoot(Link);
  Assert.IsTrue(System.SysUtils.ForceDirectories(Other), 'Precondition: cannot create '+ Other);
  Assert.IsTrue(System.SysUtils.ForceDirectories(Dest), 'Precondition: cannot create '+ Dest);
  Assert.IsTrue(makeJunction(Link, Other), 'Precondition: mklink /J must create the junction '+ Link);
  Assert.IsTrue(isReparsePoint(Link), 'Precondition: '+ Link+ ' must be a junction');

  Refusal:= '';
  try
    MoveFolder(FVictim, Dest, TRUE);
  except
    on E: Exception do Refusal:= E.Message;
  end;
  Assert.IsTrue(FileExists(Inner), 'MoveFolder: the source file must survive: '+ Inner);
  Assert.IsTrue(ContainsText(Refusal, 'would lie inside the source folder'), 'MoveFolder must refuse before it copies. Got: "'+ Refusal+ '"');
  Assert.IsFalse(FileExists(TPath.Combine(Dest, 'plain.txt')), 'MoveFolder: nothing must be copied before the refusal: '+ Dest);
end;


{ Opens Folder for writing, as a program does that has it in use. The caller closes the handle.
  While it is open, System.SysUtils.DirectoryExists with FollowLink TRUE answers FALSE for a junction to Folder: it opens the target and shares it only for reading }
function holdFolderOpen(CONST Folder: string): THandle;
begin
  Result:= Winapi.Windows.CreateFile(PChar(Folder), GENERIC_WRITE, FILE_SHARE_READ OR FILE_SHARE_WRITE OR FILE_SHARE_DELETE, NIL, OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, 0);
end;


{ The same junction, while another program has its target open. The guard must still see the junction }
procedure TTestDeleteGuard.MoveFolder_JunctionHeldOpenIntoSource_RaisesKeepsSource;
VAR Inner, Other, Dest, Link, Refusal: string;
    Handle: THandle;
begin
  buildPlainVictim;
  Inner:= TPath.Combine(FVictim, 'Sub\inner.txt');
  Other:= TPath.Combine(FVictim, 'Other');
  Dest := TPath.Combine(FRoot, 'Dest');
  Link := TPath.Combine(Dest, 'Sub');
  assertInsideRoot(FVictim);
  assertInsideRoot(Other);
  assertInsideRoot(Link);
  Assert.IsTrue(System.SysUtils.ForceDirectories(Other), 'Precondition: cannot create '+ Other);
  Assert.IsTrue(System.SysUtils.ForceDirectories(Dest), 'Precondition: cannot create '+ Dest);
  Assert.IsTrue(makeJunction(Link, Other), 'Precondition: mklink /J must create the junction '+ Link);

  Refusal:= '';
  Handle:= holdFolderOpen(Other);
  Assert.IsTrue(Handle <> INVALID_HANDLE_VALUE, 'Precondition: cannot open '+ Other);
  try
    Assert.IsFalse(System.SysUtils.DirectoryExists(Link, TRUE), 'Precondition: the open handle must hide the junction from DirectoryExists: '+ Link);
    try
      MoveFolder(FVictim, Dest, TRUE);
    except
      on E: Exception do Refusal:= E.Message;
    end;
  finally
    CloseHandle(Handle);
  end;
  Assert.IsTrue(FileExists(Inner), 'MoveFolder: the source file must survive: '+ Inner);
  Assert.IsTrue(ContainsText(Refusal, 'would lie inside the source folder'), 'MoveFolder must refuse before it copies. Got: "'+ Refusal+ '"');
  Assert.IsFalse(FileExists(TPath.Combine(Dest, 'plain.txt')), 'MoveFolder: nothing must be copied before the refusal: '+ Dest);
end;


{ FRoot\Dest\plain.txt is a hard link to FRoot\Victim\Sub\inner.txt: one file with two names. The copy of Victim\plain.txt would
  overwrite inner.txt before inner.txt itself is copied, and MoveFolder then deletes the source. Both names lie inside FRoot.
  A symbolic link to inner.txt does the same, but Windows makes one only with extra rights (error 1314), so no test makes one }
procedure TTestDeleteGuard.MoveFolder_DestinationHoldsHardLinkIntoSource_RaisesKeepsSource;
VAR Inner, Dest, Link, Refusal: string;
begin
  buildPlainVictim;
  Inner:= TPath.Combine(FVictim, 'Sub\inner.txt');
  Dest := TPath.Combine(FRoot, 'Dest');
  Link := TPath.Combine(Dest, 'plain.txt');
  TFile.WriteAllText(Inner, 'inner content');
  assertInsideRoot(FVictim);
  assertInsideRoot(Link);
  Assert.IsTrue(System.SysUtils.ForceDirectories(Dest), 'Precondition: cannot create '+ Dest);
  Assert.IsTrue(CreateHardLink(PChar(Link), PChar(Inner), NIL), 'Precondition: cannot create the hard link '+ Link);

  Refusal:= '';
  try
    MoveFolder(FVictim, Dest, TRUE);
  except
    on E: Exception do Refusal:= E.Message;
  end;
  Assert.IsTrue(FileExists(Inner), 'MoveFolder: the source file must survive: '+ Inner);
  Assert.AreEqual('inner content', TFile.ReadAllText(Inner), 'MoveFolder must not overwrite a source file');
  Assert.IsTrue(ContainsText(Refusal, 'would lie inside the source folder'), 'MoveFolder must refuse before it copies. Got: "'+ Refusal+ '"');
end;


{ A hard link in the destination whose other name lies outside the source is no danger: the move works as without the link }
procedure TTestDeleteGuard.MoveFolder_DestinationHoldsHardLinkElsewhere_Moves;
VAR Dest, Link: string;
begin
  buildTarget;
  buildPlainVictim;
  Dest:= TPath.Combine(FRoot, 'Dest');
  Link:= TPath.Combine(Dest, 'plain.txt');
  assertInsideRoot(FVictim);
  assertInsideRoot(Link);
  Assert.IsTrue(System.SysUtils.ForceDirectories(Dest), 'Precondition: cannot create '+ Dest);
  Assert.IsTrue(CreateHardLink(PChar(Link), PChar(FKeep), NIL), 'Precondition: cannot create the hard link '+ Link);

  MoveFolder(FVictim, Dest, TRUE);
  waitGone(FVictim);
  Assert.AreEqual('test file', TFile.ReadAllText(Link), 'MoveFolder must move plain.txt');
  Assert.IsTrue(FileExists(TPath.Combine(Dest, 'Sub\inner.txt')), 'MoveFolder must move the file of the subfolder');
  Assert.IsFalse(DirectoryExists(FVictim), 'MoveFolder must delete the source: '+ FVictim);
end;


{ FRoot\Dest\plain.txt and FRoot\Dest\Sub\inner.txt are two names of one file (hard links). The source FRoot\Victim holds two files with those names:
  plain.txt with 'test file' and Sub\inner.txt with InnerContent }
procedure TTestDeleteGuard.buildTwoNamesOfOneFile(CONST InnerContent: string; out Dest: string);
VAR Plain, Inner: string;
begin
  buildPlainVictim;
  TFile.WriteAllText(TPath.Combine(FVictim, 'Sub\inner.txt'), InnerContent);
  Dest := TPath.Combine(FRoot, 'Dest');
  Plain:= TPath.Combine(Dest, 'plain.txt');
  Inner:= TPath.Combine(Dest, 'Sub\inner.txt');
  assertInsideRoot(FVictim);
  assertInsideRoot(Plain);
  assertInsideRoot(Inner);
  Assert.IsTrue(System.SysUtils.ForceDirectories(ExtractFileDir(Inner)), 'Precondition: cannot create the folder of '+ Inner);
  TFile.WriteAllText(Plain, 'old');
  Assert.IsTrue(CreateHardLink(PChar(Inner), PChar(Plain), NIL), 'Precondition: cannot create the hard link '+ Inner);
end;


{ The second copy would overwrite the first one, and MoveFolder then deletes the source: one of the two contents would be gone }
procedure TTestDeleteGuard.MoveFolder_TwoDestinationNamesOfOneFile_ContentsDiffer_RaisesKeepsSource;
VAR Dest, Refusal: string;
begin
  buildTwoNamesOfOneFile('inner own', Dest);   { as long as 'test file', so the size alone does not tell the two apart }
  Refusal:= '';
  try
    MoveFolder(FVictim, Dest, TRUE);
  except
    on E: Exception do Refusal:= E.Message;
  end;
  Assert.IsTrue(FileExists(TPath.Combine(FVictim, 'plain.txt')), 'MoveFolder: the source file plain.txt must survive');
  Assert.IsTrue(FileExists(TPath.Combine(FVictim, 'Sub\inner.txt')), 'MoveFolder: the source file Sub\inner.txt must survive');
  Assert.IsTrue(ContainsText(Refusal, 'one would overwrite the other'), 'MoveFolder must name the reason. Got: "'+ Refusal+ '"');
  Assert.AreEqual('old', TFile.ReadAllText(TPath.Combine(Dest, 'plain.txt')), 'MoveFolder: nothing must be copied before the refusal');
end;


procedure TTestDeleteGuard.MoveFolder_TwoDestinationNamesOfOneFile_ContentsEqual_Moves;
VAR Dest: string;
begin
  buildTwoNamesOfOneFile('test file', Dest);
  MoveFolder(FVictim, Dest, TRUE);
  waitGone(FVictim);
  Assert.AreEqual('test file', TFile.ReadAllText(TPath.Combine(Dest, 'plain.txt')), 'MoveFolder must move plain.txt');
  Assert.AreEqual('test file', TFile.ReadAllText(TPath.Combine(Dest, 'Sub\inner.txt')), 'MoveFolder must move Sub\inner.txt');
  Assert.IsFalse(DirectoryExists(FVictim), 'MoveFolder must delete the source: '+ FVictim);
end;


{$WARN SYMBOL_DEPRECATED OFF}   { MoveFolderSlow is deprecated, and programs can still call it }
procedure TTestDeleteGuard.MoveFolderSlow_TwoDestinationNamesOfOneFile_ContentsDiffer_RaisesKeepsSource;
VAR Dest, Refusal: string;
begin
  buildTwoNamesOfOneFile('inner own', Dest);
  Refusal:= '';
  try
    MoveFolderSlow(FVictim, Dest, TRUE);
  except
    on E: Exception do Refusal:= E.Message;
  end;
  Assert.IsTrue(FileExists(TPath.Combine(FVictim, 'plain.txt')), 'MoveFolderSlow: the source file plain.txt must survive');
  Assert.IsTrue(FileExists(TPath.Combine(FVictim, 'Sub\inner.txt')), 'MoveFolderSlow: the source file Sub\inner.txt must survive');
  Assert.IsTrue(ContainsText(Refusal, 'one would overwrite the other'), 'MoveFolderSlow must name the reason. Got: "'+ Refusal+ '"');
end;
{$WARN SYMBOL_DEPRECATED ON}


{ FRoot\Dest\Other is a junction to FRoot\Dest\Sub. The source holds Sub\inner.txt and Other\inner.txt with different contents: both copies would be one file.
  The destination holds no inner.txt yet, so only the folders tell. The junction and its target lie inside FRoot }
procedure TTestDeleteGuard.MoveFolder_TwoDestinationNamesOfOneFolder_RaisesKeepsSource;
VAR SubFile, OtherFile, Dest, Link, Refusal: string;
begin
  buildPlainVictim;
  SubFile  := TPath.Combine(FVictim, 'Sub\inner.txt');
  OtherFile:= TPath.Combine(FVictim, 'Other\inner.txt');
  Dest     := TPath.Combine(FRoot, 'Dest');
  Link     := TPath.Combine(Dest, 'Other');
  assertInsideRoot(FVictim);
  assertInsideRoot(Link);
  Assert.IsTrue(System.SysUtils.ForceDirectories(ExtractFileDir(OtherFile)), 'Precondition: cannot create the folder of '+ OtherFile);
  TFile.WriteAllText(OtherFile, 'other content');
  Assert.IsTrue(System.SysUtils.ForceDirectories(TPath.Combine(Dest, 'Sub')), 'Precondition: cannot create the folders of '+ Dest);
  Assert.IsTrue(makeJunction(Link, TPath.Combine(Dest, 'Sub')), 'Precondition: mklink /J must create the junction '+ Link);

  Refusal:= '';
  try
    MoveFolder(FVictim, Dest, TRUE);
  except
    on E: Exception do Refusal:= E.Message;
  end;
  Assert.IsTrue(FileExists(SubFile), 'MoveFolder: the source file must survive: '+ SubFile);
  Assert.IsTrue(FileExists(OtherFile), 'MoveFolder: the source file must survive: '+ OtherFile);
  Assert.IsTrue(ContainsText(Refusal, 'one would overwrite the other'), 'MoveFolder must name the reason. Got: "'+ Refusal+ '"');
  Assert.IsFalse(FileExists(TPath.Combine(Dest, 'plain.txt')), 'MoveFolder: nothing must be copied before the refusal: '+ Dest);
end;


{ FRoot\Dest\Sub is a junction to FRoot\Target, a folder that no other name of the destination leads to: no danger, the files go through it }
procedure TTestDeleteGuard.MoveFolder_DestinationHoldsJunctionElsewhere_Moves;
VAR Dest, Link, Moved: string;
begin
  buildTarget;
  buildPlainVictim;
  Dest := TPath.Combine(FRoot, 'Dest');
  Link := TPath.Combine(Dest, 'Sub');
  Moved:= TPath.Combine(FTarget, 'inner.txt');
  assertInsideRoot(FVictim);
  assertInsideRoot(Link);
  Assert.IsTrue(System.SysUtils.ForceDirectories(Dest), 'Precondition: cannot create '+ Dest);
  Assert.IsTrue(makeJunction(Link, FTarget), 'Precondition: mklink /J must create the junction '+ Link);

  MoveFolder(FVictim, Dest, TRUE);
  waitGone(FVictim);
  Assert.IsTrue(FileExists(Moved), 'MoveFolder must move the file through the junction: '+ Moved);
  Assert.IsTrue(FileExists(FKeep), 'MoveFolder must keep what the junction target already holds: '+ FKeep);
  Assert.IsFalse(DirectoryExists(FVictim), 'MoveFolder must delete the source: '+ FVictim);
end;


{ FRoot\Victim\link is a junction to FRoot\Target, which another program has open. The copy cannot read it, so MoveFolder must say so and keep the source }
procedure TTestDeleteGuard.MoveFolder_SourceJunctionHeldOpen_RaisesKeepsSource;
VAR Dest, Failure: string;
    Handle: THandle;
begin
  buildVictim;
  Dest:= TPath.Combine(FRoot, 'Dest');
  assertInsideRoot(FVictim);
  assertInsideRoot(Dest);

  Failure:= '';
  Handle:= holdFolderOpen(FTarget);
  Assert.IsTrue(Handle <> INVALID_HANDLE_VALUE, 'Precondition: cannot open '+ FTarget);
  try
    Assert.IsFalse(System.SysUtils.DirectoryExists(FLink, TRUE), 'Precondition: the open handle must hide the junction from DirectoryExists: '+ FLink);
    try
      MoveFolder(FVictim, Dest, TRUE);
    except
      on E: Exception do Failure:= E.Message;
    end;
  finally
    CloseHandle(Handle);
  end;
  Assert.IsTrue(FileExists(FKeep), 'The target of the junction must survive: '+ FKeep);
  Assert.IsTrue(ContainsText(Failure, 'could not be copied'), 'MoveFolder must report the folder it cannot copy. Got: "'+ Failure+ '"');
  Assert.IsTrue(isReparsePoint(FLink), 'MoveFolder must keep the source: '+ FLink);
end;


{ A junction whose target is gone holds nothing to copy, so it must not stop the move }
procedure TTestDeleteGuard.MoveFolder_BrokenJunctionInSource_Moves;
VAR Dest: string;
begin
  buildVictim;
  Dest:= TPath.Combine(FRoot, 'Dest');
  assertInsideRoot(FVictim);
  assertInsideRoot(FKeep);
  Assert.IsTrue(System.SysUtils.DeleteFile(FKeep), 'Precondition: cannot delete '+ FKeep);
  Assert.IsTrue(System.SysUtils.RemoveDir(FTarget), 'Precondition: cannot remove '+ FTarget);

  MoveFolder(FVictim, Dest, TRUE);
  waitGone(FVictim);
  Assert.IsTrue(FileExists(TPath.Combine(Dest, 'Sub\inner.txt')), 'MoveFolder must move the file of the subfolder');
  Assert.IsFalse(DirectoryExists(FVictim), 'MoveFolder must delete the source: '+ FVictim);
end;


{ The same case as MoveFolder_IntoParent_SubfolderWithSameName_RaisesKeepsSource: MoveFolderSlow has its own call of the check }
{$WARN SYMBOL_DEPRECATED OFF}   { MoveFolderSlow is deprecated, and programs can still call it }
procedure TTestDeleteGuard.MoveFolderSlow_IntoParent_SubfolderWithSameName_RaisesKeepsSource;
VAR Nested, Refusal: string;
begin
  buildPlainVictim;
  Nested:= TPath.Combine(FVictim, 'Victim\nested.txt');
  assertInsideRoot(FVictim);
  Assert.IsTrue(System.SysUtils.ForceDirectories(ExtractFileDir(Nested)), 'Precondition: cannot create the folder of '+ Nested);
  TFile.WriteAllText(Nested, 'test file');

  Refusal:= '';
  try
    MoveFolderSlow(FVictim, FRoot, TRUE);
  except
    on E: Exception do Refusal:= E.Message;
  end;
  Assert.IsTrue(FileExists(Nested), 'MoveFolderSlow: the source file must survive: '+ Nested);
  Assert.IsTrue(ContainsText(Refusal, 'would lie inside the source folder'), 'MoveFolderSlow must refuse before it copies. Got: "'+ Refusal+ '"');
end;
{$WARN SYMBOL_DEPRECATED ON}


{ The destination FRoot\RootLink is a junction to FRoot\Dest, which another program has open. FRoot\Dest\Sub is a junction to FRoot\Victim\Other, inside the source.
  Every junction and every target lies inside FRoot }
procedure TTestDeleteGuard.MoveFolder_DestinationIsJunctionHeldOpen_RaisesKeepsSource;
VAR Inner, Other, Dest, Link, Refusal: string;
    Handle: THandle;
begin
  Inner:= TPath.Combine(FVictim, 'Sub\inner.txt');
  Other:= TPath.Combine(FVictim, 'Other');
  Dest := TPath.Combine(FRoot, 'Dest');
  Link := TPath.Combine(Dest, 'Sub');
  assertInsideRoot(FVictim);
  assertInsideRoot(Other);
  assertInsideRoot(Link);
  assertInsideRoot(FRootLink);
  Assert.IsTrue(System.SysUtils.ForceDirectories(ExtractFileDir(Inner)), 'Precondition: cannot create the folder of '+ Inner);
  TFile.WriteAllText(Inner, 'must survive');
  Assert.IsTrue(System.SysUtils.ForceDirectories(Other), 'Precondition: cannot create '+ Other);
  Assert.IsTrue(System.SysUtils.ForceDirectories(Dest), 'Precondition: cannot create '+ Dest);
  Assert.IsTrue(makeJunction(Link, Other), 'Precondition: mklink /J must create the junction '+ Link);
  Assert.IsTrue(makeJunction(FRootLink, Dest), 'Precondition: mklink /J must create the junction '+ FRootLink);

  Refusal:= '';
  Handle:= holdFolderOpen(Dest);
  Assert.IsTrue(Handle <> INVALID_HANDLE_VALUE, 'Precondition: cannot open '+ Dest);
  try
    Assert.IsFalse(System.SysUtils.DirectoryExists(FRootLink, TRUE), 'Precondition: the open handle must hide the junction from DirectoryExists: '+ FRootLink);
    try
      MoveFolder(FVictim, FRootLink, TRUE);
    except
      on E: Exception do Refusal:= E.Message;
    end;
  finally
    CloseHandle(Handle);
  end;
  Assert.IsTrue(FileExists(Inner), 'MoveFolder: the source file must survive: '+ Inner);
  Assert.IsTrue(ContainsText(Refusal, 'would lie inside the source folder'), 'MoveFolder must refuse before it copies. Got: "'+ Refusal+ '"');
end;


{ An ordinary move into a folder that exists and already holds a subfolder of the same name must not be refused }
procedure TTestDeleteGuard.MoveFolder_IntoExistingFolder_MergesAndDeletesSource;
VAR Dest, Old: string;
begin
  buildPlainVictim;
  Dest:= TPath.Combine(FRoot, 'Dest');
  Old := TPath.Combine(Dest, 'Sub\old.txt');
  assertInsideRoot(FVictim);
  assertInsideRoot(Old);
  Assert.IsTrue(System.SysUtils.ForceDirectories(ExtractFileDir(Old)), 'Precondition: cannot create the folder of '+ Old);
  TFile.WriteAllText(Old, 'must survive');

  MoveFolder(FVictim, Dest, TRUE);
  waitGone(FVictim);

  Assert.IsTrue(FileExists(TPath.Combine(Dest, 'plain.txt')), 'MoveFolder must move the file of the root folder');
  Assert.IsTrue(FileExists(TPath.Combine(Dest, 'Sub\inner.txt')), 'MoveFolder must move the file of the subfolder');
  Assert.IsTrue(FileExists(Old), 'MoveFolder must keep what the destination already holds: '+ Old);
  Assert.IsFalse(DirectoryExists(FVictim), 'MoveFolder must delete the source: '+ FVictim);
end;


{ FRoot\Victim\'Space '\inside.txt. The plain form cannot make a folder with that name in the destination, so the file is not copied.
  MoveFolder must count it as failed and keep the source. A file that is skipped in silence is deleted with the source }
procedure TTestDeleteGuard.MoveFolder_SubfolderEndsInSpace_RaisesKeepsFile;
VAR SpaceDir, Inside, Dest, Failure: string;
    Stream: TFileStream;
begin
  SpaceDir:= FVictim+ '\Space ';
  Inside  := SpaceDir+ '\inside.txt';
  Dest    := TPath.Combine(FRoot, 'Dest');
  assertInsideRoot(FVictim);
  assertInsideRoot(Inside);
  assertInsideRoot(Dest);
  FLongTrees:= [SpaceDir];                      { TearDown removes it through the \\?\ form, the only one that reaches this name }
  Assert.IsTrue(System.SysUtils.ForceDirectories(FVictim), 'Precondition: cannot create '+ FVictim);
  Assert.IsTrue(System.SysUtils.CreateDir('\\?\'+ SpaceDir), 'Precondition: cannot create "'+ SpaceDir+ '"');
  Stream:= TFileStream.Create('\\?\'+ Inside, fmCreate);
  FreeAndNil(Stream);

  Failure:= '';
  try
    MoveFolder(FVictim, Dest, TRUE);
  except
    on E: Exception do Failure:= E.Message;
  end;
  Assert.IsTrue(FileExists('\\?\'+ Inside), 'MoveFolder: a file that was not copied must survive: '+ Inside);
  Assert.IsTrue(ContainsText(Failure, 'could not be copied'), 'MoveFolder must report the file it cannot copy. Got: "'+ Failure+ '"');
end;




{ # Paths over MAX_PATH (T155). Before the fix, the delete walked the plain form: everything below a path of
  260+ characters stayed, and so did every folder that held it }

function existsExt(CONST Path: string): Boolean;
begin
  Result:= System.SysUtils.DirectoryExists('\\?\'+ Path, FALSE);
end;


procedure TTestDeleteGuard.DeleteFolder_Over260Subfolder_DeletesAll;
VAR Mid, Long, Deep: string;
begin
  buildOver260Tree('M', Mid, Long, Deep);
  assertInsideRoot(Mid);

  DeleteFolder(Mid);

  Assert.IsFalse(existsExt(Long), 'DeleteFolder must delete the 300-character subfolder: '+ Long);
  Assert.IsFalse(existsExt(Mid),  'DeleteFolder must delete the folder itself: '+ Mid);
end;


{ The folder's own path is over MAX_PATH. Before the fix, DirectoryExists got the plain form, answered FALSE, and nothing was deleted }
procedure TTestDeleteGuard.DeleteFolder_Over260Root_DeletesIt;
VAR Mid, Long, Deep: string;
begin
  buildOver260Tree('M', Mid, Long, Deep);
  assertInsideRoot(Long);

  DeleteFolder(Long);

  Assert.IsFalse(existsExt(Long), 'DeleteFolder must delete the 300-character folder: '+ Long);
  Assert.IsTrue (existsExt(Mid),  'DeleteFolder must keep the folder that holds it: '+ Mid);
end;


{ Before the fix, the root was never removed (its long subfolder stayed), so EmptyDirectory raised after its 6 s wait }
procedure TTestDeleteGuard.EmptyDirectory_Over260Subfolder_EmptiesFolder;
VAR Mid, Long, Deep: string;
begin
  buildOver260Tree('M', Mid, Long, Deep);
  assertInsideRoot(Mid);

  EmptyDirectory(Mid);

  Assert.IsTrue (existsExt(Mid),  'EmptyDirectory must leave the folder itself: '+ Mid);
  Assert.IsFalse(existsExt(Long), 'EmptyDirectory must delete the 300-character subfolder: '+ Long);
end;


{ Before the fix, DirectoryExists got the plain form, answered FALSE, and nothing was deleted }
procedure TTestDeleteGuard.EmptyDirectory_Over260Root_EmptiesFolder;
VAR Mid, Long, Deep: string;
begin
  buildOver260Tree('M', Mid, Long, Deep);
  assertInsideRoot(Long);

  EmptyDirectory(Long);

  Assert.IsTrue (existsExt(Long), 'EmptyDirectory must re-create the 300-character folder: '+ Long);
  Assert.IsFalse(existsExt(Deep), 'EmptyDirectory must delete the subfolder: '+ Deep);
  Assert.IsFalse(FileExists('\\?\'+ Long+ '\inside.txt'), 'EmptyDirectory must delete the file: '+ Long+ '\inside.txt');
end;


{ Before the fix, the copy was complete, but everything below the long path stayed in the source }
procedure TTestDeleteGuard.MoveFolder_Over260Subfolder_MovesAll;
VAR Mid, Long, Deep, Dst, DstDeep: string;
begin
  buildOver260Tree('M', Mid, Long, Deep);
  Dst:= FRoot+ '\'+ StringOfChar('V', Length(Mid) - Length(FRoot) - 1);   { as long as Mid, so the copies are over MAX_PATH too }
  FLongTrees:= FLongTrees + [Dst];
  DstDeep:= Dst+ Copy(Deep, Length(Mid)+ 1, MaxInt);
  assertInsideRoot(Mid);
  assertInsideRoot(Dst);

  MoveFolder(Mid, Dst, TRUE);

  Assert.AreEqual(Int64(7), TFile.GetSize(DstDeep+ '\deeper.txt'), 'MoveFolder: the moved deeper.txt');   { TFile.GetSize adds the \\?\ prefix itself }
  Assert.IsFalse(existsExt(Mid), 'MoveFolder must delete the source: '+ Mid);
end;


{ The destination reaches into the source through a junction that lies past MAX_PATH: FRoot\JJJ...\LLL...\link -> the source.
  Before the fix, the guard resolved only the part of the path under MAX_PATH, so it saw no link, copied the source into
  itself, then deleted the source and the copy with it. The junction and its target lie inside FRoot. }
procedure TTestDeleteGuard.MoveFolder_IntoSourceThroughJunctionPast260_RaisesKeepsSource;
VAR Mid, Long, Deep, JMid, JLong, JDeep, Link, Dst, Refusal: string;
begin
  buildOver260Tree('M', Mid, Long, Deep);       { the source }
  buildOver260Tree('J', JMid, JLong, JDeep);    { holds the junction }
  FLongTrees:= [JMid, Mid];                     { TearDown: the tree with the junction first, so the link goes before its target }
  Link:= JLong+ '\link';
  Dst := Link+ '\Backup';
  assertInsideRoot(Mid);
  assertInsideRoot(Link);
  Assert.IsTrue(makeJunction(Link, Mid), 'Precondition: mklink /J must create the junction '+ Link);
  Assert.IsTrue(FileExists('\\?\'+ Link+ '\'+ ExtractFileName(Long)+ '\inside.txt'), 'Precondition: the source must be visible through the junction');

  Refusal:= '';
  try
    MoveFolder(Mid, Dst, TRUE);
  except
    on E: Exception do Refusal:= E.Message;
  end;
  { The guard's own message. A failed copy raises too, but only after it has copied part of the source into itself }
  Assert.IsTrue(ContainsText(Refusal, 'lies inside it'), 'MoveFolder must refuse a destination that a junction puts inside the source. Got: "'+ Refusal+ '"');
  Assert.IsTrue(FileExists('\\?\'+ Long+ '\inside.txt'), 'MoveFolder: the source file must survive: '+ Long+ '\inside.txt');
  Assert.IsFalse(existsExt(Mid+ '\Backup'), 'MoveFolder: nothing must be copied before the refusal: '+ Mid+ '\Backup');
end;




{ # ReplaceFolder }

{ FRoot\Target holds keep.txt. After the call it holds only the content of FRoot\Victim }
procedure TTestDeleteGuard.ReplaceFolder_TakesThePlace;
begin
  buildTarget;
  buildPlainVictim;
  assertInsideRoot(FVictim);
  assertInsideRoot(FTarget);

  ReplaceFolder(FVictim, FTarget);
  waitGone(FVictim);

  TRY
    Assert.IsTrue (FileExists(TPath.Combine(FTarget, 'plain.txt')), 'The file of the source is in the destination');
    Assert.IsTrue (FileExists(TPath.Combine(FTarget, 'Sub\inner.txt')), 'The file of the subfolder too');
    Assert.IsFalse(FileExists(FKeep), 'The old content of the destination is gone');
    Assert.IsFalse(DirectoryExists(FVictim), 'The source is moved, not copied');
    Assert.AreEqual(1, Integer(Length(TDirectory.GetDirectories(FRoot))), 'The renamed old folder is deleted');
  FINALLY
    System.SysUtils.RenameFile(FTarget, FVictim);     { TearDown knows these files under FVictim }
  END;
end;


{ The source is a junction to the destination, so the delete of the old folder would delete the files of the source }
procedure TTestDeleteGuard.ReplaceFolder_JunctionToDestination_RaisesKeepsBoth;
begin
  buildTarget;
  Assert.IsTrue(makeJunction(FRootLink, FTarget), 'Precondition: mklink /J must create the junction '+ FRootLink);
  assertInsideRoot(FRootLink);

  Assert.AreNotEqual('', ReplaceFolderRefusal(FRootLink, FTarget));
  Assert.WillRaise(
    procedure
    begin
      ReplaceFolder(FRootLink, FTarget);
    end,
    Exception);
  Assert.IsTrue(FileExists(FKeep), 'Nothing is deleted');
  Assert.IsTrue(isReparsePoint(FRootLink), 'The junction is still there');
end;


{ # Registration: only with --delete-tests }

{ Read here, in the initialization section, before DUnitX parses its options, so the fixture can stay unregistered. }
function deleteTestsRequested: Boolean;
VAR i: Integer;
begin
  for i:= 1 to ParamCount do
    if SameText(ParamStr(i), '--'+ DeleteTestsSwitch)
    then EXIT(TRUE);
  Result:= FALSE;
end;


{ DUnitX refuses an option it does not know (exit code 100), so the switch is registered.
  The shape of the DUnitX option 'dontshowignored' (DUnitX.OptionsDefinition.pas): a switch with no value. }
procedure registerDeleteTestsSwitch;
VAR Def: IOptionDefinition;
begin
  Def:= TOptionsRegistry.RegisterOption<Boolean>(DeleteTestsSwitch, 'dlt', 'Register the fixture Test.LightCore.IO.DeleteGuard, whose tests delete files inside C:\test delete\',
          procedure(Value: Boolean)
          begin
          end);
  Def.HasValue:= FALSE;
end;


INITIALIZATION
  registerDeleteTestsSwitch;
  if deleteTestsRequested
  then TDUnitX.RegisterTestFixture(TTestDeleteGuard);

end.
