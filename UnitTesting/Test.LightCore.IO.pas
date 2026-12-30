unit Test.LightCore.IO;

{=============================================================================================================
   2026.12.29
   Unit tests for LightCore.IO.pas
   Tests file/folder operations, path manipulation, and file type detection

   Run with: TestInsight or DUnitX console runner
=============================================================================================================}

interface

uses
  {$IFDEF MSWINDOWS} Winapi.Windows, {$ENDIF}   { First, so that the routines of the units below win }
  DUnitX.TestFramework,
  System.SysUtils,
  System.IOUtils,
  System.Classes,
  LightCore.IO;

type
  [TestFixture]
  TTestLightCoreIO = class
  private
    FTestDir: string;
    FTestFile: string;
    procedure CleanupTestDir;
    {$IFDEF MSWINDOWS}
    procedure MakeOver260Tree(out Mid, Long, Deep: string);
    {$ENDIF}
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { Path Conversion Tests }
    [Test]
    procedure TestConvert2LinuxPath;

    [Test]
    procedure TestConvert2DosPath;

    [Test]
    procedure TestTrailLinuxPath;

    [Test]
    procedure TestTrailLinuxPathEx;

    { Trail Tests }
    [Test]
    procedure TestTrail;

    [Test]
    procedure TestTrail_Empty;

    { Path Processing Tests }
    [Test]
    procedure TestExtractLastFolder;

    [Test]
    procedure TestExtractParentFolder;

    [Test]
    procedure TestTrimLastFolder;

    [Test]
    procedure TestSameFolder;

    [Test]
    procedure TestSameFolderFromFile;

    [Test]
    procedure TestIsSubfolder;

    [Test]
    procedure TestPathIsInFolder_Same;

    [Test]
    procedure TestPathIsInFolder_Empty;

    {$IFDEF MSWINDOWS}
    [Test]
    procedure TestPathIsInFolder_Cases;

    [Test]
    procedure TestPathIsInFolder_SlashesAndDots;

    [Test]
    procedure TestPathIsInFolder_Drive;

    [Test]
    procedure TestIsDriveRoot;

    [Test]
    procedure TestIsDriveRoot_OtherSpellings;

    [Test]
    procedure TestBytesToFileFlushed;

    [Test]
    procedure TestBytesToFileFlushed_Raises;

    [Test]
    procedure TestAtomicReplaceFileEx;

    [Test]
    procedure TestAtomicReplaceFileEx_Refused_GivesReason;

    [Test]
    procedure TestAtomicReplaceFileEx_NoTempFile_GivesReason;

    [Test]
    procedure TestOpenFileWaiting_ReadsWritesAndCloses;

    [Test]
    procedure TestOpenFileWaiting_LockEndsInTime;

    [Test]
    procedure TestOpenFileWaiting_StaysLocked_Raises;

    [Test]
    procedure TestOpenFileWaiting_NoSuchFile_RaisesAtOnce;

    [Test]
    procedure TestBackupFileDated;

    [Test]
    procedure TestBackupFileDated_ThreeInOneSecond;

    [Test]
    procedure TestBackupFileDated_CannotCopy_Raises;

    [Test]
    procedure TestRecycleOldBackups_ElevenCopies_TenKept;

    [Test]
    procedure TestRecycleOldBackups_NumbersOfOneSecond;

    [Test]
    procedure TestRecycleOldBackups_NoExtension;

    [Test]
    procedure TestRecycleOldBackups_LockedCopyDoesNotStopTheOthers;

    [Test]
    procedure TestRecycleOldBackups_BadParameters_NothingGone;

    [Test]
    procedure TestFolderAsOnDisk_SpellingOfTheDisk;

    [Test]
    procedure TestFolderAsOnDisk_NetworkPath_AsGiven;

    [Test]
    procedure TestFolderAsOnDisk_DotsAndWildcards_AsGiven;

    [Test]
    procedure TestDistinctFolderNames;

    [Test]
    procedure TestDistinctFolderNames_ParentsToo;

    [Test]
    procedure TestDistinctFolderNames_DriveRoot;

    [Test]
    procedure TestFolderNamesOf_SameFolderTwice_SameName;
    {$ENDIF}

    [Test]
    procedure TestBytesFromFile;

    [Test]
    procedure TestBytesFromFile_OpenForWriting;

    [Test]
    procedure TestBytesFromFile_Missing_Raises;

    [Test]
    procedure TestMakeUniqueFileName;

    [Test]
    procedure TestMakeUniqueFileName_NoExtension;

    [Test]
    procedure TestExtractFirstFolder;

    { Filename Manipulation Tests }
    [Test]
    procedure TestAppendToFileName;

    [Test]
    procedure TestAppendBeforeName;

    [Test]
    procedure TestReplaceOnlyName;

    [Test]
    procedure TestExtractOnlyName;

    [Test]
    procedure TestRemoveLastExtension;

    [Test]
    procedure TestForceExtension;

    [Test]
    procedure TestForceExtension_NoLeadingDot;

    [Test]
    procedure TestExtractFileExtUp;

    [Test]
    procedure TestAppendFileExtension;

    [Test]
    procedure TestChangeFilePath;

    { Auto-naming Tests }
    [Test]
    procedure TestIncrementFileName;

    [Test]
    procedure TestIncrementFileNameEx;

    [Test]
    procedure TestFileEndsInNumber;

    [Test]
    procedure TestAppendNumber2Filename;

    [Test]
    procedure TestMakeUniqueFolderName;

    { Directory Operations }
    [Test]
    procedure TestForceDirectoriesB;

    [Test]
    procedure TestForceDirectoriesB_NeverRaises;

    [Test]
    procedure TestForceDirectoriesE;

    [Test]
    procedure TestListFilesOf;

    [Test]
    procedure TestListDirectoriesOf;

    [Test]
    procedure TestListFilesAndFolderOf;

    [Test]
    procedure TestFolderIsEmpty;

    [Test]
    procedure TestDirectoryExists;

    [Test]
    procedure TestIsFolder;

    { File Type Detection }
    [Test]
    procedure TestIsJpg;

    [Test]
    procedure TestIsJp2;

    [Test]
    procedure TestIsPNG;

    [Test]
    procedure TestIsBMP;

    [Test]
    procedure TestIsGIF;

    [Test]
    procedure TestIsWebP;

    [Test]
    procedure TestIsImage;

    [Test]
    procedure TestAllImg_MatchesEveryIsImageExtension;

    [Test]
    procedure TestIsText;

    [Test]
    procedure TestIsDocument;

    [Test]
    procedure TestIsDelphi;

    [Test]
    procedure TestIsExec;

    [Test]
    procedure TestIsVideo;

    [Test]
    procedure TestIsThisType;

    [Test]
    procedure TestExtensionToMimeType;

    [Test]
    procedure TestExtensionFromMimeType;

    { Path Validity }
    [Test]
    procedure TestPathNameIsValid;

    [Test]
    procedure TestCorrectFilename;

    [Test]
    procedure TestCorrectFolder;

    [Test]
    procedure TestIsUnicode;

    [Test]
    procedure TestCheckPathLength;

    [Test]
    procedure TestShortenFileName;

    { Path Validation Tests }
    [Test]
    procedure TestPathHasValidColon_ValidPath;

    {$IFDEF MSWINDOWS}
    [Test]
    procedure TestPathHasValidColon_InvalidColon;
    {$ENDIF}

    [Test]
    procedure TestGetPosAfterExtendedPrefix_NoPrefix;

    {$IFDEF MSWINDOWS}
    [Test]
    procedure TestGetPosAfterExtendedPrefix_ExtendedPrefix;

    [Test]
    procedure TestGetPosAfterExtendedPrefix_UNCPrefix;

    { Reparse tags: which ones the delete walk treats as links }
    [Test]
    procedure TestIsReparseTagNameSurrogate;

    { File Locking Tests }
    [Test]
    procedure TestFileIsLockedRW_UnlockedFile;

    [Test]
    procedure TestFileIsLockedRW_NonExistentFile;

    [Test]
    procedure TestFileIsLockedR_NonExistentFile;

    [Test]
    procedure TestFileIsLockedR_UnlockedFile;

    [Test]
    procedure TestFileIsLockedRW_LockedFile;

    [Test]
    procedure TestFileIsLockedR_LockedFile;

    [Test]
    procedure TestCanCreateFile;

    [Test]
    procedure TestCanCreateFile_ExistingFile_NotDestroyed;

    [Test]
    procedure TestCanCreateFile_ReadOnlyFile_ReturnsFalse;

    [Test]
    procedure TestCanWriteToFolder;
    {$ENDIF}

    { File Operations }
    [Test]
    procedure TestCopyFile;

    [Test]
    procedure TestFileCopyQuick;

    [Test]
    procedure TestFileMoveTo;

    [Test]
    procedure TestFileMoveToDir;

    [Test]
    procedure TestFileMoveTo_Overwrite;

    [Test]
    procedure TestFileMoveToDir_Overwrite;

    [Test]
    procedure TestFileMoveTo_EmptyFrom_ReturnsFalse;

    [Test]
    procedure TestFileMoveTo_EmptyTo_ReturnsFalse;

    [Test]
    procedure TestFileMoveToDir_EmptyFrom_ReturnsFalse;

    [Test]
    procedure TestFileMoveToDir_EmptyTo_ReturnsFalse;

    [Test]
    procedure TestFileMoveTo_ExistingTarget_NoOverwrite;

    [Test]
    procedure TestFileMoveTo_ExistingTarget_Overwrite;

    [Test]
    procedure TestFileMoveToDir_ExistingTarget_NoOverwrite;

    [Test]
    procedure TestFileMoveToDir_ExistingTarget_Overwrite;

    [Test]
    procedure TestFileMoveTo_Overwrite_MissingSource_KeepsTarget;

    [Test]
    procedure TestFileMoveReplace_ExistingTarget_Replaced;

    [Test]
    procedure TestFileMoveReplace_NoTarget_Moved;

    [Test]
    procedure TestFileMoveReplace_MissingSource_KeepsTarget;

    {$IFDEF MSWINDOWS}
    [Test]
    procedure TestFileMoveReplace_LockedSource_KeepsTarget;
    {$ENDIF}

    [Test]
    procedure TestGetFileSize;

    [Test]
    procedure TestCompareFiles;

    [Test]
    procedure TestBytesToFile;

    [Test]
    procedure TestBytesToFile_EmptyData;

    { Backup Tests }
    [Test]
    procedure TestBackupFileBak;

    { Date/Time Formatting }
    [Test]
    procedure TestDateToStr_IO;

    [Test]
    procedure TestTimeToStr_IO;

    [Test]
    procedure TestDateTimeToStr_IO;

    { Drive Functions }
    [Test]
    procedure TestExtractDrive;

    [Test]
    procedure TestRemoveDrive;

    [Test]
    procedure TestValidDriveLetter;

    [Test]
    procedure TestDrive2Byte;

    [Test]
    procedure TestDrive2Char;

    { Special Folders }
    [Test]
    procedure TestGetTempFolder;

    [Test]
    procedure TestGetMyDocuments;

    [Test]
    procedure TestGetHomePath;

    { Utility Functions }
    [Test]
    procedure TestShortenText;

    [Test]
    procedure TestForcePathDelimiters;

    { Additional Special Folders }
    [Test]
    procedure TestGetLibraryPath;

    [Test]
    procedure TestGetCachePath;

    [Test]
    procedure TestGetPublicPath;

    { Time Extraction }
    [Test]
    procedure TestExtractTimeFromFileName;

    { Copy/Backup edge cases }
    [Test]
    procedure TestCopyFolder;

    [Test]
    procedure TestBackupFileIncrement;

    [Test]
    procedure TestBackupFileIncrement_ExtensionEndsInDigit_KeepsExtension;

    [Test]
    procedure TestBackupFileIncrement_SourceIsBak_KeepsName;

    [Test]
    procedure TestCopyFileTop_ShortSource_CopiesAll;

    [Test]
    procedure TestMergeFiles_OutputInSameFolder_SecondRun;

    [Test]
    procedure TestMergeTwoFiles_InputsUnchanged;

    { A failed copy, a long path, a long folder }
    [Test]
    procedure TestCopyFile_MissingSource_Logs;

    {$IFDEF MSWINDOWS}
    [Test]
    procedure TestCopyFile_LockedTarget_Logs;
    {$ENDIF}

    [Test]
    procedure TestExtractFilePath_LongPath;

    [Test]
    procedure TestListFilesOf_LongRoot_RaisesTyped;

    [Test]
    procedure TestForceDirectoriesB_RelativePath_Created;

    [Test]
    procedure TestListFilesOf_ExcludedFolder_KeepsFilesOfItsParent;

    [Test]
    procedure TestCopyFolder_EmptySubfolder_Created;

    [Test]
    procedure TestCopyFolder_FileFilter_NoEmptySubfolder;

    [Test]
    procedure TestCopyFolder_NoFiles_DestinationImpossible_NotZero;

    {$IFDEF MSWINDOWS}
    [Test]
    procedure TestListFilesOf_SubfolderEndsInSpace_Listed;

    [Test]
    procedure TestListFilesOf_LongSubfolder_Listed;

    { A subfolder of 300 characters, over MAX_PATH (260), with one more subfolder below it }
    [Test]
    procedure TestListFilesOf_Over260Subfolder_Listed;

    [Test]
    procedure TestGetFolderSize_Over260Subfolder;

    [Test]
    procedure TestGetFolderSize_UnreadableFile_NotSubtracted;

    [Test]
    procedure TestCopyFolder_Over260Subfolder;

    [Test]
    procedure TestMergeFiles_Over260Subfolder;
    { DeleteFolder, EmptyDirectory and MoveFolder over MAX_PATH: Test.LightCore.IO.DeleteGuard, which works under C:\test delete\ }

    { RecycleItemSilent. Its refusals are tested without any delete in Test.LightCore.IO.RecycleCheck }
    [Test]
    procedure TestRecycleItemSilent_File_GoneAndTrue;

    [Test]
    procedure TestRecycleItemSilent_EmptyName_Raises;
    {$ENDIF}

    [Test]
    procedure TestOpenFileWaiting_ReadOnlyFile_RaisesAtOnce;

    [Test]
    procedure TestRecycleOldBackups_NoRecycleBin_AllCopiesStay;

    [Test]
    procedure TestFolderAsOnDisk_ShortName_BecomesLong;
  end;


  {$IFDEF MSWINDOWS}
  { ListFilesOf, the whole contract. Windows only: the expected order is the one in which NTFS lists a folder (by name).
    The long paths and the folder that ends in a space are in the fixture above. }
  [TestFixture]
  TTestListFilesOf = class
  private
    FDir: string;   { No delimiter at the end }
    procedure addFile(CONST RelName: string);
    procedure checkList(CONST Expected: array of string; CONST Folder, FileType: string; CONST ReturnFullPath, DigSubdirectories: Boolean; CONST Msg: string; ExcludeFolders: TStrings= NIL);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure Order_FilesOfAFolderThenItsSubfolders;
    [Test]
    procedure TopLevelOnly;
    [Test]
    procedure FullPath_KeepsTheSpellingOfTheCaller;
    [Test]
    procedure FullPath_RelativeFolder;
    [Test]
    procedure NamesOnly_KeepsDuplicates;
    [Test]
    procedure Mask_AllFiles_IncludesNamesWithoutExtension;
    [Test]
    procedure Mask_SeveralTypes_CaseIgnored_FileListedOnce;
    [Test]
    procedure Mask_EmptyPartsAndSpaces;
    [Test]
    procedure Mask_MatchesTheNameNotTheFolder;
    [Test]
    procedure Mask_Invalid_RaisesOnlyWhenAFileIsTested;
    [Test]
    procedure HiddenAndSystem_Listed;
    [Test]
    procedure Exclude_OnlyWholeFolderNames;
    [Test]
    procedure Exclude_TheRoot_ListsOnlyItsOwnFiles;
    [Test]
    procedure EmptyFolder_EmptyList;
    [Test]
    procedure MissingFolder_Raises;
    [Test]
    procedure Junction_IsFollowed;
    [Test]
    procedure Junction_TargetGone_Skipped;
    [Test]
    procedure Junction_TargetHeldOpen_OwnFilesSkipped;
  end;


  { ListDirectoriesOf, the whole contract. Windows only, for the same reason }
  [TestFixture]
  TTestListDirectoriesOf = class
  private
    FDir: string;   { No delimiter at the end }
    procedure addFolder(CONST RelName: string);
    procedure checkList(CONST Expected: array of string; CONST Folder: string; CONST ReturnFullPath, DigSubdirectories: Boolean; CONST Msg: string);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure Order_FolderThenItsSubfolders;
    [Test]
    procedure TopLevelOnly;
    [Test]
    procedure NamesOnly_KeepsDuplicatesAndDots;
    [Test]
    procedure FullPath_KeepsTheSpellingOfTheCaller;
    [Test]
    procedure FullPath_RelativeFolder;
    [Test]
    procedure FilesAreNotListed_EmptyList;
    [Test]
    procedure HiddenAndSystem_Listed;
    [Test]
    procedure MissingFolder_Raises;
    [Test]
    procedure NameEndsInSpace_Listed;
    [Test]
    procedure Over260_ListedButNotEntered;
    [Test]
    procedure Junction_ListedAndFollowed;
    [Test]
    procedure Junction_TargetGone_Listed;
  end;
  {$ENDIF}

implementation

uses
  System.DateUtils,
  System.Masks,
  System.RegularExpressions,
  System.StrUtils,
  System.Types,
  LightCore.AppData,
  Test.RunFolder;

CONST
  MoveReplacePrefix = 'FileMoveReplace';   { FileMoveReplace deletes files (its renamed-aside old target), so its tests work under C:\test delete\ }
  RecycleSilentPrefix = 'RecycleSilent';   { RecycleItemSilent deletes files (to the Recycle Bin), so its tests work under C:\test delete\ }
  SafeSavePrefix = 'SafeSave';             { AtomicReplaceFileEx replaces files and RecycleOldBackups recycles them, so their tests work under C:\test delete\ }


procedure TTestLightCoreIO.Setup;
begin
  FTestDir:= TPath.Combine(TPath.GetTempPath, 'LightCoreIOTest_' + TGUID.NewGuid.ToString);
  TDirectory.CreateDirectory(FTestDir);
  FTestFile:= TPath.Combine(FTestDir, 'test.txt');
  TFile.WriteAllText(FTestFile, 'Test content');
end;


procedure TTestLightCoreIO.TearDown;
begin
  CleanupTestDir;
end;


procedure TTestLightCoreIO.CleanupTestDir;
begin
  if TDirectory.Exists(FTestDir)
  then TDirectory.Delete(FTestDir, True);
end;


{ Path Conversion Tests }

procedure TTestLightCoreIO.TestConvert2LinuxPath;
begin
  { Convert2LinuxPath only replaces \ with /, does not remove drive letter }
  Assert.AreEqual('c:/test/path/file.txt', Convert2LinuxPath('c:\test\path\file.txt'));
  Assert.AreEqual('c:/folder/', Convert2LinuxPath('c:\folder\'));
end;

procedure TTestLightCoreIO.TestConvert2DosPath;
begin
  Assert.AreEqual('\test\path\file.txt', Convert2DosPath('/test/path/file.txt'));
end;

procedure TTestLightCoreIO.TestTrailLinuxPath;
begin
  Assert.AreEqual('/test/path/', TrailLinuxPath('/test/path'));
  Assert.AreEqual('/test/path/', TrailLinuxPath('/test/path/'));
  Assert.AreEqual('', TrailLinuxPath(''));  { Empty returns empty }
end;

procedure TTestLightCoreIO.TestTrailLinuxPathEx;
begin
  Assert.AreEqual('/test/path/', TrailLinuxPathEx('test/path'));
  Assert.AreEqual('/test/path/', TrailLinuxPathEx('/test/path/'));
  Assert.AreEqual('', TrailLinuxPathEx(''));  { Empty returns empty }
end;


{ Trail Tests }

procedure TTestLightCoreIO.TestTrail;
begin
  Assert.AreEqual('c:\test\', Trail('c:\test'));
  Assert.AreEqual('c:\test\', Trail('c:\test\'));
end;

procedure TTestLightCoreIO.TestTrail_Empty;
begin
  Assert.AreEqual('', Trail(''));  { Empty returns empty, not crash }
end;


{ Path Processing Tests }

procedure TTestLightCoreIO.TestExtractLastFolder;
begin
  { ExtractLastFolder works on paths. 'c:\path\folder' is treated as a file, not folder }
  Assert.AreEqual('system', ExtractLastFolder('c:\windows\system\'));
  Assert.AreEqual('path', ExtractLastFolder('c:\path\folder'));  { 'folder' is treated as filename }
end;

procedure TTestLightCoreIO.TestExtractParentFolder;
begin
  { ExtractParentFolder uses TDirectory.GetParent which doesn't include trailing separator }
  Assert.AreEqual('c:\windows', ExtractParentFolder('c:\windows\system\'));
end;

procedure TTestLightCoreIO.TestTrimLastFolder;
begin
  Assert.AreEqual('c:\windows\', TrimLastFolder('c:\windows\system\'));
end;

procedure TTestLightCoreIO.TestSameFolder;
begin
  Assert.IsTrue(SameFolder('c:\Test\', 'c:\test\'));
  Assert.IsTrue(SameFolder('c:\Test', 'c:\Test\'));
  Assert.IsFalse(SameFolder('c:\Test1\', 'c:\Test2\'));
end;

procedure TTestLightCoreIO.TestSameFolderFromFile;
begin
  Assert.IsTrue(SameFolderFromFile('c:\Test\file1.txt', 'c:\Test\file2.txt'));
  Assert.IsTrue(SameFolderFromFile('c:\Test\', 'c:\Test\file.txt'));
  Assert.IsFalse(SameFolderFromFile('c:\Test1\file.txt', 'c:\Test2\file.txt'));
end;

procedure TTestLightCoreIO.TestIsSubfolder;
begin
  Assert.IsTrue(IsSubfolder('c:\Test\Sub\', 'c:\Test\'));
  Assert.IsTrue(IsSubfolder('c:\Test\', 'c:\Test\Sub\'));  { Order doesn't matter }
  Assert.IsFalse(IsSubfolder('c:\Test1\', 'c:\Test2\'));
end;


procedure TTestLightCoreIO.TestPathIsInFolder_Same;
VAR Sub: string;
begin
  Sub:= FTestDir + PathDelim + 'Sub';
  Assert.IsFalse(PathIsInFolder(FTestDir, FTestDir),                    'the same folder does not count by default');
  Assert.IsTrue (PathIsInFolder(FTestDir, FTestDir, TRUE),              'the same folder');
  Assert.IsTrue (PathIsInFolder(FTestDir + PathDelim, FTestDir, TRUE),  'a delimiter at the end of the path');
  Assert.IsTrue (PathIsInFolder(FTestDir, FTestDir + PathDelim, TRUE),  'a delimiter at the end of the folder');
  Assert.IsTrue (PathIsInFolder(Sub, FTestDir),                         'below');
  Assert.IsTrue (PathIsInFolder(Sub, FTestDir, TRUE),                   'below, the same counts too');
  Assert.IsFalse(PathIsInFolder(FTestDir, Sub, TRUE),                   'the parent is not in its subfolder');
  Assert.IsFalse(PathIsInFolder(FTestDir + 'X', FTestDir, TRUE),        'a folder name that only starts the same');
end;


{ ExpandFileName('') gives the current folder, so an empty text must never reach it }
procedure TTestLightCoreIO.TestPathIsInFolder_Empty;
begin
  Assert.IsFalse(PathIsInFolder('', GetCurrentDir, TRUE),    'no path');
  Assert.IsFalse(PathIsInFolder('   ', GetCurrentDir, TRUE), 'a blank path');
  Assert.IsFalse(PathIsInFolder(GetCurrentDir, '', TRUE),    'no folder');
  Assert.IsFalse(PathIsInFolder('', '', TRUE),               'neither');
end;


{$IFDEF MSWINDOWS}
{ Pure text: no drive is touched }
procedure TTestLightCoreIO.TestPathIsInFolder_Cases;
begin
  Assert.IsTrue (PathIsInFolder('C:\A\B\x.md', 'c:\a\'));
  Assert.IsTrue (PathIsInFolder('c:\a', 'C:\A', TRUE), 'the same folder in another case');
  Assert.IsFalse(PathIsInFolder('C:\AB\x.md', 'C:\A'), 'a folder name that only starts the same');
  Assert.IsFalse(PathIsInFolder('\\server\share\x.md', ''), 'no folder');
  Assert.IsFalse(PathIsInFolder('\\server\share\x.md', '   '), 'a blank folder');
end;


procedure TTestLightCoreIO.TestPathIsInFolder_SlashesAndDots;
begin
  Assert.IsTrue (PathIsInFolder('C:\A\B\x.md', 'C:/A'),       'slashes in the folder');
  Assert.IsTrue (PathIsInFolder('C:/A/B/x.md', 'C:\A'),       'slashes in the file name');
  Assert.IsTrue (PathIsInFolder('C:\A\B\x.md', 'c:/a/'),      'slashes, other case, trailing slash');
  Assert.IsTrue (PathIsInFolder('C:\A\B\x.md', 'C:\Z\..\A'),  'a folder with ..');
  Assert.IsFalse(PathIsInFolder('C:\AB\x.md',  'C:/A'),       'a folder name that only starts the same');
end;


{ 'C:' is the drive here, on both sides, and not the current folder of that drive }
procedure TTestLightCoreIO.TestPathIsInFolder_Drive;
begin
  Assert.IsTrue (PathIsInFolder('C:\A', 'C:'),          'a folder on a drive');
  Assert.IsTrue (PathIsInFolder('C:\A', 'C:\'),         'a drive with a backslash');
  Assert.IsFalse(PathIsInFolder('D:\A', 'C:\'),         'another drive');
  Assert.IsTrue (PathIsInFolder('C:', 'C:\', TRUE),     'the drive is the same as its root');
  Assert.IsFalse(PathIsInFolder('C:', 'C:\'),           'the drive does not lie in itself');
  Assert.IsTrue (PathIsInFolder('\\server\share\A', '\\server\share'), 'a folder on a share');
end;


{ Asserted directly and not through a routine that walks a folder: a wrong answer there would walk a whole drive }
procedure TTestLightCoreIO.TestIsDriveRoot;
begin
  Assert.IsTrue (IsDriveRoot('C:'),   'a drive without a backslash');
  Assert.IsTrue (IsDriveRoot('C:\'),  'a drive with a backslash');
  Assert.IsTrue (IsDriveRoot(' d:\ '), 'trimmed, without case');
  Assert.IsTrue (IsDriveRoot('\\server\share'),  'a share');
  Assert.IsTrue (IsDriveRoot('\\server\share\'), 'a share with a backslash');
  Assert.IsTrue (IsDriveRoot(''),                  'an empty text counts as a drive');
  Assert.IsFalse(IsDriveRoot('C:\Projects'),           'a folder on a drive');
  Assert.IsFalse(IsDriveRoot('\\server\share\folder'), 'a folder on a share');
end;


{ Spellings that DirectoryExists accepts as the whole drive, but that a text compare alone would let through }
procedure TTestLightCoreIO.TestIsDriveRoot_OtherSpellings;
begin
  Assert.IsTrue (IsDriveRoot('C:/'),            'a forward slash');
  Assert.IsTrue (IsDriveRoot('C:\\'),           'two backslashes');
  Assert.IsTrue (IsDriveRoot('C:\Projects\..'), 'a folder and its parent');
  Assert.IsFalse(IsDriveRoot('C:/Projects'),    'a folder written with a forward slash');
  Assert.IsFalse(IsDriveRoot('C:\Projects\.'),  'a folder and a dot');
end;


procedure TTestLightCoreIO.TestBytesToFileFlushed;
VAR Path: string;
begin
  Path:= TPath.Combine(FTestDir, 'flushed.bin');
  BytesToFileFlushed(Path, TBytes.Create(1, 0, 255, 26, 13));
  Assert.AreEqual<TBytes>(TBytes.Create(1, 0, 255, 26, 13), TFile.ReadAllBytes(Path));
  BytesToFileFlushed(Path, TBytes.Create(7, 8));
  Assert.AreEqual<TBytes>(TBytes.Create(7, 8), TFile.ReadAllBytes(Path), 'a longer file is replaced, not only its start');
  BytesToFileFlushed(Path, NIL);
  Assert.AreEqual(0, Integer(Length(TFile.ReadAllBytes(Path))), 'no bytes give an empty file');
end;


procedure TTestLightCoreIO.TestBytesToFileFlushed_Raises;
VAR Stream: TFileStream;
begin
  Stream:= TFileStream.Create(FTestFile, fmOpenRead OR fmShareExclusive);
  TRY
    Assert.WillRaise(procedure begin BytesToFileFlushed(FTestFile, TBytes.Create(1)); end, EFCreateError, 'a locked file');
  FINALLY
    FreeAndNil(Stream);
  END;
  Assert.AreEqual('Test content', TFile.ReadAllText(FTestFile), 'the locked file is as before');
end;


procedure TTestLightCoreIO.TestAtomicReplaceFileEx;
VAR Folder, Temp, Final: string;
begin
  Folder:= NewDeleteTestFolder(SafeSavePrefix);
  TRY
    Temp := Folder + 'data.tmp';
    Final:= Folder + 'data.txt';
    TFile.WriteAllText(Temp, 'first');
    AtomicReplaceFileEx(Temp, Final);
    Assert.AreEqual('first', TFile.ReadAllText(Final), 'the first save, with no old file');
    Assert.IsFalse(FileExists(Temp), 'the temporary file is gone');

    TFile.WriteAllText(Temp, 'second');
    AtomicReplaceFileEx(Temp, Final);
    Assert.AreEqual('second', TFile.ReadAllText(Final), 'the old file is replaced');
    Assert.IsFalse(FileExists(Temp), 'the temporary file is gone again');
  FINALLY
    DeleteDeleteTestFolder(Folder, SafeSavePrefix);
  END;
end;


{ The error number of Windows, or 0 when the swap succeeded }
function replaceError(CONST Temp, Final: string; OUT Reason: string): Integer;
begin
  Result:= 0;
  Reason:= '';
  TRY
    AtomicReplaceFileEx(Temp, Final);
  EXCEPT
    on E: EOSError do
     begin
      Result:= E.ErrorCode;
      Reason:= E.Message;
     end;
  END;
end;


{ Windows refuses to replace a read-only file, and to move a file that is open without sharing }
procedure TTestLightCoreIO.TestAtomicReplaceFileEx_Refused_GivesReason;
VAR
  Folder, Temp, Final, Reason: string;
  Holder: TFileStream;
begin
  Folder:= NewDeleteTestFolder(SafeSavePrefix);
  TRY
    Temp := Folder + 'data.tmp';
    Final:= Folder + 'data.txt';
    TFile.WriteAllText(Temp,  'new');
    TFile.WriteAllText(Final, 'old');

    Assert.IsTrue(SetFileAttributes(PChar(Final), FILE_ATTRIBUTE_READONLY), 'Precondition: a read-only file');
    TRY
      Assert.AreEqual(5, replaceError(Temp, Final, Reason), 'a read-only file: ERROR_ACCESS_DENIED');
      Assert.Contains(Reason, SysErrorMessage(5), FALSE, 'the text of Windows');
      Assert.IsFalse(AtomicReplaceFile(Temp, Final), 'AtomicReplaceFile answers FALSE and raises nothing');
    FINALLY
      SetFileAttributes(PChar(Final), FILE_ATTRIBUTE_NORMAL);
    END;

    Holder:= TFileStream.Create(Temp, fmOpenRead OR fmShareExclusive);
    TRY
      Assert.AreEqual(32, replaceError(Temp, Final, Reason), 'a temporary file that is still open: ERROR_SHARING_VIOLATION');
      Assert.Contains(Reason, SysErrorMessage(32), FALSE, 'the text of Windows');
    FINALLY
      FreeAndNil(Holder);
    END;

    Assert.AreEqual('old', TFile.ReadAllText(Final), 'the old file is as before');
    Assert.AreEqual('new', TFile.ReadAllText(Temp),  'the temporary file is still there');
  FINALLY
    DeleteDeleteTestFolder(Folder, SafeSavePrefix);
  END;
end;


procedure TTestLightCoreIO.TestAtomicReplaceFileEx_NoTempFile_GivesReason;
VAR Folder, Reason: string;
begin
  Folder:= NewDeleteTestFolder(SafeSavePrefix);
  TRY
    TFile.WriteAllText(Folder + 'data.txt', 'old');
    Assert.AreEqual(2, replaceError(Folder + 'data.tmp', Folder + 'data.txt', Reason), 'ERROR_FILE_NOT_FOUND');
    Assert.AreEqual('old', TFile.ReadAllText(Folder + 'data.txt'), 'the old file is as before');
  FINALLY
    DeleteDeleteTestFolder(Folder, SafeSavePrefix);
  END;
end;


procedure TTestLightCoreIO.TestOpenFileWaiting_ReadsWritesAndCloses;
VAR
  Stream: THandleStream;
  Other: TFileStream;
  Bytes: TBytes;
begin
  Stream:= OpenFileWaiting(FTestFile, 0);
  TRY
    SetLength(Bytes, Stream.Size);
    Stream.ReadBuffer(Bytes, Length(Bytes));
    Assert.AreEqual('Test content', TEncoding.ASCII.GetString(Bytes), 'it reads');

    Other:= TFileStream.Create(FTestFile, fmOpenRead OR fmShareDenyNone);
    TRY
      Assert.AreEqual(12, Integer(Other.Size), 'another program can read the file meanwhile');
    FINALLY
      FreeAndNil(Other);
    END;
    Assert.WillRaise(procedure begin TFileStream.Create(FTestFile, fmOpenWrite OR fmShareDenyNone).Free; end, EFOpenError, 'another program cannot write it meanwhile');

    Bytes:= TEncoding.ASCII.GetBytes('Best');
    Stream.Position:= 0;
    Stream.WriteBuffer(Bytes, Length(Bytes));
  FINALLY
    FreeAndNil(Stream);
  END;

  Assert.AreEqual('Best content', TFile.ReadAllText(FTestFile), 'it writes');
  Assert.IsFalse(FileIsLockedRW(FTestFile), 'the freed stream has closed the file');
end;


{ Another thread holds the file for half a second }
procedure TTestLightCoreIO.TestOpenFileWaiting_LockEndsInTime;
VAR
  Holder: TFileStream;
  Stream: THandleStream;
  Releaser: TThread;
  Start: UInt64;
  Waited: Int64;
begin
  Stream:= NIL;
  Holder:= TFileStream.Create(FTestFile, fmOpenReadWrite OR fmShareExclusive);
  Start := GetTickCount64;
  Releaser:= TThread.CreateAnonymousThread(
    procedure
    begin
      Sleep(500);
      FreeAndNil(Holder);
    end);
  Releaser.FreeOnTerminate:= FALSE;
  Releaser.Start;
  TRY
    Stream:= OpenFileWaiting(FTestFile, 30000);
    Waited:= GetTickCount64 - Start;
    Assert.AreEqual(12, Integer(Stream.Size), 'the file is open');
    Assert.IsTrue(Waited >= 400,   'it had to wait for the other one, ms: '+ IntToStr(Waited));
    Assert.IsTrue(Waited <  4000,  'it opens the file soon after it is free, ms: '+ IntToStr(Waited));
  FINALLY
    Releaser.WaitFor;
    FreeAndNil(Releaser);
    FreeAndNil(Stream);
  END;
end;


procedure TTestLightCoreIO.TestOpenFileWaiting_StaysLocked_Raises;
VAR
  Holder: TFileStream;
  Start: UInt64;
  Waited: Int64;
  Reason: string;
begin
  Reason:= '';
  Holder:= TFileStream.Create(FTestFile, fmOpenRead OR fmShareExclusive);
  TRY
    Start:= GetTickCount64;
    TRY
      OpenFileWaiting(FTestFile, 300).Free;
    EXCEPT
      on E: EStreamError do Reason:= E.Message;
    END;
    Waited:= GetTickCount64 - Start;
    Assert.AreEqual('Cannot open the file '+ FTestFile+ ': '+ SysErrorMessage(32), Reason, 'ERROR_SHARING_VIOLATION');
    Assert.IsTrue(Waited >= 300,  'it waits the whole time, ms: '+ IntToStr(Waited));
    Assert.IsTrue(Waited <  2500, 'and not much longer, ms: '+ IntToStr(Waited));

    Start:= GetTickCount64;
    Assert.WillRaise(procedure begin OpenFileWaiting(FTestFile, 0).Free; end, EStreamError, 'one try');
    Waited:= GetTickCount64 - Start;
    Assert.IsTrue(Waited < 2000, 'no wait at all, ms: '+ IntToStr(Waited));
  FINALLY
    FreeAndNil(Holder);
  END;
end;


procedure TTestLightCoreIO.TestOpenFileWaiting_NoSuchFile_RaisesAtOnce;
VAR
  Start: UInt64;
  Waited: Int64;
begin
  Start:= GetTickCount64;
  Assert.WillRaise(procedure begin OpenFileWaiting(FTestFile + '.missing', 30000).Free; end, EStreamError);
  Waited:= GetTickCount64 - Start;
  Assert.IsTrue(Waited < 15000, 'a missing file is not waited for, ms: '+ IntToStr(Waited));
  Assert.IsFalse(FileExists(FTestFile + '.missing'), 'it creates no file');
end;


procedure TTestLightCoreIO.TestBackupFileDated;
VAR Name, Before, After, DestFolder: string;
begin
  DestFolder:= FTestDir + '\Copies\Old';
  Before:= 'test - '+ FormatDateTime('yyyy"-"mm"-"dd hhnnss', Now)+ '.txt';
  Name  := BackupFileDated(FTestFile, DestFolder);
  After := 'test - '+ FormatDateTime('yyyy"-"mm"-"dd hhnnss', Now)+ '.txt';

  Assert.AreEqual('Test content', TFile.ReadAllText(Name), 'the copy, in a folder that did not exist');
  Assert.AreEqual(DestFolder, ExtractFileDir(Name));
  Name:= ExtractFileName(Name);
  Assert.IsTrue(TRegEx.IsMatch(Name, '^test - \d{4}-\d\d-\d\d \d{6}\.txt$'), 'the form of the name: '+ Name);
  Assert.IsTrue((Name >= Before) AND (Name <= After), 'the time in the name is now: '+ Name);
  Assert.AreEqual('Test content', TFile.ReadAllText(FTestFile), 'the file itself stays');
end;


procedure TTestLightCoreIO.TestBackupFileDated_ThreeInOneSecond;
VAR First, Second, Third: string;
begin
  while MilliSecondOf(Now) > 300 do Sleep(10);         { So that the three copies are made in the same second }
  First := BackupFileDated(FTestFile, FTestDir);
  TFile.WriteAllText(FTestFile, 'Changed');
  Second:= BackupFileDated(FTestFile, FTestDir);
  Third := BackupFileDated(FTestFile, FTestDir);

  Assert.AreEqual(ChangeFileExt(First, '')+ ' (2).txt', Second);
  Assert.AreEqual(ChangeFileExt(First, '')+ ' (3).txt', Third);
  Assert.AreEqual('Test content', TFile.ReadAllText(First), 'the first copy is not overwritten');
  Assert.AreEqual('Changed', TFile.ReadAllText(Second));
end;


procedure TTestLightCoreIO.TestBackupFileDated_CannotCopy_Raises;
VAR Holder: TFileStream;
begin
  Assert.WillRaise(procedure begin BackupFileDated(FTestDir + '\missing.txt', FTestDir); end, EFileNotFoundException, 'no such file');
  Assert.WillRaiseDescendant(procedure begin BackupFileDated(FTestFile, FTestFile + '\Sub'); end, EInOutError, 'a folder that cannot be made');
  Holder:= TFileStream.Create(FTestFile, fmOpenRead OR fmShareExclusive);
  TRY
    Assert.WillRaise(procedure begin BackupFileDated(FTestFile, FTestDir); end, EInOutError, 'a locked file');
  FINALLY
    FreeAndNil(Holder);
  END;
  Assert.AreEqual(1, Integer(Length(TDirectory.GetFiles(FTestDir))), 'no half copy is left');
end;


procedure makeFiles(CONST Folder: string; CONST Names: TArray<string>);
VAR Name: string;
begin
  for Name in Names do
    TFile.WriteAllText(Folder + Name, 'throwaway file of a test');
end;


{ The files of a folder, sorted, with | between them }
function namesIn(CONST Folder: string): string;
VAR
  List: TStringList;
  FileName: string;
begin
  List:= TStringList.Create;
  TRY
    List.UseLocale:= FALSE;
    for FileName in TDirectory.GetFiles(Folder) do
      List.Add(ExtractFileName(FileName));
    List.Sort;
    Result:= string.Join('|', List.ToStringArray);
  FINALLY
    FreeAndNil(List);
  END;
end;


{ TRUE when the Recycle Bin of that drive holds a file that lay at FullName.
  Windows keeps the old path of each recycled file, as UTF-16, in a small file '$I...' in '<drive>\$Recycle.Bin\<user>\'. }
function isInRecycleBin(CONST FullName: string): Boolean;
VAR
  Root: string;
  User, Info: TSearchRec;
begin
  Result:= FALSE;
  Root:= ExtractFileDrive(FullName) + '\$Recycle.Bin\';
  if FindFirst(Root + 'S-*', faAnyFile, User) <> 0 then EXIT;
  TRY
    repeat
      if FindFirst(Root + User.Name + '\$I*', faAnyFile, Info) = 0 then         { The folder of another user cannot be read }
        TRY
          repeat
            if (Info.TimeStamp > Now - 1 / 24)
            AND ContainsText(TEncoding.Unicode.GetString(TFile.ReadAllBytes(Root + User.Name + '\' + Info.Name)), FullName)
            then EXIT(TRUE);
          until FindNext(Info) <> 0;
        FINALLY
          System.SysUtils.FindClose(Info);
        END;
    until FindNext(User) <> 0;
  FINALLY
    System.SysUtils.FindClose(User);
  END;
end;


procedure TTestLightCoreIO.TestRecycleOldBackups_ElevenCopies_TenKept;
VAR
  Folder, Name: string;
  Others: TArray<string>;
begin
  Others:= ['Notes.md', 'Notes - 2020-01-01 101010.txt', 'Notes - 2020-01-01.md', 'Notes - 2020-01-01 10101x.md', 'Notes - 2020-01-01 101010 (x).md',
            'Notes - 2020.01.01 101010.md', 'Notes - 2020-01-01 101010 - mine.md', 'Notes - old - 2020-01-01 101010.md', 'My Notes - 2020-01-01 101010.md'];
  Folder:= NewDeleteTestFolder(SafeSavePrefix);
  TRY
    Assert.IsTrue(DriveHasRecycleBin(Folder), 'Precondition: a drive with a Recycle Bin');
    makeFiles(Folder, Others);
    makeFiles(Folder, ['Notes - 2026-01-02 000000.md', 'Notes - 2026-01-01 235959.md', 'Notes - 2026-01-03 000000.md', 'Notes - 2026-02-01 000000.md', 'Notes - 2026-02-02 000000.md',
                       'Notes - 2026-02-03 000000.md', 'Notes - 2026-02-04 000000.md', 'Notes - 2026-02-05 000000.md', 'Notes - 2026-02-06 000000.md', 'Notes - 2026-02-07 000000.md']);
    RecycleOldBackups('C:\Work\Notes.md', Folder + 'Notes - 2026-02-07 000000.md', 10);
    Assert.IsTrue(FileExists(Folder + 'Notes - 2026-01-01 235959.md'), 'ten copies: all stay');

    makeFiles(Folder, ['Notes - 2026-02-08 000000.md']);
    RecycleOldBackups('C:\Work\Notes.md', Folder + 'Notes - 2026-02-08 000000.md', 10);
    Assert.IsFalse(FileExists(Folder + 'Notes - 2026-01-01 235959.md'), 'eleven copies: the oldest one is gone');
    Assert.IsTrue (isInRecycleBin(Folder + 'Notes - 2026-01-01 235959.md'), 'it is in the Recycle Bin, not deleted for good');
    Assert.IsTrue (FileExists(Folder + 'Notes - 2026-01-02 000000.md'), 'the next one stays');
    for Name in Others do
      Assert.IsTrue(FileExists(Folder + Name), 'no copy of Notes.md, so it stays: '+ Name);
    Assert.AreEqual(19, Integer(Length(TDirectory.GetFiles(Folder))), 'ten copies and nine other files');
  FINALLY
    DeleteDeleteTestFolder(Folder, SafeSavePrefix);
  END;
end;


{ (10) is newer than (9), and the copy without a number is the first of its second. A hidden copy counts too.
  The new copy stays even when its time is the oldest, for example after the clock was set back. }
procedure TTestLightCoreIO.TestRecycleOldBackups_NumbersOfOneSecond;
VAR Folder: string;
begin
  Folder:= NewDeleteTestFolder(SafeSavePrefix);
  TRY
    makeFiles(Folder, ['Notes - 2026-01-01 000000.md', 'Notes - 2026-01-02 000000.md', 'Notes - 2026-01-02 000000 (2).md', 'Notes - 2026-01-02 000000 (9).md', 'Notes - 2026-01-02 000000 (10).md']);
    Assert.IsTrue(SetFileAttributes(PChar(Folder + 'Notes - 2026-01-02 000000 (2).md'), FILE_ATTRIBUTE_HIDDEN), 'Precondition: a hidden copy');
    RecycleOldBackups('Notes.md', Folder + 'Notes - 2026-01-01 000000.md', 4);
    Assert.AreEqual('Notes - 2026-01-01 000000.md|Notes - 2026-01-02 000000 (10).md|Notes - 2026-01-02 000000 (2).md|Notes - 2026-01-02 000000 (9).md', namesIn(Folder), 'the copy without a number is the oldest');
    RecycleOldBackups('Notes.md', Folder + 'Notes - 2026-01-01 000000.md', 3);
    Assert.AreEqual('Notes - 2026-01-01 000000.md|Notes - 2026-01-02 000000 (10).md|Notes - 2026-01-02 000000 (9).md', namesIn(Folder));
  FINALLY
    DeleteDeleteTestFolder(Folder, SafeSavePrefix);
  END;
end;


procedure TTestLightCoreIO.TestRecycleOldBackups_NoExtension;
VAR Folder: string;
begin
  Folder:= NewDeleteTestFolder(SafeSavePrefix);
  TRY
    makeFiles(Folder, ['README - 2026-01-01 000000', 'README - 2026-01-01 000000 (2)', 'README - 2026-01-01 000000.md']);
    RecycleOldBackups('README', Folder + 'README - 2026-01-01 000000 (2)', 1);
    Assert.AreEqual('README - 2026-01-01 000000 (2)|README - 2026-01-01 000000.md', namesIn(Folder), 'the copy of README.md is another file');
  FINALLY
    DeleteDeleteTestFolder(Folder, SafeSavePrefix);
  END;
end;


procedure TTestLightCoreIO.TestRecycleOldBackups_LockedCopyDoesNotStopTheOthers;
VAR
  Folder: string;
  Holder: TFileStream;
begin
  Folder:= NewDeleteTestFolder(SafeSavePrefix);
  TRY
    makeFiles(Folder, ['Notes - 2026-01-01 000000.md', 'Notes - 2026-01-02 000000.md', 'Notes - 2026-01-03 000000.md']);
    Holder:= TFileStream.Create(Folder + 'Notes - 2026-01-01 000000.md', fmOpenRead OR fmShareExclusive);
    TRY
      RecycleOldBackups('Notes.md', Folder + 'Notes - 2026-01-03 000000.md', 1);
      Assert.AreEqual('Notes - 2026-01-01 000000.md|Notes - 2026-01-03 000000.md', namesIn(Folder), 'the locked copy and the new one');
    FINALLY
      FreeAndNil(Holder);
    END;
    RecycleOldBackups('Notes.md', Folder + 'Notes - 2026-01-03 000000.md', 1);
    Assert.AreEqual('Notes - 2026-01-03 000000.md', namesIn(Folder), 'the next call takes the copy that is free now');
  FINALLY
    DeleteDeleteTestFolder(Folder, SafeSavePrefix);
  END;
end;


procedure TTestLightCoreIO.TestRecycleOldBackups_BadParameters_NothingGone;
VAR Folder: string;
begin
  Folder:= NewDeleteTestFolder(SafeSavePrefix);
  TRY
    makeFiles(Folder, ['Notes - 2026-01-01 000000.md', 'Notes - 2026-01-02 000000.md']);
    Assert.WillRaise(procedure begin RecycleOldBackups('Notes.md', Folder + 'Notes - 2026-01-02 000000.md', 0); end, EArgumentException, 'no copy to keep');
    Assert.WillRaise(procedure begin RecycleOldBackups('Notes.md', '', 1); end, EArgumentException, 'no new copy');
    Assert.AreEqual('Notes - 2026-01-01 000000.md|Notes - 2026-01-02 000000.md', namesIn(Folder));
  FINALLY
    DeleteDeleteTestFolder(Folder, SafeSavePrefix);
  END;
end;


procedure TTestLightCoreIO.TestFolderAsOnDisk_SpellingOfTheDisk;
VAR Folder, OnDisk: string;
begin
  Folder:= FTestDir + '\Harbor Town';
  TDirectory.CreateDirectory(Folder);
  OnDisk:= '\'+ ExtractFileName(FTestDir)+ '\Harbor Town';
  Assert.EndsWith(OnDisk, FolderAsOnDisk(LowerCase(Folder) + '\'), FALSE);
  Assert.EndsWith(OnDisk, FolderAsOnDisk(StringReplace(UpperCase(Folder), '\', '/', [rfReplaceAll])), FALSE, 'forward slashes');
  Assert.AreEqual(UpCase(Folder[1]), FolderAsOnDisk(LowerCase(Folder))[1], 'a capital drive letter');
  Assert.EndsWith('\Harbor Town\gone', FolderAsOnDisk(LowerCase(Folder) + '\gone'), FALSE, 'a part that does not exist stays as given');
  Assert.AreEqual('C:\', FolderAsOnDisk('c:\'), FALSE);
  Assert.AreEqual('C:\', FolderAsOnDisk('c:'), FALSE);
  Assert.AreEqual('', FolderAsOnDisk(''), FALSE);
end;


{ The Windows folder in the form \\?\C:\... begins as a network path does, but it exists on every PC: a lookup would correct its letters }
procedure TTestLightCoreIO.TestFolderAsOnDisk_NetworkPath_AsGiven;
VAR Existing: string;
begin
  Existing:= '\\?\' + UpperCase(ExcludeTrailingPathDelimiter(System.SysUtils.GetEnvironmentVariable('SystemRoot'))) + '\SYSTEM32';
  Assert.IsTrue(System.SysUtils.DirectoryExists(Existing), 'Precondition: the folder of the test');
  Assert.AreEqual(Existing, FolderAsOnDisk(Existing), FALSE);
  Assert.AreEqual('\\NoSuchServer\share\Harbor Town', FolderAsOnDisk('\\NoSuchServer\share\Harbor Town\'), FALSE);
  Assert.AreEqual('\\NoSuchServer\share\Harbor',      FolderAsOnDisk('//NoSuchServer/share/Harbor'), FALSE);
end;


procedure TTestLightCoreIO.TestFolderAsOnDisk_DotsAndWildcards_AsGiven;
VAR Folder, OnDisk: string;
begin
  Folder:= FTestDir + '\Harbor';
  TDirectory.CreateDirectory(Folder);
  OnDisk:= '\'+ ExtractFileName(FTestDir);
  Assert.EndsWith(OnDisk+ '\Harbor\..\Harbor', FolderAsOnDisk(LowerCase(Folder) + '\..\harbor'), FALSE);
  Assert.EndsWith(OnDisk+ '\.\Harbor', FolderAsOnDisk(LowerCase(FTestDir) + '\.\harbor'), FALSE);
  Assert.EndsWith(OnDisk+ '\*', FolderAsOnDisk(LowerCase(FTestDir) + '\*'), FALSE);
  Assert.EndsWith(OnDisk+ '\harbo?', FolderAsOnDisk(LowerCase(FTestDir) + '\harbo?'), FALSE, 'the folder Harbor fits, but it is not meant');
end;


procedure TTestLightCoreIO.TestOpenFileWaiting_ReadOnlyFile_RaisesAtOnce;
VAR
  Start: UInt64;
  Waited: Int64;
begin
  Assert.IsTrue(SetFileAttributes(PChar(FTestFile), FILE_ATTRIBUTE_READONLY), 'Precondition: a read-only file');
  TRY
    Start:= GetTickCount64;
    Assert.WillRaise(procedure begin OpenFileWaiting(FTestFile, 6000).Free; end, EStreamError);
    Waited:= GetTickCount64 - Start;
  FINALLY
    SetFileAttributes(PChar(FTestFile), FILE_ATTRIBUTE_NORMAL);
  END;
  Assert.IsTrue(Waited < 4000, 'no right to write: waiting would not help, ms: '+ IntToStr(Waited));
end;


{ A drive letter made with subst has no Recycle Bin: a file "recycled" there is deleted for good }
procedure TTestLightCoreIO.TestRecycleOldBackups_NoRecycleBin_AllCopiesStay;
VAR
  Folder, Drive: string;
  Letter: Char;
begin
  Drive:= '';
  for Letter:= 'D' to 'Z' do
    if (Winapi.Windows.GetLogicalDrives AND (DWORD(1) shl (Ord(Letter) - Ord('A')))) = 0
    then Drive:= Letter + ':';
  Assert.AreNotEqual('', Drive, 'Precondition: a free drive letter');

  Folder:= NewDeleteTestFolder(SafeSavePrefix);
  TRY
    makeFiles(Folder, ['Notes - 2026-01-01 000000.md', 'Notes - 2026-01-02 000000.md', 'Notes - 2026-01-03 000000.md']);
    Assert.IsTrue(DefineDosDevice(0, PChar(Drive), PChar(ExcludeTrailingPathDelimiter(Folder))), 'Precondition: the drive '+ Drive);
    TRY
      Assert.IsTrue(FileExists(Drive + '\Notes - 2026-01-01 000000.md'), 'Precondition: the drive shows the folder');
      RecycleOldBackups('Notes.md', Drive + '\Notes - 2026-01-03 000000.md', 1);
      Assert.AreEqual('Notes - 2026-01-01 000000.md|Notes - 2026-01-02 000000.md|Notes - 2026-01-03 000000.md', namesIn(Folder));
    FINALLY
      Assert.IsTrue(DefineDosDevice(DDD_REMOVE_DEFINITION, PChar(Drive), NIL), 'The test must remove its drive '+ Drive);
    END;
  FINALLY
    DeleteDeleteTestFolder(Folder, SafeSavePrefix);
  END;
end;


procedure TTestLightCoreIO.TestFolderAsOnDisk_ShortName_BecomesLong;
VAR
  Long: string;
  Short: array[0..MAX_PATH] of Char;
begin
  Long:= System.SysUtils.GetEnvironmentVariable('ProgramFiles');
  Assert.IsTrue(GetShortPathName(PChar(Long), Short, Length(Short)) > 0, 'Precondition: '+ Long);
  if Pos('~', Short) = 0
  then Assert.Pass('Skipped: this drive makes no short names');
  Assert.EndsWith('\'+ ExtractFileName(Long), FolderAsOnDisk(Short), FALSE, Short);
end;


procedure TTestLightCoreIO.TestDistinctFolderNames;
begin
  Assert.AreEqual('Viewer|Printer', string.Join('|', DistinctFolderNames(['C:\Demo\Viewer', 'C:\Demo\Printer\'])), FALSE, 'different names');
  Assert.AreEqual('Viewer\Source|Printer\source|Editor\Source|Docs',
                  string.Join('|', DistinctFolderNames(['C:\Demo\Viewer\Source', 'C:\Demo\Printer\source', 'D:\Editor\Source\', 'C:\Demo\Docs'])), FALSE, 'three folders with the same last name');
  Assert.AreEqual(0, Integer(Length(DistinctFolderNames(NIL))), 'an empty list');
end;


{ A name gets only as long as it must: Editor\Source differs already }
procedure TTestLightCoreIO.TestDistinctFolderNames_ParentsToo;
begin
  Assert.AreEqual('One\Viewer\Source|Two\Viewer\Source|Editor\Source',
                  string.Join('|', DistinctFolderNames(['C:\One\Viewer\Source', 'C:\Two\Viewer\Source', 'C:\One\Editor\Source'])), FALSE);
end;


{ A folder with no parent left is given whole }
procedure TTestLightCoreIO.TestDistinctFolderNames_DriveRoot;
begin
  Assert.AreEqual('D:\Source|Work\Source', string.Join('|', DistinctFolderNames(['D:\Source', 'C:\Work\Source'])), FALSE);
  Assert.AreEqual('C:\|D:\', string.Join('|', DistinctFolderNames(['C:\', 'D:\'])), FALSE);
  Assert.AreEqual('C:\Source|D:\Source', string.Join('|', DistinctFolderNames(['C:\Source', 'D:\Source'])), FALSE);
end;


procedure TTestLightCoreIO.TestFolderNamesOf_SameFolderTwice_SameName;
begin
  Assert.AreEqual('Viewer||Viewer|Printer', string.Join('|', FolderNamesOf(['C:\Demo\Viewer', '', 'c:\demo\viewer', 'C:\Demo\Printer'])), FALSE);
  Assert.AreEqual('One\Source|Two\Source|One\Source', string.Join('|', FolderNamesOf(['C:\One\Source', 'C:\Two\Source', 'C:\One\Source'])), FALSE, 'told apart, and twice');
end;
{$ENDIF}


procedure TTestLightCoreIO.TestBytesFromFile;
VAR Path: string;
begin
  Path:= TPath.Combine(FTestDir, 'bytes.bin');
  TFile.WriteAllBytes(Path, TBytes.Create(1, 0, 255, 26, 13));
  Assert.AreEqual<TBytes>(TBytes.Create(1, 0, 255, 26, 13), BytesFromFile(Path));
  TFile.WriteAllBytes(Path, NIL);
  Assert.AreEqual(0, Integer(Length(BytesFromFile(Path))), 'an empty file is no error');
end;


procedure TTestLightCoreIO.TestBytesFromFile_OpenForWriting;
VAR
  Path: string;
  Stream: TFileStream;
begin
  Path:= TPath.Combine(FTestDir, 'open.bin');
  TFile.WriteAllBytes(Path, TBytes.Create(4, 5, 6));
  Stream:= TFileStream.Create(Path, fmOpenReadWrite OR fmShareDenyNone);
  TRY
    Assert.AreEqual<TBytes>(TBytes.Create(4, 5, 6), BytesFromFile(Path));
  FINALLY
    FreeAndNil(Stream);
  END;
end;


procedure TTestLightCoreIO.TestBytesFromFile_Missing_Raises;
begin
  Assert.WillRaise(procedure begin BytesFromFile(FTestFile + '.missing'); end, EFOpenError);
end;


procedure TTestLightCoreIO.TestMakeUniqueFileName;
VAR Base: string;
begin
  Base:= FTestDir + PathDelim;
  Assert.AreEqual(Base + 'free.txt', MakeUniqueFileName(Base + 'free.txt'), FALSE, 'a free name stays');
  Assert.AreEqual(Base + 'test (2).txt', MakeUniqueFileName(FTestFile), FALSE);
  TFile.WriteAllText(Base + 'test (2).txt', 'x');
  Assert.AreEqual(Base + 'test (3).txt', MakeUniqueFileName(FTestFile), FALSE);
  Assert.IsFalse(FileExists(Base + 'test (3).txt'), 'it creates nothing');
end;


procedure TTestLightCoreIO.TestMakeUniqueFileName_NoExtension;
VAR Path: string;
begin
  Path:= FTestDir + PathDelim + 'README';
  TFile.WriteAllText(Path, 'x');
  Assert.AreEqual(Path + ' (2)', MakeUniqueFileName(Path), FALSE);
end;

procedure TTestLightCoreIO.TestExtractFirstFolder;
begin
  { ExtractFirstFolder returns the first folder after the drive letter }
  Assert.AreEqual('1\', ExtractFirstFolder('c:\1\2\3\'));
  Assert.AreEqual('', ExtractFirstFolder('c:\1'));  { Single folder }
end;


{ Filename Manipulation Tests }

procedure TTestLightCoreIO.TestAppendToFileName;
begin
  Assert.AreEqual('c:\test\file_backup.txt', AppendToFileName('c:\test\file.txt', '_backup'));
  Assert.AreEqual('Shell32 backup.DLL', AppendToFileName('Shell32.DLL', ' backup'));
end;

procedure TTestLightCoreIO.TestAppendBeforeName;
begin
  Assert.AreEqual('c:\backup_Shell32.DLL', AppendBeforeName('c:\Shell32.DLL', 'backup_'));
end;

procedure TTestLightCoreIO.TestReplaceOnlyName;
begin
  Assert.AreEqual('c:\path\NewName.dll', ReplaceOnlyName('c:\path\OldName.dll', 'NewName'));
end;

procedure TTestLightCoreIO.TestExtractOnlyName;
begin
  Assert.AreEqual('file', ExtractOnlyName('c:\path\file.txt'));
  Assert.AreEqual('archive.tar', ExtractOnlyName('c:\path\archive.tar.gz'));
end;

procedure TTestLightCoreIO.TestRemoveLastExtension;
begin
  { RemoveLastExtension uses TPath.GetFileNameWithoutExtension which returns name only, no path }
  Assert.AreEqual('file', RemoveLastExtension('c:\path\file.txt'));
  Assert.AreEqual('archive.tar', RemoveLastExtension('c:\path\archive.tar.gz'));
end;

procedure TTestLightCoreIO.TestForceExtension;
begin
  Assert.AreEqual('file.txt', ForceExtension('file', '.txt'));
  Assert.AreEqual('file.txt', ForceExtension('file.doc', '.txt'));
end;

procedure TTestLightCoreIO.TestForceExtension_NoLeadingDot;
begin
  { ForceExtension accepts extension with or without leading dot }
  Assert.AreEqual('file.txt', ForceExtension('file', 'txt'));
end;

procedure TTestLightCoreIO.TestExtractFileExtUp;
begin
  Assert.AreEqual('.TXT', ExtractFileExtUp('file.txt'));
  Assert.AreEqual('.TXT', ExtractFileExtUp('file.TXT'));
  Assert.AreEqual('', ExtractFileExtUp('file'));  { No extension }
end;

procedure TTestLightCoreIO.TestAppendFileExtension;
begin
  Assert.AreEqual('file.txt.bak', AppendFileExtension('file.txt', '.bak'));
  Assert.AreEqual('file.bak', AppendFileExtension('file.bak', '.bak'));  { Already has extension }
end;

procedure TTestLightCoreIO.TestChangeFilePath;
begin
  Assert.AreEqual('d:\new\file.txt', ChangeFilePath('c:\old\file.txt', 'd:\new'));
  Assert.AreEqual('d:\new\file.txt', ChangeFilePath('c:\old\file.txt', 'd:\new\'));  { With trailing slash }
end;


{ Auto-naming Tests }

procedure TTestLightCoreIO.TestIncrementFileName;
begin
  Assert.AreEqual('file02.txt', IncrementFileName('file01.txt'));
  Assert.AreEqual('test10.txt', IncrementFileName('test09.txt'));
end;

procedure TTestLightCoreIO.TestFileEndsInNumber;
begin
  Assert.IsTrue(FileEndsInNumber('file01.txt'));
  Assert.IsTrue(FileEndsInNumber('test99.doc'));
  Assert.IsFalse(FileEndsInNumber('file.txt'));
end;

procedure TTestLightCoreIO.TestAppendNumber2Filename;
begin
  { AppendNumber2Filename adds '_' before the number }
  Assert.AreEqual('Log_1.txt', AppendNumber2Filename('Log.txt', 1, 1));
  Assert.AreEqual('Log_001.txt', AppendNumber2Filename('Log.txt', 1, 3));
  Assert.AreEqual('Log_010.txt', AppendNumber2Filename('Log.txt', 10, 3));
end;

procedure TTestLightCoreIO.TestIncrementFileNameEx;
begin
  { IncrementFileNameEx adds number if doesn't exist, increments if it does }
  Assert.AreEqual('file_001.txt', IncrementFileNameEx('file.txt', 1, 3));  { Add number }
  Assert.AreEqual('file02.txt', IncrementFileNameEx('file01.txt', 1, 3)); { Increment existing }
end;

procedure TTestLightCoreIO.TestMakeUniqueFolderName;
var
  UniquePath: string;
begin
  { Should return base path if doesn't exist }
  UniquePath:= MakeUniqueFolderName(FTestDir, 'unique_folder');
  Assert.AreEqual(Trail(FTestDir) + 'unique_folder', UniquePath);
end;


{ Directory Operations }

procedure TTestLightCoreIO.TestForceDirectoriesB;
var
  TestPath: string;
begin
  TestPath:= TPath.Combine(FTestDir, 'subdir1\subdir2\subdir3');
  Assert.IsTrue(ForceDirectoriesB(TestPath));
  Assert.IsTrue(TDirectory.Exists(TestPath));
end;


{ ForceDirectoriesB promises that FALSE is the only way it reports a failure. Both inputs below
  make System.SysUtils.ForceDirectories or TDirectory.CreateDirectory raise, so if the guard or the
  choice of RTL routine inside ForceDirectoriesB is ever changed back, one of these fails. }
procedure TTestLightCoreIO.TestForceDirectoriesB_NeverRaises;
begin
  Assert.IsFalse(ForceDirectoriesB(''), 'Empty path must return FALSE, not raise');
  Assert.IsFalse(ForceDirectoriesB('C:\?'), 'Invalid characters must return FALSE, not raise');
end;

{ ForceDirectoriesE carries the opposite promise: it reports a failure ONLY by raising. It must also
  stay silent when the folder is already there, because most callers run it before every save. }
procedure TTestLightCoreIO.TestForceDirectoriesE;
var
  TestPath: string;
begin
  TestPath:= TPath.Combine(FTestDir, 'edir1\edir2');

  ForceDirectoriesE(TestPath);
  Assert.IsTrue(TDirectory.Exists(TestPath), 'The folder must exist after ForceDirectoriesE');

  ForceDirectoriesE(TestPath);                          { second call, folder already there }
  Assert.IsTrue(TDirectory.Exists(TestPath), 'A second call on an existing folder must not raise and must not remove it');

  Assert.WillRaise(
    procedure
    begin
      ForceDirectoriesE('');
    end,
    NIL,
    'An empty path must RAISE');
end;

procedure TTestLightCoreIO.TestListFilesOf;
var
  Files: TStringList;
begin
  { Create some test files }
  TFile.WriteAllText(TPath.Combine(FTestDir, 'file1.txt'), 'content1');
  TFile.WriteAllText(TPath.Combine(FTestDir, 'file2.txt'), 'content2');

  Files:= ListFilesOf(FTestDir, '*.txt', TRUE, FALSE);
  try
    Assert.IsTrue(Files.Count >= 2);
  finally
    Files.Free;
  end;
end;

procedure TTestLightCoreIO.TestListDirectoriesOf;
var
  Dirs: TStringList;
begin
  { Create some test subdirectories }
  TDirectory.CreateDirectory(TPath.Combine(FTestDir, 'subdir1'));
  TDirectory.CreateDirectory(TPath.Combine(FTestDir, 'subdir2'));

  Dirs:= ListDirectoriesOf(FTestDir, TRUE, FALSE);
  try
    Assert.AreEqual(2, Dirs.Count);
  finally
    Dirs.Free;
  end;
end;

procedure TTestLightCoreIO.TestFolderIsEmpty;
var
  EmptyDir: string;
begin
  EmptyDir:= TPath.Combine(FTestDir, 'emptydir');
  TDirectory.CreateDirectory(EmptyDir);

  Assert.IsTrue(FolderIsEmpty(EmptyDir));
  Assert.IsFalse(FolderIsEmpty(FTestDir));  { Has test.txt }
end;

procedure TTestLightCoreIO.TestListFilesAndFolderOf;
var
  Items: TStringList;
begin
  { Create test files and subdirectory }
  TFile.WriteAllText(TPath.Combine(FTestDir, 'file1.txt'), 'content');
  TDirectory.CreateDirectory(TPath.Combine(FTestDir, 'subdir'));

  Items:= ListFilesAndFolderOf(FTestDir, TRUE);
  try
    Assert.IsTrue(Items.Count >= 2);  { At least file1.txt and subdir }
  finally
    Items.Free;
  end;
end;

procedure TTestLightCoreIO.TestDirectoryExists;
begin
  Assert.IsTrue(LightCore.IO.DirectoryExists(FTestDir));
  Assert.IsFalse(LightCore.IO.DirectoryExists(FTestDir + ' '));  { Space at end - bug fix }
  Assert.IsFalse(LightCore.IO.DirectoryExists('c:\nonexistent_folder_xyz\'));
end;

procedure TTestLightCoreIO.TestIsFolder;
begin
  Assert.IsTrue(IsFolder(FTestDir));
  Assert.IsFalse(IsFolder(FTestFile));
end;


{ File Type Detection }

procedure TTestLightCoreIO.TestIsJpg;
begin
  Assert.IsTrue(IsJpg('photo.jpg'));
  Assert.IsTrue(IsJpg('photo.jpeg'));
  Assert.IsTrue(IsJpg('photo.JPG'));
  Assert.IsFalse(IsJpg('photo.png'));
end;

procedure TTestLightCoreIO.TestIsPNG;
begin
  Assert.IsTrue(IsPNG('image.png'));
  Assert.IsTrue(IsPNG('image.PNG'));
  Assert.IsFalse(IsPNG('image.jpg'));
end;

procedure TTestLightCoreIO.TestIsBMP;
begin
  Assert.IsTrue(IsBMP('image.bmp'));
  Assert.IsTrue(IsBMP('image.BMP'));
  Assert.IsFalse(IsBMP('image.png'));
end;

procedure TTestLightCoreIO.TestIsText;
begin
  Assert.IsTrue(IsText('file.txt'));
  Assert.IsTrue(IsText('file.TXT'));
  Assert.IsFalse(IsText('file.exe'));
end;

procedure TTestLightCoreIO.TestIsDelphi;
begin
  { IsDelphi checks for .pas, .dpr, .dpk only - NOT .dfm }
  Assert.IsTrue(IsDelphi('unit.pas'));
  Assert.IsTrue(IsDelphi('project.dpr'));
  Assert.IsTrue(IsDelphi('package.dpk'));
  Assert.IsFalse(IsDelphi('form.dfm'));  { .dfm is NOT included in IsDelphi }
  Assert.IsFalse(IsDelphi('file.txt'));
end;

procedure TTestLightCoreIO.TestIsVideo;
begin
  Assert.IsTrue(IsVideoGeneric('movie.mp4'));
  Assert.IsTrue(IsVideoGeneric('movie.avi'));
  Assert.IsTrue(IsVideoGeneric('movie.mkv'));
  Assert.IsTrue(IsVideoGeneric('movie.webm'));
  Assert.IsFalse(IsVideoGeneric('image.jpg'));
end;

procedure TTestLightCoreIO.TestIsJp2;
begin
  Assert.IsTrue(IsJp2('image.j2k'));
  Assert.IsTrue(IsJp2('image.JP2'));
  Assert.IsFalse(IsJp2('image.jpg'));
end;

procedure TTestLightCoreIO.TestIsGIF;
begin
  Assert.IsTrue(IsGIF('image.gif'));
  Assert.IsTrue(IsGIF('image.GIF'));
  Assert.IsFalse(IsGIF('image.png'));
end;

procedure TTestLightCoreIO.TestIsWebP;
begin
  Assert.IsTrue(IsWebP('image.webp'));
  Assert.IsTrue(IsWebP('image.WEBP'));
  Assert.IsFalse(IsWebP('image.jpg'));
end;

procedure TTestLightCoreIO.TestIsImage;
begin
  Assert.IsTrue(IsImage('photo.jpg'));
  Assert.IsTrue(IsImage('photo.png'));
  Assert.IsTrue(IsImage('photo.bmp'));
  Assert.IsTrue(IsImage('photo.gif'));
  Assert.IsTrue(IsImage('photo.webp'));
  Assert.IsFalse(IsImage('document.pdf'));
end;

{ A folder scan (ListFilesOf with AllImg) must find every file that IsImage accepts one by one, and nothing else }
procedure TTestLightCoreIO.TestAllImg_MatchesEveryIsImageExtension;
CONST
  Extensions: array[0..11] of string = ('.jpg', '.jpeg', '.jpe', '.jfif', '.jp', '.j2k', '.jpc', '.jp2', '.bmp', '.png', '.gif', '.webp');
VAR
  Masks: TStringDynArray;
  FileName, NoExtName: string;
  Matched: Boolean;
begin
  Masks:= SplitString(AllImg, ';');
  for VAR Ext in Extensions do
   begin
    FileName:= 'photo'+ Ext;
    Assert.IsTrue(IsImage(FileName), FileName+ ' is not accepted by IsImage');

    Matched:= FALSE;
    for VAR Mask in Masks do
      if MatchesMask(FileName, Mask) then
       begin
        Matched:= TRUE;
        Break;
       end;
    Assert.IsTrue(Matched, FileName+ ' is not matched by any mask in AllImg');

    { 'photojpc' has no extension, so it is not an image }
    NoExtName:= 'photo'+ Copy(Ext, 2, MaxInt);
    Assert.IsFalse(IsImage(NoExtName), NoExtName+ ' is accepted by IsImage');
    for VAR Mask in Masks do
      Assert.IsFalse(MatchesMask(NoExtName, Mask), NoExtName+ ' is matched by the mask '+ Mask+ ' in AllImg');
   end;
end;

procedure TTestLightCoreIO.TestIsDocument;
begin
  Assert.IsTrue(IsDocument('file.pdf'));
  Assert.IsTrue(IsDocument('file.doc'));
  Assert.IsTrue(IsDocument('file.docx'));
  Assert.IsFalse(IsDocument('file.txt'));
end;

procedure TTestLightCoreIO.TestIsExec;
begin
  Assert.IsTrue(IsExec('file.exe'));
  Assert.IsTrue(IsExec('file.bat'));
  Assert.IsTrue(IsExec('file.dll'));
  Assert.IsTrue(IsExec('file.ps1'));
  Assert.IsFalse(IsExec('file.txt'));
end;

procedure TTestLightCoreIO.TestIsThisType;
begin
  Assert.IsTrue(IsThisType('file.txt', 'txt'));
  Assert.IsTrue(IsThisType('file.TXT', 'txt'));  { Case insensitive }
  Assert.IsFalse(IsThisType('file.doc', 'txt'));
end;

procedure TTestLightCoreIO.TestExtensionToMimeType;
begin
  Assert.AreEqual('text/plain', ExtensionToMimeType('file.txt'));
  Assert.AreEqual('image/jpeg', ExtensionToMimeType('photo.jpg'));
  Assert.AreEqual('image/png', ExtensionToMimeType('image.png'));
  Assert.AreEqual('application/pdf', ExtensionToMimeType('doc.pdf'));
  Assert.AreEqual('application/octet-stream', ExtensionToMimeType('file.xyz'));
end;

procedure TTestLightCoreIO.TestExtensionFromMimeType;
begin
  Assert.AreEqual('.txt', ExtensionFromMimeType('text/plain'));
  Assert.AreEqual('.jpg', ExtensionFromMimeType('image/jpeg'));
  Assert.AreEqual('.png', ExtensionFromMimeType('image/png'));
  Assert.AreEqual('.webp', ExtensionFromMimeType('image/webp'));   { ExtensionToMimeType gives this type for a .webp file }
  Assert.AreEqual('', ExtensionFromMimeType('application/unknown'));
end;


{ Path Validity }

procedure TTestLightCoreIO.TestPathNameIsValid;
begin
  Assert.IsTrue(PathNameIsValid('c:\valid\path\'));
  Assert.IsFalse(PathNameIsValid('c:\invalid<path\'));
  Assert.IsFalse(PathNameIsValid('c:\invalid>path\'));
end;

procedure TTestLightCoreIO.TestCorrectFilename;
begin
  Assert.AreEqual('file name.txt', CorrectFilename('file<name.txt'));
  Assert.AreEqual('file name.txt', CorrectFilename('file>name.txt'));
  Assert.AreEqual('file name.txt', CorrectFilename('file:name.txt'));
end;

procedure TTestLightCoreIO.TestCorrectFolder;
begin
  Assert.AreEqual('folder name', CorrectFolder('folder<name'));
  Assert.AreEqual('folder name', CorrectFolder('folder>name'));
end;

procedure TTestLightCoreIO.TestIsUnicode;
begin
  Assert.IsTrue(IsUnicode('\\?\c:\very\long\path'));
  Assert.IsFalse(IsUnicode('c:\normal\path'));
end;

procedure TTestLightCoreIO.TestCheckPathLength;
begin
  Assert.IsTrue(CheckPathLength('c:\short\path'));
  Assert.IsTrue(CheckPathLength('\\?\c:\very\long\path'));  { Extended prefix allowed }
end;

procedure TTestLightCoreIO.TestShortenFileName;
var
  ShortPath: string;
begin
  { Normal path should not be changed }
  Assert.AreEqual('c:\test\file.txt', ShortenFileName('c:\test\file.txt', 260));

  { Long path should be shortened }
  ShortPath:= ShortenFileName('c:\test\verylongfilename.txt', 20);
  Assert.IsTrue(Length(ShortPath) <= 20);
end;


{ Path Validation Tests }

procedure TTestLightCoreIO.TestPathHasValidColon_ValidPath;
begin
  Assert.IsTrue(PathHasValidColon('C:\Windows\System32'), 'Standard path should be valid');
  Assert.IsTrue(PathHasValidColon('D:\Folder\File.txt'), 'D drive path should be valid');
end;

{$IFDEF MSWINDOWS}
procedure TTestLightCoreIO.TestPathHasValidColon_InvalidColon;
begin
  Assert.IsFalse(PathHasValidColon('C:\Windows:System32'), 'Path with extra colon should be invalid');
end;
{$ENDIF}

procedure TTestLightCoreIO.TestGetPosAfterExtendedPrefix_NoPrefix;
begin
  Assert.AreEqual(1, GetPosAfterExtendedPrefix('C:\Windows'), 'No prefix should return 1');
end;

{$IFDEF MSWINDOWS}
procedure TTestLightCoreIO.TestGetPosAfterExtendedPrefix_ExtendedPrefix;
begin
  Assert.AreEqual(5, GetPosAfterExtendedPrefix('\\?\C:\Windows'), 'Extended prefix should return 5');
end;

procedure TTestLightCoreIO.TestGetPosAfterExtendedPrefix_UNCPrefix;
begin
  Assert.AreEqual(9, GetPosAfterExtendedPrefix('\\?\UNC\Server\Share'), 'UNC prefix should return 9');
end;


{ Tag values from https://learn.microsoft.com/en-us/windows/win32/api/minwinbase/ns-minwinbase-win32_find_dataw (MOUNT_POINT, SYMLINK)
  and MS-FSCC 2.1.2.1 https://learn.microsoft.com/en-us/openspecs/windows_protocols/ms-fscc/c8e77b37-3909-4fe6-a4ea-2b9d423b1ee4 (CLOUD, CLOUD_1).
  A junction and a symbolic link stand for another named entity; a OneDrive placeholder holds its own files. }
procedure TTestLightCoreIO.TestIsReparseTagNameSurrogate;
begin
  Assert.IsTrue (IsReparseTagNameSurrogate($A0000003), 'IO_REPARSE_TAG_MOUNT_POINT (a junction) is a name surrogate');
  Assert.IsTrue (IsReparseTagNameSurrogate($A000000C), 'IO_REPARSE_TAG_SYMLINK is a name surrogate');
  Assert.IsFalse(IsReparseTagNameSurrogate($9000001A), 'IO_REPARSE_TAG_CLOUD (OneDrive) is not a name surrogate');
  Assert.IsFalse(IsReparseTagNameSurrogate($9000101A), 'IO_REPARSE_TAG_CLOUD_1 (OneDrive) is not a name surrogate');
  Assert.IsFalse(IsReparseTagNameSurrogate(0), 'Tag 0 is not a name surrogate');
end;

{ File Locking Tests }

procedure TTestLightCoreIO.TestFileIsLockedRW_UnlockedFile;
begin
  Assert.IsFalse(FileIsLockedRW(FTestFile), 'Unlocked file should not report as locked');
end;

procedure TTestLightCoreIO.TestFileIsLockedRW_NonExistentFile;
begin
  Assert.IsFalse(FileIsLockedRW(FTestDir + '\NonExistent.txt'), 'Non-existent file should return False');
end;

procedure TTestLightCoreIO.TestFileIsLockedR_NonExistentFile;
begin
  { FileIsLockedR should raise exception for non-existent file }
  Assert.WillRaise(
    procedure
    begin
      FileIsLockedR(FTestDir + '\NonExistent.txt');
    end,
    Exception);
end;

procedure TTestLightCoreIO.TestFileIsLockedR_UnlockedFile;
begin
  Assert.IsFalse(FileIsLockedR(FTestFile), 'Unlocked file should not report as locked');
end;

{ The file is held open with share mode 0, so a second CreateFile fails and returns INVALID_HANDLE_VALUE.
  This is the case that depends on the width of the handle variable (64-bit on Win64). }
procedure TTestLightCoreIO.TestFileIsLockedRW_LockedFile;
VAR Holder: TFileStream;
begin
  Holder:= TFileStream.Create(FTestFile, fmOpenRead OR fmShareExclusive);
  try
    Assert.IsTrue(FileIsLockedRW(FTestFile), 'A file held open exclusively must report as locked');
  finally
    FreeAndNil(Holder);
  end;
  Assert.IsFalse(FileIsLockedRW(FTestFile), 'After the holder closed it, the file must not report as locked');
end;

procedure TTestLightCoreIO.TestFileIsLockedR_LockedFile;
VAR Holder: TFileStream;
begin
  Holder:= TFileStream.Create(FTestFile, fmOpenRead OR fmShareExclusive);
  try
    Assert.IsTrue(FileIsLockedR(FTestFile), 'A file held open exclusively must report as locked');
  finally
    FreeAndNil(Holder);
  end;
  Assert.IsFalse(FileIsLockedR(FTestFile), 'After the holder closed it, the file must not report as locked');
end;

procedure TTestLightCoreIO.TestCanCreateFile;
begin
  Assert.IsTrue(CanCreateFile(TPath.Combine(FTestDir, 'NewFile.txt')),
    'Should be able to create file in temp folder');
end;

procedure TTestLightCoreIO.TestCanCreateFile_ExistingFile_NotDestroyed;
begin
  { The old implementation probed existing files via CanWriteToFolder (CREATE_ALWAYS + FILE_FLAG_DELETE_ON_CLOSE), which truncated the file to 0 bytes and then deleted it }
  Assert.IsTrue(CanCreateFile(FTestFile), 'Existing writable file should be overwritable');
  Assert.IsTrue(FileExists(FTestFile), 'The probe must NOT delete the existing file');
  Assert.AreEqual('Test content', TFile.ReadAllText(FTestFile), 'The probe must NOT modify the file content');
end;

procedure TTestLightCoreIO.TestCanCreateFile_ReadOnlyFile_ReturnsFalse;
begin
  FileSetReadOnly(FTestFile, TRUE);
  try
    Assert.IsFalse(CanCreateFile(FTestFile), 'Read-only file cannot be overwritten');
    Assert.IsTrue(FileExists(FTestFile), 'The probe must NOT delete the file');
  finally
    FileSetReadOnly(FTestFile, FALSE);
  end;
end;

procedure TTestLightCoreIO.TestCanWriteToFolder;
begin
  Assert.IsTrue(CanWriteToFolder(FTestDir), 'Should be able to write to temp folder');
end;
{$ENDIF}


{ File Operations }

procedure TTestLightCoreIO.TestCopyFile;
var
  DestFile: string;
begin
  DestFile:= TPath.Combine(FTestDir, 'copied.txt');
  Assert.IsTrue(LightCore.IO.CopyFile(FTestFile, DestFile));
  Assert.IsTrue(FileExists(DestFile));
end;

procedure TTestLightCoreIO.TestGetFileSize;
begin
  Assert.IsTrue(GetFileSize(FTestFile) > 0);
  Assert.AreEqual(Int64(-1), GetFileSize('c:\nonexistent_file.xyz'));  { Returns -1 for missing files }
end;

procedure TTestLightCoreIO.TestFileCopyQuick;
var
  SubDir, DestFile: string;
begin
  SubDir:= TPath.Combine(FTestDir, 'copydir');
  TDirectory.CreateDirectory(SubDir);

  Assert.IsTrue(FileCopyQuick(FTestFile, SubDir));
  DestFile:= TPath.Combine(SubDir, ExtractFileName(FTestFile));
  Assert.IsTrue(FileExists(DestFile));
end;

procedure TTestLightCoreIO.TestFileMoveTo;
var
  SrcFile, DestFile: string;
begin
  SrcFile:= TPath.Combine(FTestDir, 'move_src.txt');
  DestFile:= TPath.Combine(FTestDir, 'move_dest.txt');
  TFile.WriteAllText(SrcFile, 'content');

  Assert.IsTrue(FileMoveTo(SrcFile, DestFile));
  Assert.IsFalse(FileExists(SrcFile));
  Assert.IsTrue(FileExists(DestFile));
end;

procedure TTestLightCoreIO.TestFileMoveToDir;
var
  SrcFile, DestDir: string;
begin
  SrcFile:= TPath.Combine(FTestDir, 'movedir_src.txt');
  DestDir:= TPath.Combine(FTestDir, 'movedir_dest');
  TFile.WriteAllText(SrcFile, 'content');

  Assert.IsTrue(FileMoveToDir(SrcFile, DestDir));
  Assert.IsFalse(FileExists(SrcFile));
  Assert.IsTrue(TDirectory.Exists(DestDir));
end;

procedure TTestLightCoreIO.TestFileMoveTo_Overwrite;
var
  SourceFile, DestFile: string;
  Result: Boolean;
begin
  SourceFile := TPath.Combine(FTestDir, 'MoveSource.txt');
  DestFile := TPath.Combine(FTestDir, 'MoveDest.txt');

  TFile.WriteAllText(SourceFile, 'Move test');

  Result := LightCore.IO.FileMoveTo(SourceFile, DestFile, TRUE);

  Assert.IsTrue(Result, 'FileMoveTo should succeed');
  Assert.IsFalse(FileExists(SourceFile), 'Source should not exist after move');
  Assert.IsTrue(FileExists(DestFile), 'Destination should exist after move');

  { Cleanup }
  LightCore.IO.TryDeleteFile(DestFile);
end;

procedure TTestLightCoreIO.TestFileMoveToDir_Overwrite;
var
  SourceFile, DestFolder, DestFile: string;
  Result: Boolean;
begin
  SourceFile := TPath.Combine(FTestDir, 'MoveToDirSource.txt');
  DestFolder := TPath.Combine(FTestDir, 'DestSubFolder');
  DestFile := TPath.Combine(DestFolder, 'MoveToDirSource.txt');

  TFile.WriteAllText(SourceFile, 'Move to dir test');
  ForceDirectoriesE(DestFolder);

  Result := LightCore.IO.FileMoveToDir(SourceFile, DestFolder, True);

  Assert.IsTrue(Result, 'FileMoveToDir should succeed');
  Assert.IsFalse(FileExists(SourceFile), 'Source should not exist after move');
  Assert.IsTrue(FileExists(DestFile), 'Destination should exist after move');

  { Cleanup }
  LightCore.IO.TryDeleteFile(DestFile);
  if DirectoryExists(DestFolder) then RemoveDir(DestFolder);
end;

{ FileMoveTo and FileMoveToDir report an empty parameter by returning False; they do not raise. }
procedure TTestLightCoreIO.TestFileMoveTo_EmptyFrom_ReturnsFalse;
var
  DestFile: string;
begin
  DestFile:= TPath.Combine(FTestDir, 'EmptyFromTarget.txt');   { Not 'Test.txt': Setup creates 'test.txt' (FTestFile), and Windows file names are case-insensitive }
  Assert.IsFalse(FileExists(DestFile), 'Precondition: the target must not exist yet');

  Assert.IsFalse(LightCore.IO.FileMoveTo('', DestFile, TRUE));
  Assert.IsFalse(FileExists(DestFile), 'No target may appear');
end;

procedure TTestLightCoreIO.TestFileMoveTo_EmptyTo_ReturnsFalse;
begin
  Assert.IsFalse(LightCore.IO.FileMoveTo(FTestFile, '', TRUE));
  Assert.IsTrue(FileExists(FTestFile), 'The source must stay where it was');
end;

procedure TTestLightCoreIO.TestFileMoveToDir_EmptyFrom_ReturnsFalse;
begin
  Assert.IsFalse(LightCore.IO.FileMoveToDir('', FTestDir, True));
end;

procedure TTestLightCoreIO.TestFileMoveToDir_EmptyTo_ReturnsFalse;
begin
  Assert.IsFalse(LightCore.IO.FileMoveToDir(FTestFile, '', True));
  Assert.IsTrue(FileExists(FTestFile), 'The source must stay where it was');
end;

{ Overwrite = FALSE: an existing target is not touched, the source stays, the result is False }
procedure TTestLightCoreIO.TestFileMoveTo_ExistingTarget_NoOverwrite;
var
  SrcFile, DestFile: string;
begin
  SrcFile:= TPath.Combine(FTestDir, 'exist_src.txt');
  DestFile:= TPath.Combine(FTestDir, 'exist_dest.txt');
  TFile.WriteAllText(SrcFile, 'new content');
  TFile.WriteAllText(DestFile, 'old content');

  Assert.IsFalse(FileMoveTo(SrcFile, DestFile, FALSE));
  Assert.IsTrue(FileExists(SrcFile), 'The source must stay where it was');
  Assert.AreEqual('old content', TFile.ReadAllText(DestFile), 'The existing target must not change');
end;

{ Overwrite = TRUE: an existing target is replaced by the source }
procedure TTestLightCoreIO.TestFileMoveTo_ExistingTarget_Overwrite;
var
  SrcFile, DestFile: string;
begin
  SrcFile:= TPath.Combine(FTestDir, 'exist_src.txt');
  DestFile:= TPath.Combine(FTestDir, 'exist_dest.txt');
  TFile.WriteAllText(SrcFile, 'new content');
  TFile.WriteAllText(DestFile, 'old content');

  Assert.IsTrue(FileMoveTo(SrcFile, DestFile, TRUE));
  Assert.IsFalse(FileExists(SrcFile), 'The source must be gone');
  Assert.AreEqual('new content', TFile.ReadAllText(DestFile), 'The target must hold the content of the source');
end;

procedure TTestLightCoreIO.TestFileMoveToDir_ExistingTarget_NoOverwrite;
var
  SrcFile, DestDir, DestFile: string;
begin
  SrcFile:= TPath.Combine(FTestDir, 'existdir_src.txt');
  DestDir:= TPath.Combine(FTestDir, 'existdir_dest');
  DestFile:= TPath.Combine(DestDir, 'existdir_src.txt');
  TDirectory.CreateDirectory(DestDir);
  TFile.WriteAllText(SrcFile, 'new content');
  TFile.WriteAllText(DestFile, 'old content');

  Assert.IsFalse(FileMoveToDir(SrcFile, DestDir, FALSE));
  Assert.IsTrue(FileExists(SrcFile), 'The source must stay where it was');
  Assert.AreEqual('old content', TFile.ReadAllText(DestFile), 'The existing target must not change');
end;

procedure TTestLightCoreIO.TestFileMoveToDir_ExistingTarget_Overwrite;
var
  SrcFile, DestDir, DestFile: string;
begin
  SrcFile:= TPath.Combine(FTestDir, 'existdir_src.txt');
  DestDir:= TPath.Combine(FTestDir, 'existdir_dest');
  DestFile:= TPath.Combine(DestDir, 'existdir_src.txt');
  TDirectory.CreateDirectory(DestDir);
  TFile.WriteAllText(SrcFile, 'new content');
  TFile.WriteAllText(DestFile, 'old content');

  Assert.IsTrue(FileMoveToDir(SrcFile, DestDir, TRUE));
  Assert.IsFalse(FileExists(SrcFile), 'The source must be gone');
  Assert.AreEqual('new content', TFile.ReadAllText(DestFile), 'The target must hold the content of the source');
end;


{ Overwrite = TRUE and a source that does not exist: the move fails and the existing target stays as it was }
procedure TTestLightCoreIO.TestFileMoveTo_Overwrite_MissingSource_KeepsTarget;
var
  Folder, SrcFile, DestFile: string;
begin
  Folder:= NewDeleteTestFolder(MoveReplacePrefix);
  try
    SrcFile := Folder + 'missing_src.txt';
    DestFile:= Folder + 'dest.txt';
    TFile.WriteAllText(DestFile, 'old content');

    Assert.IsFalse(FileMoveTo(SrcFile, DestFile, TRUE), 'A missing source must give FALSE');
    Assert.AreEqual('old content', TFile.ReadAllText(DestFile), 'The existing target must not change');
    Assert.AreEqual(1, Integer(Length(TDirectory.GetFiles(Folder))), 'Only the target may be left in the folder');
  finally
    DeleteDeleteTestFolder(Folder, MoveReplacePrefix);
  end;
end;


{ FileMoveReplace replaces an existing target, and leaves no renamed-aside copy of the old target behind.
  On Windows RenameFile refuses an existing target, so this test runs the rename-aside path of FileMoveReplace (step 2). }
procedure TTestLightCoreIO.TestFileMoveReplace_ExistingTarget_Replaced;
var
  Folder, SrcFile, DestFile: string;
begin
  Folder:= NewDeleteTestFolder(MoveReplacePrefix);
  try
    SrcFile := Folder + 'src.txt';
    DestFile:= Folder + 'dest.txt';
    TFile.WriteAllText(SrcFile,  'new content');
    TFile.WriteAllText(DestFile, 'old content');

    Assert.IsTrue(FileMoveReplace(SrcFile, DestFile));
    Assert.IsFalse(FileExists(SrcFile), 'The source must be gone');
    Assert.AreEqual('new content', TFile.ReadAllText(DestFile), 'The target must hold the content of the source');
    Assert.AreEqual(1, Integer(Length(TDirectory.GetFiles(Folder))), 'The renamed-aside old target must be deleted');
  finally
    DeleteDeleteTestFolder(Folder, MoveReplacePrefix);
  end;
end;


procedure TTestLightCoreIO.TestFileMoveReplace_NoTarget_Moved;
var
  Folder, SrcFile, DestFile: string;
begin
  Folder:= NewDeleteTestFolder(MoveReplacePrefix);
  try
    SrcFile := Folder + 'src.txt';
    DestFile:= Folder + 'dest.txt';
    TFile.WriteAllText(SrcFile, 'new content');

    Assert.IsTrue(FileMoveReplace(SrcFile, DestFile));
    Assert.IsFalse(FileExists(SrcFile), 'The source must be gone');
    Assert.AreEqual('new content', TFile.ReadAllText(DestFile));
    Assert.AreEqual(1, Integer(Length(TDirectory.GetFiles(Folder))), 'Only the moved file may be left in the folder');
  finally
    DeleteDeleteTestFolder(Folder, MoveReplacePrefix);
  end;
end;


procedure TTestLightCoreIO.TestFileMoveReplace_MissingSource_KeepsTarget;
var
  Folder, SrcFile, DestFile: string;
begin
  Folder:= NewDeleteTestFolder(MoveReplacePrefix);
  try
    SrcFile := Folder + 'missing_src.txt';
    DestFile:= Folder + 'dest.txt';
    TFile.WriteAllText(DestFile, 'old content');

    Assert.IsFalse(FileMoveReplace(SrcFile, DestFile), 'A missing source must give FALSE');
    Assert.AreEqual('old content', TFile.ReadAllText(DestFile), 'The existing target must not change');
    Assert.AreEqual(1, Integer(Length(TDirectory.GetFiles(Folder))), 'Only the target may be left in the folder');
  finally
    DeleteDeleteTestFolder(Folder, MoveReplacePrefix);
  end;
end;


{$IFDEF MSWINDOWS}
{ The move itself fails AFTER the old target was renamed aside: the source is open without FILE_SHARE_DELETE
  (fmShareDenyNone gives FILE_SHARE_READ or FILE_SHARE_WRITE only, System.SysUtils.FileOpen), so Windows refuses to rename it.
  FileMoveReplace must put the old target back under its own name. }
procedure TTestLightCoreIO.TestFileMoveReplace_LockedSource_KeepsTarget;
var
  Folder, SrcFile, DestFile: string;
  Lock: TFileStream;
begin
  Folder:= NewDeleteTestFolder(MoveReplacePrefix);
  try
    SrcFile := Folder + 'src.txt';
    DestFile:= Folder + 'dest.txt';
    TFile.WriteAllText(SrcFile,  'new content');
    TFile.WriteAllText(DestFile, 'old content');

    Lock:= TFileStream.Create(SrcFile, fmOpenRead OR fmShareDenyNone);
    try
      Assert.IsFalse(FileMoveReplace(SrcFile, DestFile), 'A source that cannot be moved must give FALSE');
    finally
      FreeAndNil(Lock);
    end;

    Assert.IsTrue(FileExists(SrcFile), 'The source must stay where it was');
    Assert.AreEqual('old content', TFile.ReadAllText(DestFile), 'The old target must be back under its own name');
    Assert.AreEqual(2, Integer(Length(TDirectory.GetFiles(Folder))), 'No renamed-aside copy of the old target may be left');
  finally
    DeleteDeleteTestFolder(Folder, MoveReplacePrefix);
  end;
end;
{$ENDIF}


procedure TTestLightCoreIO.TestCompareFiles;
var
  File1, File2, File3: string;
begin
  File1:= TPath.Combine(FTestDir, 'compare1.txt');
  File2:= TPath.Combine(FTestDir, 'compare2.txt');
  File3:= TPath.Combine(FTestDir, 'compare3.txt');

  TFile.WriteAllText(File1, 'Same content');
  TFile.WriteAllText(File2, 'Same content');
  TFile.WriteAllText(File3, 'Different content');

  Assert.IsTrue(CompareFiles(File1, File2));
  Assert.IsFalse(CompareFiles(File1, File3));
end;

procedure TTestLightCoreIO.TestBytesToFile;
var
  TestPath: string;
  Data: TBytes;
begin
  TestPath:= TPath.Combine(FTestDir, 'bytes.bin');
  SetLength(Data, 4);
  Data[0]:= $41; Data[1]:= $42; Data[2]:= $43; Data[3]:= $44;  { 'ABCD' }

  Assert.IsTrue(BytesToFile(TestPath, Data));
  Assert.IsTrue(FileExists(TestPath));
  Assert.AreEqual(Int64(4), GetFileSize(TestPath));
end;

{ Empty data is a valid file of 0 bytes (an empty .htaccess on a server, for example), not an error }
procedure TTestLightCoreIO.TestBytesToFile_EmptyData;
var
  TestPath: string;
  Data: TBytes;
begin
  TestPath:= TPath.Combine(FTestDir, 'empty.bin');
  TFile.WriteAllText(TestPath, 'old text');
  Data:= NIL;

  Assert.IsTrue(BytesToFile(TestPath, Data), 'Writing 0 of 0 bytes succeeds');
  Assert.IsTrue(FileExists(TestPath));
  Assert.AreEqual(Int64(0), GetFileSize(TestPath), 'Overwrite = TRUE empties the old file');

  TFile.WriteAllText(TestPath, 'ABC');
  Assert.IsTrue(BytesToFile(TestPath, Data, FALSE), 'Appending 0 bytes succeeds');
  Assert.AreEqual(Int64(3), GetFileSize(TestPath), 'Overwrite = FALSE with no data keeps the old file as it is');
end;

procedure TTestLightCoreIO.TestBackupFileBak;
var
  BakFile: string;
begin
  BakFile:= FTestFile + '.bak';

  Assert.IsTrue(BackupFileBak(FTestFile));
  Assert.IsTrue(FileExists(BakFile));
  Assert.IsTrue(FileExists(FTestFile));  { Original still exists }
end;


{ Date/Time Formatting }

procedure TTestLightCoreIO.TestDateToStr_IO;
var
  TestDate: TDateTime;
  Result: string;
begin
  TestDate:= EncodeDate(2025, 6, 15);
  Result:= DateToStr_IO(TestDate);
  Assert.IsTrue(Pos('2025', Result) > 0);
  Assert.IsTrue(Pos('-', Result) > 0);  { Uses dashes, not slashes }
end;

procedure TTestLightCoreIO.TestTimeToStr_IO;
var
  TestTime: TDateTime;
  TimeResult: string;
begin
  TestTime:= EncodeTime(14, 30, 45, 0);
  TimeResult:= TimeToStr_IO(TestTime);
  Assert.IsFalse(Pos(':', TimeResult) > 0);  { Uses safe characters (periods instead) }
  Assert.IsTrue(Pos('.', TimeResult) > 0);   { Uses periods as separator }
end;

procedure TTestLightCoreIO.TestDateTimeToStr_IO;
var
  TestDateTime: TDateTime;
  DTResult: string;
begin
  TestDateTime:= EncodeDate(2025, 6, 15) + EncodeTime(14, 30, 0, 0);
  DTResult:= DateTimeToStr_IO(TestDateTime);
  Assert.IsTrue(Pos('2025', DTResult) > 0);
  Assert.IsTrue(Pos('-', DTResult) > 0);  { Uses dashes for date }
  Assert.IsTrue(Pos('.', DTResult) > 0);  { Uses periods for time }
end;


{ Special Folders }

procedure TTestLightCoreIO.TestGetTempFolder;
var
  TempFolder: string;
begin
  TempFolder:= GetTempFolder;
  Assert.IsNotEmpty(TempFolder);
  Assert.IsTrue(TDirectory.Exists(TempFolder));
end;

procedure TTestLightCoreIO.TestGetMyDocuments;
var
  DocsFolder: string;
begin
  DocsFolder:= GetMyDocuments;
  Assert.IsNotEmpty(DocsFolder);
  Assert.IsTrue(TDirectory.Exists(DocsFolder));
end;

procedure TTestLightCoreIO.TestGetHomePath;
var
  HomePath: string;
begin
  HomePath:= GetHomePath;
  Assert.IsNotEmpty(HomePath);
  Assert.IsTrue(TDirectory.Exists(HomePath));
end;


{ Drive Functions }

procedure TTestLightCoreIO.TestExtractDrive;
begin
  Assert.AreEqual('C', ExtractDrive('C:\Windows\System32'));
  Assert.AreEqual('D', ExtractDrive('D:\Data\Files'));
  Assert.AreEqual('', ExtractDrive('\\Server\Share'));  { UNC path has no drive letter }
end;

procedure TTestLightCoreIO.TestRemoveDrive;
begin
  Assert.AreEqual('Windows\System32', RemoveDrive('C:\Windows\System32'));
  Assert.AreEqual('Data\Files', RemoveDrive('D:\Data\Files'));
end;

procedure TTestLightCoreIO.TestValidDriveLetter;
begin
  Assert.IsTrue(ValidDriveLetter('C'));
  Assert.IsTrue(ValidDriveLetter('c'));  { Case insensitive }
  Assert.IsTrue(ValidDriveLetter('Z'));
  Assert.IsFalse(ValidDriveLetter('1'));
  Assert.IsFalse(ValidDriveLetter('?'));
end;

procedure TTestLightCoreIO.TestDrive2Byte;
begin
  Assert.AreEqual(Byte(1), Drive2Byte('A'));
  Assert.AreEqual(Byte(3), Drive2Byte('C'));
  Assert.AreEqual(Byte(26), Drive2Byte('Z'));
end;

procedure TTestLightCoreIO.TestDrive2Char;
begin
  Assert.AreEqual('A', Drive2Char(1));
  Assert.AreEqual('C', Drive2Char(3));
  Assert.AreEqual('Z', Drive2Char(26));
end;


{ Utility Functions }

procedure TTestLightCoreIO.TestShortenText;
var
  ShortenedResult: string;
begin
  { No change if already short }
  Assert.AreEqual('short', ShortenPath('short', 20));

  { Test shortening - result should have ellipsis in middle }
  ShortenedResult:= ShortenPath('c:\path\to\deep\folder', 16);
  Assert.IsTrue(Length(ShortenedResult) <= 16);
  Assert.IsTrue(Pos('...', ShortenedResult) > 0);  { Should contain ellipsis }

  { Test that first character is preserved (bug fix verification) }
  ShortenedResult:= ShortenPath('ABCDEFGHIJKLMNOPQRSTUVWXYZ', 12);
  Assert.AreEqual('A', ShortenedResult[1]);  { First char should be 'A', not empty }
  Assert.IsTrue(Pos('Z', ShortenedResult) > 0);  { Last part should include 'Z' }
end;

procedure TTestLightCoreIO.TestForcePathDelimiters;
begin
  Assert.AreEqual('/path/', ForcePathDelimiters('path', '/', TRUE, TRUE));
  Assert.AreEqual('/path', ForcePathDelimiters('path', '/', TRUE, FALSE));
  Assert.AreEqual('path/', ForcePathDelimiters('path', '/', FALSE, TRUE));
  Assert.AreEqual('', ForcePathDelimiters('', '/', TRUE, TRUE));  { Empty stays empty }
end;


{ Additional Special Folders Tests }

procedure TTestLightCoreIO.TestGetLibraryPath;
var
  LibPath: string;
begin
  LibPath:= GetLibraryPath;
  Assert.IsNotEmpty(LibPath);
  { On Windows, this returns the application's folder }
  {$IFDEF MSWINDOWS}
  Assert.IsTrue(TDirectory.Exists(LibPath));
  {$ENDIF}
end;

procedure TTestLightCoreIO.TestGetCachePath;
var
  CachePath: string;
begin
  CachePath:= GetCachePath;
  Assert.IsNotEmpty(CachePath);
  Assert.IsTrue(TDirectory.Exists(CachePath));
end;

procedure TTestLightCoreIO.TestGetPublicPath;
var
  PublicPath: string;
begin
  PublicPath:= GetPublicPath;
  { On Windows, this should return something like C:\ProgramData }
  {$IFDEF MSWINDOWS}
  Assert.IsNotEmpty(PublicPath);
  Assert.IsTrue(TDirectory.Exists(PublicPath));
  {$ENDIF}
end;


{ Time Extraction Test }

procedure TTestLightCoreIO.TestExtractTimeFromFileName;
var
  ExtractedTime: TTime;
begin
  { Valid time at end of filename }
  ExtractedTime:= ExtractTimeFromFileName('MyPicture 20-00.jpg');
  Assert.AreEqual(EncodeTime(20, 0, 0, 0), ExtractedTime, 0.0001);

  ExtractedTime:= ExtractTimeFromFileName('Photo 14-30.png');
  Assert.AreEqual(EncodeTime(14, 30, 0, 0), ExtractedTime, 0.0001);

  { Invalid/missing time should return 0 }
  Assert.AreEqual(TTime(0), ExtractTimeFromFileName('NoTime.jpg'));
  Assert.AreEqual(TTime(0), ExtractTimeFromFileName('ab.jpg'));  { Too short }
end;


{ Copy/Backup edge cases }

procedure TTestLightCoreIO.TestCopyFolder;
var
  SrcDir, DestDir: string;
  FailCount: Integer;
begin
  SrcDir:= TPath.Combine(FTestDir, 'copysrc');
  DestDir:= TPath.Combine(FTestDir, 'copydest');
  TDirectory.CreateDirectory(SrcDir);

  { Create test files }
  TFile.WriteAllText(TPath.Combine(SrcDir, 'file1.txt'), 'content1');
  TFile.WriteAllText(TPath.Combine(SrcDir, 'file2.txt'), 'content2');

  FailCount:= CopyFolder(SrcDir, DestDir, True, '*.txt');
  Assert.AreEqual(0, FailCount);  { 0 = all succeeded }
  Assert.IsTrue(TFile.Exists(TPath.Combine(DestDir, 'file1.txt')));
  Assert.IsTrue(TFile.Exists(TPath.Combine(DestDir, 'file2.txt')));
end;

procedure TTestLightCoreIO.TestBackupFileIncrement;
var
  BakFile: string;
begin
  { Create a backup with increment }
  BakFile:= BackupFileIncrement(FTestFile, FTestDir, '.bak');
  Assert.IsNotEmpty(BakFile);
  Assert.IsTrue(TFile.Exists(BakFile));
  Assert.IsTrue(BakFile.EndsWith('.bak'));
end;


{ The '3' of '.mp3' belongs to the extension. A second backup named song.mp4.bak looks like the backup of another file }
procedure TTestLightCoreIO.TestBackupFileIncrement_ExtensionEndsInDigit_KeepsExtension;
var
  Source: string;
begin
  Source:= TPath.Combine(FTestDir, 'song.mp3');
  TFile.WriteAllText(Source, 'music');
  Assert.AreEqual(Source+ '.bak',     BackupFileIncrement(Source), 'First backup');
  Assert.AreEqual(Source+ '_001.bak', BackupFileIncrement(Source), 'Second backup');
  Assert.AreEqual(Source+ '_002.bak', BackupFileIncrement(Source), 'Third backup');
end;


{ A backup named data6.bak looks like another file }
procedure TTestLightCoreIO.TestBackupFileIncrement_SourceIsBak_KeepsName;
var
  Source: string;
begin
  Source:= TPath.Combine(FTestDir, 'data5.bak');
  TFile.WriteAllText(Source, 'data');
  Assert.AreEqual(TPath.Combine(FTestDir, 'data5_001.bak'), BackupFileIncrement(Source), 'First backup');
  Assert.AreEqual(TPath.Combine(FTestDir, 'data5_002.bak'), BackupFileIncrement(Source), 'Second backup');
end;


procedure TTestLightCoreIO.TestCopyFileTop_ShortSource_CopiesAll;
var
  Source, Dest: string;
begin
  Source:= TPath.Combine(FTestDir, 'short.txt');
  Dest  := TPath.Combine(FTestDir, 'top.txt');
  TFile.WriteAllText(Source, 'ABCDE');
  CopyFileTop(Source, Dest, 3);
  Assert.AreEqual('ABC', TFile.ReadAllText(Dest), 'The first 3 bytes');
  Assert.WillNotRaise(procedure begin CopyFileTop(Source, Dest, 100); end, NIL, 'A source shorter than CopyBytes');
  Assert.AreEqual('ABCDE', TFile.ReadAllText(Dest), 'All 5 bytes of the source');
end;


{ On the second run the output file matches the filter. It must not be merged into itself }
procedure TTestLightCoreIO.TestMergeFiles_OutputInSameFolder_SecondRun;
var
  Dir, OutFile: string;
begin
  Dir    := TPath.Combine(FTestDir, 'Merge');
  OutFile:= TPath.Combine(Dir, 'z.txt');
  TDirectory.CreateDirectory(Dir);
  TFile.WriteAllText(TPath.Combine(Dir, 'a.txt'), 'A');
  Assert.AreEqual(1, MergeFiles(Dir, '*.txt', OutFile, '', FALSE, TRUE), 'First run: count of the merged files');
  Assert.WillNotRaise(procedure begin Assert.AreEqual(1, MergeFiles(Dir, '*.txt', OutFile, '', FALSE, TRUE), 'Second run: count of the merged files'); end, NIL, 'Second run');
  Assert.AreEqual('AA', TFile.ReadAllText(OutFile), 'The second run appends to the output of the first');
end;


procedure TTestLightCoreIO.TestMergeTwoFiles_InputsUnchanged;
var
  File1, File2, OutFile: string;
begin
  File1  := TPath.Combine(FTestDir, 'one.txt');
  File2  := TPath.Combine(FTestDir, 'two.txt');
  OutFile:= TPath.Combine(FTestDir, 'both.txt');
  TFile.WriteAllText(File1, 'ONE');
  TFile.WriteAllText(File2, 'TWO');
  MergeTwoFiles(File1, File2, OutFile, '-');
  Assert.AreEqual('ONE-TWO', TFile.ReadAllText(OutFile), 'The merged file');

  { The output starts as a copy of the first file, so the second file as output would be overwritten before it is read }
  Assert.WillRaise(procedure begin MergeTwoFiles(File1, File2, File2, '-'); end, Exception, 'The output is the second input file');
  Assert.AreEqual('ONE', TFile.ReadAllText(File1), 'The first input file');
  Assert.AreEqual('TWO', TFile.ReadAllText(File2), 'The second input file');
end;


{ CopyFile returns FALSE when the copy fails; the log must say which file and why }
procedure TTestLightCoreIO.TestCopyFile_MissingSource_Logs;
var
  Missing, DestFile: string;
begin
  Assert.IsNotNull(AppDataCore, 'The test program has no AppDataCore');
  Missing := TPath.Combine(FTestDir, 'NoSuchSource_'+ TGUID.NewGuid.ToString+ '.txt');
  DestFile:= TPath.Combine(FTestDir, 'copied_missing.txt');
  Assert.IsFalse(FileExists(Missing), 'Test data: the source must not exist');

  Assert.IsFalse(LightCore.IO.CopyFile(Missing, DestFile), 'A copy of a missing file must give FALSE');
  Assert.IsTrue(Pos(Missing, AppDataCore.RamLog.GetAsText) > 0, 'The log must name the file that could not be copied');
end;


{$IFDEF MSWINDOWS}
procedure TTestLightCoreIO.TestCopyFile_LockedTarget_Logs;
var
  DestFile: string;
  Lock: TFileStream;
begin
  Assert.IsNotNull(AppDataCore, 'The test program has no AppDataCore');
  DestFile:= TPath.Combine(FTestDir, 'LockedTarget_'+ TGUID.NewGuid.ToString+ '.txt');

  Lock:= TFileStream.Create(DestFile, fmCreate OR fmShareExclusive);
  try
    Assert.IsFalse(LightCore.IO.CopyFile(FTestFile, DestFile), 'A copy onto a file held open exclusively must give FALSE');
  finally
    FreeAndNil(Lock);
  end;
  Assert.IsTrue(Pos(DestFile, AppDataCore.RamLog.GetAsText) > 0, 'The log must name the target that could not be written');
end;
{$ENDIF}


{ TPath.GetDirectoryName raises EPathTooLongException for a path of 260 or more characters on Windows before 10.0.14393 (TPath.CheckPathLength in System.IOUtils.pas).
  ExtractFilePath only cuts a string, so it must give the folder of a long path on every Windows. }
procedure TTestLightCoreIO.TestExtractFilePath_LongPath;
var
  LongDir: string;
begin
  LongDir:= StringOfChar('a', 300);
  Assert.AreEqual('C:\'+ LongDir+ '\',             LightCore.IO.ExtractFilePath('C:\'+ LongDir+ '\file.txt'),             'Drive path');
  Assert.AreEqual('\\server\share\'+ LongDir+ '\', LightCore.IO.ExtractFilePath('\\server\share\'+ LongDir+ '\file.txt'), 'UNC path');
  Assert.AreEqual('C:\'+ LongDir+ '\',             LightCore.IO.ExtractFilePath('C:\'+ LongDir+ '/file.txt'),             'The last separator is a forward slash');
  Assert.AreEqual('C:\'+ LongDir+ '\',             LightCore.IO.ExtractFilePath('  C:\'+ LongDir+ '\file.txt  '),         'Spaces around the path');
end;


{ A caller must be able to catch the "folder path too long" refusal by its type }
procedure TTestLightCoreIO.TestListFilesOf_LongRoot_RaisesTyped;
var
  LongFolder: string;
begin
  LongFolder:= 'C:\'+ StringOfChar('a', MAXPATH);   { Need not exist: the length is checked first }
  Assert.WillRaise(
    procedure
    var Files: TStringList;
    begin
      Files:= ListFilesOf(LongFolder, '*.*', TRUE, FALSE);
      FreeAndNil(Files);
    end,
    EFolderPathTooLong, 'A folder path of MAXPATH or more characters');
end;


{ System.SysUtils.ForceDirectories raises on a relative path with one level. ForceDirectoriesB promises never to raise }
procedure TTestLightCoreIO.TestForceDirectoriesB_RelativePath_Created;
var
  OldDir: string;
begin
  OldDir:= GetCurrentDir;
  Assert.IsTrue(SetCurrentDir(FTestDir), 'Precondition: cannot enter '+ FTestDir);
  try
    Assert.IsTrue(ForceDirectoriesB('Relative'), 'One level');
    Assert.IsTrue(ForceDirectoriesB('Relative2'+ PathDelim+ 'Sub'), 'Two levels');
  finally
    SetCurrentDir(OldDir);   { TearDown cannot delete the current directory }
  end;
  Assert.IsTrue(TDirectory.Exists(TPath.Combine(FTestDir, 'Relative')));
  Assert.IsTrue(TDirectory.Exists(TPath.Combine(FTestDir, 'Relative2'+ PathDelim+ 'Sub')));
end;


{ Only the excluded folder and what lies below it is skipped, not the folders above it }
procedure TTestLightCoreIO.TestListFilesOf_ExcludedFolder_KeepsFilesOfItsParent;
var
  Parent, Skip: string;
  Excluded, Files: TStringList;
begin
  Parent:= TPath.Combine(FTestDir, 'Parent');
  Skip  := TPath.Combine(Parent, 'Skip');
  TDirectory.CreateDirectory(TPath.Combine(Skip, 'Below'));
  TFile.WriteAllText(TPath.Combine(Parent, 'keep.txt'), 'a');
  TFile.WriteAllText(TPath.Combine(Skip, 'skip.txt'), 'b');
  TFile.WriteAllText(TPath.Combine(TPath.Combine(Skip, 'Below'), 'below.txt'), 'c');

  Files:= NIL;
  Excluded:= TStringList.Create;
  try
    Excluded.Add(Skip);
    Files:= ListFilesOf(FTestDir, '*.*', FALSE, TRUE, Excluded);
    Assert.IsTrue(Files.IndexOf('keep.txt') >= 0, 'A file in the parent of the excluded folder must be listed');
    Assert.IsTrue(Files.IndexOf('skip.txt') < 0, 'A file in the excluded folder must be skipped');
    Assert.IsTrue(Files.IndexOf('below.txt') < 0, 'A file below the excluded folder must be skipped');
    Assert.AreEqual(2, Files.Count, 'test.txt of the root folder and keep.txt. Got: '+ Files.Text);
  finally
    FreeAndNil(Files);
    FreeAndNil(Excluded);
  end;
end;


procedure TTestLightCoreIO.TestCopyFolder_EmptySubfolder_Created;
var
  SrcDir, DestDir: string;
begin
  SrcDir := TPath.Combine(FTestDir, 'copysrc');
  DestDir:= TPath.Combine(FTestDir, 'copydest');
  TDirectory.CreateDirectory(TPath.Combine(SrcDir, 'Empty'));
  TDirectory.CreateDirectory(TPath.Combine(TPath.Combine(SrcDir, 'Full'), 'EmptyBelow'));
  TFile.WriteAllText(TPath.Combine(TPath.Combine(SrcDir, 'Full'), 'file.txt'), 'content');

  Assert.AreEqual(0, CopyFolder(SrcDir, DestDir), 'Count of failed copies');
  Assert.IsTrue(TFile.Exists(TPath.Combine(TPath.Combine(DestDir, 'Full'), 'file.txt')));
  Assert.IsTrue(TDirectory.Exists(TPath.Combine(DestDir, 'Empty')), 'An empty subfolder must be created in the destination');
  Assert.IsTrue(TDirectory.Exists(TPath.Combine(TPath.Combine(DestDir, 'Full'), 'EmptyBelow')), 'An empty subfolder of a subfolder too');
end;


{ With a file filter, the subfolders that hold no matching file are not wanted }
procedure TTestLightCoreIO.TestCopyFolder_FileFilter_NoEmptySubfolder;
var
  SrcDir, DestDir: string;
begin
  SrcDir := TPath.Combine(FTestDir, 'copysrc');
  DestDir:= TPath.Combine(FTestDir, 'copydest');
  TDirectory.CreateDirectory(TPath.Combine(SrcDir, 'Empty'));
  TFile.WriteAllText(TPath.Combine(SrcDir, 'file.txt'), 'content');

  Assert.AreEqual(0, CopyFolder(SrcDir, DestDir, TRUE, '*.txt'), 'Count of failed copies');
  Assert.IsTrue(TFile.Exists(TPath.Combine(DestDir, 'file.txt')));
  Assert.IsFalse(TDirectory.Exists(TPath.Combine(DestDir, 'Empty')), 'A filtered copy must not create an empty subfolder');
end;


{ The destination lies below a file, so it cannot be created. The source holds a subfolder and no file.
  0 would tell MoveFolder that the copy is complete, and MoveFolder would delete the source }
procedure TTestLightCoreIO.TestCopyFolder_NoFiles_DestinationImpossible_NotZero;
var
  SrcDir: string;
begin
  SrcDir:= TPath.Combine(FTestDir, 'copysrc');
  TDirectory.CreateDirectory(TPath.Combine(SrcDir, 'Empty'));
  Assert.IsTrue(TFile.Exists(FTestFile), 'Precondition: the file that blocks the destination');

  Assert.AreEqual(1, CopyFolder(SrcDir, TPath.Combine(FTestFile, 'copydest')), 'A destination that cannot be created is a failure, also with no file to copy');
end;


{$IFDEF MSWINDOWS}
{ ListFilesOf must list the files of a subfolder whose path is longer than MAXPATH, in the plain form (no \\?\ prefix).
  A routine that skips such a subfolder gives a list with files missing.
  The subfolder and its file are made in the \\?\ form, so the length limit of the plain form does not matter. }
procedure TTestLightCoreIO.TestListFilesOf_LongSubfolder_Listed;
CONST
  TargetLen = 252;
var
  LongSub, LongFile: string;
  Files: TStringList;
begin
  LongSub:= TPath.Combine(FTestDir, StringOfChar('L', TargetLen - Length(FTestDir) - 1));
  Assert.AreEqual(TargetLen, Integer(Length(LongSub)), 'Test data: the length of the subfolder path');
  Assert.IsTrue(System.SysUtils.CreateDir('\\?\'+ LongSub), 'Cannot create the long test folder: '+ LongSub);
  LongFile:= LongSub+ '\inside.txt';
  try
    TFileStream.Create('\\?\'+ LongFile, fmCreate).Free;   { Raises when the file cannot be made }

    Files:= ListFilesOf(FTestDir, '*.*', TRUE, TRUE);
    try
      Assert.AreEqual(2, Files.Count, 'test.txt from the root folder and inside.txt from the long subfolder');
      Assert.IsTrue(Files.IndexOf(LongFile) >= 0, 'The file of the long subfolder, in the plain form: '+ LongFile);
      Assert.IsTrue(Pos('\\?\', Files.Text) = 0, 'No entry may carry the \\?\ prefix');
    finally
      FreeAndNil(Files);
    end;
  finally
    System.SysUtils.DeleteFile('\\?\'+ LongFile);
    System.SysUtils.RemoveDir('\\?\'+ LongSub);
  end;
end;


CONST
  Over260Len = 300;   { Over MAX_PATH (260) }
  MidLen     = 200;   { NTFS allows at most 255 characters in one name, so the 300 characters are made of two names }

{ Deletes a test tree that holds paths over MAX_PATH. Folder is in the \\?\ form. Deepest entries first.
  TearDown cannot remove such a tree: TDirectory.Delete works with the plain form.
  Deletes only inside TestDir, the folder that this run of the test created (C:\Projects\.claude\rules\delphi-code.md). }
procedure deleteTreeExtended(CONST Folder, TestDir: string);
VAR SR: TSearchRec;
begin
  if NOT StartsText('\\?\'+ IncludeTrailingPathDelimiter(TestDir), Folder)
  then raise Exception.Create('deleteTreeExtended: refused, the folder is outside the test folder: '+ Folder);

  if FindFirst(Folder+ '\*', faAnyFile, SR) = 0 then
    try
      repeat
        if (SR.Name = '.') OR (SR.Name = '..') then Continue;
        if (SR.Attr AND faDirectory) <> 0
        then deleteTreeExtended(Folder+ '\'+ SR.Name, TestDir)
        else System.SysUtils.DeleteFile(Folder+ '\'+ SR.Name);
      until FindNext(SR) <> 0;
    finally
      System.SysUtils.FindClose(SR);
    end;
  System.SysUtils.RemoveDir(Folder);
end;


{ FileName is in the plain form; the file is written through the \\?\ form }
procedure writeFileExtended(CONST FileName, Content: string);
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


{ Makes FTestDir\MMM...\LLL...\deep\ : Mid has 200 characters, Long has 300, Deep is below Long.
  inside.txt (5 bytes) is in Long, deeper.txt (7 bytes) in Deep. Everything is made through the \\?\ form.
  The last check proves that this test program cannot reach Long in the plain form, as every program without
  the longPathAware manifest cannot. Without that, the tests that use this tree would prove nothing. }
procedure TTestLightCoreIO.MakeOver260Tree(out Mid, Long, Deep: string);
begin
  Mid := TPath.Combine(FTestDir, StringOfChar('M', MidLen - Length(FTestDir) - 1));
  Long:= Mid+ '\'+ StringOfChar('L', Over260Len - MidLen - 1);
  Deep:= Long+ '\deep';
  Assert.AreEqual(Over260Len, Integer(Length(Long)), 'Test data: the length of the long subfolder path');
  Assert.IsTrue(System.SysUtils.CreateDir('\\?\'+ Mid),  'Cannot create the test folder: '+ Mid);
  Assert.IsTrue(System.SysUtils.CreateDir('\\?\'+ Long), 'Cannot create the test folder: '+ Long);
  Assert.IsTrue(System.SysUtils.CreateDir('\\?\'+ Deep), 'Cannot create the test folder: '+ Deep);
  writeFileExtended(Long+ '\inside.txt', 'AAAAA');
  writeFileExtended(Deep+ '\deeper.txt', 'BBBBBBB');
  Assert.IsFalse(System.SysUtils.DirectoryExists(Long), 'Precondition: this test program must not reach a path over MAX_PATH in the plain form');
end;


{ ListFilesOf must list the files of a subfolder over MAX_PATH and of the subfolders below it, in the plain form.
  Until this test, a subfolder of 260 or more characters was skipped in silence: DirectoryExists got the plain form,
  and TDirectory.GetDirectories never walked below such a folder (FindFirst with the plain form). }
procedure TTestLightCoreIO.TestListFilesOf_Over260Subfolder_Listed;
var
  Mid, Long, Deep: string;
  Files: TStringList;
begin
  try
    MakeOver260Tree(Mid, Long, Deep);
    Files:= ListFilesOf(FTestDir, '*.*', TRUE, TRUE);
    try
      Assert.AreEqual(3, Files.Count, 'test.txt, inside.txt and deeper.txt. Got: '+ Files.Text);
      Assert.IsTrue(Files.IndexOf(Long+ '\inside.txt') >= 0, 'The file of the 300-character subfolder, in the plain form');
      Assert.IsTrue(Files.IndexOf(Deep+ '\deeper.txt') >= 0, 'The file of the subfolder below it, in the plain form');
      Assert.IsTrue(Pos('\\?\', Files.Text) = 0, 'No entry may carry the \\?\ prefix');
    finally
      FreeAndNil(Files);
    end;
  finally
    if Mid <> '' then deleteTreeExtended('\\?\'+ Mid, FTestDir);
  end;
end;


{ GetFolderSize must count the files of a subfolder over MAX_PATH too }
procedure TTestLightCoreIO.TestGetFolderSize_Over260Subfolder;
var
  Mid, Long, Deep: string;
begin
  try
    MakeOver260Tree(Mid, Long, Deep);
    Assert.AreEqual(TFile.GetSize(FTestFile)+ 5+ 7, GetFolderSize(FTestDir), 'test.txt + inside.txt (5) + deeper.txt (7)');
  finally
    if Mid <> '' then deleteTreeExtended('\\?\'+ Mid, FTestDir);
  end;
end;


{ GetFileSize answers -1 for a file whose name ends in a space, because Windows drops the space from the plain path.
  GetFolderSize must leave such a file out, not take 1 byte off the total }
procedure TTestLightCoreIO.TestGetFolderSize_UnreadableFile_NotSubtracted;
var
  Odd: string;
  Files: TStringList;
begin
  Odd:= TPath.Combine(FTestDir, 'odd.txt')+ ' ';
  try
    writeFileExtended(Odd, 'AAAAA');
    Files:= ListFilesOf(FTestDir, '*.*', TRUE, TRUE);
    try
      Assert.IsTrue(Files.IndexOf(Odd) >= 0, 'Precondition: the file must be listed. Got: '+ Files.Text);
    finally
      FreeAndNil(Files);
    end;
    Assert.AreEqual(Int64(-1), GetFileSize(Odd), 'Precondition: the size of the file cannot be read');
    Assert.AreEqual(TFile.GetSize(FTestFile), GetFolderSize(FTestDir), 'The size of test.txt alone');
  finally
    System.SysUtils.DeleteFile('\\?\'+ Odd);
  end;
end;


{ CopyFolder must copy a subfolder over MAX_PATH, to a destination that is over MAX_PATH too.
  A file it cannot copy makes MoveFolder refuse; a file that ListFilesOf skips is left out of the copy with no failure counted. }
procedure TTestLightCoreIO.TestCopyFolder_Over260Subfolder;
var
  Mid, Long, Deep, DstDir, DstLong, DstDeep: string;
begin
  DstDir:= '';
  try
    MakeOver260Tree(Mid, Long, Deep);
    DstDir := TPath.Combine(FTestDir, StringOfChar('C', MidLen - Length(FTestDir) - 1));   { As long as Mid, so the copies are over MAX_PATH too }
    DstLong:= DstDir+ Copy(Long, Length(Mid)+ 1, MaxInt);
    DstDeep:= DstDir+ Copy(Deep, Length(Mid)+ 1, MaxInt);

    Assert.AreEqual(0, CopyFolder(Mid, DstDir, TRUE), 'Count of the files that failed to copy');
    Assert.AreEqual(Int64(5), TFile.GetSize(DstLong+ '\inside.txt'), 'The copy of inside.txt');   { TFile.GetSize adds the \\?\ prefix itself }
    Assert.AreEqual(Int64(7), TFile.GetSize(DstDeep+ '\deeper.txt'), 'The copy of deeper.txt');
  finally
    if Mid    <> '' then deleteTreeExtended('\\?\'+ Mid, FTestDir);
    if DstDir <> '' then deleteTreeExtended('\\?\'+ DstDir, FTestDir);
  end;
end;


{ MergeFiles must merge the files of a subfolder over MAX_PATH too }
procedure TTestLightCoreIO.TestMergeFiles_Over260Subfolder;
var
  Mid, Long, Deep, OutFile: string;
begin
  try
    MakeOver260Tree(Mid, Long, Deep);
    OutFile:= TPath.Combine(FTestDir, 'merged.txt');
    Assert.AreEqual(2, MergeFiles(Mid, '*.*', OutFile, '', TRUE, TRUE), 'Count of the merged files');
    Assert.AreEqual('AAAAABBBBBBB', TFile.ReadAllText(OutFile), 'inside.txt, then deeper.txt (the folder walk goes top down)');
  finally
    if Mid <> '' then deleteTreeExtended('\\?\'+ Mid, FTestDir);
  end;
end;


{ A folder whose name ends in a space can be made only through the \\?\ form. Linux and a NAS make such folders too.
  ListFilesOf must list its files: MoveFolder deletes the source, so a file that is skipped in silence is lost. }
procedure TTestLightCoreIO.TestListFilesOf_SubfolderEndsInSpace_Listed;
var
  SpaceDir: string;
  Files: TStringList;
begin
  SpaceDir:= TPath.Combine(FTestDir, 'Space')+ ' ';
  try
    Assert.IsTrue(System.SysUtils.CreateDir('\\?\'+ SpaceDir), 'Precondition: cannot create the test folder');
    writeFileExtended(SpaceDir+ '\inside.txt', 'AAAAA');

    Files:= ListFilesOf(FTestDir, '*.*', TRUE, TRUE);
    try
      Assert.IsTrue(Files.IndexOf(SpaceDir+ '\inside.txt') >= 0, 'The file of the folder "Space " must be listed. Got: '+ Files.Text);
      Assert.AreEqual(2, Files.Count, 'test.txt and inside.txt. Got: '+ Files.Text);
    finally
      FreeAndNil(Files);
    end;
  finally
    deleteTreeExtended('\\?\'+ SpaceDir, FTestDir);
  end;
end;


{ RecycleItemSilent sends a throwaway file to the Recycle Bin, with no dialog.
  The file lies in a folder this run made under C:\test delete\ (Test.RunFolder), never in %TEMP%.
  Each run of this test leaves one small file in the Recycle Bin. }
procedure TTestLightCoreIO.TestRecycleItemSilent_File_GoneAndTrue;
var
  Folder, F: string;
begin
  Folder:= NewDeleteTestFolder(RecycleSilentPrefix);
  try
    F:= Folder + 'recycle.txt';
    TFile.WriteAllText(F, 'throwaway file of '+ Folder);
    Assert.IsTrue(FileExists(F), 'Precondition: cannot create '+ F);
    Assert.IsTrue(IsInsideFolder(F, Folder), 'A test gives RecycleItemSilent only a path inside its own folder '+ Folder+ ', not '+ F);
    Assert.IsTrue(DriveHasRecycleBin(F), 'Precondition: '+ DeleteTestRoot+ ' must be on a drive with a Recycle Bin: '+ F);

    Assert.IsTrue(RecycleItemSilent(F), 'RecycleItemSilent must succeed on a throwaway file');
    Assert.IsFalse(FileExists(F), 'The file must be gone from its folder: '+ F);
  finally
    DeleteDeleteTestFolder(Folder, RecycleSilentPrefix);
  end;
end;


{ An empty name raises before any check or delete }
procedure TTestLightCoreIO.TestRecycleItemSilent_EmptyName_Raises;
begin
  Assert.WillRaise(
    procedure
    begin
      RecycleItemSilent('');
    end,
    Exception, 'RecycleItemSilent must raise on an empty name');
end;




{ LISTFILESOF - THE CONTRACT }

procedure TTestListFilesOf.Setup;
begin
  FDir:= TPath.Combine(TPath.GetTempPath, 'ListFilesOfTest_' + TGUID.NewGuid.ToString);
  TDirectory.CreateDirectory(FDir);
end;


{ No junction may be left here: each junction test removes its own link }
procedure TTestListFilesOf.TearDown;
begin
  if TDirectory.Exists(FDir)
  then TDirectory.Delete(FDir, TRUE);
end;


{ Makes the file and its folder }
procedure TTestListFilesOf.addFile(CONST RelName: string);
VAR FileName: string;
begin
  FileName:= FDir+ '\'+ RelName;
  TDirectory.CreateDirectory(ExtractFileDir(FileName));
  TFile.WriteAllText(FileName, 'x');
end;


{ Compares names, count and order }
procedure TTestListFilesOf.checkList(CONST Expected: array of string; CONST Folder, FileType: string; CONST ReturnFullPath, DigSubdirectories: Boolean; CONST Msg: string; ExcludeFolders: TStrings= NIL);
VAR Files: TStringList;
begin
  Files:= ListFilesOf(Folder, FileType, ReturnFullPath, DigSubdirectories, ExcludeFolders);
  try
    Assert.AreEqual(string.Join('|', Expected), string.Join('|', Files.ToStringArray), Msg);
  finally
    FreeAndNil(Files);
  end;
end;


{ The junction Link -> Target. "mklink /J" needs no administrator rights }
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
  try
    WaitForSingleObject(ProcInfo.hProcess, 10000);
    Result:= GetExitCodeProcess(ProcInfo.hProcess, ProcExit) AND (ProcExit = 0);
  finally
    CloseHandle(ProcInfo.hThread);
    CloseHandle(ProcInfo.hProcess);
  end;
end;


{ The files of a folder come before its subfolders, also when their names sort after them.
  A subfolder is followed by its own subfolders before the next one }
procedure TTestListFilesOf.Order_FilesOfAFolderThenItsSubfolders;
begin
  addFile('zz.txt');
  addFile('A\zz.txt');
  addFile('A\Sub\Deep\d.txt');
  addFile('A\Sub\s.txt');
  addFile('A-B\x.txt');
  addFile('B\b.txt');
  addFile('aa.txt');
  checkList([FDir+ '\aa.txt', FDir+ '\zz.txt', FDir+ '\A\zz.txt', FDir+ '\A\Sub\s.txt', FDir+ '\A\Sub\Deep\d.txt', FDir+ '\A-B\x.txt', FDir+ '\B\b.txt'],
            FDir, '*.*', TRUE, TRUE, 'Order');
end;


procedure TTestListFilesOf.TopLevelOnly;
begin
  addFile('root.txt');
  addFile('A\a.txt');
  checkList([FDir+ '\root.txt'], FDir, '*.*', TRUE,  FALSE, 'Full path');
  checkList(['root.txt'],        FDir, '*.*', FALSE, FALSE, 'Name only');
end;


procedure TTestListFilesOf.FullPath_KeepsTheSpellingOfTheCaller;
VAR Slashes, Dots: string;
begin
  addFile('root.txt');
  addFile('A\a.txt');
  checkList([FDir+ '\root.txt', FDir+ '\A\a.txt'], FDir,      '*.*', TRUE, TRUE, 'No delimiter at the end');
  checkList([FDir+ '\root.txt', FDir+ '\A\a.txt'], FDir+ '\', '*.*', TRUE, TRUE, 'Delimiter at the end');
  checkList([UpperCase(FDir)+ '\root.txt', UpperCase(FDir)+ '\A\a.txt'], UpperCase(FDir), '*.*', TRUE, TRUE, 'Upper case');

  Slashes:= StringReplace(FDir, '\', '/', [rfReplaceAll]);
  checkList([Slashes+ '\root.txt', Slashes+ '\A\a.txt'], Slashes, '*.*', TRUE, TRUE, 'Slashes');

  Dots:= FDir+ '\A\..';
  checkList([Dots+ '\root.txt', Dots+ '\A\a.txt'], Dots, '*.*', TRUE, TRUE, 'A path with ".."');

  checkList(['\\?\'+ FDir+ '\root.txt', '\\?\'+ FDir+ '\A\a.txt'], '\\?\'+ FDir, '*.*', TRUE, TRUE, 'The \\?\ prefix stays when the caller gave it');
end;


procedure TTestListFilesOf.FullPath_RelativeFolder;
VAR OldDir: string;
begin
  addFile('Rel\root.txt');
  addFile('Rel\A\a.txt');
  OldDir:= GetCurrentDir;
  Assert.IsTrue(SetCurrentDir(FDir), 'Precondition: cannot enter '+ FDir);
  try
    checkList(['Rel\root.txt', 'Rel\A\a.txt'], 'Rel', '*.*', TRUE, TRUE, 'A relative folder gives relative names');
  finally
    SetCurrentDir(OldDir);   { TearDown cannot delete the current directory }
  end;
end;


procedure TTestListFilesOf.NamesOnly_KeepsDuplicates;
begin
  addFile('same.txt');
  addFile('A\same.txt');
  addFile('A\Sub\same.txt');
  checkList(['same.txt', 'same.txt', 'same.txt'], FDir, '*.txt', FALSE, TRUE, 'One entry per file');
end;


procedure TTestListFilesOf.Mask_AllFiles_IncludesNamesWithoutExtension;
begin
  addFile('README');
  addFile('a.txt');
  checkList(['a.txt', 'README'], FDir, '*.*',       FALSE, FALSE, '*.*');
  checkList(['a.txt', 'README'], FDir, '*',         FALSE, FALSE, '*');
  checkList(['a.txt', 'README'], FDir, '*.bin;*.*', FALSE, FALSE, '*.* as the second type');
  checkList(['a.txt'],           FDir, 'a*.*',      FALSE, FALSE, 'Only the exact *.* means all files');
end;


procedure TTestListFilesOf.Mask_SeveralTypes_CaseIgnored_FileListedOnce;
begin
  addFile('a.TXT');
  addFile('b.log');
  addFile('c.bin');
  addFile('d.txt.bak');
  checkList(['a.TXT', 'b.log'], FDir, '*.txt;*.LOG',     FALSE, FALSE, 'Two types');
  checkList(['a.TXT', 'b.log'], FDir, '*.log;*.txt',     FALSE, FALSE, 'The order of the types does not matter');
  checkList(['a.TXT'],          FDir, 'a.*;*.txt;?.txt', FALSE, FALSE, 'A file that fits several types');
  checkList(['b.log', 'c.bin'], FDir, '[b-c].*',         FALSE, FALSE, 'A set of characters');
  checkList([],                 FDir, '*.zip',           FALSE, FALSE, 'No match');
end;


procedure TTestListFilesOf.Mask_EmptyPartsAndSpaces;
begin
  addFile('a.txt');
  addFile('b.log');
  checkList([],        FDir, '',              FALSE, FALSE, 'An empty type fits no file');
  checkList([],        FDir, ';',             FALSE, FALSE, 'Only empty types');
  checkList(['a.txt'], FDir, ';*.txt;;',      FALSE, FALSE, 'Empty types beside a real one');
  checkList(['a.txt'], FDir, '*.txt; *.log',  FALSE, FALSE, 'A space belongs to the type');
end;


procedure TTestListFilesOf.Mask_MatchesTheNameNotTheFolder;
begin
  addFile('Folder.txt\a.bin');
  addFile('Folder.bin\a.txt');
  checkList([FDir+ '\Folder.bin\a.txt'], FDir, '*.txt', TRUE, TRUE, 'A folder is never listed and never tested against the type');
end;


procedure TTestListFilesOf.Mask_Invalid_RaisesOnlyWhenAFileIsTested;
begin
  checkList([], FDir, '[', FALSE, FALSE, 'An empty folder tests no file');
  addFile('a.txt');
  checkList(['a.txt'], FDir, '*.txt;[', FALSE, FALSE, 'The first type fits, so the second is not looked at');
  Assert.WillRaise(
    procedure
    VAR Files: TStringList;
    begin
      Files:= ListFilesOf(FDir, '[', FALSE, FALSE);
      FreeAndNil(Files);
    end,
    EMaskException, 'A type that System.Masks cannot read');
end;


procedure TTestListFilesOf.HiddenAndSystem_Listed;
begin
  addFile('hidden.txt');
  addFile('system.txt');
  addFile('Secret\inside.txt');
  Assert.IsTrue(SetFileAttributes(PChar(FDir+ '\hidden.txt'), FILE_ATTRIBUTE_HIDDEN), 'Precondition: hidden file');
  Assert.IsTrue(SetFileAttributes(PChar(FDir+ '\system.txt'), FILE_ATTRIBUTE_HIDDEN OR FILE_ATTRIBUTE_SYSTEM), 'Precondition: system file');
  Assert.IsTrue(SetFileAttributes(PChar(FDir+ '\Secret'), FILE_ATTRIBUTE_HIDDEN OR FILE_ATTRIBUTE_SYSTEM), 'Precondition: hidden folder');
  checkList(['hidden.txt', 'system.txt', 'inside.txt'], FDir, '*.txt', FALSE, TRUE, 'Hidden and system');
end;


procedure TTestListFilesOf.Exclude_OnlyWholeFolderNames;
VAR Excluded: TStringList;
begin
  addFile('root.txt');
  addFile('Skip\s.txt');
  addFile('Skip\Below\b.txt');
  addFile('Skipper\k.txt');
  addFile('Two\Skip\t.txt');
  Excluded:= TStringList.Create;
  try
    checkList(['root.txt', 's.txt', 'b.txt', 'k.txt', 't.txt'], FDir, '*.*', FALSE, TRUE, 'An empty list excludes nothing', Excluded);
    Excluded.Add('');
    checkList(['root.txt', 's.txt', 'b.txt', 'k.txt', 't.txt'], FDir, '*.*', FALSE, TRUE, 'An empty line excludes nothing', Excluded);
    Excluded.Add(FDir+ '\Skip');
    checkList(['root.txt', 'k.txt', 't.txt'], FDir, '*.*', FALSE, TRUE, 'No delimiter at the end', Excluded);
    Excluded[1]:= UpperCase(FDir)+ '\SKIP\';
    checkList(['root.txt', 'k.txt', 't.txt'], FDir, '*.*', FALSE, TRUE, 'Upper case, delimiter at the end', Excluded);
    Excluded.Add(FDir+ '\Two\Skip');
    checkList(['root.txt', 'k.txt'], FDir, '*.*', FALSE, TRUE, 'Two folders', Excluded);
    Excluded.Clear;
    Excluded.Add('Skip');
    checkList(['root.txt', 's.txt', 'b.txt', 'k.txt', 't.txt'], FDir, '*.*', FALSE, TRUE, 'A name without its path excludes nothing', Excluded);
  finally
    FreeAndNil(Excluded);
  end;
end;


{ The list is compared only with the subfolders, never with aFolder itself }
procedure TTestListFilesOf.Exclude_TheRoot_ListsOnlyItsOwnFiles;
VAR Excluded: TStringList;
begin
  addFile('root.txt');
  addFile('A\a.txt');
  Excluded:= TStringList.Create;
  try
    Excluded.Add(FDir);
    checkList(['root.txt'], FDir, '*.*', FALSE, TRUE, 'The root is excluded', Excluded);
  finally
    FreeAndNil(Excluded);
  end;
end;


procedure TTestListFilesOf.EmptyFolder_EmptyList;
begin
  TDirectory.CreateDirectory(FDir+ '\Empty');
  checkList([], FDir, '*.*', TRUE, TRUE, 'No file anywhere');
end;


procedure TTestListFilesOf.MissingFolder_Raises;
VAR
  Folder, Msg: string;
  Files: TStringList;
begin
  addFile('file.txt');
  for Folder in TArray<string>.Create('', FDir+ '\missing', FDir+ '\file.txt') do
    begin
      Msg:= '';
      Files:= NIL;
      try
        try
          Files:= ListFilesOf(Folder, '*.*', TRUE, TRUE);
        finally
          FreeAndNil(Files);
        end;
      except
        on E: Exception do Msg:= E.ClassName+ ': '+ E.Message;
      end;
      Assert.AreEqual('Exception: Folder does not exist! '+ #13#10+ Folder, Msg, 'Folder: "'+ Folder+ '"');
    end;
end;


procedure TTestListFilesOf.Junction_IsFollowed;
VAR Link: string;
begin
  addFile('Target\t.txt');
  addFile('Target\Sub\s.txt');
  Link:= FDir+ '\Link';
  Assert.IsTrue(makeJunction(Link, FDir+ '\Target'), 'Precondition: mklink /J must create the junction');
  try
    checkList([FDir+ '\Link\t.txt', FDir+ '\Link\Sub\s.txt', FDir+ '\Target\t.txt', FDir+ '\Target\Sub\s.txt'],
              FDir, '*.*', TRUE, TRUE, 'The files are listed through the link and through the folder');
  finally
    System.SysUtils.RemoveDir(Link);   { Removes the link, not its target }
  end;
  Assert.IsTrue(FileExists(FDir+ '\Target\t.txt'), 'The target must survive');
end;


procedure TTestListFilesOf.Junction_TargetGone_Skipped;
VAR Link: string;
begin
  addFile('root.txt');
  TDirectory.CreateDirectory(FDir+ '\Target');
  Link:= FDir+ '\Link';
  Assert.IsTrue(makeJunction(Link, FDir+ '\Target'), 'Precondition: mklink /J must create the junction');
  try
    Assert.IsTrue(System.SysUtils.RemoveDir(FDir+ '\Target'), 'Precondition: remove the target');
    checkList(['root.txt'], FDir, '*.*', FALSE, TRUE, 'A link to nowhere is skipped in silence');
  finally
    System.SysUtils.RemoveDir(Link);
  end;
end;


{ System.SysUtils.DirectoryExists answers FALSE for a junction while another program has the target open for writing.
  CopyFolder counts such a link as one failure, because ListFilesOf leaves out the files that lie directly in it }
procedure TTestListFilesOf.Junction_TargetHeldOpen_OwnFilesSkipped;
VAR
  Link: string;
  Handle: THandle;
begin
  addFile('Target\t.txt');
  addFile('Target\Sub\s.txt');
  Link:= FDir+ '\Link';
  Assert.IsTrue(makeJunction(Link, FDir+ '\Target'), 'Precondition: mklink /J must create the junction');
  try
    Handle:= CreateFile(PChar(FDir+ '\Target'), GENERIC_WRITE, FILE_SHARE_READ OR FILE_SHARE_WRITE OR FILE_SHARE_DELETE, NIL, OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, 0);
    Assert.AreNotEqual(INVALID_HANDLE_VALUE, Handle, 'Precondition: open the target for writing');
    try
      Assert.IsFalse(System.SysUtils.DirectoryExists(Link), 'Precondition: the link must look missing');
      checkList([FDir+ '\Link\Sub\s.txt', FDir+ '\Target\t.txt', FDir+ '\Target\Sub\s.txt'],
                FDir, '*.*', TRUE, TRUE, 'Link\t.txt is left out, the subfolder of the link is not');
    finally
      CloseHandle(Handle);
    end;
  finally
    System.SysUtils.RemoveDir(Link);
  end;
end;



{ LISTDIRECTORIESOF - THE CONTRACT }

procedure TTestListDirectoriesOf.Setup;
begin
  FDir:= TPath.Combine(TPath.GetTempPath, 'ListDirsOfTest_' + TGUID.NewGuid.ToString);
  TDirectory.CreateDirectory(FDir);
end;


{ No junction may be left here: each junction test removes its own link }
procedure TTestListDirectoriesOf.TearDown;
begin
  if TDirectory.Exists(FDir)
  then TDirectory.Delete(FDir, TRUE);
end;


procedure TTestListDirectoriesOf.addFolder(CONST RelName: string);
begin
  TDirectory.CreateDirectory(FDir+ '\'+ RelName);
end;


{ Compares names, count and order }
procedure TTestListDirectoriesOf.checkList(CONST Expected: array of string; CONST Folder: string; CONST ReturnFullPath, DigSubdirectories: Boolean; CONST Msg: string);
VAR Dirs: TStringList;
begin
  Dirs:= ListDirectoriesOf(Folder, ReturnFullPath, DigSubdirectories);
  try
    Assert.AreEqual(string.Join('|', Expected), string.Join('|', Dirs.ToStringArray), Msg);
  finally
    FreeAndNil(Dirs);
  end;
end;


procedure TTestListDirectoriesOf.Order_FolderThenItsSubfolders;
begin
  addFolder('B');
  addFolder('A\Sub\Deep');
  addFolder('A\Zub');
  addFolder('A-B');
  checkList([FDir+ '\A\', FDir+ '\A\Sub\', FDir+ '\A\Sub\Deep\', FDir+ '\A\Zub\', FDir+ '\A-B\', FDir+ '\B\'], FDir, TRUE, TRUE, 'Order, and a delimiter at the end of each path');
end;


procedure TTestListDirectoriesOf.TopLevelOnly;
begin
  addFolder('A\Sub');
  addFolder('B');
  checkList([FDir+ '\A\', FDir+ '\B\'], FDir, TRUE,  FALSE, 'Full path');
  checkList(['A', 'B'],                 FDir, FALSE, FALSE, 'Name only, no delimiter');
end;


procedure TTestListDirectoriesOf.NamesOnly_KeepsDuplicatesAndDots;
begin
  addFolder('Same\Same');
  addFolder('v1.2.3');
  addFolder('.git');
  checkList(['.git', 'Same', 'Same', 'v1.2.3'], FDir,      FALSE, TRUE, 'No delimiter at the end of the root');
  checkList(['.git', 'Same', 'Same', 'v1.2.3'], FDir+ '\', FALSE, TRUE, 'Delimiter at the end of the root');
end;


procedure TTestListDirectoriesOf.FullPath_KeepsTheSpellingOfTheCaller;
VAR Slashes, Dots: string;
begin
  addFolder('A\Sub');
  checkList([FDir+ '\A\', FDir+ '\A\Sub\'], FDir+ '\', TRUE, TRUE, 'Delimiter at the end');
  checkList([UpperCase(FDir)+ '\A\', UpperCase(FDir)+ '\A\Sub\'], UpperCase(FDir), TRUE, TRUE, 'Upper case');

  Slashes:= StringReplace(FDir, '\', '/', [rfReplaceAll]);
  checkList([Slashes+ '\A\', Slashes+ '\A\Sub\'], Slashes,      TRUE, TRUE, 'Slashes');
  checkList([Slashes+ '/A\', Slashes+ '/A\Sub\'], Slashes+ '/', TRUE, TRUE, 'Slash at the end');

  Dots:= FDir+ '\A\..';
  checkList([Dots+ '\A\', Dots+ '\A\Sub\'], Dots, TRUE, TRUE, 'A path with ".."');

  checkList(['\\?\'+ FDir+ '\A\', '\\?\'+ FDir+ '\A\Sub\'], '\\?\'+ FDir, TRUE, TRUE, 'The \\?\ prefix stays when the caller gave it');
end;


procedure TTestListDirectoriesOf.FullPath_RelativeFolder;
VAR OldDir: string;
begin
  addFolder('Rel\A\Sub');
  OldDir:= GetCurrentDir;
  Assert.IsTrue(SetCurrentDir(FDir), 'Precondition: cannot enter '+ FDir);
  try
    checkList(['Rel\A\', 'Rel\A\Sub\'], 'Rel', TRUE,  TRUE, 'A relative folder gives relative paths');
    checkList(['A', 'Sub'],             'Rel', FALSE, TRUE, 'Names');
  finally
    SetCurrentDir(OldDir);   { TearDown cannot delete the current directory }
  end;
end;


procedure TTestListDirectoriesOf.FilesAreNotListed_EmptyList;
begin
  TFile.WriteAllText(FDir+ '\file.txt', 'x');
  TFile.WriteAllText(FDir+ '\file', 'x');
  checkList([], FDir, TRUE, TRUE, 'Only files');
end;


procedure TTestListDirectoriesOf.HiddenAndSystem_Listed;
begin
  addFolder('Secret\Sub');
  Assert.IsTrue(SetFileAttributes(PChar(FDir+ '\Secret'), FILE_ATTRIBUTE_HIDDEN OR FILE_ATTRIBUTE_SYSTEM), 'Precondition: hidden folder');
  checkList(['Secret', 'Sub'], FDir, FALSE, TRUE, 'Hidden and system');
end;


procedure TTestListDirectoriesOf.MissingFolder_Raises;
VAR
  Folder, Msg: string;
  Dirs: TStringList;
begin
  TFile.WriteAllText(FDir+ '\file.txt', 'x');
  for Folder in TArray<string>.Create('', FDir+ '\missing', FDir+ '\file.txt') do
    begin
      Msg:= '';
      Dirs:= NIL;
      try
        try
          Dirs:= ListDirectoriesOf(Folder, TRUE, TRUE);
        finally
          FreeAndNil(Dirs);
        end;
      except
        on E: Exception do Msg:= E.ClassName+ ': '+ E.Message;
      end;
      Assert.AreEqual('Exception: Folder does not exist! '+ #13#10+ Folder, Msg, 'Folder: "'+ Folder+ '"');
    end;
end;


{ Such a folder can be made only through the \\?\ form. Linux and a NAS make them too }
procedure TTestListDirectoriesOf.NameEndsInSpace_Listed;
VAR SpaceDir: string;
begin
  SpaceDir:= FDir+ '\Space ';
  try
    Assert.IsTrue(System.SysUtils.CreateDir('\\?\'+ SpaceDir), 'Precondition: cannot create the test folder');
    Assert.IsTrue(System.SysUtils.CreateDir('\\?\'+ SpaceDir+ '\Sub'), 'Precondition: cannot create its subfolder');
    checkList([SpaceDir+ '\', SpaceDir+ '\Sub\'], FDir, TRUE, TRUE, 'The space at the end stays');
  finally
    deleteTreeExtended('\\?\'+ SpaceDir, FDir);
  end;
end;


{ The folder of 300 characters is found in its parent, but it cannot be read in the plain form, so its own subfolder is missing }
procedure TTestListDirectoriesOf.Over260_ListedButNotEntered;
VAR Mid, Long: string;
begin
  Mid := FDir+ '\'+ StringOfChar('M', MidLen - Length(FDir) - 1);
  Long:= Mid+ '\'+ StringOfChar('L', Over260Len - MidLen - 1);
  try
    Assert.IsTrue(System.SysUtils.CreateDir('\\?\'+ Mid),  'Precondition: '+ Mid);
    Assert.IsTrue(System.SysUtils.CreateDir('\\?\'+ Long), 'Precondition: '+ Long);
    Assert.IsTrue(System.SysUtils.CreateDir('\\?\'+ Long+ '\Deep'), 'Precondition: Deep');
    checkList([Mid+ '\', Long+ '\'], FDir, TRUE, TRUE, 'Plain root');
    checkList(['\\?\'+ Mid+ '\', '\\?\'+ Long+ '\', '\\?\'+ Long+ '\Deep\'], '\\?\'+ FDir, TRUE, TRUE, 'With the prefix nothing is missing');
  finally
    deleteTreeExtended('\\?\'+ Mid, FDir);
  end;
end;


procedure TTestListDirectoriesOf.Junction_ListedAndFollowed;
VAR Link: string;
begin
  addFolder('Target\Sub');
  Link:= FDir+ '\Link';
  Assert.IsTrue(makeJunction(Link, FDir+ '\Target'), 'Precondition: mklink /J must create the junction');
  try
    checkList(['Link', 'Sub', 'Target', 'Sub'], FDir, FALSE, TRUE, 'The subfolders are listed through the link and through the folder');
  finally
    System.SysUtils.RemoveDir(Link);   { Removes the link, not its target }
  end;
  Assert.IsTrue(TDirectory.Exists(FDir+ '\Target\Sub'), 'The target must survive');
end;


{ Unlike ListFilesOf, which skips such a link: a file cannot come from it, but the link itself is there }
procedure TTestListDirectoriesOf.Junction_TargetGone_Listed;
VAR Link: string;
begin
  addFolder('Target');
  Link:= FDir+ '\Link';
  Assert.IsTrue(makeJunction(Link, FDir+ '\Target'), 'Precondition: mklink /J must create the junction');
  try
    Assert.IsTrue(System.SysUtils.RemoveDir(FDir+ '\Target'), 'Precondition: remove the target');
    checkList(['Link'], FDir, FALSE, TRUE, 'A link to nowhere');
  finally
    System.SysUtils.RemoveDir(Link);
  end;
end;


{$ENDIF}


initialization
  TDUnitX.RegisterTestFixture(TTestLightCoreIO);
  {$IFDEF MSWINDOWS}
  TDUnitX.RegisterTestFixture(TTestListDirectoriesOf);
  TDUnitX.RegisterTestFixture(TTestListFilesOf);
  {$ENDIF}

end.
