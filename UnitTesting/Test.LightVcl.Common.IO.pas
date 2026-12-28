unit Test.LightVcl.Common.IO;

{=============================================================================================================
   Unit tests for LightVcl.Common.IO
   Tests file/folder operations, and file dialogs
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.IOUtils,
  Winapi.Windows,
  Winapi.ShellAPI;

type
  [TestFixture]
  TTestVclCommonIO = class
  private
    FTestFolder: string;
    FTestFile: string;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { File Age Tests }
    [Test]
    procedure TestFileAge_ExistingFile;

    [Test]
    procedure TestFileAge_NonExistentFile;

    { Validation Helper Tests }
    [Test]
    procedure TestValidateForFileOperation_ControlPanel;

    [Test]
    procedure TestValidateForFileOperation_RecycleBin;

    { Parameter Validation Tests }
    [Test]
    procedure TestMoveFolderMsg_EmptyFrom_ShouldRaise;

    [Test]
    procedure TestMoveFolderMsg_EmptyTo_ShouldRaise;

    [Test]
    procedure TestRecycleItem_EmptyItemName_ShouldRaise;
  end;

  { MoveFolderMsg with SilentOverwrite deletes the source after the copy. The copy must never lie inside the source.
    MoveFolderMsg without SilentOverwrite asks before it deletes the destination. The answer is always No here, so the part after a Yes, ReplaceFolder, is called directly.
    Every folder lies inside FRoot, a folder of this run under C:\test delete\ (Test.RunFolder), and so do the link and the target of each junction.
    Tests_LightVcl.Common.dpr sets TAppDataCore.Unattended, so no message box opens. }
  [TestFixture]
  TTestMoveFolderMsg = class
  private
    FRoot: string;
    FSource: string;     { FRoot\Photos, holds one.txt and Sub\two.txt }
    FDest: string;       { FRoot\Backup, not created by Setup }
    function  moveSilent(CONST ToFolder: string): string;
    function  replace(CONST FromFolder, ToFolder: string): string;
    procedure assertDestinationKept;
    procedure removeJunction(CONST Path: string);
    procedure newFile(CONST FileName: string);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestIntoParent_SubfolderWithSameName_KeepsSource;
    [Test]
    procedure TestIntoOwnSubfolder_KeepsSource;
    [Test]
    procedure TestCopyFails_KeepsSource;
    [Test]
    procedure TestExistingDestination_MovesEverything;

    { SilentOverwrite = FALSE }
    [Test]
    procedure TestAsk_MissingSource_Raises;
    [Test]
    procedure TestNoDestination_TrailingBackslash_MovesSubfolder;
    [Test]
    procedure TestNoDestination_InsideSource_KeepsSource;
    [Test]
    procedure TestNoDestination_MissingSource_Raises;

    { ReplaceFolder }
    [Test]
    procedure TestReplace_SourceInsideDestination_KeepsBoth;
    [Test]
    procedure TestReplace_MissingSource_KeepsDestination;
    [Test]
    procedure TestReplace_SourceFileHeldOpen_KeepsBoth;
    [Test]
    procedure TestReplace_SourceIsJunctionToDestination_KeepsDestination;
    [Test]
    procedure TestReplace_SourceIsJunctionToShortName_KeepsDestination;
    [Test]
    procedure TestReplace_SourceIsJunctionToParent_KeepsDestination;
    [Test]
    procedure TestReplace_ReplacesDestination;
    [Test]
    procedure TestReplace_LongDestination;

    { FileOperation, FO_DELETE. The refused folder is a junction made by the test, never a protected folder of Windows }
    [Test]
    procedure TestFileOperation_Delete_Junction_Refused;
    [Test]
    procedure TestFileOperation_Delete_WildcardInJunction_Refused;
    [Test]
    procedure TestFileOperation_Delete_OrdinaryFolder;
    [Test]
    procedure TestDialogStartFolder;
  end;

implementation

uses
  System.Classes,
  LightVcl.Common.IO,
  LightVcl.Common.ExecuteProc,
  LightCore.AppData,
  LightCore.IO,
  Test.RunFolder;

CONST
  RunPrefix = 'TestVclCommonIO';

{ FTestFolder is <temp>\TestVclCommonIO_<GUID>\ (Test.RunFolder), deleted with its file in TearDown }
procedure TTestVclCommonIO.Setup;
begin
  FTestFolder := NewRunFolder(RunPrefix);
  FTestFile := TPath.Combine(FTestFolder, 'TestFile.txt');
  TFile.WriteAllText(FTestFile, 'Test content');
end;

procedure TTestVclCommonIO.TearDown;
begin
  DeleteRunFolder(FTestFolder, RunPrefix);
  FTestFolder:= '';
end;

{ File Age Tests }

procedure TTestVclCommonIO.TestFileAge_ExistingFile;
var
  Age: TDateTime;
begin
  Age := FileAge(FTestFile);
  Assert.IsTrue(Age > 0, 'File age should be positive for existing file');
  Assert.IsTrue(Age <= Now, 'File age should not be in the future');
end;

procedure TTestVclCommonIO.TestFileAge_NonExistentFile;
var
  Age: TDateTime;
begin
  Age := FileAge(FTestFolder + 'NonExistent.txt');
  Assert.AreEqual(Double(-1), Double(Age), 0.0001, 'Non-existent file should return -1');
end;

{ Validation Helper Tests }

procedure TTestVclCommonIO.TestValidateForFileOperation_ControlPanel;
begin
  { FileOperation should fail for 'Control Panel' path }
  Assert.IsFalse(FileOperation('Control Panel', '', FO_DELETE, 0),
    'FileOperation should fail for Control Panel');
end;

procedure TTestVclCommonIO.TestValidateForFileOperation_RecycleBin;
begin
  { FileOperation should fail for 'Recycle Bin' path }
  Assert.IsFalse(FileOperation('Recycle Bin', '', FO_DELETE, 0),
    'FileOperation should fail for Recycle Bin');
end;


{ Parameter Validation Tests }

procedure TTestVclCommonIO.TestMoveFolderMsg_EmptyFrom_ShouldRaise;
begin
  Assert.WillRaise(
    procedure
    begin
      MoveFolderMsg('', 'C:\Temp', True);
    end,
    Exception);
end;


procedure TTestVclCommonIO.TestMoveFolderMsg_EmptyTo_ShouldRaise;
begin
  Assert.WillRaise(
    procedure
    begin
      MoveFolderMsg('C:\Temp', '', True);
    end,
    Exception);
end;


procedure TTestVclCommonIO.TestRecycleItem_EmptyItemName_ShouldRaise;
begin
  Assert.WillRaise(
    procedure
    begin
      RecycleItem('');
    end,
    Exception);
end;


{ TTestMoveFolderMsg }

CONST
  MovePrefix = 'MoveFolderMsg';


procedure TTestMoveFolderMsg.Setup;
begin
  Assert.IsTrue(TAppDataCore.Unattended, 'Precondition: no message box may open');
  FRoot  := NewDeleteTestFolder(MovePrefix);
  FSource:= FRoot + 'Photos';
  FDest  := FRoot + 'Backup';
  newFile(FSource + '\one.txt');
  newFile(FSource + '\Sub\two.txt');
end;


procedure TTestMoveFolderMsg.TearDown;
begin
  DeleteDeleteTestFolder(FRoot, MovePrefix);
  FRoot:= '';
end;


{ The text of the file is its own path, so a wrong copy shows }
procedure TTestMoveFolderMsg.newFile(CONST FileName: string);
begin
  Assert.IsTrue(IsInsideFolder(FileName, FRoot), 'A test writes only inside its own folder: ' + FileName);
  Assert.IsTrue(System.SysUtils.ForceDirectories(ExtractFileDir(FileName)), 'Precondition: cannot create the folder of ' + FileName);
  TFile.WriteAllText(FileName, FileName);
end;


{ Moves FSource without a question. Returns the text of the exception, or an empty string }
function TTestMoveFolderMsg.moveSilent(CONST ToFolder: string): string;
begin
  Assert.IsTrue(IsInsideFolder(FSource, FRoot), 'The source must lie inside the folder of the run');
  Assert.IsTrue(SameText(IncludeTrailingPathDelimiter(ToFolder), FRoot) OR IsInsideFolder(ToFolder, FRoot), 'The destination must lie inside the folder of the run');
  Assert.IsTrue(DirectoryExists(ToFolder), 'Precondition: only an existing destination takes the branch that copies and deletes');
  Result:= '';
  try
    MoveFolderMsg(FSource, ToFolder, TRUE);
  except
    on E: Exception do Result:= E.Message;
  end;
end;


{ Photos moved into its own parent: the copy of Photos\Photos is Photos, the source itself, which is deleted after the copy }
procedure TTestMoveFolderMsg.TestIntoParent_SubfolderWithSameName_KeepsSource;
VAR Nested, Error: string;
begin
  Nested:= FSource + '\Photos\nested.txt';
  newFile(Nested);
  Error:= moveSilent(ExcludeTrailingPathDelimiter(FRoot));
  Assert.IsTrue(FileExists(Nested), 'The file must survive: ' + Nested);
  Assert.IsTrue(FileExists(FSource + '\one.txt'), 'The source must stay whole');
  Assert.IsFalse(FileExists(FRoot + 'one.txt'), 'The move must be refused before anything is copied');
  Assert.AreEqual('', Error, 'A refused move is reported with a message box, not with an exception');
end;


procedure TTestMoveFolderMsg.TestIntoOwnSubfolder_KeepsSource;
VAR Error: string;
begin
  Error:= moveSilent(FSource + '\Sub');
  Assert.IsTrue(FileExists(FSource + '\one.txt'),     'The source must stay: one.txt');
  Assert.IsTrue(FileExists(FSource + '\Sub\two.txt'), 'The source must stay: two.txt');
  Assert.IsFalse(FileExists(FSource + '\Sub\one.txt'), 'The move must be refused before anything is copied');
  Assert.AreEqual('', Error, 'A refused move is reported with a message box, not with an exception');
end;


{ Another program holds one file open, so it cannot be copied }
procedure TTestMoveFolderMsg.TestCopyFails_KeepsSource;
VAR
  Lock: TFileStream;
  Error: string;
begin
  System.SysUtils.ForceDirectories(FRoot + 'Backup');
  Lock:= TFileStream.Create(FSource + '\one.txt', fmOpenRead OR fmShareExclusive);
  try
    Error:= moveSilent(FRoot + 'Backup');
  finally
    FreeAndNil(Lock);
  end;
  Assert.IsTrue(FileExists(FSource + '\one.txt'),     'A file that was not copied must stay');
  Assert.IsTrue(FileExists(FSource + '\Sub\two.txt'), 'The source is kept whole');
  Assert.IsTrue(FileExists(FRoot + 'Backup\Sub\two.txt'), 'The file that nobody holds open is copied');
  Assert.AreEqual('', Error, 'A failed copy is reported with a message box, not with an exception');
end;


procedure TTestMoveFolderMsg.TestExistingDestination_MovesEverything;
VAR Dest: string;
begin
  Dest:= FRoot + 'Backup';
  newFile(Dest + '\old.txt');
  Assert.AreEqual('', moveSilent(Dest), 'Nothing refuses this move');
  Assert.AreEqual(FSource + '\one.txt',     TFile.ReadAllText(Dest + '\one.txt'));
  Assert.AreEqual(FSource + '\Sub\two.txt', TFile.ReadAllText(Dest + '\Sub\two.txt'));
  Assert.IsTrue(FileExists(Dest + '\old.txt'), 'A file that was in the destination stays');
  Assert.IsFalse(FileExists(FSource + '\one.txt'), 'The source is gone');
end;


{ MoveFolderMsg, SilentOverwrite = FALSE }

{ The check stands before the question, so it is reached with nobody at the keyboard }
procedure TTestMoveFolderMsg.TestAsk_MissingSource_Raises;
VAR Error: string;
begin
  newFile(FDest + '\old.txt');
  Error:= '';
  try
    MoveFolderMsg(FRoot + 'Missing', FDest, FALSE);
  except
    on E: Exception do Error:= E.Message;
  end;
  Assert.Contains(Error, 'does not exist', 'A missing source is reported before the user is asked');
  assertDestinationKept;
end;


{ TDirectory.Move alone leaves Sub\two.txt behind when the source ends in a backslash }
procedure TTestMoveFolderMsg.TestNoDestination_TrailingBackslash_MovesSubfolder;
begin
  Assert.IsFalse(DirectoryExists(FDest), 'Precondition: the destination does not exist');
  MoveFolderMsg(FSource + '\', FDest, FALSE);
  Assert.AreEqual(FSource + '\one.txt',     TFile.ReadAllText(FDest + '\one.txt'));
  Assert.IsTrue(FileExists(FDest + '\Sub\two.txt'), 'The file of the subfolder must arrive');
  Assert.AreEqual(FSource + '\Sub\two.txt', TFile.ReadAllText(FDest + '\Sub\two.txt'));
  Assert.IsFalse(DirectoryExists(FSource), 'The source is gone');
end;


{ 'New' comes after 'aaa.txt' in the folder list, so TDirectory.Move alone moves aaa.txt into New before it enters New }
procedure TTestMoveFolderMsg.TestNoDestination_InsideSource_KeepsSource;
begin
  newFile(FSource + '\aaa.txt');
  MoveFolderMsg(FSource, FSource + '\New', FALSE);
  Assert.IsTrue(FileExists(FSource + '\aaa.txt'),     'The source must stay whole: aaa.txt');
  Assert.IsTrue(FileExists(FSource + '\one.txt'),     'The source must stay whole: one.txt');
  Assert.IsTrue(FileExists(FSource + '\Sub\two.txt'), 'The source must stay whole: two.txt');
  Assert.IsFalse(DirectoryExists(FSource + '\New'),   'The move must be refused before anything is created');
end;


{ The name of the destination lies inside the name of the source, but the real fault is the missing source }
procedure TTestMoveFolderMsg.TestNoDestination_MissingSource_Raises;
VAR Error: string;
begin
  Error:= '';
  try
    MoveFolderMsg(FRoot + 'Missing', FRoot + 'Missing\New', FALSE);
  except
    on E: Exception do Error:= E.Message;
  end;
  Assert.IsTrue(Error <> '', 'A missing source raises');
  Assert.IsFalse(DirectoryExists(FRoot + 'Missing'), 'Nothing is created');
end;


{ ReplaceFolder }

{ Calls ReplaceFolder. Returns the text of the exception, or an empty string }
function TTestMoveFolderMsg.replace(CONST FromFolder, ToFolder: string): string;
begin
  Assert.IsTrue(IsInsideFolder(FromFolder, FRoot), 'The source must lie inside the folder of the run');
  Assert.IsTrue(IsInsideFolder(ToFolder, FRoot),   'The destination must lie inside the folder of the run');
  Result:= '';
  try
    ReplaceFolder(FromFolder, ToFolder);
  except
    on E: Exception do Result:= E.Message;
  end;
end;


{ FDest has its file, and no renamed copy of FDest was left beside it }
procedure TTestMoveFolderMsg.assertDestinationKept;
begin
  Assert.IsTrue(FileExists(FDest + '\old.txt'), 'The destination must keep its file');
  Assert.AreEqual(0, Integer(Length(TDirectory.GetDirectories(FRoot, 'Backup - old *'))), 'The destination must have its own name again');
end;


{ Removes the junction itself, never a file: RemoveDirectory fails on a normal folder that holds something.
  The delete in the TearDown raises on a junction whose target is gone, and walks in a circle through a junction to its own parent.
  After a ReplaceFolder that did not refuse, the junction has the name of the destination. }
procedure TTestMoveFolderMsg.removeJunction(CONST Path: string);
begin
  Assert.IsTrue(IsInsideFolder(Path, FRoot), 'The junction must lie inside the folder of the run');
  System.SysUtils.RemoveDir(Path);
end;


procedure TTestMoveFolderMsg.TestReplace_SourceInsideDestination_KeepsBoth;
VAR Error: string;
begin
  Error:= replace(FSource + '\Sub', FSource);
  Assert.IsTrue(FileExists(FSource + '\one.txt'),     'The destination must stay: one.txt');
  Assert.IsTrue(FileExists(FSource + '\Sub\two.txt'), 'The source must stay: two.txt');
  Assert.IsTrue(Error <> '', 'The refusal is reported');
end;


procedure TTestMoveFolderMsg.TestReplace_MissingSource_KeepsDestination;
VAR Error: string;
begin
  newFile(FDest + '\old.txt');
  Error:= replace(FRoot + 'Missing', FDest);
  assertDestinationKept;
  Assert.IsTrue(Error <> '', 'The refusal is reported');
end;


{ Windows does not rename a folder while a file in it is open, so this move fails after the destination got its other name }
procedure TTestMoveFolderMsg.TestReplace_SourceFileHeldOpen_KeepsBoth;
VAR
  Lock: TFileStream;
  Error: string;
begin
  newFile(FDest + '\old.txt');
  Lock:= TFileStream.Create(FSource + '\one.txt', fmOpenRead OR fmShareExclusive);
  try
    Error:= replace(FSource, FDest);
  finally
    FreeAndNil(Lock);
  end;
  assertDestinationKept;
  Assert.IsTrue(FileExists(FSource + '\one.txt'),     'The source must stay whole: one.txt');
  Assert.IsTrue(FileExists(FSource + '\Sub\two.txt'), 'The source must stay whole: two.txt');
  Assert.IsTrue(Error <> '', 'The failure is reported');
end;


{ The names of the two folders have nothing in common, but they are one folder }
procedure TTestMoveFolderMsg.TestReplace_SourceIsJunctionToDestination_KeepsDestination;
VAR Link, Error: string;
begin
  newFile(FDest + '\old.txt');
  Link:= FRoot + 'Link';
  Assert.AreEqual(Cardinal(0), ExecuteAndWait('cmd.exe', '/c mklink /J "' + Link + '" "' + FDest + '"', TRUE, 10000), 'Precondition: mklink /J must create the junction ' + Link);
  Assert.IsTrue(FileExists(Link + '\old.txt'), 'Precondition: the junction leads to the destination');

  TRY
    Error:= replace(Link, FDest);
    assertDestinationKept;
    Assert.IsTrue(FileExists(Link + '\old.txt'), 'The junction must still lead to the destination');
    Assert.IsTrue(Error <> '', 'The refusal is reported');
  FINALLY
    removeJunction(Link);
    removeJunction(FDest);
  END;
end;


{ The junction holds the 8.3 short name of the destination. The renamed folder keeps that short name, so the junction still leads to the files after the destination got its other name }
procedure TTestMoveFolderMsg.TestReplace_SourceIsJunctionToShortName_KeepsDestination;
VAR
  Link, Dest, ShortName, Error: string;
begin
  Dest:= FRoot + 'Long backup folder';
  newFile(Dest + '\old.txt');
  ShortName:= ExtractFileName(ExtractShortPathName(Dest));
  if (ShortName = '') OR SameText(ShortName, 'Long backup folder') then
    begin
      Assert.Pass('Skipped: this drive makes no 8.3 short names');
      EXIT;
    end;

  Link:= FRoot + 'Link';
  Assert.AreEqual(Cardinal(0), ExecuteAndWait('cmd.exe', '/c mklink /J "' + Link + '" "' + FRoot + ShortName + '"', TRUE, 10000), 'Precondition: mklink /J must create the junction ' + Link);
  Assert.IsTrue(FileExists(Link + '\old.txt'), 'Precondition: the junction leads to the destination');

  TRY
    Error:= replace(Link, Dest);
    Assert.IsTrue(FileExists(Dest + '\old.txt'), 'The destination must keep its file');
    Assert.IsTrue(FileExists(Link + '\old.txt'), 'The junction must still lead to the destination');
    Assert.IsTrue(Error <> '', 'The refusal is reported');
  FINALLY
    removeJunction(Link);
    removeJunction(Dest);
  END;
end;


{ The destination lies inside the source, but only the target of the junction shows it }
procedure TTestMoveFolderMsg.TestReplace_SourceIsJunctionToParent_KeepsDestination;
VAR Link, Dest, Error: string;
begin
  Dest:= FSource + '\Sub';
  Link:= FRoot + 'Link';
  Assert.AreEqual(Cardinal(0), ExecuteAndWait('cmd.exe', '/c mklink /J "' + Link + '" "' + FSource + '"', TRUE, 10000), 'Precondition: mklink /J must create the junction ' + Link);
  Assert.IsTrue(FileExists(Link + '\Sub\two.txt'), 'Precondition: the destination is seen through the junction');

  TRY
    Error:= replace(Link, Dest);
    Assert.IsTrue(FileExists(FSource + '\one.txt'), 'The source must stay whole: one.txt');
    Assert.IsTrue(FileExists(Dest + '\two.txt'),    'The source must stay whole: two.txt');
    Assert.IsTrue(Error <> '', 'The refusal is reported');
  FINALLY
    removeJunction(Link);
    removeJunction(Dest);
  END;
end;


{ FileOperation }

CONST
  SilentFlags = FOF_NO_UI;      { No dialog, and no Recycle Bin }


procedure TTestMoveFolderMsg.TestFileOperation_Delete_Junction_Refused;
VAR
  Link: string;
  Deleted: Boolean;
begin
  Link:= FRoot + 'Link';
  Assert.AreEqual(Cardinal(0), ExecuteAndWait('cmd.exe', '/c mklink /J "' + Link + '" "' + FSource + '"', TRUE, 10000), 'Precondition: mklink /J must create the junction ' + Link);
  TRY
    Assert.IsTrue(IsInsideFolder(Link, FRoot), 'The path must lie inside the folder of the run');
    Deleted:= FileOperation(Link, '', FO_DELETE, SilentFlags);
    Assert.IsFalse(Deleted, 'The delete is refused');
    Assert.IsTrue(FileExists(Link + '\one.txt'),    'The junction must stay');
    Assert.IsTrue(FileExists(FSource + '\one.txt'), 'The files behind the junction must stay');
  FINALLY
    removeJunction(Link);
  END;
end;


procedure TTestMoveFolderMsg.TestFileOperation_Delete_WildcardInJunction_Refused;
VAR
  Link: string;
  Deleted: Boolean;
begin
  Link:= FRoot + 'Link';
  Assert.AreEqual(Cardinal(0), ExecuteAndWait('cmd.exe', '/c mklink /J "' + Link + '" "' + FSource + '"', TRUE, 10000), 'Precondition: mklink /J must create the junction ' + Link);
  TRY
    Assert.IsTrue(IsInsideFolder(Link, FRoot), 'The path must lie inside the folder of the run');
    Deleted:= FileOperation(Link + '\*.txt', '', FO_DELETE, SilentFlags);
    Assert.IsFalse(Deleted, 'The delete is refused');
    Assert.IsTrue(FileExists(FSource + '\one.txt'), 'The files behind the junction must stay');
  FINALLY
    removeJunction(Link);
  END;
end;


procedure TTestMoveFolderMsg.TestFileOperation_Delete_OrdinaryFolder;
begin
  Assert.IsTrue(IsInsideFolder(FSource, FRoot), 'The path must lie inside the folder of the run');
  Assert.IsTrue(FileOperation(FSource + '\', '', FO_DELETE, SilentFlags), 'Nothing refuses this delete');
  Assert.IsFalse(DirectoryExists(FSource), 'The folder is deleted');
  Assert.IsTrue(DirectoryExists(FRoot), 'The parent stays');
end;


procedure TTestMoveFolderMsg.TestReplace_ReplacesDestination;
begin
  newFile(FDest + '\old.txt');
  Assert.AreEqual('', replace(FSource + '\', FDest + '\'), 'Nothing refuses this move');
  Assert.AreEqual(FSource + '\one.txt',     TFile.ReadAllText(FDest + '\one.txt'));
  Assert.AreEqual(FSource + '\Sub\two.txt', TFile.ReadAllText(FDest + '\Sub\two.txt'));
  Assert.IsFalse(FileExists(FDest + '\old.txt'), 'The old content of the destination is deleted');
  Assert.IsFalse(DirectoryExists(FSource), 'The source is gone');
  Assert.AreEqual(1, Integer(Length(TDirectory.GetDirectories(FRoot))), 'Only the destination is left in the folder of the run');
end;


{ The path of the destination has 252 characters. Its other name passes MAX_PATH (260) }
procedure TTestMoveFolderMsg.TestReplace_LongDestination;
VAR Dest, Source: string;
begin
  Source:= FRoot + 'Short';
  newFile(Source + '\n');
  Dest:= FRoot + StringOfChar('d', 252 - Length(FRoot));
  Assert.IsTrue(CreateDir('\\?\' + Dest), 'Precondition: cannot create the destination');
  TFile.WriteAllText(Dest + '\o', 'old');

  Assert.AreEqual('', replace(Source, Dest), 'Nothing refuses this move');
  Assert.AreEqual(Source + '\n', TFile.ReadAllText(Dest + '\n'));
  Assert.IsFalse(FileExists(Dest + '\o'), 'The old content of the destination is deleted');
  Assert.IsFalse(DirectoryExists(Source), 'The source is gone');
  Assert.AreEqual(0, Integer(Length(TDirectory.GetDirectories(FRoot, 'd* - old *'))), 'The renamed old folder is deleted');
end;


procedure TTestMoveFolderMsg.TestDialogStartFolder;
begin
  Assert.AreEqual('', DialogStartFolder(''));
  Assert.AreEqual('C:\Windows\', DialogStartFolder('C:\Windows\'));
  Assert.AreEqual('C:\Windows\', DialogStartFolder('C:\Windows\file.txt'));
end;


initialization
  TDUnitX.RegisterTestFixture(TTestVclCommonIO);
  TDUnitX.RegisterTestFixture(TTestMoveFolderMsg);

end.
