UNIT Test.LightCore.Win.FolderId;

{=============================================================================================================
   Unit tests for LightCore.Win.FolderId.pas
   Each test works in a new folder of its own (Test.RunFolder), which must lie on an NTFS volume.
=============================================================================================================}

INTERFACE
{$IFDEF MSWINDOWS}

USES
  Winapi.Windows, System.SysUtils, System.IOUtils,
  DUnitX.TestFramework, Test.RunFolder,
  LightCore.Win.FolderId, LightCore.Win.RunProgram;

TYPE
  [TestFixture]
  TTestFolderId = class
  private
    FRoot: string;            { Ends with a backslash }
    function idOf(CONST Folder: string): TFolderId;
  public
    [Setup]    procedure Setup;
    [TearDown] procedure TearDown;

    [Test] procedure TestRead_StaysAfterRenameAndMove;
    [Test] procedure TestRead_ACopyHasAnotherId;
    [Test] procedure TestRead_NoFolder;
    [Test] procedure TestRead_ALinkGivesItsTarget;
    [Test] procedure TestRead_NetworkPath;
    [Test] procedure TestSame_EachFieldCounts;
    [Test] procedure TestSame_NotKnown_IsNeverTheSame;
    [Test] procedure TestFind_AfterRenameAndMove;
    [Test] procedure TestFind_Deleted;
    [Test] procedure TestFind_Deleted_ButStillOpen;
    [Test] procedure TestFind_IdGivenToANewFolder;
    [Test] procedure TestFind_InTheRecycleBin;
    [Test] procedure TestFind_NothingToSearch;
    [Test] procedure TestLeaksNoHandle;
  end;

{$ENDIF}


IMPLEMENTATION
{$IFDEF MSWINDOWS}

CONST
  RunPrefix = 'FolderId';


procedure TTestFolderId.Setup;
begin
  FRoot:= IncludeTrailingPathDelimiter(NewDeleteTestFolder(RunPrefix));
  Assert.IsTrue(ForceDirectories(FRoot + 'Clock'));
  Assert.IsTrue(ForceDirectories(FRoot + 'Other\Deep'));
end;


procedure TTestFolderId.TearDown;
begin
  DeleteDeleteTestFolder(FRoot, RunPrefix);
end;


function TTestFolderId.idOf(CONST Folder: string): TFolderId;
begin
  Assert.IsTrue(ReadFolderId(FRoot + Folder, Result), 'no ID: ' + FRoot + Folder);
  Assert.IsTrue(Result.IsKnown, 'IsKnown');
end;


procedure TTestFolderId.TestRead_StaysAfterRenameAndMove;
VAR Before: TFolderId;
begin
  Before:= idOf('Clock');
  Assert.IsTrue(RenameFile(FRoot + 'Clock', FRoot + 'Other\Deep\Watch'));
  Assert.IsTrue(Before.Same(idOf('Other\Deep\Watch')));
end;


procedure TTestFolderId.TestRead_ACopyHasAnotherId;
VAR Before: TFolderId;
begin
  Before:= idOf('Clock');
  TDirectory.Copy(FRoot + 'Clock', FRoot + 'Clock 2');
  Assert.IsFalse(Before.Same(idOf('Clock 2')));
end;


procedure TTestFolderId.TestRead_NoFolder;
VAR Id: TFolderId;
begin
  Id:= idOf('Clock');
  Assert.IsFalse(ReadFolderId(FRoot + 'none', Id), 'nothing there');
  Assert.IsFalse(Id.IsKnown, 'the old ID is cleared');
  TFile.WriteAllText(FRoot + 'file.txt', 'x');
  Assert.IsFalse(ReadFolderId(FRoot + 'file.txt', Id), 'a file');
  Assert.IsFalse(Id.IsKnown, 'a file gives no ID');
end;


{ The link and its target both lie in the folder of this test }
procedure TTestFolderId.TestRead_ALinkGivesItsTarget;
VAR
  Link: string;
  Run: TRunResult;
begin
  Link:= FRoot + 'Link';
  Run:= RunAndCapture(System.SysUtils.GetEnvironmentVariable('ComSpec'), '/d /c mklink /J "' + Link + '" "' + FRoot + 'Clock"', '', 20000);
  TRY
    Assert.IsTrue(DirectoryExists(Link), 'Fixture: no link. ' + Run.Output + Run.Error);
    Assert.IsTrue(idOf('Clock').Same(idOf('Link')));
  FINALLY
    RemoveDir(Link);                        { Removes the link only, before TearDown walks through the folder }
  END;
end;


{ The same folder, through the share that Windows makes for each drive. Only an administrator can open it. }
procedure TTestFolderId.TestRead_NetworkPath;
VAR
  Share: string;
  Id: TFolderId;
begin
  Share:= '\\localhost\' + FRoot[1] + '$' + Copy(FRoot, 3, MaxInt) + 'Clock';
  if NOT DirectoryExists(Share)
  then Assert.Pass('Skipped: this user cannot open ' + Share)
  else
   begin
    Id:= idOf('Clock');
    Assert.IsFalse(ReadFolderId(Share, Id));
    Assert.IsFalse(Id.IsKnown, 'no ID');
   end;
end;


procedure TTestFolderId.TestSame_EachFieldCounts;
VAR A, B: TFolderId;
begin
  A.Volume:= 1;  A.Index:= 2;  A.Created:= 3;
  B:= A;
  Assert.IsTrue(A.Same(B), 'equal');
  B.Volume:= 9;
  Assert.IsFalse(A.Same(B), 'Volume');
  B:= A;
  B.Index:= 9;
  Assert.IsFalse(A.Same(B), 'Index');
  B:= A;
  B.Created:= 9;
  Assert.IsFalse(A.Same(B), 'Created');
end;


procedure TTestFolderId.TestSame_NotKnown_IsNeverTheSame;
VAR A, B: TFolderId;
begin
  A:= Default(TFolderId);
  B:= Default(TFolderId);
  Assert.IsFalse(A.IsKnown);
  Assert.IsFalse(A.Same(B));
end;


procedure TTestFolderId.TestFind_AfterRenameAndMove;
VAR Id: TFolderId;
begin
  Id:= idOf('Clock');
  Assert.AreEqual(FRoot + 'Clock', FindFolderById(Id, FRoot + 'Clock'), 'not moved');
  Assert.IsTrue(RenameFile(FRoot + 'Clock', FRoot + 'Other\Deep\Watch'));
  Assert.AreEqual(FRoot + 'Other\Deep\Watch', FindFolderById(Id, FRoot + 'Clock'), 'moved');
end;


procedure TTestFolderId.TestFind_Deleted;
VAR Id: TFolderId;
begin
  Id:= idOf('Clock');
  Assert.IsTrue(RemoveDir(FRoot + 'Clock'));
  Assert.AreEqual('', FindFolderById(Id, FRoot + 'Clock'));
end;


{ While a program holds the deleted folder open, NTFS keeps it as "<drive>:\$Extend\$Deleted\<ID>", and its ID can still be opened }
procedure TTestFolderId.TestFind_Deleted_ButStillOpen;
VAR
  Id: TFolderId;
  Holder: THandle;
begin
  Id:= idOf('Clock');
  Holder:= CreateFile(PChar(FRoot + 'Clock'), 0, FILE_SHARE_READ OR FILE_SHARE_WRITE OR FILE_SHARE_DELETE, NIL, OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, 0);
  Assert.IsTrue(Holder <> INVALID_HANDLE_VALUE, 'Fixture: cannot open the folder');
  TRY
    Assert.IsTrue(RemoveDir(FRoot + 'Clock'), 'Fixture: cannot delete the folder');
    Assert.IsFalse(DirectoryExists(FRoot + 'Clock'), 'Fixture: the folder is still there');
    Assert.AreEqual('', FindFolderById(Id, FRoot + 'Clock'));
  FINALLY
    CloseHandle(Holder);
  END;
end;


{ NTFS can give the ID of a deleted folder to a new one.Only the creation time is another one then. }
procedure TTestFolderId.TestFind_IdGivenToANewFolder;
VAR Id: TFolderId;
begin
  Id:= idOf('Clock');
  Dec(Id.Created);
  Assert.AreEqual('', FindFolderById(Id, FRoot + 'Clock'));
end;


procedure TTestFolderId.TestFind_InTheRecycleBin;
VAR Id: TFolderId;
begin
  Id:= idOf('Clock');
  Assert.IsTrue(ForceDirectories(FRoot + '$RECYCLE.BIN'));
  Assert.IsTrue(RenameFile(FRoot + 'Clock', FRoot + '$RECYCLE.BIN\$R1'));
  Assert.AreEqual('', FindFolderById(Id, FRoot + 'Clock'));
end;


procedure TTestFolderId.TestFind_NothingToSearch;
VAR Id: TFolderId;
begin
  Id:= idOf('Clock');
  Assert.AreEqual('', FindFolderById(Default(TFolderId), FRoot + 'Clock'), 'no ID');
  Assert.AreEqual('', FindFolderById(Id, ''), 'no old path');
  Assert.AreEqual('', FindFolderById(Id, '\\server\share\Clock'), 'a network path');
end;


procedure TTestFolderId.TestLeaksNoHandle;
CONST ROUNDS = 20;
VAR
  Id: TFolderId;
  Before, After: DWORD;
  i: Integer;
begin
  Id:= idOf('Clock');                       { The first call may open something that stays open }
  FindFolderById(Id, FRoot + 'Clock');
  Assert.IsTrue(GetProcessHandleCount(GetCurrentProcess, Before));
  for i:= 1 to ROUNDS do
   begin
    idOf('Clock');
    FindFolderById(Id, FRoot + 'Clock');
   end;
  Assert.IsTrue(GetProcessHandleCount(GetCurrentProcess, After));
  Assert.IsTrue(Integer(After) - Integer(Before) < ROUNDS div 2, IntToStr(Integer(After) - Integer(Before)) + ' handles more after ' + IntToStr(ROUNDS) + ' rounds');
end;


INITIALIZATION
  TDUnitX.RegisterTestFixture(TTestFolderId);
{$ENDIF}

end.
