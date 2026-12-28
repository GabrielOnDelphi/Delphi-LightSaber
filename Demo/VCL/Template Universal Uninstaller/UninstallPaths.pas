UNIT UninstallPaths;
{--------------------------------------------------------------------------------------------------
  2026.12.27
  What the uninstaller may delete.
  No form and no dialog here, so UnitTesting\Tests_PathCheck.dproj can test every rule.

  The program folder goes only when its own name starts with FolderNameStart (HasProductName). With another name it stays, and the rest of the uninstall is done.

  RecycleItem (LightCore.IO.pas) refuses every folder directly under a drive root (C:\Light Template\), so such a folder has its own check (rootFolderRefusal),
  and RecycleInstallation sends its content to the Recycle Bin, item by item, and then removes the empty folder.
--------------------------------------------------------------------------------------------------}

INTERFACE

CONST
  { Set these four when you copy this template for a product }
  UninstalledDisplayName = 'Light Template Full';      { The name of the product as the user reads it }
  ProductExe             = 'VCL_TemplateFull.exe';     { The program, in the installation folder }
  FolderNameStart        = 'Light';                    { The uninstaller deletes only a program folder whose name starts with this: HasProductName }
  RunValueName           = 'VCL_TemplateFull';         { The start-up entry. TAppData.RunFileAtStartUp names it after the exe, without extension }

  UninstallerExe         = 'Uninstall.exe';            { In <install folder>\System\. TAppData.RegisterUninstaller expects this name and this folder (LightVcl.Visual.AppData.pas) }
  RunKey                 = 'Software\Microsoft\Windows\CurrentVersion\Run';

function FolderRefusal            (CONST Folder: string): string;
function InstallFolderProblem     (CONST Folder: string): string;
function HasProductName           (CONST Folder: string): Boolean;
function IsOurStartUpCommand      (CONST Command, InstallFolder: string): Boolean;
function SettingsBelongHere       (CONST Registered, InstallFolder: string): Boolean;
function ConfirmationText         (CONST InstallFolder, SettingsFolder: string): string;
function RecycleInstallation      (CONST Folder: string): Boolean;
function RecycleContent           (CONST Folder: string): Boolean;


IMPLEMENTATION

USES
  Winapi.Windows, System.SysUtils, System.Classes, System.StrUtils,
  LightCore, LightCore.IO, LightVcl.Common.IO, LightCore.Win.IO;


{ Why a folder directly under a drive root must stay, or ''. FolderDeleteRefusal refuses every such folder, so this check stands in for it.
  Full is an expanded path without a trailing backslash. The caller has compared it with the special folders of this Windows already }
function rootFolderRefusal(CONST Full: string): string;
CONST
   { Also on a drive that holds another, not running Windows, whose folders GetSpecialFolders does not know }
   WindowsNames: array[0..11] of string = ('Windows', 'Windows.old', 'Users', 'Documents and Settings', 'Program Files', 'Program Files (x86)', 'ProgramData', '$Recycle.Bin', 'System Volume Information', 'Recovery', 'Boot', 'EFI');
VAR Attributes: Cardinal;
begin
 if MatchText(ExtractFileName(Full), WindowsNames)
 then EXIT('it is a folder of Windows');

 Attributes:= GetFileAttributes(PChar(Full));
 if (Attributes <> INVALID_FILE_ATTRIBUTES) AND (Attributes AND FILE_ATTRIBUTE_REPARSE_POINT <> 0)
 then EXIT('it is a junction or a symbolic link');

 Result:= '';
end;


{ The folders of Windows and of the user, as this PC names them. The caller frees the list }
function protectedFolders: TStringList;
VAR Variable: string;
begin
 Result:= GetSpecialFolders;
 for Variable in ['USERPROFILE', 'PUBLIC', 'ProgramW6432', 'TEMP'] do
   Result.Add(GetEnvironmentVariable(Variable));
end;


{ Folder as a full path with long names (C:\PROGRA~1 is C:\Program Files), without a trailing backslash.
  GetLongPathName fails for a folder that does not exist: its names then stay as they are }
function fullLongPath(CONST Folder: string): string;
VAR
   LongName: string;
   Size: Cardinal;
begin
 Result:= ExpandFileName(Folder);

 SetLength(LongName, GetLongPathName(PChar(Result), NIL, 0));      { The size it needs, with the closing #0 }
 if LongName <> '' then
  begin
   Size:= GetLongPathName(PChar(Result), PChar(LongName), Length(LongName));
   if (Size > 0) AND (Size < Cardinal(Length(LongName)))
   then Result:= Copy(LongName, 1, Size);
  end;

 Result:= ExcludeTrailingPathDelimiter(Result);
end;


{ Returns '' when the uninstaller may delete a folder with this path, else the reason why not. Does not look whether the folder exists.
  The name of the folder has a rule of its own: HasProductName }
function FolderRefusal(CONST Folder: string): string;
VAR
   Full, Protected: string;
   Folders: TStringList;
begin
 if Trim(Folder) = ''
 then EXIT('the path is empty');

 { A relative path (also 'C:' and 'C:Name') means a folder that depends on the current folder of this program }
 if (Length(Folder) < 3) OR NOT CharInSet(Folder[1], ['A'..'Z', 'a'..'z']) OR (Folder[2] <> ':') OR (Folder[3] <> '\')
 then EXIT('it is not a full path on a local drive');
 if (Pos(':', Folder, 3) > 0) OR (Pos('*', Folder) > 0) OR (Pos('?', Folder) > 0)
 then EXIT('the path holds a character that is not allowed in a folder name');

 Full:= fullLongPath(Folder);
 if Length(Full) <= 3
 then EXIT('it is the root of a drive');

 Folders:= protectedFolders;
 TRY
   for Protected in Folders do
     if (Protected <> '') AND StartsText(Trail(Full), Trail(Protected))
     then EXIT('it is a folder of Windows or of the user, or it holds one: '+ Protected);
 FINALLY
   FreeAndNil(Folders);
 END;

 { On such a drive RecycleItem deletes for good. This also refuses a drive letter made by SUBST, which is a folder of another drive }
 Result:= NoRecycleBinReason(Full);
 if Result <> '' then EXIT;

 if Length(ExtractFileDir(Full)) = 3
 then Result:= rootFolderRefusal(Full)
 else
  begin
   Result:= FolderDeleteRefusal(Full);
   if Result = ''
   then Result:= RecycleItemRefusal(Full);
  end;
end;


{ Returns '' when Folder holds an installation that can be uninstalled, else the reason why not.
  '' does not mean that the folder itself may go: that needs HasProductName too }
function InstallFolderProblem(CONST Folder: string): string;
CONST
   SourceMasks: array[0..4] of string = ('*.dpr', '*.dproj', '*.dpk', '*.pas', '*.dfm');
   DevFolders : array[0..2] of string = ('.git', '__history', '__recovery');    { __history and __recovery are written by the Delphi IDE, so they mark a source folder even when its root holds no source file }
VAR
   SourceFiles: TStringList;
   Mask, Sub, Refusal: string;
begin
 if Trim(Folder) = ''
 then EXIT('No folder was given.');

 Refusal:= FolderRefusal(Folder);
 if Refusal <> ''
 then EXIT('This folder cannot be deleted: '+ Refusal+ '.');

 if NOT DirectoryExists(Folder)
 then EXIT('The folder does not exist.');

 if NOT FileExists(Trail(Folder)+ 'System\'+ UninstallerExe)
 then EXIT('This folder does not hold an installation of '+ UninstalledDisplayName+ ': System\'+ UninstallerExe+ ' is missing.');

 if NOT FileExists(Trail(Folder)+ ProductExe)
 then EXIT('This folder does not hold an installation of '+ UninstalledDisplayName+ ': '+ ProductExe+ ' is missing.');

 { A development folder is never an installation. The source folder of a product can hold System\Uninstall.exe and the program too, so these two checks are what keep the source code safe }
 for Sub in DevFolders do
  if DirectoryExists(Trail(Folder)+ Sub)
  then EXIT('This folder holds a '+ Sub+ ' folder. It is a development folder, not an installation.');

 for Mask in SourceMasks do
  begin
   SourceFiles:= ListFilesOf(Folder, Mask, FALSE, FALSE);
   TRY
     if SourceFiles.Count > 0
     then EXIT('This folder holds source code ('+ SourceFiles[0]+ '). It is a development folder, not an installation.');
   FINALLY
     FreeAndNil(SourceFiles);
   END;
  end;

 Result:= '';
end;


{ TRUE when the last name in the path of Folder starts with FolderNameStart, in any letter case. Only such a program folder may be deleted.
  A user can unpack the product into a folder that holds other programs too (D:\Games\). That folder must stay }
function HasProductName(CONST Folder: string): Boolean;
begin
 Result:= (Trim(Folder) <> '')
      AND SameText(Copy(ExtractFileName(fullLongPath(Folder)), 1, Length(FolderNameStart)), FolderNameStart);
end;


{ TRUE when Command is exactly what TAppData.RunSelfAtStartUp writes for the product in InstallFolder: the quoted path of the exe, with no parameters }
function IsOurStartUpCommand(CONST Command, InstallFolder: string): Boolean;
begin
 Result:= (Trim(InstallFolder) <> '')
      AND SameText(Trim(Command), '"'+ Trail(InstallFolder)+ ProductExe+ '"');
end;


{ Does the settings folder belong to the installation in InstallFolder? Another installation of the product still needs it.
  Registered: the 'Install path' that the product wrote at its last start. Empty, or a folder that no longer exists: no other installation is known }
function SettingsBelongHere(CONST Registered, InstallFolder: string): Boolean;
begin
 Result:= (Trim(Registered) = '')
      OR SameText(ExcludeTrailingPathDelimiter(Registered), ExcludeTrailingPathDelimiter(InstallFolder))
      OR NOT DirectoryExists(Registered);
end;


{ The question before the deletion. It names every folder with its full path. SettingsFolder is empty when that folder stays. A program folder that stays (HasProductName) is named at the end }
function ConfirmationText(CONST InstallFolder, SettingsFolder: string): string;
begin
 Result:= 'Do you approve the deletion of the following items? The files go to the Recycle Bin.';

 if HasProductName(InstallFolder)
 then Result:= Result
    +CRLF
    +CRLF+ 'The program folder, with everything in it:'
    +CRLF+ '  '+ InstallFolder;

 if SettingsFolder <> ''
 then Result:= Result
    +CRLF
    +CRLF+ 'The settings folder, with everything that '+ UninstalledDisplayName+ ' saved there:'
    +CRLF+ '  '+ SettingsFolder
    +CRLF+ 'Press No and copy it first, if you want to keep something of it.';

 Result:= Result
    +CRLF
    +CRLF+ 'The file associations of '+ UninstalledDisplayName+ ', its entry in the Windows start-up list, its desktop icon and its Start menu icon.';

 if NOT HasProductName(InstallFolder)
 then Result:= Result
    +CRLF
    +CRLF+ 'The program folder is NOT deleted, because its name does not start with "'+ FolderNameStart+ '", so it may also hold files of other programs. You must delete it by hand:'
    +CRLF+ '  '+ InstallFolder;
end;


{ Sends everything inside Folder to the Recycle Bin, then removes the empty folder. TRUE when the folder is gone. RemoveDir never removes a folder that still holds something }
function RecycleContent(CONST Folder: string): Boolean;
VAR
   Rec: TSearchRec;
   Items: TStringList;
   Item: string;
begin
 Items:= TStringList.Create;
 TRY
   if FindFirst(Trail(Folder)+ '*', faAnyFile, Rec) = 0 then
    TRY
      REPEAT
        if (Rec.Name <> '.') AND (Rec.Name <> '..')
        then Items.Add(Trail(Folder)+ Rec.Name);
      UNTIL FindNext(Rec) <> 0;
    FINALLY
      System.SysUtils.FindClose(Rec);
    END;

   for Item in Items do
     RecycleItem(Item, TRUE, FALSE);
 FINALLY
   FreeAndNil(Items);
 END;

 Result:= RemoveDir(ExcludeTrailingPathDelimiter(Folder));
end;


{ Checks the folder and its name once more, because this is the last step before the deletion }
function RecycleInstallation(CONST Folder: string): Boolean;
begin
 if (InstallFolderProblem(Folder) <> '')
 OR NOT HasProductName(Folder)
 then EXIT(FALSE);

 if RecycleItemRefusal(ExcludeTrailingPathDelimiter(Folder)) = ''
 then Result:= RecycleItem(ExcludeTrailingPathDelimiter(Folder), TRUE, FALSE)
 else Result:= RecycleContent(Folder);
end;


end.
