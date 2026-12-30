UNIT LightCore.Win.FolderId;

{$IFNDEF MSWINDOWS}
  {$MESSAGE FATAL 'LightCore.Win.FolderId is Windows-only. Its package LightCore.Win builds for Win32 and Win64 only.'}
{$ENDIF}

{=============================================================================================================
   2026.12.29
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Finds a folder again after it was renamed or moved on the same drive.

   How to use it:
     While the folder is there : ReadFolderId(Path, Id), and keep Id together with Path.
     When Path is gone         : FindFolderById(Id, Path) gives the place where the folder is now.

   What proves that a folder is the same one: its file ID, the serial number of its volume and its creation time.
     "In the NTFS file system, a file keeps the same file ID until it is deleted", and the ID with the serial number is unique on one computer:
     https://learn.microsoft.com/en-us/windows/win32/api/fileapi/ns-fileapi-by_handle_file_information
     The same page says that another file system may change an ID or give it again, so only NTFS volumes are supported.
     The creation time catches an ID that NTFS gave to a new folder after the old one was deleted.

   No routine raises. None is in the way of a program that renames, moves or deletes the folder.

   Windows-only unit, package LightCore.Win: file IDs of NTFS exist on no other platform. A build for Android, macOS or iOS stops at the top of this unit with a fatal compiler message.
=============================================================================================================}

INTERFACE

TYPE
  TFolderId = record
    Volume : Cardinal;      { The serial number }
    Index  : UInt64;        { The file ID; 0 = not known }
    Created: UInt64;        { The FILETIME }
    function IsKnown: Boolean;
    function Same(CONST Other: TFolderId): Boolean;       { FALSE when the ID is not known }
  end;

{ FALSE when Path is no folder, or lies on a network drive or on a volume that is not NTFS. A link gives the ID of the folder it leads to. }
function ReadFolderId(CONST Path: string; OUT Id: TFolderId): Boolean;

{ Where the folder is now, without a backslash at the end.
  OldPath: only its drive letter is used.
  '' = the folder was deleted, lies in the Recycle Bin or on another drive now, or Windows does not tell. }
function FindFolderById(CONST Id: TFolderId; CONST OldPath: string): string;


IMPLEMENTATION

USES
  Winapi.Windows, System.SysUtils, System.StrUtils;

TYPE
  { FILE_ID_DESCRIPTOR of winbase.h, which Winapi.Windows does not declare.
    The union holds the 64-bit file ID or a GUID, so it has 16 bytes: https://learn.microsoft.com/en-us/windows/win32/api/winbase/ns-winbase-file_id_descriptor }
  TFileIdDescriptor = record
    Size  : DWORD;
    IdType: DWORD;          { 0 = FileIdType }
    FileId: UInt64;
    Unused: UInt64;
  end;

{ https://learn.microsoft.com/en-us/windows/win32/api/winbase/nf-winbase-openfilebyid }
function OpenFileById(VolumeHint: THandle; CONST FileId: TFileIdDescriptor; Access, ShareMode: DWORD; Security: Pointer; Flags: DWORD): THandle; stdcall; external kernel32 name 'OpenFileById';

CONST
  SHARE_ALL = FILE_SHARE_READ OR FILE_SHARE_WRITE OR FILE_SHARE_DELETE;


function TFolderId.IsKnown: Boolean;
begin
  Result:= Index <> 0;
end;


function TFolderId.Same(CONST Other: TFolderId): Boolean;
begin
  Result:= IsKnown AND (Volume = Other.Volume) AND (Index = Other.Index) AND (Created = Other.Created);
end;


function openFolder(CONST Path: string): THandle;
begin
  Result:= CreateFile(PChar(Path), 0, SHARE_ALL, NIL, OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, 0);
end;


function idOfHandle(Handle: THandle; OUT Id: TFolderId): Boolean;
VAR Info: TByHandleFileInformation;
begin
  Id:= Default(TFolderId);
  Result:= GetFileInformationByHandle(Handle, Info) AND (Info.dwFileAttributes AND FILE_ATTRIBUTE_DIRECTORY <> 0);
  if NOT Result then EXIT;
  Id.Volume := Info.dwVolumeSerialNumber;
  Id.Index  := (UInt64(Info.nFileIndexHigh) SHL 32) OR Info.nFileIndexLow;
  Id.Created:= (UInt64(Info.ftCreationTime.dwHighDateTime) SHL 32) OR Info.ftCreationTime.dwLowDateTime;
  Result:= Id.IsKnown;
end;


{ The path with a drive letter; '' for a network path or a volume without a letter }
function pathOfHandle(Handle: THandle): string;
CONST PREFIX = '\\?\';
VAR
  Buffer: array[0..32767] of Char;
  Len: DWORD;
begin
  {$WARN SYMBOL_PLATFORM OFF}    { This unit is for Windows only }
  Len:= GetFinalPathNameByHandle(Handle, Buffer, Length(Buffer), 0);     { 0 = normalized, with the drive letter }
  {$WARN SYMBOL_PLATFORM DEFAULT}
  if (Len = 0) OR (Len >= DWORD(Length(Buffer))) then EXIT('');
  SetString(Result, Buffer, Len);
  if NOT StartsStr(PREFIX, Result) then EXIT('');
  Delete(Result, 1, Length(PREFIX));
  if (Length(Result) < 3) OR (Result[2] <> ':')
  then Result:= '';
end;


function isNtfs(CONST Path: string): Boolean;
VAR
  FileSystem: array[0..MAX_PATH] of Char;
  MaxLen, Flags: DWORD;
begin
  Result:= (Length(Path) >= 3) AND (Path[2] = ':')
       AND GetVolumeInformation(PChar(Copy(Path, 1, 2) + '\'), NIL, 0, NIL, MaxLen, Flags, FileSystem, Length(FileSystem))
       AND SameText(FileSystem, 'NTFS');
end;


function ReadFolderId(CONST Path: string; OUT Id: TFolderId): Boolean;
VAR Handle: THandle;
begin
  Id:= Default(TFolderId);
  Handle:= openFolder(Path);
  if Handle = INVALID_HANDLE_VALUE then EXIT(FALSE);
  TRY
    Result:= isNtfs(pathOfHandle(Handle)) AND idOfHandle(Handle, Id);    { The real place: Path may be a link to another volume }
  FINALLY
    CloseHandle(Handle);
  END;
end;


function FindFolderById(CONST Id: TFolderId; CONST OldPath: string): string;
VAR
  Drive, Handle: THandle;
  Wanted: TFileIdDescriptor;
  Found: TFolderId;
begin
  Result:= '';
  if NOT Id.IsKnown OR NOT isNtfs(OldPath) then EXIT;
  Drive:= openFolder(Copy(OldPath, 1, 2) + '\');
  if Drive = INVALID_HANDLE_VALUE then EXIT;
  TRY
    Wanted:= Default(TFileIdDescriptor);
    Wanted.Size  := SizeOf(Wanted);
    Wanted.FileId:= Id.Index;
    Handle:= OpenFileById(Drive, Wanted, 0, SHARE_ALL, NIL, FILE_FLAG_BACKUP_SEMANTICS);
    if Handle = INVALID_HANDLE_VALUE then EXIT;
    TRY
      if idOfHandle(Handle, Found) AND Id.Same(Found)
      then Result:= pathOfHandle(Handle);
    FINALLY
      CloseHandle(Handle);
    END;
  FINALLY
    CloseHandle(Drive);
  END;
  if ContainsText(Result, '\$Recycle.Bin\')     { For the user it is deleted }
  OR ContainsText(Result, '\$Extend\$Deleted\')     { NTFS keeps a deleted folder there until the last program closes it }
  then Result:= '';
end;


end.
